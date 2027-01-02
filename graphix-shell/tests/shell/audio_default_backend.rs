//! Integration tests for `graphix-package-audio` against the real `Default`
//! backend (via an ALSA null device on Linux) and off-thread custom-effect
//! fault logging while a program is still running.

use super::common;
use std::fs;

/// Custom effect runtime bottom must log promptly while the program is still
/// running (polled via `CustomPoll`), not only when the bus drops at exit.
#[test]
fn custom_effect_bottom_logs_promptly_while_running() {
    use std::{
        io::{BufRead, BufReader},
        process::{Command, Stdio},
        sync::mpsc,
        thread,
        time::Duration,
    };

    let dir = tempfile::tempdir().expect("tempdir");
    let script = dir.path().join("main.gx");
    fs::write(
        &script,
        r#"
let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
let z = 0;
let tr = audio::track(
    #fade: duration:0.s,
    #effects: [
        audio::effect::custom(#state: 0.0, |s, _, l, r, _| (s, l * cast<f64>(1 / z)$, r))
    ],
    eng
)$;
let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 1.0))$;
let p = audio::play(tr, dc)$;
seq {
    let _ = audio::mock_render(p ~ eng, u32:512)$;
    let _ = audio::mock_render(eng, u32:512)$;
    let _ = sys::io::Read::read(sys::io::stdin(null), u64:16);
    sys::exit(0)
}
"#,
    )
    .expect("write script");

    let mut child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .arg("--no-netidx")
        .arg("--no-cache")
        .arg(&script)
        .env("XDG_CACHE_HOME", dir.path().join("cache"))
        .env("XDG_DATA_HOME", dir.path().join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn graphix");

    let stdin = child.stdin.take().expect("stdin");
    let stderr = child.stderr.take().expect("stderr");
    let (tx, rx) = mpsc::channel();
    let reader = thread::spawn(move || {
        let mut all = String::new();
        for line in BufReader::new(stderr).lines().map_while(Result::ok) {
            let hit = line.contains(
                "audio::effect::custom: callback produced bottom; outputting silence",
            );
            all.push_str(&line);
            all.push('\n');
            if hit {
                let _ = tx.send(());
            }
        }
        all
    });

    let seen = rx.recv_timeout(Duration::from_secs(15)).is_ok();
    // Close stdin so the script exits cleanly regardless of outcome, bounded
    // so a stuck child cannot hang the suite.
    drop(stdin);
    let wait_start = std::time::Instant::now();
    let status = loop {
        if let Some(st) = child.try_wait().expect("wait graphix") {
            break st;
        }
        if wait_start.elapsed() > Duration::from_secs(15) {
            let _ = child.kill();
            let _ = child.wait();
            let stderr_text = reader.join().expect("stderr reader");
            panic!("graphix did not exit after stdin closed; stderr:\n{stderr_text}");
        }
        thread::sleep(Duration::from_millis(20));
    };
    let stderr_text = reader.join().expect("stderr reader");
    assert!(
        seen,
        "custom effect bottom was not logged while program was running; stderr:\n{stderr_text}"
    );
    assert!(status.success(), "graphix failed ({status}):\n{stderr_text}");
}

/// `within_deadline_and` kills a stalled child and includes both `stdout` and
/// `stderr` in its failure message so hung audio/shell tests never fail silently.
#[test]
fn within_deadline_kills_stalled_child_and_prints_stdout() {
    use std::{
        process::{Command, Stdio},
        time::Duration,
    };

    let dir = tempfile::tempdir().expect("tempdir");
    let script = dir.path().join("stall.gx");
    let ready = dir.path().join("ready");
    let ready_str =
        ready.display().to_string().replace('\\', "\\\\").replace('"', "\\\"");
    fs::write(
        &script,
        format!(
            r#"
seq {{
    println("stalled_after_step_1");
    let _ = sys::fs::write_all(#path: "{ready_str}", "ok")$;
    sys::time::timer(duration:60.s, false);
    sys::exit(0)
}}
"#
        ),
    )
    .expect("write script");

    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .arg("--no-netidx")
        .arg("--no-cache")
        .arg(&script)
        .env("XDG_CACHE_HOME", dir.path().join("cache"))
        .env("XDG_DATA_HOME", dir.path().join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn graphix");

    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        common::within_deadline_and(child, Duration::from_secs(120), || {
            ready.exists().then(|| "test stop budget reached".to_string())
        })
    }));
    let err = res.expect_err("stalled child must panic");
    let msg = err
        .downcast_ref::<String>()
        .map(String::as_str)
        .or_else(|| err.downcast_ref::<&str>().copied())
        .unwrap_or("");
    assert!(
        msg.contains("test stop budget reached") && msg.contains("stalled_after_step_1"),
        "expected stdout and stop reason in panic message, got:\n{msg}"
    );
}

#[cfg(target_os = "linux")]
mod linux_default_backend {
    use super::{common, fs};
    use common::graphix;
    use std::{
        ffi::CString,
        os::unix::ffi::OsStrExt,
        path::{Path, PathBuf},
    };

    const NULL_ALSA_CONF: &str = "pcm.!default { type null }\nctl.!default { type null }\npcm.null { type null }\n";

    fn write_null_alsa(dir: &Path) -> PathBuf {
        let p = dir.join("alsa-null.conf");
        fs::write(&p, NULL_ALSA_CONF).expect("write alsa null conf");
        p
    }

    fn make_truncated_wav(
        sample_rate: u32,
        declared_frames: u32,
        actual_bytes: usize,
    ) -> Vec<u8> {
        let channels: u16 = 2;
        let bits: u16 = 16;
        let block_align = channels * (bits / 8);
        let byte_rate = sample_rate * block_align as u32;
        let declared_data = declared_frames * block_align as u32;
        let mut out = Vec::with_capacity(44 + actual_bytes);
        out.extend_from_slice(b"RIFF");
        out.extend_from_slice(&(36u32 + declared_data).to_le_bytes());
        out.extend_from_slice(b"WAVE");
        out.extend_from_slice(b"fmt ");
        out.extend_from_slice(&16u32.to_le_bytes());
        out.extend_from_slice(&1u16.to_le_bytes());
        out.extend_from_slice(&channels.to_le_bytes());
        out.extend_from_slice(&sample_rate.to_le_bytes());
        out.extend_from_slice(&byte_rate.to_le_bytes());
        out.extend_from_slice(&block_align.to_le_bytes());
        out.extend_from_slice(&bits.to_le_bytes());
        out.extend_from_slice(b"data");
        out.extend_from_slice(&declared_data.to_le_bytes());
        out.resize(44 + actual_bytes, 0x11);
        out
    }

    fn escape(p: &Path) -> String {
        p.display().to_string().replace('\\', "\\\\").replace('"', "\\\"")
    }

    /// `Default` backend: opened engine fires downstream `track`, `play` on
    /// engine (sound ready before engine), `play` on track, and `player`.
    #[test]
    fn default_backend_open_track_play_and_player() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let eng = audio::open(#backend: `Default, #volume: -60.0, null)$;
let tr = audio::track(eng)$;
let dc = audio::from_pcm(#sample_rate: u32:48000, array::init(4800, |_| 0.1))$;
let p1 = audio::play(eng, dc)$;
let p2 = audio::play(tr, dc)$;
let st = audio::player(eng, dc)$;
seq {
    until live(p1) == null && live(p2) == null && live(st).state == `Stopped;
    println("ok:[live(st).state]");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(ran.stdout.trim(), "ok:`Stopped", "stderr={}", ran.stderr);
    }

    /// `Default` backend: pause/resume polling and unpause-then-pause within
    /// one block leave playback paused on a real-time device.
    #[test]
    fn default_backend_pause_and_resume() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let eng = audio::open(#backend: `Default, #volume: -60.0, #fade: duration:0.s, null)$;
let dc = audio::from_pcm(#sample_rate: u32:48000, array::init(48000, |_| 0.1))$;
let mut paused = true;
let st = audio::player(#loop: true, #paused, #fade: duration:0.s, eng, dc)$;
seq {
    until live(st).state == `Paused;
    paused <- false;
    until live(st).state == `Playing;
    paused <- true;
    until live(st).state == `Paused;
    paused <- false;
    paused <- true;
    until live(paused) == true;
    sys::time::timer(duration:150.ms, false);
    println("final:[live(st).state]");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(ran.stdout.trim(), "final:`Paused", "stderr={}", ran.stderr);
    }

    /// `Default` backend: `#effects` mutated while `open` is in flight either
    /// rebinds cleanly or surfaces a structural error and recovers when reverted.
    #[test]
    fn default_backend_effects_changed_while_opening() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut g1 = 0.0;
let mut g2 = -12.0;
let mut fx_ok = [audio::effect::volume(#volume: &g1)];
let mut fx_bad = [audio::effect::volume(#volume: &g1)];
let eng_ok = audio::open(#backend: `Default, #volume: -60.0, #fade: duration:0.s, #effects: fx_ok, null);
let eng_bad = audio::open(#backend: `Default, #volume: -60.0, #fade: duration:0.s, #effects: fx_bad, null);
let show = |r| select r { error as e => select e.0 { `AudioError(m) => m }, _ => "ok" };
seq {
    {
        fx_ok <- [audio::effect::volume(#volume: &g2)];
        fx_bad <- []
    };
    until show(live(eng_ok)) == "ok" && show(live(eng_bad)) == "cannot change effects structurally after creation";
    fx_bad <- [audio::effect::volume(#volume: &g1)];
    until show(live(eng_bad)) == "ok";
    println("rebind_and_recover:ok");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(ran.stdout.trim(), "rebind_and_recover:ok", "stderr={}", ran.stderr);
    }

    /// `Default` backend: a looping stream whose file is truncated/corrupt mid-stream
    /// reports its decode error through the periodic stream error poll.
    #[test]
    fn default_backend_looping_stream_cut_short_reports_error() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        // Declare 4 seconds of 48 kHz stereo PCM and write >16384 frames (enough
        // to fill Kira's initial stream prefetch) then truncate mid-frame so open
        // succeeds, playback starts looping, and the background decoder later
        // surfaces a decode error polled by `STREAM_ERROR_POLL_INTERVAL`.
        let wav = dir.path().join("short.wav");
        fs::write(&wav, make_truncated_wav(48_000, 48_000 * 4, 80_001))
            .expect("write truncated wav");
        let path_str = escape(&wav);
        let prog = format!(
            r#"
let eng = audio::open(#backend: `Default, #volume: -60.0, #fade: duration:0.s, null)$;
let st = audio::player(#loop: true, #fade: duration:0.s, eng, `File("{path_str}"));
let tag = select st {{
    error as e => select e.0 {{ `AudioError(m) => m }},
    s => "[s.state]"
}};
seq {{
    until live(tag) == "`Playing";
    until str::starts_with(#pfx: "stream decode error:", live(tag));
    println("err:[live(tag)]");
    sys::exit(0)
}}
"#
        );
        let ran = graphix(
            dir.path(),
            &prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert!(
            ran.stdout.contains("err:stream decode error:"),
            "expected mid-stream decode error, got stdout={} stderr={}",
            ran.stdout,
            ran.stderr
        );
    }

    /// `Default` backend: an engine born with an invalid level, fixed, and then
    /// re-triggered while the async device open is still in flight keeps its
    /// effect chain pending and opens cleanly with live `&` watches intact.
    #[test]
    fn default_backend_retrigger_while_opening_after_initial_error() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut vol = math::nan;
let mut trig = 1;
let mut g = -3.0;
let eng = audio::open(
    #backend: `Default,
    #volume: vol,
    #effects: [audio::effect::volume(#volume: &g)],
    trig
);
let show = |r| select r { error as e => "[e]", _ => "ok" };
seq {
    until show(live(eng)) != "ok";
    println("born:err");
    vol <- -60.0;
    until live(vol) == -60.0;
    trig <- 2;
    until show(live(eng)) == "ok";
    println("reopened:ok");
    g <- math::nan;
    until show(live(eng)) != "ok";
    println("bad_fx:err");
    g <- -6.0;
    until show(live(eng)) == "ok";
    println("recovered:ok");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["born:err", "reopened:ok", "bad_fx:err", "recovered:ok"],
            "stderr={}",
            ran.stderr
        );
    }

    /// `Default` backend: re-triggering or sleeping after `open_cpal` landed
    /// while another argument was bottom demotes in-flight effects cleanly
    /// without leaking watches or losing the ability to open again.
    #[test]
    fn default_backend_trigger_after_open_landed_while_arg_bottom() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut have = false;
let mut trig = 1;
let mut g = -3.0;
let mut start = true;
let vol = select have || start { true => -60.0, false => never() };
let eng = audio::open(
    #backend: `Default,
    #volume: vol,
    #effects: [audio::effect::volume(#volume: &g)],
    trig
);
let show = |r| select r { error as e => "[e]", _ => "ok" };
seq {
    start <- false;
    sys::time::timer(duration:400.ms, false);
    trig <- 2;
    until live(trig) == 2;
    have <- true;
    until show(live(eng)) == "ok";
    println("reopened:ok");
    g <- math::nan;
    until show(live(eng)) != "ok";
    g <- -6.0;
    until show(live(eng)) == "ok";
    println("fx_live:ok");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["reopened:ok", "fx_live:ok"],
            "stderr={}",
            ran.stderr
        );
    }

    /// `Default` backend: an arm that sleeps before its open completes cancels
    /// the open, moving an effect `&` parameter after wake does not open the
    /// device, and a later explicit trigger still opens cleanly.
    #[test]
    fn default_backend_sleep_during_open_does_not_reopen_on_param_move() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut on_ = true;
let mut g: f64 = never();
let mut trig = 1;
let eng = select on_ {
    true => audio::open(
        #backend: `Default,
        #volume: -60.0,
        #effects: [audio::effect::volume(#volume: &g)],
        trig
    ),
    false => never()
};
let mut n = 0;
n <- eng ~ n + 1;
let show = |r| select r { error as _ => "err", _ => "ok" };
seq {
    on_ <- false;
    until live(on_) == false;
    on_ <- true;
    until live(on_) == true;
    let before = n;
    g <- -6.0;
    until live(g) == -6.0;
    sys::time::timer(duration:300.ms, false);
    let after_move = n;
    trig <- 2;
    until show(live(eng)) == "ok";
    println("counts:[before]:[after_move]:[show(live(eng))]");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(ran.stdout.trim(), "counts:0:0:ok", "stderr={}", ran.stderr);
    }

    /// `Default` backend: when a player's poll timer fires while another
    /// argument is bottom, the end of the sound is still reported once the
    /// argument returns. The sound outlasts the bottom: a player whose sound has
    /// ended by then says `Stopped` without any poll.
    #[test]
    fn default_backend_player_poll_while_arg_bottom_still_reports_stop() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let eng = audio::open(#backend: `Default, #volume: -60.0, null)$;
let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(64000, |_| 0.1))$;
let mut have = true;
let mut paused = true;
let pan = select have { true => 0.0, false => never() };
let st = audio::player(#pan, #paused, #rate: 4.0, #fade: duration:5.ms, eng, dc)$;
seq {
    until live(st).state == `Paused;
    println("born:Paused");
    paused <- false;
    until live(paused) == false;
    have <- false;
    sys::time::timer(duration:80.ms, false);
    have <- true;
    until live(st).state == `Playing;
    println("back:Playing");
    until live(st).state == `Stopped;
    println("done:[live(st).state]");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["born:Paused", "back:Playing", "done:`Stopped"],
            "stderr={}",
            ran.stderr
        );
    }

    /// `Default` backend: an engine refused for a bad level whose level is
    /// fixed and whose arm then sleeps while the retry open is in flight
    /// keeps the recovery request and opens cleanly after wake.
    #[test]
    fn default_backend_sleep_during_retry_after_bad_level_still_recovers() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut on_ = true;
let mut vol = math::nan;
let eng = select on_ {
    k@ true => audio::open(#backend: `Default, #volume: vol, once(k) ~ null),
    false => never()
};
let show = |r| select r { error as _ => "err", _ => "ok" };
seq {
    until show(live(eng)) == "err";
    println("born:err");
    vol <- -60.0;
    until live(vol) == -60.0;
    on_ <- false;
    until live(on_) == false;
    sys::time::timer(duration:150.ms, false);
    on_ <- true;
    until show(live(eng)) == "ok";
    println("recovered:ok");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["born:err", "recovered:ok"],
            "stderr={}",
            ran.stderr
        );
    }

    /// A stream refused for a bad level whose level is fixed and whose arm then
    /// sleeps while the stream opens keeps its request and plays after the wake.
    #[test]
    fn player_sleep_during_stream_retry_after_bad_level_still_recovers() {
        let dir = tempfile::tempdir().expect("tempdir");
        let wav = dir.path().join("tone.wav");
        fs::write(&wav, make_truncated_wav(8000, 8000, 32000)).expect("write wav");
        let prog = format!(
            r#"
let eng = audio::open(#backend: `Mock(u32:8000), #fade: duration:0.s, null)$;
let mut on_ = true;
let mut vol = math::nan;
let st = select on_ {{
    k@ true => audio::player(
        #volume: vol,
        #loop: true,
        #fade: duration:0.s,
        eng,
        once(k) ~ `File("{}")
    ),
    false => never()
}};
let show = |r| select r {{ error as _ => "err", s => "[s.state]" }};
seq {{
    until show(live(st)) == "err";
    println("born:err");
    vol <- 0.0;
    until live(vol) == 0.0;
    on_ <- false;
    until live(on_) == false;
    sys::time::timer(duration:150.ms, false);
    on_ <- true;
    until show(live(st)) == "`Playing";
    println("recovered:Playing");
    sys::exit(0)
}}
"#,
            escape(&wav)
        );
        let ran = graphix(dir.path(), &prog, &["--no-cache"], &[]);
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["born:err", "recovered:Playing"],
            "stderr={}",
            ran.stderr
        );
    }

    /// An engine whose device could not be opened gives its error again when
    /// another argument goes bottom and comes back.
    #[test]
    fn default_backend_open_error_restored_after_arg_bottom_and_return() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = dir.path().join("alsa-none.conf");
        fs::write(&conf, "pcm.!default { type hw card 99 }\n").expect("write alsa conf");
        let prog = r#"
let mut have = true;
let vol = select have { true => -60.0, false => never() };
let eng = audio::open(#backend: `Default, #volume: vol, null);
let show = |r| select r { error as _ => "err", _ => "ok" };
seq {
    until show(live(eng)) == "err";
    println("born:err");
    have <- false;
    until live(have) == false;
    have <- true;
    until live(have) == true;
    until show(live(eng)) == "err";
    println("back:err");
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["born:err", "back:err"],
            "stderr={}",
            ran.stderr
        );
    }

    /// Re-triggering an open `Default` engine and sleeping while the new open
    /// is in flight cancels the open and clears the output to bottom on wake
    /// instead of leaving a dead, uncontrolled engine as the output.
    #[test]
    fn default_backend_sleep_cancelling_reopen_clears_stale_engine() {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut on_ = true;
let mut trig = 1;
let mut vol = -60.0;
let eng = select on_ {
    true => audio::open(#backend: `Default, #volume: vol, trig),
    false => never()
};
let show = |r| select r { error as _ => "err", _ => "ok" };
let mut asked: string = never();
println("[asked]:[show(asked ~! eng)]");
seq {
    until show(live(eng)) == "ok";
    asked <- "open";
    until live(asked) == "open";
    trig <- 2;
    until live(trig) == 2;
    on_ <- false;
    sys::time::timer(duration:200.ms, false);
    on_ <- true;
    sys::time::timer(duration:200.ms, false);
    asked <- "awake";
    sys::time::timer(duration:50.ms, false);
    vol <- math::nan;
    sys::time::timer(duration:50.ms, false);
    asked <- "nan";
    sys::time::timer(duration:50.ms, false);
    vol <- -60.0;
    until live(vol) == -60.0;
    trig <- 3;
    until show(live(eng)) == "ok";
    asked <- "reopened";
    until live(asked) == "reopened";
    vol <- math::nan;
    until show(live(eng)) == "err";
    { vol <- -60.0; trig <- 4 };
    until live(trig) == 4;
    on_ <- false;
    sys::time::timer(duration:200.ms, false);
    on_ <- true;
    sys::time::timer(duration:200.ms, false);
    asked <- "awake, its error gone too";
    sys::time::timer(duration:50.ms, false);
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["open:ok", "reopened:ok"],
            "stderr={}",
            ran.stderr
        );
    }

    /// Switching a playing player to a stream and sleeping while the stream is
    /// opening cancels the open and clears the output to bottom on wake, an
    /// error standing on it included. The stream is a pipe nobody writes, so
    /// its open never finishes.
    #[test]
    fn player_sleep_cancelling_stream_switch_clears_stale_status() {
        let dir = tempfile::tempdir().expect("tempdir");
        let pipe = dir.path().join("stream.wav");
        let c_pipe = CString::new(pipe.as_os_str().as_bytes()).expect("path");
        // SAFETY: `c_pipe` is a valid C string for the length of the call.
        assert_eq!(unsafe { libc::mkfifo(c_pipe.as_ptr(), 0o600) }, 0, "mkfifo");
        let prog = format!(
            r#"
let eng = audio::open(#backend: `Mock(u32:8000), #fade: duration:0.s, null)$;
let dc = audio::from_pcm(#sample_rate: u32:8000, array::init(32000, |_| 1.0))$;
let mut on_ = true;
let mut vol = 0.0;
let mut src: [audio::Source, null] = dc;
let st = select on_ {{
    true => audio::player(#volume: vol, #fade: duration:0.s, eng, src),
    false => never()
}};
let show = |r| select r {{ error as _ => "err", s => "[s.state]" }};
let streaming = |s: [audio::Source, null]| select s {{ `File(_) => true, _ => false }};
let mut asked: string = never();
println("[asked]:[show(asked ~! st)]");
seq {{
    let _ = audio::mock_render(eng, u32:256)$;
    until show(live(st)) == "`Playing";
    asked <- "playing";
    until live(asked) == "playing";
    src <- `File("{pipe}");
    until streaming(live(src));
    on_ <- false;
    until live(on_) == false;
    on_ <- true;
    until live(on_) == true;
    asked <- "awake";
    until live(asked) == "awake";
    vol <- math::nan;
    sys::time::timer(duration:50.ms, false);
    asked <- "nan";
    until live(asked) == "nan";
    vol <- 0.0;
    until live(vol) == 0.0;
    src <- dc;
    let _ = audio::mock_render(eng, u32:256)$;
    until show(live(st)) == "`Playing";
    asked <- "restarted";
    until live(asked) == "restarted";
    vol <- math::nan;
    until show(live(st)) == "err";
    {{ vol <- 0.0; src <- `File("{pipe}") }};
    until streaming(live(src));
    on_ <- false;
    until live(on_) == false;
    on_ <- true;
    until live(on_) == true;
    asked <- "awake, its error gone too";
    sys::time::timer(duration:50.ms, false);
    sys::exit(0)
}}
"#,
            pipe = escape(&pipe)
        );
        let ran = graphix(dir.path(), &prog, &["--no-cache"], &[]);
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["playing:`Playing", "restarted:`Playing"],
            "stderr={}",
            ran.stderr
        );
    }

    /// A stream that has landed while another argument is bottom goes with the
    /// arm's sleep as one still opening does: the sound it replaced is stopped,
    /// and the player has no status after the wake. The stream is a pipe, so it
    /// lands only once the argument is bottom and the program writes it.
    #[test]
    fn player_sleep_dropping_landed_stream_clears_status() {
        let dir = tempfile::tempdir().expect("tempdir");
        let pipe = dir.path().join("stream.wav");
        let c_pipe = CString::new(pipe.as_os_str().as_bytes()).expect("path");
        // SAFETY: `c_pipe` is a valid C string for the length of the call.
        assert_eq!(unsafe { libc::mkfifo(c_pipe.as_ptr(), 0o600) }, 0, "mkfifo");
        let prog = format!(
            r#"
let eng = audio::open(#backend: `Mock(u32:8000), #fade: duration:0.s, null)$;
let dc = audio::from_pcm(#sample_rate: u32:8000, array::init(32000, |_| 1.0))$;
let mut on_ = true;
let mut nopan = false;
let none: f64 = never();
let pan = select nopan {{ false => 0.0, true => none }};
let mut src: [audio::Source, null] = dc;
let st = select on_ {{
    true => audio::player(#pan, #fade: duration:0.s, eng, src),
    false => never()
}};
let show = |r| select r {{ error as _ => "err", s => "[s.state]" }};
let streaming = |s: [audio::Source, null]| select s {{ `File(_) => true, _ => false }};
let mut asked: string = never();
println("[asked]:[show(asked ~! st)]");
seq {{
    until show(live(st)) == "`Playing";
    asked <- "playing";
    until live(asked) == "playing";
    src <- `File("{pipe}");
    until streaming(live(src));
    nopan <- true;
    until live(nopan) == true;
    sys::fs::write_all(#path: "{pipe}", "not audio")$;
    sys::time::timer(duration:100.ms, false);
    on_ <- false;
    until live(on_) == false;
    {{ on_ <- true; nopan <- false }};
    until live(on_) == true;
    asked <- "awake";
    until live(asked) == "awake";
    src <- dc;
    until show(live(st)) == "`Playing";
    asked <- "restarted";
    sys::time::timer(duration:50.ms, false);
    sys::exit(0)
}}
"#,
            pipe = escape(&pipe)
        );
        let ran = graphix(dir.path(), &prog, &["--no-cache"], &[]);
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["playing:`Playing", "restarted:`Playing"],
            "stderr={}",
            ran.stderr
        );
    }

    /// A playing player that switches to a streaming pipe, then supersedes the
    /// in-flight open with a source waiting on a bottom argument and sleeps,
    /// stays bottom at the wake rather than fabricating `Stopped`.
    #[test]
    fn player_sleep_dropping_source_after_superseded_stream_stays_bottom() {
        let dir = tempfile::tempdir().expect("tempdir");
        let pipe = dir.path().join("stream.wav");
        let c_pipe = CString::new(pipe.as_os_str().as_bytes()).expect("path");
        // SAFETY: `c_pipe` is a valid C string for the length of the call.
        assert_eq!(unsafe { libc::mkfifo(c_pipe.as_ptr(), 0o600) }, 0, "mkfifo");
        let prog = format!(
            r#"
let eng = audio::open(#backend: `Mock(u32:8000), #fade: duration:0.s, null)$;
let dc = audio::from_pcm(#sample_rate: u32:8000, array::init(32000, |_| 1.0))$;
let mut on_ = true;
let mut nopan = false;
let none: f64 = never();
let pan = select nopan {{ false => 0.0, true => none }};
let mut src: [audio::Source, null] = dc;
let st = select on_ {{
    true => audio::player(#pan, #fade: duration:0.s, eng, src),
    false => never()
}};
let show = |r| select r {{ error as _ => "err", s => "[s.state]" }};
let streaming = |s: [audio::Source, null]| select s {{ `File(_) => true, _ => false }};
let mut asked: string = never();
println("[asked]:[show(asked ~! st)]");
seq {{
    until show(live(st)) == "`Playing";
    asked <- "playing";
    until live(asked) == "playing";
    src <- `File("{pipe}");
    until streaming(live(src));
    {{ nopan <- true; src <- dc }};
    until live(nopan) == true;
    on_ <- false;
    until live(on_) == false;
    {{ on_ <- true; nopan <- false }};
    until live(on_) == true;
    asked <- "awake";
    until live(asked) == "awake";
    src <- dc;
    until show(live(st)) == "`Playing";
    asked <- "restarted";
    sys::time::timer(duration:50.ms, false);
    sys::exit(0)
}}
"#,
            pipe = escape(&pipe)
        );
        let ran = graphix(dir.path(), &prog, &["--no-cache"], &[]);
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["playing:`Playing", "restarted:`Playing"],
            "stderr={}",
            ran.stderr
        );
    }

    /// Re-triggering an open `Default` engine, then superseding that in-flight
    /// open with a second trigger waiting on a bottom effect `&` ref, lets go of
    /// the engine: the output is bottom while the request waits, and after a
    /// sleep has dropped it.
    #[test]
    fn default_backend_sleep_cancelling_reopen_waiting_on_effect_ref_clears_stale_engine()
    {
        let dir = tempfile::tempdir().expect("tempdir");
        let conf = write_null_alsa(dir.path());
        let prog = r#"
let mut on_ = true;
let mut trig = 1;
let mut vol = -60.0;
let mut other = false;
let x = 0.0;
let y: f64 = never();
let fx = select other {
    false => [audio::effect::panning(#pan: &x)],
    true => [audio::effect::panning(#pan: &y)]
};
let eng = select on_ {
    true => audio::open(#backend: `Default, #volume: vol, #effects: fx, trig),
    false => never()
};
let show = |r| select r { error as _ => "err", _ => "ok" };
let mut asked: string = never();
println("[asked]:[show(asked ~! eng)]");
seq {
    until show(live(eng)) == "ok";
    asked <- "open";
    until live(asked) == "open";
    trig <- 2;
    until live(trig) == 2;
    { other <- true; trig <- 3 };
    until live(trig) == 3;
    asked <- "waiting";
    until live(asked) == "waiting";
    on_ <- false;
    sys::time::timer(duration:200.ms, false);
    on_ <- true;
    sys::time::timer(duration:200.ms, false);
    asked <- "awake";
    sys::time::timer(duration:50.ms, false);
    vol <- math::nan;
    sys::time::timer(duration:50.ms, false);
    asked <- "nan";
    sys::time::timer(duration:50.ms, false);
    { vol <- -60.0; other <- false };
    until live(vol) == -60.0 && live(other) == false;
    trig <- 4;
    until show(live(eng)) == "ok";
    asked <- "reopened";
    sys::time::timer(duration:50.ms, false);
    sys::exit(0)
}
"#;
        let ran = graphix(
            dir.path(),
            prog,
            &["--no-cache"],
            &[("ALSA_CONFIG_PATH", conf.to_str().unwrap())],
        );
        assert!(
            ran.status.success(),
            "graphix failed: stdout={}\nstderr={}",
            ran.stdout,
            ran.stderr
        );
        assert_eq!(
            ran.stdout.lines().collect::<Vec<_>>(),
            vec!["open:ok", "reopened:ok"],
            "stderr={}",
            ran.stderr
        );
    }
}
