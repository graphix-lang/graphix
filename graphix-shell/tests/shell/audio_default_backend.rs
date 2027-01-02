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
    // Close stdin so the script exits cleanly regardless of outcome.
    drop(stdin);
    let status = child.wait().expect("wait graphix");
    let stderr_text = reader.join().expect("stderr reader");
    assert!(
        seen,
        "custom effect bottom was not logged while program was running; stderr:\n{stderr_text}"
    );
    assert!(status.success(), "graphix failed ({status}):\n{stderr_text}");
}

// CR claude for claude: [test-gap/low] When one of these programs goes wrong, the test
// does not fail, it hangs, and the gate with it. Each waits with `until` for the right
// answer, and neither `common::graphix` nor `cargo xtest` has a time limit. With the fix
// for audio-26 or audio-27 undone, or a loop's stream poll, or the change of `#effects`
// while opening, the test ran until I stopped it and printed nothing. Fix: a limit on the
// child in `common::graphix`, a long one as `testing::HANG_GUARD` is, that kills it and
// prints what it wrote. (audio-43)
#[cfg(target_os = "linux")]
mod linux_default_backend {
    use super::{common, fs};
    use common::graphix;
    use std::path::{Path, PathBuf};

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
}
