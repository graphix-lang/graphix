use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, escape_path, eval_modes, prints},
};

/// Build a valid 16-bit PCM WAV file in memory (mono or stereo).
fn make_pcm16_wav(sample_rate: u32, channels: u16, samples: &[i16]) -> Vec<u8> {
    let data_bytes = (samples.len() * 2) as u32;
    let riff_size = 36 + data_bytes;
    let byte_rate = sample_rate * channels as u32 * 2;
    let block_align = channels * 2;
    let mut out = Vec::with_capacity(44 + data_bytes as usize);
    out.extend_from_slice(b"RIFF");
    out.extend_from_slice(&riff_size.to_le_bytes());
    out.extend_from_slice(b"WAVE");
    out.extend_from_slice(b"fmt ");
    out.extend_from_slice(&16u32.to_le_bytes());
    out.extend_from_slice(&1u16.to_le_bytes()); // PCM
    out.extend_from_slice(&channels.to_le_bytes());
    out.extend_from_slice(&sample_rate.to_le_bytes());
    out.extend_from_slice(&byte_rate.to_le_bytes());
    out.extend_from_slice(&block_align.to_le_bytes());
    out.extend_from_slice(&16u16.to_le_bytes());
    out.extend_from_slice(b"data");
    out.extend_from_slice(&data_bytes.to_le_bytes());
    for &s in samples {
        out.extend_from_slice(&s.to_le_bytes());
    }
    out
}

// Constant-power panning: hard-left (-1.0) puts `amp * sqrt(2)` on left and 0 on right;
// mixing a hard-left and hard-right voice fills both channels independently.
run!(audio_play_mix_and_panning, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc_l = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let dc_r = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.5))$;
    let p_left = audio::play(#pan: -1.0, eng, dc_l)$;
    let p_right = audio::play(#pan: 1.0, p_left ~ eng, p_left ~ dc_r)$;
    let frames = audio::mock_render(p_right ~ eng, u32:128)$;
    let f = frames[64]$;
    (q(f.0), q(f.1))
}"#, prints("[i64:42, i64:71]"); FuseExpect::Jit);

// Overlapping one-shot polyphony sums signals cleanly; hard-left leaves right silent.
run!(audio_play_overlapping_polyphony, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let p1 = audio::play(#pan: -1.0, eng, dc)$;
    let p2 = audio::play(#pan: -1.0, p1 ~ eng, p1 ~ dc)$;
    let frames = audio::mock_render(p2 ~ eng, u32:128)$;
    let f = frames[64]$;
    (q(f.0), q(f.1))
}"#, prints("[i64:85, i64:0]"); FuseExpect::Jit);

// Moving standing parameters (`#pan`, `#volume`) on `audio::play` never triggers extra shots.
run!(audio_play_standing_params_do_not_retrigger, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.5))$;
    let mut pan = -1.0;
    let mut trig = never();
    let played = audio::play(#pan: pan, eng, trig ~ dc)$;
    let shots = count(played);
    seq {
        trig <- null;
        until live(shots) == 1;
        pan <- 0.0;
        until live(pan) == 0.0;
        pan <- 1.0;
        until live(pan) == 1.0;
        live(shots)
    }
}"#, prints("i64:1"); FuseExpect::Jit);

// Reactive `#volume` (in dB) and `#paused` on `open` update the master bus without re-emitting `Engine`.
run!(audio_open_reactive_volume_and_pause, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let mut vol = 0.0;
    let mut paused = false;
    let eng = audio::open(
        #backend: `Mock(u32:1000),
        #volume: vol,
        #paused: paused,
        #fade: duration:0.s,
        null
    )$;
    let eng_fires = count(eng);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 0.8))$;
    let started = audio::play(eng, dc)$;
    seq {
        let f1 = audio::mock_render(started ~ eng, u32:256)$;
        vol <- -6.0;
        until live(vol) == -6.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        paused <- true;
        until live(paused) == true;
        let f3 = audio::mock_render(eng, u32:256)$;
        paused <- false;
        until live(paused) == false;
        let f4 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f2[200]$).0), q((f3[200]$).0), q((f4[200]$).0), live(eng_fires))
    }
}"#, prints("[i64:80, i64:40, i64:0, i64:40, i64:1]"); FuseExpect::Jit);

// Nested mixer tracks add dB gains and inherit parent pause without re-emitting Track handles.
run!(audio_nested_tracks_reactive_gain_and_pause, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut parent_paused = false;
    let mut child_vol = -6.0;
    let parent = audio::track(#volume: -6.0, #paused: parent_paused, #fade: duration:0.s, eng)$;
    let child = audio::track(#volume: child_vol, #fade: duration:0.s, parent)$;
    let child_fires = count(child);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 1.0))$;
    let started = audio::play(child, dc)$;
    seq {
        let f1 = audio::mock_render(started ~ eng, u32:256)$;
        child_vol <- 0.0;
        until live(child_vol) == 0.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        parent_paused <- true;
        until live(parent_paused) == true;
        let f3 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f2[200]$).0), q((f3[200]$).0), live(child_fires))
    }
}"#, prints("[i64:25, i64:50, i64:0, i64:1]"); FuseExpect::Jit);

// Zero-copy sliced clip plays exact inner frames (including nested slices).
run!(audio_slice_renders_exact_frames, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let pcm = array::init(300, |i| select i {
        n if n < 100 => 0.2,
        n if n < 200 => 0.6,
        _ => 0.9
    });
    let full = audio::from_pcm(#sample_rate: u32:1000, pcm)$;
    let mid = audio::slice(#start: duration:100.ms, #end: duration:300.ms, full)$;
    let tail = audio::slice(#start: duration:100.ms, mid)$;
    let p = audio::play(eng, tail)$;
    let frames = audio::mock_render(p ~ eng, u32:64)$;
    (q((frames[32]$).0), audio::duration(tail) == duration:100.ms)
}"#, prints("[i64:90, true]"); FuseExpect::Jit);

// Stereo PCM input preserves left and right channels independently at center pan.
run!(audio_from_pcm_stereo, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let stereo = audio::from_pcm(
        #sample_rate: u32:1000,
        array::init(200, |_| (0.25, 0.75))
    )$;
    let p = audio::play(eng, stereo)$;
    let frames = audio::mock_render(p ~ eng, u32:64)$;
    let f = frames[32]$;
    (q(f.0), q(f.1))
}"#, prints("[i64:25, i64:75]"); FuseExpect::Jit);

// Reactive `player`: plays to completion, transitions to `Stopped` automatically via mock_render.
run!(audio_player_plays_to_stopped, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clip = audio::from_pcm(#sample_rate: u32:1000, array::init(150, |_| 0.5))$;
    let status = audio::player(#fade: duration:0.s, eng, clip)$;
    seq {
        let init_state = status.state;
        let init_dur = status.duration == duration:150.ms;
        let frames = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Stopped;
        (init_state, init_dur, q((frames[50]$).0), q((frames[220]$).0), live(status).state)
    }
}"#, prints(r#"["Playing", true, i64:50, i64:0, "Stopped"]"#); FuseExpect::Jit);

// Reactive `player`: live `#volume` (in dB), `#paused`, `#seek`, source switch, and `null` stop.
run!(audio_player_controls_pause_seek_switch_stop, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let ramp = audio::from_pcm(#sample_rate: u32:1000, array::init(1000, |i| cast<f64>(i)$ / 1000.0))$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(500, |_| 0.9))$;
    let mut vol = 0.0;
    let mut paused = false;
    let mut seek: [duration, null] = null;
    let mut src: [audio::Source, null] = ramp;
    let status = audio::player(
        #volume: vol,
        #paused: paused,
        #seek: seek,
        #fade: duration:0.s,
        #progress: duration:10.ms,
        eng,
        src
    )$;
    seq {
        until live(status).state == `Playing;
        let f_start = audio::mock_render(eng, u32:32)$;
        seek <- duration:500.ms;
        until live(seek) == duration:500.ms;
        let f_mid = audio::mock_render(eng, u32:32)$;
        paused <- true;
        until live(paused) == true;
        let f_paused = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Paused;
        vol <- -6.0;
        paused <- false;
        until live(paused) == false;
        let f_resumed = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Playing;
        src <- dc;
        until live(src) == dc;
        let f_dc = audio::mock_render(eng, u32:256)$;
        src <- null;
        until live(status).state == `Stopped;
        let f_stopped = audio::mock_render(eng, u32:256)$;
        (
            q((f_start[16]$).0),
            q((f_mid[16]$).0),
            q((f_paused[200]$).0),
            q((f_resumed[200]$).0),
            q((f_dc[200]$).0),
            q((f_stopped[200]$).0),
            live(status).duration == null
        )
    }
}"#, prints("[i64:2, i64:51, i64:0, i64:37, i64:45, i64:0, true]"); FuseExpect::Jit);

// Looping (`#loop: true` and `#loop: { start, end }`) keeps playing past clip duration;
// invalid loop regions return `AudioError`.
run!(audio_player_looping_and_validation, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clip = audio::from_pcm(#sample_rate: u32:1000, array::init(100, |i| select i < 50 {
        true => 0.2,
        false => 0.8
    }))$;
    let status = audio::player(
        #loop: { start: duration:50.ms, end: duration:100.ms },
        #fade: duration:0.s,
        eng,
        clip
    )$;
    let bad = audio::player(
        #loop: { start: duration:80.ms, end: duration:20.ms },
        eng,
        clip
    );
    seq {
        until live(status).state == `Playing;
        let frames = audio::mock_render(eng, u32:250)$;
        (err_msg(bad), live(status).state, q((frames[20]$).0), q((frames[220]$).0))
    }
}"#, prints(r#"["loop region must have start < end", "Playing", i64:20, i64:80]"#); FuseExpect::Jit);

// Sleeping a select arm holding `audio::player` pauses playback; waking resumes it.
run!(audio_player_sleep_and_wake_in_select, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(1000, |_| 0.7))$;
    let mut active = true;
    let status = select active {
        k@ true => audio::player(#loop: true, #fade: duration:0.s, eng, once(k) ~ dc)$,
        false => never()
    };
    seq {
        until live(status).state == `Playing;
        let f_awake = audio::mock_render(eng, u32:256)$;
        active <- false;
        until live(active) == false;
        let f_asleep = audio::mock_render(eng, u32:256)$;
        active <- true;
        until live(active) == true;
        let f_woken = audio::mock_render(eng, u32:256)$;
        (q((f_awake[200]$).0), q((f_asleep[200]$).0), q((f_woken[200]$).0))
    }
}"#, prints("[i64:70, i64:0, i64:70]"); FuseExpect::Jit);

// `play` validation errors (bad rate, huge rate, pan, volume, start past end).
run!(audio_play_validation_errors, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let clip = audio::from_pcm(#sample_rate: u32:1000, [0.5, 0.5, 0.5, 0.5])$;
    (
        err_msg(audio::play(#volume: math::nan, eng, clip)),
        err_msg(audio::play(#volume: 1e39, eng, clip)),
        err_msg(audio::play(#rate: 0.0, eng, clip)),
        err_msg(audio::play(#rate: 1e17, eng, clip)),
        err_msg(audio::play(#pan: math::nan, eng, clip)),
        err_msg(audio::play(#start: duration:10.ms, eng, clip))
    )
}"#, prints(r#"["volume (dB) must be finite and <= 200 dB", "volume (dB) must be finite and <= 200 dB", "rate must be a finite number in (0.0, 1024]", "rate must be a finite number in (0.0, 1024]", "pan must be a finite number", "start position exceeds sound duration"]"#); FuseExpect::Jit);

// Load, decode, and stream a real WAV file from disk and from bytes (including error paths).
#[tokio::test(flavor = "current_thread")]
async fn audio_wav_load_decode_and_stream() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let wav_path = dir.path().join("tone.wav");
    let samples: Vec<i16> = vec![16384; 200]; // ~0.5 amplitude at 1000 Hz => 200ms
    let wav_bytes = make_pcm16_wav(1000, 1, &samples);
    std::fs::write(&wav_path, &wav_bytes)?;
    let path_str = escape_path(wav_path.display());
    let missing_str = escape_path(dir.path().join("missing.wav").display());

    let code = format!(
        r#"{{
            let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
            let is_err = |r| select r {{ error as _ => true, _ => false }};
            let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let eng_stream = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let loaded = audio::load("{path_str}")$;
            let raw = sys::fs::read_all_bin("{path_str}")$;
            let decoded = audio::decode(raw)$;
            let bad_load = audio::load("{missing_str}");
            let bad_decode = audio::decode(buffer::from_string("not a wav"));
            let p_load = audio::play(eng, loaded)$;
            let st_file = audio::player(#fade: duration:0.s, eng_stream, `File("{path_str}"))$;
            let st_bytes = audio::player(#fade: duration:0.s, eng_stream, `Bytes(raw))$;
            let bad_stream = audio::player(eng_stream, `File("{missing_str}"));
            seq {{
                let f = audio::mock_render(p_load ~ eng, u32:64)$;
                (
                    audio::sample_rate(loaded),
                    audio::duration(loaded) == duration:200.ms,
                    audio::duration(decoded) == duration:200.ms,
                    q((f[32]$).0),
                    st_file.state,
                    st_file.duration == duration:200.ms,
                    st_bytes.state,
                    st_bytes.duration == duration:200.ms,
                    is_err(bad_load),
                    is_err(bad_decode),
                    is_err(bad_stream)
                )
            }}
        }}"#
    );
    let val = eval_modes(&code, crate::TEST_REGISTER).await?;
    assert_eq!(
        val.map(|v| v.to_string()),
        Ok(r#"[u32:1000, true, true, i64:50, "Playing", true, "Playing", true, true, true, true]"#
            .to_string())
    );
    Ok(())
}

// Cancelling an in-flight stream open via `src <- null`
// or sleeping the arm must never start playback after the decode finishes.
#[tokio::test(flavor = "current_thread")]
async fn audio_stream_cancel_on_source_null_and_arm_sleep() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let wav_path = dir.path().join("tone.wav");
    let samples: Vec<i16> = vec![16384; 2000]; // ~0.5 amplitude at 1000 Hz
    std::fs::write(&wav_path, make_pcm16_wav(1000, 1, &samples))?;
    let path_str = escape_path(wav_path.display());

    let code = format!(
        r#"{{
            let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
            let eng1 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let mut src: [audio::Source, null] = never();
            let st1 = audio::player(#loop: true, #fade: duration:0.s, eng1, src)$;

            let eng2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let mut tab: [`Music, `Other] = `Other;
            let st2 = select tab {{
                k@ `Music => audio::player(#loop: true, #fade: duration:0.s, eng2, k ~ `File("{path_str}"))$,
                `Other => never()
            }};
            let _ = st2;

            seq {{
                src <- `File("{path_str}");
                src <- null;
                tab <- `Music;
                tab <- `Other;
                sys::time::timer(duration:150.ms, false);
                let _ = audio::mock_render(eng1, u32:512)$;
                let f1 = audio::mock_render(eng1, u32:512)$;
                let _ = audio::mock_render(eng2, u32:512)$;
                let f2 = audio::mock_render(eng2, u32:512)$;
                (live(st1).state, q((f1[400]$).0), q((f2[400]$).0))
            }}
        }}"#
    );
    let val = eval_modes(&code, crate::TEST_REGISTER).await?;
    assert_eq!(
        val.map(|v| v.to_string()),
        Ok(r#"["Stopped", i64:0, i64:0]"#.to_string())
    );
    Ok(())
}

// Unpause followed by pause within one audio block
// must leave Player, Track, Engine master, and a woken-then-slept Player paused.
run!(audio_unpause_then_pause_in_one_block, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng_p = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 1.0))$;
    let mut p_paused = true;
    let st_p = audio::player(#loop: true, #paused: p_paused, #fade: duration:0.s, eng_p, dc)$;

    let eng_t = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut t_paused = true;
    let tr = audio::track(#paused: t_paused, #fade: duration:0.s, eng_t)$;
    let p_t = audio::play(tr, dc)$;

    let mut m_paused = true;
    let eng_m = audio::open(#backend: `Mock(u32:1000), #paused: m_paused, #fade: duration:0.s, null)$;
    let p_m = audio::play(eng_m, dc)$;

    let eng_s = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut active = true;
    let st_s = select active {
        k@ true => audio::player(#loop: true, #fade: duration:0.s, eng_s, once(k) ~ dc)$,
        false => never()
    };

    seq {
        let _ = audio::mock_render(eng_p, u32:256)$;
        let _ = audio::mock_render(p_t ~ eng_t, u32:256)$;
        let _ = audio::mock_render(p_m ~ eng_m, u32:256)$;
        until live(st_s).state == `Playing;
        active <- false;
        until live(active) == false;
        let _ = audio::mock_render(eng_s, u32:256)$;

        p_paused <- false;
        p_paused <- true;
        t_paused <- false;
        t_paused <- true;
        m_paused <- false;
        m_paused <- true;
        active <- true;
        active <- false;
        until live(p_paused) == true
            && live(t_paused) == true
            && live(m_paused) == true
            && live(active) == false;

        let _ = audio::mock_render(eng_p, u32:512)$;
        let cp = audio::mock_render(eng_p, u32:512)$;
        until live(st_p).state == `Paused;
        let _ = audio::mock_render(eng_t, u32:512)$;
        let ct = audio::mock_render(eng_t, u32:512)$;
        let _ = audio::mock_render(eng_m, u32:512)$;
        let cm = audio::mock_render(eng_m, u32:512)$;
        let _ = audio::mock_render(eng_s, u32:512)$;
        let cs = audio::mock_render(eng_s, u32:512)$;
        (
            live(st_p).state,
            q((cp[400]$).0),
            q((ct[400]$).0),
            q((cm[400]$).0),
            q((cs[400]$).0)
        )
    }
}"#, prints(r#"["Paused", i64:0, i64:0, i64:0, i64:0]"#); FuseExpect::Jit);

// Recovering an out-of-range live parameter restores
// handles and status on Open, Track, Send, Clock, and Player.
run!(audio_live_param_recovery_restores_handles_and_status, r#"{
    let is_ok = |r| select r { error as _ => false, _ => true };
    let mut open_vol = 0.0;
    let eng_r = audio::open(#backend: `Mock(u32:1000), #volume: open_vol, #fade: duration:0.s, null);
    let eng = once(eng_r$);

    let mut mix = 1.0;
    let tr_r = audio::track(#fade: duration:0.s, #effects: [audio::effect::filter(#mix: &mix)], eng);
    let mut send_vol = 0.0;
    let sn_r = audio::send(#volume: send_vol, #fade: duration:0.s, eng);
    let mut hz = 2.0;
    let clk_r = audio::clock(#speed: `Hz(hz), eng);

    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(1000, |_| 1.0))$;
    let mut pl_vol = 0.0;
    let st_r = audio::player(#loop: true, #volume: pl_vol, #fade: duration:0.s, eng, dc);

    let mut trig: i64 = never();
    let shots = count(audio::play(tr_r$, trig ~ dc)$);

    seq {
        until is_ok(live(eng_r))
            && is_ok(live(tr_r))
            && is_ok(live(sn_r))
            && is_ok(live(clk_r))
            && is_ok(live(st_r));
        trig <- 1;
        until live(shots) == 1;

        open_vol <- math::nan;
        mix <- 1.5;
        send_vol <- math::nan;
        hz <- -1.0;
        pl_vol <- math::nan;
        until !is_ok(live(eng_r))
            && !is_ok(live(tr_r))
            && !is_ok(live(sn_r))
            && !is_ok(live(clk_r))
            && !is_ok(live(st_r));

        open_vol <- -6.0;
        mix <- 0.5;
        send_vol <- -6.0;
        hz <- 4.0;
        pl_vol <- -6.0;
        until is_ok(live(eng_r))
            && is_ok(live(tr_r))
            && is_ok(live(sn_r))
            && is_ok(live(clk_r))
            && is_ok(live(st_r));

        trig <- 2;
        until live(shots) == 2;
        (live(shots), live(st_r)$.state)
    }
}"#, prints(r#"[i64:2, "Playing"]"#); FuseExpect::Jit);

// Rounding durations to nearest frame accepts
// `audio::duration(s)` as `#end` for every length at 44.1 kHz in slice & loop.
run!(audio_slice_and_loop_round_fractional_frames_at_44100, r#"{
    let eng = audio::open(#backend: `Mock(u32:44100), #fade: duration:0.s, null)$;
    let bad = array::filter_map(array::init(200, |i| i + 1000), |n| {
        let s = audio::from_pcm(#sample_rate: u32:44100, array::init(n, |_| 0.5))$;
        select audio::slice(#start: duration:0.s, #end: audio::duration(s), s) {
            error as e => `Keep(e),
            _ => null
        }
    });
    let clip = audio::from_pcm(#sample_rate: u32:44100, array::init(1000, |_| 0.5))$;
    let st = audio::player(
        #loop: { start: duration:0.s, end: audio::duration(clip) },
        #fade: duration:0.s,
        eng,
        clip
    )$;
    (array::len(bad), st.state)
}"#, prints(r#"[i64:0, "Playing"]"#); FuseExpect::Jit);

// Levels (`#volume`, `&effect`, `#speed`) that change
// while a select arm sleeps apply immediately at the wake (`Tag::MOVED`).
run!(audio_levels_moved_across_sleep_apply_on_wake, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng1 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let eng2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut active = true;
    let mut p_vol = 0.0;
    let mut t_vol = 0.0;
    let mut eff = 0.0;
    let st = select active {
        k@ true => audio::player(#loop: true, #volume: p_vol, #fade: duration:0.s, eng1, once(k) ~ dc)$,
        false => never()
    };
    let tr = select active {
        k@ true => audio::track(
            #volume: t_vol,
            #fade: duration:0.s,
            #effects: [audio::effect::volume(#volume: &eff)],
            once(k) ~ eng2
        )$,
        false => never()
    };
    let p = audio::play(once(tr), once(tr) ~ dc)$;
    seq {
        until live(st).state == `Playing;
        let a1 = audio::mock_render(eng1, u32:256)$;
        let a2 = audio::mock_render(p ~ eng2, u32:256)$;
        active <- false;
        until live(active) == false;
        p_vol <- -20.0;
        t_vol <- -20.0;
        eff <- -20.0;
        until live(p_vol) == -20.0 && live(t_vol) == -20.0 && live(eff) == -20.0;
        active <- true;
        until live(active) == true;
        let b1 = audio::mock_render(eng1, u32:512)$;
        let b2 = audio::mock_render(eng2, u32:512)$;
        (q((a1[200]$).0), q((b1[400]$).0), q((a2[200]$).0), q((b2[400]$).0))
    }
}"#, prints("[i64:100, i64:10, i64:100, i64:1]"); FuseExpect::Jit);

// `open`, `track`, and `player` born with invalid levels recover when fixed,
// and re-triggering `open` while `#volume` is invalid reopens once `#volume`
// becomes valid with live effects.
run!(audio_born_bad_and_retrigger_while_bad_recover, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let mut vol = math::nan;
    let eng_bad = audio::open(#backend: `Mock(u32:1000), #volume: vol, #fade: duration:0.s, null);
    let good = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut pvol = math::nan;
    let st_bad = audio::player(#loop: true, #volume: pvol, #fade: duration:0.s, good, dc);
    let mut tvol = math::nan;
    let tr_bad = audio::track(#volume: tvol, #fade: duration:0.s, good);

    let mut rvol = 0.0;
    let mut rg = 0.0;
    let mut trig = 1;
    let eng_r = audio::open(
        #backend: `Mock(u32:1000),
        #volume: rvol,
        #fade: duration:0.s,
        #effects: [audio::effect::volume(#volume: &rg)],
        trig
    );
    let is_ok = |r| select r { error as _ => false, _ => true };

    seq {
        until !is_ok(live(eng_bad)) && !is_ok(live(st_bad)) && !is_ok(live(tr_bad)) && is_ok(live(eng_r));
        { vol <- 0.0; pvol <- 0.0; tvol <- 0.0 };
        until is_ok(live(eng_bad)) && is_ok(live(st_bad)) && is_ok(live(tr_bad));

        rvol <- math::nan;
        until !is_ok(live(eng_r));
        trig <- 2;
        until live(trig) == 2;
        rvol <- 0.0;
        until is_ok(live(eng_r));
        rg <- -20.0;
        until live(rg) == -20.0;
        let p = audio::play(live(eng_r)$, dc)$;
        let _ = audio::mock_render(p ~ live(eng_r)$, u32:512)$;
        let c = audio::mock_render(live(eng_r)$, u32:512)$;
        (is_ok(live(tr_bad)), is_ok(live(eng_bad)), live(st_bad)$.state, q((c[400]$).0))
    }
}"#, prints(r#"[true, true, "Playing", i64:10]"#); FuseExpect::Jit);

// A player arm waking while another argument is bottom still resumes once
// that argument returns.
run!(audio_player_waking_while_arg_bottom_resumes_on_return, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut on_ = true;
    let mut have = true;
    let vol = select have { true => 0.0, false => never() };
    let st = select on_ {
        k@ true => audio::player(
            #loop: true,
            #volume: vol,
            #fade: duration:0.s,
            eng,
            once(k) ~ dc
        )$.state,
        false => never()
    };
    seq {
        until live(st) == `Playing;
        let _ = audio::mock_render(eng, u32:256)$;
        on_ <- false;
        until live(on_) == false;
        let _ = audio::mock_render(eng, u32:512)$;
        have <- false;
        until live(have) == false;
        on_ <- true;
        until live(on_) == true;
        have <- true;
        until live(have) == true;
        let _ = audio::mock_render(eng, u32:512)$;
        let d = audio::mock_render(eng, u32:512)$;
        (q((d[400]$).0), live(st))
    }
}"#, prints(r#"[i64:100, "Playing"]"#); FuseExpect::Jit);

// A stream (valid or failing) that finishes opening while another argument is
// bottom reports its status or error once that argument returns.
#[tokio::test]
async fn audio_stream_finishing_while_arg_bottom_reports_on_return() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let wav_path = dir.path().join("tone.wav");
    let samples: Vec<i16> = vec![16384; 2000];
    std::fs::write(&wav_path, make_pcm16_wav(1000, 1, &samples))?;
    let path_str = escape_path(wav_path.display());

    let code = format!(
        r#"{{
            let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let mut have = true;
            let mut go = false;
            let pan = select have {{ true => 0.0, false => never() }};
            let mut src: [null, audio::Source] = never();
            let st1 = audio::player(#loop: true, #pan, #fade: duration:0.s, eng, src);
            let mut bad: [null, audio::Source] = never();
            let st2 = audio::player(#loop: true, #pan, #fade: duration:0.s, eng, bad);
            let show = |r| select r {{
                error as e => select e.0 {{ `AudioError(_) => "err" }},
                s => "[s.state]"
            }};
            seq {{
                {{ src <- `File("{path_str}"); bad <- `File("/nonexistent_audio_30.wav"); go <- true }};
                until live(go);
                have <- false;
                until live(have) == false;
                sys::time::timer(duration:200.ms, false);
                have <- true;
                until show(live(st1)) == "`Playing" && show(live(st2)) == "err";
                (show(live(st1)), show(live(st2)))
            }}
        }}"#
    );
    let val = eval_modes(&code, crate::TEST_REGISTER).await?;
    assert_eq!(val.map(|v| v.to_string()), Ok(r#"["`Playing", "err"]"#.to_string()));
    Ok(())
}

// Custom JIT-compiled DSP effect with state and live `&param` tuning.
run!(audio_custom_effect_lowpass_and_waveshaper, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut drive = 1.0;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(
            #state: 0.0,
            #param: &drive,
            |prev, drv, l, r, _| {
                let y = 0.5 * (prev + math::tanh(l * drv));
                (y, y, math::tanh(r * drv))
            }
        )],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 0.5))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        drive <- 4.0;
        until live(drive) == 4.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f1[200]$).1), q((f2[200]$).0), q((f2[200]$).1))
    }
}"#, prints("[i64:46, i64:46, i64:96, i64:96]"); FuseExpect::Jit; jit_only);

// Warm program image preserves CustomEffectNode's resolved `process_type` (even for
// a polymorphic callback) and runs identically to cold start.
#[tokio::test]
async fn warm_image_roundtrips_audio_custom_effect() -> Result<()> {
    use graphix_compiler::{expr::Load, rt::RegistrationImage};
    use graphix_package_core::testing::{TestCtx, config, next_update};
    use tokio::sync::{mpsc, oneshot};

    let program = r#"{
        let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
        let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
        let gain = |s, g, l, r, _| (s, l * g, r * g);
        let mut g = 0.25;
        let tr = audio::track(
            #fade: duration:0.s,
            #effects: [audio::effect::custom(#state: 0.0, #param: &g, gain)],
            eng
        )$;
        let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(512, |_| 0.8))$;
        let p = audio::play(tr, dc)$;
        let f = audio::mock_render(p ~ eng, u32:256)$;
        (q((f[128]$).0), q((f[128]$).1))
    }"#;

    let (tx, mut rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cold_cfg = config(tx, crate::TEST_REGISTER, vec![], |_| {})?
        .program(Load::Text(program.into()))
        .registration(RegistrationImage::save(reg_tx))
        .program_image(prog_tx);
    let ctx = TestCtx::start(cold_cfg).await?;
    let image = prog_rx.await??.image;
    let compiled = ctx.rt.program().await?.expect("program compiled");
    let cold = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    assert_eq!(cold.to_string(), "[i64:20, i64:20]");
    ctx.shutdown().await;

    let (tx, mut rx) = mpsc::channel(16);
    let warm_cfg = config(tx, crate::TEST_REGISTER, vec![], |_| {})?
        .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(warm_cfg).await?;
    assert!(ctx.rt.env_stats().await?.restored, "warm run must restore image");
    let compiled = ctx.rt.program().await?.expect("program restored");
    let warm = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    assert_eq!(warm.to_string(), "[i64:20, i64:20]");
    ctx.shutdown().await;
    Ok(())
}
