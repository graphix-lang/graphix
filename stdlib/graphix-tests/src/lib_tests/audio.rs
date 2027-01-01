use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, escape_path, eval_modes},
};
use netidx::subscriber::Value;

// CR claude for claude: [test-gap/medium] Most predicates here and in
// graphix-package-audio/src/test.rs are one conjunction that ends in `Bool(true)`, so a
// failure names neither the value nor the clause; design/testing.md asks for the exact
// value. Return the frames, rounded, and match them. Nothing covers a stream cancelled as
// it opens (audio-01), an unpause and a pause in one block (audio-02), a parameter that
// recovers (audio-05), a level that changes across a sleep (audio-07), a capture that
// changes without being `let mut` (audio-04), or a rate where a time is not a whole frame
// (audio-06). (audio-22)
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
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc_l = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let dc_r = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.5))$;
    let p_left = audio::play(#pan: -1.0, eng, dc_l)$;
    let p_right = audio::play(#pan: 1.0, p_left ~ eng, p_left ~ dc_r)$;
    let frames = audio::mock_render(p_right ~ eng, u32:128)$;
    let f = frames[64]$;
    math::abs(f.0 - 0.3 * math::sqrt_2) < 0.02
        && math::abs(f.1 - 0.5 * math::sqrt_2) < 0.02
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Overlapping one-shot polyphony sums signals cleanly; hard-left leaves right silent.
run!(audio_play_overlapping_polyphony, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let p1 = audio::play(#pan: -1.0, eng, dc)$;
    let p2 = audio::play(#pan: -1.0, p1 ~ eng, p1 ~ dc)$;
    let frames = audio::mock_render(p2 ~ eng, u32:128)$;
    let f = frames[64]$;
    math::abs(f.0 - 0.6 * math::sqrt_2) < 0.02 && math::abs(f.1) < 0.001
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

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
        live(shots) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Reactive `#volume` (in dB) and `#paused` on `open` update the master bus without re-emitting `Engine`.
run!(audio_open_reactive_volume_and_pause, r#"{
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
        let half = 0.8 * audio::db_to_amp(-6.0);
        math::abs((f1[200]$).0 - 0.8) < 0.02
            && math::abs((f2[200]$).0 - half) < 0.02
            && math::abs((f3[200]$).0) < 0.001
            && math::abs((f4[200]$).0 - half) < 0.02
            && live(eng_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Nested mixer tracks add dB gains and inherit parent pause without re-emitting Track handles.
run!(audio_nested_tracks_reactive_gain_and_pause, r#"{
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
        // -6 dB + -6 dB = -12 dB, then -6 dB + 0 dB = -6 dB, then paused = 0.0
        math::abs((f1[200]$).0 - audio::db_to_amp(-12.0)) < 0.02
            && math::abs((f2[200]$).0 - audio::db_to_amp(-6.0)) < 0.02
            && math::abs((f3[200]$).0) < 0.001
            && live(child_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Zero-copy sliced clip plays exact inner frames (including nested slices).
run!(audio_slice_renders_exact_frames, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    // 0..100ms = 0.2, 100..200ms = 0.6, 200..300ms = 0.9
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
    math::abs((frames[32]$).0 - 0.9) < 0.02 && audio::duration(tail) == duration:100.ms
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Stereo PCM input preserves left and right channels independently at center pan.
run!(audio_from_pcm_stereo, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let stereo = audio::from_pcm(
        #sample_rate: u32:1000,
        array::init(200, |_| (0.25, 0.75))
    )$;
    let p = audio::play(eng, stereo)$;
    let frames = audio::mock_render(p ~ eng, u32:64)$;
    let f = frames[32]$;
    math::abs(f.0 - 0.25) < 0.02 && math::abs(f.1 - 0.75) < 0.02
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Reactive `player`: plays to completion, transitions to `Stopped` automatically via mock_render.
run!(audio_player_plays_to_stopped, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clip = audio::from_pcm(#sample_rate: u32:1000, array::init(150, |_| 0.5))$;
    let status = audio::player(#fade: duration:0.s, eng, clip)$;
    seq {
        let initial_playing = status.state == `Playing && status.duration == duration:150.ms;
        let frames = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Stopped;
        initial_playing
            && math::abs((frames[50]$).0 - 0.5) < 0.02
            && math::abs((frames[220]$).0) < 0.001
            && live(status).state == `Stopped
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Reactive `player`: live `#volume` (in dB), `#paused`, `#seek`, source switch, and `null` stop.
run!(audio_player_controls_pause_seek_switch_stop, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    // Ramp from 0.0 to 1.0 over 1000 frames (1 second)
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
        // Seek halfway through the ramp (~0.5)
        seek <- duration:500.ms;
        until live(seek) == duration:500.ms;
        let f_mid = audio::mock_render(eng, u32:32)$;
        // Pause and verify silence + Paused state
        paused <- true;
        until live(paused) == true;
        let f_paused = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Paused;
        // Resume at -6 dB (~half amplitude)
        vol <- -6.0;
        paused <- false;
        until live(paused) == false;
        let f_resumed = audio::mock_render(eng, u32:256)$;
        until live(status).state == `Playing;
        // Switch source to dc (0.9 * db_to_amp(-6.0) ~= 0.451)
        src <- dc;
        until live(src) == dc;
        let f_dc = audio::mock_render(eng, u32:256)$;
        // Stop via null
        src <- null;
        until live(status).state == `Stopped;
        let f_stopped = audio::mock_render(eng, u32:256)$;
        (f_start[16]$).0 < 0.05
            && math::abs((f_mid[16]$).0 - 0.516) < 0.05
            && math::abs((f_paused[200]$).0) < 0.001
            && (f_resumed[200]$).0 > 0.30 && (f_resumed[200]$).0 < 0.43
            && math::abs((f_dc[200]$).0 - 0.9 * audio::db_to_amp(-6.0)) < 0.03
            && math::abs((f_stopped[200]$).0) < 0.001
            && live(status).duration == null
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Looping (`#loop: true` and `#loop: { start, end }`) keeps playing past clip duration;
// invalid loop regions return `AudioError`.
run!(audio_player_looping_and_validation, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    // 0..50ms = 0.2, 50..100ms = 0.8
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
    let bad_is_err = select bad { error as _ => true, _ => false };
    seq {
        until live(status).state == `Playing;
        // Render 250ms (> 2.5x clip length); after 50ms it stays in the 0.8 loop region.
        let frames = audio::mock_render(eng, u32:250)$;
        bad_is_err
            && live(status).state == `Playing
            && math::abs((frames[20]$).0 - 0.2) < 0.02
            && math::abs((frames[220]$).0 - 0.8) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Sleeping a select arm holding `audio::player` pauses playback; waking resumes it.
run!(audio_player_sleep_and_wake_in_select, r#"{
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
        math::abs((f_awake[200]$).0 - 0.7) < 0.02
            && math::abs((f_asleep[200]$).0) < 0.001
            && math::abs((f_woken[200]$).0 - 0.7) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// `play` validation errors (bad rate, pan, volume, start past end).
run!(audio_play_validation_errors, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let clip = audio::from_pcm(#sample_rate: u32:1000, [0.5, 0.5, 0.5, 0.5])$;
    let e1 = audio::play(#volume: math::nan, eng, clip);
    let e2 = audio::play(#rate: 0.0, eng, clip);
    let e3 = audio::play(#pan: math::nan, eng, clip);
    let e4 = audio::play(#start: duration:10.ms, eng, clip);
    let is_err = |r| select r { error as _ => true, _ => false };
    is_err(e1) && is_err(e2) && is_err(e3) && is_err(e4)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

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
            let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let eng_stream = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
            let loaded = audio::load("{path_str}")$;
            let raw = sys::fs::read_all_bin("{path_str}")$;
            let decoded = audio::decode(raw)$;
            let bad_load = audio::load("{missing_str}");
            let bad_decode = audio::decode(buffer::from_string("not a wav"));
            let is_err = |r| select r {{ error as _ => true, _ => false }};
            let p_load = audio::play(eng, loaded)$;
            let st_file = audio::player(#fade: duration:0.s, eng_stream, `File("{path_str}"))$;
            let st_bytes = audio::player(#fade: duration:0.s, eng_stream, `Bytes(raw))$;
            let bad_stream = audio::player(eng_stream, `File("{missing_str}"));
            seq {{
                let f = audio::mock_render(p_load ~ eng, u32:64)$;
                let load_ok = audio::sample_rate(loaded) == u32:1000
                    && audio::duration(loaded) == duration:200.ms
                    && audio::duration(decoded) == duration:200.ms
                    && math::abs((f[32]$).0 - 0.5) < 0.03;
                let stream_ok = st_file.state == `Playing
                    && st_file.duration == duration:200.ms
                    && st_bytes.state == `Playing
                    && st_bytes.duration == duration:200.ms;
                load_ok
                    && stream_ok
                    && is_err(bad_load)
                    && is_err(bad_decode)
                    && is_err(bad_stream)
            }}
        }}"#
    );
    let val = eval_modes(&code, crate::TEST_REGISTER).await?;
    assert_eq!(val, Ok(Value::Bool(true)));
    Ok(())
}

// Custom JIT-compiled DSP effect with state and live `&param` tuning.
run!(audio_custom_effect_lowpass_and_waveshaper, r#"{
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
        let w1 = math::tanh(0.5);
        let w2 = math::tanh(2.0);
        math::abs((f1[200]$).0 - w1) < 0.01
            && math::abs((f1[200]$).1 - w1) < 0.01
            && math::abs((f2[200]$).0 - w2) < 0.01
            && math::abs((f2[200]$).1 - w2) < 0.01
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

// Warm program image preserves CustomEffectNode's resolved `process_type` (even for
// a polymorphic callback) and runs identically to cold start.
#[tokio::test]
async fn warm_image_roundtrips_audio_custom_effect() -> Result<()> {
    use graphix_compiler::{expr::Load, rt::RegistrationImage};
    use graphix_package_core::testing::{TestCtx, config, next_update};
    use tokio::sync::{mpsc, oneshot};

    let program = r#"{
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
        math::abs((f[128]$).0 - 0.2) < 0.01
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
    assert_eq!(cold, Value::Bool(true));
    ctx.shutdown().await;

    let (tx, mut rx) = mpsc::channel(16);
    let warm_cfg = config(tx, crate::TEST_REGISTER, vec![], |_| {})?
        .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(warm_cfg).await?;
    assert!(ctx.rt.env_stats().await?.restored, "warm run must restore image");
    let compiled = ctx.rt.program().await?.expect("program restored");
    let warm = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    assert_eq!(warm, Value::Bool(true));
    ctx.shutdown().await;
    Ok(())
}
