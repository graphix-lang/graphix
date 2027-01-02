use crate::types::{
    AudioError, ClockSpeedSpec, EasingSpec, LoopSpec, MAX_DB, MAX_RATE,
    duration_to_frame, validate_db, validate_mix, validate_pan, validate_rate,
};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints, refused},
};
use kira::Decibels;
use netidx_value::Value;
use std::time::Duration;

#[test]
fn validate_db_bounds() {
    assert_eq!(validate_db(0.0).unwrap(), Decibels::IDENTITY);
    assert_eq!(validate_db(-60.0).unwrap(), Decibels::SILENCE);
    assert_eq!(validate_db(-120.0).unwrap(), Decibels::SILENCE);
    assert!((validate_db(-6.0).unwrap().0 - (-6.0)).abs() < 1e-5);
    assert!((validate_db(6.0).unwrap().0 - 6.0).abs() < 1e-5);
    assert_eq!(validate_db(MAX_DB).unwrap().0, MAX_DB as f32);
    assert!(validate_db(MAX_DB + 1.0).is_err());
    assert!(validate_db(1e39).is_err());
    assert!(validate_db(f64::NAN).is_err());
    assert!(validate_db(f64::INFINITY).is_err());
    assert!(validate_db(f64::NEG_INFINITY).is_err());
}

#[test]
fn rate_pan_mix_easing_clock_validation() {
    assert_eq!(validate_rate(1.5).unwrap().0, 1.5);
    assert_eq!(validate_rate(MAX_RATE).unwrap().0, MAX_RATE);
    assert!(validate_rate(MAX_RATE + 1.0).is_err());
    assert!(validate_rate(1e17).is_err());
    assert!(validate_rate(0.0).is_err());
    assert!(validate_rate(-1.0).is_err());
    assert!(validate_rate(f64::NAN).is_err());
    assert!(validate_rate(f64::INFINITY).is_err());

    assert_eq!(validate_pan(-2.0).unwrap().0, -1.0);
    assert_eq!(validate_pan(2.0).unwrap().0, 1.0);
    assert_eq!(validate_pan(0.25).unwrap().0, 0.25);
    assert!(validate_pan(f64::NAN).is_err());
    assert!(validate_pan(f64::NEG_INFINITY).is_err());

    assert_eq!(validate_mix(0.0).unwrap().0, 0.0);
    assert_eq!(validate_mix(1.0).unwrap().0, 1.0);
    assert!(validate_mix(-0.1).is_err());
    assert!(validate_mix(1.1).is_err());
    assert!(validate_mix(f64::NAN).is_err());

    assert!(EasingSpec::Linear.validate().is_ok());
    assert!(EasingSpec::InPowi(2).validate().is_ok());
    assert!(EasingSpec::InPowi(-1).validate().is_err());
    assert!(EasingSpec::OutPowf(2.5).validate().is_ok());
    assert!(EasingSpec::OutPowf(-0.5).validate().is_err());
    assert!(EasingSpec::InOutPowf(f64::NAN).validate().is_err());

    assert!(ClockSpeedSpec::Bpm(120.0).validate().is_ok());
    assert!(ClockSpeedSpec::Hz(10.0).validate().is_ok());
    assert!(ClockSpeedSpec::Period(Duration::from_millis(250)).validate().is_ok());
    assert!(ClockSpeedSpec::Bpm(0.0).validate().is_err());
    assert!(ClockSpeedSpec::Hz(-1.0).validate().is_err());
    assert!(ClockSpeedSpec::Hz(1e9).validate().is_err());
    assert!(ClockSpeedSpec::Period(Duration::ZERO).validate().is_err());
    assert!(ClockSpeedSpec::Period(Duration::from_nanos(1)).validate().is_err());
}

#[test]
fn loop_spec_resolution_and_fractional_frame_rounding() {
    assert!(LoopSpec::Off.resolve(1000, 0).unwrap().is_none());
    assert!(LoopSpec::All.resolve(1000, 0).is_err());
    assert!(LoopSpec::All.resolve(1000, 100).unwrap().is_some());

    let reversed = LoopSpec::Region {
        start: Duration::from_millis(60),
        end: Some(Duration::from_millis(20)),
    };
    assert!(reversed.resolve(1000, 100).is_err());

    let zero_len = LoopSpec::Region {
        start: Duration::from_millis(50),
        end: Some(Duration::from_millis(50)),
    };
    assert!(zero_len.resolve(1000, 100).is_err());

    let past_end = LoopSpec::Region {
        start: Duration::from_millis(10),
        end: Some(Duration::from_millis(200)),
    };
    assert!(past_end.resolve(1000, 100).is_err());

    let valid = LoopSpec::Region {
        start: Duration::from_millis(20),
        end: Some(Duration::from_millis(60)),
    };
    assert!(valid.resolve(1000, 100).unwrap().is_some());
    let _: AudioError = LoopSpec::All.resolve(1000, 0).unwrap_err();

    // Every length 1000..1200 at 44.1 kHz round-trips through Duration without
    // truncating a frame or overshooting `num_frames`.
    for n in 1000..1200usize {
        let d = Duration::from_secs_f64(n as f64 / 44100.0);
        assert_eq!(duration_to_frame(d, 44100, n, "end").unwrap(), n);
        let region = LoopSpec::Region { start: Duration::ZERO, end: Some(d) };
        assert!(region.resolve(44100, n).is_ok(), "len {n} failed");
    }
}

run!(db_amp_conversion_and_silence, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 1000.0))$;
    (
        q(audio::silence),
        q(audio::db_to_amp(0.0)),
        q(audio::db_to_amp(audio::silence)),
        q(audio::db_to_amp(-100.0)),
        q(audio::db_to_amp(-6.0)),
        q(audio::amp_to_db(1.0)),
        q(audio::amp_to_db(0.0)),
        q(audio::amp_to_db(-1.0)),
        q(audio::amp_to_db(0.5))
    )
}"#, prints("[i64:-60000, i64:1000, i64:0, i64:0, i64:501, i64:0, i64:-60000, i64:-60000, i64:-6021]"); FuseExpect::Jit);

run!(from_pcm_validation_errors, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    (
        err_msg(audio::from_pcm(#sample_rate: u32:0, [0.5])),
        err_msg(audio::from_pcm([])),
        err_msg(audio::from_pcm([math::nan])),
        err_msg(audio::from_pcm([(0.0, math::infinity)])),
        err_msg(audio::from_pcm([1e300]))
    )
}"#, prints(r#"["sample_rate must be > 0", "samples must not be empty", "pcm sample must be finite", "pcm sample must be finite", "pcm sample must be finite"]"#); FuseExpect::Jit);

run!(open_mock_validation_errors, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    (
        err_msg(audio::open(#backend: `Mock(u32:0), null)),
        err_msg(audio::open(#backend: `Mock(u32:44100), #volume: math::nan, null)),
        err_msg(audio::open(#backend: `Mock(u32:44100), #volume: 1e39, null))
    )
}"#, prints(r#"["mock sample_rate must be > 0", "volume (dB) must be finite and <= 200 dB", "volume (dB) must be finite and <= 200 dB"]"#); FuseExpect::Jit);

run!(slice_metadata_and_bounds, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let s = audio::from_pcm(#sample_rate: u32:1000, [
        0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0
    ])$;
    let sub = audio::slice(#start: duration:2.ms, #end: duration:8.ms, s)$;
    let nested = audio::slice(#start: duration:1.ms, #end: duration:4.ms, sub)$;
    (
        audio::sample_rate(s),
        audio::duration(s) == duration:10.ms,
        audio::duration(sub) == duration:6.ms,
        audio::duration(nested) == duration:3.ms,
        err_msg(audio::slice(#start: duration:5.ms, #end: duration:5.ms, s)),
        err_msg(audio::slice(#start: duration:0.s, #end: duration:20.ms, s))
    )
}"#, prints(r#"[u32:1000, true, true, true, "slice must have start < end", "slice end exceeds sound duration"]"#); FuseExpect::Jit);

run!(player_fade_out_smoothly_reduces_gain, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(20, |_| 1.0))$;
    let mut paused = false;
    let st = audio::player(#loop: true, #paused: paused, #fade: duration:256.ms, eng, dc)$;
    seq {
        until live(st).state == `Playing;
        let before = audio::mock_render(eng, u32:64)$;
        paused <- true;
        until live(paused) == true;
        let mid = audio::mock_render(eng, u32:128)$;
        until live(st).state == `Pausing;
        let after = audio::mock_render(eng, u32:256)$;
        until live(st).state == `Paused;
        (q((before[32]$).0), q((mid[64]$).0), q((after[200]$).0), live(st).state)
    }
}"#, prints(r#"[i64:100, i64:17, i64:0, "Paused"]"#); FuseExpect::Jit);

run!(open_and_track_in_seq_stay_unpaused_across_steps, r#"seq {
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let bus = audio::track(#volume: -6.0, eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(20, |_| 1.0))$;
    audio::play(bus, dc)$;
    let rendered = audio::mock_render(eng, u32:16)$;
    q((rendered[8]$).0)
}"#, prints("i64:50"); FuseExpect::Jit);

run!(effect_volume_and_panning_live_ref_tuning, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut gain_db = 0.0;
    let mut pan = 0.0;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [
            audio::effect::volume(#volume: &gain_db),
            audio::effect::panning(#pan: &pan)
        ],
        eng
    )$;
    let tr_fires = count(tr);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 0.8))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        gain_db <- -6.0;
        pan <- -1.0;
        until live(gain_db) == -6.0 && live(pan) == -1.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f1[200]$).1), q((f2[200]$).0), q((f2[200]$).1), live(tr_fires))
    }
}"#, prints("[i64:80, i64:80, i64:57, i64:0, i64:1]"); FuseExpect::Jit);

run!(effect_place_ref_tuning, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut cfg = { vol: 0.0, pan: 0.0 };
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [
            audio::effect::volume(#volume: &cfg.vol),
            audio::effect::panning(#pan: &cfg.pan)
        ],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(2000, |_| 0.8))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        cfg <- { cfg with vol: -6.0 };
        until live(cfg).vol == -6.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f2[200]$).0), q((f2[200]$).1))
    }
}"#, prints("[i64:80, i64:40, i64:40]"); FuseExpect::Jit);

run!(effect_filter_live_cutoff_and_mode, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let mut mode: audio::effect::FilterMode = `LowPass;
    let mut cutoff = 100.0;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::filter(#mode: &mode, #cutoff: &cutoff)],
        eng
    )$;
    let hi = audio::from_pcm(#sample_rate: u32:4000, array::init(4000, |i|
        select (i / 2) % 2 == 0 { true => 0.8, false => -0.8 }
    ))$;
    let p = audio::play(tr, hi)$;
    let peak = |frames: Array<(f64, f64)>| array::fold(
        frames,
        0.0,
        |acc, f| math::max(acc, math::abs(f.0))
    );
    seq {
        let _ = audio::mock_render(p ~ eng, u32:256)$;
        let f_lp = audio::mock_render(eng, u32:256)$;
        mode <- `HighPass;
        until live(mode) == `HighPass;
        let _ = audio::mock_render(eng, u32:256)$;
        let f_hp = audio::mock_render(eng, u32:256)$;
        (q(peak(f_lp)), q(peak(f_hp)))
    }
}"#, |v: Result<&Value>| {
    let Ok(Value::Array(arr)) = v else { return false };
    let [Value::I64(lp), Value::I64(hp)] = &**arr else { return false };
    *lp < 15 && *hp > 60
}; FuseExpect::Jit);

run!(effect_distortion_eq_and_compressor, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:4000, array::init(2000, |_| 0.8))$;

    let mut dist_kind: audio::effect::DistortionKind = `HardClip;
    let dist_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::distortion(#kind: &dist_kind, #drive: &6.0)],
        eng
    )$;
    let bad_dist = audio::track(
        #effects: [audio::effect::distortion(#drive: &-60.0)],
        eng
    );

    let eq_eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let eq_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::eq(#kind: &`LowShelf, #frequency: &500.0, #gain: &-6.0)],
        eq_eng
    )$;

    let cmp_eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let cmp_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::compressor(
            #threshold: &-12.0,
            #ratio: &4.0,
            #attack: &duration:1.ms,
            #release: &duration:10.ms
        )],
        cmp_eng
    )$;

    let p1 = audio::play(dist_tr, dc)$;
    let p2 = audio::play(eq_tr, dc)$;
    let p3 = audio::play(cmp_tr, dc)$;
    seq {
        let f_hard = audio::mock_render(p1 ~ eng, u32:256)$;
        dist_kind <- `SoftClip;
        until live(dist_kind) == `SoftClip;
        let f_soft = audio::mock_render(eng, u32:256)$;
        let f_eq = audio::mock_render(p2 ~ eq_eng, u32:512)$;
        let f_cmp = audio::mock_render(p3 ~ cmp_eng, u32:512)$;
        (
            err_msg(bad_dist),
            q((f_hard[200]$).0),
            q((f_soft[200]$).0),
            q((f_eq[450]$).0),
            q((f_cmp[450]$).0)
        )
    }
}"#, prints(r#"["distortion drive must be finite in (-60.0, 200] dB", i64:50, i64:31, i64:40, i64:34]"#); FuseExpect::Jit);

run!(effect_reverb_and_delay_with_nested_feedback, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let rev_eng = audio::open(#backend: `Mock(u32:44100), #fade: duration:0.s, null)$;
    let rev_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::reverb(#feedback: &0.8, #mix: &1.0)],
        rev_eng
    )$;
    let impulse44 = audio::from_pcm(#sample_rate: u32:44100, array::init(64, |i|
        select i == 0 { true => 1.0, false => 0.0 }
    ))$;
    let pr = audio::play(rev_tr, impulse44)$;

    let del_eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut inner_db = 0.0;
    let del_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::delay(
            #time: duration:10.ms,
            #feedback: &0.0,
            #mix: &1.0,
            #effects: [audio::effect::volume(#volume: &inner_db)]
        )],
        del_eng
    )$;
    let bad_delay_zero = audio::track(
        #effects: [audio::effect::delay(#time: duration:0.s)],
        del_eng
    );
    let bad_delay_sub_ms = audio::track(
        #effects: [audio::effect::delay(#time: duration:500.us)],
        del_eng
    );
    let impulse1k = audio::from_pcm(#sample_rate: u32:1000, array::init(4, |i|
        select i == 0 { true => 0.8, false => 0.0 }
    ))$;
    let pd = audio::play(del_tr, impulse1k)$;

    let max_abs = |frames: Array<(f64, f64)>| array::fold(
        frames,
        0.0,
        |acc, f| math::max(acc, math::max(math::abs(f.0), math::abs(f.1)))
    );
    seq {
        let _ = audio::mock_render(pr ~ rev_eng, u32:2048)$;
        let rev_tail = audio::mock_render(rev_eng, u32:2048)$;
        let d1 = audio::mock_render(pd ~ del_eng, u32:32)$;
        inner_db <- audio::silence;
        until live(inner_db) == audio::silence;
        let _ = audio::mock_render(del_eng, u32:256)$;
        let d2 = audio::mock_render(del_eng, u32:64)$;
        (
            err_msg(bad_delay_zero),
            err_msg(bad_delay_sub_ms),
            max_abs(rev_tail) > 0.001,
            q((d1[0]$).0),
            q((d1[10]$).0),
            q((d1[20]$).0),
            q(max_abs(d2))
        )
    }
}"#, prints(r#"["delay time must be >= 1ms and <= 60s", "delay time must be >= 1ms and <= 60s", true, i64:0, i64:80, i64:80, i64:0]"#); FuseExpect::Jit);

run!(effect_structural_change_refused, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let mut eng_fx = [audio::effect::volume(#volume: &0.0)];
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, #effects: eng_fx, null);
    let mut fx = [audio::effect::volume(#volume: &0.0)];
    let tr = audio::track(#fade: duration:0.s, #effects: fx, eng$);
    let mut send_fx = [audio::effect::panning(#pan: &0.0)];
    let s = audio::send(#fade: duration:0.s, #effects: send_fx, eng$);
    let mut sends: Array<(audio::Send, &f64)> = [];
    let tr_sends = audio::track(#fade: duration:0.s, #sends: sends, eng$);
    seq {
        let _ = tr$;
        let sv = s$;
        let _ = tr_sends$;
        fx <- [audio::effect::panning(#pan: &0.0)];
        until err_msg(live(tr)) != "ok";
        let e1 = err_msg(live(tr));
        send_fx <- [];
        until err_msg(live(s)) != "ok";
        let e2 = err_msg(live(s));
        sends <- [(sv, &0.0)];
        until err_msg(live(tr_sends)) != "ok";
        let e3 = err_msg(live(tr_sends));
        eng_fx <- [];
        until err_msg(live(eng)) != "ok";
        let e4 = err_msg(live(eng));
        (e1, e2, e3, e4)
    }
}"#, prints(r#"["cannot change effects structurally after creation", "cannot change effects structurally after creation", "cannot change track sends structurally after creation", "cannot change effects structurally after creation"]"#); FuseExpect::Jit);

run!(send_tracks_and_main_track_master_volume_and_effects, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let mut master_db = 0.0;
    let mut master_fx_db = 0.0;
    let eng = audio::open(
        #backend: `Mock(u32:1000),
        #volume: master_db,
        #fade: duration:0.s,
        #effects: [audio::effect::volume(#volume: &master_fx_db)],
        null
    )$;
    let other_eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let mut send_db = 0.0;
    let wet_bus = audio::send(
        #fade: duration:0.s,
        #effects: [audio::effect::panning(#pan: &1.0)],
        eng
    )$;
    let tr = audio::track(
        #volume: 0.0,
        #fade: duration:0.s,
        #sends: [(wet_bus, &send_db)],
        eng
    )$;
    let tr_fires = count(tr);
    let cross_err = audio::track(#sends: [(wet_bus, &0.0)], other_eng);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.3))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        send_db <- -6.0;
        until live(send_db) == -6.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        master_db <- -6.0;
        master_fx_db <- -6.0;
        until live(master_db) == -6.0 && live(master_fx_db) == -6.0;
        let f3 = audio::mock_render(eng, u32:256)$;
        (
            err_msg(cross_err),
            q((f1[200]$).0), q((f1[200]$).1),
            q((f2[200]$).0), q((f2[200]$).1),
            q((f3[200]$).0), q((f3[200]$).1),
            live(tr_fires)
        )
    }
}"#, prints(r#"["send track belongs to a different engine", i64:30, i64:72, i64:30, i64:51, i64:8, i64:13, i64:1]"#); FuseExpect::Jit);

run!(clock_beat_scheduling_ticks_and_cross_engine_refusal, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let other_eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let mut clk_state: audio::ClockState = `Stopped;
    let clk = audio::clock(#speed: `Hz(2.0), #state: clk_state, eng)$;
    let tick = audio::clock_ticks(clk);
    let mut sample_trig: [null, i64] = never();
    let snap = audio::clock_time(clk, sample_trig);

    let s1 = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.4))$;
    let s2 = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.8))$;
    let cross = audio::play(
        #when: `At({ clock: clk, ticks: u64:1, fraction: 0.0 }),
        other_eng,
        s1
    );

    seq {
        audio::play(#when: `At({ clock: clk, ticks: u64:1, fraction: 0.0 }), eng, s1)$;
        audio::play(#when: `At({ clock: clk, ticks: u64:2, fraction: 0.0 }), eng, s2)$;
        clk_state <- `Running;
        until live(clk_state) == `Running;
        let frames = audio::mock_render(eng, u32:1536)$;
        until live(tick).ticks >= u64:3;
        sample_trig <- 1;
        until live(snap).ticks >= u64:3;
        clk_state <- `Paused;
        until live(clk_state) == `Paused;
        let _ = audio::mock_render(eng, u32:512)$;
        sample_trig <- 2;
        until live(sample_trig) == 2;
        let paused_ticks = live(snap).ticks;
        clk_state <- `Stopped;
        until live(clk_state) == `Stopped;
        let _ = audio::mock_render(eng, u32:128)$;
        sample_trig <- 3;
        until live(sample_trig) == 3;
        let stopped_ticks = live(snap).ticks;
        (
            err_msg(cross),
            q((frames[200]$).0),
            q((frames[450]$).0),
            q((frames[700]$).0),
            q((frames[950]$).0),
            paused_ticks,
            stopped_ticks
        )
    }
}"#, prints(r#"["clock belongs to a different engine", i64:0, i64:40, i64:0, i64:80, u64:3, u64:0]"#); FuseExpect::Jit);

run!(start_time_delayed_and_after, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clk = audio::clock(#speed: `Hz(2.0), #state: `Running, eng)$;
    let s_del = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let s_aft = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.6))$;
    seq {
        audio::play(#when: `Delayed(duration:300.ms), eng, s_del)$;
        audio::play(#when: `After({ clock: clk, ticks: 2.0 }), eng, s_aft)$;
        let frames = audio::mock_render(eng, u32:1280)$;
        (
            q((frames[100]$).0),
            q((frames[350]$).0),
            q((frames[650]$).0),
            q((frames[950]$).0)
        )
    }
}"#, prints("[i64:0, i64:30, i64:0, i64:60]"); FuseExpect::Jit);

run!(start_time_delayed_after_next_beat_and_clock_tween, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clk = audio::clock(#speed: `Hz(2.0), #state: `Running, eng)$;
    let mut tr_vol = 0.0;
    let mut tr_fade: audio::Tween = duration:0.s;
    let tr = audio::track(#volume: tr_vol, #fade: tr_fade, eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(3000, |_| 0.8))$;

    seq {
        let _ = audio::mock_render(eng, u32:256)$;
        audio::play(#when: `NextBeat({ clock: clk, every: u64:2 }), tr, dc)$;
        tr_fade <- audio::tween(
            #start_time: `At({ clock: clk, ticks: u64:4, fraction: 0.0 }),
            #duration: duration:0.s,
            #easing: `OutPowf(2.0)
        );
        until live(tr_fade) != duration:0.s;
        tr_vol <- -6.0;
        until live(tr_vol) == -6.0;
        let frames = audio::mock_render(eng, u32:2560)$;
        (q((frames[200]$).0), q((frames[1200]$).0), q((frames[2200]$).0))
    }
}"#, prints("[i64:0, i64:80, i64:40]"); FuseExpect::Jit);

run!(player_when_on_launch_and_unpause, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clk = audio::clock(#speed: `Hz(2.0), #state: `Running, eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let mut paused = false;
    let mut when: audio::StartTime = `At({ clock: clk, ticks: u64:1, fraction: 0.0 });
    let st = audio::player(
        #loop: true,
        #paused: paused,
        #fade: duration:0.s,
        #when: when,
        eng,
        dc
    )$;
    seq {
        let f_before_launch = audio::mock_render(eng, u32:256)$;
        let f_launched = audio::mock_render(eng, u32:512)$;
        paused <- true;
        until live(paused) == true;
        let _ = audio::mock_render(eng, u32:256)$;
        until live(st).state == `Paused;
        when <- `At({ clock: clk, ticks: u64:3, fraction: 0.0 });
        until live(when) != `At({ clock: clk, ticks: u64:1, fraction: 0.0 });
        paused <- false;
        until live(paused) == false;
        let f_waiting = audio::mock_render(eng, u32:128)$;
        until live(st).state == `WaitingToResume;
        let f_resumed = audio::mock_render(eng, u32:768)$;
        until live(st).state == `Playing;
        (
            q((f_before_launch[128]$).0),
            q((f_launched[400]$).0),
            q((f_waiting[64]$).0),
            q((f_resumed[680]$).0),
            live(st).state
        )
    }
}"#, prints(r#"[i64:0, i64:80, i64:0, i64:80, "Playing"]"#); FuseExpect::Jit);

run!(effect_rebind_same_structure_different_ref, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut a = 0.0;
    let mut b = -6.0;
    let mut fx = [audio::effect::volume(#volume: &a)];
    let tr = audio::track(#fade: duration:0.s, #effects: fx, eng)$;
    let tr_fires = count(tr);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        fx <- [audio::effect::volume(#volume: &b)];
        until live(fx) != [audio::effect::volume(#volume: &a)];
        let f2 = audio::mock_render(eng, u32:256)$;
        b <- -12.0;
        until live(b) == -12.0;
        let f3 = audio::mock_render(eng, u32:256)$;
        (q((f1[200]$).0), q((f2[200]$).0), q((f3[200]$).0), live(tr_fires))
    }
}"#, prints("[i64:80, i64:40, i64:20, i64:1]"); FuseExpect::Jit);

run!(clock_live_speed_and_validation_errors, r#"{
    let err_msg = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut speed: audio::ClockSpeed = `Hz(1.0);
    let clk = audio::clock(#speed: speed, #state: `Running, eng)$;
    let mut trig: [null, i64] = never();
    let snap = audio::clock_time(clk, trig);
    let dc = audio::from_pcm(#sample_rate: u32:1000, [0.5, 0.5, 0.5, 0.5])$;
    let bad_clk = audio::clock(#speed: `Bpm(0.0), eng);
    let bad_frac = audio::play(
        #when: `At({ clock: clk, ticks: u64:0, fraction: 1.0 }),
        eng,
        dc
    );
    let bad_every = audio::play(#when: `NextBeat({ clock: clk, every: u64:0 }), eng, dc);
    let bad_after = audio::play(#when: `After({ clock: clk, ticks: -1.0 }), eng, dc);
    let bad_ease = audio::play(
        #fade_in: audio::tween(#duration: duration:10.ms, #easing: `InPowi(i32:-1)),
        eng,
        dc
    );
    seq {
        let _ = audio::mock_render(eng, u32:1024)$;
        trig <- 1;
        until live(trig) == 1;
        let t1 = live(snap).ticks;
        speed <- `Hz(4.0);
        until live(speed) == `Hz(4.0);
        let _ = audio::mock_render(eng, u32:1024)$;
        trig <- 2;
        until live(trig) == 2;
        let t2 = live(snap).ticks;
        (
            t1,
            t2,
            err_msg(bad_clk),
            err_msg(bad_frac),
            err_msg(bad_every),
            err_msg(bad_after),
            err_msg(bad_ease)
        )
    }
}"#, prints(r#"[u64:1, u64:5, "clock bpm must be a finite number > 0.0", "clock time fraction must be in [0.0, 1.0)", "next beat interval must be >= 1", "clock offset ticks must be finite and >= 0.0", "easing power must be >= 0"]"#); FuseExpect::Jit);

run!(effect_custom_stateless_waveshaper, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, math::tanh(l * 3.0), math::tanh(r * 3.0)))],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(512, |_| 0.5))$;
    let p = audio::play(tr, dc)$;
    let f = audio::mock_render(p ~ eng, u32:256)$;
    (q((f[128]$).0), q((f[128]$).1))
}"#, prints("[i64:91, i64:91]"); FuseExpect::Jit; jit_only);

run!(effect_custom_stateful_lowpass_with_live_param, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut cutoff = 30.0;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(
            #state: (0.0, 0.0),
            #param: &cutoff,
            |(yl, yr), fc, l, r, dt| {
                let a = 1.0 - math::exp(-2.0 * math::pi * fc * dt);
                let nl = yl + a * (l - yl);
                let nr = yr + a * (r - yr);
                ((nl, nr), nl, nr)
            }
        )],
        eng
    )$;
    let tr_fires = count(tr);
    let nyquist = audio::from_pcm(
        #sample_rate: u32:1000,
        array::init(4000, |i| select i % 2 { 0 => 0.8, _ => -0.8 })
    )$;
    let p = audio::play(tr, nyquist)$;
    let peak = |frames: Array<(f64, f64)>| array::fold(
        frames,
        0.0,
        |acc, fr| math::max(acc, math::abs(fr.0))
    );
    seq {
        let f_low = audio::mock_render(p ~ eng, u32:256)$;
        cutoff <- 5000.0;
        until live(cutoff) == 5000.0;
        let _ = audio::mock_render(eng, u32:128)$;
        let f_high = audio::mock_render(eng, u32:256)$;
        (q(peak(f_low[128..256]$)), q(peak(f_high[128..256]$)), live(tr_fires))
    }
}"#, |v: Result<&Value>| {
    let Ok(Value::Array(arr)) = v else { return false };
    let [Value::I64(lo), Value::I64(hi), Value::I64(fires)] = &**arr else { return false };
    *lo < 20 && *hi > 70 && *fires == 1
}; FuseExpect::Jit; jit_only);

run!(effect_custom_struct_state_place_ref_helper_and_generic_fn, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut cfg = { gain: 0.25, steps: 2 };
    let bias = 0.1;
    let rec scale_pow = |x: f64, k: f64, n: i64| -> f64
        select n <= 0 { true => x, false => scale_pow(x * k, k, n - 1) };
    let pass_gain = |s, p, l, r, _| (s, l * p, r * p);
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [
            audio::effect::custom(
                #state: { last_l: 0.0, last_r: 0.0 },
                #param: &cfg.gain,
                |st, g, l, r, _| {
                    let ol = scale_pow(l, g, 1) + bias + st.last_l * 0.0;
                    let or = r * g;
                    ({ last_l: ol, last_r: or }, ol, or)
                }
            ),
            audio::effect::custom(#state: 0.0, #param: &2.0, pass_gain)
        ],
        eng
    )$;
    let tr_fires = count(tr);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        cfg <- { cfg with gain: 0.5 };
        until live(cfg).gain == 0.5;
        let f2 = audio::mock_render(eng, u32:256)$;
        (
            q((f1[128]$).0), q((f1[128]$).1),
            q((f2[200]$).0), q((f2[200]$).1),
            live(tr_fires)
        )
    }
}"#, prints("[i64:60, i64:40, i64:100, i64:80, i64:1]"); FuseExpect::Jit; jit_only);

run!(effect_custom_on_engine_send_and_inside_delay, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(
        #backend: `Mock(u32:1000),
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, l * 0.5, r))],
        null
    )$;
    let inv_send = audio::send(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, -l, -r))],
        eng
    )$;
    let mut send_lvl = 0.0;
    let tr_delay = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::delay(
            #time: duration:10.ms,
            #feedback: &0.0,
            #mix: &1.0,
            #effects: [audio::effect::custom(|s, _, l, r, _| (s, l * 0.5, r * 0.5))]
        )],
        eng
    )$;
    let tr_send_unity = audio::track(
        #fade: duration:0.s,
        #sends: [(inv_send, &send_lvl)],
        eng
    )$;
    let impulse = audio::from_pcm(
        #sample_rate: u32:1000,
        array::init(64, |i| select i { 0 => 0.8, _ => 0.0 })
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(256, |_| 0.4))$;
    seq {
        let _ = audio::play(tr_delay, impulse)$;
        let fd = audio::mock_render(eng, u32:64)$;
        let _ = audio::play(tr_send_unity, dc)$;
        let fs = audio::mock_render(eng, u32:128)$;
        (
            q((fd[10]$).1),
            q((fd[20]$).1),
            q((fd[10]$).0),
            q((fs[64]$).0),
            q((fs[64]$).1)
        )
    }
}"#, prints("[i64:40, i64:20, i64:20, i64:0, i64:0]"); FuseExpect::Jit; jit_only);

run!(effect_custom_structural_refusal_and_param_rebind, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut p1 = 0.5;
    let mut p2 = 0.25;
    let f1 = |s: f64, g: f64, l: f64, r: f64, _: f64| -> (f64, f64, f64) (s, l * g, r * g);
    let f2 = |s: f64, g: f64, l: f64, r: f64, _: f64| -> (f64, f64, f64) (s, l * g * 2.0, r * g * 2.0);
    let fx1 = [audio::effect::custom(#state: 0.0, #param: &p1, f1)];
    let fx2 = [audio::effect::custom(#state: 0.0, #param: &p2, f1)];
    let fx_bad_proc = [audio::effect::custom(#state: 0.0, #param: &p2, f2)];
    let fx_bad_state = [audio::effect::custom(#state: 1.0, #param: &p2, f1)];
    let mut fx = fx1;
    let tr_res = audio::track(#fade: duration:0.s, #effects: fx, eng);
    let tr = tr_res$;
    let tr_err = select tr_res {
        error as e => select e.0 { `AudioError(m) => m },
        _ => never()
    };
    let mut tr_fires = 0;
    tr_fires <- tr ~ tr_fires + 1;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f_a = audio::mock_render(p ~ eng, u32:256)$;
        fx <- fx2;
        until live(fx) == fx2;
        let f_b = audio::mock_render(eng, u32:256)$;
        p2 <- 0.75;
        until live(p2) == 0.75;
        let f_c = audio::mock_render(eng, u32:256)$;
        fx <- fx_bad_proc;
        let err_proc = await(tr_err);
        fx <- fx_bad_state;
        let err_state = await(tr_err);
        let f_d = audio::mock_render(eng, u32:256)$;
        (
            q((f_a[128]$).0),
            q((f_b[128]$).0),
            q((f_c[128]$).0),
            q((f_d[128]$).0),
            live(tr_fires),
            err_proc,
            err_state
        )
    }
}"#, prints(r#"[i64:40, i64:20, i64:60, i64:60, i64:1, "cannot change effects structurally after creation", "cannot change effects structurally after creation"]"#); FuseExpect::Jit; jit_only);

run!(
    effect_custom_refuses_stateful_builtin_at_build,
    r#"audio::effect::custom(|s, _, l, r, _| { let _ = count(l); (s, l, r) })"#,
    refused("#[native] expression did not fully fuse to native code:");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_dynamic_callee_at_build,
    r#"{
        let f1 = |s: null, _: null, l: f64, r: f64, _: f64| (s, l, r);
        let f2 = |s: null, _: null, l: f64, r: f64, _: f64| (s, -l, -r);
        let mut sel = true;
        let f = select sel { true => f1, false => f2 };
        audio::effect::custom(f)
    }"#,
    refused("has no static callee");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_io_at_build,
    r#"audio::effect::custom(|s, _, l, r, _| { println("no"); (s, l, r) })"#,
    refused("custom callback cannot perform I/O");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_mutable_capture_at_build,
    r#"{
        let mut mut_gain = 0.5;
        audio::effect::custom(|s, _, l, r, _| (s, l * mut_gain, r * mut_gain))
    }"#,
    refused("custom callback cannot capture varying binding `mut_gain`");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_derived_let_capture_at_build,
    r#"{
        let mut g = 0.5;
        let k = g * 1.0;
        audio::effect::custom(|s, _, l, r, _| (s, l * k, r * k))
    }"#,
    refused("custom callback cannot capture varying binding `k`; pass tunable values through #param");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_outer_param_capture_at_build,
    r#"{
        let mut g = 0.5;
        let gain = |k: f64| audio::effect::custom(|s, _, l, r, _| (s, l * k, r * k));
        gain(g)
    }"#,
    refused("custom callback cannot capture varying binding `k`; pass tunable values through #param");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_late_async_capture_at_build,
    r#"{
        let k = audio::open(#backend: `Mock(u32:1000), null) ~ 0.5;
        audio::effect::custom(|s, _, l, r, _| (s, l * k, r * k))
    }"#,
    refused("custom callback cannot capture varying binding `k`; pass tunable values through #param");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_throwing_process_at_check,
    r#"{
        catch(e) e;
        audio::effect::custom(|s, _, l, r, _| {
            let x: [f64, Error<`Bad>] = l;
            let y = x?;
            (s, y, r)
        })
    }"#,
    refused("does not contain Error");
    FuseExpect::None
);

run!(
    effect_custom_refuses_generic_helper_bad_callback_at_build,
    r#"{
        let mk = |f| audio::effect::custom(f);
        mk(|s, _, l, r, _| { let _ = count(l); (s, l, r) })
    }"#,
    refused("#[native] expression did not fully fuse to native code:");
    FuseExpect::None;
    jit_only
);

run!(
    effect_custom_refuses_fn_state_at_check,
    r#"audio::effect::custom(#state: |x: i64| x, |s, _, l, r, _| (s, l, r))"#,
    refused("data holds no function");
    FuseExpect::None
);

run!(
    effect_custom_refuses_undecided_state_at_check,
    r#"audio::effect::custom(#state: never(), |s, _, l, r, _| (s, l, r))"#,
    refused("must be known here");
    FuseExpect::None
);

run!(
    effect_custom_refuses_ref_state_at_check,
    r#"{
        let x = 0.0;
        audio::effect::custom(#state: &x, |s, _, l, r, _| (s, l + *s, r))
    }"#,
    refused("data holds no function and no reference");
    FuseExpect::None
);

run!(effect_custom_runtime_bottom_and_f32_overflow_sanitized, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut denom = 0;
    let tr_bot = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(
            #param: &denom,
            |s, d, l, r, _| {
                let scale = cast<f64>(10 / d)$ * 0.1;
                (s, l * scale, r * scale)
            }
        )],
        eng
    )$;
    let tr_nan = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, 0.0 / 0.0, r * 1e300))],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let p_bot = audio::play(tr_bot, dc)$;
    let p_nan = audio::play(tr_nan, dc)$;
    seq {
        let f1 = audio::mock_render((p_bot, p_nan) ~ eng, u32:16)$;
        denom <- 2;
        until live(denom) == 2;
        let f2 = audio::mock_render(eng, u32:256)$;
        (q((f1[8]$).0), q((f1[8]$).1), q((f2[200]$).0), q((f2[200]$).1))
    }
}"#, prints("[i64:0, i64:0, i64:40, i64:40]"); FuseExpect::Jit; jit_only);

// Partial error in `#effects` rebind still rebinds
// every later field so fixing the bad field + tuning later refs works.
run!(effect_rebind_partial_error_still_rebinds_later_fields, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut thr = math::infinity;
    let mut gain = 0.0;
    let mut fx = [audio::effect::compressor(#threshold: &0.0, #ratio: &1.0)];
    let tr_r = audio::track(#fade: duration:0.s, #effects: fx, eng);
    let tr = once(tr_r$);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 0.5))$;
    let p = audio::play(tr, dc)$;
    let is_ok = |r| select r { error as _ => false, _ => true };
    seq {
        let a = audio::mock_render(p ~ eng, u32:128)$;
        fx <- [audio::effect::compressor(#threshold: &thr, #ratio: &1.0, #makeup_gain: &gain)];
        until !is_ok(live(tr_r));
        thr <- 0.0;
        until is_ok(live(tr_r));
        gain <- -20.0;
        until live(gain) == -20.0;
        let b = audio::mock_render(eng, u32:512)$;
        (q((a[100]$).0), q((b[400]$).0))
    }
}"#, prints("[i64:50, i64:5]"); FuseExpect::Jit);

// Moving a Track or Send to a new parent while
// `#effects` is bottom demotes the effect chain and builds effects on the new parent.
run!(track_and_send_parent_switch_while_effects_bottom_keeps_effects, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let e1 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let e2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut which = 1;
    let mut ok = true;
    let parent = select which { 1 => e1, _ => e2 };
    let g = -20.0;
    let fx = select ok { true => [audio::effect::volume(#volume: &g)], false => never() };
    let tr = audio::track(#fade: duration:0.s, #effects: fx, parent)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let p = audio::play(tr, tr ~ dc)$;
    seq {
        let a = audio::mock_render(p ~ e1, u32:256)$;
        ok <- false;
        until live(ok) == false;
        which <- 2;
        until live(which) == 2;
        ok <- true;
        until live(ok) == true;
        let b = audio::mock_render(e2, u32:512)$;
        (q((a[200]$).0), q((b[400]$).0))
    }
}"#, prints("[i64:10, i64:10]"); FuseExpect::Jit);

// Invalid `#fade` fails at creation and never
// re-fires on unrelated updates.
run!(invalid_fade_refused_at_creation_and_fires_once, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut tick = 0;
    tick <- select tick { n if n < 5 => n + 1, _ => never() };
    let tr_bad = audio::track(#fade: audio::tween(#easing: `InPowi(i32:-1)), eng);
    let r = (count(tr_bad), tick);
    let mut last = 0;
    last <- r.0;
    let err_msg = select tr_bad {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    select tick { 5 => (last, err_msg), _ => never() }
}"#, prints(r#"[i64:1, "easing power must be >= 0"]"#); FuseExpect::Jit);

// A `#fade` that goes bad on a live node fires one error, not one at every update.
run!(fade_gone_bad_on_a_live_node_fires_once, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing: easing);
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut tick = 0;
    let fires = (
        count(audio::track(#fade: fade, eng)),
        count(audio::send(#fade: fade, eng)),
        count(audio::clock(#fade: fade, eng)),
        count(audio::player(#fade: fade, #loop: true, eng, dc)),
        tick
    );
    seq {
        until live(fires) == (1, 1, 1, 1, 0);
        easing <- `InPowi(i32:-1);
        until live(fires) == (2, 2, 2, 2, 0);
        tick <- 1;
        tick <- 2;
        tick <- 3;
        until live(tick) == 3;
        live(fires)
    }
}"#, prints("[i64:2, i64:2, i64:2, i64:2, i64:3]"); FuseExpect::Jit);

// Any bottom argument bottoms the bus/clock/player
// output (`~!` yields nothing) and restores the handle when the argument returns.
run!(bottom_arg_bottoms_bus_and_restores_on_return, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut ok = true;
    let vol = select ok { true => 0.0, false => never() };
    let tr = audio::track(#volume: vol, eng);
    let sn = audio::send(#volume: vol, eng);
    let op = audio::open(#backend: `Mock(u32:1000), #volume: vol, null);
    let mut ask = 0;
    let mut hits = [0, 0, 0];
    let h0 = (ask ~! tr) ~ 1;
    let h1 = (ask ~! sn) ~ 1;
    let h2 = (ask ~! op) ~ 1;
    let mut c0 = 0;
    let mut c1 = 0;
    let mut c2 = 0;
    c0 <- h0 ~ c0 + 1;
    c1 <- h1 ~ c1 + 1;
    c2 <- h2 ~ c2 + 1;
    seq {
        ask <- 1;
        until live(c0) == 1 && live(c1) == 1 && live(c2) == 1;
        ok <- false;
        until live(ok) == false;
        ask <- 2;
        until live(ask) == 2;
        let mid = (live(c0), live(c1), live(c2));
        ok <- true;
        until live(ok) == true;
        ask <- 3;
        until live(c0) == 2 && live(c1) == 2 && live(c2) == 2;
        (mid, (live(c0), live(c1), live(c2)))
    }
}"#, prints("[[i64:1, i64:1, i64:1], [i64:2, i64:2, i64:2]]"); FuseExpect::Jit);

// Invalid `#volume` in the same cycle as `#paused: true`
// still applies `#paused` and recovers cleanly when `#volume` is fixed.
run!(player_bad_volume_still_applies_same_cycle_pause, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(1000, |_| 1.0))$;
    let mut vol = 0.0;
    let mut paused = false;
    let st = audio::player(#loop: true, #volume: vol, #paused: paused, #fade: duration:0.s, eng, dc);
    let is_ok = |r| select r { error as _ => false, _ => true };
    seq {
        let a = audio::mock_render(st$ ~ eng, u32:256)$;
        { vol <- math::nan; paused <- true };
        until !is_ok(live(st));
        vol <- 0.0;
        until is_ok(live(st));
        let b = audio::mock_render(eng, u32:512)$;
        until live(st)$.state == `Paused;
        (q((a[200]$).0), q((b[400]$).0), live(st)$.state)
    }
}"#, prints(r#"[i64:100, i64:0, "Paused"]"#); FuseExpect::Jit);

// `audio::play` and `audio::clock_time` retain a pending sound/trigger that
// fires while the engine or clock is still bottom.
run!(audio_play_and_clock_time_fire_before_target_arrives, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let mut go = false;
    let eng = select go {
        k@ true => audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, k ~ null)$,
        false => never()
    };
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 1.0))$;
    let p = audio::play(eng, dc)$;
    let clk = audio::clock(#speed: `Hz(10.0), #state: `Running, eng)$;
    let t = audio::clock_time(clk, null);
    seq {
        go <- true;
        until live(p) == null && live(t).ticks == u64:0;
        let a = audio::mock_render(live(eng), u32:256)$;
        let b = audio::mock_render(live(eng), u32:256)$;
        (q((b[100]$).0), live(t).ticks)
    }
}"#, prints("[i64:100, u64:0]"); FuseExpect::Jit);

// Levels changed while another argument is bottom or while `#fade` is invalid
// apply as soon as the node becomes valid again.
run!(audio_levels_changed_while_arg_bottom_or_fade_bad_apply_on_recovery, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;

    let mut have = true;
    let mut tvol = 0.0;
    let tpaused = select have { true => false, false => never() };
    let tr = audio::track(#volume: tvol, #paused: tpaused, #fade: duration:0.s, eng)$;
    let pt = audio::play(once(tr), once(tr) ~ dc)$;

    let mut ppaused = false;
    let pvol = select have { true => 0.0, false => never() };
    let st = audio::player(#loop: true, #volume: pvol, #paused: ppaused, #fade: duration:0.s, eng, dc)$;

    let mut cstate: audio::ClockState = `Stopped;
    let chz = select have { true => 10.0, false => never() };
    let clk = audio::clock(#speed: `Hz(chz), #state: cstate, eng)$;
    let mut ask: i64 = never();
    let ct = audio::clock_time(clk, ask);

    let eng2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut easing: audio::Easing = `Linear;
    let mut fvol = 0.0;
    let mut fg = 0.0;
    let ftr = audio::track(
        #volume: fvol,
        #fade: audio::tween(#duration: duration:0.s, #easing),
        #effects: [audio::effect::volume(#volume: &fg)],
        eng2
    );
    let pf = audio::play(once(ftr$), once(ftr$) ~ dc)$;
    let is_ok = |r| select r { error as _ => false, _ => true };

    seq {
        let _ = audio::mock_render(pt ~ eng, u32:256)$;
        let _ = audio::mock_render(pf ~ eng2, u32:256)$;
        have <- false;
        until live(have) == false;
        { tvol <- -20.0; ppaused <- true; cstate <- `Running };
        until live(tvol) == -20.0 && live(ppaused) == true && live(cstate) == `Running;
        have <- true;
        until live(have) == true;

        easing <- `InPowi(i32:-1);
        until !is_ok(live(ftr));
        { fvol <- -20.0; fg <- -20.0 };
        until live(fvol) == -20.0 && live(fg) == -20.0;
        easing <- `Linear;
        until is_ok(live(ftr));

        let _ = audio::mock_render(eng, u32:512)$;
        let b = audio::mock_render(eng, u32:512)$;
        ask <- 1;
        until live(ct).ticks == u64:10;
        let _ = audio::mock_render(eng2, u32:512)$;
        let c = audio::mock_render(eng2, u32:512)$;
        (q((b[400]$).0), live(st).state, live(ct).ticks, q((c[400]$).0))
    }
}"#, prints(r#"[i64:10, "Paused", u64:10, i64:1]"#); FuseExpect::Jit);

// A delay shorter than one frame at the engine's sample rate is refused cleanly.
run!(delay_below_one_frame_at_mock_rate_refused, r#"{
    let eng = audio::open(#backend: `Mock(u32:400), #fade: duration:0.s, null)$;
    let bad = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::delay(#time: duration:1.ms)],
        eng
    );
    let ok = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::delay(#time: duration:3.ms)],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:400, array::init(400, |_| 1.0))$;
    let p = audio::play(ok, dc)$;
    let f = audio::mock_render(p ~ eng, u32:128)$;
    let msg = select bad {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    (msg, array::len(f))
}"#, prints(r#"["delay time must be at least one frame at the engine sample rate", i64:128]"#); FuseExpect::Jit);

// An invalid `#sends` or `#effects` array (parse error) stays in error across
// unrelated level moves and recovers when the array becomes valid again.
run!(invalid_effects_or_sends_parse_error_stands_on_unrelated_update, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let sn = audio::send(#fade: duration:0.s, eng)$;
    let v1 = 0.0;
    let v2 = 0.0;
    let mut dup = false;
    let mut vol = 0.0;
    let tr = audio::track(
        #volume: vol,
        #fade: duration:0.s,
        #sends: select dup { false => [(sn, &v1)], true => [(sn, &v1), (sn, &v2)] },
        eng
    );
    let show = |t| select t {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    seq {
        until show(live(tr)) == "ok";
        dup <- true;
        until show(live(tr)) == "duplicate send target on track";
        vol <- -1.0;
        until live(vol) == -1.0;
        let after_vol = show(live(tr));
        dup <- false;
        until show(live(tr)) == "ok";
        (after_vol, show(live(tr)))
    }
}"#, prints(r#"["duplicate send target on track", "ok"]"#); FuseExpect::Jit);

#[test]
fn effect_custom_refusal_points_at_user_callback() -> Result<()> {
    use graphix_package_core::testing::{Mode, RunFixture, predicate, run_fixture};
    let code = r#"let result = {
        let mut g = 0.5;
        let k = g * 1.0;
        audio::effect::custom(|s, _, l, r, _| (s, l * k, r * k))
    }"#;
    run_fixture(
        move || RunFixture {
            name: "effect_custom_refusal_points_at_user_callback",
            files: vec![("/test.gx", arcstr::ArcStr::from(code))],
            pred: predicate(|v| match v {
                Err(e) => {
                    let msg = format!("{e:?}");
                    msg.contains("in module /test")
                        && msg.contains("|s, _, l, r, _| (s, l * k, r * k)")
                        && !msg.contains("/audio/effect")
                        && !msg.contains("\"nop\"")
                }
                Ok(_) => false,
            }),
            expect: FuseExpect::None,
            shape: None,
            register: crate::TEST_REGISTER,
        },
        Mode::Jit,
        false,
    )
}

#[test]
fn effect_custom_unfusable_callback_points_at_user_callback() -> Result<()> {
    use graphix_package_core::testing::{Mode, RunFixture, predicate, run_fixture};
    let code = r#"let result = {
        let eng = audio::open(#backend: `Mock(u32:1000), null)$;
        let good = audio::effect::custom(#state: 0.0, |s, _, l, r, _| (s, l, r));
        let bad = audio::effect::custom(
            #state: 0.0,
            |s, _, l, r, _| (s, array::sort([l, r])[0]$, r)
        );
        audio::track(#effects: [good, bad], eng)
    }"#;
    run_fixture(
        move || RunFixture {
            name: "effect_custom_unfusable_callback_points_at_user_callback",
            files: vec![("/test.gx", arcstr::ArcStr::from(code))],
            pred: predicate(|v| match v {
                Err(e) => {
                    let msg = format!("{e:?}");
                    msg.contains("in module /test")
                        && msg.contains("did not fully fuse to native code")
                        && msg.contains("array::sort")
                        && !msg.contains("/audio/effect")
                }
                Ok(_) => false,
            }),
            expect: FuseExpect::None,
            shape: None,
            register: crate::TEST_REGISTER,
        },
        Mode::Jit,
        false,
    )
}

// Waiting levels and watched `&` parameters do not refire a bad `#fade` error
// on unrelated wakes (such as `CustomPoll` driven by `mock_render`), and apply
// cleanly once `#fade` becomes valid.
run!(audio_waiting_level_and_param_do_not_refire_bad_fade, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 1.0))$;
    let mut easing: audio::Easing = `Linear;
    let mut vol = 0.0;
    let mut g = 0.0;
    let tr = audio::track(
        #volume: vol,
        #fade: audio::tween(#duration: duration:0.s, #easing),
        #effects: [
            audio::effect::volume(#volume: &g),
            audio::effect::custom(#state: 0.0, |s, _, l, r, _| (s, l, r))
        ],
        eng
    );
    let mut fires: Array<string> = [];
    fires <- tr ~ array::push(fires, select tr { error as _ => "err", _ => "ok" });
    let p = audio::play(once(tr$), once(tr$) ~ dc)$;
    seq {
        let _ = audio::mock_render(p ~ eng, u32:128)$;
        until array::len(live(fires)) == 1;
        { easing <- `InPowi(i32:-1); vol <- -20.0; g <- -20.0 };
        until live(fires)[-1]$ == "err";
        let _ = audio::mock_render(eng, u32:128)$;
        let _ = audio::mock_render(eng, u32:128)$;
        let _ = audio::mock_render(eng, u32:128)$;
        easing <- `Linear;
        until array::len(live(fires)) > 1 && live(fires)[-1]$ == "ok";
        let _ = audio::mock_render(eng, u32:256)$;
        let f = audio::mock_render(eng, u32:256)$;
        (live(fires), q((f[200]$).0))
    }
}"#, prints(r#"[["ok", "err", "ok"], i64:1]"#); FuseExpect::Jit; jit_only);

// A `Player` whose sound ends while `#fade` is invalid and a level is waiting
// does not refire on intermediate polls, reports `` `Stopped `` when the sound
// finishes (including when an error arrives in the exact stop cycle), and stays
// `` `Stopped `` after `#fade` is fixed.
run!(audio_player_sound_ending_while_fade_bad_reports_stopped, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(600, |_| 1.0))$;
    let mut easing: audio::Easing = `Linear;
    let mut vol = 0.0;
    let st = audio::player(
        #volume: vol,
        #fade: audio::tween(#duration: duration:0.s, #easing),
        eng,
        dc
    );
    let mut n = 0;
    n <- st ~ n + 1;
    let show = |r| select r { error as _ => "err", s => "[s.state]" };

    let eng2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut vol2 = 0.0;
    let st2 = audio::player(#volume: vol2, #fade: duration:0.s, eng2, dc);

    seq {
        let _ = audio::mock_render(eng, u32:128)$;
        until show(live(st)) == "`Playing";
        { easing <- `InPowi(i32:-1); vol <- -20.0 };
        until show(live(st)) == "err";
        let before = live(n);
        let _ = audio::mock_render(eng, u32:128)$;
        let after_mid = live(n);
        let _ = audio::mock_render(eng, u32:1024)$;
        until show(live(st)) == "`Stopped";
        easing <- `Linear;
        until live(easing) == `Linear;
        let after_fix = show(live(st));
        vol <- -10.0;
        until live(vol) == -10.0;
        let after_vol = show(live(st));

        // Same-cycle bad level + voice stop must still report `Stopped.
        let _ = audio::mock_render(eng2, u32:128)$;
        until show(live(st2)) == "`Playing";
        let _ = {
            let done = audio::mock_render(eng2, u32:1024)$;
            vol2 <- done ~ math::nan;
            done
        };
        until show(live(st2)) == "`Stopped";
        (before == after_mid, after_fix, after_vol, show(live(st2)))
    }
}"#, prints(r#"[true, "`Stopped", "`Stopped", "`Stopped"]"#); FuseExpect::Jit);

// `#seek` firing while another `Player` argument is bottom is retained and
// applied when that argument returns, and dropped if a new source starts first.
run!(audio_player_seek_while_arg_bottom_applies_on_return, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let ramp = audio::from_pcm(
        #sample_rate: u32:1000,
        array::init(8000, |i| cast<f64>(i)$ / 8000.0)
    )$;
    let mut have = true;
    let pan = select have { true => 0.0, false => never() };
    let mut seek: [null, duration] = null;
    let mut src = ramp;
    let st = audio::player(#pan, #seek, #fade: duration:0.s, eng, src);
    seq {
        let _ = audio::mock_render(eng, u32:128)$;
        have <- false;
        until live(have) == false;
        seek <- duration:4.s;
        until live(seek) == duration:4.s;
        have <- true;
        until live(have) == true;
        let _ = audio::mock_render(eng, u32:128)$;
        let c = audio::mock_render(eng, u32:128)$;
        let sought = q((c[100]$).0);

        // A new source starting while #pan is bottom drops a stale pending seek.
        have <- false;
        until live(have) == false;
        seek <- duration:6.s;
        until live(seek) == duration:6.s;
        src <- ramp;
        have <- true;
        until live(have) == true;
        let _ = audio::mock_render(eng, u32:128)$;
        let d = audio::mock_render(eng, u32:128)$;
        let restarted = q((d[100]$).0);
        (sought > 45 && sought < 60, restarted < 10)
    }
}"#, prints("[true, true]"); FuseExpect::Jit);

// A failed creation in `audio::open` or `audio::player` survives sleep/wake
// and recovers once the invalid level is fixed.
run!(audio_failed_open_and_player_recover_after_sleep_and_wake, r#"{
    let eng0 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 1.0))$;
    let mut on_ = true;
    let mut vol = math::nan;
    let open_st = select on_ {
        k@ true => audio::open(
            #backend: `Mock(u32:1000),
            #volume: vol,
            #fade: duration:0.s,
            once(k) ~ null
        ),
        false => never()
    };
    let play_st = select on_ {
        k@ true => audio::player(
            #volume: vol,
            #fade: duration:0.s,
            eng0,
            once(k) ~ dc
        ),
        false => never()
    };
    let show_open = |r| select r { error as _ => "err", _ => "ok" };
    let show_play = |r| select r { error as _ => "err", s => "[s.state]" };
    seq {
        until show_open(live(open_st)) == "err" && show_play(live(play_st)) == "err";
        on_ <- false;
        until live(on_) == false;
        on_ <- true;
        until live(on_) == true;
        vol <- 0.0;
        until show_open(live(open_st)) == "ok" && show_play(live(play_st)) == "`Playing";
        (show_open(live(open_st)), show_play(live(play_st)))
    }
}"#, prints(r#"["ok", "`Playing"]"#); FuseExpect::Jit);

// Unpausing a `Player` with a non-immediate `#when` while another argument is
// bottom reports `` `WaitingToResume `` immediately on return, stays silent
// until the delay expires, and then transitions to `` `Playing ``.
run!(audio_player_unpause_with_delayed_when_reports_waiting_to_resume, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut have = true;
    let mut paused = true;
    let pan = select have { true => 0.0, false => never() };
    let st = audio::player(
        #pan,
        #paused,
        #when: `Delayed(duration:1.s),
        #fade: duration:0.s,
        eng,
        dc
    )$;
    seq {
        let _ = audio::mock_render(eng, u32:128)$;
        until live(st).state == `Paused;
        { have <- false; paused <- false };
        until live(have) == false && live(paused) == false;
        have <- true;
        until live(have) == true;
        let on_return = live(st).state;
        let b = audio::mock_render(eng, u32:128)$;
        until live(st).state == `WaitingToResume;
        let mid_sample = q((b[100]$).0);
        let _ = audio::mock_render(eng, u32:1024)$;
        let c = audio::mock_render(eng, u32:128)$;
        until live(st).state == `Playing;
        (on_return, mid_sample, live(st).state, q((c[100]$).0))
    }
}"#, prints(r#"["WaitingToResume", i64:0, "Playing", i64:100]"#); FuseExpect::Jit);

#[test]
fn effect_custom_returns_error_when_fusion_disabled() -> Result<()> {
    use graphix_package_core::testing::{Mode, RunFixture, predicate, run_fixture};
    let code = r#"let result = {
        let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
        let r = audio::track(
            #effects: [audio::effect::custom(|s, _, l, r, _| (s, l, r))],
            eng
        );
        select r {
            error as e => select e.0 { `AudioError(m) => m },
            _ => "ok"
        }
    }"#;
    run_fixture(
        move || RunFixture {
            name: "effect_custom_returns_error_when_fusion_disabled",
            files: vec![("/test.gx", arcstr::ArcStr::from(code))],
            pred: predicate(
                |v| matches!(v, Ok(Value::String(s)) if s.contains("fusion is disabled")),
            ),
            expect: FuseExpect::None,
            shape: None,
            register: crate::TEST_REGISTER,
        },
        Mode::Interp,
        true,
    )
}

// Standing errors on `Open`, `Track`, `Clock`, and `Player` (from bad `#fade`
// or bad `#volume`) are restored when another argument goes bottom and returns,
// instead of remaining stuck at bottom.
run!(audio_standing_error_restored_after_arg_bottom_and_return, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut easing: audio::Easing = `Linear;
    let mut vol = 0.0;
    let mut bad_vol = 0.0;
    let mut speed = 10.0;
    let mut have = true;
    let mut g = 0.0;
    let fx = [audio::effect::volume(#volume: &g)];

    let effects = select have { true => fx, false => never() };
    let paused = select have { true => false, false => never() };
    let loop_: audio::Loop = select have { true => false, false => never() };
    let cstate: audio::ClockState = select have { true => `Running, false => never() };
    let fade = audio::tween(#duration: duration:0.s, #easing);

    let tr_fade = audio::track(#volume: vol, #effects, #fade, eng);
    let tr_vol = audio::track(#volume: bad_vol, #paused, #fade: duration:0.s, eng);
    let st = audio::player(#volume: vol, #loop: loop_, #fade, eng, dc);
    let ck = audio::clock(#speed: `Hz(speed), #state: cstate, #fade, eng);
    let eng2 = audio::open(#backend: `Mock(u32:1000), #volume: bad_vol, #paused, #fade: duration:0.s, null);

    let mut done: bool = never();
    let tag = |x| select x { error as _ => "err", _ => "ok" };
    let r1 = tag(done ~! tr_fade);
    let r2 = tag(done ~! tr_vol);
    let r3 = tag(done ~! st);
    let r4 = tag(done ~! ck);
    let r5 = tag(done ~! eng2);

    seq {
        let _ = audio::mock_render(eng, u32:128)$;
        until tag(live(tr_fade)) == "ok"
            && tag(live(tr_vol)) == "ok"
            && tag(live(st)) == "ok"
            && tag(live(ck)) == "ok"
            && tag(live(eng2)) == "ok";
        { easing <- `InPowi(i32:-1); vol <- -20.0; speed <- 20.0; bad_vol <- math::nan };
        until tag(live(tr_fade)) == "err"
            && tag(live(tr_vol)) == "err"
            && tag(live(st)) == "err"
            && tag(live(ck)) == "err"
            && tag(live(eng2)) == "err";
        have <- false;
        until live(have) == false;
        have <- true;
        until live(have) == true;
        done <- true;
        (live(r1), live(r2), live(r3), live(r4), live(r5))
    }
}"#, prints(r#"["err", "err", "err", "err", "err"]"#); FuseExpect::Jit);

// Repeated `#paused: false` (directly or returning from bottom) on a playing
// voice does not re-call `resume_at(#when)` and introduce silence, while a real
// `true -> false` transition still schedules at `#when`.
run!(audio_player_repeated_paused_false_does_not_retrigger_when_delay, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut have = true;
    let mut paused_raw = false;
    let paused = select have { true => paused_raw, false => never() };
    let st = audio::player(
        #paused,
        #when: `Delayed(duration:500.ms),
        #fade: duration:0.s,
        eng,
        dc
    )$;
    seq {
        let a = audio::mock_render(eng, u32:1024)$;
        until live(st).state == `Playing;
        let s0 = q((a[1000]$).0);

        // Repeated false fire must keep playing without silence.
        paused_raw <- false;
        let b = audio::mock_render(eng, u32:256)$;
        let s1 = q((b[200]$).0);
        let st1 = live(st).state;

        // #paused returning false from bottom must also keep playing.
        have <- false;
        until live(have) == false;
        have <- true;
        until live(have) == true;
        let c = audio::mock_render(eng, u32:256)$;
        let s2 = q((c[200]$).0);
        let st2 = live(st).state;

        // Real true -> false transition still honors #when delay.
        paused_raw <- true;
        let _ = audio::mock_render(eng, u32:128)$;
        until live(st).state == `Paused;
        paused_raw <- false;
        let d = audio::mock_render(eng, u32:256)$;
        until live(st).state == `WaitingToResume;
        let s3 = q((d[200]$).0);
        let _ = audio::mock_render(eng, u32:512)$;
        let e = audio::mock_render(eng, u32:128)$;
        until live(st).state == `Playing;
        (s0, st1, s1, st2, s2, s3, q((e[100]$).0))
    }
}"#, prints(r#"[i64:100, "Playing", i64:100, "Playing", i64:100, i64:0, i64:100]"#); FuseExpect::Jit);

// Re-triggering an open engine while another argument is bottom, followed by
// sleep/wake cancelling the unattempted request, keeps the live effect chain
// attached so `&` effect parameters keep updating the running engine.
run!(audio_open_trigger_while_arg_bottom_and_sleep_keeps_live_effects, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let mut on_ = true;
    let mut trig = 1;
    let mut have = true;
    let mut g = 0.0;
    let vol = select have { true => 0.0, false => never() };
    let eng = select on_ {
        true => audio::open(
            #backend: `Mock(u32:1000),
            #volume: vol,
            #fade: duration:0.s,
            #effects: [audio::effect::volume(#volume: &g)],
            trig
        )$,
        false => never()
    };
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let e = once(eng);
    let p = audio::play(e, e ~ dc)$;
    seq {
        let r0 = audio::mock_render(p ~ e, u32:256)$;
        g <- -20.0;
        until live(g) == -20.0;
        let r1 = audio::mock_render(e, u32:256)$;
        have <- false;
        until live(have) == false;
        trig <- 2;
        until live(trig) == 2;
        on_ <- false;
        until live(on_) == false;
        on_ <- true;
        until live(on_) == true;
        have <- true;
        until live(have) == true;
        g <- 0.0;
        until live(g) == 0.0;
        let r2 = audio::mock_render(live(eng), u32:256)$;
        (q((r0[200]$).0), q((r1[200]$).0), q((r2[200]$).0))
    }
}"#, prints("[i64:100, i64:10, i64:100]"); FuseExpect::Jit);

// Writing `false` again to the `#paused` of a playing track does not schedule
// a resume at a delayed `#fade`, which would silence it until then.
run!(audio_track_repeated_paused_false_keeps_playing, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut paused = false;
    let fade = audio::tween(#start_time: `Delayed(duration:500.ms), #duration: duration:0.s);
    let tr = audio::track(#paused, #fade, eng)$;
    let t = once(tr);
    let p = audio::play(t, t ~ dc)$;
    seq {
        let a = audio::mock_render(p ~ eng, u32:1024)$;
        paused <- false;
        let b = audio::mock_render(eng, u32:256)$;
        (q((a[1000]$).0), q((b[200]$).0))
    }
}"#, prints("[i64:100, i64:100]"); FuseExpect::Jit);

// A paused player unpaused while its arm sleeps, with `#fade` gone bad too,
// stays silent at the wake and plays once `#fade` is good.
run!(audio_player_unpaused_while_asleep_waits_for_bad_fade, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(8000, |_| 1.0))$;
    let mut on_ = true;
    let mut paused = true;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing);
    let st = select on_ {
        true => audio::player(#paused, #fade, eng, dc),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    seq {
        let _ = audio::mock_render(eng, u32:256)$;
        until show(live(st)) == "`Paused";
        on_ <- false;
        until live(on_) == false;
        { easing <- `InPowi(i32:-1); paused <- false };
        until live(paused) == false;
        on_ <- true;
        until show(live(st)) == "err";
        let a = audio::mock_render(eng, u32:256)$;
        easing <- `Linear;
        until show(live(st)) == "`Playing";
        let b = audio::mock_render(eng, u32:256)$;
        (q((a[200]$).0), q((b[200]$).0))
    }
}"#, prints("[i64:0, i64:100]"); FuseExpect::Jit);

// A playing player whose pause is blocked on a bad `#fade` when its arm sleeps
// records that the sleep paused the voice, so a later unpause + good `#fade`
// resumes playback instead of dropping the unpause as a repeat.
run!(audio_player_sleep_while_pause_waiting_on_bad_fade_recovers_on_unpause, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let mut on_ = true;
    let mut paused = false;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing);
    let st = select on_ {
        true => audio::player(#paused, #fade, eng, dc),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    seq {
        let a = audio::mock_render(eng, u32:256)$;
        until show(live(st)) == "`Playing";
        { easing <- `InPowi(i32:-1); paused <- true };
        until show(live(st)) == "err";
        on_ <- false;
        until live(on_) == false;
        let _ = audio::mock_render(eng, u32:256)$;
        on_ <- true;
        until live(on_) == true;
        let _ = audio::mock_render(eng, u32:256)$;
        paused <- false;
        until live(paused) == false;
        easing <- `Linear;
        until show(live(st)) == "`Playing";
        let b = audio::mock_render(eng, u32:256)$;
        (q((a[200]$).0), show(live(st)), q((b[200]$).0))
    }
}"#, prints(r#"[i64:100, "`Playing", i64:100]"#); FuseExpect::Jit);

// When two player levels go invalid and the second is mended, the output updates
// to the remaining invalid level's error rather than keeping the mended error,
// and a good level that moves does not flip between the two standing errors.
run!(audio_player_mending_newer_error_surfaces_remaining_error, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let mut vol = 0.0;
    let mut pan = 0.0;
    let mut rate = 1.0;
    let st = audio::player(#volume: vol, #pan, #rate, #fade: duration:0.s, eng, dc);
    let label = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        s => "[s.state]"
    };
    let vol_err = "volume (dB) must be finite and <= 200 dB";
    let pan_err = "pan must be a finite number";
    seq {
        let _ = audio::mock_render(eng, u32:256)$;
        until label(live(st)) == "`Playing";
        vol <- math::nan;
        until label(live(st)) == vol_err;
        let e1 = label(live(st));
        pan <- math::nan;
        until label(live(st)) == pan_err;
        let e2 = label(live(st));
        rate <- 1.5;
        until live(rate) == 1.5;
        let e2_after_rate = label(live(st));
        pan <- 0.0;
        until label(live(st)) == vol_err;
        let e3 = label(live(st));
        vol <- 0.0;
        until label(live(st)) == "`Playing";
        (e1, e2, e2_after_rate, e3, label(live(st)))
    }
}"#, prints(r#"["volume (dB) must be finite and <= 200 dB", "pan must be a finite number", "pan must be a finite number", "volume (dB) must be finite and <= 200 dB", "`Playing"]"#); FuseExpect::Jit);

// On a live bus, mending a newer error (either a bus level or a watched `&`
// effect parameter) while an earlier bus level error still stands surfaces the
// remaining error and recovers once all levels are valid.
run!(audio_bus_mending_newer_error_surfaces_remaining_error, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut vol = 0.0;
    let mut pan = 0.0;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing);
    let tr = audio::track(
        #volume: vol,
        #fade,
        #effects: [audio::effect::panning(#pan: &pan)],
        eng
    );
    let label = |r| select r {
        error as e => select e.0 { `AudioError(m) => m },
        _ => "ok"
    };
    let vol_err = "volume (dB) must be finite and <= 200 dB";
    let easing_err = "easing power must be >= 0";
    let pan_err = "pan must be a finite number";
    seq {
        until label(live(tr)) == "ok";
        vol <- math::nan;
        until label(live(tr)) == vol_err;
        let e1 = label(live(tr));
        easing <- `InPowi(i32:-1);
        until label(live(tr)) == easing_err;
        let e2 = label(live(tr));
        easing <- `Linear;
        until label(live(tr)) == vol_err;
        let e3 = label(live(tr));
        pan <- math::nan;
        until label(live(tr)) == pan_err;
        let e4 = label(live(tr));
        pan <- 0.0;
        until label(live(tr)) == vol_err;
        let e5 = label(live(tr));
        vol <- 0.0;
        until label(live(tr)) == "ok";
        (e1, e2, e3, e4, e5, label(live(tr)))
    }
}"#, prints(r#"["volume (dB) must be finite and <= 200 dB", "easing power must be >= 0", "volume (dB) must be finite and <= 200 dB", "pan must be a finite number", "volume (dB) must be finite and <= 200 dB", "ok"]"#); FuseExpect::Jit);

// The error of an effect's `&` level, a send's level or a clock's speed stands
// while another level of the same bus or clock, a good one, moves.
run!(audio_bus_error_stands_while_a_good_level_moves, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let ret = audio::send(#fade: duration:0.s, eng)$;
    let mut vol = 0.0;
    let mut pan = 0.0;
    let mut level = -6.0;
    let mut bpm = 120.0;
    let mut state: audio::ClockState = `Stopped;
    let tr = audio::track(
        #volume: vol,
        #fade: duration:0.s,
        #effects: [audio::effect::panning(#pan: &pan)],
        #sends: [(ret, &level)],
        eng
    );
    let clk = audio::clock(#speed: `Bpm(bpm), #state, eng);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    seq {
        until show(live(tr)) == "ok";
        until show(live(clk)) == "ok";
        pan <- math::nan;
        until show(live(tr)) == "err";
        vol <- -1.0;
        until live(vol) == -1.0;
        let effect = show(live(tr));
        pan <- 0.0;
        until show(live(tr)) == "ok";
        level <- math::nan;
        until show(live(tr)) == "err";
        vol <- -2.0;
        until live(vol) == -2.0;
        let send = show(live(tr));
        bpm <- math::nan;
        until show(live(clk)) == "err";
        state <- `Running;
        until live(state) == `Running;
        (effect, send, show(live(clk)))
    }
}"#, prints(r#"["err", "err", "err"]"#); FuseExpect::Jit);

// A player whose pause waited for a bad `#fade` when its arm slept is `Paused`
// at the wake, before the engine renders again.
run!(audio_player_pause_waiting_at_sleep_is_paused_at_wake, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let mut on_ = true;
    let mut paused = false;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing);
    let st = select on_ {
        true => audio::player(#paused, #fade, eng, dc),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    seq {
        let _ = audio::mock_render(eng, u32:256)$;
        until show(live(st)) == "`Playing";
        { easing <- `InPowi(i32:-1); paused <- true };
        until show(live(st)) == "err";
        on_ <- false;
        until live(on_) == false;
        on_ <- true;
        until live(on_) == true;
        easing <- `Linear;
        until show(live(st)) != "err";
        show(live(st))
    }
}"#, prints(r#""`Paused""#); FuseExpect::Jit);

// An open engine triggered again with `#effects` whose `&` level has no value
// yet keeps applying live `#volume` and `&` effects while the second open
// waits, survives sleep/wake cancelling the waiting request, and still opens
// the new engine once a later trigger's `&` level arrives.
run!(audio_open_waiting_on_effect_ref_keeps_live_levels_and_survives_sleep, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let mut on_ = true;
    let mut trig = 1;
    let mut other = false;
    let mut vol = 0.0;
    let mut x = 0.0;
    let mut y: f64 = never();
    let fx = select other {
        false => [audio::effect::volume(#volume: &x)],
        true => [audio::effect::panning(#pan: &y)]
    };
    let eng = select on_ {
        true => audio::open(
            #backend: `Mock(u32:1000),
            #volume: vol,
            #fade: duration:0.s,
            #effects: fx,
            trig
        ),
        false => never()
    };
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let first = once(eng$);
    let p = audio::play(first, first ~ dc)$;
    let eng_count = count(eng$);
    seq {
        let r0 = audio::mock_render(p ~ first, u32:256)$;
        { other <- true; trig <- 2 };
        until live(trig) == 2;
        vol <- -20.0;
        until live(vol) == -20.0;
        let r1 = audio::mock_render(live(eng)$, u32:256)$;
        x <- -20.0;
        until live(x) == -20.0;
        let r2 = audio::mock_render(live(eng)$, u32:256)$;
        on_ <- false;
        until live(on_) == false;
        { on_ <- true; vol <- 0.0; x <- 0.0 };
        until live(on_) == true && live(vol) == 0.0 && live(x) == 0.0;
        other <- false;
        until live(other) == false;
        x <- -20.0;
        until live(x) == -20.0;
        let r3 = audio::mock_render(live(eng)$, u32:256)$;
        { other <- true; trig <- 3 };
        until live(trig) == 3;
        let before = live(eng_count);
        y <- 0.0;
        until live(eng_count) == before + 1;
        let r4 = audio::mock_render(live(eng)$, u32:256)$;
        (q((r0[200]$).0), q((r1[200]$).0), q((r2[200]$).0), q((r3[200]$).0), q((r4[200]$).0))
    }
}"#, prints("[i64:100, i64:10, i64:1, i64:10, i64:0]"); FuseExpect::Jit);

// Rebinding a live effect `&` parameter whose previous cell had a waiting
// update or validation error to a cell with no value yet clears the old cell's
// error/waiting state once `#fade` is fixed and applies when the new cell fires.
run!(audio_effect_rebind_to_bottom_ref_clears_old_state, r#"{
    let q = |x: f64| cast<i64>(math::round(x * 100.0))$;
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let mut a = 0.0;
    let mut b: f64 = never();
    let mut use_b = false;
    let mut easing: audio::Easing = `Linear;
    let fade = audio::tween(#duration: duration:0.s, #easing);
    let fx = select use_b {
        false => [audio::effect::volume(#volume: &a)],
        true => [audio::effect::volume(#volume: &b)]
    };
    let tr = audio::track(#fade, #effects: fx, eng);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let first = once(tr$);
    let p = audio::play(first, first ~ dc)$;
    seq {
        let r0 = audio::mock_render(p ~ eng, u32:256)$;
        { easing <- `InPowi(i32:-1); a <- -6.0 };
        until show(live(tr)) == "err";
        use_b <- true;
        until live(use_b) == true;
        easing <- `Linear;
        until show(live(tr)) == "ok";
        b <- -20.0;
        until live(b) == -20.0;
        let r1 = audio::mock_render(eng, u32:256)$;
        (q((r0[200]$).0), show(live(tr)), q((r1[200]$).0))
    }
}"#, prints(r#"[i64:100, "ok", i64:10]"#); FuseExpect::Jit);

// An invalid effect level stops being an error once `#effects` names a cell with
// no value yet, and is one again when `#effects` names it again.
run!(audio_effect_rebind_from_bad_level_to_bottom_ref_clears_error, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut a = 0.0;
    let b: f64 = never();
    let mut use_b = false;
    let fx = select use_b {
        false => [audio::effect::panning(#pan: &a)],
        true => [audio::effect::panning(#pan: &b)]
    };
    let tr = audio::track(#fade: duration:0.s, #effects: fx, eng);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut log = [];
    let note = uniq(show(tr));
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "ok";
        a <- math::nan;
        until live(note) == "err";
        use_b <- true;
        until live(note) == "ok";
        use_b <- false;
        until live(note) == "err";
        a <- 0.5;
        until live(note) == "ok";
        until array::len(live(log)) == 5;
        live(log)
    }
}"#, prints(r#"["ok", "err", "ok", "err", "ok"]"#); FuseExpect::Jit);

// A track and a send that move to another engine with an effect whose `&` level
// has never had a value are bottom until it has one: nothing controls the old bus.
run!(audio_bus_moved_and_waiting_on_effect_ref_is_bottom, r#"{
    let e1 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let e2 = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut moved = false;
    let x = 0.0;
    let mut y: f64 = never();
    let fx = select moved {
        false => [audio::effect::volume(#volume: &x)],
        true => [audio::effect::volume(#volume: &y)]
    };
    let to = select moved { false => e1, true => e2 };
    let tr = audio::track(#fade: duration:0.s, #effects: fx, to);
    let sd = audio::send(#fade: duration:0.s, #effects: fx, to);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut asked: string = never();
    let mut tracks = [];
    let t = "[asked]:[show(asked ~! tr)]";
    tracks <- t ~ array::push(tracks, t);
    let mut sends = [];
    let s = "[asked]:[show(asked ~! sd)]";
    sends <- s ~ array::push(sends, s);
    seq {
        until show(live(tr)) == "ok" && show(live(sd)) == "ok";
        asked <- "before";
        until live(asked) == "before";
        moved <- true;
        until live(moved) == true;
        asked <- "waiting";
        until live(asked) == "waiting";
        y <- 0.0;
        until live(y) == 0.0;
        asked <- "after";
        until array::len(live(tracks)) >= 2 && array::len(live(sends)) >= 2;
        (live(tracks), live(sends))
    }
}"#, prints(r#"[["before:ok", "after:ok"], ["before:ok", "after:ok"]]"#); FuseExpect::Jit);

// A request dropped by a sleep before it was tried takes the error of the
// request it replaced with it: the level that was bad has been mended.
run!(audio_open_dropped_request_forgets_old_error, r#"{
    let mut on_ = true;
    let mut trig = 1;
    let mut vol = math::nan;
    let mut nopause = false;
    let none: bool = never();
    let paused = select nopause { false => false, true => none };
    let eng = select on_ {
        true => audio::open(#backend: `Mock(u32:1000), #volume: vol, #paused, trig),
        false => never()
    };
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut log = [];
    let note = show(eng);
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "err";
        { vol <- 0.0; nopause <- true; trig <- 2 };
        until live(trig) == 2;
        on_ <- false;
        until live(on_) == false;
        { on_ <- true; nopause <- false };
        until live(on_) == true;
        trig <- 3;
        until live(note) == "ok";
        until array::len(live(log)) >= 2;
        live(log)
    }
}"#, prints(r#"["err", "ok"]"#); FuseExpect::Jit);

// The error of a request that failed is not shown again while the one that
// replaced it waits for an effect level.
run!(audio_open_waiting_request_forgets_old_error, r#"{
    let mut trig = 1;
    let mut vol = math::nan;
    let mut other = false;
    let x = 0.0;
    let mut y: f64 = never();
    let fx = select other {
        false => [audio::effect::panning(#pan: &x)],
        true => [audio::effect::panning(#pan: &y)]
    };
    let eng = audio::open(#backend: `Mock(u32:1000), #volume: vol, #effects: fx, trig);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut log = [];
    let note = show(eng);
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "err";
        { vol <- 0.0; other <- true; trig <- 2 };
        until live(trig) == 2;
        vol <- -1.0;
        until live(vol) == -1.0;
        y <- 0.0;
        until live(note) == "ok";
        until array::len(live(log)) >= 2;
        live(log)
    }
}"#, prints(r#"["err", "ok"]"#); FuseExpect::Jit);

// A source that waits on a bottom argument when the arm sleeps is dropped, and
// the player is as it was: its sound has ended.
run!(audio_player_dropped_source_keeps_stopped_status, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let s1 = audio::from_pcm(#sample_rate: u32:1000, array::init(300, |_| 1.0))$;
    let s2 = audio::from_pcm(#sample_rate: u32:1000, array::init(900, |_| 1.0))$;
    let mut on_ = true;
    let mut src = s1;
    let mut nopan = false;
    let none: f64 = never();
    let pan = select nopan { false => 0.0, true => none };
    let st = select on_ {
        true => audio::player(#fade: duration:0.s, #pan, eng, src),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    let mut log = [];
    let note = show(st);
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "`Playing";
        let _ = audio::mock_render(eng, u32:1024)$;
        until live(note) == "`Stopped";
        { nopan <- true; src <- s2 };
        until live(nopan) == true;
        on_ <- false;
        until live(on_) == false;
        { on_ <- true; nopan <- false };
        until live(on_) == true;
        src <- s1;
        until live(note) == "`Playing";
        until array::len(live(log)) >= 4;
        live(log)
    }
}"#, prints(r#"["`Playing", "`Stopped", "`Stopped", "`Playing"]"#); FuseExpect::Jit);

// The same with an error standing, of the source before: its level is mended, so
// the wake shows no error.
run!(audio_player_dropped_source_forgets_old_error, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let s1 = audio::from_pcm(#sample_rate: u32:1000, array::init(300, |_| 1.0))$;
    let s2 = audio::from_pcm(#sample_rate: u32:1000, array::init(900, |_| 1.0))$;
    let mut on_ = true;
    let mut src = s1;
    let mut rate = math::nan;
    let mut nopan = false;
    let none: f64 = never();
    let pan = select nopan { false => 0.0, true => none };
    let st = select on_ {
        true => audio::player(#fade: duration:0.s, #rate, #pan, eng, src),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    let mut log = [];
    let note = show(st);
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "err";
        { rate <- 1.0; nopan <- true; src <- s2 };
        until live(nopan) == true;
        on_ <- false;
        until live(on_) == false;
        { on_ <- true; nopan <- false };
        until live(on_) == true;
        src <- s1;
        until live(note) == "`Playing";
        until array::len(live(log)) >= 2;
        live(log)
    }
}"#, prints(r#"["err", "`Playing"]"#); FuseExpect::Jit);

// A track or send whose creation failed restores its standing error after
// another argument goes bottom and returns, even while `#effects` names an
// unready `&` ref.
run!(audio_failed_bus_waiting_on_effect_ref_restores_error_after_bottom, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let mut vol = math::nan;
    let mut have = true;
    let none: duration = never();
    let fade = select have { true => duration:0.s, false => none };
    let x = 0.0;
    let mut y: f64 = never();
    let mut use_y = false;
    let fx = select use_y {
        false => [audio::effect::panning(#pan: &x)],
        true => [audio::effect::panning(#pan: &y)]
    };
    let tr = audio::track(#volume: vol, #fade, #effects: fx, eng);
    let sd = audio::send(#volume: vol, #fade, #effects: fx, eng);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut asked: string = never();
    let mut tracks = [];
    let t = "[asked]:[show(asked ~! tr)]";
    tracks <- t ~ array::push(tracks, t);
    let mut sends = [];
    let s = "[asked]:[show(asked ~! sd)]";
    sends <- s ~ array::push(sends, s);
    seq {
        until show(live(tr)) == "err" && show(live(sd)) == "err";
        asked <- "born";
        until live(asked) == "born";
        { use_y <- true; have <- false };
        until live(have) == false;
        have <- true;
        until live(have) == true;
        asked <- "back";
        until live(asked) == "back";
        { vol <- 0.0; y <- 0.0 };
        until show(live(tr)) == "ok" && show(live(sd)) == "ok";
        asked <- "ok";
        until array::len(live(tracks)) >= 3 && array::len(live(sends)) >= 3;
        (live(tracks), live(sends))
    }
}"#, prints(r#"[["born:err", "back:err", "ok:ok"], ["born:err", "back:err", "ok:ok"]]"#); FuseExpect::Jit);

// The same for an engine.
run!(audio_failed_open_waiting_on_effect_ref_restores_error_after_bottom, r#"{
    let mut vol = math::nan;
    let mut have = true;
    let none: duration = never();
    let fade = select have { true => duration:0.s, false => none };
    let x = 0.0;
    let mut y: f64 = never();
    let mut use_y = false;
    let fx = select use_y {
        false => [audio::effect::panning(#pan: &x)],
        true => [audio::effect::panning(#pan: &y)]
    };
    let eng = audio::open(#backend: `Mock(u32:1000), #volume: vol, #fade, #effects: fx, null);
    let show = |r| select r { error as _ => "err", _ => "ok" };
    let mut asked: string = never();
    let mut log = [];
    let line = "[asked]:[show(asked ~! eng)]";
    log <- line ~ array::push(log, line);
    seq {
        until show(live(eng)) == "err";
        asked <- "born";
        until live(asked) == "born";
        { use_y <- true; have <- false };
        until live(have) == false;
        have <- true;
        until live(have) == true;
        asked <- "back";
        until live(asked) == "back";
        { vol <- 0.0; y <- 0.0 };
        until show(live(eng)) == "ok";
        asked <- "ok";
        until array::len(live(log)) >= 3;
        live(log)
    }
}"#, prints(r#"["born:err", "back:err", "ok:ok"]"#); FuseExpect::Jit);

// A playing player whose switch to a new source fails validation, and whose
// next source waits on a bottom argument when the arm sleeps, stays bottom at
// the wake rather than fabricating `Stopped`.
run!(audio_player_dropped_source_after_failed_switch_stays_bottom, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let s1 = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let s2 = audio::from_pcm(#sample_rate: u32:1000, array::init(30000, |_| 1.0))$;
    let mut on_ = true;
    let mut src = s1;
    let mut rate = 1.0;
    let mut nopan = false;
    let none: f64 = never();
    let pan = select nopan { false => 0.0, true => none };
    let st = select on_ {
        true => audio::player(#fade: duration:0.s, #rate, #pan, eng, src),
        false => never()
    };
    let show = |r| select r { error as _ => "err", s => "[s.state]" };
    let mut log = [];
    let note = show(st);
    log <- note ~ array::push(log, note);
    seq {
        until live(note) == "`Playing";
        { rate <- math::nan; src <- s2 };
        until live(note) == "err";
        { rate <- 1.0; nopan <- true; src <- s1 };
        until live(nopan) == true;
        on_ <- false;
        until live(on_) == false;
        { on_ <- true; nopan <- false };
        until live(on_) == true;
        src <- s2;
        until live(note) == "`Playing";
        until array::len(live(log)) >= 3;
        live(log)
    }
}"#, prints(r#"["`Playing", "err", "`Playing"]"#); FuseExpect::Jit);
