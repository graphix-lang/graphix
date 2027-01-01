use crate::types::{
    AudioError, ClockSpeedSpec, EasingSpec, LoopSpec, validate_db, validate_mix,
    validate_pan, validate_rate,
};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, refused},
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
    assert!(validate_db(f64::NAN).is_err());
    assert!(validate_db(f64::INFINITY).is_err());
    assert!(validate_db(f64::NEG_INFINITY).is_err());
}

#[test]
fn rate_pan_mix_easing_clock_validation() {
    assert_eq!(validate_rate(1.5).unwrap().0, 1.5);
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
fn loop_spec_resolution_prevents_empty_regions() {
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
}

run!(db_amp_conversion_and_silence, r#"{
    let a = audio::db_to_amp(0.0);
    let b = audio::db_to_amp(audio::silence);
    let c = audio::db_to_amp(-100.0);
    let d = audio::db_to_amp(-6.0);
    let r0 = audio::amp_to_db(1.0);
    let r1 = audio::amp_to_db(0.0);
    let r2 = audio::amp_to_db(-1.0);
    let r3 = audio::amp_to_db(0.5);
    audio::silence == -60.0
        && a == 1.0 && b == 0.0 && c == 0.0 && d > 0.50 && d < 0.502
        && r0 == 0.0 && r1 == -60.0 && r2 == -60.0 && math::abs(r3 - (-6.0206)) < 0.01
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(from_pcm_validation_errors, r#"{
    let r0 = audio::from_pcm(#sample_rate: u32:0, [0.5]);
    let r1 = audio::from_pcm([]);
    let r2 = audio::from_pcm([math::nan]);
    let r3 = audio::from_pcm([(0.0, math::infinity)]);
    let is_err = |r| select r { error as _ => true, _ => false };
    is_err(r0) && is_err(r1) && is_err(r2) && is_err(r3)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(open_mock_validation_errors, r#"{
    let r0 = audio::open(#backend: `Mock(u32:0), null);
    let r1 = audio::open(#backend: `Mock(u32:44100), #volume: math::nan, null);
    let is_err = |r| select r { error as _ => true, _ => false };
    is_err(r0) && is_err(r1)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(slice_metadata_and_bounds, r#"{
    let s = audio::from_pcm(#sample_rate: u32:1000, [
        0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0
    ])$;
    let sub = audio::slice(#start: duration:2.ms, #end: duration:8.ms, s)$;
    let nested = audio::slice(#start: duration:1.ms, #end: duration:4.ms, sub)$;
    let bad0 = audio::slice(#start: duration:5.ms, #end: duration:5.ms, s);
    let bad1 = audio::slice(#start: duration:0.s, #end: duration:20.ms, s);
    let is_err = |r| select r { error as _ => true, _ => false };
    audio::sample_rate(s) == u32:1000
        && audio::duration(s) == duration:10.ms
        && audio::duration(sub) == duration:6.ms
        && audio::duration(nested) == duration:3.ms
        && is_err(bad0)
        && is_err(bad1)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(player_fade_out_smoothly_reduces_gain, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, [
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0
    ])$;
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
        (before[32]$).0 > 0.99
            && (mid[64]$).0 > 0.01 && (mid[64]$).0 < 0.95
            && (after[200]$).0 < 0.001
            && live(st).state == `Paused
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(open_and_track_in_seq_stay_unpaused_across_steps, r#"seq {
    let eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let bus = audio::track(#volume: -6.0, eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, [
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0
    ])$;
    audio::play(bus, dc)$;
    let rendered = audio::mock_render(eng, u32:16)$;
    math::abs((rendered[8]$).0 - audio::db_to_amp(-6.0)) < 0.01
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_volume_and_panning_live_ref_tuning, r#"{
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
        let expected_l = 0.8 * audio::db_to_amp(-6.0) * math::sqrt_2;
        math::abs((f1[200]$).0 - 0.8) < 0.02
            && math::abs((f1[200]$).1 - 0.8) < 0.02
            && math::abs((f2[200]$).0 - expected_l) < 0.02
            && math::abs((f2[200]$).1) < 0.001
            && live(tr_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_place_ref_tuning, r#"{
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
        let expected = 0.8 * audio::db_to_amp(-6.0);
        math::abs((f1[200]$).0 - 0.8) < 0.02
            && math::abs((f2[200]$).0 - expected) < 0.02
            && math::abs((f2[200]$).1 - expected) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_filter_live_cutoff_and_mode, r#"{
    let eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let mut mode: audio::effect::FilterMode = `LowPass;
    let mut cutoff = 100.0;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::filter(#mode: &mode, #cutoff: &cutoff)],
        eng
    )$;
    // 1000 Hz square-ish signal at 4000 Hz sample rate (well above 100 Hz cutoff).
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
        peak(f_lp) < 0.15 && peak(f_hp) > 0.6
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_distortion_eq_and_compressor, r#"{
    let eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let dc = audio::from_pcm(#sample_rate: u32:4000, array::init(2000, |_| 0.8))$;

    // Distortion HardClip vs SoftClip at +6 dB drive (~2x), plus invalid -60 dB drive rejection.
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
    let bad_dist_err = select bad_dist { error as _ => true, _ => false };

    // EQ LowShelf cut (-6 dB) on DC signal.
    let eq_eng = audio::open(#backend: `Mock(u32:4000), #fade: duration:0.s, null)$;
    let eq_tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::eq(#kind: &`LowShelf, #frequency: &500.0, #gain: &-6.0)],
        eq_eng
    )$;

    // Compressor attenuates signal well above threshold (-12 dB) at 4:1 ratio.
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
        // HardClip at ~2x drive clips 0.8*2=1.6 to 1.0, then divides by 2 => ~0.50.
        // SoftClip: 1.6 / 2.6 / 2 => ~0.308.
        bad_dist_err
            && math::abs((f_hard[200]$).0 - 0.50) < 0.03
            && math::abs((f_soft[200]$).0 - 0.308) < 0.03
            && (f_eq[450]$).0 < 0.55 && (f_eq[450]$).0 > 0.30
            && (f_cmp[450]$).0 < 0.55 && (f_cmp[450]$).0 > 0.25
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_reverb_and_delay_with_nested_feedback, r#"{
    // Reverb on an impulse produces a non-zero tail after the impulse.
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

    // Delay of 10ms at 1000 Hz (= 10 samples) with a nested volume effect in the feedback loop.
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
    let bad_delay = audio::track(
        #effects: [audio::effect::delay(#time: duration:0.s)],
        del_eng
    );
    let bad_delay_err = select bad_delay { error as _ => true, _ => false };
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
        // Render 4096 frames (~93ms) so Freeverb's comb filters (~25-37ms) output wet tail.
        let _ = audio::mock_render(pr ~ rev_eng, u32:2048)$;
        let rev_tail = audio::mock_render(rev_eng, u32:2048)$;
        let d1 = audio::mock_render(pd ~ del_eng, u32:32)$;
        // Tune nested feedback volume to silence and verify delay decays to 0.
        inner_db <- audio::silence;
        until live(inner_db) == audio::silence;
        let _ = audio::mock_render(del_eng, u32:256)$;
        let d2 = audio::mock_render(del_eng, u32:64)$;
        bad_delay_err
            && max_abs(rev_tail) > 0.001
            && math::abs((d1[0]$).0) < 0.001
            && math::abs((d1[10]$).0 - 0.8) < 0.02
            && math::abs((d1[20]$).0 - 0.8) < 0.02
            && max_abs(d2) < 0.001
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_structural_change_refused, r#"{
    let mut eng_fx = [audio::effect::volume(#volume: &0.0)];
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, #effects: eng_fx, null);
    let mut fx = [audio::effect::volume(#volume: &0.0)];
    let tr = audio::track(#fade: duration:0.s, #effects: fx, eng$);
    let mut send_fx = [audio::effect::panning(#pan: &0.0)];
    let s = audio::send(#fade: duration:0.s, #effects: send_fx, eng$);
    let mut sends: Array<(audio::Send, &f64)> = [];
    let tr_sends = audio::track(#fade: duration:0.s, #sends: sends, eng$);
    let is_err = |r| select r { error as _ => true, _ => false };
    seq {
        let _ = tr$;
        let sv = s$;
        let _ = tr_sends$;
        fx <- [audio::effect::panning(#pan: &0.0)];
        until is_err(live(tr));
        send_fx <- [];
        until is_err(live(s));
        sends <- [(sv, &0.0)];
        until is_err(live(tr_sends));
        eng_fx <- [];
        until is_err(live(eng));
        true
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(send_tracks_and_main_track_master_volume_and_effects, r#"{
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
    // Kira sends are post-fader: dry sits on both channels (0.3), while wet_bus pans
    // its copy hard-right (+0.3 * sqrt(2) * send_gain on right only).
    let tr = audio::track(
        #volume: 0.0,
        #fade: duration:0.s,
        #sends: [(wet_bus, &send_db)],
        eng
    )$;
    let tr_fires = count(tr);
    let cross_err = audio::track(#sends: [(wet_bus, &0.0)], other_eng);
    let cross_is_err = select cross_err { error as _ => true, _ => false };
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.3))$;
    let p = audio::play(tr, dc)$;
    seq {
        let f1 = audio::mock_render(p ~ eng, u32:256)$;
        // Tune send level down by 6 dB live without recreating track.
        send_db <- -6.0;
        until live(send_db) == -6.0;
        let f2 = audio::mock_render(eng, u32:256)$;
        // MainTrack volume (-6 dB) and MainTrack effect (-6 dB) must BOTH scale dry and wet!
        master_db <- -6.0;
        master_fx_db <- -6.0;
        until live(master_db) == -6.0 && live(master_fx_db) == -6.0;
        let f3 = audio::mock_render(eng, u32:256)$;
        let dry = 0.3;
        let wet0 = dry * math::sqrt_2;
        let wet6 = wet0 * audio::db_to_amp(-6.0);
        let mscale = audio::db_to_amp(-12.0);
        cross_is_err
            && math::abs((f1[200]$).0 - dry) < 0.02
            && math::abs((f1[200]$).1 - (dry + wet0)) < 0.02
            && math::abs((f2[200]$).0 - dry) < 0.02
            && math::abs((f2[200]$).1 - (dry + wet6)) < 0.02
            && math::abs((f3[200]$).0 - dry * mscale) < 0.02
            && math::abs((f3[200]$).1 - (dry + wet6) * mscale) < 0.02
            && live(tr_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(clock_beat_scheduling_ticks_and_cross_engine_refusal, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let other_eng = audio::open(#backend: `Mock(u32:1000), null)$;
    let mut clk_state: audio::ClockState = `Stopped;
    // 2 Hz => 1 tick = 500 ms = 500 frames at 1000 Hz (4x larger than 128-frame chunks).
    let clk = audio::clock(#speed: `Hz(2.0), #state: clk_state, eng)$;
    let tick = audio::clock_ticks(clk);
    let mut sample_trig: [null, i64] = never();
    let snap = audio::clock_time(clk, sample_trig);

    // 200ms tones at distinct amplitudes so we can tell which beat fired.
    let s1 = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.4))$;
    let s2 = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.8))$;

    let cross = audio::play(
        #when: `At({ clock: clk, ticks: u64:1, fraction: 0.0 }),
        other_eng,
        s1
    );
    let cross_is_err = select cross { error as _ => true, _ => false };

    seq {
        // Schedule beat 1 and beat 2 while stopped, then start the clock (Kira's beat example).
        audio::play(#when: `At({ clock: clk, ticks: u64:1, fraction: 0.0 }), eng, s1)$;
        audio::play(#when: `At({ clock: clk, ticks: u64:2, fraction: 0.0 }), eng, s2)$;
        clk_state <- `Running;
        until live(clk_state) == `Running;
        // Render 1536 frames (3.072 ticks): beat 1 crosses at chunk 4 (~frame 384..512),
        // beat 2 crosses at chunk 8 (~frame 896..1024).
        let frames = audio::mock_render(eng, u32:1536)$;
        until live(tick).ticks >= u64:3;
        sample_trig <- 1;
        until live(snap).ticks >= u64:3;
        // Pause holds ticks; Stop resets to 0.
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
        cross_is_err
            && math::abs((frames[200]$).0) < 0.001
            && math::abs((frames[450]$).0 - 0.4) < 0.02
            && math::abs((frames[700]$).0) < 0.001
            && math::abs((frames[950]$).0 - 0.8) < 0.02
            && paused_ticks == u64:3
            && stopped_ticks == u64:0
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(start_time_delayed_and_after, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let clk = audio::clock(#speed: `Hz(2.0), #state: `Running, eng)$;
    let s_del = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.3))$;
    let s_aft = audio::from_pcm(#sample_rate: u32:1000, array::init(200, |_| 0.6))$;
    seq {
        // Delayed by 300ms (~frame 256..384 chunk).
        audio::play(#when: `Delayed(duration:300.ms), eng, s_del)$;
        // After 2.0 ticks from tick 0.0 (= 1000ms, ~frame 896..1024 chunk).
        audio::play(#when: `After({ clock: clk, ticks: 2.0 }), eng, s_aft)$;
        let frames = audio::mock_render(eng, u32:1280)$;
        math::abs((frames[100]$).0) < 0.001
            && math::abs((frames[350]$).0 - 0.3) < 0.02
            && math::abs((frames[650]$).0) < 0.001
            && math::abs((frames[950]$).0 - 0.6) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(start_time_delayed_after_next_beat_and_clock_tween, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    // 2 Hz => 1 tick = 500 ms = 500 frames at 1000 Hz (well above 128-frame chunk size).
    let clk = audio::clock(#speed: `Hz(2.0), #state: `Running, eng)$;
    let mut tr_vol = 0.0;
    let mut tr_fade: audio::Tween = duration:0.s;
    let tr = audio::track(#volume: tr_vol, #fade: tr_fade, eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(3000, |_| 0.8))$;

    seq {
        // Advance 256 frames (tick 0.512).
        let _ = audio::mock_render(eng, u32:256)$;
        // NextBeat(every: 2) from tick 0.512 snaps to tick 2.0 (frame 1000, +744 frames).
        audio::play(#when: `NextBeat({ clock: clk, every: u64:2 }), tr, dc)$;
        // Schedule a clock-timed tween to drop track volume to -6 dB at tick 4.0 (frame 2000).
        tr_fade <- audio::tween(
            #start_time: `At({ clock: clk, ticks: u64:4, fraction: 0.0 }),
            #duration: duration:0.s,
            #easing: `OutPowf(2.0)
        );
        until live(tr_fade) != duration:0.s;
        tr_vol <- -6.0;
        until live(tr_vol) == -6.0;
        let frames = audio::mock_render(eng, u32:2560)$;
        // Frame 200 (~tick 0.91): silent before beat 2.
        // Frame 1200 (~tick 2.91): playing at 0 dB (~0.8).
        // Frame 2200 (~tick 4.91): after tick 4 tween dropped volume to -6 dB (~0.4).
        math::abs((frames[200]$).0) < 0.001
            && math::abs((frames[1200]$).0 - 0.8) < 0.02
            && math::abs((frames[2200]$).0 - 0.8 * audio::db_to_amp(-6.0)) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(player_when_on_launch_and_unpause, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    // 2 Hz => 1 tick = 500 frames.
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
        // 256 frames (tick 0.512 < 1.0): silent before launch at beat 1.
        let f_before_launch = audio::mock_render(eng, u32:256)$;
        // +512 frames (tick 1.536): crosses beat 1, plays at 0.8.
        let f_launched = audio::mock_render(eng, u32:512)$;
        // Pause immediately, then arm unpause for beat 3 (1500 frames).
        paused <- true;
        until live(paused) == true;
        let _ = audio::mock_render(eng, u32:256)$;
        until live(st).state == `Paused;
        when <- `At({ clock: clk, ticks: u64:3, fraction: 0.0 });
        until live(when) != `At({ clock: clk, ticks: u64:1, fraction: 0.0 });
        paused <- false;
        until live(paused) == false;
        // Clock is at ~2.048; render 128 frames (~2.304 < 3.0) -> WaitingToResume + silent!
        let f_waiting = audio::mock_render(eng, u32:128)$;
        until live(st).state == `WaitingToResume;
        // Render 768 frames (~3.84): crosses beat 3, passes 1-chunk fade ramp, plays at 0.8!
        let f_resumed = audio::mock_render(eng, u32:768)$;
        until live(st).state == `Playing;
        math::abs((f_before_launch[128]$).0) < 0.001
            && math::abs((f_launched[400]$).0 - 0.8) < 0.02
            && math::abs((f_waiting[64]$).0) < 0.001
            && math::abs((f_resumed[680]$).0 - 0.8) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_rebind_same_structure_different_ref, r#"{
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
        // Same structure (`[Volume]`), swapped to watch `&b` (-6 dB).
        fx <- [audio::effect::volume(#volume: &b)];
        until live(fx) != [audio::effect::volume(#volume: &a)];
        let f2 = audio::mock_render(eng, u32:256)$;
        // Subsequent live writes to `b` (-12 dB) must follow through.
        b <- -12.0;
        until live(b) == -12.0;
        let f3 = audio::mock_render(eng, u32:256)$;
        math::abs((f1[200]$).0 - 0.8) < 0.02
            && math::abs((f2[200]$).0 - 0.8 * audio::db_to_amp(-6.0)) < 0.02
            && math::abs((f3[200]$).0 - 0.8 * audio::db_to_amp(-12.0)) < 0.02
            && live(tr_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(clock_live_speed_and_validation_errors, r#"{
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
    let is_err = |r| select r { error as _ => true, _ => false };
    seq {
        // 1024 frames at 1 Hz => ~1.024 ticks.
        let _ = audio::mock_render(eng, u32:1024)$;
        trig <- 1;
        until live(trig) == 1;
        let t1 = live(snap).ticks;
        // Double speed to 4 Hz => next 1024 frames adds ~4.096 ticks (total >= 5).
        speed <- `Hz(4.0);
        until live(speed) == `Hz(4.0);
        let _ = audio::mock_render(eng, u32:1024)$;
        trig <- 2;
        until live(trig) == 2;
        let t2 = live(snap).ticks;
        t1 == u64:1
            && t2 >= u64:5
            && is_err(bad_clk)
            && is_err(bad_frac)
            && is_err(bad_every)
            && is_err(bad_after)
            && is_err(bad_ease)
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(effect_custom_stateless_waveshaper, r#"{
    let eng = audio::open(#backend: `Mock(u32:1000), #fade: duration:0.s, null)$;
    let tr = audio::track(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, math::tanh(l * 3.0), math::tanh(r * 3.0)))],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(512, |_| 0.5))$;
    let p = audio::play(tr, dc)$;
    let f = audio::mock_render(p ~ eng, u32:256)$;
    let want = math::tanh(1.5);
    math::abs((f[128]$).0 - want) < 0.002 && math::abs((f[128]$).1 - want) < 0.002
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

run!(effect_custom_stateful_lowpass_with_live_param, r#"{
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
        let tail_low = peak(f_low[128..256]$);
        let tail_high = peak(f_high[128..256]$);
        tail_low < 0.2 && tail_high > 0.7 && live(tr_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

run!(effect_custom_struct_state_place_ref_helper_and_generic_fn, r#"{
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
        // First pass: (0.8 * 0.25 + 0.1) * 2 = 0.6; right: (0.8 * 0.25) * 2 = 0.4
        // Second pass: (0.8 * 0.5 + 0.1) * 2 = 1.0; right: (0.8 * 0.5) * 2 = 0.8
        math::abs((f1[128]$).0 - 0.6) < 0.01
            && math::abs((f1[128]$).1 - 0.4) < 0.01
            && math::abs((f2[200]$).0 - 1.0) < 0.01
            && math::abs((f2[200]$).1 - 0.8) < 0.01
            && live(tr_fires) == 1
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

run!(effect_custom_on_engine_send_and_inside_delay, r#"{
    // Engine custom effect halves left and keeps right.
    let eng = audio::open(
        #backend: `Mock(u32:1000),
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, l * 0.5, r))],
        null
    )$;
    // Send bus with custom inverter (`-l`, `-r`).
    let inv_send = audio::send(
        #fade: duration:0.s,
        #effects: [audio::effect::custom(|s, _, l, r, _| (s, -l, -r))],
        eng
    )$;
    let mut send_lvl = 0.0;
    // Track with delay whose feedback path contains a custom 0.5x attenuator.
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
        // 1) Kira Delay runs feedback_effects on the delayed tap before output:
        // impulse 0.8 at t=0 -> 1st echo at t=10 is 0.4 (engine halves left to 0.2),
        // 2nd echo at t=20 is 0.2.
        let _ = audio::play(tr_delay, impulse)$;
        let fd = audio::mock_render(eng, u32:64)$;
        let echo1_r = (fd[10]$).1;
        let echo2_r = (fd[20]$).1;
        let echo1_l = (fd[10]$).0;
        // 2) Send bus custom inverter cancels dry unity track on both channels (dry + (-dry) == 0).
        let _ = audio::play(tr_send_unity, dc)$;
        let fs = audio::mock_render(eng, u32:128)$;
        math::abs(echo1_r - 0.4) < 0.02
            && math::abs(echo2_r - 0.2) < 0.02
            && math::abs(echo1_l - 0.2) < 0.02
            && math::abs((fs[64]$).0) < 0.01
            && math::abs((fs[64]$).1) < 0.01
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

run!(effect_custom_structural_refusal_and_param_rebind, r#"{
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
        // Same process + state, rebound to `&p2`: succeeds live!
        fx <- fx2;
        until live(fx) == fx2;
        let f_b = audio::mock_render(eng, u32:256)$;
        p2 <- 0.75;
        until live(p2) == 0.75;
        let f_c = audio::mock_render(eng, u32:256)$;
        // Structural change (different process) returns AudioError and keeps running track intact.
        fx <- fx_bad_proc;
        let err_proc = await(tr_err);
        // Structural change (different initial state) also returns AudioError.
        fx <- fx_bad_state;
        let err_state = await(tr_err);
        let f_d = audio::mock_render(eng, u32:256)$;
        (
            math::abs((f_a[128]$).0 - 0.4) < 0.02
                && math::abs((f_b[128]$).0 - 0.2) < 0.02
                && math::abs((f_c[128]$).0 - 0.6) < 0.02
                && math::abs((f_d[128]$).0 - 0.6) < 0.02
                && live(tr_fires) == 1,
            err_proc,
            err_state
        )
    }
}"#, |v: Result<&Value>| {
    let Ok(Value::Array(arr)) = v else { return false };
    let [Value::Bool(true), Value::String(e1), Value::String(e2)] = &**arr else {
        return false;
    };
    e1.contains("structurally") && e2.contains("structurally")
}; FuseExpect::Jit; jit_only);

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
    refused("custom callback cannot capture mutable binding `mut_gain`");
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

run!(effect_custom_runtime_bottom_and_nan_sanitized, r#"{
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
        #effects: [audio::effect::custom(|s, _, l, _, _| (s, 0.0 / 0.0, 1.0 / (l - l)))],
        eng
    )$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, array::init(4000, |_| 0.8))$;
    let p_bot = audio::play(tr_bot, dc)$;
    let p_nan = audio::play(tr_nan, dc)$;
    seq {
        // denom == 0 -> integer div-by-zero bottoms -> outputs 0.0; tr_nan outputs NaN/Inf -> sanitized to 0.0.
        let f1 = audio::mock_render((p_bot, p_nan) ~ eng, u32:16)$;
        denom <- 2;
        until live(denom) == 2;
        let f2 = audio::mock_render(eng, u32:256)$;
        // denom == 2 -> 10 / 2 * 0.1 = 0.5 -> 0.8 * 0.5 = 0.4!
        (f1[8]$).0 == 0.0
            && (f1[8]$).1 == 0.0
            && math::abs((f2[200]$).0 - 0.4) < 0.02
            && math::abs((f2[200]$).1 - 0.4) < 0.02
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit; jit_only);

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
