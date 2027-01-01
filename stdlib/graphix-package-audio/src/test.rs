use crate::types::{AudioError, LoopSpec, linear_to_db, validate_pan, validate_rate};
use anyhow::Result;
use graphix_package_core::{run, testing::FuseExpect};
use kira::Decibels;
use netidx_value::Value;
use std::time::Duration;

#[test]
fn linear_to_db_bounds() {
    assert_eq!(linear_to_db(1.0).unwrap(), Decibels::IDENTITY);
    assert_eq!(linear_to_db(0.0).unwrap(), Decibels::SILENCE);
    assert_eq!(linear_to_db(-0.0).unwrap(), Decibels::SILENCE);
    assert!((linear_to_db(0.5).unwrap().0 - (-6.0206)).abs() < 0.01);
    assert_eq!(linear_to_db(1e-12).unwrap(), Decibels::SILENCE);
    assert!(linear_to_db(-0.1).is_err());
    assert!(linear_to_db(f64::NAN).is_err());
    assert!(linear_to_db(f64::INFINITY).is_err());
}

#[test]
fn rate_and_pan_validation() {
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

run!(db_pure_and_fused, r#"{
    let a = audio::db(0.0);
    let b = audio::db(-60.0);
    let c = audio::db(-100.0);
    let d = audio::db(-6.0);
    a == 1.0 && b == 0.0 && c == 0.0 && d > 0.50 && d < 0.502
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
    let r1 = audio::open(#backend: `Mock(u32:44100), #volume: -0.5, null);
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
    let bus = audio::track(#volume: audio::db(-6.0), eng)$;
    let dc = audio::from_pcm(#sample_rate: u32:1000, [
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,
        1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0
    ])$;
    audio::play(bus, dc)$;
    let rendered = audio::mock_render(eng, u32:16)$;
    math::abs((rendered[8]$).0 - audio::db(-6.0)) < 0.01
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);
