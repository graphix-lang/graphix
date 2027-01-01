use crate::types::{AudioError, SoundValue};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_compiler::rep;
use graphix_derive::builtin;
use kira::{
    Decibels, Frame,
    sound::static_sound::{StaticSoundData, StaticSoundSettings},
};
use netidx_value::{PBytes, Value};
use poolshark::local::LPooled;
use std::{io::Cursor, sync::Arc as StdArc, time::Duration};
use triomphe::Arc;

async fn blocking<T: Send + 'static>(
    f: impl FnOnce() -> Result<T, AudioError> + Send + 'static,
) -> Result<T, AudioError> {
    tokio::task::spawn_blocking(f)
        .await
        .map_err(|e| AudioError::msg(format_compact!("spawn_blocking failed: {e}")))?
}

#[builtin]
pub(crate) async fn audio_load(path: ArcStr) -> Result<SoundValue, AudioError> {
    blocking(move || {
        let data = StaticSoundData::from_file(&*path)
            .map_err(|e| AudioError::msg(format_compact!("load {path}: {e}")))?;
        if data.num_frames() == 0 {
            return Err(AudioError::msg(format_compact!("load {path}: empty audio")));
        }
        Ok(SoundValue { inner: Arc::new(data) })
    })
    .await
}

#[builtin]
pub(crate) async fn audio_decode(data: PBytes) -> Result<SoundValue, AudioError> {
    blocking(move || {
        let decoded = StaticSoundData::from_cursor(Cursor::new((*data).clone()))
            .map_err(|e| AudioError::msg(format_compact!("decode audio: {e}")))?;
        if decoded.num_frames() == 0 {
            return Err(AudioError::static_msg(literal!("decode audio: empty audio")));
        }
        Ok(SoundValue { inner: Arc::new(decoded) })
    })
    .await
}

#[builtin(cached)]
pub(crate) fn audio_from_pcm(
    sample_rate: u32,
    samples: &Value,
) -> Result<SoundValue, AudioError> {
    if sample_rate == 0 {
        return Err(AudioError::static_msg(literal!("sample_rate must be > 0")));
    }
    let Value::Array(arr) = samples else {
        return Err(AudioError::static_msg(literal!("samples must be an array")));
    };
    if arr.is_empty() {
        return Err(AudioError::static_msg(literal!("samples must not be empty")));
    }
    let mut frames: LPooled<Vec<Frame>> = LPooled::take();
    frames.reserve(arr.len());
    match &arr[0] {
        Value::F64(_) => {
            for v in arr.iter() {
                let Value::F64(s) = v else {
                    return Err(AudioError::static_msg(literal!(
                        "mono pcm samples must be f64"
                    )));
                };
                if !s.is_finite() {
                    return Err(AudioError::static_msg(literal!(
                        "pcm sample must be finite"
                    )));
                }
                frames.push(Frame::from_mono(*s as f32));
            }
        }
        _ => {
            for v in arr.iter() {
                let Some([Value::F64(l), Value::F64(r)]) = rep::tuple_elems(v) else {
                    return Err(AudioError::static_msg(literal!(
                        "stereo pcm samples must be (f64, f64) tuples"
                    )));
                };
                if !l.is_finite() || !r.is_finite() {
                    return Err(AudioError::static_msg(literal!(
                        "pcm sample must be finite"
                    )));
                }
                frames.push(Frame::new(*l as f32, *r as f32));
            }
        }
    }
    let frames: StdArc<[Frame]> = StdArc::from_iter(frames.drain(..));
    let data = StaticSoundData {
        sample_rate,
        frames,
        settings: StaticSoundSettings::default(),
        slice: None,
    };
    Ok(SoundValue { inner: Arc::new(data) })
}

#[builtin]
pub(crate) fn audio_slice(
    start: Duration,
    end: Option<Duration>,
    sound: &SoundValue,
) -> Result<SoundValue, AudioError> {
    let inner = &*sound.inner;
    let sr = inner.sample_rate;
    let (base_start, base_end) = inner.slice.unwrap_or((0, inner.frames.len()));
    let base_len = base_end - base_start;
    let start_f = start.as_secs_f64() * sr as f64;
    if !start_f.is_finite() || start_f < 0.0 || start_f > base_len as f64 {
        return Err(AudioError::static_msg(literal!(
            "slice start exceeds sound duration"
        )));
    }
    // CR claude for claude: [bug/medium] Times become frames by truncation, so a sound's
    // own duration is often no valid end. `audio::slice(#end: audio::duration(s), s)` is
    // refused for 101 of the 200 lengths from 1000 to 1199 frames at 44.1 kHz: the
    // duration is a whole number of nanoseconds, so `end_f` lands just above or just
    // below the frame count. Where it lands below, the cast drops the last frame. By the
    // same arithmetic over lengths to 500,000 frames, none comes out exact at 44.1 kHz,
    // and 28% do at 48 kHz. `LoopSpec::resolve` fails the same way in the probe, and
    // `play`'s `#start` converts so too. The tests use 1000 Hz and whole milliseconds,
    // where the product is exact. Fix: one function from a time to a frame that rounds to
    // the nearest, used by all three. probe:
    // design/review-2027-01-01/repro/audio-06-slice.gx, audio-06-loop.gx (audio-06)
    let rel_start = start_f as usize;
    let rel_end = match end {
        None => base_len,
        Some(d) => {
            let end_f = d.as_secs_f64() * sr as f64;
            if !end_f.is_finite() || end_f < 0.0 || end_f > base_len as f64 {
                return Err(AudioError::static_msg(literal!(
                    "slice end exceeds sound duration"
                )));
            }
            end_f as usize
        }
    };
    if rel_start >= rel_end {
        return Err(AudioError::static_msg(literal!("slice must have start < end")));
    }
    let mut sliced = inner.clone();
    sliced.slice = Some((base_start + rel_start, base_start + rel_end));
    Ok(SoundValue { inner: Arc::new(sliced) })
}

#[builtin]
pub(crate) fn audio_duration(sound: &SoundValue) -> Duration {
    sound.inner.duration()
}

#[builtin]
pub(crate) fn audio_sample_rate(sound: &SoundValue) -> u32 {
    sound.inner.sample_rate
}

#[builtin]
pub(crate) fn audio_db_to_amp(db: f64) -> f64 {
    if db == 0.0 {
        1.0
    } else if db <= Decibels::SILENCE.0 as f64 {
        0.0
    } else {
        10.0_f64.powf(db / 20.0)
    }
}

#[builtin]
pub(crate) fn audio_amp_to_db(amp: f64) -> f64 {
    if amp <= 0.0 {
        Decibels::SILENCE.0 as f64
    } else if amp == 1.0 {
        0.0
    } else {
        (20.0 * amp.log10()).max(Decibels::SILENCE.0 as f64)
    }
}
