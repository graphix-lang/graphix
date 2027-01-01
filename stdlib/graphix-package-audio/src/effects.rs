use crate::{
    custom::{CustomEffectBuilder, CustomEffectHandle, CustomValue},
    ref_watch::{RefWatch, ref_cell},
    types::{
        AudioError, EngineInner, SendValue, validate_db, validate_mix, validate_pan,
        validate_positive, validate_unit,
    },
};
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{BindId, ExecCtx, Refs, expr::ExprId, rep};
use kira::{
    Decibels, Tween,
    effect::{
        EffectBuilder,
        compressor::{CompressorBuilder, CompressorHandle},
        delay::{DelayBuilder, DelayHandle},
        distortion::{DistortionBuilder, DistortionHandle, DistortionKind},
        eq_filter::{EqFilterBuilder, EqFilterHandle, EqFilterKind},
        filter::{FilterBuilder, FilterHandle, FilterMode},
        panning_control::{PanningControlBuilder, PanningControlHandle},
        reverb::{ReverbBuilder, ReverbHandle},
        volume_control::{VolumeControlBuilder, VolumeControlHandle},
    },
    track::{MainTrackBuilder, SendTrackBuilder, TrackBuilder, TrackHandle},
};
use netidx_value::Value;
use parking_lot::Mutex;
use std::time::Duration;
use triomphe::Arc;

/// Bounds recursive `effect::delay(#effects: ...)` nesting so malicious input
/// cannot overflow the stack.
const MAX_EFFECT_DEPTH: usize = 16;

/// Caps a delay line buffer length to prevent OOM on extreme durations.
const MAX_DELAY_TIME: Duration = Duration::from_secs(60);

pub(crate) trait EffectSink {
    fn add_effect<B: EffectBuilder>(&mut self, builder: B) -> B::Handle;
}

impl EffectSink for MainTrackBuilder {
    fn add_effect<B: EffectBuilder>(&mut self, builder: B) -> B::Handle {
        MainTrackBuilder::add_effect(self, builder)
    }
}

impl EffectSink for TrackBuilder {
    fn add_effect<B: EffectBuilder>(&mut self, builder: B) -> B::Handle {
        TrackBuilder::add_effect(self, builder)
    }
}

impl EffectSink for SendTrackBuilder {
    fn add_effect<B: EffectBuilder>(&mut self, builder: B) -> B::Handle {
        SendTrackBuilder::add_effect(self, builder)
    }
}

impl EffectSink for DelayBuilder {
    fn add_effect<B: EffectBuilder>(&mut self, builder: B) -> B::Handle {
        DelayBuilder::add_feedback_effect(self, builder)
    }
}

fn parse_filter_mode(v: &Value) -> Result<FilterMode, AudioError> {
    let Some((tag, [])) = rep::variant(v) else {
        return Err(AudioError::static_msg(literal!("invalid filter mode")));
    };
    match tag.as_str() {
        "LowPass" => Ok(FilterMode::LowPass),
        "BandPass" => Ok(FilterMode::BandPass),
        "HighPass" => Ok(FilterMode::HighPass),
        "Notch" => Ok(FilterMode::Notch),
        _ => Err(AudioError::msg(format_compact!("unknown filter mode: {tag}"))),
    }
}

fn parse_distortion_kind(v: &Value) -> Result<DistortionKind, AudioError> {
    let Some((tag, [])) = rep::variant(v) else {
        return Err(AudioError::static_msg(literal!("invalid distortion kind")));
    };
    match tag.as_str() {
        "HardClip" => Ok(DistortionKind::HardClip),
        "SoftClip" => Ok(DistortionKind::SoftClip),
        _ => Err(AudioError::msg(format_compact!("unknown distortion kind: {tag}"))),
    }
}

fn parse_eq_kind(v: &Value) -> Result<EqFilterKind, AudioError> {
    let Some((tag, [])) = rep::variant(v) else {
        return Err(AudioError::static_msg(literal!("invalid eq kind")));
    };
    match tag.as_str() {
        "Bell" => Ok(EqFilterKind::Bell),
        "LowShelf" => Ok(EqFilterKind::LowShelf),
        "HighShelf" => Ok(EqFilterKind::HighShelf),
        _ => Err(AudioError::msg(format_compact!("unknown eq kind: {tag}"))),
    }
}

fn val_f64(v: &Value, name: &'static str) -> Result<f64, AudioError> {
    match v {
        Value::F64(x) => Ok(*x),
        _ => Err(AudioError::msg(format_compact!("{name} must be f64"))),
    }
}

fn val_dur(v: &Value, name: &'static str) -> Result<Duration, AudioError> {
    match v {
        Value::Duration(d) => Ok(**d),
        _ => Err(AudioError::msg(format_compact!("{name} must be duration"))),
    }
}

fn validate_drive(db: f64) -> Result<Decibels, AudioError> {
    // Kira's Distortion divides by `drive.as_amplitude()`, which is 0.0 at or
    // below Decibels::SILENCE (-60 dB) and would produce NaN.
    if !db.is_finite() || db <= Decibels::SILENCE.0 as f64 {
        return Err(AudioError::static_msg(literal!(
            "distortion drive must be finite and > -60.0 dB"
        )));
    }
    Ok(Decibels(db as f32))
}

// CR claude for claude: [risk/low] Not reproduced: it needs a slow device. On `Default`
// the sample rate is not known here, and the delay is checked against 44100 Hz. On a
// device at 16 kHz (some headsets) a delay between 1/44100 s and 1/16000 s passes, comes
// to 0 frames, and panics kira on the audio thread, as the comment below says. Fix:
// refuse a delay under a fixed minimum, 1 ms say, whatever the rate. (audio-17)
fn validate_delay_time(
    d: Duration,
    sample_rate: Option<u32>,
) -> Result<Duration, AudioError> {
    if d.is_zero() || d > MAX_DELAY_TIME {
        return Err(AudioError::static_msg(literal!(
            "delay time must be > 0 and <= 60s"
        )));
    }
    // Kira's Delay::process chunks by `delay_time_frames`; 0 frames panics.
    let sr = sample_rate.unwrap_or(44100) as f64;
    if (d.as_secs_f64() * sr) as usize == 0 {
        return Err(AudioError::static_msg(literal!(
            "delay time is shorter than one sample frame"
        )));
    }
    Ok(d)
}

#[derive(Debug, Clone)]
pub(crate) enum EffectSpec {
    Filter {
        mode: BindId,
        cutoff: BindId,
        resonance: BindId,
        mix: BindId,
    },
    Reverb {
        feedback: BindId,
        damping: BindId,
        stereo_width: BindId,
        mix: BindId,
    },
    Delay {
        time: Duration,
        feedback: BindId,
        mix: BindId,
        effects: Vec<EffectSpec>,
    },
    Distortion {
        kind: BindId,
        drive: BindId,
        mix: BindId,
    },
    Eq {
        kind: BindId,
        frequency: BindId,
        gain: BindId,
        q: BindId,
    },
    Compressor {
        threshold: BindId,
        ratio: BindId,
        attack: BindId,
        release: BindId,
        makeup_gain: BindId,
        mix: BindId,
    },
    Panning {
        pan: BindId,
    },
    Volume {
        volume: BindId,
    },
    Custom(CustomValue),
}

fn field_cell(fields: &[Value], name: &str) -> Result<BindId, AudioError> {
    let (_, v) = rep::field_named(fields, name).ok_or_else(|| {
        AudioError::msg(format_compact!("missing effect field `{name}`"))
    })?;
    ref_cell(v).ok_or_else(|| {
        AudioError::msg(format_compact!("effect field `{name}` must be a reference"))
    })
}

impl EffectSpec {
    pub(crate) fn parse_array(v: &Value) -> Result<Vec<Self>, AudioError> {
        let Value::Array(arr) = v else {
            return Err(AudioError::static_msg(literal!("effects must be an array")));
        };
        let mut out = Vec::with_capacity(arr.len());
        for item in arr.iter() {
            out.push(Self::parse(item, 0)?);
        }
        Ok(out)
    }

    fn parse(v: &Value, depth: usize) -> Result<Self, AudioError> {
        if depth > MAX_EFFECT_DEPTH {
            return Err(AudioError::static_msg(literal!(
                "effect nesting exceeds maximum depth"
            )));
        }
        let Some((tag, [payload])) = rep::variant(v) else {
            return Err(AudioError::static_msg(literal!("invalid effect value")));
        };
        if tag.as_str() == "Custom" {
            let Value::Abstract(a) = payload else {
                return Err(AudioError::static_msg(literal!("invalid custom effect")));
            };
            let cv = a
                .downcast_ref::<CustomValue>()
                .ok_or_else(|| AudioError::static_msg(literal!("invalid custom effect")))?
                .clone();
            return Ok(Self::Custom(cv));
        }
        let fields = rep::struct_fields(payload)
            .ok_or_else(|| AudioError::static_msg(literal!("invalid effect record")))?;
        match tag.as_str() {
            "Filter" => Ok(Self::Filter {
                mode: field_cell(fields, "mode")?,
                cutoff: field_cell(fields, "cutoff")?,
                resonance: field_cell(fields, "resonance")?,
                mix: field_cell(fields, "mix")?,
            }),
            "Reverb" => Ok(Self::Reverb {
                feedback: field_cell(fields, "feedback")?,
                damping: field_cell(fields, "damping")?,
                stereo_width: field_cell(fields, "stereo_width")?,
                mix: field_cell(fields, "mix")?,
            }),
            "Delay" => {
                let time = match rep::field_named(fields, "time") {
                    Some((_, Value::Duration(d))) => **d,
                    _ => {
                        return Err(AudioError::static_msg(literal!(
                            "delay time must be a duration"
                        )));
                    }
                };
                let nested_v = match rep::field_named(fields, "effects") {
                    Some((_, Value::Array(a))) => a,
                    _ => {
                        return Err(AudioError::static_msg(literal!(
                            "delay effects must be an array"
                        )));
                    }
                };
                let mut effects = Vec::with_capacity(nested_v.len());
                for item in nested_v.iter() {
                    effects.push(Self::parse(item, depth + 1)?);
                }
                Ok(Self::Delay {
                    time,
                    feedback: field_cell(fields, "feedback")?,
                    mix: field_cell(fields, "mix")?,
                    effects,
                })
            }
            "Distortion" => Ok(Self::Distortion {
                kind: field_cell(fields, "kind")?,
                drive: field_cell(fields, "drive")?,
                mix: field_cell(fields, "mix")?,
            }),
            "Eq" => Ok(Self::Eq {
                kind: field_cell(fields, "kind")?,
                frequency: field_cell(fields, "frequency")?,
                gain: field_cell(fields, "gain")?,
                q: field_cell(fields, "q")?,
            }),
            "Compressor" => Ok(Self::Compressor {
                threshold: field_cell(fields, "threshold")?,
                ratio: field_cell(fields, "ratio")?,
                attack: field_cell(fields, "attack")?,
                release: field_cell(fields, "release")?,
                makeup_gain: field_cell(fields, "makeup_gain")?,
                mix: field_cell(fields, "mix")?,
            }),
            "Panning" => Ok(Self::Panning { pan: field_cell(fields, "pan")? }),
            "Volume" => Ok(Self::Volume { volume: field_cell(fields, "volume")? }),
            other => Err(AudioError::msg(format_compact!("unknown effect `{other}`"))),
        }
    }
}

#[derive(Debug)]
// CR claude for claude: [structure/medium] Every parameter of every effect is written out
// again in `EffectSpec`, `PendingEffect` and `LiveEffect`, and in each of `parse`,
// `bind`, `poll_ready`, `release`, `refs`, `build`, `rebind` and `poll`, which is most of
// this file's 1,970 lines. `build_into` and `build_detached` differ only in where the
// live effects go, and `set_spec`'s pending arm is `reset_to_pending`. In engine.rs
// `Open`, `TrackNode` and `SendNode` repeat one create and update sequence, and audio-05,
// audio-07, audio-09, audio-10 and audio-11 each need their fix in all of them. Fix: a
// table for each effect (name, validator, setter) that generic code walks, and one helper
// for the three buses. Do this first: the bugs above then have one place each. (audio-20)
enum PendingEffect {
    Filter {
        mode: RefWatch,
        cutoff: RefWatch,
        resonance: RefWatch,
        mix: RefWatch,
    },
    Reverb {
        feedback: RefWatch,
        damping: RefWatch,
        stereo_width: RefWatch,
        mix: RefWatch,
    },
    Delay {
        time: Duration,
        feedback: RefWatch,
        mix: RefWatch,
        effects: Vec<PendingEffect>,
    },
    Distortion {
        kind: RefWatch,
        drive: RefWatch,
        mix: RefWatch,
    },
    Eq {
        kind: RefWatch,
        frequency: RefWatch,
        gain: RefWatch,
        q: RefWatch,
    },
    Compressor {
        threshold: RefWatch,
        ratio: RefWatch,
        attack: RefWatch,
        release: RefWatch,
        makeup_gain: RefWatch,
        mix: RefWatch,
    },
    Panning {
        pan: RefWatch,
    },
    Volume {
        volume: RefWatch,
    },
    Custom {
        spec: CustomValue,
        param: RefWatch,
    },
}

impl PendingEffect {
    fn bind(ctx: &mut ExecCtx<'_>, top_id: ExprId, spec: &EffectSpec) -> Self {
        let b = |ctx: &mut ExecCtx<'_>, cell: BindId| RefWatch::bind(ctx, top_id, cell);
        match spec {
            EffectSpec::Filter { mode, cutoff, resonance, mix } => Self::Filter {
                mode: b(ctx, *mode),
                cutoff: b(ctx, *cutoff),
                resonance: b(ctx, *resonance),
                mix: b(ctx, *mix),
            },
            EffectSpec::Reverb { feedback, damping, stereo_width, mix } => Self::Reverb {
                feedback: b(ctx, *feedback),
                damping: b(ctx, *damping),
                stereo_width: b(ctx, *stereo_width),
                mix: b(ctx, *mix),
            },
            EffectSpec::Delay { time, feedback, mix, effects } => Self::Delay {
                time: *time,
                feedback: b(ctx, *feedback),
                mix: b(ctx, *mix),
                effects: effects.iter().map(|e| Self::bind(ctx, top_id, e)).collect(),
            },
            EffectSpec::Distortion { kind, drive, mix } => Self::Distortion {
                kind: b(ctx, *kind),
                drive: b(ctx, *drive),
                mix: b(ctx, *mix),
            },
            EffectSpec::Eq { kind, frequency, gain, q } => Self::Eq {
                kind: b(ctx, *kind),
                frequency: b(ctx, *frequency),
                gain: b(ctx, *gain),
                q: b(ctx, *q),
            },
            EffectSpec::Compressor {
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
            } => Self::Compressor {
                threshold: b(ctx, *threshold),
                ratio: b(ctx, *ratio),
                attack: b(ctx, *attack),
                release: b(ctx, *release),
                makeup_gain: b(ctx, *makeup_gain),
                mix: b(ctx, *mix),
            },
            EffectSpec::Panning { pan } => Self::Panning { pan: b(ctx, *pan) },
            EffectSpec::Volume { volume } => Self::Volume { volume: b(ctx, *volume) },
            EffectSpec::Custom(spec) => {
                Self::Custom { param: b(ctx, spec.inner.param_cell), spec: spec.clone() }
            }
        }
    }

    fn poll_ready(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) -> (bool, bool) {
        let mut p = |w: &mut RefWatch| {
            let changed = w.poll(ctx, top_id);
            (w.value().is_some(), changed)
        };
        let combine =
            |(r1, c1): (bool, bool), (r2, c2): (bool, bool)| (r1 && r2, c1 || c2);
        match self {
            Self::Filter { mode, cutoff, resonance, mix } => {
                combine(combine(p(mode), p(cutoff)), combine(p(resonance), p(mix)))
            }
            Self::Reverb { feedback, damping, stereo_width, mix } => combine(
                combine(p(feedback), p(damping)),
                combine(p(stereo_width), p(mix)),
            ),
            Self::Delay { feedback, mix, effects, .. } => {
                let mut acc = combine(p(feedback), p(mix));
                for e in effects {
                    acc = combine(acc, e.poll_ready(ctx, top_id));
                }
                acc
            }
            Self::Distortion { kind, drive, mix } => {
                combine(combine(p(kind), p(drive)), p(mix))
            }
            Self::Eq { kind, frequency, gain, q } => {
                combine(combine(p(kind), p(frequency)), combine(p(gain), p(q)))
            }
            Self::Compressor { threshold, ratio, attack, release, makeup_gain, mix } => {
                combine(
                    combine(
                        combine(p(threshold), p(ratio)),
                        combine(p(attack), p(release)),
                    ),
                    combine(p(makeup_gain), p(mix)),
                )
            }
            Self::Panning { pan } => p(pan),
            Self::Volume { volume } => p(volume),
            Self::Custom { param, .. } => p(param),
        }
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        let mut r = |w: &mut RefWatch| w.release(ctx, top_id);
        match self {
            Self::Filter { mode, cutoff, resonance, mix } => {
                r(mode);
                r(cutoff);
                r(resonance);
                r(mix);
            }
            Self::Reverb { feedback, damping, stereo_width, mix } => {
                r(feedback);
                r(damping);
                r(stereo_width);
                r(mix);
            }
            Self::Delay { feedback, mix, effects, .. } => {
                r(feedback);
                r(mix);
                for e in effects {
                    e.release(ctx, top_id);
                }
            }
            Self::Distortion { kind, drive, mix } => {
                r(kind);
                r(drive);
                r(mix);
            }
            Self::Eq { kind, frequency, gain, q } => {
                r(kind);
                r(frequency);
                r(gain);
                r(q);
            }
            Self::Compressor { threshold, ratio, attack, release, makeup_gain, mix } => {
                r(threshold);
                r(ratio);
                r(attack);
                r(release);
                r(makeup_gain);
                r(mix);
            }
            Self::Panning { pan } => r(pan),
            Self::Volume { volume } => r(volume),
            Self::Custom { param, .. } => r(param),
        }
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Filter { mode, cutoff, resonance, mix } => {
                mode.refs(refs);
                cutoff.refs(refs);
                resonance.refs(refs);
                mix.refs(refs);
            }
            Self::Reverb { feedback, damping, stereo_width, mix } => {
                feedback.refs(refs);
                damping.refs(refs);
                stereo_width.refs(refs);
                mix.refs(refs);
            }
            Self::Delay { feedback, mix, effects, .. } => {
                feedback.refs(refs);
                mix.refs(refs);
                for e in effects {
                    e.refs(refs);
                }
            }
            Self::Distortion { kind, drive, mix } => {
                kind.refs(refs);
                drive.refs(refs);
                mix.refs(refs);
            }
            Self::Eq { kind, frequency, gain, q } => {
                kind.refs(refs);
                frequency.refs(refs);
                gain.refs(refs);
                q.refs(refs);
            }
            Self::Compressor { threshold, ratio, attack, release, makeup_gain, mix } => {
                threshold.refs(refs);
                ratio.refs(refs);
                attack.refs(refs);
                release.refs(refs);
                makeup_gain.refs(refs);
                mix.refs(refs);
            }
            Self::Panning { pan } => pan.refs(refs),
            Self::Volume { volume } => volume.refs(refs),
            Self::Custom { param, .. } => param.refs(refs),
        }
    }

    fn build<S: EffectSink>(
        self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sink: &mut S,
        sample_rate: Option<u32>,
    ) -> Result<LiveEffect, (Self, AudioError)> {
        let missing = || AudioError::static_msg(literal!("effect parameter missing"));
        match self {
            Self::Filter { mode, cutoff, resonance, mix } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let m = parse_filter_mode(mode.value().ok_or_else(missing)?)?;
                    let c = validate_positive(
                        "filter cutoff",
                        val_f64(cutoff.value().ok_or_else(missing)?, "cutoff")?,
                    )?;
                    let r = validate_unit(
                        "filter resonance",
                        val_f64(resonance.value().ok_or_else(missing)?, "resonance")?,
                    )?;
                    let mx =
                        validate_mix(val_f64(mix.value().ok_or_else(missing)?, "mix")?)?;
                    Ok((m, c, r, mx))
                })();
                match parsed {
                    Ok((m, c, r, mx)) => {
                        let handle = sink.add_effect(
                            FilterBuilder::new().mode(m).cutoff(c).resonance(r).mix(mx),
                        );
                        Ok(LiveEffect::Filter {
                            handle: Mutex::new(handle),
                            mode,
                            cutoff,
                            resonance,
                            mix,
                        })
                    }
                    Err(e) => Err((Self::Filter { mode, cutoff, resonance, mix }, e)),
                }
            }
            Self::Reverb { feedback, damping, stereo_width, mix } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let fb = validate_unit(
                        "reverb feedback",
                        val_f64(feedback.value().ok_or_else(missing)?, "feedback")?,
                    )?;
                    let dm = validate_unit(
                        "reverb damping",
                        val_f64(damping.value().ok_or_else(missing)?, "damping")?,
                    )?;
                    let sw = validate_unit(
                        "reverb stereo_width",
                        val_f64(
                            stereo_width.value().ok_or_else(missing)?,
                            "stereo_width",
                        )?,
                    )?;
                    let mx =
                        validate_mix(val_f64(mix.value().ok_or_else(missing)?, "mix")?)?;
                    Ok((fb, dm, sw, mx))
                })();
                match parsed {
                    Ok((fb, dm, sw, mx)) => {
                        let handle = sink.add_effect(
                            ReverbBuilder::new()
                                .feedback(fb)
                                .damping(dm)
                                .stereo_width(sw)
                                .mix(mx),
                        );
                        Ok(LiveEffect::Reverb {
                            handle: Mutex::new(handle),
                            feedback,
                            damping,
                            stereo_width,
                            mix,
                        })
                    }
                    Err(e) => {
                        Err((Self::Reverb { feedback, damping, stereo_width, mix }, e))
                    }
                }
            }
            Self::Delay { time, feedback, mix, effects } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let t = validate_delay_time(time, sample_rate)?;
                    let fb = validate_db(val_f64(
                        feedback.value().ok_or_else(missing)?,
                        "feedback",
                    )?)?;
                    let mx =
                        validate_mix(val_f64(mix.value().ok_or_else(missing)?, "mix")?)?;
                    Ok((t, fb, mx))
                })();
                let (t, fb, mx) = match parsed {
                    Ok(v) => v,
                    Err(e) => {
                        return Err((Self::Delay { time, feedback, mix, effects }, e));
                    }
                };
                let mut builder = DelayBuilder::new().delay_time(t).feedback(fb).mix(mx);
                let mut live_nested = Vec::with_capacity(effects.len());
                let mut iter = effects.into_iter();
                while let Some(sub) = iter.next() {
                    match sub.build(ctx, top_id, &mut builder, sample_rate) {
                        Ok(le) => live_nested.push(le),
                        Err((failed, e)) => {
                            let mut restored: Vec<PendingEffect> = live_nested
                                .into_iter()
                                .map(LiveEffect::into_pending)
                                .collect();
                            restored.push(failed);
                            restored.extend(iter);
                            return Err((
                                Self::Delay { time, feedback, mix, effects: restored },
                                e,
                            ));
                        }
                    }
                }
                let handle = sink.add_effect(builder);
                Ok(LiveEffect::Delay {
                    handle: Mutex::new(handle),
                    time,
                    feedback,
                    mix,
                    effects: live_nested,
                })
            }
            Self::Distortion { kind, drive, mix } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let k = parse_distortion_kind(kind.value().ok_or_else(missing)?)?;
                    let d = validate_drive(val_f64(
                        drive.value().ok_or_else(missing)?,
                        "drive",
                    )?)?;
                    let mx =
                        validate_mix(val_f64(mix.value().ok_or_else(missing)?, "mix")?)?;
                    Ok((k, d, mx))
                })();
                match parsed {
                    Ok((k, d, mx)) => {
                        let handle = sink.add_effect(
                            DistortionBuilder::new().kind(k).drive(d).mix(mx),
                        );
                        Ok(LiveEffect::Distortion {
                            handle: Mutex::new(handle),
                            kind,
                            drive,
                            mix,
                        })
                    }
                    Err(e) => Err((Self::Distortion { kind, drive, mix }, e)),
                }
            }
            Self::Eq { kind, frequency, gain, q } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let k = parse_eq_kind(kind.value().ok_or_else(missing)?)?;
                    let f = validate_positive(
                        "eq frequency",
                        val_f64(frequency.value().ok_or_else(missing)?, "frequency")?,
                    )?;
                    let g =
                        validate_db(val_f64(gain.value().ok_or_else(missing)?, "gain")?)?;
                    let qv = validate_positive(
                        "eq q",
                        val_f64(q.value().ok_or_else(missing)?, "q")?,
                    )?;
                    Ok((k, f, g, qv))
                })();
                match parsed {
                    Ok((k, f, g, qv)) => {
                        let handle = sink.add_effect(EqFilterBuilder::new(k, f, g, qv));
                        Ok(LiveEffect::Eq {
                            handle: Mutex::new(handle),
                            kind,
                            frequency,
                            gain,
                            q,
                        })
                    }
                    Err(e) => Err((Self::Eq { kind, frequency, gain, q }, e)),
                }
            }
            Self::Compressor { threshold, ratio, attack, release, makeup_gain, mix } => {
                let parsed = (|| -> Result<_, AudioError> {
                    let th =
                        val_f64(threshold.value().ok_or_else(missing)?, "threshold")?;
                    if !th.is_finite() {
                        return Err(AudioError::static_msg(literal!(
                            "compressor threshold must be finite"
                        )));
                    }
                    let ra = validate_positive(
                        "compressor ratio",
                        val_f64(ratio.value().ok_or_else(missing)?, "ratio")?,
                    )?;
                    let at = val_dur(attack.value().ok_or_else(missing)?, "attack")?;
                    let re = val_dur(release.value().ok_or_else(missing)?, "release")?;
                    let mg = validate_db(val_f64(
                        makeup_gain.value().ok_or_else(missing)?,
                        "makeup_gain",
                    )?)?;
                    let mx =
                        validate_mix(val_f64(mix.value().ok_or_else(missing)?, "mix")?)?;
                    Ok((th, ra, at, re, mg, mx))
                })();
                match parsed {
                    Ok((th, ra, at, re, mg, mx)) => {
                        let handle = sink.add_effect(
                            CompressorBuilder::new()
                                .threshold(th)
                                .ratio(ra)
                                .attack_duration(at)
                                .release_duration(re)
                                .makeup_gain(mg)
                                .mix(mx),
                        );
                        Ok(LiveEffect::Compressor {
                            handle: Mutex::new(handle),
                            threshold,
                            ratio,
                            attack,
                            release,
                            makeup_gain,
                            mix,
                        })
                    }
                    Err(e) => Err((
                        Self::Compressor {
                            threshold,
                            ratio,
                            attack,
                            release,
                            makeup_gain,
                            mix,
                        },
                        e,
                    )),
                }
            }
            Self::Panning { pan } => {
                let parsed = (|| -> Result<_, AudioError> {
                    validate_pan(val_f64(pan.value().ok_or_else(missing)?, "pan")?)
                })();
                match parsed {
                    Ok(p) => {
                        let handle =
                            sink.add_effect(PanningControlBuilder(kira::Value::Fixed(p)));
                        Ok(LiveEffect::Panning { handle: Mutex::new(handle), pan })
                    }
                    Err(e) => Err((Self::Panning { pan }, e)),
                }
            }
            Self::Volume { volume } => {
                let parsed = (|| -> Result<_, AudioError> {
                    validate_db(val_f64(volume.value().ok_or_else(missing)?, "volume")?)
                })();
                match parsed {
                    Ok(db) => {
                        let handle = sink.add_effect(VolumeControlBuilder::new(db));
                        Ok(LiveEffect::Volume { handle: Mutex::new(handle), volume })
                    }
                    Err(e) => Err((Self::Volume { volume }, e)),
                }
            }
            Self::Custom { spec, param } => {
                let Some(init_param) = param.value().cloned() else {
                    return Err((Self::Custom { spec, param }, missing()));
                };
                match CustomEffectBuilder::compile(ctx, &spec, init_param, top_id) {
                    Ok(builder) => {
                        let handle = sink.add_effect(builder);
                        Ok(LiveEffect::Custom { spec, handle, param })
                    }
                    Err(e) => Err((Self::Custom { spec, param }, e)),
                }
            }
        }
    }
}

#[derive(Debug)]
pub(crate) enum LiveEffect {
    Filter {
        handle: Mutex<FilterHandle>,
        mode: RefWatch,
        cutoff: RefWatch,
        resonance: RefWatch,
        mix: RefWatch,
    },
    Reverb {
        handle: Mutex<ReverbHandle>,
        feedback: RefWatch,
        damping: RefWatch,
        stereo_width: RefWatch,
        mix: RefWatch,
    },
    Delay {
        handle: Mutex<DelayHandle>,
        time: Duration,
        feedback: RefWatch,
        mix: RefWatch,
        effects: Vec<LiveEffect>,
    },
    Distortion {
        handle: Mutex<DistortionHandle>,
        kind: RefWatch,
        drive: RefWatch,
        mix: RefWatch,
    },
    Eq {
        handle: Mutex<EqFilterHandle>,
        kind: RefWatch,
        frequency: RefWatch,
        gain: RefWatch,
        q: RefWatch,
    },
    Compressor {
        handle: Mutex<CompressorHandle>,
        threshold: RefWatch,
        ratio: RefWatch,
        attack: RefWatch,
        release: RefWatch,
        makeup_gain: RefWatch,
        mix: RefWatch,
    },
    Panning {
        handle: Mutex<PanningControlHandle>,
        pan: RefWatch,
    },
    Volume {
        handle: Mutex<VolumeControlHandle>,
        volume: RefWatch,
    },
    Custom {
        spec: CustomValue,
        handle: CustomEffectHandle,
        param: RefWatch,
    },
}

impl LiveEffect {
    fn into_pending(self) -> PendingEffect {
        match self {
            Self::Filter { mode, cutoff, resonance, mix, .. } => {
                PendingEffect::Filter { mode, cutoff, resonance, mix }
            }
            Self::Reverb { feedback, damping, stereo_width, mix, .. } => {
                PendingEffect::Reverb { feedback, damping, stereo_width, mix }
            }
            Self::Delay { time, feedback, mix, effects, .. } => PendingEffect::Delay {
                time,
                feedback,
                mix,
                effects: effects.into_iter().map(Self::into_pending).collect(),
            },
            Self::Distortion { kind, drive, mix, .. } => {
                PendingEffect::Distortion { kind, drive, mix }
            }
            Self::Eq { kind, frequency, gain, q, .. } => {
                PendingEffect::Eq { kind, frequency, gain, q }
            }
            Self::Compressor {
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
                ..
            } => PendingEffect::Compressor {
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
            },
            Self::Panning { pan, .. } => PendingEffect::Panning { pan },
            Self::Volume { volume, .. } => PendingEffect::Volume { volume },
            Self::Custom { spec, param, .. } => PendingEffect::Custom { spec, param },
        }
    }

    fn matches_structure(&self, spec: &EffectSpec) -> bool {
        match (self, spec) {
            (Self::Filter { .. }, EffectSpec::Filter { .. })
            | (Self::Reverb { .. }, EffectSpec::Reverb { .. })
            | (Self::Distortion { .. }, EffectSpec::Distortion { .. })
            | (Self::Eq { .. }, EffectSpec::Eq { .. })
            | (Self::Compressor { .. }, EffectSpec::Compressor { .. })
            | (Self::Panning { .. }, EffectSpec::Panning { .. })
            | (Self::Volume { .. }, EffectSpec::Volume { .. }) => true,
            (
                Self::Delay { time: t1, effects: e1, .. },
                EffectSpec::Delay { time: t2, effects: e2, .. },
            ) => {
                t1 == t2
                    && e1.len() == e2.len()
                    && e1.iter().zip(e2.iter()).all(|(a, b)| a.matches_structure(b))
            }
            (Self::Custom { spec: a, .. }, EffectSpec::Custom(b)) => a.same_structure(b),
            _ => false,
        }
    }

    // CR claude for claude: [bug/medium] An `#effects` update with one bad field is
    // applied in part. Each field is rebound and then validated with `?`, so the fields
    // after the bad one keep watching the old array's references for good, and
    // `EffectChain::set_spec` never reaches the effects after it. In the probe a new
    // `#makeup_gain: &gain` beside an infinite threshold never hears `gain`, even once
    // the threshold is fixed. `poll` has the same shape: a bad write ends it, and a good
    // write of that cycle to a later field waits until something else wakes the node.
    // Fix: rebind and poll every field, apply the valid ones, and return the first error
    // at the end. A parameter table (audio-20) makes it one fix. probe:
    // design/review-2027-01-01/repro/audio-08.gx (audio-08)
    fn rebind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        spec: &EffectSpec,
        tween: Tween,
    ) -> Result<(), AudioError> {
        match (self, spec) {
            (
                Self::Filter { handle, mode, cutoff, resonance, mix },
                EffectSpec::Filter { mode: mc, cutoff: cc, resonance: rc, mix: mxc },
            ) => {
                let mut h = handle.lock();
                if mode.rebind(ctx, top_id, *mc)
                    && let Some(v) = mode.value()
                {
                    h.set_mode(parse_filter_mode(v)?);
                }
                if cutoff.rebind(ctx, top_id, *cc)
                    && let Some(v) = cutoff.value()
                {
                    h.set_cutoff(
                        validate_positive("filter cutoff", val_f64(v, "cutoff")?)?,
                        tween,
                    );
                }
                if resonance.rebind(ctx, top_id, *rc)
                    && let Some(v) = resonance.value()
                {
                    h.set_resonance(
                        validate_unit("filter resonance", val_f64(v, "resonance")?)?,
                        tween,
                    );
                }
                if mix.rebind(ctx, top_id, *mxc)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            (
                Self::Reverb { handle, feedback, damping, stereo_width, mix },
                EffectSpec::Reverb {
                    feedback: fbc,
                    damping: dc,
                    stereo_width: swc,
                    mix: mxc,
                },
            ) => {
                let mut h = handle.lock();
                if feedback.rebind(ctx, top_id, *fbc)
                    && let Some(v) = feedback.value()
                {
                    h.set_feedback(
                        validate_unit("reverb feedback", val_f64(v, "feedback")?)?,
                        tween,
                    );
                }
                if damping.rebind(ctx, top_id, *dc)
                    && let Some(v) = damping.value()
                {
                    h.set_damping(
                        validate_unit("reverb damping", val_f64(v, "damping")?)?,
                        tween,
                    );
                }
                if stereo_width.rebind(ctx, top_id, *swc)
                    && let Some(v) = stereo_width.value()
                {
                    h.set_stereo_width(
                        validate_unit(
                            "reverb stereo_width",
                            val_f64(v, "stereo_width")?,
                        )?,
                        tween,
                    );
                }
                if mix.rebind(ctx, top_id, *mxc)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            (
                Self::Delay { handle, feedback, mix, effects, .. },
                EffectSpec::Delay { feedback: fbc, mix: mxc, effects: es, .. },
            ) => {
                {
                    let mut h = handle.lock();
                    if feedback.rebind(ctx, top_id, *fbc)
                        && let Some(v) = feedback.value()
                    {
                        h.set_feedback(validate_db(val_f64(v, "feedback")?)?, tween);
                    }
                    if mix.rebind(ctx, top_id, *mxc)
                        && let Some(v) = mix.value()
                    {
                        h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                    }
                }
                for (le, se) in effects.iter_mut().zip(es.iter()) {
                    le.rebind(ctx, top_id, se, tween)?;
                }
            }
            (
                Self::Distortion { handle, kind, drive, mix },
                EffectSpec::Distortion { kind: kc, drive: dc, mix: mxc },
            ) => {
                let mut h = handle.lock();
                if kind.rebind(ctx, top_id, *kc)
                    && let Some(v) = kind.value()
                {
                    h.set_kind(parse_distortion_kind(v)?);
                }
                if drive.rebind(ctx, top_id, *dc)
                    && let Some(v) = drive.value()
                {
                    h.set_drive(validate_drive(val_f64(v, "drive")?)?, tween);
                }
                if mix.rebind(ctx, top_id, *mxc)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            (
                Self::Eq { handle, kind, frequency, gain, q },
                EffectSpec::Eq { kind: kc, frequency: fc, gain: gc, q: qc },
            ) => {
                let mut h = handle.lock();
                if kind.rebind(ctx, top_id, *kc)
                    && let Some(v) = kind.value()
                {
                    h.set_kind(parse_eq_kind(v)?);
                }
                if frequency.rebind(ctx, top_id, *fc)
                    && let Some(v) = frequency.value()
                {
                    h.set_frequency(
                        validate_positive("eq frequency", val_f64(v, "frequency")?)?,
                        tween,
                    );
                }
                if gain.rebind(ctx, top_id, *gc)
                    && let Some(v) = gain.value()
                {
                    h.set_gain(validate_db(val_f64(v, "gain")?)?, tween);
                }
                if q.rebind(ctx, top_id, *qc)
                    && let Some(v) = q.value()
                {
                    h.set_q(validate_positive("eq q", val_f64(v, "q")?)?, tween);
                }
            }
            (
                Self::Compressor {
                    handle,
                    threshold,
                    ratio,
                    attack,
                    release,
                    makeup_gain,
                    mix,
                },
                EffectSpec::Compressor {
                    threshold: tc,
                    ratio: rc,
                    attack: ac,
                    release: rlc,
                    makeup_gain: mgc,
                    mix: mxc,
                },
            ) => {
                let mut h = handle.lock();
                if threshold.rebind(ctx, top_id, *tc)
                    && let Some(v) = threshold.value()
                {
                    let th = val_f64(v, "threshold")?;
                    if !th.is_finite() {
                        return Err(AudioError::static_msg(literal!(
                            "compressor threshold must be finite"
                        )));
                    }
                    h.set_threshold(th, tween);
                }
                if ratio.rebind(ctx, top_id, *rc)
                    && let Some(v) = ratio.value()
                {
                    h.set_ratio(
                        validate_positive("compressor ratio", val_f64(v, "ratio")?)?,
                        tween,
                    );
                }
                if attack.rebind(ctx, top_id, *ac)
                    && let Some(v) = attack.value()
                {
                    h.set_attack_duration(val_dur(v, "attack")?, tween);
                }
                if release.rebind(ctx, top_id, *rlc)
                    && let Some(v) = release.value()
                {
                    h.set_release_duration(val_dur(v, "release")?, tween);
                }
                if makeup_gain.rebind(ctx, top_id, *mgc)
                    && let Some(v) = makeup_gain.value()
                {
                    h.set_makeup_gain(validate_db(val_f64(v, "makeup_gain")?)?, tween);
                }
                if mix.rebind(ctx, top_id, *mxc)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            (Self::Panning { handle, pan }, EffectSpec::Panning { pan: pc }) => {
                if pan.rebind(ctx, top_id, *pc)
                    && let Some(v) = pan.value()
                {
                    handle.lock().set_panning(validate_pan(val_f64(v, "pan")?)?, tween);
                }
            }
            (Self::Volume { handle, volume }, EffectSpec::Volume { volume: vc }) => {
                if volume.rebind(ctx, top_id, *vc)
                    && let Some(v) = volume.value()
                {
                    handle.lock().set_volume(validate_db(val_f64(v, "volume")?)?, tween);
                }
            }
            (Self::Custom { spec, handle, param }, EffectSpec::Custom(next)) => {
                *spec = next.clone();
                if param.rebind(ctx, top_id, next.inner.param_cell)
                    && let Some(v) = param.value()
                {
                    handle.set_param(v.clone());
                }
            }
            _ => unreachable!("rebind called after matches_structure"),
        }
        Ok(())
    }

    fn poll(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        tween: Tween,
    ) -> Result<(), AudioError> {
        match self {
            Self::Filter { handle, mode, cutoff, resonance, mix } => {
                let mut h = handle.lock();
                if mode.poll(ctx, top_id)
                    && let Some(v) = mode.value()
                {
                    h.set_mode(parse_filter_mode(v)?);
                }
                if cutoff.poll(ctx, top_id)
                    && let Some(v) = cutoff.value()
                {
                    h.set_cutoff(
                        validate_positive("filter cutoff", val_f64(v, "cutoff")?)?,
                        tween,
                    );
                }
                if resonance.poll(ctx, top_id)
                    && let Some(v) = resonance.value()
                {
                    h.set_resonance(
                        validate_unit("filter resonance", val_f64(v, "resonance")?)?,
                        tween,
                    );
                }
                if mix.poll(ctx, top_id)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            Self::Reverb { handle, feedback, damping, stereo_width, mix } => {
                let mut h = handle.lock();
                if feedback.poll(ctx, top_id)
                    && let Some(v) = feedback.value()
                {
                    h.set_feedback(
                        validate_unit("reverb feedback", val_f64(v, "feedback")?)?,
                        tween,
                    );
                }
                if damping.poll(ctx, top_id)
                    && let Some(v) = damping.value()
                {
                    h.set_damping(
                        validate_unit("reverb damping", val_f64(v, "damping")?)?,
                        tween,
                    );
                }
                if stereo_width.poll(ctx, top_id)
                    && let Some(v) = stereo_width.value()
                {
                    h.set_stereo_width(
                        validate_unit(
                            "reverb stereo_width",
                            val_f64(v, "stereo_width")?,
                        )?,
                        tween,
                    );
                }
                if mix.poll(ctx, top_id)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            Self::Delay { handle, feedback, mix, effects, .. } => {
                {
                    let mut h = handle.lock();
                    if feedback.poll(ctx, top_id)
                        && let Some(v) = feedback.value()
                    {
                        h.set_feedback(validate_db(val_f64(v, "feedback")?)?, tween);
                    }
                    if mix.poll(ctx, top_id)
                        && let Some(v) = mix.value()
                    {
                        h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                    }
                }
                for e in effects {
                    e.poll(ctx, top_id, tween)?;
                }
            }
            Self::Distortion { handle, kind, drive, mix } => {
                let mut h = handle.lock();
                if kind.poll(ctx, top_id)
                    && let Some(v) = kind.value()
                {
                    h.set_kind(parse_distortion_kind(v)?);
                }
                if drive.poll(ctx, top_id)
                    && let Some(v) = drive.value()
                {
                    h.set_drive(validate_drive(val_f64(v, "drive")?)?, tween);
                }
                if mix.poll(ctx, top_id)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            Self::Eq { handle, kind, frequency, gain, q } => {
                let mut h = handle.lock();
                if kind.poll(ctx, top_id)
                    && let Some(v) = kind.value()
                {
                    h.set_kind(parse_eq_kind(v)?);
                }
                if frequency.poll(ctx, top_id)
                    && let Some(v) = frequency.value()
                {
                    h.set_frequency(
                        validate_positive("eq frequency", val_f64(v, "frequency")?)?,
                        tween,
                    );
                }
                if gain.poll(ctx, top_id)
                    && let Some(v) = gain.value()
                {
                    h.set_gain(validate_db(val_f64(v, "gain")?)?, tween);
                }
                if q.poll(ctx, top_id)
                    && let Some(v) = q.value()
                {
                    h.set_q(validate_positive("eq q", val_f64(v, "q")?)?, tween);
                }
            }
            Self::Compressor {
                handle,
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
            } => {
                let mut h = handle.lock();
                if threshold.poll(ctx, top_id)
                    && let Some(v) = threshold.value()
                {
                    let th = val_f64(v, "threshold")?;
                    if !th.is_finite() {
                        return Err(AudioError::static_msg(literal!(
                            "compressor threshold must be finite"
                        )));
                    }
                    h.set_threshold(th, tween);
                }
                if ratio.poll(ctx, top_id)
                    && let Some(v) = ratio.value()
                {
                    h.set_ratio(
                        validate_positive("compressor ratio", val_f64(v, "ratio")?)?,
                        tween,
                    );
                }
                if attack.poll(ctx, top_id)
                    && let Some(v) = attack.value()
                {
                    h.set_attack_duration(val_dur(v, "attack")?, tween);
                }
                if release.poll(ctx, top_id)
                    && let Some(v) = release.value()
                {
                    h.set_release_duration(val_dur(v, "release")?, tween);
                }
                if makeup_gain.poll(ctx, top_id)
                    && let Some(v) = makeup_gain.value()
                {
                    h.set_makeup_gain(validate_db(val_f64(v, "makeup_gain")?)?, tween);
                }
                if mix.poll(ctx, top_id)
                    && let Some(v) = mix.value()
                {
                    h.set_mix(validate_mix(val_f64(v, "mix")?)?, tween);
                }
            }
            Self::Panning { handle, pan } => {
                if pan.poll(ctx, top_id)
                    && let Some(v) = pan.value()
                {
                    handle.lock().set_panning(validate_pan(val_f64(v, "pan")?)?, tween);
                }
            }
            Self::Volume { handle, volume } => {
                if volume.poll(ctx, top_id)
                    && let Some(v) = volume.value()
                {
                    handle.lock().set_volume(validate_db(val_f64(v, "volume")?)?, tween);
                }
            }
            Self::Custom { handle, param, .. } => {
                if param.poll(ctx, top_id)
                    && let Some(v) = param.value()
                {
                    handle.set_param(v.clone());
                }
            }
        }
        Ok(())
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        let mut r = |w: &mut RefWatch| w.release(ctx, top_id);
        match self {
            Self::Filter { mode, cutoff, resonance, mix, .. } => {
                r(mode);
                r(cutoff);
                r(resonance);
                r(mix);
            }
            Self::Reverb { feedback, damping, stereo_width, mix, .. } => {
                r(feedback);
                r(damping);
                r(stereo_width);
                r(mix);
            }
            Self::Delay { feedback, mix, effects, .. } => {
                r(feedback);
                r(mix);
                for e in effects {
                    e.release(ctx, top_id);
                }
            }
            Self::Distortion { kind, drive, mix, .. } => {
                r(kind);
                r(drive);
                r(mix);
            }
            Self::Eq { kind, frequency, gain, q, .. } => {
                r(kind);
                r(frequency);
                r(gain);
                r(q);
            }
            Self::Compressor {
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
                ..
            } => {
                r(threshold);
                r(ratio);
                r(attack);
                r(release);
                r(makeup_gain);
                r(mix);
            }
            Self::Panning { pan, .. } => r(pan),
            Self::Volume { volume, .. } => r(volume),
            Self::Custom { param, .. } => r(param),
        }
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Filter { mode, cutoff, resonance, mix, .. } => {
                mode.refs(refs);
                cutoff.refs(refs);
                resonance.refs(refs);
                mix.refs(refs);
            }
            Self::Reverb { feedback, damping, stereo_width, mix, .. } => {
                feedback.refs(refs);
                damping.refs(refs);
                stereo_width.refs(refs);
                mix.refs(refs);
            }
            Self::Delay { feedback, mix, effects, .. } => {
                feedback.refs(refs);
                mix.refs(refs);
                for e in effects {
                    e.refs(refs);
                }
            }
            Self::Distortion { kind, drive, mix, .. } => {
                kind.refs(refs);
                drive.refs(refs);
                mix.refs(refs);
            }
            Self::Eq { kind, frequency, gain, q, .. } => {
                kind.refs(refs);
                frequency.refs(refs);
                gain.refs(refs);
                q.refs(refs);
            }
            Self::Compressor {
                threshold,
                ratio,
                attack,
                release,
                makeup_gain,
                mix,
                ..
            } => {
                threshold.refs(refs);
                ratio.refs(refs);
                attack.refs(refs);
                release.refs(refs);
                makeup_gain.refs(refs);
                mix.refs(refs);
            }
            Self::Panning { pan, .. } => pan.refs(refs),
            Self::Volume { volume, .. } => volume.refs(refs),
            Self::Custom { param, .. } => param.refs(refs),
        }
    }
}

#[derive(Debug, Default)]
enum ChainState {
    #[default]
    Unset,
    Pending(Vec<PendingEffect>),
    Live(Vec<LiveEffect>),
}

/// Manages an ordered chain of effects on an `Engine`, `Track`, or `Send`.
#[derive(Debug, Default)]
pub(crate) struct EffectChain {
    state: ChainState,
}

impl EffectChain {
    pub(crate) fn is_unset(&self) -> bool {
        matches!(self.state, ChainState::Unset)
    }

    pub(crate) fn is_live(&self) -> bool {
        matches!(self.state, ChainState::Live(_))
    }

    /// Replace pending spec before creation, or validate/rebind when live.
    pub(crate) fn set_spec(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[EffectSpec],
        tween: Tween,
    ) -> Result<(), AudioError> {
        match &mut self.state {
            ChainState::Live(live) => {
                let same = live.len() == specs.len()
                    && live
                        .iter()
                        .zip(specs.iter())
                        .all(|(le, se)| le.matches_structure(se));
                if !same {
                    return Err(AudioError::static_msg(literal!(
                        "cannot change effects structurally after creation"
                    )));
                }
                for (le, se) in live.iter_mut().zip(specs.iter()) {
                    le.rebind(ctx, top_id, se, tween)?;
                }
                Ok(())
            }
            ChainState::Unset | ChainState::Pending(_) => {
                self.release(ctx, top_id);
                let pending =
                    specs.iter().map(|s| PendingEffect::bind(ctx, top_id, s)).collect();
                self.state = ChainState::Pending(pending);
                Ok(())
            }
        }
    }

    /// Reset a live chain back to `Pending` for an explicit rebuild (e.g. `open`
    /// re-triggered or `track` switched to a new parent).
    pub(crate) fn reset_to_pending(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[EffectSpec],
    ) {
        self.release(ctx, top_id);
        let pending = specs.iter().map(|s| PendingEffect::bind(ctx, top_id, s)).collect();
        self.state = ChainState::Pending(pending);
    }

    /// Move an already-live chain's watched refs back to `Pending` without losing
    /// bindings (used when re-opening with the same spec).
    pub(crate) fn demote_to_pending(&mut self) {
        let prev = std::mem::take(&mut self.state);
        self.state = match prev {
            ChainState::Live(live) => ChainState::Pending(
                live.into_iter().map(LiveEffect::into_pending).collect(),
            ),
            other => other,
        };
    }

    /// Poll pending watches and return `(all_ready, any_changed)`.
    pub(crate) fn poll_pending(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
    ) -> (bool, bool) {
        match &mut self.state {
            ChainState::Pending(pending) => {
                let mut ready = true;
                let mut changed = false;
                for e in pending {
                    let (r, c) = e.poll_ready(ctx, top_id);
                    ready &= r;
                    changed |= c;
                }
                (ready, changed)
            }
            ChainState::Live(_) => (true, false),
            ChainState::Unset => (false, false),
        }
    }

    /// Build Kira effects into `sink` and transition `Pending -> Live`.
    pub(crate) fn build_into<S: EffectSink>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sink: &mut S,
        sample_rate: Option<u32>,
    ) -> Result<(), AudioError> {
        let prev = std::mem::take(&mut self.state);
        let pending = match prev {
            ChainState::Pending(p) => p,
            ChainState::Live(l) => {
                self.state = ChainState::Live(l);
                return Ok(());
            }
            ChainState::Unset => return Ok(()),
        };
        let mut live = Vec::with_capacity(pending.len());
        let mut iter = pending.into_iter();
        while let Some(pe) = iter.next() {
            match pe.build(ctx, top_id, sink, sample_rate) {
                Ok(le) => live.push(le),
                Err((failed, e)) => {
                    let mut restored: Vec<PendingEffect> =
                        live.into_iter().map(LiveEffect::into_pending).collect();
                    restored.push(failed);
                    restored.extend(iter);
                    self.state = ChainState::Pending(restored);
                    return Err(e);
                }
            }
        }
        self.state = ChainState::Live(live);
        Ok(())
    }

    /// Build Kira effects into `sink` and return the `Vec<LiveEffect>` detached
    /// (for async `open` so live handles attach once the device finishes opening).
    pub(crate) fn build_detached<S: EffectSink>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sink: &mut S,
        sample_rate: Option<u32>,
    ) -> Result<Vec<LiveEffect>, AudioError> {
        let prev = std::mem::take(&mut self.state);
        let pending = match prev {
            ChainState::Pending(p) => p,
            ChainState::Live(l) => l.into_iter().map(LiveEffect::into_pending).collect(),
            ChainState::Unset => Vec::new(),
        };
        let mut live = Vec::with_capacity(pending.len());
        let mut iter = pending.into_iter();
        while let Some(pe) = iter.next() {
            match pe.build(ctx, top_id, sink, sample_rate) {
                Ok(le) => live.push(le),
                Err((failed, e)) => {
                    let mut restored: Vec<PendingEffect> =
                        live.into_iter().map(LiveEffect::into_pending).collect();
                    restored.push(failed);
                    restored.extend(iter);
                    self.state = ChainState::Pending(restored);
                    return Err(e);
                }
            }
        }
        Ok(live)
    }

    pub(crate) fn attach_live(&mut self, live: Vec<LiveEffect>) {
        self.state = ChainState::Live(live);
    }

    pub(crate) fn poll_live(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        tween: Tween,
    ) -> Result<(), AudioError> {
        if let ChainState::Live(live) = &mut self.state {
            for e in live {
                e.poll(ctx, top_id, tween)?;
            }
        }
        Ok(())
    }

    pub(crate) fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match &mut self.state {
            ChainState::Unset => {}
            ChainState::Pending(p) => {
                for e in p {
                    e.release(ctx, top_id);
                }
            }
            ChainState::Live(l) => {
                for e in l {
                    e.release(ctx, top_id);
                }
            }
        }
        self.state = ChainState::Unset;
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match &self.state {
            ChainState::Unset => {}
            ChainState::Pending(p) => {
                for e in p {
                    e.refs(refs);
                }
            }
            ChainState::Live(l) => {
                for e in l {
                    e.refs(refs);
                }
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) struct SendSpec {
    pub(crate) send: SendValue,
    pub(crate) volume: BindId,
}

impl SendSpec {
    pub(crate) fn parse_array(v: &Value) -> Result<Vec<Self>, AudioError> {
        let Value::Array(arr) = v else {
            return Err(AudioError::static_msg(literal!("sends must be an array")));
        };
        let mut out = Vec::with_capacity(arr.len());
        for item in arr.iter() {
            let Some([s_v, vol_v]) = rep::tuple_elems(item) else {
                return Err(AudioError::static_msg(literal!(
                    "each send entry must be a (Send, &f64) tuple"
                )));
            };
            let Value::Abstract(a) = s_v else {
                return Err(AudioError::static_msg(literal!("invalid Send handle")));
            };
            let send = a
                .downcast_ref::<SendValue>()
                .ok_or_else(|| AudioError::static_msg(literal!("invalid Send handle")))?
                .clone();
            let volume = ref_cell(vol_v).ok_or_else(|| {
                AudioError::static_msg(literal!("send volume must be a &f64 reference"))
            })?;
            if out.iter().any(|prev: &SendSpec| prev.send == send) {
                return Err(AudioError::static_msg(literal!(
                    "duplicate send target on track"
                )));
            }
            out.push(Self { send, volume });
        }
        Ok(out)
    }
}

#[derive(Debug)]
struct WatchedSend {
    send: SendValue,
    volume: RefWatch,
}

#[derive(Debug, Default)]
enum SendChainState {
    #[default]
    Unset,
    Pending(Vec<WatchedSend>),
    Live(Vec<WatchedSend>),
}

/// Manages a track's `#sends: Array<(Send, &f64)>` routing table and live send levels.
#[derive(Debug, Default)]
pub(crate) struct SendChain {
    state: SendChainState,
}

impl SendChain {
    pub(crate) fn is_unset(&self) -> bool {
        matches!(self.state, SendChainState::Unset)
    }

    pub(crate) fn set_spec(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[SendSpec],
        track: Option<&Mutex<TrackHandle>>,
        tween: Tween,
    ) -> Result<(), AudioError> {
        match &mut self.state {
            SendChainState::Live(live) => {
                let same = live.len() == specs.len()
                    && specs.iter().all(|s| live.iter().any(|w| w.send == s.send));
                if !same {
                    return Err(AudioError::static_msg(literal!(
                        "cannot change track sends structurally after creation"
                    )));
                }
                for spec in specs {
                    let w = live
                        .iter_mut()
                        .find(|w| w.send == spec.send)
                        .expect("verified above");
                    if w.volume.rebind(ctx, top_id, spec.volume)
                        && let Some(v) = w.volume.value()
                    {
                        let db = validate_db(val_f64(v, "send volume")?)?;
                        if let Some(tr) = track {
                            tr.lock().set_send(w.send.id(), db, tween).map_err(|e| {
                                AudioError::msg(format_compact!("set send: {e}"))
                            })?;
                        }
                    }
                }
                Ok(())
            }
            SendChainState::Unset | SendChainState::Pending(_) => {
                self.release(ctx, top_id);
                let pending = specs
                    .iter()
                    .map(|s| WatchedSend {
                        send: s.send.clone(),
                        volume: RefWatch::bind(ctx, top_id, s.volume),
                    })
                    .collect();
                self.state = SendChainState::Pending(pending);
                Ok(())
            }
        }
    }

    pub(crate) fn reset_to_pending(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[SendSpec],
    ) {
        self.release(ctx, top_id);
        let pending = specs
            .iter()
            .map(|s| WatchedSend {
                send: s.send.clone(),
                volume: RefWatch::bind(ctx, top_id, s.volume),
            })
            .collect();
        self.state = SendChainState::Pending(pending);
    }

    /// Poll pending send watches and return `(all_ready, any_changed)`.
    pub(crate) fn poll_pending(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
    ) -> (bool, bool) {
        match &mut self.state {
            SendChainState::Pending(pending) => {
                let mut ready = true;
                let mut changed = false;
                for w in pending {
                    changed |= w.volume.poll(ctx, top_id);
                    ready &= w.volume.value().is_some();
                }
                (ready, changed)
            }
            SendChainState::Live(_) => (true, false),
            SendChainState::Unset => (false, false),
        }
    }

    pub(crate) fn apply_to_builder(
        &mut self,
        mut builder: TrackBuilder,
        engine: &Arc<EngineInner>,
    ) -> Result<TrackBuilder, AudioError> {
        let entries = match &self.state {
            SendChainState::Pending(p) => p,
            SendChainState::Live(l) => l,
            SendChainState::Unset => return Ok(builder),
        };
        for w in entries {
            if !w.send.same_engine(engine) {
                return Err(AudioError::static_msg(literal!(
                    "send track belongs to a different engine"
                )));
            }
            let v = w
                .volume
                .value()
                .ok_or_else(|| AudioError::static_msg(literal!("send volume missing")))?;
            let db = validate_db(val_f64(v, "send volume")?)?;
            builder = builder.with_send(w.send.id(), db);
        }
        Ok(builder)
    }

    pub(crate) fn mark_live(&mut self) {
        let prev = std::mem::take(&mut self.state);
        self.state = match prev {
            SendChainState::Pending(p) => SendChainState::Live(p),
            other => other,
        };
    }

    pub(crate) fn poll_live(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        track: &Mutex<TrackHandle>,
        tween: Tween,
    ) -> Result<(), AudioError> {
        if let SendChainState::Live(live) = &mut self.state {
            for w in live {
                if w.volume.poll(ctx, top_id)
                    && let Some(v) = w.volume.value()
                {
                    let db = validate_db(val_f64(v, "send volume")?)?;
                    track
                        .lock()
                        .set_send(w.send.id(), db, tween)
                        .map_err(|e| AudioError::msg(format_compact!("set send: {e}")))?;
                }
            }
        }
        Ok(())
    }

    pub(crate) fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match &mut self.state {
            SendChainState::Unset => {}
            SendChainState::Pending(p) | SendChainState::Live(p) => {
                for w in p {
                    w.volume.release(ctx, top_id);
                }
            }
        }
        self.state = SendChainState::Unset;
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match &self.state {
            SendChainState::Unset => {}
            SendChainState::Pending(p) | SendChainState::Live(p) => {
                for w in p {
                    w.volume.refs(refs);
                }
            }
        }
    }
}
