use crate::{
    custom::{CustomEffectBuilder, CustomEffectHandle, CustomValue},
    ref_watch::{RefWatch, ref_cell},
    types::{
        AudioError, DirtyState, EngineInner, MAX_DB, SendValue, StandingErr, first_err,
        validate_db, validate_mix, validate_pan, validate_positive, validate_unit,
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
use poolshark::local::LPooled;
use std::time::Duration;
use triomphe::Arc;

/// Bounds recursive `effect::delay(#effects: ...)` nesting so malicious input
/// cannot overflow the stack.
const MAX_EFFECT_DEPTH: usize = 16;

/// Minimum delay time (1 ms = 16 frames at 16 kHz) so Kira's `Delay::process`
/// never rounds a delay buffer to 0 frames on a slow device.
const MIN_DELAY_TIME: Duration = Duration::from_millis(1);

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
    // below Decibels::SILENCE (-60 dB) and would produce NaN; > MAX_DB overflows f32.
    if !db.is_finite() || db <= Decibels::SILENCE.0 as f64 || db > MAX_DB {
        return Err(AudioError::msg(format_compact!(
            "distortion drive must be finite in (-60.0, {MAX_DB}] dB"
        )));
    }
    Ok(Decibels(db as f32))
}

fn validate_threshold(v: &Value) -> Result<f64, AudioError> {
    let th = val_f64(v, "threshold")?;
    if !th.is_finite() || !(th as f32).is_finite() {
        return Err(AudioError::static_msg(literal!(
            "compressor threshold must be finite"
        )));
    }
    Ok(th)
}

fn validate_delay_time(
    d: Duration,
    sample_rate: Option<u32>,
) -> Result<Duration, AudioError> {
    if d < MIN_DELAY_TIME || d > MAX_DELAY_TIME {
        return Err(AudioError::static_msg(literal!(
            "delay time must be >= 1ms and <= 60s"
        )));
    }
    // Kira's Delay::process chunks by `delay_time_frames`; 0 frames panics.
    if let Some(sr) = sample_rate
        && (d.as_secs_f64() * sr as f64) as usize == 0
    {
        return Err(AudioError::static_msg(literal!(
            "delay time must be at least one frame at the engine sample rate"
        )));
    }
    Ok(d)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum EffectKind {
    Filter,
    Reverb,
    Delay,
    Distortion,
    Eq,
    Compressor,
    Panning,
    Volume,
}

impl EffectKind {
    fn from_tag(tag: &str) -> Option<Self> {
        match tag {
            "Filter" => Some(Self::Filter),
            "Reverb" => Some(Self::Reverb),
            "Delay" => Some(Self::Delay),
            "Distortion" => Some(Self::Distortion),
            "Eq" => Some(Self::Eq),
            "Compressor" => Some(Self::Compressor),
            "Panning" => Some(Self::Panning),
            "Volume" => Some(Self::Volume),
            _ => None,
        }
    }

    fn param_names(self) -> &'static [&'static str] {
        match self {
            Self::Filter => &["mode", "cutoff", "resonance", "mix"],
            Self::Reverb => &["feedback", "damping", "stereo_width", "mix"],
            Self::Delay => &["feedback", "mix"],
            Self::Distortion => &["kind", "drive", "mix"],
            Self::Eq => &["kind", "frequency", "gain", "q"],
            Self::Compressor => {
                &["threshold", "ratio", "attack", "release", "makeup_gain", "mix"]
            }
            Self::Panning => &["pan"],
            Self::Volume => &["volume"],
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum EffectSpec {
    Builtin {
        kind: EffectKind,
        params: Box<[BindId]>,
        /// Present iff `kind == EffectKind::Delay`.
        delay: Option<(Duration, Vec<EffectSpec>)>,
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
        let Some(kind) = EffectKind::from_tag(tag.as_str()) else {
            return Err(AudioError::msg(format_compact!("unknown effect `{tag}`")));
        };
        let fields = rep::struct_fields(payload)
            .ok_or_else(|| AudioError::static_msg(literal!("invalid effect record")))?;
        let mut params: LPooled<Vec<BindId>> = LPooled::take();
        for &name in kind.param_names() {
            params.push(field_cell(fields, name)?);
        }
        let delay = if kind == EffectKind::Delay {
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
            Some((time, effects))
        } else {
            None
        };
        Ok(Self::Builtin { kind, params: params.drain(..).collect(), delay })
    }
}

#[derive(Debug)]
pub(crate) struct ParamWatch {
    watch: RefWatch,
    err: Option<AudioError>,
    dirty: DirtyState,
}

impl ParamWatch {
    fn bind(ctx: &mut ExecCtx<'_>, top_id: ExprId, cell: BindId) -> Self {
        Self {
            watch: RefWatch::bind(ctx, top_id, cell),
            err: None,
            dirty: DirtyState::Clean,
        }
    }

    fn rebind(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId, cell: BindId) {
        let changed_cell = cell != self.watch.cell();
        if self.watch.rebind(ctx, top_id, cell) {
            self.dirty = DirtyState::Fresh;
        } else if changed_cell {
            if self.watch.value().is_some() {
                if self.err.is_some() {
                    self.dirty = DirtyState::Fresh;
                }
            } else {
                self.dirty = DirtyState::Clean;
                self.err = None;
            }
        }
    }
}

#[derive(Debug)]
enum PendingEffect {
    Builtin {
        kind: EffectKind,
        params: Box<[ParamWatch]>,
        delay: Option<(Duration, Vec<PendingEffect>)>,
    },
    Custom {
        spec: CustomValue,
        param: RefWatch,
    },
}

fn param_val<'a>(params: &'a [ParamWatch], idx: usize) -> Result<&'a Value, AudioError> {
    params[idx]
        .watch
        .value()
        .ok_or_else(|| AudioError::static_msg(literal!("effect parameter missing")))
}

impl PendingEffect {
    fn bind(ctx: &mut ExecCtx<'_>, top_id: ExprId, spec: &EffectSpec) -> Self {
        match spec {
            EffectSpec::Builtin { kind, params, delay } => Self::Builtin {
                kind: *kind,
                params: params
                    .iter()
                    .map(|&cell| ParamWatch::bind(ctx, top_id, cell))
                    .collect(),
                delay: delay.as_ref().map(|(time, nested)| {
                    (*time, nested.iter().map(|e| Self::bind(ctx, top_id, e)).collect())
                }),
            },
            EffectSpec::Custom(spec) => Self::Custom {
                param: RefWatch::bind(ctx, top_id, spec.inner.param_cell),
                spec: spec.clone(),
            },
        }
    }

    fn poll_ready(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) -> (bool, bool) {
        match self {
            Self::Builtin { params, delay, .. } => {
                let mut ready = true;
                let mut changed = false;
                for p in params.iter_mut() {
                    changed |= p.watch.poll(ctx, top_id);
                    ready &= p.watch.value().is_some();
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        let (r, c) = e.poll_ready(ctx, top_id);
                        ready &= r;
                        changed |= c;
                    }
                }
                (ready, changed)
            }
            Self::Custom { param, .. } => {
                let changed = param.poll(ctx, top_id);
                (param.value().is_some(), changed)
            }
        }
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match self {
            Self::Builtin { params, delay, .. } => {
                for p in params.iter_mut() {
                    p.watch.release(ctx, top_id);
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.release(ctx, top_id);
                    }
                }
            }
            Self::Custom { param, .. } => param.release(ctx, top_id),
        }
    }

    fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Builtin { params, delay, .. } => {
                for p in params.iter() {
                    p.watch.refs(refs);
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.refs(refs);
                    }
                }
            }
            Self::Custom { param, .. } => param.refs(refs),
        }
    }

    fn build<S: EffectSink>(
        mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sample_rate: Option<u32>,
        sink: &mut S,
    ) -> Result<LiveEffect, (Self, AudioError)> {
        match &mut self {
            Self::Builtin { kind, params, delay } => {
                let kind = *kind;
                for p in params.iter_mut() {
                    p.err = None;
                    p.dirty = DirtyState::Clean;
                }
                if kind == EffectKind::Delay {
                    let parsed = (|| -> Result<_, AudioError> {
                        let time = delay.as_ref().expect("delay payload").0;
                        let t = validate_delay_time(time, sample_rate)?;
                        let fb =
                            validate_db(val_f64(param_val(params, 0)?, "feedback")?)?;
                        let mx = validate_mix(val_f64(param_val(params, 1)?, "mix")?)?;
                        Ok((t, fb, mx))
                    })();
                    let (t, fb, mx) = match parsed {
                        Ok(v) => v,
                        Err(e) => return Err((self, e)),
                    };
                    let mut builder =
                        DelayBuilder::new().delay_time(t).feedback(fb).mix(mx);
                    let Self::Builtin { kind, params, delay } = self else {
                        unreachable!()
                    };
                    let (time, effects) = delay.expect("delay payload");
                    let mut live_nested = Vec::with_capacity(effects.len());
                    let mut iter = effects.into_iter();
                    while let Some(sub) = iter.next() {
                        match sub.build(ctx, top_id, sample_rate, &mut builder) {
                            Ok(le) => live_nested.push(le),
                            Err((failed, e)) => {
                                let mut restored: Vec<PendingEffect> = live_nested
                                    .into_iter()
                                    .map(LiveEffect::into_pending)
                                    .collect();
                                restored.push(failed);
                                restored.extend(iter);
                                return Err((
                                    Self::Builtin {
                                        kind,
                                        params,
                                        delay: Some((time, restored)),
                                    },
                                    e,
                                ));
                            }
                        }
                    }
                    let handle =
                        EffectHandle::Delay(Mutex::new(sink.add_effect(builder)));
                    return Ok(LiveEffect::Builtin {
                        kind,
                        handle,
                        params,
                        delay: Some((time, live_nested)),
                    });
                }

                let handle = match build_non_delay(kind, params, sink) {
                    Ok(h) => h,
                    Err(e) => return Err((self, e)),
                };
                let Self::Builtin { kind, params, .. } = self else { unreachable!() };
                Ok(LiveEffect::Builtin { kind, handle, params, delay: None })
            }
            Self::Custom { .. } => {
                let Self::Custom { spec, param } = self else { unreachable!() };
                let Some(init_param) = param.value().cloned() else {
                    return Err((
                        Self::Custom { spec, param },
                        AudioError::static_msg(literal!("effect parameter missing")),
                    ));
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

fn build_non_delay<S: EffectSink>(
    kind: EffectKind,
    params: &[ParamWatch],
    sink: &mut S,
) -> Result<EffectHandle, AudioError> {
    let p = |i| param_val(params, i);
    match kind {
        EffectKind::Filter => {
            let m = parse_filter_mode(p(0)?)?;
            let c = validate_positive("filter cutoff", val_f64(p(1)?, "cutoff")?)?;
            let r = validate_unit("filter resonance", val_f64(p(2)?, "resonance")?)?;
            let mx = validate_mix(val_f64(p(3)?, "mix")?)?;
            let h = sink
                .add_effect(FilterBuilder::new().mode(m).cutoff(c).resonance(r).mix(mx));
            Ok(EffectHandle::Filter(Mutex::new(h)))
        }
        EffectKind::Reverb => {
            let fb = validate_unit("reverb feedback", val_f64(p(0)?, "feedback")?)?;
            let dm = validate_unit("reverb damping", val_f64(p(1)?, "damping")?)?;
            let sw =
                validate_unit("reverb stereo_width", val_f64(p(2)?, "stereo_width")?)?;
            let mx = validate_mix(val_f64(p(3)?, "mix")?)?;
            let h = sink.add_effect(
                ReverbBuilder::new().feedback(fb).damping(dm).stereo_width(sw).mix(mx),
            );
            Ok(EffectHandle::Reverb(Mutex::new(h)))
        }
        EffectKind::Distortion => {
            let k = parse_distortion_kind(p(0)?)?;
            let d = validate_drive(val_f64(p(1)?, "drive")?)?;
            let mx = validate_mix(val_f64(p(2)?, "mix")?)?;
            let h = sink.add_effect(DistortionBuilder::new().kind(k).drive(d).mix(mx));
            Ok(EffectHandle::Distortion(Mutex::new(h)))
        }
        EffectKind::Eq => {
            let k = parse_eq_kind(p(0)?)?;
            let f = validate_positive("eq frequency", val_f64(p(1)?, "frequency")?)?;
            let g = validate_db(val_f64(p(2)?, "gain")?)?;
            let qv = validate_positive("eq q", val_f64(p(3)?, "q")?)?;
            let h = sink.add_effect(EqFilterBuilder::new(k, f, g, qv));
            Ok(EffectHandle::Eq(Mutex::new(h)))
        }
        EffectKind::Compressor => {
            let th = validate_threshold(p(0)?)?;
            let ra = validate_positive("compressor ratio", val_f64(p(1)?, "ratio")?)?;
            let at = val_dur(p(2)?, "attack")?;
            let re = val_dur(p(3)?, "release")?;
            let mg = validate_db(val_f64(p(4)?, "makeup_gain")?)?;
            let mx = validate_mix(val_f64(p(5)?, "mix")?)?;
            let h = sink.add_effect(
                CompressorBuilder::new()
                    .threshold(th)
                    .ratio(ra)
                    .attack_duration(at)
                    .release_duration(re)
                    .makeup_gain(mg)
                    .mix(mx),
            );
            Ok(EffectHandle::Compressor(Mutex::new(h)))
        }
        EffectKind::Panning => {
            let pan = validate_pan(val_f64(p(0)?, "pan")?)?;
            let h = sink.add_effect(PanningControlBuilder(kira::Value::Fixed(pan)));
            Ok(EffectHandle::Panning(Mutex::new(h)))
        }
        EffectKind::Volume => {
            let db = validate_db(val_f64(p(0)?, "volume")?)?;
            let h = sink.add_effect(VolumeControlBuilder::new(db));
            Ok(EffectHandle::Volume(Mutex::new(h)))
        }
        EffectKind::Delay => unreachable!("handled above"),
    }
}

#[derive(Debug)]
pub(crate) enum EffectHandle {
    Filter(Mutex<FilterHandle>),
    Reverb(Mutex<ReverbHandle>),
    Delay(Mutex<DelayHandle>),
    Distortion(Mutex<DistortionHandle>),
    Eq(Mutex<EqFilterHandle>),
    Compressor(Mutex<CompressorHandle>),
    Panning(Mutex<PanningControlHandle>),
    Volume(Mutex<VolumeControlHandle>),
}

enum ApplyParamOutcome {
    Applied,
    BadParam(AudioError),
    BadTween(AudioError),
}

impl EffectHandle {
    fn apply_param(
        &self,
        idx: usize,
        v: &Value,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> ApplyParamOutcome {
        macro_rules! with_tween {
            ($val:expr, $apply:expr) => {{
                let val = match $val {
                    Ok(x) => x,
                    Err(e) => return ApplyParamOutcome::BadParam(e),
                };
                let tw = match tween() {
                    Ok(tw) => tw,
                    Err(e) => return ApplyParamOutcome::BadTween(e),
                };
                $apply(val, tw);
                ApplyParamOutcome::Applied
            }};
        }
        macro_rules! no_tween {
            ($val:expr, $apply:expr) => {{
                let val = match $val {
                    Ok(x) => x,
                    Err(e) => return ApplyParamOutcome::BadParam(e),
                };
                $apply(val);
                ApplyParamOutcome::Applied
            }};
        }
        match (self, idx) {
            (Self::Filter(h), 0) => {
                no_tween!(parse_filter_mode(v), |m| h.lock().set_mode(m))
            }
            (Self::Filter(h), 1) => with_tween!(
                val_f64(v, "cutoff").and_then(|x| validate_positive("filter cutoff", x)),
                |c, tw| h.lock().set_cutoff(c, tw)
            ),
            (Self::Filter(h), 2) => with_tween!(
                val_f64(v, "resonance")
                    .and_then(|x| validate_unit("filter resonance", x)),
                |r, tw| h.lock().set_resonance(r, tw)
            ),
            (Self::Filter(h), 3) => {
                with_tween!(val_f64(v, "mix").and_then(validate_mix), |m, tw| h
                    .lock()
                    .set_mix(m, tw))
            }
            (Self::Reverb(h), 0) => with_tween!(
                val_f64(v, "feedback").and_then(|x| validate_unit("reverb feedback", x)),
                |fb, tw| h.lock().set_feedback(fb, tw)
            ),
            (Self::Reverb(h), 1) => with_tween!(
                val_f64(v, "damping").and_then(|x| validate_unit("reverb damping", x)),
                |d, tw| h.lock().set_damping(d, tw)
            ),
            (Self::Reverb(h), 2) => with_tween!(
                val_f64(v, "stereo_width")
                    .and_then(|x| validate_unit("reverb stereo_width", x)),
                |sw, tw| h.lock().set_stereo_width(sw, tw)
            ),
            (Self::Reverb(h), 3) => {
                with_tween!(val_f64(v, "mix").and_then(validate_mix), |m, tw| h
                    .lock()
                    .set_mix(m, tw))
            }
            (Self::Delay(h), 0) => {
                with_tween!(val_f64(v, "feedback").and_then(validate_db), |fb, tw| h
                    .lock()
                    .set_feedback(fb, tw))
            }
            (Self::Delay(h), 1) => {
                with_tween!(val_f64(v, "mix").and_then(validate_mix), |m, tw| h
                    .lock()
                    .set_mix(m, tw))
            }
            (Self::Distortion(h), 0) => {
                no_tween!(parse_distortion_kind(v), |k| h.lock().set_kind(k))
            }
            (Self::Distortion(h), 1) => {
                with_tween!(val_f64(v, "drive").and_then(validate_drive), |d, tw| h
                    .lock()
                    .set_drive(d, tw))
            }
            (Self::Distortion(h), 2) => {
                with_tween!(val_f64(v, "mix").and_then(validate_mix), |m, tw| h
                    .lock()
                    .set_mix(m, tw))
            }
            (Self::Eq(h), 0) => no_tween!(parse_eq_kind(v), |k| h.lock().set_kind(k)),
            (Self::Eq(h), 1) => with_tween!(
                val_f64(v, "frequency")
                    .and_then(|x| validate_positive("eq frequency", x)),
                |f, tw| h.lock().set_frequency(f, tw)
            ),
            (Self::Eq(h), 2) => {
                with_tween!(val_f64(v, "gain").and_then(validate_db), |g, tw| h
                    .lock()
                    .set_gain(g, tw))
            }
            (Self::Eq(h), 3) => with_tween!(
                val_f64(v, "q").and_then(|x| validate_positive("eq q", x)),
                |q, tw| h.lock().set_q(q, tw)
            ),
            (Self::Compressor(h), 0) => with_tween!(validate_threshold(v), |th, tw| h
                .lock()
                .set_threshold(th, tw)),
            (Self::Compressor(h), 1) => with_tween!(
                val_f64(v, "ratio")
                    .and_then(|x| validate_positive("compressor ratio", x)),
                |r, tw| h.lock().set_ratio(r, tw)
            ),
            (Self::Compressor(h), 2) => with_tween!(val_dur(v, "attack"), |a, tw| h
                .lock()
                .set_attack_duration(a, tw)),
            (Self::Compressor(h), 3) => with_tween!(val_dur(v, "release"), |r, tw| h
                .lock()
                .set_release_duration(r, tw)),
            (Self::Compressor(h), 4) => {
                with_tween!(val_f64(v, "makeup_gain").and_then(validate_db), |mg, tw| h
                    .lock()
                    .set_makeup_gain(mg, tw))
            }
            (Self::Compressor(h), 5) => {
                with_tween!(val_f64(v, "mix").and_then(validate_mix), |m, tw| h
                    .lock()
                    .set_mix(m, tw))
            }
            (Self::Panning(h), 0) => {
                with_tween!(val_f64(v, "pan").and_then(validate_pan), |p, tw| h
                    .lock()
                    .set_panning(p, tw))
            }
            (Self::Volume(h), 0) => {
                with_tween!(val_f64(v, "volume").and_then(validate_db), |db, tw| h
                    .lock()
                    .set_volume(db, tw))
            }
            _ => unreachable!("param index matches EffectKind::param_names"),
        }
    }
}

#[derive(Debug)]
pub(crate) enum LiveEffect {
    Builtin {
        kind: EffectKind,
        handle: EffectHandle,
        params: Box<[ParamWatch]>,
        delay: Option<(Duration, Vec<LiveEffect>)>,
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
            Self::Builtin { kind, params, delay, .. } => PendingEffect::Builtin {
                kind,
                params,
                delay: delay.map(|(time, nested)| {
                    (time, nested.into_iter().map(Self::into_pending).collect())
                }),
            },
            Self::Custom { spec, param, .. } => PendingEffect::Custom { spec, param },
        }
    }

    fn matches_structure(&self, spec: &EffectSpec) -> bool {
        match (self, spec) {
            (
                Self::Builtin { kind: k1, delay: d1, .. },
                EffectSpec::Builtin { kind: k2, delay: d2, .. },
            ) => {
                if k1 != k2 {
                    return false;
                }
                match (d1, d2) {
                    (None, None) => true,
                    (Some((t1, e1)), Some((t2, e2))) => {
                        t1 == t2
                            && e1.len() == e2.len()
                            && e1
                                .iter()
                                .zip(e2.iter())
                                .all(|(a, b)| a.matches_structure(b))
                    }
                    _ => false,
                }
            }
            (Self::Custom { spec: a, .. }, EffectSpec::Custom(b)) => a.same_structure(b),
            _ => false,
        }
    }

    fn collect_errors(&self, out: &mut StandingErr<'_>) {
        match self {
            Self::Builtin { params, delay, .. } => {
                for p in params.iter() {
                    if let Some(e) = &p.err {
                        out.push(e.clone());
                    }
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.collect_errors(out);
                    }
                }
            }
            Self::Custom { handle, .. } => {
                if let Some(e) = handle.fault_error() {
                    out.push(e);
                }
            }
        }
    }

    fn has_unfaulted_custom(&self) -> bool {
        match self {
            Self::Builtin { delay, .. } => delay
                .as_ref()
                .is_some_and(|(_, nested)| nested.iter().any(Self::has_unfaulted_custom)),
            Self::Custom { handle, .. } => !handle.is_faulted(),
        }
    }

    fn maintain_custom_background(&self) {
        match self {
            Self::Builtin { delay, .. } => {
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.maintain_custom_background();
                    }
                }
            }
            Self::Custom { handle, .. } => handle.maintain_background(),
        }
    }

    fn apply_watched_param(
        handle: &EffectHandle,
        idx: usize,
        pw: &mut ParamWatch,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
        err: &mut Option<AudioError>,
    ) {
        if pw.dirty.is_dirty()
            && let Some(v) = pw.watch.value()
        {
            match handle.apply_param(idx, v, tween) {
                ApplyParamOutcome::Applied => {
                    pw.err = None;
                    pw.dirty = DirtyState::Clean;
                }
                ApplyParamOutcome::BadParam(e) => {
                    pw.err = Some(e.clone());
                    pw.dirty = DirtyState::Clean;
                    first_err(err, Err(e));
                }
                ApplyParamOutcome::BadTween(e) => {
                    pw.err = None;
                    if pw.dirty.wait() {
                        first_err(err, Err(e));
                    }
                }
            }
        }
    }

    fn rebind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        spec: &EffectSpec,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        let mut err: Option<AudioError> = None;
        match (self, spec) {
            (
                Self::Builtin { handle, params, delay, .. },
                EffectSpec::Builtin { params: cells, delay: spec_delay, .. },
            ) => {
                for (i, (pw, &cell)) in params.iter_mut().zip(cells.iter()).enumerate() {
                    pw.rebind(ctx, top_id, cell);
                    Self::apply_watched_param(handle, i, pw, tween, &mut err);
                }
                if let (Some((_, live_nested)), Some((_, spec_nested))) =
                    (delay.as_mut(), spec_delay.as_ref())
                {
                    for (le, se) in live_nested.iter_mut().zip(spec_nested.iter()) {
                        first_err(&mut err, le.rebind(ctx, top_id, se, tween));
                    }
                }
            }
            (Self::Custom { spec, handle, param }, EffectSpec::Custom(next)) => {
                *spec = next.clone();
                if param.rebind(ctx, top_id, next.inner.param_cell)
                    && let Some(v) = param.value()
                {
                    handle.set_param(v.clone());
                }
                first_err(&mut err, handle.poll_maintenance());
            }
            _ => unreachable!("rebind called after matches_structure"),
        }
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    fn poll(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        let mut err: Option<AudioError> = None;
        match self {
            Self::Builtin { handle, params, delay, .. } => {
                for (i, pw) in params.iter_mut().enumerate() {
                    if pw.watch.poll(ctx, top_id) {
                        pw.dirty = DirtyState::Fresh;
                    }
                    Self::apply_watched_param(handle, i, pw, tween, &mut err);
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        first_err(&mut err, e.poll(ctx, top_id, tween));
                    }
                }
            }
            Self::Custom { handle, param, .. } => {
                if param.poll(ctx, top_id)
                    && let Some(v) = param.value()
                {
                    handle.set_param(v.clone());
                }
                first_err(&mut err, handle.poll_maintenance());
            }
        }
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match self {
            Self::Builtin { params, delay, .. } => {
                for p in params.iter_mut() {
                    p.watch.release(ctx, top_id);
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.release(ctx, top_id);
                    }
                }
            }
            Self::Custom { param, .. } => param.release(ctx, top_id),
        }
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Builtin { params, delay, .. } => {
                for p in params.iter() {
                    p.watch.refs(refs);
                }
                if let Some((_, nested)) = delay {
                    for e in nested {
                        e.refs(refs);
                    }
                }
            }
            Self::Custom { param, .. } => param.refs(refs),
        }
    }
}

#[derive(Debug, Default)]
enum ChainState {
    #[default]
    Unset,
    Pending(Vec<PendingEffect>),
    /// Effects built into a builder handed to an async `open_cpal` task (or
    /// waiting in `pending_outcome` for a bottom argument to return).
    InFlight(Vec<LiveEffect>),
    Live(Vec<LiveEffect>),
}

/// Manages an ordered chain of effects on an `Engine`, `Track`, or `Send`.
#[derive(Debug, Default)]
pub(crate) struct EffectChain {
    state: ChainState,
    struct_err: Option<AudioError>,
}

impl EffectChain {
    pub(crate) fn is_unset(&self) -> bool {
        matches!(self.state, ChainState::Unset)
    }

    pub(crate) fn is_live(&self) -> bool {
        matches!(self.state, ChainState::Live(_))
    }

    pub(crate) fn collect_errors(&self, out: &mut StandingErr<'_>) {
        if let Some(e) = &self.struct_err {
            out.push(e.clone());
        }
        if let ChainState::Live(live) = &self.state {
            for e in live {
                e.collect_errors(out);
            }
        }
    }

    pub(crate) fn has_unfaulted_custom(&self) -> bool {
        match &self.state {
            ChainState::Live(live) => live.iter().any(LiveEffect::has_unfaulted_custom),
            ChainState::Unset | ChainState::Pending(_) | ChainState::InFlight(_) => false,
        }
    }

    pub(crate) fn maintain_custom_background(&self) {
        if let ChainState::Live(live) = &self.state {
            for e in live {
                e.maintain_custom_background();
            }
        }
    }

    /// Parse `#effects` and replace pending spec or validate/rebind when live,
    /// recording `struct_err` on parse errors too so invalid arrays stay bad.
    pub(crate) fn set_spec_value(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        v: &Value,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        match EffectSpec::parse_array(v) {
            Ok(specs) => self.set_spec(ctx, top_id, &specs, tween),
            Err(e) => {
                self.struct_err = Some(e.clone());
                Err(e)
            }
        }
    }

    /// Replace pending spec before creation, or validate/rebind when live.
    pub(crate) fn set_spec(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[EffectSpec],
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        match &mut self.state {
            ChainState::Live(live) => {
                let same = live.len() == specs.len()
                    && live
                        .iter()
                        .zip(specs.iter())
                        .all(|(le, se)| le.matches_structure(se));
                if !same {
                    let e = AudioError::static_msg(literal!(
                        "cannot change effects structurally after creation"
                    ));
                    self.struct_err = Some(e.clone());
                    return Err(e);
                }
                self.struct_err = None;
                let mut err: Option<AudioError> = None;
                for (le, se) in live.iter_mut().zip(specs.iter()) {
                    first_err(&mut err, le.rebind(ctx, top_id, se, tween));
                }
                match err {
                    Some(e) => Err(e),
                    None => Ok(()),
                }
            }
            ChainState::Unset | ChainState::Pending(_) | ChainState::InFlight(_) => {
                self.reset_to_pending(ctx, top_id, specs);
                Ok(())
            }
        }
    }

    /// Reset a chain back to `Pending` for an explicit rebuild (e.g. `open`
    /// re-triggered or `track` switched to a new parent).
    pub(crate) fn reset_to_pending(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[EffectSpec],
    ) {
        self.release(ctx, top_id);
        self.struct_err = None;
        let pending = specs.iter().map(|s| PendingEffect::bind(ctx, top_id, s)).collect();
        self.state = ChainState::Pending(pending);
    }

    /// Move a live or in-flight chain's watched refs back to `Pending` without
    /// losing bindings (used when re-opening, cancelling an in-flight open, or
    /// changing parent).
    pub(crate) fn demote_to_pending(&mut self) {
        self.struct_err = None;
        let prev = std::mem::take(&mut self.state);
        self.state = match prev {
            ChainState::Live(live) | ChainState::InFlight(live) => ChainState::Pending(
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
            ChainState::Live(_) | ChainState::InFlight(_) => (true, false),
            ChainState::Unset => (false, false),
        }
    }

    /// Build Kira effects into `sink` and transition `Pending -> Live`.
    pub(crate) fn build_into<S: EffectSink>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sample_rate: Option<u32>,
        sink: &mut S,
    ) -> Result<(), AudioError> {
        if matches!(self.state, ChainState::Live(_) | ChainState::Unset) {
            return Ok(());
        }
        self.build_in_flight(ctx, top_id, sample_rate, sink)?;
        self.attach_in_flight();
        Ok(())
    }

    /// Build Kira effects into `sink` and transition `Pending -> InFlight`
    /// (for async `open` so live handles stay tracked by the chain until
    /// `attach_in_flight` or `demote_to_pending`).
    pub(crate) fn build_in_flight<S: EffectSink>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        sample_rate: Option<u32>,
        sink: &mut S,
    ) -> Result<(), AudioError> {
        let prev = std::mem::take(&mut self.state);
        let pending = match prev {
            ChainState::Pending(p) => p,
            ChainState::Live(l) | ChainState::InFlight(l) => {
                l.into_iter().map(LiveEffect::into_pending).collect()
            }
            ChainState::Unset => Vec::new(),
        };
        let mut live = Vec::with_capacity(pending.len());
        let mut iter = pending.into_iter();
        while let Some(pe) = iter.next() {
            match pe.build(ctx, top_id, sample_rate, sink) {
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
        self.struct_err = None;
        self.state = ChainState::InFlight(live);
        Ok(())
    }

    /// Transition `InFlight -> Live` once an async `open` succeeds.
    pub(crate) fn attach_in_flight(&mut self) {
        self.struct_err = None;
        let prev = std::mem::take(&mut self.state);
        self.state = match prev {
            ChainState::InFlight(live) => ChainState::Live(live),
            other => other,
        };
    }

    pub(crate) fn poll_live(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        let mut err: Option<AudioError> = None;
        if let ChainState::Live(live) = &mut self.state {
            for e in live {
                first_err(&mut err, e.poll(ctx, top_id, tween));
            }
        }
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    pub(crate) fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match &mut self.state {
            ChainState::Unset => {}
            ChainState::Pending(p) => {
                for e in p {
                    e.release(ctx, top_id);
                }
            }
            ChainState::InFlight(l) | ChainState::Live(l) => {
                for e in l {
                    e.release(ctx, top_id);
                }
            }
        }
        self.struct_err = None;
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
            ChainState::InFlight(l) | ChainState::Live(l) => {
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
    volume: ParamWatch,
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
    struct_err: Option<AudioError>,
}

impl WatchedSend {
    fn apply(
        &mut self,
        track: Option<&Mutex<TrackHandle>>,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
        err: &mut Option<AudioError>,
    ) {
        if !self.volume.dirty.is_dirty() {
            return;
        }
        let Some(v) = self.volume.watch.value() else { return };
        let db = match val_f64(v, "send volume").and_then(validate_db) {
            Ok(db) => db,
            Err(e) => {
                self.volume.err = Some(e.clone());
                self.volume.dirty = DirtyState::Clean;
                first_err(err, Err(e));
                return;
            }
        };
        let tw = match tween() {
            Ok(tw) => tw,
            Err(e) => {
                self.volume.err = None;
                if self.volume.dirty.wait() {
                    first_err(err, Err(e));
                }
                return;
            }
        };
        if let Some(tr) = track
            && let Err(e) = tr.lock().set_send(self.send.id(), db, tw)
        {
            let err_val = AudioError::msg(format_compact!("set send: {e}"));
            self.volume.err = Some(err_val.clone());
            self.volume.dirty = DirtyState::Clean;
            first_err(err, Err(err_val));
            return;
        }
        self.volume.err = None;
        self.volume.dirty = DirtyState::Clean;
    }
}

impl SendChain {
    pub(crate) fn is_unset(&self) -> bool {
        matches!(self.state, SendChainState::Unset)
    }

    pub(crate) fn collect_errors(&self, out: &mut StandingErr<'_>) {
        if let Some(e) = &self.struct_err {
            out.push(e.clone());
        }
        if let SendChainState::Live(live) = &self.state {
            for w in live {
                if let Some(e) = &w.volume.err {
                    out.push(e.clone());
                }
            }
        }
    }

    pub(crate) fn set_spec_value(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        v: &Value,
        track: Option<&Mutex<TrackHandle>>,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        match SendSpec::parse_array(v) {
            Ok(specs) => self.set_spec(ctx, top_id, &specs, track, tween),
            Err(e) => {
                self.struct_err = Some(e.clone());
                Err(e)
            }
        }
    }

    pub(crate) fn set_spec(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        specs: &[SendSpec],
        track: Option<&Mutex<TrackHandle>>,
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        match &mut self.state {
            SendChainState::Live(live) => {
                let same = live.len() == specs.len()
                    && specs.iter().all(|s| live.iter().any(|w| w.send == s.send));
                if !same {
                    let e = AudioError::static_msg(literal!(
                        "cannot change track sends structurally after creation"
                    ));
                    self.struct_err = Some(e.clone());
                    return Err(e);
                }
                self.struct_err = None;
                let mut err: Option<AudioError> = None;
                for spec in specs {
                    let w = live
                        .iter_mut()
                        .find(|w| w.send == spec.send)
                        .expect("verified above");
                    w.volume.rebind(ctx, top_id, spec.volume);
                    w.apply(track, tween, &mut err);
                }
                match err {
                    Some(e) => Err(e),
                    None => Ok(()),
                }
            }
            SendChainState::Unset | SendChainState::Pending(_) => {
                self.reset_to_pending(ctx, top_id, specs);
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
        self.struct_err = None;
        let pending = specs
            .iter()
            .map(|s| WatchedSend {
                send: s.send.clone(),
                volume: ParamWatch::bind(ctx, top_id, s.volume),
            })
            .collect();
        self.state = SendChainState::Pending(pending);
    }

    pub(crate) fn demote_to_pending(&mut self) {
        self.struct_err = None;
        let prev = std::mem::take(&mut self.state);
        self.state = match prev {
            SendChainState::Live(live) => SendChainState::Pending(live),
            other => other,
        };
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
                    changed |= w.volume.watch.poll(ctx, top_id);
                    ready &= w.volume.watch.value().is_some();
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
        let entries = match &mut self.state {
            SendChainState::Pending(p) | SendChainState::Live(p) => p,
            SendChainState::Unset => return Ok(builder),
        };
        for w in entries {
            if !w.send.same_engine(engine) {
                return Err(AudioError::static_msg(literal!(
                    "send track belongs to a different engine"
                )));
            }
            let v =
                w.volume.watch.value().ok_or_else(|| {
                    AudioError::static_msg(literal!("send volume missing"))
                })?;
            let db = validate_db(val_f64(v, "send volume")?)?;
            w.volume.err = None;
            w.volume.dirty = DirtyState::Clean;
            builder = builder.with_send(w.send.id(), db);
        }
        Ok(builder)
    }

    pub(crate) fn mark_live(&mut self) {
        self.struct_err = None;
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
        tween: &mut impl FnMut() -> Result<Tween, AudioError>,
    ) -> Result<(), AudioError> {
        let mut err: Option<AudioError> = None;
        if let SendChainState::Live(live) = &mut self.state {
            for w in live {
                if w.volume.watch.poll(ctx, top_id) {
                    w.volume.dirty = DirtyState::Fresh;
                }
                w.apply(Some(track), tween, &mut err);
            }
        }
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    pub(crate) fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        match &mut self.state {
            SendChainState::Unset => {}
            SendChainState::Pending(p) | SendChainState::Live(p) => {
                for w in p {
                    w.volume.watch.release(ctx, top_id);
                }
            }
        }
        self.struct_err = None;
        self.state = SendChainState::Unset;
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        match &self.state {
            SendChainState::Unset => {}
            SendChainState::Pending(p) | SendChainState::Live(p) => {
                for w in p {
                    w.volume.watch.refs(refs);
                }
            }
        }
    }
}
