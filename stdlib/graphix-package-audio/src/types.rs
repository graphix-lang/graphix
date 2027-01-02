use arcstr::{ArcStr, literal};
use bytes::Bytes;
use compact_str::format_compact;
use graphix_compiler::{BindId, ExecCtx, Node, Tag, TagValue, rep};
use graphix_package_core::Reaped;
use kira::{
    AudioManager, AudioManagerSettings, Capacities, Decibels, Easing, Mix, Panning,
    PlaybackRate, StartTime, Tween,
    backend::{Backend, Renderer, cpal::CpalBackend},
    clock::{ClockHandle, ClockId, ClockSpeed, ClockTime},
    sound::{
        EndPosition, PlaybackPosition, PlaybackState, Region, SoundData,
        static_sound::StaticSoundData,
    },
    track::{
        MainTrackBuilder, SendTrackBuilder, SendTrackHandle, SendTrackId, TrackBuilder,
        TrackHandle, TrackPlaybackState,
    },
};
use netidx_derive::IntoValue;
use netidx_value::Value;
use parking_lot::Mutex;
use std::{
    fmt,
    sync::atomic::{AtomicBool, AtomicU64, Ordering},
    time::Duration,
};
use triomphe::Arc;

/// Max allowed clock tick frequency (Hz) so Kira's `while tick_timer >= 1.0`
/// loop cannot hang the audio thread or `mock_render`.
const MAX_CLOCK_HZ: f64 = 10_000.0;

/// Max allowed playback rate so Kira's `while fractional_position >= 1.0`
/// loop cannot spin the audio thread or `mock_render`.
pub(crate) const MAX_RATE: f64 = 1024.0;

/// Max allowed decibel gain so `Decibels(db as f32)` and its amplitude are
/// always finite (f32 amplitude overflows near +770 dB).
pub(crate) const MAX_DB: f64 = 200.0;

/// Read a builtin argument node, preserving its full `Tag` (including
/// bottomness, `FIRED`, and `MOVED` bits).
pub(crate) fn read_arg(ctx: &mut ExecCtx<'_>, node: &mut Node) -> (Option<Value>, Tag) {
    let tv = node.update(ctx);
    let tag = tv.tag();
    if tag.is_bottom() { (None, tag) } else { (Some(tv.value_cloned()), tag) }
}

/// Whether a level control argument changed since the last update (fired live
/// or arrived `MOVED` across a wake).
pub(crate) fn level_changed(tag: Tag) -> bool {
    !tag.is_bottom() && (tag.is_fired() || tag.moved())
}

/// Whether a level or watched `&` parameter still needs Kira updated, and
/// whether a tween/start-time error should be reported (`Fresh`) or waited out
/// silently (`Waiting`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum DirtyState {
    #[default]
    Clean,
    Fresh,
    Waiting,
}

impl DirtyState {
    pub(crate) fn is_dirty(self) -> bool {
        self != Self::Clean
    }

    /// Transition to `Waiting` and return whether this state was `Fresh` (i.e.
    /// whether the caller should report the blocking `#fade`/`#when` error).
    pub(crate) fn wait(&mut self) -> bool {
        let was_fresh = *self == Self::Fresh;
        *self = Self::Waiting;
        was_fresh
    }
}

/// Latest value of a level-controlled argument together with whether Kira still
/// needs it applied. Stays dirty across bottom-argument cycles and failed
/// `#fade`/`#when` resolutions until Kira accepts the update (or the value
/// itself fails validation).
#[derive(Debug, Clone)]
pub(crate) struct Level<T> {
    val: Option<T>,
    dirty: DirtyState,
    tag: Tag,
}

impl<T> Default for Level<T> {
    fn default() -> Self {
        Self { val: None, dirty: DirtyState::Clean, tag: Tag::IDENTITY }
    }
}

impl<T> Level<T> {
    pub(crate) fn update(&mut self, val: Option<T>, tag: Tag) {
        if let Some(v) = val {
            self.val = Some(v);
            if level_changed(tag) {
                self.dirty = DirtyState::Fresh;
                self.tag = tag;
            }
        }
    }

    pub(crate) fn get(&self) -> Option<&T> {
        self.val.as_ref()
    }

    pub(crate) fn is_some(&self) -> bool {
        self.val.is_some()
    }

    pub(crate) fn is_dirty(&self) -> bool {
        self.dirty.is_dirty()
    }

    /// Mark this valid level as waiting silently for `#fade`/`#when` to become
    /// valid, returning `true` iff it was newly changed (`Fresh`) this cycle.
    pub(crate) fn mark_waiting(&mut self) -> bool {
        self.dirty.wait()
    }

    pub(crate) fn tag(&self) -> Tag {
        self.tag
    }

    pub(crate) fn clear_dirty(&mut self) {
        self.dirty = DirtyState::Clean;
    }

    pub(crate) fn reset(&mut self) {
        self.val = None;
        self.dirty = DirtyState::Clean;
        self.tag = Tag::IDENTITY;
    }
}

impl<T: Copy> Level<T> {
    pub(crate) fn copied(&self) -> Option<T> {
        self.val
    }
}

#[derive(Debug, Clone, Default)]
enum GateState<T> {
    #[default]
    Idle,
    /// Requested and not yet attempted (or waiting on missing arguments / `&` watches).
    Pending(T),
    /// Attempted and failed validation; retries on input change or bottom output
    /// and survives `sleep`.
    Failed(T),
    /// Async creation launched to recover from `Failed`; if `sleep` cancels the
    /// in-flight task before it completes, returns to `Failed` so wake recovers.
    Retrying(T),
}

/// Tracks a pending bus/clock/source creation request and whether the last
/// attempt failed, so retries happen once per input change, never refire
/// errors on quiet cycles, and recover cleanly across `sleep`/`wake`.
#[derive(Debug, Clone)]
pub(crate) struct CreateGate<T = ()> {
    state: GateState<T>,
}

impl<T> Default for CreateGate<T> {
    fn default() -> Self {
        Self { state: GateState::Idle }
    }
}

impl<T> CreateGate<T> {
    pub(crate) fn request(&mut self, item: T) {
        self.state = GateState::Pending(item);
    }

    pub(crate) fn clear(&mut self) {
        self.state = GateState::Idle;
    }

    /// Record that an async open/decode task has been launched: a normal
    /// `Pending` request becomes `Idle`, while a `Failed` recovery attempt
    /// becomes `Retrying` until its outcome lands.
    pub(crate) fn launched_async(&mut self) {
        self.state = match std::mem::take(&mut self.state) {
            GateState::Failed(item) | GateState::Retrying(item) => {
                GateState::Retrying(item)
            }
            GateState::Idle | GateState::Pending(_) => GateState::Idle,
        };
    }

    /// Drop an unattempted trigger/source on sleep while keeping a failed
    /// creation request (including an in-flight recovery retry) so wake can
    /// recover once inputs are valid.
    pub(crate) fn on_sleep(&mut self) {
        self.state = match std::mem::take(&mut self.state) {
            GateState::Failed(item) | GateState::Retrying(item) => {
                GateState::Failed(item)
            }
            GateState::Idle | GateState::Pending(_) => GateState::Idle,
        };
    }

    pub(crate) fn take(&mut self) -> Option<T> {
        match std::mem::take(&mut self.state) {
            GateState::Pending(item)
            | GateState::Failed(item)
            | GateState::Retrying(item) => Some(item),
            GateState::Idle => None,
        }
    }

    pub(crate) fn fail_with(&mut self, item: T) {
        self.state = GateState::Failed(item);
    }

    pub(crate) fn mark_failed(&mut self) {
        self.state = match std::mem::take(&mut self.state) {
            GateState::Pending(item)
            | GateState::Failed(item)
            | GateState::Retrying(item) => GateState::Failed(item),
            GateState::Idle => GateState::Idle,
        };
    }

    /// Whether a request is waiting to run (`Pending` or `Failed`, not
    /// `Idle` or an already-launched `Retrying` task).
    pub(crate) fn is_pending(&self) -> bool {
        matches!(self.state, GateState::Pending(_) | GateState::Failed(_))
    }

    /// Whether the gate holds any non-idle state (for quiescence checks).
    pub(crate) fn is_active(&self) -> bool {
        !matches!(self.state, GateState::Idle)
    }

    pub(crate) fn is_failed(&self) -> bool {
        matches!(self.state, GateState::Failed(_))
    }

    pub(crate) fn pending(&self) -> Option<&T> {
        match &self.state {
            GateState::Pending(item) | GateState::Failed(item) => Some(item),
            GateState::Idle | GateState::Retrying(_) => None,
        }
    }

    /// What a bus gives while its request waits for an effect or send level: a
    /// failed request's error stands (restored if `out` was bottom); else
    /// bottom, since nothing controls whatever `out` last held.
    pub(crate) fn waiting<'a>(
        &self,
        out: &'a mut TagValue,
        last_err: Option<&Value>,
        all_tag: Tag,
    ) -> &'a TagValue {
        if self.is_failed() {
            if out.tag().is_bottom()
                && let Some(err_v) = last_err
            {
                return out.set(TagValue::tagged(err_v.clone(), all_tag.firing()));
            }
            out.ride()
        } else {
            out.set_bottom_as(all_tag)
        }
    }

    pub(crate) fn should_try(&self, out_is_bottom: bool, input_changed: bool) -> bool {
        match self.state {
            GateState::Pending(_) => true,
            GateState::Failed(_) => out_is_bottom || input_changed,
            GateState::Idle | GateState::Retrying(_) => false,
        }
    }
}

/// Join production tags across all arguments of a builtin call.
pub(crate) fn join_tags(tags: &[Tag]) -> Tag {
    tags.iter().copied().fold(Tag::IDENTITY, Tag::join)
}

/// Retain the first `AudioError` across a batch of independent parameter updates.
pub(crate) fn first_err(acc: &mut Option<AudioError>, res: Result<(), AudioError>) {
    if let Err(e) = res
        && acc.is_none()
    {
        *acc = Some(e);
    }
}

/// Collects active errors across a live bus, clock, or player: keeps `prev` if
/// it is still active so unrelated updates never oscillate between two standing
/// errors, otherwise yields the first active error.
pub(crate) struct StandingErr<'a> {
    prev: &'a Value,
    first: Option<Value>,
    kept_prev: bool,
}

impl<'a> StandingErr<'a> {
    pub(crate) fn new(prev: &'a Value) -> Self {
        Self { prev, first: None, kept_prev: false }
    }

    pub(crate) fn push(&mut self, e: AudioError) {
        let v = e.into_error();
        if v == *self.prev {
            self.kept_prev = true;
        }
        if self.first.is_none() {
            self.first = Some(v);
        }
    }

    pub(crate) fn push_res<T>(&mut self, r: Result<T, AudioError>) {
        if let Err(e) = r {
            self.push(e);
        }
    }

    pub(crate) fn finish(self) -> Option<Value> {
        if self.kept_prev { Some(self.prev.clone()) } else { self.first }
    }
}

/// Convert a duration to the nearest frame index within `0..=max_frames`.
pub(crate) fn duration_to_frame(
    d: Duration,
    sample_rate: u32,
    max_frames: usize,
    label: &'static str,
) -> Result<usize, AudioError> {
    let f = (d.as_secs_f64() * sample_rate as f64).round();
    if !f.is_finite() || f < 0.0 || f > max_frames as f64 {
        return Err(AudioError::msg(format_compact!("{label} exceeds sound duration")));
    }
    Ok(f as usize)
}

#[derive(Debug, Clone, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum AudioError {
    AudioError(ArcStr),
}

impl AudioError {
    pub(crate) fn msg(s: impl AsRef<str>) -> Self {
        Self::AudioError(ArcStr::from(s.as_ref()))
    }

    pub(crate) fn static_msg(s: ArcStr) -> Self {
        Self::AudioError(s)
    }

    pub(crate) fn into_error(self) -> Value {
        Value::Error(Value::from(self).into())
    }
}

pub(crate) fn validate_db(db: f64) -> Result<Decibels, AudioError> {
    if !db.is_finite() || db > MAX_DB {
        return Err(AudioError::msg(format_compact!(
            "volume (dB) must be finite and <= {MAX_DB} dB"
        )));
    }
    if db == 0.0 {
        return Ok(Decibels::IDENTITY);
    }
    if db <= Decibels::SILENCE.0 as f64 {
        return Ok(Decibels::SILENCE);
    }
    Ok(Decibels(db as f32))
}

pub(crate) fn validate_mix(mix: f64) -> Result<Mix, AudioError> {
    if !mix.is_finite() || !(0.0..=1.0).contains(&mix) {
        return Err(AudioError::static_msg(literal!(
            "mix must be a finite number in [0.0, 1.0]"
        )));
    }
    Ok(Mix(mix as f32))
}

pub(crate) fn validate_unit(name: &'static str, v: f64) -> Result<f64, AudioError> {
    if !v.is_finite() || !(0.0..=1.0).contains(&v) {
        return Err(AudioError::msg(format_compact!(
            "{name} must be a finite number in [0.0, 1.0]"
        )));
    }
    Ok(v)
}

pub(crate) fn validate_positive(name: &'static str, v: f64) -> Result<f64, AudioError> {
    if !v.is_finite() || v <= 0.0 || !(v as f32).is_finite() {
        return Err(AudioError::msg(format_compact!(
            "{name} must be a finite number > 0.0"
        )));
    }
    Ok(v)
}

pub(crate) fn validate_rate(rate: f64) -> Result<PlaybackRate, AudioError> {
    if !rate.is_finite() || rate <= 0.0 || rate > MAX_RATE {
        return Err(AudioError::msg(format_compact!(
            "rate must be a finite number in (0.0, {MAX_RATE}]"
        )));
    }
    Ok(PlaybackRate(rate))
}

pub(crate) fn validate_pan(pan: f64) -> Result<Panning, AudioError> {
    if !pan.is_finite() {
        return Err(AudioError::static_msg(literal!("pan must be a finite number")));
    }
    Ok(Panning(pan.clamp(-1.0, 1.0) as f32))
}

pub(crate) fn make_tween(fade: Duration) -> Tween {
    Tween { start_time: StartTime::Immediate, duration: fade, easing: Easing::Linear }
}

pub(crate) const ZERO_TWEEN: Tween = Tween {
    start_time: StartTime::Immediate,
    duration: Duration::ZERO,
    easing: Easing::Linear,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BackendSpec {
    Default,
    Mock(u32),
}

impl BackendSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let (tag, args) = rep::variant(v)?;
        match (tag.as_str(), args) {
            ("Default", []) => Some(Self::Default),
            ("Mock", [Value::U32(sr)]) => Some(Self::Mock(*sr)),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum ClockSpeedSpec {
    Bpm(f64),
    Hz(f64),
    Period(Duration),
}

impl ClockSpeedSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let (tag, args) = rep::variant(v)?;
        match (tag.as_str(), args) {
            ("Bpm", [Value::F64(bpm)]) => Some(Self::Bpm(*bpm)),
            ("Hz", [Value::F64(hz)]) => Some(Self::Hz(*hz)),
            ("Period", [Value::Duration(d)]) => Some(Self::Period(**d)),
            _ => None,
        }
    }

    pub(crate) fn validate(self) -> Result<ClockSpeed, AudioError> {
        let speed = match self {
            Self::Bpm(bpm) => {
                if !bpm.is_finite() || bpm <= 0.0 {
                    return Err(AudioError::static_msg(literal!(
                        "clock bpm must be a finite number > 0.0"
                    )));
                }
                ClockSpeed::TicksPerMinute(bpm)
            }
            Self::Hz(hz) => {
                if !hz.is_finite() || hz <= 0.0 {
                    return Err(AudioError::static_msg(literal!(
                        "clock hz must be a finite number > 0.0"
                    )));
                }
                ClockSpeed::TicksPerSecond(hz)
            }
            Self::Period(d) => {
                if d.is_zero() {
                    return Err(AudioError::static_msg(literal!(
                        "clock period must be > 0"
                    )));
                }
                ClockSpeed::SecondsPerTick(d.as_secs_f64())
            }
        };
        let hz = speed.as_ticks_per_second();
        if !hz.is_finite() || hz <= 0.0 || hz > MAX_CLOCK_HZ {
            return Err(AudioError::msg(format_compact!(
                "clock speed exceeds maximum ({MAX_CLOCK_HZ} Hz)"
            )));
        }
        Ok(speed)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ClockStateSpec {
    Stopped,
    Running,
    Paused,
}

impl ClockStateSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let (tag, args) = rep::variant(v)?;
        match (tag.as_str(), args) {
            ("Stopped", []) => Some(Self::Stopped),
            ("Running", []) => Some(Self::Running),
            ("Paused", []) => Some(Self::Paused),
            _ => None,
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum StartTimeSpec {
    Immediate,
    Delayed(Duration),
    At { clock: ClockValue, ticks: u64, fraction: f64 },
    After { clock: ClockValue, ticks: f64 },
    NextBeat { clock: ClockValue, every: u64 },
}

impl StartTimeSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let (tag, args) = rep::variant(v)?;
        match (tag.as_str(), args) {
            ("Immediate", []) => Some(Self::Immediate),
            ("Delayed", [Value::Duration(d)]) => Some(Self::Delayed(**d)),
            ("At", [rec]) => {
                let fields = rep::struct_fields(rec)?;
                let clock = match rep::field_named(fields, "clock")?.1 {
                    Value::Abstract(a) => a.downcast_ref::<ClockValue>()?.clone(),
                    _ => return None,
                };
                let ticks = match rep::field_named(fields, "ticks")?.1 {
                    Value::U64(t) => *t,
                    _ => return None,
                };
                let fraction = match rep::field_named(fields, "fraction")?.1 {
                    Value::F64(f) => *f,
                    _ => return None,
                };
                Some(Self::At { clock, ticks, fraction })
            }
            ("After", [rec]) => {
                let fields = rep::struct_fields(rec)?;
                let clock = match rep::field_named(fields, "clock")?.1 {
                    Value::Abstract(a) => a.downcast_ref::<ClockValue>()?.clone(),
                    _ => return None,
                };
                let ticks = match rep::field_named(fields, "ticks")?.1 {
                    Value::F64(t) => *t,
                    _ => return None,
                };
                Some(Self::After { clock, ticks })
            }
            ("NextBeat", [rec]) => {
                let fields = rep::struct_fields(rec)?;
                let clock = match rep::field_named(fields, "clock")?.1 {
                    Value::Abstract(a) => a.downcast_ref::<ClockValue>()?.clone(),
                    _ => return None,
                };
                let every = match rep::field_named(fields, "every")?.1 {
                    Value::U64(e) => *e,
                    _ => return None,
                };
                Some(Self::NextBeat { clock, every })
            }
            _ => None,
        }
    }

    pub(crate) fn is_immediate(&self) -> bool {
        matches!(self, Self::Immediate)
    }

    pub(crate) fn resolve(
        &self,
        engine: &Arc<EngineInner>,
    ) -> Result<StartTime, AudioError> {
        match self {
            Self::Immediate => Ok(StartTime::Immediate),
            Self::Delayed(d) => Ok(StartTime::Delayed(*d)),
            Self::At { clock, ticks, fraction } => {
                if !clock.same_engine(engine) {
                    return Err(AudioError::static_msg(literal!(
                        "clock belongs to a different engine"
                    )));
                }
                if !fraction.is_finite() || !(0.0..1.0).contains(fraction) {
                    return Err(AudioError::static_msg(literal!(
                        "clock time fraction must be in [0.0, 1.0)"
                    )));
                }
                Ok(StartTime::ClockTime(ClockTime {
                    clock: clock.id(),
                    ticks: *ticks,
                    fraction: *fraction,
                }))
            }
            Self::After { clock, ticks } => {
                if !clock.same_engine(engine) {
                    return Err(AudioError::static_msg(literal!(
                        "clock belongs to a different engine"
                    )));
                }
                if !ticks.is_finite() || *ticks < 0.0 {
                    return Err(AudioError::static_msg(literal!(
                        "clock offset ticks must be finite and >= 0.0"
                    )));
                }
                let cur = clock.time();
                let next = cur + *ticks;
                Ok(StartTime::ClockTime(next))
            }
            Self::NextBeat { clock, every } => {
                if !clock.same_engine(engine) {
                    return Err(AudioError::static_msg(literal!(
                        "clock belongs to a different engine"
                    )));
                }
                if *every == 0 {
                    return Err(AudioError::static_msg(literal!(
                        "next beat interval must be >= 1"
                    )));
                }
                let cur = clock.time();
                let ticking = clock.ticking();
                let target_ticks = if !ticking && cur.ticks == 0 && cur.fraction == 0.0 {
                    0
                } else {
                    cur.ticks
                        .checked_div(*every)
                        .and_then(|q| q.checked_add(1))
                        .and_then(|q| q.checked_mul(*every))
                        .ok_or_else(|| {
                            AudioError::static_msg(literal!("next beat tick overflow"))
                        })?
                };
                Ok(StartTime::ClockTime(ClockTime {
                    clock: clock.id(),
                    ticks: target_ticks,
                    fraction: 0.0,
                }))
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum EasingSpec {
    Linear,
    InPowi(i32),
    OutPowi(i32),
    InOutPowi(i32),
    InPowf(f64),
    OutPowf(f64),
    InOutPowf(f64),
}

impl EasingSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let (tag, args) = rep::variant(v)?;
        match (tag.as_str(), args) {
            ("Linear", []) => Some(Self::Linear),
            ("InPowi", [Value::I32(p)]) => Some(Self::InPowi(*p)),
            ("OutPowi", [Value::I32(p)]) => Some(Self::OutPowi(*p)),
            ("InOutPowi", [Value::I32(p)]) => Some(Self::InOutPowi(*p)),
            ("InPowf", [Value::F64(p)]) => Some(Self::InPowf(*p)),
            ("OutPowf", [Value::F64(p)]) => Some(Self::OutPowf(*p)),
            ("InOutPowf", [Value::F64(p)]) => Some(Self::InOutPowf(*p)),
            _ => None,
        }
    }

    pub(crate) fn validate(self) -> Result<Easing, AudioError> {
        match self {
            Self::Linear => Ok(Easing::Linear),
            Self::InPowi(p) if p >= 0 => Ok(Easing::InPowi(p)),
            Self::OutPowi(p) if p >= 0 => Ok(Easing::OutPowi(p)),
            Self::InOutPowi(p) if p >= 0 => Ok(Easing::InOutPowi(p)),
            Self::InPowi(_) | Self::OutPowi(_) | Self::InOutPowi(_) => {
                Err(AudioError::static_msg(literal!("easing power must be >= 0")))
            }
            Self::InPowf(p) if p.is_finite() && p >= 0.0 => Ok(Easing::InPowf(p)),
            Self::OutPowf(p) if p.is_finite() && p >= 0.0 => Ok(Easing::OutPowf(p)),
            Self::InOutPowf(p) if p.is_finite() && p >= 0.0 => Ok(Easing::InOutPowf(p)),
            Self::InPowf(_) | Self::OutPowf(_) | Self::InOutPowf(_) => {
                Err(AudioError::static_msg(literal!(
                    "easing power must be finite and >= 0.0"
                )))
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum TweenSpec {
    Duration(Duration),
    Full { start_time: StartTimeSpec, duration: Duration, easing: EasingSpec },
}

impl TweenSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        match v {
            Value::Duration(d) => Some(Self::Duration(**d)),
            _ => {
                let fields = rep::struct_fields(v)?;
                let duration = match rep::field_named(fields, "duration")?.1 {
                    Value::Duration(d) => **d,
                    _ => return None,
                };
                let easing =
                    EasingSpec::from_value(rep::field_named(fields, "easing")?.1)?;
                let start_time =
                    StartTimeSpec::from_value(rep::field_named(fields, "start_time")?.1)?;
                Some(Self::Full { start_time, duration, easing })
            }
        }
    }

    pub(crate) fn duration(&self) -> Duration {
        match self {
            Self::Duration(d) | Self::Full { duration: d, .. } => *d,
        }
    }

    pub(crate) fn is_zero_immediate(&self) -> bool {
        match self {
            Self::Duration(d) => d.is_zero(),
            Self::Full { start_time, duration, .. } => {
                start_time.is_immediate() && duration.is_zero()
            }
        }
    }

    pub(crate) fn resolve(&self, engine: &Arc<EngineInner>) -> Result<Tween, AudioError> {
        match self {
            Self::Duration(d) => Ok(make_tween(*d)),
            Self::Full { start_time, duration, easing } => Ok(Tween {
                start_time: start_time.resolve(engine)?,
                duration: *duration,
                easing: easing.validate()?,
            }),
        }
    }

    /// Validate a tween before its owning engine exists (for `audio::open`):
    /// easing must be valid and clock-scheduled start times cannot belong to
    /// an engine that has not yet been created.
    pub(crate) fn validate_without_engine(&self) -> Result<(), AudioError> {
        match self {
            Self::Duration(_) => Ok(()),
            Self::Full { start_time, easing, .. } => {
                easing.validate()?;
                match start_time {
                    StartTimeSpec::Immediate | StartTimeSpec::Delayed(_) => Ok(()),
                    StartTimeSpec::At { .. }
                    | StartTimeSpec::After { .. }
                    | StartTimeSpec::NextBeat { .. } => Err(AudioError::static_msg(
                        literal!("clock belongs to a different engine"),
                    )),
                }
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum LoopSpec {
    #[default]
    Off,
    All,
    Region {
        start: Duration,
        end: Option<Duration>,
    },
}

impl LoopSpec {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        match v {
            Value::Bool(false) => Some(Self::Off),
            Value::Bool(true) => Some(Self::All),
            _ => {
                let fields = rep::struct_fields(v)?;
                let start = match rep::field_named(fields, "start")?.1 {
                    Value::Duration(d) => **d,
                    _ => return None,
                };
                let end = match rep::field_named(fields, "end")?.1 {
                    Value::Null => None,
                    Value::Duration(d) => Some(**d),
                    _ => return None,
                };
                Some(Self::Region { start, end })
            }
        }
    }

    /// Resolve against a sound's sample rate and frame count, guaranteeing
    /// `loop_start < loop_end <= num_frames` so Kira's transport cannot loop
    /// over a zero-length region.
    pub(crate) fn resolve(
        self,
        sample_rate: u32,
        num_frames: usize,
    ) -> Result<Option<Region>, AudioError> {
        match self {
            Self::Off => Ok(None),
            Self::All => {
                if num_frames == 0 {
                    return Err(AudioError::static_msg(literal!(
                        "cannot loop an empty sound"
                    )));
                }
                Ok(Some(Region {
                    start: PlaybackPosition::Samples(0),
                    end: EndPosition::EndOfAudio,
                }))
            }
            Self::Region { start, end } => {
                if num_frames == 0 {
                    return Err(AudioError::static_msg(literal!(
                        "cannot loop an empty sound"
                    )));
                }
                let s = duration_to_frame(start, sample_rate, num_frames, "loop start")?;
                let e = match end {
                    None => num_frames,
                    Some(d) => duration_to_frame(d, sample_rate, num_frames, "loop end")?,
                };
                if s >= e {
                    return Err(AudioError::static_msg(literal!(
                        "loop region must have start < end"
                    )));
                }
                Ok(Some(Region {
                    start: PlaybackPosition::Samples(s),
                    end: EndPosition::Custom(PlaybackPosition::Samples(e)),
                }))
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum SourceSpec {
    Static(SoundValue),
    File(ArcStr),
    Bytes(Bytes),
}

impl SourceSpec {
    /// Returns `Some(None)` for `null`, `Some(Some(spec))` for a valid `Source`,
    /// or `None` if the value does not match `[Source, null]`.
    pub(crate) fn from_value(v: &Value) -> Option<Option<Self>> {
        match v {
            Value::Null => Some(None),
            Value::Abstract(a) => {
                let sound = a.downcast_ref::<SoundValue>()?.clone();
                Some(Some(Self::Static(sound)))
            }
            _ => {
                let (tag, args) = rep::variant(v)?;
                match (tag.as_str(), args) {
                    ("File", [Value::String(s)]) => Some(Some(Self::File(s.clone()))),
                    ("Bytes", [Value::Bytes(b)]) => {
                        Some(Some(Self::Bytes((**b).clone())))
                    }
                    _ => None,
                }
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum StateVal {
    Playing,
    Pausing,
    Paused,
    WaitingToResume,
    Resuming,
    Stopping,
    Stopped,
}

impl From<PlaybackState> for StateVal {
    fn from(s: PlaybackState) -> Self {
        match s {
            PlaybackState::Playing => Self::Playing,
            PlaybackState::Pausing => Self::Pausing,
            PlaybackState::Paused => Self::Paused,
            PlaybackState::WaitingToResume => Self::WaitingToResume,
            PlaybackState::Resuming => Self::Resuming,
            PlaybackState::Stopping => Self::Stopping,
            PlaybackState::Stopped => Self::Stopped,
        }
    }
}

#[derive(Debug, Clone, Copy, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct StatusVal {
    pub(crate) duration: Option<Duration>,
    pub(crate) position: Duration,
    pub(crate) state: StateVal,
}

impl StatusVal {
    pub(crate) fn stopped() -> Self {
        Self { duration: None, position: Duration::ZERO, state: StateVal::Stopped }
    }
}

#[derive(Debug, Clone, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct ClockTimeVal {
    pub(crate) clock: ClockValue,
    pub(crate) fraction: f64,
    pub(crate) ticks: u64,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct OfflineBackendSettings {
    pub(crate) sample_rate: u32,
}

impl Default for OfflineBackendSettings {
    fn default() -> Self {
        Self { sample_rate: 44100 }
    }
}

/// Offline Kira backend that renders arbitrary frame counts on demand for
/// headless tests and offline mixing via `audio::mock_render`.
pub(crate) struct OfflineBackend {
    renderer: Option<Renderer>,
}

impl Backend for OfflineBackend {
    type Settings = OfflineBackendSettings;
    type Error = std::convert::Infallible;

    fn setup(
        settings: Self::Settings,
        _internal_buffer_size: usize,
    ) -> Result<(Self, u32), Self::Error> {
        Ok((Self { renderer: None }, settings.sample_rate))
    }

    fn start(&mut self, renderer: Renderer) -> Result<(), Self::Error> {
        self.renderer = Some(renderer);
        Ok(())
    }
}

impl OfflineBackend {
    pub(crate) fn render(
        &mut self,
        frames: usize,
        out: &mut Vec<f32>,
        mut after_chunk: impl FnMut(),
    ) {
        out.clear();
        out.resize(frames * 2, 0.0);
        let Some(renderer) = self.renderer.as_mut() else {
            return;
        };
        if frames == 0 {
            renderer.on_start_processing();
            after_chunk();
            return;
        }
        const CHUNK: usize = 128;
        let mut offset = 0;
        while offset < frames {
            let n = (frames - offset).min(CHUNK);
            renderer.on_start_processing();
            after_chunk();
            renderer.process(&mut out[offset * 2..(offset + n) * 2], 2);
            offset += n;
        }
        // Flush updated clock atomics so `clock.time()` reflects rendered frames.
        renderer.on_start_processing();
        after_chunk();
    }
}

pub(crate) enum Manager {
    Cpal(AudioManager<CpalBackend>),
    Mock(AudioManager<OfflineBackend>),
}

impl Manager {
    fn set_main_volume(&mut self, db: Decibels, tween: Tween) {
        match self {
            Self::Cpal(m) => m.main_track().set_volume(db, tween),
            Self::Mock(m) => m.main_track().set_volume(db, tween),
        }
    }

    fn add_send_track(
        &mut self,
        builder: SendTrackBuilder,
    ) -> Result<SendTrackHandle, AudioError> {
        let res = match self {
            Self::Cpal(m) => m.add_send_track(builder),
            Self::Mock(m) => m.add_send_track(builder),
        };
        res.map_err(|e| AudioError::msg(format_compact!("add send track: {e}")))
    }

    fn add_clock(&mut self, speed: ClockSpeed) -> Result<ClockHandle, AudioError> {
        let res = match self {
            Self::Cpal(m) => m.add_clock(speed),
            Self::Mock(m) => m.add_clock(speed),
        };
        res.map_err(|e| AudioError::msg(format_compact!("add clock: {e}")))
    }
}

fn default_capacities() -> Capacities {
    Capacities {
        sub_track_capacity: 128,
        send_track_capacity: 64,
        clock_capacity: 32,
        ..Default::default()
    }
}

#[derive(Clone)]
pub(crate) enum PauseTarget {
    Master,
    Track(Arc<TrackInner>),
    Voice(Arc<Mutex<crate::playback::ActiveVoice>>),
}

impl PauseTarget {
    /// Re-send `pause(tween)` while Kira still reports a playing/resuming state
    /// (`UPSTREAM.md`: Kira 0.12.6 `pause`-before-`resume` command-slot bug).
    /// Returns `true` while pause is still pending, `false` once `Paused`/`Stopped`
    /// or `cancel` is set.
    fn reconcile(
        &self,
        master: &Mutex<TrackHandle>,
        tween: Tween,
        cancel: Option<&AtomicBool>,
    ) -> bool {
        match self {
            Self::Master => reconcile_track(master, tween, cancel),
            Self::Track(tr) => reconcile_track(&tr.handle, tween, cancel),
            Self::Voice(voice) => {
                let mut v = voice.lock();
                if cancel.is_some_and(|c| c.load(Ordering::Acquire)) {
                    return false;
                }
                match v.state() {
                    PlaybackState::Paused
                    | PlaybackState::Stopped
                    | PlaybackState::Stopping => false,
                    PlaybackState::Pausing => true,
                    PlaybackState::Playing
                    | PlaybackState::Resuming
                    | PlaybackState::WaitingToResume => {
                        v.pause(tween);
                        true
                    }
                }
            }
        }
    }
}

fn reconcile_track(
    handle: &Mutex<TrackHandle>,
    tween: Tween,
    cancel: Option<&AtomicBool>,
) -> bool {
    let mut h = handle.lock();
    if cancel.is_some_and(|c| c.load(Ordering::Acquire)) {
        return false;
    }
    match h.state() {
        TrackPlaybackState::Paused => false,
        TrackPlaybackState::Pausing => true,
        TrackPlaybackState::Playing
        | TrackPlaybackState::Resuming
        | TrackPlaybackState::WaitingToResume => {
            h.pause(tween);
            true
        }
    }
}

/// Keeps a paused track or voice reconciled against Kira 0.12.6's
/// `pause`-before-`resume` command-slot ordering (`UPSTREAM.md`), on both
/// offline `Mock` and real-time `Cpal` engines (including across sleep).
#[derive(Debug, Default)]
pub(crate) struct PauseGuard {
    mock_watch: Option<(Arc<EngineInner>, u64)>,
    cpal_cancel: Option<Arc<AtomicBool>>,
}

impl PauseGuard {
    pub(crate) fn arm(
        &mut self,
        engine: &Arc<EngineInner>,
        target: PauseTarget,
        tween: Tween,
    ) {
        self.cancel();
        if engine.is_mock {
            let id = engine.register_pause_watch(target, tween);
            self.mock_watch = Some((engine.clone(), id));
        } else {
            let cancel = Arc::new(AtomicBool::new(false));
            self.cpal_cancel = Some(cancel.clone());
            let engine = engine.clone();
            tokio::spawn(async move {
                let step = Duration::from_millis(20);
                for _ in 0..500 {
                    tokio::time::sleep(step).await;
                    if cancel.load(Ordering::Acquire) {
                        return;
                    }
                    if !target.reconcile(&engine.master, tween, Some(&cancel)) {
                        return;
                    }
                }
            });
        }
    }

    pub(crate) fn cancel(&mut self) {
        if let Some((eng, id)) = self.mock_watch.take() {
            eng.cancel_pause_watch(id);
        }
        if let Some(flag) = self.cpal_cancel.take() {
            flag.store(true, Ordering::Release);
        }
    }
}

impl Drop for PauseGuard {
    fn drop(&mut self) {
        self.cancel();
    }
}

struct PauseWatchEntry {
    id: u64,
    target: PauseTarget,
    tween: Tween,
}

impl PauseWatchEntry {
    fn reconcile(&self, master: &Mutex<TrackHandle>) -> bool {
        self.target.reconcile(master, self.tween, None)
    }
}

/// Shared state behind an `audio::Engine`.
/// Field order drops `master` before `manager` (whose cpal stream drops on a
/// blocking thread via `Reaped`).
/// `Engine.#volume` and `Engine.#effects` live on Kira's `MainTrack` (covering
/// both dry sub-tracks and send returns); `master` is an internal unity sub-track
/// that implements `Engine.#paused`.
pub(crate) struct EngineInner {
    pub(crate) master: Mutex<TrackHandle>,
    pub(crate) manager: Reaped<Mutex<Manager>>,
    pub(crate) is_mock: bool,
    pub(crate) sample_rate: Option<u32>,
    pub(crate) mock_listeners: Mutex<Vec<BindId>>,
    pause_watches: Mutex<Vec<PauseWatchEntry>>,
    next_pause_id: AtomicU64,
}

impl fmt::Debug for EngineInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("EngineInner")
            .field("is_mock", &self.is_mock)
            .field("sample_rate", &self.sample_rate)
            .finish()
    }
}

impl EngineInner {
    pub(crate) fn open_cpal(
        main_track_builder: MainTrackBuilder,
        paused: bool,
    ) -> Result<EngineValue, AudioError> {
        let settings = AudioManagerSettings {
            capacities: default_capacities(),
            main_track_builder,
            ..Default::default()
        };
        let mut mgr = AudioManager::<CpalBackend>::new(settings)
            .map_err(|e| AudioError::msg(format_compact!("open audio device: {e}")))?;
        let mut master = mgr
            .add_sub_track(
                TrackBuilder::new()
                    .volume(Decibels::IDENTITY)
                    .sound_capacity(256)
                    .sub_track_capacity(128),
            )
            .map_err(|e| AudioError::msg(format_compact!("create master track: {e}")))?;
        if paused {
            master.pause(ZERO_TWEEN);
        }
        Ok(EngineValue {
            inner: Arc::new(Self {
                master: Mutex::new(master),
                manager: Reaped::new(Mutex::new(Manager::Cpal(mgr))),
                is_mock: false,
                sample_rate: None,
                mock_listeners: Mutex::new(Vec::new()),
                pause_watches: Mutex::new(Vec::new()),
                next_pause_id: AtomicU64::new(1),
            }),
        })
    }

    pub(crate) fn open_mock(
        sample_rate: u32,
        main_track_builder: MainTrackBuilder,
        paused: bool,
    ) -> Result<EngineValue, AudioError> {
        if sample_rate == 0 {
            return Err(AudioError::static_msg(literal!("mock sample_rate must be > 0")));
        }
        let settings = AudioManagerSettings {
            capacities: default_capacities(),
            main_track_builder,
            backend_settings: OfflineBackendSettings { sample_rate },
            ..Default::default()
        };
        let mut mgr = AudioManager::<OfflineBackend>::new(settings)
            .map_err(|e| AudioError::msg(format_compact!("open mock backend: {e}")))?;
        let mut master = mgr
            .add_sub_track(
                TrackBuilder::new()
                    .volume(Decibels::IDENTITY)
                    .sound_capacity(256)
                    .sub_track_capacity(128),
            )
            .map_err(|e| AudioError::msg(format_compact!("create master track: {e}")))?;
        if paused {
            master.pause(ZERO_TWEEN);
        }
        Ok(EngineValue {
            inner: Arc::new(Self {
                master: Mutex::new(master),
                manager: Reaped::new(Mutex::new(Manager::Mock(mgr))),
                is_mock: true,
                sample_rate: Some(sample_rate),
                mock_listeners: Mutex::new(Vec::new()),
                pause_watches: Mutex::new(Vec::new()),
                next_pause_id: AtomicU64::new(1),
            }),
        })
    }

    /// Register a pause target to reconcile against Kira's `pause`-before-`resume`
    /// command-slot bug (`UPSTREAM.md`). Returns its watch id for cancellation.
    pub(crate) fn register_pause_watch(&self, target: PauseTarget, tween: Tween) -> u64 {
        let id = self.next_pause_id.fetch_add(1, Ordering::Relaxed);
        self.pause_watches.lock().push(PauseWatchEntry { id, target, tween });
        id
    }

    pub(crate) fn cancel_pause_watch(&self, id: u64) {
        self.pause_watches.lock().retain(|w| w.id != id);
    }

    /// Reconcile all registered pause watches (called after offline `mock_render`).
    pub(crate) fn reconcile_pauses(&self) {
        let mut watches = self.pause_watches.lock();
        watches.retain(|w| w.reconcile(&self.master));
    }

    pub(crate) fn set_main_volume(&self, db: Decibels, tween: Tween) {
        self.manager.lock().set_main_volume(db, tween);
    }

    pub(crate) fn add_send_track(
        &self,
        builder: SendTrackBuilder,
    ) -> Result<SendTrackHandle, AudioError> {
        self.manager.lock().add_send_track(builder)
    }

    pub(crate) fn add_clock(&self, speed: ClockSpeed) -> Result<ClockHandle, AudioError> {
        self.manager.lock().add_clock(speed)
    }

    pub(crate) fn register_mock_listener(&self, id: BindId) {
        if self.is_mock {
            let mut list = self.mock_listeners.lock();
            if !list.contains(&id) {
                list.push(id);
            }
        }
    }

    pub(crate) fn unregister_mock_listener(&self, id: BindId) {
        if self.is_mock {
            self.mock_listeners.lock().retain(|&x| x != id);
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) struct EngineValue {
    pub(crate) inner: Arc<EngineInner>,
}

graphix_package_core::impl_abstract_arc!(
    EngineValue,
    static ENGINE_WRAPPER = "audio::Engine"
);

pub(crate) struct TrackInner {
    pub(crate) handle: Mutex<TrackHandle>,
    /// Keeps the owning engine alive for as long as this sub-track exists.
    pub(crate) engine: Arc<EngineInner>,
}

impl fmt::Debug for TrackInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TrackInner").finish()
    }
}

#[derive(Debug, Clone)]
pub(crate) struct TrackValue {
    pub(crate) inner: Arc<TrackInner>,
}

graphix_package_core::impl_abstract_arc!(
    TrackValue,
    static TRACK_WRAPPER = "audio::Track"
);

pub(crate) struct SendInner {
    pub(crate) id: SendTrackId,
    pub(crate) handle: Mutex<SendTrackHandle>,
    /// Keeps the owning engine alive for as long as this send track exists.
    pub(crate) engine: Arc<EngineInner>,
}

impl fmt::Debug for SendInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SendInner").finish()
    }
}

#[derive(Debug, Clone)]
pub(crate) struct SendValue {
    pub(crate) inner: Arc<SendInner>,
}

impl SendValue {
    pub(crate) fn id(&self) -> SendTrackId {
        self.inner.id
    }

    pub(crate) fn same_engine(&self, engine: &Arc<EngineInner>) -> bool {
        Arc::ptr_eq(&self.inner.engine, engine)
    }
}

graphix_package_core::impl_abstract_arc!(
    SendValue,
    static SEND_WRAPPER = "audio::Send"
);

pub(crate) struct ClockInner {
    pub(crate) id: ClockId,
    pub(crate) handle: Mutex<ClockHandle>,
    /// Keeps the owning engine alive for as long as this clock exists.
    pub(crate) engine: Arc<EngineInner>,
}

impl fmt::Debug for ClockInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("ClockInner").finish()
    }
}

#[derive(Debug, Clone)]
pub(crate) struct ClockValue {
    pub(crate) inner: Arc<ClockInner>,
}

impl ClockValue {
    pub(crate) fn id(&self) -> ClockId {
        self.inner.id
    }

    pub(crate) fn time(&self) -> ClockTime {
        self.inner.handle.lock().time()
    }

    pub(crate) fn ticking(&self) -> bool {
        self.inner.handle.lock().ticking()
    }

    pub(crate) fn same_engine(&self, engine: &Arc<EngineInner>) -> bool {
        Arc::ptr_eq(&self.inner.engine, engine)
    }

    pub(crate) fn time_val(&self) -> ClockTimeVal {
        let t = self.time();
        ClockTimeVal { clock: self.clone(), fraction: t.fraction, ticks: t.ticks }
    }
}

graphix_package_core::impl_abstract_arc!(
    ClockValue,
    static CLOCK_WRAPPER = "audio::Clock"
);

#[derive(Debug, Clone)]
pub(crate) struct SoundValue {
    pub(crate) inner: Arc<StaticSoundData>,
}

graphix_package_core::impl_abstract_arc!(
    SoundValue,
    static SOUND_WRAPPER = "audio::Sound"
);

#[derive(Debug, Clone)]
pub(crate) enum OutputTarget {
    Engine(EngineValue),
    Track(TrackValue),
}

impl OutputTarget {
    pub(crate) fn from_value(v: &Value) -> Option<Self> {
        let Value::Abstract(a) = v else { return None };
        if let Some(eng) = a.downcast_ref::<EngineValue>() {
            return Some(Self::Engine(eng.clone()));
        }
        if let Some(tr) = a.downcast_ref::<TrackValue>() {
            return Some(Self::Track(tr.clone()));
        }
        None
    }

    pub(crate) fn engine(&self) -> &Arc<EngineInner> {
        match self {
            Self::Engine(e) => &e.inner,
            Self::Track(t) => &t.inner.engine,
        }
    }

    pub(crate) fn is_mock(&self) -> bool {
        self.engine().is_mock
    }

    pub(crate) fn same_as(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Engine(a), Self::Engine(b)) => a == b,
            (Self::Track(a), Self::Track(b)) => a == b,
            _ => false,
        }
    }

    pub(crate) fn add_sub_track(
        &self,
        builder: TrackBuilder,
    ) -> Result<TrackHandle, AudioError> {
        let res = match self {
            Self::Engine(e) => e.inner.master.lock().add_sub_track(builder),
            Self::Track(t) => t.inner.handle.lock().add_sub_track(builder),
        };
        res.map_err(|e| AudioError::msg(format_compact!("add track: {e}")))
    }

    pub(crate) fn play<D: SoundData>(&self, data: D) -> Result<D::Handle, AudioError>
    where
        D::Error: fmt::Debug,
    {
        let res = match self {
            Self::Engine(e) => e.inner.master.lock().play(data),
            Self::Track(t) => t.inner.handle.lock().play(data),
        };
        res.map_err(|e| match e {
            kira::PlaySoundError::SoundLimitReached => {
                AudioError::static_msg(literal!("play sound: sound limit reached"))
            }
            kira::PlaySoundError::IntoSoundError(e) => {
                AudioError::msg(format_compact!("play sound: {e:?}"))
            }
        })
    }
}
