use arcstr::{ArcStr, literal};
use bytes::Bytes;
use compact_str::format_compact;
use graphix_compiler::{BindId, rep};
use graphix_package_core::Reaped;
use kira::{
    AudioManager, AudioManagerSettings, Decibels, Easing, Panning, PlaybackRate,
    StartTime, Tween,
    backend::{Backend, Renderer, cpal::CpalBackend},
    sound::{
        EndPosition, PlaybackPosition, PlaybackState, Region, SoundData,
        static_sound::StaticSoundData,
    },
    track::{TrackBuilder, TrackHandle},
};
use netidx_derive::IntoValue;
use netidx_value::Value;
use parking_lot::Mutex;
use std::{fmt, time::Duration};
use triomphe::Arc;

#[derive(Debug, IntoValue)]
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

pub(crate) fn linear_to_db(gain: f64) -> Result<Decibels, AudioError> {
    if !gain.is_finite() || gain < 0.0 {
        return Err(AudioError::static_msg(literal!(
            "volume must be a finite number >= 0.0"
        )));
    }
    if gain == 0.0 {
        return Ok(Decibels::SILENCE);
    }
    if gain == 1.0 {
        return Ok(Decibels::IDENTITY);
    }
    let db = (20.0 * gain.log10()) as f32;
    Ok(Decibels(db.max(Decibels::SILENCE.0)))
}

pub(crate) fn validate_rate(rate: f64) -> Result<PlaybackRate, AudioError> {
    if !rate.is_finite() || rate <= 0.0 {
        return Err(AudioError::static_msg(literal!(
            "rate must be a finite number > 0.0"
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
                let start_f = start.as_secs_f64() * sample_rate as f64;
                if !start_f.is_finite() || start_f < 0.0 || start_f > num_frames as f64 {
                    return Err(AudioError::static_msg(literal!(
                        "loop start exceeds sound duration"
                    )));
                }
                let s = start_f as usize;
                let e = match end {
                    None => num_frames,
                    Some(d) => {
                        let end_f = d.as_secs_f64() * sample_rate as f64;
                        if !end_f.is_finite() || end_f < 0.0 || end_f > num_frames as f64
                        {
                            return Err(AudioError::static_msg(literal!(
                                "loop end exceeds sound duration"
                            )));
                        }
                        end_f as usize
                    }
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
    Resuming,
    Stopping,
    Stopped,
}

impl From<PlaybackState> for StateVal {
    fn from(s: PlaybackState) -> Self {
        match s {
            PlaybackState::Playing => Self::Playing,
            PlaybackState::Pausing => Self::Pausing,
            PlaybackState::Paused | PlaybackState::WaitingToResume => Self::Paused,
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
    pub(crate) fn render(&mut self, frames: usize, out: &mut Vec<f32>) {
        out.clear();
        out.resize(frames * 2, 0.0);
        let Some(renderer) = self.renderer.as_mut() else {
            return;
        };
        if frames == 0 {
            renderer.on_start_processing();
            return;
        }
        const CHUNK: usize = 128;
        let mut offset = 0;
        while offset < frames {
            let n = (frames - offset).min(CHUNK);
            renderer.on_start_processing();
            renderer.process(&mut out[offset * 2..(offset + n) * 2], 2);
            offset += n;
        }
    }
}

pub(crate) enum Manager {
    /// Held to keep the cpal output stream alive until drop.
    #[allow(dead_code)]
    Cpal(AudioManager<CpalBackend>),
    Mock(AudioManager<OfflineBackend>),
}

/// Shared state behind an `audio::Engine`.
/// Field order drops `master` before `manager` (whose cpal stream drops on a
/// blocking thread via `Reaped`).
pub(crate) struct EngineInner {
    pub(crate) master: Mutex<TrackHandle>,
    pub(crate) manager: Reaped<Mutex<Manager>>,
    pub(crate) is_mock: bool,
    pub(crate) mock_listeners: Mutex<Vec<BindId>>,
}

impl fmt::Debug for EngineInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("EngineInner").field("is_mock", &self.is_mock).finish()
    }
}

impl EngineInner {
    pub(crate) fn open_cpal(
        volume: Decibels,
        paused: bool,
    ) -> Result<EngineValue, AudioError> {
        let mut mgr = AudioManager::<CpalBackend>::new(AudioManagerSettings::default())
            .map_err(|e| {
            AudioError::msg(format_compact!("open audio device: {e}"))
        })?;
        let mut master = mgr
            .add_sub_track(
                TrackBuilder::new()
                    .volume(volume)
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
                mock_listeners: Mutex::new(Vec::new()),
            }),
        })
    }

    pub(crate) fn open_mock(
        sample_rate: u32,
        volume: Decibels,
        paused: bool,
    ) -> Result<EngineValue, AudioError> {
        if sample_rate == 0 {
            return Err(AudioError::static_msg(literal!("mock sample_rate must be > 0")));
        }
        let settings = AudioManagerSettings {
            backend_settings: OfflineBackendSettings { sample_rate },
            ..Default::default()
        };
        let mut mgr = AudioManager::<OfflineBackend>::new(settings)
            .map_err(|e| AudioError::msg(format_compact!("open mock backend: {e}")))?;
        let mut master = mgr
            .add_sub_track(
                TrackBuilder::new()
                    .volume(volume)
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
                mock_listeners: Mutex::new(Vec::new()),
            }),
        })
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
