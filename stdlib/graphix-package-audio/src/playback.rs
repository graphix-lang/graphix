use crate::types::{
    AudioError, LoopSpec, OutputTarget, PauseGuard, PauseTarget, SoundValue, SourceSpec,
    StartTimeSpec, StatusVal, TweenSpec, ZERO_TWEEN, duration_to_frame, join_tags,
    level_changed, make_tween, read_arg, validate_db, validate_pan, validate_rate,
};
use anyhow::Result;
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, CustomBuiltinType, ExecCtx, Node, Scope, Tag, TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    typ::FnType,
};
use graphix_package_core::RtVar;
use kira::{
    Decibels, Panning, PlaybackRate, StartTime, Tween,
    sound::{
        FromFileError, PlaybackPosition, PlaybackState, Region,
        static_sound::StaticSoundHandle,
        streaming::{StreamingSoundData, StreamingSoundHandle},
    },
};
use netidx_core::pack::PackError;
use netidx_value::Value;
use parking_lot::Mutex;
use std::{io::Cursor, time::Duration};
use triomphe::Arc;

/// Slow error-polling interval for live streaming voices (including looping ones)
/// so `StreamingSoundHandle::pop_error` is reported promptly.
const STREAM_ERROR_POLL_INTERVAL: Duration = Duration::from_secs(1);

#[derive(Debug)]
pub(crate) struct Play {
    pending: bool,
    out: TagValue,
}

impl Play {
    fn new() -> Self {
        Self { pending: false, out: TagValue::phantom() }
    }
}

impl BuiltIn for Play {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_play::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new()))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_play::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for Play {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.pending {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_play::index as a;
        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (rate_v, rate_tag) = read_arg(ctx, &mut from[a::rate]);
        let (pan_v, pan_tag) = read_arg(ctx, &mut from[a::pan]);
        let (start_v, start_tag) = read_arg(ctx, &mut from[a::start]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade_in]);
        let (when_v, when_tag) = read_arg(ctx, &mut from[a::when]);
        let (out_v, out_tag) = read_arg(ctx, &mut from[a::output]);
        let (sound_v, sound_tag) = read_arg(ctx, &mut from[a::sound]);

        let all_tag = join_tags(&[
            vol_tag, rate_tag, pan_tag, start_tag, fade_tag, when_tag, out_tag, sound_tag,
        ]);
        // CR claude for claude: [bug/high] A sound that fires while another argument is
        // still bottom is lost. The return here comes before `pending` is set, so
        // `audio::play(eng, sound)` with a sound that is ready before the engine, as
        // every `from_pcm` is with a real device, never plays. Before 68b719515 it
        // played when the engine came. `ClockTimeNode::update` has the same fault: it
        // clears `pending` at any bottom, and a trigger that fired before the clock
        // existed gives nothing. Fix: set `pending` before the return, in both, and
        // clear it only at a bottom sound or trigger. probe:
        // design/review-2027-01-01/repro/audio-27-play.gx, audio-27-clock-time.gx
        // (audio-27)
        if all_tag.is_bottom() {
            if sound_tag.is_bottom() {
                self.pending = false;
            }
            return self.out.set_bottom_as(all_tag);
        }

        if sound_tag.is_fired() {
            self.pending = true;
        }

        if !self.pending {
            return self.out.ride();
        }

        let (
            Some(Value::F64(vol)),
            Some(Value::F64(rate)),
            Some(Value::F64(pan)),
            Some(Value::Duration(start)),
            Some(fade_in),
            Some(when),
            Some(output),
            Some(Value::Abstract(sound_abs)),
        ) = (
            vol_v,
            rate_v,
            pan_v,
            start_v,
            fade_v.as_ref().and_then(TweenSpec::from_value),
            when_v.as_ref().and_then(StartTimeSpec::from_value),
            out_v.as_ref().and_then(OutputTarget::from_value),
            sound_v,
        )
        else {
            return self.out.ride();
        };

        let Some(sound) = sound_abs.downcast_ref::<SoundValue>() else {
            return self.out.ride();
        };

        self.pending = false;
        let tag = sound_tag.join(out_tag).or_fired();

        let res = (|| -> Result<(), AudioError> {
            let db = validate_db(vol)?;
            let rate = validate_rate(rate)?;
            let pan = validate_pan(pan)?;
            let sr = sound.inner.sample_rate;
            let num_frames = sound.inner.num_frames();
            let start_frame =
                duration_to_frame(*start, sr, num_frames, "start position")?;
            if start_frame >= num_frames {
                return Err(AudioError::static_msg(literal!(
                    "start position exceeds sound duration"
                )));
            }
            let start_time = when.resolve(output.engine())?;
            let mut data = (*sound.inner)
                .clone()
                .volume(db)
                .playback_rate(rate)
                .panning(pan)
                .start_time(start_time);
            if start_frame > 0 {
                data = data.start_position(PlaybackPosition::Samples(start_frame));
            }
            if !fade_in.is_zero_immediate() {
                data = data.fade_in_tween(fade_in.resolve(output.engine())?);
            }
            let _handle = output.play(data)?;
            Ok(())
        })();

        match res {
            Ok(()) => self.out.set(TagValue::tagged(Value::Null, tag)),
            Err(e) => self.out.set(TagValue::tagged(e.into_error(), tag)),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending = false;
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending = false;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) enum ActiveVoice {
    Static {
        handle: StaticSoundHandle,
        sample_rate: u32,
        num_frames: usize,
        duration: Duration,
    },
    Streaming {
        handle: StreamingSoundHandle<FromFileError>,
        sample_rate: u32,
        num_frames: usize,
        duration: Duration,
    },
}

impl ActiveVoice {
    pub(crate) fn state(&self) -> PlaybackState {
        match self {
            Self::Static { handle, .. } => handle.state(),
            Self::Streaming { handle, .. } => handle.state(),
        }
    }

    fn is_streaming(&self) -> bool {
        matches!(self, Self::Streaming { .. })
    }

    fn position(&self) -> Duration {
        let secs = match self {
            Self::Static { handle, .. } => handle.position(),
            Self::Streaming { handle, .. } => handle.position(),
        };
        if secs.is_finite() && secs > 0.0 {
            Duration::try_from_secs_f64(secs).unwrap_or(Duration::ZERO)
        } else {
            Duration::ZERO
        }
    }

    fn duration(&self) -> Duration {
        match self {
            Self::Static { duration, .. } | Self::Streaming { duration, .. } => *duration,
        }
    }

    fn sample_rate(&self) -> u32 {
        match self {
            Self::Static { sample_rate, .. } | Self::Streaming { sample_rate, .. } => {
                *sample_rate
            }
        }
    }

    fn num_frames(&self) -> usize {
        match self {
            Self::Static { num_frames, .. } | Self::Streaming { num_frames, .. } => {
                *num_frames
            }
        }
    }

    fn set_volume(&mut self, db: Decibels, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.set_volume(db, tween),
            Self::Streaming { handle, .. } => handle.set_volume(db, tween),
        }
    }

    fn set_playback_rate(&mut self, rate: PlaybackRate, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.set_playback_rate(rate, tween),
            Self::Streaming { handle, .. } => handle.set_playback_rate(rate, tween),
        }
    }

    fn set_panning(&mut self, pan: Panning, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.set_panning(pan, tween),
            Self::Streaming { handle, .. } => handle.set_panning(pan, tween),
        }
    }

    fn set_loop_region(&mut self, region: Option<Region>) {
        match self {
            Self::Static { handle, .. } => handle.set_loop_region(region),
            Self::Streaming { handle, .. } => handle.set_loop_region(region),
        }
    }

    pub(crate) fn pause(&mut self, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.pause(tween),
            Self::Streaming { handle, .. } => handle.pause(tween),
        }
    }

    fn resume_at(&mut self, start_time: StartTime, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.resume_at(start_time, tween),
            Self::Streaming { handle, .. } => handle.resume_at(start_time, tween),
        }
    }

    fn stop(&mut self, tween: Tween) {
        match self {
            Self::Static { handle, .. } => handle.stop(tween),
            Self::Streaming { handle, .. } => handle.stop(tween),
        }
    }

    fn seek_to(&mut self, pos: Duration) {
        let clamped = pos.min(self.duration()).as_secs_f64();
        match self {
            Self::Static { handle, .. } => handle.seek_to(clamped),
            Self::Streaming { handle, .. } => handle.seek_to(clamped),
        }
    }

    fn pop_error(&mut self) -> Option<AudioError> {
        match self {
            Self::Static { .. } => None,
            Self::Streaming { handle, .. } => handle
                .pop_error()
                .map(|e| AudioError::msg(format_compact!("stream decode error: {e}"))),
        }
    }

    fn status(&self) -> StatusVal {
        StatusVal {
            duration: Some(self.duration()),
            position: self.position(),
            state: self.state().into(),
        }
    }
}

struct DecodedStream {
    data: StreamingSoundData<FromFileError>,
    sample_rate: u32,
    num_frames: usize,
    duration: Duration,
    output: OutputTarget,
}

impl std::fmt::Debug for DecodedStream {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DecodedStream")
            .field("sample_rate", &self.sample_rate)
            .field("num_frames", &self.num_frames)
            .field("duration", &self.duration)
            .finish()
    }
}

#[derive(Debug)]
struct StreamOpenOutcome(Mutex<Option<Result<DecodedStream, AudioError>>>);

impl CustomBuiltinType for StreamOpenOutcome {}

fn validate_progress(progress: Option<Duration>) -> Result<(), AudioError> {
    if let Some(d) = progress
        && d.is_zero()
    {
        return Err(AudioError::static_msg(literal!("progress interval must be > 0")));
    }
    Ok(())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PendingPoll {
    /// Waiting for Kira's audio thread to reach a target playback state (or stop).
    State(PlaybackState),
    /// Waiting for a seek command's updated position to be polled.
    Seek,
}

#[derive(Debug)]
pub(crate) struct Player {
    open_var: RtVar,
    poll_var: RtVar,
    in_flight: bool,
    pending_source: Option<Option<SourceSpec>>,
    active_output: Option<OutputTarget>,
    /// Currently playing voice, if any.
    voice: Option<Arc<Mutex<ActiveVoice>>>,
    last_state: Option<PlaybackState>,
    pending_poll: Option<PendingPoll>,
    pause_guard: PauseGuard,
    out_is_err: bool,
    has_emitted: bool,
    volume: Option<f64>,
    rate: Option<f64>,
    pan: Option<f64>,
    paused: Option<bool>,
    loop_spec: Option<LoopSpec>,
    fade: Option<TweenSpec>,
    when: Option<StartTimeSpec>,
    progress: Option<Option<Duration>>,
    slept: WakeBit,
    out: TagValue,
}

impl Player {
    fn new(open_var: RtVar, poll_var: RtVar) -> Self {
        Self {
            open_var,
            poll_var,
            in_flight: false,
            pending_source: None,
            active_output: None,
            voice: None,
            last_state: None,
            pending_poll: None,
            pause_guard: PauseGuard::default(),
            out_is_err: false,
            has_emitted: false,
            volume: None,
            rate: None,
            pan: None,
            paused: None,
            loop_spec: None,
            fade: None,
            when: None,
            progress: None,
            slept: WakeBit::default(),
            out: TagValue::phantom(),
        }
    }

    fn current_fade_duration(&self) -> Duration {
        self.fade.as_ref().map_or(Duration::from_millis(15), TweenSpec::duration)
    }

    fn resolve_fade(&self, output: &OutputTarget) -> Result<Tween, AudioError> {
        match &self.fade {
            Some(spec) => spec.resolve(output.engine()),
            None => Ok(make_tween(Duration::from_millis(15))),
        }
    }

    fn resolve_when(&self, output: &OutputTarget) -> Result<StartTime, AudioError> {
        match &self.when {
            Some(spec) => spec.resolve(output.engine()),
            None => Ok(StartTime::Immediate),
        }
    }

    fn all_params_valid(&self, output: &OutputTarget, voice: &ActiveVoice) -> bool {
        self.volume.is_some_and(|v| validate_db(v).is_ok())
            && self.rate.is_some_and(|r| validate_rate(r).is_ok())
            && self.pan.is_some_and(|p| validate_pan(p).is_ok())
            && self.loop_spec.is_some_and(|ls| {
                ls.resolve(voice.sample_rate(), voice.num_frames()).is_ok()
            })
            && self.resolve_fade(output).is_ok()
            && self.resolve_when(output).is_ok()
            && self.progress.is_some_and(|p| validate_progress(p).is_ok())
    }

    fn stop_voice(&mut self, ctx: &mut ExecCtx<'_>, tween: Tween) {
        self.pause_guard.cancel();
        ctx.rt.cancel_timer(self.poll_var.id);
        if let Some(out) = self.active_output.take() {
            out.engine().unregister_mock_listener(self.poll_var.id);
        }
        if let Some(v) = self.voice.take() {
            v.lock().stop(tween);
        }
        self.last_state = None;
        self.pending_poll = None;
    }

    fn cancel_open(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            self.open_var.remint(ctx);
            self.in_flight = false;
        }
    }

    fn arm_poll(&self, ctx: &mut ExecCtx<'_>) {
        ctx.rt.cancel_timer(self.poll_var.id);
        let (Some(voice_arc), Some(out)) = (&self.voice, &self.active_output) else {
            return;
        };
        if out.is_mock() {
            return;
        }
        let v = voice_arc.lock();
        let st = v.state();
        if !st.is_advancing()
            && self.pending_poll.is_none()
            && st != PlaybackState::WaitingToResume
        {
            return;
        }
        let progress = self.progress.flatten();
        if let Some(interval) = progress {
            ctx.rt.set_timer(self.poll_var.id, interval);
            return;
        }
        if self.pending_poll.is_some() {
            let wait = self
                .current_fade_duration()
                .saturating_add(Duration::from_millis(15))
                .max(Duration::from_millis(10));
            ctx.rt.set_timer(self.poll_var.id, wait);
            return;
        }
        match st {
            PlaybackState::Playing => {
                let streaming = v.is_streaming();
                if matches!(self.loop_spec, Some(LoopSpec::Off) | None) {
                    let rate = self.rate.unwrap_or(1.0).max(0.01);
                    let rem = v.duration().saturating_sub(v.position());
                    let mut wait = Duration::try_from_secs_f64(rem.as_secs_f64() / rate)
                        .unwrap_or(Duration::from_millis(20))
                        .saturating_add(Duration::from_millis(15))
                        .max(Duration::from_millis(10));
                    if streaming {
                        wait = wait.min(STREAM_ERROR_POLL_INTERVAL);
                    }
                    ctx.rt.set_timer(self.poll_var.id, wait);
                } else if streaming {
                    ctx.rt.set_timer(self.poll_var.id, STREAM_ERROR_POLL_INTERVAL);
                }
            }
            PlaybackState::WaitingToResume => {
                ctx.rt.set_timer(self.poll_var.id, Duration::from_millis(20));
            }
            PlaybackState::Pausing
            | PlaybackState::Resuming
            | PlaybackState::Stopping => {
                let wait = self
                    .current_fade_duration()
                    .saturating_add(Duration::from_millis(15))
                    .max(Duration::from_millis(10));
                ctx.rt.set_timer(self.poll_var.id, wait);
            }
            PlaybackState::Paused | PlaybackState::Stopped => {}
        }
    }

    fn activate_voice(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        voice: ActiveVoice,
        output: OutputTarget,
        initially_paused: bool,
    ) -> StatusVal {
        let mut status = voice.status();
        let initial_state = if initially_paused {
            status.state = crate::types::StateVal::Paused;
            PlaybackState::Paused
        } else {
            voice.state()
        };
        let voice_arc = Arc::new(Mutex::new(voice));
        self.last_state = Some(initial_state);
        self.pending_poll = None;
        self.out_is_err = false;
        output.engine().register_mock_listener(self.poll_var.id);
        self.active_output = Some(output);
        self.voice = Some(voice_arc);
        self.arm_poll(ctx);
        status
    }

    fn start_source(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        output: OutputTarget,
        source: Option<SourceSpec>,
        tag: Tag,
    ) -> Option<TagValue> {
        let stop_tween = self
            .active_output
            .as_ref()
            .and_then(|o| self.resolve_fade(o).ok())
            .unwrap_or_else(|| make_tween(self.current_fade_duration()));
        self.cancel_open(ctx);

        let Some(source) = source else {
            self.stop_voice(ctx, stop_tween);
            self.out_is_err = false;
            self.has_emitted = true;
            return Some(TagValue::tagged(Value::from(StatusVal::stopped()), tag));
        };

        let (
            Some(vol),
            Some(rate),
            Some(pan),
            Some(paused),
            Some(loop_spec),
            Some(progress),
        ) = (
            self.volume,
            self.rate,
            self.pan,
            self.paused,
            self.loop_spec,
            self.progress,
        )
        else {
            return None;
        };

        let validated =
            (|| -> Result<(Decibels, PlaybackRate, Panning, StartTime), AudioError> {
                let db = validate_db(vol)?;
                let rate = validate_rate(rate)?;
                let pan = validate_pan(pan)?;
                validate_progress(progress)?;
                let _ = self.resolve_fade(&output)?;
                let start_time = self.resolve_when(&output)?;
                Ok((db, rate, pan, start_time))
            })();

        let (db, rate, pan, start_time) = match validated {
            Ok(v) => v,
            Err(e) => {
                self.stop_voice(ctx, stop_tween);
                self.out_is_err = true;
                return Some(TagValue::tagged(e.into_error(), tag));
            }
        };

        self.stop_voice(ctx, stop_tween);

        match source {
            SourceSpec::Static(sound) => {
                let sr = sound.inner.sample_rate;
                let num_frames = sound.inner.num_frames();
                let duration = sound.inner.duration();
                let region = match loop_spec.resolve(sr, num_frames) {
                    Ok(r) => r,
                    Err(e) => {
                        self.out_is_err = true;
                        return Some(TagValue::tagged(e.into_error(), tag));
                    }
                };
                let data = (*sound.inner)
                    .clone()
                    .volume(db)
                    .playback_rate(rate)
                    .panning(pan)
                    .loop_region(region)
                    .start_time(start_time);
                match output.play(data) {
                    Ok(mut handle) => {
                        if paused {
                            handle.pause(ZERO_TWEEN);
                        }
                        let voice = ActiveVoice::Static {
                            handle,
                            sample_rate: sr,
                            num_frames,
                            duration,
                        };
                        let status = self.activate_voice(ctx, voice, output, paused);
                        self.has_emitted = true;
                        Some(TagValue::tagged(Value::from(status), tag))
                    }
                    Err(e) => {
                        self.out_is_err = true;
                        Some(TagValue::tagged(e.into_error(), tag))
                    }
                }
            }
            SourceSpec::File(path) => {
                self.spawn_stream(ctx, output, StreamSource::File(path));
                None
            }
            SourceSpec::Bytes(bytes) => {
                self.spawn_stream(ctx, output, StreamSource::Bytes(bytes));
                None
            }
        }
    }

    fn spawn_stream(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        output: OutputTarget,
        src: StreamSource,
    ) {
        let id = self.open_var.id;
        self.in_flight = true;
        ctx.rt.spawn(async move {
            let res = tokio::task::spawn_blocking(move || {
                let data = match src {
                    StreamSource::File(path) => StreamingSoundData::from_file(&*path)
                        .map_err(|e| {
                            AudioError::msg(format_compact!("stream {path}: {e}"))
                        })?,
                    StreamSource::Bytes(bytes) => StreamingSoundData::from_cursor(
                        Cursor::new(bytes),
                    )
                    .map_err(|e| AudioError::msg(format_compact!("stream bytes: {e}")))?,
                };
                let num_frames = data.num_frames();
                let duration = data.duration();
                if num_frames == 0 || duration.is_zero() {
                    return Err(AudioError::static_msg(literal!(
                        "stream audio: empty audio"
                    )));
                }
                let sample_rate =
                    ((num_frames as f64 / duration.as_secs_f64()).round() as u32).max(1);
                Ok(DecodedStream { data, sample_rate, num_frames, duration, output })
            })
            .await
            .unwrap_or_else(|e| {
                Err(AudioError::msg(format_compact!("spawn_blocking failed: {e}")))
            });
            (
                id,
                Box::new(StreamOpenOutcome(Mutex::new(Some(res))))
                    as Box<dyn CustomBuiltinType>,
            )
        });
    }

    fn finish_decoded_stream(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        decoded: DecodedStream,
    ) -> Result<StatusVal, AudioError> {
        let DecodedStream { data, sample_rate, num_frames, duration, output } = decoded;
        let db = validate_db(self.volume.unwrap_or(0.0))?;
        let rate = validate_rate(self.rate.unwrap_or(1.0))?;
        let pan = validate_pan(self.pan.unwrap_or(0.0))?;
        let region =
            self.loop_spec.unwrap_or(LoopSpec::Off).resolve(sample_rate, num_frames)?;
        let start_time = self.resolve_when(&output)?;
        let data = data
            .volume(db)
            .playback_rate(rate)
            .panning(pan)
            .loop_region(region)
            .start_time(start_time);
        let mut handle = output.play(data)?;
        let initially_paused = self.paused == Some(true);
        if initially_paused {
            handle.pause(ZERO_TWEEN);
        }
        let voice = ActiveVoice::Streaming { handle, sample_rate, num_frames, duration };
        Ok(self.activate_voice(ctx, voice, output, initially_paused))
    }
}

enum StreamSource {
    File(arcstr::ArcStr),
    Bytes(bytes::Bytes),
}

impl BuiltIn for Player {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::audio_player::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let open_var = RtVar::new(ctx, top_id);
        let poll_var = RtVar::new(ctx, top_id);
        Ok(Box::new(Self::new(open_var, poll_var)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_player::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let open_var = RtVar::image_decode(ctx, buf)?;
        let poll_var = RtVar::image_decode(ctx, buf)?;
        Ok(Box::new(Self::new(open_var, poll_var)))
    }
}

impl Apply for Player {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.voice.is_some() || self.in_flight || self.pending_source.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.open_var.image_encode(buf)?;
        self.poll_var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_player::index as a;
        // CR claude for claude: [bug/medium] A player whose arm wakes while an argument
        // is bottom stays paused for good. `slept` is taken here, the bottom return
        // below comes before the branch that resumes the voice, and the next update no
        // longer knows that it woke. Before 68b719515 it resumed. Fix: take `slept`
        // only where the voice is resumed. probe:
        // design/review-2027-01-01/repro/audio-29.gx (audio-29)
        let woke = self.slept.take();

        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (rate_v, rate_tag) = read_arg(ctx, &mut from[a::rate]);
        let (pan_v, pan_tag) = read_arg(ctx, &mut from[a::pan]);
        let (paused_v, paused_tag) = read_arg(ctx, &mut from[a::paused]);
        let (loop_v, loop_tag) = read_arg(ctx, &mut from[a::r#loop]);
        let (seek_v, seek_tag) = read_arg(ctx, &mut from[a::seek]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (when_v, when_tag) = read_arg(ctx, &mut from[a::when]);
        let (progress_v, progress_tag) = read_arg(ctx, &mut from[a::progress]);
        let (out_v, out_tag) = read_arg(ctx, &mut from[a::output]);
        let (src_v, src_tag) = read_arg(ctx, &mut from[a::source]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(Value::F64(r)) = rate_v {
            self.rate = Some(r);
        }
        if let Some(Value::F64(p)) = pan_v {
            self.pan = Some(p);
        }
        if let Some(Value::Bool(p)) = paused_v {
            self.paused = Some(p);
        }
        if let Some(v) = &loop_v {
            self.loop_spec = LoopSpec::from_value(v);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }
        if let Some(v) = &when_v {
            self.when = StartTimeSpec::from_value(v);
        }
        if let Some(v) = &progress_v {
            self.progress = match v {
                Value::Null => Some(None),
                Value::Duration(d) => Some(Some(**d)),
                _ => None,
            };
        }

        // A newly fired (or bottomed) source supersedes any stream whose
        // background decode happened to land in the same cycle.
        let mut landed_stream: Option<Result<StatusVal, AudioError>> = None;
        if src_tag.is_fired() {
            let _ = ctx.event.take_custom(&self.open_var.id);
            self.cancel_open(ctx);
            if let Some(src) = src_v.as_ref().and_then(SourceSpec::from_value) {
                self.pending_source = Some(src);
            }
        } else if src_tag.is_bottom() {
            let _ = ctx.event.take_custom(&self.open_var.id);
            self.cancel_open(ctx);
            self.pending_source = None;
        } else if let Some(raw) = ctx.event.take_custom(&self.open_var.id)
            && let Ok(outcome) =
                (raw as Box<dyn std::any::Any>).downcast::<StreamOpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            landed_stream = Some(res.and_then(|d| self.finish_decoded_stream(ctx, d)));
        }

        let all_tag = join_tags(&[
            vol_tag,
            rate_tag,
            pan_tag,
            paused_tag,
            loop_tag,
            seek_tag,
            fade_tag,
            when_tag,
            progress_tag,
            out_tag,
            src_tag,
        ]);
        // CR claude for claude: [bug/medium] A stream that finishes opening in a cycle
        // where an argument is bottom is never reported. `landed_stream` has been taken
        // from the event, and this return drops it: a failed open says nothing, ever,
        // and a good one plays without giving a status. Before 68b719515 both were
        // reported. Fix: keep the outcome in the node until it can be given. probe:
        // design/review-2027-01-01/repro/audio-30.gx (audio-30)
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
        }

        if let Some(res) = landed_stream {
            return match res {
                Ok(status) => {
                    self.has_emitted = true;
                    self.out.set(TagValue::fired(Value::from(status)))
                }
                Err(e) => {
                    self.out_is_err = true;
                    self.out.set(TagValue::fired(e.into_error()))
                }
            };
        }

        if woke && let Some(voice_arc) = self.voice.clone() {
            let fade = make_tween(self.current_fade_duration());
            if self.paused != Some(true) {
                self.pause_guard.cancel();
                let mut v = voice_arc.lock();
                if v.state() != PlaybackState::Stopped {
                    v.resume_at(StartTime::Immediate, fade);
                    self.pending_poll = Some(PendingPoll::State(PlaybackState::Playing));
                }
            }
            self.arm_poll(ctx);
        }

        if self.pending_source.is_some()
            && let Some(output) = out_v.as_ref().and_then(OutputTarget::from_value)
            && self.volume.is_some()
            && self.rate.is_some()
            && self.pan.is_some()
            && self.paused.is_some()
            && self.loop_spec.is_some()
            && self.fade.is_some()
            && self.when.is_some()
            && self.progress.is_some()
        {
            let source = self.pending_source.take().unwrap();
            if let Some(tv) = self.start_source(ctx, output, source, all_tag.or_fired()) {
                return self.out.set(tv);
            }
            return self.out.ride();
        }

        let mut err: Option<(AudioError, Tag)> = None;
        let mut record_err = |e: AudioError, t: Tag| {
            if err.is_none() {
                err = Some((e, t));
            }
        };

        if let (Some(voice_arc), Some(out)) =
            (self.voice.clone(), self.active_output.clone())
        {
            let mut cached_tween: Option<Result<Tween, AudioError>> = None;
            let mut get_tween = || -> Result<Tween, AudioError> {
                match &cached_tween {
                    Some(r) => r.clone(),
                    None => {
                        let r = self.resolve_fade(&out);
                        cached_tween = Some(r.clone());
                        r
                    }
                }
            };

            if level_changed(fade_tag)
                && let Err(e) = get_tween()
            {
                record_err(e, fade_tag);
            }
            if level_changed(when_tag)
                && let Err(e) = self.resolve_when(&out)
            {
                record_err(e, when_tag);
            }

            let mut need_rearm = false;
            if level_changed(vol_tag)
                && let Some(vol) = self.volume
            {
                match validate_db(vol).and_then(|db| Ok((db, get_tween()?))) {
                    Ok((db, tw)) => voice_arc.lock().set_volume(db, tw),
                    Err(e) => record_err(e, vol_tag),
                }
            }
            if level_changed(rate_tag)
                && let Some(rate) = self.rate
            {
                match validate_rate(rate).and_then(|r| Ok((r, get_tween()?))) {
                    Ok((r, tw)) => {
                        voice_arc.lock().set_playback_rate(r, tw);
                        need_rearm = true;
                    }
                    Err(e) => record_err(e, rate_tag),
                }
            }
            if level_changed(pan_tag)
                && let Some(pan) = self.pan
            {
                match validate_pan(pan).and_then(|p| Ok((p, get_tween()?))) {
                    Ok((p, tw)) => voice_arc.lock().set_panning(p, tw),
                    Err(e) => record_err(e, pan_tag),
                }
            }
            if level_changed(loop_tag)
                && let Some(ls) = self.loop_spec
            {
                let mut v = voice_arc.lock();
                match ls.resolve(v.sample_rate(), v.num_frames()) {
                    Ok(reg) => {
                        v.set_loop_region(reg);
                        need_rearm = true;
                    }
                    Err(e) => record_err(e, loop_tag),
                }
            }
            if level_changed(paused_tag)
                && let Some(paused) = self.paused
            {
                if paused {
                    match get_tween() {
                        Ok(tw) => {
                            voice_arc.lock().pause(tw);
                            self.pause_guard.arm(
                                out.engine(),
                                PauseTarget::Voice(voice_arc.clone()),
                                tw,
                            );
                            self.pending_poll =
                                Some(PendingPoll::State(PlaybackState::Paused));
                            need_rearm = true;
                        }
                        Err(e) => record_err(e, paused_tag),
                    }
                } else {
                    match self.resolve_when(&out).and_then(|st| Ok((st, get_tween()?))) {
                        Ok((start_time, tw)) => {
                            self.pause_guard.cancel();
                            voice_arc.lock().resume_at(start_time, tw);
                            self.pending_poll =
                                Some(PendingPoll::State(PlaybackState::Playing));
                            need_rearm = true;
                        }
                        Err(e) => record_err(e, paused_tag),
                    }
                }
            }
            if seek_tag.is_fired()
                && let Some(Value::Duration(pos)) = seek_v
            {
                voice_arc.lock().seek_to(*pos);
                if self.pending_poll.is_none() {
                    self.pending_poll = Some(PendingPoll::Seek);
                }
                need_rearm = true;
            }
            if level_changed(progress_tag)
                && let Some(p) = self.progress
            {
                match validate_progress(p) {
                    Ok(()) => need_rearm = true,
                    Err(e) => record_err(e, progress_tag),
                }
            }
            if need_rearm {
                self.arm_poll(ctx);
            }
        }

        let mut polled_status: Option<StatusVal> = None;
        let polled = ctx.event.variables.contains_key(&self.poll_var.id);
        if polled && let Some(voice_arc) = self.voice.clone() {
            let (pop_err, st, status) = {
                let mut v = voice_arc.lock();
                (v.pop_error(), v.state(), v.status())
            };
            if let Some(stream_err) = pop_err {
                self.stop_voice(ctx, ZERO_TWEEN);
                self.out_is_err = true;
                return self.out.set(TagValue::fired(stream_err.into_error()));
            }
            let state_changed = self.last_state != Some(st);
            let was_pending = self.pending_poll;
            let want_progress = self.progress.flatten().is_some();
            if self.paused == Some(true)
                && matches!(
                    st,
                    PlaybackState::Playing
                        | PlaybackState::Resuming
                        | PlaybackState::WaitingToResume
                )
            {
                let tw = self
                    .active_output
                    .as_ref()
                    .and_then(|o| self.resolve_fade(o).ok())
                    .unwrap_or_else(|| make_tween(self.current_fade_duration()));
                voice_arc.lock().pause(tw);
            }
            match was_pending {
                Some(PendingPoll::State(target))
                    if st == target || st == PlaybackState::Stopped =>
                {
                    self.pending_poll = None;
                }
                Some(PendingPoll::Seek) => {
                    self.pending_poll = None;
                }
                _ => {}
            }
            if st == PlaybackState::Stopped {
                self.stop_voice(ctx, ZERO_TWEEN);
                polled_status = Some(status);
            } else {
                self.arm_poll(ctx);
                if state_changed || was_pending.is_some() || want_progress {
                    self.last_state = Some(st);
                    polled_status = Some(status);
                }
            }
        }

        if let Some((e, t)) = err {
            self.out_is_err = true;
            return self.out.set(TagValue::tagged(e.into_error(), t.or_fired()));
        }

        if let Some(status) = polled_status {
            let all_valid = match (&self.active_output, &self.voice) {
                (Some(out), Some(v)) => self.all_params_valid(out, &v.lock()),
                _ => true,
            };
            if !self.out_is_err || all_valid {
                self.out_is_err = false;
                return self.out.set(TagValue::fired(Value::from(status)));
            }
            return self.out.ride();
        }

        if self.out_is_err {
            if let (Some(out), Some(voice_arc)) = (&self.active_output, &self.voice) {
                let v = voice_arc.lock();
                if self.all_params_valid(out, &v) {
                    let status = v.status();
                    drop(v);
                    self.out_is_err = false;
                    return self
                        .out
                        .set(TagValue::tagged(Value::from(status), all_tag.or_fired()));
                }
            }
            return self.out.ride();
        }

        if !self.in_flight && self.has_emitted && self.out.tag().is_bottom() {
            let status = match &self.voice {
                Some(v) => v.lock().status(),
                None => StatusVal::stopped(),
            };
            return self.out.set(TagValue::tagged(Value::from(status), all_tag.firing()));
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.cancel_open(ctx);
        self.stop_voice(ctx, ZERO_TWEEN);
        self.open_var.release(ctx);
        self.poll_var.release(ctx);
        self.pending_source = None;
        self.out_is_err = false;
        self.has_emitted = false;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.pending_source = None;
        self.cancel_open(ctx);
        ctx.rt.cancel_timer(self.poll_var.id);
        let fade = make_tween(self.current_fade_duration());
        if let (Some(voice_arc), Some(out)) = (&self.voice, &self.active_output) {
            voice_arc.lock().pause(fade);
            self.pause_guard.arm(
                out.engine(),
                PauseTarget::Voice(voice_arc.clone()),
                fade,
            );
        }
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.cancel_open(ctx);
        self.stop_voice(ctx, ZERO_TWEEN);
        self.slept = WakeBit::default();
        self.pending_source = None;
        self.out_is_err = false;
        self.has_emitted = false;
        self.out = TagValue::phantom();
    }
}
