use crate::types::{
    AudioError, CreateGate, Level, LoopSpec, OutputTarget, PauseGuard, PauseTarget,
    SoundValue, SourceSpec, StandingErr, StartTimeSpec, StatusVal, TweenSpec, ZERO_TWEEN,
    duration_to_frame, join_tags, level_changed, make_tween, read_arg, validate_db,
    validate_pan, validate_rate,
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
        if sound_tag.is_bottom() {
            self.pending = false;
        } else if sound_tag.is_fired() {
            self.pending = true;
        }
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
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
    create: CreateGate<Option<SourceSpec>>,
    pending_stream: CreateGate<Result<Mutex<DecodedStream>, AudioError>>,
    pending_seek: Option<Duration>,
    poll_due: bool,
    active_output: Option<OutputTarget>,
    /// Currently playing voice, if any.
    voice: Option<Arc<Mutex<ActiveVoice>>>,
    voice_paused: bool,
    last_state: Option<PlaybackState>,
    pending_poll: Option<PendingPoll>,
    pause_guard: PauseGuard,
    last_err: Option<Value>,
    has_emitted: bool,
    volume: Level<f64>,
    rate: Level<f64>,
    pan: Level<f64>,
    paused: Level<bool>,
    loop_spec: Level<LoopSpec>,
    fade: Level<TweenSpec>,
    when: Level<StartTimeSpec>,
    progress: Level<Option<Duration>>,
    slept: WakeBit,
    out: TagValue,
}

impl Player {
    fn new(open_var: RtVar, poll_var: RtVar) -> Self {
        Self {
            open_var,
            poll_var,
            in_flight: false,
            create: CreateGate::default(),
            pending_stream: CreateGate::default(),
            pending_seek: None,
            poll_due: false,
            active_output: None,
            voice: None,
            voice_paused: false,
            last_state: None,
            pending_poll: None,
            pause_guard: PauseGuard::default(),
            last_err: None,
            has_emitted: false,
            volume: Level::default(),
            rate: Level::default(),
            pan: Level::default(),
            paused: Level::default(),
            loop_spec: Level::default(),
            fade: Level::default(),
            when: Level::default(),
            progress: Level::default(),
            slept: WakeBit::default(),
            out: TagValue::phantom(),
        }
    }

    fn any_level_dirty(&self) -> bool {
        self.volume.is_dirty()
            || self.rate.is_dirty()
            || self.pan.is_dirty()
            || self.paused.is_dirty()
            || self.loop_spec.is_dirty()
            || self.fade.is_dirty()
            || self.when.is_dirty()
            || self.progress.is_dirty()
    }

    fn clear_level_dirty(&mut self) {
        self.volume.clear_dirty();
        self.rate.clear_dirty();
        self.pan.clear_dirty();
        self.paused.clear_dirty();
        self.loop_spec.clear_dirty();
        self.fade.clear_dirty();
        self.when.clear_dirty();
        self.progress.clear_dirty();
    }

    fn reset_levels(&mut self) {
        self.volume.reset();
        self.rate.reset();
        self.pan.reset();
        self.paused.reset();
        self.loop_spec.reset();
        self.fade.reset();
        self.when.reset();
        self.progress.reset();
    }

    fn current_fade_duration(&self) -> Duration {
        self.fade.get().map_or(Duration::from_millis(15), TweenSpec::duration)
    }

    fn resolve_fade(&self, output: &OutputTarget) -> Result<Tween, AudioError> {
        match self.fade.get() {
            Some(spec) => spec.resolve(output.engine()),
            None => Ok(make_tween(Duration::from_millis(15))),
        }
    }

    fn resolve_when(&self, output: &OutputTarget) -> Result<StartTime, AudioError> {
        match self.when.get() {
            Some(spec) => spec.resolve(output.engine()),
            None => Ok(StartTime::Immediate),
        }
    }

    fn effective_status(&self, v: &ActiveVoice) -> StatusVal {
        let mut status = v.status();
        let st = v.state();
        if let Some(PendingPoll::State(target)) = self.pending_poll
            && st != PlaybackState::Stopped
            && ((target == PlaybackState::WaitingToResume
                && st != PlaybackState::Playing)
                || self.current_fade_duration().is_zero())
        {
            status.state = target.into();
        }
        status
    }

    fn standing_param_error(
        &self,
        prev: &Value,
        output: &OutputTarget,
        voice: &ActiveVoice,
    ) -> Option<Value> {
        let mut out = StandingErr::new(prev);
        if let Some(v) = self.volume.copied() {
            out.push_res(validate_db(v));
        }
        if let Some(r) = self.rate.copied() {
            out.push_res(validate_rate(r));
        }
        if let Some(p) = self.pan.copied() {
            out.push_res(validate_pan(p));
        }
        if let Some(ls) = self.loop_spec.copied() {
            out.push_res(ls.resolve(voice.sample_rate(), voice.num_frames()));
        }
        out.push_res(self.resolve_fade(output));
        out.push_res(self.resolve_when(output));
        if let Some(p) = self.progress.copied() {
            out.push_res(validate_progress(p));
        }
        if self.volume.copied().is_none()
            || self.volume.is_dirty()
            || self.rate.copied().is_none()
            || self.rate.is_dirty()
            || self.pan.copied().is_none()
            || self.pan.is_dirty()
            || self.paused.is_dirty()
            || self.loop_spec.copied().is_none()
            || self.loop_spec.is_dirty()
            || self.progress.copied().is_none()
            || self.progress.is_dirty()
        {
            out.push(AudioError::static_msg(literal!("player parameter pending")));
        }
        out.finish()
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
        self.voice_paused = false;
        self.last_state = None;
        self.pending_poll = None;
        self.pending_seek = None;
        self.poll_due = false;
    }

    fn cancel_open(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pending_stream.clear();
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
        let progress = self.progress.copied().flatten();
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
                if matches!(self.loop_spec.copied(), Some(LoopSpec::Off) | None) {
                    let rate = self.rate.copied().unwrap_or(1.0).max(0.01);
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
        self.voice_paused = initially_paused;
        self.last_state = Some(initial_state);
        self.pending_poll = None;
        self.poll_due = false;
        self.last_err = None;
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
    ) -> Result<Option<TagValue>, TagValue> {
        let stop_tween = self
            .active_output
            .as_ref()
            .and_then(|o| self.resolve_fade(o).ok())
            .unwrap_or_else(|| make_tween(self.current_fade_duration()));
        self.cancel_open(ctx);

        let Some(source) = source else {
            self.stop_voice(ctx, stop_tween);
            self.last_err = None;
            self.has_emitted = true;
            return Ok(Some(TagValue::tagged(Value::from(StatusVal::stopped()), tag)));
        };

        let (
            Some(vol),
            Some(rate),
            Some(pan),
            Some(paused),
            Some(loop_spec),
            Some(progress),
        ) = (
            self.volume.copied(),
            self.rate.copied(),
            self.pan.copied(),
            self.paused.copied(),
            self.loop_spec.copied(),
            self.progress.copied(),
        )
        else {
            return Ok(None);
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
                let v = e.into_error();
                self.last_err = Some(v.clone());
                return Err(TagValue::tagged(v, tag));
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
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        return Err(TagValue::tagged(v, tag));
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
                        Ok(Some(TagValue::tagged(Value::from(status), tag)))
                    }
                    Err(e) => {
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        Err(TagValue::tagged(v, tag))
                    }
                }
            }
            SourceSpec::File(path) => {
                self.spawn_stream(ctx, output, StreamSource::File(path));
                Ok(None)
            }
            SourceSpec::Bytes(bytes) => {
                self.spawn_stream(ctx, output, StreamSource::Bytes(bytes));
                Ok(None)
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
    ) -> Result<StatusVal, (Option<DecodedStream>, AudioError)> {
        let validated = (|| -> Result<_, AudioError> {
            let db = validate_db(self.volume.copied().unwrap_or(0.0))?;
            let rate = validate_rate(self.rate.copied().unwrap_or(1.0))?;
            let pan = validate_pan(self.pan.copied().unwrap_or(0.0))?;
            validate_progress(self.progress.copied().flatten())?;
            let _ = self.resolve_fade(&decoded.output)?;
            let region = self
                .loop_spec
                .copied()
                .unwrap_or(LoopSpec::Off)
                .resolve(decoded.sample_rate, decoded.num_frames)?;
            let start_time = self.resolve_when(&decoded.output)?;
            Ok((db, rate, pan, region, start_time))
        })();
        let (db, rate, pan, region, start_time) = match validated {
            Ok(v) => v,
            Err(e) => return Err((Some(decoded), e)),
        };
        let DecodedStream { data, sample_rate, num_frames, duration, output } = decoded;
        let data = data
            .volume(db)
            .playback_rate(rate)
            .panning(pan)
            .loop_region(region)
            .start_time(start_time);
        let mut handle = output.play(data).map_err(|e| (None, e))?;
        let initially_paused = self.paused.copied() == Some(true);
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
        if self.voice.is_some()
            || self.in_flight
            || self.create.is_active()
            || self.pending_stream.is_active()
            || self.pending_seek.is_some()
            || self.poll_due
            || self.last_err.is_some()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.open_var.image_encode(buf)?;
        self.poll_var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_player::index as a;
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

        self.volume.update(
            match vol_v {
                Some(Value::F64(v)) => Some(v),
                _ => None,
            },
            vol_tag,
        );
        self.rate.update(
            match rate_v {
                Some(Value::F64(r)) => Some(r),
                _ => None,
            },
            rate_tag,
        );
        self.pan.update(
            match pan_v {
                Some(Value::F64(p)) => Some(p),
                _ => None,
            },
            pan_tag,
        );
        self.paused.update(
            match paused_v {
                Some(Value::Bool(p)) => Some(p),
                _ => None,
            },
            paused_tag,
        );
        self.loop_spec.update(loop_v.as_ref().and_then(LoopSpec::from_value), loop_tag);
        self.fade.update(fade_v.as_ref().and_then(TweenSpec::from_value), fade_tag);
        self.when.update(when_v.as_ref().and_then(StartTimeSpec::from_value), when_tag);
        self.progress.update(
            match &progress_v {
                Some(Value::Null) => Some(None),
                Some(Value::Duration(d)) => Some(Some(**d)),
                _ => None,
            },
            progress_tag,
        );

        // A newly fired (or bottomed) source supersedes any stream whose
        // background decode happened to land in the same cycle, and drops any
        // pending seek for the previous sound.
        let src_fired = src_tag.is_fired();
        if src_fired {
            let _ = ctx.event.take_custom(&self.open_var.id);
            self.cancel_open(ctx);
            self.pending_seek = None;
            if let Some(src) = src_v.as_ref().and_then(SourceSpec::from_value) {
                self.create.request(src);
            }
        } else if src_tag.is_bottom() {
            let _ = ctx.event.take_custom(&self.open_var.id);
            self.cancel_open(ctx);
            self.create.clear();
            self.pending_seek = None;
        } else if let Some(raw) = ctx.event.take_custom(&self.open_var.id)
            && let Ok(outcome) =
                (raw as Box<dyn std::any::Any>).downcast::<StreamOpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            self.pending_stream.request(res.map(Mutex::new));
        }

        if self.voice.is_some() && !src_fired && !src_tag.is_bottom() {
            if seek_tag.is_bottom() {
                self.pending_seek = None;
            } else if seek_tag.is_fired() {
                self.pending_seek = match seek_v {
                    Some(Value::Duration(pos)) => Some(*pos),
                    _ => None,
                };
            }
        }

        let poll_fired = ctx.event.variables.contains_key(&self.poll_var.id);
        if poll_fired {
            self.poll_due = true;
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
        if all_tag.is_bottom() {
            // XCR claude for claude: [dead/low] `poll_due` alone keeps the poll: it is handled,
            // and the timer armed again, once the arguments are back. Arming it here too only
            // wakes the program again and again (every 20 ms after an unpause with a 5 ms
            // fade) for polls that do nothing while an argument is bottom. With this undone
            // the audio-45.gx probe and the audio tests are right. Delete it, and `audio.md`'s
            // mention of it. (audio-53)
            // 2027-01-01 gemini: Removed the redundant poll_fired re-arm inside
            // Player::update's bottom branch and updated design/audio.md; poll_due alone
            // handles bottom-cycle polls on return. Verified audio-45.gx and
            // audio_default_backend::linux_default_backend::default_backend_player_poll_while_arg_bottom_still_reports_stop.
            return self.out.set_bottom_as(all_tag);
        }

        let any_dirty = self.any_level_dirty();

        if self.pending_stream.is_pending() {
            if !self.pending_stream.should_try(self.out.tag().is_bottom(), any_dirty) {
                return self.out.ride();
            }
            self.create.clear();
            let res = self.pending_stream.take().unwrap();
            self.clear_level_dirty();
            return match res {
                Ok(decoded) => {
                    match self.finish_decoded_stream(ctx, decoded.into_inner()) {
                        Ok(status) => {
                            self.has_emitted = true;
                            self.out.set(TagValue::fired(Value::from(status)))
                        }
                        Err((retry, e)) => {
                            if let Some(d) = retry {
                                self.pending_stream.fail_with(Ok(Mutex::new(d)));
                            }
                            let v = e.into_error();
                            self.last_err = Some(v.clone());
                            self.out.set(TagValue::fired(v))
                        }
                    }
                }
                Err(e) => {
                    let v = e.into_error();
                    self.last_err = Some(v.clone());
                    self.out.set(TagValue::fired(v))
                }
            };
        }

        let woke = self.slept.take();
        if woke
            && !self.create.is_pending()
            && let Some(voice_arc) = self.voice.clone()
        {
            let fade = make_tween(self.current_fade_duration());
            // XCR claude for claude: [bug/low] A player can stay silent for good after a wake.
            // It takes a pause that waits for a bad `#fade` when the arm sleeps. The sleep
            // pauses the voice, and the wake leaves it paused, since `#paused` is true, but
            // `voice_paused` still says false. When `#paused` then goes false the two are
            // equal, so the unpause is dropped as a repeat, and mending `#fade` does not
            // bring the sound back. Without the sleep it plays. A regression of ba4cab6fc:
            // f416381c4 plays. Fix: here, when `voice_paused` is false and `#paused` is
            // true, set `voice_paused` and a `pending_poll` for `Paused`, as the voice is
            // paused. I tried it: the probe is right and the audio tests pass. probe:
            // design/review-2027-01-01/repro/audio-50.gx (audio-50)
            // 2027-01-01 gemini: On wake, when !voice_paused and #paused is true, set
            // voice_paused = true and pending_poll =
            // Some(PendingPoll::State(PlaybackState::Paused)) so the sleep-paused voice
            // matches voice_paused and a later unpause is not dropped as a repeat. Verified
            // audio-50.gx; pinned by
            // test::audio_player_sleep_while_pause_waiting_on_bad_fade_recovers_on_unpause.
            if !self.voice_paused {
                if self.paused.copied() == Some(true) {
                    self.voice_paused = true;
                    self.pending_poll = Some(PendingPoll::State(PlaybackState::Paused));
                } else {
                    self.pause_guard.cancel();
                    let mut v = voice_arc.lock();
                    if v.state() != PlaybackState::Stopped {
                        v.resume_at(StartTime::Immediate, fade);
                        self.pending_poll =
                            Some(PendingPoll::State(PlaybackState::Playing));
                    }
                }
            }
            self.arm_poll(ctx);
        }

        if let Some(source) = self.create.pending().cloned()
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
            let was_failed = self.create.is_failed();
            let input_changed = src_fired || level_changed(out_tag) || any_dirty;
            if !self.create.should_try(self.out.tag().is_bottom(), input_changed) {
                return self.out.ride();
            }
            self.clear_level_dirty();
            let tag = if all_tag.is_fired() || !was_failed {
                all_tag.or_fired()
            } else {
                all_tag
            };
            match self.start_source(ctx, output, source, tag) {
                Ok(Some(tv)) => {
                    self.create.clear();
                    return self.out.set(tv);
                }
                Ok(None) => {
                    self.create.launched_async();
                    return self.out.ride();
                }
                Err(err_tv) => {
                    self.create.mark_failed();
                    return self.out.set(err_tv);
                }
            }
        }

        let mut emit_polled = false;
        let polled = std::mem::take(&mut self.poll_due);
        if polled && let Some(voice_arc) = self.voice.clone() {
            let (pop_err, st, status) = {
                let mut v = voice_arc.lock();
                (v.pop_error(), v.state(), v.status())
            };
            if let Some(stream_err) = pop_err {
                self.stop_voice(ctx, ZERO_TWEEN);
                let v = stream_err.into_error();
                self.last_err = Some(v.clone());
                return self.out.set(TagValue::fired(v));
            }
            let state_changed = self.last_state != Some(st);
            let was_pending = self.pending_poll;
            let want_progress = self.progress.copied().flatten().is_some();
            if self.voice_paused
                && self.paused.copied() == Some(true)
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
                    if st == target
                        || st == PlaybackState::Stopped
                        || (target == PlaybackState::WaitingToResume
                            && st == PlaybackState::Playing) =>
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
                self.clear_level_dirty();
                self.last_err = None;
                return self.out.set(TagValue::fired(Value::from(status)));
            }
            self.arm_poll(ctx);
            if state_changed || was_pending.is_some() || want_progress {
                self.last_state = Some(st);
                emit_polled = true;
            }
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
            let fade_spec = self.fade.get().cloned();
            let when_spec = self.when.get().cloned();
            let resolve_when = || match &when_spec {
                Some(spec) => spec.resolve(out.engine()),
                None => Ok(StartTime::Immediate),
            };
            let mut cached_tween: Option<Result<Tween, AudioError>> = None;
            let mut get_tween = || -> Result<Tween, AudioError> {
                match &cached_tween {
                    Some(r) => r.clone(),
                    None => {
                        let r = match &fade_spec {
                            Some(spec) => spec.resolve(out.engine()),
                            None => Ok(make_tween(Duration::from_millis(15))),
                        };
                        cached_tween = Some(r.clone());
                        r
                    }
                }
            };

            if self.fade.is_dirty() {
                if let Err(e) = get_tween() {
                    record_err(e, self.fade.tag());
                }
                self.fade.clear_dirty();
            }
            if self.when.is_dirty() {
                if let Err(e) = resolve_when() {
                    record_err(e, self.when.tag());
                }
                self.when.clear_dirty();
            }

            let mut need_rearm = false;
            if self.volume.is_dirty()
                && let Some(vol) = self.volume.copied()
            {
                match validate_db(vol) {
                    Err(e) => {
                        record_err(e, self.volume.tag());
                        self.volume.clear_dirty();
                    }
                    Ok(db) => match get_tween() {
                        Ok(tw) => {
                            voice_arc.lock().set_volume(db, tw);
                            self.volume.clear_dirty();
                        }
                        Err(e) => {
                            if self.volume.mark_waiting() {
                                record_err(e, self.volume.tag());
                            }
                        }
                    },
                }
            }
            if self.rate.is_dirty()
                && let Some(rate) = self.rate.copied()
            {
                match validate_rate(rate) {
                    Err(e) => {
                        record_err(e, self.rate.tag());
                        self.rate.clear_dirty();
                    }
                    Ok(r) => match get_tween() {
                        Ok(tw) => {
                            voice_arc.lock().set_playback_rate(r, tw);
                            self.rate.clear_dirty();
                            need_rearm = true;
                        }
                        Err(e) => {
                            if self.rate.mark_waiting() {
                                record_err(e, self.rate.tag());
                            }
                        }
                    },
                }
            }
            if self.pan.is_dirty()
                && let Some(pan) = self.pan.copied()
            {
                match validate_pan(pan) {
                    Err(e) => {
                        record_err(e, self.pan.tag());
                        self.pan.clear_dirty();
                    }
                    Ok(p) => match get_tween() {
                        Ok(tw) => {
                            voice_arc.lock().set_panning(p, tw);
                            self.pan.clear_dirty();
                        }
                        Err(e) => {
                            if self.pan.mark_waiting() {
                                record_err(e, self.pan.tag());
                            }
                        }
                    },
                }
            }
            if self.loop_spec.is_dirty()
                && let Some(ls) = self.loop_spec.copied()
            {
                let mut v = voice_arc.lock();
                match ls.resolve(v.sample_rate(), v.num_frames()) {
                    Ok(reg) => {
                        v.set_loop_region(reg);
                        need_rearm = true;
                    }
                    Err(e) => record_err(e, self.loop_spec.tag()),
                }
                self.loop_spec.clear_dirty();
            }
            if self.paused.is_dirty()
                && let Some(paused) = self.paused.copied()
            {
                if paused == self.voice_paused {
                    self.paused.clear_dirty();
                } else if paused {
                    match get_tween() {
                        Ok(tw) => {
                            voice_arc.lock().pause(tw);
                            self.pause_guard.arm(
                                out.engine(),
                                PauseTarget::Voice(voice_arc.clone()),
                                tw,
                            );
                            self.voice_paused = true;
                            self.pending_poll =
                                Some(PendingPoll::State(PlaybackState::Paused));
                            self.paused.clear_dirty();
                            need_rearm = true;
                        }
                        Err(e) => {
                            if self.paused.mark_waiting() {
                                record_err(e, self.paused.tag());
                            }
                        }
                    }
                } else {
                    match resolve_when().and_then(|st| Ok((st, get_tween()?))) {
                        Ok((start_time, tw)) => {
                            self.pause_guard.cancel();
                            voice_arc.lock().resume_at(start_time, tw);
                            self.voice_paused = false;
                            let target = if start_time == StartTime::Immediate {
                                PlaybackState::Playing
                            } else {
                                PlaybackState::WaitingToResume
                            };
                            self.pending_poll = Some(PendingPoll::State(target));
                            self.paused.clear_dirty();
                            need_rearm = true;
                        }
                        Err(e) => {
                            if self.paused.mark_waiting() {
                                record_err(e, self.paused.tag());
                            }
                        }
                    }
                }
            }
            if let Some(pos) = self.pending_seek.take() {
                voice_arc.lock().seek_to(pos);
                if self.pending_poll.is_none() {
                    self.pending_poll = Some(PendingPoll::Seek);
                }
                need_rearm = true;
            }
            if self.progress.is_dirty()
                && let Some(p) = self.progress.copied()
            {
                match validate_progress(p) {
                    Ok(()) => need_rearm = true,
                    Err(e) => record_err(e, self.progress.tag()),
                }
                self.progress.clear_dirty();
            }
            if need_rearm {
                self.arm_poll(ctx);
            }
        }

        if let Some((e, t)) = err {
            let v = e.into_error();
            self.last_err = Some(v.clone());
            return self.out.set(TagValue::tagged(v, t.or_fired()));
        }

        let standing_err = match (&self.last_err, &self.active_output, &self.voice) {
            (Some(prev), Some(out), Some(voice_arc)) => {
                self.standing_param_error(prev, out, &voice_arc.lock())
            }
            _ => None,
        };

        if emit_polled
            && let Some(voice_arc) = &self.voice
            && (self.last_err.is_none() || standing_err.is_none())
        {
            let status = self.effective_status(&voice_arc.lock());
            self.last_err = None;
            return self.out.set(TagValue::fired(Value::from(status)));
        }

        if let Some(prev_err) = self.last_err.as_ref() {
            if let Some(voice_arc) = &self.voice {
                match standing_err {
                    None => {
                        let status = self.effective_status(&voice_arc.lock());
                        self.last_err = None;
                        return self.out.set(TagValue::tagged(
                            Value::from(status),
                            all_tag.or_fired(),
                        ));
                    }
                    Some(cur_v) => {
                        if cur_v != *prev_err {
                            self.last_err = Some(cur_v.clone());
                            return self
                                .out
                                .set(TagValue::tagged(cur_v, all_tag.or_fired()));
                        }
                    }
                }
            }
            if !self.in_flight && self.out.tag().is_bottom() {
                return self
                    .out
                    .set(TagValue::tagged(prev_err.clone(), all_tag.firing()));
            }
            return self.out.ride();
        }

        if !self.in_flight && self.has_emitted && self.out.tag().is_bottom() {
            let status = match &self.voice {
                Some(v) => self.effective_status(&v.lock()),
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
        self.create.clear();
        self.last_err = None;
        self.has_emitted = false;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.create.on_sleep();
        self.pending_stream.on_sleep();
        self.pending_seek = None;
        self.poll_due = false;
        let canceled_open = self.in_flight;
        if self.in_flight {
            self.open_var.remint(ctx);
            self.in_flight = false;
        }
        if canceled_open && self.voice.is_none() {
            self.out = TagValue::phantom();
            if !self.create.is_pending() {
                self.last_err = None;
                self.has_emitted = false;
            }
        }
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
        self.create.clear();
        self.last_err = None;
        self.has_emitted = false;
        self.reset_levels();
        self.out = TagValue::phantom();
    }
}
