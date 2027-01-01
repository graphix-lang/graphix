use crate::types::{
    AudioError, LoopSpec, OutputTarget, SoundValue, SourceSpec, StartTimeSpec, StatusVal,
    TweenSpec, ZERO_TWEEN, make_tween, validate_db, validate_pan, validate_rate,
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
use graphix_package_core::{RtVar, seam_arg};
use kira::{
    Decibels, Panning, PlaybackRate, StartTime, Tween,
    sound::{
        FromFileError, PlaybackState, Region,
        static_sound::StaticSoundHandle,
        streaming::{StreamingSoundData, StreamingSoundHandle},
    },
};
use netidx_core::pack::PackError;
use netidx_value::Value;
use parking_lot::Mutex;
use std::{io::Cursor, time::Duration};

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
        let (vol_v, _) = seam_arg(ctx, &mut from[a::volume]);
        let (rate_v, _) = seam_arg(ctx, &mut from[a::rate]);
        let (pan_v, _) = seam_arg(ctx, &mut from[a::pan]);
        let (start_v, _) = seam_arg(ctx, &mut from[a::start]);
        let (fade_v, _) = seam_arg(ctx, &mut from[a::fade_in]);
        let (when_v, _) = seam_arg(ctx, &mut from[a::when]);
        let (out_v, out_tag) = seam_arg(ctx, &mut from[a::output]);
        let (sound_v, sound_tag) = seam_arg(ctx, &mut from[a::sound]);

        if sound_tag.is_bottom() {
            self.pending = false;
            return self.out.set_bottom_as(sound_tag);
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
            let start = *start;
            if start >= sound.inner.duration() {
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
            if start > Duration::ZERO {
                data = data.start_position(start.as_secs_f64());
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
enum ActiveVoice {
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
    fn state(&self) -> PlaybackState {
        match self {
            Self::Static { handle, .. } => handle.state(),
            Self::Streaming { handle, .. } => handle.state(),
        }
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

    fn pause(&mut self, tween: Tween) {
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

#[derive(Debug)]
struct StreamOpenOutcome(Mutex<Option<Result<(ActiveVoice, OutputTarget), AudioError>>>);

impl CustomBuiltinType for StreamOpenOutcome {}

fn validate_progress(progress: Option<Duration>) -> Result<(), AudioError> {
    if let Some(d) = progress
        && d.is_zero()
    {
        return Err(AudioError::static_msg(literal!("progress interval must be > 0")));
    }
    Ok(())
}

#[derive(Debug)]
pub(crate) struct Player {
    open_var: RtVar,
    poll_var: RtVar,
    in_flight: bool,
    pending_source: Option<Option<SourceSpec>>,
    active_output: Option<OutputTarget>,
    /// Currently playing voice, if any.
    voice: Option<ActiveVoice>,
    last_state: Option<PlaybackState>,
    /// True after pause/resume/seek until Kira's audio thread applies the command.
    state_pending: bool,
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
            state_pending: false,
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

    fn stop_voice(&mut self, ctx: &mut ExecCtx<'_>, tween: Tween) {
        ctx.rt.cancel_timer(self.poll_var.id);
        if let Some(out) = self.active_output.take() {
            out.engine().unregister_mock_listener(self.poll_var.id);
        }
        if let Some(mut v) = self.voice.take() {
            v.stop(tween);
        }
        self.last_state = None;
        self.state_pending = false;
    }

    fn cancel_open(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            self.open_var.remint(ctx);
            self.in_flight = false;
        }
    }

    fn arm_poll(&self, ctx: &mut ExecCtx<'_>) {
        ctx.rt.cancel_timer(self.poll_var.id);
        let (Some(v), Some(out)) = (&self.voice, &self.active_output) else {
            return;
        };
        if out.is_mock() {
            return;
        }
        let st = v.state();
        if !st.is_advancing()
            && !self.state_pending
            && st != PlaybackState::WaitingToResume
        {
            return;
        }
        let progress = self.progress.flatten();
        if let Some(interval) = progress {
            ctx.rt.set_timer(self.poll_var.id, interval);
            return;
        }
        if self.state_pending {
            let wait = self
                .current_fade_duration()
                .saturating_add(Duration::from_millis(15))
                .max(Duration::from_millis(10));
            ctx.rt.set_timer(self.poll_var.id, wait);
            return;
        }
        match st {
            PlaybackState::Playing => {
                if matches!(self.loop_spec, Some(LoopSpec::Off) | None) {
                    let rate = self.rate.unwrap_or(1.0).max(0.01);
                    let rem = v.duration().saturating_sub(v.position());
                    let wait = Duration::try_from_secs_f64(rem.as_secs_f64() / rate)
                        .unwrap_or(Duration::from_millis(20))
                        .saturating_add(Duration::from_millis(15))
                        .max(Duration::from_millis(10));
                    ctx.rt.set_timer(self.poll_var.id, wait);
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
        self.last_state = Some(initial_state);
        self.state_pending = false;
        output.engine().register_mock_listener(self.poll_var.id);
        self.active_output = Some(output);
        self.voice = Some(voice);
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
                let start_time = self.resolve_when(&output)?;
                Ok((db, rate, pan, start_time))
            })();

        let (db, rate, pan, start_time) = match validated {
            Ok(v) => v,
            Err(e) => {
                self.stop_voice(ctx, stop_tween);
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
                    Err(e) => return Some(TagValue::tagged(e.into_error(), tag)),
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
                        Some(TagValue::tagged(Value::from(status), tag))
                    }
                    Err(e) => Some(TagValue::tagged(e.into_error(), tag)),
                }
            }
            SourceSpec::File(path) => {
                self.spawn_stream(
                    ctx,
                    output,
                    StreamSource::File(path),
                    db,
                    rate,
                    pan,
                    loop_spec,
                    start_time,
                    paused,
                );
                None
            }
            SourceSpec::Bytes(bytes) => {
                self.spawn_stream(
                    ctx,
                    output,
                    StreamSource::Bytes(bytes),
                    db,
                    rate,
                    pan,
                    loop_spec,
                    start_time,
                    paused,
                );
                None
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn spawn_stream(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        output: OutputTarget,
        src: StreamSource,
        db: Decibels,
        rate: PlaybackRate,
        pan: Panning,
        loop_spec: LoopSpec,
        start_time: StartTime,
        paused: bool,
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
                let region = loop_spec.resolve(sample_rate, num_frames)?;
                let data = data
                    .volume(db)
                    .playback_rate(rate)
                    .panning(pan)
                    .loop_region(region)
                    .start_time(start_time);
                let mut handle = output.play(data)?;
                if paused {
                    handle.pause(ZERO_TWEEN);
                }
                Ok((
                    ActiveVoice::Streaming { handle, sample_rate, num_frames, duration },
                    output,
                ))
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
        let woke = self.slept.take();

        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (rate_v, rate_tag) = seam_arg(ctx, &mut from[a::rate]);
        let (pan_v, pan_tag) = seam_arg(ctx, &mut from[a::pan]);
        let (paused_v, paused_tag) = seam_arg(ctx, &mut from[a::paused]);
        let (loop_v, loop_tag) = seam_arg(ctx, &mut from[a::r#loop]);
        let (seek_v, seek_tag) = seam_arg(ctx, &mut from[a::seek]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
        let (when_v, when_tag) = seam_arg(ctx, &mut from[a::when]);
        let (progress_v, progress_tag) = seam_arg(ctx, &mut from[a::progress]);
        let (out_v, out_tag) = seam_arg(ctx, &mut from[a::output]);
        let (src_v, src_tag) = seam_arg(ctx, &mut from[a::source]);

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

        if woke && self.voice.is_some() {
            let fade = make_tween(self.current_fade_duration());
            if let Some(v) = &mut self.voice
                && self.paused != Some(true)
                && v.state() != PlaybackState::Stopped
            {
                v.resume_at(StartTime::Immediate, fade);
                self.state_pending = true;
            }
            self.arm_poll(ctx);
        }

        if src_tag.is_fired()
            && let Some(src) = src_v.as_ref().and_then(SourceSpec::from_value)
        {
            self.pending_source = Some(src);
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
            let tag = src_tag
                .join(out_tag)
                .join(vol_tag)
                .join(rate_tag)
                .join(pan_tag)
                .join(paused_tag)
                .join(loop_tag)
                .join(fade_tag)
                .join(when_tag)
                .join(progress_tag)
                .or_fired();
            if let Some(tv) = self.start_source(ctx, output, source, tag) {
                return self.out.set(tv);
            }
            return self.out.ride();
        }

        if let Some(raw) = ctx.event.take_custom(&self.open_var.id)
            && let Ok(outcome) =
                (raw as Box<dyn std::any::Any>).downcast::<StreamOpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            return match res {
                Ok((mut voice, output)) => {
                    if let Some(vol) = self.volume
                        && let Ok(db) = validate_db(vol)
                    {
                        voice.set_volume(db, ZERO_TWEEN);
                    }
                    if let Some(rate) = self.rate
                        && let Ok(r) = validate_rate(rate)
                    {
                        voice.set_playback_rate(r, ZERO_TWEEN);
                    }
                    if let Some(pan) = self.pan
                        && let Ok(p) = validate_pan(pan)
                    {
                        voice.set_panning(p, ZERO_TWEEN);
                    }
                    if let Some(ls) = self.loop_spec
                        && let Ok(reg) =
                            ls.resolve(voice.sample_rate(), voice.num_frames())
                    {
                        voice.set_loop_region(reg);
                    }
                    let initially_paused = self.paused == Some(true);
                    if initially_paused {
                        voice.pause(ZERO_TWEEN);
                    }
                    let status =
                        self.activate_voice(ctx, voice, output, initially_paused);
                    self.out.set(TagValue::fired(Value::from(status)))
                }
                Err(e) => self.out.set(TagValue::fired(e.into_error())),
            };
        }

        if self.voice.is_some()
            && let Some(out) = self.active_output.clone()
        {
            let any_tween_ctrl = vol_tag.is_fired()
                || rate_tag.is_fired()
                || pan_tag.is_fired()
                || paused_tag.is_fired();
            let tween = if any_tween_ctrl {
                match self.resolve_fade(&out) {
                    Ok(t) => t,
                    Err(e) => {
                        return self.out.set(TagValue::fired(e.into_error()));
                    }
                }
            } else {
                ZERO_TWEEN
            };

            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match validate_db(vol) {
                    Ok(db) => self.voice.as_mut().unwrap().set_volume(db, tween),
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), vol_tag));
                    }
                }
            }
            if rate_tag.is_fired()
                && let Some(rate) = self.rate
            {
                match validate_rate(rate) {
                    Ok(r) => {
                        self.voice.as_mut().unwrap().set_playback_rate(r, tween);
                        self.arm_poll(ctx);
                    }
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), rate_tag));
                    }
                }
            }
            if pan_tag.is_fired()
                && let Some(pan) = self.pan
            {
                match validate_pan(pan) {
                    Ok(p) => self.voice.as_mut().unwrap().set_panning(p, tween),
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), pan_tag));
                    }
                }
            }
            if loop_tag.is_fired()
                && let Some(ls) = self.loop_spec
            {
                let v = self.voice.as_mut().unwrap();
                match ls.resolve(v.sample_rate(), v.num_frames()) {
                    Ok(reg) => {
                        v.set_loop_region(reg);
                        self.arm_poll(ctx);
                    }
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), loop_tag));
                    }
                }
            }
            if paused_tag.is_fired()
                && let Some(paused) = self.paused
            {
                if paused {
                    self.voice.as_mut().unwrap().pause(tween);
                } else {
                    let start_time = match self.resolve_when(&out) {
                        Ok(st) => st,
                        Err(e) => {
                            return self
                                .out
                                .set(TagValue::tagged(e.into_error(), paused_tag));
                        }
                    };
                    self.voice.as_mut().unwrap().resume_at(start_time, tween);
                }
                self.state_pending = true;
                self.arm_poll(ctx);
            }
            if seek_tag.is_fired()
                && let Some(Value::Duration(pos)) = seek_v
            {
                self.voice.as_mut().unwrap().seek_to(*pos);
                self.state_pending = true;
                self.arm_poll(ctx);
            }
            if progress_tag.is_fired()
                && let Some(p) = self.progress
            {
                if let Err(e) = validate_progress(p) {
                    return self.out.set(TagValue::tagged(e.into_error(), progress_tag));
                }
                self.arm_poll(ctx);
            }
        }

        let polled = ctx.event.variables.contains_key(&self.poll_var.id);
        if polled && let Some(v) = self.voice.as_mut() {
            if let Some(err) = v.pop_error() {
                self.stop_voice(ctx, ZERO_TWEEN);
                return self.out.set(TagValue::fired(err.into_error()));
            }
            let st = v.state();
            let status = v.status();
            let state_changed = self.last_state != Some(st);
            let pending = self.state_pending;
            let want_progress = self.progress.flatten().is_some();
            if matches!(
                st,
                PlaybackState::Playing | PlaybackState::Paused | PlaybackState::Stopped
            ) {
                self.state_pending = false;
            }
            if st == PlaybackState::Stopped {
                self.stop_voice(ctx, ZERO_TWEEN);
                return self.out.set(TagValue::fired(Value::from(status)));
            }
            self.arm_poll(ctx);
            if state_changed || pending || want_progress {
                self.last_state = Some(st);
                return self.out.set(TagValue::fired(Value::from(status)));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.cancel_open(ctx);
        self.stop_voice(ctx, ZERO_TWEEN);
        self.open_var.release(ctx);
        self.poll_var.release(ctx);
        self.pending_source = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.pending_source = None;
        self.cancel_open(ctx);
        ctx.rt.cancel_timer(self.poll_var.id);
        let fade = make_tween(self.current_fade_duration());
        if let Some(v) = &mut self.voice {
            v.pause(fade);
        }
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.cancel_open(ctx);
        self.stop_voice(ctx, ZERO_TWEEN);
        self.slept = WakeBit::default();
        self.pending_source = None;
        self.out = TagValue::phantom();
    }
}
