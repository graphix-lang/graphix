use crate::{
    effects::{EffectChain, EffectSpec, SendChain, SendSpec},
    types::{
        AudioError, BackendSpec, CreateGate, EngineInner, EngineValue, Level, Manager,
        OutputTarget, PauseGuard, PauseTarget, SendInner, SendValue, StandingErr,
        TrackInner, TrackValue, TweenSpec, ZERO_TWEEN, join_tags, level_changed,
        read_arg, validate_db,
    },
};
use anyhow::Result;
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, CustomBuiltinType, ExecCtx, Node, Refs, Scope, Tag,
    TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    rep,
    typ::FnType,
};
use graphix_package_core::RtVar;
use kira::{
    Decibels, StartTime, Tween,
    track::{MainTrackBuilder, SendTrackBuilder, TrackBuilder, TrackHandle},
};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::time::Duration;
use triomphe::Arc;

/// Max frames a single `mock_render` call may materialize into a Graphix array.
const MAX_MOCK_RENDER_FRAMES: u32 = 4_800_000;

/// Polling interval for live `audio::effect::custom` handles on real devices so
/// retired `#param` values are dropped off the audio thread and runtime faults
/// are reported promptly.
const CUSTOM_POLL_INTERVAL: Duration = Duration::from_secs(1);

/// Polls live `audio::effect::custom` handles on a bus (via `mock_listeners` on
/// `Mock` engines and a 1 s timer on real devices).
#[derive(Debug)]
struct CustomPoll {
    var: RtVar,
    mock_eng: Option<Arc<EngineInner>>,
    timer_armed: bool,
}

impl CustomPoll {
    fn new(var: RtVar) -> Self {
        Self { var, mock_eng: None, timer_armed: false }
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.mock_eng.is_some() || self.timer_armed {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        Ok(Self::new(RtVar::image_decode(ctx, buf)?))
    }

    fn consume_fire(&mut self, ctx: &ExecCtx<'_>) {
        if ctx.event.variables.contains_key(&self.var.id) {
            self.timer_armed = false;
        }
    }

    fn sync(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        engine: &Arc<EngineInner>,
        effects: &EffectChain,
    ) {
        if !effects.has_unfaulted_custom() {
            self.stop(ctx);
            return;
        }
        if engine.is_mock {
            if self.timer_armed {
                ctx.rt.cancel_timer(self.var.id);
                self.timer_armed = false;
            }
            if !self.mock_eng.as_ref().is_some_and(|e| Arc::ptr_eq(e, engine)) {
                if let Some(old) = self.mock_eng.take() {
                    old.unregister_mock_listener(self.var.id);
                }
                engine.register_mock_listener(self.var.id);
                self.mock_eng = Some(engine.clone());
            }
        } else {
            if let Some(old) = self.mock_eng.take() {
                old.unregister_mock_listener(self.var.id);
            }
            if !self.timer_armed {
                ctx.rt.set_timer(self.var.id, CUSTOM_POLL_INTERVAL);
                self.timer_armed = true;
            }
        }
    }

    fn stop(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.timer_armed {
            ctx.rt.cancel_timer(self.var.id);
            self.timer_armed = false;
        }
        if let Some(old) = self.mock_eng.take() {
            old.unregister_mock_listener(self.var.id);
        }
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>) {
        self.stop(ctx);
        self.var.release(ctx);
    }
}

fn default_fade() -> TweenSpec {
    TweenSpec::Duration(Duration::from_millis(15))
}

fn resume_tween(tween: Tween) -> (StartTime, Tween) {
    (tween.start_time, Tween { start_time: StartTime::Immediate, ..tween })
}

fn record_err(acc: &mut Option<(AudioError, Tag)>, e: AudioError, tag: Tag) {
    if acc.is_none() {
        *acc = Some((e, tag));
    }
}

struct BusPause<'a> {
    paused: &'a mut Level<bool>,
    bus_paused: &'a mut bool,
    guard: &'a mut PauseGuard,
    handle: &'a Mutex<TrackHandle>,
    target: PauseTarget,
}

/// Shared live-parameter update sequence for `Open`, `TrackNode`, and `SendNode`.
/// Validates `#fade` on change, resolves the tween lazily only when a command
/// runs, applies every valid update without early return, and returns the first
/// error alongside its triggering tag.
#[allow(clippy::too_many_arguments)]
fn apply_live_bus(
    ctx: &mut ExecCtx<'_>,
    top_id: ExprId,
    engine: &Arc<EngineInner>,
    fade: &mut Level<TweenSpec>,
    effects: &mut EffectChain,
    effects_val: &mut Level<Value>,
    mut sends: Option<(&mut SendChain, &Mutex<TrackHandle>, &mut Level<Value>)>,
    volume: &mut Level<f64>,
    apply_vol: impl FnOnce(Decibels, Tween),
    pause: Option<BusPause<'_>>,
) -> Option<(AudioError, Tag)> {
    let fade_spec = fade.get().cloned().unwrap_or_else(default_fade);
    let mut err: Option<(AudioError, Tag)> = None;
    let mut cached_tween: Option<Result<Tween, AudioError>> = None;
    let mut get_tween = || -> Result<Tween, AudioError> {
        match &cached_tween {
            Some(r) => r.clone(),
            None => {
                let r = fade_spec.resolve(engine);
                cached_tween = Some(r.clone());
                r
            }
        }
    };

    if fade.is_dirty() {
        if let Err(e) = get_tween() {
            record_err(&mut err, e, fade.tag());
        }
        fade.clear_dirty();
    }

    if effects_val.is_dirty()
        && let Some(v) = effects_val.get()
    {
        if let Err(e) = effects.set_spec_value(ctx, top_id, v, &mut get_tween) {
            record_err(&mut err, e, effects_val.tag());
        }
        effects_val.clear_dirty();
    }

    if let Some((send_chain, track_handle, sends_val)) = sends.as_mut()
        && sends_val.is_dirty()
        && let Some(v) = sends_val.get()
    {
        if let Err(e) =
            send_chain.set_spec_value(ctx, top_id, v, Some(track_handle), &mut get_tween)
        {
            record_err(&mut err, e, sends_val.tag());
        }
        sends_val.clear_dirty();
    }

    if let Err(e) = effects.poll_live(ctx, top_id, &mut get_tween) {
        record_err(&mut err, e, Tag::FIRED);
    }

    if let Some((send_chain, track_handle, _)) = sends
        && let Err(e) = send_chain.poll_live(ctx, top_id, track_handle, &mut get_tween)
    {
        record_err(&mut err, e, Tag::FIRED);
    }

    if volume.is_dirty()
        && let Some(vol) = volume.copied()
    {
        match validate_db(vol) {
            Err(e) => {
                record_err(&mut err, e, volume.tag());
                volume.clear_dirty();
            }
            Ok(db) => match get_tween() {
                Ok(tw) => {
                    apply_vol(db, tw);
                    volume.clear_dirty();
                }
                Err(e) => {
                    if volume.mark_waiting() {
                        record_err(&mut err, e, volume.tag());
                    }
                }
            },
        }
    }

    if let Some(p) = pause
        && p.paused.is_dirty()
        && let Some(paused) = p.paused.copied()
    {
        if paused == *p.bus_paused {
            p.paused.clear_dirty();
        } else {
            match get_tween() {
                Ok(tw) => {
                    if paused {
                        p.handle.lock().pause(tw);
                        p.guard.arm(engine, p.target, tw);
                    } else {
                        p.guard.cancel();
                        let (st, tw) = resume_tween(tw);
                        p.handle.lock().resume_at(st, tw);
                    }
                    *p.bus_paused = paused;
                    p.paused.clear_dirty();
                }
                Err(e) => {
                    if p.paused.mark_waiting() {
                        record_err(&mut err, e, p.paused.tag());
                    }
                }
            }
        }
    }

    err
}

fn bus_standing_error(
    prev: &Value,
    engine: &Arc<EngineInner>,
    volume: &Level<f64>,
    fade: &Level<TweenSpec>,
    effects: &EffectChain,
    sends: Option<&SendChain>,
) -> Option<Value> {
    let mut out = StandingErr::new(prev);
    if let Some(v) = volume.copied() {
        out.push_res(validate_db(v));
    }
    let fade_spec = fade.get().cloned().unwrap_or_else(default_fade);
    out.push_res(fade_spec.resolve(engine));
    effects.collect_errors(&mut out);
    if let Some(s) = sends {
        s.collect_errors(&mut out);
    }
    // XCR claude for claude: [dead/low] This error and its four kin ("effect", "send",
    // "clock" and "player parameter pending") look unreachable. A level stays dirty past
    // its own update only while `#fade` or `#when` is invalid, and that error is collected
    // first; a level with no value makes the call bottom, which returns earlier. With a
    // trace on `StandingErr::finish`, neither the package's tests nor 19 repros and probes
    // gave one. If one were reached, the program would see a text no user can act on. Fix:
    // delete the five, or say in one place why a waiting level always has an error.
    // (audio-56)
    // 2027-01-02 gemini: Deleted all five unreachable '... parameter pending' fallback
    // errors (bus_standing_error, LiveEffect::collect_errors, SendChain::collect_errors,
    // ClockNode::update, Player::standing_param_error) and hardened ParamWatch::rebind to
    // clear stale dirty/err state when rebinding to a cell with no value yet so dirty
    // always implies a standing fade/when error. Pinned by
    // test::audio_effect_rebind_to_bottom_ref_clears_old_state.
    out.finish()
}

pub(crate) fn finish_bus_output<'a>(
    out: &'a mut TagValue,
    last_err: &mut Option<Value>,
    err: Option<(AudioError, Tag)>,
    standing_err: impl FnOnce(&Value) -> Option<Value>,
    all_tag: Tag,
    primary_fire: Option<Tag>,
    handle: impl FnOnce() -> Value,
) -> &'a TagValue {
    if let Some((e, t)) = err {
        let v = e.into_error();
        *last_err = Some(v.clone());
        return out.set(TagValue::tagged(v, t.or_fired()));
    }
    if let Some(prev_err) = last_err.as_ref() {
        let Some(cur_v) = standing_err(prev_err) else {
            *last_err = None;
            return out.set(TagValue::tagged(handle(), all_tag.or_fired()));
        };
        if cur_v != *prev_err {
            *last_err = Some(cur_v.clone());
            return out.set(TagValue::tagged(cur_v, all_tag.or_fired()));
        }
        if out.tag().is_bottom() {
            return out.set(TagValue::tagged(cur_v, all_tag.firing()));
        }
        return out.ride();
    }
    if let Some(t) = primary_fire
        && t.is_fired()
    {
        return out.set(TagValue::tagged(handle(), t));
    }
    if out.tag().is_bottom() {
        return out.set(TagValue::tagged(handle(), all_tag.firing()));
    }
    out.ride()
}

#[derive(Debug)]
struct OpenOutcome(Mutex<Option<Result<EngineValue, AudioError>>>);

impl CustomBuiltinType for OpenOutcome {}

#[derive(Debug)]
pub(crate) struct Open {
    var: RtVar,
    custom_poll: CustomPoll,
    top_id: ExprId,
    engine: Option<EngineValue>,
    in_flight: bool,
    pending_outcome: Option<Result<EngineValue, AudioError>>,
    create: CreateGate,
    last_err: Option<Value>,
    bus_paused: bool,
    pause_guard: PauseGuard,
    backend: Level<BackendSpec>,
    volume: Level<f64>,
    paused: Level<bool>,
    fade: Level<TweenSpec>,
    effects_val: Level<Value>,
    effects: EffectChain,
    pending_effects: EffectChain,
    out: TagValue,
}

impl Open {
    fn new(var: RtVar, custom_poll: CustomPoll, top_id: ExprId) -> Self {
        Self {
            var,
            custom_poll,
            top_id,
            engine: None,
            in_flight: false,
            pending_outcome: None,
            create: CreateGate::default(),
            last_err: None,
            bus_paused: false,
            pause_guard: PauseGuard::default(),
            backend: Level::default(),
            volume: Level::default(),
            paused: Level::default(),
            fade: Level::default(),
            effects_val: Level::default(),
            effects: EffectChain::default(),
            pending_effects: EffectChain::default(),
            out: TagValue::phantom(),
        }
    }

    fn any_dirty(&self) -> bool {
        self.backend.is_dirty()
            || self.volume.is_dirty()
            || self.paused.is_dirty()
            || self.fade.is_dirty()
            || self.effects_val.is_dirty()
    }

    fn clear_dirty(&mut self) {
        self.backend.clear_dirty();
        self.volume.clear_dirty();
        self.paused.clear_dirty();
        self.fade.clear_dirty();
        self.effects_val.clear_dirty();
    }

    fn launch_open(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        backend: BackendSpec,
        volume: f64,
        paused: bool,
        fade: &TweenSpec,
        tag: Tag,
    ) -> Result<Option<TagValue>, TagValue> {
        let db = match validate_db(volume) {
            Ok(db) => db,
            Err(e) => {
                let v = e.into_error();
                self.last_err = Some(v.clone());
                return Err(TagValue::tagged(v, tag));
            }
        };
        if let Err(e) = fade.validate_without_engine() {
            let v = e.into_error();
            self.last_err = Some(v.clone());
            return Err(TagValue::tagged(v, tag));
        }
        let sample_rate = match backend {
            BackendSpec::Mock(sr) => Some(sr),
            BackendSpec::Default => None,
        };
        let mut main_builder = MainTrackBuilder::new().volume(db);
        if let Err(e) = self.pending_effects.build_in_flight(
            ctx,
            self.top_id,
            sample_rate,
            &mut main_builder,
        ) {
            let v = e.into_error();
            self.last_err = Some(v.clone());
            return Err(TagValue::tagged(v, tag));
        }
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.pending_outcome = None;
        self.pause_guard.cancel();
        self.custom_poll.stop(ctx);
        self.engine = None;
        self.effects.release(ctx, self.top_id);
        self.effects = std::mem::take(&mut self.pending_effects);
        match backend {
            BackendSpec::Mock(sr) => {
                match EngineInner::open_mock(sr, main_builder, paused) {
                    Ok(eng) => {
                        self.effects.attach_in_flight();
                        self.custom_poll.sync(ctx, &eng.inner, &self.effects);
                        self.engine = Some(eng.clone());
                        self.bus_paused = paused;
                        self.last_err = None;
                        Ok(Some(TagValue::tagged(Value::from(eng), tag)))
                    }
                    Err(e) => {
                        self.effects.demote_to_pending();
                        self.pending_effects = std::mem::take(&mut self.effects);
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        Err(TagValue::tagged(v, tag))
                    }
                }
            }
            BackendSpec::Default => {
                let id = self.var.id;
                self.bus_paused = paused;
                self.in_flight = true;
                ctx.rt.spawn(async move {
                    let res = tokio::task::spawn_blocking(move || {
                        EngineInner::open_cpal(main_builder, paused)
                    })
                    .await
                    .unwrap_or_else(|e| {
                        Err(AudioError::msg(format_compact!(
                            "spawn_blocking failed: {e}"
                        )))
                    });
                    (
                        id,
                        Box::new(OpenOutcome(Mutex::new(Some(res))))
                            as Box<dyn CustomBuiltinType>,
                    )
                });
                Ok(None)
            }
        }
    }
}

impl BuiltIn for Open {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::audio_open::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        let poll = CustomPoll::new(RtVar::new(ctx, top_id));
        Ok(Box::new(Self::new(var, poll, top_id)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_open::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let var = RtVar::image_decode(ctx, buf)?;
        let poll = CustomPoll::image_decode(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(var, poll, top_id)))
    }
}

impl Apply for Open {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.engine.is_some()
            || self.in_flight
            || self.pending_outcome.is_some()
            || self.create.is_active()
            || self.last_err.is_some()
            || !self.effects.is_unset()
            || !self.pending_effects.is_unset()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.custom_poll.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
        self.pending_effects.refs(refs);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_open::index as a;
        self.custom_poll.consume_fire(ctx);

        let (backend_v, backend_tag) = read_arg(ctx, &mut from[a::backend]);
        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = read_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (trig_v, trig_tag) = read_arg(ctx, &mut from[a::trigger]);

        self.backend
            .update(backend_v.as_ref().and_then(BackendSpec::from_value), backend_tag);
        self.volume.update(
            match vol_v {
                Some(Value::F64(v)) => Some(v),
                _ => None,
            },
            vol_tag,
        );
        self.paused.update(
            match paused_v {
                Some(Value::Bool(p)) => Some(p),
                _ => None,
            },
            paused_tag,
        );
        self.fade.update(fade_v.as_ref().and_then(TweenSpec::from_value), fade_tag);
        self.effects_val.update(fx_v, fx_tag);

        // Take any landed async open before judging arguments so a same-cycle
        // argument error or bottom never drops the opened engine or its watches.
        if let Some(raw) = ctx.event.take_custom(&self.var.id)
            && let Ok(outcome) = (raw as Box<dyn std::any::Any>).downcast::<OpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            self.pending_outcome = Some(res);
        }

        let trig_fired = trig_tag.is_fired() && trig_v.is_some();
        if trig_fired {
            self.create.request(());
            self.pending_outcome = None;
            if self.in_flight {
                self.var.remint(ctx);
                self.in_flight = false;
            }
            if !self.effects.is_live() {
                self.effects.release(ctx, self.top_id);
                self.custom_poll.stop(ctx);
            }
            self.pending_effects.release(ctx, self.top_id);
        }

        let all_tag =
            join_tags(&[backend_tag, vol_tag, paused_tag, fade_tag, fx_tag, trig_tag]);
        if all_tag.is_bottom() {
            if let Some(eng) = &self.engine {
                self.effects.maintain_custom_background();
                self.custom_poll.sync(ctx, &eng.inner, &self.effects);
            }
            return self.out.set_bottom_as(all_tag);
        }

        if self.in_flight && !self.create.is_pending() {
            return self.out.ride();
        }

        let mut just_opened = false;
        if !self.create.is_pending()
            && let Some(res) = self.pending_outcome.take()
        {
            self.create.clear();
            match res {
                Ok(eng) => {
                    self.effects.attach_in_flight();
                    self.engine = Some(eng);
                    self.last_err = None;
                    just_opened = true;
                }
                Err(e) => {
                    self.effects.release(ctx, self.top_id);
                    let v = e.into_error();
                    self.last_err = Some(v.clone());
                    return self.out.set(TagValue::fired(v));
                }
            }
        }

        // XCR claude for claude: [bug/low] An open engine stops following its levels while a
        // second open waits. A trigger with `#effects` whose level has no value yet demotes
        // the live chain here and binds the new one over it, though `engine` is still open
        // and playing, and this branch returns before `apply_live_bus`. So `#volume` does
        // nothing while it waits. If the arm then sleeps, `on_sleep` drops the request, and
        // after the wake the effects never follow their levels again and no error says so.
        // (audio-48) fixed only the case of a bottom argument. Older than da658f372. Fix:
        // hold the waiting request's effects in a chain of their own, keep applying the live
        // one until `launch_open` takes over, and drop the waiting chain on sleep. Not
        // tried. probe: design/review-2027-01-01/repro/audio-55.gx (audio-55)
        // 2027-01-02 gemini: Added pending_effects: EffectChain on Open so a re-trigger
        // waiting on unready #effects watches stages its chain separately while the live
        // engine and self.effects continue following volume/pause/fade/& effects until
        // launch_open swaps them in; Open::sleep drops pending_effects when the waiting
        // request is cancelled. Verified audio-55.gx; pinned by
        // test::audio_open_waiting_on_effect_ref_keeps_live_levels_and_survives_sleep.
        if self.create.is_pending() {
            let any_dirty = self.any_dirty();
            let was_failed = self.create.is_failed();
            let try_parse = self
                .create
                .should_try(self.out.tag().is_bottom(), trig_fired || any_dirty);
            if (self.effects_val.is_dirty()
                || (self.pending_effects.is_unset() && try_parse))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.pending_effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let fx_tag = self.effects_val.tag();
                        let tag = if was_failed && !fx_tag.is_fired() && !trig_fired {
                            fx_tag
                        } else {
                            fx_tag.or_fired()
                        };
                        self.effects_val.clear_dirty();
                        self.pending_effects.release(ctx, self.top_id);
                        self.create.mark_failed();
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        return self.out.set(TagValue::tagged(v, tag));
                    }
                }
            }
            let (fx_ready, fx_changed) =
                self.pending_effects.poll_pending(ctx, self.top_id);
            let input_changed = trig_fired || fx_changed || any_dirty;
            if fx_ready
                && self.create.should_try(self.out.tag().is_bottom(), input_changed)
                && let (Some(backend), Some(vol), Some(paused), Some(fade)) = (
                    self.backend.copied(),
                    self.volume.copied(),
                    self.paused.copied(),
                    self.fade.get().cloned(),
                )
            {
                self.clear_dirty();
                let tag = if all_tag.is_fired() || fx_changed || !was_failed {
                    all_tag.or_fired()
                } else {
                    all_tag
                };
                match self.launch_open(ctx, backend, vol, paused, &fade, tag) {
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
            if self.create.is_failed() || self.engine.is_none() {
                if self.out.tag().is_bottom()
                    && let Some(err_v) = &self.last_err
                {
                    return self
                        .out
                        .set(TagValue::tagged(err_v.clone(), all_tag.firing()));
                }
                return self.out.ride();
            }
        }

        if let Some(eng) = self.engine.as_ref() {
            let err = apply_live_bus(
                ctx,
                self.top_id,
                &eng.inner,
                &mut self.fade,
                &mut self.effects,
                &mut self.effects_val,
                None,
                &mut self.volume,
                |db, tw| eng.inner.set_main_volume(db, tw),
                Some(BusPause {
                    paused: &mut self.paused,
                    bus_paused: &mut self.bus_paused,
                    guard: &mut self.pause_guard,
                    handle: &eng.inner.master,
                    target: PauseTarget::Master,
                }),
            );
            self.custom_poll.sync(ctx, &eng.inner, &self.effects);
            let primary = just_opened.then_some(Tag::FIRED);
            return finish_bus_output(
                &mut self.out,
                &mut self.last_err,
                err,
                |prev| {
                    bus_standing_error(
                        prev,
                        &eng.inner,
                        &self.volume,
                        &self.fade,
                        &self.effects,
                        None,
                    )
                },
                all_tag,
                primary,
                || Value::from(eng.clone()),
            );
        }

        if self.out.tag().is_bottom()
            && !self.in_flight
            && let Some(err_v) = &self.last_err
        {
            return self.out.set(TagValue::tagged(err_v.clone(), all_tag.firing()));
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.custom_poll.release(ctx);
        self.effects.release(ctx, self.top_id);
        self.pending_effects.release(ctx, self.top_id);
        self.var.release(ctx);
        self.in_flight = false;
        self.pending_outcome = None;
        self.create.clear();
        self.last_err = None;
        self.bus_paused = false;
        self.engine = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        // XCR claude for claude: [bug/low] One case of the stale engine is left. On a real
        // device an open engine is triggered again, which lets go of it (`launch_open`),
        // and triggered once more, before that open lands, with an effect whose level has no
        // value yet. The second trigger cancels the open and waits. If the arm sleeps then,
        // `on_sleep` drops the request, but `canceled_open` is false: nothing is in flight.
        // After the wake the old engine is still the output and nothing controls it, so
        // `#volume: math::nan` gives no error. Older than da658f372. Fix: count a waiting
        // request (`is_pending() && !is_failed()`, read before `on_sleep`) as a cancelled
        // open. I tried it: the repro is right and the audio tests pass. No test covers it.
        // probe: design/review-2027-01-01/repro/audio-54.gx (audio-54)
        // 2027-01-02 gemini: Open::sleep (and Player::sleep symmetrically) now counts a
        // non-failed pending creation request read before on_sleep() as a cancelled open,
        // clearing self.out to bottom when no live engine/voice exists. Verified
        // audio-54.gx; pinned by
        // audio_default_backend::linux_default_backend::default_backend_sleep_cancelling_reopen_waiting_on_effect_ref_clears_stale_engine.
        let canceled_open = self.in_flight
            || self.pending_outcome.is_some()
            || (self.create.is_pending() && !self.create.is_failed());
        self.create.on_sleep();
        self.pending_outcome = None;
        self.custom_poll.stop(ctx);
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        if canceled_open && self.engine.is_none() {
            self.out = TagValue::phantom();
            if !self.create.is_pending() {
                self.last_err = None;
            }
        }
        if !self.effects.is_live() {
            self.effects.release(ctx, self.top_id);
        }
        if !self.create.is_failed() {
            self.pending_effects.release(ctx, self.top_id);
        }
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.custom_poll.stop(ctx);
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.pending_outcome = None;
        self.effects.release(ctx, self.top_id);
        self.pending_effects.release(ctx, self.top_id);
        self.create.clear();
        self.last_err = None;
        self.bus_paused = false;
        self.engine = None;
        self.backend.reset();
        self.volume.reset();
        self.paused.reset();
        self.fade.reset();
        self.effects_val.reset();
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct TrackNode {
    top_id: ExprId,
    custom_poll: CustomPoll,
    parent: Option<OutputTarget>,
    track: Option<TrackValue>,
    create: CreateGate,
    last_err: Option<Value>,
    bus_paused: bool,
    pause_guard: PauseGuard,
    volume: Level<f64>,
    paused: Level<bool>,
    fade: Level<TweenSpec>,
    effects_val: Level<Value>,
    sends_val: Level<Value>,
    effects: EffectChain,
    sends: SendChain,
    out: TagValue,
}

impl TrackNode {
    fn new(custom_poll: CustomPoll, top_id: ExprId) -> Self {
        Self {
            top_id,
            custom_poll,
            parent: None,
            track: None,
            create: CreateGate::default(),
            last_err: None,
            bus_paused: false,
            pause_guard: PauseGuard::default(),
            volume: Level::default(),
            paused: Level::default(),
            fade: Level::default(),
            effects_val: Level::default(),
            sends_val: Level::default(),
            effects: EffectChain::default(),
            sends: SendChain::default(),
            out: TagValue::phantom(),
        }
    }

    fn any_dirty(&self) -> bool {
        self.volume.is_dirty()
            || self.paused.is_dirty()
            || self.fade.is_dirty()
            || self.effects_val.is_dirty()
            || self.sends_val.is_dirty()
    }

    fn clear_dirty(&mut self) {
        self.volume.clear_dirty();
        self.paused.clear_dirty();
        self.fade.clear_dirty();
        self.effects_val.clear_dirty();
        self.sends_val.clear_dirty();
    }
}

impl BuiltIn for TrackNode {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::audio_track::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let poll = CustomPoll::new(RtVar::new(ctx, top_id));
        Ok(Box::new(Self::new(poll, top_id)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_track::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let poll = CustomPoll::image_decode(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(poll, top_id)))
    }
}

impl Apply for TrackNode {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.track.is_some()
            || self.create.is_active()
            || self.last_err.is_some()
            || !self.effects.is_unset()
            || !self.sends.is_unset()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.custom_poll.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
        self.sends.refs(refs);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_track::index as a;
        self.custom_poll.consume_fire(ctx);

        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = read_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (sends_v, sends_tag) = read_arg(ctx, &mut from[a::sends]);
        let (out_v, out_tag) = read_arg(ctx, &mut from[a::output]);

        self.volume.update(
            match vol_v {
                Some(Value::F64(v)) => Some(v),
                _ => None,
            },
            vol_tag,
        );
        self.paused.update(
            match paused_v {
                Some(Value::Bool(p)) => Some(p),
                _ => None,
            },
            paused_tag,
        );
        self.fade.update(fade_v.as_ref().and_then(TweenSpec::from_value), fade_tag);
        self.effects_val.update(fx_v, fx_tag);
        self.sends_val.update(sends_v, sends_tag);

        let parent = out_v.as_ref().and_then(OutputTarget::from_value);
        if let Some(p) = &parent
            && self.parent.as_ref().is_some_and(|prev| !prev.same_as(p))
        {
            self.pause_guard.cancel();
            self.custom_poll.stop(ctx);
            self.track = None;
            self.last_err = None;
            self.bus_paused = false;
            self.create.request(());
            self.parent = Some(p.clone());
            self.effects.demote_to_pending();
            self.sends.demote_to_pending();
        }

        let all_tag =
            join_tags(&[vol_tag, paused_tag, fade_tag, fx_tag, sends_tag, out_tag]);
        if all_tag.is_bottom() {
            if let Some(tr) = &self.track {
                self.effects.maintain_custom_background();
                self.custom_poll.sync(ctx, &tr.inner.engine, &self.effects);
            }
            return self.out.set_bottom_as(all_tag);
        }

        let Some(parent) = parent else {
            return self.out.ride();
        };

        let same_parent = self.parent.as_ref().is_some_and(|p| p.same_as(&parent));
        let need_create = !same_parent || self.track.is_none();

        if need_create {
            let any_dirty = self.any_dirty();
            if !same_parent {
                self.pause_guard.cancel();
                self.custom_poll.stop(ctx);
                self.track = None;
                self.last_err = None;
                self.bus_paused = false;
                self.create.request(());
                self.effects.demote_to_pending();
                self.sends.demote_to_pending();
            }
            let was_failed = self.create.is_failed();
            let try_parse = self.create.should_try(
                self.out.tag().is_bottom(),
                !same_parent || level_changed(out_tag) || any_dirty,
            );
            if (!same_parent
                || self.effects_val.is_dirty()
                || (self.effects.is_unset() && try_parse))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let fx_tag = self.effects_val.tag();
                        let tag = if was_failed && !fx_tag.is_fired() && same_parent {
                            fx_tag
                        } else {
                            fx_tag.or_fired()
                        };
                        self.effects_val.clear_dirty();
                        self.parent = Some(parent);
                        self.create.mark_failed();
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        return self.out.set(TagValue::tagged(v, tag));
                    }
                }
            }
            if (!same_parent
                || self.sends_val.is_dirty()
                || (self.sends.is_unset() && try_parse))
                && let Some(v) = self.sends_val.get()
            {
                match SendSpec::parse_array(v) {
                    Ok(specs) => {
                        self.sends.reset_to_pending(ctx, self.top_id, &specs);
                        self.sends_val.clear_dirty();
                    }
                    Err(e) => {
                        let s_tag = self.sends_val.tag();
                        let tag = if was_failed && !s_tag.is_fired() && same_parent {
                            s_tag
                        } else {
                            s_tag.or_fired()
                        };
                        self.sends_val.clear_dirty();
                        self.parent = Some(parent);
                        self.create.mark_failed();
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        return self.out.set(TagValue::tagged(v, tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            let (sends_ready, sends_changed) = self.sends.poll_pending(ctx, self.top_id);
            let input_changed = !same_parent
                || level_changed(out_tag)
                || fx_changed
                || sends_changed
                || any_dirty;
            if !self.create.should_try(self.out.tag().is_bottom(), input_changed) {
                return self.out.ride();
            }
            let (Some(vol), Some(paused), Some(fade_spec)) =
                (self.volume.copied(), self.paused.copied(), self.fade.get().cloned())
            else {
                return self.out.ride();
            };
            if !fx_ready || !sends_ready {
                return self.out.ride();
            }
            self.clear_dirty();
            self.parent = Some(parent.clone());
            let tag = if all_tag.is_fired() || fx_changed || sends_changed || !was_failed
            {
                all_tag.or_fired()
            } else {
                all_tag
            };
            let created = (|| -> Result<TrackValue, AudioError> {
                let db = validate_db(vol)?;
                fade_spec.resolve(parent.engine())?;
                let builder = TrackBuilder::new()
                    .volume(db)
                    .sound_capacity(256)
                    .sub_track_capacity(64);
                let mut builder =
                    self.sends.apply_to_builder(builder, parent.engine())?;
                self.effects.build_into(
                    ctx,
                    self.top_id,
                    parent.engine().sample_rate,
                    &mut builder,
                )?;
                let mut handle = match parent.add_sub_track(builder) {
                    Ok(h) => h,
                    Err(e) => {
                        self.effects.demote_to_pending();
                        return Err(e);
                    }
                };
                if paused {
                    handle.pause(ZERO_TWEEN);
                }
                self.sends.mark_live();
                self.custom_poll.sync(ctx, parent.engine(), &self.effects);
                Ok(TrackValue {
                    inner: Arc::new(TrackInner {
                        handle: Mutex::new(handle),
                        engine: parent.engine().clone(),
                    }),
                })
            })();
            return match created {
                Ok(tv) => {
                    self.track = Some(tv.clone());
                    self.bus_paused = paused;
                    self.create.clear();
                    self.last_err = None;
                    self.out.set(TagValue::tagged(Value::from(tv), tag))
                }
                Err(e) => {
                    self.create.mark_failed();
                    let v = e.into_error();
                    self.last_err = Some(v.clone());
                    self.out.set(TagValue::tagged(v, tag))
                }
            };
        }

        if let Some(tr) = self.track.as_ref() {
            let err = apply_live_bus(
                ctx,
                self.top_id,
                &tr.inner.engine,
                &mut self.fade,
                &mut self.effects,
                &mut self.effects_val,
                Some((&mut self.sends, &tr.inner.handle, &mut self.sends_val)),
                &mut self.volume,
                |db, tw| tr.inner.handle.lock().set_volume(db, tw),
                Some(BusPause {
                    paused: &mut self.paused,
                    bus_paused: &mut self.bus_paused,
                    guard: &mut self.pause_guard,
                    handle: &tr.inner.handle,
                    target: PauseTarget::Track(tr.inner.clone()),
                }),
            );
            self.custom_poll.sync(ctx, &tr.inner.engine, &self.effects);
            return finish_bus_output(
                &mut self.out,
                &mut self.last_err,
                err,
                |prev| {
                    bus_standing_error(
                        prev,
                        &tr.inner.engine,
                        &self.volume,
                        &self.fade,
                        &self.effects,
                        Some(&self.sends),
                    )
                },
                all_tag,
                Some(out_tag),
                || Value::from(tr.clone()),
            );
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.custom_poll.release(ctx);
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.create.clear();
        self.last_err = None;
        self.bus_paused = false;
        self.track = None;
        self.parent = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.custom_poll.stop(ctx);
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.custom_poll.stop(ctx);
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.create.clear();
        self.last_err = None;
        self.bus_paused = false;
        self.track = None;
        self.parent = None;
        self.volume.reset();
        self.paused.reset();
        self.fade.reset();
        self.effects_val.reset();
        self.sends_val.reset();
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct SendNode {
    top_id: ExprId,
    custom_poll: CustomPoll,
    engine: Option<EngineValue>,
    send: Option<SendValue>,
    create: CreateGate,
    last_err: Option<Value>,
    volume: Level<f64>,
    fade: Level<TweenSpec>,
    effects_val: Level<Value>,
    effects: EffectChain,
    out: TagValue,
}

impl SendNode {
    fn new(custom_poll: CustomPoll, top_id: ExprId) -> Self {
        Self {
            top_id,
            custom_poll,
            engine: None,
            send: None,
            create: CreateGate::default(),
            last_err: None,
            volume: Level::default(),
            fade: Level::default(),
            effects_val: Level::default(),
            effects: EffectChain::default(),
            out: TagValue::phantom(),
        }
    }

    fn any_dirty(&self) -> bool {
        self.volume.is_dirty() || self.fade.is_dirty() || self.effects_val.is_dirty()
    }

    fn clear_dirty(&mut self) {
        self.volume.clear_dirty();
        self.fade.clear_dirty();
        self.effects_val.clear_dirty();
    }
}

impl BuiltIn for SendNode {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::audio_send::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let poll = CustomPoll::new(RtVar::new(ctx, top_id));
        Ok(Box::new(Self::new(poll, top_id)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_send::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let poll = CustomPoll::image_decode(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(poll, top_id)))
    }
}

impl Apply for SendNode {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.send.is_some()
            || self.create.is_active()
            || self.last_err.is_some()
            || !self.effects.is_unset()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.custom_poll.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_send::index as a;
        self.custom_poll.consume_fire(ctx);

        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (eng_v, eng_tag) = read_arg(ctx, &mut from[a::engine]);

        self.volume.update(
            match vol_v {
                Some(Value::F64(v)) => Some(v),
                _ => None,
            },
            vol_tag,
        );
        self.fade.update(fade_v.as_ref().and_then(TweenSpec::from_value), fade_tag);
        self.effects_val.update(fx_v, fx_tag);

        let eng = eng_v.as_ref().and_then(|v| match v {
            Value::Abstract(a) => a.downcast_ref::<EngineValue>().cloned(),
            _ => None,
        });
        if let Some(e) = &eng
            && self.engine.as_ref().is_some_and(|prev| prev != e)
        {
            self.custom_poll.stop(ctx);
            self.send = None;
            self.last_err = None;
            self.create.request(());
            self.engine = Some(e.clone());
            self.effects.demote_to_pending();
        }

        let all_tag = join_tags(&[vol_tag, fade_tag, fx_tag, eng_tag]);
        if all_tag.is_bottom() {
            if let Some(sv) = &self.send {
                self.effects.maintain_custom_background();
                self.custom_poll.sync(ctx, &sv.inner.engine, &self.effects);
            }
            return self.out.set_bottom_as(all_tag);
        }

        let Some(eng) = eng else {
            return self.out.ride();
        };

        let same_engine = self.engine.as_ref().is_some_and(|e| e == &eng);
        let need_create = !same_engine || self.send.is_none();

        if need_create {
            let any_dirty = self.any_dirty();
            if !same_engine {
                self.custom_poll.stop(ctx);
                self.send = None;
                self.last_err = None;
                self.create.request(());
                self.effects.demote_to_pending();
            }
            let was_failed = self.create.is_failed();
            let try_parse = self.create.should_try(
                self.out.tag().is_bottom(),
                !same_engine || level_changed(eng_tag) || any_dirty,
            );
            if (!same_engine
                || self.effects_val.is_dirty()
                || (self.effects.is_unset() && try_parse))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let fx_tag = self.effects_val.tag();
                        let tag = if was_failed && !fx_tag.is_fired() && same_engine {
                            fx_tag
                        } else {
                            fx_tag.or_fired()
                        };
                        self.effects_val.clear_dirty();
                        self.engine = Some(eng);
                        self.create.mark_failed();
                        let v = e.into_error();
                        self.last_err = Some(v.clone());
                        return self.out.set(TagValue::tagged(v, tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            let input_changed =
                !same_engine || level_changed(eng_tag) || fx_changed || any_dirty;
            if !self.create.should_try(self.out.tag().is_bottom(), input_changed) {
                return self.out.ride();
            }
            let (Some(vol), Some(fade_spec)) =
                (self.volume.copied(), self.fade.get().cloned())
            else {
                return self.out.ride();
            };
            if !fx_ready {
                return self.out.ride();
            }
            self.clear_dirty();
            self.engine = Some(eng.clone());
            let tag = if all_tag.is_fired() || fx_changed || !was_failed {
                all_tag.or_fired()
            } else {
                all_tag
            };
            let created = (|| -> Result<SendValue, AudioError> {
                let db = validate_db(vol)?;
                fade_spec.resolve(&eng.inner)?;
                let mut builder = SendTrackBuilder::new().volume(db);
                self.effects.build_into(
                    ctx,
                    self.top_id,
                    eng.inner.sample_rate,
                    &mut builder,
                )?;
                let handle = match eng.inner.add_send_track(builder) {
                    Ok(h) => h,
                    Err(e) => {
                        self.effects.demote_to_pending();
                        return Err(e);
                    }
                };
                let id = handle.id();
                self.custom_poll.sync(ctx, &eng.inner, &self.effects);
                Ok(SendValue {
                    inner: Arc::new(SendInner {
                        id,
                        handle: Mutex::new(handle),
                        engine: eng.inner.clone(),
                    }),
                })
            })();
            return match created {
                Ok(sv) => {
                    self.send = Some(sv.clone());
                    self.create.clear();
                    self.last_err = None;
                    self.out.set(TagValue::tagged(Value::from(sv), tag))
                }
                Err(e) => {
                    self.create.mark_failed();
                    let v = e.into_error();
                    self.last_err = Some(v.clone());
                    self.out.set(TagValue::tagged(v, tag))
                }
            };
        }

        if let Some(sv) = self.send.as_ref() {
            let err = apply_live_bus(
                ctx,
                self.top_id,
                &sv.inner.engine,
                &mut self.fade,
                &mut self.effects,
                &mut self.effects_val,
                None,
                &mut self.volume,
                |db, tw| sv.inner.handle.lock().set_volume(db, tw),
                None,
            );
            self.custom_poll.sync(ctx, &sv.inner.engine, &self.effects);
            return finish_bus_output(
                &mut self.out,
                &mut self.last_err,
                err,
                |prev| {
                    bus_standing_error(
                        prev,
                        &sv.inner.engine,
                        &self.volume,
                        &self.fade,
                        &self.effects,
                        None,
                    )
                },
                all_tag,
                Some(eng_tag),
                || Value::from(sv.clone()),
            );
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.custom_poll.release(ctx);
        self.effects.release(ctx, self.top_id);
        self.create.clear();
        self.last_err = None;
        self.send = None;
        self.engine = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.custom_poll.stop(ctx);
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.custom_poll.stop(ctx);
        self.effects.release(ctx, self.top_id);
        self.create.clear();
        self.last_err = None;
        self.send = None;
        self.engine = None;
        self.volume.reset();
        self.fade.reset();
        self.effects_val.reset();
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct MockRender {
    out: TagValue,
}

impl MockRender {
    fn new() -> Self {
        Self { out: TagValue::phantom() }
    }
}

impl BuiltIn for MockRender {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_mock_render::NAME;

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
        if from.len() != crate::sig::audio_mock_render::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for MockRender {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_mock_render::index as a;
        let (eng_v, eng_tag) = read_arg(ctx, &mut from[a::engine]);
        let (frames_v, frames_tag) = read_arg(ctx, &mut from[a::frames]);
        let tag = eng_tag.join(frames_tag);
        if tag.is_bottom() {
            return self.out.set_bottom_as(tag);
        }
        if !tag.is_fired() {
            return self.out.ride();
        }
        let (Some(Value::Abstract(a)), Some(Value::U32(frames))) = (eng_v, frames_v)
        else {
            return self.out.ride();
        };
        let Some(eng) = a.downcast_ref::<EngineValue>() else {
            return self.out.ride();
        };
        if frames > MAX_MOCK_RENDER_FRAMES {
            let err = AudioError::msg(format_compact!(
                "mock_render frames ({frames}) exceeds maximum ({MAX_MOCK_RENDER_FRAMES})"
            ));
            return self.out.set(TagValue::tagged(err.into_error(), tag));
        }
        let mut raw: LPooled<Vec<f32>> = LPooled::take();
        {
            let mut mgr = eng.inner.manager.lock();
            let Manager::Mock(mgr) = &mut *mgr else {
                let err = AudioError::static_msg(literal!(
                    "mock_render requires an engine opened with `Mock(sample_rate)"
                ));
                return self.out.set(TagValue::tagged(err.into_error(), tag));
            };
            mgr.backend_mut()
                .render(frames as usize, &mut raw, || eng.inner.reconcile_pauses());
        }
        {
            let listeners = eng.inner.mock_listeners.lock();
            for &id in listeners.iter() {
                ctx.rt.set_var(id, Value::Null);
            }
        }
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        vals.reserve(frames as usize);
        for pair in raw.chunks_exact(2) {
            vals.push(rep::tuple([
                Value::F64(pair[0] as f64),
                Value::F64(pair[1] as f64),
            ]));
        }
        let arr = Value::Array(ValArray::from_iter_exact(vals.drain(..)));
        self.out.set(TagValue::tagged(arr, tag))
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}
