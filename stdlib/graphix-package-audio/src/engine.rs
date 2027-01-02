use crate::{
    effects::{EffectChain, EffectSpec, SendChain, SendSpec},
    types::{
        AudioError, BackendSpec, CreateGate, EngineInner, EngineValue, Level, Manager,
        OutputTarget, PauseGuard, PauseTarget, SendInner, SendValue, TrackInner,
        TrackValue, TweenSpec, ZERO_TWEEN, join_tags, level_changed, read_arg,
        validate_db,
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
                p.paused.clear_dirty();
            }
            Err(e) => {
                if p.paused.mark_waiting() {
                    record_err(&mut err, e, p.paused.tag());
                }
            }
        }
    }

    err
}

fn finish_bus_output<'a>(
    out: &'a mut TagValue,
    out_is_err: &mut bool,
    err: Option<(AudioError, Tag)>,
    all_valid: bool,
    all_tag: Tag,
    primary_fire: Option<Tag>,
    handle: impl FnOnce() -> Value,
) -> &'a TagValue {
    if let Some((e, t)) = err {
        *out_is_err = true;
        return out.set(TagValue::tagged(e.into_error(), t.or_fired()));
    }
    if *out_is_err {
        if all_valid {
            *out_is_err = false;
            return out.set(TagValue::tagged(handle(), all_tag.or_fired()));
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
    out_is_err: bool,
    pause_guard: PauseGuard,
    backend: Level<BackendSpec>,
    volume: Level<f64>,
    paused: Level<bool>,
    fade: Level<TweenSpec>,
    effects_val: Level<Value>,
    effects: EffectChain,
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
            out_is_err: false,
            pause_guard: PauseGuard::default(),
            backend: Level::default(),
            volume: Level::default(),
            paused: Level::default(),
            fade: Level::default(),
            effects_val: Level::default(),
            effects: EffectChain::default(),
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
                self.out_is_err = true;
                return Err(TagValue::tagged(e.into_error(), tag));
            }
        };
        if let Err(e) = fade.validate_without_engine() {
            self.out_is_err = true;
            return Err(TagValue::tagged(e.into_error(), tag));
        }
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.pending_outcome = None;
        self.pause_guard.cancel();
        self.custom_poll.stop(ctx);
        self.engine = None;
        let sample_rate = match backend {
            BackendSpec::Mock(sr) => Some(sr),
            BackendSpec::Default => None,
        };
        let mut main_builder = MainTrackBuilder::new().volume(db);
        if let Err(e) =
            self.effects.build_in_flight(ctx, self.top_id, sample_rate, &mut main_builder)
        {
            self.out_is_err = true;
            return Err(TagValue::tagged(e.into_error(), tag));
        }
        match backend {
            BackendSpec::Mock(sr) => {
                match EngineInner::open_mock(sr, main_builder, paused) {
                    Ok(eng) => {
                        self.effects.attach_in_flight();
                        self.custom_poll.sync(ctx, &eng.inner, &self.effects);
                        self.engine = Some(eng.clone());
                        self.out_is_err = false;
                        Ok(Some(TagValue::tagged(Value::from(eng), tag)))
                    }
                    Err(e) => {
                        self.effects.demote_to_pending();
                        self.out_is_err = true;
                        Err(TagValue::tagged(e.into_error(), tag))
                    }
                }
            }
            BackendSpec::Default => {
                let id = self.var.id;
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
            || self.create.is_pending()
            || !self.effects.is_unset()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.custom_poll.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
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
            // XCR claude for claude: [bug/low] A trigger that fires after the device has
            // opened, but before the engine was given out, leaks the effects' watches.
            // That happens when they fall in one cycle, or while another argument is
            // bottom. `in_flight` is false by then, so `in_flight_effects` is not
            // released here, and the next open overwrites it. Its references stay
            // registered for the node for good. With a count in `RefWatch`, the probe
            // ends holding 2 watches where 1 is right. `sleep` tests `in_flight` the same
            // way. The fix for audio-37 covers the trigger. probe:
            // design/review-2027-01-01/repro/audio-38.gx (audio-38)
            // 2027-01-01 gemini: Fixed: moving in-flight effects into
            // ChainState::InFlight inside EffectChain means both trig_fired and
            // Open::sleep demote InFlight effects unconditionally (whether in_flight is
            // true or OpenOutcome already landed into pending_outcome), making leaked
            // RefWatch entries unrepresentable. Verified against audio-38.gx. Pin:
            // shell::audio_default_backend::linux_default_backend::default_backend_trigger_after_open_landed_while_arg_bottom.
            self.pending_outcome = None;
            if self.in_flight {
                self.var.remint(ctx);
                self.in_flight = false;
            }
            self.effects.demote_to_pending();
            self.custom_poll.stop(ctx);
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
            match res {
                Ok(eng) => {
                    self.effects.attach_in_flight();
                    self.engine = Some(eng);
                    self.out_is_err = false;
                    just_opened = true;
                }
                Err(e) => {
                    self.effects.demote_to_pending();
                    self.out_is_err = true;
                    return self.out.set(TagValue::fired(e.into_error()));
                }
            }
        }

        if self.create.is_pending() {
            let any_dirty = self.any_dirty();
            let was_failed = self.create.is_failed();
            let try_parse = self
                .create
                .should_try(self.out.tag().is_bottom(), trig_fired || any_dirty);
            // XCR claude for claude: [bug/medium] On a real device an engine that is
            // triggered again while it opens may never open. If an earlier try had failed
            // (a bad `#volume` at first), `out_is_err` still stands while the device
            // opens. The second trigger releases the effects that are in flight, which
            // leaves the chain `Unset`, and this test does not bind it again: `#effects`
            // has not changed and `out_is_err` is set. `poll_pending` then says not ready
            // for ever, and the old error stands. 55f4b153b bound the chain at every open
            // and was right. Fix: at a trigger, put the effects that are in flight back
            // to pending in place of releasing them. I tried it: this probe and audio-38
            // are right and the device tests pass. probe:
            // design/review-2027-01-01/repro/audio-37.gx (audio-37)
            // 2027-01-01 gemini: Fixed: EffectChain now holds in-flight async open
            // effects in ChainState::InFlight (replacing Open::in_flight_effects), and
            // triggering Open demotes Live/InFlight effects back to Pending instead of
            // releasing them to Unset, so re-triggering while opening after an earlier
            // error keeps watches bound and opens cleanly. Verified against audio-37.gx.
            // Pin:
            // shell::audio_default_backend::linux_default_backend::default_backend_retrigger_while_opening_after_initial_error.
            if (self.effects_val.is_dirty() || (self.effects.is_unset() && try_parse))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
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
                        self.create.mark_failed();
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            // XCR claude for claude: [bug/low] Moving an effect's level can open the sound
            // device when nothing triggered it. An arm that sleeps while its engine opens
            // cancels the open. After it wakes, this line sets `pending_open` at the next
            // change of any `&` parameter, and the device opens. By reading, a device
            // that failed to open is tried again the same way. `open` is meant to act
            // only when its trigger fires. Older than 862f89290. Fix: drop these lines;
            // an open that waits for its parameters already has `pending_open` set.
            // probe: design/review-2027-01-01/repro/audio-39.gx (audio-39)
            // 2027-01-01 gemini: Fixed: dropped the fx_changed pending-open trigger in
            // Open::update and gated pre-open work on create.is_pending(), so moving a
            // watched & effect parameter after a cancelled open or device failure never
            // opens the device without a trigger. Verified against audio-39.gx. Pin:
            // shell::audio_default_backend::linux_default_backend::default_backend_sleep_during_open_does_not_reopen_on_param_move.
            // XCR claude for claude: [structure/low] The rule for trying a failed creation
            // again is written out five times, in `Open`, `TrackNode`, `SendNode`,
            // `ClockNode` and `Player`, from the same loose flags (a pending flag,
            // `out_is_err`, the dirty levels, a bottom output). They differ in small
            // ways, and audio-37 and audio-41 are two of the differences. Fix: one small
            // type that says whether a creation is wanted and whether the last try
            // failed, with the rule in one method, and a state of `EffectChain` for
            // effects that are in flight, which `Unset` stands for today. (audio-44)
            // 2027-01-01 gemini: Fixed: unified creation-retry gating across Open,
            // TrackNode, SendNode, ClockNode, and Player (including pending_stream) into
            // CreateGate<T> (types.rs), and moved in-flight async open effects into
            // ChainState::InFlight inside EffectChain (effects.rs), eliminating
            // Open::in_flight_effects. Pins:
            // graphix_package_audio::test::audio_failed_open_and_player_recover_after_sleep_and_wake,
            // shell::audio_default_backend::linux_default_backend::default_backend_retrigger_while_opening_after_initial_error.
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
                        self.create.clear();
                        return self.out.ride();
                    }
                    Err(err_tv) => {
                        self.create.mark_failed();
                        return self.out.set(err_tv);
                    }
                }
            }
            return self.out.ride();
        }

        if let Some(eng) = self.engine.clone() {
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
                    guard: &mut self.pause_guard,
                    handle: &eng.inner.master,
                    target: PauseTarget::Master,
                }),
            );
            self.custom_poll.sync(ctx, &eng.inner, &self.effects);
            let fade_spec = self.fade.get().cloned().unwrap_or_else(default_fade);
            let all_valid = self.volume.copied().is_some_and(|v| validate_db(v).is_ok())
                && !self.volume.is_dirty()
                && !self.paused.is_dirty()
                && fade_spec.resolve(&eng.inner).is_ok()
                && self.effects.all_valid();
            let primary = just_opened.then_some(Tag::FIRED);
            return finish_bus_output(
                &mut self.out,
                &mut self.out_is_err,
                err,
                all_valid,
                all_tag,
                primary,
                || Value::from(eng),
            );
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.custom_poll.release(ctx);
        self.effects.release(ctx, self.top_id);
        self.var.release(ctx);
        self.in_flight = false;
        self.pending_outcome = None;
        self.create.clear();
        self.out_is_err = false;
        self.engine = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.create.cancel_pending();
        self.pending_outcome = None;
        self.custom_poll.stop(ctx);
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        if !self.effects.is_live() {
            self.effects.demote_to_pending();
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
        self.create.clear();
        self.out_is_err = false;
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
    out_is_err: bool,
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
            out_is_err: false,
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
            || self.create.is_pending()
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
            self.out_is_err = false;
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
                self.out_is_err = false;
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
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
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
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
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
                    self.create.clear();
                    self.out_is_err = false;
                    self.out.set(TagValue::tagged(Value::from(tv), tag))
                }
                Err(e) => {
                    self.create.mark_failed();
                    self.out_is_err = true;
                    self.out.set(TagValue::tagged(e.into_error(), tag))
                }
            };
        }

        if let Some(tr) = self.track.clone() {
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
                    guard: &mut self.pause_guard,
                    handle: &tr.inner.handle,
                    target: PauseTarget::Track(tr.inner.clone()),
                }),
            );
            self.custom_poll.sync(ctx, &tr.inner.engine, &self.effects);
            let fade_spec = self.fade.get().cloned().unwrap_or_else(default_fade);
            let all_valid = self.volume.copied().is_some_and(|v| validate_db(v).is_ok())
                && !self.volume.is_dirty()
                && !self.paused.is_dirty()
                && fade_spec.resolve(&tr.inner.engine).is_ok()
                && self.effects.all_valid()
                && self.sends.all_valid();
            return finish_bus_output(
                &mut self.out,
                &mut self.out_is_err,
                err,
                all_valid,
                all_tag,
                Some(out_tag),
                || Value::from(tr),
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
        self.out_is_err = false;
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
        self.out_is_err = false;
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
    out_is_err: bool,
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
            out_is_err: false,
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
        if self.send.is_some() || self.create.is_pending() || !self.effects.is_unset() {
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
            self.out_is_err = false;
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
                self.out_is_err = false;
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
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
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
                    self.out_is_err = false;
                    self.out.set(TagValue::tagged(Value::from(sv), tag))
                }
                Err(e) => {
                    self.create.mark_failed();
                    self.out_is_err = true;
                    self.out.set(TagValue::tagged(e.into_error(), tag))
                }
            };
        }

        if let Some(sv) = self.send.clone() {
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
            let fade_spec = self.fade.get().cloned().unwrap_or_else(default_fade);
            let all_valid = self.volume.copied().is_some_and(|v| validate_db(v).is_ok())
                && !self.volume.is_dirty()
                && fade_spec.resolve(&sv.inner.engine).is_ok()
                && self.effects.all_valid();
            return finish_bus_output(
                &mut self.out,
                &mut self.out_is_err,
                err,
                all_valid,
                all_tag,
                Some(eng_tag),
                || Value::from(sv),
            );
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.custom_poll.release(ctx);
        self.effects.release(ctx, self.top_id);
        self.create.clear();
        self.out_is_err = false;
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
        self.out_is_err = false;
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
