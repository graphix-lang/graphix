use crate::{
    effects::{EffectChain, EffectSpec, LiveEffect, SendChain, SendSpec},
    types::{
        AudioError, BackendSpec, EngineInner, EngineValue, Level, Manager, OutputTarget,
        PauseGuard, PauseTarget, SendInner, SendValue, TrackInner, TrackValue, TweenSpec,
        ZERO_TWEEN, join_tags, level_changed, read_arg, validate_db,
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

// XCR claude for claude: [test-gap/high] No test opens the `Default` backend, so `cargo
// xtest` passes while no program can play a sound on a real device (audio-26). Three
// fixes of 68b719515 run only there and have no test either (a pause polled too early,
// a decode error in a looping stream, `#effects` changed while the device opens); I
// checked those by hand. It needs no sound card: with `ALSA_CONFIG_PATH` naming
// design/review-2027-01-01/repro/audio-null-device.conf, `Default` opens a null device.
// Fix: a shell test, Linux only, that runs a few programs that way: open and play,
// pause and resume, `#effects` changed while opening, and a looping stream that is cut
// short. (audio-34)
// 2027-01-01 gemini: Fixed: added Linux ALSA null-device shell test suite
// graphix-shell/tests/shell/audio_default_backend.rs covering Default
// open+track+play+player, pause/resume and unpause-then-pause, #effects mutated while
// opening, and a looping truncated stream reporting a mid-stream decode error via
// STREAM_ERROR_POLL_INTERVAL.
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

// XCR claude for claude: [bug/high] A level that changes while another argument is
// bottom is never applied. `Open`, `TrackNode`, `SendNode`, `ClockNode` and `Player`
// store the new value and return bottom, and when the other argument comes back this
// level's tag is quiet, so nothing sends it to kira: a track told -20 dB still plays at
// 0 dB, a paused player plays on, a started clock stands still. All three worked before
// 68b719515. A bad `#fade` does the same: the levels and `&` parameters that fire
// meanwhile are dropped, and since `ParamWatch::bad` is only cleared by another fire of
// that parameter, the handle does not come back when the fade is good again (that half
// is older). Fix: keep, with each level, whether it still has to be applied; set that
// when it changes and clear it only when kira has taken it. One small type holding the
// value and that flag would serve every level. probe:
// design/review-2027-01-01/repro/audio-28-track.gx, audio-28-player.gx,
// audio-28-clock.gx, audio-28-bad-fade.gx (audio-28)
// 2027-01-01 gemini: Fixed: introduced types::Level<T> and ParamWatch::dirty with
// validate-before-tween ApplyParamOutcome across Open, TrackNode, SendNode, ClockNode,
// Player, EffectChain, and SendChain (plus dynamic cell tracking in RefWatch::poll),
// clearing dirty only once Kira accepts the update or the value itself fails
// validation; Player::effective_status also reflects immediate-fade pending state on
// recovery/restoration. Pin:
// graphix_package_audio::test::audio_levels_changed_while_arg_bottom_or_fade_bad_apply_on_recovery.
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

    // XCR claude for claude: [bug/low] An invalid `#effects` or `#sends` array is
    // forgotten at the next update. An error from `parse_array` (a send listed twice,
    // effects nested too deep) never reaches the chain, so `struct_bad` is not set,
    // `all_valid` is true, and the handle comes back while the argument is still wrong.
    // Before 68b719515 the error stood. Fix: mark the chain bad for these too. probe:
    // design/review-2027-01-01/repro/audio-33.gx (audio-33)
    // 2027-01-01 gemini: Fixed: added EffectChain::set_spec_value and
    // SendChain::set_spec_value so parse_array errors set struct_bad = true and keep
    // the bus in error across unrelated updates until the array becomes valid again.
    // Pin:
    // graphix_package_audio::test::invalid_effects_or_sends_parse_error_stands_on_unrelated_update.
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

    // XCR claude for claude: [bug/medium] A live parameter that goes out of range
    // once takes the handle away for good. This return and those beside it set
    // the node's output to the error. When the parameter is valid again the
    // update ends in `ride()`, so the error stands, `track(..)$` stays bottom,
    // and a later `play(tr, ..)` does nothing, while the bus itself runs on.
    // `Open`, `ClockNode` (`#speed`) and `Player` (its status) do the same, and
    // `SendNode` by reading. Only a fire of the output or engine argument brings
    // the handle back. audio.md says a refused change keeps the running bus
    // intact. Fix: while `self.track` stands and the output is an error, give the
    // handle again at the first update where every parameter is valid. probe:
    // design/review-2027-01-01/repro/audio-05-track.gx, audio-05-open.gx,
    // audio-05-clock.gx, audio-05-player.gx (audio-05)
    // 2027-01-01 gemini: Fixed: Open, TrackNode, SendNode, ClockNode, and Player
    // track out_is_err and ParamWatch::bad / struct_bad and automatically restore
    // the live handle or status as soon as all arguments and watched refs become
    // valid again. Pin:
    // lib_tests::audio::audio_live_param_recovery_restores_handles_and_status.
    // 2027-01-01 claude: Partly fixed in 68b719515: a live track, clock or player
    // whose level or & parameter goes out of range and comes back gives its
    // handle or status again. Two cases remain. An engine or a player whose level
    // is bad when it is created never recovers: Open::launch_open and Player
    // answer the error, and nothing tries again when the level becomes valid,
    // though TrackNode does (audio-05-born-bad.gx). And when #trigger fires while
    // the volume is bad, the recovery hands back the old engine with its effects
    // still demoted, so writes to their references do nothing, and the open that
    // was asked for never happens (audio-05-reopen.gx). Fix: leave pending_open,
    // or the player's pending source, set until the open is really made.
    // 2027-01-01 gemini: Fixed remaining born-bad and reopen cases:
    // Open::pending_open, TrackNode::pending_create, SendNode::pending_create,
    // ClockNode::pending_create, and Player::pending_source now stay set until
    // creation actually succeeds (gated against redundant retries on quiet cycles
    // by should_try), so born-bad nodes and retriggered opens with bad levels
    // recover and open cleanly once fixed. Pin:
    // lib_tests::audio::audio_born_bad_and_retrigger_while_bad_recover.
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
                Err(e) => record_err(&mut err, e, volume.tag()),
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
            Err(e) => record_err(&mut err, e, p.paused.tag()),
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
    // XCR claude for claude: [bug/critical] On a real device the opened engine never
    // fires, so nothing plays. `Open` is bottom until the device is open, so this
    // branch answers before `primary_fire` is looked at, with the tag of arguments that
    // fired cycles ago: the handle arrives quietly. In the probe the track, both
    // `play`s and the player on a new engine all stay bottom; before 68b719515 all four
    // worked. `Mock` opens in the trigger's own cycle and takes another path, so no
    // test sees it. Fix: look at `primary_fire` before this test. I tried it: the track
    // and the player then work, and the two `play`s still stay silent, which is
    // audio-27, so a real device needs both. probe:
    // design/review-2027-01-01/repro/audio-26-real-device.gx (its first lines say how
    // to run it without a sound card) (audio-26)
    // 2027-01-01 gemini: Fixed: finish_bus_output (and ClockNode) now checks
    // primary_fire (Tag::FIRED on async open landing) before out.tag().is_bottom() so a
    // Default-backend engine fires its handle when it opens. Pin: graphix_shell
    // audio_default_backend::linux_default_backend::default_backend_open_track_play_and_player.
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
    in_flight_effects: Option<Vec<LiveEffect>>,
    pending_outcome: Option<Result<EngineValue, AudioError>>,
    pending_open: bool,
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
            in_flight_effects: None,
            pending_outcome: None,
            pending_open: false,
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

    fn release_in_flight_effects(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(live) = self.in_flight_effects.take() {
            let mut tmp = EffectChain::default();
            tmp.attach_live(live);
            tmp.release(ctx, self.top_id);
        }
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
            self.release_in_flight_effects(ctx);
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
        let live_effects = match self.effects.build_detached(
            ctx,
            self.top_id,
            sample_rate,
            &mut main_builder,
        ) {
            Ok(live) => live,
            Err(e) => {
                self.out_is_err = true;
                return Err(TagValue::tagged(e.into_error(), tag));
            }
        };
        match backend {
            BackendSpec::Mock(sr) => {
                match EngineInner::open_mock(sr, main_builder, paused) {
                    Ok(eng) => {
                        self.effects.attach_live(live_effects);
                        self.custom_poll.sync(ctx, &eng.inner, &self.effects);
                        self.engine = Some(eng.clone());
                        self.out_is_err = false;
                        Ok(Some(TagValue::tagged(Value::from(eng), tag)))
                    }
                    Err(e) => {
                        self.effects.attach_live(live_effects);
                        self.effects.demote_to_pending();
                        self.out_is_err = true;
                        Err(TagValue::tagged(e.into_error(), tag))
                    }
                }
            }
            BackendSpec::Default => {
                let id = self.var.id;
                self.in_flight = true;
                self.in_flight_effects = Some(live_effects);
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
            || self.pending_open
            || !self.effects.is_unset()
            || self.in_flight_effects.is_some()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.custom_poll.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
        if let Some(live) = &self.in_flight_effects {
            for e in live {
                e.refs(refs);
            }
        }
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
            self.pending_open = true;
            self.pending_outcome = None;
            if self.in_flight {
                self.var.remint(ctx);
                self.in_flight = false;
                self.release_in_flight_effects(ctx);
            }
            if self.effects.is_live() {
                self.effects.demote_to_pending();
            }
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

        if self.in_flight && !self.pending_open {
            return self.out.ride();
        }

        let mut just_opened = false;
        if !self.pending_open
            && let Some(res) = self.pending_outcome.take()
        {
            let in_flight_fx = self.in_flight_effects.take();
            match res {
                Ok(eng) => {
                    if let Some(live) = in_flight_fx {
                        self.effects.release(ctx, self.top_id);
                        self.effects.attach_live(live);
                    }
                    self.engine = Some(eng);
                    self.out_is_err = false;
                    just_opened = true;
                }
                Err(e) => {
                    if let Some(live) = in_flight_fx {
                        self.effects.release(ctx, self.top_id);
                        self.effects.attach_live(live);
                        self.effects.demote_to_pending();
                    }
                    self.out_is_err = true;
                    return self.out.set(TagValue::fired(e.into_error()));
                }
            }
        }

        if self.pending_open || self.engine.is_none() {
            let any_dirty = self.any_dirty();
            if (self.effects_val.is_dirty()
                || (self.effects.is_unset() && !self.out_is_err))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let tag = self.effects_val.tag().or_fired();
                        self.effects_val.clear_dirty();
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            if fx_changed && self.engine.is_none() {
                self.pending_open = true;
            }
            let should_try = !self.out_is_err
                || self.out.tag().is_bottom()
                || trig_fired
                || fx_changed
                || any_dirty;
            if self.pending_open
                && fx_ready
                && should_try
                && let (Some(backend), Some(vol), Some(paused), Some(fade)) = (
                    self.backend.copied(),
                    self.volume.copied(),
                    self.paused.copied(),
                    self.fade.get().cloned(),
                )
            {
                self.clear_dirty();
                match self.launch_open(
                    ctx,
                    backend,
                    vol,
                    paused,
                    &fade,
                    all_tag.or_fired(),
                ) {
                    Ok(Some(tv)) => {
                        self.pending_open = false;
                        return self.out.set(tv);
                    }
                    Ok(None) => {
                        self.pending_open = false;
                        return self.out.ride();
                    }
                    Err(err_tv) => return self.out.set(err_tv),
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
        self.release_in_flight_effects(ctx);
        self.var.release(ctx);
        self.in_flight = false;
        self.pending_outcome = None;
        self.pending_open = false;
        self.out_is_err = false;
        self.engine = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pending_open = false;
        self.pending_outcome = None;
        self.custom_poll.stop(ctx);
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
            self.release_in_flight_effects(ctx);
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
        self.release_in_flight_effects(ctx);
        self.pending_open = false;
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
    pending_create: bool,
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
            pending_create: false,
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
            || self.pending_create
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
            self.pending_create = true;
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
                self.pending_create = true;
                self.effects.demote_to_pending();
                self.sends.demote_to_pending();
            }
            if level_changed(out_tag) || any_dirty {
                self.pending_create = true;
            }
            if (!same_parent
                || self.effects_val.is_dirty()
                || (self.effects.is_unset() && !self.out_is_err))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let tag = self.effects_val.tag().or_fired();
                        self.effects_val.clear_dirty();
                        self.parent = Some(parent);
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
                    }
                }
            }
            if (!same_parent
                || self.sends_val.is_dirty()
                || (self.sends.is_unset() && !self.out_is_err))
                && let Some(v) = self.sends_val.get()
            {
                match SendSpec::parse_array(v) {
                    Ok(specs) => {
                        self.sends.reset_to_pending(ctx, self.top_id, &specs);
                        self.sends_val.clear_dirty();
                    }
                    Err(e) => {
                        let tag = self.sends_val.tag().or_fired();
                        self.sends_val.clear_dirty();
                        self.parent = Some(parent);
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            let (sends_ready, sends_changed) = self.sends.poll_pending(ctx, self.top_id);
            if fx_changed || sends_changed {
                self.pending_create = true;
            }
            let should_try = !self.out_is_err
                || self.out.tag().is_bottom()
                || !same_parent
                || level_changed(out_tag)
                || fx_changed
                || sends_changed
                || any_dirty;
            if !self.pending_create || !should_try {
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
            let tag = all_tag.or_fired();
            let db = match validate_db(vol) {
                Ok(db) => db,
                Err(e) => {
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            };
            if let Err(e) = fade_spec.resolve(parent.engine()) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            let builder =
                TrackBuilder::new().volume(db).sound_capacity(256).sub_track_capacity(64);
            let mut builder = match self.sends.apply_to_builder(builder, parent.engine())
            {
                Ok(b) => b,
                Err(e) => {
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            };
            if let Err(e) = self.effects.build_into(
                ctx,
                self.top_id,
                parent.engine().sample_rate,
                &mut builder,
            ) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            match parent.add_sub_track(builder) {
                Ok(mut handle) => {
                    if paused {
                        handle.pause(ZERO_TWEEN);
                    }
                    self.sends.mark_live();
                    self.custom_poll.sync(ctx, parent.engine(), &self.effects);
                    let tv = TrackValue {
                        inner: Arc::new(TrackInner {
                            handle: Mutex::new(handle),
                            engine: parent.engine().clone(),
                        }),
                    };
                    self.track = Some(tv.clone());
                    self.pending_create = false;
                    self.out_is_err = false;
                    return self.out.set(TagValue::tagged(Value::from(tv), tag));
                }
                Err(e) => {
                    self.effects.demote_to_pending();
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            }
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
        self.pending_create = false;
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
        self.pending_create = false;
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
    pending_create: bool,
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
            pending_create: false,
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
        if self.send.is_some() || self.pending_create || !self.effects.is_unset() {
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
            self.pending_create = true;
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
                self.pending_create = true;
                self.effects.demote_to_pending();
            }
            if level_changed(eng_tag) || any_dirty {
                self.pending_create = true;
            }
            if (!same_engine
                || self.effects_val.is_dirty()
                || (self.effects.is_unset() && !self.out_is_err))
                && let Some(v) = self.effects_val.get()
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        self.effects_val.clear_dirty();
                    }
                    Err(e) => {
                        let tag = self.effects_val.tag().or_fired();
                        self.effects_val.clear_dirty();
                        self.engine = Some(eng);
                        self.out_is_err = true;
                        return self.out.set(TagValue::tagged(e.into_error(), tag));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            if fx_changed {
                self.pending_create = true;
            }
            let should_try = !self.out_is_err
                || self.out.tag().is_bottom()
                || !same_engine
                || level_changed(eng_tag)
                || fx_changed
                || any_dirty;
            if !self.pending_create || !should_try {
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
            let tag = all_tag.or_fired();
            let db = match validate_db(vol) {
                Ok(db) => db,
                Err(e) => {
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            };
            if let Err(e) = fade_spec.resolve(&eng.inner) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            let mut builder = SendTrackBuilder::new().volume(db);
            if let Err(e) = self.effects.build_into(
                ctx,
                self.top_id,
                eng.inner.sample_rate,
                &mut builder,
            ) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            match eng.inner.add_send_track(builder) {
                Ok(handle) => {
                    let id = handle.id();
                    self.custom_poll.sync(ctx, &eng.inner, &self.effects);
                    let sv = SendValue {
                        inner: Arc::new(SendInner {
                            id,
                            handle: Mutex::new(handle),
                            engine: eng.inner.clone(),
                        }),
                    };
                    self.send = Some(sv.clone());
                    self.pending_create = false;
                    self.out_is_err = false;
                    return self.out.set(TagValue::tagged(Value::from(sv), tag));
                }
                Err(e) => {
                    self.effects.demote_to_pending();
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            }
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
        self.pending_create = false;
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
        self.pending_create = false;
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
