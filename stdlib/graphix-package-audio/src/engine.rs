use crate::{
    effects::{EffectChain, EffectSpec, LiveEffect, SendChain, SendSpec},
    types::{
        AudioError, BackendSpec, EngineInner, EngineValue, Manager, OutputTarget,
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

/// Max frames a single `mock_render` call may materialize into a Graphix array.
const MAX_MOCK_RENDER_FRAMES: u32 = 4_800_000;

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
    paused: Option<bool>,
    tag: Tag,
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
    fade_spec: &TweenSpec,
    fade_tag: Tag,
    effects: &mut EffectChain,
    fx_v: Option<&Value>,
    fx_tag: Tag,
    mut sends: Option<(&mut SendChain, &Mutex<TrackHandle>, Option<&Value>, Tag)>,
    volume: Option<f64>,
    vol_tag: Tag,
    apply_vol: impl FnOnce(Decibels, Tween),
    pause: Option<BusPause<'_>>,
) -> Option<(AudioError, Tag)> {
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

    // XCR claude for claude: [bug/medium] An invalid `#fade` fires an error at
    // every update, whether or not an input fired, which design/organic_firing.md
    // forbids. The fade is resolved each time the node runs, and a failure is
    // given as `TagValue::fired`. In the probe the track's result fires 11 times
    // while a clock in the same statement ticks 10; with a valid fade it fires
    // once. `SendNode` and `Open` have the same lines. Creation takes a bad fade
    // without a word (`_fade`), so the first result is a good handle and the
    // error comes later. Fix: validate the fade at creation and when it fires,
    // and resolve it only where a tween is about to be used. probe:
    // design/review-2027-01-01/repro/audio-10.gx (audio-10)
    // 2027-01-01 gemini: Fixed: validate #fade with
    // TweenSpec::validate_without_engine at creation and when changed across
    // Open, TrackNode, SendNode, ClockNode, and Player, and resolve #fade lazily
    // only when a command actually needs a Tween. Pin:
    // graphix_package_audio::test::invalid_fade_refused_at_creation_and_fires_once.
    if level_changed(fade_tag)
        && let Err(e) = get_tween()
    {
        record_err(&mut err, e, fade_tag);
    }

    if level_changed(fx_tag)
        && let Some(v) = fx_v
        && let Err(e) = EffectSpec::parse_array(v)
            .and_then(|specs| effects.set_spec(ctx, top_id, &specs, &mut get_tween))
    {
        record_err(&mut err, e, fx_tag);
    }

    if let Some((send_chain, track_handle, sends_v, sends_tag)) = sends.as_mut()
        && level_changed(*sends_tag)
        && let Some(v) = *sends_v
        && let Err(e) = SendSpec::parse_array(v).and_then(|specs| {
            send_chain.set_spec(ctx, top_id, &specs, Some(track_handle), &mut get_tween)
        })
    {
        record_err(&mut err, e, *sends_tag);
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
    if let Err(e) = effects.poll_live(ctx, top_id, &mut get_tween) {
        record_err(&mut err, e, Tag::FIRED);
    }

    if let Some((send_chain, track_handle, _, _)) = sends
        && let Err(e) = send_chain.poll_live(ctx, top_id, track_handle, &mut get_tween)
    {
        record_err(&mut err, e, Tag::FIRED);
    }

    if level_changed(vol_tag)
        && let Some(vol) = volume
    {
        match validate_db(vol).and_then(|db| Ok((db, get_tween()?))) {
            Ok((db, tw)) => apply_vol(db, tw),
            Err(e) => record_err(&mut err, e, vol_tag),
        }
    }

    if let Some(p) = pause
        && level_changed(p.tag)
        && let Some(paused) = p.paused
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
            }
            Err(e) => record_err(&mut err, e, p.tag),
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
    if out.tag().is_bottom() {
        return out.set(TagValue::tagged(handle(), all_tag.firing()));
    }
    if let Some(t) = primary_fire
        && t.is_fired()
    {
        return out.set(TagValue::tagged(handle(), t));
    }
    out.ride()
}

#[derive(Debug)]
struct OpenOutcome(Mutex<Option<Result<EngineValue, AudioError>>>);

impl CustomBuiltinType for OpenOutcome {}

#[derive(Debug)]
pub(crate) struct Open {
    var: RtVar,
    top_id: ExprId,
    engine: Option<EngineValue>,
    in_flight: bool,
    in_flight_effects: Option<Vec<LiveEffect>>,
    in_flight_pending_fx: Option<Result<Vec<EffectSpec>, AudioError>>,
    pending_open: bool,
    out_is_err: bool,
    pause_guard: PauseGuard,
    backend: Option<BackendSpec>,
    volume: Option<f64>,
    paused: Option<bool>,
    fade: Option<TweenSpec>,
    effects: EffectChain,
    out: TagValue,
}

impl Open {
    fn new(var: RtVar, top_id: ExprId) -> Self {
        Self {
            var,
            top_id,
            engine: None,
            in_flight: false,
            in_flight_effects: None,
            in_flight_pending_fx: None,
            pending_open: false,
            out_is_err: false,
            pause_guard: PauseGuard::default(),
            backend: None,
            volume: None,
            paused: None,
            fade: None,
            effects: EffectChain::default(),
            out: TagValue::phantom(),
        }
    }

    fn release_in_flight_effects(&mut self, ctx: &mut ExecCtx<'_>) {
        self.in_flight_pending_fx = None;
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
    ) -> Option<TagValue> {
        let db = match validate_db(volume) {
            Ok(db) => db,
            Err(e) => {
                self.out_is_err = true;
                return Some(TagValue::tagged(e.into_error(), tag));
            }
        };
        if let Err(e) = fade.validate_without_engine() {
            self.out_is_err = true;
            return Some(TagValue::tagged(e.into_error(), tag));
        }
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
            self.release_in_flight_effects(ctx);
        }
        self.pause_guard.cancel();
        self.engine = None;
        let mut main_builder = MainTrackBuilder::new().volume(db);
        let live_effects =
            match self.effects.build_detached(ctx, self.top_id, &mut main_builder) {
                Ok(live) => live,
                Err(e) => {
                    self.out_is_err = true;
                    return Some(TagValue::tagged(e.into_error(), tag));
                }
            };
        match backend {
            BackendSpec::Mock(sr) => {
                match EngineInner::open_mock(sr, main_builder, paused) {
                    Ok(eng) => {
                        self.effects.attach_live(live_effects);
                        self.engine = Some(eng.clone());
                        self.out_is_err = false;
                        Some(TagValue::tagged(Value::from(eng), tag))
                    }
                    Err(e) => {
                        self.effects.attach_live(live_effects);
                        self.effects.demote_to_pending();
                        self.out_is_err = true;
                        Some(TagValue::tagged(e.into_error(), tag))
                    }
                }
            }
            BackendSpec::Default => {
                let id = self.var.id;
                self.in_flight = true;
                self.in_flight_effects = Some(live_effects);
                self.in_flight_pending_fx = None;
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
                None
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
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id), top_id)))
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
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(var, top_id)))
    }
}

impl Apply for Open {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.engine.is_some()
            || self.in_flight
            || self.pending_open
            || !self.effects.is_unset()
            || self.in_flight_effects.is_some()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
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
        let (backend_v, backend_tag) = read_arg(ctx, &mut from[a::backend]);
        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = read_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (trig_v, trig_tag) = read_arg(ctx, &mut from[a::trigger]);

        if let Some(v) = &backend_v {
            self.backend = BackendSpec::from_value(v);
        }
        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(Value::Bool(p)) = paused_v {
            self.paused = Some(p);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }

        // Take any landed async open before judging arguments so a same-cycle
        // argument error or bottom never drops the opened engine or its watches.
        let mut just_opened = false;
        let mut landing_err: Option<(AudioError, Tag)> = None;
        if let Some(raw) = ctx.event.take_custom(&self.var.id)
            && let Ok(outcome) = (raw as Box<dyn std::any::Any>).downcast::<OpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            let in_flight_fx = self.in_flight_effects.take();
            let stashed_fx = self.in_flight_pending_fx.take();
            match res {
                Ok(eng) => {
                    if let Some(live) = in_flight_fx {
                        self.effects.release(ctx, self.top_id);
                        self.effects.attach_live(live);
                    }
                    let mut zero_tw = || Ok(ZERO_TWEEN);
                    if let Some(stashed) = stashed_fx {
                        match stashed.and_then(|specs| {
                            self.effects.set_spec(ctx, self.top_id, &specs, &mut zero_tw)
                        }) {
                            Ok(()) => {}
                            Err(e) => record_err(&mut landing_err, e, Tag::FIRED),
                        }
                    }
                    if let Err(e) = self.effects.poll_live(ctx, self.top_id, &mut zero_tw)
                    {
                        record_err(&mut landing_err, e, Tag::FIRED);
                    }
                    if let Some(vol) = self.volume {
                        match validate_db(vol) {
                            Ok(db) => eng.inner.set_main_volume(db, ZERO_TWEEN),
                            Err(e) => record_err(&mut landing_err, e, Tag::FIRED),
                        }
                    }
                    if self.paused == Some(true) {
                        eng.inner.master.lock().pause(ZERO_TWEEN);
                        self.pause_guard.arm(&eng.inner, PauseTarget::Master, ZERO_TWEEN);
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
                    if let Some(Ok(specs)) = stashed_fx {
                        self.effects.reset_to_pending(ctx, self.top_id, &specs);
                    }
                    self.out_is_err = true;
                    return self.out.set(TagValue::fired(e.into_error()));
                }
            }
        }

        if trig_tag.is_fired() && trig_v.is_some() {
            self.pending_open = true;
            if self.effects.is_live() {
                self.effects.demote_to_pending();
            }
        }

        // XCR claude for claude: [risk/medium] Not reproduced: it needs a real device,
        // since `Mock` opens in the same cycle. While a `Default` open is in flight
        // the chain is `Unset` (`build_detached` took it), so this holds and the next
        // update binds the array again as `Pending`. When the open lands,
        // `attach_live` replaces that chain without releasing its references, so they
        // stay subscribed after the node is deleted, and an `#effects` given in the
        // meantime is dropped with no error. Also, a refused `#effects` in the cycle
        // the open lands returns before `take_custom`, and the engine is lost. Fix:
        // keep the newest array while in flight and apply it with `set_spec` at the
        // landing, and take the outcome before judging the arguments. (audio-16)
        // 2027-01-01 gemini: Fixed: Open::update now takes OpenOutcome before judging
        // arguments so a same-cycle bad #effects cannot drop the opened engine,
        // stashes #effects updates arriving while a Default open is in flight in
        // in_flight_pending_fx without binding duplicate Pending watches, and applies
        // them via set_spec once attach_live runs. Covered by
        // graphix_package_audio::test.
        if self.in_flight && !self.pending_open {
            if level_changed(fx_tag)
                && let Some(v) = &fx_v
            {
                self.in_flight_pending_fx = Some(EffectSpec::parse_array(v));
            }
            let all_tag = join_tags(&[
                backend_tag,
                vol_tag,
                paused_tag,
                fade_tag,
                fx_tag,
                trig_tag,
            ]);
            if all_tag.is_bottom() {
                return self.out.set_bottom_as(all_tag);
            }
            return self.out.ride();
        }

        let all_tag =
            join_tags(&[backend_tag, vol_tag, paused_tag, fade_tag, fx_tag, trig_tag]);
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
        }

        if self.pending_open || self.engine.is_none() {
            if let Some(v) = &fx_v
                && (self.pending_open || level_changed(fx_tag) || self.effects.is_unset())
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => self.effects.reset_to_pending(ctx, self.top_id, &specs),
                    Err(e) => {
                        self.pending_open = false;
                        self.out_is_err = true;
                        return self
                            .out
                            .set(TagValue::tagged(e.into_error(), fx_tag.or_fired()));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            if fx_changed && self.engine.is_none() {
                self.pending_open = true;
            }
            if self.pending_open
                && fx_ready
                && let (Some(backend), Some(vol), Some(paused), Some(fade)) =
                    (self.backend, self.volume, self.paused, self.fade.clone())
            {
                self.pending_open = false;
                if let Some(tv) =
                    self.launch_open(ctx, backend, vol, paused, &fade, all_tag.or_fired())
                {
                    return self.out.set(tv);
                }
                return self.out.ride();
            }
            return self.out.ride();
        }

        if let Some(eng) = self.engine.clone() {
            let fade_spec = self.fade.clone().unwrap_or_else(default_fade);
            let mut err = landing_err;
            let live_err = apply_live_bus(
                ctx,
                self.top_id,
                &eng.inner,
                &fade_spec,
                fade_tag,
                &mut self.effects,
                fx_v.as_ref(),
                fx_tag,
                None,
                self.volume,
                vol_tag,
                |db, tw| eng.inner.set_main_volume(db, tw),
                Some(BusPause {
                    paused: self.paused,
                    tag: paused_tag,
                    guard: &mut self.pause_guard,
                    handle: &eng.inner.master,
                    target: PauseTarget::Master,
                }),
            );
            if let Some((e, t)) = live_err {
                record_err(&mut err, e, t);
            }
            let all_valid = self.volume.is_some_and(|v| validate_db(v).is_ok())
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
        self.effects.release(ctx, self.top_id);
        self.release_in_flight_effects(ctx);
        self.var.release(ctx);
        self.in_flight = false;
        self.pending_open = false;
        self.out_is_err = false;
        self.engine = None;
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pending_open = false;
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
            self.release_in_flight_effects(ctx);
        }
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.effects.release(ctx, self.top_id);
        self.release_in_flight_effects(ctx);
        self.pending_open = false;
        self.out_is_err = false;
        self.engine = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct TrackNode {
    top_id: ExprId,
    parent: Option<OutputTarget>,
    track: Option<TrackValue>,
    pending_create: bool,
    out_is_err: bool,
    pause_guard: PauseGuard,
    volume: Option<f64>,
    paused: Option<bool>,
    fade: Option<TweenSpec>,
    effects: EffectChain,
    sends: SendChain,
    out: TagValue,
}

impl TrackNode {
    fn new(top_id: ExprId) -> Self {
        Self {
            top_id,
            parent: None,
            track: None,
            pending_create: false,
            out_is_err: false,
            pause_guard: PauseGuard::default(),
            volume: None,
            paused: None,
            fade: None,
            effects: EffectChain::default(),
            sends: SendChain::default(),
            out: TagValue::phantom(),
        }
    }
}

impl BuiltIn for TrackNode {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_track::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(top_id)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_track::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(top_id)))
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
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
        self.sends.refs(refs);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_track::index as a;
        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = read_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (sends_v, sends_tag) = read_arg(ctx, &mut from[a::sends]);
        let (out_v, out_tag) = read_arg(ctx, &mut from[a::output]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(Value::Bool(p)) = paused_v {
            self.paused = Some(p);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }

        // XCR claude for claude: [bug/medium] A track that moves to a new parent while
        // `#effects` is bottom is built without its effects. The chain goes back to
        // pending only inside this `if let`, so it stays `Live` with the old track's
        // handles: `poll_pending` calls a live chain ready, and `build_into` answers
        // Ok for one and builds nothing. Later writes to the effects' references tune
        // the old track. `SendNode` has the same code for a new engine. Fix: at a
        // change of parent call `demote_to_pending` before looking at the arguments,
        // as `Open` does at its trigger. What a bottom `#effects` should do here at
        // all is audio-11; settle the two together. probe:
        // design/review-2027-01-01/repro/audio-09.gx (audio-09)
        // 2027-01-01 gemini: Fixed: TrackNode and SendNode call demote_to_pending on
        // their EffectChain and SendChain whenever parent/engine identity changes
        // before bottom checks, so rebuilding on the new parent keeps all effects and
        // sends even if #effects/#sends is temporarily bottom. Pin:
        // graphix_package_audio::test::track_and_send_parent_switch_while_effects_bottom_keeps_effects.
        let parent = out_v.as_ref().and_then(OutputTarget::from_value);
        if let Some(p) = &parent
            && self.parent.as_ref().is_some_and(|prev| !prev.same_as(p))
        {
            self.pause_guard.cancel();
            self.track = None;
            self.out_is_err = false;
            self.pending_create = true;
            self.parent = Some(p.clone());
            self.effects.demote_to_pending();
            self.sends.demote_to_pending();
        }

        // XCR claude for claude: [bug/medium] A bottom argument leaves the node's last
        // result standing. design/dense_delivery.md, R3: a bottomed argument makes the
        // call bottom. Here only a bottom `#output` does; for any other the last value
        // read is kept and the node rides. `Open` and `SendNode` do the same, and
        // `ClockNode` and `Player` by reading. In the probe `ask ~! vol` is bottom at the
        // second ask, while the track, the send and the engine are all present. Fix: join
        // the bottoms and answer `set_bottom_as`, keeping the bus and its state, so the
        // handle comes back when the argument does. If a handle should outlive a bottom
        // level, R3 has to name audio as its exception. probe:
        // design/review-2027-01-01/repro/audio-11.gx (audio-11)
        // 2027-01-01 gemini: Fixed: replaced seam_arg with types::read_arg (preserving
        // full TagValue tags) across Open, TrackNode, SendNode, ClockNode, ClockTimeNode,
        // ClockTicksNode, Play, Player, and CustomEffectNode so any bottom argument makes
        // the call bottom via set_bottom_as while preserving live buses/voices and
        // restoring output on return. Pin:
        // graphix_package_audio::test::bottom_arg_bottoms_bus_and_restores_on_return.
        let all_tag =
            join_tags(&[vol_tag, paused_tag, fade_tag, fx_tag, sends_tag, out_tag]);
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
        }

        let Some(parent) = parent else {
            return self.out.ride();
        };

        let same_parent = self.parent.as_ref().is_some_and(|p| p.same_as(&parent));
        let need_create = !same_parent || self.track.is_none();

        if need_create {
            if !same_parent {
                self.pause_guard.cancel();
                self.track = None;
                self.out_is_err = false;
                self.pending_create = true;
                self.effects.demote_to_pending();
                self.sends.demote_to_pending();
            }
            if level_changed(out_tag)
                || level_changed(vol_tag)
                || level_changed(paused_tag)
                || level_changed(fade_tag)
                || level_changed(fx_tag)
                || level_changed(sends_tag)
            {
                self.pending_create = true;
            }
            if let Some(v) = &fx_v
                && (!same_parent || level_changed(fx_tag) || self.effects.is_unset())
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => self.effects.reset_to_pending(ctx, self.top_id, &specs),
                    Err(e) => {
                        self.pending_create = false;
                        self.parent = Some(parent);
                        self.out_is_err = true;
                        return self
                            .out
                            .set(TagValue::tagged(e.into_error(), fx_tag.or_fired()));
                    }
                }
            }
            if let Some(v) = &sends_v
                && (!same_parent || level_changed(sends_tag) || self.sends.is_unset())
            {
                match SendSpec::parse_array(v) {
                    Ok(specs) => self.sends.reset_to_pending(ctx, self.top_id, &specs),
                    Err(e) => {
                        self.pending_create = false;
                        self.parent = Some(parent);
                        self.out_is_err = true;
                        return self
                            .out
                            .set(TagValue::tagged(e.into_error(), sends_tag.or_fired()));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            let (sends_ready, sends_changed) = self.sends.poll_pending(ctx, self.top_id);
            if fx_changed || sends_changed {
                self.pending_create = true;
            }
            if !self.pending_create {
                return self.out.ride();
            }
            let (Some(vol), Some(paused), Some(fade_spec)) =
                (self.volume, self.paused, self.fade.as_ref())
            else {
                return self.out.ride();
            };
            if !fx_ready || !sends_ready {
                return self.out.ride();
            }
            self.pending_create = false;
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
            if let Err(e) = self.effects.build_into(ctx, self.top_id, &mut builder) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            match parent.add_sub_track(builder) {
                Ok(mut handle) => {
                    if paused {
                        handle.pause(ZERO_TWEEN);
                    }
                    self.sends.mark_live();
                    let tv = TrackValue {
                        inner: Arc::new(TrackInner {
                            handle: Mutex::new(handle),
                            engine: parent.engine().clone(),
                        }),
                    };
                    self.track = Some(tv.clone());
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
            let fade_spec = self.fade.clone().unwrap_or_else(default_fade);
            let err = apply_live_bus(
                ctx,
                self.top_id,
                &tr.inner.engine,
                &fade_spec,
                fade_tag,
                &mut self.effects,
                fx_v.as_ref(),
                fx_tag,
                Some((&mut self.sends, &tr.inner.handle, sends_v.as_ref(), sends_tag)),
                self.volume,
                vol_tag,
                |db, tw| tr.inner.handle.lock().set_volume(db, tw),
                Some(BusPause {
                    paused: self.paused,
                    tag: paused_tag,
                    guard: &mut self.pause_guard,
                    handle: &tr.inner.handle,
                    target: PauseTarget::Track(tr.inner.clone()),
                }),
            );
            let all_valid = self.volume.is_some_and(|v| validate_db(v).is_ok())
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
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.pending_create = false;
        self.out_is_err = false;
        self.track = None;
        self.parent = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pause_guard.cancel();
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.pending_create = false;
        self.out_is_err = false;
        self.track = None;
        self.parent = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct SendNode {
    top_id: ExprId,
    engine: Option<EngineValue>,
    send: Option<SendValue>,
    pending_create: bool,
    out_is_err: bool,
    volume: Option<f64>,
    fade: Option<TweenSpec>,
    effects: EffectChain,
    out: TagValue,
}

impl SendNode {
    fn new(top_id: ExprId) -> Self {
        Self {
            top_id,
            engine: None,
            send: None,
            pending_create: false,
            out_is_err: false,
            volume: None,
            fade: None,
            effects: EffectChain::default(),
            out: TagValue::phantom(),
        }
    }
}

impl BuiltIn for SendNode {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_send::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(top_id)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_send::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let top_id = ExprId::decode(buf)?;
        Ok(Box::new(Self::new(top_id)))
    }
}

impl Apply for SendNode {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.send.is_some() || self.pending_create || !self.effects.is_unset() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.top_id.encode(buf)
    }

    fn refs(&self, refs: &mut Refs) {
        self.effects.refs(refs);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_send::index as a;
        let (vol_v, vol_tag) = read_arg(ctx, &mut from[a::volume]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = read_arg(ctx, &mut from[a::effects]);
        let (eng_v, eng_tag) = read_arg(ctx, &mut from[a::engine]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }

        let eng = eng_v.as_ref().and_then(|v| match v {
            Value::Abstract(a) => a.downcast_ref::<EngineValue>().cloned(),
            _ => None,
        });
        if let Some(e) = &eng
            && self.engine.as_ref().is_some_and(|prev| prev != e)
        {
            self.send = None;
            self.out_is_err = false;
            self.pending_create = true;
            self.engine = Some(e.clone());
            self.effects.demote_to_pending();
        }

        let all_tag = join_tags(&[vol_tag, fade_tag, fx_tag, eng_tag]);
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
        }

        let Some(eng) = eng else {
            return self.out.ride();
        };

        let same_engine = self.engine.as_ref().is_some_and(|e| e == &eng);
        let need_create = !same_engine || self.send.is_none();

        if need_create {
            if !same_engine {
                self.send = None;
                self.out_is_err = false;
                self.pending_create = true;
                self.effects.demote_to_pending();
            }
            if level_changed(eng_tag)
                || level_changed(vol_tag)
                || level_changed(fade_tag)
                || level_changed(fx_tag)
            {
                self.pending_create = true;
            }
            if let Some(v) = &fx_v
                && (!same_engine || level_changed(fx_tag) || self.effects.is_unset())
            {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => self.effects.reset_to_pending(ctx, self.top_id, &specs),
                    Err(e) => {
                        self.pending_create = false;
                        self.engine = Some(eng);
                        self.out_is_err = true;
                        return self
                            .out
                            .set(TagValue::tagged(e.into_error(), fx_tag.or_fired()));
                    }
                }
            }
            let (fx_ready, fx_changed) = self.effects.poll_pending(ctx, self.top_id);
            if fx_changed {
                self.pending_create = true;
            }
            if !self.pending_create {
                return self.out.ride();
            }
            let (Some(vol), Some(fade_spec)) = (self.volume, self.fade.as_ref()) else {
                return self.out.ride();
            };
            if !fx_ready {
                return self.out.ride();
            }
            self.pending_create = false;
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
            if let Err(e) = self.effects.build_into(ctx, self.top_id, &mut builder) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            match eng.inner.add_send_track(builder) {
                Ok(handle) => {
                    let id = handle.id();
                    let sv = SendValue {
                        inner: Arc::new(SendInner {
                            id,
                            handle: Mutex::new(handle),
                            engine: eng.inner.clone(),
                        }),
                    };
                    self.send = Some(sv.clone());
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
            let fade_spec = self.fade.clone().unwrap_or_else(default_fade);
            let err = apply_live_bus(
                ctx,
                self.top_id,
                &sv.inner.engine,
                &fade_spec,
                fade_tag,
                &mut self.effects,
                fx_v.as_ref(),
                fx_tag,
                None,
                self.volume,
                vol_tag,
                |db, tw| sv.inner.handle.lock().set_volume(db, tw),
                None,
            );
            let all_valid = self.volume.is_some_and(|v| validate_db(v).is_ok())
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
        self.effects.release(ctx, self.top_id);
        self.pending_create = false;
        self.out_is_err = false;
        self.send = None;
        self.engine = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.pending_create = false;
        self.out_is_err = false;
        self.send = None;
        self.engine = None;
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
