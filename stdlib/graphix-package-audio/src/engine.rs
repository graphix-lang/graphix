use crate::{
    effects::{EffectChain, EffectSpec, LiveEffect, SendChain, SendSpec},
    types::{
        AudioError, BackendSpec, EngineInner, EngineValue, Manager, OutputTarget,
        SendInner, SendValue, TrackInner, TrackValue, TweenSpec, ZERO_TWEEN, validate_db,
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
use graphix_package_core::{RtVar, seam_arg};
use kira::{
    StartTime, Tween,
    track::{MainTrackBuilder, SendTrackBuilder, TrackBuilder},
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
    pending_open: bool,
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
            pending_open: false,
            backend: None,
            volume: None,
            paused: None,
            fade: None,
            effects: EffectChain::default(),
            out: TagValue::phantom(),
        }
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
        tag: Tag,
    ) -> Option<TagValue> {
        let db = match validate_db(volume) {
            Ok(db) => db,
            Err(e) => return Some(TagValue::tagged(e.into_error(), tag)),
        };
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
            self.release_in_flight_effects(ctx);
        }
        self.engine = None;
        let sample_rate = match backend {
            BackendSpec::Mock(sr) => Some(sr),
            BackendSpec::Default => None,
        };
        let mut main_builder = MainTrackBuilder::new().volume(db);
        let live_effects = match self.effects.build_detached(
            ctx,
            self.top_id,
            &mut main_builder,
            sample_rate,
        ) {
            Ok(live) => live,
            Err(e) => return Some(TagValue::tagged(e.into_error(), tag)),
        };
        match backend {
            BackendSpec::Mock(sr) => {
                match EngineInner::open_mock(sr, main_builder, paused) {
                    Ok(eng) => {
                        self.effects.attach_live(live_effects);
                        self.engine = Some(eng.clone());
                        Some(TagValue::tagged(Value::from(eng), tag))
                    }
                    Err(e) => {
                        self.effects.attach_live(live_effects);
                        self.effects.demote_to_pending();
                        Some(TagValue::tagged(e.into_error(), tag))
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
        let (backend_v, backend_tag) = seam_arg(ctx, &mut from[a::backend]);
        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = seam_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = seam_arg(ctx, &mut from[a::effects]);
        let (trig_v, trig_tag) = seam_arg(ctx, &mut from[a::trigger]);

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

        if trig_tag.is_fired() && trig_v.is_some() {
            self.pending_open = true;
            if self.effects.is_live() {
                self.effects.demote_to_pending();
            }
        }

        let mut fx_err: Option<AudioError> = None;
        if let Some(v) = &fx_v {
            // CR claude for claude: [risk/medium] Not reproduced: it needs a real device,
            // since `Mock` opens in the same cycle. While a `Default` open is in flight
            // the chain is `Unset` (`build_detached` took it), so this holds and the next
            // update binds the array again as `Pending`. When the open lands,
            // `attach_live` replaces that chain without releasing its references, so they
            // stay subscribed after the node is deleted, and an `#effects` given in the
            // meantime is dropped with no error. Also, a refused `#effects` in the cycle
            // the open lands returns before `take_custom`, and the engine is lost. Fix:
            // keep the newest array while in flight and apply it with `set_spec` at the
            // landing, and take the outcome before judging the arguments. (audio-16)
            let need_parse =
                fx_tag.is_fired() || self.effects.is_unset() || self.pending_open;
            if need_parse {
                match EffectSpec::parse_array(v) {
                    Ok(specs) => {
                        if self.pending_open {
                            self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        } else if let Some(eng) = &self.engine {
                            let tween = match self
                                .fade
                                .as_ref()
                                .unwrap_or(&default_fade())
                                .resolve(&eng.inner)
                            {
                                Ok(t) => t,
                                Err(e) => {
                                    return self.out.set(TagValue::tagged(
                                        e.into_error(),
                                        fx_tag.or_fired(),
                                    ));
                                }
                            };
                            if let Err(e) =
                                self.effects.set_spec(ctx, self.top_id, &specs, tween)
                            {
                                fx_err = Some(e);
                            }
                        } else if let Err(e) =
                            self.effects.set_spec(ctx, self.top_id, &specs, ZERO_TWEEN)
                        {
                            fx_err = Some(e);
                        }
                    }
                    Err(e) => fx_err = Some(e),
                }
            }
        }

        if let Some(e) = fx_err {
            return self.out.set(TagValue::tagged(e.into_error(), fx_tag.or_fired()));
        }

        if self.pending_open
            && let (Some(backend), Some(vol), Some(paused), Some(_fade)) =
                (self.backend, self.volume, self.paused, self.fade.as_ref())
            && self.effects.poll_pending(ctx, self.top_id).0
        {
            self.pending_open = false;
            let tag = trig_tag
                .join(backend_tag)
                .join(vol_tag)
                .join(paused_tag)
                .join(fade_tag)
                .join(fx_tag)
                .or_fired();
            if let Some(tv) = self.launch_open(ctx, backend, vol, paused, tag) {
                return self.out.set(tv);
            }
            return self.out.ride();
        }

        if let Some(raw) = ctx.event.take_custom(&self.var.id)
            && let Ok(outcome) = (raw as Box<dyn std::any::Any>).downcast::<OpenOutcome>()
            && let Some(res) = outcome.0.lock().take()
        {
            self.in_flight = false;
            let in_flight_fx = self.in_flight_effects.take();
            return match res {
                Ok(eng) => {
                    if let Some(live) = in_flight_fx {
                        self.effects.attach_live(live);
                        let _ = self.effects.poll_live(ctx, self.top_id, ZERO_TWEEN);
                    }
                    if let Some(vol) = self.volume
                        && let Ok(db) = validate_db(vol)
                    {
                        eng.inner.set_main_volume(db, ZERO_TWEEN);
                    }
                    if self.paused == Some(true) {
                        eng.inner.master.lock().pause(ZERO_TWEEN);
                    }
                    self.engine = Some(eng.clone());
                    self.out.set(TagValue::fired(Value::from(eng)))
                }
                Err(e) => {
                    if let Some(live) = in_flight_fx {
                        self.effects.attach_live(live);
                        self.effects.demote_to_pending();
                    }
                    self.out.set(TagValue::fired(e.into_error()))
                }
            };
        }

        if let Some(eng) = &self.engine {
            let tween =
                match self.fade.as_ref().unwrap_or(&default_fade()).resolve(&eng.inner) {
                    Ok(t) => t,
                    Err(e) => {
                        return self.out.set(TagValue::fired(e.into_error()));
                    }
                };
            if let Err(e) = self.effects.poll_live(ctx, self.top_id, tween) {
                return self.out.set(TagValue::fired(e.into_error()));
            }
            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match validate_db(vol) {
                    Ok(db) => eng.inner.set_main_volume(db, tween),
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), vol_tag));
                    }
                }
            }
            if paused_tag.is_fired()
                && let Some(paused) = self.paused
            {
                let mut master = eng.inner.master.lock();
                if paused {
                    master.pause(tween);
                } else {
                    let (st, tw) = resume_tween(tween);
                    master.resume_at(st, tw);
                }
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.release_in_flight_effects(ctx);
        self.var.release(ctx);
        self.in_flight = false;
        self.pending_open = false;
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
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.effects.release(ctx, self.top_id);
        self.release_in_flight_effects(ctx);
        self.pending_open = false;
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
        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = seam_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = seam_arg(ctx, &mut from[a::effects]);
        let (sends_v, sends_tag) = seam_arg(ctx, &mut from[a::sends]);
        let (out_v, out_tag) = seam_arg(ctx, &mut from[a::output]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(Value::Bool(p)) = paused_v {
            self.paused = Some(p);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }

        let Some(parent) = out_v.as_ref().and_then(OutputTarget::from_value) else {
            return if out_tag.is_bottom() {
                self.out.set_bottom_as(out_tag)
            } else {
                self.out.ride()
            };
        };

        // CR claude for claude: [bug/medium] A bottom argument leaves the node's last
        // result standing. design/dense_delivery.md, R3: a bottomed argument makes the
        // call bottom. Here only a bottom `#output` does; for any other the last value
        // read is kept and the node rides. `Open` and `SendNode` do the same, and
        // `ClockNode` and `Player` by reading. In the probe `ask ~! vol` is bottom at the
        // second ask, while the track, the send and the engine are all present. Fix: join
        // the bottoms and answer `set_bottom_as`, keeping the bus and its state, so the
        // handle comes back when the argument does. If a handle should outlive a bottom
        // level, R3 has to name audio as its exception. probe:
        // design/review-2027-01-01/repro/audio-11.gx (audio-11)
        let same_parent = self.parent.as_ref().is_some_and(|p| p.same_as(&parent));
        let need_create = !same_parent || self.track.is_none();

        if need_create {
            if !same_parent {
                self.track = None;
                self.pending_create = true;
            }
            if out_tag.is_fired()
                || vol_tag.is_fired()
                || paused_tag.is_fired()
                || fade_tag.is_fired()
                || fx_tag.is_fired()
                || sends_tag.is_fired()
            {
                self.pending_create = true;
            }
            // CR claude for claude: [bug/medium] A track that moves to a new parent while
            // `#effects` is bottom is built without its effects. The chain goes back to
            // pending only inside this `if let`, so it stays `Live` with the old track's
            // handles: `poll_pending` calls a live chain ready, and `build_into` answers
            // Ok for one and builds nothing. Later writes to the effects' references tune
            // the old track. `SendNode` has the same code for a new engine. Fix: at a
            // change of parent call `demote_to_pending` before looking at the arguments,
            // as `Open` does at its trigger. What a bottom `#effects` should do here at
            // all is audio-11; settle the two together. probe:
            // design/review-2027-01-01/repro/audio-09.gx (audio-09)
            if let Some(v) = &fx_v {
                if !same_parent || fx_tag.is_fired() || self.effects.is_unset() {
                    match EffectSpec::parse_array(v) {
                        Ok(specs) => {
                            self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        }
                        Err(e) => {
                            self.pending_create = false;
                            self.parent = Some(parent);
                            return self.out.set(TagValue::tagged(
                                e.into_error(),
                                fx_tag.or_fired(),
                            ));
                        }
                    }
                }
            }
            if let Some(v) = &sends_v {
                if !same_parent || sends_tag.is_fired() || self.sends.is_unset() {
                    match SendSpec::parse_array(v) {
                        Ok(specs) => {
                            self.sends.reset_to_pending(ctx, self.top_id, &specs);
                        }
                        Err(e) => {
                            self.pending_create = false;
                            self.parent = Some(parent);
                            return self.out.set(TagValue::tagged(
                                e.into_error(),
                                sends_tag.or_fired(),
                            ));
                        }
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
            let (Some(vol), Some(paused), Some(_fade)) =
                (self.volume, self.paused, self.fade.as_ref())
            else {
                return self.out.ride();
            };
            if !fx_ready || !sends_ready {
                return self.out.ride();
            }
            self.pending_create = false;
            self.parent = Some(parent.clone());
            let tag = out_tag
                .join(vol_tag)
                .join(paused_tag)
                .join(fade_tag)
                .join(fx_tag)
                .join(sends_tag)
                .or_fired();
            let db = match validate_db(vol) {
                Ok(db) => db,
                Err(e) => return self.out.set(TagValue::tagged(e.into_error(), tag)),
            };
            let builder =
                TrackBuilder::new().volume(db).sound_capacity(256).sub_track_capacity(64);
            let mut builder = match self.sends.apply_to_builder(builder, parent.engine())
            {
                Ok(b) => b,
                Err(e) => return self.out.set(TagValue::tagged(e.into_error(), tag)),
            };
            if let Err(e) = self.effects.build_into(
                ctx,
                self.top_id,
                &mut builder,
                parent.engine().sample_rate,
            ) {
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
                    return self.out.set(TagValue::tagged(Value::from(tv), tag));
                }
                Err(e) => {
                    self.effects.demote_to_pending();
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            }
        }

        if let Some(tr) = &self.track {
            // CR claude for claude: [bug/medium] An invalid `#fade` fires an error at
            // every update, whether or not an input fired, which design/organic_firing.md
            // forbids. The fade is resolved each time the node runs, and a failure is
            // given as `TagValue::fired`. In the probe the track's result fires 11 times
            // while a clock in the same statement ticks 10; with a valid fade it fires
            // once. `SendNode` and `Open` have the same lines. Creation takes a bad fade
            // without a word (`_fade`), so the first result is a good handle and the
            // error comes later. Fix: validate the fade at creation and when it fires,
            // and resolve it only where a tween is about to be used. probe:
            // design/review-2027-01-01/repro/audio-10.gx (audio-10)
            let tween = match self
                .fade
                .as_ref()
                .unwrap_or(&default_fade())
                .resolve(&tr.inner.engine)
            {
                Ok(t) => t,
                Err(e) => return self.out.set(TagValue::fired(e.into_error())),
            };
            if fx_tag.is_fired()
                && let Some(v) = &fx_v
            {
                match EffectSpec::parse_array(v).and_then(|specs| {
                    self.effects.set_spec(ctx, self.top_id, &specs, tween)
                }) {
                    Ok(()) => {}
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), fx_tag));
                    }
                }
            }
            if sends_tag.is_fired()
                && let Some(v) = &sends_v
            {
                match SendSpec::parse_array(v).and_then(|specs| {
                    self.sends.set_spec(
                        ctx,
                        self.top_id,
                        &specs,
                        Some(&tr.inner.handle),
                        tween,
                    )
                }) {
                    Ok(()) => {}
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), sends_tag));
                    }
                }
            }
            // CR claude for claude: [bug/medium] A live parameter that goes out of range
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
            if let Err(e) = self.effects.poll_live(ctx, self.top_id, tween) {
                return self.out.set(TagValue::fired(e.into_error()));
            }
            if let Err(e) =
                self.sends.poll_live(ctx, self.top_id, &tr.inner.handle, tween)
            {
                return self.out.set(TagValue::fired(e.into_error()));
            }
            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match validate_db(vol) {
                    Ok(db) => tr.inner.handle.lock().set_volume(db, tween),
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), vol_tag));
                    }
                }
            }
            if paused_tag.is_fired()
                && let Some(paused) = self.paused
            {
                let mut h = tr.inner.handle.lock();
                if paused {
                    h.pause(tween);
                } else {
                    let (st, tw) = resume_tween(tween);
                    h.resume_at(st, tw);
                }
            }
            if out_tag.is_fired() {
                return self.out.set(TagValue::tagged(Value::from(tr.clone()), out_tag));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.pending_create = false;
        self.track = None;
        self.parent = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.sends.release(ctx, self.top_id);
        self.pending_create = false;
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
        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
        let (fx_v, fx_tag) = seam_arg(ctx, &mut from[a::effects]);
        let (eng_v, eng_tag) = seam_arg(ctx, &mut from[a::engine]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(v) = &fade_v {
            self.fade = TweenSpec::from_value(v);
        }

        let Some(eng) = eng_v.as_ref().and_then(|v| match v {
            Value::Abstract(a) => a.downcast_ref::<EngineValue>().cloned(),
            _ => None,
        }) else {
            return if eng_tag.is_bottom() {
                self.out.set_bottom_as(eng_tag)
            } else {
                self.out.ride()
            };
        };

        let same_engine = self.engine.as_ref().is_some_and(|e| e == &eng);
        let need_create = !same_engine || self.send.is_none();

        if need_create {
            if !same_engine {
                self.send = None;
                self.pending_create = true;
            }
            if eng_tag.is_fired()
                || vol_tag.is_fired()
                || fade_tag.is_fired()
                || fx_tag.is_fired()
            {
                self.pending_create = true;
            }
            if let Some(v) = &fx_v {
                if !same_engine || fx_tag.is_fired() || self.effects.is_unset() {
                    match EffectSpec::parse_array(v) {
                        Ok(specs) => {
                            self.effects.reset_to_pending(ctx, self.top_id, &specs);
                        }
                        Err(e) => {
                            self.pending_create = false;
                            self.engine = Some(eng);
                            return self.out.set(TagValue::tagged(
                                e.into_error(),
                                fx_tag.or_fired(),
                            ));
                        }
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
            let (Some(vol), Some(_fade)) = (self.volume, self.fade.as_ref()) else {
                return self.out.ride();
            };
            if !fx_ready {
                return self.out.ride();
            }
            self.pending_create = false;
            self.engine = Some(eng.clone());
            let tag = eng_tag.join(vol_tag).join(fade_tag).join(fx_tag).or_fired();
            let db = match validate_db(vol) {
                Ok(db) => db,
                Err(e) => return self.out.set(TagValue::tagged(e.into_error(), tag)),
            };
            let mut builder = SendTrackBuilder::new().volume(db);
            if let Err(e) = self.effects.build_into(
                ctx,
                self.top_id,
                &mut builder,
                eng.inner.sample_rate,
            ) {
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
                    return self.out.set(TagValue::tagged(Value::from(sv), tag));
                }
                Err(e) => {
                    self.effects.demote_to_pending();
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            }
        }

        if let Some(sv) = &self.send {
            let tween = match self
                .fade
                .as_ref()
                .unwrap_or(&default_fade())
                .resolve(&sv.inner.engine)
            {
                Ok(t) => t,
                Err(e) => return self.out.set(TagValue::fired(e.into_error())),
            };
            if fx_tag.is_fired()
                && let Some(v) = &fx_v
            {
                match EffectSpec::parse_array(v).and_then(|specs| {
                    self.effects.set_spec(ctx, self.top_id, &specs, tween)
                }) {
                    Ok(()) => {}
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), fx_tag));
                    }
                }
            }
            if let Err(e) = self.effects.poll_live(ctx, self.top_id, tween) {
                return self.out.set(TagValue::fired(e.into_error()));
            }
            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match validate_db(vol) {
                    Ok(db) => sv.inner.handle.lock().set_volume(db, tween),
                    Err(e) => {
                        return self.out.set(TagValue::tagged(e.into_error(), vol_tag));
                    }
                }
            }
            if eng_tag.is_fired() {
                return self.out.set(TagValue::tagged(Value::from(sv.clone()), eng_tag));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.pending_create = false;
        self.send = None;
        self.engine = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.effects.release(ctx, self.top_id);
        self.pending_create = false;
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
        let (eng_v, eng_tag) = seam_arg(ctx, &mut from[a::engine]);
        let (frames_v, frames_tag) = seam_arg(ctx, &mut from[a::frames]);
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
            mgr.backend_mut().render(frames as usize, &mut raw);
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
