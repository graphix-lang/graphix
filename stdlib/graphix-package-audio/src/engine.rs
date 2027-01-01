use crate::types::{
    AudioError, BackendSpec, EngineInner, EngineValue, Manager, OutputTarget, TrackInner,
    TrackValue, ZERO_TWEEN, linear_to_db, make_tween,
};
use anyhow::Result;
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, CustomBuiltinType, ExecCtx, FAILURE_TARGET, Node, Scope,
    TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    rep,
    typ::FnType,
};
use graphix_package_core::{RtVar, seam_arg};
use kira::track::TrackBuilder;
use netidx_core::pack::PackError;
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::time::Duration;
use triomphe::Arc;

/// Max frames a single `mock_render` call may materialize into a Graphix array.
const MAX_MOCK_RENDER_FRAMES: u32 = 4_800_000;

#[derive(Debug)]
struct OpenOutcome(Mutex<Option<Result<EngineValue, AudioError>>>);

impl CustomBuiltinType for OpenOutcome {}

#[derive(Debug)]
pub(crate) struct Open {
    var: RtVar,
    engine: Option<EngineValue>,
    in_flight: bool,
    pending_open: bool,
    backend: Option<BackendSpec>,
    volume: Option<f64>,
    paused: Option<bool>,
    fade: Option<Duration>,
    out: TagValue,
}

impl Open {
    fn new(var: RtVar) -> Self {
        Self {
            var,
            engine: None,
            in_flight: false,
            pending_open: false,
            backend: None,
            volume: None,
            paused: None,
            fade: None,
            out: TagValue::phantom(),
        }
    }

    fn current_fade(&self) -> Duration {
        self.fade.unwrap_or(Duration::from_millis(15))
    }

    fn launch_open(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        backend: BackendSpec,
        volume: f64,
        paused: bool,
        tag: graphix_compiler::Tag,
    ) -> Option<TagValue> {
        let db = match linear_to_db(volume) {
            Ok(db) => db,
            Err(e) => return Some(TagValue::tagged(e.into_error(), tag)),
        };
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.engine = None;
        match backend {
            BackendSpec::Mock(sr) => match EngineInner::open_mock(sr, db, paused) {
                Ok(eng) => {
                    self.engine = Some(eng.clone());
                    Some(TagValue::tagged(Value::from(eng), tag))
                }
                Err(e) => Some(TagValue::tagged(e.into_error(), tag)),
            },
            BackendSpec::Default => {
                let id = self.var.id;
                self.in_flight = true;
                ctx.rt.spawn(async move {
                    let res = tokio::task::spawn_blocking(move || {
                        EngineInner::open_cpal(db, paused)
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
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_open::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl Apply for Open {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.engine.is_some() || self.in_flight || self.pending_open {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_open::index as a;
        let (backend_v, backend_tag) = seam_arg(ctx, &mut from[a::backend]);
        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = seam_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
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
        if let Some(Value::Duration(d)) = fade_v {
            self.fade = Some(*d);
        }

        if trig_tag.is_fired() && trig_v.is_some() {
            self.pending_open = true;
        }

        if self.pending_open
            && let (Some(backend), Some(vol), Some(paused), Some(_fade)) =
                (self.backend, self.volume, self.paused, self.fade)
        {
            self.pending_open = false;
            let tag = trig_tag
                .join(backend_tag)
                .join(vol_tag)
                .join(paused_tag)
                .join(fade_tag)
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
            return match res {
                Ok(eng) => {
                    if let Some(vol) = self.volume
                        && let Ok(db) = linear_to_db(vol)
                    {
                        eng.inner.master.lock().set_volume(db, ZERO_TWEEN);
                    }
                    if self.paused == Some(true) {
                        eng.inner.master.lock().pause(ZERO_TWEEN);
                    }
                    self.engine = Some(eng.clone());
                    self.out.set(TagValue::fired(Value::from(eng)))
                }
                Err(e) => self.out.set(TagValue::fired(e.into_error())),
            };
        }

        if let Some(eng) = &self.engine {
            let tween = make_tween(self.current_fade());
            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match linear_to_db(vol) {
                    Ok(db) => eng.inner.master.lock().set_volume(db, tween),
                    Err(e) => {
                        log::error!(target: FAILURE_TARGET, "audio::open: {e:?}");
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
                    master.resume(tween);
                }
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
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
        }
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            self.var.remint(ctx);
            self.in_flight = false;
        }
        self.pending_open = false;
        self.engine = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct TrackNode {
    parent: Option<OutputTarget>,
    track: Option<TrackValue>,
    volume: Option<f64>,
    paused: Option<bool>,
    fade: Option<Duration>,
    out: TagValue,
}

impl TrackNode {
    fn new() -> Self {
        Self {
            parent: None,
            track: None,
            volume: None,
            paused: None,
            fade: None,
            out: TagValue::phantom(),
        }
    }

    fn current_fade(&self) -> Duration {
        self.fade.unwrap_or(Duration::from_millis(15))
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
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new()))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_track::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for TrackNode {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.track.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_track::index as a;
        let (vol_v, vol_tag) = seam_arg(ctx, &mut from[a::volume]);
        let (paused_v, paused_tag) = seam_arg(ctx, &mut from[a::paused]);
        let (fade_v, fade_tag) = seam_arg(ctx, &mut from[a::fade]);
        let (out_v, out_tag) = seam_arg(ctx, &mut from[a::output]);

        if let Some(Value::F64(v)) = vol_v {
            self.volume = Some(v);
        }
        if let Some(Value::Bool(p)) = paused_v {
            self.paused = Some(p);
        }
        if let Some(Value::Duration(d)) = fade_v {
            self.fade = Some(*d);
        }

        let Some(parent) = out_v.as_ref().and_then(OutputTarget::from_value) else {
            return if out_tag.is_bottom() {
                self.out.set_bottom_as(out_tag)
            } else {
                self.out.ride()
            };
        };

        let same_parent = self.parent.as_ref().is_some_and(|p| p.same_as(&parent));
        let need_create = !same_parent || self.track.is_none();

        if need_create {
            let (Some(vol), Some(paused), Some(_fade)) =
                (self.volume, self.paused, self.fade)
            else {
                return self.out.ride();
            };
            let tag = out_tag.join(vol_tag).join(paused_tag).join(fade_tag).or_fired();
            let db = match linear_to_db(vol) {
                Ok(db) => db,
                Err(e) => return self.out.set(TagValue::tagged(e.into_error(), tag)),
            };
            let builder =
                TrackBuilder::new().volume(db).sound_capacity(256).sub_track_capacity(64);
            match parent.add_sub_track(builder) {
                Ok(mut handle) => {
                    if paused {
                        handle.pause(ZERO_TWEEN);
                    }
                    let tv = TrackValue {
                        inner: Arc::new(TrackInner {
                            handle: Mutex::new(handle),
                            engine: parent.engine().clone(),
                        }),
                    };
                    self.parent = Some(parent);
                    self.track = Some(tv.clone());
                    return self.out.set(TagValue::tagged(Value::from(tv), tag));
                }
                Err(e) => return self.out.set(TagValue::tagged(e.into_error(), tag)),
            }
        }

        if let Some(tr) = &self.track {
            let tween = make_tween(self.current_fade());
            if vol_tag.is_fired()
                && let Some(vol) = self.volume
            {
                match linear_to_db(vol) {
                    Ok(db) => tr.inner.handle.lock().set_volume(db, tween),
                    Err(e) => {
                        log::error!(target: FAILURE_TARGET, "audio::track: {e:?}");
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
                    h.resume(tween);
                }
            }
            if out_tag.is_fired() {
                return self.out.set(TagValue::tagged(Value::from(tr.clone()), out_tag));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.track = None;
        self.parent = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.track = None;
        self.parent = None;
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
