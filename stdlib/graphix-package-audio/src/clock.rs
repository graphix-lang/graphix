use crate::types::{
    AudioError, ClockInner, ClockSpeedSpec, ClockStateSpec, ClockTimeVal, ClockValue,
    EngineValue, TweenSpec, join_tags, level_changed, read_arg,
};
use anyhow::Result;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, Node, Scope, Tag, TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    typ::FnType,
};
use graphix_package_core::RtVar;
use netidx_core::pack::PackError;
use netidx_value::Value;
use parking_lot::Mutex;
use std::time::Duration;
use triomphe::Arc;

#[derive(Debug)]
pub(crate) struct ClockNode {
    engine: Option<EngineValue>,
    clock: Option<ClockValue>,
    pending_create: bool,
    out_is_err: bool,
    speed: Option<ClockSpeedSpec>,
    state: Option<ClockStateSpec>,
    fade: Option<TweenSpec>,
    out: TagValue,
}

impl ClockNode {
    fn new() -> Self {
        Self {
            engine: None,
            clock: None,
            pending_create: false,
            out_is_err: false,
            speed: None,
            state: None,
            fade: None,
            out: TagValue::phantom(),
        }
    }

    fn apply_state(clock: &ClockValue, state: ClockStateSpec) {
        let mut h = clock.inner.handle.lock();
        match state {
            ClockStateSpec::Stopped => h.stop(),
            ClockStateSpec::Running => h.start(),
            ClockStateSpec::Paused => h.pause(),
        }
    }
}

impl BuiltIn for ClockNode {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_clock::NAME;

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
        if from.len() != crate::sig::audio_clock::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for ClockNode {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.clock.is_some() || self.pending_create {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_clock::index as a;
        let (speed_v, speed_tag) = read_arg(ctx, &mut from[a::speed]);
        let (state_v, state_tag) = read_arg(ctx, &mut from[a::state]);
        let (fade_v, fade_tag) = read_arg(ctx, &mut from[a::fade]);
        let (eng_v, eng_tag) = read_arg(ctx, &mut from[a::engine]);

        if let Some(v) = &speed_v {
            self.speed = ClockSpeedSpec::from_value(v);
        }
        if let Some(v) = &state_v {
            self.state = ClockStateSpec::from_value(v);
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
            self.clock = None;
            self.out_is_err = false;
            self.pending_create = true;
            self.engine = Some(e.clone());
        }

        let all_tag = join_tags(&[speed_tag, state_tag, fade_tag, eng_tag]);
        if all_tag.is_bottom() {
            return self.out.set_bottom_as(all_tag);
        }

        let Some(eng) = eng else {
            return self.out.ride();
        };

        let same_engine = self.engine.as_ref().is_some_and(|e| e == &eng);
        let need_create = !same_engine || self.clock.is_none();

        if need_create {
            if !same_engine {
                self.clock = None;
                self.out_is_err = false;
                self.pending_create = true;
            }
            if level_changed(eng_tag)
                || level_changed(speed_tag)
                || level_changed(state_tag)
                || level_changed(fade_tag)
            {
                self.pending_create = true;
            }
            if !self.pending_create {
                return self.out.ride();
            }
            let (Some(speed_spec), Some(state_spec), Some(fade_spec)) =
                (self.speed, self.state, self.fade.as_ref())
            else {
                return self.out.ride();
            };
            self.pending_create = false;
            self.engine = Some(eng.clone());
            let tag = all_tag.or_fired();
            let speed = match speed_spec.validate() {
                Ok(s) => s,
                Err(e) => {
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            };
            if let Err(e) = fade_spec.resolve(&eng.inner) {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), tag));
            }
            match eng.inner.add_clock(speed) {
                Ok(handle) => {
                    let id = handle.id();
                    let cv = ClockValue {
                        inner: Arc::new(ClockInner {
                            id,
                            handle: Mutex::new(handle),
                            engine: eng.inner.clone(),
                        }),
                    };
                    if state_spec != ClockStateSpec::Stopped {
                        Self::apply_state(&cv, state_spec);
                    }
                    self.clock = Some(cv.clone());
                    self.out_is_err = false;
                    return self.out.set(TagValue::tagged(Value::from(cv), tag));
                }
                Err(e) => {
                    self.out_is_err = true;
                    return self.out.set(TagValue::tagged(e.into_error(), tag));
                }
            }
        }

        if let Some(cv) = &self.clock {
            let mut err: Option<(AudioError, Tag)> = None;
            let mut record = |e: AudioError, t: Tag| {
                if err.is_none() {
                    err = Some((e, t));
                }
            };
            let fade_spec =
                self.fade.as_ref().unwrap_or(&TweenSpec::Duration(Duration::ZERO));
            if level_changed(fade_tag)
                && let Err(e) = fade_spec.resolve(&eng.inner)
            {
                record(e, fade_tag);
            }
            if level_changed(speed_tag)
                && let Some(speed_spec) = self.speed
            {
                match speed_spec
                    .validate()
                    .and_then(|s| Ok((s, fade_spec.resolve(&eng.inner)?)))
                {
                    Ok((speed, tween)) => cv.inner.handle.lock().set_speed(speed, tween),
                    Err(e) => record(e, speed_tag),
                }
            }
            if level_changed(state_tag)
                && let Some(state_spec) = self.state
            {
                Self::apply_state(cv, state_spec);
            }
            if let Some((e, t)) = err {
                self.out_is_err = true;
                return self.out.set(TagValue::tagged(e.into_error(), t.or_fired()));
            }
            let all_valid = self.speed.is_some_and(|s| s.validate().is_ok())
                && fade_spec.resolve(&eng.inner).is_ok();
            if self.out_is_err {
                if all_valid {
                    self.out_is_err = false;
                    return self.out.set(TagValue::tagged(
                        Value::from(cv.clone()),
                        all_tag.or_fired(),
                    ));
                }
                return self.out.ride();
            }
            if self.out.tag().is_bottom() {
                return self
                    .out
                    .set(TagValue::tagged(Value::from(cv.clone()), all_tag.firing()));
            }
            if eng_tag.is_fired() {
                return self.out.set(TagValue::tagged(Value::from(cv.clone()), eng_tag));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending_create = false;
        self.out_is_err = false;
        self.clock = None;
        self.engine = None;
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending_create = false;
        self.out_is_err = false;
        self.clock = None;
        self.engine = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct ClockTimeNode {
    pending: bool,
    out: TagValue,
}

impl ClockTimeNode {
    fn new() -> Self {
        Self { pending: false, out: TagValue::phantom() }
    }
}

impl BuiltIn for ClockTimeNode {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_clock_time::NAME;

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
        if from.len() != crate::sig::audio_clock_time::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for ClockTimeNode {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.pending {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_clock_time::index as a;
        let (clk_v, clk_tag) = read_arg(ctx, &mut from[a::clock]);
        let (_trig_v, trig_tag) = read_arg(ctx, &mut from[a::trigger]);
        let all_tag = clk_tag.join(trig_tag);
        if all_tag.is_bottom() {
            self.pending = false;
            return self.out.set_bottom_as(all_tag);
        }
        if trig_tag.is_fired() {
            self.pending = true;
        }
        if !self.pending {
            return self.out.ride();
        }
        let Some(clock) = clk_v.as_ref().and_then(|v| match v {
            Value::Abstract(a) => a.downcast_ref::<ClockValue>(),
            _ => None,
        }) else {
            return self.out.ride();
        };
        self.pending = false;
        self.out.set(TagValue::tagged(Value::from(clock.time_val()), all_tag.or_fired()))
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

const MIN_POLL_INTERVAL: Duration = Duration::from_millis(1);

#[derive(Debug)]
pub(crate) struct ClockTicksNode {
    poll_var: RtVar,
    poll: Duration,
    clock: Option<ClockValue>,
    last_ticks: Option<u64>,
    was_ticking: bool,
    slept: WakeBit,
    out: TagValue,
}

impl ClockTicksNode {
    fn new(poll_var: RtVar) -> Self {
        Self {
            poll_var,
            poll: Duration::from_millis(5),
            clock: None,
            last_ticks: None,
            was_ticking: false,
            slept: WakeBit::default(),
            out: TagValue::phantom(),
        }
    }

    fn detach(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.rt.cancel_timer(self.poll_var.id);
        if let Some(c) = self.clock.take() {
            c.inner.engine.unregister_mock_listener(self.poll_var.id);
        }
        self.last_ticks = None;
        self.was_ticking = false;
    }

    fn arm(&self, ctx: &mut ExecCtx<'_>) {
        ctx.rt.cancel_timer(self.poll_var.id);
        let Some(c) = &self.clock else { return };
        if !c.inner.engine.is_mock {
            ctx.rt.set_timer(self.poll_var.id, self.poll);
        }
    }

    fn check_clock(&mut self) -> Option<ClockTimeVal> {
        let c = self.clock.as_ref()?;
        let ticking = c.ticking();
        let t = c.time();
        if !ticking {
            if self.was_ticking && t.ticks == 0 && t.fraction == 0.0 {
                self.last_ticks = None;
            }
            self.was_ticking = false;
            return None;
        }
        self.was_ticking = true;
        if self.last_ticks != Some(t.ticks) {
            self.last_ticks = Some(t.ticks);
            return Some(ClockTimeVal {
                clock: c.clone(),
                fraction: t.fraction,
                ticks: t.ticks,
            });
        }
        None
    }
}

impl BuiltIn for ClockTicksNode {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::audio_clock_ticks::NAME;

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
        if from.len() != crate::sig::audio_clock_ticks::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl Apply for ClockTicksNode {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.clock.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.poll_var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_clock_ticks::index as a;
        let woke = self.slept.take();
        let (poll_v, poll_tag) = read_arg(ctx, &mut from[a::poll]);
        let (clk_v, clk_tag) = read_arg(ctx, &mut from[a::clock]);

        if let Some(Value::Duration(d)) = poll_v {
            self.poll = (*d).max(MIN_POLL_INTERVAL);
        }

        let all_tag = poll_tag.join(clk_tag);
        if all_tag.is_bottom() {
            if clk_tag.is_bottom() {
                self.detach(ctx);
            }
            return self.out.set_bottom_as(all_tag);
        }

        let next_clock = clk_v.as_ref().and_then(|v| match v {
            Value::Abstract(a) => a.downcast_ref::<ClockValue>().cloned(),
            _ => None,
        });

        let Some(next_clock) = next_clock else {
            self.detach(ctx);
            return self.out.ride();
        };

        let same_clock = self.clock.as_ref().is_some_and(|c| c == &next_clock);
        if !same_clock {
            self.detach(ctx);
            next_clock.inner.engine.register_mock_listener(self.poll_var.id);
            self.clock = Some(next_clock);
            self.arm(ctx);
            if let Some(tv) = self.check_clock() {
                return self
                    .out
                    .set(TagValue::tagged(Value::from(tv), clk_tag.or_fired()));
            }
            return self.out.ride();
        }

        if woke {
            if let Some(c) = &self.clock {
                c.inner.engine.register_mock_listener(self.poll_var.id);
            }
            self.arm(ctx);
        } else if level_changed(poll_tag) {
            self.arm(ctx);
        }

        if ctx.event.variables.contains_key(&self.poll_var.id) {
            self.arm(ctx);
            if let Some(tv) = self.check_clock() {
                return self.out.set(TagValue::fired(Value::from(tv)));
            }
        }

        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.detach(ctx);
        self.poll_var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        ctx.rt.cancel_timer(self.poll_var.id);
        if let Some(c) = &self.clock {
            c.inner.engine.unregister_mock_listener(self.poll_var.id);
        }
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.detach(ctx);
        self.slept = WakeBit::default();
        self.out = TagValue::phantom();
    }
}
