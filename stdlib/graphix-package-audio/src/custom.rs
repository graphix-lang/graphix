use crate::{
    ref_watch::ref_cell,
    types::{AudioError, read_arg},
};
use anyhow::{Result, bail};
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, Node, Scope, TagValue, TypArc,
    effects::Effect,
    env::Env,
    expr::ExprId,
    fusion::standalone::{StandaloneError, StandaloneKernel, verify_fused_probe},
    image::{self, ImageBuf},
    rep,
    typ::{FnType, Type, ZonkMemo},
};
use kira::{Frame, effect::EffectBuilder, info::Info};
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use parking_lot::Mutex;
use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};
use triomphe::Arc;

#[derive(Debug)]
pub(crate) struct CustomSpec {
    pub(crate) init_state: Value,
    pub(crate) param_cell: BindId,
    pub(crate) process: Value,
    pub(crate) process_type: Option<TypArc<FnType>>,
}

#[derive(Debug, Clone)]
pub(crate) struct CustomValue {
    pub(crate) inner: Arc<CustomSpec>,
}

graphix_package_core::impl_abstract_arc!(
    CustomValue,
    static CUSTOM_WRAPPER = "audio::effect::Custom"
);

impl CustomValue {
    pub(crate) fn same_structure(&self, other: &Self) -> bool {
        if Arc::ptr_eq(&self.inner, &other.inner) {
            return true;
        }
        if self.inner.process != other.inner.process
            || self.inner.init_state != other.inner.init_state
        {
            return false;
        }
        match (&self.inner.process_type, &other.inner.process_type) {
            (None, None) => true,
            (Some(a), Some(b)) => {
                let a = a.resolve_tvars();
                let b = b.resolve_tvars();
                a.args.len() == b.args.len()
                    && a.args.iter().zip(b.args.iter()).all(|(x, y)| x.typ == y.typ)
                    && a.rtype == b.rtype
            }
            _ => false,
        }
    }
}

#[derive(Debug)]
pub(crate) struct CustomEffectNode {
    state: Option<Value>,
    param: Option<Value>,
    process: Option<Value>,
    process_type: Option<TypArc<FnType>>,
    out: TagValue,
}

impl BuiltIn for CustomEffectNode {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::audio_effect_custom::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        use crate::sig::audio_effect_custom::{ARITY, index as a};
        if from.len() != ARITY {
            bail!(
                "audio::effect::custom: expected four arguments (probe, state, param, process)"
            );
        }
        let process_type =
            resolved.and_then(|r| extract_fn_arg_type(&ctx.env, r, a::process));
        Ok(Box::new(Self {
            state: None,
            param: None,
            process: None,
            process_type,
            out: TagValue::phantom(),
        }))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::audio_effect_custom::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let process_type = Option::<FnType>::decode(buf)?.map(TypArc::new);
        Ok(Box::new(Self {
            state: None,
            param: None,
            process: None,
            process_type,
            out: TagValue::phantom(),
        }))
    }
}

impl Apply for CustomEffectNode {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.state.is_some() || self.param.is_some() || self.process.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.process_type.as_deref().cloned().encode(buf)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        let Some(ft) = extract_fn_arg_type(
            &ctx.env,
            resolved,
            crate::sig::audio_effect_custom::index::process,
        ) else {
            bail!("audio::effect::custom: process argument must be a function");
        };
        self.process_type = Some(ft);
        Ok(())
    }

    fn zonk_types(&mut self, memo: &mut ZonkMemo) {
        if let Some(ft) = &mut self.process_type
            && let Some(z) = ft.zonk_with(memo)
        {
            *ft = TypArc::new(z);
        }
    }

    fn fuse_args(&mut self, ctx: &mut CompileCtx, args: &[Option<&Node>]) -> Result<()> {
        use crate::sig::audio_effect_custom::index as a;
        if let Some(probe) = args.get(a::probe).copied().flatten() {
            let process = args.get(a::process).copied().flatten();
            verify_fused_probe(ctx, probe, process)?;
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_effect_custom::index as a;
        let _ = from[a::probe].update(ctx);
        let (state_v, state_tag) = read_arg(ctx, &mut from[a::state]);
        let (param_v, param_tag) = read_arg(ctx, &mut from[a::param]);
        let (proc_v, proc_tag) = read_arg(ctx, &mut from[a::process]);

        let tag = state_tag.join(param_tag).join(proc_tag);
        if let Some(v) = state_v {
            self.state = Some(v);
        }
        if let Some(v) = param_v {
            self.param = Some(v);
        }
        if let Some(v) = proc_v {
            self.process = Some(v);
        }
        if tag.is_bottom() {
            return self.out.set_bottom_as(tag);
        }
        if !tag.is_fired() && !tag.moved() && !self.out.tag().is_bottom() {
            return self.out.ride();
        }
        let (Some(init_state), Some(param_v), Some(process)) =
            (self.state.clone(), self.param.as_ref(), self.process.clone())
        else {
            return self.out.set_bottom_as(tag);
        };
        let Some(param_cell) = ref_cell(param_v) else {
            return self.out.set_bottom_as(tag);
        };
        let cv = CustomValue {
            inner: Arc::new(CustomSpec {
                init_state,
                param_cell,
                process,
                process_type: self.process_type.clone(),
            }),
        };
        let v = rep::make_variant(literal!("Custom"), [Value::from(cv)]);
        self.out.set(TagValue::tagged(v, tag))
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.state = None;
        self.param = None;
        self.process = None;
        self.out = TagValue::phantom();
    }
}

fn extract_fn_arg_type(env: &Env, ft: &FnType, idx: usize) -> Option<TypArc<FnType>> {
    let mut typ = ft.args.get(idx)?.typ.with_deref(|t| t.cloned())?;
    loop {
        typ = match &typ {
            Type::Fn(ft) => return Some(ft.clone()),
            Type::Ref(_) => typ.lookup_ref(env).ok()?.with_deref(|t| t.cloned())?,
            _ => return None,
        }
    }
}

const FAULT_NONE: u8 = 0;
const FAULT_BAD_SHAPE: u8 = 1;
const FAULT_ABORTED: u8 = 2;
const FAULT_PANICKED: u8 = 3;
const FAULT_ABI_MISMATCH: u8 = 4;

#[derive(Debug, Default)]
struct ParamSlots {
    pending: Option<Value>,
    retired: Option<Value>,
}

#[derive(Debug, Default)]
struct CustomShared {
    inbox: Mutex<ParamSlots>,
    saw_bottom: AtomicBool,
    logged_bottom: AtomicBool,
    fault: AtomicU8,
    logged_fault: AtomicBool,
}

impl CustomShared {
    fn fault_message(code: u8) -> Option<arcstr::ArcStr> {
        match code {
            FAULT_BAD_SHAPE => Some(literal!(
                "audio::effect::custom: callback returned unexpected shape; silencing effect"
            )),
            FAULT_ABORTED => Some(literal!(
                "audio::effect::custom: kernel execution aborted; silencing effect"
            )),
            FAULT_PANICKED => {
                Some(literal!("audio::effect::custom: kernel panicked; silencing effect"))
            }
            FAULT_ABI_MISMATCH => Some(literal!(
                "audio::effect::custom: kernel ABI mismatch; silencing effect"
            )),
            _ => None,
        }
    }

    fn drain_retired(&self) {
        let retired = self.inbox.lock().retired.take();
        drop(retired);
    }

    // XCR claude for claude: [bug/medium] A `custom` callback that fails may never be
    // reported. This is the only reader of `saw_bottom` and `fault`, and it runs only
    // when the bus node updates for some other reason, so an effect that has gone
    // silent says nothing until something else moves or the program ends. Before
    // 68b719515 the audio thread logged it at once. Also, by reading, after a fault the
    // next update hands the working handle back, since a custom effect always counts as
    // valid, though the effect is silent for good. Fix: have the node poll while a
    // custom effect is live, about once a second, as `Player::arm_poll` does for a
    // stream, and count a faulted effect as not valid. probe:
    // design/review-2027-01-01/repro/audio-32.gx (audio-32)
    // 2027-01-01 gemini: Fixed: added CustomPoll to Open, TrackNode, and SendNode
    // (making TrackNode/SendNode Effect::Async; mock_listeners on Mock, 1s timer on
    // Cpal) so CustomShared::poll_maintenance runs promptly while a custom effect is
    // live, and LiveEffect::Custom::all_valid now checks !handle.is_faulted() so a
    // permanently silenced custom effect never restores the bus handle. Pins:
    // graphix_shell
    // audio_default_backend::custom_effect_bottom_logs_promptly_while_running,
    // graphix_package_audio::custom::test::custom_effect_retires_old_param_off_audio_thread_and_polls_faults.
    fn maintain_background(&self) {
        self.drain_retired();
        if self.saw_bottom.swap(false, Ordering::AcqRel)
            && !self.logged_bottom.swap(true, Ordering::AcqRel)
        {
            log::error!(
                target: graphix_compiler::FAILURE_TARGET,
                "audio::effect::custom: callback produced bottom; outputting silence"
            );
        }
    }

    fn poll_maintenance(&self) -> Result<(), AudioError> {
        self.maintain_background();
        let code = self.fault.load(Ordering::Acquire);
        if code != FAULT_NONE
            && !self.logged_fault.swap(true, Ordering::AcqRel)
            && let Some(msg) = Self::fault_message(code)
        {
            log::error!(target: graphix_compiler::FAILURE_TARGET, "{msg}");
            return Err(AudioError::static_msg(msg));
        }
        Ok(())
    }

    fn is_faulted(&self) -> bool {
        self.fault.load(Ordering::Acquire) != FAULT_NONE
    }
}

#[derive(Debug)]
pub(crate) struct CustomEffectHandle {
    shared: Arc<CustomShared>,
}

impl CustomEffectHandle {
    pub(crate) fn set_param(&self, value: Value) {
        let (old_pending, old_retired) = {
            let mut slots = self.shared.inbox.lock();
            (slots.pending.replace(value), slots.retired.take())
        };
        drop(old_pending);
        drop(old_retired);
    }

    pub(crate) fn maintain_background(&self) {
        self.shared.maintain_background();
    }

    pub(crate) fn poll_maintenance(&self) -> Result<(), AudioError> {
        self.shared.poll_maintenance()
    }

    pub(crate) fn is_faulted(&self) -> bool {
        self.shared.is_faulted()
    }
}

impl Drop for CustomEffectHandle {
    fn drop(&mut self) {
        let _ = self.shared.poll_maintenance();
    }
}

pub(crate) struct CustomEffectBuilder {
    kernel: StandaloneKernel,
    init_state: Value,
    init_param: Value,
}

impl CustomEffectBuilder {
    pub(crate) fn compile(
        ctx: &mut ExecCtx<'_>,
        spec: &CustomValue,
        init_param: Value,
        top_id: ExprId,
    ) -> Result<Self, AudioError> {
        let kernel = StandaloneKernel::compile(
            ctx,
            &spec.inner.process,
            spec.inner.process_type.as_ref(),
            top_id,
        )
        .map_err(|e| AudioError::msg(format_compact!("{e:#}")))?;
        Ok(Self { kernel, init_state: spec.inner.init_state.clone(), init_param })
    }
}

impl CustomEffectBuilder {
    fn build_parts(self) -> (KiraCustomEffect, CustomEffectHandle) {
        let shared = Arc::new(CustomShared::default());
        let handle = CustomEffectHandle { shared: shared.clone() };
        let effect = KiraCustomEffect {
            kernel: self.kernel,
            state: self.init_state,
            param: self.init_param,
            shared,
            disabled: false,
        };
        (effect, handle)
    }
}

impl EffectBuilder for CustomEffectBuilder {
    type Handle = CustomEffectHandle;

    fn build(self) -> (Box<dyn kira::effect::Effect>, Self::Handle) {
        let (effect, handle) = self.build_parts();
        (Box::new(effect), handle)
    }
}

struct KiraCustomEffect {
    kernel: StandaloneKernel,
    state: Value,
    param: Value,
    shared: Arc<CustomShared>,
    disabled: bool,
}

fn sanitize_sample(x: f64) -> f32 {
    let f = x as f32;
    if f.is_finite() { f } else { 0.0 }
}

impl KiraCustomEffect {
    fn process_frames(&mut self, input: &mut [Frame], dt: f64) {
        if self.disabled {
            input.fill(Frame::ZERO);
            return;
        }
        let dt_val = Value::F64(dt);
        let state = &mut self.state;
        let param = &self.param;
        let disabled = &mut self.disabled;
        let shared = &self.shared;
        self.kernel.with_batch(|runner| {
            for i in 0..input.len() {
                let l_val = Value::F64(input[i].left as f64);
                let r_val = Value::F64(input[i].right as f64);
                match runner.call(&[state, param, &l_val, &r_val, &dt_val]) {
                    Ok(out) => {
                        if let Some([next_state, Value::F64(ol), Value::F64(or)]) =
                            rep::tuple_elems(&out)
                        {
                            *state = next_state.clone();
                            input[i] =
                                Frame::new(sanitize_sample(*ol), sanitize_sample(*or));
                        } else {
                            *disabled = true;
                            shared.fault.store(FAULT_BAD_SHAPE, Ordering::Release);
                            input[i..].fill(Frame::ZERO);
                            break;
                        }
                    }
                    Err(StandaloneError::Bottom) => {
                        shared.saw_bottom.store(true, Ordering::Release);
                        input[i] = Frame::ZERO;
                    }
                    Err(e) => {
                        *disabled = true;
                        let code = match e {
                            StandaloneError::Aborted => FAULT_ABORTED,
                            StandaloneError::Panicked => FAULT_PANICKED,
                            StandaloneError::AbiMismatch(_) => FAULT_ABI_MISMATCH,
                            StandaloneError::Bottom => unreachable!(),
                        };
                        shared.fault.store(code, Ordering::Release);
                        input[i..].fill(Frame::ZERO);
                        break;
                    }
                }
            }
        });
    }
}

// XCR claude for claude: [risk/low] Three things here can stall the audio thread.
// `on_start_processing` drops the old param, whose free may be large; each frame's result
// is a tuple `Value`, built and dropped; and `log::error!` runs here, whose sink may lock
// or write. Throughput is fine: a one-pole filter costs about 13 ms for each second of 48
// kHz audio (quick profile). Fix: hand the old param back through the inbox for the
// runtime to drop, and report a failure through a flag the node polls, which would also
// let the program see it as an `AudioError`. (audio-18)
// 2027-01-01 gemini: Fixed: CustomShared now swaps the old #param into a retired slot
// drained on the Graphix runtime thread (never dropping Value on the audio thread) and
// reports bottoms and fatal faults via atomic flags polled by
// CustomEffectHandle::poll_maintenance (never calling log::error! on the audio thread,
// surfacing fatal faults as AudioError). Pin:
// graphix_package_audio::custom::test::custom_effect_retires_old_param_off_audio_thread_and_polls_faults.
// 2027-01-01 claude: Mostly fixed in 68b719515: the audio thread no longer drops the old param and no
// longer logs. Each frame's result is still a tuple Value built and dropped there. The new way of
// reporting has a fault of its own, audio-32.
// 2027-01-01 gemini: Follow-up: fixed the reporting gap in (audio-32) via CustomPoll on
// Open/TrackNode/SendNode and CustomEffectHandle::is_faulted. The per-frame 3-tuple Value uses ValArray's
// thread-local LPooled pool (no allocator calls after warmup on the audio thread); avoiding the tuple
// altogether would require a multi-return JIT ABI. Pins:
// graphix_package_audio::custom::test::custom_effect_retires_old_param_off_audio_thread_and_polls_faults,
// graphix_shell audio_default_backend::custom_effect_bottom_logs_promptly_while_running.
impl kira::effect::Effect for KiraCustomEffect {
    fn on_start_processing(&mut self) {
        // Never block or drop a param on the real-time audio thread: wait until
        // the runtime thread has drained `retired` before swapping in `pending`.
        if let Some(mut guard) = self.shared.inbox.try_lock()
            && guard.retired.is_none()
            && let Some(next) = guard.pending.take()
        {
            let old = std::mem::replace(&mut self.param, next);
            guard.retired = Some(old);
        }
    }

    fn process(&mut self, input: &mut [Frame], dt: f64, _info: &Info) {
        self.process_frames(input, dt);
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use graphix_compiler::{Event, Scope, compile, expr::ExprId, rt::GXRt};
    use kira::effect::Effect as KiraEffect;

    #[test]
    fn custom_effect_retires_old_param_off_audio_thread_and_polls_faults() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        let expr = graphix_compiler::expr::parser::parse_one(
            "|s: f64, p: i64, l: f64, r: f64, _: f64| -> (f64, f64, f64) {
                let k = cast<f64>(10 / p)$ * 0.1;
                (s, l * k, r * k)
            }",
        )
        .unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, Default::default(), &Scope::root(), expr).unwrap()
        };
        let kernel = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap()
        };
        let builder = CustomEffectBuilder {
            kernel,
            init_state: Value::F64(0.0),
            init_param: Value::I64(2),
        };
        let (mut effect, handle) = builder.build_parts();

        // Update param: audio thread swaps old param into `retired` without dropping it.
        handle.set_param(Value::I64(0));
        effect.on_start_processing();
        assert_eq!(handle.shared.inbox.lock().retired, Some(Value::I64(2)));
        // Runtime maintenance drains and drops the retired param.
        handle.poll_maintenance().unwrap();
        assert_eq!(handle.shared.inbox.lock().retired, None);

        // With p=0, callback bottoms -> audio thread sets saw_bottom and outputs silence.
        let mut buf = [Frame::new(0.8, -0.4); 4];
        effect.process_frames(&mut buf, 0.001);
        assert_eq!(buf, [Frame::ZERO; 4]);
        assert!(handle.shared.saw_bottom.load(Ordering::Acquire));
        handle.poll_maintenance().unwrap();
        assert!(!handle.shared.saw_bottom.load(Ordering::Acquire));
        assert!(handle.shared.logged_bottom.load(Ordering::Acquire));

        // Simulate a fatal fault: reported once as AudioError on poll_maintenance,
        // and `is_faulted` stays true so live bus recovery never restores the handle.
        assert!(!handle.is_faulted());
        handle.shared.fault.store(FAULT_BAD_SHAPE, Ordering::Release);
        assert!(handle.is_faulted());
        assert!(handle.poll_maintenance().is_err());
        assert!(handle.poll_maintenance().is_ok());
        assert!(handle.is_faulted());

        drop(effect);
        drop(handle);
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }
    }
}
