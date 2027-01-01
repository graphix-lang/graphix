use crate::{ref_watch::ref_cell, types::AudioError};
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
use graphix_package_core::seam_arg;
use kira::{Frame, effect::EffectBuilder, info::Info};
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use parking_lot::Mutex;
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
            let at = args
                .get(a::process)
                .copied()
                .flatten()
                .map(|n| n.spec())
                .unwrap_or_else(|| probe.spec());
            verify_fused_probe(ctx, probe, at)?;
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::audio_effect_custom::index as a;
        let _ = from[a::probe].update(ctx);
        let (state_v, state_tag) = seam_arg(ctx, &mut from[a::state]);
        let (param_v, param_tag) = seam_arg(ctx, &mut from[a::param]);
        let (proc_v, proc_tag) = seam_arg(ctx, &mut from[a::process]);

        let any_bottom = state_v.is_none() || param_v.is_none() || proc_v.is_none();
        if let Some(v) = state_v {
            self.state = Some(v);
        }
        if let Some(v) = param_v {
            self.param = Some(v);
        }
        if let Some(v) = proc_v {
            self.process = Some(v);
        }
        let tag = state_tag.join(param_tag).join(proc_tag);
        if any_bottom {
            return self.out.set_bottom_as(tag);
        }
        if !tag.is_fired() {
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

#[derive(Debug)]
pub(crate) struct CustomEffectHandle {
    inbox: Arc<Mutex<Option<Value>>>,
}

impl CustomEffectHandle {
    pub(crate) fn set_param(&self, value: Value) {
        *self.inbox.lock() = Some(value);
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

impl EffectBuilder for CustomEffectBuilder {
    type Handle = CustomEffectHandle;

    fn build(self) -> (Box<dyn kira::effect::Effect>, Self::Handle) {
        let inbox = Arc::new(Mutex::new(None));
        let handle = CustomEffectHandle { inbox: inbox.clone() };
        let effect = KiraCustomEffect {
            kernel: self.kernel,
            state: self.init_state,
            param: self.init_param,
            inbox,
            disabled: false,
            logged_bottom: false,
        };
        (Box::new(effect), handle)
    }
}

struct KiraCustomEffect {
    kernel: StandaloneKernel,
    state: Value,
    param: Value,
    inbox: Arc<Mutex<Option<Value>>>,
    disabled: bool,
    logged_bottom: bool,
}

fn sanitize_sample(x: f64) -> f32 {
    if x.is_finite() { x as f32 } else { 0.0 }
}

// CR claude for claude: [risk/low] Three things here can stall the audio thread.
// `on_start_processing` drops the old param, whose free may be large; each frame's result
// is a tuple `Value`, built and dropped; and `log::error!` runs here, whose sink may lock
// or write. Throughput is fine: a one-pole filter costs about 13 ms for each second of 48
// kHz audio (quick profile). Fix: hand the old param back through the inbox for the
// runtime to drop, and report a failure through a flag the node polls, which would also
// let the program see it as an `AudioError`. (audio-18)
impl kira::effect::Effect for KiraCustomEffect {
    fn on_start_processing(&mut self) {
        // Never block the real-time audio thread; pick up contested writes on the next block.
        if let Some(mut guard) = self.inbox.try_lock()
            && let Some(next) = guard.take()
        {
            self.param = next;
        }
    }

    fn process(&mut self, input: &mut [Frame], dt: f64, _info: &Info) {
        if self.disabled {
            input.fill(Frame::ZERO);
            return;
        }
        let dt_val = Value::F64(dt);
        let state = &mut self.state;
        let param = &self.param;
        let disabled = &mut self.disabled;
        let logged_bottom = &mut self.logged_bottom;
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
                            log::error!(
                                target: graphix_compiler::FAILURE_TARGET,
                                "audio::effect::custom: callback returned unexpected shape; silencing effect"
                            );
                            input[i..].fill(Frame::ZERO);
                            break;
                        }
                    }
                    Err(StandaloneError::Bottom) => {
                        if !*logged_bottom {
                            *logged_bottom = true;
                            log::error!(
                                target: graphix_compiler::FAILURE_TARGET,
                                "audio::effect::custom: callback produced bottom; outputting silence"
                            );
                        }
                        input[i] = Frame::ZERO;
                    }
                    Err(e) => {
                        *disabled = true;
                        log::error!(
                            target: graphix_compiler::FAILURE_TARGET,
                            "audio::effect::custom: {e}; silencing effect"
                        );
                        input[i..].fill(Frame::ZERO);
                        break;
                    }
                }
            }
        });
    }
}
