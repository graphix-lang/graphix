//! Standalone pure JIT-compiled kernels that can execute off the Graphix
//! runtime thread (e.g. inside a real-time audio callback) without an `ExecCtx`.

use crate::{
    BindId, CompileCtx, ExecCtx, Node, NodeView, Scope, Tag, TypArc,
    analysis::BuildOnlyRefusal,
    env::Env,
    expr::{Expr, ExprId},
    fusion::{
        self, FusionAttempt,
        emit::{BodyRecord, CodeOwner, CountedDrop, KernelConst, WrapperFn},
        emit_helpers::{
            self, SELF_BLOCK_GEN, TagValue, free_self_block_tree, free_slot_chain,
            reclaim_self_block_tree, reclaim_slot_chain,
        },
        kernel::FusedKernel,
        kernel_abi::{self, KernelSig},
        par_loop,
    },
    node::{callsite::CallNode, genn, lambda::LambdaDef},
    typ::FnType,
};
use anyhow::{Result, bail};
use compact_str::format_compact;
use netidx_value::Value;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::fmt;
use triomphe::Arc;

/// Failure from invoking a [`StandaloneKernel`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StandaloneError {
    /// The call produced bottom (e.g. division by zero or failed unwrap).
    Bottom,
    /// Execution aborted (e.g. stack budget exceeded).
    Aborted,
    /// A helper panicked inside the kernel.
    Panicked,
    /// Argument count or runtime value shape did not match the compiled ABI.
    AbiMismatch(compact_str::CompactString),
}

impl fmt::Display for StandaloneError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bottom => write!(f, "kernel returned bottom"),
            Self::Aborted => write!(f, "kernel execution aborted"),
            Self::Panicked => write!(f, "kernel panicked"),
            Self::AbiMismatch(msg) => write!(f, "kernel ABI mismatch: {msg}"),
        }
    }
}

impl std::error::Error for StandaloneError {}

#[derive(Debug, Clone)]
enum SlotSource {
    Arg(usize),
    Captured(Value),
}

/// A pure, self-contained JIT-compiled Graphix function that can be invoked
/// directly from any thread without an `ExecCtx`.
///
/// Pins its own [`CodeOwner`] (so `Jit::relocate` cannot unmap its code pages
/// while running off-thread) and wrapper [`BodyRecord`] tree (keeping every
/// interned constant alive).
pub struct StandaloneKernel {
    fn_ptr: WrapperFn,
    _code: Arc<CodeOwner>,
    _wrapper: CountedDrop<Arc<BodyRecord>>,
    kernel: Arc<KernelSig>,
    env: Env,
    arity: usize,
    capture_slots: usize,
    param_map: Box<[SlotSource]>,
    state: Box<[u64]>,
    slot_table_words: Vec<kernel_abi::SiteAnchor>,
    state_self_blocks: Vec<kernel_abi::SelfBlock>,
    has_self_blocks: bool,
    slots: Vec<u64>,
    run_gen: u64,
    self_gen: u64,
    tree_size: u64,
}

// SAFETY: `fn_ptr` points to immutable finalized machine code kept alive by
// `_code` and `_wrapper`; `state`, `slots`, and counters are owned exclusively
// by this instance (`&mut self` required to run).
unsafe impl Send for StandaloneKernel {}

impl fmt::Debug for StandaloneKernel {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("StandaloneKernel")
            .field("fn_name", &self.kernel.fn_name)
            .field("arity", &self.arity)
            .finish()
    }
}

impl Drop for StandaloneKernel {
    fn drop(&mut self) {
        for a in self.slot_table_words.iter() {
            let p = std::mem::replace(&mut self.state[a.rel as usize], 0);
            unsafe { free_slot_chain(p, a.own_levels as u64, a.leaf.as_deref()) };
        }
        for b in self.state_self_blocks.iter() {
            let p = std::mem::replace(&mut self.state[b.rel as usize], 0);
            unsafe { free_self_block_tree(p, &b.layout) };
        }
    }
}

/// Active batch handle returned by [`StandaloneKernel::with_batch`].
pub struct StandaloneRunner<'a> {
    kernel: &'a mut StandaloneKernel,
}

impl StandaloneKernel {
    /// Compile and JIT-fuse a Graphix function value `fv` at the concrete
    /// signature `ftype` (or its own signature when `None`) into a pure
    /// standalone kernel suitable for off-thread execution.
    pub fn compile(
        ctx: &mut ExecCtx<'_>,
        fv: &Value,
        ftype: Option<&TypArc<FnType>>,
        top_id: ExprId,
    ) -> Result<Self> {
        if ctx.fusion.disabled() {
            bail!("custom callback requires JIT fusion (fusion is disabled)");
        }
        if !ctx.fusion.available() {
            bail!(
                "custom callback requires JIT fusion (JIT is unavailable on this host)"
            );
        }
        let Some(def) = fv.downcast_ref::<LambdaDef>() else {
            bail!("expected a Graphix function value");
        };
        if def.env.load.is_retired() {
            bail!("custom callback belongs to a retired dynamic module load");
        }
        let ft: TypArc<FnType> = match ftype {
            Some(ft) => TypArc::new(ft.resolve_tvars()),
            None => TypArc::new(def.sig().resolve_tvars()),
        };
        let arity = ft.args.len();
        let scope = Scope::root();

        let mut arg_ids: SmallVec<[BindId; 8]> = SmallVec::with_capacity(arity);
        let mut arg_nodes: SmallVec<[Node; 2]> = SmallVec::with_capacity(arity);
        for (i, arg) in ft.args.iter().enumerate() {
            let name = format_compact!("__standalone_{i}");
            let (id, node) =
                genn::bind(ctx, &scope.lexical, &name, arg.typ.clone(), top_id);
            arg_ids.push(id);
            arg_nodes.push(node);
        }

        let mut call = match genn::apply_value(fv.clone(), scope, arg_nodes, &ft, top_id)
        {
            Ok(n) => n,
            Err(e) => {
                cleanup_args(ctx, &arg_ids);
                return Err(e);
            }
        };

        let mut fused_node: Option<Node> = None;
        let fail_mark = ctx.fusion.stats.failed.len();

        let res = (|| -> Result<Self> {
            let site = call
                .downcast_mut::<CallNode>()
                .and_then(CallNode::call_mut)
                .ok_or_else(|| anyhow::anyhow!("expected CallSite"))?;
            crate::with_attribute_frame(ctx, |ctx| {
                site.bind_standalone(ctx, fv.clone(), def)
            })?;
            let attempt = fusion::in_runtime_emission(ctx, top_id, |ctx| {
                fusion::prepare_for_try_fuse(&mut call, ctx)?;
                fusion::try_fuse(&call, None, ctx)
            })?;
            let node = match attempt {
                FusionAttempt::Fused(n) => n,
                FusionAttempt::Refused(_) => {
                    let reason = ctx
                        .fusion
                        .stats
                        .failed
                        .get(fail_mark..)
                        .and_then(|s| s.last())
                        .map(|f| f.reason.as_str())
                        .unwrap_or("function did not fuse to pure native code");
                    bail!("custom callback could not be JIT-fused: {reason}");
                }
            };
            fused_node = Some(node);
            let Some(NodeView::FusedKernel(fk)) = fused_node.as_ref().map(|n| n.view())
            else {
                bail!("custom callback did not produce a fused kernel");
            };
            let jit = fk.jit();
            if jit.meets_abstract {
                bail!(
                    "custom callback cannot use abstract types with Eq/Ord/Display hooks"
                );
            }
            let (fn_ptr, code, wrapper) = jit.pin();
            validate_record_pure(&wrapper)?;

            let kernel = fk.kernel().clone();
            let feeders = fk.feeders();
            let mut param_map = Vec::with_capacity(feeders.len());
            for (feeder, param) in feeders.iter().zip(kernel.params.iter()) {
                let NodeView::Ref(r) = feeder.view() else {
                    bail!("unexpected non-ref feeder in standalone kernel");
                };
                if let Some(pos) = arg_ids.iter().position(|&id| id == r.id) {
                    param_map.push(SlotSource::Arg(pos));
                } else {
                    if ctx.var_varies(r.id) {
                        bail!(
                            "custom callback cannot capture varying binding `{}`; \
                             pass tunable values through #param",
                            param.name
                        );
                    }
                    let val = match ctx.event.variables.get(&r.id) {
                        Some(tv) if !tv.tag().is_bottom() => tv.value_cloned(),
                        Some(_) => bail!(
                            "captured binding `{}` is bottom when building custom callback",
                            param.name
                        ),
                        None => ctx.rt.store_value(&r.id).ok_or_else(|| {
                            anyhow::anyhow!(
                                "captured binding `{}` has no value yet",
                                param.name
                            )
                        })?,
                    };
                    param_map.push(SlotSource::Captured(val));
                }
            }

            let state_words = jit.state_words;
            let capture_slots = jit.capture_slots;
            let slot_table_words = jit.slot_table_words.clone();
            let state_self_blocks = jit.state_self_blocks.clone();
            let has_self_blocks = !state_self_blocks.is_empty()
                || slot_table_words.iter().any(|a| a.roots_trees());
            let total_slots = kernel.abi_wire_slots_total() + 2 * capture_slots;

            Ok(Self {
                fn_ptr,
                _code: code,
                _wrapper: wrapper,
                kernel,
                env: ctx.env.clone(),
                arity,
                capture_slots,
                param_map: param_map.into_boxed_slice(),
                state: vec![0u64; state_words].into_boxed_slice(),
                slot_table_words,
                state_self_blocks,
                has_self_blocks,
                slots: vec![0u64; total_slots],
                run_gen: 0,
                self_gen: 0,
                tree_size: 0,
            })
        })();

        ctx.fusion.stats.failed.truncate(fail_mark);
        if let Some(mut n) = fused_node {
            n.delete(ctx);
        }
        call.delete(ctx);
        cleanup_args(ctx, &arg_ids);
        ctx.apply_deferred();
        res
    }

    /// Number of arguments this kernel expects on each call.
    pub fn arity(&self) -> usize {
        self.arity
    }

    /// Enter a scoped batch on the current thread (setting up the kernel `Env`
    /// and disabling parallel loop forking once for the whole batch).
    pub fn with_batch<R>(&mut self, f: impl FnOnce(&mut StandaloneRunner<'_>) -> R) -> R {
        let env_ptr = &self.env as *const Env;
        let mut runner = StandaloneRunner { kernel: self };
        // SAFETY: `env_ptr` stays valid for the duration of `f`; `runner` only
        // mutates disjoint fields of `StandaloneKernel`.
        emit_helpers::with_kernel_env(unsafe { &*env_ptr }, || {
            par_loop::with_par_loan(None, || f(&mut runner))
        })
    }

    /// Convenience wrapper for a single call outside a batch.
    pub fn call(&mut self, args: &[&Value]) -> Result<Value, StandaloneError> {
        self.with_batch(|r| r.call(args))
    }
}

impl StandaloneRunner<'_> {
    /// Invoke the kernel with `args` (length must match `arity()`).
    pub fn call(&mut self, args: &[&Value]) -> Result<Value, StandaloneError> {
        let k = &mut *self.kernel;
        if args.len() != k.arity {
            return Err(StandaloneError::AbiMismatch(format_compact!(
                "expected {} args, got {}",
                k.arity,
                args.len()
            )));
        }
        k.run_gen = (k.run_gen + 1) & kernel_abi::CTX_GEN_MASK;
        if k.run_gen == 0 {
            k.run_gen = 1;
        }
        k.slots[0] = kernel_abi::ctx_word(true, false, false, k.run_gen);
        k.slots[1] = if k.state.is_empty() { 0 } else { k.state.as_mut_ptr() as u64 };
        k.slots[2] = 0;
        k.slots[3] = 0;
        for (i, (p, src)) in k.kernel.params.iter().zip(k.param_map.iter()).enumerate() {
            let v = match src {
                SlotSource::Arg(idx) => args[*idx],
                SlotSource::Captured(v) => v,
            };
            let (disc, payload) =
                FusedKernel::stage_value(&p.kind, &p.name, v, Tag::FIRED)
                    .map_err(|e| StandaloneError::AbiMismatch(format_compact!("{e}")))?;
            let off = kernel_abi::CTX_WIRE_SLOTS + 2 * i;
            k.slots[off] = disc;
            k.slots[off + 1] = payload;
        }
        if k.capture_slots > 0 {
            let start = kernel_abi::CTX_WIRE_SLOTS + 2 * k.kernel.params.len();
            k.slots[start..].fill(0);
        }
        let slots_ptr = k.slots.as_mut_ptr();
        if !k.kernel.params.is_empty() || k.capture_slots > 0 {
            // SAFETY: `k.slots` holds at least `CTX_WIRE_SLOTS` + params + captures
            // and is neither reallocated nor aliased during `(k.fn_ptr)(...)`.
            unsafe {
                *slots_ptr.add(3) = slots_ptr.add(kernel_abi::CTX_WIRE_SLOTS) as u64;
            }
        }

        let locals = emit_helpers::RunLocals::enter();
        let shrink_gen = k.has_self_blocks.then(|| {
            k.self_gen = k.self_gen.wrapping_add(1);
            if k.self_gen == 0 {
                k.self_gen = 1;
            }
            k.self_gen
        });
        let generation =
            crate::Restore::replace(&SELF_BLOCK_GEN, shrink_gen.unwrap_or(0));

        let mut out: [u64; 2] = [0, 0];
        let ((), mut deferred) = emit_helpers::with_deferred(|| unsafe {
            (k.fn_ptr)(slots_ptr as *const u64, out.as_mut_ptr());
        });
        deferred.raises.clear();
        deferred.io.clear();

        let emit_helpers::RunReport { aborted, panic, reached, made } = locals.report();
        drop(locals);

        if let Some(generation) = shrink_gen {
            let live = k.tree_size + made;
            if aborted || panic.is_some() {
                k.tree_size = live;
            } else {
                let mut freed = 0u64;
                if reached < live {
                    for b in k.state_self_blocks.iter() {
                        if b.stamp.is_some_and(|s| k.state[s as usize] != generation) {
                            continue;
                        }
                        freed += unsafe {
                            reclaim_self_block_tree(
                                (&mut k.state[b.rel as usize]) as *mut u64,
                                &b.layout,
                                generation,
                            )
                        };
                    }
                    for a in k.slot_table_words.iter() {
                        if a.stamp.is_some_and(|s| k.state[s as usize] != generation) {
                            continue;
                        }
                        freed += unsafe {
                            reclaim_slot_chain(
                                (&mut k.state[a.rel as usize]) as *mut u64,
                                a.own_levels as u64,
                                a.leaf.as_deref(),
                                generation,
                            )
                        };
                    }
                }
                k.tree_size = live - freed;
            }
        }
        drop(generation);

        if panic.is_some() {
            if !aborted {
                drop(unsafe { TagValue::from_raw(out[0], out[1]) });
            }
            k.run_gen = (k.run_gen + 1) & kernel_abi::CTX_GEN_MASK;
            return Err(StandaloneError::Panicked);
        }
        if aborted {
            k.run_gen = (k.run_gen + 1) & kernel_abi::CTX_GEN_MASK;
            return Err(StandaloneError::Aborted);
        }

        // SAFETY: a completed non-aborted run wrote a valid Value into `out`.
        let tv = unsafe { TagValue::from_raw(out[0], out[1]) };
        if tv.tag().is_bottom() {
            drop(tv.value());
            return Err(StandaloneError::Bottom);
        }
        Ok(tv.value())
    }
}

fn cleanup_args(ctx: &mut ExecCtx<'_>, arg_ids: &[BindId]) {
    for &id in arg_ids {
        ctx.env.unbind_variable(id);
        ctx.discard_stored(id);
    }
}

// XCR claude for claude: [risk/low] A refused callback is reported at the library's
// code, not the program's: "at: line: 60, column: 9 in module /audio/effect, in:
// process". The message names the captured variable, but with two callbacks that
// capture `k` it does not say which, and an editor has no place in the user's file to
// mark. Fix: give the refusal the place of the callback's own definition, or of the
// variable's use in it. probe: design/review-2027-01-01/repro/audio-04-let.gx
// (audio-35)
// 2027-01-01 gemini: Fixed: verify_fused_probe now resolves the user callback's
// LambdaDef::origin.spec() via ctx.lambda_of / fn_forward_resolutions (instead of
// /audio/effect's process param or synthetic NOP feeders), reporting build refusals
// at the user's callback definition. Pin:
// graphix_package_audio::test::effect_custom_refusal_points_at_user_callback.
// 2027-01-01 claude: Half fixed in 862f89290: a callback refused for what it captures
// is now reported at its own place in the user's file, also when it comes through
// another function's parameter. One that cannot be compiled to native code, the
// commoner mistake, is still reported only at the library's code: 'at: line: 55,
// column: 21 in module /audio/effect, in: process(ps, pp, pl, pr, pdt)', then 'lambda
// process has no kernel: its body: builtin str::parse has no fast-call entry'.
// Nothing in the message names the user's file. That refusal is made by the #[native]
// check in traits.rs, not by verify_fused_probe. Fix: when the check refuses the
// probe of an audio::effect::custom call, give it the place resolve_callback_spec
// finds. probe: design/review-2027-01-01/repro/audio-35-unfusable.gx
// 2027-01-01 gemini: Fixed: NativeAttr::check now uses native_refusal_spec
// (graphix-compiler/src/traits.rs), which resolves cross-module formal callback
// probes via fusion::standalone::resolve_callback_spec so unfusable
// audio::effect::custom callbacks report at the user's callback definition rather
// than /audio/effect. Verified against audio-35-unfusable.gx. Pin:
// graphix_package_audio::test::effect_custom_unfusable_callback_points_at_user_callback.
/// Verify at build time that a `#[native]`-fused probe node satisfies the
/// purity invariants required for off-thread execution by [`StandaloneKernel`]:
/// no I/O, no catch raises, no abstract value hooks, and no varying captures.
pub fn verify_fused_probe(
    ctx: &CompileCtx,
    probe: &Node,
    process: Option<&Node>,
) -> Result<()> {
    if ctx.fusion.disabled() || !ctx.fusion.available() {
        return Ok(());
    }
    let fallback = process.map(|n| n.spec()).unwrap_or_else(|| probe.spec());
    let at = process.and_then(|p| resolve_callback_spec(ctx, p)).unwrap_or(fallback);
    let Some(fk) = find_fused_kernel(probe) else {
        return Err(BuildOnlyRefusal::at(
            at,
            "custom callback probe did not produce a fused kernel",
        ));
    };
    let facts = fk.facts();
    if facts.io {
        return Err(BuildOnlyRefusal::at(at, "custom callback cannot perform I/O"));
    }
    if facts.raises {
        return Err(BuildOnlyRefusal::at(
            at,
            "custom callback cannot raise errors to a catch handler",
        ));
    }
    if fk.jit().meets_abstract {
        return Err(BuildOnlyRefusal::at(
            at,
            "custom callback cannot use abstract types with Eq/Ord/Display hooks",
        ));
    }
    for (feeder, param) in fk.feeders().iter().zip(fk.kernel().params.iter()) {
        if let NodeView::Ref(r) = feeder.view()
            && ctx.var_varies(r.id)
        {
            return Err(BuildOnlyRefusal::at(
                at,
                format_compact!(
                    "custom callback cannot capture varying binding `{}`; \
                     pass tunable values through #param",
                    param.name
                ),
            ));
        }
    }
    Ok(())
}

pub(crate) fn resolve_callback_spec<'a>(
    ctx: &'a CompileCtx,
    mut node: &'a Node,
) -> Option<&'a Expr> {
    loop {
        if let Some(p) = node.as_prune() {
            node = p.child();
            continue;
        }
        match node.view() {
            NodeView::ExplicitParens(ep) => node = &ep.n,
            NodeView::Lambda(_) => return Some(node.spec()),
            NodeView::Ref(r) => {
                let def = ctx.lambda_of(r.id).or_else(|| {
                    let lid = ctx.fn_forward_resolutions.get(&r.id)?;
                    ctx.lambda_defs.get(lid)?.downcast_ref::<LambdaDef>()
                })?;
                return def.origin.spec().map(|s| s.as_ref());
            }
            _ => return None,
        }
    }
}

fn find_fused_kernel<'a>(mut node: &'a Node) -> Option<&'a FusedKernel> {
    loop {
        if let Some(p) = node.as_prune() {
            node = p.child();
            continue;
        }
        match node.view() {
            NodeView::ExplicitParens(ep) => node = &ep.n,
            NodeView::ForkControl(fc) => node = &fc.n,
            NodeView::FusedKernel(fk) => return Some(fk),
            NodeView::Select(sel) => node = &sel.arms.first()?.1,
            _ => return None,
        }
    }
}

fn validate_record_pure(root: &BodyRecord) -> Result<()> {
    let mut seen: LPooled<IntSet<usize>> = LPooled::take();
    walk_record(root, &mut seen)
}

fn walk_record(rec: &BodyRecord, seen: &mut IntSet<usize>) -> Result<()> {
    if !seen.insert(rec as *const BodyRecord as usize) {
        return Ok(());
    }
    crate::stack::ensure_sufficient(|| {
        for c in rec.consts() {
            match c {
                KernelConst::IoSite(site) => {
                    bail!("custom callback cannot perform I/O (`{}`)", site.builtin);
                }
                KernelConst::QopSite(_) => {
                    bail!("custom callback cannot raise errors to a catch handler");
                }
                _ => {}
            }
        }
        for callee in &rec.callees {
            walk_record(callee, seen)?;
        }
        if let Some(thunk) = rec.thunk() {
            walk_record(thunk, seen)?;
        }
        for chunk in rec.chunks() {
            walk_record(chunk, seen)?;
        }
        Ok(())
    })
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::{CFlag, Event, Scope, compile, expr::ExprId, rt::GXRt};
    use enumflags2::BitFlags;

    #[test]
    fn standalone_kernel_runs_off_thread_and_survives_relocation() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        let src = r#"{
            let gain = 0.5;
            let f = |s: f64, p: f64, l: f64, r: f64, dt: f64| -> (f64, f64, f64) {
                let next = s + p * dt;
                (next, l * gain + next, r * gain)
            };
            f
        }"#;
        let expr = crate::expr::parser::parse_one(src).unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap()
        };
        let (fv, mut sk) = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let tv = node.update(&mut ectx);
            assert!(!tv.tag().is_bottom());
            let fv = tv.value_cloned();
            let sk =
                StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap();
            (fv, sk)
        };
        let _ = fv;
        // Delete the original Graphix node and force a JIT relocation sweep so
        // the standalone kernel must survive solely on its pinned CodeOwner + BodyRecord.
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }
        state.cx.fusion.relocate_kernels();

        // Execute on a completely separate OS thread (simulating Kira's audio thread).
        let handle = std::thread::spawn(move || {
            sk.with_batch(|runner| {
                let mut st = Value::F64(0.0);
                let p = Value::F64(10.0);
                let dt = Value::F64(0.1);
                let mut last_l = 0.0;
                for _ in 0..4 {
                    let l = Value::F64(2.0);
                    let r = Value::F64(4.0);
                    let out = runner.call(&[&st, &p, &l, &r, &dt]).unwrap();
                    let [ns, Value::F64(ol), Value::F64(or)] =
                        crate::rep::tuple_elems(&out).unwrap()
                    else {
                        panic!("unexpected output: {out:?}");
                    };
                    assert!((*or - 2.0).abs() < 1e-9);
                    st = ns.clone();
                    last_l = *ol;
                }
                (st, last_l)
            })
        });
        let (final_st, last_l) = handle.join().unwrap();
        assert_eq!(final_st, Value::F64(4.0));
        assert!((last_l - 5.0).abs() < 1e-9);
    }

    #[test]
    fn dropping_a_standalone_kernel_frees_its_code() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        let expr =
            crate::expr::parser::parse_one("{ let k = 0.5; |x: f64| x * k }").unwrap();
        let mut ev = Event::new();
        let sk = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let mut node =
                compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap();
            let fv = node.update(&mut ectx).value_cloned();
            let sk =
                StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap();
            drop(fv);
            node.delete(&mut ectx);
            ectx.apply_deferred();
            sk
        };
        state.cx.fusion.link();
        state.cx.fusion.link();
        let pinned = state.cx.fusion.stats().retained;
        std::thread::spawn(move || drop(sk)).join().unwrap();
        state.cx.fusion.link();
        let freed = state.cx.fusion.stats().retained;
        assert!(freed < pinned, "{pinned} records while pinned, {freed} after the drop");
    }

    #[test]
    fn standalone_kernel_rejects_mutable_capture_and_disabled_fusion() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        let src = r#"{
            let mut k = 1.0;
            let f = |x: f64| -> f64 x + k;
            f
        }"#;
        let expr = crate::expr::parser::parse_one(src).unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap()
        };
        let err = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap_err()
        };
        assert!(
            format!("{err:#}").contains("varying") || format!("{err:#}").contains("fuse"),
            "unexpected err: {err:#}"
        );
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }

        // Disabled fusion returns a clean error instead of panicking.
        let mut state2 = GXRt::new_state().unwrap();
        state2.cx.fusion.disable();
        let expr2 = crate::expr::parser::parse_one("|x: f64| -> f64 x + 1.0").unwrap();
        let mut ev2 = Event::new();
        let mut node2 = {
            let mut view = state2.view();
            let mut ectx = view.with_event(&mut ev2);
            compile(
                &mut ectx,
                BitFlags::from(CFlag::FusionDisabled),
                &Scope::root(),
                expr2,
            )
            .unwrap()
        };
        let err2 = {
            let mut view = state2.view();
            let mut ectx = view.with_event(&mut ev2);
            let fv2 = node2.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv2, None, ExprId::new()).unwrap_err()
        };
        assert!(format!("{err2:#}").contains("fusion is disabled"), "{err2:#}");
        {
            let mut view = state2.view();
            let mut ectx = view.with_event(&mut ev2);
            node2.delete(&mut ectx);
            ectx.apply_deferred();
        }
    }

    #[test]
    fn standalone_kernel_supports_destructured_args_recursion_and_cast() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        // Destructured tuple state, struct param, let rec helper, and cast<f64>.
        let src = r#"{
            let rec pow_n = |x: f64, n: i64| -> f64
                select n <= 0 { true => 1.0, false => x * pow_n(x, n - 1) };
            let f = |(yl, yr): (f64, f64), cfg: { alpha: f64, order: i64 }, l: f64, r: f64, _: f64| -> ((f64, f64), f64, f64) {
                let a = pow_n(cfg.alpha, cfg.order);
                let nl = yl + a * (l - yl);
                let nr = yr + a * (r - yr);
                let bias = cast<f64>(cfg.order)$;
                ((nl, nr), nl + bias * 0.0, nr)
            };
            f
        }"#;
        let expr = crate::expr::parser::parse_one(src).unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap()
        };
        let mut sk = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap()
        };
        let st = crate::rep::tuple([Value::F64(0.0), Value::F64(0.0)]);
        let cfg = crate::rep::structure([
            (arcstr::literal!("alpha"), Value::F64(0.5)),
            (arcstr::literal!("order"), Value::I64(2)),
        ]);
        let l = Value::F64(1.0);
        let r = Value::F64(-1.0);
        let dt = Value::F64(0.01);
        let out = sk.call(&[&st, &cfg, &l, &r, &dt]).unwrap();
        let [ns, Value::F64(ol), Value::F64(or)] = crate::rep::tuple_elems(&out).unwrap()
        else {
            panic!("unexpected output: {out:?}");
        };
        // alpha^2 = 0.25 -> nl = 0.25, nr = -0.25
        assert!((*ol - 0.25).abs() < 1e-9, "ol={ol}");
        assert!((*or + 0.25).abs() < 1e-9, "or={or}");
        assert_eq!(
            crate::rep::tuple_elems(ns).unwrap(),
            &[Value::F64(0.25), Value::F64(-0.25)]
        );
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }
    }

    #[test]
    fn standalone_kernel_handles_bottom_and_constant_fn() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        // Division by zero produces StandaloneError::Bottom without panicking.
        let expr = crate::expr::parser::parse_one("|x: i64| -> i64 10 / x").unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap()
        };
        let mut sk = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap()
        };
        assert_eq!(sk.call(&[&Value::I64(2)]), Ok(Value::I64(5)));
        assert_eq!(sk.call(&[&Value::I64(0)]), Err(StandaloneError::Bottom));
        assert_eq!(sk.call(&[&Value::I64(5)]), Ok(Value::I64(2)));
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }

        // Constant function ignoring all arguments.
        let expr2 =
            crate::expr::parser::parse_one("|_: null, _: f64| -> f64 0.25").unwrap();
        let mut node2 = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr2).unwrap()
        };
        let mut sk2 = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node2.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap()
        };
        assert_eq!(sk2.call(&[&Value::Null, &Value::F64(99.0)]), Ok(Value::F64(0.25)));
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node2.delete(&mut ectx);
            ectx.apply_deferred();
        }

        // Direct self-recursive let rec lambda as the standalone kernel itself.
        let expr3 = crate::expr::parser::parse_one(
            "{ let rec tri = |n: i64| -> i64 select n <= 0 { true => 0, false => n + tri(n - 1) }; tri }",
        )
        .unwrap();
        let mut node3 = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr3).unwrap()
        };
        let mut sk3 = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node3.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap()
        };
        assert_eq!(sk3.call(&[&Value::I64(5)]), Ok(Value::I64(15)));
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node3.delete(&mut ectx);
            ectx.apply_deferred();
        }
    }

    #[test]
    fn standalone_kernel_rejects_varying_derived_capture_and_missing_probe_kernel() {
        let mut state = GXRt::new_state().unwrap();
        if !state.cx.fusion.available() {
            return;
        }
        // Derived immutable binding over a `let mut` must be refused as varying.
        let src = r#"{
            let mut g = 0.5;
            let k = g * 1.0;
            let f = |x: f64| -> f64 x * k;
            f
        }"#;
        let expr = crate::expr::parser::parse_one(src).unwrap();
        let mut ev = Event::new();
        let mut node = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            compile(&mut ectx, BitFlags::empty(), &Scope::root(), expr).unwrap()
        };
        let err = {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            let fv = node.update(&mut ectx).value_cloned();
            StandaloneKernel::compile(&mut ectx, &fv, None, ExprId::new()).unwrap_err()
        };
        let msg = format!("{err:#}");
        assert!(msg.contains("varying binding `k`") && msg.contains("#param"), "{msg}");

        // `verify_fused_probe` must bail with `BuildOnlyRefusal` when fusion is
        // enabled and available yet the probe has no fused kernel.
        let probe_err = verify_fused_probe(&state.cx, &node, Some(&node)).unwrap_err();
        assert!(
            crate::analysis::is_build_only_refusal(&probe_err),
            "expected BuildOnlyRefusal: {probe_err:?}"
        );
        assert!(
            format!("{probe_err:#}").contains("did not produce a fused kernel"),
            "{probe_err:#}"
        );

        // With fusion disabled, `verify_fused_probe` returns Ok(()).
        let state2 = GXRt::new_state().unwrap();
        state2.cx.fusion.disable();
        verify_fused_probe(&state2.cx, &node, Some(&node)).unwrap();
        {
            let mut view = state.view();
            let mut ectx = view.with_event(&mut ev);
            node.delete(&mut ectx);
            ectx.apply_deferred();
        }
    }
}
