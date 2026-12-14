//! Call emission: cross-kernel lambda calls (site blocks, arg
//! marshalling, drops, pending cleanup) and the direct fastcall /
//! typed-fastcall path.

use super::lower::OwnCall;
use crate::{
    Node,
    expr::ExprId,
    fusion::{
        self, LambdaCallInfo,
        kernel_abi::{self, AbiKind, PrimType},
        lowering::{BuiltinCallSiteInfo, CaptureSlot, SiteDispatch, formal_arg},
    },
    node::callsite::CallSite,
    typ::{Brief, Type},
};
use anyhow::{Result, anyhow};
use compact_str::format_compact;
use cranelift_codegen::entity::EntityRef;
use cranelift_codegen::ir::{
    Block, BlockArg, FuncRef, Inst, InstBuilder, MemFlagsData, StackSlotData,
    StackSlotKind, Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::{FunctionBuilder, Variable};
use poolshark::local::LPooled;
use smallvec::SmallVec;

use super::{
    abi::{
        CompiledExpr, FIRE_TEST, JitEnv, LocalKind, MOVED, STALE, TAINT, ValueVar,
        clean_disc, emit_untainted_i64, is_tainted, prim_to_value_disc, propagate_flags,
        scalar_disc, value_disc,
    },
    body::{BodyCx, emit_into_slot, node_composite_source, node_is_bottom},
    lower::{
        CtxWord, KernelFns, LowerCtx, SiteLayout, StateWord, TruncAnchor, TruncLeaf,
        TruncRec,
    },
    nodes::{
        emit_bottom_placeholder, emit_const_node, narrow_value_to_kind, read_local_as,
    },
    record::KernelConst,
    scalar::{cast_u64_to_prim, prim_to_clif},
};

/// A stateless call with no argument is a constant: its value is its
/// fast fn's as the kernel is built, and it fires where a constant does.
fn emit_constant_call(
    cx: &mut BodyCx,
    info: &BuiltinCallSiteInfo,
) -> Result<CompiledExpr> {
    let value = match &info.dispatch {
        SiteDispatch::Fast { f, .. } => f(&[]),
        SiteDispatch::Typed { f, typ, .. } => f(cx.ctx.type_env, typ, &[]),
        SiteDispatch::Cast { .. } | SiteDispatch::Io { .. } => None,
    };
    match value {
        Some(v) => emit_const_node(cx, &v, &info.return_type),
        None => Err(anyhow!("emit_clif: a call with no argument and no value")),
    }
}

/// Emit a fusable call ([`SiteDispatch`]): marshal `args` as (disc,
/// payload) pairs into a stack buffer the trampoline views as
/// `&[Value]`, dispatch, release what this site owned, then decode the
/// returned pair per the static return shape. The trampoline derives
/// the production's tag from the arg taint/stale masks and returns it
/// in-band on the disc: a bottomed or quiet result rides to its
/// consumers as data, never as a whole-kernel abort.
pub(crate) fn emit_builtin_call_node(
    cx: &mut BodyCx,
    info: &BuiltinCallSiteInfo,
    args: &[&Node],
    order: &[usize],
) -> Result<CompiledExpr> {
    let ret_abi = kernel_abi::abi_kind(&info.return_type);
    if ret_abi.is_none() {
        return Err(anyhow!("emit_clif: call with a non-fusable return"));
    }
    if args.is_empty() {
        return emit_constant_call(cx, info);
    }
    if args.len() > 64 {
        return Err(anyhow!(
            "emit_clif: call with more than 64 args — the taint mask is one word"
        ));
    }
    let slot = cx.b.create_sized_stack_slot(StackSlotData::new(
        StackSlotKind::ExplicitSlot,
        (16 * args.len().max(1)) as u32,
        3,
    ));
    let mut drops: SmallVec<[OwnedDrop; 8]> = SmallVec::new();
    let mut arg_discs: SmallVec<[Option<ClifValue>; 8]> =
        smallvec::smallvec![None; args.len()];
    // in the call's update order; an owned arg is held while the later
    // args emit (an emission error abandons the body, its holds with it)
    for &i in order {
        let (arg_node, t) = (args[i], &info.arg_types[i]);
        // The buffer is laid out by `info.arg_types`, so only the
        // `AbiKind` needs to agree, not the exact `Type`.
        let Some(frozen) = kernel_abi::freeze_for_abi_normalized(arg_node.typ()) else {
            return Err(anyhow!(
                "emit_clif: call arg type {} doesn't freeze concrete",
                Brief(arg_node.typ())
            ));
        };
        let kind = kernel_abi::abi_kind(t);
        if kernel_abi::abi_kind(&frozen) != kind {
            return Err(anyhow!(
                "emit_clif: call arg shape {} disagrees with the \
                 discovered arg type {}",
                Brief(&frozen),
                Brief(t)
            ));
        }
        let cv = arg_node.emit_clif(cx)?;
        arg_discs[i] = Some(cv.disc);
        // The stored disc must be clean or the fn sees a corrupt Value;
        // the arg's own disc carries its taint to the masks. The fn
        // borrows the buffer, so owned args are released after the call.
        let (disc, payload) = match kind {
            Some(AbiKind::Scalar(p)) => {
                (cx.b.ins().iconst(types::I64, prim_to_value_disc(p)), cv.payload)
            }
            Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
                (cx.b.ins().iconst(types::I64, value_disc::ARRAY), cv.payload)
            }
            Some(AbiKind::String) => {
                (cx.b.ins().iconst(types::I64, value_disc::STRING), cv.payload)
            }
            // A bare-null arg is a value-shape pair with the Null disc.
            Some(
                AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null,
            ) => (clean_disc(cx.b, cv.disc), cv.payload),
            Some(AbiKind::Unit) => {
                return Err(anyhow!("emit_clif: call arg has Unit type"));
            }
            None => {
                return Err(anyhow!("emit_clif: call arg with non-fusable type"));
            }
        };
        if let Some(k) =
            kind.and_then(|k| owned_drop_kind(k, node_composite_source(cx, arg_node)))
        {
            hold_owned(cx, &mut drops, (k, cv));
        }
        cx.b.ins().stack_store(types::I64, disc, slot, (16 * i) as i32);
        cx.b.ins().stack_store(types::I64, payload, slot, (16 * i + 8) as i32);
    }
    release_owned(cx, drops.len());
    let arg_discs =
        arg_discs.into_iter().collect::<Option<SmallVec<[ClifValue; 8]>>>().ok_or_else(
            || anyhow!("emit_clif: a call's update order misses an argument"),
        )?;
    // A tainted arg is a mask bit, not a reason to skip emission; the
    // trampoline bottoms the call.
    let mut taint_mask = cx.b.ins().iconst(types::I64, 0);
    for (i, d) in arg_discs.iter().enumerate() {
        let t = is_tainted(cx.b, *d);
        let t64 = cx.b.ins().uextend(types::I64, t);
        let bit = cx.b.ins().ishl_imm_u(t64, i as i64);
        taint_mask = cx.b.ins().bor(taint_mask, bit);
    }
    // an `Io` call answers its trigger alone for untainted non-trigger
    // arguments; tainted non-trigger arguments keep their own staleness so
    // transitions to bottom clear downstream bindings.
    let trigger = match &info.dispatch {
        SiteDispatch::Io { trigger, .. } => Some(*trigger),
        _ => None,
    };
    let stale_mask = {
        let mut raw_stale_mask = cx.b.ins().iconst(types::I64, 0);
        for (i, d) in arg_discs.iter().enumerate() {
            let s = cx.b.ins().band_imm_u(*d, FIRE_TEST);
            let sb = cx.b.ins().icmp_imm_s(IntCC::NotEqual, s, 0);
            let s64 = cx.b.ins().uextend(types::I64, sb);
            let bit = cx.b.ins().ishl_imm_u(s64, i as i64);
            raw_stale_mask = cx.b.ins().bor(raw_stale_mask, bit);
        }
        // XCR gemini for gemini: [bug/critical] `emit_fastcall` zeroes `stale_mask`
        // whenever `born_flag != 0` and `wake_flag == 0`, ignoring the actual `STALE`
        // bits on argument discs. Under `View::Birth` (such as a `fresh` block's entry)
        // or `View::Step`, a fused fastcall (e.g. `str::len`) over a standing
        // `StaleBottom` input passes `stale_mask = 0` to `fast_dispatch`, promoting
        // `StaleBottom` to `FreshBottom` (and `Stale` to `Fired`) and causing an
        // interpreter-vs-JIT divergence where downstream consumers such as `any()` lose
        // their held value. Remove the `genuine` override on `stale_mask` so
        // `fast_dispatch` derives its output tag directly from `arg_discs`, matching
        // `CachedArgs::update_inner` and other fused nodes. probe:
        // design/review-2026-12-12/repro/x-engine-firing-jit-fastcall-stale-bottom.gx
        // (x-engine-firing-01)
        // 2026-12-13 gemini: emit_fastcall preserves stale_mask at birth instead of
        // clearing it when genuine is set; pin
        // lang::cr_w2d::x_engine_firing_01_fastcall_preserves_stale_bottom
        match trigger {
            Some(t) => {
                let others = (u64::MAX >> (64 - args.len())) & !(1u64 << t);
                let untainted = cx.b.ins().bnot(taint_mask);
                let force_stale = cx.b.ins().band_imm_u(untainted, others as i64);
                cx.b.ins().bor(raw_stale_mask, force_stale)
            }
            None => raw_stale_mask,
        }
    };
    let base = cx.b.ins().stack_addr(types::I64, slot, 0);
    let n = cx.b.ins().iconst(types::I64, args.len() as i64);
    let call = match &info.dispatch {
        SiteDispatch::Fast { name, f } => {
            let fp = cx.const_ptr(KernelConst::FastFn { name: name.clone(), f: *f })?;
            cx.call_helper("graphix_fastcall", &[fp, base, n, taint_mask, stale_mask])?
        }
        SiteDispatch::Io { name, f, trigger, arg, typ } => {
            let fp = cx.const_ptr(KernelConst::FastFn { name: name.clone(), f: *f })?;
            let site = crate::IoSite::new(name.clone(), arg.clone(), typ);
            let site = cx.const_ptr(KernelConst::IoSite(Box::new(site)))?;
            let bit = cx.b.ins().iconst(types::I64, 1i64 << *trigger);
            cx.call_helper(
                "graphix_iocall",
                &[fp, site, base, n, taint_mask, stale_mask, bit],
            )?
        }
        SiteDispatch::Typed { name, f, typ } => {
            let fp = cx.const_ptr(KernelConst::TypedFn { name: name.clone(), f: *f })?;
            let tp = cx.interned_type(&Type::Fn(typ.clone()))?;
            cx.call_helper(
                "graphix_typedcall",
                &[fp, tp, base, n, taint_mask, stale_mask],
            )?
        }
        SiteDispatch::Cast { target, source, check_keys } => {
            let fp = cx.const_ptr(KernelConst::Cast)?;
            let pair =
                Type::Tuple(crate::GcSlice::from_iter([target.clone(), source.clone()]));
            let tp = cx.interned_type(&pair)?;
            let check_keys = cx.b.ins().iconst(types::I64, *check_keys as i64);
            cx.call_helper(
                "graphix_castcall",
                &[fp, tp, base, n, taint_mask, stale_mask, check_keys],
            )?
        }
    };
    emit_owned_drops(cx.b, cx.ctx, &drops)?;
    let (raw0, raw1) = (call[0], call[1]);
    let dmerge = cx.b.create_block();
    let pay_ty = match ret_abi {
        Some(AbiKind::Scalar(p)) => prim_to_clif(p),
        _ => types::I64,
    };
    cx.b.append_block_param(dmerge, types::I64);
    cx.b.append_block_param(dmerge, pay_ty);
    // a value the call computes moved when an argument it reads did; an
    // `Io` call's result follows its trigger alone

    // XCR gemini for gemini: [bug/high] Both fused `SiteDispatch::Io` (here and where
    // `stale_mask` forces non-trigger arguments stale) and `PrintCall::update` in
    // `graphix-package-core` discard `#dest`'s `FIRED` and `MOVED` bits when `#dest`
    // transitions to or from bottom. Because `PrintCall::update` returns
    // `self.out.set_bottom_as(msg.tag())` and the JIT forces `#dest` stale and masks
    // `moved` to `trigger` (`msg`) alone, `let y = dbg(#dest: d, 42)` (in both
    // node-walk and `#[native]` JIT) emits `STALE_BOTTOM` without `MOVED` when `d` goes
    // to `never()`, never clearing `rt.store` and staying stuck non-bottom forever
    // while inline `dbg(#dest: d, 42)` goes bottom. Propagate bottom/recovery
    // transitions from `#dest` into the output tag's `FIRED`/`MOVED` bits in both
    // `PrintCall::update` and `SiteDispatch::Io` (`graphix_iocall` / `emit_fastcall`)
    // while still gating the I/O side effect on `trigger` alone. probe:
    // design/review-2026-12-12/repro/x-sleep-wake-dbg-dest-bottom.gx (x-sleep-wake-06)
    // 2026-12-13 gemini: SiteDispatch::Io in fusion/emit/call.rs forces non-trigger
    // args stale only when untainted and propagates MOVED across bottom transitions and
    // non-bottom recovery (PrintCall::update half is W2-C x-sleep-wake-08); pin
    // lang::cr_w2d::x_sleep_wake_06_jit_dbg_dest_bottom_transitions
    const _: () = assert!((STALE as u64) >> 1 == MOVED as u64);
    const _: () = assert!((TAINT as u64) >> 2 == MOVED as u64);
    let raw_stale = cx.b.ins().band_imm_u(raw0, STALE);
    let out_stale = cx.b.ins().ushr_imm_u(raw_stale, 1);
    let raw_taint = cx.b.ins().band_imm_u(raw0, TAINT);
    let raw_untainted = cx.b.ins().bxor_imm_u(raw_taint, TAINT);
    let out_untainted = cx.b.ins().ushr_imm_u(raw_untainted, 2);
    let moved = match trigger {
        Some(t) => {
            let mut m = cx.b.ins().band_imm_u(arg_discs[t], MOVED);
            for (i, &d) in arg_discs.iter().enumerate() {
                if i == t {
                    continue;
                }
                let dt = cx.b.ins().band_imm_u(d, TAINT);
                let d_tainted = cx.b.ins().ushr_imm_u(dt, 2);
                let ds = cx.b.ins().band_imm_u(d, STALE);
                let d_fired = cx.b.ins().bxor_imm_u(ds, STALE);
                let d_not_stale = cx.b.ins().ushr_imm_u(d_fired, 1);
                let d_moved = cx.b.ins().band_imm_u(d, MOVED);
                let d_active = cx.b.ins().bor(d_not_stale, d_moved);
                let on_live = cx.b.ins().band(out_untainted, d_active);
                let on_tainted = cx.b.ins().band(d_tainted, d_moved);
                let contrib = cx.b.ins().bor(on_live, on_tainted);
                m = cx.b.ins().bor(m, contrib);
            }
            m
        }
        None => {
            let mut moved = cx.b.ins().iconst(types::I64, 0);
            for d in arg_discs.iter() {
                let m = cx.b.ins().band_imm_u(*d, MOVED);
                moved = cx.b.ins().bor(moved, m);
            }
            moved
        }
    };
    let moved = cx.b.ins().band(moved, out_stale);
    // The returned disc's TAINT/STALE bits are the production's tag.
    let tagbits = cx.b.ins().band_imm_u(raw0, TAINT | STALE);
    let tagbits = cx.b.ins().bor(tagbits, moved);
    match ret_abi {
        Some(AbiKind::Scalar(p)) => {
            // A bottom's placeholder payload is harmless garbage, guarded
            // by its TAINT bit.
            let value = cast_u64_to_prim(cx.b, raw1, p);
            let base = scalar_disc(cx.b, p);
            let disc = cx.b.ins().bor(base, tagbits);
            cx.b.ins().jump(dmerge, &[BlockArg::Value(disc), BlockArg::Value(value)]);
        }
        Some(AbiKind::Unit | AbiKind::Null) => {
            // The tag still rides so a bound unit local reads honestly.
            let base = cx.b.ins().iconst(types::I64, value_disc::NULL);
            let disc = cx.b.ins().bor(base, tagbits);
            cx.b.ins().jump(dmerge, &[BlockArg::Value(disc), BlockArg::Value(raw1)]);
        }
        Some(
            AbiKind::String
            | AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::Variant
            | AbiKind::Nullable
            | AbiKind::Value,
        ) => {
            // A bottom return carries only a placeholder payload: never
            // adopt it. A String/composite return whose disc is the wrong
            // shape violated its declared type; adopting its payload as
            // ArcStr/ValArray bits would be UB, so it takes the same path.
            let bad_bl = cx.b.create_block();
            let ok_bl = cx.b.create_block();
            let t = is_tainted(cx.b, raw0);
            let expected_disc: Option<i64> = match ret_abi {
                Some(AbiKind::String) => Some(value_disc::STRING),
                Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
                    Some(value_disc::ARRAY)
                }
                _ => None,
            };
            let bad = match expected_disc {
                Some(exp) => {
                    let clean0 = clean_disc(cx.b, raw0);
                    let mismatch = cx.b.ins().icmp_imm_s(IntCC::NotEqual, clean0, exp);
                    cx.b.ins().bor(t, mismatch)
                }
                None => t,
            };
            cx.b.ins().brif(bad, bad_bl, &[], ok_bl, &[]);
            cx.b.switch_to_block(bad_bl);
            cx.b.seal_block(bad_bl);
            // An untainted result of the wrong shape is an invariant
            // violation; the helper does not return. A bottom's
            // placeholder pair owns nothing and passes.
            {
                let untainted = cx.b.ins().icmp_imm_s(IntCC::Equal, t, 0);
                let bad_shape_bl = cx.b.create_block();
                let cont_bl = cx.b.create_block();
                cx.b.ins().brif(untainted, bad_shape_bl, &[], cont_bl, &[]);
                cx.b.switch_to_block(bad_shape_bl);
                cx.b.seal_block(bad_shape_bl);
                cx.call_helper("graphix_shape_mismatch", &[raw0])?;
                cx.b.ins().jump(cont_bl, &[]);
                cx.b.switch_to_block(cont_bl);
                cx.b.seal_block(cont_bl);
            }
            let ph = emit_bottom_placeholder(cx, &info.return_type, tagbits)?;
            cx.b.ins()
                .jump(dmerge, &[BlockArg::Value(ph.disc), BlockArg::Value(ph.payload)]);
            cx.b.switch_to_block(ok_bl);
            cx.b.seal_block(ok_bl);
            let (disc, pay) = match ret_abi {
                Some(AbiKind::String) => {
                    let base = cx.b.ins().iconst(types::I64, value_disc::STRING);
                    (cx.b.ins().bor(base, tagbits), raw1)
                }
                Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
                    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
                    (cx.b.ins().bor(base, tagbits), raw1)
                }
                // `raw0` is the real Value disc with the tag already in-band,
                // but for what its arguments moved
                _ => (cx.b.ins().bor(raw0, moved), raw1),
            };
            cx.b.ins().jump(dmerge, &[BlockArg::Value(disc), BlockArg::Value(pay)]);
        }
        None => unreachable!("refused above"),
    }
    cx.b.switch_to_block(dmerge);
    cx.b.seal_block(dmerge);
    let params = cx.b.block_params(dmerge);
    Ok(CompiledExpr::new(params[0], params[1]))
}

/// Where a composite expression's pointer came from: whether a transfer
/// into a slot needs a refcount bump (`Borrowed`) or not (`Owned`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompositeSource {
    /// A fresh owned pointer; transfer as-is.
    Owned,
    /// A read of a binding that still owns the pointer; clone before
    /// transferring or a later drop frees the shared buffer.
    Borrowed,
}

/// An owned value the emitter drops after its consumer: its kind and
/// its words. A call's argument is one: args pass borrowed (the callee
/// clones every composite/value param on entry).
pub(super) type OwnedDrop = (LocalKind, CompiledExpr);

/// Record an owned argument for the drop after its call, and hold it
/// while the arguments after it emit, so a pending exit they take frees
/// it ([`release_owned`] ends the holds once the last one emitted).
pub(super) fn hold_owned(
    cx: &mut BodyCx,
    drops: &mut SmallVec<[OwnedDrop; 8]>,
    d: OwnedDrop,
) {
    drops.push(d);
    cx.hold(d.0, d.1);
}

/// End `n` holds [`hold_owned`] made.
pub(super) fn release_owned(cx: &mut BodyCx, n: usize) {
    for _ in 0..n {
        cx.release();
    }
}

/// One entry in the flat formals+captures list [`emit_lambda_call_node`]
/// marshals: a call-site arg Node or a capture read from the calling
/// kernel's env.
enum LambdaCallSlot<'a> {
    Arg(&'a Node, Type),
    Cap(&'a CaptureSlot),
}

impl LambdaCallSlot<'_> {
    fn typ(&self) -> &Type {
        match self {
            LambdaCallSlot::Arg(_, t) => t,
            LambdaCallSlot::Cap(c) => &c.typ,
        }
    }
}

/// The callee's context word: born as we are. A first call is a body's
/// entry, not a birth. A tail-loop body reuses every call site's block across
/// iterations, so it zeroes `run_gen` to disable loop result caching in its
/// callees (and transitively theirs).
fn emit_callee_context_word(cx: &mut BodyCx) -> ClifValue {
    let run_gen = if cx.ctx.kernel.has_tail_loop {
        cx.b.ins().iconst(types::I64, 0)
    } else {
        cx.ctx.run_gen
    };
    CtxWord { born: cx.born_flag(), wake: cx.ctx.wake_flag, run_gen }.encode(cx.b)
}

/// Claim a contiguous run from this body's channel and rebase the callee's
/// anchors and activation roots onto it.
fn claim_block_run(cx: &mut BodyCx, layout: &SiteLayout) -> ClifValue {
    assert!(layout.words > 0);
    assert_eq!(cx.env.loop_depth, 0);
    let chan = cx.ctx.claims_channel();
    let first = chan.claim();
    for _ in 1..layout.words {
        chan.claim();
    }
    let rel0 = (first / 8) as u32;
    chan.self_blocks.borrow_mut().extend(layout.self_blocks.iter().map(|b| {
        kernel_abi::SelfBlock {
            rel: rel0 + b.rel,
            stamp: b.stamp.map(|s| rel0 + s),
            layout: b.layout.clone(),
        }
    }));
    chan.anchors.borrow_mut().extend(layout.anchors.iter().map(|a| {
        kernel_abi::SiteAnchor {
            rel: rel0 + a.rel,
            own_levels: a.own_levels,
            stamp: a.stamp.map(|s| rel0 + s),
            leaf: a.leaf.clone(),
        }
    }));
    cx.claimed_word(first).0
}

/// Emit the per-call-site state block argument for a cross-kernel call
/// (wire slot 2): storage for the callee's interior memory, owned by
/// this caller and sized by the callee's recorded `SiteLayout`.
///
/// - A self-call → a node in a lazily grown per-activation block tree.
/// - Callee claims nothing → `0`; its null-guards give no-memory semantics.
/// - Root call site → a contiguous run of words in this body's own space.
/// - In-loop call site → one block per slot coordinate, the leaf of an
///   owning chain over all open frames, `words` stride per slot.
fn emit_site_block(
    cx: &mut BodyCx,
    info: &LambdaCallInfo,
    is_self: bool,
    site: ExprId,
) -> Result<ClifValue> {
    let key = kernel_abi::kernel_key(&info.kernel);
    let layout = match cx.callee_site_layout(key) {
        // No recorded layout means the callee is still being emitted: a
        // self-call, since mutual cycles de-fuse at the static call
        // edge. Recursion depth is a run-time fact, so a self-call roots
        // a lazily grown tree of per-activation blocks instead of
        // carving a block out of ours.
        None => {
            // Passing 0 would run the callee with no interior memory, a
            // silent divergence; de-fuse loudly instead.
            if !is_self {
                return Err(anyhow!(
                    "emit_clif: non-self recursive edge reached site-block \
                     emission — mutual cycles refuse at the call site"
                ));
            }
            if !std::ptr::eq(&*info.kernel, cx.ctx.kernel) {
                return Err(anyhow!(
                    "emit_clif: a self-call site names another kernel — de-fuse"
                ));
            }
            let word = match cx.env.loop_depth {
                0 => {
                    let Some(off) = cx.claim_self_block_word() else {
                        return Err(anyhow!(
                            "emit_clif: no per-activation block root for a self-call \
                             — de-fuse"
                        ));
                    };
                    let base = cx.site_ptr();
                    cx.b.ins().iadd_imm_s(base, off as i64)
                }
                _ => slot_root_word(cx)?,
            };
            // The size is read at run time from `site_block_words`: our own
            // layout is not final while we are still emitting into it.
            let desc = cx.const_ptr(KernelConst::SiteBlockWords)?;
            let call = cx.call_helper("graphix_site_child_block", &[word, desc])?;
            return Ok(call[0]);
        }
        Some(l) => l.clone(),
    };
    claim_callee_block(cx, &layout, site)
}

/// A static callee's block, carved out of this body's memory: in a loop,
/// its slot's in the table the loop's preheader sized, else (a site the
/// preheader did not see) in the table the chain reaches this iteration.
fn claim_callee_block(
    cx: &mut BodyCx,
    layout: &SiteLayout,
    site: ExprId,
) -> Result<ClifValue> {
    if layout.words == 0 {
        return Ok(cx.b.ins().iconst(types::I64, 0));
    }
    if cx.env.loop_depth == 0 {
        return Ok(claim_block_run(cx, layout));
    }
    let (idx, table) = match cx.callee_block_table(site) {
        Some(t) => t,
        None => in_loop_table(cx, |cx, dirs, leaf| callee_table(cx, layout, dirs, leaf))?,
    };
    let i = cx.b.use_var(idx);
    let off = cx.b.ins().imul_imm_s(i, (layout.words as i64) * 8);
    Ok(cx.b.ins().iadd(table, off))
}

/// The address of this slot's root word for a self-call in a loop: a
/// [`kernel_abi::SlotRoots`] chain of this body, one root per slot.
fn slot_root_word(cx: &mut BodyCx) -> Result<ClifValue> {
    let (idx, table) = in_loop_table(cx, |cx, dirs, leaf| {
        let claim = cx.claim_slot_roots(dirs.len() as u32).ok_or_else(|| {
            anyhow!("emit_clif: no per-slot activation root for a self-call in a loop — de-fuse")
        })?;
        let leaf_rt = cx.child_roots_leaf();
        chain_leaf(cx, 1, Some(leaf_rt), claim, dirs, leaf)
    })?;
    let i = cx.b.use_var(idx);
    let off = cx.b.ins().ishl_imm_u(i, 3);
    Ok(cx.b.ins().iadd(table, off))
}

/// A leaf table `make` builds this iteration for the innermost open loop,
/// through every enclosing one, with the loop's slot ordinal; its truncate
/// record goes with the innermost loop.
fn in_loop_table(
    cx: &mut BodyCx,
    make: impl FnOnce(
        &mut BodyCx,
        &[(ClifValue, ClifValue, Variable)],
        (ClifValue, ClifValue),
    ) -> Result<(ClifValue, TruncRec)>,
) -> Result<(Variable, ClifValue)> {
    let frames: smallvec::SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
        let fs = cx.ctx.slot_tables.borrow();
        debug_assert_eq!(
            fs.len(),
            cx.env.loop_depth as usize,
            "slot-table frames out of sync with loop depth"
        );
        fs.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
    };
    let n_dirs = frames.len() - 1;
    let (llen, ldisc, lidx) = frames[n_dirs];
    let (table, rec) = make(cx, &frames[..n_dirs], (llen, ldisc))?;
    if let Some(f) = cx.ctx.slot_tables.borrow_mut().last_mut() {
        f.pending.push(rec);
    }
    Ok((lidx, table))
}

/// A callee's blocks for every slot of the innermost loop `leaf` (its
/// length and source disc), `layout.words` a slot, in a table reached
/// from an anchor of this body through the enclosing loops `dirs`. The
/// truncate record goes with the loop the table is the leaf of: its len-0
/// epochs never reach this ensure, so every enclosing loop's exit
/// re-ensures it to truncate on a shrink.
pub(super) fn callee_table(
    cx: &mut BodyCx,
    layout: &SiteLayout,
    dirs: &[(ClifValue, ClifValue, Variable)],
    leaf: (ClifValue, ClifValue),
) -> Result<(ClifValue, TruncRec)> {
    let leaf_rt = if layout.anchors.is_empty() && layout.self_blocks.is_empty() {
        None
    } else {
        Some(triomphe::Arc::new(kernel_abi::SiteLeaf {
            stride: layout.words,
            anchors: layout.anchors.clone(),
            self_blocks: layout.self_blocks.clone(),
            key: None,
        }))
    };
    let claim = cx.claim_anchor(dirs.len() as u32, leaf_rt.clone());
    chain_leaf(cx, layout.words, leaf_rt, claim, dirs, leaf)
}

/// The leaf table of `stride` words a slot that `leaf_rt` describes,
/// reached from the anchor `claim` through the enclosing loops `dirs`,
/// sized for the innermost loop `leaf`; and its truncate record.
pub(super) fn chain_leaf(
    cx: &mut BodyCx,
    stride: u32,
    leaf_rt: Option<triomphe::Arc<kernel_abi::SiteLeaf>>,
    (trunc, anchor): (TruncAnchor, StateWord),
    dirs: &[(ClifValue, ClifValue, Variable)],
    leaf: (ClifValue, ClifValue),
) -> Result<(ClifValue, TruncRec)> {
    let n_dirs = dirs.len();
    let rec = TruncRec {
        anchor: trunc,
        n_dirs: n_dirs as u32,
        leaf: match &leaf_rt {
            None => TruncLeaf::Table { stride },
            Some(l) => TruncLeaf::Blocks(l.clone()),
        },
    };
    let (llen, ldisc) = leaf;
    let leaf_ptr = match &leaf_rt {
        None => cx.b.ins().iconst(types::I64, 0),
        Some(l) => cx.const_ptr(KernelConst::SiteLeaf(l.clone()))?,
    };
    let word_addr = cx.emit_dir_walk(anchor.0, dirs, n_dirs, leaf_ptr)?;
    let lvalid = emit_untainted_i64(cx.b, ldisc);
    let table = ensure_leaf(
        cx,
        word_addr,
        llen,
        lvalid,
        &rec.leaf,
        leaf_ptr,
        n_dirs == 0 && cx.ctx.chunk,
    )?;
    Ok((table, rec))
}

/// Ensure the leaf table described by `leaf` at `word` for `len` slots
/// (`valid` nonzero when the loop's source is untainted). When `shared` is
/// set, the table was sized before a chunk fork and is read-only here.
pub(super) fn ensure_leaf(
    cx: &mut BodyCx,
    word: ClifValue,
    len: ClifValue,
    valid: ClifValue,
    leaf: &TruncLeaf,
    leaf_ptr: ClifValue,
    shared: bool,
) -> Result<ClifValue> {
    if shared {
        let stride = match leaf {
            TruncLeaf::Table { stride } => *stride,
            TruncLeaf::Blocks(l) => l.stride,
        };
        let words = cx.b.ins().imul_imm_s(len, stride as i64);
        return Ok(
            cx.call_helper("graphix_slot_state_table_shared", &[word, words, valid])?[0]
        );
    }
    Ok(match leaf {
        TruncLeaf::Table { stride } => {
            let words = cx.b.ins().imul_imm_s(len, *stride as i64);
            let own0 = cx.b.ins().iconst(types::I64, 0);
            cx.call_helper(
                "graphix_slot_state_table",
                &[word, words, valid, own0, leaf_ptr],
            )?[0]
        }
        TruncLeaf::Blocks(_) => {
            cx.call_helper("graphix_slot_state_blocks", &[word, len, valid, leaf_ptr])?[0]
        }
    })
}

fn callee_results(
    cx: &mut BodyCx,
    inst: Inst,
    fn_name: &str,
) -> Result<(ClifValue, ClifValue)> {
    let results = cx.b.inst_results(inst);
    if results.len() != 2 {
        return Err(anyhow!(
            "lambda call `{fn_name}`: callee returned {} values, expected 2",
            results.len()
        ));
    }
    Ok((results[0], results[1]))
}

/// The flat formals-then-captures list a cross-kernel call marshals,
/// validated against the callee's signature. Slots are typed from the
/// callee (`info.arg_types`): those types were resolved and frozen at
/// build time, and env is unavailable at emit time to resolve the
/// caller-side node type.
fn call_slots<'a>(
    cs: &'a CallSite,
    info: &'a LambdaCallInfo,
) -> Result<LPooled<Vec<LambdaCallSlot<'a>>>> {
    let fn_name = &info.kernel.fn_name;
    let ftype = cs
        .resolved_ftype()
        .or_else(|| cs.ftype())
        .ok_or_else(|| anyhow!("lambda call `{fn_name}`: no resolved FnType"))?;
    let skipped = &info.kernel.skipped_args;
    let n_formal =
        info.arg_types.len().checked_sub(info.captures.len()).ok_or_else(|| {
            anyhow!(
                "lambda call `{fn_name}`: signature has fewer inputs than \
                 captures — discovery drift"
            )
        })?;
    if ftype.args.len() != n_formal + skipped.len() {
        return Err(anyhow!(
            "lambda call `{fn_name}`: call-site FnType has {} formals, \
             kernel signature has {n_formal} (+{} skipped fn) — de-fuse",
            ftype.args.len(),
            skipped.len()
        ));
    }
    let mut slots: LPooled<Vec<LambdaCallSlot>> = LPooled::take();
    let mut sig_idx = 0usize;
    for i in 0..ftype.args.len() {
        let node = formal_arg(cs, &ftype, i).ok_or_else(|| {
            anyhow!("lambda call `{fn_name}`: missing call-site arg node")
        })?;
        // A skipped fn formal has no callee slot (its uses are
        // statically-resolved calls baked at build time). Its arg node
        // is not emitted, so one carrying an effect must de-fuse.
        if skipped.contains(&(i as u32)) {
            if !super::flow::stmt_subtree_effect_free(node) {
                return Err(anyhow!(
                    "lambda call `{fn_name}`: skipped fn-formal arg carries \
                     an effect — de-fuse so the node-walk runs it"
                ));
            }
            continue;
        }
        slots.push(LambdaCallSlot::Arg(node, info.arg_types[sig_idx].clone()));
        sig_idx += 1;
    }
    for cap in &info.captures {
        slots.push(LambdaCallSlot::Cap(cap));
    }
    for s in &*slots {
        // Bottom unifies with any signature type, so a Bottom-typed arg
        // node is gated on the node itself.
        if let LambdaCallSlot::Arg(n, _) = s
            && node_is_bottom(n)
        {
            return Err(fusion::blocker(
                n.spec(),
                format_compact!(
                    "lambda call `{fn_name}`: Bottom-typed arg in value \
                     position — subtree node-walks"
                ),
            ));
        }
        if matches!(kernel_abi::abi_kind(s.typ()), Some(AbiKind::Unit) | None) {
            return Err(anyhow!(
                "lambda call `{fn_name}`: arg/capture type {} not \
                 lowered on the calling side — subtree node-walks",
                Brief(s.typ())
            ));
        }
    }
    Ok(slots)
}

/// Emit each slot as the pair the callee's param expects
/// ([`emit_into_slot`]). Args pass borrowed, so the owned ones are
/// returned to drop after the call.
fn marshal_args(
    cx: &mut BodyCx,
    cs: &CallSite,
    slots: &[LambdaCallSlot],
    fn_name: &str,
) -> Result<(SmallVec<[CompiledExpr; 12]>, SmallVec<[OwnedDrop; 8]>)> {
    let mut cvs: SmallVec<[Option<CompiledExpr>; 12]> =
        smallvec::smallvec![None; slots.len()];
    let mut drops: SmallVec<[OwnedDrop; 8]> = SmallVec::new();
    let nodes: SmallVec<[Option<&Node>; 12]> = slots
        .iter()
        .map(|s| match s {
            LambdaCallSlot::Arg(n, _) => Some(*n),
            LambdaCallSlot::Cap(_) => None,
        })
        .collect();
    for i in cs.update_order(&nodes) {
        let cv = match &slots[i] {
            LambdaCallSlot::Arg(n, t) => {
                let slot = kernel_abi::abi_kind(t).and_then(LocalKind::of).ok_or_else(|| {
                    anyhow!(
                        "lambda call `{fn_name}`: an arg slot of type {} has no local",
                        Brief(t)
                    )
                })?;
                let s = emit_into_slot(cx, n, slot)?;
                if let Some(k) = s.owns {
                    hold_owned(cx, &mut drops, (k, s.cv));
                }
                s.cv
            }
            // Capture reads are borrowed.
            LambdaCallSlot::Cap(c) => {
                let index = cx
                    .env
                    .position(c.bind_id, Some(c.name.as_str()))
                    .ok_or_else(|| {
                        anyhow!(
                            "lambda call `{fn_name}`: capture `{}` not in the calling \
                             kernel's env",
                            c.name
                        )
                    })?;
                let slot = kernel_abi::abi_kind(&c.typ).and_then(LocalKind::of);
                read_local_as(cx, index, slot)?.0
            }
        };
        cvs[i] = Some(cv);
    }
    release_owned(cx, drops.len());
    let cvs = cvs.into_iter().collect::<Option<_>>().ok_or_else(|| {
        anyhow!("lambda call `{fn_name}`: the update order misses a slot")
    })?;
    Ok((cvs, drops))
}

/// A checked call of another kernel or of itself: inside the stack red
/// zone it enters the callee on a fresh segment through the callee's
/// spill thunk, since a chain of calls is as deep as the program is long;
/// the same check carries the cooperative interrupt and the stack budget,
/// which abort the run. The call's result pair goes to `rmerge`.
fn emit_kernel_dispatch(
    cx: &mut BodyCx,
    callee: KernelFns<FuncRef>,
    clif_args: &[ClifValue],
    rmerge: Block,
    fn_name: &str,
) -> Result<()> {
    let abort_bl = cx.b.create_block();
    let direct_bl = cx.b.create_block();
    let call_bl = cx.b.create_block();
    let grow_bl = cx.b.create_block();
    let call = cx.call_helper("graphix_stack_check", &[])?;
    let flag = call[0];
    let interrupted = cx.b.ins().icmp_imm_s(IntCC::Equal, flag, 0);
    cx.b.ins().brif(interrupted, abort_bl, &[], direct_bl, &[]);
    cx.b.switch_to_block(direct_bl);
    cx.b.seal_block(direct_bl);
    let direct = cx.b.ins().icmp_imm_s(IntCC::Equal, flag, 1);
    cx.b.ins().brif(direct, call_bl, &[], grow_bl, &[]);
    cx.b.switch_to_block(abort_bl);
    cx.b.seal_block(abort_bl);
    // an interrupt or the stack budget aborts the run, which rides its
    // last result as the node-walk's interrupted dispatch does: the zero
    // pair takes the pending path after `rmerge`, which drops the args
    cx.call_helper("graphix_abort_set", &[])?;
    let zero = cx.b.ins().iconst(types::I64, 0);
    cx.b.ins().jump(rmerge, &[BlockArg::Value(zero), BlockArg::Value(zero)]);
    cx.b.switch_to_block(call_bl);
    cx.b.seal_block(call_bl);
    let inst = cx.b.ins().call(callee.body, clif_args);
    let (r0, r1) = callee_results(cx, inst, fn_name)?;
    cx.b.ins().jump(rmerge, &[BlockArg::Value(r0), BlockArg::Value(r1)]);
    cx.b.switch_to_block(grow_bl);
    cx.b.seal_block(grow_bl);
    let n = clif_args.len();
    let slot =
        super::lower::reuse_stack_slot(cx.b, &cx.ctx.grow_slot, (8 * (n + 2)) as u32);
    let base = cx.b.ins().stack_addr(types::I64, slot, 0);
    for (i, v) in clif_args.iter().enumerate() {
        cx.b.ins().store(MemFlagsData::trusted(), *v, base, (8 * i) as i32);
    }
    let out = cx.b.ins().iadd_imm_s(base, (8 * n) as i64);
    let thunk = cx.b.ins().func_addr(types::I64, callee.thunk);
    cx.call_helper("graphix_grow_stack", &[thunk, base, out])?;
    let r0 = cx.b.ins().load(types::I64, MemFlagsData::trusted(), out, 0);
    let r1 = cx.b.ins().load(types::I64, MemFlagsData::trusted(), out, 8);
    cx.b.ins().jump(rmerge, &[BlockArg::Value(r0), BlockArg::Value(r1)]);
    Ok(())
}

/// The kernel a lambda call site calls: another function's, or this
/// self-recursive body's own.
pub(crate) enum Called<'a> {
    Other(&'a LambdaCallInfo),
    Own(OwnCall<'a>),
}

enum CallRetFit {
    UnpackScalar(PrimType),
    PassThrough,
    Narrow(AbiKind),
    DropToUnit(Option<LocalKind>),
}

fn classify_call_ret_fit(
    cx: &BodyCx,
    site_typ: &Type,
    ret: &Type,
    fn_name: &str,
) -> Result<CallRetFit> {
    let Some(ret_k) = kernel_abi::abi_kind(ret) else {
        return Err(anyhow!(
            "lambda call `{fn_name}`: return shape None not lowered — subtree node-walks"
        ));
    };
    let Some(site_k) = cx.node_kind(site_typ) else {
        return Err(anyhow!(
            "lambda call `{fn_name}`: call site of type {} has no kernel shape",
            Brief(site_typ)
        ));
    };
    match (ret_k, site_k) {
        (AbiKind::Scalar(p1), AbiKind::Scalar(p2)) if p1 == p2 => {
            Ok(CallRetFit::UnpackScalar(p1))
        }
        (AbiKind::Scalar(_), AbiKind::Variant | AbiKind::Nullable | AbiKind::Value)
        | (
            AbiKind::Array | AbiKind::Tuple | AbiKind::Struct,
            AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::Variant
            | AbiKind::Nullable
            | AbiKind::Value,
        )
        | (
            AbiKind::String,
            AbiKind::String | AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        )
        | (
            AbiKind::Null,
            AbiKind::Null | AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        )
        | (
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        ) => Ok(CallRetFit::PassThrough),
        (
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
            target @ (AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::String
            | AbiKind::Scalar(_)
            | AbiKind::Null),
        ) => Ok(CallRetFit::Narrow(target)),
        (ret_k, AbiKind::Unit) if ret_k != AbiKind::Unit => {
            Ok(CallRetFit::DropToUnit(owned_drop_kind(ret_k, CompositeSource::Owned)))
        }
        (ret_k, site_k) => Err(anyhow!(
            "lambda call `{fn_name}`: return shape {ret_k:?} does not match call site \
             shape {site_k:?} — subtree node-walks"
        )),
    }
}

pub(crate) fn emit_lambda_call_node(
    cx: &mut BodyCx,
    cs: &CallSite,
    called: Called<'_>,
) -> Result<CompiledExpr> {
    let (info, own) = match called {
        Called::Other(info) => (info, None),
        Called::Own(own) => (own.info, Some(own)),
    };
    let is_self = own.is_some();
    let fn_name = &info.kernel.fn_name;
    let slots = call_slots(cs, info)?;
    let ret = &info.kernel.return_type;
    let ret_fit = classify_call_ret_fit(cx, cs.typ(), ret, fn_name)?;
    let (slot_cvs, drops) = marshal_args(cx, cs, &slots, fn_name)?;
    let mut clif_args: SmallVec<[ClifValue; 24]> =
        SmallVec::with_capacity(slot_cvs.len() * 2 + kernel_abi::CTX_WIRE_SLOTS);
    let context = emit_callee_context_word(cx);
    let site_block = emit_site_block(cx, info, is_self, cs.spec().id)?;
    clif_args.push(context);
    clif_args.push(cx.state_ptr());
    clif_args.push(site_block);
    clif_args.push(cx.region_inputs_ptr());
    for cv in slot_cvs.iter() {
        clif_args.push(cv.disc);
        clif_args.push(cv.payload);
    }
    let callee =
        *cx.ctx.callee_refs.get(&kernel_abi::kernel_key(&info.kernel)).ok_or_else(|| {
            anyhow!("lambda call `{fn_name}`: callee_refs has no entry — discovery/declare drift")
        })?;
    let rmerge = cx.b.create_block();
    cx.b.append_block_param(rmerge, types::I64);
    cx.b.append_block_param(rmerge, types::I64);
    if callee.checked {
        emit_kernel_dispatch(cx, callee, &clif_args, rmerge, fn_name)?;
    } else {
        let inst = cx.b.ins().call(callee.body, &clif_args);
        let (r0, r1) = callee_results(cx, inst, fn_name)?;
        cx.b.ins().jump(rmerge, &[BlockArg::Value(r0), BlockArg::Value(r1)]);
    }
    cx.b.switch_to_block(rmerge);
    cx.b.seal_block(rmerge);
    let r0 = cx.b.block_params(rmerge)[0];
    let r1 = cx.b.block_params(rmerge)[1];
    // An aborted callee left `KERNEL_ABORT` set and returned the zero
    // pair (disc 0 is never a real value): drop what we own and jump to
    // `pending_exit` with the flag still set so `FusedKernel::update`
    // discards.
    {
        let pending = cx.b.ins().icmp_imm_s(IntCC::Equal, r0, 0);
        let abort_bl = cx.b.create_block();
        let cont_bl = cx.b.create_block();
        cx.b.ins().brif(pending, abort_bl, &[], cont_bl, &[]);
        cx.b.switch_to_block(abort_bl);
        cx.b.seal_block(abort_bl);
        emit_owned_drops(cx.b, cx.ctx, &drops)?;
        emit_pending_abort(cx.b, cx.env, cx.ctx)?;
        cx.b.switch_to_block(cont_bl);
        cx.b.seal_block(cont_bl);
    }
    emit_owned_drops(cx.b, cx.ctx, &drops)?;
    let result = match ret_fit {
        CallRetFit::UnpackScalar(p) => {
            CompiledExpr::new(r0, cast_u64_to_prim(cx.b, r1, p))
        }
        CallRetFit::PassThrough => CompiledExpr::new(r0, r1),
        CallRetFit::Narrow(target) => {
            narrow_value_to_kind(cx, CompiledExpr::new(r0, r1), target)?
        }
        CallRetFit::DropToUnit(drop_kind) => {
            if let Some(k) = drop_kind {
                emit_owned_drop(cx.b, cx.ctx, k, CompiledExpr::new(r0, r1))?;
            }
            let base = cx.b.ins().iconst(types::I64, value_disc::NULL);
            let disc = propagate_flags(cx.b, base, &[r0]);
            let zero = cx.b.ins().iconst(types::I64, 0);
            CompiledExpr::new(disc, zero)
        }
    };
    #[cfg(debug_assertions)]
    if crate::dbgenv::gxdbg_callret() {
        use crate::fusion::emit_helpers::CallRetTag;
        let t = cx.b.ins().iconst(types::I64, CallRetTag::CallResult as i64);
        cx.call_helper("graphix_dbg_disc", &[t, result.disc])?;
    }
    Ok(result)
}

/// What a production of `kind` from a node of `source` leaves its
/// consumer to drop: a string read is always owned; a composite or a
/// value only when the node made it; a scalar owns nothing.
pub(super) fn owned_drop_kind(
    kind: AbiKind,
    source: CompositeSource,
) -> Option<LocalKind> {
    match kind {
        AbiKind::String => Some(LocalKind::String),
        _ if source != CompositeSource::Owned => None,
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => Some(LocalKind::Composite),
        AbiKind::Variant | AbiKind::Nullable | AbiKind::Value => Some(LocalKind::Value),
        AbiKind::Scalar(_) | AbiKind::Unit | AbiKind::Null => None,
    }
}

/// Drop an owned value of `kind` (`cv` its words): the one per-kind
/// drop dispatch.
pub(super) fn emit_owned_drop(
    b: &mut FunctionBuilder,
    ctx: &LowerCtx,
    kind: LocalKind,
    cv: CompiledExpr,
) -> Result<()> {
    let (helper, args): (&str, SmallVec<[ClifValue; 2]>) = match kind {
        LocalKind::Scalar(_) => return Ok(()),
        LocalKind::Composite => {
            ("graphix_valarray_drop", smallvec::smallvec![cv.payload])
        }
        LocalKind::String => ("graphix_arcstr_drop", smallvec::smallvec![cv.payload]),
        LocalKind::Value => {
            ("graphix_value_drop", smallvec::smallvec![cv.disc, cv.payload])
        }
    };
    ctx.call_helper(b, helper, &args)?;
    Ok(())
}

pub(super) fn emit_owned_drops(
    b: &mut FunctionBuilder,
    ctx: &LowerCtx,
    drops: &[OwnedDrop],
) -> Result<()> {
    drops.iter().try_for_each(|(kind, cv)| emit_owned_drop(b, ctx, *kind, *cv))
}

/// [`emit_owned_drop`] of an owned local of `kind` held in `vv`.
pub(super) fn emit_drop_local(
    b: &mut FunctionBuilder,
    ctx: &LowerCtx,
    kind: LocalKind,
    vv: ValueVar,
) -> Result<()> {
    if matches!(kind, LocalKind::Scalar(_)) || !vv.is_owned() {
        return Ok(());
    }
    let cv = vv.read_spilled(b);
    emit_owned_drop(b, ctx, kind, cv)
}

/// Which helper family a buffer between its `_new` and its finalize
/// belongs to.
#[derive(Debug, Clone, Copy)]
pub(super) enum BufKind {
    /// A `graphix_value_buf`.
    Value,
    /// A `graphix_string_buf`.
    String,
    /// A collection walked in place (`graphix_walk`).
    Walked,
    /// A cursor into one (`graphix_walk_cursor`).
    Cursor,
}

/// Register the fresh buf `buf` so an abort before its finalize drops
/// it; [`close_buf`] unregisters the innermost one.
pub(super) fn open_buf(cx: &mut BodyCx, kind: BufKind, buf: ClifValue) {
    let var = cx.b.declare_var(types::I64);
    cx.b.def_var(var, buf);
    cx.ctx.in_flight_bufs.borrow_mut().push((kind, var));
}

/// Unregister the innermost in-flight buf; emit right before the call
/// that consumes it.
pub(super) fn close_buf(cx: &mut BodyCx) {
    cx.ctx.in_flight_bufs.borrow_mut().pop();
}

/// A fresh registered value buf of capacity `cap`.
pub(super) fn open_value_buf(cx: &mut BodyCx, cap: ClifValue) -> Result<ClifValue> {
    let call = cx.call_helper("graphix_value_buf_new", &[cap])?;
    let buf = call[0];
    open_buf(cx, BufKind::Value, buf);
    Ok(buf)
}

/// Finalize the innermost in-flight value buf into owned ValArray bits.
pub(super) fn finalize_valarray(cx: &mut BodyCx, buf: ClifValue) -> Result<ClifValue> {
    close_buf(cx);
    let call = cx.call_helper("graphix_valarray_finalize", &[buf])?;
    Ok(call[0])
}

/// Leave the kernel from the current block for its pending exit,
/// dropping everything it owns: the in-flight bufs and the held inputs
/// here, then each owned local, newest first, down a ladder of blocks
/// every abort shares, so the code is linear in the locals and the exits.
pub(super) fn emit_pending_abort(
    b: &mut FunctionBuilder,
    env: &mut JitEnv,
    ctx: &LowerCtx,
) -> Result<()> {
    for (kind, var) in ctx.in_flight_bufs.borrow().iter().rev() {
        let helper = match kind {
            BufKind::Value => "graphix_value_buf_drop",
            BufKind::String => "graphix_string_buf_drop",
            BufKind::Walked => "graphix_walk_drop",
            BufKind::Cursor => "graphix_cursor_drop",
        };
        let ptr = b.use_var(*var);
        ctx.call_helper(b, helper, &[ptr])?;
    }
    for (kind, vv) in ctx.owned_input_stack.borrow().iter().rev() {
        emit_drop_local(b, ctx, *kind, *vv)?;
    }
    let owned: SmallVec<[(usize, LocalKind, ValueVar); 8]> = env
        .locals_above(ctx.owned_floor)
        .enumerate()
        .filter(|(_, (kind, vv))| !matches!(kind, LocalKind::Scalar(_)) && vv.is_owned())
        .map(|(i, (kind, vv))| (ctx.owned_floor + i, kind, vv))
        .collect();
    let exit = super::body::pending_exit_block(b, ctx);
    // the rung of each owned local, newest first, each going on to the
    // next; a rung made before is filled already, and so is all below it
    let mut fill: SmallVec<[(Block, LocalKind, ValueVar, Block); 8]> = SmallVec::new();
    let mut next = exit;
    for (i, kind, vv) in owned.iter() {
        let key = (*i, vv.payload.index());
        let rung = ctx.ladder.borrow().get(&key).copied();
        next = match rung {
            Some(r) => r,
            None => {
                let r = b.create_block();
                ctx.ladder.borrow_mut().insert(key, r);
                fill.push((r, *kind, *vv, next));
                r
            }
        };
    }
    b.ins().jump(next, &[]);
    for (rung, kind, vv, below) in fill.drain(..) {
        b.switch_to_block(rung);
        emit_drop_local(b, ctx, kind, vv)?;
        b.ins().jump(below, &[]);
    }
    Ok(())
}

#[cfg(test)]
pub(super) mod test_rig {
    use super::{
        super::{
            abi::{CompiledExpr, JitEnv},
            body::BodyCx,
            jit::{Names, host_isa},
            lower::{
                Channel, HelperFuncIds, HelperRefs, LowerCtx, StateChannel, TailCtx,
            },
        },
        *,
    };
    use crate::{
        ExecCtx, Node, NodeView, TagValue, Update,
        env::Env,
        expr::{Expr, ExprKind},
        fusion::{LambdaSites, emit_helpers::all_helpers, kernel_abi::KernelSig},
        node::Nop,
    };
    use ahash::AHashMap;
    use arcstr::literal;
    use cranelift_codegen::{
        Context,
        ir::{
            AbiParam, ExternalName, Function, InstructionData, Signature, Type as ClifTy,
            UserExternalName,
        },
    };
    use cranelift_frontend::FunctionBuilderContext;
    use cranelift_jit::{JITBuilder, JITModule};
    use cranelift_module::{Linkage, Module, default_libcall_names};
    use graphix_types::SourcePosition;
    use netidx_value::Typ;
    use std::{
        cell::{Cell, OnceCell, RefCell},
        collections::BTreeMap,
        fmt,
    };
    use triomphe::Arc;

    pub(in crate::fusion::emit) struct EmitNode {
        spec: Arc<Expr>,
        typ: Type,
        nop: Nop,
        emit: Box<dyn Fn(&mut BodyCx) -> Result<CompiledExpr> + Send + Sync>,
    }

    impl fmt::Debug for EmitNode {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.debug_struct("EmitNode").field("typ", &self.typ).finish()
        }
    }

    impl EmitNode {
        pub(in crate::fusion::emit) fn new(
            typ: Type,
            emit: impl Fn(&mut BodyCx) -> Result<CompiledExpr> + Send + Sync + 'static,
        ) -> Node {
            let spec = Arc::new(Expr::new(
                ExprKind::Constant(netidx_value::Value::Null),
                SourcePosition::default(),
            ));
            let nop = Nop { typ: typ.clone() };
            Node::new(Self { spec, typ, nop, emit: Box::new(emit) })
        }
    }

    impl Update for EmitNode {
        fn update(&mut self, _ctx: &mut ExecCtx<'_>) -> &TagValue {
            unreachable!("EmitNode is for CLIF emission tests only")
        }

        fn for_each_child<'a>(&'a self, _f: &mut dyn FnMut(&'a Node)) {}

        fn for_each_child_mut(&mut self, _f: &mut dyn FnMut(&mut Node)) {}

        fn typ(&self) -> &Type {
            &self.typ
        }

        fn spec(&self) -> &Expr {
            &self.spec
        }

        fn view(&self) -> NodeView<'_> {
            NodeView::Nop(&self.nop)
        }

        fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
            (self.emit)(cx)
        }
    }

    pub(in crate::fusion::emit) struct EmittedTestFn {
        pub(in crate::fusion::emit) func: Function,
        helper_by_index: AHashMap<u32, &'static str>,
        helper_sigs: AHashMap<&'static str, Signature>,
    }

    impl EmittedTestFn {
        pub(in crate::fusion::emit) fn helper_calls(&self) -> Vec<&'static str> {
            let mut out = Vec::new();
            for block in self.func.layout.blocks() {
                for inst in self.func.layout.block_insts(block) {
                    if let InstructionData::Call { func_ref, .. } =
                        self.func.dfg.insts[inst]
                        && let ExternalName::User(uref) =
                            self.func.dfg.ext_funcs[func_ref].name
                    {
                        let uname = &self.func.params.user_named_funcs()[uref];
                        if let Some(&name) = self.helper_by_index.get(&uname.index) {
                            out.push(name);
                        }
                    }
                }
            }
            out
        }

        pub(in crate::fusion::emit) fn compile_jit(
            mut self,
        ) -> Result<(JITModule, *const u8)> {
            let isa = host_isa()?;
            let mut builder = JITBuilder::with_isa(isa, default_libcall_names());
            for h in all_helpers() {
                builder.symbol(h.name, h.ptr);
            }
            let mut module = JITModule::new(builder);
            let mut declared: AHashMap<&'static str, u32> = AHashMap::new();
            let urefs: Vec<_> = self.func.params.user_named_funcs().keys().collect();
            for uref in urefs {
                let idx = self.func.params.user_named_funcs()[uref].index;
                if let Some(&name) = self.helper_by_index.get(&idx) {
                    let mod_idx = match declared.get(name) {
                        Some(&id) => id,
                        None => {
                            let sig = self
                                .helper_sigs
                                .get(name)
                                .ok_or_else(|| anyhow!("missing helper sig {name}"))?;
                            let id =
                                module.declare_function(name, Linkage::Import, sig)?;
                            let raw = id.as_u32();
                            declared.insert(name, raw);
                            raw
                        }
                    };
                    self.func
                        .params
                        .reset_user_func_name(uref, UserExternalName::new(0, mod_idx));
                }
            }
            let fn_id = module.declare_function(
                "test_fn",
                Linkage::Local,
                &self.func.signature,
            )?;
            let mut ctx = Context::for_function(self.func);
            module.define_function(fn_id, &mut ctx)?;
            module.finalize_definitions()?;
            let ptr = module.get_finalized_function(fn_id);
            Ok((module, ptr))
        }
    }

    pub(in crate::fusion::emit) fn emit_test_fn(
        param_tys: &[ClifTy],
        ret_tys: &[ClifTy],
        build: impl FnOnce(&mut BodyCx, &[ClifValue]) -> Result<Option<Vec<ClifValue>>>,
    ) -> Result<EmittedTestFn> {
        let isa = host_isa()?;
        let cc = isa.default_call_conv();
        let frontend = isa.frontend_config();
        let mut names = Names::default();
        let mut helper_by_index: AHashMap<u32, &'static str> = AHashMap::new();
        let mut helper_sigs: AHashMap<&'static str, Signature> = AHashMap::new();
        let helper_ids = HelperFuncIds::new(cc, |name, sig| {
            let id = names.local(sig);
            helper_by_index.insert(id.as_u32(), name);
            helper_sigs.insert(name, sig.clone());
            Ok(id)
        })?;
        let names = RefCell::new(&mut names);
        let helper_refs = HelperRefs::new(&helper_ids, &names);
        let mut sig = Signature::new(cc);
        for &t in param_tys {
            sig.params.push(AbiParam::new(t));
        }
        for &t in ret_tys {
            sig.returns.push(AbiParam::new(t));
        }
        let mut func = Function::with_name_signature(
            cranelift_codegen::ir::UserFuncName::user(0, 0),
            sig,
        );
        let mut fbc = FunctionBuilderContext::new();
        let mut b = FunctionBuilder::new(&mut func, &mut fbc);
        let entry = b.create_block();
        b.append_block_params_for_function_params(entry);
        b.switch_to_block(entry);
        b.seal_block(entry);
        let entry_params: Vec<ClifValue> = b.block_params(entry).to_vec();
        let zero = b.ins().iconst(types::I64, 0);
        let tail_scrut = b.declare_var(types::I64);
        b.def_var(tail_scrut, zero);
        let kernel = KernelSig {
            fn_name: literal!("test_fn"),
            params: Vec::new(),
            return_type: Type::Primitive(Typ::I64.into()),
            has_tail_loop: false,
            skipped_args: Vec::new(),
            tail_invariant: Vec::new(),
            site_block_words: Default::default(),
        };
        let env_types = Env::default();
        let callee_refs = BTreeMap::new();
        let callee_ids = BTreeMap::new();
        let callee_layouts = AHashMap::new();
        let chunks = RefCell::new(Vec::new());
        let child_roots = OnceCell::new();
        let consts = RefCell::new(Vec::new());
        let builtin_apply_sites = nohash::IntMap::default();
        let lambda_call_sites = LambdaSites::default();
        let loops = nohash::IntMap::default();
        let lower = LowerCtx {
            tail: TailCtx {
                loop_head: None,
                param_mark: 0,
                call_slots: &kernel.params,
                tail_scrut_stale_acc: tail_scrut,
            },
            born_flag: zero,
            wake_flag: zero,
            run_gen: zero,
            claims: Channel::State,
            state: StateChannel::new(zero),
            site: StateChannel::new(zero),
            region_inputs_ptr: zero,
            region_captures: &[],
            parent_let_slots: None,
            callee_layouts: &callee_layouts,
            slot_tables: RefCell::new(Vec::new()),
            closed_frame: RefCell::new(None),
            callee_refs: &callee_refs,
            callee_ids: &callee_ids,
            helper_ids: &helper_ids,
            helper_refs,
            chunks: &chunks,
            outline_frame: Cell::new(None),
            grow_slot: Cell::new(None),
            chunk: false,
            owned_floor: 0,
            ladder: RefCell::default(),
            in_flight_bufs: RefCell::new(Vec::new()),
            owned_input_stack: RefCell::new(Vec::new()),
            collection_site: Cell::new(None),
            recursion_call: Cell::new(None),
            self_call_roots: RefCell::new(Vec::new()),
            child_roots: &child_roots,
            consts: &consts,
            names: &names,
            kernel: &kernel,
            pending_exit: RefCell::new(None),
            builtin_apply_sites: &builtin_apply_sites,
            lambda_call_sites: &lambda_call_sites,
            loops: &loops,
            self_call: None,
            type_env: &env_types,
            frontend,
        };
        let mut jit_env = JitEnv::new();
        let mut cx = BodyCx { b: &mut b, env: &mut jit_env, ctx: &lower };
        if let Some(rets) = build(&mut cx, &entry_params)? {
            cx.b.ins().return_(&rets);
        }
        if let Some(exit) = lower.pending_exit.borrow().as_ref().copied() {
            b.switch_to_block(exit);
            b.seal_block(exit);
            b.ins().return_(&[]);
        }
        b.finalize(frontend);
        Ok(EmittedTestFn { func, helper_by_index, helper_sigs })
    }
}

#[cfg(test)]
mod tests {
    use super::{test_rig::emit_test_fn, *};

    #[test]
    fn pending_abort_drops_in_flight_bufs_and_owned_inputs_lifo() -> Result<()> {
        let emitted = emit_test_fn(
            &[types::I64, types::I64, types::I64, types::I64],
            &[],
            |cx, params| {
                open_buf(cx, BufKind::Walked, params[0]);
                open_buf(cx, BufKind::Cursor, params[1]);
                let arr_disc = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
                let str_disc = cx.b.ins().iconst(types::I64, value_disc::STRING);
                cx.hold(LocalKind::Composite, CompiledExpr::new(arr_disc, params[2]));
                cx.hold(LocalKind::String, CompiledExpr::new(str_disc, params[3]));
                emit_pending_abort(cx.b, cx.env, cx.ctx)?;
                Ok(None)
            },
        )?;
        let calls = emitted.helper_calls();
        let cursor_pos = calls
            .iter()
            .position(|&c| c == "graphix_cursor_drop")
            .expect("cursor drop emitted");
        let walk_pos = calls
            .iter()
            .position(|&c| c == "graphix_walk_drop")
            .expect("walk drop emitted");
        assert!(
            cursor_pos < walk_pos,
            "cursor must drop before Walked (LIFO), got calls: {calls:?}"
        );
        let str_pos = calls
            .iter()
            .position(|&c| c == "graphix_arcstr_drop")
            .expect("arcstr drop emitted");
        let arr_pos = calls
            .iter()
            .position(|&c| c == "graphix_valarray_drop")
            .expect("valarray drop emitted");
        assert!(
            str_pos < arr_pos,
            "owned_input_stack must drop in LIFO order, got calls: {calls:?}"
        );
        Ok(())
    }
}
