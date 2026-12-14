//! Function-shape lowering: `compile_into_function`, the
//! [`LowerCtx`] handed to body emission, per-call-site slot
//! layout ([`SiteLayout`]/[`SlotTableFrame`]), and runtime
//! helper declaration from the `emit_helpers` registry.

use crate::{
    BindId,
    env::Env,
    expr::ExprId,
    fusion::{
        LambdaCallInfo, LambdaSites,
        emit_helpers::{AbiTy, HelperSpec, all_helpers},
        kernel_abi::{self, KernelKey, KernelSig},
        lowering::{self, BuiltinCallSiteInfo, RegionCapture},
    },
    typ::Type,
};
use anyhow::{Result, anyhow, bail};
use cranelift_codegen::{
    ir::{
        AbiParam, Block, FuncRef, Function, InstBuilder, MemFlagsData, Signature,
        StackSlot, StackSlotData, StackSlotKind, Value as ClifValue, types,
    },
    isa::{CallConv, TargetFrontendConfig},
};
use cranelift_frontend::{FunctionBuilder, Variable};
use cranelift_module::FuncId;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, OnceCell, RefCell},
    collections::BTreeMap,
};
use triomphe::Arc;

use super::{
    abi::{JitEnv, LocalKind, ValueVar, local_payload_ty},
    body::{BodyRole, BodySource, CONSUMED_NONE, emit_interrupt_check_every, param_id},
    call::BufKind,
    jit::{ChunkFn, Names},
    record::{EmitConst, KernelConst},
};

/// A kernel a body calls: its body, the spill thunk a call takes when
/// the remaining stack is inside the red zone, and whether a call checks
/// the stack (`jit::CHECK_EVERY`).
#[derive(Clone, Copy)]
pub(super) struct KernelFns<F> {
    pub(super) body: F,
    pub(super) thunk: F,
    pub(super) checked: bool,
}

/// The kernels a body calls, as the function being built names them,
/// and by their ids, for another function of the body to import.
pub(super) struct Callees<'a> {
    pub(super) refs: &'a BTreeMap<KernelKey, KernelFns<FuncRef>>,
    pub(super) ids: &'a BTreeMap<KernelKey, KernelFns<FuncId>>,
    pub(super) self_call: Option<OwnCall<'a>>,
}

/// A self-recursive body's call of itself: the self binding and the
/// kernel's own call descriptor.
#[derive(Clone, Copy)]
pub(crate) struct OwnCall<'a> {
    pub(crate) bind: BindId,
    pub(crate) info: &'a LambdaCallInfo,
}

pub(super) fn compile_into_function<'a>(
    b: &mut FunctionBuilder,
    kernel: &'a KernelSig,
    callees: Callees<'a>,
    helper_ids: &'a HelperFuncIds,
    consts: &'a RefCell<Vec<EmitConst>>,
    chunks: &'a RefCell<Vec<ChunkFn>>,
    child_roots: &'a OnceCell<Arc<kernel_abi::SiteLeaf>>,
    names: &'a RefCell<&'a mut Names>,
    body: &'a BodySource<'a>,
    callee_layouts: &'a ahash::AHashMap<KernelKey, SiteLayout>,
    frontend: TargetFrontendConfig,
) -> Result<EmittedBody> {
    let spec = &body.spec;
    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    b.switch_to_block(entry);

    let mut env = JitEnv::new();
    let mut initial_vals: LPooled<Vec<ClifValue>> = LPooled::take();
    initial_vals.extend_from_slice(b.block_params(entry));
    // Under a wake view init is not genuine: consumers read `init & !wake`.
    let CtxWord { born: born_flag, wake: wake_flag, run_gen } =
        CtxWord::decode(b, initial_vals[0]);
    let helper_refs = HelperRefs::new(helper_ids, names);
    let state_ptr = initial_vals[1];
    #[cfg(debug_assertions)]
    if crate::dbgenv::gxdbg_callret() {
        use crate::fusion::emit_helpers::CallRetTag;
        let t = b.ins().iconst(types::I64, CallRetTag::InitFlag as i64);
        helper_refs.call(b, "graphix_dbg_disc", &[t, born_flag])?;
    }
    // Wire slot 2: the callee's per-call-site block; 0 for parents and
    // bodies that claim no site words.
    let site_ptr = initial_vals[2];
    // Wire slot 3: the enclosing region's staged input array (`&slots[4]`);
    // 0 when the region has no inputs.
    let region_inputs_ptr = initial_vals[3];
    // Non-scalar callee params are cloned at entry so the body owns every
    // param slot and drops them unconditionally. A region parent reads its
    // inputs directly from `region_inputs_ptr` below.
    if matches!(spec.role, BodyRole::Callee(_)) {
        for d in kernel.abi_params() {
            // A missing input arrives as a helper-safe placeholder; the disc's
            // TAINT guards it.
            let disc = initial_vals[d.wire_slot];
            let payload_in = initial_vals[d.wire_slot + 1];
            let kind = LocalKind::of_param(d.kind);
            let payload = match kind {
                LocalKind::Scalar(_) => payload_in,
                LocalKind::Composite => {
                    helper_refs.call(b, "graphix_valarray_clone", &[payload_in])?[0]
                }
                LocalKind::String => {
                    helper_refs.call(b, "graphix_arcstr_clone", &[payload_in])?[0]
                }
                LocalKind::Value => {
                    helper_refs.call(b, "graphix_value_clone", &[disc, payload_in])?[1]
                }
            };
            let words = ValueVar::owned(b, kind);
            words.define(b, disc, payload);
            env.bind(d.name.clone(), words, kind, param_id(spec.params, d.bind_id));
        }
    }
    // Region-level captures borrow directly from the region's staged input
    // array, which stays live and immutable for the whole region invocation.
    for rc in spec.region_captures {
        let off = (16 * rc.slot_idx as usize) as i32;
        let kind = LocalKind::of_param(&rc.kind);
        let disc =
            b.ins().load(types::I64, MemFlagsData::trusted(), region_inputs_ptr, off);
        let payload = b.ins().load(
            local_payload_ty(kind),
            MemFlagsData::trusted(),
            region_inputs_ptr,
            off + 8,
        );
        let words = ValueVar::borrowed(b, kind);
        words.define(b, disc, payload);
        env.bind(rc.name.clone(), words, kind, Some(rc.bind_id));
    }
    b.seal_block(entry);
    // A tail-call rebind truncates the env back to this mark.
    let param_mark = env.mark();

    // What every tail-position select consumed (`CONSUMED_NONE`);
    // `emit_kernel_return` folds it into the returned disc. Defined in
    // the entry block so it dominates loop-carried uses.
    let tail_scrut_stale_acc = {
        let v = b.declare_var(types::I64);
        let init = b.ins().iconst(types::I64, CONSUMED_NONE);
        b.def_var(v, init);
        v
    };

    // the tail loop's head and its iteration count, which paces its
    // interrupt polls
    let loop_head = if kernel.has_tail_loop {
        let iters = b.declare_var(types::I64);
        let zero = b.ins().iconst(types::I64, 0);
        b.def_var(iters, zero);
        // Sealed after the body: each TailCall adds a predecessor.
        let head = b.create_block();
        b.ins().jump(head, &[]);
        b.switch_to_block(head);
        Some((head, iters))
    } else {
        None
    };

    let lower = LowerCtx {
        tail: TailCtx {
            loop_head: loop_head.map(|(head, _)| head),
            param_mark,
            call_slots: &kernel.params,
            tail_scrut_stale_acc,
        },
        born_flag,
        wake_flag,
        run_gen,
        callee_refs: callees.refs,
        callee_ids: callees.ids,
        helper_ids,
        helper_refs,
        chunks,
        outline_frame: Cell::new(None),
        grow_slot: Cell::new(None),
        chunk: false,
        owned_floor: 0,
        in_flight_bufs: RefCell::new(Vec::new()),
        owned_input_stack: RefCell::new(Vec::new()),
        collection_site: Cell::new(None),
        recursion_call: Cell::new(None),
        self_call_roots: RefCell::new(Vec::new()),
        child_roots,
        pending_exit: RefCell::new(None),
        ladder: RefCell::default(),
        consts,
        names,
        kernel,
        builtin_apply_sites: spec.builtin_apply_sites,
        lambda_call_sites: spec.lambda_call_sites,
        loops: spec.loops,
        self_call: callees.self_call,
        type_env: spec.type_env,
        frontend,
        claims: match spec.role {
            BodyRole::Parent => Channel::State,
            BodyRole::Callee(_) => Channel::Site,
        },
        state: StateChannel::new(state_ptr),
        site: StateChannel::new(site_ptr),
        region_inputs_ptr,
        region_captures: spec.region_captures,
        parent_let_slots: spec.parent_let_slots,
        slot_tables: RefCell::new(Vec::new()),
        closed_frame: RefCell::new(None),
        callee_layouts,
    };
    // A wedged native loop aborts on interrupt; the kernel keeps its last result.
    if let Some((_, iters)) = loop_head {
        let i = b.use_var(iters);
        let next = b.ins().iadd_imm_s(i, 1);
        b.def_var(iters, next);
        emit_interrupt_check_every(b, &mut env, &lower, i)?;
    }
    // Stamp non-tail-loop recursive callees on entry so reclamation skips
    // sleeping call sites instead of freeing their activation trees.
    let site_stamp = if !kernel.has_tail_loop && body.spec.self_call().is_some() {
        let stamp_off = lower.site.claim();
        let stamp_addr = b.ins().iadd_imm_s(site_ptr, stamp_off as i64);
        lower.call_helper(b, "graphix_site_stamp", &[stamp_addr])?;
        Some((stamp_off / 8) as u32)
    } else {
        None
    };
    body.hook.emit(b, &mut env, &lower)?;

    if let Some((head, _)) = loop_head {
        b.seal_block(head);
    }

    // Every abort path drops the owned set before jumping here; the
    // sentinel is discarded by `FusedKernel::update` via `KERNEL_ABORT`.
    let pending_exit_block = *lower.pending_exit.borrow();
    if let Some(pe) = pending_exit_block {
        b.switch_to_block(pe);
        let s0 = b.ins().iconst(types::I64, 0);
        let s1 = b.ins().iconst(types::I64, 0);
        b.ins().return_(&[s0, s1]);
    }

    b.seal_all_blocks();
    check_frame(b.func, &kernel.fn_name)?;
    let LowerCtx { state, site, self_call_roots, .. } = lower;
    let words = site.next.get() as u32;
    // A self-call's child block has this body's layout, which is only
    // known once emission ends.
    let mut slots: Vec<u32> =
        self_call_roots.into_inner().into_iter().map(|off| (off / 8) as u32).collect();
    slots.sort_unstable();
    publish_site_block_words(kernel, words)?;
    let mut anchors = site.anchors.into_inner();
    let nested = site.self_blocks.into_inner();
    let slot_roots = site.slot_roots.into_inner();
    let activation = Arc::new(kernel_abi::ActivationLayout {
        words,
        slots: slots.iter().copied().collect(),
        slot_roots: slot_roots.iter().copied().collect(),
        anchors: anchors.iter().cloned().collect(),
        nested: nested.iter().cloned().collect(),
    });
    if let Some(stand_in) = child_roots.get() {
        let leaf = Arc::new(kernel_abi::SiteLeaf::child_roots(&activation));
        resolve_child_roots(stand_in, &leaf, consts, chunks);
        anchors.extend(slot_roots.iter().map(|r| r.anchor(&leaf, site_stamp)));
    }
    let self_blocks: Vec<kernel_abi::SelfBlock> = slots
        .iter()
        .map(|rel| kernel_abi::SelfBlock {
            rel: *rel,
            stamp: site_stamp,
            layout: activation.clone(),
        })
        .chain(nested)
        .collect();
    Ok(EmittedBody {
        state_words: state.next.get(),
        slot_table_words: state.anchors.into_inner(),
        state_self_blocks: state.self_blocks.into_inner(),
        site_layout: SiteLayout {
            words,
            anchors: anchors.into(),
            self_blocks: self_blocks.into(),
        },
    })
}

/// Name `leaf`, the body's child-roots leaf, wherever the body's code or
/// its chunks' named the `stand_in` its emission passed.
fn resolve_child_roots(
    stand_in: &Arc<kernel_abi::SiteLeaf>,
    leaf: &Arc<kernel_abi::SiteLeaf>,
    consts: &RefCell<Vec<EmitConst>>,
    chunks: &RefCell<Vec<ChunkFn>>,
) {
    let resolve = |c: &mut EmitConst| {
        if let KernelConst::SiteLeaf(l) = &c.recipe
            && Arc::ptr_eq(l, stand_in)
        {
            c.recipe = KernelConst::SiteLeaf(leaf.clone());
        }
    };
    consts.borrow_mut().iter_mut().for_each(&resolve);
    for chunk in chunks.borrow_mut().iter_mut() {
        chunk.consts.iter_mut().for_each(&resolve);
    }
}

/// The most stack a function's explicit slots may take: a kernel runs
/// with [`crate::stack::RED_ZONE`] free, which its spills and the
/// helpers and callees it calls share.
const MAX_FRAME: u64 = (crate::stack::RED_ZONE / 4) as u64;

/// Refuse `func`, a function of `kernel`, when its explicit stack slots
/// pass [`MAX_FRAME`].
pub(super) fn check_frame(func: &Function, kernel: &str) -> Result<()> {
    let bytes: u64 = func.sized_stack_slots.values().map(|s| s.size as u64).sum();
    if bytes > MAX_FRAME {
        bail!("kernel `{kernel}`: a frame of {bytes} bytes, past {MAX_FRAME} — de-fuse")
    }
    Ok(())
}

/// Record the body's site-block size on its kernel, where a self-call
/// reads it at run time. Every build of one body lays its block out
/// alike; a build that would not is refused rather than let a child
/// block be sized for another layout.
fn publish_site_block_words(kernel: &KernelSig, words: u32) -> Result<()> {
    use std::sync::atomic::Ordering::Relaxed;
    match kernel.site_block_words.compare_exchange(0, words as u64, Relaxed, Relaxed) {
        Ok(_) => Ok(()),
        Err(prev) if prev == words as u64 => Ok(()),
        Err(prev) => bail!(
            "kernel `{}`: a site block of {words} words where another build laid out \
             {prev} — de-fuse",
            kernel.fn_name
        ),
    }
}

/// What emitting one body produced beside its CLIF.
pub(super) struct EmittedBody {
    /// Per-instance state words the body claimed (wire slot 1).
    pub(super) state_words: usize,
    /// The instance-state words anchoring per-slot chains.
    pub(super) slot_table_words: Vec<kernel_abi::SiteAnchor>,
    /// The instance-state words rooting per-activation block trees.
    pub(super) state_self_blocks: Vec<kernel_abi::SelfBlock>,
    /// The per-call-site block its callers supply (wire slot 2).
    pub(super) site_layout: SiteLayout,
}

/// A callee kernel's per-call-site state-block layout, recorded when
/// the callee body is defined and read by every caller to size the
/// block it supplies. A self-call has no layout yet and roots a
/// per-activation child block (`graphix_site_child_block`); any other
/// caller without one is refused.
#[derive(Debug, Clone)]
pub(crate) struct SiteLayout {
    pub(crate) words: u32,
    pub(crate) anchors: Arc<[kernel_abi::SiteAnchor]>,
    /// Words rooting per-activation block trees; the block's owner
    /// frees and resets them.
    pub(crate) self_blocks: Arc<[kernel_abi::SelfBlock]>,
}

/// The context word (wire slot 0): two 0/1 flags and a 62-bit invocation
/// generation.
#[derive(Clone, Copy)]
pub(super) struct CtxWord {
    pub(super) born: ClifValue,
    pub(super) wake: ClifValue,
    pub(super) run_gen: ClifValue,
}

impl CtxWord {
    pub(super) fn decode(b: &mut FunctionBuilder, word: ClifValue) -> Self {
        let born = b.ins().band_imm_u(word, kernel_abi::CTX_BORN);
        let w = b.ins().band_imm_u(word, kernel_abi::CTX_WAKE);
        let wake = b.ins().ushr_imm_u(w, kernel_abi::CTX_WAKE.trailing_zeros() as i64);
        let run_gen = b.ins().ushr_imm_u(word, kernel_abi::CTX_GEN_SHIFT);
        Self { born, wake, run_gen }
    }

    pub(super) fn encode(self, b: &mut FunctionBuilder) -> ClifValue {
        let wake =
            b.ins().ishl_imm_u(self.wake, kernel_abi::CTX_WAKE.trailing_zeros() as i64);
        let flags = b.ins().bor(self.born, wake);
        let gen_bits = b.ins().ishl_imm_u(self.run_gen, kernel_abi::CTX_GEN_SHIFT);
        b.ins().bor(flags, gen_bits)
    }
}

/// A claimed state word's address: an instance's or a call site's word,
/// or a loop slot's (a prev-length word, an in-loop call site's block
/// anchor). A site-channel claim traps on a null site
/// block base where it is claimed ([`BodyCx::claimed_word`]), so the
/// address is never behind a guard.
#[derive(Clone, Copy)]
pub(crate) struct StateWord(pub(crate) ClifValue);

/// An in-loop state-chain claim re-ensured in every enclosing loop's
/// exit block, so a zero-length epoch still truncates the chain and
/// frees the dropped subtrees.
#[derive(Clone)]
pub(crate) struct TruncRec {
    pub(super) anchor: TruncAnchor,
    /// Directory levels above the claim's own loop.
    pub(super) n_dirs: u32,
    pub(super) leaf: TruncLeaf,
}

#[derive(Clone, Copy)]
pub(crate) enum TruncAnchor {
    /// Instance-state word at this byte offset.
    State(i32),
    /// Per-call-site block word (base may be 0 — null-guarded).
    Site(i32),
}

#[derive(Clone)]
pub(crate) enum TruncLeaf {
    /// `graphix_slot_state_table` leaf of `len * stride` words.
    Table { stride: u32 },
    /// `graphix_slot_state_blocks` leaf of blocks the `SiteLeaf`
    /// describes, passed at every level.
    Blocks(Arc<kernel_abi::SiteLeaf>),
}

impl TruncLeaf {
    /// The leaf descriptor every level of the chain is passed.
    pub(super) fn site_leaf(&self) -> Option<&Arc<kernel_abi::SiteLeaf>> {
        match self {
            TruncLeaf::Table { .. } => None,
            TruncLeaf::Blocks(l) => Some(l),
        }
    }
}

/// A site in a scaffold loop's body that keeps state a slot.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum StateSite {
    /// A nested loop: its prev-length word.
    Loop(ExprId),
    /// A call of another kernel: the callee's block.
    Call(ExprId),
}

/// A state site's per-slot table in an open scaffold loop.
#[derive(Clone, Copy)]
pub(crate) struct SlotTable {
    pub(super) site: StateSite,
    pub(super) base: ClifValue,
}

/// One open scaffold loop's per-slot state tables. A site consults the
/// frame only when emitted at exactly `depth`; `len`/`src_disc`
/// dominate the loop body so a nested loop can chain its own tables.
pub(crate) struct SlotTableFrame {
    pub(super) depth: u32,
    /// The loop's slot-ordinal induction variable.
    pub(super) idx_var: Variable,
    /// The loop's slot count (post-clamp, preheader-defined).
    pub(super) len: ClifValue,
    /// The loop source's disc — its TAINT bit gates this level's
    /// logical resize in a nested chain.
    pub(super) src_disc: ClifValue,
    pub(super) tables: Vec<SlotTable>,
    /// In-loop chain claims made in this frame's body ([`TruncRec`]),
    /// and a keyed loop's own tables.
    pub(super) pending: Vec<TruncRec>,
    /// A keyed loop ([`Keyed`]): the chain word owning its key rows.
    /// `idx_var` is then the slot's row and `len` the rows its tables hold.
    pub(super) keyed: Option<ClifValue>,
}

/// A loop whose slots follow the keys of the map it walks: each indexes
/// the loop's per-slot tables by the row its key holds, where a slot of
/// another loop indexes them by its ordinal.
#[derive(Clone, Copy)]
pub(crate) struct Keyed {
    /// The walked map, which holds the row of each slot.
    pub(super) walked: ClifValue,
    /// The chain word owning the loop's key rows.
    pub(super) k_word: ClifValue,
    /// The rows the loop's tables hold.
    pub(super) cap: ClifValue,
}

/// Which state channel a body claims its words from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Channel {
    /// The per-instance state (wire slot 1): the region parent's root body.
    State,
    /// The per-call-site block (wire slot 2): a callee body.
    Site,
}

/// One state-word channel: base pointer, claim counter, claim
/// registries. `state` is the per-instance channel (wire slot 1),
/// `site` the per-call-site channel (wire slot 2); a body claims from
/// its [`Channel`] only.
pub(super) struct StateChannel {
    /// Base pointer (`I64`); 0 only for a body that claims nothing from
    /// it (a site-channel claim traps on 0).
    pub(super) ptr: ClifValue,
    /// Next unclaimed word index.
    pub(super) next: Cell<usize>,
    /// Words anchoring per-slot state-table chains, freed by the
    /// chain's owner.
    pub(super) anchors: RefCell<Vec<kernel_abi::SiteAnchor>>,
    /// Words holding per-activation block trees owned by this channel,
    /// including callee-owned ones rebased into blocks this body carves.
    pub(super) self_blocks: RefCell<Vec<kernel_abi::SelfBlock>>,
    /// Words owning the per-slot chains of this body's own child
    /// activations: its self-calls in loops.
    pub(super) slot_roots: RefCell<Vec<kernel_abi::SlotRoots>>,
}

impl StateChannel {
    pub(super) fn claim(&self) -> i32 {
        let index = self.next.get();
        let offset = i32::try_from(index * 8).expect("state offset exceeds i32");
        self.next.set(index + 1);
        offset
    }

    pub(super) fn new(ptr: ClifValue) -> Self {
        Self {
            ptr,
            next: Cell::new(0),
            anchors: RefCell::new(Vec::new()),
            self_blocks: RefCell::new(Vec::new()),
            slot_roots: RefCell::new(Vec::new()),
        }
    }
}

/// Tail-loop machinery for a self-recursive kernel body; empty
/// otherwise.
pub(super) struct TailCtx<'a> {
    /// The block a tail-call rebind jumps to.
    pub(super) loop_head: Option<Block>,
    /// Env mark right after the params are bound; a rebind truncates
    /// to it.
    pub(super) param_mark: usize,
    /// The params a tail-call rebinds, by slot index.
    pub(super) call_slots: &'a [kernel_abi::KernelParam],
    /// The fold of every tail-position select scrutinee and consulted
    /// guard on the executed path (`body::CONSUMED_NONE`: STALE ANDs,
    /// MOVED ORs); `emit_kernel_return` folds it into the returned disc.
    pub(super) tail_scrut_stale_acc: Variable,
}

/// A closed scaffold-loop frame awaiting its exit's slot truncates.
pub(crate) struct ClosedFrame {
    pub(super) depth: u32,
    pub(super) len: ClifValue,
    pub(super) src_disc: ClifValue,
    pub(super) pending: Vec<TruncRec>,
    pub(super) keyed: Option<ClifValue>,
}

pub(crate) struct LowerCtx<'a> {
    /// See [`TailCtx`].
    pub(super) tail: TailCtx<'a>,
    /// Wire slot 0 bit 0: 1 on the kernel's init cycle.
    pub(super) born_flag: ClifValue,
    /// Wire slot 0 bit 1: a wake view, under which init is not genuine
    /// (`init & !wake`).
    pub(super) wake_flag: ClifValue,
    /// Wire slot 0 bits 2..64: the kernel's monotonic invocation generation.
    pub(super) run_gen: ClifValue,
    /// The channel this body claims from.
    pub(super) claims: Channel,
    /// Per-instance state channel (wire slot 1).
    pub(super) state: StateChannel,
    /// Per-call-site state channel (wire slot 2).
    pub(super) site: StateChannel,
    /// Enclosing region's staged input array pointer (wire slot 3).
    pub(super) region_inputs_ptr: ClifValue,
    /// Region-input bindings this body loaded from wire slot 3.
    pub(super) region_captures: &'a [RegionCapture],
    /// Parent-body `let` bindings mirrored into wire slot 3's capture array.
    pub(super) parent_let_slots: Option<&'a nohash::IntMap<BindId, u32>>,
    /// Layouts of already-defined callees; a missing entry is a
    /// self-call, which roots a per-activation child block.
    pub(super) callee_layouts: &'a ahash::AHashMap<KernelKey, SiteLayout>,
    /// Open scaffold-loop frames, innermost last.
    pub(super) slot_tables: RefCell<Vec<SlotTableFrame>>,
    /// The frame `close_slot_tables` just popped, for the loop exit's
    /// `emit_slot_truncates`.
    pub(super) closed_frame: RefCell<Option<ClosedFrame>>,
    /// Callee kernel identity (`kernel_key`) → its body and thunk,
    /// declared in the current function before the FunctionBuilder is
    /// built.
    pub(super) callee_refs: &'a BTreeMap<KernelKey, KernelFns<FuncRef>>,
    /// The callees by id, for a chunk to import.
    pub(super) callee_ids: &'a BTreeMap<KernelKey, KernelFns<FuncId>>,
    pub(super) helper_ids: &'a HelperFuncIds,
    /// `FuncRef`s for the runtime helpers, by helper name.
    pub(super) helper_refs: HelperRefs<'a>,
    /// The body's outlined loops, emitted so far.
    pub(super) chunks: &'a RefCell<Vec<ChunkFn>>,
    /// An outlined call joins every chunk before another reuses this frame.
    pub(super) outline_frame: Cell<Option<StackSlot>>,
    /// Spill slot shared by every checked lambda call's `graphix_grow_stack`
    /// path in this function, grown to the widest call's arity.
    pub(super) grow_slot: Cell<Option<StackSlot>>,
    /// Emitting an outlined loop's chunk: the chain level its loop sizes
    /// is shared by forked chunks, sized before the fork, read-only here.
    pub(super) chunk: bool,
    /// The env's first locals, below this mark, are borrowed from the
    /// body a chunk was outlined from: an abort drops only those above.
    pub(super) owned_floor: usize,
    /// The abort path's cleanup ladder: for each owned local above the
    /// floor, by its position and payload, a block that drops it and goes
    /// on to the next one below ([`super::call::emit_pending_abort`]).
    pub(super) ladder: RefCell<ahash::AHashMap<(usize, usize), Block>>,
    /// In-flight bufs between their `_new` and finalize, innermost
    /// last; a whole-kernel abort drops them ([`emit_pending_abort`]).
    pub(super) in_flight_bufs: RefCell<Vec<(BufKind, Variable)>>,
    /// Owned values held while a sibling emits (a loop's input array,
    /// an operand awaiting the other), freed by a pending exit there
    /// ([`super::body::BodyCx::hold`]).
    pub(super) owned_input_stack: RefCell<Vec<(LocalKind, ValueVar)>>,
    /// The collection HOF callsite whose loop scaffold is under
    /// construction; keys a nested loop's prev-length word.
    pub(super) collection_site: Cell<Option<ExprId>>,
    /// The prototype call, by id, of a loop under construction whose
    /// callback is a recursion's bare name, with the binding the
    /// collection's call names it by.
    pub(super) recursion_call: Cell<Option<(ExprId, BindId)>>,
    /// Site-word byte offsets rooting self-call activation trees; the
    /// block size they describe is final only after emission.
    pub(super) self_call_roots: RefCell<Vec<i32>>,
    /// The leaf the code passes for the chains of `StateChannel::slot_roots`,
    /// shared with the body's chunks: a stand-in while the body's layout is
    /// open, replaced by the body's [`kernel_abi::SiteLeaf::child_roots`]
    /// in every constant once emission ends ([`resolve_child_roots`]).
    pub(super) child_roots: &'a OnceCell<Arc<kernel_abi::SiteLeaf>>,
    /// The constants this body refers to by address, in symbol order;
    /// harvested into the body's record.
    pub(super) consts: &'a RefCell<Vec<EmitConst>>,
    /// The ids the body names, for declaring a constant.
    pub(super) names: &'a RefCell<&'a mut Names>,
    /// This body's kernel, whose cells a constant may name.
    pub(super) kernel: &'a KernelSig,
    /// The single abort block; its body is emitted at the end of
    /// `compile_into_function`. A bottomed call does not come here.
    pub(super) pending_exit: RefCell<Option<Block>>,
    /// Sync-builtin Apply sites by spec id.
    pub(super) builtin_apply_sites: &'a nohash::IntMap<ExprId, BuiltinCallSiteInfo>,
    /// Statically-resolved lambda call sites.
    pub(super) lambda_call_sites: &'a LambdaSites,
    /// See [`super::body::BodySpec::loops`].
    pub(super) loops: &'a super::body::ErasedLoops<'a>,
    /// Set when this kernel is a self-recursive lambda body.
    pub(super) self_call: Option<OwnCall<'a>>,
    /// Type-resolution env snapshot ([`resolve_node_typ`]).
    pub(super) type_env: &'a Env,
    /// The target an outlined chunk is finalized for.
    pub(super) frontend: TargetFrontendConfig,
}

impl LowerCtx<'_> {
    pub(super) fn parent_let_slot(&self, id: BindId) -> Option<u32> {
        self.parent_let_slots?.get(&id).copied()
    }

    /// [`HelperRefs::call`] in this body.
    pub(super) fn call_helper(
        &self,
        b: &mut FunctionBuilder,
        name: &str,
        args: &[ClifValue],
    ) -> Result<SmallVec<[ClifValue; 2]>> {
        self.helper_refs.call(b, name, args)
    }

    /// The channel this body claims from.
    pub(super) fn claims_channel(&self) -> &StateChannel {
        match self.claims {
            Channel::State => &self.state,
            Channel::Site => &self.site,
        }
    }
}

/// Expand named/abstract type refs in a node's `Type` through the
/// region's env snapshot.
pub(crate) fn resolve_node_typ(ctx: &LowerCtx, t: &Type) -> Type {
    lowering::expand_refs(t, ctx.type_env)
}

/// [`lowering::freeze_in_env`] through the region's env snapshot.
pub(super) fn freeze_node_typ(ctx: &LowerCtx, t: &Type) -> Option<Type> {
    lowering::freeze_in_env(t, ctx.type_env)
}

/// Reuse a single 8-byte-aligned explicit stack slot held in `cell`,
/// growing it to at least `size` bytes.
pub(super) fn reuse_stack_slot(
    b: &mut FunctionBuilder,
    cell: &Cell<Option<StackSlot>>,
    size: u32,
) -> StackSlot {
    match cell.get() {
        Some(slot) => {
            let record = &mut b.func.sized_stack_slots[slot];
            record.size = record.size.max(size);
            slot
        }
        None => {
            let data = StackSlotData::new(StackSlotKind::ExplicitSlot, size, 3);
            let slot = b.create_sized_stack_slot(data);
            cell.set(Some(slot));
            slot
        }
    }
}

/// The runtime helpers a function body calls, each imported into the
/// function on its first use.
pub(super) struct HelperRefs<'a> {
    ids: &'a HelperFuncIds,
    names: &'a RefCell<&'a mut Names>,
    refs: RefCell<BTreeMap<&'static str, FuncRef>>,
    /// Pair arguments and results are dead after their call returns.
    pair_slots: RefCell<LPooled<Vec<StackSlot>>>,
}

impl<'a> HelperRefs<'a> {
    pub(super) fn new(ids: &'a HelperFuncIds, names: &'a RefCell<&'a mut Names>) -> Self {
        Self {
            ids,
            names,
            refs: RefCell::new(BTreeMap::new()),
            pair_slots: RefCell::new(LPooled::take()),
        }
    }

    /// The helper's `FuncRef` in `func`, the body being built.
    pub(super) fn get(&self, func: &mut Function, name: &str) -> Option<FuncRef> {
        if let Some(f) = self.refs.borrow().get(name) {
            return Some(*f);
        }
        let (name, id) = self.ids.ids.get_key_value(name)?;
        let f = self.names.borrow().import_func(*id, func);
        self.refs.borrow_mut().insert(name, f);
        Some(f)
    }

    /// Call the registered `emit_helpers` runtime helper `name` with the
    /// call-site words `args` (a pair parameter is two); its results, a
    /// pair return's two words included.
    pub(super) fn call(
        &self,
        b: &mut FunctionBuilder,
        name: &str,
        args: &[ClifValue],
    ) -> Result<SmallVec<[ClifValue; 2]>> {
        let f = self.get(b.func, name).ok_or_else(|| anyhow!("missing helper {name}"))?;
        let shape = self.shape(name).expect("a registered helper has a shape");
        let mut slots = self.pair_slots.borrow_mut();
        let mut next = 0;
        let mut slot = |b: &mut FunctionBuilder| {
            if next == slots.len() {
                slots.push(b.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    16,
                    3,
                )));
            }
            let slot = slots[next];
            next += 1;
            slot
        };
        let mut wire: SmallVec<[ClifValue; 8]> = SmallVec::new();
        let mut words = args.iter();
        for param in shape.params {
            for t in *param {
                let w = words
                    .next()
                    .unwrap_or_else(|| panic!("helper `{name}`: too few args"));
                if let AbiTy::Pair = t {
                    let payload = words
                        .next()
                        .unwrap_or_else(|| panic!("helper `{name}`: too few args"));
                    let s = slot(b);
                    b.ins().stack_store(types::I64, *w, s, 0);
                    b.ins().stack_store(types::I64, *payload, s, 8);
                    wire.push(b.ins().stack_addr(types::I64, s, 0));
                } else {
                    wire.push(*w);
                }
            }
        }
        assert!(words.next().is_none(), "helper `{name}`: too many args");
        let out = match shape.ret {
            [AbiTy::Pair] => {
                let s = slot(b);
                wire.push(b.ins().stack_addr(types::I64, s, 0));
                Some(s)
            }
            _ => None,
        };
        let call = b.ins().call(f, &wire);
        Ok(match out {
            Some(s) => smallvec::smallvec![
                b.ins().stack_load(types::I64, types::I64, s, 0),
                b.ins().stack_load(types::I64, types::I64, s, 8)
            ],
            None => b.inst_results(call).iter().copied().collect(),
        })
    }

    /// The helper's parameter and return slots.
    pub(super) fn shape(&self, name: &str) -> Option<&HelperShape> {
        self.ids.shapes.get(name)
    }
}

/// Runtime-helper `FuncId`s, declared once per id table by `declare`;
/// [`HelperRefs`] imports them into a function as it uses them.
pub(super) struct HelperFuncIds {
    pub(super) ids: BTreeMap<&'static str, FuncId>,
    pub(super) shapes: BTreeMap<&'static str, HelperShape>,
}

/// A helper's parameter and return slots, as registered.
pub(super) struct HelperShape {
    pub(super) params: &'static [&'static [AbiTy]],
    pub(super) ret: &'static [AbiTy],
}

impl HelperFuncIds {
    pub(super) fn new(
        call_conv: CallConv,
        mut declare: impl FnMut(&'static str, &Signature) -> Result<FuncId>,
    ) -> Result<Self> {
        let mut ids = BTreeMap::new();
        let mut shapes = BTreeMap::new();
        for h in all_helpers() {
            let sig = helper_signature(call_conv, &h);
            ids.insert(h.name, declare(h.name, &sig)?);
            shapes.insert(h.name, HelperShape { params: h.params, ret: h.ret });
        }
        Ok(Self { ids, shapes })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use cranelift_frontend::FunctionBuilderContext;

    #[test]
    fn helper_argument_mismatches_are_compiler_errors() {
        for count in [0, 5] {
            let result = std::panic::catch_unwind(|| {
                let mut names = Names::default();
                let ids =
                    HelperFuncIds::new(CallConv::SystemV, |_, sig| Ok(names.local(sig)))
                        .unwrap();
                let names = RefCell::new(&mut names);
                let refs = HelperRefs::new(&ids, &names);
                let mut func = Function::new();
                let mut context = FunctionBuilderContext::new();
                let mut b = FunctionBuilder::new(&mut func, &mut context);
                let entry = b.create_block();
                b.switch_to_block(entry);
                b.seal_block(entry);
                let word = b.ins().iconst(types::I64, 1);
                let _ =
                    refs.call(&mut b, "graphix_value_checked_add", &[word; 5][..count]);
            });
            assert!(result.is_err(), "accepted {count} argument words");
        }
    }

    #[test]
    fn a_frame_past_the_bound_is_refused() {
        let mut func = Function::new();
        for size in [MAX_FRAME as u32 / 2, MAX_FRAME as u32 / 2, 8] {
            assert!(check_frame(&func, "k").is_ok());
            func.create_sized_stack_slot(StackSlotData::new(
                StackSlotKind::ExplicitSlot,
                size,
                3,
            ));
        }
        let e = check_frame(&func, "k").unwrap_err();
        assert!(e.to_string().contains("de-fuse"), "{e}");
    }

    #[test]
    fn helper_spill_space_is_bounded_by_one_call() -> Result<()> {
        let mut names = Names::default();
        let ids = HelperFuncIds::new(CallConv::SystemV, |_, sig| Ok(names.local(sig)))?;
        let names = RefCell::new(&mut names);
        let refs = HelperRefs::new(&ids, &names);
        let mut func = Function::new();
        let mut context = FunctionBuilderContext::new();
        let mut b = FunctionBuilder::new(&mut func, &mut context);
        let entry = b.create_block();
        b.switch_to_block(entry);
        b.seal_block(entry);
        let disc = b.ins().iconst(types::I64, netidx_value::Typ::I64 as i64);
        let payload = b.ins().iconst(types::I64, 1);
        for _ in 0..1000 {
            refs.call(
                &mut b,
                "graphix_value_checked_add",
                &[disc, payload, disc, payload],
            )?;
        }
        b.ins().return_(&[]);
        b.finalize(super::super::jit::host_isa()?.frontend_config());
        let bytes: u32 = func.sized_stack_slots.values().map(|s| s.size).sum();
        assert!(bytes <= 48, "helper spill frame grew to {bytes} bytes");
        Ok(())
    }
}

/// The u/s extension flags apply to parameters only: the C ABI
/// requires the caller to extend narrow integer arguments, while
/// returns are read at their narrow type.
fn helper_abi_param(t: AbiTy, is_param: bool) -> AbiParam {
    match t {
        AbiTy::I64 => AbiParam::new(types::I64),
        AbiTy::I32 => AbiParam::new(types::I32),
        AbiTy::F64 => AbiParam::new(types::F64),
        AbiTy::F32 => AbiParam::new(types::F32),
        AbiTy::I16u => {
            let p = AbiParam::new(types::I16);
            if is_param { p.uext() } else { p }
        }
        AbiTy::I16s => {
            let p = AbiParam::new(types::I16);
            if is_param { p.sext() } else { p }
        }
        AbiTy::I8u => {
            let p = AbiParam::new(types::I8);
            if is_param { p.uext() } else { p }
        }
        AbiTy::I8s => {
            let p = AbiParam::new(types::I8);
            if is_param { p.sext() } else { p }
        }
        // a pair's pointer
        AbiTy::Pair => AbiParam::new(types::I64),
    }
}

/// A helper's cranelift `Signature` from its registered [`HelperSpec`].
fn helper_signature(call_conv: CallConv, spec: &HelperSpec) -> Signature {
    let mut sig = Signature::new(call_conv);
    for slots in spec.params {
        for t in *slots {
            sig.params.push(helper_abi_param(*t, true));
        }
    }
    match spec.ret {
        // written through a trailing out-pointer
        [AbiTy::Pair] => sig.params.push(helper_abi_param(AbiTy::Pair, true)),
        ret => sig.returns.extend(ret.iter().map(|t| helper_abi_param(*t, false))),
    }
    sig
}

impl netidx_core::pack::Pack for SiteLayout {
    fn encoded_len(&self) -> usize {
        let SiteLayout { words, anchors, self_blocks } = self;
        words.encoded_len()
            + crate::image::slice_len(anchors)
            + crate::image::slice_len(self_blocks)
    }

    fn encode(
        &self,
        buf: &mut impl bytes::BufMut,
    ) -> Result<(), netidx_core::pack::PackError> {
        let SiteLayout { words, anchors, self_blocks } = self;
        words.encode(buf)?;
        crate::image::slice_encode(anchors, buf)?;
        crate::image::slice_encode(self_blocks, buf)
    }

    fn decode(buf: &mut impl bytes::Buf) -> Result<Self, netidx_core::pack::PackError> {
        use netidx_core::pack::Pack;
        let words = u32::decode(buf)?;
        let anchors: Vec<kernel_abi::SiteAnchor> = Pack::decode(buf)?;
        let self_blocks: Vec<kernel_abi::SelfBlock> = Pack::decode(buf)?;
        Ok(SiteLayout { words, anchors: anchors.into(), self_blocks: self_blocks.into() })
    }
}
