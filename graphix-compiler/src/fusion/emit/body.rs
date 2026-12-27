//! Kernel body emission: [`BodyCx`] (the context every
//! `emit_clif` receives), the [`BodyEmitter`] node relay,
//! forcing/bottom/interrupt machinery, tail-rebind jumps, and
//! the kernel return protocol.

use super::lower::OwnCall;
use crate::{
    BindId, LambdaInstanceId, Node, NodeView, Update,
    env::Env,
    expr::{Expr, ExprId, ExprKind},
    fusion::{
        LambdaCallInfo, LambdaSites,
        kernel_abi::{self, AbiKind, KernelKey, PrimType},
        lowering::{BuiltinCallSiteInfo, DestructuredFormal, RegionCapture},
    },
    node::{callsite::CallSite, lambda::GXLambda},
    typ::Type,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use cranelift_codegen::ir::{
    Block, InstBuilder, TrapCode, Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::{FunctionBuilder, Variable};
use cranelift_module::DataId;
use netidx_value::Value;
use smallvec::SmallVec;
use std::any::Any;

use super::{
    abi::{
        CAUGHT_UP, CompiledExpr, JitEnv, LocalKind, MOVED, STALE, TAINT, ValueVar,
        decode_stale_cu, emit_untainted_i64, propagate_flags, scalar_disc,
        stale_not_genuine, value_disc,
    },
    call::{CompositeSource, emit_drop_local, emit_pending_abort, owned_drop_kind},
    flow::{emit_body_tail, emit_scope_drops},
    jit::Names,
    lower::{
        Channel, ClosedFrame, LowerCtx, SiteLayout, SlotTable, SlotTableFrame, StateSite,
        StateWord, TruncAnchor, TruncLeaf, TruncRec, freeze_node_typ,
    },
    nodes::{emit_owned_value_operand_node, narrow_value_to_kind},
    record::{ConstructSite, EmitConst, KernelConst, KernelType},
    scalar::scalar_to_payload_i64,
};

/// One tail-call rebind: the kernel param slot index (among
/// `KernelSig::params` — skipped and invariant formals leave holes,
/// so the pairing is explicit), the new value (its disc carries its
/// tag) and its composite provenance.
pub(super) struct TailRebind {
    pub(super) slot: usize,
    pub(super) val: CompiledExpr,
    pub(super) source: CompositeSource,
}

/// The rebind-and-jump core of a self tail-call. Rebinds the leading
/// formal slots, writing both the payload and the disc (the
/// terminating arm returns a formal, whose disc must be the last
/// iteration's fired-ness), drops every local above the param mark and
/// jumps to the loop head. The compile-time scope is the caller's: a
/// sibling arm still reads the binds this path dropped.
pub(super) fn emit_tail_rebind_jump(
    b: &mut FunctionBuilder,
    env: &JitEnv,
    ctx: &LowerCtx,
    rebinds: SmallVec<[TailRebind; 8]>,
) -> Result<()> {
    let head = ctx.tail.loop_head.ok_or_else(|| {
        anyhow!("kernel malformed: TailCall in kernel without has_tail_loop")
    })?;
    let slots = ctx.tail.call_slots;
    debug_assert!(slots.len() <= ctx.tail.param_mark);
    debug_assert!(rebinds.len() <= slots.len());
    // Every new value is owned before any old one drops: a Borrowed new
    // value may be another formal's old payload.
    let mut staged: SmallVec<[(ValueVar, LocalKind, ClifValue, ClifValue); 8]> =
        SmallVec::new();
    for r in rebinds {
        let slot = &slots[r.slot];
        // compile_into_function binds KernelSig::params first in slot order.
        let local = env
            .locals
            .get(r.slot)
            .filter(|_| r.slot < ctx.tail.param_mark)
            .ok_or_else(|| anyhow!("TailCall: slot `{}` not in env", slot.name))?;
        let kind = LocalKind::of_param(&slot.kind);
        debug_assert_eq!(local.kind, kind);
        let vv = local.words;
        let borrowed = r.source == CompositeSource::Borrowed;
        let (disc, payload) = match kind {
            LocalKind::Scalar(_) | LocalKind::String => (r.val.disc, r.val.payload),
            LocalKind::Composite => {
                let payload = if borrowed {
                    let call =
                        ctx.call_helper(b, "graphix_valarray_clone", &[r.val.payload])?;
                    call[0]
                } else {
                    r.val.payload
                };
                (r.val.disc, payload)
            }
            LocalKind::Value if borrowed => {
                let call = ctx.call_helper(
                    b,
                    "graphix_value_clone",
                    &[r.val.disc, r.val.payload],
                )?;
                let rs = call;
                (rs[0], rs[1])
            }
            LocalKind::Value => (r.val.disc, r.val.payload),
        };
        staged.push((vv, kind, disc, payload));
    }
    for (vv, kind, disc, payload) in staged {
        emit_drop_local(b, ctx, kind, vv)?;
        vv.define(b, disc, payload);
    }
    let drops: SmallVec<[(LocalKind, ValueVar); 8]> =
        env.locals_above(ctx.tail.param_mark).collect();
    for (kind, vv) in drops {
        emit_drop_local(b, ctx, kind, vv)?;
    }
    b.ins().jump(head, &[]);
    Ok(())
}

/// Poll `graphix_interrupted` at a loop head: nonzero takes the
/// kernel's abort path ([`emit_kernel_abort`]), zero falls through
/// to a fresh block. Emitted at the tail-loop head and every HOF
/// scaffold loop head.
pub(super) fn emit_interrupt_check(
    b: &mut FunctionBuilder,
    env: &mut JitEnv,
    ctx: &LowerCtx,
) -> Result<()> {
    let call = ctx.call_helper(b, "graphix_interrupted", &[])?;
    let intr = call[0];
    let abort_bl = b.create_block();
    let continue_block = b.create_block();
    b.ins().brif(intr, abort_bl, &[], continue_block, &[]);
    b.switch_to_block(abort_bl);
    b.seal_block(abort_bl);
    emit_kernel_abort(&mut BodyCx { b: &mut *b, env: &mut *env, ctx })?;
    b.switch_to_block(continue_block);
    b.seal_block(continue_block);
    Ok(())
}

/// Slots between a loop's interrupt polls, a power of two.
const POLL_EVERY: i64 = 64;

/// [`emit_interrupt_check`] at every [`POLL_EVERY`]th value of the
/// loop index `i`, its first included.
pub(super) fn emit_interrupt_check_every(
    b: &mut FunctionBuilder,
    env: &mut JitEnv,
    ctx: &LowerCtx,
    i: ClifValue,
) -> Result<()> {
    let masked = b.ins().band_imm_u(i, POLL_EVERY - 1);
    let due = b.ins().icmp_imm_s(IntCC::Equal, masked, 0);
    let poll_bl = b.create_block();
    let cont = b.create_block();
    b.ins().brif(due, poll_bl, &[], cont, &[]);
    b.switch_to_block(poll_bl);
    b.seal_block(poll_bl);
    emit_interrupt_check(b, env, ctx)?;
    b.ins().jump(cont, &[]);
    b.switch_to_block(cont);
    b.seal_block(cont);
    Ok(())
}

/// A type-erased producer of a kernel function body, given the entry
/// block, bound params and lowering context. Erasing the Node's
/// `R`/`E` keeps the JIT pipeline monomorphic; the per-body data
/// rides alongside as a [`BodySpec`].
pub(super) trait BodyEmitter {
    fn emit(
        &self,
        b: &mut FunctionBuilder,
        env: &mut JitEnv,
        ctx: &LowerCtx,
    ) -> Result<()>;
}

/// Which body of a region a kernel build emits.
#[derive(Clone, Copy)]
pub(super) enum BodyRole<'a> {
    /// The region root, the only body that claims per-instance state
    /// words (see [`LowerCtx::claims`]).
    Parent,
    /// A callee body, claiming per-call-site block words; `Some` when it
    /// is self-recursive: the binding its self-references carry and the
    /// kernel's own call descriptor.
    Callee(Option<&'a (BindId, LambdaCallInfo)>),
}

/// The data facts a kernel build needs about one body;
/// `compile_into_function` copies them onto the [`LowerCtx`].
#[derive(Clone, Copy)]
pub(super) struct BodySpec<'a> {
    /// Fastcall/cast sites of the body being emitted;
    /// `CallSite::emit_clif` lowers a registered site to a direct call.
    pub(super) builtin_apply_sites: &'a nohash::IntMap<ExprId, BuiltinCallSiteInfo>,
    /// Statically-resolved lambda call sites of the body being emitted.
    pub(super) lambda_call_sites: &'a LambdaSites,
    /// The environment for type resolution only: node `typ` cells can
    /// carry `Type::Ref`s that need `env.lookup_ref` before
    /// `abi_kind`/freeze can classify them. Never for binding lookups.
    pub(super) type_env: &'a Env,
    pub(super) role: BodyRole<'a>,
    /// This body's own formal ids for the kernel's (cached from another
    /// instance of the definition): old to new.
    pub(super) params: &'a [(BindId, BindId)],
    /// This instance's destructured formal patterns paired with their
    /// kernel param slot and frozen type.
    pub(super) destructured_formals: &'a [DestructuredFormal<'a>],
    /// The region's loops ([`crate::fusion::Loops`]), each a `GXLambda`.
    pub(super) loops: &'a ErasedLoops<'a>,
    /// Region-input bindings this body loads directly from wire slot 3.
    pub(super) region_captures: &'a [RegionCapture],
    /// Parent-body `let` bindings mirrored into wire slot 3's capture array.
    pub(super) parent_let_slots: Option<&'a nohash::IntMap<BindId, u32>>,
}

/// [`crate::fusion::Loops`] with each instance's runtime type erased.
pub(crate) type ErasedLoops<'a> = nohash::IntMap<LambdaInstanceId, &'a dyn Any>;

/// The id a body binds the kernel parameter `id` under, by its
/// [`BodySpec::params`].
pub(super) fn param_id(
    params: &[(BindId, BindId)],
    id: Option<BindId>,
) -> Option<BindId> {
    id.map(|id| params.iter().find(|(old, _)| *old == id).map_or(id, |(_, new)| *new))
}

impl<'a> BodySpec<'a> {
    pub(super) fn self_call(&self) -> Option<&'a (BindId, LambdaCallInfo)> {
        match self.role {
            BodyRole::Parent => None,
            BodyRole::Callee(s) => s,
        }
    }
}

/// One body to build: the data spec + the type-erased emission hook.
pub(super) struct BodySource<'a> {
    pub(super) spec: BodySpec<'a>,
    pub(super) hook: &'a dyn BodyEmitter,
}

/// Walks the region-root `Node` via `emit_clif` recursion and emits
/// the kernel return. `return_type` comes from the `KernelSig` so the
/// boundary marshalling agrees with the wrapper.
pub(super) struct NodeBodyEmitter<'a> {
    pub(super) root: &'a Node,
    pub(super) return_type: &'a Type,
}

impl BodyEmitter for NodeBodyEmitter<'_> {
    fn emit(
        &self,
        b: &mut FunctionBuilder,
        env: &mut JitEnv,
        ctx: &LowerCtx,
    ) -> Result<()> {
        let mut cx = BodyCx { b: &mut *b, env: &mut *env, ctx };
        match ctx.self_call {
            // A recursive body is emitted in tail position: self
            // tail-calls become the rebind-and-jump loop.
            Some(_) => emit_body_tail(&mut cx, self.root, self.return_type),
            None => emit_return_from_node(&mut cx, self.return_type, self.root),
        }
    }
}

/// The emission context handed to [`Update::emit_clif`] /
/// [`crate::Apply::emit_clif`] impls; recursion is
/// `child.emit_clif(cx)`. `b` is the raw cranelift builder; the
/// graphix-specific surface (env binds, helpers, element reads,
/// taint/pending) goes through this type's methods so `JitEnv` and
/// `LowerCtx` stay private.
pub struct BodyCx<'a, 'f, 'c> {
    pub b: &'a mut FunctionBuilder<'f>,
    pub(crate) env: &'a mut JitEnv,
    pub(crate) ctx: &'a LowerCtx<'c>,
}

impl<'a, 'f, 'c> BodyCx<'a, 'f, 'c> {
    /// Hold `cv`, an owned value of `kind`, while a sibling emits: a
    /// pending exit there drops it. [`Self::release`] ends the hold
    /// before the normal path consumes or drops the value.
    pub(super) fn hold(&mut self, kind: LocalKind, cv: CompiledExpr) {
        let vv = ValueVar::owned(self.b, kind);
        vv.define(self.b, cv.disc, cv.payload);
        self.ctx.owned_input_stack.borrow_mut().push((kind, vv));
    }

    /// End the latest [`Self::hold`].
    pub(super) fn release(&mut self) {
        self.ctx.owned_input_stack.borrow_mut().pop();
    }

    /// Call a registered helper with the call-site words `args` (a pair
    /// parameter is two), asserting the count against its registered
    /// signature: a mismatched call fails here, naming the helper, rather
    /// than as a verifier error at the link. Its results, a pair return's
    /// two words included.
    pub fn call_helper(
        &mut self,
        name: &str,
        args: &[ClifValue],
    ) -> Result<SmallVec<[ClifValue; 2]>> {
        self.ctx.call_helper(self.b, name, args)
    }

    /// The ABI kind a value of node type `t` has in the kernel: the one
    /// classification producers and consumers share.
    pub(crate) fn node_kind(&self, t: &Type) -> Option<AbiKind> {
        freeze_node_typ(self.ctx, t).and_then(|t| kernel_abi::abi_kind(&t))
    }

    /// Nonzero where the run is born (`I64`), constants firing: the
    /// `event.born()` bit of wire slot 0 ([`kernel_abi::CTX_WIRE_SLOTS`]).
    /// A loop body reads the enclosing run's flag.
    pub fn born_flag(&self) -> ClifValue {
        self.ctx.born_flag
    }

    /// Nonzero where born constants and standing promotions carry
    /// `Tag::CAUGHT_UP` (`Event::caught_up_birth`).
    pub fn caught_up_birth_flag(&self) -> ClifValue {
        self.ctx.caught_up_birth_flag
    }

    /// The disc of a read of the local at `index`.
    pub(super) fn read_disc(&mut self, index: usize) -> ClifValue {
        let disc = self.b.use_var(self.env.locals[index].words.disc);
        match self.env.slot {
            Some(s) if index < s.mark => {
                const _: () = assert!((TAINT as u64) >> 1 == STALE as u64);
                const _: () = assert!((STALE as u64) >> 1 == MOVED as u64);
                const _: () = assert!((STALE as u64) >> 2 == CAUGHT_UP as u64);
                let taint = self.b.ins().band_imm_u(disc, TAINT);
                let keep_bottom_stale = self.b.ins().ushr_imm_u(taint, 1);
                let mask = self.b.ins().bor(s.standing, keep_bottom_stale);
                let out = self.b.ins().band(disc, mask);
                let cleared_stale = self.b.ins().bxor(disc, out);
                let promoted_cu = self.b.ins().ushr_imm_u(cleared_stale, 2);
                let add_cu = self.b.ins().band(promoted_cu, s.promote_cu);
                let out = self.b.ins().bor(out, add_cu);
                let cleared_moved = self.b.ins().ushr_imm_u(cleared_stale, 1);
                let keep_moved = self.b.ins().bnot(cleared_moved);
                self.b.ins().band(out, keep_moved)
            }
            _ => disc,
        }
    }

    /// The per-instance state-buffer pointer (`I64`), loaded from wire
    /// slot 1. Only meaningful at offsets returned by
    /// [`claim_word`](Self::claim_word); 0 when the kernel
    /// claimed nothing (no claimed offset exists to read through it).
    pub fn state_ptr(&self) -> ClifValue {
        self.ctx.state.ptr
    }

    /// Claim one word from this body's channel at its root level.
    pub(crate) fn claim_word(&mut self) -> StateWord {
        assert_eq!(self.env.loop_depth, 0, "a loop slot needs its own word");
        let off = self.ctx.claims_channel().claim();
        self.claimed_word(off)
    }

    /// Address a claimed offset in this body's channel.
    pub(crate) fn claimed_word(&mut self, off: i32) -> StateWord {
        let base = self.ctx.claims_channel().ptr;
        let addr = self.b.ins().iadd_imm_s(base, off as i64);
        if self.ctx.claims == Channel::Site {
            self.b.ins().trapz(base, TrapCode::HEAP_OUT_OF_BOUNDS);
        }
        StateWord(addr)
    }

    /// Claim and register an owning chain's anchor in this body's channel.
    pub(crate) fn claim_anchor(
        &mut self,
        own_levels: u32,
        leaf: Option<triomphe::Arc<kernel_abi::SiteLeaf>>,
    ) -> (TruncAnchor, StateWord) {
        let channel = self.ctx.claims_channel();
        let off = channel.claim();
        channel.anchors.borrow_mut().push(kernel_abi::SiteAnchor {
            rel: (off / 8) as u32,
            own_levels,
            stamp: None,
            leaf,
        });
        let anchor = match self.ctx.claims {
            Channel::State => TruncAnchor::State(off),
            Channel::Site => TruncAnchor::Site(off),
        };
        (anchor, self.claimed_word(off))
    }

    /// Claim the anchor of a [`kernel_abi::SlotRoots`] chain of
    /// `own_levels` directory levels in this callee body's site channel:
    /// the per-slot roots of a self-call in a loop. `None` outside a
    /// callee body, which has no site channel.
    pub(crate) fn claim_slot_roots(
        &mut self,
        own_levels: u32,
    ) -> Option<(TruncAnchor, StateWord)> {
        if self.ctx.claims != Channel::Site {
            return None;
        }
        let off = self.ctx.site.claim();
        self.ctx
            .site
            .slot_roots
            .borrow_mut()
            .push(kernel_abi::SlotRoots { rel: (off / 8) as u32, own_levels });
        Some((TruncAnchor::Site(off), self.claimed_word(off)))
    }

    /// The leaf this body's code passes for its [`Self::claim_slot_roots`]
    /// chains.
    pub(crate) fn child_roots_leaf(&self) -> triomphe::Arc<kernel_abi::SiteLeaf> {
        self.ctx
            .child_roots
            .get_or_init(|| {
                triomphe::Arc::new(kernel_abi::SiteLeaf {
                    stride: 1,
                    anchors: triomphe::Arc::from_iter(std::iter::empty()),
                    self_blocks: triomphe::Arc::from_iter(std::iter::empty()),
                    key: None,
                })
            })
            .clone()
    }

    /// Open a scaffold loop's per-slot state-table frame; emit in the
    /// loop preheader. For each state site in `sites` it
    /// anchors a chain of owning tables mirroring the loop nesting
    /// (one directory level per enclosing frame) that ends in a leaf
    /// table with, per slot ordinal, a nested loop's one word or a
    /// call's callee block. A tainted source at any
    /// level grows that level only as an in-bounds guard, never as a
    /// logical resize. A frame is always pushed, possibly with no
    /// tables; [`close_slot_tables`](Self::close_slot_tables) must
    /// pop it after body emission.
    pub(crate) fn open_slot_tables(
        &mut self,
        sites: &[StateSite],
        len: ClifValue,
        src_disc: ClifValue,
        idx_var: Variable,
        keyed: Option<ClifValue>,
    ) -> Result<()> {
        let (tables, pending) = self.claim_slot_tables(sites, len, src_disc, keyed)?;
        let depth = self.env.loop_depth + 1;
        self.ctx.slot_tables.borrow_mut().push(SlotTableFrame {
            depth,
            idx_var,
            len,
            src_disc,
            tables,
            pending,
            keyed,
        });
        Ok(())
    }

    /// Claim a keyed loop's key rows and the order its slots held them
    /// in, as chains of the enclosing slots, and give each slot of
    /// `walked` its row ([`Keyed`]). Emit in the loop's preheader.
    pub(crate) fn claim_keyed(
        &mut self,
        walked: ClifValue,
        src_disc: ClifValue,
    ) -> Result<super::lower::Keyed> {
        let enclosing: SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
            let frames = self.ctx.slot_tables.borrow();
            frames.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
        };
        let n_dirs = enclosing.len();
        let leaf = triomphe::Arc::new(kernel_abi::SiteLeaf::keys());
        let (s_anchor, s_word) = self.claim_anchor(n_dirs as u32, Some(leaf.clone()));
        let (k_anchor, k_word) = self.claim_anchor(n_dirs as u32, Some(leaf.clone()));
        let (o_anchor, o_word) = self.claim_anchor(n_dirs as u32, None);
        let leaf_ptr = self.const_ptr(KernelConst::SiteLeaf(leaf.clone()))?;
        let no_leaf = self.b.ins().iconst(types::I64, 0);
        let s_word = self.emit_dir_walk(s_word.0, &enclosing, n_dirs, leaf_ptr)?;
        let k_word = self.emit_dir_walk(k_word.0, &enclosing, n_dirs, leaf_ptr)?;
        let o_word = self.emit_dir_walk(o_word.0, &enclosing, n_dirs, no_leaf)?;
        if let Some(f) = self.ctx.slot_tables.borrow_mut().last_mut() {
            let n_dirs = n_dirs as u32;
            f.pending.extend([s_anchor, k_anchor].map(|anchor| TruncRec {
                anchor,
                n_dirs,
                leaf: TruncLeaf::Blocks(leaf.clone()),
            }));
            f.pending.push(TruncRec {
                anchor: o_anchor,
                n_dirs,
                leaf: TruncLeaf::Table { stride: 1 },
            });
        }
        let valid = emit_untainted_i64(self.b, src_disc);
        let cap = self.call_helper(
            "graphix_walk_keyed",
            &[walked, s_word, k_word, o_word, valid],
        )?[0];
        Ok(super::lower::Keyed { walked, k_word, cap })
    }

    /// Claim a key-tracking anchor word ([`kernel_abi::SiteLeaf::keys`]) for
    /// a stateless keyed loop and report whether `walked`'s key set changed
    /// from the previous run (`1` or `0`). Emit in the loop's preheader.
    pub(crate) fn claim_map_keys(
        &mut self,
        walked: ClifValue,
        src_disc: ClifValue,
    ) -> Result<ClifValue> {
        let enclosing: SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
            let frames = self.ctx.slot_tables.borrow();
            frames.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
        };
        let n_dirs = enclosing.len();
        let leaf = triomphe::Arc::new(kernel_abi::SiteLeaf::keys());
        let (anchor, word) = self.claim_anchor(n_dirs as u32, Some(leaf.clone()));
        let leaf_ptr = self.const_ptr(KernelConst::SiteLeaf(leaf.clone()))?;
        let word = self.emit_dir_walk(word.0, &enclosing, n_dirs, leaf_ptr)?;
        if let Some(f) = self.ctx.slot_tables.borrow_mut().last_mut() {
            f.pending.push(TruncRec {
                anchor,
                n_dirs: n_dirs as u32,
                leaf: TruncLeaf::Blocks(leaf),
            });
        }
        let valid = emit_untainted_i64(self.b, src_disc);
        Ok(self.call_helper("graphix_walk_keys_changed", &[walked, word, valid])?[0])
    }

    /// Claim a loop's result-cache word: an anchor of `n_dirs` directory
    /// levels (mirroring any enclosing loops) whose leaf is a
    /// [`kernel_abi::SiteLeaf::loop_cache`] block. Returns the `*mut u64`
    /// address of the current slot's cache anchor word.
    pub(crate) fn claim_loop_cache(&mut self) -> Result<ClifValue> {
        let enclosing: SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
            let frames = self.ctx.slot_tables.borrow();
            frames.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
        };
        let n_dirs = enclosing.len();
        let leaf = triomphe::Arc::new(kernel_abi::SiteLeaf::loop_cache());
        let (anchor, word) = self.claim_anchor(n_dirs as u32, Some(leaf.clone()));
        let leaf_ptr = self.const_ptr(KernelConst::SiteLeaf(leaf.clone()))?;
        let word = self.emit_dir_walk(word.0, &enclosing, n_dirs, leaf_ptr)?;
        if let Some(f) = self.ctx.slot_tables.borrow_mut().last_mut() {
            f.pending.push(TruncRec {
                anchor,
                n_dirs: n_dirs as u32,
                leaf: TruncLeaf::Blocks(leaf),
            });
        }
        Ok(word)
    }

    /// The layout of the block another kernel takes from the call site
    /// `id`; none for a call of this kernel, whose blocks are a tree a
    /// slot ([`kernel_abi::SlotRoots`]).
    fn callee_blocks(&self, id: ExprId) -> Option<&'c SiteLayout> {
        let info = self.lambda_site(id)?;
        match std::ptr::eq(&*info.kernel, self.ctx.kernel) {
            true => None,
            false => self.callee_site_layout(kernel_abi::kernel_key(&info.kernel)),
        }
    }

    /// Whether a loop whose body holds `sites` keeps anything a slot at
    /// a time: a nested loop's word, or the block of a call that takes
    /// one.
    pub(crate) fn keeps_slot_state(&self, sites: &[StateSite]) -> bool {
        sites.iter().any(|site| match *site {
            StateSite::Loop(_) => true,
            StateSite::Call(id) => self.callee_blocks(id).is_none_or(|l| l.words > 0),
        })
    }

    /// The claims of [`Self::open_slot_tables`] for a loop at the next
    /// depth: its sites' tables. Their truncate records go to the
    /// enclosing loop's frame: the preheader sizes the tables each run,
    /// and an enclosing level's zero-length epoch, which skips it, is
    /// truncated at that level's exit. A `keyed` loop's are answered for
    /// its own frame, whose exit clears the rows of the keys that left
    /// and hands them on.
    pub(crate) fn claim_slot_tables(
        &mut self,
        sites: &[StateSite],
        len: ClifValue,
        src_disc: ClifValue,
        keyed: Option<ClifValue>,
    ) -> Result<(Vec<SlotTable>, Vec<TruncRec>)> {
        debug_assert!(
            self.ctx.closed_frame.borrow().is_none(),
            "a closed frame's slot truncates were never emitted"
        );
        // Every open loop pushed a frame, so the stack is the
        // enclosing-loop chain, outermost first.
        let enclosing: SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
            let frames = self.ctx.slot_tables.borrow();
            debug_assert_eq!(
                frames.len(),
                self.env.loop_depth as usize,
                "slot-table frames out of sync with loop depth"
            );
            frames.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
        };
        let n_dirs = enclosing.len();
        let mut tables = Vec::new();
        let mut pending: Vec<TruncRec> = Vec::new();
        for site in sites {
            match *site {
                StateSite::Loop(_) => {
                    let claim = self.claim_anchor(n_dirs as u32, None);
                    let (base, rec) = super::call::chain_leaf(
                        self,
                        1,
                        None,
                        claim,
                        &enclosing,
                        (len, src_disc),
                    )?;
                    pending.push(rec);
                    tables.push(SlotTable { site: *site, base });
                }
                StateSite::Call(id) => {
                    if let Some(layout) = self.callee_blocks(id).filter(|l| l.words > 0) {
                        let (base, rec) = super::call::callee_table(
                            self,
                            layout,
                            &enclosing,
                            (len, src_disc),
                        )?;
                        pending.push(rec);
                        tables.push(SlotTable { site: *site, base });
                    }
                }
            }
        }
        if keyed.is_some() {
            return Ok((tables, pending));
        }
        if let Some(f) = self.ctx.slot_tables.borrow_mut().last_mut() {
            f.pending.extend(pending);
        }
        Ok((tables, Vec::new()))
    }

    /// Walk one directory level per entry of `dirs` (an enclosing
    /// frame's `(len, src_disc, idx_var)`, outermost first) from the
    /// anchor word at `word`, ensuring each level's table owns
    /// `n_dirs - j` levels below it, and return the address of the
    /// current slot's word in the last one.
    pub(crate) fn emit_dir_walk(
        &mut self,
        word: ClifValue,
        dirs: &[(ClifValue, ClifValue, Variable)],
        n_dirs: usize,
        leaf_ptr: ClifValue,
    ) -> Result<ClifValue> {
        let mut word = word;
        for (j, (flen, fdisc, fidx)) in dirs.iter().enumerate() {
            let fvalid = emit_untainted_i64(self.b, *fdisc);
            let dir = if j == 0 && self.ctx.chunk {
                let call = self.call_helper(
                    "graphix_slot_state_table_shared",
                    &[word, *flen, fvalid],
                )?;
                call[0]
            } else {
                let own = self.b.ins().iconst(types::I64, (n_dirs - j) as i64);
                let call = self.call_helper(
                    "graphix_slot_state_table",
                    &[word, *flen, fvalid, own, leaf_ptr],
                )?;
                call[0]
            };
            let i = self.b.use_var(*fidx);
            let o = self.b.ins().ishl_imm_u(i, 3);
            word = self.b.ins().iadd(dir, o);
        }
        Ok(word)
    }

    /// Pop the frame [`open_slot_tables`](Self::open_slot_tables)
    /// pushed. Every scaffold loop emitter closes right after its body
    /// emission, before propagating a body error.
    pub(crate) fn close_slot_tables(&mut self) {
        let popped = self.ctx.slot_tables.borrow_mut().pop();
        // Stashed for `emit_slot_truncates` in the exit block, which
        // refuses the kernel when there was no frame to pop.
        *self.ctx.closed_frame.borrow_mut() = popped.map(|f| ClosedFrame {
            depth: f.depth,
            len: f.len,
            src_disc: f.src_disc,
            pending: f.pending,
            keyed: f.keyed,
        });
    }

    /// Emit the closed frame's chain re-ensures in the current block;
    /// every scaffold loop emitter calls this right after switching to
    /// its always-executed `loop_exit`. An in-body ensure never runs
    /// on a zero-length epoch, so the exit re-ensures level `depth`
    /// with this frame's len, truncating on a shrink; the records then
    /// propagate to the enclosing frame.
    pub(crate) fn emit_slot_truncates(&mut self) -> Result<()> {
        let Some(ClosedFrame { depth, len, src_disc, pending: recs, keyed }) =
            self.ctx.closed_frame.borrow_mut().take()
        else {
            bail!("emit_clif: a scaffold loop exit without a closed slot-table frame");
        };
        if recs.is_empty() {
            if let Some(k_word) = keyed {
                self.call_helper("graphix_keyed_commit", &[k_word])?;
            }
            return Ok(());
        }
        let k = depth as usize;
        let dirs: SmallVec<[(ClifValue, ClifValue, Variable); 4]> = {
            let frames = self.ctx.slot_tables.borrow();
            if frames.len() + 1 != k {
                bail!("emit_clif: a closed slot-table frame out of sync with its depth");
            }
            frames.iter().map(|f| (f.len, f.src_disc, f.idx_var)).collect()
        };
        let valid = emit_untainted_i64(self.b, src_disc);
        for r in recs.iter() {
            let n_dirs = r.n_dirs as usize;
            if k > n_dirs + 1 {
                bail!("emit_clif: a slot-chain record deeper than its claim");
            }
            let leaf_ptr = match r.leaf.site_leaf() {
                None => self.b.ins().iconst(types::I64, 0),
                Some(l) => self.const_ptr(KernelConst::SiteLeaf(l.clone()))?,
            };
            let word0 = match r.anchor {
                TruncAnchor::State(off) => {
                    let sp = self.state_ptr();
                    self.b.ins().iadd_imm_s(sp, off as i64)
                }
                TruncAnchor::Site(off) => {
                    let base = self.site_ptr();
                    self.b.ins().trapz(base, TrapCode::HEAP_OUT_OF_BOUNDS);
                    self.b.ins().iadd_imm_s(base, off as i64)
                }
            };
            {
                let cx = &mut *self;
                // Walk the still-open directory levels by their current
                // ordinals, then ensure level k: a directory when
                // k <= n_dirs, the leaf when k == n_dirs + 1.
                let word = cx.emit_dir_walk(word0, &dirs, n_dirs, leaf_ptr)?;
                if let Some(k_word) = keyed {
                    // the rows of the keys that left, at this loop's level
                    let (own, stride) = match (&r.leaf, k <= n_dirs) {
                        (_, true) => ((n_dirs - (k - 1)) as i64, 1),
                        (TruncLeaf::Table { stride }, false) => (0, *stride as i64),
                        (TruncLeaf::Blocks(leaf), false) => (0, leaf.stride as i64),
                    };
                    let own = cx.b.ins().iconst(types::I64, own);
                    let stride = cx.b.ins().iconst(types::I64, stride);
                    cx.call_helper(
                        "graphix_slot_rows_reset",
                        &[word, own, leaf_ptr, stride, k_word],
                    )?;
                }
                if k <= n_dirs {
                    let own = cx.b.ins().iconst(types::I64, (n_dirs - (k - 1)) as i64);
                    cx.call_helper(
                        "graphix_slot_state_table",
                        &[word, len, valid, own, leaf_ptr],
                    )?;
                } else {
                    super::call::ensure_leaf(
                        cx, word, len, valid, &r.leaf, leaf_ptr, false,
                    )?;
                }
            }
        }
        if let Some(k_word) = keyed {
            self.call_helper("graphix_keyed_commit", &[k_word])?;
        }
        if k > 1 {
            let mut frames = self.ctx.slot_tables.borrow_mut();
            if let Some(f) = frames.last_mut() {
                f.pending.extend(recs);
            }
        }
        Ok(())
    }

    /// The address of this slot's state word for the site at `id`
    /// (`table + idx * 8`) when the innermost open scaffold loop
    /// carries a table for it; `None` when there is no open loop, the
    /// site is at a different depth than the frame's body, or the
    /// frame claimed no table.
    pub(crate) fn slot_word(&mut self, id: ExprId) -> Option<StateWord> {
        let (idx_var, table) = {
            let frames = self.ctx.slot_tables.borrow();
            let f = frames.last()?;
            if f.depth != self.env.loop_depth {
                return None;
            }
            let t = f.tables.iter().find(|t| t.site == StateSite::Loop(id))?;
            (f.idx_var, t.base)
        };
        let i = self.b.use_var(idx_var);
        let off = self.b.ins().ishl_imm_u(i, 3);
        Some(StateWord(self.b.ins().iadd(table, off)))
    }

    /// The innermost open loop's table of callee blocks for the call
    /// site `id`, with the loop's slot ordinal, when the loop claimed one
    /// and the site is at its depth.
    pub(crate) fn callee_block_table(&self, id: ExprId) -> Option<(Variable, ClifValue)> {
        let frames = self.ctx.slot_tables.borrow();
        let f = frames.last()?;
        if f.depth != self.env.loop_depth {
            return None;
        }
        let t = f.tables.iter().find(|t| t.site == StateSite::Call(id))?;
        Some((f.idx_var, t.base))
    }

    /// Claim the word that roots a self-call's per-activation block
    /// tree ([`kernel_abi::SelfBlock`]); one per self-call site, so
    /// sibling calls at the same depth get separate trees. Refused
    /// inside scaffold loops, where the root would alias every slot.
    pub(crate) fn claim_self_block_word(&self) -> Option<i32> {
        if self.env.loop_depth > 0 || self.ctx.claims != Channel::Site {
            return None;
        }
        let off = self.ctx.site.claim();
        self.ctx.self_call_roots.borrow_mut().push(off);
        Some(off)
    }

    /// The per-call-site block base (`I64`); null only if no words are claimed.
    pub(crate) fn site_ptr(&self) -> ClifValue {
        self.ctx.site.ptr
    }

    /// Pointer to the enclosing region's staged input array (wire slot 3).
    pub(crate) fn region_inputs_ptr(&self) -> ClifValue {
        self.ctx.region_inputs_ptr
    }

    /// Set the collection-HOF callsite being inline-emitted (see
    /// [`LowerCtx::collection_site`]), returning the previous value
    /// for save/restore around the op emission.
    pub(crate) fn swap_collection_site(&self, id: Option<ExprId>) -> Option<ExprId> {
        self.ctx.collection_site.replace(id)
    }

    /// The collection-HOF callsite currently being inline-emitted.
    pub(crate) fn collection_site(&self) -> Option<ExprId> {
        self.ctx.collection_site.get()
    }

    /// Set the prototype call of the loop being emitted whose callback is
    /// a recursion's bare name, with that name (see
    /// [`LowerCtx::recursion_call`]), returning the previous value for
    /// save/restore around the loop's emission.
    pub(crate) fn swap_recursion_call(
        &self,
        call: Option<(ExprId, BindId)>,
    ) -> Option<(ExprId, BindId)> {
        self.ctx.recursion_call.replace(call)
    }

    /// The kernel the slots of a loop whose callback is a recursion's
    /// bare name `name` call through its prototype `call`
    /// (`CallSite::recursion_callback`): this body's own where `name` is
    /// its self binding, else the one discovery found for `call`, where
    /// that is the recursion `name` names.
    pub(crate) fn recursion_kernel(
        &self,
        call: &CallSite,
        name: BindId,
    ) -> Option<&'c LambdaCallInfo> {
        match self.ctx.self_call {
            Some(own) if own.bind == name => Some(own.info),
            _ => {
                let sites: &'c LambdaSites = self.ctx.lambda_call_sites;
                sites
                    .loop_call(call.spec().id, name)
                    .filter(|info| info.self_call == Some(name))
            }
        }
    }

    /// The [`SiteLayout`] of an already-DEFINED callee, by kernel
    /// identity ([`kernel_abi::kernel_key`]). `None` is a self-call
    /// (mutual recursion is refused at the call site), whose call site
    /// roots a per-activation block tree instead.
    pub(crate) fn callee_site_layout(&self, key: KernelKey) -> Option<&'c SiteLayout> {
        self.ctx.callee_layouts.get(&key)
    }

    /// Bracket scaffold-loop body emission, including the loop's own
    /// element/index/acc binds.
    pub fn enter_loop(&mut self) {
        self.env.loop_depth += 1;
    }

    pub fn exit_loop(&mut self) {
        debug_assert!(self.env.loop_depth > 0, "exit_loop without a matching enter_loop");
        self.env.loop_depth = self.env.loop_depth.saturating_sub(1);
    }

    /// The address of a constant the code refers to: an imported data
    /// symbol resolving to the pointer, one per distinct constant, whose
    /// recipe the body's record keeps for a loader.
    pub(crate) fn const_ptr(&mut self, recipe: KernelConst) -> Result<ClifValue> {
        let mut consts = self.ctx.consts.borrow_mut();
        // CR claude for claude: [perf/low] Each use of a constant scans every constant
        // the body has interned, so emitting a body is quadratic in its distinct
        // constants. An array literal of 50,000 distinct strings spends 2.7 s here and
        // one of 100,000 spends 11 s (debug build), where the same literal of one
        // repeated string is linear. Keep a hash index over the recipes beside the list
        // and look the recipe up in that. probe:
        // design/review-2026-12-26/repro/f-jit-const-intern-quadratic.py (f-jit-03)
        let gv = match consts.iter().find(|c| c.recipe.same_as(&recipe)) {
            Some(c) => c.gv,
            None => {
                let index =
                    u32::try_from(consts.len()).expect("constant index exceeds u32");
                let gv = Names::import_data(DataId::from_u32(index), self.b.func);
                consts.push(EmitConst { recipe, gv });
                gv
            }
        };
        Ok(self.b.ins().symbol_value(types::I64, gv))
    }

    /// The address of the interned `s`, shared by every use in the body.
    pub fn interned_str(&mut self, s: &ArcStr) -> Result<ClifValue> {
        self.const_ptr(KernelConst::Str(Box::new(s.clone())))
    }

    /// The builtin Apply-site info for `id`, if the region's discovery
    /// pass registered one.
    pub(crate) fn builtin_site(&self, id: ExprId) -> Option<&BuiltinCallSiteInfo> {
        self.ctx.builtin_apply_sites.get(&id)
    }

    /// The lambda call-site info for `id`, if `try_fuse`'s analysis
    /// registered one; `Some` means the callee kernel is declared in
    /// this function's `callee_refs` and ready to `call`. The prototype
    /// call of a loop under construction whose slots call a recursion by
    /// its bare name is that recursion's.
    pub(crate) fn lambda_site(&self, id: ExprId) -> Option<&'c LambdaCallInfo> {
        let sites: &'c LambdaSites = self.ctx.lambda_call_sites;
        match self.ctx.recursion_call.get() {
            Some((call, name)) if call == id => sites.loop_call(id, name),
            _ => sites.call(id),
        }
    }

    /// The kernel's own self-call when `cs` makes it, emitting a
    /// self-recursive lambda body: a call site that names the self binding
    /// calls the kernel's own FuncRef. A call names a binding by its
    /// function's Ref, and the prototype call of a loop under construction
    /// whose callback is a recursion's bare name by that name.
    pub(crate) fn own_call(&self, cs: &CallSite) -> Option<OwnCall<'c>> {
        match (self.ctx.recursion_call.get(), cs.fnode().view()) {
            (Some((id, _)), _) if id == cs.spec().id => self.loop_own_call(cs),
            (_, NodeView::Ref(r)) => self.ctx.self_call.filter(|own| own.bind == r.id),
            _ => None,
        }
    }

    /// The kernel's own self-call where `cs` is the prototype call of a
    /// loop under construction whose slots call this kernel's recursion
    /// by its bare name.
    pub(crate) fn loop_own_call(&self, cs: &CallSite) -> Option<OwnCall<'c>> {
        match self.ctx.recursion_call.get() {
            Some((id, name)) if id == cs.spec().id => {
                self.ctx.self_call.filter(|own| own.bind == name)
            }
            _ => None,
        }
    }

    /// The instance of the loop `cs` runs where it shares one the region
    /// runs around it (`CallSite::shared_loop_callback`).
    pub(crate) fn shared_loop(&self, cs: &CallSite) -> Option<&'c GXLambda> {
        let loops: &'c ErasedLoops<'c> = self.ctx.loops;
        let g = loops.get(&cs.static_target()?.instance)?.downcast_ref::<GXLambda>()?;
        cs.shared_loop_callback(g).is_some().then_some(g)
    }

    /// The kernel `cs` calls, where emission makes the call: its
    /// discovered callee's, else the kernel's own; for a collection whose
    /// callback is a recursion's bare name, the kernel its slots call.
    pub(crate) fn called_kernel(&self, cs: &CallSite) -> Option<&'c LambdaCallInfo> {
        self.lambda_site(cs.spec().id)
            .or_else(|| self.own_call(cs).map(|own| own.info))
            .or_else(|| {
                let (call, name) = match cs.recursion_callback() {
                    Some(rc) => rc,
                    None => cs.shared_loop_callback(self.shared_loop(cs)?)?,
                };
                self.recursion_kernel(call, name)
            })
    }

    /// The address of a value-shape constant, shared by equal values.
    pub fn interned_value(&mut self, v: &Value) -> Result<ClifValue> {
        self.const_ptr(KernelConst::Value(Box::new(v.clone())))
    }

    /// The address of a cast site's destination type.
    pub fn interned_type(&mut self, t: &Type) -> Result<ClifValue> {
        self.const_ptr(KernelConst::Type(Box::new(KernelType::new(t))))
    }

    /// The address of an abstract construction site (`T(v)`), sharing one
    /// parameter-key cell across values minted by this site.
    pub(crate) fn interned_construct_site(
        &mut self,
        t: &Type,
        name: &ArcStr,
    ) -> Result<ClifValue> {
        self.const_ptr(KernelConst::ConstructSite(Box::new(ConstructSite::new(
            t,
            name.clone(),
        ))))
    }

    /// The address of a handler-ful `?` site, the delivery drain's key
    /// (`graphix_qop_raise`).
    pub fn interned_qop_site(
        &mut self,
        site: crate::node::error::QopSite,
    ) -> Result<ClifValue> {
        self.const_ptr(KernelConst::QopSite(Box::new(site)))
    }
}

/// Ownership classification of a Node-rooted result: a binding read
/// is borrowed (the env slot keeps the ref) unless it is a String
/// (a String read clones), grouping is transparent to its tail,
/// everything else hands out an owned ref. Decides whether a clone is
/// needed before the source's scope drops.
pub fn node_composite_source(cx: &BodyCx, node: &Node) -> CompositeSource {
    let mut n: &dyn Update = &**node;
    loop {
        match n.view() {
            NodeView::Ref(r) => {
                let declared = cx.node_kind(n.typ()).and_then(LocalKind::of);
                let kind = declared.or_else(|| {
                    let idx = cx.env.position(r.id, ref_local_name(n.spec()))?;
                    Some(cx.env.locals[idx].kind)
                });
                return match kind {
                    Some(LocalKind::String) => CompositeSource::Owned,
                    _ => CompositeSource::Borrowed,
                };
            }
            NodeView::ExplicitParens(p) => n = &*p.n,
            _ => return CompositeSource::Owned,
        }
    }
}

/// True iff the node's own type derefs to `Type::Bottom`. A Bottom
/// node emits the shapeless placeholder `(NULL|TAINT, 0)`, which a
/// consumer typed from an external signature (HOF source, fold init,
/// lambda-call arg) would read as a pointer; Bottom unifies with every
/// signature type, so gate on the node itself and de-fuse.
pub fn node_is_bottom(node: &Node) -> bool {
    node.typ().with_deref(|t| matches!(t, Some(Type::Bottom)))
}

/// Clone a borrowed composite pointer so the result is owned; pass an
/// owned one through. `pub` for package crates' `Apply::emit_clif` impls.
pub fn ensure_owned_composite_src(
    cx: &mut BodyCx,
    src: CompositeSource,
    v: ClifValue,
) -> Result<ClifValue> {
    match src {
        CompositeSource::Owned => Ok(v),
        CompositeSource::Borrowed => {
            let call = cx.call_helper("graphix_valarray_clone", &[v])?;
            Ok(call[0])
        }
    }
}

/// Clone a borrowed two-word Value so the result is owned; pass an
/// owned one through. `pub` for package crates' `Apply::emit_clif` impls.
pub fn ensure_owned_value_src(
    cx: &mut BodyCx,
    src: CompositeSource,
    disc: ClifValue,
    payload: ClifValue,
) -> Result<(ClifValue, ClifValue)> {
    match src {
        CompositeSource::Owned => Ok((disc, payload)),
        CompositeSource::Borrowed => {
            // `graphix_value_clone` preserves the tag bits, so taint
            // rides through the clone.
            let call = cx.call_helper("graphix_value_clone", &[disc, payload])?;
            let r = call;
            Ok((r[0], r[1]))
        }
    }
}

/// What a slot of one kind does to a node's production of another.
#[derive(Clone, Copy)]
enum SlotFit {
    /// A scalar into a value slot: widened to the Value encoding,
    /// which owns nothing.
    Widen(PrimType),
    /// A value-shaped production into a narrower slot: made owned,
    /// then narrowed (a bottom's placeholder to the target's empty).
    Narrow(AbiKind),
    /// The production as it is.
    Same,
}

pub(super) fn node_fits_slot(cx: &BodyCx, node: &Node, slot: LocalKind) -> bool {
    match (cx.node_kind(node.typ()), slot) {
        (None | Some(AbiKind::Unit), _) => false,
        (Some(_), LocalKind::Value) => true,
        (
            Some(
                AbiKind::Array
                | AbiKind::Tuple
                | AbiKind::Struct
                | AbiKind::Variant
                | AbiKind::Nullable
                | AbiKind::Value,
            ),
            LocalKind::Composite,
        ) => true,
        (
            Some(AbiKind::String | AbiKind::Variant | AbiKind::Nullable | AbiKind::Value),
            LocalKind::String,
        ) => true,
        (Some(AbiKind::Scalar(p2)), LocalKind::Scalar(p)) => p2 == p,
        (
            Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value),
            LocalKind::Scalar(_),
        ) => true,
        _ => false,
    }
}

fn slot_fit(cx: &BodyCx, node: &Node, slot: LocalKind) -> SlotFit {
    match (cx.node_kind(node.typ()), slot) {
        (Some(AbiKind::Scalar(p)), LocalKind::Value) => SlotFit::Widen(p),
        (
            Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value),
            LocalKind::Composite,
        ) => SlotFit::Narrow(AbiKind::Array),
        (
            Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value),
            LocalKind::String,
        ) => SlotFit::Narrow(AbiKind::String),
        (
            Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value),
            LocalKind::Scalar(p),
        ) => SlotFit::Narrow(AbiKind::Scalar(p)),
        _ => SlotFit::Same,
    }
}

/// A node's production as a slot of some kind takes it.
pub(super) struct Slotted {
    pub(super) cv: CompiledExpr,
    /// Whether the slot must clone it to own it.
    pub(super) source: CompositeSource,
    /// What it leaves its consumer to drop when the slot only borrows it.
    pub(super) owns: Option<LocalKind>,
}

/// Emit `node` into a slot of kind `slot`: an argument, a tail loop's
/// rebind, a binding, a composite return or a fold's accumulator.
pub(super) fn emit_into_slot(
    cx: &mut BodyCx,
    node: &Node,
    slot: LocalKind,
) -> Result<Slotted> {
    if cx.node_kind(node.typ()) == Some(AbiKind::Unit) {
        let want = match slot {
            LocalKind::Scalar(p) => AbiKind::Scalar(p),
            LocalKind::Composite => AbiKind::Array,
            LocalKind::String => AbiKind::String,
            LocalKind::Value => AbiKind::Value,
        };
        let produced = node.emit_clif(cx)?;
        let cv = super::nodes::emit_bottom_placeholder_of_kind(cx, want, produced.disc)?;
        return Ok(Slotted {
            cv,
            source: CompositeSource::Owned,
            owns: owned_drop_kind(want, CompositeSource::Owned),
        });
    }
    let fit = slot_fit(cx, node, slot);
    let cv = node.emit_clif(cx)?;
    let source = node_composite_source(cx, node);
    Ok(match fit {
        SlotFit::Widen(p) => Slotted {
            cv: CompiledExpr::new(cv.disc, scalar_to_payload_i64(cx.b, p, cv.payload)),
            source: CompositeSource::Owned,
            owns: None,
        },
        SlotFit::Narrow(target) => {
            let (disc, payload) =
                ensure_owned_value_src(cx, source, cv.disc, cv.payload)?;
            Slotted {
                cv: narrow_value_to_kind(cx, CompiledExpr::new(disc, payload), target)?,
                source: CompositeSource::Owned,
                owns: owned_drop_kind(target, CompositeSource::Owned),
            }
        }
        SlotFit::Same => Slotted {
            cv,
            source,
            owns: cx.node_kind(node.typ()).and_then(|k| owned_drop_kind(k, source)),
        },
    })
}

/// Get (or lazily create) the kernel's single `pending_exit` block —
/// where every forced-bottom path jumps after dropping the owned set.
/// Its body (sentinel + `return`) is emitted at the end of
/// `compile_into_function`.
pub(super) fn pending_exit_block(b: &mut FunctionBuilder, ctx: &LowerCtx) -> Block {
    let mut slot = ctx.pending_exit.borrow_mut();
    match *slot {
        Some(blk) => blk,
        None => {
            let blk = b.create_block();
            *slot = Some(blk);
            blk
        }
    }
}

/// Abort the kernel from the current block (an interrupt at a loop
/// head, a forked loop's abort): set the abort flag, drop the in-flight
/// owned set, and jump to `pending_exit`. `FusedKernel::update`
/// discards the out words and keeps its resident, as the node-walk's
/// interrupted dispatch does. Terminates the block.
pub(super) fn emit_kernel_abort(cx: &mut BodyCx) -> Result<()> {
    cx.call_helper("graphix_abort_set", &[])?;
    emit_pending_abort(cx.b, cx.env, cx.ctx)
}

/// Emit `node` as the kernel's result under `return_type`'s
/// convention. A value-shape return (Variant/Nullable/Value) routes
/// through `emit_owned_value_operand_node`, since the body node's own
/// shape may differ (a tuple-literal body under a `['b, null]`
/// signature emits the composite convention).
pub(super) fn emit_return_from_node(
    cx: &mut BodyCx,
    return_type: &Type,
    node: &Node,
) -> Result<()> {
    if cx.node_kind(node.typ()) == Some(AbiKind::Unit) {
        let produced = node.emit_clif(cx)?;
        let ph = super::nodes::emit_bottom_placeholder(cx, return_type, produced.disc)?;
        return emit_kernel_return(cx, return_type, ph, CompositeSource::Owned);
    }
    match kernel_abi::abi_kind(return_type) {
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            let cv = emit_owned_value_operand_node(cx, node)?;
            emit_kernel_return(cx, return_type, cv, CompositeSource::Owned)
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let s = emit_into_slot(cx, node, LocalKind::Composite)?;
            emit_kernel_return(cx, return_type, s.cv, s.source)
        }
        Some(AbiKind::String) => {
            let s = emit_into_slot(cx, node, LocalKind::String)?;
            emit_kernel_return(cx, return_type, s.cv, s.source)
        }
        Some(AbiKind::Scalar(p)) => {
            let s = emit_into_slot(cx, node, LocalKind::Scalar(p))?;
            emit_kernel_return(cx, return_type, s.cv, s.source)
        }
        Some(AbiKind::Null) => {
            let cv = node.emit_clif(cx)?;
            let src = node_composite_source(cx, node);
            if matches!(
                cx.node_kind(node.typ()),
                Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value)
            ) && src == CompositeSource::Owned
            {
                let cv = narrow_value_to_kind(cx, cv, AbiKind::Null)?;
                return emit_kernel_return(cx, return_type, cv, CompositeSource::Owned);
            }
            emit_kernel_return(cx, return_type, cv, src)
        }
        _ => {
            let cv = node.emit_clif(cx)?;
            let src = node_composite_source(cx, node);
            emit_kernel_return(cx, return_type, cv, src)
        }
    }
}

/// A scrutinee's `disc` as its select's arms consume its delivery. A
/// dispatch is a call ([`crate::CFlag::Dispatch`]): its receiver's fire
/// is its method's argument's and fires nothing of its own, and a quiet
/// result the delivery reaches may be another member's, so it moved.
pub(super) fn scrutinee_delivery(
    b: &mut FunctionBuilder,
    dispatch: bool,
    disc: ClifValue,
) -> ClifValue {
    const _: () = assert!(MOVED == STALE >> 1);
    if !dispatch {
        return disc;
    }
    let quiet = b.ins().band_imm_u(disc, STALE);
    let fired = b.ins().bxor_imm_u(quiet, STALE);
    let moved = b.ins().ushr_imm_u(fired, 1);
    let d = b.ins().band_imm_u(disc, !CAUGHT_UP);
    let d = b.ins().bor_imm_u(d, STALE);
    b.ins().bor(d, moved)
}

/// An accumulator of the consumed inputs whose TAINT control flow
/// decides (a select's consulted guards, a tail loop's scrutinees),
/// before any is folded: STALE while none fired, MOVED (inverted) while
/// none moved, and CAUGHT_UP (`not_genuine`) while none genuinely fired.
/// One AND folds all three planes and two accumulators.
pub(super) const CONSUMED_NONE: i64 = STALE | MOVED | CAUGHT_UP;

/// Fold a consumed input's `disc` into the accumulator `acc`
/// ([`CONSUMED_NONE`]): STALE ANDs, MOVED ORs, CAUGHT_UP (`not_genuine`) ANDs.
pub(super) fn fold_consumed(
    b: &mut FunctionBuilder,
    acc: ClifValue,
    disc: ClifValue,
) -> ClifValue {
    const _: () = assert!((STALE as u64) >> 2 == CAUGHT_UP as u64);
    let s = b.ins().band_imm_u(disc, STALE);
    let s_to_cu = b.ins().ushr_imm_u(s, 2);
    let planes = b.ins().bor(disc, s_to_cu);
    let planes = b.ins().bxor_imm_u(planes, MOVED);
    b.ins().band(acc, planes)
}

/// `disc` as the result of what the accumulator `acc` consumed too
/// ([`CONSUMED_NONE`]): it fires when one of them fired (caught-up iff
/// every triggering input was caught-up), and moved when quiet and one
/// of them moved.
pub(super) fn apply_consumed(
    b: &mut FunctionBuilder,
    disc: ClifValue,
    acc: ClifValue,
) -> ClifValue {
    const _: () = assert!((STALE as u64) >> 1 == MOVED as u64);
    let disc_sn = stale_not_genuine(b, disc);
    let acc_sn = b.ins().band_imm_u(acc, STALE | CAUGHT_UP);
    let joined_sn = b.ins().band(disc_sn, acc_sn);
    let stale_cu = decode_stale_cu(b, joined_sn);
    let acc_unmoved = b.ins().bxor_imm_u(acc, MOVED);
    let acc_moved = b.ins().band_imm_u(acc_unmoved, MOVED);
    let disc_moved = b.ins().band_imm_u(disc, MOVED);
    let either_moved = b.ins().bor(disc_moved, acc_moved);
    let res_stale = b.ins().band_imm_u(stale_cu, STALE);
    let keep_moved = b.ins().ushr_imm_u(res_stale, 1);
    let res_moved = b.ins().band(either_moved, keep_moved);
    let base = b.ins().band_imm_u(disc, !(STALE | MOVED | CAUGHT_UP));
    let d = b.ins().bor(base, stale_cu);
    b.ins().bor(d, res_moved)
}

/// The STALE, MOVED, and CAUGHT_UP bits of what the accumulator `acc`
/// consumed ([`CONSUMED_NONE`]), as a disc holds them.
pub(super) fn consumed_tag(b: &mut FunctionBuilder, acc: ClifValue) -> ClifValue {
    const _: () = assert!((STALE as u64) >> 1 == MOVED as u64);
    let stale_cu = decode_stale_cu(b, acc);
    let unmoved = b.ins().bxor_imm_u(acc, MOVED);
    let stale = b.ins().band_imm_u(stale_cu, STALE);
    let keep_moved = b.ins().ushr_imm_u(stale, 1);
    let moved = b.ins().band(unmoved, keep_moved);
    b.ins().bor(stale_cu, moved)
}

pub(super) fn emit_kernel_return(
    cx: &mut BodyCx,
    return_type: &Type,
    mut cv: CompiledExpr,
    src: CompositeSource,
) -> Result<()> {
    #[cfg(debug_assertions)]
    if crate::dbgenv::gxdbg_callret() {
        use crate::fusion::emit_helpers::CallRetTag;
        let t = cx.b.ins().iconst(types::I64, CallRetTag::Return as i64);
        cx.call_helper("graphix_dbg_disc", &[t, cv.disc])?;
        let acc = cx.b.use_var(cx.ctx.tail.tail_scrut_stale_acc);
        let t3 = cx.b.ins().iconst(types::I64, CallRetTag::TailScrutAcc as i64);
        cx.call_helper("graphix_dbg_disc", &[t3, acc])?;
    }
    // The result fires if its value chain fired or any tail-select
    // scrutinee or consulted guard on the executed path did, in any
    // pass of the loop (`TailCtx::tail_scrut_stale_acc`).
    if cx.ctx.tail.loop_head.is_some() {
        let acc = cx.b.use_var(cx.ctx.tail.tail_scrut_stale_acc);
        cv.disc = apply_consumed(cx.b, cv.disc, acc);
    }
    // The disc is rebased on the static return shape's Value
    // discriminant: `TagValue::from_raw` decodes these exact bits, so
    // they must be a valid one-hot discriminant plus tag bits.
    match kernel_abi::abi_kind(return_type) {
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            let (disc, payload) = ensure_owned_value_src(cx, src, cv.disc, cv.payload)?;
            emit_scope_drops(cx, 0)?;
            cx.b.ins().return_(&[disc, payload]);
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let bits = ensure_owned_composite_src(cx, src, cv.payload)?;
            emit_scope_drops(cx, 0)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            cx.b.ins().return_(&[disc, bits]);
        }
        Some(AbiKind::String) => {
            // String results are owned at production.
            emit_scope_drops(cx, 0)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::STRING);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            cx.b.ins().return_(&[disc, cv.payload]);
        }
        Some(AbiKind::Null) => {
            emit_scope_drops(cx, 0)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::NULL);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            let payload = cx.b.ins().iconst(types::I64, 0);
            cx.b.ins().return_(&[disc, payload]);
        }
        Some(AbiKind::Scalar(p)) => {
            emit_scope_drops(cx, 0)?;
            // Widen the payload to the Value-encoded word (sign/zero
            // extension, float bitcast — `pack_value_to_u64`'s rules).
            let payload = scalar_to_payload_i64(cx.b, p, cv.payload);
            let base = scalar_disc(cx.b, p);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            cx.b.ins().return_(&[disc, payload]);
        }
        other => {
            return Err(anyhow!(
                "emit_kernel_return: kernel return shape {other:?} not \
                 representable — falls back to node-walk"
            ));
        }
    }
    Ok(())
}

/// The kernel-local name a `Ref` resolves to in [`JitEnv`]: kernel
/// params and block-lets both bind under the last component of the
/// Ref's `ModPath`.
pub(super) fn ref_local_name(spec: &Expr) -> Option<&str> {
    let name = match &spec.kind {
        ExprKind::Ref { name } => name,
        _ => return None,
    };
    let s: &str = name.0.as_ref();
    Some(netidx_core::path::Path::basename(s).unwrap_or(s))
}
