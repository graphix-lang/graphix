//! [`FusedKernel`]: the `Update` node over a JIT-compiled region. It
//! drives the region's input feeders, packs their values across the
//! JIT ABI boundary, and unpacks the result. It is spliced when its
//! region emits and gets its entry when the pass links; a region that
//! fails to emit is never spliced and its nodes keep node-walking.

#[cfg(debug_assertions)]
use crate::fusion::emit_helpers::record_fusion_invocation;
use crate::{
    BindId, CompileCtx, ExecCtx, Node, NodeView, Refs, StaticHold, Update,
    analysis::RegionFacts,
    cost::ForkSite,
    explain::{self, Because, Explain, Note},
    expr::Expr,
    fusion::{
        emit::{KernelType, WrappedKernel, pack_value_to_u64, prim_to_value_disc},
        emit_helpers::{
            self, EMPTY_ARR, SELF_BLOCK_GEN, TagValue, free_self_block_tree,
            free_slot_chain, reclaim_self_block_tree, reclaim_slot_chain,
        },
        kernel_abi::{self, KernelSig, ParamKind},
        share::Redirects,
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_nodes, encode_nodes, put_tag},
    },
    node::WakeBit,
    seek::BoundBy,
    tval::{Tag, value_words},
    typ::Type,
};
use anyhow::Result;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::sync::LazyLock;
use triomphe::Arc;

/// The placeholder words of an absent composite input.
static EMPTY_ARRAY: LazyLock<Value> = LazyLock::new(|| Value::Array(EMPTY_ARR.clone()));
static EMPTY_STRING: Value = Value::String(arcstr::literal!(""));

/// An `Update` node over a compiled kernel and its input feeders.
pub struct FusedKernel {
    spec: Expr,
    /// Owns the typedefs it names: one the replaced region declared is
    /// deleted with it.
    typ: KernelType,
    /// What the region it replaced did (`analysis::region_facts`).
    facts: RegionFacts,
    /// One feeder Node per kernel input slot.
    feeders: Box<[Node]>,
    pub(crate) fork: ForkSite,
    /// Set by `sleep()`, taken by the next update; feeds wire slot 0 bit 1.
    slept: WakeBit,
    /// The ABI contract; the `Arc` pointer is also the kernel's identity
    /// in the JIT's `by_kernel` cache.
    kernel: Arc<KernelSig>,
    jit: WrappedKernel,
    /// Per-instance state words (wire slot 1): prev-length words (zero
    /// means no previous observation; consumers store `value + 1`), the
    /// root body's slot-chain anchor words (`jit.slot_table_words`), its
    /// activation-tree roots (`jit.state_self_blocks`), and the site
    /// blocks carved for its callees. `free_state` owns and frees the
    /// slot-chain anchors and activation-tree roots; `update` reclaims
    /// unreachable blocks from both.
    state: Box<[u64]>,
    /// The last result; ridden when no feeder fired or moved and the set
    /// of bottom inputs is unchanged since the run that made it.
    resident: TagValue,
    /// Bitset of feeders whose input stood bottom on the last completed
    /// run, and whether any run has completed yet since creation/rebirth.
    bottom_mask: SmallVec<[u64; 1]>,
    ran: bool,
    /// `self_gen` is stamped into every activation block reached by an
    /// invocation; blocks left unstamped are freed afterwards. The walk
    /// runs only when the reach count falls below the live blocks:
    /// `tree_size` plus those the invocation made.
    self_gen: u64,
    /// The activation blocks live after the last invocation.
    tree_size: u64,
    /// Monotonic invocation generation carried in slot 0's upper 62 bits so
    /// cached loops detect skipped arms or aborted runs.
    run_gen: u64,
    /// A slot's kernel shared with its prototype delivers these raises
    /// to the slot's handlers (`fusion::share`).
    redirects: Redirects,
    /// What the region it replaced bound statically, its callees'
    /// instances' included: the kernel calls those definitions.
    static_holds: Box<[StaticHold]>,
}

impl Drop for FusedKernel {
    fn drop(&mut self) {
        self.free_state();
    }
}

impl std::fmt::Debug for FusedKernel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("FusedKernel")
            .field("fn_name", &self.kernel.fn_name)
            .field("inputs", &self.feeders.len())
            .finish()
    }
}

impl FusedKernel {
    fn free_state(&mut self) {
        // Instance death and a rebirth free the slot chains and activation
        // trees; `sleep` does not touch them.
        // SAFETY: the words are taken out of the state, so each chain and
        // tree is freed once, by the layout the wrapper describes.
        for a in self.jit.slot_table_words.iter() {
            let p = std::mem::replace(&mut self.state[a.rel as usize], 0);
            unsafe { free_slot_chain(p, a.own_levels as u64, a.leaf.as_deref()) };
        }
        for b in self.jit.state_self_blocks.iter() {
            let p = std::mem::replace(&mut self.state[b.rel as usize], 0);
            unsafe { free_self_block_tree(p, &b.layout) };
        }
    }

    pub(crate) fn new(
        spec: Expr,
        typ: Type,
        facts: RegionFacts,
        kernel: Arc<KernelSig>,
        jit: WrappedKernel,
        feeders: Box<[Node]>,
        static_holds: Box<[StaticHold]>,
    ) -> Node {
        Self::with_fork(
            spec,
            typ,
            facts,
            kernel,
            jit,
            feeders,
            ForkSite::default(),
            static_holds,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn with_fork(
        spec: Expr,
        typ: Type,
        facts: RegionFacts,
        kernel: Arc<KernelSig>,
        jit: WrappedKernel,
        feeders: Box<[Node]>,
        fork: ForkSite,
        static_holds: Box<[StaticHold]>,
    ) -> Node {
        debug_assert_eq!(feeders.len(), kernel.params.len(), "one feeder per param");
        let state = vec![0u64; jit.state_words].into_boxed_slice();
        let bottom_mask = smallvec![0u64; feeders.len().div_ceil(64)];
        Node::new(Self {
            spec,
            typ: KernelType::new(&typ),
            facts,
            feeders,
            fork,
            slept: WakeBit::default(),
            kernel,
            jit,
            state,
            resident: TagValue::phantom(),
            bottom_mask,
            ran: false,
            self_gen: 0,
            tree_size: 0,
            run_gen: 0,
            redirects: Box::default(),
            static_holds,
        })
    }

    /// Decide whether this kernel's finalized feeders are independent
    /// during fusion so images persist the verdict and warm cycle 0
    /// forks immediately.
    pub(crate) fn plan_fork(&self, ctx: &CompileCtx) {
        if self.feeders.len() >= 2 && !self.fork.1.decided() {
            self.fork.1.decided_by_analysis(crate::analysis::independent(
                self.feeders.iter(),
                ctx,
                crate::analysis::Sites::Statements,
            ));
        }
    }

    /// What the region it replaced did.
    pub(crate) fn facts(&self) -> RegionFacts {
        self.facts
    }

    /// The kernel signature this region fused into.
    pub fn kernel(&self) -> &Arc<KernelSig> {
        &self.kernel
    }

    pub(crate) fn jit(&self) -> &WrappedKernel {
        &self.jit
    }

    pub(crate) fn redirect(&mut self, redirects: Redirects) {
        self.redirects = redirects
    }

    /// The input a read of `id` feeds.
    fn input(&self, id: BindId) -> Option<usize> {
        self.feeders
            .iter()
            .position(|f| matches!(f.view(), NodeView::Ref(r) if r.id == id))
    }

    /// Whether a read of `id` feeds an input.
    pub(crate) fn has_input(&self, id: BindId) -> bool {
        self.input(id).is_some()
    }

    /// Feed the input a read of `id` feeds ([`Self::has_input`]) from
    /// `node` instead.
    pub(crate) fn feed(&mut self, ctx: &mut CompileCtx, id: BindId, node: Node) {
        let i = self.input(id).expect("an input read from the id");
        ctx.discard(std::mem::replace(&mut self.feeders[i], node));
    }

    /// The feeder nodes, one per kernel input slot.
    pub fn feeders(&self) -> &[Node] {
        &self.feeders
    }

    /// Whether this kernel holds per-instance state words across invocations.
    pub(crate) fn has_state(&self) -> bool {
        !self.state.is_empty()
    }

    // XCR gemini for gemini: [bug/medium] `FusedKernel::image_encode` omits `self.fork`
    // and `FusedKernel::image_decode` initializes `ForkSite::default()` (`None`), so a
    // warm `FusedKernel` loses forking on cycle 0 and permanently when materialized
    // feeders record no deferred refs/discards (e.g. 0-arg/constant lambdas or nested
    // `Callee::Imaged`, where `apply_deferred` skips `ctx.control.rebuilt()`), leaving
    // `Siblings::decide` stuck on `open_at == Some(rebuilds)` even under `ParMode::Force`
    // or `#[parallel]`. Note that `analysis::analyze`/`plan_forks` runs before
    // `fusion::fuse` in `check_and_fuse_with` (`lib.rs`), so `FusedKernel::fork` is still
    // `None` at image write time; merely encoding `self.fork` is insufficient. Populate
    // `FusedKernel::fork` during or after fusion, encode/decode `self.fork` in
    // `FusedKernel::image_encode`/`image_decode`, and call `ctx.control.rebuilt()`
    // unconditionally in `CallSite::materialize`. (ti-41)
    // 2026-12-10 gemini: Planned FusedKernel::fork via FusedKernel::plan_fork in
    // fusion::take_attempt, encoded/decoded fork in
    // FusedKernel::image_encode/image_decode, and called ctx.control.rebuilt()
    // unconditionally in CallSite::materialize; regression test:
    // lang::cr_compiler_fusion::warm_fused_kernel_forks_on_cycle_zero_and_materialize_bumps_rebuilds.

    /// Rebuild a region from an image: the wrapper record installs into
    /// the context's module and the node allocates fresh state.
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Expr::decode(buf)?;
        let typ = Type::decode(buf)?;
        let facts = RegionFacts::decode(buf)?;
        let feeders = decode_nodes(ctx, buf)?.into_boxed_slice();
        let fork = ForkSite::image_decode(buf)?;
        let (jit, kernel) = WrappedKernel::image_decode(&ctx.fusion, buf)?;
        if feeders.len() != kernel.params.len() {
            return Err(PackError::InvalidFormat);
        }
        let n = image::decode_count(buf, 2)?;
        let mut static_holds = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        for _ in 0..n {
            let (id, call) = <(BindId, Arc<Expr>) as Pack>::decode(buf)?;
            static_holds.push(ctx.hold_static(id, &call));
        }
        Ok(Self::with_fork(
            spec,
            typ,
            facts,
            kernel,
            jit,
            feeders,
            fork,
            static_holds.into_boxed_slice(),
        ))
    }

    /// Nothing ran yet: every word the image does not carry is initial.
    fn quiescent(&self) -> bool {
        let mut slept = self.slept;
        !self.ran
            && self.state.iter().all(|w| *w == 0)
            && !slept.take()
            && self.self_gen == 0
            && self.tree_size == 0
            && self.run_gen == 0
            && self.resident.tag() == Tag::STALE_BOTTOM
            && self.resident.with_value(|v| matches!(v, Value::Null))
    }

    /// The `(disc, payload)` words of one input: the Value encoding of
    /// its production with the tag folded on, or a placeholder under
    /// TAINT for an absent one. The words borrow the feeder's resident
    /// (or a static): the kernel clones what it keeps on entry.
    fn stage(p: &ParamKind, name: &str, tv: &TagValue) -> (u64, u64) {
        let tag = tv.tag();
        // The typechecker and the runtime disagree about this slot: a
        // compiler bug, not a program's, and nothing downstream could be
        // trusted past it.
        let mismatch = |v: &Value| -> ! {
            panic!(
                "kernel param `{name}`: runtime {v:?} does not match the compiled {p:?} slot"
            )
        };
        let flag = (tag.bits() as u64) << 56;
        if tag.is_bottom() {
            let [disc, payload] = match p {
                ParamKind::Scalar(prim) => [prim_to_value_disc(*prim) as u64, 0],
                ParamKind::Array { .. }
                | ParamKind::Tuple { .. }
                | ParamKind::Struct { .. } => value_words(&EMPTY_ARRAY),
                ParamKind::String => value_words(&EMPTY_STRING),
                ParamKind::Variant { .. }
                | ParamKind::Nullable { .. }
                | ParamKind::Value { .. } => value_words(&Value::Null),
            };
            return (disc | flag, payload);
        }
        tv.with_value(|v| {
            let [disc, payload] = match (p, v) {
                (ParamKind::Scalar(prim), v) => match pack_value_to_u64(v, *prim) {
                    Some(payload) => [prim_to_value_disc(*prim) as u64, payload],
                    None => mismatch(v),
                },
                (ParamKind::Array { .. }, v) if crate::rep::array_elems(v).is_some() => {
                    value_words(v)
                }
                (ParamKind::Tuple { .. }, v) if crate::rep::tuple_elems(v).is_some() => {
                    value_words(v)
                }
                (ParamKind::Struct { .. }, v)
                    if crate::rep::struct_fields(v).is_some() =>
                {
                    value_words(v)
                }
                (ParamKind::String, Value::String(_))
                | (
                    ParamKind::Variant { .. }
                    | ParamKind::Nullable { .. }
                    | ParamKind::Value { .. },
                    _,
                ) => value_words(v),
                (_, v) => mismatch(v),
            };
            (disc | flag, payload)
        })
    }
}

impl FusedKernel {
    /// Why the block has no value: fused code is a box, so what it reads.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let mut parts = Vec::new();
        self.feeders.iter().for_each(|n| cx.explain(n, &mut parts));
        let spec = Arc::new(self.spec.clone());
        out.push(Because::Of { spec, note: Note::Fused, parts })
    }
}

impl Update for FusedKernel {
    /// An instance checks this node as its definition's check did.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        _types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.feeders.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.feeders.iter_mut().for_each(f)
    }

    fn refs(&self, refs: &mut Refs) {
        if refs.seeks_inside(&self.spec)
            || self.static_holds.iter().any(|h| refs.seeks_callee(h.id))
        {
            let valued = !self.resident.tag().is_bottom() && !self.resident.is_sentinel();
            let produced = valued.then(|| self.resident.value_cloned());
            let fused = Some((self.typ().snapshot(), produced));
            let spec = Arc::new(self.spec.clone());
            refs.sought(spec, BoundBy::Fused, fused, Vec::new(), |r| {
                self.feeders.iter().for_each(|n| n.refs(r))
            })
        }
        refs.static_holds(&self.static_holds);
        self.feeders.iter().for_each(|n| n.refs(refs))
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        crate::stack::with_control(&ctx.control, || self.free_state());
        self.for_each_child_mut(&mut |node| node.delete(ctx));
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.quiescent() || !self.redirects.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        let w = &self.jit;
        put_tag(NodeTag::Fused, buf);
        self.spec.encode(buf)?;
        self.typ.typ.encode(buf)?;
        self.facts.encode(buf)?;
        encode_nodes(&self.feeders, buf)?;
        self.fork.image_encode(buf)?;
        w.image_encode(buf)?;
        let held: Vec<(BindId, Arc<Expr>)> =
            self.static_holds.iter().map(|h| (h.id, h.call.clone())).collect();
        held.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let woke = self.slept.take();
        // born again (a seq step's next run): its interior memory starts
        // afresh, as a call site's builtins are reborn
        if woke && ctx.event.born() {
            crate::stack::with_control(&ctx.control, || self.free_state());
            self.state.fill(0);
            self.tree_size = 0;
            self.run_gen = 0;
            self.bottom_mask.fill(0);
            self.ran = false;
        }
        // the feeders are a fork point, as a call's arguments are
        let (tag, mut polled) =
            crate::node::gather(ctx, &mut self.feeders, &mut self.fork);
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let any_updated = tag.triggers();
        let any_moved = tag.moved();
        if crate::dbgenv::gxdbg_kpoll() {
            eprintln!(
                "KPOLL {} init={} any_updated={any_updated} tags={:?} present={:?}",
                self.kernel.fn_name,
                ctx.event.init(),
                polled.iter().map(|tv| tv.tag().bits()).collect::<Vec<_>>(),
                polled.iter().map(|tv| !tv.is_bottom()).collect::<Vec<_>>(),
            );
        }
        let mut next_bottoms: SmallVec<[u64; 1]> =
            smallvec![0u64; self.bottom_mask.len()];
        for (i, tv) in polled.iter().enumerate() {
            if tv.tag().is_bottom() {
                next_bottoms[i / 64] |= 1u64 << (i % 64);
            }
        }
        let bottom_changed = !self.ran || next_bottoms != self.bottom_mask;
        if !(any_updated || any_moved || ctx.event.init() || woke || bottom_changed) {
            return self.resident.ride();
        }
        if crate::dbgenv::graphix_dbg_invoke() {
            eprintln!(
                "KERNEL INVOKE {} init={} fired={:?} present={:?}",
                self.kernel.fn_name,
                ctx.event.init(),
                polled.iter().map(|tv| tv.is_fired()).collect::<Vec<_>>(),
                polled.iter().map(|tv| !tv.is_bottom()).collect::<Vec<_>>()
            );
        }
        #[cfg(debug_assertions)]
        record_fusion_invocation();
        let mut slots: LPooled<Vec<u64>> = LPooled::take();
        // slot 0: the context word
        let wake = ctx.event.wake() || woke;
        self.run_gen = (self.run_gen + 1) & kernel_abi::CTX_GEN_MASK;
        if self.run_gen == 0 {
            self.run_gen = 1;
        }
        slots.push(kernel_abi::ctx_word(ctx.event.born(), wake, self.run_gen));
        slots.push(if self.state.is_empty() {
            0
        } else {
            self.state.as_mut_ptr() as u64
        });
        // a region parent claims no site words
        slots.push(0);
        // slot 3: region input-array pointer, filled after inputs are pushed
        slots.push(0);
        for (p, tv) in self.kernel.params.iter().zip(polled.drain(..)) {
            let (disc, payload) = Self::stage(&p.kind, &p.name, tv);
            slots.push(disc);
            slots.push(payload);
        }
        if self.jit.capture_slots > 0 {
            let new_len = slots.len() + 2 * self.jit.capture_slots;
            slots.resize(new_len, 0);
        }
        debug_assert_eq!(
            slots.len(),
            self.kernel.abi_wire_slots_total() + 2 * self.jit.capture_slots,
            "packed slot count must match the kernel ABI layout"
        );
        // Derive a single mutable provenance for `slots`: slot 3 points into
        // `&slots[CTX_WIRE_SLOTS..]`, where the parent kernel may mirror
        // `parent_let_slots` writes during `f(...)`.
        let slots_ptr = slots.as_mut_ptr();
        if !self.kernel.params.is_empty() || self.jit.capture_slots > 0 {
            // SAFETY: `slots` has `CTX_WIRE_SLOTS + 2 * (params.len() + capture_slots)`
            // elements and is not reallocated or borrowed for the duration of `f(...)`.
            unsafe {
                *slots_ptr.add(3) = slots_ptr.add(kernel_abi::CTX_WIRE_SLOTS) as u64;
            }
        }
        let mut out: [u64; 2] = [0, 0];
        let f = unsafe { self.jit.fn_ptr() };
        // A run nested in another on this thread (a stolen pool job, a
        // value hook) must neither see nor clobber the enclosing run's
        // abort, panic or reach count: each is saved and restored.
        let locals = emit_helpers::RunLocals::enter();
        let has_self_blocks = !self.jit.state_self_blocks.is_empty()
            || self.jit.slot_table_words.iter().any(|a| a.roots_trees());
        let shrink_gen = has_self_blocks.then(|| {
            self.self_gen = self.self_gen.wrapping_add(1);
            self.self_gen
        });
        let generation =
            crate::Restore::replace(&SELF_BLOCK_GEN, shrink_gen.unwrap_or(0));
        // The run reads its env loan under the value-hook loan (a
        // snapshot when a hook can fire) and delivers its raises after.
        // SAFETY: `slots_ptr` points to the ABI-packed `slots` buffer
        // (asserted above) with mutable provenance for parent-let capture
        // slots, and `out` is two words the wrapper fills.
        let body = ctx.fork.body();
        let loan = super::par_loop::ParLoan {
            mode: ctx.fork_mode(),
            body_mode: ctx.with_fork_flags(body, |ctx| ctx.fork_mode()),
            forced: ctx.fork.forced,
            control: &*ctx.control,
        };
        let mut run = |env: &crate::env::Env| {
            emit_helpers::with_deferred(|| {
                emit_helpers::with_kernel_env(env, || {
                    super::par_loop::with_par_loan(Some(loan), || unsafe {
                        f(slots_ptr as *const u64, out.as_mut_ptr());
                    })
                })
            })
        };
        // only a kernel that meets an abstract value takes the value-hook
        // loan, under which its loops never fork
        let ((), mut deferred) = match self.jit.meets_abstract {
            true => crate::node::coretraits::with_display_hooks(ctx, run),
            false => run(&ctx.env),
        };
        // a panicked or stopped run raises nothing and performs nothing, as the
        // node-walk unwinding at the panicking or interrupted call would not
        let emit_helpers::RunReport { aborted: pending, panic, reached, made } =
            locals.report();
        let stopped = pending || ctx.control.interrupted();
        if panic.is_some() || stopped {
            deferred.raises.clear();
            deferred.io.clear();
            // Advance past the aborted generation so partial loop caches
            // recompute on the next completed invocation.
            self.run_gen = (self.run_gen + 1) & kernel_abi::CTX_GEN_MASK;
            if self.run_gen == 0 {
                self.run_gen = 1;
            }
        }
        for (site, v) in deferred.raises.drain(..) {
            // SAFETY: `site` is a `QopSite` constant of the kernel's
            // record, which outlives its code.
            let site = unsafe { &*site };
            let (handler, top) = self
                .redirects
                .iter()
                .find(|((h, t), _)| h.same(&site.handler) && *t == site.own_top)
                .map_or((&site.handler, site.own_top), |(_, (h, t))| (h, *t));
            if let Value::Error(e) = v {
                handler.raise(ctx.rt.cycle());
                crate::node::error::deliver_error(
                    ctx,
                    handler,
                    top,
                    &site.spec,
                    &site.raised.typ,
                    &site.values,
                    (*e).clone(),
                );
            }
        }
        for (site, args) in deferred.io.drain(..) {
            // SAFETY: `site` is an `IoSite` constant of the kernel's
            // record, which outlives its code.
            let site = unsafe { &*site };
            match ctx.builtin_perform(&site.builtin) {
                Some(perform) => perform(ctx, site, &args),
                None => unreachable!("{} is not an Effect::Io builtin", site.builtin),
            }
        }
        drop(locals);
        // Must run before the pending early return. An aborted run
        // reached only a prefix, so its reach count is not a shrink signal.
        if let Some(generation) = shrink_gen {
            // what was live plus what this run made; an aborted run only adds
            let live = self.tree_size + made;
            if stopped || panic.is_some() {
                self.tree_size = live;
            } else {
                if reached < live {
                    // SAFETY: the root words are this kernel's own state,
                    // laid out as the wrapper describes.
                    for b in self.jit.state_self_blocks.iter() {
                        unsafe {
                            reclaim_self_block_tree(
                                (&mut self.state[b.rel as usize]) as *mut u64,
                                &b.layout,
                                generation,
                            )
                        };
                    }
                    for a in self.jit.slot_table_words.iter() {
                        unsafe {
                            reclaim_slot_chain(
                                (&mut self.state[a.rel as usize]) as *mut u64,
                                a.own_levels as u64,
                                a.leaf.as_deref(),
                                generation,
                            )
                        };
                    }
                }
                self.tree_size = reached;
            }
        }
        drop(generation);
        if let Some(p) = panic {
            if !pending {
                // SAFETY: a run that did not abort wrote a real Value.
                drop(unsafe { TagValue::from_raw(out[0], out[1]) });
            }
            std::panic::resume_unwind(p)
        }
        if !ctx.control.interrupted() {
            self.bottom_mask = next_bottoms;
            self.ran = true;
        }
        if stopped {
            if !pending {
                // SAFETY: a non-pending run wrote a real Value's words into `out`.
                drop(unsafe { TagValue::from_raw(out[0], out[1]) });
            }
            if crate::dbgenv::graphix_dbg_invoke() {
                eprintln!("KERNEL RESULT {} PENDING", self.kernel.fn_name);
            }
            return self.resident.ride();
        }
        // SAFETY: a non-pending run wrote a real Value's words into `out`.
        let tv = unsafe { TagValue::from_raw(out[0], out[1]) };
        let tag = tv.tag();
        if crate::dbgenv::graphix_dbg_invoke() {
            eprintln!("KERNEL RESULT {} tag={tag:?} pending=false", self.kernel.fn_name);
        }
        if tag.is_bottom() {
            drop(tv.value());
            return self.resident.set(TagValue::tagged(Value::Null, tag));
        }
        let v = tv.value();
        self.resident.set(TagValue::tagged(v, tag))
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        if crate::dbgenv::gxdbg_kernel_sleep() {
            eprintln!("FUSED-KERNEL-SLEEP {:?}", self.spec.id);
        }
        // Sleep is pause: interior memory survives it.
        self.slept.set();
        for feeder in self.feeders.iter_mut() {
            feeder.sleep(ctx);
        }
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx) -> Result<()> {
        Ok(())
    }

    fn typecheck1(&mut self, _ctx: &mut CompileCtx) -> Result<()> {
        Ok(())
    }

    fn typ(&self) -> &Type {
        &self.typ.typ
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::FusedKernel(self)
    }
}

#[cfg(test)]
mod tests {
    use crate::fusion::{emit::pack_value_to_u64, kernel_abi::PrimType};
    use netidx_value::Value;

    fn unpack_u64_to_value(bits: u64, prim: PrimType) -> Value {
        match prim {
            PrimType::I8 => Value::I8(bits as i8),
            PrimType::I16 => Value::I16(bits as i16),
            PrimType::I32 => Value::I32(bits as i32),
            PrimType::I64 => Value::I64(bits as i64),
            PrimType::U8 => Value::U8(bits as u8),
            PrimType::U16 => Value::U16(bits as u16),
            PrimType::U32 => Value::U32(bits as u32),
            PrimType::U64 => Value::U64(bits),
            PrimType::F32 => Value::F32(f32::from_bits(bits as u32)),
            PrimType::F64 => Value::F64(f64::from_bits(bits)),
            PrimType::Bool => Value::Bool(bits != 0),
        }
    }

    #[test]
    fn value_boundary_bits_round_trip() {
        let cases: &[(Value, PrimType)] = &[
            (Value::I64(42), PrimType::I64),
            (Value::I64(i64::MIN), PrimType::I64),
            (Value::F64(3.14), PrimType::F64),
            (Value::F32(2.5), PrimType::F32),
            (Value::Bool(true), PrimType::Bool),
            (Value::Bool(false), PrimType::Bool),
            (Value::U32(7), PrimType::U32),
            (Value::U64(u64::MAX), PrimType::U64),
            (Value::I8(-1), PrimType::I8),
        ];
        for (v, p) in cases {
            let bits = pack_value_to_u64(v, *p).expect("matching prim");
            assert_eq!(unpack_u64_to_value(bits, *p), *v);
        }
    }

    #[test]
    fn varints_fill_no_scalar_slot() {
        let cases: &[(Value, PrimType)] = &[
            (Value::Z32(-3), PrimType::I32),
            (Value::V32(3), PrimType::U32),
            (Value::Z64(-3), PrimType::I64),
            (Value::V64(3), PrimType::U64),
        ];
        for (v, p) in cases {
            assert_eq!(pack_value_to_u64(v, *p), None, "{v:?} packed as {p:?}");
        }
    }
}
