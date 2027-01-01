//! Per-context CLIF emission state: symbol/id tables ([`Names`]), layered
//! body/signature caches, and region compilation into pending CLIF functions.

use super::{
    super::{
        body::{BodyRole, BodySource, BodySpec, ErasedLoops, NodeBodyEmitter},
        lower::{
            Callees, EmittedBody, HelperFuncIds, KernelFns, OwnCall, SiteLayout,
            compile_into_function,
        },
        record::{BodyRecord, EmitConst, RecordReloc, RelocTarget},
    },
    KernelEntry, WrappedKernel,
    generation::{host_isa, kernel_signature, parent_signature, trampoline_signature},
};
use crate::{
    BindId, Node,
    env::Env,
    expr::ExprId,
    fusion::{
        CalleeBody, LambdaCallInfo, LambdaSites, Loops,
        kernel_abi::{self, KernelKey, KernelSig},
        lowering::{BuiltinCallSiteInfo, RegionCapture, RegionLayout},
    },
    profile::{self, Phase},
    typ::AbstractId,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context as AnyContext, Result, anyhow, bail};
use cranelift_codegen::{
    ir::{
        ExtFuncData, ExternalName, FuncRef, Function, GlobalValue, GlobalValueData,
        InstBuilder, MemFlagsData, Signature, UserExternalName, UserExternalNameRef,
        UserFuncName, Value as ClifValue, immediates::Imm64,
    },
    isa::OwnedTargetIsa,
};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_module::{DataId, FuncId, ModuleReloc, ModuleRelocTarget};
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::RefCell,
    collections::BTreeMap,
    sync::{Arc as SArc, atomic::AtomicU64},
};
use triomphe::Arc;

/// An outlined loop of a body being emitted: its function and the
/// constants its code names.
pub(in crate::fusion::emit) struct ChunkFn {
    pub(in crate::fusion::emit) id: FuncId,
    pub(in crate::fusion::emit) func: Function,
    pub(in crate::fusion::emit) consts: Vec<EmitConst>,
}

/// What a body's CLIF names (kernel bodies, thunks, wrappers, the
/// runtime helpers and constants) by ids of this table alone. Nothing
/// named here is ever defined: a record names its targets symbolically,
/// and installing it mints the module's ids.
///
/// A compile task's table extends its fork's frozen one ([`Emission`]):
/// it mints ids from the base's next, and its join renumbers them.
#[derive(Default)]
pub(in crate::fusion::emit) struct Names {
    base: Option<Arc<Names>>,
    /// The first id this table mints.
    first: u32,
    /// The next id this table mints.
    next: u32,
    /// Each function's signature and whether calls to it are colocated,
    /// by id; a link keeps only the ids a cache can hand out again.
    funcs: AHashMap<u32, (Signature, bool)>,
}

impl Names {
    fn over(base: Arc<Names>) -> Self {
        Self {
            first: base.next,
            next: base.next,
            funcs: AHashMap::new(),
            base: Some(base),
        }
    }

    fn next(&self) -> u32 {
        self.next
    }

    fn sig(&self, id: FuncId) -> &(Signature, bool) {
        let i = id.as_u32();
        match i >= self.first {
            true => self.funcs.get(&i).expect("a function is named while it lives"),
            false => self
                .base
                .as_ref()
                .expect("an id below a table's first is its base's")
                .sig(id),
        }
    }

    fn func(&mut self, sig: &Signature, colocated: bool) -> FuncId {
        let id = self.next;
        self.next += 1;
        self.funcs.insert(id, (sig.clone(), colocated));
        FuncId::from_u32(id)
    }

    /// A function the module defines: a body, a thunk or a wrapper.
    pub(in crate::fusion::emit) fn local(&mut self, sig: &Signature) -> FuncId {
        self.func(sig, true)
    }

    /// `id` as a callee of `func`, the body being built.
    pub(in crate::fusion::emit) fn import_func(
        &self,
        id: FuncId,
        func: &mut Function,
    ) -> FuncRef {
        let (sig, colocated) = self.sig(id);
        let signature = func.import_signature(sig.clone());
        let name = func.declare_imported_user_function(UserExternalName {
            namespace: 0,
            index: id.as_u32(),
        });
        func.import_function(ExtFuncData {
            name: ExternalName::user(name),
            signature,
            colocated: *colocated,
            patchable: false,
        })
    }

    /// Constant `id`'s address in `func`: an imported symbol, resolved
    /// at install to the pointer its recipe names.
    pub(in crate::fusion::emit) fn import_data(
        id: DataId,
        func: &mut Function,
    ) -> GlobalValue {
        let name = func.declare_imported_user_function(UserExternalName {
            namespace: 1,
            index: id.as_u32(),
        });
        func.create_global_value(GlobalValueData::Symbol {
            name: ExternalName::user(name),
            offset: Imm64::new(0),
            colocated: false,
            tls: false,
        })
    }
}

/// A compiled function a later caller's relocation can name: a kernel
/// body, or its spill thunk (by the body's record).
pub(super) enum Recorded {
    Body(Arc<BodyRecord>),
    Thunk(Arc<BodyRecord>),
}

impl Recorded {
    fn body(&self) -> &Arc<BodyRecord> {
        match self {
            Recorded::Body(r) | Recorded::Thunk(r) => r,
        }
    }
}

/// An [`Emission`]'s compiled kernel bodies and thunks, keyed by the
/// [`FuncId`]s that emission's [`Names`] minted. Shared with an
/// [`InFlight`] batch compiling for that emission and dropped when a
/// throwaway emission ends.
#[derive(Clone)]
pub(crate) struct Records(pub(super) Arc<Mutex<BTreeMap<FuncId, Recorded>>>);

impl Records {
    fn new() -> Self {
        Self(Arc::new(Mutex::new(BTreeMap::new())))
    }

    fn len(&self) -> usize {
        self.0.lock().len()
    }
}

/// What emission and linking share and never change: the ISA and the
/// runtime helpers' ids, declared first in every root [`Names`].
pub(crate) struct EmitShared {
    pub(super) isa: OwnedTargetIsa,
    helpers: HelperFuncIds,
    /// The helpers by their ids, for naming a relocation's target.
    helper_names: BTreeMap<FuncId, &'static str>,
    /// The table the helpers are declared in, every root's start.
    helper_table: Arc<Names>,
    /// Incremented by [`super::DropCounter`] on drop so [`super::Jit::sweep`]
    /// skips scanning live records when nothing has been evicted or dropped.
    pub(super) dropped_entries: SArc<AtomicU64>,
}

impl EmitShared {
    pub(super) fn new() -> Result<Self> {
        let isa = host_isa()?;
        let mut names = Names::default();
        let helpers = HelperFuncIds::new(isa.default_call_conv(), |_, sig| {
            Ok(names.func(sig, false))
        })?;
        let helper_names = helpers.ids.iter().map(|(n, id)| (*id, *n)).collect();
        Ok(Self {
            isa,
            helpers,
            helper_names,
            helper_table: Arc::new(names),
            dropped_entries: SArc::new(AtomicU64::new(0)),
        })
    }

    /// Name every relocation target symbolically: a helper, a recorded
    /// callee or its thunk (the callee entered in `callees`), the owner,
    /// the thunk, one of the owner's chunks, a libcall or one of the
    /// function's constants.
    pub(super) fn record_relocs(
        &self,
        relocs: &[ModuleReloc],
        owner: FuncId,
        thunk: Option<FuncId>,
        chunks: &[FuncId],
        consts: &[EmitConst],
        records: &BTreeMap<FuncId, Recorded>,
        callees: &mut Vec<Arc<BodyRecord>>,
    ) -> Result<Vec<RecordReloc>> {
        relocs
            .iter()
            .map(|r| {
                let target = match r.name {
                    ModuleRelocTarget::User { namespace: 0, index } => {
                        let fid = FuncId::from_u32(index);
                        if fid == owner {
                            RelocTarget::Owner
                        } else if Some(fid) == thunk {
                            RelocTarget::Thunk
                        } else if let Some(i) = chunks.iter().position(|c| *c == fid) {
                            RelocTarget::Chunk(i as u32)
                        } else if let Some(name) = self.helper_names.get(&fid) {
                            RelocTarget::Helper((*name).into())
                        } else if let Some(r) = records.get(&fid) {
                            let rec = r.body();
                            let i = match callees.iter().position(|c| Arc::ptr_eq(c, rec))
                            {
                                Some(i) => i as u32,
                                None => {
                                    callees.push(rec.clone());
                                    callees.len() as u32 - 1
                                }
                            };
                            match r {
                                Recorded::Body(_) => RelocTarget::Callee(i),
                                Recorded::Thunk(_) => RelocTarget::CalleeThunk(i),
                            }
                        } else {
                            bail!("a relocation to an unrecorded function")
                        }
                    }
                    ModuleRelocTarget::User { namespace: 1, index } => {
                        if index as usize >= consts.len() {
                            bail!("a relocation to an unrecorded constant");
                        }
                        RelocTarget::Const(index)
                    }
                    ModuleRelocTarget::LibCall(lc) => RelocTarget::LibCall(lc),
                    ModuleRelocTarget::User { .. }
                    | ModuleRelocTarget::KnownSymbol(_)
                    | ModuleRelocTarget::FunctionOffset(..) => {
                        bail!("an unsupported relocation target {:?}", r.name)
                    }
                };
                Ok(RecordReloc {
                    offset: r.offset,
                    kind: r.kind,
                    target,
                    addend: r.addend,
                })
            })
            .collect()
    }
}

/// A function emitted and not yet compiled.
pub(crate) struct Pending {
    pub(super) id: FuncId,
    pub(super) func: Function,
    pub(super) kernel: Arc<KernelSig>,
    pub(super) of: PendingOf,
}

pub(super) enum PendingOf {
    /// A kernel body: the constants its code names, its spill thunk and
    /// its outlined loops.
    Body {
        consts: Vec<EmitConst>,
        thunk: Option<(FuncId, Function)>,
        chunks: Vec<ChunkFn>,
    },
    /// A region's wrapper, and where its entry goes.
    Wrapper { entry: SArc<KernelEntry> },
}

struct CachedKernelEntry {
    info: LambdaCallInfo,
    abstract_ids: SmallVec<[AbstractId; 2]>,
}

/// The emission caches, layered like [`Names`]: lambda kernel bodies
/// and the lambda kernels' signatures.
#[derive(Default)]
struct Caches {
    base: Option<Arc<Caches>>,
    /// Lambda kernel bodies, one build per kernel wherever it is called
    /// from; the entry holds the `Arc` so the key's address cannot be
    /// reused by a later allocation.
    by_kernel: BTreeMap<KernelKey, CachedBody>,
    /// `func_id` and `thunk_id` for every entry in `by_kernel`, so `forget`
    /// prunes only newly-minted transient ids instead of hashing all bodies.
    cached_funcs: IntSet<u32>,
    /// The lambda kernels' signatures ([`crate::fusion::KernelCacheKey`]).
    kernels: BTreeMap<crate::fusion::KernelCacheKey, CachedKernelEntry>,
    /// Refcounted raw `LambdaId`s named by entries in `kernels` (own id or
    /// resolved callee in `BodyPrint::resolutions`), so `forget_def` filters
    /// uncached definitions in O(1) and `forget_attempt` rolls back cleanly.
    referenced: IntMap<u64, u32>,
    /// Refcounted `QopCover::Handled` handler `BindId`s in `kernels`.
    handlers: IntMap<BindId, u32>,
    /// Refcounted `QopCover::Handled` `handler_top`/`own_top` `ExprId`s in `kernels`.
    handler_tops: IntMap<ExprId, u32>,
    /// Number of entries in `kernels` keyed by `RegionLayout::Scoped(_)`.
    scoped_count: usize,
    /// Number of entries in `kernels` tracking registered `AbstractId`s.
    abstract_keys: usize,
    /// [`AbstractId::retire_epoch`] as of the last retired-abstract check (or
    /// when `abstract_keys` became non-zero), so unchanged epochs skip scanning.
    abstract_retire_epoch: u64,
}

fn bump_count<K: Eq + std::hash::Hash + nohash::IsEnabled>(
    map: &mut IntMap<K, u32>,
    k: K,
) {
    *map.entry(k).or_insert(0) += 1;
}

fn unbump_count<K: Eq + std::hash::Hash + nohash::IsEnabled>(
    map: &mut IntMap<K, u32>,
    k: K,
) {
    if let std::collections::hash_map::Entry::Occupied(mut e) = map.entry(k) {
        if *e.get() <= 1 {
            e.remove();
        } else {
            *e.get_mut() -= 1;
        }
    }
}

impl Caches {
    fn over(base: Arc<Caches>) -> Self {
        Self { base: Some(base), ..Self::default() }
    }

    fn is_empty(&self) -> bool {
        self.by_kernel.is_empty() && self.kernels.is_empty()
    }

    fn by_kernel(&self, key: &KernelKey) -> Option<&CachedBody> {
        self.by_kernel.get(key).or_else(|| self.base.as_ref()?.by_kernel(key))
    }

    fn insert_body(&mut self, key: KernelKey, body: CachedBody) {
        self.cached_funcs.insert(body.func_id.as_u32());
        self.cached_funcs.insert(body.thunk_id.as_u32());
        if let Some(old) = self.by_kernel.insert(key, body) {
            self.cached_funcs.remove(&old.func_id.as_u32());
            self.cached_funcs.remove(&old.thunk_id.as_u32());
        }
    }

    fn remove_body(&mut self, key: &KernelKey) {
        if let Some(old) = self.by_kernel.remove(key) {
            self.cached_funcs.remove(&old.func_id.as_u32());
            self.cached_funcs.remove(&old.thunk_id.as_u32());
        }
    }

    fn merge_abstract_epoch(&mut self, epoch: u64) {
        if self.abstract_keys == 0 {
            self.abstract_retire_epoch = epoch;
        } else {
            self.abstract_retire_epoch = self.abstract_retire_epoch.min(epoch);
        }
    }

    fn kernel(&self, key: &crate::fusion::KernelCacheKey) -> Option<&LambdaCallInfo> {
        self.kernels.get(key).map(|e| &e.info).or_else(|| self.base.as_ref()?.kernel(key))
    }

    // CR claude for claude: [perf/low] Every kernel cached or rolled back walks its
    // whole callee tree here and in unnote_entry to count the references in it. A call
    // that does not fuse is tried again at each level of the calls inside it, and each
    // attempt builds and forgets every kernel below, so the build is cubic in the depth
    // of a chain of calls whose last function holds state: 400 functions over `|x|
    // uniq(x)` take 2.2 s and 800 take 13.6 s (debug build), against 0.3 s where the
    // last function is pure and 0.24 s with --no-fusion. Below about 50 levels it does
    // not show. Counting only the kernel's own body would lose ids: forget can evict a
    // callee's entry (a scoped layout, a retired abstract id) while a caller's print
    // still names what it resolves, and mentions gates what is recorded dead. Refcount
    // the shared BodyPrint nodes instead, descending only where a node is first counted
    // or last released, or build the indices when forget first needs them after a
    // change. Remembering that a callee's instance cannot fuse would spare the repeated
    // attempts too. probe:
    // design/review-2026-12-26/repro/x-stack-refused-attempt-cubic.sh (x-stack-03)
    fn note_entry(
        &mut self,
        key: &crate::fusion::KernelCacheKey,
        entry: &CachedKernelEntry,
    ) {
        bump_count(&mut self.referenced, key.0.inner());
        key.2.for_each_resolution(&mut |r| bump_count(&mut self.referenced, r));
        key.2.for_each_handler(&mut |h, ht, ot| {
            bump_count(&mut self.handlers, h);
            bump_count(&mut self.handler_tops, ht);
            bump_count(&mut self.handler_tops, ot);
        });
        if matches!(key.3, RegionLayout::Scoped(_)) {
            self.scoped_count += 1;
        }
        if !entry.abstract_ids.is_empty() {
            if self.abstract_keys == 0 {
                self.abstract_retire_epoch = AbstractId::retire_epoch();
            }
            self.abstract_keys += 1;
        }
    }

    fn unnote_entry(
        &mut self,
        key: &crate::fusion::KernelCacheKey,
        entry: &CachedKernelEntry,
    ) {
        unbump_count(&mut self.referenced, key.0.inner());
        key.2.for_each_resolution(&mut |r| unbump_count(&mut self.referenced, r));
        key.2.for_each_handler(&mut |h, ht, ot| {
            unbump_count(&mut self.handlers, h);
            unbump_count(&mut self.handler_tops, ht);
            unbump_count(&mut self.handler_tops, ot);
        });
        if matches!(key.3, RegionLayout::Scoped(_)) {
            self.scoped_count = self.scoped_count.saturating_sub(1);
        }
        if !entry.abstract_ids.is_empty() {
            self.abstract_keys = self.abstract_keys.saturating_sub(1);
        }
    }

    fn insert_kernel(
        &mut self,
        key: crate::fusion::KernelCacheKey,
        entry: CachedKernelEntry,
    ) {
        if let Some(old) = self.kernels.remove(&key) {
            self.unnote_entry(&key, &old);
        }
        self.note_entry(&key, &entry);
        self.kernels.insert(key, entry);
    }

    fn remove_kernel(
        &mut self,
        key: &crate::fusion::KernelCacheKey,
    ) -> Option<CachedKernelEntry> {
        let old = self.kernels.remove(key)?;
        self.unnote_entry(key, &old);
        Some(old)
    }

    fn rebuild_indices(&mut self) {
        self.referenced.clear();
        self.handlers.clear();
        self.handler_tops.clear();
        self.scoped_count = 0;
        self.abstract_keys = 0;
        for (key, entry) in self.kernels.iter() {
            bump_count(&mut self.referenced, key.0.inner());
            key.2.for_each_resolution(&mut |r| bump_count(&mut self.referenced, r));
            key.2.for_each_handler(&mut |h, ht, ot| {
                bump_count(&mut self.handlers, h);
                bump_count(&mut self.handler_tops, ht);
                bump_count(&mut self.handler_tops, ot);
            });
            if matches!(key.3, RegionLayout::Scoped(_)) {
                self.scoped_count += 1;
            }
            if !entry.abstract_ids.is_empty() {
                self.abstract_keys += 1;
            }
        }
    }

    fn mentions(&self, raw: u64) -> bool {
        self.referenced.contains_key(&raw)
            || self.base.as_ref().is_some_and(|b| b.mentions(raw))
    }

    fn mentions_handler(&self, id: BindId) -> bool {
        self.handlers.contains_key(&id)
            || self.base.as_ref().is_some_and(|b| b.mentions_handler(id))
    }

    fn mentions_top(&self, id: ExprId) -> bool {
        self.handler_tops.contains_key(&id)
            || self.base.as_ref().is_some_and(|b| b.mentions_top(id))
    }

    fn has_tops(&self) -> bool {
        !self.handler_tops.is_empty() || self.base.as_ref().is_some_and(|b| b.has_tops())
    }

    fn collect_dead_handlers(&self, env: &Env, out: &mut IntSet<BindId>) {
        for &h in self.handlers.keys() {
            if !env.by_id.contains_key(&h) {
                out.insert(h);
            }
        }
        if let Some(base) = &self.base {
            base.collect_dead_handlers(env, out);
        }
    }

    fn has_scoped(&self) -> bool {
        self.scoped_count > 0 || self.base.as_ref().is_some_and(|b| b.has_scoped())
    }

    fn has_retired_abstract(&self) -> bool {
        let cur = AbstractId::retire_epoch();
        (self.abstract_keys > 0
            && self.abstract_retire_epoch != cur
            && self
                .kernels
                .values()
                .any(|e| e.abstract_ids.iter().any(|id| id.name().is_none())))
            || self.base.as_ref().is_some_and(|b| b.has_retired_abstract())
    }
}

/// What emission builds before a link: the names its bodies are emitted
/// against, its caches and the functions waiting to compile. A compile
/// task emits into its own ([`Self::fork`]), over a frozen copy of its
/// parent's; its join ([`Self::join`]) renumbers its functions after the
/// parent's, in join order, so the result does not depend on the
/// schedule.
pub(crate) struct Emission {
    shared: Arc<EmitShared>,
    names: Names,
    caches: Caches,
    /// Compiled records of bodies and thunks named in `names`; `None` on
    /// a forked task, which joins into its parent before linking.
    records: Option<Records>,
    /// What the regions emitted since the last link, in emission order:
    /// a body after its callees, a wrapper after its region's bodies.
    pending: Vec<Pending>,
    builder_ctx: FunctionBuilderContext,
    /// The kernel signatures cached since [`Self::attempt`], which a
    /// region that fails forgets with its bodies.
    pub(super) attempt_kernels: Vec<crate::fusion::KernelCacheKey>,
    /// All `names.funcs` ids below this watermark are cached bodies/thunks
    /// surviving from the previous `forget`; only `pruned_up_to..names.next`
    /// need transient-name cleanup.
    pruned_up_to: u32,
}

impl Emission {
    pub(crate) fn new(shared: Arc<EmitShared>) -> Self {
        let names = Names::over(shared.helper_table.clone());
        let pruned_up_to = names.next();
        let caches = Caches::default();
        Self {
            shared,
            names,
            caches,
            records: Some(Records::new()),
            pending: Vec::new(),
            builder_ctx: FunctionBuilderContext::new(),
            attempt_kernels: Vec::new(),
            pruned_up_to,
        }
    }

    /// How many regions wait for the next link.
    pub(crate) fn unlinked(&self) -> usize {
        self.pending.iter().filter(|p| matches!(p.of, PendingOf::Wrapper { .. })).count()
    }

    pub(crate) fn take_pending(&mut self) -> (Vec<Pending>, Records) {
        let records =
            self.records.as_ref().expect("only a root or local emission links").clone();
        (std::mem::take(&mut self.pending), records)
    }

    pub(crate) fn kernel(
        &self,
        key: &crate::fusion::KernelCacheKey,
    ) -> Option<LambdaCallInfo> {
        self.caches.kernel(key).cloned()
    }

    pub(crate) fn cache_kernel(
        &mut self,
        key: crate::fusion::KernelCacheKey,
        info: LambdaCallInfo,
        abstract_ids: SmallVec<[AbstractId; 2]>,
    ) {
        self.attempt_kernels.push(key.clone());
        self.caches.insert_kernel(key, CachedKernelEntry { info, abstract_ids });
    }

    /// Whether any cached kernel in this emission (or its frozen bases)
    /// belongs to or resolves the definition whose raw id is `raw`.
    pub(crate) fn mentions_def(&self, raw: u64) -> bool {
        self.caches.mentions(raw)
    }

    pub(crate) fn mentions_handler(&self, id: BindId) -> bool {
        self.caches.mentions_handler(id)
    }

    pub(crate) fn mentions_top(&self, id: ExprId) -> bool {
        self.caches.mentions_top(id)
    }

    pub(crate) fn has_tops(&self) -> bool {
        self.caches.has_tops()
    }

    pub(crate) fn collect_dead_handlers(&self, env: &Env, out: &mut IntSet<BindId>) {
        self.caches.collect_dead_handlers(env, out);
    }

    pub(crate) fn pending_is_empty(&self) -> bool {
        self.pending.is_empty()
    }

    pub(crate) fn has_transient_to_evict(&self) -> bool {
        (self.pending.is_empty() && self.caches.has_scoped())
            || self.caches.has_retired_abstract()
    }

    /// A region's attempt starts: what it caches stays only if it emits.
    pub(crate) fn attempt(&mut self) {
        debug_assert!(
            self.attempt_kernels.iter().all(|key| {
                self.caches.kernel(key).is_none_or(|info| {
                    self.caches.by_kernel(&kernel_abi::kernel_key(&info.kernel)).is_some()
                })
            }),
            "a previous attempt stranded a bodyless kernel cache entry"
        );
        self.attempt_kernels.clear()
    }

    /// The attempt failed: a kernel signature it cached has no body, and
    /// a later region reaching it would emit the body from its own
    /// instance against this one's slots.
    pub(crate) fn forget_attempt(&mut self) {
        for key in self.attempt_kernels.drain(..) {
            self.caches.remove_kernel(&key);
        }
    }

    /// A compile task's emission: this one's frozen, which both then
    /// extend. Siblings forked in a row share one frozen layer.
    pub(crate) fn fork(&mut self) -> Self {
        if !self.names.funcs.is_empty() || self.names.base.is_none() {
            let frozen = Arc::new(std::mem::take(&mut self.names));
            self.names = Names::over(frozen);
        }
        if !self.caches.is_empty() || self.caches.base.is_none() {
            let frozen = Arc::new(std::mem::take(&mut self.caches));
            self.caches = Caches::over(frozen);
        }
        let names = Names::over(self.names.base.clone().expect("frozen above"));
        let caches = Caches::over(self.caches.base.clone().expect("frozen above"));
        Self {
            shared: self.shared.clone(),
            names,
            caches,
            records: None,
            pending: Vec::new(),
            builder_ctx: FunctionBuilderContext::new(),
            attempt_kernels: Vec::new(),
            pruned_up_to: 0,
        }
    }

    /// Take back a task forked from this one: its functions are numbered
    /// after this one's, a kernel body this one already has replaces the
    /// task's, and its functions wait after this one's.
    pub(crate) fn join(&mut self, fork: Self) {
        let Self {
            shared: _,
            names,
            caches,
            records: _,
            pending,
            builder_ctx: _,
            attempt_kernels: _,
            pruned_up_to: _,
        } = fork;
        let first = names.first;
        let to = self.names.next();
        let Caches {
            base: _,
            by_kernel,
            kernels,
            abstract_keys: fork_abs_keys,
            abstract_retire_epoch: fork_abs_epoch,
            ..
        } = caches;
        // a kernel the task built that this one has: the task's calls go
        // to this one's body
        let mut same: LPooled<AHashMap<KernelKey, KernelKey>> = LPooled::take();
        for (key, entry) in kernels {
            match self.caches.kernel(&key) {
                Some(have) => {
                    let (k, h) = (
                        kernel_abi::kernel_key(&entry.info.kernel),
                        kernel_abi::kernel_key(&have.kernel),
                    );
                    if k != h {
                        same.insert(k, h);
                    }
                }
                None => {
                    self.caches.insert_kernel(key, entry);
                }
            }
        }
        if fork_abs_keys > 0 && self.caches.abstract_keys > 0 {
            self.caches.merge_abstract_epoch(fork_abs_epoch);
        }
        let mut moved: LPooled<AHashMap<u32, FuncId>> = LPooled::take();
        let mut kept: LPooled<Vec<(KernelKey, CachedBody)>> = LPooled::take();
        for (key, cached) in by_kernel {
            let key = same.get(&key).copied().unwrap_or(key);
            match self.caches.by_kernel(&key) {
                // the task's callers sized their blocks by its body's layout
                Some(have) if same_layout(&have.site_layout, &cached.site_layout) => {
                    moved.insert(cached.func_id.as_u32(), have.func_id);
                    moved.insert(cached.thunk_id.as_u32(), have.thunk_id);
                }
                // the key failed to decide the body: the task's callers keep
                // theirs, renumbered, and the cache keeps this one's
                Some(_) => debug_assert!(false, "one kernel cache key, two body layouts"),
                None => kept.push((key, cached)),
            }
        }
        let renumber = |id: FuncId| -> FuncId {
            let i = id.as_u32();
            if i < first {
                id
            } else if let Some(have) = moved.get(&i) {
                *have
            } else {
                FuncId::from_u32(i - first + to)
            }
        };
        for (key, mut cached) in kept.drain(..) {
            cached.func_id = renumber(cached.func_id);
            cached.thunk_id = renumber(cached.thunk_id);
            self.caches.insert_body(key, cached);
        }
        self.names
            .funcs
            .extend(names.funcs.into_iter().map(|(i, f)| (i - first + to, f)));
        self.names.next = to + (names.next - first);
        for mut p in pending {
            if moved.contains_key(&p.id.as_u32()) {
                continue;
            }
            p.id = renumber(p.id);
            renumber_function(&mut p.func, &renumber);
            if let PendingOf::Body { thunk, chunks, .. } = &mut p.of {
                if let Some((tid, t)) = thunk {
                    *tid = renumber(*tid);
                    renumber_function(t, &renumber);
                }
                for c in chunks.iter_mut() {
                    c.id = renumber(c.id);
                    renumber_function(&mut c.func, &renumber);
                }
            }
            self.pending.push(p);
        }
    }

    /// Fold back every frozen layer no fork holds any more.
    pub(crate) fn thaw(&mut self) {
        while let Some(base) = self.names.base.take() {
            match Arc::try_unwrap(base) {
                Ok(mut base) => {
                    base.funcs.extend(self.names.funcs.drain());
                    base.next = self.names.next;
                    self.names = base;
                }
                Err(base) => {
                    self.names.base = Some(base);
                    break;
                }
            }
        }
        while let Some(base) = self.caches.base.take() {
            match Arc::try_unwrap(base) {
                Ok(mut base) => {
                    let child_abs_keys = self.caches.abstract_keys;
                    let child_abs_epoch = self.caches.abstract_retire_epoch;
                    base.by_kernel.append(&mut self.caches.by_kernel);
                    base.cached_funcs.extend(self.caches.cached_funcs.drain());
                    let kernels = std::mem::take(&mut self.caches.kernels);
                    for (k, v) in kernels {
                        base.insert_kernel(k, v);
                    }
                    if child_abs_keys > 0 {
                        base.merge_abstract_epoch(child_abs_epoch);
                    }
                    self.caches = base;
                }
                Err(base) => {
                    self.caches.base = Some(base);
                    break;
                }
            }
        }
    }

    /// The cached bodies, kernel signatures, records and names held.
    pub(crate) fn retained(&self) -> usize {
        let Caches { by_kernel, kernels, .. } = &self.caches;
        let records = self.records.as_ref().map_or(0, Records::len);
        by_kernel.len() + kernels.len() + self.names.funcs.len() + records
    }

    /// Forget the kernels of the definitions in `dead`, kernels whose
    /// resolutions name one, their bodies and their records. A cached body
    /// that calls one keeps its code in its record tree. Returns whether any
    /// cached kernel was evicted.
    pub(crate) fn forget(
        &mut self,
        dead: &IntSet<u64>,
        dead_handlers: &IntSet<BindId>,
        dead_tops: &IntSet<ExprId>,
        evict_scoped: bool,
    ) -> bool {
        let cur_abstract_epoch = AbstractId::retire_epoch();
        let layered = self.caches.base.is_some()
            || self
                .names
                .base
                .as_ref()
                .is_some_and(|b| !Arc::ptr_eq(b, &self.shared.helper_table));
        if !layered
            && dead.is_empty()
            && dead_handlers.is_empty()
            && dead_tops.is_empty()
            && !(evict_scoped && self.caches.scoped_count > 0)
            && !(self.caches.abstract_keys > 0
                && self.caches.abstract_retire_epoch != cur_abstract_epoch)
            && self.pruned_up_to == self.names.next
        {
            return false;
        }
        self.thaw();
        debug_assert!(
            self.caches.base.is_none(),
            "forgetting while a fork holds a layer"
        );
        let caches = &mut self.caches;
        let check_scoped = evict_scoped && caches.scoped_count > 0;
        let check_abstract = caches.abstract_keys > 0
            && caches.abstract_retire_epoch != cur_abstract_epoch;
        let check_handlers = !dead_handlers.is_empty() || !dead_tops.is_empty();
        let mut evicted = false;
        if !dead.is_empty() || check_handlers || check_scoped || check_abstract {
            let mut kernels: LPooled<AHashSet<KernelKey>> = LPooled::take();
            caches.kernels.retain(|(id, _, print, layout), entry| {
                let gone = (!dead.is_empty()
                    && (dead.contains(&id.inner())
                        || print.any_resolution(&mut |r| dead.contains(&r))))
                    || (check_scoped && matches!(layout, RegionLayout::Scoped(_)))
                    || (check_abstract
                        && entry.abstract_ids.iter().any(|aid| aid.name().is_none()))
                    || (check_handlers
                        && print.any_handler(&mut |h, ht, ot| {
                            dead_handlers.contains(&h)
                                || dead_tops.contains(&ht)
                                || dead_tops.contains(&ot)
                        }));
                if gone {
                    evicted = true;
                    kernels.insert(kernel_abi::kernel_key(&entry.info.kernel));
                }
                !gone
            });
            if check_abstract {
                caches.abstract_retire_epoch = cur_abstract_epoch;
            }
            if evicted {
                for entry in caches.kernels.values() {
                    kernels.remove(&kernel_abi::kernel_key(&entry.info.kernel));
                }
                let mut records = self.records.as_ref().map(|r| r.0.lock());
                let cached_funcs = &mut caches.cached_funcs;
                let names_funcs = &mut self.names.funcs;
                caches.by_kernel.retain(|key, body| {
                    let gone = kernels.contains(key);
                    if gone {
                        cached_funcs.remove(&body.func_id.as_u32());
                        cached_funcs.remove(&body.thunk_id.as_u32());
                        names_funcs.remove(&body.func_id.as_u32());
                        names_funcs.remove(&body.thunk_id.as_u32());
                        if let Some(records) = records.as_mut() {
                            records.remove(&body.func_id);
                            records.remove(&body.thunk_id);
                        }
                    }
                    !gone
                });
                caches.rebuild_indices();
            }
        }
        // only a cached body or its thunk is named after its link
        let pruned_up_to = self.pruned_up_to;
        let next = self.names.next;
        if pruned_up_to < next {
            for id in pruned_up_to..next {
                if !self.caches.cached_funcs.contains(&id) {
                    self.names.funcs.remove(&id);
                }
            }
            self.pruned_up_to = next;
        }
        debug_assert_eq!(self.names.funcs.len(), self.caches.cached_funcs.len());
        evicted
    }

    /// Build the function `id` with `sig` through `emit`. A failed build
    /// leaves the builder mid-function, so it starts over.
    fn build(
        &mut self,
        id: FuncId,
        sig: Signature,
        emit: impl FnOnce(&mut Names, &HelperFuncIds, &mut FunctionBuilder) -> Result<()>,
    ) -> Result<Function> {
        let mut func =
            Function::with_name_signature(UserFuncName::user(0, id.as_u32()), sig);
        let frontend = self.shared.isa.frontend_config();
        let mut b = FunctionBuilder::new(&mut func, &mut self.builder_ctx);
        match emit(&mut self.names, &self.shared.helpers, &mut b) {
            Ok(()) => {
                b.finalize(frontend);
                Ok(func)
            }
            Err(e) => {
                drop(b);
                self.builder_ctx = FunctionBuilderContext::new();
                Err(e)
            }
        }
    }
}

/// Point `func`'s name and the functions it calls through `renumber`.
fn renumber_function(func: &mut Function, renumber: &impl Fn(FuncId) -> FuncId) {
    if let UserFuncName::User(n) = &func.name
        && n.namespace == 0
    {
        let id = renumber(FuncId::from_u32(n.index));
        func.name = UserFuncName::user(0, id.as_u32());
    }
    let names: SmallVec<[(UserExternalNameRef, UserExternalName); 16]> =
        func.params.user_named_funcs().iter().map(|(r, n)| (r, n.clone())).collect();
    for (r, n) in names {
        if n.namespace == 0 {
            let index = renumber(FuncId::from_u32(n.index)).as_u32();
            func.params.reset_user_func_name(r, UserExternalName { namespace: 0, index });
        }
    }
}

/// Whether two bodies' site layouts size their callers' blocks alike.
fn same_layout(a: &Option<SiteLayout>, b: &Option<SiteLayout>) -> bool {
    match (a, b) {
        (Some(a), Some(b)) => {
            a.words == b.words
                && a.anchors.len() == b.anchors.len()
                && a.self_blocks.len() == b.self_blocks.len()
                && a.anchors.iter().zip(b.anchors.iter()).all(|(x, y)| {
                    x.rel == y.rel
                        && x.own_levels == y.own_levels
                        && x.stamp == y.stamp
                        && x.leaf.is_some() == y.leaf.is_some()
                })
                && a.self_blocks.iter().zip(b.self_blocks.iter()).all(|(x, y)| {
                    x.rel == y.rel
                        && x.stamp == y.stamp
                        && x.layout.words == y.layout.words
                        && x.layout.slots.len() == y.layout.slots.len()
                })
        }
        (None, None) => true,
        _ => false,
    }
}

/// A kernel a region declares: its body's id and signature, and its
/// spill thunk's (a lambda kernel's; the region's parent has none).
#[derive(Clone)]
struct Declared {
    func: FuncId,
    thunk: Option<FuncId>,
    sig: Signature,
    /// The longest chain of distinct kernels it calls, itself included.
    height: u32,
}

/// A call into another kernel checks the stack where the caller's and
/// the callee's heights fall in different blocks of this many: a chain of
/// distinct kernels descends in height, so it checks at least once every
/// this many frames, and a call that cannot start a deep chain pays
/// nothing. A self-call always checks.
// CR claude for claude: [bug/medium] This bounds how many frames run between two stack
// checks, not how big they are. `check_frame` allows each function `MAX_FRAME`, a
// quarter of the red zone, in explicit slots alone, and an outlined loop's chunk is a
// second function of its kernel with a limit of its own. So a few unchecked calls can
// take more than the last check left free, and the process aborts with a stack overflow
// where the node-walk gives the value. Five to seven functions of about 230 KiB of
// argument slots each, called from the base of a deep recursion, do it; so do two whose
// loop chunks are that big as well. Bound the bytes instead: keep in `Declared` the
// stack a kernel may use before the next check (its own slots, plus its largest
// chunk's, plus the most any callee it calls unchecked may use), and check a call whose
// callee's figure passes a quarter of the red zone. Keep the frame count too, for the
// spills the slots do not show. probes:
// design/review-2026-12-26/repro/f-jit-unchecked-calls-overflow.py,
// design/review-2026-12-26/repro/f-jit-unchecked-calls-chunk-frames.py (f-jit-01)
const CHECK_EVERY: u32 = 8;

struct CachedBody {
    /// The body's id in [`Names`].
    func_id: FuncId,
    /// The body's spill thunk's id.
    thunk_id: FuncId,
    /// [`Declared::height`].
    height: u32,
    signature: Signature,
    /// Filled when the body is emitted. `None` at a caller's emission
    /// is a self-call, which roots a per-activation block tree.
    site_layout: Option<SiteLayout>,
    /// Holds the Arc so its pointer cannot be reused by a later allocation.
    _kernel: Arc<KernelSig>,
}

/// Why [`compile_kernel_with_callees_direct`] refused a region: either a
/// callee failed (leaving no fresh callees cached) or all fresh callees
/// emitted cleanly and stayed cached while the parent itself failed.
pub(crate) enum RegionError {
    Callee(anyhow::Error),
    Parent(anyhow::Error),
}

/// Emit `kernel` and its callees by walking their Nodes' `emit_clif`,
/// for the next link to compile. The parent emits from `root`; each
/// callee emits from its `callee_bodies` entry with its own lambda and
/// builtin sites. A callee without a recorded body fails the whole
/// region.
pub(crate) fn compile_kernel_with_callees_direct(
    em: &mut Emission,
    kernel: &Arc<KernelSig>,
    parent_region_captures: &[RegionCapture],
    parent_let_slots: &nohash::IntMap<BindId, u32>,
    capture_slots: usize,
    callees: &[(KernelKey, Arc<KernelSig>)],
    root: &Node,
    apply_sites: &nohash::IntMap<ExprId, BuiltinCallSiteInfo>,
    lambda_sites: &LambdaSites,
    callee_bodies: &BTreeMap<KernelKey, CalleeBody<'_>>,
    loops: &Loops<'_>,
    type_env: &Env,
) -> std::result::Result<WrappedKernel, RegionError> {
    let loops: ErasedLoops = loops.iter().map(|(id, g)| (*id, *g as &dyn Any)).collect();
    let parent = NodeBodyEmitter { root, return_type: &kernel.return_type };
    let parent = BodySource {
        spec: BodySpec {
            builtin_apply_sites: apply_sites,
            lambda_call_sites: lambda_sites,
            type_env,
            role: BodyRole::Parent,
            params: &[],
            destructured_formals: &[],
            loops: &loops,
            region_captures: parent_region_captures,
            parent_let_slots: (!parent_let_slots.is_empty()).then_some(parent_let_slots),
        },
        hook: &parent,
    };
    let callee_emitters: LPooled<Vec<(KernelKey, NodeBodyEmitter, BodySpec)>> = callees
        .iter()
        .filter_map(|(key, k)| {
            let cb = callee_bodies.get(key)?;
            Some((
                *key,
                NodeBodyEmitter { root: cb.body, return_type: &k.return_type },
                BodySpec {
                    builtin_apply_sites: &cb.apply_sites,
                    lambda_call_sites: &cb.sites,
                    type_env,
                    role: BodyRole::Callee(cb.self_call.as_ref()),
                    params: &cb.params,
                    destructured_formals: &cb.destructured_formals,
                    loops: &loops,
                    region_captures: &cb.region_captures,
                    parent_let_slots: None,
                },
            ))
        })
        .collect();
    let emitters: LPooled<AHashMap<KernelKey, BodySource>> = callee_emitters
        .iter()
        .map(|(key, em, spec)| (*key, BodySource { spec: *spec, hook: em }))
        .collect();
    let meets_abstract = crate::fusion::lowering::meets_abstract(root, type_env);
    compile_region(em, kernel, &parent, callees, &emitters, meets_abstract, capture_slots)
}

fn compile_region(
    em: &mut Emission,
    kernel: &Arc<KernelSig>,
    parent: &BodySource,
    callees: &[(KernelKey, Arc<KernelSig>)],
    emitters: &AHashMap<KernelKey, BodySource>,
    meets_abstract: bool,
    capture_slots: usize,
) -> std::result::Result<WrappedKernel, RegionError> {
    let mut build_profile = profile::phase(Phase::JitBuild);
    let mut fresh: SmallVec<[(KernelKey, Arc<KernelSig>); 8]> = SmallVec::new();
    let mark = em.pending.len();
    let mut callees_done = None;
    let r = compile_region_inner(
        em,
        kernel,
        parent,
        callees,
        emitters,
        meets_abstract,
        capture_slots,
        &mut fresh,
        &mut callees_done,
    );
    match r {
        Ok(w) => Ok(w),
        Err(e) => {
            profile::failed(&mut build_profile);
            match callees_done {
                Some(callee_mark) => {
                    // Every fresh callee emitted cleanly; drop only any
                    // partial parent emission so retries reuse the callees.
                    em.pending.truncate(callee_mark);
                    Err(RegionError::Parent(e))
                }
                // CR claude for claude: [perf/medium] One callee that fails throws away
                // every fresh callee of the attempt, including those whose bodies were
                // already emitted cleanly, and `forget_attempt` then drops their
                // signatures. The gate tries each enclosed call next and emits the same
                // helpers again, so above an impure leaf the bodies emitted grow with
                // the square of the call depth: 16 nested functions with 8 pure helpers
                // each emit 2336 bodies for 144 functions, and 145 when the leaf is
                // pure. Callees are emitted callees-first, so everything a clean one
                // calls is clean: truncate `pending` to the last clean callee and drop
                // only the failing callee and those not yet emitted, as the parent's
                // failure already does. probe:
                // design/review-2026-12-26/repro/f-gate-failed-callee-discards-clean-ones.py
                // (f-gate-02)
                None => {
                    // A fresh entry of a failed callee would hand out an id
                    // that no record answers.
                    em.pending.truncate(mark);
                    for (key, _) in fresh.iter() {
                        em.caches.remove_body(key);
                    }
                    Err(RegionError::Callee(e))
                }
            }
        }
    }
}

/// `fresh` collects the cache entries the region declares, in
/// declaration order. `callees_done` is set to `em.pending.len()` once
/// every fresh callee body has been emitted and cached.
fn compile_region_inner(
    em: &mut Emission,
    kernel: &Arc<KernelSig>,
    parent: &BodySource,
    callees: &[(KernelKey, Arc<KernelSig>)],
    emitters: &AHashMap<KernelKey, BodySource>,
    meets_abstract: bool,
    capture_slots: usize,
    fresh: &mut SmallVec<[(KernelKey, Arc<KernelSig>); 8]>,
    callees_done: &mut Option<usize>,
) -> Result<WrappedKernel> {
    // Phase 1: declare every kernel in the closure. A callee body is
    // cached by its kernel; the parent is fresh per attempt and never
    // cached.
    let mut funcids: LPooled<Vec<(KernelKey, Declared)>> = LPooled::take();
    let mut callee_layouts: LPooled<AHashMap<KernelKey, SiteLayout>> = LPooled::take();
    let parent_key = kernel_abi::kernel_key(kernel);
    let parent_sig = parent_signature(&*em.shared.isa, kernel)?;
    let parent_fid = em.names.local(&parent_sig);
    funcids.push((
        parent_key,
        Declared { func: parent_fid, thunk: None, sig: parent_sig, height: 0 },
    ));
    for (key, k) in callees {
        let key = *key;
        let entry = match em.caches.by_kernel(&key) {
            Some(e) => {
                if let Some(l) = e.site_layout.as_ref() {
                    callee_layouts.insert(key, l.clone());
                }
                Declared {
                    func: e.func_id,
                    thunk: Some(e.thunk_id),
                    sig: e.signature.clone(),
                    height: e.height,
                }
            }
            None => {
                let sig = kernel_signature(&*em.shared.isa, k)?;
                let func = em.names.local(&sig);
                let thunk = em.names.local(&trampoline_signature(&*em.shared.isa));
                em.caches.insert_body(
                    key,
                    CachedBody {
                        func_id: func,
                        thunk_id: thunk,
                        height: 0,
                        signature: sig.clone(),
                        _kernel: k.clone(),
                        site_layout: None,
                    },
                );
                fresh.push((key, k.clone()));
                Declared { func, thunk: Some(thunk), sig, height: 0 }
            }
        };
        funcids.push((key, entry));
    }
    // Phase 2: emit the fresh callee bodies in topological order over
    // the static call edges, callees first, so a caller can read its
    // callees' `SiteLayout`s (the only one missing at emission is a
    // self-call's), then the parent.
    let order = def_order(fresh, emitters);
    // the fresh bodies' heights, callees first, then the parent's
    let height_of = |funcids: &[(KernelKey, Declared)],
                     body: &BodySource,
                     own: KernelKey| {
        1 + body
            .spec
            .lambda_call_sites
            .values()
            .map(|info| kernel_abi::kernel_key(&info.kernel))
            .filter(|k| *k != own)
            .filter_map(|k| funcids.iter().find(|(p, _)| *p == k).map(|(_, d)| d.height))
            .max()
            .unwrap_or(0)
    };
    for (key, _) in order.iter() {
        let Some(body) = emitters.get(key) else { continue };
        let h = height_of(&funcids, body, *key);
        if let Some((_, d)) = funcids.iter_mut().find(|(p, _)| p == key) {
            d.height = h;
        }
        if let Some(cached) = em.caches.by_kernel.get_mut(key) {
            cached.height = h;
        }
    }
    let h = height_of(&funcids, parent, parent_key);
    if let Some((_, d)) = funcids.iter_mut().find(|(p, _)| *p == parent_key) {
        d.height = h;
    }
    for (key, k) in order.iter() {
        let body = emitters.get(key).ok_or_else(|| {
            anyhow!(
                "no body emitter recorded for kernel `{}` — discovery must record \
                 every callee body",
                k.fn_name
            )
        })?;
        let (emitted, pending) =
            emit_kernel_body(em, k, &funcids, body, &callee_layouts)?;
        em.pending.push(pending);
        callee_layouts.insert(*key, emitted.site_layout.clone());
        if let Some(cached) = em.caches.by_kernel.get_mut(key) {
            cached.site_layout = Some(emitted.site_layout);
        }
    }
    *callees_done = Some(em.pending.len());
    let (emitted, pending) =
        emit_kernel_body(em, kernel, &funcids, parent, &callee_layouts)?;
    em.pending.push(pending);
    debug_assert_eq!(
        emitted.site_layout.words, 0,
        "a region parent claims no site words"
    );
    // Phase 3: the parent's wrapper.
    let (wrapper_id, func) = emit_wrapper(em, kernel, parent_fid)?;
    let entry = KernelEntry::new(&em.shared.dropped_entries);
    em.pending.push(Pending {
        id: wrapper_id,
        func,
        kernel: kernel.clone(),
        of: PendingOf::Wrapper { entry: entry.clone() },
    });
    Ok(WrappedKernel {
        entry,
        state_words: emitted.state_words,
        capture_slots,
        slot_table_words: emitted.slot_table_words,
        state_self_blocks: emitted.state_self_blocks,
        meets_abstract,
    })
}

/// The fresh callees in definition order: a depth-first postorder over
/// the static call edges between them, rooted in declaration order.
fn def_order(
    fresh: &[(KernelKey, Arc<KernelSig>)],
    emitters: &AHashMap<KernelKey, BodySource>,
) -> LPooled<Vec<(KernelKey, Arc<KernelSig>)>> {
    let pos = |k: KernelKey| fresh.iter().position(|(c, _)| *c == k);
    let edges_of = |k: KernelKey| -> SmallVec<[usize; 8]> {
        let mut out: SmallVec<[usize; 8]> = emitters
            .get(&k)
            .map(|e| {
                e.spec
                    .lambda_call_sites
                    .values()
                    .map(|info| kernel_abi::kernel_key(&info.kernel))
                    .filter(|q| *q != k)
                    .filter_map(pos)
                    .collect()
            })
            .unwrap_or_default();
        out.sort_unstable();
        out.dedup();
        out
    };
    let mut done: LPooled<AHashSet<usize>> = LPooled::take();
    let mut order: LPooled<Vec<(KernelKey, Arc<KernelSig>)>> = LPooled::take();
    let mut stack: LPooled<Vec<(usize, SmallVec<[usize; 8]>, usize)>> = LPooled::take();
    for root in 0..fresh.len() {
        if !done.insert(root) {
            continue;
        }
        stack.push((root, edges_of(fresh[root].0), 0));
        while let Some((i, es, next)) = stack.pop() {
            match es.get(next).copied() {
                Some(q) => {
                    stack.push((i, es, next + 1));
                    if done.insert(q) {
                        stack.push((q, edges_of(fresh[q].0), 0));
                    }
                }
                None => order.push(fresh[i].clone()),
            }
        }
    }
    order
}

/// Emit `kernel`'s body, named by its pre-declared id, for the next
/// link. `funcids` must hold the kernel itself and every callee its
/// lambda call sites reference.
fn emit_kernel_body(
    em: &mut Emission,
    kernel: &Arc<KernelSig>,
    funcids: &[(KernelKey, Declared)],
    body_emitter: &BodySource,
    callee_layouts: &AHashMap<KernelKey, SiteLayout>,
) -> Result<(EmittedBody, Pending)> {
    let mut clif_profile = profile::phase(Phase::Clif);
    let self_key = kernel_abi::kernel_key(kernel);
    let Declared { func: func_id, thunk: thunk_id, sig, height } =
        funcids.iter().find(|(p, _)| *p == self_key).map(|(_, e)| e.clone()).ok_or_else(
            || {
                anyhow!(
                    "emit_kernel_body: missing FuncId for kernel `{}` (phase-1 declare \
                     must have populated `funcids` first)",
                    kernel.fn_name
                )
            },
        )?;
    // The set of callees is the body's lambda sites plus its self-call,
    // keyed by kernel identity.
    let mut callee_keys: LPooled<AHashSet<KernelKey>> = body_emitter
        .spec
        .lambda_call_sites
        .values()
        .map(|info| kernel_abi::kernel_key(&info.kernel))
        .filter(|key| *key != self_key)
        .collect();
    if let Some((_, info)) = body_emitter.spec.self_call() {
        callee_keys.insert(kernel_abi::kernel_key(&info.kernel));
    }
    let consts: RefCell<Vec<EmitConst>> = RefCell::new(Vec::new());
    let chunks: RefCell<Vec<ChunkFn>> = RefCell::new(Vec::new());
    let child_roots = std::cell::OnceCell::new();
    let mut emitted = None;
    let frontend = em.shared.isa.frontend_config();
    let func = em.build(func_id, sig.clone(), |names, helpers, b| {
        // Import in `funcids` order so the funcref numbering is deterministic.
        let mut callee_refs: BTreeMap<KernelKey, KernelFns<FuncRef>> = BTreeMap::new();
        let mut callee_ids: BTreeMap<KernelKey, KernelFns<FuncId>> = BTreeMap::new();
        for (key, d) in funcids {
            if let (true, Some(thunk)) = (callee_keys.contains(key), d.thunk) {
                let checked =
                    *key == self_key || height / CHECK_EVERY != d.height / CHECK_EVERY;
                let ids = KernelFns { body: d.func, thunk, checked };
                let body = names.import_func(ids.body, b.func);
                let thunk = names.import_func(ids.thunk, b.func);
                callee_refs.insert(*key, KernelFns { body, thunk, checked });
                callee_ids.insert(*key, ids);
            }
        }
        if callee_refs.len() != callee_keys.len() {
            bail!(
                "emit_kernel_body: kernel `{}` calls a kernel with no entry in funcids",
                kernel.fn_name
            );
        }
        let self_call = body_emitter
            .spec
            .self_call()
            .map(|(bind, info)| OwnCall { bind: *bind, info });
        let names = RefCell::new(names);
        emitted = Some(compile_into_function(
            b,
            kernel,
            Callees { refs: &callee_refs, ids: &callee_ids, self_call },
            helpers,
            &consts,
            &chunks,
            &child_roots,
            &names,
            body_emitter,
            callee_layouts,
            frontend,
        )?);
        Ok(())
    });
    let func = match func {
        Ok(func) => func,
        Err(e) => {
            profile::failed(&mut clif_profile);
            return Err(e);
        }
    };
    let emitted: EmittedBody = emitted.expect("emitted on success");
    let chunks = chunks.into_inner();
    let thunk = match thunk_id {
        None => None,
        Some(tid) => Some((tid, emit_trampoline(em, tid, func_id, &sig, false)?)),
    };
    if crate::dbgenv::graphix_dbg_kernels() {
        eprintln!(
            "KERNEL DEFINED {}: state_words={} site_words={} self_blocks={}",
            kernel.fn_name,
            emitted.state_words,
            emitted.site_layout.words,
            emitted.site_layout.self_blocks.len()
        );
    }
    let pending = Pending {
        id: func_id,
        func,
        kernel: kernel.clone(),
        of: PendingOf::Body { consts: consts.into_inner(), thunk, chunks },
    };
    Ok((emitted, pending))
}

/// Emit the `(args, out)` trampoline `id` into `target`: load each of
/// `target_sig`'s params from `args` at an 8-byte stride (the wire
/// layout of [`KernelSig::abi_params`]), call it, and store its two
/// result words to `out`. A wrapper also bumps the harness's invocation
/// counter in debug builds.
fn emit_trampoline(
    em: &mut Emission,
    id: FuncId,
    target: FuncId,
    target_sig: &Signature,
    #[cfg_attr(not(debug_assertions), expect(unused_variables))] wrapper: bool,
) -> Result<Function> {
    let sig = trampoline_signature(&*em.shared.isa);
    let func = em.build(id, sig, |names, helpers, b| {
        let target_ref = names.import_func(target, b.func);
        #[cfg(debug_assertions)]
        let record_ref = match wrapper {
            true => {
                let fid = helpers
                    .ids
                    .get("graphix_record_jit_invocation")
                    .copied()
                    .ok_or_else(|| {
                        anyhow!("missing graphix_record_jit_invocation FuncId")
                    })?;
                Some(names.import_func(fid, b.func))
            }
            false => None,
        };
        #[cfg(not(debug_assertions))]
        let _ = helpers;
        let entry = b.create_block();
        b.append_block_params_for_function_params(entry);
        b.switch_to_block(entry);
        b.seal_block(entry);
        // The test harness's `jit` mode reads this counter to verify the
        // JIT ran.
        #[cfg(debug_assertions)]
        if let Some(r) = record_ref {
            b.ins().call(r, &[]);
        }
        let args = b.block_params(entry)[0];
        let out = b.block_params(entry)[1];
        // A narrow scalar payload loads from its slot's low bytes: the
        // packer writes the extended word, and graphix builds only for
        // little-endian hosts.
        let vals: SmallVec<[ClifValue; 16]> = target_sig
            .params
            .iter()
            .enumerate()
            .map(|(i, p)| {
                b.ins().load(p.value_type, MemFlagsData::trusted(), args, (8 * i) as i32)
            })
            .collect();
        let call = b.ins().call(target_ref, &vals);
        let results: SmallVec<[ClifValue; 2]> =
            b.inst_results(call).iter().copied().collect();
        for (i, r) in results.iter().enumerate() {
            b.ins().store(MemFlagsData::trusted(), *r, out, (8 * i) as i32);
        }
        b.ins().return_(&[]);
        Ok(())
    })?;
    Ok(func)
}

/// The region's `(args, out)` wrapper around its parent body
/// `typed_func_id`.
fn emit_wrapper(
    em: &mut Emission,
    kernel: &Arc<KernelSig>,
    typed_func_id: FuncId,
) -> Result<(FuncId, Function)> {
    let wrapper_id = em.names.local(&trampoline_signature(&*em.shared.isa));
    let kernel_sig = parent_signature(&*em.shared.isa, kernel)?;
    let func = emit_trampoline(em, wrapper_id, typed_func_id, &kernel_sig, true)
        .context("wrapper")?;
    Ok((wrapper_id, func))
}
