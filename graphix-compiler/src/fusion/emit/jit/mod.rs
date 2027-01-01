//! The per-context JIT pipeline: an [`Emission`] emits a region's
//! bodies against its own id table ([`Names`]) and caches them
//! ([`Caches`]); at a link [`Jit`] compiles each to a [`BodyRecord`] and
//! installs the region's wrapper record into the current module
//! [`Generation`], cold and warm alike; [`WrappedKernel`] and the
//! wrapper-seam value packing ([`pack_value_to_u64`]).

mod emission;
mod generation;
#[cfg(test)]
mod test;

pub(super) use self::emission::{ChunkFn, Names};
pub(crate) use self::emission::{
    Emission, EmitShared, Pending, Records, RegionError,
    compile_kernel_with_callees_direct,
};
pub(super) use self::generation::chunk_signature;
#[cfg(test)]
pub(super) use self::generation::host_isa;
pub use self::generation::{build_fingerprint, isa_description};

use self::{
    emission::{PendingOf, Recorded},
    generation::{
        ARENA_SIZE, CodeOwner, Compiled, Generation, RELOCATE_EVERY, STACK, arena_sizes,
        backend_all, take_functions,
    },
};
use super::{
    arena::ArenaExhausted,
    record::{BodyRecord, KernelConst, RecordKind, record_decode, record_encode},
};
use crate::{
    fusion::{
        FusionCtx,
        kernel_abi::{self, KernelSig, PrimType},
    },
    image::ImageBuf,
    profile::{self, Phase},
};
use anyhow::{Result, anyhow, bail};
use compact_str::format_compact;
use cranelift_module::FuncId;
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::{Typ, Value};
use nohash::IntSet;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    collections::BTreeMap,
    ops::Deref,
    ptr,
    sync::{
        Arc as SArc, OnceLock, Weak,
        atomic::{AtomicPtr, AtomicU64, AtomicUsize, Ordering},
    },
};
use triomphe::Arc;

/// A kernel behind the uniform [`WrapperFn`] convention: `args` points
/// at the context words then a `(disc, payload)` pair per parameter,
/// `out` receives the result's `(disc, payload)` pair.
/// [`pack_value_to_u64`] does the Rust-side packing. The layout is known
/// when the region is emitted, the entry once its pass links.
#[derive(Clone)]
pub struct WrappedKernel {
    entry: SArc<KernelEntry>,
    /// Per-instance state words the root body claimed. The runtime
    /// `FusedKernel` passes a zeroed buffer of this size in wire slot 1.
    pub(crate) state_words: usize,
    /// The root body's per-slot state-table anchors: each word holds a
    /// `Box<Vec<u64>>` chain owned by `graphix_slot_state_table` and
    /// freed by `FusedKernel`'s `Drop`.
    pub(crate) slot_table_words: Vec<kernel_abi::SiteAnchor>,
    /// Per-activation block-tree roots living in the parent's state
    /// buffer; `FusedKernel` frees and resets them.
    pub(crate) state_self_blocks: Vec<kernel_abi::SelfBlock>,
    /// The kernel can meet a value of an abstract type (or `Any`), whose
    /// core-trait impls a run reaches through the value-hook loan.
    pub(crate) meets_abstract: bool,
    /// Extra `(disc, payload)` slots past `kernel.params.len()` reserved in
    /// the region capture array for parent-body `let` bindings read by callees.
    pub(crate) capture_slots: usize,
}

/// Upper bound on decoded region parent-let capture slots.
const MAX_CAPTURE_SLOTS: usize = 1 << 16;
/// Upper bound on slot-chain directory nesting depth.
const MAX_OWN_LEVELS: u32 = 64;

fn validate_site_leaf(
    leaf: &kernel_abi::SiteLeaf,
    seen_leaves: &mut IntSet<usize>,
    seen_layouts: &mut IntSet<usize>,
) -> Result<()> {
    if !seen_leaves.insert(leaf as *const kernel_abi::SiteLeaf as usize) {
        return Ok(());
    }
    if leaf.stride == 0 || (leaf.stride as usize) > kernel_abi::MAX_STATE_WORDS {
        bail!(
            "site leaf stride {} must be in 1..={}",
            leaf.stride,
            kernel_abi::MAX_STATE_WORDS
        );
    }
    if let Some(at) = leaf.key
        && (at as u64).checked_add(3).is_none_or(|end| end > leaf.stride as u64)
    {
        bail!("site leaf key offset {at} exceeds stride {}", leaf.stride);
    }
    crate::stack::ensure_sufficient(|| {
        for a in leaf.anchors.iter() {
            if a.rel >= leaf.stride {
                bail!("site leaf anchor rel {} exceeds stride {}", a.rel, leaf.stride);
            }
            if let Some(s) = a.stamp
                && s >= leaf.stride
            {
                bail!("site leaf anchor stamp {s} exceeds stride {}", leaf.stride);
            }
            if a.own_levels > MAX_OWN_LEVELS {
                bail!("site leaf anchor depth {} exceeds {MAX_OWN_LEVELS}", a.own_levels);
            }
            if let Some(sub) = &a.leaf {
                validate_site_leaf(sub, seen_leaves, seen_layouts)?;
            }
        }
        for b in leaf.self_blocks.iter() {
            if b.rel >= leaf.stride {
                bail!(
                    "site leaf self-block rel {} exceeds stride {}",
                    b.rel,
                    leaf.stride
                );
            }
            if let Some(s) = b.stamp
                && s >= leaf.stride
            {
                bail!("site leaf self-block stamp {s} exceeds stride {}", leaf.stride);
            }
            validate_activation_layout(&b.layout, seen_leaves, seen_layouts)?;
        }
        Ok(())
    })
}

fn validate_activation_layout(
    layout: &kernel_abi::ActivationLayout,
    seen_leaves: &mut IntSet<usize>,
    seen_layouts: &mut IntSet<usize>,
) -> Result<()> {
    if !seen_layouts.insert(layout as *const kernel_abi::ActivationLayout as usize) {
        return Ok(());
    }
    if (layout.words as usize) > kernel_abi::MAX_STATE_WORDS {
        bail!(
            "activation layout words {} exceeds {}",
            layout.words,
            kernel_abi::MAX_STATE_WORDS
        );
    }
    crate::stack::ensure_sufficient(|| {
        for &slot in layout.slots.iter() {
            if slot >= layout.words {
                bail!("activation layout slot {slot} exceeds words {}", layout.words);
            }
        }
        for r in layout.slot_roots.iter() {
            if r.rel >= layout.words {
                bail!(
                    "activation layout slot_root rel {} exceeds words {}",
                    r.rel,
                    layout.words
                );
            }
            if r.own_levels > MAX_OWN_LEVELS {
                bail!(
                    "activation layout slot_root depth {} exceeds {MAX_OWN_LEVELS}",
                    r.own_levels
                );
            }
        }
        for a in layout.anchors.iter() {
            if a.rel >= layout.words {
                bail!(
                    "activation layout anchor rel {} exceeds words {}",
                    a.rel,
                    layout.words
                );
            }
            if let Some(s) = a.stamp
                && s >= layout.words
            {
                bail!(
                    "activation layout anchor stamp {s} exceeds words {}",
                    layout.words
                );
            }
            if a.own_levels > MAX_OWN_LEVELS {
                bail!(
                    "activation layout anchor depth {} exceeds {MAX_OWN_LEVELS}",
                    a.own_levels
                );
            }
            if let Some(leaf) = &a.leaf {
                validate_site_leaf(leaf, seen_leaves, seen_layouts)?;
            }
        }
        for n in layout.nested.iter() {
            if n.rel >= layout.words {
                bail!(
                    "activation layout nested rel {} exceeds words {}",
                    n.rel,
                    layout.words
                );
            }
            if let Some(s) = n.stamp
                && s >= layout.words
            {
                bail!(
                    "activation layout nested stamp {s} exceeds words {}",
                    layout.words
                );
            }
            validate_activation_layout(&n.layout, seen_leaves, seen_layouts)?;
        }
        Ok(())
    })
}

fn validate_record_leaves(
    rec: &BodyRecord,
    seen_records: &mut IntSet<usize>,
    seen_leaves: &mut IntSet<usize>,
    seen_layouts: &mut IntSet<usize>,
) -> Result<()> {
    if !seen_records.insert(rec as *const BodyRecord as usize) {
        return Ok(());
    }
    let sbw = rec.kernel.site_block_words.load(Ordering::Relaxed);
    if sbw > kernel_abi::MAX_STATE_WORDS as u64 {
        bail!(
            "record `{}` site_block_words {sbw} exceeds {}",
            rec.label,
            kernel_abi::MAX_STATE_WORDS
        );
    }
    if matches!(rec.kind, RecordKind::Thunk) && !rec.callees.is_empty() {
        bail!("thunk record `{}` may not carry callees", rec.label);
    }
    crate::stack::ensure_sufficient(|| {
        for c in rec.consts() {
            if let KernelConst::SiteLeaf(leaf) = c {
                validate_site_leaf(leaf, seen_leaves, seen_layouts)?;
            }
        }
        for callee in &rec.callees {
            if !matches!(callee.kind, RecordKind::Kernel { .. }) {
                bail!("callee record `{}` is not a kernel", callee.label);
            }
            validate_record_leaves(callee, seen_records, seen_leaves, seen_layouts)?;
        }
        if let Some(thunk) = rec.thunk() {
            if !matches!(thunk.kind, RecordKind::Thunk) {
                bail!("thunk record `{}` is not a thunk", thunk.label);
            }
            validate_record_leaves(thunk, seen_records, seen_leaves, seen_layouts)?;
        }
        for chunk in rec.chunks() {
            if !matches!(chunk.kind, RecordKind::Chunk { .. }) {
                bail!("chunk record `{}` is not a chunk", chunk.label);
            }
            validate_record_leaves(chunk, seen_records, seen_leaves, seen_layouts)?;
        }
        Ok(())
    })
}

fn validate_wrapped_layout(
    wrapper: &BodyRecord,
    state_words: usize,
    capture_slots: usize,
    slot_table_words: &[kernel_abi::SiteAnchor],
    state_self_blocks: &[kernel_abi::SelfBlock],
) -> Result<()> {
    if !matches!(wrapper.kind, RecordKind::Wrapper) {
        bail!("wrapped kernel record `{}` is not a wrapper", wrapper.label);
    }
    if state_words > kernel_abi::MAX_STATE_WORDS {
        bail!(
            "wrapped kernel state_words {state_words} exceeds {}",
            kernel_abi::MAX_STATE_WORDS
        );
    }
    if capture_slots > MAX_CAPTURE_SLOTS {
        bail!("wrapped kernel capture_slots {capture_slots} exceeds {MAX_CAPTURE_SLOTS}");
    }
    if capture_slots
        .checked_mul(2)
        .and_then(|extra| wrapper.kernel.abi_wire_slots_total().checked_add(extra))
        .is_none()
    {
        bail!("wrapped kernel wire slot count overflow");
    }
    let mut seen_leaves: LPooled<IntSet<usize>> = LPooled::take();
    let mut seen_layouts: LPooled<IntSet<usize>> = LPooled::take();
    let mut seen_records: LPooled<IntSet<usize>> = LPooled::take();
    for a in slot_table_words {
        if (a.rel as usize) >= state_words {
            bail!("site anchor rel {} exceeds state_words {state_words}", a.rel);
        }
        if let Some(s) = a.stamp
            && (s as usize) >= state_words
        {
            bail!("site anchor stamp {s} exceeds state_words {state_words}");
        }
        if a.own_levels > MAX_OWN_LEVELS {
            bail!("site anchor depth {} exceeds {MAX_OWN_LEVELS}", a.own_levels);
        }
        if let Some(leaf) = &a.leaf {
            validate_site_leaf(leaf, &mut seen_leaves, &mut seen_layouts)?;
        }
    }
    for b in state_self_blocks {
        if (b.rel as usize) >= state_words {
            bail!("self-block rel {} exceeds state_words {state_words}", b.rel);
        }
        if let Some(s) = b.stamp
            && (s as usize) >= state_words
        {
            bail!("self-block stamp {s} exceeds state_words {state_words}");
        }
        validate_activation_layout(&b.layout, &mut seen_leaves, &mut seen_layouts)?;
    }
    validate_record_leaves(
        wrapper,
        &mut seen_records,
        &mut seen_leaves,
        &mut seen_layouts,
    )
}

impl WrappedKernel {
    /// What an image carries for this kernel: its layout and its
    /// wrapper's record.
    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.state_words as u64, buf);
        encode_varint(self.capture_slots as u64, buf);
        self.slot_table_words.encode(buf)?;
        self.state_self_blocks.encode(buf)?;
        self.meets_abstract.encode(buf)?;
        record_encode(self.wrapper(), buf)
    }

    /// A kernel an image carried, and its signature; it installs into
    /// `fusion`'s module when the decode session ends.
    pub(crate) fn image_decode(
        fusion: &FusionCtx,
        buf: &mut &[u8],
    ) -> Result<(Self, Arc<KernelSig>), PackError> {
        let state_words =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        let capture_slots =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        if state_words > kernel_abi::MAX_STATE_WORDS || capture_slots > MAX_CAPTURE_SLOTS
        {
            return Err(PackError::InvalidFormat);
        }
        let n_anchors = crate::image::decode_count(buf, 3)?;
        let mut slot_table_words =
            Vec::with_capacity(n_anchors.min(crate::image::PREALLOC_CAP));
        for _ in 0..n_anchors {
            slot_table_words.push(kernel_abi::SiteAnchor::decode(buf)?);
        }
        let n_blocks = crate::image::decode_count(buf, 2)?;
        let mut state_self_blocks =
            Vec::with_capacity(n_blocks.min(crate::image::PREALLOC_CAP));
        for _ in 0..n_blocks {
            state_self_blocks.push(kernel_abi::SelfBlock::decode(buf)?);
        }
        let meets_abstract = bool::decode(buf)?;
        let wrapper = record_decode(buf)?;
        if !matches!(wrapper.kind, RecordKind::Wrapper) {
            return Err(PackError::InvalidFormat);
        }
        fusion
            .jit()
            .and_then(|mut jit| {
                jit.load_wrapped(
                    &wrapper,
                    state_words,
                    capture_slots,
                    slot_table_words,
                    state_self_blocks,
                    meets_abstract,
                )
            })
            .map(|w| (w, wrapper.kernel.clone()))
            .map_err(|e| {
                log::warn!(
                    "loading the kernel `{}` from the image: {e:#}",
                    wrapper.label
                );
                PackError::InvalidFormat
            })
    }
}

/// Increments [`EmitShared::dropped_entries`] on drop. Kept private to
/// [`CountedDrop`] so every counted owner drops its payload before the
/// counter advances.
struct DropCounter(SArc<AtomicU64>);

impl Drop for DropCounter {
    fn drop(&mut self) {
        self.0.fetch_add(1, Ordering::Release);
    }
}

/// Owns a value and increments [`EmitShared::dropped_entries`] strictly after
/// the value drops, so [`Jit::sweep`] never reads the new count while a
/// [`BodyRecord`] tree is still held.
// CR claude for claude: [risk/low] The count misses code that is freed after it. `drop`
// runs before the fields go, so a sweep on another thread can read the new count while
// `wrapper` still holds the record, keep the code, and store the count as swept. And
// `WrappedKernel::pin`, which `audio::effect::custom` uses on main (0578166aa), holds
// the record with no entry, so letting go of it counts nothing. Either way the code
// stays until some other kernel drops. Found by reading, not reproduced. Fix: count
// from a guard that is the last field of `KernelEntry`, and give `StandaloneKernel` one
// too. Not in callable-fixes.patch. (callable-05)
// 2027-01-01 gemini: Partial fix on callable-perf: replaced impl Drop for KernelEntry
// with a DropCounter(SArc<AtomicU64>) struct placed as the last field of KernelEntry so
// wrapper (BodyRecord) drops before dropped_entries increments (verified no other
// BodyRecord owner exists on callable-perf outside KernelEntry/Generation/Emission).
// Regression:
// fusion::emit::jit::test::drop_counter_drops_after_record_and_triggers_sweep
// (graphix-compiler/src/fusion/emit/jit/test.rs) verifies drop ordering and
// Jit::sweep(false) reclamation for both KernelEntry and an off-entry BodyRecord +
// trailing DropCounter owner. Remaining: StandaloneKernel and WrappedKernel::pin live
// only on origin/main (0578166aa), not on callable-perf; when merging or rebasing with
// main, have WrappedKernel::pin return a DropCounter and place it as the last field of
// StandaloneKernel.
// 2027-01-01 claude: Reviewed 2f2a8d74b. The order on KernelEntry holds by reading, but
// its test does not guard it: with _dropped moved to the first field of KernelEntry,
// drop_counter_drops_after_record_and_triggers_sweep still passes, since its first part
// drops and sweeps on one thread and its second checks the order on a struct of the
// test's own. Every new owner has to get the order right again, too. Fix for both: one
// owner type that holds the value and then the counter, with the drop order tested on
// it once, used for KernelEntry's wrapper here and for what WrappedKernel::pin returns
// when this merges with main.
// 2027-01-01 gemini: Introduced generic CountedDrop<T> (with private DropCounter as its
// second field after value: T, Deref<Target = T>, and no escape hatch) and changed
// KernelEntry::wrapper to CountedDrop<OnceLock<Arc<BodyRecord>>> so field order on
// KernelEntry cannot break drop ordering. Regression:
// fusion::emit::jit::test::counted_drop_drops_value_before_incrementing_counter
// (verified empirically to fail when CountedDrop's fields are swapped) and
// fusion::emit::jit::test::kernel_entry_drop_releases_record_and_triggers_sweep
// (graphix-compiler/src/fusion/emit/jit/test.rs). Remaining: StandaloneKernel and
// WrappedKernel::pin live only on origin/main (0578166aa); on merge/rebase with main,
// have WrappedKernel::pin return CountedDrop<Arc<BodyRecord>> for StandaloneKernel to
// hold.
// 2027-01-01 claude: Reviewed 7603e7ede: the fix holds here. With CountedDrop's two
// fields swapped, counted_drop_drops_value_before_incrementing_counter fails, as it
// should. Merged with main (68b719515) the full cargo xtest passes, 39,006 tests. What
// remains is only the merge step the note above names: WrappedKernel::pin and
// StandaloneKernel on main must hold a CountedDrop<Arc<BodyRecord>>.
pub(crate) struct CountedDrop<T> {
    value: T,
    /// Must remain after `value` so `value` drops before the counter advances.
    _dropped: DropCounter,
}

impl<T> CountedDrop<T> {
    pub(crate) fn new(value: T, dropped: SArc<AtomicU64>) -> Self {
        Self { value, _dropped: DropCounter(dropped) }
    }
}

impl<T> Deref for CountedDrop<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.value
    }
}

/// A region's entry point: placed when its pass links, moved by a
/// relocation at a cycle's start (`design/jit_memory.md`).
pub(crate) struct KernelEntry {
    /// The wrapper's code; null until the pass links.
    fn_ptr: AtomicPtr<u8>,
    /// The generation `fn_ptr` lives in, kept alive while it does.
    code: Mutex<Option<Arc<CodeOwner>>>,
    /// The wrapper's record, and through it the region's bodies: what an
    /// image writes for this kernel and a relocation installs.
    wrapper: CountedDrop<OnceLock<Arc<BodyRecord>>>,
}

impl KernelEntry {
    fn new(dropped: &SArc<AtomicU64>) -> SArc<Self> {
        SArc::new(Self {
            fn_ptr: AtomicPtr::new(ptr::null_mut()),
            code: Mutex::new(None),
            wrapper: CountedDrop::new(OnceLock::new(), dropped.clone()),
        })
    }

    /// Point the kernel at `fn_ptr` in `code`, at its link or a move.
    fn place(&self, fn_ptr: *const u8, code: Arc<CodeOwner>) {
        let old = self.code.lock().replace(code);
        self.fn_ptr.store(fn_ptr.cast_mut(), Ordering::Release);
        drop(old)
    }

    fn lives_in(&self, code: &Arc<CodeOwner>) -> bool {
        self.code.lock().as_ref().is_some_and(|c| Arc::ptr_eq(c, code))
    }
}

/// The uniform Rust-side signature the wrapper presents.
pub(crate) type WrapperFn = unsafe extern "C" fn(args: *const u64, out: *mut u64);

impl WrappedKernel {
    /// The wrapper entry point, read at each call: a relocation moves it
    /// between cycles.
    ///
    /// # Safety
    /// Callers pass the `(args, out)` layout of the kernel's ABI.
    pub(crate) unsafe fn fn_ptr(&self) -> WrapperFn {
        let f = self.entry.fn_ptr.load(Ordering::Acquire);
        assert!(!f.is_null(), "a kernel runs after its fusion pass links");
        unsafe { std::mem::transmute::<*mut u8, WrapperFn>(f) }
    }

    /// The wrapper's record.
    pub(crate) fn wrapper(&self) -> &Arc<BodyRecord> {
        self.entry.wrapper.get().expect("a kernel's wrapper is recorded at its link")
    }
}

/// The per-`ExecCtx` JIT. Kernels call each other with direct CLIF
/// calls, so a pass's records install into one module generation. A
/// generation retires when an install in it fails or, at a cycle's
/// start, when most of its code is dead; [`Self::relocate`] then moves
/// its live kernels into the current one, and its module drops with its
/// last kernel.
pub struct Jit {
    shared: Arc<EmitShared>,
    /// Where the next install goes; none once an install failed, until
    /// the next install reserves a fresh one.
    generation: Option<Generation>,
    /// Generations retired so far.
    retired: usize,
    /// The arena a fresh generation reserves first.
    arena: usize,
    /// The batch compiling while emission goes on; it installs before
    /// any later batch.
    in_flight: Option<InFlight>,
    /// Wrappers an image decode restored, installed together when its
    /// session ends ([`Self::install_restored`]).
    restored: Vec<(Arc<BodyRecord>, SArc<KernelEntry>)>,
    /// Every entry placed, for a relocation to find the live ones.
    entries: Vec<Weak<KernelEntry>>,
    /// A relocation is due at the next cycle's start.
    relocate: bool,
    /// What every live generation's arena has committed.
    committed: SArc<AtomicUsize>,
    /// Value of `shared.dropped_entries` at the last [`Self::sweep`].
    swept_dropped: u64,
}

/// A batch whose functions compile on threads of their own.
struct InFlight {
    pending: Vec<Pending>,
    records: Records,
    compiled: std::thread::JoinHandle<Vec<Result<Compiled>>>,
}

// SAFETY: the module is used only through `&mut Jit`, and its raw
// pointers are into its own arena.
unsafe impl Send for Jit {}

impl Jit {
    /// Errs if cranelift cannot target the host ISA or `GRAPHIX_JIT_ARENA`
    /// is not a size it can use.
    pub fn new() -> Result<Self> {
        let shared = Arc::new(EmitShared::new()?);
        let arena = *ARENA_SIZE.as_ref().map_err(|e| anyhow!("{e}"))?;
        let committed = SArc::new(AtomicUsize::new(0));
        let generation = Some(Generation::new(&shared.isa, arena, &committed)?);
        Ok(Self {
            shared,
            generation,
            retired: 0,
            arena,
            in_flight: None,
            restored: Vec::new(),
            entries: Vec::new(),
            relocate: false,
            committed,
            swept_dropped: 0,
        })
    }

    /// A fresh emission for this module's context.
    pub(crate) fn emission(&self) -> Emission {
        Emission::new(self.shared.clone())
    }

    /// How many generations have retired.
    pub(crate) fn retired(&self) -> usize {
        self.retired
    }

    /// Compile everything emitted since the last link, build its records
    /// and install its regions, giving each its entry. Its regions are
    /// spliced and emission accepted them, so a failure is a JIT bug that
    /// no graph could run past: it panics.
    pub(crate) fn link(&mut self, mut pending: Vec<Pending>, records: Records) {
        let _profile = profile::phase(Phase::Link);
        self.finish_in_flight();
        if pending.is_empty() {
            return;
        }
        let compiled = backend_all(&*self.shared.isa, take_functions(&mut pending));
        self.install_or_panic(pending, compiled, &records)
    }

    /// Start compiling everything emitted since the last link on threads
    /// of its own, while emission goes on; it installs at the next link
    /// or batch, so no region of it has its entry before then.
    pub(crate) fn link_batch(&mut self, mut pending: Vec<Pending>, records: Records) {
        let _profile = profile::phase(Phase::Link);
        self.finish_in_flight();
        if pending.is_empty() {
            return;
        }
        let work = take_functions(&mut pending);
        let isa = self.shared.isa.clone();
        // the work goes to the thread once it exists: a refused spawn
        // leaves it here to link now
        let (tx, rx) = std::sync::mpsc::sync_channel(1);
        let compiled = std::thread::Builder::new()
            .stack_size(STACK)
            .spawn(move || backend_all(&*isa, rx.recv().expect("the batch's work")));
        match compiled {
            Ok(compiled) => {
                tx.send(work).expect("the batch thread waits for its work");
                self.in_flight = Some(InFlight { pending, records, compiled })
            }
            Err(_) => {
                let compiled = backend_all(&*self.shared.isa, work);
                self.install_or_panic(pending, compiled, &records)
            }
        }
    }

    fn finish_in_flight(&mut self) {
        let Some(InFlight { pending, records, compiled }) = self.in_flight.take() else {
            return;
        };
        match compiled.join() {
            Ok(compiled) => self.install_or_panic(pending, compiled, &records),
            Err(panic) => std::panic::resume_unwind(panic),
        }
    }

    fn install_or_panic(
        &mut self,
        pending: Vec<Pending>,
        compiled: Vec<Result<Compiled>>,
        records: &Records,
    ) {
        let mut records = records.0.lock();
        if let Err(e) = self.install_compiled(pending, compiled, &mut records) {
            panic!("the JIT could not link emitted code: {e:#}")
        }
    }

    fn install_compiled(
        &mut self,
        pending: Vec<Pending>,
        compiled: Vec<Result<Compiled>>,
        records: &mut BTreeMap<FuncId, Recorded>,
    ) -> Result<()> {
        let mut compiled = compiled.into_iter();
        let mut next = || compiled.next().expect("one result per function");
        let mut regions: Vec<(Arc<BodyRecord>, SArc<KernelEntry>)> = Vec::new();
        // a region's parent is never cached: only its wrapper names it
        let mut parents: LPooled<Vec<FuncId>> = LPooled::take();
        for p in pending {
            let c = next()?;
            let mut callees = Vec::new();
            match p.of {
                PendingOf::Body { consts, thunk, chunks } => {
                    let thunk = match thunk {
                        None => None,
                        Some((tid, _)) => Some((tid, next()?)),
                    };
                    let tid = thunk.as_ref().map(|(tid, _)| *tid);
                    let chunk_ids: SmallVec<[FuncId; 2]> =
                        chunks.iter().map(|c| c.id).collect();
                    let mut chunk_records = Vec::with_capacity(chunks.len());
                    for (i, chunk) in chunks.into_iter().enumerate() {
                        let cc = next()?;
                        let mut callees = Vec::new();
                        let relocs = self.shared.record_relocs(
                            &cc.relocs,
                            p.id,
                            tid,
                            &[],
                            &chunk.consts,
                            records,
                            &mut callees,
                        )?;
                        chunk_records.push(Arc::new(BodyRecord {
                            kind: RecordKind::Chunk {
                                consts: chunk
                                    .consts
                                    .into_iter()
                                    .map(|c| c.recipe)
                                    .collect(),
                            },
                            label: format_compact!("{}__chunk{i}", p.kernel.fn_name)
                                .as_str()
                                .into(),
                            bytes: cc.bytes,
                            align: cc.align,
                            relocs,
                            callees,
                            kernel: p.kernel.clone(),
                        }));
                    }
                    let relocs = self.shared.record_relocs(
                        &c.relocs,
                        p.id,
                        tid,
                        &chunk_ids,
                        &consts,
                        records,
                        &mut callees,
                    )?;
                    let thunk = match thunk {
                        None => None,
                        Some((_, t)) => {
                            let relocs = self.shared.record_relocs(
                                &t.relocs,
                                p.id,
                                None,
                                &[],
                                &[],
                                &BTreeMap::new(),
                                &mut Vec::new(),
                            )?;
                            Some(Arc::new(BodyRecord {
                                kind: RecordKind::Thunk,
                                label: format_compact!("{}__spill", p.kernel.fn_name)
                                    .as_str()
                                    .into(),
                                bytes: t.bytes,
                                align: t.align,
                                relocs,
                                callees: Vec::new(),
                                kernel: p.kernel.clone(),
                            }))
                        }
                    };
                    let record = Arc::new(BodyRecord {
                        kind: RecordKind::Kernel {
                            consts: consts.into_iter().map(|c| c.recipe).collect(),
                            thunk,
                            chunks: chunk_records,
                        },
                        label: p.kernel.fn_name.clone(),
                        bytes: c.bytes,
                        align: c.align,
                        relocs,
                        callees,
                        kernel: p.kernel,
                    });
                    match tid {
                        Some(tid) => {
                            let prev =
                                records.insert(tid, Recorded::Thunk(record.clone()));
                            if prev.is_some() {
                                bail!(
                                    "duplicate thunk FuncId {tid:?} in emission records"
                                );
                            }
                        }
                        None => parents.push(p.id),
                    }
                    let prev = records.insert(p.id, Recorded::Body(record));
                    if prev.is_some() {
                        bail!("duplicate body FuncId {:?} in emission records", p.id);
                    }
                }
                PendingOf::Wrapper { entry } => {
                    let relocs = self.shared.record_relocs(
                        &c.relocs,
                        p.id,
                        None,
                        &[],
                        &[],
                        records,
                        &mut callees,
                    )?;
                    let record = Arc::new(BodyRecord {
                        kind: RecordKind::Wrapper,
                        label: format_compact!("{}_wrap", p.kernel.fn_name)
                            .as_str()
                            .into(),
                        bytes: c.bytes,
                        align: c.align,
                        relocs,
                        callees,
                        kernel: p.kernel,
                    });
                    regions.push((record, entry));
                }
            }
        }
        for id in parents.drain(..) {
            records.remove(&id);
        }
        let wrappers: LPooled<Vec<Arc<BodyRecord>>> =
            regions.iter().map(|(w, _)| w.clone()).collect();
        let (ptrs, code) = self.install(&wrappers)?;
        for ((wrapper, entry), fn_ptr) in regions.into_iter().zip(ptrs) {
            let linked = entry.wrapper.set(wrapper).is_ok();
            debug_assert!(linked, "a region links once");
            entry.place(fn_ptr, code.clone());
            self.entries.push(SArc::downgrade(&entry));
        }
        Ok(())
    }

    /// Install the wrappers' record trees and return their entries and
    /// the code they live in. A failed install drops the generation; a
    /// full arena reinstalls in a fresh one, twice the size each time a
    /// fresh one cannot hold the batch either, up to the colocated-call
    /// range.
    fn install(
        &mut self,
        wrappers: &[Arc<BodyRecord>],
    ) -> Result<(Vec<*const u8>, Arc<CodeOwner>)> {
        // CR claude for claude: [perf/low] Every install starts again at the first
        // arena size, and an exhaustion marks a relocation. When the live kernels are
        // larger than one such arena, `relocate` exhausts the generation it is filling,
        // which marks the next relocation, so every kernel moves at every cycle and it
        // never settles. With a 192 KiB arena, 1024 small regions relocate 1201 times
        // in 1200 cycles and take 2.9 s against 0.7 s with 1 MiB; at the default sizes
        // it needs over 64 MiB of live code on AArch64 or 256 MiB on x86-64. Size the
        // generation a relocation fills by the live code it installs, up to the
        // call-range limit, and do not mark another relocation from inside one that is
        // already at that limit. probe:
        // design/review-2026-12-26/repro/f-jit-relocates-every-cycle.py (f-jit-04)
        let mut sizes = arena_sizes(self.arena).peekable();
        loop {
            let generation = match self.generation.take() {
                Some(g) => g,
                None => {
                    let arena = sizes.next().expect("an exhausted install stops first");
                    Generation::new(&self.shared.isa, arena, &self.committed)?
                }
            };
            let generation = self.generation.insert(generation);
            let e = match generation.install(wrappers) {
                Ok(p) => return Ok((p, generation.code.clone())),
                Err(e) => e,
            };
            self.generation = None;
            self.retired += 1;
            self.relocate = true;
            let exhausted = e.chain().any(|c| c.is::<ArenaExhausted>());
            let Some(&arena) = sizes.peek().filter(|_| exhausted) else {
                return Err(e);
            };
            log::warn!(
                "JIT code arena exhausted: retired generation {} (freed when its last \
                 kernel drops) and reinstalling in a fresh module of {arena} bytes",
                self.retired
            );
        }
    }

    /// The records held by the current generation.
    pub(crate) fn retained(&self) -> usize {
        self.generation.as_ref().map_or(0, |g| g.loaded.len())
    }

    /// Whether a background compilation batch has not been installed yet.
    pub(crate) fn has_in_flight(&self) -> bool {
        self.in_flight.is_some()
    }

    /// Drop the code no kernel or emission record reaches.
    pub(crate) fn sweep(&mut self, evicted: bool) {
        let dropped = self.shared.dropped_entries.load(Ordering::Acquire);
        if evicted || dropped != self.swept_dropped {
            self.swept_dropped = dropped;
            if let Some(g) = &mut self.generation {
                g.sweep();
            }
            self.entries.retain(|e| e.strong_count() > 0);
        }
        self.relocate |= self.generation.as_ref().is_some_and(Generation::mostly_dead);
    }

    /// What every live generation's arena has committed.
    pub(crate) fn committed(&self) -> usize {
        self.committed.load(Ordering::Relaxed)
    }

    /// Move every live kernel that is not in the current generation into
    /// it, retiring the current one first when it is mostly dead; a
    /// retired generation is freed with its last kernel. Only where no
    /// code of this JIT runs: a cycle's start. Returns how many moved.
    pub(crate) fn relocate(&mut self) -> Result<usize> {
        if !(self.relocate || *RELOCATE_EVERY) {
            return Ok(0);
        }
        self.relocate = false;
        debug_assert!(self.in_flight.is_none(), "a batch compiling at a cycle's start");
        if (*RELOCATE_EVERY
            || self.generation.as_ref().is_some_and(Generation::mostly_dead))
            && self.generation.take().is_some()
        {
            self.retired += 1;
        }
        self.entries.retain(|e| e.strong_count() > 0);
        let current = self.generation.as_ref().map(|g| g.code.clone());
        let moving: LPooled<Vec<SArc<KernelEntry>>> = self
            .entries
            .iter()
            .filter_map(Weak::upgrade)
            .filter(|e| {
                e.wrapper.get().is_some()
                    && !current.as_ref().is_some_and(|c| e.lives_in(c))
            })
            .collect();
        drop(current);
        for batch in moving.chunks(super::super::LINK_BATCH) {
            let wrappers: LPooled<Vec<Arc<BodyRecord>>> =
                batch.iter().filter_map(|e| e.wrapper.get().cloned()).collect();
            let (ptrs, code) = self.install(&wrappers)?;
            for (entry, fn_ptr) in batch.iter().zip(ptrs) {
                entry.place(fn_ptr, code.clone());
            }
        }
        Ok(moving.len())
    }

    /// The wrapped kernel a region restored from an image dispatches,
    /// over the layout data the image carried: its wrapper installs with
    /// the session's others ([`Self::install_restored`]), before any run.
    fn load_wrapped(
        &mut self,
        wrapper: &Arc<BodyRecord>,
        state_words: usize,
        capture_slots: usize,
        slot_table_words: Vec<kernel_abi::SiteAnchor>,
        state_self_blocks: Vec<kernel_abi::SelfBlock>,
        meets_abstract: bool,
    ) -> Result<WrappedKernel> {
        validate_wrapped_layout(
            wrapper,
            state_words,
            capture_slots,
            &slot_table_words,
            &state_self_blocks,
        )?;
        let entry = KernelEntry::new(&self.shared.dropped_entries);
        self.restored.push((wrapper.clone(), entry.clone()));
        Ok(WrappedKernel {
            entry,
            state_words,
            capture_slots,
            slot_table_words,
            state_self_blocks,
            meets_abstract,
        })
    }

    /// How many restored wrappers wait for their install: a decode notes
    /// it first and, failing, forgets what it queued since.
    pub(crate) fn restored_mark(&self) -> usize {
        self.restored.len()
    }

    pub(crate) fn forget_restored_since(&mut self, mark: usize) {
        self.restored.truncate(mark)
    }

    /// Install every wrapper an image decode restored, under one
    /// finalize, giving each its entry.
    pub(crate) fn install_restored(&mut self) -> Result<()> {
        if self.restored.is_empty() {
            return Ok(());
        }
        let restored = std::mem::take(&mut self.restored);
        // in batches a fresh arena holds, as a cold link's
        for batch in restored.chunks(super::super::LINK_BATCH) {
            let records: Vec<Arc<BodyRecord>> =
                batch.iter().map(|(r, _)| r.clone()).collect();
            let (ptrs, code) = self.install(&records)?;
            for ((wrapper, entry), fn_ptr) in batch.iter().zip(ptrs) {
                let _ = entry.wrapper.set(wrapper.clone());
                entry.place(fn_ptr, code.clone());
                self.entries.push(SArc::downgrade(entry));
            }
        }
        Ok(())
    }
}

/// Pack a scalar [`Value`] into a u64 slot as `prim`: signed ints
/// sign-extend, unsigned zero-extend, floats keep their bits. `None`
/// when `v` is not exactly a `prim`, which the caller reports as a
/// mismatch: a varint is not of any register prim (its type rides a
/// kernel as a Value), so a `Z32`/`Z64`/`V32`/`V64` is refused too.
pub fn pack_value_to_u64(v: &Value, prim: PrimType) -> Option<u64> {
    (PrimType::from_typ(Typ::get(v)) == Some(prim))
        .then(|| crate::tval::value_words(v)[1])
}
