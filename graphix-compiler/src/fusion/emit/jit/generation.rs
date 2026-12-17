//! Host ISA configuration, Cranelift backend compilation, JIT module
//! generations, and relocation validation.

use super::{
    super::{
        abi::{LocalKind, local_payload_ty},
        arena::{self, Arena, ArenaExhausted, Committed},
        lower::HelperFuncIds,
        record::{BodyRecord, RecordKind, RelocTarget, SymbolTable, reloc_width},
    },
    emission::{Pending, PendingOf},
};
use crate::{
    fusion::{
        emit_helpers::all_helpers,
        kernel_abi::{self, KernelSig},
    },
    profile::{self, Phase},
    typ::Brief,
};
use ahash::AHashMap;
use anyhow::{Context as AnyContext, Result, anyhow, bail};
use compact_str::{CompactString, format_compact};
use cranelift_codegen::{
    Context,
    binemit::Reloc,
    control::ControlPlane,
    ir::{AbiParam, Function, LibCall, Signature, types},
    isa::{CallConv, OwnedTargetIsa, TargetIsa},
    settings::{self, Configurable},
};
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{
    DataId, FuncId, Linkage, Module, ModuleError, ModuleReloc, ModuleRelocTarget,
    default_libcall_names,
};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    collections::BTreeMap,
    mem::ManuallyDrop,
    sync::{
        Arc as SArc, LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};
use triomphe::Arc;

/// The code and data of one JIT module, owned jointly by the
/// [`Generation`] installing into it and every [`WrappedKernel`] it
/// produced. The generation parks its module here when it drops; the
/// last owner frees it.
pub(super) struct CodeOwner(Mutex<Option<JITModule>>);

// SAFETY: the parked module is touched only by the last owner's drop;
// until then the `Generation` owns it, and it moves between threads as
// the `Jit` does.
unsafe impl Send for CodeOwner {}
unsafe impl Sync for CodeOwner {}

impl Drop for CodeOwner {
    fn drop(&mut self) {
        if let Some(module) = self.0.get_mut().take() {
            // SAFETY: the last owner is gone, so no kernel of this module
            // can run or be entered and no install is in flight.
            unsafe { module.free_memory() }
        }
    }
}

/// A function's machine code before it is defined.
pub(super) struct Compiled {
    pub(super) bytes: Box<[u8]>,
    pub(super) align: u64,
    pub(super) relocs: Vec<ModuleReloc>,
}

/// The host ISA every module compiles for.
pub(in crate::fusion::emit) fn host_isa() -> Result<OwnedTargetIsa> {
    isa_with(|_| Ok(()))
}

/// The host ISA allocating registers in one pass, for a function so large
/// the backtracking allocator's superlinear time would dominate its
/// compile: worse code, linear time.
static LARGE_FUNCTION_ISA: LazyLock<Option<OwnedTargetIsa>> = LazyLock::new(|| {
    isa_with(|f| f.set("regalloc_algorithm", "single_pass").context("set regalloc"))
        .map_err(|e| log::warn!("no single-pass isa: {e:#}"))
        .ok()
});

/// Instructions past which a function compiles with
/// [`LARGE_FUNCTION_ISA`].
const LARGE_FUNCTION: usize = 20_000;

fn isa_with(
    extra: impl FnOnce(&mut settings::Builder) -> Result<()>,
) -> Result<OwnedTargetIsa> {
    let mut flag_builder = settings::builder();
    extra(&mut flag_builder)?;
    flag_builder.set("opt_level", "speed").context("set opt_level")?;
    flag_builder
        .set("use_colocated_libcalls", "false")
        .context("set use_colocated_libcalls")?;
    // cranelift-jit requires PIC off.
    flag_builder.set("is_pic", "false").context("set is_pic")?;
    flag_builder.set("enable_probestack", "true").context("set enable_probestack")?;
    flag_builder
        .set("probestack_strategy", "inline")
        .context("set probestack_strategy")?;
    let isa_builder = cranelift_native::builder()
        .map_err(|e| anyhow!("cranelift_native::builder failed: {e}"))?;
    isa_builder.finish(settings::Flags::new(flag_builder)).context("isa_builder.finish")
}

/// The target and flags every module compiles for; an image records it
/// so code written by another host is refused.
pub fn isa_description() -> String {
    static DESC: LazyLock<String> = LazyLock::new(|| match host_isa() {
        Ok(isa) => {
            let isa_flags: Vec<String> =
                isa.isa_flags().iter().map(|v| format!("{}={v}", v.name)).collect();
            format!("{} {} {}", isa.triple(), isa.flags(), isa_flags.join(","))
        }
        Err(e) => format!("no host isa: {e:#}"),
    });
    DESC.clone()
}

/// What native code assumes of the build that runs it: each helper it
/// calls by name, with its signature, the libcalls it binds by index, and
/// the compiler's version. An image records it, so code another build
/// wrote is refused.
pub fn build_fingerprint() -> u64 {
    static FP: LazyLock<u64> = LazyLock::new(|| {
        use std::hash::{DefaultHasher, Hash, Hasher};
        let mut h = DefaultHasher::new();
        env!("CARGO_PKG_VERSION").hash(&mut h);
        kernel_abi::CTX_WIRE_SLOTS.hash(&mut h);
        b"capture_slots".hash(&mut h);
        for s in crate::fusion::emit_helpers::all_helpers() {
            s.name.hash(&mut h);
            format_compact!("{:?} {:?}", s.params, s.ret).hash(&mut h);
        }
        for l in cranelift_codegen::ir::LibCall::all_libcalls() {
            format_compact!("{l:?}").hash(&mut h);
        }
        h.finish()
    });
    *FP
}

/// The `(args, out)` signature of a thunk or wrapper.
pub(super) fn trampoline_signature(isa: &dyn TargetIsa) -> Signature {
    let ptr_ty = isa.pointer_type();
    let mut sig = Signature::new(isa.default_call_conv());
    sig.params.push(AbiParam::new(ptr_ty));
    sig.params.push(AbiParam::new(ptr_ty));
    sig
}

/// The `(frame, lo, hi, out)` signature of an outlined loop's chunk
/// (`fusion::par_loop`).
pub(in crate::fusion::emit) fn chunk_signature(call_conv: CallConv) -> Signature {
    let mut sig = Signature::new(call_conv);
    for _ in 0..4 {
        sig.params.push(AbiParam::new(types::I64));
    }
    sig
}

/// Compile `func`, named `id`, to bytes and relocations.
fn backend(
    isa: &dyn TargetIsa,
    ctx: &mut Context,
    id: FuncId,
    func: &mut Function,
) -> Result<Compiled> {
    ctx.clear();
    ctx.func = std::mem::replace(func, Function::new());
    let isa = match &*LARGE_FUNCTION_ISA {
        Some(large) if ctx.func.dfg.num_insts() > LARGE_FUNCTION => &**large,
        _ => isa,
    };
    ctx.compile(isa, &mut ControlPlane::default())
        .map_err(|e| anyhow!("compile: {}", e.inner))?;
    let code = ctx.compiled_code().expect("compiled above");
    let bytes: Box<[u8]> = code.code_buffer().into();
    let align = code.buffer.min_alignment as u64;
    let relocs = code
        .buffer
        .relocs()
        .iter()
        .map(|r| ModuleReloc::from_mach_reloc(r, &ctx.func, id))
        .collect();
    Ok(Compiled { bytes, align, relocs })
}

/// Every function of `pending`, its spill thunks and chunks included,
/// in order; `pending` keeps the rest of each. This is where the CLIF is
/// dumped: in join order with final ids, so a dump does not depend on
/// how the compile tasks were scheduled.
pub(super) fn take_functions(pending: &mut [Pending]) -> Vec<(FuncId, Function)> {
    let mut work = Vec::with_capacity(pending.len());
    for p in pending.iter_mut() {
        let name = &p.kernel.fn_name;
        match &p.of {
            PendingOf::Body { .. } => maybe_dump_clif(&p.func, name),
            PendingOf::Wrapper { .. } => maybe_dump_clif(&p.func, "wrapper"),
        }
        work.push((p.id, std::mem::replace(&mut p.func, Function::new())));
        if let PendingOf::Body { thunk, chunks, .. } = &mut p.of {
            if let Some((tid, t)) = thunk {
                maybe_dump_clif(t, &format_compact!("{name} spill thunk"));
                work.push((*tid, std::mem::replace(t, Function::new())));
            }
            for c in chunks.iter_mut() {
                maybe_dump_clif(&c.func, &format_compact!("{name} chunk"));
                work.push((c.id, std::mem::replace(&mut c.func, Function::new())));
            }
        }
    }
    work
}

/// A compiling thread's stack: cranelift recurses over the function.
pub(super) const STACK: usize = 8 << 20;

/// Compile every function in `work` on as many threads as there is work
/// for, up to the runtime's evaluation workers; the results are in
/// `work`'s order whatever the threads did.
pub(super) fn backend_all(
    isa: &dyn TargetIsa,
    mut work: Vec<(FuncId, Function)>,
) -> Vec<Result<Compiled>> {
    const PER_THREAD: usize = 8;
    let work: Vec<(FuncId, &mut Function)> =
        work.iter_mut().map(|(id, f)| (*id, f)).collect();
    let threads = crate::branch::eval_workers().min(work.len().div_ceil(PER_THREAD));
    if threads <= 1 {
        let mut ctx = Context::new();
        return work.into_iter().map(|(id, f)| backend(isa, &mut ctx, id, f)).collect();
    }
    let n = work.len();
    let queue = Mutex::new(work.into_iter().enumerate());
    let drain = || {
        let mut ctx = Context::new();
        let mut done = Vec::new();
        loop {
            let next = queue.lock().next();
            let Some((i, (id, f))) = next else { break };
            done.push((i, backend(isa, &mut ctx, id, f)));
        }
        done
    };
    let mut out: Vec<Option<Result<Compiled>>> = (0..n).map(|_| None).collect();
    std::thread::scope(|s| {
        // The calling thread drains too, so a worker that fails to spawn
        // leaves nothing behind.
        let workers: SmallVec<[_; 32]> = (1..threads)
            .filter_map(|_| {
                std::thread::Builder::new().stack_size(STACK).spawn_scoped(s, drain).ok()
            })
            .collect();
        let mut place = |done: Vec<(usize, Result<Compiled>)>| {
            for (i, r) in done {
                out[i] = Some(r);
            }
        };
        place(drain());
        for w in workers {
            match w.join() {
                Ok(done) => place(done),
                Err(panic) => std::panic::resume_unwind(panic),
            }
        }
    });
    out.into_iter().map(|r| r.expect("every item compiled")).collect()
}

/// One JIT module, where records install. A generation an install
/// failed in is dropped at once, never installed into or finalized
/// again; its code is freed when its last kernel drops.
pub(super) struct Generation {
    module: ManuallyDrop<JITModule>,
    pub(super) code: Arc<CodeOwner>,
    /// The runtime helpers' ids in the module, declared once.
    helpers: HelperFuncIds,
    /// Where a constant's symbol resolves; the module's lookup fn reads
    /// it at finalization.
    symbols: SymbolTable,
    /// Symbol suffix; one graphix name can occur in several records.
    symbol_counter: u32,
    /// The records installed here, by the record's address. The entry
    /// holds the record: the code refers to its constants by address,
    /// and a freed record's address can be another's.
    pub(super) loaded: BTreeMap<usize, (Installed, Arc<BodyRecord>)>,
    /// The code bytes of the records in `loaded`.
    live: usize,
    /// What the arena has committed.
    committed: SArc<AtomicUsize>,
}

/// A record's function in a module, and its spill thunk's when it has
/// one.
#[derive(Clone, Copy)]
pub(super) struct Installed {
    id: FuncId,
    thunk: Option<FuncId>,
}

impl Drop for Generation {
    fn drop(&mut self) {
        // SAFETY: `module` is not used again.
        let module = unsafe { ManuallyDrop::take(&mut self.module) };
        *self.code.0.lock() = Some(module);
    }
}

/// A generation committing less than this never relocates its kernels.
const RELOCATE_FLOOR: usize = 4 * 1024 * 1024;

/// `GRAPHIX_JIT_RELOCATE=every`: every cycle's start moves every kernel
/// into a fresh generation.
pub(super) static RELOCATE_EVERY: LazyLock<bool> =
    LazyLock::new(|| std::env::var("GRAPHIX_JIT_RELOCATE").is_ok_and(|v| v == "every"));

/// The code bytes a record installs: its function, thunk and chunks.
fn code_len(rec: &BodyRecord) -> usize {
    rec.bytes.len()
        + rec.thunk().map_or(0, |t| t.bytes.len())
        + rec.chunks().iter().map(|c| c.bytes.len()).sum::<usize>()
}

/// Initial arena reservation and colocated-call PC-relative limit for an
/// architecture: AArch64 `BL imm26` reaches ±128 MiB (128 MiB is a power
/// of two, so `Arena::new`'s page alignment never exceeds it); x86-64
/// `CALL rel32` reaches ±2 GiB.
pub(super) const fn arena_limits(aarch64: bool) -> (usize, usize) {
    if aarch64 {
        (64 * 1024 * 1024, 128 * 1024 * 1024)
    } else {
        (256 * 1024 * 1024, 2 * 1024 * 1024 * 1024 - 1)
    }
}

/// The arena a generation reserves unless `GRAPHIX_JIT_ARENA` (bytes) says
/// otherwise.
const JIT_ARENA_RESERVE: usize = arena_limits(cfg!(target_arch = "aarch64")).0;

/// The largest arena a generation reserves: a colocated call's PC-relative
/// relocation reach (±128 MiB on AArch64, ±2 GiB on x86-64).
pub(super) const JIT_ARENA_MAX: usize = arena_limits(cfg!(target_arch = "aarch64")).1;

/// The arenas fresh generations reserve from `first`, each twice the last
/// up to and including `max`.
pub(super) fn arena_sizes_up_to(first: usize, max: usize) -> impl Iterator<Item = usize> {
    std::iter::successors(Some(first), move |&a| {
        (a < max).then(|| a.saturating_mul(2).min(max))
    })
}

/// The arenas the fresh generations an install tries reserve, from
/// `first`: each twice the last, up to and including [`JIT_ARENA_MAX`].
pub(super) fn arena_sizes(first: usize) -> impl Iterator<Item = usize> {
    arena_sizes_up_to(first, JIT_ARENA_MAX)
}

/// The arena a generation reserves first: `GRAPHIX_JIT_ARENA` (bytes),
/// from a page to [`JIT_ARENA_MAX`]; any other value leaves the JIT
/// unbuildable.
pub(super) static ARENA_SIZE: LazyLock<Result<usize, CompactString>> =
    LazyLock::new(|| {
        let Ok(v) = std::env::var("GRAPHIX_JIT_ARENA") else {
            return Ok(JIT_ARENA_RESERVE);
        };
        let page = region::page::size();
        match v.parse::<usize>() {
            Ok(n) if (page..=JIT_ARENA_MAX).contains(&n) => Ok(n),
            Ok(_) => Err(format_compact!(
                "GRAPHIX_JIT_ARENA={v} is outside {page}..={JIT_ARENA_MAX}"
            )),
            Err(e) => Err(format_compact!("GRAPHIX_JIT_ARENA={v}: {e}")),
        }
    });

/// One function's relocations waiting for validation before `finalize_definitions`.
type PendingRelocs = (FuncId, usize, Vec<ModuleReloc>);

/// Veneer slot size reserved by `cranelift_jit::CompiledBlob`.
const VENEER_SIZE: usize = 16;

#[cfg(not(windows))]
fn lookup_libcall_symbol(name: &str) -> Option<*const u8> {
    let c_str = std::ffi::CString::new(name).ok()?;
    let sym = unsafe { libc::dlsym(libc::RTLD_DEFAULT, c_str.as_ptr()) };
    (!sym.is_null()).then_some(sym as *const u8)
}

#[cfg(windows)]
fn lookup_libcall_symbol(name: &str) -> Option<*const u8> {
    use std::{os::raw::c_void, ptr};
    use windows_sys::Win32::System::LibraryLoader;
    let c_str = std::ffi::CString::new(name).ok()?;
    let modules = [ptr::null(), b"ucrtbase.dll\0".as_ptr(), b"msvcrt.dll\0".as_ptr()];
    for module in modules {
        let handle = unsafe { LibraryLoader::GetModuleHandleA(module) };
        if handle.is_null() {
            continue;
        }
        if let Some(addr) =
            unsafe { LibraryLoader::GetProcAddress(handle, c_str.as_ptr().cast()) }
        {
            return Some(addr as *const c_void as *const u8);
        }
    }
    None
}

fn resolve_libcall(lc: LibCall) -> Option<usize> {
    static ADDRS: LazyLock<AHashMap<LibCall, usize>> = LazyLock::new(|| {
        let names = default_libcall_names();
        LibCall::all_libcalls()
            .iter()
            .copied()
            .filter_map(|lc| {
                lookup_libcall_symbol(&names(lc)).map(|p| (lc, p.expose_provenance()))
            })
            .collect()
    });
    ADDRS.get(&lc).copied()
}

impl Generation {
    pub(super) fn new(
        isa: &OwnedTargetIsa,
        arena: usize,
        jit: &SArc<AtomicUsize>,
    ) -> Result<Self> {
        let _profile = profile::phase(Phase::JitInit);
        let mut builder = JITBuilder::with_isa(isa.clone(), default_libcall_names());
        // One contiguous reservation: colocated (Linkage::Local) calls use
        // PC-relative relocations (±128 MiB on AArch64, ±2 GiB on x86-64)
        // and finalize fails if two functions land further apart.
        // `GRAPHIX_JIT_ARENA` (bytes) overrides the size.
        let committed = SArc::new(AtomicUsize::new(0));
        let counted = Committed { generation: committed.clone(), jit: jit.clone() };
        builder.memory_provider(Box::new(
            Arena::new(arena, counted).context("jit arena reservation failed")?,
        ));
        // Helpers resolve by pointer under the registry's symbol name, never
        // through the process symbol table.
        for h in all_helpers() {
            builder.symbol(h.name, h.ptr);
        }
        let symbols: SymbolTable = Arc::new(Mutex::new(AHashMap::new()));
        let table = symbols.clone();
        builder.symbol_lookup_fn(Box::new(move |name| {
            if let Some(p) = table.lock().get(name) {
                return Some(*p as *const u8);
            }
            #[cfg(windows)]
            {
                lookup_libcall_symbol(name)
            }
            #[cfg(not(windows))]
            None
        }));
        let mut module = JITModule::new(builder);
        let helpers = HelperFuncIds::new(isa.default_call_conv(), |name, sig| {
            module
                .declare_function(name, Linkage::Import, sig)
                .with_context(|| format!("declare_function for helper `{name}`"))
        })?;
        Ok(Self {
            module: ManuallyDrop::new(module),
            code: Arc::new(CodeOwner(Mutex::new(None))),
            helpers,
            symbols,
            symbol_counter: 0,
            loaded: BTreeMap::new(),
            live: 0,
            committed,
        })
    }

    /// Whether most of what the arena committed is code nothing reaches.
    pub(super) fn mostly_dead(&self) -> bool {
        let committed = self.committed.load(Ordering::Relaxed);
        committed >= RELOCATE_FLOOR && self.live * 4 < committed
    }

    /// Drop the records only this generation holds: no kernel, cache or
    /// caller's record reaches their code, and a record's callees go
    /// once it has.
    pub(super) fn sweep(&mut self) {
        loop {
            let mut freed = 0;
            self.loaded.retain(|_, (_, rec)| {
                let held = Arc::count(rec) > 1;
                if !held {
                    freed += code_len(rec);
                }
                held
            });
            if freed == 0 {
                break;
            }
            self.live -= freed;
        }
    }

    fn next_symbol(&mut self, fn_name: &str) -> CompactString {
        self.symbol_counter += 1;
        format_compact!("{fn_name}__kir_{}", self.symbol_counter)
    }

    /// Install each wrapper's record tree, finalize once, and return the
    /// wrappers' entries in order.
    pub(super) fn install(
        &mut self,
        wrappers: &[Arc<BodyRecord>],
    ) -> Result<Vec<*const u8>> {
        let _write = arena::write_guard();
        let mut pending: LPooled<Vec<PendingRelocs>> = LPooled::take();
        let ids: LPooled<Vec<Installed>> =
            wrappers.iter().map(|w| self.load(w, &mut pending)).collect::<Result<_>>()?;
        self.validate_relocs(&pending)?;
        let _finalize = profile::phase(Phase::Finalize);
        self.module.finalize_definitions().context("finalize_definitions")?;
        Ok(ids.iter().map(|i| self.module.get_finalized_function(i.id)).collect())
    }

    /// Verify every pending relocation's target symbol, addend arithmetic, and
    /// displacement range before `cranelift_jit::JITModule::finalize_definitions`,
    /// which panics on unresolved libcalls or out-of-range relocations.
    fn validate_relocs(&self, pending: &[PendingRelocs]) -> Result<()> {
        for (id, code_len, relocs) in pending {
            let base = self
                .module
                .get_address(&ModuleRelocTarget::user(0, id.as_u32()))
                .expose_provenance();
            let mut next_veneer_idx = 0usize;
            for r in relocs {
                let width = reloc_width(r.kind)
                    .ok_or_else(|| anyhow!("unsupported relocation kind {:?}", r.kind))?;
                let offset = usize::try_from(r.offset)
                    .map_err(|_| anyhow!("relocation offset overflow"))?;
                let _ = isize::try_from(r.offset)
                    .map_err(|_| anyhow!("relocation offset out of isize range"))?;
                if offset.checked_add(width).is_none_or(|end| end > *code_len) {
                    bail!(
                        "relocation offset {offset} + {width} exceeds code size {code_len}"
                    );
                }
                let at = base
                    .checked_add(offset)
                    .ok_or_else(|| anyhow!("relocation site address overflow"))?;
                let target_addr = match &r.name {
                    ModuleRelocTarget::LibCall(lc) => resolve_libcall(*lc)
                        .ok_or_else(|| anyhow!("unresolved libcall {lc:?}"))?,
                    other => self.module.get_address(other).expose_provenance(),
                };
                let addend = isize::try_from(r.addend).map_err(|_| {
                    anyhow!("relocation addend {} out of range", r.addend)
                })?;
                let what = target_addr.checked_add_signed(addend).ok_or_else(|| {
                    anyhow!(
                        "relocation target {target_addr:#x} + {addend} overflows address"
                    )
                })?;
                match r.kind {
                    Reloc::Abs4 => {
                        u32::try_from(what).map_err(|_| {
                            anyhow!("Abs4 relocation target {what:#x} exceeds u32")
                        })?;
                    }
                    Reloc::Abs8 => {
                        u64::try_from(what).map_err(|_| {
                            anyhow!("Abs8 relocation target {what:#x} exceeds u64")
                        })?;
                    }
                    Reloc::X86PCRel4 => {
                        let diff = (what as isize)
                            .checked_sub(at as isize)
                            .ok_or_else(|| anyhow!("X86PCRel4 displacement overflow"))?;
                        i32::try_from(diff).map_err(|_| {
                            anyhow!("X86PCRel4 displacement {diff} out of i32 range")
                        })?;
                    }
                    Reloc::X86CallPCRel4 => {
                        let diff = (what as isize).checked_sub(at as isize).ok_or_else(
                            || anyhow!("X86CallPCRel4 displacement overflow"),
                        )?;
                        if i32::try_from(diff).is_err() {
                            let target = what.checked_add(4).ok_or_else(|| {
                                anyhow!("X86CallPCRel4 veneer target {what:#x} overflow")
                            })?;
                            u64::try_from(target).map_err(|_| {
                                anyhow!("X86CallPCRel4 veneer target exceeds u64")
                            })?;
                            let veneer_off = next_veneer_idx
                                .checked_mul(VENEER_SIZE)
                                .ok_or_else(|| anyhow!("veneer offset overflow"))?;
                            let veneer = base
                                .checked_add(*code_len)
                                .and_then(|p| p.checked_add(veneer_off))
                                .ok_or_else(|| anyhow!("veneer address overflow"))?;
                            next_veneer_idx += 1;
                            let vdiff = (veneer as isize)
                                .checked_sub(at as isize)
                                .and_then(|d| d.checked_sub(4))
                                .ok_or_else(|| {
                                    anyhow!("X86CallPCRel4 veneer displacement overflow")
                                })?;
                            i32::try_from(vdiff).map_err(|_| {
                                anyhow!(
                                    "X86CallPCRel4 veneer displacement {vdiff} out of i32 range"
                                )
                            })?;
                        }
                    }
                    Reloc::Arm64Call => {
                        let diff = (what as isize)
                            .checked_sub(at as isize)
                            .ok_or_else(|| anyhow!("Arm64Call displacement overflow"))?
                            >> 2;
                        if diff >> 25 != -1 && diff >> 25 != 0 {
                            let veneer_off = next_veneer_idx
                                .checked_mul(VENEER_SIZE)
                                .ok_or_else(|| anyhow!("veneer offset overflow"))?;
                            let veneer = base
                                .checked_add(*code_len)
                                .and_then(|p| p.checked_add(veneer_off))
                                .ok_or_else(|| anyhow!("veneer address overflow"))?;
                            next_veneer_idx += 1;
                            let vdiff =
                                (veneer as isize).checked_sub(at as isize).ok_or_else(
                                    || anyhow!("Arm64Call veneer displacement overflow"),
                                )? >> 2;
                            if vdiff >> 25 != -1 && vdiff >> 25 != 0 {
                                bail!("Arm64Call veneer displacement out of imm26 range");
                            }
                        }
                    }
                    Reloc::Aarch64AdrPrelPgHi21 => {
                        let get_page = |x: isize| x & (!0xfff);
                        let diff = get_page(what as isize)
                            .checked_sub(get_page(at as isize))
                            .ok_or_else(|| {
                                anyhow!("Aarch64AdrPrelPgHi21 page diff overflow")
                            })?;
                        i32::try_from(diff).map_err(|_| {
                            anyhow!(
                                "Aarch64AdrPrelPgHi21 displacement {diff} out of i32 range"
                            )
                        })?;
                    }
                    Reloc::Aarch64AddAbsLo12Nc => {}
                    other => bail!("unsupported relocation kind {other:?}"),
                }
            }
        }
        Ok(())
    }

    /// Install a record's function, its thunk, its chunks and its
    /// callees (once per record) and return their ids.
    fn load(
        &mut self,
        rec: &Arc<BodyRecord>,
        pending: &mut Vec<PendingRelocs>,
    ) -> Result<Installed> {
        // a record's depth is the region's static call-chain length
        crate::stack::ensure_sufficient(|| self.load_record(rec, pending))
    }

    fn load_record(
        &mut self,
        rec: &Arc<BodyRecord>,
        pending: &mut Vec<PendingRelocs>,
    ) -> Result<Installed> {
        let key = Arc::as_ptr(rec) as usize;
        if let Some((installed, _)) = self.loaded.get(&key) {
            return Ok(*installed);
        }
        let callees = self.load_all(&rec.callees, pending)?;
        let id = self.declare_record(rec)?;
        let thunk = match rec.thunk() {
            Some(t) => {
                let tid = self.declare_record(t)?;
                self.define_record(t, tid, None, &[], id, &[], pending)?;
                Some(tid)
            }
            None => None,
        };
        let mut chunks: SmallVec<[FuncId; 2]> = SmallVec::new();
        for c in rec.chunks() {
            let callees = self.load_all(&c.callees, pending)?;
            let cid = self.declare_record(c)?;
            self.define_record(c, cid, thunk, &[], id, &callees, pending)?;
            chunks.push(cid);
        }
        self.define_record(rec, id, thunk, &chunks, id, &callees, pending)?;
        let installed = Installed { id, thunk };
        self.live += code_len(rec);
        self.loaded.insert(key, (installed, rec.clone()));
        Ok(installed)
    }

    fn load_all(
        &mut self,
        recs: &[Arc<BodyRecord>],
        pending: &mut Vec<PendingRelocs>,
    ) -> Result<SmallVec<[Installed; 8]>> {
        recs.iter().map(|c| self.load(c, pending)).collect()
    }

    fn declare_record(&mut self, rec: &BodyRecord) -> Result<FuncId> {
        let isa = self.module.isa();
        let sig = match rec.kind {
            RecordKind::Kernel { thunk: Some(_), .. } => {
                kernel_signature(isa, &rec.kernel)?
            }
            RecordKind::Kernel { thunk: None, .. } => parent_signature(isa, &rec.kernel)?,
            RecordKind::Chunk { .. } => chunk_signature(isa.default_call_conv()),
            RecordKind::Thunk | RecordKind::Wrapper => trampoline_signature(isa),
        };
        let symbol = self.next_symbol(&rec.label);
        Ok(self.module.declare_function(&symbol, Linkage::Local, &sig)?)
    }

    /// Define `id` from the record's bytes: its constants become imports
    /// resolving to their pointers, its relocations name the module's
    /// ids. `owner` is the body a thunk or chunk serves (itself for a
    /// body).
    fn define_record(
        &mut self,
        rec: &BodyRecord,
        id: FuncId,
        thunk: Option<FuncId>,
        chunks: &[FuncId],
        owner: FuncId,
        callees: &[Installed],
        pending: &mut Vec<PendingRelocs>,
    ) -> Result<()> {
        if rec.bytes.is_empty() {
            bail!("record `{}` has empty code bytes", rec.label);
        }
        let symbol = self
            .module
            .declarations()
            .get_function_decl(id)
            .name
            .clone()
            .unwrap_or_default();
        let mut consts: SmallVec<[DataId; 8]> = SmallVec::new();
        for (i, c) in rec.consts().iter().enumerate() {
            let name = format_compact!("{symbol}.c{i}");
            let did = self.module.declare_data(&name, Linkage::Import, false, false)?;
            self.symbols.lock().insert(name, c.pointer(&rec.kernel));
            consts.push(did);
        }
        let mut relocs = Vec::with_capacity(rec.relocs.len());
        let mut veneers = 0usize;
        for r in &rec.relocs {
            if matches!(
                r.kind,
                Reloc::Arm64Call | Reloc::X86CallPCRel4 | Reloc::X86CallPLTRel4
            ) {
                veneers += 1;
            }
            let name = match &r.target {
                RelocTarget::Helper(n) => {
                    let fid = self
                        .helpers
                        .ids
                        .get(n.as_str())
                        .ok_or_else(|| anyhow!("unknown helper {n}"))?;
                    ModuleRelocTarget::user(0, fid.as_u32())
                }
                RelocTarget::Callee(i) | RelocTarget::CalleeThunk(i) => {
                    let callee = callees
                        .get(*i as usize)
                        .ok_or_else(|| anyhow!("a relocation to a missing callee"))?;
                    let fid = match r.target {
                        RelocTarget::Callee(_) => callee.id,
                        _ => callee.thunk.ok_or_else(|| {
                            anyhow!("a relocation to the thunk of a callee with none")
                        })?,
                    };
                    ModuleRelocTarget::user(0, fid.as_u32())
                }
                RelocTarget::Owner => ModuleRelocTarget::user(0, owner.as_u32()),
                RelocTarget::Thunk => {
                    let tid = thunk.ok_or_else(|| anyhow!("a relocation to no thunk"))?;
                    ModuleRelocTarget::user(0, tid.as_u32())
                }
                RelocTarget::Chunk(i) => {
                    let cid = chunks
                        .get(*i as usize)
                        .ok_or_else(|| anyhow!("a relocation to a missing chunk"))?;
                    ModuleRelocTarget::user(0, cid.as_u32())
                }
                RelocTarget::LibCall(lc) => {
                    if resolve_libcall(*lc).is_none() {
                        bail!("unresolved libcall {lc:?}");
                    }
                    ModuleRelocTarget::LibCall(*lc)
                }
                RelocTarget::Const(i) => {
                    let did = consts
                        .get(*i as usize)
                        .ok_or_else(|| anyhow!("a relocation to a missing constant"))?;
                    ModuleRelocTarget::user(1, did.as_u32())
                }
            };
            relocs.push(ModuleReloc {
                offset: r.offset,
                kind: r.kind,
                name,
                addend: r.addend,
            });
        }
        if veneers
            .checked_mul(VENEER_SIZE)
            .and_then(|v| rec.bytes.len().checked_add(v))
            .is_none()
        {
            bail!("record `{}` allocation size overflow", rec.label);
        }
        match self.module.define_function_bytes(id, rec.align, &rec.bytes, &relocs) {
            Ok(()) => {
                if !relocs.is_empty() {
                    pending.push((id, rec.bytes.len(), relocs));
                }
                Ok(())
            }
            Err(ModuleError::Allocation { err })
                if err.get_ref().is_some_and(|e| e.is::<ArenaExhausted>()) =>
            {
                Err(ArenaExhausted.into())
            }
            Err(e) => Err(e.into()),
        }
    }
}

/// Push the kernel's parameter `AbiParam`s onto `sig` in the order
/// [`KernelSig::abi_params`] gives: the context words, then a
/// `(disc, payload)` pair per parameter.
fn push_abi_params(sig: &mut Signature, kernel: &KernelSig) {
    for _ in 0..kernel_abi::CTX_WIRE_SLOTS {
        sig.params.push(AbiParam::new(types::I64));
    }
    for d in kernel.abi_params() {
        sig.params.push(AbiParam::new(types::I64)); // disc
        sig.params.push(AbiParam::new(local_payload_ty(LocalKind::of_param(d.kind))));
    }
}

/// Push the return `AbiParam`s onto `sig`: every kernel returns the
/// `(disc, payload)` Value pair, a null one the NULL disc and no payload.
fn push_abi_returns(sig: &mut Signature, kernel: &KernelSig) -> Result<()> {
    if kernel_abi::abi_kind(&kernel.return_type).is_none() {
        bail!("kernel return type {} has no ABI kind", Brief(&kernel.return_type))
    }
    sig.returns.push(AbiParam::new(types::I64)); // disc
    sig.returns.push(AbiParam::new(types::I64)); // payload
    Ok(())
}

/// A callee kernel's own signature.
pub(super) fn kernel_signature(
    isa: &dyn TargetIsa,
    kernel: &KernelSig,
) -> Result<Signature> {
    let mut sig = Signature::new(isa.default_call_conv());
    push_abi_params(&mut sig, kernel);
    push_abi_returns(&mut sig, kernel)?;
    Ok(sig)
}

/// A region parent kernel's signature: only the context wire slots (its inputs
/// are loaded from wire slot 3's region input array).
pub(super) fn parent_signature(
    isa: &dyn TargetIsa,
    kernel: &KernelSig,
) -> Result<Signature> {
    let mut sig = Signature::new(isa.default_call_conv());
    for _ in 0..kernel_abi::CTX_WIRE_SLOTS {
        sig.params.push(AbiParam::new(types::I64));
    }
    push_abi_returns(&mut sig, kernel)?;
    Ok(sig)
}

/// Print the CLIF to stderr when `GRAPHIX_DUMP_CLIF` is set.
fn maybe_dump_clif(func: &Function, label: &str) {
    if crate::dbgenv::graphix_dump_clif() {
        eprintln!(";; clif {label}\n{}", func.display());
    }
}
