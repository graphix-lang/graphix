//! The per-context JIT pipeline: an [`Emission`] emits a region's
//! bodies against its own id table ([`Names`]) and caches them
//! ([`Caches`]); at a link [`Jit`] compiles each to a [`BodyRecord`] and
//! installs the region's wrapper record into the current module
//! [`Generation`], cold and warm alike; [`WrappedKernel`] and the
//! wrapper-seam value packing ([`pack_value_to_u64`]).

use super::lower::OwnCall;
use crate::{
    BindId, Node,
    env::Env,
    expr::ExprId,
    fusion::{
        CalleeBody, FusionCtx, LambdaCallInfo, LambdaSites, Loops,
        emit_helpers::all_helpers,
        kernel_abi::{self, KernelKey, KernelSig, PrimType},
        lowering::{BuiltinCallSiteInfo, RegionCapture, RegionLayout},
    },
    image::ImageBuf,
    profile::{self, Phase},
    typ::{AbstractId, Brief},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context as AnyContext, Result, anyhow, bail};
use compact_str::{CompactString, format_compact};
use cranelift_codegen::{
    Context,
    binemit::Reloc,
    control::ControlPlane,
    ir::{
        AbiParam, ExtFuncData, ExternalName, FuncRef, Function, GlobalValue,
        GlobalValueData, InstBuilder, LibCall, MemFlagsData, Signature, UserExternalName,
        UserExternalNameRef, UserFuncName, Value as ClifValue, immediates::Imm64, types,
    },
    isa::{CallConv, OwnedTargetIsa, TargetIsa},
    settings::{self, Configurable},
};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{
    DataId, FuncId, Linkage, Module, ModuleError, ModuleReloc, ModuleRelocTarget,
    default_libcall_names,
};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::{Typ, Value};
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::RefCell,
    collections::BTreeMap,
    mem::ManuallyDrop,
    ptr,
    sync::{
        Arc as SArc, LazyLock, OnceLock, Weak,
        atomic::{AtomicPtr, AtomicUsize, Ordering},
    },
};
use triomphe::Arc;

use super::{
    abi::{LocalKind, local_payload_ty},
    arena::{self, Arena, ArenaExhausted, Committed},
    body::{BodyRole, BodySource, BodySpec, ErasedLoops, NodeBodyEmitter},
    lower::{
        Callees, EmittedBody, HelperFuncIds, KernelFns, SiteLayout, compile_into_function,
    },
    record::{
        BodyRecord, EmitConst, KernelConst, RecordKind, RecordReloc, RelocTarget,
        SymbolTable, record_decode, record_encode, reloc_width,
    },
};

/// The code and data of one JIT module, owned jointly by the
/// [`Generation`] installing into it and every [`WrappedKernel`] it
/// produced. The generation parks its module here when it drops; the
/// last owner frees it.
struct CodeOwner(Mutex<Option<JITModule>>);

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
struct Compiled {
    bytes: Box<[u8]>,
    align: u64,
    relocs: Vec<ModuleReloc>,
}

/// The host ISA every module compiles for.
pub(super) fn host_isa() -> Result<OwnedTargetIsa> {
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
fn trampoline_signature(isa: &dyn TargetIsa) -> Signature {
    let ptr_ty = isa.pointer_type();
    let mut sig = Signature::new(isa.default_call_conv());
    sig.params.push(AbiParam::new(ptr_ty));
    sig.params.push(AbiParam::new(ptr_ty));
    sig
}

/// The `(frame, lo, hi, out)` signature of an outlined loop's chunk
/// (`fusion::par_loop`).
pub(super) fn chunk_signature(call_conv: CallConv) -> Signature {
    let mut sig = Signature::new(call_conv);
    for _ in 0..4 {
        sig.params.push(AbiParam::new(types::I64));
    }
    sig
}

/// An outlined loop of a body being emitted: its function and the
/// constants its code names.
pub(super) struct ChunkFn {
    pub(super) id: FuncId,
    pub(super) func: Function,
    pub(super) consts: Vec<EmitConst>,
}

/// What a body's CLIF names (kernel bodies, thunks, wrappers, the
/// runtime helpers and constants) by ids of this table alone. Nothing
/// named here is ever defined: a record names its targets symbolically,
/// and installing it mints the module's ids.
///
/// A compile task's table extends its fork's frozen one ([`Emission`]):
/// it mints ids from the base's next, and its join renumbers them.
#[derive(Default)]
pub(super) struct Names {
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
    pub(super) fn local(&mut self, sig: &Signature) -> FuncId {
        self.func(sig, true)
    }

    /// `id` as a callee of `func`, the body being built.
    pub(super) fn import_func(&self, id: FuncId, func: &mut Function) -> FuncRef {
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
    pub(super) fn import_data(id: DataId, func: &mut Function) -> GlobalValue {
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
enum Recorded {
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
pub(crate) struct Records(Arc<Mutex<BTreeMap<FuncId, Recorded>>>);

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
    isa: OwnedTargetIsa,
    helpers: HelperFuncIds,
    /// The helpers by their ids, for naming a relocation's target.
    helper_names: BTreeMap<FuncId, &'static str>,
    /// The table the helpers are declared in, every root's start.
    helper_table: Arc<Names>,
}

impl EmitShared {
    fn new() -> Result<Self> {
        let isa = host_isa()?;
        let mut names = Names::default();
        let helpers = HelperFuncIds::new(isa.default_call_conv(), |_, sig| {
            Ok(names.func(sig, false))
        })?;
        let helper_names = helpers.ids.iter().map(|(n, id)| (*id, *n)).collect();
        Ok(Self { isa, helpers, helper_names, helper_table: Arc::new(names) })
    }

    /// Name every relocation target symbolically: a helper, a recorded
    /// callee or its thunk (the callee entered in `callees`), the owner,
    /// the thunk, one of the owner's chunks, a libcall or one of the
    /// function's constants.
    fn record_relocs(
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
fn take_functions(pending: &mut [Pending]) -> Vec<(FuncId, Function)> {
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
const STACK: usize = 8 << 20;

/// Compile every function in `work` on as many threads as there is work
/// for, up to the runtime's evaluation workers; the results are in
/// `work`'s order whatever the threads did.
fn backend_all(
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
struct Generation {
    module: ManuallyDrop<JITModule>,
    code: Arc<CodeOwner>,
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
    loaded: BTreeMap<usize, (Installed, Arc<BodyRecord>)>,
    /// The code bytes of the records in `loaded`.
    live: usize,
    /// What the arena has committed.
    committed: SArc<AtomicUsize>,
}

/// A record's function in a module, and its spill thunk's when it has
/// one.
#[derive(Clone, Copy)]
struct Installed {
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
static RELOCATE_EVERY: LazyLock<bool> =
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
const fn arena_limits(aarch64: bool) -> (usize, usize) {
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
const JIT_ARENA_MAX: usize = arena_limits(cfg!(target_arch = "aarch64")).1;

/// The arenas fresh generations reserve from `first`, each twice the last
/// up to and including `max`.
fn arena_sizes_up_to(first: usize, max: usize) -> impl Iterator<Item = usize> {
    std::iter::successors(Some(first), move |&a| {
        (a < max).then(|| a.saturating_mul(2).min(max))
    })
}

/// The arenas the fresh generations an install tries reserve, from
/// `first`: each twice the last, up to and including [`JIT_ARENA_MAX`].
fn arena_sizes(first: usize) -> impl Iterator<Item = usize> {
    arena_sizes_up_to(first, JIT_ARENA_MAX)
}

/// The arena a generation reserves first: `GRAPHIX_JIT_ARENA` (bytes),
/// from a page to [`JIT_ARENA_MAX`]; any other value leaves the JIT
/// unbuildable.
static ARENA_SIZE: LazyLock<Result<usize, CompactString>> = LazyLock::new(|| {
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
    use std::os::raw::c_void;
    use windows_sys::Win32::System::LibraryLoader;
    const UCRTBASE: &[u8] = b"ucrtbase.dll\0";
    let c_str = std::ffi::CString::new(name).ok()?;
    let handles =
        [ptr::null_mut(), unsafe { LibraryLoader::GetModuleHandleA(UCRTBASE.as_ptr()) }];
    for handle in handles {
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
    fn new(isa: &OwnedTargetIsa, arena: usize, jit: &SArc<AtomicUsize>) -> Result<Self> {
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
            table.lock().get(name).map(|p| *p as *const u8)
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
    fn mostly_dead(&self) -> bool {
        let committed = self.committed.load(Ordering::Relaxed);
        committed >= RELOCATE_FLOOR && self.live * 4 < committed
    }

    /// Drop the records only this generation holds: no kernel, cache or
    /// caller's record reaches their code, and a record's callees go
    /// once it has.
    fn sweep(&mut self) {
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
    fn install(&mut self, wrappers: &[Arc<BodyRecord>]) -> Result<Vec<*const u8>> {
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
fn kernel_signature(isa: &dyn TargetIsa, kernel: &KernelSig) -> Result<Signature> {
    let mut sig = Signature::new(isa.default_call_conv());
    push_abi_params(&mut sig, kernel);
    push_abi_returns(&mut sig, kernel)?;
    Ok(sig)
}

/// A region parent kernel's signature: only the context wire slots (its inputs
/// are loaded from wire slot 3's region input array).
fn parent_signature(isa: &dyn TargetIsa, kernel: &KernelSig) -> Result<Signature> {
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

/// A region's entry point: placed when its pass links, moved by a
/// relocation at a cycle's start (`design/jit_memory.md`).
pub(crate) struct KernelEntry {
    /// The wrapper's code; null until the pass links.
    fn_ptr: AtomicPtr<u8>,
    /// The generation `fn_ptr` lives in, kept alive while it does.
    code: Mutex<Option<Arc<CodeOwner>>>,
    /// The wrapper's record, and through it the region's bodies: what an
    /// image writes for this kernel and a relocation installs.
    wrapper: OnceLock<Arc<BodyRecord>>,
}

impl KernelEntry {
    fn new() -> SArc<Self> {
        SArc::new(Self {
            fn_ptr: AtomicPtr::new(ptr::null_mut()),
            code: Mutex::new(None),
            wrapper: OnceLock::new(),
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

/// A function emitted and not yet compiled.
pub(crate) struct Pending {
    id: FuncId,
    func: Function,
    kernel: Arc<KernelSig>,
    of: PendingOf,
}

enum PendingOf {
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

    fn kernel(&self, key: &crate::fusion::KernelCacheKey) -> Option<&LambdaCallInfo> {
        self.kernels.get(key).map(|e| &e.info).or_else(|| self.base.as_ref()?.kernel(key))
    }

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
        (self.abstract_keys > 0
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
    attempt_kernels: Vec<crate::fusion::KernelCacheKey>,
}

impl Emission {
    pub(crate) fn new(shared: Arc<EmitShared>) -> Self {
        let names = Names::over(shared.helper_table.clone());
        let caches = Caches::default();
        Self {
            shared,
            names,
            caches,
            records: Some(Records::new()),
            pending: Vec::new(),
            builder_ctx: FunctionBuilderContext::new(),
            attempt_kernels: Vec::new(),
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
        } = fork;
        let first = names.first;
        let to = self.names.next();
        let Caches { base: _, by_kernel, kernels, .. } = caches;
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
            self.caches.by_kernel.insert(key, cached);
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
                    base.by_kernel.append(&mut self.caches.by_kernel);
                    let kernels = std::mem::take(&mut self.caches.kernels);
                    for (k, v) in kernels {
                        base.insert_kernel(k, v);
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

    // XCR gemini for gemini: [bug/high] `Emission::forget` evicts `caches.kernels`,
    // `caches.by_kernel`, `records`, and `names.funcs` only when `dead` contains an
    // entry's own `LambdaId` or a `LambdaId` in `BodyPrint::resolutions`, never
    // evicting entries on a persistent function keyed by transient `QopCoverage`
    // handler ids, retired `AbstractId`s (`id.name().is_none()`), or per-region
    // `RegionLayout::Scoped` ids (which can never hit again after their region emits).
    // Under steady dynamic-module reloads or repeated REPL/embedder compiles calling a
    // persistent function through any of these keys, `Emission` retains every compiled
    // `BodyRecord`, `CachedKernel`, `CachedBody`, and symbol name without bound,
    // keeping `Arc::count(rec) > 1` so `Generation::sweep` cannot reclaim them and
    // `Generation::mostly_dead` relocation is blocked. Drop `RegionLayout::Scoped`
    // entries once their region emits (like parent records in `install_compiled`), and
    // evict cached entries referencing retired `AbstractId`s or deleted `QopCoverage`
    // handler `BindId`s during `Emission::forget` and reload cleanup. probe:
    // design/review-2026-12-12/repro/f-jit-emission-cache-leak.py (f-jit-03)
    // 2026-12-13 gemini: Emission::forget evicts RegionLayout::Scoped, retired
    // AbstractId (aid.name().is_none()), and dead QopCover::Handled handlers/tops;
    // pins
    // fusion::emit::jit::tests::emission_forget_evicts_scoped_retired_abstract_and_dead_handlers_and_rolls_back_attempts
    // and
    // lang::cr_w2d::f_jit_03_x_leaks_05_06_dynamic_reload_and_failed_attempts_bounded
    /// Forget the kernels of the definitions in `dead`, kernels whose
    /// resolutions name one, their bodies and their records. A cached body
    /// that calls one keeps its code in its record tree.
    pub(crate) fn forget(
        &mut self,
        dead: &IntSet<u64>,
        dead_handlers: &IntSet<BindId>,
        dead_tops: &IntSet<ExprId>,
        evict_scoped: bool,
    ) {
        self.thaw();
        debug_assert!(
            self.caches.base.is_none(),
            "forgetting while a fork holds a layer"
        );
        let caches = &mut self.caches;
        let check_scoped = evict_scoped && caches.scoped_count > 0;
        let check_abstract = caches.abstract_keys > 0;
        let check_handlers = !dead_handlers.is_empty() || !dead_tops.is_empty();
        if !dead.is_empty() || check_handlers || check_scoped || check_abstract {
            let mut evicted = false;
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
            if evicted {
                for entry in caches.kernels.values() {
                    kernels.remove(&kernel_abi::kernel_key(&entry.info.kernel));
                }
                let mut records = self.records.as_ref().map(|r| r.0.lock());
                caches.by_kernel.retain(|key, body| {
                    let gone = kernels.contains(key);
                    if gone && let Some(records) = records.as_mut() {
                        records.remove(&body.func_id);
                        records.remove(&body.thunk_id);
                    }
                    !gone
                });
                caches.rebuild_indices();
            }
        }
        // only a cached body or its thunk is named after its link
        let named: LPooled<AHashSet<u32>> = caches
            .by_kernel
            .values()
            .flat_map(|b| [b.func_id.as_u32(), b.thunk_id.as_u32()])
            .collect();
        self.names.funcs.retain(|id, _| named.contains(id));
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
    pub(crate) fn sweep(&mut self) {
        if let Some(g) = &mut self.generation {
            g.sweep();
            self.relocate |= g.mostly_dead();
        }
        self.entries.retain(|e| e.strong_count() > 0);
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
        let entry = KernelEntry::new();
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

/// Whether two bodies' site layouts size their callers' blocks alike.
fn same_layout(a: &Option<SiteLayout>, b: &Option<SiteLayout>) -> bool {
    match (a, b) {
        (Some(a), Some(b)) => {
            a.words == b.words
                && a.anchors.len() == b.anchors.len()
                && a.self_blocks.len() == b.self_blocks.len()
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
    let meets_abstract = super::super::lowering::meets_abstract(root, type_env);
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
                None => {
                    // A fresh entry of a failed callee would hand out an id
                    // that no record answers.
                    em.pending.truncate(mark);
                    for (key, _) in fresh.iter() {
                        em.caches.by_kernel.remove(key);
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
                em.caches.by_kernel.insert(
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
    let entry = KernelEntry::new();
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

/// Pack a scalar [`Value`] into a u64 slot as `prim`: signed ints
/// sign-extend, unsigned zero-extend, floats keep their bits. `None`
/// when `v` is not exactly a `prim`, which the caller reports as a
/// mismatch: a varint is not of any register prim (its type rides a
/// kernel as a Value), so a `Z32`/`Z64`/`V32`/`V64` is refused too.
pub fn pack_value_to_u64(v: &Value, prim: PrimType) -> Option<u64> {
    (PrimType::from_typ(Typ::get(v)) == Some(prim))
        .then(|| crate::tval::value_words(v)[1])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::typ::Type;
    use arcstr::literal;
    use cranelift_codegen::binemit::Reloc;
    use netidx_value::Typ;

    fn record(
        kind: RecordKind,
        target: Option<RelocTarget>,
        callees: Vec<Arc<BodyRecord>>,
    ) -> Arc<BodyRecord> {
        let relocs = target
            .into_iter()
            .map(|target| RecordReloc { offset: 0, kind: Reloc::Abs8, target, addend: 0 })
            .collect();
        let kernel = Arc::new(KernelSig {
            fn_name: literal!("t"),
            params: vec![],
            return_type: Type::Primitive(Typ::I64.into()),
            has_tail_loop: false,
            skipped_args: vec![],
            tail_invariant: vec![],
            site_block_words: Default::default(),
        });
        let bytes = vec![0u8; 16].into_boxed_slice();
        Arc::new(BodyRecord {
            kind,
            label: literal!("t"),
            bytes,
            align: 16,
            relocs,
            callees,
            kernel,
        })
    }

    #[test]
    fn exhaustion_tries_fresh_arenas_up_to_the_colocated_range() {
        assert_eq!(arena_sizes(JIT_ARENA_MAX).collect::<Vec<_>>(), [JIT_ARENA_MAX]);
        let (r_x64, max_x64) = arena_limits(false);
        assert_eq!(
            arena_sizes_up_to(r_x64, max_x64).collect::<Vec<_>>(),
            [r_x64, 2 * r_x64, 4 * r_x64, max_x64]
        );
        let (r_arm, max_arm) = arena_limits(true);
        assert_eq!(
            arena_sizes_up_to(r_arm, max_arm).collect::<Vec<_>>(),
            [r_arm, max_arm]
        );
    }

    #[test]
    fn aarch64_arena_limits_stay_within_bl_reach() {
        const BL_REACH: usize = 128 * 1024 * 1024;
        let (reserve, max) = arena_limits(true);
        assert!(reserve <= max);
        assert!(max <= BL_REACH);
        let align_up = |n: usize, page: usize| (n + page - 1) & !(page - 1);
        for page in [4 * 1024, 16 * 1024, 64 * 1024] {
            for sz in arena_sizes_up_to(reserve, max) {
                assert!(
                    align_up(sz, page) <= BL_REACH,
                    "size {sz} aligned to page {page} exceeds ±128 MiB BL reach"
                );
            }
            for n in [page, max - 1, max] {
                assert!(
                    align_up(n, page) <= BL_REACH,
                    "override {n} aligned to page {page} exceeds ±128 MiB BL reach"
                );
            }
        }
    }

    /// An allocation the arena refuses for a reason other than room
    /// reports that reason, and no fresh arena is tried for it.
    #[test]
    fn an_arena_refusal_is_not_exhaustion() {
        let mut jit = Jit::new().unwrap();
        let mut wrapper = record(RecordKind::Wrapper, None, vec![]);
        Arc::get_mut(&mut wrapper).unwrap().align = 1 << 30;
        let Err(e) = jit.install(&[wrapper]) else { panic!("the install succeeded") };
        assert!(!e.chain().any(|c| c.is::<ArenaExhausted>()), "{e:#}");
        assert!(format!("{e:#}").contains("unsupported jit alignment"), "{e:#}");
        assert_eq!(jit.retired(), 1);
    }

    /// An install that failed after defining a body's thunk, whose
    /// relocation names the body it never defined, leaves nothing a
    /// later install finalizes, even when no fresh generation can be
    /// reserved at once.
    #[test]
    fn no_install_goes_into_a_failed_generation() {
        let mut jit = Jit::new().unwrap();
        let reserve = jit.arena;
        jit.arena = 1 << 62;
        let thunk = record(RecordKind::Thunk, Some(RelocTarget::Owner), vec![]);
        let kind =
            RecordKind::Kernel { consts: vec![], thunk: Some(thunk), chunks: vec![] };
        let body = record(kind, Some(RelocTarget::Const(0)), vec![]);
        let failing = record(RecordKind::Wrapper, None, vec![body]);
        assert!(jit.install(&[failing]).is_err());
        let wrapper = record(RecordKind::Wrapper, None, vec![]);
        assert!(
            jit.install(&[wrapper.clone()]).is_err(),
            "a 2^62 byte arena was reserved"
        );
        jit.arena = reserve;
        let (ptrs, _) = jit.install(&[wrapper]).unwrap();
        assert!(!ptrs[0].is_null());
    }

    #[test]
    fn wrapped_kernel_decode_rejects_corrupt_kind_caps_and_layout_bounds() {
        use crate::{
            fusion::kernel_abi::{
                ActivationLayout, SelfBlock, SiteAnchor, SiteLeaf, SlotRoots,
            },
            image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        };

        let roundtrip = |state_words: u64,
                         capture_slots: u64,
                         anchors: &[SiteAnchor],
                         blocks: &[SelfBlock],
                         wrapper: &Arc<BodyRecord>|
         -> Result<(WrappedKernel, Arc<KernelSig>), PackError> {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                encode_varint(state_words, &mut buf);
                encode_varint(capture_slots, &mut buf);
                crate::image::slice_encode(anchors, &mut buf)?;
                crate::image::slice_encode(blocks, &mut buf)?;
                false.encode(&mut buf)?;
                record_encode(wrapper, &mut buf)
            })
            .expect("encode wrapped kernel");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let mut dec =
                ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder");
            let fusion = FusionCtx::new();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                WrappedKernel::image_decode(&fusion, &mut slice)
            })
        };

        let valid_wrapper = record(RecordKind::Wrapper, None, vec![]);
        let valid_layout = Arc::new(ActivationLayout {
            words: 4,
            slots: Box::from([0]),
            slot_roots: Box::from([SlotRoots { rel: 1, own_levels: 1 }]),
            anchors: Box::from([SiteAnchor {
                rel: 2,
                own_levels: 0,
                stamp: None,
                leaf: Some(Arc::new(SiteLeaf::keys())),
            }]),
            nested: Box::from([]),
        });
        let valid_anchor = SiteAnchor {
            rel: 0,
            own_levels: 1,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf {
                stride: 4,
                anchors: Arc::from_iter([]),
                self_blocks: Arc::from_iter([SelfBlock {
                    rel: 3,
                    stamp: Some(0),
                    layout: valid_layout.clone(),
                }]),
                key: Some(0),
            })),
        };
        let valid_block =
            SelfBlock { rel: 1, stamp: Some(0), layout: valid_layout.clone() };

        // Baseline valid wrapper and layout must decode cleanly.
        assert!(
            roundtrip(
                2,
                4,
                &[valid_anchor.clone()],
                &[valid_block.clone()],
                &valid_wrapper
            )
            .is_ok()
        );

        // Non-wrapper record kinds must be refused before any WrapperFn cast.
        for bad_kind in [
            RecordKind::Thunk,
            RecordKind::Chunk { consts: vec![] },
            RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![] },
        ] {
            let bad = record(bad_kind, None, vec![]);
            assert!(
                matches!(roundtrip(0, 0, &[], &[], &bad), Err(PackError::InvalidFormat)),
                "non-wrapper record kind must be rejected"
            );
        }

        // Uncapped state_words and capture_slots must be rejected without OOM.
        assert!(matches!(
            roundtrip(1 << 40, 0, &[], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            roundtrip(0, 1 << 40, &[], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));

        // OOB SiteAnchor::rel/stamp and SelfBlock::rel/stamp against state_words must fail at decode.
        assert!(matches!(
            roundtrip(
                1,
                0,
                &[SiteAnchor { rel: 1, own_levels: 0, stamp: None, leaf: None }],
                &[],
                &valid_wrapper
            ),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            roundtrip(
                1,
                0,
                &[SiteAnchor { rel: 0, own_levels: 0, stamp: Some(1), leaf: None }],
                &[],
                &valid_wrapper
            ),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            roundtrip(
                0,
                0,
                &[],
                &[SelfBlock { rel: 0, stamp: None, layout: valid_layout.clone() }],
                &valid_wrapper
            ),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            roundtrip(
                1,
                0,
                &[],
                &[SelfBlock { rel: 0, stamp: Some(1), layout: valid_layout.clone() }],
                &valid_wrapper
            ),
            Err(PackError::InvalidFormat)
        ));

        // Zero stride, OOB key, and OOB nested rels inside SiteLeaf must fail.
        let zero_stride = SiteAnchor {
            rel: 0,
            own_levels: 0,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf {
                stride: 0,
                anchors: Arc::from_iter([]),
                self_blocks: Arc::from_iter([]),
                key: None,
            })),
        };
        assert!(matches!(
            roundtrip(1, 0, &[zero_stride], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));
        let bad_key = SiteAnchor {
            rel: 0,
            own_levels: 0,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf {
                stride: 3,
                anchors: Arc::from_iter([]),
                self_blocks: Arc::from_iter([]),
                key: Some(1),
            })),
        };
        assert!(matches!(
            roundtrip(1, 0, &[bad_key], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));
        let bad_leaf_anchor = SiteAnchor {
            rel: 0,
            own_levels: 0,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf {
                stride: 2,
                anchors: Arc::from_iter([SiteAnchor {
                    rel: 2,
                    own_levels: 0,
                    stamp: None,
                    leaf: None,
                }]),
                self_blocks: Arc::from_iter([]),
                key: None,
            })),
        };
        assert!(matches!(
            roundtrip(1, 0, &[bad_leaf_anchor], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));
        let bad_leaf_stamp = SiteAnchor {
            rel: 0,
            own_levels: 0,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf {
                stride: 2,
                anchors: Arc::from_iter([]),
                self_blocks: Arc::from_iter([SelfBlock {
                    rel: 0,
                    stamp: Some(2),
                    layout: valid_layout.clone(),
                }]),
                key: None,
            })),
        };
        assert!(matches!(
            roundtrip(1, 0, &[bad_leaf_stamp], &[], &valid_wrapper),
            Err(PackError::InvalidFormat)
        ));
        let bad_layout = Arc::new(ActivationLayout {
            words: 1,
            slots: Box::from([1]),
            slot_roots: Box::from([]),
            anchors: Box::from([]),
            nested: Box::from([]),
        });
        assert!(matches!(
            roundtrip(
                1,
                0,
                &[],
                &[SelfBlock { rel: 0, stamp: None, layout: bad_layout }],
                &valid_wrapper
            ),
            Err(PackError::InvalidFormat)
        ));
    }

    #[test]
    fn relocation_validation_rejects_out_of_range_and_unresolved_relocs() {
        let mut jit = Jit::new().unwrap();
        let with_reloc = |r: RecordReloc| {
            let mut w = record(RecordKind::Wrapper, None, vec![]);
            Arc::get_mut(&mut w).unwrap().relocs = vec![r];
            w
        };
        let mut cases: Vec<(&str, Arc<BodyRecord>)> = vec![
            (
                "Abs8 underflow",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::Abs8,
                    target: RelocTarget::Owner,
                    addend: i64::MIN,
                }),
            ),
            (
                "unresolved LibCall",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::Abs8,
                    target: RelocTarget::LibCall(LibCall::Probestack),
                    addend: 0,
                }),
            ),
        ];
        if cfg!(target_pointer_width = "64") {
            cases.push((
                "Abs4 on 64-bit",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::Abs4,
                    target: RelocTarget::Owner,
                    addend: 0,
                }),
            ));
        }
        if cfg!(target_arch = "x86_64") {
            cases.push((
                "X86PCRel4 out of i32 range",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::X86PCRel4,
                    target: RelocTarget::Owner,
                    addend: i64::from(i32::MAX) + 4096,
                }),
            ));
            cases.push((
                "X86CallPCRel4 isize diff overflow",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::X86CallPCRel4,
                    target: RelocTarget::Owner,
                    addend: i64::MAX,
                }),
            ));
        }
        if cfg!(target_arch = "aarch64") {
            cases.push((
                "Aarch64AdrPrelPgHi21 out of i32 range",
                with_reloc(RecordReloc {
                    offset: 0,
                    kind: Reloc::Aarch64AdrPrelPgHi21,
                    target: RelocTarget::Owner,
                    addend: i64::from(i32::MAX) + 8192,
                }),
            ));
        }
        let mut empty = record(RecordKind::Wrapper, None, vec![]);
        Arc::get_mut(&mut empty).unwrap().bytes = Box::from([]);
        cases.push(("empty bytes", empty));

        for (label, bad) in cases {
            assert!(
                jit.install(&[bad]).is_err(),
                "{label}: invalid relocation or empty body must fail install cleanly"
            );
        }
        let ok = record(RecordKind::Wrapper, None, vec![]);
        let (ptrs, _) = jit.install(&[ok]).expect("valid install after rejections");
        assert!(!ptrs[0].is_null());
    }

    #[test]
    fn corrupt_record_hierarchy_and_large_layouts_are_rejected() {
        use crate::{
            fusion::kernel_abi::{
                ActivationLayout, MAX_STATE_WORDS, SelfBlock, SiteAnchor, SiteLeaf,
            },
            image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        };

        let roundtrip_rec =
            |rec: &Arc<BodyRecord>| -> Result<Arc<BodyRecord>, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || record_encode(rec, &mut buf)).unwrap();
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    record_decode(&mut slice)
                })
            };

        let kernel = record(
            RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![] },
            None,
            vec![],
        );
        let thunk = record(RecordKind::Thunk, None, vec![]);
        let chunk = record(RecordKind::Chunk { consts: vec![] }, None, vec![]);

        // Thunk with callees must be rejected.
        let bad_thunk = record(RecordKind::Thunk, None, vec![kernel.clone()]);
        assert!(matches!(roundtrip_rec(&bad_thunk), Err(PackError::InvalidFormat)));
        // Wrapper callee that is not a Kernel must be rejected.
        let bad_callee = record(RecordKind::Wrapper, None, vec![thunk.clone()]);
        assert!(matches!(roundtrip_rec(&bad_callee), Err(PackError::InvalidFormat)));
        // Kernel whose thunk is not a Thunk must be rejected.
        let bad_kernel_thunk = record(
            RecordKind::Kernel {
                consts: vec![],
                thunk: Some(chunk.clone()),
                chunks: vec![],
            },
            None,
            vec![],
        );
        assert!(matches!(
            roundtrip_rec(&bad_kernel_thunk),
            Err(PackError::InvalidFormat)
        ));
        // Kernel whose chunk is not a Chunk must be rejected.
        let bad_kernel_chunk = record(
            RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![thunk] },
            None,
            vec![],
        );
        assert!(matches!(
            roundtrip_rec(&bad_kernel_chunk),
            Err(PackError::InvalidFormat)
        ));

        // Oversized stride / words / site_block_words must be rejected.
        let mut leaf = Arc::new(SiteLeaf {
            stride: (MAX_STATE_WORDS as u32) + 1,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([]),
            key: None,
        });
        assert!(matches!(
            crate::fusion::kernel_abi::site_leaf_decode(&mut &[][..]),
            Err(_)
        ));
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || {
            crate::fusion::kernel_abi::site_leaf_encode(&leaf, &mut buf)
        })
        .unwrap();
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
        assert!(matches!(
            DecodeImage::with(&mut dec, || {
                crate::fusion::kernel_abi::site_leaf_decode(&mut &bytes[..body_len])
            }),
            Err(PackError::InvalidFormat)
        ));

        // Deeply nested SiteLeaf / ActivationLayout drops iteratively and roots_trees does not overflow.
        leaf = Arc::new(SiteLeaf {
            stride: 1,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([]),
            key: None,
        });
        for _ in 0..3_000 {
            let layout = Arc::new(ActivationLayout {
                words: 1,
                slots: Box::from([]),
                slot_roots: Box::from([]),
                anchors: Box::from([SiteAnchor {
                    rel: 0,
                    own_levels: 0,
                    stamp: None,
                    leaf: Some(leaf),
                }]),
                nested: Box::from([]),
            });
            leaf = Arc::new(SiteLeaf {
                stride: 1,
                anchors: Arc::from_iter([]),
                self_blocks: Arc::from_iter([SelfBlock { rel: 0, stamp: None, layout }]),
                key: None,
            });
        }
        let anchor = SiteAnchor { rel: 0, own_levels: 0, stamp: None, leaf: Some(leaf) };
        let _ = anchor.roots_trees();
        drop(anchor);
    }

    #[test]
    fn emission_forget_evicts_scoped_retired_abstract_and_dead_handlers_and_rolls_back_attempts()
     {
        use crate::{
            LambdaId,
            fusion::{
                KernelCacheKey,
                lowering::{
                    BodyPrint, CachedKernel, FnResolutions, QopCover, QopCoverage,
                },
                sig_from_params,
            },
            typ::{DefFnType, FnType, Type},
        };
        use arcstr::literal;
        use smallvec::smallvec;

        let jit = Jit::new().unwrap();
        let mut em = jit.emission();
        let mk_info = |name: &'static str| {
            Arc::new(CachedKernel {
                kernel: Arc::new(sig_from_params(
                    arcstr::ArcStr::from(name),
                    std::iter::empty(),
                    Type::Primitive(Typ::I64.into()),
                )),
                arg_types: Vec::new(),
                captures: Vec::new(),
                region_captures: Vec::new(),
                transitive_region_slots: Some(Arc::from_iter(std::iter::empty())),
                self_call: None,
                apply_sites: IntMap::default(),
            })
        };

        // 1. forget_attempt rolls back referenced, handlers, handler_tops, scoped_count, abstract_keys.
        em.attempt();
        let ab_id = LambdaId::new();
        let ab_callee = LambdaId::new();
        let ab_h = BindId::new();
        let ab_ht = ExprId::new();
        let ab_ot = ExprId::new();
        let mut ab_cov = QopCoverage::new();
        ab_cov.push(QopCover::Handled {
            handler: ab_h,
            handler_top: ab_ht,
            own_top: ab_ot,
        });
        let mut ab_res = FnResolutions::new();
        ab_res.push(ab_callee.inner());
        let ab_key: KernelCacheKey = (
            ab_id,
            Arc::new(DefFnType::from_filled(FnType::default())),
            BodyPrint::from_parts(ab_cov, ab_res),
            RegionLayout::Scoped(ExprId::new().inner()),
        );
        let pos = crate::SourcePosition::default();
        let ori = Arc::new(crate::expr::Origin::default());
        let dead_abs = AbstractId::declared(
            &crate::expr::ModPath::root(),
            "AbortedAbs",
            pos,
            &ori,
            None,
        );
        em.cache_kernel(ab_key.clone(), mk_info("aborted"), smallvec![dead_abs]);
        assert!(em.mentions_def(ab_id.inner()));
        assert!(em.mentions_def(ab_callee.inner()));
        assert!(em.mentions_handler(ab_h));
        assert!(em.mentions_top(ab_ht));
        assert!(em.mentions_top(ab_ot));
        em.forget_attempt();
        assert!(em.kernel(&ab_key).is_none());
        assert!(!em.mentions_def(ab_id.inner()));
        assert!(!em.mentions_def(ab_callee.inner()));
        assert!(!em.mentions_handler(ab_h));
        assert!(!em.mentions_top(ab_ht));
        assert!(!em.mentions_top(ab_ot));
        assert!(!em.has_transient_to_evict());

        // 2. Live Exact + live handler stays; Scoped, retired AbstractId, dead handler, dead top evict.
        let persistent = LambdaId::new();
        let live_h = BindId::new();
        let live_ht = ExprId::new();
        let live_ot = ExprId::new();
        let dead_h = BindId::new();
        let dead_ht = ExprId::new();
        let dead_ot = ExprId::new();
        let dead_top_h = BindId::new();
        let dead_top_ht = ExprId::new();
        let dead_top_ot = ExprId::new();

        let mk_key = |h: Option<(BindId, ExprId, ExprId)>, layout: RegionLayout| {
            let mut cov = QopCoverage::new();
            if let Some((handler, handler_top, own_top)) = h {
                cov.push(QopCover::Handled { handler, handler_top, own_top });
            }
            (
                persistent,
                Arc::new(DefFnType::from_filled(FnType::default())),
                BodyPrint::from_parts(cov, FnResolutions::new()),
                layout,
            )
        };
        let live_key = mk_key(Some((live_h, live_ht, live_ot)), RegionLayout::empty());
        let scoped_key = mk_key(None, RegionLayout::Scoped(ExprId::new().inner()));
        let abs_key =
            mk_key(None, RegionLayout::Exact(Arc::from_iter([(BindId::new(), 0u32)])));
        let dead_h_key = mk_key(Some((dead_h, dead_ht, dead_ot)), RegionLayout::empty());
        let dead_top_key =
            mk_key(Some((dead_top_h, dead_top_ht, dead_top_ot)), RegionLayout::empty());

        let mut env = crate::env::Env::default();
        let load_scope = crate::expr::ModPath::from(["dyn_mod"]);
        let load = crate::env::LoadToken::new(
            None,
            load_scope.clone(),
            literal!("/dyn_mod#1"),
            std::iter::empty(),
            BindId::new(),
        );
        env.lexical.load = env.lexical.load.with_own(load.clone());
        let _ = env
            .deftype_in_block(
                &load_scope,
                "RetiringAbs",
                Arc::from_iter([]),
                &crate::expr::TypeDefBody::Abstract(None),
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let def = env
            .lookup_typedef(&load_scope, &crate::expr::ModPath::from(["RetiringAbs"]))
            .unwrap()
            .unwrap();
        let retiring_abs = match def.typ() {
            Type::Abstract { id, .. } => *id,
            other => panic!("expected abstract type, got {other:?}"),
        };
        assert!(retiring_abs.name().is_some());
        em.cache_kernel(live_key.clone(), mk_info("live"), SmallVec::new());
        em.cache_kernel(scoped_key.clone(), mk_info("scoped"), SmallVec::new());
        em.cache_kernel(abs_key.clone(), mk_info("abs"), smallvec![retiring_abs]);
        em.cache_kernel(dead_h_key.clone(), mk_info("dead_h"), SmallVec::new());
        em.cache_kernel(dead_top_key.clone(), mk_info("dead_top"), SmallVec::new());
        em.attempt_kernels.clear();

        let _ = load.retire();
        assert!(retiring_abs.name().is_none());
        assert!(em.has_transient_to_evict());

        let mut dead_handlers = IntSet::default();
        dead_handlers.insert(dead_h);
        let mut dead_tops = IntSet::default();
        dead_tops.insert(dead_top_ot);
        em.forget(&IntSet::default(), &dead_handlers, &dead_tops, true);

        assert!(em.kernel(&live_key).is_some(), "live entry must remain cached");
        assert!(em.kernel(&scoped_key).is_none(), "Scoped entry must evict");
        assert!(em.kernel(&abs_key).is_none(), "retired AbstractId entry must evict");
        assert!(em.kernel(&dead_h_key).is_none(), "dead handler entry must evict");
        assert!(em.kernel(&dead_top_key).is_none(), "dead top entry must evict");
        assert!(!em.has_transient_to_evict());
    }
}
