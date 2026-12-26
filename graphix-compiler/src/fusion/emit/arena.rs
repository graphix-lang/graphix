//! The memory a JIT generation installs into: one reservation of address
//! space, committed a page run at a time as the module allocates.

use anyhow::anyhow;
use cranelift_jit::{BranchProtection, JITMemoryKind, JITMemoryProvider};
use cranelift_module::{ModuleError, ModuleResult};
use region::Protection;
use std::{
    io,
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
};
use wasmtime_internal_jit_icache_coherence::{clear_cache, pipeline_flush_mt};

pub(super) use os::write_guard;

/// Per-thread W^X nesting state for Apple Silicon `MAP_JIT` arenas.
#[cfg(any(test, all(target_os = "macos", target_arch = "aarch64")))]
#[derive(Debug, Default)]
struct ProtectState {
    write_depth: usize,
    exec_depth: usize,
}

#[cfg(any(test, all(target_os = "macos", target_arch = "aarch64")))]
impl ProtectState {
    fn want_protect(&self) -> bool {
        self.write_depth == 0 || self.exec_depth > 0
    }

    fn transition(&mut self, update: impl FnOnce(&mut Self)) -> Option<bool> {
        let before = self.want_protect();
        update(self);
        let after = self.want_protect();
        (before != after).then_some(after)
    }

    fn enter_write(&mut self) -> Option<bool> {
        self.transition(|s| s.write_depth += 1)
    }

    fn exit_write(&mut self) -> Option<bool> {
        self.transition(|s| s.write_depth -= 1)
    }

    fn enter_exec(&mut self) -> Option<bool> {
        self.transition(|s| s.exec_depth += 1)
    }

    fn exit_exec(&mut self) -> Option<bool> {
        self.transition(|s| s.exec_depth -= 1)
    }
}

fn icache(e: impl std::fmt::Display) -> ModuleError {
    ModuleError::Backend(anyhow!("jit icache: {e}"))
}

fn checked_align_up(n: usize, align: usize) -> Option<usize> {
    n.checked_add(align - 1).map(|v| v & !(align - 1))
}

fn align_up(n: usize, align: usize) -> usize {
    checked_align_up(n, align).expect("align_up overflow")
}

/// Pages that take one protection at finalization, `start` and `len` as
/// offsets into the arena, `used` bytes of them allocated.
struct Segment {
    start: usize,
    len: usize,
    used: usize,
    prot: Protection,
}

impl Segment {
    fn fits(&self, size: usize, align: usize) -> bool {
        checked_align_up(self.start + self.used, align)
            .and_then(|at| at.checked_add(size))
            .is_some_and(|end| end <= self.start + self.len)
    }

    fn bump(&mut self, size: usize, align: usize) -> usize {
        let at = align_up(self.start + self.used, align);
        self.used = at + size - self.start;
        at
    }
}

/// What an arena has committed, counted where its owners read it: its
/// generation's count, and its JIT's across every live generation.
#[derive(Clone)]
pub(super) struct Committed {
    pub(super) generation: Arc<AtomicUsize>,
    pub(super) jit: Arc<AtomicUsize>,
}

impl Committed {
    fn add(&self, n: usize) {
        self.generation.fetch_add(n, Ordering::Relaxed);
        self.jit.fetch_add(n, Ordering::Relaxed);
    }

    fn sub(&self, n: usize) {
        self.generation.fetch_sub(n, Ordering::Relaxed);
        self.jit.fetch_sub(n, Ordering::Relaxed);
    }
}

/// The arena has no room left for an allocation: the generation retires
/// and the install retries in a fresh one.
#[derive(Debug)]
pub(crate) struct ArenaExhausted;

impl std::fmt::Display for ArenaExhausted {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("the JIT code arena is exhausted")
    }
}

impl std::error::Error for ArenaExhausted {}

pub(super) struct Arena {
    /// None once freed.
    reservation: Option<os::Reservation>,
    size: usize,
    committed: usize,
    counted: Committed,
    /// The segments not finalized yet, in address order; the last one
    /// ends at `committed`. A finalized segment is never written again.
    open: Vec<Segment>,
}

impl Arena {
    pub(super) fn new(size: usize, counted: Committed) -> io::Result<Self> {
        let size = align_up(size, region::page::size());
        let reservation = Some(os::Reservation::new(size)?);
        Ok(Self { reservation, size, committed: 0, counted, open: Vec::new() })
    }

    fn release(&mut self) {
        self.open.clear();
        if self.reservation.take().is_some() {
            self.counted.sub(self.committed);
        }
    }
}

impl Drop for Arena {
    fn drop(&mut self) {
        self.release()
    }
}

impl JITMemoryProvider for Arena {
    fn allocate(
        &mut self,
        size: usize,
        align: u64,
        kind: JITMemoryKind,
    ) -> io::Result<*mut u8> {
        let page = region::page::size();
        let align = usize::try_from(align)
            .ok()
            .filter(|a| a.is_power_of_two() && *a <= page)
            .ok_or_else(|| {
                io::Error::other(format!("unsupported jit alignment {align}"))
            })?;
        let prot = match kind {
            JITMemoryKind::Executable => Protection::READ_EXECUTE,
            JITMemoryKind::Writable => Protection::READ_WRITE,
            JITMemoryKind::ReadOnly => Protection::READ,
        };
        let res = self
            .reservation
            .as_ref()
            .ok_or_else(|| io::Error::other("jit arena freed"))?;
        let i = match self.open.iter().position(|s| s.prot == prot && s.fits(size, align))
        {
            Some(i) => i,
            None => {
                let Some(grow) = checked_align_up(size, page) else {
                    return Err(io::Error::other(ArenaExhausted));
                };
                if grow > self.size - self.committed {
                    return Err(io::Error::other(ArenaExhausted));
                }
                // SAFETY: the run lies inside the reservation.
                unsafe { res.commit(res.base().add(self.committed), grow)? };
                match self.open.last_mut() {
                    Some(s) if s.prot == prot => s.len += grow,
                    _ => self.open.push(Segment {
                        start: self.committed,
                        len: grow,
                        used: 0,
                        prot,
                    }),
                }
                self.committed += grow;
                self.counted.add(grow);
                self.open.len() - 1
            }
        };
        let at = self.open[i].bump(size, align);
        // SAFETY: `at + size` lies inside a committed segment.
        Ok(unsafe { res.base().add(at) })
    }

    unsafe fn free_memory(&mut self) {
        self.release()
    }

    fn finalize(&mut self, branch_protection: BranchProtection) -> ModuleResult<()> {
        let backend = |e: io::Error| ModuleError::Backend(e.into());
        if let Some(res) = &self.reservation {
            let _exec = os::exec_guard();
            for s in self.open.drain(..) {
                // SAFETY: the segment is committed and inside the reservation.
                unsafe {
                    let ptr = res.base().add(s.start);
                    if s.prot == Protection::READ_EXECUTE {
                        clear_cache(ptr.cast(), s.len).map_err(icache)?;
                    }
                    res.protect(ptr, s.len, s.prot).map_err(backend)?;
                    if s.prot == Protection::READ_EXECUTE {
                        mark_bti(ptr, s.len, branch_protection).map_err(backend)?;
                    }
                }
            }
        }
        pipeline_flush_mt().map_err(icache)
    }
}

/// SAFETY: `[ptr, ptr + len)` is committed executable memory.
#[cfg(all(target_arch = "aarch64", target_os = "linux"))]
unsafe fn mark_bti(ptr: *mut u8, len: usize, bp: BranchProtection) -> io::Result<()> {
    const PROT_BTI: libc::c_int = 0x10;
    if bp == BranchProtection::BTI && std::arch::is_aarch64_feature_detected!("bti") {
        let prot = libc::PROT_EXEC | libc::PROT_READ | PROT_BTI;
        if unsafe { libc::mprotect(ptr.cast(), len, prot) } < 0 {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}

#[cfg(not(all(target_arch = "aarch64", target_os = "linux")))]
unsafe fn mark_bti(_: *mut u8, _: usize, _: BranchProtection) -> io::Result<()> {
    Ok(())
}

// XCR gemini for gemini: [risk/medium] `os::Reservation` and `Arena::finalize` replace
// `cranelift_jit`'s default memory provider with `region::alloc(len, Protection::NONE)`
// -> `region::protect(READ_WRITE)` -> `region::protect(READ_EXECUTE)` on all
// `#[cfg(not(windows))]` targets without `MAP_JIT` or `pthread_jit_write_protect_np`.
// On `aarch64-apple-darwin` (Apple Silicon macOS) under Hardened Runtime (required for
// signed/notarized macOS releases with `com.apple.security.cs.allow-jit`), transitioning
// an anonymous non-`MAP_JIT` mapping to `PROT_READ | PROT_EXEC` fails with `EACCES`,
// panicking in `Jit::install_or_panic` on the first fused kernel link. Needs a platform
// policy decision: (1) add a `cfg(all(target_os = "macos", target_arch = "aarch64"))`
// path using `MAP_JIT` + `pthread_jit_write_protect_np` (matching `cranelift_jit`'s
// `SystemMemoryProvider`), or (2) disable / fall back from JIT fusion on Apple Silicon
// macOS. Recommendation: (1). (fc-07)
// 2026-12-10 gemini: Eric ruled (2026-12-10, D87): Option 1 — implement
// cfg(all(target_os = "macos", target_arch = "aarch64")) MAP_JIT +
// pthread_jit_write_protect_np path in os::Reservation / Arena::finalize; katana can
// boot macOS to test before release.
// 2026-12-10 gemini: Implemented D87 Option 1: added cfg(all(target_os = "macos",
// target_arch = "aarch64")) MAP_JIT reservation + nested !Send WriteGuard/ExecGuard
// toggling pthread_jit_write_protect_np in arena.rs (acquired around Generation::install
// and switched to RX before clear_cache in Arena::finalize); unit pin:
// fusion::emit::arena::tests::jit_write_protect_state_nesting_and_exec_transitions
// (runtime verification on macOS Apple Silicon pending on katana before release).
// 2026-12-12 gemini: Reviewed 2026-12-12: macOS aarch64 MAP_JIT implementation looks
// sound by reading, but cfg(all(target_os = "macos", target_arch = "aarch64")) remains
// uncompiled and unpinned until tested on Apple Silicon (katana).
// 2026-12-26 claude: The macOS path compiles: on washu-chan `cargo check --target
// aarch64-apple-darwin -p graphix-compiler --tests` is clean at 6a73bd0a0 (psm needs
// clang as its assembler: CC_aarch64_apple_darwin=clang, SDKROOT=/). katana's soaks run
// Linux, so they cover the AArch64 code generation and the Linux arena, not this module.
// Still owed: the run. Eric will boot katana into macOS before release (2026-12-26). It
// needs one run of a fused program from a binary signed with the hardened runtime and
// com.apple.security.cs.allow-jit, the case this CR is about; an unsigned build does not
// exercise it.

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
mod os {
    use super::ProtectState;
    use region::Protection;
    use std::{cell::RefCell, io, marker::PhantomData, ptr};

    thread_local! {
        static PROTECT: RefCell<ProtectState> = const { RefCell::new(ProtectState {
            write_depth: 0,
            exec_depth: 0,
        }) };
    }

    fn apply_protect(enabled: Option<bool>) {
        if let Some(protect) = enabled {
            // SAFETY: caller verified `pthread_jit_write_protect_supported_np() != 0`.
            unsafe { libc::pthread_jit_write_protect_np(libc::c_int::from(protect)) };
        }
    }

    pub(in super::super) struct WriteGuard {
        supported: bool,
        _not_send: PhantomData<*mut ()>,
    }

    pub(in super::super) fn write_guard() -> WriteGuard {
        let supported = unsafe { libc::pthread_jit_write_protect_supported_np() != 0 };
        if supported {
            PROTECT.with(|p| apply_protect(p.borrow_mut().enter_write()));
        }
        WriteGuard { supported, _not_send: PhantomData }
    }

    impl Drop for WriteGuard {
        fn drop(&mut self) {
            if self.supported {
                PROTECT.with(|p| apply_protect(p.borrow_mut().exit_write()));
            }
        }
    }

    pub(super) struct ExecGuard {
        supported: bool,
        _not_send: PhantomData<*mut ()>,
    }

    pub(super) fn exec_guard() -> ExecGuard {
        let supported = unsafe { libc::pthread_jit_write_protect_supported_np() != 0 };
        if supported {
            PROTECT.with(|p| apply_protect(p.borrow_mut().enter_exec()));
        }
        ExecGuard { supported, _not_send: PhantomData }
    }

    impl Drop for ExecGuard {
        fn drop(&mut self) {
            if self.supported {
                PROTECT.with(|p| apply_protect(p.borrow_mut().exit_exec()));
            }
        }
    }

    pub(super) struct Reservation {
        ptr: *mut u8,
        len: usize,
    }

    // SAFETY: the mapping belongs to no thread; per-thread W^X is enforced by
    // hardware APRR via `pthread_jit_write_protect_np`.
    unsafe impl Send for Reservation {}

    impl Reservation {
        pub(super) fn new(len: usize) -> io::Result<Self> {
            let prot = libc::PROT_READ | libc::PROT_WRITE | libc::PROT_EXEC;
            let flags = libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_JIT;
            let p = unsafe { libc::mmap(ptr::null_mut(), len, prot, flags, -1, 0) };
            match p == libc::MAP_FAILED {
                true => Err(io::Error::last_os_error()),
                false => Ok(Self { ptr: p.cast(), len }),
            }
        }

        pub(super) fn base(&self) -> *mut u8 {
            self.ptr
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn commit(&self, _at: *mut u8, _len: usize) -> io::Result<()> {
            Ok(())
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn protect(
            &self,
            _at: *mut u8,
            _len: usize,
            _prot: Protection,
        ) -> io::Result<()> {
            Ok(())
        }
    }

    impl Drop for Reservation {
        fn drop(&mut self) {
            unsafe { libc::munmap(self.ptr.cast(), self.len) };
        }
    }
}

#[cfg(all(not(windows), not(all(target_os = "macos", target_arch = "aarch64"))))]
mod os {
    use region::Protection;
    use std::io;

    pub(in super::super) struct WriteGuard;

    pub(in super::super) fn write_guard() -> WriteGuard {
        WriteGuard
    }

    pub(super) struct ExecGuard;

    pub(super) fn exec_guard() -> ExecGuard {
        ExecGuard
    }

    pub(super) struct Reservation(region::Allocation);

    // SAFETY: the mapping belongs to no thread.
    unsafe impl Send for Reservation {}

    impl Reservation {
        pub(super) fn new(len: usize) -> io::Result<Self> {
            region::alloc(len, Protection::NONE).map(Self).map_err(io::Error::from)
        }

        pub(super) fn base(&self) -> *mut u8 {
            self.0.as_ptr::<u8>().cast_mut()
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn commit(&self, at: *mut u8, len: usize) -> io::Result<()> {
            unsafe { region::protect(at, len, Protection::READ_WRITE) }
                .map_err(io::Error::from)
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn protect(
            &self,
            at: *mut u8,
            len: usize,
            prot: Protection,
        ) -> io::Result<()> {
            unsafe { region::protect(at, len, prot) }.map_err(io::Error::from)
        }
    }
}

#[cfg(windows)]
mod os {
    use region::Protection;
    use std::{io, ptr};
    use windows_sys::Win32::System::Memory::{
        MEM_COMMIT, MEM_RELEASE, MEM_RESERVE, PAGE_NOACCESS, PAGE_READWRITE,
        VirtualAlloc, VirtualFree,
    };

    pub(in super::super) struct WriteGuard;

    pub(in super::super) fn write_guard() -> WriteGuard {
        WriteGuard
    }

    pub(super) struct ExecGuard;

    pub(super) fn exec_guard() -> ExecGuard {
        ExecGuard
    }

    pub(super) struct Reservation(*mut u8);

    // SAFETY: the mapping belongs to no thread.
    unsafe impl Send for Reservation {}

    impl Reservation {
        pub(super) fn new(len: usize) -> io::Result<Self> {
            let p = unsafe { VirtualAlloc(ptr::null(), len, MEM_RESERVE, PAGE_NOACCESS) };
            match p.is_null() {
                true => Err(io::Error::last_os_error()),
                false => Ok(Self(p.cast())),
            }
        }

        pub(super) fn base(&self) -> *mut u8 {
            self.0
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn commit(&self, at: *mut u8, len: usize) -> io::Result<()> {
            let p = unsafe { VirtualAlloc(at.cast(), len, MEM_COMMIT, PAGE_READWRITE) };
            match p.is_null() {
                true => Err(io::Error::last_os_error()),
                false => Ok(()),
            }
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn protect(
            &self,
            at: *mut u8,
            len: usize,
            prot: Protection,
        ) -> io::Result<()> {
            unsafe { region::protect(at, len, prot) }.map_err(io::Error::from)
        }
    }

    impl Drop for Reservation {
        fn drop(&mut self) {
            unsafe { VirtualFree(self.0.cast(), 0, MEM_RELEASE) };
        }
    }
}

#[cfg(test)]
#[path = "arena_test.rs"]
mod test;
