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

    fn region_io(e: region::Error) -> io::Error {
        match e {
            region::Error::SystemCall(io) => io,
            other => io::Error::other(other),
        }
    }

    impl Reservation {
        pub(super) fn new(len: usize) -> io::Result<Self> {
            region::alloc(len, Protection::NONE).map(Self).map_err(region_io)
        }

        pub(super) fn base(&self) -> *mut u8 {
            self.0.as_ptr::<u8>().cast_mut()
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn commit(&self, at: *mut u8, len: usize) -> io::Result<()> {
            unsafe { region::protect(at, len, Protection::READ_WRITE) }.map_err(region_io)
        }

        /// SAFETY: `[at, at + len)` lies inside the reservation.
        pub(super) unsafe fn protect(
            &self,
            at: *mut u8,
            len: usize,
            prot: Protection,
        ) -> io::Result<()> {
            unsafe { region::protect(at, len, prot) }.map_err(region_io)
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

    fn region_io(e: region::Error) -> io::Error {
        match e {
            region::Error::SystemCall(io) => io,
            other => io::Error::other(other),
        }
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
            unsafe { region::protect(at, len, prot) }.map_err(region_io)
        }
    }

    impl Drop for Reservation {
        fn drop(&mut self) {
            unsafe { VirtualFree(self.0.cast(), 0, MEM_RELEASE) };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn counted() -> Committed {
        Committed { generation: Arc::default(), jit: Arc::default() }
    }

    #[test]
    fn released_memory_is_uncounted() {
        let c = counted();
        let mut arena = Arena::new(1 << 20, c.clone()).unwrap();
        arena.allocate(5000, 8, JITMemoryKind::Writable).unwrap();
        let page = region::page::size();
        assert_eq!(c.jit.load(Ordering::Relaxed), align_up(5000, page));
        drop(arena);
        assert_eq!(c.jit.load(Ordering::Relaxed), 0);
        assert_eq!(c.generation.load(Ordering::Relaxed), 0);
    }

    #[test]
    fn allocations_are_aligned_and_disjoint() {
        let mut arena = Arena::new(1 << 20, counted()).unwrap();
        let _write = write_guard();
        let mut last: Option<(usize, usize)> = None;
        for read_only in [false, true, false] {
            for log2 in 0..8 {
                let align = 1usize << log2;
                let kind = match read_only {
                    true => JITMemoryKind::ReadOnly,
                    false => JITMemoryKind::Writable,
                };
                let p = arena.allocate(37, align as u64, kind).unwrap() as usize;
                assert_eq!(p % align, 0);
                if let Some((q, n)) = last {
                    assert!(p >= q + n || p + 37 <= q, "allocations overlap");
                }
                // SAFETY: freshly allocated, writable until finalized.
                unsafe { std::ptr::write_bytes(p as *mut u8, 0xa5, 37) };
                last = Some((p, 37));
            }
        }
        arena.finalize(BranchProtection::None).unwrap();
    }

    #[test]
    fn jit_write_protect_state_nesting_and_exec_transitions() {
        let mut st = ProtectState::default();
        assert!(st.want_protect());
        // Exec guard outside any write guard is a no-op.
        assert_eq!(st.enter_exec(), None);
        assert_eq!(st.exit_exec(), None);
        // Nested write guards toggle off once and restore only when the last exits.
        assert_eq!(st.enter_write(), Some(false));
        assert_eq!(st.enter_write(), None);
        // Exec guard during finalize switches to RX before icache clear, then back to RW.
        assert_eq!(st.enter_exec(), Some(true));
        assert_eq!(st.exit_exec(), Some(false));
        assert_eq!(st.exit_write(), None);
        assert_eq!(st.exit_write(), Some(true));
        assert!(st.want_protect());
    }

    #[test]
    fn a_finalized_segment_is_never_written_again() {
        let mut arena = Arena::new(1 << 20, counted()).unwrap();
        let _write = write_guard();
        let a = arena.allocate(8, 8, JITMemoryKind::ReadOnly).unwrap();
        arena.finalize(BranchProtection::None).unwrap();
        let b = arena.allocate(8, 8, JITMemoryKind::ReadOnly).unwrap();
        assert!(b as usize >= a as usize + region::page::size());
        // SAFETY: `b` is writable until the next finalize; `a` is readable.
        unsafe {
            b.write(1);
            assert_eq!(a.read(), 0);
        }
    }

    #[test]
    fn an_allocation_past_the_reservation_fails() {
        let mut arena = Arena::new(1 << 20, counted()).unwrap();
        arena.allocate(900_000, 1, JITMemoryKind::Writable).unwrap();
        arena.allocate(200_000, 1, JITMemoryKind::Writable).unwrap_err();
        unsafe { arena.free_memory() };
        arena.allocate(1, 1, JITMemoryKind::Writable).unwrap_err();
    }

    /// Reserving commits nothing: sixty-four 256MB arenas charge the
    /// process for the pages they allocate only.
    #[cfg(windows)]
    #[test]
    fn a_reservation_commits_only_what_is_allocated() {
        use windows_sys::Win32::System::{
            ProcessStatus::{K32GetProcessMemoryInfo, PROCESS_MEMORY_COUNTERS_EX},
            Threading::GetCurrentProcess,
        };
        fn private_bytes() -> usize {
            let mut c: PROCESS_MEMORY_COUNTERS_EX = unsafe { std::mem::zeroed() };
            let size = std::mem::size_of_val(&c) as u32;
            let ok = unsafe {
                K32GetProcessMemoryInfo(GetCurrentProcess(), (&raw mut c).cast(), size)
            };
            assert_ne!(ok, 0, "{}", io::Error::last_os_error());
            c.PrivateUsage
        }
        let before = private_bytes();
        let mut arenas: Vec<Arena> =
            (0..64).map(|_| Arena::new(256 << 20, counted()).unwrap()).collect();
        for a in &mut arenas {
            a.allocate(4096, 16, JITMemoryKind::Executable).unwrap();
        }
        let grew = private_bytes().saturating_sub(before);
        assert!(grew < 16 << 20, "64 arenas committed {grew} bytes");
    }
}
