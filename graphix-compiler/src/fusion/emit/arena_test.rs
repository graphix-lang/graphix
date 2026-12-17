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
