use super::*;

fn map(kvs: &[(u32, u32)]) -> TrackedMap<u32, u32> {
    let mut m = TrackedMap::default();
    for (k, v) in kvs {
        m.insert(*k, *v);
    }
    m
}

fn entries(m: &TrackedMap<u32, u32>) -> Vec<(u32, u32)> {
    let mut v: Vec<_> = m.iter().map(|(k, v)| (*k, *v)).collect();
    v.sort();
    v
}

/// The parent unwritten since the fork takes the fork's whole map.
#[test]
fn join_into_an_unwritten_parent() {
    let mut parent = map(&[(1, 1), (2, 2)]);
    let mut fork = parent.fork();
    fork.insert(3, 3);
    fork.remove(&1);
    parent.join(fork);
    assert_eq!(entries(&parent), [(2, 2), (3, 3)]);
}

/// A parent written since the fork takes the fork's writes, removes
/// included, and keeps its own.
#[test]
fn join_into_a_written_parent() {
    let mut parent = map(&[(1, 1), (2, 2)]);
    let mut fork = parent.fork();
    fork.insert(3, 3);
    fork.remove(&1);
    parent.insert(4, 4);
    parent.join(fork);
    assert_eq!(entries(&parent), [(2, 2), (3, 3), (4, 4)]);
}

/// A sibling's write to a key another sibling also wrote is reported,
/// never replaced unseen.
#[test]
#[cfg(debug_assertions)]
#[should_panic(expected = "would replace a write made since the fork")]
fn join_reports_a_conflicting_write() {
    let mut parent = map(&[(1, 1)]);
    let mut a = parent.fork();
    let mut b = parent.fork();
    a.insert(2, 2);
    b.insert(2, 3);
    parent.join(a);
    parent.join(b);
}

/// A set's join checks a fork's writes as a map's does: here one
/// sibling removes a key the other inserted since the fork.
#[test]
#[cfg(debug_assertions)]
#[should_panic(expected = "would replace a write made since the fork")]
fn set_join_reports_a_conflicting_write() {
    let mut parent = TrackedSet::default();
    parent.insert(1u32);
    let mut a = parent.fork();
    let mut b = parent.fork();
    a.insert(2);
    b.insert(2);
    b.remove(&2);
    parent.join(a);
    parent.join(b);
}

/// Siblings forked together each bring back their own writes.
#[test]
fn join_siblings() {
    let mut parent = map(&[(1, 1)]);
    let mut a = parent.fork();
    let mut b = parent.fork();
    a.insert(2, 2);
    b.insert(3, 3);
    b.remove(&1);
    parent.join(a);
    parent.join(b);
    assert_eq!(entries(&parent), [(2, 2), (3, 3)]);
}

/// A fork of a fork joins into its fork, which carries the writes on
/// to the parent as its own.
#[test]
fn join_a_fork_of_a_fork() {
    let mut parent = map(&[(1, 1)]);
    let mut outer = parent.fork();
    let mut inner = outer.fork();
    inner.insert(2, 2);
    outer.insert(3, 3);
    outer.join(inner);
    parent.insert(4, 4);
    parent.join(outer);
    assert_eq!(entries(&parent), [(1, 1), (2, 2), (3, 3), (4, 4)]);
}

/// A fork that wrote nothing changes nothing.
#[test]
fn join_an_idle_fork() {
    let mut parent = map(&[(1, 1)]);
    let fork = parent.fork();
    parent.insert(2, 2);
    parent.join(fork);
    assert_eq!(entries(&parent), [(1, 1), (2, 2)]);
}

#[test]
fn join_with_merges_conflicting_writes_deduping_touched_keys() {
    let mut parent = map(&[(1, 1), (2, 0b001)]);
    let mut a = parent.fork();
    let mut b = parent.fork();
    a.insert(2, 0b011);
    a.remove(&1);
    b.insert(2, 0b101);
    b.insert(2, 0b101);
    b.insert(3, 9);
    let mut calls = 0usize;
    parent.join_with(a, |l, r| {
        calls += 1;
        Some(l.copied().unwrap_or(0) | r.copied().unwrap_or(0))
    });
    assert_eq!(calls, 0);
    parent.join_with(b, |l, r| {
        calls += 1;
        Some(l.copied().unwrap_or(0) | r.copied().unwrap_or(0))
    });
    assert_eq!(calls, 1);
    assert_eq!(entries(&parent), [(2, 0b111), (3, 9)]);
}
