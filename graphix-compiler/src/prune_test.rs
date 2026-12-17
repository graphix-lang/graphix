use super::*;

fn reader(boundary: &BoundaryRef) -> Reader {
    Reader {
        root: ExprId::new(),
        boundary: Some(boundary.clone()),
        late: true,
        read: None,
    }
}

/// Whether a walk inside `at` passed `r`, climbing one boundary a step.
fn passed_linearly(r: &Reader, at: Option<&BoundaryRef>, cycle: u64) -> bool {
    let mut b = r.boundary.as_ref();
    while let Some(x) = b {
        if x.visited(cycle) {
            let mut w = at;
            while let Some(y) = w {
                if y == x {
                    return false;
                }
                w = y.0.parent.as_ref();
            }
            return true;
        }
        b = x.0.parent.as_ref();
    }
    false
}

/// The steps `f` climbs.
fn steps(f: impl FnOnce()) -> usize {
    let before = STEPS.with(|s| s.get());
    f();
    STEPS.with(|s| s.get()) - before
}

/// A chain of `n` boundaries below `top`, innermost last.
fn chain(top: Option<BoundaryRef>, n: usize) -> Vec<BoundaryRef> {
    let mut v: Vec<BoundaryRef> = Vec::with_capacity(n);
    for _ in 0..n {
        let parent = v.last().cloned().or_else(|| top.clone());
        v.push(BoundaryRef::new(parent))
    }
    v
}

/// The steps one judgment may climb at depth `n`.
fn bound(n: usize) -> usize {
    8 * (usize::BITS - n.leading_zeros()) as usize + 8
}

/// A reader in the boundary the walk is inside is passed once it read
/// in the cycle, and ahead before.
#[test]
fn a_reader_in_the_walks_boundary_is_passed_once_it_read() {
    let cycle = 7;
    let stmt = BoundaryRef::new(None);
    stmt.visit(cycle);
    let block = BoundaryRef::new(Some(stmt.clone()));
    block.visit(cycle);
    let read = ReadStamp::default();
    let r = Reader {
        root: ExprId::new(),
        boundary: Some(stmt),
        late: true,
        read: Some(read.clone()),
    };
    assert!(!r.passed_by(Some(&block), cycle));
    read.read(cycle - 1);
    assert!(!r.passed_by(Some(&block), cycle));
    read.read(cycle);
    assert!(r.passed_by(Some(&block), cycle));
}

/// A recursion `n` deep whose level `k` fires once while the walk is
/// inside it, read at the far end of a chain hanging below the last
/// level, which the walk has not reached.
#[test]
fn a_fire_a_level_read_deep_ahead_costs_the_log_of_the_depth() {
    let (cycle, n) = (7, 2000);
    let levels = chain(None, n);
    let below = chain(levels.last().cloned(), n);
    let mut climbed = 0;
    for k in 0..n {
        levels[k].visit(cycle);
        let r = reader(&below[n - 1 - k]);
        climbed += steps(|| assert!(!r.passed_by(Some(&levels[k]), cycle)));
    }
    assert!(climbed <= n * bound(2 * n), "climbed {climbed}");
}

/// A recursion `n` deep whose level `k` fires once while the walk is
/// inside it, read in a statement of the outermost body: one the walk
/// has not reached (ahead), and one it reached and left (passed).
#[test]
fn a_fire_a_level_read_at_the_top_costs_the_log_of_the_depth() {
    let (cycle, n) = (7, 2000);
    let body = BoundaryRef::new(None);
    body.visit(cycle);
    let before = BoundaryRef::new(Some(body.clone()));
    before.visit(cycle);
    let after = BoundaryRef::new(Some(body.clone()));
    let levels = chain(Some(body.clone()), n);
    let mut climbed = 0;
    for k in 0..n {
        levels[k].visit(cycle);
        let at = Some(&levels[k]);
        climbed += steps(|| {
            assert!(!reader(&after).passed_by(at, cycle));
            assert!(reader(&before).passed_by(at, cycle));
        });
    }
    assert!(climbed <= 2 * n * bound(n + 1), "climbed {climbed}");
}

/// Every verdict is the one climbing a boundary a step gives, over
/// trees of random shape, each cycle's visits closed upward as a
/// walk's are.
#[test]
fn verdicts_are_those_of_climbing_a_step_at_a_time() {
    let mut seed: u64 = 0x2545_f491_4f6c_dd1d;
    let mut rand = move |n: usize| {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
        (seed >> 33) as usize % n
    };
    for cycle in 1..300 {
        let mut all: Vec<BoundaryRef> = Vec::new();
        for _ in 0..1 + rand(80) {
            let parent = match rand(all.len() + 1) {
                0 => None,
                i => Some(all[i - 1].clone()),
            };
            let b = BoundaryRef::new(parent);
            if b.0.parent.as_ref().is_none_or(|p| p.visited(cycle)) && rand(3) != 0 {
                b.visit(cycle)
            }
            all.push(b)
        }
        let visited: Vec<&BoundaryRef> =
            all.iter().filter(|b| b.visited(cycle)).collect();
        let at = match rand(visited.len() + 1) {
            0 => None,
            i => Some(visited[i - 1].clone()),
        };
        for _ in 0..all.len() {
            let r = reader(&all[rand(all.len())]);
            assert_eq!(
                r.passed_by(at.as_ref(), cycle),
                passed_linearly(&r, at.as_ref(), cycle)
            );
        }
    }
}

#[test]
fn dormant_boundary_stops_mark_climb() {
    let root = BoundaryRef::new(None);
    let arm = BoundaryRef::new(Some(root.clone()));
    let inner = BoundaryRef::new(Some(arm.clone()));
    arm.set_dormant(true);
    inner.mark(1);
    assert!(inner.marked(1));
    assert!(arm.marked(1));
    assert!(!root.marked(1));
    arm.set_dormant(false);
    inner.mark(2);
    assert!(inner.marked(2));
    assert!(arm.marked(2));
    assert!(root.marked(2));
}
