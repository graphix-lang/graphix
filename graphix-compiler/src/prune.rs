//! Walk pruning (`design/walk_pruning.md`): the boundaries a cycle can
//! skip, and the readers a delivery marks.
use crate::expr::ExprId;
use std::{
    fmt,
    hash::{Hash, Hasher},
    sync::atomic::{AtomicBool, AtomicU64, Ordering::Relaxed},
};
use triomphe::Arc;

/// A subtree a cycle may skip: a statement, an instance body or a select
/// arm. Marked in a cycle when something its subtree reads is delivered;
/// a mark reaches every enclosing boundary unless a dormant boundary stops
/// the climb, so a clean boundary has no dirty non-dormant boundary inside
/// it.
pub struct Boundary {
    parent: Option<BoundaryRef>,
    /// An ancestor further up: the skew-binary jump pointers of Myers'
    /// random-access lists, so a climb to any ancestor takes logarithmic
    /// steps.
    jump: Option<BoundaryRef>,
    /// How many boundaries are around this one.
    depth: u32,
    /// The last cycle the boundary was marked in.
    stamp: AtomicU64,
    /// The last cycle a walk reached the boundary, skipped or not. A walk
    /// reaches a boundary only inside its parent, so the boundaries a
    /// cycle visited are closed upward.
    visited: AtomicU64,
    /// Whether this boundary is dormant (e.g. an untaken tracker-less body
    /// select arm): `mark` stamps it and stops climbing.
    dormant: AtomicBool,
}

/// A chain of parents is as long as a recursion is deep, so the last owner
/// unlinks it in a loop rather than dropping it recursively. A jump names
/// an ancestor its parent chain holds too, so dropping it first never drops
/// the ancestor.
impl Drop for Boundary {
    fn drop(&mut self) {
        drop(self.jump.take());
        let mut next = self.parent.take();
        while let Some(b) = next {
            next = match Arc::try_unwrap(b.0) {
                Ok(mut inner) => {
                    drop(inner.jump.take());
                    inner.parent.take()
                }
                Err(_) => None,
            };
        }
    }
}

#[derive(Clone)]
pub struct BoundaryRef(Arc<Boundary>);

impl BoundaryRef {
    /// A boundary inside `parent`, never marked yet.
    pub fn new(parent: Option<BoundaryRef>) -> Self {
        let (depth, jump) = match &parent {
            None => (0, None),
            Some(p) => {
                let jump = match &p.0.jump {
                    Some(j)
                        if let Some(jj) = &j.0.jump
                            && p.0.depth - j.0.depth == j.0.depth - jj.0.depth =>
                    {
                        jj.clone()
                    }
                    _ => p.clone(),
                };
                (p.0.depth + 1, Some(jump))
            }
        };
        Self(Arc::new(Boundary {
            parent,
            jump,
            depth,
            stamp: AtomicU64::new(u64::MAX),
            visited: AtomicU64::new(u64::MAX),
            dormant: AtomicBool::new(false),
        }))
    }

    /// Mark this boundary dormant (or active): a dormant boundary still
    /// records its own stamp on `mark`, but stops climbing to its parent.
    pub fn set_dormant(&self, dormant: bool) {
        self.0.dormant.store(dormant, Relaxed);
    }

    /// Mark this boundary and its ancestors in `cycle`, up to the first one
    /// already marked or marked dormant.
    // CR claude for claude: [perf/medium] A reader in a select arm that is not the
    // running one (never taken, or deselected) marks every boundary up to the root on
    // each fire, so the select's statement or slot body is walked although a body
    // select records nothing for that arm and enters it under View::Wake anyway. In a
    // collection this also defeats skip_idle_slot. An array::map of N slots whose
    // untaken arm reads a ticking `i` costs 440 us per tick at N=1000 and 10 ms at
    // 16000, against 3-4 us when the arm reads an idle value; the map never fires. Fix:
    // a dormant flag on Boundary, set by a tracker-less select on a body arm's boundary
    // when the arm stops being selected and cleared before it runs; mark stamps a
    // dormant boundary and stops climbing. Guards and seq-world selects keep climbing.
    // walk_pruning.md 'Sleep and wake' changes with it. probe:
    // design/review-2026-11-16/repro/x-perf-runtime-sleeping-arm-marks.sh
    // (x-perf-runtime-01)
    pub fn mark(&self, cycle: u64) {
        let mut b = self;
        loop {
            if b.0.stamp.load(Relaxed) == cycle {
                break;
            }
            b.0.stamp.store(cycle, Relaxed);
            if b.0.dormant.load(Relaxed) {
                break;
            }
            match &b.0.parent {
                Some(p) => b = p,
                None => break,
            }
        }
    }

    /// Whether the boundary was marked in `cycle`.
    pub fn marked(&self, cycle: u64) -> bool {
        self.0.stamp.load(Relaxed) == cycle
    }

    /// Record that a walk reached the boundary in `cycle`. A walk reaches a
    /// boundary only inside its parent, so a cycle's visits are closed
    /// upward, which `Reader::passed_by`'s jumps rely on.
    pub fn visit(&self, cycle: u64) {
        debug_assert!(
            self.0.parent.as_ref().is_none_or(|p| p.visited(cycle)),
            "a boundary visited outside its parent"
        );
        self.0.visited.store(cycle, Relaxed)
    }

    /// Whether a walk reached the boundary in `cycle`.
    pub fn visited(&self, cycle: u64) -> bool {
        self.0.visited.load(Relaxed) == cycle
    }

    /// The innermost of this boundary and its ancestors a walk reached in
    /// `cycle`.
    fn innermost_visited(&self, cycle: u64) -> Option<&BoundaryRef> {
        let mut b = self;
        loop {
            step();
            if b.visited(cycle) {
                return Some(b);
            }
            b = match &b.0.jump {
                Some(j) if !j.visited(cycle) => j,
                _ => b.0.parent.as_ref()?,
            };
        }
    }

    /// Whether this boundary is `inner` or one of its ancestors.
    pub(crate) fn holds(&self, inner: Option<&BoundaryRef>) -> bool {
        let mut b = inner;
        while let Some(x) = b
            && x.0.depth > self.0.depth
        {
            step();
            b = match &x.0.jump {
                Some(j) if j.0.depth >= self.0.depth => Some(j),
                _ => x.0.parent.as_ref(),
            };
        }
        b == Some(self)
    }

    /// Whether `outer` is a boundary that [holds](Self::holds) `inner`.
    pub(crate) fn held_by(
        outer: Option<&BoundaryRef>,
        inner: Option<&BoundaryRef>,
    ) -> bool {
        outer.is_some_and(|x| x.holds(inner))
    }
}

#[cfg(test)]
thread_local! {
    static STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[inline(always)]
fn step() {
    #[cfg(test)]
    STEPS.with(|s| s.set(s.get() + 1))
}

impl PartialEq for BoundaryRef {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for BoundaryRef {}

impl Hash for BoundaryRef {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.0).hash(state)
    }
}

impl fmt::Debug for BoundaryRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Boundary({:p})", Arc::as_ptr(&self.0))
    }
}

/// The last cycle a reader read its binding: a reader whose binding may
/// fire later in the walk of its own boundary keeps one, which orders it
/// against that fire where the boundaries cannot.
#[derive(Clone)]
pub struct ReadStamp(Arc<AtomicU64>);

impl Default for ReadStamp {
    fn default() -> Self {
        Self(Arc::new(AtomicU64::new(u64::MAX)))
    }
}

impl ReadStamp {
    /// Record a read in `cycle`.
    pub fn read(&self, cycle: u64) {
        self.0.store(cycle, Relaxed)
    }

    /// Whether the reader read in `cycle`.
    pub fn read_in(&self, cycle: u64) -> bool {
        self.0.load(Relaxed) == cycle
    }
}

impl PartialEq for ReadStamp {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for ReadStamp {}

impl Hash for ReadStamp {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.0).hash(state)
    }
}

impl fmt::Debug for ReadStamp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "ReadStamp({:p})", Arc::as_ptr(&self.0))
    }
}

/// Who reads a variable: the top-level expression the runtime schedules,
/// the innermost boundary around the reader, if any, and the reader's own
/// read stamp, if it keeps one. A `late` reader takes a fire it met after
/// the walk passed it next cycle ([`crate::Event::late`]: a `Ref`, a
/// `Deref`, a `ConnectDeref`); any other is scheduled only by a fire in a
/// root after its own.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Reader {
    pub root: ExprId,
    pub boundary: Option<BoundaryRef>,
    pub late: bool,
    pub read: Option<ReadStamp>,
}

impl Reader {
    /// Mark the reader's boundary in `cycle`.
    pub fn mark(&self, cycle: u64) {
        if let Some(b) = &self.boundary {
            b.mark(cycle)
        }
    }

    /// Whether a walk now inside `at` in `cycle` has passed the reader: it
    /// read in `cycle`, or the walk reached its boundary, or one around it,
    /// and left it, the verdict that of the innermost of them the walk
    /// reached.
    pub fn passed_by(&self, at: Option<&BoundaryRef>, cycle: u64) -> bool {
        self.read.as_ref().is_some_and(|r| r.read_in(cycle))
            || self
                .boundary
                .as_ref()
                .and_then(|b| b.innermost_visited(cycle))
                .is_some_and(|x| !x.holds(at))
    }
}

#[cfg(test)]
mod tests {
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
            seed =
                seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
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
}
