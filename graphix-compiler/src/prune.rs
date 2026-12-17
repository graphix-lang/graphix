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
    pub(crate) fn innermost_visited(&self, cycle: u64) -> Option<&BoundaryRef> {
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
#[path = "prune_test.rs"]
mod test;
