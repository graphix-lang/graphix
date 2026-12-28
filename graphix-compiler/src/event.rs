use crate::{
    BindId, CustomBuiltinType, LambdaInstanceId, Tag, TagValue, TypArc, branch, expr,
    expr::ExprId, prune, seek, typ,
};
use ahash::AHashMap;
use arcstr::ArcStr;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::{global::Pool, local::LPooled};
use smallvec::SmallVec;
use std::{
    collections::hash_map::{self, Entry},
    slice,
    sync::LazyLock,
};
use triomphe::Arc;

/// Global pool of channel watch batches.
pub static CBATCH_POOL: LazyLock<Pool<Vec<(BindId, Box<dyn CustomBuiltinType>)>>> =
    LazyLock::new(|| Pool::new(10000, 1000));

/// How an update reads what stands. Nested views join ([`View::join`]).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum View {
    /// An ordinary cycle: only what was delivered fired.
    #[default]
    Cycle,
    /// A birth: standing values read as delivered and constants fire.
    Birth,
    /// A body's entry or its resume: standing values read stale, marked
    /// moved, constants stand, and a `<-` target keeps its value. Nothing
    /// is delivered for what fired while the body did not run.
    Wake,
    /// A body entered for the first time after an enclosing rebirth (an
    /// arm or guard of a select in a seq step's callee, reached after the
    /// issue cycle): standing values read stale and constants stand (as
    /// under `Wake`), while woken state starts afresh (as under `Birth` /
    /// `Step`).
    Reborn,
    /// Nodes born into a world that stands: constants fire, standing
    /// values read stale. A seq step entered for a run, a birth inside a
    /// resume.
    Step,
}

impl View {
    /// Anything but an ordinary cycle: standing values are re-read.
    pub fn init(self) -> bool {
        self != View::Cycle
    }

    /// Standing values read stale.
    pub fn wake(self) -> bool {
        matches!(self, View::Wake | View::Reborn | View::Step)
    }

    /// Constants fire: something here is born.
    pub fn born(self) -> bool {
        matches!(self, View::Birth | View::Step)
    }

    /// Woken state starts afresh (a birth, a step entry, or a body entered
    /// after an enclosing rebirth).
    pub fn reborn(self) -> bool {
        matches!(self, View::Birth | View::Step | View::Reborn)
    }

    /// `inner` nested in `self`: each fact holds if either holds it.
    pub fn join(self, inner: View) -> View {
        match (
            self.born() || inner.born(),
            self.wake() || inner.wake(),
            self.reborn() || inner.reborn(),
        ) {
            (false, false, false) => View::Cycle,
            (true, false, _) => View::Birth,
            (false, true, false) => View::Wake,
            (false, true, true) => View::Reborn,
            (true, true, _) => View::Step,
            (false, false, true) => unreachable!(),
        }
    }
}

/// Whom a binding's fire schedules besides the readers the walk in
/// progress reaches ([`ExecCtx::deliver`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Notify {
    /// The walk's readers alone: a binding its own root reads.
    Walk,
    /// Also the roots that read the binding, which update this cycle.
    Roots,
}

/// Everything that happened simultaneously in one execution cycle. At
/// most one update per variable per cycle; further updates are queued
/// for later cycles.
#[derive(Debug)]
pub struct Event {
    pub view: View,
    /// The overlay: this cycle's transient deliveries. Not the value
    /// store: reads fall through to [`rt::GXRt::store_get`].
    pub variables: branch::Layered<TagValue>,
    /// The cycle's custom deliveries, each taken by its consumer; one
    /// map for every branch of the cycle.
    pub custom: Arc<Mutex<IntMap<BindId, Box<dyn CustomBuiltinType>>>>,
    /// The root the runtime is updating.
    pub root: Option<ExprId>,
    /// Last cycle's fires each delivered now to the readers the walk had
    /// passed when it was made ([`rt::GXRt::late`]).
    pub late: Option<Arc<Late>>,
    /// What the evaluation in progress reads changed: a call bound a
    /// callee, a reference took a target, or a reader was dropped
    /// (`node::wake::TrackedFires::evaluated`).
    pub(crate) learned: bool,
    /// What the steps entered in the evaluation in progress read as they
    /// were, for the fire tracker around it, which owes nobody else those
    /// fires; none where there is no tracker.
    pub(crate) entry_reads: Option<EntryReads>,
    /// Private evaluation whose local bindings cannot escape (e.g.
    /// `PureRunner::eval`): suppress cross-root `Notify::Roots` queuing.
    pub(crate) local_only: bool,
    /// This evaluation is a birth (a `FreshFrame` or `#[fresh]` renew) to
    /// which everything that stands is delivered as caught up.
    pub(crate) caught_up_birth: bool,
}

pub(crate) type EntryReads = SmallVec<[BindId; 4]>;

pub(crate) const FEW_LATE: usize = 8;

/// The late fires queued for one variable in a cycle, keyed by reader so
/// both deduplication and reader lookup stay constant-time past [`FEW_LATE`].
#[derive(Debug, Clone)]
pub enum LateFires {
    Few(SmallVec<[(prune::Reader, TagValue); 1]>),
    Many(AHashMap<prune::Reader, TagValue>),
}

impl Default for LateFires {
    fn default() -> Self {
        Self::Few(SmallVec::new())
    }
}

pub enum LateFiresIter<'a> {
    Few(slice::Iter<'a, (prune::Reader, TagValue)>),
    Many(hash_map::Iter<'a, prune::Reader, TagValue>),
}

impl<'a> Iterator for LateFiresIter<'a> {
    type Item = (&'a prune::Reader, &'a TagValue);

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Self::Few(it) => it.next().map(|(r, tv)| (r, tv)),
            Self::Many(it) => it.next(),
        }
    }
}

impl<'a> IntoIterator for &'a LateFires {
    type Item = (&'a prune::Reader, &'a TagValue);
    type IntoIter = LateFiresIter<'a>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl LateFires {
    /// Record `tv` for `r` if `r` has no late fire yet, calling `on_new`
    /// with the newly inserted reader.
    pub(crate) fn insert_new(
        &mut self,
        r: prune::Reader,
        tv: TagValue,
        on_new: impl FnOnce(&prune::Reader),
    ) {
        debug_assert!(r.late);
        match self {
            Self::Few(few) => {
                if few.iter().any(|(known, _)| *known == r) {
                    return;
                }
                on_new(&r);
                if few.len() < FEW_LATE {
                    few.push((r, tv));
                } else {
                    let mut many: AHashMap<prune::Reader, TagValue> =
                        AHashMap::with_capacity(few.len() + 1);
                    many.extend(few.drain(..));
                    many.insert(r, tv);
                    *self = Self::Many(many);
                }
            }
            Self::Many(many) => {
                if let Entry::Vacant(v) = many.entry(r) {
                    on_new(v.key());
                    v.insert(tv);
                }
            }
        }
    }

    /// The late fire queued for a reader at `(root, boundary, read)`.
    #[inline]
    pub fn get(
        &self,
        root: ExprId,
        boundary: Option<&prune::BoundaryRef>,
        read: Option<&prune::ReadStamp>,
    ) -> Option<&TagValue> {
        match self {
            Self::Few(few) => few.iter().find_map(|(r, tv)| {
                (r.root == root
                    && r.boundary.as_ref() == boundary
                    && r.read.as_ref() == read)
                    .then_some(tv)
            }),
            Self::Many(many) => {
                let key = prune::Reader {
                    root,
                    boundary: boundary.cloned(),
                    late: true,
                    read: read.cloned(),
                };
                many.get(&key)
            }
        }
    }

    /// Iterate over every `(reader, value)` late fire queued for this variable.
    #[inline]
    pub fn iter(&self) -> LateFiresIter<'_> {
        match self {
            Self::Few(few) => LateFiresIter::Few(few.iter()),
            Self::Many(many) => LateFiresIter::Many(many.iter()),
        }
    }
}

/// Deliveries made a cycle late, each to its reader alone: a fire, or
/// what a wake stood moved ([`Tag::moved`]), which a reader that woke
/// with it takes as it stands.
pub type Late = IntMap<BindId, LateFires>;

impl Event {
    pub fn new() -> Self {
        Event {
            view: View::Cycle,
            variables: branch::Layered::default(),
            custom: Arc::new(Mutex::new(IntMap::default())),
            root: None,
            late: None,
            learned: false,
            entry_reads: None,
            local_only: false,
            caught_up_birth: false,
        }
    }

    /// Anything but an ordinary cycle: standing values are re-read,
    /// as delivered at a birth and stale at a wake or a step.
    pub fn init(&self) -> bool {
        self.view.init()
    }

    pub fn wake(&self) -> bool {
        self.view.wake()
    }

    /// Constants fire: something here is born.
    pub fn born(&self) -> bool {
        self.view.born()
    }

    /// Woken state starts afresh.
    pub fn reborn(&self) -> bool {
        self.view.reborn()
    }

    /// Whether a standing value a birth reads as new carries
    /// `Tag::CAUGHT_UP` rather than counting as a genuine event of this
    /// cycle: true under `View::Step` (any `wake()` view) and inside a
    /// `FreshFrame` or `#[fresh]` birth.
    #[inline]
    pub fn caught_up_birth(&self) -> bool {
        self.wake() || self.caught_up_birth
    }

    /// The tag of a constant: it fires where it is born, and stands
    /// elsewhere.
    #[inline]
    pub fn constant_tag(&self) -> Tag {
        match self.born() {
            true => Tag::BORN,
            false => Tag::STALE,
        }
    }

    /// Take the cycle's custom delivery for `id`.
    pub fn take_custom(&self, id: &BindId) -> Option<Box<dyn CustomBuiltinType>> {
        self.custom.lock().remove(id)
    }

    /// Run `f` on the cycle's custom delivery for `id`, left in place.
    pub fn with_custom<T>(
        &self,
        id: &BindId,
        f: impl FnOnce(&dyn CustomBuiltinType) -> Option<T>,
    ) -> Option<T> {
        self.custom.lock().get(id).and_then(|c| f(&**c))
    }

    /// The event a branch forked from this one runs over.
    ///
    /// # Safety
    ///
    /// The parent is read through a pointer whose lifetime is erased: it
    /// must outlive this branch and must not be used, by its owner or
    /// another branch's merge, until this branch has merged back.
    pub(crate) unsafe fn fork(&self) -> Self {
        Event {
            view: self.view,
            // SAFETY: the caller's contract
            variables: unsafe { self.variables.fork() },
            custom: self.custom.clone(),
            root: self.root,
            late: self.late.clone(),
            learned: false,
            entry_reads: self.entry_reads.as_ref().map(|_| EntryReads::new()),
            local_only: self.local_only,
            caught_up_birth: self.caught_up_birth,
        }
    }

    /// Apply what the forked branch's event `child` delivered.
    pub(crate) fn merge(&mut self, child: Self) {
        let Self {
            view: _,
            variables,
            custom: _,
            root: _,
            late: _,
            learned,
            entry_reads,
            local_only: _,
            caught_up_birth: _,
        } = child;
        self.variables.merge(variables);
        self.learned |= learned;
        if let (Some(to), Some(from)) = (&mut self.entry_reads, entry_reads) {
            to.extend(from)
        }
    }

    pub fn clear(&mut self) {
        let Self {
            view,
            variables,
            custom,
            root,
            late,
            learned,
            entry_reads,
            local_only,
            caught_up_birth,
        } = self;
        *view = View::Cycle;
        variables.clear();
        custom.lock().clear();
        *root = None;
        *late = None;
        *learned = false;
        *entry_reads = None;
        *local_only = false;
        *caught_up_birth = false;
    }
}

#[derive(Debug, Clone, Default)]
pub struct Refs {
    pub(crate) refed: LPooled<IntSet<BindId>>,
    /// The refs a fire can reach the collected node through: `refed`
    /// minus those read only under a sample's right side. Only a walk of
    /// freshly compiled nodes reads it, so an imaged site adds none.
    pub(crate) triggering: LPooled<IntSet<BindId>>,
    pub(crate) bound: LPooled<IntSet<BindId>>,
    pub(crate) banked: usize,
    /// Leave callee instance bodies out of the walk.
    pub(crate) skip_callees: bool,
    /// Stop at each lambda callee, recording its instance, instead of
    /// walking its body.
    pub(crate) callees: Option<Vec<LambdaInstanceId>>,
    /// Collect the statically-resolved callee bindings walked (for debugger
    /// `why` through fused kernels).
    pub(crate) inlined_callees: Option<Vec<BindId>>,
    /// What a debugger's walk looks for (`seek.rs`).
    pub(crate) seek: Option<Box<seek::Seek>>,
}

impl Refs {
    /// A walk of one body alone: callee instance bodies are left out.
    pub(crate) fn without_callees() -> Self {
        Self { skip_callees: true, ..Self::default() }
    }

    /// A walk of one body that stops at its lambda callees
    /// ([`Refs::take_callees`]).
    pub(crate) fn stopping_at_callees() -> Self {
        Self { callees: Some(Vec::new()), ..Self::default() }
    }

    /// A walk of a whole tree, callee bodies included, that collects the
    /// statically-resolved callee bindings inlined into it.
    pub(crate) fn collecting_callees() -> Self {
        Self { inlined_callees: Some(Vec::new()), ..Self::default() }
    }

    pub(crate) fn take_callees(&mut self) -> Vec<LambdaInstanceId> {
        self.callees.take().unwrap_or_default()
    }

    pub(crate) fn take_inlined_callees(&mut self) -> Vec<BindId> {
        self.inlined_callees.take().unwrap_or_default()
    }

    /// Record statically-resolved callee bindings of a walked node.
    pub(crate) fn inlined_callees(&mut self, ids: &[BindId]) {
        if let Some(out) = &mut self.inlined_callees {
            out.extend_from_slice(ids);
        }
    }

    /// Record a read of `id`, triggering unless under a sample's right
    /// side.
    pub fn read(&mut self, id: BindId) {
        self.refed.insert(id);
        if self.banked == 0 {
            self.triggering.insert(id);
        }
    }
}

/// Metadata for a `let foo = |...| 'builtin_name` binding, or a `let`
/// naming one ([`ExecCtx::builtin_bindings`]): the canonical builtin `name`, the
/// source-level `argspec` (with labeled defaults), and the binding's
/// declared `typ`.
#[derive(Debug, Clone, netidx_derive::Pack)]
#[pack(unwrapped)]
pub struct BuiltinBindInfo {
    pub name: ArcStr,
    pub argspec: triomphe::Arc<[expr::Arg]>,
    pub typ: TypArc<typ::FnType>,
}

/// One source binding's entry: every instance of it describes it alike,
/// its types told apart only by instance identity.
impl graphix_types::tracked::SameValue for BuiltinBindInfo {
    fn same_value(&self, other: &Self) -> bool {
        self.name == other.name && triomphe::Arc::ptr_eq(&self.argspec, &other.argspec)
    }
}

impl Refs {
    pub fn with_external_refs(&self, mut f: impl FnMut(BindId)) {
        for id in &*self.refed {
            if !self.bound.contains(id) {
                f(*id);
            }
        }
    }

    /// Mark `id` as bound within the walked subtree so it is never
    /// surfaced as an external ref (synthetic internal bindings).
    pub fn mark_bound(&mut self, id: BindId) {
        self.bound.insert(id);
    }

    /// Visit every id bound within the walked subtree.
    pub fn with_bound(&self, mut f: impl FnMut(BindId)) {
        for id in &*self.bound {
            f(*id);
        }
    }

    /// Visit every id read in the walked subtree, bound inside it or
    /// not (a `<-` target declared inside is still written across
    /// cycles).
    pub fn with_refs(&self, mut f: impl FnMut(BindId)) {
        for id in &*self.refed {
            f(*id);
        }
    }

    /// True if `id` is referenced anywhere in the walked subtree
    /// (whether or not it is also bound there).
    pub fn is_refed(&self, id: BindId) -> bool {
        self.refed.contains(&id)
    }
}
