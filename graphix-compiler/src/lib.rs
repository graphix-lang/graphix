#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
#![recursion_limit = "256"]

// Both engines read a narrow scalar from a value word's low bytes.
#[cfg(target_endian = "big")]
compile_error!("graphix supports little-endian targets only");
pub use graphix_types::{
    AbstractTypeRegistry, BindId, CFlag, Gc, GcSlice, LambdaId, LambdaInstanceId,
    LibState, MINT_BASE, PrintFlag, SourcePosition, abstract_value, arg, block_component,
    dbg_flag, defetyp, env, err, errf, expr, format_with_flags, gc, ide,
    is_block_component, is_fn_block, is_lowered, is_method_block, list, mod_root,
    place_component, reference, rep, shared_map, tracked, typ, valarray_of,
};
pub(crate) use graphix_types::{
    AddrMap, AddrSet, CAST_ERR, CAST_ERR_TAG, Restore, profile, stack,
};

pub mod analysis;
pub mod branch;
pub mod cost;
pub(crate) mod dbgenv;
pub mod effects;
pub use effects::Effect;
pub mod explain;
pub mod fusion;
pub mod image;
pub mod node;
pub mod node_shape;
pub(crate) mod perfdbg;
pub mod prune;
pub mod rt;
pub mod seek;

pub use node::{WriteTarget, error::diagnostic_site, module::check_script_sig};
pub use stack::{
    Control, CtlFlag, ParMode, PruneMode, StopCause, WORKER_STACK, with_control,
};
pub use stack::{set_activation_budget, set_eval_threads, set_stack_budget};
pub mod tval;

use compact_str::{CompactString, format_compact};
use profile::Phase;
// Packages implementing `Apply::emit_clif` take cranelift through the
// compiler, so they stay in version lockstep with the JIT.
pub use cranelift_codegen;
pub use cranelift_frontend;
pub use fusion::FusionStats;
pub use tval::{Tag, TagValue, TagView};

use crate::{
    env::{ActiveLoads, Env, ImplDef, KeptView, Lexical, TraitDef},
    expr::{ExprId, ModPath},
    fusion::emit::{BodyCx, CompiledExpr},
    node::{
        callsite::CallSite,
        lambda::{GXLambda, LambdaDef},
    },
    typ::{FnType, TVar, Type},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
pub use enumflags2::BitFlags;
use expr::{Attr, Expr, ExprKind, Told};
use log::{info, warn};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Abstract, ValArray, Value, abstract_type::AbstractWrapper};
use node::compiler;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::{global::Pool, local::LPooled};
use serde_derive::{Deserialize, Serialize};
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::Cell,
    collections::hash_map::{self, Entry},
    fmt::Debug,
    mem, slice,
    sync::{
        self, LazyLock,
        atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering},
    },
};
use tokio::time::Instant;
use tracked::{TrackedMap, TrackedSet};
use triomphe::Arc;

thread_local! {
    static TRACE: Cell<bool> = const { Cell::new(false) };
}

/// Turn compiler tracing ([`tdbg!`]) on or off on this thread.
pub fn set_trace(b: bool) {
    TRACE.set(b)
}

/// Run `f` with compiler tracing on this thread set to `enable`.
pub fn with_trace<F: FnOnce() -> Result<R>, R>(
    enable: bool,
    spec: &Expr,
    f: F,
) -> Result<R> {
    let restore = Restore::replace(&TRACE, enable);
    if !restore.prev() && enable {
        eprintln!("trace enabled at {}, spec: {}", spec.pos, spec);
    } else if restore.prev() && !enable {
        eprintln!("trace disabled at {}, spec: {}", spec.pos, spec);
    }
    let r = f();
    if let Err(e) = &r {
        eprintln!("traced at {} failed with {e:?}", spec.pos);
    }
    if restore.prev() && !enable {
        eprintln!("trace reenabled")
    }
    r
}

pub fn trace() -> bool {
    TRACE.get()
}

#[macro_export]
macro_rules! tdbg {
    ($e:expr) => {
        if $crate::trace() { dbg!($e) } else { $e }
    };
}

pub trait CustomBuiltinType: Debug + Any + Send + Sync {}

impl CustomBuiltinType for Value {}
impl CustomBuiltinType for Option<Value> {}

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

    /// Standing values read stale, and a `<-` target keeps its value.
    pub fn wake(self) -> bool {
        matches!(self, View::Wake | View::Step)
    }

    /// Constants fire: something here is born.
    pub fn born(self) -> bool {
        matches!(self, View::Birth | View::Step)
    }

    /// `inner` nested in `self`: each fact holds if either holds it.
    pub fn join(self, inner: View) -> View {
        match (self.born() || inner.born(), self.wake() || inner.wake()) {
            (false, false) => View::Cycle,
            (true, false) => View::Birth,
            (false, true) => View::Wake,
            (true, true) => View::Step,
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
    /// Private evaluation whose local bindings cannot escape (e.g.
    /// `PureRunner::eval`): suppress cross-root `Notify::Roots` queuing.
    pub(crate) local_only: bool,
}

const FEW_LATE: usize = 8;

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
            local_only: false,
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
            local_only: false,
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
            local_only: _,
        } = child;
        self.variables.merge(variables);
        self.learned |= learned;
    }

    pub fn clear(&mut self) {
        let Self { view, variables, custom, root, late, learned, local_only } = self;
        *view = View::Cycle;
        variables.clear();
        custom.lock().clear();
        *root = None;
        *late = None;
        *learned = false;
        *local_only = false;
    }
}

#[derive(Debug, Clone, Default)]
pub struct Refs {
    refed: LPooled<IntSet<BindId>>,
    /// The refs a fire can reach the collected node through: `refed`
    /// minus those read only under a sample's right side. Only a walk of
    /// freshly compiled nodes reads it, so an imaged site adds none.
    triggering: LPooled<IntSet<BindId>>,
    bound: LPooled<IntSet<BindId>>,
    banked: usize,
    /// Leave callee instance bodies out of the walk.
    skip_callees: bool,
    /// Stop at each lambda callee, recording its instance, instead of
    /// walking its body.
    callees: Option<Vec<LambdaInstanceId>>,
    /// Collect the static holds of the nodes walked ([`StaticHold`]).
    static_holds: Option<Vec<(BindId, Arc<expr::Expr>)>>,
    /// Collect each static hold of the nodes walked once, by its address
    /// ([`Refs::holders`]).
    holders: Option<AHashMap<usize, (BindId, ExprId)>>,
    /// What a debugger's walk looks for (`seek.rs`).
    seek: Option<Box<seek::Seek>>,
}

impl Refs {
    /// A walk of one body alone: callee instance bodies are left out.
    pub(crate) fn without_callees() -> Self {
        Self { skip_callees: true, ..Self::default() }
    }

    /// A walk of one body that stops at its lambda callees
    /// ([`Refs::take_callees`]), collecting its static holds
    /// ([`Refs::take_static_holds`]).
    pub(crate) fn stopping_at_callees() -> Self {
        Self {
            callees: Some(Vec::new()),
            static_holds: Some(Vec::new()),
            ..Self::default()
        }
    }

    /// A walk of a whole tree, callee bodies included, that collects its
    /// static holds ([`Refs::take_static_holds`]).
    pub(crate) fn holding() -> Self {
        Self { static_holds: Some(Vec::new()), ..Self::default() }
    }

    pub(crate) fn take_callees(&mut self) -> Vec<LambdaInstanceId> {
        self.callees.take().unwrap_or_default()
    }

    pub(crate) fn take_static_holds(&mut self) -> Vec<(BindId, Arc<expr::Expr>)> {
        self.static_holds.take().unwrap_or_default()
    }

    /// A walk of a whole tree, callee bodies included, that collects each
    /// static hold it holds once ([`Refs::take_holders`]).
    pub(crate) fn holders() -> Self {
        Self { holders: Some(AHashMap::default()), ..Self::default() }
    }

    /// The binding and the call of each hold [`Refs::holders`] collected.
    pub(crate) fn take_holders(&mut self) -> Vec<(BindId, ExprId)> {
        self.holders.take().map(|h| h.into_values().collect()).unwrap_or_default()
    }

    /// Record the static holds of a walked node.
    pub(crate) fn static_holds<'a>(
        &mut self,
        holds: impl IntoIterator<Item = &'a StaticHold>,
    ) {
        match (&mut self.static_holds, &mut self.holders) {
            (Some(out), _) => {
                out.extend(holds.into_iter().map(|h| (h.id, h.call.clone())))
            }
            (None, Some(out)) => out.extend(
                holds
                    .into_iter()
                    .map(|h| (h as *const StaticHold as usize, (h.id, h.call.id))),
            ),
            (None, None) => (),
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
    pub typ: Gc<typ::FnType>,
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

/// A compiled graph node. Each recursive `Update` method is shadowed
/// by an inherent method that runs the vtable call under
/// [`stack::ensure_sufficient`]; the rest reach the trait through
/// `Deref`.
pub struct Node(std::mem::ManuallyDrop<Box<dyn Update>>);

/// `ManuallyDrop` moves the recursive teardown inside the stack guard;
/// field glue would run after `drop` returns.
impl Drop for Node {
    fn drop(&mut self) {
        stack::ensure_sufficient(|| unsafe { std::mem::ManuallyDrop::drop(&mut self.0) })
    }
}

impl Node {
    pub fn new<T: Update + 'static>(node: T) -> Self {
        Self(std::mem::ManuallyDrop::new(Box::new(node)))
    }

    #[inline]
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        stack::ensure_sufficient(|| self.0.update(ctx))
    }

    #[inline]
    pub fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let id = self.0.spec().id;
        stack::ensure_sufficient(|| self.0.delete(ctx));
        ctx.fusion.forget_failures(id);
    }

    #[inline]
    pub fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        stack::ensure_sufficient(|| self.0.unregister(ctx))
    }

    pub fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let _site = typ::bounds::Site::enter(self.0.spec());
        let _outside = node::bind::outside(self.0.spec()).map(typ::tvar::AtLevel::enter);
        stack::ensure_sufficient(|| self.0.typecheck0(ctx))
    }

    pub fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut node::lambda::InstanceTypes,
    ) -> Result<()> {
        stack::ensure_sufficient(|| self.0.typecheck0_instance(ctx, types))
    }

    pub fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        stack::ensure_sufficient(|| self.0.typecheck1(ctx))
    }

    pub fn refs(&self, refs: &mut Refs) {
        stack::ensure_sufficient(|| self.0.refs(refs))
    }

    #[inline]
    pub fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        stack::ensure_sufficient(|| self.0.sleep(ctx))
    }

    pub fn emit_clif(&self, cx: &mut BodyCx) -> Result<fusion::emit::CompiledExpr> {
        stack::ensure_sufficient(|| match self.view() {
            NodeView::Never(n) => fusion::emit::emit_never_node(cx, &n.n, self.0.typ()),
            _ => self.0.emit_clif(cx),
        })
    }

    pub fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        stack::ensure_sufficient(|| self.0.fuse(ctx))
    }

    pub(crate) fn as_prune(&self) -> Option<&node::prune::Prune> {
        (&**self.0 as &dyn Any).downcast_ref::<node::prune::Prune>()
    }

    /// The node, if it is a pruning boundary.
    pub(crate) fn as_prune_mut(&mut self) -> Option<&mut node::prune::Prune> {
        (&mut **self.0 as &mut dyn Any).downcast_mut::<node::prune::Prune>()
    }

    /// The node as a `T`, seeing through a pruning boundary.
    pub(crate) fn downcast_ref<T: Update>(&self) -> Option<&T> {
        let node: &dyn Any = &**self.0;
        match node.downcast_ref::<node::prune::Prune>() {
            Some(p) => p.child().downcast_ref::<T>(),
            None => node.downcast_ref::<T>(),
        }
    }

    /// The node as a `T`, seeing through a pruning boundary.
    pub(crate) fn downcast_mut<T: Update>(&mut self) -> Option<&mut T> {
        let node: &mut dyn Any = &mut **self.0;
        if node.is::<node::prune::Prune>() {
            let p = node.downcast_mut::<node::prune::Prune>().expect("checked");
            return p.child_mut().downcast_mut::<T>();
        }
        node.downcast_mut::<T>()
    }

    pub fn image_encode(
        &self,
        buf: &mut image::ImageBuf,
    ) -> std::result::Result<(), netidx_core::pack::PackError> {
        stack::ensure_sufficient(|| self.0.image_encode(buf))
    }
}

impl Debug for Node {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

impl std::ops::Deref for Node {
    type Target = dyn Update;

    fn deref(&self) -> &Self::Target {
        &**self.0
    }
}

impl std::ops::DerefMut for Node {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut **self.0
    }
}

#[derive(Clone, Copy)]
pub enum BindMode<'a> {
    Definition,
    /// A site that binds when the program runs: the signature its view
    /// calls, and what that view names of the kept impls.
    Dynamic(&'a FnType, Option<&'a KeptView>),
    Static {
        instance: &'a FnType,
        /// The copy of the definition's scheme the call's own read of it
        /// took, which the check by bounds fixed: the instance's types.
        copies: Option<&'a triomphe::Arc<AHashMap<usize, TVar>>>,
    },
}

pub type InitFn = sync::Arc<
    dyn for<'a, 'b, 'c, 'd> Fn(
            &'a Scope,
            &'b mut CompileCtx,
            &'c mut [Node],
            BindMode<'d>,
            ExprId,
        ) -> Result<Box<dyn Apply>>
        + Send
        + Sync
        + 'static,
>;

/// A function application. Its arguments are owned by the `CallSite`,
/// so the function can change at runtime without recompiling them.
pub trait Apply: Debug + Send + Sync + Any {
    /// Typed view for analysis code. The default is `Opaque`.
    fn view(&self) -> ApplyView<'_> {
        ApplyView::Opaque
    }

    /// Same borrowed-production contract as [`Update::update`]: the
    /// returned `&TagValue` is the builtin's resident result slot.
    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue;

    /// Each node of the body, when the application has one.
    fn for_each_body_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    /// Delete any internally generated nodes and release every resource
    /// this application allocated (`RtVar`, timer, task, or reference).
    fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {
        ()
    }

    /// First typecheck pass: the call's arguments against the
    /// lambda's own FnType.
    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    /// Second typecheck pass.
    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }

    fn image_encode(
        &self,
        buf: &mut image::ImageBuf,
    ) -> std::result::Result<(), netidx_core::pack::PackError>;

    /// The lambda's type; the BuiltIn wrapper implements it for builtins.
    fn typ(&self) -> Gc<FnType> {
        Gc::new(FnType {
            args: GcSlice::from_iter([]),
            rtype: Type::Bottom,
            throws: Type::Bottom,
            vargs: None,
            explicit_throws: false,
            ..Default::default()
        })
    }

    /// Record every id bound and referenced by this node. Only needed
    /// by builtins that create nodes.
    fn refs<'a>(&self, _refs: &mut Refs) {}

    /// Pause the builtin (an unselected arm): it keeps its state, aborts
    /// any operation in flight (which it does not restart unless an
    /// argument fires), and takes back any pending send through its own
    /// variable (`InFlight`). Event sources clear their output at sleep,
    /// since their last event does not survive a sleep
    /// (`design/async_sleep_outputs.md`).
    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>);

    /// Start afresh: the update after a sleep is a birth (a seq step
    /// entered for its next run), so the builtin forgets what its last
    /// run left, as a new one would hold nothing.
    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {}

    /// Emit this call site into the open JIT kernel as CLIF.
    /// `Ok(Some(cv))`: emitted. `Ok(None)`: shape not handled, and no
    /// instructions may have been emitted. `Err`: abort the kernel
    /// build (partial emission is fine). A builtin's site reaches this
    /// only when its [`Effect::Stateless`] carries a [`FastCall`];
    /// discovery de-fuses the region before emission otherwise.
    fn emit_clif(
        &self,
        _callsite: &CallSite,
        _cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        Ok(None)
    }

    /// Fuse inside this apply when its call site did not fuse
    /// (`GXLambda` fuses its instance body's sync regions in place).
    /// Build errors must be swallowed, never fail the compile.
    fn fuse(&mut self, _ctx: &mut CompileCtx) -> Result<()> {
        Ok(())
    }
}

/// Typed view of an [`Apply`], symmetric to [`NodeView`]: a Graphix
/// lambda with a walkable body, or an opaque builtin.
pub enum ApplyView<'a> {
    Lambda(&'a GXLambda),
    /// A builtin, by its registered name.
    BuiltIn(&'a str),
    /// An application nothing names (a builtin below the wrapper that
    /// names it, a runtime-made apply): analysis assumes it may do
    /// anything, an ordered builtin's call included.
    Opaque,
}

/// Exhaustive typed view of the compiled node graph, one variant per
/// concrete `Update` impl, for compile-time analysis. No catch-all:
/// a new node type must pick a variant, and a new variant must be
/// handled by every exhaustive match.
#[allow(missing_docs)]
pub enum NodeView<'a> {
    Bind(&'a node::bind::Bind),
    Lambda(&'a node::lambda::Lambda),
    Block(&'a node::Block),
    Module(&'a node::module::Module),
    CallSite(&'a CallSite),
    MapQ(&'a node::collection::MapQBase),
    FoldQ(&'a node::collection::FoldQBase),
    Select(&'a node::select::Select),
    Catch(&'a node::error::Catch),
    SeqGuard(&'a node::error::SeqGuard),
    SeqAbort(&'a node::error::SeqAbort),
    SeqMachine(&'a node::seq_machine::SeqMachine),
    SeqCapture(&'a node::seq_machine::SeqCapture),
    Qop(&'a node::error::Qop),
    ExplicitParens(&'a node::ExplicitParens),
    ForkControl(&'a node::fork_control::ForkControl),
    TypeCast(&'a node::TypeCast),
    Connect(&'a node::Connect),
    ConnectDeref(&'a node::ConnectDeref),
    StringInterpolate(&'a node::StringInterpolate),
    Any(&'a node::Any),
    Never(&'a node::Never),
    Sample(&'a node::Sample),
    Struct(&'a node::data::Struct),
    StructWith(&'a node::data::StructWith),
    Tuple(&'a node::data::Tuple),
    Variant(&'a node::data::Variant),
    Construct(&'a node::data::Construct),
    Array(&'a node::array::Array),
    ListLit(&'a node::array::ListLit),
    Map(&'a node::map::Map),
    StructRef(&'a node::data::StructRef),
    TupleRef(&'a node::data::TupleRef),
    ArrayRef(&'a node::array::ArrayRef),
    ArraySlice(&'a node::array::ArraySlice),
    MapRef(&'a node::map::MapRef),
    Ref(&'a node::bind::Ref),
    ByRef(&'a node::bind::ByRef),
    Deref(&'a node::bind::Deref),
    Add(&'a node::op::Add),
    Sub(&'a node::op::Sub),
    Mul(&'a node::op::Mul),
    Div(&'a node::op::Div),
    Mod(&'a node::op::Mod),
    CheckedAdd(&'a node::op::CheckedAdd),
    CheckedSub(&'a node::op::CheckedSub),
    CheckedMul(&'a node::op::CheckedMul),
    CheckedDiv(&'a node::op::CheckedDiv),
    CheckedMod(&'a node::op::CheckedMod),
    Eq(&'a node::op::Eq),
    Ne(&'a node::op::Ne),
    Lt(&'a node::op::Lt),
    Gt(&'a node::op::Gt),
    Lte(&'a node::op::Lte),
    Gte(&'a node::op::Gte),
    And(&'a node::op::And),
    Or(&'a node::op::Or),
    Not(&'a node::op::Unary),
    Neg(&'a node::op::Unary),
    Constant(&'a node::Constant),
    TypeDef(&'a node::TypeDef),
    Impl(&'a node::traits::Impl),
    Nop(&'a node::Nop),
    FusedKernel(&'a fusion::FusedKernel),
}

/// A regular graph node, as opposed to a function application (Apply).
pub trait Update: Debug + Send + Sync + Any + 'static {
    /// Update the node with the event and return its production,
    /// borrowed from the node's own resident slot. Every awake node
    /// delivers every cycle; a quiet cycle rides the resident. See
    /// [`TagView`].
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue;

    /// Every child node, the one child enumeration: a callee's instance
    /// and a lambda's body are not children (each is per call site).
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node));

    /// [`Self::for_each_child`], mutably.
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node));

    /// Delete the node and its children from the context.
    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.delete(ctx))
    }

    /// Undo what this node registered in the global registries, leaving
    /// the runtime as it is. A module's reload unregisters the body it
    /// replaces so the new source registers afresh; what a node
    /// registered is its own to give back, so its later `delete` finds
    /// nothing of its own left and leaves the replacement alone.
    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.unregister(ctx))
    }

    /// First typecheck pass: structural checking. Each node checks
    /// itself and recurses into its children.
    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let mut res = Ok(());
        self.for_each_child_mut(&mut |c| {
            if res.is_ok() {
                res = wrap!(c, c.typecheck0(ctx))
            }
        });
        res
    }

    /// `typecheck0` for a node of an instance, whose definition's check
    /// settled its types ([`node::lambda::InstanceTypes`]): an impl takes
    /// its types from there and does only the part of `typecheck0` that
    /// is state.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut node::lambda::InstanceTypes,
    ) -> Result<()> {
        let mut res = Ok(());
        self.for_each_child_mut(&mut |c| {
            if res.is_ok() {
                res = wrap!(c, c.typecheck0_instance(ctx, types))
            }
        });
        res
    }

    /// Second typecheck pass, after `typecheck0` finished the whole
    /// tree: `lambda_ids` are final, so call sites can resolve
    /// statically.
    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let mut res = Ok(());
        self.for_each_child_mut(&mut |c| {
            if res.is_ok() {
                res = wrap!(c, c.typecheck1(ctx))
            }
        });
        res
    }

    /// The node's type.
    fn typ(&self) -> &Type;

    /// Record every bind id referenced or bound by the node and its
    /// children.
    fn refs(&self, refs: &mut Refs) {
        self.for_each_child(&mut |c| c.refs(refs))
    }

    /// The expression this node was compiled from.
    fn spec(&self) -> &Expr;

    /// Pause the node (an unselected arm).
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.sleep(ctx))
    }

    /// The node's typed view for compile-time analysis.
    fn view(&self) -> NodeView<'_>;

    /// The node's last production, where it is a kind whose production a
    /// debugger reads to say what a `$` over it dropped.
    fn standing(&self) -> Option<&TagValue> {
        None
    }

    /// Write this node into an image: its `NodeTag` and the data its
    /// `image_decode` rebuilds it from. State is never written; an
    /// image is taken before any cycle. The default is the refusal a
    /// kind without a codec reports.
    fn image_encode(
        &self,
        _buf: &mut image::ImageBuf,
    ) -> std::result::Result<(), netidx_core::pack::PackError> {
        warn!("no image codec for the node at {}", self.spec());
        Err(netidx_core::pack::PackError::Application(image::NOT_IMAGED))
    }

    /// Emit this node into the open JIT kernel as CLIF and return its
    /// SSA result; an impl emits its children via `child.emit_clif(cx)`.
    /// The default is `Err`: the subtree node-walks.
    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<fusion::emit::CompiledExpr> {
        Err(fusion::blocker(
            self.spec(),
            format_compact!("the node-walk computes `{}`", self.spec()),
        ))
    }

    /// Fuse this subtree. `Ok(Some(replacement))`: the caller swaps it
    /// in and deletes the old node. `Ok(None)`: the impl already
    /// recursed into its children via [`fusion::fuse`]. The default is
    /// `Ok(None)` with no recursion; only the containers fusion
    /// descends through override it.
    fn fuse(&mut self, _ctx: &mut CompileCtx) -> Result<Option<Node>> {
        Ok(None)
    }
}

/// Decode a builtin's application from its image over the restored
/// argument references.
pub type BuiltInDecodeFn =
    fn(
        &mut ExecCtx<'_>,
        &[Node],
        &mut &[u8],
    ) -> std::result::Result<Box<dyn Apply>, netidx_core::pack::PackError>;

pub type BuiltInInitFn = for<'a, 'b, 'c, 'd> fn(
    &'a mut CompileCtx,
    &'a FnType,
    Option<&'d FnType>,
    &'b Scope,
    &'c [Node],
    ExprId,
) -> Result<Box<dyn Apply>>;

/// A builtin's direct-call entry (see [`FastCall`]): a pure function
/// over present argument values; `None` is bottom this cycle.
pub type FastFn = fn(&[Value]) -> Option<Value>;

/// [`FastFn`] plus the call site's resolved function type and its env,
/// for a builtin directed by its argument or return types.
pub type TypedFastFn = fn(&env::Env, &FnType, &[Value]) -> Option<Value>;

/// The direct-call entry of a [`Effect::Stateless`] builtin: the JIT
/// calls it at every fused site with the present argument values (a
/// tainted argument bottoms the call without invoking it). It may
/// re-evaluate whenever any region input fires, so keep it cheap.
/// `eval` should delegate to the same fn (`graphix_package_core::
/// fast_eval`). `Typed` also receives the site's resolved function type.
#[derive(Debug, Clone, Copy)]
pub enum FastCall {
    Plain(FastFn),
    Typed(TypedFastFn),
}

/// A fused [`Effect::Io`] call site: what [`BuiltIn::perform`] reads
/// besides the call's arguments.
pub struct IoSite {
    /// The builtin's registered name.
    pub builtin: ArcStr,
    /// The trigger argument as written.
    pub arg: Expr,
    typ: fusion::emit::KernelType,
}

impl IoSite {
    pub(crate) fn new(builtin: ArcStr, arg: Expr, typ: &Type) -> Self {
        Self { builtin, arg, typ: fusion::emit::KernelType::new(typ) }
    }

    /// The trigger argument's type.
    pub fn typ(&self) -> &Type {
        &self.typ.typ
    }
}

pub type BuiltInPerformFn = fn(&mut ExecCtx<'_>, &IoSite, &[Value]);

/// A builtin's check of a call's argument types beyond its signature
/// ([`BuiltIn::check`]).
pub type BuiltInCheckFn = fn(&env::Env, &[Type]) -> Result<()>;

/// A Graphix builtin implemented in Rust.
pub trait BuiltIn {
    /// The builtin's name, `package::unique_name` for a package builtin.
    const NAME: &str;
    /// The builtin's classification; see [`Effect`]. Default `Async`.
    const EFFECT: Effect = Effect::Async;
    /// Whether the builtin shares state with other nodes whose order of
    /// access decides values (`queuefn`'s queue): two subtrees that both
    /// call an ordered builtin never run beside each other
    /// (`design/parallel_eval.md` §6). External effects are not ordered.
    const ORDERED: bool = false;
    /// Argument whose ordering needs a value walk when its type can hold references.
    const ORDER_ARG: Option<usize> = None;
    /// Argument whose equality compares references by target when its type can hold references.
    const EQ_ARG: Option<usize> = None;
    /// The kinds its Rust side was built to read and to answer, where
    /// its package's build recorded them (`crate::sig::<name>::BUILT`): a
    /// binding of it under kinds they do not read is refused
    /// ([`arg::Built::admits`]).
    const BUILT: Option<arg::Built> = None;
    /// Expected parameter arity for hand-written builtins without [`BUILT`].
    const ARITY: Option<arg::Arity> = None;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved_type: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>>;

    /// Restore an application `image_encode` wrote, over the restored
    /// argument references (`from`, as `init` saw them).
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> std::result::Result<Box<dyn Apply>, netidx_core::pack::PackError>;

    /// An [`Effect::Io`] builtin's effect at a fused call: the kernel
    /// queued the arguments when the trigger fired, and its wrapper
    /// performs the call after the kernel returns, as the node-walk's
    /// application would have.
    fn perform(_ctx: &mut ExecCtx<'_>, _site: &IoSite, _args: &[Value]) {
        unreachable!("{} is not an Effect::Io builtin", Self::NAME)
    }

    /// What the check holds a call's arguments to beyond the signature,
    /// given their types in the order written: run where the check meets
    /// a call that names the builtin. Most ask nothing more.
    fn check(_env: &env::Env, _args: &[Type]) -> Result<()> {
        Ok(())
    }
}

/// A compile-time check for a `#[..]` attribute, dispatched by the
/// fusion walk on the final (possibly fused) node of the decorated
/// expression; under `--no-fusion` it never runs. `Err` is a compile
/// error. Registered via [`ExecCtx::register_attribute`]. The
/// definition assertions (`#[tail_recursive]`/`#[sync]`/`#[async]`)
/// are compiler-reserved, not registry attributes.
pub type AttributeCheckFn = fn(&CompileCtx, &Attr, &Node) -> Result<()>;

/// What an attribute demands of its target whatever fusion made of it:
/// it also runs on a node absorbed into a larger kernel, where
/// [`AttributeCheckFn`] never does.
pub type AttributeTargetFn = fn(&Attr, &Node) -> Result<()>;

/// A definition assertion (`#[tail_recursive]` / `#[sync]` /
/// `#[async]` / `#[pure]`), verified at the tail of `analysis::analyze` once the
/// definition is reached; until then it stays pending.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum DefAssertionKind {
    Sync,
    Async,
    TailRecursive,
    Pure,
    /// A `#[tail_recursive]` whose definition passed its check: each
    /// instance built after it still owes its loop.
    TailLoop,
}

impl DefAssertionKind {
    const ALL: [Self; 4] = [Self::Sync, Self::Async, Self::TailRecursive, Self::Pure];

    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Sync => "sync",
            Self::Async => "async",
            Self::TailRecursive | Self::TailLoop => "tail_recursive",
            Self::Pure => "pure",
        }
    }

    pub(crate) fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|k| k.name() == name)
    }
}

#[derive(Debug, Clone, netidx_derive::Pack)]
#[pack(unwrapped)]
pub(crate) struct DefAssertion {
    pub(crate) id: LambdaId,
    pub(crate) kind: DefAssertionKind,
    /// The decorated statement, for error positions.
    pub(crate) spec: Expr,
    /// The compile's flags, for a warning the check makes.
    pub(crate) flags: BitFlags<CFlag>,
    /// It gave the diagnostic it gives once: a `#[pure]` that holds only
    /// diagnostic output warned of it, a `TailLoop` reported an instance a
    /// run-time bind built without its loop.
    pub(crate) said: bool,
}

impl graphix_types::tracked::SameValue for DefAssertion {
    fn same_value(&self, other: &Self) -> bool {
        self.id == other.id
            && self.kind == other.kind
            && self.said == other.said
            && self.flags == other.flags
            && self.spec == other.spec
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct UnresolvedTraitCalls(
    pub(crate) SmallVec<[(crate::env::TraitMethodRef, Option<Type>); 2]>,
);

impl graphix_types::tracked::SameValue for UnresolvedTraitCalls {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

impl UnresolvedTraitCalls {
    pub(crate) fn union(&self, other: &Self) -> Self {
        let mut out = self.0.clone();
        for item in other.0.iter() {
            if !out.contains(item) {
                out.push(item.clone());
            }
        }
        Self(out)
    }
}

impl Pack for UnresolvedTraitCalls {
    fn encoded_len(&self) -> usize {
        use netidx_core::pack::varint_len;
        varint_len(self.0.len() as u64)
            + self
                .0
                .iter()
                .map(|(tm, t)| tm.encoded_len() + t.encoded_len())
                .sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        netidx_core::pack::encode_varint(self.0.len() as u64, buf);
        for (tm, t) in self.0.iter() {
            tm.encode(buf)?;
            t.encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let n = netidx_core::pack::decode_varint(buf)? as usize;
        let mut out = SmallVec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            let tm = crate::env::TraitMethodRef::decode(buf)?;
            let t = Option::<Type>::decode(buf)?;
            out.push((tm, t));
        }
        Ok(Self(out))
    }
}

netidx_core::atomic_id!(DefAssertionId);

#[derive(Clone, Debug, Default)]
pub(crate) struct DefAssertions(TrackedMap<DefAssertionId, DefAssertion>);

impl DefAssertions {
    pub(crate) fn push(&mut self, a: DefAssertion) {
        self.0.insert(DefAssertionId::new(), a);
    }

    pub(crate) fn retain(&mut self, mut keep: impl FnMut(&DefAssertion) -> bool) {
        self.0.retain(|_, a| keep(a));
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &DefAssertion> {
        self.0.iter().map(|(_, a)| a)
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub(crate) fn extend(&mut self, iter: impl IntoIterator<Item = DefAssertion>) {
        for a in iter {
            self.push(a);
        }
    }

    pub(crate) fn find_key(
        &self,
        mut pred: impl FnMut(&DefAssertion) -> bool,
    ) -> Option<DefAssertionId> {
        self.0.iter().find(|(_, a)| pred(a)).map(|(k, _)| *k)
    }

    pub(crate) fn keys_sorted(&self) -> LPooled<Vec<DefAssertionId>> {
        let mut ks: LPooled<Vec<DefAssertionId>> =
            self.0.iter().map(|(k, _)| *k).collect();
        ks.sort_unstable();
        ks
    }

    pub(crate) fn to_vec_sorted(&self) -> Vec<DefAssertion> {
        let mut pairs: LPooled<Vec<(DefAssertionId, DefAssertion)>> =
            self.0.iter().map(|(k, a)| (*k, a.clone())).collect();
        pairs.sort_by_key(|(k, _)| *k);
        pairs.drain(..).map(|(_, a)| a).collect()
    }

    pub(crate) fn get(&self, id: &DefAssertionId) -> Option<&DefAssertion> {
        self.0.get(id)
    }

    pub(crate) fn get_mut(&mut self, id: &DefAssertionId) -> Option<&mut DefAssertion> {
        self.0.get_mut(id)
    }

    pub(crate) fn remove(&mut self, id: &DefAssertionId) -> Option<DefAssertion> {
        self.0.remove(id)
    }

    pub(crate) fn fork(&self) -> Self {
        Self(self.0.fork())
    }

    pub(crate) fn join(&mut self, fork: Self) {
        self.0.join_with(fork.0, |mine, theirs| match (mine, theirs) {
            (Some(a), Some(b)) => Some(DefAssertion {
                kind: if a.kind == DefAssertionKind::TailLoop
                    || b.kind == DefAssertionKind::TailLoop
                {
                    DefAssertionKind::TailLoop
                } else {
                    a.kind
                },
                said: a.said || b.said,
                ..a.clone()
            }),
            _ => None,
        });
    }
}

/// Trait implemented by graphix attributes (`#[name]`; arguments are refused).
pub trait Attribute {
    /// The bare attribute name (`native` for `#[native]`); a flat
    /// global namespace.
    const NAME: &str;
    fn check(ctx: &CompileCtx, attr: &Attr, node: &Node) -> Result<()>;
    /// See [`AttributeTargetFn`].
    fn check_target(_attr: &Attr, _node: &Node) -> Result<()> {
        Ok(())
    }
}

/// `#[native]`: the decorated expression must compile to native code
/// with zero node-walk residue. A function-typed target is rejected;
/// the requirement belongs at the use site.
pub struct Native;

impl Attribute for Native {
    const NAME: &str = "native";

    fn check_target(_attr: &Attr, node: &Node) -> Result<()> {
        let is_fn = |t: &Type| t.with_deref(|t| matches!(t, Some(Type::Fn(_))));
        if is_fn(node.typ())
            || matches!(node.view(), NodeView::Bind(b) if is_fn(b.node.typ()))
        {
            crate::bailat!(
                node.spec(),
                "#[native] annotates a computation or a call, not a function — \
                 put it on the call site, not the definition"
            );
        }
        if !matches!(node.view(), NodeView::FusedKernel(_))
            && !fusion::region_is_candidate(node)
            && !fusion::is_constant(node)
        {
            crate::bailat!(
                node.spec(),
                "#[native] annotates a computation; a declaration or a bare \
                 variable read has nothing to fuse — put it on the initializer"
            );
        }
        Ok(())
    }

    fn check(ctx: &CompileCtx, attr: &Attr, node: &Node) -> Result<()> {
        <Self as Attribute>::check_target(attr, node)?;
        // a literal is its value: nothing to fuse and nothing node-walks
        if fusion::is_constant(node) {
            return Ok(());
        }
        let mut report: Vec<&fusion::FusionFailure> = Vec::new();
        let mut walked: Vec<&Expr> = Vec::new();
        native_residue(ctx, node, &mut report, &mut walked);
        if crate::dbgenv::gxdbg_native_all() {
            for failure in ctx.fusion.stats.failed.iter() {
                eprintln!("NATIVE-ALL {:?}: {}", failure.id, failure.reason);
            }
        }
        if report.is_empty() && walked.is_empty() {
            return Ok(());
        }
        let mut formatted: LPooled<Vec<CompactString>> = LPooled::take();
        for failure in &report {
            formatted.push(format_native_reason(&failure.reason));
        }
        let mut bullets: LPooled<Vec<CompactString>> = LPooled::take();
        for (i, r) in formatted.iter().enumerate() {
            let dup = bullets.iter().any(|prev| prev == r)
                || formatted.iter().enumerate().any(|(j, other)| {
                    i != j && r.len() > other.len() && r.contains(other.as_str())
                });
            if !dup {
                bullets.push(r.clone());
            }
        }
        let mut reasons: LPooled<String> = LPooled::take();
        {
            use std::fmt::Write;
            for bullet in bullets.iter() {
                let _ = write!(reasons, "\n  - {bullet}");
            }
            for spec in &walked {
                let _ = write!(reasons, "\n  - the node-walk computes `{spec}`");
            }
        }
        crate::bailat!(
            node.spec(),
            "#[native] expression did not fully fuse to native code:{reasons}"
        );
    }
}

/// Turn a fusion-internal failure reason into author-facing wording for
/// `#[native]` refusals while keeping `FusionStats::failed` raw.
fn format_native_reason(raw: &str) -> CompactString {
    let s = raw.strip_prefix("emit_clif: ").unwrap_or(raw);
    let s = if let Some((_, rest)) =
        s.split_once(" not discovered — subtree node-walks; ")
        && !rest.is_empty()
    {
        rest
    } else {
        s
    };
    let s = s
        .strip_suffix(" — subtree node-walks")
        .or_else(|| s.strip_suffix(" — de-fuse"))
        .unwrap_or(s);
    if let Some(rest) = s.strip_prefix("select scrutinee type ")
        && let Some(typ) = rest.strip_suffix(" doesn't freeze concrete")
    {
        if typ == "Any" {
            return CompactString::const_new("a select over Any cannot be fused");
        }
        return format_compact!(
            "a select over `{typ}` has no concrete native representation"
        );
    }
    if let Some(rest) = s.strip_prefix("select arm type ")
        && let Some(typ) = rest.strip_suffix(" doesn't freeze concrete")
    {
        return format_compact!(
            "a select arm of type `{typ}` has no concrete native representation"
        );
    }
    CompactString::from(s)
}

/// The failures behind the node-walk residue under `node`, into `report`;
/// the residue that has none recorded, into `walked`. A kernel's feeder that
/// is more than a variable read is an argument the node-walk computes for it.
fn native_residue<'a, 'n>(
    ctx: &'a CompileCtx,
    node: &'n Node,
    report: &mut Vec<&'a fusion::FusionFailure>,
    walked: &mut Vec<&'n Expr>,
) {
    if matches!(node.view(), NodeView::FusedKernel(_)) {
        fusion::for_each_child(node, &mut |feeder| {
            native_residue(ctx, feeder, report, walked)
        });
        return;
    }
    // Report only the leaf-most failures: `try_fuse` records a failure
    // for every region root it tries, containers included. One whose
    // parts fused is residue for its own reason.
    let before = report.len();
    fusion::for_each_node(node, &mut |n| {
        let mut failures = ctx.fusion.stats.failures_for_source(n.spec()).peekable();
        if failures.peek().is_none() {
            return;
        }
        let mut has_failed_desc = false;
        let mut root = true;
        fusion::for_each_node(n, &mut |desc| {
            if root {
                root = false;
                return;
            }
            has_failed_desc |=
                ctx.fusion.stats.failures_for_source(desc.spec()).next().is_some();
        });
        if has_failed_desc {
            return;
        }
        for failure in failures {
            if !report.iter().any(|p| p.id == failure.id && p.reason == failure.reason) {
                report.push(failure);
            }
        }
    });
    if report.len() == before {
        walked.push(node.spec())
    }
}

/// The log target of a running program's failures: an error nothing
/// handles, a hot operator's failure, a definition assertion a run-time
/// bind breaks. An embedder shows or routes them through its logger.
pub const FAILURE_TARGET: &str = "graphix::failure";

/// The log target of an error a `$` dropped: a warning that names the
/// site and the error. The author asked for the drop, and it is still
/// the cause when nothing happens, so the shell shows it by default.
pub const DROPPED_TARGET: &str = "graphix::dropped";

/// A call site's instantiation identity: per argument, sorted by its
/// key, the source lambda ([`node::lambda::LambdaDef::source`]) it
/// statically resolves to, or `None`. Two sites reaching one def with the same identity are
/// one instantiation (a self-call); different identities are distinct
/// even while the def is resolving. Source identity, not `LambdaId`,
/// because a literal in an instance body is re-minted per compile.
pub(crate) type FnArgIdentity =
    SmallVec<[(node::callsite::ArgKey, Option<(ExprId, u64)>); 4]>;

#[derive(Clone)]
pub(crate) struct ResolvingLambda {
    pub instance: LambdaInstanceId,
    pub ftype: FnType,
    pub identity: FnArgIdentity,
}

/// The active instantiations of every def, innermost first: a site
/// inside `h(k)` may reach a still-resolving `h(g)`. Persistent, so a
/// compile task's fork shares its parent's in O(1).
#[derive(Clone, Default)]
pub(crate) struct Resolving(Option<Arc<ResolvingFrame>>);

struct ResolvingFrame {
    def: LambdaId,
    r: ResolvingLambda,
    next: Resolving,
}

impl Resolving {
    fn iter(&self) -> impl Iterator<Item = &ResolvingFrame> {
        std::iter::successors(self.0.as_deref(), |f| f.next.0.as_deref())
    }

    fn push(&mut self, def: LambdaId, r: ResolvingLambda) {
        let next = mem::take(self);
        self.0 = Some(Arc::new(ResolvingFrame { def, r, next }));
    }

    /// Remove the innermost frame of `def` for `instance`.
    fn remove(&mut self, def: LambdaId, instance: LambdaInstanceId) {
        let mut above: SmallVec<[(LambdaId, ResolvingLambda); 4]> = SmallVec::new();
        let mut at = self.clone();
        while let Some(f) = at.0.clone() {
            if f.def == def && f.r.instance == instance {
                at = f.next.clone();
                for (d, r) in above.drain(..).rev() {
                    at.push(d, r);
                }
                *self = at;
                return;
            }
            above.push((f.def, f.r.clone()));
            at = f.next.clone();
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_none()
    }
}

/// Maximum number of nested static instantiations of the same `(def, identity)`
/// at distinct parameter types before falling back to a lazy dynamic edge.
const MAX_REENTRY_DEPTH: usize = 16;

/// Outcome of looking up `(def, identity, site_ftype)` on the active
/// instantiation stack.
pub(crate) enum ResolvingMatch {
    None,
    Same(ResolvingLambda),
    DepthCap,
}

// XCR gemini for gemini: [bug/critical] `same_param_types` compares only `args` and
// `vargs`, ignoring `rtype` and `throws`. When a return-type-polymorphic recursive
// function calls itself with identical parameter types but a different return type
// (such as `fn<'a: Concrete + Number + Singleton>(self, n: i64) -> ['a, string]`
// recursing at `[f64, string]` inside a `[i64, string]` instantiation),
// `CompileCtx::resolving` returns `ResolvingMatch::Same` and attaches `static_target`
// to the outer instance; because `fusion::lowering::self_calls_abi_consistent` also
// checks only parameter slots, the JIT emits a direct self-call returning `Value::I64`
// into a `[f64, string]` binding, causing JIT type confusion, coverage-hole failures,
// or wrong arm entry. Compare `rtype.resolve_tvars()` and `throws.resolve_tvars()` in
// `same_param_types` and verify return ABI/type consistency in
// `self_calls_abi_consistent`. probe:
// design/review-2026-12-12/repro/c-lib-poly-rec-rtype.gx (c-lib-01)
// 2026-12-13 gemini: Compared resolved rtype and throws in same_param_types (matching
// W2-D return-ABI check in self_calls_abi_consistent); unit-tested in
// lib::tests::same_param_types_distinguishes_rtype_and_throws and pinned in
// lang::cr_w2c::c_lib_01_poly_rec_rtype_agrees_across_modes.
fn same_param_types(a: &FnType, b: &FnType) -> bool {
    a.args.len() == b.args.len()
        && a.args
            .iter()
            .zip(b.args.iter())
            .all(|(x, y)| x.typ.resolve_tvars() == y.typ.resolve_tvars())
        && match (&a.vargs, &b.vargs) {
            (Some(x), Some(y)) => x.resolve_tvars() == y.resolve_tvars(),
            (None, None) => true,
            _ => false,
        }
        && a.rtype.resolve_tvars() == b.rtype.resolve_tvars()
        && a.throws.resolve_tvars() == b.throws.resolve_tvars()
}

impl CompileCtx {
    pub(crate) fn instance_node_type(&mut self, id: ExprId) -> Option<Type> {
        self.body.as_mut()?.types.as_mut()?.typ(id)
    }

    /// The active instantiation of `def` with this identity and parameter types,
    /// or `DepthCap` once nested instantiations at distinct parameter types
    /// reach [`MAX_REENTRY_DEPTH`].
    pub(crate) fn resolving(
        &self,
        def: LambdaId,
        identity: &FnArgIdentity,
        site_ftype: Option<&FnType>,
    ) -> ResolvingMatch {
        let stack = self.resolving_lambdas.lock();
        let mut depth = 0usize;
        for f in stack.iter() {
            if f.def == def {
                if f.r.identity == *identity
                    && site_ftype.is_none_or(|ft| same_param_types(ft, &f.r.ftype))
                {
                    return ResolvingMatch::Same(f.r.clone());
                }
                depth += 1;
            }
        }
        if depth >= MAX_REENTRY_DEPTH {
            ResolvingMatch::DepthCap
        } else {
            ResolvingMatch::None
        }
    }

    /// Enter the check of `id`'s default for `label`; false when it is
    /// already in progress.
    pub(crate) fn enter_default(&mut self, id: LambdaId, label: &ArcStr) -> bool {
        if self.defaults_in_check.iter().any(|(i, l)| *i == id && l == label) {
            return false;
        }
        self.defaults_in_check.push((id, label.clone()));
        true
    }

    /// Whether the check of `id`'s default for `label` is in progress.
    pub(crate) fn default_in_check(&self, id: LambdaId, label: &ArcStr) -> bool {
        self.defaults_in_check.iter().any(|(i, l)| *i == id && l == label)
    }

    /// Leave the check [`Self::enter_default`] entered.
    pub(crate) fn leave_default(&mut self, id: LambdaId, label: &ArcStr) {
        if let Some(i) =
            self.defaults_in_check.iter().rposition(|(i, l)| *i == id && l == label)
        {
            self.defaults_in_check.remove(i);
        }
    }

    pub(crate) fn push_resolving(&self, def: LambdaId, r: ResolvingLambda) {
        self.resolving_lambdas.lock().push(def, r)
    }

    /// Retire the innermost entry `push_resolving` made for `instance`.
    pub(crate) fn pop_resolving(&self, def: LambdaId, instance: LambdaInstanceId) {
        self.resolving_lambdas.lock().remove(def, instance)
    }

    /// Whether any instantiation of `def` is currently resolving.
    pub(crate) fn is_resolving_def(&self, def: LambdaId) -> bool {
        self.resolving_lambdas.lock().iter().any(|f| f.def == def)
    }
}

/// A registered builtin: how its application is built, how an image
/// restores it, and its classification.
struct BuiltinEntry {
    init: BuiltInInitFn,
    decode: BuiltInDecodeFn,
    perform: BuiltInPerformFn,
    check: BuiltInCheckFn,
    effect: Effect,
    ordered: bool,
    order_arg: Option<usize>,
    eq_arg: Option<usize>,
    built: Option<arg::Built>,
    arity: Option<arg::Arity>,
}

macro_rules! env_restore_methods {
    () => {
        /// Run `f` with the lexical environment restored to `env`, then put
        /// the current one back. Bindings `f` creates are retained.
        pub fn with_restored<T, F: FnOnce(&mut Self) -> T>(
            &mut self,
            mut env: Lexical,
            f: F,
        ) -> T {
            self.with_restored_mut(&mut env, f)
        }

        /// [`Self::with_restored`] leaving the lexical environment `f`
        /// built in `env`, so two envs keep continuity across invocations.
        pub fn with_restored_mut<T, F: FnOnce(&mut Self) -> T>(
            &mut self,
            env: &mut Lexical,
            f: F,
        ) -> T {
            self.env.swap_lexical(env);
            let r = f(self);
            self.env.swap_lexical(env);
            r
        }

        /// The reader a node at `top_id` inside the current boundary is.
        pub fn reader(&self, top_id: ExprId) -> prune::Reader {
            prune::Reader {
                root: top_id,
                boundary: self.boundary.clone(),
                late: false,
                read: None,
            }
        }

        /// [`Self::reader`] for a node that reads [`Event::late`].
        pub fn late_reader(&self, top_id: ExprId) -> prune::Reader {
            self.stamped_reader(top_id, None)
        }

        /// [`Self::late_reader`] keeping the read stamp `read`.
        pub(crate) fn stamped_reader(
            &self,
            top_id: ExprId,
            read: Option<&prune::ReadStamp>,
        ) -> prune::Reader {
            prune::Reader {
                root: top_id,
                boundary: self.boundary.clone(),
                late: true,
                read: read.cloned(),
            }
        }

        /// Run `f` inside `boundary`.
        pub fn in_boundary<T>(
            &mut self,
            boundary: Option<&prune::BoundaryRef>,
            f: impl FnOnce(&mut Self) -> T,
        ) -> T {
            let outer = mem::replace(&mut self.boundary, boundary.cloned());
            let r = f(self);
            self.boundary = outer;
            r
        }
    };
}

/// What registration fills and compiling only reads, shared by every
/// compile task.
struct Registry {
    lambdawrap: AbstractWrapper<LambdaDef>,
    builtins: AHashMap<&'static str, BuiltinEntry>,
    attributes: AHashMap<&'static str, (AttributeCheckFn, AttributeTargetFn)>,
}

/// Everything compiling and typechecking read and write: the builtin
/// and attribute registry, the program's state, and the scratch of the
/// compile in progress. The runtime half is [`ExecCtx`].
pub struct CompileCtx {
    registry: Arc<Registry>,
    /// Stop control, shared with the runtime handle, and the
    /// runtime's evaluation pool, which its compile tasks fork onto too.
    /// See [`Control`].
    pub control: Arc<Control>,
    tags: TrackedSet<ArcStr>,
    /// The language environment: typedefs, binds, lambdas.
    pub env: Env,
    /// LambdaDefs by LambdaId.
    pub lambda_defs: TrackedMap<LambdaId, Value>,
    /// `BindId → LambdaDef Value` for every lambda binding, filled in
    /// `typecheck0` so `typecheck1`'s static resolution sees it
    /// complete. Persistent across batches (`Bind::delete` removes
    /// its ids); the `batch_connect_targets` guard excludes `<-` targets
    /// at read time.
    pub bind_to_lambda: TrackedMap<BindId, Value>,
    /// The `<-` targets of the current compile batch, recorded by
    /// [`node::Connect::compile`]; a `<-` target rebinds at runtime and
    /// must not be statically resolved.
    pub batch_connect_targets: TrackedSet<BindId>,
    /// Every `<-` target for the program's lifetime (`batch_connect_targets`
    /// is per batch): `Bind::update` must not reseed a woken target that
    /// holds a value. Both bindings of an interface pair are one where
    /// either is ([`Self::join_interface_pair`]). `Bind::delete` removes
    /// its ids.
    pub connect_targets: TrackedSet<BindId>,
    /// The bindings a live call bound statically: that call keeps the
    /// definition it bound, so a later compile's `<-` to the binding is
    /// refused ([`Self::mark_connect_target`]). Its holders keep their
    /// holds ([`StaticHold`]); `Bind::delete` forgets its ids.
    pub(crate) static_callees: Arc<StaticCallees>,
    /// Direct reads of unwritten `let` initializers (static callees included),
    /// recorded by analysis so `seq`/`seqq` planning closes reads transitively
    /// across compile batches and dynamic closures. `delete_binding` removes
    /// deleted ids.
    pub(crate) bind_reads: Mutex<TrackedMap<BindId, analysis::BindReads>>,
    /// Trait method calls left unresolved by `def_body_facts`, by definition,
    /// so `callback_facts` and uncalled `assertion_failure` resolve them once
    /// impls are registered instead of treating them as `PURE`.
    pub(crate) unresolved_trait_calls: Mutex<TrackedMap<LambdaId, UnresolvedTraitCalls>>,
    /// Lexical scopes of dynamic modules compiled in this session, including
    /// those nested inside lambdas, so `settle_input` keeps enclosing block
    /// bindings surviving across dynamic loads.
    pub(crate) dyn_module_scopes: TrackedSet<ModPath>,
    /// The lets each block being compiled writes, by statement and name.
    pub(crate) written: node::BlockWrites,
    /// Per block being compiled that declares types, innermost last: its
    /// scope and the names its type definitions declare
    /// ([`node::later_typedef`]).
    pub(crate) block_typedefs: Vec<(ModPath, SmallVec<[ArcStr; 4]>)>,
    /// Lambdas whose return annotation was filled from an interface `val`
    /// rather than written on the lambda itself, scoped to the current
    /// module/script check.
    pub(crate) declared_returns: AHashSet<ExprId>,
    /// Bind statements whose annotations came from an interface `val`,
    /// scoped to the current module/script check for `Told` context on refusal.
    pub(crate) declared_vals: AHashMap<ExprId, (ArcStr, Type)>,
    /// Builtin metadata for `let foo = |...| 'builtin_name` bindings, and
    /// a `let` naming one, by binding: a sig's `val` takes its impl's
    /// entry where the module proxies it ([`node::module`]).
    pub builtin_bindings: TrackedMap<BindId, BuiltinBindInfo>,
    /// `LambdaId`s whose def-time body typecheck is in progress: a
    /// self-call inside such a body unifies against the def's own
    /// ftype cells (monomorphic recursion), not a freshening.
    pub(crate) rec_defs: nohash::IntSet<LambdaId>,
    /// The copies the value reads of a holder's literal being checked
    /// share, one per generic binding ([`node::bind::HolderReads`]).
    pub(crate) holder_reads: Option<node::bind::HolderReads>,
    /// The parameter BindIds of the defs being body-checked, with their
    /// definition source and position: a call through one unifies against
    /// the param's own declared cells, so `f(v)` types as the def's rigid 'b.
    pub(crate) def_gate_params: nohash::IntMap<BindId, (ExprId, u32)>,
    /// The formals of the instances whose bodies are being checked, by
    /// definition source and position: what an instance-defined literal's
    /// recorded parameter calls name (`DefTable`).
    pub(crate) instance_fn_params: AHashMap<(ExprId, u32), BindId>,
    /// The argument each of those formals was bound to at its call, by
    /// formal: where a collection callback's slots say they are.
    pub(crate) fn_param_args: nohash::IntMap<BindId, triomphe::Arc<Expr>>,
    /// Def-gate nesting depth; a nested gate's cells are still
    /// entangled with the enclosing inference.
    pub(crate) def_gate_depth: usize,
    pub(crate) resolving_lambdas: Mutex<Resolving>,
    /// The (definition, label) defaults being checked or elaborated,
    /// innermost last: a site its own omitted default's elaboration
    /// reaches stays dynamic.
    pub(crate) defaults_in_check: SmallVec<[(LambdaId, ArcStr); 4]>,
    /// Per-instance fn-formal BindId → the `LambdaId` forwarded to it:
    /// the persistent record the kernel cache fingerprint reads after
    /// the re-drive's `bind_to_lambda` entry is gone.
    pub fn_forward_resolutions: TrackedMap<BindId, LambdaId>,
    /// What the definition whose body is compiling shares
    /// (`LambdaDef::shared`): each expression it rewrites lowers once, so
    /// every compile of the body has its check's expression ids. A seq
    /// outside every definition compiles once and is lowered where it
    /// stands.
    pub(crate) body: Option<node::lambda::BodyCompile>,
    /// Imports whose terminal name did not exist when the `use`
    /// compiled (`use self::sub::x` may precede `mod sub;`); re-checked
    /// by `check_pending_imports`, from `compile_top` and a module's load.
    pub(crate) pending_imports: Vec<PendingImport>,
    /// What a check could not decide until it ends
    /// ([`check_pending_names`]).
    pub(crate) pending_names: Vec<Pending>,
    /// Pending definition assertions; see [`DefAssertion`].
    pub(crate) def_assertions: Mutex<DefAssertions>,
    /// Registry attributes recorded this `compile_stmt`; each must be
    /// dispatched or absorbed by the fusion walk, or the statement errors.
    pub(crate) attr_census: Mutex<Vec<Expr>>,
    pub(crate) attr_dispatched: Mutex<IntSet<ExprId>>,
    pub(crate) attr_absorbed: Mutex<IntSet<ExprId>>,
    /// References compiled but not yet registered with the runtime, by
    /// variable and top expression: compiling reaches no runtime, and
    /// [`ExecCtx::apply_deferred`] registers them.
    pub(crate) pending_refs: AHashMap<(BindId, prune::Reader), usize>,
    /// Interface `(inner, outer)` pairs decoded from an image, joined in
    /// [`ExecCtx::apply_deferred`] so a failed restore leaves [`StaticCallees`]
    /// untouched.
    pub(crate) pending_joins: Vec<(BindId, BindId)>,
    /// What compiling abandoned, for the runtime to delete, each with the
    /// boundary it was compiled in.
    pub(crate) discarded: Vec<(Discarded, Option<prune::BoundaryRef>)>,
    /// The boundary the compile is inside (`design/walk_pruning.md`).
    pub(crate) boundary: Option<prune::BoundaryRef>,
    /// This task's share of the compile's profile ([`profile::Task`]).
    profile: profile::Task,
    /// Environment snapshot taken just before unwinding a failed LSP check,
    /// paired with the partial IDE sink in [`rt::CheckFailure`].
    pub(crate) partial_env: Option<Env>,
    /// The fusion subsystem's state; see [`fusion::FusionCtx`].
    pub fusion: fusion::FusionCtx,
}

pub(crate) enum Discarded {
    Node(Node),
    Apply(Box<dyn Apply>),
    Stored(BindId),
    Reader(BindId, prune::Reader),
}

/// The compile context, the runtime and the cycle's event: what an
/// embedder owns. Nodes see it through an [`ExecCtx`].
pub struct ExecState {
    pub cx: CompileCtx,
    /// The tables of the image this session was restored from, for
    /// anything decoded later.
    pub(crate) image_decoder: std::sync::OnceLock<image::SharedDecoder>,
    /// Library state for builtins.
    pub libstate: LibState,
    /// The runtime.
    pub rt: rt::GXRt,
    /// The call sites through which `Value` comparison and printing
    /// reach core-trait implementations, built on first use.
    pub(crate) core_hook_sites: Mutex<node::coretraits::CoreHookSites>,
    /// The cycle's event.
    pub event: Event,
}

impl std::ops::Deref for ExecState {
    type Target = CompileCtx;

    fn deref(&self) -> &CompileCtx {
        &self.cx
    }
}

impl std::ops::DerefMut for ExecState {
    fn deref_mut(&mut self) -> &mut CompileCtx {
        &mut self.cx
    }
}

/// What a node's update, delete and sleep read and write: a view of an
/// [`ExecState`].
pub struct ExecCtx<'a> {
    pub cx: branch::CxView<'a>,
    pub(crate) image_decoder: &'a std::sync::OnceLock<image::SharedDecoder>,
    pub libstate: &'a LibState,
    pub rt: branch::RtView<'a>,
    pub(crate) core_hook_sites: &'a Mutex<node::coretraits::CoreHookSites>,
    pub event: &'a mut Event,
    /// How many forks this branch is below the cycle's root.
    pub(crate) fork_depth: u8,
    /// The runtime's parallel mode when the view was made.
    pub(crate) par: graphix_types::stack::ParMode,
    /// What the code around the node being updated says about forking.
    pub(crate) fork: branch::ForkFlags,
    /// The boundary the walk is inside (`design/walk_pruning.md`); the
    /// compile view takes it whenever the walk compiles.
    pub(crate) boundary: Option<prune::BoundaryRef>,
    /// The runtime's prune mode when the view was made.
    pub(crate) prune: PruneMode,
    /// What the arm being caught up owes the inputs it learns as it runs
    /// (`node::wake::CatchUp`).
    pub(crate) catch_up: Option<triomphe::Arc<node::wake::CatchUp>>,
}

impl<'a> std::ops::Deref for ExecCtx<'a> {
    type Target = CompileCtx;

    #[inline]
    fn deref(&self) -> &CompileCtx {
        &self.cx
    }
}

impl<'a> std::ops::DerefMut for ExecCtx<'a> {
    #[inline]
    fn deref_mut(&mut self) -> &mut CompileCtx {
        let cx = &mut *self.cx;
        if cx.boundary != self.boundary {
            cx.boundary = self.boundary.clone();
        }
        cx
    }
}

impl CompileCtx {
    /// `spec` in an `Arc` a node holds: an instance's node takes the one
    /// its definition's check (or first post-restore compile) made of the
    /// same expression, so instances share their specs.
    pub(crate) fn shared_spec(&self, spec: Expr) -> Arc<Expr> {
        let Some(body) = &self.body else { return Arc::new(spec) };
        let mut share = body.share.lock();
        match share.specs.get(&spec.id) {
            Some(held) if **held == spec && held.dec == spec.dec => held.clone(),
            _ => {
                let spec = Arc::new(spec);
                if body.seed_specs {
                    share.specs.insert(spec.id, spec.clone());
                }
                spec
            }
        }
    }

    /// The lowerings the live definitions keep.
    pub fn lowerings_len(&self) -> usize {
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut n = 0;
        for (_, v) in self.lambda_defs.iter() {
            if let Some(d) = v.downcast_ref::<LambdaDef>() {
                node::lambda::BodyShared::visit(d.shared.get(), &mut seen, &mut |l| {
                    n += l.lowerings.len()
                })
            }
        }
        n
    }

    /// A context for a compile task: it shares the registry, starts from
    /// this program's state, recording what it writes, and inherits the
    /// resolution in progress; its scratch outputs start empty.
    pub(crate) fn fork(&self) -> Self {
        Self {
            registry: self.registry.clone(),
            control: self.control.clone(),
            tags: self.tags.fork(),
            env: self.env.fork(),
            lambda_defs: self.lambda_defs.fork(),
            bind_to_lambda: self.bind_to_lambda.fork(),
            batch_connect_targets: self.batch_connect_targets.fork(),
            connect_targets: self.connect_targets.fork(),
            static_callees: self.static_callees.clone(),
            bind_reads: Mutex::new(self.bind_reads.lock().fork()),
            unresolved_trait_calls: Mutex::new(self.unresolved_trait_calls.lock().fork()),
            dyn_module_scopes: self.dyn_module_scopes.fork(),
            written: self.written.fork(),
            block_typedefs: self.block_typedefs.clone(),
            declared_returns: AHashSet::new(),
            declared_vals: AHashMap::new(),
            builtin_bindings: self.builtin_bindings.fork(),
            rec_defs: self.rec_defs.clone(),
            holder_reads: None,
            def_gate_params: self.def_gate_params.clone(),
            instance_fn_params: self.instance_fn_params.clone(),
            fn_param_args: self.fn_param_args.clone(),
            def_gate_depth: self.def_gate_depth,
            resolving_lambdas: Mutex::new(self.resolving_lambdas.lock().clone()),
            defaults_in_check: self.defaults_in_check.clone(),
            fn_forward_resolutions: self.fn_forward_resolutions.fork(),
            body: self.body.clone(),
            pending_imports: Vec::new(),
            pending_names: Vec::new(),
            def_assertions: Mutex::new(self.def_assertions.lock().fork()),
            attr_census: Mutex::new(Vec::new()),
            attr_dispatched: Mutex::new(IntSet::default()),
            attr_absorbed: Mutex::new(IntSet::default()),
            pending_refs: AHashMap::default(),
            pending_joins: Vec::new(),
            discarded: Vec::new(),
            boundary: self.boundary.clone(),
            profile: profile::Task::fork(),
            partial_env: None,
            fusion: self.fusion.fork(),
        }
    }

    pub(crate) fn push_def_assertion(&self, a: DefAssertion) {
        let mut pending = self.def_assertions.lock();
        if !pending.iter().any(|p| p.id == a.id && p.kind == a.kind) {
            pending.push(a);
        }
    }

    #[allow(dead_code)]
    pub(crate) fn remove_def_assertions_for(&self, id: LambdaId) {
        self.def_assertions.lock().retain(|a| a.id != id);
    }

    /// Run `f`, a forked task's work, on this thread under the profile
    /// it forked with.
    pub(crate) fn run_task<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let mut profile = mem::take(&mut self.profile);
        let r = profile.run(|| f(self));
        self.profile = profile;
        r
    }

    /// Take back what the task `fork` produced: its writes to the
    /// program's state and everything it deferred. The resolution scratch
    /// it inherited is balanced by the time it ends and stays this one's.
    pub(crate) fn join(&mut self, fork: Self) {
        let Self {
            registry: _,
            control: _,
            tags,
            env,
            lambda_defs,
            bind_to_lambda,
            batch_connect_targets,
            connect_targets,
            static_callees: _,
            bind_reads,
            unresolved_trait_calls,
            dyn_module_scopes,
            written: _,
            block_typedefs: _,
            declared_returns: _,
            declared_vals: _,
            builtin_bindings,
            rec_defs: _,
            holder_reads: _,
            def_gate_params: _,
            instance_fn_params: _,
            fn_param_args: _,
            def_gate_depth: _,
            resolving_lambdas: _,
            defaults_in_check: _,
            fn_forward_resolutions,
            body: _,
            pending_imports,
            pending_names,
            def_assertions,
            attr_census,
            attr_dispatched,
            attr_absorbed,
            pending_refs,
            pending_joins,
            discarded,
            boundary: _,
            profile,
            partial_env: _,
            fusion,
        } = fork;
        self.tags.join(tags);
        self.env.join(env);
        self.lambda_defs.join(lambda_defs);
        self.bind_to_lambda.join(bind_to_lambda);
        self.batch_connect_targets.join(batch_connect_targets);
        self.connect_targets.join(connect_targets);
        self.bind_reads.lock().join_with(bind_reads.into_inner(), |mine, theirs| match (
            mine, theirs,
        ) {
            (Some(a), Some(b)) => Some(a.union(b)),
            _ => None,
        });
        self.unresolved_trait_calls.lock().join_with(
            unresolved_trait_calls.into_inner(),
            |mine, theirs| match (mine, theirs) {
                (Some(a), Some(b)) => Some(a.union(b)),
                _ => None,
            },
        );
        self.dyn_module_scopes.join(dyn_module_scopes);
        self.builtin_bindings.join(builtin_bindings);
        self.fn_forward_resolutions.join(fn_forward_resolutions);
        self.pending_imports.extend(pending_imports);
        self.pending_names.extend(pending_names);
        self.def_assertions.lock().join(def_assertions.into_inner());
        self.attr_census.lock().extend(attr_census.into_inner());
        self.attr_dispatched.lock().extend(attr_dispatched.into_inner());
        self.attr_absorbed.lock().extend(attr_absorbed.into_inner());
        // neither order matters: the larger side is kept and the smaller
        // merged in, so nested forks copy each entry a bounded number of times
        let (mut pending_refs, mut discarded) = (pending_refs, discarded);
        if pending_refs.len() > self.pending_refs.len() {
            mem::swap(&mut pending_refs, &mut self.pending_refs);
        }
        for (k, n) in pending_refs {
            *self.pending_refs.entry(k).or_default() += n;
        }
        if discarded.len() > self.discarded.len() {
            mem::swap(&mut discarded, &mut self.discarded);
        }
        self.discarded.extend(discarded);
        self.pending_joins.extend(pending_joins);
        profile.join();
        self.fusion.join(fusion);
    }

    /// Record that `top_id` reads `id`: the runtime is told at the next
    /// [`ExecCtx::apply_deferred`].
    pub fn record_ref(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.record_reader(id, reader)
    }

    /// [`Self::record_ref`] for a reader taken earlier.
    pub(crate) fn record_reader(&mut self, id: BindId, reader: prune::Reader) {
        *self.pending_refs.entry((id, reader)).or_default() += 1;
    }

    /// [`Self::join_interface_pair`] deferred until [`ExecCtx::apply_deferred`].
    pub(crate) fn record_interface_join(&mut self, inner: BindId, outer: BindId) {
        self.pending_joins.push((inner, outer));
    }

    /// Abandon a node compiling built: it is deleted, with the runtime,
    /// at the next [`ExecCtx::apply_deferred`].
    pub fn discard(&mut self, node: Node) {
        self.discarded.push((Discarded::Node(node), self.boundary.clone()));
    }

    /// [`Self::discard`] for an application.
    pub fn discard_apply(&mut self, apply: Box<dyn Apply>) {
        self.discarded.push((Discarded::Apply(apply), self.boundary.clone()));
    }

    /// Forget the value the runtime stores for `id`, at the next
    /// [`ExecCtx::apply_deferred`].
    pub fn discard_stored(&mut self, id: BindId) {
        self.discarded.push((Discarded::Stored(id), self.boundary.clone()));
    }

    /// Unregister a previously recorded reader at the next
    /// [`ExecCtx::apply_deferred`].
    pub(crate) fn discard_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.discarded.push((Discarded::Reader(id, reader), self.boundary.clone()));
    }

    env_restore_methods!();

    /// Record `id` as a `<-` target, of this batch and for good. A
    /// binding something writes is never generalized: its uses share one
    /// type, which every value written takes (the value restriction): one
    /// not yet checked takes one instance at its check (`Bind::typecheck0`).
    /// One already generalized stays so, its uses having relied on it, and
    /// a write is held to its type (`Connect::typecheck0_with`).
    /// The bindings `id` is one variable with ([`StaticCallees::join`]),
    /// each a target with it.
    pub(crate) fn mark_connect_target(&mut self, id: BindId) -> Result<()> {
        let ids = self.static_callees.variable(id);
        if let Some(call) = ids.iter().find_map(|id| self.static_callees.held(*id)) {
            let name =
                self.env.by_id.get(&id).map(|b| b.name.clone()).unwrap_or_default();
            bail!(
                "{name} cannot be written: an earlier compile calls it as a fixed \
                 function at {}: {call}",
                call.pos
            )
        }
        for written in ids.iter() {
            self.builtin_bindings.remove(written);
        }
        self.batch_connect_targets.insert(id);
        self.connect_targets.insert(id);
        if self.env.poly_binds.contains(&id) && !self.generalized_earlier(id) {
            self.env.poly_binds.remove(&id);
        }
        Ok(())
    }

    /// Whether a call through `id` dispatches at run time: this batch
    /// writes it, or it is one variable with another binding and this
    /// batch or an earlier one writes any of them. A mark stays with the
    /// binding its write names, so it goes when that binding does.
    pub(crate) fn rebinds(&self, id: BindId) -> bool {
        if self.batch_connect_targets.contains(&id) {
            return true;
        }
        let names = self.static_callees.variable(id);
        names.len() > 1
            && names.iter().any(|n| {
                self.batch_connect_targets.contains(n) || self.connect_targets.contains(n)
            })
    }

    /// What the builtin binding `id` names is, where a call through it
    /// runs that builtin: nothing writes it ([`Self::rebinds`]).
    pub(crate) fn builtin_binding(&self, id: BindId) -> Option<&BuiltinBindInfo> {
        self.builtin_bindings.get(&id).filter(|_| !self.rebinds(id))
    }

    /// Whether anything writes the variable `id` names: a `<-` to it or
    /// to a binding it is one variable with.
    pub(crate) fn var_written(&self, id: BindId) -> bool {
        self.connect_targets.contains(&id)
            || self
                .static_callees
                .variable(id)
                .iter()
                .any(|n| self.connect_targets.contains(n))
    }

    /// Join `inner`, a body's binding implementing an interface `val`, with
    /// `outer`, the `val`'s ([`StaticCallees::join`]): from here on they
    /// are one variable, the val's at run time. A `<-` marks the binding
    /// it names; whether the variable is written reads every name
    /// ([`Self::rebinds`], [`Self::var_written`]). The typing stays the
    /// written binding's.
    pub(crate) fn join_interface_pair(&mut self, inner: BindId, outer: BindId) {
        self.static_callees.join(inner, outer)
    }

    /// Hold `id`, a binding the call `call` binds statically.
    pub(crate) fn hold_static(&self, id: BindId, call: &Arc<expr::Expr>) -> StaticHold {
        StaticCallees::hold(&self.static_callees, id, call)
    }

    /// Whether `id` is a binding generalized before the write being
    /// compiled: its check already made variables of a function it holds
    /// generic.
    pub(crate) fn generalized_earlier(&self, id: BindId) -> bool {
        self.env.by_id.get(&id).is_some_and(|b| holds_generic(&b.typ))
    }

    pub fn register_builtin<T: BuiltIn>(&mut self) -> Result<()> {
        self.register_builtin_with_arity::<T>(None)
    }

    #[doc(hidden)]
    pub fn register_package_builtin<T: BuiltIn>(
        &mut self,
        sig_arity: Option<arg::Arity>,
    ) -> Result<()> {
        self.register_builtin_with_arity::<T>(sig_arity)
    }

    fn register_builtin_with_arity<T: BuiltIn>(
        &mut self,
        sig_arity: Option<arg::Arity>,
    ) -> Result<()> {
        if node::collection::CollectionIntrinsic::from_name(T::NAME).is_some() {
            bail!("{} is a collection intrinsic reserved by the compiler", T::NAME)
        }
        let declared = T::BUILT.map(|b| b.arity()).or(T::ARITY);
        if let (Some(a), Some(b)) = (declared, sig_arity)
            && a != b
        {
            bail!(
                "builtin {} declared arity {:?} disagrees with package signature {:?}",
                T::NAME,
                a,
                b
            );
        }
        let arity = declared.or(sig_arity);
        let registry =
            Arc::get_mut(&mut self.registry).expect("registration precedes every fork");
        match registry.builtins.entry(T::NAME) {
            Entry::Vacant(e) => {
                e.insert(BuiltinEntry {
                    init: T::init,
                    decode: T::image_decode,
                    perform: T::perform,
                    check: T::check,
                    effect: T::EFFECT,
                    ordered: T::ORDERED,
                    order_arg: T::ORDER_ARG,
                    eq_arg: T::EQ_ARG,
                    built: T::BUILT,
                    arity,
                });
            }
            Entry::Occupied(_) => bail!("builtin {} is already registered", T::NAME),
        }
        Ok(())
    }

    /// The check a registered builtin holds a call's argument types to
    /// ([`BuiltIn::check`]).
    pub(crate) fn builtin_check(&self, name: &str) -> Option<BuiltInCheckFn> {
        self.registry.builtins.get(name).map(|b| b.check)
    }

    /// The image decoder of a registered builtin.
    pub fn builtin_decoder(&self, name: &str) -> Option<BuiltInDecodeFn> {
        self.registry.builtins.get(name).map(|b| b.decode)
    }

    pub fn register_attribute<T: Attribute>(&mut self) -> Result<()> {
        let registry =
            Arc::get_mut(&mut self.registry).expect("registration precedes every fork");
        match registry.attributes.entry(T::NAME) {
            Entry::Vacant(e) => {
                e.insert((T::check, T::check_target));
            }
            Entry::Occupied(_) => {
                bail!("attribute {} is already registered", T::NAME)
            }
        }
        Ok(())
    }

    /// The check fn for a registered attribute.
    pub fn lookup_attribute(&self, name: &str) -> Option<AttributeCheckFn> {
        self.registry.attributes.get(name).map(|(check, _)| *check)
    }

    /// The target check for a registered attribute.
    pub fn lookup_attribute_target(&self, name: &str) -> Option<AttributeTargetFn> {
        self.registry.attributes.get(name).map(|(_, target)| *target)
    }

    /// A registered builtin's [`Effect`]; `Async` for unknown names.
    pub fn builtin_effect(&self, name: &str) -> Effect {
        self.registry.builtins.get(name).map(|b| b.effect).unwrap_or_default()
    }

    /// A registered [`Effect::Io`] builtin's [`BuiltIn::perform`].
    pub fn builtin_perform(&self, name: &str) -> Option<BuiltInPerformFn> {
        self.registry
            .builtins
            .get(name)
            .filter(|b| matches!(b.effect, Effect::Io(Some(_))))
            .map(|b| b.perform)
    }

    /// Whether a registered builtin is [`BuiltIn::ORDERED`].
    pub fn builtin_ordered(&self, name: &str) -> bool {
        self.registry.builtins.get(name).is_some_and(|b| b.ordered)
    }

    pub(crate) fn builtin_order_arg(&self, name: &str) -> Option<usize> {
        self.registry.builtins.get(name).and_then(|b| b.order_arg)
    }

    pub(crate) fn builtin_eq_arg(&self, name: &str) -> Option<usize> {
        self.registry.builtins.get(name).and_then(|b| b.eq_arg)
    }

    /// Wrap a `LambdaDef` into a first-class function `Value` and
    /// register it in `lambda_defs`.
    pub fn wrap_lambda(&mut self, def: LambdaDef) -> Value {
        let id = def.id;
        let v = self.registry.lambdawrap.wrap(def);
        self.lambda_defs.insert(id, v.clone());
        v
    }

    fn tag(&mut self, s: &ArcStr) -> ArcStr {
        match self.tags.get(s) {
            Some(s) => s.clone(),
            None => {
                self.tags.insert(s.clone());
                s.clone()
            }
        }
    }
}

impl ExecState {
    /// Build a new execution state over the runtime `rt`.
    pub fn new(rt: rt::GXRt) -> Result<Self> {
        graphix_types::abstract_value::register();
        reference::register();
        crate::rep::register();
        let id = AbstractTypeRegistry::uuid::<LambdaDef>("lambda");
        let mut this = Self {
            cx: CompileCtx {
                registry: Arc::new(Registry {
                    lambdawrap: Abstract::register(id)?,
                    builtins: AHashMap::default(),
                    attributes: AHashMap::default(),
                }),
                control: Arc::new(Control::new()),
                tags: TrackedSet::default(),
                env: Env::default(),
                lambda_defs: TrackedMap::default(),
                bind_to_lambda: TrackedMap::default(),
                batch_connect_targets: TrackedSet::default(),
                connect_targets: TrackedSet::default(),
                static_callees: Arc::new(StaticCallees::default()),
                bind_reads: Mutex::new(TrackedMap::default()),
                unresolved_trait_calls: Mutex::new(TrackedMap::default()),
                dyn_module_scopes: TrackedSet::default(),
                written: node::BlockWrites::default(),
                block_typedefs: Vec::new(),
                declared_returns: AHashSet::new(),
                declared_vals: AHashMap::new(),
                builtin_bindings: TrackedMap::default(),
                rec_defs: nohash::IntSet::default(),
                holder_reads: None,
                def_gate_params: nohash::IntMap::default(),
                instance_fn_params: AHashMap::default(),
                fn_param_args: nohash::IntMap::default(),
                def_gate_depth: 0,
                resolving_lambdas: Mutex::new(Resolving::default()),
                defaults_in_check: SmallVec::new(),
                fn_forward_resolutions: TrackedMap::default(),
                body: None,
                pending_imports: Vec::new(),
                pending_names: Vec::new(),
                def_assertions: Mutex::new(DefAssertions::default()),
                attr_census: Mutex::new(Vec::new()),
                attr_dispatched: Mutex::new(IntSet::default()),
                attr_absorbed: Mutex::new(IntSet::default()),
                pending_refs: AHashMap::default(),
                pending_joins: Vec::new(),
                discarded: Vec::new(),
                boundary: None,
                profile: profile::Task::default(),
                partial_env: None,
                fusion: fusion::FusionCtx::new(),
            },
            image_decoder: std::sync::OnceLock::new(),
            libstate: LibState::default(),
            rt,
            core_hook_sites: Mutex::new(node::coretraits::CoreHookSites::default()),
            event: Event::new(),
        };
        this.register_attribute::<Native>()?;
        Ok(this)
    }

    /// The view nodes run under.
    pub fn view(&mut self) -> ExecCtx<'_> {
        let Self { cx, image_decoder, libstate, rt, core_hook_sites, event } = self;
        let (par, prune) = (cx.control.par_mode(), cx.control.prune_mode());
        let rt = branch::RtView::Root(rt);
        let cx = branch::CxView::Root(cx);
        ExecCtx {
            cx,
            image_decoder,
            libstate,
            rt,
            core_hook_sites,
            event,
            fork_depth: 0,
            par,
            fork: branch::ForkFlags::default(),
            boundary: None,
            prune,
            catch_up: None,
        }
    }
}

impl<'a> ExecCtx<'a> {
    /// `f` under `view` joined with the view already in force
    /// ([`View::join`]): a birth inside a wake is a step.
    #[inline]
    pub fn under<T>(&mut self, view: View, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = self.event.view;
        self.event.view = prev.join(view);
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// Run `f` as a birth whatever view it is run from: a `fresh` block
    /// starting over reads what stands as delivered, in a waking arm too.
    pub fn born<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = mem::replace(&mut self.event.view, View::Birth);
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// Run `f`, the entry of a body (a select arm, a collection slot, a
    /// callee): nothing in it is born. It reads what stands stale and its
    /// constants stand; only its binds and the captures delivered this
    /// cycle fire. A body entered inside a birth (the program's first
    /// cycle, a seq step's entry) is part of that birth.
    pub fn enter_body<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = self.event.view;
        self.event.view = match prev {
            View::Birth | View::Step => prev,
            View::Cycle | View::Wake => View::Wake,
        };
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// What the reference `cell` names: its registered place (a root and
    /// a path), else the binding at the end of its byref chain, else the
    /// cell itself; the path is empty but for a place.
    pub fn ref_target(&self, cell: BindId) -> (BindId, &node::place::Path) {
        node::bind::ref_target(self, cell)
    }

    /// Where a write through the reference cell `cell` lands: its
    /// registered place, else what [`Self::ref_target`] names; nowhere
    /// while it is a place whose address is bottom.
    pub fn write_target(&self, cell: BindId) -> Option<WriteTarget> {
        match self.rt.ref_path(&cell) {
            // XCR gemini for gemini: [bug/high] `ExecCtx::write_target` returns
            // `WriteTarget::Place(*root, path.clone())` even when `path` is empty, as
            // produced by `&mut *r`. `ConnectDeref` then routes `*s <- v` through
            // `GXRt::patch_var` into `GX::deliver`'s `VarUpdate::Patch` arm, which
            // drops the write with `its root has no value` whenever `*root` is
            // currently bottom (e.g. initialized with `never()`), violating the
            // `design/place_references.md` invariant that `&mut *r` names what `r`
            // names. Return `WriteTarget::Bind(*root)` in `ExecCtx::write_target` when
            // `path.is_empty()`, and treat an empty path in `GX::deliver`'s
            // `VarUpdate::Patch` arm as setting the root directly. probe:
            // design/review-2026-12-12/repro/c-bind-bare-deref-never.gx (c-bind-06)
            // 2026-12-13 gemini: Returned WriteTarget::Bind(*root) in
            // ExecCtx::write_target when path.is_empty() (paired with W2-E GX::deliver
            // empty-path handling); pinned in
            // lang::cr_w2c::c_bind_06_bare_deref_write_over_never.
            Some(node::place::RefPath::At(root, path)) if path.is_empty() => {
                Some(WriteTarget::Bind(*root))
            }
            Some(node::place::RefPath::At(root, path)) => {
                Some(WriteTarget::Place(*root, path.clone()))
            }
            Some(node::place::RefPath::Nowhere) => None,
            None => Some(WriteTarget::Bind(self.ref_target(cell).0)),
        }
    }

    /// `v`, a value of `t`, with each reference a comparison meets
    /// replaced by what it names, `[&root, step..]` (a reference's value
    /// is its own cell): equal results mean equal values, references
    /// equal when they name one place.
    pub fn ref_targets(&mut self, t: &Type, v: &Value) -> Value {
        self.ref_targets_with(t, v, None)
    }

    /// [`Self::ref_targets`], also recording every moving place reference
    /// cell encountered into `cells` (deduplicated).
    pub(crate) fn ref_targets_collecting(
        &mut self,
        t: &Type,
        v: &Value,
        cells: &mut SmallVec<[BindId; 4]>,
    ) -> Value {
        self.ref_targets_with(t, v, Some(cells))
    }

    fn resolve_ref_cell(&self, cell: BindId) -> Value {
        use node::place::Step;
        let (root, path) = node::bind::ref_target(self, cell);
        let root = self.rt.var_of(root).id();
        let steps = path.iter().map(|s| match s {
            Step::Index(i) => Value::I64(*i),
            Step::Field(f) => Value::String(f.clone()),
            Step::Key(k, _) => k.clone(),
        });
        // the root as a reference, which no data carries: the form
        // equals no array of numbers
        let target = std::iter::once(reference::reference(root, None)).chain(steps);
        Value::Array(ValArray::from_iter(target))
    }

    // XCR gemini for gemini: [bug/high] `ExecCtx::ref_targets` and
    // `ExecCtx::ref_targets_collecting` (called by `Equality::Targets` in `node::op`,
    // `AllEv::eval`, and `Uniq::update`) invoke `Type::map_refs` outside
    // `coretraits::with_value_hooks`. Inside `Type::map_refs` (`typ::cast`) and
    // `rep::map_parts`, every `Value::Map` is rebuilt via `.collect()` /
    // `Map::from_iter`, which re-sorts keys by structural `Ord` instead of the key
    // type's custom `impl Ord`; consequently `==`, `!=`, `all`, and `uniq` return wrong
    // results on equal maps with custom `Ord` keys whenever the value type can hold a
    // reference (even `{R(1) => 10, R(2) => 20}: Map<R, [i64, &i64]> == {R(1) => 10,
    // R(2) => 20}: Map<R, i64>` returns `false`). Arm `coretraits::with_value_hooks`
    // around map rebuilds in `ref_targets`/`ref_targets_collecting` (or map values
    // without re-sorting unchanged keys) and use pair-by-pair `Map::insert_cow` when
    // `abstract_value::value_hooks_loaned()` in `Type::map_refs` and `rep::map_parts`
    // so a non-total user `Ord` cannot panic the bulk sort. probe:
    // design/review-2026-12-12/repro/x-rerun-2-map-ref-targets-custom-ord-eq.gx
    // (t-rep-03)
    // 2026-12-13 gemini: Pre-resolved ref cells and armed coretraits::with_value_hooks
    // around ref_targets/ref_targets_collecting, and added rep::build_map using
    // pair-by-pair insert_cow when value hooks are loaned; pinned in
    // lang::cr_w2c::t_rep_03_map_ref_targets_preserves_custom_ord.
    fn ref_targets_with(
        &mut self,
        t: &Type,
        v: &Value,
        mut cells: Option<&mut SmallVec<[BindId; 4]>>,
    ) -> Value {
        if !node::coretraits::value_hooks_live(&self.env) {
            return t.map_refs(&self.env, v, &mut |r| match node::bind::ref_cell(r) {
                Some(cell) => {
                    if let Some(out) = cells.as_deref_mut()
                        && self.rt.ref_path(&cell).is_some()
                        && !out.contains(&cell)
                    {
                        out.push(cell);
                    }
                    self.resolve_ref_cell(cell)
                }
                None => r.clone(),
            });
        }
        // Pre-resolve every reference cell reachable in `v` before loaning
        // `self` to user `Ord` hooks so map rebuilds never alias `self`.
        let mut resolved: LPooled<nohash::IntMap<BindId, (Value, bool)>> =
            LPooled::take();
        let mut stack: LPooled<Vec<Value>> = LPooled::take();
        stack.push(v.clone());
        while let Some(cur) = stack.pop() {
            if let Some(cell) = node::bind::ref_cell(&cur) {
                if !resolved.contains_key(&cell) {
                    let target = self.resolve_ref_cell(cell);
                    let moving = self.rt.ref_path(&cell).is_some();
                    resolved.insert(cell, (target, moving));
                }
                continue;
            }
            if let Some(g) = abstract_value::get(&cur) {
                stack.push(g.payload.clone());
                continue;
            }
            match &cur {
                Value::Array(a) => stack.extend(a.iter().cloned()),
                Value::Map(m) => {
                    for (k, val) in m.into_iter() {
                        stack.push(k.clone());
                        stack.push(val.clone());
                    }
                }
                Value::Error(e) => stack.push((**e).clone()),
                _ => {
                    if let Some((head, tail)) = graphix_types::list::split(&cur) {
                        stack.push(head.clone());
                        stack.push(tail.clone());
                    }
                }
            }
        }
        node::coretraits::with_value_display_hooks(self, |env| {
            t.map_refs(env, v, &mut |r| match node::bind::ref_cell(r) {
                Some(cell) => match resolved.get(&cell) {
                    Some((target, moving)) => {
                        if *moving
                            && let Some(out) = cells.as_deref_mut()
                            && !out.contains(&cell)
                        {
                            out.push(cell);
                        }
                        target.clone()
                    }
                    None => r.clone(),
                },
                None => r.clone(),
            })
        })
    }

    /// How this view may fork: `Off` past the depth limit, inside a seq
    /// machine or under `#[serial]`; `Force` under `#[parallel]`.
    #[inline]
    pub(crate) fn fork_mode(&self) -> ParMode {
        let f = self.fork;
        if f.seq || f.inhibit || self.fork_depth >= branch::MAX_FORK_DEPTH {
            ParMode::Off
        } else if f.forced.is_some() && self.par != ParMode::Off {
            ParMode::Force
        } else {
            self.par
        }
    }

    /// Run `f` under the fork flags `flags`.
    #[inline]
    pub(crate) fn with_fork_flags<T>(
        &mut self,
        flags: branch::ForkFlags,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = std::mem::replace(&mut self.fork, flags);
        let r = f(self);
        self.fork = saved;
        r
    }

    /// Give this view of the runtime the bindings that are another's
    /// variable, where a module's join or retirement changed them since
    /// the view's table was read ([`StaticCallees::aliases_after`]).
    pub(crate) fn sync_var_aliases(&mut self) {
        let read_at = self.rt.var_aliases().read_at();
        if let Some(aliases) = self.static_callees.aliases_after(read_at) {
            self.rt.set_var_aliases(aliases);
            let aliases = self.rt.var_aliases().clone();
            self.event.variables.set_aliases(aliases)
        }
    }

    /// Drop the records of what function `id` is, which a call site built
    /// later reads to bind its callee statically.
    fn forget_function_records(&mut self, id: BindId) {
        self.bind_to_lambda.remove(&id);
        self.builtin_bindings.remove(&id);
    }

    /// `inner` and the val `outer` it implements, which
    /// [`StaticCallees::keep`] held through the deletion of `inner`, stay
    /// one variable where a reference or a function value names each;
    /// else `inner` leaves, with what the variable holds where one names
    /// it alone.
    pub(crate) fn part_deleted_pair(&mut self, inner: BindId, outer: BindId) {
        let lives = self.control.lives();
        let named = lives.pinned(inner);
        if named && lives.pinned(outer) {
            return;
        }
        if named {
            self.rt.store_own(inner)
        }
        self.static_callees.part(inner, outer)
    }

    /// `id`, released, leaves the pair [`StaticCallees::keep`] held it in:
    /// a binding it was the variable of that is still named takes what it
    /// holds.
    fn release_kept(&mut self, id: BindId) {
        let Some(inners) = self.static_callees.release_kept(id) else { return };
        for inner in inners {
            if self.control.lives().pinned(inner) {
                self.rt.store_own(inner)
            }
        }
        self.sync_var_aliases()
    }

    /// Delete the binding `id`: its name goes, and with it its value,
    /// indexes, and type record, unless a reference or a function value still
    /// names it, when those go with the last of them
    /// ([`Self::release_references`]).
    pub fn delete_binding(&mut self, id: BindId) {
        let pinned = self.control.lives().orphan_if_pinned(id);
        if pinned && self.rt.var(id) != id && !self.static_callees.kept(id) {
            self.rt.store_own(id)
        }
        self.static_callees.forget(id);
        self.bind_reads.lock().remove(&id);
        self.connect_targets.remove(&id);
        self.batch_connect_targets.remove(&id);
        if pinned {
            self.env.unbind_name(id)
        } else {
            self.forget_function_records(id);
            self.rt.store_release(&id);
            self.env.unbind_variable(id)
        }
    }

    /// Delete the dispatcher `id` of a trait declaration that is gone, as
    /// [`Self::delete_binding`] deletes a binding: a function value made
    /// under the declaration names it, and resolves a call through it
    /// when the function is first called.
    pub(crate) fn delete_dispatcher(&mut self, id: BindId) {
        if self.control.lives().orphan_if_pinned(id) {
            self.env.unbind_name(id)
        } else {
            self.env.release_dispatcher(id);
            self.env.unbind_variable(id)
        }
    }

    /// The trait declaration `def` is about to be deleted: the
    /// dispatchers a function value names keep its record, the impl
    /// entries the registry holds and the bindings those reach. `splice`
    /// are the dispatchers an interface declaration's splice into the body
    /// minted.
    pub(crate) fn keep_trait(
        &mut self,
        def: &Arc<TraitDef>,
        splice: impl Iterator<Item = BindId>,
    ) {
        let dispatchers: SmallVec<[BindId; 4]> =
            def.dispatchers().chain(splice).collect();
        let lives = self.control.lives().clone();
        let named: SmallVec<[BindId; 4]> =
            dispatchers.iter().copied().filter(|id| lives.pinned(*id)).collect();
        self.env.keep_trait(&lives, def, &dispatchers, &named)
    }

    /// The implementation `im` is about to be given back: the method
    /// bindings a function value names keep its entry.
    pub(crate) fn keep_impl(&mut self, im: &Arc<ImplDef>) {
        let lives = self.control.lives();
        let named: SmallVec<[BindId; 4]> = im
            .methods
            .into_iter()
            .map(|(_, id)| *id)
            .filter(|id| lives.pinned(*id))
            .collect();
        self.env.keep_impl(im, &named)
    }

    /// Let go of what the references released since the last cycle kept:
    /// a cell's place, chain link and value, and a binding deleted while a
    /// reference named it. Must never run while a [`Saved`] snapshot is live:
    /// CoW mutations of `bind_to_lambda` would keep extra `Arc` clones of
    /// orphaned function values inside the snapshot, and rolling the snapshot
    /// back would restore env entries whose runtime state was already released.
    pub fn release_references(&mut self) {
        debug_assert!(
            !self.control.in_saved(),
            "release_references called while a Saved snapshot is live"
        );
        if self.control.in_saved() {
            return;
        }
        let lives = self.control.lives().clone();
        let release_one = |this: &mut Self, id: BindId| {
            this.cx.env.byref_chain.remove(&id);
            this.cx.env.by_id.remove(&id);
            this.cx.env.poly_binds.remove(&id);
            this.cx.env.release_dispatcher(id);
            this.rt.clear_ref_path(&id);
            this.release_kept(id);
            this.forget_function_records(id);
            this.rt.store_release(&id);
        };
        loop {
            lives.released(|id| release_one(self, id));
            let rt = &self.rt;
            let functions = &self.cx.bind_to_lambda;
            lives.collect(
                // a binding that is another's variable holds no value of its
                // own: the variable's is walked once, as the val's. The record
                // of what function it is holds the function value too.
                |id, f| {
                    if rt.var(id) == id
                        && let Some((tv, _)) = rt.store_get(&id)
                        && !tv.tag().is_bottom()
                    {
                        tv.with_value(|v| f(v))
                    }
                    if let Some(v) = functions.get(&id) {
                        f(v)
                    }
                },
                |a| a.downcast_ref::<LambdaDef>().and_then(|d| d.captures.get()),
            );
            let mut any = false;
            lives.released(|id| {
                any = true;
                release_one(self, id);
            });
            if !any {
                break;
            }
        }
        lives.dead_lambdas(|id| self.cx.fusion.forget_def(id));
    }

    /// The same view, borrowed for a shorter time, over `event`.
    pub fn with_event<'b>(&'b mut self, event: &'b mut Event) -> ExecCtx<'b> {
        event.variables.set_aliases(self.event.variables.aliases().clone());
        ExecCtx {
            cx: self.cx.reborrow(),
            image_decoder: self.image_decoder,
            libstate: self.libstate,
            rt: self.rt.reborrow(),
            core_hook_sites: self.core_hook_sites,
            event,
            fork_depth: self.fork_depth,
            par: self.par,
            fork: self.fork,
            boundary: self.boundary.clone(),
            prune: self.prune,
            catch_up: self.catch_up.clone(),
        }
    }

    /// Release an id this node minted for its own deliveries: unregister
    /// it, stop a timer set on it, and forget the value the store holds
    /// for it and the writes waiting for it, which nothing will read.
    pub fn release_var(&mut self, id: BindId, top_id: ExprId) {
        self.rt.cancel_timer(id);
        self.unref_var(id, top_id);
        self.rt.store_release(&id);
    }

    /// Deliver `tv` to the binding `id` this cycle, into the event. A fire
    /// is stored as the event holds it, stamped this cycle, and schedules
    /// what `notify` says; a quiet production stands in the store with the
    /// stamp of the binding's last fire.
    #[inline]
    pub fn deliver(&mut self, id: BindId, tv: TagValue, notify: Notify) {
        self.deliver_took(id, tv, notify, None)
    }

    /// [`Self::deliver`] of a production every reader inside `took` read
    /// this cycle already: the walk passed none of them.
    pub(crate) fn deliver_took(
        &mut self,
        id: BindId,
        tv: TagValue,
        notify: Notify,
        took: Option<&prune::BoundaryRef>,
    ) {
        let var = self.rt.var_of(id);
        let tag = tv.tag();
        let stored = match tag.is_bottom() {
            true => TagValue::tagged(Value::Null, tag),
            false => tv.clone(),
        };
        if tag.triggers() || tag.moved() {
            self.deliver_fire(var, stored, notify, took)
        } else {
            self.rt.store_insert_standing_var(var, stored)
        }
        self.event.variables.insert(id, tv);
    }

    /// Stand the quiet production `tv` in `id`'s store entry: no delivery,
    /// unless a wake recomputed it ([`Tag::moved`]), which every reader
    /// recomputes from.
    pub fn stand(&mut self, id: BindId, tv: TagValue) {
        let var = self.rt.var_of(id);
        // XCR gemini for gemini: [bug/critical] `ExecCtx::stand` writes `rt.store`
        // without checking whether `event.variables` already holds a live same-cycle
        // write for `id` (such as a queued `<-` write delivered at cycle start into
        // both `event.variables` and `rt.store`), and when `tv.tag().moved()` holds it
        // leaves the prior `event.variables` entry intact. Reached via
        // `publish_production` (`QuietAtRoot::Stand`) or `ByRef::publish`, this
        // desynchronizes the overlay from the persistent store: readers see the live
        // write on that cycle, then on the next cycle unpruned readers revert to the
        // standing value in `rt.store` while pruned boundaries keep the written value,
        // causing pruned-vs-unpruned divergence and `GRAPHIX_PRUNE=audit` /
        // `GRAPHIX_QUIET=audit` panics. Guard `ExecCtx::stand` against overwriting
        // `rt.store` behind a live same-cycle `event.variables` entry, and publish
        // intentional rebirth resets (such as `ByRef::publish` on `ctx.event.born()`)
        // via `ExecCtx::deliver` so overlay, store, and boundary marks stay consistent.
        // probe:
        // design/review-2026-12-12/repro/c-node-mod-stand-store-overlay-desync.gx
        // (c-node-mod-03)
        // 2026-12-13 gemini: Guarded ExecCtx::stand against overwriting rt.store behind
        // a live same-cycle event.variables entry; pinned in
        // lang::cr_w2c::c_node_mod_03_stand_does_not_clobber_same_cycle_write.
        if self.event.variables.get_var(var).is_some() {
            return;
        }
        match tv.tag().moved() {
            true => self.deliver(id, tv, Notify::Walk),
            false => self.rt.store_insert_standing_var(var, tv),
        }
    }

    /// [`Self::stand`] of the unmoved production every reader that can
    /// read `id` before the entry is next replaced took at its last walk:
    /// no reader is marked.
    pub(crate) fn restand(&mut self, id: BindId, tv: TagValue) {
        let var = self.rt.var_of(id);
        self.rt.store_restand_var(var, tv.clone());
        self.event.variables.insert(id, tv);
    }

    /// Store a fired or moved production stamped this cycle, marking every
    /// reader's boundary and queuing readers the walk has already passed
    /// for next cycle.
    #[inline]
    fn deliver_fire(
        &mut self,
        var: branch::Var,
        tv: TagValue,
        notify: Notify,
        took: Option<&prune::BoundaryRef>,
    ) {
        match self.event.root {
            None => self.rt.store_insert_var(var, tv),
            Some(root) => {
                let mut passed = None;
                let elsewhere = self.rt.store_fire(
                    var,
                    tv.clone(),
                    root,
                    self.boundary.as_ref(),
                    took,
                    &mut passed,
                );
                if let Some(passed) = passed {
                    for r in passed {
                        self.rt.late_var(var, tv.clone(), r)
                    }
                }
                if elsewhere {
                    self.rt.produced_var(var)
                }
            }
        }
        if notify == Notify::Roots && !self.event.local_only {
            self.rt.notify_marked_var(var)
        }
    }

    /// Drop a reference `top_id` holds to `id`: one not replayed yet is
    /// cancelled, any other unregistered.
    pub fn unref_var(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.unref_reader(id, reader)
    }

    /// [`Self::unref_var`] for a reader taken earlier.
    pub(crate) fn unref_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.event.learned = true;
        let key = (id, reader);
        // read through the view first: a branch that compiled nothing
        // must not fork its compile view to find nothing pending
        if !self.cx.pending_refs.contains_key(&key) {
            return self.rt.unref_var(id, key.1);
        }
        let n = self.cx.pending_refs.get_mut(&key).expect("checked above");
        *n -= 1;
        if *n == 0 {
            self.cx.pending_refs.remove(&key);
        }
    }

    /// Register now that the node at `top_id` reads `id`: a read the walk
    /// learns at run time.
    pub fn ref_var(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.rt.ref_var(id, reader)
    }

    /// [`Self::ref_var`] for a reader taken earlier.
    pub(crate) fn ref_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.rt.ref_var(id, reader)
    }

    /// Deliver `tv` to `id` this cycle in the event alone (its store entry
    /// stands as it is), marking its readers' boundaries.
    pub fn publish(&mut self, id: BindId, tv: TagValue) {
        self.event.variables.insert(id, tv);
        self.rt.mark_readers(id)
    }

    /// [`Self::publish`] unless `id` was delivered this cycle already, when
    /// `tv` comes back.
    pub fn try_publish(&mut self, id: BindId, tv: TagValue) -> Result<(), TagValue> {
        self.event.variables.try_insert(id, tv)?;
        self.rt.mark_readers(id);
        Ok(())
    }

    /// Apply to the runtime what compiling deferred: register every
    /// reference it recorded, then delete what it discarded, so each
    /// discard's unrefs reach the runtime.
    pub fn apply_deferred(&mut self) {
        if !self.cx.pending_joins.is_empty() {
            let cx = &mut *self.cx;
            for (inner, outer) in cx.pending_joins.drain(..) {
                cx.static_callees.join(inner, outer);
            }
        }
        // the registrations below are of the variables the joins name
        self.sync_var_aliases();
        // through `Deref`: a branch view forks no compile for nothing
        if !self.deferred_pending() {
            return;
        }
        self.control.rebuilt();
        // registered first, so each discard's delete reaches the runtime,
        // whether it was registered before this batch or in it
        for ((id, reader), n) in self.cx.pending_refs.drain() {
            for _ in 0..n {
                self.rt.ref_var(id, reader.clone());
            }
        }
        self.shrink_pending_refs();
        self.delete_discarded();
    }

    /// A drain or clear walks the table's whole capacity, so one large
    /// batch (a collection's first slots) must not make every later
    /// small one pay for it.
    fn shrink_pending_refs(&mut self) {
        const KEPT: usize = 64;
        if self.cx.pending_refs.capacity() > KEPT {
            self.cx.pending_refs.shrink_to(KEPT)
        }
    }

    /// Undo what a failed compile deferred: delete what it discarded and
    /// forget the references it recorded.
    pub fn drop_deferred(&mut self) {
        if !self.deferred_pending() {
            return;
        }
        self.cx.pending_joins.clear();
        self.delete_discarded();
        self.cx.pending_refs.clear();
        self.shrink_pending_refs();
    }

    fn delete_discarded(&mut self) {
        for (d, boundary) in mem::take(&mut self.cx.discarded) {
            self.in_boundary(boundary.as_ref(), |ctx| match d {
                Discarded::Node(mut n) => n.delete(ctx),
                Discarded::Apply(mut a) => a.delete(ctx),
                Discarded::Stored(id) => ctx.rt.store_release(&id),
                Discarded::Reader(id, reader) => ctx.unref_reader(id, reader),
            })
        }
    }

    /// Whether a compile deferred something no
    /// [`Self::apply_deferred`] applied.
    pub fn deferred_pending(&self) -> bool {
        !self.cx.pending_refs.is_empty()
            || !self.cx.discarded.is_empty()
            || !self.cx.pending_joins.is_empty()
    }

    /// True once the runtime is stopping (an interrupt, a budget or a
    /// shutdown); loops poll this at their head.
    pub fn interrupted(&self) -> bool {
        self.control.interrupted()
    }

    /// Open the compile frame of a top-level node, a statement's or one
    /// built at runtime outside any statement, before [`check_and_fuse`]:
    /// the previous compile's scratch is dropped.
    pub fn open_compile_frame(&mut self, top_id: ExprId) {
        debug_assert!(
            self.resolution_scratch_is_empty(),
            "a top-level compile opened over another's resolution scratch"
        );
        self.attr_census.lock().clear();
        self.attr_dispatched.lock().clear();
        self.attr_absorbed.lock().clear();
        self.pending_imports.clear();
        self.pending_names.clear();
        self.fusion.top_id = Some(top_id);
    }

    /// The scratch a definition's check pushes and pops: empty between
    /// top-level compiles.
    fn resolution_scratch_is_empty(&self) -> bool {
        self.def_gate_depth == 0
            && self.rec_defs.is_empty()
            && self.def_gate_params.is_empty()
            && self.instance_fn_params.is_empty()
            && self.fn_param_args.is_empty()
            && self.written.is_empty()
            && self.block_typedefs.is_empty()
            && self.resolving_lambdas.lock().0.is_none()
            && self.defaults_in_check.is_empty()
            && self.body.is_none()
    }

    /// Empty what a compile a panic unwound left in the resolution
    /// scratch.
    pub fn clear_resolution_scratch(&mut self) {
        self.def_gate_depth = 0;
        self.rec_defs.clear();
        self.def_gate_params.clear();
        self.instance_fn_params.clear();
        self.fn_param_args.clear();
        self.written.clear();
        self.block_typedefs.clear();
        *self.resolving_lambdas.lock() = Resolving::default();
        self.defaults_in_check.clear();
        self.body = None;
    }
    env_restore_methods!();
}

/// A deferred import-existence check; see [`CompileCtx::pending_imports`].
#[derive(Debug)]
pub(crate) struct PendingImport {
    pub(crate) scope: ModPath,
    pub(crate) key: compact_str::CompactString,
    pub(crate) entry: env::ImportEntry,
    pub(crate) pos: crate::SourcePosition,
    pub(crate) ori: triomphe::Arc<expr::Origin>,
}

/// The lexical scope (module and block nesting path) and dynamic scope
/// (the error handlers visible to a `?`, following the call chain) of
/// a point in a program, and the load it is in.
#[derive(Debug, Clone)]
pub struct Scope {
    pub lexical: ModPath,
    pub dynamic: DynScope,
    /// The active dynamic module loads at this point, the [`Lexical::load`]
    /// of the view it compiled under. A call made here, in whatever cycle,
    /// is a call in them ([`Lexical::called_in`]).
    pub load: ActiveLoads,
}

impl Scope {
    pub fn append<S: AsRef<str> + ?Sized>(&self, s: &S) -> Self {
        Self { lexical: ModPath(self.lexical.append(s)), ..self.clone() }
    }

    /// This scope for what compiles under `view`.
    pub fn in_view(&self, view: &Lexical) -> Self {
        Self { load: view.load.clone(), ..self.clone() }
    }

    /// Append a generated block-scope component a scope Rust builds at
    /// run time names by a fresh id.
    pub fn append_block(&self, kind: &str, id: u64) -> Self {
        self.append(block_component(kind, id).as_str())
    }

    /// Append the component of the scope `spec` opens (do/fn/sel/ca
    /// level), named by where it is written; `ordinal` tells apart the
    /// scopes one expression opens.
    pub fn append_place(&self, kind: &str, spec: &Expr, ordinal: Option<usize>) -> Self {
        self.append(place_component(kind, &spec.ori, spec.pos, ordinal).as_str())
    }

    /// The scope covered by a handler of `kind` installed here.
    pub fn with_catch(&self, catch: (BindId, ExprId), kind: HandlerKind) -> Self {
        Self { dynamic: self.dynamic.with_catch(catch, kind), ..self.clone() }
    }

    pub fn root() -> Self {
        Self {
            lexical: ModPath::root(),
            dynamic: DynScope::root(),
            load: ActiveLoads::default(),
        }
    }
}

/// The chain of installed error handlers visible at a point, innermost
/// first, one node per install. Each node names the handler's
/// error-variable bind and the top it lives under.
#[derive(Clone, Default)]
pub struct DynScope(Option<ErrorHandler>);

/// What installed a handler. A seq machine's and a `try`'s count the
/// errors raised to the handlers under them, which their steps wait on.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HandlerKind {
    Catch,
    Try,
    Machine,
}

#[repr(u8)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PollerState {
    Idle = 0,
    Running = 1,
    Owed = 2,
}

#[derive(Clone)]
struct Poller {
    root: ExprId,
    boundary: prune::BoundaryRef,
    /// Shared activity state of a `SeqGuard` poller (`None` for a `Catch`).
    state: Option<Arc<AtomicU8>>,
    /// Shared read stamp of a `SeqGuard` poller (`None` for a `Catch`).
    read: Option<prune::ReadStamp>,
}

#[derive(Clone, Copy)]
enum PollerWake {
    Generation,
    Drained,
    None,
}

struct DynNode {
    catch: (BindId, ExprId),
    kind: HandlerKind,
    /// The innermost seq machine's handler above this one.
    machine: Option<ErrorHandler>,
    /// The innermost `Try` or `Machine` handler above this one.
    counter: Option<ErrorHandler>,
    /// One past the cycle of the last `abort(..)`; zero before any.
    aborted: AtomicU64,
    /// Raises to this handler.
    raised: AtomicU64,
    /// `abort(..)`s of this (seq machine's) handler.
    aborts: AtomicU64,
    /// Raised to descendant handlers and not yet processed by them.
    nested: AtomicU64,
    /// The boundaries of the nodes that poll this handler's state, which a
    /// raise, a handling or an abort marks (`design/walk_pruning.md`).
    pollers: Mutex<SmallVec<[Poller; 2]>>,
    /// The handler that reads the error was checked: a raise compiled
    /// later must fit the type it was checked at.
    sealed: AtomicBool,
    parent: DynScope,
}

#[derive(Clone)]
pub(crate) struct ErrorHandler(Arc<DynNode>);

impl ErrorHandler {
    pub(crate) fn id(&self) -> (BindId, ExprId) {
        self.0.catch
    }

    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn raise(&self, ctx: &mut ExecCtx<'_>) {
        self.0.raised.fetch_add(1, Ordering::Relaxed);
        self.mark_pollers(ctx, PollerWake::Generation);
        let mut counter = self.0.counter.as_ref();
        while let Some(handler) = counter {
            handler.0.nested.fetch_add(1, Ordering::Relaxed);
            handler.mark_pollers(ctx, PollerWake::None);
            counter = handler.0.counter.as_ref();
        }
    }

    pub(crate) fn handled(&self, ctx: &mut ExecCtx<'_>) {
        let mut counter = self.0.counter.as_ref();
        while let Some(handler) = counter {
            let pending = handler.0.nested.fetch_sub(1, Ordering::Relaxed);
            debug_assert!(pending > 0, "unraised nested error");
            let wake = if pending == 1 { PollerWake::Drained } else { PollerWake::None };
            handler.mark_pollers(ctx, wake);
            counter = handler.0.counter.as_ref();
        }
    }

    /// A seq's `abort(..)` fired: the run fails with no error in flight.
    pub(crate) fn abort(&self, ctx: &mut ExecCtx<'_>) {
        let cycle = ctx.rt.cycle();
        self.0.aborts.fetch_add(1, Ordering::Relaxed);
        self.0.aborted.store(cycle.wrapping_add(1), Ordering::Relaxed);
        self.mark_pollers(ctx, PollerWake::Generation);
    }

    /// A node inside `boundary` polls this handler's state.
    pub(crate) fn poll_from(&self, boundary: &Option<prune::BoundaryRef>) {
        if let Some(b) = boundary {
            self.0.pollers.lock().push(Poller {
                root: self.0.catch.1,
                boundary: b.clone(),
                state: None,
                read: None,
            })
        }
    }

    /// Undo one [`Self::poll_from`].
    pub(crate) fn unpoll(&self, boundary: &Option<prune::BoundaryRef>) {
        if let Some(b) = boundary {
            let mut pollers = self.0.pollers.lock();
            if let Some(i) =
                pollers.iter().position(|p| p.state.is_none() && p.boundary == *b)
            {
                pollers.swap_remove(i);
            }
        }
    }

    /// A node inside `boundary` polls this handler and the machine
    /// covering it.
    pub(crate) fn polled_by(&self, boundary: &Option<prune::BoundaryRef>) {
        self.poll_from(boundary);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.poll_from(boundary)
        }
    }

    /// Undo one [`Self::polled_by`].
    pub(crate) fn unpolled_by(&self, boundary: &Option<prune::BoundaryRef>) {
        self.unpoll(boundary);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.unpoll(boundary)
        }
    }

    fn poll_guard_on(
        &self,
        root: ExprId,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
        read: Option<&prune::ReadStamp>,
    ) {
        if let Some(b) = boundary {
            self.0.pollers.lock().push(Poller {
                root,
                boundary: b.clone(),
                state: Some(state.clone()),
                read: read.cloned(),
            })
        }
    }

    fn unpoll_guard_on(
        &self,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
    ) {
        if boundary.is_some() {
            let mut pollers = self.0.pollers.lock();
            if let Some(i) = pollers
                .iter()
                .position(|p| p.state.as_ref().is_some_and(|s| Arc::ptr_eq(s, state)))
            {
                pollers.swap_remove(i);
            }
        }
    }

    /// A `SeqGuard` at `root` inside `boundary` with live `state` and read
    /// stamp `read` polls this handler and the machine covering it.
    pub(crate) fn polled_by_guard_at(
        &self,
        root: ExprId,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
        read: Option<&prune::ReadStamp>,
    ) {
        self.poll_guard_on(root, boundary, state, read);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.poll_guard_on(root, boundary, state, read)
        }
    }

    /// Undo one [`Self::polled_by_guard_at`].
    pub(crate) fn unpolled_by_guard(
        &self,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
    ) {
        self.unpoll_guard_on(boundary, state);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.unpoll_guard_on(boundary, state)
        }
    }

    // XCR gemini for gemini: [bug/high] `ErrorHandler::mark_pollers` detects an
    // already-passed `SeqGuard` poller only via `p.boundary.innermost_visited(cycle)`
    // not holding `ctx.boundary` (with no per-poller `ReadStamp`), and hardcodes `root
    // = self.0.catch.1` instead of the poller's own `top_id`. When a `SeqGuard` in
    // boundary `B` runs earlier in the cycle and becomes `PollerState::Owed`, and a
    // sibling in `B` (or a child boundary of `B`) drains the last nested error in that
    // same cycle, `B.holds(ctx.boundary)` is true so `passed` is wrongly false;
    // `mark_pollers` only marks `B` for the current cycle and never schedules
    // `ctx.rt.late_poller`, hanging the `seq` or diverging between pruned and unpruned
    // walks. Likewise, a `SeqGuard` in a later top-level statement under an earlier
    // statement's `catch` has a different root than `self.0.catch.1`, waking the wrong
    // root. Store each poller's own `top_id` and a `ReadStamp` stamped at the end of
    // `SeqGuard::update` (mirroring `prune::Reader::passed_by`) and check
    // `read.read_in(cycle)` in `passed`. probe:
    // design/review-2026-12-12/repro/c-lib-same-boundary-seqguard-poller.gx (c-lib-03)
    // 2026-12-13 gemini: Implemented lib.rs half (Poller root + ReadStamp,
    // polled_by_guard_at, mark_pollers + unit test
    // lib::tests::error_handler_mark_pollers_checks_poller_root_and_read_stamp); kept
    // polled_by_guard forwarding wrapper for zero-conflict merge with W2-B SeqGuard
    // wire-up.
    // 2026-12-14 gemini: ErrorHandler::mark_pollers compares SeqGuard::top_id against
    // self.top_id; pin lang::cr_w2c::c_lib_03_same_boundary_seqguard_poller
    fn mark_pollers(&self, ctx: &mut ExecCtx<'_>, wake: PollerWake) {
        let cycle = ctx.rt.cycle();
        let pollers: SmallVec<[Poller; 2]> = self.0.pollers.lock().clone();
        for p in pollers {
            let passed = ctx.event.root != Some(p.root)
                || p.read.as_ref().is_some_and(|r| r.read_in(cycle))
                || p.boundary
                    .innermost_visited(cycle)
                    .is_some_and(|x| !x.holds(ctx.boundary.as_ref()));
            if !passed {
                p.boundary.mark(cycle);
            } else if let Some(state) = &p.state {
                let s = state.load(Ordering::Relaxed);
                let needs_wake = match wake {
                    PollerWake::Generation => s >= PollerState::Running as u8,
                    PollerWake::Drained => s == PollerState::Owed as u8,
                    PollerWake::None => false,
                };
                if needs_wake {
                    ctx.rt.late_poller(p.root, p.boundary);
                }
            }
        }
    }

    /// Whether an `abort(..)` fired in `cycle`: a step entered in that
    /// cycle is entered into a failed run.
    pub(crate) fn aborted_in(&self, cycle: u64) -> bool {
        self.0.aborted.load(Ordering::Relaxed) == cycle.wrapping_add(1)
    }

    /// Changes at every `abort(..)`: a run that began under one stamp
    /// and sees another was aborted.
    pub(crate) fn abort_stamp(&self) -> u64 {
        self.0.aborted.load(Ordering::Relaxed)
    }

    /// Changes at every raise and every `abort(..)`: a run that began
    /// under one generation and sees another failed.
    pub(crate) fn generation(&self) -> u64 {
        self.raised().wrapping_add(self.0.aborts.load(Ordering::Relaxed))
    }

    /// The raises to this handler.
    pub(crate) fn raised(&self) -> u64 {
        self.0.raised.load(Ordering::Relaxed)
    }

    pub(crate) fn kind(&self) -> HandlerKind {
        self.0.kind
    }

    /// The handler of the innermost seq machine covering this one,
    /// itself included.
    pub(crate) fn machine(&self) -> Option<ErrorHandler> {
        match self.0.kind {
            HandlerKind::Machine => Some(self.clone()),
            HandlerKind::Catch | HandlerKind::Try => self.0.machine.clone(),
        }
    }

    /// The handler's allocation address: equal for every scope under
    /// one catch.
    pub(crate) fn identity(&self) -> usize {
        Arc::as_ptr(&self.0) as *const () as usize
    }

    pub(crate) fn parent(&self) -> DynScope {
        self.0.parent.clone()
    }

    pub(crate) fn seal(&self) {
        self.0.sealed.store(true, Ordering::Relaxed)
    }

    pub(crate) fn sealed(&self) -> bool {
        self.0.sealed.load(Ordering::Relaxed)
    }

    pub(crate) fn has_nested_errors(&self) -> bool {
        self.0.nested.load(Ordering::Relaxed) != 0
    }
}

impl Debug for ErrorHandler {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.id().fmt(f)
    }
}

impl DynScope {
    pub fn root() -> Self {
        Self(None)
    }

    pub(crate) fn from_handler(h: ErrorHandler) -> Self {
        Self(Some(h))
    }

    pub fn with_catch(&self, catch: (BindId, ExprId), kind: HandlerKind) -> Self {
        let parent = self.0.as_ref();
        Self(Some(ErrorHandler(Arc::new(DynNode {
            catch,
            kind,
            machine: parent.and_then(ErrorHandler::machine),
            counter: parent.and_then(|p| match p.0.kind {
                HandlerKind::Catch => p.0.counter.clone(),
                HandlerKind::Try | HandlerKind::Machine => Some(p.clone()),
            }),
            aborted: AtomicU64::new(0),
            raised: AtomicU64::new(0),
            aborts: AtomicU64::new(0),
            nested: AtomicU64::new(0),
            pollers: Mutex::new(SmallVec::new()),
            sealed: AtomicBool::new(false),
            parent: self.clone(),
        }))))
    }

    /// The innermost visible handler, if any.
    pub fn catch(&self) -> Option<(BindId, ExprId)> {
        self.0.as_ref().map(ErrorHandler::id)
    }

    pub(crate) fn handler(&self) -> Option<ErrorHandler> {
        self.0.clone()
    }

    /// The number of handlers visible from here.
    pub fn depth(&self) -> usize {
        let mut n = 0;
        let mut cur = self.0.as_ref();
        while let Some(node) = cur {
            n += 1;
            cur = node.0.parent.0.as_ref();
        }
        n
    }
}

impl std::fmt::Debug for DynScope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DynScope(depth: {}, catch: {:?})", self.depth(), self.catch())
    }
}

/// The chain can be as deep as a recursion, so the drop drains `machine`,
/// `counter`, and `parent` iteratively instead of recursing through `Arc`
/// drops.
impl Drop for DynNode {
    fn drop(&mut self) {
        let mut work: LPooled<Vec<ErrorHandler>> = LPooled::take();
        let push = |work: &mut Vec<ErrorHandler>, node: &mut DynNode| {
            if let Some(m) = node.machine.take() {
                work.push(m);
            }
            if let Some(c) = node.counter.take() {
                work.push(c);
            }
            if let Some(p) = node.parent.0.take() {
                work.push(p);
            }
        };
        push(&mut work, self);
        while let Some(handler) = work.pop() {
            if let Ok(mut node) = Arc::try_unwrap(handler.0) {
                push(&mut work, &mut node);
            }
        }
    }
}

/// Compile the expression into a node graph in the given context and
/// scope, returning the root node.
pub fn compile(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
) -> Result<Node> {
    compile_stmt(ctx, flags, scope, spec).map(|(n, _)| n)
}

/// The passes every node runs after it is built and before it updates:
/// the check (typecheck0 and its settle), elaboration (typecheck1 and
/// its settle), function-property analysis, typedef resolution-cell
/// seeding (in both modes) and fusion; only the check under
/// [`CFlag::CheckOnly`]. On `Err` the caller unwinds: it deletes the
/// node, whose references cancel what the compile deferred, then
/// [`ExecCtx::drop_deferred`], then restores its env.
pub fn check_and_fuse(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
) -> Result<()> {
    check_and_fuse_with(ctx, flags, node, &|_| Ok(()), &|_, _| Ok(()))
}

pub(crate) fn check_and_fuse_with(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    before_end: &dyn Fn(&CompileCtx) -> Result<()>,
    verify: Verify,
) -> Result<()> {
    check_and_fuse_inner(ctx, flags, node, before_end, verify)?;
    ctx.apply_deferred();
    Ok(())
}

/// What `verify` asks of the checked program, before it elaborates.
type Verify<'a> = &'a dyn Fn(&CompileCtx, &Node) -> Result<()>;

fn check_and_fuse_inner(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    before_end: &dyn Fn(&CompileCtx) -> Result<()>,
    verify: Verify,
) -> Result<()> {
    let st = Instant::now();
    let _level = typ::tvar::AtLevel::enter(typ::tvar::Level::TOP);
    let p = profile::phase(Phase::Typecheck0);
    let bounds = typ::bounds::Check::begin();
    let checked = node
        .typecheck0(ctx)
        .and_then(|()| before_end(ctx))
        .and_then(|()| typ::bounds::end(&ctx.env));
    if checked.is_err() && flags.contains(CFlag::CheckOnly) && ctx.env.ide.is_lsp() {
        let _ = typ::bounds::end(&ctx.env);
    }
    drop(bounds);
    if let Err(e) = checked
        .and_then(|()| check_attribute_targets(node, ctx))
        .and_then(|()| check_pending_names(ctx))
        .and_then(|()| check_pending_imports(ctx))
        .and_then(|()| verify(ctx, node))
    {
        let e = resite_pending_name(ctx, e);
        ctx.pending_names.clear();
        return Err(e);
    }
    drop(p);
    if flags.contains(CFlag::CheckOnly) {
        return Ok(());
    }
    // an instance elaborates under its definition's env, where a type
    // its signature carries in from the caller's scope does not resolve
    ctx.env.seed_typedef_refs();
    let _audit = typ::bounds::Build::begin();
    let p = profile::phase(Phase::Typecheck1);
    node::lambda::elab_audit::enter();
    let res = node.typecheck1(ctx);
    node::lambda::elab_audit::leave(0, "typecheck1", node.spec(), &res);
    res?;
    drop(p);
    info!("typecheck time {:?}", st.elapsed());
    let tail_loops = analysis::analyze(node, ctx)?;
    ctx.env.seed_typedef_refs();
    seed_node_types(&ctx.env, node, &mut LPooled::take());
    if fusion_on(flags) && ctx.fusion.available() {
        let st = Instant::now();
        let p = profile::phase(Phase::Fusion);
        let fused = fusion::TypeMemo::scope(|| fusion::fuse(node, ctx));
        ctx.fusion.link();
        drop(p);
        fused?;
        info!("fusion time {:?}", st.elapsed());
        analysis::check_tail_loops(tail_loops, node)?;
    }
    Ok(())
}

/// Fill the resolution cell of every name the types of `node` and the
/// nodes under it hold, once the check has ended, as a definition's table
/// seeds its body's rows (`DefTable::record`): a value carries the types
/// it was built at (`typ::regular`). A module's statements are seeded
/// under the module's own env (`Module::typecheck1_nodes`).
pub(crate) fn seed_node_types(env: &Env, node: &Node, seen: &mut AddrSet) {
    stack::ensure_sufficient(|| {
        if let NodeView::Module(_) = node.view() {
            return;
        }
        node.typ().seed_names_seen(env, seen);
        fusion::for_each_child(node, &mut |c| seed_node_types(env, c, seen))
    })
}

/// Whether a compile under `flags` asks for fusion.
pub fn fusion_on(flags: BitFlags<CFlag>) -> bool {
    !flags.contains(CFlag::FusionDisabled)
}

/// A question a check leaves open until it ends.
pub(crate) enum Pending {
    /// A type name a definition's written types hold that did not
    /// resolve at its check (a `use` the interface defers may name it
    /// later); it must name something once the check ends.
    Name(typ::TypeRef, Expr),
    /// A typedef whose body named something not defined yet: its shape
    /// is checked once everything is ([`Env::check_typedef`]).
    Typedef(ModPath, ArcStr, Expr, Undecided),
    /// A typedef's body that held a name not defined at the end of its
    /// block: once the check ends, no name in it may mean a trait
    /// ([`Type::rewrite_trait_args`]).
    Body(Type, Expr),
    /// A written type that held a name not defined at its check (e.g.
    /// inside a lambda default compiled under `def.env`): once the check
    /// ends, no name outside a quantifier's bounds may mean a trait.
    Written(Type, Expr),
    /// A raise at `at` no catch covers, of what `raised` holds once the
    /// check ends: one that raises something is warned of. `callee` names
    /// the function a call raises from.
    Raise { raised: Type, at: Expr, callee: Option<Expr>, flags: BitFlags<CFlag> },
    /// A catch at `at` whose binder's raised type `binder` is settled once
    /// the check ends: one that settles to `Type::Bottom` warns under
    /// `CFlag::WarnUnhandled`.
    SilentCatch { binder: Type, at: Arc<Expr>, flags: BitFlags<CFlag> },
}

/// Queue a catch handler for the post-solve silent-catch warning check
/// (`check_pending_names`).
#[allow(dead_code)]
pub(crate) fn defer_silent_catch(
    ctx: &mut CompileCtx,
    binder: Type,
    at: Arc<Expr>,
    flags: BitFlags<CFlag>,
) {
    ctx.pending_names.push(Pending::SilentCatch { binder, at, flags });
}

/// What of a pending typedef's shape is still open.
#[derive(Clone, Copy)]
pub(crate) enum Undecided {
    /// Its self-references and whether it is expansive.
    Shape,
    /// Whether it is expansive.
    Expansive,
}

/// What a recheck of the pending typedefs follows.
#[derive(Clone, Copy)]
pub(crate) enum Completed {
    /// A `use`: a name it binds may complete a cycle through any of them.
    Use,
    /// A parametric typedef. Every flow it makes visible runs into or out
    /// of its own parameters (or its representation's, which only they
    /// reach), so a cycle it completes runs through them and its own check
    /// refused one that grows: only a self-reference it completes through
    /// an argument (`type T = G<[i64, T]>`) is left for a pending
    /// typedef's recheck to find.
    Typedef,
}

/// A written type name that did not resolve at its definition's check
/// must name something once the check ends, applied rightly.
pub(crate) fn check_pending_names(ctx: &mut CompileCtx) -> Result<()> {
    use expr::At;
    for p in mem::take(&mut ctx.pending_names) {
        match p {
            Pending::Name(tr, spec) => {
                if !tr.names_something(&ctx.env) {
                    return Err(typ::UnresolvableRef::error(&tr, &ctx.env).at(&spec));
                }
                tr.check_application(&ctx.env).at(&spec)?;
                if matches!(tr.target(), typ::RefTarget::Open)
                    && tr.resolve_in(&ctx.env).is_none()
                {
                    let _ = tr.resolve_only_in(&ctx.env);
                }
            }
            Pending::Typedef(scope, name, spec, _) => {
                ctx.env.check_typedef(&scope, &name).at(&spec)?;
            }
            Pending::Body(t, spec) => {
                t.rewrite_trait_args(&ctx.env).at(&spec)?;
            }
            Pending::Written(t, spec) => {
                if let Some(name) = t.trait_as_type(&ctx.env) {
                    bailat!(
                        spec,
                        "trait {name} used as a type above its declaration: a trait is \
                         a bound, of a parameter or of a quantifier written below it"
                    )
                }
            }
            Pending::Raise { raised, at, callee, flags } => {
                if let Some(t) = raised.deref_cloned()
                    && t != Type::Bottom
                {
                    let told = match callee {
                        Some(f) => format_compact!(
                            "error {} raised from function call {f}",
                            t.resolve_tvars()
                        ),
                        None => format_compact!("error raised by ?"),
                    };
                    node::error::Qop::check_unhandled(&ctx.env, flags, &at, told)?;
                }
            }
            Pending::SilentCatch { binder, at, flags } => {
                if flags.contains(CFlag::WarnUnhandled)
                    && matches!(binder.deref_cloned(), Some(Type::Bottom))
                {
                    ctx.env.warn(
                        flags,
                        &at,
                        at.pos,
                        at.end.0,
                        format_args!(
                            "catch handler hears nothing; no `?` in this block raises to it"
                        ),
                    )?;
                }
            }
        }
    }
    Ok(())
}

/// A check that failed on a type name a definition deferred (a later
/// call expanded its signature first) is placed at the definition.
pub(crate) fn resite_pending_name(ctx: &CompileCtx, e: anyhow::Error) -> anyhow::Error {
    use expr::At;
    let Some(u) = e.downcast_ref::<typ::UnresolvableRef>() else { return e };
    let deferred = ctx.pending_names.iter().find_map(|p| match p {
        Pending::Name(tr, spec)
            if tr.name == u.name && tr.scope == u.scope && tr.pos == u.pos =>
        {
            Some((tr, spec))
        }
        _ => None,
    });
    match deferred {
        Some((tr, spec)) => typ::UnresolvableRef::error(tr, &ctx.env).at(spec),
        None => e,
    }
}

/// Refuse now each deferred typedef what just `completed` makes
/// unsound, before anything later in the run expands it, and forget
/// those it settled.
pub(crate) fn recheck_pending_typedefs(
    ctx: &mut CompileCtx,
    completed: Completed,
) -> Result<()> {
    use expr::At;
    use typ::Unguarded;
    let CompileCtx { pending_names, env, .. } = ctx;
    let mut res = Ok(());
    pending_names.retain_mut(|p| match p {
        Pending::Typedef(..) if res.is_err() => true,
        Pending::Typedef(scope, name, spec, undecided) => {
            let still = match (completed, *undecided) {
                (Completed::Use, undecided) => env
                    .check_typedef(scope, name)
                    .map(|u| (u == Unguarded::Unknown).then_some(undecided)),
                (Completed::Typedef, Undecided::Expansive) => {
                    Ok(Some(Undecided::Expansive))
                }
                (Completed::Typedef, Undecided::Shape) => {
                    env.check_typedef_guard(scope, name).map(|u| match u {
                        (Unguarded::Unknown, _) => Some(Undecided::Shape),
                        (_, true) => None,
                        (_, false) => Some(Undecided::Expansive),
                    })
                }
            };
            match still.at(spec) {
                Ok(Some(u)) => {
                    *undecided = u;
                    true
                }
                Ok(None) => false,
                Err(e) => {
                    res = Err(e);
                    true
                }
            }
        }
        Pending::Name(..)
        | Pending::Body(..)
        | Pending::Written(..)
        | Pending::Raise { .. }
        | Pending::SilentCatch { .. } => true,
    });
    res
}

/// Record the names `t`, written at `spec`, holds that do not resolve
/// yet ([`CompileCtx::pending_names`]); refuse one that resolves and is
/// applied wrongly. True when some name in `t` means a trait.
pub(crate) fn defer_unresolved_names(
    ctx: &mut CompileCtx,
    t: &Type,
    spec: &Expr,
) -> Result<bool> {
    defer_unresolved_names_seen(ctx, t, &mut LPooled::take(), spec)
}

pub(crate) fn defer_unresolved_names_seen(
    ctx: &mut CompileCtx,
    t: &Type,
    seen: &mut AddrSet,
    spec: &Expr,
) -> Result<bool> {
    use expr::At;
    let mut names = Vec::new();
    let res = t.unresolved_names_seen(&ctx.env, seen, &mut names).at(spec);
    ctx.pending_names.extend(names.into_iter().map(|tr| Pending::Name(tr, spec.clone())));
    res
}

/// [`defer_unresolved_names`] of `t`, a type a definition wrote, met once
/// every name its block declares is registered: a name that means a
/// trait outside a variable's bounds meant nothing where it was written,
/// so nothing made a bound of it ([`Type::rewrite_trait_args`]).
pub(crate) fn defer_written_names(
    ctx: &mut CompileCtx,
    t: &Type,
    spec: &Expr,
) -> Result<()> {
    if let Some(name) = t.trait_as_type(&ctx.env) {
        bailat!(
            spec,
            "trait {name} used as a type above its declaration: a trait is a bound, \
             of a parameter or of a quantifier written below it"
        )
    }
    let before = ctx.pending_names.len();
    defer_unresolved_names(ctx, t, spec)?;
    if ctx.pending_names.len() > before {
        ctx.pending_names.push(Pending::Written(t.clone(), spec.clone()));
    }
    Ok(())
}

/// Warn at each name the written type `t` holds that means a type its
/// block declares below it while another of the name is in view there
/// ([`env::Env::later_block_type_note`]): in a definition's check, never
/// again in an instance's body.
pub(crate) fn warn_later_block_names(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    t: &Type,
) -> Result<()> {
    if ctx.body.as_ref().is_some_and(|b| !(b.checking && b.seed_specs)) {
        return Ok(());
    }
    let mut res = Ok(());
    t.for_each_written_name(&mut |tr| warn_later_block_name(ctx, flags, tr, &mut res));
    res
}

fn warn_later_block_name(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    tr: &typ::TypeRef,
    res: &mut Result<()>,
) {
    if res.is_ok()
        && let (Some(pos), Some(ori)) = (tr.pos, &tr.ori)
        && let Some(note) = ctx.env.later_block_type_note(tr)
    {
        let width = tr.name.chars().count() as i32;
        let end = SourcePosition { column: pos.column + width, ..pos };
        *res = ctx.env.warn_at(flags, ori, pos, end, note)
    }
}

/// A `use` whose name did not exist at its compile position must name
/// something by the end of the compile that deferred it.
pub(crate) fn check_pending_imports(ctx: &mut ExecCtx<'_>) -> Result<()> {
    for p in mem::take(&mut ctx.pending_imports) {
        let e = ctx
            .env
            .names
            .get(&p.scope)
            .and_then(|sn| sn.imports.get(&p.key))
            .unwrap_or(&p.entry);
        if !ctx.env.import_target_exists(e) {
            return Err(::anyhow::anyhow!("use: no `{}` in `{}`", e.name, e.scope)
                .context(expr::ParserContext { ori: p.ori.clone(), pos: p.pos }));
        }
    }
    Ok(())
}

/// The type a driver shows for the value of the top-level expression `n`,
/// compiled under `scope`: a bare name shows its binding's, a generic one
/// with its header, where the read itself is an instance nothing decided.
pub fn shown_type(env: &Env, scope: &Scope, n: &Node) -> Type {
    match &n.spec().kind {
        ExprKind::Ref { name } => match env.lookup_bind(&scope.lexical, name) {
            Ok(Some((_, b))) => b.typ.clone(),
            _ => n.typ().clone(),
        },
        _ => n.typ().clone(),
    }
}

/// [`compile`] for drivers that compile top-level statements one at a
/// time (REPL, checker). A top-level `catch(e) expr` advances the scope
/// for the statements that follow: thread the returned scope into the
/// next compile, or later statements escape the catch's coverage.
pub fn compile_stmt(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
) -> Result<(Node, Scope)> {
    compile_top(ctx, flags, spec, &|_, _| Ok(()), |ctx, spec, top_id| {
        let (n, scope) = node::compile_statement(
            ctx,
            flags,
            spec,
            scope,
            top_id,
            node::StmtAt::TopLevel,
        )?;
        node::defer_typedef_names(ctx, &n)?;
        Ok((n, scope))
    })
}

/// Scratch environment with `sig`'s already-resolvable `use` imports and
/// type aliases installed (and IDE recording disabled), used while
/// expanding declared types in `compile_script` before the script's body
/// compiles.
fn script_scratch_env(env: &Env, scope: &Scope, sig: &expr::Sig) -> Env {
    let mut scratch = env.clone();
    scratch.ide = ide::IdeMode::Off;
    let mut pending = Default::default();
    let mut waiting: SmallVec<[&expr::SigItem; 4]> = sig
        .items
        .iter()
        .filter(|si| matches!(si.kind, expr::SigKind::Use { reexport: false, .. }))
        .collect();
    loop {
        let before = waiting.len();
        let mut i = 0;
        while i < waiting.len() {
            let si = waiting[i];
            let expr::SigKind::Use { names, .. } = &si.kind else { unreachable!() };
            match node::module::compile_use_items(
                &mut scratch,
                &mut pending,
                si.pos,
                &si.ori,
                scope,
                false,
                false,
                names,
            ) {
                Ok(()) => drop(waiting.remove(i)),
                Err(_) => i += 1,
            }
        }
        if waiting.is_empty() || waiting.len() == before {
            break;
        }
    }
    for si in sig.items.iter() {
        if let expr::SigKind::TypeDef(td) = &si.kind
            && matches!(td.body, expr::TypeDefBody::Alias(_))
        {
            let (params, body) = Type::reset_typedef_tvars(&td.params, &td.body);
            let _ = scratch.deftype(
                &scope.lexical,
                &td.name,
                params,
                &body,
                true,
                None,
                td.name.pos_or(si.pos),
                si.pos,
                si.ori.clone(),
            );
        }
    }
    scratch
}

/// Whether a type in a script's un-bound interface might name a trait
/// (either already in `env`, declared in `sig`, or imported by `sig`'s
/// `use`s which compile after `declare_vals`).
fn script_may_be_trait(env: &Env, sig: &expr::Sig, t: &Type) -> bool {
    let Type::Ref(tr) = t else { return false };
    if env.trait_of_ref(tr).is_some() {
        return true;
    }
    let defined_type = sig.items.iter().any(|si| {
        matches!(
            &si.kind,
            expr::SigKind::TypeDef(td)
                if tr.name == [td.name.as_str()] || tr.name == ["self", td.name.as_str()]
        )
    });
    if defined_type {
        return false;
    }
    sig.items.iter().any(|si| match &si.kind {
        expr::SigKind::Trait(td) => {
            tr.name == [td.name.as_str()] || tr.name == ["self", td.name.as_str()]
        }
        expr::SigKind::Module(m) => {
            let mut parts = netidx_core::path::Path::parts(&tr.name.0);
            let first = match parts.next() {
                Some("self") => parts.next(),
                other => other,
            };
            first == Some(m.name.as_str())
        }
        expr::SigKind::Use { .. } => t.lookup_ref_probe(env).is_none(),
        _ => false,
    })
}

/// Compile a script's statements `exprs` as the one block it runs as,
/// with its names at `scope` itself: every statement is built before any
/// is checked, so a `let` takes its type from the writers below it.
/// `spec` is the block's expression; `sig`, its interface, is checked
/// over its names once the script is.
pub fn compile_script(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
    exprs: &Arc<[Expr]>,
    sig: Option<&expr::Sig>,
) -> Result<Node> {
    let verify = |cx: &CompileCtx, block: &Node| match (sig, block.view()) {
        (Some(sig), NodeView::Block(b)) => {
            check_script_sig(cx, sig, &scope.lexical, &b.children)
        }
        (Some(_), _) => bail!("BUG: a script compiled to no block"),
        (None, _) => Ok(()),
    };
    compile_top(ctx, flags, spec, &verify, |ctx, spec, top_id| {
        let declared = match sig {
            Some(sig) => {
                let scratch = script_scratch_env(&ctx.env, scope, sig);
                let mut filled: LPooled<Vec<ExprId>> = LPooled::take();
                let mut vals: LPooled<Vec<(ExprId, ArcStr, Type)>> = LPooled::take();
                let res = expr::declared::declare_vals(
                    sig,
                    exprs,
                    Some(&scratch),
                    !flags.contains(CFlag::NoBuiltins),
                    |t| script_may_be_trait(&scratch, sig, t),
                    |_, parsed| {
                        Ok(parsed.scope_refs_named(&scope.lexical, &mut LPooled::take()))
                    },
                    |bind_id, name, typ, ret_id| {
                        vals.push((bind_id, name.clone(), typ.clone()));
                        if let Some(id) = ret_id {
                            filled.push(id);
                        }
                    },
                )?;
                for id in filled.drain(..) {
                    ctx.declared_returns.insert(id);
                }
                for (id, name, typ) in vals.drain(..) {
                    ctx.declared_vals.insert(id, (name, typ));
                }
                res
            }
            None => None,
        };
        let exprs = match declared {
            Some(mut v) => Arc::from_iter(v.drain(..)),
            None => exprs.clone(),
        };
        let n = node::Block::compile(
            ctx,
            flags,
            Arc::new(spec.clone()),
            scope,
            top_id,
            false,
            None,
            &exprs,
        )?;
        Ok((n, scope.clone()))
    })
    .map(|(n, _)| n)
}

/// Every node's written span and type snapshot under the checked `nodes`,
/// pre-order, for tooling that asks for types (`Ide::expr_types`). Visits
/// each lambda's definition-check body and defaults (`DefTable`), including
/// nested lambdas; a fused region is opaque, so record from a check with
/// fusion off.
pub fn record_expr_types(nodes: &[Node], out: &mut Vec<ide::ExprTypeSite>) {
    for n in nodes {
        fusion::for_each_node(n, &mut |n| {
            let spec = n.spec();
            out.push(ide::ExprTypeSite {
                ori: spec.ori.clone(),
                pos: spec.pos,
                end: spec.end.get(),
                typ: n.typ().snapshot(),
                cell: matches!(n.typ(), typ::Type::TVar(_)),
                bind: match n.view() {
                    NodeView::Ref(r) => Some(r.id),
                    _ => None,
                },
            });
            if let NodeView::Lambda(l) = n.view()
                && let Some(def) = l.def_value().downcast_ref::<node::lambda::LambdaDef>()
            {
                def.record_expr_types(out);
            }
        });
    }
}

/// The live holds on bindings whose definitions calls bound statically
/// ([`CompileCtx::static_callees`]): per binding, each holding call with
/// the number of holders that hold it, and the bindings that are one
/// variable, with the count of the changes to those. One index serves a
/// context and every compile task it forks.
#[derive(Debug, Default)]
pub(crate) struct StaticCallees(Mutex<Holds>, AtomicU64);

#[derive(Debug, Default)]
struct Holds {
    calls: AHashMap<BindId, SmallVec<[(Arc<expr::Expr>, u32); 1]>>,
    joined: AHashMap<BindId, Side>,
    /// Every binding whose entry in `joined` changed since `aliases` was
    /// read.
    touched: Vec<BindId>,
    /// The holds of a body being replaced, which a write its replacement
    /// makes does not see ([`StaticCallees::set_aside`]).
    aside: AHashMap<(BindId, ExprId), u32>,
    /// The bindings of a body being replaced: no longer one variable with
    /// another to its replacement's compile.
    aside_vars: AHashMap<BindId, u32>,
    /// `joined` as the runtime takes it, as of the change it was read at.
    aliases: branch::VarAliases,
    /// The bindings of the pairs a deletion keeps ([`StaticCallees::keep`]).
    kept: IntSet<BindId>,
}

/// A binding's side of the interface pairs it is in
/// ([`StaticCallees::join`]).
#[derive(Debug)]
enum Side {
    /// It implements the `val` whose binding this is.
    Inner(BindId),
    /// It is a `val`'s, implemented by these: a reload's body joins its
    /// own before the body it replaces retires.
    Outer(SmallVec<[BindId; 1]>),
}

impl Side {
    /// The bindings on the other side.
    fn with(&self) -> &[BindId] {
        match self {
            Side::Inner(outer) => std::slice::from_ref(outer),
            Side::Outer(inners) => inners,
        }
    }
}

impl StaticCallees {
    /// Hold `id` for the call `call`, until the hold drops.
    fn hold(index: &Arc<Self>, id: BindId, call: &Arc<expr::Expr>) -> StaticHold {
        let mut held = index.0.lock();
        let calls = held.calls.entry(id).or_default();
        match calls.iter_mut().find(|(c, _)| c.id == call.id) {
            Some((_, n)) => *n += 1,
            None => calls.push((call.clone(), 1)),
        }
        StaticHold { index: index.clone(), id, call: call.clone() }
    }

    /// A call holding `id`, if one is live and not set aside.
    fn held(&self, id: BindId) -> Option<Arc<expr::Expr>> {
        let held = self.0.lock();
        let aside = |call: ExprId| held.aside.get(&(id, call)).copied().unwrap_or(0);
        let calls = held.calls.get(&id)?;
        calls.iter().find(|(c, n)| *n > aside(c.id)).map(|(c, _)| c.clone())
    }

    /// Leave `holds`, a replaced body's, out of [`Self::held`], and its
    /// bindings `vars` out of the variables they are one with, until the
    /// guard drops: the body goes when its replacement compiles.
    pub(crate) fn set_aside(
        index: &Arc<Self>,
        holds: Vec<(BindId, ExprId)>,
        vars: Vec<BindId>,
    ) -> AsideHolds {
        let mut held = index.0.lock();
        for key in holds.iter() {
            *held.aside.entry(*key).or_default() += 1;
        }
        for id in vars.iter() {
            *held.aside_vars.entry(*id).or_default() += 1;
        }
        AsideHolds { index: index.clone(), holds, vars }
    }

    /// `inner` and `outer` are one variable, a write to either reaching
    /// the other: the binding implementing an interface's `val`, and the
    /// `val`'s.
    pub(crate) fn join(&self, inner: BindId, outer: BindId) {
        let mut held = self.0.lock();
        self.1.fetch_add(1, Ordering::Relaxed);
        held.touched.extend([inner, outer]);
        held.joined.insert(inner, Side::Inner(outer));
        let side =
            held.joined.entry(outer).or_insert_with(|| Side::Outer(SmallVec::new()));
        if let Side::Outer(inners) = side
            && !inners.contains(&inner)
        {
            inners.push(inner)
        }
    }

    /// `inner` and `outer` are no longer one variable.
    pub(crate) fn unjoin(&self, inner: BindId, outer: BindId) {
        if self.0.lock().unjoin(inner, outer) {
            self.1.fetch_add(1, Ordering::Relaxed);
        }
    }

    /// `inner` and `outer`, about to be deleted together, stay one
    /// variable through [`Self::forget`] until [`Self::part`] or
    /// [`Self::release_kept`].
    pub(crate) fn keep(&self, inner: BindId, outer: BindId) {
        let mut held = self.0.lock();
        held.kept.insert(inner);
        held.kept.insert(outer);
    }

    /// Whether `id` is of a pair [`Self::keep`] holds.
    pub(crate) fn kept(&self, id: BindId) -> bool {
        self.0.lock().kept.contains(&id)
    }

    /// `inner` leaves `outer`, a pair [`Self::keep`] held.
    pub(crate) fn part(&self, inner: BindId, outer: BindId) {
        self.0.lock().part(inner, outer);
        self.1.fetch_add(1, Ordering::Relaxed);
    }

    /// `id`, a deleted binding whose last name went, leaves the pairs
    /// [`Self::keep`] held it in: each binding it was the variable of, or
    /// `None` when it was in none.
    fn release_kept(&self, id: BindId) -> Option<SmallVec<[BindId; 1]>> {
        let mut held = self.0.lock();
        if !held.kept.contains(&id) {
            return None;
        }
        let mut inners = SmallVec::new();
        match held.joined.get(&id) {
            None => {
                held.kept.remove(&id);
            }
            Some(Side::Inner(outer)) => {
                let outer = *outer;
                held.part(id, outer)
            }
            Some(Side::Outer(with)) => {
                inners = with.clone();
                inners.iter().for_each(|inner| held.part(*inner, id))
            }
        }
        self.1.fetch_add(1, Ordering::Relaxed);
        Some(inners)
    }

    /// `id` and every binding it is one variable with.
    fn variable(&self, id: BindId) -> SmallVec<[BindId; 2]> {
        let held = self.0.lock();
        let mut ids: SmallVec<[BindId; 2]> = smallvec::smallvec![id];
        held.close_over_joins(&mut ids);
        ids
    }

    /// Each binding implementing a `val` mapped to the val's, its variable
    /// at run time, when a join or an unjoin changed them after the change
    /// `read_at` counts, a table's [`branch::VarAliases::read_at`]. Each
    /// view of the runtime asks with its own table's, so a forked branch's
    /// sync takes nothing from its sibling's.
    fn aliases_after(&self, read_at: u64) -> Option<branch::VarAliases> {
        if self.1.load(Ordering::Relaxed) == read_at {
            return None;
        }
        let mut held = self.0.lock();
        let now = self.1.load(Ordering::Relaxed);
        if held.aliases.read_at() != now {
            let Holds { joined, touched, aliases, .. } = &mut *held;
            touched.sort_unstable();
            touched.dedup();
            let changes = touched.drain(..).map(|id| match joined.get(&id) {
                Some(Side::Inner(outer)) => (id, Some(*outer)),
                Some(Side::Outer(_)) | None => (id, None),
            });
            *aliases = aliases.updated(changes, now)
        }
        Some(held.aliases.clone())
    }

    /// Add to `ids` every binding one of them is one variable with.
    pub(crate) fn add_joined(&self, ids: &mut IntSet<BindId>) {
        let held = self.0.lock();
        if held.joined.is_empty() || ids.is_empty() {
            return;
        }
        let mut all: SmallVec<[BindId; 8]> = ids.iter().copied().collect();
        held.close_over_joins(&mut all);
        ids.extend(all);
    }

    /// Forget `id`, a deleted binding: nothing can write it again.
    pub(crate) fn forget(&self, id: BindId) {
        let mut held = self.0.lock();
        held.calls.remove(&id);
        if held.kept.contains(&id) {
            return;
        }
        let Some(side) = held.joined.remove(&id) else { return };
        self.1.fetch_add(1, Ordering::Relaxed);
        held.touched.push(id);
        held.touched.extend_from_slice(side.with());
        for with in side.with() {
            match held.joined.get_mut(with) {
                Some(Side::Outer(inners)) => {
                    inners.retain(|i| *i != id);
                    if inners.is_empty() {
                        held.joined.remove(with);
                    }
                }
                Some(Side::Inner(_)) => {
                    held.joined.remove(with);
                }
                None => (),
            }
        }
    }

    fn release(&self, id: BindId, call: ExprId) {
        let mut held = self.0.lock();
        let held = &mut held.calls;
        let Some(calls) = held.get_mut(&id) else { return };
        if let Some(i) = calls.iter().position(|(c, _)| c.id == call) {
            calls[i].1 -= 1;
            if calls[i].1 == 0 {
                calls.swap_remove(i);
            }
        }
        if calls.is_empty() {
            held.remove(&id);
        }
    }

    #[cfg(test)]
    pub(crate) fn joined_len(&self) -> usize {
        self.0.lock().joined.len()
    }
}

/// Holds [`StaticCallees::set_aside`] left out, back when it drops.
pub(crate) struct AsideHolds {
    index: Arc<StaticCallees>,
    holds: Vec<(BindId, ExprId)>,
    vars: Vec<BindId>,
}

impl Drop for AsideHolds {
    fn drop(&mut self) {
        let mut held = self.index.0.lock();
        for key in self.holds.iter() {
            if let Some(n) = held.aside.get_mut(key) {
                *n -= 1;
                if *n == 0 {
                    held.aside.remove(key);
                }
            }
        }
        for id in self.vars.iter() {
            if let Some(n) = held.aside_vars.get_mut(id) {
                *n -= 1;
                if *n == 0 {
                    held.aside_vars.remove(id);
                }
            }
        }
    }
}

/// A node's hold on a binding its call bound statically: while it lives
/// a `<-` to the binding is refused ([`CompileCtx::mark_connect_target`]).
/// The holders are the call that bound it (a call site, an alias `let`)
/// and the kernel that replaced them; each carries its holds through an
/// image.
#[derive(Debug)]
pub(crate) struct StaticHold {
    index: Arc<StaticCallees>,
    pub(crate) id: BindId,
    pub(crate) call: Arc<expr::Expr>,
}

impl Holds {
    fn part(&mut self, inner: BindId, outer: BindId) {
        self.kept.remove(&inner);
        self.unjoin(inner, outer);
        if !self.joined.contains_key(&outer) {
            self.kept.remove(&outer);
        }
    }

    fn unjoin(&mut self, inner: BindId, outer: BindId) -> bool {
        let mut changed = false;
        if matches!(self.joined.get(&inner), Some(Side::Inner(o)) if *o == outer) {
            self.joined.remove(&inner);
            changed = true;
        }
        if let Some(Side::Outer(inners)) = self.joined.get_mut(&outer) {
            let before = inners.len();
            inners.retain(|id| *id != inner);
            if inners.len() != before {
                changed = true;
            }
            if inners.is_empty() {
                self.joined.remove(&outer);
            }
        }
        if changed {
            self.touched.extend([inner, outer]);
        }
        changed
    }

    /// Extend `ids` with every binding one of them is one variable with.
    fn close_over_joins<A: smallvec::Array<Item = BindId>>(&self, ids: &mut SmallVec<A>) {
        let mut i = 0;
        while let Some(id) = ids.get(i).copied() {
            for with in self.joined.get(&id).map(Side::with).unwrap_or_default() {
                if !ids.contains(with) && !self.aside_vars.contains_key(with) {
                    ids.push(*with)
                }
            }
            i += 1;
        }
    }
}

impl Drop for StaticHold {
    fn drop(&mut self) {
        self.index.release(self.id, self.call.id)
    }
}

struct SavedGuard(Arc<Control>);

impl SavedGuard {
    fn enter(control: &Arc<Control>) -> Self {
        control.enter_saved();
        Self(control.clone())
    }
}

impl Drop for SavedGuard {
    fn drop(&mut self) {
        self.0.leave_saved();
    }
}

/// The registries a compile or a registration read writes, as they were
/// before it, so a failure, or a check that runs nothing, puts them back.
pub struct Saved {
    env: Env,
    lambda_defs: TrackedMap<LambdaId, Value>,
    bind_to_lambda: TrackedMap<BindId, Value>,
    builtin_bindings: TrackedMap<BindId, BuiltinBindInfo>,
    fn_forward_resolutions: TrackedMap<BindId, LambdaId>,
    connect_targets: TrackedSet<BindId>,
    batch_connect_targets: TrackedSet<BindId>,
    bind_reads: TrackedMap<BindId, analysis::BindReads>,
    unresolved_trait_calls: TrackedMap<LambdaId, UnresolvedTraitCalls>,
    dyn_module_scopes: TrackedSet<ModPath>,
    tags: TrackedSet<ArcStr>,
    def_assertions: DefAssertions,
    _guard: SavedGuard,
}

impl Saved {
    /// Takes the mutable view: a branch's snapshot must be its own, the
    /// one [`Self::restore`] writes, never the parent's it reads through.
    pub fn take(ctx: &mut CompileCtx) -> Self {
        Self::take_with(ctx)
    }

    pub(crate) fn take_runtime(ctx: &mut CompileCtx) -> Self {
        Self::take_with(ctx)
    }

    fn take_with(ctx: &mut CompileCtx) -> Self {
        // every field is named, so a new one is decided here: program
        // state a failed compile rolls back, or scratch
        let CompileCtx {
            registry: _,
            control,
            tags,
            env,
            lambda_defs,
            bind_to_lambda,
            batch_connect_targets,
            connect_targets,
            static_callees: _,
            bind_reads,
            unresolved_trait_calls,
            dyn_module_scopes,
            written: _,
            block_typedefs: _,
            declared_returns: _,
            declared_vals: _,
            builtin_bindings,
            rec_defs: _,
            holder_reads: _,
            def_gate_params: _,
            instance_fn_params: _,
            fn_param_args: _,
            def_gate_depth: _,
            resolving_lambdas: _,
            defaults_in_check: _,
            fn_forward_resolutions,
            body: _,
            pending_imports: _,
            pending_names: _,
            def_assertions,
            attr_census: _,
            attr_dispatched: _,
            attr_absorbed: _,
            pending_refs: _,
            pending_joins: _,
            discarded: _,
            boundary: _,
            profile: _,
            partial_env: _,
            fusion: _,
        } = ctx;
        Saved {
            env: env.clone(),
            lambda_defs: lambda_defs.clone(),
            bind_to_lambda: bind_to_lambda.clone(),
            builtin_bindings: builtin_bindings.clone(),
            fn_forward_resolutions: fn_forward_resolutions.clone(),
            connect_targets: connect_targets.clone(),
            batch_connect_targets: batch_connect_targets.clone(),
            bind_reads: bind_reads.lock().clone(),
            unresolved_trait_calls: unresolved_trait_calls.lock().clone(),
            dyn_module_scopes: dyn_module_scopes.clone(),
            tags: tags.clone(),
            def_assertions: def_assertions.lock().clone(),
            _guard: SavedGuard::enter(control),
        }
    }

    /// Tear down nodes compiled since [`Self::take`] and restore the saved
    /// compiler state. Live core-trait hook sites are kept intact across
    /// `teardown`: nodes that never ran built none, and dropping a live site
    /// before [`Self::restore`] would resurrect its `env.by_id` bindings.
    pub(crate) fn rollback<'a>(
        self,
        ctx: &mut ExecCtx<'a>,
        teardown: impl FnOnce(&mut ExecCtx<'a>),
    ) {
        let _guard = node::coretraits::enter_rollback(ctx.core_hook_sites);
        teardown(ctx);
        drop(_guard);
        self.restore(ctx);
    }

    pub fn restore(self, ctx: &mut CompileCtx) {
        let Saved {
            env,
            lambda_defs,
            bind_to_lambda,
            builtin_bindings,
            fn_forward_resolutions,
            connect_targets,
            batch_connect_targets,
            bind_reads,
            unresolved_trait_calls,
            dyn_module_scopes,
            tags,
            def_assertions,
            _guard: _,
        } = self;
        ctx.env = env;
        ctx.lambda_defs = lambda_defs;
        ctx.bind_to_lambda = bind_to_lambda;
        ctx.builtin_bindings = builtin_bindings;
        ctx.fn_forward_resolutions = fn_forward_resolutions;
        ctx.connect_targets = connect_targets;
        ctx.batch_connect_targets = batch_connect_targets;
        // XCR gemini for gemini: [bug/high] `CompileCtx::fork` shares `bind_reads` as a
        // single `Arc<Mutex<IntMap>>` across all forked branches (including runtime
        // forks via `CxView::deref_mut`), so `Saved::restore` in a failing branch
        // mutates the map seen by concurrent siblings: `Saved::take_runtime`'s `retain`
        // deletes every `BindId` absent from the failing branch's own unjoined
        // `env.by_id` (wiping every sibling's newly compiled `bind_reads`), and
        // `Saved::take` overwrites the entire map with a pre-compile snapshot.
        // Downstream `analysis::plan_machines` then marks live `seq`/`seqq` captures as
        // stale snapshots and returns wrong values in parallel execution (`interp:
        // Trace([5:11])` vs `jit/par: Trace([4:1])`). Replace `CompileCtx::bind_reads`
        // with a forkable `TrackedMap` (like `env.by_id` and `lambda_defs`) forked in
        // `CompileCtx::fork` and joined in `CompileCtx::join` so `Saved` snapshots and
        // restores only the branch's own entries. probe:
        // design/review-2026-12-12/repro/c-branch-fork-saved-bind-reads.gx
        // (c-branch-01)
        // 2026-12-13 gemini: Replaced CompileCtx::bind_reads with forkable TrackedMap
        // (using TrackedMap::join_with for conflicting writes) with O(1) Saved
        // snapshot/restore and delete_binding cleanup (A4); pinned in
        // lang::cr_w2c::c_branch_01_fork_saved_bind_reads_preserved and
        // tracked::tests::join_with_merges_conflicting_writes_deduping_touched_keys.
        *ctx.bind_reads.lock() = bind_reads;
        *ctx.unresolved_trait_calls.lock() = unresolved_trait_calls;
        ctx.dyn_module_scopes = dyn_module_scopes;
        ctx.tags = tags;
        // XCR gemini for gemini: [bug/high] `Saved::take_with` records only
        // `def_assertions.len()` and `Saved::restore` rolls back via `truncate`, while
        // `CxView::deref_mut` also shares `parent.def_assertions` across all forked
        // runtime branches. Because `analysis::check_def_assertions` mutates
        // `ctx.def_assertions` in place during a compile (removing passed
        // `DefAssertionKind::Async` entries, rewriting `TailRecursive` to `TailLoop`,
        // and setting `said`), any subsequent compile failure and rollback permanently
        // loses retired `#[async]` assertions (letting later synchronous calls to an
        // `#[async]` function succeed) and can leave failed-compile assertions behind;
        // under parallel evaluation, a failing branch's `Saved::restore` truncates the
        // shared `Vec` and silently drops concurrent sibling branches' pending
        // `#[tail_recursive]`/`#[sync]`/`#[async]`/`#[pure]` checks. Replace the shared
        // `Arc<Mutex<Vec<DefAssertion>>>` and `len`/`truncate` rollback with a
        // forkable, value-snapshotted `TrackedMap` keyed by a fresh assertion ID
        // (removing `CxView::deref_mut`'s shared override) so serial rollbacks and
        // parallel forks isolate `def_assertions` cleanly. probe:
        // design/review-2026-12-12/repro/c-lib-saved-def-assertions-rollback.gx
        // (c-lib-04)
        // 2026-12-13 gemini: Replaced shared Arc<Mutex<Vec<DefAssertion>>> with
        // forkable DefAssertions wrapper over TrackedMap<DefAssertionId, DefAssertion>
        // and O(1) Saved snapshot/restore; unit-tested in
        // lib::tests::saved_restore_isolates_bind_reads_and_def_assertions and pinned
        // in lang::cr_w2c::c_lib_04_saved_def_assertions_preserved_on_rollback.
        *ctx.def_assertions.lock() = def_assertions;
    }
}

/// Build the top-level node `spec` with `build`, then check and fuse it,
/// unwinding what it registered on failure.
fn compile_top(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    spec: Expr,
    verify: Verify,
    build: impl FnOnce(&mut ExecCtx<'_>, &Expr, ExprId) -> Result<(Node, Scope)>,
) -> Result<(Node, Scope)> {
    let _profile = profile::phase(Phase::Compile);
    let _bounds = typ::bounds::Check::begin();
    let input = Input::enter();
    let top_id = spec.id;
    ctx.open_compile_frame(top_id);
    if !ctx.control.in_saved() {
        ctx.release_references();
        ctx.env.sweep_names();
    }
    let saved = Saved::take(ctx);
    let outer = ctx.env.enter_input();
    let st = Instant::now();
    let build_profile = profile::phase(Phase::BuildGraph);
    let compiled = build(ctx, &spec, top_id);
    drop(build_profile);
    let (mut node, out_scope) = match compiled {
        Ok(n) => n,
        Err(e) => {
            let e = input.refused(ctx, e);
            ctx.declared_returns.clear();
            ctx.declared_vals.clear();
            ctx.drop_deferred();
            if ctx.env.ide.is_lsp() {
                ctx.partial_env = Some(ctx.env.clone());
            }
            saved.restore(ctx);
            return Err(e);
        }
    };
    info!("compile time {:?}", st.elapsed());
    if let Err(err) = check_pending_imports(ctx) {
        let err = input.refused(ctx, err);
        return Err(abandon_stmt(ctx, node, saved, err));
    }
    if let Err(e) = check_and_fuse_inner(ctx, flags, &mut node, &|_| Ok(()), verify) {
        let e = input.refused(ctx, e);
        return Err(abandon_stmt(ctx, node, saved, e));
    }
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    ctx.apply_deferred();
    if fusion_on(flags)
        && !flags.contains(CFlag::CheckOnly)
        && let Err(e) = check_attribute_census(ctx)
    {
        return Err(abandon_stmt(ctx, node, saved, e));
    }
    if let Err(e) = input.end(ctx, &ctx.env.lexical, Some(node.typ())) {
        return Err(abandon_stmt(ctx, node, saved, expr::At::at(e, &spec)));
    }
    ctx.env.leave_input(outer);
    Ok((node, out_scope))
}

/// A top-level input while it compiles: a REPL input, a script or a
/// dynamic module's load. It is a compile task of its own: what an
/// earlier input made reads as decided, and a decision about it is not
/// made.
pub(crate) struct Input {
    since: BindId,
    writes: typ::tvar::OwnWrites,
    _abstracts: env::InAbstracts,
    _task: typ::tvar::InTask,
    _level: typ::tvar::AtLevel,
}

impl Input {
    pub(crate) fn enter() -> Self {
        use typ::tvar::{AtLevel, InTask, Level, OwnWrites, new_task};
        let _level = AtLevel::enter(Level::TOP);
        let task = new_task();
        let _task = InTask::enter(task);
        let writes = OwnWrites::enter_input(task);
        let _abstracts = env::InAbstracts::enter(env::EphemeralKeep::new());
        Self { since: BindId::new(), writes, _abstracts, _task, _level }
    }

    /// The end of the input, once its checks pass: what it leaves open
    /// in the types of the bindings `named` names that it made, and of its
    /// value `typ`, settles ([`settle_input`]); a decision it would have
    /// made about an earlier input's type refuses it, naming the bindings
    /// that hold the type.
    pub(crate) fn end(
        &self,
        ctx: &CompileCtx,
        named: &env::Lexical,
        typ: Option<&Type>,
    ) -> Result<()> {
        settle_input(ctx, named, self.since, typ)?;
        match self.earlier_decision(ctx) {
            None => Ok(()),
            Some(m) => bail!("{m}"),
        }
    }

    /// `e`, a refusal of the input, first told as the decision about an
    /// earlier input's type it would have made, where it tried one: not
    /// made, it may be what the check then missed.
    pub(crate) fn refused(&self, ctx: &CompileCtx, e: anyhow::Error) -> anyhow::Error {
        match self.earlier_decision(ctx) {
            None => e,
            Some(m) => Told::over(e, &m),
        }
    }

    fn earlier_decision(&self, ctx: &CompileCtx) -> Option<CompactString> {
        let writes = self.writes.foreigns();
        (!writes.is_empty()).then(|| {
            format_compact!(
                "this input would decide a type of an earlier input: {}",
                earlier_binds(ctx, self.since, &writes)
            )
        })
    }
}

/// The declarations that lift a refusal: for each cell `writes` would have
/// decided, the first binding an earlier input (ids below `since`) made
/// whose type holds it, which is where the cell came from, at most three of
/// them, each with the type it would have taken where every cell it holds
/// is told and the type can be written. A later binding holding the cell
/// derives it, and its annotation would decide the cell again.
fn earlier_binds(
    ctx: &CompileCtx,
    since: BindId,
    writes: &[typ::tvar::ForeignWrite],
) -> CompactString {
    use std::fmt::Write;
    const NAMED: usize = 3;
    let mut named: SmallVec<[(&Arc<env::Bind>, Type); NAMED]> = SmallVec::new();
    for w in writes {
        let origin = ctx
            .env
            .by_id
            .iter()
            .map(|(_, b)| b)
            .filter(|b| b.id < since && annotatable(b) && w.held_by(&b.typ))
            .min_by_key(|b| b.id);
        let Some(b) = origin else { continue };
        match named.iter().position(|(n, _)| n.id == b.id) {
            Some(i) => {
                if let Some(t) = w.declared(&named[i].1) {
                    named[i].1 = t
                }
            }
            None if named.len() < NAMED => {
                named.push((b, w.declared(&b.typ).unwrap_or_else(|| b.typ.clone())))
            }
            None => (),
        }
    }
    let mut out = CompactString::new("");
    for (b, t) in &named {
        let sep = if out.is_empty() { "annotate " } else { ", " };
        let _ = write!(out, "{sep}`{}` ({})", b.name, typ::tvar::BoundAt(b, None));
        if !open_as_written(t) {
            format_with_flags(PrintFlag::DerefTVars, || {
                let _ = write!(out, " as `{t}`");
            });
        }
    }
    if out.is_empty() {
        out.push_str("annotate the binding it decides");
    }
    out
}

/// Whether `t` holds a cell nothing decided where a declaration writes
/// it: a function type's throws, written nowhere, throw nothing.
fn open_as_written(t: &Type) -> bool {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => tv.binding().is_none_or(|b| open_as_written(&b)),
        Type::Fn(ft) => {
            ft.args.iter().any(|a| open_as_written(&a.typ))
                || ft.vargs.as_ref().is_some_and(open_as_written)
                || open_as_written(&ft.rtype)
        }
        t => {
            let mut open = false;
            t.for_each_child(&mut |c| open = open || open_as_written(c));
            open
        }
    })
}

/// Whether a refusal may ask for `b` to be annotated: a lowering's binding
/// may not, nor the cell a reference to an unnamed expression binds,
/// which is named by its text (`&mut never()`).
fn annotatable(b: &env::Bind) -> bool {
    !is_lowered(&b.name) && !b.name.starts_with('&')
}

/// Settle what an input leaves open in the types of the bindings it made
/// (ids from `since`) that `named` names, where a later input can reach
/// them, and of its value `typ`, so a later input reads it as decided
/// ([`typ::settle::settle_input`]). A binding inside a definition's body
/// or an instance, and one a lowering made, is reached only through what
/// names it.
fn settle_input(
    ctx: &CompileCtx,
    named: &env::Lexical,
    since: BindId,
    typ: Option<&Type>,
) -> Result<()> {
    // XCR gemini for gemini: [bug/critical] `settle_input` collects bindings only from
    // `named.binds` (the final lexical table) and marks a block-scoped binding as
    // surviving only when `named.modules` contains a module path under its scope. A
    // binding holding a monomorphic function whose return contains a
    // `Concrete`/`Function`-bounded cell settled to `Bottom` is missed both when a
    // later `let` shadows its name after a dynamic module's `sig` imported it (`use
    // super::f`) and when it lives in a block captured by a lambda-enclosed dynamic
    // module, bypassing `typ::settle::check_settled_fn_returns` so a later load binds
    // `let n: i64 = f(1)` to `Value::String("hello")` and panics the JIT runtime thread
    // in `FusedKernel` (and fails arithmetic in `--no-fusion`). Gather all non-lowered
    // bindings created since `since` from `ctx.env.by_id` instead of only unshadowed
    // `named.binds`, treat bindings reachable from dynamic modules (including inside
    // lambdas) as surviving, and reject `bottom_td`-returning monomorphic functions
    // when resolving cross-input references in `Module::compile_source`. probe:
    // design/review-2026-12-12/repro/c-lib-settle-input-shadowed-dynmod.gx (c-lib-02)
    // 2026-12-13 gemini: Gathered bindings created since since from env.by_id, tracked
    // dyn_module_scopes for survival including inside lambdas, and rejected
    // bottom_td-returning monomorphic functions in Module::compile_source; pinned in
    // lang::cr_w2c::c_lib_02_settle_input_catches_shadowed_dynmod_capture.
    let mut made: LPooled<Vec<&Arc<env::Bind>>> = ctx
        .env
        .by_id
        .iter()
        .filter(|(id, b)| **id >= since && !is_lowered(&b.name))
        .map(|(_, b)| b)
        .collect();
    made.sort_unstable_by_key(|b| b.id);
    let is_ancestor = |m: &ModPath, scope: &ModPath| {
        m.0.as_ref() == scope.0.as_ref()
            || m.0
                .strip_prefix(scope.0.as_ref())
                .is_some_and(|rest| rest.starts_with('/'))
    };
    let survives = |scope: &ModPath| {
        !netidx_core::path::Path::parts(&scope.0).any(is_block_component)
            || named.modules.iter().any(|m| is_ancestor(m, scope))
            || ctx.dyn_module_scopes.iter().any(|m| is_ancestor(m, scope))
    };
    let mut types: LPooled<Vec<(&Type, bool)>> =
        made.iter().map(|b| (&b.typ, survives(&b.scope))).collect();
    types.extend(typ.map(|t| (t, true)));
    typ::settle::settle_input(&ctx.env, &types).map_err(|(i, e)| match made.get(i) {
        Some(b) => Told::over(
            e,
            &format_compact!(
                "settling the type of `{}` ({})",
                b.name,
                typ::tvar::BoundAt(b, None)
            ),
        ),
        None => e,
    })
}

pub(crate) fn check_attribute_targets(node: &Node, ctx: &CompileCtx) -> Result<()> {
    stack::ensure_sufficient(|| {
        if let Some(dec) = &node.spec().dec {
            for attr in dec.attrs.iter() {
                if let Some(check) = ctx.lookup_attribute_target(&attr.name) {
                    check(attr, node)?;
                }
            }
        }
        let mut res = Ok(());
        node.for_each_child(&mut |c| {
            if res.is_ok() {
                res = check_attribute_targets(c, ctx);
            }
        });
        res
    })
}

pub(crate) fn check_attribute_census(ctx: &CompileCtx) -> Result<()> {
    let census = ctx.attr_census.lock();
    // with no JIT no walk ran: `#[native]` cannot hold, the others
    // assert nothing
    if !census.is_empty()
        && let Err(e) = ctx.fusion.jit().map(|_| ())
    {
        let native = <Native as Attribute>::NAME;
        let spec = census.iter().find(|spec| {
            let attrs = spec.dec.as_ref().map(|d| &*d.attrs).unwrap_or(&[]);
            attrs.iter().any(|a| a.name == native)
        });
        if let Some(spec) = spec {
            let e = expr::At::at(Told::over(e, "#[native] cannot hold"), spec);
            drop(census);
            return Err(e);
        }
    } else if !census.is_empty() {
        let dispatched = ctx.attr_dispatched.lock();
        let absorbed = ctx.attr_absorbed.lock();
        for spec in census.iter() {
            if !dispatched.contains(&spec.id) && !absorbed.contains(&spec.id) {
                let e = ::anyhow::anyhow!(
                    "attribute in a position the fusion pass cannot check — \
                     put the decorated expression in its own statement \
                     (or a select arm)"
                );
                let e = expr::At::at(e, spec);
                drop(census);
                drop(dispatched);
                drop(absorbed);
                return Err(e);
            }
        }
    }
    Ok(())
}

pub(crate) fn with_attribute_frame<T>(
    ctx: &mut CompileCtx,
    f: impl FnOnce(&mut CompileCtx) -> T,
) -> T {
    let census = mem::take(ctx.attr_census.get_mut());
    let dispatched = mem::take(ctx.attr_dispatched.get_mut());
    let absorbed = mem::take(ctx.attr_absorbed.get_mut());
    let result = f(ctx);
    *ctx.attr_census.get_mut() = census;
    *ctx.attr_dispatched.get_mut() = dispatched;
    *ctx.attr_absorbed.get_mut() = absorbed;
    result
}

/// Unwind a statement that was built but failed its checks: delete what
/// it registered (runtime refs, lambda and `<-` target entries), then
/// restore the environment it started from.
fn abandon_stmt(
    ctx: &mut ExecCtx<'_>,
    mut node: Node,
    saved: Saved,
    e: anyhow::Error,
) -> anyhow::Error {
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    if ctx.env.ide.is_lsp() {
        ctx.partial_env = Some(ctx.env.clone());
    }
    saved.rollback(ctx, |ctx| {
        node.delete(ctx);
        ctx.drop_deferred();
    });
    e
}

/// Whether `t` holds a generic cell, a variable of a function it holds that
/// a read copies.
pub(crate) fn holds_generic(t: &Type) -> bool {
    let mut cells: LPooled<AHashMap<usize, typ::TVar>> = LPooled::take();
    t.reached_cells(&mut cells);
    cells.values().any(|tv| tv.level().is_generic())
}

#[cfg(test)]
mod handler_tests {
    use super::*;

    fn under(scope: &DynScope, kind: HandlerKind) -> DynScope {
        scope.with_catch((BindId::new(), ExprId::new()), kind)
    }

    #[test]
    fn nested_errors_count_only_where_a_step_waits() {
        let machine = under(&DynScope::root(), HandlerKind::Machine);
        let outer = under(&machine, HandlerKind::Catch);
        let try_ = under(&outer, HandlerKind::Try);
        let inner = under(&under(&try_, HandlerKind::Catch), HandlerKind::Catch);
        let [machine, outer, try_, inner] =
            [machine, outer, try_, inner].map(|s| s.handler().unwrap());
        assert!(inner.machine().unwrap().same(&machine));
        assert!(try_.machine().unwrap().same(&machine));
        let mut state = rt::GXRt::new_state().unwrap();
        let mut ctx = state.view();
        inner.raise(&mut ctx);
        assert!(try_.has_nested_errors() && machine.has_nested_errors());
        assert!(!outer.has_nested_errors());
        inner.handled(&mut ctx);
        assert!(!try_.has_nested_errors() && !machine.has_nested_errors());
    }

    #[test]
    fn deep_machine_handler_chain_drops_iteratively() {
        let mut scope = DynScope::root();
        for _ in 0..50_000 {
            scope = under(&scope, HandlerKind::Machine);
        }
        assert_eq!(scope.depth(), 50_000);
        drop(scope);
    }
}

#[cfg(test)]
mod static_callees_tests {
    use super::*;

    #[test]
    fn a_join_reaches_every_view_that_has_not_read_it() {
        let index = StaticCallees::default();
        let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
        assert!(index.aliases_after(0).is_none());
        index.join(a, x);
        let sibling = index.aliases_after(0).expect("the sibling's view");
        let joiner = index.aliases_after(0).expect("the joining view");
        assert_eq!((sibling.var(a), joiner.var(a)), (x, x));
        assert!(index.aliases_after(joiner.read_at()).is_none());
        index.join(b, y);
        index.unjoin(a, x);
        let later = index.aliases_after(joiner.read_at()).expect("the changes since");
        assert_eq!((later.var(a), later.var(b)), (a, y));
        assert!(later.read_at() > joiner.read_at());
        index.forget(b);
        let last = index.aliases_after(later.read_at()).expect("the forgotten join");
        assert_eq!(last.var(b), b);
    }

    #[test]
    fn a_view_takes_in_only_what_changed_since_its_table() {
        for n in [64, 4096] {
            let index = StaticCallees::default();
            let pairs: Vec<_> = (0..n).map(|_| (BindId::new(), BindId::new())).collect();
            for (inner, outer) in pairs.iter() {
                index.join(*inner, *outer)
            }
            let old = index.aliases_after(0).expect("the joins");
            let (gone, outer) = pairs[0];
            let joined = BindId::new();
            index.unjoin(gone, outer);
            index.join(joined, outer);
            let later = index.aliases_after(old.read_at()).expect("the changes since");
            let mut visited = 0;
            old.maybe_lacked(&later, |_, _| visited += 1);
            assert_eq!(visited, 1);
            let mut left = vec![];
            old.each_left(&later, |inner, outer| left.push((inner, outer)));
            assert_eq!(left, [(gone, outer)]);
            assert_eq!(
                (later.var(gone), later.var(joined), later.len()),
                (gone, outer, n)
            );
        }
    }
}

#[cfg(test)]
mod late_fires_tests {
    use super::*;
    use crate::prune::{BoundaryRef, ReadStamp, Reader};

    fn reader(
        root: ExprId,
        boundary: Option<BoundaryRef>,
        read: Option<ReadStamp>,
    ) -> Reader {
        Reader { root, boundary, late: true, read }
    }

    #[test]
    fn dedupes_first_wins_and_promotes_to_map() {
        let root = ExprId::new();
        let other = ExprId::new();
        let mut fires = LateFires::default();
        let mut seen = 0usize;
        let readers: Vec<Reader> = (0..64)
            .map(|i| {
                let b = Some(BoundaryRef::new(None));
                let stamp = (i % 2 == 0).then(ReadStamp::default);
                reader(root, b, stamp)
            })
            .collect();

        for (i, r) in readers.iter().enumerate() {
            fires.insert_new(r.clone(), TagValue::fired(Value::I64(i as i64)), |_| {
                seen += 1;
            });
            fires.insert_new(
                r.clone(),
                TagValue::fired(Value::I64((i + 1000) as i64)),
                |_| seen += 1,
            );
            if i + 1 == FEW_LATE {
                assert!(matches!(fires, LateFires::Few(_)));
            } else if i + 1 == FEW_LATE + 1 {
                assert!(matches!(fires, LateFires::Many(_)));
            }
        }
        assert_eq!(seen, readers.len());
        for (i, r) in readers.iter().enumerate() {
            let got = fires
                .get(r.root, r.boundary.as_ref(), r.read.as_ref())
                .expect("queued fire");
            assert_eq!(got.clone().value(), Value::I64(i as i64));
        }
        assert!(fires.get(other, None, None).is_none());
        assert_eq!(fires.iter().count(), readers.len());
    }

    #[test]
    fn delete_binding_cleans_analysis_maps() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let id = BindId::new();
        let target = BindId::new();
        state.cx.bind_reads.lock().insert(id, analysis::BindReads::default());
        state.cx.connect_targets.insert(id);
        state.cx.static_callees.join(id, target);
        state.view().delete_binding(id);
        assert!(!state.cx.bind_reads.lock().contains_key(&id));
        assert!(!state.cx.connect_targets.contains(&id));
        assert_eq!(state.cx.static_callees.aliases_after(0).unwrap().var(id), id);
    }

    #[test]
    fn same_param_types_distinguishes_rtype_and_throws() {
        let i64_t = Type::Primitive(netidx_value::Typ::I64.into());
        let f64_t = Type::Primitive(netidx_value::Typ::F64.into());
        let mk = |rtype: Type, throws: Type| FnType {
            args: GcSlice::from_iter([typ::FnArgType {
                kind: typ::FnArgKind::Positional { name: None },
                typ: i64_t.clone(),
            }]),
            rtype,
            throws,
            ..Default::default()
        };
        let a = mk(i64_t.clone(), Type::Bottom);
        let b = mk(f64_t, Type::Bottom);
        let c = mk(i64_t.clone(), Type::Error(Gc::new(i64_t.clone())));
        assert!(same_param_types(&a, &a));
        assert!(!same_param_types(&a, &b));
        assert!(!same_param_types(&a, &c));
    }

    #[test]
    fn saved_restore_isolates_bind_reads_and_def_assertions() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let bid = BindId::new();
        let lid = LambdaId::new();
        let spec = node::NOP.as_ref().clone();
        state.cx.bind_reads.lock().insert(bid, analysis::BindReads::default());
        state.cx.push_def_assertion(DefAssertion {
            id: lid,
            kind: DefAssertionKind::Async,
            spec,
            flags: BitFlags::empty(),
            said: false,
        });
        let saved = Saved::take(&mut state.cx);
        state.cx.bind_reads.lock().remove(&bid);
        state.cx.remove_def_assertions_for(lid);
        assert!(state.cx.bind_reads.lock().is_empty());
        assert!(state.cx.def_assertions.lock().is_empty());

        saved.restore(&mut state.cx);
        assert!(state.cx.bind_reads.lock().contains_key(&bid));
        assert_eq!(state.cx.def_assertions.lock().iter().count(), 1);
    }

    #[test]
    fn error_handler_mark_pollers_checks_poller_root_and_read_stamp() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let catch_root = ExprId::new();
        let poller_root = ExprId::new();
        let other_root = ExprId::new();
        let handler = DynScope::root()
            .with_catch((BindId::new(), catch_root), HandlerKind::Machine)
            .handler()
            .expect("handler")
            .clone();
        let boundary = prune::BoundaryRef::new(None);
        let guard_state = Arc::new(AtomicU8::new(PollerState::Owed as u8));
        let stamp = prune::ReadStamp::default();
        handler.polled_by_guard_at(
            poller_root,
            &Some(boundary.clone()),
            &guard_state,
            Some(&stamp),
        );

        let cycle = state.rt.cycle();
        let mut ctx = state.view();
        ctx.event.root = Some(poller_root);
        ctx.boundary = Some(boundary.clone());
        let ((), audit1) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(boundary.marked(cycle));
        assert!(!audit1.effects.iter().any(|e| *e == "late_poller"));

        // Same boundary, but guard already ran and stamped `ReadStamp` this cycle.
        stamp.read(cycle);
        let ((), audit2) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(audit2.effects.iter().any(|e| *e == "late_poller"));

        // Unstamped, but current walk is on a different top-level statement root.
        let fresh_stamp = prune::ReadStamp::default();
        let b2 = prune::BoundaryRef::new(None);
        handler.polled_by_guard_at(
            poller_root,
            &Some(b2.clone()),
            &guard_state,
            Some(&fresh_stamp),
        );
        ctx.event.root = Some(other_root);
        ctx.boundary = Some(b2);
        let ((), audit3) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(audit3.effects.iter().any(|e| *e == "late_poller"));
    }
}
