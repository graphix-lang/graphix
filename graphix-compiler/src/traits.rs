use crate::{
    CompileCtx, Effect, ExecCtx, Refs, Scope, TagValue, TypArc, TypSlice,
    analysis::BuildOnlyRefusal,
    arg,
    env::{self, Binder, KeptView},
    expr::{Attr, Expr, ExprId},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr},
    },
    image,
    node::{self, callsite::CallSite, lambda::GXLambda},
    stack,
    typ::{self, FnType, Type},
    wrap,
};
use ahash::AHashMap;
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use log::warn;
use netidx_value::Value;
use poolshark::local::LPooled;
use std::{any::Any, fmt::Debug, sync};

pub trait CustomBuiltinType: Debug + Any + Send + Sync {}

impl CustomBuiltinType for Value {}
impl CustomBuiltinType for Option<Value> {}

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
        let id = if ctx.fusion.needs_forget_id() {
            Some(self.0.spec().id)
        } else {
            self.0.spec_id_if_loaded()
        };
        stack::ensure_sufficient(|| self.0.delete(ctx));
        if let Some(id) = id {
            ctx.fusion.forget_failures(id);
        }
    }

    #[inline]
    pub fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        stack::ensure_sufficient(|| self.0.unregister(ctx))
    }

    pub fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let _site = typ::bounds::Site::enter(self.0.spec());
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

    pub(crate) fn zonk(&mut self, memo: &mut typ::ZonkMemo) {
        stack::ensure_sufficient(|| {
            self.0.zonk_types(memo);
            self.0.for_each_child_mut(&mut |c| c.zonk(memo));
        })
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
        copies: Option<&'a triomphe::Arc<AHashMap<usize, Type>>>,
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

    /// Zonk any types stored on this application (and its body, if any).
    fn zonk_types(&mut self, _memo: &mut typ::ZonkMemo) {}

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
    fn typ(&self) -> TypArc<FnType> {
        TypArc::new(FnType {
            args: TypSlice::from_iter([]),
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

    /// Whether a callable containing this application may be parked across
    /// embedder drops and revived in place via `sleep` + `reborn`.
    fn can_park(&self) -> bool {
        false
    }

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

    /// Called by [`CallSite::fuse`] for builtin callees after all argument
    /// nodes have fused, passing each argument's fused node in parameter order.
    fn fuse_args(
        &mut self,
        _ctx: &mut CompileCtx,
        _args: &[Option<&Node>],
    ) -> Result<()> {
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
/// node kind that compile-time walks tell apart (forwarding wrappers
/// such as `Prune`, `Trait`, and `CallNode` answer their child's view,
/// and one impl may answer several variants: `Unary` answers `Not` or
/// `Neg` by its op, and `SeqLit<K>` answers `Array` or `ListLit` by its
/// kind). No catch-all: a new node type must pick a variant, and a new
/// variant must be handled by every exhaustive match.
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
    Cmp(&'a node::op::Cmp),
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

    /// Zonk every `Type` / `FnType` stored directly on this node (not its
    /// `for_each_child_mut` children — [`Node::zonk`] walks those).
    fn zonk_types(&mut self, memo: &mut typ::ZonkMemo);

    /// Record every bind id referenced or bound by the node and its
    /// children.
    fn refs(&self, refs: &mut Refs) {
        self.for_each_child(&mut |c| c.refs(refs))
    }

    /// The expression this node was compiled from.
    fn spec(&self) -> &Expr;

    /// Fallible counterpart to [`Self::spec`] for image decode paths that inspect
    /// a node's lazy spec and must surface malformed image errors instead of panicking.
    fn try_spec(&self) -> std::result::Result<&Expr, netidx_core::pack::PackError> {
        Ok(self.spec())
    }

    /// The expression id of this node's spec without forcing a lazy image
    /// decode on teardown when no failure tracking needs it.
    fn spec_id_if_loaded(&self) -> Option<ExprId> {
        Some(self.spec().id)
    }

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
        Err(BuildOnlyRefusal::at(
            native_refusal_spec(ctx, node),
            format_compact!(
                "#[native] expression did not fully fuse to native code:{reasons}"
            ),
        ))
    }
}

/// Where to place a `#[native]` refusal: at the caller's callback definition
/// when a `#[native]` call in another module (such as a library wrapper's
/// probe) invokes a formal function parameter passed from caller code, and at
/// `node.spec()` otherwise.
fn native_refusal_spec<'a>(ctx: &'a CompileCtx, mut node: &'a Node) -> &'a Expr {
    let fallback = node.spec();
    loop {
        if let Some(p) = node.as_prune() {
            node = p.child();
            continue;
        }
        match node.view() {
            NodeView::ExplicitParens(ep) => node = &ep.n,
            NodeView::ForkControl(fc) => node = &fc.n,
            NodeView::CallSite(cs) => {
                let mut fn_node = &cs.fnode;
                loop {
                    if let Some(p) = fn_node.as_prune() {
                        fn_node = p.child();
                        continue;
                    }
                    match fn_node.view() {
                        NodeView::ExplicitParens(ep) => fn_node = &ep.n,
                        _ => break,
                    }
                }
                if let NodeView::Ref(r) = fn_node.view()
                    && ctx
                        .env
                        .by_id
                        .get(&r.id)
                        .is_some_and(|b| matches!(b.binder, Some(Binder::Formal)))
                    && let Some(cb) =
                        fusion::standalone::resolve_callback_spec(ctx, fn_node)
                    && cs.spec().ori.source != cb.ori.source
                {
                    return cb;
                }
                return fallback;
            }
            _ => return fallback,
        }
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
