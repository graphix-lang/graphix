mod defaults;
mod dispatch;
mod feeds;
mod image;
mod resolve;
#[cfg(test)]
mod test;

#[cfg(test)]
thread_local! {
    /// The definitions this thread's fingerprints have walked.
    pub(crate) static FINGERPRINT_WALKS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

pub(crate) use defaults::ClockedDefault;
pub(crate) use dispatch::CallNode;
pub(crate) use feeds::{Feeds, QuietAtRoot, publish_production};
pub(crate) use image::{ImagedRefs, InstanceRefs, InstanceRefsTable};

use self::feeds::{Absent, collect_callee_refs};
use super::{
    Nop, WakeBit,
    bind::Ref,
    compiler::compile,
    lambda::{GXLambda, Lambda},
};
use crate::{
    Apply, ApplyView, BindId, CFlag, CompileCtx, ExecCtx, LambdaId, LambdaInstanceId,
    Node, NodeView, Refs, Scope, TagValue, TypArc, bailat,
    cost::ForkSite,
    ctx::NotRecursion,
    env::{KeptView, LoadToken},
    explain::{self, Because, Explain, Note, Reached},
    expr::{ApplyExpr, At, Expr, ExprId, ExprKind, ModPath},
    fusion::{
        self,
        emit::{
            BodyCx, Called, CompiledExpr, emit_builtin_call_node, emit_lambda_call_node,
        },
        lowering::MarshalArg,
        share::{self, SlotShare},
    },
    seek::BoundBy,
    typ::{FnArgType, FnType, Type},
    wrap,
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use enumflags2::BitFlags;
use indexmap::{IndexMap, map::Entry as ArgEntry};
use netidx_core::{pack::PackError, path::Path};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt, mem,
    sync::{
        OnceLock,
        atomic::{AtomicBool, Ordering::Relaxed},
    },
};
use triomphe::Arc as TArc;

/// Reject a direct call to a sync variadic builtin with no positional
/// arguments (`str::concat()`, `and()`): the node has no data inputs and
/// can never fire. Only a `Ref` to a binding that names the builtin is
/// checkable.
fn reject_dead_variadic_call(
    ctx: &CompileCtx,
    scope: &Scope,
    f: &Expr,
    args: &TArc<[(Option<ArcStr>, Expr)]>,
) -> Result<()> {
    let path = match &f.kind {
        ExprKind::Ref { name } => name,
        _ => return Ok(()),
    };
    if args.iter().any(|(label, _)| label.is_none()) {
        return Ok(());
    }
    let Some((_, bind)) = ctx.env.lookup_bind(&scope.lexical, path).ok().flatten() else {
        return Ok(());
    };
    let Some(info) = ctx.builtin_bindings.get(&bind.id) else {
        return Ok(());
    };
    if info.typ.vargs.is_none()
        || info.typ.args.iter().any(|a| a.is_positional())
        || !ctx.builtin_effect(info.name.as_str()).kind().is_sync()
    {
        return Ok(());
    }
    bail!(
        "calling `{path}` with no positional arguments can never produce \
         a value: a sync variadic builtin with no data inputs never fires. \
         Pass it at least one argument, or use never() to express a value \
         that never arrives"
    )
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, netidx_derive::Pack)]
pub(crate) enum ArgKey {
    Positional(usize),
    Named(ArcStr),
}

impl ArgKey {
    fn keyed<'a>(
        labels: impl Iterator<Item = Option<&'a ArcStr>>,
    ) -> impl Iterator<Item = ArgKey> {
        let mut positional = 0;
        labels.map(move |label| match label {
            Some(name) => ArgKey::Named(name.clone()),
            None => {
                positional += 1;
                ArgKey::Positional(positional - 1)
            }
        })
    }

    /// Each formal's key in signature order: a labeled parameter by
    /// name, the k-th positional one as `Positional(k)`.
    pub(crate) fn of_formals(args: &[FnArgType]) -> impl Iterator<Item = ArgKey> + '_ {
        Self::keyed(args.iter().map(|a| a.label()))
    }

    /// Each written argument's key in source order.
    pub(crate) fn of_written(
        args: &[(Option<ArcStr>, Expr)],
    ) -> impl Iterator<Item = ArgKey> + '_ {
        Self::keyed(args.iter().map(|(label, _)| label.as_ref()))
    }

    /// The variadic keys of a signature with `positional` positional
    /// formals.
    fn variadic(positional: usize) -> impl Iterator<Item = ArgKey> {
        (positional..).map(ArgKey::Positional)
    }
}

impl fmt::Display for ArgKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ArgKey::Positional(k) => write!(f, "positional argument {k}"),
            ArgKey::Named(name) => write!(f, "#{name}"),
        }
    }
}

/// The call's argument nodes, keyed for signature lookups and iterating
/// in source order: the written arguments, then the defaults a bind
/// added. A forked update merges its parts in that order.
pub(crate) type ArgMap = IndexMap<ArgKey, Arg, ahash::RandomState>;

#[derive(Debug)]
pub(crate) struct Arg {
    pub id: BindId,
    pub node: Option<Node>,
    pub stage: ArgStage,
    /// Whether this argument was compiled as an active [`ClockedDefault`];
    /// refreshed after `typecheck1` so it survives temporary swaps in `fuse_fed`.
    pub clocked_default: bool,
    /// The argument's expression, which a reference to it shows.
    pub spec: TArc<Expr>,
}

impl Arg {
    pub(crate) fn new(
        id: BindId,
        node: Option<Node>,
        stage: ArgStage,
        spec: TArc<Expr>,
    ) -> Self {
        let clocked_default = node
            .as_ref()
            .and_then(|n| n.downcast_ref::<ClockedDefault>())
            .is_some_and(ClockedDefault::is_active);
        Arg { id, node, stage, clocked_default, spec }
    }

    pub(super) fn refresh_clocked_default(&mut self) {
        self.clocked_default = self
            .node
            .as_ref()
            .and_then(|n| n.downcast_ref::<ClockedDefault>())
            .is_some_and(ClockedDefault::is_active);
    }
}

/// Where an argument came from and, for a default the call omits, how
/// far the bind has taken it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ArgStage {
    /// Written at the call.
    Given,
    /// An omitted default's placeholder before any bind (`fill_omitted`).
    Placeholder,
    /// A default a bind compiled and has not run (`prepare_bind`).
    Compiled,
    /// A default every update runs: a static bind's from the first
    /// update, another bind's once `prime_bound` ran it.
    Running,
}

impl ArgStage {
    pub(crate) fn is_default(self) -> bool {
        self != ArgStage::Given
    }

    /// Whether an update runs the argument.
    fn runs(self) -> bool {
        matches!(self, ArgStage::Given | ArgStage::Running)
    }
}

fn compile_apply_args(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    spec: &Expr,
    args: &TArc<[(Option<ArcStr>, Expr)]>,
) -> Result<ArgMap> {
    let mut res = ArgMap::with_capacity_and_hasher(args.len(), Default::default());
    for ((_, expr), key) in args.iter().zip(ArgKey::of_written(args)) {
        let arg_spec = ctx.shared_spec(expr.clone());
        let node = Some(compile(ctx, flags, expr.clone(), scope, top_id)?);
        match res.entry(key) {
            ArgEntry::Occupied(e) => bailat!(spec, "duplicate argument {}", e.key()),
            ArgEntry::Vacant(e) => {
                e.insert(Arg::new(BindId::new(), node, ArgStage::Given, arg_spec));
            }
        }
    }
    Ok(res)
}

/// What a [`CallSite`] knows about its callee.
#[derive(Debug)]
pub(crate) enum Callee {
    /// No callee bound yet. `fnode` is re-evaluated every cycle; the
    /// first cycle it yields a `LambdaDef`, `update()` binds.
    DynamicUnbound,
    /// Bound to a callee that may change cycle-to-cycle; `def` is kept
    /// for the per-cycle identity check against `fnode.update()`.
    DynamicBound { def: Value, apply: Box<dyn Apply> },
    /// `def`'s instance, built before the first dispatch
    /// ([`CallSite::prebind`]); the first dispatch runs its compiled
    /// defaults ([`CallSite::prime_bound`]) and binds it.
    Prebound { def: Value, apply: Box<dyn Apply> },
    /// Binding `def` failed: the call is bottom until `fnode` yields
    /// another definition.
    Failed(Value),
    /// Pre-bound at compile time by [`CallSite::try_static_resolve`]; the
    /// per-cycle identity check is skipped (`fnode.update()` still runs
    /// for effects). `first_update` marks the next update as the
    /// instance's first dispatch: it keeps every quiet production for the
    /// bind to stand (`QuietAtRoot::Stand`) and enters the body
    /// (`ExecCtx::enter_body`), a birth only inside an enclosing birth or
    /// for a seq step's due call (`step_due`).
    Static { apply: Box<dyn Apply>, first_update: bool },
    /// A statically bound instance the image holds in its heap, decoded
    /// by the first dispatch; `refs` is the body's summary until then,
    /// whose reads the site holds registered while it is imaged.
    Imaged {
        instance: LambdaInstanceId,
        first_update: bool,
        refs: ImagedRefs,
        /// The reader its reads stand for, and whether they are
        /// registered: not while the instance around it decodes at its
        /// own first dispatch, which dispatches this site too unless it
        /// leaves it unreached (`CallSite::hold_imaged`).
        reader: crate::prune::Reader,
        held: bool,
    },
}

/// Watches the dynamic module load a bound callee belongs to so the
/// site wakes and tears down when that load retires.
#[derive(Debug)]
struct LoadWatch {
    load: TArc<LoadToken>,
    reader: crate::prune::Reader,
}

/// The definition and instance a site resolved to at compile time, and
/// the instance's resolved type. A self-call site (resolved while its
/// definition's instance with the same identity was elaborating) names
/// that enclosing instance and stays dynamically bound: at runtime it
/// binds an instance per activation.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct StaticCallTarget {
    pub definition: LambdaId,
    pub instance: LambdaInstanceId,
    pub ftype: TypArc<FnType>,
}

impl Callee {
    fn to_static(apply: Box<dyn Apply>, first_update: bool) -> Self {
        Callee::Static { apply, first_update }
    }

    pub(crate) fn apply(&self) -> Option<&dyn Apply> {
        match self {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(&**apply),
        }
    }

    /// Whether the callee is a builtin whose result its arguments alone
    /// decide ([`crate::Effect::Stateless`]).
    fn stateless(&self, ctx: &ExecCtx<'_>) -> bool {
        match self.apply().map(|f| f.view()) {
            Some(ApplyView::BuiltIn(name)) => {
                matches!(ctx.builtin_effect(name), crate::Effect::Stateless(_))
            }
            _ => false,
        }
    }

    pub(crate) fn apply_mut(&mut self) -> Option<&mut (dyn Apply + 'static)> {
        match self {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(&mut **apply),
        }
    }

    /// Reset to `DynamicUnbound`, returning the bound apply for deletion;
    /// an imaged instance has nothing to delete and stays imaged.
    fn take_apply(&mut self) -> Option<Box<dyn Apply>> {
        if matches!(self, Callee::Imaged { .. }) {
            return None;
        }
        match mem::replace(self, Callee::DynamicUnbound) {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(apply),
        }
    }
}

/// What a static-instantiation cap left dynamic.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Capped {
    /// A collection call leading back into a recursion it was reached from.
    Recursion,
    Nest,
    /// A call left dynamic because its statement reached the per-statement
    /// static-instance cap.
    StmtLimit,
}

impl Capped {
    pub(super) fn image(capped: Option<Self>) -> u8 {
        match capped {
            None => 0,
            Some(Self::Recursion) => 1,
            Some(Self::Nest) => 2,
            Some(Self::StmtLimit) => 3,
        }
    }

    pub(super) fn of_image(tag: u8) -> Result<Option<Self>, PackError> {
        match tag {
            0 => Ok(None),
            1 => Ok(Some(Self::Recursion)),
            2 => Ok(Some(Self::Nest)),
            3 => Ok(Some(Self::StmtLimit)),
            _ => Err(PackError::UnknownTag),
        }
    }
}

#[derive(Debug)]
pub struct CallSite {
    pub(super) slept: WakeBit,
    pub(super) spec: TArc<Expr>,
    pub(super) ftype: Option<TypArc<FnType>>,
    pub(super) rtype: Type,
    pub(crate) fnode: Node,
    pub(crate) args: ArgMap,
    pub(crate) arg_refs: Vec<Node>,
    pub(crate) callee: Callee,
    pub(crate) static_target: Option<StaticCallTarget>,
    pub(crate) recursive_edge: AtomicBool,
    pub(crate) runtime_recursive: AtomicBool,
    pub(super) not_recursion: NotRecursion,
    pub(super) capped: Option<Capped>,
    pub(super) flags: BitFlags<CFlag>,
    pub(super) scope: Scope,
    pub(super) top_id: ExprId,
    pub(super) resident: TagValue,
    /// A collection slot's share of its prototype's kernels, taken by
    /// the instance it binds.
    pub(crate) share: Option<SlotShare>,
    /// For a collection slot call, the prototype's positional argument
    /// `BindId`s so analysis copies their recorded reads onto the slot's
    /// callback formals.
    pub(crate) proto_args: Option<TArc<SmallVec<[BindId; 3]>>>,
    /// The bound callee's function went bottom and its instance sleeps.
    absent: Option<Box<Absent>>,
    /// A seq step issued this call and has not yet received an answer: a
    /// fresh bind (whether the function was bottom at issue or replaced while
    /// pending) receives the step's birth and fresh frame.
    step_due: bool,
    /// `CallSite::sleep` ran since the last update (an enclosing arm slept,
    /// distinct from `update_bottom_callee` setting `slept`).
    arm_slept: bool,
    kind: SiteKind,
    /// The imaged instance decoded at this update's dispatch: the sites
    /// its first update leaves imaged are held after it.
    decoded: bool,
    pub(crate) fork: ForkSite,
    /// The bindings this call resolved statically, carried into fused
    /// kernels so the debugger's `why` reaches through inlined calls.
    resolved_callees: SmallVec<[BindId; 1]>,
    /// The dynamic module loads the bound callee depends on and the
    /// readers registered on their retirement variables, if any.
    load_watch: Option<Box<SmallVec<[LoadWatch; 1]>>>,
    /// What the view this site was checked in names of the kept impls:
    /// the instance a run-time bind builds dispatches to them as a static
    /// call's does.
    kept: Option<Box<KeptView>>,
    /// Under a check by bounds, the copy of a generic binding's scheme
    /// the site's function, a read of it, took: the check fixes it, and
    /// the static instance is built at it.
    copies: Option<TArc<AHashMap<usize, Type>>>,
    /// Cached sorted external (`refed - bound`) refs of a bound lambda
    /// callee, populated lazily during `wake` ref walks and cleared when
    /// the callee binds, sleeps, or learns new refs.
    callee_refs: OnceLock<Box<[BindId]>>,
}

/// What a call site is beside a call.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum SiteKind {
    #[default]
    Call,
    /// A `fresh` block's call (`design/fresh_blocks.md`): it holds no
    /// instance until its argument first fires, and builds a new one,
    /// born, at each fire.
    Fresh,
    /// The `core::once(e)` a seq's `await(e)` is (`design/seq_blocks.md`):
    /// its machine owes it no fire of `e` from before the run it is in.
    Await,
}

impl SiteKind {
    fn image(self) -> u8 {
        match self {
            SiteKind::Call => 0,
            SiteKind::Fresh => 1,
            SiteKind::Await => 2,
        }
    }

    fn of_image(tag: u8) -> Result<Self, PackError> {
        match tag {
            0 => Ok(SiteKind::Call),
            1 => Ok(SiteKind::Fresh),
            2 => Ok(SiteKind::Await),
            _ => Err(PackError::UnknownTag),
        }
    }
}

/// The registered builtin a site calls by name: its function is a
/// binding the index resolves to a builtin's definition, or one bound to
/// the builtin directly.
pub(crate) fn static_builtin<'a>(
    ctx: &'a CompileCtx,
    cs: &CallSite,
) -> Option<&'a ArcStr> {
    let NodeView::Ref(r) = cs.fnode().view() else { return None };
    if ctx.var_written(r.id) {
        return None;
    }
    if let Some(d) = ctx
        .bind_to_lambda
        .get(&r.id)
        .and_then(|v| v.downcast_ref::<super::lambda::LambdaDef>())
    {
        return d.builtin_name();
    }
    ctx.builtin_binding(r.id).map(|i| &i.name)
}

impl CallSite {
    /// Whether this call site was left dynamic by a static-instantiation cap.
    pub fn is_capped(&self) -> bool {
        self.capped.is_some()
    }
    /// An unbound site over compiled parts; `ftype` is `None` until
    /// `typecheck0` instantiates it.
    pub(crate) fn unbound(
        spec: TArc<Expr>,
        ftype: Option<FnType>,
        rtype: Type,
        fnode: Node,
        args: ArgMap,
        scope: Scope,
        flags: BitFlags<CFlag>,
        top_id: ExprId,
    ) -> Self {
        Self {
            slept: WakeBit::default(),
            spec,
            ftype: ftype.map(TypArc::new),
            rtype,
            fnode,
            args,
            arg_refs: Vec::new(),
            callee: Callee::DynamicUnbound,
            static_target: None,
            recursive_edge: AtomicBool::new(false),
            runtime_recursive: AtomicBool::new(false),
            not_recursion: NotRecursion::default(),
            capped: None,
            flags,
            scope,
            top_id,
            resident: TagValue::phantom(),
            share: None,
            proto_args: None,
            absent: None,
            step_due: false,
            arm_slept: false,
            kind: SiteKind::Call,
            load_watch: None,
            kept: None,
            copies: None,
            decoded: false,
            fork: ForkSite::default(),
            resolved_callees: SmallVec::new(),
            callee_refs: OnceLock::new(),
        }
    }

    fn set_callee(&mut self, callee: Callee) {
        self.callee = callee;
        self.callee_refs.take();
    }

    /// Whether this is a `fresh` block's call.
    pub(crate) fn is_fresh(&self) -> bool {
        self.kind == SiteKind::Fresh
    }

    /// Whether this is a seq's `await`.
    pub(crate) fn is_await(&self) -> bool {
        self.kind == SiteKind::Await
    }

    /// Whether any dynamic module load the bound callee depends on has retired.
    pub(crate) fn is_retired(&self) -> bool {
        self.load_watch.as_ref().is_some_and(|ws| ws.iter().any(|w| w.load.is_retired()))
    }

    pub(crate) fn is_absent(&self) -> bool {
        self.absent.is_some()
    }

    pub(crate) fn is_step_due(&self) -> bool {
        self.step_due
    }

    pub(crate) fn has_load_watch(&self) -> bool {
        self.load_watch.is_some()
    }

    pub(crate) fn resolved_callees_empty(&self) -> bool {
        self.resolved_callees.is_empty()
    }

    pub(crate) fn resident_is_phantom(&self) -> bool {
        self.resident.tag() == crate::Tag::STALE_BOTTOM
    }

    pub(crate) fn has_kept_view(&self) -> bool {
        self.kept.is_some()
    }

    fn note_kept_view(&mut self, ctx: &CompileCtx) {
        if self.kept.is_none() {
            self.kept = ctx.env.kept_view().map(Box::new)
        }
    }

    /// Record `id`, a binding this call resolved statically.
    pub(super) fn record_resolved_callee(&mut self, id: BindId) {
        if !self.resolved_callees.contains(&id) {
            self.resolved_callees.push(id)
        }
    }

    /// Record `id` (if any) and the definition's own `BindId` (if any) so
    /// fused calls through aliases (`let h = helper`) carry `helper` in
    /// `FusedKernel::inlined_callees`.
    pub(super) fn record_resolved_def(
        &mut self,
        id: Option<BindId>,
        def: &super::lambda::LambdaDef,
    ) {
        if let Some(id) = id {
            self.record_resolved_callee(id);
        }
        if let Some(def_id) = def.bind_id() {
            self.record_resolved_callee(def_id);
        }
    }

    /// The function type at this call site with the site's tvars unified
    /// in. `None` before typecheck, or if this site errored first.
    pub fn ftype(&self) -> Option<&FnType> {
        self.ftype.as_deref()
    }

    /// The detached, resolved function type owned by a statically-bound
    /// callee instance.
    pub fn resolved_ftype(&self) -> Option<&FnType> {
        self.static_target.as_ref().map(|target| &*target.ftype)
    }

    pub(crate) fn static_target(&self) -> Option<&StaticCallTarget> {
        self.static_target.as_ref()
    }

    /// Whether this is a self-call: its target is an instance that was
    /// still checking where the call resolved, which it shares, holding
    /// none of its own.
    pub(crate) fn shares_instance(&self) -> bool {
        self.static_target.is_some() && matches!(self.callee, Callee::DynamicUnbound)
    }

    /// Where this call runs a collection whose callback is the bare name
    /// of a recursion still checking here (`array::map(xs, t)` in `t`):
    /// the collection's prototype call, a self-call of that recursion,
    /// and the binding this call names it by.
    pub(crate) fn recursion_callback(&self) -> Option<(&CallSite, BindId)> {
        let Some(ApplyView::Lambda(g)) = self.resolved_apply() else { return None };
        let (call, name) = self.loop_callback(g)?;
        call.shares_instance().then_some((call, name))
    }

    /// Where this call shares `g`, a collection's instance whose
    /// callback is the recursion this call names bare (`array::map(xs,
    /// k)` in `k`, run by `array::map(ys, k)`): `g`'s prototype call,
    /// which holds the recursion's instance, and the binding this call
    /// names it by.
    pub(crate) fn shared_loop_callback<'a>(
        &'a self,
        g: &'a GXLambda,
    ) -> Option<(&'a CallSite, BindId)> {
        let target = self.static_target.as_ref()?;
        if !self.shares_instance() || target.instance != g.instance_id() {
            return None;
        }
        let (call, name) = self.loop_callback(g)?;
        matches!(call.resolved_apply(), Some(ApplyView::Lambda(_)))
            .then_some((call, name))
    }

    /// The prototype call of the loop of `g`, a collection-bodied
    /// instance, and the binding this call passes for the formal that
    /// call makes its call through.
    fn loop_callback<'a>(&'a self, g: &'a GXLambda) -> Option<(&'a CallSite, BindId)> {
        let prototype = match g.body().view() {
            NodeView::MapQ(m) => &m.prototype,
            NodeView::FoldQ(f) => &f.prototype,
            _ => return None,
        };
        let NodeView::CallSite(call) = prototype.view() else { return None };
        let NodeView::Ref(formal) = call.fnode().view() else { return None };
        let key =
            ArgKey::of_formals(&g.typ().args).zip(g.args()).find_map(|(key, pat)| {
                (pat.single_bind_id() == Some(formal.id)).then_some(key)
            })?;
        match self.arg(&key)?.view() {
            NodeView::Ref(r) => Some((call, r.id)),
            _ => None,
        }
    }

    /// Whether this site's callee was bound at compile time and no rebind
    /// replaces it.
    pub(crate) fn bound_statically(&self) -> bool {
        matches!(self.callee, Callee::Static { .. })
    }

    pub(crate) fn is_recursive_edge(&self) -> bool {
        self.recursive_edge.load(Relaxed)
    }

    pub(crate) fn is_runtime_recursive(&self) -> bool {
        self.runtime_recursive.load(Relaxed)
    }

    pub(crate) fn set_recursive_edge(&self, recursive: bool) {
        self.recursive_edge.store(recursive, Relaxed)
    }

    /// Source-order argument list. Pair with `args()` to recover the
    /// runtime sub-Node per arg.
    pub fn spec_args(&self) -> &TArc<[(Option<ArcStr>, Expr)]> {
        match &self.spec.kind {
            ExprKind::Apply(a) => &a.args,
            _ => unreachable!("CallSite spec must be ExprKind::Apply"),
        }
    }

    /// Look up a positional argument's compiled sub-Node.
    pub fn arg_positional(&self, idx: usize) -> Option<&Node> {
        self.arg(&ArgKey::Positional(idx))
    }

    /// Every argument the call wrote, compiled.
    pub(crate) fn arg_nodes(&self) -> impl Iterator<Item = &Node> {
        self.args.values().filter_map(|a| a.node.as_ref())
    }

    /// The order the node-walk updates `nodes`, some of this call's
    /// argument nodes in another order: their indices by each one's place
    /// among the arguments, the written ones then the defaults a bind
    /// added; a node that is no argument goes last. It is the order their
    /// raises reach a handler.
    pub(crate) fn update_order(&self, nodes: &[Option<&Node>]) -> SmallVec<[usize; 12]> {
        let rank = |n: Option<&Node>| {
            n.and_then(|n| self.arg_nodes().position(|a| std::ptr::eq(a, n)))
                .unwrap_or(usize::MAX)
        };
        let mut order: SmallVec<[usize; 12]> = (0..nodes.len()).collect();
        order.sort_by_key(|i| rank(nodes[*i]));
        order
    }

    /// Look up a labeled argument's compiled sub-Node.
    pub fn arg_named(&self, name: &ArcStr) -> Option<&Node> {
        self.arg(&ArgKey::Named(name.clone()))
    }

    fn arg(&self, key: &ArgKey) -> Option<&Node> {
        self.args.get(key).and_then(|a| a.node.as_ref())
    }

    /// The function expression's compiled Node.
    pub fn fnode(&self) -> &Node {
        &self.fnode
    }

    /// View the [`Apply`] this CallSite is bound to; `None` until a
    /// runtime bind or `try_static_resolve` has populated `self.callee`.
    pub fn resolved_apply(&self) -> Option<ApplyView<'_>> {
        self.callee.apply().map(|a| a.view())
    }

    /// The call `spec` compiled: its function and arguments, unbound.
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: TArc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &TArc<[(Option<ArcStr>, Expr)]>,
        f: &TArc<Expr>,
    ) -> Result<Node> {
        let mut f = f;
        while let ExprKind::ExplicitParens(inner) = &f.kind {
            f = inner;
        }
        reject_dead_variadic_call(ctx, scope, f, args).at(&spec)?;
        // a call's function is compiled as written: a trait method named
        // here is the dispatcher itself, never its eta-expansion
        let fnode = match &f.kind {
            ExprKind::Ref { name } => Ref::compile(ctx, f.clone(), scope, top_id, name)?,
            _ => compile(ctx, flags, (**f).clone(), scope, top_id)?,
        };
        let args = compile_apply_args(ctx, flags, scope, top_id, &spec, args)?;
        let rtype = ctx.instance_node_type(spec.id).unwrap_or_else(Type::empty_tvar);
        let site =
            Self::unbound(spec, None, rtype, fnode, args, scope.clone(), flags, top_id);
        Ok(Node::new(CallNode::Call(site)))
    }

    /// The call a lowering marks: a `fresh` block's `(|event| body)(event)`,
    /// an `await`'s `core::once(e)`. For `fresh`, the event compiles under
    /// `scope` (keeping any enclosing `on` scope or call clock) while the
    /// body lambda and site scope detach `on`.
    pub(crate) fn compile_marked(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        top_id: ExprId,
        call: &TArc<Expr>,
        kind: SiteKind,
    ) -> Result<Node> {
        let ExprKind::Apply(ApplyExpr { args, function }) = &call.kind else {
            bail!("BUG: a marked call is no call")
        };
        if kind == SiteKind::Fresh {
            let body_scope = scope.without_on();
            let fnode = compile(ctx, flags, (**function).clone(), &body_scope, top_id)?;
            let args = compile_apply_args(ctx, flags, scope, top_id, call, args)?;
            let rtype = ctx.instance_node_type(call.id).unwrap_or_else(Type::empty_tvar);
            let mut site = Self::unbound(
                call.clone(),
                None,
                rtype,
                fnode,
                args,
                body_scope,
                flags,
                top_id,
            );
            site.kind = kind;
            return Ok(Node::new(CallNode::Call(site)));
        }
        let mut node =
            Self::compile(ctx, flags, call.clone(), scope, top_id, args, function)?;
        match node.downcast_mut::<CallNode>().and_then(CallNode::call_mut) {
            Some(site) => site.kind = kind,
            None => bail!("BUG: a marked call is no call site"),
        }
        Ok(node)
    }

    /// The active dynamic catch handler and owning top-level expression for
    /// this call site, when inside a `catch` scope.
    pub(crate) fn raise_handler(&self) -> Option<(crate::ErrorHandler, ExprId)> {
        self.scope.dynamic.handler().map(|h| (h, self.top_id))
    }

    /// Take this call's argument nodes in source order under synthesized
    /// names (`#a<i>`, or `#s` for the argument at `self_key`). Returns the
    /// `(name, node)` pairs and the `(label, name)` list a synthesized
    /// call spells them with.
    pub(super) fn take_operands(
        &mut self,
        self_key: Option<&ArgKey>,
    ) -> Result<(LPooled<Vec<(ArcStr, Node)>>, LPooled<Vec<(Option<ArcStr>, ArcStr)>>)>
    {
        let ExprKind::Apply(ApplyExpr { args, .. }) = &self.spec.kind else {
            bail!("call site without an apply spec: {}", self.spec)
        };
        let mut operands: LPooled<Vec<(ArcStr, Node)>> = LPooled::take();
        let mut names: LPooled<Vec<(Option<ArcStr>, ArcStr)>> = LPooled::take();
        for (i, ((label, _), key)) in
            args.iter().zip(ArgKey::of_written(args)).enumerate()
        {
            let name: ArcStr = if Some(&key) == self_key {
                literal!("#s")
            } else {
                format_compact!("#a{i}").as_str().into()
            };
            let Some(node) = self.args.get_mut(&key).and_then(|a| a.node.take()) else {
                bail!("call site argument {i} has no node: {}", self.spec)
            };
            operands.push((name.clone(), node));
            names.push((label.clone(), name));
        }
        Ok((operands, names))
    }

    /// `node` as this call's lowering, which stands for it from now on
    /// ([`CallNode`]): the function node and any remaining argument
    /// nodes are discarded.
    pub(super) fn lowering(&mut self, ctx: &mut CompileCtx, node: Node) -> Result<Node> {
        wrap!(node, self.rtype.check_contains(&ctx.env, node.typ()))?;
        for arg in self.args.values_mut() {
            if let Some(n) = arg.node.take() {
                ctx.discard(n);
            }
        }
        for n in self.arg_refs.drain(..) {
            ctx.discard(n);
        }
        let old = mem::replace(&mut self.fnode, Node::new(Nop { typ: Type::Bottom }));
        ctx.discard(old);
        Ok(node)
    }

    /// Re-point this call's function node at binding `bind`.
    pub(super) fn retarget(&mut self, ctx: &mut CompileCtx, bind: BindId) {
        let typ = ctx.env.by_id.get(&bind).map(|b| b.typ.clone()).unwrap_or(Type::Bottom);
        let fspec = match &self.spec.kind {
            ExprKind::Apply(a) => (*a.function).clone(),
            _ => (*self.spec).clone(),
        };
        let fnode = Ref::new(ctx, bind, typ, self.top_id, fspec);
        let old = mem::replace(&mut self.fnode, fnode);
        ctx.discard(old);
    }
}

impl CallSite {
    /// The argument this call passes for the parameter the walk seeks,
    /// where its function's instance binds it.
    fn passes(&self, refs: &Refs) -> Option<&Arg> {
        if !refs.seeks_binding() {
            return None;
        }
        let ApplyView::Lambda(g) = self.callee.apply()?.view() else { return None };
        let NodeView::Ref(passed) =
            self.arg_refs.get(g.param(|id| refs.seeks(id))?)?.view()
        else {
            return None;
        };
        self.args.values().find(|a| a.id == passed.id)
    }

    /// Why the call has no value: an argument has none, it has not been
    /// made, the function's body has none, or a builtin has not answered.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let mut parts = Vec::new();
        cx.explain(&self.fnode, &mut parts);
        for a in self.args.values() {
            cx.param(a.id);
            if let Some(n) = &a.node {
                cx.explain(n, &mut parts)
            }
        }
        let called = match self.callee.apply().map(|f| f.view()) {
            None => Reached::Nothing,
            Some(ApplyView::BuiltIn(_) | ApplyView::Opaque) => Reached::BuiltIn,
            Some(ApplyView::Lambda(g)) => {
                if cx.enter_call() {
                    g.explain(cx, &mut parts)
                }
                Reached::Function
            }
        };
        let note = Note::Call { called, fresh: self.is_fresh(), awaits: self.is_await() };
        let spec = TArc::new((*self.spec).clone());
        out.push(Because::Of { spec, note, parts })
    }
}

impl CallSite {
    pub(crate) fn typ(&self) -> &Type {
        &self.rtype
    }

    pub(crate) fn spec(&self) -> &Expr {
        &self.spec
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        if let Some(arg) = self.passes(refs) {
            let because = arg.node.as_ref().map(Explain::of).unwrap_or_default();
            let spec = TArc::new((*self.spec).clone());
            refs.sought(spec, BoundBy::Param, None, because, |r| {
                if let Some(n) = &arg.node {
                    n.refs(r)
                }
            })
        }
        if !refs.skip_callees {
            if let Some(fun) = self.callee.apply() {
                match (fun.view(), refs.callees.as_mut()) {
                    (ApplyView::Lambda(g), Some(callees)) => {
                        callees.push(g.instance_id())
                    }
                    (ApplyView::Lambda(_), None)
                        if super::wake::external_refs()
                            && refs.seek.is_none()
                            && refs.inlined_callees.is_none() =>
                    {
                        let free =
                            self.callee_refs.get_or_init(|| collect_callee_refs(fun));
                        refs.refed.extend(free.iter().copied());
                    }
                    _ => {
                        refs.enter_call(&self.spec);
                        fun.refs(refs);
                        refs.leave_call()
                    }
                }
            }
            // CR claude for claude: [bug/medium] A debugger's seek (`Refs::seeking`)
            // learns nothing from an imaged callee: this adds the summary's ids and
            // never enters the body, and `passes` finds no parameter either. So on a
            // run restored from its image, `why x` for a `let` or a parameter inside a
            // call the program has not made yet answers "nothing in the program's nodes
            // binds it", where a --no-cache run walks from x to the select that holds
            // the other arm. That is the question `why` is for, and every start after
            // the first is a cached one. The simplest repair changes no node: when a
            // seek's binding is in the imaged `RefsSummary::bound`, report this site as
            // the source, with its call path and a note that the call has not been
            // made. To give the whole chain instead, the debugger must materialize the
            // site, and then also do what the first dispatch does after it
            // (`hold_imaged` over the decoded body), or the nested imaged sites' reads
            // stay unregistered and a pruned walk can miss a delivery. Probe:
            // design/review-2026-12-26/repro/c-image-why-unentered-call.sh (c-image-01)
            if let Callee::Imaged { instance, refs: imaged, .. } = &self.callee {
                imaged.flat(*instance).add_to(refs);
            }
        }
        refs.inlined_callees(&self.resolved_callees);
        self.fnode.refs(refs);
        for arg in self.args.values() {
            refs.bound.insert(arg.id);
            if let Some(ref n) = arg.node {
                n.refs(refs);
            }
        }
        for n in &self.arg_refs {
            n.refs(refs);
        }
    }

    pub(crate) fn view(&self) -> NodeView<'_> {
        NodeView::CallSite(self)
    }

    pub(crate) fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // Reached when this call did not inline: fuse its args in source
        // order, then give the callee its hook.

        fusion::fuse(&mut self.fnode, ctx)?;
        fusion::fuse_parts(self.args.values_mut().filter_map(|a| a.node.as_mut()), ctx)?;
        if let Some(apply) = self.callee.apply_mut() {
            apply.fuse(ctx)?;
            if matches!(apply.view(), ApplyView::BuiltIn(_)) && !self.arg_refs.is_empty()
            {
                let mut arg_nodes: SmallVec<[Option<&Node>; 8]> =
                    SmallVec::with_capacity(self.arg_refs.len());
                for r in &self.arg_refs {
                    let node = match r.view() {
                        NodeView::Ref(rf) => self
                            .args
                            .values()
                            .find(|a| a.id == rf.id)
                            .and_then(|a| a.node.as_ref()),
                        _ => None,
                    };
                    arg_nodes.push(node);
                }
                apply.fuse_args(ctx, &arg_nodes)?;
            }
        } else if self.deferred_collection(ctx).is_some() {
            share::note_skipped(ctx);
        }
        Ok(None)
    }

    pub(crate) fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.args.values().any(|a| a.clocked_default) {
            return Err(fusion::blocker(&self.spec, "call has a clocked default".into()));
        }
        if let Some(f) = self.callee.apply() {
            if let Some(cv) = f.emit_clif(self, cx)? {
                return Ok(cv);
            }
            // A resolved lambda callee is a cross-kernel call; an
            // undiscovered site de-fuses.
            if matches!(f.view(), ApplyView::Lambda(_)) {
                if let Some(own) = cx.loop_own_call(self) {
                    return emit_lambda_call_node(cx, self, Called::Own(own));
                }
                if let Some(info) = cx.lambda_site(self.spec.id).cloned() {
                    return emit_lambda_call_node(cx, self, Called::Other(&info));
                }
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: lambda call site `{}` not discovered — \
                         subtree node-walks",
                        self.spec.kind
                    ),
                ));
            }
        }
        if let Some(g) = cx.shared_loop(self)
            && let Some(cv) = Apply::emit_clif(g, self, cx)?
        {
            return Ok(cv);
        }
        // A value-position self-call: `self.callee` is unresolved here.
        if let Some(own) = cx.own_call(self) {
            return emit_lambda_call_node(cx, self, Called::Own(own));
        }
        if let Some(info) = cx.lambda_site(self.spec.id).cloned() {
            return emit_lambda_call_node(cx, self, Called::Other(&info));
        }
        if self.is_recursive_edge() {
            bail!("emit_clif: mutually recursive static call edge is not supported")
        }
        // A `MarshalArg::Call(i)` indexes the source-order arg list, which
        // spans labeled and positional args; `Default(name)` is this site's
        // compiled default node.
        let info = match cx.builtin_site(self.spec.id) {
            Some(info) => info.clone(),
            None if self.callee.apply().is_none() && self.capped.is_some() => {
                if let Some(b) = self.capped_blocker() {
                    return Err(b.into());
                }
                unreachable!("capped_blocker is Some when self.capped is Some")
            }
            None if self.callee.apply().is_none() => {
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: call `{}` has no static callee: its function is \
                         a run-time value, so it dispatches at run time",
                        self.spec.kind
                    ),
                ));
            }
            None => {
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: builtin call site `{}` not discovered — doesn't fuse",
                        self.spec.kind
                    ),
                ));
            }
        };
        let written = self.spec_args();
        let source_nodes = ArgKey::of_written(written)
            .map(|key| {
                self.arg(&key)
                    .ok_or_else(|| anyhow!("emit_clif: missing call-site arg node"))
            })
            .collect::<Result<SmallVec<[&Node; 8]>>>()?;
        let arg_nodes = info
            .marshal_args
            .iter()
            .map(|m| match m {
                MarshalArg::Call(call_idx) => {
                    source_nodes.get(*call_idx).copied().ok_or_else(|| {
                        anyhow!("emit_clif: marshal arg index {call_idx} out of range")
                    })
                }
                MarshalArg::Default(name) => self.arg_named(name).ok_or_else(|| {
                    anyhow!("emit_clif: defaulted arg `{name}` has no compiled node")
                }),
            })
            .collect::<Result<SmallVec<[_; 8]>>>()?;
        let order = self.update_order(
            &arg_nodes.iter().map(|n| Some(*n)).collect::<SmallVec<[_; 8]>>(),
        );
        emit_builtin_call_node(cx, &info, &arg_nodes, &order)
    }
}

fn peel_parens(mut node: &Node) -> &Node {
    while let NodeView::ExplicitParens(p) = node.view() {
        node = &p.n;
    }
    node
}

fn is_seq_pc(name: &ModPath) -> bool {
    let mut parts = Path::parts(&name.0);
    let (Some(first), None) = (parts.next(), parts.next()) else {
        return false;
    };
    first
        .strip_prefix("#seqpc")
        .is_some_and(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()))
}

fn is_seq_pc_sample(s: &super::Sample) -> bool {
    matches!(
        &s.trigger.spec().kind,
        ExprKind::Ref { name } if is_seq_pc(name)
    )
}

/// The lambda literal an argument is: bare, or a seq step's unconditional
/// entry sample (`#seqpc ~! |x| ..`), whose value is the literal's.
pub(crate) fn lambda_literal(node: &Node) -> Option<&Lambda> {
    match peel_parens(node).view() {
        NodeView::Lambda(l) => Some(l),
        NodeView::Sample(s) if is_seq_pc_sample(s) => {
            match peel_parens(&s.arg.node).view() {
                NodeView::Lambda(l) => Some(l),
                _ => None,
            }
        }
        _ => None,
    }
}
