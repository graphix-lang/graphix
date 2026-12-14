//! Compile-time analysis, run after `typecheck1` in both fusion modes,
//! over the reachable call graph: effect inference (a greatest fixpoint
//! from `Sync` down to `Async`), recursion/tail marking (SCCs,
//! `GXLambda::tail_loop`, `RecursionKind`), the definition assertions,
//! and the dependency summaries that plan seq steps and block runs. Also
//! the `#[parallel]` check and the arm-sleep rule. Both engines read the
//! facts; the structural tail-loop predicate is
//! `fusion::lowering::tail_loop_blocker`.

use crate::{
    AddrMap, AddrSet, ApplyView, BindId, CompileCtx, DefAssertion, DefAssertionKind,
    LambdaId, LambdaInstanceId, Node, NodeView, Refs, UnresolvedTraitCalls, Update,
    cost::{ForkSite, Siblings},
    dbgenv::{gxdbg_effect, gxdbg_seqplan},
    effects::{LambdaFacts, NoLoop, RecursionKind},
    env::{Env, TraitMethodRef},
    expr::{
        At, BinOp, CatchRole, Expr, ExprKind, LambdaBody, ModPath, ModuleKind, NOP,
        SeqKind, SeqTrigger, StructurePattern,
    },
    fusion::{self, lowering},
    node::{
        Runs,
        bind::Bind,
        callsite::{ArgKey, CallSite, lambda_literal},
        collection::{CollectionIntrinsic, Flavor, FoldQBase, MapQBase},
        fork_control::{ForkControl, ForkKind},
        lambda::{
            DefBody, DefKind, DefOrigin, GXLambda, LambdaDef, ParamCalls, SelfCall,
        },
        module::Module,
        op::compared_refs,
        select::Select,
        seq_machine::{SeqCapture, SeqMachine},
    },
    profile::{self, Phase},
    tracked::{SameValue, TrackedMap},
    typ::{Bound, FnType, TVar, Type, TypeDefId},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use netidx_core::{
    pack::{Pack, PackError, decode_varint, encode_varint, varint_len},
    path::Path,
};
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::OnceCell, collections::hash_map::Entry, ptr, sync::atomic::Ordering};

/// Direct reads and initializer purity of an unwritten binding (including
/// its static callees), kept on [`CompileCtx`] for transitive read closure
/// in `seq`/`seqq` planning and `#[pure]` verification.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct BindReads {
    all: bool,
    refs: bool,
    impure: bool,
    dyn_export: bool,
    ids: Box<[BindId]>,
}

impl SameValue for BindReads {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

impl BindReads {
    pub(crate) fn union(&self, other: &Self) -> Self {
        let mut merged: LPooled<Vec<BindId>> = LPooled::take();
        merged.extend_from_slice(&self.ids);
        merged.extend_from_slice(&other.ids);
        merged.sort_unstable();
        merged.dedup();
        Self {
            all: self.all || other.all,
            refs: self.refs || other.refs,
            impure: self.impure || other.impure,
            dyn_export: self.dyn_export || other.dyn_export,
            ids: merged.drain(..).collect(),
        }
    }
}

impl Pack for BindReads {
    fn encoded_len(&self) -> usize {
        1 + varint_len(self.ids.len() as u64)
            + self.ids.iter().map(|id| id.encoded_len()).sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let bits = self.all as u8
            | (self.refs as u8) << 1
            | (self.impure as u8) << 2
            | (self.dyn_export as u8) << 3;
        buf.put_u8(bits);
        encode_varint(self.ids.len() as u64, buf);
        for id in self.ids.iter() {
            id.encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let bits = u8::decode(buf)?;
        if bits > 15 {
            return Err(PackError::InvalidFormat);
        }
        let n = decode_varint(buf)? as usize;
        let mut ids = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            ids.push(BindId::decode(buf)?);
        }
        Ok(Self {
            all: bits & 1 != 0,
            refs: bits & 2 != 0,
            impure: bits & 4 != 0,
            dyn_export: bits & 8 != 0,
            ids: ids.into_boxed_slice(),
        })
    }
}

struct StaticEdge<'a> {
    caller: Option<LambdaInstanceId>,
    callee: LambdaInstanceId,
    site: &'a CallSite,
}

/// The instance a node belongs to; `None` outside every instance.
type Holder = Option<LambdaInstanceId>;

/// The instances reachable from an analysis root, the statically
/// resolved calls between them, and, per bind a resolved call names
/// its callee through, the instances it reached: the back-edge table
/// for a self-call that is not yet in `ctx.bind_to_lambda` (a
/// dynamically bound recursive callee). Also the seq machines met, and
/// the `seqq` captures by the id of their machine and the instance that
/// holds them (every instance of a definition shares the machine's id),
/// with the bind each is the value of.
struct StaticCallGraph<'a> {
    instances: LPooled<IntMap<LambdaInstanceId, &'a GXLambda>>,
    edges: LPooled<Vec<StaticEdge<'a>>>,
    /// Each instance a fused loop runs inline, by the holder of its
    /// collection's call: a collection callback's, and a collection's
    /// own where its slots call a recursion by its bare name
    /// (`recursion_names`), by the holder of its call or of a call that
    /// shares its instance.
    inline_holders: LPooled<IntMap<LambdaInstanceId, Holder>>,
    /// The binding a collection's call names the recursion its slots call
    /// by, for each collection whose callback is that bare name
    /// (`CallSite::recursion_callback`), by the collection's instance.
    recursion_names: LPooled<IntMap<LambdaInstanceId, BindId>>,
    self_binds: LPooled<IntMap<BindId, SmallVec<[LambdaInstanceId; 2]>>>,
    machines: LPooled<Vec<(&'a SeqMachine, Holder)>>,
    /// Statement lists of two or more statements (a block's, a module's)
    /// with their runs to plan and whether the block is a module.
    blocks: LPooled<Vec<(&'a [Node], &'a [usize], &'a Runs, bool)>>,
    /// Dynamic modules met, whose signature exports vary on reload and whose
    /// imports may be written by dynamic loads.
    dyn_modules: LPooled<Vec<&'a Module>>,
    /// Collection map/fold nodes met, for recording prototype element and
    /// accumulator reads.
    maps: LPooled<Vec<&'a MapQBase>>,
    folds: LPooled<Vec<&'a FoldQBase>>,
    /// The `#[parallel]` sites.
    parallels: LPooled<Vec<&'a ForkControl>>,
    /// Fork points other than blocks whose siblings nothing decided yet.
    forks: LPooled<Vec<(&'a Siblings, ForkKids<'a>)>>,
    captures: LPooled<
        AHashMap<(crate::expr::ExprId, Holder), SmallVec<[(BindId, &'a SeqCapture); 4]>>,
    >,
    /// `let` bindings met (excluding `SeqCapture` and bare `Lambda` literals),
    /// for recording unwritten bindings' initializer reads.
    binds: LPooled<Vec<&'a Bind>>,
    /// `select` nodes whose arms bind pattern variables.
    selects: LPooled<Vec<&'a Select>>,
    /// `catch` error binders, which receive runtime error events.
    catches: LPooled<Vec<BindId>>,
}

impl<'a> StaticCallGraph<'a> {
    fn new() -> Self {
        StaticCallGraph {
            instances: LPooled::take(),
            edges: LPooled::take(),
            inline_holders: LPooled::take(),
            recursion_names: LPooled::take(),
            self_binds: LPooled::take(),
            machines: LPooled::take(),
            blocks: LPooled::take(),
            dyn_modules: LPooled::take(),
            maps: LPooled::take(),
            folds: LPooled::take(),
            parallels: LPooled::take(),
            forks: LPooled::take(),
            captures: LPooled::take(),
            binds: LPooled::take(),
            selects: LPooled::take(),
            catches: LPooled::take(),
        }
    }

    fn add_self_bind(&mut self, bind: BindId, instance: LambdaInstanceId) {
        let ids = self.self_binds.entry(bind).or_default();
        if !ids.contains(&instance) {
            ids.push(instance)
        }
    }

    /// Whether a call from `caller` to `callee` is `callee`'s call of
    /// itself: `caller` is `callee`, or an instance a loop runs inline in
    /// `callee`'s body, through any nesting of such loops.
    fn calls_itself(&self, caller: LambdaInstanceId, callee: LambdaInstanceId) -> bool {
        let mut at = caller;
        for _ in 0..=self.inline_holders.len() {
            if at == callee {
                return true;
            }
            match self.inline_holders.get(&at) {
                Some(Some(holder)) => at = *holder,
                _ => return false,
            }
        }
        false
    }
}

/// Walk `root` (or `seed`'s body) and every resolved callee's instance
/// body once.
fn collect_static_graph<'a>(
    root: &'a Node,
    seed: Option<&'a GXLambda>,
) -> StaticCallGraph<'a> {
    let _profile = profile::phase(Phase::CallGraph);
    let mut graph = StaticCallGraph::new();
    let mut stack: LPooled<Vec<(&'a Node, Option<LambdaInstanceId>)>> = LPooled::take();
    match seed {
        Some(g) => {
            graph.instances.insert(g.instance_id(), g);
            stack.push((g.body(), Some(g.instance_id())));
        }
        None => stack.push((root, None)),
    }
    walk_static_graph(&mut graph, stack);
    graph
}

/// [`collect_static_graph`] from several roots.
fn collect_static_graph_of<'a>(
    roots: impl IntoIterator<Item = &'a Node>,
) -> StaticCallGraph<'a> {
    let mut graph = StaticCallGraph::new();
    walk_static_graph(&mut graph, roots.into_iter().map(|r| (r, None)).collect());
    graph
}

fn walk_static_graph<'a>(
    graph: &mut StaticCallGraph<'a>,
    mut stack: LPooled<Vec<(&'a Node, Option<LambdaInstanceId>)>>,
) {
    while let Some((node, caller)) = stack.pop() {
        fusion::for_each_node(node, &mut |n| {
            if let Some((siblings, kids)) = fork_point(n)
                && !siblings.decided()
            {
                graph.forks.push((siblings, kids))
            }
            let site = match n.view() {
                NodeView::CallSite(site) => site,
                NodeView::SeqMachine(m) => return graph.machines.push((m, caller)),
                NodeView::Block(b) if b.children.len() > 1 => {
                    return graph.blocks.push((
                        &b.children,
                        &b.catches,
                        &b.runs,
                        b.module,
                    ));
                }
                NodeView::Module(m) => {
                    if is_dynamic_module(m) {
                        graph.dyn_modules.push(m);
                    }
                    if m.nodes().len() > 1 {
                        graph.blocks.push((m.nodes(), m.catches(), m.runs(), true));
                    }
                    return;
                }
                NodeView::MapQ(m) => {
                    graph.maps.push(m);
                    return;
                }
                NodeView::FoldQ(f) => {
                    graph.folds.push(f);
                    return;
                }
                NodeView::ForkControl(f) if matches!(f.kind, ForkKind::Parallel(_)) => {
                    return graph.parallels.push(f);
                }
                NodeView::Bind(b) => {
                    match b.node.view() {
                        NodeView::SeqCapture(c) => {
                            if let Some(id) = b.pattern.single_bind_id() {
                                graph
                                    .captures
                                    .entry((c.machine, caller))
                                    .or_default()
                                    .push((id, c));
                            }
                        }
                        NodeView::Lambda(_) => (),
                        _ => graph.binds.push(b),
                    }
                    return;
                }
                NodeView::Select(sel) => {
                    let mut has_bind = false;
                    for (p, _) in sel.arms.iter() {
                        p.structure_predicate.ids(&mut |_| has_bind = true);
                        if has_bind {
                            graph.selects.push(sel);
                            break;
                        }
                    }
                    return;
                }
                NodeView::Catch(c) => {
                    graph.catches.push(c.bind_id);
                    return;
                }
                _ => return,
            };
            if let Some(target) = site.static_target() {
                graph.edges.push(StaticEdge { caller, callee: target.instance, site });
                // a call sharing a loop's instance runs that loop inline,
                // its slots calling the recursion it names bare
                if let Some(g) = graph.instances.get(&target.instance).copied()
                    && let Some((_, name)) = site.shared_loop_callback(g)
                {
                    graph.inline_holders.insert(target.instance, caller);
                    graph.recursion_names.insert(target.instance, name);
                }
            }
            let Some(ApplyView::Lambda(g)) = site.resolved_apply() else {
                return;
            };
            if let Some(callback) = g.inline_callback() {
                graph.inline_holders.insert(callback.instance_id(), caller);
            } else if let Some((_, name)) = site.recursion_callback() {
                graph.inline_holders.insert(g.instance_id(), caller);
                graph.recursion_names.insert(g.instance_id(), name);
            }
            let instance = g.instance_id();
            // a self-call binds an instance per activation; any other call
            // with no static target is opaque
            if site.static_target().is_some()
                && let NodeView::Ref(r) = site.fnode().view()
            {
                graph.add_self_bind(r.id, instance);
            }
            if let Entry::Vacant(e) = graph.instances.entry(instance) {
                e.insert(g);
                stack.push((g.body(), Some(instance)));
            }
        });
    }
}

#[derive(Clone, Copy, Default)]
struct Component {
    start: usize,
    size: usize,
    cyclic: bool,
}

/// The strongly connected components of a call graph, callers before
/// callees; component ids are dense.
struct Components {
    of: LPooled<IntMap<LambdaInstanceId, usize>>,
    components: LPooled<Vec<Component>>,
    /// Each component's instances, contiguous.
    members: LPooled<Vec<LambdaInstanceId>>,
}

impl Components {
    fn get(&self, id: &LambdaInstanceId) -> Option<(usize, Component)> {
        self.of.get(id).map(|c| (*c, self.components[*c]))
    }

    fn members(&self, c: &Component) -> &[LambdaInstanceId] {
        &self.members[c.start..c.start + c.size]
    }
}

fn strongly_connected(graph: &StaticCallGraph<'_>) -> Components {
    let mut forward: LPooled<IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>> =
        LPooled::take();
    for id in graph.instances.keys().copied() {
        forward.entry(id).or_default();
    }
    for edge in graph.edges.iter() {
        let Some(caller) = edge.caller else { continue };
        if graph.instances.contains_key(&caller)
            && graph.instances.contains_key(&edge.callee)
        {
            forward.entry(caller).or_default().push(edge.callee);
        }
    }
    components(&forward)
}

/// The strongly connected components of `forward`, whose keys are every
/// node and whose lists name only keys.
fn components(
    forward: &IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>,
) -> Components {
    let mut reverse: LPooled<IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>> =
        LPooled::take();
    for (caller, callees) in forward.iter() {
        reverse.entry(*caller).or_default();
        for callee in callees.iter() {
            reverse.entry(*callee).or_default().push(*caller);
        }
    }
    let mut visited: LPooled<IntSet<LambdaInstanceId>> = LPooled::take();
    let mut order: LPooled<Vec<LambdaInstanceId>> = LPooled::take();
    let mut stack: LPooled<Vec<(LambdaInstanceId, bool)>> = LPooled::take();
    for root in forward.keys().copied() {
        if visited.contains(&root) {
            continue;
        }
        stack.push((root, false));
        while let Some((id, finish)) = stack.pop() {
            if finish {
                order.push(id);
            } else if visited.insert(id) {
                stack.push((id, true));
                if let Some(next) = forward.get(&id) {
                    stack.extend(next.iter().copied().map(|id| (id, false)));
                }
            }
        }
    }
    let mut res = Components {
        of: LPooled::take(),
        components: LPooled::take(),
        members: LPooled::take(),
    };
    let mut walk: LPooled<Vec<LambdaInstanceId>> = LPooled::take();
    while let Some(root) = order.pop() {
        if res.of.contains_key(&root) {
            continue;
        }
        let component = res.components.len();
        let start = res.members.len();
        walk.push(root);
        while let Some(id) = walk.pop() {
            // An already-claimed node belongs to its own SCC.
            if res.of.contains_key(&id) {
                continue;
            }
            res.of.insert(id, component);
            res.members.push(id);
            if let Some(next) = reverse.get(&id) {
                walk.extend(next.iter().copied());
            }
        }
        let size = res.members.len() - start;
        res.components.push(Component { start, size, cyclic: size > 1 });
    }
    for (caller, callees) in forward.iter() {
        if callees.contains(caller) {
            res.components[res.of[caller]].cyclic = true;
        }
    }
    res
}

/// The `#[tail_recursive]` assertions whose definitions an analysis
/// reached: each holds once every instance of its definition the program
/// runs is a loop in a fused kernel ([`check_tail_loops`]).
#[derive(Default)]
pub struct TailLoops {
    due: LPooled<Vec<DefAssertion>>,
    /// The first call the analysis bound to an instance of a `due`
    /// definition whose recursion is no loop, by its assertion's index.
    unlooped: Option<(usize, Expr)>,
}

impl TailLoops {
    /// Whether an assertion a bind reached still checks the loops its
    /// instances build: one that reported a failure is said once.
    pub(crate) fn checking(&self) -> bool {
        self.due.iter().any(|a| !a.said)
    }

    /// The assertion over the definition `g` instantiates.
    fn of(&self, g: &GXLambda) -> Option<&DefAssertion> {
        self.due.iter().find(|a| a.id == g.id())
    }

    /// Owe `a` the loops of the instances of its definition `graph` reached.
    fn owe(&mut self, a: &DefAssertion, graph: &StaticCallGraph<'_>) {
        if self.unlooped.is_none() {
            let unlooped = |e: &&StaticEdge<'_>| {
                e.caller != Some(e.callee)
                    && graph
                        .instances
                        .get(&e.callee)
                        .is_some_and(|g| g.id() == a.id && !g.tail_loop())
            };
            self.unlooped = graph
                .edges
                .iter()
                .find(unlooped)
                .map(|e| (self.due.len(), e.site.spec().clone()));
        }
        self.due.push(a.clone())
    }

    /// The first instance of a `due` definition that runs no loop once
    /// `root` is fused: its assertion, the call to name and why.
    fn unbuilt<'a>(
        &'a self,
        root: &'a Node,
    ) -> Option<(&'a DefAssertion, Option<&'a Expr>, NoLoopAt)> {
        match &self.unlooped {
            Some((i, call)) => Some((&self.due[*i], written(call), NoLoopAt::NotALoop)),
            None => walked_call(root, self).map(|(a, call)| (a, call, NoLoopAt::Unfused)),
        }
    }

    /// Report what `found` names as the program runs, once a definition:
    /// its assertion stays for the instances later compiles build.
    fn report(ctx: &CompileCtx, found: (&DefAssertion, Option<&Expr>, NoLoopAt)) {
        let (a, call, why) = found;
        let mut pending = ctx.def_assertions.lock();
        let Some(key) =
            pending.find_key(|p| p.id == a.id && p.kind == DefAssertionKind::TailLoop)
        else {
            return;
        };
        let Some(p) = pending.get(&key) else { return };
        if !p.said {
            if let Some(p) = pending.get_mut(&key) {
                p.said = true;
            }
            drop(pending);
            let e = anyhow!("{}", why.message(call)).at(&a.spec);
            crate::node::error::report_failure!(&format_compact!("{e:#}"));
        }
    }
}

/// Why an instance of a `#[tail_recursive]` definition runs no loop.
#[derive(Clone, Copy)]
enum NoLoopAt {
    /// Its call is left in the node-walk.
    Unfused,
    /// Its recursion is not a loop, fused or not.
    NotALoop,
}

impl NoLoopAt {
    fn message(self, call: Option<&Expr>) -> CompactString {
        let why = match self {
            Self::Unfused => {
                "it did not fuse, and only a fused kernel runs a tail recursion as a \
                 loop (GXDBG_NATIVE_ALL=1 lists the fusion failures)"
            }
            Self::NotALoop => {
                "the recursion of its instance is not a stateless tail recursion over \
                 formals a loop can rebind"
            }
        };
        match call {
            Some(call) => format_compact!(
                "#[tail_recursive]: no loop is built for the call {}: {why}",
                site(call)
            ),
            None => format_compact!(
                "#[tail_recursive]: no loop is built for a call a collection or a \
                 builtin makes through a function value: {why}"
            ),
        }
    }
}

/// Run the analysis over the whole compiled program. Results land via
/// interior mutability on the nodes reached.
pub fn analyze(root: &Node, ctx: &CompileCtx) -> Result<TailLoops> {
    let _profile = profile::phase(Phase::Analysis);
    let graph = collect_static_graph(root, None);
    let bind_purity = record_bind_reads(&graph, ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&bind_purity, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    for f in graph.parallels.iter() {
        check_parallel(&f.spec, &f.n, ctx)?
    }
    // An assertion whose definition is not yet reached stays pending
    // for a later compile or a runtime bind.
    let mut due = TailLoops::default();
    check_def_assertions(&graph, &facts, ctx, &mut due, false)?;
    Ok(due)
}

/// Refuse a `#[tail_recursive]` an instance of whose definition `root`
/// runs without a loop: its recursion is none, or its call is left in the
/// node-walk once `root` is fused, and only a fused kernel runs a tail
/// recursion as a loop.
pub fn check_tail_loops(due: TailLoops, root: &Node) -> Result<()> {
    match due.unbuilt(root) {
        None => Ok(()),
        Some((a, call, why)) => Err(anyhow!("{}", why.message(call)).at(&a.spec)),
    }
}

/// [`check_tail_loops`] for `g`, bound at run time at the call `call`,
/// which dispatches it in the node-walk. The program already runs, so a
/// failure is reported as an unhandled error is, once.
pub(crate) fn check_bound_tail_loops(
    due: TailLoops,
    call: &Expr,
    g: &GXLambda,
    ctx: &CompileCtx,
) {
    check_bound_tail_loops_in(due, call, g, std::iter::empty(), ctx)
}

pub(crate) fn check_bound_tail_loops_in<'a>(
    due: TailLoops,
    call: &Expr,
    g: &GXLambda,
    extra: impl IntoIterator<Item = &'a Node>,
    ctx: &CompileCtx,
) {
    if !due.checking() {
        return;
    }
    let found = match due.of(g) {
        // the loop itself, the call dispatching it: one kernel, its body,
        // runs it as a loop, else each level is a call of its own
        Some(a) => {
            let looped = loops_in_its_kernel(g) && walked_call(g.body(), &due).is_none();
            (!looped).then(|| (a, written(call), NoLoopAt::Unfused))
        }
        None => due
            .unbuilt(g.body())
            .or_else(|| extra.into_iter().find_map(|n| due.unbuilt(n))),
    };
    if let Some(found) = found {
        TailLoops::report(ctx, found)
    }
}

/// Whether `g`'s body is one kernel that runs its tail recursion as a
/// loop: a call dispatching `g` is no level of the recursion.
fn loops_in_its_kernel(g: &GXLambda) -> bool {
    g.tail_loop() && matches!(g.body().view(), NodeView::FusedKernel(_))
}

/// `call` when the program wrote it, not a builtin or a collection: a
/// call one builds calls the compiler's placeholder, or is written nowhere.
fn written(call: &Expr) -> Option<&Expr> {
    let built = call.pos.line == 0
        || matches!(&call.kind, ExprKind::Apply(a) if *a.function == **NOP);
    (!built).then_some(call)
}

/// The first call `root` leaves in the node-walk, through the bodies of
/// the callees it binds and the feeders of its kernels, to an instance of
/// a definition `due` asserts: that assertion and the call to name, a
/// collection's own call for the calls of its callback it makes.
fn walked_call<'a>(
    root: &'a Node,
    due: &'a TailLoops,
) -> Option<(&'a DefAssertion, Option<&'a Expr>)> {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    // a body, and the call that names the calls it makes if a collection's
    let mut bodies: LPooled<Vec<(&'a Node, Option<&'a Expr>)>> = LPooled::take();
    bodies.push((root, None));
    let mut found = None;
    while found.is_none()
        && let Some((body, by)) = bodies.pop()
    {
        if !seen.insert(body as *const Node as usize) {
            continue;
        }
        let mut callees: LPooled<Vec<(&'a Node, Option<&'a Expr>)>> = LPooled::take();
        fusion::for_each_emitted_node(body, &mut |n| match n.view() {
            NodeView::CallSite(cs) => {
                let Some(ApplyView::Lambda(g)) = cs.resolved_apply() else { return };
                let call = by.or_else(|| written(cs.spec()));
                if found.is_none() && !loops_in_its_kernel(g) {
                    found = due.of(g).map(|a| (a, call));
                }
                let by = match g.body().view() {
                    NodeView::MapQ(_) | NodeView::FoldQ(_) => call,
                    _ => None,
                };
                callees.push((g.body(), by));
            }
            _ => (),
        });
        bodies.extend(callees.drain(..));
    }
    found
}

/// [`analyze`] for a callee bound at runtime (`CallSite::bind`), whose
/// body compiled after the program-wide pass, seeded with the outer
/// `(callee, self_bind)` pair. A definition assertion first reached
/// here is checked here; the program already runs, so a failure is
/// reported as an unhandled error is. The passed `#[tail_recursive]`s
/// are for [`check_bound_tail_loops`].
pub(crate) fn analyze_bound_callee(
    g: &GXLambda,
    self_bind: Option<BindId>,
    ctx: &CompileCtx,
) -> TailLoops {
    let _profile = profile::phase(Phase::Analysis);
    let mut graph = collect_static_graph(g.body(), Some(g));
    if let Some(sb) = self_bind
        && !ctx.rebinds(sb)
    {
        graph.add_self_bind(sb, g.instance_id());
    }
    let bind_purity = record_bind_reads(&graph, ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&bind_purity, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    let parallels =
        graph.parallels.iter().try_for_each(|f| check_parallel(&f.spec, &f.n, ctx));
    let mut due = TailLoops::default();
    if let Err(e) =
        parallels.and_then(|()| check_def_assertions(&graph, &facts, ctx, &mut due, true))
    {
        crate::node::error::report_failure!(&format_compact!("{e:#}"));
    }
    due
}

/// Check every pending assertion whose definition this analysis
/// reached, retiring a passed `#[async]`, which no later instance undoes.
/// A passed `#[tail_recursive]` is `due`, and stays as the loops the
/// instances later analyses reach owe (`TailLoop`), its definition's check
/// not run again. A failed assertion stays pending so later inputs and
/// dynamic module loads keep refusing it; at a run-time bind (`runtime_bind`),
/// each failure is reported once. Stops at the first failure.
fn check_def_assertions(
    graph: &StaticCallGraph<'_>,
    facts: &InstanceFacts,
    ctx: &CompileCtx,
    due: &mut TailLoops,
    runtime_bind: bool,
) -> Result<()> {
    let mut pending = ctx.def_assertions.lock();
    if pending.is_empty() {
        return Ok(());
    }
    let covered: LPooled<IntSet<LambdaId>> =
        graph.instances.values().map(|g| g.id()).collect();
    let keys = pending.keys_sorted();
    for key in keys.iter() {
        let Some(a) = pending.get(key) else { continue };
        let is_covered = covered.contains(&a.id);
        let Some(d) = lambda_def(ctx, a.id)
            .filter(|_| is_covered || a.kind == DefAssertionKind::Pure)
        else {
            continue;
        };
        let d_facts = graph
            .instances
            .iter()
            .filter(|(_, g)| g.id() == d.id)
            .fold(def_facts(d), |acc, (iid, _)| acc.join(facts[iid]));
        if let Some(msg) =
            assertion_failure(a.kind, d, is_covered.then_some(d_facts), ctx)
        {
            let spec = a.spec.clone();
            if runtime_bind {
                if a.said {
                    continue;
                }
                if let Some(p) = pending.get_mut(key) {
                    p.said = true;
                }
            }
            return Err(anyhow!("{msg}").at(&spec));
        }
        if !is_covered {
            continue;
        }
        if a.kind == DefAssertionKind::Pure && !a.said && d_facts.io {
            let (spec, flags) = (a.spec.clone(), a.flags);
            if let Some(p) = pending.get_mut(key) {
                p.said = true;
            }
            let (pos, end) = (spec.pos, spec.end.0);
            ctx.env.warn(
                flags,
                &spec,
                pos,
                end,
                "#[pure]: this function prints with `dbg`, and it may run more often \
                 than the program reads its result (a comparison, a sort, a map \
                 lookup, a kernel recomputing), as many times as each engine needs",
            )?;
        }
        let Some(kind) = pending.get(key).map(|a| a.kind) else { continue };
        // an instance a later analysis reaches can still make the
        // function async, or build no loop
        match kind {
            DefAssertionKind::Sync | DefAssertionKind::Pure => (),
            DefAssertionKind::TailRecursive => {
                let p = pending.get_mut(key).unwrap();
                p.kind = DefAssertionKind::TailLoop;
                due.owe(p, graph);
            }
            DefAssertionKind::TailLoop => {
                due.owe(pending.get(key).unwrap(), graph);
            }
            DefAssertionKind::Async => {
                pending.remove(key);
            }
        }
    }
    Ok(())
}

/// The heads of the refusals only a build makes: a definition
/// assertion (`assertion_failure`), `#[parallel]` (`check_parallel`) or
/// `#[native]`, which `--check` (`CFlag::CheckOnly`) leaves unverified.
const BUILD_ONLY_REFUSALS: [&str; 6] = [
    "#[parallel] has nothing to run in parallel",
    "#[sync]:",
    "#[async]:",
    "#[pure]:",
    "#[tail_recursive]:",
    "#[native] expression did not fully fuse",
];

/// Whether `msg`, a compile error's text with its context chain, holds a
/// refusal only a build makes.
pub fn build_only_refusal(msg: &str) -> bool {
    BUILD_ONLY_REFUSALS.iter().any(|h| msg.contains(h))
}

// XCR gemini for gemini: [bug/high] `var_varies` only treats `ctx.var_written`
// (`connect_targets`) and bindings marked `impure`/`refs` in `ctx.bind_reads` as
// time-varying; dynamic module `sig` value exports (`Module::sig_binds`) are neither,
// even though reloads update them at run time. As a result, `#[pure]` accepts functions
// and core-trait `Eq`/`Ord`/`Display`/`Cast` methods that read a dynamic module `val`
// directly or through a derived `let`, causing `interp != jit` divergence when a fused
// comparison re-runs on an unrelated fire and silent map corruption if an `Ord` impl
// flips order on reload. Mark every dynamic module's `sig_binds` as `impure = true` in
// `CompileCtx::bind_reads` (in `Module::compile_dynamic` or `record_bind_reads`) so
// `var_varies` and session images track them transitively. probe:
// design/review-2026-12-12/repro/x-rerun-1-pure-dynmod-val-divergence.gx (x-rerun-1-03)
// 2026-12-13 gemini: Marked dynamic module sig_binds as impure+dyn_export in bind_reads
// (including codec bit 3) so var_varies and #[pure] treat reloads as time-varying;
// pinned in lang::cr_w2c::x_rerun_1_03_pure_refuses_dynmod_val_export.
fn var_varies(
    id: BindId,
    bind_reads: &TrackedMap<BindId, BindReads>,
    ctx: &CompileCtx,
) -> bool {
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = LPooled::take();
    stack.push(id);
    while let Some(cur) = stack.pop() {
        if !seen.insert(cur) {
            continue;
        }
        if ctx.var_written(cur) {
            return true;
        }
        for alias in ctx.static_callees.variable(cur) {
            if alias != cur && !seen.contains(&alias) {
                stack.push(alias);
            }
        }
        let Some(deps) = bind_reads.get(&cur) else {
            continue;
        };
        if deps.refs || deps.impure {
            return true;
        }
        for &dep in deps.ids.iter() {
            if !seen.contains(&dep) {
                stack.push(dep);
            }
        }
    }
    false
}

fn captures_varying(d: &LambdaDef, ctx: &CompileCtx) -> bool {
    let bind_reads = ctx.bind_reads.lock();
    let mut varying = false;
    d.captured_ids(&mut |id| varying |= var_varies(id, &bind_reads, ctx));
    varying
}

pub(crate) fn assertion_failure(
    kind: DefAssertionKind,
    d: &LambdaDef,
    facts: Option<LambdaFacts>,
    ctx: &CompileCtx,
) -> Option<CompactString> {
    let d_facts =
        facts.unwrap_or_else(|| def_facts(d).join(unresolved_trait_facts(d, ctx)));
    let effect = d_facts.effect;
    let said = |s: &str| Some(CompactString::from(s));
    match kind {
        DefAssertionKind::Pure => {
            (!d_facts.is_pure_function() || captures_varying(d, ctx)).then(|| {
                CompactString::from(
                    "#[pure]: this function is not a pure function of its arguments — \
                     its body holds state (a stateful builtin such as `count`, a `<-` to \
                     one of its own bindings), acts on the world (an Io builtin such as \
                     `println`; `dbg` is allowed), raises to a handler, writes a binding \
                     it does not own, reads a written binding (directly, through a \
                     derived binding, or through a reference), is async, or reaches such \
                     a callee",
                )
            })
        }
        DefAssertionKind::Sync => effect.is_async().then(|| {
            CompactString::from(
                "#[sync]: this function is async — its body reaches an async builtin \
                 or an async callee",
            )
        }),
        DefAssertionKind::Async => effect.is_sync().then(|| {
            CompactString::from(
                "#[async]: this function is sync — nothing in its body defers an \
                 output to a later cycle",
            )
        }),
        DefAssertionKind::TailLoop => None,
        DefAssertionKind::TailRecursive => match *d.recursion.lock() {
            RecursionKind::TailRecursive => None,
            RecursionKind::TailCalls if !d_facts.is_pure() => said(
                "#[tail_recursive]: this function's body is stateful or async (a \
                 stateful builtin such as `count`, a `<-` to one of its own \
                 bindings, an async operation, or such a callee) — every \
                 iteration then keeps its own activation and the loop is not \
                 constant-space",
            ),
            RecursionKind::TailCalls => Some(no_loop_message(d.no_loop.lock().as_ref())),
            RecursionKind::Recursive => said(
                "#[tail_recursive]: this function recurses through a non-tail \
                 self-call or mutual recursion — every recursive call must be in \
                 tail position",
            ),
            RecursionKind::NotRecursive => {
                said("#[tail_recursive]: this function is not recursive")
            }
        },
    }
}

/// `e` and where it is written, for a message.
fn site(e: &Expr) -> CompactString {
    format_compact!("`{e}` (line {}, column {})", e.pos.line, e.pos.column)
}

/// Why every recursive call is in tail position and still no loop is built.
fn no_loop_message(why: Option<&NoLoop>) -> CompactString {
    const HEAD: &str = "#[tail_recursive]: every recursive call is in tail position, but \
                        no loop is built";
    match why {
        Some(NoLoop::Formals) => format_compact!(
            "{HEAD}: a variadic or opaque formal, or one of a type a fused \
             kernel cannot carry, is one the loop cannot rebind"
        ),
        Some(NoLoop::Memory) | None => format_compact!(
            "{HEAD}: the body holds per-call memory (a collection operation, a \
             non-tail self-call, a cycle through another function, or a callee \
             holding one), which every call keeps in its own activation"
        ),
    }
}

/// The facts inferred for the instances of this analysis, by instance.
type InstanceFacts = LPooled<IntMap<LambdaInstanceId, LambdaFacts>>;

/// One instance body reduced to what its facts depend on: the join of
/// everything already known, and the instances of this analysis whose
/// facts it reads.
struct BodyFacts {
    lambda: LambdaId,
    known: LambdaFacts,
    callees: SmallVec<[LambdaInstanceId; 4]>,
}

/// Greatest-fixpoint effect inference over every reachable instance.
/// An instance starts `Sync` and monotonically degrades to `Async`
/// until stable; a definition's stored facts are the join over its
/// instances and never improve (an instance analyzed later is one more
/// instance, not a better view of the definition).
fn infer_effects(graph: &StaticCallGraph<'_>, ctx: &CompileCtx) -> InstanceFacts {
    let _profile = profile::phase(Phase::Effects);
    let mut bodies: LPooled<IntMap<LambdaInstanceId, BodyFacts>> = LPooled::take();
    let mut callers: LPooled<IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>> =
        LPooled::take();
    {
        let bind_reads = ctx.bind_reads.lock();
        for (iid, g) in graph.instances.iter() {
            let b = body_facts(g, graph, ctx, &bind_reads);
            for callee in b.callees.iter() {
                callers.entry(*callee).or_default().push(*iid);
            }
            bodies.insert(*iid, b);
        }
    }
    let mut eff: InstanceFacts =
        bodies.keys().map(|id| (*id, LambdaFacts::PURE)).collect();
    let mut work: LPooled<Vec<LambdaInstanceId>> = bodies.keys().copied().collect();
    while let Some(iid) = work.pop() {
        let _profile = profile::phase(Phase::EffectRound);
        let b = &bodies[&iid];
        let e = b.callees.iter().fold(b.known, |acc, c| acc.join(eff[c]));
        if eff[&iid] != e {
            eff.insert(iid, e);
            if let Some(callers) = callers.get(&iid) {
                work.extend(callers.iter().copied());
            }
        }
    }
    for (iid, b) in bodies.iter() {
        if let Some(d) = lambda_def(ctx, b.lambda)
            && !d.is_collection()
            && !d.calls_param()
        {
            d.join_facts(eff[iid]);
        }
    }
    eff
}

fn def_facts(d: &LambdaDef) -> LambdaFacts {
    *d.facts.lock()
}

/// Reduce one instance body (nested lambda bodies excluded) to its
/// [`BodyFacts`]. A `<-` counts as state only when its target is one
/// of the body's own bindings.
fn body_facts(
    g: &GXLambda,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
) -> BodyFacts {
    let mut callees = SmallVec::new();
    let known = walk_body(g, ctx, bind_reads, &mut |cs| {
        let unresolved = Unresolved::ASYNC;
        callee_facts(cs, Some(graph), ctx, &unresolved, &mut |iid| callees.push(iid))
    });
    BodyFacts { lambda: g.id(), known, callees }
}

/// The facts a definition's check gives its body before any instance is
/// analyzed: what it knows. A call through one of the definition's own
/// function parameters, or a builtin handed one, contributes nothing,
/// since the caller's argument joins at the call, nor does a call not
/// resolved yet (a `let rec`'s own), which an instance's analysis judges.
pub(crate) fn def_body_facts(
    g: &GXLambda,
    ctx: &CompileCtx,
) -> (LambdaFacts, ParamCalls) {
    let mut params: LPooled<IntSet<BindId>> = LPooled::take();
    for p in g.args().iter() {
        p.ids(&mut |id| {
            params.insert(id);
        });
    }
    let own = |id: BindId| params.contains(&id);
    // a call through one of the definition's own parameters is the
    // caller's to judge, and a recursive call (to a definition whose check
    // is open) an instance's analysis judges; any other call it cannot
    // resolve may be async
    let recursive = |cs: &CallSite| {
        cs.fnode().typ().with_deref(|t| match t {
            Some(Type::Fn(ft)) => {
                ft.lambda_ids.own().is_some_and(|id| ctx.rec_defs.contains(&id))
            }
            _ => false,
        })
    };
    let open_param =
        |id: BindId| params.contains(&id) || ctx.def_gate_params.contains_key(&id);
    let unresolved = Unresolved { params: &open_param, facts: LambdaFacts::ASYNC };
    let mut calls = ParamCalls::default();
    let param = |id: BindId, calls: &mut ParamCalls| {
        if own(id) {
            calls.own = true;
            true
        } else if ctx.def_gate_params.contains_key(&id) {
            if !calls.captured.contains(&id) {
                calls.captured.push(id)
            }
            true
        } else {
            false
        }
    };
    let mut unresolved_traits: SmallVec<[(TraitMethodRef, Option<Type>); 2]> =
        SmallVec::new();
    let bind_reads = ctx.bind_reads.lock();
    let facts = walk_body(g, ctx, &bind_reads, &mut |cs| match cs.fnode().view() {
        NodeView::Ref(r) if param(r.id, &mut calls) => LambdaFacts::PURE,
        // a trait method resolves by its receiver at typecheck1

        // XCR gemini for gemini: [bug/high] `def_body_facts` unconditionally returns
        // `LambdaFacts::PURE` for calls to trait methods, assuming instance-level
        // `infer_effects` will later re-infer the resolved call. Two paths trust
        // `def_facts` directly without instantiating the lambda in `infer_effects`:
        // `callback_facts` for callbacks passed to Rust builtins (so `#[sync]` accepts
        // `core::filter(x, cb)` when `cb` calls an async trait method), and
        // `check_method_assertions`/`check_def_assertions` for uncalled non-core trait
        // impls requiring `#[pure]` or `#[sync]` (since `Impl::build_prototypes` only
        // builds prototypes for `CoreTrait`s, contradicting the rule that trait
        // `#[pure]`/`#[sync]` holds on uncalled impls). Track unresolved trait calls on
        // `LambdaDef` (or resolve monomorphic trait calls in
        // `def_body_facts`/`callback_facts` instead of assuming `PURE`) and extend
        // `Impl::build_prototypes` to cover all trait impl methods carrying `#[pure]`
        // or `#[sync]` assertions. probe:
        // design/review-2026-12-12/repro/c-analysis-def-body-facts-trait-pure.gx
        // (c-analysis-07)
        // 2026-12-13 gemini: Tracked unresolved trait calls per LambdaDef (with image
        // registration codec), checked them in def_body_facts/callback_facts/of_def,
        // and extended Impl::build_prototypes to non-core trait methods with
        // #[pure]/#[sync] (skipping fn-param methods so callback effects stay
        // parametric); pinned in lang::cr_w2c::c_analysis_07_*.
        NodeView::Ref(r) if ctx.env.trait_methods.contains_key(&r.id) => {
            if let Some(&tm) = ctx.env.trait_methods.get(&r.id) {
                let entry = (tm, trait_call_receiver_type(cs, tm, &ctx.env));
                if !unresolved_traits.contains(&entry) {
                    unresolved_traits.push(entry);
                }
            }
            LambdaFacts::PURE
        }
        _ if recursive(cs) => LambdaFacts::PURE,
        _ => {
            let callee = callee_def(cs, ctx).filter(|d| d.id != g.id());
            let mut callee_calls_own = false;
            if let Some(d) = callee
                && !d.is_builtin()
            {
                if let Some(ut) = ctx.unresolved_trait_calls.lock().get(&d.id) {
                    for entry in ut.0.iter() {
                        if !unresolved_traits.contains(entry) {
                            unresolved_traits.push(entry.clone());
                        }
                    }
                }
                let dc = d.param_calls.lock();
                callee_calls_own = dc.own || d.is_collection();
                for &id in dc.captured.iter() {
                    param(id, &mut calls);
                }
            }
            let builtin = calls_builtin(cs, ctx);
            let formal_ft =
                callee.filter(|d| d.is_builtin() || d.is_collection()).map(|d| &d.typ);
            if builtin || callee_calls_own {
                for (key, arg) in cs.args.iter() {
                    let Some(a) = arg.node.as_ref() else { continue };
                    let is_cb = match formal_ft {
                        Some(ft) => formal_type_of_key(ft, key)
                            .is_none_or(|ftyp| is_callback_formal(ft, ftyp, &ctx.env)),
                        None => may_be_function(a.typ(), &ctx.env),
                    };
                    if !is_cb {
                        continue;
                    }
                    if let NodeView::Ref(r) = a.view() {
                        param(r.id, &mut calls);
                    }
                    if let Some(cb) = handed_def(a, ctx)
                        && cb.id != g.id()
                    {
                        for &id in cb.param_calls.lock().captured.iter() {
                            param(id, &mut calls);
                        }
                        if let Some(ut) = ctx.unresolved_trait_calls.lock().get(&cb.id) {
                            for entry in ut.0.iter() {
                                if !unresolved_traits.contains(entry) {
                                    unresolved_traits.push(entry.clone());
                                }
                            }
                        }
                    }
                }
            }
            callee_facts(cs, None, ctx, &unresolved, &mut |_| ())
        }
    });
    if !unresolved_traits.is_empty() {
        ctx.unresolved_trait_calls
            .lock()
            .insert(g.id(), UnresolvedTraitCalls(unresolved_traits));
    }
    (facts, calls)
}

/// Each call a body makes, nested lambda bodies excluded.
pub(crate) fn for_each_call(g: &GXLambda, f: &mut dyn FnMut(&CallSite)) {
    fusion::for_each_node(g.body(), &mut |n| {
        if let NodeView::CallSite(cs) = n.view() {
            f(cs);
        }
    });
}

/// One body's facts, nested lambda bodies excluded, a call's from
/// `call`. A `<-` counts as state only when its target is one of the
/// body's own bindings.
fn walk_body(
    g: &GXLambda,
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
    call: &mut dyn FnMut(&CallSite) -> LambdaFacts,
) -> LambdaFacts {
    let body = g.body();
    let local: OnceCell<LPooled<IntSet<BindId>>> = OnceCell::new();
    let is_local = |id: BindId| {
        local
            .get_or_init(|| {
                let _profile = profile::phase(Phase::EffectRefs);
                let mut refs = Refs::without_callees();
                body.refs(&mut refs);
                let mut local: LPooled<IntSet<BindId>> = LPooled::take();
                for p in g.args().iter() {
                    p.ids(&mut |id| {
                        local.insert(id);
                    });
                }
                refs.with_bound(|id| {
                    local.insert(id);
                });
                local
            })
            .contains(&id)
    };
    let mut known = LambdaFacts::PURE;
    fusion::for_each_node(body, &mut |n| {
        let e = node_facts(n, ctx, OwnTargets::Bound(&is_local), Some(bind_reads), call);
        if gxdbg_effect() {
            if e.effect.is_async() {
                eprintln!("EFFECT-ASYNC-NODE node={}", n.spec());
            }
            if !e.stateless {
                eprintln!("EFFECT-STATEFUL-NODE node={}", n.spec());
            }
        }
        known = known.join(e);
    });
    known
}

/// A dynamic module runs code its source delivers at run time, whose
/// effects nothing here can see.
pub(crate) fn is_dynamic_module(m: &Module) -> bool {
    matches!(&m.spec().kind, ExprKind::Module { value, .. }
        if matches!(&**value, ModuleKind::Dynamic { .. }))
}

/// Which `<-` targets count as state of the code being classified.
#[derive(Clone, Copy)]
enum OwnTargets<'a> {
    /// A lambda body's own bindings.
    Bound(&'a dyn Fn(BindId) -> bool),
    /// Every target: a select arm's writes are its own state.
    All,
}

/// The intrinsic facts of a single node; a call's come from `call`. A
/// variable write is not async: the write happens this cycle and the
/// cross-cycle boundary is the read. Exhaustive on purpose: a new node
/// variant must decide.
fn node_facts(
    n: &Node,
    ctx: &CompileCtx,
    own: OwnTargets,
    bind_reads: Option<&TrackedMap<BindId, BindReads>>,
    call: &mut dyn FnMut(&CallSite) -> LambdaFacts,
) -> LambdaFacts {
    match n.view() {
        NodeView::CallSite(cs) => call(cs),
        NodeView::Sample(_)
        | NodeView::Catch(_)
        | NodeView::SeqGuard(_)
        | NodeView::SeqAbort(_)
        | NodeView::SeqMachine(_)
        | NodeView::SeqCapture(_)
        | NodeView::Any(_)
        | NodeView::FusedKernel(_) => LambdaFacts::ASYNC,
        NodeView::Connect(c) => match own {
            OwnTargets::Bound(local) if !local(c.id) => LambdaFacts::EVENT,
            OwnTargets::Bound(_) | OwnTargets::All => LambdaFacts::STATEFUL,
        },
        NodeView::ConnectDeref(_) => match own {
            OwnTargets::Bound(_) => LambdaFacts::STATEFUL.join(LambdaFacts::EVENT),
            OwnTargets::All => LambdaFacts::STATEFUL,
        },
        // a body's raise goes to its caller's handler, which only a call knows
        NodeView::Qop(q) => match own {
            _ if !q.raises() => LambdaFacts::PURE,
            OwnTargets::Bound(_) => LambdaFacts::EVENT,
            OwnTargets::All if q.handler().is_some() => LambdaFacts::EVENT,
            OwnTargets::All => LambdaFacts::PURE,
        },
        NodeView::Module(m) if is_dynamic_module(m) => LambdaFacts::ASYNC,
        NodeView::Ref(r) => match own {
            OwnTargets::Bound(local)
                if !local(r.id)
                    && match bind_reads {
                        Some(br) => var_varies(r.id, br, ctx),
                        None => ctx.var_written(r.id),
                    } =>
            {
                LambdaFacts::READS_WRITTEN
            }
            OwnTargets::Bound(_) | OwnTargets::All => LambdaFacts::PURE,
        },
        NodeView::Deref(_) => LambdaFacts::READS_WRITTEN,
        // XCR gemini for gemini: [bug/high] `node_facts` marks `Eq` and `Ne` over
        // reference-bearing types as `LambdaFacts::READS_WRITTEN` so `#[pure]` rejects
        // comparing mutable moving reference places, but neither `node_facts` nor
        // `callee_own_facts` checks builtins with `builtin_eq_arg` (`core::all`), whose
        // `Effect::Stateless` still evaluates `Value::eq` across reference places via
        // `AllEv::eval`. A `#[pure]` core-trait impl such as `impl Eq for
        // Abstract<&i64>` can therefore call `all(x.0, y.0)` on moving places
        // (`&arr[i]`), pass `#[pure]`, and diverge between node-walk caching (`true`)
        // and fused JIT recomputation (`false`). Check `ctx.builtin_eq_arg` in
        // `node_facts` / `callee_own_facts` (mirroring `fusion::lowering`) and join
        // `LambdaFacts::READS_WRITTEN` whenever any compared argument type satisfies
        // `compares_refs(&ctx.env)`. probe:
        // design/review-2026-12-12/repro/c-analysis-core-all-pure-jit-divergence.gx
        // (c-analysis-03)
        // 2026-12-13 gemini: Checked ctx.builtin_eq_arg in node_facts/callee_own_facts
        // so builtins like core::all comparing ref-bearing types join
        // LambdaFacts::READS_WRITTEN; pinned in
        // lang::cr_w2c::c_analysis_03_pure_refuses_core_all_on_refs.
        NodeView::Eq(_) | NodeView::Ne(_) if compares_places(n, &ctx.env) => {
            LambdaFacts::READS_WRITTEN
        }
        NodeView::Bind(_)
        | NodeView::Never(_)
        | NodeView::Module(_)
        | NodeView::Block(_)
        | NodeView::MapQ(_)
        | NodeView::FoldQ(_)
        | NodeView::Select(_)
        | NodeView::ExplicitParens(_)
        | NodeView::ForkControl(_)
        | NodeView::TypeCast(_)
        | NodeView::Not(_)
        | NodeView::Neg(_)
        | NodeView::StringInterpolate(_)
        | NodeView::Struct(_)
        | NodeView::StructWith(_)
        | NodeView::Tuple(_)
        | NodeView::Variant(_)
        | NodeView::Construct(_)
        | NodeView::Array(_)
        | NodeView::ListLit(_)
        | NodeView::Map(_)
        | NodeView::StructRef(_)
        | NodeView::TupleRef(_)
        | NodeView::ArrayRef(_)
        | NodeView::ArraySlice(_)
        | NodeView::MapRef(_)
        | NodeView::ByRef(_)
        | NodeView::Add(_)
        | NodeView::Sub(_)
        | NodeView::Mul(_)
        | NodeView::Div(_)
        | NodeView::Mod(_)
        | NodeView::CheckedAdd(_)
        | NodeView::CheckedSub(_)
        | NodeView::CheckedMul(_)
        | NodeView::CheckedDiv(_)
        | NodeView::CheckedMod(_)
        | NodeView::Eq(_)
        | NodeView::Ne(_)
        | NodeView::Lt(_)
        | NodeView::Gt(_)
        | NodeView::Lte(_)
        | NodeView::Gte(_)
        | NodeView::And(_)
        | NodeView::Or(_)
        | NodeView::Lambda(_)
        | NodeView::Constant(_)
        | NodeView::TypeDef(_)
        | NodeView::Impl(_)
        | NodeView::Nop(_) => LambdaFacts::PURE,
    }
}

/// The facts a call contributes: a callee instance of `graph` is still
/// being inferred, so it goes to `pending` and contributes nothing here;
/// an instance outside the analysis contributes its definition's stored
/// facts, a builtin its declared `EFFECT` joined with its function
/// arguments' facts (`callback_facts`), an unresolved callee
/// `unresolved.facts`.
fn callee_facts(
    cs: &CallSite,
    graph: Option<&StaticCallGraph<'_>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    let mut deferred = false;
    let facts = callee_own_facts(cs, graph, ctx, unresolved, &mut |iid| {
        deferred = true;
        pending(iid);
    });
    if deferred {
        return facts;
    }
    let passes_callbacks = calls_builtin(cs, ctx)
        || callee_def(cs, ctx)
            .is_some_and(|d| d.is_collection() || d.param_calls.lock().own);
    match passes_callbacks {
        true => facts.join(callback_facts(cs, ctx, unresolved)),
        false => facts,
    }
}

/// What a callee or a callback no analysis resolves contributes.
struct Unresolved<'a> {
    /// The parameters of the definition being checked: the caller's.
    params: &'a dyn Fn(BindId) -> bool,
    facts: LambdaFacts,
}

impl Unresolved<'_> {
    /// An analysis of instances: anything unresolved may be async.
    const ASYNC: Unresolved<'static> =
        Unresolved { params: &|_| false, facts: LambdaFacts::ASYNC };
}

/// The definition `cs` calls, where the check resolved it and nothing
/// writes the binding.
fn callee_def<'a>(cs: &CallSite, ctx: &'a CompileCtx) -> Option<&'a LambdaDef> {
    let lid = cs
        .static_target()
        .map(|t| t.definition)
        .or_else(|| match cs.resolved_apply() {
            Some(ApplyView::Lambda(g)) => Some(g.id()),
            _ => None,
        })
        .or_else(|| {
            let NodeView::Ref(r) = cs.fnode().view() else { return None };
            if ctx.var_written(r.id) {
                return None;
            }
            let v = ctx.bind_to_lambda.get(&r.id)?;
            v.downcast_ref::<LambdaDef>().map(|d| d.id)
        })?;
    lambda_def(ctx, lid)
}

/// Whether `cs` calls a builtin, which calls back the functions it is
/// handed at run time, where no analysis sees them.
fn calls_builtin(cs: &CallSite, ctx: &CompileCtx) -> bool {
    match callee_def(cs, ctx) {
        Some(d) => d.is_builtin(),
        None => match cs.fnode().view() {
            NodeView::Ref(r) => {
                !ctx.var_written(r.id) && ctx.builtin_bindings.contains_key(&r.id)
            }
            _ => false,
        },
    }
}

/// Whether a formal parameter type `t` in `ft` can carry a reference,
/// function, `Any`, or a bounded type variable that a builtin may reach
/// through.
fn formal_reaches(ft: &FnType, t: &Type, env: &Env) -> bool {
    if t.reaches_out(env) {
        return true;
    }
    let bounds = ft.constraint_view();
    if bounds.is_empty() {
        return false;
    }
    let mut tvs: LPooled<AHashMap<ArcStr, _>> = LPooled::take();
    t.collect_tvars(&mut tvs);
    bounds.iter().any(|(tv, _)| tvs.contains_key(&tv.name))
}

/// What a builtin call can read or write through its arguments: each
/// argument whose value can hold a reference or function, at a parameter
/// its declared signature types as one, as `Any`, or by a bounded variable.
/// A statically known callback definition whose result does not reach out
/// is summarized from its own body and callees instead of collapsing to
/// opaque.
fn builtin_access(cs: &CallSite, ctx: &CompileCtx, detail: Detail, s: &mut Summary) {
    fn formal<'a>(ft: &'a FnType, key: &ArgKey) -> Option<&'a Type> {
        let mut formals = ArgKey::of_formals(&ft.args).zip(ft.args.iter());
        match formals.find(|(k, _)| k == key) {
            Some((_, a)) => Some(&a.typ),
            None => ft.vargs.as_ref(),
        }
    }
    let env = &ctx.env;
    let ft = callee_def(cs, ctx).map(|d| &d.typ);
    let mut seen: LPooled<IntMap<LambdaId, u8>> = LPooled::take();
    for (key, a) in cs.args.iter() {
        let Some(n) = a.node.as_ref() else { continue };
        if !n.typ().reaches_out(env) {
            continue;
        }
        if !ft.is_none_or(|ft| formal(ft, key).is_none_or(|t| formal_reaches(ft, t, env)))
        {
            continue;
        }
        let Some(def) = handed_def(n, ctx) else {
            s.dynamic_call();
            return;
        };
        let inst = n.typ().with_deref(|t| match t {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        });
        let cb_ft = inst.as_deref().unwrap_or(&def.typ);
        if cb_ft.rtype.reaches_out(env) || def.typ.rtype.reaches_out(env) {
            s.dynamic_call();
            return;
        }
        summarize_def(def, Some(cb_ft), false, false, ctx, detail, &mut seen, s);
        if s.reads.all && s.writes.all && s.ordered && s.makes_refs {
            return;
        }
    }
}

fn is_local_name(name: &ModPath, locals: &[ArcStr]) -> bool {
    let mut parts = Path::parts(&name.0);
    matches!(
        (parts.next(), parts.next()),
        (Some(s), None) if locals.iter().any(|l| l.as_str() == s)
    )
}

fn pattern_has_literal(pat: &StructurePattern) -> bool {
    if matches!(pat, StructurePattern::Literal { .. }) {
        return true;
    }
    let mut found = false;
    crate::stack::ensure_sufficient(|| {
        pat.for_each_sub(&mut |p| {
            if !found && pattern_has_literal(p) {
                found = true;
            }
        });
    });
    found
}

/// Summarize a callback definition's reads, writes, ordering, and
/// reference creation from its source body and statically resolved
/// callees.
fn summarize_def(
    def: &LambdaDef,
    inst_ft: Option<&FnType>,
    caller_may_abstract: bool,
    caller_may_ref: bool,
    ctx: &CompileCtx,
    detail: Detail,
    seen: &mut IntMap<LambdaId, u8>,
    s: &mut Summary,
) {
    let env = &ctx.env;
    let ft = inst_ft.unwrap_or(&def.typ);
    let may_abstract = caller_may_abstract
        || ft.args.iter().any(|a| a.typ.holds_abstract(env) || a.typ.holds_unknown(env))
        || ft
            .vargs
            .as_ref()
            .is_some_and(|t| t.holds_abstract(env) || t.holds_unknown(env));
    let may_ref = caller_may_ref
        || ft.args.iter().any(|a| a.typ.reaches_out(env))
        || ft.vargs.as_ref().is_some_and(|t| t.reaches_out(env));
    let bits = (may_abstract as u8) | ((may_ref as u8) << 1) | 4;
    let prev = seen.get(&def.id).copied().unwrap_or(0);
    if prev & bits == bits {
        return;
    }
    seen.insert(def.id, prev | bits);
    match &def.origin {
        DefOrigin::Runtime(_)
        | DefOrigin::Source { kind: DefKind::Collection(_), .. } => {
            s.dynamic_call();
        }
        DefOrigin::Source { kind: DefKind::BuiltIn(bname), .. } => {
            s.ordered |= ctx.builtin_ordered(bname);
            let reaches = ft.rtype.reaches_out(env)
                || ft.args.iter().any(|a| formal_reaches(ft, &a.typ, env))
                || ft.vargs.as_ref().is_some_and(|t| formal_reaches(ft, t, env));
            if reaches {
                s.dynamic_call();
            } else if may_abstract
                || ft.rtype.holds_abstract(env)
                || ft.rtype.holds_unknown(env)
            {
                s.hook_reads();
            }
        }
        DefOrigin::Source { kind: DefKind::Expr, data, .. } => {
            let Some(DefBody::Expr(body)) = data.get().map(|d| &d.body) else {
                s.dynamic_call();
                return;
            };
            let mut def_env = env.clone();
            def_env.lexical = def.env.clone();
            let mut walker = DefWalker {
                ctx,
                env: def_env,
                scope: def.scope.lexical.clone(),
                detail,
                seen,
                may_abstract,
                may_ref,
                saw_hook_op: false,
                saw_eq_op: false,
            };
            let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
            for arg in def.argspec.iter() {
                if let Some(d) = arg.kind.default() {
                    walker.walk(d, &mut locals, s);
                }
            }
            for arg in def.argspec.iter() {
                arg.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            walker.walk(body, &mut locals, s);
            if walker.saw_hook_op && walker.may_abstract {
                s.hook_reads();
            }
            if walker.saw_eq_op && walker.may_ref {
                s.reads.refs = true;
            }
        }
    }
}

struct DefWalker<'a> {
    ctx: &'a CompileCtx,
    env: Env,
    scope: ModPath,
    detail: Detail,
    seen: &'a mut IntMap<LambdaId, u8>,
    may_abstract: bool,
    may_ref: bool,
    saw_hook_op: bool,
    saw_eq_op: bool,
}

impl DefWalker<'_> {
    fn walk(&mut self, e: &Expr, locals: &mut LPooled<Vec<ArcStr>>, s: &mut Summary) {
        use ExprKind::*;
        crate::stack::ensure_sufficient(|| match &e.kind {
            NoOp | Constant(_) | TypeDef(_) | Builtin(_) => (),
            Use { .. }
            | Module { .. }
            | Trait(_)
            | Impl(_)
            | Seq(_)
            | Until(_)
            | Live(_)
            | Await(_)
            | TryWith(_)
            | SeqGuard(_)
            | SeqAbort(_)
            | Fresh(_)
            | SeqAwait(_)
            | SeqMachine(_)
            | SeqCapture(_) => s.dynamic_call(),
            Ref { name } => self.read_name(name, locals, s, true),
            Connect { name, value, deref, .. } => {
                self.walk(value, locals, s);
                if *deref {
                    s.reads.refs = true;
                    s.writes.refs = true;
                    self.read_name(name, locals, s, false);
                } else if !is_local_name(name, locals) {
                    match self.env.lookup_bind(&self.scope, name) {
                        Ok(Some((_, bind))) => {
                            if self.detail == Detail::Ids {
                                s.writes.ids.insert(bind.id);
                            }
                        }
                        Ok(None) | Err(_) => s.writes.all = true,
                    }
                }
            }
            Deref(inner) => {
                s.reads.refs = true;
                self.walk(inner, locals, s);
            }
            ByRef(_, inner) => {
                s.makes_refs = true;
                self.may_ref = true;
                self.walk(inner, locals, s);
            }
            Bind(b) => {
                if b.rec {
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                    self.walk(&b.value, locals, s);
                } else {
                    self.walk(&b.value, locals, s);
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
            }
            Block { exprs } => {
                let mark = locals.len();
                for stmt in exprs.iter() {
                    self.walk(stmt, locals, s);
                }
                locals.truncate(mark);
            }
            Select(sel) => {
                self.walk(&sel.arg, locals, s);
                for (pat, arm) in sel.arms.iter() {
                    if pattern_has_literal(&pat.structure_predicate) {
                        self.saw_hook_op = true;
                    }
                    let mark = locals.len();
                    pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                    if let Some(g) = &pat.guard {
                        self.walk(g, locals, s);
                    }
                    self.walk(arm, locals, s);
                    locals.truncate(mark);
                }
            }
            Catch(c) => {
                let mark = locals.len();
                locals.push(c.bind.name.clone());
                self.walk(&c.handler, locals, s);
                if let CatchRole::Machine { action, .. } = &c.role {
                    self.walk(action, locals, s);
                }
                locals.truncate(mark);
            }
            Lambda(_) => (),
            Apply(app) => self.walk_apply(app, locals, s),
            StringInterpolate { args } => {
                self.saw_hook_op = true;
                for a in args.iter() {
                    self.walk(a, locals, s);
                }
            }
            BinOp { op, lhs, rhs } => {
                use crate::expr::BinOp::*;
                match op {
                    Eq | Ne => {
                        self.saw_hook_op = true;
                        self.saw_eq_op = true;
                    }
                    Lt | Gt | Lte | Gte => self.saw_hook_op = true,
                    _ => (),
                }
                self.walk(lhs, locals, s);
                self.walk(rhs, locals, s);
            }
            Map { .. } | MapRef { .. } => {
                self.saw_hook_op = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            Construct { .. } => {
                self.may_abstract = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            TypeCast { .. } => {
                self.may_abstract = true;
                self.saw_hook_op = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            ExplicitParens(_)
            | StructRef { .. }
            | TupleRef { .. }
            | ArrayRef { .. }
            | ArraySlice { .. }
            | StructWith(_)
            | Never { .. }
            | Any { .. }
            | Array { .. }
            | List { .. }
            | Tuple { .. }
            | Variant { .. }
            | Struct(_)
            | Qop { .. }
            | Rethrow(_)
            | OrNever(_)
            | Neg(_)
            | Not { .. } => e.for_each_child(&mut |c| self.walk(c, locals, s)),
        });
    }

    fn read_name(
        &mut self,
        name: &ModPath,
        locals: &[ArcStr],
        s: &mut Summary,
        check_types: bool,
    ) {
        if is_local_name(name, locals) {
            return;
        }
        match self.env.lookup_bind(&self.scope, name) {
            Ok(Some((_, bind))) => {
                if self.detail == Detail::Ids {
                    s.reads.ids.insert(bind.id);
                }
                if check_types && !bind.typ.is_function(&self.ctx.env) {
                    if bind.typ.holds_abstract(&self.ctx.env)
                        || bind.typ.holds_unknown(&self.ctx.env)
                    {
                        self.may_abstract = true;
                    }
                    if bind.typ.reaches_out(&self.ctx.env) {
                        self.may_ref = true;
                    }
                }
            }
            Ok(None) | Err(_) => s.reads.all = true,
        }
    }

    fn walk_inline_lambda(
        &mut self,
        lam: &crate::expr::LambdaExpr,
        locals: &mut LPooled<Vec<ArcStr>>,
        s: &mut Summary,
    ) {
        match &lam.body {
            LambdaBody::Builtin(_) => s.dynamic_call(),
            LambdaBody::Expr(lbody) => {
                let mark = locals.len();
                for arg in lam.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        self.walk(d, locals, s);
                    }
                }
                for arg in lam.args.iter() {
                    arg.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
                self.walk(lbody, locals, s);
                locals.truncate(mark);
            }
        }
    }

    fn walk_apply(
        &mut self,
        app: &crate::expr::ApplyExpr,
        locals: &mut LPooled<Vec<ArcStr>>,
        s: &mut Summary,
    ) {
        for (_, a) in app.args.iter() {
            self.walk(a, locals, s);
        }
        let mut f = &*app.function;
        loop {
            match &f.kind {
                ExprKind::ExplicitParens(inner) => f = inner,
                ExprKind::BinOp {
                    op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
                    lhs,
                    rhs,
                } => {
                    self.walk(lhs, locals, s);
                    f = rhs;
                }
                _ => break,
            }
        }
        match &f.kind {
            ExprKind::Lambda(lam) => self.walk_inline_lambda(lam, locals, s),
            ExprKind::Builtin(_) => s.dynamic_call(),
            ExprKind::Ref { name } if !is_local_name(name, locals) => {
                let Ok(Some((_, bind))) = self.env.lookup_bind(&self.scope, name) else {
                    s.dynamic_call();
                    return;
                };
                if self.detail == Detail::Ids {
                    s.reads.ids.insert(bind.id);
                }
                if self.ctx.env.trait_methods.contains_key(&bind.id)
                    || self.ctx.var_written(bind.id)
                {
                    s.dynamic_call();
                    return;
                }
                let callee = self
                    .ctx
                    .bind_to_lambda
                    .get(&bind.id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .or_else(|| {
                        self.ctx
                            .fn_forward_resolutions
                            .get(&bind.id)
                            .and_then(|lid| lambda_def(self.ctx, *lid))
                    });
                let Some(callee) = callee else {
                    s.dynamic_call();
                    return;
                };
                let env = &self.ctx.env;
                let cft = &callee.typ;
                if cft.rtype.holds_abstract(env)
                    || (cft.rtype.holds_unknown(env) && self.may_abstract)
                {
                    self.may_abstract = true;
                }
                if cft.rtype.reaches_out(env)
                    || (cft.rtype.holds_unknown(env) && self.may_ref)
                {
                    self.may_ref = true;
                }
                match &callee.origin {
                    DefOrigin::Runtime(_) => s.dynamic_call(),
                    DefOrigin::Source { kind: DefKind::BuiltIn(bname), .. } => {
                        s.ordered |= self.ctx.builtin_ordered(bname);
                        let reaches =
                            cft.args.iter().any(|a| formal_reaches(cft, &a.typ, env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| formal_reaches(cft, t, env));
                        let hooks = cft.args.iter().any(|a| {
                            a.typ.holds_abstract(env)
                                || (a.typ.holds_unknown(env) && self.may_abstract)
                        }) || cft.vargs.as_ref().is_some_and(|t| {
                            t.holds_abstract(env)
                                || (t.holds_unknown(env) && self.may_abstract)
                        }) || cft.rtype.holds_abstract(env)
                            || (cft.rtype.holds_unknown(env) && self.may_abstract);
                        if reaches {
                            s.dynamic_call();
                        } else if hooks {
                            s.hook_reads();
                        }
                    }
                    DefOrigin::Source { kind: DefKind::Expr, .. } => {
                        let pass_abstract = self.may_abstract
                            && (cft.args.iter().any(|a| a.typ.holds_unknown(env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| t.holds_unknown(env)));
                        let pass_ref = self.may_ref
                            && (cft.args.iter().any(|a| a.typ.holds_unknown(env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| t.holds_unknown(env)));
                        summarize_def(
                            callee,
                            None,
                            pass_abstract,
                            pass_ref,
                            self.ctx,
                            self.detail,
                            self.seen,
                            s,
                        );
                    }
                    DefOrigin::Source {
                        kind: DefKind::Collection(intrinsic), ..
                    } => {
                        if matches!(
                            intrinsic,
                            CollectionIntrinsic::Map(_, Flavor::CMap)
                                | CollectionIntrinsic::Fold(Flavor::CMap)
                        ) {
                            self.saw_hook_op = true;
                        }
                        // A collection intrinsic invokes its function argument(s) over
                        // element values; summarize any inline/known callback args.
                        let mut pos = 0usize;
                        let pos_formals: SmallVec<[&Type; 4]> = cft
                            .args
                            .iter()
                            .filter(|a| a.is_positional())
                            .map(|a| &a.typ)
                            .collect();
                        for (label, arg_expr) in app.args.iter() {
                            let ftyp = match label {
                                Some(l) => cft
                                    .args
                                    .iter()
                                    .find(|a| a.label() == Some(l))
                                    .map(|a| &a.typ),
                                None => {
                                    let t = pos_formals
                                        .get(pos)
                                        .copied()
                                        .or(cft.vargs.as_ref());
                                    pos += 1;
                                    t
                                }
                            };
                            if !ftyp.is_none_or(|t| formal_reaches(cft, t, env)) {
                                continue;
                            }
                            let mut a = arg_expr;
                            loop {
                                match &a.kind {
                                    ExprKind::ExplicitParens(inner) => a = inner,
                                    ExprKind::BinOp {
                                        op:
                                            BinOp::Sample
                                            | BinOp::StrictSample
                                            | BinOp::BankedSample,
                                        rhs,
                                        ..
                                    } => a = rhs,
                                    _ => break,
                                }
                            }
                            match &a.kind {
                                ExprKind::Lambda(lam) => {
                                    self.walk_inline_lambda(lam, locals, s)
                                }
                                ExprKind::Ref { name }
                                    if !is_local_name(name, locals) =>
                                {
                                    let resolved = self
                                        .env
                                        .lookup_bind(&self.scope, name)
                                        .ok()
                                        .flatten()
                                        .map(|(_, b)| b.id)
                                        .filter(|id| {
                                            !self.ctx.var_written(*id)
                                                && !self
                                                    .ctx
                                                    .env
                                                    .trait_methods
                                                    .contains_key(id)
                                        })
                                        .and_then(|id| {
                                            self.ctx
                                                .bind_to_lambda
                                                .get(&id)
                                                .and_then(|v| {
                                                    v.downcast_ref::<LambdaDef>()
                                                })
                                                .or_else(|| {
                                                    self.ctx
                                                        .fn_forward_resolutions
                                                        .get(&id)
                                                        .and_then(|lid| {
                                                            lambda_def(self.ctx, *lid)
                                                        })
                                                })
                                        });
                                    match resolved {
                                        Some(cb) => summarize_def(
                                            cb,
                                            None,
                                            self.may_abstract,
                                            self.may_ref,
                                            self.ctx,
                                            self.detail,
                                            self.seen,
                                            s,
                                        ),
                                        None => s.dynamic_call(),
                                    }
                                }
                                _ => s.dynamic_call(),
                            }
                        }
                    }
                }
            }
            _ => {
                self.walk(f, locals, s);
                s.dynamic_call();
            }
        }
    }
}

fn captured_param_facts(
    d: &LambdaDef,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let calls = d.param_calls.lock();
    calls.captured.iter().fold(LambdaFacts::PURE, |acc, id| {
        let f = match (unresolved.params)(*id) {
            true => LambdaFacts::PURE,
            false if ctx.var_written(*id) => unresolved.facts,
            false => ctx
                .fn_forward_resolutions
                .get(id)
                .and_then(|lid| lambda_def(ctx, *lid))
                .map_or(unresolved.facts, def_facts),
        };
        acc.join(f)
    })
}

/// The facts of the functions a builtin, collection, or higher-order call is
/// handed: each argument of function type, by the definition it is, else
/// `unresolved`'s.
fn formal_type_of_key<'a>(ft: &'a FnType, key: &ArgKey) -> Option<&'a Type> {
    match key {
        ArgKey::Named(name) => {
            ft.args.iter().find(|a| a.label() == Some(name)).map(|a| &a.typ)
        }
        ArgKey::Positional(pos) => ft
            .args
            .iter()
            .filter(|a| a.is_positional())
            .nth(*pos)
            .map(|a| &a.typ)
            .or(ft.vargs.as_ref()),
    }
}

pub(crate) fn may_be_function(t: &Type, env: &Env) -> bool {
    fn walk(t: &Type, env: &Env, seen: &mut AHashSet<TypeDefId>) -> bool {
        t.with_deref(|inner| match inner {
            None | Some(Type::Fn(_) | Type::Any) => true,
            Some(Type::Bound(b)) => matches!(b, Bound::Function),
            Some(Type::Set(ms)) => ms.iter().any(|m| walk(m, env, seen)),
            Some(r @ Type::Ref(_)) => match r.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.insert(id) {
                        return false;
                    }
                    let res = walk(&expanded, env, seen);
                    seen.remove(&id);
                    res
                }
                None => false,
            },
            _ => false,
        })
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    walk(t, env, &mut seen)
}

fn is_callback_formal(ft: &FnType, formal: &Type, env: &Env) -> bool {
    fn walk(ft: &FnType, t: &Type, env: &Env, seen: &mut AHashSet<TypeDefId>) -> bool {
        match t {
            Type::Fn(_) => true,
            Type::Bound(b) => matches!(b, Bound::Function),
            Type::Set(ms) => ms.iter().any(|m| walk(ft, m, env, seen)),
            Type::TVar(tv) => t.with_deref(|inner| match inner {
                Some(inner) => walk(ft, inner, env, seen),
                None => ft
                    .constraint_view()
                    .iter()
                    .any(|(c, bound)| c.name == tv.name && walk(ft, bound, env, seen)),
            }),
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.insert(id) {
                        return false;
                    }
                    let res = walk(ft, &expanded, env, seen);
                    seen.remove(&id);
                    res
                }
                None => false,
            },
            _ => false,
        }
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    walk(ft, formal, env, &mut seen)
}

fn trait_method_floor(env: &Env, tm: TraitMethodRef) -> LambdaFacts {
    let Some(d) = env.trait_def(tm.trait_id) else {
        return LambdaFacts::ASYNC;
    };
    let Some(m) = d.methods.get(tm.index) else {
        return LambdaFacts::ASYNC;
    };
    if m.requires.iter().any(|r| r.as_str() == "pure") {
        LambdaFacts::PURE
    } else if m.requires.iter().any(|r| r.as_str() == "sync") {
        LambdaFacts::STATEFUL.join(LambdaFacts::EVENT).join(LambdaFacts::READS_WRITTEN)
    } else {
        LambdaFacts::ASYNC
    }
}

fn trait_call_receiver_type(
    cs: &CallSite,
    tm: TraitMethodRef,
    env: &Env,
) -> Option<Type> {
    let def = env.trait_def(tm.trait_id)?;
    let m = def.methods.get(tm.index)?;
    let pos = m.typ.args[..m.self_index?].iter().filter(|a| a.is_positional()).count();
    let arg = cs.args.get(&ArgKey::Positional(pos))?.node.as_ref()?;
    let t = arg.typ().resolve_tvars().normalize();
    let unknown = {
        let mut tvs: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        t.collect_tvars(&mut tvs);
        tvs.values().any(|tv| Type::TVar(tv.clone()).has_unbound())
    };
    (!unknown && !matches!(t, Type::Any | Type::Bottom)).then_some(t)
}

fn resolve_trait_call_facts(
    tm: TraitMethodRef,
    recv: Option<&Type>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut IntSet<LambdaId>,
) -> LambdaFacts {
    let floor = trait_method_floor(&ctx.env, tm);
    let Some(def) = ctx.env.trait_def(tm.trait_id) else {
        return floor;
    };
    let Some(m) = def.methods.get(tm.index) else {
        return floor;
    };
    let Some(recv) = recv else {
        return floor;
    };
    if def.hole {
        return floor;
    }
    let mut self_t = recv.clone();
    while let Type::Ref(tr) = &self_t
        && ctx.env.trait_of_ref(tr).is_none()
    {
        match self_t.lookup_ref(&ctx.env) {
            Ok(next) => self_t = next,
            Err(_) => return floor,
        }
    }
    let of_member = |member: &Type, seen: &mut IntSet<LambdaId>| -> LambdaFacts {
        let Ok(Some(im)) = ctx.env.find_impl(def.id, member) else {
            return floor;
        };
        let Some(bind) = im.methods.get(m.name.as_str()).copied().or(m.default) else {
            return floor;
        };
        if ctx.rebinds(bind) || ctx.var_written(bind) {
            return floor;
        }
        let md = ctx
            .bind_to_lambda
            .get(&bind)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
            .or_else(|| {
                ctx.fn_forward_resolutions
                    .get(&bind)
                    .and_then(|lid| lambda_def(ctx, *lid))
            });
        match md {
            Some(md) => {
                if !seen.insert(md.id) {
                    return LambdaFacts::PURE;
                }
                let own = match md.is_collection() || md.param_calls.lock().own {
                    true => LambdaFacts::ASYNC,
                    false => LambdaFacts::PURE,
                };
                def_facts(md)
                    .join(own)
                    .join(captured_param_facts(md, ctx, unresolved))
                    .join(unresolved_trait_facts_seen(md, ctx, unresolved, seen))
            }
            None => floor,
        }
    };
    if Type::trait_dispatches_by_member(&ctx.env, def.id, &self_t).unwrap_or(false) {
        match Type::dispatch_members_of(&ctx.env, def.id, &self_t) {
            Ok(members) => members
                .iter()
                .fold(LambdaFacts::PURE, |acc, mem| acc.join(of_member(mem, seen))),
            Err(_) => floor,
        }
    } else {
        of_member(&self_t, seen)
    }
}

fn unresolved_trait_facts_seen(
    d: &LambdaDef,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut IntSet<LambdaId>,
) -> LambdaFacts {
    let entries = match ctx.unresolved_trait_calls.lock().get(&d.id) {
        Some(u) if !u.0.is_empty() => u.0.clone(),
        _ => return LambdaFacts::PURE,
    };
    entries.iter().fold(LambdaFacts::PURE, |acc, (tm, recv)| {
        acc.join(resolve_trait_call_facts(*tm, recv.as_ref(), ctx, unresolved, seen))
    })
}

fn unresolved_trait_facts(d: &LambdaDef, ctx: &CompileCtx) -> LambdaFacts {
    let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
    seen.insert(d.id);
    unresolved_trait_facts_seen(d, ctx, &Unresolved::ASYNC, &mut seen)
}

fn builtin_compares_places(cs: &CallSite, name: &str, ctx: &CompileCtx) -> bool {
    let Some(start) = ctx.builtin_eq_arg(name) else { return false };
    cs.args.iter().any(|(k, a)| {
        matches!(k, ArgKey::Positional(i) if *i >= start)
            && a.node.as_ref().is_some_and(|n| n.typ().compares_refs(&ctx.env))
    })
}

fn callback_facts(
    cs: &CallSite,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    // a definition handed over: its own facts, joined with those of the
    // function parameters its body calls, which its check left open
    let of_def = |d: &LambdaDef| -> LambdaFacts {
        let own = match d.is_collection() || d.param_calls.lock().own {
            true => LambdaFacts::ASYNC,
            false => LambdaFacts::PURE,
        };
        let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
        seen.insert(d.id);
        def_facts(d)
            .join(own)
            .join(captured_param_facts(d, ctx, unresolved))
            .join(unresolved_trait_facts_seen(d, ctx, unresolved, &mut seen))
    };
    let function = |n: &Node| -> LambdaFacts {
        match n.view() {
            NodeView::Ref(r) if (unresolved.params)(r.id) => LambdaFacts::PURE,
            _ => handed_def(n, ctx).map_or(unresolved.facts, of_def),
        }
    };
    let formal_ft = callee_def(cs, ctx)
        .filter(|d| d.is_builtin() || d.is_collection())
        .map(|d| &d.typ);
    cs.args
        .iter()
        .filter_map(|(key, a)| a.node.as_ref().map(|n| (key, n)))
        // XCR gemini for gemini: [bug/critical] `callback_facts` filters callback
        // arguments with `n.typ().with_deref(|t| matches!(t, Some(Type::Fn(_))))`,
        // which dereferences `TVar`s but does not expand `Type::Ref` typedef aliases or
        // inspect `Type::Set` function unions (and `Type::is_function` used in
        // `def_body_facts` also misses function unions). Any callback typed via a
        // `type` alias (`type Cb = fn(..) -> ..`) or function union passed to a
        // collection HOF, builtin (`core::filter`, `array::group`), or higher-order
        // function is silently skipped and classified as `LambdaFacts::PURE`:
        // `arm_sleeps_on_deselect` skips sleep on deselect (producing wrong runtime
        // traces across all engines and leaving timers uncanceled), `#[sync]` and
        // `#[pure]` accept async/impure callbacks, and `region_facts` misses `raises`
        // and `io`. Replace the filter in `callback_facts` (and update
        // `def_body_facts`) with a `may_be_function(&ctx.env)` helper that expands
        // `Type::Ref` aliases and handles `Type::Fn`, `Type::Set` containing functions,
        // `Type::Any`, and unbound `TVar`s. probe:
        // design/review-2026-12-12/repro/c-lambda-typedef-callback-facts.gx
        // (c-lambda-04)
        // 2026-12-13 gemini: Replaced fn-type check in callback_facts and
        // def_body_facts with may_be_function(&ctx.env) expanding Type::Ref aliases,
        // Type::Set unions, Type::Any, and unbound TVars; pinned in
        // lang::cr_w2c::c_lambda_04_typedef_and_union_callback_facts.
        .filter(|(key, n)| match formal_ft {
            Some(ft) => formal_type_of_key(ft, key)
                .is_none_or(|ftyp| is_callback_formal(ft, ftyp, &ctx.env)),
            None => may_be_function(n.typ(), &ctx.env),
        })
        .fold(LambdaFacts::PURE, |acc, (_, n)| acc.join(function(n)))
}

/// The definition a function argument `n` is: a lambda literal, bare or
/// sampled (a seq step's inline callback), or an unwritten binding
/// resolved to one.
fn handed_def<'a>(n: &'a Node, ctx: &'a CompileCtx) -> Option<&'a LambdaDef> {
    if let Some(l) = lambda_literal(n) {
        return l.def_value().downcast_ref::<LambdaDef>();
    }
    let lid = match n.view() {
        NodeView::Ref(r) if !ctx.var_written(r.id) => ctx
            .bind_to_lambda
            .get(&r.id)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
            .map(|d| d.id)
            .or_else(|| ctx.fn_forward_resolutions.get(&r.id).copied()),
        _ => None,
    };
    lambda_def(ctx, lid?)
}

/// A call's facts by its callee alone.
fn callee_own_facts(
    cs: &CallSite,
    graph: Option<&StaticCallGraph<'_>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    let of_def = |lid: LambdaId| -> LambdaFacts {
        lambda_def(ctx, lid)
            .map(|d| {
                def_facts(d)
                    .join(captured_param_facts(d, ctx, unresolved))
                    .join(unresolved_trait_facts(d, ctx))
            })
            .unwrap_or(unresolved.facts)
    };
    let mut instance = |iid: LambdaInstanceId, lid: LambdaId| match graph {
        Some(graph) if graph.instances.contains_key(&iid) => {
            pending(iid);
            LambdaFacts::PURE
        }
        _ => of_def(lid),
    };
    if let Some(target) = cs.static_target() {
        return instance(target.instance, target.definition);
    }
    if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
        return instance(g.instance_id(), g.id());
    }
    if let Some(ApplyView::BuiltIn(name)) = cs.resolved_apply()
        && cs.bound_statically()
    {
        let mut f = ctx.builtin_effect(name).facts();
        if builtin_compares_places(cs, name, ctx) {
            f = f.join(LambdaFacts::READS_WRITTEN);
        }
        return f;
    }
    if let NodeView::Ref(r) = cs.fnode().view() {
        if let Some(ids) = graph.and_then(|graph| graph.self_binds.get(&r.id))
            && can_use_self_bind(cs, r.id, ctx)
        {
            ids.iter().for_each(|iid| pending(*iid));
            return LambdaFacts::PURE;
        }
        if let Some(&tm) = ctx.env.trait_methods.get(&r.id) {
            let recv = trait_call_receiver_type(cs, tm, &ctx.env);
            let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
            return resolve_trait_call_facts(
                tm,
                recv.as_ref(),
                ctx,
                unresolved,
                &mut seen,
            );
        }
        if !ctx.var_written(r.id) {
            if let Some(d) =
                ctx.bind_to_lambda.get(&r.id).and_then(|v| v.downcast_ref::<LambdaDef>())
            {
                return of_def(d.id);
            }
            if let Some(lid) = ctx.fn_forward_resolutions.get(&r.id) {
                return of_def(*lid);
            }
            if let Some(info) = ctx.builtin_binding(r.id) {
                let mut f = ctx.builtin_effect(info.name.as_str()).facts();
                if builtin_compares_places(cs, info.name.as_str(), ctx) {
                    f = f.join(LambdaFacts::READS_WRITTEN);
                }
                return f;
            }
        }
    }
    if gxdbg_effect() {
        eprintln!("EFFECT-ASYNC-FALLBACK cs={}", cs.fnode().spec());
    }
    unresolved.facts
}

fn mark_recursion(graph: &StaticCallGraph<'_>, facts: &InstanceFacts, ctx: &CompileCtx) {
    let _profile = profile::phase(Phase::Recursion);
    let components = strongly_connected(graph);
    let mut self_info: LPooled<IntMap<LambdaInstanceId, Option<BindId>>> =
        LPooled::take();
    for edge in graph.edges.iter() {
        if let Some(caller) = edge.caller
            && graph.calls_itself(caller, edge.callee)
        {
            let bind = self_info.entry(edge.callee).or_insert(None);
            if bind.is_none() {
                *bind = match graph.recursion_names.get(&caller) {
                    Some(name) => Some(*name),
                    None => match edge.site.fnode().view() {
                        NodeView::Ref(r) => Some(r.id),
                        _ => None,
                    },
                };
            }
        }
    }
    for edge in graph.edges.iter() {
        let recursive = edge.caller.and_then(|c| components.get(&c)).is_some_and(
            |(caller, component)| {
                component.cyclic
                    && components.get(&edge.callee).map(|(c, _)| c) == Some(caller)
            },
        );
        edge.site.set_recursive_edge(recursive);
    }
    // a blocker reads its callees' self-calls (`lowering::site_memory`),
    // so every instance's is marked before any blocker is judged
    for (instance, g) in graph.instances.iter() {
        let self_bind = self_info.get(instance).copied().flatten();
        g.set_self_call(self_bind.map(|bind| SelfCall { bind, tail_loop: false }));
    }
    for (instance, g) in graph.instances.iter() {
        let component = components.get(instance).map(|(_, c)| c).unwrap_or_default();
        let self_bind = self_info.get(instance).copied().flatten();
        let tail_calls = TailSelfCalls::collect(g.body(), *instance);
        let tail = component.size == 1
            && !tail_calls.sites.is_empty()
            && !tail_calls.misses_one(g.body(), *instance);
        let body = facts.get(instance).copied().unwrap_or_else(|| {
            lambda_def(ctx, g.id()).map_or(LambdaFacts::ASYNC, def_facts)
        });
        let blocker = match (body.is_pure(), self_bind) {
            (false, _) => None,
            (true, Some(self_bind)) => lowering::tail_loop_blocker(g, self_bind, ctx),
            (true, None) => Some(NoLoop::Memory),
        };
        let looped = body.is_pure() && blocker.is_none();
        g.set_self_call(self_bind.map(|bind| SelfCall { bind, tail_loop: looped }));
        let summary = match (tail, looped) {
            (true, true) => RecursionKind::TailRecursive,
            (true, false) => RecursionKind::TailCalls,
            (false, _) if component.cyclic => RecursionKind::Recursive,
            (false, _) => RecursionKind::NotRecursive,
        };
        if let Some(d) = lambda_def(ctx, g.id()) {
            let mut r = d.recursion.lock();
            *r = (*r).max(summary);
            if summary == RecursionKind::TailCalls
                && let Some(b) = blocker
            {
                let mut named = d.no_loop.lock();
                if named.as_ref().is_none_or(|n| b.named_before(n)) {
                    *named = Some(b);
                }
            }
        }
    }
}

/// An instance's self-calls in tail position ([`fusion::for_each_tail_leaf`]).
struct TailSelfCalls<'a> {
    sites: SmallVec<[&'a CallSite; 4]>,
}

impl<'a> TailSelfCalls<'a> {
    fn collect(body: &'a Node, instance: LambdaInstanceId) -> Self {
        let mut res = Self { sites: SmallVec::new() };
        fusion::for_each_tail_leaf(body, &mut |n| match n.view() {
            NodeView::CallSite(cs) if is_call_to(cs, instance) => {
                res.sites.push(cs);
                true
            }
            _ => false,
        });
        res
    }

    /// Whether a self-call sits outside tail position.
    fn misses_one(&self, body: &Node, instance: LambdaInstanceId) -> bool {
        let mut missed = false;
        fusion::for_each_node(body, &mut |n| {
            if let NodeView::CallSite(cs) = n.view()
                && is_call_to(cs, instance)
                && !self.sites.iter().any(|s| ptr::eq(*s, cs))
            {
                missed = true;
            }
        });
        missed
    }
}

fn is_call_to(cs: &CallSite, instance: LambdaInstanceId) -> bool {
    cs.static_target().map(|target| target.instance) == Some(instance)
}

pub(crate) fn lambda_def<'a>(
    ctx: &'a CompileCtx,
    lid: LambdaId,
) -> Option<&'a LambdaDef> {
    ctx.lambda_defs.get(&lid).and_then(|v| v.downcast_ref::<LambdaDef>())
}

/// Whether an unbound call `cs` naming `bind` can reuse the summary or
/// effect facts of statically-resolved instances of `bind` (`self_binds`):
/// only when `bind` cannot be rebound, is not a collection, has no trait
/// constraints or omitted defaults at `cs`, and neither `cs`'s arguments
/// nor its return type can carry a function, reference, or abstract type
/// whose specialization could differ from another instance of `bind`.
fn can_use_self_bind(cs: &CallSite, bind: BindId, ctx: &CompileCtx) -> bool {
    if ctx.rebinds(bind) {
        return false;
    }
    let Some(def) =
        ctx.bind_to_lambda.get(&bind).and_then(|v| v.downcast_ref::<LambdaDef>())
    else {
        return false;
    };
    if def.is_collection()
        || !def.typ.quantifiers.is_empty()
        || !cs.omitted_labels(def).is_empty()
        || cs.typ().holds_abstract(&ctx.env)
        || def.typ.args.iter().any(|a| a.typ.reaches_out(&ctx.env))
    {
        return false;
    }
    let mut cells: LPooled<AddrSet> = LPooled::take();
    let mut traits: SmallVec<[crate::typ::TraitId; 2]> = SmallVec::new();
    Type::Fn(def.typ.clone()).named_traits(&mut cells, &mut traits);
    if !traits.is_empty() {
        return false;
    }
    !cs.arg_nodes()
        .any(|a| a.typ().reaches_out(&ctx.env) || a.typ().holds_abstract(&ctx.env))
}

/// Whether an untaken arm must sleep: pure computation with no
/// recursive call has nothing to pause. Anything [`node_facts`] calls
/// stateful or async sleeps, every `<-` in the arm included.
pub(crate) fn arm_sleeps_on_deselect(ctx: &CompileCtx, node: &Node) -> bool {
    let mut sleeps = false;
    arm_sleeps(ctx, node, &mut sleeps);
    sleeps
}

/// An arm sleeps when it holds state, an effect, a raise to a handler (an
/// event as a write is) or a recursive call; a kernel by the facts of the
/// region it replaced and its feeders, so fusion decides nothing here.
fn arm_sleeps(ctx: &CompileCtx, node: &Node, sleeps: &mut bool) {
    fusion::for_each_node(node, &mut |n| {
        if *sleeps {
            return;
        }
        match n.view() {
            NodeView::FusedKernel(k) => {
                let f = k.facts();
                *sleeps = f.raises || f.recurses || f.io;
            }
            _ => {
                let facts = node_facts(n, ctx, OwnTargets::All, None, &mut |cs| {
                    callee_facts(cs, None, ctx, &Unresolved::ASYNC, &mut |_| ())
                });
                *sleeps = facts.sleeps() || calls_recursive(n, ctx);
            }
        }
    });
}

/// Variables named by id, those some reference points to (`refs`), those
/// written by an untraced dynamic call (`dynamic`, tainting only bindings
/// written by some lambda), or every variable (`all`)
/// (`design/dependency_summaries.md` §2).
#[derive(Default)]
struct Vars {
    all: bool,
    refs: bool,
    dynamic: bool,
    ids: LPooled<IntSet<BindId>>,
}

impl Vars {
    fn is_empty(&self) -> bool {
        !self.all && !self.refs && !self.dynamic && self.ids.is_empty()
    }

    fn unknown(&self) -> bool {
        self.all || self.refs
    }

    /// Add `other`; whether anything was added.
    fn union(&mut self, other: &Vars) -> bool {
        if self.all {
            return false;
        }
        if other.all {
            self.all = true;
            self.ids.clear();
            return true;
        }
        let refs = !self.refs && other.refs;
        self.refs |= other.refs;
        let dyn_ = !self.dynamic && other.dynamic;
        self.dynamic |= other.dynamic;
        let n = self.ids.len();
        self.ids.extend(other.ids.iter().copied());
        refs || dyn_ || self.ids.len() != n
    }

    /// Where `self` and `other` meet: `Some(None)` when either is a
    /// reference or an unknown, else the id they share.
    fn meeting(&self, other: &Vars) -> Option<Option<BindId>> {
        match (self.unknown(), other.unknown()) {
            (true, _) => (!other.is_empty()).then_some(None),
            (_, true) => (!self.is_empty()).then_some(None),
            _ => {
                let (small, large) = if self.ids.len() <= other.ids.len() {
                    (&self.ids, &other.ids)
                } else {
                    (&other.ids, &self.ids)
                };
                small.iter().find(|id| large.contains(id)).map(|id| Some(*id))
            }
        }
    }
}

/// What a summary keeps: the variables read and written, or only
/// whether reads are unknown (through a reference, an opaque call), with
/// the ordered and unbound bits.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Detail {
    Ids,
    Flags,
}

/// What code reads and writes, following statically resolved calls,
/// and whether it may call an ordered builtin ([`crate::BuiltIn::ORDERED`]).
#[derive(Default)]
struct Summary {
    reads: Vars,
    writes: Vars,
    ordered: bool,
    /// It calls a site not bound yet whose bind may resolve it, a static
    /// target or a slot site's own call (opaque until it is).
    unbound: bool,
    /// It may make a reference, which publishes its cell in the cycle it
    /// fires: its own, a callee's, or an opaque call's, whose body no
    /// summary holds.
    makes_refs: bool,
}

impl Summary {
    /// Drop `id` from its reads and writes.
    fn forget(&mut self, id: BindId) {
        self.reads.ids.remove(&id);
        self.writes.ids.remove(&id);
    }

    fn opaque(&mut self) {
        self.reads.all = true;
        self.writes.all = true;
        self.ordered = true;
        self.makes_refs = true;
    }

    /// A `#[pure]` core-trait hook (`Eq`, `Ord`, `Display`) writes nothing
    /// and performs no ordered effects, so it only marks reads unknown.
    fn hook_reads(&mut self) {
        self.reads.all = true;
    }

    /// An untraced dynamic call may read anything, write through a reference
    /// or to a binding written by some lambda, run ordered effects, or make
    /// references.
    fn dynamic_call(&mut self) {
        self.reads.all = true;
        self.writes.refs = true;
        self.writes.dynamic = true;
        self.ordered = true;
        self.makes_refs = true;
    }

    fn union(&mut self, other: &Summary) -> bool {
        let r = self.reads.union(&other.reads);
        let o = !self.ordered && other.ordered;
        self.ordered |= other.ordered;
        let u = !self.unbound && other.unbound;
        self.unbound |= other.unbound;
        let m = !self.makes_refs && other.makes_refs;
        self.makes_refs |= other.makes_refs;
        self.writes.union(&other.writes) || r || o || u || m
    }
}

// XCR gemini for gemini: [bug/critical] `runs_hooks` omits `NodeView::TypeCast`,
// `NodeView::MapQ`, `NodeView::FoldQ`, `NodeView::ByRef` with abstract map-key steps,
// and `CallSite` return types on builtins (`json::read`, `toml::read`, `pack::read`,
// etc.); `own_access` also returns early on `NodeView::ByRef` and checks only
// `cs.arg_nodes()` on `ApplyView::BuiltIn`, while `DefWalker` and `summarize_def` omit
// `saw_hook_op` on `TypeCast`, builtin return types, and
// `CollectionIntrinsic::Fold(Flavor::CMap)`. Because `#[pure]` core-trait impls
// (`Cast`, `Eq`, `Ord`, `Display`) may read unwritten sibling bindings published
// earlier in the same block, omitting `hook_reads()` lets `plan_runs` fork the
// publisher and hook caller in parallel, causing silent wrong results (`interp !=
// interp/par`), `GRAPHIX_PAR_AUDIT=1` panics, and missing `RegionFacts::hooks`. Cover
// all five node forms and builtin return types in `runs_hooks`, `own_access`,
// `DefWalker`, and `summarize_def`. probe:
// design/review-2026-12-12/repro/c-analysis-runs-hooks-par-divergence.gx
// (c-analysis-01)
// 2026-12-13 gemini: Covered TypeCast, MapQ, FoldQ, ByRef abstract map keys, and
// builtin return types in runs_hooks, own_access, DefWalker, and summarize_def; pinned
// in lang::cr_w2c::c_analysis_01_cast_hook_serializes_under_par.
/// Whether `n` itself may run a core-trait impl (`Eq`, `Ord`,
/// `Display`): a comparison or a print of a value that can hold an
/// abstract one, a map literal or lookup keyed by one, a builtin handed
/// one, or a kernel whose region holds one.
fn runs_hooks(n: &Node, ctx: &CompileCtx) -> bool {
    let holds = |n: &Node| n.typ().holds_abstract(&ctx.env);
    match n.view() {
        NodeView::Eq(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Ne(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::StringInterpolate(si) => si.args.iter().any(holds),
        NodeView::Map(m) => m.n.iter().step_by(2).any(holds),
        NodeView::MapRef(mr) => holds(&mr.key),
        NodeView::TypeCast(tc) => holds(&tc.n) || tc.target.holds_abstract(&ctx.env),
        NodeView::MapQ(m) => m.flavor() == Flavor::CMap && (holds(&m.source) || holds(n)),
        NodeView::FoldQ(f) => f.flavor() == Flavor::CMap && holds(&f.source),
        NodeView::ByRef(b) => b.has_abstract_key(&ctx.env),
        NodeView::CallSite(cs)
            if matches!(cs.resolved_apply(), Some(ApplyView::BuiltIn(_)))
                || (cs.resolved_apply().is_none() && calls_builtin(cs, ctx)) =>
        {
            cs.arg_nodes().any(holds) || holds(n)
        }
        NodeView::FusedKernel(k) => k.facts().hooks,
        _ => false,
    }
}

/// Whether `n` is an `==` or `!=` over references, which compares what
/// each names where it stands this cycle.
fn compares_places(n: &Node, env: &Env) -> bool {
    match n.view() {
        NodeView::Eq(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()),
        NodeView::Ne(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()),
        _ => false,
    }
}

/// What a fused region keeps of the nodes it replaced, callees
/// excluded, for the analyses that walk past it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct RegionFacts {
    /// It may run a core-trait impl, whose reads its feeders do not show.
    pub(crate) hooks: bool,
    /// A raise in it goes to a handler.
    pub(crate) raises: bool,
    /// It calls a recursive definition.
    pub(crate) recurses: bool,
    /// It performs an `Effect::Io` call, its callees' included.
    pub(crate) io: bool,
}

impl Pack for RegionFacts {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let bits = self.hooks as u8
            | (self.raises as u8) << 1
            | (self.recurses as u8) << 2
            | (self.io as u8) << 3;
        Ok(buf.put_u8(bits))
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let bits = u8::decode(buf)?;
        if bits > 15 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Self {
            hooks: bits & 1 != 0,
            raises: bits & 2 != 0,
            recurses: bits & 4 != 0,
            io: bits & 8 != 0,
        })
    }
}

/// The [`RegionFacts`] of the region `n`.
pub(crate) fn region_facts(n: &Node, ctx: &CompileCtx) -> RegionFacts {
    let mut f = RegionFacts::default();
    fusion::for_each_node(n, &mut |x| {
        f.hooks |= runs_hooks(x, ctx);
        f.recurses |= calls_recursive(x, ctx);
        let facts = node_facts(x, ctx, OwnTargets::All, None, &mut |cs| {
            callee_facts(cs, None, ctx, &Unresolved::ASYNC, &mut |_| ())
        });
        f.raises |= facts.event;
        f.io |= facts.io;
    });
    f
}

fn calls_recursive(n: &Node, ctx: &CompileCtx) -> bool {
    let NodeView::CallSite(cs) = n.view() else { return false };
    callee_def(cs, ctx)
        .is_some_and(|d| *d.recursion.lock() != RecursionKind::NotRecursive)
}

/// `n`'s own reads and writes into `s`, and the instances its calls
/// reach into `callees`. A write or read through a reference, a call
/// with no static target, a dynamic module, and a builtin handed a
/// reference or a function that may write touch every variable; a builtin
/// handed only functions that write nothing reads every variable.
/// A call with no static target is opaque: what it calls may change at
/// any bind. Only `current`, a slot site's own call, which the site
/// decides again when its callback rebinds, counts as the instance it
/// calls now.
fn local_summary(
    n: &Node,
    current: Option<&Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    s: &mut Summary,
    callees: &mut SmallVec<[LambdaInstanceId; 4]>,
) {
    fusion::for_each_node(n, &mut |x| {
        own_access(x, current, graph, ctx, detail, s, callees);
    })
}

/// The children an access summary walks: a kernel reads only through
/// its feeders.
fn access_children<'a>(n: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    match n.view() {
        NodeView::FusedKernel(k) => k.feeders().iter().for_each(f),
        _ => fusion::for_each_child(n, f),
    }
}

/// [`local_summary`] of `x` alone, its children aside.
fn own_access(
    x: &Node,
    current: Option<&Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    s: &mut Summary,
    callees: &mut SmallVec<[LambdaInstanceId; 4]>,
) {
    let ids = detail == Detail::Ids;
    match x.view() {
        NodeView::ByRef(_) => {
            s.makes_refs = true;
            if runs_hooks(x, ctx) {
                s.hook_reads();
            }
        }
        NodeView::Ref(r) => {
            if ids {
                s.reads.ids.insert(r.id);
            }
        }
        // through the core-trait impls its region may run, and bare Ref feeders
        // that `fusion::for_each_child` omits
        NodeView::FusedKernel(k) => {
            if k.facts().hooks {
                s.hook_reads()
            }
            if ids {
                for f in k.feeders() {
                    if let NodeView::Ref(r) = f.view() {
                        s.reads.ids.insert(r.id);
                    }
                }
            }
        }
        NodeView::Connect(c) => {
            if ids {
                s.writes.ids.insert(c.id);
            }
        }
        NodeView::ConnectDeref(c) => {
            s.reads.refs = true;
            s.writes.refs = true;
            if ids {
                s.reads.ids.insert(c.src_id);
            }
        }
        NodeView::Deref(_) => s.reads.refs = true,
        NodeView::Module(m) if is_dynamic_module(m) => s.opaque(),
        NodeView::CallSite(cs) => {
            if let Some(t) = cs.static_target()
                && graph.instances.contains_key(&t.instance)
            {
                return callees.push(t.instance);
            }
            let current = current.is_some_and(|c| std::ptr::eq(c, x));
            let forwarded = match cs.fnode().view() {
                NodeView::Ref(r) if !ctx.var_written(r.id) => {
                    ctx.fn_forward_resolutions.get(&r.id).copied()
                }
                _ => None,
            };
            match cs.resolved_apply() {
                Some(ApplyView::Lambda(g))
                    if (current || forwarded == Some(g.id()))
                        && graph.instances.contains_key(&g.instance_id()) =>
                {
                    return callees.push(g.instance_id());
                }
                Some(ApplyView::Opaque) => {
                    s.ordered = true;
                    return s.dynamic_call();
                }
                Some(ApplyView::BuiltIn(name))
                    if current
                        || cs.bound_statically()
                        || forwarded.is_some_and(|lid| {
                            lambda_def(ctx, lid).is_some_and(|d| d.is_builtin())
                        }) =>
                {
                    s.ordered |= ctx.builtin_ordered(name);
                    builtin_access(cs, ctx, detail, s);
                    if builtin_compares_places(cs, name, ctx) {
                        s.reads.refs = true;
                    }
                    if cs.arg_nodes().any(|a| a.typ().holds_abstract(&ctx.env))
                        || cs.typ().holds_abstract(&ctx.env)
                    {
                        s.hook_reads();
                    }
                    if (s.reads.all || s.writes.all || s.writes.dynamic)
                        && gxdbg_seqplan()
                    {
                        eprintln!("SEQPLAN   opaque builtin {}", cs.fnode().spec());
                    }
                    return;
                }
                _ => (),
            }
            if let NodeView::Ref(r) = cs.fnode().view()
                && let Some(ids) = graph.self_binds.get(&r.id)
                && can_use_self_bind(cs, r.id, ctx)
            {
                return callees.extend(ids.iter().copied());
            }
            if gxdbg_seqplan() {
                eprintln!(
                    "SEQPLAN   opaque call {} at {} static={} applied={}",
                    cs.spec(),
                    cs.spec().pos,
                    cs.static_target().is_some(),
                    match cs.resolved_apply() {
                        Some(ApplyView::Lambda(_)) => "lambda",
                        Some(ApplyView::BuiltIn(_)) => "builtin",
                        Some(ApplyView::Opaque) => "opaque",
                        None => "none",
                    }
                );
            }
            s.unbound |= cs.resolved_apply().is_none()
                && (cs.static_target().is_some() || current || forwarded.is_some());
            s.dynamic_call()
        }
        // a comparison, print, or map operation over an abstract value runs
        // its `#[pure]` core-trait impl, whose reads no summary holds
        _ if runs_hooks(x, ctx) => s.hook_reads(),
        _ if compares_places(x, &ctx.env) => s.reads.refs = true,
        NodeView::Bind(_)
        | NodeView::Lambda(_)
        | NodeView::Block(_)
        | NodeView::Module(_)
        | NodeView::MapQ(_)
        | NodeView::FoldQ(_)
        | NodeView::Select(_)
        | NodeView::Catch(_)
        | NodeView::SeqGuard(_)
        | NodeView::SeqAbort(_)
        | NodeView::SeqMachine(_)
        | NodeView::SeqCapture(_)
        | NodeView::Qop(_)
        | NodeView::ExplicitParens(_)
        | NodeView::ForkControl(_)
        | NodeView::TypeCast(_)
        | NodeView::StringInterpolate(_)
        | NodeView::Any(_)
        | NodeView::Never(_)
        | NodeView::Sample(_)
        | NodeView::Struct(_)
        | NodeView::StructWith(_)
        | NodeView::Tuple(_)
        | NodeView::Variant(_)
        | NodeView::Construct(_)
        | NodeView::Array(_)
        | NodeView::ListLit(_)
        | NodeView::Map(_)
        | NodeView::StructRef(_)
        | NodeView::TupleRef(_)
        | NodeView::ArrayRef(_)
        | NodeView::ArraySlice(_)
        | NodeView::MapRef(_)
        | NodeView::Add(_)
        | NodeView::Sub(_)
        | NodeView::Mul(_)
        | NodeView::Div(_)
        | NodeView::Mod(_)
        | NodeView::CheckedAdd(_)
        | NodeView::CheckedSub(_)
        | NodeView::CheckedMul(_)
        | NodeView::CheckedDiv(_)
        | NodeView::CheckedMod(_)
        | NodeView::Eq(_)
        | NodeView::Ne(_)
        | NodeView::Lt(_)
        | NodeView::Gt(_)
        | NodeView::Lte(_)
        | NodeView::Gte(_)
        | NodeView::And(_)
        | NodeView::Or(_)
        | NodeView::Not(_)
        | NodeView::Neg(_)
        | NodeView::Constant(_)
        | NodeView::TypeDef(_)
        | NodeView::Impl(_)
        | NodeView::Nop(_) => (),
    }
}

/// The summary of every instance `roots` reach: its body's reads and
/// writes joined with its callees', less its own bindings (its formals and
/// what its body binds), which only a fresh activation of it reaches,
/// except those a lambda in it captures: a closure it hands to a fresh
/// activation of itself reads the caller's.
fn instance_summaries(
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    roots: impl IntoIterator<Item = LambdaInstanceId>,
) -> LPooled<IntMap<LambdaInstanceId, Summary>> {
    let mut callees: LPooled<IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>> =
        LPooled::take();
    let mut sums: LPooled<IntMap<LambdaInstanceId, Summary>> = LPooled::take();
    let mut stack: LPooled<Vec<LambdaInstanceId>> = roots.into_iter().collect();
    while let Some(i) = stack.pop() {
        if sums.contains_key(&i) {
            continue;
        }
        let Some(g) = graph.instances.get(&i) else { continue };
        let mut s = Summary::default();
        let mut cs = SmallVec::new();
        local_summary(g.body(), None, graph, ctx, detail, &mut s, &mut cs);
        if detail == Detail::Ids {
            let mut own: LPooled<IntSet<BindId>> = LPooled::take();
            let mut refs = Refs::without_callees();
            g.body().refs(&mut refs);
            refs.with_bound(|id| {
                own.insert(id);
            });
            g.args().iter().for_each(|p| {
                p.ids(&mut |id| {
                    own.insert(id);
                })
            });
            own.iter().for_each(|id| s.forget(*id));
            fusion::for_each_node(g.body(), &mut |x| {
                lambda_captures(x, &mut s.reads, &mut |id| own.contains(&id))
            });
        }
        stack.extend(cs.iter().copied());
        sums.insert(i, s);
        callees.insert(i, cs);
    }
    for cs in callees.values_mut() {
        cs.retain(|c| sums.contains_key(c));
    }
    let components = components(&callees);
    for c in components.components.iter().rev() {
        let members = components.members(c);
        let mut acc = Summary::default();
        for i in members.iter() {
            acc.union(&sums[i]);
            for callee in callees[i].iter().filter(|c| !members.contains(c)) {
                acc.union(&sums[callee]);
            }
        }
        for i in members.iter() {
            let s = sums.get_mut(i).unwrap();
            *s = Summary::default();
            s.union(&acc);
        }
    }
    sums
}

/// A block's statements as runs for forking (`design/parallel_eval.md`
/// §3.3): `(start, end)` ranges over `children`, catches left out. A run
/// is contiguous and holds no catch, and no statement in it reads what
/// an earlier statement of the run publishes, nor shares an ordered
/// call with one. A module, trait or impl statement is a run of its own:
/// what a later statement reads of it (a core-trait method a comparison
/// dispatches to) no summary sees. A seq's abort and its machine are
/// ordered: the abort fails the machine's guards through its handler,
/// which no summary sees either.
pub(crate) fn plan_block(
    children: &[Node],
    catches: &[usize],
    module: bool,
    ctx: &CompileCtx,
) -> Box<[(u32, u32)]> {
    plan_block_explained(children, catches, module, ctx, &mut |_, _| ())
}

/// What each of `children` reads, writes and calls, its callees
/// included, over `graph`, theirs.
fn accesses<'a>(
    children: impl Iterator<Item = &'a Node>,
    graph: &StaticCallGraph<'a>,
    ctx: &CompileCtx,
    detail: Detail,
    sites: Sites,
) -> LPooled<Vec<Summary>> {
    let locals = local_summaries(children, graph, ctx, detail, sites);
    let sums = instance_summaries(
        graph,
        ctx,
        detail,
        locals.iter().flat_map(|(_, cs)| cs.iter().copied()),
    );
    with_callees(&locals, &sums)
}

/// Whether the children are a slot site's slot calls, each of which
/// counts as the instance it calls now.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Sites {
    Statements,
    Slots,
}

/// Each of `children`'s own reads, writes and calls, and its callees.
fn local_summaries<'a>(
    children: impl Iterator<Item = &'a Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    sites: Sites,
) -> LPooled<Vec<(Summary, SmallVec<[LambdaInstanceId; 4]>)>> {
    children
        .map(|n| {
            let mut s = Summary::default();
            let mut cs = SmallVec::new();
            let current = (sites == Sites::Slots).then_some(n);
            local_summary(n, current, graph, ctx, detail, &mut s, &mut cs);
            (s, cs)
        })
        .collect()
}

/// Each local summary joined with its callees' `sums`.
fn with_callees(
    locals: &[(Summary, SmallVec<[LambdaInstanceId; 4]>)],
    sums: &IntMap<LambdaInstanceId, Summary>,
) -> LPooled<Vec<Summary>> {
    locals
        .iter()
        .map(|(local, cs)| {
            let mut access = Summary::default();
            access.union(local);
            cs.iter().filter_map(|c| sums.get(c)).for_each(|sum| {
                access.union(sum);
            });
            access
        })
        .collect()
}

/// Plan each block, and decide each other fork point, the analysis
/// reached, with the whole graph in hand, once: what a fork point's
/// first update would decide from its own children misses a call to the
/// instance holding it (an activation's call to the next one is not
/// bound yet), and a warm start, whose callees are still imaged; and
/// each would walk everything below it again.
fn plan_forks(graph: &StaticCallGraph<'_>, ctx: &CompileCtx) {
    let mut cx = ForkCx::new(graph, ctx);
    for (children, catches, runs, module) in graph.blocks.iter() {
        if runs.planned.get().is_some() {
            continue;
        }
        let accesses = with_callees(
            &local_summaries(children.iter(), graph, ctx, Detail::Ids, Sites::Statements),
            cx.sums(Detail::Ids),
        );
        let plan =
            plan_runs(children, catches, *module, &accesses, &ctx.env, &mut |_, _| ());
        let _ = runs.planned.set(plan);
    }
    let mut kids: SmallVec<[&Node; 8]> = SmallVec::new();
    for (siblings, of) in graph.forks.iter() {
        kids.clear();
        of.collect(&mut kids);
        siblings.decided_by_analysis(cx.independent(&kids, Sites::Statements));
    }
}

/// The instance summaries a [`plan_forks`] computes once, at each detail
/// it needs, and each subtree's [`Shallow`] facts it needed.
struct ForkCx<'g, 'a> {
    graph: &'g StaticCallGraph<'a>,
    ctx: &'g CompileCtx,
    ids: Option<LPooled<IntMap<LambdaInstanceId, Summary>>>,
    flags: Option<LPooled<IntMap<LambdaInstanceId, Summary>>>,
    shallow: LPooled<AddrMap<Shallow>>,
}

impl<'g, 'a> ForkCx<'g, 'a> {
    fn new(graph: &'g StaticCallGraph<'a>, ctx: &'g CompileCtx) -> Self {
        Self { graph, ctx, ids: None, flags: None, shallow: LPooled::take() }
    }

    /// Every reached instance's summary at `detail`.
    fn sums(&mut self, detail: Detail) -> &IntMap<LambdaInstanceId, Summary> {
        let (graph, ctx) = (self.graph, self.ctx);
        let slot = match detail {
            Detail::Ids => &mut self.ids,
            Detail::Flags => &mut self.flags,
        };
        slot.get_or_insert_with(|| {
            instance_summaries(graph, ctx, detail, graph.instances.keys().copied())
        })
    }

    /// [`independent`] over the graph's summaries.
    fn independent(&mut self, children: &[&'a Node], sites: Sites) -> Option<bool> {
        if !two_work(children.iter().copied()) {
            return Some(true);
        }
        let current = sites == Sites::Slots;
        let shallow: SmallVec<[Shallow; 8]> =
            children.iter().map(|c| self.shallow_of(c, current)).collect();
        shallow_verdict(&shallow).unwrap_or_else(|| {
            let (graph, ctx) = (self.graph, self.ctx);
            let locals =
                local_summaries(children.iter().copied(), graph, ctx, Detail::Ids, sites);
            ids_verdict(
                children,
                &with_callees(&locals, self.sums(Detail::Ids)),
                &escaping(children.iter().copied()),
                &ctx.env,
            )
        })
    }

    /// The [`Shallow`] facts of the subtree `n`, its callees included,
    /// each subtree's once.
    fn shallow_of(&mut self, n: &'a Node, current: bool) -> Shallow {
        let key = ptr::from_ref(n) as usize;
        if !current && let Some(s) = self.shallow.get(&key) {
            return *s;
        }
        let s = crate::stack::ensure_sufficient(|| {
            let mut own = Summary::default();
            let mut callees = SmallVec::new();
            own_access(
                n,
                current.then_some(n),
                self.graph,
                self.ctx,
                Detail::Flags,
                &mut own,
                &mut callees,
            );
            let mut s = Shallow::of(&own);
            if !callees.is_empty() {
                let sums = self.sums(Detail::Flags);
                callees
                    .iter()
                    .filter_map(|c| sums.get(c))
                    .for_each(|c| s.join(Shallow::of(c)));
            }
            access_children(n, &mut |c| {
                let c = self.shallow_of(c, false);
                s.join(c)
            });
            s
        });
        if !current {
            self.shallow.insert(key, s);
        }
        s
    }
}

/// What a statement or sibling publishes for later ones to read: the
/// ids it binds, each module's signature bindings, and each reference's
/// cell, which a reference (and a moving place its path) publishes in
/// the cycle it fires for a later `*r` to read.
fn publishes(n: &Node, published: &mut Vars) {
    let mut refs = Refs::without_callees();
    n.refs(&mut refs);
    refs.with_bound(|id| {
        published.ids.insert(id);
    });
    fusion::for_each_node(n, &mut |x| match x.view() {
        NodeView::ByRef(b) => {
            published.ids.insert(b.id);
        }
        NodeView::Module(m) => m.exports(&mut |id| {
            published.ids.insert(id);
        }),
        NodeView::Bind(_)
        | NodeView::Lambda(_)
        | NodeView::Block(_)
        | NodeView::CallSite(_)
        | NodeView::MapQ(_)
        | NodeView::FoldQ(_)
        | NodeView::Select(_)
        | NodeView::Catch(_)
        | NodeView::SeqGuard(_)
        | NodeView::SeqAbort(_)
        | NodeView::SeqMachine(_)
        | NodeView::SeqCapture(_)
        | NodeView::Qop(_)
        | NodeView::ExplicitParens(_)
        | NodeView::ForkControl(_)
        | NodeView::TypeCast(_)
        | NodeView::Connect(_)
        | NodeView::ConnectDeref(_)
        | NodeView::StringInterpolate(_)
        | NodeView::Any(_)
        | NodeView::Never(_)
        | NodeView::Sample(_)
        | NodeView::Struct(_)
        | NodeView::StructWith(_)
        | NodeView::Tuple(_)
        | NodeView::Variant(_)
        | NodeView::Construct(_)
        | NodeView::Array(_)
        | NodeView::ListLit(_)
        | NodeView::Map(_)
        | NodeView::StructRef(_)
        | NodeView::TupleRef(_)
        | NodeView::ArrayRef(_)
        | NodeView::ArraySlice(_)
        | NodeView::MapRef(_)
        | NodeView::Ref(_)
        | NodeView::Deref(_)
        | NodeView::Add(_)
        | NodeView::Sub(_)
        | NodeView::Mul(_)
        | NodeView::Div(_)
        | NodeView::Mod(_)
        | NodeView::CheckedAdd(_)
        | NodeView::CheckedSub(_)
        | NodeView::CheckedMul(_)
        | NodeView::CheckedDiv(_)
        | NodeView::CheckedMod(_)
        | NodeView::Eq(_)
        | NodeView::Ne(_)
        | NodeView::Lt(_)
        | NodeView::Gt(_)
        | NodeView::Lte(_)
        | NodeView::Gte(_)
        | NodeView::And(_)
        | NodeView::Or(_)
        | NodeView::Not(_)
        | NodeView::Neg(_)
        | NodeView::Constant(_)
        | NodeView::TypeDef(_)
        | NodeView::Impl(_)
        | NodeView::Nop(_)
        | NodeView::FusedKernel(_) => (),
    });
}

// XCR gemini for gemini: [bug/critical] `escaping` only inspects `ByRef` and `Lambda`
// nodes inside the current block's `children`, missing bindings exported by a module
// (`Block { module: true }` or `NodeView::Module`) that outside code references via
// `&m::z` or captures in a closure, as well as outer bindings imported via `use
// super::z` into a dynamic module (`NodeView::Module` is ignored). Likewise,
// `hands_out_callee_binds` returns false for `NodeView::Module` even when
// `is_dynamic_module` holds, both in `makes_handles` and in the top-level walk. When an
// earlier sibling reads through `*r` or an opaque call and a later sibling publishes
// such a binding, `read_before` misses the backward dependency and forks both siblings
// in one run, diverging from serial evaluation (`interp != interp/par`) and panicking
// `GRAPHIX_PAR_AUDIT=1`. Mark all bindings of module blocks as escaping (`esc.all =
// true`), set `esc.all = true` in `escaping` on dynamic `NodeView::Module`, and return
// true for dynamic modules in `hands_out_callee_binds`. probe:
// design/review-2026-12-12/repro/c-analysis-escaping-par-divergence.gx (c-analysis-02)
// 2026-12-13 gemini: Marked module blocks and dynamic NodeView::Module as esc.all=true
// in escaping and dynamic modules true in hands_out_callee_binds; pinned in
// lang::cr_w2c::c_analysis_02_module_escaping_serializes_under_par.
/// What a read through a reference or an unresolved call may reach of
/// what `children` publish: each variable a reference names, each
/// reference's cell, and each variable a lambda captures; any other `let`
/// is named by its scope alone, which no earlier statement or sibling is
/// in.
fn escaping<'a>(children: impl Iterator<Item = &'a Node>) -> Vars {
    let mut esc = Vars::default();
    for n in children {
        fusion::for_each_node(n, &mut |x| match x.view() {
            NodeView::ByRef(b) => {
                esc.ids.insert(b.id);
                let mut refs = Refs::without_callees();
                x.refs(&mut refs);
                esc.ids.extend(refs.refed.iter().copied());
            }
            NodeView::Lambda(_) => lambda_captures(x, &mut esc, &mut |_| true),
            NodeView::Block(b) if b.module => esc.all = true,
            NodeView::Module(m) if is_dynamic_module(m) => esc.all = true,
            NodeView::Bind(_)
            | NodeView::Block(_)
            | NodeView::Module(_)
            | NodeView::CallSite(_)
            | NodeView::MapQ(_)
            | NodeView::FoldQ(_)
            | NodeView::Select(_)
            | NodeView::Catch(_)
            | NodeView::SeqGuard(_)
            | NodeView::SeqAbort(_)
            | NodeView::SeqMachine(_)
            | NodeView::SeqCapture(_)
            | NodeView::Qop(_)
            | NodeView::ExplicitParens(_)
            | NodeView::ForkControl(_)
            | NodeView::TypeCast(_)
            | NodeView::Connect(_)
            | NodeView::ConnectDeref(_)
            | NodeView::StringInterpolate(_)
            | NodeView::Any(_)
            | NodeView::Never(_)
            | NodeView::Sample(_)
            | NodeView::Struct(_)
            | NodeView::StructWith(_)
            | NodeView::Tuple(_)
            | NodeView::Variant(_)
            | NodeView::Construct(_)
            | NodeView::Array(_)
            | NodeView::ListLit(_)
            | NodeView::Map(_)
            | NodeView::StructRef(_)
            | NodeView::TupleRef(_)
            | NodeView::ArrayRef(_)
            | NodeView::ArraySlice(_)
            | NodeView::MapRef(_)
            | NodeView::Ref(_)
            | NodeView::Deref(_)
            | NodeView::Add(_)
            | NodeView::Sub(_)
            | NodeView::Mul(_)
            | NodeView::Div(_)
            | NodeView::Mod(_)
            | NodeView::CheckedAdd(_)
            | NodeView::CheckedSub(_)
            | NodeView::CheckedMul(_)
            | NodeView::CheckedDiv(_)
            | NodeView::CheckedMod(_)
            | NodeView::Eq(_)
            | NodeView::Ne(_)
            | NodeView::Lt(_)
            | NodeView::Gt(_)
            | NodeView::Lte(_)
            | NodeView::Gte(_)
            | NodeView::And(_)
            | NodeView::Or(_)
            | NodeView::Not(_)
            | NodeView::Neg(_)
            | NodeView::Constant(_)
            | NodeView::TypeDef(_)
            | NodeView::Impl(_)
            | NodeView::Nop(_)
            | NodeView::FusedKernel(_) => (),
        });
    }
    esc
}

/// Add to `vars` what the lambda `x` captures, those `keep` takes, or
/// every variable where its captures are not known yet.
fn lambda_captures(x: &Node, vars: &mut Vars, keep: &mut dyn FnMut(BindId) -> bool) {
    let NodeView::Lambda(l) = x.view() else { return };
    match l.def_value().downcast_ref::<LambdaDef>() {
        Some(def) if def.table.get().is_some() => def.captured_ids(&mut |id| {
            if keep(id) {
                vars.ids.insert(id);
            }
        }),
        _ => vars.all = true,
    }
}

/// Whether a binding a call in `n` fires (a callee's formal, `let`,
/// pattern bind or slot element) may reach a reader no name in `n`
/// shows: a callee body, a collection's callback included, that makes a
/// reference or a lambda, a builtin handed a function, reference, or
/// `Any`, or a call with no static target, whose body no walk sees.
fn hands_out_callee_binds(n: &Node, env: &Env) -> bool {
    let builtin_hands_out = |cs: &CallSite| {
        cs.args.values().filter_map(|a| a.node.as_ref()).any(|a| a.typ().reaches_out(env))
    };
    let opaque_or_builtin = |cs: &CallSite| match cs.resolved_apply() {
        None | Some(ApplyView::Opaque) => true,
        Some(ApplyView::BuiltIn(_)) => builtin_hands_out(cs),
        Some(ApplyView::Lambda(_)) => false,
    };
    let makes_handles = |body: &Node| {
        let mut any = false;
        fusion::for_each_reachable_node(body, &mut |x| {
            any |= match x.view() {
                NodeView::ByRef(_) | NodeView::Lambda(_) => true,
                NodeView::Module(m) if is_dynamic_module(m) => true,
                NodeView::CallSite(cs) => opaque_or_builtin(cs),
                NodeView::Bind(_)
                | NodeView::Block(_)
                | NodeView::Module(_)
                | NodeView::MapQ(_)
                | NodeView::FoldQ(_)
                | NodeView::Select(_)
                | NodeView::Catch(_)
                | NodeView::SeqGuard(_)
                | NodeView::SeqAbort(_)
                | NodeView::SeqMachine(_)
                | NodeView::SeqCapture(_)
                | NodeView::Qop(_)
                | NodeView::ExplicitParens(_)
                | NodeView::ForkControl(_)
                | NodeView::TypeCast(_)
                | NodeView::Connect(_)
                | NodeView::ConnectDeref(_)
                | NodeView::StringInterpolate(_)
                | NodeView::Any(_)
                | NodeView::Never(_)
                | NodeView::Sample(_)
                | NodeView::Struct(_)
                | NodeView::StructWith(_)
                | NodeView::Tuple(_)
                | NodeView::Variant(_)
                | NodeView::Construct(_)
                | NodeView::Array(_)
                | NodeView::ListLit(_)
                | NodeView::Map(_)
                | NodeView::StructRef(_)
                | NodeView::TupleRef(_)
                | NodeView::ArrayRef(_)
                | NodeView::ArraySlice(_)
                | NodeView::MapRef(_)
                | NodeView::Ref(_)
                | NodeView::Deref(_)
                | NodeView::Add(_)
                | NodeView::Sub(_)
                | NodeView::Mul(_)
                | NodeView::Div(_)
                | NodeView::Mod(_)
                | NodeView::CheckedAdd(_)
                | NodeView::CheckedSub(_)
                | NodeView::CheckedMul(_)
                | NodeView::CheckedDiv(_)
                | NodeView::CheckedMod(_)
                | NodeView::Eq(_)
                | NodeView::Ne(_)
                | NodeView::Lt(_)
                | NodeView::Gt(_)
                | NodeView::Lte(_)
                | NodeView::Gte(_)
                | NodeView::And(_)
                | NodeView::Or(_)
                | NodeView::Not(_)
                | NodeView::Neg(_)
                | NodeView::Constant(_)
                | NodeView::TypeDef(_)
                | NodeView::Impl(_)
                | NodeView::Nop(_)
                | NodeView::FusedKernel(_) => false,
            }
        });
        any
    };
    let mut any = false;
    fusion::for_each_node(n, &mut |x| match x.view() {
        NodeView::Module(m) if is_dynamic_module(m) => any = true,
        NodeView::CallSite(cs) => {
            any = any
                || match cs.resolved_apply() {
                    Some(ApplyView::Lambda(g)) => {
                        makes_handles(g.body())
                            || g.inline_callback()
                                .is_some_and(|c| makes_handles(c.body()))
                    }
                    Some(ApplyView::BuiltIn(_)) => builtin_hands_out(cs),
                    None | Some(ApplyView::Opaque) => true,
                };
        }
        _ => (),
    });
    any
}

/// Where reads made earlier meet what a later sibling, publishing
/// `publishing` and optionally handing out callee bindings (`hands_out`),
/// fires this cycle, which reaches them only next cycle: a variable they
/// name, or through a reference or an unresolved call (`None`) one in
/// `escaping` or one a call hands out.
fn read_before(
    reads: &Vars,
    publishing: &Vars,
    hands_out: bool,
    escaping: &Vars,
) -> Option<Option<BindId>> {
    let (small, large) = if reads.ids.len() <= publishing.ids.len() {
        (&reads.ids, &publishing.ids)
    } else {
        (&publishing.ids, &reads.ids)
    };
    if let Some(id) = small.iter().find(|id| large.contains(id)) {
        return Some(Some(*id));
    }
    if !reads.unknown() {
        return None;
    }
    let reached = match escaping.all {
        true => !publishing.is_empty(),
        false => publishing.ids.iter().any(|id| escaping.ids.contains(id)),
    };
    (reached || hands_out).then_some(None)
}

/// Whether siblings forked at a fork point other than a block's (a
/// constructor's fields, a call's arguments, an operator's operands, a
/// collection's slots) compute in parallel what they do in order: none
/// reads what an earlier one publishes, and no two make ordered calls.
/// A call through an application nothing names is opaque and ordered; a
/// call not bound yet (a warm start's imaged callee, a slot not prebound)
/// is too, and `None` is the answer when the children depend only through
/// one, to ask again once it is bound. A call site decides its arguments
/// again at each bind (`CallSite::clear_prepared_bind`), a collection its
/// slots once they are bound to a new callback (`update_slots`).
pub(crate) fn independent<'a>(
    children: impl Iterator<Item = &'a Node> + Clone,
    ctx: &CompileCtx,
    sites: Sites,
) -> Option<bool> {
    if !two_work(children.clone()) {
        return Some(true);
    }
    let kids: SmallVec<[&'a Node; 8]> = children.collect();
    let graph = collect_static_graph_of(kids.iter().copied());
    ForkCx::new(&graph, ctx).independent(&kids, sites)
}

/// Whether two of `children` are more than a constant or a variable
/// read, which publish nothing and call nothing: beside at most one child
/// that is, there is nothing to decide.
pub(crate) fn two_work<'a>(children: impl Iterator<Item = &'a Node>) -> bool {
    let inert = |n: &&Node| matches!(n.view(), NodeView::Constant(_) | NodeView::Ref(_));
    children.filter(|n| !inert(n)).nth(1).is_some()
}

/// What deciding siblings needs of each first: whether it reads through
/// a reference or an opaque call, makes an ordered call, calls something
/// not bound yet, or makes a reference.
#[derive(Clone, Copy, Default)]
struct Shallow {
    unknown_reads: bool,
    ordered: bool,
    unbound: bool,
    makes_ref: bool,
}

impl Shallow {
    fn of(s: &Summary) -> Self {
        Self {
            unknown_reads: s.reads.unknown(),
            ordered: s.ordered,
            unbound: s.unbound,
            makes_ref: s.makes_refs,
        }
    }

    fn join(&mut self, other: Self) {
        self.unknown_reads |= other.unknown_reads;
        self.ordered |= other.ordered;
        self.unbound |= other.unbound;
        self.makes_ref |= other.makes_ref;
    }
}

/// The verdict on siblings from their [`Shallow`] facts, or `None` when
/// it needs what they read. A sibling's lets are named by no other
/// sibling, so only a reference reaches what one publishes: with no
/// reference made before the last sibling and none read through or
/// opaque, the ordered calls decide.
fn shallow_verdict(siblings: &[Shallow]) -> Option<Option<bool>> {
    let (_, init) = siblings.split_last()?;
    if init.iter().any(|s| s.makes_ref) || siblings.iter().any(|s| s.unknown_reads) {
        return None;
    }
    let ordered = siblings.iter().filter(|s| s.ordered).nth(1).is_some();
    Some(match ordered {
        false => Some(true),
        true => unbound_or_dependent(siblings.iter().any(|s| s.unbound)),
    })
}

/// Accumulators for one run of siblings (a block's run, or the siblings of
/// another fork point), enforcing the independence rule in one place.
#[derive(Default)]
struct SiblingRun {
    published: Vars,
    reads: Vars,
    made_refs: bool,
    handed_out: bool,
    ordered: bool,
}

impl SiblingRun {
    fn reset(&mut self) {
        *self = Self::default();
    }

    /// Why a sibling cannot join this run, or `None` when it can.
    fn breaks(
        &self,
        access: &Summary,
        ordered: bool,
        publishing: &Vars,
        hands_out: bool,
        escaping: &Vars,
    ) -> Option<RunBreak> {
        let met = match access.reads.meeting(&self.published) {
            None if access.reads.unknown() && (self.made_refs || self.handed_out) => {
                Some(None)
            }
            met => met,
        };
        if let Some(id) = met {
            return Some(RunBreak::Reads(id));
        }
        if let Some(id) = read_before(&self.reads, publishing, hands_out, escaping) {
            return Some(RunBreak::ReadBefore(id));
        }
        if ordered && self.ordered {
            return Some(RunBreak::Ordered);
        }
        None
    }

    fn admit(
        &mut self,
        access: &Summary,
        ordered: bool,
        publishing: &Vars,
        hands_out: bool,
    ) {
        self.published.union(publishing);
        self.reads.union(&access.reads);
        self.made_refs |= access.makes_refs;
        self.handed_out |= hands_out;
        self.ordered |= ordered;
    }
}

/// The verdict on `children` from what each accesses.
fn ids_verdict<'a>(
    children: &[&'a Node],
    accesses: &[Summary],
    escaping: &Vars,
    env: &Env,
) -> Option<bool> {
    let any_unknown = accesses.iter().any(|a| a.reads.unknown());
    let mut run = SiblingRun::default();
    for (&n, access) in children.iter().zip(accesses.iter()) {
        let mut publishing = Vars::default();
        publishes(n, &mut publishing);
        let hands_out = any_unknown && hands_out_callee_binds(n, env);
        if run.breaks(access, access.ordered, &publishing, hands_out, escaping).is_some()
        {
            return unbound_or_dependent(accesses.iter().any(|a| a.unbound));
        }
        run.admit(access, access.ordered, &publishing, hands_out);
    }
    Some(true)
}

/// Dependent siblings, unless that rests on a call not bound yet.
fn unbound_or_dependent(unbound: bool) -> Option<bool> {
    (!unbound).then_some(false)
}

/// What a fork point other than a block's runs as siblings.
#[derive(Clone, Copy)]
enum ForkKids<'a> {
    Args(&'a CallSite),
    Nodes(&'a [Node]),
    Pair(&'a Node, &'a Node),
}

impl<'a> ForkKids<'a> {
    fn collect(&self, out: &mut SmallVec<[&'a Node; 8]>) {
        match *self {
            Self::Args(cs) => {
                out.extend(cs.args.values().filter_map(|a| a.node.as_ref()))
            }
            Self::Nodes(ns) => out.extend(ns.iter()),
            Self::Pair(l, r) => out.extend([l, r]),
        }
    }
}

/// `n` as a fork point other than a block's: its siblings verdict and
/// the children it decides it over.
fn fork_point<'a>(n: &'a Node) -> Option<(&'a Siblings, ForkKids<'a>)> {
    use NodeView as V;
    let (site, kids): (&ForkSite, _) = match n.view() {
        V::CallSite(cs) => (&cs.fork, ForkKids::Args(cs)),
        V::Struct(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::Tuple(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::Variant(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::Array(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::ListLit(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::Map(c) => (&c.fork, ForkKids::Nodes(&c.n)),
        V::StringInterpolate(c) => (&c.fork, ForkKids::Nodes(&c.args)),
        V::FusedKernel(k) => (&k.fork, ForkKids::Nodes(k.feeders())),
        v => {
            let (l, r, site) = fusion::binary_operands(&v)?;
            (site, ForkKids::Pair(l, r))
        }
    };
    Some((&site.1, kids))
}

/// Why a block plan starts a new run at a statement.
#[derive(Debug, Clone, Copy)]
pub(crate) enum RunBreak {
    /// A catch, which runs after what it covers.
    Catch,
    /// A module, trait or impl statement, or the statement after one.
    Module,
    /// It reads what an earlier statement of the run publishes: that
    /// variable, or `None` through a reference or an unresolved call.
    Reads(Option<BindId>),
    /// It publishes what an earlier statement of the run reads, which a
    /// fire reaches only next cycle: that variable, or `None` where the
    /// earlier one reads through a reference or an unresolved call.
    ReadBefore(Option<BindId>),
    /// It and an earlier statement of the run both make ordered calls.
    Ordered,
}

/// [`plan_block`], telling `explain` each statement that starts a run
/// after another, and why.
pub(crate) fn plan_block_explained(
    children: &[Node],
    catches: &[usize],
    module: bool,
    ctx: &CompileCtx,
    explain: &mut dyn FnMut(usize, RunBreak),
) -> Box<[(u32, u32)]> {
    let graph = collect_static_graph_of(children.iter());
    let accesses = accesses(children.iter(), &graph, ctx, Detail::Ids, Sites::Statements);
    plan_runs(children, catches, module, &accesses, &ctx.env, explain)
}

/// The runs of `children` given what each accesses.
fn plan_runs(
    children: &[Node],
    catches: &[usize],
    module: bool,
    accesses: &[Summary],
    env: &Env,
    explain: &mut dyn FnMut(usize, RunBreak),
) -> Box<[(u32, u32)]> {
    let mut runs: LPooled<Vec<(u32, u32)>> = LPooled::take();
    let mut start: Option<usize> = None;
    let mut escaping = escaping(children.iter());
    if module {
        escaping.all = true;
    }
    let any_unknown = accesses.iter().any(|a| a.reads.unknown());
    let mut run = SiblingRun::default();
    let mut after_module = false;
    for (i, n) in children.iter().enumerate() {
        if catches.contains(&i) {
            if let Some(a) = start.take() {
                runs.push((a as u32, i as u32));
                explain(i, RunBreak::Catch);
            }
            run.reset();
            after_module = false;
            continue;
        }
        let access = &accesses[i];
        let module = matches!(
            n.spec().kind,
            ExprKind::Module { .. } | ExprKind::Trait(_) | ExprKind::Impl(_)
        );
        let ordered = access.ordered
            || matches!(n.view(), NodeView::SeqAbort(_) | NodeView::SeqMachine(_));
        let mut publishing = Vars::default();
        publishes(n, &mut publishing);
        let hands_out = any_unknown && hands_out_callee_binds(n, env);
        let why = if start.is_none() {
            None
        } else if module || after_module {
            Some(RunBreak::Module)
        } else {
            run.breaks(access, ordered, &publishing, hands_out, &escaping)
        };
        let joins = start.is_some() && why.is_none();
        if !joins {
            if let Some(a) = start.replace(i) {
                runs.push((a as u32, i as u32));
                explain(i, why.expect("a break has a reason"));
            }
            run.reset();
        }
        run.admit(access, ordered, &publishing, hands_out);
        after_module = module;
    }
    if let Some(a) = start {
        runs.push((a as u32, children.len() as u32));
    }
    runs.drain(..).collect()
}

struct BindPurity {
    ids: SmallVec<[BindId; 2]>,
    callees: SmallVec<[LambdaInstanceId; 2]>,
    step_deps: SmallVec<[BindId; 2]>,
}

fn rhs_purity(
    rhs: &Node,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
) -> (bool, SmallVec<[LambdaInstanceId; 2]>) {
    let mut impure = false;
    let mut callees: SmallVec<[LambdaInstanceId; 2]> = SmallVec::new();
    fusion::for_each_node(rhs, &mut |n| {
        if impure {
            return;
        }
        let f = node_facts(n, ctx, OwnTargets::All, None, &mut |cs| {
            callee_facts(cs, Some(graph), ctx, &Unresolved::ASYNC, &mut |iid| {
                callees.push(iid);
            })
        });
        if !f.is_pure_function() {
            impure = true;
        }
    });
    if impure {
        callees.clear();
    }
    (impure, callees)
}

fn mark_impure_binds(
    deferred: &[BindPurity],
    facts: &InstanceFacts,
    ctx: &CompileCtx,
) -> bool {
    if deferred.is_empty() {
        return false;
    }
    let mut map = ctx.bind_reads.lock();
    let mut changed = false;
    for bp in deferred {
        let already = bp.ids.iter().all(|id| map.get(id).is_some_and(|r| r.impure));
        if already {
            continue;
        }
        let impure = bp.callees.iter().any(|c| !facts[c].is_pure_function())
            || bp.step_deps.iter().any(|dep| var_varies(*dep, &map, ctx));
        if impure {
            for &id in &bp.ids {
                if !map.get(&id).is_some_and(|r| r.impure) {
                    map.get_or_default(id).impure = true;
                    changed = true;
                }
            }
        }
    }
    changed
}

// XCR gemini for gemini: [bug/critical] `record_bind_reads` only records `BindReads` for
// `let` bindings, `select` pattern binds, and `catch` binders, omitting function formal
// parameters (bound to call-site arguments and defaults across `StaticEdge`s) and
// collection callback parameters (bound to `MapQ`/`FoldQ` sources and accumulators).
// Consequently, `close_reads` cannot follow a formal parameter back to a written
// variable passed into the function, so `plan_machines` schedules a `seq` step reading
// that formal in the same cycle as an earlier write to the argument (reading stale `0`
// instead of `42`), leaves `seqq` captures of the formal non-live, and `var_varies`
// lets a `#[pure]` closure capture a varying enclosing formal parameter (`1, 2, 3, 4`
// across cycles). Record argument-to-formal `BindReads` for each `StaticEdge` and
// collection callback parameter (marking untraced/dynamic callee formals impure) in
// `record_bind_reads`. probe:
// design/review-2026-12-12/repro/c-analysis-formal-bind-reads-seq.gx (c-analysis-05)
// 2026-12-13 gemini: Recorded argument-to-formal BindReads across StaticEdges and
// MapQ/FoldQ callback parameters (marking dynamic/untraced callees impure); pinned in
// lang::cr_w2c::c_analysis_05_formal_bind_reads_in_seq.
/// Record the direct reads and initializer purity of every unwritten binding
/// met in `graph` (`let`, `select` pattern binds, `catch` binders; static
/// callees included, excluding `seq` step binds' reads whose steps sleep once
/// passed) on [`CompileCtx::bind_reads`] so `seq`/`seqq` planning and `#[pure]`
/// close reads transitively across batches and dynamic closures.
fn merge_bind_reads(
    map: &mut TrackedMap<BindId, BindReads>,
    id: BindId,
    next: BindReads,
) {
    match map.get(&id) {
        Some(prev) => {
            let merged = prev.union(&next);
            if merged != *prev {
                map.insert(id, merged);
            }
        }
        None => {
            map.insert(id, next);
        }
    }
}

fn record_bind_reads<'a>(
    graph: &StaticCallGraph<'a>,
    ctx: &CompileCtx,
) -> LPooled<Vec<BindPurity>> {
    let mut deferred: LPooled<Vec<BindPurity>> = LPooled::take();
    if graph.binds.is_empty()
        && graph.selects.is_empty()
        && graph.catches.is_empty()
        && graph.edges.is_empty()
        && graph.instances.is_empty()
        && graph.maps.is_empty()
        && graph.folds.is_empty()
        && graph.dyn_modules.is_empty()
    {
        return deferred;
    }
    let mut step_binds: LPooled<AddrSet> = LPooled::take();
    let mut step_selects: LPooled<AddrSet> = LPooled::take();
    for (m, _) in graph.machines.iter() {
        for s in m.steps.iter() {
            for n in s.nodes.iter() {
                match n.view() {
                    NodeView::Bind(b) => {
                        step_binds.insert(b as *const Bind as usize);
                    }
                    NodeView::Select(sel) => {
                        step_selects.insert(sel as *const Select as usize);
                    }
                    _ => (),
                }
            }
        }
    }
    struct Entry<'a> {
        ids: SmallVec<[BindId; 2]>,
        rhs: &'a Node,
        s: Summary,
        cs: SmallVec<[LambdaInstanceId; 4]>,
        impure: bool,
        is_step: bool,
    }
    let mut entries: LPooled<Vec<Entry<'a>>> = LPooled::take();
    let mut has_callees = false;
    let mut push_rhs = |ids: SmallVec<[BindId; 2]>, rhs: &'a Node, is_step: bool| {
        let (impure, purity_callees) = rhs_purity(rhs, graph, ctx);
        let mut s = Summary::default();
        let mut cs = SmallVec::new();
        if !is_step {
            local_summary(rhs, None, graph, ctx, Detail::Ids, &mut s, &mut cs);
            has_callees |= !cs.is_empty();
        }
        let mut step_deps: SmallVec<[BindId; 2]> = SmallVec::new();
        if is_step && !impure {
            let mut refs = Refs::without_callees();
            rhs.refs(&mut refs);
            refs.with_external_refs(|d| {
                if !ids.contains(&d) && !step_deps.contains(&d) {
                    step_deps.push(d);
                }
            });
        }
        if !impure && (!purity_callees.is_empty() || !step_deps.is_empty()) {
            deferred.push(BindPurity {
                ids: ids.clone(),
                callees: purity_callees,
                step_deps,
            });
        }
        if !impure && (is_step || (s.reads.is_empty() && cs.is_empty())) {
            return;
        }
        entries.push(Entry { ids, rhs, s, cs, impure, is_step });
    };
    for b in graph.binds.iter() {
        let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
        b.pattern.ids(&mut |id| {
            if !ctx.var_written(id) {
                ids.push(id);
            }
        });
        if ids.is_empty() {
            continue;
        }
        let is_step = step_binds.contains(&(*b as *const Bind as usize));
        push_rhs(ids, &b.node, is_step);
    }
    for sel in graph.selects.iter() {
        let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
        for (p, _) in sel.arms.iter() {
            p.structure_predicate.ids(&mut |id| {
                if !ctx.var_written(id) && !ids.contains(&id) {
                    ids.push(id);
                }
            });
        }
        if ids.is_empty() {
            continue;
        }
        let is_step = step_selects.contains(&(*sel as *const Select as usize));
        push_rhs(ids, &sel.arg.node, is_step);
    }
    for m in graph.maps.iter() {
        let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
        for &id in m.prototype_ids() {
            if !ctx.var_written(id) {
                ids.push(id);
            }
        }
        if !ids.is_empty() {
            push_rhs(ids, &m.source, false);
        }
    }
    for f in graph.folds.iter() {
        let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
        for &id in f.prototype_elements() {
            if !ctx.var_written(id) {
                ids.push(id);
            }
        }
        if !ids.is_empty() {
            push_rhs(ids, &f.source, false);
        }
        let acc = f.prototype_acc();
        if !ctx.var_written(acc) {
            push_rhs(SmallVec::from_elem(acc, 1), &f.init, false);
            push_rhs(SmallVec::from_elem(acc, 1), &f.source, false);
            push_rhs(SmallVec::from_elem(acc, 1), &f.prototype, false);
        }
    }
    let mut targeted: LPooled<IntSet<LambdaInstanceId>> = LPooled::take();
    let mut untraced_formals: LPooled<Vec<BindId>> = LPooled::take();
    for edge in graph.edges.iter() {
        targeted.insert(edge.callee);
        let Some(g) = graph.instances.get(&edge.callee) else { continue };
        for (pat, key) in g.args().iter().zip(ArgKey::of_formals(&g.typ().args)) {
            let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
            pat.ids(&mut |id| {
                if !ctx.var_written(id) {
                    ids.push(id);
                }
            });
            if ids.is_empty() {
                continue;
            }
            match edge.site.args.get(&key).and_then(|a| a.node.as_ref()) {
                Some(arg_node) => push_rhs(ids, arg_node, false),
                None => untraced_formals.extend(ids),
            }
        }
    }
    for (iid, g) in graph.instances.iter() {
        if targeted.contains(iid) {
            continue;
        }
        for pat in g.args().iter() {
            pat.ids(&mut |id| {
                if !ctx.var_written(id) {
                    untraced_formals.push(id);
                }
            });
        }
    }
    let sums = has_callees.then(|| {
        instance_summaries(
            graph,
            ctx,
            Detail::Ids,
            entries.iter().flat_map(|e| e.cs.iter().copied()),
        )
    });
    let mut map = ctx.bind_reads.lock();
    for m in graph.dyn_modules.iter() {
        m.exports(&mut |id| {
            merge_bind_reads(
                &mut map,
                id,
                BindReads {
                    all: false,
                    refs: false,
                    impure: true,
                    dyn_export: true,
                    ids: Box::new([]),
                },
            );
        });
    }
    for id in untraced_formals.drain(..) {
        merge_bind_reads(
            &mut map,
            id,
            BindReads {
                all: true,
                refs: false,
                impure: true,
                dyn_export: false,
                ids: Box::new([]),
            },
        );
    }
    for &id in graph.catches.iter() {
        if !ctx.var_written(id) && !map.get(&id).is_some_and(|r| r.impure) {
            map.get_or_default(id).impure = true;
        }
    }
    for Entry { ids, rhs, mut s, cs, impure, is_step } in entries.drain(..) {
        if is_step {
            if impure {
                for id in ids {
                    if !map.get(&id).is_some_and(|r| r.impure) {
                        map.get_or_default(id).impure = true;
                    }
                }
            }
            continue;
        }
        if let Some(sums) = &sums {
            for c in cs.iter() {
                if let Some(csum) = sums.get(c) {
                    s.reads.union(&csum.reads);
                }
            }
        }
        if !impure && s.reads.is_empty() {
            continue;
        }
        let mut ext_refs: Option<LPooled<Vec<BindId>>> = None;
        if s.reads.all && !impure {
            let mut refs = Refs::without_callees();
            rhs.refs(&mut refs);
            let mut v: LPooled<Vec<BindId>> = LPooled::take();
            refs.with_external_refs(|d| v.push(d));
            v.sort_unstable();
            v.dedup();
            ext_refs = Some(v);
        }
        for id in ids {
            let mut dep_ids: LPooled<Vec<BindId>> = LPooled::take();
            if !s.reads.all {
                dep_ids.extend(s.reads.ids.iter().copied().filter(|d| *d != id));
                dep_ids.sort_unstable();
            } else if let Some(ext) = &ext_refs {
                dep_ids.extend(ext.iter().copied().filter(|d| *d != id));
            }
            if !impure && !s.reads.all && !s.reads.refs && dep_ids.is_empty() {
                continue;
            }
            merge_bind_reads(
                &mut map,
                id,
                BindReads {
                    all: s.reads.all,
                    refs: s.reads.refs,
                    impure,
                    dyn_export: false,
                    ids: dep_ids.drain(..).collect(),
                },
            );
        }
    }
    deferred
}

/// Close `reads` transitively over the initializers of every unwritten binding
/// it names (and interface-pair aliases of each reached binding).
fn close_reads(
    reads: &mut Vars,
    bind_reads: &TrackedMap<BindId, BindReads>,
    ctx: &CompileCtx,
) {
    if reads.all || reads.ids.is_empty() {
        return;
    }
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = reads.ids.iter().copied().collect();
    while let Some(id) = stack.pop() {
        if !seen.insert(id) {
            continue;
        }
        for alias in ctx.static_callees.variable(id) {
            if alias != id {
                reads.ids.insert(alias);
                if !seen.contains(&alias) {
                    stack.push(alias);
                }
            }
        }
        if ctx.var_written(id) {
            continue;
        }
        let Some(deps) = bind_reads.get(&id) else {
            continue;
        };
        if deps.all {
            reads.all = true;
            reads.ids.clear();
            return;
        }
        reads.refs |= deps.refs;
        for &dep in deps.ids.iter() {
            reads.ids.insert(dep);
            if !seen.contains(&dep) {
                stack.push(dep);
            }
        }
    }
}

/// Collect the captured bindings written by `<-` inside `e` (including nested
/// lambdas), resolving non-local targets against `def_env` at `scope`.
fn walk_lambda_writes(
    e: &Expr,
    def_env: &Env,
    scope: &ModPath,
    locals: &mut LPooled<Vec<ArcStr>>,
    out: &mut IntSet<BindId>,
    unresolved: &mut bool,
) {
    use ExprKind::*;
    crate::stack::ensure_sufficient(|| match &e.kind {
        Connect { name, value, deref, .. } => {
            walk_lambda_writes(value, def_env, scope, locals, out, unresolved);
            if !*deref && !is_local_name(name, locals) {
                match def_env.lookup_bind(scope, name) {
                    Ok(Some((_, bind))) => {
                        out.insert(bind.id);
                    }
                    Ok(None) | Err(_) => *unresolved = true,
                }
            }
        }
        Bind(b) => {
            if b.rec {
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                walk_lambda_writes(&b.value, def_env, scope, locals, out, unresolved);
            } else {
                walk_lambda_writes(&b.value, def_env, scope, locals, out, unresolved);
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
        }
        Block { exprs } => {
            let mark = locals.len();
            for stmt in exprs.iter() {
                walk_lambda_writes(stmt, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        Select(sel) => {
            walk_lambda_writes(&sel.arg, def_env, scope, locals, out, unresolved);
            for (pat, arm) in sel.arms.iter() {
                let mark = locals.len();
                pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                if let Some(g) = &pat.guard {
                    walk_lambda_writes(g, def_env, scope, locals, out, unresolved);
                }
                walk_lambda_writes(arm, def_env, scope, locals, out, unresolved);
                locals.truncate(mark);
            }
        }
        Catch(c) => {
            if let Some(m) = c.role.manual() {
                walk_lambda_writes(m, def_env, scope, locals, out, unresolved);
            }
            let mark = locals.len();
            locals.push(c.bind.name.clone());
            walk_lambda_writes(&c.handler, def_env, scope, locals, out, unresolved);
            if let Some(a) = c.role.action() {
                walk_lambda_writes(a, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        TryWith(t) => {
            let mark = locals.len();
            for stmt in t.body.iter() {
                walk_lambda_writes(stmt, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
            let mark = locals.len();
            locals.push(t.bind.name.clone());
            for stmt in t.handler.iter() {
                walk_lambda_writes(stmt, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        Seq(sq) => {
            if let Some(a) = &sq.abort {
                walk_lambda_writes(a, def_env, scope, locals, out, unresolved);
            }
            if let SeqKind::Queued { flush: Some(f) } = &sq.kind {
                walk_lambda_writes(f, def_env, scope, locals, out, unresolved);
            }
            let mark = locals.len();
            match &sq.trigger {
                Some(SeqTrigger::Bind(b)) => {
                    walk_lambda_writes(&b.value, def_env, scope, locals, out, unresolved);
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
                Some(SeqTrigger::Expr(t)) => {
                    walk_lambda_writes(t, def_env, scope, locals, out, unresolved);
                }
                None => (),
            }
            for stmt in sq.body.iter() {
                walk_lambda_writes(stmt, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        SeqMachine(m) => {
            walk_lambda_writes(&m.pc, def_env, scope, locals, out, unresolved);
            let mut scope_locals: SmallVec<[SmallVec<[ArcStr; 4]>; 4]> =
                SmallVec::from_elem(SmallVec::new(), m.scopes.len().max(1));
            for s in m.steps.iter() {
                let mark = locals.len();
                let mut cur = s.scope as usize;
                let mut chain: SmallVec<[usize; 4]> = SmallVec::new();
                while cur < scope_locals.len() {
                    chain.push(cur);
                    if cur == 0 {
                        break;
                    }
                    let parent = m.scopes.get(cur).copied().unwrap_or(0) as usize;
                    if parent == cur {
                        break;
                    }
                    cur = parent;
                }
                for &sc in chain.iter().rev() {
                    locals.extend(scope_locals[sc].iter().cloned());
                }
                let before_step = locals.len();
                for item in s.items.iter() {
                    walk_lambda_writes(item, def_env, scope, locals, out, unresolved);
                }
                if let Some(slot) = scope_locals.get_mut(s.scope as usize) {
                    slot.extend(locals[before_step..].iter().cloned());
                }
                locals.truncate(mark);
            }
        }
        Impl(im) => {
            let mark = locals.len();
            for m in im.methods.iter() {
                walk_lambda_writes(m, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        Trait(t) => {
            for m in t.methods.iter() {
                if let Some(d) = &m.default {
                    let mark = locals.len();
                    walk_lambda_writes(d, def_env, scope, locals, out, unresolved);
                    locals.truncate(mark);
                }
            }
        }
        Lambda(lam) => {
            let mark = locals.len();
            for arg in lam.args.iter() {
                if let Some(d) = arg.kind.default() {
                    walk_lambda_writes(d, def_env, scope, locals, out, unresolved);
                }
            }
            for arg in lam.args.iter() {
                arg.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            if let LambdaBody::Expr(body) = &lam.body {
                walk_lambda_writes(body, def_env, scope, locals, out, unresolved);
            }
            locals.truncate(mark);
        }
        Module { value, .. } => match &**value {
            ModuleKind::Dynamic { source, .. } => {
                walk_lambda_writes(source, def_env, scope, locals, out, unresolved);
            }
            ModuleKind::Resolved { exprs, .. } => {
                let mark = locals.len();
                for stmt in exprs.iter() {
                    walk_lambda_writes(stmt, def_env, scope, locals, out, unresolved);
                }
                locals.truncate(mark);
            }
            ModuleKind::Unresolved { .. } => (),
        },
        _ => e.for_each_child(&mut |c| {
            walk_lambda_writes(c, def_env, scope, locals, out, unresolved)
        }),
    })
}

/// Bindings written by `<-` inside any lambda whose module root is in `scopes`.
fn collect_lambda_writes(
    ctx: &CompileCtx,
    scopes: &AHashSet<&str>,
    out: &mut IntSet<BindId>,
) {
    if scopes.is_empty() {
        return;
    }
    let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
    let mut fallbacks: LPooled<AHashSet<&str>> = LPooled::take();
    for (_, v) in ctx.lambda_defs.iter() {
        let Some(def) = v.downcast_ref::<LambdaDef>() else { continue };
        let mod_scope = crate::mod_root(&def.scope.lexical);
        if !scopes.contains(mod_scope) {
            continue;
        }
        let Some(body) = def.origin.body_expr() else {
            continue;
        };
        let mut def_env = ctx.env.clone();
        def_env.lexical = def.env.clone();
        locals.clear();
        let mut unresolved = false;
        // XCR gemini for gemini: [bug/high] All lambda parameter defaults evaluate in
        // the enclosing scope without seeing earlier parameters (fixed in
        // `Writes::expr`), yet `collect_lambda_writes`, `walk_lambda_writes`,
        // `DefWalker`, `check_unguarded_rec_value`, and `check_core_method_body` still
        // bind each parameter's names inside the default loop instead of after walking
        // every default. An earlier parameter such as `#a = 1` therefore shadows outer
        // references and writes in a later default `#b = { a <- 99; 0 }`: `seqq` misses
        // dynamic writes and silently returns stale captures (`[0, 0]` instead of `[99,
        // 99]`), `let rec f = |#f = 0, #b = f(0), z: i64| ...` bypasses the
        // unguarded-recursion check and passes `--expand`, and `impl Eq` with shadowed
        // self-recursion bypasses `check_core_method_body` and hits the activation
        // budget. Split the parameter loop into two passes across all five walkers:
        // walk every `arg.kind.default()` first, then bind/remove every `arg.pattern`'s
        // names before walking the body. probe:
        // design/review-2026-12-12/repro/x-xcr-data-nodes-lambda-default-shadowing.gx
        // (x-xcr-data-nodes-06)
        // 2026-12-13 gemini: Split lambda parameter loops into defaults-first then
        // bind/remove names across collect_lambda_writes, walk_lambda_writes,
        // DefWalker, check_unguarded_rec_value, and check_core_method_body; pinned in
        // lang::cr_w2c::x_xcr_data_nodes_06_*.
        for arg in def.argspec.iter() {
            if let Some(d) = arg.kind.default() {
                walk_lambda_writes(
                    d,
                    &def_env,
                    &def.scope.lexical,
                    &mut locals,
                    out,
                    &mut unresolved,
                );
            }
        }
        for arg in def.argspec.iter() {
            arg.pattern.with_names(&mut |n| locals.push(n.clone()));
        }
        walk_lambda_writes(
            body,
            &def_env,
            &def.scope.lexical,
            &mut locals,
            out,
            &mut unresolved,
        );
        if unresolved {
            fallbacks.insert(mod_scope);
        }
    }
    if !fallbacks.is_empty() {
        for &id in ctx.connect_targets.iter() {
            if let Some(b) = ctx.env.by_id.get(&id)
                && fallbacks.contains(crate::mod_root(&b.scope))
            {
                out.insert(id);
            }
        }
    }
    ctx.static_callees.add_joined(out);
}

/// Decide each seq machine's step boundaries: a step enters in the cycle
/// its predecessor completes unless it reads (directly or through an
/// unwritten derived binding) or writes a variable a write since the last
/// next-cycle boundary is still carrying there
/// (`design/dependency_summaries.md` §3), both bindings of an interface
/// pair being one variable. A `seqq` capture whose transitive read closure
/// meets the machine's writes is live (§4).
fn plan_machines(graph: &StaticCallGraph<'_>, ctx: &CompileCtx) {
    let StaticCallGraph { machines, captures, .. } = graph;
    if machines.is_empty() {
        return;
    }
    let _profile = profile::phase(Phase::SeqPlan);
    let steps: LPooled<Vec<SmallVec<[(Summary, SmallVec<[LambdaInstanceId; 4]>); 8]>>> =
        machines
            .iter()
            .map(|(m, _)| {
                m.steps
                    .iter()
                    .map(|s| {
                        let mut sum = Summary::default();
                        let mut cs = SmallVec::new();
                        s.nodes.iter().for_each(|n| {
                            local_summary(
                                n,
                                None,
                                graph,
                                ctx,
                                Detail::Ids,
                                &mut sum,
                                &mut cs,
                            )
                        });
                        (sum, cs)
                    })
                    .collect()
            })
            .collect();
    let sums = instance_summaries(
        graph,
        ctx,
        Detail::Ids,
        steps.iter().flat_map(|m| m.iter().flat_map(|(_, cs)| cs.iter().copied())),
    );
    let bind_reads = ctx.bind_reads.lock();
    for ((m, holder), local) in machines.iter().zip(steps.iter()) {
        let mut access: SmallVec<[Summary; 8]> = local
            .iter()
            .map(|(local, cs)| {
                let mut s = Summary::default();
                s.union(local);
                cs.iter().filter_map(|c| sums.get(c)).for_each(|c| {
                    s.union(c);
                });
                s.reads.ids.remove(&m.pc_id);
                s.writes.ids.remove(&m.pc_id);
                // a write to either binding of an interface pair is to both
                ctx.static_callees.add_joined(&mut s.writes.ids);
                s
            })
            .collect();
        if let Some(caps) = captures.get(&(m.id, *holder)) {
            let mut written = Vars::default();
            access.iter().for_each(|s| {
                written.union(&s.writes);
            });
            let closures: SmallVec<[Vars; 4]> = caps
                .iter()
                .map(|(_, c)| {
                    let mut cl = Vars::default();
                    cl.ids.insert(c.live_id);
                    close_reads(&mut cl, &bind_reads, ctx);
                    cl
                })
                .collect();
            let mut effective_ids: LPooled<IntSet<BindId>> = LPooled::take();
            if !written.all {
                effective_ids.extend(written.ids.iter().copied());
                // XCR gemini for gemini: [bug/high] When a `seqq` step makes an untraced
                // call (`written.dynamic` without `written.all`), `plan_machines`
                // narrows capture liveness by scanning only bindings already in
                // `ctx.connect_targets` and lambdas already in `ctx.lambda_defs`.
                // Because a dynamic module's body has not compiled yet when an
                // enclosing `seqq` is planned, its `sig` `val` exports (`m::x`) are
                // absent from `ctx.connect_targets` and its setters (`m::set`) are
                // absent from `ctx.lambda_defs`, leaving `m::x`'s `SeqCapture`
                // permanently non-live so `seqq go { m::set(42); m::x }` returns stale
                // `0` instead of `42` (whereas `seq` returns `42`). Track
                // dynamic-module `val` exports (and scopes whose lambdas may load at
                // run time) so `plan_machines` marks any `SeqCapture` whose
                // `close_reads` closure reaches a dynamic-module `val` export as live
                // whenever `written.dynamic` is set. probe:
                // design/review-2026-12-12/repro/c-analysis-seqq-dynmod-capture-live.gx
                // (c-analysis-06)
                // 2026-12-13 gemini: Tracked dyn_export bit on BindReads so
                // plan_machines marks SeqCaptures reaching dynamic module val exports
                // live whenever written.dynamic is set; pinned in
                // lang::cr_w2c::c_analysis_06_seqq_dynmod_capture_live.
                if written.dynamic {
                    let mut scopes: LPooled<AHashSet<&str>> = LPooled::take();
                    let any_unknown = closures.iter().any(|cl| cl.all || cl.refs);
                    if any_unknown {
                        for &id in ctx.connect_targets.iter() {
                            if let Some(b) = ctx.env.by_id.get(&id) {
                                scopes.insert(crate::mod_root(&b.scope));
                            }
                        }
                        for (id, br) in bind_reads.iter() {
                            if br.dyn_export {
                                effective_ids.insert(*id);
                            }
                        }
                        if !graph.dyn_modules.is_empty() {
                            for (id, b) in ctx.env.by_id.iter() {
                                if graph.dyn_modules.iter().any(|m| m.sig_may_import(b)) {
                                    effective_ids.insert(*id);
                                }
                            }
                        }
                    } else {
                        for cl in closures.iter() {
                            for &id in cl.ids.iter() {
                                if bind_reads.get(&id).is_some_and(|r| r.dyn_export) {
                                    effective_ids.insert(id);
                                }
                                if let Some(b) = ctx.env.by_id.get(&id) {
                                    if ctx.var_written(id) {
                                        scopes.insert(crate::mod_root(&b.scope));
                                    }
                                    if graph
                                        .dyn_modules
                                        .iter()
                                        .any(|m| m.sig_may_import(b))
                                    {
                                        effective_ids.insert(id);
                                    }
                                }
                            }
                        }
                    }
                    collect_lambda_writes(ctx, &scopes, &mut effective_ids);
                }
            }
            for ((id, c), cl) in caps.iter().zip(closures.iter()) {
                let live = written.all
                    || (!effective_ids.is_empty()
                        && (cl.all
                            || cl.refs
                            || cl.ids.iter().any(|dep| effective_ids.contains(dep))));
                c.is_live.store(live, Ordering::Relaxed);
                if live {
                    for a in access.iter_mut().filter(|a| a.reads.ids.contains(id)) {
                        a.reads.ids.insert(c.live_id);
                    }
                }
            }
        }
        for a in access.iter_mut() {
            close_reads(&mut a.reads, &bind_reads, ctx);
        }
        let mut pending: SmallVec<[Vars; 8]> =
            (0..access.len()).map(|_| Vars::default()).collect();
        for (k, s) in m.steps.iter().enumerate() {
            let same = match s.next {
                Some(n) if n > k => {
                    let mut out = Vars::default();
                    out.union(&pending[k]);
                    out.union(&access[k].writes);
                    let same = out.meeting(&access[n].reads).is_none()
                        && out.meeting(&access[n].writes).is_none()
                        && !m.steps[n].awaits();
                    if same {
                        pending[n].union(&out);
                    }
                    same
                }
                _ => false,
            };
            s.same_cycle.store(same, Ordering::Relaxed);
        }
        if m.expand {
            println!("// seq at {} steps: {}\n", m.spec().pos, m.plan());
        }
        if gxdbg_seqplan() {
            eprintln!("SEQPLAN {} {}", m.spec().pos, m.plan());
            for (k, a) in access.iter().enumerate() {
                eprintln!(
                    "SEQPLAN   S{k} reads {} writes {}",
                    if a.reads.all {
                        "all".into()
                    } else {
                        format!("{:?} refs {}", a.reads.ids, a.reads.refs)
                    },
                    if a.writes.all {
                        "all".into()
                    } else {
                        format!(
                            "{:?} refs {} dyn {}",
                            a.writes.ids, a.writes.refs, a.writes.dynamic
                        )
                    },
                );
            }
            for (_, c) in captures.get(&(m.id, *holder)).into_iter().flatten() {
                eprintln!(
                    "SEQPLAN   capture {:?} live {}",
                    c.live_id,
                    c.is_live.load(Ordering::Relaxed)
                );
            }
        }
    }
}

/// Whether `n` is work to run beside something else: not a constant, a
/// variable read, a function literal or a declaration.
fn is_work(n: &Node) -> bool {
    let n = match n.view() {
        NodeView::Bind(b) => &b.node,
        _ => n,
    };
    !matches!(
        n.view(),
        NodeView::Constant(_)
            | NodeView::Ref(_)
            | NodeView::Lambda(_)
            | NodeView::TypeDef(_)
            | NodeView::Nop(_)
    )
}

/// Whether a fork point's siblings fork: two of them are work, and they
/// are [`independent`].
fn forks_two<'a>(siblings: &Siblings, of: ForkKids<'a>, ctx: &CompileCtx) -> bool {
    let mut kids: SmallVec<[&Node; 8]> = SmallVec::new();
    of.collect(&mut kids);
    kids.iter().filter(|n| is_work(n)).nth(1).is_some()
        && match siblings.decided() {
            true => siblings.independent(),
            false => {
                independent(kids.iter().copied(), ctx, Sites::Statements) == Some(true)
            }
        }
}

/// Whether a run of `runs` over `children` holds two statements that
/// are work.
fn runs_fork(children: &[Node], runs: &[(u32, u32)]) -> bool {
    runs.iter()
        .any(|&(a, z)| (a..z).filter(|i| is_work(&children[*i as usize])).count() >= 2)
}

/// The collection loop `n` is, or the one its call runs.
fn collection_of(n: &Node) -> Option<&MapQBase> {
    match n.view() {
        NodeView::MapQ(m) => Some(m),
        NodeView::CallSite(cs) => match cs.resolved_apply() {
            Some(ApplyView::Lambda(g)) => match g.body().view() {
                NodeView::MapQ(m) => Some(m),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

/// Whether a collection's slots may fork: two of them, which call one
/// callback, are not known dependent.
fn slots_fork(m: &MapQBase, ctx: &CompileCtx) -> bool {
    let slot = &m.prototype;
    independent([slot, slot].into_iter(), ctx, Sites::Slots) != Some(false)
}

/// `#[parallel]`'s assertion: something within `node`, callees excluded,
/// can run beside something else. A block (the decorated expression, or
/// a `let`'s value) needs a run of two statements, and the error names
/// why its first break was made; anything else needs a fork point with
/// two children that are more than a constant or a variable read.
pub(crate) fn check_parallel(spec: &Expr, node: &Node, ctx: &CompileCtx) -> Result<()> {
    let mut target = node;
    loop {
        target = match target.view() {
            NodeView::Bind(b) => &b.node,
            NodeView::ExplicitParens(p) => &p.n,
            _ => break,
        }
    }
    if let NodeView::Block(b) = target.view() {
        if b.runs.planned.get().is_some_and(|runs| runs_fork(&b.children, runs)) {
            return Ok(());
        }
        let mut first: Option<(usize, RunBreak)> = None;
        let runs = plan_block_explained(
            &b.children,
            &b.catches,
            b.module,
            ctx,
            &mut |i, why| {
                first.get_or_insert((i, why));
            },
        );
        if runs_fork(&b.children, &runs) {
            return Ok(());
        }
        let Some((i, why)) = first else {
            crate::bailat!(
                spec,
                "#[parallel] has nothing to run in parallel: one statement"
            )
        };
        let reason: CompactString = match why {
            RunBreak::Reads(Some(id)) => {
                let name = ctx.env.by_id.get(&id).map(|b| b.name.clone());
                let name = name.as_deref().unwrap_or("a variable");
                format_compact!("reads `{name}`, which an earlier statement publishes")
            }
            RunBreak::Reads(None) => {
                "reads through a reference or a call the compiler cannot resolve".into()
            }
            RunBreak::ReadBefore(Some(id)) => {
                let name = ctx.env.by_id.get(&id).map(|b| b.name.clone());
                let name = name.as_deref().unwrap_or("a variable");
                format_compact!("publishes `{name}`, which an earlier statement reads")
            }
            RunBreak::ReadBefore(None) => "publishes what an earlier statement may read \
                 through a reference or a call the compiler cannot resolve"
                .into(),
            RunBreak::Ordered => "makes an ordered call after another one".into(),
            RunBreak::Module => "is, or follows, a module, trait or impl".into(),
            RunBreak::Catch => "is a catch, which runs after what it covers".into(),
        };
        crate::bailat!(
            spec,
            "#[parallel] has nothing to run in parallel: statement {} {reason}",
            i + 1
        )
    }
    let mut forks = false;
    fusion::for_each_node(target, &mut |n| {
        forks = forks
            || collection_of(n).is_some_and(|m| slots_fork(m, ctx))
            || match n.view() {
                NodeView::Block(b) => match b.runs.planned.get() {
                    Some(runs) => runs_fork(&b.children, runs),
                    None => runs_fork(
                        &b.children,
                        &plan_block(&b.children, &b.catches, b.module, ctx),
                    ),
                },
                _ => fork_point(n)
                    .is_some_and(|(siblings, of)| forks_two(siblings, of, ctx)),
            }
    });
    if !forks {
        crate::bailat!(spec, "#[parallel] has nothing to run in parallel")
    }
    Ok(())
}
