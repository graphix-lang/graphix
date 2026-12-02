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
    LambdaId, LambdaInstanceId, Node, NodeView, Refs, Update,
    cost::{ForkSite, Siblings},
    dbgenv::{gxdbg_effect, gxdbg_seqplan},
    effects::{LambdaFacts, NoLoop, RecursionKind},
    env::Env,
    expr::{
        At, BinOp, CatchRole, Expr, ExprKind, LambdaBody, ModPath, ModuleKind, NOP,
        StructurePattern,
    },
    fusion::{self, lowering},
    node::{
        Runs,
        callsite::{ArgKey, CallSite, lambda_literal},
        collection::{CollectionIntrinsic, Flavor, MapQBase},
        fork_control::{ForkControl, ForkKind},
        lambda::{DefBody, DefOrigin, GXLambda, LambdaDef, ParamCalls, SelfCall},
        module::Module,
        op::compared_refs,
        seq_machine::{SeqCapture, SeqMachine},
    },
    profile::{self, Phase},
    typ::{FnType, Type},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::OnceCell, collections::hash_map::Entry, ptr, sync::atomic::Ordering};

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
    /// with their runs to plan.
    blocks: LPooled<Vec<(&'a [Node], &'a [usize], &'a Runs)>>,
    /// The `#[parallel]` sites.
    parallels: LPooled<Vec<&'a ForkControl>>,
    /// Fork points other than blocks whose siblings nothing decided yet.
    forks: LPooled<Vec<(&'a Siblings, ForkKids<'a>)>>,
    captures: LPooled<
        AHashMap<(crate::expr::ExprId, Holder), SmallVec<[(BindId, &'a SeqCapture); 4]>>,
    >,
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
            parallels: LPooled::take(),
            forks: LPooled::take(),
            captures: LPooled::take(),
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
                    return graph.blocks.push((&b.children, &b.catches, &b.runs));
                }
                NodeView::Module(m) if m.nodes.len() > 1 => {
                    return graph.blocks.push((&m.nodes, &m.catches, &m.runs));
                }
                NodeView::ForkControl(f) if matches!(f.kind, ForkKind::Parallel(_)) => {
                    return graph.parallels.push(f);
                }
                NodeView::Bind(b) => {
                    if let NodeView::SeqCapture(c) = b.node.view()
                        && let Some(id) = b.pattern.single_bind_id()
                    {
                        graph
                            .captures
                            .entry((c.machine, caller))
                            .or_default()
                            .push((id, c))
                    }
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
        let Some(p) = pending
            .iter_mut()
            .find(|p| p.id == a.id && p.kind == DefAssertionKind::TailLoop)
        else {
            return;
        };
        if !p.said {
            p.said = true;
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
    let facts = infer_effects(&graph, ctx);
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    for f in graph.parallels.iter() {
        check_parallel(&f.spec, &f.n, ctx)?
    }
    // An assertion whose definition is not yet reached stays pending
    // for a later compile or a runtime bind.
    let mut due = TailLoops::default();
    check_def_assertions(&graph, ctx, &mut due)?;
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
        None => due.unbuilt(g.body()),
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
            NodeView::FusedKernel(k) => {
                callees.extend(k.feeders().iter().map(|f| (f, by)))
            }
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
    if let Some(sb) = self_bind {
        graph.add_self_bind(sb, g.instance_id());
    }
    let facts = infer_effects(&graph, ctx);
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    let parallels =
        graph.parallels.iter().try_for_each(|f| check_parallel(&f.spec, &f.n, ctx));
    let mut due = TailLoops::default();
    if let Err(e) = parallels.and_then(|()| check_def_assertions(&graph, ctx, &mut due)) {
        crate::node::error::report_failure!(&format_compact!("{e:#}"));
    }
    due
}

/// Check every pending assertion whose definition this analysis
/// reached, retiring a passed `#[async]`, which no later instance undoes.
/// A passed `#[tail_recursive]` is `due`, and stays as the loops the
/// instances later analyses reach owe (`TailLoop`), its definition's check
/// not run again. Stops at the first failure.
fn check_def_assertions(
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    due: &mut TailLoops,
) -> Result<()> {
    let mut pending = ctx.def_assertions.lock();
    if pending.is_empty() {
        return Ok(());
    }
    let covered: LPooled<IntSet<LambdaId>> =
        graph.instances.values().map(|g| g.id()).collect();
    let mut i = 0;
    while i < pending.len() {
        let Some(d) = lambda_def(ctx, pending[i].id).filter(|d| covered.contains(&d.id))
        else {
            i += 1;
            continue;
        };
        if let Some(msg) = assertion_failure(pending[i].kind, d) {
            // CR claude for claude: [bug/medium] A failed assertion is removed as its
            // refusal is returned, and nothing puts it back (Saved leaves
            // def_assertions out), so a definition's assertion is enforced once: the
            // next input, or the next dynamic module load, that calls the same function
            // is accepted and runs it. `#[tail_recursive] let rec g = ..` with a
            // non-tail self-call refuses the first load of `let v = g(3)` and loads
            // `let v = g(4)`; at the REPL the second `g(3)` prints 3, and #[sync] and
            // #[pure] behave alike. Leave the assertion pending when its check fails
            // (take the error's site from `pending[i].spec`), and have
            // analyze_bound_callee set `said` so a run-time bind still reports once.
            // probe:
            // design/review-2026-11-16/repro/c-lib-def-assertion-enforced-once.gx
            // (c-lib-02)
            let a = pending.remove(i);
            return Err(anyhow!("{msg}").at(&a.spec));
        }
        let a = &mut pending[i];
        if a.kind == DefAssertionKind::Pure && !a.said && def_facts(d).io {
            a.said = true;
            let (pos, end) = (a.spec.pos, a.spec.end.0);
            ctx.env.warn(
                a.flags,
                &a.spec,
                pos,
                end,
                "#[pure]: this function prints with `dbg`, and it may run more often \
                 than the program reads its result (a comparison, a sort, a map \
                 lookup, a kernel recomputing), as many times as each engine needs",
            )?;
        }

        // an instance a later analysis reaches can still make the
        // function async, or build no loop
        match pending[i].kind {
            DefAssertionKind::Sync | DefAssertionKind::Pure => i += 1,
            DefAssertionKind::TailRecursive | DefAssertionKind::TailLoop => {
                pending[i].kind = DefAssertionKind::TailLoop;
                due.owe(&pending[i], graph);
                i += 1
            }
            DefAssertionKind::Async => drop(pending.remove(i)),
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

pub(crate) fn assertion_failure(
    kind: DefAssertionKind,
    d: &LambdaDef,
) -> Option<CompactString> {
    let effect = d.facts.lock().effect;
    let said = |s: &str| Some(CompactString::from(s));
    match kind {
        DefAssertionKind::Pure => (!def_facts(d).is_pure_function()).then(|| {
            CompactString::from(
                "#[pure]: this function is not a pure function of its arguments — its \
                 body holds state (a stateful builtin such as `count`, a `<-` to one \
                 of its own bindings), acts on the world (an Io builtin such as \
                 `println`; `dbg` is allowed), raises to a handler or writes a binding \
                 it does not own, is async, or reaches such a callee",
            )
        }),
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
            RecursionKind::TailCalls if !def_facts(d).is_pure() => said(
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
    for (iid, g) in graph.instances.iter() {
        let b = body_facts(g, graph, ctx);
        for callee in b.callees.iter() {
            callers.entry(*callee).or_default().push(*iid);
        }
        bodies.insert(*iid, b);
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
        if let Some(d) = lambda_def(ctx, b.lambda) {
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
fn body_facts(g: &GXLambda, graph: &StaticCallGraph<'_>, ctx: &CompileCtx) -> BodyFacts {
    let mut callees = SmallVec::new();
    let known = walk_body(g, &mut |cs| {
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
    let unresolved = Unresolved { params: &own, facts: LambdaFacts::ASYNC };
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
    let facts = walk_body(g, &mut |cs| match cs.fnode().view() {
        NodeView::Ref(r) if param(r.id, &mut calls) => LambdaFacts::PURE,
        // a trait method resolves by its receiver at typecheck1
        NodeView::Ref(r) if ctx.env.trait_methods.contains_key(&r.id) => {
            LambdaFacts::PURE
        }
        _ if recursive(cs) => LambdaFacts::PURE,
        _ => {
            if calls_builtin(cs, ctx) {
                for a in cs.arg_nodes() {
                    if let NodeView::Ref(r) = a.view()
                        && a.typ().is_function(&ctx.env)
                    {
                        param(r.id, &mut calls);
                    }
                }
            }
            // CR claude for claude: [bug/medium] c-lambda-04 variant: a call to a local
            // lambda adds that lambda's facts but not the fn parameters it calls (its
            // `param_calls.captured`). So a callback that reaches the enclosing
            // definition's parameter through another local lambda records no call of
            // it, and callback_facts finds the callback pure. `#[sync]` then passes on
            // `|f, v| { let k = |y| f(y); let g = |x| k(x); filter(v, g) }` and on
            // `filter(v, |x| { let k = |y| f(y); k(x) })` when `f` is async. `filter(v,
            // |x| f(x))` and a direct `k(v)` are refused. When callee_def resolves to a
            // source definition, merge its `param_calls.captured` into `calls.captured`
            // here. probe:
            // design/review-2026-11-16/repro/x-rerun-6-sync-callback-via-local-callee.gx
            // (x-rerun-6-02)
            callee_facts(cs, None, ctx, &unresolved, &mut |_| ())
        }
    });
    (facts, calls)
}

/// Each call a body makes, nested lambda bodies excluded.
pub(crate) fn for_each_call(g: &GXLambda, f: &mut dyn FnMut(&CallSite)) {
    walk_body(g, &mut |cs| {
        f(cs);
        LambdaFacts::PURE
    });
}

/// One body's facts, nested lambda bodies excluded, a call's from
/// `call`. A `<-` counts as state only when its target is one of the
/// body's own bindings.
fn walk_body(
    g: &GXLambda,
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
                refs.with_bound(|id| {
                    local.insert(id);
                });
                local
            })
            .contains(&id)
    };
    let mut known = LambdaFacts::PURE;
    fusion::for_each_node(body, &mut |n| {
        let e = node_facts(n, OwnTargets::Bound(&is_local), call);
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
    own: OwnTargets,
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
        NodeView::ConnectDeref(_) => LambdaFacts::STATEFUL,
        // a body's raise goes to its caller's handler, which only a call knows
        NodeView::Qop(q) => match own {
            _ if !q.raises() => LambdaFacts::PURE,
            OwnTargets::Bound(_) => LambdaFacts::EVENT,
            OwnTargets::All if q.handler().is_some() => LambdaFacts::EVENT,
            OwnTargets::All => LambdaFacts::PURE,
        },
        NodeView::Module(m) if is_dynamic_module(m) => LambdaFacts::ASYNC,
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
        | NodeView::Lambda(_)
        | NodeView::Ref(_)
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
    let facts = callee_own_facts(cs, graph, ctx, unresolved.facts, pending);
    match calls_builtin(cs, ctx) {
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
            s.opaque();
            return;
        };
        let inst = n.typ().with_deref(|t| match t {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        });
        let cb_ft = inst.as_deref().unwrap_or(&def.typ);
        if cb_ft.rtype.reaches_out(env) || def.typ.rtype.reaches_out(env) {
            s.opaque();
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
        DefOrigin::Runtime | DefOrigin::Source { body: DefBody::Collection(_), .. } => {
            s.opaque();
        }
        DefOrigin::Source { body: DefBody::BuiltIn(bname), .. } => {
            s.ordered |= ctx.builtin_ordered(bname);
            let reaches = ft.rtype.reaches_out(env)
                || ft.args.iter().any(|a| formal_reaches(ft, &a.typ, env))
                || ft.vargs.as_ref().is_some_and(|t| formal_reaches(ft, t, env));
            if reaches || may_abstract {
                s.opaque();
            }
        }
        DefOrigin::Source { body: DefBody::Expr(body), .. } => {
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
                arg.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            walker.walk(body, &mut locals, s);
            if walker.saw_hook_op && walker.may_abstract {
                s.opaque();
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
            | SeqCapture(_) => s.opaque(),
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
            Construct { .. } | TypeCast { .. } => {
                self.may_abstract = true;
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
            LambdaBody::Builtin(_) => s.opaque(),
            LambdaBody::Expr(lbody) => {
                let mark = locals.len();
                for arg in lam.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        self.walk(d, locals, s);
                    }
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
            ExprKind::Builtin(_) => s.opaque(),
            ExprKind::Ref { name } if !is_local_name(name, locals) => {
                let Ok(Some((_, bind))) = self.env.lookup_bind(&self.scope, name) else {
                    s.opaque();
                    return;
                };
                if self.detail == Detail::Ids {
                    s.reads.ids.insert(bind.id);
                }
                if self.ctx.env.trait_methods.contains_key(&bind.id)
                    || self.ctx.var_written(bind.id)
                {
                    s.opaque();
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
                    s.opaque();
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
                    DefOrigin::Runtime => s.opaque(),
                    DefOrigin::Source { body: DefBody::BuiltIn(bname), .. } => {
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
                        });
                        if reaches || hooks {
                            s.opaque();
                        }
                    }
                    DefOrigin::Source { body: DefBody::Expr(_), .. } => {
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
                        body: DefBody::Collection(intrinsic), ..
                    } => {
                        if matches!(intrinsic, CollectionIntrinsic::Map(_, Flavor::CMap))
                        {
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
                                        None => s.opaque(),
                                    }
                                }
                                _ => s.opaque(),
                            }
                        }
                    }
                }
            }
            _ => {
                self.walk(f, locals, s);
                s.opaque();
            }
        }
    }
}

/// The facts of the functions a builtin call is handed: each argument of
/// function type, by the definition it is, else `unresolved`'s.
fn callback_facts(
    cs: &CallSite,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    // a definition handed over: its own facts, joined with those of the
    // function parameters its body calls, which its check left open
    let of_def = |d: &LambdaDef| -> LambdaFacts {
        let calls = d.param_calls.lock();
        // the builtin supplies the definition's own parameters from data;
        // an enclosing definition's resolve per instance, or are its
        // caller's to judge
        let captured = |id: &BindId| match (unresolved.params)(*id) {
            true => LambdaFacts::PURE,
            false if ctx.var_written(*id) => unresolved.facts,
            false => ctx
                .fn_forward_resolutions
                .get(id)
                .and_then(|lid| lambda_def(ctx, *lid))
                .map_or(unresolved.facts, def_facts),
        };
        let own = match calls.own {
            true => LambdaFacts::ASYNC,
            false => LambdaFacts::PURE,
        };
        let base = def_facts(d).join(own);
        calls.captured.iter().map(captured).fold(base, |a, f| a.join(f))
    };
    let function = |n: &Node| -> LambdaFacts {
        match n.view() {
            NodeView::Ref(r) if (unresolved.params)(r.id) => LambdaFacts::PURE,
            _ => handed_def(n, ctx).map_or(unresolved.facts, of_def),
        }
    };
    cs.args
        .values()
        .filter_map(|a| a.node.as_ref())
        .filter(|n| n.typ().with_deref(|t| matches!(t, Some(Type::Fn(_)))))
        .fold(LambdaFacts::PURE, |acc, n| acc.join(function(n)))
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
    unresolved: LambdaFacts,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    let of_def = |lid: LambdaId| -> LambdaFacts {
        lambda_def(ctx, lid).map(def_facts).unwrap_or(unresolved)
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
    if let NodeView::Ref(r) = cs.fnode().view() {
        if let Some(ids) = graph.and_then(|graph| graph.self_binds.get(&r.id)) {
            ids.iter().for_each(|iid| pending(*iid));
            return LambdaFacts::PURE;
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
                return ctx.builtin_effect(info.name.as_str()).facts();
            }
        }
    }
    if gxdbg_effect() {
        eprintln!("EFFECT-ASYNC-FALLBACK cs={}", cs.fnode().spec());
    }
    unresolved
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
                for feeder in k.feeders() {
                    arm_sleeps(ctx, feeder, &mut *sleeps)
                }
            }
            _ => {
                let facts = node_facts(n, OwnTargets::All, &mut |cs| {
                    callee_facts(cs, None, ctx, &Unresolved::ASYNC, &mut |_| ())
                });
                *sleeps = facts.sleeps() || calls_recursive(n, ctx);
            }
        }
    });
}

/// Variables named by id, those some reference points to (`refs`), or
/// every variable (`all`) (`design/dependency_summaries.md` §2).
#[derive(Default)]
struct Vars {
    all: bool,
    refs: bool,
    ids: LPooled<IntSet<BindId>>,
}

impl Vars {
    fn is_empty(&self) -> bool {
        !self.all && !self.refs && self.ids.is_empty()
    }

    fn unknown(&self) -> bool {
        self.all || self.refs
    }

    /// Whether `id` may be among these; a reference's target is not
    /// counted, a `seqq` capture of it keeping its queued value.
    fn names(&self, id: &BindId) -> bool {
        self.all || self.ids.contains(id)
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
        let n = self.ids.len();
        self.ids.extend(other.ids.iter().copied());
        refs || self.ids.len() != n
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

/// Whether `n` itself may run a core-trait impl (`Eq`, `Ord`,
/// `Display`): a comparison or a print of a value that can hold an
/// abstract one, or a kernel whose region holds one.
// CR claude for claude: [bug/medium] Only the six comparison operators, a string
// interpolation and a kernel count as running a core-trait impl. A builtin handed a
// value holding an abstract (`array::sort`) and a map literal keyed by one run the same
// `Ord`/`Eq` impls, whose reads no summary holds, and are summarised as reading nothing
// unknown: `(mk(1), array::sort([C(a + 10), ..]))` forks and the forked sort orders by
// what the impl read the cycle before, where the same tuple over `C(a + 10) < C(1)`
// stays in order. Under `Auto` the map-literal form answers differently from run to
// run. Make a builtin call with an argument whose type holds an abstract, and a map
// literal or lookup keyed by one, opaque here as the operators are. probe:
// design/review-2026-11-16/repro/c-analysis-branch-fork-builtin-hook-reads.gx
// (c-analysis-branch-02)
fn runs_hooks(n: &Node, env: &Env) -> bool {
    let holds = |n: &Node| n.typ().holds_abstract(env);
    match n.view() {
        NodeView::Eq(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Ne(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::StringInterpolate(si) => si.args.iter().any(holds),
        NodeView::FusedKernel(k) => k.facts().hooks,
        _ => false,
    }
}

/// Whether `n` is an `==` or `!=` over references, which compares what
/// each names where it stands this cycle.
fn compares_places(n: &Node, env: &Env) -> bool {
    match n.view() {
        NodeView::Eq(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()).is_some(),
        NodeView::Ne(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()).is_some(),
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
        f.hooks |= runs_hooks(x, &ctx.env);
        f.recurses |= calls_recursive(x, ctx);
        let facts = node_facts(x, OwnTargets::All, &mut |cs| {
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
        if let NodeView::FusedKernel(k) = x.view() {
            k.feeders()
                .iter()
                .for_each(|f| local_summary(f, None, graph, ctx, detail, s, callees))
        }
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
        NodeView::ByRef(_) => s.makes_refs = true,
        // CR claude for eric: [bug/high] A read is summarized as its own id, so a seq
        // step that reads a binding derived from a variable the step before wrote is
        // planned into the cycle of the write and reads the value from before it. `let
        // b = a * 2; seq go { a <- 5; let d = b; let g = a; [d, g, b] }` answers [0, 5,
        // 10]; `busy <- false; until idle` over `let idle = !busy` stalls for good
        // while `until !busy` completes; under seqq the derived read stays the enqueue
        // snapshot for the whole run. The same value read through a function (`|| a *
        // 2`) sees the write, and the book says a run sees its own effects. Fix: close
        // a step's reads over the initializers of the unwritten bindings it names
        // (transitively, through their static callees), and make a seqq capture whose
        // closure meets the machine's writes live; or rule the narrower reading and say
        // so in the book and the skill. probe:
        // design/review-2026-11-16/repro/x-seq-sampling-derived-read-misses-own-write.gx
        // and x-seq-sampling-until-derived-stalls.gx (x-seq-sampling-02)
        NodeView::Ref(r) => {
            if ids {
                s.reads.ids.insert(r.id);
            }
        }
        // through the core-trait impls its region may run
        NodeView::FusedKernel(k) => {
            if k.facts().hooks {
                s.opaque()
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
        // a comparison or a print of an abstract value runs its core-trait
        // impl, whose reads no summary holds
        _ if runs_hooks(x, &ctx.env) => s.opaque(),
        _ if compares_places(x, &ctx.env) => s.reads.refs = true,
        NodeView::CallSite(cs) => {
            if let Some(t) = cs.static_target()
                && graph.instances.contains_key(&t.instance)
            {
                return callees.push(t.instance);
            }
            let current = current.is_some_and(|c| std::ptr::eq(c, x));
            match cs.resolved_apply() {
                Some(ApplyView::Lambda(g))
                    if current && graph.instances.contains_key(&g.instance_id()) =>
                {
                    return callees.push(g.instance_id());
                }
                Some(ApplyView::Opaque) => {
                    s.ordered = true;
                    return s.opaque();
                }
                Some(ApplyView::BuiltIn(name)) if current || cs.bound_statically() => {
                    s.ordered |= ctx.builtin_ordered(name);
                    builtin_access(cs, ctx, detail, s);
                    if (s.reads.all || s.writes.all) && gxdbg_seqplan() {
                        eprintln!("SEQPLAN   opaque builtin {}", cs.fnode().spec());
                    }
                    return;
                }
                _ => (),
            }
            if let NodeView::Ref(r) = cs.fnode().view()
                && let Some(ids) = graph.self_binds.get(&r.id)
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
            // CR claude for claude: [perf/medium] A slot's call through a function
            // parameter of the function around the collection (`|xs, t, f|
            // array::map(xs, |x| f(x, t))`) binds at run time, after the enclosing
            // check's `bind_to_lambda` entry is gone, so it lands here as opaque and
            // ordered: the slots are dependent and never fork, under Auto and under
            // `#[parallel]`, which `check_parallel` accepts because `slots_fork` judges
            // the statically resolved prototype. The effect analysis (`handed_def`,
            // `callee_own_facts`) and fusion's lowering read `fn_forward_resolutions`
            // for such a call; read it here too and count the call as the instance it
            // is bound to, as a slot's own call is. probe:
            // design/review-2026-11-16/repro/x-parallel-slot-call-through-formal-never-forks.gx
            // (x-parallel-01)
            s.unbound |= cs.resolved_apply().is_none()
                && (cs.static_target().is_some() || current);
            s.opaque()
        }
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
    ctx: &CompileCtx,
) -> Box<[(u32, u32)]> {
    plan_block_explained(children, catches, ctx, &mut |_, _| ())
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
    for (children, catches, runs) in graph.blocks.iter() {
        if runs.planned.get().is_some() {
            continue;
        }
        let accesses = with_callees(
            &local_summaries(children.iter(), graph, ctx, Detail::Ids, Sites::Statements),
            cx.sums(Detail::Ids),
        );
        let plan = plan_runs(children, catches, &accesses, &mut |_, _| ());
        let _ = runs.planned.set(plan);
    }
    let mut kids: SmallVec<[&Node; 8]> = SmallVec::new();
    for (siblings, of) in graph.forks.iter() {
        kids.clear();
        of.collect(&mut kids);
        siblings.decided_by_analysis(cx.independent(&kids));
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
    fn independent(&mut self, children: &[&'a Node]) -> Option<bool> {
        if !two_work(children.iter().copied()) {
            return Some(true);
        }
        let shallow: SmallVec<[Shallow; 8]> =
            children.iter().map(|c| self.shallow_of(c)).collect();
        shallow_verdict(&shallow).unwrap_or_else(|| {
            let (graph, ctx) = (self.graph, self.ctx);
            let locals = local_summaries(
                children.iter().copied(),
                graph,
                ctx,
                Detail::Ids,
                Sites::Statements,
            );
            ids_verdict(
                children.iter().copied(),
                &with_callees(&locals, self.sums(Detail::Ids)),
                &escaping(children.iter().copied()),
            )
        })
    }

    /// The [`Shallow`] facts of the subtree `n`, its callees included,
    /// each subtree's once.
    fn shallow_of(&mut self, n: &'a Node) -> Shallow {
        let key = ptr::from_ref(n) as usize;
        if let Some(s) = self.shallow.get(&key) {
            return *s;
        }
        let s = crate::stack::ensure_sufficient(|| {
            let mut own = Summary::default();
            let mut callees = SmallVec::new();
            own_access(
                n,
                None,
                self.graph,
                self.ctx,
                Detail::Flags,
                &mut own,
                &mut callees,
            );
            let mut s = Shallow::of(&own);
            s.makes_ref = matches!(n.view(), NodeView::ByRef(_));
            if !callees.is_empty() {
                let sums = self.sums(Detail::Flags);
                callees
                    .iter()
                    .filter_map(|c| sums.get(c))
                    .for_each(|c| s.join(Shallow::of(c)));
            }
            access_children(n, &mut |c| {
                let c = self.shallow_of(c);
                s.join(c)
            });
            s
        });
        self.shallow.insert(key, s);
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
/// reference or a lambda, or a call with no static target, whose body no
/// walk sees.
fn hands_out_callee_binds(n: &Node) -> bool {
    let opaque =
        |cs: &CallSite| matches!(cs.resolved_apply(), None | Some(ApplyView::Opaque));
    let makes_handles = |body: &Node| {
        let mut any = false;
        fusion::for_each_reachable_node(body, &mut |x| {
            any |= match x.view() {
                NodeView::ByRef(_) | NodeView::Lambda(_) => true,
                NodeView::CallSite(cs) => opaque(cs),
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
    fusion::for_each_node(n, &mut |x| {
        let NodeView::CallSite(cs) = x.view() else { return };
        any = any
            || match cs.resolved_apply() {
                Some(ApplyView::Lambda(g)) => {
                    makes_handles(g.body())
                        || g.inline_callback().is_some_and(|c| makes_handles(c.body()))
                }
                // CR claude for claude: [bug/medium] A builtin handed a function runs
                // it, and that callback's body can make a reference or a lambda over
                // its own lets as any callee's can. `(*r, filter(a, |x| { let y = x +
                // 1; r <- once(&y); true }))` is planned independent and the forked run
                // drops one of `*r`'s values; the same callback in a user function,
                // `array::map`, `array::fold` or `opt::map` is found and agrees. Answer
                // true for a builtin handed an argument of function type or a
                // reference. probe:
                // design/review-2026-11-16/repro/c-analysis-branch-fork-builtin-callback-ref.gx
                // (c-analysis-branch-03)
                Some(ApplyView::BuiltIn(_)) => false,
                None | Some(ApplyView::Opaque) => true,
            }
    });
    any
}

/// Where reads made earlier meet what `n`, publishing `publishing`, fires
/// this cycle, which reaches them only next cycle: a variable they name,
/// or through a reference or an unresolved call (`None`) one in
/// `escaping` or one a call in `n` hands out.
fn read_before(
    reads: &Vars,
    n: &Node,
    publishing: &Vars,
    escaping: &Vars,
) -> Option<Option<BindId>> {
    // CR claude for claude: [perf/low] This scans every id the run has read for each
    // statement, where the statement publishes a handful: planning a run of n
    // statements that each read a variable of their own costs n²/2 probes. A block of
    // 32000 constants and 32000 lets over them spends 2.26 s in the Analysis phase
    // (debug build) against 42 ms when every let reads one variable. Probe the smaller
    // set, as `Vars::meeting` does: `publishing.ids.iter().find(|id|
    // reads.ids.contains(id))`. probe:
    // design/review-2026-11-16/repro/c-analysis-branch-plan-runs-quadratic.py
    // (c-analysis-branch-08)
    if let Some(id) = reads.ids.iter().find(|id| publishing.ids.contains(id)) {
        return Some(Some(*id));
    }
    if !reads.unknown() {
        return None;
    }
    let reached = match escaping.all {
        true => !publishing.is_empty(),
        false => publishing.ids.iter().any(|id| escaping.ids.contains(id)),
    };
    (reached || hands_out_callee_binds(n)).then_some(None)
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
    let graph = collect_static_graph_of(children.clone());
    let flags = accesses(children.clone(), &graph, ctx, Detail::Flags, sites);
    let shallow: SmallVec<[Shallow; 8]> = children
        .clone()
        .zip(flags.iter())
        .map(|(c, a)| {
            let mut s = Shallow::of(a);
            fusion::for_each_node(c, &mut |x| {
                s.makes_ref |= matches!(x.view(), NodeView::ByRef(_))
            });
            s
        })
        .collect();
    shallow_verdict(&shallow).unwrap_or_else(|| {
        ids_verdict(
            children.clone(),
            &accesses(children.clone(), &graph, ctx, Detail::Ids, sites),
            &escaping(children),
        )
    })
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
            makes_ref: false,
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

/// The verdict on `children` from what each accesses.
// CR claude for claude: [structure/medium] This loop and `plan_runs` each write out the
// sibling rule (a read meeting what is published, `read_before`, an unknown read after
// a reference was made, two ordered calls) over the same four accumulators,
// `shallow_verdict` states a third, shorter form, and `independent` and
// `ForkCx::independent` each derive `Shallow` their own way. Each gap in the rule has
// to be closed in two places, and one closed in `read_before` alone left the other
// direction open. Keep the accumulators in one struct with one `breaks(n, access,
// escaping) -> Option<RunBreak>` and one `admit`, which `plan_runs` calls to cut runs
// and this calls to answer dependent at the first break; give `ForkCx::independent` the
// `Sites` and have `independent` build its graph and call it. Found by reading; not
// run. (c-analysis-branch-07)
fn ids_verdict<'a>(
    children: impl Iterator<Item = &'a Node>,
    accesses: &[Summary],
    escaping: &Vars,
) -> Option<bool> {
    let mut published = Vars::default();
    let mut read = Vars::default();
    let mut made_refs = false;
    let mut ordered = false;
    for (n, access) in children.zip(accesses.iter()) {
        let mut publishing = Vars::default();
        publishes(n, &mut publishing);
        // CR claude for claude: [bug/high] An unknown read (a dynamic call, a `*r`)
        // meets an earlier sibling only where that sibling publishes something by name
        // or makes a reference. A sibling that publishes nothing itself (a
        // zero-argument call, a select over one) but whose callee binds a let a lambda
        // captures is passed: `(mk(), h(5))`, with `h` the closure `mk`'s instance
        // made, forks, and the forked `h(5)` reads the instance's `y` of the cycle
        // before, for good in `add(mk(), h(5))`. `read_before` closes the other
        // direction with `hands_out_callee_binds`; this direction needs the same:
        // remember whether a sibling already admitted hands out callee binds and break
        // on an unknown read after one. `plan_runs` restates the rule and has the same
        // gap (`{ mk(); h(5) }`). probe:
        // design/review-2026-11-16/repro/c-analysis-branch-fork-callee-closure.gx
        // (c-analysis-branch-01)
        if access.reads.meeting(&published).is_some()
            || read_before(&read, n, &publishing, escaping).is_some()
            || (access.reads.unknown() && made_refs)
            || (access.ordered && ordered)
        {
            return unbound_or_dependent(accesses.iter().any(|a| a.unbound));
        }
        published.union(&publishing);
        read.union(&access.reads);
        made_refs |= access.makes_refs;
        ordered |= access.ordered;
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
    ctx: &CompileCtx,
    explain: &mut dyn FnMut(usize, RunBreak),
) -> Box<[(u32, u32)]> {
    let graph = collect_static_graph_of(children.iter());
    let accesses = accesses(children.iter(), &graph, ctx, Detail::Ids, Sites::Statements);
    plan_runs(children, catches, &accesses, explain)
}

/// The runs of `children` given what each accesses.
fn plan_runs(
    children: &[Node],
    catches: &[usize],
    accesses: &[Summary],
    explain: &mut dyn FnMut(usize, RunBreak),
) -> Box<[(u32, u32)]> {
    let mut runs: LPooled<Vec<(u32, u32)>> = LPooled::take();
    let mut start: Option<usize> = None;
    let mut published = Vars::default();
    let mut run_reads = Vars::default();
    let escaping = escaping(children.iter());
    let mut made_refs = false;
    let mut run_ordered = false;
    let mut after_module = false;
    for (i, n) in children.iter().enumerate() {
        if catches.contains(&i) {
            if let Some(a) = start.take() {
                runs.push((a as u32, i as u32));
                explain(i, RunBreak::Catch);
            }
            continue;
        }
        let mut access = Summary::default();
        access.union(&accesses[i]);
        let module = matches!(
            n.spec().kind,
            ExprKind::Module { .. } | ExprKind::Trait(_) | ExprKind::Impl(_)
        );
        access.ordered |=
            matches!(n.view(), NodeView::SeqAbort(_) | NodeView::SeqMachine(_));
        let met = match access.reads.meeting(&published) {
            None if access.reads.unknown() && made_refs => Some(None),
            met => met,
        };
        let mut publishing = Vars::default();
        publishes(n, &mut publishing);
        let read_before = read_before(&run_reads, n, &publishing, &escaping);
        let why = if module || after_module {
            Some(RunBreak::Module)
        } else if let Some(id) = met {
            Some(RunBreak::Reads(id))
        } else if let Some(id) = read_before {
            Some(RunBreak::ReadBefore(id))
        } else if access.ordered && run_ordered {
            Some(RunBreak::Ordered)
        } else {
            None
        };
        let joins = start.is_some() && why.is_none();
        if !joins {
            if let Some(a) = start.replace(i) {
                runs.push((a as u32, i as u32));
                explain(i, why.expect("a break has a reason"));
            }
            published = Vars::default();
            run_reads = Vars::default();
            made_refs = false;
            run_ordered = false;
        }
        published.union(&publishing);
        run_reads.union(&access.reads);
        made_refs |= access.makes_refs;
        run_ordered |= access.ordered;
        after_module = module;
    }
    if let Some(a) = start {
        runs.push((a as u32, children.len() as u32));
    }
    runs.drain(..).collect()
}

/// Decide each seq machine's step boundaries: a step enters in the cycle
/// its predecessor completes unless it reads or writes a variable a write
/// since the last next-cycle boundary is still carrying there
/// (`design/dependency_summaries.md` §3), both bindings of an interface
/// pair being one variable. A `seqq` capture of a variable some step
/// writes is live (§4).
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
            for (id, c) in caps.iter() {
                // CR claude for eric: [risk/medium] `Vars::names` is true for every
                // capture once any step is opaque, so one call through a function value
                // (`h.f(0)` over a struct of lambdas, a function from an array or a
                // select) or one core-trait hook (interpolating or comparing an
                // abstract type that implements Display or Eq) makes every capture of
                // the seqq live: each request then reads the world at its steps'
                // entries, two steps can disagree, and nothing warns. `seqq go { until
                // live(ready); let c = h.f(0); [go, c, x] }` answers [1, 1, 90] where
                // the same body over a named function answers [1, 1, 10]. The skill
                // promises one read of the world per run with no exception. Narrow what
                // an opaque step can write (only variables some lambda writes; a
                // `#[pure]` hook writes nothing), or warn at the check and document it.
                // probe:
                // design/review-2026-11-16/repro/x-seq-sampling-seqq-dynamic-call-voids-captures.gx
                // (x-seq-sampling-05)
                // CR claude for eric: [bug/medium] A seqq step that calls a function
                // the compiler cannot trace (a function value from a select, or from a
                // call such as `id(f)`) summarizes as writing every variable. Here that
                // marks every capture live, so the run reads `k` as it stands, not as
                // the request captured it. The repro prints (1, 30) (2, 30) (3, 30);
                // the same program with `g` a plain lambda, or passed as a formal,
                // prints (1, 10) (2, 20) (3, 30). design/seq_blocks.md states this
                // rule, but book core/seq.md (Captured inputs) and SKILL.md promise
                // that seqq captures every variable its body only reads, so a program's
                // meaning changes when a function moves into a select. Decide which
                // holds: snapshot every capture the seq's own text does not write (a
                // callee's own `<-` still lands where it writes), or keep the rule and
                // state it in the book and the skill. probe:
                // design/review-2026-11-16/repro/x-rerun-3-seqq-untraced-callee-live.gx
                // (x-rerun-3-02)
                let live = written.names(&c.live_id);
                c.is_live.store(live, Ordering::Relaxed);
                if live {
                    for a in access.iter_mut().filter(|a| a.reads.ids.contains(id)) {
                        a.reads.ids.insert(c.live_id);
                    }
                }
            }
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
                        format!("{:?} refs {}", a.writes.ids, a.writes.refs)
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
pub(crate) fn check_parallel(
    spec: &crate::expr::Expr,
    node: &Node,
    ctx: &CompileCtx,
) -> Result<()> {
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
        let runs = plan_block_explained(&b.children, &b.catches, ctx, &mut |i, why| {
            first.get_or_insert((i, why));
        });
        if runs_fork(&b.children, &runs) {
            return Ok(());
        }
        let Some((i, why)) = first else {
            crate::bailat!(
                spec,
                "#[parallel] has nothing to run in parallel: one statement"
            )
        };
        let reason: compact_str::CompactString = match why {
            RunBreak::Reads(Some(id)) => {
                let name = ctx.env.by_id.get(&id).map(|b| b.name.clone());
                let name = name.as_deref().unwrap_or("a variable");
                compact_str::format_compact!(
                    "reads `{name}`, which an earlier statement publishes"
                )
            }
            RunBreak::Reads(None) => {
                "reads through a reference or a call the compiler cannot resolve".into()
            }
            RunBreak::ReadBefore(Some(id)) => {
                let name = ctx.env.by_id.get(&id).map(|b| b.name.clone());
                let name = name.as_deref().unwrap_or("a variable");
                compact_str::format_compact!(
                    "publishes `{name}`, which an earlier statement reads"
                )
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
                    None => {
                        runs_fork(&b.children, &plan_block(&b.children, &b.catches, ctx))
                    }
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
