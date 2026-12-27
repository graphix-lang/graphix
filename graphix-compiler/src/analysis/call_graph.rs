use super::{
    fork::{ForkKids, fork_point},
    is_dynamic_module,
};
use crate::{
    ApplyView, BindId, LambdaInstanceId, Node, NodeView,
    cost::Siblings,
    fusion,
    node::{
        Connect, Runs,
        bind::Bind,
        callsite::CallSite,
        collection::{FoldQBase, MapQBase},
        fork_control::{ForkControl, ForkKind},
        lambda::GXLambda,
        module::Module,
        select::Select,
        seq_machine::{SeqCapture, SeqMachine},
    },
    profile::{self, Phase},
};
use ahash::AHashMap;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::collections::hash_map::Entry;

pub(super) struct StaticEdge<'a> {
    pub(super) caller: Option<LambdaInstanceId>,
    pub(super) callee: LambdaInstanceId,
    pub(super) site: &'a CallSite,
}

/// The instance a node belongs to; `None` outside every instance.
pub(super) type Holder = Option<LambdaInstanceId>;

/// The instances reachable from an analysis root, the statically
/// resolved calls between them, and, per bind a resolved call names
/// its callee through, the instances it reached: the back-edge table
/// for a self-call that is not yet in `ctx.bind_to_lambda` (a
/// dynamically bound recursive callee). Also the seq machines met, and
/// the `seqq` captures by the id of their machine and the instance that
/// holds them (every instance of a definition shares the machine's id),
/// with the bind each is the value of.
pub(super) struct StaticCallGraph<'a> {
    pub(super) instances: LPooled<IntMap<LambdaInstanceId, &'a GXLambda>>,
    pub(super) edges: LPooled<Vec<StaticEdge<'a>>>,
    /// Each instance a fused loop runs inline, by the holder of its
    /// collection's call: a collection callback's, and a collection's
    /// own where its slots call a recursion by its bare name
    /// (`recursion_names`), by the holder of its call or of a call that
    /// shares its instance.
    pub(super) inline_holders: LPooled<IntMap<LambdaInstanceId, Holder>>,
    /// The binding a collection's call names the recursion its slots call
    /// by, for each collection whose callback is that bare name
    /// (`CallSite::recursion_callback`), by the collection's instance.
    pub(super) recursion_names: LPooled<IntMap<LambdaInstanceId, BindId>>,
    pub(super) self_binds: LPooled<IntMap<BindId, SmallVec<[LambdaInstanceId; 2]>>>,
    pub(super) machines: LPooled<Vec<(&'a SeqMachine, Holder)>>,
    /// Statement lists of two or more statements (a block's, a module's)
    /// with their runs to plan and whether the block is a module.
    pub(super) blocks: LPooled<Vec<(&'a [Node], &'a [usize], &'a Runs, bool)>>,
    /// Dynamic modules met, whose signature exports vary on reload and whose
    /// imports may be written by dynamic loads.
    pub(super) dyn_modules: LPooled<Vec<&'a Module>>,
    /// Collection map/fold nodes met, for recording prototype element and
    /// accumulator reads.
    pub(super) maps: LPooled<Vec<&'a MapQBase>>,
    pub(super) folds: LPooled<Vec<&'a FoldQBase>>,
    /// The `#[parallel]` sites.
    pub(super) parallels: LPooled<Vec<&'a ForkControl>>,
    /// Fork points other than blocks whose siblings nothing decided yet.
    pub(super) forks: LPooled<Vec<(&'a Siblings, ForkKids<'a>)>>,
    pub(super) captures: LPooled<
        AHashMap<(crate::expr::ExprId, Holder), SmallVec<[(BindId, &'a SeqCapture); 4]>>,
    >,
    /// `let` bindings met (excluding `SeqCapture` and bare `Lambda` literals),
    /// for recording initializer reads.
    pub(super) binds: LPooled<Vec<&'a Bind>>,
    /// Bare `let f = |...| ...` bindings, for recording lambda captures.
    pub(super) lambda_binds: LPooled<Vec<&'a Bind>>,
    /// `<-` connects met, for tracking reference and closure values written to
    /// mutable bindings.
    pub(super) connects: LPooled<Vec<&'a Connect>>,
    /// `select` nodes whose arms bind pattern variables.
    pub(super) selects: LPooled<Vec<&'a Select>>,
    /// `catch` error binders, which receive runtime error events.
    pub(super) catches: LPooled<Vec<BindId>>,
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
            lambda_binds: LPooled::take(),
            connects: LPooled::take(),
            selects: LPooled::take(),
            catches: LPooled::take(),
        }
    }

    pub(super) fn add_self_bind(&mut self, bind: BindId, instance: LambdaInstanceId) {
        let ids = self.self_binds.entry(bind).or_default();
        if !ids.contains(&instance) {
            ids.push(instance)
        }
    }

    /// Whether a call from `caller` to `callee` is `callee`'s call of
    /// itself: `caller` is `callee`, or an instance a loop runs inline in
    /// `callee`'s body, through any nesting of such loops.
    pub(super) fn calls_itself(
        &self,
        caller: LambdaInstanceId,
        callee: LambdaInstanceId,
    ) -> bool {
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
pub(super) fn collect_static_graph<'a>(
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
pub(super) fn collect_static_graph_of<'a>(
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
                        NodeView::Lambda(_) => graph.lambda_binds.push(b),
                        _ => graph.binds.push(b),
                    }
                    return;
                }
                NodeView::Connect(c) => {
                    graph.connects.push(c);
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
pub(super) struct Component {
    pub(super) start: usize,
    pub(super) size: usize,
    pub(super) cyclic: bool,
}

/// The strongly connected components of a call graph, callers before
/// callees; component ids are dense.
pub(super) struct Components {
    pub(super) of: LPooled<IntMap<LambdaInstanceId, usize>>,
    pub(super) components: LPooled<Vec<Component>>,
    /// Each component's instances, contiguous.
    pub(super) members: LPooled<Vec<LambdaInstanceId>>,
}

impl Components {
    pub(super) fn get(&self, id: &LambdaInstanceId) -> Option<(usize, Component)> {
        self.of.get(id).map(|c| (*c, self.components[*c]))
    }

    pub(super) fn members(&self, c: &Component) -> &[LambdaInstanceId] {
        &self.members[c.start..c.start + c.size]
    }
}

pub(super) fn strongly_connected(graph: &StaticCallGraph<'_>) -> Components {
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
pub(super) fn components(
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
