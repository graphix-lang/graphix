use super::{
    BuildOnlyRefusal,
    call_graph::{StaticCallGraph, collect_static_graph_of},
    is_dynamic_module,
    region::{
        Detail, Sites, Summary, Vars, access_children, accesses, instance_summaries,
        local_summaries, own_access, with_callees,
    },
};
use crate::{
    AddrMap, ApplyView, BindId, CompileCtx, LambdaInstanceId, Node, NodeView, Refs,
    cost::{ForkSite, Siblings},
    env::Env,
    expr::{Expr, ExprKind},
    fusion,
    node::{callsite::CallSite, collection::MapQBase, lambda::LambdaDef},
};
use anyhow::Result;
use compact_str::{CompactString, format_compact};
use nohash::IntMap;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ptr;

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

/// Plan each block, and decide each other fork point, the analysis
/// reached, with the whole graph in hand, once: what a fork point's
/// first update would decide from its own children misses a call to the
/// instance holding it (an activation's call to the next one is not
/// bound yet), and a warm start, whose callees are still imaged; and
/// each would walk everything below it again.
pub(super) fn plan_forks(graph: &StaticCallGraph<'_>, ctx: &CompileCtx) {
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
        | NodeView::Cmp(_)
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
            | NodeView::Cmp(_)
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
pub(super) fn lambda_captures(
    x: &Node,
    vars: &mut Vars,
    keep: &mut dyn FnMut(BindId) -> bool,
) {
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
                | NodeView::Cmp(_)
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
pub(super) enum ForkKids<'a> {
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
pub(super) fn fork_point<'a>(n: &'a Node) -> Option<(&'a Siblings, ForkKids<'a>)> {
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
            return Err(BuildOnlyRefusal::at(
                spec,
                "#[parallel] has nothing to run in parallel: one statement",
            ));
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
        return Err(BuildOnlyRefusal::at(
            spec,
            format_compact!(
                "#[parallel] has nothing to run in parallel: statement {} {reason}",
                i + 1
            ),
        ));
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
        return Err(BuildOnlyRefusal::at(
            spec,
            "#[parallel] has nothing to run in parallel",
        ));
    }
    Ok(())
}
