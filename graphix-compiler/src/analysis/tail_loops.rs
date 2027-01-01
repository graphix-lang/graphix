use super::{
    BuildOnlyRefusal,
    call_graph::{StaticCallGraph, StaticEdge, strongly_connected},
    effects::{InstanceFacts, def_facts, def_known_facts, settled_facts},
    lambda_def, var_varies,
};
use crate::{
    AddrSet, ApplyView, BindId, CompileCtx, DefAssertion, DefAssertionId,
    DefAssertionKind, LambdaId, LambdaInstanceId, Node, NodeView,
    effects::{LambdaFacts, NoLoop, RecursionKind},
    expr::{At, Expr, ExprKind, NOP},
    fusion::{self, lowering},
    node::{
        callsite::CallSite,
        lambda::{GXLambda, LambdaDef, SelfCall},
    },
    profile::{self, Phase},
};
use anyhow::{Result, anyhow};
use compact_str::{CompactString, format_compact};
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ptr;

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
            pending.find_key_for(a.id, |p| p.kind == DefAssertionKind::TailLoop)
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

/// Refuse a `#[tail_recursive]` an instance of whose definition `root`
/// runs without a loop: its recursion is none, or its call is left in the
/// node-walk once `root` is fused, and only a fused kernel runs a tail
/// recursion as a loop.
pub fn check_tail_loops(due: TailLoops, root: &Node) -> Result<()> {
    match due.unbuilt(root) {
        None => Ok(()),
        Some((a, call, why)) => Err(BuildOnlyRefusal::at(&a.spec, why.message(call))),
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

/// Check every pending assertion whose definition this analysis
/// reached, retiring a passed `#[async]`, which no later instance undoes.
/// A passed `#[tail_recursive]` is `due`, and stays as the loops the
/// instances later analyses reach owe (`TailLoop`), its definition's check
/// not run again. A failed assertion stays pending so later inputs and
/// dynamic module loads keep refusing it; at a run-time bind (`runtime_bind`),
/// each failure is reported once. Stops at the first failure.
pub(super) fn check_def_assertions(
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
    let mut keys: LPooled<Vec<DefAssertionId>> = LPooled::take();
    for &lid in covered.iter() {
        keys.extend_from_slice(pending.for_lambda(lid));
    }
    keys.extend(pending.unpassed_pure().copied());
    if keys.is_empty() {
        return Ok(());
    }
    keys.sort_unstable();
    keys.dedup();
    for key in keys.iter() {
        let Some(a) = pending.get(key) else { continue };
        let is_covered = covered.contains(&a.id);
        let Some(d) = lambda_def(ctx, a.id) else {
            continue;
        };
        if !is_covered {
            if a.kind != DefAssertionKind::Pure {
                continue;
            }
            if d.pure_passed() {
                pending.mark_pure_passed(key);
                continue;
            }
        }
        let d_facts = if is_covered {
            graph
                .instances
                .iter()
                .filter(|(_, g)| g.id() == d.id)
                .fold(def_known_facts(d), |acc, (iid, _)| acc.join(facts[iid]))
        } else {
            def_facts(d)
        };
        if let Some(msg) =
            assertion_failure(a.kind, d, is_covered.then_some(d_facts), ctx)
        {
            let kind = a.kind;
            let spec = a.spec.clone();
            if runtime_bind {
                if a.said {
                    continue;
                }
                if let Some(p) = pending.get_mut(key) {
                    p.said = true;
                }
            }
            let err = match d.trait_method.get() {
                Some(tm) if tm.matches(kind) => BuildOnlyRefusal::err(format_compact!(
                    "method {} of trait {} requires {msg}",
                    tm.method_name,
                    tm.trait_name
                )),
                _ => BuildOnlyRefusal::err(msg),
            };
            return Err(err.at(&spec));
        }
        let is_pure = a.kind == DefAssertionKind::Pure;
        // the program calls a core method where no call is written
        let runs = is_covered || d.trait_method.get().is_some();
        let warn_site =
            (is_pure && !a.said && runs && d_facts.io).then(|| (a.spec.clone(), a.flags));
        if is_pure {
            d.mark_pure_passed();
            pending.mark_pure_passed(key);
        }
        if let Some((spec, flags)) = warn_site {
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
        if !is_covered {
            continue;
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
    let d_facts = facts.unwrap_or_else(|| settled_facts(d, ctx));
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
                     a callee, or one the check cannot tell to be pure: a function \
                     held in a structure or returned by a call, or a method called on \
                     a type variable whose trait does not require it to be pure",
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

pub(super) fn mark_recursion(
    graph: &StaticCallGraph<'_>,
    facts: &InstanceFacts,
    ctx: &CompileCtx,
) {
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
        // CR claude for claude: [bug/medium] The cycle is looked for among instances,
        // and a `let rec` that passes itself a closure (`f(n - 1, |x| g(x))`) has a
        // different instance at each depth, since `FnArgIdentity` differs. Its first
        // `MAX_REENTRY_DEPTH` edges are static and in no cycle, so neither this nor
        // `with_active_call` marks them, and a shrink puts the depths to sleep where it
        // should delete them. With `count(n)` at each depth, depths 3 1 3 0 3 give 3 2
        // 7 0 10; the same recursion passing `g` itself gives the pinned 3 2 6 0 6. A
        // closure that captures nothing (`|x| x + 1`) gives 3 2 6 0 9, and a mutual
        // recursion passing closures 3 2 7 0 10.
        // `rec_closure_arg_shrink_deletes_unreached_depths` misses it because it
        // recurses through a `let mut` variable, whose edge is dynamic. The cycle
        // should be judged over definitions, whichever instance each edge resolved to:
        // every edge of a mutual recursion counts, not only the one back to the
        // enclosing definition, while a callback re-entering a higher-order function
        // (`panel(a, || panel(b, ..))`) stays paused, as
        // `static_nested_hof_pauses_not_deletes` pins. probe:
        // design/review-2026-12-26/repro/x-recursion-closure-arg-retains-depths.gx
        // (x-recursion-02)
        // 2026-12-28 claude: Review of (rev1228-29): three more shapes keep the depths,
        // where the recursion goes through functions it is handed: a wrapper of the
        // function handed to itself (|n, e, w| f(n, e, w)), two functions handed to
        // each other, and a fixed point (fix(h, n, e) = h(|n, e| fix(h, n, e), n, e)).
        // Depths 2 0 2 give 4 0 6 where b30e3195f gives 4 0 5; both engines agree. The
        // function handed to itself with no wrapper is right. probe:
        // design/review-2026-12-26/repro/x-recursion-02-handed-functions.gx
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
