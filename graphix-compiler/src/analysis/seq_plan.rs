use super::{
    BindReads,
    call_graph::StaticCallGraph,
    effects::{InstanceFacts, OwnTargets, Unresolved, callee_facts, node_facts},
    is_local_name,
    region::{Detail, Summary, Vars, instance_summaries, local_summary},
    var_varies,
};
use crate::{
    AddrSet, BindId, CompileCtx, LambdaInstanceId, Node, NodeView, Refs, Update,
    dbgenv::gxdbg_seqplan,
    env::Env,
    expr::{Expr, ExprKind, LambdaBody, ModPath, ModuleKind, SeqKind, SeqTrigger},
    fusion,
    node::{bind::Bind, callsite::ArgKey, lambda::LambdaDef, select::Select},
    profile::{self, Phase},
    tracked::TrackedMap,
};
use ahash::AHashSet;
use arcstr::ArcStr;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::sync::atomic::Ordering;

pub(super) struct BindPurity {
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

pub(super) fn mark_impure_binds(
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

pub(super) fn record_bind_reads<'a>(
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
        // CR claude for claude: [bug/high] The closure stops at every `let mut`
        // binding, and `record_bind_reads` records no initializer reads for one, but a
        // `let mut` still follows its initializer. With `let mut d = b + 1`, a step
        // that reads `d` after a step wrote `b` is planned as independent of that
        // write: `seq go { b <- 5; let s = d; s }` gives 1, where `let d = b + 1` gives
        // 6. With `let mut idle = !busy`, `seq go { busy <- false; until idle; 2 }`
        // never completes. Under `seqq` the capture of `d` is never made live, so the
        // run never sees its own write. `var_written` meant that some connect writes
        // the binding when this stop was added; it now means `declared let mut`. Record
        // the initializer reads of mutable bindings too and walk through them here;
        // `var_varies` already answers for a mutable binding before it looks at the
        // reads, so `#[pure]` does not change. Fix c-analysis finding 2 (the `let live
        // =` test in `plan_machines`) first or together: a `let mut` whose initializer
        // calls through a function value would otherwise get an `all` closure here and
        // its `seqq` capture would go live, where today it is correctly the queued one.
        // Both engines share the plan, so the fuzzer agrees on the stale value. probe:
        // design/review-2026-12-26/repro/c-analysis-let-mut-derived-seq.gx
        // (c-analysis-01)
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
        Connect { name, value, kind, .. } => {
            walk_lambda_writes(value, def_env, scope, locals, out, unresolved);
            if !kind.is_deref() && !is_local_name(name, locals) {
                match def_env.lookup_bind(scope, name) {
                    Ok(Some((_, bind))) => {
                        out.insert(bind.id);
                    }
                    Ok(None) | Err(_) => *unresolved = true,
                }
            }
        }
        Bind(b) => {
            if b.kind.is_rec() {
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
        for (&id, b) in ctx.env.by_id.iter() {
            if b.mutable && fallbacks.contains(crate::mod_root(&b.scope)) {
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
pub(super) fn plan_machines(graph: &StaticCallGraph<'_>, ctx: &CompileCtx) {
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
                // CR claude for claude: [bug/medium] These are the ids the steps write
                // by name, so a variable a step lends by `&mut` is missing.
                // `desugar_queued` makes the lent variable itself live, but a capture
                // derived from it keeps its value from the enqueue. With `let d = b +
                // 0`, `seqq t { set(&mut b, 5); until live(step) > 8; (b, d) }` answers
                // (5, 0), where the same body as a `seq`, or with `b <- 5` in place of
                // the call, answers (5, 5). `let p = &mut b; *p <- 5` in a step does
                // the same. Add the roots of the `&mut` places written in the machine's
                // own steps to this set. The ruling that a write through a reference
                // makes no capture live stands where the target is not known (a
                // reference held in a variable, or one a callee takes); here the step
                // names it. The book (core/seq.md, Live state and waits), seq_blocks.md
                // section 8 and dependency_summaries.md section 4 state that ruling
                // without exception, so they need this one. probe:
                // design/review-2026-12-26/repro/x-seq-sampling-lent-derived-capture.gx
                // (x-seq-sampling-03)
                effective_ids.extend(written.ids.iter().copied());
                if written.dynamic {
                    let mut scopes: LPooled<AHashSet<&str>> = LPooled::take();
                    let any_unknown = closures.iter().any(|cl| cl.all || cl.refs);
                    if any_unknown {
                        for (_, b) in ctx.env.by_id.iter() {
                            if b.mutable {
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
                // CR claude for claude: [bug/high] A capture whose read closure is
                // `all` or `refs` goes live as soon as `effective_ids` is non-empty,
                // and `effective_ids` includes the machine's own lowered write of its
                // result cell (`#seqr`), so this happens even when the block writes
                // nothing of the program's. The closure is unknown for a value from a
                // call through a function value, for a value read through `*r`, and for
                // every formal in `untraced_formals`, which includes the element of an
                // `array::map` slot bound at run time. So `array::map([i * 10], |d|
                // seqq i { until true; (i, d) })` answers (1, 50) (2, 50) (3, 50) where
                // the same block outside the callback answers (1, 10) (2, 20) (3, 30):
                // a queued request runs with a later request's data, against the book's
                // rule that later changes do not change a queued request. An unrelated
                // write in the block (`busy <- true`) does the same. Leave the
                // machine's lowered bindings out of the writes, and give a slot's
                // formals the reads recorded for the prototype's. For an unknown
                // closure beside a real write, do not go by the ids recorded today
                // alone: they leave out what a lambda captures, and `let h = {f: |x| b
                // + x}; let d = (h.f)(1); seqq go { b <- 5; let s = d; s }` is rightly
                // 6 now and would become 1. Record a lambda's captures as reads of the
                // binding that holds it, check that `&x` records its target, then
                // decide by the named ids. probe:
                // design/review-2026-12-26/repro/c-analysis-seqq-opaque-capture-live.gx
                // (c-analysis-02)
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
