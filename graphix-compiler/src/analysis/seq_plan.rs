use super::{
    BindReads, bump_varies_epoch,
    call_graph::StaticCallGraph,
    effects::{InstanceFacts, OwnTargets, Unresolved, callee_facts, node_facts},
    is_dynamic_module, is_local_name, max_absent_bind,
    region::{Detail, Summary, Vars, instance_summaries, local_summary},
    var_varies,
};
use crate::{
    AddrSet, BindId, CompileCtx, LambdaInstanceId, Node, NodeView, Refs, Update,
    dbgenv::gxdbg_seqplan,
    env::Env,
    expr::{Expr, ExprKind, LambdaBody, ModPath, ModuleKind, SeqKind, SeqTrigger},
    fusion,
    node::{
        bind::Bind,
        callsite::{ArgKey, CallSite},
        lambda::{GXLambda, LambdaDef},
        select::Select,
    },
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

pub(super) struct RecordedBinds {
    deferred: LPooled<Vec<BindPurity>>,
    pub(super) touched: LPooled<Vec<BindId>>,
    fresh: LPooled<IntSet<BindId>>,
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
    recorded: &mut RecordedBinds,
    facts: &InstanceFacts,
    ctx: &CompileCtx,
) -> bool {
    if recorded.deferred.is_empty() {
        return false;
    }
    let mut map = ctx.bind_reads.lock();
    let mut changed = false;
    for bp in recorded.deferred.iter() {
        let already = bp.ids.iter().all(|id| map.get(id).is_some_and(|r| r.impure));
        if already {
            continue;
        }
        let impure = bp.callees.iter().any(|c| !facts[c].is_pure_function())
            || bp.step_deps.iter().any(|dep| var_varies(*dep, &map, ctx));
        if impure {
            for &id in &bp.ids {
                if mark_bind_impure(
                    &mut map,
                    id,
                    &mut recorded.fresh,
                    &mut recorded.touched,
                ) {
                    changed = true;
                }
            }
        }
    }
    changed
}

pub(super) fn mark_bind_impure(
    map: &mut TrackedMap<BindId, BindReads>,
    id: BindId,
    fresh: &mut IntSet<BindId>,
    touched: &mut Vec<BindId>,
) -> bool {
    if map.get(&id).is_some_and(|r| r.impure) {
        return false;
    }
    if !fresh.contains(&id) {
        if map.contains_key(&id) || id.inner() <= max_absent_bind() {
            bump_varies_epoch();
        } else {
            fresh.insert(id);
        }
    }
    let entry = map.get_or_default(id);
    entry.impure = true;
    entry.varies_epoch = 0;
    touched.push(id);
    true
}

/// Record the direct reads and initializer purity of every unwritten binding
/// met in `graph` (`let`, `select` pattern binds, `catch` binders; static
/// callees included, excluding `seq` step binds' reads whose steps sleep once
/// passed) on [`CompileCtx::bind_reads`] so `seq`/`seqq` planning and `#[pure]`
/// close reads transitively across batches and dynamic closures.
pub(super) fn merge_bind_reads(
    map: &mut TrackedMap<BindId, BindReads>,
    id: BindId,
    mut next: BindReads,
    fresh: &mut IntSet<BindId>,
    touched: &mut Vec<BindId>,
) {
    next.varies_epoch = 0;
    next.varies = false;
    match map.get(&id) {
        Some(prev) => {
            let merged = prev.union(&next);
            if merged != *prev {
                if !fresh.contains(&id) && !prev.varies_fields_eq(&merged) {
                    bump_varies_epoch();
                }
                map.insert(id, merged);
                touched.push(id);
            }
        }
        None => {
            if id.inner() > max_absent_bind() {
                fresh.insert(id);
            } else if next.refs || next.impure || !next.ids.is_empty() {
                bump_varies_epoch();
            }
            map.insert(id, next);
            touched.push(id);
        }
    }
}

/// Collect captured `BindId`s of all lambda literals under `rhs` (and whether
/// any lambda lacked a checked capture table or `rhs` held a dynamic module).
fn collect_rhs_captures(rhs: &Node, out: &mut Vec<BindId>) -> bool {
    let mut untraced = false;
    fusion::for_each_node(rhs, &mut |n| match n.view() {
        NodeView::Lambda(l) => match l.def_value().downcast_ref::<LambdaDef>() {
            Some(def) if def.is_builtin() || def.is_collection() => (),
            Some(def) if def.table.get().is_some() => {
                def.captured_ids(&mut |id| out.push(id));
            }
            _ => untraced = true,
        },
        NodeView::Module(m) if is_dynamic_module(m) => untraced = true,
        _ => (),
    });
    untraced
}

/// Whether `id` is a compiler-lowered internal cell (such as a seq machine's
/// `#seqr`, `#seqj`, `#seqpc`, `#seqqclock`, `#seqti`, `#seqe`) rather than a
/// program variable (including an enclosing `seq let mut` trigger cell
/// `#seqt<id>_<name>`).
fn is_machine_lowered_bind(ctx: &CompileCtx, id: BindId) -> bool {
    let Some(b) = ctx.env.by_id.get(&id) else {
        return false;
    };
    if !crate::is_lowered(&b.name) {
        return false;
    }
    let is_mut_trigger = b.name.strip_prefix("#seqt").is_some_and(|rest| {
        let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
        digits > 0 && rest[digits..].starts_with('_') && rest.len() > digits + 1
    });
    !is_mut_trigger
}

pub(super) fn record_bind_reads<'a>(
    graph: &StaticCallGraph<'a>,
    caller_site: Option<(&'a GXLambda, &'a CallSite)>,
    ctx: &CompileCtx,
) -> RecordedBinds {
    let mut deferred: LPooled<Vec<BindPurity>> = LPooled::take();
    let mut touched: LPooled<Vec<BindId>> = LPooled::take();
    let mut fresh: LPooled<IntSet<BindId>> = LPooled::take();
    if graph.binds.is_empty()
        && graph.lambda_binds.is_empty()
        && graph.connects.is_empty()
        && graph.selects.is_empty()
        && graph.catches.is_empty()
        && graph.edges.is_empty()
        && graph.instances.is_empty()
        && graph.maps.is_empty()
        && graph.folds.is_empty()
        && graph.dyn_modules.is_empty()
    {
        return RecordedBinds { deferred, touched, fresh };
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
        captures: LPooled<Vec<BindId>>,
        untraced: bool,
        impure: bool,
        is_step: bool,
    }
    let mut entries: LPooled<Vec<Entry<'a>>> = LPooled::take();
    let mut has_callees = false;
    let mut push_rhs = |ids: SmallVec<[BindId; 2]>, rhs: &'a Node, is_step: bool| {
        let (impure, purity_callees) = rhs_purity(rhs, graph, ctx);
        let mut s = Summary::default();
        let mut cs = SmallVec::new();
        let mut captures: LPooled<Vec<BindId>> = LPooled::take();
        let mut untraced = false;
        if !is_step {
            local_summary(rhs, None, graph, ctx, Detail::Ids, &mut s, &mut cs);
            has_callees |= !cs.is_empty();
            untraced = collect_rhs_captures(rhs, &mut captures);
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
            let immut: SmallVec<[BindId; 2]> =
                ids.iter().copied().filter(|id| !ctx.var_written(*id)).collect();
            if !immut.is_empty() {
                deferred.push(BindPurity {
                    ids: immut,
                    callees: purity_callees,
                    step_deps,
                });
            }
        }
        if !impure
            && (is_step
                || (s.reads.is_empty()
                    && cs.is_empty()
                    && captures.is_empty()
                    && !untraced))
        {
            return;
        }
        entries.push(Entry { ids, rhs, s, cs, captures, untraced, impure, is_step });
    };
    for b in graph.binds.iter() {
        let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
        b.pattern.ids(&mut |id| {
            ids.push(id);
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
                if !ids.contains(&id) {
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
        let ids: SmallVec<[BindId; 2]> = m.prototype_ids().iter().copied().collect();
        if !ids.is_empty() {
            push_rhs(ids, &m.source, false);
        }
    }
    for f in graph.folds.iter() {
        let ids: SmallVec<[BindId; 2]> = f.prototype_elements().iter().copied().collect();
        if !ids.is_empty() {
            push_rhs(ids, &f.source, false);
        }
        let acc = f.prototype_acc();
        push_rhs(SmallVec::from_elem(acc, 1), &f.init, false);
        push_rhs(SmallVec::from_elem(acc, 1), &f.source, false);
        push_rhs(SmallVec::from_elem(acc, 1), &f.prototype, false);
    }
    let mut targeted: LPooled<IntSet<LambdaInstanceId>> = LPooled::take();
    let mut untraced_formals: LPooled<Vec<BindId>> = LPooled::take();
    let mut copied_formals: LPooled<Vec<(SmallVec<[BindId; 2]>, BindId)>> =
        LPooled::take();
    if let Some((seed_g, site)) = caller_site {
        targeted.insert(seed_g.instance_id());
        for (pat, key) in seed_g.args().iter().zip(ArgKey::of_formals(&seed_g.typ().args))
        {
            let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
            pat.ids(&mut |id| ids.push(id));
            if ids.is_empty() {
                continue;
            }
            if let Some(proto_args) = &site.proto_args
                && let ArgKey::Positional(idx) = key
                && let Some(&proto_id) = proto_args.get(idx)
            {
                copied_formals.push((ids, proto_id));
            } else {
                match site.args.get(&key).and_then(|a| a.node.as_ref()) {
                    Some(arg_node) => push_rhs(ids, arg_node, false),
                    None => untraced_formals.extend(ids),
                }
            }
        }
    }
    for edge in graph.edges.iter() {
        targeted.insert(edge.callee);
        let Some(g) = graph.instances.get(&edge.callee) else { continue };
        for (pat, key) in g.args().iter().zip(ArgKey::of_formals(&g.typ().args)) {
            let mut ids: SmallVec<[BindId; 2]> = SmallVec::new();
            pat.ids(&mut |id| ids.push(id));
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
            pat.ids(&mut |id| untraced_formals.push(id));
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
    for (ids, proto_id) in copied_formals.drain(..) {
        if let Some(br) = map.get(&proto_id).cloned() {
            for id in ids {
                merge_bind_reads(&mut map, id, br.clone(), &mut fresh, &mut touched);
            }
        }
    }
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
                    untraced: true,
                    ids: Box::new([]),
                    captures: Box::new([]),
                    varies_epoch: 0,
                    varies: false,
                },
                &mut fresh,
                &mut touched,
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
                untraced: true,
                ids: Box::new([]),
                captures: Box::new([]),
                varies_epoch: 0,
                varies: false,
            },
            &mut fresh,
            &mut touched,
        );
    }
    for &id in graph.catches.iter() {
        if !ctx.var_written(id) {
            mark_bind_impure(&mut map, id, &mut fresh, &mut touched);
        }
    }
    for b in graph.lambda_binds.iter() {
        let mut caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(&b.node, &mut caps);
        if caps.is_empty() && !untraced {
            continue;
        }
        caps.sort_unstable();
        caps.dedup();
        b.pattern.ids(&mut |id| {
            let cap_ids: Box<[BindId]> =
                caps.iter().copied().filter(|d| *d != id).collect();
            if untraced || !cap_ids.is_empty() {
                merge_bind_reads(
                    &mut map,
                    id,
                    BindReads { untraced, captures: cap_ids, ..Default::default() },
                    &mut fresh,
                    &mut touched,
                );
            }
        });
    }
    for c in graph.connects.iter() {
        if !ctx.env.by_id.get(&c.id).is_some_and(|b| b.typ.reaches_out(&ctx.env)) {
            continue;
        }
        let mut caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        c.node.refs(&mut refs);
        refs.with_external_refs(|d| caps.push(d));
        let untraced = collect_rhs_captures(&c.node, &mut caps);
        caps.retain(|d| *d != c.id);
        caps.sort_unstable();
        caps.dedup();
        if untraced || !caps.is_empty() {
            merge_bind_reads(
                &mut map,
                c.id,
                BindReads {
                    untraced,
                    captures: caps.drain(..).collect(),
                    ..Default::default()
                },
                &mut fresh,
                &mut touched,
            );
        }
    }
    for Entry { ids, rhs, mut s, cs, mut captures, untraced, impure, is_step } in
        entries.drain(..)
    {
        if is_step {
            if impure {
                for id in ids {
                    if !ctx.var_written(id) {
                        mark_bind_impure(&mut map, id, &mut fresh, &mut touched);
                    }
                }
            }
            continue;
        }
        let mut callee_ids: LPooled<Vec<BindId>> = LPooled::take();
        if let Some(sums) = &sums {
            for c in cs.iter() {
                if let Some(csum) = sums.get(c) {
                    if !csum.reads.all {
                        callee_ids.extend(csum.reads.ids.iter().copied());
                    }
                    s.reads.union(&csum.reads);
                }
            }
        }
        if !impure && s.reads.is_empty() && captures.is_empty() && !untraced {
            continue;
        }
        let mut ext_refs: Option<LPooled<Vec<BindId>>> = None;
        if s.reads.all {
            let mut refs = Refs::without_callees();
            rhs.refs(&mut refs);
            let mut v: LPooled<Vec<BindId>> = LPooled::take();
            refs.with_external_refs(|d| v.push(d));
            v.extend(callee_ids.drain(..));
            v.sort_unstable();
            v.dedup();
            ext_refs = Some(v);
        }
        captures.sort_unstable();
        captures.dedup();
        for id in ids {
            let mut dep_ids: LPooled<Vec<BindId>> = LPooled::take();
            if !s.reads.all {
                dep_ids.extend(s.reads.ids.iter().copied().filter(|d| *d != id));
                dep_ids.sort_unstable();
            } else if let Some(ext) = &ext_refs {
                dep_ids.extend(ext.iter().copied().filter(|d| *d != id));
            }
            let cap_ids: Box<[BindId]> =
                captures.iter().copied().filter(|d| *d != id).collect();
            if !impure
                && !s.reads.all
                && !s.reads.refs
                && !untraced
                && dep_ids.is_empty()
                && cap_ids.is_empty()
            {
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
                    untraced,
                    ids: dep_ids.drain(..).collect(),
                    captures: cap_ids,
                    varies_epoch: 0,
                    varies: false,
                },
                &mut fresh,
                &mut touched,
            );
        }
    }
    RecordedBinds { deferred, touched, fresh }
}

/// Close `reads` transitively over the initializers of every binding it names
/// (and interface-pair aliases of each reached binding), for step-boundary
/// planning.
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

/// Close a `seqq` capture's transitive reads over both direct `ids` and lambda
/// `captures`, keeping all named ids even across opaque calls and reporting
/// whether the closure hit a genuinely untraced source (an untraced formal or
/// dynamic module export).
fn close_capture_reads(
    live_id: BindId,
    bind_reads: &TrackedMap<BindId, BindReads>,
    ctx: &CompileCtx,
) -> (Vars, bool) {
    let mut cl = Vars::default();
    let mut untraced = false;
    cl.ids.insert(live_id);
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = LPooled::take();
    stack.push(live_id);
    while let Some(id) = stack.pop() {
        if !seen.insert(id) {
            continue;
        }
        for alias in ctx.static_callees.variable(id) {
            if alias != id {
                cl.ids.insert(alias);
                if !seen.contains(&alias) {
                    stack.push(alias);
                }
            }
        }
        let Some(deps) = bind_reads.get(&id) else {
            continue;
        };
        cl.all |= deps.all;
        cl.refs |= deps.refs;
        untraced |= deps.untraced || deps.dyn_export;
        for &dep in deps.ids.iter().chain(deps.captures.iter()) {
            cl.ids.insert(dep);
            if !seen.contains(&dep) {
                stack.push(dep);
            }
        }
    }
    (cl, untraced)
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
            let mut own_bound: LPooled<IntSet<BindId>> = LPooled::take();
            for s in m.steps.iter() {
                let mut refs = Refs::without_callees();
                for n in s.nodes.iter() {
                    n.refs(&mut refs);
                }
                refs.with_bound(|id| {
                    own_bound.insert(id);
                });
            }
            let mut written = Vars::default();
            access.iter().for_each(|s| {
                written.union(&s.writes);
            });
            // the body names what it lends, so a capture derived from it is live
            let mut lent: LPooled<IntSet<BindId>> = m.lent.iter().copied().collect();
            ctx.static_callees.add_joined(&mut lent);
            written.ids.extend(lent.drain());
            let closures: SmallVec<[(Vars, bool); 4]> = caps
                .iter()
                .map(|(_, c)| close_capture_reads(c.live_id, &bind_reads, ctx))
                .collect();
            let mut effective_ids: LPooled<IntSet<BindId>> = LPooled::take();
            if !written.all {
                // XCR claude for claude: [bug/medium] These are the ids the steps write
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
                // 2026-12-27 claude: desugar_queued records the roots of the &mut
                // places in the body's own text (inline callbacks and nested seqs
                // included, the trigger's variable too), SeqMachineExpr::lent carries
                // them to the node and plan_machines counts them as written. A &mut
                // inside a function the body calls, or a reference made outside it,
                // still makes no capture live. Fails without the fix:
                // seqq_lent_variable_makes_derived_capture_live.
                effective_ids.extend(written.ids.iter().copied().filter(|&id| {
                    !is_machine_lowered_bind(ctx, id) && !own_bound.contains(&id)
                }));
                if written.dynamic {
                    let mut scopes: LPooled<AHashSet<&str>> = LPooled::take();
                    let any_unknown = closures.iter().any(|(_, untraced)| *untraced);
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
                        for (cl, _) in closures.iter() {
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
                    effective_ids.retain(|&id| {
                        !is_machine_lowered_bind(ctx, id) && !own_bound.contains(&id)
                    });
                }
            }
            for ((id, c), (cl, untraced)) in caps.iter().zip(closures.iter()) {
                let live = written.all
                    || (!effective_ids.is_empty()
                        && (*untraced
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
