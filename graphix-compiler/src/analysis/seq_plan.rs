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
    env::{Binder, Env, scope_is_under},
    expr::{
        BinOp, CatchRole, Expr, ExprKind, LambdaBody, ModPath, ModuleKind, SeqKind,
        SeqTrigger,
    },
    fusion, is_block_component,
    node::{
        bind::Bind,
        callsite::{ArgKey, CallSite},
        lambda::{GXLambda, LambdaDef},
        select::Select,
    },
    profile::{self, Phase},
    tracked::TrackedMap,
    typ::{AbstractId, Bound, PinnedNodeSet, Type, TypeDefId},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::CompactString;
use netidx_core::path::Path;
use nohash::{IntMap, IntSet};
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

fn collect_callee_refs(
    node: &Node,
    ctx: &CompileCtx,
    depth: u8,
    out: &mut Vec<(BindId, u8)>,
) {
    crate::stack::ensure_sufficient(|| match node.view() {
        NodeView::Ref(r) => {
            if ctx.env.by_id.get(&r.id).is_none_or(|b| b.typ.may_hold_fn(&ctx.env)) {
                out.push((r.id, depth));
            }
        }
        NodeView::Lambda(_) => (),
        NodeView::Select(sel) => {
            for (_, arm) in sel.arms.iter() {
                collect_callee_refs(arm, ctx, depth, out);
            }
        }
        NodeView::Block(b) if !b.module => {
            if let Some(last) = b.children.last() {
                collect_callee_refs(last, ctx, depth, out);
            }
        }
        NodeView::Sample(s) => collect_callee_refs(&s.arg.node, ctx, depth, out),
        NodeView::CallSite(cs) => collect_callee_refs(
            &cs.fnode,
            ctx,
            depth.saturating_add(1).min(super::MAX_CALL_DEPTH),
            out,
        ),
        _ => node.for_each_child(&mut |c| collect_callee_refs(c, ctx, depth, out)),
    })
}

/// Collect bindings invoked in call position under `node` (outside nested
/// lambda bodies) whose call result may hold a function, paired with the call
/// depth at which each binding is invoked.
fn collect_called_fns(node: &Node, ctx: &CompileCtx, out: &mut Vec<(BindId, u8)>) {
    fusion::for_each_node(node, &mut |n| {
        if let NodeView::CallSite(cs) = n.view()
            && cs.typ().may_hold_fn(&ctx.env)
        {
            collect_callee_refs(&cs.fnode, ctx, 1, out);
        }
    });
}

fn push_cap_depth(out: &mut SmallVec<[(BindId, u8); 2]>, id: BindId, depth: u8) {
    let depth = depth.min(super::MAX_CALL_DEPTH);
    if let Some(entry) = out.iter_mut().find(|(b, _)| *b == id) {
        entry.1 = entry.1.max(depth);
    } else {
        out.push((id, depth));
    }
}

fn expr_collect_callee_captures(
    e: &Expr,
    cap_by_name: &AHashMap<&str, SmallVec<[BindId; 2]>>,
    locals: &[ArcStr],
    local_caps: &AHashMap<ArcStr, SmallVec<[(BindId, u8); 2]>>,
    depth: u8,
    out: &mut Vec<(BindId, u8)>,
) {
    crate::stack::ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => {
            if is_local_name(name, locals) {
                if let Some(base) = Path::basename(&name.0)
                    && let Some(ids) = local_caps.get(base)
                {
                    for &(id, d) in ids.iter() {
                        out.push((
                            id,
                            depth.saturating_add(d).min(super::MAX_CALL_DEPTH),
                        ));
                    }
                }
            } else if let Some(base) = Path::basename(&name.0)
                && let Some(ids) = cap_by_name.get(base)
            {
                for &id in ids.iter() {
                    out.push((id, depth));
                }
            }
        }
        ExprKind::Lambda(_) => (),
        ExprKind::Select(s) => {
            for (_, arm) in s.arms.iter() {
                expr_collect_callee_captures(
                    arm,
                    cap_by_name,
                    locals,
                    local_caps,
                    depth,
                    out,
                );
            }
        }
        ExprKind::Block { exprs } => {
            if let Some(last) = exprs.last() {
                expr_collect_callee_captures(
                    last,
                    cap_by_name,
                    locals,
                    local_caps,
                    depth,
                    out,
                );
            }
        }
        ExprKind::BinOp {
            op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
            rhs,
            ..
        } => {
            expr_collect_callee_captures(
                rhs,
                cap_by_name,
                locals,
                local_caps,
                depth,
                out,
            );
        }
        ExprKind::Apply(a) => {
            expr_collect_callee_captures(
                &a.function,
                cap_by_name,
                locals,
                local_caps,
                depth.saturating_add(1).min(super::MAX_CALL_DEPTH),
                out,
            );
        }
        _ => e.for_each_child(&mut |c| {
            expr_collect_callee_captures(c, cap_by_name, locals, local_caps, depth, out);
        }),
    })
}

fn expr_collect_value_captures(
    e: &Expr,
    cap_by_name: &AHashMap<&str, SmallVec<[BindId; 2]>>,
    locals: &[ArcStr],
    local_caps: &AHashMap<ArcStr, SmallVec<[(BindId, u8); 2]>>,
    depth: u8,
    out: &mut SmallVec<[(BindId, u8); 2]>,
) {
    crate::stack::ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => {
            if is_local_name(name, locals) {
                if let Some(base) = Path::basename(&name.0)
                    && let Some(ids) = local_caps.get(base)
                {
                    for &(id, d) in ids.iter() {
                        push_cap_depth(out, id, depth.saturating_add(d));
                    }
                }
            } else if let Some(base) = Path::basename(&name.0)
                && let Some(ids) = cap_by_name.get(base)
            {
                for &id in ids.iter() {
                    push_cap_depth(out, id, depth);
                }
            }
        }
        ExprKind::Apply(a) => {
            expr_collect_value_captures(
                &a.function,
                cap_by_name,
                locals,
                local_caps,
                depth.saturating_add(1).min(super::MAX_CALL_DEPTH),
                out,
            );
            for (_, arg) in a.args.iter() {
                expr_collect_value_captures(
                    arg,
                    cap_by_name,
                    locals,
                    local_caps,
                    depth,
                    out,
                );
            }
        }
        ExprKind::Select(s) => {
            for (_, arm) in s.arms.iter() {
                expr_collect_value_captures(
                    arm,
                    cap_by_name,
                    locals,
                    local_caps,
                    depth,
                    out,
                );
            }
        }
        ExprKind::Block { exprs } => {
            if let Some(last) = exprs.last() {
                expr_collect_value_captures(
                    last,
                    cap_by_name,
                    locals,
                    local_caps,
                    depth,
                    out,
                );
            }
        }
        ExprKind::BinOp {
            op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
            rhs,
            ..
        } => {
            expr_collect_value_captures(rhs, cap_by_name, locals, local_caps, depth, out);
        }
        ExprKind::Lambda(_) => (),
        _ => e.for_each_child(&mut |c| {
            expr_collect_value_captures(c, cap_by_name, locals, local_caps, depth, out);
        }),
    })
}

// CR claude for claude: [bug/medium] A recursion that gets its own function through a
// getter keeps the state of a depth it left: with `let g = (|| own, 1); let get = ||
// select g { (h, _) => h() }` the probe counts 1 to 9, hides, and goes on at 10, in
// both engines; 381c57248 starts at 1, and so does naming `own` directly.
// design/recursive_activations.md says such a function is not one that was handed down.
// The fix for (rev1229-45) works out which captures are called from the text, by name,
// and a name a pattern binds, a fold or map callback and a helper in a struct lead
// nowhere. A rule by type covers them, and (rev1229-48) with them: when a closure is
// called to make a function, follow each capture that is itself a function returning
// something that may hold a function, one call deep. It would replace most of
// `expr_collect_callee_captures`, `expr_collect_value_captures` and this. Not tried.
// probe: design/review-2026-12-26/repro/rev1230-19-getter-by-pattern-keeps-state.gx,
// rev1230-19-getter-in-fold-keeps-state.gx, rev1230-19-getter-in-helper-keeps-state.gx
// (rev1230-19)
fn walk_def_called_captures(
    e: &Expr,
    cap_by_name: &AHashMap<&str, SmallVec<[BindId; 2]>>,
    locals: &mut LPooled<Vec<ArcStr>>,
    local_caps: &mut LPooled<AHashMap<ArcStr, SmallVec<[(BindId, u8); 2]>>>,
    out: &mut Vec<(BindId, u8)>,
) {
    crate::stack::ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_) => (),
        ExprKind::Apply(a) => {
            expr_collect_callee_captures(
                &a.function,
                cap_by_name,
                locals,
                local_caps,
                1,
                out,
            );
            walk_def_called_captures(&a.function, cap_by_name, locals, local_caps, out);
            for (_, arg) in a.args.iter() {
                walk_def_called_captures(arg, cap_by_name, locals, local_caps, out);
            }
        }
        ExprKind::Bind(b) => {
            let mut val_caps: SmallVec<[(BindId, u8); 2]> = SmallVec::new();
            expr_collect_value_captures(
                &b.value,
                cap_by_name,
                locals,
                local_caps,
                0,
                &mut val_caps,
            );
            if b.kind.is_rec() {
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                walk_def_called_captures(&b.value, cap_by_name, locals, local_caps, out);
            } else {
                walk_def_called_captures(&b.value, cap_by_name, locals, local_caps, out);
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            if !val_caps.is_empty() {
                b.pattern.with_names(&mut |n| {
                    local_caps.insert(n.clone(), val_caps.clone());
                });
            }
        }
        ExprKind::Block { exprs } => {
            let saved = locals.len();
            for expr in exprs.iter() {
                walk_def_called_captures(expr, cap_by_name, locals, local_caps, out);
            }
            locals.truncate(saved);
        }
        ExprKind::Select(s) => {
            walk_def_called_captures(&s.arg, cap_by_name, locals, local_caps, out);
            for (pat, arm) in s.arms.iter() {
                let saved = locals.len();
                pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                if let Some(g) = &pat.guard {
                    walk_def_called_captures(g, cap_by_name, locals, local_caps, out);
                }
                walk_def_called_captures(arm, cap_by_name, locals, local_caps, out);
                locals.truncate(saved);
            }
        }
        _ => e.for_each_child(&mut |c| {
            walk_def_called_captures(c, cap_by_name, locals, local_caps, out);
        }),
    })
}

// CR claude for claude: [bug/low] The engines disagree on a callback nested three deep
// that comes out of an `array::map` and is stored by `*r <- ..` in another map's
// callback: the interpreter ends `.. 6 7 8`, which is right, and the fused run `.. 1
// 2`. On 381c57248 both were wrong alike. The cause was not found; with `let r = &mut
// m; *r <- ..` in place of the map callback both are right. probe:
// design/review-2026-12-26/repro/rev1230-26-engines-split-nested-callback.gx
// (rev1230-26)
/// Collect captured bindings of `def` that `def`'s body invokes in call
/// position when `def` can return a function, paired with their call depth.
pub(crate) fn def_called_captures(
    def: &LambdaDef,
    ctx: &CompileCtx,
    out: &mut Vec<(BindId, u8)>,
) {
    if def.is_builtin() || def.is_collection() || !def.sig().rtype.may_hold_fn(&ctx.env) {
        return;
    }
    let mut cap_by_name: AHashMap<&str, SmallVec<[BindId; 2]>> = AHashMap::default();
    def.captured_ids(&mut |id| {
        if let Some(b) = ctx.env.by_id.get(&id)
            && b.typ.may_hold_fn(&ctx.env)
        {
            let entry = cap_by_name.entry(b.name.as_str()).or_default();
            if !entry.contains(&id) {
                entry.push(id);
            }
        }
    });
    if cap_by_name.is_empty() {
        return;
    }
    let Some(spec) = def.origin.spec() else { return };
    let ExprKind::Lambda(le) = &spec.kind else { return };
    let LambdaBody::Expr(body) = &le.body else { return };
    let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
    for a in le.args.iter() {
        a.pattern.with_names(&mut |n| locals.push(n.clone()));
    }
    let mut local_caps: LPooled<AHashMap<ArcStr, SmallVec<[(BindId, u8); 2]>>> =
        LPooled::take();
    walk_def_called_captures(body, &cap_by_name, &mut locals, &mut local_caps, out);
}

fn collect_rhs_lambda_called_captures(
    rhs: &Node,
    ctx: &CompileCtx,
    out: &mut Vec<(BindId, u8)>,
) {
    fusion::for_each_node(rhs, &mut |n| {
        if let NodeView::Lambda(l) = n.view()
            && let Some(def) = l.def_value().downcast_ref::<LambdaDef>()
        {
            def_called_captures(def, ctx, out);
        }
    });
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
        && graph.blocks.is_empty()
        && graph.machines.is_empty()
        && graph.captures.is_empty()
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
        called: LPooled<Vec<(BindId, u8)>>,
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
        let mut called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
        let mut untraced = false;
        let holds_fn = ids
            .iter()
            .any(|id| ctx.env.by_id.get(id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env)));
        let step_holds_fn = is_step && holds_fn;
        if !is_step || step_holds_fn {
            local_summary(rhs, None, graph, ctx, Detail::Ids, &mut s, &mut cs);
            has_callees |= !cs.is_empty();
            untraced = collect_rhs_captures(rhs, &mut captures);
            if holds_fn {
                collect_called_fns(rhs, ctx, &mut called);
                collect_rhs_lambda_called_captures(rhs, ctx, &mut called);
                fusion::for_each_node(rhs, &mut |n| {
                    if let NodeView::ByRef(br) = n.view()
                        && ctx.env.by_id.get(&br.id).is_some_and(|b| b.mutable)
                    {
                        s.reads.ids.insert(br.id);
                    }
                });
            }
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
            && ((is_step && !step_holds_fn)
                || (s.reads.is_empty()
                    && cs.is_empty()
                    && captures.is_empty()
                    && called.is_empty()
                    && !untraced))
        {
            return;
        }
        entries.push(Entry {
            ids,
            rhs,
            s,
            cs,
            captures,
            called,
            untraced,
            impure,
            is_step,
        });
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
                    called_ids: Box::new([]),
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
                called_ids: Box::new([]),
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
        let mut called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
        collect_rhs_lambda_called_captures(&b.node, ctx, &mut called);
        if caps.is_empty() && called.is_empty() && !untraced {
            continue;
        }
        caps.sort_unstable();
        caps.dedup();
        super::dedup_called(&mut called);
        b.pattern.ids(&mut |id| {
            let cap_ids: Box<[BindId]> =
                caps.iter().copied().filter(|d| *d != id).collect();
            let called_ids: Box<[(BindId, u8)]> =
                called.iter().copied().filter(|(d, _)| *d != id).collect();
            if untraced || !cap_ids.is_empty() || !called_ids.is_empty() {
                merge_bind_reads(
                    &mut map,
                    id,
                    BindReads {
                        untraced,
                        captures: cap_ids,
                        called_ids,
                        ..Default::default()
                    },
                    &mut fresh,
                    &mut touched,
                );
            }
        });
    }
    for Entry {
        ids,
        rhs,
        mut s,
        cs,
        mut captures,
        mut called,
        untraced,
        impure,
        is_step,
    } in entries.drain(..)
    {
        if is_step {
            if impure {
                for &id in &ids {
                    if !ctx.var_written(id) {
                        mark_bind_impure(&mut map, id, &mut fresh, &mut touched);
                    }
                }
            }
            if !ids.iter().any(|id| {
                ctx.env.by_id.get(id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env))
            }) {
                continue;
            }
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
        if !impure
            && s.reads.is_empty()
            && captures.is_empty()
            && called.is_empty()
            && !untraced
        {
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
        super::dedup_called(&mut called);
        for id in ids {
            if is_step
                && !ctx.env.by_id.get(&id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env))
            {
                continue;
            }
            let mut dep_ids: LPooled<Vec<BindId>> = LPooled::take();
            if !s.reads.all {
                dep_ids.extend(s.reads.ids.iter().copied().filter(|d| *d != id));
                dep_ids.sort_unstable();
            } else if let Some(ext) = &ext_refs {
                dep_ids.extend(ext.iter().copied().filter(|d| *d != id));
            }
            let cap_ids: Box<[BindId]> =
                captures.iter().copied().filter(|d| *d != id).collect();
            let called_ids: Box<[(BindId, u8)]> =
                called.iter().copied().filter(|(d, _)| *d != id).collect();
            if !impure
                && !s.reads.all
                && !s.reads.refs
                && !untraced
                && dep_ids.is_empty()
                && cap_ids.is_empty()
                && called_ids.is_empty()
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
                    called_ids,
                    varies_epoch: 0,
                    varies: false,
                },
                &mut fresh,
                &mut touched,
            );
        }
    }
    for caps in graph.captures.values() {
        for &(cap_id, c) in caps.iter() {
            if ctx.env.by_id.get(&cap_id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env)) {
                merge_bind_reads(
                    &mut map,
                    cap_id,
                    BindReads { ids: Box::new([c.live_id]), ..Default::default() },
                    &mut fresh,
                    &mut touched,
                );
            }
        }
    }
    record_deref_and_catch_reads(graph, ctx, &mut map, &mut fresh, &mut touched);
    RecordedBinds { deferred, touched, fresh }
}

fn bind_visible_in(ctx: &CompileCtx, id: BindId, scope: &ModPath) -> bool {
    ctx.env.by_id.get(&id).is_none_or(|b| {
        scope_is_under(scope, &b.scope)
            || !Path::basename(&**b.scope).is_some_and(is_block_component)
    })
}

fn may_hold_ref(t: &Type, env: &Env) -> bool {
    fn walk(
        t: &Type,
        env: &Env,
        seen: &mut AHashSet<TypeDefId>,
        seen_abs: &mut AHashSet<AbstractId>,
        cells: &mut PinnedNodeSet,
    ) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::ByRef(..) | Type::Any => true,
            Type::Bottom | Type::Primitive(_) | Type::Hole => false,
            Type::Bound(b) => !matches!(
                b,
                Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
                    | Bound::Singleton
                    | Bound::OneNumber
            ),
            Type::TVar(tv) => {
                if !cells.insert_id(tv.cell_addr()) {
                    return false;
                }
                match tv.binding() {
                    Some(b) => walk(&b, env, seen, seen_abs, cells),
                    None => true,
                }
            }
            Type::Rigid(_) | Type::Scheme(_) | Type::Param(_) | Type::Local(_) => true,
            Type::Settled(s) => walk(&s.typ, env, seen, seen_abs, cells),
            Type::Fn(ft) => walk(&ft.rtype, env, seen, seen_abs, cells),
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.insert(id) {
                        return false;
                    }
                    let r = walk(&expanded, env, seen, seen_abs, cells);
                    seen.remove(&id);
                    r
                }
                None => true,
            },
            Type::Abstract { id, params } => {
                if params.iter().any(|p| walk(p, env, seen, seen_abs, cells)) {
                    return true;
                }
                let Some(rep) = env.abstract_reps.get(id) else { return false };
                if !seen_abs.insert(*id) {
                    return false;
                }
                let r = walk(&rep.instantiate_with(params), env, seen, seen_abs, cells);
                seen_abs.remove(id);
                r
            }
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(f) => walk(&f, env, seen, seen_abs, cells),
                None => true,
            },
            Type::Tuple(ts) | Type::Set(ts) => {
                ts.iter().any(|m| walk(m, env, seen, seen_abs, cells))
            }
            Type::Struct(fs) => {
                fs.iter().any(|(_, m, _)| walk(m, env, seen, seen_abs, cells))
            }
            Type::Variant(_, ts, _) => {
                ts.iter().any(|m| walk(m, env, seen, seen_abs, cells))
            }
            Type::Array(e) | Type::List(e) | Type::Error(e) => {
                walk(e, env, seen, seen_abs, cells)
            }
            Type::Map(kv) => {
                walk(&kv.key, env, seen, seen_abs, cells)
                    || walk(&kv.value, env, seen, seen_abs, cells)
            }
        })
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    let mut seen_abs: LPooled<AHashSet<AbstractId>> = LPooled::take();
    let mut cells = PinnedNodeSet::new();
    walk(t, env, &mut seen, &mut seen_abs, &mut cells)
}

fn bind_returns_fn(ctx: &CompileCtx, id: BindId) -> bool {
    let Some(b) = ctx.env.by_id.get(&id) else { return false };
    let t = match &b.typ.resolve_tvars() {
        Type::Settled(s) => s.typ.clone(),
        other => other.clone(),
    };
    match &t {
        Type::Fn(ft) => ft.rtype.may_hold_fn(&ctx.env),
        Type::Set(ts) => ts.iter().any(|m| {
            let m = m.resolve_tvars();
            matches!(&m, Type::Fn(ft) if ft.rtype.may_hold_fn(&ctx.env))
        }),
        _ => false,
    }
}

/// Expand `seed` reads into `out` (and called reads with call depth into
/// `out_called`), resolving any binding outside `target_scope` through `map`
/// so writes or raises from inside helper functions reach the caller-visible
/// bindings they came from. Calls `watch` on every invisible binding whose
/// `map` entry is inspected so the worklist re-runs if that entry grows.
#[allow(clippy::too_many_arguments)]
fn expand_reads_for_scope(
    ctx: &CompileCtx,
    map: &TrackedMap<BindId, BindReads>,
    target: BindId,
    target_scope: Option<&ModPath>,
    seed: &[BindId],
    seed_called: &[(BindId, u8)],
    out: &mut Vec<BindId>,
    out_called: &mut Vec<(BindId, u8)>,
    mut watch: impl FnMut(BindId),
) {
    let mut seen: LPooled<IntMap<BindId, u8>> = LPooled::take();
    let mut stack: LPooled<Vec<(BindId, u8)>> = LPooled::take();
    for &id in seed {
        stack.push((id, super::called_depth(seed_called, id)));
    }
    while let Some((id, depth)) = stack.pop() {
        if id == target {
            continue;
        }
        let prev = seen.get(&id).copied();
        if prev.is_some_and(|p| p >= depth) {
            continue;
        }
        seen.insert(id, prev.map_or(depth, |p| p.max(depth)));
        let visible = target_scope.is_none_or(|sc| bind_visible_in(ctx, id, sc));
        if visible {
            out.push(id);
            if depth > 0 {
                out_called.push((id, depth));
            }
        } else {
            watch(id);
            if let Some(deps) = map.get(&id) {
                for &d in deps.ids.iter() {
                    let cd = super::called_depth(&deps.called_ids, d);
                    stack.push((d, depth.saturating_add(cd).min(super::MAX_CALL_DEPTH)));
                }
                if depth > 0 || ctx.var_written(id) || bind_returns_fn(ctx, id) {
                    let rem = depth.saturating_sub(1);
                    for &d in deps.captures.iter() {
                        let cd = super::called_depth(&deps.called_ids, d);
                        stack
                            .push((d, rem.saturating_add(cd).min(super::MAX_CALL_DEPTH)));
                    }
                }
            }
        }
    }
    out.sort_unstable();
    out.dedup();
    super::dedup_called(out_called);
}

// CR claude for claude: [perf/low] The build is cubic in a chain of function variables
// written through references: `let mut v1 = |x| v0(x) + 1; let r1 = &mut v1; *r1 <- k ~
// v0` and so on takes 3.2 G instructions at 200 and 18.5 G at 400, where ee2c0d2c3
// takes 1.05 G and 1.22 G. This repeats a walk of everything reached for each `*r <-`
// until nothing changes. A worklist of the bindings that gained a read would do. Only a
// contrived program has such a chain. probe:
// design/review-2026-12-26/repro/rev1229-50-deref-chain-cubic.py (rev1229-50)
// 2026-12-29 gemini: Fixed: replaced the repeated full-graph fixpoint walk in
// record_deref_and_catch_reads with a precomputed WorkItem worklist keyed by a
// reverse-dependency map, bounding ConnectDeref target walks by byref_chain and
// may_hold_ref. Pin: analysis::test::deref_fn_chain_records_reads_linearly.
// 2026-12-29 claude: Its probe is linear now: 1.2 G instructions at 400, from 18.5 G.
// The same walk now runs for plain `<-` chains, which 381c57248 recorded once: 400 take
// 12.5 G against 1.4 G, and 800 take 99.5 G against 1.9 G. Each connect expands its
// whole chain again whenever anything it watched grows. Take them in the order they
// depend on each other, or pass on only what was added. The test covers only `*r <-`.
// probe: design/review-2026-12-26/repro/rev1229-50-connect-chain-cubic.py
#[cfg(test)]
thread_local! {
    pub(super) static DEREF_WORK_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// Record reads of `x <- rhs` (`Connect`), `*r <- rhs` (`ConnectDeref`) onto
/// reachable mutable target bindings, and reads of `?` raises onto
/// function-holding `catch(e)` / `try` error binders via a dependency worklist.
fn record_deref_and_catch_reads<'a>(
    graph: &StaticCallGraph<'a>,
    ctx: &CompileCtx,
    map: &mut TrackedMap<BindId, BindReads>,
    fresh: &mut IntSet<BindId>,
    touched: &mut Vec<BindId>,
) {
    let mut seen_nodes: LPooled<AddrSet> = LPooled::take();
    let mut work: LPooled<Vec<&'a Node>> = LPooled::take();
    for g in graph.instances.values() {
        work.push(g.body());
    }
    for (children, _, _, _) in graph.blocks.iter() {
        for n in children.iter() {
            work.push(n);
        }
    }
    for (m, _) in graph.machines.iter() {
        for s in m.steps.iter() {
            for n in s.nodes.iter() {
                work.push(n);
            }
        }
    }
    for b in graph.binds.iter() {
        work.push(&b.node);
    }
    for c in graph.connects.iter() {
        work.push(&c.node);
    }
    for sel in graph.selects.iter() {
        work.push(&sel.arg.node);
        for (_, arm) in sel.arms.iter() {
            work.push(arm);
        }
    }
    let mut try_bind_cands: LPooled<AHashMap<CompactString, SmallVec<[BindId; 2]>>> =
        LPooled::take();
    for b in graph.binds.iter() {
        b.pattern.ids(&mut |id| {
            if let Some(bind) = ctx.env.by_id.get(&id)
                && matches!(bind.binder, Some(Binder::Catch))
            {
                try_bind_cands.entry(bind.name.clone()).or_default().push(id);
            }
        });
    }
    let mut derefs: LPooled<Vec<&'a crate::node::ConnectDeref>> = LPooled::take();
    let mut qops: LPooled<Vec<(BindId, &'a Node)>> = LPooled::take();
    let mut try_captures: LPooled<IntMap<BindId, BindId>> = LPooled::take();
    while let Some(node) = work.pop() {
        if !seen_nodes.insert(node as *const Node as usize) {
            continue;
        }
        match node.view() {
            NodeView::ConnectDeref(cd) => derefs.push(cd),
            NodeView::Qop(q) => {
                if let Some(h) = q.handler() {
                    qops.push((h.id().0, &q.n));
                }
            }
            NodeView::Catch(c) => {
                if let ExprKind::Catch(ce) = &c.spec.kind
                    && let CatchRole::Try { capture, .. } = &ce.role
                    && let Some(cb) = ctx.env.by_id.get(&c.bind_id)
                    && let Some(cands) = try_bind_cands.get(capture.as_str())
                    && let Some(&cap_id) = cands
                        .iter()
                        .filter(|id| {
                            ctx.env
                                .by_id
                                .get(id)
                                .is_some_and(|b| scope_is_under(&cb.scope, &b.scope))
                        })
                        .max_by_key(|id| {
                            ctx.env.by_id.get(id).map_or(0, |b| b.scope.len())
                        })
                {
                    try_captures.insert(c.bind_id, cap_id);
                }
            }
            _ => (),
        }
        node.for_each_child(&mut |c| work.push(c));
    }
    enum WorkItem {
        Connect {
            target: BindId,
            raw_caps: LPooled<Vec<BindId>>,
            raw_called: LPooled<Vec<(BindId, u8)>>,
            untraced: bool,
        },
        Deref {
            src_id: BindId,
            raw_caps: LPooled<Vec<BindId>>,
            raw_called: LPooled<Vec<(BindId, u8)>>,
            untraced: bool,
        },
        Qop {
            catch_id: BindId,
            catch_holds: bool,
            try_cap: Option<BindId>,
            raw_refs: LPooled<Vec<BindId>>,
            raw_caps: LPooled<Vec<BindId>>,
            raw_called: LPooled<Vec<(BindId, u8)>>,
            untraced: bool,
        },
    }
    let mut items: LPooled<Vec<WorkItem>> = LPooled::take();
    for c in graph.connects.iter() {
        if !ctx.env.by_id.get(&c.id).is_some_and(|b| b.typ.reaches_out(&ctx.env)) {
            continue;
        }
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        c.node.refs(&mut refs);
        refs.with_external_refs(|d| raw_caps.push(d));
        let untraced = collect_rhs_captures(&c.node, &mut raw_caps);
        let mut raw_called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
        collect_called_fns(&c.node, ctx, &mut raw_called);
        collect_rhs_lambda_called_captures(&c.node, ctx, &mut raw_called);
        raw_caps.retain(|d| *d != c.id);
        raw_caps.sort_unstable();
        raw_caps.dedup();
        raw_called.retain(|(d, _)| *d != c.id);
        super::dedup_called(&mut raw_called);
        if untraced || !raw_caps.is_empty() || !raw_called.is_empty() {
            items.push(WorkItem::Connect {
                target: c.id,
                raw_caps,
                raw_called,
                untraced,
            });
        }
    }
    for &cd in derefs.iter() {
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        cd.rhs.refs(&mut refs);
        refs.with_external_refs(|d| raw_caps.push(d));
        let untraced = collect_rhs_captures(&cd.rhs, &mut raw_caps);
        let mut raw_called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
        collect_called_fns(&cd.rhs, ctx, &mut raw_called);
        collect_rhs_lambda_called_captures(&cd.rhs, ctx, &mut raw_called);
        raw_caps.sort_unstable();
        raw_caps.dedup();
        super::dedup_called(&mut raw_called);
        items.push(WorkItem::Deref { src_id: cd.src_id, raw_caps, raw_called, untraced });
    }
    for &(catch_id, raised_node) in qops.iter() {
        let try_cap = try_captures.get(&catch_id).copied();
        let catch_holds =
            ctx.env.by_id.get(&catch_id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env));
        let cap_holds = try_cap.is_some_and(|id| {
            ctx.env.by_id.get(&id).is_some_and(|b| b.typ.may_hold_fn(&ctx.env))
        });
        if !catch_holds && !cap_holds {
            continue;
        }
        let mut raw_refs: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        raised_node.refs(&mut refs);
        refs.with_external_refs(|d| raw_refs.push(d));
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(raised_node, &mut raw_caps);
        let mut raw_called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
        collect_called_fns(raised_node, ctx, &mut raw_called);
        collect_rhs_lambda_called_captures(raised_node, ctx, &mut raw_called);
        raw_refs.sort_unstable();
        raw_refs.dedup();
        raw_caps.sort_unstable();
        raw_caps.dedup();
        super::dedup_called(&mut raw_called);
        items.push(WorkItem::Qop {
            catch_id,
            catch_holds,
            try_cap: cap_holds.then_some(try_cap).flatten(),
            raw_refs,
            raw_caps,
            raw_called,
            untraced,
        });
    }
    if items.is_empty() {
        return;
    }
    let mut dependents: LPooled<IntMap<BindId, SmallVec<[usize; 2]>>> = LPooled::take();
    let mut queue: LPooled<Vec<usize>> = (0..items.len()).collect();
    let mut queued: LPooled<Vec<bool>> = LPooled::take();
    queued.resize(items.len(), true);
    let watch = |dependents: &mut IntMap<BindId, SmallVec<[usize; 2]>>,
                 bind: BindId,
                 idx: usize| {
        let list = dependents.entry(bind).or_default();
        if !list.contains(&idx) {
            list.push(idx);
        }
    };
    let notify = |dependents: &IntMap<BindId, SmallVec<[usize; 2]>>,
                  queue: &mut Vec<usize>,
                  queued: &mut [bool],
                  target: BindId| {
        if let Some(deps) = dependents.get(&target) {
            for &dep in deps.iter() {
                if !queued[dep] {
                    queued[dep] = true;
                    queue.push(dep);
                }
            }
        }
    };
    let mut t_caps: LPooled<Vec<BindId>> = LPooled::take();
    let mut t_called: LPooled<Vec<(BindId, u8)>> = LPooled::take();
    let mut dep_ids: LPooled<Vec<BindId>> = LPooled::take();
    let mut cap_ids: LPooled<Vec<BindId>> = LPooled::take();
    let mut seen_src: LPooled<IntSet<BindId>> = LPooled::take();
    let mut src_stack: LPooled<Vec<BindId>> = LPooled::take();
    let mut targets: LPooled<Vec<BindId>> = LPooled::take();
    while let Some(idx) = queue.pop() {
        #[cfg(test)]
        DEREF_WORK_STEPS.with(|c| c.set(c.get() + 1));
        queued[idx] = false;
        match &items[idx] {
            WorkItem::Connect { target, raw_caps, raw_called, untraced } => {
                t_caps.clear();
                t_called.clear();
                let scope = ctx.env.by_id.get(target).map(|b| &b.scope);
                expand_reads_for_scope(
                    ctx,
                    map,
                    *target,
                    scope,
                    raw_caps,
                    raw_called,
                    &mut t_caps,
                    &mut t_called,
                    |b| watch(&mut dependents, b, idx),
                );
                if *untraced || !t_caps.is_empty() || !t_called.is_empty() {
                    let before = touched.len();
                    merge_bind_reads(
                        map,
                        *target,
                        BindReads {
                            untraced: *untraced,
                            captures: t_caps.drain(..).collect(),
                            called_ids: t_called.drain(..).collect(),
                            ..Default::default()
                        },
                        fresh,
                        touched,
                    );
                    if touched.len() > before {
                        notify(&dependents, &mut queue, &mut queued, *target);
                    }
                }
            }
            WorkItem::Deref { src_id, raw_caps, raw_called, untraced } => {
                seen_src.clear();
                src_stack.clear();
                targets.clear();
                src_stack.push(*src_id);
                while let Some(cur) = src_stack.pop() {
                    #[cfg(test)]
                    DEREF_WORK_STEPS.with(|c| c.set(c.get() + 1));
                    if !seen_src.insert(cur) {
                        continue;
                    }
                    if let Some(&chained) = ctx.env.byref_chain.get(&cur) {
                        for alias in ctx.static_callees.variable(chained) {
                            if ctx.var_written(alias)
                                && ctx
                                    .env
                                    .by_id
                                    .get(&alias)
                                    .is_some_and(|b| b.typ.reaches_out(&ctx.env))
                            {
                                targets.push(alias);
                            }
                        }
                        continue;
                    }
                    let is_target = cur != *src_id && ctx.var_written(cur);
                    if is_target
                        && ctx
                            .env
                            .by_id
                            .get(&cur)
                            .is_some_and(|b| b.typ.reaches_out(&ctx.env))
                    {
                        targets.push(cur);
                    }
                    if is_target
                        && !ctx
                            .env
                            .by_id
                            .get(&cur)
                            .is_none_or(|b| may_hold_ref(&b.typ, &ctx.env))
                    {
                        continue;
                    }
                    for alias in ctx.static_callees.variable(cur) {
                        if alias != cur {
                            src_stack.push(alias);
                        }
                    }
                    watch(&mut dependents, cur, idx);
                    if let Some(deps) = map.get(&cur) {
                        for &d in deps.ids.iter().chain(deps.captures.iter()) {
                            src_stack.push(d);
                        }
                    }
                }
                targets.sort_unstable();
                targets.dedup();
                for target in targets.drain(..) {
                    t_caps.clear();
                    t_called.clear();
                    let scope = ctx.env.by_id.get(&target).map(|b| &b.scope);
                    expand_reads_for_scope(
                        ctx,
                        map,
                        target,
                        scope,
                        raw_caps,
                        raw_called,
                        &mut t_caps,
                        &mut t_called,
                        |b| watch(&mut dependents, b, idx),
                    );
                    if *untraced || !t_caps.is_empty() || !t_called.is_empty() {
                        let before = touched.len();
                        merge_bind_reads(
                            map,
                            target,
                            BindReads {
                                untraced: *untraced,
                                captures: t_caps.drain(..).collect(),
                                called_ids: t_called.drain(..).collect(),
                                ..Default::default()
                            },
                            fresh,
                            touched,
                        );
                        if touched.len() > before {
                            notify(&dependents, &mut queue, &mut queued, target);
                        }
                    }
                }
            }
            WorkItem::Qop {
                catch_id,
                catch_holds,
                try_cap,
                raw_refs,
                raw_caps,
                raw_called,
                untraced,
            } => {
                if *catch_holds {
                    dep_ids.clear();
                    cap_ids.clear();
                    t_called.clear();
                    let scope = ctx.env.by_id.get(catch_id).map(|b| &b.scope);
                    expand_reads_for_scope(
                        ctx,
                        map,
                        *catch_id,
                        scope,
                        raw_refs,
                        raw_called,
                        &mut dep_ids,
                        &mut t_called,
                        |b| watch(&mut dependents, b, idx),
                    );
                    expand_reads_for_scope(
                        ctx,
                        map,
                        *catch_id,
                        scope,
                        raw_caps,
                        raw_called,
                        &mut cap_ids,
                        &mut t_called,
                        |b| watch(&mut dependents, b, idx),
                    );
                    super::dedup_called(&mut t_called);
                    if *untraced
                        || !dep_ids.is_empty()
                        || !cap_ids.is_empty()
                        || !t_called.is_empty()
                    {
                        let before = touched.len();
                        merge_bind_reads(
                            map,
                            *catch_id,
                            BindReads {
                                impure: true,
                                untraced: *untraced,
                                ids: dep_ids.drain(..).collect(),
                                captures: cap_ids.drain(..).collect(),
                                called_ids: t_called.drain(..).collect(),
                                ..Default::default()
                            },
                            fresh,
                            touched,
                        );
                        if touched.len() > before {
                            notify(&dependents, &mut queue, &mut queued, *catch_id);
                        }
                    }
                }
                if let Some(cap_id) = try_cap {
                    dep_ids.clear();
                    cap_ids.clear();
                    t_called.clear();
                    let scope = ctx.env.by_id.get(cap_id).map(|b| &b.scope);
                    expand_reads_for_scope(
                        ctx,
                        map,
                        *cap_id,
                        scope,
                        raw_refs,
                        raw_called,
                        &mut dep_ids,
                        &mut t_called,
                        |b| watch(&mut dependents, b, idx),
                    );
                    expand_reads_for_scope(
                        ctx,
                        map,
                        *cap_id,
                        scope,
                        raw_caps,
                        raw_called,
                        &mut cap_ids,
                        &mut t_called,
                        |b| watch(&mut dependents, b, idx),
                    );
                    super::dedup_called(&mut t_called);
                    if *untraced
                        || !dep_ids.is_empty()
                        || !cap_ids.is_empty()
                        || !t_called.is_empty()
                    {
                        let before = touched.len();
                        merge_bind_reads(
                            map,
                            *cap_id,
                            BindReads {
                                impure: true,
                                untraced: *untraced,
                                ids: dep_ids.drain(..).collect(),
                                captures: cap_ids.drain(..).collect(),
                                called_ids: t_called.drain(..).collect(),
                                ..Default::default()
                            },
                            fresh,
                            touched,
                        );
                        if touched.len() > before {
                            notify(&dependents, &mut queue, &mut queued, *cap_id);
                        }
                    }
                }
            }
        }
    }
}

/// Close `reads` transitively over the initializers of every binding it names
/// (and interface-pair aliases of each reached binding), skipping bindings in
/// `step_bound` whose steps sleep once passed or whose `seqq` capture is snapshotted.
fn close_reads(
    reads: &mut Vars,
    bind_reads: &TrackedMap<BindId, BindReads>,
    step_bound: &IntSet<BindId>,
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
        if step_bound.contains(&id)
            || ctx
                .env
                .by_id
                .get(&id)
                .is_some_and(|b| matches!(b.binder, Some(Binder::Catch)))
        {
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
    let mut step_bound: LPooled<IntSet<BindId>> = LPooled::take();
    for (m, _) in machines.iter() {
        for s in m.steps.iter() {
            for n in s.nodes.iter() {
                match n.view() {
                    NodeView::Bind(b) => b.pattern.ids(&mut |id| {
                        step_bound.insert(id);
                    }),
                    NodeView::Select(sel) => {
                        for (p, _) in sel.arms.iter() {
                            p.structure_predicate.ids(&mut |id| {
                                step_bound.insert(id);
                            });
                        }
                    }
                    _ => (),
                }
            }
        }
    }
    for caps in captures.values() {
        for &(cap_id, _) in caps.iter() {
            step_bound.insert(cap_id);
        }
    }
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
            close_reads(&mut a.reads, &bind_reads, &step_bound, ctx);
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
