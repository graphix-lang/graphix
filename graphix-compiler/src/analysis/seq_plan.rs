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
        CatchRole, Expr, ExprKind, LambdaBody, ModPath, ModuleKind, SeqKind, SeqTrigger,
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
    typ::HoldsMemo,
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::CompactString;
use netidx_core::path::Path;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cmp::Reverse, collections::BinaryHeap, sync::atomic::Ordering};
use triomphe::Arc;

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

/// Per-pass type predicate memos shared across `record_bind_reads` and
/// `record_deref_and_catch_reads` so DAG types are walked once.
#[derive(Default)]
struct TypeMemos {
    fn_memo: HoldsMemo,
    prod_memo: HoldsMemo,
    ref_memo: HoldsMemo,
    reaches_memo: HoldsMemo,
}

/// Collect captured `BindId`s of all lambda literals under `rhs` into `out`,
/// captures of fn-returning lambda literals (`rtype.may_hold_fn`) into
/// `fn_out`, and whether any lambda lacked a checked capture table or `rhs`
/// held a dynamic module.
fn collect_rhs_captures(
    rhs: &Node,
    env: &Env,
    fn_memo: &mut HoldsMemo,
    out: &mut Vec<BindId>,
    fn_out: &mut Vec<BindId>,
) -> bool {
    let mut untraced = false;
    fusion::for_each_node(rhs, &mut |n| match n.view() {
        NodeView::Lambda(l) => match l.def_value().downcast_ref::<LambdaDef>() {
            Some(def) if def.is_builtin() || def.is_collection() => (),
            Some(def) if def.table.get().is_some() => {
                let returns_fn = def.sig().rtype.may_hold_fn_in(env, fn_memo);
                def.captured_ids(&mut |id| {
                    out.push(id);
                    if returns_fn {
                        fn_out.push(id);
                    }
                });
            }
            _ => untraced = true,
        },
        NodeView::Module(m) if is_dynamic_module(m) => untraced = true,
        _ => (),
    });
    untraced
}

/// Whether `rhs` (outside nested lambda bodies) contains a call whose result
/// may hold a function.
fn rhs_calls_fn(rhs: &Node, env: &Env, fn_memo: &mut HoldsMemo) -> bool {
    let mut found = false;
    fusion::for_each_node(rhs, &mut |n| {
        if !found
            && let NodeView::CallSite(cs) = n.view()
            && cs.typ().may_hold_fn_in(env, fn_memo)
        {
            found = true;
        }
    });
    found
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
        fn_captures: LPooled<Vec<BindId>>,
        calls_fn: bool,
        untraced: bool,
        impure: bool,
        is_step: bool,
    }
    let mut entries: LPooled<Vec<Entry<'a>>> = LPooled::take();
    let mut has_callees = false;
    let mut memos = TypeMemos::default();
    let mut push_rhs = |ids: SmallVec<[BindId; 2]>, rhs: &'a Node, is_step: bool| {
        let (impure, purity_callees) = rhs_purity(rhs, graph, ctx);
        let mut s = Summary::default();
        let mut cs = SmallVec::new();
        let mut captures: LPooled<Vec<BindId>> = LPooled::take();
        let mut fn_captures: LPooled<Vec<BindId>> = LPooled::take();
        let mut calls_fn = false;
        let mut untraced = false;
        let holds_fn = ids.iter().any(|id| {
            ctx.env
                .by_id
                .get(id)
                .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo))
        });
        let step_holds_fn = is_step && holds_fn;
        if !is_step || step_holds_fn {
            local_summary(rhs, None, graph, ctx, Detail::Ids, &mut s, &mut cs);
            has_callees |= !cs.is_empty();
            untraced = collect_rhs_captures(
                rhs,
                &ctx.env,
                &mut memos.fn_memo,
                &mut captures,
                &mut fn_captures,
            );
            if holds_fn {
                calls_fn = rhs_calls_fn(rhs, &ctx.env, &mut memos.fn_memo);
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
                    && fn_captures.is_empty()
                    && !calls_fn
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
            fn_captures,
            calls_fn,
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
                    impure: true,
                    dyn_export: true,
                    untraced: true,
                    ..Default::default()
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
            BindReads { all: true, impure: true, untraced: true, ..Default::default() },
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
        let mut fn_caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(
            &b.node,
            &ctx.env,
            &mut memos.fn_memo,
            &mut caps,
            &mut fn_caps,
        );
        if caps.is_empty() && fn_caps.is_empty() && !untraced {
            continue;
        }
        caps.sort_unstable();
        caps.dedup();
        fn_caps.sort_unstable();
        fn_caps.dedup();
        b.pattern.ids(&mut |id| {
            let cap_ids: Box<[BindId]> =
                caps.iter().copied().filter(|d| *d != id).collect();
            let fn_cap_ids: Box<[BindId]> =
                fn_caps.iter().copied().filter(|d| *d != id).collect();
            if untraced || !cap_ids.is_empty() || !fn_cap_ids.is_empty() {
                merge_bind_reads(
                    &mut map,
                    id,
                    BindReads {
                        untraced,
                        captures: cap_ids,
                        fn_captures: fn_cap_ids,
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
        mut fn_captures,
        calls_fn,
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
                ctx.env
                    .by_id
                    .get(id)
                    .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo))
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
            && fn_captures.is_empty()
            && !calls_fn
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
        fn_captures.sort_unstable();
        fn_captures.dedup();
        for id in ids {
            if is_step
                && !ctx
                    .env
                    .by_id
                    .get(&id)
                    .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo))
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
            let fn_cap_ids: Box<[BindId]> =
                fn_captures.iter().copied().filter(|d| *d != id).collect();
            if !impure
                && !s.reads.all
                && !s.reads.refs
                && !calls_fn
                && !untraced
                && dep_ids.is_empty()
                && cap_ids.is_empty()
                && fn_cap_ids.is_empty()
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
                    calls_fn,
                    ids: dep_ids.drain(..).collect(),
                    captures: cap_ids,
                    fn_captures: fn_cap_ids,
                    writes: Box::new([]),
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
            if ctx
                .env
                .by_id
                .get(&cap_id)
                .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo))
            {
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
    record_deref_and_catch_reads(
        graph,
        ctx,
        &mut map,
        &mut fresh,
        &mut touched,
        &mut memos,
    );
    RecordedBinds { deferred, touched, fresh }
}

fn bind_visible_in(ctx: &CompileCtx, id: BindId, scope: &ModPath) -> bool {
    ctx.env.by_id.get(&id).is_none_or(|b| {
        scope_is_under(scope, &b.scope)
            || !Path::basename(&**b.scope).is_some_and(is_block_component)
    })
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum ExpandKind {
    /// Direct value flow (`ids` + `writes`, plus `fn_captures` when
    /// `call_deps`), also projecting any uncalled `fn_captures` into `fn_caps`
    /// and any `captures` into `caps`.
    Value(bool),
    /// Captures of fn-returning closures (`ids` + `writes` + `fn_captures`).
    FnCaps,
    /// All closure captures (`ids` + `writes` + `captures`).
    AllCaps,
}

#[derive(Clone, Default)]
struct Expanded {
    writes: Option<Arc<[BindId]>>,
    fn_caps: Option<Arc<[BindId]>>,
    caps: Option<Arc<[BindId]>>,
    calls_fn: bool,
}

fn finish_ids(ids: &mut SmallVec<[BindId; 4]>) -> Option<Arc<[BindId]>> {
    if ids.is_empty() {
        return None;
    }
    ids.sort_unstable();
    ids.dedup();
    Some(Arc::from_iter(ids.iter().copied()))
}

fn extend_ids(dst: &mut SmallVec<[BindId; 4]>, src: &[BindId]) {
    if src.is_empty() {
        return;
    }
    dst.extend_from_slice(src);
    if dst.len() > 32 {
        dst.sort_unstable();
        dst.dedup();
    }
}

struct ScopeMemo {
    scope_id: usize,
    /// Memoized expansion of invisible `(BindId, ExpandKind)` into visible
    /// bindings of `scope_id`.
    entries: LPooled<AHashMap<(BindId, ExpandKind), Expanded>>,
}

impl ScopeMemo {
    fn new() -> Self {
        Self { scope_id: usize::MAX, entries: LPooled::take() }
    }

    fn reset_for(&mut self, scope_id: usize) {
        if self.scope_id != scope_id {
            self.entries.clear();
            self.scope_id = scope_id;
        }
    }

    fn invalidate(&mut self, scope_id: usize) {
        if self.scope_id == scope_id {
            self.entries.clear();
        }
    }
}

// XCR claude for claude: [bug/medium] A function that is stored or handed on, and not
// called where it stands, no longer passes on what it captures. A component nested in
// itself whose callback is stored through a helper starts its count over when it is
// shown again: `0 0 1 2 -1 -1 0 1 2 2`, where a09a539e8 goes on with `3 4 5 5`. By the
// same loss a `seqq` step reads an old value of a variable written through a stored
// closure: `100 101 101` for `101 102 103`. `make_frame` follows `fn_captures` only `if
// call_deps`; before (rev1229-48)'s fix the captures were followed when the variable is
// written or gives back a function. Tried: always follow them. Both are right again,
// and the compiler and language tests pass. Pin both. probe:
// design/review-2026-12-26/repro/rev1231-06-stored-callback-loses-state.gx,
// rev1231-06-seqq-reads-old-value.gx (rev1231-06)
// 2026-12-29 gemini: Fixed: expanded ScopeMemo/expand_invisible_tarjan with
// ExpandKind::{Value,FnCaps,AllCaps} so invisible bindings referenced by <- / *r <- / ?
// project uncalled fn_captures into fn_captures (preserving stored-callback ownership
// across sleep) and all closure captures into captures (keeping seqq live-capture
// tracking accurate for mutable, immutable, and wrapper stored closures) while leaving
// direct-write Value flow and linear SCC memoization intact. Pins:
// lang::functions::rev1231_06_stored_callback_keeps_state_across_sleep and
// lang::functions::rev1231_06_seqq_reads_fresh_value_written_through_stored_closure
// (all 4 modes, FuseExpect::Jit), plus
// analysis::test::connect_fn_chain_records_reads_linearly.
/// Iteratively expand invisible `(start, kind)` into visible bindings of
/// `scope` using Tarjan's SCC algorithm, caching every reached SCC in `memo`
/// so repeated queries within the same scope run in O(1).
#[allow(clippy::too_many_arguments)]
fn expand_invisible_tarjan(
    ctx: &CompileCtx,
    map: &TrackedMap<BindId, BindReads>,
    scope: &ModPath,
    scope_id: usize,
    start: (BindId, ExpandKind),
    memo: &mut ScopeMemo,
    memos: &mut TypeMemos,
    watch_scope: &mut impl FnMut(BindId, usize),
) -> Expanded {
    if let Some(hit) = memo.entries.get(&start) {
        return hit.clone();
    }
    struct Frame {
        key: (BindId, ExpandKind),
        index: usize,
        lowlink: usize,
        neighbors: SmallVec<[(BindId, ExpandKind); 4]>,
        next_edge: usize,
        writes: SmallVec<[BindId; 4]>,
        fn_caps: SmallVec<[BindId; 4]>,
        caps: SmallVec<[BindId; 4]>,
        calls_fn: bool,
    }
    let mut next_index = 1usize;
    let mut index_of: LPooled<AHashMap<(BindId, ExpandKind), usize>> = LPooled::take();
    let mut on_stack: LPooled<AHashSet<(BindId, ExpandKind)>> = LPooled::take();
    let mut tarjan_stack: LPooled<Vec<(BindId, ExpandKind)>> = LPooled::take();
    let mut dfs: LPooled<Vec<Frame>> = LPooled::take();

    let make_frame = |key: (BindId, ExpandKind),
                      index: usize,
                      memos: &mut TypeMemos,
                      watch_scope: &mut dyn FnMut(BindId, usize)|
     -> Frame {
        #[cfg(test)]
        DEREF_WORK_STEPS.with(|c| c.set(c.get() + 1));
        watch_scope(key.0, scope_id);
        let mut neighbors: SmallVec<[(BindId, ExpandKind); 4]> = SmallVec::new();
        let mut writes: SmallVec<[BindId; 4]> = SmallVec::new();
        let mut fn_caps: SmallVec<[BindId; 4]> = SmallVec::new();
        let mut caps: SmallVec<[BindId; 4]> = SmallVec::new();
        let mut calls_fn = false;
        if let Some(deps) = map.get(&key.0) {
            match key.1 {
                ExpandKind::Value(called) => {
                    let call_deps = called || deps.calls_fn;
                    calls_fn |= deps.calls_fn;
                    for &d in deps.ids.iter().chain(deps.writes.iter()) {
                        let d_called = call_deps
                            && ctx.bind_may_produce_fn_in(
                                d,
                                &mut memos.prod_memo,
                                &mut memos.fn_memo,
                            );
                        if bind_visible_in(ctx, d, scope) {
                            writes.push(d);
                            calls_fn |= d_called;
                        } else {
                            neighbors.push((d, ExpandKind::Value(d_called)));
                        }
                    }
                    for &d in deps.fn_captures.iter() {
                        if call_deps {
                            let d_called = ctx.bind_may_produce_fn_in(
                                d,
                                &mut memos.prod_memo,
                                &mut memos.fn_memo,
                            );
                            if bind_visible_in(ctx, d, scope) {
                                writes.push(d);
                                calls_fn |= d_called;
                            } else {
                                neighbors.push((d, ExpandKind::Value(d_called)));
                            }
                        } else if bind_visible_in(ctx, d, scope) {
                            fn_caps.push(d);
                        } else {
                            neighbors.push((d, ExpandKind::FnCaps));
                        }
                    }
                    for &d in deps.captures.iter() {
                        if bind_visible_in(ctx, d, scope) {
                            caps.push(d);
                        } else {
                            neighbors.push((d, ExpandKind::AllCaps));
                        }
                    }
                }
                ExpandKind::FnCaps => {
                    for &d in deps
                        .ids
                        .iter()
                        .chain(deps.writes.iter())
                        .chain(deps.fn_captures.iter())
                    {
                        if bind_visible_in(ctx, d, scope) {
                            fn_caps.push(d);
                        } else {
                            neighbors.push((d, ExpandKind::FnCaps));
                        }
                    }
                }
                ExpandKind::AllCaps => {
                    for &d in deps
                        .ids
                        .iter()
                        .chain(deps.writes.iter())
                        .chain(deps.captures.iter())
                    {
                        if bind_visible_in(ctx, d, scope) {
                            caps.push(d);
                        } else {
                            neighbors.push((d, ExpandKind::AllCaps));
                        }
                    }
                }
            }
        }
        Frame {
            key,
            index,
            lowlink: index,
            neighbors,
            next_edge: 0,
            writes,
            fn_caps,
            caps,
            calls_fn,
        }
    };

    index_of.insert(start, 0);
    on_stack.insert(start);
    tarjan_stack.push(start);
    dfs.push(make_frame(start, 0, memos, watch_scope));

    while let Some(frame) = dfs.last_mut() {
        if frame.next_edge < frame.neighbors.len() {
            let nbr = frame.neighbors[frame.next_edge];
            frame.next_edge += 1;
            if let Some(cached) = memo.entries.get(&nbr) {
                if let Some(w) = &cached.writes {
                    extend_ids(&mut frame.writes, w);
                }
                if let Some(fc) = &cached.fn_caps {
                    extend_ids(&mut frame.fn_caps, fc);
                }
                if let Some(c) = &cached.caps {
                    extend_ids(&mut frame.caps, c);
                }
                frame.calls_fn |= cached.calls_fn;
            } else if let Some(&nbr_idx) = index_of.get(&nbr) {
                if on_stack.contains(&nbr) {
                    frame.lowlink = frame.lowlink.min(nbr_idx);
                }
            } else {
                let idx = next_index;
                next_index += 1;
                index_of.insert(nbr, idx);
                on_stack.insert(nbr);
                tarjan_stack.push(nbr);
                dfs.push(make_frame(nbr, idx, memos, watch_scope));
            }
        } else {
            let mut finished = dfs.pop().expect("non-empty dfs stack");
            if finished.lowlink == finished.index {
                let res = Expanded {
                    writes: finish_ids(&mut finished.writes),
                    fn_caps: finish_ids(&mut finished.fn_caps),
                    caps: finish_ids(&mut finished.caps),
                    calls_fn: finished.calls_fn,
                };
                while let Some(w) = tarjan_stack.pop() {
                    on_stack.remove(&w);
                    memo.entries.insert(w, res.clone());
                    if w == finished.key {
                        break;
                    }
                }
                if let Some(parent) = dfs.last_mut() {
                    parent.lowlink = parent.lowlink.min(finished.lowlink);
                    if let Some(w) = &res.writes {
                        extend_ids(&mut parent.writes, w);
                    }
                    if let Some(fc) = &res.fn_caps {
                        extend_ids(&mut parent.fn_caps, fc);
                    }
                    if let Some(c) = &res.caps {
                        extend_ids(&mut parent.caps, c);
                    }
                    parent.calls_fn |= res.calls_fn;
                }
            } else if let Some(parent) = dfs.last_mut() {
                parent.lowlink = parent.lowlink.min(finished.lowlink);
                extend_ids(&mut parent.writes, &finished.writes);
                extend_ids(&mut parent.fn_caps, &finished.fn_caps);
                extend_ids(&mut parent.caps, &finished.caps);
                parent.calls_fn |= finished.calls_fn;
            }
        }
    }

    memo.entries.get(&start).cloned().unwrap_or_default()
}

/// Expand `raw_refs`, `raw_fn_caps`, and `raw_caps` into visible bindings of
/// `target_scope`, resolving any invisible binding through `map` with `memo`
/// so writes, stored closures, and raises from inside helper functions reach
/// the caller-visible bindings they came from in linear time.
#[allow(clippy::too_many_arguments)]
fn expand_reads_for_scope(
    ctx: &CompileCtx,
    map: &TrackedMap<BindId, BindReads>,
    target: BindId,
    target_scope: Option<(&ModPath, usize)>,
    raw_refs: &[BindId],
    raw_fn_caps: &[BindId],
    raw_caps: &[BindId],
    rhs_calls_fn: bool,
    memo: &mut ScopeMemo,
    memos: &mut TypeMemos,
    out_writes: &mut Vec<BindId>,
    out_fn_caps: &mut Vec<BindId>,
    out_caps: &mut Vec<BindId>,
    out_calls_fn: &mut bool,
    watch_scope: &mut impl FnMut(BindId, usize),
    record_user: &mut impl FnMut(usize),
) {
    let Some((scope, scope_id)) = target_scope else {
        out_writes.extend(raw_refs.iter().copied().filter(|&id| id != target));
        out_fn_caps.extend(raw_fn_caps.iter().copied().filter(|&id| id != target));
        out_caps.extend(raw_caps.iter().copied().filter(|&id| id != target));
        *out_calls_fn |= rhs_calls_fn;
        out_writes.sort_unstable();
        out_writes.dedup();
        out_fn_caps.sort_unstable();
        out_fn_caps.dedup();
        out_caps.sort_unstable();
        out_caps.dedup();
        return;
    };
    let mut used_memo = false;
    let mut ensure_memo = |memo: &mut ScopeMemo| {
        if !used_memo {
            memo.reset_for(scope_id);
            used_memo = true;
        }
    };
    for &id in raw_refs {
        if id == target {
            continue;
        }
        if bind_visible_in(ctx, id, scope) {
            out_writes.push(id);
            if rhs_calls_fn
                && ctx.bind_may_produce_fn_in(
                    id,
                    &mut memos.prod_memo,
                    &mut memos.fn_memo,
                )
            {
                *out_calls_fn = true;
            }
        } else {
            ensure_memo(memo);
            let start_called = rhs_calls_fn
                && ctx.bind_may_produce_fn_in(
                    id,
                    &mut memos.prod_memo,
                    &mut memos.fn_memo,
                );
            let exp = expand_invisible_tarjan(
                ctx,
                map,
                scope,
                scope_id,
                (id, ExpandKind::Value(start_called)),
                memo,
                memos,
                watch_scope,
            );
            if let Some(w) = &exp.writes {
                out_writes.extend(w.iter().copied().filter(|&d| d != target));
            }
            if let Some(fc) = &exp.fn_caps {
                out_fn_caps.extend(fc.iter().copied().filter(|&d| d != target));
            }
            if let Some(c) = &exp.caps {
                out_caps.extend(c.iter().copied().filter(|&d| d != target));
            }
            *out_calls_fn |= exp.calls_fn;
        }
    }
    for &id in raw_fn_caps {
        if id == target {
            continue;
        }
        if bind_visible_in(ctx, id, scope) {
            out_fn_caps.push(id);
        } else {
            ensure_memo(memo);
            let exp = expand_invisible_tarjan(
                ctx,
                map,
                scope,
                scope_id,
                (id, ExpandKind::FnCaps),
                memo,
                memos,
                watch_scope,
            );
            if let Some(fc) = &exp.fn_caps {
                out_fn_caps.extend(fc.iter().copied().filter(|&d| d != target));
            }
        }
    }
    for &id in raw_caps {
        if id == target {
            continue;
        }
        if bind_visible_in(ctx, id, scope) {
            out_caps.push(id);
        } else {
            ensure_memo(memo);
            let exp = expand_invisible_tarjan(
                ctx,
                map,
                scope,
                scope_id,
                (id, ExpandKind::AllCaps),
                memo,
                memos,
                watch_scope,
            );
            if let Some(c) = &exp.caps {
                out_caps.extend(c.iter().copied().filter(|&d| d != target));
            }
        }
    }
    if used_memo {
        record_user(scope_id);
    }
    out_writes.sort_unstable();
    out_writes.dedup();
    out_fn_caps.sort_unstable();
    out_fn_caps.dedup();
    out_caps.sort_unstable();
    out_caps.dedup();
}

#[cfg(test)]
thread_local! {
    pub(super) static DEREF_WORK_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// Record reads of `x <- rhs` (`Connect`), `*r <- rhs` (`ConnectDeref`) onto
/// reachable mutable target bindings, and reads of `?` raises onto
/// function-holding `catch(e)` / `try` error binders via a scope-ordered
/// dependency worklist with per-scope SCC memoization.
fn record_deref_and_catch_reads<'a>(
    graph: &StaticCallGraph<'a>,
    ctx: &CompileCtx,
    map: &mut TrackedMap<BindId, BindReads>,
    fresh: &mut IntSet<BindId>,
    touched: &mut Vec<BindId>,
    memos: &mut TypeMemos,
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
            raw_refs: LPooled<Vec<BindId>>,
            raw_caps: LPooled<Vec<BindId>>,
            raw_fn_caps: LPooled<Vec<BindId>>,
            rhs_calls_fn: bool,
            untraced: bool,
        },
        Deref {
            src_id: BindId,
            raw_refs: LPooled<Vec<BindId>>,
            raw_caps: LPooled<Vec<BindId>>,
            raw_fn_caps: LPooled<Vec<BindId>>,
            rhs_calls_fn: bool,
            untraced: bool,
        },
        Qop {
            catch_id: BindId,
            catch_holds: bool,
            try_cap: Option<BindId>,
            raw_refs: LPooled<Vec<BindId>>,
            raw_caps: LPooled<Vec<BindId>>,
            raw_fn_caps: LPooled<Vec<BindId>>,
            rhs_calls_fn: bool,
            untraced: bool,
        },
    }
    let mut items: LPooled<Vec<WorkItem>> = LPooled::take();
    for c in graph.connects.iter() {
        if !ctx
            .env
            .by_id
            .get(&c.id)
            .is_some_and(|b| b.typ.reaches_out_in(&ctx.env, &mut memos.reaches_memo))
        {
            continue;
        }
        let mut raw_refs: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        c.node.refs(&mut refs);
        refs.with_external_refs(|d| {
            if d != c.id {
                raw_refs.push(d);
            }
        });
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut raw_fn_caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(
            &c.node,
            &ctx.env,
            &mut memos.fn_memo,
            &mut raw_caps,
            &mut raw_fn_caps,
        );
        let calls_fn = rhs_calls_fn(&c.node, &ctx.env, &mut memos.fn_memo);
        raw_refs.sort_unstable();
        raw_refs.dedup();
        raw_caps.retain(|d| *d != c.id);
        raw_caps.sort_unstable();
        raw_caps.dedup();
        raw_fn_caps.retain(|d| *d != c.id);
        raw_fn_caps.sort_unstable();
        raw_fn_caps.dedup();
        if untraced
            || calls_fn
            || !raw_refs.is_empty()
            || !raw_caps.is_empty()
            || !raw_fn_caps.is_empty()
        {
            items.push(WorkItem::Connect {
                target: c.id,
                raw_refs,
                raw_caps,
                raw_fn_caps,
                rhs_calls_fn: calls_fn,
                untraced,
            });
        }
    }
    for &cd in derefs.iter() {
        let mut raw_refs: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        cd.rhs.refs(&mut refs);
        refs.with_external_refs(|d| raw_refs.push(d));
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut raw_fn_caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(
            &cd.rhs,
            &ctx.env,
            &mut memos.fn_memo,
            &mut raw_caps,
            &mut raw_fn_caps,
        );
        let calls_fn = rhs_calls_fn(&cd.rhs, &ctx.env, &mut memos.fn_memo);
        raw_refs.sort_unstable();
        raw_refs.dedup();
        raw_caps.sort_unstable();
        raw_caps.dedup();
        raw_fn_caps.sort_unstable();
        raw_fn_caps.dedup();
        items.push(WorkItem::Deref {
            src_id: cd.src_id,
            raw_refs,
            raw_caps,
            raw_fn_caps,
            rhs_calls_fn: calls_fn,
            untraced,
        });
    }
    for &(catch_id, raised_node) in qops.iter() {
        let try_cap = try_captures.get(&catch_id).copied();
        let catch_holds = ctx
            .env
            .by_id
            .get(&catch_id)
            .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo));
        let cap_holds = try_cap.is_some_and(|id| {
            ctx.env
                .by_id
                .get(&id)
                .is_some_and(|b| b.typ.may_hold_fn_in(&ctx.env, &mut memos.fn_memo))
        });
        if !catch_holds && !cap_holds {
            continue;
        }
        let mut raw_refs: LPooled<Vec<BindId>> = LPooled::take();
        let mut refs = Refs::without_callees();
        raised_node.refs(&mut refs);
        refs.with_external_refs(|d| raw_refs.push(d));
        let mut raw_caps: LPooled<Vec<BindId>> = LPooled::take();
        let mut raw_fn_caps: LPooled<Vec<BindId>> = LPooled::take();
        let untraced = collect_rhs_captures(
            raised_node,
            &ctx.env,
            &mut memos.fn_memo,
            &mut raw_caps,
            &mut raw_fn_caps,
        );
        let calls_fn = rhs_calls_fn(raised_node, &ctx.env, &mut memos.fn_memo);
        raw_refs.sort_unstable();
        raw_refs.dedup();
        raw_caps.sort_unstable();
        raw_caps.dedup();
        raw_fn_caps.sort_unstable();
        raw_fn_caps.dedup();
        items.push(WorkItem::Qop {
            catch_id,
            catch_holds,
            try_cap: cap_holds.then_some(try_cap).flatten(),
            raw_refs,
            raw_caps,
            raw_fn_caps,
            rhs_calls_fn: calls_fn,
            untraced,
        });
    }
    if items.is_empty() {
        return;
    }

    struct Worklist {
        scope_ids: LPooled<AHashMap<ModPath, usize>>,
        scope_users: LPooled<Vec<Vec<usize>>>,
        scope_watchers: LPooled<IntMap<BindId, SmallVec<[usize; 2]>>>,
        dependents: LPooled<IntMap<BindId, SmallVec<[usize; 2]>>>,
        priorities: LPooled<Vec<(usize, usize)>>,
        queue: BinaryHeap<(usize, usize, Reverse<usize>)>,
        queued: LPooled<Vec<bool>>,
        memo: ScopeMemo,
        t_writes: LPooled<Vec<BindId>>,
        t_caps: LPooled<Vec<BindId>>,
        t_fn_caps: LPooled<Vec<BindId>>,
    }

    impl Worklist {
        fn scope_id(&mut self, sc: &ModPath) -> usize {
            if let Some(&sid) = self.scope_ids.get(sc) {
                return sid;
            }
            let sid = self.scope_users.len();
            self.scope_ids.insert(sc.clone(), sid);
            self.scope_users.push(Vec::new());
            sid
        }

        fn enqueue(&mut self, dep: usize) {
            if !self.queued[dep] {
                self.queued[dep] = true;
                let (depth, sid) = self.priorities[dep];
                self.queue.push((depth, sid, Reverse(dep)));
            }
        }

        fn notify(&mut self, target: BindId) {
            if let Some(deps) = self.dependents.get(&target) {
                let deps = deps.clone();
                for dep in deps {
                    self.enqueue(dep);
                }
            }
            if let Some(sids) = self.scope_watchers.get(&target) {
                let sids = sids.clone();
                for sid in sids {
                    self.memo.invalidate(sid);
                    for i in 0..self.scope_users[sid].len() {
                        let dep = self.scope_users[sid][i];
                        self.enqueue(dep);
                    }
                }
            }
        }

        #[allow(clippy::too_many_arguments)]
        fn apply_target(
            &mut self,
            idx: usize,
            target: BindId,
            raw_refs: &[BindId],
            raw_caps: &[BindId],
            raw_fn_caps: &[BindId],
            rhs_calls_fn: bool,
            untraced: bool,
            as_qop: bool,
            ctx: &CompileCtx,
            map: &mut TrackedMap<BindId, BindReads>,
            fresh: &mut IntSet<BindId>,
            touched: &mut Vec<BindId>,
            memos: &mut TypeMemos,
        ) {
            self.t_writes.clear();
            self.t_caps.clear();
            self.t_fn_caps.clear();
            let mut t_calls = rhs_calls_fn;
            let target_scope =
                ctx.env.by_id.get(&target).map(|b| (&b.scope, self.scope_id(&b.scope)));
            let scope_watchers = &mut self.scope_watchers;
            let scope_users = &mut self.scope_users;
            let mut watch_scope = |bind: BindId, sid: usize| {
                let list = scope_watchers.entry(bind).or_default();
                if !list.contains(&sid) {
                    list.push(sid);
                }
            };
            let mut record_user = |sid: usize| {
                let users = &mut scope_users[sid];
                if users.last().copied() != Some(idx) && !users.contains(&idx) {
                    users.push(idx);
                }
            };
            expand_reads_for_scope(
                ctx,
                map,
                target,
                target_scope,
                raw_refs,
                raw_fn_caps,
                raw_caps,
                rhs_calls_fn,
                &mut self.memo,
                memos,
                &mut self.t_writes,
                &mut self.t_fn_caps,
                &mut self.t_caps,
                &mut t_calls,
                &mut watch_scope,
                &mut record_user,
            );
            if untraced
                || t_calls
                || !self.t_writes.is_empty()
                || !self.t_caps.is_empty()
                || !self.t_fn_caps.is_empty()
            {
                let before = touched.len();
                let next = if as_qop {
                    BindReads {
                        impure: true,
                        untraced,
                        calls_fn: t_calls,
                        ids: self.t_writes.drain(..).collect(),
                        captures: self.t_caps.drain(..).collect(),
                        fn_captures: self.t_fn_caps.drain(..).collect(),
                        ..Default::default()
                    }
                } else {
                    BindReads {
                        untraced,
                        calls_fn: t_calls,
                        captures: self.t_caps.drain(..).collect(),
                        fn_captures: self.t_fn_caps.drain(..).collect(),
                        writes: self.t_writes.drain(..).collect(),
                        ..Default::default()
                    }
                };
                merge_bind_reads(map, target, next, fresh, touched);
                if touched.len() > before {
                    self.notify(target);
                }
            }
        }
    }

    let mut wl = Worklist {
        scope_ids: LPooled::take(),
        scope_users: LPooled::take(),
        scope_watchers: LPooled::take(),
        dependents: LPooled::take(),
        priorities: LPooled::take(),
        queue: BinaryHeap::with_capacity(items.len()),
        queued: LPooled::take(),
        memo: ScopeMemo::new(),
        t_writes: LPooled::take(),
        t_caps: LPooled::take(),
        t_fn_caps: LPooled::take(),
    };
    wl.priorities.reserve(items.len());
    for item in items.iter() {
        let target = match item {
            WorkItem::Connect { target, .. } => Some(*target),
            WorkItem::Deref { src_id, .. } => ctx.env.byref_chain.get(src_id).copied(),
            WorkItem::Qop { catch_id, .. } => Some(*catch_id),
        };
        let prio = target
            .and_then(|t| ctx.env.by_id.get(&t))
            .map(|b| (b.scope.len(), wl.scope_id(&b.scope)))
            .unwrap_or((0, 0));
        wl.priorities.push(prio);
    }
    wl.queued.resize(items.len(), true);
    for (idx, &(depth, sid)) in wl.priorities.iter().enumerate() {
        wl.queue.push((depth, sid, Reverse(idx)));
    }

    let mut seen_src: LPooled<IntSet<BindId>> = LPooled::take();
    let mut src_stack: LPooled<Vec<BindId>> = LPooled::take();
    let mut targets: LPooled<Vec<BindId>> = LPooled::take();

    while let Some((_, _, Reverse(idx))) = wl.queue.pop() {
        #[cfg(test)]
        DEREF_WORK_STEPS.with(|c| c.set(c.get() + 1));
        wl.queued[idx] = false;
        match &items[idx] {
            WorkItem::Connect {
                target,
                raw_refs,
                raw_caps,
                raw_fn_caps,
                rhs_calls_fn,
                untraced,
            } => {
                wl.apply_target(
                    idx,
                    *target,
                    raw_refs,
                    raw_caps,
                    raw_fn_caps,
                    *rhs_calls_fn,
                    *untraced,
                    false,
                    ctx,
                    map,
                    fresh,
                    touched,
                    memos,
                );
            }
            WorkItem::Deref {
                src_id,
                raw_refs,
                raw_caps,
                raw_fn_caps,
                rhs_calls_fn,
                untraced,
            } => {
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
                                && ctx.env.by_id.get(&alias).is_some_and(|b| {
                                    b.typ
                                        .reaches_out_in(&ctx.env, &mut memos.reaches_memo)
                                })
                            {
                                targets.push(alias);
                            }
                        }
                        continue;
                    }
                    let is_target = cur != *src_id && ctx.var_written(cur);
                    if is_target
                        && ctx.env.by_id.get(&cur).is_some_and(|b| {
                            b.typ.reaches_out_in(&ctx.env, &mut memos.reaches_memo)
                        })
                    {
                        targets.push(cur);
                    }
                    if is_target
                        && !ctx.env.by_id.get(&cur).is_none_or(|b| {
                            b.typ.may_hold_ref_in(&ctx.env, &mut memos.ref_memo)
                        })
                    {
                        continue;
                    }
                    for alias in ctx.static_callees.variable(cur) {
                        if alias != cur {
                            src_stack.push(alias);
                        }
                    }
                    let list = wl.dependents.entry(cur).or_default();
                    if !list.contains(&idx) {
                        list.push(idx);
                    }
                    if let Some(deps) = map.get(&cur) {
                        for &d in deps
                            .ids
                            .iter()
                            .chain(deps.writes.iter())
                            .chain(deps.captures.iter())
                        {
                            src_stack.push(d);
                        }
                    }
                }
                targets.sort_unstable();
                targets.dedup();
                for target in targets.drain(..) {
                    wl.apply_target(
                        idx,
                        target,
                        raw_refs,
                        raw_caps,
                        raw_fn_caps,
                        *rhs_calls_fn,
                        *untraced,
                        false,
                        ctx,
                        map,
                        fresh,
                        touched,
                        memos,
                    );
                }
            }
            WorkItem::Qop {
                catch_id,
                catch_holds,
                try_cap,
                raw_refs,
                raw_caps,
                raw_fn_caps,
                rhs_calls_fn,
                untraced,
            } => {
                if *catch_holds {
                    wl.apply_target(
                        idx,
                        *catch_id,
                        raw_refs,
                        raw_caps,
                        raw_fn_caps,
                        *rhs_calls_fn,
                        *untraced,
                        true,
                        ctx,
                        map,
                        fresh,
                        touched,
                        memos,
                    );
                }
                if let Some(cap_id) = *try_cap {
                    wl.apply_target(
                        idx,
                        cap_id,
                        raw_refs,
                        raw_caps,
                        raw_fn_caps,
                        *rhs_calls_fn,
                        *untraced,
                        true,
                        ctx,
                        map,
                        fresh,
                        touched,
                        memos,
                    );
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
        for &dep in deps.ids.iter().chain(deps.captures.iter()).chain(deps.writes.iter())
        {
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
