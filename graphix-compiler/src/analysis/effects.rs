use super::{
    BindReads, builtin_compares_places, call_graph::StaticCallGraph, callee_def,
    calls_builtin, calls_recursive, can_use_self_bind, compares_places,
    formal_type_of_key, handed_def, is_callback_formal, is_dynamic_module, lambda_def,
    may_be_function, var_varies,
};
use crate::{
    ApplyView, BindId, CompileCtx, LambdaId, LambdaInstanceId, Node, NodeView, Refs,
    UnresolvedTraitCalls,
    dbgenv::gxdbg_effect,
    effects::LambdaFacts,
    env::{Env, TraitMethodRef},
    expr::ExprKind,
    fusion,
    node::{
        callsite::{ArgKey, ArgStage, CallSite},
        lambda::{GXLambda, LambdaDef, ParamCalls},
    },
    profile::{self, Phase},
    tracked::TrackedMap,
    typ::{FnArgKind, FnType, Type},
};
use ahash::AHashMap;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::cell::OnceCell;

/// The facts inferred for the instances of this analysis, by instance.
pub(super) type InstanceFacts = LPooled<IntMap<LambdaInstanceId, LambdaFacts>>;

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
pub(super) fn infer_effects(
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
) -> InstanceFacts {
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
            d.join_proven_facts(eff[iid]);
        }
    }
    eff
}

pub(super) fn def_facts(d: &LambdaDef) -> LambdaFacts {
    *d.facts.lock()
}

pub(super) fn def_known_facts(d: &LambdaDef) -> LambdaFacts {
    *d.known_facts.lock()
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

fn collect_sig_cells(t: &Type, min_depth: u32, out: &mut IntSet<usize>) {
    let mut seen = crate::typ::PinnedNodeSet::new();
    fn walk(
        t: &Type,
        min_depth: u32,
        seen: &mut crate::typ::PinnedNodeSet,
        out: &mut IntSet<usize>,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !seen.insert_id(tv.cell_addr()) {
                    return;
                }
                match tv.binding() {
                    Some(b) => walk(&b, min_depth, seen, out),
                    None if tv.level().depth() >= min_depth => {
                        out.insert(tv.cell_addr());
                    }
                    None => (),
                }
            }
            t if !seen.visit_part(t) => (),
            t => t.for_each_child(&mut |c| walk(c, min_depth, seen, out)),
        });
    }
    walk(t, min_depth, &mut seen, out);
}

fn has_foreign_unbound_tvar(t: &Type, allowed_cells: Option<&IntSet<usize>>) -> bool {
    let mut seen = crate::typ::PinnedNodeSet::new();
    fn walk(
        t: &Type,
        allowed: Option<&IntSet<usize>>,
        seen: &mut crate::typ::PinnedNodeSet,
    ) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !seen.insert_id(tv.cell_addr()) {
                    return false;
                }
                match tv.binding() {
                    Some(b) => walk(&b, allowed, seen),
                    None => !allowed.is_some_and(|s| s.contains(&tv.cell_addr())),
                }
            }
            t if !seen.visit_part(t) => false,
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| {
                    if !found {
                        found = walk(c, allowed, seen);
                    }
                });
                found
            }
        })
    }
    walk(t, allowed_cells, &mut seen)
}

fn record_scheme_arg(out: &mut AHashMap<usize, Type>, slot: usize, actual: &Type) {
    match out.entry(slot) {
        std::collections::hash_map::Entry::Vacant(e) => {
            e.insert(actual.clone());
        }
        std::collections::hash_map::Entry::Occupied(mut e) => {
            let prev = e.get();
            if prev != actual {
                let joined = crate::typ::bounds::union_of([prev.clone(), actual.clone()]);
                e.insert(joined);
            }
        }
    }
}

fn match_scheme_args(
    formal: &Type,
    actual: &Type,
    env: &Env,
    out: &mut AHashMap<usize, Type>,
) {
    crate::stack::ensure_sufficient(|| {
        let Some(actual_d) = actual.deref_cloned() else {
            if let Type::Scheme(sr) = formal {
                record_scheme_arg(out, sr.slot_addr(), actual);
            }
            return;
        };
        let actual = &actual_d;
        if let Type::Set(ms) = actual
            && !matches!(formal, Type::Scheme(_))
        {
            for m in ms.iter() {
                match_scheme_args(formal, m, env, out);
            }
            return;
        }
        match formal {
            Type::Scheme(sr) => {
                record_scheme_arg(out, sr.slot_addr(), actual);
            }
            Type::App(fc, fa) => {
                if let Ok(Some((ac, aa))) = Type::app_split(actual, env) {
                    match_scheme_args(fc, &ac, env, out);
                    match_scheme_args(fa, &aa, env, out);
                }
            }
            Type::Array(f) => {
                if let Type::Array(a) = actual {
                    match_scheme_args(f, a, env, out);
                }
            }
            Type::List(f) => {
                if let Type::List(a) = actual {
                    match_scheme_args(f, a, env, out);
                }
            }
            Type::Error(f) => {
                if let Type::Error(a) = actual {
                    match_scheme_args(f, a, env, out);
                }
            }
            Type::ByRef(_, f) => {
                if let Type::ByRef(_, a) = actual {
                    match_scheme_args(f, a, env, out);
                }
            }
            Type::Map(fm) => {
                if let Type::Map(am) = actual {
                    match_scheme_args(&fm.key, &am.key, env, out);
                    match_scheme_args(&fm.value, &am.value, env, out);
                }
            }
            Type::Tuple(fs) => {
                if let Type::Tuple(as_) = actual
                    && fs.len() == as_.len()
                {
                    for (f, a) in fs.iter().zip(as_.iter()) {
                        match_scheme_args(f, a, env, out);
                    }
                }
            }
            Type::Struct(fs) => {
                if let Type::Struct(as_) = actual
                    && fs.len() == as_.len()
                {
                    for ((fnm, ft, _), (anm, at, _)) in fs.iter().zip(as_.iter()) {
                        if fnm == anm {
                            match_scheme_args(ft, at, env, out);
                        }
                    }
                }
            }
            Type::Variant(ft, fs, _) => {
                if let Type::Variant(at, as_, _) = actual
                    && ft == at
                    && fs.len() == as_.len()
                {
                    for (f, a) in fs.iter().zip(as_.iter()) {
                        match_scheme_args(f, a, env, out);
                    }
                }
            }
            Type::Abstract { id: fid, params: fp } => {
                if let Type::Abstract { id: aid, params: ap } = actual
                    && fid == aid
                    && fp.len() == ap.len()
                {
                    for (f, a) in fp.iter().zip(ap.iter()) {
                        match_scheme_args(f, a, env, out);
                    }
                }
            }
            Type::Ref(fr) => {
                if let Type::Ref(ar) = actual
                    && fr.params.len() == ar.params.len()
                {
                    let same = match (fr.resolve_in(env), ar.resolve_in(env)) {
                        (Some(fd), Some(ad)) => fd.def_key() == ad.def_key(),
                        _ => fr.name == ar.name,
                    };
                    if same {
                        for (f, a) in fr.params.iter().zip(ar.params.iter()) {
                            match_scheme_args(f, a, env, out);
                        }
                    }
                }
            }
            _ => (),
        }
    });
}

fn replace_scheme_slots(t: &Type, map: &AHashMap<usize, Type>) -> Type {
    crate::stack::ensure_sufficient(|| match t {
        Type::Scheme(sr) => {
            map.get(&sr.slot_addr()).cloned().unwrap_or_else(|| t.clone())
        }
        Type::App(c, a) => {
            let nc = replace_scheme_slots(c, map);
            let na = replace_scheme_slots(a, map);
            Type::app_filled(&nc, &na).unwrap_or_else(|| {
                Type::App(crate::TypArc::new(nc), crate::TypArc::new(na))
            })
        }
        other => other
            .cow_children(&mut |c| {
                let nc = replace_scheme_slots(c, map);
                (nc != *c).then_some(nc)
            })
            .unwrap_or_else(|| other.clone()),
    })
}

fn callee_arg_subst(
    sig: &FnType,
    cs: &CallSite,
    env: &Env,
) -> LPooled<AHashMap<usize, Type>> {
    let mut map: LPooled<AHashMap<usize, Type>> = LPooled::take();
    for (key, arg) in cs.args.iter() {
        if arg.stage == ArgStage::Placeholder {
            continue;
        }
        let Some(node) = arg.node.as_ref() else { continue };
        let Some(formal) = formal_type_of_key(sig, key) else { continue };
        let actual = node.typ().resolve_tvars().normalize();
        if !matches!(actual, Type::Any | Type::Bottom) {
            match_scheme_args(formal, &actual, env, &mut map);
        }
    }
    map
}

fn subst_receiver(
    recv: Option<&Type>,
    map: &AHashMap<usize, Type>,
    allowed_cells: Option<&IntSet<usize>>,
) -> Option<Type> {
    let recv = recv?;
    let out = if map.is_empty() {
        recv.clone()
    } else {
        replace_scheme_slots(recv, map).normalize()
    };
    (!matches!(out, Type::Any | Type::Bottom)
        && !has_foreign_unbound_tvar(&out, allowed_cells))
    .then_some(out)
}

/// The facts a definition's check gives its body before any instance is
/// analyzed: what it proves (stored on `LambdaDef::known_facts`) and the
/// conservative facts including unresolved guesses (returned for
/// `LambdaDef::facts` and `DefTable::facts`). A call through one of the
/// definition's own function parameters, or a builtin handed one,
/// contributes nothing, since the caller's argument joins at the call,
/// nor does a call not resolved yet (a `let rec`'s own), which an
/// instance's analysis judges.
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
    let mut sig_cells: LPooled<IntSet<usize>> = LPooled::take();
    if let Some(d) = lambda_def(ctx, g.id()) {
        collect_sig_cells(&Type::Fn(g.typ().clone()), d.level.depth(), &mut sig_cells);
    }
    let own = |id: BindId| params.contains(&id);
    // a call through one of the definition's own parameters is the
    // caller's to judge, and a recursive call (to a definition whose check
    // is open) an instance's analysis judges; any other call it cannot
    // resolve may be async
    let recursive = |cs: &CallSite| {
        cs.fnode().typ().with_deref(|t| match t {
            Some(Type::Fn(ft)) => {
                ft.lambda_ids.own().is_some_and(|id| ctx.rec_defs.contains_key(&id))
            }
            _ => false,
        })
    };
    let open_param =
        |id: BindId| params.contains(&id) || ctx.def_gate_params.contains_key(&id);
    let unresolved_guess =
        Unresolved { params: &open_param, facts: LambdaFacts::ASYNC, proven_only: false };
    let unresolved_known =
        Unresolved { params: &open_param, facts: LambdaFacts::PURE, proven_only: true };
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
    let (known, full) = walk_body_pair(g, ctx, &bind_reads, &mut |cs| {
        match cs.fnode().view() {
            NodeView::Ref(r) if param(r.id, &mut calls) => {
                (LambdaFacts::PURE, LambdaFacts::PURE)
            }
            // a trait method resolves by its receiver at typecheck1; its
            // callback arguments are judged here against its declared sig
            NodeView::Ref(r) if ctx.env.trait_methods.contains_key(&r.id) => {
                let mut cb_known = LambdaFacts::PURE;
                let mut cb_guess = LambdaFacts::PURE;
                if let Some(&tm) = ctx.env.trait_methods.get(&r.id) {
                    let recv = trait_call_receiver_type_allowed(
                        cs,
                        tm,
                        &ctx.env,
                        Some(&sig_cells),
                    );
                    let entry = (tm, recv);
                    if !unresolved_traits.contains(&entry) {
                        unresolved_traits.push(entry);
                    }
                    if let Some(td) = ctx.env.trait_def(tm.trait_id)
                        && let Some(m) = td.methods.get(tm.index)
                    {
                        for (key, arg) in cs.args.iter() {
                            if arg.stage == ArgStage::Placeholder {
                                continue;
                            }
                            let Some(a) = arg.node.as_ref() else { continue };
                            let is_cb =
                                formal_type_of_key(&m.typ, key).is_some_and(|ftyp| {
                                    is_callback_formal(&m.typ, ftyp, &ctx.env)
                                });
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
                                if let Some(ut) =
                                    ctx.unresolved_trait_calls.lock().get(&cb.id)
                                {
                                    for (utm, urecv) in ut.0.iter() {
                                        let srecv = urecv
                                            .as_ref()
                                            .filter(|r| {
                                                !has_foreign_unbound_tvar(
                                                    r,
                                                    Some(&sig_cells),
                                                )
                                            })
                                            .cloned();
                                        let entry = (*utm, srecv);
                                        if !unresolved_traits.contains(&entry) {
                                            unresolved_traits.push(entry);
                                        }
                                    }
                                }
                            }
                        }
                        cb_known = callback_facts_with_sig(
                            cs,
                            Some(&m.typ),
                            ctx,
                            &unresolved_known,
                        );
                        cb_guess = callback_facts_with_sig(
                            cs,
                            Some(&m.typ),
                            ctx,
                            &unresolved_guess,
                        );
                    }
                }
                (cb_known, cb_guess)
            }
            _ if recursive(cs) => (LambdaFacts::PURE, LambdaFacts::PURE),
            _ => {
                let callee = callee_def(cs, ctx).filter(|d| d.id != g.id());
                let mut callee_calls_own = false;
                let mut propagated_traits = false;
                if let Some(d) = callee
                    && !d.is_builtin()
                {
                    if let Some(ut) = ctx.unresolved_trait_calls.lock().get(&d.id)
                        && !ut.0.is_empty()
                    {
                        propagated_traits = true;
                        let subst = callee_arg_subst(d.sig(), cs, &ctx.env);
                        for (tm, recv) in ut.0.iter() {
                            let srecv =
                                subst_receiver(recv.as_ref(), &subst, Some(&sig_cells));
                            let entry = (*tm, srecv);
                            if !unresolved_traits.contains(&entry) {
                                unresolved_traits.push(entry);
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
                let formal_ft = callee
                    .filter(|d| d.is_builtin() || d.is_collection())
                    .map(LambdaDef::sig);
                if builtin || callee_calls_own {
                    for (key, arg) in cs.args.iter() {
                        if arg.stage == ArgStage::Placeholder {
                            continue;
                        }
                        let Some(a) = arg.node.as_ref() else { continue };
                        let is_cb = match formal_ft {
                            Some(ft) => formal_type_of_key(ft, key).is_none_or(|ftyp| {
                                is_callback_formal(ft, ftyp, &ctx.env)
                            }),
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
                            if let Some(ut) =
                                ctx.unresolved_trait_calls.lock().get(&cb.id)
                            {
                                for (utm, urecv) in ut.0.iter() {
                                    let srecv = urecv
                                        .as_ref()
                                        .filter(|r| {
                                            !has_foreign_unbound_tvar(r, Some(&sig_cells))
                                        })
                                        .cloned();
                                    let entry = (*utm, srecv);
                                    if !unresolved_traits.contains(&entry) {
                                        unresolved_traits.push(entry);
                                    }
                                }
                            }
                        }
                    }
                }
                let k = callee_facts_inner(
                    cs,
                    None,
                    ctx,
                    &unresolved_known,
                    propagated_traits,
                    &mut |_| (),
                );
                let f = callee_facts_inner(
                    cs,
                    None,
                    ctx,
                    &unresolved_guess,
                    propagated_traits,
                    &mut |_| (),
                );
                (k, f)
            }
        }
    });
    drop(bind_reads);
    if !unresolved_traits.is_empty() {
        ctx.unresolved_trait_calls
            .lock()
            .insert(g.id(), UnresolvedTraitCalls(unresolved_traits));
    }
    if let Some(d) = lambda_def(ctx, g.id()) {
        d.join_proven_facts(known);
    }
    (known.join(full), calls)
}

/// One body's proven and conservative facts, nested lambda bodies
/// excluded, a call's from `call`.
fn walk_body_pair(
    g: &GXLambda,
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
    call: &mut dyn FnMut(&CallSite) -> (LambdaFacts, LambdaFacts),
) -> (LambdaFacts, LambdaFacts) {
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
    let mut full = LambdaFacts::PURE;
    fusion::for_each_node(body, &mut |n| {
        let (ek, ef) = match n.view() {
            NodeView::CallSite(cs) => call(cs),
            _ => {
                let e = node_facts(
                    n,
                    ctx,
                    OwnTargets::Bound(&is_local),
                    Some(bind_reads),
                    &mut |_| LambdaFacts::PURE,
                );
                (e, e)
            }
        };
        known = known.join(ek);
        full = full.join(ef);
    });
    (known, full)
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

/// Which `<-` targets count as state of the code being classified.
#[derive(Clone, Copy)]
pub(super) enum OwnTargets<'a> {
    /// A lambda body's own bindings.
    Bound(&'a dyn Fn(BindId) -> bool),
    /// Every target: a select arm's writes are its own state.
    All,
}

/// The intrinsic facts of a single node; a call's come from `call`. A
/// variable write is not async: the write happens this cycle and the
/// cross-cycle boundary is the read. Exhaustive on purpose: a new node
/// variant must decide.
pub(super) fn node_facts(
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
        | NodeView::Cmp(_)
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
pub(super) fn callee_facts(
    cs: &CallSite,
    graph: Option<&StaticCallGraph<'_>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    callee_facts_inner(cs, graph, ctx, unresolved, false, pending)
}

fn callee_facts_inner(
    cs: &CallSite,
    graph: Option<&StaticCallGraph<'_>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    skip_callee_unresolved_traits: bool,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    let mut deferred = false;
    let facts = callee_own_facts(
        cs,
        graph,
        ctx,
        unresolved,
        skip_callee_unresolved_traits,
        &mut |iid| {
            deferred = true;
            pending(iid);
        },
    );
    if deferred {
        return facts;
    }
    if let NodeView::Ref(r) = cs.fnode().view()
        && let Some(&tm) = ctx.env.trait_methods.get(&r.id)
        && let Some(td) = ctx.env.trait_def(tm.trait_id)
        && let Some(m) = td.methods.get(tm.index)
    {
        return facts.join(callback_facts_with_sig(cs, Some(&m.typ), ctx, unresolved));
    }
    let callee = callee_def(cs, ctx);
    let exact_callbacks =
        calls_builtin(cs, ctx) || callee.is_some_and(LambdaDef::is_collection);
    let passes_callbacks =
        exact_callbacks || callee.is_some_and(|d| d.param_calls.lock().own);
    match passes_callbacks {
        true => facts.join(callback_facts(cs, ctx, unresolved)),
        false => facts,
    }
}

/// What a callee or a callback no analysis resolves contributes.
pub(super) struct Unresolved<'a> {
    /// The parameters of the definition being checked: the caller's.
    params: &'a dyn Fn(BindId) -> bool,
    facts: LambdaFacts,
    /// When true, collect only proven facts (no unresolved guesses or
    /// unspecialized callee trait calls).
    proven_only: bool,
}

impl Unresolved<'_> {
    /// An analysis of instances: anything unresolved may be async.
    pub(super) const ASYNC: Unresolved<'static> =
        Unresolved { params: &|_| false, facts: LambdaFacts::ASYNC, proven_only: false };
}

fn captured_param_facts(
    d: &LambdaDef,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let calls = d.param_calls.lock();
    let read_def = |d: &LambdaDef| {
        if unresolved.proven_only { def_known_facts(d) } else { def_facts(d) }
    };
    calls.captured.iter().fold(LambdaFacts::PURE, |acc, id| {
        let f = match (unresolved.params)(*id) {
            true => LambdaFacts::PURE,
            false if ctx.var_written(*id) => unresolved.facts,
            false => ctx
                .fn_forward_resolutions
                .get(id)
                .and_then(|lid| lambda_def(ctx, *lid))
                .map_or(unresolved.facts, read_def),
        };
        acc.join(f)
    })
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
    trait_call_receiver_type_allowed(cs, tm, env, None)
}

fn trait_call_receiver_type_allowed(
    cs: &CallSite,
    tm: TraitMethodRef,
    env: &Env,
    allowed_cells: Option<&IntSet<usize>>,
) -> Option<Type> {
    let def = env.trait_def(tm.trait_id)?;
    let m = def.methods.get(tm.index)?;
    let pos = m.typ.args[..m.self_index?].iter().filter(|a| a.is_positional()).count();
    let arg = cs.args.get(&ArgKey::Positional(pos))?.node.as_ref()?;
    let t = arg.typ().resolve_tvars().normalize();
    (!matches!(t, Type::Any | Type::Bottom)
        && !has_foreign_unbound_tvar(&t, allowed_cells))
    .then_some(t)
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
    let self_pos = m
        .self_index
        .map(|idx| m.typ.args[..idx].iter().filter(|a| a.is_positional()).count());
    let has_cb_formal =
        m.typ.args.iter().any(|a| is_callback_formal(&m.typ, &a.typ, &ctx.env));
    let of_member =
        |member: &Type, recv_whole: &Type, seen: &mut IntSet<LambdaId>| -> LambdaFacts {
            let Ok(Some(im)) = ctx.env.find_impl(def.id, member) else {
                return floor;
            };
            let Some(bind) = im.methods.get(m.name.as_str()).copied().or(m.default)
            else {
                return floor;
            };
            if ctx.var_written(bind) {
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
                    let own = match (md.is_collection() || md.param_calls.lock().own)
                        && !has_cb_formal
                    {
                        true => LambdaFacts::ASYNC,
                        false => LambdaFacts::PURE,
                    };
                    let mut self_map: LPooled<AHashMap<usize, Type>> = LPooled::take();
                    if let Some(pos) = self_pos
                        && let Some(formal) =
                            formal_type_of_key(md.sig(), &ArgKey::Positional(pos))
                    {
                        match_scheme_args(formal, recv_whole, &ctx.env, &mut self_map);
                    }
                    let subst = (!self_map.is_empty()).then_some(&*self_map);
                    def_facts(md)
                        .join(own)
                        .join(captured_param_facts(md, ctx, unresolved))
                        .join(unresolved_trait_facts_seen_with(
                            md, subst, ctx, unresolved, seen,
                        ))
                }
                None => floor,
            }
        };
    if def.hole {
        let Ok(Some((ctor, whole))) =
            crate::node::traits::receiver_constructor(&ctx.env, recv)
        else {
            return floor;
        };
        return of_member(&ctor, &whole, seen);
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
    if Type::trait_dispatches_by_member(&ctx.env, def.id, &self_t).unwrap_or(false) {
        match Type::dispatch_members_of(&ctx.env, def.id, &self_t) {
            Ok(members) => members
                .iter()
                .fold(LambdaFacts::PURE, |acc, mem| acc.join(of_member(mem, mem, seen))),
            Err(_) => floor,
        }
    } else {
        of_member(&self_t, &self_t, seen)
    }
}

fn unresolved_trait_facts_seen_with(
    d: &LambdaDef,
    subst: Option<&AHashMap<usize, Type>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut IntSet<LambdaId>,
) -> LambdaFacts {
    let entries = match ctx.unresolved_trait_calls.lock().get(&d.id) {
        Some(u) if !u.0.is_empty() => u.0.clone(),
        _ => return LambdaFacts::PURE,
    };
    entries.iter().fold(LambdaFacts::PURE, |acc, (tm, recv)| {
        let resolved_recv = match (subst, recv) {
            (Some(map), Some(t)) => Some(replace_scheme_slots(t, map).normalize()),
            _ => recv.clone(),
        };
        acc.join(resolve_trait_call_facts(
            *tm,
            resolved_recv.as_ref(),
            ctx,
            unresolved,
            seen,
        ))
    })
}

fn unresolved_trait_facts_seen(
    d: &LambdaDef,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut IntSet<LambdaId>,
) -> LambdaFacts {
    unresolved_trait_facts_seen_with(d, None, ctx, unresolved, seen)
}

pub(super) fn unresolved_trait_facts(d: &LambdaDef, ctx: &CompileCtx) -> LambdaFacts {
    let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
    seen.insert(d.id);
    unresolved_trait_facts_seen(d, ctx, &Unresolved::ASYNC, &mut seen)
}

fn callback_facts(
    cs: &CallSite,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let formal_ft = callee_def(cs, ctx)
        .filter(|d| d.is_builtin() || d.is_collection())
        .map(LambdaDef::sig);
    callback_facts_with_sig(cs, formal_ft.map(|ft| &**ft), ctx, unresolved)
}

fn callback_facts_with_sig(
    cs: &CallSite,
    formal_ft: Option<&FnType>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    // a definition handed over: its own facts, joined with those of the
    // function parameters its body calls, which its check left open
    let of_def = |d: &LambdaDef| -> LambdaFacts {
        if unresolved.proven_only {
            return def_known_facts(d).join(captured_param_facts(d, ctx, unresolved));
        }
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
    let placeholder_facts = |key: &ArgKey| -> LambdaFacts {
        if unresolved.proven_only {
            return LambdaFacts::PURE;
        }
        let ArgKey::Named(name) = key else { return LambdaFacts::PURE };
        let Some(d) = callee_def(cs, ctx) else { return LambdaFacts::PURE };
        let Some(default_expr) = d.argspec.iter().find_map(|arg| {
            arg.pattern
                .single_bind()
                .filter(|n| **n == *name)
                .and_then(|_| arg.kind.default())
        }) else {
            return LambdaFacts::PURE;
        };
        let default_expr = default_expr.unparen();
        if let Some(facts) = d.default_lambda_facts(default_expr.id) {
            return facts;
        }
        let default_typ = d.sig().args.iter().find_map(|a| match &a.kind {
            FnArgKind::Labeled { name: n, .. } if n == name => {
                a.kind.own_default().or(Some(&a.typ))
            }
            _ => None,
        });
        if let Some(dt) = default_typ
            && !may_be_function(dt, &ctx.env)
        {
            return LambdaFacts::PURE;
        }
        if let ExprKind::Ref { name: ref_name } = &default_expr.kind {
            let mut view = ctx.env.clone();
            view.lexical = d.env.clone();
            if let Ok(Some((_, bind))) = view.lookup_bind(&d.scope.lexical, ref_name) {
                if !may_be_function(&bind.typ, &ctx.env) {
                    return LambdaFacts::PURE;
                }
                let bid = bind.id;
                if (unresolved.params)(bid) {
                    return LambdaFacts::PURE;
                }
                if ctx.var_written(bid) {
                    return unresolved.facts;
                }
                if let Some(def) = ctx
                    .bind_to_lambda
                    .get(&bid)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .or_else(|| {
                        ctx.fn_forward_resolutions
                            .get(&bid)
                            .and_then(|lid| lambda_def(ctx, *lid))
                    })
                {
                    return of_def(def);
                }
                if let Some(info) = ctx.builtin_binding(bid) {
                    return ctx.builtin_effect(info.name.as_str()).facts();
                }
                if let Some(&tm) = ctx.env.trait_methods.get(&bid) {
                    return trait_method_floor(&ctx.env, tm);
                }
            }
            return unresolved.facts;
        }
        match default_typ {
            Some(dt) if may_be_function(dt, &ctx.env) => unresolved.facts,
            _ => LambdaFacts::PURE,
        }
    };
    cs.args.iter().fold(LambdaFacts::PURE, |acc, (key, a)| {
        if a.stage == ArgStage::Placeholder {
            return acc.join(placeholder_facts(key));
        }
        let Some(n) = a.node.as_ref() else { return acc };
        let is_cb = match formal_ft {
            Some(ft) => formal_type_of_key(ft, key)
                .is_none_or(|ftyp| is_callback_formal(ft, ftyp, &ctx.env)),
            // CR claude for claude: [bug/low] An argument that holds a function (a
            // struct, tuple, array or abstract) is skipped here because it is not one
            // itself. A callee that takes its formal apart (`|{f}, x| f(x)`) is marked
            // as calling its own parameter, which leaves the caller to join the
            // argument's facts, so nobody judges the callback. An impl with type
            // parameters whose `#[pure]` method calls `app({f: |v| count(v)}, 1)`
            // therefore builds when no static call reaches it, though the book says it
            // fails, and so does an uncalled `#[pure]` lambda with that body. The same
            // function passed bare is refused, and so is the held one once an instance
            // is analysed. Besides `may_be_function`, count an argument whose type
            // holds a function anywhere, here and in `def_body_facts`: `Type::holds_fn`
            // finds one in a struct, tuple or array but not in an abstract's payload
            // (`|W(f), x| f(x)` has the same gap). Fix c-lambda-b-02 first, or this
            // guess will also refuse a called function that hands over a struct whose
            // function is never called. probe:
            // design/review-2026-12-26/repro/c-lambda-b-pure-misses-held-callback.gx
            // (c-lambda-b-03)
            None => may_be_function(n.typ(), &ctx.env),
        };
        if is_cb { acc.join(function(n)) } else { acc }
    })
}

/// A call's facts by its callee alone.
fn callee_own_facts(
    cs: &CallSite,
    graph: Option<&StaticCallGraph<'_>>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    skip_callee_unresolved_traits: bool,
    pending: &mut dyn FnMut(LambdaInstanceId),
) -> LambdaFacts {
    let of_def = |lid: LambdaId| -> LambdaFacts {
        lambda_def(ctx, lid)
            .map(|d| {
                if unresolved.proven_only {
                    return def_known_facts(d)
                        .join(captured_param_facts(d, ctx, unresolved));
                }
                let mut f = def_facts(d).join(captured_param_facts(d, ctx, unresolved));
                if !skip_callee_unresolved_traits {
                    let subst = callee_arg_subst(d.sig(), cs, &ctx.env);
                    let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
                    seen.insert(d.id);
                    f = f.join(unresolved_trait_facts_seen_with(
                        d,
                        (!subst.is_empty()).then_some(&*subst),
                        ctx,
                        unresolved,
                        &mut seen,
                    ));
                }
                f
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
