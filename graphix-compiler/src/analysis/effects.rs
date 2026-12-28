use super::{
    BindReads, builtin_compared, builtin_compares_places, call_graph::StaticCallGraph,
    callee_def, calls_builtin, calls_recursive, can_use_self_bind, compared_types,
    compares_places, formal_type_of_key, handed_def, is_callback_formal,
    is_dynamic_module, lambda_def, may_be_function, var_varies,
};
use crate::{
    ApplyView, BindId, CompileCtx, LambdaId, LambdaInstanceId, Node, NodeView, OpenUse,
    OpenUses, Refs,
    dbgenv::gxdbg_effect,
    effects::LambdaFacts,
    env::{Env, TraitMethodRef},
    expr::{Expr, ExprKind},
    fusion,
    node::{
        callsite::{ArgKey, ArgStage, CallSite, static_builtin},
        lambda::{GXLambda, LambdaDef, ParamCalls},
    },
    profile::{self, Phase},
    tracked::TrackedMap,
    typ::{CoreTrait, FnArgType, FnType, Type, strictly_identical},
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

fn record_scheme_arg(out: &mut AHashMap<usize, Type>, slot: usize, actual: &Type) {
    match out.entry(slot) {
        std::collections::hash_map::Entry::Vacant(e) => {
            e.insert(actual.clone());
        }
        std::collections::hash_map::Entry::Occupied(mut e) => {
            let prev = e.get();
            if !strictly_identical(prev, actual) {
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
        let mut actual = &actual_d;
        let expanded;
        if let Type::Ref(_) = actual
            && !matches!(formal, Type::Scheme(_) | Type::App(..) | Type::Ref(_))
            && let Ok(t) = actual.lookup_ref(env)
        {
            expanded = t;
            actual = &expanded;
        }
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
            Type::Fn(f) => {
                if let Type::Fn(a) = actual {
                    match_signature(f, a, env, out);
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
            Type::Ref(fr) => match actual {
                Type::Ref(ar) => {
                    let same = match (fr.resolve_in(env), ar.resolve_in(env)) {
                        (Some(fd), Some(ad)) => fd.def_key() == ad.def_key(),
                        _ => fr.name == ar.name,
                    };
                    if same && fr.params.len() == ar.params.len() {
                        for (f, a) in fr.params.iter().zip(ar.params.iter()) {
                            match_scheme_args(f, a, env, out);
                        }
                    }
                }
                _ => {
                    if let Ok(f) = formal.lookup_ref(env) {
                        match_scheme_args(&f, actual, env, out)
                    }
                }
            },
            _ => (),
        }
    });
}

fn replace_scheme_slots(t: &Type, map: &AHashMap<usize, Type>) -> Type {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => match tv.binding() {
            Some(b) => replace_scheme_slots(&b, map),
            None => t.clone(),
        },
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

fn match_signature(
    formal: &FnType,
    actual: &FnType,
    env: &Env,
    out: &mut AHashMap<usize, Type>,
) {
    for (f, a) in formal.args.iter().zip(actual.args.iter()) {
        match_scheme_args(&f.typ, &a.typ, env, out);
        if let (Some(f), Some(a)) = (f.kind.own_default(), a.kind.own_default()) {
            match_scheme_args(f, a, env, out);
        }
    }
    match_scheme_args(&formal.rtype, &actual.rtype, env, out);
}

/// The implementations a trait call's judgement has been through, each at the
/// receiver it was reached with.
#[derive(Default)]
struct Reached(LPooled<Vec<(LambdaId, Type)>>);

impl Reached {
    /// A method that calls its trait at ever larger types reaches no end.
    const MOST: usize = 256;

    /// Whether `id` was not yet reached at `recv`; `None` past the most a
    /// judgement goes through.
    fn enter(&mut self, id: LambdaId, recv: &Type) -> Option<bool> {
        if self.0.iter().any(|(i, t)| *i == id && strictly_identical(t, recv)) {
            return Some(false);
        }
        if self.0.len() == Self::MOST {
            return None;
        }
        self.0.push((id, recv.clone()));
        Some(true)
    }
}

/// What each variable of `d`'s signature is where `d` is used.
type Subst = LPooled<AHashMap<usize, Type>>;

/// [`Subst`] of `d` handed on at type `at`.
fn subst_at(d: &LambdaDef, at: &Type, env: &Env) -> Subst {
    let mut map = Subst::take();
    match_scheme_args(&Type::Fn(d.sig().clone()), at, env, &mut map);
    map
}

/// [`Subst`] of `d` called by `cs`.
fn subst_called(d: &LambdaDef, cs: &CallSite, env: &Env) -> Subst {
    let mut map = match cs.ftype() {
        None => subst_at(d, cs.fnode().typ(), env),
        Some(ft) => {
            let mut map = Subst::take();
            match_signature(d.sig(), ft, env, &mut map);
            map
        }
    };
    let copies = cs.copies().into_iter().flatten();
    map.extend(copies.map(|(slot, t)| (*slot, t.clone())));
    map
}

// XCR claude for claude: [bug/low] An argument that holds a function (a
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
// 2026-12-28 claude: Closed by the fix of rev1228-09. ParamCalls::own names the
// parameters a definition's body calls, taken apart or not, and a call joins
// the facts of what it hands to each: a function held in a structure is one the
// check cannot trace, so it counts as async, and a structure whose function is
// never called does not. Fails without it:
// lang::traits::generic_impl_hands_state_in_a_struct.

/// The arguments of a call its callee calls, or hands on to be called.
enum Called<'a> {
    /// Those a signature types as functions: a builtin's, a collection's, a
    /// trait method's.
    Typed(crate::TypArc<FnType>),
    /// Those a definition's body was seen to call.
    ByBody(&'a LambdaDef),
    /// A builtin known by name alone: any argument that may be a function.
    AnyFunction,
}

impl<'a> Called<'a> {
    fn of(cs: &CallSite, ctx: &'a CompileCtx) -> Option<Self> {
        if let NodeView::Ref(r) = cs.fnode().view()
            && let Some(&tm) = ctx.env.trait_methods.get(&r.id)
        {
            let def = ctx.env.trait_def(tm.trait_id)?;
            return Some(Self::Typed(def.methods.get(tm.index)?.typ.clone()));
        }
        match callee_def(cs, ctx) {
            Some(d) if d.is_builtin() || d.is_collection() => {
                Some(Self::Typed(d.sig().clone()))
            }
            Some(d) => {
                let calls = !d.param_calls.lock().own.is_empty();
                calls.then_some(Self::ByBody(d))
            }
            None => calls_builtin(cs, ctx).then_some(Self::AnyFunction),
        }
    }

    fn includes(&self, key: &ArgKey, typ: &Type, env: &Env) -> bool {
        match self {
            Self::Typed(ft) => formal_type_of_key(ft, key)
                .is_none_or(|formal| is_callback_formal(ft, formal, env)),
            Self::ByBody(d) => {
                let own = &d.param_calls.lock().own;
                ArgKey::of_formals(&d.sig().args)
                    .position(|k| k == *key)
                    .is_some_and(|i| own.contains(&(i as u32)))
            }
            Self::AnyFunction => may_be_function(typ, env),
        }
    }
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
    defaults: &[Node],
    ctx: &CompileCtx,
) -> (LambdaFacts, ParamCalls) {
    let mut params: LPooled<IntMap<BindId, u32>> = LPooled::take();
    for (i, p) in g.args().iter().enumerate() {
        p.ids(&mut |id| {
            params.insert(id, i as u32);
        });
    }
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
        |id: BindId| params.contains_key(&id) || ctx.def_gate_params.contains_key(&id);
    let unresolved = |facts, proven_only| Unresolved {
        params: &open_param,
        facts,
        proven_only,
        defers_open: true,
    };
    let guess = unresolved(LambdaFacts::ASYNC, false);
    let proven = unresolved(LambdaFacts::PURE, true);
    let mut calls = ParamCalls::default();
    let param = |id: BindId, calls: &mut ParamCalls| match params.get(&id) {
        Some(i) => {
            if !calls.own.contains(i) {
                calls.own.push(*i)
            }
            true
        }
        None if ctx.def_gate_params.contains_key(&id) => {
            if !calls.captured.contains(&id) {
                calls.captured.push(id)
            }
            true
        }
        None => false,
    };
    // The check has not decided the cells of the body yet, so a type is
    // recorded as it stands, and settles with the definition.
    let mut uses = OpenUses::default();
    // what `d` leaves to its users
    let used = |d: &LambdaDef,
                subst: &dyn Fn() -> Subst,
                calls: &mut ParamCalls,
                uses: &mut OpenUses| {
        for &id in d.param_calls.lock().captured.iter() {
            param(id, calls);
        }
        if let Some(open) = ctx.open_uses.lock().get(&d.id) {
            let subst = subst();
            for (u, typ) in open.0.iter() {
                uses.add(*u, replace_scheme_slots(typ, &subst))
            }
        }
    };
    let compared = |t: &Type, uses: &mut OpenUses| {
        if t.has_tvar() || t.compares_refs(&ctx.env) {
            uses.add(OpenUse::Compared, t.clone())
        }
    };
    for n in defaults {
        if let Some(d) = handed_def(n, ctx) {
            used(d, &|| subst_at(d, n.typ(), &ctx.env), &mut calls, &mut uses)
        }
    }
    let bind_reads = ctx.bind_reads.lock();
    let (known, full) = walk_body_pair(g, ctx, &bind_reads, &mut |n| {
        let NodeView::CallSite(cs) = n.view() else {
            compared_types(n).into_iter().flatten().for_each(|t| compared(t, &mut uses));
            return None;
        };
        if let NodeView::Ref(r) = cs.fnode().view()
            && param(r.id, &mut calls)
        {
            return Some((LambdaFacts::PURE, LambdaFacts::PURE));
        }
        if recursive(cs) {
            return Some((LambdaFacts::PURE, LambdaFacts::PURE));
        }
        if let NodeView::Ref(r) = cs.fnode().view()
            && let Some(&tm) = ctx.env.trait_methods.get(&r.id)
        {
            if let Some(recv) = trait_call_receiver_type(cs, tm, &ctx.env) {
                uses.add(OpenUse::Method(tm), recv.clone())
            }
        } else if let Some(name) = static_builtin(ctx, cs) {
            builtin_compared(cs, name, ctx).for_each(|t| compared(t, &mut uses))
        } else if let Some(d) = callee_def(cs, ctx).filter(|d| d.id != g.id()) {
            used(d, &|| subst_called(d, cs, &ctx.env), &mut calls, &mut uses)
        }
        if let Some(called) = Called::of(cs, ctx) {
            for (key, arg) in cs.args.iter() {
                let Some(a) = arg.node.as_ref() else { continue };
                if arg.stage == ArgStage::Placeholder
                    || !called.includes(key, a.typ(), &ctx.env)
                {
                    continue;
                }
                if let NodeView::Ref(r) = a.view() {
                    param(r.id, &mut calls);
                }
                if let Some(cb) = handed_def(a, ctx).filter(|cb| cb.id != g.id()) {
                    used(cb, &|| subst_at(cb, a.typ(), &ctx.env), &mut calls, &mut uses)
                }
            }
        }
        let facts = |unresolved| callee_facts(cs, None, ctx, unresolved, &mut |_| ());
        Some((facts(&proven), facts(&guess)))
    });
    drop(bind_reads);
    if !uses.0.is_empty() {
        ctx.open_uses.lock().insert(g.id(), uses);
    }
    if let Some(d) = lambda_def(ctx, g.id()) {
        d.join_proven_facts(known);
    }
    (known.join(full), calls)
}

/// One body's proven and conservative facts, nested lambda bodies
/// excluded, a node's from `of` where it gives them.
fn walk_body_pair(
    g: &GXLambda,
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
    of: &mut dyn FnMut(&Node) -> Option<(LambdaFacts, LambdaFacts)>,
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
        let (ek, ef) = match of(n) {
            Some(facts) => facts,
            None => {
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
    let mut deferred = false;
    let facts = callee_own_facts(cs, graph, ctx, unresolved, &mut |iid| {
        deferred = true;
        pending(iid);
    });
    match Called::of(cs, ctx) {
        Some(called) if !deferred => {
            facts.join(callback_facts(cs, &called, ctx, unresolved))
        }
        Some(_) | None => facts,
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
    /// A definition's check: its [`OpenUses`] and its callees' are recorded,
    /// to be judged once their types have settled.
    defers_open: bool,
}

impl Unresolved<'_> {
    /// An analysis of instances: anything unresolved may be async.
    pub(super) const ASYNC: Unresolved<'static> = Unresolved {
        params: &|_| false,
        facts: LambdaFacts::ASYNC,
        proven_only: false,
        defers_open: false,
    };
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

fn trait_call_receiver_type<'a>(
    cs: &'a CallSite,
    tm: TraitMethodRef,
    env: &Env,
) -> Option<&'a Type> {
    let def = env.trait_def(tm.trait_id)?;
    let m = def.methods.get(tm.index)?;
    let pos = m.typ.args[..m.self_index?].iter().filter(|a| a.is_positional()).count();
    Some(cs.args.get(&ArgKey::Positional(pos))?.node.as_ref()?.typ())
}

fn method_facts(
    tm: TraitMethodRef,
    recv: &Type,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut Reached,
) -> LambdaFacts {
    let floor = trait_method_floor(&ctx.env, tm);
    let Some(def) = ctx.env.trait_def(tm.trait_id) else {
        return floor;
    };
    let Some(m) = def.methods.get(tm.index) else {
        return floor;
    };
    let recv = recv.resolve_tvars().normalize();
    // the built-in equality, where no implementation stands
    if CoreTrait::of_id(def.id) == Some(CoreTrait::Eq) && recv.compares_refs(&ctx.env) {
        return LambdaFacts::READS_WRITTEN;
    }
    let undecided = recv.first_open(&|_| true).is_some();
    if undecided || matches!(recv, Type::Any | Type::Bottom) {
        return floor;
    }
    let self_pos = m
        .self_index
        .map(|idx| m.typ.args[..idx].iter().filter(|a| a.is_positional()).count());
    // the call's own judgement covers what the method types as a function
    let is_cb = |a: &FnArgType| is_callback_formal(&m.typ, &a.typ, &ctx.env);
    let of_member =
        |member: &Type, recv_whole: &Type, seen: &mut Reached| -> LambdaFacts {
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
            match bound_def(bind, ctx) {
                Some(md) => {
                    match seen.enter(md.id, recv_whole) {
                        Some(true) => (),
                        Some(false) => return LambdaFacts::PURE,
                        None => return floor,
                    }
                    let uncovered = match md.is_collection() {
                        true => !m.typ.args.iter().any(is_cb),
                        false => md
                            .param_calls
                            .lock()
                            .own
                            .iter()
                            .any(|i| !m.typ.args.get(*i as usize).is_some_and(is_cb)),
                    };
                    let own = match uncovered {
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
                    def_facts(md)
                        .join(own)
                        .join(captured_param_facts(md, ctx, unresolved))
                        .join(open_facts(md, &self_map, ctx, unresolved, seen))
                }
                None => floor,
            }
        };
    if def.hole {
        let Ok(Some((ctor, whole))) =
            crate::node::traits::receiver_constructor(&ctx.env, &recv)
        else {
            return floor;
        };
        return of_member(&ctor, &whole, seen);
    }
    let mut self_t = recv;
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

/// The facts of what `d` does at types its check left open, its signature's
/// variables standing for what `subst` maps them to.
fn open_facts(
    d: &LambdaDef,
    subst: &AHashMap<usize, Type>,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut Reached,
) -> LambdaFacts {
    let uses = match ctx.open_uses.lock().get(&d.id) {
        Some(u) if !u.0.is_empty() => u.clone(),
        _ => return LambdaFacts::PURE,
    };
    uses.0.iter().fold(LambdaFacts::PURE, |acc, (u, typ)| {
        let typ = replace_scheme_slots(typ, subst);
        acc.join(match u {
            OpenUse::Method(tm) => method_facts(*tm, &typ, ctx, unresolved, seen),
            OpenUse::Compared if typ.compares_refs(&ctx.env) => {
                LambdaFacts::READS_WRITTEN
            }
            OpenUse::Compared => LambdaFacts::PURE,
        })
    })
}

/// A definition's facts, its trait calls judged as its check left them.
pub(crate) fn settled_facts(d: &LambdaDef, ctx: &CompileCtx) -> LambdaFacts {
    let seen = &mut Reached::default();
    def_facts(d).join(open_facts(d, &AHashMap::default(), ctx, &Unresolved::ASYNC, seen))
}

/// How the statements of a checked input initialize its bindings.
pub(crate) struct Initializers<'a> {
    roots: &'a [Node],
    index: OnceCell<(LPooled<IntMap<BindId, &'a Node>>, LPooled<IntSet<BindId>>)>,
}

impl<'a> Initializers<'a> {
    pub(crate) fn of(roots: &'a [Node]) -> Self {
        Self { roots, index: OnceCell::new() }
    }

    /// Whether `d`, or a function it names, reads a binding whose value the
    /// check proves can change: a written one, a dynamic module's export, or
    /// one initialized from such a binding or by what is not pure. What the
    /// check cannot resolve is the build's to judge.
    pub(crate) fn captures_varying(&self, d: &LambdaDef, ctx: &CompileCtx) -> bool {
        const PROVEN: Unresolved<'static> = Unresolved {
            params: &|_| false,
            facts: LambdaFacts::PURE,
            proven_only: true,
            defers_open: true,
        };
        let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
        let mut stack: LPooled<Vec<BindId>> = LPooled::take();
        d.captured_ids(&mut |id| stack.push(id));
        while let Some(id) = stack.pop() {
            if !seen.insert(id) {
                continue;
            }
            if ctx.var_written(id) {
                return true;
            }
            if let Some(d) = bound_def(id, ctx) {
                d.captured_ids(&mut |id| stack.push(id));
                continue;
            }
            let (inits, exports) = self.index.get_or_init(|| {
                let mut inits: LPooled<IntMap<BindId, &'a Node>> = LPooled::take();
                let mut exports: LPooled<IntSet<BindId>> = LPooled::take();
                for root in self.roots {
                    fusion::for_each_node(root, &mut |n| match n.view() {
                        NodeView::Bind(b) => b.pattern.ids(&mut |id| {
                            inits.insert(id, &b.node);
                        }),
                        NodeView::Module(m) if is_dynamic_module(m) => {
                            m.exports(&mut |id| {
                                exports.insert(id);
                            })
                        }
                        _ => (),
                    });
                }
                (inits, exports)
            });
            if exports.contains(&id) {
                return true;
            }
            let Some(init) = inits.get(&id) else { continue };
            let mut known = LambdaFacts::PURE;
            fusion::for_each_node(init, &mut |n| {
                known = known.join(node_facts(n, ctx, OwnTargets::All, None, &mut |cs| {
                    callee_facts(cs, None, ctx, &PROVEN, &mut |_| ())
                }))
            });
            if !known.is_pure_function() {
                return true;
            }
            let mut refs = Refs::without_callees();
            init.refs(&mut refs);
            refs.with_external_refs(|id| stack.push(id));
        }
        false
    }
}

/// The facts of a definition where it is used: its own, those of the function
/// parameters around it that its body calls, and those of its trait calls.
fn used_def_facts(
    d: &LambdaDef,
    subst: impl FnOnce() -> Subst,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let captured = captured_param_facts(d, ctx, unresolved);
    if unresolved.proven_only {
        return def_known_facts(d).join(captured);
    }
    let facts = def_facts(d).join(captured);
    if unresolved.defers_open {
        return facts;
    }
    facts.join(open_facts(d, &subst(), ctx, unresolved, &mut Reached::default()))
}

/// The facts of the functions a builtin, collection, or higher-order call is
/// handed: each argument its callee calls, by the definition it is, else
/// `unresolved`'s. A function inside a structure is not looked for there.
fn callback_facts(
    cs: &CallSite,
    called: &Called,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let of_def = |d: &LambdaDef, at: &Type| -> LambdaFacts {
        let facts = used_def_facts(d, || subst_at(d, at, &ctx.env), ctx, unresolved);
        let calls_own = d.is_collection() || !d.param_calls.lock().own.is_empty();
        match calls_own && !unresolved.proven_only {
            true => facts.join(LambdaFacts::ASYNC),
            false => facts,
        }
    };
    let function = |n: &Node| -> LambdaFacts {
        match n.view() {
            NodeView::Ref(r) if (unresolved.params)(r.id) => LambdaFacts::PURE,
            _ => handed_def(n, ctx).map_or(unresolved.facts, |d| of_def(d, n.typ())),
        }
    };
    // a default's own trait calls are among its definition's
    let omitted = |key: &ArgKey| -> LambdaFacts {
        let ArgKey::Named(name) = key else { return LambdaFacts::PURE };
        let Some(d) = callee_def(cs, ctx) else { return LambdaFacts::PURE };
        let default = d.argspec.iter().find_map(|arg| {
            arg.pattern.single_bind().filter(|n| **n == *name)?;
            arg.kind.default()
        });
        let Some(default) = default.map(Expr::unparen) else { return LambdaFacts::PURE };
        if let Some(facts) = d.default_lambda_facts(default.id) {
            return facts;
        }
        let name = match &default.kind {
            ExprKind::Constant(_) => return LambdaFacts::PURE,
            ExprKind::Ref { name } => name,
            _ => return unresolved.facts,
        };
        let mut view = ctx.env.clone();
        view.lexical = d.env.clone();
        let Ok(Some((_, bind))) = view.lookup_bind(&d.scope.lexical, name) else {
            return unresolved.facts;
        };
        if (unresolved.params)(bind.id) {
            return LambdaFacts::PURE;
        }
        if ctx.var_written(bind.id) {
            return unresolved.facts;
        }
        if let Some(def) = bound_def(bind.id, ctx) {
            return of_def(def, &bind.typ);
        }
        if let Some(info) = ctx.builtin_binding(bind.id) {
            return ctx.builtin_effect(info.name.as_str()).facts();
        }
        match ctx.env.trait_methods.get(&bind.id) {
            Some(&tm) => trait_method_floor(&ctx.env, tm),
            None => unresolved.facts,
        }
    };
    cs.args.iter().fold(LambdaFacts::PURE, |acc, (key, a)| {
        let typ = a.node.as_ref().map_or(Type::BOTTOM, |n| n.typ());
        if !called.includes(key, typ, &ctx.env) {
            return acc;
        }
        match (a.stage, a.node.as_ref()) {
            (ArgStage::Placeholder, _) if unresolved.proven_only => acc,
            (ArgStage::Placeholder, _) => acc.join(omitted(key)),
            (_, Some(n)) => acc.join(function(n)),
            (_, None) => acc,
        }
    })
}

/// The definition `bind` holds, where it is known to hold one.
fn bound_def(bind: BindId, ctx: &CompileCtx) -> Option<&LambdaDef> {
    ctx.bind_to_lambda.get(&bind).and_then(|v| v.downcast_ref::<LambdaDef>()).or_else(
        || ctx.fn_forward_resolutions.get(&bind).and_then(|lid| lambda_def(ctx, *lid)),
    )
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
        lambda_def(ctx, lid).map_or(unresolved.facts, |d| {
            used_def_facts(d, || subst_called(d, cs, &ctx.env), ctx, unresolved)
        })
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
            if unresolved.defers_open {
                return match recv {
                    Some(_) => LambdaFacts::PURE,
                    None => trait_method_floor(&ctx.env, tm),
                };
            }
            return match recv {
                Some(recv) => {
                    method_facts(tm, recv, ctx, unresolved, &mut Reached::default())
                }
                None => trait_method_floor(&ctx.env, tm),
            };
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
