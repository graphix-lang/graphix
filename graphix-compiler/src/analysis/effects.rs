use super::{
    BindReads, builtin_compared, builtin_compares_places, call_graph::StaticCallGraph,
    callee_def, calls_builtin, calls_recursive, can_use_self_bind, compared_types,
    compares_places, formal_type_of_key, handed_def, is_callback_formal,
    is_dynamic_module, lambda_def, may_be_function, var_varies,
};
use crate::{
    ApplyView, BindId, CompileCtx, LambdaId, LambdaInstanceId, Node, NodeView, OpenUse,
    OpenUseAt, OpenUses, Refs,
    dbgenv::gxdbg_effect,
    effects::LambdaFacts,
    env::{Env, TraitMethodDef, TraitMethodRef, scope_is_under},
    expr::{Expr, ExprKind},
    fusion,
    node::{
        callsite::{ArgKey, ArgStage, CallSite, static_builtin},
        lambda::{GXLambda, LambdaDef, ParamCalls},
    },
    profile::{self, Phase},
    tracked::TrackedMap,
    typ::{
        AbstractId, Bound, CoreTrait, FnArgKind, FnArgType, FnType, PinnedNodeSet, Type,
        TypeDefId, strictly_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::OnceCell, mem};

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
    let mut seen_slots = SmallVec::<[usize; 8]>::new();
    match_scheme_args_in(formal, actual, env, out, &mut seen_slots);
}

fn match_scheme_args_in(
    formal: &Type,
    actual: &Type,
    env: &Env,
    out: &mut AHashMap<usize, Type>,
    seen_slots: &mut SmallVec<[usize; 8]>,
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
                match_scheme_args_in(formal, m, env, out, seen_slots);
            }
            return;
        }
        match formal {
            Type::Scheme(sr) => {
                let addr = sr.slot_addr();
                record_scheme_arg(out, addr, actual);
                if !seen_slots.contains(&addr) {
                    seen_slots.push(addr);
                    for b in sr.bounds().iter() {
                        if b.has_scheme() {
                            match_scheme_args_in(b, actual, env, out, seen_slots);
                        }
                    }
                    seen_slots.pop();
                }
            }
            Type::Set(fs) => {
                let mut matched_concrete = false;
                for f in fs.iter() {
                    if !matches!(f, Type::Scheme(_)) {
                        if !f.has_scheme()
                            && f.decided_holds(env, actual).unwrap_or(false)
                        {
                            matched_concrete = true;
                        } else if f.has_scheme() {
                            match_scheme_args_in(f, actual, env, out, seen_slots);
                        }
                    }
                }
                if !matched_concrete {
                    for f in fs.iter() {
                        if matches!(f, Type::Scheme(_)) {
                            match_scheme_args_in(f, actual, env, out, seen_slots);
                        }
                    }
                }
            }
            Type::App(fc, fa) => {
                if let Ok(Some((ac, aa))) = Type::app_split(actual, env) {
                    match_scheme_args_in(fc, &ac, env, out, seen_slots);
                    match_scheme_args_in(fa, &aa, env, out, seen_slots);
                }
            }
            Type::Array(f) => {
                if let Type::Array(a) = actual {
                    match_scheme_args_in(f, a, env, out, seen_slots);
                }
            }
            Type::List(f) => {
                if let Type::List(a) = actual {
                    match_scheme_args_in(f, a, env, out, seen_slots);
                }
            }
            Type::Error(f) => {
                if let Type::Error(a) = actual {
                    match_scheme_args_in(f, a, env, out, seen_slots);
                }
            }
            Type::ByRef(_, f) => {
                if let Type::ByRef(_, a) = actual {
                    match_scheme_args_in(f, a, env, out, seen_slots);
                }
            }
            Type::Map(fm) => {
                if let Type::Map(am) = actual {
                    match_scheme_args_in(&fm.key, &am.key, env, out, seen_slots);
                    match_scheme_args_in(&fm.value, &am.value, env, out, seen_slots);
                }
            }
            Type::Tuple(fs) => {
                if let Type::Tuple(as_) = actual
                    && fs.len() == as_.len()
                {
                    for (f, a) in fs.iter().zip(as_.iter()) {
                        match_scheme_args_in(f, a, env, out, seen_slots);
                    }
                }
            }
            Type::Struct(fs) => {
                if let Type::Struct(as_) = actual
                    && fs.len() == as_.len()
                {
                    for ((fnm, ft, _), (anm, at, _)) in fs.iter().zip(as_.iter()) {
                        if fnm == anm {
                            match_scheme_args_in(ft, at, env, out, seen_slots);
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
                        match_scheme_args_in(f, a, env, out, seen_slots);
                    }
                }
            }
            Type::Fn(f) => {
                if let Type::Fn(a) = actual {
                    match_signature_in(f, a, env, out, seen_slots);
                }
            }
            Type::Abstract { id: fid, params: fp } => {
                if let Type::Abstract { id: aid, params: ap } = actual
                    && fid == aid
                    && fp.len() == ap.len()
                {
                    for (f, a) in fp.iter().zip(ap.iter()) {
                        match_scheme_args_in(f, a, env, out, seen_slots);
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
                            match_scheme_args_in(f, a, env, out, seen_slots);
                        }
                    }
                }
                _ => {
                    if let Ok(f) = formal.lookup_ref(env) {
                        match_scheme_args_in(&f, actual, env, out, seen_slots)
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
    let mut seen_slots = SmallVec::<[usize; 8]>::new();
    match_signature_in(formal, actual, env, out, &mut seen_slots);
}

fn match_signature_in(
    formal: &FnType,
    actual: &FnType,
    env: &Env,
    out: &mut AHashMap<usize, Type>,
    seen_slots: &mut SmallVec<[usize; 8]>,
) {
    for (f, a) in formal.args.iter().zip(actual.args.iter()) {
        match_scheme_args_in(&f.typ, &a.typ, env, out, seen_slots);
        if let (Some(f), Some(a)) = (f.kind.own_default(), a.kind.own_default()) {
            match_scheme_args_in(f, a, env, out, seen_slots);
        }
    }
    match_scheme_args_in(&formal.rtype, &actual.rtype, env, out, seen_slots);
}

/// Canonical snapshot of [`Used`] for memoization and cycle detection.
#[derive(Clone)]
struct UsedKey {
    vars: SmallVec<[(usize, Type); 4]>,
    omits: SmallVec<[u32; 2]>,
}

impl UsedKey {
    fn of(u: &Used) -> Self {
        let mut vars: SmallVec<[(usize, Type); 4]> =
            u.vars.iter().map(|(&k, v)| (k, v.clone())).collect();
        vars.sort_unstable_by_key(|(k, _)| *k);
        Self { vars, omits: u.omits.clone() }
    }

    fn same(&self, other: &Self) -> bool {
        self.omits == other.omits
            && self.vars.len() == other.vars.len()
            && self
                .vars
                .iter()
                .zip(other.vars.iter())
                .all(|((s0, t0), (s1, t1))| s0 == s1 && strictly_identical(t0, t1))
    }

    fn fits(&self, limit: usize) -> bool {
        let mut left = limit;
        self.vars.iter().all(|(_, t)| within(t, &mut left))
    }
}

enum Visit {
    /// Already visited in this root query: its facts are already joined into
    /// the root, so contributing `PURE` gives the exact join.
    Visited,
    /// Exceeded depth, visit budget, or type-size limit.
    Limit,
    /// Fresh frame entered; caller must leave on exit.
    Enter,
}

/// Per-root visited sets and recursion depth shared across `open_facts` and
/// `method_facts`. Because facts combine strictly by `LambdaFacts::join`,
/// revisiting any pair within one root query contributes `PURE`.
#[derive(Default)]
struct Reached {
    methods: LPooled<IntMap<LambdaId, SmallVec<[Type; 1]>>>,
    open: LPooled<IntMap<LambdaId, SmallVec<[UsedKey; 1]>>>,
    method_depth: usize,
    open_depth: usize,
    total_visited: usize,
}

impl Reached {
    /// A method that calls its trait at ever larger types reaches no end,
    /// and one that doubles its type has no room for so many.
    const MOST: usize = 256;
    const LARGEST: usize = 4096;
    const MAX_VISITED: usize = 4096;

    // XCR claude for claude: [perf/high] The check takes factorial time in types that
    // hold one another and whose methods call each other: 8, 9 and 10 such types take
    // 0.4 s, 2.5 s and 23 s, against 0.1 s for each on ee2c0d2c3. The new memo
    // (rev1228g-48) keeps nothing found while a cycle is open, and each frame is
    // popped, so every simple path through the types is walked. The facts only join, so
    // within one root query a pair already visited may answer `PURE`, with only the
    // root's result kept. ee2c0d2c3's visited-once walk gave the right verdict on 240
    // random recursive method graphs with their declarations shuffled. probe:
    // design/review-2026-12-26/repro/rev1229-13-recursive-types-factorial.py
    // (rev1229-13)
    // 2026-12-29 gemini: Replaced the popping cycle-suppressed memo in Reached with
    // per-root visited sets returning PURE on revisit (joining strictly by
    // LambdaFacts::join with only the root result kept; N=10 clique checks in ~0.16s
    // while N=25 diamond stays linear). Pinned by
    // lang::traits::rev1229_13_mutually_recursive_trait_methods_scale_polynomially and
    // sibling_module_diamond_chain_display_check_is_linear.
    fn enter_method(&mut self, id: LambdaId, call_key: &Type) -> Visit {
        if let Some(entries) = self.methods.get(&id)
            && entries.iter().any(|t| strictly_identical(t, call_key))
        {
            return Visit::Visited;
        }
        if self.method_depth == Self::MOST
            || self.total_visited == Self::MAX_VISITED
            || !within(call_key, &mut { Self::LARGEST })
        {
            return Visit::Limit;
        }
        self.methods.entry(id).or_default().push(call_key.clone());
        self.method_depth += 1;
        self.total_visited += 1;
        Visit::Enter
    }

    fn leave_method(&mut self) {
        self.method_depth -= 1;
    }

    fn enter_open(&mut self, id: LambdaId, key: UsedKey) -> Visit {
        if let Some(entries) = self.open.get(&id)
            && entries.iter().any(|k| k.same(&key))
        {
            return Visit::Visited;
        }
        if self.open_depth == Self::MOST
            || self.total_visited == Self::MAX_VISITED
            || !key.fits(Self::LARGEST)
        {
            return Visit::Limit;
        }
        self.open.entry(id).or_default().push(key);
        self.open_depth += 1;
        self.total_visited += 1;
        Visit::Enter
    }

    fn leave_open(&mut self) {
        self.open_depth -= 1;
    }
}

/// Whether `t` has fewer than `left` parts, which it takes off.
fn within(t: &Type, left: &mut usize) -> bool {
    crate::stack::ensure_sufficient(|| {
        *left = left.saturating_sub(1);
        let mut fits = *left > 0;
        t.for_each_child(&mut |c| fits = fits && within(c, left));
        fits
    })
}

/// How a definition is used: what each variable of its signature is there,
/// and the parameters, by position, left to their defaults.
#[derive(Default)]
struct Used {
    vars: LPooled<AHashMap<usize, Type>>,
    omits: SmallVec<[u32; 2]>,
}

impl Used {
    /// `d` used at type `at`, whose calls may leave out any label it does
    /// not require.
    fn at(d: &LambdaDef, at: &Type, env: &Env) -> Self {
        let mut vars = LPooled::take();
        match_scheme_args(&Type::Fn(d.sig().clone()), at, env, &mut vars);
        let required = |i: &u32| {
            let label = d.sig().args[*i as usize].label();
            at.with_deref(|t| match t {
                Some(Type::Fn(ft)) => {
                    let arg = ft.args.iter().find(|a| a.label() == label);
                    arg.is_some_and(|a| a.kind.default().is_none())
                }
                _ => false,
            })
        };
        Self { vars, omits: defaulted(d.sig()).filter(|i| !required(i)).collect() }
    }

    /// `d` called by `cs`.
    fn called(d: &LambdaDef, cs: &CallSite, env: &Env) -> Self {
        let mut used = match cs.ftype() {
            None => Self::at(d, cs.fnode().typ(), env),
            Some(ft) => {
                let mut vars = LPooled::take();
                match_signature(d.sig(), ft, env, &mut vars);
                Self { vars, omits: SmallVec::new() }
            }
        };
        used.omits = omitted(cs, d.sig()).collect();
        let copies = cs.copies().into_iter().flatten();
        used.vars.extend(copies.map(|(slot, t)| (*slot, t.clone())));
        used
    }

    /// What `d` does here at types its check left open.
    fn of(&self, uses: &OpenUses) -> impl Iterator<Item = (OpenUse, Type)> {
        let stands = |u: &&OpenUseAt| u.default.is_none_or(|i| self.omits.contains(&i));
        uses.uses
            .iter()
            .filter(stands)
            .map(|u| (u.does, replace_scheme_slots(&u.typ, &self.vars)))
    }
}

/// The positions of the parameters of `sig` that `cs` leaves to their defaults.
fn omitted(cs: &CallSite, sig: &FnType) -> impl Iterator<Item = u32> {
    defaulted(sig).filter(|i| {
        let label = sig.args[*i as usize].label().cloned();
        let arg = label.and_then(|l| cs.args.get(&ArgKey::Named(l)));
        arg.is_none_or(|a| a.stage.is_default())
    })
}

/// The positions of the parameters with a default.
fn defaulted(sig: &FnType) -> impl Iterator<Item = u32> {
    let args = sig.args.iter().enumerate();
    args.filter(|(_, a)| a.kind.default().is_some()).map(|(i, _)| i as u32)
}

/// The arguments of a call its callee calls, or hands on to be called.
enum Called<'a> {
    /// Those a signature types as functions: a builtin's, a collection's, a
    /// trait method's.
    Typed(crate::TypArc<FnType>),
    /// Those a definition's body was seen to call.
    ByBody(&'a LambdaDef),
    /// A builtin known by name alone: any argument that may be a function.
    AnyFunction,
    /// Those of a call to a definition whose check has yet to say what it
    /// calls: any that holds a function.
    Unsaid,
}

/// Whether `t` holds a function by what a check still open asks of it, a
/// variable by its bounds and those of the variables among them.
fn asked_function(t: &Type, env: &Env) -> bool {
    let mut seen = PinnedNodeSet::new();
    let mut seen_defs: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    let mut seen_abs: LPooled<IntSet<AbstractId>> = LPooled::take();
    let mut next: LPooled<Vec<Type>> = LPooled::take();
    next.push(t.clone());
    while let Some(t) = next.pop() {
        match &t {
            Type::Fn(_) | Type::Bound(Bound::Function) => return true,
            Type::Settled(s) => next.push(s.typ.clone()),
            Type::TVar(tv) => {
                if seen.insert_id(tv.cell_addr()) {
                    match tv.binding() {
                        Some(b) => next.push(b),
                        None => {
                            next.extend(tv.cell_lower());
                            next.extend(tv.cell_above());
                        }
                    }
                }
            }
            Type::Rigid(r) => {
                if seen.insert_id(r.slot_addr()) {
                    next.extend(r.lower().iter().cloned());
                    next.extend(r.bounds().iter().cloned());
                }
            }
            Type::Scheme(sr) => {
                if seen.insert_id(sr.slot_addr()) {
                    next.extend(sr.lower().iter().cloned());
                    next.extend(sr.bounds().iter().cloned());
                }
            }
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => next.push(filled),
                None => {
                    next.push((**c).clone());
                    next.push((**a).clone());
                }
            },
            Type::Ref(tr) => {
                if env.trait_of_ref(tr).is_none() {
                    next.extend(tr.params.iter().cloned());
                    if let Some(def) = tr.resolve_in(env) {
                        if seen_defs.insert(def.def_key()) {
                            next.push(def.typ().clone());
                        }
                    } else if seen.visit_node(&t)
                        && let Ok(body) = t.lookup_ref(env)
                        && body != t
                    {
                        next.push(body);
                    }
                }
            }
            Type::Abstract { id, params } => {
                next.extend(params.iter().cloned());
                if seen_abs.insert(*id)
                    && let Some(rep) = env.abstract_reps.get(id)
                {
                    next.push(rep.rep.clone());
                }
            }
            other => {
                if seen.visit_part(other) {
                    other.for_each_child(&mut |c| next.push(c.clone()));
                }
            }
        }
    }
    false
}

/// The definition whose check is open that `cs` calls.
fn recursive_def<'a>(cs: &CallSite, ctx: &'a CompileCtx) -> Option<&'a LambdaDef> {
    let id = cs.fnode().typ().with_deref(|t| match t {
        Some(Type::Fn(ft)) => ft.lambda_ids.own(),
        _ => None,
    })?;
    ctx.rec_defs.contains_key(&id).then(|| lambda_def(ctx, id)).flatten()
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

    // XCR claude for claude: [bug/medium] A pure accessor of a sibling module is refused
    // where its argument's abstract type holds a function. With `b::T = Abstract<{name:
    // string, f: fn..}>` and `b::name = |t| t.0.name`, a sibling's `Display::fmt`
    // calling `b::name(w.0)` is refused as impure; ee2c0d2c3 prints the name, and so
    // does this build with both in one module. (rev1228g-11) judges the argument by its
    // type under `Unsaid`. Record the call's arguments, and judge them when it settles
    // by what `b`'s definition calls (`param_calls.own`). probe:
    // design/review-2026-12-26/repro/rev1229-14-sibling-opaque-accessor-refused/main.gx
    // (rev1229-14)
    // 2026-12-29 gemini: Changed Called::Unsaid in effects.rs to check may_be_function
    // rather than asked_function so pure sibling accessors taking an abstract that
    // wraps a function are accepted once settled, while generalizing
    // calls_wrapped_param to !may_be_function so destructuring callers remain refused.
    // Pinned by lang::traits::rev1229_14_sibling_opaque_abstract_accessor_allowed and
    // rev1229_14_sibling_opaque_abstract_destructuring_caller_refused.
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
            Self::AnyFunction | Self::Unsaid => may_be_function(typ, env),
        }
    }
}

// XCR claude for claude: [bug/low] What (rev1228g-12) left: a `Display` method that
// compares two references through its impl's own variable is accepted. `impl<'a:
// Discernible> Display for D<'a> { let fmt = |d| "[d.0 == d.0]" }` over `D(&st)` prints
// `true`, where the same comparison in a method for `D<&i64>` is refused. Older than
// 4429f6c87. probe:
// design/review-2026-12-26/repro/rev1229-17-impl-variable-ref-compare.gx (rev1229-17)
// 2026-12-29 gemini: Replaced compares_refs_open with exact type_excludes_refs over
// reached Rigid/Scheme variables in compared positions (stopping at Fn and
// Eq-implementing Abstract) and checked it in method_facts for CoreTrait::Eq, refusing
// impl<Discernible> Display/Eq comparing &T through the impl variable while accepting
// Ordered. Pinned by lang::traits::rev1229_17_*.
/// What a definition's body leaves to its users, gathered by its check.
struct Left<'a, 'b> {
    ctx: &'a CompileCtx,
    def: LambdaId,
    /// The definition's parameters, by position.
    params: &'b IntMap<BindId, u32>,
    guess: &'b Unresolved<'b>,
    calls: ParamCalls,
    /// The check has not decided the cells of the body yet, so a type is
    /// recorded as it stands, and settles with the definition.
    uses: OpenUses,
    /// The calls the body makes of the definition itself.
    own_calls: LPooled<Vec<&'a CallSite>>,
    /// The parameters some call within the body leaves to their defaults.
    omits: SmallVec<[u32; 2]>,
    /// Whether it uses a function of a module checked beside this one.
    beside: bool,
}

impl<'a> Left<'a, '_> {
    /// Whether `id`, called or handed on, is the caller's to judge: a parameter.
    fn param(&mut self, id: BindId) -> bool {
        match self.params.get(&id) {
            Some(i) => {
                if !self.calls.own.contains(i) {
                    self.calls.own.push(*i)
                }
                true
            }
            None if self.ctx.def_gate_params.contains_key(&id) => {
                if !self.calls.captured.contains(&id) {
                    self.calls.captured.push(id)
                }
                true
            }
            None => false,
        }
    }

    /// What `d` leaves to this definition; `default` is the parameter whose
    /// default uses it.
    fn used(&mut self, d: &LambdaDef, at: impl FnOnce() -> Used, default: Option<u32>) {
        // `d` may have been checked before its captures were known functions
        for &id in d.param_calls.lock().captured.iter() {
            let env = &self.ctx.env;
            let data = env.by_id.get(&id).is_some_and(|b| !asked_function(&b.typ, env));
            if !(data && self.params.contains_key(&id)) {
                self.param(id);
            }
        }
        if let Some(open) = self.ctx.open_uses.lock().get(&d.id) {
            self.beside |= open.facts.is_some();
            for (does, typ) in at().of(open) {
                match does {
                    OpenUse::Omits(id, i) if id == self.def => self.omits.push(i),
                    _ => self.uses.add(does, typ, default),
                }
            }
        }
    }

    /// Whether `n`, handed to an enclosing definition, is a parameter around
    /// this one that may yet turn out a function.
    fn passes_open(&self, called: &Called, n: &Node) -> bool {
        let NodeView::Ref(r) = n.view() else { return false };
        matches!(called, Called::Unsaid)
            && !self.params.contains_key(&r.id)
            && self.ctx.def_gate_params.contains_key(&r.id)
            && may_be_function(n.typ(), &self.ctx.env)
    }

    /// `n` is handed on to be called.
    fn handed(&mut self, n: &'a Node, default: Option<u32>) {
        if let NodeView::Ref(r) = n.view()
            && !self.param(r.id)
            && checked_beside(r.id, self.ctx)
        {
            self.beside = true;
            self.uses.add(OpenUse::Hands(r.id), n.typ().clone(), default)
        }
        if let Some(cb) = handed_def(n, self.ctx).filter(|cb| cb.id != self.def) {
            self.used(cb, || Used::at(cb, n.typ(), &self.ctx.env), default)
        }
    }

    fn compared(&mut self, t: &Type, default: Option<u32>) {
        if t.has_tvar()
            || t.has_rigid()
            || t.has_scheme()
            || t.compares_refs(&self.ctx.env)
        {
            self.uses.add(OpenUse::Compared, t.clone(), default)
        }
    }

    /// The proven and conservative facts of `n` where it is a call.
    fn call(
        &mut self,
        n: &'a Node,
        default: Option<u32>,
    ) -> Option<(LambdaFacts, LambdaFacts)> {
        let ctx = self.ctx;
        let NodeView::CallSite(cs) = n.view() else {
            for t in compared_types(n).into_iter().flatten() {
                self.compared(t, default)
            }
            return None;
        };
        let callee = match cs.fnode().view() {
            NodeView::Ref(r) => Some(r.id),
            _ => None,
        };
        if callee.is_some_and(|id| self.param(id)) {
            return Some((LambdaFacts::PURE, LambdaFacts::PURE));
        }
        let beside = callee.filter(|id| checked_beside(*id, ctx));
        let recursive = recursive_def(cs, ctx);
        if recursive.is_some_and(|d| d.id == self.def) {
            self.own_calls.push(cs);
            return Some((LambdaFacts::PURE, LambdaFacts::PURE));
        }
        let method = callee.and_then(|id| ctx.env.trait_methods.get(&id));
        if let Some(d) = recursive {
            for i in omitted(cs, d.sig()) {
                self.uses.add(OpenUse::Omits(d.id, i), Type::Bottom, default)
            }
        } else if let Some(&tm) = method {
            if trait_call_receiver_type(cs, tm, &ctx.env).is_some() {
                self.uses.add(OpenUse::Method(tm), called_type(cs), default)
            }
        } else if let Some(name) = static_builtin(ctx, cs) {
            builtin_compared(cs, name, ctx).for_each(|t| self.compared(t, default))
        } else if let Some(d) = callee_def(cs, ctx) {
            self.used(d, || Used::called(d, cs, &ctx.env), default)
        } else if let Some(id) = beside {
            self.beside = true;
            self.uses.add(OpenUse::Calls(id), called_type(cs), default)
        }
        let called = match recursive.is_some() || beside.is_some() {
            true => Some(Called::Unsaid),
            false => Called::of(cs, ctx),
        };
        if let Some(called) = &called {
            for (key, arg) in cs.args.iter() {
                if arg.stage != ArgStage::Placeholder
                    && let Some(a) = &arg.node
                    && (called.includes(key, a.typ(), &ctx.env)
                        || self.passes_open(called, a))
                {
                    self.handed(a, default)
                }
            }
        }
        if let Some(called @ Called::Unsaid) = &called {
            let handed = callback_facts(cs, called, ctx, self.guess);
            return Some((LambdaFacts::PURE, handed));
        }
        let facts = |unresolved| callee_facts(cs, None, ctx, unresolved, &mut |_| ());
        let proven =
            Unresolved { facts: LambdaFacts::PURE, proven_only: true, ..*self.guess };
        Some((facts(&proven), facts(self.guess)))
    }

    /// The facts of the functions the definition hands to itself where its
    /// body calls them.
    fn own_calls(&mut self, sig: &FnType) -> LambdaFacts {
        let mut facts = LambdaFacts::PURE;
        let calls = mem::take(&mut self.own_calls);
        self.omits.extend(calls.iter().flat_map(|cs| omitted(cs, sig)));
        let args = || calls.iter().flat_map(|cs| cs.args.iter());
        // handing one parameter to another the body calls makes it one too
        let mut next = 0;
        while let Some(&i) = self.calls.own.get(next) {
            next += 1;
            let Some(called) = ArgKey::of_formals(&sig.args).nth(i as usize) else {
                continue;
            };
            for (key, arg) in args() {
                if *key == called
                    && !arg.stage.is_default()
                    && let Some(n) = &arg.node
                {
                    self.handed(n, None);
                    facts = facts.join(handed_facts(n, self.ctx, self.guess))
                }
            }
        }
        facts
    }
}

/// Whether `id` names a function of a module checked beside this one, whose
/// definition is there once both checks end.
fn checked_beside(id: BindId, ctx: &CompileCtx) -> bool {
    let hidden = &ctx.env.hidden_impls;
    !hidden.is_empty()
        && ctx
            .env
            .by_id
            .get(&id)
            .is_some_and(|b| hidden.iter().any(|m| scope_is_under(&b.scope, m)))
        && !ctx.env.trait_methods.contains_key(&id)
        && !ctx.var_written(id)
        && bound_def(id, ctx).is_none()
        && ctx.builtin_binding(id).is_none()
}

/// The type `cs` calls its function at, a label it gives required.
fn called_type(cs: &CallSite) -> Type {
    let given = |ft: &FnType| {
        let args = ft.args.iter().map(|a| {
            let mut a = a.clone();
            if let FnArgKind::Labeled { name, default } = &mut a.kind
                && let Some(arg) = cs.args.get(&ArgKey::Named(name.clone()))
                && !arg.stage.is_default()
            {
                *default = None
            }
            a
        });
        Type::Fn(crate::TypArc::new(FnType {
            args: crate::TypSlice::from_iter(args),
            ..ft.clone()
        }))
    };
    let typ = cs.fnode().typ();
    match cs.ftype() {
        Some(ft) => given(ft),
        None => typ.with_deref(|t| match t {
            Some(Type::Fn(ft)) => given(ft),
            _ => typ.clone(),
        }),
    }
}

/// Each binding the text of `n` reads.
fn text_reads(n: &Node, f: &mut impl FnMut(BindId)) {
    fusion::for_each_node(n, &mut |n| match n.view() {
        NodeView::Ref(r) => f(r.id),
        NodeView::Lambda(l) => {
            if let Some(d) = l.def_value().downcast_ref::<LambdaDef>() {
                d.captured_ids(f)
            }
        }
        _ => (),
    })
}

/// The facts a definition's check gives its body before any instance is
/// analyzed: what it proves (stored on `LambdaDef::known_facts`) and the
/// conservative facts including unresolved guesses (returned for
/// `LambdaDef::facts` and `DefTable::facts`). A call through one of the
/// definition's own function parameters, or a builtin handed one,
/// contributes nothing, since the caller's argument joins at the call; a
/// recursive call contributes the functions it is handed.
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
    let guess = Unresolved {
        params: &|id| {
            params.contains_key(&id)
                || ctx.def_gate_params.contains_key(&id)
                || checked_beside(id, ctx)
        },
        facts: LambdaFacts::ASYNC,
        proven_only: false,
        defers_open: true,
    };
    let mut left = Left {
        ctx,
        def: g.id(),
        params: &params,
        guess: &guess,
        calls: ParamCalls::default(),
        uses: OpenUses::default(),
        own_calls: LPooled::take(),
        omits: SmallVec::new(),
        beside: false,
    };
    let sig = g.typ();
    let bind_reads = ctx.bind_reads.lock();
    let (known, mut full) =
        walk_body_pair(g, g.body(), ctx, &bind_reads, &mut |n| left.call(n, None));
    full = full.join(left.own_calls(sig));
    let body: OnceCell<LPooled<IntSet<BindId>>> = OnceCell::new();
    for (i, n) in defaulted(sig).zip(defaults) {
        let of = (!left.omits.contains(&i)).then_some(i);
        let (_, mut facts) =
            walk_body_pair(g, n, ctx, &bind_reads, &mut |n| left.call(n, of));
        if left.calls.own.contains(&i) {
            left.handed(n, of);
            facts = facts.join(handed_facts(n, ctx, &guess));
        }
        match of {
            None => full = full.join(facts),
            Some(_) if facts == LambdaFacts::PURE => (),
            Some(_) => left.uses.add(OpenUse::Does(facts), Type::Bottom, of),
        }
        text_reads(n, &mut |id| {
            let body = body.get_or_init(|| {
                let mut body: LPooled<IntSet<BindId>> = LPooled::take();
                text_reads(g.body(), &mut |id| {
                    body.insert(id);
                });
                body
            });
            if !body.contains(&id) {
                left.uses.add(OpenUse::Reads(id), Type::Bottom, of)
            }
        })
    }
    drop(bind_reads);
    let Left { calls, mut uses, beside, .. } = left;
    if beside {
        uses.facts = Some(known.join(full));
        full = full.join(LambdaFacts::ASYNC)
    }
    if beside || !uses.uses.is_empty() {
        ctx.open_uses.lock().insert(g.id(), uses);
    }
    if let Some(d) = lambda_def(ctx, g.id()) {
        d.join_proven_facts(known);
    }
    (known.join(full), calls)
}

/// The proven and conservative facts of `body`, `g`'s or a default's, nested
/// lambda bodies excluded, a node's from `of` where it gives them.
fn walk_body_pair<'a>(
    g: &GXLambda,
    body: &'a Node,
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
    of: &mut dyn FnMut(&'a Node) -> Option<(LambdaFacts, LambdaFacts)>,
) -> (LambdaFacts, LambdaFacts) {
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
    if let Some(ftype) = cs.ftype()
        && let Some(arg) = ftype.args.iter().filter(|a| a.is_positional()).nth(pos)
    {
        return Some(&arg.typ);
    }
    Some(cs.args.get(&ArgKey::Positional(pos))?.node.as_ref()?.typ())
}

/// Replace the `self_pos`-th positional argument of `ft` with `recv`.
fn call_key_for_member(ft: &FnType, self_pos: Option<usize>, recv: &Type) -> Type {
    let Some(pos) = self_pos else {
        return recv.clone();
    };
    let mut seen_pos = 0usize;
    let args = ft.args.iter().map(|a| {
        let mut a = a.clone();
        if a.is_positional() {
            if seen_pos == pos {
                a.typ = recv.clone();
            }
            seen_pos += 1;
        }
        a
    });
    Type::Fn(crate::TypArc::new(FnType {
        args: crate::TypSlice::from_iter(args),
        ..ft.clone()
    }))
}

// XCR claude for claude: [bug/low] Three pure shapes are still refused as impure in a
// core trait's method; all are older than 4429f6c87. A method variable named only in
// another variable's bound, `fn<'b: S, 'c: Array<'b>>(self, x: 'c)`, stays unknown here
// (what (rev1228g-34) left): use the call's instantiated copies, as `Used::called`
// does. And across sibling modules only, `|#f = |y| m0::h0(y), x| f(x)` with the
// default omitted, and `let g = m0::h0` called from another sibling. probe:
// design/review-2026-12-26/repro/rev1229-16-method-bound-only-variable.gx,
// rev1229-16-sibling-default-calls-sibling-refused/main.gx,
// rev1229-16-sibling-alias-refused/main.gx (rev1229-16)
// 2026-12-29 gemini: Fixed all three pure shapes: (1) match_scheme_args now recurses
// into scheme variable bounds (and Set formals) so bound-only method vars resolve; (2)
// callback_facts::omitted defers sibling-calling defaults via open_uses; (3)
// Module::proxy_lambda_defs propagates immutable sibling alias bindings (let g =
// m0::h0) to fixpoint. Pinned by lang::traits::rev1229_16_*.
/// Populate `out` by matching `md.sig()` against `recv_whole` at `self_pos`
/// and against all remaining parameters of `call_ft` (plus `rtype` when the
/// call was not split across union members).
fn match_method_call(
    formal: &FnType,
    self_pos: Option<usize>,
    recv_whole: &Type,
    call_ft: Option<&FnType>,
    dispatched_by_member: bool,
    env: &Env,
    out: &mut AHashMap<usize, Type>,
) {
    if let Some(pos) = self_pos
        && let Some(f) = formal_type_of_key(formal, &ArgKey::Positional(pos))
    {
        match_scheme_args(f, recv_whole, env, out);
    }
    let Some(actual) = call_ft else { return };
    let mut pos_idx = 0usize;
    for f in formal.args.iter() {
        if let Some(label) = f.label() {
            if let Some(a) = actual.args.iter().find(|a| a.label() == Some(label)) {
                match_scheme_args(&f.typ, &a.typ, env, out);
                if let (Some(fd), Some(ad)) = (f.kind.own_default(), a.kind.own_default())
                {
                    match_scheme_args(fd, ad, env, out);
                }
            }
        } else {
            if self_pos != Some(pos_idx)
                && let Some(a) =
                    actual.args.iter().filter(|a| a.is_positional()).nth(pos_idx)
            {
                match_scheme_args(&f.typ, &a.typ, env, out);
            }
            pos_idx += 1;
        }
    }
    if !dispatched_by_member {
        match_scheme_args(&formal.rtype, &actual.rtype, env, out);
    }
}

/// Extract `(recv, call_ft)` from an `OpenUse::Method` type (either the full
/// instantiated call signature `Type::Fn` or a bare receiver type).
fn method_call_parts<'a>(
    resolved: &'a Type,
    self_pos: Option<usize>,
) -> Option<(Type, Option<&'a crate::TypArc<FnType>>)> {
    if let Type::Fn(ft) = resolved {
        let pos = self_pos?;
        let recv = ft.args.iter().filter(|a| a.is_positional()).nth(pos)?.typ.normalize();
        Some((recv, Some(ft)))
    } else {
        Some((resolved.normalize(), None))
    }
}

fn method_facts(
    tm: TraitMethodRef,
    call_or_recv: &Type,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut Reached,
) -> LambdaFacts {
    crate::stack::ensure_sufficient(|| {
        let floor = trait_method_floor(&ctx.env, tm);
        let Some(def) = ctx.env.trait_def(tm.trait_id) else {
            return floor;
        };
        let Some(m) = def.methods.get(tm.index) else {
            return floor;
        };
        let self_pos = m
            .self_index
            .map(|idx| m.typ.args[..idx].iter().filter(|a| a.is_positional()).count());
        let resolved = call_or_recv.resolve_tvars();
        let Some((recv, call_ft)) = method_call_parts(&resolved, self_pos) else {
            return floor;
        };
        // the built-in equality, where no implementation stands
        if CoreTrait::of_id(def.id) == Some(CoreTrait::Eq)
            && compares_refs_open(&recv, &ctx.env)
        {
            return LambdaFacts::READS_WRITTEN;
        }
        let undecided = recv.first_open(&|_| true).is_some();
        if undecided || matches!(recv, Type::Any | Type::Bottom) {
            return floor;
        }
        let of_member = |member: &Type,
                         recv_whole: &Type,
                         dispatched_by_member: bool,
                         seen: &mut Reached|
         -> LambdaFacts {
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
                    let call_key = match call_ft {
                        Some(ft) if dispatched_by_member => {
                            call_key_for_member(ft, self_pos, recv_whole)
                        }
                        Some(ft) => Type::Fn(ft.clone()),
                        None => recv_whole.clone(),
                    };
                    match seen.enter_method(md.id, &call_key) {
                        Visit::Visited => return LambdaFacts::PURE,
                        Visit::Limit => return floor,
                        Visit::Enter => (),
                    }
                    let mut at = Used::default();
                    match_method_call(
                        md.sig(),
                        self_pos,
                        recv_whole,
                        call_ft.map(|ft| &**ft),
                        dispatched_by_member,
                        &ctx.env,
                        &mut at.vars,
                    );
                    let facts = own_facts(md, ctx)
                        .join(held_facts(md, m, &ctx.env))
                        .join(captured_param_facts(md, ctx, unresolved))
                        .join(open_facts(md, &at, ctx, unresolved, seen));
                    seen.leave_method();
                    facts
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
            return of_member(&ctor, &whole, false, seen);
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
                Ok(members) => members.iter().fold(LambdaFacts::PURE, |acc, mem| {
                    acc.join(of_member(mem, mem, true, seen))
                }),
                Err(_) => floor,
            }
        } else {
            of_member(&self_t, &self_t, false, seen)
        }
    })
}

/// The facts of the functions `d`, a body of method `m`, takes out of
/// parameters `m` does not type as functions: no call of `m` judges them.
fn held_facts(d: &LambdaDef, m: &TraitMethodDef, env: &Env) -> LambdaFacts {
    let is_cb = |a: &FnArgType| is_callback_formal(&m.typ, &a.typ, env);
    let held = match d.is_collection() {
        true => !m.typ.args.iter().any(is_cb),
        false => {
            let own = &d.param_calls.lock().own;
            own.iter().any(|i| !m.typ.args.get(*i as usize).is_some_and(is_cb))
        }
    };
    match held {
        true => LambdaFacts::ASYNC,
        false => LambdaFacts::PURE,
    }
}

/// The facts of `d` apart from its [`OpenUses`].
fn own_facts(d: &LambdaDef, ctx: &CompileCtx) -> LambdaFacts {
    let open = ctx.open_uses.lock().get(&d.id).and_then(|u| u.facts);
    open.unwrap_or_else(|| def_facts(d))
}

/// Whether `d`, handed on, calls a function its caller would hand it.
fn calls_handed(d: &LambdaDef) -> bool {
    d.is_collection() || !d.param_calls.lock().own.is_empty()
}

/// Whether every subtype of `t` compares no reference under `==`.
fn type_excludes_refs(
    t: &Type,
    env: &Env,
    active_refs: &mut SmallVec<[Type; 4]>,
    seen_vars: &mut SmallVec<[usize; 4]>,
    seen_abs: &mut SmallVec<[Type; 4]>,
) -> bool {
    crate::stack::ensure_sufficient(|| match t {
        Type::Settled(s) => {
            type_excludes_refs(&s.typ, env, active_refs, seen_vars, seen_abs)
        }
        Type::Bottom | Type::Fn(_) => true,
        Type::Any | Type::ByRef(..) => false,
        Type::Primitive(p) => {
            !p.intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract)
        }
        Type::Bound(b) => matches!(
            b,
            Bound::Ordered
                | Bound::Data
                | Bound::Concrete
                | Bound::PackData
                | Bound::JsonData
                | Bound::TomlData
        ),
        Type::TVar(tv) => tv.binding().is_some_and(|b| {
            type_excludes_refs(&b, env, active_refs, seen_vars, seen_abs)
        }),
        Type::App(c, a) => Type::app_filled(c, a).is_some_and(|f| {
            type_excludes_refs(&f, env, active_refs, seen_vars, seen_abs)
        }),
        Type::Rigid(r) => {
            let addr = r.slot_addr();
            if seen_vars.contains(&addr) {
                return false;
            }
            seen_vars.push(addr);
            let ok = r
                .bounds()
                .iter()
                .any(|b| type_excludes_refs(b, env, active_refs, seen_vars, seen_abs));
            seen_vars.pop();
            ok
        }
        Type::Scheme(sr) => {
            let addr = sr.slot_addr();
            if seen_vars.contains(&addr) {
                return false;
            }
            seen_vars.push(addr);
            let ok = sr
                .bounds()
                .iter()
                .any(|b| type_excludes_refs(b, env, active_refs, seen_vars, seen_abs));
            seen_vars.pop();
            ok
        }
        Type::Ref(tr) => {
            if let Some(tid) = env.trait_of_ref(tr) {
                return env.trait_extends(tid, CoreTrait::Ord.id());
            }
            if active_refs.contains(t) {
                return true;
            }
            let Ok(body) = t.lookup_ref(env) else {
                return false;
            };
            if body == *t {
                return false;
            }
            active_refs.push(t.clone());
            let ok = type_excludes_refs(&body, env, active_refs, seen_vars, seen_abs);
            active_refs.pop();
            ok
        }
        Type::Abstract { id, params } => {
            if env.implements_type(CoreTrait::Eq, *id, params) {
                return true;
            }
            let Some(made) = env.abstract_reps.get(id) else {
                return true;
            };
            if seen_abs.contains(t) {
                return true;
            }
            let rep = made.instantiate_with(params);
            seen_abs.push(t.clone());
            let ok = type_excludes_refs(&rep, env, active_refs, seen_vars, seen_abs);
            seen_abs.pop();
            ok
        }
        Type::Array(e) | Type::List(e) | Type::Error(e) => {
            type_excludes_refs(e, env, active_refs, seen_vars, seen_abs)
        }
        Type::Map(m) => {
            type_excludes_refs(&m.key, env, active_refs, seen_vars, seen_abs)
                && type_excludes_refs(&m.value, env, active_refs, seen_vars, seen_abs)
        }
        Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => ts
            .iter()
            .all(|c| type_excludes_refs(c, env, active_refs, seen_vars, seen_abs)),
        Type::Struct(fs) => fs.iter().all(|(_, c, _)| {
            type_excludes_refs(c, env, active_refs, seen_vars, seen_abs)
        }),
        Type::Hole | Type::Param(_) | Type::Local(_) => false,
    })
}

/// Whether comparing values of `t` may meet a reference, including through a
/// declared or scheme variable whose bounds do not exclude references (such as
/// `Discernible`).
fn compares_refs_open(t: &Type, env: &Env) -> bool {
    if t.compares_refs(env) {
        return true;
    }
    if !t.has_rigid() && !t.has_scheme() {
        return false;
    }
    let mut seen = PinnedNodeSet::new();
    let mut seen_refs: LPooled<AHashSet<Type>> = LPooled::take();
    let mut seen_abs: LPooled<AHashSet<Type>> = LPooled::take();
    let mut stack: LPooled<Vec<Type>> = LPooled::take();
    stack.push(t.clone());
    while let Some(cur) = stack.pop() {
        match &cur {
            Type::ByRef(..) => return true,
            Type::Fn(_) => (),
            Type::Settled(s) => stack.push(s.typ.clone()),
            Type::TVar(tv) => {
                if seen.insert_id(tv.cell_addr())
                    && let Some(b) = tv.binding()
                {
                    stack.push(b);
                }
            }
            Type::App(c, a) => {
                if let Some(filled) = Type::app_filled(c, a) {
                    stack.push(filled);
                }
            }
            Type::Ref(tr) if env.trait_of_ref(tr).is_none() => {
                if seen_refs.insert(cur.clone())
                    && let Ok(body) = cur.lookup_ref(env)
                    && body != cur
                {
                    stack.push(body);
                }
            }
            Type::Abstract { id, params } => {
                if !env.implements_type(CoreTrait::Eq, *id, params)
                    && seen_abs.insert(cur.clone())
                    && let Some(made) = env.abstract_reps.get(id)
                {
                    stack.push(made.instantiate_with(params));
                }
            }
            Type::Rigid(_) | Type::Scheme(_) => {
                let mut active_refs = SmallVec::new();
                let mut seen_vars = SmallVec::new();
                let mut abs = SmallVec::new();
                if !type_excludes_refs(
                    &cur,
                    env,
                    &mut active_refs,
                    &mut seen_vars,
                    &mut abs,
                ) {
                    return true;
                }
            }
            other => {
                if seen.visit_part(other) {
                    other.for_each_child(&mut |c| stack.push(c.clone()));
                }
            }
        }
    }
    false
}

/// Whether `d` calls a function destructured out of a wrapper parameter whose
/// type is not a bare function (`!may_be_function`).
fn calls_wrapped_param(d: &LambdaDef, env: &Env) -> bool {
    let own = d.param_calls.lock();
    if own.own.is_empty() {
        return false;
    }
    let args = &d.sig().args;
    own.own
        .iter()
        .any(|&i| args.get(i as usize).is_some_and(|a| !may_be_function(&a.typ, env)))
}

/// The facts of what `d` does at types its check left open, used as `at`.
fn open_facts(
    d: &LambdaDef,
    at: &Used,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
    seen: &mut Reached,
) -> LambdaFacts {
    crate::stack::ensure_sufficient(|| {
        let uses = match ctx.open_uses.lock().get(&d.id) {
            Some(u) => u.clone(),
            None => return LambdaFacts::PURE,
        };
        let key = UsedKey::of(at);
        match seen.enter_open(d.id, key) {
            Visit::Visited => return LambdaFacts::PURE,
            Visit::Limit => return LambdaFacts::ASYNC,
            Visit::Enter => (),
        }
        let facts = at.of(&uses).fold(LambdaFacts::PURE, |acc, (does, typ)| {
            acc.join(match does {
                OpenUse::Does(facts) => facts,
                OpenUse::Reads(id) if ctx.var_written(id) => LambdaFacts::READS_WRITTEN,
                OpenUse::Reads(_) | OpenUse::Omits(..) => LambdaFacts::PURE,
                OpenUse::Calls(id) | OpenUse::Hands(id) if ctx.var_written(id) => {
                    LambdaFacts::ASYNC
                }
                OpenUse::Calls(id) | OpenUse::Hands(id) => match bound_def(id, ctx) {
                    None => match ctx.builtin_binding(id) {
                        Some(b) => ctx.builtin_effect(b.name.as_str()).facts(),
                        None => LambdaFacts::ASYNC,
                    },
                    Some(d) => {
                        let hands = matches!(does, OpenUse::Hands(_));
                        let calls_own = (hands && calls_handed(d))
                            || (!hands && calls_wrapped_param(d, &ctx.env));
                        own_facts(d, ctx)
                            .join(captured_param_facts(d, ctx, unresolved))
                            .join(open_facts(
                                d,
                                &Used::at(d, &typ, &ctx.env),
                                ctx,
                                unresolved,
                                seen,
                            ))
                            .join(if calls_own {
                                LambdaFacts::ASYNC
                            } else {
                                LambdaFacts::PURE
                            })
                    }
                },
                OpenUse::Method(tm) => method_facts(tm, &typ, ctx, unresolved, seen),
                OpenUse::Compared if compares_refs_open(&typ, &ctx.env) => {
                    LambdaFacts::READS_WRITTEN
                }
                OpenUse::Compared => LambdaFacts::PURE,
            })
        });
        seen.leave_open();
        facts
    })
}

/// A definition's facts, its trait calls judged as its check left them.
pub(crate) fn settled_facts(d: &LambdaDef, ctx: &CompileCtx) -> LambdaFacts {
    let seen = &mut Reached::default();
    own_facts(d, ctx).join(open_facts(d, &Used::default(), ctx, &Unresolved::ASYNC, seen))
}

/// [`settled_facts`] of `d` as a body of method `m`.
pub(crate) fn method_def_facts(
    d: &LambdaDef,
    m: &TraitMethodDef,
    ctx: &CompileCtx,
) -> LambdaFacts {
    settled_facts(d, ctx).join(held_facts(d, m, &ctx.env))
}

/// The bindings read by the defaults that calls within `d`, used as `at`, take.
fn default_reads(
    d: &LambdaDef,
    at: &Used,
    ctx: &CompileCtx,
    seen: &mut IntMap<LambdaId, SmallVec<[UsedKey; 1]>>,
    out: &mut Vec<BindId>,
) {
    crate::stack::ensure_sufficient(|| {
        let key = UsedKey::of(at);
        let entry = seen.entry(d.id).or_default();
        if entry.iter().any(|k| k.same(&key)) {
            return;
        }
        entry.push(key);
        let Some(open) = ctx.open_uses.lock().get(&d.id).cloned() else { return };
        for (does, typ) in at.of(&open) {
            match does {
                OpenUse::Reads(id) => out.push(id),
                OpenUse::Calls(id) | OpenUse::Hands(id) => {
                    if let Some(d) = bound_def(id, ctx) {
                        default_reads(d, &Used::at(d, &typ, &ctx.env), ctx, seen, out)
                    }
                }
                OpenUse::Method(_)
                | OpenUse::Compared
                | OpenUse::Does(_)
                | OpenUse::Omits(..) => (),
            }
        }
    })
}

/// Collect the concrete impl method [`BindId`]s that a trait call `tm` at
/// `call_or_recv` dispatches to.
fn resolved_method_binds(
    tm: TraitMethodRef,
    call_or_recv: &Type,
    ctx: &CompileCtx,
    out: &mut Vec<BindId>,
) {
    let Some(def) = ctx.env.trait_def(tm.trait_id) else { return };
    let Some(m) = def.methods.get(tm.index) else { return };
    let self_pos = m
        .self_index
        .map(|idx| m.typ.args[..idx].iter().filter(|a| a.is_positional()).count());
    let resolved = call_or_recv.resolve_tvars();
    let Some((recv, _)) = method_call_parts(&resolved, self_pos) else { return };
    if recv.first_open(&|_| true).is_some() || matches!(recv, Type::Any | Type::Bottom) {
        return;
    }
    let mut push_member = |member: &Type| {
        if let Ok(Some(im)) = ctx.env.find_impl(def.id, member)
            && let Some(bind) = im.methods.get(m.name.as_str()).copied().or(m.default)
        {
            out.push(bind);
        }
    };
    if def.hole {
        if let Ok(Some((ctor, _))) =
            crate::node::traits::receiver_constructor(&ctx.env, &recv)
        {
            push_member(&ctor);
        }
        return;
    }
    let mut self_t = recv;
    while let Type::Ref(tr) = &self_t
        && ctx.env.trait_of_ref(tr).is_none()
    {
        match self_t.lookup_ref(&ctx.env) {
            Ok(next) => self_t = next,
            Err(_) => return,
        }
    }
    if Type::trait_dispatches_by_member(&ctx.env, def.id, &self_t).unwrap_or(false) {
        if let Ok(members) = Type::dispatch_members_of(&ctx.env, def.id, &self_t) {
            for mem in members.iter() {
                push_member(mem);
            }
        }
    } else {
        push_member(&self_t);
    }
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

    // XCR claude for claude: [bug/medium] A `Display` method whose helper reads `let k =
    // d(1)` is refused as impure where `d`'s omitted default calls a sibling module's
    // pure function: it printed `W5` on ee2c0d2c3, and every call in it can be traced.
    // (rev1228g-58) judges the initializer under `Unresolved::ASYNC`, and (rev1229-16)
    // leaves the sibling's default unresolved. The same reading refuses `let b =
    // cfg.f(1)` captured by a helper, which follows the rule that what cannot be traced
    // is async and closes a split with the build, but the message names neither `b` nor
    // its initializer. Say which binding it is. probe:
    // design/review-2026-12-26/repro/rev1229-15-sibling-default-captured-refused/main.gx,
    // rev1229-15-captured-untraced-init-refused.gx (rev1229-15)
    // 2026-12-29 gemini: Fixed callback_facts::omitted to inspect open_uses for
    // non-builtin defaults when deferring open uses and return PURE otherwise instead of
    // poisoning with Unresolved::ASYNC, and returned the offending binding name/location
    // and initializer expression from Initializers::captures_varying into
    // Requirement::check. Pinned by lang::traits::rev1229_15_*.
    /// If `d`, or a function it names, reads a binding whose value the check
    /// proves can change (a written one, a dynamic module's export, or one
    /// initialized from such a binding or by what is not pure), return a
    /// concise description naming the offending binding and initializer.
    pub(crate) fn captures_varying(
        &self,
        d: &LambdaDef,
        ctx: &CompileCtx,
    ) -> Option<CompactString> {
        let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
        let mut stack: LPooled<Vec<BindId>> = LPooled::take();
        let mut default_seen: LPooled<IntMap<LambdaId, SmallVec<[UsedKey; 1]>>> =
            LPooled::take();
        let bind_desc = |id: BindId| -> CompactString {
            match ctx.env.by_id.get(&id) {
                Some(b) => format_compact!("`{}` (declared at {})", b.name, b.pos),
                None => CompactString::from("a binding"),
            }
        };
        let read_by = |d: &LambdaDef,
                       default_seen: &mut IntMap<LambdaId, SmallVec<[UsedKey; 1]>>,
                       stack: &mut Vec<BindId>| {
            let open = ctx.open_uses.lock().get(&d.id).cloned().unwrap_or_default();
            let of_default = |id: BindId| {
                let reads =
                    |u: &OpenUseAt| u.default.is_some() && u.does == OpenUse::Reads(id);
                open.uses.iter().any(reads)
            };
            d.captured_ids(&mut |id| {
                if !of_default(id) {
                    stack.push(id)
                }
            });
            for (does, typ) in Used::default().of(&open) {
                if let OpenUse::Method(tm) = does {
                    resolved_method_binds(tm, &typ, ctx, stack);
                }
            }
            default_reads(d, &Used::default(), ctx, default_seen, stack);
        };
        read_by(d, &mut default_seen, &mut stack);
        while let Some(id) = stack.pop() {
            if !seen.insert(id) {
                continue;
            }
            if ctx.var_written(id) {
                return Some(format_compact!("reads mutable binding {}", bind_desc(id)));
            }
            for alias in ctx.static_callees.variable(id) {
                if alias != id && !seen.contains(&alias) {
                    stack.push(alias);
                }
            }
            if let Some(d) = bound_def(id, ctx) {
                read_by(d, &mut default_seen, &mut stack);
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
                        NodeView::Catch(c) => {
                            exports.insert(c.bind_id);
                        }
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
                return Some(format_compact!(
                    "reads dynamic module export {}",
                    bind_desc(id)
                ));
            }
            let Some(init) = inits.get(&id) else {
                let varies = {
                    let br = ctx.bind_reads.lock();
                    var_varies(id, &br, ctx)
                };
                if varies {
                    return Some(format_compact!(
                        "reads varying binding {}",
                        bind_desc(id)
                    ));
                }
                continue;
            };
            let mut known = LambdaFacts::PURE;
            fusion::for_each_node(init, &mut |n| {
                if let NodeView::CallSite(cs) = n.view()
                    && let NodeView::Ref(r) = cs.fnode().view()
                    && let Some(&tm) = ctx.env.trait_methods.get(&r.id)
                {
                    resolved_method_binds(tm, &called_type(cs), ctx, &mut stack);
                }
                known = known.join(node_facts(n, ctx, OwnTargets::All, None, &mut |cs| {
                    callee_facts(cs, None, ctx, &Unresolved::ASYNC, &mut |_| ())
                }))
            });
            if !known.is_pure_function() {
                return Some(format_compact!(
                    "reads binding {}, whose initializer `{}` is not known to be pure",
                    bind_desc(id),
                    init.spec()
                ));
            }
            let mut refs = Refs::without_callees();
            init.refs(&mut refs);
            refs.with_external_refs(|id| stack.push(id));
        }
        None
    }
}

/// The facts of a definition where it is used: its own, those of the function
/// parameters around it that its body calls, and those of its trait calls.
fn used_def_facts(
    d: &LambdaDef,
    at: impl FnOnce() -> Used,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let captured = captured_param_facts(d, ctx, unresolved);
    if unresolved.proven_only {
        return def_known_facts(d).join(captured);
    }
    let facts = own_facts(d, ctx).join(captured);
    if unresolved.defers_open {
        return facts;
    }
    facts.join(open_facts(d, &at(), ctx, unresolved, &mut Reached::default()))
}

/// The facts of `d` handed on at type `at` to be called.
fn callback_def_facts(
    d: &LambdaDef,
    at: &Type,
    ctx: &CompileCtx,
    unresolved: &Unresolved,
) -> LambdaFacts {
    let facts = used_def_facts(d, || Used::at(d, at, &ctx.env), ctx, unresolved);
    match calls_handed(d) && !unresolved.proven_only {
        true => facts.join(LambdaFacts::ASYNC),
        false => facts,
    }
}

/// The facts of `n` handed on to be called, by the definition it is, else
/// `unresolved`'s.
fn handed_facts(n: &Node, ctx: &CompileCtx, unresolved: &Unresolved) -> LambdaFacts {
    match n.view() {
        NodeView::Ref(r) if (unresolved.params)(r.id) => LambdaFacts::PURE,
        _ => handed_def(n, ctx).map_or(unresolved.facts, |d| {
            callback_def_facts(d, n.typ(), ctx, unresolved)
        }),
    }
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
    // a default's own trait calls are among its definition's
    let omitted = |key: &ArgKey| -> LambdaFacts {
        let ArgKey::Named(name) = key else { return LambdaFacts::PURE };
        let Some(d) = callee_def(cs, ctx) else { return LambdaFacts::PURE };
        if !d.is_builtin() && !d.is_collection() {
            if !unresolved.defers_open {
                return LambdaFacts::PURE;
            }
            let Some(pos) = d
                .sig()
                .args
                .iter()
                .position(|a| a.label() == Some(name))
                .map(|i| i as u32)
            else {
                return LambdaFacts::PURE;
            };
            let Some(open) = ctx.open_uses.lock().get(&d.id).cloned() else {
                return LambdaFacts::PURE;
            };
            return open.uses.iter().fold(LambdaFacts::PURE, |acc, u| match u.does {
                OpenUse::Does(f) if u.default == Some(pos) => acc.join(f),
                _ => acc,
            });
        }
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
            return callback_def_facts(def, &bind.typ, ctx, unresolved);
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
            (_, Some(n)) => acc.join(handed_facts(n, ctx, unresolved)),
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
            used_def_facts(d, || Used::called(d, cs, &ctx.env), ctx, unresolved)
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
            let has_recv = trait_call_receiver_type(cs, tm, &ctx.env).is_some();
            if unresolved.defers_open {
                return match has_recv {
                    true => LambdaFacts::PURE,
                    false => trait_method_floor(&ctx.env, tm),
                };
            }
            return match has_recv {
                true => method_facts(
                    tm,
                    &called_type(cs),
                    ctx,
                    unresolved,
                    &mut Reached::default(),
                ),
                false => trait_method_floor(&ctx.env, tm),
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
