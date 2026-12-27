//! Compile-time analysis, run after `typecheck1` in both fusion modes,
//! over the reachable call graph: effect inference (a greatest fixpoint
//! from `Sync` down to `Async`), recursion/tail marking (SCCs,
//! `GXLambda::tail_loop`, `RecursionKind`), the definition assertions,
//! and the dependency summaries that plan seq steps and block runs. Also
//! the `#[parallel]` check and the arm-sleep rule. Both engines read the
//! facts; the structural tail-loop predicate is
//! `fusion::lowering::tail_loop_blocker`.

mod call_graph;
mod effects;
mod fork;
mod region;
mod seq_plan;
mod tail_loops;

pub(crate) use effects::{arm_sleeps_on_deselect, def_body_facts};
pub(crate) use fork::{check_parallel, independent, plan_block, two_work};
pub(crate) use region::{RegionFacts, Sites, region_facts};
pub use tail_loops::{TailLoops, check_tail_loops};
pub(crate) use tail_loops::{
    assertion_failure, check_bound_tail_loops, check_bound_tail_loops_in,
};

use crate::{
    ApplyView, BindId, CompileCtx, LambdaId, Node, NodeView, Update,
    effects::RecursionKind,
    env::Env,
    expr::{ExprKind, ModPath, ModuleKind},
    fusion,
    node::{
        callsite::{ArgKey, CallSite, lambda_literal},
        lambda::{GXLambda, LambdaDef},
        module::Module,
        op::compared_refs,
    },
    profile::{self, Phase},
    tracked::{SameValue, TrackedMap},
    typ::{Bound, FnType, Type, TypeDefId},
};
use ahash::AHashSet;
use anyhow::Result;
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use call_graph::collect_static_graph;
use compact_str::format_compact;
use effects::infer_effects;
use fork::plan_forks;
use netidx_core::{
    pack::{Pack, PackError, decode_varint, encode_varint, varint_len},
    path::Path,
};
use nohash::IntSet;
use poolshark::local::LPooled;
use seq_plan::{mark_impure_binds, plan_machines, record_bind_reads};
use smallvec::SmallVec;
use tail_loops::{check_def_assertions, mark_recursion};

/// Direct reads, lambda captures, and initializer purity of a binding
/// (including its static callees), kept on [`CompileCtx`] for transitive read
/// closure in `seq`/`seqq` planning and `#[pure]` verification.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct BindReads {
    all: bool,
    refs: bool,
    impure: bool,
    dyn_export: bool,
    untraced: bool,
    ids: Box<[BindId]>,
    captures: Box<[BindId]>,
}

impl SameValue for BindReads {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

fn merge_id_slices(a: &[BindId], b: &[BindId]) -> Box<[BindId]> {
    let mut merged: LPooled<Vec<BindId>> = LPooled::take();
    merged.extend_from_slice(a);
    merged.extend_from_slice(b);
    merged.sort_unstable();
    merged.dedup();
    merged.drain(..).collect()
}

impl BindReads {
    pub(crate) fn union(&self, other: &Self) -> Self {
        Self {
            all: self.all || other.all,
            refs: self.refs || other.refs,
            impure: self.impure || other.impure,
            dyn_export: self.dyn_export || other.dyn_export,
            untraced: self.untraced || other.untraced,
            ids: merge_id_slices(&self.ids, &other.ids),
            captures: merge_id_slices(&self.captures, &other.captures),
        }
    }
}

impl Pack for BindReads {
    fn encoded_len(&self) -> usize {
        1 + varint_len(self.ids.len() as u64)
            + self.ids.iter().map(|id| id.encoded_len()).sum::<usize>()
            + varint_len(self.captures.len() as u64)
            + self.captures.iter().map(|id| id.encoded_len()).sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let bits = self.all as u8
            | (self.refs as u8) << 1
            | (self.impure as u8) << 2
            | (self.dyn_export as u8) << 3
            | (self.untraced as u8) << 4;
        buf.put_u8(bits);
        encode_varint(self.ids.len() as u64, buf);
        for id in self.ids.iter() {
            id.encode(buf)?;
        }
        encode_varint(self.captures.len() as u64, buf);
        for id in self.captures.iter() {
            id.encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let bits = u8::decode(buf)?;
        if bits > 31 {
            return Err(PackError::InvalidFormat);
        }
        let n = decode_varint(buf)? as usize;
        let mut ids = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            ids.push(BindId::decode(buf)?);
        }
        let nc = decode_varint(buf)? as usize;
        let mut captures = Vec::with_capacity(crate::image::prealloc(nc));
        for _ in 0..nc {
            captures.push(BindId::decode(buf)?);
        }
        Ok(Self {
            all: bits & 1 != 0,
            refs: bits & 2 != 0,
            impure: bits & 4 != 0,
            dyn_export: bits & 8 != 0,
            untraced: bits & 16 != 0,
            ids: ids.into_boxed_slice(),
            captures: captures.into_boxed_slice(),
        })
    }
}

/// Run the analysis over the whole compiled program. Results land via
/// interior mutability on the nodes reached.
pub fn analyze(root: &Node, ctx: &CompileCtx) -> Result<TailLoops> {
    let _profile = profile::phase(Phase::Analysis);
    let graph = collect_static_graph(root, None);
    let bind_purity = record_bind_reads(&graph, None, ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&bind_purity, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    for f in graph.parallels.iter() {
        check_parallel(&f.spec, &f.n, ctx)?
    }
    // An assertion whose definition is not yet reached stays pending
    // for a later compile or a runtime bind.
    let mut due = TailLoops::default();
    check_def_assertions(&graph, &facts, ctx, &mut due, false)?;
    Ok(due)
}

/// [`analyze`] for a callee bound at runtime (`CallSite::bind`), whose
/// body compiled after the program-wide pass, seeded with the outer
/// `(callee, self_bind)` pair. A definition assertion first reached
/// here is checked here; the program already runs, so a failure is
/// reported as an unhandled error is. The passed `#[tail_recursive]`s
/// are for [`check_bound_tail_loops`].
pub(crate) fn analyze_bound_callee(
    g: &GXLambda,
    self_bind: Option<BindId>,
    ctx: &CompileCtx,
) -> TailLoops {
    analyze_bound(g, self_bind, None, ctx)
}

/// [`analyze_bound_callee`] for a runtime-bound call at `site`, giving `g`'s
/// formals the reads of `site`'s arguments (or prototype arguments for a
/// collection slot).
pub(crate) fn analyze_bound_call(
    g: &GXLambda,
    self_bind: Option<BindId>,
    site: &CallSite,
    ctx: &CompileCtx,
) -> TailLoops {
    analyze_bound(g, self_bind, Some(site), ctx)
}

fn analyze_bound(
    g: &GXLambda,
    self_bind: Option<BindId>,
    site: Option<&CallSite>,
    ctx: &CompileCtx,
) -> TailLoops {
    let _profile = profile::phase(Phase::Analysis);
    let mut graph = collect_static_graph(g.body(), Some(g));
    if let Some(sb) = self_bind
        && !ctx.var_written(sb)
    {
        graph.add_self_bind(sb, g.instance_id());
    }
    let bind_purity = record_bind_reads(&graph, site.map(|s| (g, s)), ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&bind_purity, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    mark_recursion(&graph, &facts, ctx);
    plan_machines(&graph, ctx);
    plan_forks(&graph, ctx);
    let parallels =
        graph.parallels.iter().try_for_each(|f| check_parallel(&f.spec, &f.n, ctx));
    let mut due = TailLoops::default();
    if let Err(e) =
        parallels.and_then(|()| check_def_assertions(&graph, &facts, ctx, &mut due, true))
    {
        crate::node::error::report_failure!(&format_compact!("{e:#}"));
    }
    due
}

/// The heads of the refusals only a build makes: a definition
/// assertion (`assertion_failure`), `#[parallel]` (`check_parallel`) or
/// `#[native]`, which `--check` (`CFlag::CheckOnly`) leaves unverified.
const BUILD_ONLY_REFUSALS: [&str; 6] = [
    "#[parallel] has nothing to run in parallel",
    "#[sync]:",
    "#[async]:",
    "#[pure]:",
    "#[tail_recursive]:",
    "#[native] expression did not fully fuse",
];

/// Whether `msg`, a compile error's text with its context chain, holds a
/// refusal only a build makes.
pub fn build_only_refusal(msg: &str) -> bool {
    BUILD_ONLY_REFUSALS.iter().any(|h| msg.contains(h))
}

// CR claude for claude: [perf/low] `walk_body` asks this about each outer variable a
// newly bound instance reads, and it follows `bind_reads` to the end each time, keeping
// nothing. In a recursion bound at run time (a `fresh` block, a closure in a `let mut`)
// an enclosing variable leads to a formal, then to the caller's argument, and on
// through every activation to the root call, so building the recursion is quadratic in
// its depth: `fresh k { count(k) + f(k - 1) }` takes 4.4 s at depth 4000 and 16.6 s at
// 8000 in a debug build, against 0.5 s and 0.8 s with `on k`. Keeping whether a binding
// varies with its `BindReads` would stop the walk at the first dependency that has the
// answer, but a kept `no` is right only until a binding anywhere behind it is written,
// marked impure (`mark_impure_binds`) or given more reads, so that change has to reach
// every entry that depends on it, not only its own. probe:
// design/review-2026-12-26/repro/x-recursion-var-varies-chain.py (x-recursion-04)
fn var_varies(
    id: BindId,
    bind_reads: &TrackedMap<BindId, BindReads>,
    ctx: &CompileCtx,
) -> bool {
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = LPooled::take();
    stack.push(id);
    while let Some(cur) = stack.pop() {
        if !seen.insert(cur) {
            continue;
        }
        if ctx.var_written(cur) {
            return true;
        }
        for alias in ctx.static_callees.variable(cur) {
            if alias != cur && !seen.contains(&alias) {
                stack.push(alias);
            }
        }
        let Some(deps) = bind_reads.get(&cur) else {
            continue;
        };
        if deps.refs || deps.impure {
            return true;
        }
        for &dep in deps.ids.iter() {
            if !seen.contains(&dep) {
                stack.push(dep);
            }
        }
    }
    false
}

/// Each call a body makes, nested lambda bodies excluded.
pub(crate) fn for_each_call(g: &GXLambda, f: &mut dyn FnMut(&CallSite)) {
    fusion::for_each_node(g.body(), &mut |n| {
        if let NodeView::CallSite(cs) = n.view() {
            f(cs);
        }
    });
}

/// A dynamic module runs code its source delivers at run time, whose
/// effects nothing here can see.
pub(crate) fn is_dynamic_module(m: &Module) -> bool {
    matches!(&m.spec().kind, ExprKind::Module { value, .. }
        if matches!(&**value, ModuleKind::Dynamic { .. }))
}

/// The definition `cs` calls, where the check resolved it and nothing
/// writes the binding.
pub(crate) fn callee_def<'a>(
    cs: &CallSite,
    ctx: &'a CompileCtx,
) -> Option<&'a LambdaDef> {
    let lid = cs
        .static_target()
        .map(|t| t.definition)
        .or_else(|| match cs.resolved_apply() {
            Some(ApplyView::Lambda(g)) => Some(g.id()),
            _ => None,
        })
        .or_else(|| {
            let NodeView::Ref(r) = cs.fnode().view() else { return None };
            if ctx.var_written(r.id) {
                return None;
            }
            let v = ctx.bind_to_lambda.get(&r.id)?;
            v.downcast_ref::<LambdaDef>().map(|d| d.id)
        })?;
    lambda_def(ctx, lid)
}

/// Whether `cs` calls a builtin, which calls back the functions it is
/// handed at run time, where no analysis sees them.
fn calls_builtin(cs: &CallSite, ctx: &CompileCtx) -> bool {
    match callee_def(cs, ctx) {
        Some(d) => d.is_builtin(),
        None => match cs.fnode().view() {
            NodeView::Ref(r) => {
                !ctx.var_written(r.id) && ctx.builtin_bindings.contains_key(&r.id)
            }
            _ => false,
        },
    }
}

/// Whether a formal parameter type `t` in `ft` can carry a reference,
/// function, `Any`, or a bounded type variable that a builtin may reach
/// through.
fn formal_reaches(ft: &FnType, t: &Type, env: &Env) -> bool {
    if t.reaches_out(env) {
        return true;
    }
    let bounds = ft.constraint_view();
    if bounds.is_empty() {
        return false;
    }
    let mut names: LPooled<AHashSet<ArcStr>> = LPooled::take();
    fn collect_var_names(t: &Type, out: &mut AHashSet<ArcStr>) {
        match t {
            Type::TVar(tv) => {
                out.insert(tv.name.clone());
            }
            Type::Scheme(sr) => {
                out.insert(sr.name().clone());
            }
            t => t.for_each_child(&mut |c| collect_var_names(c, out)),
        }
    }
    collect_var_names(t, &mut names);
    bounds.iter().any(|(v, _)| match v {
        Type::TVar(tv) => names.contains(&tv.name),
        Type::Scheme(sr) => names.contains(sr.name()),
        _ => false,
    })
}

fn is_local_name(name: &ModPath, locals: &[ArcStr]) -> bool {
    let mut parts = Path::parts(&name.0);
    matches!(
        (parts.next(), parts.next()),
        (Some(s), None) if locals.iter().any(|l| l.as_str() == s)
    )
}

/// The facts of the functions a builtin, collection, or higher-order call is
/// handed: each argument of function type, by the definition it is, else
/// `unresolved`'s.
fn formal_type_of_key<'a>(ft: &'a FnType, key: &ArgKey) -> Option<&'a Type> {
    match key {
        ArgKey::Named(name) => {
            ft.args.iter().find(|a| a.label() == Some(name)).map(|a| &a.typ)
        }
        ArgKey::Positional(pos) => ft
            .args
            .iter()
            .filter(|a| a.is_positional())
            .nth(*pos)
            .map(|a| &a.typ)
            .or(ft.vargs.as_ref()),
    }
}

fn rules_out_function(t: &Type, env: &Env, seen: &mut AHashSet<TypeDefId>) -> bool {
    t.with_deref(|inner| match inner {
        Some(
            Type::Primitive(_)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Variant(..)
            | Type::Abstract { .. }
            | Type::ByRef(..)
            | Type::Error(_)
            | Type::Bottom,
        ) => true,
        Some(Type::Bound(b)) => {
            matches!(
                b,
                Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
            )
        }
        Some(Type::Set(ms)) => {
            !ms.is_empty() && ms.iter().all(|m| rules_out_function(m, env, seen))
        }
        Some(r @ Type::Ref(_)) => match r.lookup_ref_probe(env) {
            Some((id, expanded)) => {
                if !seen.insert(id) {
                    return false;
                }
                let res = rules_out_function(&expanded, env, seen);
                seen.remove(&id);
                res
            }
            None => false,
        },
        _ => false,
    })
}

pub(crate) fn may_be_function(t: &Type, env: &Env) -> bool {
    fn var_may_be_function(
        lower: &[Type],
        above: &[Type],
        env: &Env,
        seen: &mut AHashSet<TypeDefId>,
        cells: &mut crate::typ::PinnedNodeSet,
    ) -> bool {
        if above.iter().any(|u| rules_out_function(u, env, seen)) {
            return false;
        }
        if lower.is_empty() {
            true
        } else {
            lower.iter().any(|l| walk(l, env, seen, cells))
        }
    }
    fn walk(
        t: &Type,
        env: &Env,
        seen: &mut AHashSet<TypeDefId>,
        cells: &mut crate::typ::PinnedNodeSet,
    ) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !cells.insert_id(tv.cell_addr()) {
                    return false;
                }
                match tv.binding() {
                    Some(b) => walk(&b, env, seen, cells),
                    None => {
                        let lower = tv.cell_lower();
                        let above = tv.cell_above();
                        var_may_be_function(&lower, &above, env, seen, cells)
                    }
                }
            }
            Type::Rigid(r) => {
                if !cells.insert_id(r.slot_addr()) {
                    return false;
                }
                var_may_be_function(&r.lower(), &r.bounds(), env, seen, cells)
            }
            Type::Scheme(sr) => {
                if !cells.insert_id(sr.slot_addr()) {
                    return false;
                }
                var_may_be_function(&sr.lower(), &sr.bounds(), env, seen, cells)
            }
            Type::Settled(s) => walk(&s.typ, env, seen, cells),
            Type::Fn(_) | Type::Any => true,
            Type::Bound(b) => matches!(b, Bound::Function),
            Type::Set(ms) => ms.iter().any(|m| walk(m, env, seen, cells)),
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.insert(id) {
                        return false;
                    }
                    let res = walk(&expanded, env, seen, cells);
                    seen.remove(&id);
                    res
                }
                None => false,
            },
            _ => false,
        })
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    let mut cells = crate::typ::PinnedNodeSet::new();
    walk(t, env, &mut seen, &mut cells)
}

fn is_callback_formal(ft: &FnType, formal: &Type, env: &Env) -> bool {
    fn walk(ft: &FnType, t: &Type, env: &Env, seen: &mut AHashSet<TypeDefId>) -> bool {
        match t {
            Type::Fn(_) => true,
            Type::Bound(b) => matches!(b, Bound::Function),
            Type::Settled(s) => walk(ft, &s.typ, env, seen),
            Type::App(c, a) => {
                Type::app_filled(c, a).is_some_and(|f| walk(ft, &f, env, seen))
            }
            Type::Set(ms) => ms.iter().any(|m| walk(ft, m, env, seen)),
            Type::TVar(tv) => t.with_deref(|inner| match inner {
                Some(inner) => walk(ft, inner, env, seen),
                None => ft.constraint_view().iter().any(|(c, bound)| {
                    let same = match c {
                        Type::TVar(c) => c.name == tv.name,
                        Type::Scheme(sr) => *sr.name() == tv.name,
                        _ => false,
                    };
                    same && walk(ft, bound, env, seen)
                }),
            }),
            Type::Scheme(sr) => {
                sr.bounds().iter().any(|bound| walk(ft, bound, env, seen))
            }
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.insert(id) {
                        return false;
                    }
                    let res = walk(ft, &expanded, env, seen);
                    seen.remove(&id);
                    res
                }
                None => false,
            },
            _ => false,
        }
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    walk(ft, formal, env, &mut seen)
}

fn builtin_compares_places(cs: &CallSite, name: &str, ctx: &CompileCtx) -> bool {
    let Some(start) = ctx.builtin_eq_arg(name) else { return false };
    cs.args.iter().any(|(k, a)| {
        matches!(k, ArgKey::Positional(i) if *i >= start)
            && a.node.as_ref().is_some_and(|n| n.typ().compares_refs(&ctx.env))
    })
}

/// The definition a function argument `n` is: a lambda literal, bare or
/// sampled (a seq step's inline callback), or an unwritten binding
/// resolved to one.
fn handed_def<'a>(n: &'a Node, ctx: &'a CompileCtx) -> Option<&'a LambdaDef> {
    if let Some(l) = lambda_literal(n) {
        return l.def_value().downcast_ref::<LambdaDef>();
    }
    let lid = match n.view() {
        NodeView::Ref(r) if !ctx.var_written(r.id) => ctx
            .bind_to_lambda
            .get(&r.id)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
            .map(|d| d.id)
            .or_else(|| ctx.fn_forward_resolutions.get(&r.id).copied()),
        _ => None,
    };
    lambda_def(ctx, lid?)
}

pub(crate) fn lambda_def<'a>(
    ctx: &'a CompileCtx,
    lid: LambdaId,
) -> Option<&'a LambdaDef> {
    ctx.lambda_defs.get(&lid).and_then(|v| v.downcast_ref::<LambdaDef>())
}

/// Whether an unbound call `cs` naming `bind` can reuse the summary or
/// effect facts of statically-resolved instances of `bind` (`self_binds`):
/// only when `bind` cannot be rebound, is not a collection, has no trait
/// constraints or omitted defaults at `cs`, and neither `cs`'s arguments
/// nor its return type can carry a function, reference, or abstract type
/// whose specialization could differ from another instance of `bind`.
fn can_use_self_bind(cs: &CallSite, bind: BindId, ctx: &CompileCtx) -> bool {
    if ctx.var_written(bind) {
        return false;
    }
    let Some(def) =
        ctx.bind_to_lambda.get(&bind).and_then(|v| v.downcast_ref::<LambdaDef>())
    else {
        return false;
    };
    let sig = def.sig();
    if def.is_collection()
        || !sig.quantifiers.is_empty()
        || !cs.omitted_labels(def).is_empty()
        || cs.typ().holds_abstract(&ctx.env)
        || sig.args.iter().any(|a| a.typ.reaches_out(&ctx.env))
    {
        return false;
    }
    let mut cells = crate::typ::PinnedNodeSet::new();
    let mut traits: SmallVec<[crate::typ::TraitId; 2]> = SmallVec::new();
    Type::Fn(sig.clone()).named_traits(&mut cells, &mut traits);
    if !traits.is_empty() {
        return false;
    }
    !cs.arg_nodes()
        .any(|a| a.typ().reaches_out(&ctx.env) || a.typ().holds_abstract(&ctx.env))
}

/// Whether `n` is an `==` or `!=` over references, which compares what
/// each names where it stands this cycle.
fn compares_places(n: &Node, env: &Env) -> bool {
    match n.view() {
        NodeView::Eq(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()),
        NodeView::Ne(o) => compared_refs(env, o.lhs.typ(), o.rhs.typ()),
        _ => false,
    }
}

fn calls_recursive(n: &Node, ctx: &CompileCtx) -> bool {
    let NodeView::CallSite(cs) = n.view() else { return false };
    callee_def(cs, ctx)
        .is_some_and(|d| *d.recursion.lock() != RecursionKind::NotRecursive)
}
