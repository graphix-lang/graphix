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

pub(crate) use effects::{
    Initializers, arm_sleeps_on_deselect, def_body_facts, method_def_facts, settled_facts,
};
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
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use seq_plan::{mark_impure_binds, plan_machines, record_bind_reads};
use smallvec::SmallVec;
use std::sync::atomic::{AtomicU64, Ordering};
use tail_loops::{check_def_assertions, mark_recursion};

const FORK_EPOCH_BIT: u64 = 1 << 63;
static BIND_READS_EPOCH: AtomicU64 = AtomicU64::new(1);
static MAX_ABSENT_BIND: AtomicU64 = AtomicU64::new(0);

pub(super) fn bump_varies_epoch() {
    BIND_READS_EPOCH.fetch_add(1, Ordering::AcqRel);
}

pub(super) fn max_absent_bind() -> u64 {
    MAX_ABSENT_BIND.load(Ordering::Acquire)
}

fn record_absent_bind(id: BindId) {
    MAX_ABSENT_BIND.fetch_max(id.inner(), Ordering::AcqRel);
}

fn root_varies_epoch(
    ctx: &CompileCtx,
    bind_reads: &TrackedMap<BindId, BindReads>,
) -> u64 {
    let e = BIND_READS_EPOCH
        .load(Ordering::Acquire)
        .wrapping_add(ctx.static_callees.generation())
        .wrapping_add(bind_reads.join_generation())
        & !FORK_EPOCH_BIT;
    if e == 0 { 1 } else { e }
}

fn fork_varies_stamp(fork_id: u64, root_epoch: u64) -> u64 {
    if fork_id == 0 {
        return 0;
    }
    let fid = fork_id & 0x7FFF_FFFF;
    if fid == 0 {
        return 0;
    }
    FORK_EPOCH_BIT | (fid << 32) | (root_epoch & 0xFFFF_FFFF)
}

fn varies_hit(deps: &BindReads, root_epoch: u64, fork_stamp: u64) -> Option<bool> {
    let e = deps.varies_epoch;
    if e != 0 && (e == root_epoch || (fork_stamp != 0 && e == fork_stamp)) {
        Some(deps.varies)
    } else {
        None
    }
}

/// Direct reads, lambda captures, and initializer purity of a binding
/// (including its static callees), kept on [`CompileCtx`] for transitive read
/// closure in `seq`/`seqq` planning and `#[pure]` verification.
#[derive(Debug, Clone, Default)]
pub(crate) struct BindReads {
    all: bool,
    refs: bool,
    impure: bool,
    dyn_export: bool,
    untraced: bool,
    calls_fn: bool,
    ids: Box<[BindId]>,
    captures: Box<[BindId]>,
    fn_captures: Box<[BindId]>,
    writes: Box<[BindId]>,
    varies_epoch: u64,
    varies: bool,
}

impl PartialEq for BindReads {
    fn eq(&self, other: &Self) -> bool {
        self.all == other.all
            && self.refs == other.refs
            && self.impure == other.impure
            && self.dyn_export == other.dyn_export
            && self.untraced == other.untraced
            && self.calls_fn == other.calls_fn
            && self.ids == other.ids
            && self.captures == other.captures
            && self.fn_captures == other.fn_captures
            && self.writes == other.writes
    }
}

impl Eq for BindReads {}

impl SameValue for BindReads {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

fn merge_id_slices(a: &[BindId], b: &[BindId]) -> Box<[BindId]> {
    if a.is_empty() && b.is_empty() {
        return Box::new([]);
    }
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
            calls_fn: self.calls_fn || other.calls_fn,
            ids: merge_id_slices(&self.ids, &other.ids),
            captures: merge_id_slices(&self.captures, &other.captures),
            fn_captures: merge_id_slices(&self.fn_captures, &other.fn_captures),
            writes: merge_id_slices(&self.writes, &other.writes),
            varies_epoch: 0,
            varies: false,
        }
    }

    pub(super) fn varies_fields_eq(&self, other: &Self) -> bool {
        self.refs == other.refs && self.impure == other.impure && self.ids == other.ids
    }
}

fn encode_bind_ids(s: &[BindId], buf: &mut impl BufMut) -> Result<(), PackError> {
    encode_varint(s.len() as u64, buf);
    for id in s.iter() {
        id.encode(buf)?;
    }
    Ok(())
}

fn decode_bind_ids(buf: &mut impl Buf) -> Result<Box<[BindId]>, PackError> {
    let n = decode_varint(buf)? as usize;
    let mut v = Vec::with_capacity(crate::image::prealloc(n));
    for _ in 0..n {
        v.push(BindId::decode(buf)?);
    }
    Ok(v.into_boxed_slice())
}

impl Pack for BindReads {
    fn encoded_len(&self) -> usize {
        let slice_len = |s: &[BindId]| {
            varint_len(s.len() as u64)
                + s.iter().map(|id| id.encoded_len()).sum::<usize>()
        };
        let opt_len = |s: &[BindId]| if s.is_empty() { 0 } else { slice_len(s) };
        1 + slice_len(&self.ids)
            + slice_len(&self.captures)
            + opt_len(&self.fn_captures)
            + opt_len(&self.writes)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let bits = self.all as u8
            | (self.refs as u8) << 1
            | (self.impure as u8) << 2
            | (self.dyn_export as u8) << 3
            | (self.untraced as u8) << 4
            | (self.calls_fn as u8) << 5
            | ((!self.fn_captures.is_empty()) as u8) << 6
            | ((!self.writes.is_empty()) as u8) << 7;
        buf.put_u8(bits);
        encode_bind_ids(&self.ids, buf)?;
        encode_bind_ids(&self.captures, buf)?;
        if !self.fn_captures.is_empty() {
            encode_bind_ids(&self.fn_captures, buf)?;
        }
        if !self.writes.is_empty() {
            encode_bind_ids(&self.writes, buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let bits = u8::decode(buf)?;
        let ids = decode_bind_ids(buf)?;
        let captures = decode_bind_ids(buf)?;
        let fn_captures =
            if bits & 64 != 0 { decode_bind_ids(buf)? } else { Box::new([]) };
        let writes = if bits & 128 != 0 { decode_bind_ids(buf)? } else { Box::new([]) };
        Ok(Self {
            all: bits & 1 != 0,
            refs: bits & 2 != 0,
            impure: bits & 4 != 0,
            dyn_export: bits & 8 != 0,
            untraced: bits & 16 != 0,
            calls_fn: bits & 32 != 0,
            ids,
            captures,
            fn_captures,
            writes,
            varies_epoch: 0,
            varies: false,
        })
    }
}

/// Run the analysis over the whole compiled program. Results land via
/// interior mutability on the nodes reached.
pub fn analyze(root: &Node, ctx: &CompileCtx) -> Result<TailLoops> {
    let _profile = profile::phase(Phase::Analysis);
    let graph = collect_static_graph(root, None);
    let mut recorded = record_bind_reads(&graph, None, ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&mut recorded, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    cache_bind_varies(&recorded.touched, ctx);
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

/// [`analyze`] for a callee bound at runtime (`CallSite::bind`) or resolved as
/// a deferred collection (`CallSite::resolve_deferred_collection`), seeded with
/// `(g, self_bind)` and giving `g`'s formals the reads of `site`'s arguments
/// (or prototype arguments for a collection slot). A definition assertion first
/// reached here is checked here; the program already runs, so a failure is
/// reported as an unhandled error is. The passed `#[tail_recursive]`s are for
/// [`check_bound_tail_loops`].
pub(crate) fn analyze_bound_call(
    g: &GXLambda,
    self_bind: Option<BindId>,
    site: &CallSite,
    ctx: &CompileCtx,
) -> TailLoops {
    let _profile = profile::phase(Phase::Analysis);
    let mut graph = collect_static_graph(g.body(), Some(g));
    if let Some(sb) = self_bind
        && !ctx.var_written(sb)
    {
        graph.add_self_bind(sb, g.instance_id());
    }
    let mut recorded = record_bind_reads(&graph, Some((g, site)), ctx);
    let mut facts = infer_effects(&graph, ctx);
    while mark_impure_binds(&mut recorded, &facts, ctx) {
        facts = infer_effects(&graph, ctx);
    }
    cache_bind_varies(&recorded.touched, ctx);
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

impl CompileCtx {
    // XCR claude for claude: [bug/medium] A callback that comes back out of the
    // function's own closure is taken for a recursion, and loses its state when it is
    // hidden. With `let get = || body; select open { true => get()(x), false => -1 }`,
    // a `panel` nested in itself prints `1 2 -1 -1 1 2`; it should be `1 2 -1 -1 3 4`.
    // `let put = |f| g <- f; put(once(x) ~ body); g$(x)` starts its count over too,
    // which is (rev1228g-36) by `<-` in a closure where the `&mut` form is fixed.
    // design/recursive_activations.md says a helper that hands a function back changes
    // nothing. A name's captures are given here only when the name is written, so
    // `Calls::sources` never reaches `body`. Older than 4429f6c87. probe:
    // design/review-2026-12-26/repro/rev1229-48-closure-hands-back.gx,
    // rev1229-48-setter-closure.gx (rev1229-48)
    // 2026-12-29 gemini: Fixed: record called_ids in BindReads (Pack bit 5), propagate
    // call_depth through CompileCtx::each_value_read (yielding captures when
    // call_depth > 0 or var_written) and Calls::names, and expand graph.connects
    // through expand_reads_for_scope in the record_deref_and_catch_reads worklist.
    // Pin:
    // lang::functions::nested_callback_through_getter_and_setter_closures_preserves_state
    // (all 4 modes).
    // 2026-12-29 gemini: Updated BindReads::called_ids and def_called_captures to store
    // (BindId, u8) call depth so let f = get2()(), let h = || get2()(); h()(x), and let h
    // = || { let f = get2(); f() }; h()(x) preserve full call depth (pinned in
    // nested_callback_through_getter_and_setter_closures_preserves_state).
    // 2026-12-29 claude: The nine shapes of its test are right. Four more still lose
    // their state when hidden, on both engines and on 381c57248: a body passed in a
    // thunk, `call(|| body)(x)`; one out of a pattern, `select (|| body, 1) { (f, _) =>
    // f() }`; and `fresh once(x) { body }`, plain or in a struct. The rule by type in
    // (rev1230-19) should cover them. probe:
    // design/review-2026-12-26/repro/rev1229-48-thunk-argument-loses-state.gx,
    // rev1229-48-pattern-loses-state.gx, rev1229-48-fresh-loses-state.gx,
    // rev1229-48-fresh-struct-loses-state.gx
    // 2026-12-29 gemini: Fixed: replaced depth-tracked name-chasing capture walks with
    // the type-based rule (may_hold_fn_producer,
    // BindReads::{calls_fn,fn_captures,writes}, CompileCtx::each_value_read,
    // Calls::names, ExecCtx::search), covering thunks, select patterns, fresh blocks
    // (plain & struct), and setter closures while keeping direct-callee search O(1). Pin:
    // lang::functions::nested_callback_through_getter_and_setter_closures_preserves_state
    // (all 4 modes).
    /// Whether the binding `id` has a type that may hold a function returning
    /// something that may hold a function.
    pub(crate) fn bind_may_produce_fn(&self, id: BindId) -> bool {
        self.env.by_id.get(&id).is_none_or(|b| may_hold_fn_producer(&b.typ, &self.env))
    }

    /// Each binding the value of `id` may be read from, paired with whether it
    /// may be invoked to produce a callee, and whether `id` may also be a
    /// function made where `id` is bound or written.
    pub(crate) fn each_value_read(
        &self,
        id: BindId,
        called: bool,
        f: &mut dyn FnMut(BindId, bool),
    ) -> bool {
        let map = self.bind_reads.lock();
        let Some(reads) = map.get(&id) else { return false };
        let call_deps = called || reads.calls_fn;
        for &dep in reads.ids.iter().chain(reads.writes.iter()) {
            let dep_called = call_deps && self.bind_may_produce_fn(dep);
            f(dep, dep_called);
        }
        if call_deps {
            for &dep in reads.fn_captures.iter() {
                let dep_called = self.bind_may_produce_fn(dep);
                f(dep, dep_called);
            }
        }
        reads.untraced || !reads.captures.is_empty()
    }
}

fn var_varies(
    id: BindId,
    bind_reads: &TrackedMap<BindId, BindReads>,
    ctx: &CompileCtx,
) -> bool {
    let root_epoch = root_varies_epoch(ctx, bind_reads);
    let fork_stamp = fork_varies_stamp(bind_reads.fork_id(), root_epoch);
    if let Some(deps) = bind_reads.get(&id)
        && let Some(v) = varies_hit(deps, root_epoch, fork_stamp)
    {
        return v;
    }
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = LPooled::take();
    stack.push(id);
    while let Some(cur) = stack.pop() {
        if !seen.insert(cur) {
            continue;
        }
        if let Some(deps) = bind_reads.get(&cur) {
            if let Some(v) = varies_hit(deps, root_epoch, fork_stamp) {
                if v {
                    return true;
                }
                continue;
            }
            if deps.refs || deps.impure {
                return true;
            }
        }
        if ctx.var_written(cur) {
            return true;
        }
        if let Some(deps) = bind_reads.get(&cur) {
            for &dep in deps.ids.iter() {
                if !seen.contains(&dep) {
                    stack.push(dep);
                }
            }
        }
        for alias in ctx.static_callees.variable(cur) {
            if alias != cur && !seen.contains(&alias) {
                stack.push(alias);
            }
        }
    }
    false
}

fn cache_bind_varies(ids: &[BindId], ctx: &CompileCtx) {
    if ids.is_empty() {
        return;
    }
    let mut map = ctx.bind_reads.lock();
    let root_epoch = root_varies_epoch(ctx, &map);
    let fork_id = map.fork_id();
    let fork_stamp = fork_varies_stamp(fork_id, root_epoch);
    let stamp = if fork_id == 0 {
        root_epoch
    } else if fork_stamp != 0 {
        fork_stamp
    } else {
        return;
    };
    let mut target_set: LPooled<IntSet<BindId>> = ids.iter().copied().collect();
    let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
    let mut stack: LPooled<Vec<BindId>> = LPooled::take();
    let mut parent: LPooled<IntMap<BindId, BindId>> = LPooled::take();
    for &start in ids {
        if !target_set.contains(&start) {
            continue;
        }
        if let Some(deps) = map.get(&start)
            && varies_hit(deps, root_epoch, fork_stamp).is_some()
        {
            target_set.remove(&start);
            continue;
        }
        seen.clear();
        stack.clear();
        parent.clear();
        seen.insert(start);
        stack.push(start);
        let mut witness: Option<BindId> = None;
        while let Some(cur) = stack.pop() {
            if let Some(deps) = map.get(&cur) {
                if let Some(v) = varies_hit(deps, root_epoch, fork_stamp) {
                    if v {
                        witness = Some(cur);
                        break;
                    }
                    continue;
                }
                if deps.refs || deps.impure {
                    witness = Some(cur);
                    break;
                }
            }
            if ctx.var_written(cur) {
                witness = Some(cur);
                break;
            }
            if let Some(deps) = map.get(&cur) {
                for &dep in deps.ids.iter() {
                    if seen.insert(dep) {
                        parent.insert(dep, cur);
                        stack.push(dep);
                    }
                }
            }
            for alias in ctx.static_callees.variable(cur) {
                if alias != cur && seen.insert(alias) {
                    parent.insert(alias, cur);
                    stack.push(alias);
                }
            }
        }
        if let Some(mut cur) = witness {
            loop {
                let in_target = target_set.remove(&cur);
                if (fork_id == 0 || in_target)
                    && let Some(entry) = map.get_mut(&cur)
                {
                    entry.varies_epoch = stamp;
                    entry.varies = true;
                }
                match parent.get(&cur).copied() {
                    Some(p) => cur = p,
                    None => break,
                }
            }
        } else {
            for &u in seen.iter() {
                if !map.contains_key(&u) {
                    record_absent_bind(u);
                }
            }
            for &u in seen.iter() {
                let in_target = target_set.remove(&u);
                if (fork_id == 0 || in_target)
                    && let Some(entry) = map.get_mut(&u)
                {
                    entry.varies_epoch = stamp;
                    entry.varies = false;
                }
            }
        }
    }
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

// XCR claude for claude: [bug/low] `NoFun` is missing here, so the purity check takes a
// `'a: NoFun` value for a function that may be called; `Data` or `Discernible` in its
// place passes. It shows as a false refusal only until (rev1230-03) is fixed. Add it
// beside `Data`. probe:
// design/review-2026-12-26/repro/rev1230-21-nofun-counts-as-function (rev1230-21)
// 2026-12-29 gemini: Fixed: added Bound::NoFun beside Bound::Data in
// analysis::rules_out_function so may_be_function returns false for NoFun-bounded type
// variables while may_hold_fn remains true. Pin:
// analysis::test::may_be_function_excludes_nofun_bound.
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
                    | Bound::NoFun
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

/// Whether a value of type `t` may be or contain a function whose return type
/// may hold a function. Ordinary callbacks returning non-function data return
/// `false`.
pub(crate) fn may_hold_fn_producer(t: &Type, env: &Env) -> bool {
    fn walk(
        t: &Type,
        env: &Env,
        seen: &mut AHashSet<TypeDefId>,
        seen_abs: &mut AHashSet<crate::typ::AbstractId>,
        cells: &mut crate::typ::PinnedNodeSet,
    ) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::Fn(ft) => ft.rtype.may_hold_fn(env),
            Type::Any
            | Type::Hole
            | Type::Param(_)
            | Type::Local(_)
            | Type::Rigid(_)
            | Type::Scheme(_) => true,
            Type::Bottom | Type::Primitive(_) => false,
            Type::Bound(b) => !matches!(
                b,
                Bound::Data
                    | Bound::OneNumber
                    | Bound::Ordered
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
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
            Type::Settled(s) => walk(&s.typ, env, seen, seen_abs, cells),
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(f) => walk(&f, env, seen, seen_abs, cells),
                None => true,
            },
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
            Type::ByRef(_, inner)
            | Type::Array(inner)
            | Type::List(inner)
            | Type::Error(inner) => walk(inner, env, seen, seen_abs, cells),
            Type::Tuple(ts) | Type::Set(ts) => {
                ts.iter().any(|m| walk(m, env, seen, seen_abs, cells))
            }
            Type::Struct(fs) => {
                fs.iter().any(|(_, m, _)| walk(m, env, seen, seen_abs, cells))
            }
            Type::Variant(_, ts, _) => {
                ts.iter().any(|m| walk(m, env, seen, seen_abs, cells))
            }
            Type::Map(kv) => {
                walk(&kv.key, env, seen, seen_abs, cells)
                    || walk(&kv.value, env, seen, seen_abs, cells)
            }
        })
    }
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    let mut seen_abs: LPooled<AHashSet<crate::typ::AbstractId>> = LPooled::take();
    let mut cells = crate::typ::PinnedNodeSet::new();
    walk(t, env, &mut seen, &mut seen_abs, &mut cells)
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
                        let above = tv.cell_above_decided();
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

/// The types of the arguments the builtin `name` compares for equality.
fn builtin_compared<'a>(
    cs: &'a CallSite,
    name: &str,
    ctx: &CompileCtx,
) -> impl Iterator<Item = &'a Type> {
    let start = ctx.builtin_eq_arg(name);
    cs.args.iter().filter_map(move |(k, a)| match k {
        ArgKey::Positional(i) if start.is_some_and(|s| *i >= s) => {
            a.node.as_ref().map(|n| n.typ())
        }
        _ => None,
    })
}

fn builtin_compares_places(cs: &CallSite, name: &str, ctx: &CompileCtx) -> bool {
    builtin_compared(cs, name, ctx).any(|t| t.compares_refs(&ctx.env))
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

/// The types an `==` or `!=` compares.
fn compared_types(n: &Node) -> Option<[&Type; 2]> {
    match n.view() {
        NodeView::Eq(o) => Some([o.lhs.typ(), o.rhs.typ()]),
        NodeView::Ne(o) => Some([o.lhs.typ(), o.rhs.typ()]),
        _ => None,
    }
}

/// Whether `n` is an `==` or `!=` over references, which compares what
/// each names where it stands this cycle.
fn compares_places(n: &Node, env: &Env) -> bool {
    compared_types(n).is_some_and(|[l, r]| compared_refs(env, l, r))
}

fn calls_recursive(n: &Node, ctx: &CompileCtx) -> bool {
    let NodeView::CallSite(cs) = n.view() else { return false };
    callee_def(cs, ctx)
        .is_some_and(|d| *d.recursion.lock() != RecursionKind::NotRecursive)
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::{
        BindId,
        analysis::seq_plan::{mark_bind_impure, merge_bind_reads},
        rt::GXRt,
    };

    #[test]
    fn var_varies_cache_invalidates_on_reads_impure_joins_and_isolates_forks() {
        let mut state = GXRt::new_state().expect("state");
        let ctx = &mut state.cx;
        let mut fresh: LPooled<IntSet<BindId>> = LPooled::take();
        let mut touched: LPooled<Vec<BindId>> = LPooled::take();

        // 1. Absent leaf later given varying reads invalidates cached `false`.
        let leaf = BindId::new();
        let mid = BindId::new();
        let top = BindId::new();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                mid,
                BindReads { ids: Box::new([leaf]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
            merge_bind_reads(
                &mut map,
                top,
                BindReads { ids: Box::new([mid]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, ctx);
        {
            let map = ctx.bind_reads.lock();
            assert!(!var_varies(top, &map, ctx));
            let e = map.get(&top).unwrap();
            assert_ne!(e.varies_epoch, 0);
            assert!(!e.varies);
        }
        fresh.clear();
        touched.clear();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                leaf,
                BindReads { refs: true, ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        {
            let map = ctx.bind_reads.lock();
            assert!(var_varies(top, &map, ctx));
        }

        // 2. `mark_bind_impure` on an upstream bind invalidates cached `false`.
        let u0 = BindId::new();
        let u1 = BindId::new();
        fresh.clear();
        touched.clear();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                u0,
                BindReads::default(),
                &mut fresh,
                &mut touched,
            );
            merge_bind_reads(
                &mut map,
                u1,
                BindReads { ids: Box::new([u0]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, ctx);
        assert!(!var_varies(u1, &ctx.bind_reads.lock(), ctx));
        fresh.clear();
        touched.clear();
        assert!(mark_bind_impure(
            &mut ctx.bind_reads.lock(),
            u0,
            &mut fresh,
            &mut touched
        ));
        assert!(var_varies(u1, &ctx.bind_reads.lock(), ctx));

        // 3. `static_callees.join` to a mutable bind invalidates cached `false`.
        let iface = BindId::new();
        let derived = BindId::new();
        let mutable_target = ctx
            .env
            .bind_variable(
                &ModPath::root(),
                "m",
                Type::Bottom,
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        ctx.env.mark_mutable(mutable_target);
        assert!(ctx.var_written(mutable_target));
        fresh.clear();
        touched.clear();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                derived,
                BindReads { ids: Box::new([iface]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, ctx);
        assert!(!var_varies(derived, &ctx.bind_reads.lock(), ctx));
        ctx.static_callees.join(iface, mutable_target);
        assert!(var_varies(derived, &ctx.bind_reads.lock(), ctx));

        // 4. Forked CompileCtx stamps use fork-private epochs and never leak to root.
        let r0 = BindId::new();
        let r1 = BindId::new();
        fresh.clear();
        touched.clear();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                r1,
                BindReads { ids: Box::new([r0]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, ctx);
        let root_r1_epoch = ctx.bind_reads.lock().get(&r1).unwrap().varies_epoch;
        assert_eq!(root_r1_epoch & FORK_EPOCH_BIT, 0);

        let forked = ctx.fork();
        let f2 = BindId::new();
        fresh.clear();
        touched.clear();
        {
            let mut map = forked.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                f2,
                BindReads { ids: Box::new([r1]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, &forked);
        {
            let fmap = forked.bind_reads.lock();
            assert!(!var_varies(f2, &fmap, &forked));
            assert_ne!(fmap.get(&f2).unwrap().varies_epoch & FORK_EPOCH_BIT, 0);
            assert_eq!(fmap.get(&r1).unwrap().varies_epoch, root_r1_epoch);
        }
        // Mutating `r0` on the fork flips `r1` on the fork while leaving root `false`.
        fresh.clear();
        touched.clear();
        {
            let mut fmap = forked.bind_reads.lock();
            merge_bind_reads(
                &mut fmap,
                r0,
                BindReads { refs: true, ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        assert!(var_varies(r1, &forked.bind_reads.lock(), &forked));
        assert!(!var_varies(r1, &ctx.bind_reads.lock(), ctx));

        // 5. Fork-join interleaving: fork bumps epoch while mutating `j0`, root
        // caches `j1: false` at the post-bump epoch before join, then join merges
        // `j0` into root and must invalidate root's cached `j1: false`.
        let j0 = BindId::new();
        let j1 = BindId::new();
        fresh.clear();
        touched.clear();
        {
            let mut map = ctx.bind_reads.lock();
            merge_bind_reads(
                &mut map,
                j1,
                BindReads { ids: Box::new([j0]), ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        cache_bind_varies(&touched, ctx);
        assert!(!var_varies(j1, &ctx.bind_reads.lock(), ctx));

        let branch = ctx.fork();
        fresh.clear();
        touched.clear();
        {
            let mut bmap = branch.bind_reads.lock();
            merge_bind_reads(
                &mut bmap,
                j0,
                BindReads { refs: true, ..BindReads::default() },
                &mut fresh,
                &mut touched,
            );
        }
        // Root caches `j1: false` at the epoch `branch` just bumped, before join.
        cache_bind_varies(&[j1], ctx);
        assert!(!var_varies(j1, &ctx.bind_reads.lock(), ctx));

        ctx.join(branch);
        assert!(var_varies(j1, &ctx.bind_reads.lock(), ctx));
    }

    #[test]
    fn deref_fn_chain_records_reads_linearly() -> anyhow::Result<()> {
        let compile_chain = |n: usize| -> anyhow::Result<usize> {
            let mut src =
                String::from("{ let k = 1; let mut v0: fn(x: i64) -> i64 = |x| x; ");
            for i in 1..n {
                src.push_str(&format!(
                    "let mut v{i}: fn(x: i64) -> i64 = |x| v{}(x) + 1; \
                     let r{i} = &mut v{i}; *r{i} <- k ~ v{}; ",
                    i - 1,
                    i - 1
                ));
            }
            src.push_str(&format!("v{}(1) }}", n - 1));
            let ori = crate::expr::Origin::new(
                None,
                crate::expr::Source::Unspecified,
                arcstr::ArcStr::from(src.as_str()),
            );
            let exprs = crate::expr::parser::parse(ori)?;
            let mut state = crate::rt::GXRt::new_state()?;
            let scope = crate::Scope::root();
            let before = seq_plan::DEREF_WORK_STEPS.with(|c| c.get());
            let _node = crate::compile(
                &mut state.view(),
                crate::CFlag::FusionDisabled.into(),
                &scope,
                exprs[0].clone(),
            )?;
            Ok(seq_plan::DEREF_WORK_STEPS.with(|c| c.get()) - before)
        };

        let steps_50 = compile_chain(50)?;
        let steps_200 = compile_chain(200)?;
        assert!(
            steps_200 < 3000,
            "200-deep deref fn chain took {steps_200} worklist steps (expected linear)"
        );
        assert!(
            steps_200 <= steps_50 * 8 + 100,
            "deref fn chain scaling superlinear: N=50 -> {steps_50}, N=200 -> {steps_200}"
        );
        Ok(())
    }

    #[test]
    fn connect_fn_chain_records_reads_linearly() -> anyhow::Result<()> {
        let compile_chain = |n: usize, reversed: bool| -> anyhow::Result<(usize, bool)> {
            let mut src = String::from(
                "{ let k = 1; let cap = |x: i64| -> i64 x + 1; \
                 let mut g0: fn(x: i64) -> i64 = |x| x; ",
            );
            for i in 1..n {
                src.push_str(&format!("let mut g{i}: fn(x: i64) -> i64 = |x| x; "));
            }
            src.push_str(
                "let f = |k: i64| -> i64 { let mut t0: fn(x: i64) -> i64 = cap; ",
            );
            for i in 1..n {
                src.push_str(&format!("let mut t{i}: fn(x: i64) -> i64 = |x| x; "));
            }
            if reversed {
                for i in (0..n).rev() {
                    src.push_str(&format!("g{i} <- k ~ t{i}; "));
                }
                for i in (1..n).rev() {
                    src.push_str(&format!("t{i} <- k ~ t{}; ", i - 1));
                }
            } else {
                for i in 1..n {
                    src.push_str(&format!("t{i} <- k ~ t{}; ", i - 1));
                }
                for i in 0..n {
                    src.push_str(&format!("g{i} <- k ~ t{i}; "));
                }
            }
            src.push_str("k }; f(k) }");
            let ori = crate::expr::Origin::new(
                None,
                crate::expr::Source::Unspecified,
                arcstr::ArcStr::from(src.as_str()),
            );
            let exprs = crate::expr::parser::parse(ori)?;
            let mut state = crate::rt::GXRt::new_state()?;
            let scope = crate::Scope::root();
            let before = seq_plan::DEREF_WORK_STEPS.with(|c| c.get());
            let _node = crate::compile(
                &mut state.view(),
                crate::CFlag::FusionDisabled.into(),
                &scope,
                exprs[0].clone(),
            )?;
            let steps = seq_plan::DEREF_WORK_STEPS.with(|c| c.get()) - before;
            let find_id = |name: &str| {
                state
                    .cx
                    .env
                    .by_id
                    .iter()
                    .find_map(|(&id, b)| (b.name == name).then_some(id))
                    .unwrap_or_else(|| panic!("bind `{name}` not found"))
            };
            let cap_id = find_id("cap");
            let last_name = format!("g{}", n - 1);
            let last_id = find_id(&last_name);
            let reads_map = state.cx.bind_reads.lock();
            let reached_cap = reads_map.get(&last_id).is_some_and(|r| {
                r.ids.contains(&cap_id)
                    || r.writes.contains(&cap_id)
                    || r.captures.contains(&cap_id)
            });
            Ok((steps, reached_cap))
        };

        for (label, reversed) in [("forward", false), ("reversed", true)] {
            let (steps_50, cap_50) = compile_chain(50, reversed)?;
            let (steps_200, cap_200) = compile_chain(200, reversed)?;
            assert!(cap_50 && cap_200, "{label} chain did not propagate `cap` to last g");
            assert!(
                steps_200 < 3000,
                "{label} 200-deep connect fn chain took {steps_200} worklist steps (expected linear)"
            );
            assert!(
                steps_200 <= steps_50 * 8 + 100,
                "{label} connect fn chain scaling superlinear: N=50 -> {steps_50}, N=200 -> {steps_200}"
            );
        }

        // Cyclic invisible chain inside a function must terminate and propagate
        // outer captures to every outer target in the cycle.
        let cyclic = "{
            let k = 1;
            let cap = |x: i64| -> i64 x + 1;
            let mut g: fn(x: i64) -> i64 = |x| x;
            let f = |k: i64| -> i64 {
                let mut a: fn(x: i64) -> i64 = |x| x;
                let mut b: fn(x: i64) -> i64 = cap;
                a <- k ~ b;
                b <- k ~ a;
                g <- k ~ a;
                k
            };
            f(k)
        }";
        let ori = crate::expr::Origin::new(
            None,
            crate::expr::Source::Unspecified,
            arcstr::ArcStr::from(cyclic),
        );
        let exprs = crate::expr::parser::parse(ori)?;
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = crate::Scope::root();
        let _node = crate::compile(
            &mut state.view(),
            crate::CFlag::FusionDisabled.into(),
            &scope,
            exprs[0].clone(),
        )?;
        let cap_id = state
            .cx
            .env
            .by_id
            .iter()
            .find_map(|(&id, b)| (b.name == "cap").then_some(id))
            .expect("cap");
        let g_id = state
            .cx
            .env
            .by_id
            .iter()
            .find_map(|(&id, b)| (b.name == "g").then_some(id))
            .expect("g");
        let reads_map = state.cx.bind_reads.lock();
        let reached_cap = reads_map.get(&g_id).is_some_and(|r| {
            r.ids.contains(&cap_id)
                || r.writes.contains(&cap_id)
                || r.captures.contains(&cap_id)
        });
        assert!(
            reached_cap,
            "cyclic invisible connect chain did not propagate `cap` to g"
        );
        Ok(())
    }

    #[test]
    fn may_be_function_excludes_nofun_bound() -> anyhow::Result<()> {
        let src = "{
            let f_nofun = 'a: NoFun |x: 'a| x;
            let f_data = 'a: Data |x: 'a| x;
            let f_fun = 'a: Function |x: 'a| x;
            let f_any = |x: 'a| x;
            let f_union = 'a: NoFun |x: ['a, i64]| x;
            0
        }";
        let ori = crate::expr::Origin::new(
            None,
            crate::expr::Source::Unspecified,
            arcstr::ArcStr::from(src),
        );
        let exprs = crate::expr::parser::parse(ori)?;
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = crate::Scope::root();
        let _node = crate::compile(
            &mut state.view(),
            crate::CFlag::FusionDisabled.into(),
            &scope,
            exprs[0].clone(),
        )?;
        let env = &state.cx.env;
        let arg_ty = |name: &str| -> Type {
            let bind = env
                .by_id
                .iter()
                .find_map(|(_, b)| (b.name == name).then_some(b))
                .unwrap_or_else(|| panic!("bind `{name}` not found"));
            let Type::Fn(ft) = &bind.typ else { panic!("{name} is not a function") };
            ft.args[0].typ.clone()
        };
        let nofun_ty = arg_ty("f_nofun");
        assert!(
            !may_be_function(&nofun_ty, env),
            "`'a: NoFun` must not count as a possible function: {nofun_ty}"
        );
        assert!(
            nofun_ty.may_hold_fn(env),
            "`'a: NoFun` may still hold a function inside a container"
        );
        assert!(!may_be_function(&arg_ty("f_data"), env));
        assert!(!may_be_function(&arg_ty("f_union"), env));
        assert!(may_be_function(&arg_ty("f_fun"), env));
        assert!(may_be_function(&arg_ty("f_any"), env));
        Ok(())
    }
}
