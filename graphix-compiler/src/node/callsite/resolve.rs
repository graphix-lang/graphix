use super::{
    Arg, ArgKey, ArgMap, ArgStage, CallSite, Callee, Capped, StaticCallTarget,
    defaults::{KeptImpls, checked_default},
    lambda_literal, static_builtin,
};
use crate::{
    Apply, ApplyView, BindId, BindMode, CFlag, CompileCtx, FnArgIdentity, LambdaId, Node,
    NodeView, ResolvingLambda, Scope, TypArc, TypSlice, analysis, bailat, dbgenv,
    effects::RecursionKind,
    env::{TraitMethodRef, scope_is_under},
    expr::{At, Expr, ExprId, ModPath},
    fusion::{
        self,
        lowering::{FUSION_SIZE_CAP, unfolded_size},
    },
    node::{
        NOP, Nop,
        bind::Ref,
        collection::CollectionIntrinsic,
        error::join_raised,
        lambda::{DefKind, DefOrigin, InstanceTypes, LambdaDef, same_parameters},
        pattern::{SliceKind, StructPatternNode},
        solving,
    },
    profile::{self, Phase},
    stack::ensure_sufficient,
    typ::{
        FnArgKind, FnArgType, FnType, Type,
        bounds::{self, Use},
        tvar::{AtLevel, Level, current_level},
    },
    wrap,
};
use ahash::AHashMap;
use anyhow::{Context, Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use indexmap::map::Entry as ArgEntry;
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    hash::{BuildHasher, Hash, Hasher},
    mem,
    sync::LazyLock,
};
use triomphe::Arc as TArc;

static EMPTY_COPIES: LazyLock<TArc<AHashMap<usize, Type>>> =
    LazyLock::new(|| TArc::new(AHashMap::default()));

pub(super) fn share_copies(m: AHashMap<usize, Type>) -> TArc<AHashMap<usize, Type>> {
    if m.is_empty() { EMPTY_COPIES.clone() } else { TArc::new(m) }
}

/// What an instance registers for its body's check: its fn-typed formals
/// bound to the lambdas its arguments are, and keyed by definition and
/// position (`CompileCtx::instance_fn_params`), with what each key held.
#[derive(Default)]
pub(super) struct FnParams {
    binds: LPooled<Vec<BindId>>,
    formals: SmallVec<[((ExprId, u32), Option<BindId>); 4]>,
    args: SmallVec<[BindId; 4]>,
    /// The arguments' bindings the instance binds statically.
    pub(super) held: SmallVec<[BindId; 2]>,
}

thread_local! {
    static DEFERRED_TAIL_LOOPS: RefCell<Vec<SmallVec<[analysis::TailLoops; 2]>>> =
        const { RefCell::new(Vec::new()) };
}

pub(super) struct DeferredTailLoopsFrame;

impl DeferredTailLoopsFrame {
    pub(super) fn enter() -> Self {
        DEFERRED_TAIL_LOOPS.with(|s| s.borrow_mut().push(SmallVec::new()));
        Self
    }

    pub(super) fn finish(self) -> SmallVec<[analysis::TailLoops; 2]> {
        let out = DEFERRED_TAIL_LOOPS.with(|s| s.borrow_mut().pop().unwrap_or_default());
        mem::forget(self);
        out
    }
}

impl Drop for DeferredTailLoopsFrame {
    fn drop(&mut self) {
        DEFERRED_TAIL_LOOPS.with(|s| {
            let _ = s.borrow_mut().pop();
        });
    }
}

fn record_deferred_tail_loops(due: analysis::TailLoops) {
    DEFERRED_TAIL_LOOPS.with(|s| {
        if let Some(frame) = s.borrow_mut().last_mut() {
            frame.push(due);
        }
    });
}

fn fn_def_fingerprint(def: &LambdaDef, ctx: &CompileCtx) -> u64 {
    if let Some(fp) = ctx.get_fingerprint(def.id) {
        return fp;
    }
    struct Walk<'a> {
        ctx: &'a CompileCtx,
        stack: LPooled<IntMap<LambdaId, usize>>,
        depth: usize,
        local: LPooled<IntMap<LambdaId, (u64, bool)>>,
    }
    impl Walk<'_> {
        /// Returns `(fingerprint, min_back, cacheable)` where `min_back` is the
        /// lowest active stack depth reached by a back-edge inside `def`'s
        /// subtree, or `usize::MAX` when every cycle closed at or below `def`.
        fn visit(&mut self, def: &LambdaDef) -> (u64, usize, bool) {
            if let Some(&(fp, cacheable)) = self.local.get(&def.id) {
                return (fp, usize::MAX, cacheable);
            }
            if let Some(fp) = self.ctx.get_fingerprint(def.id) {
                return (fp, usize::MAX, true);
            }
            ensure_sufficient(|| {
                #[cfg(test)]
                super::FINGERPRINT_WALKS.with(|n| n.set(n.get() + 1));
                let my_depth = self.depth;
                self.stack.insert(def.id, my_depth);
                self.depth += 1;
                let mut h = ahash::RandomState::with_seeds(0, 0, 0, 0).build_hasher();
                def.source.hash(&mut h);
                let mut min_back = usize::MAX;
                let mut cacheable = true;
                let mut has_child_def = false;
                let ctx = self.ctx;
                def.captured_ids(&mut |id| {
                    let (written, aliased) = ctx.var_written_and_aliased(id);
                    if !written
                        && let Some(cap_def) = ctx
                            .bind_to_lambda
                            .get(&id)
                            .and_then(|v| v.downcast_ref::<LambdaDef>())
                    {
                        if aliased {
                            cacheable = false;
                        }
                        has_child_def = true;
                        if let Some(&pos) = self.stack.get(&cap_def.id) {
                            min_back = min_back.min(pos);
                            1u8.hash(&mut h);
                            (my_depth - pos).hash(&mut h);
                        } else {
                            let (sub, sub_min_back, sub_cacheable) = self.visit(cap_def);
                            min_back = min_back.min(sub_min_back);
                            cacheable &= sub_cacheable;
                            2u8.hash(&mut h);
                            sub.hash(&mut h);
                        }
                    } else if let Some(lid) = ctx.fn_forward_resolutions.get(&id).copied()
                    {
                        cacheable = false;
                        if let Some(cap_def) = ctx
                            .lambda_defs
                            .get(&lid)
                            .and_then(|v| v.downcast_ref::<LambdaDef>())
                        {
                            if let Some(&pos) = self.stack.get(&cap_def.id) {
                                min_back = min_back.min(pos);
                                1u8.hash(&mut h);
                                (my_depth - pos).hash(&mut h);
                            } else {
                                let (sub, sub_min_back, _) = self.visit(cap_def);
                                min_back = min_back.min(sub_min_back);
                                2u8.hash(&mut h);
                                sub.hash(&mut h);
                            }
                        } else {
                            3u8.hash(&mut h);
                            lid.hash(&mut h);
                        }
                    } else if let Some(b) = ctx.env.by_id.get(&id) {
                        if b.typ.is_function(&ctx.env) {
                            if !written || aliased {
                                cacheable = false;
                            }
                            4u8.hash(&mut h);
                            id.hash(&mut h);
                        } else if b.typ.with_deref(|t| t.is_none()) {
                            cacheable = false;
                        }
                    } else {
                        cacheable = false;
                    }
                });
                self.depth -= 1;
                self.stack.remove(&def.id);
                let fp = h.finish();
                if min_back >= my_depth {
                    self.local.insert(def.id, (fp, cacheable));
                    if cacheable && has_child_def {
                        self.ctx.insert_fingerprint(def.id, fp);
                    }
                    (fp, usize::MAX, cacheable)
                } else {
                    (fp, min_back, cacheable)
                }
            })
        }
    }
    let mut walk = Walk { ctx, stack: LPooled::take(), depth: 0, local: LPooled::take() };
    walk.visit(def).0
}

#[derive(Clone, PartialEq, Eq)]
enum PartStep {
    Tuple(usize),
    Field(ArcStr),
    Variant(ArcStr, usize, usize),
}

fn record_pattern_paths(
    pat: &StructPatternNode,
    base: &SmallVec<[PartStep; 4]>,
    out: &mut IntMap<BindId, SmallVec<[PartStep; 4]>>,
) {
    match pat {
        StructPatternNode::Bind(id) => {
            out.insert(*id, base.clone());
        }
        StructPatternNode::Slice { kind: SliceKind::Tuple, all, binds } => {
            if let Some(id) = all {
                out.insert(*id, base.clone());
            }
            for (i, sub) in binds.iter().enumerate() {
                let mut next = base.clone();
                next.push(PartStep::Tuple(i));
                record_pattern_paths(sub, &next, out);
            }
        }
        StructPatternNode::Struct { all, binds, .. } => {
            if let Some(id) = all {
                out.insert(*id, base.clone());
            }
            for (name, _, sub) in binds.iter() {
                let mut next = base.clone();
                next.push(PartStep::Field(name.clone()));
                record_pattern_paths(sub, &next, out);
            }
        }
        StructPatternNode::Variant { tag, all, binds } => {
            if let Some(id) = all {
                out.insert(*id, base.clone());
            }
            let arity = binds.len();
            for (i, sub) in binds.iter().enumerate() {
                let mut next = base.clone();
                next.push(PartStep::Variant(tag.clone(), arity, i));
                record_pattern_paths(sub, &next, out);
            }
        }
        StructPatternNode::Abstract { all, bind, .. } => {
            if let Some(id) = all {
                out.insert(*id, base.clone());
            }
            let mut next = base.clone();
            next.push(PartStep::Tuple(0));
            record_pattern_paths(bind, &next, out);
        }
        StructPatternNode::Ignore
        | StructPatternNode::Literal { .. }
        | StructPatternNode::Slice { .. }
        | StructPatternNode::SlicePrefix { .. }
        | StructPatternNode::SliceSuffix { .. }
        | StructPatternNode::Or { .. } => (),
    }
}

// XCR claude for claude: [perf/medium] A trait walk that reads a part through `$` or a
// call is now capped: `Sum::sum(x.a$) + Sum::sum(x.b$)` over an optional tree five
// levels deep is refused under `#[native]`, and prints 32 on ee2c0d2c3.
// `Sum::sum(id(x.0))`, a list of ten records of 30 inferred fields, and a tree of 512
// leaves are capped too; `select x.a { null as _ => .., v => .. }` is not. Only a name,
// `.0` and `.f` count as a part (rev1228g-06). Let the path pass through `$`, `?`, `~`
// and a block's last value, and where a part is not known fall back to the old sum of
// sizes when each call takes a different expression. probe:
// design/review-2026-12-26/repro/rev1229-46-optional-tree-lose-native.gx (rev1229-46)
// 2026-12-29 gemini: Fixed: raise walks_a_type size cap to FUSION_SIZE_CAP (4096), pass
// node_part_path through Qop ($/?), Sample (~/~!), and non-module Block last child, and
// fall back to distinct smaller-typed expressions (same_arg_node) for wrapped parts
// while keeping pairwise-disjoint path checking for known paths. Pins:
// lang::functions::trait_walk_through_qop_sample_block_and_call_stays_native,
// lang::functions::trait_walk_through_call_still_caps_non_disjoint_native,
// lang::image::non_disjoint_trait_walk_caps_static_instances.
fn node_part_path(
    node: &Node,
    paths: &IntMap<BindId, SmallVec<[PartStep; 4]>>,
) -> Option<SmallVec<[PartStep; 4]>> {
    ensure_sufficient(|| match super::peel_parens(node).view() {
        NodeView::Ref(r) => paths.get(&r.id).cloned(),
        NodeView::TupleRef(t) => {
            let mut p = node_part_path(&t.source, paths)?;
            p.push(PartStep::Tuple(t.field));
            Some(p)
        }
        NodeView::StructRef(s) => {
            let mut p = node_part_path(&s.source, paths)?;
            p.push(PartStep::Field(s.field_name.clone()));
            Some(p)
        }
        NodeView::Qop(q) => node_part_path(&q.n, paths),
        NodeView::Sample(s) => node_part_path(&s.arg.node, paths),
        NodeView::Block(b) if !b.module => {
            b.children.last().and_then(|last| node_part_path(last, paths))
        }
        _ => None,
    })
}

/// Whether two argument nodes are structurally the same expression, comparing
/// variable reads by `BindId` so distinct pattern binders with the same source
/// name stay distinct.
fn same_arg_node(a: &Node, b: &Node) -> bool {
    ensure_sufficient(|| {
        let a = super::peel_parens(a);
        let b = super::peel_parens(b);
        match (a.view(), b.view()) {
            (NodeView::Ref(ra), NodeView::Ref(rb)) => ra.id == rb.id,
            _ => {
                if a.spec() != b.spec() {
                    return false;
                }
                let mut ca: SmallVec<[&Node; 4]> = SmallVec::new();
                let mut cb: SmallVec<[&Node; 4]> = SmallVec::new();
                a.for_each_child(&mut |c| ca.push(c));
                b.for_each_child(&mut |c| cb.push(c));
                ca.len() == cb.len()
                    && ca.iter().zip(cb.iter()).all(|(x, y)| same_arg_node(x, y))
            }
        }
    })
}

// XCR claude for claude: [perf/medium] What (rev1228g-05) left: a nest whose levels
// branch through two local helpers still builds 2^depth instances. With `h(|x| { let a
// = |u| INNER; let p = |u| a(u); let q = |u| a(u + 1); p(x) + q(x) })` nested,
// `--expand` takes 0.6 s at 10 levels, 3.0 s at 12 and 46 s of CPU with 2.3 GB at 14,
// as it did before. An `array::flat_map` callback written this way, and a chain of
// different functions, do the same. A frame entered for the first time counts only
// calls with one callee and the same function arguments, and `p` and `q` differ. A
// limit on the instances one statement may make, which does not depend on the order
// tasks run in, would cover every shape and could take the place of the nest budget
// (rev1229-44). probe:
// design/review-2026-12-26/repro/rev1229-47-two-helper-nest-exponential.py (rev1229-47)
// 2026-12-29 gemini: Eric ruled (2026-12-29, D109): pair D109(a) with a deterministic
// per-statement static-instance cap (independent of task order) so distinct-helper
// branching nests are capped without affecting ordinary written code.
// 2026-12-29 gemini: Fixed per D109: add deterministic per-statement static-instance
// cap MAX_STMT_INSTANCES=8192 (Capped::StmtLimit, image tag 3) tracked inside Resolving
// with deterministic budget-splitting waves in block::typecheck1_statements and
// memoized find_capped_call early rejection in fusion/mod.rs; documented in
// design/architecture.md and CallSite::capped_blocker. Pins:
// lang::image::stmt_instance_cap_bounds_distinct_helper_and_chain_nests (incl.
// ParMode::Off == ParMode::Force determinism),
// lang::functions::native_reports_per_statement_static_instance_cap,
// node::callsite::test::callsite_capped_round_trips_through_image.
// 2026-12-29 gemini: Scope the MAX_STMT_INSTANCES=8192 budget per outermost call tree
// (when resolving_lambdas is empty and not in_deferred) and guard
// materialize_deferred_collections with CompileCtx::with_deferred_budget (in_deferred)
// so sibling outermost calls like
// lang::cr_compiler_fusion::capture_chain_fuses_with_shared_grow_slot never starve each
// other while Capped::Nest leaves remain bounded across fusion (pinned by the D=20
// direct branching array::fold case in
// lang::image::branching_hof_nest_caps_static_instances).
/// How many calls of the body of `apply`, and of the defaults in `args`, make
/// a recursion's or written nest's tree branch: `(fanout, nest_fanout)`.
fn body_call_fanout<'a>(
    ctx: &CompileCtx,
    apply: &'a dyn Apply,
    args: &'a ArgMap,
    source: ExprId,
    ftype: &FnType,
    first: bool,
) -> (usize, usize) {
    if !ctx.is_resolving_again() {
        return (1, 1);
    }
    let mut calls: SmallVec<[&'a CallSite; 8]> = SmallVec::new();
    let mut visit = |node: &'a Node| {
        fusion::for_each_node(node, &mut |n| {
            if let NodeView::CallSite(cs) = n.view()
                && static_builtin(ctx, cs).is_none()
            {
                calls.push(cs);
            }
        });
    };
    if let ApplyView::Lambda(g) = apply.view() {
        visit(g.body());
    }
    for arg in args.values() {
        if arg.stage.is_default()
            && let Some(n) = arg.node.as_ref()
        {
            visit(n);
        }
    }
    if calls.len() <= 1 {
        return (1, 1);
    }
    let mut rec_calls: SmallVec<[&'a CallSite; 8]> = SmallVec::new();
    let mut nest_calls: SmallVec<[&'a CallSite; 8]> = SmallVec::new();
    for cs in calls {
        let callee = analysis::callee_def(cs, ctx);
        let is_rec = callee.is_none_or(|d| ctx.is_resolving_source(d.source))
            || cs.leads_back(ctx, |_| true);
        if is_rec {
            rec_calls.push(cs);
        }
        if callee.is_some_and(|d| ctx.is_resolving_source(d.source))
            || cs.reaches_resolving(ctx)
        {
            nest_calls.push(cs);
        }
    }
    let fanout = match rec_calls.len() {
        0 | 1 => 1,
        _ if walks_a_type(ctx, apply, source, ftype, &rec_calls) => 1,
        n => n,
    };
    let nest_fanout = if nest_calls.len() <= 1 || first {
        1
    } else if walks_a_type(ctx, apply, source, ftype, &nest_calls) {
        1
    } else {
        nest_calls.len()
    };
    (fanout, nest_fanout)
}

/// Whether `calls` all call the trait method that `source` implements and pass
/// pairwise-disjoint strict projections (or distinct smaller-typed expressions
/// whose combined size is smaller than the parameter) of one parameter whose
/// unfolded size stays within [`FUSION_SIZE_CAP`].
fn walks_a_type(
    ctx: &CompileCtx,
    apply: &dyn Apply,
    source: ExprId,
    ftype: &FnType,
    calls: &[&CallSite],
) -> bool {
    let ApplyView::Lambda(g) = apply.view() else { return false };
    let method = |cs: &CallSite| match cs.fnode.view() {
        NodeView::Ref(r) => Some(r.id),
        _ => None,
    };
    let Some(id) = calls.first().and_then(|cs| method(cs)) else { return false };
    let mut implements = false;
    ctx.each_method(id, |id| {
        implements |= ctx.lambda_of(id).is_some_and(|d| d.source == source)
    });
    if !implements || !calls.iter().all(|cs| method(cs) == Some(id)) {
        return false;
    }
    let prod = ctx.resolving_fanout_prod() as u64;
    let cap = u64::from(FUSION_SIZE_CAP);
    let size = |t: &Type| unfolded_size(&t.resolve_tvars(), FUSION_SIZE_CAP);
    ftype.args.iter().zip(ArgKey::of_formals(&ftype.args)).enumerate().any(
        |(i, (param, key))| {
            let Some(formal_pat) = g.args().get(i) else { return false };
            let param_size = size(&param.typ);
            if param_size > cap || prod.saturating_mul(param_size) > cap {
                return false;
            }
            let parts = calls.iter().map(|cs| {
                let ft = cs.ftype()?;
                let arg_typ = ft
                    .args
                    .iter()
                    .zip(ArgKey::of_formals(&ft.args))
                    .find(|(_, k)| k == &key)
                    .map(|(a, _)| &a.typ)?;
                Some(size(arg_typ))
            });
            if !parts.sum::<Option<u64>>().is_some_and(|parts| parts < param_size) {
                return false;
            }
            let mut paths: LPooled<IntMap<BindId, SmallVec<[PartStep; 4]>>> =
                LPooled::take();
            let root = SmallVec::new();
            record_pattern_paths(formal_pat, &root, &mut paths);
            if !paths.is_empty() {
                fusion::for_each_node(g.body(), &mut |n| match n.view() {
                    NodeView::Bind(b) => {
                        let mut written = false;
                        b.pattern.ids(&mut |id| written |= ctx.var_written(id));
                        if !written && let Some(p) = node_part_path(&b.node, &paths) {
                            record_pattern_paths(&b.pattern, &p, &mut paths);
                        }
                    }
                    NodeView::Select(sel) => {
                        if let Some(p) = node_part_path(&sel.arg.node, &paths) {
                            for (pat, _) in sel.arms.iter() {
                                record_pattern_paths(
                                    &pat.structure_predicate,
                                    &p,
                                    &mut paths,
                                );
                            }
                        }
                    }
                    _ => (),
                });
            }
            let mut call_paths: SmallVec<[SmallVec<[PartStep; 4]>; 8]> = SmallVec::new();
            let mut fallback_args: SmallVec<[&Node; 8]> = SmallVec::new();
            for cs in calls {
                let Some(arg_node) = cs.arg(&key) else { return false };
                match node_part_path(arg_node, &paths) {
                    Some(p) if !p.is_empty() => {
                        if call_paths
                            .iter()
                            .any(|prev| prev.starts_with(&p) || p.starts_with(prev))
                        {
                            return false;
                        }
                        call_paths.push(p);
                    }
                    Some(_) => return false,
                    None => {
                        if fallback_args.iter().any(|prev| same_arg_node(prev, arg_node))
                        {
                            return false;
                        }
                        fallback_args.push(arg_node);
                    }
                }
            }
            true
        },
    )
}

/// Fit a site's arguments to its signature: a placeholder for each
/// defaulted label it omits; a missing or unknown label, or a wrong
/// positional count, is refused.
fn fill_omitted(args: &mut ArgMap, ftype: &FnType) -> Result<()> {
    for arg in ftype.args.iter() {
        if let FnArgKind::Labeled { name, default } = &arg.kind {
            match args.entry(ArgKey::Named(name.clone())) {
                ArgEntry::Occupied(_) => (),
                ArgEntry::Vacant(e) if default.is_some() => {
                    let nop = Nop::new(arg.typ.clone());
                    e.insert(Arg::new(
                        BindId::new(),
                        Some(nop),
                        ArgStage::Placeholder,
                        NOP.clone(),
                    ));
                }
                ArgEntry::Vacant(_) => {
                    bail!("missing required argument {name}: the function is {ftype}")
                }
            }
        }
    }
    for key in args.keys() {
        if let ArgKey::Named(name) = key
            && !ftype.args.iter().any(|a| a.label() == Some(name))
        {
            bail!("unknown labeled argument {name}: the function is {ftype}")
        }
    }
    // CR claude for claude: [bug/low] The refusals of this function print `{ftype}` as
    // it is, so a result the check knows comes out as a generated variable: `let f =
    // |x: i64| {a: x, b: "s"}; f(1, 2)` says `the function is fn(x: i64) -> '_1`, where
    // a type mismatch over the same f prints `fn(x: i64) -> { a: i64, b: string }`.
    // Print the function with its generated cells at their lower bounds
    // (`bounds::at_lower_bound`), here and in the arity refusals of `Solving::call_at`.
    // Not under `PrintFlag::DerefTVars`: that would turn a generic function's `'a` into
    // `'a: unbound`. probe:
    // design/review-2026-12-26/repro/x-diagnostics-arity-names-cell.sh
    // (x-diagnostics-12)
    let required = ftype.args.iter().filter(|a| a.is_positional()).count();
    let provided = args.keys().filter(|k| matches!(k, ArgKey::Positional(_))).count();
    if provided < required {
        bail!(
            "missing required argument: expected {required} positional, received \
             {provided}: the function is {ftype}"
        )
    }
    if provided > required && ftype.vargs.is_none() {
        bail!(
            "too many positional arguments, expected {required}, received {provided}: \
             the function is {ftype}"
        )
    }
    Ok(())
}

/// A `Ref` to `arg`'s id, typed and placed by its node, else by `typ`.
fn arg_ref(ctx: &mut CompileCtx, top_id: ExprId, arg: &Arg, typ: &Type) -> Node {
    let (typ, spec) = match &arg.node {
        Some(n) => (n.typ().clone(), arg.spec.clone()),
        None => (typ.clone(), NOP.clone()),
    };
    Ref::new(ctx, arg.id, typ, top_id, spec)
}

/// What a [`Reach`] does with a binding it meets.
enum Step {
    Found,
    Into,
    Past,
}

/// A walk of the bindings a call reads, itself or through the definitions
/// they are bound to and, with `traits`, through each implementation of a
/// trait method. `step` judges a binding by the scope of the text that reads
/// it and the definition it is bound to.
struct Reach<'a, F> {
    ctx: &'a CompileCtx,
    traits: bool,
    step: F,
    seen: LPooled<IntSet<LambdaId>>,
    found: bool,
}

impl<'a, F> Reach<'a, F>
where
    F: FnMut(&ModPath, BindId, Option<&'a LambdaDef>) -> Step,
{
    fn new(ctx: &'a CompileCtx, traits: bool, step: F) -> Self {
        Self { ctx, traits, step, seen: LPooled::take(), found: false }
    }

    fn node(&mut self, from: &ModPath, node: &Node) {
        fusion::for_each_node(node, &mut |n| match n.view() {
            NodeView::Ref(r) => self.bind(from, r.id),
            NodeView::Lambda(l) => {
                if let Some(d) = l.def_value().downcast_ref::<LambdaDef>() {
                    self.def(d)
                }
            }
            _ => (),
        })
    }

    fn bind(&mut self, from: &ModPath, id: BindId) {
        if self.found {
            return;
        }
        let ctx = self.ctx;
        let def = ctx.lambda_of(id);
        match (self.step)(from, id, def) {
            Step::Found => self.found = true,
            Step::Past => (),
            Step::Into if ctx.var_written(id) => (),
            Step::Into => match def {
                Some(def) => self.def(def),
                None if self.traits => ctx.each_method(id, |id| self.bind(from, id)),
                None => (),
            },
        }
    }

    fn def(&mut self, def: &LambdaDef) {
        if !self.found && self.seen.insert(def.id) {
            let from = def.body_scope();
            let from = from.as_ref().unwrap_or(&def.scope.lexical);
            ensure_sufficient(|| def.captured_ids(&mut |id| self.bind(from, id)))
        }
    }
}

/// Whether `arg` is a lambda or a name, the arguments an instance binds its
/// function parameters to.
fn is_function_named(arg: &Node) -> bool {
    lambda_literal(arg).is_some() || matches!(arg.view(), NodeView::Ref(_))
}

/// Whether text in the scope `from` is part of the body of `def`.
fn within(from: &ModPath, def: &LambdaDef) -> bool {
    def.body_scope().is_some_and(|body| scope_is_under(from, &body))
}

/// Whether `def` leads back to itself through a definition written outside
/// it: another method of a trait, or the function around it.
fn in_outer_cycle(ctx: &CompileCtx, def: &LambdaDef) -> bool {
    let mut reach = Reach::new(ctx, true, |from, _, d| match d {
        Some(d) if d.source != def.source => Step::Into,
        Some(_) if within(from, def) => Step::Past,
        Some(_) => Step::Found,
        None => Step::Into,
    });
    reach.def(def);
    reach.found
}

impl CallSite {
    /// Fusion blocker when this site was left dynamic by a static-instantiation
    /// cap.
    pub(crate) fn capped_blocker(&self) -> Option<fusion::FusionBlocker> {
        let capped = self.capped?;
        let reason = match capped {
            Capped::StmtLimit => "per-statement static instance cap",
            Capped::Recursion | Capped::Nest => "static re-entry cap",
        };
        Some(fusion::FusionBlocker {
            spec: (*self.spec).clone(),
            reason: format_compact!(
                "emit_clif: call `{}` hit the {reason} and was \
                 left dynamic, so it dispatches at run time",
                self.spec.kind
            ),
        })
    }

    /// Build the site's argument references for `f`, compiling the
    /// defaults it omits.
    pub(super) fn prepare_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
        kept: KeptImpls<'_>,
    ) -> Result<()> {
        let mut flags = flags;
        flags.remove(CFlag::WarnUnhandled);
        self.clear_prepared_bind(ctx);
        let sig = f.sig();
        let formals = sig.args.iter().zip(f.argspec.iter());
        for ((farg, argspec), key) in formals.zip(ArgKey::of_formals(&sig.args)) {
            if let Some(arg) = self.args.get(&key) {
                let r = arg_ref(ctx, self.top_id, arg, &farg.typ);
                self.arg_refs.push(r);
                continue;
            }
            let ArgKey::Named(name) = &key else { bail!("missing required {key}") };
            if !farg.kind.has_default() {
                bail!("BUG: in bind missing required argument {name}")
            }
            let Some(expr) = argspec.kind.default() else {
                bail!("expected default value")
            };
            let default_node = self.checked_default(
                ctx,
                flags,
                scope,
                f,
                name,
                expr,
                self.ftype.as_deref(),
                kept,
            )?;
            let typ = default_node.typ().clone();
            let id = BindId::new();
            let spec = TArc::new(default_node.spec().clone());
            self.arg_refs.push(Ref::new(ctx, id, typ, self.top_id, spec.clone()));
            self.args
                .insert(key, Arg::new(id, Some(default_node), ArgStage::Compiled, spec));
        }
        if sig.vargs.is_some() {
            let positional = sig.args.iter().filter(|a| a.is_positional()).count();
            for key in ArgKey::variadic(positional) {
                let Some(arg) = self.args.get(&key) else { break };
                let r = arg_ref(ctx, self.top_id, arg, &Type::Bottom);
                self.arg_refs.push(r);
            }
        }
        Ok(())
    }

    /// `f`'s default for the labeled argument `name` as this site sees it,
    /// compiled in `f`'s environment under the site's error handlers.
    #[allow(clippy::too_many_arguments)]
    fn checked_default(
        &self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        f: &LambdaDef,
        name: &ArcStr,
        expr: &Expr,
        site: Option<&FnType>,
        kept: KeptImpls<'_>,
    ) -> Result<Node> {
        let entered = ctx.enter_default(f.id, name);
        let node =
            checked_default(ctx, flags, scope, self.top_id, f, name, expr, site, kept);
        if entered {
            ctx.leave_default(f.id, name)
        }
        node
    }

    /// The signature this site's instance of `f` runs with where the
    /// site's `view` lists other parameters than `f`'s (`None`: the view):
    /// a call's copy of `f`'s fitted to it, each label the view hides
    /// holding the default this site compiled for it and the defaults of
    /// the functions that default holds.
    pub(super) fn instance_signature(
        &self,
        ctx: &mut CompileCtx,
        view: &FnType,
        f: &LambdaDef,
    ) -> Result<Option<FnType>> {
        // an argument that is no value says nothing of its parameter: the
        // definition's own type for it stands, which a collection's
        // callback is built from
        let sig = f.sig();
        let silent = view
            .args
            .iter()
            .any(|a| matches!(a.typ, Type::Bottom) || a.typ.is_settled_bottom());
        if same_parameters(view, sig) && !silent {
            return Ok(None);
        }
        let fitted = crate::node::lambda::fit_callee(ctx, view, sig)?;
        let mut flags = self.flags;
        flags.remove(CFlag::WarnUnhandled);
        for farg in fitted.args.iter() {
            let Some(name) = farg.label() else { continue };
            if view.args.iter().any(|a| a.label() == Some(name)) {
                continue;
            }
            if let Some(node) = self
                .args
                .get(&ArgKey::Named(name.clone()))
                .filter(|a| a.stage.is_default())
                .and_then(|a| a.node.as_ref())
            {
                wrap!(node, farg.typ.check_contains(&ctx.env, node.typ()))?;
            }
        }
        Ok(Some(fitted))
    }

    fn init_prepared_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        f: &LambdaDef,
        mode: BindMode<'_>,
    ) -> Result<Box<dyn Apply>> {
        f.instantiate(scope, ctx, &mut self.arg_refs, mode, self.top_id)
    }

    /// Elaborate the omitted defaults in `env`, their definition's.
    pub(super) fn typecheck_static_defaults(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        kept: KeptImpls<'_>,
    ) -> Result<()> {
        let mut env = def.env.called_in(&self.scope.load);
        kept.apply(ctx, &mut env);
        ctx.with_restored(env, |ctx| {
            for (key, arg) in self.args.iter_mut() {
                if arg.stage.is_default()
                    && let Some(node) = arg.node.as_mut()
                {
                    let label = match key {
                        ArgKey::Named(name) => Some(name),
                        _ => None,
                    };
                    let entered = label.filter(|l| ctx.enter_default(def.id, l));
                    let res = wrap!(node, node.typecheck1(ctx));
                    if let Some(l) = entered {
                        ctx.leave_default(def.id, l)
                    }
                    res?;
                }
            }
            Ok(())
        })
    }

    fn instance_ftype(&self) -> Option<FnType> {
        self.callee.apply().map(|apply| apply.typ().resolve_tvars())
    }

    /// Re-read the bound instance's resolved ftype into `static_target`.
    /// `None` when no apply is bound.
    fn refresh_static_ftype(&mut self) -> Option<FnType> {
        let ftype = self.instance_ftype()?;
        if let Some(target) = &mut self.static_target {
            target.ftype = TypArc::new(ftype.clone());
        }
        Some(ftype)
    }

    /// The resolution half of `typecheck1`, run under the caller's cell
    /// protection so it unwinds on every error path.
    fn typecheck1_resolve(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        if let Some(lowered) = self.try_static_resolve(ctx)? {
            return Ok(Some(lowered));
        }
        self.refresh_static_ftype();
        Ok(None)
    }

    fn setup_static_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
    ) -> Result<(Box<dyn Apply>, FnType)> {
        let _profile = profile::phase(Phase::StaticBind);
        self.prepare_bind(ctx, scope, flags, f, KeptImpls::Current)?;
        if self.ftype.is_none() {
            bail!("statically resolving an untyped call site: {}", self.spec)
        }
        let site_ftype = self.ftype.as_ref().unwrap().resolve_tvars();
        let (instance_ftype, fitted) =
            match self.instance_signature(ctx, &site_ftype, f)? {
                Some(fitted) => (fitted.resolve_tvars(), true),
                None => (site_ftype, false),
            };
        // a call through a read of a generic binding is an instance of the
        // copy the read took, as the check fixed it
        let copies = self.copies.clone().filter(|_| !fitted);
        let apply = self.init_prepared_bind(
            ctx,
            scope,
            f,
            BindMode::Static { instance: &instance_ftype, copies: copies.as_ref() },
        )?;
        let instance_ftype = apply.typ().as_ref().clone();

        Ok((apply, instance_ftype))
    }

    /// Pre-bind this CallSite to a statically known `LambdaDef` at compile
    /// time, replacing the lazy bind `update()` would run. Idempotent.
    pub fn resolve_static(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
    ) -> Result<()> {
        if matches!(self.callee, Callee::Static { .. }) || self.static_target.is_some() {
            return Ok(());
        }
        // a site its own omitted default's elaboration reaches stays
        // dynamic: elaborating it would elaborate that default again
        let labels = self.omitted_labels(def);
        if labels.iter().any(|l| ctx.default_in_check(def.id, l)) {
            return Ok(());
        }
        self.resolve_static_entered(ctx, def)
    }

    /// [`Self::resolve_static`] outside the checks of its omitted
    /// defaults.
    fn resolve_static_entered(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
    ) -> Result<()> {
        // A site reached while an instantiation with the same fn-arg
        // identity and parameter types is resolving is a self-call and
        // shares that instance; distinct parameter types bind statically up
        // to the reentry depth cap, falling back to a lazy dynamic edge past
        // the cap.
        let identity = self.fn_arg_identity(ctx);
        let ftype = self.ftype.as_deref();
        let leads_back = |over: &dyn Fn(ExprId) -> bool| self.leads_back(ctx, over);
        match ctx.resolving(def.id, def.source, &identity, ftype, leads_back) {
            crate::ResolvingMatch::Same(active) => {
                let scope = self.scope.clone();
                self.prepare_bind(ctx, &scope, self.flags, def, KeptImpls::Current)?;
                self.typecheck_static_defaults(ctx, def, KeptImpls::Current)?;
                if self.ftype.is_none() {
                    bail!("statically resolving an untyped call site: {}", self.spec)
                }
                self.static_target = Some(StaticCallTarget {
                    definition: def.id,
                    instance: active.instance,
                    ftype: TypArc::new(active.ftype.resolve_tvars()),
                });
                return Ok(());
            }
            crate::ResolvingMatch::DepthCap => {
                self.capped =
                    Some(match def.is_collection() && self.leads_back(ctx, |_| true) {
                        true => Capped::Recursion,
                        false => Capped::Nest,
                    });
                return Ok(());
            }
            crate::ResolvingMatch::None => (),
        }
        if !def.is_builtin() && ctx.stmt_capped() {
            self.capped = Some(Capped::StmtLimit);
            return Ok(());
        }
        let p = profile::phase(Phase::TaskFork);
        let mut task = if !def.is_builtin() {
            ctx.fork_static_bind()
        } else {
            ctx.fork_preserving_budget()
        };
        drop(p);
        let res = self.bind_instance(&mut task, def, identity);
        let _p = profile::phase(Phase::TaskJoin);
        if res.is_ok() {
            ctx.join(task);
        } else {
            ctx.join_deferred(task);
        }
        res
    }

    /// The labels of `def` with a default this site does not pass.
    pub(crate) fn omitted_labels(&self, def: &LambdaDef) -> SmallVec<[ArcStr; 2]> {
        def.sig()
            .args
            .iter()
            .zip(def.argspec.iter())
            .filter_map(|(farg, spec)| {
                let name = farg.label()?;
                spec.kind.default()?;
                match self.args.get(&ArgKey::Named(name.clone())) {
                    Some(a) if !a.stage.is_default() => None,
                    _ => Some(name.clone()),
                }
            })
            .collect()
    }

    /// Build and check this site's instance of `def`, whose fn-arg
    /// identity is `identity`, in the compile task `ctx`.
    fn bind_instance(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        identity: FnArgIdentity,
    ) -> Result<()> {
        let scope = self.scope.clone();
        let context =
            |spec: &Expr| format_compact!("in the instance of {spec} at this call site");
        let (instance, param_binds, typecheck0, resolved_ftype) = bounds::scoped(|| {
            let zmark = crate::ZonkMark::begin(ctx);
            let (apply, instance_ftype) = match self
                .setup_static_bind(ctx, &scope, self.flags, def)
                .with_context(|| context(&self.spec))
                .inspect_err(bounds::freeze_err)
            {
                Ok(v) => v,
                Err(e) => {
                    zmark.discard(ctx);
                    return Err(e);
                }
            };
            let instance = match apply.view() {
                ApplyView::Lambda(g) => Some(g.instance_id()),
                ApplyView::BuiltIn(_) | ApplyView::Opaque => None,
            };
            if let Some(instance) = instance {
                self.static_target = Some(StaticCallTarget {
                    definition: def.id,
                    instance,
                    ftype: TypArc::new(instance_ftype.clone()),
                });
            }
            self.set_callee(Callee::to_static(apply, true));
            // a static bind's defaults run from its first update
            for arg in self.args.values_mut() {
                if arg.stage == ArgStage::Compiled {
                    arg.stage = ArgStage::Running;
                }
            }
            // Fn-typed args are registered under the instance's param
            // BindIds for the whole body typecheck (`register_fn_params`).
            let param_binds = {
                let apply =
                    self.callee.apply().expect("static callee must have an apply");
                self.register_fn_params(ctx, apply, &instance_ftype, def.source, true)
            };
            param_binds.held.iter().for_each(|id| self.record_resolved_callee(*id));
            let is_first = instance.is_none_or(|instance| {
                ctx.push_resolving(
                    def.id,
                    def.source,
                    ResolvingLambda {
                        instance,
                        ftype: instance_ftype.clone(),
                        identity: identity.clone(),
                    },
                )
            });
            let typecheck0 = {
                let (callee, arg_refs) = (&mut self.callee, &mut self.arg_refs);
                callee
                    .apply_mut()
                    .expect("static callee must have an apply")
                    .typecheck0(ctx, arg_refs)
            }
            .with_context(|| context(&self.spec));
            let mut resolved_ftype =
                self.refresh_static_ftype().expect("static callee must have an apply");
            match &typecheck0 {
                Ok(()) => {
                    let mut memo = crate::typ::ZonkMemo::input_end();
                    if let Some(apply) = self.callee.apply_mut() {
                        apply.zonk_types(&mut memo);
                    }
                    if let Some(ft) = &mut self.ftype
                        && let Some(z) = ft.zonk_with(&mut memo)
                    {
                        *ft = TypArc::new(z);
                    }
                    if let Some(st) = &mut self.static_target
                        && let Some(z) = st.ftype.zonk_with(&mut memo)
                    {
                        st.ftype = TypArc::new(z);
                    }
                    if let Some(z) = resolved_ftype.zonk_with(&mut memo) {
                        resolved_ftype = z;
                    }
                    if let Some(instance) = instance {
                        let (fanout, nest_fanout) =
                            self.callee.apply().map_or((1, 1), |apply| {
                                body_call_fanout(
                                    ctx,
                                    apply,
                                    &self.args,
                                    def.source,
                                    &resolved_ftype,
                                    is_first,
                                )
                            });
                        ctx.update_resolving_ftype(
                            def.id,
                            instance,
                            resolved_ftype.clone(),
                            fanout,
                            nest_fanout,
                        );
                    }
                    for (_, a) in self.args.iter_mut() {
                        if let Some(n) = &mut a.node {
                            n.zonk(&mut memo);
                        }
                    }
                    for r in self.arg_refs.iter_mut() {
                        r.zonk(&mut memo);
                    }
                    zmark.zonk(ctx, &mut memo);
                }
                Err(e) => {
                    bounds::freeze_err(e);
                    zmark.discard(ctx);
                }
            }
            Ok::<_, anyhow::Error>((instance, param_binds, typecheck0, resolved_ftype))
        })?;
        let res = typecheck0
            .and_then(|()| self.typecheck_static_defaults(ctx, def, KeptImpls::Current))
            .and_then(|()| {
                self.callee
                    .apply_mut()
                    .expect("static callee must have an apply")
                    .typecheck1(ctx, &mut [], &resolved_ftype)
                    .with_context(|| {
                        format!("in the instance of {} at this call site", self.spec)
                    })
            });
        if res.is_ok() {
            self.refresh_static_ftype().expect("static callee must have an apply");
            if let Callee::Static { apply, .. } = &self.callee {
                if let ApplyView::Lambda(g) = apply.view() {
                    profile::instance_signature(g.instance_id(), g.typ(), || {
                        Some(
                            ahash::RandomState::with_seeds(0, 0, 0, 0)
                                .hash_one(&identity),
                        )
                    });
                }
            }
        }
        Self::unregister_fn_params(ctx, param_binds, res.is_ok());
        if let Some(instance) = instance {
            ctx.pop_resolving(def.id, instance);
        }
        res
    }

    /// Pre-bind this site when its function expression resolves to one
    /// known `LambdaDef` (a `Ref` to a non-`<-`-target lambda binding, or a
    /// lambda literal), or dispatch a trait method by its self type.
    /// No-op for dynamic call sites.
    fn try_static_resolve(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        if self.is_fresh() || matches!(self.callee, Callee::Static { .. }) {
            return Ok(None);
        }
        let (target, static_ref_id): (Option<Value>, Option<BindId>) =
            match self.fnode.view() {
                NodeView::Ref(r) => {
                    if dbgenv::gxdbg_resolve() {
                        eprintln!(
                            "RESOLVE {} id={:?} unstable={} b2l={}",
                            self.spec,
                            r.id,
                            ctx.var_written(r.id),
                            ctx.bind_to_lambda.contains_key(&r.id),
                        );
                    }
                    if ctx.var_written(r.id) {
                        (None, None)
                    } else {
                        let id = r.id;
                        (ctx.bind_to_lambda.get(&id).cloned(), Some(id))
                    }
                }
                NodeView::Lambda(l) => (Some(l.def_value().clone()), None),
                // an embedder's callable calls the lambda value it was given
                NodeView::Constant(c) => (Some(c.value.clone()), None),
                _ => (None, None),
            };
        let fv = match target {
            Some(fv) => fv,
            None => {
                if let NodeView::Ref(r) = self.fnode.view()
                    && let Some(tm) = ctx.env.trait_methods.get(&r.id).copied()
                {
                    return self.resolve_trait_call(ctx, tm);
                }
                return Ok(None);
            }
        };
        let Some(def) = fv.downcast_ref::<LambdaDef>() else {
            return Ok(None);
        };
        if def.is_collection()
            && crate::node::in_runtime_bind()
            && self.can_defer_collection(ctx)
        {
            return Ok(None);
        }
        self.record_resolved_def(static_ref_id, def);
        self.resolve_static(ctx, def).map(|()| None)
    }

    /// Whether this static collection call is independent of the enclosing
    /// bind's transient resolution state (`fn_param_args` and
    /// `resolving_lambdas`), so leaving it unbound until fusion or first
    /// dispatch produces the same static resolution if fusion later needs it.
    fn can_defer_collection(&self, ctx: &CompileCtx) -> bool {
        let mut reach = Reach::new(ctx, false, |_, id, def| {
            let transient = ctx.fn_param_args.contains_key(&id)
                || def.is_some_and(|d| {
                    ctx.is_resolving_def(d.id)
                        || *d.recursion.lock() != RecursionKind::NotRecursive
                });
            if transient { Step::Found } else { Step::Into }
        });
        reach.node(&self.scope.lexical, &self.fnode);
        for n in self.args.values().filter_map(|a| a.node.as_ref()) {
            reach.node(&self.scope.lexical, n)
        }
        !reach.found
    }

    /// Whether this call reaches any definition currently resolving, including
    /// written nests that re-enter an enclosing HOF from outside its own body.
    fn reaches_resolving(&self, ctx: &CompileCtx) -> bool {
        let mut reach = Reach::new(ctx, true, |_, id, def| {
            let Some(def) = def else { return Step::Into };
            if ctx.var_written(id) {
                Step::Past
            } else if ctx.is_resolving_source(def.source) {
                Step::Found
            } else {
                Step::Into
            }
        });
        reach.node(&self.scope.lexical, &self.fnode);
        let args = self.args.values().filter_map(|a| a.node.as_ref());
        for f in args.filter(|n| is_function_named(n)) {
            reach.node(&self.scope.lexical, f);
        }
        reach.found
    }

    /// Whether this call leads back into a definition being resolved whose
    /// source `counts`: by a name written in that definition's own body, by a
    /// function parameter bound to it once it was being resolved, or by a cycle of
    /// definitions. Any other name is a nest's, and each level of one uses it up.
    fn leads_back(&self, ctx: &CompileCtx, counts: impl Fn(ExprId) -> bool) -> bool {
        let resolving = ctx.resolving_defs();
        let mut outside: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
        let mut walked = 0;
        let mut entered: Option<&LambdaDef> = None;
        loop {
            let mut reach = Reach::new(ctx, true, |from, id, def| {
                let Some(def) = def else { return Step::Into };
                if ctx.var_written(id) || entered.is_some_and(|e| e.source == def.source)
                {
                    return Step::Past;
                }
                if ctx.fn_forward_resolutions.contains_key(&id) {
                    if !resolving.iter().any(|d| d.id == def.id) {
                        return Step::Into;
                    }
                    let scope = ctx.env.by_id.get(&id).map(|b| &b.scope);
                    let holder = resolving
                        .iter()
                        .position(|d| scope.is_some_and(|scope| within(scope, d)));
                    let since = &resolving[holder.unwrap_or(0)..];
                    if since.iter().any(|d| d.id == def.id) {
                        return if counts(def.source) { Step::Found } else { Step::Past };
                    }
                }
                if !resolving.iter().any(|d| d.source == def.source) {
                    return Step::Into;
                }
                if within(from, def) || in_outer_cycle(ctx, def) {
                    return if counts(def.source) { Step::Found } else { Step::Past };
                }
                if !outside.iter().any(|d| d.source == def.source) {
                    outside.push(def)
                }
                Step::Past
            });
            match entered {
                Some(def) => reach.def(def),
                None => {
                    reach.node(&self.scope.lexical, &self.fnode);
                    let args = self.args.values().filter_map(|a| a.node.as_ref());
                    for f in args.filter(|n| is_function_named(n)) {
                        reach.node(&self.scope.lexical, f)
                    }
                }
            }
            if reach.found {
                return true;
            }
            let Some(def) = outside.get(walked) else { return false };
            entered = Some(*def);
            walked += 1;
        }
    }

    /// The `LambdaDef` value of a collection call that
    /// [`Self::try_static_resolve`] deferred during a run-time bind, if this
    /// site is still unbound and its function resolves to one.
    pub(crate) fn deferred_collection(&self, ctx: &CompileCtx) -> Option<Value> {
        if self.is_fresh() || !matches!(self.callee, Callee::DynamicUnbound) {
            return None;
        }
        let fv = match self.fnode.view() {
            NodeView::Ref(r) if !ctx.var_written(r.id) => {
                ctx.bind_to_lambda.get(&r.id)?.clone()
            }
            NodeView::Lambda(l) => l.def_value().clone(),
            NodeView::Constant(c) => c.value.clone(),
            _ => return None,
        };
        fv.downcast_ref::<LambdaDef>().is_some_and(LambdaDef::is_collection).then_some(fv)
    }

    /// Statically resolve a deferred collection call so fusion can inspect
    /// and inline its loop. The next level of a recursion the re-entry cap
    /// stopped is a run-time bind's: here it would start the count again.
    pub(crate) fn resolve_deferred_collection(
        &mut self,
        ctx: &mut CompileCtx,
    ) -> Result<()> {
        if matches!(self.capped, Some(Capped::Recursion | Capped::StmtLimit)) {
            return Ok(());
        }
        let Some(fv) = self.deferred_collection(ctx) else {
            return Ok(());
        };
        let Some(def) = fv.downcast_ref::<LambdaDef>() else {
            return Ok(());
        };
        let static_id = match self.fnode.view() {
            NodeView::Ref(r) => Some(r.id),
            _ => None,
        };
        self.record_resolved_def(static_id, def);
        let names = ctx.pending_names.len();
        let _level = AtLevel::enter(Level::TOP);
        let res = self.resolve_static(ctx, def);
        ctx.pending_names.truncate(names);
        res?;
        if self.callee.apply().is_some() {
            self.capped = None;
        }
        if let Some(ApplyView::Lambda(g)) = self.resolved_apply() {
            let self_bind = match self.fnode.view() {
                NodeView::Ref(r) => Some(r.id),
                _ => None,
            };
            let due = analysis::analyze_bound_callee(g, self_bind, ctx);
            if due.checking() {
                record_deferred_tail_loops(due);
            }
        }
        Ok(())
    }

    /// This site's instantiation identity ([`FnArgIdentity`]): per
    /// written argument, the source lambda it resolves to (a literal is
    /// its own source; a `Ref` goes through `bind_to_lambda`; a `<-`
    /// target is dynamic). A default is the definition's, not the site's,
    /// so it is left out wherever the bind has got to.
    pub(super) fn fn_arg_identity(&self, ctx: &CompileCtx) -> FnArgIdentity {
        let def_id = |def: &LambdaDef| -> (ExprId, u64) {
            (def.source, fn_def_fingerprint(def, ctx))
        };
        let mut identity: FnArgIdentity = self
            .args
            .iter()
            .filter(|(_, arg)| !arg.stage.is_default())
            .filter_map(|(key, arg)| {
                let source = arg.node.as_ref().and_then(|node| match node.view() {
                    _ if let Some(l) = lambda_literal(node) => {
                        l.def_value().downcast_ref::<LambdaDef>().map(def_id)
                    }
                    NodeView::Ref(r) if !ctx.var_written(r.id) => ctx
                        .bind_to_lambda
                        .get(&r.id)
                        .and_then(|fv| fv.downcast_ref::<LambdaDef>())
                        .map(def_id),
                    _ => None,
                });
                source.map(|s| (key.clone(), Some(s)))
            })
            .collect();
        identity.sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
        identity
    }

    /// Register this site's statically known fn-typed args under the
    /// param BindIds of `apply`, its instance of `source`. Held for the whole
    /// body typecheck so calls to and captures of a fn parameter resolve
    /// in one pass. An arg that is an enclosing instance's formal, whose
    /// check has ended, passes on only the definition forwarded to it
    /// (`fn_forward_resolutions`, which the instance's delete drops): the
    /// analysis judges the calls through it by that definition, and they
    /// stay dynamic.
    pub(super) fn register_fn_params(
        &self,
        ctx: &mut CompileCtx,
        apply: &dyn Apply,
        ftype: &FnType,
        source: ExprId,
        collect_held: bool,
    ) -> FnParams {
        let mut params = FnParams::default();
        let ApplyView::Lambda(g) = apply.view() else {
            return params;
        };
        let formals =
            ftype.args.iter().zip(g.args()).zip(ArgKey::of_formals(&ftype.args));
        for (i, ((farg, pat), key)) in formals.enumerate() {
            let Some(id) = pat.single_bind_id() else { continue };
            let k = (source, i as u32);
            params.formals.push((k, ctx.instance_fn_params.insert(k, id)));
            if !farg.typ.is_function(&ctx.env) {
                continue;
            }
            let param_binds = &mut params.binds;
            let Some(arg) = self.args.get(&key) else { continue };
            ctx.fn_param_args.insert(id, arg.spec.clone());
            params.args.push(id);
            let Some(arg_node) = self.arg(&key) else { continue };
            match arg_node.view() {
                _ if let Some(l) = lambda_literal(arg_node) => {
                    let fv = l.def_value().clone();
                    if let Some(def) = fv.downcast_ref::<LambdaDef>() {
                        ctx.fn_forward_resolutions.insert(id, def.id);
                    }
                    ctx.bind_to_lambda.insert(id, fv);
                    param_binds.push(id);
                }
                NodeView::Ref(r) => {
                    if ctx.var_written(r.id) {
                        continue;
                    }
                    if let Some(fv) = ctx.bind_to_lambda.get(&r.id).cloned() {
                        if collect_held {
                            params.held.push(r.id);
                            if let Some(def) = fv.downcast_ref::<LambdaDef>()
                                && let Some(def_id) = def.bind_id()
                            {
                                params.held.push(def_id);
                            }
                        }
                        if let Some(def) = fv.downcast_ref::<LambdaDef>() {
                            ctx.fn_forward_resolutions.insert(id, def.id);
                        }
                        ctx.bind_to_lambda.insert(id, fv);
                        param_binds.push(id);
                    } else if let Some(lid) =
                        ctx.fn_forward_resolutions.get(&r.id).copied()
                    {
                        ctx.fn_forward_resolutions.insert(id, lid);
                    }
                }
                _ => {}
            }
        }
        params
    }

    /// Undo [`Self::register_fn_params`]; on success (`keep_binds`), non-rebound
    /// fn-param entries stay in `bind_to_lambda` until `GXLambda::delete`, while
    /// `fn_forward_resolutions` stays for the kernel cache fingerprint.
    pub(super) fn unregister_fn_params(
        ctx: &mut CompileCtx,
        mut params: FnParams,
        keep_binds: bool,
    ) {
        if !keep_binds {
            if !params.binds.is_empty() {
                ctx.clear_fingerprints();
            }
            for id in params.binds.drain(..) {
                ctx.bind_to_lambda.remove(&id);
            }
        } else {
            params.binds.clear();
        }
        for id in params.args.drain(..) {
            ctx.fn_param_args.remove(&id);
        }
        for (k, prev) in params.formals.drain(..).rev() {
            match prev {
                Some(id) => ctx.instance_fn_params.insert(k, id),
                None => ctx.instance_fn_params.remove(&k),
            };
        }
    }

    /// Where the callee is a method of a trait whose `self` is a
    /// constructor (`self<'a>`): its name, the method as each
    /// implementation types it, and which positional argument is the
    /// receiver.
    fn constructor_method(
        &self,
        ctx: &CompileCtx,
    ) -> Option<(TraitMethodRef, ArcStr, TypSlice<Type>, usize)> {
        let NodeView::Ref(r) = self.fnode.view() else { return None };
        let method = *ctx.env.trait_methods.get(&r.id)?;
        let def = ctx.env.trait_def(method.trait_id).filter(|d| d.hole)?;
        let m = def.methods.get(method.index)?;
        let sig = Type::Fn(m.typ.clone());
        let impls = ctx.env.impls_of(def.id);
        let typings = impls
            .iter()
            .flat_map(|l| l.iter())
            .map(|im| bounds::method_typing(&sig, &im.target));
        // last, as the trait declares it: a receiver whose constructor is
        // a variable held to the trait is any implementor's
        let typings = typings.chain(std::iter::once(sig.clone()));
        let before = &m.typ.args[..m.self_index.unwrap_or(0)];
        let receiver = before.iter().filter(|a| a.is_positional()).count();
        let name = format_compact!("{}::{}", def.name, m.name);
        Some((method, name.as_str().into(), typings.collect(), receiver))
    }

    /// The copy of a generic binding's scheme this site's function read
    /// took, which the check fixed ([`CallSite::copies`]).
    pub(crate) fn copies(&self) -> Option<&AHashMap<usize, Type>> {
        self.copies.as_deref()
    }

    /// The positional index of the slot callback when this call targets a
    /// collection intrinsic directly (`Map` -> 1, `Fold` -> 2).
    fn collection_callback_pos(&self, ctx: &CompileCtx) -> Option<usize> {
        let NodeView::Ref(r) = self.fnode.view() else { return None };
        if ctx.var_written(r.id) {
            return None;
        }
        let def = ctx.bind_to_lambda.get(&r.id)?.downcast_ref::<LambdaDef>()?;
        match &def.origin {
            DefOrigin::Source { kind: DefKind::Collection(intrinsic), .. } => {
                match intrinsic {
                    CollectionIntrinsic::Map(_, _) => Some(1),
                    CollectionIntrinsic::Fold(_) => Some(2),
                }
            }
            _ => None,
        }
    }

    /// The check by bounds: each written argument is checked in the order
    /// written, then fits its parameter where the callee's type is decided
    /// here; a callee that is not is used as a function of these
    /// arguments, or waits as a call for the type that reaches it.
    /// `in_program`: the call is the program's, not one the build makes,
    /// which no catch it could be warned of covers.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx, in_program: bool) -> Result<()> {
        let cb_pos = self.collection_callback_pos(ctx);
        let mut source_non_const = false;
        let mut args: SmallVec<[bounds::Arg; 4]> = SmallVec::new();
        for (key, arg) in self.args.iter_mut() {
            let (ArgStage::Given, Some(n)) = (arg.stage, arg.node.as_mut()) else {
                continue;
            };
            let checked = if source_non_const
                && cb_pos.is_some_and(|p| *key == ArgKey::Positional(p))
                && let Some(id) = lambda_expr_id(n)
            {
                crate::node::select::with_slot_callback(id, || n.typecheck0(ctx))
            } else {
                n.typecheck0(ctx)
            };
            wrap!(n, checked)?;
            if cb_pos.is_some() && *key == ArgKey::Positional(0) {
                source_non_const = !source_is_constant(ctx, n);
            }
            let label = match key {
                ArgKey::Named(name) => Some(name.clone()),
                ArgKey::Positional(_) => None,
            };
            args.push((label, n.typ().clone()))
        }
        // a builtin may ask more of its arguments than its signature says
        if let Some(check) = static_builtin(ctx, self).and_then(|n| ctx.builtin_check(n))
        {
            let types: SmallVec<[Type; 4]> =
                args.iter().map(|(_, t)| t.clone()).collect();
            check(&ctx.env, &types).map_err(|e| e.at(&*self.spec))?
        }
        let handler = self.scope.dynamic.handler();
        // what the site uses its callee as: a function of the arguments
        // written. Where the callee's own type is not decided here it is
        // the site's signature, which the bind fits the callee to.
        let used = |throws: Type| FnType {
            args: TypSlice::from_iter(args.iter().map(|(label, typ)| FnArgType {
                kind: match label {
                    Some(name) => {
                        FnArgKind::Labeled { name: name.clone(), default: None }
                    }
                    None => FnArgKind::Positional { name: None },
                },
                typ: typ.clone(),
            })),
            vargs: None,
            rtype: self.rtype.clone(),
            throws,
            explicit_throws: false,
            quantifiers: TArc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: Default::default(),
        };
        let raised = handler
            .as_ref()
            .and_then(|h| crate::node::error::handler_target_type(&ctx.env, h))
            .unwrap_or_else(Type::empty_tvar);
        if let Some((method, name, typings, receiver)) = self.constructor_method(ctx) {
            // the receiver's type says which implementation types the call
            let positional = args.iter().enumerate().filter(|(_, a)| a.0.is_none());
            let Some((at, of)) = positional.map(|(i, a)| (i, a.1.clone())).nth(receiver)
            else {
                bailat!(self.spec, "{name} is called without its receiver")
            };
            if self.ftype.is_none() {
                self.ftype = Some(TypArc::new(used(raised.clone())))
            }
            let call = Use::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args: args.clone(),
                out: self.rtype.clone(),
                throws: raised.clone(),
                level: current_level(),
            };
            wrap!(self, solving(|s| s.watch(&ctx.env, &of, call)))?;
            if handler.is_none()
                && in_program
                && self.flags.contains(CFlag::WarnUnhandled)
            {
                ctx.pending_names.push(crate::Pending::Raise {
                    raised,
                    at: (*self.spec).clone(),
                    callee: Some(self.fnode.spec().clone()),
                    flags: self.flags,
                })
            }
            return Ok(());
        }
        // a callee written in place (a lambda, a block that gives one) is
        // its definition's scheme: the call is one use of it, as a call by
        // name is, and takes what the definition left to its instances
        let callee = bounds::instantiate(self.fnode.typ(), current_level());
        match &callee.with_deref(|t| t.cloned()) {
            Some(Type::Fn(ft)) => {
                if self.ftype.is_none() {
                    fill_omitted(&mut self.args, ft)?;
                    self.ftype = Some(ft.clone())
                }
                // a refused argument is placed at what the call passed
                let given: SmallVec<[&Expr; 4]> = self
                    .args
                    .iter()
                    .filter_map(|(_, a)| match (a.stage, a.node.as_ref()) {
                        (ArgStage::Given, Some(n)) => Some(n.spec()),
                        _ => None,
                    })
                    .collect();
                let mut at = |i: usize, e: anyhow::Error| match given.get(i) {
                    Some(spec) => e.at(spec),
                    None => e,
                };
                wrap!(
                    self,
                    solving(|s| s.call_at(&ctx.env, ft, &args, &self.rtype, &mut at))
                )?;
                match handler {
                    Some(h) => wrap!(self, join_raised(&ctx.env, &h, &ft.throws)),
                    None => {
                        if in_program && self.flags.contains(CFlag::WarnUnhandled) {
                            ctx.pending_names.push(crate::Pending::Raise {
                                raised: ft.throws.clone(),
                                at: (*self.spec).clone(),
                                callee: Some(self.fnode.spec().clone()),
                                flags: self.flags,
                            })
                        }
                        Ok(())
                    }
                }
            }
            // a callee nothing has reached (a parameter) takes its type from
            // the call, where a function type can say it
            None if args.iter().all(|(label, _)| label.is_none())
                && !bounds::reached(&callee)
                && !ctx.def_gate_params.is_empty()
                && (matches!(
                    self.fnode.view(),
                    NodeView::Ref(r) if ctx.def_gate_params.contains_key(&r.id)
                ) || bounds::fed_by_any(&callee, |addr| {
                    ctx.def_gate_params.keys().any(|id| {
                        ctx.env.by_id.get(id).is_some_and(|b| match &b.typ {
                            Type::TVar(v) => v.cell_addr() == addr,
                            _ => false,
                        })
                    })
                })) =>
            {
                let used = TypArc::new(used(raised));
                if self.ftype.is_none() {
                    self.ftype = Some(used.clone())
                }
                wrap!(self, Type::Fn(used).check_contains(&ctx.env, &callee))
            }
            // every function that reaches the callee is called as written
            _ => {
                if self.ftype.is_none() {
                    self.ftype = Some(TypArc::new(used(raised.clone())))
                }
                let call = Use::Call { args, out: self.rtype.clone(), throws: raised };
                wrap!(self, solving(|s| s.watch(&ctx.env, &callee, call)))
            }
        }
    }

    pub(crate) fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        // a call the build makes (a collection's callback, a lowering) is
        // checked as a program's are, in a check of its own
        let mut check = bounds::Check::begin_elaboration();
        let began = check.began();
        let zmark = began.then(|| crate::ZonkMark::begin(ctx));
        self.note_kept_view(ctx);
        let checked = (|| -> Result<()> {
            if self.constructor_method(ctx).is_none() {
                if let Some(r) = self.fnode.downcast_mut::<Ref>() {
                    self.copies = wrap!(self.fnode, r.copy_scheme(ctx))?.map(|m| {
                        share_copies(
                            m.into_iter().map(|(a, v)| (a, Type::TVar(v))).collect(),
                        )
                    });
                }
                wrap!(self.fnode, self.fnode.typecheck0(ctx))?;
            } else if let Some(r) = self.fnode.downcast_mut::<Ref>() {
                r.set_dispatcher_typ(ctx);
            }
            self.check_by_bounds(ctx, !began)?;
            check.end(&ctx.env)
        })();
        match checked {
            Ok(()) => {
                if let Some(zmark) = zmark {
                    let mut memo = crate::typ::ZonkMemo::input_end();
                    self.rtype.zonk(&mut memo);
                    if let Some(ft) = &mut self.ftype
                        && let Some(z) = ft.zonk_with(&mut memo)
                    {
                        *ft = TypArc::new(z);
                    }
                    if let Some(copies) = &mut self.copies {
                        let mut changed = false;
                        let mut out = AHashMap::with_capacity(copies.len());
                        for (&k, t) in copies.iter() {
                            let nk = match memo.remap_slot_addr(k) {
                                Some(na) => {
                                    changed = true;
                                    na
                                }
                                None => k,
                            };
                            match t.zonk_with(&mut memo) {
                                Some(z) => {
                                    changed = true;
                                    out.insert(nk, z);
                                }
                                None => {
                                    out.insert(nk, t.clone());
                                }
                            }
                        }
                        if changed {
                            *copies = share_copies(out);
                        }
                    }
                    self.fnode.zonk(&mut memo);
                    for (_, a) in self.args.iter_mut() {
                        if let Some(n) = &mut a.node {
                            n.zonk(&mut memo);
                        }
                    }
                    zmark.zonk(ctx, &mut memo);
                }
                Ok(())
            }
            Err(e) => {
                bounds::freeze_err(&e);
                if let Some(zmark) = zmark {
                    zmark.discard(ctx);
                }
                Err(e)
            }
        }
    }

    pub(crate) fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        self.note_kept_view(ctx);
        self.copies = types.call_copies(self.spec.id).map(share_copies);
        let ftype = match self.ftype.is_none() {
            true => types.ftype(self.spec.id),
            false => None,
        };
        let Some(ftype) = ftype else {
            if self.ftype.is_none() {
                crate::node::lambda::elab_audit::fallback(&self.spec);
            }
            return self.typecheck0(ctx);
        };
        wrap!(self.fnode, self.fnode.typecheck0_instance(ctx, types))?;
        fill_omitted(&mut self.args, &ftype)?;
        for (farg, key) in ftype.args.iter().zip(ArgKey::of_formals(&ftype.args)) {
            if let Some(n) = self.args.get_mut(&key).and_then(|a| a.node.as_mut()) {
                wrap!(n, n.typecheck0_instance(ctx, types))?;
                // a callback formal's other cells (its return) are decided
                // here, in the instance's task, not by its elaboration
                if farg.typ.is_function(&ctx.env) {
                    wrap!(n, farg.typ.check_contains(&ctx.env, n.typ()))?;
                }
            }
        }
        if ftype.vargs.is_some() {
            let positional = ftype.args.iter().filter(|a| a.is_positional()).count();
            for key in ArgKey::variadic(positional) {
                let Some(arg) = self.args.get_mut(&key) else { break };
                if let Some(n) = arg.node.as_mut() {
                    wrap!(n, n.typecheck0_instance(ctx, types))?;
                }
            }
        }
        if !types.settle(ctx, &self.spec, &mut self.rtype)? {
            wrap!(self.fnode, self.rtype.check_contains(&ctx.env, &ftype.rtype))?;
        }
        self.ftype = Some(ftype);
        Ok(())
    }

    /// Second pass: after the subtrees, drive `Apply::typecheck1` for every
    /// lambda dispatchable here (the callee and each fn-typed callback). A
    /// trait call it resolves may lower to another node, which then
    /// stands for the call.
    pub(crate) fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        wrap!(self.fnode, self.fnode.typecheck1(ctx))?;
        for arg in self.args.values_mut() {
            if let Some(n) = arg.node.as_mut() {
                wrap!(n, n.typecheck1(ctx))?;
            }
        }
        if self.ftype.is_none() {
            return Ok(None);
        }
        self.typecheck1_resolve(ctx)
    }
}

/// If `n` (peeling explicit parentheses) is a lambda literal, its expression id.
fn lambda_expr_id(mut n: &Node) -> Option<ExprId> {
    loop {
        match n.view() {
            NodeView::ExplicitParens(p) => n = &p.n,
            NodeView::Lambda(_) => return Some(n.spec().id),
            _ => return None,
        }
    }
}

/// Whether `n` is a constant collection source whose slots are all born with
/// the collection (reads no non-lambda binding and makes no stateful, async,
/// or unresolved call).
fn source_is_constant(ctx: &CompileCtx, n: &Node) -> bool {
    ensure_sufficient(|| match n.view() {
        NodeView::Ref(r) => {
            !ctx.var_written(r.id) && ctx.bind_to_lambda.contains_key(&r.id)
        }
        NodeView::Lambda(l) => l
            .def_value()
            .downcast_ref::<LambdaDef>()
            .is_some_and(|d| analysis::settled_facts(d, ctx).is_pure_function()),
        NodeView::CallSite(cs) => {
            let pure_callee = if let Some(b) = static_builtin(ctx, cs) {
                matches!(ctx.builtin_effect(b), crate::Effect::Stateless(_))
            } else if let NodeView::Ref(r) = cs.fnode().view()
                && !ctx.var_written(r.id)
                && let Some(def) = ctx
                    .bind_to_lambda
                    .get(&r.id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
            {
                match &def.origin {
                    DefOrigin::Source { kind: DefKind::Collection(_), .. } => true,
                    _ => analysis::settled_facts(def, ctx).is_pure_function(),
                }
            } else {
                false
            };
            pure_callee && cs.arg_nodes().all(|a| source_is_constant(ctx, a))
        }
        NodeView::Select(_)
        | NodeView::SeqMachine(_)
        | NodeView::Connect(_)
        | NodeView::ConnectDeref(_)
        | NodeView::Deref(_)
        | NodeView::Qop(_)
        | NodeView::Catch(_)
        | NodeView::Never(_)
        | NodeView::Module(_)
        | NodeView::Sample(_)
        | NodeView::Any(_) => false,
        _ => {
            let mut ok = true;
            n.for_each_child(&mut |c| ok = ok && source_is_constant(ctx, c));
            ok
        }
    })
}
