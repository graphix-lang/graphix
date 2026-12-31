//! Fusion: JIT-compile pure subtrees of the compiled node graph to
//! native kernels.
//!
//! Code generation is distributed: each node's `Update::emit_clif` /
//! `Apply::emit_clif` emits its own CLIF and [`fuse`] drives the
//! `Update::fuse` recursion. This module supplies the shared mechanics:
//! [`try_fuse`] (early effect rejection and whole-subtree compilation),
//! [`fuse`] (the child-visit protocol),
//! [`lowering`] (discovery and signature derivation) and [`kernel`]
//! (the runtime [`FusedKernel`] node).

pub mod emit;
pub mod emit_helpers;
pub mod kernel;
pub mod kernel_abi;
pub mod lowering;
pub(crate) mod par_loop;
pub(crate) mod share;
#[cfg(test)]
mod test;

pub use kernel::FusedKernel;

use crate::{
    AddrSet, ApplyView, BindId, CompileCtx, LambdaDef, LambdaId, LambdaInstanceId, Node,
    NodeView, PrintFlag, Refs, TypArc, Update,
    env::Env,
    expr::{Expr, ExprId, ExprKind, ModPath, Origin},
    format_with_flags,
    fusion::kernel_abi::{KernelParam, KernelSig, ParamKind},
    node::{
        self,
        callsite::CallNode,
        genn,
        lambda::{GXLambda, loop_callback},
    },
    profile::{self, Phase},
    typ::{AbstractId, Brief, FnType, Type},
};
use ahash::AHashSet;
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use dashmap::DashMap;
use nohash::IntSet;
use parking_lot::{MappedMutexGuard, MutexGuard};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    collections::BTreeMap,
    sync::{
        LazyLock,
        atomic::{AtomicU64, Ordering},
    },
};
use triomphe::Arc;

#[derive(Debug, Clone)]
struct FusionSource {
    origin: triomphe::Arc<Origin>,
    pos: crate::SourcePosition,
    kind: std::mem::Discriminant<ExprKind>,
}

impl PartialEq for FusionSource {
    fn eq(&self, other: &Self) -> bool {
        self.pos == other.pos
            && self.kind == other.kind
            && (Arc::ptr_eq(&self.origin, &other.origin)
                || self.origin.as_ref() == other.origin.as_ref())
    }
}

impl Eq for FusionSource {}

impl std::hash::Hash for FusionSource {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.pos.hash(state);
        self.kind.hash(state);
        let mut cur = Some(self.origin.as_ref());
        while let Some(o) = cur {
            o.tag().hash(state);
            cur = o.parent.as_deref();
        }
        0u8.hash(state);
    }
}

impl FusionSource {
    fn new(spec: &Expr) -> Self {
        Self {
            origin: spec.ori.clone(),
            pos: spec.pos,
            kind: std::mem::discriminant(&spec.kind),
        }
    }

    fn matches(&self, spec: &Expr) -> bool {
        self.origin.as_ref() == spec.ori.as_ref()
            && self.pos == spec.pos
            && self.kind == std::mem::discriminant(&spec.kind)
    }
}

#[derive(Debug, Clone)]
pub struct FusionFailure {
    pub id: ExprId,
    pub reason: ArcStr,
    source: FusionSource,
    top_id: Option<ExprId>,
    load: crate::env::ActiveLoads,
}

impl FusionFailure {
    pub fn pos(&self) -> crate::SourcePosition {
        self.source.pos
    }

    pub(crate) fn matches(&self, spec: &Expr) -> bool {
        self.source.matches(spec)
    }
}

#[derive(Debug)]
pub(crate) struct FusionBlocker {
    pub(crate) spec: Expr,
    pub(crate) reason: CompactString,
}

impl std::fmt::Display for FusionBlocker {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.reason.fmt(f)
    }
}

impl std::error::Error for FusionBlocker {}

pub(crate) fn blocker(spec: &Expr, reason: CompactString) -> anyhow::Error {
    FusionBlocker { spec: spec.clone(), reason }.into()
}

/// Compile-time fusion outcome counters, accumulated on
/// [`FusionCtx::stats`] by every `compile()` the context runs. A
/// region that fails to compile node-walks and produces the correct
/// value, so these counters are the only way to ask "did it fuse, and
/// if not why".
#[derive(Debug, Clone, Default)]
pub struct FusionStats {
    /// `try_fuse` attempts that passed the root-shape and return-type gates.
    pub attempted: usize,
    /// Regions that compiled and were spliced in.
    pub fused: usize,
    /// Regions a collection slot or a run-time bind took from the kernels
    /// an earlier walk built, spliced over its own inputs.
    pub reused: usize,
    /// Attempts rejected during discovery, before input collection or emission.
    pub rejected_before_emit: usize,
    /// Per-failure source identity and compile error, across the
    /// context's compiles; the run-time binds add each failure once
    /// ([`FusionCtx::keep_new_failures`]).
    pub failed: Vec<FusionFailure>,
    /// JIT module rotations: an exhausted module is replaced by a fresh
    /// one, and its ~256MB arena is freed when the last kernel compiled
    /// into it drops.
    pub jit_generations: usize,
    /// Cycle starts that moved live kernels out of a retired generation
    /// ([`FusionCtx::relocate_kernels`]), and the kernels they moved.
    pub jit_relocations: usize,
    pub jit_kernels_moved: usize,
    /// What fusion holds now, not a count across compiles: the JIT's
    /// records, cached bodies, kernel signatures and names, and the
    /// instances' fingerprints ([`FusionCtx::stats`]). Code that was
    /// deleted holds none of it after the next link.
    pub retained: usize,
    /// The bytes every live generation's arena has committed now.
    pub jit_committed: usize,
}

impl FusionStats {
    /// Add a compile task's counts after this one's.
    fn join(&mut self, other: Self) {
        let Self {
            attempted,
            fused,
            reused,
            rejected_before_emit,
            failed,
            jit_generations,
            jit_relocations,
            jit_kernels_moved,
            retained: _,
            jit_committed: _,
        } = other;
        self.attempted += attempted;
        self.fused += fused;
        self.reused += reused;
        self.rejected_before_emit += rejected_before_emit;
        self.failed.extend(failed);
        self.jit_generations += jit_generations;
        self.jit_relocations += jit_relocations;
        self.jit_kernels_moved += jit_kernels_moved;
    }

    fn record_failure(
        &mut self,
        spec: &Expr,
        reason: &str,
        top_id: Option<ExprId>,
        load: crate::env::ActiveLoads,
    ) {
        self.failed.push(FusionFailure {
            id: spec.id,
            reason: ArcStr::from(reason),
            source: FusionSource::new(spec),
            top_id,
            load,
        });
    }

    fn record_fused(&mut self) {
        self.fused += 1;
    }

    /// Every failure recorded for `spec`'s source, each attempt's.
    pub(crate) fn failures_for_source<'a, 'b>(
        &'a self,
        spec: &'b Expr,
    ) -> impl Iterator<Item = &'a FusionFailure> + use<'a, 'b> {
        self.failed.iter().filter(move |failure| failure.matches(spec))
    }
}

/// A fusion pass's memo of the env-dependent type work its regions
/// repeat: expansions and freezes. Installed for one pass by
/// [`TypeMemo::scope`] and shared by its compile tasks
/// ([`TypeMemo::current`], [`TypeMemo::enter`]); outside a pass the work
/// is done every time.
#[derive(Default)]
pub(crate) struct TypeMemo {
    expanded: Table<Type>,
    frozen: Table<Result<Type, kernel_abi::FreezeError>>,
    /// Every frozen node, by [`kernel_abi::shallow_key`]: a node equal to
    /// one frozen before is that one, so frozen copies share their parts.
    frozen_nodes: DashMap<u64, SmallVec<[Type; 1]>>,
}

/// Results by the allocations a type is made of (see [`identity`]),
/// and, for types with no open cell, by content: equal content is the
/// same type once the definitions its named types resolve to agree,
/// which its equality leaves out. Resolution cells fill during a pass,
/// so only a result computed with every named type already resolved
/// is kept. A result is the same whichever task computes it.
struct Table<V> {
    by_id: DashMap<Identity, (Type, V)>,
    by_content: DashMap<crate::typ::DefType, V>,
}

impl<V> Default for Table<V> {
    fn default() -> Self {
        Self { by_id: DashMap::default(), by_content: DashMap::default() }
    }
}

type Identity = (std::mem::Discriminant<Type>, usize, usize);

/// A key naming `t`'s content by its allocations, and the type that
/// owns them. Within a pass no type cell is bound and the env is fixed,
/// so one allocation expands and freezes the same way.
fn identity(t: &Type) -> Option<(Identity, Type)> {
    fn a<T>(p: &TypArc<T>) -> usize {
        TypArc::as_ptr(p) as usize
    }
    let (x, y) = match t {
        Type::Settled(s) => return identity(&s.typ),
        Type::TVar(tv) => match tv.binding() {
            Some(b) => return identity(&b),
            None => (tv.cell_addr(), 0),
        },
        Type::Ref(tr) => (tr.cell_addr(), tr.params.as_ptr() as usize),
        Type::Fn(f) => (a(f), 0),
        Type::Set(ts) | Type::Tuple(ts) => (ts.as_ptr() as usize, 0),
        Type::Struct(fs) => (fs.as_ptr() as usize, 0),
        Type::Error(t) | Type::Array(t) | Type::List(t) => (a(t), 0),
        Type::ByRef(m, t) => (a(t), *m as usize),
        Type::Variant(tag, ts, _) => (tag.as_ptr() as usize, ts.as_ptr() as usize),
        Type::Map(m) => (a(m), 0),
        Type::App(f, x) => (a(f), a(x)),
        Type::Bottom
        | Type::Any
        | Type::Primitive(_)
        | Type::Abstract { .. }
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Local(_)
        | Type::Hole
        | Type::Bound(_) => return None,
    };
    Some(((std::mem::discriminant(t), x, y), t.clone()))
}

/// Whether every named type in `t` already holds a resolved definition: an
/// unresolved ref depends on the env it is given, so it is not cached across envs.
fn all_refs_resolved(t: &Type) -> bool {
    crate::stack::ensure_sufficient(|| match t {
        Type::Ref(tr) => {
            tr.def_key().is_some() && tr.params.iter().all(all_refs_resolved)
        }
        Type::TVar(tv) => tv.binding().is_none_or(|b| all_refs_resolved(&b)),
        Type::Fn(ft) => {
            let mut ok = true;
            ft.for_each_part(&mut |t, _| ok = ok && all_refs_resolved(t));
            ok
        }
        t => {
            let mut ok = true;
            t.for_each_child(&mut |c| ok = ok && all_refs_resolved(c));
            ok
        }
    })
}

thread_local! {
    static TYPE_MEMO: RefCell<Option<Arc<TypeMemo>>> = const { RefCell::new(None) };
}

impl TypeMemo {
    /// Run `f` with a fresh memo for its fusion pass.
    pub(crate) fn scope<T>(f: impl FnOnce() -> T) -> T {
        Self::enter(Some(Arc::new(TypeMemo::default())), f)
    }

    /// The memo of the pass running on this thread, for its tasks.
    pub(crate) fn current() -> Option<Arc<TypeMemo>> {
        TYPE_MEMO.with(|m| m.borrow().clone())
    }

    /// Run `f` with `memo` installed on this thread.
    pub(crate) fn enter<T>(memo: Option<Arc<TypeMemo>>, f: impl FnOnce() -> T) -> T {
        let prev = TYPE_MEMO.with(|m| m.replace(memo));
        let r = f();
        TYPE_MEMO.with(|m| *m.borrow_mut() = prev);
        r
    }

    fn cached<V: Clone>(
        t: &Type,
        table: fn(&TypeMemo) -> &Table<V>,
        too_big: impl FnOnce() -> V,
        compute: impl FnOnce() -> V,
    ) -> V {
        let identity = identity(t);
        let memo = Self::current();
        let tb = memo.as_deref().map(table);
        if let (Some((id, _)), Some(tb)) = (&identity, tb)
            && let Some(v) = tb.by_id.get(id).map(|e| e.1.clone())
        {
            return v;
        }
        if lowering::unfolds_past(t, lowering::FUSION_SIZE_CAP) {
            return too_big();
        }
        let Some((id, owner)) = identity else { return compute() };
        let Some(tb) = tb else { return compute() };
        if !all_refs_resolved(t) {
            return compute();
        }
        let key = (!t.has_unbound()).then(|| crate::typ::DefType::from_filled(t.clone()));
        let hit = key.as_ref().and_then(|k| tb.by_content.get(k).map(|v| v.clone()));
        let v = hit.unwrap_or_else(compute);
        if let Some(k) = key {
            tb.by_content.insert(k, v.clone());
        }
        tb.by_id.insert(id, (owner, v.clone()));
        v
    }

    pub(crate) fn expanded(t: &Type, compute: impl FnOnce() -> Type) -> Type {
        Self::cached(t, |m| &m.expanded, || t.clone(), compute)
    }

    pub(crate) fn frozen(
        t: &Type,
        compute: impl FnOnce() -> Result<Type, kernel_abi::FreezeError>,
    ) -> Result<Type, kernel_abi::FreezeError> {
        Self::cached(
            t,
            |m| &m.frozen,
            || Err(kernel_abi::FreezeError::Unsupported),
            compute,
        )
    }

    /// `t`, a node just frozen over interned parts, or the equal node
    /// frozen before it.
    pub(crate) fn intern_frozen(t: Type) -> Type {
        let Some(memo) = Self::current() else { return t };
        let Some(key) = kernel_abi::shallow_key(&t) else { return t };
        let mut bucket = memo.frozen_nodes.entry(key).or_default();
        match bucket.iter().find(|u| kernel_abi::shallow_same(u, &t)) {
            Some(u) => u.clone(),
            None => {
                bucket.push(t.clone());
                t
            }
        }
    }
}

/// Regions linked together: enough work for every core, few enough
/// functions held uncompiled.
const LINK_BATCH: usize = 256;

pub(crate) type KernelCacheKey =
    (LambdaId, Arc<crate::typ::DefFnType>, lowering::BodyPrint, lowering::RegionLayout);

static NEXT_REGION_ID: AtomicU64 = AtomicU64::new(1);

/// What a run-time bind's kernels are kept by among the definitions of
/// its lambda expression ([`BoundKernels`]): its type, the signatures of
/// the instances around the definition (a type the body writes names
/// their variables), its captures' types and its body's fingerprint named
/// by source ([`lowering::body_fingerprint_bound`]), so that the
/// definition each instance of an enclosing body makes takes the kernels
/// the first one's bind built.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum CapturedCallee {
    Dynamic,
    Builtin(ArcStr),
    Lambda(u64, Box<[crate::typ::DefFnType]>),
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct BoundKey {
    typ: crate::typ::DefFnType,
    enclosing: Box<[crate::typ::DefFnType]>,
    captures: Box<[crate::typ::DefType]>,
    captured_callees: Box<[CapturedCallee]>,
    coverage: lowering::BoundQopCoverage,
    resolutions: lowering::BoundResolutions,
    ref_slots: Box<[u32]>,
    all_mapped: bool,
}

impl BoundKey {
    fn of(
        def: &LambdaDef,
        g: &GXLambda,
        ctx: &CompileCtx,
    ) -> (Self, SmallVec<[LambdaId; 2]>, SmallVec<[AbstractId; 2]>) {
        let enclosing = lowering::def_enclosing(def, &ctx.env);
        let (coverage, resolutions, mut callees) =
            lowering::body_fingerprint_bound(g.body(), ctx, def.id);
        let mut captures: LPooled<Vec<crate::typ::DefType>> = LPooled::take();
        let mut captured_callees: LPooled<Vec<CapturedCallee>> = LPooled::take();
        // CR claude for claude: [bug/low] This recurses through the functions a
        // definition captures with no ensure_sufficient, and the length of such a chain
        // is the program's: 80000 functions each naming the one before it, the last
        // written to a `let mut` that is called, abort the process with a stack
        // overflow in the cycle that binds it, where --no-fusion runs the program.
        // fn_def_fingerprint and check_def walk the same graph guarded; wrap this body
        // in ensure_sufficient too. probe:
        // design/review-2026-12-26/repro/x-stack-captured-callees-overflow.sh
        // (x-stack-06)
        fn collect_captured_callees(
            def: &LambdaDef,
            root_id: LambdaId,
            ctx: &CompileCtx,
            seen: &mut SmallVec<[LambdaId; 4]>,
            callees: &mut SmallVec<[LambdaId; 2]>,
            out: &mut Vec<CapturedCallee>,
        ) {
            def.captured_ids(&mut |id| {
                let Some(b) = ctx.env.by_id.get(&id) else { return };
                if !b.typ.is_function(&ctx.env) {
                    return;
                }
                if ctx.var_written(id) {
                    out.push(CapturedCallee::Dynamic);
                    return;
                }
                if let Some(lid) = ctx
                    .bind_to_lambda
                    .get(&id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>().map(|d| d.id))
                    .or_else(|| ctx.fn_forward_resolutions.get(&id).copied())
                    && let Some(cd) = ctx
                        .lambda_defs
                        .get(&lid)
                        .and_then(|v| v.downcast_ref::<LambdaDef>())
                {
                    if lid != root_id && !callees.contains(&lid) {
                        callees.push(lid);
                    }
                    out.push(CapturedCallee::Lambda(
                        cd.source.inner(),
                        lowering::def_enclosing(cd, &ctx.env),
                    ));
                    if !seen.contains(&lid) {
                        seen.push(lid);
                        collect_captured_callees(cd, root_id, ctx, seen, callees, out);
                    }
                } else if let Some(bi) = ctx.builtin_bindings.get(&id) {
                    out.push(CapturedCallee::Builtin(bi.name.clone()));
                } else {
                    out.push(CapturedCallee::Dynamic);
                }
            });
        }
        def.captured_ids(&mut |id| {
            if let Some(b) = ctx.env.by_id.get(&id) {
                captures.push(crate::typ::DefType::resolve(&b.typ, &ctx.env))
            }
        });
        let mut seen_caps: SmallVec<[LambdaId; 4]> = smallvec::smallvec![def.id];
        collect_captured_callees(
            def,
            def.id,
            ctx,
            &mut seen_caps,
            &mut callees,
            &mut captured_callees,
        );
        let RegionInputs { mut ref_slots, all_mapped, .. } =
            collect_region_inputs(g.body(), ctx);
        let key = Self {
            typ: crate::typ::DefFnType::resolve(g.typ(), &ctx.env),
            enclosing,
            captures: captures.drain(..).collect(),
            captured_callees: captured_callees.drain(..).collect(),
            coverage,
            resolutions,
            ref_slots: ref_slots.drain(..).collect(),
            all_mapped,
        };
        let mut abstract_ids = SmallVec::new();
        let mut seen_refs: LPooled<AHashSet<crate::typ::TypeDefId>> = LPooled::take();
        let mut seen = crate::typ::PinnedNodeSet::new();
        collect_fn_abstract_ids(
            &key.typ,
            &ctx.env,
            &mut seen_refs,
            &mut seen,
            &mut abstract_ids,
        );
        for ft in key.enclosing.iter() {
            collect_fn_abstract_ids(
                ft,
                &ctx.env,
                &mut seen_refs,
                &mut seen,
                &mut abstract_ids,
            );
        }
        for c in key.captured_callees.iter() {
            if let CapturedCallee::Lambda(_, enc) = c {
                for ft in enc.iter() {
                    collect_fn_abstract_ids(
                        ft,
                        &ctx.env,
                        &mut seen_refs,
                        &mut seen,
                        &mut abstract_ids,
                    );
                }
            }
        }
        for t in key.captures.iter() {
            collect_abstract_ids(
                t,
                &ctx.env,
                &mut seen_refs,
                &mut seen,
                &mut abstract_ids,
            );
        }
        for r in key.resolutions.iter() {
            for ft in r.enclosing() {
                collect_fn_abstract_ids(
                    ft,
                    &ctx.env,
                    &mut seen_refs,
                    &mut seen,
                    &mut abstract_ids,
                );
            }
            match r {
                lowering::BoundResolution::Callee { typ, .. } => collect_fn_abstract_ids(
                    typ,
                    &ctx.env,
                    &mut seen_refs,
                    &mut seen,
                    &mut abstract_ids,
                ),
                lowering::BoundResolution::Arg { typ, .. } => collect_abstract_ids(
                    typ,
                    &ctx.env,
                    &mut seen_refs,
                    &mut seen,
                    &mut abstract_ids,
                ),
            }
        }
        (key, callees, abstract_ids)
    }
}

pub(crate) fn fn_abstract_ids(ft: &FnType, env: &Env) -> SmallVec<[AbstractId; 2]> {
    let mut out = SmallVec::new();
    let mut seen_refs: LPooled<AHashSet<crate::typ::TypeDefId>> = LPooled::take();
    let mut seen = crate::typ::PinnedNodeSet::new();
    collect_fn_abstract_ids(ft, env, &mut seen_refs, &mut seen, &mut out);
    out
}

fn collect_fn_abstract_ids(
    ft: &FnType,
    env: &Env,
    seen_refs: &mut AHashSet<crate::typ::TypeDefId>,
    seen: &mut crate::typ::PinnedNodeSet,
    out: &mut SmallVec<[AbstractId; 2]>,
) {
    for a in ft.args.iter() {
        collect_abstract_ids(&a.typ, env, seen_refs, seen, out);
    }
    if let Some(v) = &ft.vargs {
        collect_abstract_ids(v, env, seen_refs, seen, out);
    }
    collect_abstract_ids(&ft.rtype, env, seen_refs, seen, out);
    collect_abstract_ids(&ft.throws, env, seen_refs, seen, out);
}

fn collect_abstract_ids(
    t: &Type,
    env: &Env,
    seen_refs: &mut AHashSet<crate::typ::TypeDefId>,
    seen: &mut crate::typ::PinnedNodeSet,
    out: &mut SmallVec<[AbstractId; 2]>,
) {
    crate::stack::ensure_sufficient(|| match t {
        Type::Abstract { id, params } => {
            if !out.contains(id) {
                out.push(*id);
            }
            for p in params.iter() {
                collect_abstract_ids(p, env, seen_refs, seen, out);
            }
        }
        Type::TVar(tv) => {
            if seen.insert_id(tv.cell_addr()) {
                if let Some(inner) = tv.binding() {
                    collect_abstract_ids(&inner, env, seen_refs, seen, out);
                }
                for bound in tv.cell_above().iter() {
                    collect_abstract_ids(bound, env, seen_refs, seen, out);
                }
            }
        }
        Type::Scheme(sr) => {
            if seen.insert_id(sr.slot_addr()) {
                for bound in sr.bounds().iter() {
                    collect_abstract_ids(bound, env, seen_refs, seen, out);
                }
                for lower in sr.lower().iter() {
                    collect_abstract_ids(lower, env, seen_refs, seen, out);
                }
            }
        }
        Type::Rigid(r) => {
            if seen.insert_id(r.slot_addr()) {
                for bound in r.bounds().iter() {
                    collect_abstract_ids(bound, env, seen_refs, seen, out);
                }
                for lower in r.lower().iter() {
                    collect_abstract_ids(lower, env, seen_refs, seen, out);
                }
            }
        }
        Type::Settled(s) => {
            if seen.visit_node(t) {
                collect_abstract_ids(&s.typ, env, seen_refs, seen, out);
                for bound in s.above.iter() {
                    collect_abstract_ids(bound, env, seen_refs, seen, out);
                }
            }
        }
        Type::Ref(tr) => {
            for p in tr.params.iter() {
                collect_abstract_ids(p, env, seen_refs, seen, out);
            }
            if let Some((def, resolved)) = t.lookup_ref_probe(env)
                && seen_refs.insert(def)
            {
                collect_abstract_ids(&resolved, env, seen_refs, seen, out);
            }
        }
        Type::Fn(ft) => {
            if seen.visit_part(t) {
                collect_fn_abstract_ids(ft, env, seen_refs, seen, out);
            }
        }
        other => {
            if !seen.visit_part(other) {
                return;
            }
            other.for_each_child(&mut |c| {
                collect_abstract_ids(c, env, seen_refs, seen, out)
            })
        }
    })
}

/// One cached run-time bind's kernels and the transient definitions /
/// load-owned abstract types it depends on: dropped once any of them is
/// gone.
#[derive(Debug, Clone)]
pub(crate) struct BoundEntry {
    share: Option<share::SlotShare>,
    callees: SmallVec<[LambdaId; 2]>,
    abstract_ids: SmallVec<[AbstractId; 2]>,
}

impl BoundEntry {
    fn is_live(&self, ctx: &CompileCtx) -> bool {
        self.callees.iter().all(|id| ctx.lambda_defs.contains_key(id))
            && self.abstract_ids.iter().all(|id| id.name().is_some())
    }
}

/// Each run-time bound instance's kernels, `None` where its walk fused
/// nothing. Every definition of one lambda expression in one enclosing
/// body shares them (`BodyShared::bound`), so they live while one does.
pub(crate) type BoundKernels = BTreeMap<BoundKey, BoundEntry>;

enum JitSlot {
    Unbuilt,
    Built(emit::Jit),
    /// The build failed, for this reason: the context runs unfused.
    Unavailable(ArcStr),
    /// Its runtime runs unfused ([`FusionCtx::disable`]): nothing builds one.
    Disabled,
}

enum EmissionSlot {
    Root(Option<emit::Emission>),
    /// A throwaway emission for a run-time bind in a non-emitting task:
    /// its records live with it and drop after its link, and its link
    /// leaves `dead` for the task's join to hand back to the root.
    Local(Option<emit::Emission>),
    Task(emit::Emission),
    NonEmitting,
}

impl EmissionSlot {
    fn as_ref(&self) -> Option<&emit::Emission> {
        match self {
            Self::Root(em) | Self::Local(em) => em.as_ref(),
            Self::Task(em) => Some(em),
            Self::NonEmitting => None,
        }
    }

    fn as_mut(&mut self) -> Option<&mut emit::Emission> {
        match self {
            Self::Root(em) | Self::Local(em) => em.as_mut(),
            Self::Task(em) => Some(em),
            Self::NonEmitting => None,
        }
    }
}

/// Per-[`ExecCtx`] state owned by the fusion subsystem, reached as
/// `ctx.fusion.<x>`.
pub struct FusionCtx {
    /// Per-context cranelift module, built on first use ([`Self::jit`]),
    /// shared by the context's compile tasks for installing. The mutex is
    /// interior mutability for `ExecCtx`'s `Sync` bound; JIT ops are
    /// compile-time only.
    jit: Arc<parking_lot::Mutex<JitSlot>>,
    /// What this context, or this compile task, emits before a link: the
    /// names, the kernel caches (lambda kernel signatures and bodies; a
    /// later compile may call an earlier one's lambda) and the functions
    /// waiting. Built with the JIT; a fusion task's is forked from its
    /// parent's ([`fuse_each`]).
    emission: parking_lot::Mutex<EmissionSlot>,
    /// Compile-time fusion outcome counters, accumulated across every
    /// `compile()` this context runs. See [`FusionStats`].
    pub stats: FusionStats,
    /// The top expression id of the running compile. Feeder Refs must
    /// register under it: `Rt::ref_var` is keyed `(BindId, top_id)`, and
    /// a region's interior id would strand the top expression at count 0.
    pub(crate) top_id: Option<ExprId>,
    /// The collection prototype or slot walk in progress, if any.
    pub(crate) share: Option<share::Share>,
    /// Raw `LambdaId`s deleted since the last forget, bounded to definitions
    /// that the root emission holds a kernel for (or recorded by a task for
    /// its join to filter).
    dead: IntSet<u64>,
    /// Catch handler `BindId`s gone from `env.by_id` since the last forget.
    dead_handlers: IntSet<BindId>,
    /// Top-level `ExprId`s deleted since the last forget whose `QopCover`
    /// appears in the root emission cache.
    dead_tops: IntSet<ExprId>,
    /// Top-level roots whose failures live in `stats.failed`, so deleting a
    /// root drops its failures and their retained source text.
    failure_tops: IntSet<ExprId>,
    /// Whether any failure in `stats.failed` was recorded inside a dynamic
    /// module load and needs sweeping once its load retires.
    has_load_failures: bool,
    /// Dynamic module load(s) owning the lambda currently being fused by
    /// [`fuse_instance`], merged into failures recorded while walking it.
    def_load: crate::env::ActiveLoads,
    /// Recursion depth inside [`fuse`], so dead-handler pruning runs once
    /// per top-level fusion pass.
    fuse_depth: u32,
    /// Each instance's body fingerprint, as a walk now would find it: a
    /// kernel spliced anywhere may change one, so any splice forgets them
    /// all ([`kernel_node`]). Shared with the context's compile tasks.
    fingerprints: Arc<parking_lot::Mutex<Fingerprints>>,
    /// The failures the run-time binds recorded, by source and reason
    /// ([`Self::keep_new_failures`]). Shared with the context's compile
    /// tasks.
    bound_failures: Arc<parking_lot::Mutex<AHashSet<(FusionSource, ArcStr)>>>,
    /// Force [`fuse_each`] onto its serial walk without touching process
    /// environment variables.
    serial: bool,
}

#[derive(Default)]
struct Fingerprints {
    /// Bumped at every splice: a walk begun before one is not kept.
    generation: u64,
    by_instance: ahash::AHashMap<crate::LambdaInstanceId, lowering::BodyPrint>,
    /// Whether an instance's body reaches a static-instantiation-capped call
    /// site, memoized for the duration of one fusion pass.
    capped: ahash::AHashMap<crate::LambdaInstanceId, Option<Arc<FusionBlocker>>>,
}

impl FusionCtx {
    /// Override [`fuse_each`] to run serially (when `true`) or allow
    /// compile tasks (when `false`, unless `GRAPHIX_FUSE_SERIAL` is set).
    pub fn set_serial(&mut self, serial: bool) {
        self.serial = serial;
    }

    /// The DAG-shared fingerprint of the instance `g`'s body
    /// ([`lowering::BodyPrint`]), each body walked once until a kernel is
    /// spliced.
    pub(crate) fn fingerprint(
        &self,
        g: &GXLambda,
        ec: &CompileCtx,
    ) -> lowering::BodyPrint {
        let mut visiting: LPooled<Vec<crate::LambdaInstanceId>> = LPooled::take();
        self.fingerprint_rec(g, ec, &mut visiting).0
    }

    fn fingerprint_rec(
        &self,
        g: &GXLambda,
        ec: &CompileCtx,
        visiting: &mut Vec<crate::LambdaInstanceId>,
    ) -> (lowering::BodyPrint, usize) {
        crate::stack::ensure_sufficient(|| {
            let generation = {
                let f = self.fingerprints.lock();
                if let Some(known) = f.by_instance.get(&g.instance_id()) {
                    return (known.clone(), usize::MAX);
                }
                f.generation
            };
            let my_depth = visiting.len();
            visiting.push(g.instance_id());
            let (cov, res, direct) = lowering::body_own_fingerprint(g.body(), ec);
            let mut callees: SmallVec<[lowering::BodyPrint; 4]> =
                SmallVec::with_capacity(direct.len());
            let mut min_back = usize::MAX;
            for callee in direct {
                if let Some(pos) =
                    visiting.iter().position(|id| *id == callee.instance_id())
                {
                    min_back = min_back.min(pos);
                } else {
                    let (child, child_back) = self.fingerprint_rec(callee, ec, visiting);
                    min_back = min_back.min(child_back);
                    callees.push(child);
                }
            }
            visiting.pop();
            let print = lowering::BodyPrint::new(cov, res, callees);
            if min_back >= my_depth {
                let mut f = self.fingerprints.lock();
                if f.generation == generation {
                    f.by_instance.insert(g.instance_id(), print.clone());
                }
            }
            (print, min_back)
        })
    }

    /// A compile task's fusion state: the module shared, its own outcome
    /// counters, which [`Self::join`] adds back. A fusion task gets an
    /// emission of its own ([`fuse_each`]); any other emits nothing.
    pub(crate) fn fork(&self) -> Self {
        Self {
            jit: self.jit.clone(),
            emission: parking_lot::Mutex::new(EmissionSlot::NonEmitting),
            stats: FusionStats::default(),
            top_id: self.top_id,
            share: None,
            dead: IntSet::default(),
            dead_handlers: IntSet::default(),
            dead_tops: IntSet::default(),
            failure_tops: IntSet::default(),
            has_load_failures: false,
            def_load: self.def_load.clone(),
            fuse_depth: 0,
            fingerprints: self.fingerprints.clone(),
            bound_failures: self.bound_failures.clone(),
            serial: self.serial,
        }
    }

    pub(crate) fn join(&mut self, fork: Self) {
        self.stats.join(fork.stats);
        self.failure_tops.extend(fork.failure_tops);
        self.has_load_failures |= fork.has_load_failures;
        match fork.emission.into_inner() {
            EmissionSlot::Task(task) => self
                .emission
                .get_mut()
                .as_mut()
                .expect("a fusion task's parent emits")
                .join(task),
            EmissionSlot::NonEmitting => (),
            EmissionSlot::Root(_) | EmissionSlot::Local(_) => {
                panic!("a root or local emission cannot join as a task")
            }
        }
        match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) => {
                for raw in fork.dead {
                    if em.mentions_def(raw) {
                        self.dead.insert(raw);
                    }
                }
                for h in fork.dead_handlers {
                    if em.mentions_handler(h) {
                        self.dead_handlers.insert(h);
                    }
                }
                for t in fork.dead_tops {
                    if em.mentions_top(t) {
                        self.dead_tops.insert(t);
                    }
                }
            }
            EmissionSlot::Root(None) => (),
            EmissionSlot::Task(_)
            | EmissionSlot::NonEmitting
            | EmissionSlot::Local(_) => {
                self.dead.extend(fork.dead);
                self.dead_handlers.extend(fork.dead_handlers);
                self.dead_tops.extend(fork.dead_tops);
            }
        }
    }

    /// The context's JIT module, built on first use.
    pub(crate) fn jit(&self) -> anyhow::Result<MappedMutexGuard<'_, emit::Jit>> {
        let mut jit = self.jit.lock();
        if let JitSlot::Unbuilt = *jit {
            *jit = match emit::Jit::new() {
                Ok(j) => JitSlot::Built(j),
                Err(e) => {
                    log::warn!("fusion is unavailable, the program runs unfused: {e:#}");
                    JitSlot::Unavailable(
                        compact_str::format_compact!("{e:#}").as_str().into(),
                    )
                }
            }
        }
        MutexGuard::try_map(jit, |jit| match jit {
            JitSlot::Built(j) => Some(j),
            JitSlot::Unbuilt | JitSlot::Unavailable(_) | JitSlot::Disabled => None,
        })
        .map_err(|jit| match &*jit {
            JitSlot::Unavailable(reason) => {
                anyhow::anyhow!("fusion is unavailable: {reason}")
            }
            JitSlot::Disabled => anyhow::anyhow!("fusion is disabled"),
            _ => anyhow::anyhow!("fusion is unavailable"),
        })
    }

    /// Run this context unfused, as its runtime's compiles do
    /// (`CFlag::FusionDisabled`): a run-time bind fuses nothing, whatever
    /// its site's flags, which a call site the compiler or a builtin
    /// builds does not have. Before anything fuses.
    pub fn disable(&self) {
        let mut jit = self.jit.lock();
        assert!(matches!(*jit, JitSlot::Unbuilt), "disabling a context that fused");
        *jit = JitSlot::Disabled
    }

    /// Whether this context runs unfused by [`Self::disable`].
    pub fn disabled(&self) -> bool {
        matches!(*self.jit.lock(), JitSlot::Disabled)
    }

    /// [`emit::jit::Jit::restored_mark`], 0 before the JIT is built.
    pub(crate) fn restored_mark(&self) -> usize {
        match &*self.jit.lock() {
            JitSlot::Built(jit) => jit.restored_mark(),
            JitSlot::Unbuilt | JitSlot::Unavailable(_) | JitSlot::Disabled => 0,
        }
    }

    /// Forget the restored kernels a failed decode queued after `mark`.
    pub(crate) fn forget_restored_since(&self, mark: usize) {
        if let JitSlot::Built(jit) = &mut *self.jit.lock() {
            jit.forget_restored_since(mark)
        }
    }

    /// Install the kernels an image decode session restored; the session
    /// ends with this, before anything runs.
    pub(crate) fn install_restored(&self) -> anyhow::Result<()> {
        match &mut *self.jit.lock() {
            JitSlot::Built(jit) => jit.install_restored(),
            JitSlot::Unbuilt | JitSlot::Unavailable(_) | JitSlot::Disabled => Ok(()),
        }
    }

    /// Whether this context can fuse: its JIT builds.
    pub fn available(&self) -> bool {
        self.jit().is_ok()
    }

    /// What this context or task emits into, built with the JIT.
    pub(crate) fn emission(
        &self,
    ) -> anyhow::Result<MappedMutexGuard<'_, emit::Emission>> {
        let mut em = self.emission.lock();
        match &mut *em {
            EmissionSlot::Root(slot @ None) | EmissionSlot::Local(slot @ None) => {
                *slot = Some(self.jit()?.emission())
            }
            EmissionSlot::Root(Some(_))
            | EmissionSlot::Local(Some(_))
            | EmissionSlot::Task(_) => (),
            EmissionSlot::NonEmitting => {
                anyhow::bail!("a non-emitting compile task cannot emit")
            }
        }
        Ok(MutexGuard::map(em, |em| em.as_mut().expect("built above")))
    }

    /// A lambda kernel this task has built, or its parents had.
    pub(crate) fn kernel(&self, key: &KernelCacheKey) -> Option<LambdaCallInfo> {
        self.emission.lock().as_ref()?.kernel(key)
    }

    pub(crate) fn cache_kernel(
        &self,
        key: KernelCacheKey,
        info: LambdaCallInfo,
        abstract_ids: SmallVec<[AbstractId; 2]>,
    ) {
        if let Ok(mut em) = self.emission() {
            em.cache_kernel(key, info, abstract_ids)
        }
    }

    /// Clear transient body fingerprints built during a fusion pass.
    pub(crate) fn clear_fingerprints(&self) {
        let mut f = self.fingerprints.lock();
        f.generation += 1;
        f.by_instance.clear();
    }

    /// Clear all per-pass caches (body fingerprints and capped-callee memo).
    pub(crate) fn clear_pass_caches(&self) {
        let mut f = self.fingerprints.lock();
        f.generation += 1;
        f.by_instance.clear();
        f.capped.clear();
    }

    /// Record any cached `QopCover::Handled` handlers no longer present in
    /// `env.by_id` so the next `link()` / `relocate_kernels()` evicts them.
    pub(crate) fn prune_dead_handlers(&mut self, env: &Env) {
        if let EmissionSlot::Root(Some(em)) = self.emission.get_mut() {
            em.collect_dead_handlers(env, &mut self.dead_handlers);
        }
    }

    /// Drop failures recorded during dynamic module loads that have since retired.
    fn sweep_retired_failures(&mut self) {
        if !self.has_load_failures {
            return;
        }
        let mut bound = self.bound_failures.lock();
        let mut any_load = false;
        self.stats.failed.retain(|f| {
            if f.load.is_retired() {
                bound.remove(&(f.source.clone(), f.reason.clone()));
                false
            } else {
                any_load |= !f.load.is_empty();
                true
            }
        });
        self.has_load_failures = any_load;
    }

    /// How many regions this context emitted wait for the next link; a
    /// fusion task's count for nothing, it does not link.
    pub(crate) fn unlinked(&self) -> usize {
        match &*self.emission.lock() {
            EmissionSlot::Root(Some(em)) | EmissionSlot::Local(Some(em)) => em.unlinked(),
            EmissionSlot::Root(None)
            | EmissionSlot::Local(None)
            | EmissionSlot::Task(_)
            | EmissionSlot::NonEmitting => 0,
        }
    }

    /// Compile and install every region fused since the last link; a
    /// region's kernel has its entry from here on. For a root context,
    /// also forget what the definitions deleted since can no longer call
    /// and sweep code no kernel reaches.
    pub(crate) fn link(&mut self) {
        self.clear_pass_caches();
        self.sweep_retired_failures();
        self.with_jit(emit::Jit::link);
        match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) => {
                em.forget(&self.dead, &self.dead_handlers, &self.dead_tops, true);
                self.dead.clear();
                self.dead_handlers.clear();
                self.dead_tops.clear();
                let mut jit = self.jit.lock();
                if let JitSlot::Built(jit) = &mut *jit {
                    jit.sweep();
                }
            }
            EmissionSlot::Root(None) => {
                self.dead.clear();
                self.dead_handlers.clear();
                self.dead_tops.clear();
                let mut jit = self.jit.lock();
                if let JitSlot::Built(jit) = &mut *jit {
                    jit.sweep();
                }
            }
            // CR claude for claude: [bug/low] A forked evaluation branch that binds a
            // function links here and installs into the shared `Jit`, but nothing
            // sweeps after it. `relocate_kernels` sweeps only when definitions wait to
            // be evicted, and `join` drops a branch's dead ids that the root emission
            // does not mention, so the code of every earlier bind stays installed and
            // no relocation is marked until some bind links in the root. A map whose
            // callback loads a new dynamic module each cycle grows by about 8 KB a load
            // under GRAPHIX_PAR=force and is flat under off. It was not seen under
            // auto, where a fork point's measured updates run in order in the root, and
            // a bind there sweeps. Sweep the `Jit` here as the root arms do, or mark it
            // so the next cycle's start does. probe:
            // design/review-2026-12-26/repro/f-jit-forked-bind-never-swept.gx
            // (f-jit-02)
            EmissionSlot::Local(_) => (),
            EmissionSlot::Task(_) | EmissionSlot::NonEmitting => {
                panic!("only a root or local context links")
            }
        }
    }

    /// Of the failures a run-time bind recorded from `mark` on, keep those
    /// no bind recorded before. A body bound again is walked again, and so
    /// is a lambda in it, a definition of its own in each instance: each
    /// says why it failed once, however many binds walk it.
    pub(crate) fn keep_new_failures(&mut self, mark: usize) {
        let mut seen = self.bound_failures.lock();
        let failed = &mut self.stats.failed;
        let mut kept = mark;
        for i in mark..failed.len() {
            if seen.insert((failed[i].source.clone(), failed[i].reason.clone())) {
                failed.swap(kept, i);
                kept += 1;
            }
        }
        failed.truncate(kept);
    }

    /// [`FusionStats::fused`] alone.
    pub fn fused(&self) -> usize {
        self.stats.fused
    }

    /// The outcome counters, and what fusion retains now.
    pub fn stats(&self) -> FusionStats {
        let (retained, jit_committed) = match (&*self.emission.lock(), &*self.jit.lock())
        {
            (EmissionSlot::Root(Some(em)), JitSlot::Built(jit)) => {
                (em.retained() + jit.retained(), jit.committed())
            }
            _ => (0, 0),
        };
        let retained = {
            let f = self.fingerprints.lock();
            retained + f.by_instance.len() + f.capped.len()
        };
        FusionStats { retained, jit_committed, ..self.stats.clone() }
    }

    /// Move the live kernels out of the generations a link marked
    /// (`design/jit_memory.md`), and drain any deleted definitions' kernels
    /// when no batch is in flight. The runtime calls this at a cycle's
    /// start, where no kernel of this context runs.
    pub fn relocate_kernels(&mut self) {
        // CR claude for claude: [perf/medium] This walks every fusion failure in the
        // program at the start of every cycle once a live dynamic module has recorded
        // one: `has_load_failures` stays true while the load stands, whether or not any
        // load has retired. With 1500 statements that do not fuse, a loaded function
        // that does not fuse either costs about 8 us a cycle and takes the program from
        // 864,000 to 515,000 cycles in the same time (debug build). `record_failure`
        // makes the same pass for each failure it adds, so a load with many failures
        // records them in quadratic time: a module of 8000 functions that do not fuse
        // loads in 7.7 s, one of 8000 that do in 4.4 s. Sweep only when a load has
        // retired since the last sweep, and drop the sweep from `record_failure`.
        // `Module::retire` is the one place a load retires, so it can set the mark; a
        // forked context has a `FusionCtx` of its own, so `join` must carry the mark
        // back. probe: design/review-2026-12-26/repro/x-leaks-failure-sweep.sh
        // (x-leaks-03)
        self.sweep_retired_failures();
        let has_evictions = !self.dead.is_empty()
            || !self.dead_handlers.is_empty()
            || !self.dead_tops.is_empty()
            || matches!(
                self.emission.get_mut(),
                EmissionSlot::Root(Some(em)) if em.has_transient_to_evict()
            );
        if has_evictions {
            let can_forget = matches!(
                &*self.jit.lock(),
                JitSlot::Built(jit) if !jit.has_in_flight()
            );
            if can_forget {
                let dead = std::mem::take(&mut self.dead);
                let dead_handlers = std::mem::take(&mut self.dead_handlers);
                let dead_tops = std::mem::take(&mut self.dead_tops);
                if let EmissionSlot::Root(Some(em)) = self.emission.get_mut() {
                    let evict_scoped = em.pending_is_empty();
                    em.forget(&dead, &dead_handlers, &dead_tops, evict_scoped);
                }
                if let JitSlot::Built(jit) = &mut *self.jit.lock() {
                    jit.sweep();
                }
            }
        }
        let mut jit = self.jit.lock();
        let JitSlot::Built(jit) = &mut *jit else { return };
        let retired = jit.retired();
        match jit.relocate() {
            Ok(0) => (),
            Ok(moved) => {
                log::info!("moved {moved} JIT kernels out of retired generations");
                self.stats.jit_relocations += 1;
                self.stats.jit_kernels_moved += moved;
            }
            Err(e) => log::warn!("relocating JIT kernels: {e:#}"),
        }
        self.stats.jit_generations += jit.retired() - retired;
    }

    /// The definition `id` was deleted: forget its kernels (and any kernel
    /// whose resolutions name it) at the next link or cycle start.
    pub(crate) fn forget_def(&mut self, id: LambdaId) {
        let raw = id.inner();
        match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) => {
                if em.mentions_def(raw) {
                    self.dead.insert(raw);
                }
            }
            EmissionSlot::Root(None) => (),
            EmissionSlot::Task(_)
            | EmissionSlot::NonEmitting
            | EmissionSlot::Local(_) => {
                self.dead.insert(raw);
            }
        }
    }

    /// Record a fusion failure under the current top-level compile root.
    pub(crate) fn record_failure(
        &mut self,
        spec: &Expr,
        reason: &str,
        load: &crate::env::ActiveLoads,
    ) {
        if self.reusing() {
            return;
        }
        self.sweep_retired_failures();
        if let Some(top) = self.top_id {
            self.failure_tops.insert(top);
        }
        let load = load.called_in(&self.def_load);
        if !load.is_empty() {
            self.has_load_failures = true;
        }
        self.stats.record_failure(spec, reason, self.top_id, load);
    }

    /// Whether [`Self::forget_failures`] tracks any failure or handler tops
    /// that require reading an unloaded `LazySpec` during node deletion.
    pub(crate) fn needs_forget_id(&mut self) -> bool {
        if !self.failure_tops.is_empty() {
            return true;
        }
        match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) => em.has_tops(),
            EmissionSlot::Root(None) => false,
            EmissionSlot::Task(_)
            | EmissionSlot::NonEmitting
            | EmissionSlot::Local(_) => true,
        }
    }

    /// Drop every fusion failure recorded under `top_id` when that root is
    /// deleted, releasing its retained `Arc<Origin>` source text.
    pub(crate) fn forget_failures(&mut self, top_id: ExprId) {
        self.sweep_retired_failures();
        match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) => {
                if em.mentions_top(top_id) {
                    self.dead_tops.insert(top_id);
                }
            }
            EmissionSlot::Root(None) => (),
            EmissionSlot::Task(_)
            | EmissionSlot::NonEmitting
            | EmissionSlot::Local(_) => {
                self.dead_tops.insert(top_id);
            }
        }
        if !self.failure_tops.remove(&top_id) {
            return;
        }
        let mut bound = self.bound_failures.lock();
        self.stats.failed.retain(|f| {
            if f.top_id == Some(top_id) {
                bound.remove(&(f.source.clone(), f.reason.clone()));
                false
            } else {
                true
            }
        });
    }

    /// Start compiling every region fused since the last link while
    /// fusion goes on; they install at the next link or batch.
    pub(crate) fn link_batch(&mut self) {
        self.with_jit(emit::Jit::link_batch)
    }

    fn with_jit(
        &mut self,
        f: impl FnOnce(&mut emit::Jit, Vec<emit::Pending>, emit::Records),
    ) {
        let work = match self.emission.get_mut() {
            EmissionSlot::Root(Some(em)) | EmissionSlot::Local(Some(em)) => {
                Some(em.take_pending())
            }
            EmissionSlot::Root(None) | EmissionSlot::Local(None) => None,
            EmissionSlot::Task(_) | EmissionSlot::NonEmitting => {
                panic!("only a root or local context links")
            }
        };
        let Some((pending, records)) = work else { return };
        let mut jit = self.jit.lock();
        let JitSlot::Built(jit) = &mut *jit else { return };
        let retired = jit.retired();
        f(jit, pending, records);
        self.stats.jit_generations += jit.retired() - retired;
    }

    /// A slot walk: its source was checked when the prototype fused.
    pub(crate) fn reusing(&self) -> bool {
        matches!(self.share, Some(share::Share::Reuse { .. }))
    }

    /// A prototype walk collecting attempts into a share table.
    pub(crate) fn collecting(&self) -> bool {
        matches!(self.share, Some(share::Share::Collect { .. }))
    }

    pub fn new() -> Self {
        Self {
            jit: Arc::new(parking_lot::Mutex::new(JitSlot::Unbuilt)),
            emission: parking_lot::Mutex::new(EmissionSlot::Root(None)),
            stats: FusionStats::default(),
            top_id: None,
            share: None,
            dead: IntSet::default(),
            dead_handlers: IntSet::default(),
            dead_tops: IntSet::default(),
            failure_tops: IntSet::default(),
            has_load_failures: false,
            def_load: crate::env::ActiveLoads::default(),
            fuse_depth: 0,
            fingerprints: Arc::new(parking_lot::Mutex::new(Fingerprints::default())),
            bound_failures: Arc::new(parking_lot::Mutex::new(AHashSet::default())),
            serial: false,
        }
    }
}

/// One free-var input slot resolved during walker analysis.
#[derive(Debug, Clone)]
pub(crate) struct FreeVarInput {
    pub(crate) bind_id: BindId,
    pub(crate) name: ArcStr,
    /// Kernel-input classification, computed once from the binding's type.
    pub(crate) kind: ParamKind,
    /// Full graphix type, needed by the runtime feeder Node.
    pub(crate) typ: Type,
}

/// External inputs of a region in structural first-appearance order,
/// together with the slot index assigned to each external `Ref`
/// occurrence visited in deterministic walk order.
pub(crate) struct RegionInputs {
    pub(crate) inputs: LPooled<Vec<FreeVarInput>>,
    pub(crate) ref_slots: LPooled<Vec<u32>>,
    pub(crate) all_mapped: bool,
}

/// Collect every external Ref of the subtree (referenced but not bound
/// inside it) and resolve each to a [`FreeVarInput`], ordered by first
/// appearance in the region's deterministic structural walk rather than
/// global `BindId` order. A statically resolved lambda's captures surface
/// here through `CallSite::refs`, which is what makes capture forwarding
/// automatic. Slots with no kernel-input representation are skipped;
/// emitting such a Ref later fails the build.
pub(crate) fn collect_region_inputs(subtree: &Node, ctx: &CompileCtx) -> RegionInputs {
    let mut refs = Refs::default();
    subtree.refs(&mut refs);
    let mut ext: LPooled<nohash::IntMap<BindId, FreeVarInput>> = LPooled::take();
    refs.with_external_refs(|id| {
        if ext.contains_key(&id) {
            return;
        }
        if let Some(fv) = free_var_input(id, ctx) {
            ext.insert(id, fv);
        }
    });
    let mut inputs: LPooled<Vec<FreeVarInput>> = LPooled::take();
    let mut ref_slots: LPooled<Vec<u32>> = LPooled::take();
    if ext.is_empty() {
        return RegionInputs { inputs, ref_slots, all_mapped: true };
    }
    let mut slot_of: LPooled<nohash::IntMap<BindId, u32>> = LPooled::take();
    let mut visit_id = |id: BindId| {
        if let Some(&slot) = slot_of.get(&id) {
            ref_slots.push(slot);
        } else if let Some(fv) = ext.remove(&id) {
            let slot = inputs.len() as u32;
            slot_of.insert(id, slot);
            inputs.push(fv);
            ref_slots.push(slot);
        }
    };
    for_each_reachable_node(subtree, &mut |n| match n.view() {
        NodeView::Ref(r) => visit_id(r.id),
        NodeView::FusedKernel(k) => {
            for feeder in k.feeders() {
                if let NodeView::Ref(r) = feeder.view() {
                    visit_id(r.id);
                }
            }
        }
        _ => (),
    });
    let all_mapped = ext.is_empty();
    if !all_mapped {
        let mut rest: LPooled<Vec<FreeVarInput>> =
            ext.drain().map(|(_, fv)| fv).collect();
        rest.sort_by_key(|fv| fv.bind_id);
        inputs.extend(rest.drain(..));
    }
    RegionInputs { inputs, ref_slots, all_mapped }
}

/// Resolve binding `id` to its [`FreeVarInput`], or `None` if its type
/// has no kernel-input representation.
pub(crate) fn free_var_input(id: BindId, ctx: &CompileCtx) -> Option<FreeVarInput> {
    let b = ctx.env.by_id.get(&id)?;
    // The feeder keeps the unresolved type; only the slot classification
    // needs the concrete rep.
    let frozen = lowering::freeze_in_env(&b.typ, &ctx.env)?;
    let kind = lowering::param_kind(&frozen)?;
    Some(FreeVarInput {
        bind_id: id,
        name: ArcStr::from(b.name.as_str()),
        kind,
        typ: b.typ.clone(),
    })
}

/// The single definition of "tail position". A body root is a tail
/// position; tailness propagates through a `Block`'s last child (unless
/// a `catch` covers it), an `ExplicitParens`' inner node and every
/// `Select` arm body, and stops at a `Leaf`. The analysis walks and the kernel emitter must agree on
/// this set, so all of them match on this enum.
pub(crate) enum TailPosition<'a> {
    Block(&'a node::Block),
    Parens(&'a node::ExplicitParens),
    Select(&'a node::select::Select),
    Leaf(&'a Node),
}

pub(crate) fn tail_position<'a>(node: &'a Node) -> TailPosition<'a> {
    match node.view() {
        NodeView::Block(b) if !b.value_is_caught() => TailPosition::Block(b),
        NodeView::ExplicitParens(ep) => TailPosition::Parens(ep),
        NodeView::Select(s) => TailPosition::Select(s),
        _ => TailPosition::Leaf(node),
    }
}

/// Call `f` on each tail-position leaf of `node`; returns whether any
/// call returned true. Every Select arm is visited (no short-circuit).
pub(crate) fn for_each_tail_leaf<'a>(
    node: &'a Node,
    f: &mut impl FnMut(&'a Node) -> bool,
) -> bool {
    match tail_position(node) {
        TailPosition::Block(b) => {
            b.children.last().is_some_and(|c| for_each_tail_leaf(c, f))
        }
        TailPosition::Parens(ep) => for_each_tail_leaf(&ep.n, f),
        TailPosition::Select(s) => {
            let mut any = false;
            for (_, body) in s.arms.iter() {
                any |= for_each_tail_leaf(body, f);
            }
            any
        }
        TailPosition::Leaf(n) => f(n),
    }
}

/// Visit `node` and every reachable descendant, pre-order. The
/// `NodeView` match is exhaustive on purpose. Lambda bodies are not
/// descended (a body compiles per call site) and `FusedKernel` descends
/// into its non-`Ref` feeders.
pub(crate) fn for_each_node<'a>(node: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    crate::stack::ensure_sufficient(|| for_each_node_inner(node, f))
}

fn for_each_node_inner<'a>(node: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    f(node);
    for_each_child(node, &mut |c| for_each_node(c, f));
}

/// A binary operator's operands and the fork point over them.
pub(crate) fn binary_operands<'a>(
    view: &NodeView<'a>,
) -> Option<(&'a Node, &'a Node, &'a crate::cost::ForkSite)> {
    use NodeView as V;
    Some(match view {
        V::Add(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Sub(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Mul(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Div(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Mod(n) => (&n.lhs, &n.rhs, &n.fork),
        V::CheckedAdd(n) => (&n.lhs, &n.rhs, &n.fork),
        V::CheckedSub(n) => (&n.lhs, &n.rhs, &n.fork),
        V::CheckedMul(n) => (&n.lhs, &n.rhs, &n.fork),
        V::CheckedDiv(n) => (&n.lhs, &n.rhs, &n.fork),
        V::CheckedMod(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Eq(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Ne(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Lt(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Gt(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Lte(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Gte(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Cmp(n) => (&n.lhs, &n.rhs, &n.fork),
        V::And(n) => (&n.lhs, &n.rhs, &n.fork),
        V::Or(n) => (&n.lhs, &n.rhs, &n.fork),
        _ => return None,
    })
}

/// The children of `node`, the one child step every walk takes, in a
/// deterministic order. For a fused kernel, only feeders that are not
/// bare `Ref` reads are visited: fed subtrees can still hold effects,
/// references, lambdas, or unfused calls.
pub(crate) fn for_each_child<'a>(node: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    if let NodeView::FusedKernel(k) = node.view() {
        for feeder in k.feeders() {
            if !matches!(feeder.view(), NodeView::Ref(_)) {
                f(feeder);
            }
        }
        return;
    }
    node.for_each_child(f)
}

pub(crate) fn for_each_emitted_node<'a>(node: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    for_each_emitted_node_in(node, &mut |n, _| f(n))
}

/// The collection callback instances whose bodies hold a node a kernel
/// runs inline, outermost first.
type Owners<'a> = SmallVec<[&'a GXLambda; 4]>;

/// [`for_each_emitted_node`], each node with the collection callback
/// instances whose bodies hold it, outermost first, none for `node`'s own.
pub(crate) fn for_each_emitted_node_in<'a>(
    node: &'a Node,
    f: &mut dyn FnMut(&'a Node, &[&'a GXLambda]),
) {
    let mut stack: LPooled<Vec<(&'a Node, Owners<'a>)>> = LPooled::take();
    stack.push((node, SmallVec::new()));
    while let Some((node, owners)) = stack.pop() {
        let mut inline: LPooled<Vec<(&'a Node, Owners<'a>)>> = LPooled::take();
        for_each_node(node, &mut |node| {
            f(node, &owners);
            if let Some(callback) = inline_callback(node) {
                let mut held = owners.clone();
                held.push(callback);
                inline.push((callback.body(), held));
            }
        });
        stack.extend(inline.drain(..));
    }
}

/// The collection callback a kernel emitting `node` runs inline: the
/// loop's at a region rooted at a collection-bodied lambda's body, or the
/// loop's of the lambda a call resolves to.
pub(crate) fn inline_callback<'a>(node: &'a Node) -> Option<&'a GXLambda> {
    match node.view() {
        NodeView::CallSite(callsite) => match callsite.resolved_apply()? {
            ApplyView::Lambda(lambda) => lambda.inline_callback(),
            _ => None,
        },
        _ => loop_callback(node),
    }
}

/// Every node a kernel built from `node` would run: the emitted nodes
/// and, through each statically-resolved lambda call, the callee's
/// body, each body once.
pub(crate) fn for_each_reachable_node<'a>(node: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    let mut stack: LPooled<Vec<&'a Node>> = LPooled::take();
    stack.push(node);
    while let Some(body) = stack.pop() {
        if !seen.insert(body as *const Node as usize) {
            continue;
        }
        let mut callees: LPooled<Vec<&'a Node>> = LPooled::take();
        for_each_emitted_node(body, &mut |n| {
            f(n);
            let NodeView::CallSite(cs) = n.view() else { return };
            if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                callees.push(g.body());
            }
        });
        stack.extend(callees.drain(..));
    }
}

/// A `?` under a handler.
pub(crate) fn raises_to_handler(n: &Node) -> bool {
    matches!(n.view(), NodeView::Qop(q) if q.handler().is_some())
}

/// Whether evaluating `node` can raise to a handler: a `?` under one
/// that it reaches through statically resolved calls, a call with no
/// static target, or a builtin handed a function argument whose callback
/// body no walk sees.
pub(crate) fn may_raise_to_handler(node: &Node, ctx: &CompileCtx) -> bool {
    let mut any = false;
    for_each_reachable_node(node, &mut |n| {
        any |= raises_to_handler(n)
            || matches!(n.view(), NodeView::CallSite(cs) if match cs.resolved_apply() {
                None | Some(ApplyView::Opaque) => true,
                Some(ApplyView::Lambda(_)) => false,
                Some(ApplyView::BuiltIn(_)) => cs.args.values().any(|a| {
                    a.node.as_ref().is_some_and(|n| n.typ().is_function(&ctx.env))
                }),
            })
    });
    any
}

/// The callee of one statically-resolved lambda call site in a region
/// being compiled, recorded by [`discover_lambda_calls`] and consumed by
/// `CallSite::emit_clif` to emit a CLIF `call` against it: the cached
/// kernel every site reaching it shares.
pub type LambdaCallInfo = triomphe::Arc<lowering::CachedKernel>;

/// A body's statically resolved lambda calls ([`discover_lambda_calls`]):
/// each call site by id, and each prototype call a loop's slots make of a
/// recursion its collection's call names bare by the prototype's id and
/// that name, since every instance of a collection shares the prototype's
/// id.
#[derive(Default)]
pub struct LambdaSites {
    calls: LPooled<nohash::IntMap<ExprId, LambdaCallInfo>>,
    loops: LPooled<ahash::AHashMap<(ExprId, BindId), LambdaCallInfo>>,
}

impl LambdaSites {
    /// The callee of the call site `id`.
    pub(crate) fn call(&self, id: ExprId) -> Option<&LambdaCallInfo> {
        self.calls.get(&id)
    }

    /// The callee of the prototype call `id` a loop's slots make of the
    /// recursion `name`.
    pub(crate) fn loop_call(&self, id: ExprId, name: BindId) -> Option<&LambdaCallInfo> {
        self.loops.get(&(id, name))
    }

    pub(crate) fn values(&self) -> impl Iterator<Item = &LambdaCallInfo> {
        self.calls.values().chain(self.loops.values())
    }

    /// Record `info` for the call `id`, made through `name` where it is a
    /// loop's prototype call; false where that call has another kernel.
    fn record(&mut self, id: ExprId, name: Option<BindId>, info: LambdaCallInfo) -> bool {
        let key = kernel_abi::kernel_key(&info.kernel);
        let had = match name {
            Some(name) => self.loops.entry((id, name)).or_insert(info),
            None => self.calls.entry(id).or_insert(info),
        };
        kernel_abi::kernel_key(&had.kernel) == key
    }
}

/// A discovered callee's body Node + self-call info. The body reference
/// is live through this region's resolved `GXLambda` for the duration
/// of `try_fuse`.
pub struct CalleeBody<'n> {
    pub body: &'n Node,
    /// `Some((self_bind, info))` for a self-recursive callee: non-tail
    /// self-calls emit through the lambda-call path against the
    /// kernel's own FuncRef; tail-position ones become the rebind loop.
    pub self_call: Option<(BindId, LambdaCallInfo)>,
    /// This callee body's own statically-resolved lambda call sites;
    /// empty for a leaf callee.
    pub sites: LambdaSites,
    /// This callee body's own builtin/cast/qop Apply sites.
    pub apply_sites: nohash::IntMap<ExprId, lowering::BuiltinCallSiteInfo>,
    /// This body's formal ids for the kernel's, where the kernel was
    /// cached from another instance of the definition: old to new.
    pub params: SmallVec<[(BindId, BindId); 4]>,
    /// This instance's destructured formal patterns paired with their
    /// kernel param slot and frozen type.
    pub destructured_formals: SmallVec<[lowering::DestructuredFormal<'n>; 2]>,
    /// Region-input bindings this callee loads directly from wire slot 3.
    pub region_captures: Vec<lowering::RegionCapture>,
}

/// What [`discover_lambda_calls`] found in a region.
pub(crate) struct Discovery<'n> {
    /// The root's call sites.
    pub(crate) sites: LambdaSites,
    /// Every callee in the closure, in discovery order, by kernel
    /// identity.
    pub(crate) callees: LPooled<Vec<(kernel_abi::KernelKey, Arc<KernelSig>)>>,
    /// Each callee's body, self-call info and own call sites, by kernel
    /// identity.
    pub(crate) bodies: BTreeMap<kernel_abi::KernelKey, CalleeBody<'n>>,
    /// The decorated nodes a successful build absorbs.
    pub(crate) decorated: LPooled<Vec<&'n Node>>,
    /// Call sites whose lambda has no kernel, with the reason.
    pub(crate) refused: LPooled<Vec<(&'n Expr, CompactString)>>,
    /// A site two instances of one callback in the region call with
    /// different kernels: emission finds a site by id, so the region
    /// refuses.
    pub(crate) collided: Option<&'n Expr>,
    /// The collection-bodied instances the region runs as loops.
    pub(crate) loops: Loops<'n>,
    /// Parent-body `let` bindings captured by callees, mapped to their slot
    /// index in the region capture array (`>= inputs.len()`).
    pub(crate) parent_let_slots: nohash::IntMap<BindId, u32>,
    /// Number of extra `(disc, payload)` slots past `inputs.len()` needed for
    /// `parent_let_slots`.
    pub(crate) capture_slots: usize,
}

/// Collection-bodied instances by instance: the loop a call sharing one
/// (`CallSite::shared_loop_callback`) runs.
pub(crate) type Loops<'n> = nohash::IntMap<LambdaInstanceId, &'n GXLambda>;

/// Walk the region collecting every statically-resolved lambda call
/// site, building (or cache-hitting) each callee's kernel signature
/// transitively: a built callee's own body is scanned in turn. A lambda
/// that fails to build is not recorded; its call site bails at emission
/// and the region de-fuses (never a partial kernel). A callee already
/// in `bodies` is not re-scanned, which closes self- and mutual
/// recursion. A self-call of a self-recursive collection callback the
/// loop emits inline, from its body or a callback inline in it, calls
/// that callback instance's kernel; where `root` is the body of `own`, a
/// self-recursive instance, the root's other self-calls call `own`'s
/// kernel, which runs the rest of the recursion. A loop whose callback is
/// a recursion's bare name makes its prototype's call, through that name,
/// recorded under the prototype's id, as does a call sharing the instance
/// of a loop the region runs around it.
pub(crate) fn discover_lambda_calls<'n>(
    root: &'n Node,
    own: Option<&'n GXLambda>,
    inputs: &[FreeVarInput],
    ctx: &CompileCtx,
) -> Discovery<'n> {
    let collect_decorated = !ctx.attr_census.lock().is_empty();
    let mut d = Discovery {
        sites: LambdaSites::default(),
        callees: LPooled::take(),
        bodies: BTreeMap::new(),
        decorated: LPooled::take(),
        refused: LPooled::take(),
        collided: None,
        loops: nohash::IntMap::default(),
        parent_let_slots: nohash::IntMap::default(),
        capture_slots: 0,
    };
    let mut region_inputs: LPooled<nohash::IntMap<BindId, u32>> = LPooled::take();
    for (i, fv) in inputs.iter().enumerate() {
        region_inputs.insert(fv.bind_id, i as u32);
    }
    // `own`'s formals are rebound on recursive calls of `own`, so nested
    // closures capturing them must receive them as params, not from the
    // enclosing region's input array.
    if let Some(g) = own {
        for pat in g.args() {
            pat.ids(&mut |id| {
                region_inputs.remove(&id);
            });
        }
    }
    let base_inputs = inputs.len() as u32;
    let mut next_slot = base_inputs;
    let mut candidate_lets: LPooled<nohash::IntMap<BindId, u32>> = LPooled::take();
    // Direct top-level single-bind non-function `let`s of `root`'s outermost
    // block spine execute unconditionally before subsequent statements and
    // stay owned until the parent returns, so callees can borrow them from
    // wire slot 3. Skip `own.is_some()` (a self-recursive `own` body re-enters
    // per activation) and any `<-`-written binding.
    if own.is_none() {
        let mut spine = root;
        loop {
            match spine.view() {
                NodeView::ForkControl(fc) => spine = &fc.n,
                NodeView::ExplicitParens(ep) => spine = &ep.n,
                _ => break,
            }
        }
        if let NodeView::Block(blk) = spine.view() {
            let init = blk.children.split_last().map_or(&[][..], |(_, init)| init);
            for child in init {
                if let NodeView::Bind(bind) = child.view()
                    && let Some(id) = bind.pattern.single_bind_id()
                    && !ctx.var_written(id)
                    && !region_inputs.contains_key(&id)
                    && ctx
                        .env
                        .by_id
                        .get(&id)
                        .is_some_and(|b| !b.typ.is_function(&ctx.env))
                {
                    region_inputs.insert(id, next_slot);
                    candidate_lets.insert(id, next_slot);
                    next_slot += 1;
                }
            }
        }
    }
    let region_id = NEXT_REGION_ID.fetch_add(1, Ordering::Relaxed);
    // The second field says where a body's discovered sites land:
    // `None` = the root, `Some(ptr)` = that callee's `CalleeBody.sites`.
    let mut worklist: LPooled<Vec<(&'n Node, Option<kernel_abi::KernelKey>)>> =
        LPooled::take();
    worklist.push((root, None));
    let mut reads = lowering::ReadsMemo::default();
    let own = own.and_then(|g| Some((g, g.self_bind()?, &**g.typ())));
    while let Some((body, target)) = worklist.pop() {
        let mut local_sites = LambdaSites::default();
        let mut enqueue: LPooled<Vec<(&'n Node, kernel_abi::KernelKey)>> =
            LPooled::take();
        for_each_emitted_node_in(body, &mut |n, owners| {
            if collect_decorated
                && n.spec().dec.as_ref().is_some_and(|dec| !dec.attrs.is_empty())
            {
                d.decorated.push(n);
            }
            let NodeView::CallSite(cs) = n.view() else {
                return;
            };
            if let Some(ApplyView::Lambda(g)) = cs.resolved_apply()
                && g.inline_callback().is_some()
            {
                d.loops.insert(g.instance_id(), g);
            }
            let shared = || {
                let g = *d.loops.get(&cs.static_target()?.instance)?;
                cs.shared_loop_callback(g)
            };
            // a loop whose callback is a recursion's bare name makes, in
            // each slot, its prototype's call of that recursion
            let looped = cs.recursion_callback().or_else(shared);
            let (cs, through) = match looped {
                Some((call, name)) => (call, Some(name)),
                None => match cs.fnode().view() {
                    NodeView::Ref(r) => (cs, Some(r.id)),
                    _ => (cs, None),
                },
            };
            let calls = |bind: BindId| through == Some(bind);
            let holder = owners.iter().rev().find(|g| g.self_bind().is_some_and(calls));
            let (g, site_ftype) = match (cs.resolved_apply(), holder, &own) {
                (Some(ApplyView::Lambda(g)), _, _) => match cs.resolved_ftype() {
                    Some(t) => (g, t),
                    None => return,
                },
                (None, Some(g), _) => (*g, &**g.typ()),
                (None, _, Some((g, bind, ftype))) if target.is_none() && calls(*bind) => {
                    (*g, *ftype)
                }
                _ => return,
            };
            // A collection-bodied lambda is emitted inline at its call site.
            if matches!(g.body().view(), NodeView::MapQ(_) | NodeView::FoldQ(_)) {
                return;
            }
            // The source name labels the emitted symbol only; resolution
            // is by kernel identity.
            let name: ArcStr = match &cs.fnode.spec().kind {
                ExprKind::Ref { name } => match lowering::ident_of(name) {
                    Some(ident) => ArcStr::from(ident),
                    None => ArcStr::from(AsRef::<str>::as_ref(&name.0)),
                },
                _ => literal!("lambda"),
            };
            // The site's resolved FnType keys the kernel cache.
            let cached = match lowering::build_lambda_kernel(
                g,
                site_ftype,
                &name,
                ctx,
                &region_inputs,
                region_id,
                &mut reads,
            ) {
                Ok(cached) => cached,
                Err(why) => {
                    let reason = format_compact!("lambda `{name}` has no kernel: {why}");
                    d.refused.push((n.spec(), reason));
                    return;
                }
            };
            let ptr = kernel_abi::kernel_key(&cached.kernel);
            // A repeat reach (a self-call or mutual back-edge) records
            // the site but does not re-enqueue the body.
            if !d.bodies.contains_key(&ptr) {
                d.callees.push((ptr, cached.kernel.clone()));
                d.bodies.insert(
                    ptr,
                    CalleeBody {
                        body: g.body(),
                        self_call: cached.self_call.map(|sb| (sb, cached.clone())),
                        sites: LambdaSites::default(),
                        apply_sites: cached.apply_sites.clone(),
                        params: lowering::rebound_formals(g, &cached.kernel),
                        destructured_formals: lowering::destructured_formals(g, &cached),
                        region_captures: cached.region_captures.clone(),
                    },
                );
                enqueue.push((g.body(), ptr));
            }
            if !local_sites.record(cs.spec().id, looped.map(|(_, name)| name), cached) {
                d.collided.get_or_insert(n.spec());
            }
        });
        match target {
            None => d.sites = local_sites,
            Some(ptr) => {
                if let Some(cb) = d.bodies.get_mut(&ptr) {
                    cb.sites = local_sites;
                }
            }
        }
        worklist.extend(enqueue.drain(..).map(|(body, ptr)| (body, Some(ptr))));
    }
    if !candidate_lets.is_empty() && !d.bodies.is_empty() {
        let mut max_slot: Option<u32> = None;
        for cb in d.bodies.values() {
            for rc in &cb.region_captures {
                if rc.slot_idx >= base_inputs
                    && candidate_lets.get(&rc.bind_id) == Some(&rc.slot_idx)
                {
                    d.parent_let_slots.insert(rc.bind_id, rc.slot_idx);
                    max_slot = Some(max_slot.map_or(rc.slot_idx, |m| m.max(rc.slot_idx)));
                }
            }
        }
        if let Some(max) = max_slot {
            d.capture_slots = (max + 1 - base_inputs) as usize;
        }
    }
    d
}

/// Resolve any deferred collection callees inside `node` (and inside
/// resolved callee bodies reachable from `node`) so a fusion attempt
/// about to compile or reuse a kernel for `node` sees them.
fn materialize_deferred_collections(
    node: &mut Node,
    ctx: &mut CompileCtx,
) -> anyhow::Result<()> {
    ctx.with_deferred_budget(|ctx| materialize_deferred_collections_inner(node, ctx))
}

fn materialize_deferred_collections_inner(
    node: &mut Node,
    ctx: &mut CompileCtx,
) -> anyhow::Result<()> {
    crate::stack::ensure_sufficient(|| {
        if let Some(p) = node.as_prune_mut() {
            let boundary = p.boundary_ref().clone();
            return ctx.in_boundary(Some(&boundary), |ctx| {
                materialize_deferred_collections_inner(p.child_mut(), ctx)
            });
        }
        if let Some(cs) = node.downcast_mut::<CallNode>().and_then(CallNode::call_mut) {
            cs.resolve_deferred_collection(ctx)?;
            if let Some(apply) = cs.callee.apply_mut() {
                let mut err = None;
                apply.for_each_body_mut(&mut |body| {
                    if err.is_none()
                        && let Err(e) = materialize_deferred_collections_inner(body, ctx)
                    {
                        err = Some(e);
                    }
                });
                if let Some(e) = err {
                    return Err(e);
                }
            }
        }
        let mut err = None;
        node.for_each_child_mut(&mut |child| {
            if err.is_none()
                && let Err(e) = materialize_deferred_collections_inner(child, ctx)
            {
                err = Some(e);
            }
        });
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    })
}

fn prepare_for_try_fuse(node: &mut Node, ctx: &mut CompileCtx) -> anyhow::Result<()> {
    if !region_is_candidate(node) {
        return Ok(());
    }
    if ctx.fusion.reusing() {
        if !share::next_is_fused(ctx, node.spec().id) {
            return Ok(());
        }
    } else if freeze_region_return(node.typ(), &ctx.env).is_none() {
        return Ok(());
    }
    materialize_deferred_collections(node, ctx)
}

/// The fusion visit protocol for one `Node`: try to fuse the whole
/// subtree via [`try_fuse`]; otherwise recurse into the node's own
/// `fuse`. The replacement is swapped in here because a node cannot
/// replace itself behind `&mut self`. Top-down order gives maximality:
/// the highest subtree that fuses is spliced and nothing below it is
/// attempted. `FusionDisabled` is checked once in [`crate::compile`].
pub fn fuse(child: &mut Node, ctx: &mut CompileCtx) -> anyhow::Result<()> {
    let outermost = ctx.fusion.fuse_depth == 0;
    if outermost && !ctx.fusion.reusing() {
        ctx.fusion.prune_dead_handlers(&ctx.env);
    }
    ctx.fusion.fuse_depth += 1;
    let res = if let Some(p) = child.as_prune_mut() {
        p.fuse_child(ctx)
    } else {
        prepare_for_try_fuse(child, ctx).and_then(|()| {
            let attempt = try_fuse(child, None, ctx)?;
            take_attempt(child, attempt, ctx)
        })
    };
    ctx.fusion.fuse_depth -= 1;
    res
}

/// [`fuse`] for the body of the instance `g`. A self-recursive instance's
/// body is tried as a region whose self-calls call `g`'s own kernel, so
/// one kernel runs the recursion of an instance bound at run time, as it
/// does a call that names the definition.
pub(crate) fn fuse_instance_body(
    g: &mut GXLambda,
    ctx: &mut CompileCtx,
) -> anyhow::Result<()> {
    if g.self_bind().is_none() {
        let is_collection = matches!(
            g.body().as_prune().map_or(g.body(), |p| p.child()).view(),
            NodeView::MapQ(_) | NodeView::FoldQ(_)
        );
        if is_collection {
            return share::in_collection_callee(ctx, |ctx| fuse(g.body_mut(), ctx));
        }
        return fuse(g.body_mut(), ctx);
    }
    match g.body().as_prune().map(|p| p.boundary_ref().clone()) {
        Some(boundary) => ctx.in_boundary(Some(&boundary), |ctx| fuse_own_body(g, ctx)),
        None => fuse_own_body(g, ctx),
    }
}

fn fuse_own_body(g: &mut GXLambda, ctx: &mut CompileCtx) -> anyhow::Result<()> {
    {
        let body = g.body_mut();
        let root = match body.as_prune().is_some() {
            true => body.as_prune_mut().expect("a boundary").child_mut(),
            false => body,
        };
        prepare_for_try_fuse(root, ctx)?;
    }
    let attempt = {
        let body = g.body();
        let root = body.as_prune().map_or(body, |p| p.child());
        try_fuse(root, Some(&*g), ctx)?
    };
    let body = g.body_mut();
    let root = match body.as_prune().is_some() {
        true => body.as_prune_mut().expect("a boundary").child_mut(),
        false => body,
    };
    take_attempt(root, attempt, ctx)
}

/// Splice the kernel `attempt` built in for `child`, else fuse `child`
/// with its arguments fed, else by its parts.
fn take_attempt(
    child: &mut Node,
    attempt: FusionAttempt,
    ctx: &mut CompileCtx,
) -> anyhow::Result<()> {
    let blocker = match attempt {
        FusionAttempt::Fused(new) => {
            if let NodeView::FusedKernel(k) = new.view() {
                k.plan_fork(ctx);
            }
            ctx.discard(std::mem::replace(child, new));
            check_node_attributes(child, ctx)?;
            return Ok(());
        }
        FusionAttempt::Refused(blocker) => blocker,
    };
    if let Some(new) = try_fuse_feeding_args(child, ctx, blocker)? {
        if let NodeView::FusedKernel(k) = new.view() {
            k.plan_fork(ctx);
        }
        ctx.discard(std::mem::replace(child, new));
        check_node_attributes(child, ctx)?;
        return Ok(());
    }
    descend(child, ctx)
}

/// The scope of the bindings that name a fed argument: no source can
/// name it.
static FED_ARGS: LazyLock<ModPath> = LazyLock::new(|| ModPath::from(["#fed"]));

/// A lambda call whose arguments do not all fuse (an effect, a stateful
/// builtin) fuses with each such argument as a feeder: the node-walk
/// runs it and the kernel reads its production as an input, as it would
/// read a `let` bound to the argument. An argument is fed when discovery
/// refuses it or it holds the blocker an attempt names; the call is
/// tried again while each refusal names a blocker in an argument not fed
/// yet.
fn try_fuse_feeding_args(
    child: &mut Node,
    ctx: &mut CompileCtx,
    blocker: Option<ExprId>,
) -> anyhow::Result<Option<Node>> {
    let root_id = child.spec().id;
    let reusing = ctx.fusion.reusing();
    let res = try_fuse_feeding_args_inner(child, ctx, blocker)?;
    if res.is_none() && reusing {
        share::skip_root(ctx, root_id);
    }
    Ok(res)
}

fn try_fuse_feeding_args_inner(
    child: &mut Node,
    ctx: &mut CompileCtx,
    mut blocker: Option<ExprId>,
) -> anyhow::Result<Option<Node>> {
    let root_id = child.spec().id;
    let top_id = ctx.fusion.top_id.unwrap_or(root_id);
    if ctx.fusion.reusing() {
        if share::has_fused_for_root(ctx, root_id) {
            materialize_deferred_collections(child, ctx)?;
        } else {
            return Ok(None);
        }
    } else if child
        .downcast_mut::<CallNode>()
        .and_then(CallNode::call_mut)
        .is_some_and(|cs| cs.deferred_collection(ctx).is_some())
    {
        materialize_deferred_collections(child, ctx)?;
    }
    let Some(cs) = child.downcast_mut::<CallNode>().and_then(CallNode::call_mut) else {
        return Ok(None);
    };
    if !matches!(cs.resolved_apply(), Some(ApplyView::Lambda(_))) {
        return Ok(None);
    }
    let mut feeds: SmallVec<[bool; 8]> = cs
        .args
        .values()
        .map(|arg| {
            arg.node.as_ref().is_some_and(|node| {
                let mut discovery = lowering::BuiltinCallDiscovery::default();
                lowering::walk_node_for_builtin_calls(node, ctx, &mut discovery).is_err()
            })
        })
        .collect();
    let mut tried = false;
    loop {
        let cs = child
            .downcast_mut::<CallNode>()
            .and_then(CallNode::call_mut)
            .expect("still the call");
        let mut grew = false;
        if let Some(id) = blocker {
            for (arg, feed) in cs.args.values().zip(feeds.iter_mut()) {
                if !*feed && let Some(node) = arg.node.as_ref() {
                    for_each_node(node, &mut |n| *feed |= n.spec().id == id);
                    grew |= *feed;
                }
            }
        }
        if !grew && (tried || !feeds.contains(&true)) {
            return Ok(None);
        }
        tried = true;
        // A feeder runs before the kernel, while a fused argument's raises
        // and Io calls are delivered after its run, so a fed argument that
        // raises or performs would act ahead of a fused earlier argument
        // that does: then nothing is fed.
        let last = feeds.iter().rposition(|f| *f).unwrap_or(0);
        let mut fused_effect = false;
        for (arg, feed) in cs.args.values().zip(feeds.iter()).take(last + 1) {
            let Some(node) = arg.node.as_ref() else { continue };
            match (
                *feed,
                may_raise_to_handler(node, ctx)
                    || crate::analysis::region_facts(node, ctx).io,
            ) {
                (true, true) if fused_effect => return Ok(None),
                (false, true) => fused_effect = true,
                _ => (),
            }
        }
        let mut fed: LPooled<Vec<(BindId, Node)>> = LPooled::take();
        for (arg, feed) in cs.args.values_mut().zip(feeds.iter()) {
            let Some(node) = arg.node.as_mut().filter(|_| *feed) else { continue };
            let typ = node.typ().clone();
            let (id, read) = genn::bind(ctx, &FED_ARGS, "arg", typ, top_id);
            if free_var_input(id, ctx).is_none() {
                ctx.env.unbind_variable(id);
                ctx.discard(read);
                continue;
            }
            fed.push((id, std::mem::replace(node, read)));
        }
        if fed.is_empty() {
            return Ok(None);
        }
        // the bindings name the inputs for the attempt alone: a kernel's
        // feeder replaces its read
        let ids: SmallVec<[BindId; 8]> = fed.iter().map(|(id, _)| *id).collect();
        let r = fuse_fed(child, ctx, &mut fed);
        for id in ids {
            ctx.env.unbind_variable(id);
        }
        match r? {
            FusionAttempt::Fused(new) => return Ok(Some(new)),
            FusionAttempt::Refused(b) => blocker = b,
        }
    }
}

/// One attempt at the call with its fed arguments bound; a refusal
/// restores them and names its blocker.
fn fuse_fed(
    child: &mut Node,
    ctx: &mut CompileCtx,
    fed: &mut Vec<(BindId, Node)>,
) -> anyhow::Result<FusionAttempt> {
    // Every fed argument must be an input: an argument the kernel skips
    // would drop its effect.
    let attempt = match try_fuse(child, None, ctx)? {
        FusionAttempt::Fused(mut new) => {
            let k = new.downcast_mut::<FusedKernel>().expect("try_fuse builds a kernel");
            if fed.iter().all(|(id, _)| k.has_input(*id)) {
                FusionAttempt::Fused(new)
            } else {
                ctx.discard(new);
                FusionAttempt::Refused(None)
            }
        }
        refused @ FusionAttempt::Refused(_) => refused,
    };
    match attempt {
        FusionAttempt::Fused(mut new) => {
            let kernel = new.downcast_mut::<FusedKernel>().expect("checked above");
            for (id, mut node) in fed.drain(..) {
                fuse_parts([&mut node], ctx)?;
                kernel.feed(ctx, id, node);
            }
            Ok(FusionAttempt::Fused(new))
        }
        refused @ FusionAttempt::Refused(_) => {
            let cs = child
                .downcast_mut::<CallNode>()
                .and_then(CallNode::call_mut)
                .expect("still the call");
            for arg in cs.args.values_mut() {
                let Some(node) = arg.node.as_mut() else { continue };
                let NodeView::Ref(r) = node.view() else { continue };
                let id = r.id;
                if let Some(i) = fed.iter().position(|(fid, _)| *fid == id) {
                    let (_, orig) = fed.swap_remove(i);
                    ctx.discard(std::mem::replace(node, orig));
                }
            }
            Ok(refused)
        }
    }
}

pub(crate) fn descend(child: &mut Node, ctx: &mut CompileCtx) -> anyhow::Result<()> {
    let prev = share::enter_node(ctx, child.spec().id);
    let res = child.fuse(ctx);
    share::leave_node(ctx, prev);
    if let Some(new) = res? {
        ctx.discard(std::mem::replace(child, new));
    }
    check_node_attributes(child, ctx)
}

/// Fuse the parts of a node that did not fuse as a whole: a part that
/// calls a function is tried as a region of its own ([`fuse`]), any
/// other part only descends (arithmetic over a leaf is not worth a
/// kernel). The `fuse` of every node with children that is not a
/// container ends here.
pub(crate) fn fuse_parts<'a>(
    parts: impl IntoIterator<Item = &'a mut Node>,
    ctx: &mut CompileCtx,
) -> anyhow::Result<Option<Node>> {
    fuse_each(ctx, parts, |part, calls, ctx| {
        if calls.unwrap_or_else(|| calls_a_function(part, ctx)) || asserted_native(part) {
            fuse(part, ctx)
        } else {
            descend(part, ctx)
        }
    })?;
    Ok(None)
}

/// Fuse each of `parts` through `visit`, in compile tasks when there are
/// several: the parts are disjoint subtrees, each fused against its own
/// fork of the context, the forks joined in order and the first error
/// in order the result. A collection's prototype or slot walk matches
/// its kernels by attempt order, so it runs in order. `visit` is told
/// whether its part calls a function when the partition decided it.
pub(crate) fn fuse_each<'a>(
    ctx: &mut CompileCtx,
    parts: impl IntoIterator<Item = &'a mut Node>,
    visit: fn(&mut Node, Option<bool>, &mut CompileCtx) -> anyhow::Result<()>,
) -> anyhow::Result<()> {
    let mut parts: LPooled<Vec<&'a mut Node>> = parts.into_iter().collect();
    if parts.len() < 2
        || ctx.fusion.share.is_some()
        || ctx.fusion.serial
        || crate::dbgenv::graphix_fuse_serial()
    {
        return parts.drain(..).try_for_each(|p| visit(p, None, ctx));
    }
    // a part that calls no function is not worth a task; the error is the
    // serial walk's, the first in order
    let (mut heavy, mut light): (LPooled<Vec<_>>, LPooled<Vec<_>>) =
        parts.drain(..).enumerate().partition(|(_, p)| calls_a_function(p, ctx));
    let light_err = light
        .drain(..)
        .find_map(|(i, p)| visit(p, Some(false), ctx).err().map(|e| (i, e)));
    if let Some((i, _)) = &light_err {
        heavy.retain(|(h, _)| h < i);
    }
    let first = |heavy_err: Option<(usize, anyhow::Error)>| match [light_err, heavy_err]
        .into_iter()
        .flatten()
        .min_by_key(|(i, _)| *i)
    {
        Some((_, e)) => Err(e),
        None => Ok(()),
    };
    if heavy.len() < 2
        || !ctx.control.eval_pool().is_some_and(|p| p.current_num_threads() > 1)
    {
        return first(
            heavy
                .drain(..)
                .find_map(|(i, p)| visit(p, Some(true), ctx).err().map(|e| (i, e))),
        );
    }
    let mut parts = heavy;
    // fusion records no attribute, and whether there are any decides
    // what discovery collects
    let census = ctx.attr_census.lock().clone();
    let memo = TypeMemo::current();
    let mut emission = ctx.fusion.emission()?;
    let mut work: LPooled<Vec<(usize, &mut Node, CompileCtx)>> = parts
        .drain(..)
        .map(|(i, p)| {
            let task = ctx.fork();
            *task.attr_census.lock() = census.clone();
            *task.fusion.emission.lock() = EmissionSlot::Task(emission.fork());
            (i, p, task)
        })
        .collect();
    drop(emission);
    let control = ctx.control.clone();
    let control = &*control;
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = crate::branch::Live::start(control, work.len());
    let mut results: Vec<(usize, anyhow::Result<()>)> = Vec::new();
    control.compile_forked();
    crate::branch::on_pool(control, |pool| {
        pool.map(&mut work, &mut results, |(i, n, task)| {
            crate::branch::as_part(control, tokio.as_ref(), &live, || {
                (
                    *i,
                    task.run_task(|task| {
                        TypeMemo::enter(memo.clone(), || visit(n, Some(true), task))
                    }),
                )
            })
        })
    });
    for (_, _, task) in work.drain(..) {
        task.attr_census.lock().clear();
        ctx.join(task);
        if ctx.fusion.unlinked() >= LINK_BATCH {
            ctx.fusion.link_batch();
        }
    }
    ctx.fusion.emission()?.thaw();
    first(results.drain(..).find_map(|(i, r)| r.err().map(|e| (i, e))))
}

/// A part `#[native]` decorates is a region of its own, as a `let`
/// initializer is, whatever it calls.
fn asserted_native(node: &Node) -> bool {
    let native = <crate::Native as crate::Attribute>::NAME;
    let attrs = node.spec().dec.as_ref().map(|d| &*d.attrs).unwrap_or(&[]);
    attrs.iter().any(|a| a.name == native)
}

/// Does the subtree call a lambda or run a collection operation, the
/// computations that can loop?
fn calls_a_function(node: &Node, ctx: &CompileCtx) -> bool {
    fn walk(n: &Node, ctx: &CompileCtx, calls: &mut bool) {
        *calls = match n.view() {
            NodeView::CallSite(cs) => {
                matches!(cs.resolved_apply(), Some(ApplyView::Lambda(_)))
                    || cs.deferred_collection(ctx).is_some()
            }
            NodeView::MapQ(_) | NodeView::FoldQ(_) => true,
            _ => false,
        };
        // the first call found ends the descent
        for_each_child(n, &mut |c| {
            if !*calls {
                crate::stack::ensure_sufficient(|| walk(c, ctx, calls))
            }
        });
    }
    let mut calls = false;
    walk(node, ctx, &mut calls);
    calls
}

/// Run `f` with a local emission slot when called from a runtime cycle or
/// forked branch (`NonEmitting`), linking any newly emitted kernels before
/// restoring the slot.
pub(crate) fn in_runtime_emission<T>(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    f: impl FnOnce(&mut CompileCtx) -> anyhow::Result<T>,
) -> anyhow::Result<T> {
    ctx.env.seed_typedef_refs();
    let local = matches!(*ctx.fusion.emission.lock(), EmissionSlot::NonEmitting);
    if local {
        *ctx.fusion.emission.get_mut() = EmissionSlot::Local(None);
    }
    let top = ctx.fusion.top_id.replace(top_id);
    let result = TypeMemo::scope(|| f(ctx));
    ctx.fusion.top_id = top;
    ctx.fusion.prune_dead_handlers(&ctx.env);
    if matches!(
        *ctx.fusion.emission.get_mut(),
        EmissionSlot::Root(Some(_)) | EmissionSlot::Local(Some(_))
    ) {
        ctx.fusion.link();
    } else {
        ctx.fusion.clear_pass_caches();
        ctx.fusion.sweep_retired_failures();
    }
    if local {
        *ctx.fusion.emission.get_mut() = EmissionSlot::NonEmitting;
    }
    result
}

fn with_def_load<T>(
    ctx: &mut CompileCtx,
    def: &LambdaDef,
    f: impl FnOnce(&mut CompileCtx) -> T,
) -> T {
    let next_load = def.env.load.called_in(&ctx.fusion.def_load);
    let saved_load = std::mem::replace(&mut ctx.fusion.def_load, next_load);
    let res = f(ctx);
    ctx.fusion.def_load = saved_load;
    res
}

/// Fuse omitted labeled defaults compiled for a run-time bind of `def`.
pub(crate) fn fuse_bound_defaults<'a>(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    def: &LambdaDef,
    defaults: impl IntoIterator<Item = &'a mut Node>,
) -> anyhow::Result<()> {
    with_def_load(ctx, def, |ctx| {
        in_runtime_emission(ctx, top_id, |ctx| fuse_parts(defaults, ctx).map(|_| ()))
    })
}

/// Fuse `apply`, an instance of `def` bound at run time, or give it the
/// kernels an earlier bind of a definition of its lambda expression built
/// at its [`BoundKey`]. An instance whose walk fused nothing is walked
/// again only when `asserted`: an assertion the bind reaches is checked
/// by the walk.
pub(crate) fn fuse_instance(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    def: &LambdaDef,
    apply: &mut dyn crate::Apply,
    asserted: bool,
) -> anyhow::Result<()> {
    with_def_load(ctx, def, |ctx| fuse_instance_inner(ctx, top_id, def, apply, asserted))
}

fn fuse_instance_inner(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    def: &LambdaDef,
    apply: &mut dyn crate::Apply,
    asserted: bool,
) -> anyhow::Result<()> {
    let bound_key = match apply.view() {
        ApplyView::Lambda(g) => Some(BoundKey::of(def, g, ctx)),
        _ => None,
    };
    let cached = bound_key.as_ref().and_then(|(key, _, _)| {
        let mut guard = def.shared.get().lock();
        let entry = guard.bound.get(key)?;
        if entry.is_live(ctx) {
            Some(entry.share.clone())
        } else {
            guard.bound.remove(key);
            None
        }
    });
    match cached {
        Some(Some(cached)) => {
            return share::fuse_slot(ctx, &cached, top_id, |ctx| apply.fuse(ctx));
        }
        Some(None) if !asserted => return Ok(()),
        Some(None) | None => (),
    }
    let shared = in_runtime_emission(ctx, top_id, |ctx| {
        share::fuse_prototype(ctx, |ctx| apply.fuse(ctx))
    })?;
    if let Some((key, mut callees, mut abstract_ids)) = bound_key {
        if let ApplyView::Lambda(g) = apply.view() {
            let (_, post_callees, post_abstracts) = BoundKey::of(def, g, ctx);
            for id in post_callees {
                if !callees.contains(&id) {
                    callees.push(id);
                }
            }
            for id in post_abstracts {
                if !abstract_ids.contains(&id) {
                    abstract_ids.push(id);
                }
            }
        }
        let mut guard = def.shared.get().lock();
        guard.bound.retain(|_, entry| entry.is_live(ctx));
        guard.bound.insert(key, BoundEntry { share: shared, callees, abstract_ids });
    }
    Ok(())
}

/// Dispatch each registered attribute's check ([`crate::AttributeCheckFn`])
/// on a node the fusion walk just resolved. A fused node was replaced by
/// its [`FusedKernel`], which carries the region root's spec, so
/// `#[native]` passes; a node absorbed into a larger kernel is never
/// visited, which is also a pass. Definition assertions
/// (`#[tail_recursive]`/`#[sync]`/`#[async]`) verify in `analysis::analyze`.
fn check_node_attributes(node: &Node, ctx: &CompileCtx) -> anyhow::Result<()> {
    if let Some(dec) = &node.spec().dec {
        let mut any = false;
        for attr in dec.attrs.iter() {
            if let Some(check) = ctx.lookup_attribute(&attr.name) {
                any = true;
                check(ctx, attr, node)?;
            }
        }
        if any {
            ctx.attr_dispatched.lock().insert(node.spec().id);
        }
    }
    Ok(())
}

/// The target half of the attribute checks on a node absorbed into a
/// kernel ([`crate::AttributeTargetFn`]).
fn check_attribute_targets(node: &Node, ctx: &CompileCtx) -> anyhow::Result<()> {
    if let Some(dec) = &node.spec().dec {
        for attr in dec.attrs.iter() {
            if let Some(check) = ctx.lookup_attribute_target(&attr.name) {
                check(attr, node)?;
            }
        }
    }
    Ok(())
}

pub(crate) enum FusionAttempt {
    Fused(Node),
    Refused(Option<ExprId>),
}

/// Try to fuse the whole subtree rooted at `node` into one JIT kernel,
/// `own` the self-recursive instance whose body `node` is
/// ([`discover_lambda_calls`]). Mechanics only; policy lives in each
/// node's [`Update::fuse`].
///
/// `Fused(replacement)`: a [`FusedKernel`] node the caller swaps in.
/// `Refused`: the root type has no kernel representation, the subtree
/// is an identity passthrough, or some node does not emit CLIF, with the
/// argument whose blocker a feeder retry may take, if any. Discovery
/// rejects known effects; emission validates the remaining shapes.
fn try_fuse(
    node: &Node,
    own: Option<&GXLambda>,
    ctx: &mut CompileCtx,
) -> anyhow::Result<FusionAttempt> {
    if !region_is_candidate(node) {
        return Ok(FusionAttempt::Refused(None));
    }
    let phase = profile::phase(Phase::ReturnType);
    let Some(return_type) = freeze_region_return(node.typ(), &ctx.env) else {
        if crate::dbgenv::gxdbg_freeze_ret() {
            format_with_flags(PrintFlag::DerefTVars, || {
                eprintln!("FREEZE-RET-MISS {:?} typ={}", node.spec().id, node.typ());
                Ok::<_, std::fmt::Error>(())
            })
            .ok();
        }
        let reason = format_compact!(
            "a region of type {} has no kernel return",
            Brief(node.typ())
        );
        return refuse(ctx, node.spec(), &reason);
    };
    drop(phase);
    if ctx.fusion.reusing() {
        return share::reuse(ctx, node, &return_type);
    }
    let (mut attempt, print_refs) = build_region(node, own, ctx, return_type)?;
    share::record(ctx, node, &mut attempt, print_refs);
    Ok(attempt)
}

/// The node of the region `node` fused into `kernel`, over a feeder per
/// input. Feeders register under the real top id: `Rt::ref_var` is keyed
/// `(BindId, top_id)`, and the region's interior id would strand the top
/// expression at ref count zero.
pub(crate) fn kernel_node(
    ctx: &mut CompileCtx,
    node: &Node,
    facts: crate::analysis::RegionFacts,
    inputs: &[FreeVarInput],
    kernel: Arc<KernelSig>,
    jit: emit::WrappedKernel,
) -> Node {
    ctx.fusion.clear_fingerprints();
    let top = ctx.fusion.top_id.unwrap_or(node.spec().id);
    let feeders: Box<[Node]> = inputs
        .iter()
        .map(|fv| genn::reference(ctx, fv.bind_id, fv.typ.clone(), top))
        .collect();
    let mut region = Refs::collecting_callees();
    node.refs(&mut region);
    let mut callees = region.take_inlined_callees();
    callees.sort_unstable();
    callees.dedup();
    let mut extra_refs: LPooled<Vec<BindId>> = LPooled::take();
    region.with_external_refs(|id| {
        if !inputs.iter().any(|fv| fv.bind_id == id) {
            extra_refs.push(id);
        }
    });
    extra_refs.sort_unstable();
    extra_refs.dedup();
    for &id in extra_refs.iter() {
        let reader = ctx.late_reader(top);
        ctx.record_reader(id, reader);
    }
    FusedKernel::new(
        node.spec().clone(),
        node.typ().clone(),
        facts,
        kernel,
        jit,
        feeders,
        callees.into_boxed_slice(),
        extra_refs.drain(..).collect::<Vec<_>>().into_boxed_slice(),
        top,
    )
}

fn find_capped_call(
    node: &Node,
    own: Option<&GXLambda>,
    ctx: &CompileCtx,
) -> Option<Arc<FusionBlocker>> {
    let mut visiting: LPooled<Vec<LambdaInstanceId>> = LPooled::take();
    find_capped_in_body(node, own.and_then(|g| g.self_bind()), ctx, &mut visiting).0
}

fn find_capped_in_body(
    node: &Node,
    own_bind: Option<BindId>,
    ctx: &CompileCtx,
    visiting: &mut Vec<LambdaInstanceId>,
) -> (Option<Arc<FusionBlocker>>, usize) {
    crate::stack::ensure_sufficient(|| {
        let mut found: Option<Arc<FusionBlocker>> = None;
        let mut callees: LPooled<Vec<&GXLambda>> = LPooled::take();
        let mut loops: LPooled<nohash::IntMap<LambdaInstanceId, &GXLambda>> =
            LPooled::take();
        for_each_emitted_node_in(node, &mut |n, owners| {
            if found.is_some() {
                return;
            }
            let NodeView::CallSite(cs) = n.view() else { return };
            if let Some(ApplyView::Lambda(g)) = cs.resolved_apply()
                && g.inline_callback().is_some()
            {
                loops.insert(g.instance_id(), g);
            }
            let shared = || {
                let g = *loops.get(&cs.static_target()?.instance)?;
                cs.shared_loop_callback(g)
            };
            let looped = cs.recursion_callback().or_else(shared);
            let (cs, through) = match looped {
                Some((call, name)) => (call, Some(name)),
                None => match cs.fnode().view() {
                    NodeView::Ref(r) => (cs, Some(r.id)),
                    _ => (cs, None),
                },
            };
            let calls = |bind: BindId| through == Some(bind);
            let holder = owners.iter().rev().any(|g| g.self_bind().is_some_and(calls));
            match cs.resolved_apply() {
                Some(ApplyView::Lambda(g)) => {
                    if !matches!(g.body().view(), NodeView::MapQ(_) | NodeView::FoldQ(_))
                    {
                        callees.push(g);
                    }
                }
                None if holder || own_bind.is_some_and(calls) => (),
                _ => {
                    if cs.is_capped()
                        && crate::node::callsite::static_builtin(ctx, cs).is_none()
                    {
                        found = cs.capped_blocker().map(Arc::new);
                    }
                }
            }
        });
        if found.is_some() {
            return (found, usize::MAX);
        }
        let mut min_back = usize::MAX;
        for g in callees.drain(..) {
            let id = g.instance_id();
            if let Some(cached) = ctx.fusion.fingerprints.lock().capped.get(&id).cloned()
            {
                if cached.is_some() {
                    return (cached, usize::MAX);
                }
                continue;
            }
            if let Some(pos) = visiting.iter().position(|v| *v == id) {
                min_back = min_back.min(pos);
                continue;
            }
            let my_depth = visiting.len();
            visiting.push(id);
            let (res, child_back) = find_capped_in_body(g.body(), None, ctx, visiting);
            visiting.pop();
            min_back = min_back.min(child_back);
            if res.is_some() || child_back >= my_depth {
                ctx.fusion.fingerprints.lock().capped.insert(id, res.clone());
            }
            if res.is_some() {
                return (res, usize::MAX);
            }
        }
        (None, min_back)
    })
}

fn build_region(
    node: &Node,
    own: Option<&GXLambda>,
    ctx: &mut CompileCtx,
    return_type: Type,
) -> anyhow::Result<(FusionAttempt, Option<(Box<[u32]>, bool)>)> {
    ctx.fusion.stats.attempted += 1;
    let phase = profile::phase(Phase::Builtins);
    // `apply_sites` lets `CallSite::emit_clif` lower a registered site
    // to a direct call.
    let mut discovery = lowering::BuiltinCallDiscovery::default();
    if let Err(blocker) = lowering::walk_node_for_builtin_calls(node, ctx, &mut discovery)
    {
        ctx.fusion.stats.rejected_before_emit += 1;
        return Ok((refuse(ctx, &blocker.spec, &blocker.reason)?, None));
    }
    drop(phase);
    if let Some(blocker) = find_capped_call(node, own, ctx) {
        let spec = {
            let mut inside = false;
            for_each_node(node, &mut |n| inside |= n.spec().id == blocker.spec.id);
            if inside { &blocker.spec } else { node.spec() }
        };
        ctx.fusion.stats.rejected_before_emit += 1;
        return Ok((refuse(ctx, spec, &blocker.reason)?, None));
    }
    let phase = profile::phase(Phase::Inputs);
    let RegionInputs { inputs, mut ref_slots, all_mapped } =
        collect_region_inputs(node, ctx);
    drop(phase);
    let phase = profile::phase(Phase::Callees);
    ctx.fusion.emission()?.attempt();
    let lambdas = discover_lambda_calls(node, own, &inputs, ctx);
    drop(phase);
    if let Some(spec) = lambdas.collided {
        ctx.fusion.emission()?.forget_attempt();
        if node.spec().id != spec.id {
            let reason = format_compact!(
                "two instances in one region call `{spec}`'s lambda apart"
            );
            ctx.fusion.record_failure(node.spec(), &reason, &ctx.env.lexical.load);
        }
        return Ok((
            refuse(
                ctx,
                spec,
                "two instances in one region call this site's lambda apart",
            )?,
            None,
        ));
    }
    let source_id = node.spec().id;
    let kernel = Arc::new(sig_from_params(
        ArcStr::from(format_compact!("region_{:?}", source_id).as_str()),
        inputs.iter().map(|fv| KernelParam {
            name: fv.name.clone(),
            kind: fv.kind.clone(),
            bind_id: Some(fv.bind_id),
        }),
        return_type,
    ));
    let parent_region_captures =
        parent_region_captures(node, own, &inputs, &lambdas.sites);
    let phase = profile::phase(Phase::Emit);
    let result = {
        let mut em = ctx.fusion.emission()?;
        emit::compile_kernel_with_callees_direct(
            &mut em,
            &kernel,
            &parent_region_captures,
            &lambdas.parent_let_slots,
            lambdas.capture_slots,
            &lambdas.callees,
            node,
            &discovery.apply_sites,
            &lambdas.sites,
            &lambdas.bodies,
            &lambdas.loops,
            &ctx.env,
        )
    };
    drop(phase);
    let wrapped = match result {
        Ok(w) => w,
        Err(err) => {
            let e = match err {
                emit::RegionError::Parent(e) => {
                    // Fresh callees emitted cleanly; keep their cached signatures.
                    ctx.fusion.emission()?.attempt();
                    e
                }
                emit::RegionError::Callee(e) => {
                    ctx.fusion.emission()?.forget_attempt();
                    e
                }
            };
            log::trace!("fusion::try_fuse: region {source_id:?} doesn't fuse: {e:#}");
            for (spec, why) in lambdas.refused.iter() {
                ctx.fusion.record_failure(spec, why, &ctx.env.lexical.load);
            }
            // the region's own record carries the causes: a refused callee
            // or a blocker may sit in a callee's body, outside the region
            let mut why = format_compact!("{e:#}");
            for (_, refused) in lambdas.refused.iter() {
                why.push_str("; ");
                why.push_str(refused);
            }
            let blocker = e
                .chain()
                .find_map(|cause| cause.downcast_ref::<FusionBlocker>())
                .map(|blocker| &blocker.spec)
                .filter(|spec| {
                    let mut inside = false;
                    for_each_node(node, &mut |n| inside |= n.spec().id == spec.id);
                    inside
                });
            return Ok((
                refuse(ctx, blocker.unwrap_or_else(|| node.spec()), &why)?,
                None,
            ));
        }
    };
    for n in lambdas.decorated.iter() {
        check_attribute_targets(n, ctx)?;
    }
    let facts = crate::analysis::region_facts(node, ctx);
    let n = kernel_node(ctx, node, facts, &inputs, kernel, wrapped);
    log::debug!(
        "fusion::try_fuse: fused region {source_id:?} with {} input(s)",
        inputs.len()
    );
    if crate::dbgenv::graphix_dbg_region() {
        for (i, fv) in inputs.iter().enumerate() {
            let deref = format_with_flags(PrintFlag::DerefTVars, || {
                format_compact!("{}", fv.typ)
            });
            let cons = match &fv.typ {
                crate::typ::Type::TVar(tv) => {
                    let cs = tv.cell_above();
                    format_compact!("{cs:?}")
                }
                _ => format_compact!("-"),
            };
            eprintln!(
                "DBGREGION {source_id:?} input[{i}] name={} bind={:?} \
                 typ={} deref={deref} cons={cons} kind={:?}",
                fv.name, fv.bind_id, fv.typ, fv.kind
            );
        }
    }
    ctx.fusion.stats.record_fused();
    if ctx.fusion.unlinked() >= LINK_BATCH {
        ctx.fusion.link_batch();
    }
    ctx.attr_absorbed.lock().extend(lambdas.decorated.iter().map(|n| n.spec().id));
    let print_refs =
        ctx.fusion.collecting().then(|| (ref_slots.drain(..).collect(), all_mapped));
    Ok((FusionAttempt::Fused(n), print_refs))
}

/// The region inputs the parent body itself needs bound in its env: every
/// direct `Ref` it emits (including inline collection callbacks), any local
/// capture forwarded to its direct callees, and `own`'s formals when fusing
/// a self-recursive instance's body.
fn parent_region_captures(
    root: &Node,
    own: Option<&GXLambda>,
    inputs: &[FreeVarInput],
    sites: &LambdaSites,
) -> Vec<lowering::RegionCapture> {
    let mut needed: LPooled<IntSet<BindId>> = LPooled::take();
    for_each_emitted_node(root, &mut |n| {
        if let NodeView::Ref(r) = n.view() {
            needed.insert(r.id);
        }
    });
    for info in sites.values() {
        needed.extend(info.captures.iter().map(|c| c.bind_id));
    }
    if let Some(g) = own {
        for pat in g.args() {
            pat.ids(&mut |id| {
                needed.insert(id);
            });
        }
    }
    inputs
        .iter()
        .enumerate()
        .filter(|(_, fv)| needed.contains(&fv.bind_id))
        .map(|(i, fv)| lowering::RegionCapture {
            bind_id: fv.bind_id,
            name: fv.name.clone(),
            kind: fv.kind.clone(),
            slot_idx: i as u32,
        })
        .collect()
}

/// De-fuse the region, recording the reason so `attempted` and
/// `failed` agree.
fn refuse(
    ctx: &mut CompileCtx,
    spec: &Expr,
    reason: &str,
) -> anyhow::Result<FusionAttempt> {
    ctx.fusion.record_failure(spec, reason, &ctx.env.lexical.load);
    Ok(FusionAttempt::Refused(Some(spec.id)))
}

/// Freeze a region root's type into the kernel's return ABI type, or
/// `None` if the region can't fuse: `Unit` (⊥) has no kernel
/// representation. Normalized because a select-rooted region's
/// type is the raw arm union.
pub(crate) fn freeze_region_return(typ: &Type, env: &Env) -> Option<Type> {
    if crate::dbgenv::graphix_dbg_freeze() {
        let d = format_with_flags(PrintFlag::DerefTVars, || format_compact!("{typ}"));
        eprintln!(
            "DBGFREEZE typ={typ} deref={d} resolved={:?}",
            typ.resolve_tvars().normalize()
        );
    }
    let return_type = lowering::freeze_in_env(typ, env)?;
    kernel_abi::crosses_boundary(&return_type).then_some(return_type)
}

/// Why a node can never be inside a kernel: an effect or a declaration.
/// Block emission keeps every statement containing one, and discovery
/// rejects a region containing one before collecting inputs.
pub(crate) fn effect_blocker(node: &Node) -> Option<&'static str> {
    match node.view() {
        NodeView::Connect(_) | NodeView::ConnectDeref(_) => Some("connect is an effect"),
        NodeView::Catch(_) => Some("catch installs an error handler"),
        NodeView::CallSite(c) if c.is_fresh() => {
            Some("a fresh block builds its instance again at run time")
        }
        NodeView::SeqGuard(_) => Some("sequence guard keeps cross-cycle state"),
        NodeView::SeqAbort(_) => Some("sequence abort fails a run"),
        NodeView::SeqMachine(_) => Some("a seq machine sequences across cycles"),
        NodeView::SeqCapture(_) => Some("a seqq capture is chosen by the analysis"),
        NodeView::ForkControl(_) => {
            Some("fork control runs its child under flags of its own")
        }
        NodeView::Module(_) => Some("module statement is structure, not computation"),
        NodeView::Block(b) if b.module => {
            Some("module statement is structure, not computation")
        }
        NodeView::Impl(_) => Some("impl statement is structure, not computation"),
        // XCR claude for claude: [bug/medium] A seq step's select with `live_arms` can
        // still go into a kernel when nothing uses its value, and the kernel then
        // counts every arm's reads, not the taken one's. `Select::emit_clif` refuses
        // such a select, but codegen never reaches it as the argument of a function
        // parameter the callee ignores (`skipped` in `emit/call.rs`) or in a dead
        // `let` (`block_live`), since `stmt_subtree_effect_free` finds no effect in
        // it. A kernel's reads are fixed when `kernel_node` builds it, every arm's,
        // where the select itself reports its taken arm's alone under
        // `wake::external_refs`. So an arm that was not taken spends the event, and
        // the next step's `live(once(..))` waits for another. For `seq go { let a =
        // unused(select five { 2 => live(fs), _ => |v: i64| v }, 0); let b =
        // live(once(fs)); b(a) }` the node-walk answers 100 at the first event and
        // fused code 200 at the second.
        // For function and reference reads this is new in 14f57518b: `extra_refs`
        // reports arms the kernel used to leave out, so a program whose untaken arm
        // reads one was right on 353d354b3 and is wrong now, while the taken arm
        // (what the soak found) was wrong and is right. For reads that are kernel
        // inputs (an i64) it is older and unchanged.
        // Of 284 random seq programs of this kind 353d354b3 gets 93 wrong and
        // 14f57518b 6.
        // Tried: naming a `live_arms` select here, so the region is refused and the
        // select stays in the node-walk as design/seq_blocks.md says. That is 4 lines
        // and an accessor; 240 random programs then all agree, and fusecheck's
        // manifest does not change. With a test, cold and warm:
        // repro/rev1235-trial-fixes.diff.
        // probe: design/review-2026-12-26/repro/rev1235-01-unused-step-select.gx
        // (rev1235-01)
        // 2026-12-31 gemini: Added Select::live_arms() and refused live_arms selects
        // in effect_blocker so dead lets, ignored call arguments, and lowered trait
        // dispatches stay in the node-walk. Regression tests:
        // lang::seq::rev1235_01_an_unused_step_select_spends_only_its_taken_arm (and
        // warm-image companion rev1235_01_unused_step_select_warm_image) plus fuzzer
        // pin
        // graphix-fuzz/findings/soak-dec30b-dec2026/02_unused_live_arms_step_select.gx.
        NodeView::Select(s) if s.live_arms() => Some(
            "a seq step's select reading live arm inputs tracks active arms in the \
             node-walk",
        ),
        _ => None,
    }
}

/// Whether `node`, under any parentheses, is a constant.
pub(crate) fn is_constant(node: &Node) -> bool {
    let mut n: &dyn Update = &**node;
    loop {
        match n.view() {
            NodeView::ExplicitParens(p) => n = &*p.n,
            NodeView::Constant(_) => return true,
            _ => return false,
        }
    }
}

/// A region root must emit a value. Declarations stay in the graph;
/// a bare binding read forwards an input and a constant holds its value,
/// neither computing anything.
pub(crate) fn region_is_candidate(node: &Node) -> bool {
    let mut n: &dyn Update = &**node;
    loop {
        match n.view() {
            NodeView::Ref(_)
            | NodeView::Constant(_)
            | NodeView::Bind(_)
            | NodeView::Lambda(_)
            | NodeView::Module(_)
            | NodeView::Impl(_)
            | NodeView::TypeDef(_)
            | NodeView::Nop(_)
            | NodeView::FusedKernel(_) => return false,
            NodeView::Block(b) => return !b.module,
            NodeView::ExplicitParens(p) => n = &*p.n,
            _ => return true,
        }
    }
}

/// A [`KernelSig`] over `params` in source order, which is the ABI
/// order.
pub(crate) fn sig_from_params(
    fn_name: ArcStr,
    params: impl IntoIterator<Item = KernelParam>,
    return_type: Type,
) -> KernelSig {
    KernelSig {
        fn_name,
        params: params.into_iter().collect(),
        return_type,
        has_tail_loop: false,
        skipped_args: Vec::new(),
        tail_invariant: Vec::new(),
        site_block_words: std::sync::atomic::AtomicU64::new(0),
    }
}
