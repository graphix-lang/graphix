//! The core traits `Eq`, `Ord`, `Display` and `Cast`.
//!
//! A user implementation is consulted from `Value`'s own
//! `eq`/`partial_cmp`/`Debug` on a `GxAbstract`, and from the cast walk
//! and the writers for `Cast`, through a thread-local handle loaned by
//! [`with_hooks`]; without a loan or an implementation the structural
//! case applies, and `Cast` refuses. A bottoming implementation resolves
//! per key like NaN: a bottom key sorts below every real key and equal
//! to other bottom keys.

use super::{
    bind::Bind,
    genn::SynthCall,
    lambda::LambdaDef,
    module::Module,
    pattern::StructPatternNode,
    traits::{CanonicalTarget, Impl, resolve_target},
};
use crate::{
    BindId, CFlag, CompileCtx, Event, ExecCtx, LambdaId, Node, NodeView, Notify, Scope,
    SourcePosition, TagValue, TypArc, TypSlice,
    abstract_value::{self, CastHook, GxAbstract, ValueHookDispatch},
    branch::RtView,
    env::{Env, Glob, ImplDef, ScopeNames, TraitMethodRef},
    expr::{At, Expr, ExprId, ExprKind, ModPath, ModuleKind, Origin},
    fusion::for_each_node,
    typ::{AbstractId, CoreTrait, FnType, TVar, TraitId, Type, TypeDefId, TypeFlags},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::path::Path;
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cmp::Ordering, sync::LazyLock};
use triomphe::Arc;

/// A core trait method the runtime calls.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Method {
    Eq,
    Hash,
    Cmp,
    Fmt,
    ToValue,
    FromValue,
}

impl Method {
    fn of(self) -> CoreTrait {
        match self {
            Self::Eq | Self::Hash => CoreTrait::Eq,
            Self::Cmp => CoreTrait::Ord,
            Self::Fmt => CoreTrait::Display,
            Self::ToValue | Self::FromValue => CoreTrait::Cast,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Eq => "eq",
            Self::Hash => "hash",
            Self::Cmp => "cmp",
            Self::Fmt => "fmt",
            Self::ToValue => "to_value",
            Self::FromValue => "from_value",
        }
    }

    /// The types of a site's arguments, for the implementing type `typ`.
    fn arg_types(self, typ: &Type) -> SmallVec<[Type; 2]> {
        match self {
            Self::Eq | Self::Cmp => SmallVec::from_iter([typ.clone(), typ.clone()]),
            Self::Hash | Self::Fmt | Self::ToValue => SmallVec::from_iter([typ.clone()]),
            Self::FromValue => SmallVec::from_iter([Type::Any]),
        }
    }
}

/// A hook: the implementation's method binding, the type it was found
/// for and the method's signature at that instantiation.
#[derive(Debug, Clone)]
struct Hook {
    bind: BindId,
    typ: Type,
    ftype: TypArc<FnType>,
}

fn method_bind(env: &Env, m: Method, im: &ImplDef) -> Result<Option<BindId>> {
    let t = m.of();
    let def = env
        .trait_def(t.id())
        .ok_or_else(|| anyhow!("core trait {:?} is not defined", t))?;
    let decl = def
        .methods
        .iter()
        .find(|d| d.name == m.name())
        .ok_or_else(|| anyhow!("core trait {} lacks {}", def.name, m.name()))?;
    match super::traits::method_bind_opt(decl, im) {
        Some(bind) => Ok(Some(bind)),
        None if CoreTrait::runtime_method(t.id(), m.name()) => Ok(None),
        None => Err(anyhow!("impl {} for {} has no {}", def.name, im.target, m.name())),
    }
}

/// The hook of the method `m` of the implementation `im`, at `target`;
/// `open` is the substitution of the declared variables that matched it.
/// The method's own signature is instantiated through it: a declared
/// variable settles to ⊥ once the body is checked, which a plain reset
/// would carry as a solved fact. `None` is a runtime method the
/// implementation leaves out (`CoreTrait::runtime_method`).
fn hook_of(
    env: &Env,
    m: Method,
    im: &ImplDef,
    target: &Type,
    open: &AHashMap<ArcStr, Type>,
) -> Result<Option<Hook>> {
    let Some(bind) = method_bind(env, m, im)? else { return Ok(None) };
    let Some(ftype) = method_ftype(env, bind) else {
        return Err(anyhow!("core trait method {bind:?} is not a function"));
    };
    let ftype = crate::typ::bounds::scoped(|| {
        let replaced = Type::Fn(TypArc::new(ftype.replace_tvars(open)));
        match crate::typ::SchemeGraph::seal_declared(&replaced) {
            Type::Fn(ref ft) => ft.clone(),
            _ => unreachable!("a sealed function type is a function type"),
        }
    });
    Ok(Some(Hook { bind, typ: target.clone(), ftype }))
}

/// What a cached site was built against: the trait's impl list, which
/// a registration or removal replaces, and the registry's reload
/// generation.
#[derive(Clone)]
struct Version {
    impls: Option<Arc<Vec<Arc<ImplDef>>>>,
    generation: u64,
}

impl Version {
    fn same(&self, other: &Self) -> bool {
        self.generation == other.generation
            && match (&self.impls, &other.impls) {
                (Some(a), Some(b)) => Arc::ptr_eq(a, b),
                (None, None) => true,
                _ => false,
            }
    }
}

/// The implementation of `t` that applies to a value of the abstract
/// type `typ`: a fresh head (the declared variables open, carrying
/// their bounds) must contain the type and be contained by it, so
/// `Pair<'a, 'a>` binds one `'a` for both positions, `Marker<'a: Mark>`
/// checks the bound, and `Marker<i64>` does not cover
/// `Marker<[i64, string]>`. A type with an open cell has no
/// implementation yet.
fn impl_for(
    env: &Env,
    t: CoreTrait,
    typ: &Type,
) -> Option<(Arc<ImplDef>, LPooled<AHashMap<ArcStr, Type>>)> {
    let Type::Abstract { id, .. } = typ else { return None };
    if typ.has_unbound() {
        return None;
    }
    crate::typ::bounds::scoped(|| {
        for (im, canonical) in impls_on(env, t, *id) {
            let mut fresh_params: SmallVec<[TVar; 4]> =
                SmallVec::with_capacity(im.params.len());
            let mut open_vars: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            for sr in im.params.iter() {
                let fresh = TVar::empty_named(sr.name().clone());
                open_vars.insert(sr.name().clone(), Type::TVar(fresh.clone()));
                fresh_params.push(fresh);
            }
            for (sr, fresh) in im.params.iter().zip(fresh_params.iter()) {
                for c in sr.bounds().iter() {
                    fresh.add_cell_constraint(c.replace_tvars(&open_vars));
                }
            }
            let head = canonical.replace_tvars(&open_vars);
            let Some(matched) =
                crate::typ::bounds::match_head_concrete(env, &head, typ, &fresh_params)
            else {
                continue;
            };
            let mut open: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            for (sr, concrete) in im.params.iter().zip(matched.into_iter()) {
                open.insert(sr.name().clone(), concrete);
            }
            return Some((im.clone(), open));
        }
        None
    })
}

/// The implementations of `t` whose target is the abstract type `id`,
/// with the target looked through.
fn impls_on(
    env: &Env,
    t: CoreTrait,
    id: AbstractId,
) -> impl Iterator<Item = (Arc<ImplDef>, Type)> {
    env.impls_of(t.id())
        .into_iter()
        .flat_map(|l| (0..l.len()).map(move |i| l[i].clone()))
        .filter_map(move |im| {
            let canonical = super::traits::resolve_target(env, &im.target).ok()?.typ;
            match &canonical {
                Type::Abstract { id: target, .. } if *target == id => {
                    Some((im, canonical))
                }
                _ => None,
            }
        })
}

/// The method signature behind a binding.
fn method_ftype(env: &Env, bind: BindId) -> Option<TypArc<FnType>> {
    match env.by_id.get(&bind).map(|b| &b.typ) {
        Some(Type::Fn(ft)) => Some(ft.clone()),
        _ => None,
    }
}

/// One hook call site: a static call to the implementation's method
/// binding over synthesized argument bindings the dispatch writes
/// before each call.
struct HookSite {
    call: SynthCall,
}

/// The resolved hook state for one concrete instantiation of an abstract type.
enum HookState {
    /// No implementation applies (structural semantics).
    None,
    /// The implementation delegates to the abstract type's representation.
    Representation,
    /// A resolved hook with a pool of built call sites.
    Ready(Hook, Vec<HookSite>),
    /// Hook lookup or site build failed (already logged under `FAILURE_TARGET`);
    /// subsequent Cast calls yield bottom (error), while Eq/Ord/Hash/Display
    /// fall back to structural semantics rather than collapsing all values as
    /// bottom keys.
    Failed,
}

/// The state for one `(trait, AbstractId)` pair, valid while the
/// trait's implementation list is the one it was resolved against.
struct SiteEntry {
    version: Version,
    by_type: SmallVec<[(Type, HookState); 1]>,
}

impl SiteEntry {
    /// The slot of the instantiation `typ`, resolved at its first sight.
    fn slot(&mut self, env: &Env, m: Method, typ: &Type) -> usize {
        match self.by_type.iter().position(|(seen, _)| seen == typ) {
            Some(i) => i,
            None => {
                let state = match impl_for(env, m.of(), typ) {
                    None => HookState::None,
                    Some((im, open)) => match hook_of(env, m, &im, typ, &open) {
                        Ok(Some(hook)) => HookState::Ready(hook, Vec::new()),
                        Ok(None) => HookState::Representation,
                        Err(e) => {
                            log::error!(
                                target: crate::FAILURE_TARGET,
                                "core trait {m:?} lookup for {typ}: {e:?}"
                            );
                            HookState::Failed
                        }
                    },
                };
                self.by_type.push((typ.clone(), state));
                self.by_type.len() - 1
            }
        }
    }

    fn state_mut(&mut self, i: usize, typ: &Type) -> Option<&mut HookState> {
        match self.by_type.get_mut(i) {
            Some((seen, s)) if seen == typ => Some(s),
            _ => None,
        }
    }

    fn delete_pooled(self, ctx: &mut ExecCtx<'_>) {
        for (_, s) in self.by_type {
            if let HookState::Ready(_, pool) = s {
                for mut site in pool {
                    site.call.delete(ctx);
                }
            }
        }
    }
}

/// The per-context registry, keyed `(method, tag)`. An entry resolves on
/// first use and is rebuilt when the trait's implementation list
/// changes or a dynamic module loads ([`Version`]). The seam runs its sites over events of
/// its own (`spare`, the ones not in a dispatch), never the caller's,
/// so a loan lends the context to nothing but the dispatch.
pub struct CoreHookSites {
    sites: AHashMap<(Method, AbstractId), SiteEntry>,
    spare: Vec<Event>,
    /// Bumped at each dynamic module load: a site built before it may
    /// call a method binding the load rebound.
    generation: u64,
    /// Depth of active compile rollbacks: while non-zero, [`drop_sites`]
    /// leaves live hook sites alone so [`crate::Saved::restore`] never
    /// resurrects deleted hook bindings in `env.by_id`.
    rolling_back: usize,
}

pub(crate) struct RollbackGuard<'a>(&'a Mutex<CoreHookSites>);

impl Drop for RollbackGuard<'_> {
    fn drop(&mut self) {
        self.0.lock().rolling_back -= 1;
    }
}

pub(crate) fn enter_rollback(sites: &Mutex<CoreHookSites>) -> RollbackGuard<'_> {
    sites.lock().rolling_back += 1;
    RollbackGuard(sites)
}

impl CoreHookSites {
    pub(crate) fn is_empty(&self) -> bool {
        self.sites.is_empty()
    }

    /// Retire every site: a dynamic module loaded.
    pub(crate) fn reloaded(&mut self) {
        self.generation += 1;
    }

    fn take_event(&mut self) -> Event {
        self.spare.pop().unwrap_or_else(Event::new)
    }

    fn give_event(&mut self, mut event: Event) {
        event.clear();
        self.spare.push(event);
    }
}

impl Default for CoreHookSites {
    fn default() -> Self {
        Self { sites: AHashMap::new(), spare: Vec::new(), generation: 0, rolling_back: 0 }
    }
}

/// Previous load's canonical `Ord::cmp` text keyed by `(runtime_key, sig_cmp_bind)`,
/// where `runtime_key` identifies the owning runtime (`&*ctx.control`) so distinct
/// runtimes and decoded images never collide. Populated by `Impl::unregister`
/// before a dynamic reload checks and cleared by `Impl::delete`.
static REPLACED_ORD: LazyLock<Mutex<AHashMap<(usize, BindId), CompactString>>> =
    LazyLock::new(|| Mutex::new(AHashMap::new()));

fn runtime_ord_key(ctx: &CompileCtx) -> usize {
    &*ctx.control as *const _ as usize
}

// CR claude for claude: [bug/low] A reload that changes the order through a helper or a
// `let` no longer warns: `cmp` multiplies by `dir`, the reload turns `dir` from 1 to
// -1, and two of a map's three keys are lost without a word. D97 item 2 asks for the
// warning, and 02006be5a gives it. Compare the text of what `cmp` reaches in the load
// as well. `REPLACED_ORD` is also a process-wide static keyed by the address of
// `ctx.control` that nothing clears when a runtime goes; it belongs in the context.
// probe: design/review-2026-12-26/repro/rev1228-14-reload-order-change-unwarned.gx
// (rev1228-14)
fn ord_cmp_text(spec: &Expr) -> Option<CompactString> {
    let ExprKind::Impl(im) = &spec.kind else { return None };
    im.methods.iter().find_map(|m| match &m.kind {
        ExprKind::Bind(b) if b.pattern.single_bind().is_some_and(|n| &**n == "cmp") => {
            Some(format_compact!("{}", b.value))
        }
        _ => None,
    })
}

pub(super) fn record_replaced_ord(
    ctx: &CompileCtx,
    sig_cmp: Option<BindId>,
    spec: &Expr,
) {
    if let (Some(bind), Some(text)) = (sig_cmp, ord_cmp_text(spec)) {
        REPLACED_ORD.lock().insert((runtime_ord_key(ctx), bind), text);
    }
}

pub(super) fn forget_replaced_ord(ctx: &CompileCtx, sig_cmp: Option<BindId>) {
    if let Some(bind) = sig_cmp {
        REPLACED_ORD.lock().remove(&(runtime_ord_key(ctx), bind));
    }
}

impl std::fmt::Debug for CoreHookSites {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "CoreHookSites({})", self.sites.len())
    }
}

fn build_site(ctx: &mut ExecCtx<'_>, m: Method, h: &Hook) -> Result<HookSite> {
    let top_id = ExprId::new();
    let prefix = format_compact!("#seam{}", top_id.inner());
    let types = m.arg_types(&h.typ).into_iter();
    // built mid-cycle, as a run-time bind is: a task of its own
    let saved = crate::Saved::take(ctx);
    let call = super::as_runtime_bind(ctx, |ctx| {
        SynthCall::build(ctx, &Scope::root(), &prefix, h.bind, &h.ftype, types, top_id)
    });
    match call {
        Ok(call) => {
            ctx.apply_deferred();
            Ok(HookSite { call })
        }
        Err(e) => {
            ctx.drop_deferred();
            saved.restore(ctx);
            Err(e)
        }
    }
}

/// What a dispatch found.
enum Hooked {
    /// No implementation applies.
    None,
    /// A `Cast` method the implementation leaves out.
    Representation,
    /// The implementation ran: its value, or `None` when it produced none
    /// this cycle (the bottom the callers' rules resolve).
    Ran(Option<Value>),
}

impl Hooked {
    /// A structural trait's answer: `None` = no implementation.
    fn ran(self) -> Option<Option<Value>> {
        match self {
            Self::Ran(v) => Some(v),
            Self::None | Self::Representation => None,
        }
    }

    fn cast(self) -> Option<CastHook> {
        match self {
            Self::None => None,
            Self::Representation => Some(CastHook::Representation),
            Self::Ran(v) => Some(CastHook::Ran(v)),
        }
    }
}

/// Run the method `m` of the implementation for the abstract type `typ`
/// on `args`.
fn call_hook(ctx: &mut ExecCtx<'_>, m: Method, typ: &Type, args: &[Value]) -> Hooked {
    let mut event = ctx.core_hook_sites.lock().take_event();
    // a site outlives the walk that built it and runs on spare events
    // only: it registers, and so unregisters, under no boundary
    let boundary = ctx.boundary.take();
    let r = call_hook_over(&mut ctx.with_event(&mut event), m, typ, args);
    ctx.boundary = boundary;
    ctx.core_hook_sites.lock().give_event(event);
    r
}

/// The sites a forked branch ran: their readers are registered in the
/// branch alone until it merges, so a delivery made in another branch
/// would mark none of them. The branch keeps them, and they go back to
/// the view it forked from at its merge ([`adopt`]).
pub(crate) struct BranchSites(Vec<Loan>);

impl Default for BranchSites {
    fn default() -> Self {
        Self(Vec::new())
    }
}

impl BranchSites {
    fn take(
        &mut self,
        key: (Method, AbstractId),
        typ: &Type,
        version: &Version,
    ) -> Option<Loan> {
        let i = self
            .0
            .iter()
            .position(|l| l.key == key && l.typ == *typ && l.version.same(version))?;
        Some(self.0.swap_remove(i))
    }
}

/// Return the sites the merged branch ran to `ctx`, the view it forked
/// from, which now holds their readers.
pub(crate) fn adopt(ctx: &mut ExecCtx<'_>, sites: BranchSites) {
    // a site registered under no boundary ([`call_hook`]), so one the
    // registry no longer takes is deleted under none
    let boundary = ctx.boundary.take();
    for loan in sites.0 {
        return_site(ctx, loan)
    }
    ctx.boundary = boundary;
}

/// The site loaned out of the registry for one dispatch: its slot, so
/// it returns to the pool it came from, or is deleted when the entry
/// was rebuilt meanwhile.
struct Loan {
    key: (Method, AbstractId),
    version: Version,
    slot: usize,
    typ: Type,
    site: HookSite,
}

enum Taken {
    None,
    Representation,
    Failed,
    Site(Loan),
}

/// Take a site for `typ` out of the registry, building one when the
/// pool is empty. The entry stays in the registry, so a re-entrant
/// dispatch for the same tag finds it; a nested call takes another site.
/// The registry is locked only while it is read or written: a site is
/// built and run outside it.
fn take_site(ctx: &mut ExecCtx<'_>, m: Method, typ: &Type) -> Taken {
    let Type::Abstract { id, .. } = typ else { return Taken::None };
    let key = (m, *id);
    let impls = ctx.env.impls.get(&m.of().id()).cloned();
    if let RtView::Fork(f) = &mut ctx.rt {
        let generation = ctx.core_hook_sites.lock().generation;
        let version = Version { impls: impls.clone(), generation };
        if let Some(loan) = f.hook_sites.take(key, typ, &version) {
            return Taken::Site(loan);
        }
    }
    enum Lookup {
        Done(Taken),
        Build { version: Version, slot: usize, hook: Hook },
    }
    let (stale, lookup) = {
        let mut reg = ctx.core_hook_sites.lock();
        let version = Version { impls, generation: reg.generation };
        let stale = match reg.sites.get(&key) {
            Some(e) if !e.version.same(&version) => reg.sites.remove(&key),
            _ => None,
        };
        let entry = reg.sites.entry(key).or_insert_with(|| SiteEntry {
            version: version.clone(),
            by_type: SmallVec::new(),
        });
        let slot = entry.slot(&ctx.cx.env, m, typ);
        let lookup = match entry.state_mut(slot, typ) {
            None | Some(HookState::None) => Lookup::Done(Taken::None),
            Some(HookState::Representation) => Lookup::Done(Taken::Representation),
            Some(HookState::Failed) => Lookup::Done(Taken::Failed),
            Some(HookState::Ready(hook, pool)) => match pool.pop() {
                Some(site) => Lookup::Done(Taken::Site(Loan {
                    key,
                    version,
                    slot,
                    typ: typ.clone(),
                    site,
                })),
                None => Lookup::Build { version, slot, hook: hook.clone() },
            },
        };
        (stale, lookup)
    };
    if let Some(stale) = stale {
        stale.delete_pooled(ctx);
    }
    match lookup {
        Lookup::Done(taken) => taken,
        Lookup::Build { version, slot, hook } => match build_site(ctx, m, &hook) {
            Ok(site) => Taken::Site(Loan { key, version, slot, typ: typ.clone(), site }),
            Err(e) => {
                log::error!(
                    target: crate::FAILURE_TARGET,
                    "core trait {m:?} site for {}: {e:?}",
                    hook.typ
                );
                if let Some(e) = ctx.core_hook_sites.lock().sites.get_mut(&key)
                    && e.version.same(&version)
                    && let Some(s) = e.state_mut(slot, typ)
                {
                    *s = HookState::Failed;
                }
                Taken::Failed
            }
        },
    }
}

/// Delete the pooled sites `gone` picks, by their trait and abstract type.
pub(crate) fn drop_sites(
    ctx: &mut ExecCtx<'_>,
    gone: impl Fn(&Env, CoreTrait, AbstractId) -> bool,
) {
    let mut dropped: LPooled<Vec<SiteEntry>> = {
        let mut reg = ctx.core_hook_sites.lock();
        if reg.rolling_back > 0 {
            return;
        }
        let env = &ctx.cx.env;
        let keys: LPooled<Vec<(Method, AbstractId)>> =
            reg.sites.keys().filter(|(m, id)| gone(env, m.of(), *id)).copied().collect();
        keys.iter().filter_map(|k| reg.sites.remove(k)).collect()
    };
    if dropped.is_empty() {
        return;
    }
    // a site registered under no boundary ([`call_hook`])
    let boundary = ctx.boundary.take();
    for e in dropped.drain(..) {
        e.delete_pooled(ctx);
    }
    ctx.boundary = boundary;
}

fn return_site(ctx: &mut ExecCtx<'_>, loan: Loan) {
    if let RtView::Fork(f) = &mut ctx.rt {
        return f.hook_sites.0.push(loan);
    }
    let rejected = {
        let mut reg = ctx.core_hook_sites.lock();
        let state = reg
            .sites
            .get_mut(&loan.key)
            .filter(|e| e.version.same(&loan.version))
            .and_then(|e| e.state_mut(loan.slot, &loan.typ));
        match state {
            Some(HookState::Ready(_, pool)) => {
                pool.push(loan.site);
                None
            }
            _ => Some(loan.site),
        }
    };
    if let Some(mut site) = rejected {
        site.call.delete(ctx)
    }
}

fn call_hook_over(
    ctx: &mut ExecCtx<'_>,
    m: Method,
    typ: &Type,
    args: &[Value],
) -> Hooked {
    if ctx.control.interrupted() {
        return Hooked::None;
    }
    let mut loan = match take_site(ctx, m, typ) {
        Taken::None => return Hooked::None,
        Taken::Representation => return Hooked::Representation,
        Taken::Failed => {
            return match m {
                Method::ToValue | Method::FromValue => Hooked::Ran(None),
                Method::Eq | Method::Cmp | Method::Hash | Method::Fmt => Hooked::None,
            };
        }
        Taken::Site(loan) => loan,
    };
    let s = &mut loan.site;
    for (id, v) in s.call.args.iter().zip(args.iter()) {
        ctx.deliver(*id, TagValue::fired(v.clone()), Notify::Walk);
    }
    let site = &mut s.call.site;
    let run = |ctx: &mut ExecCtx<'_>| {
        let tv = site.update(ctx);
        if tv.tag().is_bottom() { None } else { Some(tv.value_cloned()) }
    };
    // each hook dispatch runs as a body entry/resume: its arguments fire,
    // its constants stand, and standing captures recompute
    let r = ctx.enter_body(run);
    return_site(ctx, loan);
    if ctx.control.interrupted() {
        return Hooked::None;
    }
    Hooked::Ran(r)
}

/// The context a `with_hooks` frame lent as a hook's `state`.
///
/// # Safety
/// `state` is that frame's context, the frame is live, and nothing else
/// uses the context while the dispatch runs.
unsafe fn lent<'s>(state: *mut u8) -> &'s mut ExecCtx<'s> {
    unsafe { &mut *(state as *mut ExecCtx<'s>) }
}

/// Re-wrap a `GxAbstract` (received by reference inside the vtable
/// call) as the `Value` a hook site's argument binding carries.
fn as_value(g: &GxAbstract) -> Value {
    g.with_payload(g.payload.clone())
}

// CR claude for claude: [bug/low] A user's Ord, Eq or Display that produces no value is
// answered for by the bottom-key rule (`Equal`, `false`, the structural printing) and
// reported by a `log::warn!` with no target, here and in `dispatch_eq`, `dispatch_cmp`
// and `dispatch_fmt`. design/traits.md and the book say a warning is logged, but the
// shell shows only `graphix::failure` and `graphix::dropped`, so `array::sort` over an
// Ord with no value for unequal keys returns `[3, 1, 2]` and stderr is empty. Use
// `report_failure!`, as `ordered_at` in this file does. probe:
// design/review-2026-12-26/repro/x-diagnostics-hook-failure-lost.sh (x-diagnostics-10)
fn warn_pair_bottom(t: CoreTrait, a: &GxAbstract, answer: impl std::fmt::Display) {
    log::warn!(
        "core {:?} implementation for {} bottoms on a pair whose keys are both \
         real (neither self-comparison bottoms) — an inconsistent implementation; \
         answering {answer}",
        t,
        a.name
    );
}

fn resolved_abstract_typ(a: &GxAbstract) -> Type {
    if !a
        .params
        .iter()
        .any(|p| p.type_flags().intersects(TypeFlags::TVAR | TypeFlags::SETTLED))
    {
        return a.typ();
    }
    let params = TypSlice::from_iter(a.params.iter().map(|p| {
        let r = p.resolve_tvars();
        r.deref_cloned().unwrap_or(r)
    }));
    Type::Abstract { id: a.id, params }
}

/// Run the method `m` on a pair of one abstract type instantiation
/// (`None` = no implementation or incompatible instantiations).
fn pair(
    ctx: &mut ExecCtx<'_>,
    m: Method,
    a: &GxAbstract,
    b: &GxAbstract,
) -> Option<Option<Value>> {
    let typ = a.common_typ(&ctx.env, b)?;
    call_hook(ctx, m, &typ, &[as_value(a), as_value(b)]).ran()
}

/// Does the implementation bottom on the key `k`?
fn key_bottoms(ctx: &mut ExecCtx<'_>, m: Method, k: &GxAbstract) -> bool {
    matches!(pair(ctx, m, k, k), Some(None))
}

fn dispatch_eq_applies(state: *mut u8, a: &GxAbstract) -> bool {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    ctx.env.implements(CoreTrait::Eq, a.id)
}

fn dispatch_cmp_applies(state: *mut u8, a: &GxAbstract) -> bool {
    // SAFETY: with_hooks lends its context exclusively to this dispatch.
    let ctx = unsafe { lent(state) };
    ctx.env.implements(CoreTrait::Ord, a.id)
}

fn dispatch_eq(state: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<bool> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    match pair(ctx, Method::Eq, a, b)? {
        Some(Value::Bool(x)) => Some(x),
        Some(v) => {
            log::warn!("core Eq for {} returned a non-bool {v:?}", a.name);
            Some(false)
        }
        // bottom keys are equal to each other and to nothing real
        None => {
            let ab = key_bottoms(ctx, Method::Eq, a);
            let bb = key_bottoms(ctx, Method::Eq, b);
            Some(match (ab, bb) {
                (true, true) => true,
                (true, false) | (false, true) => false,
                (false, false) => {
                    warn_pair_bottom(CoreTrait::Eq, a, false);
                    false
                }
            })
        }
    }
}

fn ordering_of(v: &Value) -> Option<Ordering> {
    match crate::rep::variant(v)? {
        (tag, []) if &**tag == "Less" => Some(Ordering::Less),
        (tag, []) if &**tag == "Equal" => Some(Ordering::Equal),
        (tag, []) if &**tag == "Greater" => Some(Ordering::Greater),
        _ => None,
    }
}

fn dispatch_cmp(state: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<Ordering> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    match pair(ctx, Method::Cmp, a, b)? {
        Some(v) => match ordering_of(&v) {
            Some(o) => Some(o),
            None => {
                log::warn!("core Ord for {} returned a non-Ordering {v:?}", a.name);
                Some(Ordering::Equal)
            }
        },
        // a structural fallback per pair would break the total order;
        // per key it stays total: bottom keys below every real key,
        // equal among themselves
        None => {
            let ab = key_bottoms(ctx, Method::Cmp, a);
            let bb = key_bottoms(ctx, Method::Cmp, b);
            Some(match (ab, bb) {
                (true, true) => Ordering::Equal,
                (true, false) => Ordering::Less,
                (false, true) => Ordering::Greater,
                (false, false) => {
                    warn_pair_bottom(CoreTrait::Ord, a, "Equal");
                    Ordering::Equal
                }
            })
        }
    }
}

fn dispatch_hash(state: *mut u8, a: &GxAbstract) -> Option<Value> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    let dispatch_typ = resolved_abstract_typ(a);
    let part = call_hook(ctx, Method::Hash, &dispatch_typ, &[as_value(a)]).ran()??;
    Some(match abstract_value::get(&part) {
        Some(g) if g.id == a.id => g.payload.clone(),
        _ => part,
    })
}

fn dispatch_fmt(state: *mut u8, a: &GxAbstract) -> Option<ArcStr> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    match call_hook(ctx, Method::Fmt, &a.typ(), &[as_value(a)]).ran()? {
        Some(Value::String(s)) => Some(s),
        Some(v) => {
            log::warn!("core Display for {} returned a non-string {v:?}", a.name);
            None
        }
        None => {
            log::warn!(
                "core Display for {} produced no value; printing structurally",
                a.name
            );
            None
        }
    }
}

fn dispatch_to_value(state: *mut u8, a: &GxAbstract) -> Option<CastHook> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    call_hook(ctx, Method::ToValue, &a.typ(), &[as_value(a)]).cast()
}

fn dispatch_from_value(state: *mut u8, target: &Type, v: &Value) -> Option<CastHook> {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    call_hook(ctx, Method::FromValue, target, std::slice::from_ref(v)).cast()
}

fn dispatch_read_as_rep(state: *mut u8, a: &GxAbstract) -> bool {
    // SAFETY: with_hooks lent its context for this dispatch.
    let ctx = unsafe { lent(state) };
    ctx.env.read_as_representation_type(a.id, &a.params)
}

fn trait_hooks_live(env: &Env, t: CoreTrait) -> bool {
    let Some(list) = env.impls.get(&t.id()) else { return false };
    if list.is_empty() {
        return false;
    }
    // An empty `impl Cast for T {}` still opts `T` into casting via its
    // representation, so `to_value`/`from_value` must dispatch for it.
    if matches!(t, CoreTrait::Cast) {
        return true;
    }
    let has_default = env
        .trait_def(t.id())
        .is_some_and(|d| d.methods.iter().any(|m| m.default.is_some()));
    has_default || list.iter().any(|im| !im.methods.is_empty())
}

struct CoreCapture<'a> {
    cap_id: BindId,
    im: &'a Impl,
    method: ArcStr,
}

fn collect_pending_ids(
    t: &Type,
    pending: &IntSet<AbstractId>,
    env: &Env,
    hits: &mut IntSet<AbstractId>,
) {
    if matches!(
        t,
        Type::Primitive(_) | Type::Bottom | Type::Any | Type::Hole | Type::Bound(_)
    ) {
        return;
    }
    fn walk(
        t: &Type,
        pending: &IntSet<AbstractId>,
        env: &Env,
        seen: &mut crate::typ::PinnedNodeSet,
        seen_defs: &mut AHashSet<TypeDefId>,
        seen_abs: &mut IntSet<AbstractId>,
        hits: &mut IntSet<AbstractId>,
    ) {
        crate::stack::ensure_sufficient(|| {
            if matches!(
                t,
                Type::Primitive(_)
                    | Type::Bottom
                    | Type::Any
                    | Type::Hole
                    | Type::Bound(_)
            ) || !seen.visit_node(t)
            {
                return;
            }
            #[cfg(test)]
            PENDING_STEPS.with(|n| n.set(n.get() + 1));
            match t {
                Type::Abstract { id, params } => {
                    if pending.contains(id) {
                        hits.insert(*id);
                    }
                    for p in params.iter() {
                        walk(p, pending, env, seen, seen_defs, seen_abs, hits);
                    }
                    if seen_abs.insert(*id)
                        && let Some(def) = env.abstract_reps.get(id)
                    {
                        walk(&def.rep, pending, env, seen, seen_defs, seen_abs, hits);
                    }
                }
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding() {
                        walk(&b, pending, env, seen, seen_defs, seen_abs, hits);
                    }
                }
                Type::Settled(s) => {
                    walk(&s.typ, pending, env, seen, seen_defs, seen_abs, hits)
                }
                Type::Fn(ft) => {
                    ft.for_each_type(&mut |part| {
                        walk(part, pending, env, seen, seen_defs, seen_abs, hits);
                    });
                }
                Type::Ref(tr) => {
                    for p in tr.params.iter() {
                        walk(p, pending, env, seen, seen_defs, seen_abs, hits);
                    }
                    // the arguments are walked, so the body is walked as written
                    if let Some(def) = tr.resolve_peek(env)
                        && seen_defs.insert(def.def_key())
                    {
                        walk(def.typ(), pending, env, seen, seen_defs, seen_abs, hits);
                    }
                }
                t => {
                    t.for_each_child(&mut |c| {
                        walk(c, pending, env, seen, seen_defs, seen_abs, hits);
                    });
                }
            }
        })
    }
    let mut seen = crate::typ::PinnedNodeSet::new();
    let mut seen_defs: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    let mut seen_abs: LPooled<IntSet<AbstractId>> = LPooled::take();
    walk(t, pending, env, &mut seen, &mut seen_defs, &mut seen_abs, hits);
}

#[cfg(test)]
thread_local! {
    static PENDING_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

fn collect_struct_pattern_pending(
    pat: &StructPatternNode,
    pending: &IntSet<AbstractId>,
    env: &Env,
    hits: &mut IntSet<AbstractId>,
) {
    crate::stack::ensure_sufficient(|| match pat {
        StructPatternNode::Ignore
        | StructPatternNode::Literal { .. }
        | StructPatternNode::Bind(_) => (),
        StructPatternNode::Slice { binds, .. }
        | StructPatternNode::Variant { binds, .. } => {
            for b in binds.iter() {
                collect_struct_pattern_pending(b, pending, env, hits);
            }
        }
        StructPatternNode::SlicePrefix { prefix, .. } => {
            for b in prefix.iter() {
                collect_struct_pattern_pending(b, pending, env, hits);
            }
        }
        StructPatternNode::SliceSuffix { suffix, .. } => {
            for b in suffix.iter() {
                collect_struct_pattern_pending(b, pending, env, hits);
            }
        }
        StructPatternNode::Struct { binds, .. } => {
            for (_, _, b) in binds.iter() {
                collect_struct_pattern_pending(b, pending, env, hits);
            }
        }
        StructPatternNode::Abstract { id, own, rep, bind, .. } => {
            if pending.contains(id) {
                hits.insert(*id);
            }
            collect_pending_ids(own, pending, env, hits);
            collect_pending_ids(rep, pending, env, hits);
            collect_struct_pattern_pending(bind, pending, env, hits);
        }
        StructPatternNode::Or { alts } => {
            for a in alts.iter() {
                collect_struct_pattern_pending(a, pending, env, hits);
            }
        }
    })
}

fn static_lambda_def<'a>(ctx: &'a CompileCtx, id: BindId) -> Option<&'a LambdaDef> {
    if ctx.var_written(id) {
        return None;
    }
    ctx.bind_to_lambda.get(&id).and_then(|v| v.downcast_ref::<LambdaDef>()).or_else(
        || {
            ctx.fn_forward_resolutions
                .get(&id)
                .and_then(|lid| ctx.lambda_defs.get(lid))
                .and_then(|v| v.downcast_ref::<LambdaDef>())
        },
    )
}

/// What a piece of text names of the types whose impls read a `let`, the
/// traits it reaches, and the bindings it reads, whose own text may name more.
#[derive(Default)]
struct Named {
    types: LPooled<IntSet<AbstractId>>,
    traits: LPooled<Vec<TraitId>>,
    reads: LPooled<Vec<BindId>>,
}

/// An expression and the ones it stands in.
struct Site<'a> {
    spec: &'a Expr,
    within: Option<&'a Site<'a>>,
}

impl<'a> Site<'a> {
    fn chain(&self) -> impl Iterator<Item = &Site<'a>> {
        std::iter::successors(Some(self), |s| s.within)
    }
}

// XCR claude for claude: [bug/medium] What (rev1228g-13) left: a dynamic module inside a
// function called above the captured `let` is not seen. With `let f = |x| { mod d
// dynamic { .. source "let r = p1 == p2" }; d::r }; let r0 = f(1); let k = 10; impl Eq
// for P { .. a.0 % k .. }`, the check and the build accept it and `p1 == p2` is `true`,
// compared before `k` has a value. The same module in a plain block is refused. Let a
// call reach a dynamic module in its callee's body as it reaches a comparison there.
// probe: design/review-2026-12-26/repro/rev1229-18-dynamic-module-in-function.gx
// (rev1229-18)
// 2026-12-29 gemini: Collected dynamic module names inside LambdaDef bodies in
// coretraits::Uses::name_def and walked their surviving ScopeNames via
// name_dynamic_scopes so calls above a captured let reach dynamic modules inside their
// callees. Pinned by lang::traits::rev1229_18_*.
// 2026-12-29 claude: Calls through functions, callbacks, methods and struct fields are
// caught now. A dynamic module inside a labelled default is not: the probe is accepted
// and prints a wrong `true`, where the same default without the module is refused.
// `name_def` collects the module names of the defaults but searches only the scopes
// under `body_lexical`. probe:
// design/review-2026-12-26/repro/rev1229-18-dynamic-module-in-default.gx
// 2026-12-29 gemini: Recorded (name, declaration_place) in
// coretraits::collect_dynamic_mods and matched both body_lexical scopes and
// def.scope.lexical default scopes (by ScopeNames::site or direct child dirname) in
// Uses::name_def, catching dynamic modules in default lambdas, blocks, and bare
// defaults without false positives on same-named sibling modules. Pinned by
// lang::traits::rev1229_18_dynamic_module_in_default_*.
/// Whether `n` does no more than put its children's values together, so it
/// can run no trait method. A map literal compares its keys; a dynamic module
/// loads and runs its body where it stands.
fn only_builds(n: &Node) -> bool {
    use NodeView as V;
    match n.view() {
        V::Constant(_)
        | V::Nop(_)
        | V::TypeDef(_)
        | V::Lambda(_)
        | V::Ref(_)
        | V::Bind(_)
        | V::ExplicitParens(_)
        | V::Construct(_)
        | V::Variant(_)
        | V::Tuple(_)
        | V::Struct(_)
        | V::Array(_)
        | V::ListLit(_)
        | V::Block(_) => true,
        V::Module(m) => !crate::analysis::is_dynamic_module(m),
        _ => false,
    }
}

/// Whether `m`'s `sig` imports `(scope, name)` directly or imports an ancestor
/// module through which the guest body can name it.
fn sig_reaches(
    m: &Module,
    probe: &mut crate::env::Bind,
    scope: &ModPath,
    name: &str,
) -> bool {
    probe.scope = scope.clone();
    probe.name = CompactString::from(name);
    if m.sig_may_import(probe) {
        return true;
    }
    let mut cur: &str = scope.as_ref();
    while let (Some(parent), Some(seg)) = (Path::dirname(cur), Path::basename(cur)) {
        probe.scope = ModPath(Path::from(ArcStr::from(parent)));
        probe.name = CompactString::from(seg);
        if m.sig_may_import(probe) {
            return true;
        }
        cur = parent;
    }
    false
}

/// Whether `sn` imports `(scope, name)` directly or imports an ancestor
/// module through which the guest body can name it.
fn scope_names_reaches(sn: &ScopeNames, scope: &ModPath, name: &str) -> bool {
    let matches_direct = |s: &ModPath, n: &str| {
        let in_chain = |anchor: &ModPath| {
            crate::mod_root(anchor) == crate::mod_root(s)
                && Path::is_parent(&**s, &**anchor)
        };
        sn.imports.into_iter().any(|(_, imp)| {
            imp.name == n
                && (imp.scope == *s || (imp.keyword_anchored && in_chain(&imp.scope)))
        }) || sn.globs.iter().any(|g| match g {
            Glob::Module(mp) => mp == s,
            Glob::Chain(mp) => in_chain(mp),
        })
    };
    if matches_direct(scope, name) {
        return true;
    }
    let mut cur: &str = scope.as_ref();
    while let (Some(parent), Some(seg)) = (Path::dirname(cur), Path::basename(cur)) {
        let parent_mp = ModPath(Path::from(ArcStr::from(parent)));
        if matches_direct(&parent_mp, seg) {
            return true;
        }
        cur = parent;
    }
    false
}

/// Collect `(name, declaration_place)` for every `mod <name> dynamic { .. }`
/// expression inside `e`.
fn collect_dynamic_mods(e: &Expr, out: &mut SmallVec<[(ArcStr, CompactString); 2]>) {
    crate::stack::ensure_sufficient(|| {
        if let ExprKind::Module { name, value } = &e.kind
            && matches!(&**value, ModuleKind::Dynamic { .. })
        {
            let site = crate::typ::declaration_place(&e.ori, e.pos);
            if !out.iter().any(|(n, p)| *n == name.name && *p == site) {
                out.push((name.name.clone(), site));
            }
        }
        e.for_each_child(&mut |c| collect_dynamic_mods(c, out));
    })
}

/// Whether `n` is a `trait` or an `impl`: standing there runs nothing, and its
/// methods' text counts where they can first run ([`Uses::used`]).
fn declares_methods(n: &Node) -> bool {
    matches!(n.view(), NodeView::Impl(_)) || matches!(n.spec().kind, ExprKind::Trait(_))
}

/// An impl no statement walked so far can have run.
struct Unreached {
    def: Arc<ImplDef>,
    /// The trait a call must name to run it. An operator or a print runs a
    /// core trait's and names none.
    called_by: Option<TraitId>,
    /// The abstract type it is for. Any value may be of another target.
    target: Option<AbstractId>,
}

fn unreached_impls(env: &Env) -> LPooled<Vec<Unreached>> {
    let mut out: LPooled<Vec<Unreached>> = LPooled::take();
    for (id, _) in env.impls.iter() {
        for def in env.impls_of(*id).iter().flat_map(|l| l.iter()) {
            out.push(Unreached {
                def: def.clone(),
                called_by: CoreTrait::of_id(*id).is_none().then_some(*id),
                target: match resolve_target(env, &def.target) {
                    Ok(CanonicalTarget { typ: Type::Abstract { id, .. }, .. }) => {
                        Some(id)
                    }
                    _ => None,
                },
            });
        }
    }
    out
}

/// The walk of a unit's statements in text order that finds the first use
/// of a type before a `let` its core impls read.
struct Uses<'a, 'c> {
    ctx: &'c CompileCtx,
    lets: &'c IntMap<BindId, &'a Bind>,
    targets: &'c [(AbstractId, SmallVec<[CoreCapture<'a>; 4]>)],
    /// The targets that read a `let` not yet in `bound`.
    pending: LPooled<IntSet<AbstractId>>,
    bound: LPooled<IntSet<BindId>>,
    unreached: LPooled<Vec<Unreached>>,
    /// The abstract types `targets` and `unreached` are about.
    watched: LPooled<IntSet<AbstractId>>,
    /// What the uses so far mention.
    used_types: LPooled<IntSet<AbstractId>>,
    used_traits: LPooled<IntSet<TraitId>>,
    /// The bindings whose text [`Self::used`] has looked in.
    searched: LPooled<IntSet<BindId>>,
}

impl<'a> Uses<'a, '_> {
    fn name_type(&self, t: &Type, named: &mut Named) {
        collect_pending_ids(t, &self.watched, &self.ctx.env, &mut named.types)
    }

    fn name_pattern(&self, p: &StructPatternNode, named: &mut Named) {
        collect_struct_pattern_pending(p, &self.watched, &self.ctx.env, &mut named.types)
    }

    fn name_let(&self, b: &Bind, named: &mut Named) {
        self.name_type(&b.typ, named);
        self.name_pattern(&b.pattern, named);
        b.pattern.ids(&mut |id| {
            if let Some(bind) = self.ctx.env.by_id.get(&id) {
                self.name_type(&bind.typ, named);
            }
        });
    }

    fn name_def(&self, def: &LambdaDef, named: &mut Named) {
        def.sig().for_each_type(&mut |t| self.name_type(t, named));
        def.for_each_table_expr_type(&mut |_, _, t| self.name_type(t, named));
        def.captured_ids(&mut |id| named.reads.push(id));
        let mut body_mods: SmallVec<[(ArcStr, CompactString); 2]> = SmallVec::new();
        if let Some(body) = def.origin.body_expr() {
            collect_dynamic_mods(body, &mut body_mods);
        }
        let mut default_mods: SmallVec<[(ArcStr, CompactString); 2]> = SmallVec::new();
        for arg in def.argspec.iter() {
            if let Some(d) = arg.kind.default() {
                collect_dynamic_mods(d, &mut default_mods);
            }
        }
        if !body_mods.is_empty() || !default_mods.is_empty() {
            let env = &self.ctx.env;
            let body_scope = def.body_lexical();
            let def_scope = &def.scope.lexical;
            let scopes: SmallVec<[(&ModPath, &ScopeNames); 2]> = env
                .names
                .iter()
                .filter(|(s, sn)| {
                    let Some(base) = Path::basename(&***s) else { return false };
                    let in_body = body_scope.is_some_and(|bs| {
                        Path::is_parent(&**bs, &***s)
                            && body_mods.iter().any(|(n, p)| {
                                n.as_str() == base
                                    && sn
                                        .site
                                        .as_deref()
                                        .is_none_or(|sp| sp == p.as_str())
                            })
                    });
                    let in_default = !default_mods.is_empty()
                        && Path::is_parent(&**def_scope, &***s)
                        && default_mods.iter().any(|(n, p)| {
                            n.as_str() == base
                                && match sn.site.as_deref() {
                                    Some(sp) => sp == p.as_str(),
                                    None => {
                                        **s != *def_scope
                                            && Path::dirname(&***s).unwrap_or("/")
                                                == &***def_scope
                                    }
                                }
                        });
                    in_body || in_default
                })
                .collect();
            if !scopes.is_empty() {
                self.name_dynamic_scopes(&scopes, named);
            }
        }
    }

    fn name_dynamic_scopes(&self, scopes: &[(&ModPath, &ScopeNames)], named: &mut Named) {
        let env = &self.ctx.env;
        let reaches = |scope: &ModPath, name: &str| {
            scopes.iter().any(|(_, sn)| scope_names_reaches(sn, scope, name))
        };
        let in_scope = |scope: &ModPath| scopes.iter().any(|(s, _)| **s == *scope);
        for (&id, b) in env.by_id.iter() {
            if in_scope(&b.scope) {
                self.name_type(&b.typ, named);
            } else if reaches(&b.scope, &b.name) {
                named.reads.push(id);
                self.name_type(&b.typ, named);
            }
        }
        for (scope, defs) in env.lexical.typedefs.into_iter() {
            for (name, td) in defs.into_iter() {
                if in_scope(scope) || reaches(scope, name) {
                    self.name_type(td.typ(), named);
                }
            }
        }
        for (scope, traits) in env.lexical.traits.into_iter() {
            for (name, &tid) in traits.into_iter() {
                if in_scope(scope) || reaches(scope, name) {
                    named.traits.push(tid);
                    if let Some(def) = env.trait_def(tid) {
                        named.reads.extend(def.methods.iter().filter_map(|m| m.default));
                    }
                }
            }
        }
    }

    fn name_dynamic_module(&self, m: &Module, named: &mut Named) {
        let env = &self.ctx.env;
        let mut probe = crate::env::Bind {
            id: BindId::new(),
            typ: Type::Bottom,
            doc: None,
            scope: ModPath::root(),
            name: CompactString::default(),
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            binder: None,
            mutable: false,
        };
        for (&id, b) in env.by_id.iter() {
            if sig_reaches(m, &mut probe, &b.scope, &b.name) {
                named.reads.push(id);
                self.name_type(&b.typ, named);
            }
        }
        for (scope, defs) in env.lexical.typedefs.into_iter() {
            for (name, td) in defs.into_iter() {
                if *scope == m.scope.lexical || sig_reaches(m, &mut probe, scope, name) {
                    self.name_type(td.typ(), named);
                }
            }
        }
        for (scope, traits) in env.lexical.traits.into_iter() {
            for (name, &tid) in traits.into_iter() {
                if *scope == m.scope.lexical || sig_reaches(m, &mut probe, scope, name) {
                    named.traits.push(tid);
                    if let Some(def) = env.trait_def(tid) {
                        named.reads.extend(def.methods.iter().filter_map(|m| m.default));
                    }
                }
            }
        }
        m.exports(&mut |id| {
            if let Some(b) = env.by_id.get(&id) {
                self.name_type(&b.typ, named);
            }
        });
    }

    /// What `n` names itself, its children left out.
    fn name_node(&self, n: &Node, named: &mut Named) {
        match n.view() {
            NodeView::TypeDef(_)
            | NodeView::Constant(_)
            | NodeView::Nop(_)
            | NodeView::Block(_)
            | NodeView::ExplicitParens(_) => (),
            NodeView::Module(m) => {
                if crate::analysis::is_dynamic_module(m) {
                    self.name_dynamic_module(m, named);
                }
            }
            NodeView::Bind(b) => self.name_let(b, named),
            NodeView::Lambda(l) => {
                if let Some(def) = l.def_value().downcast_ref::<LambdaDef>() {
                    self.name_def(def, named)
                }
            }
            view => {
                self.name_type(n.typ(), named);
                match view {
                    NodeView::Ref(r) => named.reads.push(r.id),
                    NodeView::TypeCast(tc) => self.name_type(&tc.target, named),
                    NodeView::Select(sel) => {
                        for (pat, _) in sel.arms.iter() {
                            self.name_type(&pat.type_predicate, named);
                            self.name_pattern(&pat.structure_predicate, named);
                        }
                    }
                    _ => (),
                }
            }
        }
    }

    fn search_let(&mut self, b: &Bind, named: &mut Named) {
        let mut again = false;
        b.pattern.ids(&mut |id| {
            for id in self.ctx.static_callees.variable(id) {
                again |= !self.searched.insert(id);
            }
        });
        if !again {
            self.name_let(b, named);
            self.search(&b.node, named);
        }
    }

    fn search(&mut self, n: &Node, named: &mut Named) {
        crate::stack::ensure_sufficient(|| match n.view() {
            NodeView::Bind(b) => self.search_let(b, named),
            _ if declares_methods(n) => (),
            _ => {
                self.name_node(n, named);
                n.for_each_child(&mut |c| self.search(c, named));
            }
        })
    }

    fn search_read(&mut self, id: BindId, named: &mut Named) {
        if self.searched.contains(&id) {
            return;
        }
        let ctx = self.ctx;
        if let Some(b) = self.lets.get(&id).copied() {
            return self.search_let(b, named);
        }
        // CR claude for claude: [bug/low] The text of a value from an earlier REPL input is
        // not at hand here unless it is a function's own, so a function held in data, or an
        // `Any`, names nothing. After the inputs `type P = Abstract<i64>` and `let s = {f:
        // |x: i64| P(x) == P(2)}`, the input `{ let r = s.f(3); let k = 10; impl Eq for P {
        // let eq = |a, b| a.0 % k == b.0 % k }; r }` prints true where false is right, with
        // no message; with `let f = |x: i64| ..` in place of `s` it is refused. A `let` of
        // an earlier input whose type holds a function or `Any` could count as a use of
        // every type and trait. Every build so far has this. probe:
        // design/review-2026-12-26/repro/fix27-e-03-capture-below-a-use-in-an-earlier-value.gx
        // (fix27-e-03)
        self.searched.insert(id);
        if let Some(tm) = ctx.env.trait_methods.get(&id) {
            self.used_traits.insert(tm.trait_id);
            if let Some(def) = ctx.env.trait_def(tm.trait_id) {
                named.reads.extend(def.methods.iter().filter_map(|m| m.default));
            }
        } else if let Some(def) = static_lambda_def(ctx, id) {
            self.name_def(def, named);
        }
    }

    /// Something that may run a method of the types `named` holds, or of a
    /// trait it names, stands at `site`: refuse if a core impl that can then
    /// run reads a `let` that has no value yet.
    fn used(&mut self, named: &mut Named, site: &Site<'_>) -> Result<()> {
        let mut through = None;
        loop {
            self.used_traits.extend(named.traits.drain(..));
            while let Some(id) = named.reads.pop() {
                self.search_read(id, named);
            }
            self.used_types.extend(named.types.drain());
            let late = self
                .targets
                .iter()
                .filter(|(id, _)| self.used_types.contains(id))
                .find_map(|(_, caps)| {
                    caps.iter().find(|c| !self.bound.contains(&c.cap_id))
                });
            if let Some(cap) = late {
                return Err(self.refusal(cap, through.as_deref(), site));
            }
            let reached = self.unreached.iter().position(|im| {
                im.called_by.is_none_or(|t| self.used_traits.contains(&t))
                    && im.target.is_none_or(|t| self.used_types.contains(&t))
            });
            let Some(i) = reached else { return Ok(()) };
            let im = self.unreached.remove(i).def;
            named.reads.extend(im.methods.into_iter().map(|(_, id)| *id));
            through = Some(im);
        }
    }

    /// The outermost `let` that `cap` is part of and the impl is not, and the
    /// name the method reads of it.
    fn outermost(&self, cap: &CoreCapture<'_>) -> Option<(BindId, &'a Bind)> {
        let holds = |b: &Bind, spec: &Expr| {
            let mut found = false;
            for_each_node(&b.node, &mut |n| found |= n.spec().id == spec.id);
            found
        };
        let mut b = self.lets.get(&cap.cap_id).copied()?;
        for outer in self.lets.values().copied() {
            if holds(outer, &b.spec) && !holds(outer, &cap.im.spec) {
                b = outer;
            }
        }
        let read = self.targets.iter().flat_map(|(_, caps)| caps).find(|c| {
            std::ptr::eq(c.im, cap.im)
                && self.lets.get(&c.cap_id).is_some_and(|l| std::ptr::eq(*l, b))
        });
        let mut id = read.map(|c| c.cap_id);
        b.pattern.ids(&mut |i| id = id.or(Some(i)));
        Some((id?, b))
    }

    /// `through` is the impl whose text mentions the type, where `site` only
    /// reaches it by that.
    fn refusal(
        &self,
        cap: &CoreCapture<'_>,
        through: Option<&ImplDef>,
        site: &Site<'_>,
    ) -> anyhow::Error {
        let outermost = self.outermost(cap);
        let (name, pos) = self
            .ctx
            .env
            .by_id
            .get(&outermost.map_or(cap.cap_id, |(id, _)| id))
            .map(|b| (b.name.as_str(), b.pos))
            .unwrap_or(("?", SourcePosition::default()));
        let at = site
            .chain()
            .map(|s| s.spec)
            .find(|e| !e.mentions_lowered())
            .unwrap_or(site.spec);
        let typ = &cap.im.def.target;
        let own =
            outermost.is_some_and(|(_, b)| site.chain().any(|s| s.spec.id == b.spec.id));
        let through = through
            .and_then(|im| Some((self.ctx.env.trait_def(im.trait_id)?, im)))
            .map(|(t, im)| {
                format_compact!(", through `impl {} for {}`", t.name, im.target)
            })
            .unwrap_or_default();
        let why = match own {
            true => format_compact!(
                "whose own initializer uses `{typ}` at {} (`{at}`){through}, before \
                 `{name}` has a value; have `let {name}` only build values (literals, \
                 constructors, functions, tuples, structs, arrays and reads of other \
                 `let`s), and compute what it needs without `{typ}` in a `let` above it",
                at.pos
            ),
            false => format_compact!(
                "which is evaluated after `{typ}` is used at {} (`{at}`){through}; move \
                 `let {name}` above the use",
                at.pos
            ),
        };
        anyhow!(
            "impl {} for {typ}: method {} captures `{name}` (declared at {pos}), {why}",
            cap.im.trait_def.name,
            cap.method,
        )
        .at(&cap.im.spec)
    }

    fn bind(&mut self, b: &Bind) {
        b.pattern.ids(&mut |id| self.bound.extend(self.ctx.static_callees.variable(id)));
        for (id, caps) in self.targets.iter() {
            if caps.iter().all(|c| self.bound.contains(&c.cap_id)) {
                self.pending.remove(id);
            }
        }
    }

    /// Walk `n` and add what it names to `outer`, less what a use inside it
    /// already answered for. True if `n` only builds values.
    fn walk(
        &mut self,
        n: &Node,
        within: Option<&Site<'_>>,
        outer: &mut Named,
    ) -> Result<bool> {
        if self.pending.is_empty() || declares_methods(n) {
            return Ok(true);
        }
        crate::stack::ensure_sufficient(|| {
            let site = Site { spec: n.spec(), within };
            let mut named = Named::default();
            let assembles = only_builds(n);
            let mut builds = assembles;
            let mut res = Ok(());
            n.for_each_child(&mut |c| {
                if res.is_ok() {
                    res = self.walk(c, Some(&site), &mut named).and_then(|b| {
                        builds &= b;
                        if assembles { Ok(()) } else { self.used(&mut named, &site) }
                    });
                }
            });
            res?;
            self.name_node(n, &mut named);
            // a static list's statements each answered for themselves
            let list = matches!(n.view(), NodeView::Block(_))
                || matches!(
                    n.view(),
                    NodeView::Module(m) if !crate::analysis::is_dynamic_module(m)
                );
            if !builds && !list {
                self.used(&mut named, &site)?;
            }
            if let NodeView::Bind(b) = n.view() {
                self.bind(b);
            }
            outer.types.extend(named.types.drain());
            outer.traits.append(&mut named.traits);
            outer.reads.append(&mut named.reads);
            Ok(builds)
        })
    }
}

/// The `let`s that running `start` reads, through the functions it names and
/// the impls of the traits it calls.
fn collect_value_captures(
    start: &LambdaDef,
    defined_binds: &IntMap<BindId, &Bind>,
    ctx: &CompileCtx,
    out: &mut Vec<BindId>,
) {
    let mut seen_defs: LPooled<IntSet<LambdaId>> = LPooled::take();
    let mut seen_ids: LPooled<IntSet<BindId>> = LPooled::take();
    let mut defs: LPooled<Vec<&LambdaDef>> = LPooled::take();
    let mut ids: LPooled<Vec<BindId>> = LPooled::take();
    defs.push(start);
    loop {
        if let Some(def) = defs.pop() {
            if seen_defs.insert(def.id) {
                def.captured_ids(&mut |id| ids.push(id));
            }
            continue;
        }
        let Some(id) = ids.pop() else { break };
        if !seen_ids.insert(id) || ctx.builtin_bindings.contains_key(&id) {
            continue;
        }
        if let Some(def) = static_lambda_def(ctx, id) {
            defs.push(def);
        } else if let Some(tm) = ctx.env.trait_methods.get(&id) {
            called_methods(&ctx.env, *tm, &mut ids);
        } else if let Some(b) = defined_binds.get(&id) {
            out.push(id);
            for_each_node(&b.node, &mut |n| match n.view() {
                NodeView::Ref(r) => ids.push(r.id),
                NodeView::Lambda(l) => {
                    defs.extend(l.def_value().downcast_ref::<LambdaDef>())
                }
                _ => (),
            });
        }
    }
}

/// The methods a call of `tm` can run. A core trait's run by the types of the
/// values compared or printed, so a call of one names none.
fn called_methods(env: &Env, tm: TraitMethodRef, out: &mut Vec<BindId>) {
    if CoreTrait::of_id(tm.trait_id).is_some() {
        return;
    }
    let Some(def) = env.trait_def(tm.trait_id) else { return };
    let method = &def.methods[tm.index];
    out.extend(method.default);
    for im in env.impls_of(tm.trait_id).iter().flat_map(|l| l.iter()) {
        out.extend(im.methods.get(method.name.as_str()).copied());
    }
}

/// Verify two invariants on core-trait (`Eq`/`Ord`/`Display`/`Cast`) impls
/// across `roots`:
/// 1. A core-trait impl method may read a `let` only if that `let` stands
///    above the first use of the type: a statement that mentions it, by a
///    type or by a name whose text does, and does more than build values.
///    An impl's text belongs to the first use that can run it.
/// 2. Warn when a late `impl Ord` arrives in a later input than its type's
///    declaration, or when a dynamic module reload changes a `sig`-declared
///    `Ord` method's text, since maps already keyed by the type keep their
///    old order and must be rebuilt.
pub(crate) fn check_core_impl_captures(
    roots: &[Node],
    flags: BitFlags<CFlag>,
    reloading: bool,
    ctx: &CompileCtx,
) -> Result<()> {
    let mut declared_abstracts: LPooled<IntSet<AbstractId>> = LPooled::take();
    let mut defined_binds: LPooled<IntMap<BindId, &Bind>> = LPooled::take();
    let mut core_impls: LPooled<Vec<&Impl>> = LPooled::take();

    fn collect<'a>(
        n: &'a Node,
        ctx: &CompileCtx,
        declared: &mut IntSet<AbstractId>,
        binds: &mut IntMap<BindId, &'a Bind>,
        impls: &mut Vec<&'a Impl>,
    ) {
        crate::stack::ensure_sufficient(|| match n.view() {
            NodeView::TypeDef(td) => {
                if let Some(Type::Abstract { id, .. }) =
                    td.definition.as_deref().map(|d| d.typ()).or_else(|| {
                        ctx.env
                            .lexical
                            .typedefs
                            .get(&td.scope)
                            .and_then(|m| m.get(td.name.as_str()))
                            .map(|d| d.typ())
                    })
                {
                    declared.insert(*id);
                }
            }
            NodeView::Bind(b) => {
                b.pattern.ids(&mut |id| {
                    for alias in ctx.static_callees.variable(id) {
                        binds.insert(alias, b);
                    }
                });
                if !matches!(b.node.view(), NodeView::Lambda(_)) {
                    collect(&b.node, ctx, declared, binds, impls);
                }
            }
            NodeView::Impl(im) => {
                if CoreTrait::of_id(im.def.trait_id).is_some() {
                    impls.push(im);
                }
            }
            NodeView::Lambda(_) | NodeView::Constant(_) | NodeView::Nop(_) => (),
            _ => n.for_each_child(&mut |c| collect(c, ctx, declared, binds, impls)),
        });
    }

    for r in roots {
        collect(r, ctx, &mut declared_abstracts, &mut defined_binds, &mut core_impls);
    }
    if core_impls.is_empty() {
        return Ok(());
    }

    let mut targets: LPooled<Vec<(AbstractId, SmallVec<[CoreCapture<'_>; 4]>)>> =
        LPooled::take();
    let mut target_idx: LPooled<IntMap<AbstractId, usize>> = LPooled::take();
    let mut caps: LPooled<Vec<BindId>> = LPooled::take();
    for &im in core_impls.iter() {
        let Ok(CanonicalTarget { typ: Type::Abstract { id: target_id, .. }, .. }) =
            resolve_target(&ctx.env, &im.def.target)
        else {
            continue;
        };
        if CoreTrait::of_id(im.def.trait_id) == Some(CoreTrait::Ord) {
            let late_input =
                im.fulfils.is_none() && !declared_abstracts.contains(&target_id);
            let reloaded_sig = reloading
                && im.def.load.is_some()
                && im.fulfils.as_ref().is_some_and(|f| {
                    let sig_bind = f.entry.methods.get("cmp").copied();
                    let cur_text = ord_cmp_text(&im.spec);
                    match (sig_bind, cur_text) {
                        (Some(bind), Some(cur)) => REPLACED_ORD
                            .lock()
                            .get(&(runtime_ord_key(ctx), bind))
                            .is_none_or(|prev| *prev != cur),
                        _ => true,
                    }
                });
            if late_input || reloaded_sig {
                let (pos, end) = (im.spec.pos, im.spec.end.0);
                ctx.env.warn(
                    flags,
                    &im.spec,
                    pos,
                    end,
                    format_compact!(
                        "impl Ord for {}: maps already keyed by {} keep their previous \
                         order and must be rebuilt to use this implementation",
                        im.def.target,
                        im.def.target
                    ),
                )?;
            }
        }
        for (mname, mbind) in im.def.methods.iter() {
            let Some(def) = static_lambda_def(ctx, *mbind) else { continue };
            caps.clear();
            collect_value_captures(def, &defined_binds, ctx, &mut caps);
            if caps.is_empty() {
                continue;
            }
            caps.sort_by_key(|id| {
                ctx.env
                    .by_id
                    .get(id)
                    .map(|b| (b.pos.line, b.pos.column, id.inner()))
                    .unwrap_or((i32::MAX, i32::MAX, id.inner()))
            });
            let idx = match target_idx.get(&target_id) {
                Some(&i) => i,
                None => {
                    let i = targets.len();
                    target_idx.insert(target_id, i);
                    targets.push((target_id, SmallVec::new()));
                    i
                }
            };
            let entry = &mut targets[idx].1;
            for &cap_id in caps.iter() {
                if !entry.iter().any(|c| c.cap_id == cap_id && std::ptr::eq(c.im, im)) {
                    entry.push(CoreCapture {
                        cap_id,
                        im,
                        method: ArcStr::from(mname.as_str()),
                    });
                }
            }
        }
    }
    if targets.is_empty() {
        return Ok(());
    }

    // CR claude for claude: [bug/low] A `let` in a select arm counts as standing above
    // every use below the arm, but its arm may never be taken. `select n { 1 => { let k
    // = 10; impl Ord for P { .. k .. }; .. }, _ => map::len({P(1) => .., P(2) => ..,
    // P(3) => ..}) }` over 2 prints 1 where 3 keys are right, both engines, no message:
    // the impl is global and `k` has no value. An impl in a function body is refused for
    // that reason ("an implementation is global"), and in a `fresh` block with it.
    // Refuse one in an arm that reads a `let` of the arm the same way, or count the
    // arm's `let`s as bound only until the arm ends, which keeps a program that is one
    // arm (pin core_trait_capture_below_constants_in_an_arm). Every build so far has
    // this. probe:
    // design/review-2026-12-26/repro/fix27-e-02-capture-in-an-arm-never-taken.gx
    // (fix27-e-02)
    let unreached = unreached_impls(&ctx.env);
    let mut uses = Uses {
        ctx,
        lets: &defined_binds,
        targets: &targets,
        pending: targets.iter().map(|(id, _)| *id).collect(),
        bound: LPooled::take(),
        watched: targets
            .iter()
            .map(|(id, _)| *id)
            .chain(unreached.iter().filter_map(|im| im.target))
            .collect(),
        unreached,
        used_types: LPooled::take(),
        used_traits: LPooled::take(),
        searched: LPooled::take(),
    };
    for r in roots {
        uses.walk(r, None, &mut Named::default())?;
    }
    Ok(())
}

/// Can any core-trait hook fire, including an empty `Cast` impl that
/// opts an abstract type into casting through its representation?
pub fn hooks_live(env: &Env) -> bool {
    value_hooks_live(env) || cast_hooks_live(env)
}

/// Can any non-`Cast` core-trait hook (`Eq`, `Ord`, `Display`) run code?
pub fn value_hooks_live(env: &Env) -> bool {
    [CoreTrait::Eq, CoreTrait::Ord, CoreTrait::Display]
        .into_iter()
        .any(|t| trait_hooks_live(env, t))
}

/// Can an `Eq` hook run code?
pub fn eq_hooks_live(env: &Env) -> bool {
    trait_hooks_live(env, CoreTrait::Eq)
}

/// Can an `Ord` hook run code?
pub fn ord_hooks_live(env: &Env) -> bool {
    trait_hooks_live(env, CoreTrait::Ord)
}

/// Can a `Display` hook run code?
pub fn display_hooks_live(env: &Env) -> bool {
    trait_hooks_live(env, CoreTrait::Display)
}

/// Does any `Cast` implementation exist (including representation-only
/// marker impls)?
pub fn cast_hooks_live(env: &Env) -> bool {
    trait_hooks_live(env, CoreTrait::Cast)
}

fn with_hooks_inner<T>(ctx: &mut ExecCtx<'_>, f: impl FnOnce() -> T) -> T {
    let handle = ValueHookDispatch {
        state: ctx as *mut ExecCtx<'_> as *mut u8,
        eq: dispatch_eq,
        eq_applies: dispatch_eq_applies,
        hash: dispatch_hash,
        cmp: dispatch_cmp,
        cmp_applies: dispatch_cmp_applies,
        fmt: dispatch_fmt,
        to_value: dispatch_to_value,
        from_value: dispatch_from_value,
        read_as_rep: dispatch_read_as_rep,
    };
    abstract_value::with_value_hooks(&handle, f)
}

/// Loan the context to the value seam for the duration of `f`: any
/// `Value` comparison, print, or `Cast` inside honors a core-trait
/// implementation. `f` sees no context, so the loan is exclusive; a
/// hook dispatches through the context over an event of the seam's
/// own. Loans nest.
pub fn with_hooks<T>(ctx: &mut ExecCtx<'_>, f: impl FnOnce() -> T) -> T {
    if !hooks_live(&ctx.env) {
        return f();
    }
    with_hooks_inner(ctx, f)
}

/// Like [`with_hooks`], for operations that only compare, hash, order,
/// or display values and never invoke `Cast`. Skips the loan when only
/// `Cast` implementations exist.
pub fn with_value_hooks<T>(ctx: &mut ExecCtx<'_>, f: impl FnOnce() -> T) -> T {
    if !value_hooks_live(&ctx.env) {
        return f();
    }
    with_hooks_inner(ctx, f)
}

/// Render or convert under the loan: `f` reads through the `Env` it is
/// given, the context's own when no hook can fire, else a snapshot
/// (the maps are persistent, so a clone shares every node), so a hook
/// that builds or runs its site through the context invalidates
/// nothing `f` reads.
pub fn with_display_hooks<T>(ctx: &mut ExecCtx<'_>, f: impl FnOnce(&Env) -> T) -> T {
    if !hooks_live(&ctx.env) {
        return f(&ctx.env);
    }
    let env = ctx.env.clone();
    with_hooks_inner(ctx, || f(&env))
}

/// Like [`with_display_hooks`], skipping the `Env` clone and loan when
/// only `Cast` implementations exist (for operations that cannot invoke
/// `Cast`).
pub fn with_value_display_hooks<T>(
    ctx: &mut ExecCtx<'_>,
    f: impl FnOnce(&Env) -> T,
) -> T {
    if !value_hooks_live(&ctx.env) {
        return f(&ctx.env);
    }
    let env = ctx.env.clone();
    with_hooks_inner(ctx, || f(&env))
}

/// Refuse a value whose ordering reaches a reference, under the caller's hooks,
/// naming `spec` where given.
pub fn ordered_at(v: &Value, spec: Option<&Expr>) -> bool {
    if crate::reference::orderable(v) {
        true
    } else {
        match spec {
            Some(spec) => super::error::report_failure!(&format_compact!(
                "references have no order, including under Any {}",
                crate::diagnostic_site(spec)
            )),
            None => super::error::report_failure!(
                "references have no order, including under Any"
            ),
        }
        false
    }
}

/// Refuse a value whose ordering reaches a reference, under the caller's hooks.
pub fn ordered(v: &Value) -> bool {
    ordered_at(v, None)
}

#[cfg(test)]
#[path = "coretraits_test.rs"]
mod test;
