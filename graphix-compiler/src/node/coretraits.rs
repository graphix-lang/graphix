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
    traits::{CanonicalTarget, Impl, resolve_target},
};
use crate::{
    ApplyView, BindId, CFlag, CompileCtx, Event, ExecCtx, LambdaId, Node, NodeView,
    Notify, Scope, SourcePosition, TagValue, TypArc,
    abstract_value::{self, CastHook, GxAbstract, ValueHookDispatch},
    branch::RtView,
    env::{Env, ImplDef},
    expr::{At, Expr, ExprId},
    typ::{AbstractId, CoreTrait, FnType, TVar, Type, TypeDefId},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::cmp::Ordering;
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

/// The method signature behind a binding, for the `Impl` node's
/// prototype call sites.
pub(crate) fn method_ftype(env: &Env, bind: BindId) -> Option<TypArc<FnType>> {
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
        self.generation += 1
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

// CR claude for claude: [bug/medium] This and `dispatch_cmp_applies` look for a
// parameter that is `Type::Bottom` itself and miss one that is a cell bound to it,
// which is what the interpreter's values carry. So with `impl Eq for Opt<i64>`,
// `array::dedup([Opt(`None), one])` gives 1 in native code and 2 with --no-fusion,
// though the two values are `==` in both. Look through the cell. If D100 is ruled (a)
// both functions go away. probe:
// design/review-2026-12-26/repro/rev1227-05-undecided-dedup-engines-differ.gx
// (rev1227-05)
/// For a value `a` carrying a `Bottom` parameter, find `Eq` impl targets on
/// `a.id` that hold `a.typ()`. Returns `Some(Some(t))` when a single concrete
/// impl matches, `Some(None)` when multiple or parametric impls match (so
/// `Eq` applies and hash falls back to type-only), or `None` when none
/// matches.
fn eq_target_for_bottom(env: &Env, a: &GxAbstract) -> Option<Option<Type>> {
    if !a.params.iter().any(|p| matches!(p, Type::Bottom)) {
        return None;
    }
    let at = a.typ();
    let mut found: Option<Option<Type>> = None;
    for (im, canonical) in impls_on(env, CoreTrait::Eq, a.id) {
        let holds = if im.params.is_empty() {
            canonical.decided_holds(env, &at).unwrap_or(false)
        } else {
            crate::typ::bounds::scoped(|| {
                canonical.reset_tvars().decided_holds(env, &at).unwrap_or(false)
            })
        };
        if !holds {
            continue;
        }
        if !im.params.is_empty() {
            return Some(None);
        }
        match &found {
            None => found = Some(Some(canonical)),
            Some(_) => return Some(None),
        }
    }
    found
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
    let typ = a.typ();
    impl_for(&ctx.env, CoreTrait::Eq, &typ).is_some()
        || eq_target_for_bottom(&ctx.env, a).is_some()
}

fn dispatch_cmp_applies(state: *mut u8, a: &GxAbstract) -> bool {
    // SAFETY: with_hooks lends its context exclusively to this dispatch.
    let ctx = unsafe { lent(state) };
    let typ = a.typ();
    if impl_for(&ctx.env, CoreTrait::Ord, &typ)
        .and_then(|(im, _)| method_bind(&ctx.env, Method::Cmp, &im).ok().flatten())
        .is_some()
    {
        return true;
    }
    if a.params.iter().any(|p| matches!(p, Type::Bottom)) {
        return impls_on(&ctx.env, CoreTrait::Ord, a.id).any(|(im, canonical)| {
            method_bind(&ctx.env, Method::Cmp, &im).ok().flatten().is_some()
                && crate::typ::bounds::scoped(|| {
                    let target = if im.params.is_empty() {
                        canonical
                    } else {
                        canonical.reset_tvars()
                    };
                    target.decided_holds(&ctx.env, &typ).unwrap_or(false)
                })
        });
    }
    false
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
    let typ = a.typ();
    let dispatch_typ = if impl_for(&ctx.env, CoreTrait::Eq, &typ).is_some() {
        typ
    } else {
        eq_target_for_bottom(&ctx.env, a).flatten()?
    };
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

fn typ_holds_abstract_id(t: &Type, target: AbstractId, env: &Env) -> bool {
    fn walk(
        t: &Type,
        target: AbstractId,
        env: &Env,
        seen: &mut crate::typ::PinnedNodeSet,
        seen_defs: &mut AHashSet<TypeDefId>,
    ) -> bool {
        crate::stack::ensure_sufficient(|| {
            if !seen.visit_node(t) {
                return false;
            }
            match t {
                Type::Fn(_) => false,
                Type::Abstract { id, params } => {
                    *id == target
                        || params.iter().any(|p| walk(p, target, env, seen, seen_defs))
                }
                Type::TVar(tv) => {
                    tv.binding().is_some_and(|b| walk(&b, target, env, seen, seen_defs))
                }
                Type::Settled(s) => walk(&s.typ, target, env, seen, seen_defs),
                Type::Ref(tr) => {
                    if tr.params.iter().any(|p| walk(p, target, env, seen, seen_defs)) {
                        return true;
                    }
                    let Some((def_key, expanded)) = t.lookup_ref_probe(env) else {
                        return false;
                    };
                    if !seen_defs.insert(def_key) {
                        return false;
                    }
                    let hit = walk(&expanded, target, env, seen, seen_defs);
                    seen_defs.remove(&def_key);
                    hit
                }
                t => {
                    let mut hit = false;
                    t.for_each_child(&mut |c| {
                        if !hit {
                            hit = walk(c, target, env, seen, seen_defs);
                        }
                    });
                    hit
                }
            }
        })
    }
    let mut seen = crate::typ::PinnedNodeSet::new();
    let mut seen_defs: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    walk(t, target, env, &mut seen, &mut seen_defs)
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

// CR claude for claude: [perf/low] Each call above a captured `let` walks the callee
// and all it calls again, since `seen` lives for one question only. 400 helpers, 800
// calls and 4 types take 0.8 s to check, 0.08 s without the capture. Keep the answer
// for each definition and type. A rule that reads only the text (D101) would delete
// this. probe: design/review-2026-12-26/repro/rev1227-14-capture-walk-cost.py
// (rev1227-14)
fn def_uses_abstract(
    def: &LambdaDef,
    target: AbstractId,
    ctx: &CompileCtx,
    seen: &mut IntSet<LambdaId>,
) -> bool {
    if !seen.insert(def.id) {
        return false;
    }
    let mut hit = false;
    def.for_each_table_type(&mut |_, t| {
        if !hit && typ_holds_abstract_id(t, target, &ctx.env) {
            hit = true;
        }
    });
    if hit {
        return true;
    }
    let mut callees: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
    def.captured_ids(&mut |cap| {
        if let Some(d) = static_lambda_def(ctx, cap) {
            callees.push(d);
        }
    });
    callees.into_iter().any(|d| def_uses_abstract(d, target, ctx, seen))
}

fn expr_uses_abstract_fn(n: &Node, target: AbstractId, ctx: &CompileCtx) -> bool {
    let mut hit = false;
    crate::fusion::for_each_node(n, &mut |sub| {
        if hit {
            return;
        }
        let def = match sub.view() {
            NodeView::Lambda(l) => l.def_value().downcast_ref::<LambdaDef>(),
            NodeView::Ref(r) => static_lambda_def(ctx, r.id),
            _ => None,
        };
        if let Some(d) = def {
            let mut seen: LPooled<IntSet<LambdaId>> = LPooled::take();
            if def_uses_abstract(d, target, ctx, &mut seen) {
                hit = true;
            }
        }
    });
    hit
}

fn collect_value_captures(
    start: &LambdaDef,
    defined_binds: &IntMap<BindId, &Bind>,
    ctx: &CompileCtx,
    out: &mut Vec<BindId>,
) {
    let mut seen_defs: LPooled<IntSet<LambdaId>> = LPooled::take();
    let mut seen_binds: LPooled<IntSet<BindId>> = LPooled::take();
    let mut def_work: LPooled<Vec<&LambdaDef>> = LPooled::take();
    let mut bind_work: LPooled<Vec<BindId>> = LPooled::take();
    if seen_defs.insert(start.id) {
        def_work.push(start);
    }
    while !def_work.is_empty() || !bind_work.is_empty() {
        while let Some(def) = def_work.pop() {
            def.captured_ids(&mut |cap| {
                if ctx.builtin_bindings.contains_key(&cap) {
                    return;
                }
                if let Some(callee) = static_lambda_def(ctx, cap) {
                    if seen_defs.insert(callee.id) {
                        def_work.push(callee);
                    }
                    return;
                }
                if defined_binds.contains_key(&cap) && seen_binds.insert(cap) {
                    out.push(cap);
                    bind_work.push(cap);
                }
            });
        }
        while let Some(bid) = bind_work.pop() {
            let Some(bnode) = defined_binds.get(&bid) else { continue };
            crate::fusion::for_each_node(&bnode.node, &mut |n| match n.view() {
                NodeView::Ref(r) => {
                    if ctx.builtin_bindings.contains_key(&r.id) {
                        return;
                    }
                    if let Some(callee) = static_lambda_def(ctx, r.id) {
                        if seen_defs.insert(callee.id) {
                            def_work.push(callee);
                        }
                    } else if defined_binds.contains_key(&r.id) && seen_binds.insert(r.id)
                    {
                        out.push(r.id);
                        bind_work.push(r.id);
                    }
                }
                NodeView::Lambda(l) => {
                    if let Some(d) = l.def_value().downcast_ref::<LambdaDef>()
                        && seen_defs.insert(d.id)
                    {
                        def_work.push(d);
                    }
                }
                _ => (),
            });
        }
    }
}

// CR claude for eric: [bug/high] c-traits-01 is still open for every use this check
// can't trace. It follows calls to find what uses the type before the captured `let`
// has a value, and gives up at a function kept in a struct or an array, reached through
// a reference, held in a `let mut`, picked by a select, or run as a trait's method or
// default body, and at a `val` of a sibling module. In each of those `P(1) == P(2)` is
// still silently true. Following more shapes won't end it, and it also refuses programs
// that are right (rev1227-09). D101 asks for a rule that reads only the text: a
// core-trait method may read a `let` only if the `let` stands above the first statement
// that mentions the type. probe:
// design/review-2026-12-26/repro/rev1227-10-capture-check-misses.sh (rev1227-10)
/// Verify two invariants on core-trait (`Eq`/`Ord`/`Display`/`Cast`) impls
/// across `roots`:
/// 1. Refuse a core-trait impl method that captures a value `let` evaluated
///    after a use of its type in the same compilation unit, naming the `let`
///    to move up.
/// 2. Warn when a late `impl Ord` arrives in a later input than its type's
///    declaration, or when a dynamic module reload re-registers a
///    `sig`-declared `Ord`, since maps already keyed by the type keep their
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
                if let Some(def) = ctx
                    .env
                    .lexical
                    .typedefs
                    .get(&td.scope)
                    .and_then(|m| m.get(td.name.as_str()))
                    && let Type::Abstract { id, .. } = def.typ()
                {
                    declared.insert(*id);
                }
            }
            NodeView::Bind(b) => {
                b.pattern.ids(&mut |id| {
                    binds.insert(id, b);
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

    // CR claude for claude: [readability/low] Two faults in this refusal's message.
    // Which type it names, when several are at fault, follows the hash map's order and
    // changes from run to run: P, Q or R for one program. And a use inside a `seq` is
    // printed as the compiler's lowering, `{ let #seqv4611.. = P(1); any(#seqpc.. ~!
    // ..) }`, instead of the program's text. probe:
    // design/review-2026-12-26/repro/rev1227-13-capture-refusal-varies.gx,
    // rev1227-13-capture-refusal-seq-names.gx (rev1227-13)
    let mut by_target: LPooled<AHashMap<AbstractId, SmallVec<[CoreCapture<'_>; 4]>>> =
        LPooled::take();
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
            // CR claude for claude: [bug/low] A reload warns that maps keyed by the
            // type must be rebuilt whenever its `sig` declares an `Ord`, even if the
            // reload didn't touch the `Ord`. A module that reloads often repeats a
            // warning that is false, and under `-W error` the reload is refused and the
            // old load keeps running. Warn only when the method's text changed. probe:
            // design/review-2026-12-26/repro/rev1227-12-reload-warns-unchanged-ord.gx
            // (rev1227-12)
            let reloaded_sig = reloading && im.def.load.is_some() && im.fulfils.is_some();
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
            let entry = by_target.entry(target_id).or_default();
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
    if by_target.is_empty() {
        return Ok(());
    }

    let mut bound: LPooled<IntSet<BindId>> = LPooled::take();
    // CR claude for claude: [bug/high] This refuses right programs, with advice that
    // can't be followed. It walks a `let`'s initializer before the `let` counts as
    // evaluated, so `type V = Abstract<i64>; let zero = V(0); impl Eq for V { let eq =
    // |a, b| a.0 - zero.0 == b.0 - zero.0 }` is refused with "move `let zero` above the
    // use", where the use is the `V(0)` inside `let zero`. And it matches uses by the
    // type's id alone, so `impl Eq for B<string>` is refused for a comparison of two
    // `B<i64>`. b30e3195f accepts all four programs in the repro and answers them
    // rightly. See (rev1227-10) for the rule I would put in its place. probe:
    // design/review-2026-12-26/repro/rev1227-09-capture-self-use-refused.sh
    // (rev1227-09)
    fn walk_order<'a>(
        n: &'a Node,
        ctx: &CompileCtx,
        by_target: &AHashMap<AbstractId, SmallVec<[CoreCapture<'a>; 4]>>,
        bound: &mut IntSet<BindId>,
    ) -> Result<()> {
        crate::stack::ensure_sufficient(|| match n.view() {
            NodeView::Bind(b) => {
                if !matches!(b.node.view(), NodeView::Lambda(_)) {
                    walk_order(&b.node, ctx, by_target, bound)?;
                }
                b.pattern.ids(&mut |id| {
                    bound.insert(id);
                });
                Ok(())
            }
            NodeView::Lambda(_)
            | NodeView::Impl(_)
            | NodeView::TypeDef(_)
            | NodeView::Constant(_)
            | NodeView::Nop(_) => Ok(()),
            NodeView::Block(_) | NodeView::Module(_) | NodeView::ExplicitParens(_) => {
                let mut res = Ok(());
                n.for_each_child(&mut |c| {
                    if res.is_ok() {
                        res = walk_order(c, ctx, by_target, bound);
                    }
                });
                res
            }
            _ => {
                for (&target_id, caps) in by_target.iter() {
                    let Some(pending) = caps.iter().find(|c| !bound.contains(&c.cap_id))
                    else {
                        continue;
                    };
                    let direct_use = typ_holds_abstract_id(n.typ(), target_id, &ctx.env)
                        || matches!(
                            n.view(),
                            NodeView::TypeCast(tc)
                                if typ_holds_abstract_id(&tc.target, target_id, &ctx.env)
                        );
                    let call_use = !direct_use
                        && match n.view() {
                            NodeView::CallSite(cs) => {
                                let resolved = cs
                                    .static_target()
                                    .and_then(|t| ctx.lambda_defs.get(&t.definition))
                                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                                    .or_else(|| match cs.resolved_apply() {
                                        Some(ApplyView::Lambda(g)) => ctx
                                            .lambda_defs
                                            .get(&g.id())
                                            .and_then(|v| v.downcast_ref::<LambdaDef>()),
                                        _ => None,
                                    });
                                resolved.is_some_and(|d| {
                                    let mut seen: LPooled<IntSet<LambdaId>> =
                                        LPooled::take();
                                    def_uses_abstract(d, target_id, ctx, &mut seen)
                                }) || expr_uses_abstract_fn(cs.fnode(), target_id, ctx)
                                    || cs.args.values().any(|a| {
                                        a.node.as_ref().is_some_and(|an| {
                                            expr_uses_abstract_fn(an, target_id, ctx)
                                        })
                                    })
                            }
                            _ => false,
                        };
                    if direct_use || call_use {
                        let (bname, bpos) = ctx
                            .env
                            .by_id
                            .get(&pending.cap_id)
                            .map(|b| (b.name.as_str(), b.pos))
                            .unwrap_or(("?", SourcePosition::default()));
                        return Err(anyhow!(
                            "impl {} for {}: method {} captures `{bname}` (declared at \
                             {bpos}), which is evaluated after `{}` is used at {} (`{}`); \
                             move `let {bname}` above the use",
                            pending.im.trait_def.name,
                            pending.im.def.target,
                            pending.method,
                            pending.im.def.target,
                            n.spec().pos,
                            n.spec(),
                        )
                        .at(&pending.im.spec));
                    }
                }
                let mut res = Ok(());
                n.for_each_child(&mut |c| {
                    if res.is_ok() {
                        res = walk_order(c, ctx, by_target, bound);
                    }
                });
                res
            }
        })
    }

    for r in roots {
        walk_order(r, ctx, &by_target, &mut bound)?;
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
