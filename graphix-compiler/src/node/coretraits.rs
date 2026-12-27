//! The core traits `Eq`, `Ord`, `Display` and `Cast`.
//!
//! A user implementation is consulted from `Value`'s own
//! `eq`/`partial_cmp`/`Debug` on a `GxAbstract`, and from the cast walk
//! and the writers for `Cast`, through a thread-local handle loaned by
//! [`with_hooks`]; without a loan or an implementation the structural
//! case applies, and `Cast` refuses. A bottoming implementation resolves
//! per key like NaN: a bottom key sorts below every real key and equal
//! to other bottom keys.

use super::genn::SynthCall;
use crate::{
    BindId, Event, ExecCtx, Notify, Scope, TagValue, TypArc,
    abstract_value::{self, CastHook, GxAbstract, ValueHookDispatch},
    branch::RtView,
    env::{Env, ImplDef},
    expr::{Expr, ExprId},
    typ::{AbstractId, CoreTrait, FnType, TVar, Type},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::Value;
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
        // CR claude for eric: [bug/high] A core-trait method that captures a `let`
        // written below a use of the type finds that binding bottom in the first cycle,
        // so the method produces nothing here and the bottom-key rule answers: `P(1) ==
        // P(2)` is true, a map of three distinct keys holds one, `"[p]"` prints the
        // structural form, a Cast write is an error. The comparing node does not depend
        // on the capture, so it never runs again and the wrong answer stands, in both
        // engines, with the check passing. A module that writes `mod table;` first and
        // its rank table and `impl Ord` below it does this to every map literal at the
        // top of `table`. A user trait called from the same place gets the right
        // answer, since its call reads the capture as a late reader
        // (design/dense_delivery.md, A fire the walk passed). Either refuse a
        // core-trait implementation that captures a value `let` a use of the type can
        // precede, naming the `let` to move, or have a dispatch that reads a
        // never-valued capture record its node to run again next cycle. probe:
        // design/review-2026-12-26/repro/c-traits-hook-capture-below-use.sh The choice
        // is D97 in cr-discuss.md. (c-traits-01)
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

/// Run the method `m` on a pair of one abstract type instantiation
/// (callers have already verified `id` and `params_key` match): `None` =
/// no implementation.
fn pair(
    ctx: &mut ExecCtx<'_>,
    m: Method,
    a: &GxAbstract,
    b: &GxAbstract,
) -> Option<Option<Value>> {
    let typ = a.typ();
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
}

fn dispatch_cmp_applies(state: *mut u8, a: &GxAbstract) -> bool {
    // SAFETY: with_hooks lends its context exclusively to this dispatch.
    let ctx = unsafe { lent(state) };
    let typ = a.typ();
    impl_for(&ctx.env, CoreTrait::Ord, &typ)
        .and_then(|(im, _)| method_bind(&ctx.env, Method::Cmp, &im).ok().flatten())
        .is_some()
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
    let part = call_hook(ctx, Method::Hash, &a.typ(), &[as_value(a)]).ran()??;
    Some(match abstract_value::get(&part) {
        Some(g) if g.id == a.id && g.params_key() == a.params_key() => g.payload.clone(),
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
