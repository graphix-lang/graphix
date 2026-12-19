use crate::{
    BindId, BuiltinBindInfo, CompileCtx, Control, DefAssertions, ExecCtx, LambdaId,
    UnresolvedTraitCalls, analysis, branch,
    env::Env,
    expr::{self, ExprId},
    node,
    tracked::{TrackedMap, TrackedSet},
};
use ahash::AHashMap;
use arcstr::ArcStr;
use netidx_value::Value;
use nohash::IntSet;
use parking_lot::Mutex;
use smallvec::SmallVec;
use std::sync::atomic::{AtomicU64, Ordering};
use triomphe::Arc;

/// The live holds on bindings whose definitions calls bound statically
/// ([`CompileCtx::static_callees`]): per binding, each holding call with
/// the number of holders that hold it, and the bindings that are one
/// variable, with the count of the changes to those. One index serves a
/// context and every compile task it forks.
#[derive(Debug, Default)]
pub(crate) struct StaticCallees(Mutex<Holds>, AtomicU64);

#[derive(Debug, Default)]
struct Holds {
    calls: AHashMap<BindId, SmallVec<[(Arc<expr::Expr>, u32); 1]>>,
    joined: AHashMap<BindId, Side>,
    /// Every binding whose entry in `joined` changed since `aliases` was
    /// read.
    touched: Vec<BindId>,
    /// The holds of a body being replaced, which a write its replacement
    /// makes does not see ([`StaticCallees::set_aside`]).
    aside: AHashMap<(BindId, ExprId), u32>,
    /// The bindings of a body being replaced: no longer one variable with
    /// another to its replacement's compile.
    aside_vars: AHashMap<BindId, u32>,
    /// `joined` as the runtime takes it, as of the change it was read at.
    aliases: branch::VarAliases,
    /// The bindings of the pairs a deletion keeps ([`StaticCallees::keep`]).
    kept: IntSet<BindId>,
}

/// A binding's side of the interface pairs it is in
/// ([`StaticCallees::join`]).
#[derive(Debug, Clone)]
enum Side {
    /// It implements the `val` whose binding this is.
    Inner(BindId),
    /// It is a `val`'s, implemented by these: a reload's body joins its
    /// own before the body it replaces retires.
    Outer(SmallVec<[BindId; 1]>),
}

impl Side {
    /// The bindings on the other side.
    fn with(&self) -> &[BindId] {
        match self {
            Side::Inner(outer) => std::slice::from_ref(outer),
            Side::Outer(inners) => inners,
        }
    }
}

impl StaticCallees {
    /// Snapshot the `joined` map so a rolled-back check or panic restores it.
    fn snapshot_joined(&self) -> AHashMap<BindId, Side> {
        self.0.lock().joined.clone()
    }

    /// Restore `joined` to a previously snapshotted state.
    fn restore_joined(&self, joined: AHashMap<BindId, Side>) {
        let mut held = self.0.lock();
        if held.joined.len() == joined.len()
            && held.joined.keys().all(|k| joined.contains_key(k))
        {
            held.joined = joined;
            return;
        }
        let old = std::mem::replace(&mut held.joined, joined);
        for k in old.into_keys() {
            held.touched.push(k);
        }
        let new_keys: SmallVec<[BindId; 8]> = held.joined.keys().copied().collect();
        held.touched.extend(new_keys);
        self.1.fetch_add(1, Ordering::Relaxed);
    }

    /// Hold `id` for the call `call`, until the hold drops.
    pub(crate) fn hold(
        index: &Arc<Self>,
        id: BindId,
        call: &Arc<expr::Expr>,
    ) -> StaticHold {
        let mut held = index.0.lock();
        let calls = held.calls.entry(id).or_default();
        match calls.iter_mut().find(|(c, _)| c.id == call.id) {
            Some((_, n)) => *n += 1,
            None => calls.push((call.clone(), 1)),
        }
        StaticHold { index: index.clone(), id, call: call.clone() }
    }

    /// A call holding `id`, if one is live and not set aside.
    pub(crate) fn held(&self, id: BindId) -> Option<Arc<expr::Expr>> {
        let held = self.0.lock();
        let aside = |call: ExprId| held.aside.get(&(id, call)).copied().unwrap_or(0);
        let calls = held.calls.get(&id)?;
        calls.iter().find(|(c, n)| *n > aside(c.id)).map(|(c, _)| c.clone())
    }

    /// Leave `holds`, a replaced body's, out of [`Self::held`], and its
    /// bindings `vars` out of the variables they are one with, until the
    /// guard drops: the body goes when its replacement compiles.
    pub(crate) fn set_aside(
        index: &Arc<Self>,
        holds: Vec<(BindId, ExprId)>,
        vars: Vec<BindId>,
    ) -> AsideHolds {
        let mut held = index.0.lock();
        for key in holds.iter() {
            *held.aside.entry(*key).or_default() += 1;
        }
        for id in vars.iter() {
            *held.aside_vars.entry(*id).or_default() += 1;
        }
        AsideHolds { index: index.clone(), holds, vars }
    }

    /// `inner` and `outer` are one variable, a write to either reaching
    /// the other: the binding implementing an interface's `val`, and the
    /// `val`'s.
    pub(crate) fn join(&self, inner: BindId, outer: BindId) {
        let mut held = self.0.lock();
        self.1.fetch_add(1, Ordering::Relaxed);
        held.touched.extend([inner, outer]);
        held.joined.insert(inner, Side::Inner(outer));
        let side =
            held.joined.entry(outer).or_insert_with(|| Side::Outer(SmallVec::new()));
        if let Side::Outer(inners) = side
            && !inners.contains(&inner)
        {
            inners.push(inner)
        }
    }

    /// `inner` and `outer` are no longer one variable.
    pub(crate) fn unjoin(&self, inner: BindId, outer: BindId) {
        if self.0.lock().unjoin(inner, outer) {
            self.1.fetch_add(1, Ordering::Relaxed);
        }
    }

    /// `inner` and `outer`, about to be deleted together, stay one
    /// variable through [`Self::forget`] until [`Self::part`] or
    /// [`Self::release_kept`].
    pub(crate) fn keep(&self, inner: BindId, outer: BindId) {
        let mut held = self.0.lock();
        held.kept.insert(inner);
        held.kept.insert(outer);
    }

    /// Whether `id` is of a pair [`Self::keep`] holds.
    pub(crate) fn kept(&self, id: BindId) -> bool {
        self.0.lock().kept.contains(&id)
    }

    /// `inner` leaves `outer`, a pair [`Self::keep`] held.
    pub(crate) fn part(&self, inner: BindId, outer: BindId) {
        self.0.lock().part(inner, outer);
        self.1.fetch_add(1, Ordering::Relaxed);
    }

    /// `id`, a deleted binding whose last name went, leaves the pairs
    /// [`Self::keep`] held it in: each binding it was the variable of, or
    /// `None` when it was in none.
    pub(crate) fn release_kept(&self, id: BindId) -> Option<SmallVec<[BindId; 1]>> {
        let mut held = self.0.lock();
        if !held.kept.contains(&id) {
            return None;
        }
        let mut inners = SmallVec::new();
        match held.joined.get(&id) {
            None => {
                held.kept.remove(&id);
            }
            Some(Side::Inner(outer)) => {
                let outer = *outer;
                held.part(id, outer)
            }
            Some(Side::Outer(with)) => {
                inners = with.clone();
                inners.iter().for_each(|inner| held.part(*inner, id))
            }
        }
        self.1.fetch_add(1, Ordering::Relaxed);
        Some(inners)
    }

    /// `id` and every binding it is one variable with.
    pub(crate) fn variable(&self, id: BindId) -> SmallVec<[BindId; 2]> {
        let held = self.0.lock();
        let mut ids: SmallVec<[BindId; 2]> = smallvec::smallvec![id];
        held.close_over_joins(&mut ids);
        ids
    }

    /// Each binding implementing a `val` mapped to the val's, its variable
    /// at run time, when a join or an unjoin changed them after the change
    /// `read_at` counts, a table's [`branch::VarAliases::read_at`]. Each
    /// view of the runtime asks with its own table's, so a forked branch's
    /// sync takes nothing from its sibling's.
    pub(crate) fn aliases_after(&self, read_at: u64) -> Option<branch::VarAliases> {
        if self.1.load(Ordering::Relaxed) == read_at {
            return None;
        }
        let mut held = self.0.lock();
        let now = self.1.load(Ordering::Relaxed);
        if held.aliases.read_at() != now {
            let Holds { joined, touched, aliases, .. } = &mut *held;
            touched.sort_unstable();
            touched.dedup();
            let changes = touched.drain(..).map(|id| match joined.get(&id) {
                Some(Side::Inner(outer)) => (id, Some(*outer)),
                Some(Side::Outer(_)) | None => (id, None),
            });
            *aliases = aliases.updated(changes, now)
        }
        Some(held.aliases.clone())
    }

    /// Add to `ids` every binding one of them is one variable with.
    pub(crate) fn add_joined(&self, ids: &mut IntSet<BindId>) {
        let held = self.0.lock();
        if held.joined.is_empty() || ids.is_empty() {
            return;
        }
        let mut all: SmallVec<[BindId; 8]> = ids.iter().copied().collect();
        held.close_over_joins(&mut all);
        ids.extend(all);
    }

    /// Forget `id`, a deleted binding: nothing can write it again.
    pub(crate) fn forget(&self, id: BindId) {
        let mut held = self.0.lock();
        held.calls.remove(&id);
        if held.kept.contains(&id) {
            return;
        }
        let Some(side) = held.joined.remove(&id) else { return };
        self.1.fetch_add(1, Ordering::Relaxed);
        held.touched.push(id);
        held.touched.extend_from_slice(side.with());
        for with in side.with() {
            match held.joined.get_mut(with) {
                Some(Side::Outer(inners)) => {
                    inners.retain(|i| *i != id);
                    if inners.is_empty() {
                        held.joined.remove(with);
                    }
                }
                Some(Side::Inner(_)) => {
                    held.joined.remove(with);
                }
                None => (),
            }
        }
    }

    fn release(&self, id: BindId, call: ExprId) {
        let mut held = self.0.lock();
        let held = &mut held.calls;
        let Some(calls) = held.get_mut(&id) else { return };
        if let Some(i) = calls.iter().position(|(c, _)| c.id == call) {
            calls[i].1 -= 1;
            if calls[i].1 == 0 {
                calls.swap_remove(i);
            }
        }
        if calls.is_empty() {
            held.remove(&id);
        }
    }

    #[cfg(test)]
    pub(crate) fn joined_len(&self) -> usize {
        self.0.lock().joined.len()
    }
}

/// Holds [`StaticCallees::set_aside`] left out, back when it drops.
pub(crate) struct AsideHolds {
    index: Arc<StaticCallees>,
    holds: Vec<(BindId, ExprId)>,
    vars: Vec<BindId>,
}

impl Drop for AsideHolds {
    fn drop(&mut self) {
        let mut held = self.index.0.lock();
        for key in self.holds.iter() {
            if let Some(n) = held.aside.get_mut(key) {
                *n -= 1;
                if *n == 0 {
                    held.aside.remove(key);
                }
            }
        }
        for id in self.vars.iter() {
            if let Some(n) = held.aside_vars.get_mut(id) {
                *n -= 1;
                if *n == 0 {
                    held.aside_vars.remove(id);
                }
            }
        }
    }
}

/// A node's hold on a binding its call bound statically: while it lives
/// a `<-` to the binding is refused ([`CompileCtx::mark_connect_target`]).
/// The holders are the call that bound it (a call site, an alias `let`)
/// and the kernel that replaced them; each carries its holds through an
/// image.
#[derive(Debug)]
pub(crate) struct StaticHold {
    index: Arc<StaticCallees>,
    pub(crate) id: BindId,
    pub(crate) call: Arc<expr::Expr>,
}

impl Holds {
    fn part(&mut self, inner: BindId, outer: BindId) {
        self.kept.remove(&inner);
        self.unjoin(inner, outer);
        if !self.joined.contains_key(&outer) {
            self.kept.remove(&outer);
        }
    }

    fn unjoin(&mut self, inner: BindId, outer: BindId) -> bool {
        let mut changed = false;
        if matches!(self.joined.get(&inner), Some(Side::Inner(o)) if *o == outer) {
            self.joined.remove(&inner);
            changed = true;
        }
        if let Some(Side::Outer(inners)) = self.joined.get_mut(&outer) {
            let before = inners.len();
            inners.retain(|id| *id != inner);
            if inners.len() != before {
                changed = true;
            }
            if inners.is_empty() {
                self.joined.remove(&outer);
            }
        }
        if changed {
            self.touched.extend([inner, outer]);
        }
        changed
    }

    /// Extend `ids` with every binding one of them is one variable with.
    fn close_over_joins<A: smallvec::Array<Item = BindId>>(&self, ids: &mut SmallVec<A>) {
        let mut i = 0;
        while let Some(id) = ids.get(i).copied() {
            for with in self.joined.get(&id).map(Side::with).unwrap_or_default() {
                if !ids.contains(with) && !self.aside_vars.contains_key(with) {
                    ids.push(*with)
                }
            }
            i += 1;
        }
    }
}

impl Drop for StaticHold {
    fn drop(&mut self) {
        self.index.release(self.id, self.call.id)
    }
}

struct SavedGuard(Arc<Control>);

impl SavedGuard {
    fn enter(control: &Arc<Control>) -> Self {
        control.enter_saved();
        Self(control.clone())
    }
}

impl Drop for SavedGuard {
    fn drop(&mut self) {
        self.0.leave_saved();
    }
}

/// The registries a compile or a registration read writes, as they were
/// before it, so a failure, or a check that runs nothing, puts them back.
pub struct Saved {
    env: Env,
    lambda_defs: TrackedMap<LambdaId, Value>,
    bind_to_lambda: TrackedMap<BindId, Value>,
    builtin_bindings: TrackedMap<BindId, BuiltinBindInfo>,
    fn_forward_resolutions: TrackedMap<BindId, LambdaId>,
    connect_targets: TrackedSet<BindId>,
    batch_connect_targets: TrackedSet<BindId>,
    bind_reads: TrackedMap<BindId, analysis::BindReads>,
    unresolved_trait_calls: TrackedMap<LambdaId, UnresolvedTraitCalls>,
    tags: TrackedSet<ArcStr>,
    def_assertions: DefAssertions,
    static_callees_joined: AHashMap<BindId, Side>,
    _guard: SavedGuard,
}

impl Saved {
    /// Takes the mutable view: a branch's snapshot must be its own, the
    /// one [`Self::restore`] writes, never the parent's it reads through.
    pub fn take(ctx: &mut CompileCtx) -> Self {
        Self::take_with(ctx)
    }

    pub(crate) fn take_runtime(ctx: &mut CompileCtx) -> Self {
        Self::take_with(ctx)
    }

    fn take_with(ctx: &mut CompileCtx) -> Self {
        // every field is named, so a new one is decided here: program
        // state a failed compile rolls back, or scratch
        let CompileCtx {
            registry: _,
            control,
            tags,
            env,
            lambda_defs,
            bind_to_lambda,
            batch_connect_targets,
            connect_targets,
            static_callees,
            bind_reads,
            unresolved_trait_calls,
            written: _,
            block_typedefs: _,
            declared_returns: _,
            declared_vals: _,
            builtin_bindings,
            rec_defs: _,
            def_gate_params: _,
            instance_fn_params: _,
            fn_param_args: _,
            def_gate_depth: _,
            resolving_lambdas: _,
            defaults_in_check: _,
            fn_forward_resolutions,
            body: _,
            pending_imports: _,
            pending_names: _,
            def_assertions,
            attr_census: _,
            attr_dispatched: _,
            attr_absorbed: _,
            pending_refs: _,
            pending_joins: _,
            discarded: _,
            boundary: _,
            profile: _,
            partial_env: _,
            fusion: _,
        } = ctx;
        Saved {
            env: env.clone(),
            lambda_defs: lambda_defs.clone(),
            bind_to_lambda: bind_to_lambda.clone(),
            builtin_bindings: builtin_bindings.clone(),
            fn_forward_resolutions: fn_forward_resolutions.clone(),
            connect_targets: connect_targets.clone(),
            batch_connect_targets: batch_connect_targets.clone(),
            bind_reads: bind_reads.lock().clone(),
            unresolved_trait_calls: unresolved_trait_calls.lock().clone(),
            tags: tags.clone(),
            def_assertions: def_assertions.lock().clone(),
            static_callees_joined: static_callees.snapshot_joined(),
            _guard: SavedGuard::enter(control),
        }
    }

    /// Tear down nodes compiled since [`Self::take`] and restore the saved
    /// compiler state. Live core-trait hook sites are kept intact across
    /// `teardown`: nodes that never ran built none, and dropping a live site
    /// before [`Self::restore`] would resurrect its `env.by_id` bindings.
    pub(crate) fn rollback<'a>(
        self,
        ctx: &mut ExecCtx<'a>,
        teardown: impl FnOnce(&mut ExecCtx<'a>),
    ) {
        let _guard = node::coretraits::enter_rollback(ctx.core_hook_sites);
        teardown(ctx);
        drop(_guard);
        self.restore(ctx);
    }

    pub fn restore(self, ctx: &mut CompileCtx) {
        let Saved {
            env,
            lambda_defs,
            bind_to_lambda,
            builtin_bindings,
            fn_forward_resolutions,
            connect_targets,
            batch_connect_targets,
            bind_reads,
            unresolved_trait_calls,
            tags,
            def_assertions,
            static_callees_joined,
            _guard: _,
        } = self;
        ctx.env = env;
        ctx.lambda_defs = lambda_defs;
        ctx.bind_to_lambda = bind_to_lambda;
        ctx.builtin_bindings = builtin_bindings;
        ctx.fn_forward_resolutions = fn_forward_resolutions;
        ctx.connect_targets = connect_targets;
        ctx.batch_connect_targets = batch_connect_targets;
        *ctx.bind_reads.lock() = bind_reads;
        *ctx.unresolved_trait_calls.lock() = unresolved_trait_calls;
        ctx.tags = tags;
        *ctx.def_assertions.lock() = def_assertions;
        ctx.static_callees.restore_joined(static_callees_joined);
    }
}
