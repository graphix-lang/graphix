use crate::{
    BindId, BuiltinBindInfo, CompileCtx, Control, DefAssertions, LambdaId,
    UnresolvedTraitCalls, analysis, branch,
    env::Env,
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

/// Interface variable pairs joined across `val` declarations and their
/// implementing `let` bindings, with a generation counter for runtime
/// `VarAliases` sync. One index serves a context and every compile task
/// it forks.
#[derive(Debug, Default)]
pub(crate) struct StaticCallees(Mutex<Holds>, AtomicU64);

#[derive(Debug, Default)]
struct Holds {
    joined: AHashMap<BindId, Side>,
    /// Every binding whose entry in `joined` changed since `aliases` was
    /// read.
    touched: Vec<BindId>,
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
    // CR claude for claude: [perf/medium] Every run-time bind
    // (`CallSite::bind`, `prebind_value`, the core-trait bind, through
    // `Saved::take_runtime`) copies the whole interface-pair table under its
    // lock, where `Saved` held only persistent clones before d530015fd.
    // `restore_joined` then puts the copy back over a table every forked
    // context shares, so a `join` or `forget` another thread made between
    // the take and the restore would be undone (reasoned, not reproduced).
    // Journal the pairs this compile joined and roll those back.
    // `Saved::take` and `take_runtime` are also one function now.
    // (rev1221-10)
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

    /// Leave `vars`, a replaced body's bindings, out of the variables they
    /// are one with until the guard drops: the body goes when its
    /// replacement compiles.
    pub(crate) fn set_aside(index: &Arc<Self>, vars: Vec<BindId>) -> AsideHolds {
        let mut held = index.0.lock();
        for id in vars.iter() {
            *held.aside_vars.entry(*id).or_default() += 1;
        }
        AsideHolds { index: index.clone(), vars }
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

    #[cfg(test)]
    pub(crate) fn joined_len(&self) -> usize {
        self.0.lock().joined.len()
    }
}

/// Bindings [`StaticCallees::set_aside`] left out, back when it drops.
pub(crate) struct AsideHolds {
    index: Arc<StaticCallees>,
    vars: Vec<BindId>,
}

impl Drop for AsideHolds {
    fn drop(&mut self) {
        let mut held = self.index.0.lock();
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
    mut_binds: TrackedSet<BindId>,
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
            mut_binds,
            static_callees,
            bind_reads,
            unresolved_trait_calls,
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
            mut_binds: mut_binds.clone(),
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
        ctx: &mut crate::ExecCtx<'a>,
        teardown: impl FnOnce(&mut crate::ExecCtx<'a>),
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
            mut_binds,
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
        ctx.mut_binds = mut_binds;
        *ctx.bind_reads.lock() = bind_reads;
        *ctx.unresolved_trait_calls.lock() = unresolved_trait_calls;
        ctx.tags = tags;
        *ctx.def_assertions.lock() = def_assertions;
        ctx.static_callees.restore_joined(static_callees_joined);
    }
}
