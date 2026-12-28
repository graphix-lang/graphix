use crate::{
    AbstractTypeRegistry, Apply, Attribute, AttributeCheckFn, AttributeTargetFn, BindId,
    BitFlags, BuiltIn, BuiltInCheckFn, BuiltInDecodeFn, BuiltInInitFn, BuiltInPerformFn,
    BuiltinBindInfo, CFlag, Control, Effect, Event, LambdaId, LambdaInstanceId, LibState,
    Native, Node, NodeView, Notify, ParMode, Pending, PendingImport, PruneMode, Refs,
    StaticCallees, TagValue, View, WriteTarget, abstract_value, analysis, arg, branch,
    effects::LambdaFacts,
    env::{Env, ImplDef, Lexical, TraitDef, TraitMethodRef},
    expr::{Expr, ExprId, ModPath},
    fusion, image,
    node::{
        self,
        lambda::{DefOrigin, LambdaDef},
        place::RefPath,
    },
    profile, prune, reference, rt,
    stack::ensure_sufficient,
    tracked::{TrackedMap, TrackedSet},
    typ::{AbstractId, Bound, FnType, Type, TypeDefId},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use netidx_core::path::Path;
use netidx_value::{
    Abstract, ValArray, Value, abstract_type::AbstractWrapper, trace::Edge,
};
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use serde::{Deserialize, Serialize};
use smallvec::SmallVec;
use std::{
    collections::hash_map::Entry,
    mem,
    sync::{
        LazyLock,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::Arc;

/// A definition assertion (`#[tail_recursive]` / `#[sync]` /
/// `#[async]` / `#[pure]`), verified at the tail of `analysis::analyze` once the
/// definition is reached; until then it stays pending.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum DefAssertionKind {
    Sync,
    Async,
    TailRecursive,
    Pure,
    /// A `#[tail_recursive]` whose definition passed its check: each
    /// instance built after it still owes its loop.
    TailLoop,
}

impl DefAssertionKind {
    const ALL: [Self; 4] = [Self::Sync, Self::Async, Self::TailRecursive, Self::Pure];

    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Sync => "sync",
            Self::Async => "async",
            Self::TailRecursive | Self::TailLoop => "tail_recursive",
            Self::Pure => "pure",
        }
    }

    pub(crate) fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|k| k.name() == name)
    }
}

#[derive(Debug, Clone, netidx_derive::Pack)]
#[pack(unwrapped)]
pub(crate) struct DefAssertion {
    pub(crate) id: LambdaId,
    pub(crate) kind: DefAssertionKind,
    /// The decorated statement, for error positions.
    pub(crate) spec: Expr,
    /// The compile's flags, for a warning the check makes.
    pub(crate) flags: BitFlags<CFlag>,
    /// It gave the diagnostic it gives once: a `#[pure]` that holds only
    /// diagnostic output warned of it, a `TailLoop` reported an instance a
    /// run-time bind built without its loop.
    pub(crate) said: bool,
}

impl graphix_types::tracked::SameValue for DefAssertion {
    fn same_value(&self, other: &Self) -> bool {
        self.id == other.id
            && self.kind == other.kind
            && self.said == other.said
            && self.flags == other.flags
            && self.spec == other.spec
    }
}

/// What a definition's body does at a type its check may have left open.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub(crate) enum OpenUse {
    /// A call of a trait's method, which the receiver's type picks.
    Method(TraitMethodRef),
    /// An equality, which reads what the references it meets name.
    Compared,
    /// What evaluating a default does, at any type.
    Does(LambdaFacts),
    /// A binding a default reads and the body does not.
    Reads(BindId),
    /// A call that leaves a parameter of an enclosing definition, by
    /// position, to its default.
    Omits(LambdaId, u32),
    /// A call, at its type, of a function of a module checked beside this one.
    Calls(BindId),
    /// Such a function handed on to be called.
    Hands(BindId),
}

/// An [`OpenUse`] of a definition and its type. One of a labeled default,
/// by its parameter's position, counts where a call leaves the label out.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct OpenUseAt {
    pub(crate) does: OpenUse,
    pub(crate) typ: Type,
    pub(crate) default: Option<u32>,
}

impl OpenUseAt {
    /// A cell the check has not decided is only itself.
    fn same(&self, other: &Self) -> bool {
        self.does == other.does
            && self.default == other.default
            && crate::typ::strictly_identical(&self.typ, &other.typ)
    }
}

/// Each [`OpenUse`] of a definition, judged where the definition is used.
#[derive(Debug, Clone, Default, netidx_derive::Pack)]
pub(crate) struct OpenUses {
    pub(crate) uses: SmallVec<[OpenUseAt; 2]>,
    /// The definition's own facts, where [`LambdaDef::facts`] holds a function
    /// of a module checked beside it async.
    pub(crate) facts: Option<LambdaFacts>,
}

impl graphix_types::tracked::SameValue for OpenUses {
    fn same_value(&self, other: &Self) -> bool {
        self.facts == other.facts
            && self.uses.len() == other.uses.len()
            && self.uses.iter().zip(other.uses.iter()).all(|(a, b)| a.same(b))
    }
}

impl OpenUses {
    pub(crate) fn add(&mut self, does: OpenUse, typ: Type, default: Option<u32>) {
        let u = OpenUseAt { does, typ, default };
        if !self.uses.iter().any(|o| o.same(&u)) {
            self.uses.push(u)
        }
    }

    pub(crate) fn union(&self, other: &Self) -> Self {
        let mut out = self.clone();
        for u in other.uses.iter() {
            out.add(u.does, u.typ.clone(), u.default)
        }
        out
    }

    /// With each type `f` changes, or `None` where it changes none.
    pub(crate) fn map_types(
        &self,
        mut f: impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Self> {
        let mut changed = false;
        let uses = self.uses.iter().map(|u| match f(&u.typ) {
            Some(typ) => {
                changed = true;
                OpenUseAt { typ, ..*u }
            }
            None => u.clone(),
        });
        let uses = Self { uses: uses.collect(), facts: self.facts };
        changed.then_some(uses)
    }
}

netidx_core::atomic_id!(DefAssertionId);

#[derive(Clone, Debug, Default)]
pub(crate) struct DefAssertions(TrackedMap<DefAssertionId, DefAssertion>);

impl DefAssertions {
    pub(crate) fn push(&mut self, a: DefAssertion) {
        self.0.insert(DefAssertionId::new(), a);
    }

    pub(crate) fn retain(&mut self, mut keep: impl FnMut(&DefAssertion) -> bool) {
        self.0.retain(|_, a| keep(a));
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &DefAssertion> {
        self.0.iter().map(|(_, a)| a)
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub(crate) fn extend(&mut self, iter: impl IntoIterator<Item = DefAssertion>) {
        for a in iter {
            self.push(a);
        }
    }

    pub(crate) fn find_key(
        &self,
        mut pred: impl FnMut(&DefAssertion) -> bool,
    ) -> Option<DefAssertionId> {
        self.0.iter().find(|(_, a)| pred(a)).map(|(k, _)| *k)
    }

    pub(crate) fn keys_sorted(&self) -> LPooled<Vec<DefAssertionId>> {
        let mut ks: LPooled<Vec<DefAssertionId>> =
            self.0.iter().map(|(k, _)| *k).collect();
        ks.sort_unstable();
        ks
    }

    pub(crate) fn to_vec_sorted(&self) -> Vec<DefAssertion> {
        let mut pairs: LPooled<Vec<(DefAssertionId, DefAssertion)>> =
            self.0.iter().map(|(k, a)| (*k, a.clone())).collect();
        pairs.sort_by_key(|(k, _)| *k);
        pairs.drain(..).map(|(_, a)| a).collect()
    }

    pub(crate) fn get(&self, id: &DefAssertionId) -> Option<&DefAssertion> {
        self.0.get(id)
    }

    pub(crate) fn get_mut(&mut self, id: &DefAssertionId) -> Option<&mut DefAssertion> {
        self.0.get_mut(id)
    }

    pub(crate) fn remove(&mut self, id: &DefAssertionId) -> Option<DefAssertion> {
        self.0.remove(id)
    }

    pub(crate) fn fork(&self) -> Self {
        Self(self.0.fork())
    }

    pub(crate) fn join(&mut self, fork: Self) {
        self.0.join_with(fork.0, |mine, theirs| match (mine, theirs) {
            (Some(a), Some(b)) => Some(DefAssertion {
                kind: if a.kind == DefAssertionKind::TailLoop
                    || b.kind == DefAssertionKind::TailLoop
                {
                    DefAssertionKind::TailLoop
                } else {
                    a.kind
                },
                said: a.said || b.said,
                ..a.clone()
            }),
            _ => None,
        });
    }
}

/// A call site's instantiation identity: per argument, sorted by its
/// key, the source lambda ([`node::lambda::LambdaDef::source`]) it
/// statically resolves to, or `None`. Two sites reaching one def with the same identity are
/// one instantiation (a self-call); different identities are distinct
/// even while the def is resolving. Source identity, not `LambdaId`,
/// because a literal in an instance body is re-minted per compile.
pub(crate) type FnArgIdentity =
    SmallVec<[(node::callsite::ArgKey, Option<(ExprId, u64)>); 4]>;

#[derive(Clone)]
pub(crate) struct ResolvingLambda {
    pub instance: LambdaInstanceId,
    pub ftype: FnType,
    pub identity: FnArgIdentity,
}

/// The active instantiations of every def, innermost first: a site
/// inside `h(k)` may reach a still-resolving `h(g)`. Persistent, so a
/// compile task's fork shares its parent's in O(1).
#[derive(Clone, Default)]
pub(crate) struct Resolving(Option<Arc<ResolvingFrame>>);

#[derive(Clone)]
struct ResolvingFrame {
    def: LambdaId,
    source: ExprId,
    r: ResolvingLambda,
    fanout: usize,
    /// No frame under this one is an instantiation of `source`.
    first: bool,
    next: Resolving,
}

impl Resolving {
    fn iter(&self) -> impl Iterator<Item = &ResolvingFrame> {
        std::iter::successors(self.0.as_deref(), |f| f.next.0.as_deref())
    }

    fn push(&mut self, def: LambdaId, source: ExprId, r: ResolvingLambda) {
        let first = !self.iter().any(|f| f.source == source);
        let next = mem::take(self);
        self.0 =
            Some(Arc::new(ResolvingFrame { def, source, r, fanout: 1, first, next }));
    }

    /// Replace the innermost frame of `def` for `instance`, and what is under
    /// it, by what `with` makes of it.
    fn splice(
        &mut self,
        def: LambdaId,
        instance: LambdaInstanceId,
        with: impl FnOnce(&ResolvingFrame) -> Resolving,
    ) {
        let mut above: SmallVec<[ResolvingFrame; 4]> = SmallVec::new();
        for f in self.clone().iter() {
            if f.def == def && f.r.instance == instance {
                let under = with(f);
                *self = above.drain(..).rfold(under, |next, f| {
                    Resolving(Some(Arc::new(ResolvingFrame { next, ..f })))
                });
                return;
            }
            above.push(f.clone());
        }
    }

    /// Update the cached `ftype` and call-site `fanout` of the innermost frame
    /// of `def` for `instance`.
    fn update_ftype(
        &mut self,
        def: LambdaId,
        instance: LambdaInstanceId,
        ftype: FnType,
        fanout: usize,
    ) {
        self.splice(def, instance, |f| {
            let mut f = f.clone();
            f.r.ftype = ftype;
            f.fanout = fanout.max(1);
            Resolving(Some(Arc::new(f)))
        })
    }

    fn remove(&mut self, def: LambdaId, instance: LambdaInstanceId) {
        self.splice(def, instance, |f| f.next.clone())
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_none()
    }
}

// CR claude for claude: [perf/medium] Opening a level of a recursion again builds levels
// it does not have. A shrink deletes the depths below it, and the run-time bind that
// brings one back resolves statically down to this cap, sixteen levels for the one or two
// the data needs, wherever each level hands down a new closure. A tree view of seven
// nodes takes 0.7 G instructions each time its root opens, in both engines and at every
// opening; 02006be5a, which kept the depths, takes almost nothing. With a cap of 2 the
// same program with twenty toggles takes 2.0 G and not 14.5 G. A run-time bind of a
// recursion's own edge could resolve one level and leave the next to its own bind, as the
// levels past the cap are left; (rev1228-30) is the same cap where each level branches.
// probe: design/review-2026-12-26/repro/fix27-d-01-reopen-cost.gx (fix27-d-01)
/// Maximum number of nested static instantiations of the same `def`
/// at distinct identities or parameter types before falling back to a lazy dynamic edge.
const MAX_REENTRY_DEPTH: usize = 16;
// XCR claude for claude: [perf/high] 8 is too small for a nest somebody writes by hand.
// One helper used at four levels with eight written calls under `#[native]` is refused,
// "hit the static re-entry cap and was left dynamic", and one that computes ten sums
// for each pair of columns takes 3.1 s where 02006be5a and b30e3195f take 0.2 s. Of 380
// random nests, 16 that 02006be5a fuses are refused and 35 it refuses now fuse. My
// trial for (rev1227-35) suggested this number, and did not try such a program. A nest
// of distinct written calls cannot outgrow its text, so count only the re-entries that
// come through the same written call. probe:
// design/review-2026-12-26/repro/rev1228-31-finite-nest-refused.gx,
// rev1228-31-finite-nest-cost.gx (rev1228-31)
// 2026-12-27 claude: A collection call the cap stops in a written nest is resolved
// again at fusion with a new count (Capped::Nest, resolve_deferred_collection), so a
// nest of direct array::fold calls fuses at any depth; what is refused is a call of a
// helper. A capped helper call inside such a nest gets the new count too, so counting
// only re-entries through one written call must keep
// reentry_cap_does_not_stop_a_written_collection_nest_native and
// rec_collection_closure_arg_regrows. ~/ptmp/fix27/scratch/d/rnd.py makes random finite
// nests and compares what #[native] accepts with the older builds: in 310 of them this
// tree and 1c39084dd accept the same ones.
// 2026-12-28 claude: The cap counts a written nest no longer: each of its levels enters
// a function that is not yet on the resolving stack, so only the frames after the last
// such entry (ResolvingFrame::first) count, all of them where the call leads back into
// a recursion (CallSite::recurs). Counting re-entries through one written call was not
// enough: a helper's own call of another helper is written once and comes round at
// every level of a nest, and the arms of a recursion are different written calls. A
// call whose parameters are a smaller type than the last instance's (a trait method
// over a nested tuple, which 02006be5a fused too) is not capped. 8 stays.
// finite-nest-cost: 34.6 G instructions to 1.6 G (02006be5a 1.55 G). Fail without the
// fix:
// lang::functions::reentry_cap_does_not_stop_{a_written_helper_nest,a_nest_through_a_wrapper,a_nest_twenty_deep,a_walk_of_a_nested_type}_native.
// Without the recurs half reentry_cap_stops_a_recursion_with_a_callback_per_arm does
// not end; without the other half
// runtime_api::reentry_budget_allows_non_recursive_siblings_and_reports_cap takes a
// minute.
/// Maximum product of call-site fanouts along the active chain from the
/// second-outermost frame of a source lambda down to the current site.
const MAX_REENTRY_BUDGET: usize = 8;

/// Outcome of looking up `(def, identity, site_ftype)` on the active
/// instantiation stack.
pub(crate) enum ResolvingMatch {
    None,
    Same(ResolvingLambda),
    DepthCap,
}

pub(crate) fn same_param_types(a: &FnType, b: &FnType) -> bool {
    a.args.len() == b.args.len()
        && a.args
            .iter()
            .zip(b.args.iter())
            .all(|(x, y)| x.typ.resolve_tvars() == y.typ.resolve_tvars())
        && match (&a.vargs, &b.vargs) {
            (Some(x), Some(y)) => x.resolve_tvars() == y.resolve_tvars(),
            (None, None) => true,
            _ => false,
        }
        && a.rtype.resolve_tvars() == b.rtype.resolve_tvars()
        && a.throws.resolve_tvars() == b.throws.resolve_tvars()
}

/// How much type the parameters of `f` hold, unbounded where one is undecided.
fn param_size(f: &FnType) -> usize {
    fn size(t: &Type) -> usize {
        let mut n = if let Type::TVar(_) = t { usize::MAX } else { 1 };
        ensure_sufficient(|| {
            t.for_each_child(&mut |c| n = n.saturating_add(size(c)));
        });
        n
    }
    let sizes = f.args.iter().map(|a| size(&a.typ.resolve_tvars()));
    sizes.fold(0, usize::saturating_add)
}

impl CompileCtx {
    pub(crate) fn instance_node_type(&mut self, id: ExprId) -> Option<Type> {
        self.body.as_mut()?.types.as_mut()?.typ(id)
    }

    /// The active instantiation of `def` with this identity and parameter types,
    /// or `DepthCap` once nested instantiations of `source` reach
    /// [`MAX_REENTRY_DEPTH`] or [`MAX_REENTRY_BUDGET`]. Each level of a written
    /// nest enters a function of its own, so unless the call `recurs` only the
    /// frames past the last such entry count. Parameters that shrink end alone.
    pub(crate) fn resolving(
        &self,
        def: LambdaId,
        source: ExprId,
        identity: &FnArgIdentity,
        site_ftype: Option<&FnType>,
        recurs: impl FnOnce() -> bool,
    ) -> ResolvingMatch {
        let stack = self.resolving_lambdas.lock().clone();
        let mut depth = 0usize;
        let mut prod = 1usize;
        let mut outermost_prod = 1usize;
        let mut innermost = None;
        let mut over_since_first = None;
        let mut over = false;
        for f in stack.iter() {
            if f.def == def
                && f.r.identity == *identity
                && site_ftype.is_none_or(|ft| same_param_types(ft, &f.r.ftype))
            {
                return ResolvingMatch::Same(f.r.clone());
            }
            prod = prod.saturating_mul(f.fanout);
            if f.source == source {
                innermost.get_or_insert(&f.r.ftype);
                depth += 1;
                let second_outermost_prod = mem::replace(&mut outermost_prod, prod);
                over = depth >= MAX_REENTRY_DEPTH
                    || (depth >= 2 && second_outermost_prod >= MAX_REENTRY_BUDGET);
            }
            if f.first {
                over_since_first.get_or_insert(over);
            }
        }
        let shrinks = || {
            site_ftype.zip(innermost).is_some_and(|(s, f)| param_size(s) < param_size(f))
        };
        if over && !shrinks() && (over_since_first == Some(true) || recurs()) {
            ResolvingMatch::DepthCap
        } else {
            ResolvingMatch::None
        }
    }

    /// Enter the check of `id`'s default for `label`; false when it is
    /// already in progress.
    pub(crate) fn enter_default(&mut self, id: LambdaId, label: &ArcStr) -> bool {
        if self.defaults_in_check.iter().any(|(i, l)| *i == id && l == label) {
            return false;
        }
        self.defaults_in_check.push((id, label.clone()));
        true
    }

    /// Whether the check of `id`'s default for `label` is in progress.
    pub(crate) fn default_in_check(&self, id: LambdaId, label: &ArcStr) -> bool {
        self.defaults_in_check.iter().any(|(i, l)| *i == id && l == label)
    }

    /// Leave the check [`Self::enter_default`] entered.
    pub(crate) fn leave_default(&mut self, id: LambdaId, label: &ArcStr) {
        if let Some(i) =
            self.defaults_in_check.iter().rposition(|(i, l)| *i == id && l == label)
        {
            self.defaults_in_check.remove(i);
        }
    }

    pub(crate) fn push_resolving(
        &self,
        def: LambdaId,
        source: ExprId,
        r: ResolvingLambda,
    ) {
        self.resolving_lambdas.lock().push(def, source, r)
    }

    /// Update the cached `ftype` and call-site `fanout` of an active resolving
    /// frame after zonking.
    pub(crate) fn update_resolving_ftype(
        &self,
        def: LambdaId,
        instance: LambdaInstanceId,
        ftype: FnType,
        fanout: usize,
    ) {
        self.resolving_lambdas.lock().update_ftype(def, instance, ftype, fanout)
    }

    /// Retire the innermost entry `push_resolving` made for `instance`.
    pub(crate) fn pop_resolving(&self, def: LambdaId, instance: LambdaInstanceId) {
        self.resolving_lambdas.lock().remove(def, instance)
    }

    /// Whether an instantiation written at `source` is currently resolving.
    pub(crate) fn is_resolving_source(&self, source: ExprId) -> bool {
        self.resolving_lambdas.lock().iter().any(|f| f.source == source)
    }

    /// The definition of each instantiation currently resolving.
    pub(crate) fn resolving_defs(&self) -> SmallVec<[&node::lambda::LambdaDef; 16]> {
        let stack = self.resolving_lambdas.lock().clone();
        stack
            .iter()
            .filter_map(|f| self.lambda_defs.get(&f.def)?.downcast_ref())
            .collect()
    }

    /// Visit what each implementation binds the trait method `id` to.
    pub(crate) fn each_method(&self, id: BindId, mut f: impl FnMut(BindId)) {
        if let Some(tm) = self.env.trait_methods.get(&id)
            && let Some(of) = self.env.trait_def(tm.trait_id)
        {
            let name = of.methods[tm.index].name.as_str();
            for im in self.env.impls_of(tm.trait_id).iter().flat_map(|l| l.iter()) {
                if let Some(id) = im.methods.get(name) {
                    f(*id)
                }
            }
        }
    }

    /// The definition `id` is bound to, where one is known.
    pub(crate) fn lambda_of(&self, id: BindId) -> Option<&node::lambda::LambdaDef> {
        self.bind_to_lambda.get(&id)?.downcast_ref()
    }

    /// Whether any instantiation of `def` is currently resolving.
    pub(crate) fn is_resolving_def(&self, def: LambdaId) -> bool {
        self.resolving_lambdas.lock().iter().any(|f| f.def == def)
    }
}

/// A registered builtin: how its application is built, how an image
/// restores it, and its classification.
pub(crate) struct BuiltinEntry {
    pub(crate) init: BuiltInInitFn,
    pub(crate) decode: BuiltInDecodeFn,
    pub(crate) perform: BuiltInPerformFn,
    pub(crate) check: BuiltInCheckFn,
    pub(crate) effect: Effect,
    pub(crate) ordered: bool,
    pub(crate) order_arg: Option<usize>,
    pub(crate) eq_arg: Option<usize>,
    pub(crate) built: Option<arg::Built>,
    pub(crate) arity: Option<arg::Arity>,
}

macro_rules! env_restore_methods {
    () => {
        /// Run `f` with the lexical environment restored to `env`, then put
        /// the current one back. Bindings `f` creates are retained.
        pub fn with_restored<T, F: FnOnce(&mut Self) -> T>(
            &mut self,
            mut env: Lexical,
            f: F,
        ) -> T {
            self.with_restored_mut(&mut env, f)
        }

        /// [`Self::with_restored`] leaving the lexical environment `f`
        /// built in `env`, so two envs keep continuity across invocations.
        pub fn with_restored_mut<T, F: FnOnce(&mut Self) -> T>(
            &mut self,
            env: &mut Lexical,
            f: F,
        ) -> T {
            self.env.swap_lexical(env);
            let r = f(self);
            self.env.swap_lexical(env);
            r
        }

        /// The reader a node at `top_id` inside the current boundary is.
        pub fn reader(&self, top_id: ExprId) -> prune::Reader {
            prune::Reader {
                root: top_id,
                boundary: self.boundary.clone(),
                late: false,
                read: None,
            }
        }

        /// [`Self::reader`] for a node that reads [`Event::late`].
        pub fn late_reader(&self, top_id: ExprId) -> prune::Reader {
            self.stamped_reader(top_id, None)
        }

        /// [`Self::late_reader`] keeping the read stamp `read`.
        pub(crate) fn stamped_reader(
            &self,
            top_id: ExprId,
            read: Option<&prune::ReadStamp>,
        ) -> prune::Reader {
            prune::Reader {
                root: top_id,
                boundary: self.boundary.clone(),
                late: true,
                read: read.cloned(),
            }
        }

        /// Run `f` inside `boundary`.
        pub fn in_boundary<T>(
            &mut self,
            boundary: Option<&prune::BoundaryRef>,
            f: impl FnOnce(&mut Self) -> T,
        ) -> T {
            let outer = mem::replace(&mut self.boundary, boundary.cloned());
            let r = f(self);
            self.boundary = outer;
            r
        }
    };
}

struct FingerprintCache {
    entries: IntMap<LambdaId, u64>,
    cap: usize,
}

impl Default for FingerprintCache {
    fn default() -> Self {
        Self { entries: IntMap::default(), cap: 4096 }
    }
}

/// What registration fills and compiling only reads, shared by every
/// compile task.
pub(crate) struct Registry {
    pub(crate) lambdawrap: AbstractWrapper<LambdaDef>,
    pub(crate) builtins: AHashMap<&'static str, BuiltinEntry>,
    pub(crate) attributes: AHashMap<&'static str, (AttributeCheckFn, AttributeTargetFn)>,
    fingerprints: Mutex<FingerprintCache>,
}

impl Registry {
    pub(crate) fn get_fingerprint(&self, id: LambdaId) -> Option<u64> {
        self.fingerprints.lock().entries.get(&id).copied()
    }

    pub(crate) fn insert_fingerprint(
        &self,
        id: LambdaId,
        fp: u64,
        live: &TrackedMap<LambdaId, Value>,
    ) {
        let mut cache = self.fingerprints.lock();
        if cache.entries.len() >= cache.cap {
            cache.entries.retain(|lid, _| live.contains_key(lid));
            cache.cap = (2 * cache.entries.len()).max(4096);
        }
        cache.entries.insert(id, fp);
    }

    pub(crate) fn forget_fingerprint(&self, id: LambdaId) {
        self.fingerprints.lock().entries.remove(&id);
    }

    pub(crate) fn clear_fingerprints(&self) {
        self.fingerprints.lock().entries.clear();
    }
}

/// Everything compiling and typechecking read and write: the builtin
/// and attribute registry, the program's state, and the scratch of the
/// compile in progress. The runtime half is [`ExecCtx`].
pub struct CompileCtx {
    pub(crate) registry: Arc<Registry>,
    /// Stop control, shared with the runtime handle, and the
    /// runtime's evaluation pool, which its compile tasks fork onto too.
    /// See [`Control`].
    pub control: Arc<Control>,
    pub(crate) tags: TrackedSet<ArcStr>,
    /// The language environment: typedefs, binds, lambdas.
    pub env: Env,
    /// LambdaDefs by LambdaId.
    pub lambda_defs: TrackedMap<LambdaId, Value>,
    /// `BindId → LambdaDef Value` for every immutable lambda binding, filled
    /// in `typecheck0` so `typecheck1`'s static resolution sees it complete.
    /// Persistent across batches (`Bind::delete` removes its ids).
    pub bind_to_lambda: TrackedMap<BindId, Value>,
    /// Interface variable pairs joined across `val` declarations and their
    /// implementing `let` bindings. `Bind::delete` forgets its ids.
    pub(crate) static_callees: Arc<StaticCallees>,
    /// Interface pairs joined into `static_callees` while a [`Saved`] window
    /// is open, unjoined on [`Saved::restore`] without touching concurrent
    /// threads' joins.
    pub(crate) joined_log: Vec<(BindId, BindId)>,
    /// Direct reads of immutable `let` initializers (static callees included),
    /// recorded by analysis so `seq`/`seqq` planning closes reads transitively
    /// across compile batches and dynamic closures. `delete_binding` removes
    /// deleted ids.
    pub(crate) bind_reads: Mutex<TrackedMap<BindId, analysis::BindReads>>,
    /// What each definition does at types its check left open, judged where
    /// the definition is used, once its implementations stand.
    pub(crate) open_uses: Mutex<TrackedMap<LambdaId, OpenUses>>,
    /// Per block being compiled that declares types, innermost last: its
    /// scope and the names its type definitions declare
    /// ([`node::later_typedef`]).
    pub(crate) block_typedefs: Vec<(ModPath, SmallVec<[ArcStr; 4]>)>,
    /// Lambdas whose return annotation was filled from an interface `val`
    /// rather than written on the lambda itself, scoped to the current
    /// module/script check.
    pub(crate) declared_returns: AHashSet<ExprId>,
    /// Bind statements whose annotations came from an interface `val`,
    /// scoped to the current module/script check for `Told` context on refusal.
    pub(crate) declared_vals: AHashMap<ExprId, (ArcStr, Type)>,
    /// Builtin metadata for `let foo = |...| 'builtin_name` bindings, and
    /// a `let` naming one, by binding: a sig's `val` takes its impl's
    /// entry where the module proxies it ([`node::module`]).
    pub builtin_bindings: TrackedMap<BindId, BuiltinBindInfo>,
    /// `LambdaId`s whose def-time body typecheck is in progress, mapped to
    /// their rigid-skolemized signature: a self-call inside such a body knots
    /// to that rigid signature (monomorphic recursion), not a freshening.
    pub(crate) rec_defs: nohash::IntMap<LambdaId, crate::TypArc<FnType>>,
    /// The parameter BindIds of the defs being body-checked, with their
    /// definition source and position: a call through one unifies against
    /// the param's own declared cells, so `f(v)` types as the def's rigid 'b.
    pub(crate) def_gate_params: nohash::IntMap<BindId, (ExprId, u32)>,
    /// The formals of the instances whose bodies are being checked, by
    /// definition source and position: what an instance-defined literal's
    /// recorded parameter calls name (`DefTable`).
    pub(crate) instance_fn_params: AHashMap<(ExprId, u32), BindId>,
    /// The argument each of those formals was bound to at its call, by
    /// formal: where a collection callback's slots say they are.
    pub(crate) fn_param_args: nohash::IntMap<BindId, triomphe::Arc<Expr>>,
    /// Def-gate nesting depth; a nested gate's cells are still
    /// entangled with the enclosing inference.
    pub(crate) def_gate_depth: usize,
    pub(crate) resolving_lambdas: Mutex<Resolving>,
    /// The (definition, label) defaults being checked or elaborated,
    /// innermost last: a site its own omitted default's elaboration
    /// reaches stays dynamic.
    pub(crate) defaults_in_check: SmallVec<[(LambdaId, ArcStr); 4]>,
    /// Per-instance fn-formal BindId → the `LambdaId` forwarded to it:
    /// the persistent record the kernel cache fingerprint reads after
    /// the re-drive's `bind_to_lambda` entry is gone.
    pub fn_forward_resolutions: TrackedMap<BindId, LambdaId>,
    /// What the definition whose body is compiling shares
    /// (`LambdaDef::shared`): each expression it rewrites lowers once, so
    /// every compile of the body has its check's expression ids. A seq
    /// outside every definition compiles once and is lowered where it
    /// stands.
    pub(crate) body: Option<node::lambda::BodyCompile>,
    /// Imports whose terminal name did not exist when the `use`
    /// compiled (`use self::sub::x` may precede `mod sub;`); re-checked
    /// by `check_pending_imports`, from `compile_top` and a module's load.
    pub(crate) pending_imports: Vec<PendingImport>,
    /// What a check could not decide until it ends
    /// ([`check_pending_names`]).
    pub(crate) pending_names: Vec<Pending>,
    /// Pending definition assertions; see [`DefAssertion`].
    pub(crate) def_assertions: Mutex<DefAssertions>,
    /// Registry attributes recorded this `compile_stmt`; each must be
    /// dispatched or absorbed by the fusion walk, or the statement errors.
    pub(crate) attr_census: Mutex<Vec<Expr>>,
    pub(crate) attr_dispatched: Mutex<IntSet<ExprId>>,
    pub(crate) attr_absorbed: Mutex<IntSet<ExprId>>,
    /// References compiled but not yet registered with the runtime, by
    /// variable and top expression: compiling reaches no runtime, and
    /// [`ExecCtx::apply_deferred`] registers them.
    pub(crate) pending_refs: AHashMap<(BindId, prune::Reader), usize>,
    /// Interface `(inner, outer)` pairs decoded from an image, joined in
    /// [`ExecCtx::apply_deferred`] so a failed restore leaves [`StaticCallees`]
    /// untouched.
    pub(crate) pending_joins: Vec<(BindId, BindId)>,
    /// What compiling abandoned, for the runtime to delete, each with the
    /// boundary it was compiled in.
    pub(crate) discarded: Vec<(Discarded, Option<prune::BoundaryRef>)>,
    /// The boundary the compile is inside (`design/walk_pruning.md`).
    pub(crate) boundary: Option<prune::BoundaryRef>,
    /// This task's share of the compile's profile ([`profile::Task`]).
    pub(crate) profile: profile::Task,
    /// Environment snapshot taken just before unwinding a failed LSP check,
    /// paired with the partial IDE sink in [`rt::CheckFailure`].
    pub(crate) partial_env: Option<Env>,
    /// The fusion subsystem's state; see [`fusion::FusionCtx`].
    pub fusion: fusion::FusionCtx,
}

pub(crate) enum Discarded {
    Node(Node),
    Apply(Box<dyn Apply>),
    Stored(BindId),
    Reader(BindId, prune::Reader),
}

/// The compile context, the runtime and the cycle's event: what an
/// embedder owns. Nodes see it through an [`ExecCtx`].
pub struct ExecState {
    pub cx: CompileCtx,
    /// The tables of the image this session was restored from, for
    /// anything decoded later.
    pub(crate) image_decoder: std::sync::OnceLock<image::SharedDecoder>,
    /// Library state for builtins.
    pub libstate: LibState,
    /// The runtime.
    pub rt: rt::GXRt,
    /// The call sites through which `Value` comparison and printing
    /// reach core-trait implementations, built on first use.
    pub(crate) core_hook_sites: Mutex<node::coretraits::CoreHookSites>,
    /// The cycle's event.
    pub event: Event,
    /// Per-thread index of active lambda frames on the evaluation stack.
    call_index: CallIndex,
}

impl std::ops::Deref for ExecState {
    type Target = CompileCtx;

    fn deref(&self) -> &CompileCtx {
        &self.cx
    }
}

impl std::ops::DerefMut for ExecState {
    fn deref_mut(&mut self) -> &mut CompileCtx {
        &mut self.cx
    }
}

#[derive(Clone, Copy)]
struct FramePtr(*const ActiveCall);

unsafe impl Send for FramePtr {}
unsafe impl Sync for FramePtr {}

/// One active lambda invocation on the current call chain, linked on the Rust
/// stack while `CallSite::update_call` dispatches its callee and shared
/// read-only across forked branches.
struct ActiveCall {
    parent: Option<FramePtr>,
    prev_same: Option<FramePtr>,
    site: *const AtomicBool,
    lambda: LambdaId,
    dynamic: bool,
    /// Dynamic call edges strictly below root up to and including this frame.
    dyn_count: u32,
    args: *const node::callsite::ArgMap,
    fnode: *const Node,
}

/// Pointer to the head of the active lambda call chain on the current stack.
///
/// # Safety
/// Every node on the chain lives on an ancestor `CallSite::update_call` stack
/// frame that outlives any callee dispatch or forked branch carrying this
/// handle, and the only mutation reached through `site` is an atomic store on
/// `CallSite::runtime_recursive`.
#[derive(Clone, Copy, Default)]
pub(crate) struct CallChain(Option<FramePtr>);

static CALL_INDEX_POOL: LazyLock<Pool<IntMap<LambdaId, FramePtr>>> =
    LazyLock::new(|| Pool::new(64, 1024));

/// O(1) index of the most recent active [`ActiveCall`] per [`LambdaId`] for a
/// branch segment, chaining read-only to ancestor segments across forks.
pub(crate) struct CallIndex {
    parent: Option<*const CallIndex>,
    top: Option<GPooled<IntMap<LambdaId, FramePtr>>>,
}

unsafe impl Send for CallIndex {}
unsafe impl Sync for CallIndex {}

impl CallIndex {
    pub(crate) fn root() -> Self {
        Self { parent: None, top: None }
    }

    /// A branch-local index chaining read-only to `parent`.
    ///
    /// # Safety
    /// `parent` must outlive this `CallIndex` and must not be mutated while
    /// this branch is running.
    pub(crate) unsafe fn fork(parent: &CallIndex) -> Self {
        Self { parent: Some(parent as *const CallIndex), top: None }
    }

    fn is_empty(&self) -> bool {
        self.top.as_ref().is_none_or(|m| m.is_empty())
    }

    fn get(&self, lambda: LambdaId) -> Option<FramePtr> {
        let mut cur = Some(self);
        while let Some(idx) = cur {
            if let Some(map) = idx.top.as_ref()
                && let Some(&ptr) = map.get(&lambda)
            {
                return Some(ptr);
            }
            cur = idx.parent.map(|p| unsafe { &*p });
        }
        None
    }

    fn push(&mut self, lambda: LambdaId, ptr: FramePtr) -> Option<FramePtr> {
        self.top.get_or_insert_with(|| CALL_INDEX_POOL.take()).insert(lambda, ptr)
    }

    fn pop(&mut self, lambda: LambdaId, prev: Option<FramePtr>) {
        if let Some(map) = self.top.as_mut() {
            match prev {
                Some(old) => {
                    map.insert(lambda, old);
                }
                None => {
                    map.remove(&lambda);
                    if map.is_empty() && map.capacity() > 1024 {
                        self.top = None;
                    }
                }
            }
        }
    }
}

/// What a node's update, delete and sleep read and write: a view of an
/// [`ExecState`].

pub struct ExecCtx<'a> {
    pub cx: branch::CxView<'a>,
    pub(crate) image_decoder: &'a std::sync::OnceLock<image::SharedDecoder>,
    pub libstate: &'a LibState,
    pub rt: branch::RtView<'a>,
    pub(crate) core_hook_sites: &'a Mutex<node::coretraits::CoreHookSites>,
    pub event: &'a mut Event,
    /// How many forks this branch is below the cycle's root.
    pub(crate) fork_depth: u8,
    /// The runtime's parallel mode when the view was made.
    pub(crate) par: graphix_types::stack::ParMode,
    /// Whether forked branches record reads for the sibling read/write audit.
    pub(crate) par_audit: bool,
    /// What the code around the node being updated says about forking.
    pub(crate) fork: branch::ForkFlags,
    /// The boundary the walk is inside (`design/walk_pruning.md`); the
    /// compile view takes it whenever the walk compiles.
    pub(crate) boundary: Option<prune::BoundaryRef>,
    /// The runtime's prune mode when the view was made.
    pub(crate) prune: PruneMode,
    /// What the arm being caught up owes the inputs it learns as it runs
    /// (`node::wake::CatchUp`).
    pub(crate) catch_up: Option<triomphe::Arc<node::wake::CatchUp>>,
    /// Active lambda call chain on the current evaluation stack, for runtime
    /// recursion detection on dynamic call cycles.
    pub(crate) active_call: CallChain,
    /// O(1) lookup index for `active_call`.
    pub(crate) call_index: &'a mut CallIndex,
}

impl<'a> std::ops::Deref for ExecCtx<'a> {
    type Target = CompileCtx;

    #[inline]
    fn deref(&self) -> &CompileCtx {
        &self.cx
    }
}

impl<'a> std::ops::DerefMut for ExecCtx<'a> {
    #[inline]
    fn deref_mut(&mut self) -> &mut CompileCtx {
        let cx = &mut *self.cx;
        if cx.boundary != self.boundary {
            cx.boundary = self.boundary.clone();
        }
        cx
    }
}

impl CompileCtx {
    /// `spec` in an `Arc` a node holds: an instance's node takes the one
    /// its definition's check (or first post-restore compile) made of the
    /// same expression, so instances share their specs.
    pub(crate) fn shared_spec(&self, spec: Expr) -> Arc<Expr> {
        let Some(body) = &self.body else { return Arc::new(spec) };
        let mut share = body.share.lock();
        match share.specs.get(&spec.id) {
            Some(held) if **held == spec && held.dec == spec.dec => held.clone(),
            _ => {
                let spec = Arc::new(spec);
                if body.seed_specs {
                    share.specs.insert(spec.id, spec.clone());
                }
                spec
            }
        }
    }

    /// The lowerings the live definitions keep.
    pub fn lowerings_len(&self) -> usize {
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut n = 0;
        for (_, v) in self.lambda_defs.iter() {
            if let Some(d) = v.downcast_ref::<LambdaDef>() {
                node::lambda::BodyShared::visit(d.shared.get(), &mut seen, &mut |l| {
                    n += l.lowerings.len()
                })
            }
        }
        n
    }

    /// A context for a compile task: it shares the registry, starts from
    /// this program's state, recording what it writes, and inherits the
    /// resolution in progress; its scratch outputs start empty.
    pub(crate) fn fork(&self) -> Self {
        Self {
            registry: self.registry.clone(),
            control: self.control.clone(),
            tags: self.tags.fork(),
            env: self.env.fork(),
            lambda_defs: self.lambda_defs.fork(),
            bind_to_lambda: self.bind_to_lambda.fork(),
            static_callees: self.static_callees.clone(),
            joined_log: Vec::new(),
            bind_reads: Mutex::new(self.bind_reads.lock().fork()),
            open_uses: Mutex::new(self.open_uses.lock().fork()),
            block_typedefs: self.block_typedefs.clone(),
            declared_returns: AHashSet::new(),
            declared_vals: AHashMap::new(),
            builtin_bindings: self.builtin_bindings.fork(),
            rec_defs: self.rec_defs.clone(),
            def_gate_params: self.def_gate_params.clone(),
            instance_fn_params: self.instance_fn_params.clone(),
            fn_param_args: self.fn_param_args.clone(),
            def_gate_depth: self.def_gate_depth,
            resolving_lambdas: Mutex::new(self.resolving_lambdas.lock().clone()),
            defaults_in_check: self.defaults_in_check.clone(),
            fn_forward_resolutions: self.fn_forward_resolutions.fork(),
            body: self.body.clone(),
            pending_imports: Vec::new(),
            pending_names: Vec::new(),
            def_assertions: Mutex::new(self.def_assertions.lock().fork()),
            attr_census: Mutex::new(Vec::new()),
            attr_dispatched: Mutex::new(IntSet::default()),
            attr_absorbed: Mutex::new(IntSet::default()),
            pending_refs: AHashMap::default(),
            pending_joins: Vec::new(),
            discarded: Vec::new(),
            boundary: self.boundary.clone(),
            profile: profile::Task::fork(),
            partial_env: None,
            fusion: self.fusion.fork(),
        }
    }

    pub(crate) fn push_def_assertion(&self, a: DefAssertion) {
        let mut pending = self.def_assertions.lock();
        if !pending.iter().any(|p| p.id == a.id && p.kind == a.kind) {
            pending.push(a);
        }
    }

    #[allow(dead_code)]
    pub(crate) fn remove_def_assertions_for(&self, id: LambdaId) {
        self.def_assertions.lock().retain(|a| a.id != id);
    }

    /// Run `f`, a forked task's work, on this thread under the profile
    /// it forked with.
    pub(crate) fn run_task<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let mut profile = mem::take(&mut self.profile);
        let r = profile.run(|| f(self));
        self.profile = profile;
        r
    }

    /// Take back what the task `fork` produced: its writes to the
    /// program's state and everything it deferred. The resolution scratch
    /// it inherited is balanced by the time it ends and stays this one's.
    pub(crate) fn join(&mut self, fork: Self) {
        let Self {
            registry: _,
            control: _,
            tags,
            env,
            lambda_defs,
            bind_to_lambda,
            static_callees: _,
            joined_log,
            bind_reads,
            open_uses,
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
            pending_imports,
            pending_names,
            def_assertions,
            attr_census,
            attr_dispatched,
            attr_absorbed,
            pending_refs,
            pending_joins,
            discarded,
            boundary: _,
            profile,
            partial_env: _,
            fusion,
        } = fork;
        self.tags.join(tags);
        self.env.join(env);
        self.lambda_defs.join(lambda_defs);
        self.bind_to_lambda.join(bind_to_lambda);
        self.bind_reads.lock().join_with(bind_reads.into_inner(), |mine, theirs| match (
            mine, theirs,
        ) {
            (Some(a), Some(b)) => Some(a.union(b)),
            _ => None,
        });
        self.open_uses.lock().join_with(open_uses.into_inner(), |mine, theirs| {
            match (mine, theirs) {
                (Some(a), Some(b)) => Some(a.union(b)),
                _ => None,
            }
        });
        self.builtin_bindings.join(builtin_bindings);
        self.fn_forward_resolutions.join(fn_forward_resolutions);
        self.pending_imports.extend(pending_imports);
        self.pending_names.extend(pending_names);
        self.def_assertions.lock().join(def_assertions.into_inner());
        self.attr_census.lock().extend(attr_census.into_inner());
        self.attr_dispatched.lock().extend(attr_dispatched.into_inner());
        self.attr_absorbed.lock().extend(attr_absorbed.into_inner());
        self.merge_deferred(pending_refs, discarded, pending_joins);
        self.joined_log.extend(joined_log);
        profile.join();
        self.fusion.join(fusion);
    }

    /// Take back only the deferred runtime bookkeeping (`pending_refs`,
    /// `discarded`, `pending_joins`) from a failed compile task so tearing down
    /// any nodes already attached to the parent unregisters their refs cleanly.
    pub(crate) fn join_deferred(&mut self, fork: Self) {
        self.merge_deferred(fork.pending_refs, fork.discarded, fork.pending_joins);
        self.joined_log.extend(fork.joined_log);
    }

    fn merge_deferred(
        &mut self,
        mut pending_refs: AHashMap<(BindId, prune::Reader), usize>,
        mut discarded: Vec<(Discarded, Option<prune::BoundaryRef>)>,
        pending_joins: Vec<(BindId, BindId)>,
    ) {
        // neither order matters: the larger side is kept and the smaller
        // merged in, so nested forks copy each entry a bounded number of times
        if pending_refs.len() > self.pending_refs.len() {
            mem::swap(&mut pending_refs, &mut self.pending_refs);
        }
        for (k, n) in pending_refs {
            *self.pending_refs.entry(k).or_default() += n;
        }
        if discarded.len() > self.discarded.len() {
            mem::swap(&mut discarded, &mut self.discarded);
        }
        self.discarded.extend(discarded);
        self.pending_joins.extend(pending_joins);
    }

    /// Record that `top_id` reads `id`: the runtime is told at the next
    /// [`ExecCtx::apply_deferred`].
    pub fn record_ref(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.record_reader(id, reader)
    }

    /// [`Self::record_ref`] for a reader taken earlier.
    pub(crate) fn record_reader(&mut self, id: BindId, reader: prune::Reader) {
        *self.pending_refs.entry((id, reader)).or_default() += 1;
    }

    /// [`Self::join_interface_pair`] deferred until [`ExecCtx::apply_deferred`].
    pub(crate) fn record_interface_join(&mut self, inner: BindId, outer: BindId) {
        self.pending_joins.push((inner, outer));
    }

    /// Abandon a node compiling built: it is deleted, with the runtime,
    /// at the next [`ExecCtx::apply_deferred`].
    pub fn discard(&mut self, node: Node) {
        self.discarded.push((Discarded::Node(node), self.boundary.clone()));
    }

    /// [`Self::discard`] for an application.
    pub fn discard_apply(&mut self, apply: Box<dyn Apply>) {
        self.discarded.push((Discarded::Apply(apply), self.boundary.clone()));
    }

    /// Forget the value the runtime stores for `id`, at the next
    /// [`ExecCtx::apply_deferred`].
    pub fn discard_stored(&mut self, id: BindId) {
        self.discarded.push((Discarded::Stored(id), self.boundary.clone()));
    }

    /// Unregister a previously recorded reader at the next
    /// [`ExecCtx::apply_deferred`].
    pub(crate) fn discard_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.discarded.push((Discarded::Reader(id, reader), self.boundary.clone()));
    }

    env_restore_methods!();

    /// What the builtin binding `id` names is, where a call through it
    /// runs that builtin: immutable bindings only.
    pub(crate) fn builtin_binding(&self, id: BindId) -> Option<&BuiltinBindInfo> {
        self.builtin_bindings.get(&id).filter(|_| !self.var_written(id))
    }

    fn bind_is_mut(&self, id: BindId) -> bool {
        self.env.by_id.get(&id).is_some_and(|b| b.mutable)
    }

    /// Whether the variable `id` names is declared `let mut`, directly or
    /// through an interface pair joined with it.
    pub(crate) fn var_written(&self, id: BindId) -> bool {
        self.bind_is_mut(id)
            || self.static_callees.variable(id).iter().any(|&n| self.bind_is_mut(n))
    }

    /// `(written, aliased)` for `id` in one `static_callees` lookup: whether
    /// `id` or an interface alias is mutable, and whether `id` is joined in an
    /// interface pair.
    pub(crate) fn var_written_and_aliased(&self, id: BindId) -> (bool, bool) {
        let vars = self.static_callees.variable(id);
        let aliased = vars.len() > 1;
        let written = vars.iter().any(|&n| self.bind_is_mut(n));
        (written, aliased)
    }

    pub(crate) fn get_fingerprint(&self, id: LambdaId) -> Option<u64> {
        self.registry.get_fingerprint(id)
    }

    pub(crate) fn insert_fingerprint(&self, id: LambdaId, fp: u64) {
        self.registry.insert_fingerprint(id, fp, &self.lambda_defs)
    }

    pub(crate) fn clear_fingerprints(&self) {
        self.registry.clear_fingerprints()
    }

    /// Join `inner`, a body's binding implementing an interface `val`, with
    /// `outer`, the `val`'s ([`StaticCallees::join`]): from here on they
    /// are one variable, the val's at run time.
    pub(crate) fn join_interface_pair(&mut self, inner: BindId, outer: BindId) {
        self.static_callees.join(inner, outer);
        self.registry.clear_fingerprints();
        if self.control.in_saved() {
            self.joined_log.push((inner, outer));
        }
    }

    pub fn register_builtin<T: BuiltIn>(&mut self) -> Result<()> {
        self.register_builtin_with_arity::<T>(None)
    }

    #[doc(hidden)]
    pub fn register_package_builtin<T: BuiltIn>(
        &mut self,
        sig_arity: Option<arg::Arity>,
    ) -> Result<()> {
        self.register_builtin_with_arity::<T>(sig_arity)
    }

    fn register_builtin_with_arity<T: BuiltIn>(
        &mut self,
        sig_arity: Option<arg::Arity>,
    ) -> Result<()> {
        if node::collection::CollectionIntrinsic::from_name(T::NAME).is_some() {
            bail!("{} is a collection intrinsic reserved by the compiler", T::NAME)
        }
        let declared = T::BUILT.map(|b| b.arity()).or(T::ARITY);
        if let (Some(a), Some(b)) = (declared, sig_arity)
            && a != b
        {
            bail!(
                "builtin {} declared arity {:?} disagrees with package signature {:?}",
                T::NAME,
                a,
                b
            );
        }
        let arity = declared.or(sig_arity);
        let registry =
            Arc::get_mut(&mut self.registry).expect("registration precedes every fork");
        match registry.builtins.entry(T::NAME) {
            Entry::Vacant(e) => {
                e.insert(BuiltinEntry {
                    init: T::init,
                    decode: T::image_decode,
                    perform: T::perform,
                    check: T::check,
                    effect: T::EFFECT,
                    ordered: T::ORDERED,
                    order_arg: T::ORDER_ARG,
                    eq_arg: T::EQ_ARG,
                    built: T::BUILT,
                    arity,
                });
            }
            Entry::Occupied(_) => bail!("builtin {} is already registered", T::NAME),
        }
        Ok(())
    }

    /// The check a registered builtin holds a call's argument types to
    /// ([`BuiltIn::check`]).
    pub(crate) fn builtin_check(&self, name: &str) -> Option<BuiltInCheckFn> {
        self.registry.builtins.get(name).map(|b| b.check)
    }

    /// The image decoder of a registered builtin.
    pub fn builtin_decoder(&self, name: &str) -> Option<BuiltInDecodeFn> {
        self.registry.builtins.get(name).map(|b| b.decode)
    }

    pub fn register_attribute<T: Attribute>(&mut self) -> Result<()> {
        let registry =
            Arc::get_mut(&mut self.registry).expect("registration precedes every fork");
        match registry.attributes.entry(T::NAME) {
            Entry::Vacant(e) => {
                e.insert((T::check, T::check_target));
            }
            Entry::Occupied(_) => {
                bail!("attribute {} is already registered", T::NAME)
            }
        }
        Ok(())
    }

    /// The check fn for a registered attribute.
    pub fn lookup_attribute(&self, name: &str) -> Option<AttributeCheckFn> {
        self.registry.attributes.get(name).map(|(check, _)| *check)
    }

    /// The target check for a registered attribute.
    pub fn lookup_attribute_target(&self, name: &str) -> Option<AttributeTargetFn> {
        self.registry.attributes.get(name).map(|(_, target)| *target)
    }

    /// A registered builtin's [`Effect`]; `Async` for unknown names.
    pub fn builtin_effect(&self, name: &str) -> Effect {
        self.registry.builtins.get(name).map(|b| b.effect).unwrap_or_default()
    }

    /// A registered [`Effect::Io`] builtin's [`BuiltIn::perform`].
    pub fn builtin_perform(&self, name: &str) -> Option<BuiltInPerformFn> {
        self.registry
            .builtins
            .get(name)
            .filter(|b| matches!(b.effect, Effect::Io(Some(_))))
            .map(|b| b.perform)
    }

    /// Whether a registered builtin is [`BuiltIn::ORDERED`].
    pub fn builtin_ordered(&self, name: &str) -> bool {
        self.registry.builtins.get(name).is_some_and(|b| b.ordered)
    }

    pub(crate) fn builtin_order_arg(&self, name: &str) -> Option<usize> {
        self.registry.builtins.get(name).and_then(|b| b.order_arg)
    }

    pub(crate) fn builtin_eq_arg(&self, name: &str) -> Option<usize> {
        self.registry.builtins.get(name).and_then(|b| b.eq_arg)
    }

    /// Wrap a `LambdaDef` into a first-class function `Value` and
    /// register it in `lambda_defs`.
    pub fn wrap_lambda(&mut self, def: LambdaDef) -> Value {
        let id = def.id;
        let v = self.registry.lambdawrap.wrap(def);
        self.lambda_defs.insert(id, v.clone());
        v
    }

    pub(crate) fn tag(&mut self, s: &ArcStr) -> ArcStr {
        match self.tags.get(s) {
            Some(s) => s.clone(),
            None => {
                self.tags.insert(s.clone());
                s.clone()
            }
        }
    }
}

impl ExecState {
    /// Build a new execution state over the runtime `rt`.
    pub fn new(rt: rt::GXRt) -> Result<Self> {
        graphix_types::abstract_value::register();
        reference::register();
        crate::rep::register();
        let id = AbstractTypeRegistry::uuid::<LambdaDef>("lambda");
        let mut this = Self {
            cx: CompileCtx {
                registry: Arc::new(Registry {
                    lambdawrap: Abstract::register(id)?,
                    builtins: AHashMap::default(),
                    attributes: AHashMap::default(),
                    fingerprints: Mutex::new(FingerprintCache::default()),
                }),
                control: Arc::new(Control::new()),
                tags: TrackedSet::default(),
                env: Env::default(),
                lambda_defs: TrackedMap::default(),
                bind_to_lambda: TrackedMap::default(),
                static_callees: Arc::new(StaticCallees::default()),
                joined_log: Vec::new(),
                bind_reads: Mutex::new(TrackedMap::default()),
                open_uses: Mutex::new(TrackedMap::default()),
                block_typedefs: Vec::new(),
                declared_returns: AHashSet::new(),
                declared_vals: AHashMap::new(),
                builtin_bindings: TrackedMap::default(),
                rec_defs: nohash::IntMap::default(),
                def_gate_params: nohash::IntMap::default(),
                instance_fn_params: AHashMap::default(),
                fn_param_args: nohash::IntMap::default(),
                def_gate_depth: 0,
                resolving_lambdas: Mutex::new(Resolving::default()),
                defaults_in_check: SmallVec::new(),
                fn_forward_resolutions: TrackedMap::default(),
                body: None,
                pending_imports: Vec::new(),
                pending_names: Vec::new(),
                def_assertions: Mutex::new(DefAssertions::default()),
                attr_census: Mutex::new(Vec::new()),
                attr_dispatched: Mutex::new(IntSet::default()),
                attr_absorbed: Mutex::new(IntSet::default()),
                pending_refs: AHashMap::default(),
                pending_joins: Vec::new(),
                discarded: Vec::new(),
                boundary: None,
                profile: profile::Task::default(),
                partial_env: None,
                fusion: fusion::FusionCtx::new(),
            },
            image_decoder: std::sync::OnceLock::new(),
            libstate: LibState::default(),
            rt,
            core_hook_sites: Mutex::new(node::coretraits::CoreHookSites::default()),
            event: Event::new(),
            call_index: CallIndex::root(),
        };
        this.register_attribute::<Native>()?;
        Ok(this)
    }

    /// The view nodes run under.
    pub fn view(&mut self) -> ExecCtx<'_> {
        let Self { cx, image_decoder, libstate, rt, core_hook_sites, event, call_index } =
            self;
        debug_assert!(call_index.is_empty());
        let (par, prune) = (cx.control.par_mode(), cx.control.prune_mode());
        let par_audit = cx.control.par_audit() || crate::dbgenv::graphix_par_audit();
        let rt = branch::RtView::Root(rt);
        let cx = branch::CxView::Root(cx);
        ExecCtx {
            cx,
            image_decoder,
            libstate,
            rt,
            core_hook_sites,
            event,
            fork_depth: 0,
            par,
            par_audit,
            fork: branch::ForkFlags::default(),
            boundary: None,
            prune,
            catch_up: None,
            active_call: CallChain::default(),
            call_index,
        }
    }
}

impl<'a> ExecCtx<'a> {
    /// `f` under `view` joined with the view already in force
    /// ([`View::join`]): a birth inside a wake is a step.
    #[inline]
    pub fn under<T>(&mut self, view: View, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = self.event.view;
        self.event.view = prev.join(view);
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// Run `f` as a birth whatever view it is run from: a `fresh` block
    /// starting over reads what stands as delivered, in a waking arm too.
    pub fn born<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = mem::replace(&mut self.event.view, View::Birth);
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// Run `f`, the entry of a body (a select arm, a collection slot, a
    /// callee): nothing in it is born. It reads what stands stale and its
    /// constants stand; only its binds and the captures delivered this
    /// cycle fire. A body entered inside a birth (the program's first
    /// cycle, a seq step's entry) is part of that birth.
    pub fn enter_body<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let prev = self.event.view;
        self.event.view = if prev.reborn() { prev } else { View::Wake };
        let r = f(self);
        self.event.view = prev;
        r
    }

    /// What the reference `cell` names: its registered place (a root and
    /// a path), else the binding at the end of its byref chain, else the
    /// cell itself; the path is empty but for a place.
    pub fn ref_target(&self, cell: BindId) -> (BindId, &node::place::Path) {
        node::bind::ref_target(self, cell)
    }

    /// Where a write through the reference cell `cell` lands: its
    /// registered place, else what [`Self::ref_target`] names; nowhere
    /// while it is a place whose address is bottom.
    pub fn write_target(&self, cell: BindId) -> Option<WriteTarget> {
        match self.rt.ref_path(&cell) {
            Some(node::place::RefPath::At(root, path)) if path.is_empty() => {
                Some(WriteTarget::Bind(*root))
            }
            Some(node::place::RefPath::At(root, path)) => {
                Some(WriteTarget::Place(*root, path.clone()))
            }
            Some(node::place::RefPath::Nowhere) => None,
            None => Some(WriteTarget::Bind(self.ref_target(cell).0)),
        }
    }

    /// `v`, a value of `t`, with each reference a comparison meets
    /// replaced by what it names, `[&root, step..]` (a reference's value
    /// is its own cell): equal results mean equal values, references
    /// equal when they name one place.
    pub fn ref_targets(&mut self, t: &Type, v: &Value) -> Value {
        self.ref_targets_with(t, v, None)
    }

    /// [`Self::ref_targets`], also recording every moving place reference
    /// cell encountered into `cells` (deduplicated).
    pub(crate) fn ref_targets_collecting(
        &mut self,
        t: &Type,
        v: &Value,
        cells: &mut SmallVec<[BindId; 4]>,
    ) -> Value {
        self.ref_targets_with(t, v, Some(cells))
    }

    fn resolve_ref_cell(&self, cell: BindId) -> Value {
        use node::place::Step;
        let (root, path) = node::bind::ref_target(self, cell);
        let root = self.rt.var_of(root).id();
        let steps = path.iter().map(|s| match s {
            Step::Index(i) => Value::I64(*i),
            Step::Field(f) => Value::String(f.clone()),
            Step::Key(k, _) => k.clone(),
        });
        // the root as a reference, which no data carries: the form
        // equals no array of numbers
        let target = std::iter::once(reference::reference(root, None)).chain(steps);
        Value::Array(ValArray::from_iter(target))
    }

    // CR claude for claude: [perf/low] `==` and `!=` over collections of place
    // references cost the square of the number of references. Each place cell found is
    // deduplicated by `!out.contains(&cell)` on a SmallVec (here and in the hooks path
    // below), and `TargetWatch::sync` (node/op.rs) then compares the watched set with
    // the new one by a scan per cell, at every fire, even when the set has not changed.
    // In a debug build, comparing two arrays of 32000 `&a[i]` takes about 0.4 s a cycle
    // and doubling N makes the run 3.6 times as long; `uniq` over the same references,
    // which resolves them the same way but collects no cells, grows linearly (0.9 s
    // against 9 s for 20 cycles). It takes thousands of references to notice: at 1000
    // the extra cost is about 0.5 ms a cycle. `BindId` is `Ord`, so push every cell
    // without testing, then sort and dedup once in `sync` and keep `watched` sorted:
    // the same-set test is then a walk of two sorted slices and each membership test a
    // binary search, and the usual one or two cells stay inline in the SmallVec, which
    // a map would give up. Nothing depends on the order of the cells. probe:
    // design/review-2026-12-26/repro/x-refs-eq-place-refs-quadratic.py (x-refs-01)
    fn ref_targets_with(
        &mut self,
        t: &Type,
        v: &Value,
        mut cells: Option<&mut SmallVec<[BindId; 4]>>,
    ) -> Value {
        if !node::coretraits::value_hooks_live(&self.env) {
            return t.map_refs(&self.env, v, &mut |r| match node::bind::ref_cell(r) {
                Some(cell) => {
                    if let Some(out) = cells.as_deref_mut()
                        && self.rt.ref_path(&cell).is_some()
                        && !out.contains(&cell)
                    {
                        out.push(cell);
                    }
                    self.resolve_ref_cell(cell)
                }
                None => r.clone(),
            });
        }
        // Pre-resolve every reference cell reachable in `v` before loaning
        // `self` to user `Ord` hooks so map rebuilds never alias `self`.
        let mut resolved: LPooled<nohash::IntMap<BindId, (Value, bool)>> =
            LPooled::take();
        let mut stack: LPooled<Vec<Value>> = LPooled::take();
        stack.push(v.clone());
        while let Some(cur) = stack.pop() {
            if let Some(cell) = node::bind::ref_cell(&cur) {
                if !resolved.contains_key(&cell) {
                    let target = self.resolve_ref_cell(cell);
                    let moving = self.rt.ref_path(&cell).is_some();
                    resolved.insert(cell, (target, moving));
                }
                continue;
            }
            if let Some(g) = abstract_value::get(&cur) {
                stack.push(g.payload.clone());
                continue;
            }
            match &cur {
                Value::Array(a) => stack.extend(a.iter().cloned()),
                Value::Map(m) => {
                    for (k, val) in m.into_iter() {
                        stack.push(k.clone());
                        stack.push(val.clone());
                    }
                }
                Value::Error(e) => stack.push((**e).clone()),
                _ => {
                    if let Some((head, tail)) = graphix_types::list::split(&cur) {
                        stack.push(head.clone());
                        stack.push(tail.clone());
                    }
                }
            }
        }
        node::coretraits::with_value_display_hooks(self, |env| {
            t.map_refs(env, v, &mut |r| match node::bind::ref_cell(r) {
                Some(cell) => match resolved.get(&cell) {
                    Some((target, moving)) => {
                        if *moving
                            && let Some(out) = cells.as_deref_mut()
                            && !out.contains(&cell)
                        {
                            out.push(cell);
                        }
                        target.clone()
                    }
                    None => r.clone(),
                },
                None => r.clone(),
            })
        })
    }

    /// How this view may fork: `Off` past the depth limit, inside a seq
    /// machine or under `#[serial]`; `Force` under `#[parallel]`.
    #[inline]
    pub(crate) fn fork_mode(&self) -> ParMode {
        let f = self.fork;
        if f.seq || f.inhibit || self.fork_depth >= branch::MAX_FORK_DEPTH {
            ParMode::Off
        } else if f.forced.is_some() && self.par != ParMode::Off {
            ParMode::Force
        } else {
            self.par
        }
    }

    /// Run `f` under the fork flags `flags`.
    #[inline]
    pub(crate) fn with_fork_flags<T>(
        &mut self,
        flags: branch::ForkFlags,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = std::mem::replace(&mut self.fork, flags);
        let r = f(self);
        self.fork = saved;
        r
    }

    /// Give this view of the runtime the bindings that are another's
    /// variable, where a module's join or retirement changed them since
    /// the view's table was read ([`StaticCallees::aliases_after`]).
    pub(crate) fn sync_var_aliases(&mut self) {
        let read_at = self.rt.var_aliases().read_at();
        if let Some(aliases) = self.static_callees.aliases_after(read_at) {
            self.rt.set_var_aliases(aliases);
            let aliases = self.rt.var_aliases().clone();
            self.event.variables.set_aliases(aliases)
        }
    }

    /// Drop the records of what function `id` is, which a call site built
    /// later reads to bind its callee statically.
    fn forget_function_records(&mut self, id: BindId) {
        self.bind_to_lambda.remove(&id);
        self.builtin_bindings.remove(&id);
    }

    /// `inner` and the val `outer` it implements, which
    /// [`StaticCallees::keep`] held through the deletion of `inner`, stay
    /// one variable where a reference or a function value names each;
    /// else `inner` leaves, with what the variable holds where one names
    /// it alone.
    pub(crate) fn part_deleted_pair(&mut self, inner: BindId, outer: BindId) {
        let lives = self.control.lives();
        let named = lives.pinned(inner);
        if named && lives.pinned(outer) {
            return;
        }
        if named {
            self.rt.store_own(inner)
        }
        self.static_callees.part(inner, outer);
        self.cx.registry.clear_fingerprints()
    }

    /// `id`, released, leaves the pair [`StaticCallees::keep`] held it in:
    /// a binding it was the variable of that is still named takes what it
    /// holds.
    fn release_kept(&mut self, id: BindId) {
        let Some(inners) = self.static_callees.release_kept(id) else { return };
        for inner in inners {
            if self.control.lives().pinned(inner) {
                self.rt.store_own(inner)
            }
        }
        self.sync_var_aliases()
    }

    /// Delete the binding `id`: its name goes, and with it its value,
    /// indexes, and type record, unless a reference or a function value still
    /// names it, when those go with the last of them
    /// ([`Self::release_references`]).
    pub fn delete_binding(&mut self, id: BindId) {
        let pinned = self.control.lives().orphan_if_pinned(id);
        if pinned && self.rt.var(id) != id && !self.static_callees.kept(id) {
            self.rt.store_own(id)
        }
        self.static_callees.forget(id);
        if pinned {
            self.env.unbind_name(id)
        } else {
            self.bind_reads.lock().remove(&id);
            self.forget_function_records(id);
            self.rt.store_release(&id);
            self.env.unbind_variable(id)
        }
    }

    /// Delete the dispatcher `id` of a trait declaration that is gone, as
    /// [`Self::delete_binding`] deletes a binding: a function value made
    /// under the declaration names it, and resolves a call through it
    /// when the function is first called.
    pub(crate) fn delete_dispatcher(&mut self, id: BindId) {
        if self.control.lives().orphan_if_pinned(id) {
            self.env.unbind_name(id)
        } else {
            self.env.release_dispatcher(id);
            self.env.unbind_variable(id)
        }
    }

    /// The trait declaration `def` is about to be deleted: the
    /// dispatchers a function value names keep its record, the impl
    /// entries the registry holds and the bindings those reach. `splice`
    /// are the dispatchers an interface declaration's splice into the body
    /// minted.
    pub(crate) fn keep_trait(
        &mut self,
        def: &Arc<TraitDef>,
        splice: impl Iterator<Item = BindId>,
    ) {
        let lives = self.control.lives().clone();
        let named: SmallVec<[BindId; 4]> =
            def.dispatchers().chain(splice).filter(|id| lives.pinned(*id)).collect();
        self.env.keep_trait(&lives, def, &named)
    }

    /// The implementation `im` is about to be given back: the method
    /// bindings a function value names keep its entry.
    pub(crate) fn keep_impl(&mut self, im: &Arc<ImplDef>) {
        let lives = self.control.lives();
        let named: SmallVec<[BindId; 4]> = im
            .methods
            .into_iter()
            .map(|(_, id)| *id)
            .filter(|id| lives.pinned(*id))
            .collect();
        self.env.keep_impl(im, &named)
    }

    /// Let go of what the references released since the last cycle kept:
    /// a cell's place, chain link and value, and a binding deleted while a
    /// reference named it. Must never run while a [`Saved`] snapshot is live:
    /// CoW mutations of `bind_to_lambda` would keep extra `Arc` clones of
    /// orphaned function values inside the snapshot, and rolling the snapshot
    /// back would restore env entries whose runtime state was already released.
    pub fn release_references(&mut self) {
        debug_assert!(
            !self.control.in_saved(),
            "release_references called while a Saved snapshot is live"
        );
        if self.control.in_saved() {
            return;
        }
        let lives = self.control.lives().clone();
        let release_one = |this: &mut Self, id: BindId| {
            this.cx.env.byref_chain.remove(&id);
            this.cx.env.by_id.remove(&id);
            this.cx.env.poly_binds.remove(&id);
            this.cx.bind_reads.lock().remove(&id);
            this.cx.env.release_dispatcher(id);
            this.rt.clear_ref_path(&id);
            this.release_kept(id);
            this.forget_function_records(id);
            this.rt.store_release(&id);
        };
        loop {
            lives.released(|id| release_one(self, id));
            let rt = &self.rt;
            let functions = &self.cx.bind_to_lambda;
            lives.collect(
                // a binding that is another's variable holds no value of its
                // own: the variable's is walked once, as the val's. The record
                // of what function it is holds the function value too.
                |id, f| {
                    if rt.var(id) == id
                        && let Some((tv, _)) = rt.store_get(&id)
                        && !tv.tag().is_bottom()
                    {
                        tv.with_value(|v| f(v))
                    }
                    if let Some(v) = functions.get(&id) {
                        f(v)
                    }
                },
                |a| a.downcast_ref::<LambdaDef>().and_then(|d| d.captures.get()),
            );
            let mut any = false;
            lives.released(|id| {
                any = true;
                release_one(self, id);
            });
            if !any {
                break;
            }
        }
        lives.dead_lambdas(|id| {
            self.cx.fusion.forget_def(id);
            self.cx.open_uses.lock().remove(&id);
            self.cx.registry.forget_fingerprint(id);
        });
    }

    fn lambda_caller_key(&self, id: LambdaId) -> CallerKey {
        match self.cx.lambda_defs.get(&id).and_then(|v| v.downcast_ref::<LambdaDef>()) {
            Some(def) => CallerKey::Source(def.source),
            None => CallerKey::Lambda(id),
        }
    }

    fn current_bind_value(&self, id: BindId) -> Option<Value> {
        if let Some(tv) = self.event.variables.get(&id) {
            return (!tv.tag().is_bottom()).then(|| tv.value_cloned());
        }
        self.rt
            .store_get(&id)
            .filter(|(tv, _)| !tv.tag().is_bottom())
            .map(|(tv, _)| tv.value_cloned())
    }

    fn value_reaches_lambda(
        &self,
        root: &Value,
        target: LambdaId,
        seen_allocs: &mut IntSet<usize>,
        seen_binds: &mut IntSet<BindId>,
    ) -> bool {
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        vals.push(root.clone());
        while let Some(v) = vals.pop() {
            let mut edges: LPooled<Vec<Edge<'_>>> = LPooled::take();
            v.edges(|e| edges.push(e));
            while let Some(e) = edges.pop() {
                if !seen_allocs.insert(e.id()) {
                    continue;
                }
                match e.as_abstract() {
                    None => e.children(|c| edges.push(c)),
                    Some(abs) => {
                        if let Some(d) = abs.downcast_ref::<LambdaDef>() {
                            if d.id == target {
                                return true;
                            }
                        } else if let Some(x) =
                            abs.downcast_ref::<abstract_value::GxAbstract>()
                        {
                            vals.push(x.payload.clone());
                        } else if let Some(cell) =
                            reference::cell(&Value::Abstract(abs.clone()))
                        {
                            let root_bind = match self.rt.ref_path(&cell) {
                                Some(RefPath::At(root, _)) => *root,
                                Some(RefPath::Nowhere) => continue,
                                None => self
                                    .cx
                                    .env
                                    .byref_chain
                                    .get(&cell)
                                    .copied()
                                    .unwrap_or(cell),
                            };
                            if seen_binds.insert(root_bind)
                                && let Some(val) = self.current_bind_value(root_bind)
                            {
                                vals.push(val);
                            }
                        }
                    }
                }
            }
        }
        false
    }

    // CR claude for claude: [perf/medium] A nested higher-order call searches its whole
    // argument at every event. 2,000 events over a table of 10,000 rows take 5.0 s,
    // against 0.2 s on 02006be5a, with --no-fusion as well. A nested use is never
    // marked recursive, so `value_reaches_lambda` walks every value of the arguments
    // again on each call. Decide it from the arguments' types where they can hold no
    // function, and otherwise keep the answer at the site until an argument that can
    // hold one changes. probe:
    // design/review-2026-12-26/repro/rev1228-32-nested-hof-argument-walk.gx
    // (rev1228-32)
    fn args_contain_lambda(
        &self,
        args: &node::callsite::ArgMap,
        target: LambdaId,
    ) -> bool {
        let mut composites: LPooled<Vec<Value>> = LPooled::take();
        for arg in args.values() {
            let may_hold =
                arg.node.as_ref().is_none_or(|n| type_may_hold_fn(&self.cx.env, n.typ()));
            if !may_hold {
                continue;
            }
            match self.current_bind_value(arg.id) {
                Some(Value::Abstract(abs))
                    if abs
                        .downcast_ref::<LambdaDef>()
                        .is_some_and(|d| d.id == target) =>
                {
                    return true;
                }
                Some(
                    v @ (Value::Array(_)
                    | Value::Map(_)
                    | Value::Abstract(_)
                    | Value::Error(_)),
                ) => {
                    composites.push(v);
                }
                Some(_) => (),
                None => {
                    if let Some(n) = arg.node.as_ref()
                        && let NodeView::Lambda(l) = n.view()
                        && l.lambda_id() == Some(target)
                    {
                        return true;
                    }
                }
            }
        }
        if composites.is_empty() {
            return false;
        }
        let mut seen_allocs: LPooled<IntSet<usize>> = LPooled::take();
        let mut seen_binds: LPooled<IntSet<BindId>> = LPooled::take();
        composites.iter().any(|v| {
            self.value_reaches_lambda(v, target, &mut seen_allocs, &mut seen_binds)
        })
    }

    fn def_captures_id(def: &LambdaDef, id: BindId) -> bool {
        let mut found = false;
        def.captured_ids(&mut |cid| {
            if cid == id {
                found = true;
            }
        });
        found
    }

    // CR claude for claude: [bug/medium] (rev1227-37) is still open when the function
    // is called by a local name. With `f: Any` holding `b`, `{ let h = b; h(n - 1, f)
    // }` gives 2 0 4 over depths 2, 0, 2, where `b(n - 1, f)` gives 2 0 3, as b30e3195f
    // does in both. Any name the caller does not capture is taken for a possible
    // argument, and a local alias is one. Follow the binding to what it reads. An older
    // neighbour, in `check_active_call_reentry`: the first rule never asks
    // `entered_via_arg`, so a nested higher-order function called through a function
    // variable starts its state over (the second probe's column `c` ends 1, 2 where 3,
    // 4 is right). probe:
    // design/review-2026-12-26/repro/rev1228-33-mutual-recursion-alias.gx,
    // rev1228-33-nested-hof-dynamic-wrapper.gx (rev1228-33)
    /// Whether `frame`'s callee expression (`frame.fnode`, inside `frame.parent`)
    /// could carry a value passed into `target` as an argument (as opposed to only
    /// reading bindings captured from outside `target`).
    fn fnode_may_carry_arg(&self, target: FramePtr, frame: FramePtr) -> bool {
        let f = unsafe { &*frame.0 };
        let Some(parent_ptr) = f.parent else {
            return false;
        };
        let parent = unsafe { &*parent_ptr.0 };
        let Some(p_def) = self
            .cx
            .lambda_defs
            .get(&parent.lambda)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
        else {
            return true;
        };
        if p_def.is_collection() {
            return true;
        }
        let fnode = unsafe { &*f.fnode };
        let mut refs = Refs::default();
        fnode.refs(&mut refs);
        for &id in refs.refed.iter() {
            if refs.bound.contains(&id) {
                continue;
            }
            if !Self::def_captures_id(p_def, id) {
                return true;
            }
            let Some(b) = self.cx.env.by_id.get(&id) else {
                continue;
            };
            if parent_ptr.0 != target.0 {
                let mut anc = parent.parent;
                while let Some(anc_ptr) = anc {
                    let anc_frame = unsafe { &*anc_ptr.0 };
                    if let Some(anc_def) = self
                        .cx
                        .lambda_defs
                        .get(&anc_frame.lambda)
                        .and_then(|v| v.downcast_ref::<LambdaDef>())
                    {
                        let inside = match &anc_def.origin {
                            DefOrigin::Source { body_lexical, .. } => {
                                match body_lexical.get() {
                                    Some(bl) => Path::is_parent(&**bl, &*b.scope),
                                    None => {
                                        Path::is_parent(
                                            &*anc_def.scope.lexical,
                                            &*b.scope,
                                        ) && *b.scope != *anc_def.scope.lexical
                                            && !Self::def_captures_id(anc_def, id)
                                    }
                                }
                            }
                            DefOrigin::Runtime(_) => false,
                        };
                        if inside {
                            return true;
                        }
                    }
                    if anc_ptr.0 == target.0 {
                        break;
                    }
                    anc = anc_frame.parent;
                }
            }
        }
        false
    }

    fn all_sites_marked(
        &self,
        site: &AtomicBool,
        prev_head: Option<FramePtr>,
        target: FramePtr,
    ) -> bool {
        if !site.load(Ordering::Relaxed) {
            return false;
        }
        let mut cur = prev_head;
        while let Some(ptr) = cur {
            if ptr.0 == target.0 {
                break;
            }
            let frame = unsafe { &*ptr.0 };
            if !unsafe { &*frame.site }.load(Ordering::Relaxed) {
                return false;
            }
            cur = frame.parent;
        }
        true
    }

    /// Whether the chain strictly between `target` and the current call stepped
    /// into a function passed in `target`'s own arguments (nested HOF use rather
    /// than recursion).
    fn entered_via_arg(&self, target: FramePtr, prev_head: Option<FramePtr>) -> bool {
        let target_args = unsafe { &*(*target.0).args };
        let mut cur = prev_head;
        while let Some(ptr) = cur {
            if ptr.0 == target.0 {
                break;
            }
            let frame = unsafe { &*ptr.0 };
            if self.args_contain_lambda(target_args, frame.lambda)
                && self.fnode_may_carry_arg(target, ptr)
            {
                return true;
            }
            cur = frame.parent;
        }
        false
    }

    #[cold]
    #[inline(never)]
    fn check_active_call_reentry(
        &self,
        lambda: LambdaId,
        dynamic: bool,
        site: &AtomicBool,
        prev_head: Option<FramePtr>,
        target: FramePtr,
        dyn_count: u32,
    ) {
        let stop_before = if dynamic {
            let cur_caller =
                prev_head.map(|p| self.lambda_caller_key(unsafe { (*p.0).lambda }));
            let mut matched = None;
            let mut anc = Some(target);
            while let Some(ptr) = anc {
                let frame = unsafe { &*ptr.0 };
                if frame.dynamic {
                    let anc_caller = frame
                        .parent
                        .map(|p| self.lambda_caller_key(unsafe { (*p.0).lambda }));
                    if anc_caller == cur_caller {
                        matched = Some(ptr);
                        break;
                    }
                }
                anc = frame.prev_same;
            }
            if let Some(matched_ptr) = matched {
                let matched_frame = unsafe { &*matched_ptr.0 };
                Some(matched_frame.prev_same.or(matched_frame.parent))
            } else if cur_caller == Some(self.lambda_caller_key(lambda)) {
                Some(prev_head)
            } else if dyn_count > unsafe { (*target.0).dyn_count }
                && !self.all_sites_marked(site, prev_head, target)
                && !self.entered_via_arg(target, prev_head)
            {
                Some(Some(target))
            } else {
                None
            }
        } else if dyn_count > unsafe { (*target.0).dyn_count }
            && !self.all_sites_marked(site, prev_head, target)
            && !self.entered_via_arg(target, prev_head)
        {
            Some(Some(target))
        } else {
            None
        };
        if let Some(stop_before) = stop_before {
            site.store(true, Ordering::Relaxed);
            let mut cur = prev_head;
            while let Some(ptr) = cur {
                if stop_before.is_some_and(|s| ptr.0 == s.0) {
                    break;
                }
                let frame = unsafe { &*ptr.0 };
                unsafe { &*frame.site }.store(true, Ordering::Relaxed);
                cur = frame.parent;
            }
        }
    }

    /// Run `f` with a lambda invocation recorded on the active call chain.
    #[inline(always)]
    pub(crate) fn with_active_call<T>(
        &mut self,
        lambda: LambdaId,
        dynamic: bool,
        site: &AtomicBool,
        args: &node::callsite::ArgMap,
        fnode: &Node,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let prev_head = self.active_call.0;
        let prev_dyn = prev_head.map_or(0, |p| unsafe { (*p.0).dyn_count });
        let dyn_count = prev_dyn + u32::from(dynamic);
        let prev_same = self.call_index.get(lambda);
        if dyn_count > 0
            && let Some(target) = prev_same
        {
            self.check_active_call_reentry(
                lambda, dynamic, site, prev_head, target, dyn_count,
            );
        }
        let frame = ActiveCall {
            parent: prev_head,
            prev_same,
            site: site as *const _,
            lambda,
            dynamic,
            dyn_count,
            args: args as *const _,
            fnode: fnode as *const _,
        };
        let frame_ptr = FramePtr(&frame as *const ActiveCall);
        let prev_in_seg = self.call_index.push(lambda, frame_ptr);
        self.active_call = CallChain(Some(frame_ptr));
        struct Guard<'a, 'b> {
            ctx: &'a mut ExecCtx<'b>,
            frame: FramePtr,
            prev_in_seg: Option<FramePtr>,
        }
        impl Drop for Guard<'_, '_> {
            fn drop(&mut self) {
                let frame = unsafe { &*self.frame.0 };
                self.ctx.active_call = CallChain(frame.parent);
                self.ctx.call_index.pop(frame.lambda, self.prev_in_seg);
            }
        }
        let guard = Guard { ctx: self, frame: frame_ptr, prev_in_seg };
        f(guard.ctx)
    }

    /// The same view, borrowed for a shorter time, over `event`.
    pub fn with_event<'b>(&'b mut self, event: &'b mut Event) -> ExecCtx<'b> {
        event.variables.set_aliases(self.event.variables.aliases().clone());
        ExecCtx {
            cx: self.cx.reborrow(),
            image_decoder: self.image_decoder,
            libstate: self.libstate,
            rt: self.rt.reborrow(),
            core_hook_sites: self.core_hook_sites,
            event,
            fork_depth: self.fork_depth,
            par: self.par,
            par_audit: self.par_audit,
            fork: self.fork,
            boundary: self.boundary.clone(),
            prune: self.prune,
            catch_up: self.catch_up.clone(),
            active_call: self.active_call,
            call_index: self.call_index,
        }
    }

    /// Release an id this node minted for its own deliveries: unregister
    /// it, stop a timer set on it, and forget the value the store holds
    /// for it and the writes waiting for it, which nothing will read.
    pub fn release_var(&mut self, id: BindId, top_id: ExprId) {
        self.rt.cancel_timer(id);
        self.unref_var(id, top_id);
        self.rt.store_release(&id);
    }

    /// Deliver `tv` to the binding `id` this cycle, into the event. A fire
    /// is stored as the event holds it, stamped this cycle, and schedules
    /// what `notify` says; a quiet production stands in the store with the
    /// stamp of the binding's last fire.
    #[inline]
    pub fn deliver(&mut self, id: BindId, tv: TagValue, notify: Notify) {
        self.deliver_took(id, tv, notify, None)
    }

    /// [`Self::deliver`] of a production every reader inside `took` read
    /// this cycle already: the walk passed none of them.
    pub(crate) fn deliver_took(
        &mut self,
        id: BindId,
        tv: TagValue,
        notify: Notify,
        took: Option<&prune::BoundaryRef>,
    ) {
        let var = self.rt.var_of(id);
        let tag = tv.tag();
        let stored = match tag.is_bottom() {
            true => TagValue::tagged(Value::Null, tag),
            false => tv.clone(),
        };
        if tag.triggers() || tag.moved() {
            self.deliver_fire(var, stored, notify, took)
        } else {
            self.rt.store_insert_standing_var(var, stored)
        }
        self.event.variables.insert(id, tv);
    }

    /// Stand the quiet production `tv` in `id`'s store entry: no delivery,
    /// unless a wake recomputed it ([`Tag::moved`]), which every reader
    /// recomputes from.
    pub fn stand(&mut self, id: BindId, tv: TagValue) {
        let var = self.rt.var_of(id);
        if self.event.variables.get_var(var).is_some() {
            return;
        }
        match tv.tag().moved() {
            true => self.deliver(id, tv, Notify::Walk),
            false => self.rt.store_insert_standing_var(var, tv),
        }
    }

    /// [`Self::stand`] of the unmoved production every reader that can
    /// read `id` before the entry is next replaced took at its last walk:
    /// no reader is marked.
    pub(crate) fn restand(&mut self, id: BindId, tv: TagValue) {
        let var = self.rt.var_of(id);
        self.rt.store_restand_var(var, tv.clone());
        self.event.variables.insert(id, tv);
    }

    /// Store a fired or moved production stamped this cycle, marking every
    /// reader's boundary and queuing readers the walk has already passed
    /// for next cycle.
    #[inline]
    fn deliver_fire(
        &mut self,
        var: branch::Var,
        tv: TagValue,
        notify: Notify,
        took: Option<&prune::BoundaryRef>,
    ) {
        match self.event.root {
            None => self.rt.store_insert_var(var, tv),
            Some(root) => {
                let mut passed = None;
                let elsewhere = self.rt.store_fire(
                    var,
                    tv.clone(),
                    root,
                    self.boundary.as_ref(),
                    took,
                    &mut passed,
                );
                if let Some(passed) = passed {
                    for r in passed {
                        self.rt.late_var(var, tv.clone(), r)
                    }
                }
                if elsewhere {
                    self.rt.produced_var(var)
                }
            }
        }
        if notify == Notify::Roots && !self.event.local_only {
            self.rt.notify_marked_var(var)
        }
    }

    /// Drop a reference `top_id` holds to `id`: one not replayed yet is
    /// cancelled, any other unregistered.
    pub fn unref_var(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.unref_reader(id, reader)
    }

    /// [`Self::unref_var`] for a reader taken earlier.
    pub(crate) fn unref_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.event.learned = true;
        let key = (id, reader);
        // read through the view first: a branch that compiled nothing
        // must not fork its compile view to find nothing pending
        if !self.cx.pending_refs.contains_key(&key) {
            return self.rt.unref_var(id, key.1);
        }
        let n = self.cx.pending_refs.get_mut(&key).expect("checked above");
        *n -= 1;
        if *n == 0 {
            self.cx.pending_refs.remove(&key);
        }
    }

    /// Register now that the node at `top_id` reads `id`: a read the walk
    /// learns at run time.
    pub fn ref_var(&mut self, id: BindId, top_id: ExprId) {
        let reader = self.reader(top_id);
        self.rt.ref_var(id, reader)
    }

    /// [`Self::ref_var`] for a reader taken earlier.
    pub(crate) fn ref_reader(&mut self, id: BindId, reader: prune::Reader) {
        self.rt.ref_var(id, reader)
    }

    /// Deliver `tv` to `id` this cycle in the event alone (its store entry
    /// stands as it is), marking its readers' boundaries.
    pub fn publish(&mut self, id: BindId, tv: TagValue) {
        self.event.variables.insert(id, tv);
        self.rt.mark_readers(id)
    }

    /// [`Self::publish`] unless `id` was delivered this cycle already, when
    /// `tv` comes back.
    pub fn try_publish(&mut self, id: BindId, tv: TagValue) -> Result<(), TagValue> {
        self.event.variables.try_insert(id, tv)?;
        self.rt.mark_readers(id);
        Ok(())
    }

    /// Apply to the runtime what compiling deferred: register every
    /// reference it recorded, then delete what it discarded, so each
    /// discard's unrefs reach the runtime.
    pub fn apply_deferred(&mut self) {
        if !self.cx.pending_joins.is_empty() {
            let cx = &mut *self.cx;
            for (inner, outer) in cx.pending_joins.drain(..) {
                cx.static_callees.join(inner, outer);
            }
        }
        // the registrations below are of the variables the joins name
        self.sync_var_aliases();
        // through `Deref`: a branch view forks no compile for nothing
        if !self.deferred_pending() {
            return;
        }
        self.control.rebuilt();
        // registered first, so each discard's delete reaches the runtime,
        // whether it was registered before this batch or in it
        for ((id, reader), n) in self.cx.pending_refs.drain() {
            for _ in 0..n {
                self.rt.ref_var(id, reader.clone());
            }
        }
        self.shrink_pending_refs();
        self.delete_discarded();
    }

    /// A drain or clear walks the table's whole capacity, so one large
    /// batch (a collection's first slots) must not make every later
    /// small one pay for it.
    fn shrink_pending_refs(&mut self) {
        const KEPT: usize = 64;
        if self.cx.pending_refs.capacity() > KEPT {
            self.cx.pending_refs.shrink_to(KEPT)
        }
    }

    /// Undo what a failed compile deferred: delete what it discarded and
    /// forget the references it recorded.
    pub fn drop_deferred(&mut self) {
        if !self.deferred_pending() {
            return;
        }
        self.cx.pending_joins.clear();
        self.delete_discarded();
        self.cx.pending_refs.clear();
        self.shrink_pending_refs();
    }

    fn delete_discarded(&mut self) {
        for (d, boundary) in mem::take(&mut self.cx.discarded) {
            self.in_boundary(boundary.as_ref(), |ctx| match d {
                Discarded::Node(mut n) => n.delete(ctx),
                Discarded::Apply(mut a) => a.delete(ctx),
                Discarded::Stored(id) => ctx.rt.store_release(&id),
                Discarded::Reader(id, reader) => ctx.unref_reader(id, reader),
            })
        }
    }

    /// Whether a compile deferred something no
    /// [`Self::apply_deferred`] applied.
    pub fn deferred_pending(&self) -> bool {
        !self.cx.pending_refs.is_empty()
            || !self.cx.discarded.is_empty()
            || !self.cx.pending_joins.is_empty()
    }

    /// True once the runtime is stopping (an interrupt, a budget or a
    /// shutdown); loops poll this at their head.
    pub fn interrupted(&self) -> bool {
        self.control.interrupted()
    }

    /// Open the compile frame of a top-level node, a statement's or one
    /// built at runtime outside any statement, before [`check_and_fuse`]:
    /// the previous compile's scratch is dropped.
    pub fn open_compile_frame(&mut self, top_id: ExprId) {
        debug_assert!(
            self.resolution_scratch_is_empty(),
            "a top-level compile opened over another's resolution scratch"
        );
        self.attr_census.lock().clear();
        self.attr_dispatched.lock().clear();
        self.attr_absorbed.lock().clear();
        self.pending_imports.clear();
        self.pending_names.clear();
        self.fusion.top_id = Some(top_id);
    }

    /// The scratch a definition's check pushes and pops: empty between
    /// top-level compiles.
    fn resolution_scratch_is_empty(&self) -> bool {
        self.def_gate_depth == 0
            && self.rec_defs.is_empty()
            && self.def_gate_params.is_empty()
            && self.instance_fn_params.is_empty()
            && self.fn_param_args.is_empty()
            && self.block_typedefs.is_empty()
            && self.resolving_lambdas.lock().0.is_none()
            && self.defaults_in_check.is_empty()
            && self.body.is_none()
    }

    /// Empty what a compile a panic unwound left in the resolution
    /// scratch.
    pub fn clear_resolution_scratch(&mut self) {
        self.def_gate_depth = 0;
        self.rec_defs.clear();
        self.def_gate_params.clear();
        self.instance_fn_params.clear();
        self.fn_param_args.clear();
        self.block_typedefs.clear();
        self.declared_returns.clear();
        self.declared_vals.clear();
        self.boundary = None;
        *self.resolving_lambdas.lock() = Resolving::default();
        self.defaults_in_check.clear();
        self.body = None;
        if !self.control.in_saved() {
            self.joined_log.clear();
        }
    }
    env_restore_methods!();
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CallerKey {
    Source(ExprId),
    Lambda(LambdaId),
}

// CR claude for claude: [perf/medium] The walk forgets each typedef as it leaves it, as
// (rev1228-10) did, so a type whose aliases each name the one below twice is walked once
// per path, and `args_contain_lambda` asks at every nested higher-order call. Under
// --no-fusion, five events over a 20 deep alias retire 80 G instructions, 20.8 G at 18
// deep, against 0.9 G on 02006be5a and b30e3195f. Whether a definition holds a function
// is a fact of its body as written, an argument's a fact of the argument: walk the
// arguments, and each body once, instead of its expansion. A phantom argument then
// answers true, which is the safe side. See (rev1228-32), the caller. probe:
// design/review-2026-12-26/repro/fix27-e-04-nested-hof-argument-type-walk.gx
// (fix27-e-04)
/// Whether values of type `t` may hold a function (directly or inside data).
fn type_may_hold_fn(env: &Env, t: &Type) -> bool {
    struct Seen {
        defs: LPooled<AHashSet<TypeDefId>>,
        abstracts: LPooled<IntSet<AbstractId>>,
        active_vars: LPooled<IntSet<usize>>,
        memo_vars: LPooled<IntMap<usize, bool>>,
    }
    fn visit_var_bounds(
        env: &Env,
        addr: usize,
        bounds: &[Type],
        seen: &mut Seen,
    ) -> (bool, bool) {
        if let Some(&res) = seen.memo_vars.get(&addr) {
            return (res, false);
        }
        if !seen.active_vars.insert(addr) {
            return (true, true);
        }
        let mut cyc = false;
        let mut res = true;
        for b in bounds {
            let (h, c) = go(env, b, seen);
            cyc |= c;
            if !h {
                res = false;
                break;
            }
        }
        seen.active_vars.remove(&addr);
        if !cyc {
            seen.memo_vars.insert(addr, res);
        }
        (res, cyc)
    }
    fn go(env: &Env, t: &Type, seen: &mut Seen) -> (bool, bool) {
        ensure_sufficient(|| match t {
            Type::Bottom
            | Type::Primitive(_)
            | Type::Bound(
                Bound::Data
                | Bound::OneNumber
                | Bound::Ordered
                | Bound::PackData
                | Bound::JsonData
                | Bound::TomlData,
            ) => (false, false),
            Type::Fn(_)
            | Type::Any
            | Type::Hole
            | Type::Param(_)
            | Type::Local(_)
            | Type::Bound(
                Bound::Function
                | Bound::Concrete
                | Bound::Singleton
                | Bound::NoError
                | Bound::Discernible,
            ) => (true, false),
            Type::Settled(s) => go(env, &s.typ, seen),
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(&res) = seen.memo_vars.get(&addr) {
                    return (res, false);
                }
                if !seen.active_vars.insert(addr) {
                    return (false, true);
                }
                let (res, cyc) = t.with_deref(|inner| match inner {
                    Some(inner) => go(env, inner, seen),
                    None => (true, false),
                });
                seen.active_vars.remove(&addr);
                if !cyc {
                    seen.memo_vars.insert(addr, res);
                }
                (res, cyc)
            }
            Type::Rigid(r) => visit_var_bounds(env, r.slot_addr(), &r.bounds(), seen),
            Type::Scheme(s) => visit_var_bounds(env, s.slot_addr(), &s.bounds(), seen),
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((id, expanded)) => {
                    if !seen.defs.insert(id) {
                        return (false, true);
                    }
                    let res = go(env, &expanded, seen);
                    seen.defs.remove(&id);
                    res
                }
                None => (false, false),
            },
            Type::Abstract { id, params } => match env.abstract_reps.get(id) {
                Some(rep) => {
                    if !seen.abstracts.insert(*id) {
                        return (false, true);
                    }
                    let res = if rep.params.is_empty() {
                        go(env, &rep.rep, seen)
                    } else {
                        let inst = rep.instantiate_with(params);
                        go(env, &inst, seen)
                    };
                    seen.abstracts.remove(id);
                    res
                }
                None => {
                    let mut cyc = false;
                    for p in params.iter() {
                        let (h, c) = go(env, p, seen);
                        cyc |= c;
                        if h {
                            return (true, cyc);
                        }
                    }
                    (false, cyc)
                }
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => go(env, &filled, seen),
                None => {
                    let (h0, c0) = go(env, c, seen);
                    if h0 {
                        (true, c0)
                    } else {
                        let (h1, c1) = go(env, a, seen);
                        (h1, c0 | c1)
                    }
                }
            },
            Type::Array(inner)
            | Type::List(inner)
            | Type::ByRef(_, inner)
            | Type::Error(inner) => go(env, inner, seen),
            Type::Map(m) => {
                let (h0, c0) = go(env, &m.key, seen);
                if h0 {
                    (true, c0)
                } else {
                    let (h1, c1) = go(env, &m.value, seen);
                    (h1, c0 | c1)
                }
            }
            Type::Tuple(ts) | Type::Set(ts) | Type::Variant(_, ts, _) => {
                let mut cyc = false;
                for t in ts.iter() {
                    let (h, c) = go(env, t, seen);
                    cyc |= c;
                    if h {
                        return (true, cyc);
                    }
                }
                (false, cyc)
            }
            Type::Struct(fs) => {
                let mut cyc = false;
                for (_, t, _) in fs.iter() {
                    let (h, c) = go(env, t, seen);
                    cyc |= c;
                    if h {
                        return (true, cyc);
                    }
                }
                (false, cyc)
            }
        })
    }
    let mut seen = Seen {
        defs: LPooled::take(),
        abstracts: LPooled::take(),
        active_vars: LPooled::take(),
        memo_vars: LPooled::take(),
    };
    go(env, t, &mut seen).0
}
