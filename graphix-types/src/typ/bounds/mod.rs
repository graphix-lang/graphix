//! Inference by bounds. While a definition is checked no variable is
//! bound: what flows into a variable is a lower bound of its cell, what a
//! use demands of it an upper bound (a constraint), and each new bound is
//! met with the bounds already on the other side, so the bounds are always
//! consistent with each other.

use crate::{
    BindId, SourcePosition, TypSlice,
    env::{Env, TraitMethodRef},
    expr::{At, Expr, ModPath, Origin},
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, DefaultType, FnType, Mutability, NodeKey, PinnedKeySet,
        PinnedNodeMap, PinnedNodeSet, RewriteMemo, RigidGroupId, RigidId, RigidRef,
        SchemeGraph, SchemeGraphId, SchemeRemapMap, TVar, Type, cell_hash, node_hash,
        setops::strictly_identical,
        tvar::{
            CellScope, ForeignWrite, InferCell, Level, ShortName,
            arena::{self, FrameGuard},
            bind_epoch, printed_rigid_name,
        },
    },
};
use ahash::{AHashMap, AHashSet, AHasher};
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    fmt,
    hash::{Hash, Hasher},
    ops::ControlFlow,
    sync::{LazyLock, OnceLock},
};
use triomphe::Arc;

mod contract;
mod copy;
mod fix;
mod generalize;
mod image;
mod relate;
mod select;
#[cfg(test)]
mod test;
mod uses;

pub use super::tvar::arena::{attach, detached};
pub(crate) use copy::holds_unowned;
pub use copy::{
    instance, instance_of_owned, instantiate, instantiate_through,
    instantiate_through_with, specialize, specialize_with, undecided_owned,
};
pub use fix::{lookup_key_compared, settle_left};
pub(in crate::typ) use generalize::{
    for_each_seal_edge, negative_cells as negative_cells_of, negative_cells_seen,
};
pub(super) use relate::match_head;
pub use relate::{
    bind_default, bounded_by_names, fits, match_head_concrete, method_typing, unifies,
};
pub use select::{Arm, Pat, Template, admitted};
pub use uses::{
    Taken, check_open_member_no_error, raised_payload, strip, strip_payloads, strippable,
    strips_errors, strips_nothing,
};

thread_local! {
    /// The solver of the check this thread is running, where the check is
    /// by bounds.
    static ACTIVE: RefCell<Option<Solving>> = const { RefCell::new(None) };
    /// How many cells the old relation has bound since [`begin`]: under a
    /// check by bounds each is a node not yet asking the solver.
    static BOUND_BY_OLD: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
    /// Optional deterministic solver step counter enabled by scaling tests.
    static SOLVER_STEPS: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
    /// Where the expression being checked is written ([`Site`]).
    static SITE: RefCell<Option<Made>> = const { RefCell::new(None) };
    /// Whether [`BOUND_BY_OLD`] counts for a build ([`Build`]) or a check.
    static BUILDING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Cell addresses that an enclosing [`unifies`] defaulted to `Bottom`
    /// only because they were unconstrained open placeholders.
    static UNIFYING_OPEN: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
}

/// Whether an enclosing [`unifies`] probe is judging with defaulted-open
/// placeholder cells (so [`crate::typ::sub::identity`] hashes them under a
/// fixed marker instead of their settled `⊥` binding).
#[inline]
pub(in crate::typ) fn in_unifying_open() -> bool {
    UNIFYING_OPEN.with_borrow(|v| !v.is_empty())
}

#[inline]
pub(in crate::typ) fn unifying_open_has(addr: usize) -> bool {
    UNIFYING_OPEN.with_borrow(|v| v.contains(&addr))
}

pub(super) struct UnifyingOpenGuard(usize);

impl UnifyingOpenGuard {
    pub(super) fn enter() -> Self {
        Self(UNIFYING_OPEN.with_borrow(Vec::len))
    }

    pub(super) fn push_one(addr: usize) {
        UNIFYING_OPEN.with_borrow_mut(|v| {
            if !v.contains(&addr) {
                v.push(addr);
            }
        });
    }
}

impl Drop for UnifyingOpenGuard {
    fn drop(&mut self) {
        UNIFYING_OPEN.with_borrow_mut(|v| v.truncate(self.0));
    }
}

/// Start counting solver list/contraction steps on this thread.
pub fn begin_step_count() {
    SOLVER_STEPS.set(Some(0));
}

/// Stop counting solver steps on this thread and return the count.
pub fn end_step_count() -> usize {
    SOLVER_STEPS.take().unwrap_or(0)
}

/// Whether a cell arena is active on this thread (`Check`, `in_task`, or `scoped`).
#[inline]
pub fn arena_active() -> bool {
    arena::active()
}

/// Run `f` with a scoped temporary cell arena active on this thread (enclosing
/// arenas are read-only while `f` runs).
pub fn scoped<T>(f: impl FnOnce() -> T) -> T {
    let _g = FrameGuard::enter(true);
    f()
}

/// Freeze any lazy `TypeMismatch` in `e`'s error chain while the cell arena is
/// still live so `Display` never reads a dropped arena.
pub fn freeze_err(e: &anyhow::Error) {
    for cause in e.chain() {
        if let Some(m) = cause.downcast_ref::<super::TypeMismatch>() {
            m.freeze();
        }
    }
}

/// The old relation is binding a cell: counted under a check by bounds,
/// and traced where `GRAPHIX_BOUNDS_AUDIT` asks.
pub(crate) fn old_binding(of: &TVar, to: &Type) {
    if let Some(n) = BOUND_BY_OLD.get() {
        BOUND_BY_OLD.set(Some(n + 1));
        if std::env::var_os("GRAPHIX_BOUNDS_AUDIT").is_some_and(|v| v != "count") {
            let phase = if BUILDING.get() { "build" } else { "check" };
            eprintln!(
                "bounds audit: the old relation binds ({phase}) '{} to {to}\n{}",
                of.name,
                std::backtrace::Backtrace::force_capture()
            )
        }
    }
}

/// Whether `t` is a cell a check by bounds left open: a scheme's variable.
pub(crate) fn made(t: &Type) -> bool {
    match t {
        Type::TVar(tv) => tv.peek(|c| {
            c.binding.is_none() && c.solving.as_ref().is_some_and(|k| !k.only_from())
        }),
        Type::Scheme(sr) => sr.is_solver_made(),
        _ => false,
    }
}

/// Begin a check by bounds on this thread: until [`end`], what a node
/// asks of two types ([`Type::check_contains`], [`Type::contains`]) is
/// asked of the solver.
pub fn begin() {
    begin_with(true);
}

fn begin_with(check_defaulted_labels: bool) {
    ACTIVE.set(Some(Solving {
        places: true,
        check_defaulted_labels,
        ..Solving::default()
    }));
    if !BUILDING.get() {
        BOUND_BY_OLD.set(Some(0))
    }
}

/// A check by bounds from its input's compile on: one [`begin`]s where
/// none is running, and is [`abandon`]ed when this drops unless [`end`]
/// ended it.
pub struct Check {
    began: bool,
    _arena: Option<FrameGuard>,
}

impl Check {
    pub fn begin() -> Self {
        Self::begin_inner(true)
    }

    /// Begin a build/elaboration check over already-checked types: when no
    /// check is active, starts one with `check_defaulted_labels: false` so
    /// already-checked defaulted-label function types (such as a callback's
    /// `throws` or a core trait hook's arguments) are not re-rejected as
    /// user-written higher-order optional-default types. When a check is
    /// already active, joins it unchanged.
    pub fn begin_elaboration() -> Self {
        Self::begin_inner(false)
    }

    fn begin_inner(check_defaulted_labels: bool) -> Self {
        let begins = !active();
        let arena = (begins && !arena::active()).then(|| FrameGuard::enter(false));
        if begins {
            begin_with(check_defaulted_labels)
        }
        Check { began: begins, _arena: arena }
    }

    /// Whether this began the check, rather than joining one running.
    pub fn began(&self) -> bool {
        self.began
    }

    /// [`end`] the check this began, if it began one. The arena stays alive
    /// until `self` drops so the caller can zonk after `end`.
    pub fn end(&mut self, env: &Env) -> Result<()> {
        match std::mem::take(&mut self.began) {
            true => end(env).inspect_err(freeze_err),
            false => Ok(()),
        }
    }
}

impl Drop for Check {
    fn drop(&mut self) {
        if self.began {
            abandon()
        }
    }
}

/// Whether a check by bounds is running on this thread.
pub fn active() -> bool {
    BOUND_BY_OLD.get().is_some()
}

/// End the check [`begin`] began: fix every cell it left open.
pub fn end(env: &Env) -> Result<()> {
    let old = match BUILDING.get() {
        true => BOUND_BY_OLD.get(),
        false => BOUND_BY_OLD.take(),
    };
    match ACTIVE.take() {
        Some(mut solving) => {
            if std::env::var_os("GRAPHIX_BOUNDS_AUDIT").is_some() {
                eprintln!(
                    "bounds audit: {} cells met, {} bound by the old relation",
                    solving.cells.len(),
                    old.unwrap_or(0)
                )
            }
            let finished = solving.finish(env);
            solving.release();
            finished
        }
        None => Ok(()),
    }
}

/// Give up what a check learned of the cell `v`, which it decided: the
/// cell is its binding from here on, which its lower and learned upper
/// bounds and what the solver kept of it only led to. What it declares
/// stays with it.
fn release(v: &TVar) {
    let held = v.try_write(|c| {
        let lower = std::mem::take(&mut c.lower);
        let learned: SmallVec<[Type; 1]> = c.above.upper().into();
        let declared: SmallVec<[Type; 1]> = c.above.declared().into();
        c.above.set(declared, []);
        (c.solving.take(), lower, learned)
    });
    drop(held)
}

/// Drop the check [`begin`] began, a refusal having ended it.
pub fn abandon() {
    ACTIVE.take();
    if !BUILDING.get() {
        BOUND_BY_OLD.take();
    }
}

/// The build after a check by bounds, from typecheck1 on: a cell the old
/// relation binds there is the build typing a node for itself, counted
/// (and traced) where `GRAPHIX_BOUNDS_AUDIT` asks.
pub struct Build(bool);

impl Build {
    pub fn begin() -> Self {
        let audit = std::env::var_os("GRAPHIX_BOUNDS_AUDIT").is_some()
            && BOUND_BY_OLD.get().is_none();
        if audit {
            BOUND_BY_OLD.set(Some(0));
            BUILDING.set(true)
        }
        Build(audit)
    }
}

impl Drop for Build {
    fn drop(&mut self) {
        if self.0 {
            BUILDING.set(false);
            let n = BOUND_BY_OLD.take().unwrap_or(0);
            eprintln!("bounds audit: the build bound {n} cells by the old relation")
        }
    }
}

/// `f` over this thread's solver; none where no check by bounds is
/// running, or where the solver itself is asking, of two decided types.
pub fn with<T>(f: impl FnOnce(&mut Solving) -> T) -> Option<T> {
    let mut solving = ACTIVE.take()?;
    let r = f(&mut solving);
    ACTIVE.set(Some(solving));
    Some(r)
}

/// Check a closed typedef parameter argument against a data-format bound
/// (`PackData`, `JsonData`, `TomlData`) when inside the solver, preserving
/// the parameter's name in diagnostics and returning a plain error in probes.
pub(crate) fn check_typedef_data_bound(
    env: &Env,
    param: &ArcStr,
    bound: &Type,
    arg: &Type,
) -> Option<Result<()>> {
    with(|s| {
        if s.attempts > 0 {
            if super::sub::holds(env, bound, arg)? {
                Ok(())
            } else {
                anyhow::bail!("{arg} must be {bound} here")
            }
        } else {
            s.hold(env, param, std::slice::from_ref(bound), arg)
        }
    })
}

/// The solver and cell scopes of a module's check under a check by bounds
/// ([`in_task`], [`in_module_task`]), for the enclosing check to [`absorb`].
pub struct Tasked {
    solving: Solving,
    scopes: SmallVec<[CellScope; 1]>,
    bound_by_old: Option<usize>,
}

/// Whether a check by bounds is running on this thread with its solver.
pub fn checking() -> bool {
    ACTIVE.with_borrow(Option::is_some)
}

struct SolvingAside(Option<Solving>, Option<usize>, bool);

impl Drop for SolvingAside {
    fn drop(&mut self) {
        ACTIVE.set(self.0.take());
        BOUND_BY_OLD.set(self.1.take());
        BUILDING.set(self.2)
    }
}

/// Run `f`, a parallel check task, with a solver and cell scope of its own,
/// where `by_bounds` says a check by bounds runs around it; what this thread
/// runs is set aside meanwhile.
pub fn in_task<T>(by_bounds: bool, f: impl FnOnce() -> T) -> (T, Option<Tasked>) {
    if !by_bounds {
        return (f(), None);
    }
    let aside = SolvingAside(ACTIVE.take(), BOUND_BY_OLD.take(), BUILDING.replace(false));
    begin();
    let (r, scopes, _) = arena::in_store(SmallVec::new(), false, f);
    let solving = ACTIVE.take().unwrap_or_default();
    let tasked = Tasked { solving, scopes, bound_by_old: BOUND_BY_OLD.take() };
    drop(aside);
    (r, Some(tasked))
}

/// Run `f`, a static module body's check, owning `scope` (or a fresh one)
/// with foreign-write recording enabled against enclosing cells. Freezes any
/// error before leaving the scope.
pub fn in_module_task<T>(
    by_bounds: bool,
    scope: Option<CellScope>,
    f: impl FnOnce() -> Result<T>,
) -> (Result<T>, SmallVec<[ForeignWrite; 4]>, Option<Tasked>) {
    let mut owned: SmallVec<[CellScope; 1]> = SmallVec::new();
    owned.push(scope.unwrap_or_else(CellScope::new));
    let aside = by_bounds.then(|| {
        SolvingAside(ACTIVE.take(), BOUND_BY_OLD.take(), BUILDING.replace(false))
    });
    if by_bounds {
        begin();
    }
    let (res, out_owned, foreign) =
        arena::in_store(owned, true, || f().inspect_err(freeze_err));
    let tasked = if by_bounds {
        let solving = ACTIVE.take().unwrap_or_default();
        Some(Tasked { solving, scopes: out_owned, bound_by_old: BOUND_BY_OLD.take() })
    } else {
        arena::absorb(out_owned);
        None
    };
    drop(aside);
    (res, foreign, tasked)
}

/// The check this thread runs takes in the solver and cell scopes of a
/// module's check ([`in_task`], [`in_module_task`]).
pub fn absorb(task: Tasked) {
    if let (Some(n), Some(m)) = (BOUND_BY_OLD.get(), task.bound_by_old) {
        BOUND_BY_OLD.set(Some(n + m))
    }
    arena::absorb(task.scopes);
    with(|s| s.absorb(task.solving));
}

/// What the solver keeps of an open cell beside its bounds.
#[derive(Debug, Default, Clone)]
pub struct Known {
    /// The cells at this one's depth that flow into it. What flows into
    /// them is passed on as it arrives, so this is a record for fixing.
    pub(crate) feeders: SmallVec<[TVar; 1]>,
    /// For a declared variable: the cells outside its definition that its
    /// values flow into. Each instance's type for it flows there.
    pub(crate) sinks: SmallVec<[TVar; 1]>,
    /// Every cell a value may reach this one from, however the flow was
    /// made: a cell flowing in at any depth, a twin it was extruded to or
    /// from, a cell whose use produces into it (a select's scrutinee for
    /// its binds). What could ever reach a cell is read here alone.
    pub(crate) from: SmallVec<[TVar; 1]>,
    /// Populated once `from` grows past 15 entries so membership checks stay O(1).
    from_addrs: Option<Box<AHashSet<usize>>>,
    /// A scheme's variable: each use of the scheme takes a copy, and
    /// nothing fixes it.
    pub(crate) quantified: bool,
    /// Decided by what is demanded of it, nothing having flowed in: as a
    /// lower bound of another cell it says nothing.
    pub(crate) demanded: bool,
    /// A call made gives a value of this type: an operation that reads
    /// the type to know what to make will read it.
    pub(crate) made: bool,
    /// An instance's copy of a scheme's variable. Where nothing flows into
    /// it and no value meets all that is demanded of it, it is no type:
    /// no use of the instance gives it a value.
    pub(crate) copied: bool,
    /// The check that bounded it has it in its list.
    pub(crate) listed: bool,
    /// The uses waiting on what flows into the cell, whether each has met a
    /// value, and where the use was written.
    pub(crate) uses: SmallVec<[(Use, bool, Option<Made>); 1]>,
    /// For a scheme's variable: what its definition left to each
    /// instance, which a use of the scheme takes a copy of with the cell.
    pub(crate) left: SmallVec<[Left; 0]>,
}

impl Known {
    fn has_from(&self, addr: usize) -> bool {
        match &self.from_addrs {
            Some(set) => set.contains(&addr),
            None => self.from.iter().any(|u| u.cell_addr() == addr),
        }
    }

    fn push_from(&mut self, u: TVar) {
        if let Some(set) = &mut self.from_addrs {
            set.insert(u.cell_addr());
        } else if self.from.len() >= 15 {
            let mut set: AHashSet<usize> =
                self.from.iter().map(|x| x.cell_addr()).collect();
            set.insert(u.cell_addr());
            self.from_addrs = Some(Box::new(set));
        }
        self.from.push(u);
    }

    fn set_from(&mut self, from: impl IntoIterator<Item = TVar>) {
        self.from.clear();
        self.from_addrs = None;
        from.into_iter().for_each(|u| self.push_from(u))
    }

    fn pop_from(&mut self) {
        if let Some(u) = self.from.pop()
            && let Some(set) = &mut self.from_addrs
        {
            set.remove(&u.cell_addr());
        }
    }

    /// Whether this records nothing but the cells flowing in: a cell the
    /// solver only saw a flow reach, no cell of a check's.
    pub(in crate::typ) fn only_from(&self) -> bool {
        let Known {
            feeders,
            sinks,
            from: _,
            from_addrs: _,
            quantified,
            demanded,
            made,
            copied,
            listed,
            uses,
            left,
        } = self;
        feeders.is_empty()
            && sinks.is_empty()
            && !quantified
            && !demanded
            && !made
            && !copied
            && !listed
            && uses.is_empty()
            && left.is_empty()
    }
}

impl Left {
    /// The cells the check left names.
    fn cells(&self, out: &mut SmallVec<[TVar; 4]>) {
        match self {
            Left::Held(p) => {
                cells_of(&p.0, true, out);
                cells_of(&p.1, true, out)
            }
            Left::Compared(p) => {
                cells_of(&p.0, true, out);
                cells_of(&p.1, true, out)
            }
            Left::Asked(a) => cells_of(&a.0, true, out),
            Left::Single(u) => out.push(u.clone()),
            Left::Waiting(of, w) => {
                of.cells(out);
                cells_of(w, true, out)
            }
        }
    }

    /// Whether the two are one check left to an instance. Each cell of a
    /// scheme the check reaches lists it, and a restored image gives each
    /// list its own copy: the same types over the same cells are it.
    pub(in crate::typ) fn same(&self, other: &Self) -> bool {
        let id = strictly_identical;
        match (self, other) {
            (Left::Held(p), Left::Held(q)) => {
                Arc::ptr_eq(p, q) || (id(&p.0, &q.0) && id(&p.1, &q.1))
            }
            (Left::Compared(p), Left::Compared(q)) => {
                Arc::ptr_eq(p, q) || (id(&p.0, &q.0) && id(&p.1, &q.1) && p.2 == q.2)
            }
            (Left::Asked(p), Left::Asked(q)) => {
                let same = |(a, b)| id(a, b);
                Arc::ptr_eq(p, q)
                    || (id(&p.0, &q.0)
                        && p.2 == q.2
                        && p.1.len() == q.1.len()
                        && p.1.iter().zip(q.1.iter()).all(same))
            }
            (Left::Single(u), Left::Single(w)) => u.same_cell(w),
            (Left::Waiting(s, u), Left::Waiting(t, w)) => {
                (Arc::ptr_eq(s, t) || s.same_select(t)) && id(u, w)
            }
            _ => false,
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) struct Asked(pub Type, pub SmallVec<[Type; 1]>, pub ArcStr);

/// A check a generic definition could not finish, because the types its
/// instances give its variables decide it.
#[derive(Debug, Clone)]
pub(crate) enum Left {
    /// A type below a union more than one of whose members could take
    /// it.
    Held(Arc<(Type, Type)>),
    /// A cell inside the definition that takes more than one value, and
    /// must be of one type in each instance.
    Single(TVar),
    /// A select waiting on a type.
    Waiting(Arc<Template>, Type),
    /// The operands of a comparison, one of whose types must hold the
    /// other's, and whether it is an ordering.
    Compared(Arc<(Type, Type, bool)>),
    /// A type one of the definition's cells was fixed to, the predicates
    /// that cell carries and its name: they hold of what the type is in
    /// each instance.
    Asked(Arc<Asked>),
}

/// A call's argument: its label, if it is passed by one, and its type.
pub type Arg = (Option<ArcStr>, Type);

/// A use that needs the shape of what it is given: it is applied to each
/// decided type that flows into the cell it waits on, as that type
/// arrives.
#[derive(Debug, Clone)]
pub enum Use {
    /// A read of the field, which goes to `out`.
    Field { field: ArcStr, out: Type, write: bool },
    /// A read of a tuple's element, or of a payload: an error's, or an
    /// abstract type's where its definition is visible from `from`.
    Index { i: usize, out: Type, write: bool, from: ModPath },
    /// A read of an element by its position: an array's element, or a
    /// byte of `bytes`.
    Element { out: Type },
    /// A call with `args`, whose result goes to `out` and what it raises
    /// to `throws`.
    Call { args: SmallVec<[Arg; 4]>, out: Type, throws: Type },
    /// A struct update: `out` takes the struct with each of `fields` at
    /// its new type.
    With { fields: SmallVec<[(ArcStr, Type); 2]>, out: Type },
    /// A write through a reference: `value` goes to what each writable
    /// reference reaching the cell refers to.
    Write { value: Type },
    /// The scrutinee of a select ([`Solving::select`]).
    Select(usize),
    /// [`Use::Select`] as a cell keeps it: with the select as written,
    /// which a later copy of the cell is routed down a copy of.
    Routed(usize, Arc<Template>),
    /// The receiver of a call of a method whose type the receiver's
    /// decides (a trait whose `self` is a constructor): `typings` is the
    /// method as each implementation types it, a scheme each; the call
    /// takes the first whose `receiver`th positional parameter takes the
    /// receiver, which is the `at`th of `args`. What the method raises
    /// goes to `throws`, and the typing's cells are made at `level`.
    Method {
        method: TraitMethodRef,
        name: ArcStr,
        typings: TypSlice<Type>,
        receiver: usize,
        at: usize,
        args: SmallVec<[Arg; 4]>,
        out: Type,
        throws: Type,
        level: Level,
    },
}

impl Use {
    fn needs(&self) -> &'static str {
        match self {
            Use::Field { .. } => "reading a struct",
            Use::Index { .. } => "reading a tuple",
            Use::Element { .. } => "indexing an array",
            Use::Call { .. } => "reading a fn",
            Use::With { .. } => "updating a struct",
            Use::Write { .. } => "writing through a reference",
            Use::Select(_) | Use::Routed(..) => "a select",
            Use::Method { .. } => "calling a method",
        }
    }

    /// The types the use holds, each through `f`.
    fn map(&self, f: &mut impl FnMut(&Type) -> Type) -> Use {
        match self {
            Use::Field { field, out, write } => {
                Use::Field { field: field.clone(), out: f(out), write: *write }
            }
            Use::Index { i, out, write, from } => {
                Use::Index { i: *i, out: f(out), write: *write, from: from.clone() }
            }
            Use::Element { out } => Use::Element { out: f(out) },
            Use::Call { args, out, throws } => Use::Call {
                args: args.iter().map(|(l, t)| (l.clone(), f(t))).collect(),
                out: f(out),
                throws: f(throws),
            },
            Use::With { fields, out } => Use::With {
                fields: fields.iter().map(|(n, t)| (n.clone(), f(t))).collect(),
                out: f(out),
            },
            Use::Write { value } => Use::Write { value: f(value) },
            Use::Select(id) => Use::Select(*id),
            Use::Routed(id, of) => Use::Routed(*id, of.clone()),
            Use::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args,
                out,
                throws,
                level,
            } => Use::Method {
                method: *method,
                name: name.clone(),
                typings: typings.clone(),
                receiver: *receiver,
                at: *at,
                args: args.iter().map(|(l, t)| (l.clone(), f(t))).collect(),
                out: f(out),
                throws: f(throws),
                level: *level,
            },
        }
    }

    pub(in crate::typ) fn each(&self, f: &mut impl FnMut(&Type)) {
        match self {
            Use::Field { out, .. }
            | Use::Index { out, .. }
            | Use::Element { out }
            | Use::Write { value: out } => f(out),
            Use::With { fields, out } => {
                f(out);
                fields.iter().for_each(|(_, t)| f(t))
            }
            Use::Select(_) | Use::Routed(..) => (),
            Use::Call { args, out, throws } | Use::Method { args, out, throws, .. } => {
                f(out);
                f(throws);
                args.iter().for_each(|(_, t)| f(t))
            }
        }
    }
}

/// A pair [`Solving::unfolded`] relates, with the definition each side
/// names: two sides naming two definitions are two types, told apart
/// without a walk.
struct Unfold {
    a: Type,
    b: Type,
    defs: (Option<super::TypeDefId>, Option<super::TypeDefId>),
    /// The print of each side, of a pair met among more than a few.
    prints: Option<(Print, Print)>,
}

impl Unfold {
    fn new(env: &Env, a: &Type, b: &Type, prints: Option<(Print, Print)>) -> Self {
        let def = |t: &Type| match &shallow(t) {
            Type::Ref(r) => r.resolve_peek(env).map(|d| d.def_key()),
            _ => None,
        };
        Unfold { a: a.clone(), b: b.clone(), defs: (def(a), def(b)), prints }
    }

    fn is(&self, other: &Unfold) -> bool {
        let apart = |x: Option<super::TypeDefId>, y: Option<super::TypeDefId>| matches!((x, y), (Some(x), Some(y)) if x != y);
        let (mine, theirs) = (self.prints.unzip(), other.prints.unzip());
        !apart(self.defs.0, other.defs.0)
            && !apart(self.defs.1, other.defs.1)
            && identical(mine.0, &self.a, theirs.0, &other.a)
            && identical(mine.1, &self.b, theirs.1, &other.b)
    }
}

/// A hash of a type's structure that two strictly identical types share
/// ([`strictly_identical`]: a bound cell is its binding, an open cell its
/// cell) while no binding changes ([`bind_epoch`]).
#[derive(Clone, Copy)]
struct Print {
    hash: u64,
    epoch: u64,
}

/// [`strictly_identical`] of `a` and `b`, whose prints are `pa` and `pb`:
/// two types of two prints of the epoch that stands are two types, told
/// apart without the walk that finds where they differ.
fn identical(pa: Option<Print>, a: &Type, pb: Option<Print>, b: &Type) -> bool {
    let apart = pa.zip(pb).is_some_and(|(x, y)| {
        x.hash != y.hash && x.epoch == y.epoch && x.epoch == bind_epoch()
    });
    debug_assert!(!apart || !strictly_identical(a, b), "two prints of {a} and {b}");
    !apart && strictly_identical(a, b)
}

/// Memoized structural hash consistent with [`strictly_identical`]: two
/// strictly identical types always hash identically while no binding
/// changes (`bind_epoch()`). Returns `None` on a cyclic `TVar` binding.
fn strict_hash_with(
    t: &Type,
    memo: &mut AHashMap<NodeKey, (u64, Type)>,
    active: &mut SmallVec<[usize; 4]>,
) -> Option<u64> {
    strict_hash_in_env(None, t, memo, active)
}

/// Like [`strict_hash_with`], also hashing each `Type::Ref`'s resolved
/// definition (or unresolved name) in `env` at every depth so distinct named
/// aliases do not collide.
fn strict_hash_in(
    env: &Env,
    t: &Type,
    memo: &mut AHashMap<NodeKey, (u64, Type)>,
    active: &mut SmallVec<[usize; 4]>,
) -> Option<u64> {
    strict_hash_in_env(Some(env), t, memo, active)
}

fn strict_hash_in_env(
    env: Option<&Env>,
    t: &Type,
    memo: &mut AHashMap<NodeKey, (u64, Type)>,
    active: &mut SmallVec<[usize; 4]>,
) -> Option<u64> {
    match t {
        Type::TVar(v) => match v.binding() {
            Some(b) => {
                let addr = v.cell_addr();
                let key = (addr, 0);
                if let Some((hash, _)) = memo.get(&key) {
                    return Some(*hash);
                }
                if active.contains(&addr) {
                    return None;
                }
                active.push(addr);
                let h = ensure_sufficient(|| strict_hash_in_env(env, &b, memo, active));
                active.pop();
                if let Some(hash) = h {
                    memo.insert(key, (hash, t.clone()));
                }
                h
            }
            None => Some(cell_hash(v)),
        },
        Type::Settled(s) => {
            let key = (s.addr(), 0);
            if let Some((hash, _)) = memo.get(&key) {
                return Some(*hash);
            }
            let h = ensure_sufficient(|| strict_hash_in_env(env, &s.typ, memo, active));
            if let Some(hash) = h {
                memo.insert(key, (hash, t.clone()));
            }
            h
        }
        Type::Rigid(r) => {
            let mut h = AHasher::default();
            (10u8, r.slot_addr()).hash(&mut h);
            Some(h.finish())
        }
        Type::Scheme(sr) => {
            let mut h = AHasher::default();
            (11u8, sr.slot_addr()).hash(&mut h);
            Some(h.finish())
        }
        Type::Ref(tr) if let Some(env) = env => {
            let key = t.node_key();
            if let Some((hash, _)) = key.and_then(|k| memo.get(&k)) {
                return Some(*hash);
            }
            let mut h = AHasher::default();
            match tr.peek_target(env) {
                crate::typ::Peeked::Def(d) => (4u8, 0u8, d.def_key()).hash(&mut h),
                crate::typ::Peeked::Trait(id) => (4u8, 1u8, id).hash(&mut h),
                crate::typ::Peeked::Dead(id) => (4u8, 2u8, id).hash(&mut h),
                crate::typ::Peeked::Unresolved => {
                    (4u8, 3u8, &tr.scope, &tr.name).hash(&mut h)
                }
            }
            tr.params.len().hash(&mut h);
            for p in tr.params.iter() {
                ensure_sufficient(|| strict_hash_in_env(Some(env), p, memo, active))?
                    .hash(&mut h);
            }
            let hash = h.finish();
            if let Some(k) = key {
                memo.insert(k, (hash, t.clone()));
            }
            Some(hash)
        }
        _ => {
            let key = t.node_key();
            if let Some((hash, _)) = key.and_then(|k| memo.get(&k)) {
                return Some(*hash);
            }
            let mut ok = true;
            let hash = ensure_sufficient(|| {
                node_hash(t, false, false, &mut |part, _| match ok
                    .then(|| strict_hash_in_env(env, part, memo, active))
                    .flatten()
                {
                    Some(h) => h,
                    None => {
                        ok = false;
                        0
                    }
                })
            });
            if !ok {
                return None;
            }
            if let Some(k) = key {
                memo.insert(k, (hash, t.clone()));
            }
            Some(hash)
        }
    }
}

/// The prints of the shared nodes the solver has compared in `epoch`, each
/// node held so its address stays its own.
#[derive(Default)]
struct Prints {
    kept: AHashMap<NodeKey, (u64, Type)>,
    epoch: u64,
}

impl Prints {
    /// How many types a search compares by a walk of each before it takes
    /// their prints.
    const FEW: usize = 8;

    /// The print of `t`; `None` where a cyclic binding was met.
    fn of(&mut self, t: &Type) -> Option<Print> {
        let epoch = bind_epoch();
        if std::mem::replace(&mut self.epoch, epoch) != epoch {
            self.kept.clear()
        }
        let hash = strict_hash_with(t, &mut self.kept, &mut SmallVec::new())?;
        Some(Print { hash, epoch })
    }

    /// Whether `t` is strictly identical to one of `ts`.
    fn among(&mut self, ts: &[Type], t: &Type) -> bool {
        if ts.len() <= Self::FEW {
            return ts.iter().any(|b| strictly_identical(b, t));
        }
        let print = self.of(t);
        ts.iter().any(|b| identical(print, t, self.of(b), b))
    }
}

/// Per-cell hash index over `c.lower` or `c.above.all()` so repeated
/// [`Solving::record`] calls on cells with many bounds stay O(1) amortized.
#[derive(Default)]
struct BoundIndex {
    epoch: u64,
    indexed_len: usize,
    by_hash: LPooled<AHashMap<u64, SmallVec<[usize; 2]>>>,
    unhashed: SmallVec<[usize; 2]>,
}

/// Where a cell was first bounded: the file and place of the expression
/// then being checked.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Made(Arc<Origin>, SourcePosition);

/// `e`, a refusal found with no expression at hand, placed at `made`
/// unless it says where it arose.
fn placed(made: &Option<Made>, e: anyhow::Error) -> anyhow::Error {
    match made {
        Some(Made(ori, pos)) => e.placed(ori, *pos),
        None => e,
    }
}

/// A comparison waiting for its operands' types to be decided
/// ([`Solving::compare`]): whether it is an ordering, and the expression
/// checked when it was asked, the comparison or the use of the generic
/// definition that makes it.
struct Comparison {
    a: Type,
    b: Type,
    ordered: bool,
    made: Option<Made>,
}

/// While this lives, the cells a check first bounds are made at the
/// expression `spec`: a refusal found when one is fixed, where no use is
/// at hand, is placed there.
#[must_use]
pub struct Site(Was);

enum Was {
    At(SourcePosition),
    In(Option<Made>),
}

impl Site {
    pub fn enter(spec: &Expr) -> Self {
        SITE.with_borrow_mut(|site| match site {
            // one file's expressions share its origin
            Some(Made(ori, pos)) if Arc::ptr_eq(ori, &spec.ori) => {
                Site(Was::At(std::mem::replace(pos, spec.pos)))
            }
            site => Site(Was::In(site.replace(Made(spec.ori.clone(), spec.pos)))),
        })
    }

    /// While this lives, the cells a check first bounds are made at no
    /// expression: those of a question asked of two types, whose asker
    /// places the answer.
    fn nowhere() -> Self {
        Site(Was::In(SITE.take()))
    }
}

impl Drop for Site {
    fn drop(&mut self) {
        SITE.with_borrow_mut(|site| match std::mem::replace(&mut self.0, Was::In(None)) {
            Was::At(pos) => {
                if let Some(at) = site {
                    at.1 = pos
                }
            }
            Was::In(was) => *site = was,
        })
    }
}

/// The name of no variable, for a predicate judged of a type alone.
static UNNAMED: ArcStr = arcstr::literal!("_");

/// Where a type-directed cell sat in a call's signature (`Solving::call_at`).
#[derive(Debug, Clone)]
enum CallRole {
    /// Part of a user-defined function's return type.
    UserResult,
    /// Part of a formal parameter (`#label` or name).
    Param(CompactString),
}

/// Snapshot of solver table lengths at the start of a lexical scope or
/// definition check, so closing passes inspect only what was created or
/// touched inside the scope.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ScopeMark {
    pub(super) cells: usize,
    pub(super) held: usize,
    pub(super) strips: usize,
    pub(super) selects: usize,
    pub(super) selects_touched: usize,
    pub(super) compared: usize,
    pub(super) compared_kinds: usize,
    pub(super) asked: usize,
    pub(super) kept: usize,
    pub(super) judged: usize,
    pub(super) singles: usize,
}

/// The relation's own state for one check.
#[derive(Default)]
pub struct Solving {
    prints: Prints,
    /// Per-`(cell_addr, lower)` hash index for cells exceeding `Prints::FEW` bounds.
    bound_index: AHashMap<(usize, bool), BoundIndex>,
    /// The pairs holding a typedef's name that are being related: a pair
    /// met again inside itself holds.
    unfolding: Vec<Unfold>,
    /// The pairs related to their end inside the outermost of those: one
    /// met again has added every bound it adds.
    unfolded: Vec<Unfold>,
    /// How many expansions each `(def_a, def_b)` key pair has performed in the
    /// current outermost [`Self::unfolded`] walk; each pair is capped at
    /// [`WALK_PAIRS`].
    unfold_steps: AHashMap<(Option<super::TypeDefId>, Option<super::TypeDefId>), usize>,
    /// Nesting depth of `relate_sub`; when it returns to 0, `related` clears.
    relate_depth: u32,
    /// `bind_epoch()` when `related` was populated.
    related_epoch: u64,
    /// Composite `(a.part_key(), b.part_key())` pairs that completed eagerly
    /// with `Ok(())` during the current top-level `relate_sub`.
    related: LPooled<AHashSet<(NodeKey, NodeKey)>>,
    /// Undo log of `related` insertions made while `attempts > 0`.
    related_log: LPooled<Vec<(NodeKey, NodeKey)>>,
    /// Pins types whose `NodeKey`s are in `related` so addresses cannot be
    /// reused while `related` is live.
    related_keep: LPooled<Vec<Type>>,
    /// What each cell has had added since the outermost attempt began, in
    /// order, each the last of its list when added: a failed attempt takes
    /// its own back.
    added: Vec<(TVar, Added)>,
    /// How many attempts are in progress.
    attempts: u32,
    /// A type below a union more than one of whose members could take it,
    /// waiting until both are decided.
    /// The third is set where a scheme's variables hold the choice, so
    /// each instance takes a copy.
    held: Vec<(Type, Type, bool)>,
    /// Every cell this check has bounded, in the order first met: a
    /// definition's own are those met since it began.
    cells: Vec<TVar>,
    /// Where each of `cells` was first bounded ([`Site`]), in a check's
    /// own solver (`places`): one that asks a question of two types
    /// stands at no expression.
    made_at: Vec<Option<Made>>,
    /// Signatures called in `call_at` while any type-directed cell exists,
    /// consulted only on a ⊥ type-directed refusal so the error names the
    /// result or parameter to annotate.
    called: Vec<FnType>,
    /// Whether this solver has met any `Concrete` or `Function` bound.
    has_type_directed: bool,
    places: bool,
    /// The cells being fixed, by address.
    fixing: AHashSet<usize>,
    /// Cells inside a generic definition that take more than one value
    /// and whose one type its variables decide: each instance checks a
    /// copy.
    singles: Vec<TVar>,
    selects: Vec<select::Select>,
    /// Existing select ids mutated since check start, so scoped passes see
    /// outer selects touched inside an inner scope without scanning all selects.
    selects_touched: Vec<usize>,
    /// Undo log for mutations to existing `selects` entries during speculative `trying`.
    select_undo: Vec<select::SelectUndo>,
    /// Minimum cell depth owned by the currently executing `fix_scope`.
    fixing_min: u32,
    /// Cells newly quantified by the currently closing `generalize` call,
    /// active during its `fix_scope` so their effective depth stays `fixing_min`.
    closing: Option<LPooled<AHashSet<usize>>>,
    /// Whether `fix_scope` in the currently closing `generalize` touched a closing cell.
    closing_touched: bool,
    /// The operand and the result of each `?` or `$` whose operand is not
    /// decided yet; the third is where the payloads of the errors a `?`
    /// raises go, the fourth records what it was found to take, and the last
    /// the expression checked when it was held.
    strips: Vec<(Type, Type, Option<Type>, Arc<OnceLock<Taken>>, Option<Made>)>,
    /// The copy each part of the scheme an instantiation is copying has
    /// made, by address: a part its type and a cell's bound share is
    /// copied once.
    copied_parts: Option<PinnedNodeMap<Option<Type>>>,
    /// A held choice is being made: a decided member that does not fit is
    /// out.
    resolving: bool,
    /// The scheme's cells the use being made has copied, whose
    /// [`Known::left`] it has still to take.
    copied: Vec<TVar>,
    /// The `SchemeGraph` slots the use being made has instantiated, whose
    /// `SchemeSlot::left` it has still to take.
    copied_schemes: Vec<(Arc<SchemeGraph>, u32)>,
    /// Deferred `from` provenance edges recorded while copying a scheme so
    /// edges targeting cells copied later (e.g. via `Left::Waiting`) are
    /// resolved once `copies` is complete.
    pending_scheme_from: Vec<(Arc<SchemeGraph>, u32, TVar)>,
    pending_var_from: Vec<(TVar, TVar)>,
    /// Nesting depth of argument subtyping inside [`Self::call_at`].
    call_arg_depth: u32,
    /// `(cell_addr, upper_idx)` upper bounds that were recorded while checking
    /// a call argument (`call_arg_depth > 0`) and never also added directly.
    call_upper_bounds: AHashSet<(usize, usize)>,
    /// Undo log for `call_upper_bounds` mutations inside [`Self::trying`]:
    /// `(cell_addr, upper_idx, was_added)`.
    call_upper_bounds_log: Vec<(usize, usize, bool)>,
    /// The copies being made are a scheme's too ([`specialize`]): each is
    /// a variable of the copy, and keeps what the original left to its
    /// instances.
    scheming: bool,
    /// The pairs of typedef names a select's walk is inside.
    walks: std::cell::RefCell<select::Walks>,
    /// How many captures stand over the pattern a select's routing is at.
    captures: std::cell::Cell<u32>,
    /// The twin each cell copied out has at a level, per polarity
    /// ([`Self::extrude`]), with the cell, which it keeps alive; and the
    /// ones made since the outermost attempt began, in order.
    twins: AHashMap<(usize, Polarity, u32), (TVar, Level, TVar)>,
    twinned: Vec<(usize, Polarity, u32)>,
    /// Positive-polarity twin each extruded rigid variable has at a level.
    rigid_twins: LPooled<AHashMap<(RigidId, u32), (Level, TVar)>>,
    rigid_twinned: Vec<(RigidId, u32)>,
    /// Outer receiver cells that values of a rigid variable flow into during
    /// its definition; flushed onto the declared `TVar`'s `Known::sinks` when
    /// the definition closes.
    rigid_sinks: LPooled<AHashMap<RigidId, SmallVec<[TVar; 1]>>>,
    rigid_sinks_log: Vec<RigidId>,
    /// The declared variables being met are a signature others read
    /// ([`fits`]): nothing it does not say holds of them.
    sealed: bool,
    /// The next function relation is a top-level declaration signature (`val`
    /// or direct annotated `let f: fn(...) = ...`), which allows matching
    /// defaulted labels (`?#`). Cleared as soon as relation descends into any
    /// nested type.
    decl_sig: bool,
    /// A variable of a sealed signature whose values a copy out carried to
    /// a cell outside: its callers, reading the signature alone, would not
    /// carry theirs.
    sunk: Option<(RigidRef, TVar)>,
    /// The declared variables whose bounds are being tried for a type the
    /// variable is to fit: one met again among its own bounds adds none.
    through: SmallVec<[usize; 4]>,
    /// An instance's signature is met with its definition's ([`instance`]):
    /// skips `made`/unused-type refusals and resolves any ambiguous union
    /// witness left in `held`.
    deriving: bool,
    /// Refuse passing a function with a defaulted label (`?#`) through a
    /// function type keeping that label optional. Set for user-input checks
    /// ([`Check::begin`], [`fits`]); off for internal structural relations
    /// (`deriving`, `unifying`, `Check::begin_elaboration`, and cycle re-checks
    /// in [`Self::fix`]).
    check_defaulted_labels: bool,
    /// The labels the derived instance's call leaves out, whose defaults it
    /// passes.
    leaves: SmallVec<[ArcStr; 1]>,
    /// The next function relation is the derived instance's signature met
    /// with its definition's: its defaults are what its call passes.
    signature: bool,
    /// The cells fixed that carry a predicate, which is judged of what
    /// the cell holds once every cell is fixed ([`Self::judge`]).
    judged: Vec<TVar>,
    /// The comparisons judged with the fixed cells ([`Self::compare`]).
    compared: Vec<Comparison>,
    /// Deferred kind-compatibility checks for scheme comparisons holding an
    /// unquantified outer cell when the scheme closed.
    compared_kinds: Vec<Comparison>,
    /// A flow left out of a cell's fixing because its source was being
    /// fixed around it: the source and the cell, checked once both are
    /// fixed ([`Self::fix`]).
    cycles: Vec<(TVar, TVar)>,
    /// A cell being fixed and one it flows into, left open when it was
    /// met inside the first's fixing and fixed again once the first is
    /// ([`Self::fix`]).
    after: Vec<(TVar, TVar)>,
    /// What a definition asked of a type its variables decide, which
    /// this instance of it judges: the type, the predicates and the name
    /// of the variable they bound.
    asked: Vec<Arc<Asked>>,
    /// Isolated unification probe ([`unifies`]): skip type-directed `Bottom`
    /// refusals on open cells while still enforcing all predicates and held choices.
    unifying: bool,
    /// Open placeholder cells defaulted to `Bottom` by this [`unifies`] probe
    /// (never forced to `Bottom` by an upper bound); `Concrete` treats them as
    /// still open so literal `Bottom` (e.g. `[]`) is still refused.
    unifying_open: SmallVec<[usize; 4]>,
    /// `(cell_addr, use)` currently being watched (cycle guard for [`Self::apply`]).
    watching: SmallVec<[(usize, Use); 4]>,
    /// Cached whether a typedef's own body contains a defaulted label (`?#`).
    def_default_label: LPooled<AHashMap<super::TypeDefId, bool>>,
    /// Open non-generic cells owned by `let mut` bindings declared in this check.
    mutable_cells: AHashSet<usize>,
    /// For each open non-generic cell recorded in negative position inside a
    /// cell's lower bound, the live owner cells whose `lower` hold it.
    neg_owners: AHashMap<usize, SmallVec<[TVar; 2]>>,
    neg_owners_log: Vec<usize>,
    /// Signature cells belonging to a lambda silently kept monomorphic because
    /// it captured an outer binding whose type was not yet decided.
    mono_captures: AHashMap<usize, MonoCapture>,
    /// Monomorphized capture bindings and how many times each binding was read.
    mono_capture_defs: AHashMap<BindId, MonoCaptureDef>,
    /// Immutable unannotated aliases (`let d2 = dbl`, `let d2 = c ~ dbl`) mapped
    /// to their underlying monomorphized capture binding.
    mono_capture_aliases: AHashMap<BindId, BindId>,
    /// Per-`(Use::With out cell, field-name set)` struct propagation state.
    with_shapes: AHashMap<WithShapeKey, WithShape>,
    /// The records updates made, by node.
    with_made: AHashMap<NodeKey, (RecordKind, Type)>,
    /// Undo log for `with_shapes` and `with_made` during speculative `trying`.
    with_shapes_undo: Vec<WithShapeUndo>,
    /// Writes into cells owned by an enclosing arena ([`Kept`]), replayed at [`absorb`].
    kept: Vec<(TVar, Kept)>,
}

type FieldNames = SmallVec<[ArcStr; 8]>;
type WithShapeKey = (usize, FieldNames);

/// For each field of a record that is a variant, its tag and how many values
/// that holds.
type RecordTags = SmallVec<[Option<(ArcStr, usize)>; 8]>;

/// What an update keeps of the record it reads.
#[derive(Clone)]
struct RecordKind {
    /// The tags of the record the updates started from.
    tags: RecordTags,
    /// It stands for many of that kind.
    joined: bool,
}

/// What one `out` holds of the updated records of one field-name set.
#[derive(Default)]
struct WithShape {
    held: SmallVec<[(RecordKind, Type); 4]>,
    counts: Option<LPooled<AHashMap<RecordTags, usize>>>,
    held_index: Option<WithHeldIndex>,
    /// The record that stands for all `held` of a kind; under no tags, the one
    /// that stands for all.
    joined: SmallVec<[(RecordTags, Type); 1]>,
    joined_all: Option<usize>,
    joined_by: Option<LPooled<AHashMap<RecordTags, usize>>>,
}

struct WithHeldIndex {
    by_hash: LPooled<AHashMap<u64, SmallVec<[usize; 2]>>>,
    memo: LPooled<AHashMap<NodeKey, (u64, Type)>>,
    unhashed: SmallVec<[usize; 2]>,
    epoch: u64,
}

enum WithShapeUndo {
    Held(WithShapeKey, RecordTags, Type),
    Joined(WithShapeKey, Vec<(RecordKind, Type)>),
    Made(NodeKey),
}

struct MonoCaptureDef {
    fn_name: ArcStr,
    cap: CompactString,
    uses: u32,
}

/// Record for an open signature cell of a function kept monomorphic because
/// it captured an outer binding whose type was not yet decided.
struct MonoCapture {
    bind_id: BindId,
    /// Number of lower and upper bounds already on the cell when the function's
    /// body finished checking, before any use of the function.
    lower_at_def: usize,
    upper_at_def: usize,
}

/// A write into a cell that says nothing of what the cell holds: a bound
/// above it, a flow, a use waiting for its values. A module's check keeps
/// one into a cell owned by an enclosing arena for that arena's check to make
/// at the join of the run ([`absorb`]).
enum Kept {
    Upper(Type),
    CallUpper(Type),
    Feeder(TVar),
    Sink(TVar),
    From(TVar),
    Use(Use, bool, Option<Made>),
    /// The use at this index has met a value.
    Met(usize),
    Made,
    Demanded,
}

impl Kept {
    fn make(self, c: &mut InferCell) -> Option<Added> {
        match self {
            Kept::Upper(t) | Kept::CallUpper(t) => {
                c.above.push_upper(t);
                Some(Added::Upper)
            }
            Kept::Feeder(w) => {
                c.solving.get_or_insert_default().feeders.push(w);
                Some(Added::Feeder)
            }
            Kept::Sink(n) => {
                c.solving.get_or_insert_default().sinks.push(n);
                Some(Added::Sink)
            }
            Kept::From(u) => {
                c.solving.get_or_insert_default().push_from(u);
                Some(Added::From)
            }
            Kept::Use(u, met, made) => {
                c.solving.get_or_insert_default().uses.push((u, met, made));
                Some(Added::Use)
            }
            Kept::Met(i) => {
                let k = c.solving.get_or_insert_default();
                let was = std::mem::replace(&mut k.uses[i].1, true);
                (!was).then_some(Added::Met(i))
            }
            Kept::Made => {
                let k = c.solving.get_or_insert_default();
                let was = std::mem::replace(&mut k.made, true);
                (!was).then_some(Added::Made)
            }
            Kept::Demanded => {
                let k = c.solving.get_or_insert_default();
                let was = std::mem::replace(&mut k.demanded, true);
                (!was).then_some(Added::Demanded)
            }
        }
    }
}

/// A kind of use a check may still owe when a definition closes.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Pending {
    Held,
    Select,
    Strip,
}

/// Visited-type set compared by [`strictly_identical`] so distinct open `TVar`s
/// are never equated (unlike `Type::PartialEq`). Uses an inline linear scan for
/// small sets and upgrades to a pooled memoized structural hash index past
/// [`Self::HASH_THRESHOLD`] entries.
pub(crate) struct TypeSeen {
    items: SmallVec<[Type; 4]>,
    index: Option<LPooled<AHashMap<u64, SmallVec<[usize; 2]>>>>,
    memo: Option<LPooled<AHashMap<NodeKey, (u64, Type)>>>,
    unhashed: SmallVec<[usize; 2]>,
    epoch: u64,
}

impl TypeSeen {
    const HASH_THRESHOLD: usize = 4;

    pub(crate) fn new() -> Self {
        TypeSeen {
            items: SmallVec::new(),
            index: None,
            memo: None,
            unhashed: SmallVec::new(),
            epoch: 0,
        }
    }

    pub(crate) fn as_slice(&self) -> &[Type] {
        &self.items
    }

    fn rebuild_index(&mut self, epoch: u64) {
        let map = self.index.get_or_insert_with(LPooled::take);
        map.clear();
        let memo = self.memo.get_or_insert_with(LPooled::take);
        memo.clear();
        self.unhashed.clear();
        self.epoch = epoch;
        let mut active = SmallVec::new();
        for (i, item) in self.items.iter().enumerate() {
            match strict_hash_with(item, memo, &mut active) {
                Some(h) => map.entry(h).or_default().push(i),
                None => self.unhashed.push(i),
            }
        }
    }

    fn ensure_epoch(&mut self) {
        let epoch = bind_epoch();
        if self.epoch != epoch {
            self.rebuild_index(epoch);
        }
    }

    pub(crate) fn insert(&mut self, t: Type) -> bool {
        if self.index.is_none() {
            if self.items.iter().any(|s| strictly_identical(s, &t)) {
                return false;
            }
            self.items.push(t);
            if self.items.len() > Self::HASH_THRESHOLD {
                self.rebuild_index(bind_epoch());
            }
            return true;
        }
        self.ensure_epoch();
        let hash =
            strict_hash_with(&t, self.memo.as_mut().unwrap(), &mut SmallVec::new());
        let map = self.index.as_mut().unwrap();
        let dup = match hash {
            Some(h) => {
                map.get(&h).is_some_and(|bucket| {
                    bucket.iter().any(|&i| strictly_identical(&self.items[i], &t))
                }) || self
                    .unhashed
                    .iter()
                    .any(|&i| strictly_identical(&self.items[i], &t))
            }
            None => self.items.iter().any(|s| strictly_identical(s, &t)),
        };
        if dup {
            return false;
        }
        let idx = self.items.len();
        match hash {
            Some(h) => map.entry(h).or_default().push(idx),
            None => self.unhashed.push(idx),
        }
        self.items.push(t);
        true
    }

    fn extend(&mut self, ts: impl IntoIterator<Item = Type>) {
        for t in ts {
            self.insert(t);
        }
    }

    pub(crate) fn contains(&mut self, t: &Type) -> bool {
        if self.index.is_none() {
            return self.items.iter().any(|s| strictly_identical(s, t));
        }
        self.ensure_epoch();
        let hash = strict_hash_with(t, self.memo.as_mut().unwrap(), &mut SmallVec::new());
        let map = self.index.as_ref().unwrap();
        match hash {
            Some(h) => {
                map.get(&h).is_some_and(|bucket| {
                    bucket.iter().any(|&i| strictly_identical(&self.items[i], t))
                }) || self.unhashed.iter().any(|&i| strictly_identical(&self.items[i], t))
            }
            None => self.items.iter().any(|s| strictly_identical(s, t)),
        }
    }
}

/// Visited `(Type, Type)` pair set compared by [`strictly_identical`], using
/// an inline linear scan for small sets and upgrading to a pooled memoized
/// structural hash index past [`Self::HASH_THRESHOLD`] entries.
pub struct TypePairSeen {
    items: SmallVec<[(Type, Type); 4]>,
    index: Option<LPooled<AHashMap<u64, SmallVec<[usize; 2]>>>>,
    memo: Option<LPooled<AHashMap<NodeKey, (u64, Type)>>>,
    unhashed: SmallVec<[usize; 2]>,
    epoch: u64,
}

impl Default for TypePairSeen {
    fn default() -> Self {
        Self::new()
    }
}

impl TypePairSeen {
    const HASH_THRESHOLD: usize = 4;

    pub fn new() -> Self {
        TypePairSeen {
            items: SmallVec::new(),
            index: None,
            memo: None,
            unhashed: SmallVec::new(),
            epoch: 0,
        }
    }

    fn pair_hash(
        a: &Type,
        b: &Type,
        memo: &mut AHashMap<NodeKey, (u64, Type)>,
        active: &mut SmallVec<[usize; 4]>,
    ) -> Option<u64> {
        let ha = strict_hash_with(a, memo, active)?;
        let hb = strict_hash_with(b, memo, active)?;
        let mut h = AHasher::default();
        (ha, hb).hash(&mut h);
        Some(h.finish())
    }

    fn rebuild_index(&mut self, epoch: u64) {
        let map = self.index.get_or_insert_with(LPooled::take);
        map.clear();
        let memo = self.memo.get_or_insert_with(LPooled::take);
        memo.clear();
        self.unhashed.clear();
        self.epoch = epoch;
        let mut active = SmallVec::new();
        for (i, (a, b)) in self.items.iter().enumerate() {
            match Self::pair_hash(a, b, memo, &mut active) {
                Some(h) => map.entry(h).or_default().push(i),
                None => self.unhashed.push(i),
            }
        }
    }

    fn ensure_epoch(&mut self) {
        let epoch = bind_epoch();
        if self.epoch != epoch {
            self.rebuild_index(epoch);
        }
    }

    pub fn insert(&mut self, a: Type, b: Type) -> bool {
        let eq = |(sa, sb): &(Type, Type)| {
            strictly_identical(sa, &a) && strictly_identical(sb, &b)
        };
        if self.index.is_none() {
            if self.items.iter().any(eq) {
                return false;
            }
            self.items.push((a, b));
            if self.items.len() > Self::HASH_THRESHOLD {
                self.rebuild_index(bind_epoch());
            }
            return true;
        }
        self.ensure_epoch();
        let hash =
            Self::pair_hash(&a, &b, self.memo.as_mut().unwrap(), &mut SmallVec::new());
        let map = self.index.as_mut().unwrap();
        let dup = match hash {
            Some(h) => {
                map.get(&h)
                    .is_some_and(|bucket| bucket.iter().any(|&i| eq(&self.items[i])))
                    || self.unhashed.iter().any(|&i| eq(&self.items[i]))
            }
            None => self.items.iter().any(eq),
        };
        if dup {
            return false;
        }
        let idx = self.items.len();
        match hash {
            Some(h) => map.entry(h).or_default().push(idx),
            None => self.unhashed.push(idx),
        }
        self.items.push((a, b));
        true
    }
}

fn is_predicate(env: &Env, c: &Type) -> bool {
    matches!(c, Type::Bound(_)) || c.is_trait_ref(env)
}

#[derive(Clone, Copy)]
enum Added {
    Lower,
    Upper,
    Feeder,
    Sink,
    From,
    Use,
    Met(usize),
    Made,
    Demanded,
    Listed,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum WriteOutcome {
    Applied,
    Kept,
    Skipped,
}

/// The union of `ts` as they stand: flat, each member once, the primitives
/// as one member. No two cells are made one, whatever the members share.
pub fn union_of(ts: impl IntoIterator<Item = Type>) -> Type {
    match Type::flatten_set(ts) {
        Type::Primitive(p) if p.is_empty() => Type::Bottom,
        t => t,
    }
}

/// A refusal of a value to a cell an earlier input's end settled to ⊥
/// names the binding a later input can declare
/// ([`super::mismatch::TypeMismatch::noting_settled`]).
fn settled_told(env: &Env, b: &Type, e: anyhow::Error) -> anyhow::Error {
    if b.is_settled_bottom() {
        super::mismatch::TypeMismatch::noting_settled(env, b, e)
    } else {
        e
    }
}

/// `t` past the cells that are bound: an open cell, or a type that is no
/// cell.
pub(in crate::typ) fn shallow(t: &Type) -> Type {
    match t {
        Type::TVar(tv) => match tv.binding() {
            Some(b) => ensure_sufficient(|| shallow(&b)),
            None => t.clone(),
        },
        Type::Settled(s) => ensure_sufficient(|| shallow(&s.typ)),
        t => t.clone(),
    }
}

/// Whether the parameter `x` at position `i` of the abstract type `id` is ⊥
/// where the representation holds that parameter only as a value it reads
/// (D50): a value made there holds nothing an instance at any other
/// parameter could contradict, so it is below every one.
pub(in crate::typ) fn bottom_below(
    env: &Env,
    id: &AbstractId,
    i: usize,
    x: &Type,
) -> bool {
    if !matches!(deep(x), Type::Bottom) {
        return false;
    }
    let Some(made) = env.abstract_reps.get(id) else { return false };
    let Some((formal, _)) = made.params.get(i) else { return false };
    read_only(&made.rep, formal, true)
}

/// Whether `formal` stands in `t` only where a value is read: never under
/// a writable reference, a function's argument, another abstract type or a
/// named type (whose variance this does not look into). `reads` is false
/// below a place that is not read-only.
fn read_only(t: &Type, formal: &ArcStr, reads: bool) -> bool {
    ensure_sufficient(|| match t {
        Type::Param(name) if name == formal => reads,
        Type::TVar(v) if v.name == *formal => reads,
        Type::TVar(v) => match v.binding() {
            Some(b) => read_only(&b, formal, reads),
            None => true,
        },
        Type::Array(x) | Type::List(x) | Type::Error(x) => read_only(x, formal, reads),
        Type::ByRef(Mutability::Shared, x) => read_only(x, formal, reads),
        Type::ByRef(Mutability::Mut, x) => read_only(x, formal, false),
        Type::Map(m) => {
            read_only(&m.key, formal, reads) && read_only(&m.value, formal, reads)
        }
        Type::Tuple(xs) | Type::Set(xs) | Type::Variant(_, xs, _) => {
            xs.iter().all(|x| read_only(x, formal, reads))
        }
        Type::Struct(fs) => fs.iter().all(|(_, x, _)| read_only(x, formal, reads)),
        Type::Fn(f) => {
            f.args.iter().all(|a| {
                read_only(&a.typ, formal, false)
                    && match a.kind.default() {
                        Some(DefaultType::Of(d)) => read_only(d, formal, reads),
                        Some(DefaultType::Param) => read_only(&a.typ, formal, reads),
                        None => true,
                    }
            }) && f.vargs.as_ref().is_none_or(|v| read_only(v, formal, false))
                && read_only(&f.rtype, formal, reads)
                && read_only(&f.throws, formal, reads)
        }
        Type::Abstract { params, .. } => {
            params.iter().all(|x| read_only(x, formal, false))
        }
        Type::Ref(r) => r.params.iter().all(|x| read_only(x, formal, false)),
        Type::App(c, x) => read_only(c, formal, false) && read_only(x, formal, false),
        _ => true,
    })
}

/// The cell `t` is, where it is one the solver may bound: open, and no
/// declared variable inside its own definition.
fn open(t: &Type) -> Option<&TVar> {
    match t {
        Type::TVar(tv) if tv.is_open() => Some(tv),
        _ => None,
    }
}

/// How deep the deepest cell or rigid variable of `t` is, not looking
/// through bounds.
fn depth(t: &Type) -> u32 {
    fn go(t: &Type, deepest: &mut u32, seen: &mut PinnedNodeSet) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => go(&b, deepest, seen),
                None => *deepest = (*deepest).max(tv.level().depth()),
            },
            Type::Rigid(r) => *deepest = (*deepest).max(r.level().depth()),
            Type::Scheme(_) => *deepest = (*deepest).max(Level::GENERIC.depth()),
            t if !seen.visit_part(t) => (),
            t => {
                let _ = t.try_for_each_child::<()>(&mut |c| {
                    go(c, deepest, seen);
                    ControlFlow::Continue(())
                });
            }
        })
    }
    let mut deepest = 0;
    go(t, &mut deepest, &mut PinnedNodeSet::new());
    deepest
}

/// What tells two members of a union apart without looking inside them.
fn alike(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::Primitive(p), Type::Primitive(q)) => p.intersects(*q),
        (Type::Array(_), Type::Array(_))
        | (Type::List(_), Type::List(_))
        | (Type::Error(_), Type::Error(_))
        | (Type::Map(_), Type::Map(_))
        | (Type::Fn(_), Type::Fn(_)) => true,
        (Type::App(..), other) | (other, Type::App(..)) => {
            matches!(other, Type::App(..)) || other.decompose().is_some()
        }
        // every reference has one run-time form; which may stand for which
        // is the relation's to say
        (Type::ByRef(..), Type::ByRef(..)) => true,
        (Type::Tuple(xs), Type::Tuple(ys)) => xs.len() == ys.len(),
        (Type::Variant(t, xs, _), Type::Variant(u, ys, _)) => {
            t == u && xs.len() == ys.len()
        }
        (Type::Struct(xs), Type::Struct(ys)) => {
            xs.len() == ys.len() && xs.iter().zip(ys.iter()).all(|(x, y)| x.0 == y.0)
        }
        (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. }) => x == y,
        _ => false,
    }
}

/// `f` over what the solver keeps of the cell of `v`.
fn known<R>(v: &TVar, f: impl FnOnce(&Known) -> R) -> R {
    v.peek(|c| match &c.solving {
        Some(k) => f(k),
        None => f(&Known::default()),
    })
}

/// Variance polarity when extruding a type across binding levels.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
enum Polarity {
    Pos,
    Neg,
    Inv,
}

impl Polarity {
    fn flip(self) -> Self {
        match self {
            Self::Pos => Self::Neg,
            Self::Neg => Self::Pos,
            Self::Inv => Self::Inv,
        }
    }
}

fn shift_use(u: &mut Use, base: usize) {
    if let Use::Select(id) | Use::Routed(id, _) = u
        && *id != usize::MAX
    {
        *id += base;
    }
}

/// `f` over what the solver keeps of the cell of `v`, a cell owned by the
/// active arena.
fn known_mut(v: &TVar, f: impl FnOnce(&mut Known)) {
    v.try_write(|c| f(c.solving.get_or_insert_default()));
}

/// Whether one of the bounds asked of the cell `v` itself is `one`.
fn asks(v: &TVar, one: impl Fn(&Bound) -> bool) -> bool {
    let is = |t: &Type| matches!(t, Type::Bound(b) if one(b));
    v.peek(|c| c.above.all().iter().any(is))
}

/// Whether an operation reads the type `v` stands for to know what to do:
/// it is bounded `Concrete` or `Function`.
fn reads_type(v: &TVar) -> bool {
    asks(v, |b| matches!(b, Bound::Concrete | Bound::Function))
}

/// The cells `t` holds that nothing has decided, declared variables
/// among them.
pub fn cells_in(t: &Type) -> SmallVec<[TVar; 4]> {
    let mut cells = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells
}

/// Every open variable address (`TVar::cell_addr()` or `SchemeRef::slot_addr()`)
/// reachable from `t` (through bindings and scheme bounds/externals).
pub fn var_addrs_in(t: &Type) -> SmallVec<[usize; 4]> {
    let mut out = SmallVec::new();
    let mut seen = PinnedNodeSet::new();
    fn go(t: &Type, seen: &mut PinnedNodeSet, out: &mut SmallVec<[usize; 4]>) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => {
                    if seen.insert_id(tv.cell_addr()) {
                        go(&b, seen, out);
                    }
                }
                None => {
                    if seen.insert_id(tv.cell_addr()) {
                        out.push(tv.cell_addr());
                    }
                }
            },
            Type::Scheme(sr) => {
                if seen.insert_id(sr.slot_addr()) {
                    out.push(sr.slot_addr());
                }
            }
            Type::Settled(s) => {
                if seen.visit_node(t) {
                    go(&s.typ, seen, out);
                }
            }
            Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            t if !seen.visit_part(t) => (),
            t => t.for_each_child(&mut |c| go(c, seen, out)),
        })
    }
    go(t, &mut seen, &mut out);
    out
}

/// Whether `t` is a scheme a check by bounds made: one of its cells is a
/// scheme's variable there, or `t` holds a sealed `Type::Scheme`.
pub fn scheme(t: &Type) -> bool {
    if t.has_scheme() {
        return true;
    }
    let mut cells = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells.iter().any(quantified)
}

/// Print `what` to stderr where `GRAPHIX_BOUNDS_DEBUG` is set.
/// Whether the solver's trace is on (`GRAPHIX_BOUNDS_DEBUG`), and if so
/// whether it names each line's cells apart (`=cells`).
fn tracing() -> Option<bool> {
    static ON: LazyLock<Option<bool>> =
        LazyLock::new(|| std::env::var_os("GRAPHIX_BOUNDS_DEBUG").map(|v| v == "cells"));
    *ON
}

pub fn debug(what: impl FnOnce() -> String) {
    if tracing().is_some() {
        eprintln!("{}", what())
    }
}

/// The cells of `ts` as a trace tells them apart: a copy prints under its
/// scheme variable's name, so each is named with its address, its level
/// and whether it is quantified (`Q`), a copy (`C`) or bound (`B`).
fn traced_cells(ts: &[&Type]) -> String {
    use std::fmt::Write;
    let mut out = String::new();
    if tracing() != Some(true) {
        return out;
    }
    for t in ts {
        let mut cells = SmallVec::new();
        cells_of(t, true, &mut cells);
        for c in cells.iter() {
            let _ = write!(
                out,
                " ['{}@{:x} {:?}{}{}{}]",
                ShortName(&c.name),
                c.cell_addr() & 0xffffff,
                c.level(),
                if quantified(c) { " Q" } else { "" },
                if copied(c) { " C" } else { "" },
                if c.is_bound() { " B" } else { "" },
            );
        }
    }
    out
}

/// Whether `t` holds any open non-generic inference cell at `max_depth` or
/// shallower (rigid declared variables and quantified scheme variables are
/// excluded).
pub fn has_open_cell_at_or_below(t: &Type, max_depth: u32) -> bool {
    open_cells(t).iter().any(|v| {
        !quantified(v) && !v.level().is_generic() && v.level().depth() <= max_depth
    })
}

/// Record every open non-generic cell appearing in a negative (parameter or
/// `&mut`) position of `t` or transitively inside its open cells' inflows
/// (lower bounds and cross-depth feeders).
pub fn collect_negative_open(t: &Type, out: &mut AHashSet<usize>) {
    if t.is_tvar_free() {
        return;
    }
    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
    let mut seen_neg = PinnedKeySet::new();
    collect_negative_open_in(t, out, &mut seen_cells, &mut seen_neg);
}

pub(super) fn collect_negative_open_in(
    t: &Type,
    out: &mut AHashSet<usize>,
    seen_cells: &mut AHashSet<usize>,
    seen_neg: &mut PinnedKeySet<bool>,
) {
    if t.is_tvar_free() {
        return;
    }
    let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
    negative_cells_seen(t, true, &mut neg, seen_neg);
    let mut work: SmallVec<[TVar; 4]> = open_cells(t).into_iter().collect();
    while let Some(c) = work.pop() {
        if quantified(&c) || c.level().is_generic() || !seen_cells.insert(c.cell_addr()) {
            continue;
        }
        for l in c.cell_lower().iter() {
            negative_cells_seen(l, true, &mut neg, seen_neg);
        }
        inflow_cells(&c, true, false, &mut work);
    }
    for v in neg {
        if !quantified(&v) && !v.level().is_generic() {
            out.insert(v.cell_addr());
        }
    }
}

/// A standalone solver (used under [`scoped`] where outer arenas are read-only).
fn isolated() -> Solving {
    Solving::default()
}

/// What a value of the abstract type `id` at `params` holds, where the
/// type is made in Graphix.
fn rep(env: &Env, id: &AbstractId, params: &[Type]) -> Option<Type> {
    let made = env.abstract_reps.get(id)?;
    let at: AHashMap<ArcStr, Type> = made
        .params
        .iter()
        .zip(params.iter())
        .map(|((formal, _), p)| (formal.clone(), p.clone()))
        .collect();
    Some(made.rep.replace_tvars(&at))
}

/// `t` with every bound cell and settled tombstone replaced by what it stands for.
pub(in crate::typ) fn deep(t: &Type) -> Type {
    fn go(t: &Type, mapped: &mut PinnedNodeMap<Option<Type>>) -> Option<Type> {
        if t.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => {
                    let addr = tv.cell_addr();
                    if let Some(r) = mapped.get_id(addr) {
                        return r.clone();
                    }
                    let r = Some(go(&b, mapped).unwrap_or(b));
                    mapped.insert_id(addr, r.clone());
                    r
                }
                None => None,
            },
            Type::Settled(s) => Some(go(&s.typ, mapped).unwrap_or_else(|| s.typ.clone())),
            t => {
                if let Some(r) = mapped.get_part(t) {
                    return r.clone();
                }
                let r = t.cow_children(&mut |c| go(c, mapped));
                mapped.insert_part(t, r.clone());
                r
            }
        })
    }
    match t {
        Type::Bottom | Type::Any | Type::Primitive(_) | Type::Bound(_) => t.clone(),
        Type::TVar(tv) => match tv.binding() {
            None => t.clone(),
            Some(b) => ensure_sufficient(|| deep(&b)),
        },
        Type::Settled(s) => ensure_sufficient(|| deep(&s.typ)),
        _ => go(t, &mut PinnedNodeMap::new()).unwrap_or_else(|| t.clone()),
    }
}

/// `t` with each open cell `f` answers for replaced, bound cells looked
/// through.
/// The run-time test of a test written in a select: a variable it writes
/// stands for whatever is there, as [`Solving::tested`] routes it.
pub fn written_test(t: &Type) -> Type {
    map_cells(t, &mut |_| Some(Type::Any))
}

fn map_cells(t: &Type, f: &mut impl FnMut(&TVar) -> Option<Type>) -> Type {
    if t.is_tvar_free() {
        return t.clone();
    }
    map_cells_in(t, f, &mut PinnedNodeMap::new())
}

/// [`map_cells`] with the parts mapped so far, by [`NodeKey`], which calls
/// with one `f` share.
fn map_cells_in(
    t: &Type,
    f: &mut impl FnMut(&TVar) -> Option<Type>,
    mapped: &mut PinnedNodeMap<Option<Type>>,
) -> Type {
    if t.is_tvar_free() {
        return t.clone();
    }
    // a part many places share is mapped once, and one nothing changes
    // in stays shared: `f` gives a cell the same answer wherever it is
    fn go(
        t: &Type,
        f: &mut impl FnMut(&TVar) -> Option<Type>,
        mapped: &mut PinnedNodeMap<Option<Type>>,
    ) -> Option<Type> {
        if t.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => {
                    let addr = tv.cell_addr();
                    if let Some(r) = mapped.get_id(addr) {
                        return r.clone();
                    }
                    let r = Some(go(&b, f, mapped).unwrap_or(b));
                    mapped.insert_id(addr, r.clone());
                    r
                }
                None => f(tv),
            },
            t => {
                if let Some(r) = mapped.get_part(t) {
                    return r.clone();
                }
                let r = t.cow_children(&mut |c| go(c, f, mapped));
                mapped.insert_part(t, r.clone());
                r
            }
        })
    }
    go(t, f, mapped).unwrap_or_else(|| t.clone())
}

/// The unbound cells of `t`, each once, bound cells looked through.
fn cells_of(t: &Type, _rigid: bool, out: &mut SmallVec<[TVar; 4]>) {
    if t.is_tvar_free() {
        return;
    }
    OpenWalk { seen: PinnedNodeSet::new(), path: SmallVec::new(), met_again: None }
        .go(t, out)
}

/// A walk for [`cells_of`]. What a bound cell's binding reaches is found
/// once and kept on the cell ([`TVar::open_below`]).
struct OpenWalk {
    seen: PinnedNodeSet,
    /// The bound cells whose reach is being found, outermost first.
    path: SmallVec<[usize; 8]>,
    /// The outermost of `path` met again inside its own binding: what was
    /// found below it is not all it reaches.
    met_again: Option<usize>,
}

impl OpenWalk {
    fn go(&mut self, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            // a ground cell reaches no open cell
            Type::TVar(tv) if tv.ground_now() => (),
            Type::TVar(tv) => match tv.is_bound() {
                true => {
                    if self.seen.insert_id(tv.cell_addr()) {
                        for v in self.below(tv) {
                            if self.seen.insert_id(v.cell_addr()) {
                                out.push(v)
                            }
                        }
                    }
                }
                false if self.seen.insert_id(tv.cell_addr()) => out.push(tv.clone()),
                false => (),
            },
            Type::Scheme(_) | Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            t if !self.seen.visit_part(t) => (),
            t => {
                let _ = t.try_for_each_child::<()>(&mut |c| {
                    self.go(c, out);
                    ControlFlow::Continue(())
                });
            }
        })
    }

    /// Every open cell the bound cell `v` reaches.
    fn below(&mut self, v: &TVar) -> SmallVec<[TVar; 4]> {
        if let Some(cells) = v.open_below() {
            return cells;
        }
        let at = v.cell_addr();
        if let Some(i) = self.path.iter().position(|a| *a == at) {
            self.met_again = Some(self.met_again.map_or(i, |j| j.min(i)));
            return SmallVec::new();
        }
        let Some(binding) = v.binding() else { return SmallVec::new() };
        let epoch = super::tvar::ground_epoch();
        let depth = self.path.len();
        let mut inner = OpenWalk {
            seen: PinnedNodeSet::new(),
            path: std::mem::take(&mut self.path),
            met_again: None,
        };
        inner.path.push(at);
        inner.seen.insert_id(at);
        let mut cells = SmallVec::new();
        inner.go(&binding, &mut cells);
        inner.path.pop();
        self.path = std::mem::take(&mut inner.path);
        match inner.met_again {
            Some(i) if i < depth => {
                self.met_again = Some(self.met_again.map_or(i, |j| j.min(i)))
            }
            _ => v.keep_open_below(epoch, &cells),
        }
        cells
    }
}

/// What [`Solving::held_back`] found: the cells it met, and those among
/// them that may not be fixed yet, by address.
struct HeldBack {
    met: LPooled<AHashSet<usize>>,
    back: LPooled<AHashSet<usize>>,
}

/// Cells, each once, in the order met.
struct Cells {
    met: LPooled<Vec<TVar>>,
    addrs: LPooled<AHashSet<usize>>,
}

impl Cells {
    fn new() -> Self {
        Cells { met: LPooled::take(), addrs: LPooled::take() }
    }

    /// Add `v`; false if it was there.
    fn insert(&mut self, v: &TVar) -> bool {
        let new = self.addrs.insert(v.cell_addr());
        if new {
            self.met.push(v.clone())
        }
        new
    }

    fn extend(&mut self, vs: impl IntoIterator<Item = TVar>) {
        for v in vs {
            self.insert(&v);
        }
    }

    fn has(&self, v: &TVar) -> bool {
        self.addrs.contains(&v.cell_addr())
    }

    fn iter(&self) -> std::slice::Iter<'_, TVar> {
        self.met.iter()
    }

    fn is_empty(&self) -> bool {
        self.met.is_empty()
    }
}

fn open_cells(t: &Type) -> SmallVec<[TVar; 4]> {
    let mut out = SmallVec::new();
    cells_of(t, false, &mut out);
    out
}

/// The open cells what the use `u` gives goes to: those of its types,
/// and the names a routed select's patterns bind.
fn use_outs(u: &Use) -> SmallVec<[TVar; 4]> {
    let mut outs = SmallVec::new();
    u.each(&mut |t| cells_of(t, false, &mut outs));
    if let Use::Routed(_, of) = u {
        of.cells(&mut outs)
    }
    outs.retain(|v: &mut TVar| !v.is_bound());
    outs
}

/// Whether a type-directed operation makes the values of the cell `v`
/// from its type (`Concrete`).
fn made_by_type(v: &TVar) -> bool {
    asks(v, |b| matches!(b, Bound::Concrete))
}

fn quantified(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.quantified))
}

/// Whether `v` is an instance's copy of a scheme's variable
/// ([`Known::copied`]).
fn copied(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.copied))
}

/// Whether `v` is a cell of the definition closing over `depth` that its
/// check left neither decided nor the scheme's.
fn open_own(v: &TVar, depth: u32) -> bool {
    v.peek(|c| {
        c.level.depth() > depth
            && c.binding.is_none()
            && !c.solving.as_ref().is_some_and(|k| k.quantified)
            && !c.level.is_generic()
    })
}

/// Whether the cell `v` is decided after the definition closing at `min`
/// has closed: one shallower, or a scheme's variable, which each instance
/// decides. At an input's end (`min` 0) every scheme has closed, and a
/// variable of one decides nothing more.
fn later(v: &TVar, min: u32) -> bool {
    v.level().depth() < min || (min > 0 && quantified(v))
}

fn demanded(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.demanded))
}

/// Whether the cell `v` is below an open cell `t` holds: it flows into
/// one, or is inside a type that does. Fixed at `t`, `v` would hold
/// itself.
fn takes(t: &Type, v: &TVar) -> bool {
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work = open_cells(t);
    while let Some(u) = work.pop() {
        if u.same_cell(v) {
            return true;
        }
        if seen.insert(u.cell_addr()) {
            inflow_cells(&u, true, false, &mut work);
        }
    }
    false
}

/// Visit each top-level union member of `t`, stepping through bound cells,
/// `Type::Set`, filled `Type::App`, and (when `env` is given) non-trait typedef
/// aliases. Memoizes expanded `Type::Ref` applications across the walk so DAGs
/// of parameterized named unions stay linear.
fn for_each_head_member(
    env: Option<&Env>,
    t: &Type,
    f: &mut impl FnMut(&Type) -> ControlFlow<()>,
) -> ControlFlow<()> {
    fn go(
        env: Option<&Env>,
        t: &Type,
        seen_refs: &mut TypeSeen,
        f: &mut impl FnMut(&Type) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => {
                    for m in ms.iter() {
                        go(env, m, seen_refs, f)?;
                    }
                    ControlFlow::Continue(())
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, seen_refs, f),
                    None => f(&s),
                },
                Type::Ref(_) => {
                    if !seen_refs.insert(s.clone()) {
                        return ControlFlow::Continue(());
                    }
                    match env
                        .filter(|e| !s.is_trait_ref(e))
                        .and_then(|e| s.lookup_ref_probe(e))
                    {
                        Some((_, body)) => go(env, &body, seen_refs, f),
                        None => f(&s),
                    }
                }
                _ => f(&s),
            }
        })
    }
    go(env, t, &mut TypeSeen::new(), f)
}

/// Push every open cell that flows into `v` (its `lower` bounds and cross-depth
/// `feeders`, plus `from` provenance when `include_from`). With `interior`,
/// collects open cells nested inside constructors in `lower`; otherwise only
/// direct head-level open cells.
pub(super) fn inflow_cells(
    v: &TVar,
    interior: bool,
    include_from: bool,
    out: &mut SmallVec<[TVar; 4]>,
) {
    let (lower, feeders, from) = v.peek(|c| match &c.solving {
        Some(k) => (
            c.lower.clone(),
            k.feeders.clone(),
            if include_from { k.from.clone() } else { SmallVec::new() },
        ),
        None => (c.lower.clone(), SmallVec::new(), SmallVec::new()),
    });
    if interior {
        for l in lower.iter() {
            cells_of(l, false, out);
        }
    } else {
        for l in lower.iter() {
            if let Some(u) = open(&shallow(l)) {
                out.push(u.clone());
            }
        }
    }
    for f in feeders.into_iter().chain(from) {
        if f.is_open() {
            out.push(f);
        }
    }
}

/// Push every open cell that `v` flows into directly: covariant `upper`
/// targets, `sinks`, optionally `uses` outputs (`include_uses`), and optionally
/// interior `lower_into` containers.
pub(super) fn outflow_cells(
    v: &TVar,
    lower_into: Option<&AHashMap<usize, SmallVec<[TVar; 2]>>>,
    include_uses: bool,
    out: &mut SmallVec<[TVar; 8]>,
) {
    let (upper, sinks, uses) = v.peek(|c| {
        let upper: SmallVec<[Type; 1]> = c.above.upper().into();
        match &c.solving {
            Some(k) => (
                upper,
                k.sinks.clone(),
                if include_uses { k.uses.clone() } else { SmallVec::new() },
            ),
            None => (upper, SmallVec::new(), SmallVec::new()),
        }
    });
    for u in upper.iter() {
        negative_cells_of(u, false, out);
    }
    out.extend(sinks);
    if include_uses {
        for (u, _, _) in uses.iter() {
            out.extend(use_outs(u));
        }
    }
    if let Some(targets) = lower_into.and_then(|li| li.get(&v.cell_addr())) {
        out.extend(targets.iter().cloned());
    }
}

fn feeders(v: &TVar) -> SmallVec<[TVar; 1]> {
    v.peek(|c| c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default())
}

fn singleton(v: &TVar) -> bool {
    asks(v, |b| matches!(b, Bound::Singleton))
}

/// Whether a definition closing at `min` may fix `v`: an open cell of
/// its own, no scheme's variable.
fn fixes(v: &TVar, min: u32) -> bool {
    v.is_owned()
        && v.peek(|c| {
            c.binding.is_none()
                && !c.solving.as_ref().is_some_and(|k| k.quantified)
                && (min == 0 || c.level != Level::Generic)
                && c.level.depth() >= min
        })
}

/// What the decided cell `v` stands as: its lower bounds, a member that
/// is itself a decided cell read through to its own, so the head is
/// decided and only parts under a constructor stay open; a cell met again
/// inside its own bounds stays open.
fn standing_head(v: &TVar, seen: &mut AHashSet<usize>) -> Type {
    ensure_sufficient(|| {
        seen.insert(v.cell_addr());
        let mut members: SmallVec<[Type; 4]> = SmallVec::new();
        for l in v.cell_lower().iter() {
            match open(&shallow(l)) {
                Some(u)
                    if !quantified(u) && decided(u) && !seen.contains(&u.cell_addr()) =>
                {
                    members.push(standing_head(u, seen))
                }
                _ => members.push(l.clone()),
            }
        }
        union_of(members)
    })
}

/// What `t` stands as where a refusal says it: an open cell is the values
/// it holds so far ([`standing_head`]).
pub fn standing(t: &Type) -> Type {
    let t = shallow(t);
    match open(&t) {
        Some(v) => standing_head(v, &mut LPooled::take()),
        None => t,
    }
}

/// [`standing`] through the parts of `t` too: every open cell is the
/// values it holds so far, one met again inside its own bounds left open.
pub fn standing_whole(t: &Type) -> Type {
    struct Walk {
        within: LPooled<AHashMap<usize, usize>>,
        cell_memo: LPooled<AHashMap<usize, Type>>,
        node_memo: PinnedNodeMap<Option<Type>>,
        cycle_to: Option<usize>,
    }
    impl Walk {
        fn go(&mut self, t: &Type) -> Option<Type> {
            ensure_sufficient(|| {
                let s = shallow(t);
                let derefed = matches!(t, Type::TVar(v) if v.is_bound());
                match open(&s) {
                    Some(v) => {
                        let addr = v.cell_addr();
                        if let Some(&at) = self.within.get(&addr) {
                            self.cycle_to = Some(self.cycle_to.map_or(at, |c| c.min(at)));
                            return derefed.then_some(s);
                        }
                        if let Some(cached) = self.cell_memo.get(&addr) {
                            return Some(cached.clone());
                        }
                        let depth = self.within.len();
                        let outer_cycle = self.cycle_to.take();
                        self.within.insert(addr, depth);
                        let head = standing_head(v, &mut LPooled::take());
                        let res = self.parts(&head).unwrap_or(head);
                        self.within.remove(&addr);
                        let inner_cycle = self.cycle_to.take();
                        let escapes = inner_cycle.is_some_and(|c| c < depth);
                        if !escapes {
                            self.cell_memo.insert(addr, res.clone());
                        }
                        self.cycle_to =
                            match (outer_cycle, inner_cycle.filter(|&c| c < depth)) {
                                (Some(a), Some(b)) => Some(a.min(b)),
                                (a, b) => a.or(b),
                            };
                        Some(res)
                    }
                    None => match self.parts(&s) {
                        Some(changed) => Some(changed),
                        None => derefed.then_some(s),
                    },
                }
            })
        }

        fn parts(&mut self, t: &Type) -> Option<Type> {
            if let Some(cached) = self.node_memo.get_part(t) {
                return cached.clone();
            }
            let depth = self.within.len();
            let outer_cycle = self.cycle_to.take();
            let res = t.cow_children(&mut |c| self.go(c));
            let inner_cycle = self.cycle_to.take();
            let escapes = inner_cycle.is_some_and(|c| c < depth);
            if !escapes {
                self.node_memo.insert_part(t, res.clone());
            }
            self.cycle_to = match (outer_cycle, inner_cycle.filter(|&c| c < depth)) {
                (Some(a), Some(b)) => Some(a.min(b)),
                (a, b) => a.or(b),
            };
            res
        }
    }
    let mut walk = Walk {
        within: LPooled::take(),
        cell_memo: LPooled::take(),
        node_memo: PinnedNodeMap::new(),
        cycle_to: None,
    };
    walk.go(t).unwrap_or_else(|| t.clone())
}

/// Whether anything says what `v` is: it is bound, or something that is
/// no undecided cell flows into it.
fn decided(v: &TVar) -> bool {
    decided_in(None, v)
}

fn decided_in(env: Option<&Env>, v: &TVar) -> bool {
    if v.is_bound() {
        return true;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
    seen.insert(v.cell_addr());
    while let Some(v) = work.pop() {
        let mut push_or_decided = |l: &Type| -> bool {
            for_each_head_member(env, l, &mut |m| match open(m) {
                Some(u) if quantified(u) => ControlFlow::Break(()),
                Some(u) => {
                    if seen.insert(u.cell_addr()) {
                        work.push(u.clone());
                    }
                    ControlFlow::Continue(())
                }
                None if matches!(m, Type::Bottom) => ControlFlow::Continue(()),
                None => ControlFlow::Break(()),
            })
            .is_break()
        };
        if v.is_bound() {
            if push_or_decided(&Type::TVar(v)) {
                return true;
            }
            continue;
        }
        for l in v.cell_lower().iter() {
            if push_or_decided(l) {
                return true;
            }
        }
        for u in feeders(&v) {
            if !quantified(&u) && seen.insert(u.cell_addr()) {
                work.push(u)
            }
        }
    }
    false
}

/// A declared signature variable written to a cell outside its `let`,
/// carrying the receiving cell so `check_val` can name the holding binding.
#[derive(Clone, Debug)]
pub struct SealedSink {
    pub var: RigidRef,
    pub receiver: TVar,
}

impl SealedSink {
    /// The declared variable's written name (e.g. `'a`).
    pub fn var_name(&self) -> CompactString {
        format_compact!("'{}", printed_rigid_name(&self.var))
    }
}

impl fmt::Display for SealedSink {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = self.var_name();
        write!(
            f,
            "where the signature declares {name}, a type each use picks, the \
             implementation writes it to a binding outside its let, which has one \
             type all uses share: give that binding a type that holds every \
             {name}, or declare the signature at one type"
        )
    }
}

impl std::error::Error for SealedSink {}

fn uses(v: &TVar) -> SmallVec<[(Use, bool, Option<Made>); 1]> {
    let uses = known(v, |k| k.uses.clone());
    list_steps(uses.len());
    uses
}

/// Count `n` things read out of the cells' lists.
#[inline(always)]
pub(super) fn solver_step(n: usize) {
    if let Some(c) = SOLVER_STEPS.get() {
        SOLVER_STEPS.set(Some(c.saturating_add(n)));
    }
}

#[inline(always)]
fn list_steps(n: usize) {
    solver_step(n);
    #[cfg(test)]
    LIST_STEPS.with(|c| c.set(c.get() + n))
}

#[cfg(test)]
thread_local! {
    static LIST_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// How many uses wait on the cell `v`, and the one at `i`: a loop over them
/// that relates types may add to them.
fn use_count(v: &TVar) -> usize {
    known(v, |k| k.uses.len())
}

fn use_at(v: &TVar, i: usize) -> (Use, bool, Option<Made>) {
    known(v, |k| k.uses[i].clone())
}

/// Whether a use of the cell `v` that has met no value is `one`.
fn unmet_use(v: &TVar, one: impl Fn(&Use) -> bool) -> bool {
    known(v, |k| k.uses.iter().any(|(u, met, _)| !met && one(u)))
}

pub(in crate::typ) fn cell_uses(v: &TVar) -> SmallVec<[Use; 1]> {
    v.peek(|c| {
        c.solving
            .as_ref()
            .map(|k| {
                k.uses
                    .iter()
                    .filter(|(_, met, _)| !met)
                    .map(|(u, _, _)| u.clone())
                    .collect()
            })
            .unwrap_or_default()
    })
}

/// Every type known to flow into `v`: its own lower bounds and those of
/// the cells among them. A cell decided by what is demanded of it gives
/// none.
fn flowing(v: &TVar, seen: &mut SmallVec<[usize; 8]>) -> SmallVec<[Type; 4]> {
    let mut out = SmallVec::new();
    let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
    seen.push(v.cell_addr());
    let says = |l: &&Type| !matches!(l, Type::TVar(u) if demanded(u));
    while let Some(cur) = work.pop() {
        let lower = cur.cell_lower();
        let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
        for l in lower.iter().filter(says).map(shallow) {
            match open(&l) {
                Some(u) if !seen.contains(&u.cell_addr()) => {
                    seen.push(u.cell_addr());
                    next.push(u.clone());
                }
                Some(_) => (),
                None => out.push(l),
            }
        }
        work.extend(next.into_iter().rev());
    }
    out
}

/// Whether a type is known to flow into `t`, a cell nothing has decided.
pub fn reached(t: &Type) -> bool {
    open(&shallow(t)).is_some_and(|v| !flowing(v, &mut SmallVec::new()).is_empty())
}

/// Whether `t` (an open cell) is, or is fed through head-level lower bounds
/// or feeders by, an open cell whose `cell_addr` satisfies `pred`.
pub fn fed_by_any(t: &Type, pred: impl Fn(usize) -> bool) -> bool {
    let s = shallow(t);
    let Some(v) = open(&s) else { return false };
    let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
    let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
    let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
    seen.push(v.cell_addr());
    while let Some(cur) = work.pop() {
        if pred(cur.cell_addr()) {
            return true;
        }
        next.clear();
        inflow_cells(&cur, false, false, &mut next);
        for u in next.drain(..) {
            if !seen.contains(&u.cell_addr()) {
                seen.push(u.cell_addr());
                work.push(u);
            }
        }
    }
    false
}

/// `t` as an annotation would write it: a cell nothing has decided as
/// what has flowed into it so far.
pub(in crate::typ) fn written_type(t: &Type) -> Type {
    let t = deep(t);
    match &t {
        Type::TVar(v) if !v.cell_lower().is_empty() => union_of(v.cell_lower()),
        _ => t,
    }
}

/// `t` with generated open cells replaced by their lower bounds (and bound
/// generated cells followed to their bindings) so outer typedef refusals show
/// the type that failed rather than an unnamed solver cell.
fn at_lower_bound(t: &Type) -> Type {
    fn walk(
        t: &Type,
        stack: &mut SmallVec<[usize; 8]>,
        cell_memo: &mut AHashMap<usize, Option<Type>>,
        node_memo: &mut PinnedNodeMap<Option<Type>>,
        hit_cycle: &mut bool,
    ) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::TVar(v) => {
                let addr = v.cell_addr();
                if !v.generated() {
                    return None;
                }
                if stack.contains(&addr) {
                    *hit_cycle = true;
                    return None;
                }
                if let Some(cached) = cell_memo.get(&addr) {
                    return cached.clone();
                }
                let mut sub_cycle = false;
                let out = if let Some(b) = v.binding() {
                    stack.push(addr);
                    let out = walk(&b, stack, cell_memo, node_memo, &mut sub_cycle)
                        .unwrap_or(b);
                    stack.pop();
                    Some(out)
                } else {
                    let lower = v.cell_lower();
                    if lower.is_empty() {
                        None
                    } else {
                        stack.push(addr);
                        let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
                        for l in lower.iter() {
                            let resolved =
                                walk(l, stack, cell_memo, node_memo, &mut sub_cycle)
                                    .unwrap_or_else(|| l.clone());
                            if !matches!(&resolved, Type::TVar(u) if u.cell_addr() == addr)
                                && !parts.iter().any(|p| strictly_identical(p, &resolved))
                            {
                                parts.push(resolved);
                            }
                        }
                        stack.pop();
                        (!parts.is_empty()).then(|| union_of(parts))
                    }
                };
                if sub_cycle {
                    *hit_cycle = true;
                } else {
                    cell_memo.insert(addr, out.clone());
                }
                out
            }
            other => {
                if let Some(cached) = node_memo.get_part(other) {
                    return cached.clone();
                }
                let mut sub_cycle = false;
                let out = other.cow_children(&mut |c| {
                    walk(c, stack, cell_memo, node_memo, &mut sub_cycle)
                });
                if sub_cycle {
                    *hit_cycle = true;
                } else {
                    node_memo.insert_part(other, out.clone());
                }
                out
            }
        })
    }
    let mut cell_memo: LPooled<AHashMap<usize, Option<Type>>> = LPooled::take();
    let mut node_memo = PinnedNodeMap::new();
    let mut hit_cycle = false;
    walk(t, &mut SmallVec::new(), &mut cell_memo, &mut node_memo, &mut hit_cycle)
        .unwrap_or_else(|| t.clone())
}

impl Solving {
    /// Add `t` to the lower bounds of the cell of `v`, or to the upper
    /// ones, unless it is there; the bounds on the cell's other side where
    /// it was added. The bound may hold the cell, so nothing is compared
    /// under the cell's lock.
    fn record(&mut self, v: &TVar, t: &Type, lower: bool) -> Option<SmallVec<[Type; 1]>> {
        // an open cell is one type with itself and what is bound to it alone;
        // `v` is not read again under its own lock
        let end = shallow(t);
        let cell = open(&end);
        let apart = |b: &Type| match b {
            Type::TVar(w) => {
                let same = |u: &TVar| u.same_cell(w);
                !same(v) && !cell.is_some_and(same) && w.is_open()
            }
            _ => false,
        };
        let clear_direct_dup = |s: &mut Self, v: &TVar, t: &Type| {
            if !lower && s.call_arg_depth == 0 && !s.call_upper_bounds.is_empty() {
                let addr = v.cell_addr();
                let upper = v.cell_upper();
                for (i, u) in upper.iter().enumerate() {
                    if s.call_upper_bounds.contains(&(addr, i))
                        && strictly_identical(u, t)
                    {
                        s.call_upper_bounds.remove(&(addr, i));
                        if s.attempts > 0 {
                            s.call_upper_bounds_log.push((addr, i, false));
                        }
                    }
                }
            }
        };
        let cur_len = v.peek(|c| if lower { c.lower.len() } else { c.above.all().len() });
        if cur_len <= Prints::FEW {
            let had: SmallVec<[Type; 1]> = v.peek(|c| {
                let had = if lower { &c.lower[..] } else { c.above.all() };
                had.iter().filter(|b| !apart(b)).cloned().collect()
            });
            list_steps(had.len());
            if self.prints.among(&had, t) {
                clear_direct_dup(self, v, t);
                return None;
            }
        } else {
            let epoch = bind_epoch();
            let key = (v.cell_addr(), lower);
            let rebuild = self
                .bound_index
                .get(&key)
                .is_none_or(|bi| bi.epoch != epoch || cur_len < bi.indexed_len);
            let start = if rebuild { 0 } else { self.bound_index[&key].indexed_len };
            if start < cur_len {
                let pending: LPooled<Vec<Type>> = v.peek(|c| {
                    let slice = if lower { &c.lower[..] } else { c.above.all() };
                    let mut out: LPooled<Vec<Type>> = LPooled::take();
                    out.extend(slice[start..cur_len].iter().cloned());
                    out
                });
                let hashes: LPooled<Vec<Option<u64>>> = {
                    let mut out: LPooled<Vec<Option<u64>>> = LPooled::take();
                    for item in pending.iter() {
                        out.push(self.prints.of(item).map(|p| p.hash));
                    }
                    out
                };
                let bi = self.bound_index.entry(key).or_default();
                if rebuild {
                    bi.by_hash.clear();
                    bi.unhashed.clear();
                    bi.epoch = epoch;
                }
                for (offset, h) in hashes.iter().enumerate() {
                    let idx = start + offset;
                    match h {
                        Some(h) => bi.by_hash.entry(*h).or_default().push(idx),
                        None => bi.unhashed.push(idx),
                    }
                }
                bi.indexed_len = cur_len;
            }
            let t_hash = self.prints.of(t).map(|p| p.hash);
            let dup = match t_hash {
                Some(h) => {
                    let bi = &self.bound_index[&key];
                    let cands: SmallVec<[Type; 4]> = v.peek(|c| {
                        let slice = if lower { &c.lower[..] } else { c.above.all() };
                        let mut out = SmallVec::new();
                        if let Some(bucket) = bi.by_hash.get(&h) {
                            for &i in bucket {
                                if let Some(b) = slice.get(i)
                                    && !apart(b)
                                {
                                    out.push(b.clone());
                                }
                            }
                        }
                        for &i in &bi.unhashed {
                            if let Some(b) = slice.get(i)
                                && !apart(b)
                            {
                                out.push(b.clone());
                            }
                        }
                        out
                    });
                    list_steps(cands.len().max(1));
                    cands.iter().any(|b| strictly_identical(b, t))
                }
                None => {
                    let had: LPooled<Vec<Type>> = v.peek(|c| {
                        let slice = if lower { &c.lower[..] } else { c.above.all() };
                        let mut out: LPooled<Vec<Type>> = LPooled::take();
                        out.extend(slice.iter().filter(|b| !apart(b)).cloned());
                        out
                    });
                    list_steps(had.len());
                    had.iter().any(|b| strictly_identical(b, t))
                }
            };
            if dup {
                clear_direct_dup(self, v, t);
                return None;
            }
        }
        match lower {
            true => {
                // what flows into a cell owned by an enclosing arena widens a
                // type the code around this one decides: refused, and not made
                if !v.is_owned() {
                    v.decide(|| Some(t.clone()));
                    return None;
                }
                let above = v.try_write(|c| {
                    c.lower.push(t.clone());
                    SmallVec::<[Type; 1]>::from(c.above.all())
                });
                if above.is_some() {
                    self.note_lower_negatives(v, t);
                }
                above
            }
            false => {
                if matches!(t, Type::Bound(Bound::Concrete | Bound::Function)) {
                    self.has_type_directed = true;
                }
                let lower = v.cell_lower();
                let from_call = self.call_arg_depth > 0;
                let upper_idx = v.peek(|c| c.above.upper().len());
                let kept = if from_call {
                    Kept::CallUpper(t.clone())
                } else {
                    Kept::Upper(t.clone())
                };
                if matches!(self.write(v, kept), WriteOutcome::Applied) && from_call {
                    let key = (v.cell_addr(), upper_idx);
                    if self.call_upper_bounds.insert(key) && self.attempts > 0 {
                        self.call_upper_bounds_log.push((key.0, key.1, true));
                    }
                }
                Some(lower)
            }
        }
    }

    /// Make the write `k` into the cell of `v`, or keep it if `v` is owned by
    /// an enclosing arena.
    fn write(&mut self, v: &TVar, k: Kept) -> WriteOutcome {
        if !v.is_owned() {
            self.kept.push((v.clone(), k));
            return WriteOutcome::Kept;
        }
        match v.try_write(|c| k.make(c)) {
            Some(added) => {
                if let Some(what) = added {
                    self.note(v, what)
                }
                WriteOutcome::Applied
            }
            None => WriteOutcome::Skipped,
        }
    }

    /// Take in the solver of a module's check ([`in_task`]): what it left
    /// for the end of the check, and the writes it kept, made now unless
    /// this one keeps them too.
    fn absorb(&mut self, task: Solving) {
        let Solving {
            prints: _,
            bound_index: _,
            unfolding: _,
            unfolded: _,
            unfold_steps: _,
            relate_depth: _,
            related_epoch: _,
            related: _,
            related_log: _,
            related_keep: _,
            added: _,
            attempts: _,
            held,
            cells,
            made_at,
            called,
            has_type_directed,
            places: _,
            fixing: _,
            singles,
            selects,
            selects_touched,
            select_undo: _,
            fixing_min: _,
            closing: _,
            closing_touched: _,
            strips,
            copied_parts: _,
            resolving: _,
            copied: _,
            copied_schemes: _,
            pending_scheme_from: _,
            pending_var_from: _,
            call_arg_depth: _,
            call_upper_bounds,
            call_upper_bounds_log: _,
            scheming: _,
            walks: _,
            captures: _,
            twins,
            twinned: _,
            mut rigid_twins,
            rigid_twinned: _,
            mut rigid_sinks,
            rigid_sinks_log: _,
            sealed: _,
            decl_sig: _,
            sunk: _,
            through: _,
            deriving: _,
            check_defaulted_labels: _,
            leaves: _,
            signature: _,
            judged,
            compared,
            compared_kinds,
            cycles,
            after,
            asked,
            unifying: _,
            unifying_open: _,
            watching: _,
            def_default_label: _,
            mutable_cells,
            neg_owners,
            neg_owners_log: _,
            mono_captures,
            mono_capture_defs,
            mono_capture_aliases,
            with_shapes,
            with_made,
            with_shapes_undo: _,
            mut kept,
        } = task;
        self.bound_index.clear();
        let select_base = self.selects.len();
        self.selects.extend(selects);
        self.selects_touched
            .extend(selects_touched.into_iter().map(|id| id + select_base));
        if select_base > 0 {
            let mut shifted: LPooled<AHashSet<usize>> = LPooled::take();
            for v in &cells {
                if shifted.insert(v.cell_addr()) {
                    v.try_write(|c| {
                        if let Some(k) = c.solving.as_mut() {
                            for (u, _, _) in &mut k.uses {
                                shift_use(u, select_base);
                            }
                        }
                    });
                }
            }
            for (_, k) in &mut kept {
                if let Kept::Use(u, _, _) = k {
                    shift_use(u, select_base);
                }
            }
        }
        self.held.extend(held);
        self.cells.extend(cells);
        self.made_at.extend(made_at);
        self.called.extend(called);
        self.has_type_directed |= has_type_directed;
        self.singles.extend(singles);
        self.strips.extend(strips);
        self.call_upper_bounds.extend(call_upper_bounds);
        for (k, v) in twins {
            self.twins.entry(k).or_insert(v);
        }
        self.rigid_twins.extend(rigid_twins.drain());
        for (id, sinks) in rigid_sinks.drain() {
            self.rigid_sinks.entry(id).or_default().extend(sinks);
        }
        self.judged.extend(judged);
        self.compared.extend(compared);
        self.compared_kinds.extend(compared_kinds);
        self.cycles.extend(cycles);
        self.after.extend(after);
        self.asked.extend(asked);
        self.mutable_cells.extend(mutable_cells);
        for (addr, owners) in neg_owners {
            let entry = self.neg_owners.entry(addr).or_default();
            for o in owners {
                if !entry.iter().any(|e| e.same_cell(&o)) {
                    entry.push(o);
                }
            }
        }
        self.mono_captures.extend(mono_captures);
        for (id, def) in mono_capture_defs {
            self.mono_capture_defs
                .entry(id)
                .and_modify(|e| e.uses = e.uses.saturating_add(def.uses))
                .or_insert(def);
        }
        self.mono_capture_aliases.extend(mono_capture_aliases);
        for (k, v) in with_shapes {
            let shape = self.with_shapes.entry(k).or_default();
            shape.absorb_from(v);
        }
        self.with_made.extend(with_made);
        for (v, k) in kept {
            match k {
                Kept::Upper(t) => drop(self.record(&v, &t, false)),
                Kept::CallUpper(t) => {
                    self.call_arg_depth += 1;
                    let _ = self.record(&v, &t, false);
                    self.call_arg_depth -= 1;
                }
                Kept::From(u) => self.sent(&v, &u),
                k => drop(self.write(&v, k)),
            }
            self.track(&v)
        }
    }

    /// Whether `f` succeeds; where it does not, every bound it added is
    /// taken back.
    fn attempting<E>(
        &mut self,
        f: impl FnOnce(&mut Self) -> std::result::Result<(), E>,
    ) -> bool {
        self.trying(true, f)
    }

    /// Whether `f` succeeds. What it added is taken back where it fails,
    /// and where it succeeds too unless `keep`.
    fn trying<E>(
        &mut self,
        keep: bool,
        f: impl FnOnce(&mut Self) -> std::result::Result<(), E>,
    ) -> bool {
        let (mark, held) = (self.added.len(), self.held.len());
        let (unfolded, twinned) = (self.unfolded.len(), self.twinned.len());
        let related_log_mark = self.related_log.len();
        let related_epoch_mark = self.related_epoch;
        let (rigid_twinned, rigid_sinks_log) =
            (self.rigid_twinned.len(), self.rigid_sinks_log.len());
        let kept = self.kept.len();
        let (cells_mark, made_at_mark) = (self.cells.len(), self.made_at.len());
        let (called_mark, singles_mark) = (self.called.len(), self.singles.len());
        let selects_mark = self.selects.len();
        let selects_touched_mark = self.selects_touched.len();
        let select_undo_mark = self.select_undo.len();
        let neg_owners_log_mark = self.neg_owners_log.len();
        let call_upper_bounds_log_mark = self.call_upper_bounds_log.len();
        let with_shapes_undo_mark = self.with_shapes_undo.len();
        let (compared_mark, compared_kinds_mark) =
            (self.compared.len(), self.compared_kinds.len());
        let (asked_mark, judged_mark, strips_mark) =
            (self.asked.len(), self.judged.len(), self.strips.len());
        let sunk = self.sunk.clone();
        let has_type_directed = self.has_type_directed;
        let (decl_sig, signature, closing_touched) =
            (self.decl_sig, self.signature, self.closing_touched);
        let unfold_steps =
            (!self.unfolding.is_empty()).then(|| self.unfold_steps.clone());
        self.attempts += 1;
        let fits = f(self).is_ok();
        self.attempts -= 1;
        if !(fits && keep) {
            // CR claude for claude: [bug/medium] A trial that is taken back here leaves
            // its foreign writes behind. In a module task, `Solving::record` on a cell
            // the surrounding code made calls `TVar::decide`, which pushes a
            // `ForeignWrite` onto the arena's `ScopeStack::foreign`, and nothing
            // removes it when the trial fails or was only a probe. `Module::typecheck0`
            // refuses on the first entry, so a module is refused ("the check decides a
            // type the code around the module left open: annotate `h`") because a union
            // member was tried and dropped, though the member it takes writes nothing
            // outside. With `let g = |x: [('a, i64), (null, Array<'b>)]| x; let h = {f:
            // g}` around the module, `super::h.f((null, []))` in it is refused; with
            // each pair's two fields swapped, or with the statement inline, it is
            // accepted, so the verdict depends on field order. Note the length of
            // `foreign` when the trial starts and truncate to it here with the rest.
            // probe:
            // design/review-2026-12-26/repro/t-tvar-a-failed-trial-foreign-write.sh
            // (t-tvar-a-01)
            self.kept.truncate(kept);
            self.held.truncate(held);
            self.unfolded.truncate(unfolded);
            if self.related_epoch != related_epoch_mark {
                self.related.clear();
                self.related_log.clear();
                self.related_keep.clear();
            } else {
                let rstart = related_log_mark.min(self.related_log.len());
                for key in self.related_log.drain(rstart..).rev() {
                    self.related.remove(&key);
                }
            }
            self.cells.truncate(cells_mark);
            self.made_at.truncate(made_at_mark);
            self.called.truncate(called_mark);
            self.singles.truncate(singles_mark);
            self.selects.truncate(selects_mark);
            self.selects_touched.truncate(selects_touched_mark);
            let undone: SmallVec<[select::SelectUndo; 4]> =
                self.select_undo.drain(select_undo_mark..).rev().collect();
            for u in undone {
                self.rollback_select_undo(u);
            }
            for addr in self.neg_owners_log.drain(neg_owners_log_mark..).rev() {
                if let Some(owners) = self.neg_owners.get_mut(&addr) {
                    owners.pop();
                    if owners.is_empty() {
                        self.neg_owners.remove(&addr);
                    }
                }
            }
            for (addr, idx, was_added) in
                self.call_upper_bounds_log.drain(call_upper_bounds_log_mark..).rev()
            {
                if was_added {
                    self.call_upper_bounds.remove(&(addr, idx));
                } else {
                    self.call_upper_bounds.insert((addr, idx));
                }
            }
            for u in self.with_shapes_undo.drain(with_shapes_undo_mark..).rev() {
                match u {
                    WithShapeUndo::Held(k, tags, r) => {
                        if let Some(s) = self.with_shapes.get_mut(&k) {
                            s.pop_held(&tags, &r);
                        }
                    }
                    WithShapeUndo::Joined(k, removed) => {
                        if let Some(s) = self.with_shapes.get_mut(&k) {
                            s.pop_joined(removed);
                        }
                    }
                    WithShapeUndo::Made(k) => {
                        self.with_made.remove(&k);
                    }
                }
            }
            self.compared.truncate(compared_mark);
            self.compared_kinds.truncate(compared_kinds_mark);
            self.asked.truncate(asked_mark);
            self.judged.truncate(judged_mark);
            self.strips.truncate(strips_mark);
            self.sunk = sunk;
            self.has_type_directed = has_type_directed;
            self.decl_sig = decl_sig;
            self.signature = signature;
            self.closing_touched = closing_touched;
            if let Some(steps) = unfold_steps {
                self.unfold_steps = steps;
            }
            for key in self.twinned.drain(twinned..) {
                self.twins.remove(&key);
            }
            for key in self.rigid_twinned.drain(rigid_twinned..) {
                self.rigid_twins.remove(&key);
            }
            for id in self.rigid_sinks_log.drain(rigid_sinks_log..).rev() {
                if let Some(v) = self.rigid_sinks.get_mut(&id) {
                    v.pop();
                    if v.is_empty() {
                        self.rigid_sinks.remove(&id);
                    }
                }
            }
            for (v, what) in self.added.drain(mark..).rev() {
                if matches!(what, Added::Lower | Added::Upper) {
                    self.bound_index
                        .remove(&(v.cell_addr(), matches!(what, Added::Lower)));
                }
                v.try_write(|c| match (what, c.solving.as_mut()) {
                    (Added::Lower, _) => drop(c.lower.pop()),
                    (Added::Upper, _) => c.above.pop_upper(),
                    (Added::Feeder, Some(k)) => drop(k.feeders.pop()),
                    (Added::Sink, Some(k)) => drop(k.sinks.pop()),
                    (Added::From, Some(k)) => k.pop_from(),
                    (Added::Use, Some(k)) => drop(k.uses.pop()),
                    (Added::Met(i), Some(k)) => {
                        if let Some(u) = k.uses.get_mut(i) {
                            u.1 = false;
                        }
                    }
                    (Added::Made, Some(k)) => k.made = false,
                    (Added::Demanded, Some(k)) => k.demanded = false,
                    (Added::Listed, Some(k)) => k.listed = false,
                    (_, None) => (),
                });
            }
        }
        if self.attempts == 0 {
            self.added.clear();
            self.twinned.clear();
            self.rigid_twinned.clear();
            self.rigid_sinks_log.clear();
            self.select_undo.clear();
            self.neg_owners_log.clear();
            self.call_upper_bounds_log.clear();
            self.with_shapes_undo.clear();
            self.related_log.clear();
        }
        fits
    }

    fn note(&mut self, v: &TVar, what: Added) {
        if self.attempts > 0 {
            self.added.push((v.clone(), what))
        }
    }

    fn sent(&mut self, to: &TVar, from: &TVar) {
        if to.same_cell(from) || to.is_bound() {
            return;
        }
        let from_addr = from.cell_addr();
        if !known(to, |k| k.has_from(from_addr)) {
            self.write(to, Kept::From(from.clone()));
        }
        if !to.level().is_generic() && !quantified(to) {
            self.track(to);
        }
    }

    fn track_open_non_generic(&mut self, t: &Type) {
        if t.is_tvar_free() {
            return;
        }
        match t {
            Type::Primitive(_)
            | Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Rigid(_)
            | Type::Param(_)
            | Type::Local(_) => return,
            Type::TVar(v) => {
                if !v.is_bound() {
                    if !v.level().is_generic() && !quantified(v) {
                        self.track(v);
                    }
                    return;
                }
            }
            _ => (),
        }
        for v in open_cells(t) {
            if !v.level().is_generic() && !quantified(&v) {
                self.track(&v);
            }
        }
    }

    fn push_held(&mut self, a: Type, b: Type, scheme: bool) {
        self.track_open_non_generic(&a);
        self.track_open_non_generic(&b);
        // CR claude for claude: [bug/medium] A held entry records no site, so every
        // refusal of one (`place_held`, `could go to more than one member of the
        // union`) comes out with no line and no expression, and a mistake in a.gx is
        // reported as `Error: in file main.gx` alone. Any argument with an undecided
        // type takes this path when the parameter is a union with two members of one
        // shape, or a trait and the argument holds an open cell: `draw([label])` over
        // `[Array<i64>, Array<f64>]`, `Show::show(["a"])`. Keep `self.site()` in the
        // entry, as `strips` and `Comparison` do, and pass those errors through
        // `placed`; the ambiguity refusal should also say what to annotate. probe:
        // design/review-2026-12-26/repro/x-diagnostics-held-no-position.sh
        // (x-diagnostics-01)
        self.held.push((a, b, scheme));
    }

    /// Declare `bound` of the open cell `v`, which nothing has flowed into
    /// yet: every value of it will be one of `bound`.
    pub fn declare(&mut self, v: &TVar, bound: Type) {
        if matches!(bound, Type::Bound(Bound::Concrete | Bound::Function)) {
            self.has_type_directed = true;
        }
        self.bound_index.remove(&(v.cell_addr(), false));
        v.add_cell_constraint(bound);
        self.track(v)
    }

    /// Have `v` among the cells this check fixes.
    pub fn track(&mut self, v: &TVar) {
        if !v.is_owned() {
            return;
        }
        let listed = v.write_cell(|c| {
            std::mem::replace(&mut c.solving.get_or_insert_default().listed, true)
        });
        if !listed {
            self.cells.push(v.clone());
            self.made_at.push(self.site());
            self.note(v, Added::Listed);
        }
    }

    /// The expression being checked, where this check places what it
    /// finds later.
    fn site(&self) -> Option<Made> {
        match self.places {
            true => SITE.with_borrow(|site| site.clone()),
            false => None,
        }
    }

    /// Record that `fn_name` (`bind_id`) was kept monomorphic because it
    /// captured `cap`, tagging only the open non-generic cells created inside
    /// `fn_name` that appear in its signature `t` (following `lower` of owned
    /// cells for returned functions) and would have been generalized.
    pub fn note_monomorphized_capture(
        &mut self,
        mark: ScopeMark,
        bind_id: BindId,
        fn_name: ArcStr,
        cap_id: BindId,
        cap: CompactString,
        t: &Type,
    ) {
        if t.is_tvar_free() {
            return;
        }
        let start = mark.cells.min(self.cells.len());
        let owned: LPooled<AHashSet<usize>> = self.cells[start..]
            .iter()
            .filter(|c| !c.level().is_generic())
            .map(TVar::cell_addr)
            .collect();
        if owned.is_empty() {
            return;
        }
        let mut candidates: SmallVec<[TVar; 8]> = SmallVec::new();
        let mut seen_neg = PinnedKeySet::new();
        generalize::negative_cells_seen(t, true, &mut candidates, &mut seen_neg);
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: SmallVec<[TVar; 4]> = open_cells(t).into_iter().collect();
        while let Some(c) = work.pop() {
            if c.level().is_generic()
                || !owned.contains(&c.cell_addr())
                || !seen_cells.insert(c.cell_addr())
            {
                continue;
            }
            let (lowers, unconstrained) = c.peek(|cell| {
                let un = cell.lower.is_empty()
                    && cell
                        .solving
                        .as_ref()
                        .is_none_or(|k| k.feeders.is_empty() && k.from.is_empty());
                (cell.lower.clone(), un)
            });
            if unconstrained {
                candidates.push(c.clone());
            } else {
                for l in lowers.iter() {
                    generalize::negative_cells_seen(
                        l,
                        true,
                        &mut candidates,
                        &mut seen_neg,
                    );
                }
                inflow_cells(&c, true, false, &mut work);
            }
        }
        let mut tagged = false;
        for c in candidates {
            if !c.level().is_generic() && owned.contains(&c.cell_addr()) {
                let (lower_at_def, upper_at_def) =
                    c.peek(|cell| (cell.lower.len(), cell.above.upper().len()));
                self.mono_captures.entry(c.cell_addr()).or_insert(MonoCapture {
                    bind_id,
                    lower_at_def,
                    upper_at_def,
                });
                tagged = true;
            }
        }
        if tagged {
            let cap_root = self.resolve_mono_alias(cap_id);
            let (fn_name, cap) = match self.mono_capture_defs.get(&cap_root) {
                Some(parent) => (parent.fn_name.clone(), parent.cap.clone()),
                None => (fn_name, cap),
            };
            self.mono_capture_defs.entry(bind_id).or_insert(MonoCaptureDef {
                fn_name,
                cap,
                uses: 0,
            });
        }
    }

    fn resolve_mono_alias(&self, mut id: BindId) -> BindId {
        for _ in 0..16 {
            match self.mono_capture_aliases.get(&id) {
                Some(&next) if next != id => id = next,
                _ => break,
            }
        }
        id
    }

    /// Forward an immutable alias (`let d2 = dbl`, `let d2 = c ~ dbl`) to its
    /// underlying monomorphized-capture binding without counting the alias
    /// definition itself as a use.
    pub fn note_mono_capture_alias(&mut self, alias_id: BindId, target_id: BindId) {
        let root = self.resolve_mono_alias(target_id);
        if let Some(def) = self.mono_capture_defs.get_mut(&root) {
            def.uses = def.uses.saturating_sub(1);
            if alias_id != root {
                self.mono_capture_aliases.insert(alias_id, root);
            }
        }
    }

    /// Record a syntactic read of `bind_id` during checking so the
    /// monomorphized-capture note fires only when the function itself was used
    /// at more than one site.
    pub fn note_mono_capture_use(&mut self, bind_id: BindId) {
        let root = self.resolve_mono_alias(bind_id);
        if let Some(def) = self.mono_capture_defs.get_mut(&root) {
            def.uses = def.uses.saturating_add(1);
        }
    }

    /// The undecided binding that kept `bind_id` (or the monomorphized function
    /// it aliases) from generalizing, if any.
    pub fn mono_capture_cap(&self, bind_id: BindId) -> Option<CompactString> {
        let root = self.resolve_mono_alias(bind_id);
        self.mono_capture_defs.get(&root).map(|d| d.cap.clone())
    }

    fn has_two_distinct(bounds: &[Type], extra: Option<&Type>) -> bool {
        let mut first: Option<Type> = None;
        for t in bounds.iter().chain(extra) {
            let d = deep(t);
            if matches!(d, Type::Bottom | Type::TVar(_)) {
                continue;
            }
            match &first {
                None => first = Some(d),
                Some(f) if !strictly_identical(f, &d) => return true,
                Some(_) => (),
            }
        }
        false
    }

    fn mono_capture_conflicted(
        &self,
        v: &TVar,
        incoming_lower: Option<&Type>,
        incoming_upper: Option<&Type>,
    ) -> bool {
        let Some(info) = self.mono_captures.get(&v.cell_addr()) else {
            return false;
        };
        if self.mono_capture_defs.get(&info.bind_id).is_none_or(|d| d.uses < 2) {
            return false;
        }
        v.peek(|cell| {
            let lowers = &cell.lower[info.lower_at_def.min(cell.lower.len())..];
            let upper = cell.above.upper();
            let uppers = &upper[info.upper_at_def.min(upper.len())..];
            Self::has_two_distinct(lowers, incoming_lower)
                || Self::has_two_distinct(uppers, incoming_upper)
        })
    }

    pub(super) fn mono_capture_for(
        &self,
        t: &Type,
        incoming_lower: Option<&Type>,
        incoming_upper: Option<&Type>,
    ) -> Option<TVar> {
        fn push_raw_tvars(t: &Type, out: &mut SmallVec<[TVar; 4]>) {
            match t {
                Type::TVar(u) => out.push(u.clone()),
                _ => t.for_each_child(&mut |c| push_raw_tvars(c, out)),
            }
        }
        if self.mono_captures.is_empty() {
            return None;
        }
        let Type::TVar(root) = t else { return None };
        if self.mono_capture_conflicted(root, incoming_lower, incoming_upper) {
            return Some(root.clone());
        }
        let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([root.clone()]);
        while let Some(v) = work.pop() {
            if seen.len() >= 32 || seen.contains(&v.cell_addr()) {
                continue;
            }
            seen.push(v.cell_addr());
            if !v.same_cell(root) && self.mono_capture_conflicted(&v, None, None) {
                return Some(v);
            }
            // Walk provenance without skipping cells already bound during
            // `fix()`: `release()` has not run yet, so their bounds stay intact.
            v.peek(|c| {
                for l in c.lower.iter() {
                    push_raw_tvars(l, &mut work);
                }
                if let Some(k) = &c.solving {
                    for f in k.feeders.iter().chain(k.from.iter()) {
                        work.push(f.clone());
                    }
                }
            });
        }
        None
    }

    pub(super) fn mono_capture_told(&self, v: &TVar, e: anyhow::Error) -> anyhow::Error {
        let Some(info) = self.mono_captures.get(&v.cell_addr()) else {
            return e;
        };
        let Some(MonoCaptureDef { fn_name, cap, .. }) =
            self.mono_capture_defs.get(&info.bind_id)
        else {
            return e;
        };
        if e.chain().any(|c| {
            c.downcast_ref::<crate::expr::Told>().is_some_and(|t| {
                t.lines().any(|l| l.contains("was not generalized because it captures"))
            })
        }) {
            return e;
        }
        crate::expr::Told::over(
            e,
            &format_compact!(
                "`{fn_name}` was not generalized because it captures `{cap}` whose type \
                 is not yet decided: annotate `{cap}` where it is bound"
            ),
        )
    }

    /// `e`, a refusal found fixing or judging the cell `v`, placed where
    /// `v` was first bounded unless it says where it arose.
    fn placed_at(&self, v: &TVar, e: anyhow::Error) -> anyhow::Error {
        let e = match self.cells.iter().position(|c| c.same_cell(v)) {
            Some(i) => placed(&self.made_at[i], e),
            None => e,
        };
        match self.mono_capture_for(&Type::TVar(v.clone()), None, None) {
            Some(u) => self.mono_capture_told(&u, e),
            None => e,
        }
    }

    /// Snapshot of solver table lengths: a definition's closing passes inspect
    /// only what was created or touched after its mark.
    pub fn mark(&self) -> ScopeMark {
        ScopeMark {
            cells: self.cells.len(),
            held: self.held.len(),
            strips: self.strips.len(),
            selects: self.selects.len(),
            selects_touched: self.selects_touched.len(),
            compared: self.compared.len(),
            compared_kinds: self.compared_kinds.len(),
            asked: self.asked.len(),
            kept: self.kept.len(),
            judged: self.judged.len(),
            singles: self.singles.len(),
        }
    }

    pub(super) fn touch_select(&mut self, id: usize) {
        if self.selects_touched.last() != Some(&id) {
            self.selects_touched.push(id);
        }
    }

    /// Unique select ids created or mutated since `mark`.
    pub(super) fn selects_since(&self, mark: ScopeMark) -> LPooled<Vec<usize>> {
        let sel_start = mark.selects.min(self.selects.len());
        let touch_start = mark.selects_touched.min(self.selects_touched.len());
        let mut out: LPooled<Vec<usize>> = LPooled::take();
        if sel_start == 0 {
            out.extend(0..self.selects.len());
            return out;
        }
        let mut seen: Option<LPooled<AHashSet<usize>>> = None;
        for &id in &self.selects_touched[touch_start..] {
            if id < sel_start {
                let s = seen.get_or_insert_with(LPooled::take);
                if s.insert(id) {
                    out.push(id);
                }
            }
        }
        out.extend(sel_start..self.selects.len());
        out
    }

    pub(super) fn any_select_since(
        &self,
        mark: ScopeMark,
        mut pred: impl FnMut(usize) -> bool,
    ) -> bool {
        let sel_start = mark.selects.min(self.selects.len());
        if (sel_start..self.selects.len()).any(&mut pred) {
            return true;
        }
        let touch_start = mark.selects_touched.min(self.selects_touched.len());
        self.selects_touched[touch_start..]
            .iter()
            .copied()
            .filter(|&id| id < sel_start)
            .any(pred)
    }

    pub(super) fn note_lower_negatives(&mut self, owner: &TVar, t: &Type) {
        if t.is_tvar_free() {
            return;
        }
        match t {
            Type::Primitive(_)
            | Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Rigid(_)
            | Type::Param(_)
            | Type::Local(_) => return,
            Type::TVar(w) if !w.is_bound() => return,
            _ => (),
        }
        let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells_of(t, true, &mut neg);
        for u in neg {
            if !quantified(&u) && !u.level().is_generic() {
                let addr = u.cell_addr();
                let entry = self.neg_owners.entry(addr).or_default();
                if !entry.iter().any(|o| o.same_cell(owner)) {
                    entry.push(owner.clone());
                    if self.attempts > 0 {
                        self.neg_owners_log.push(addr);
                    }
                }
            }
        }
    }

    pub(super) fn has_live_neg_owner(&self, addr: usize, max_depth: u32) -> bool {
        self.neg_owners.get(&addr).is_some_and(|owners| {
            owners.iter().any(|o| {
                o.is_open()
                    && !quantified(o)
                    && !o.level().is_generic()
                    && o.level().depth() <= max_depth
            })
        })
    }

    /// The declared variable `v` is its scheme's from here on: its
    /// definition has closed, so it is no constant any more.
    pub fn own(&mut self, v: &TVar) {
        if !v.is_bound() {
            known_mut(v, |k| k.quantified = true);
            v.generalize()
        }
    }

    /// Bind an untouched placeholder cell directly to `resolved` so an
    /// unreferenced `Ref` placeholder does not enter `self.cells` or record
    /// phantom negative owners; falls back to `constrain(resolved, held)` if
    /// `held` has already been constrained or inside a speculative attempt.
    pub fn resolve_placeholder(
        &mut self,
        env: &Env,
        held: &Type,
        resolved: &Type,
    ) -> Result<()> {
        if self.attempts == 0
            && let Type::TVar(v) = held
            && !matches!(resolved, Type::TVar(u) if u.same_cell(v))
            && v.is_owned()
            && v.peek(|c| {
                c.binding.is_none()
                    && c.solving.is_none()
                    && c.lower.is_empty()
                    && c.above.is_empty()
            })
        {
            v.try_write(|c| c.set_binding(Some(resolved.clone())));
            return Ok(());
        }
        self.constrain(env, resolved, held)
    }

    /// The check is over: give up what it learned of each cell it
    /// decided ([`release`]).
    fn release(&self) {
        self.cells.iter().filter(|v| v.is_bound()).for_each(release)
    }

    /// The operands of a comparison: one's type holds the other's, or,
    /// for an ordering, both are numbers; judged once both are decided, by
    /// each instance where a generic definition's variables decide them.
    pub fn compare(&mut self, a: Type, b: Type, ordered: bool) {
        self.track_open_non_generic(&a);
        self.track_open_non_generic(&b);
        let made = self.site();
        self.compared.push(Comparison { a, b, ordered, made })
    }

    pub(super) fn add_rigid_sink(&mut self, id: RigidId, sink: TVar) {
        self.rigid_sinks.entry(id).or_default().push(sink);
        if self.attempts > 0 {
            self.rigid_sinks_log.push(id);
        }
    }

    /// Move outer sink cells collected for `group_id`'s rigid variables onto
    /// their corresponding declared `TVar`s and drop `group_id`'s rigid twins.
    pub fn flush_rigid_sinks(&mut self, group_id: RigidGroupId, declared: &[TVar]) {
        let matching: SmallVec<[RigidId; 4]> =
            self.rigid_sinks.keys().copied().filter(|id| id.0 == group_id).collect();
        for id in matching {
            if let Some(sinks) = self.rigid_sinks.remove(&id)
                && let Some(tv) = declared.get(id.1 as usize)
            {
                for sink in sinks {
                    self.write(tv, Kept::Sink(sink));
                }
            }
        }
        self.rigid_twins.retain(|&(id, _), _| id.0 != group_id);
    }

    /// Replace every `Type::Rigid(r)` of `group_id` across solver state and
    /// cells created since `mark` (plus `roots`) with `Type::TVar(replacement[r.slot()])`.
    pub fn unskolemize_since(
        &mut self,
        mark: ScopeMark,
        group_id: RigidGroupId,
        replacement: &[TVar],
        roots: &[&Type],
    ) {
        self.unskolemize_since_with_graphs(
            mark,
            group_id,
            replacement,
            roots,
            &mut LPooled::take(),
        );
    }

    pub fn unskolemize_since_with_graphs(
        &mut self,
        mark: ScopeMark,
        group_id: RigidGroupId,
        replacement: &[TVar],
        roots: &[&Type],
        graphs: &mut SchemeRemapMap,
    ) {
        self.rewrite_since(mark, roots, replacement, graphs, None, |t, g, m| {
            t.unskolemize_memo(group_id, replacement, g, m)
        });
    }

    /// Replace every sealed scheme `TVar` in `map` across solver state and
    /// unsealed cells created since `mark` (plus `roots`) with its `Type::Scheme`.
    pub fn seal_since(
        &mut self,
        mark: ScopeMark,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        roots: &[&Type],
    ) {
        self.rewrite_since(mark, roots, &[], graphs, Some(map), |t, g, m| {
            t.seal_with_memo(map, g, m)
        });
    }

    fn rewrite_since(
        &mut self,
        mark: ScopeMark,
        roots: &[&Type],
        extra_cells: &[TVar],
        graphs: &mut SchemeRemapMap,
        sealed_map: Option<&AHashMap<usize, Type>>,
        mut rewrite: impl FnMut(&Type, &mut SchemeRemapMap, &mut RewriteMemo) -> Option<Type>,
    ) {
        let mut memo = RewriteMemo::new();
        let rw_ty = |t: &mut Type,
                     graphs: &mut SchemeRemapMap,
                     memo: &mut RewriteMemo,
                     rewrite: &mut dyn FnMut(
            &Type,
            &mut SchemeRemapMap,
            &mut RewriteMemo,
        ) -> Option<Type>|
         -> bool {
            match rewrite(t, graphs, memo) {
                Some(u) => {
                    *t = u;
                    true
                }
                None => false,
            }
        };
        let rw_tmpl = |of: &mut Arc<select::Template>,
                       graphs: &mut SchemeRemapMap,
                       memo: &mut RewriteMemo,
                       rewrite: &mut dyn FnMut(
            &Type,
            &mut SchemeRemapMap,
            &mut RewriteMemo,
        ) -> Option<Type>|
         -> bool {
            match of.map_types(&mut |t| rewrite(t, graphs, memo)) {
                Some(nt) => {
                    *of = Arc::new(nt);
                    true
                }
                None => false,
            }
        };
        let rw_use = |u: &mut Use,
                      graphs: &mut SchemeRemapMap,
                      memo: &mut RewriteMemo,
                      rewrite: &mut dyn FnMut(
            &Type,
            &mut SchemeRemapMap,
            &mut RewriteMemo,
        ) -> Option<Type>|
         -> bool {
            match u {
                Use::Routed(_, of) => rw_tmpl(of, graphs, memo, rewrite),
                Use::Method { typings, args, out, throws, .. } => {
                    let mut changed = false;
                    if let Some(nt) =
                        Type::cow_slice(typings, |t| rewrite(t, graphs, memo))
                    {
                        *typings = nt;
                        changed = true;
                    }
                    for (_, t) in args.iter_mut() {
                        changed |= rw_ty(t, graphs, memo, rewrite);
                    }
                    changed |= rw_ty(out, graphs, memo, rewrite);
                    changed |= rw_ty(throws, graphs, memo, rewrite);
                    changed
                }
                Use::Field { out, .. }
                | Use::Index { out, .. }
                | Use::Element { out } => rw_ty(out, graphs, memo, rewrite),
                Use::Call { args, out, throws } => {
                    let mut changed = false;
                    for (_, t) in args.iter_mut() {
                        changed |= rw_ty(t, graphs, memo, rewrite);
                    }
                    changed |= rw_ty(out, graphs, memo, rewrite);
                    changed |= rw_ty(throws, graphs, memo, rewrite);
                    changed
                }
                Use::With { fields, out } => {
                    let mut changed = false;
                    for (_, t) in fields.iter_mut() {
                        changed |= rw_ty(t, graphs, memo, rewrite);
                    }
                    changed |= rw_ty(out, graphs, memo, rewrite);
                    changed
                }
                Use::Write { value } => rw_ty(value, graphs, memo, rewrite),
                Use::Select(_) => false,
            }
        };
        let rw_left = |l: &mut Left,
                       graphs: &mut SchemeRemapMap,
                       memo: &mut RewriteMemo,
                       rewrite: &mut dyn FnMut(
            &Type,
            &mut SchemeRemapMap,
            &mut RewriteMemo,
        ) -> Option<Type>|
         -> bool {
            match l {
                Left::Held(p) => {
                    let a = rewrite(&p.0, graphs, memo);
                    let b = rewrite(&p.1, graphs, memo);
                    if a.is_some() || b.is_some() {
                        *p = Arc::new((
                            a.unwrap_or_else(|| p.0.clone()),
                            b.unwrap_or_else(|| p.1.clone()),
                        ));
                        true
                    } else {
                        false
                    }
                }
                Left::Compared(p) => {
                    let a = rewrite(&p.0, graphs, memo);
                    let b = rewrite(&p.1, graphs, memo);
                    if a.is_some() || b.is_some() {
                        *p = Arc::new((
                            a.unwrap_or_else(|| p.0.clone()),
                            b.unwrap_or_else(|| p.1.clone()),
                            p.2,
                        ));
                        true
                    } else {
                        false
                    }
                }
                Left::Asked(a) => {
                    let t = rewrite(&a.0, graphs, memo);
                    let mut p_changed = false;
                    let preds: SmallVec<[Type; 1]> =
                        a.1.iter()
                            .map(|p| match rewrite(p, graphs, memo) {
                                Some(u) => {
                                    p_changed = true;
                                    u
                                }
                                None => p.clone(),
                            })
                            .collect();
                    if t.is_some() || p_changed {
                        *a = Arc::new(Asked(
                            t.unwrap_or_else(|| a.0.clone()),
                            preds,
                            a.2.clone(),
                        ));
                        true
                    } else {
                        false
                    }
                }
                Left::Waiting(of, w) => {
                    let c1 = rw_tmpl(of, graphs, memo, rewrite);
                    let c2 = rw_ty(w, graphs, memo, rewrite);
                    c1 || c2
                }
                Left::Single(_) => false,
            }
        };
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashSet<NodeKey>> = LPooled::take();
        let mut seen_graphs: LPooled<AHashSet<SchemeGraphId>> = LPooled::take();
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        let mut to_rewrite: LPooled<Vec<TVar>> = LPooled::take();
        // CR claude for claude: [structure/low] `push_cells` is `collect` in
        // `rewrite_reachable_cells` (typ/rigid.rs) again, and the rewrite of each
        // cell's binding, bounds and lower bounds further down is that function's
        // second half again. Both run when a definition closes, this one from the
        // solver's records and the other from the definition's table, and a cell both
        // reach must come out the same from either. The uses, `left`, links and noted
        // negatives are this function's own. Two smaller differences look like drift:
        // the other copy pins the nodes it has seen where this one keeps bare keys, and
        // it skips every cell in the sealed map where this one skips only those still
        // `quantified`. A collector struct holding the seen sets and the work list,
        // with one `push` and the skip left to the caller, and one function giving a
        // cell's rewritten binding, bounds and lower bounds would serve both, and would
        // replace the five-argument calls that fill this function. Found by reading;
        // not run. (x-dup-08)
        fn push_cells(
            t: &Type,
            seen_cells: &mut AHashSet<usize>,
            seen_nodes: &mut AHashSet<NodeKey>,
            seen_graphs: &mut AHashSet<SchemeGraphId>,
            work: &mut Vec<TVar>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if seen_cells.insert(tv.cell_addr()) {
                        work.push(tv.clone());
                    }
                }
                Type::Scheme(sr) => {
                    if sr.has_external_vars() && seen_graphs.insert(sr.graph.id()) {
                        sr.graph.for_each_external(&mut |ext| {
                            push_cells(ext, seen_cells, seen_nodes, seen_graphs, work)
                        });
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if t.part_key().is_some_and(|k| !seen_nodes.insert(k)) => (),
                t => t.for_each_child(&mut |c| {
                    push_cells(c, seen_cells, seen_nodes, seen_graphs, work)
                }),
            })
        }
        let push_tmpl = |of: &select::Template,
                         seen_cells: &mut AHashSet<usize>,
                         work: &mut Vec<TVar>| {
            let mut pcells = SmallVec::new();
            of.cells(&mut pcells);
            for pc in pcells {
                if seen_cells.insert(pc.cell_addr()) {
                    work.push(pc);
                }
            }
        };
        let held_start = mark.held.min(self.held.len());
        let strips_start = mark.strips.min(self.strips.len());
        let compared_start = mark.compared.min(self.compared.len());
        let compared_kinds_start = mark.compared_kinds.min(self.compared_kinds.len());
        let asked_start = mark.asked.min(self.asked.len());
        let kept_start = mark.kept.min(self.kept.len());
        let cells_start = mark.cells.min(self.cells.len());
        let judged_start = mark.judged.min(self.judged.len());
        let singles_start = mark.singles.min(self.singles.len());
        let select_ids = self.selects_since(mark);
        // Collect every reachable cell before mutating any solver field or
        // cell so no `Arc` drops while `seen_nodes` is populated.
        for (a, b, _) in self.held[held_start..].iter() {
            push_cells(a, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
            push_cells(b, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
        }
        for (op, out, raised, _, _) in self.strips[strips_start..].iter() {
            push_cells(op, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
            push_cells(
                out,
                &mut seen_cells,
                &mut seen_nodes,
                &mut seen_graphs,
                &mut work,
            );
            if let Some(r) = raised {
                push_cells(
                    r,
                    &mut seen_cells,
                    &mut seen_nodes,
                    &mut seen_graphs,
                    &mut work,
                );
            }
        }
        for c in self.compared[compared_start..]
            .iter()
            .chain(self.compared_kinds[compared_kinds_start..].iter())
        {
            push_cells(
                &c.a,
                &mut seen_cells,
                &mut seen_nodes,
                &mut seen_graphs,
                &mut work,
            );
            push_cells(
                &c.b,
                &mut seen_cells,
                &mut seen_nodes,
                &mut seen_graphs,
                &mut work,
            );
        }
        for a in self.asked[asked_start..].iter() {
            push_cells(
                &a.0,
                &mut seen_cells,
                &mut seen_nodes,
                &mut seen_graphs,
                &mut work,
            );
            for p in a.1.iter() {
                push_cells(
                    p,
                    &mut seen_cells,
                    &mut seen_nodes,
                    &mut seen_graphs,
                    &mut work,
                );
            }
        }
        for &id in select_ids.iter() {
            let s = &self.selects[id];
            push_tmpl(&s.template, &mut seen_cells, &mut work);
            for t in s.waiting.iter().chain(s.seen.iter()).chain(s.scrutinees.iter()) {
                push_cells(
                    t,
                    &mut seen_cells,
                    &mut seen_nodes,
                    &mut seen_graphs,
                    &mut work,
                );
            }
        }
        for (cell, k) in self.kept[kept_start..].iter() {
            if seen_cells.insert(cell.cell_addr()) {
                work.push(cell.clone());
            }
            match k {
                Kept::Upper(t) | Kept::CallUpper(t) => push_cells(
                    t,
                    &mut seen_cells,
                    &mut seen_nodes,
                    &mut seen_graphs,
                    &mut work,
                ),
                Kept::Use(u, _, _) => {
                    u.each(&mut |t| {
                        push_cells(
                            t,
                            &mut seen_cells,
                            &mut seen_nodes,
                            &mut seen_graphs,
                            &mut work,
                        )
                    });
                    if let Use::Routed(_, of) = u {
                        push_tmpl(of, &mut seen_cells, &mut work);
                    }
                }
                _ => (),
            }
        }
        for (k, shape) in self.with_shapes.iter() {
            if sealed_map.is_some_and(|m| m.contains_key(&k.0)) {
                continue;
            }
            let held = shape.held.iter().map(|(_, t)| t);
            for t in held.chain(shape.joined.iter().map(|(_, t)| t)) {
                push_cells(
                    t,
                    &mut seen_cells,
                    &mut seen_nodes,
                    &mut seen_graphs,
                    &mut work,
                );
            }
        }
        for r in roots {
            push_cells(r, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
        }
        for tv in self.cells[cells_start..]
            .iter()
            .chain(extra_cells.iter())
            .chain(self.judged[judged_start..].iter())
            .chain(self.singles[singles_start..].iter())
        {
            if seen_cells.insert(tv.cell_addr()) {
                work.push(tv.clone());
            }
        }
        while let Some(tv) = work.pop() {
            if sealed_map.is_some_and(|m| m.contains_key(&tv.cell_addr()))
                && quantified(&tv)
            {
                continue;
            }
            tv.peek(|c| {
                if let Some(b) = &c.binding {
                    push_cells(
                        b,
                        &mut seen_cells,
                        &mut seen_nodes,
                        &mut seen_graphs,
                        &mut work,
                    );
                }
                for b in c.above.all().iter() {
                    push_cells(
                        b,
                        &mut seen_cells,
                        &mut seen_nodes,
                        &mut seen_graphs,
                        &mut work,
                    );
                }
                for l in c.lower.iter() {
                    push_cells(
                        l,
                        &mut seen_cells,
                        &mut seen_nodes,
                        &mut seen_graphs,
                        &mut work,
                    );
                }
                if let Some(k) = c.solving.as_ref() {
                    for f in k.feeders.iter().chain(k.sinks.iter()).chain(k.from.iter()) {
                        if !sealed_map.is_some_and(|m| m.contains_key(&f.cell_addr()))
                            && seen_cells.insert(f.cell_addr())
                        {
                            work.push(f.clone());
                        }
                    }
                    for (u, _, _) in k.uses.iter() {
                        u.each(&mut |t| {
                            push_cells(
                                t,
                                &mut seen_cells,
                                &mut seen_nodes,
                                &mut seen_graphs,
                                &mut work,
                            )
                        });
                        if let Use::Routed(_, of) = u {
                            push_tmpl(of, &mut seen_cells, &mut work);
                        }
                    }
                    for l in k.left.iter() {
                        match l {
                            Left::Held(p) => {
                                push_cells(
                                    &p.0,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                                push_cells(
                                    &p.1,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                            }
                            Left::Compared(p) => {
                                push_cells(
                                    &p.0,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                                push_cells(
                                    &p.1,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                            }
                            Left::Asked(a) => {
                                push_cells(
                                    &a.0,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                                for p in a.1.iter() {
                                    push_cells(
                                        p,
                                        &mut seen_cells,
                                        &mut seen_nodes,
                                        &mut seen_graphs,
                                        &mut work,
                                    );
                                }
                            }
                            Left::Single(u) => {
                                if seen_cells.insert(u.cell_addr()) {
                                    work.push(u.clone());
                                }
                            }
                            Left::Waiting(of, w) => {
                                push_tmpl(of, &mut seen_cells, &mut work);
                                push_cells(
                                    w,
                                    &mut seen_cells,
                                    &mut seen_nodes,
                                    &mut seen_graphs,
                                    &mut work,
                                );
                            }
                        }
                    }
                }
            });
            to_rewrite.push(tv);
        }
        drop(seen_nodes);
        drop(seen_graphs);
        for (a, b, _) in self.held[held_start..].iter_mut() {
            rw_ty(a, graphs, &mut memo, &mut rewrite);
            rw_ty(b, graphs, &mut memo, &mut rewrite);
        }
        for (op, out, raised, _, _) in self.strips[strips_start..].iter_mut() {
            rw_ty(op, graphs, &mut memo, &mut rewrite);
            rw_ty(out, graphs, &mut memo, &mut rewrite);
            if let Some(r) = raised {
                rw_ty(r, graphs, &mut memo, &mut rewrite);
            }
        }
        for c in self.compared[compared_start..]
            .iter_mut()
            .chain(self.compared_kinds[compared_kinds_start..].iter_mut())
        {
            rw_ty(&mut c.a, graphs, &mut memo, &mut rewrite);
            rw_ty(&mut c.b, graphs, &mut memo, &mut rewrite);
        }
        for a in self.asked[asked_start..].iter_mut() {
            let t = rewrite(&a.0, graphs, &mut memo);
            let mut p_changed = false;
            let preds: SmallVec<[Type; 1]> =
                a.1.iter()
                    .map(|p| match rewrite(p, graphs, &mut memo) {
                        Some(u) => {
                            p_changed = true;
                            u
                        }
                        None => p.clone(),
                    })
                    .collect();
            if t.is_some() || p_changed {
                *a =
                    Arc::new(Asked(t.unwrap_or_else(|| a.0.clone()), preds, a.2.clone()));
            }
        }
        for &id in select_ids.iter() {
            let s = &mut self.selects[id];
            rw_tmpl(&mut s.template, graphs, &mut memo, &mut rewrite);
            for t in s
                .waiting
                .iter_mut()
                .chain(s.seen.iter_mut())
                .chain(s.scrutinees.iter_mut())
            {
                rw_ty(t, graphs, &mut memo, &mut rewrite);
            }
        }
        for (_, k) in self.kept[kept_start..].iter_mut() {
            match k {
                Kept::Upper(t) | Kept::CallUpper(t) => {
                    rw_ty(t, graphs, &mut memo, &mut rewrite);
                }
                Kept::Use(u, _, _) => {
                    rw_use(u, graphs, &mut memo, &mut rewrite);
                }
                _ => (),
            }
        }
        for (_, shape) in self
            .with_shapes
            .iter_mut()
            .filter(|(k, _)| !sealed_map.is_some_and(|m| m.contains_key(&k.0)))
        {
            let held = shape.held.iter_mut().map(|(_, t)| t);
            for t in held.chain(shape.joined.iter_mut().map(|(_, t)| t)) {
                rw_ty(t, graphs, &mut memo, &mut rewrite);
            }
            shape.held_index = None;
        }
        let mut renewed: LPooled<Vec<(NodeKey, (RecordKind, Type))>> = LPooled::take();
        self.with_made.retain(|_, (kind, t)| {
            let new = rewrite(t, graphs, &mut memo);
            renewed
                .extend(new.iter().filter_map(|t| {
                    t.part_key().map(|k| (k, (kind.clone(), t.clone())))
                }));
            new.is_none()
        });
        self.with_made.extend(renewed.drain(..));
        let mut bumped_ground = false;
        for tv in to_rewrite.drain(..) {
            let update = tv.peek(|c| {
                let above = c.above.all();
                let new_binding =
                    c.binding.as_ref().and_then(|b| rewrite(b, graphs, &mut memo));
                let mut new_above: Option<SmallVec<[Type; 2]>> = None;
                for (i, b) in above.iter().enumerate() {
                    if let Some(u) = rewrite(b, graphs, &mut memo) {
                        let v =
                            new_above.get_or_insert_with(|| SmallVec::from(&above[..i]));
                        v.push(u);
                    } else if let Some(v) = &mut new_above {
                        v.push(b.clone());
                    }
                }
                let mut new_lower: Option<SmallVec<[Type; 1]>> = None;
                for (i, l) in c.lower.iter().enumerate() {
                    if let Some(u) = rewrite(l, graphs, &mut memo) {
                        let v = new_lower
                            .get_or_insert_with(|| SmallVec::from(&c.lower[..i]));
                        v.push(u);
                    } else if let Some(v) = &mut new_lower {
                        v.push(l.clone());
                    }
                }
                let mut new_uses: Option<SmallVec<[(Use, bool, Option<Made>); 1]>> = None;
                let mut new_left: Option<SmallVec<[Left; 0]>> = None;
                let mut prune_links = false;
                if let Some(k) = c.solving.as_ref() {
                    if let Some(m) = sealed_map {
                        prune_links = k
                            .feeders
                            .iter()
                            .chain(k.sinks.iter())
                            .chain(k.from.iter())
                            .any(|f| m.contains_key(&f.cell_addr()));
                    }
                    for (i, (u, fl, md)) in k.uses.iter().enumerate() {
                        let mut uc = u.clone();
                        if rw_use(&mut uc, graphs, &mut memo, &mut rewrite) {
                            let v = new_uses
                                .get_or_insert_with(|| SmallVec::from(&k.uses[..i]));
                            v.push((uc, *fl, md.clone()));
                        } else if let Some(v) = &mut new_uses {
                            v.push((uc, *fl, md.clone()));
                        }
                    }
                    for (i, l) in k.left.iter().enumerate() {
                        let mut lc = l.clone();
                        if rw_left(&mut lc, graphs, &mut memo, &mut rewrite) {
                            let v = new_left
                                .get_or_insert_with(|| SmallVec::from(&k.left[..i]));
                            v.push(lc);
                        } else if let Some(v) = &mut new_left {
                            v.push(lc);
                        }
                    }
                }
                if new_binding.is_some()
                    || new_above.is_some()
                    || new_lower.is_some()
                    || new_uses.is_some()
                    || new_left.is_some()
                    || prune_links
                {
                    Some((
                        c.binding.is_some(),
                        new_binding,
                        new_above,
                        new_lower,
                        new_uses,
                        new_left,
                        prune_links,
                    ))
                } else {
                    None
                }
            });
            if let Some((
                had_binding,
                new_binding,
                new_above,
                new_lower,
                new_uses,
                new_left,
                prune_links,
            )) = update
            {
                if had_binding
                    && (new_binding.is_some()
                        || new_above.is_some()
                        || new_lower.is_some())
                    && !bumped_ground
                {
                    crate::typ::tvar::bump_ground_epoch();
                    bumped_ground = true;
                }
                if let Some(ref ls) = new_lower {
                    for l in ls.iter() {
                        self.note_lower_negatives(&tv, l);
                    }
                }
                if new_above.is_some() {
                    self.bound_index.remove(&(tv.cell_addr(), false));
                }
                if new_lower.is_some() {
                    self.bound_index.remove(&(tv.cell_addr(), true));
                }
                tv.try_write(|c| {
                    if let Some(b) = new_binding {
                        c.set_binding(Some(b));
                    }
                    if let Some(a) = new_above {
                        c.above.replace_all(a);
                    }
                    if let Some(l) = new_lower {
                        c.lower = l;
                    }
                    if let Some(k) = c.solving.as_mut() {
                        if let Some(uses_v) = new_uses {
                            k.uses = uses_v;
                        }
                        if let Some(left_v) = new_left {
                            k.left = left_v;
                        }
                        if prune_links && let Some(m) = sealed_map {
                            k.feeders.retain(|f| !m.contains_key(&f.cell_addr()));
                            k.sinks.retain(|f| !m.contains_key(&f.cell_addr()));
                            k.from.retain(|f| !m.contains_key(&f.cell_addr()));
                            if let Some(set) = &mut k.from_addrs {
                                set.retain(|addr| !m.contains_key(addr));
                            }
                        }
                    }
                });
            }
        }
    }
}
