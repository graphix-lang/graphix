//! Inference by bounds. While a definition is checked no variable is
//! bound: what flows into a variable is a lower bound of its cell, what a
//! use demands of it an upper bound (a constraint), and each new bound is
//! met with the bounds already on the other side, so the bounds are always
//! consistent with each other.

use crate::{
    Gc, GcSlice, LambdaId, SourcePosition,
    env::{Env, TraitMethodRef},
    expr::{At, Expr, ModPath, Origin, Told, WrittenAt},
    gc::Trace,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, CoreTrait, DefaultType, FnArgKind, FnArgType, FnType,
        Mutability, NodeKey, Open, PrintFlag, TVar, Type, TypeRef, cell_hash, node_addr,
        node_hash,
        setops::{WALK_PAIRS, strictly_identical, union_identical},
        tvar::{AtLevel, Fresh, Level, ShortName, TaskId, bind_epoch, current_task},
        variance,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    fmt::{self, Write},
    ops::ControlFlow,
    sync::LazyLock,
};
use triomphe::Arc;

mod image;
mod select;
pub use select::{Arm, FALSE, Pat, TRUE, Template, admitted, unsplit};

thread_local! {
    /// The solver of the check this thread is running, where the check is
    /// by bounds.
    static ACTIVE: RefCell<Option<Solving>> = const { RefCell::new(None) };
    /// How many cells the old relation has bound since [`begin`]: under a
    /// check by bounds each is a node not yet asking the solver.
    static BOUND_BY_OLD: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
    /// Where the expression being checked is written ([`Site`]).
    static SITE: RefCell<Option<Made>> = const { RefCell::new(None) };
    /// Whether [`BOUND_BY_OLD`] counts for a build ([`Build`]) or a check.
    static BUILDING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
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
        // a declared variable is read by its bound, which that relation
        // does
        Type::TVar(tv) if tv.is_rigid() => false,
        Type::TVar(tv) => {
            let cell = tv.cell();
            let c = cell.read();
            c.binding.is_none() && c.solving.as_ref().is_some_and(|k| !k.only_from())
        }
        _ => false,
    }
}

/// Begin a check by bounds on this thread: until [`end`], what a node
/// asks of two types ([`Type::check_contains`], [`Type::contains`]) is
/// asked of the solver.
pub fn begin() {
    ACTIVE.set(Some(Solving { places: true, ..Solving::default() }));
    if !BUILDING.get() {
        BOUND_BY_OLD.set(Some(0))
    }
}

/// A check by bounds from its input's compile on: one [`begin`]s where
/// none is running, and is [`abandon`]ed when this drops unless [`end`]
/// ended it.
pub struct Check(bool);

impl Check {
    pub fn begin() -> Self {
        let begins = !active();
        if begins {
            begin()
        }
        Check(begins)
    }

    /// Whether this began the check, rather than joining one running.
    pub fn began(&self) -> bool {
        self.0
    }

    /// [`end`] the check this began, if it began one.
    pub fn end(mut self, env: &Env) -> Result<()> {
        match std::mem::take(&mut self.0) {
            true => end(env),
            false => Ok(()),
        }
    }
}

impl Drop for Check {
    fn drop(&mut self) {
        if self.0 {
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
    let cell = v.cell();
    let held = {
        let mut c = cell.write();
        let lower = std::mem::take(&mut c.lower);
        let learned: SmallVec<[Type; 1]> = c.above.upper().into();
        let declared: SmallVec<[Type; 1]> = c.above.declared().into();
        c.above.set(declared, []);
        (c.solving.take(), lower, learned)
    };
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

/// Whether each pair can be made one type at once, by a solver of its
/// own that keeps nothing. The solver marks every open cell it meets as a
/// check's, so the open cells of `pairs` are copies no one else holds.
pub fn unifies(env: &Env, pairs: &[(&Type, &Type)]) -> bool {
    // XCR gemini for gemini: [bug/high] `bounds::unifies` runs `Solving::equal` inside
    // `Solving::trying(false, ...)` without ever calling `Solving::finish`. Because
    // `Solving::relate_in` defers predicate bounds other than `Function` and `Data`
    // (including `Ordered`, `Discernible`, `Singleton`, `NoError`, `OneNumber`, and
    // `Concrete`) until `Solving::finish`, and `attempts > 0` inside `trying` causes
    // `Solving::below_union` to push multi-member union checks into `held` and return
    // `Ok(())`, `Env::find_impl` accepts trait impls whose parameter bounds or union
    // heads are unsatisfied. This causes check-vs-build divergence when an impl body
    // relies on its declared bound and lets marker traits gated by
    // `NoError`/`Ordered`/`Singleton` pass both check and build on invalid types. Run
    // `bounds::unifies` on isolated/rigidified copies at `attempts == 0` and call
    // `Solving::finish` so held union choices and predicate bounds are checked before
    // returning `true`. probe:
    // design/review-2026-12-12/repro/t-bounds-a-unifies-predicates.gx (t-bounds-a-03)
    // 2026-12-13 gemini: Isolated bounds::unifies copies at attempts==0 and called
    // Solving::finish so predicate bounds and held unions are enforced; pinned in
    // typ::bounds::tests::unifies_checks_predicate_bounds_and_held_unions and
    // lang::cr_types::bounds_unifies_enforces_ordered_impl_bound_refused.
    let _at = AtLevel::enter(Level::TOP);
    let mut reached: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    for (a, b) in pairs {
        a.reached_cells(&mut reached);
        b.reached_cells(&mut reached);
    }
    let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    let copied: SmallVec<[(Type, Type); 2]> = pairs
        .iter()
        .map(|(a, b)| {
            let ca = a
                .reset_tvars_int(&mut known, Fresh::Copy)
                .unwrap_or_else(|| (*a).clone());
            let cb = b
                .reset_tvars_int(&mut known, Fresh::Copy)
                .unwrap_or_else(|| (*b).clone());
            (ca, cb)
        })
        .collect();
    for copy in known.values() {
        copy.set_level(Level::TOP);
    }
    let mut gates: LPooled<Vec<super::tvar::RigidGate>> = LPooled::take();
    for (&addr, orig) in reached.iter() {
        if orig.is_rigid()
            && let Some(copy) = known.get(&addr)
        {
            gates.push(copy.open_rigid());
        }
    }
    let mut s = Solving { sealed: true, unifying: true, ..Solving::default() };
    let res = copied
        .iter()
        .try_for_each(|(a, b)| s.equal(env, a, b))
        .and_then(|()| s.finish(env));
    s.release();
    res.is_ok()
}

/// Whether `head` (whose open cells are fresh copies) unifies with
/// `target` in an isolated solver without mutating `target`'s cells,
/// returning the type each cell of `params` took.
pub(super) fn match_head(
    env: &Env,
    head: &Type,
    target: &Type,
    params: &[TVar],
) -> Option<SmallVec<[Option<Type>; 4]>> {
    let mut gates: LPooled<Vec<super::tvar::RigidGate>> = LPooled::take();
    super::contains::hold_rigid_through_bounds(target, &mut LPooled::take(), &mut gates);
    let mut taken = None;
    let ok = Solving::default().trying(false, |s| {
        s.equal(env, head, target)?;
        taken = Some(
            params
                .iter()
                .map(|p| {
                    p.binding()
                        .or_else(|| match &p.cell_lower()[..] {
                            [] => None,
                            [one] => Some(one.clone()),
                            many => {
                                Some(Type::Set(GcSlice::from_iter(many.iter().cloned())))
                            }
                        })
                        .or_else(|| match &p.cell_above()[..] {
                            [] => None,
                            [one] => Some(one.clone()),
                            _ => None,
                        })
                })
                .collect(),
        );
        Ok(())
    });
    ok.then(|| taken.unwrap())
}

/// Unify `head` (whose open cells are fresh copies in `params`) with concrete
/// `target` in an isolated solver at `attempts == 0`, running `Solving::finish`
/// so predicate bounds and held unions are enforced. Returns one concrete,
/// normalized `Type` per cell in `params` (rejecting any unbound residual or
/// unsatisfied declared bound).
pub fn match_head_concrete(
    env: &Env,
    head: &Type,
    target: &Type,
    params: &[TVar],
) -> Option<SmallVec<[Type; 4]>> {
    let _at = AtLevel::enter(Level::TOP);
    for p in params {
        p.set_level(Level::TOP);
    }
    let declared_bounds: SmallVec<[SmallVec<[Type; 1]>; 4]> =
        params.iter().map(|p| p.cell_above().into()).collect();
    let mut gates: LPooled<Vec<super::tvar::RigidGate>> = LPooled::take();
    super::contains::hold_rigid_through_bounds(target, &mut LPooled::take(), &mut gates);
    let mut s = Solving { sealed: true, unifying: true, ..Solving::default() };
    let res = s.equal(env, head, target).and_then(|()| s.finish(env));
    if res.is_err() {
        s.release();
        return None;
    }
    let mut out: SmallVec<[Type; 4]> = SmallVec::with_capacity(params.len());
    for p in params {
        let resolved = p.binding()?.resolve_tvars().normalize();
        if resolved.has_unbound() {
            s.release();
            return None;
        }
        out.push(resolved);
    }
    s.release();
    let mut subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    for (p, t) in params.iter().zip(out.iter()) {
        subst.insert(p.name.clone(), t.clone());
    }
    for (bounds, resolved) in declared_bounds.iter().zip(out.iter()) {
        for c in bounds {
            let bound = c.replace_tvars(&subst);
            if !bound.decided_holds(env, resolved).unwrap_or(false) {
                return None;
            }
        }
    }
    Some(out)
}

/// `f` over this thread's solver; none where no check by bounds is
/// running, or where the solver itself is asking, of two decided types.
pub fn with<T>(f: impl FnOnce(&mut Solving) -> T) -> Option<T> {
    let mut solving = ACTIVE.take()?;
    let r = f(&mut solving);
    ACTIVE.set(Some(solving));
    Some(r)
}

/// The solver of a module's check under a check by bounds ([`in_task`]),
/// for that check to [`absorb`].
pub struct Tasked {
    solving: Solving,
    bound_by_old: Option<usize>,
}

/// Whether a check by bounds is running on this thread with its solver.
pub fn checking() -> bool {
    ACTIVE.with_borrow(Option::is_some)
}

/// Run `f`, a module's check, with a solver of its own that `keeps` what
/// [`Keeps`] says, where `by_bounds` says a check by bounds runs around it;
/// what this thread runs is set aside meanwhile.
pub fn in_task<T>(
    by_bounds: bool,
    keeps: Keeps,
    f: impl FnOnce() -> T,
) -> (T, Option<Tasked>) {
    struct Aside(Option<Solving>, Option<usize>, bool);
    impl Drop for Aside {
        fn drop(&mut self) {
            ACTIVE.set(self.0.take());
            BOUND_BY_OLD.set(self.1.take());
            BUILDING.set(self.2)
        }
    }
    if !by_bounds {
        return (f(), None);
    }
    let aside = Aside(ACTIVE.take(), BOUND_BY_OLD.take(), BUILDING.replace(false));
    begin();
    with(|s| s.keeps = keeps);
    let r = f();
    let solving = ACTIVE.take().unwrap_or_default();
    let tasked = Tasked { solving, bound_by_old: BOUND_BY_OLD.take() };
    drop(aside);
    (r, Some(tasked))
}

/// The check this thread runs takes in the solver of a module's check
/// ([`in_task`]).
pub fn absorb(task: Tasked) {
    if let (Some(n), Some(m)) = (BOUND_BY_OLD.get(), task.bound_by_old) {
        BOUND_BY_OLD.set(Some(n + m))
    }
    with(|s| s.absorb(task.solving));
}

/// What the solver keeps of an open cell beside its bounds.
#[derive(Debug, Default, Trace)]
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
    #[trace(ignore)]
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
    /// A copied scheme cell that had no lower bounds or feeders in its
    /// definition (a formal parameter whose sibling arguments constrain it).
    pub(crate) copied_formal: bool,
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

    fn pop_from(&mut self) {
        if let Some(u) = self.from.pop()
            && let Some(set) = &mut self.from_addrs
        {
            set.remove(&u.cell_addr());
        }
    }

    /// Whether this records nothing but the cells flowing in: a cell the
    /// solver only saw a flow reach, no cell of a check's.
    fn only_from(&self) -> bool {
        let Known {
            feeders,
            sinks,
            from: _,
            from_addrs: _,
            quantified,
            demanded,
            made,
            copied,
            copied_formal,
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
            && !copied_formal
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
    fn same(&self, other: &Self) -> bool {
        let id = strictly_identical;
        match (self, other) {
            (Left::Held(p), Left::Held(q)) => {
                Gc::ptr_eq(p, q) || (id(&p.0, &q.0) && id(&p.1, &q.1))
            }
            (Left::Compared(p), Left::Compared(q)) => {
                Gc::ptr_eq(p, q) || (id(&p.0, &q.0) && id(&p.1, &q.1) && p.2 == q.2)
            }
            (Left::Asked(p), Left::Asked(q)) => {
                Gc::ptr_eq(p, q) || (id(&p.0, &q.0) && p.2 == q.2)
            }
            (Left::Single(u), Left::Single(w)) => u.same_cell(w),
            (Left::Waiting(s, u), Left::Waiting(t, w)) => {
                (Gc::ptr_eq(s, t) || s.written_at(t)) && id(u, w)
            }
            _ => false,
        }
    }
}

#[derive(Debug, Clone, Trace)]
pub(crate) struct Asked(pub Type, pub SmallVec<[Type; 1]>, pub ArcStr);

/// A check a generic definition could not finish, because the types its
/// instances give its variables decide it.
#[derive(Debug, Clone, Trace)]
pub(crate) enum Left {
    /// A type below a union more than one of whose members could take
    /// it.
    Held(Gc<(Type, Type)>),
    /// A cell inside the definition that takes more than one value, and
    /// must be of one type in each instance.
    Single(TVar),
    /// A select waiting on a type.
    Waiting(Gc<Template>, Type),
    /// The operands of a comparison, one of whose types must hold the
    /// other's, and whether it is an ordering.
    Compared(Gc<(Type, Type, bool)>),
    /// A type one of the definition's cells was fixed to, the predicates
    /// that cell carries and its name: they hold of what the type is in
    /// each instance.
    Asked(Gc<Asked>),
}

/// A call's argument: its label, if it is passed by one, and its type.
pub type Arg = (Option<ArcStr>, Type);

/// A use that needs the shape of what it is given: it is applied to each
/// decided type that flows into the cell it waits on, as that type
/// arrives.
#[derive(Debug, Clone, Trace)]
pub enum Use {
    /// A read of the field, which goes to `out`.
    Field { field: ArcStr, out: Type, write: bool },
    /// A read of a tuple's element, or of a payload: an error's, or an
    /// abstract type's where its definition is visible from `from`.
    Index {
        i: usize,
        out: Type,
        write: bool,
        #[trace(ignore)]
        from: ModPath,
    },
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
    /// The receiver of a call of the trait method `method` (`name`) that
    /// leaves out `labels`, each with the call's type for it: the
    /// implementation the receiver's type decides passes its own default,
    /// of its parameter's type. Its typing's cells are made at `level`.
    Defaults {
        #[trace(ignore)]
        method: TraitMethodRef,
        name: ArcStr,
        labels: SmallVec<[(ArcStr, Type); 1]>,
        #[trace(ignore)]
        level: Level,
    },
    /// The scrutinee of a select ([`Solving::select`]).
    Select(usize),
    /// [`Use::Select`] as a cell keeps it: with the select as written,
    /// which a later copy of the cell is routed down a copy of.
    Routed(usize, Gc<Template>),
    /// The receiver of a call of a method whose type the receiver's
    /// decides (a trait whose `self` is a constructor): `typings` is the
    /// method as each implementation types it, a scheme each; the call
    /// takes the first whose `receiver`th positional parameter takes the
    /// receiver, which is the `at`th of `args`. What the method raises
    /// goes to `throws`, and the typing's cells are made at `level`.
    Method {
        #[trace(ignore)]
        method: TraitMethodRef,
        name: ArcStr,
        typings: GcSlice<Type>,
        receiver: usize,
        at: usize,
        args: SmallVec<[Arg; 4]>,
        out: Type,
        throws: Type,
        #[trace(ignore)]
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
            Use::Defaults { .. } => "calling a method",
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
            Use::Defaults { method, name, labels, level } => Use::Defaults {
                method: *method,
                name: name.clone(),
                labels: labels.iter().map(|(l, t)| (l.clone(), f(t))).collect(),
                level: *level,
            },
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

    fn each(&self, f: &mut impl FnMut(&Type)) {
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
            Use::Defaults { labels, .. } => labels.iter().for_each(|(_, t)| f(t)),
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

    /// The print of `t`; `None` where a binding changed under it.
    fn of(&mut self, t: &Type) -> Option<Print> {
        let epoch = bind_epoch();
        if std::mem::replace(&mut self.epoch, epoch) != epoch {
            self.kept.clear()
        }
        let hash = self.read(t);
        (bind_epoch() == epoch).then_some(Print { hash, epoch })
    }

    /// The hash of `t` as `self.epoch` has it.
    fn read(&mut self, t: &Type) -> u64 {
        if let Type::TVar(v) = t {
            return match v.binding() {
                Some(b) => ensure_sufficient(|| self.read(&b)),
                None => cell_hash(v),
            };
        }
        let key = t.node_key();
        if let Some((hash, _)) = key.and_then(|k| self.kept.get(&k)) {
            return *hash;
        }
        let hash = ensure_sufficient(|| {
            node_hash(t, false, false, &mut |part, _| self.read(part))
        });
        if let Some(k) = key {
            self.kept.insert(k, (hash, t.clone()));
        }
        hash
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

/// Where a cell was first bounded: the file and place of the expression
/// then being checked.
#[derive(Debug, Clone, PartialEq, Trace)]
pub(crate) struct Made(#[trace(ignore)] Arc<Origin>, #[trace(ignore)] SourcePosition);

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

/// The relation's own state for one check.
#[derive(Default)]
pub struct Solving {
    prints: Prints,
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
    /// Cells that have had at least one `Use` recorded on them.
    with_uses: Vec<TVar>,
    /// Signatures called in `call_at` while any type-directed cell exists,
    /// consulted only on a ⊥ type-directed refusal so the error names the
    /// result or parameter to annotate.
    called: Vec<FnType>,
    /// Whether this solver has met any `Concrete` or `Function` bound.
    has_type_directed: bool,
    places: bool,
    /// The cells being fixed, by address.
    fixing: AHashSet<usize>,
    /// Join cells held in `deferred_flowing` during the current `fix_round`
    /// while `ready_flowing` and `empty` run.
    deferred: AHashSet<usize>,
    /// Cells inside a generic definition that take more than one value
    /// and whose one type its variables decide: each instance checks a
    /// copy.
    singles: Vec<TVar>,
    selects: Vec<select::Select>,
    /// Undo log for mutations to existing `selects` entries during speculative `trying`.
    select_undo: Vec<select::SelectUndo>,
    /// Indices into `selects` that may still have open unquantified cells
    /// deeper than depth 0 for `given_late`.
    late_selects: Vec<usize>,
    /// Cross-depth reachability `from -> to` where `to` is deeper than `from`
    /// (both subtyping flows and `Use` outputs), keeping `from` so outer-fed
    /// quantification and `waiting` propagation can start from it directly.
    shallow_to_deep: AHashMap<usize, (TVar, SmallVec<[TVar; 2]>)>,
    shallow_to_deep_edges: AHashSet<(usize, usize)>,
    shallow_to_deeped: Vec<(usize, usize)>,
    /// Minimum cell depth owned by the currently executing `fix_scope`.
    fixing_min: u32,
    /// Cells newly quantified by the currently closing `generalize` call,
    /// active during its `fix_scope` so their effective depth stays `fixing_min`.
    closing: Option<LPooled<AHashSet<usize>>>,
    /// Whether `fix_scope` in the currently closing `generalize` touched a closing cell.
    closing_touched: bool,
    /// Cross-depth subtyping flows `from <= to` where `to` is deeper than
    /// `from` so `from.upper` omits `to`; and those recorded during an attempt
    /// for rollback.
    shallow_flow: AHashMap<usize, SmallVec<[TVar; 2]>>,
    shallow_flow_edges: AHashSet<(usize, usize)>,
    shallow_flowed: Vec<(usize, usize)>,
    /// Outer-to-copy edges wired during instantiation whose outer source
    /// already holds arrivals to replay into the copy on the next solve step.
    pending_replay: SmallVec<[(Type, TVar); 4]>,
    draining_replay: bool,
    /// Copying without a following solve step (standalone `instantiate_through`)
    /// keeps bound outer lowers in place instead of queuing `pending_replay`.
    no_replay: bool,
    /// The operand and the result of each `?` or `$` whose operand is not
    /// decided yet; the third is where the payloads of the errors a `?`
    /// raises go, the last the expression checked when it was held.
    strips: Vec<(Type, Type, Option<Type>, Option<Made>)>,
    /// What meets core's `ErrChain` over a payload not decided yet: a raise
    /// extends a payload that is a chain, never nests it, so the chain is
    /// not known until the payload is. With each, the expression checked
    /// when it was held.
    chains: Vec<(Chained, Option<Made>)>,
    /// The copy each part of the scheme an instantiation is copying has
    /// made, by address: a part its type and a cell's bound share is
    /// copied once.
    copied_parts: Option<LPooled<AHashMap<usize, Option<Type>>>>,
    /// A held choice is being made: a decided member that does not fit is
    /// out.
    resolving: bool,
    /// The choice is tried for a value whose parts are still open.
    placing: bool,
    /// The scheme's cells the use being made has copied, whose
    /// [`Known::left`] it has still to take.
    copied: Vec<TVar>,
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
    /// The declared variables being met are a signature others read
    /// ([`fits`]): nothing it does not say holds of them.
    sealed: bool,
    /// The sealed signature is a trait method's, which each implementation
    /// fits: no implementation's default in what the method returns
    /// decides its variables, so a default it keeps optional there fits
    /// the label for every value of them.
    shared: bool,
    /// The next function relation is that trait method's own signature:
    /// its labels are left to the calls that omit them, which judge the
    /// default of the implementation `self` picks.
    method: bool,
    /// A variable of a sealed signature whose values a copy out carried to
    /// a cell outside: its callers, reading the signature alone, would not
    /// carry theirs.
    sunk: Option<TVar>,
    /// The declared variables whose bounds are being tried for a type the
    /// variable is to fit: one met again among its own bounds adds none.
    through: SmallVec<[usize; 4]>,
    /// An instance's signature is met with its definition's ([`instance`]):
    /// a typedef application in it is the definition's with each argument
    /// what the instance made of it.
    deriving: bool,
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
    asked: Vec<Gc<Asked>>,
    /// Isolated unification probe ([`unifies`]): skip type-directed `Bottom`
    /// refusals on open cells while still enforcing all predicates and held choices.
    unifying: bool,
    /// Cells whose absorbed `Kept::Upper` or `Kept::Use` need [`Self::demanded`]
    /// run on the next solve step.
    pending_demanded: SmallVec<[TVar; 4]>,
    /// Deferred `Use::Defaults` member-dispatch applications waiting on open
    /// cells inside a folded composite or union receiver.
    pending_defaults: SmallVec<[(Type, Use, Option<Made>); 2]>,
    /// Cell addresses currently being watched (cycle guard for [`Self::apply`]).
    watching: SmallVec<[usize; 4]>,
    /// Which of its writes this solver keeps for the check around it.
    keeps: Keeps,
    /// The writes it kept ([`Kept`]), in order.
    kept: Vec<(TVar, Kept)>,
    /// Closed generic scheme instantiations recorded for untouched-copy collapse
    /// during [`Self::generalize`].
    instantiated: Vec<Instantiated>,
    /// Set during [`Self::copy_in`] when any visited cell is not strictly above `above`.
    copy_saw_non_generic: bool,
}

struct CellSnap {
    cell: TVar,
    level: Level,
    was_bound: bool,
    lower_len: usize,
    declared_len: usize,
    upper_len: usize,
    uses_len: usize,
    uses_met: usize,
    left_len: usize,
    feeders_len: usize,
    sinks_len: usize,
    from_len: usize,
    demanded: bool,
    made: bool,
    facts_bits: u8,
    rigid_gates: u32,
}

impl CellSnap {
    fn of(cell: TVar) -> Self {
        let (
            level,
            was_bound,
            lower_len,
            declared_len,
            upper_len,
            uses_len,
            uses_met,
            left_len,
            feeders_len,
            sinks_len,
            from_len,
            demanded,
            made,
            facts_bits,
            rigid_gates,
        ) = cell.peek(|c| {
            let (
                uses_len,
                uses_met,
                left_len,
                feeders_len,
                sinks_len,
                from_len,
                demanded,
                made,
            ) = match c.solving.as_ref() {
                Some(k) => (
                    k.uses.len(),
                    k.uses.iter().filter(|(_, m, _)| *m).count(),
                    k.left.len(),
                    k.feeders.len(),
                    k.sinks.len(),
                    k.from.len(),
                    k.demanded,
                    k.made,
                ),
                None => (0, 0, 0, 0, 0, 0, false, false),
            };
            (
                c.level,
                c.binding.is_some(),
                c.lower.len(),
                c.above.declared().len(),
                c.above.upper().len(),
                uses_len,
                uses_met,
                left_len,
                feeders_len,
                sinks_len,
                from_len,
                demanded,
                made,
                c.facts.bits(),
                c.rigid_gates,
            )
        });
        Self {
            cell,
            level,
            was_bound,
            lower_len,
            declared_len,
            upper_len,
            uses_len,
            uses_met,
            left_len,
            feeders_len,
            sinks_len,
            from_len,
            demanded,
            made,
            facts_bits,
            rigid_gates,
        }
    }

    fn unchanged(&self) -> bool {
        self.cell.peek(|c| {
            let level_ok = c.level == self.level || c.level.is_generic();
            let (
                uses_len,
                uses_met,
                left_len,
                feeders_len,
                sinks_len,
                from_len,
                demanded,
                made,
            ) = match c.solving.as_ref() {
                Some(k) => (
                    k.uses.len(),
                    k.uses.iter().filter(|(_, m, _)| *m).count(),
                    k.left.len(),
                    k.feeders.len(),
                    k.sinks.len(),
                    k.from.len(),
                    k.demanded,
                    k.made,
                ),
                None => (0, 0, 0, 0, 0, 0, false, false),
            };
            level_ok
                && c.binding.is_some() == self.was_bound
                && c.lower.len() == self.lower_len
                && c.above.declared().len() == self.declared_len
                && c.above.upper().len() == self.upper_len
                && uses_len == self.uses_len
                && uses_met == self.uses_met
                && left_len == self.left_len
                && feeders_len == self.feeders_len
                && sinks_len == self.sinks_len
                && from_len == self.from_len
                && demanded == self.demanded
                && made == self.made
                && (c.facts.bits() & !(super::tvar::CellFact::Closed as u8))
                    == (self.facts_bits & !(super::tvar::CellFact::Closed as u8))
                && c.rigid_gates == self.rigid_gates
        })
    }
}

struct Instantiated {
    scheme_addr: usize,
    copy: Type,
    cells: SmallVec<[CellSnap; 4]>,
    cell_mark: usize,
    at_depth: u32,
}

fn rewrite_collapsed(
    t: &Type,
    collapse: &AHashMap<usize, Type>,
    memo: &mut AHashMap<usize, Option<Type>>,
) -> Option<Type> {
    ensure_sufficient(|| {
        if let Some(addr) = node_addr(t) {
            if let Some(scheme) = collapse.get(&addr) {
                return Some(scheme.clone());
            }
            if let Some(cached) = memo.get(&addr) {
                return cached.clone();
            }
            memo.insert(addr, None);
            let out = t.cow_children(&mut |c| rewrite_collapsed(c, collapse, memo));
            memo.insert(addr, out.clone());
            out
        } else {
            match t {
                Type::App(..) => {
                    t.cow_children(&mut |ch| rewrite_collapsed(ch, collapse, memo))
                }
                _ => None,
            }
        }
    })
}

/// Which of its writes a solver keeps ([`Kept`]) for the check around it
/// to make. A module's check keeps those into cells the code around it
/// made, so each module of a run reads that code as it stood before the
/// run, whatever the others do.
#[derive(Clone, Copy, Default)]
pub enum Keeps {
    /// None: no check runs around this one.
    #[default]
    Nothing,
    /// Those into a cell a task before this one made: the solver is that
    /// module's check's.
    Before(TaskId),
    /// All of them: the solver holds what a module of a run leaves, for the
    /// join of the run.
    All,
}

/// A write into a cell that says nothing of what the cell holds: a bound
/// above it, a flow, a use waiting for its values. A module's check keeps
/// one into a cell the code around it made for the check around it to make
/// at the join of the run ([`absorb`]).
enum Kept {
    Upper(Type),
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
    fn make(self, c: &mut super::tvar::TCell) -> Option<Added> {
        match self {
            Kept::Upper(t) => {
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
#[derive(Clone, Copy, PartialEq, Eq)]
enum Pending {
    Held,
    Select,
    Strip,
    Chain,
}

/// Which other pending uses one waits for before it is paid
/// ([`Solving::fix_round`]).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Order {
    /// Any whose result reaches what it reads, by any path, or flows
    /// into it.
    Reach,
    /// Any whose result flows into what it reads.
    Flow,
    /// None.
    Free,
}

/// Whether a value of a cell of `ins` may come from a cell a pending use
/// other than `key` gives its value: `outs` holds those cells, each with
/// the uses that give it one.
fn fed_by(
    outs: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    key: (Pending, usize),
    ins: &[TVar],
) -> bool {
    if outs.is_empty() {
        return false;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = ins.iter().cloned().collect();
    while let Some(v) = work.pop() {
        if !v.is_open() || !seen.insert(v.cell_addr()) {
            continue;
        }
        if outs.get(&v.cell_addr()).is_some_and(|ks| ks.iter().any(|k| *k != key)) {
            return true;
        }
        let mut below: SmallVec<[TVar; 4]> = SmallVec::new();
        v.cell_lower().iter().for_each(|l| cells_of(l, false, &mut below));
        work.extend(below);
        work.extend(feeders(&v));
        work.extend(known(&v, |k| k.from.clone()))
    }
    false
}

/// What waits for the payload of a chain to be decided ([`Solving::chains`]).
#[derive(Clone)]
enum Chained {
    /// The read of the error the chain holds.
    Read(Use, Type),
    /// A relation, a side of which is the chain.
    Relation(Type, Type),
}

impl Chained {
    /// The cells of the payloads it waits for.
    fn ins(&self, env: &Env) -> SmallVec<[TVar; 4]> {
        let mut ins = SmallVec::new();
        let mut of = |t: &Type| {
            let mut seen = TypeSeen::new();
            chain_wait_cells(env, t, &mut seen, &mut ins);
        };
        match self {
            Chained::Read(_, chain) => of(chain),
            Chained::Relation(a, b) => {
                of(a);
                of(b)
            }
        }
        ins
    }

    /// The open cells what it gives goes to.
    fn outs(&self, s: &Solving) -> SmallVec<[TVar; 4]> {
        match self {
            Chained::Read(Use::Select(id), _) => s.select_cells(*id),
            Chained::Read(u, _) => use_outs(u),
            Chained::Relation(_, b) => open_cells(b),
        }
    }
}

/// Visited-type set compared by [`strictly_identical`] so distinct open `TVar`s
/// are never equated (unlike `Type::PartialEq`).
struct TypeSeen(SmallVec<[Type; 4]>);

impl TypeSeen {
    fn new() -> Self {
        TypeSeen(SmallVec::new())
    }

    fn insert(&mut self, t: Type) -> bool {
        if self.0.iter().any(|s| strictly_identical(s, &t)) {
            return false;
        }
        self.0.push(t);
        true
    }

    fn contains(&self, t: &Type) -> bool {
        self.0.iter().any(|s| strictly_identical(s, t))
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

/// The union of the decided types `ts`, less each one another holds: a
/// name and what it stands for are one type.
fn join(env: &Env, ts: &[Type]) -> Result<Type> {
    // each member, and whether it reaches a free cell
    let mut kept: SmallVec<[(&Type, bool); 4]> = SmallVec::new();
    for t in ts.iter() {
        let free = t.has_free();
        let mut held = false;
        if !free {
            for (k, _) in kept.iter().filter(|(_, kf)| !kf) {
                held |= k.contains(env, t)?
            }
        }
        if !held {
            let mut holds: SmallVec<[bool; 4]> = SmallVec::new();
            for (k, kf) in kept.iter() {
                holds.push(!kf && !free && t.contains(env, k)?)
            }
            let mut holds = holds.into_iter();
            kept.retain(|_| !holds.next().unwrap_or(false));
            kept.push((t, free))
        }
    }
    Ok(union_of(kept.into_iter().map(|(t, _)| t.clone())))
}

/// A refusal of a value to a cell an earlier input's end settled to ⊥
/// names the binding a later input can declare
/// ([`super::contains::TypeMismatch::noting_settled`]).
fn settled_told(env: &Env, b: &Type, e: anyhow::Error) -> anyhow::Error {
    match b {
        Type::TVar(tv) if tv.settled_bottom() => {
            super::contains::TypeMismatch::noting_settled(env, b, e)
        }
        _ => e,
    }
}

/// Whether `a` and `b` are one cell or one node.
fn one_node(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
        _ => node_addr(a).is_some_and(|n| node_addr(b) == Some(n)),
    }
}

/// `t` past the cells that are bound: an open cell, or a type that is no
/// cell.
fn shallow(t: &Type) -> Type {
    match t {
        Type::TVar(tv) => match tv.binding() {
            Some(b) => ensure_sufficient(|| shallow(&b)),
            None => t.clone(),
        },
        t => t.clone(),
    }
}

/// The shape of a strip's operand `t` where it is an open cell whose
/// lower bounds decide it: their union, if a strip can take it apart.
fn shaped(env: &Env, t: &Type, raises: bool) -> Result<Option<Type>> {
    let t = shallow(t);
    let Type::TVar(v) = &t else { return Ok(None) };
    let lower = v.cell_lower();
    if lower.is_empty() || lower.iter().any(|l| open(&shallow(l)).is_some()) {
        return Ok(None);
    }
    let shape = union_of(lower.iter().cloned());
    Ok(strippable(env, &shape, raises)?.then_some(shape))
}

/// Whether the parameter `x` at position `i` of the abstract type `id` is ⊥
/// where the representation holds that parameter only as a value it reads
/// (D50): a value made there holds nothing an instance at any other
/// parameter could contradict, so it is below every one.
pub(super) fn bottom_below(env: &Env, id: &AbstractId, i: usize, x: &Type) -> bool {
    if !matches!(deep(x), Type::Bottom) {
        return false;
    }
    let Some(made) = env.abstract_reps.get(id) else { return false };
    let Some((formal, _)) = made.params.get(i) else { return false };
    read_only(&made.rep, formal, true)
}

/// Whether `t` holds an abstract type or a named type at a ⊥ parameter,
/// which the solver's own relation meets (D50), not the old one.
fn at_bottom(t: &Type) -> bool {
    // a part met again was found not to be at ⊥: the walk ends at the
    // first that is
    fn go(t: &Type, seen: &mut AHashSet<usize>) -> bool {
        if let Some(n) = node_addr(t)
            && !seen.insert(n)
        {
            return false;
        }
        let bottom = |ps: &[Type]| ps.iter().any(|p| matches!(shallow(p), Type::Bottom));
        ensure_sufficient(|| match t {
            Type::Abstract { params, .. } if bottom(params) => true,
            Type::Ref(r) if bottom(&r.params) => true,
            Type::TVar(v) => {
                seen.insert(v.cell_addr()) && v.binding().is_some_and(|b| go(&b, seen))
            }
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found = found || go(c, seen));
                found
            }
        })
    }
    go(t, &mut LPooled::take())
}

/// Whether `formal` stands in `t` only where a value is read: never under
/// a writable reference, a function's argument, another abstract type or a
/// named type (whose variance this does not look into). `reads` is false
/// below a place that is not read-only.
fn read_only(t: &Type, formal: &TVar, reads: bool) -> bool {
    ensure_sufficient(|| match t {
        Type::TVar(v) if v.same_cell(formal) || v.name == formal.name => reads,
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
                        Some(DefaultType::Each) | None => true,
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

/// What `t` stands for, through its cells' bindings and every name.
fn stands_for(env: &Env, t: &Type) -> Result<Type> {
    let mut t = shallow(t);
    while let Type::Ref(_) = &t
        && !t.is_trait_ref(env)
    {
        t = shallow(&t.lookup_ref(env)?)
    }
    Ok(t)
}

/// The cell `t` is, where it is one the solver may bound: open, and no
/// declared variable inside its own definition.
fn open(t: &Type) -> Option<&TVar> {
    match t {
        Type::TVar(tv) if tv.is_open() => Some(tv),
        _ => None,
    }
}

/// How deep the deepest cell of `t` is, open or declared, not looking
/// through bounds.
fn depth(t: &Type) -> u32 {
    fn go(t: &Type, deepest: &mut u32, seen: &mut AHashSet<usize>) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => go(&b, deepest, seen),
                None => *deepest = (*deepest).max(tv.level().depth()),
            },
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            t => {
                let _ = t.try_for_each_child::<()>(&mut |c| {
                    go(c, deepest, seen);
                    ControlFlow::Continue(())
                });
            }
        })
    }
    let mut deepest = 0;
    go(t, &mut deepest, &mut LPooled::take());
    deepest
}

/// What tells two members of a union apart without looking inside them.
fn alike(a: &Type, b: &Type) -> bool {
    // XCR gemini for gemini: [bug/high] `alike` only matches `(Type::App(..),
    // Type::App(..))` and returns `false` for `(Type::App(..), Array | List | Map |
    // parameterized Abstract)`. Consequently, `Solving::below_union` and
    // `Solving::relate_in` (`Set <= Set`) refuse concrete collection arguments against
    // any union or `Result` holding a higher-kinded parameter (`['c<i64>, null]`,
    // `Result<'c<i64>, `E>`), and `Set <= Set` routes `Array<i64>` into an unrelated
    // open cell `'b` instead of `'c<i64>`. In addition, `Solving::relate_in` skips
    // `Solving::unfolded` for `Type::Ref` whenever the other side is `Type::App(..)`,
    // so returning `'c<i64>` into a parameterized alias like `Maybe<'c<i64>>` splits
    // the alias via `Type::app_split` and refuses it. Treat `(Type::App(..), other)`
    // symmetrically in `alike` whenever `other` is `Type::App(..)` or
    // `other.decompose().is_some()`, and unfold non-abstract `Type::Ref` aliases
    // against `Type::App(..)` in `Solving::relate_in`. probe:
    // design/review-2026-12-12/repro/x-rerun-2-app-in-union-and-alias-refused.gx
    // (x-rerun-2-04)
    // 2026-12-13 gemini: Treated (Type::App(..), other) symmetrically in alike when
    // other.decompose().is_some() and classified non-abstract Type::Ref against
    // Type::App via flat in Solving::relate_in; pinned in
    // lang::cr_types::bounds_type_app_in_union_and_alias_accepted.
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

fn mismatch<T>(env: &Env, wanted: &Type, got: &Type) -> Result<T> {
    Err(super::contains::TypeMismatch::noting(env, wanted, got))
}

/// `f` over what the solver keeps of the cell of `v`.
fn known<R>(v: &TVar, f: impl FnOnce(&Known) -> R) -> R {
    let cell = v.cell();
    let c = cell.read();
    match &c.solving {
        Some(k) => f(k),
        None => f(&Known::default()),
    }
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

/// `f` over what the solver keeps of the cell of `v`, a cell of the
/// definition being checked.
fn known_mut(v: &TVar, f: impl FnOnce(&mut Known)) {
    f(v.cell().write().solving.get_or_insert_default())
}

impl Solving {
    /// Add `t` to the lower bounds of the cell of `v`, or to the upper
    /// ones, unless it is there; the bounds on the cell's other side where
    /// it was added. The bound may hold the cell, so nothing is compared
    /// under the cell's lock.
    fn record(&mut self, v: &TVar, t: &Type, lower: bool) -> Option<SmallVec<[Type; 1]>> {
        let cell = v.cell();
        let had = {
            let c = cell.read();
            if lower { c.lower.clone() } else { c.above.all().into() }
        };
        if self.prints.among(&had, t) {
            return None;
        }
        match lower {
            true => {
                let mut c = cell.write();
                // what flows into a cell an earlier task made widens a type
                // the code around this one decides: refused, and not made
                if !super::tvar::decided(&c)
                    || super::tvar::earlier_task(&c)
                    || self.keeps(&c)
                {
                    return None;
                }
                c.lower.push(t.clone());
                Some(c.above.all().into())
            }
            false => {
                if matches!(t, Type::Bound(Bound::Concrete | Bound::Function)) {
                    self.has_type_directed = true;
                }
                let lower = cell.read().lower.clone();
                self.write(v, Kept::Upper(t.clone()));
                Some(lower)
            }
        }
    }

    /// Whether this solver keeps its writes into the cell `c` ([`Keeps`]).
    fn keeps(&self, c: &super::tvar::TCell) -> bool {
        match self.keeps {
            Keeps::Nothing => false,
            Keeps::Before(task) => c.task < task,
            Keeps::All => true,
        }
    }

    /// Make the write `k` into the cell of `v`, or keep it ([`Keeps`]).
    fn write(&mut self, v: &TVar, k: Kept) -> WriteOutcome {
        let cell = v.cell();
        let mut c = cell.write();
        if self.keeps(&c) {
            drop(c);
            self.kept.push((v.clone(), k));
            return WriteOutcome::Kept;
        }
        if super::tvar::earlier_task(&c) {
            if matches!(k, Kept::Upper(_) | Kept::Use(..) | Kept::Sink(_)) {
                let _ = super::tvar::decided(&c);
            }
            return WriteOutcome::Skipped;
        }
        let first_use = matches!(&k, Kept::Use(..))
            && c.solving.as_ref().is_none_or(|s| s.uses.is_empty());
        let added = k.make(&mut c);
        drop(c);
        if first_use {
            self.with_uses.push(v.clone());
        }
        if let Some(what) = added {
            self.note(v, what)
        }
        WriteOutcome::Applied
    }

    /// Take in the solver of a module's check ([`in_task`]): what it left
    /// for the end of the check, and the writes it kept, made now unless
    /// this one keeps them too.
    fn absorb(&mut self, task: Solving) {
        let Solving {
            prints: _,
            unfolding: _,
            unfolded: _,
            unfold_steps: _,
            added: _,
            attempts: _,
            held,
            cells,
            made_at,
            with_uses,
            called,
            has_type_directed,
            places: _,
            fixing: _,
            deferred: _,
            singles,
            selects,
            select_undo: _,
            late_selects,
            shallow_to_deep,
            shallow_to_deep_edges: _,
            shallow_to_deeped: _,
            fixing_min: _,
            closing: _,
            closing_touched: _,
            shallow_flow,
            shallow_flow_edges: _,
            shallow_flowed: _,
            pending_replay,
            draining_replay: _,
            no_replay: _,
            strips,
            mut chains,
            copied_parts: _,
            resolving: _,
            placing: _,
            copied: _,
            scheming: _,
            walks: _,
            captures: _,
            twins,
            twinned: _,
            sealed: _,
            shared: _,
            method: _,
            sunk: _,
            through: _,
            deriving: _,
            leaves: _,
            signature: _,
            judged,
            compared,
            compared_kinds,
            cycles,
            after,
            asked,
            unifying: _,
            pending_demanded,
            pending_defaults,
            watching: _,
            keeps: _,
            mut kept,
            instantiated: _,
            copy_saw_non_generic: _,
        } = task;
        let select_base = self.selects.len();
        self.selects.extend(selects);
        if select_base > 0 {
            let mut shifted: LPooled<AHashSet<usize>> = LPooled::take();
            for v in &cells {
                if shifted.insert(v.cell_addr()) {
                    let cell = v.cell();
                    if let Some(k) = cell.write().solving.as_mut() {
                        for (u, _, _) in &mut k.uses {
                            shift_use(u, select_base);
                        }
                    }
                }
            }
            for (c, _) in &mut chains {
                if let Chained::Read(u, _) = c {
                    shift_use(u, select_base);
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
        self.with_uses.extend(with_uses);
        self.called.extend(called);
        self.has_type_directed |= has_type_directed;
        self.singles.extend(singles);
        self.late_selects.extend(late_selects.into_iter().map(|id| select_base + id));
        for (k, (from, vs)) in shallow_to_deep {
            let e =
                self.shallow_to_deep.entry(k).or_insert_with(|| (from, SmallVec::new()));
            for v in vs {
                if self.shallow_to_deep_edges.insert((k, v.cell_addr())) {
                    e.1.push(v);
                }
            }
        }
        for (k, vs) in shallow_flow {
            let e = self.shallow_flow.entry(k).or_default();
            for v in vs {
                if self.shallow_flow_edges.insert((k, v.cell_addr())) {
                    e.push(v);
                }
            }
        }
        self.pending_replay.extend(pending_replay);
        self.strips.extend(strips);
        self.chains.extend(chains);
        self.twins.extend(twins);
        self.judged.extend(judged);
        self.compared.extend(compared);
        self.compared_kinds.extend(compared_kinds);
        self.cycles.extend(cycles);
        self.after.extend(after);
        self.asked.extend(asked);
        for v in pending_demanded {
            if !self.pending_demanded.iter().any(|w| w.same_cell(&v)) {
                self.pending_demanded.push(v);
            }
        }
        self.pending_defaults.extend(pending_defaults);
        // XCR gemini for gemini: [bug/high] `Solving::absorb` replays buffered
        // `Kept::Upper` via `drop(self.record(&v, &t, false))` and `Kept::Use` via
        // `self.write(&v, k)` without running `Solving::demanded` (and without taking
        // `Env`). Meanwhile `Solving::watch` buffers `Kept::Use` into `kept` when
        // watching an outer cell before looping `self.demanded(env, &v, &b)`, which
        // reads `uses(v)` and therefore never sees the newly buffered use.
        // Consequently, a static interface module reading a field, tuple element,
        // struct update, or mutable reference on an outer upper-bounded value (such as
        // `json::read(...)$`) is falsely refused whenever the upper-bound annotation
        // appears before `mod a;` or in a sibling `mod b;`, while placing it after `mod
        // a;` succeeds. Apply `Solving::demanded` to buffered `Kept::Use` entries in
        // `Solving::watch` and run `Solving::demanded` across absorbed `Kept::Upper`
        // and `Kept::Use` entries in `Solving::absorb`. probe:
        // design/review-2026-12-12/repro/t-bounds-a-absorb-demanded.sh (t-bounds-a-07)
        // 2026-12-13 gemini: Recorded pending_demanded for buffered
        // Kept::Use/Kept::Upper in Solving::watch and replayed them through
        // Solving::demanded in Solving::absorb and Solving::finish; pinned in
        // typ::bounds::tests::absorb_replays_demanded_on_buffered_upper_and_use.
        for (v, k) in kept {
            let needs_demanded = matches!(k, Kept::Upper(_) | Kept::Use(..));
            match k {
                Kept::Upper(t) => drop(self.record(&v, &t, false)),
                Kept::From(u) => self.sent(&v, &u),
                k => drop(self.write(&v, k)),
            }
            if needs_demanded && !self.pending_demanded.iter().any(|w| w.same_cell(&v)) {
                self.pending_demanded.push(v.clone());
            }
            self.track(&v)
        }
    }

    /// `a` fits where `b` is wanted. An open cell on either side takes the
    /// other as a bound, and the bound meets every bound the cell has on
    /// its other side.
    pub fn constrain(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        self.drain_outer_replay(env)?;
        self.relate(env, a, b)
    }

    /// [`Self::constrain`] as a question: where `a` does not fit, every
    /// bound the try added is taken back and nothing is changed.
    pub fn attempt(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        self.attempting(|s| s.constrain(env, a, b))
    }

    /// Whether `a` would fit where `b` is wanted, asked without leaving a
    /// bound behind either way.
    pub fn probe(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        self.trying(false, |s| s.constrain(env, a, b))
    }

    /// Like [`Self::probe`], and verifies that each freshly opened cell in
    /// `opened` still has compatible decided upper bounds.
    pub(super) fn probe_opened(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        opened: &[TVar],
    ) -> bool {
        self.trying(false, |s| {
            s.constrain(env, a, b)?;
            for v in opened {
                let mut demands: SmallVec<[Type; 4]> = SmallVec::new();
                for u in v.cell_above() {
                    let u = deep(&u);
                    if !matches!(
                        u,
                        Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any
                    ) && !u.is_trait_ref(env)
                        && !u.has_free()
                    {
                        demands.push(u);
                    }
                }
                if demands.len() > 1 {
                    s.meet(env, &demands)?;
                }
            }
            Ok(())
        })
    }

    /// Whether `f` succeeds; where it does not, every bound it added is
    /// taken back.
    fn attempting(&mut self, f: impl FnOnce(&mut Self) -> Result<()>) -> bool {
        self.trying(true, f)
    }

    /// Whether `f` succeeds. What it added is taken back where it fails,
    /// and where it succeeds too unless `keep`.
    fn trying(&mut self, keep: bool, f: impl FnOnce(&mut Self) -> Result<()>) -> bool {
        let (mark, held) = (self.added.len(), self.held.len());
        let chains = self.chains.len();
        let (unfolded, twinned) = (self.unfolded.len(), self.twinned.len());
        let shallow_to_deeped = self.shallow_to_deeped.len();
        let shallow_flowed = self.shallow_flowed.len();
        let pending_replay = self.pending_replay.len();
        let kept = self.kept.len();
        let (cells_mark, made_at_mark, with_uses_mark) =
            (self.cells.len(), self.made_at.len(), self.with_uses.len());
        let (called_mark, singles_mark) = (self.called.len(), self.singles.len());
        let (selects_mark, late_selects_mark) =
            (self.selects.len(), self.late_selects.len());
        let select_undo_mark = self.select_undo.len();
        let (compared_mark, compared_kinds_mark) =
            (self.compared.len(), self.compared_kinds.len());
        let (asked_mark, judged_mark, strips_mark) =
            (self.asked.len(), self.judged.len(), self.strips.len());
        let (pending_defaults_mark, pending_demanded_mark) =
            (self.pending_defaults.len(), self.pending_demanded.len());
        let instantiated_mark = self.instantiated.len();
        let sunk = self.sunk.clone();
        let has_type_directed = self.has_type_directed;
        self.attempts += 1;
        let fits = f(self).is_ok();
        self.attempts -= 1;
        // XCR gemini for gemini: [bug/critical] `Solving::trying` fails to roll back
        // `Kept::Met`, `Kept::Use`, `Kept::Made`, `Kept::Demanded`, and `selects`
        // hit/routing mutations because `Kept::added` returns `None` for those variants
        // and `selects` is untracked. During a failed speculative probe (such as in
        // `Solving::below_union`), `Solving::arrive` or `Solving::demanded` can
        // permanently set `uses[i].1 = true` via `Kept::Met(i)` on an outer cell while
        // rolling back the lower bound pushed to `out`; when the cell's real upper
        // bound later arrives, `Solving::demanded` skips the already-met `Use::Field`,
        // leaving `out` unconstrained and panicking `FusedKernel` at runtime on a
        // `String` in an `I64` slot (and failed probes into `Use::Select` permanently
        // suppress dead-arm errors). Record and restore `Met` flips,
        // `Use`/`Made`/`Demanded` writes, and `selects` state on rollback in
        // `Solving::trying`, or suppress permanent `Met` and select-hit recording while
        // `self.attempts > 0`. probe:
        // design/review-2026-12-12/repro/t-bounds-a-trying-met-rollback.gx
        // (t-bounds-a-02)
        // 2026-12-13 gemini: Landed Kept::{Met, Use, Made, Demanded} rollback in
        // Solving::trying (pinned in
        // typ::bounds::tests::trying_rolls_back_met_use_made_demanded and
        // lang::cr_types::bounds_trying_rolls_back_met_field_use_refused); remaining
        // SelectUndo rollback for bounds/select.rs wires right after Wave 1-C merges.
        // 2026-12-13 gemini: Wired SelectUndo rollback between bounds/mod.rs
        // (Solving::trying) and bounds/select.rs (select_route_at, select_scrutinee,
        // select_wait); pinned in
        // typ::bounds::select::tests::trying_rolls_back_select_hits_and_waiting.
        if !(fits && keep) {
            self.kept.truncate(kept);
            self.pending_replay.truncate(pending_replay);
            self.pending_defaults.truncate(pending_defaults_mark);
            self.pending_demanded.truncate(pending_demanded_mark);
            self.held.truncate(held);
            self.chains.truncate(chains);
            self.unfolded.truncate(unfolded);
            self.cells.truncate(cells_mark);
            self.made_at.truncate(made_at_mark);
            self.with_uses.truncate(with_uses_mark);
            self.called.truncate(called_mark);
            self.singles.truncate(singles_mark);
            self.selects.truncate(selects_mark);
            self.late_selects.truncate(late_selects_mark);
            let undone: SmallVec<[select::SelectUndo; 4]> =
                self.select_undo.drain(select_undo_mark..).rev().collect();
            for u in undone {
                self.rollback_select_undo(u);
            }
            self.compared.truncate(compared_mark);
            self.compared_kinds.truncate(compared_kinds_mark);
            self.asked.truncate(asked_mark);
            self.judged.truncate(judged_mark);
            self.strips.truncate(strips_mark);
            self.instantiated.truncate(instantiated_mark);
            self.sunk = sunk;
            self.has_type_directed = has_type_directed;
            for key in self.twinned.drain(twinned..) {
                self.twins.remove(&key);
            }
            for (addr, to_addr) in self.shallow_to_deeped.drain(shallow_to_deeped..).rev()
            {
                self.shallow_to_deep_edges.remove(&(addr, to_addr));
                if let Some((_, vs)) = self.shallow_to_deep.get_mut(&addr) {
                    vs.pop();
                    if vs.is_empty() {
                        self.shallow_to_deep.remove(&addr);
                    }
                }
            }
            for (addr, to_addr) in self.shallow_flowed.drain(shallow_flowed..).rev() {
                self.shallow_flow_edges.remove(&(addr, to_addr));
                if let Some(vs) = self.shallow_flow.get_mut(&addr) {
                    vs.pop();
                    if vs.is_empty() {
                        self.shallow_flow.remove(&addr);
                    }
                }
            }
            for (v, what) in self.added.drain(mark..).rev() {
                let cell = v.cell();
                let mut c = cell.write();
                match (what, c.solving.as_mut()) {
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
                }
            }
        }
        if self.attempts == 0 {
            self.added.clear();
            self.twinned.clear();
            self.shallow_to_deeped.clear();
            self.shallow_flowed.clear();
            self.select_undo.clear();
        }
        fits
    }

    fn note(&mut self, v: &TVar, what: Added) {
        if self.attempts > 0 {
            self.added.push((v.clone(), what))
        }
    }

    /// Record that a value may reach the cell `to` from the cell `from`.
    fn record_shallow_to_deep(&mut self, from: &TVar, to: &TVar) {
        if to.same_cell(from) || to.is_bound() || from.is_bound() {
            return;
        }
        let tl = to.level();
        if !tl.is_generic() && tl.depth() > from.level().depth() {
            let from_addr = from.cell_addr();
            let to_addr = to.cell_addr();
            if self.shallow_to_deep_edges.insert((from_addr, to_addr)) {
                self.shallow_to_deep
                    .entry(from_addr)
                    .or_insert_with(|| (from.clone(), SmallVec::new()))
                    .1
                    .push(to.clone());
                if self.attempts > 0 {
                    self.shallow_to_deeped.push((from_addr, to_addr));
                }
            }
        }
    }

    /// Record a cross-depth subtyping edge `from <= to` where `to` is deeper
    /// than `from`.
    fn record_shallow_flow(&mut self, from: &TVar, to: &TVar) {
        self.record_shallow_to_deep(from, to);
        if to.same_cell(from) || to.is_bound() || from.is_bound() {
            return;
        }
        let tl = to.level();
        if !tl.is_generic() && tl.depth() > from.level().depth() {
            let from_addr = from.cell_addr();
            let to_addr = to.cell_addr();
            if self.shallow_flow_edges.insert((from_addr, to_addr)) {
                self.shallow_flow.entry(from_addr).or_default().push(to.clone());
                if self.attempts > 0 {
                    self.shallow_flowed.push((from_addr, to_addr));
                }
            }
        }
    }

    fn has_shallow_flow(&self, from: &TVar, to: &TVar) -> bool {
        self.shallow_flow
            .get(&from.cell_addr())
            .is_some_and(|vs| vs.iter().any(|w| w.same_cell(to)))
    }

    /// Forward future arrivals on an un-copied open cell `from` into copy `to`
    /// at level `at`, and schedule already-arrived values on `from` for replay.
    fn wire_outer_flow(&mut self, from: &TVar, to: &TVar, at: Level) {
        if !from.is_open() || quantified(from) || from.level().is_generic() {
            return;
        }
        if at.depth() <= from.level().depth() {
            let has = from
                .cell_upper()
                .iter()
                .any(|b| matches!(&shallow(b), Type::TVar(t) if t.same_cell(to)));
            if !has {
                self.write(from, Kept::Upper(Type::TVar(to.clone())));
            }
        } else {
            self.record_shallow_flow(from, to);
        }
        if !flowing(from, &mut SmallVec::new()).is_empty() {
            self.pending_replay.push((Type::TVar(from.clone()), to.clone()));
        }
    }

    fn drain_outer_replay(&mut self, env: &Env) -> Result<()> {
        if self.draining_replay
            || self.attempts > 0
            || (self.pending_replay.is_empty() && self.pending_demanded.is_empty())
        {
            return Ok(());
        }
        self.draining_replay = true;
        let res = (|| -> Result<()> {
            while !self.pending_demanded.is_empty() || !self.pending_replay.is_empty() {
                let demanded = std::mem::take(&mut self.pending_demanded);
                for v in demanded {
                    if v.is_bound() || quantified(&v) || v.level().is_generic() {
                        continue;
                    }
                    for b in v.cell_above() {
                        if open(&shallow(&b)).is_none() {
                            self.demanded(env, &v, &b)?;
                        }
                    }
                }
                let pairs = std::mem::take(&mut self.pending_replay);
                for (from, to) in pairs {
                    if to.is_bound() || quantified(&to) || to.level().is_generic() {
                        continue;
                    }
                    let s = shallow(&from);
                    match open(&s) {
                        Some(v) => {
                            for l in flowing(v, &mut SmallVec::new()) {
                                self.relate(env, &l, &Type::TVar(to.clone()))?;
                            }
                        }
                        None if !matches!(s, Type::Bottom) => {
                            self.relate(env, &s, &Type::TVar(to))?;
                        }
                        None => (),
                    }
                }
            }
            Ok(())
        })();
        self.draining_replay = false;
        res
    }

    fn sent(&mut self, to: &TVar, from: &TVar) {
        if to.same_cell(from) || to.is_bound() {
            return;
        }
        self.record_shallow_to_deep(from, to);
        let from_addr = from.cell_addr();
        if !known(to, |k| k.has_from(from_addr)) {
            self.write(to, Kept::From(from.clone()));
        }
    }

    fn relate(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        ensure_sufficient(|| self.relate_in(env, a, b))
            .map_err(|e| settled_told(env, b, e))
    }

    fn relate_in(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        // an application whose constructor is decided is the type it makes
        let applied = |t: Type| match &t {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(t),
            _ => t,
        };
        let given = b;
        let (a, b) = (applied(shallow(a)), applied(shallow(b)));
        let (a, b) = (flat(env, a)?, flat(env, b)?);
        debug(|| format!("relate {a} <= {b}{}", traced_cells(&[&a, &b])));
        // one type fits itself, whatever it holds
        if one_node(&a, &b) {
            return Ok(());
        }
        match (&a, &b) {
            (Type::Bottom, _) | (_, Type::Any) | (Type::Hole, Type::Hole) => {
                return Ok(());
            }
            // a declared variable holds the predicates its signature says
            // it does, and no other
            (Type::TVar(v), Type::Bound(_)) if v.is_rigid() => {
                for own in v.cell_above().iter() {
                    if own.implies(env, &b)? {
                        return Ok(());
                    }
                }
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let name = ShortName(&name);
                match self.sealed {
                    true => bail!(
                        "the implementation requires '{name}: {b}, which the signature \
                         does not declare"
                    ),
                    false => bail!(
                        "the body needs '{name} within {b}, which the signature does \
                         not declare: add {b} to the bound of '{name}"
                    ),
                }
            }
            // a signature others read says what holds of a type its
            // variables are part of, whatever they stand for: the relation
            // over decided types reads each by its declared bound
            (_, Type::Bound(_))
                if self.sealed && !matches!(a, Type::TVar(_)) && a.has_rigid() =>
            {
                // a comparison reaches the values a variable stands for
                // inside data: each such variable is held to the
                // predicate
                if let Type::Bound(
                    bound @ (Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::Concrete),
                ) = &b
                {
                    let mut reached = SmallVec::new();
                    compared_vars(env, &a, *bound, false, &mut reached);
                    for v in reached.iter() {
                        if !v.conjunct_implies(env, &b)? {
                            let name =
                                v.declared_name().unwrap_or_else(|| v.name.clone());
                            bail!(
                                "the implementation requires '{}: {b}, which the \
                                 signature does not declare",
                                ShortName(&name)
                            )
                        }
                    }
                }
                return match super::holds::holds_sealed(env, &b, &a)? {
                    true => Ok(()),
                    false => bail!(
                        "the implementation requires {a} to be {b}, which the \
                         signature's bounds do not say"
                    ),
                };
            }
            // a predicate on a cell is judged when the cell is decided
            // `Function` is of a value's shape: a function type meets it
            // or not whatever its cells become, and a decided value that
            // is none never does. Refused where it arrives
            (_, Type::Bound(Bound::Function))
                if matches!(a, Type::Fn(_)) || !a.has_free() =>
            {
                return self.hold(env, &UNNAMED, std::slice::from_ref(&b), &a);
            }
            (_, Type::Bound(Bound::Data)) if !a.has_unbound() => {
                return self.hold(env, &UNNAMED, std::slice::from_ref(&b), &a);
            }
            (_, Type::Bound(_)) if self.of_declared(&a) => {
                return self.hold_declared(env, &a, &b);
            }
            (_, Type::Bound(_)) => return Ok(()),
            (Type::TVar(v), Type::TVar(w)) if v.same_cell(w) => return Ok(()),
            (Type::TVar(v), Type::Set(ms))
                if ms
                    .iter()
                    .any(|m| matches!(&shallow(m), Type::TVar(w) if w.same_cell(v))) =>
            {
                return Ok(());
            }
            // with no cell on either side, open or declared, this is the
            // relation over decided types. A declared variable is not
            // handed over: there it could take a bound nobody declared.
            _ if !self.signature
                && !a.has_unbound()
                && !b.has_unbound()
                && !at_bottom(&a) =>
            {
                return match b.contains(env, &a)? {
                    true => Ok(()),
                    false => mismatch(env, &b, &a),
                };
            }
            _ => (),
        }
        if open(&a).is_some() || open(&b).is_some() {
            // a cell an earlier input settled bounds `a` as that cell, so
            // the refusal of what later meets the bound names its binding
            let b = match (&b, given) {
                (Type::Bottom, Type::TVar(tv)) if tv.settled_bottom() => given,
                _ => &b,
            };
            return self.cells(env, &a, b);
        }
        let (pa, pb) = (chain_payload(env, &a), chain_payload(env, &b));
        if pa.is_some() || pb.is_some() {
            if let (Some(p), Some(q)) = (&pa, &pb) {
                let (ps, qs) = (shallow(p), shallow(q));
                if strictly_identical(&ps, &qs) || matches!(qs, Type::Any) {
                    return Ok(());
                }
                if open(&qs).is_some()
                    && matches!(
                        chain_status(env, p)?,
                        ChainStatus::Always
                            | ChainStatus::NeverConcrete
                            | ChainStatus::NeverVar(_)
                    )
                {
                    let e = chain_error(env, p.clone())?;
                    return self.constrain(env, &e, &qs);
                }
            }
            let waits = |p: &Option<Type>| -> Result<bool> {
                match p {
                    Some(p) => {
                        Ok(matches!(chain_status(env, p)?, ChainStatus::Undecided))
                    }
                    None => Ok(false),
                }
            };
            if waits(&pa)? || waits(&pb)? {
                let made = self.site();
                return Ok(self
                    .chains
                    .push((Chained::Relation(a.clone(), b.clone()), made)));
            }
        }
        match (&a, &b) {
            // XCR gemini for gemini: [bug/medium] In `Solving::relate_in` (`Set <= Set`),
            // `decided(x)` checks only `alike(m, &stood(x))`, which misses `Error<E>`,
            // `Array<T>`, and `Map<K, V>` against `Primitive(Error | Array | Map)` and
            // rigid `TVar`s, pushing already-covered members into the single open cell
            // `'b`. Also `Solving::below_union` handles `Typ::Error` and `Typ::Array`
            // but omits `Typ::Map`. Repro: `let f = |x: [error, 'b], y: 'b| -> 'b y;
            // let v: [Error<`E>, i64] = 1; f(v, 2) + 1` falsely fails typecheck. Match
            // `Error`/`Array`/`Map` against `Primitive` bits and probe decided members
            // in `Set <= Set`, and add `Typ::Map` to `below_union`. (ti-40)
            // 2026-12-10 gemini: Flattened decided Ref/Set shapes and matched
            // Error/Array/Map against Primitive bits plus holds against decided members
            // for !has_free() types (including rigid TVars) in Solving::relate_in (Set
            // <= Set), and added Typ::Map and decided-member holds check to
            // Solving::below_union; regression tests
            // typ::bounds::tests::below_union_and_set_below_set_match_primitive_map and
            // lang::select_undecided::set_below_set_and_below_union_match_error_array_map_primitives_and_rigid.
            // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] Incomplete fix for `ti-40`: the `Set
            // <= Set` guard counts open members on unexpanded `ys` before the `Type::Ref`/`Type::Set` unfolding
            // loop runs, and `flat` only expands single-hop `Type::Ref` aliases whose immediate body is
            // `Type::Set` or `Type::Primitive`. For a 2-hop union alias (`type Opt<'a> = ['a, null]; type
            // Opt2<'a> = Opt<'a>;`) or an identity alias (`type Id<'a> = 'a;`) in `[Opt2<'a>, 'b]`, the guard
            // sees only one bare open cell (`'b`) and enters the single-open-member shortcut, where unfolding
            // pushes the second open cell `'a` into `shapes` (`alike` returns `false` for `'a`) and forces all
            // unmatched `xs` into `'b`, falsely rejecting valid calls. Unfold `ys` first (as
            // `Solving::below_union` does) before counting open members, or teach `flat` to chase multi-hop
            // `Type::Ref` chains and `Type::TVar` bodies so all open members are exposed before this arm runs.
            // probe: design/review-2026-12-12/repro/t-bounds-a-set-alias-open.gx
            // 2026-12-13 gemini: Unfolded Type::Ref and Type::Set aliases before counting open members in
            // Solving::relate_in (Set <= Set) so 2-hop union and identity aliases are exposed; pinned in
            // lang::cr_types::bounds_set_below_set_unfolds_nested_union_alias.

            // what no decided member of `b` takes goes to its open member
            // as one type
            (Type::Set(xs), Type::Set(ys))
                if ys.iter().filter(|m| open(&shallow(m)).is_some()).count() == 1 =>
            {
                let ys: SmallVec<[Type; 4]> = ys.iter().map(shallow).collect();
                // a typedef's name is met as what it stands for
                let stood = |t: &Type| match t {
                    Type::Ref(_) => t.lookup_ref(env).unwrap_or_else(|_| t.clone()),
                    t => t.clone(),
                };
                let mut shapes: SmallVec<[Type; 4]> = SmallVec::new();
                let mut stack: SmallVec<[Type; 4]> =
                    ys.iter().filter(|m| open(m).is_none()).rev().cloned().collect();
                let mut seen = TypeSeen::new();
                let mut extra_open = false;
                while let Some(m) = stack.pop() {
                    let sm = shallow(&m);
                    match sm {
                        Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                        Type::App(ref c, ref x) => match Type::app_filled(c, x) {
                            Some(filled) => stack.push(filled),
                            None => {
                                if !shapes.iter().any(|x| strictly_identical(x, &sm)) {
                                    shapes.push(sm);
                                }
                            }
                        },
                        named @ Type::Ref(_) => {
                            if seen.insert(named.clone()) {
                                stack.push(stood(&named));
                            }
                        }
                        t if open(&t).is_some() => {
                            extra_open = true;
                            break;
                        }
                        t => {
                            if !shapes.iter().any(|x| strictly_identical(x, &t)) {
                                shapes.push(t);
                            }
                        }
                    }
                }
                if extra_open {
                    return xs.iter().try_for_each(|m| self.constrain(env, m, &b));
                }
                let primitive = |bit: Typ| {
                    shapes
                        .iter()
                        .any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
                };
                let fixed: SmallVec<[Type; 4]> =
                    shapes.iter().filter(|m| !m.has_free()).cloned().collect();
                let fixed_union = (!fixed.is_empty()).then(|| union_of(fixed));
                let decided = |x: &Type| {
                    let sx = stood(x);
                    shapes.iter().any(|m| alike(m, &sx))
                        || (matches!(&sx, Type::Error(_)) && primitive(Typ::Error))
                        || (matches!(&sx, Type::Array(_)) && primitive(Typ::Array))
                        || (matches!(&sx, Type::Map(_)) && primitive(Typ::Map))
                        || fixed_union.as_ref().is_some_and(|u| {
                            !sx.has_free()
                                && super::holds::holds(env, u, &sx).unwrap_or(false)
                        })
                };
                let mut rest: SmallVec<[Type; 4]> = SmallVec::new();
                for x in xs.iter().map(shallow) {
                    match &x {
                        Type::Primitive(p) => {
                            let left = shapes.iter().fold(*p, |left, m| match m {
                                Type::Primitive(q) => left & !*q,
                                _ => left,
                            });
                            if !left.is_empty() {
                                rest.push(Type::Primitive(left))
                            }
                        }
                        x if ys.iter().any(|m| strictly_identical(m, x)) => (),
                        x if decided(x) => self.constrain(env, x, &b)?,
                        x => rest.push(x.clone()),
                    }
                }
                let to = ys.iter().find(|m| open(m).is_some()).unwrap();
                match &rest[..] {
                    [] => Ok(()),
                    [one] => self.constrain(env, one, to),
                    many => {
                        let all: SmallVec<[&Type; 4]> = many.iter().collect();
                        self.constrain(env, &union_of(all.into_iter().cloned()), to)
                    }
                }
            }
            // whether a type has an implementation is asked of the whole
            // type, once it is decided; a declared variable in it is a
            // constant to the question
            (_, Type::Ref(_)) if b.is_trait_ref(env) => match a.has_free() {
                true => Ok(self.held.push((a.clone(), b.clone(), false))),
                false => match b.contains(env, &a)? {
                    true => Ok(()),
                    false => {
                        Err(match Type::bound_refusal(env, &b, &a, &mut Vec::new()) {
                            Some(why)
                                if matches!(&a, Type::Set(_))
                                    || matches!(&a, Type::Primitive(p) if p.len() > 1) =>
                            {
                                Told::over(
                                    why,
                                    &format_compact!("{a} does not implement {b}"),
                                )
                            }
                            Some(why) => why,
                            None => anyhow!("{a} does not implement {b}"),
                        })
                    }
                },
            },
            (Type::Set(ms), _) => ms.iter().try_for_each(|m| self.constrain(env, m, &b)),
            // a name against an application is split by its own parameters,
            // except union/identity/transparent aliases that unfold to meet it
            (Type::Ref(_), Type::App(c, y)) => {
                let body = shallow(&a.lookup_ref(env)?);
                let split = |s: &mut Self| match Type::app_split(&a, env)? {
                    Some((ctor, arg)) => {
                        s.constrain(env, &ctor, c)?;
                        match ctor.fill_hole(y) {
                            Some(filled) => s.constrain(env, &a, &filled),
                            None => s.equal(env, &arg, y),
                        }
                    }
                    None => mismatch(env, &b, &a),
                };
                match ref_app_dispatch(env, body)? {
                    RefAppDispatch::SplitOnly => split(self),
                    RefAppDispatch::UnfoldOnly => self.unfolded(env, &a, &b),
                    RefAppDispatch::SplitThenUnfold => {
                        if self.attempting(split) {
                            Ok(())
                        } else {
                            self.unfolded(env, &a, &b)
                        }
                    }
                }
            }
            (Type::App(c, x), Type::Ref(_)) => {
                let body = shallow(&b.lookup_ref(env)?);
                let split = |s: &mut Self| match Type::app_split(&b, env)? {
                    Some((ctor, arg)) => {
                        s.constrain(env, c, &ctor)?;
                        match ctor.fill_hole(x) {
                            Some(filled) => s.constrain(env, &filled, &b),
                            None => s.equal(env, x, &arg),
                        }
                    }
                    None => mismatch(env, &b, &a),
                };
                match ref_app_dispatch(env, body)? {
                    RefAppDispatch::SplitOnly => split(self),
                    RefAppDispatch::UnfoldOnly => self.unfolded(env, &a, &b),
                    RefAppDispatch::SplitThenUnfold => {
                        if self.attempting(split) {
                            Ok(())
                        } else {
                            self.unfolded(env, &a, &b)
                        }
                    }
                }
            }
            (Type::Ref(_), _) | (_, Type::Ref(_)) => self.unfolded(env, &a, &b),
            // a variable held rigid with lower bounds (a generic binding's
            // copy) is at least each of them in every instance: what fits
            // under one fits under it
            (_, Type::TVar(w))
                if w.cell_lower().iter().any(|l| self.attempt(env, &a, l)) =>
            {
                Ok(())
            }
            // a declared variable is whatever its bounds say, and one
            // suffices
            (Type::TVar(v), _) => {
                let addr = v.cell_addr();
                if self.through.contains(&addr) {
                    return mismatch(env, &b, &a);
                }
                self.through.push(addr);
                let bounds = v.cell_above();
                let fits = bounds.iter().any(|u| self.attempt(env, u, &b));
                self.through.pop();
                match (fits, &b) {
                    (true, _) => Ok(()),
                    (false, Type::Set(ms)) => self.below_union(env, &a, ms, &b),
                    (false, _) => mismatch(env, &b, &a),
                }
            }
            (_, Type::Set(ms)) => self.below_union(env, &a, ms, &b),
            (Type::Array(x), Type::Array(y))
            | (Type::List(x), Type::List(y))
            | (Type::Error(x), Type::Error(y))
            | (Type::ByRef(_, x), Type::ByRef(Mutability::Shared, y)) => {
                self.constrain(env, x, y)
            }
            (Type::ByRef(Mutability::Mut, x), Type::ByRef(Mutability::Mut, y)) => {
                self.equal(env, x, y)
            }
            // two applications of one constructor nothing has decided:
            // how it holds its argument is not known, so the arguments
            // are one type
            (Type::App(c, x), Type::App(d, y)) => {
                self.equal(env, c, d)?;
                self.equal(env, x, y)
            }
            // an application of a constructor not decided yet, against a
            // type that is one: the type's constructor, and the argument
            // as that constructor holds it (an array's element may be
            // narrower, a cell written through may not)
            (_, Type::App(c, y)) => match Type::app_split(&a, env)? {
                Some((ctor, arg)) => {
                    self.constrain(env, &ctor, c)?;
                    match ctor.fill_hole(y) {
                        Some(filled) => self.constrain(env, &a, &filled),
                        None => self.equal(env, &arg, y),
                    }
                }
                None => mismatch(env, &b, &a),
            },
            (Type::App(c, x), _) => match Type::app_split(&b, env)? {
                Some((ctor, arg)) => {
                    self.constrain(env, c, &ctor)?;
                    match ctor.fill_hole(x) {
                        Some(filled) => self.constrain(env, &filled, &b),
                        None => self.equal(env, x, &arg),
                    }
                }
                None => mismatch(env, &b, &a),
            },
            (Type::Map(m), Type::Map(n)) => {
                self.constrain(env, &m.key, &n.key)?;
                self.constrain(env, &m.value, &n.value)
            }
            (Type::Tuple(xs), Type::Tuple(ys)) if alike(&a, &b) => {
                xs.iter().zip(ys.iter()).try_for_each(|(x, y)| self.constrain(env, x, y))
            }
            (Type::Variant(_, xs, _), Type::Variant(_, ys, _)) if alike(&a, &b) => {
                xs.iter().zip(ys.iter()).try_for_each(|(x, y)| self.constrain(env, x, y))
            }
            (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => xs
                .iter()
                .zip(ys.iter())
                .try_for_each(|(x, y)| self.constrain(env, &x.1, &y.1)),
            (Type::Abstract { id, params: xs }, Type::Abstract { params: ys, .. })
                if alike(&a, &b) && xs.len() == ys.len() =>
            {
                let below = |i: usize, x: &Type| bottom_below(env, id, i, x);
                xs.iter()
                    .zip(ys.iter())
                    .enumerate()
                    .filter(|(i, (x, _))| !below(*i, x))
                    .try_for_each(|(_, (x, y))| self.equal(env, x, y))
            }
            (Type::Fn(f), Type::Fn(g)) => self.fn_below(env, f, g),
            (Type::Primitive(p), Type::Primitive(q)) if q.contains(*p) => Ok(()),
            // the primitive `error`, `array`, and `map` hold every value of
            // that constructor, whatever its type parameters
            (Type::Error(_), Type::Primitive(p)) if p.contains(Typ::Error) => Ok(()),
            (Type::Array(_), Type::Primitive(p)) if p.contains(Typ::Array) => Ok(()),
            (Type::Map(_), Type::Primitive(p)) if p.contains(Typ::Map) => Ok(()),
            (Type::Primitive(p), Type::Array(e)) if *p == Typ::Array => {
                self.constrain(env, &Type::Any, e)
            }
            (Type::Primitive(p), Type::Map(m)) if *p == Typ::Map => {
                self.constrain(env, &Type::Any, &m.key)?;
                self.constrain(env, &Type::Any, &m.value)
            }
            (Type::Primitive(p), Type::Error(e)) if *p == Typ::Error => {
                self.constrain(env, &Type::Any, e)
            }
            _ => mismatch(env, &b, &a),
        }
    }

    /// Each fits where the other is wanted.
    fn equal(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        self.constrain(env, a, b)?;
        self.constrain(env, b, a)
    }

    fn cell_depth(&self, v: &TVar) -> u32 {
        match &self.closing {
            Some(closing) if closing.contains(&v.cell_addr()) => self.fixing_min,
            _ => v.level().depth(),
        }
    }

    fn effective_depth_of(&self, t: &Type) -> (u32, bool) {
        let Some(closing) = &self.closing else { return (depth(t), false) };
        fn go(
            closing: &AHashSet<usize>,
            min: u32,
            t: &Type,
            deepest: &mut u32,
            hit: &mut bool,
            seen: &mut AHashSet<usize>,
        ) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(closing, min, &b, deepest, hit, seen),
                    None => {
                        let d = match closing.contains(&tv.cell_addr()) {
                            true => {
                                *hit = true;
                                min
                            }
                            false => tv.level().depth(),
                        };
                        *deepest = (*deepest).max(d);
                    }
                },
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                t => {
                    let _ = t.try_for_each_child::<()>(&mut |c| {
                        go(closing, min, c, deepest, hit, seen);
                        ControlFlow::Continue(())
                    });
                }
            })
        }
        let mut deepest = 0;
        let mut hit = false;
        go(closing, self.fixing_min, t, &mut deepest, &mut hit, &mut LPooled::take());
        (deepest, hit)
    }

    fn effective_depth(&mut self, t: &Type) -> u32 {
        let (d, hit) = self.effective_depth_of(t);
        self.closing_touched |= hit;
        d
    }

    fn external_scheme(&self, t: &Type) -> bool {
        let Some(closing) = &self.closing else { return scheme(t) };
        let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut cells);
        cells.iter().any(|v| quantified(v) && !closing.contains(&v.cell_addr()))
    }

    /// `a` or `b` is an open cell. A bound is kept by the deeper of the two
    /// sides, so nothing a cell holds is deeper than the cell: where the
    /// other side is deeper, it is first copied out to the cell's depth.
    fn cells(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        let (va, vb) = (open(a), open(b));
        let at = va.or(vb).unwrap().level();
        if let Some(closing) = &self.closing
            && (va.is_some_and(|v| closing.contains(&v.cell_addr()))
                || vb.is_some_and(|v| closing.contains(&v.cell_addr())))
        {
            self.closing_touched = true;
        }
        match (va, vb) {
            (Some(v), _)
                if vb.map_or_else(|| self.effective_depth(b), |w| w.level().depth())
                    <= at.depth() =>
            {
                self.meets_demands(env, v, b)?;
                let Some(lower) = self.record(v, b, false) else { return Ok(()) };
                self.track(v);
                if let Some(w) = vb
                    && !w.level().is_generic()
                {
                    self.track(w);
                }
                if matches!(b, Type::Bound(Bound::Singleton)) {}
                if let Type::TVar(w) = b
                    && !w.is_bound()
                    && !w.is_rigid()
                {
                    self.sent(w, v)
                }
                if let Some(w) = vb {
                    if w.level().depth() == self.cell_depth(v) {
                        self.write(w, Kept::Feeder(v.clone()));
                    }
                } else {
                    self.demanded(env, v, b)?
                }
                self.one_at_every_call(v, &[])?;
                if let Some(w) = vb {
                    self.one_at_every_call(w, &lower)?
                }
                lower.iter().try_for_each(|l| self.relate(env, l, b))
            }
            (Some(_), Some(w)) => self.arrive(env, w, a),
            (Some(v), None) => {
                let b = match self.external_scheme(b) {
                    true => self.instantiate(b, Level::GENERIC.depth() - 1, at),
                    false => b.clone(),
                };
                let b = self.extrude(env, &b, Polarity::Neg, at)?;
                self.escapes(&b, at)?;
                self.sinks_sealed(v)?;
                self.constrain(env, a, &b)
            }
            (None, Some(w)) if self.effective_depth(a) <= at.depth() => {
                self.arrive(env, w, a)
            }
            (None, Some(w)) => {
                let a = match self.external_scheme(a) {
                    true => self.instantiate(a, Level::GENERIC.depth() - 1, at),
                    false => a.clone(),
                };
                let a = self.extrude(env, &a, Polarity::Pos, at)?;
                self.escapes(&a, at)?;
                self.sinks_sealed(w)?;
                self.constrain(env, &a, b)
            }
            (None, None) => unreachable!(),
        }
    }

    /// The decided type `b`, newly demanded of the cell `v`, shares a
    /// value with each decided type demanded of it before. Fixing `v`
    /// would refuse two that share none ([`Self::meet`]) where no use is
    /// at hand to name: the second use is refused here. A cell something
    /// flows into refuses the flow, a question decides nothing, and an
    /// instance's copy is no type there ([`Known::copied`]).
    fn meets_demands(&mut self, env: &Env, v: &TVar, b: &Type) -> Result<()> {
        if !self.places || self.attempts > 0 || !v.cell_lower().is_empty() || copied(v) {
            return Ok(());
        }
        let says = |t: &Type| {
            !matches!(t, Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any)
                && !t.is_trait_ref(env)
                && !t.has_free()
        };
        let b = deep(b);
        // the type of a cell it flows into is no type written for it
        let written = |u: &&Type| !matches!(u, Type::TVar(_));
        let mut demands: SmallVec<[Type; 4]> =
            v.cell_above().iter().filter(written).map(deep).filter(|u| says(u)).collect();
        if demands.is_empty() || !says(&b) {
            return Ok(());
        }
        demands.push(b);
        // XCR gemini for gemini: [bug/high] `Solving::meets_demands` (and
        // `Solving::check_unmade_empty`) validates upper-bound compatibility using
        // `Solving::meet`, which delegates to `Solving::both` with `test = false`
        // (constructive intersection). Because `both_in(..., false, ...)` returns
        // `Type::Bottom` for any two incomparable `Type::Fn` or
        // `Type::ByRef(Mutability::Shared, _)` types, valid unannotated higher-order
        // parameters and shared-reference combinators (such as `fn(x: i64) -> i64` and
        // `fn(x: string) -> i64`, optional-label `fn(#a: i64, x: i64) -> i64` and
        // `fn(x: i64) -> i64`, or `&[i64, string]` and `&[i64, bool]`) are falsely
        // refused as having no common value, and gating `meets_demands` on
        // `cell_lower().is_empty()` also makes verdicts order-dependent. Use
        // compatibility testing (`Solving::both` with `test = true`, matching
        // `Solving::meetable`) in `Solving::meets_demands` and
        // `Solving::check_unmade_empty`, or compute the structural meet of covariant
        // shared references and compatible `FnType`s in `both_in`. probe:
        // design/review-2026-12-12/repro/t-bounds-a-meets-demands-fn-ref.gx
        // (t-bounds-a-05)
        // 2026-12-13 gemini: Tried Solving::meet then Solving::meet_compatible
        // (excluding Bottom/Any) in Solving::meets_demands and
        // Solving::check_unmade_empty, removing order-dependent cell_lower gating;
        // pinned in
        // lang::cr_types::bounds_meets_demands_accepts_compatible_fn_and_shared_ref_upper_bounds.
        self.meet(env, &demands)
            .or_else(|_| self.meet_compatible(env, &demands))
            .map(|_| ())
    }

    /// `a` is a new lower bound of the open cell `w`: it must fit whatever
    /// is demanded of `w`.
    fn arrive(&mut self, env: &Env, w: &TVar, a: &Type) -> Result<()> {
        let Some(upper) = self.record(w, a, true) else { return Ok(()) };
        self.note(w, Added::Lower);
        self.track(w);
        if let Type::TVar(u) = a
            && !u.is_bound()
        {
            let u = u.clone();
            if !u.is_rigid() && !u.level().is_generic() {
                self.track(&u);
            }
            self.sent(w, &u);
            self.record_shallow_flow(&u, w);
            // a shallower cell keeps the types `w` is held to and not `w`:
            // that all `w` holds is one type is said of it too, but where
            // an operation makes its values, of the type asked of it
            if singleton(w)
                && u.is_open()
                && !quantified(&u)
                && !u.level().is_generic()
                && !singleton(&u)
                && !made_at(&u)
            {
                debug(|| {
                    let (u, w) = (ShortName(&u.name), ShortName(&w.name));
                    format!("one type '{u} below '{w}")
                });
                self.record(&u, &Type::Bound(Bound::Singleton), false);
                self.propagate_singleton(&u);
            }
        }
        // a use of `w` meets the bound; where the bound is a cell, what
        // that cell holds
        let met = match open(a) {
            Some(v) => flowing(v, &mut SmallVec::new()),
            None => SmallVec::from_iter([a.clone()]),
        };
        for a in met.iter() {
            for i in 0..uses(w).len() {
                let (u, met_already, made) = uses(w)[i].clone();
                if met_already
                    && let Use::Method { name, .. } = &u
                    && !matches!(shallow(a), Type::Bottom)
                {
                    let prev = flowing(w, &mut SmallVec::new());
                    if let Some(first) = prev.iter().find(|p| {
                        !matches!(shallow(p), Type::Bottom) && !strictly_identical(p, a)
                    }) && !self.attempting(|s| s.equal(env, first, a))
                    {
                        return Err(placed(
                            &made,
                            anyhow!(
                                "{} has no implementation of {name}: a constructor trait \
                                 requires one type constructor",
                                union_of(prev)
                            ),
                        ));
                    }
                    continue;
                }
                if self.apply(env, &u, a).map_err(|e| placed(&made, e))? {
                    self.write(w, Kept::Met(i));
                }
            }
        }
        self.one_at_every_call(w, &[])?;
        if let Err(first) = upper.iter().try_for_each(|u| {
            self.relate(env, a, u).inspect_err(|_| {
                debug(|| {
                    format!("'{} takes {a}, and is wanted as {u:?}", ShortName(&w.name))
                })
            })
        }) {
            if let Type::TVar(v) = a
                && v.is_rigid()
                && self.attempts == 0
            {
                let written = |u: &&Type| matches!(u, Type::Bound(_)) || !u.has_unbound();
                if !self.sealed && v.declared_here() {
                    let needs: SmallVec<[&Type; 2]> = upper
                        .iter()
                        .filter(written)
                        .filter(|u| !self.probe(env, a, u))
                        .collect();
                    if needs.len() > 1 {
                        bail!("{}", v.undeclared_bound(env, &needs))
                    }
                } else if self.sealed {
                    let mut needs: SmallVec<[&Type; 2]> = upper
                        .iter()
                        .filter(written)
                        .filter(|u| !self.probe(env, a, u))
                        .collect();
                    if needs.len() > 1 {
                        let mut minimal: SmallVec<[&Type; 2]> = SmallVec::new();
                        for (i, &c) in needs.iter().enumerate() {
                            let implied = needs.iter().enumerate().any(|(j, &o)| {
                                j != i
                                    && o.implies(env, c).unwrap_or(false)
                                    && (j < i || !c.implies(env, o).unwrap_or(false))
                            });
                            if !implied {
                                minimal.push(c);
                            }
                        }
                        needs = minimal;
                        if needs.len() > 1 {
                            needs.sort_by_key(|c| matches!(c, Type::Bound(_)));
                            let msg = crate::format_with_flags(
                                PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                                || {
                                    let name = v
                                        .declared_name()
                                        .unwrap_or_else(|| v.name.clone());
                                    let mut joined = CompactString::default();
                                    for (i, c) in needs.iter().enumerate() {
                                        if i > 0 {
                                            joined.push_str(" + ");
                                        }
                                        joined.push_str(&format_compact!("{c}"));
                                    }
                                    format_compact!(
                                        "the implementation requires '{}: {joined}, \
                                         which the signature does not declare",
                                        ShortName(&name)
                                    )
                                },
                            );
                            bail!("{msg}")
                        }
                    }
                }
            }
            return Err(first);
        }
        if !self.shallow_flow.is_empty()
            && let Some(tos) = self.shallow_flow.get(&w.cell_addr()).cloned()
        {
            for to in tos {
                if !to.is_bound() && !quantified(&to) && !to.level().is_generic() {
                    self.relate(env, a, &Type::TVar(to))?;
                }
            }
        }
        Ok(())
    }

    /// Propagate `Bound::Singleton` downward through open, non-`made_at` cells
    /// flowing into `root`.
    fn propagate_singleton(&mut self, root: &TVar) {
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([root.clone()]);
        while let Some(cur) = work.pop() {
            for l in cur.cell_lower() {
                if let Type::TVar(u) = &shallow(&l)
                    && u.is_open()
                    && !quantified(u)
                    && !u.level().is_generic()
                    && !singleton(u)
                    && !made_at(u)
                {
                    debug(|| {
                        let (u, w) = (ShortName(&u.name), ShortName(&cur.name));
                        format!("one type '{u} below '{w}")
                    });
                    self.record(u, &Type::Bound(Bound::Singleton), false);
                    work.push(u.clone());
                }
            }
        }
    }

    /// The cell `w`, asked to be one type, holds no variable of a
    /// definition being checked beside another type, `arriving` counted
    /// with what it holds: a call picks the variable, so the two are one
    /// type at some calls only.
    fn one_at_every_call(&self, w: &TVar, arriving: &[Type]) -> Result<()> {
        if self.attempts > 0 || !singleton(w) {
            return Ok(());
        }
        let mut lower = w.cell_lower();
        lower.extend(arriving.iter().cloned());
        let declared = |t: &Type| match &shallow(t) {
            Type::TVar(v) if v.is_rigid() && v.declared_here() => Some(v.clone()),
            _ => None,
        };
        let Some(v) = lower.iter().find_map(declared) else { return Ok(()) };
        let beside = |t: &Type| match &shallow(t) {
            Type::Bottom => false,
            Type::TVar(u) => !u.same_cell(&v) && !u.is_open(),
            _ => true,
        };
        match lower.iter().any(beside) {
            false => Ok(()),
            true => {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let mut members: SmallVec<[CompactString; 2]> = SmallVec::new();
                for t in lower.iter().filter(|t| !matches!(shallow(t), Type::Bottom)) {
                    let t = format_compact!("{}", deep(t));
                    if !members.contains(&t) {
                        members.push(t)
                    }
                }
                members.sort();
                bail!(
                    "[{}] must be one type, but the declared variable '{} may differ from \
                     its other members",
                    members.join(", "),
                    ShortName(&name)
                )
            }
        }
    }

    // XCR gemini for gemini: [bug/critical] `Solving::extrude` only flips polarity on
    // `Type::Fn` and falls through covariantly via `cow_children` on `ByRef(Mut, _)`,
    // `Abstract`, `App`, and contravariant/invariant `Type::Ref` parameters, linking
    // escaping `&mut` or rigid `'a` one-way without invariance or `escapes()`. Repro:
    // `let outer = never(); let f = |z: 'a| { let x = z; outer <- &mut x; x };
    // let got = f(10); *outer <- "WRONG"; got + 1` writes a `String` into an `i64`
    // slot and panics JIT in `FusedKernel` (`kernel.rs`); the same holds for
    // `Abstract<&mut 'a>`, plain `&mut x`, and contravariant
    // `type Consumer<'a> = fn('a) -> i64`. Extrude `ByRef(Mut, _)`, `Abstract`, `App`,
    // and invariant `Ref` params invariantly (linking `v <= n` and `n <= v`, refusing
    // escaping rigid vars via `escapes()`), and flip polarity for contravariant `Ref`
    // params (mirroring `negative_cells`). (ti-03)
    // 2026-12-10 gemini: Replaced pos: bool with Polarity::{Pos, Neg, Inv} in
    // Solving::extrude (and twins/type_asked), extruding ByRef(Mut, _), Abstract, App,
    // DefaultType::Param, and invariant/non-covariant-walked Ref params invariantly
    // (linking v <= n and n <= v with record_shallow_flow and letting escapes() refuse
    // escaping rigid vars), flipping polarity for contravariant Ref params via
    // variance::meets/covariant_in, and recording record_shallow_flow on
    // Polarity::Neg; regression tests
    // typ::bounds::tests::extrude_respects_polarity_across_mut_ref_abstract_app_and_typedef_variance
    // and lang::select_undecided::{extrude_mut_ref_out_of_polymorphic_lambda_refused,
    // extrude_direct_rigid_mut_ref_out_of_lambda_refused,
    // extrude_contravariant_typedef_out_of_lambda_refused,
    // extrude_abstract_mut_ref_out_of_lambda_refused,
    // dec10b_ryouko_default_param_extrudes_invariantly}.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [critical/bug] Incomplete fix for `ti-03`:
    // when `Solving::extrude` twins an open cell `v` to a shallower twin `n` at level `at`,
    // `link_upper` and `link_lower` extrude `v`'s `lower` and `above` bounds directly into `n`'s
    // cell while returning `Type::TVar(n)` at depth `at`. Any rigid variable left unextruded by
    // `(true, Polarity::Neg | Polarity::Inv)` inside `v`'s bounds (such as `&mut 'a`,
    // `Abstract<'a>`, or `fn('a) -> i64`) is hidden from `Solving::escapes`, because
    // `effective_depth_of` does not walk into open cells' `lower`/`above`, and `Solving::outlived`
    // only checks `cell_above` on shallower cells. This lets rigid `'a` escape through an
    // intermediate local binding and re-instantiate freshly on later uses, causing type confusion
    // and panicking `FusedKernel` on a `String` in a `Scalar(I64)` slot. Have `Solving::extrude`
    // return an escape error directly whenever `(true, Polarity::Neg | Polarity::Inv)` hits a rigid
    // variable deeper than `at` (including inside `link_upper` and `link_lower`), and inspect
    // `cell_lower` on shallower cells in `Solving::outlived`. probe:
    // design/review-2026-12-12/repro/t-bounds-a-extrude-twin-escape.gx
    // 2026-12-13 gemini: Checked escapes on extruded lower/upper bounds inside Solving::extrude
    // link_upper/link_lower and fix_cell open_below, and checked cell_lower on shallower cells in
    // Solving::outlived; pinned in lang::cr_types::bounds_extrude_twin_blocks_rigid_escape_refused.
    /// A copy of `t` no deeper than `at`: each deeper cell gets a twin at
    /// `at` per polarity, joined to it by a bound, and has that one twin
    /// there however often it is copied out. A declared variable has a
    /// twin only where its values flow out.
    fn extrude(&mut self, env: &Env, t: &Type, pol: Polarity, at: Level) -> Result<Type> {
        // XCR gemini for gemini: [bug/high] `Solving::extrude` recurses on every cell's
        // lower/upper bounds, `Type::Fn` parts, `Type::ByRef`, `Type::Abstract`,
        // `Type::App`, `Type::Ref` parameters, and `Type::cow_children` without
        // `stack::ensure_sufficient`. A flat chain of 8,000 `let` bindings inside a
        // function written to an outer binding builds a deep type and bound chain
        // without hitting the parser nesting cap and aborts `graphix --check` with a
        // native stack overflow (`SIGABRT`). Wrap `Solving::extrude`'s body in
        // `stack::ensure_sufficient`. probe:
        // design/review-2026-12-12/repro/x-stack-extrude-deep-chain.sh (x-stack-02)
        // 2026-12-13 gemini: Wrapped Solving::extrude in stack::ensure_sufficient;
        // pinned in
        // typ::bounds::tests::iterative_reach_and_extrude_handle_deep_chains.
        ensure_sufficient(|| {
            if self.effective_depth(t) <= at.depth() {
                return Ok(t.clone());
            }
            let twin = |of: &TVar| {
                let _at = AtLevel::enter(at);
                TVar::empty_named(of.name.clone())
            };
            let t = shallow(t);
            match &t {
                Type::TVar(v) => {
                    let key = (v.cell_addr(), pol, at.depth());
                    if let Some((_, level, n)) = self.twins.get(&key)
                        && *level == at
                    {
                        return Ok(Type::TVar(n.clone()));
                    }
                    let keep = |s: &mut Self, n: &TVar| {
                        s.twins.insert(key, (v.clone(), at, n.clone()));
                        s.twinned.push(key)
                    };
                    match (v.is_rigid(), pol) {
                        (true, Polarity::Neg | Polarity::Inv) => Ok(t.clone()),
                        (true, Polarity::Pos) => {
                            if self.sealed {
                                self.sunk.get_or_insert_with(|| v.clone());
                            }
                            debug(|| {
                                let depth = v.level().depth();
                                format!(
                                    "sink of '{} (depth {depth}) at depth {}",
                                    v.name,
                                    at.depth()
                                )
                            });
                            let n = twin(v);
                            keep(self, &n);
                            self.write(v, Kept::Sink(n.clone()));
                            Ok(Type::TVar(n))
                        }
                        (false, _) => {
                            let n = twin(v);
                            keep(self, &n);
                            self.track(v);
                            let (lower, upper) = (v.cell_lower(), v.cell_above());
                            let cell = v.cell();
                            let link_upper = |s: &mut Self| -> Result<()> {
                                s.write(v, Kept::Upper(Type::TVar(n.clone())));
                                s.sent(&n, v);
                                let mut extruded: SmallVec<[Type; 1]> =
                                    SmallVec::with_capacity(lower.len());
                                for l in lower.iter() {
                                    let el = s.extrude(env, l, Polarity::Pos, at)?;
                                    s.escapes(&el, at)?;
                                    extruded.push(el);
                                }
                                if !extruded.is_empty() {
                                    s.track(&n);
                                }
                                n.cell().write().lower = extruded;
                                Ok(())
                            };
                            let link_lower = |s: &mut Self| -> Result<()> {
                                let made = {
                                    let mut c = cell.write();
                                    let made = super::tvar::decided(&c)
                                        && !super::tvar::earlier_task(&c)
                                        && !s.keeps(&c);
                                    if made {
                                        c.lower.push(Type::TVar(n.clone()))
                                    }
                                    made
                                };
                                if made {
                                    s.note(v, Added::Lower)
                                }
                                s.sent(v, &n);
                                s.record_shallow_flow(&n, v);
                                let mut extruded: SmallVec<[Type; 1]> =
                                    SmallVec::with_capacity(upper.len());
                                for u in upper.iter() {
                                    let eu = s.extrude(env, u, Polarity::Neg, at)?;
                                    s.escapes(&eu, at)?;
                                    extruded.push(eu);
                                }
                                for u in extruded.iter() {
                                    if let Type::TVar(u) = u
                                        && !u.is_bound()
                                    {
                                        s.sent(u, &n)
                                    }
                                }
                                if !extruded.is_empty() {
                                    s.track(&n);
                                }
                                n.cell().write().above.set([], extruded);
                                Ok(())
                            };
                            match pol {
                                Polarity::Pos => link_upper(self)?,
                                Polarity::Neg => link_lower(self)?,
                                Polarity::Inv => {
                                    self.track(&n);
                                    link_upper(self)?;
                                    link_lower(self)?;
                                }
                            }
                            Ok(Type::TVar(n))
                        }
                    }
                }
                Type::Fn(ft) => {
                    // a default's type is passed out of the function, as its
                    // result is; a parameter whose own type is its default's
                    // goes both ways
                    let mut args: SmallVec<[FnArgType; 4]> =
                        SmallVec::with_capacity(ft.args.len());
                    for a in ft.args.iter() {
                        let arg_pol = match a.kind.default() {
                            Some(DefaultType::Param) => Polarity::Inv,
                            _ => pol.flip(),
                        };
                        let kind = match &a.kind {
                            FnArgKind::Labeled {
                                name,
                                default: Some(DefaultType::Of(d)),
                            } => FnArgKind::Labeled {
                                name: name.clone(),
                                default: Some(DefaultType::Of(
                                    self.extrude(env, d, pol, at)?,
                                )),
                            },
                            kind => kind.clone(),
                        };
                        let typ = self.extrude(env, &a.typ, arg_pol, at)?;
                        args.push(FnArgType { kind, typ });
                    }
                    let vargs = match &ft.vargs {
                        Some(t) => Some(self.extrude(env, t, pol.flip(), at)?),
                        None => None,
                    };
                    let rtype = self.extrude(env, &ft.rtype, pol, at)?;
                    let throws = self.extrude(env, &ft.throws, pol, at)?;
                    Ok(Type::Fn(Gc::new(FnType {
                        args: GcSlice::from_iter(args),
                        vargs,
                        rtype,
                        throws,
                        explicit_throws: ft.explicit_throws,
                        quantifiers: ft.quantifiers.clone(),
                        lambda_ids: ft.lambda_ids.clone(),
                    })))
                }
                Type::ByRef(Mutability::Mut, x) => Ok(Type::ByRef(
                    Mutability::Mut,
                    Gc::new(self.extrude(env, x, Polarity::Inv, at)?),
                )),
                Type::Abstract { id, params } => {
                    let mut out: SmallVec<[Type; 4]> =
                        SmallVec::with_capacity(params.len());
                    for p in params.iter() {
                        out.push(self.extrude(env, p, Polarity::Inv, at)?);
                    }
                    Ok(Type::Abstract { id: *id, params: GcSlice::from_iter(out) })
                }
                Type::App(c, x) => Ok(Type::App(
                    Gc::new(self.extrude(env, c, Polarity::Inv, at)?),
                    Gc::new(self.extrude(env, x, Polarity::Inv, at)?),
                )),
                Type::Ref(r) if !r.params.is_empty() => {
                    let def = r.resolve_peek(env);
                    let meets = def
                        .as_ref()
                        .and_then(|d| variance::meets(env, d))
                        .filter(|ms| ms.len() == r.params.len());
                    let mut out: SmallVec<[Type; 4]> =
                        SmallVec::with_capacity(r.params.len());
                    for (i, p) in r.params.iter().enumerate() {
                        let param_pol = match (def.as_ref(), meets.as_ref()) {
                            (Some(d), Some(ms)) => {
                                let m = ms[i];
                                if !m.walk() {
                                    let co = m.holds() || m.holds_swapped();
                                    let contra = m.held() || m.held_swapped();
                                    match (co, contra) {
                                        (true, true) => Polarity::Inv,
                                        (true, false) | (false, false) => pol,
                                        (false, true) => pol.flip(),
                                    }
                                } else if variance::covariant_in(
                                    env,
                                    d.typ(),
                                    std::slice::from_ref(&d.params()[i].0.name),
                                ) {
                                    pol
                                } else {
                                    Polarity::Inv
                                }
                            }
                            _ => Polarity::Inv,
                        };
                        out.push(self.extrude(env, p, param_pol, at)?);
                    }
                    Ok(Type::Ref(Gc::new(r.with_params(GcSlice::from_iter(out)))))
                }
                other => {
                    let mut err: Option<anyhow::Error> = None;
                    let rebuilt = other
                        .cow_children(&mut |c| {
                            if err.is_some() {
                                return None;
                            }
                            match self.extrude(env, c, pol, at) {
                                Ok(t) => Some(t),
                                Err(e) => {
                                    err = Some(e);
                                    None
                                }
                            }
                        })
                        .unwrap_or_else(|| other.clone());
                    match err {
                        Some(e) => Err(e),
                        None => Ok(rebuilt),
                    }
                }
            }
        })
    }

    /// A variable of a signature others read whose values the definition
    /// writes outside it: a caller reads the signature alone, and would
    /// not carry its own values there.
    fn sinks_sealed(&mut self, receiver: &TVar) -> Result<()> {
        match self.sunk.take() {
            None => Ok(()),
            Some(var) => {
                Err(anyhow::Error::new(SealedSink { var, receiver: receiver.clone() }))
            }
        }
    }

    /// What is still deeper than `at` once its cells have twins there is a
    /// declared variable of a definition `at` is outside of.
    fn escapes(&self, t: &Type, at: Level) -> Result<()> {
        if self.effective_depth_of(t).0 > at.depth() {
            bail!(
                "a declared type variable meets a value from outside the definition that declares it ({t})"
            )
        }
        Ok(())
    }

    /// The decided `a` goes to the one of `cells`, open members of the
    /// union `b`, whose bounds admit it; among two or more it waits.
    fn among(&mut self, env: &Env, a: &Type, b: &Type, cells: &[&Type]) -> Result<()> {
        let admit: SmallVec<[&Type; 2]> =
            cells.iter().copied().filter(|m| self.probe(env, a, m)).collect();
        match &admit[..] {
            [m] => self.constrain(env, a, m),
            [] => mismatch(env, b, a),
            _ => Ok(self.held.push((a.clone(), b.clone(), false))),
        }
    }

    /// `a`, which is no open cell and no union, fits a member of the union
    /// `b`, whose members are `ms`.
    fn below_union(&mut self, env: &Env, a: &Type, ms: &[Type], b: &Type) -> Result<()> {
        // a member that is a typedef's name or a nested union is met as its members
        let mut members: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen = TypeSeen::new();
        let mut stack: SmallVec<[Type; 4]> = ms.iter().rev().cloned().collect();
        while let Some(m) = stack.pop() {
            match shallow(&m) {
                Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                named @ Type::Ref(_) => {
                    if seen.insert(named.clone()) {
                        stack.push(named.lookup_ref(env)?);
                    }
                }
                t => {
                    if !members.iter().any(|x| strictly_identical(x, &t)) {
                        members.push(t)
                    }
                }
            }
        }
        let primitive = |bit: Typ| {
            members.iter().any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
        };
        if members.iter().any(|m| matches!(m, Type::Any) || strictly_identical(m, a))
            || (matches!(a, Type::Error(_)) && primitive(Typ::Error))
            || (matches!(a, Type::Array(_)) && primitive(Typ::Array))
            || (matches!(a, Type::Map(_)) && primitive(Typ::Map))
        {
            return Ok(());
        }
        // two decided types: the relation over them says, a value's parts
        // spread over the members that take them
        if !a.has_free() {
            let decided: SmallVec<[Type; 4]> =
                members.iter().filter(|m| !m.has_free()).cloned().collect();
            if !decided.is_empty() && super::holds::holds(env, &union_of(decided), a)? {
                return Ok(());
            }
        }
        let cells: SmallVec<[&Type; 2]> =
            members.iter().filter(|m| open(m).is_some()).collect();
        if let Type::Primitive(p) = a {
            let rest = members.iter().fold(*p, |rest, m| match m {
                Type::Primitive(q) => rest & !*q,
                _ => rest,
            });
            return match (rest.is_empty(), &cells[..]) {
                (true, _) => Ok(()),
                (false, [m]) => self.constrain(env, &Type::Primitive(rest), m),
                (false, []) => mismatch(env, b, a),
                (false, _) if self.resolving => {
                    self.among(env, &Type::Primitive(rest), b, &cells)
                }
                (false, _) => Ok(self.held.push((a.clone(), b.clone(), false))),
            };
        }
        let takers: SmallVec<[&Type; 2]> =
            members.iter().filter(|m| open(m).is_none() && alike(m, a)).collect();
        match (&takers[..], &cells[..]) {
            ([m], []) | ([], [m]) => self.constrain(env, a, m),
            ([], []) => mismatch(env, b, a),
            // the choice is made once `a` is decided: a decided member
            // takes it or is out, and what is left takes it if it is one
            _ if self.resolving && (self.placing || !a.has_free()) => {
                let (decided, loose): (SmallVec<[&Type; 2]>, SmallVec<[&Type; 2]>) =
                    takers.iter().copied().partition(|m| !m.has_free());
                // a value with open parts goes to every decided member
                // that takes it, together: no order among them decides it
                if a.has_free() {
                    let fits: SmallVec<[&Type; 2]> = decided
                        .iter()
                        .copied()
                        .filter(|m| self.probe(env, a, m))
                        .collect();
                    if !fits.is_empty() {
                        return fits.iter().try_for_each(|m| self.constrain(env, a, m));
                    }
                } else if decided.iter().any(|m| self.attempt(env, a, m)) {
                    return Ok(());
                }
                // a member written in the value's shape takes it before a
                // bare variable does

                // XCR gemini for gemini: [bug/high] In `Solving::below_union`, the
                // `!self.resolving` path filters `takers` through `self.probe(env, a,
                // m)` to eliminate members whose open cells have incompatible upper
                // bounds, whereas the `self.resolving` path matches raw `loose` without
                // filtering by `self.probe`. When a union constraint `[Array<'a>,
                // Array<'b>]` is held before `'a` and `'b` are bounded, later
                // resolution with `'a <= string` and `'b <= i64` leaves both members in
                // `loose`, pushes the constraint back onto `held`, and fails once `'b`
                // fixes to `Bottom` — making the check accept or refuse depending
                // solely on parameter order. Filter `loose` with `self.probe(env, a,
                // m)` under `self.resolving` (matching the `!self.resolving` branch)
                // before matching `[m]` / `[]` / `_`. probe:
                // design/review-2026-12-12/repro/t-bounds-a-below-union-loose-order.gx
                // (t-bounds-a-06)
                // 2026-12-13 gemini: Filtered loose through self.probe under
                // self.resolving when attempts==0 and loose.len()>1, committing only
                // when held does not grow; pinned in
                // lang::cr_types::bounds_below_union_resolving_filters_loose_by_probe.
                let loose_probed = self.attempts == 0 && loose.len() > 1;
                let able: SmallVec<[&Type; 2]> = if loose_probed {
                    let prev = std::mem::replace(&mut self.resolving, false);
                    let able =
                        loose.iter().copied().filter(|m| self.probe(env, a, m)).collect();
                    self.resolving = prev;
                    able
                } else {
                    loose
                };
                match &able[..] {
                    [m] => {
                        let resolved = self.attempting(|s| {
                            let n = s.held.len();
                            s.constrain(env, a, m)?;
                            if loose_probed && s.held.len() > n {
                                bail!("ambiguous choice still deferred")
                            }
                            Ok(())
                        });
                        match resolved {
                            true => Ok(()),
                            false if loose_probed => {
                                Ok(self.held.push((a.clone(), b.clone(), false)))
                            }
                            false => self.among(env, a, b, &cells),
                        }
                    }
                    [] => self.among(env, a, b, &cells),
                    _ => Ok(self.held.push((a.clone(), b.clone(), false))),
                }
            }
            // a member that cannot take `a` as its cells are bounded never
            // will: a bound only narrows. A question asks it of no member,
            // or one inside another would walk every path through a
            // recursive definition
            _ if self.attempts > 0 => Ok(self.held.push((a.clone(), b.clone(), false))),
            _ => {
                let able: SmallVec<[&Type; 2]> =
                    takers.iter().copied().filter(|m| self.probe(env, a, m)).collect();
                match (&able[..], &cells[..]) {
                    ([m], []) | ([], [m]) => self.constrain(env, a, m),
                    _ => Ok(self.held.push((a.clone(), b.clone(), false))),
                }
            }
        }
    }

    /// Relate `ErrChain<p> <= ErrChain<q>`. Defer when either payload is still
    /// undecided (if `defer` is true); refuse when a variable or chain-shaped
    /// struct leaves flattening unknown unless `p <= q` already fails.
    fn relate_chains(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        p: &Type,
        q: &Type,
        defer: bool,
    ) -> Result<()> {
        let (pd, qd) = (deep(p), deep(q));
        if matches!(pd, Type::Bottom)
            || strictly_identical(&pd, &qd)
            || matches!(qd, Type::Any)
        {
            return Ok(());
        }
        let mut ambig: Option<anyhow::Error> = None;
        for x in [p, q] {
            match chain_status(env, x)? {
                ChainStatus::AmbiguousVar(v) => {
                    ambig.get_or_insert_with(|| chain_var_ambiguous(&v));
                }
                ChainStatus::AmbiguousStruct => {
                    ambig.get_or_insert_with(chain_struct_ambiguous);
                }
                ChainStatus::Undecided if defer => {
                    let made = self.site();
                    self.chains.push((Chained::Relation(a.clone(), b.clone()), made));
                    return Ok(());
                }
                ChainStatus::Undecided
                | ChainStatus::Always
                | ChainStatus::NeverConcrete
                | ChainStatus::NeverVar(_) => (),
            }
        }
        if let Some(err) = ambig {
            if !self.probe(env, p, q) {
                return self.constrain(env, p, q);
            }
            return Err(err);
        }
        let (p, q) = (chain_error(env, p.clone())?, chain_error(env, q.clone())?);
        self.constrain(env, &p, &q)
    }

    /// A pair with a typedef's name on a side, by what the name stands for.
    fn unfolded(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        let (pa, pb) = (chain_payload(env, a), chain_payload(env, b));
        if let (Some(p), Some(q)) = (&pa, &pb) {
            return self.relate_chains(env, a, b, p, q, true);
        }
        if let Some(p) = pa.as_ref().or(pb.as_ref()) {
            match chain_status(env, p)? {
                ChainStatus::AmbiguousVar(v) => return Err(chain_var_ambiguous(&v)),
                ChainStatus::AmbiguousStruct => return Err(chain_struct_ambiguous()),
                ChainStatus::Undecided => {
                    let made = self.site();
                    self.chains.push((Chained::Relation(a.clone(), b.clone()), made));
                    return Ok(());
                }
                ChainStatus::Always
                | ChainStatus::NeverConcrete
                | ChainStatus::NeverVar(_) => (),
            }
        }
        // two applications of one definition are related by their
        // arguments, each as the definition's body meets its parameter,
        // where the body leaves that no choice, or where an instance's
        // signature is met with its definition's: each argument there is
        // what the instance made of the definition's
        // a parameter at ⊥ is met by what the name stands for (D50)
        let bottom = |r: &crate::typ::TypeRef| {
            r.params.iter().any(|p| matches!(deep(p), Type::Bottom))
        };
        if let (Type::Ref(ra), Type::Ref(rb)) = (a, b)
            && ra.params.len() == rb.params.len()
            && !bottom(ra)
            && let Some((da, db)) = ra.resolve_peek(env).zip(rb.resolve_peek(env))
            && let same_def = da.def_key() == db.def_key()
            && (same_def || variance::bodies_embed(env, &da, &db))
            && let Some(meets) = variance::meets(env, &da)
        {
            let pairs = || ra.params.iter().zip(rb.params.iter()).zip(meets.iter());
            let deriving = self.deriving;
            let by_argument = |m: &variance::Meets| !m.walk() || (deriving && m.asks());
            if pairs().all(|((x, y), m)| by_argument(m) || strictly_identical(x, y)) {
                for ((x, y), m) in pairs().filter(|(_, m)| by_argument(m)) {
                    let holds = m.holds() || m.holds_swapped();
                    let held = m.held() || m.held_swapped();
                    if !same_def && m.held_swapped() {
                        self.constrain(env, y, x)?;
                        if holds {
                            self.constrain(env, x, y)?
                        }
                    } else {
                        if holds {
                            self.constrain(env, x, y)?
                        }
                        if held {
                            self.constrain(env, y, x)?
                        }
                    }
                }
                return Ok(());
            }
        }
        let prints = (self.unfolding.len() + self.unfolded.len() > Prints::FEW)
            .then(|| self.prints.of(a).zip(self.prints.of(b)))
            .flatten();
        let pair = Unfold::new(env, a, b, prints);
        if self.unfolding.iter().chain(self.unfolded.iter()).any(|u| u.is(&pair)) {
            return Ok(());
        }
        let def_key = |t: &Type| match t {
            Type::Ref(r) => r.resolve_peek(env).map(|d| d.def_key()),
            _ => None,
        };
        let key = (def_key(a), def_key(b));
        if self.unfold_steps.get(&key).copied().unwrap_or(0) >= WALK_PAIRS {
            bail!(
                "type check exceeded the recursive expansion limit ({WALK_PAIRS} pairs) \
                 comparing {b} and {a}: annotate the types"
            );
        }
        let expand = |t: &Type| match t {
            Type::Ref(_) => t.lookup_ref(env),
            t => Ok(t.clone()),
        };
        let (x, y) = (expand(a)?, expand(b)?);
        *self.unfold_steps.entry(key).or_insert(0) += 1;
        self.unfolding.push(pair);
        let r = self.constrain(env, &x, &y);
        let pair = self.unfolding.pop();
        match self.unfolding.is_empty() {
            true => {
                self.unfolded.clear();
                self.unfold_steps.clear();
            }
            false if r.is_ok() => self.unfolded.extend(pair),
            false => (),
        }
        // a refusal names the types as they were written, with open cells at
        // their lower bounds
        r.map_err(|e| match e.to_string().starts_with("type mismatch") {
            true => {
                let (b, a) = (at_lower_bound(b), at_lower_bound(a));
                super::contains::TypeMismatch::beyond_bound(env, &b, &a)
                    .unwrap_or_else(|| anyhow!("type mismatch {b} does not contain {a}"))
            }
            false => e,
        })
    }

    /// What the result of `ft` is read to make is made by its calls. An
    /// instance's types are fitted to what the check decided, where its
    /// copies carry what the check's calls made.
    fn made_by_calls(&mut self, ft: &FnType) {
        if self.deriving {
            return;
        }
        for v in cells_in(&ft.rtype).iter().filter(|v| reads_type(v)) {
            self.has_type_directed = true;
            self.write(v, Kept::Made);
        }
    }

    /// `f` may be called wherever `g` may be.
    fn fn_below(&mut self, env: &Env, f: &FnType, g: &FnType) -> Result<()> {
        // a function that goes where a function type is held is called
        // through it: what its result's type is read to make is made
        self.made_by_calls(f);
        let signature = std::mem::take(&mut self.signature);
        let own = std::mem::take(&mut self.method);
        let shared = self.shared;
        self.shared = shared && !own;
        let positional = |ft: &FnType| -> SmallVec<[Type; 4]> {
            let args = ft.args.iter();
            args.filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
                .map(|a| a.typ.clone())
                .collect()
        };
        let labeled = |ft: &FnType| -> SmallVec<[(ArcStr, FnArgType); 4]> {
            ft.args
                .iter()
                .filter_map(|a| a.label().map(|n| (n.clone(), a.clone())))
                .collect()
        };
        let (fp, gp) = (positional(f), positional(g));
        // a site's view of its callee lists the arguments its call passes,
        // and a variadic callee takes the rest of them; a function held
        // as another type is called as that type says
        let rest = match (&f.vargs, &g.vargs) {
            (Some(fv), None) if signature => Some(fv),
            (Some(fv), Some(gv)) => {
                self.constrain(env, gv, fv)?;
                None
            }
            (None, None) => None,
            (Some(_), None) => bail!(
                "type mismatch: a variadic function where one of {} arguments is wanted",
                gp.len()
            ),
            (None, Some(_)) => bail!(
                "type mismatch: a function of {} arguments where a variadic one is wanted",
                fp.len()
            ),
        };
        if fp.len() > gp.len() || (fp.len() < gp.len() && rest.is_none()) {
            bail!(
                "type mismatch: a function of {} arguments where one of {} is wanted",
                fp.len(),
                gp.len()
            )
        }
        for (i, ga) in gp.iter().enumerate() {
            match (fp.get(i), rest) {
                (Some(fa), _) => {
                    self.constrain(env, ga, fa).map_err(|e| takes_nothing(fa, e))?
                }
                (None, Some(fv)) => self.constrain(env, ga, fv)?,
                (None, None) => (),
            }
        }
        let (fl, gl) = (labeled(f), labeled(g));
        // a label `f` lets a call leave out: a call through `g` that leaves
        // it out passes `f`'s default, as if the call had written it
        for (name, fa) in fl.iter().filter(|(_, a)| a.kind.has_default()) {
            match gl.iter().find(|(n, _)| n == name) {
                // every call through `g` passes it
                Some((_, ga)) if !ga.kind.has_default() => (),
                // an instance's signature is its own: it holds the default
                // where its call leaves a label it lists out, and no call
                // goes through it
                Some((_, ga)) if signature => {
                    if self.leaves.contains(name) {
                        self.omitted(env, name, fa)?;
                        if let (Some(given), Some(wanted)) =
                            (fa.kind.own_default(), ga.kind.default())
                        {
                            let (given, wanted) =
                                (given.clone(), wanted.of(&ga.typ).clone());
                            self.constrain(env, &given, &wanted)?;
                        }
                    }
                }
                // a trait method's own label: a call that leaves it out
                // passes the default of the implementation its receiver
                // picks ([`Use::Defaults`])
                Some((_, ga)) if matches!(ga.kind.default(), Some(DefaultType::Each)) => {
                    ()
                }
                Some((_, ga)) => self.passed_default(env, name, fa, ga)?,
                None => self.omitted(env, name, fa)?,
            }
        }
        for (name, ga) in gl.iter() {
            match fl.iter().find(|(n, _)| n == name) {
                Some((_, fa)) if ga.kind.has_default() && !fa.kind.has_default() => {
                    bail!("type mismatch: #{name} is required")
                }
                Some((_, fa)) => self.constrain(env, &ga.typ, &fa.typ)?,
                None => bail!("type mismatch: no argument #{name}"),
            }
        }
        if let Some((name, _)) = fl
            .iter()
            .find(|(n, a)| !a.kind.has_default() && !gl.iter().any(|(m, _)| m == n))
        {
            bail!("type mismatch: #{name} is required")
        }
        self.shared = shared;
        self.constrain(env, &f.rtype, &g.rtype)?;
        self.constrain(env, &f.throws, &g.throws)
    }

    /// Declare `bound` of the open cell `v`, which nothing has flowed into
    /// yet: every value of it will be one of `bound`.
    pub fn declare(&mut self, v: &TVar, bound: Type) {
        if matches!(bound, Type::Bound(Bound::Concrete | Bound::Function)) {
            self.has_type_directed = true;
        }
        v.cell().write().above.add_declared(bound);
        self.track(v)
    }

    /// Have `v` among the cells this check fixes.
    pub fn track(&mut self, v: &TVar) {
        let listed = {
            let cell = v.cell();
            let mut c = cell.write();
            self.keeps(&c)
                || super::tvar::earlier_task(&c)
                || std::mem::replace(&mut c.solving.get_or_insert_default().listed, true)
        };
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

    /// `e`, a refusal found fixing or judging the cell `v`, placed where
    /// `v` was first bounded unless it says where it arose.
    fn placed_at(&self, v: &TVar, e: anyhow::Error) -> anyhow::Error {
        match self.cells.iter().position(|c| c.same_cell(v)) {
            Some(i) => placed(&self.made_at[i], e),
            None => e,
        }
    }

    /// How many cells the check has met: a definition's own are those met
    /// after its mark.
    pub fn mark(&self) -> usize {
        self.cells.len()
    }
}

/// The refusal of `op`, a `?` or a `$`, over an operand of the decided
/// type `t`, which holds nothing either takes off.
pub fn strips_nothing(op: char, t: &Type) -> anyhow::Error {
    anyhow!("cannot use the {op} operator on {t}, it has no error and no null")
}

/// What `?` and `$` leave of the decided type `t`: `t` less its errors,
/// or, where it holds none, less null, and one of the two it must hold.
/// With it, the payloads of the errors taken off, which a `?` raises
/// (`raises`) and so must know.
pub fn strip(env: &Env, t: &Type, raises: bool) -> Result<(Type, SmallVec<[Type; 2]>)> {
    strip_inner(env, t, raises, raises)
}

/// The error payloads currently known in `t` for diagnostics when a raise
/// fails against a sealed catch before open members are fixed.
pub fn strip_payloads(env: &Env, t: &Type) -> Result<SmallVec<[Type; 2]>> {
    Ok(strip_inner(env, t, true, false)?.1)
}

fn strip_inner(
    env: &Env,
    t: &Type,
    raises: bool,
    check_open: bool,
) -> Result<(Type, SmallVec<[Type; 2]>)> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    if raises && members.iter().any(|m| matches!(m, Type::Any)) {
        bail!(
            "the operand of ? has type {t}, so the error it raises is not known: cast \
             it to a type whose error is (a Result), or use $"
        )
    }
    let null = !holds_errors(&members);
    let has_null = |m: &Type| matches!(m, Type::Primitive(p) if p.contains(Typ::Null));
    let nulls = members.iter().any(has_null);
    let nullable = |m: &Type| matches!(m, Type::Bottom) || has_null(m);
    if null && !members.is_empty() && !members.iter().any(nullable) {
        return Err(strips_nothing(if raises { '?' } else { '$' }, t));
    }
    if check_open && !null {
        check_open_members_no_error(env, t, &members)?;
    }
    let (left, mut payloads) = strip_members(members);
    // a `?` that takes a null off raises a `NullError` of the operand's
    // text; over an operand no value reaches there is none to take
    if raises && null && nulls {
        let text = Type::Primitive(Typ::String.into());
        let raised = (ArcStr::from("NullError"), GcSlice::from_iter([text]));
        payloads.push(Type::Variant(raised.0, raised.1, Default::default()))
    }
    // a raise extends a chain rather than nesting it: an error that is a
    // chain already is raised as what the chain is over

    // XCR gemini for gemini: [bug/critical] `strip_inner` evaluates `chain_status` and
    // `Type::chain_error_type` on each `Error` member independently instead of on the
    // union of all raised payloads, whereas runtime `SiteValues::wrap_error`
    // (`node::error::raised_chain` / `raised_payload`) extends a chain only when the
    // combined payload union is all chains and wraps whole otherwise. On a `?` operand
    // mixing `Error<ErrChain<T>>` with a non-chain `Error<U>`, the checker collapses
    // `ErrChain<T>` to `T` while runtime wraps the `ErrChain` struct whole, causing a
    // runtime `TypeViolation`, exhaustive-select coverage hole, or wrong JIT
    // computation. Judge `chain_status` and `Type::chain_error_type` on `union_of` all
    // raised `payloads` together (collapsing only when the combined union is all
    // chains, and deferring via `hold_strip` if `chain_status` is `Undecided`). probe:
    // design/review-2026-12-12/repro/c-error-op-mixed-chain-qop.gx (c-error-op-01)
    // 2026-12-13 gemini: Evaluated chain_status and Type::chain_error_type on union_of
    // all raised payloads together in strip_inner so mixed chain/non-chain ? operands
    // wrap whole; pinned in
    // lang::cr_types::bounds_strip_mixed_chain_and_non_chain_qop.
    if raises && !payloads.is_empty() {
        let combined = deep(&union_of(payloads.iter().cloned()));
        match chain_status(env, &combined)? {
            ChainStatus::AmbiguousStruct => return Err(chain_struct_ambiguous()),
            ChainStatus::Always => {
                let error = combined.chain_error_type(env)?.unwrap_or(combined);
                payloads.clear();
                payloads.push(error);
            }
            ChainStatus::Undecided | ChainStatus::AmbiguousVar(_) => {
                if let Some(error) = combined.chain_error_type(env)? {
                    payloads.clear();
                    payloads.push(error);
                }
            }
            ChainStatus::NeverConcrete | ChainStatus::NeverVar(_) => (),
        }
    }
    Ok((left, payloads))
}

/// `?` raises the errors its operand's decided members hold, and the handler
/// it joins them into is fixed there: an open or declared member without
/// `NoError` may hold an error that is raised past its handler, so it is
/// refused.
pub fn check_open_member_no_error(env: &Env, typ: &Type) -> Result<()> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, typ, &mut members)?;
    check_open_members_no_error(env, typ, &members)
}

fn check_open_members_no_error(env: &Env, typ: &Type, members: &[Type]) -> Result<()> {
    for m in members {
        let Type::TVar(tv) = m else { continue };
        if tv.binding().is_some() || !tv.may_hold_error(env)? {
            continue;
        }
        let name = format_compact!("{tv}");
        let declared = tv.is_rigid() || (!tv.generated() && tv.level().is_generic());
        crate::format_with_flags(PrintFlag::DerefTVars, || match declared {
            true => bail!(
                "the operand of ? has type {typ}, where {name} is any type its \
                 bounds admit, an error among them that ? would raise past \
                 its handler: declare {name}: NoError"
            ),
            false => bail!(
                "the operand of ? has type {typ}, where {name} is not decided \
                 here and may hold an error that ? would raise past its \
                 handler: annotate it with a type that holds no error"
            ),
        })?
    }
    Ok(())
}

/// The members of `t`, a name that stands for a union, an error, a
/// primitive or `Any` read as what it stands for, each name once.
fn members_of(env: &Env, t: &Type, out: &mut SmallVec<[Type; 4]>) -> Result<()> {
    fn go(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 4]>,
        seen: &mut TypeSeen,
    ) -> Result<()> {
        // XCR gemini for gemini: [bug/critical] `members_of` does not expand filled
        // `Type::App(c, x)` via `Type::app_filled` (unlike `Solving::stripped`,
        // `chain_status`, and `Type::chain_error_type`). After `Solving::stripped`
        // strips an error constructor returned as a filled `Type::App` (such as `'c: Id
        // |x: 'c<`A>| Id::id(x)` with `type ErrBox<'e> = Error<'e>`) and types `r?` or
        // `r$` as `Bottom`, `Qop::typecheck1` calls `Strip::by_bounds` on the
        // unexpanded operand type, where `members_of` returns `[Type::App(..)]`,
        // `strips_errors` returns `false`, and `self.strip` is overwritten to
        // `Strip::Null`. At runtime `?` and `$` pass `Value::Error` straight through
        // unstripped as the success value, crashing `FusedKernel` on a `Scalar(I64)`
        // slot mismatch. Expand filled `Type::App(c, x)` via `Type::app_filled` in
        // `members_of`, and add the same `Type::App` arm to
        // `node::error::raised_payload` and `typ::contains::flatten_members`. probe:
        // design/review-2026-12-12/repro/c-error-op-app-qop-strip.gx (c-error-op-03)
        // 2026-12-13 gemini: Landed filled Type::App expansion in bounds::members_of
        // and contains::flatten_members (pinned in
        // lang::cr_types::bounds_qop_strips_filled_type_app_error_constructor);
        // remaining Type::App arm in node::error::raised_payload lands in Wave 2-B.
        // 2026-12-14 gemini: Added filled Type::App arm in node::error::raised_payload
        // completing bounds::members_of and contains::flatten_members fix; pin
        // lang::cr_w2b::c_error_op_03_filled_type_app_error_constructor_stripped
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => ms.iter().try_for_each(|m| go(env, m, out, seen)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, out, seen),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(_) if !seen.insert(named.clone()) => Ok(()),
                named @ Type::Ref(_) => match named.lookup_ref(env)? {
                    body @ (Type::Set(_)
                    | Type::Ref(_)
                    | Type::TVar(_)
                    | Type::App(..)) => go(env, &body, out, seen),
                    body @ (Type::Error(_)
                    | Type::Primitive(_)
                    | Type::Any
                    | Type::Bottom) => Ok(out.push(body)),
                    _ => Ok(out.push(named.clone())),
                },
                _ => Ok(out.push(s)),
            }
        })
    }
    let mut seen = TypeSeen::new();
    go(env, t, out, &mut seen)
}

/// Whether a member of the union `u` is a variable nothing decided: a
/// value of any type asked to be of `u` would have decided it, so `u`
/// asks nothing that a use as another type contradicts.
fn undecided_member(env: &Env, u: &Type) -> Result<bool> {
    let undecided =
        |t: &Type| matches!(t, Type::TVar(_)) && matches!(shallow(t), Type::Bottom);
    Ok(match u {
        Type::Set(ms) => ms.iter().any(undecided),
        Type::Ref(r) if r.params.iter().any(undecided) => {
            let params = r.params.iter().map(|p| match undecided(p) {
                true => Type::Any,
                false => p.clone(),
            });
            let any = Type::Ref(Gc::new(r.with_params(GcSlice::from_iter(params))));
            matches!(stands_for(env, &any)?, Type::Any)
        }
        _ => false,
    })
}

/// The declared variables of `t` that a predicate (`Ordered`, `Discernible`,
/// `Data`, or `Concrete`) reaches, unfolding abstract types that compare by
/// their representation (or whose parameters carry data).
fn compared_vars(
    env: &Env,
    t: &Type,
    bound: Bound,
    follow_lowers: bool,
    out: &mut SmallVec<[TVar; 4]>,
) {
    fn go(
        env: &Env,
        t: &Type,
        bound: Bound,
        follow_lowers: bool,
        out: &mut SmallVec<[TVar; 4]>,
        seen: &mut SmallVec<[Type; 4]>,
        seen_addrs: &mut AHashSet<usize>,
        keep: &mut Vec<Type>,
    ) {
        ensure_sufficient(|| {
            let s = shallow(t);
            if let Some(addr) = node_addr(&s) {
                if !seen_addrs.insert(addr) {
                    return;
                }
                keep.push(s.clone());
            }
            match &s {
                Type::TVar(v) if v.is_rigid() => {
                    if !out.iter().any(|u| u.same_cell(v)) {
                        out.push(v.clone())
                    }
                }
                Type::TVar(v) if follow_lowers => {
                    if seen_addrs.insert(v.cell_addr()) {
                        for l in v.cell_lower().iter() {
                            go(env, l, bound, follow_lowers, out, seen, seen_addrs, keep)
                        }
                    }
                }
                Type::TVar(_) | Type::Fn(_) | Type::ByRef(..) => (),
                Type::App(c, x) => {
                    if let Some(filled) = Type::app_filled(c, x) {
                        go(
                            env,
                            &filled,
                            bound,
                            follow_lowers,
                            out,
                            seen,
                            seen_addrs,
                            keep,
                        )
                    }
                }
                // XCR gemini for gemini: [bug/high] `compared` and `compared_through_lowers`
                // both skip `Type::Abstract { .. }` unconditionally on the stale assumption
                // that abstract types compare by identity. Abstract types without an `Ord` (for
                // `Ordered`) or `Eq` (for `Discernible`) impl actually compare by their
                // representation (`cast::compared_rep`), and `holds_sealed` relies on
                // `compared` and `compared_through_lowers` to verify rigid type variables
                // reached by comparison. As a result, comparing `Wrap<'a>` (`type Wrap<'a> =
                // Abstract<'a>`) inside a generic definition or trait impl passes `--check`
                // without requiring `'a: Ordered` or `'a: Discernible`, causing check-vs-build
                // divergence when instantiated with a non-comparable type such as a function.
                // Pass `ordered: bool` into `compared` and `compared_through_lowers` and, for
                // `Type::Abstract`, look up `cast::compared_rep` for
                // `CoreTrait::Ord`/`CoreTrait::Eq` and recurse into the representation while
                // tracking visited types in `seen`. probe:
                // design/review-2026-12-12/repro/t-bounds-a-abstract-compared-ord.gx
                // (t-bounds-a-04)
                // 2026-12-13 gemini: Threaded ordered: bool into
                // compared/compared_through_lowers and recursed into cast::compared_rep for
                // Type::Abstract with seen cycle guard; pinned in
                // lang::cr_types::bounds_compared_checks_abstract_representation_refused.
                Type::Abstract { id, params } => match bound {
                    Bound::Ordered | Bound::Discernible => {
                        let kind = match bound {
                            Bound::Ordered => CoreTrait::Ord,
                            _ => CoreTrait::Eq,
                        };
                        if !env.implements_type(kind, *id, params)
                            && !seen.iter().any(|x| strictly_identical(x, &s))
                            && let Some(made) = env.abstract_reps.get(id)
                        {
                            seen.push(s.clone());
                            let rep = made.instantiate_with(params);
                            go(
                                env,
                                &rep,
                                bound,
                                follow_lowers,
                                out,
                                seen,
                                seen_addrs,
                                keep,
                            );
                        }
                    }
                    Bound::Data | Bound::Concrete => {
                        for p in params.iter() {
                            go(env, p, bound, follow_lowers, out, seen, seen_addrs, keep);
                        }
                    }
                    _ => (),
                },
                named @ Type::Ref(_) => {
                    if !seen.iter().any(|x| strictly_identical(x, named)) {
                        seen.push(named.clone());
                        if let Ok(body) = named.lookup_ref(env) {
                            go(
                                env,
                                &body,
                                bound,
                                follow_lowers,
                                out,
                                seen,
                                seen_addrs,
                                keep,
                            )
                        }
                    }
                }
                t => {
                    let _ = t.try_for_each_child::<()>(&mut |c| {
                        go(env, c, bound, follow_lowers, out, seen, seen_addrs, keep);
                        ControlFlow::Continue(())
                    });
                }
            }
        })
    }
    let mut seen = SmallVec::new();
    let mut seen_addrs: LPooled<AHashSet<usize>> = LPooled::take();
    let mut keep: LPooled<Vec<Type>> = LPooled::take();
    go(env, t, bound, follow_lowers, out, &mut seen, &mut seen_addrs, &mut keep);
}

/// Whether an operation reads the type `v` stands for to know what to do:
/// it is bounded `Concrete` or `Function`.
fn reads_type(v: &TVar) -> bool {
    v.cell_above()
        .iter()
        .any(|c| matches!(c, Type::Bound(Bound::Concrete | Bound::Function)))
}

/// Refuse a `Concrete` or `Function` cell decided as ⊥ where an operation
/// reads its type (`made` when a call's result is made of it).
pub(crate) fn refuse_bottom_type_directed(v: &TVar, made: bool) -> Result<()> {
    refuse_bottom_type_directed_with_role(v, made, None)
}

fn refuse_bottom_type_directed_with_role(
    v: &TVar,
    made: bool,
    role: Option<&CallRole>,
) -> Result<()> {
    for p in v.cell_above().iter() {
        match p {
            Type::Bound(Bound::Concrete) if made => match role {
                Some(CallRole::UserResult) => bail!(
                    "the type '{} must be known here, an operation reads it to \
                     know what to make: annotate where its result goes (the binding \
                     taking this call's result or the function's return type)",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be known here, an operation reads it to \
                     know what to make: annotate where its result goes",
                    ShortName(&v.name)
                ),
            },
            Type::Bound(Bound::Concrete) => match role {
                Some(CallRole::Param(param)) => bail!(
                    "the type '{} must be known here, a type-directed operation \
                     reads it: annotate it (parameter {param})",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be known here, a type-directed operation \
                     reads it: annotate it",
                    ShortName(&v.name)
                ),
            },
            Type::Bound(Bound::Function) => match role {
                Some(CallRole::Param(param)) => bail!(
                    "the type '{} must be a function here, an operation reads \
                     its signature: annotate it (parameter {param})",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be a function here, an operation reads \
                     its signature: annotate it",
                    ShortName(&v.name)
                ),
            },
            _ => (),
        }
    }
    Ok(())
}

fn infinite() -> anyhow::Error {
    anyhow!(
        "infinite type: a value here would hold a value of its own type (a function \
         passed or returning itself, a collection holding itself); declare a named \
         recursive type and annotate the binding"
    )
}

/// The cells of `roots` are of finite types: nothing that flows into one
/// holds it inside a type, directly or through the cells that flow in. One
/// pass over the cells they reach: a cell holds itself inside a type where
/// a cycle through it passes inside a type, so where its strongly connected
/// component (by what flows into what) holds such an edge between two of
/// its own cells.
fn finite_all<'a>(roots: impl IntoIterator<Item = &'a TVar>) -> Result<()> {
    struct Graph {
        index: LPooled<AHashMap<usize, usize>>,
        nodes: LPooled<Vec<TVar>>,
        work: LPooled<Vec<usize>>,
    }
    impl Graph {
        fn add(&mut self, v: &TVar) -> usize {
            let n = self.nodes.len();
            match self.index.entry(v.cell_addr()) {
                std::collections::hash_map::Entry::Occupied(e) => *e.get(),
                std::collections::hash_map::Entry::Vacant(e) => {
                    e.insert(n);
                    self.nodes.push(v.clone());
                    self.work.push(n);
                    n
                }
            }
        }
    }
    let mut g =
        Graph { index: LPooled::take(), nodes: LPooled::take(), work: LPooled::take() };
    let roots: SmallVec<[usize; 8]> = roots.into_iter().map(|v| g.add(v)).collect();
    // each cell's edges: to what flows into it, `true` where inside a type
    let mut edges: LPooled<Vec<SmallVec<[(usize, bool); 4]>>> = LPooled::take();
    while let Some(i) = g.work.pop() {
        let u = g.nodes[i].clone();
        let mut out: SmallVec<[(usize, bool); 4]> = SmallVec::new();
        let fed = feeders(&u).into_iter().map(Type::TVar);
        for l in u.cell_lower().into_iter().chain(fed) {
            match &shallow(&l) {
                Type::TVar(w) => out.push((g.add(w), false)),
                t => {
                    let mut cells = SmallVec::new();
                    cells_of(t, true, &mut cells);
                    out.extend(cells.iter().map(|c| (g.add(c), true)))
                }
            }
        }
        if edges.len() <= i {
            edges.resize_with(i + 1, SmallVec::new)
        }
        edges[i] = out;
    }
    edges.resize_with(g.nodes.len(), SmallVec::new);
    // Tarjan's components, without recursion
    const NONE: usize = usize::MAX;
    let n = g.nodes.len();
    let (mut order, mut low, mut comp): (Vec<usize>, Vec<usize>, Vec<usize>) =
        (vec![NONE; n], vec![0; n], vec![NONE; n]);
    let mut on: Vec<bool> = vec![false; n];
    let (mut stack, mut calls): (Vec<usize>, Vec<(usize, usize)>) = (vec![], vec![]);
    let (mut next, mut comps) = (0, 0);
    for s in 0..n {
        if order[s] != NONE {
            continue;
        }
        order[s] = next;
        low[s] = next;
        next += 1;
        stack.push(s);
        on[s] = true;
        calls.push((s, 0));
        while let Some(&(v, e)) = calls.last() {
            if let Some(&(w, _)) = edges[v].get(e) {
                calls.last_mut().unwrap().1 += 1;
                if order[w] == NONE {
                    order[w] = next;
                    low[w] = next;
                    next += 1;
                    stack.push(w);
                    on[w] = true;
                    calls.push((w, 0))
                } else if on[w] {
                    low[v] = low[v].min(order[w])
                }
                continue;
            }
            calls.pop();
            if let Some(&(p, _)) = calls.last() {
                low[p] = low[p].min(low[v])
            }
            if low[v] == order[v] {
                while let Some(w) = stack.pop() {
                    on[w] = false;
                    comp[w] = comps;
                    if w == v {
                        break;
                    }
                }
                comps += 1
            }
        }
    }
    let mut infinite_comp: Vec<bool> = vec![false; comps];
    for (i, out) in edges.iter().enumerate() {
        for &(j, inside) in out.iter() {
            if inside && comp[i] == comp[j] {
                infinite_comp[comp[i]] = true
            }
        }
    }
    match roots.iter().any(|&r| infinite_comp[comp[r]]) {
        true => Err(infinite()),
        false => Ok(()),
    }
}

/// Decide a cell a check left open as the check would have: by what flows
/// into it, else by what is asked of it, else as nothing; and judge its
/// predicates of what it takes. At an input's end, and where a build meets a
/// cell no check decided.
pub fn settle_left(env: &Env, v: &TVar) -> Result<()> {
    let mut s = Solving::default();
    s.fix(env, v)?;
    s.judge(env)
}

/// Hold a lookup's key to the comparison rule against the keys of the map
/// type `map`: one of the two types holds the other, or the lookup finds
/// nothing whatever the map holds. Judged when the check fixes the cells;
/// outside a check (an instance's bind) there is nothing to record.
pub fn lookup_key_compared(env: &Env, map: &Type, key: &Type) -> Result<()> {
    let keys = Type::empty_tvar();
    Type::map(keys.clone(), Type::empty_tvar()).check_contains(env, map)?;
    with(|s| s.compare(keys, key.clone(), false));
    Ok(())
}

/// The cells `t` holds that nothing has decided, declared variables
/// among them.
pub fn cells_in(t: &Type) -> SmallVec<[TVar; 4]> {
    let mut cells = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells
}

/// Whether `t` is a scheme a check by bounds made: one of its cells is a
/// scheme's variable there.
pub fn scheme(t: &Type) -> bool {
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

/// The types of the instance of the scheme `def` that is used as `at`, a
/// decided type: a copy of each of the scheme's cells, fixed, under the
/// address of the cell it is the copy of. An instance is built from its
/// definition's check through this, in whatever task builds it.
pub fn instance(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
) -> Result<AHashMap<usize, TVar>> {
    instance_above(env, def, at, leaves, Level::GENERIC.depth() - 1)
}

/// A use of `t` at the level `at`: a copy of each cell no definition owns
/// (a scheme's variable, a written type's own), every other cell shared.
/// The one rule of what a use copies. What the copy owes is judged by the
/// running check, or, made outside one, by the check of the use.
pub fn instantiate(t: &Type, at: Level) -> Type {
    instantiate_through(t, at, &mut LPooled::take())
}

/// Replay any queued outer-to-copy bounds on the running check before opening
/// rigid gates over newly instantiated cells.
pub fn drain_outer_replay(env: &Env) -> Result<()> {
    with(|s| s.drain_outer_replay(env)).unwrap_or(Ok(()))
}

/// [`instantiate`] through `copies`, the cells copied already: a cell it
/// maps is its copy, any other cell no definition owns is copied into it
/// once, and every other cell is shared, a bound one as its binding.
pub fn instantiate_through(
    t: &Type,
    at: Level,
    copies: &mut AHashMap<usize, TVar>,
) -> Type {
    let t = match copies.is_empty() {
        true => t.clone(),
        false => t.rename_with(copies),
    };
    if !holds_unowned(&t) {
        return t;
    }
    let above = Level::GENERIC.depth() - 1;
    if let Some(t) = with(|s| s.instantiate_into(&t, above, at, copies)) {
        return t;
    }
    let mut s = isolated();
    s.no_replay = true;
    s.instantiate_into(&t, above, at, copies)
}

/// A standalone solver that leaves cells from earlier tasks untouched so an
/// ephemeral epoch arena never leaks references into a longer-lived cell.
fn isolated() -> Solving {
    Solving { keeps: Keeps::Before(current_task()), ..Solving::default() }
}

/// Whether `t` holds an open cell no definition owns, which a use copies
/// ([`instantiate`]).
pub(crate) fn holds_unowned(t: &Type) -> bool {
    let mut cells = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells.iter().any(|v: &TVar| v.level().is_generic())
}

/// The open cells of `t` a definition owns and does not hold rigid: what
/// its check left undecided.
pub fn undecided_owned(t: &Type) -> SmallVec<[TVar; 4]> {
    let mut cells = SmallVec::new();
    cells_of(t, false, &mut cells);
    cells.retain(|v: &mut TVar| !v.level().is_generic() && v.level().depth() > 0);
    cells
}

/// [`instance`] of a definition no check made generic: each open cell a
/// definition owns is the instance's copy, and one the top level holds is
/// the program's one type.
pub fn instance_of_owned(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
) -> Result<AHashMap<usize, TVar>> {
    instance_above(env, def, at, leaves, Level::TOP.depth())
}

/// Replace `DefaultType::Of(_)` with `DefaultType::Param` on top-level labels
/// of `def` whose defaults `fn_below` skips under `signature == true`.
fn strip_unused_defaults(def: &Type, at: &Type, leaves: &[ArcStr]) -> Option<Type> {
    let Type::Fn(f) = &shallow(def) else { return None };
    let Type::Fn(g) = &shallow(at) else { return None };
    let skip = |a: &FnArgType| {
        let FnArgKind::Labeled { name, default: Some(DefaultType::Of(_)) } = &a.kind
        else {
            return false;
        };
        g.args
            .iter()
            .find(|ga| ga.label() == Some(name))
            .is_some_and(|ga| !ga.kind.has_default() || !leaves.contains(name))
    };
    if !f.args.iter().any(skip) {
        return None;
    }
    let mut f = (**f).clone();
    let args: SmallVec<[FnArgType; 4]> = f
        .args
        .iter()
        .map(|a| match skip(a) {
            false => a.clone(),
            true => FnArgType {
                kind: FnArgKind::Labeled {
                    name: a.label().unwrap().clone(),
                    default: Some(DefaultType::Param),
                },
                typ: a.typ.clone(),
            },
        })
        .collect();
    f.args = GcSlice::from_iter(args);
    Some(Type::Fn(Gc::new(f)))
}

/// [`instance`], copying the cells deeper than `above`.
fn instance_above(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
    above: u32,
) -> Result<AHashMap<usize, TVar>> {
    let mut solving = Solving {
        deriving: true,
        leaves: leaves.iter().cloned().collect(),
        signature: true,
        ..isolated()
    };
    let mut copies = AHashMap::default();
    let stripped = strip_unused_defaults(def, at, leaves);
    let def = stripped.as_ref().unwrap_or(def);
    let one = solving.instantiate_into(def, above, Level::TOP, &mut copies);
    let derived = solving.constrain(env, &one, at).and_then(|()| solving.finish(env));
    solving.release();
    derived.map(|()| copies)
}

/// Hold each open cell `t` passes to a typedef's bounded parameter to the
/// bound, as an expansion of the name does: a signature that applies a
/// typedef writes the parameter's bound for the variable it applies it to.
pub fn bounded_by_names(env: &Env, t: &Type) -> Result<()> {
    ensure_sufficient(|| {
        if let Type::Ref(tr) = t
            && let Some(def) = tr.resolve_peek(env)
        {
            tr.hold_bounds_of(env, &def, true)?;
        }
        match t.try_for_each_child(&mut |c| match bounded_by_names(env, c) {
            Ok(()) => ControlFlow::Continue(()),
            Err(e) => ControlFlow::Break(e),
        }) {
            ControlFlow::Break(e) => Err(e),
            ControlFlow::Continue(()) => Ok(()),
        }
    })
}

/// Whether what a binding holds, whose type its check left as `made`, is
/// the `declared` type for whatever each of the declaration's variables
/// stands for: one instance of `made` fits the declaration with its
/// variables held as constants. `outer` is the level the declaration is
/// read at. Asked of the solver the check is running, where there is one,
/// since a cell of `made` the check has not decided takes the bound.
/// `shared` where the declaration is a trait method's, which each of its
/// implementations fits ([`Solving::shared`]).
pub fn fits(
    env: &Env,
    made: &Type,
    declared: &Type,
    outer: Level,
    shared: bool,
) -> Result<()> {
    let _asked = Site::nowhere();
    let fits = |s: &mut Solving, is_isolated: bool| -> Result<()> {
        let mark = s.mark();
        let (asked_m, judged_m, compared_m, compared_kinds_m) =
            (s.asked.len(), s.judged.len(), s.compared.len(), s.compared_kinds.len());
        s.quantify(made, outer.depth());
        let level = Level::Def { depth: outer.depth() + 1, owner: LambdaId::new() };
        let _at = AtLevel::enter(level);
        let held = declared.reset_tvars();
        // a variable passed to a typedef's bounded parameter is within
        // the bound, as wherever the name is written: here, and in each
        // instance a client takes of the declaration
        bounded_by_names(env, &held)?;
        bounded_by_names(env, declared)?;
        // the declaration's variables, those only its bounds name among
        // them
        let mut constants = Cells::new();
        let mut named: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(&held, true, &mut named);
        for v in named.iter() {
            constants.insert(v);
        }
        let mut next = 0;
        while let Some(v) = constants.met.get(next).cloned() {
            for bound in v.cell_above().iter() {
                named.clear();
                cells_of(bound, true, &mut named);
                for u in named.iter() {
                    constants.insert(u);
                }
            }
            next += 1
        }
        constants.iter().for_each(|v| v.claim(level));
        let _held: SmallVec<[_; 4]> = constants.iter().map(|v| v.open_rigid()).collect();
        let one = s.instantiate(made, Level::GENERIC.depth() - 1, level);
        let sealed = std::mem::replace(&mut s.sealed, true);
        let outside = std::mem::replace(&mut s.shared, shared);
        let prev_method = std::mem::replace(&mut s.method, shared);
        // XCR gemini for gemini: [bug/critical] `bounds::fits` restores
        // `s.sealed`/`s.shared` and clobbers `s.method` to `false` before calling
        // `s.generalize(env, Type::BOTTOM, outer.depth(), mark)`, and never checks
        // `s.asked`, `s.judged`, `s.compared`, `s.compared_kinds`, or `s.outlived`
        // while `_held` still holds `constants` rigid. Once `fits` returns, `_held`
        // drops so `constants` become open cells that `Solving::finish`
        // (`hold`/`judge`) vacuously accepts, and in the `isolated()` path `judge`
        // never runs at all. This allows a trait method or `.gxi` `val` to omit
        // `Concrete`/`Ordered`/`Discernible`/`Data`/`JsonData`/`TomlData` or compare
        // against outer open cells, causing `str::parse("42")` under `Result<'a, ...>`
        // to elaborate as `I64(42)` into a `String` slot and abort with a misaligned
        // pointer dereference at `0x2a` in `ArcStr`. Keep `sealed`/`shared`/`method`
        // active across `s.generalize` (passing `&held` rather than `Type::BOTTOM`, and
        // saving/restoring `s.method`), and validate `asked`, `judged`, `compared`,
        // `compared_kinds`, and `outlived` against `constants` before `_held` drops.
        // probe: design/review-2026-12-12/repro/t-bounds-b-fits-rigid-unchecked.gx
        // (t-bounds-b-01)
        // 2026-12-13 gemini: Kept sealed/shared/method active across s.generalize in
        // bounds::fits (passing &held and restoring s.method) and checked
        // asked/judged/compared/compared_kinds/outlived while constants remain rigid;
        // pinned in
        // lang::cr_types::bounds_fits_enforces_predicates_while_declared_vars_rigid_refused.
        let res = (|| -> Result<()> {
            s.constrain(env, &one, &held)?;
            // the instance is decided here, where the declaration's
            // variables are still constants and sealed/shared remain active
            s.generalize(env, &held, outer.depth(), mark)?;
            let mentions = |t: &Type| -> bool {
                let mut cs = SmallVec::new();
                cells_of(t, true, &mut cs);
                cs.iter().any(|u| constants.has(u))
            };
            let check_predicates = |s: &mut Solving,
                                    name: &ArcStr,
                                    preds: &[Type],
                                    dt: &Type|
             -> Result<()> {
                if dt.has_rigid() {
                    for p in preds.iter().filter(|c| is_predicate(env, c)) {
                        if !dt.has_free() {
                            s.constrain(env, dt, p)?;
                        } else {
                            s.hold_declared_in(env, dt, p, Some(&constants))?;
                        }
                    }
                    Ok(())
                } else {
                    s.hold(env, name, preds, dt)
                }
            };
            let tail = s.judged.split_off(judged_m);
            for v in tail {
                let Some(t) = v.binding() else {
                    if !is_isolated {
                        s.judged.push(v);
                    }
                    continue;
                };
                let dt = deep(&t);
                let hit = mentions(&dt);
                if hit || (is_isolated && !dt.has_free()) {
                    let made_v = known(&v, |k| k.made);
                    if !s.deriving
                        && !s.unifying
                        && matches!(&shallow(&dt), Type::Bottom)
                        && (made_v || s.type_asked(&v))
                        && reads_type(&v)
                    {
                        let role = s.call_role_of(&v);
                        refuse_bottom_type_directed_with_role(&v, made_v, role.as_ref())
                            .map_err(|e| s.placed_at(&v, e))?;
                    }
                    let above = v.cell_above();
                    check_predicates(s, &v.name, &above, &dt)
                        .map_err(|e| s.placed_at(&v, e))?;
                } else if !is_isolated {
                    s.judged.push(v);
                }
            }
            let tail = s.asked.split_off(asked_m);
            for asked in tail {
                let Asked(t, predicates, name) = &*asked;
                let dt = deep(t);
                let hit = mentions(&dt);
                if hit || (is_isolated && !dt.has_free()) {
                    check_predicates(s, name, predicates, &dt)?;
                } else if !is_isolated {
                    s.asked.push(asked);
                }
            }
            let number = Type::Primitive(Typ::number());
            let tail = s.compared.split_off(compared_m);
            for c in tail {
                let (da, db) = (deep(&c.a), deep(&c.b));
                let hit = mentions(&da) || mentions(&db);
                if hit || (is_isolated && !da.has_free() && !db.has_free()) {
                    let numbers = c.ordered
                        && s.probe(env, &da, &number)
                        && s.probe(env, &db, &number);
                    if !numbers && !s.probe(env, &da, &db) && !s.probe(env, &db, &da) {
                        return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
                    }
                } else if !is_isolated {
                    s.compared.push(c);
                }
            }
            let tail = s.compared_kinds.split_off(compared_kinds_m);
            for c in tail {
                let (da, db) = (deep(&c.a), deep(&c.b));
                let hit = mentions(&da) || mentions(&db);
                if hit || is_isolated {
                    if kinds_apart(env, &da, &db)? {
                        return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
                    }
                } else {
                    s.compared_kinds.push(c);
                }
            }
            if let Some(var) = s.sunk.take() {
                let receiver = known(&var, |k| k.sinks.first().cloned())
                    .unwrap_or_else(|| var.clone());
                return Err(anyhow::Error::new(SealedSink { var, receiver }));
            }
            Ok(())
        })();
        (s.sealed, s.shared, s.method) = (sealed, outside, prev_method);
        if is_isolated {
            s.release();
        }
        res
    };
    match with(|s| fits(s, false)) {
        Some(r) => r,
        None => fits(&mut isolated(), true),
    }
}

/// A type of a generic definition's check as one instance of the
/// definition has it: each of the definition's cells is the instance's
/// (`known`, by the cell's address), and a scheme the type holds beside
/// (a generic definition inside the first) is copied as a scheme, over the
/// instance's cells, the copies added to `known`.
pub fn specialize(t: &Type, known: &mut AHashMap<usize, TVar>) -> Type {
    let mut solving = Solving { scheming: true, ..Solving::default() };
    solving.copy(t, Level::GENERIC.depth() - 1, Level::GENERIC, known)
}

/// Give each open cell of `own`, a type an instance compiled, the part of
/// `row` at its place, where `row` is that type as the definition's check
/// left it and the instance reads it ([`specialize`]), and each name
/// written in `own` what the definition's check resolved it to. False
/// where an open cell of `own` finds no part.
pub fn take(own: &Type, row: &Type) -> bool {
    own.take_row_with(row, false)
}

/// A method of a trait whose `self` is a constructor, as the
/// implementation for `target` (a type with a hole) types it: each
/// `self<X>` of the declared `sig` is `target` with `X` in its hole.
pub fn method_typing(sig: &Type, target: &Type) -> Type {
    fn at(t: &Type, target: &Type) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::App(head, arg) if matches!(&**head, Type::TVar(v) if &*v.name == "self") =>
            {
                let arg = at(arg, target).unwrap_or_else(|| (**arg).clone());
                target.fill_hole(&arg)
            }
            t => t.cow_children(&mut |c| at(c, target)),
        })
    }
    at(sig, target).unwrap_or_else(|| sig.clone())
}

/// Join multiple settled flow types, collapsing structurally identical members.
fn join_flows(env: &Env, many: &[Type]) -> Result<Type> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    for t in many.iter().map(shallow) {
        if !members.iter().any(|m| one_node(m, &t) || union_identical(m, &t)) {
            members.push(t)
        }
    }
    match &mut members[..] {
        [one] => Ok(std::mem::take(one)),
        members => join(env, members),
    }
}

fn flatten_members(env: &Env, t: &Type) -> Result<SmallVec<[Type; 4]>> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    // a union of primitives is one member: each of them is judged
    Ok(members
        .into_iter()
        .flat_map(|m| match &m {
            Type::Primitive(p) if p.len() > 1 => {
                p.iter().map(|bit| Type::Primitive(bit.into())).collect()
            }
            _ => SmallVec::<[Type; 4]>::from_iter([m]),
        })
        .collect())
}

/// What is demanded of a type-directed cell nothing flows into, `t`, narrowed
/// by `NoError`: a value of `Result<'a, 'e>` demanded as `[i64, Error<'e>]` is
/// an `i64` there, since `'a` holds no error, and one demanded as `Error<'e>`
/// alone is ⊥ where `bounds` admits ⊥.
fn within_no_error(env: &Env, t: Type, bounds: &[Type]) -> Result<Type> {
    if matches!(t, Type::Bottom) || !bounds.contains(&Type::Bound(Bound::NoError)) {
        return Ok(t);
    }
    let members = flatten_members(env, &t)?;
    if members.is_empty() {
        return Ok(t);
    }
    let mut kept: SmallVec<[Type; 4]> = SmallVec::new();
    for m in members.iter() {
        // XCR gemini for gemini: [bug/high] `within_no_error` tests `m.has_unbound()`
        // before checking whether `m` is an `Error<...>` type, so any `Error` member
        // whose payload mentions an unbound or rigid type variable (such as
        // `Result<i64, ['e, `ParseError(string)]>`) is kept instead of stripped,
        // contradicting its own specification. As a result, ordinary valid polymorphic
        // functions combining a type-directed read (`str::parse`, `json::read`,
        // `toml::read`) with a generic error parameter `'e` fix the read's target cell
        // to `[i64, Error<['e, `ParseError(string)]>]` and are refused. Check whether
        // `stands_for(env, m)` is `Type::Error(_)` (or a `Primitive` holding only
        // `Typ::Error`) and drop it before applying the `m.has_unbound()` fallback.
        // probe:
        // design/review-2026-12-12/repro/t-bounds-b-within-no-error-unbound-err.gx
        // (t-bounds-b-07)
        // 2026-12-13 gemini: Dropped Error<...> and Primitive(Error) via stands_for
        // before the m.has_unbound() fallback in within_no_error; pinned in
        // lang::cr_types::bounds_within_no_error_strips_unbound_error_payload.
        let s = stands_for(env, m)?;
        if matches!(s, Type::Error(_))
            || matches!(s, Type::Primitive(p) if p.contains(Typ::Error))
        {
            continue;
        }
        if m.has_unbound() || Type::Bound(Bound::NoError).contains(env, m)? {
            kept.push(m.clone())
        }
    }
    let bottom_admitted =
        bounds.iter().filter(|b| matches!(b, Type::Bound(_))).all(|b| {
            matches!(
                b,
                Type::Bound(
                    Bound::NoError
                        | Bound::Singleton
                        | Bound::OneNumber
                        | Bound::Ordered
                        | Bound::Discernible
                )
            )
        });
    Ok(match kept.len() {
        0 if bottom_admitted => Type::Bottom,
        0 => t,
        n if n == members.len() => t,
        _ => union_of(kept),
    })
}

/// The union `t` with each member that names a union replaced by that
/// union's members: a type is taken by one member of a union, whatever
/// names the union was written with.
fn flat(env: &Env, t: Type) -> Result<Type> {
    fn names_union(env: &Env, m: &Type) -> Result<Option<Type>> {
        let mut cur = shallow(m);
        let mut seen = TypeSeen::new();
        loop {
            match &cur {
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => cur = shallow(&filled),
                    None => return Ok(None),
                },
                named @ Type::Ref(r)
                    if r.params.is_empty() && !named.is_trait_ref(env) =>
                {
                    if !seen.insert(named.clone()) {
                        return Ok(None);
                    }
                    let body = shallow(&named.lookup_ref(env)?);
                    match &body {
                        Type::Set(_) | Type::Primitive(_) | Type::TVar(_) => {
                            return Ok(Some(body));
                        }
                        Type::Ref(_) | Type::App(..) => cur = body,
                        _ => return Ok(None),
                    }
                }
                _ => return Ok(None),
            }
        }
    }
    fn members(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 4]>,
        seen: &mut TypeSeen,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => ms.iter().try_for_each(|m| members(env, m, out, seen)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => members(env, &filled, out, seen),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(_) if seen.contains(named) => Ok(()),
                m => match names_union(env, m)? {
                    Some(body) => {
                        seen.insert(m.clone());
                        members(env, &body, out, seen)
                    }
                    None => Ok(out.push(m.clone())),
                },
            }
        })
    }
    let Type::Set(ms) = &t else { return Ok(t) };
    let mut named = false;
    for m in ms.iter() {
        named |= names_union(env, m)?.is_some()
    }
    if !named {
        return Ok(t);
    }
    let mut out: SmallVec<[Type; 4]> = SmallVec::new();
    let mut seen = TypeSeen::new();
    members(env, &t, &mut out, &mut seen)?;
    Ok(union_of(out))
}

/// Whether `?` (`raises`) or `$` (`!raises`) can tell here what it takes
/// off `t`: `t` holds an error, which is what goes (with no open member
/// that could still hold an error when raising), or nothing in it is
/// undecided.
pub fn strippable(env: &Env, t: &Type, raises: bool) -> Result<bool> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    // what a member holds inside is nothing to the strip: only a member
    // nothing has decided could still be an error or null. A definition's
    // own variable is decided for it, whatever an instance gives it
    let open = |m: &Type| matches!(m, Type::TVar(v) if !v.is_rigid() && v.level() != Level::Generic);
    let ready = match &members[..] {
        [Type::TVar(_)] => false,
        [_] => true,
        ms if !ms.iter().any(open) => true,
        ms if holds_errors(ms) => {
            if !raises {
                return Ok(true);
            }
            let mut safe = true;
            for m in ms.iter().filter(|m| open(m)) {
                if let Type::TVar(v) = m
                    && v.may_hold_error(env)?
                {
                    safe = false;
                    break;
                }
            }
            safe
        }
        _ => false,
    };
    if ready && raises && holds_errors(&members) {
        let payloads = collect_error_payloads(&members);
        if !payloads.is_empty() {
            let combined = deep(&union_of(payloads.iter().cloned()));
            if (payloads.len() > 1 || matches!(&combined, Type::Set(_)))
                && matches!(chain_status(env, &combined)?, ChainStatus::Undecided)
                && !open_cells(&combined).iter().any(quantified)
            {
                return Ok(false);
            }
        }
    }
    Ok(ready)
}

/// Whether `?` and `$` take the errors off `t`, a type they can tell
/// that of ([`strippable`]): it holds one. They take the null otherwise.
pub fn strips_errors(env: &Env, t: &Type) -> Result<bool> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    Ok(holds_errors(&members))
}

fn holds_errors(members: &[Type]) -> bool {
    members.iter().any(|m| {
        matches!(m, Type::Error(_) | Type::Any)
            || matches!(m, Type::Primitive(p) if p.contains(Typ::Error))
    })
}

fn collect_error_payloads(members: &[Type]) -> SmallVec<[Type; 2]> {
    members
        .iter()
        .filter_map(|m| match m {
            Type::Error(p) => Some((**p).clone()),
            Type::Primitive(p) if p.contains(Typ::Error) => Some(Type::Any),
            _ => None,
        })
        .collect()
}

fn strip_members(members: SmallVec<[Type; 4]>) -> (Type, SmallVec<[Type; 2]>) {
    let errors = holds_errors(&members);
    let gone = if errors { Typ::Error } else { Typ::Null };
    // XCR gemini for gemini: [bug/critical] `strip_members` strips `Typ::Error` from
    // `Type::Primitive(p)` members (matching `holds_errors`), but its payload collector
    // matches only `Type::Error(p)` and drops `Type::Primitive(p)` carrying
    // `Typ::Error`. Raising `[T, error]?`, `error?`, or `Primitive?` therefore adds no
    // lower bound to the enclosing `catch` binder's payload variable, so the checker
    // accepts passing `e.0.error` to an `i64` consumer while runtime delivers an
    // arbitrary value such as `String("boom")` and panics `FusedKernel` on a
    // `Scalar(I64)` slot mismatch. Emit `Some(Type::Any)` for `Type::Primitive(p) if
    // p.contains(Typ::Error)` in `strip_members`, matching
    // `node::error::raised_payload` and `Error<Any>`. probe:
    // design/review-2026-12-12/repro/c-error-op-prim-error-qop.gx (c-error-op-02)
    // 2026-12-13 gemini: Emitted Some(Type::Any) payload for Type::Primitive(p)
    // containing Typ::Error in strip_members; pinned in
    // lang::cr_types::bounds_strip_members_primitive_error_yields_any_payload_refused.
    let payloads = collect_error_payloads(&members);
    let left = union_of(members.into_iter().filter_map(|m| match m {
        Type::Error(_) if errors => None,
        Type::Primitive(p) => {
            Some(Type::Primitive(p & !gone)).filter(|_| !(p & !gone).is_empty())
        }
        m => Some(m),
    }));
    (left, payloads)
}

/// What a value of the abstract type `id` at `params` holds, where the
/// type is made in Graphix.
fn rep(env: &Env, id: &AbstractId, params: &[Type]) -> Option<Type> {
    let made = env.abstract_reps.get(id)?;
    let at: AHashMap<ArcStr, Type> = made
        .params
        .iter()
        .zip(params.iter())
        .map(|((formal, _), p)| (formal.name.clone(), p.clone()))
        .collect();
    Some(made.rep.replace_tvars(&at))
}

/// `t` with every bound cell replaced by what it is bound to.
fn deep(t: &Type) -> Type {
    map_cells(t, &mut |_| None)
}

/// `t` with each open cell `f` answers for replaced, bound cells looked
/// through.
/// The run-time test of a test written in a select: a variable it writes
/// stands for whatever is there, as [`Solving::tested`] routes it.
pub fn written_test(t: &Type) -> Type {
    map_cells(t, &mut |_| Some(Type::Any))
}

fn map_cells(t: &Type, f: &mut impl FnMut(&TVar) -> Option<Type>) -> Type {
    map_cells_in(t, f, &mut LPooled::take())
}

/// [`map_cells`] with the parts mapped so far, by address, which calls
/// with one `f` share.
fn map_cells_in(
    t: &Type,
    f: &mut impl FnMut(&TVar) -> Option<Type>,
    mapped: &mut AHashMap<usize, Option<Type>>,
) -> Type {
    // a part many places share is mapped once, and one nothing changes
    // in stays shared: `f` gives a cell the same answer wherever it is
    fn go(
        t: &Type,
        f: &mut impl FnMut(&TVar) -> Option<Type>,
        mapped: &mut AHashMap<usize, Option<Type>>,
    ) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => {
                    let addr = tv.cell_addr();
                    if let Some(r) = mapped.get(&addr) {
                        return r.clone();
                    }
                    let r = Some(go(&b, f, mapped).unwrap_or(b));
                    mapped.insert(addr, r.clone());
                    r
                }
                None => f(tv),
            },
            t => {
                let addr = node_addr(t);
                if let Some(r) = addr.and_then(|a| mapped.get(&a)) {
                    return r.clone();
                }
                let r = t.cow_children(&mut |c| go(c, f, mapped));
                if let Some(a) = addr {
                    mapped.insert(a, r.clone());
                }
                r
            }
        })
    }
    go(t, f, mapped).unwrap_or_else(|| t.clone())
}

/// The unbound cells of `t`, each once, bound cells looked through;
/// declared variables inside their definition too where `rigid`.
fn cells_of(t: &Type, rigid: bool, out: &mut SmallVec<[TVar; 4]>) {
    OpenWalk { rigid, seen: LPooled::take(), path: SmallVec::new(), met_again: None }
        .go(t, out)
}

/// A walk for [`cells_of`]. What a bound cell's binding reaches is found
/// once and kept on the cell ([`TVar::open_below`]).
struct OpenWalk {
    rigid: bool,
    seen: LPooled<AHashSet<usize>>,
    /// The bound cells whose reach is being found, outermost first.
    path: SmallVec<[usize; 8]>,
    /// The outermost of `path` met again inside its own binding: what was
    /// found below it is not all it reaches.
    met_again: Option<usize>,
}

impl OpenWalk {
    fn go(&mut self, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
        ensure_sufficient(|| match t {
            // a ground cell reaches no open cell
            Type::TVar(tv) if tv.ground_now() => (),
            Type::TVar(tv) => match tv.peek(|c| (c.binding.is_some(), c.rigid_gates > 0))
            {
                (true, _) => {
                    if self.seen.insert(tv.cell_addr()) {
                        for v in self.below(tv) {
                            let declared = v.peek(|c| c.rigid_gates > 0);
                            if (self.rigid || !declared)
                                && self.seen.insert(v.cell_addr())
                            {
                                out.push(v)
                            }
                        }
                    }
                }
                (false, declared)
                    if (self.rigid || !declared) && self.seen.insert(tv.cell_addr()) =>
                {
                    out.push(tv.clone())
                }
                (false, _) => (),
            },
            t if node_addr(t).is_some_and(|n| !self.seen.insert(n)) => (),
            t => {
                let _ = t.try_for_each_child::<()>(&mut |c| {
                    self.go(c, out);
                    ControlFlow::Continue(())
                });
            }
        })
    }

    /// Every open cell the bound cell `v` reaches, declared ones too.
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
            rigid: true,
            seen: LPooled::take(),
            path: std::mem::take(&mut self.path),
            met_again: None,
        };
        inner.path.push(at);
        inner.seen.insert(at);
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

/// The payload of core's `ErrChain<payload>`.
fn chain_payload(env: &Env, t: &Type) -> Option<Type> {
    let Type::Ref(tr) = t else { return None };
    let [payload] = &tr.params[..] else { return None };
    let r = tr.resolve_peek(env)?;
    env.is_core_errchain(&r).then(|| payload.clone())
}

/// The payload cell of the chain an earlier raise gave the handler's open
/// cell `handler`: every raise to one handler extends one chain, whose
/// payload is the union of theirs.
pub fn raised_payload(env: &Env, handler: &Type) -> Option<Type> {
    let Type::TVar(h) = handler else { return None };
    if h.is_bound() {
        return None;
    }
    h.cell_lower().iter().find_map(|l| match &shallow(l) {
        Type::Error(chain) => {
            chain_payload(env, &shallow(chain)).filter(|p| open(&shallow(p)).is_some())
        }
        _ => None,
    })
}

/// Whether every ground instantiation of a type is an error chain, none
/// is, or an open cell / declared variable / chain-shaped struct leaves
/// it to an instance to decide.
enum ChainStatus {
    Always,
    NeverConcrete,
    NeverVar(TVar),
    Undecided,
    AmbiguousVar(TVar),
    AmbiguousStruct,
}

fn chain_var_ambiguous(v: &TVar) -> anyhow::Error {
    let name = v.declared_name().unwrap_or_else(|| v.name.clone());
    let name = ShortName(&name);
    anyhow!(
        "the error of a chain raised over '{name} is not known here: where \
         a call makes '{name} a chain, the raise extends that chain and its \
         error is the chain's own; give '{name} a bound no chain meets, or \
         a type"
    )
}

fn chain_struct_ambiguous() -> anyhow::Error {
    anyhow!(
        "whether this raises an error chain is not known here: a struct of a \
         chain's fields whose cause, ori or pos is a variable is a chain at some \
         calls and not at others; give those fields types"
    )
}

fn is_chain_field_names(fields: &[(ArcStr, Type, WrittenAt)]) -> bool {
    const NAMES: [&str; 4] = ["cause", "error", "ori", "pos"];
    fields.len() == NAMES.len()
        && fields.iter().zip(NAMES).all(|((n, _, _), m)| n.as_str() == m)
}

/// Classify whether `payload` is definitely a chain, definitely not a
/// chain, waiting on an open cell, or left ambiguous by a declared
/// variable or chain-shaped struct over variables.
fn chain_status(env: &Env, payload: &Type) -> Result<ChainStatus> {
    fn go(env: &Env, t: &Type, seen: &mut TypeSeen) -> Result<ChainStatus> {
        ensure_sufficient(|| {
            let t = shallow(t);
            match &t {
                Type::TVar(v) => {
                    if !may_be_chain(env, v)? {
                        Ok(ChainStatus::NeverVar(v.clone()))
                    } else if v.is_rigid() {
                        Ok(ChainStatus::AmbiguousVar(v.clone()))
                    } else {
                        Ok(ChainStatus::Undecided)
                    }
                }
                Type::Ref(tr) => match tr.resolve_peek(env) {
                    Some(r) if env.is_core_errchain(&r) => match &tr.params[..] {
                        [inner] => match go(env, inner, seen)? {
                            ChainStatus::Always
                            | ChainStatus::NeverConcrete
                            | ChainStatus::NeverVar(_) => Ok(ChainStatus::Always),
                            other => Ok(other),
                        },
                        _ => Ok(ChainStatus::NeverConcrete),
                    },
                    _ => {
                        if !seen.insert(t.clone()) {
                            return Ok(ChainStatus::NeverConcrete);
                        }
                        match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => go(env, &body, seen),
                            None => Ok(ChainStatus::NeverConcrete),
                        }
                    }
                },
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, seen),
                    None => Ok(ChainStatus::NeverConcrete),
                },
                Type::Struct(fields) if is_chain_field_names(fields) => {
                    if !Type::err_chain(Type::Any).could_match(env, &t)? {
                        return Ok(ChainStatus::NeverConcrete);
                    }
                    let (cause, error, ori, pos) =
                        (&fields[0].1, &fields[1].1, &fields[2].1, &fields[3].1);
                    if cause.has_free() || ori.has_free() || pos.has_free() {
                        return Ok(ChainStatus::Undecided);
                    }
                    match go(env, error, seen)? {
                        ChainStatus::Undecided => return Ok(ChainStatus::Undecided),
                        ChainStatus::AmbiguousVar(_) | ChainStatus::AmbiguousStruct => {
                            return Ok(ChainStatus::AmbiguousStruct);
                        }
                        ChainStatus::Always
                        | ChainStatus::NeverConcrete
                        | ChainStatus::NeverVar(_) => (),
                    }
                    if Type::err_chain(error.clone()).decided_holds(env, &t)? {
                        Ok(ChainStatus::Always)
                    } else if cause.has_unbound()
                        || ori.has_unbound()
                        || pos.has_unbound()
                    {
                        Ok(ChainStatus::AmbiguousStruct)
                    } else {
                        Ok(ChainStatus::NeverConcrete)
                    }
                }
                Type::Set(ms) => {
                    let mut any_non_bottom = false;
                    let mut any_concrete_never = false;
                    let mut any_always = false;
                    let mut any_undecided = false;
                    let mut ambig_var: Option<TVar> = None;
                    let mut any_ambig_struct = false;
                    let mut never_vars: SmallVec<[TVar; 2]> = SmallVec::new();
                    for m in ms.iter() {
                        let m = shallow(m);
                        if matches!(m, Type::Bottom) {
                            continue;
                        }
                        any_non_bottom = true;
                        match go(env, &m, seen)? {
                            ChainStatus::Always => any_always = true,
                            ChainStatus::NeverConcrete => any_concrete_never = true,
                            ChainStatus::NeverVar(v) => never_vars.push(v),
                            ChainStatus::Undecided => any_undecided = true,
                            ChainStatus::AmbiguousVar(v) => {
                                ambig_var.get_or_insert(v);
                            }
                            ChainStatus::AmbiguousStruct => any_ambig_struct = true,
                        }
                    }
                    if !any_non_bottom || any_concrete_never {
                        Ok(ChainStatus::NeverConcrete)
                    } else if any_undecided {
                        Ok(ChainStatus::Undecided)
                    } else if let Some(v) = ambig_var {
                        Ok(ChainStatus::AmbiguousVar(v))
                    } else if any_ambig_struct {
                        Ok(ChainStatus::AmbiguousStruct)
                    } else if !never_vars.is_empty() {
                        if any_always {
                            if never_vars.iter().any(|v| !v.is_rigid()) {
                                Ok(ChainStatus::Undecided)
                            } else {
                                Ok(ChainStatus::AmbiguousVar(never_vars[0].clone()))
                            }
                        } else {
                            Ok(ChainStatus::NeverVar(never_vars[0].clone()))
                        }
                    } else {
                        Ok(ChainStatus::Always)
                    }
                }
                _ => Ok(ChainStatus::NeverConcrete),
            }
        })
    }
    let mut seen = TypeSeen::new();
    go(env, payload, &mut seen)
}

/// The open cells whose resolution decides [`chain_status`] for `payload`.
fn chain_undecided_cells(
    env: &Env,
    payload: &Type,
    seen: &mut TypeSeen,
    out: &mut SmallVec<[TVar; 4]>,
) {
    let push = |v: &TVar, out: &mut SmallVec<[TVar; 4]>| {
        if !v.is_bound() && !v.is_rigid() && !out.iter().any(|u| u.same_cell(v)) {
            out.push(v.clone())
        }
    };
    ensure_sufficient(|| {
        let t = shallow(payload);
        match &t {
            Type::TVar(v) => push(v, out),
            Type::Ref(tr) => match tr.resolve_peek(env) {
                Some(r) if env.is_core_errchain(&r) => {
                    if let [inner] = &tr.params[..] {
                        chain_undecided_cells(env, inner, seen, out)
                    }
                }
                _ => {
                    if seen.insert(t.clone())
                        && let Ok(Some(body)) =
                            t.lookup_ref_by(env, false, TypeRef::resolve_peek)
                    {
                        chain_undecided_cells(env, &body, seen, out)
                    }
                }
            },
            Type::App(c, x) => {
                if let Some(filled) = Type::app_filled(c, x) {
                    chain_undecided_cells(env, &filled, seen, out)
                }
            }
            Type::Struct(fields) if is_chain_field_names(fields) => {
                if Type::err_chain(Type::Any).could_match(env, &t).unwrap_or(false) {
                    for f in [&fields[0].1, &fields[2].1, &fields[3].1] {
                        for v in open_cells(f) {
                            push(&v, out)
                        }
                    }
                    chain_undecided_cells(env, &fields[1].1, seen, out)
                }
            }
            Type::Set(ms) => {
                for m in ms.iter() {
                    if !matches!(&shallow(m), Type::Bottom) {
                        chain_undecided_cells(env, m, seen, out)
                    }
                }
            }
            _ => (),
        }
    })
}

/// The open cells of every `ErrChain` payload reached inside `t`.
fn chain_wait_cells(
    env: &Env,
    t: &Type,
    seen: &mut TypeSeen,
    out: &mut SmallVec<[TVar; 4]>,
) {
    ensure_sufficient(|| {
        let t = shallow(t);
        if let Some(p) = chain_payload(env, &t) {
            let mut inner_seen = TypeSeen::new();
            chain_undecided_cells(env, &p, &mut inner_seen, out);
            return;
        }
        match &t {
            Type::Ref(_) => {
                if seen.insert(t.clone())
                    && let Ok(Some(body)) =
                        t.lookup_ref_by(env, false, TypeRef::resolve_peek)
                {
                    chain_wait_cells(env, &body, seen, out)
                }
            }
            Type::Fn(_) | Type::TVar(_) => (),
            other => {
                let _ = other.try_for_each_child::<()>(&mut |c| {
                    chain_wait_cells(env, c, seen, out);
                    ControlFlow::Continue(())
                });
            }
        }
    })
}

/// What a chain over `payload` holds as its error: the payload's own
/// error where it is a chain, which a raise extends, else the payload.
fn chain_error(env: &Env, payload: Type) -> Result<Type> {
    Ok(payload.chain_error_type(env)?.unwrap_or(payload))
}

/// Whether the variable `v` may stand for a chain: each of its bounds
/// admits one.
fn may_be_chain(env: &Env, v: &TVar) -> Result<bool> {
    let any_chain = Type::err_chain(Type::Any);
    for c in v.cell_above().iter() {
        if matches!(c, Type::Bound(Bound::Function)) {
            return Ok(false);
        }
        if matches!(c, Type::Bound(_)) || c.is_trait_ref(env) {
            continue;
        }
        // XCR gemini for gemini: [bug/critical] For concrete upper bounds
        // (`!c.has_unbound()`), `may_be_chain` tests `c.decided_holds(env,
        // &Type::err_chain(Type::Bottom))` — asking whether `c` is a supertype of
        // all `ErrChain<Bottom>` rather than whether `c` intersects
        // `ErrChain<Any>`. Any structural subtype of `ErrChain<T>` with narrowed
        // fields (such as `{ cause: null, error: string, ori: Ori, pos: Pos }`)
        // fails `decided_holds` and is misclassified as `ChainStatus::NeverVar`, so
        // `?` types `e.0.error` as `'a` while `Type::chain_error_type` /
        // `SiteValues::wrap_error` extends the chain at runtime and delivers the
        // inner error value, crashing `FusedKernel` on a `String` in a `Struct`
        // slot (or hitting an exhaustive-select coverage hole and Interp/JIT
        // divergence). Drop the `decided_holds` branch and test
        // `any_chain.could_match(env, c)?` for concrete upper bounds as well.
        // probe: design/review-2026-12-12/repro/t-bounds-b-may-be-chain.gx
        // (t-bounds-b-04)
        // 2026-12-13 gemini: Replaced decided_holds in may_be_chain with
        // any_chain.could_match(env, c)? for concrete upper bounds; pinned in
        // lang::cr_types::bounds_may_be_chain_detects_narrowed_chain_subtype_refused.
        if !any_chain.could_match(env, c)? {
            return Ok(false);
        }
    }
    Ok(true)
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
    v.cell_above().iter().any(|c| matches!(c, Type::Bound(Bound::Concrete)))
}

fn quantified(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.quantified))
}

/// Whether `v` is an instance's copy of a scheme's variable
/// ([`Known::copied`]).
fn copied(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.copied))
}

fn copied_formal(v: &TVar) -> bool {
    v.peek(|c| c.solving.as_ref().is_some_and(|k| k.copied_formal))
}

/// Whether `v` is a cell of the definition closing over `depth` that its
/// check left neither decided nor the scheme's.
fn open_own(v: &TVar, depth: u32) -> bool {
    v.peek(|c| {
        c.level.depth() > depth
            && c.binding.is_none()
            && c.rigid_gates == 0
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
    v.cell().read().solving.as_ref().is_some_and(|k| k.demanded)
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
            u.cell_lower().iter().for_each(|l| cells_of(l, false, &mut work));
            work.extend(feeders(&u).into_iter().filter(|w| w.is_open()))
        }
    }
    false
}

fn feeders(v: &TVar) -> SmallVec<[TVar; 1]> {
    v.peek(|c| c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default())
}

/// What the result's type of a function its calls are made through is
/// read to make (a parse, a typed read) is made by those calls.

/// The refusal of a comparison neither of whose operands holds the other.
fn incomparable(a: &Type, b: &Type, ordered: bool) -> anyhow::Error {
    match ordered {
        true => anyhow!(
            "cannot order {a} against {b}: neither type holds the other, so the answer \
             never depends on the values"
        ),
        false => anyhow!(
            "cannot compare {a} with {b}: neither type holds the other, so the two are \
             never equal"
        ),
    }
}

/// Whether `a` and `b` are constructors of different kinds, neither of
/// which holds the other whatever is under them (a reference and a
/// function, a number and an abstract type): a union, an open cell and a
/// primitive that holds a constructor's values are no kind.
fn kinds_apart(env: &Env, a: &Type, b: &Type) -> Result<bool> {
    let kind = |t: &Type| {
        let t = match t {
            Type::Ref(_) if !t.is_trait_ref(env) => t.lookup_ref(env)?,
            t => t.clone(),
        };
        Ok::<_, anyhow::Error>(match &t {
            Type::Primitive(p)
                if !p.is_empty()
                    && !p.intersects(
                        Typ::Array | Typ::Map | Typ::Error | Typ::Abstract,
                    ) =>
            {
                Some(0)
            }
            Type::Array(_) => Some(1),
            Type::List(_) => Some(2),
            Type::Map(_) => Some(3),
            Type::Tuple(_) => Some(4),
            Type::Struct(_) => Some(5),
            Type::Variant(..) => Some(6),
            Type::Fn(_) => Some(7),
            Type::ByRef(..) => Some(8),
            Type::Error(_) => Some(9),
            Type::Abstract { .. } => Some(10),
            _ => None,
        })
    };
    Ok(match (kind(a)?, kind(b)?) {
        (Some(0), Some(0)) => false,
        (Some(x), Some(y)) => x != y,
        _ => false,
    })
}

/// The open cells produced by a projection use (`Field`, `Index`, `Element`).
fn projection_outs(u: &Use) -> SmallVec<[TVar; 4]> {
    let mut outs = SmallVec::new();
    match u {
        Use::Field { out, .. } | Use::Index { out, .. } | Use::Element { out } => {
            cells_of(out, false, &mut outs);
        }
        _ => (),
    }
    outs.retain(|v: &mut TVar| !v.is_bound());
    outs
}

/// The deepest enclosing level (at most `depth`, and at least `w`'s depth)
/// reachable from `p` through the edges [`TVar::claim`] traverses, so claiming
/// `p` never lowers an enclosing scope's cell below its own level.
fn claim_level_for(p: &TVar, w: &TVar, depth: u32) -> Level {
    fn push_tvars(
        t: &Type,
        seen_nodes: &mut AHashSet<usize>,
        out: &mut SmallVec<[TVar; 8]>,
    ) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !tv.level().is_generic() {
                    out.push(tv.clone());
                }
            }
            t if node_addr(t).is_some_and(|n| !seen_nodes.insert(n)) => (),
            t => t.for_each_child(&mut |c| push_tvars(c, seen_nodes, out)),
        })
    }
    let mut target = w.level();
    if target.depth() >= depth {
        return target;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([p.clone()]);
    while let Some(v) = work.pop() {
        if !seen.insert(v.cell_addr()) {
            continue;
        }
        let (rigid, level, binding, above, lower, feeders) = v.peek(|c| {
            let feeders =
                c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default();
            (
                c.rigid_gates > 0,
                c.level,
                c.binding.clone(),
                SmallVec::<[Type; 1]>::from(c.above.all()),
                c.lower.clone(),
                feeders,
            )
        });
        if rigid || level.is_generic() || level.depth() <= target.depth() {
            continue;
        }
        if level.depth() <= depth {
            target = level;
            if target.depth() >= depth {
                break;
            }
            continue;
        }
        for t in binding.iter().chain(above.iter()).chain(lower.iter()) {
            push_tvars(t, &mut seen_nodes, &mut work);
        }
        for u in feeders {
            if !u.level().is_generic() {
                work.push(u);
            }
        }
    }
    target
}

/// Whether `t` reaches a bound cell outside the scheme being copied (at or
/// above `above`, not copied into `copies`): its binding may hold arrivals
/// added after the definition check that the copy's uses have not seen.
fn has_bound_outer_cell(t: &Type, above: u32, copies: &AHashMap<usize, TVar>) -> bool {
    fn go(
        t: &Type,
        above: u32,
        copies: &AHashMap<usize, TVar>,
        seen: &mut AHashSet<usize>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match t {
            Type::TVar(u) => {
                let addr = u.cell_addr();
                if !seen.insert(addr) {
                    return ControlFlow::Continue(());
                }
                let Some(b) = u.binding() else {
                    return ControlFlow::Continue(());
                };
                let s = shallow(&b);
                if u.level().depth() <= above
                    && !u.level().is_generic()
                    && !copies.contains_key(&addr)
                    && open(&s).is_none()
                    && !matches!(s, Type::Bottom)
                {
                    return ControlFlow::Break(());
                }
                go(&b, above, copies, seen)
            }
            t => {
                if let Some(a) = node_addr(t)
                    && !seen.insert(a)
                {
                    return ControlFlow::Continue(());
                }
                t.try_for_each_child(&mut |c| go(c, above, copies, seen))
            }
        })
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    go(t, above, copies, &mut seen).is_break()
}

/// An open cell at `depth` or shallower that `v` is produced into by a use
/// of (directly, or through intermediate local cells for projections): a
/// field, an element or a payload read of a value still undecided.
fn produced_from_outside(v: &TVar, depth: u32) -> Option<TVar> {
    let sources = known(v, |k| k.from.clone());
    let mut work: SmallVec<[TVar; 4]> = SmallVec::new();
    let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
    for w in sources {
        if w.is_bound() {
            continue;
        }
        if w.level().depth() <= depth {
            if uses(&w).iter().any(|(u, _, _)| use_outs(u).iter().any(|p| p.same_cell(v)))
            {
                return Some(w);
            }
        } else if !w.level().is_generic()
            && uses(&w)
                .iter()
                .any(|(u, _, _)| projection_outs(u).iter().any(|p| p.same_cell(v)))
            && !seen.contains(&w.cell_addr())
        {
            seen.push(w.cell_addr());
            work.push(w);
        }
    }
    while let Some(cur) = work.pop() {
        let from = known(&cur, |k| k.from.clone());
        let lower = cur.cell_lower();
        for next in
            from.into_iter().chain(lower.into_iter().filter_map(|l| match &shallow(&l) {
                Type::TVar(u) => Some(u.clone()),
                _ => None,
            }))
        {
            if next.is_bound() || next.level().is_generic() || quantified(&next) {
                continue;
            }
            if next.level().depth() <= depth {
                return Some(next);
            }
            if !seen.contains(&next.cell_addr()) {
                seen.push(next.cell_addr());
                work.push(next);
            }
        }
    }
    None
}

/// Whether an operation makes values at the type of `v`, or of a cell that
/// flows into it: a builtin's read, or the argument it hands a function.
fn made_at(v: &TVar) -> bool {
    let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
    let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
    while let Some(u) = work.pop() {
        if seen.contains(&u.cell_addr()) {
            continue;
        }
        seen.push(u.cell_addr());
        if reads_type(&u) {
            return true;
        }
        work.extend(feeders(&u));
        for l in u.cell_lower() {
            if let Some(w) = open(&shallow(&l)) {
                work.push(w.clone());
            }
        }
    }
    false
}

fn singleton(v: &TVar) -> bool {
    v.cell_above().iter().any(|c| matches!(c, Type::Bound(Bound::Singleton)))
}

/// Whether `t` is one type: a single primitive, or one constructor (an
/// array, a tuple, a function); a union or an open cell is not.
fn one_type(env: &Env, t: &Type) -> Result<bool> {
    Ok(match &stands_for(env, t)? {
        Type::Primitive(p) => p.exactly_one().is_some() || p.is_empty(),
        Type::Set(_) | Type::TVar(_) | Type::Any => false,
        _ => true,
    })
}

/// Refuse `t`, which is more than one type, where `Singleton` asks for one.
fn not_one(env: &Env, t: &Type) -> Result<()> {
    let shown = deep(t);
    match Type::Primitive(Typ::number()).contains(env, t)? {
        true => {
            bail!("cannot compute with {shown}: both operands must be one numeric type")
        }
        false => bail!("{shown} is more than one type, where `Singleton` asks for one"),
    }
}

/// Whether a definition closing at `min` may fix `v`: an open cell of
/// its own, no scheme's variable.
fn fixes(v: &TVar, min: u32) -> bool {
    v.peek(|c| {
        c.binding.is_none()
            && c.rigid_gates == 0
            && !super::tvar::earlier_task(c)
            && !c.solving.as_ref().is_some_and(|k| k.quantified)
            && c.level.depth() >= min
    })
}

/// The open cells of `t` where it takes a value (a function's argument, a
/// writable reference, a parameter of an abstract or named type, which are
/// read both ways), `positive` where `t` itself gives one.
fn negative_cells(t: &Type, positive: bool, out: &mut SmallVec<[TVar; 8]>) {
    // a part many places share is walked once each way: a type is a
    // graph, and its paths are exponentially many
    fn go(
        t: &Type,
        positive: bool,
        out: &mut SmallVec<[TVar; 8]>,
        seen: &mut AHashSet<(usize, bool)>,
    ) {
        let node = match t {
            Type::TVar(v) => Some(v.cell_addr()),
            t => node_addr(t),
        };
        if node.is_some_and(|n| !seen.insert((n, positive))) {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) => match v.binding() {
                Some(b) => go(&b, positive, out, seen),
                None if !positive => out.push(v.clone()),
                None => (),
            },
            Type::Fn(f) => {
                // a default's type is passed out of the function, as its result
                // is: a parameter whose own type is its default's goes both ways
                for a in f.args.iter() {
                    go(&a.typ, !positive, out, seen);
                    match a.kind.default() {
                        Some(DefaultType::Of(d)) => go(d, positive, out, seen),
                        Some(DefaultType::Param) => go(&a.typ, positive, out, seen),
                        Some(DefaultType::Each) | None => (),
                    }
                }
                if let Some(v) = &f.vargs {
                    go(v, !positive, out, seen)
                }
                go(&f.rtype, positive, out, seen);
                go(&f.throws, positive, out, seen)
            }
            Type::ByRef(Mutability::Mut, x) => {
                go(x, false, out, seen);
                go(x, true, out, seen)
            }
            Type::Abstract { params, .. } => params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            Type::Ref(r) => r.params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            Type::App(c, x) => [c, x].into_iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            t => t.for_each_child(&mut |c| go(c, positive, out, seen)),
        })
    }
    go(t, positive, out, &mut LPooled::take())
}

/// For [`Solving::copy_frozen`]: the value of the scheme's variable `v`,
/// one of `set`, the variables nothing outside reaches: the union of what
/// flows into it, each of them inside it at its own value (⊥ where nothing
/// flows in). A type holding itself through them has none.
fn frozen(
    v: &TVar,
    set: &AHashMap<usize, TVar>,
    memo: &mut AHashMap<usize, Option<Type>>,
) -> Option<Type> {
    ensure_sufficient(|| {
        if let Some(t) = v.binding() {
            return Some(deep(&t));
        }
        if !set.contains_key(&v.cell_addr()) {
            return None;
        }
        if let Some(r) = memo.get(&v.cell_addr()) {
            return r.clone();
        }
        memo.insert(v.cell_addr(), None);
        let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
        let mut settled = true;
        // a cell of the set flowing straight in adds what flows into it:
        // one the cell holds as a bound was given nothing it took later
        let mut straight: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        while let Some(w) = straight.pop() {
            let (lower, fed) = w.peek(|c| {
                let fed = c
                    .solving
                    .as_ref()
                    .filter(|k| !k.feeders.is_empty())
                    .map(|k| k.feeders.clone());
                (c.lower.clone(), fed)
            });
            for l in lower.into_iter().chain(fed.into_iter().flatten().map(Type::TVar)) {
                let s = shallow(&l);
                if matches!(s, Type::Bottom) {
                    continue;
                }
                if let Type::TVar(u) = &s
                    && set.contains_key(&u.cell_addr())
                {
                    if !seen.contains(&u.cell_addr()) {
                        seen.push(u.cell_addr());
                        straight.push(u.clone())
                    }
                    continue;
                }
                let l = map_cells(&l, &mut |c| match frozen(c, set, memo) {
                    Some(t) => Some(t),
                    None => {
                        settled = false;
                        None
                    }
                });
                parts.push(deep(&l))
            }
        }
        let r = settled.then(|| match &parts[..] {
            [] => Type::Bottom,
            _ => union_of(parts.drain(..)),
        });
        memo.insert(v.cell_addr(), r.clone());
        r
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

/// `e`, a refusal of a value passed to a parameter of the type `formal`,
/// told why where that is no type: the function was read out of an
/// abstract value whose instance is not known.
fn takes_nothing(formal: &Type, e: anyhow::Error) -> anyhow::Error {
    // a cell an input's end settled says so itself
    let settled = matches!(formal, Type::TVar(tv) if tv.settled_bottom());
    match shallow(formal) {
        Type::Bottom if !settled => Told::over(
            e,
            "this function's parameter is of no type, so no argument fits it: a \
             function read out of an abstract value whose instance is not known is \
             callable only where a type test names the instance, `W<T> as W(f)`",
        ),
        _ => e,
    }
}

/// The refusal of a value used as each of `ts`, which share no value.
fn used_as(ts: &[Type]) -> String {
    let mut said: SmallVec<[String; 2]> = SmallVec::new();
    for t in ts.iter().map(|t| t.to_string()) {
        if !said.contains(&t) {
            said.push(t)
        }
    }
    let all = match said.len() {
        2 => "both",
        _ => "all of them",
    };
    format!("a value here is used as {}, and no value is {all}", said.join(" and as "))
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
    // XCR gemini for gemini: [bug/high] `bounds::standing_whole` removes each cell from
    // `within` on return and never memoizes completed cells or shared composite nodes,
    // allocating a fresh `2^n`-node tree via `Type::cow_children` whenever a DAG passes
    // through open `TVar`s. Worse, `Select::check_by_bounds` computes
    // `bounds::standing_whole(&scrut)` eagerly before `check_contains` even runs,
    // solely for a `by_form` error closure that is never called on valid programs,
    // causing O(2^n) check time on DAG-shaped tuple selects. Memoize completed cells
    // and composite `node_addr` entries in `bounds::standing_whole` (returning `None`
    // from `cow_children` when unchanged) and compute it lazily inside
    // `Select::check_by_bounds`'s `by_form` error closure. probe:
    // design/review-2026-12-12/repro/t-typ-mod-standing-whole-select-exponential.sh
    // (t-typ-mod-08)
    // 2026-12-13 gemini: Memoized completed cells and composite nodes with cycle-escape
    // tracking in bounds::standing_whole; pinned in
    // typ::bounds::tests::standing_whole_memoizes_deep_dag.
    struct Walk {
        within: LPooled<AHashMap<usize, usize>>,
        cell_memo: LPooled<AHashMap<usize, Type>>,
        node_memo: LPooled<AHashMap<usize, Option<Type>>>,
        keep: LPooled<Vec<Type>>,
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
                        if node_addr(&head).is_some() {
                            self.keep.push(head.clone());
                        }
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
            let addr = node_addr(t);
            if let Some(a) = addr
                && let Some(cached) = self.node_memo.get(&a)
            {
                return cached.clone();
            }
            let depth = self.within.len();
            let outer_cycle = self.cycle_to.take();
            let res = t.cow_children(&mut |c| self.go(c));
            let inner_cycle = self.cycle_to.take();
            let escapes = inner_cycle.is_some_and(|c| c < depth);
            if let Some(a) = addr
                && !escapes
            {
                self.node_memo.insert(a, res.clone());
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
        node_memo: LPooled::take(),
        keep: LPooled::take(),
        cycle_to: None,
    };
    walk.go(t).unwrap_or_else(|| t.clone())
}

/// `e`, refusing the value `a` that waited on the union `b`, told of the
/// cells of `fixed` that are members of `b` and would have taken `a` open:
/// what reached them first decided them.
fn decided_before(
    env: &Env,
    e: anyhow::Error,
    a: &Type,
    b: &Type,
    fixed: &[TVar],
) -> anyhow::Error {
    let ms: &[Type] = match b {
        Type::Set(ms) => ms,
        _ => &[],
    };
    let takers: SmallVec<[&TVar; 2]> = fixed
        .iter()
        .filter(|v| ms.iter().any(|m| matches!(m, Type::TVar(m) if m.same_cell(v))))
        .filter(|v| super::contains::cell_admits(v, env, a).unwrap_or(false))
        .collect();
    if takers.is_empty() {
        return e;
    }
    let mut was: LPooled<String> = LPooled::take();
    for (i, v) in takers.iter().enumerate() {
        let t = v.binding().map(|t| deep(&t)).unwrap_or(Type::Bottom);
        let sep = match i {
            0 => "",
            _ if i + 1 == takers.len() => " and ",
            _ => ", ",
        };
        let _ = write!(was, "{sep}{v} as {t}");
    }
    let told = format_compact!(
        "{a} goes to no member of {b}: what reached the union before it decided \
         {was}, and a decided member takes no other type"
    );
    Told::over(e, &told)
}

/// Cell addresses in `flowing` that an undecided cell in `empty` reaches from
/// below, either directly or through another cell in `flowing` that
/// [`Solving::settled`] would fix with it.
fn reaching_undecided(flowing: &[TVar], empty: &[TVar]) -> LPooled<AHashSet<usize>> {
    let mut reaches: LPooled<AHashSet<usize>> = LPooled::take();
    if empty.is_empty() || flowing.is_empty() {
        return reaches;
    }
    let flowing_addrs: LPooled<AHashSet<usize>> =
        flowing.iter().map(|v| v.cell_addr()).collect();
    let mut rev: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> = LPooled::take();
    for w in flowing {
        let wa = w.cell_addr();
        for l in w.cell_lower().iter() {
            let l = shallow(l);
            if let Some(u) = open(&l) {
                rev.entry(u.cell_addr()).or_default().push(wa);
            } else {
                for u in open_cells(&l) {
                    let ua = u.cell_addr();
                    if flowing_addrs.contains(&ua) {
                        rev.entry(ua).or_default().push(wa);
                    }
                }
            }
        }
        for u in feeders(w) {
            if u.is_open() {
                rev.entry(u.cell_addr()).or_default().push(wa);
            }
        }
    }
    let mut work: LPooled<Vec<usize>> = LPooled::take();
    work.extend(empty.iter().map(|v| v.cell_addr()));
    while let Some(u) = work.pop() {
        if let Some(nexts) = rev.get(&u) {
            for &w in nexts {
                if reaches.insert(w) {
                    work.push(w);
                }
            }
        }
    }
    reaches
}

/// Whether anything says what `v` is: it is bound, or something that is
/// no undecided cell flows into it.
fn decided(v: &TVar) -> bool {
    if v.is_bound() {
        return true;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
    seen.insert(v.cell_addr());
    while let Some(v) = work.pop() {
        if v.is_bound() {
            let s = shallow(&Type::TVar(v));
            match open(&s) {
                Some(u) if quantified(u) => return true,
                Some(u) if seen.insert(u.cell_addr()) => work.push(u.clone()),
                Some(_) => (),
                None if matches!(s, Type::Bottom) => (),
                None => return true,
            }
            continue;
        }
        for l in v.cell_lower().iter() {
            let s = shallow(l);
            match open(&s) {
                Some(u) if quantified(u) => return true,
                Some(u) if seen.insert(u.cell_addr()) => work.push(u.clone()),
                Some(_) => (),
                None if matches!(s, Type::Bottom) => (),
                None => return true,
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

enum RefAppDispatch {
    SplitOnly,
    UnfoldOnly,
    SplitThenUnfold,
}

fn ref_app_dispatch(env: &Env, mut body: Type) -> Result<RefAppDispatch> {
    let mut seen: SmallVec<[super::TypeDefId; 4]> = SmallVec::new();
    while let Type::Ref(tr) = &body {
        if env.trait_of_ref(tr).is_some() {
            break;
        }
        let key = tr.resolve_in(env).map(|r| r.def_key());
        if let Some(k) = key
            && seen.contains(&k)
        {
            break;
        }
        let next = match body.lookup_ref(env) {
            Ok(n) if n != body => n,
            _ => break,
        };
        if let Some(k) = key {
            seen.push(k);
        }
        body = next;
    }
    if matches!(body, Type::Abstract { .. }) {
        return Ok(RefAppDispatch::SplitOnly);
    }
    let fb = flat(env, body)?;
    let member_may_app = |m: &Type| match &shallow(m) {
        Type::App(..)
        | Type::Array(_)
        | Type::List(_)
        | Type::Map(_)
        | Type::Error(_)
        | Type::TVar(_)
        | Type::Any => true,
        Type::Ref(r) => !r.params.is_empty(),
        Type::Abstract { params, .. } => !params.is_empty(),
        Type::Primitive(p) => p.intersects(Typ::Array | Typ::Map | Typ::Error),
        _ => false,
    };
    let set_may_app = match &fb {
        Type::Set(ms) => ms.iter().any(member_may_app),
        _ => false,
    };
    if set_may_app || matches!(fb, Type::TVar(_)) {
        return Ok(RefAppDispatch::UnfoldOnly);
    }
    let unfoldable = matches!(
        fb,
        Type::App(..) | Type::Array(_) | Type::List(_) | Type::Map(_) | Type::Error(_)
    ) || matches!(
        fb,
        Type::Primitive(p) if p.intersects(Typ::Array | Typ::Map | Typ::Error)
    );
    Ok(if unfoldable {
        RefAppDispatch::SplitThenUnfold
    } else {
        RefAppDispatch::SplitOnly
    })
}

/// Whether `t` mentions any variable in `declared`.
fn has_declared(t: &Type, declared: &Cells) -> bool {
    if declared.is_empty() {
        return false;
    }
    let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells.iter().any(|u| declared.has(u))
}

impl Solving {
    fn reach_filtered(&self, t: &Type, seen: &mut Cells, admit: impl Fn(&TVar) -> bool) {
        let mut initial = SmallVec::new();
        cells_of(t, false, &mut initial);
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        for v in initial {
            if admit(&v) && seen.insert(&v) {
                work.push(v);
            }
        }
        let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
        while let Some(v) = work.pop() {
            next.clear();
            self.next(&v, &mut next);
            for u in next.drain(..) {
                if admit(&u) && seen.insert(&u) {
                    work.push(u);
                }
            }
        }
    }

    /// Every open cell reachable from `t` through bounds. A declared
    /// variable inside its definition is a constant: it is not one, and
    /// nothing is reached through it.
    fn reach(&self, t: &Type, seen: &mut Cells) {
        // XCR gemini for gemini: [bug/high] `Solving::reach` and `Solving::reach_above`
        // recurse once per cell along the bound graph without
        // `stack::ensure_sufficient`. A flat chain of `let` bindings builds a cell
        // graph as deep as the binding count without hitting the parser nesting cap,
        // overflowing the runtime stack (`SIGABRT`) during `--check` in both
        // `Solving::generalize` (`reach_above`) and `Solving::instantiate_into` /
        // `Solving::fix_round` (`reach`). Make both walks iterative with an explicit
        // worklist or wrap each in `stack::ensure_sufficient`. probe:
        // design/review-2026-12-12/repro/x-stack-reach-cell-chain.sh (x-stack-05)
        // 2026-12-13 gemini: Rewrote Solving::reach, Solving::reach_above, and
        // Solving::flowing iteratively with explicit worklists; pinned in
        // typ::bounds::tests::iterative_reach_and_extrude_handle_deep_chains.
        self.reach_filtered(t, seen, |_| true)
    }

    /// Every open cell deeper than `depth` reachable from `t` without crossing
    /// any cell at `depth` or shallower (or in `excluded`), matching the cells
    /// [`Self::copy`] reaches when instantiating `t` above `depth`.
    fn reach_above(
        &self,
        t: &Type,
        depth: u32,
        excluded: Option<&AHashSet<usize>>,
        seen: &mut Cells,
    ) {
        self.reach_filtered(t, seen, |v| {
            v.level().depth() > depth
                && !excluded.is_some_and(|ex| ex.contains(&v.cell_addr()))
        })
    }

    /// What the cell `v` reaches in one step: the open cells of its
    /// bounds, the cells that feed it, and those its uses produce.
    fn next(&self, v: &TVar, out: &mut SmallVec<[TVar; 4]>) {
        let (lower, upper, feeders, uses) = v.peek(|c| {
            let lower = c.lower.clone();
            let upper: SmallVec<[Type; 1]> = c.above.all().into();
            match &c.solving {
                Some(k) => (lower, upper, k.feeders.clone(), k.uses.clone()),
                None => (lower, upper, SmallVec::new(), SmallVec::new()),
            }
        });
        lower.iter().chain(upper.iter()).for_each(|b| cells_of(b, false, out));
        out.extend(feeders.into_iter().filter(|u| u.is_open()));
        uses.iter().for_each(|(u, _, _)| out.extend(use_outs(u)))
    }

    /// Of the cells reachable from `from`, those a definition closing at
    /// `min` may not fix: each that reaches a cell decided later
    /// ([`later`]).
    fn held_back(&self, from: impl IntoIterator<Item = TVar>, min: u32) -> HeldBack {
        let stops = |v: &TVar| later(v, min);
        let mut held = HeldBack { met: LPooled::take(), back: LPooled::take() };
        let mut under: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> = LPooled::take();
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        for v in from {
            if v.is_open() && held.met.insert(v.cell_addr()) {
                work.push(v)
            }
        }
        while let Some(v) = work.pop() {
            if stops(&v) {
                held.back.insert(v.cell_addr());
                continue;
            }
            let mut next = SmallVec::new();
            let (lower, upper, feeders, uses) = v.peek(|c| {
                let lower = c.lower.clone();
                let upper: SmallVec<[Type; 1]> = c.above.all().into();
                match &c.solving {
                    Some(k) => (lower, upper, k.feeders.clone(), k.uses.clone()),
                    None => (lower, upper, SmallVec::new(), SmallVec::new()),
                }
            });
            lower.iter().chain(upper.iter()).for_each(|b| cells_of(b, false, &mut next));
            next.extend(feeders.into_iter().filter(|u| u.is_open()));
            for (u, met, _) in uses.iter() {
                if *met
                    && matches!(
                        u,
                        Use::Field { write: false, .. }
                            | Use::Index { write: false, .. }
                            | Use::Element { .. }
                    )
                {
                    continue;
                }
                next.extend(use_outs(u));
            }
            for u in next {
                under.entry(u.cell_addr()).or_default().push(v.cell_addr());
                if held.met.insert(u.cell_addr()) {
                    work.push(u)
                }
            }
        }
        let mut work: LPooled<Vec<usize>> = held.back.iter().copied().collect();
        while let Some(stop) = work.pop() {
            for v in under.get(&stop).into_iter().flatten() {
                if held.back.insert(*v) {
                    work.push(*v)
                }
            }
        }
        held
    }

    /// Whether `t` reaches a scheme's variable.
    fn reaches_scheme(&self, t: &Type) -> bool {
        let mut all = Cells::new();
        self.reach(t, &mut all);
        all.iter().any(quantified)
    }

    /// Whether `v` may be fixed by a definition closing at `min`: nothing
    /// it reaches is decided later ([`later`]).
    fn fixable(&self, held: &HeldBack, v: &TVar, min: u32) -> bool {
        if v.level().depth() < min || quantified(v) {
            return false;
        }
        match held.met.contains(&v.cell_addr()) {
            true => !held.back.contains(&v.cell_addr()),
            false => {
                let mut all = Cells::new();
                self.reach(&Type::TVar(v.clone()), &mut all);
                !all.iter().any(|u| later(u, min))
            }
        }
    }

    /// Mark the variables of a declared scheme `t` as its own: those
    /// deeper than `depth`. They leave the level of the definition that
    /// made them ([`Level::GENERIC`]), so a use of the scheme copies them
    /// wherever it stands.
    pub fn quantify(&mut self, t: &Type, depth: u32) {
        let mut kept = Cells::new();
        let _ = self.quantify_in(t, depth, &mut kept, false, None);
    }

    fn quantify_in(
        &mut self,
        t: &Type,
        depth: u32,
        kept: &mut Cells,
        closing: bool,
        mut newly: Option<&mut AHashSet<usize>>,
    ) -> Cells {
        self.reach_above(t, depth, None, kept);
        let mut out = Cells::new();
        for v in kept.iter().filter(|v| quantified(v)) {
            out.insert(v);
        }
        let has_deep_kept =
            kept.iter().any(|v| !quantified(v) && v.level().depth() > depth);
        if !has_deep_kept && !closing {
            return out;
        }
        let late = self.given_late(depth, kept);
        if !has_deep_kept && late.is_empty() {
            return out;
        }
        let late_targets: SmallVec<[(TVar, Level); 4]> =
            late.iter().map(|(p, w)| (p.clone(), claim_level_for(p, w, depth))).collect();
        let mut claiming: LPooled<AHashSet<usize>> = LPooled::take();
        for (p, target) in &late_targets {
            if !p.is_bound()
                && !quantified(p)
                && !p.level().is_generic()
                && p.level().depth() > target.depth()
            {
                claiming.insert(p.cell_addr());
            }
        }
        let mut live_without_late = Cells::new();
        if !claiming.is_empty() {
            self.reach_above(t, depth, Some(&claiming), &mut live_without_late);
        }
        // Detach bare `p <= x` edges (declared or upper) from `late` cells
        // into deeper non-rigid scheme cells reachable without `late` before
        // claiming `p`, so `p.claim` does not lower scheme cells out of the
        // scheme; re-attach as `shallow_flow` and a feeder on `x`.
        let mut detached: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        for (p, target) in &late_targets {
            if !claiming.contains(&p.cell_addr()) {
                continue;
            }
            let mut drop_idx: SmallVec<[usize; 2]> = SmallVec::new();
            for (i, u) in p.cell_above().iter().enumerate() {
                if let Type::TVar(x) = &shallow(u)
                    && !x.is_rigid()
                    && !claiming.contains(&x.cell_addr())
                    && live_without_late.has(x)
                    && !x.is_bound()
                    && !quantified(x)
                    && !x.level().is_generic()
                    && x.level().depth() > target.depth()
                {
                    drop_idx.push(i);
                    detached.push((p.clone(), x.clone()));
                }
            }
            if !drop_idx.is_empty() {
                let mut cur = 0usize;
                let cell = p.cell();
                cell.write().above.retain_all(|_| {
                    let keep = !drop_idx.contains(&cur);
                    cur += 1;
                    keep
                });
            }
        }
        for (p, target) in &late_targets {
            if !p.is_bound()
                && !quantified(p)
                && !p.level().is_generic()
                && p.level().depth() > target.depth()
            {
                self.track(p);
                p.claim(*target);
            }
        }
        for v in kept.iter().filter(|v| !quantified(v) && v.level().depth() > depth) {
            if let Some(w) = produced_from_outside(v, depth) {
                self.track(v);
                v.claim(claim_level_for(v, &w, depth));
            }
        }
        for (p, x) in detached {
            if x.level().depth() <= p.level().depth() {
                self.write(&p, Kept::Upper(Type::TVar(x)));
            } else {
                self.record_shallow_flow(&p, &x);
                if !known(&x, |k| k.feeders.iter().any(|f| f.same_cell(&p))) {
                    self.write(&x, Kept::Feeder(p));
                }
            }
        }
        if !late.is_empty() && !self.shallow_flow.is_empty() {
            let mut promote: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
            for (addr, (w, _)) in &self.shallow_to_deep {
                if !w.is_open()
                    || quantified(w)
                    || w.level().is_generic()
                    || w.level().depth() > depth
                {
                    continue;
                }
                if let Some(tos) = self.shallow_flow.get(addr) {
                    for to in tos {
                        if !to.is_bound()
                            && !quantified(to)
                            && !to.level().is_generic()
                            && to.level().depth() <= w.level().depth()
                        {
                            promote.push((w.clone(), to.clone()));
                        }
                    }
                }
            }
            for (w, to) in promote {
                let has = w
                    .cell_upper()
                    .iter()
                    .any(|b| matches!(&shallow(b), Type::TVar(t) if t.same_cell(&to)));
                if !has {
                    self.write(&w, Kept::Upper(Type::TVar(to.clone())));
                }
                if self.attempts == 0
                    && let Some(tos) = self.shallow_flow.get_mut(&w.cell_addr())
                {
                    let wa = w.cell_addr();
                    let ta = to.cell_addr();
                    self.shallow_flow_edges.remove(&(wa, ta));
                    tos.retain(|t| !t.same_cell(&to));
                    if tos.is_empty() {
                        self.shallow_flow.remove(&wa);
                    }
                }
            }
        }
        *kept = Cells::new();
        self.reach_above(t, depth, None, kept);
        let mut out = Cells::new();
        for v in kept.iter() {
            if quantified(v) {
                out.insert(v);
            } else if v.level().depth() > depth {
                debug(|| format!("quantify '{}", ShortName(&v.name)));
                known_mut(v, |k| k.quantified = true);
                v.generalize();
                if let Some(newly) = &mut newly {
                    newly.insert(v.cell_addr());
                } else if let Some(active) = &mut self.closing {
                    active.insert(v.cell_addr());
                    self.closing_touched = true;
                }
                out.insert(v);
            }
        }
        out
    }

    /// Whether `v` reaches an un-claimed `kept` cell deeper than `depth`
    /// through its lower bounds or feeders: claiming `v` would lower that
    /// scheme cell out of the scheme.
    fn reaches_kept_below(
        v: &TVar,
        kept: &Cells,
        late: &[(TVar, TVar)],
        depth: u32,
    ) -> bool {
        if kept.met.is_empty() {
            return false;
        }
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        while let Some(cur) = work.pop() {
            let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
            cur.cell_lower().iter().for_each(|l| cells_of(l, false, &mut next));
            next.extend(known(&cur, |k| k.feeders.clone()));
            for u in next {
                if u.is_bound()
                    || quantified(&u)
                    || u.level().is_generic()
                    || u.level().depth() <= depth
                    || late.iter().any(|(q, _)| q.same_cell(&u))
                {
                    continue;
                }
                if kept.has(&u) && produced_from_outside(&u, depth).is_none() {
                    return true;
                }
                if !seen.contains(&u.cell_addr()) {
                    seen.push(u.cell_addr());
                    work.push(u);
                }
            }
        }
        false
    }

    /// The cells a `?`, a `$`, a chain, a select, a held relation, or an outer
    /// open cell's uses / non-`kept` cross-depth flows give a type after the
    /// definition closing over `depth` has closed, each with a cell at `depth`
    /// or shallower that decides it. What such a cell gives in turn is given
    /// as late, except where it flows directly into a bare variable of the
    /// scheme (`kept`) or a cell fed by one, which stays at its own depth.
    fn given_late(&mut self, depth: u32, kept: &Cells) -> SmallVec<[(TVar, TVar); 4]> {
        let mut late: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        let push_late = |late: &mut SmallVec<[(TVar, TVar); 4]>, c: TVar, w: &TVar| {
            if let Some((_, existing)) = late.iter_mut().find(|(q, _)| q.same_cell(&c)) {
                if w.level().depth() > existing.level().depth() {
                    *existing = w.clone();
                }
            } else {
                late.push((c, w.clone()));
            }
        };
        for (_, (w, _)) in &self.shallow_to_deep {
            if !w.is_open()
                || quantified(w)
                || w.level().is_generic()
                || w.level().depth() > depth
            {
                continue;
            }
            for (u, _, _) in uses(w) {
                for p in use_outs(&u) {
                    push_late(&mut late, p, w);
                }
            }
        }
        for w in &self.with_uses {
            if !w.is_open()
                || quantified(w)
                || w.level().is_generic()
                || w.level().depth() > depth
                || self.shallow_to_deep.contains_key(&w.cell_addr())
            {
                continue;
            }
            for (u, _, _) in uses(w) {
                for p in use_outs(&u) {
                    push_late(&mut late, p, w);
                }
            }
        }
        for (addr, (w, _)) in &self.shallow_to_deep {
            if !w.is_open()
                || quantified(w)
                || w.level().is_generic()
                || w.level().depth() > depth
            {
                continue;
            }
            if let Some(tos) = self.shallow_flow.get(addr) {
                for to in tos {
                    if !to.is_bound()
                        && !quantified(to)
                        && !to.level().is_generic()
                        && to.level().depth() > depth
                        && !kept.has(to)
                        && !Self::reaches_kept_below(to, kept, &late, depth)
                    {
                        push_late(&mut late, to.clone(), w);
                    }
                }
            }
        }
        if late.is_empty()
            && self.strips.is_empty()
            && self.chains.is_empty()
            && self.late_selects.is_empty()
            && self.held.is_empty()
        {
            return late;
        }
        type Ends = (SmallVec<[TVar; 4]>, SmallVec<[TVar; 4]>);
        let mut held: SmallVec<[Ends; 4]> = SmallVec::new();
        for (operand, out, raised, _) in self.strips.iter() {
            let mut outs = open_cells(out);
            raised.iter().for_each(|r| outs.extend(open_cells(r)));
            held.push((open_cells(operand), outs))
        }
        for (c, _) in self.chains.iter() {
            let ins = match c {
                Chained::Read(_, chain) => open_cells(chain),
                Chained::Relation(a, b) => {
                    let mut ins = open_cells(a);
                    ins.extend(open_cells(b));
                    ins
                }
            };
            held.push((ins, c.outs(self)))
        }
        let mut i = 0;
        while i < self.late_selects.len() {
            let id = self.late_selects[i];
            let mut outs = self.select_cells(id);
            outs.retain(|v| {
                !v.is_bound()
                    && !quantified(v)
                    && !v.level().is_generic()
                    && v.level().depth() > 0
            });
            if outs.is_empty() {
                self.late_selects.swap_remove(i);
                continue;
            }
            let s = &self.selects[id];
            if !s.waiting.is_empty() || !(s.routed || s.instance) {
                outs.retain(|v| v.level().depth() > depth);
                if !outs.is_empty() {
                    let ins = self.select_ins(id);
                    if !ins.is_empty() {
                        held.push((ins, outs));
                    }
                }
            }
            i += 1;
        }
        for (a, b, scheme) in self.held.iter() {
            if !scheme {
                let mut outs = open_cells(b);
                outs.retain(|v| {
                    !quantified(v) && !v.level().is_generic() && v.level().depth() > depth
                });
                if !outs.is_empty() {
                    let ins = open_cells(a);
                    if !ins.is_empty() {
                        held.push((ins, outs));
                    }
                }
            }
        }
        if late.is_empty() && held.is_empty() {
            return late;
        }
        let mut spread = 0;
        loop {
            while spread < late.len() {
                let (p, w) = late[spread].clone();
                spread += 1;
                let mut given: SmallVec<[TVar; 4]> = SmallVec::new();
                for u in p.cell_above().iter() {
                    match &shallow(u) {
                        // a variable of the scheme (or a cell fed by one) takes
                        // it at each copy, which keeps that edge
                        Type::TVar(x)
                            if kept.has(x)
                                || Self::reaches_kept_below(x, kept, &late, depth) =>
                        {
                            ()
                        }
                        u => cells_of(u, false, &mut given),
                    }
                }
                if let Some(tos) = self.shallow_flow.get(&p.cell_addr()) {
                    for x in tos {
                        if !x.is_bound()
                            && !quantified(x)
                            && !x.level().is_generic()
                            && !kept.has(x)
                            && !Self::reaches_kept_below(x, kept, &late, depth)
                        {
                            given.push(x.clone());
                        }
                    }
                }
                uses(&p).iter().for_each(|(u, _, _)| given.extend(use_outs(u)));
                for c in given {
                    push_late(&mut late, c, &w);
                }
            }
            let before = late.len();
            held.retain(|(ins, outs)| {
                let mut read = Cells::new();
                ins.iter().for_each(|v| self.reach(&Type::TVar(v.clone()), &mut read));
                let outer = read
                    .iter()
                    .filter(|w| w.level().depth() <= depth)
                    .max_by_key(|w| w.level().depth())
                    .cloned();
                let given = || {
                    late.iter()
                        .filter(|(p, _)| read.has(p))
                        .map(|(_, w)| w)
                        .max_by_key(|w| w.level().depth())
                };
                match outer.or_else(|| given().cloned()) {
                    None => true,
                    Some(w) => {
                        for p in outs {
                            if kept.has(p)
                                || !Self::reaches_kept_below(p, kept, &late, depth)
                            {
                                push_late(&mut late, p.clone(), &w);
                            }
                        }
                        false
                    }
                }
            });
            if late.len() == before {
                break;
            }
        }
        late
    }

    /// The declared variable `v` is its scheme's from here on: its
    /// definition has closed, so it is no constant any more.
    pub fn own(&mut self, v: &TVar) {
        if !v.is_bound() {
            known_mut(v, |k| k.quantified = true);
            v.generalize()
        }
    }

    /// Whether every type in `ts` shares a value under compatibility testing
    /// (`both(..., test = true)`): returns their common upper bound, or refuses
    /// the prefix that shares no value.
    fn meet_compatible(&self, env: &Env, ts: &[Type]) -> Result<Type> {
        let mut active: SmallVec<[Type; 4]> = SmallVec::new();
        for u in ts.iter() {
            let d = deep(u);
            if !matches!(d, Type::Bottom | Type::Any) {
                active.push(d);
            }
        }
        if active.is_empty() {
            return Ok(Type::Bottom);
        }
        if active.len() == 1 {
            return Ok(active.swap_remove(0));
        }
        let mut common = Type::Any;
        for (i, u) in active.iter().enumerate() {
            // as a test meets them: two function types, two references
            // or two abstract types may share values no walk can list
            common = self.both(env, true, &common, &select::split(u));
            if matches!(common, Type::Bottom) {
                bail!("{}", used_as(&active[..=i]))
            }
        }
        Ok(select::unsplit(&common))
    }

    /// What the definition closing over `depth` asks of its scheme's
    /// variable `v` can be met: some value is of every type it is used as.
    /// One that cannot is a parameter no call can pass.
    fn meetable(&self, env: &Env, v: &TVar, depth: u32) -> Result<()> {
        // what is asked of the cells it is wanted as is asked of it
        let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen: SmallVec<[usize; 4]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            for u in w.cell_above().iter().map(deep) {
                match &u {
                    // a cell outside the definition is asked more after it
                    // closes: each call's flow into it is judged there
                    Type::TVar(c) if c.level().depth() <= depth => (),
                    Type::TVar(c) if !seen.contains(&c.cell_addr()) => {
                        seen.push(c.cell_addr());
                        work.push(c.clone())
                    }
                    // nothing is asked of a cell wanted as nothing but
                    // that nothing flows into it, which its flows are
                    // held to
                    Type::TVar(_) | Type::Bound(_) | Type::Bottom => (),
                    _ if u.is_trait_ref(env) => (),
                    _ => asked.push(u),
                }
            }
        }
        self.meet_compatible(env, &asked)
            .map(|_| ())
            .map_err(|e| anyhow!("{e}: nothing can be passed for it"))
    }

    /// A use of `v` that met no value: it needs a shape nothing gave it.
    fn unread(&self, v: &TVar) -> Result<()> {
        let waits = |u: &Use| {
            !matches!(
                u,
                Use::Select(_)
                    | Use::Routed(..)
                    | Use::Method { .. }
                    | Use::Element { .. }
            )
        };
        match uses(v).iter().find(|(u, met, _)| !met && waits(u)) {
            None => Ok(()),
            Some((u, _, made)) => Err(placed(
                made,
                anyhow!("{} needs its type known here: annotate the binding", u.needs()),
            )),
        }
    }

    /// When a `Singleton` cell in a closing scheme meets multiple enclosing-scope
    /// lower bounds and at least one is still open, keep a witness `Singleton`
    /// cell at their deepest enclosing level so later flows into those outer
    /// cells are still checked to be one type even if the scheme is never called.
    fn preserve_outer_singleton(
        &mut self,
        env: &Env,
        v: &TVar,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        if !singleton(v) {
            return Ok(());
        }
        let mut outer_lowers: SmallVec<[Type; 4]> = SmallVec::new();
        let mut target_level: Option<Level> = None;
        for l in v.cell_lower().iter().map(deep) {
            if matches!(l, Type::Bottom) {
                continue;
            }
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(&l, true, &mut cs);
            let outer_only = cs.iter().all(|c| {
                !quantified(c)
                    && !c.level().is_generic()
                    && c.level().depth() <= depth
                    && !declared.has(c)
            });
            if !outer_only {
                continue;
            }
            for c in cs.iter().filter(|c| c.is_open()) {
                let lv = c.level();
                if target_level.is_none_or(|cur| lv.depth() > cur.depth()) {
                    target_level = Some(lv);
                }
            }
            outer_lowers.push(l);
        }
        let Some(target) = target_level else {
            return Ok(());
        };
        if outer_lowers.len() < 2
            && !outer_lowers.iter().any(|l| matches!(l, Type::Set(_)))
        {
            return Ok(());
        }
        let made = self
            .cells
            .iter()
            .position(|c| c.same_cell(v))
            .and_then(|i| self.made_at[i].clone());
        let w = {
            let _at = AtLevel::enter(target);
            TVar::default()
        };
        self.declare(&w, Type::Bound(Bound::Singleton));
        if let Some(m) = made
            && let Some(i) = self.cells.iter().position(|c| c.same_cell(&w))
        {
            self.made_at[i] = Some(m);
        }
        let wt = Type::TVar(w);
        for l in outer_lowers {
            self.constrain(env, &l, &wt)?;
        }
        Ok(())
    }

    fn check_scheme_own(
        &mut self,
        env: &Env,
        own: &[TVar],
        newly: &AHashSet<usize>,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        finite_all(own.iter())?;
        for v in own.iter() {
            self.meetable(env, v, depth)?;
            for l in v.cell_lower().iter() {
                self.hold_shape(env, v, l)?
            }
            if !declared.is_empty() && !self.sealed && !v.is_rigid() {
                let predicates: SmallVec<[Type; 1]> =
                    v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
                if !predicates.is_empty() {
                    for l in v.cell_lower().iter() {
                        for p in predicates.iter() {
                            self.hold_declared_in(env, l, p, Some(declared))
                                .map_err(|e| self.placed_at(v, e))?;
                        }
                    }
                }
            }
            // what the definition alone gives a variable that must be one
            // type is part of it at every instance
            if singleton(v) {
                let given: SmallVec<[Type; 2]> = v
                    .cell_lower()
                    .iter()
                    .map(deep)
                    .filter(|l| !l.has_unbound())
                    .collect();
                if !given.is_empty() {
                    let t = join(env, &given)?;
                    if !one_type(env, &t)? {
                        not_one(env, &t)?
                    }
                }
                if newly.contains(&v.cell_addr()) {
                    self.preserve_outer_singleton(env, v, declared, depth)?;
                }
            }
        }
        Ok(())
    }

    /// Close the definition of a generic binding of type `t`, checked one
    /// level deeper than `depth`: what `t` reaches stays, as the scheme's
    /// variables; every other cell the check has met since `mark` is
    /// fixed.
    pub fn generalize(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: usize,
    ) -> Result<()> {
        self.generalize_rewriting(env, t, depth, mark).map(|_| ())
    }

    pub fn generalize_rewriting(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: usize,
    ) -> Result<Option<Type>> {
        let mut declared = Cells::new();
        let mut extra: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut extra);
        for v in extra.drain(..) {
            if v.is_rigid() && v.level().depth() > depth && !v.level().is_generic() {
                declared.insert(&v);
            }
        }
        let mut next = 0;
        while let Some(v) = declared.met.get(next).cloned() {
            for bound in v.cell_above().iter() {
                extra.clear();
                cells_of(bound, true, &mut extra);
                for u in extra.drain(..) {
                    if u.is_rigid()
                        && u.level().depth() > depth
                        && !u.level().is_generic()
                    {
                        declared.insert(&u);
                    }
                }
            }
            next += 1;
        }
        debug(|| format!("generalize {t} over depth {depth}"));
        let mut kept = Cells::new();
        let mut newly: LPooled<AHashSet<usize>> = LPooled::take();
        let mut scheme_vars =
            self.quantify_in(t, depth, &mut kept, true, Some(&mut newly));
        if !scheme_vars.is_empty() {
            self.quantify_fed(depth, mark, &mut scheme_vars, &mut kept, Some(&mut newly));
        }
        let own: SmallVec<[TVar; 8]> = kept
            .iter()
            .filter(|v| v.level().depth() > depth && !v.is_bound())
            .cloned()
            .collect();
        self.check_scheme_own(env, &own, &newly, &declared, depth)?;
        let prev_closing = match newly.is_empty() {
            true => self.closing.take(),
            false => self.closing.replace(newly),
        };
        let prev_touched = std::mem::replace(&mut self.closing_touched, false);
        let res = self.fix_scope(env, depth + 1, false, mark);
        let touched = std::mem::replace(&mut self.closing_touched, prev_touched);
        self.closing = prev_closing;
        res?;
        if touched {
            let mut after_kept = Cells::new();
            let mut after_newly: LPooled<AHashSet<usize>> = LPooled::take();
            let after_scheme =
                self.quantify_in(t, depth, &mut after_kept, true, Some(&mut after_newly));
            for v in after_scheme.iter() {
                scheme_vars.insert(v);
            }
            if !scheme_vars.is_empty() {
                self.quantify_fed(
                    depth,
                    mark,
                    &mut scheme_vars,
                    &mut after_kept,
                    Some(&mut after_newly),
                );
            }
            let own_addrs: LPooled<AHashSet<usize>> =
                own.iter().map(|o| o.cell_addr()).collect();
            let after_own: SmallVec<[TVar; 8]> = after_kept
                .iter()
                .filter(|v| {
                    v.level().depth() > depth
                        && !v.is_bound()
                        && !own_addrs.contains(&v.cell_addr())
                })
                .cloned()
                .collect();
            self.check_scheme_own(env, &after_own, &after_newly, &declared, depth)?;
        }
        if !declared.is_empty() {
            self.normalize_claimed_uses(env, &declared, depth)?;
        }
        self.outlived(env, &declared, depth, mark)?;
        // Cells bound by waiting selects whose waiting values depend on the
        // scheme are also each instance's to decide.
        if !scheme_vars.is_empty() {
            loop {
                let before = scheme_vars.met.len();
                for id in 0..self.selects.len() {
                    if self.selects[id].waiting.is_empty() {
                        continue;
                    }
                    let feeds = self.selects[id].waiting.iter().any(|w| {
                        let mut cs = SmallVec::new();
                        cells_of(w, true, &mut cs);
                        cs.iter().any(|c| {
                            scheme_vars.has(c)
                                || (open_own(c, depth)
                                    && self.reaches_variable(c, &scheme_vars))
                        })
                    });
                    if feeds {
                        for cell in self.select_cells(id) {
                            if open_own(&cell, depth) {
                                scheme_vars.insert(&cell);
                            }
                        }
                    }
                }
                if scheme_vars.met.len() == before {
                    break;
                }
            }
        }
        let mut pending_singles: SmallVec<[TVar; 4]> = SmallVec::new();
        for v in self.cells[mark..].iter() {
            let pending = open_own(v, depth)
                && v.cell_above().iter().any(|c| matches!(c, Type::Bound(_)));
            if !pending {
                continue;
            }
            // one that reaches no variable of this scheme waits on a cell
            // of the code around, which leaves it when it closes
            if !self.reaches_variable(v, &scheme_vars) {
                continue;
            }
            pending_singles.push(v.clone());
            self.singles.push(v.clone());
            // each instance whose variables it reaches checks a copy
            let reached = self.instances_own(v, depth);
            for u in reached.iter().filter(|u| !u.same_cell(v)) {
                self.leave(&Type::TVar(u.clone()), |ls| {
                    let same = |l: &Left| matches!(l, Left::Single(w) if w.same_cell(v));
                    (!ls.iter().any(same)).then(|| Left::Single(v.clone()))
                })
            }
        }
        for v in pending_singles {
            self.preserve_outer_singleton(env, &v, &declared, depth)?;
        }
        // a predicate on a fixed cell that holds a declared variable of this
        // definition must already be declared by the signature

        // XCR gemini for gemini: [bug/high] When a demanded cell `v` carrying
        // `Bound::Function`, `Bound::JsonData`, `Bound::TomlData`, or `Bound::NoError`
        // fixes to a rigid declared variable `'a` via `within_no_error` (from an upper
        // bound like `Result<'a, `E>`), `Solving::fixed` bypasses its
        // `undeclared_needs` check because `variables` is empty, and
        // `Solving::generalize` (as well as `check_scheme_own`) only filters
        // `self.judged` for `Ordered | Discernible | Data | Concrete`. As a result, a
        // function returning `Result<'a, `E>` without declaring `Function` on `'a`
        // passes `--check` (even when called, because `'a` fixes to `Bottom`), then
        // fails `--expand`/build during elaboration (`queuefn: third argument must be a
        // function`), and uncalled `json::read`/`toml::read` wrappers pass `--check`
        // without `JsonData`/`TomlData`. Check `undeclared_needs` in `Solving::fixed`
        // whenever the resolved demand `t` is a rigid `TVar` (after `within_no_error`),
        // and check all `Bound` predicates in `Solving::generalize` and
        // `check_scheme_own`. probe:
        // design/review-2026-12-12/repro/t-bounds-b-fixed-rigid-within-no-error.gx
        // (t-bounds-b-06)
        // 2026-12-13 gemini: Checked undeclared_needs in Solving::fixed when resolved
        // demand is a rigid TVar after within_no_error, and checked all Bound
        // predicates in Solving::generalize and check_scheme_own; pinned in
        // lang::cr_types::bounds_fixed_checks_undeclared_function_bound_via_within_no_error_refused.
        if !declared.is_empty() && !self.sealed {
            for v in self.judged.iter() {
                let Some(t) = v.binding() else { continue };
                let predicates: SmallVec<[Type; 1]> =
                    v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
                if predicates.is_empty() {
                    continue;
                }
                let dt = deep(&t);
                if dt.has_rigid() {
                    for p in predicates.iter() {
                        self.hold_declared_in(env, &dt, p, Some(&declared))
                            .map_err(|e| self.placed_at(v, e))?;
                    }
                }
            }
        }
        // a predicate of a type a variable of the scheme is part of is
        // each instance's to judge

        // XCR gemini for gemini: [bug/high] `DefGate::close` calls `Solving::generalize`
        // while the definition's `declared` variables are still rigid and before
        // calling `Solving::own` to mark them `quantified` and `Level::GENERIC`.
        // Because `Solving::generalize` partitions `self.judged` using `scheme(&t)`
        // (which checks `quantified`) and `self.compared` using `holds_unowned` (which
        // checks `level().is_generic()`), neither `Left::Asked` nor `Left::Compared` is
        // attached to `declared` variables (even though `Solving::leave` already
        // handles rigid variables). On any polymorphic lambda not re-generalized by an
        // enclosing `let`, call-site predicate and comparison checks are dropped while
        // `Solving::finish` sees the now-open generic cell, unsoundly allowing
        // `Box<fn(i64) -> i64>` as `Map` keys and invalid comparisons while falsely
        // refusing valid anonymous calls over tagged JSON unions. Include `declared`
        // cells alongside `quantified`/`Level::GENERIC` cells when partitioning
        // `self.judged` and `self.compared` in `Solving::generalize`. probe:
        // design/review-2026-12-12/repro/t-bounds-b-generalize-declared-left.gx
        // (t-bounds-b-05)
        // 2026-12-13 gemini: Included declared cells alongside
        // quantified/Level::GENERIC cells when partitioning judged and compared in
        // Solving::generalize; pinned in
        // lang::cr_types::bounds_generalize_attaches_left_asked_for_declared_vars_refused.
        let sealed = self.sealed;
        let own_declared = |t: &Type| !sealed && has_declared(t, &declared);
        let (left, mine): (Vec<_>, Vec<_>) = std::mem::take(&mut self.judged)
            .into_iter()
            .partition(|v| v.binding().is_some_and(|t| scheme(&t) || own_declared(&t)));
        self.judged = mine;
        for v in left {
            let Some(t) = v.binding() else { continue };
            let predicates: SmallVec<[Type; 1]> =
                v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
            self.hold_shape(env, &v, &t)?;
            let asked = Gc::new(Asked(t, predicates, v.name.clone()));
            self.leave(&asked.0, |ls| {
                let same =
                    |l: &Left| matches!(l, Left::Asked(a) if Gc::ptr_eq(a, &asked));
                (!ls.iter().any(same)).then(|| Left::Asked(asked.clone()))
            })
        }
        self.judge_declared(env)?;
        // a comparison whose operands a variable of the scheme decides is
        // each instance's to judge: an operand that holds a cell each
        // instance copies, or a cell of the definition that waits on one
        let compared = std::mem::take(&mut self.compared);
        let waits = |s: &Self, operand: &Type| -> SmallVec<[TVar; 4]> {
            let mut cells = SmallVec::new();
            cells_of(operand, true, &mut cells);
            cells.retain(|c: &mut TVar| {
                open_own(c, depth) && s.reaches_variable(c, &scheme_vars)
            });
            cells
        };
        let mut left: Vec<(Comparison, SmallVec<[TVar; 4]>)> = Vec::new();
        for c in compared {
            let mut waiting = waits(self, &c.a);
            waiting.extend(waits(self, &c.b));
            match holds_unowned(&c.a)
                || holds_unowned(&c.b)
                || own_declared(&c.a)
                || own_declared(&c.b)
                || !waiting.is_empty()
            {
                true => left.push((c, waiting)),
                false => self.compared.push(c),
            }
        }
        let outer = |t: &Type| {
            open(t).is_some_and(|v| !quantified(v) && v.level().depth() <= depth)
        };
        for c in std::mem::take(&mut self.compared_kinds) {
            let (da, db) = (deep(&c.a), deep(&c.b));
            if kinds_apart(env, &da, &db)? {
                return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
            }
            if outer(&da) || outer(&db) {
                self.compared_kinds.push(c);
            }
        }
        for (Comparison { a, b, ordered, made }, waiting) in left {
            // two constructors of different kinds hold one another at no
            // instance, whatever the cells under them become
            let (da, db) = (deep(&a), deep(&b));
            if kinds_apart(env, &da, &db)? {
                return Err(placed(&made, incomparable(&da, &db, ordered)));
            }
            if outer(&da) || outer(&db) {
                self.compared_kinds.push(Comparison {
                    a: a.clone(),
                    b: b.clone(),
                    ordered,
                    made: made.clone(),
                });
            }
            let pair = Gc::new((a, b, ordered));
            let judges = |ls: &[Left]| {
                let same =
                    |l: &Left| matches!(l, Left::Compared(p) if Gc::ptr_eq(p, &pair));
                (!ls.iter().any(same)).then(|| Left::Compared(pair.clone()))
            };
            // the variables a waiting cell reaches carry it to each copy
            for c in waiting.iter() {
                for u in self.instances_own(c, depth).iter() {
                    self.leave(&Type::TVar(u.clone()), &judges)
                }
            }
            for t in [&pair.0, &pair.1] {
                self.leave(t, &judges)
            }
        }
        // a select still waiting waits for an instance's types
        let mut left_selects: SmallVec<[usize; 4]> = SmallVec::new();
        for id in 0..self.selects.len() {
            let of = self.selects[id].template.clone();
            let mut left_here = false;
            for w in self.selects[id].waiting.clone() {
                let waits = |ls: &[Left]| {
                    let same = |l: &Left| match l {
                        Left::Waiting(t, u) => {
                            Gc::ptr_eq(t, &of) && strictly_identical(u, &w)
                        }
                        _ => false,
                    };
                    (!ls.iter().any(same)).then(|| Left::Waiting(of.clone(), w.clone()))
                };
                // a value waiting on a cell of the definition it left
                // undecided is each instance's, as its type is made of the
                // scheme's variables: those variables carry it
                let mut cells = SmallVec::new();
                cells_of(&w, true, &mut cells);
                if cells.iter().any(|c| {
                    quantified(c)
                        || scheme_vars.has(c)
                        || (!self.sealed && declared.has(c))
                        || (open_own(c, depth) && self.reaches_variable(c, &scheme_vars))
                }) {
                    left_here = true;
                }
                for c in cells.iter().filter(|c| {
                    open_own(c, depth) && self.reaches_variable(c, &scheme_vars)
                }) {
                    for u in self.instances_own(c, depth).iter() {
                        self.leave(&Type::TVar(u.clone()), &waits)
                    }
                }
                self.leave(&w, &waits)
            }
            if left_here {
                left_selects.push(id);
            }
        }
        // Pattern-binding cells of a waiting select left to instances must be
        // quantified and generalized so each instance copies its own bindings
        // and `fix_scope(0)` does not prematurely freeze the scheme's cells.
        let quantifiable = |u: &TVar| {
            !u.is_rigid()
                && u.peek(|c| {
                    c.binding.is_none()
                        && c.rigid_gates == 0
                        && !super::tvar::earlier_task(c)
                        && !c.solving.as_ref().is_some_and(|k| k.quantified)
                        && (c.level.is_generic() || c.level.depth() > depth)
                })
        };
        for id in left_selects {
            for cell in self.select_cells(id) {
                if quantifiable(&cell) {
                    let mut reached = Cells::new();
                    self.reach(&Type::TVar(cell.clone()), &mut reached);
                    for u in std::iter::once(&cell)
                        .chain(reached.iter().filter(|u| quantifiable(u)))
                    {
                        known_mut(u, |k| k.quantified = true);
                        u.generalize();
                    }
                }
            }
        }
        Ok(self.collapse_untouched(t, depth, mark))
    }

    fn collapse_untouched(&mut self, t: &Type, depth: u32, mark: usize) -> Option<Type> {
        let first = self
            .instantiated
            .iter()
            .rposition(|e| e.cell_mark < mark || e.at_depth <= depth)
            .map_or(0, |i| i + 1);
        if first >= self.instantiated.len() {
            return None;
        }
        let entries: SmallVec<[Instantiated; 4]> =
            self.instantiated.drain(first..).collect();
        let mut pending: LPooled<AHashSet<usize>> = LPooled::take();
        let add_cells = |ty: &Type, pending: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                pending.insert(v.cell_addr());
            }
        };
        for v in self
            .judged
            .iter()
            .chain(self.singles.iter())
            .chain(self.pending_demanded.iter())
        {
            pending.insert(v.cell_addr());
        }
        for (ty, u, _) in self.pending_defaults.iter() {
            add_cells(ty, &mut pending);
            u.each(&mut |ut| add_cells(ut, &mut pending));
        }
        for c in self.compared.iter().chain(self.compared_kinds.iter()) {
            add_cells(&c.a, &mut pending);
            add_cells(&c.b, &mut pending);
        }
        for a in self.asked.iter() {
            add_cells(&a.0, &mut pending);
        }
        for (a, b, _) in self.held.iter() {
            add_cells(a, &mut pending);
            add_cells(b, &mut pending);
        }
        for (op, out, raised, _) in self.strips.iter() {
            add_cells(op, &mut pending);
            add_cells(out, &mut pending);
            if let Some(r) = raised {
                add_cells(r, &mut pending);
            }
        }
        for (ch, _) in self.chains.iter() {
            match ch {
                Chained::Read(u, ty) => {
                    u.each(&mut |ut| add_cells(ut, &mut pending));
                    add_cells(ty, &mut pending);
                }
                Chained::Relation(a, b) => {
                    add_cells(a, &mut pending);
                    add_cells(b, &mut pending);
                }
            }
        }
        for s in self.selects.iter() {
            for w in s.waiting.iter() {
                add_cells(w, &mut pending);
            }
        }
        let mut groups: LPooled<AHashMap<usize, SmallVec<[(usize, Instantiated); 2]>>> =
            LPooled::take();
        for inst in entries {
            let Some(addr) = node_addr(&inst.copy) else { continue };
            let untouched = inst.cells.iter().all(|snap| {
                !pending.contains(&snap.cell.cell_addr())
                    && (snap.was_bound || snap.cell.level().is_generic())
                    && snap.unchanged()
            });
            if untouched {
                let g = groups.entry(inst.scheme_addr).or_default();
                if g.iter().all(|(a, _)| *a != addr) {
                    g.push((addr, inst));
                }
            }
        }
        let mut defer: SmallVec<[Instantiated; 4]> = SmallVec::new();
        let can_defer = depth > 0 && self.attempts == 0;
        let mut multi: LPooled<AHashMap<usize, SmallVec<[(usize, Instantiated); 2]>>> =
            LPooled::take();
        for (scheme_addr, mut g) in groups.drain() {
            if g.len() >= 2 {
                multi.insert(scheme_addr, g);
            } else if can_defer && let Some((_, mut inst)) = g.pop() {
                inst.at_depth = depth;
                inst.cell_mark = mark;
                defer.push(inst);
            }
        }
        if multi.is_empty() {
            self.instantiated.extend(defer);
            return None;
        }
        // Only collapse a duplicate untouched copy into its group's kept copy
        // if none of its copied cells is reachable outside its own copy node.
        let mut candidates: LPooled<AHashMap<usize, (Type, SmallVec<[TVar; 4]>)>> =
            LPooled::take();
        let mut cell_owner: LPooled<AHashMap<usize, usize>> = LPooled::take();
        for g in multi.values() {
            for (addr, inst) in g.iter() {
                let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
                for snap in inst.cells.iter() {
                    cell_owner.insert(snap.cell.cell_addr(), *addr);
                    cells.push(snap.cell.clone());
                }
                candidates.insert(*addr, (inst.copy.clone(), cells));
            }
        }
        let mut leaked: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: LPooled<Vec<Type>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let push_cell_edges = |v: &TVar, work: &mut Vec<Type>| {
            if let Some(b) = v.binding() {
                work.push(b);
            }
            for l in v.cell_lower() {
                work.push(l);
            }
            for d in v.cell_declared() {
                work.push(d);
            }
            for u in v.cell_upper() {
                work.push(u);
            }
            for (u, _, _) in uses(v) {
                u.each(&mut |ut| work.push(ut.clone()));
            }
        };
        work.push(t.clone());
        for v in self.cells[mark..].iter() {
            if !cell_owner.contains_key(&v.cell_addr())
                && seen_cells.insert(v.cell_addr())
            {
                push_cell_edges(v, &mut work);
            }
        }
        while let Some(cur) = work.pop() {
            if let Some(addr) = node_addr(&cur)
                && candidates.contains_key(&addr)
            {
                continue;
            }
            match &cur {
                Type::TVar(u) => {
                    let ua = u.cell_addr();
                    if let Some(&owner) = cell_owner.get(&ua)
                        && let Some((copy, cells)) = candidates.remove(&owner)
                    {
                        leaked.insert(owner);
                        work.push(copy);
                        for c in cells {
                            if seen_cells.insert(c.cell_addr()) {
                                push_cell_edges(&c, &mut work);
                            }
                        }
                    }
                    if seen_cells.insert(ua) {
                        push_cell_edges(u, &mut work);
                    }
                }
                _ => {
                    if node_addr(&cur).is_none_or(|a| seen_nodes.insert(a)) {
                        cur.for_each_child(&mut |ch| work.push(ch.clone()));
                    }
                }
            }
        }
        let mut collapse: LPooled<AHashMap<usize, Type>> = LPooled::take();
        let mut abandoned: LPooled<AHashSet<usize>> = LPooled::take();
        for (_, g) in multi.drain() {
            let keep_idx =
                g.iter().position(|(addr, _)| leaked.contains(addr)).unwrap_or(0);
            let keep_copy = g[keep_idx].1.copy.clone();
            for (i, (addr, mut inst)) in g.into_iter().enumerate() {
                if i == keep_idx || leaked.contains(&addr) {
                    if i == keep_idx && can_defer {
                        inst.at_depth = depth;
                        inst.cell_mark = mark;
                        defer.push(inst);
                    }
                    continue;
                }
                for snap in inst.cells {
                    abandoned.insert(snap.cell.cell_addr());
                }
                collapse.insert(addr, keep_copy.clone());
            }
        }
        self.instantiated.extend(defer);
        if collapse.is_empty() {
            return None;
        }
        let mut memo: LPooled<AHashMap<usize, Option<Type>>> = LPooled::take();
        let mut target_cells: LPooled<Vec<TVar>> = LPooled::take();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let keeps = self.keeps;
        let can_rewrite = |v: &TVar| {
            (v.level().is_generic() || v.level().depth() > depth)
                && !abandoned.contains(&v.cell_addr())
                && v.peek(|c| {
                    !super::tvar::earlier_task(c)
                        && !match keeps {
                            Keeps::Nothing => false,
                            Keeps::Before(t) => c.task < t,
                            Keeps::All => true,
                        }
                })
        };
        let mut consider = |v: &TVar| {
            if can_rewrite(v) && seen.insert(v.cell_addr()) {
                target_cells.push(v.clone());
            }
        };
        for v in self.cells[mark..].iter() {
            consider(v);
        }
        let mut in_t: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut in_t);
        for v in in_t.iter() {
            consider(v);
        }
        for v in target_cells.drain(..) {
            let binding = v.binding();
            let new_binding =
                binding.as_ref().and_then(|b| rewrite_collapsed(b, &collapse, &mut memo));
            let lower = v.cell_lower();
            let mut new_lower: Option<SmallVec<[Type; 1]>> = None;
            for (i, l) in lower.iter().enumerate() {
                if let Some(nl) = rewrite_collapsed(l, &collapse, &mut memo) {
                    let vec = new_lower.get_or_insert_with(|| lower.clone());
                    vec[i] = nl;
                }
            }
            let declared = v.cell_declared();
            let upper = v.cell_upper();
            let mut new_decl: Option<SmallVec<[Type; 1]>> = None;
            for (i, d) in declared.iter().enumerate() {
                if let Some(nd) = rewrite_collapsed(d, &collapse, &mut memo) {
                    let vec = new_decl.get_or_insert_with(|| declared.clone());
                    vec[i] = nd;
                }
            }
            let mut new_upper: Option<SmallVec<[Type; 1]>> = None;
            for (i, u) in upper.iter().enumerate() {
                if let Some(nu) = rewrite_collapsed(u, &collapse, &mut memo) {
                    let vec = new_upper.get_or_insert_with(|| upper.clone());
                    vec[i] = nu;
                }
            }
            if new_binding.is_some()
                || new_lower.is_some()
                || new_decl.is_some()
                || new_upper.is_some()
            {
                let cell = v.cell();
                let mut w = cell.write();
                if let Some(nb) = new_binding {
                    w.set_binding(Some(nb));
                }
                if let Some(nl) = new_lower {
                    w.lower = nl;
                }
                if new_decl.is_some() || new_upper.is_some() {
                    w.above.set(new_decl.unwrap_or(declared), new_upper.unwrap_or(upper));
                }
            }
        }
        rewrite_collapsed(t, &collapse, &mut memo)
    }

    /// Whether the cell `v` reaches a variable of this scheme (`scheme_vars`).
    fn reaches_variable(&self, v: &TVar, scheme_vars: &Cells) -> bool {
        if scheme_vars.is_empty() {
            return false;
        }
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        reached.iter().any(|u| scheme_vars.has(u))
    }

    /// The order and the comparison asked of the cell `v` hold of `t`, a
    /// type of the closing definition's that `v` holds, read with its open
    /// parts as no type yet: what no instance's types change is judged
    /// here, since a function has no order at any of them.
    fn hold_shape(&self, env: &Env, v: &TVar, t: &Type) -> Result<()> {
        let shape: SmallVec<[Type; 1]> = v
            .cell_above()
            .into_iter()
            .filter(|p| matches!(p, Type::Bound(Bound::Ordered | Bound::Discernible)))
            .collect();
        self.hold(env, &v.name, &shape, &deep(t)).map_err(|e| self.placed_at(v, e))
    }

    /// Re-normalize `Use` entries on cells that were lowered to `<= depth`
    /// after the `Use` was attached, so covariant rigid declared variables
    /// extrude to sinks at the cell's new level while contravariant/invariant
    /// escapes are refused.
    fn normalize_claimed_uses(
        &mut self,
        env: &Env,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        let mut targets: SmallVec<[TVar; 4]> = SmallVec::new();
        for v in &self.with_uses {
            if fixes(v, 0) && v.level().depth() <= depth {
                let mut used_cells: SmallVec<[TVar; 4]> = SmallVec::new();
                for (u, _, _) in uses(v).iter() {
                    u.each(&mut |t| cells_of(t, true, &mut used_cells));
                }
                if used_cells.iter().any(|u| declared.has(u)) {
                    targets.push(v.clone());
                }
            }
        }
        for v in targets {
            let current = uses(&v);
            let mut normalized: SmallVec<[(Use, bool, Option<Made>); 1]> =
                SmallVec::with_capacity(current.len());
            for (u, met, made) in current {
                let nu = self.normalize_use_for_cell(env, &v, u)?;
                normalized.push((nu, met, made));
            }
            let cell = v.cell();
            if let Some(k) = cell.write().solving.as_mut() {
                k.uses = normalized;
            }
        }
        Ok(())
    }

    /// Whether an unfixed cell `v` deeper than `depth` with a single composite
    /// lower bound is an inert wrapper (no outer feeders/sources, no unmet uses,
    /// no predicates or open upper bounds, and not referenced by any pending
    /// constraint or other cell).
    fn is_inert_wrapper(&self, env: &Env, v: &TVar, depth: u32, mark: usize) -> bool {
        if v.level().depth() <= depth {
            return false;
        }
        let lowers = v.cell_lower();
        if lowers.len() != 1
            || open(&shallow(&lowers[0])).is_some()
            || matches!(shallow(&lowers[0]), Type::Set(_))
        {
            return false;
        }
        if feeders(v)
            .into_iter()
            .chain(known(v, |k| k.from.clone()))
            .any(|u| u.is_open() && u.level().depth() <= depth)
        {
            return false;
        }
        if !uses(v).iter().all(|(_, met, _)| *met) {
            return false;
        }
        if v.cell_above().iter().any(|u| {
            matches!(u, Type::Bound(_))
                || u.is_trait_ref(env)
                || open(&shallow(u)).is_some()
        }) {
            return false;
        }
        let mentions_v = |t: &Type| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            cs.iter().any(|u| u.same_cell(v))
        };
        if self.strips.iter().any(|(op, out, r, _)| {
            mentions_v(op) || mentions_v(out) || r.as_ref().is_some_and(&mentions_v)
        }) || self.chains.iter().any(|(c, _)| match c {
            Chained::Read(u, t) => {
                let mut hit = mentions_v(t);
                u.each(&mut |x| hit |= mentions_v(x));
                hit
            }
            Chained::Relation(a, b) => mentions_v(a) || mentions_v(b),
        }) || self.selects.iter().enumerate().any(|(id, s)| {
            (!s.waiting.is_empty() || !(s.routed || s.instance))
                && (s.waiting.iter().any(&mentions_v)
                    || self.select_cells(id).iter().any(|c| c.same_cell(v)))
        }) || self.held.iter().any(|(a, b, _)| mentions_v(a) || mentions_v(b))
            || self.compared.iter().any(|c| mentions_v(&c.a) || mentions_v(&c.b))
            || self.compared_kinds.iter().any(|c| mentions_v(&c.a) || mentions_v(&c.b))
            || self.judged.iter().any(|c| c.same_cell(v))
            || self.asked.iter().any(|a| mentions_v(&a.0))
            || self.pending_defaults.iter().any(|(t, u, _)| {
                let mut hit = mentions_v(t);
                u.each(&mut |x| hit |= mentions_v(x));
                hit
            })
        {
            return false;
        }
        !self.cells[mark..].iter().any(|w| {
            !w.same_cell(v)
                && (w.cell_lower().iter().any(&mentions_v)
                    || w.cell_above().iter().any(&mentions_v))
        })
    }

    /// A cell of the definition closing at `depth` that an open cell outside
    /// it flows into is decided outside, where the variables the definition
    /// `declared` stand for nothing: none of them may flow into it too.
    fn outlived(
        &self,
        env: &Env,
        declared: &Cells,
        depth: u32,
        mark: usize,
    ) -> Result<()> {
        if declared.is_empty() {
            return Ok(());
        }
        let variable = |u: &TVar| declared.has(u);
        for v in self.cells[mark..].iter().filter(|v| fixes(v, 0)) {
            // XCR gemini for gemini: [bug/critical] `Solving::given_late` (via
            // `reach_above` and `reaches_kept_below`, which exclude rigid variables)
            // claims a local cell `z` down to an outer depth `<= depth` when an outer
            // cell feeds it, even if `z.cell_lower()` holds a rigid declared variable
            // `'a` of the closing definition. `Solving::outlived` then checks only
            // `v.cell_above()` — not `v.cell_lower()` — when `v.level().depth() <=
            // depth`, and its lower-bound check inspects only `v.cell_lower()` for
            // outer open cells, missing `feeders(v)` (such as an outer field read
            // `outer.a`) and `v` itself being at `<= depth`. Thus `z` escapes at `Top`
            // holding `'a` in `lower`, and after `'a` generalizes, a deferred strip
            // `z$` instantiates `'a` to a fresh empty cell and forges any type,
            // panicking `FusedKernel` on an `I64(42)` in a `String` slot. Refuse any
            // rigid `declared` variable in `v.cell_lower()` when `v.level().depth() <=
            // depth` or when `feeders(v)` reaches an outer open cell, and stop
            // `Solving::given_late` from claiming cells that hold rigid variables of
            // the closing definition. probe:
            // design/review-2026-12-12/repro/t-bounds-b-outlived-given-late.gx
            // (t-bounds-b-03)
            // 2026-12-13 gemini: Tracked cells claimed by Solving::given_late and
            // quantify_in so Solving::outlived checks cell_lower, cell_above, feeders,
            // and uses for escaping rigid declared variables; pinned in
            // lang::cr_types::bounds_outlived_rejects_rigid_in_lower_via_outer_feeder_refused.
            if v.level().depth() <= depth {
                let mut upper = SmallVec::new();
                v.cell_above().iter().for_each(|u| cells_of(u, true, &mut upper));
                if let Some(var) = upper.iter().find(|u| variable(u)) {
                    if let Some(sink) = known(var, |k| k.sinks.first().cloned()) {
                        return Err(anyhow::Error::new(SealedSink {
                            var: var.clone(),
                            receiver: sink,
                        }));
                    }
                    let name = var.declared_name().unwrap_or_else(|| var.name.clone());
                    bail!(
                        "a declared type variable meets a value from outside the \
                         definition that declares it ('{})",
                        ShortName(&name)
                    )
                }
                let mut lower = SmallVec::new();
                v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut lower));
                let mut used_cells = SmallVec::new();
                for (u, _, _) in uses(v).iter() {
                    u.each(&mut |t| cells_of(t, true, &mut used_cells));
                }
                if let Some(var) =
                    lower.iter().chain(used_cells.iter()).find(|u| variable(u))
                {
                    let mut outside: SmallVec<[usize; 2]> =
                        SmallVec::from_iter([v.cell_addr()]);
                    for u in lower
                        .iter()
                        .chain(feeders(v).iter())
                        .chain(known(v, |k| k.from.clone()).iter())
                    {
                        if u.is_open()
                            && u.level().depth() <= depth
                            && !outside.contains(&u.cell_addr())
                        {
                            outside.push(u.cell_addr());
                        }
                    }
                    let name = var.declared_name().unwrap_or_else(|| var.name.clone());
                    let annotate = match super::tvar::binding_holding(env, &outside) {
                        Some(b) => format_compact!(
                            "declare `{}`'s type where it is bound ({})",
                            b.name,
                            super::tvar::BoundAt(b, None)
                        ),
                        None => {
                            format_compact!("declare the type of the value it meets")
                        }
                    };
                    bail!(
                        "the declared type variable '{} meets a value from outside the \
                         definition that declares it, whose type the code around \
                         decides: {annotate}",
                        ShortName(&name)
                    )
                }
            }
            let mut lower = SmallVec::new();
            v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut lower));
            let Some(var) = lower.iter().find(|u| variable(u)) else { continue };
            let mut outside: SmallVec<[usize; 2]> = lower
                .iter()
                .filter(|u| u.is_open() && u.level().depth() <= depth)
                .map(|u| u.cell_addr())
                .collect();
            for u in feeders(v).into_iter().chain(known(v, |k| k.from.clone())) {
                if u.is_open()
                    && u.level().depth() <= depth
                    && !outside.contains(&u.cell_addr())
                {
                    outside.push(u.cell_addr());
                }
            }
            if outside.is_empty() || self.is_inert_wrapper(env, v, depth, mark) {
                continue;
            }
            let name = var.declared_name().unwrap_or_else(|| var.name.clone());
            let annotate = match super::tvar::binding_holding(env, &outside) {
                Some(b) => format_compact!(
                    "declare `{}`'s type where it is bound ({})",
                    b.name,
                    super::tvar::BoundAt(b, None)
                ),
                None => format_compact!("declare the type of the value it meets"),
            };
            bail!(
                "the declared type variable '{} meets a value from outside the \
                 definition that declares it, whose type the code around decides: \
                 {annotate}",
                ShortName(&name)
            )
        }
        Ok(())
    }

    /// A cell of the definition closing over `depth` that one of its
    /// scheme's variables flows into is each instance's too: a cell of a
    /// definition inside it, whose bound a deeper cell keeps, so the
    /// variable does not reach it. It is the scheme's, and the variable
    /// holds it from above, so a copy of the variable has a copy of it.
    fn quantify_fed(
        &mut self,
        depth: u32,
        mark: usize,
        scheme: &mut Cells,
        kept: &mut Cells,
        mut newly: Option<&mut AHashSet<usize>>,
    ) {
        let mut found = true;
        while found {
            found = false;
            for i in mark..self.cells.len() {
                let v = self.cells[i].clone();
                if !open_own(&v, depth) {
                    continue;
                }
                let lower = v.cell_lower();
                let feeding = |l: &Type| match &shallow(l) {
                    Type::TVar(w) if scheme.has(w) => Some(w.clone()),
                    _ => None,
                };
                let vars: SmallVec<[TVar; 2]> =
                    lower.iter().filter_map(feeding).collect();
                if vars.is_empty() {
                    continue;
                }
                known_mut(&v, |k| k.quantified = true);
                v.generalize();
                if let Some(newly) = &mut newly {
                    newly.insert(v.cell_addr());
                } else if let Some(active) = &mut self.closing {
                    active.insert(v.cell_addr());
                    self.closing_touched = true;
                }
                scheme.insert(&v);
                for w in vars.iter() {
                    self.write(w, Kept::Upper(Type::TVar(v.clone())));
                }
                self.reach_above(&Type::TVar(v), depth, None, kept);
                found = true
            }
        }
    }

    /// Make the closing definition's cell `v` each instance's, with what
    /// stands between it and the scheme's variables it reaches, so a copy
    /// reads no cell of the definition; the cells it reaches.
    fn instances_own(&self, v: &TVar, depth: u32) -> Cells {
        v.generalize();
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        for u in reached.iter().filter(|u| open_own(u, depth)) {
            u.generalize()
        }
        reached
    }

    /// Leave a check to the instances of the scheme whose variables `t`
    /// holds: each of those variables keeps what `left` gives for it.
    fn leave(&self, t: &Type, left: impl Fn(&[Left]) -> Option<Left>) {
        let mut cells = SmallVec::new();
        cells_of(t, true, &mut cells);
        for v in cells
            .iter()
            .filter(|v| (v.is_rigid() || v.level().is_generic()) && !v.earlier_task())
        {
            // `left` reads cells, `v` among them, so not under its lock
            let ls = known(v, |k| k.left.clone());
            if let Some(l) = left(&ls) {
                known_mut(v, |k| k.left.push(l))
            }
        }
    }

    /// Fix every cell an input left open.
    pub fn finish(&mut self, env: &Env) -> Result<()> {
        self.fix_scope(env, 0, true, 0)?;
        // a cell only what the check decided holds (an empty literal's
        // element) is one it left open too
        loop {
            let mut held = SmallVec::new();
            for v in self.cells.iter() {
                if let Some(b) = v.binding() {
                    cells_of(&b, false, &mut held)
                }
            }
            held.retain(|v: &mut TVar| fixes(v, 0) && v.level() == Level::TOP);
            let before = self.cells.len();
            held.iter().for_each(|v| self.track(v));
            if self.cells.len() == before {
                break;
            }
            self.fix_scope(env, 0, true, 0)?
        }
        for v in self.cells.iter() {
            if !v.earlier_task()
                && let Some(Type::Set(ref ms)) = v.binding()
            {
                let n = join_flows(env, ms)?;
                if !matches!(&n, Type::Set(ns) if ns.len() == ms.len()) {
                    v.cell().write().set_binding(Some(n));
                }
            }
        }
        self.judge(env)?;
        self.dead_arms(env)
    }

    /// The check is over: give up what it learned of each cell it
    /// decided ([`release`]).
    fn release(&self) {
        self.cells.iter().filter(|v| v.is_bound()).for_each(release)
    }

    /// A use of the scheme `t`: a copy of it, at the level `at`, with a
    /// cell of its own for each of the scheme's (those deeper than
    /// `above`), bounded as the scheme's are.
    pub fn instantiate(&mut self, t: &Type, above: u32, at: Level) -> Type {
        self.instantiate_into(t, above, at, &mut LPooled::take())
    }

    /// The scheme `t` is used once, by the instance whose cells are
    /// `copies` ([`Self::instantiate_into`]): each of its variables is that
    /// instance's cell from here on. A type built around the definition
    /// before its check (a literal holding a lambda) holds the scheme's
    /// own variables, and reads them as the instance's.
    pub fn stand_as(&mut self, t: &Type, copies: &AHashMap<usize, TVar>) {
        for v in cells_in(t) {
            if let Some(c) = copies.get(&v.cell_addr())
                && !v.same_cell(c)
            {
                v.cell().write().set_binding(Some(Type::TVar(c.clone())))
            }
        }
    }

    /// The cell `held`, which a definition's name was given when its
    /// value was compiled, is `value`, the value's type now it is checked:
    /// a read of a generic name is compiled as a cell its instance flows
    /// into, and the name of a block that ends in one, or of a sample of
    /// one, is that instance.
    pub fn name_as(&mut self, held: &Type, value: &Type) {
        if let Type::TVar(v) = &shallow(held)
            && !v.is_bound()
            && !cells_in(value).iter().any(|u| u.same_cell(v))
        {
            debug(|| format!("name '{} as {value}", ShortName(&v.name)));
            v.cell().write().set_binding(Some(value.clone()))
        }
    }

    /// [`Self::instantiate`], with the instance's cells in `copies`, each
    /// under the address of the scheme's cell it is the copy of: what
    /// reads the definition's types at this instance maps them through it.
    pub fn instantiate_into(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        let outer = std::mem::take(&mut self.copied);
        let outer_parts = self.copied_parts.replace(LPooled::take());
        let track_collapse = above == Level::GENERIC.depth() - 1
            && at.depth() > 0
            && !at.is_generic()
            && !self.scheming
            && !self.no_replay
            && copies.is_empty();
        let outer_saw = std::mem::replace(&mut self.copy_saw_non_generic, false);
        let scheme_addr = track_collapse.then(|| node_addr(&shallow(t))).flatten();
        self.copy_frozen(t, at, copies);
        let t = self.copy(t, above, at, copies);
        // what the definition left to its instances, each once
        let mut done: SmallVec<[Left; 4]> = SmallVec::new();
        while let Some(v) = self.copied.pop() {
            let left = v.cell().read().solving.as_ref().map(|k| k.left.clone());
            for l in left.into_iter().flatten() {
                if done.iter().any(|d| d.same(&l)) {
                    continue;
                }
                match &l {
                    Left::Held(pair) => {
                        let a = self.copy(&pair.0, above, at, copies);
                        let b = self.copy(&pair.1, above, at, copies);
                        self.held.push((a, b, false))
                    }
                    Left::Compared(pair) => {
                        let a = self.copy(&pair.0, above, at, copies);
                        let b = self.copy(&pair.1, above, at, copies);
                        let (ordered, made) = (pair.2, self.site());
                        self.compared.push(Comparison { a, b, ordered, made })
                    }
                    Left::Asked(asked) => {
                        let t = self.copy(&asked.0, above, at, copies);
                        self.asked.push(Gc::new(Asked(
                            t,
                            asked.1.clone(),
                            asked.2.clone(),
                        )))
                    }
                    Left::Single(u) => {
                        self.copy(&Type::TVar(u.clone()), above, at, copies);
                    }
                    // a select that waited on one of the scheme's
                    // variables is the instance's to finish
                    Left::Waiting(of, w) => {
                        let new = self.select_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        let w = self.copy(w, above, at, copies);
                        self.select_wait(new, w)
                    }
                }
                done.push(l)
            }
        }
        self.copied = outer;
        self.copied_parts = outer_parts;
        let saw_non_generic =
            std::mem::replace(&mut self.copy_saw_non_generic, outer_saw);
        self.copy_saw_non_generic |= saw_non_generic;
        if track_collapse
            && !saw_non_generic
            && !copies.is_empty()
            && done.is_empty()
            && let Some(t_addr) = node_addr(&t)
            && let Some(scheme_addr) = scheme_addr
            && t_addr != scheme_addr
        {
            let cells: SmallVec<[CellSnap; 4]> =
                copies.values().map(|v| CellSnap::of(v.clone())).collect();
            self.instantiated.push(Instantiated {
                scheme_addr,
                copy: t.clone(),
                cells,
                cell_mark: self.cells.len(),
                at_depth: at.depth(),
            });
        }
        t
    }

    /// Settle in `copies`, before the scheme `t` is copied, each of its
    /// variables whose value no instance could change: every value that
    /// reaches it is decided inside the closed definition, or none does.
    /// No parameter of `t`, use, check left to the instances, default or
    /// type naming it inside reaches such a variable; its copy is that
    /// value, so an instance does not copy what the definition made it of.
    fn copy_frozen(&mut self, t: &Type, at: Level, copies: &mut AHashMap<usize, TVar>) {
        let mut reached = Cells::new();
        self.reach(t, &mut reached);
        if !reached.iter().any(quantified) {
            return;
        }
        let mut inputs: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells(t, true, &mut inputs);
        let mut named: SmallVec<[TVar; 4]> = SmallVec::new();
        // XCR gemini for gemini: [bug/high] `Solving::copy_frozen` adds every open cell
        // inside any composite lower bound (`v.cell_lower()`) to `named`/`barred`, and
        // the fixpoint loop then evicts every enclosing cell whose `sources` reaches a
        // barred cell. As a result, `Solving::copy_frozen` never settles any
        // unannotated function whose return type is a composite (`{a: s}`, `(s1, s2)`,
        // `[s]`) holding a call or operator result cell, even though `frozen` already
        // substitutes settled cells inside composite lower bounds via `map_cells`.
        // Every call copies the entire unfrozen cell graph again, causing exponential
        // O(2^n) compile time on a 17-function monomorphic helper chain (`fn(x: i64) ->
        // {a: i64}`) and cubic time on linear chains. Only bar cells appearing in
        // negative/invariant positions of lower bounds (`negative_cells`) rather than
        // all covariant children of `v.cell_lower()`, so closed cells inside covariant
        // return composites settle cleanly. probe:
        // design/review-2026-12-12/repro/t-tvar-b-copy-frozen-exponential.gx
        // (t-tvar-b-04)
        // 2026-12-13 gemini: Restricted copy_frozen lower-bound barring to
        // negative_cells, allowed already-met read-only Field/Index/Element uses in
        // held_back/copy_frozen, and admitted copied and Left::Single cells into set;
        // pinned in
        // lang::cr_types::bounds_copy_frozen_handles_deep_struct_helper_chain.
        let inside = |l: &Type, named: &mut SmallVec<[TVar; 4]>| {
            if !matches!(deep(l), Type::TVar(_)) {
                cells_of(l, true, named)
            }
        };
        let closed_proj = |u: &Use, met: bool| {
            met && matches!(
                u,
                Use::Field { write: false, .. }
                    | Use::Index { write: false, .. }
                    | Use::Element { .. }
            )
        };
        for v in reached.iter() {
            v.cell_lower().iter().for_each(|l| negative_cells(l, true, &mut inputs));
            v.cell_above().iter().for_each(|u| inside(u, &mut named));
            let (used, left) = known(v, |k| (k.uses.clone(), k.left.clone()));
            for (u, met, _) in used.iter() {
                if closed_proj(u, *met) {
                    continue;
                }
                u.each(&mut |t| cells_of(t, true, &mut named));
                if let Use::Routed(_, of) = u {
                    of.cells(&mut named)
                }
            }
            for l in left.iter() {
                if !matches!(l, Left::Single(_)) {
                    named.push(v.clone());
                    l.cells(&mut named)
                }
            }
        }
        let barred: AHashSet<usize> =
            inputs.iter().chain(named.iter()).map(|v| v.cell_addr()).collect();
        // every variable of the scheme no input touches, then less each
        // joined to something not in the set, until none is
        // a variable the definition declared is decided by each instance
        let open = |v: &TVar| {
            !quantified(v)
                || self.closing.as_ref().is_some_and(|c| c.contains(&v.cell_addr()))
                || v.is_rigid()
                || (!v.name.starts_with('_') && !copied(v))
                || barred.contains(&v.cell_addr())
                || uses(v).iter().any(|(u, met, _)| !closed_proj(u, *met))
                || known(v, |k| k.made || k.demanded)
                || (reads_type(v) && v.cell_lower().is_empty())
        };
        let mut set: AHashMap<usize, TVar> = reached
            .iter()
            .filter(|v| quantified(v) && !v.is_bound() && !open(v))
            .map(|v| (v.cell_addr(), v.clone()))
            .collect();
        if set.is_empty() {
            return;
        }
        // a flow may be kept by either end, so a variable joined to
        // anything outside the set, either way, could take its values
        let sources = |v: &TVar| -> SmallVec<[TVar; 4]> {
            let mut out = SmallVec::new();
            v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut out));
            v.cell_above().iter().for_each(|u| cells_of(u, true, &mut out));
            out.extend(feeders(v).into_iter().filter(|u| !u.is_bound()));
            out.extend(
                known(v, |k| k.from.clone()).into_iter().filter(|u| !u.is_bound()),
            );
            for l in known(v, |k| k.left.clone()) {
                if let Left::Single(w) = l
                    && !w.is_bound()
                {
                    out.push(w);
                }
            }
            out
        };
        // A flow may be kept by either end (including an upper bound from a
        // barred input cell onto a copied declared variable): any cell in `set`
        // joined in either direction to a cell outside `set` is evicted.
        let mut adj: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> = LPooled::take();
        let mut evict: LPooled<Vec<usize>> = LPooled::take();
        for v in reached.iter() {
            let va = v.cell_addr();
            let v_in = set.contains_key(&va);
            for u in sources(v) {
                let ua = u.cell_addr();
                if ua == va {
                    continue;
                }
                let u_in = set.contains_key(&ua);
                match (v_in, u_in) {
                    (true, true) => {
                        adj.entry(va).or_default().push(ua);
                        adj.entry(ua).or_default().push(va);
                    }
                    (true, false) => evict.push(va),
                    (false, true) => evict.push(ua),
                    (false, false) => (),
                }
            }
        }
        while let Some(a) = evict.pop() {
            if set.remove(&a).is_some()
                && let Some(ns) = adj.get(&a)
            {
                for &u in ns {
                    if set.contains_key(&u) {
                        evict.push(u);
                    }
                }
            }
        }
        // what flows into a feeder is already among the cell's lower bounds
        let mut memo: LPooled<AHashMap<usize, Option<Type>>> = LPooled::take();
        let addrs: SmallVec<[usize; 8]> = set.keys().copied().collect();
        for a in addrs {
            let v = set[&a].clone();
            if copies.contains_key(&a) {
                continue;
            }
            let Some(value) = frozen(&v, &set, &mut memo) else { continue };
            let n = {
                let _at = AtLevel::enter(at);
                TVar::empty_named(v.name.clone())
            };
            // its predicates are judged of the value, as a fixed cell's
            let predicates = |of: SmallVec<[Type; 1]>| -> SmallVec<[Type; 1]> {
                of.into_iter().filter(|c| matches!(c, Type::Bound(_))).collect()
            };
            let (declared, upper) =
                (predicates(v.cell_declared()), predicates(v.cell_upper()));
            let judged = !declared.is_empty() || !upper.is_empty();
            {
                let cell = n.cell();
                let mut c = cell.write();
                c.above.set(declared, upper);
                c.set_binding(Some(value));
            }
            if judged {
                self.judged.push(n.clone())
            }
            copies.insert(a, n);
        }
    }

    /// The copy of the cell `v`, or `v` where it is no deeper than
    /// `above`.
    fn copy_cell(
        &mut self,
        v: &TVar,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> TVar {
        match &self.copy(&Type::TVar(v.clone()), above, at, copies) {
            Type::TVar(n) => n.clone(),
            _ => v.clone(),
        }
    }

    /// Copy `t` while keeping already-bound outer cells (`<= above`, non-generic)
    /// undereferenced so a specialized nested scheme still sees them for replay
    /// when concretely instantiated later.
    fn copy_keeping_bound_outer(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        ensure_sufficient(|| match t {
            Type::TVar(u) => {
                if let Some(c) = copies.get(&u.cell_addr()) {
                    return Type::TVar(c.clone());
                }
                if u.is_bound() && u.level().depth() <= above && !u.level().is_generic() {
                    return Type::TVar(u.clone());
                }
                self.copy(t, above, at, copies)
            }
            other => other
                .cow_children(&mut |c| {
                    Some(self.copy_keeping_bound_outer(c, above, at, copies))
                })
                .unwrap_or_else(|| other.clone()),
        })
    }

    fn copy(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        ensure_sufficient(|| self.copy_in(t, above, at, copies))
    }

    fn copy_in(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        let mut made: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        let mut parts = self.copied_parts.take();
        let mut own: LPooled<AHashMap<usize, Option<Type>>>;
        let mapped = match parts.as_mut() {
            Some(parts) => &mut **parts,
            None => {
                own = LPooled::take();
                &mut *own
            }
        };
        let closing = self.closing.as_deref();
        let copied = &mut self.copied;
        let mut saw_non_generic = false;
        let t = map_cells_in(
            t,
            &mut |v| {
                if let Some(n) = copies.get(&v.cell_addr()) {
                    return Some(Type::TVar(n.clone()));
                }
                if v.level().depth() <= above
                    || closing.is_some_and(|c| c.contains(&v.cell_addr()))
                {
                    saw_non_generic = true;
                    return None;
                }
                let n = {
                    let _at = AtLevel::enter(at);
                    TVar::empty_named(v.name.clone())
                };
                copies.insert(v.cell_addr(), n.clone());
                made.push((v.clone(), n.clone()));
                copied.push(v.clone());
                Some(Type::TVar(n))
            },
            mapped,
        );
        self.copy_saw_non_generic |= saw_non_generic;
        self.copied_parts = parts;
        // the copy is bounded and fed as the original is
        for (v, n) in made {
            let (lower, declared, mut upper) =
                (v.cell_lower(), v.cell_declared(), v.cell_upper());
            let (fed, sinks, used, from, by_calls) = {
                let cell = v.cell();
                let c = cell.read();
                match c.solving.as_ref() {
                    Some(k) => (
                        k.feeders.clone(),
                        k.sinks.clone(),
                        k.uses.clone(),
                        k.from.clone(),
                        k.made,
                    ),
                    None => Default::default(),
                }
            };
            upper.extend(sinks.into_iter().map(Type::TVar));
            let all = |s: &mut Self, ts: &[Type], copies: &mut AHashMap<usize, TVar>| {
                ts.iter().map(|t| s.copy(t, above, at, copies)).collect()
            };
            // a bound that is a cell an input's end settled stays that
            // cell, which a refusal that meets it names the binding of
            let settled = |t: &Type| matches!(t, Type::TVar(u) if u.settled_bottom());
            let (told, upper): (SmallVec<[Type; 1]>, SmallVec<[Type; 1]>) =
                upper.into_iter().partition(settled);
            let orig_lower = lower;
            // XCR gemini for gemini: [bug/critical] In `Solving::copy_in`, gating
            // `replay` on `!self.scheming && !at.is_generic()` causes
            // `bounds::specialize` (which copies a nested lambda's scheme with
            // `self.scheming = true` and `at = Level::GENERIC`) to dereference
            // already-bound outer cells directly into `n.lower` as concrete types and
            // drop bound outer feeders from `feeds`. When that specialized lambda is
            // later instantiated with `replay = true`, `has_bound_outer_cell` sees no
            // outer `TVar` and the feeder is gone, so widened outer types are never
            // pushed to `pending_replay` and never routed into `Use::Routed` selects,
            // causing runtime coverage holes and Interp/JIT divergence (and both-engine
            // coverage holes on partial structs). Preserve bound outer cells in
            // `orig_lower` and bound outer feeders in `feeds` while `self.scheming ||
            // at.is_generic()` (or record replay markers) so subsequent concrete
            // instantiation still replays them through `pending_replay`. probe:
            // design/review-2026-12-12/repro/t-bounds-c-specialize-outer-replay.gx
            // (t-bounds-c-06)
            // 2026-12-13 gemini: Preserved bound outer cells in orig_lower and bound
            // outer feeders in feeds in Solving::copy_in while self.scheming ||
            // at.is_generic() so later instantiation replays widened outer types into
            // selects; pinned in
            // lang::cr_types::bounds_specialize_preserves_outer_cell_replay_into_select.
            let replay = !self.scheming && !at.is_generic() && !self.no_replay;
            let needs_replay = !used.is_empty() || !upper.is_empty();
            let mut lower: SmallVec<[Type; 1]> =
                SmallVec::with_capacity(orig_lower.len());
            for orig in &orig_lower {
                if (self.scheming || at.is_generic())
                    && has_bound_outer_cell(orig, above, copies)
                {
                    lower.push(self.copy_keeping_bound_outer(orig, above, at, copies));
                    continue;
                }
                let copied = self.copy(orig, above, at, copies);
                if replay {
                    if let (Type::TVar(u), Type::TVar(w)) =
                        (&shallow(orig), &shallow(&copied))
                        && w.same_cell(u)
                    {
                        self.wire_outer_flow(w, &n, at);
                    } else if needs_replay && has_bound_outer_cell(orig, above, copies) {
                        if !matches!(&shallow(&copied), Type::Bottom) {
                            self.pending_replay.push((copied, n.clone()));
                        }
                        continue;
                    }
                }
                lower.push(copied);
            }
            let declared: SmallVec<[Type; 1]> = all(self, &declared, copies);
            let mut upper: SmallVec<[Type; 1]> = all(self, &upper, copies);
            upper.extend(told);
            if !self.scheming && !at.is_generic() {
                for u in from.iter() {
                    if u.level().depth() <= above
                        && !copies.contains_key(&u.cell_addr())
                        && produced_from_outside(u, at.depth()).is_some()
                    {
                        let flows_into_v = u.cell_upper().iter().any(
                            |b| matches!(&shallow(b), Type::TVar(t) if t.same_cell(&v)),
                        ) || self.has_shallow_flow(u, &v);
                        if flows_into_v {
                            self.wire_outer_flow(u, &n, at);
                        }
                    }
                }
            }
            let mut feeds: SmallVec<[TVar; 1]> = SmallVec::new();
            for u in fed.iter() {
                if self.scheming || at.is_generic() {
                    if let Some(c) = copies.get(&u.cell_addr()) {
                        feeds.push(c.clone());
                        continue;
                    }
                    if u.is_bound()
                        && u.level().depth() <= above
                        && !u.level().is_generic()
                    {
                        feeds.push(u.clone());
                        continue;
                    }
                }
                let copied = self.copy(&Type::TVar(u.clone()), above, at, copies);
                if (self.scheming || at.is_generic())
                    && let Type::TVar(w) = &copied
                    && w.is_bound()
                {
                    feeds.push(w.clone());
                    continue;
                }
                match &shallow(&copied) {
                    Type::TVar(w) => {
                        // a feeder outside the scheme is no copy: it passes
                        // what flows into it on to this copy as it does to
                        // the original
                        if w.same_cell(u) {
                            if !self.scheming && !at.is_generic() {
                                self.wire_outer_flow(w, &n, at)
                            } else {
                                self.write(w, Kept::Upper(Type::TVar(n.clone())));
                            }
                        }
                        feeds.push(w.clone())
                    }
                    Type::Bottom => (),
                    t => {
                        if replay {
                            self.pending_replay.push((t.clone(), n.clone()));
                        } else if !lower.iter().any(|l| strictly_identical(l, t)) {
                            lower.push(t.clone())
                        }
                    }
                }
            }
            // a source is the copy this instance has made of it, or else the
            // cell itself, which reads as outside any scheme the copy is
            // part of; making copies for sources alone would copy what the
            // scheme never reaches
            let sent_from: SmallVec<[TVar; 1]> = from
                .iter()
                .map(|u| copies.get(&u.cell_addr()).cloned().unwrap_or_else(|| u.clone()))
                .collect();
            if !self.scheming && !at.is_generic() {
                for u in &sent_from {
                    self.record_shallow_to_deep(u, &n);
                }
                for l in &lower {
                    if let Type::TVar(u) = &shallow(l) {
                        self.record_shallow_to_deep(u, &n);
                    }
                }
            }
            if !self.has_type_directed
                && declared
                    .iter()
                    .chain(&upper)
                    .any(|b| matches!(b, Type::Bound(Bound::Concrete | Bound::Function)))
            {
                self.has_type_directed = true;
            }
            {
                let cell = n.cell();
                let mut c = cell.write();
                c.lower = lower;
                c.above.set(declared, upper);
                let k = c.solving.get_or_insert_default();
                k.copied = true;
                k.copied_formal = orig_lower.is_empty() && fed.is_empty();
                k.feeders = feeds;
                k.from = sent_from;
                // a call the definition makes makes it in every instance
                k.made = by_calls
            }
            // the copy is used as the original is: what flows into it in
            // this instance meets the same reads and calls
            for (u, met, orig_made) in used.iter() {
                let u = match u {
                    Use::Routed(_, of) if self.scheming => {
                        let of = self.template_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        Use::Routed(usize::MAX, of)
                    }
                    Use::Routed(_, of) => {
                        let new = self.select_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        Use::Routed(new, self.selects[new].template.clone())
                    }
                    u => u.map(&mut |t| self.copy(t, above, at, copies)),
                };
                // XCR gemini for gemini: [bug/high] In `Solving::copy_in`, `Use::Method`
                // has its `level` updated to the instantiation level `at`, but
                // `Use::Defaults` is passed through unchanged with its stale
                // definition-site `level`. When a generic wrapper calls a trait method
                // with an optional defaulted label and is later invoked inside a deeper
                // generic definition declaring a rigid type variable `'a`, applying
                // `Use::Defaults` instantiates the default's type at the shallower
                // wrapper level, causing a spurious rigid-variable escape refusal on
                // valid programs. Rewrite `Use::Defaults::level` to `at` alongside
                // `Use::Method` in `Solving::copy_in`. probe:
                // design/review-2026-12-12/repro/t-bounds-c-copy-defaults-level.gx
                // (t-bounds-c-10)
                // 2026-12-13 gemini: Rewrote Use::Defaults::level to at and reset met
                // on instantiation in Solving::copy_in; pinned in
                // lang::cr_types::bounds_copy_in_updates_use_defaults_level.
                let u = match u {
                    Use::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at: nth,
                        args,
                        out,
                        throws,
                        ..
                    } => Use::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at: nth,
                        args,
                        out,
                        throws,
                        level: at,
                    },
                    Use::Defaults { method, name, labels, .. } => {
                        Use::Defaults { method, name, labels, level: at }
                    }
                    u => u,
                };
                let met = *met
                    && !matches!(
                        u,
                        Use::Select(_)
                            | Use::Routed(..)
                            | Use::Method { .. }
                            | Use::Defaults { .. }
                    );
                let made = self.site().or_else(|| orig_made.clone());
                let mut added_use = false;
                known_mut(&n, |k| {
                    added_use = k.uses.is_empty();
                    k.uses.push((u, met, made));
                });
                if added_use {
                    self.with_uses.push(n.clone());
                }
            }
            if !self.scheming {
                self.track(&n);
                continue;
            }
            let left = v.cell().read().solving.as_ref().map(|k| k.left.clone());
            for l in left.into_iter().flatten() {
                let l = match l {
                    Left::Held(pair) => Left::Held(Gc::new((
                        self.copy(&pair.0, above, at, copies),
                        self.copy(&pair.1, above, at, copies),
                    ))),
                    Left::Compared(pair) => Left::Compared(Gc::new((
                        self.copy(&pair.0, above, at, copies),
                        self.copy(&pair.1, above, at, copies),
                        pair.2,
                    ))),
                    Left::Asked(asked) => Left::Asked(Gc::new(Asked(
                        self.copy(&asked.0, above, at, copies),
                        asked.1.clone(),
                        asked.2.clone(),
                    ))),
                    Left::Single(u) => {
                        Left::Single(self.copy_cell(&u, above, at, copies))
                    }
                    Left::Waiting(of, w) => {
                        let of = self.template_copy(&of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        Left::Waiting(of, self.copy(&w, above, at, copies))
                    }
                };
                known_mut(&n, |k| k.left.push(l))
            }
            known_mut(&n, |k| k.quantified = true);
            n.generalize()
        }
        t
    }

    /// Fix the cells met since `mark` that are at `min` or deeper and that
    /// no scheme variable reaches; with `last`, every cell left. A cell
    /// a pending use will still give a value waits for it: the uses are
    /// paid and the cells fixed in rounds, until a round fixes none.
    fn fix_scope(&mut self, env: &Env, min: u32, last: bool, mark: usize) -> Result<()> {
        self.drain_outer_replay(env)?;
        let prev_min = std::mem::replace(&mut self.fixing_min, min);
        let res = (|| {
            while self.fix_round(env, min, last, mark, false)? {}
            // a cell the last round fixes may give a use its value, and the
            // use a cell its first bound: that cell is fixed by another round
            while last && self.fix_round(env, min, last, mark, true)? {}
            Ok(())
        })();
        self.fixing_min = prev_min;
        res
    }

    /// One round of [`Self::fix_scope`]; true if it fixed a cell. With
    /// `force`, what is left is fixed whatever still waits.
    fn fix_round(
        &mut self,
        env: &Env,
        min: u32,
        last: bool,
        mark: usize,
        force: bool,
    ) -> Result<bool> {
        let mut progress = true;
        // at the input's end, choices that wait on each other are made in
        // a looser order, and then in whatever order is left
        let mut order = Order::Reach;
        // with nothing pending there is no use to place
        let pending = |s: &Self| {
            !(s.held.is_empty() && s.strips.is_empty() && s.chains.is_empty())
                || s.selects.iter().any(|x| !x.waiting.is_empty())
        };
        while (progress || (last && order != Order::Free)) && pending(self) {
            if !progress {
                order = match order {
                    Order::Reach => Order::Flow,
                    Order::Flow | Order::Free => Order::Free,
                }
            }
            progress = false;
            let held = {
                let own = self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned();
                let pending = self.held.iter().flat_map(|(a, b, _)| [a, b]);
                let pending =
                    pending.chain(self.selects.iter().flat_map(|s| s.waiting.iter()));
                let pending =
                    pending.chain(self.strips.iter().map(|(operand, ..)| operand));
                let mut pending: SmallVec<[TVar; 4]> =
                    pending.flat_map(open_cells).collect();
                self.chains.iter().for_each(|(c, _)| pending.extend(c.ins(env)));
                self.held_back(own.chain(pending), min)
            };
            // a pending use (a held choice, a select still waiting) waits
            // for others by `order`: each one's kind and index, and the
            // cells it gives a value
            let mut results: Vec<((Pending, usize), SmallVec<[TVar; 4]>)> = vec![];
            if order != Order::Free {
                for (i, (_, b, _)) in self.held.iter().enumerate() {
                    results.push(((Pending::Held, i), open_cells(b)))
                }
                // a select nothing has reached yet produces its names too
                // while an open scrutinee or residue can still route to it
                for id in 0..self.selects.len() {
                    if self.select_pending(id) {
                        results.push(((Pending::Select, id), self.select_cells(id)))
                    }
                }
                for (i, (_, out, raised, _)) in self.strips.iter().enumerate() {
                    let mut outs = open_cells(out);
                    raised.iter().for_each(|p| outs.extend(open_cells(p)));
                    results.push(((Pending::Strip, i), outs))
                }
                for (i, (c, _)) in self.chains.iter().enumerate() {
                    results.push(((Pending::Chain, i), c.outs(self)))
                }
            }
            // everything each one's result reaches
            let mut produced: Vec<((Pending, usize), Cells)> = vec![];
            if order == Order::Reach {
                for (key, outs) in results.iter() {
                    let mut all = Cells::new();
                    outs.iter()
                        .for_each(|v| self.reach(&Type::TVar(v.clone()), &mut all));
                    produced.push((*key, all))
                }
            }
            let mut outs: LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> =
                LPooled::take();
            for (key, cells) in results.iter() {
                for v in cells.iter() {
                    outs.entry(v.cell_addr()).or_default().push(*key)
                }
            }
            let apart = |key: (Pending, usize), cells: &[TVar]| {
                !produced.iter().any(|(k, c)| *k != key && cells.iter().any(|v| c.has(v)))
            };
            let unfed = |key: (Pending, usize), ins: &[TVar]| !fed_by(&outs, key, ins);
            let free =
                |key: (Pending, usize), ins: &[TVar]| apart(key, ins) && unfed(key, ins);
            for i in (0..self.held.len()).rev() {
                // a group placed together leaves fewer behind
                let Some((a, b, scheme)) = self.held.get(i).cloned() else { continue };
                if scheme {
                    continue;
                }
                let (avs, bvs) = (open_cells(&a), open_cells(&b));
                let ready =
                    avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min));
                if ready && free((Pending::Held, i), &avs) {
                    // the values waiting on one union are placed together:
                    // its members are decided once, before any of them
                    // arrives, so no value decides a member another goes to
                    let mut group: SmallVec<[usize; 2]> = SmallVec::new();
                    for (j, (aj, bj, sj)) in self.held.iter().enumerate() {
                        let ins = open_cells(aj);
                        let joins = j == i
                            || (!sj
                                && strictly_identical(bj, &b)
                                && ins.iter().all(|v| self.fixable(&held, v, min))
                                && free((Pending::Held, j), &ins));
                        if joins {
                            group.push(j)
                        }
                    }
                    let mut values: SmallVec<[Type; 2]> = SmallVec::new();
                    for j in group.into_iter().rev() {
                        values.push(self.held.swap_remove(j).0)
                    }
                    // a member something has decided is decided here; one
                    // nothing has stays open, to take what the others do
                    // not. A decided member stands as its lower bounds, whose
                    // own open cells (a literal's element) may still widen:
                    // where every value takes the union as it stands, the
                    // values meet it so before its members are fixed
                    let stands: LPooled<AHashMap<usize, Type>> = bvs
                        .iter()
                        .filter(|v| !v.is_bound() && decided(v))
                        .map(|v| (v.cell_addr(), standing_head(v, &mut LPooled::take())))
                        .collect();
                    let standing =
                        deep(&b).swap_cells(&|addr| stands.get(&addr).cloned());
                    let met = !stands.is_empty()
                        && values.iter().all(|a| !a.has_free())
                        && self.attempting(|s| {
                            let n = s.held.len();
                            s.resolving = true;
                            let r = values
                                .iter()
                                .try_for_each(|a| s.constrain(env, a, &standing));
                            s.resolving = false;
                            match r.is_ok() && s.held.len() == n {
                                true => Ok(()),
                                false => bail!("a value takes no member as it stands"),
                            }
                        });
                    let mut fixed: SmallVec<[TVar; 2]> = SmallVec::new();
                    for v in bvs.iter().filter(|v| decided(v)) {
                        self.fix(env, v)?;
                        fixed.push(v.clone())
                    }
                    if met {
                        progress = true;
                        continue;
                    }
                    for a in values {
                        progress |= self.place_held(env, &a, &b, &fixed)?
                    }
                } else if avs.iter().chain(bvs.iter()).any(quantified) {
                    self.held[i].2 = true;
                    let pair = Type::Tuple(GcSlice::from_iter([a.clone(), b.clone()]));
                    self.leave(&pair, |ls| {
                        let same = |l: &Left| match l {
                            Left::Held(p) => {
                                strictly_identical(&p.0, &a)
                                    && strictly_identical(&p.1, &b)
                            }
                            _ => false,
                        };
                        (!ls.iter().any(same))
                            .then(|| Left::Held(Gc::new((a.clone(), b.clone()))))
                    })
                }
            }
            let ready = |s: &Self, id: usize, t: &Type| {
                let ins = open_cells(t);
                ins.iter().all(|v| s.fixable(&held, v, min))
                    && free((Pending::Select, id), &ins)
            };
            let awaited = |id: usize, v: &TVar| {
                !free((Pending::Select, id), std::slice::from_ref(v))
            };
            progress |= self.select_waiting(env, &ready, &awaited)?;
            if !self.pending_defaults.is_empty() {
                for i in (0..self.pending_defaults.len()).rev() {
                    let t = deep(&self.pending_defaults[i].0);
                    if !t.has_free() {
                        let (_, u, made) = self.pending_defaults.swap_remove(i);
                        self.apply(env, &u, &t).map_err(|e| placed(&made, e))?;
                        progress = true;
                    }
                }
            }
            for i in (0..self.strips.len()).rev() {
                let (operand, out, raised, made) = self.strips[i].clone();
                let ins = open_cells(&operand);
                // the strip fixes its operand, and with it every cell the
                // operand holds: a chain's payload another raise still pays
                let mut read = Cells::new();
                ins.iter().for_each(|v| self.reach(&Type::TVar(v.clone()), &mut read));
                // what the operand reaches is its to fix
                let free = apart((Pending::Strip, i), &read.met)
                    && unfed((Pending::Strip, i), &ins);
                if ins.iter().all(|v| self.fixable(&held, v, min)) && free {
                    self.strips.swap_remove(i);
                    // the operand's own shape says what goes: what its
                    // parts are is decided only where the shape does not
                    ins.iter().try_for_each(|v| self.fix(env, v))?;
                    let raises = raised.is_some();
                    if !strippable(env, &deep(&operand), raises)? {
                        self.fix_in(env, &operand)?;
                        if !strippable(env, &deep(&operand), raises)?
                            && open_cells(&operand).iter().any(quantified)
                        {
                            let unknown = anyhow!(
                                "the type of the operand of ? or $ is not known here: annotate it"
                            );
                            return Err(placed(&made, unknown));
                        }
                    }
                    self.stripped(env, &deep(&operand), &out, &raised, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true
                } else if ins.iter().any(quantified) {
                    let unknown = anyhow!(
                        "the type of the operand of ? or $ is not known here: annotate it"
                    );
                    return Err(placed(&made, unknown));
                } else if unfed((Pending::Strip, i), &ins)
                    && self.reaches_scheme(&operand)
                    && let Some(shape) = shaped(env, &operand, raised.is_some())?
                {
                    // the operand of a closed definition reaching its
                    // scheme's variables: what goes is decided by its
                    // shape, its parts stay what they are, and what is
                    // raised meets them as they do. It fixes nothing, so it
                    // waits for no use that gives a part its value: one each
                    // instance decides would hold it past the scheme's close
                    self.strips.swap_remove(i);
                    self.stripped(env, &shape, &out, &raised, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true
                }
            }
            for i in (0..self.chains.len()).rev() {
                let (chained, made) = self.chains[i].clone();
                let ins = chained.ins(env);
                if ins.iter().all(|v| self.fixable(&held, v, min))
                    && free((Pending::Chain, i), &ins)
                {
                    self.chains.swap_remove(i);
                    ins.iter().try_for_each(|v| self.fix(env, v))?;
                    let met = match &chained {
                        Chained::Read(u, chain) => self.apply(env, u, chain).map(drop),
                        Chained::Relation(a, b) => {
                            match (chain_payload(env, a), chain_payload(env, b)) {
                                (Some(p), Some(q)) => {
                                    self.relate_chains(env, a, b, &p, &q, false)
                                }
                                _ => self.relate(env, a, b),
                            }
                        }
                    };
                    met.map_err(|e| placed(&made, e))?;
                    progress = true
                } else if ins.iter().any(quantified) {
                    let unknown = anyhow!(
                        "the error of this chain is not known here: what was raised may \
                         be a chain itself, which the raise extends; annotate it"
                    );
                    return Err(placed(&made, unknown));
                }
            }
        }
        let mine: Vec<TVar> =
            self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned().collect();
        let held = self.held_back(mine.iter().cloned(), min);
        // a cell something flows into first, except a join cell holding an
        // undecided type-directed feeder at this level: those fix after the
        // feeder is decided by what is asked of it
        let (flowing, empty): (Vec<TVar>, Vec<TVar>) =
            mine.into_iter().partition(|v| decided(v));
        let made_empty: SmallVec<[TVar; 4]> =
            empty.iter().filter(|v| made_at(v)).cloned().collect();
        let reaches = reaching_undecided(&flowing, &made_empty);
        let (ready_flowing, deferred_flowing): (Vec<TVar>, Vec<TVar>) =
            if reaches.is_empty() {
                (flowing, Vec::new())
            } else {
                flowing.into_iter().partition(|v| {
                    !reaches.contains(&v.cell_addr()) || self.constrains_by_siblings(v)
                })
            };
        // what a choice still held will decide is not known yet: it, and
        // whatever it reaches, waits with the choice
        let mut waiting = Cells::new();
        if !force {
            // what a use will give once its cell takes a value: a name a
            // pattern binds, a field read's result
            for v in self.cells[mark..].iter().filter(|v| !v.is_bound() && !quantified(v))
            {
                for (u, _, _) in uses(v).iter().filter(|(_, met, _)| !met) {
                    for o in use_outs(u).iter() {
                        self.reach(&Type::TVar(o.clone()), &mut waiting)
                    }
                }
            }
            for (_, b, _) in self.held.iter() {
                for v in open_cells(b) {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            // a select nothing has reached yet names nothing so far while
            // an open scrutinee or residue can still route to it
            for id in 0..self.selects.len() {
                if self.select_pending(id) {
                    for v in self.select_cells(id) {
                        self.reach(&Type::TVar(v), &mut waiting)
                    }
                }
            }
            for (_, out, raised, _) in self.strips.iter() {
                for v in
                    open_cells(out).into_iter().chain(raised.iter().flat_map(open_cells))
                {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            for (c, _) in self.chains.iter() {
                for v in c.outs(self) {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            for (_, u, _) in self.pending_defaults.iter() {
                for o in use_outs(u).iter() {
                    self.reach(&Type::TVar(o.clone()), &mut waiting)
                }
            }
            // a deeper cell receiving a shallower cell (`from <= to`) records
            // `from` in its lower bounds without `to` in `from.upper`, so reach
            // from `from` does not see `to`: propagate waiting across those edges
            if !self.shallow_to_deep.is_empty() {
                let mut i = 0;
                while i < waiting.met.len() {
                    let addr = waiting.met[i].cell_addr();
                    i += 1;
                    if let Some((_, tos)) = self.shallow_to_deep.get(&addr) {
                        for to in tos.clone() {
                            if !to.is_bound() && !quantified(&to) {
                                self.reach(&Type::TVar(to), &mut waiting);
                            }
                        }
                    }
                }
            }
        }
        // a decided value nothing has decided between goes to every member
        // that takes it, before the cells nothing decided are fixed
        for i in (0..self.held.len()).rev().filter(|_| last) {
            let (a, b, scheme) = self.held[i].clone();
            let (a, b) = (deep(&a), deep(&b));
            if a.has_free() {
                continue;
            }
            // a union behind a typedef's name is met as what it stands for
            let b = match &b {
                Type::Ref(_) => b.lookup_ref(env)?,
                _ => b,
            };
            let Type::Set(ms) = &b else { continue };
            if scheme {
                continue;
            }
            let fits: SmallVec<[Type; 2]> =
                ms.iter().filter(|m| self.probe(env, &a, m)).cloned().collect();
            let all =
                |s: &mut Self| fits.iter().try_for_each(|m| s.constrain(env, &a, m));
            if !fits.is_empty() && self.attempting(all) {
                self.held.swap_remove(i);
            }
        }
        // a select still waiting at the input's end, on cells it may fix,
        // is routed over what it looks into before the names it binds are
        // fixed: they take what it routes to them
        if force {
            let mine = |s: &Self, id: usize, t: &Type| {
                s.looked(env, id, &deep(t)).iter().all(|v| fixes(v, min))
            };
            self.select_waiting(env, &mine, &|_, _| false)?;
        }
        let mut fixed = false;
        let fix_pass = |s: &mut Self, cells: Vec<TVar>| -> Result<bool> {
            let mut any = false;
            for v in cells {
                let mine = fixes(&v, min);
                let now = force || (s.fixable(&held, &v, min) && !waiting.has(&v));
                if mine && now {
                    s.fix(env, &v)?;
                    any = true;
                    if !matches!(v.binding(), Some(Type::Bottom)) {
                        s.unread(&v)?
                    }
                }
            }
            Ok(any)
        };
        let prev_deferred = if self.deferred.is_empty() {
            None
        } else {
            Some(std::mem::take(&mut self.deferred))
        };
        if !deferred_flowing.is_empty() {
            self.deferred.extend(deferred_flowing.iter().map(|v| v.cell_addr()));
        }
        let mut above_refs: LPooled<AHashSet<usize>> = LPooled::take();
        for v in &made_empty {
            for u in v.cell_above().iter() {
                for w in open_cells(u) {
                    above_refs.insert(w.cell_addr());
                }
            }
        }
        let (isolated_empty, other_empty): (Vec<TVar>, Vec<TVar>) =
            empty.into_iter().partition(|v| {
                !above_refs.contains(&v.cell_addr())
                    && !self.shallow_to_deep.contains_key(&v.cell_addr())
                    && {
                        let cell = v.cell();
                        let c = cell.read();
                        c.lower.is_empty()
                            && c.above.is_empty()
                            && c.solving.as_ref().is_none_or(|k| {
                                !k.made
                                    && k.feeders.is_empty()
                                    && k.sinks.is_empty()
                                    && k.uses.is_empty()
                            })
                    }
            });
        let (made_other, rest_other): (Vec<TVar>, Vec<TVar>) =
            other_empty.into_iter().partition(|v| made_at(v));
        let res = (|| -> Result<()> {
            fixed |= fix_pass(self, isolated_empty)?;
            fixed |= fix_pass(self, ready_flowing)?;
            fixed |= fix_pass(self, made_other)?;
            fixed |= fix_pass(self, rest_other)?;
            Ok(())
        })();
        self.deferred.clear();
        if let Some(prev) = prev_deferred {
            self.deferred = prev;
        }
        res?;
        if !fixed && (force || !last) {
            fixed |= fix_pass(self, deferred_flowing)?;
        }
        if !self.pending_defaults.is_empty() {
            for i in (0..self.pending_defaults.len()).rev() {
                let t = deep(&self.pending_defaults[i].0);
                if !t.has_free() {
                    let (_, u, made) = self.pending_defaults.swap_remove(i);
                    self.apply(env, &u, &t).map_err(|e| placed(&made, e))?;
                    fixed = true;
                }
            }
        }
        if force && let Some((a, b, _)) = self.held.iter().find(|h| !h.2) {
            bail!(
                "{a} could go to more than one member of the union {b}, and nothing has decided which"
            )
        }
        Ok(fixed)
    }

    /// Fix every cell of `t`, those nothing has decided included.
    fn fix_in(&mut self, env: &Env, t: &Type) -> Result<()> {
        loop {
            let cells = open_cells(t);
            if cells.is_empty() {
                return Ok(());
            }
            cells.iter().try_for_each(|v| self.fix(env, v))?;
            if !cells.iter().any(|v| v.is_bound()) {
                return Ok(());
            }
        }
    }

    /// The read `u` of the error the chain `chain` over `payload` holds. A
    /// payload that is a chain is extended by the raise, so the read waits
    /// until the payload is decided; a declared variable or chain-shaped
    /// struct that may be a chain leaves it unknown in its definition.
    fn chain_read(
        &mut self,
        env: &Env,
        u: &Use,
        chain: &Type,
        payload: &Type,
    ) -> Result<bool> {
        match chain_status(env, payload)? {
            ChainStatus::AmbiguousVar(v) => Err(chain_var_ambiguous(&v)),
            ChainStatus::AmbiguousStruct => Err(chain_struct_ambiguous()),
            ChainStatus::Undecided => {
                let made = self.site();
                self.chains.push((Chained::Read(u.clone(), chain.clone()), made));
                Ok(true)
            }
            ChainStatus::Always
            | ChainStatus::NeverConcrete
            | ChainStatus::NeverVar(_) => self.apply(env, u, &chain.lookup_ref(env)?),
        }
    }

    /// Hold a `?` or `$` whose operand is not decided yet: `out` takes
    /// what it leaves of the operand once that is, and `raised` the
    /// payloads of the errors a `?` takes off.
    pub fn hold_strip(&mut self, operand: Type, out: Type, raised: Option<Type>) {
        self.strips.push((operand, out, raised, self.site()))
    }

    /// What a `?` or `$` leaves of the decided operand `shape` goes to
    /// `out`, and the payloads of the errors a `?` takes off to `raised`.
    /// Where either is a variable of the scheme closing at `min`, what
    /// reaches it now is the scheme's too, as it is where no `?` stands
    /// between: each instance decides it.
    fn stripped(
        &mut self,
        env: &Env,
        shape: &Type,
        out: &Type,
        raised: &Option<Type>,
        min: u32,
    ) -> Result<()> {
        let (left, payloads) = strip(env, shape, raised.is_some())?;
        self.constrain(env, &left, out)?;
        for to in raised.iter() {
            payloads.iter().try_for_each(|p| self.constrain(env, p, to))?
        }
        if min > 0 {
            for to in [out].into_iter().chain(raised.iter()) {
                if open_cells(to).iter().any(quantified) {
                    self.quantify(to, min - 1)
                }
            }
        }
        Ok(())
    }

    /// Whether the bounds added since `mark` gave one of `parts`, a cell
    /// nothing flows into, two different upper bounds: members give an
    /// open part values, and two of them never decide one from above two
    /// ways.
    fn decided_two_ways(&self, parts: &[TVar], mark: usize) -> bool {
        parts.iter().any(|u| {
            let added = self.added[mark..]
                .iter()
                .filter(|(v, what)| matches!(what, Added::Upper) && u.same_cell(v));
            let uppers = u.cell_above();
            let uppers = &uppers[uppers.len() - added.count()..];
            !decided(u) && uppers.iter().any(|t| !strictly_identical(t, &uppers[0]))
        })
    }

    /// Place the value `a` that waited on the union `b`. A part something
    /// says the type of, from below or above, is fixed; a value whose other
    /// parts are open goes to a decided member that takes it as it stands,
    /// and the member decides them; with none they are fixed too. Whether
    /// the placement is made. `fixed` are the members decided before it.
    fn place_held(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        fixed: &[TVar],
    ) -> Result<bool> {
        let avs = open_cells(a);
        let said = |v: &TVar| {
            decided(v)
                || v.cell_above().iter().any(|u| {
                    let u = deep(u);
                    !matches!(u, Type::TVar(_) | Type::Bound(_)) && !u.is_trait_ref(env)
                })
        };
        let mut waiting = Cells::new();
        for u in avs.iter().filter(|v| !said(v)) {
            for (use_, met, _) in uses(u) {
                if !met {
                    for o in use_outs(&use_).iter() {
                        self.reach(&Type::TVar(o.clone()), &mut waiting);
                    }
                    if let Use::Select(id) | Use::Routed(id, _) = &use_
                        && *id < self.selects.len()
                    {
                        for o in self.select_cells(*id) {
                            self.reach(&Type::TVar(o), &mut waiting);
                        }
                    }
                }
            }
            self.reach(&Type::TVar(u.clone()), &mut waiting);
        }
        for v in avs.iter().filter(|v| said(v) && !waiting.has(v)) {
            self.fix(env, v)?
        }
        let (a, union) = (deep(a), deep(b));
        (self.resolving, self.placing) = (true, a.has_free());
        let parts = open_cells(&a);
        let placed = self.placing
            && self.attempting(|s| {
                let (n, mark) = (s.held.len(), s.added.len());
                s.constrain(env, &a, &union)?;
                let from_above = s.decided_two_ways(&parts, mark);
                match s.held.len() == n && !from_above {
                    true => Ok(()),
                    false => bail!("no member takes it as it stands"),
                }
            });
        (self.resolving, self.placing) = (false, false);
        avs.iter().try_for_each(|v| self.fix(env, v))?;
        if placed {
            return Ok(true);
        }
        let n = self.held.len();
        self.resolving = true;
        let r = self.constrain(env, &a, &union);
        self.resolving = false;
        r.map_err(|e| decided_before(env, e, &a, b, fixed))?;
        Ok(self.held.len() == n)
    }

    /// Leave `w` open to be fixed again once `of`, a cell being fixed, is
    /// ([`Self::after`]).
    fn follow(&mut self, of: TVar, w: &TVar) {
        debug(|| format!("'{} Again '{}", ShortName(&w.name), ShortName(&of.name)));
        if !self.after.iter().any(|(o, x)| o.same_cell(&of) && x.same_cell(w)) {
            self.after.push((of, w.clone()))
        }
    }

    /// Whether `w` was left open to be fixed again once `v` is.
    fn fixed_again_after(&self, w: &TVar, v: &TVar) -> bool {
        self.after.iter().any(|(of, x)| of.same_cell(v) && x.same_cell(w))
    }

    /// Whether `u` was left open to follow a cell that is being fixed
    /// ([`Self::after`]), other than `v` and not through it: that cell's
    /// fixing, in progress, gives `u` its type.
    fn follows_one_being_fixed(&self, u: &TVar, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 4]> =
            SmallVec::from_iter([u.cell_addr(), v.cell_addr()]);
        let mut work: SmallVec<[TVar; 2]> = SmallVec::from_iter([u.clone()]);
        while let Some(u) = work.pop() {
            for (of, w) in self.after.iter() {
                if !w.same_cell(&u) || seen.contains(&of.cell_addr()) {
                    continue;
                }
                if self.fixing.contains(&of.cell_addr()) {
                    return true;
                }
                seen.push(of.cell_addr());
                work.push(of.clone())
            }
        }
        false
    }

    /// Give `v` one type: the union of what flows into it, or, where
    /// nothing does, the narrowest of what its uses demand.
    fn fix(&mut self, env: &Env, v: &TVar) -> Result<()> {
        ensure_sufficient(|| self.fix_cell(env, v)).map_err(|e| self.placed_at(v, e))
    }

    fn fix_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        if v.is_bound()
            || v.is_rigid()
            || quantified(v)
            || !self.fixing.insert(v.cell_addr())
        {
            return Ok(());
        }
        let mut open_below: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut unmade_meet: Option<Type> = None;
        let r = self.fixed(env, v, &mut open_below, &mut unmade_meet);
        self.fixing.remove(&v.cell_addr());
        // one that holds only a cell being fixed around it is what that
        // cell becomes ([`Self::after`])
        let Some(r) = r? else { return Ok(()) };
        // a cell nothing flows into takes the type its uses demand, and
        // where an operation makes values at it (a builtin's read, a
        // handler's argument) they are of that type: a select waiting on
        // the cell routes it
        let routes =
            || uses(v).iter().any(|(u, met, _)| !met && matches!(u, Use::Routed(..)));
        if v.cell_lower().is_empty()
            && !matches!(r, Type::Bottom)
            && routes()
            && made_at(v)
        {
            self.constrain(env, &r, &Type::TVar(v.clone()))?
        }
        debug(|| {
            let cells = traced_cells(&[&Type::TVar(v.clone()), &r]);
            format!("fix '{} := {r}{cells}", ShortName(&v.name))
        });
        v.cell().write().set_binding(Some(r.clone()));
        if !matches!(r, Type::Bottom) {
            for i in 0..uses(v).len() {
                let (u, met, made) = uses(v)[i].clone();
                // XCR gemini for gemini: [bug/critical] `Solving::fix_cell` replays only
                // unmet `Use::Call` when binding a demand-fixed cell to a non-`Bottom`
                // type `r`, silently skipping unmet `Use::Element`, `Use::Method`,
                // `Use::Defaults`, `Use::Field`, `Use::Index`, `Use::With`, and
                // `Use::Write`. For `Use::Element` on `bytes`, the element cell never
                // receives `u8`, letting `let r: string = x[0]$` pass both check and
                // build and panic `FusedKernel` at runtime with a `U8` in a `String`
                // slot; for `Use::Method` and `Use::Defaults` it causes check-vs-build
                // elaboration failures (e.g. `Collection::map(z, ...)` on
                // `json::read`), and for struct-union `Use::Field` or `Abstract`
                // `Use::Index` it falsely refuses valid programs. Replay all unmet
                // non-`Select`/non-`Routed` uses against `r` in `Solving::fix_cell`
                // instead of filtering to `Use::Call` alone. probe:
                // design/review-2026-12-12/repro/t-fntyp-fix-cell-skips-uses.gx
                // (t-fntyp-01)
                // 2026-12-13 gemini: Replayed all unmet non-Select/non-Routed uses
                // against r in Solving::fix_cell; pinned in
                // lang::cr_types::bounds_fix_cell_replays_unmet_element_use_refused.
                if !met
                    && !matches!(u, Use::Select(_) | Use::Routed(..))
                    && self.apply(env, &u, &r).map_err(|e| placed(&made, e))?
                {
                    self.write(v, Kept::Met(i));
                }
            }
        } else if let Some(w) = unmade_meet {
            let ws = shallow(&w);
            if !matches!(ws, Type::Bottom | Type::Any | Type::TVar(_)) && !ws.has_free() {
                for i in 0..uses(v).len() {
                    let (u, met, made) = uses(v)[i].clone();
                    if !met
                        && matches!(
                            u,
                            Use::Field { .. } | Use::Index { .. } | Use::With { .. }
                        )
                        && self.apply(env, &u, &ws).map_err(|e| placed(&made, e))?
                    {
                        self.write(v, Kept::Met(i));
                    }
                }
            }
        }
        let fixed_from_bound = demanded(v) && !matches!(r, Type::Bottom);
        if fixed_from_bound {
            v.mark_demanded();
        }
        // a cell still open that flows into this one is decided later, by
        // its own scope: whatever decides it must fit what this one now is.
        // At ⊥ nothing decided this one, which asks nothing of the other.
        // The other holds this cell, not its type: a type is asked of it
        // only where one is asked of this one ([`Self::asked_of_above`])
        if !matches!(r, Type::Bottom) {
            let held = Type::TVar(v.clone());
            for u in open_below.iter().filter(|u| !u.is_bound() && !quantified(u)) {
                if u.level().depth() < v.level().depth()
                    && self.effective_depth(&r) > u.level().depth()
                {
                    let extruded = self.extrude(env, &r, Polarity::Neg, u.level())?;
                    self.escapes(&extruded, u.level())?;
                    self.sinks_sealed(u)?;
                }
                let Some(lower) = self.record(u, &held, false) else { continue };
                self.track(u);
                self.demanded(env, u, &r)?;
                self.one_at_every_call(u, &[])?;
                lower.iter().try_for_each(|l| self.relate(env, l, &r))?
            }
        }
        super::tvar::prove_ground_by_parts(v);
        let judged = |c: &Type| matches!(c, Type::Bound(_)) || c.is_trait_ref(env);
        let mut again: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut i = 0;
        while i < self.after.len() {
            if !self.after[i].0.same_cell(v) {
                i += 1;
                continue;
            }
            let (_, w) = self.after.swap_remove(i);
            if !w.is_bound() {
                again.push(w);
            }
        }
        again.iter().try_for_each(|w| self.fix(env, w))?;
        // a flow from a cell that was being fixed around this one was
        // left out: what that cell is now fits here, or no finite type
        // holds both
        if self.fixing.is_empty() {
            for (from, to) in std::mem::take(&mut self.cycles) {
                let (from, to) = (Type::TVar(from), Type::TVar(to));
                self.constrain(env, &deep(&from), &deep(&to)).map_err(|_| infinite())?
            }
        }
        if v.cell_above().iter().any(judged) {
            self.judged.push(v.clone())
        }
        Ok(())
    }

    /// Whether something is asked of the type of `v`: it flows into a
    /// type, or into a cell that is not its own twin at a shallower level
    /// ([`Self::extrude`]). A twin is `v` seen from there, asked what `v`
    /// is asked, and a cell wanted as nothing (an instance at ⊥) is asked
    /// nothing.
    fn type_asked(&self, v: &TVar) -> bool {
        let mut work: SmallVec<[TVar; 2]> = SmallVec::from_iter([v.clone()]);
        while let Some(v) = work.pop() {
            let twin = |u: &TVar| {
                let depth = u.level().depth();
                [Polarity::Pos, Polarity::Inv].into_iter().any(|pol| {
                    self.twins
                        .get(&(v.cell_addr(), pol, depth))
                        .is_some_and(|(_, _, n)| n.same_cell(u))
                })
            };
            for c in v.cell_above().iter() {
                match c {
                    Type::Bound(_) | Type::Bottom => (),
                    Type::TVar(u) if twin(u) => work.push(u.clone()),
                    _ => return true,
                }
            }
        }
        false
    }

    /// Each predicate the fixed cell `v` carries holds of what it was
    /// fixed to.
    fn judge_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        // a ground cell under the binding keeps the verdict it was
        // judged once
        let Some(t) = v.binding().map(|t| shallow(&t)) else { return Ok(()) };
        // an operation that reads a type to know what to make (a parse,
        // a typed read) needs one where its value is made, or where
        // something was asked of the type: nothing decided this
        let made = known(v, |k| k.made);
        if !self.deriving
            && !self.unifying
            && matches!(t, Type::Bottom)
            && (made || self.type_asked(v))
            && reads_type(v)
        {
            let role = self.call_role_of(v);
            refuse_bottom_type_directed_with_role(v, made, role.as_ref())?;
        }
        let above = v.cell_above();
        let check_single_trait = demanded(v)
            || !v
                .cell_lower()
                .iter()
                .any(|l| !matches!(l, Type::TVar(_)) && !l.has_free());
        if self.hold_inner(env, &v.name, &above, &t, check_single_trait).is_err() {
            // a refusal names the type copied out of its cells
            self.hold_inner(env, &v.name, &above, &deep(&t), check_single_trait)?
        }
        Ok(())
    }

    /// Each predicate a fixed cell carries holds of what the cell was
    /// fixed to.
    fn judge(&mut self, env: &Env) -> Result<()> {
        for v in std::mem::take(&mut self.judged) {
            self.judge_cell(env, &v).map_err(|e| self.placed_at(&v, e))?
        }
        for asked in std::mem::take(&mut self.asked) {
            let Asked(t, predicates, name) = &*asked;
            self.hold(env, name, predicates, &deep(t))?
        }
        if self.deriving {
            self.compared.clear();
            self.compared_kinds.clear();
        } else {
            let number = Type::Primitive(Typ::number());
            for Comparison { a, b, ordered, made } in std::mem::take(&mut self.compared) {
                let (a, b) = (deep(&a), deep(&b));
                // numbers of two types have an order, and are never equal
                if ordered && number.contains(env, &a)? && number.contains(env, &b)? {
                    continue;
                }
                if !a.contains(env, &b)? && !b.contains(env, &a)? {
                    return Err(placed(&made, incomparable(&a, &b, ordered)));
                }
            }
            for Comparison { a, b, ordered, made } in
                std::mem::take(&mut self.compared_kinds)
            {
                let (da, db) = (deep(&a), deep(&b));
                if kinds_apart(env, &da, &db)? {
                    return Err(placed(&made, incomparable(&da, &db, ordered)));
                }
            }
        }
        Ok(())
    }

    /// Judge the comparisons whose operands are made of a definition's
    /// declared variables and nothing undecided, while its body is
    /// checked: what its signature says of them holds at every instance.
    fn judge_declared(&mut self, env: &Env) -> Result<()> {
        let number = Type::Primitive(Typ::number());
        for c in std::mem::take(&mut self.compared) {
            let (a, b) = (deep(&c.a), deep(&c.b));
            if !(a.has_rigid() || b.has_rigid()) || a.has_free() || b.has_free() {
                self.compared.push(c);
                continue;
            }
            let numbers =
                c.ordered && self.probe(env, &a, &number) && self.probe(env, &b, &number);
            if !numbers && !self.probe(env, &a, &b) && !self.probe(env, &b, &a) {
                return Err(placed(&c.made, incomparable(&a, &b, c.ordered)));
            }
        }
        Ok(())
    }

    /// Whether `t` is a type a definition being checked makes of its
    /// declared variables: it holds them under a constructor, and nothing
    /// undecided.
    fn of_declared(&self, t: &Type) -> bool {
        !self.sealed
            && self.attempts == 0
            && !matches!(t, Type::TVar(_))
            && t.has_rigid()
            && !t.has_free()
            && t.first_open(&|v| v.is_rigid() && !v.declared_here()).is_none()
    }

    /// The predicate `b` holds of `t` ([`Self::of_declared`]) as the
    /// bounds of the variables in it say: a body asks no more of them than
    /// its signature declares.
    fn hold_declared(&self, env: &Env, t: &Type, b: &Type) -> Result<()> {
        self.hold_declared_in(env, t, b, None)
    }

    fn hold_declared_in(
        &self,
        env: &Env,
        t: &Type,
        b: &Type,
        only: Option<&Cells>,
    ) -> Result<()> {
        let check_var = |v: &TVar| -> Result<()> {
            if let Some(declared) = only
                && !declared.has(v)
            {
                return Ok(());
            }
            if !v.conjunct_implies(env, b)? {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let name = ShortName(&name);
                match self.sealed {
                    true => bail!(
                        "the implementation requires '{name}: {b}, which the signature \
                         does not declare"
                    ),
                    false => bail!(
                        "the body needs '{name} within {b}, which the signature does \
                         not declare: add {b} to the bound of '{name}"
                    ),
                }
            }
            Ok(())
        };
        if let Type::Bound(
            bound @ (Bound::Ordered | Bound::Discernible | Bound::Data | Bound::Concrete),
        ) = b
        {
            let mut reached = SmallVec::new();
            compared_vars(env, t, *bound, true, &mut reached);
            for v in reached.iter() {
                check_var(v)?;
            }
        } else if is_predicate(env, b)
            && let Type::TVar(v) = &stands_for(env, t)?
            && v.is_rigid()
        {
            check_var(v)?;
        }
        if t.has_free() {
            return Ok(());
        }
        if b.is_trait_ref(env) {
            return match b.contains(env, t)? {
                true => Ok(()),
                false => Err(Type::bound_refusal(env, b, t, &mut Vec::new())
                    .unwrap_or_else(|| {
                        anyhow!(
                            "the body needs {t} to implement {b}, which the bounds of \
                             the signature's variables do not say"
                        )
                    })),
            };
        }
        match super::holds::holds_sealed(env, b, t)? {
            true => Ok(()),
            false => bail!(
                "the body needs {t} to be {b}, which the bounds of the signature's \
                 variables do not say"
            ),
        }
    }

    /// Each predicate among `bounds` holds of the decided type `t`, which
    /// the variable `name` stands for. Nothing is of every kind, and a
    /// variable is of the kinds its own bound says, which the relation
    /// held it to.
    fn hold(&self, env: &Env, name: &ArcStr, bounds: &[Type], t: &Type) -> Result<()> {
        self.hold_inner(env, name, bounds, t, true)
    }

    fn hold_inner(
        &self,
        env: &Env,
        name: &ArcStr,
        bounds: &[Type],
        t: &Type,
        check_single_trait: bool,
    ) -> Result<()> {
        if matches!(t, Type::Bottom) {
            return Ok(());
        }
        if let Type::TVar(r) = t {
            if !r.is_rigid() {
                return Ok(());
            }
            let needs: SmallVec<[Type; 2]> =
                bounds.iter().filter(|p| is_predicate(env, p)).cloned().collect();
            if needs.is_empty() {
                return Ok(());
            }
            if let Some(lacks) = r.undeclared_needs(env, &needs)? {
                bail!("{lacks}");
            }
            if !r.declared_here() {
                for p in needs.iter() {
                    if !r.conjunct_implies(env, p)? {
                        let rname = r.declared_name().unwrap_or_else(|| r.name.clone());
                        let rname = ShortName(&rname);
                        match self.sealed {
                            true => bail!(
                                "the implementation requires '{rname}: {p}, which the \
                                 signature does not declare"
                            ),
                            false => bail!(
                                "the body needs '{rname} within {p}, which the \
                                 signature does not declare: add {p} to the bound of \
                                 '{rname}"
                            ),
                        }
                    }
                }
            }
            return Ok(());
        }
        let named = |what: &Type| match name.starts_with('_') {
            true => format_compact!("{what}"),
            false => format_compact!("'{name}: {what}"),
        };
        let union = match t {
            Type::Set(_) => true,
            Type::Primitive(p) => p.len() > 1,
            _ => false,
        };
        for p in bounds.iter() {
            // XCR gemini for gemini: [bug/high] `Solving::hold` gates trait-bound
            // checking on `union && p.is_trait_ref(env)`, skipping trait verification
            // for every non-union demand-fixed cell because single types never arrived
            // via `Solving::arrive`. Separately, `Solving::fixed` (when resolving to a
            // rigid variable) and `Solving::generalize` (`Left::Asked`) filter
            // predicates with `matches!(c, Type::Bound(_))` and omit trait refs. As a
            // result, calling `Collection::len(z)` on a `str::parse` cell fixed to
            // `string` passes `--check` and fails `--expand`, and calling a
            // trait-bounded function that does not invoke a method passes both
            // `--check` and `--expand` on a non-implementing type. Remove the `union
            // &&` guard in `Solving::hold` so trait refs are checked on all decided
            // types, and include `c.is_trait_ref(env)` in the predicate filters of
            // `Solving::fixed` and `Solving::generalize`. probe:
            // design/review-2026-12-12/repro/t-bounds-c-trait-bound-dropped.gx
            // (t-bounds-c-07)
            // 2026-12-13 gemini: Checked trait bounds in Solving::hold_inner on
            // non-union demand-fixed cells (and ran Module::compile_inner check.end
            // under self.loaded.env) and included is_trait_ref in Solving::fixed and
            // Solving::generalize; pinned in
            // lang::cr_types::{bounds_hold_checks_trait_bound_on_non_union_demand_fixed_cell_refused,
            // bounds_hold_checks_non_ctor_trait_bound_on_demand_fixed_cell_refused}.
            match p {
                Type::Ref(_) if p.is_trait_ref(env) && (union || check_single_trait) => {
                    if union
                        && let Some(e) = Type::bound_refusal(env, p, t, &mut Vec::new())
                    {
                        return Err(e);
                    }
                    if !p.contains(env, t)? {
                        return Err(Type::bound_refusal(env, p, t, &mut Vec::new())
                            .unwrap_or_else(|| anyhow!("{t} does not implement {p}")));
                    }
                }
                Type::Bound(Bound::Ordered | Bound::Discernible) => {
                    let ordered = matches!(p, Type::Bound(Bound::Ordered));
                    if let Some(why) = t.indiscernible(env, Open::Benign, ordered) {
                        return Err(t.not_discernible(p, name, &why));
                    }
                }
                Type::Bound(Bound::Data) if !p.contains(env, t)? => {
                    return Err(t
                        .not_data(env, &[], [t, t])
                        .unwrap_or_else(|| t.no_data()));
                }
                Type::Bound(b @ (Bound::JsonData | Bound::TomlData)) => {
                    let format = match b {
                        Bound::JsonData => "JSON",
                        _ => "TOML",
                    };
                    if let Some(why) = t.text_refusal(env) {
                        let (what, why) = why.told(format, t);
                        bail!("{} refuses {what}: {why}", named(p))
                    }
                    let written = bounds.contains(&Type::Bound(Bound::Data));
                    if *b == Bound::TomlData
                        && written
                        && let Some(why) = t.toml_write_refusal(env)
                    {
                        bail!("{} refuses {t}: {why}", named(p))
                    }
                }
                Type::Bound(Bound::Concrete) => {
                    if let Some(why) = t.map_key_failure(env, Open::Benign) {
                        return Err(why.as_map_key());
                    }
                    if !t.data_holds(env) {
                        return Err(t
                            .not_data(env, &[], [t, t])
                            .unwrap_or_else(|| t.no_data()));
                    }
                    if !t.concrete_holds(env) {
                        bail!(
                            "the type {t} must be fully known here, an operation reads it \
                             to know what to make, and nothing decides a part of it: \
                             annotate it"
                        )
                    }
                }
                Type::Bound(Bound::Function) if !p.contains(env, t)? => {
                    let why = match t {
                        Type::Fn(ft) if ft.vargs.is_some() => {
                            "it has a variadic argument"
                        }
                        Type::Fn(_) => "it has a defaulted label",
                        _ => bail!("{t} must be {p} here: it is no function"),
                    };
                    bail!(
                        "{t} must be {p} here: {why}, and a function passed here is \
                         called with every argument and no other; wrap it in a lambda \
                         that calls it"
                    )
                }
                Type::Bound(_) if !p.contains(env, t)? => bail!("{t} must be {p} here"),
                _ => (),
            }
        }
        Ok(())
    }

    /// The operands of a comparison: one's type holds the other's, or,
    /// for an ordering, both are numbers; judged once both are decided, by
    /// each instance where a generic definition's variables decide them.
    pub fn compare(&mut self, a: Type, b: Type, ordered: bool) {
        let made = self.site();
        self.compared.push(Comparison { a, b, ordered, made })
    }

    /// Whether a sibling flowing into `v` constrains another cell flowing into `v`:
    /// a generic call's copied formal (`copied`), a single-type cell (`Singleton`),
    /// or a comparison's join cell (`Ordered` / `Discernible` with both compared
    /// operands in its lower bounds). Any other cell is a join whose sibling lower
    /// bounds never narrow its other feeders.
    fn constrains_by_siblings(&self, v: &TVar) -> bool {
        if copied_formal(v) || singleton(v) {
            return true;
        }
        if !v
            .cell_above()
            .iter()
            .any(|b| matches!(b, Type::Bound(Bound::Ordered | Bound::Discernible)))
        {
            return false;
        }
        let lowers = v.cell_lower();
        let fed = feeders(v);
        let matches_type = |l: &Type, t: &Type| {
            let l = shallow(l);
            one_node(&l, t) || union_identical(&l, t)
        };
        let has = |t: &Type| {
            let t = shallow(t);
            lowers.iter().any(|l| matches_type(l, &t))
                || fed.iter().any(|f| matches_type(&Type::TVar(f.clone()), &t))
        };
        self.compared.iter().any(|c| has(&c.a) && has(&c.b))
    }

    /// Enforce every predicate on `v` (and walked `predicates`) against the
    /// rigid declared variable `w` that `v` resolved to.
    fn check_rigid_demand(
        &mut self,
        env: &Env,
        v: &TVar,
        w: &TVar,
        predicates: &[Type],
    ) -> Result<()> {
        let mut needs: SmallVec<[Type; 2]> =
            v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
        for p in predicates.iter().filter(|c| is_predicate(env, c)) {
            if !needs.iter().any(|n| strictly_identical(n, p)) {
                needs.push(p.clone());
            }
        }
        if needs.is_empty() {
            return Ok(());
        }
        match w.undeclared_needs(env, &needs)? {
            Some(lacks) => bail!("{lacks}"),
            None if w.declared_here() => Ok(()),
            None => {
                for p in needs.iter() {
                    self.constrain(env, &Type::TVar(w.clone()), p)?;
                }
                Ok(())
            }
        }
    }

    fn fixed(
        &mut self,
        env: &Env,
        v: &TVar,
        open_below: &mut SmallVec<[TVar; 2]>,
        unmade_meet: &mut Option<Type>,
    ) -> Result<Option<Type>> {
        // a cell nothing has decided may stay open inside a bound: a
        // holder that shares it can still decide it
        let mut flows: SmallVec<[Type; 4]> = SmallVec::new();
        let mut around: Option<TVar> = None;
        let fed = feeders(v).into_iter().filter(|u| !quantified(u)).map(Type::TVar);
        for l in v.cell_lower().into_iter().chain(fed) {
            match self.settled(env, &l)? {
                Some(Type::Bottom) => (),
                Some(t) => flows.push(t),
                None => {
                    // a cell being fixed around this one flows into it:
                    // the two are one type, and what flows into that
                    // cell flows on into this one
                    if let Type::TVar(u) = &shallow(&l)
                        && !u.same_cell(v)
                        && self.fixing.contains(&u.cell_addr())
                    {
                        let mut seen = SmallVec::from_iter([v.cell_addr()]);
                        for t in flowing(u, &mut seen) {
                            match self.settled(env, &t)? {
                                None | Some(Type::Bottom) => (),
                                Some(t) => flows.push(t),
                            }
                        }
                        self.cycles.push((u.clone(), v.clone()));
                        around.get_or_insert_with(|| u.clone());
                    } else if let Some(u) = open(&shallow(&l)) {
                        open_below.push(u.clone())
                    }
                }
            }
        }
        let single = singleton(v);
        let t = match &flows[..] {
            [] if single && !made_at(v) => Type::Bottom,
            [] if !made_at(v) => {
                if around.is_none() {
                    let w = self.check_unmade_empty(env, v)?;
                    if !matches!(w, Type::Bottom) {
                        *unmade_meet = Some(w);
                    }
                }
                Type::Bottom
            }
            [] => {
                let says = |env: &Env, u: &Type| {
                    !matches!(u, Type::TVar(_) | Type::Bound(_)) && !u.is_trait_ref(env)
                };
                let mut demands: SmallVec<[Type; 4]> = SmallVec::new();
                // the variables of a definition it is demanded as
                let mut variables: SmallVec<[TVar; 2]> = SmallVec::new();
                // predicates (`Bound` / trait) on `v` or any downstream cell walked
                // through `above_work`
                let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
                // walk through downstream join cells rather than forcing them
                // to fix at sibling lower bounds: only their own upper bounds
                // (or constraining cells they flow into) demand a type of `v`
                let mut seen_above: LPooled<AHashSet<usize>> = LPooled::take();
                seen_above.insert(v.cell_addr());
                let mut above_work: SmallVec<[Type; 4]> =
                    v.cell_above().into_iter().collect();
                let mut idx = 0;
                while idx < above_work.len() {
                    let u = above_work[idx].clone();
                    idx += 1;
                    if let Type::TVar(c) = &u
                        && !c.is_bound()
                        && !c.is_rigid()
                        && !quantified(c)
                        && (!self.constrains_by_siblings(c)
                            || (self.fixing.contains(&c.cell_addr()) && !singleton(c)))
                    {
                        if seen_above.insert(c.cell_addr()) {
                            above_work.extend(c.cell_above());
                        }
                        continue;
                    }
                    let held = matches!(&u, Type::TVar(_));
                    if held {
                        for w in open_cells(&u) {
                            self.fix(env, &w)?
                        }
                    } else {
                        for w in open_cells(&u) {
                            if decided(&w) || made_at(&w) {
                                self.fix(env, &w)?
                            }
                        }
                    }
                    // the demand's head; the cells under it are fixed, and
                    // stand for their types without being copied out
                    let u = shallow(&u);
                    // one left to be fixed again after this cell holds
                    // nothing else: it asks what a cell fixed at bottom does
                    let u = match &u {
                        Type::TVar(w) if self.fixed_again_after(w, v) => Type::Bottom,
                        _ => u,
                    };
                    if let Type::TVar(w) = &u
                        && (w.is_rigid() || quantified(w))
                        && !variables.iter().any(|x| x.same_cell(w))
                    {
                        variables.push(w.clone())
                    }
                    // a cell fixed at bottom asks nothing of a value an
                    // operation makes: the value is not bottom, and the
                    // cell holds it ([`Self::held_below`])
                    if is_predicate(env, &u) {
                        if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                            predicates.push(u);
                        }
                    } else if says(env, &u) && !(held && matches!(u, Type::Bottom)) {
                        demands.push(u)
                    }
                }
                self.write(v, Kept::Demanded);
                let mut q_gates: SmallVec<[super::tvar::RigidGate; 2]> = SmallVec::new();
                if demands.len() > 1 {
                    for d in demands.iter() {
                        let mut cells = SmallVec::new();
                        cells_of(d, false, &mut cells);
                        for c in cells {
                            if quantified(&c) {
                                q_gates.push(c.open_rigid());
                            }
                        }
                    }
                }
                // XCR gemini for gemini: [bug/critical] In `Solving::fixed`, both
                // error-recovery arms of `match self.meet(env, &demands)` silently
                // discard unsatisfiable upper bounds on demand-fixed cells: the `Err(_)
                // => self.meet(env, &written)` arm drops cell-derived (`held`) upper
                // bounds when they conflict with directly written demands, and the
                // `Err(_) if copied(v) => Type::Bottom` arm turns conflicting upper
                // bounds on a copied cell into `Bottom`, which is then ignored when
                // fixing its upstream `made_at` feeder. This makes checking
                // order-dependent and unsound, letting an `i64` from `str::parse` flow
                // into a `string` or `f64` slot and aborting the JIT runtime
                // (`graphix_arcstr_clone: null ArcStr`) or causing Interp/JIT value
                // divergence. Propagate `Solving::meet` errors instead of dropping
                // conflicting `held` demands or returning `Type::Bottom` for
                // `copied(v)` on `made_at` cells (or re-verify `t <= u` against all
                // upper bounds including `held` cells). probe:
                // design/review-2026-12-12/repro/t-bounds-c-fixed-meet-fallback-unsound.gx
                // (t-bounds-c-05)
                // 2026-12-13 gemini: Propagated Solving::meet errors in Solving::fixed
                // instead of dropping conflicting held demands or turning conflicting
                // copied demands into Bottom; pinned in
                // lang::cr_types::bounds_fixed_propagates_conflicting_held_meet_error_refused.
                let t = match self.meet(env, &demands) {
                    Ok(t) => t,
                    Err(e) => {
                        let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
                        for u in demands.iter() {
                            if !undecided_member(env, u)? {
                                asked.push(u.clone())
                            }
                        }
                        if asked.len() == demands.len() {
                            return Err(e);
                        }
                        self.meet(env, &asked)?
                    }
                };
                drop(q_gates);
                let t = within_no_error(env, t, &predicates)?;
                // a value a type-directed operation makes takes its type
                // from what is asked of it, never from a sibling's: one
                // nothing asks of is decided by nothing
                let unasked = made_by_type(v) && !self.asked_of_above(env, v);
                let t = match unasked {
                    true => Type::Bottom,
                    false => t,
                };
                // a declared variable's own bounds hold what else is asked
                // of the cell: nothing is asked of it but the variable
                let as_declared = match &variables[..] {
                    [w] if w.is_rigid() && !matches!(t, Type::Bottom) => {
                        let mut holds = false;
                        for c in w.cell_above().iter() {
                            holds = holds || c.implies(env, &t)?
                        }
                        holds
                    }
                    _ => false,
                };
                // XCR gemini for gemini: [bug/critical] In `Solving::fixed`, rigid and
                // quantified upper bounds are collected into `variables` while concrete
                // demands go into `demands`, and when `demands` meets to a non-`Bottom`
                // type `t` that is not implied by a single rigid variable's own bound
                // (or when multiple variables are present), the final `false => t` arm
                // returns `t` and silently discards every constraint `v <= w` in
                // `variables`. A `made_at` cell such as `str::parse("1")$` with both
                // `let _: i64 = z` and return type `'a` therefore fixes to `i64`
                // without checking `i64 <= 'a`, giving an arbitrary type coercion that
                // passes `--check` and `--expand` and panics `FusedKernel` at runtime
                // with an `I64(1)` in a `String` slot. Whenever `Solving::fixed`
                // resolves a cell to a non-`Bottom` type `t`, verify `t <= w` via
                // `Solving::constrain` for every `w` in `variables` rather than
                // discarding `variables`. probe:
                // design/review-2026-12-12/repro/t-bounds-c-fixed-drops-rigid-var.gx
                // (t-bounds-c-04)
                // 2026-12-13 gemini: Verified t <= w via Solving::constrain for every
                // rigid/quantified w in variables in Solving::fixed; pinned in
                // lang::cr_types::bounds_fixed_verifies_rigid_upper_bounds_refused.
                let t = match takes(&t, v) {
                    true => Type::Bottom,
                    // demanded as one variable of a definition and as
                    // nothing else, it is that variable: each instance
                    // gives it its type
                    false
                        if !unasked
                            && variables.len() == 1
                            && (matches!(t, Type::Bottom) || as_declared) =>
                    {
                        let w = variables.swap_remove(0);
                        Type::TVar(w)
                    }
                    // nothing is asked of it: it holds what the cells that
                    // flow into it become
                    false
                        if !unasked
                            && matches!(t, Type::Bottom)
                            && demands.is_empty()
                            && variables.is_empty() =>
                    {
                        self.held_below(env, v)?
                    }
                    false => {
                        if !matches!(t, Type::Bottom) {
                            for w in &variables {
                                let _gate = (!w.is_rigid()).then(|| w.open_rigid());
                                self.constrain(env, &t, &Type::TVar(w.clone()))?;
                            }
                        }
                        t
                    }
                };
                if let Type::TVar(w) = &shallow(&t)
                    && w.is_rigid()
                {
                    self.check_rigid_demand(env, v, w, &predicates)?;
                }
                // where a cell above requires a single type (`Singleton`), a
                // multi-type bound such as `Number` alone does not decide a
                // type-directed read
                let t = if made_by_type(v)
                    && !matches!(t, Type::Bottom)
                    && !matches!(&t, Type::TVar(r) if r.is_rigid())
                    && !one_type(env, &t)?
                    && self.singleton_above(v)
                {
                    Type::Bottom
                } else {
                    t
                };
                // walking upper bounds may have fixed a cell in `open_below`:
                // a newly settled lower bound takes precedence over an empty
                // demand decision
                let mut newly: SmallVec<[Type; 2]> = SmallVec::new();
                for u in open_below.iter() {
                    if u.is_bound()
                        && let Some(s) = self.settled(env, &Type::TVar(u.clone()))?
                        && !matches!(s, Type::Bottom)
                    {
                        newly.push(s);
                    }
                }
                match &newly[..] {
                    [] => t,
                    [one] => one.clone(),
                    many => join_flows(env, many)?,
                }
            }
            [one] => one.clone(),
            many => join_flows(env, many)?,
        };
        // nothing decided it, and a cell being fixed around it flows into
        // it: it is fixed again once that cell is
        if matches!(t, Type::Bottom)
            && let Some(u) = around
        {
            self.follow(u, v);
            return Ok(None);
        }
        let one = one_type(env, &t)?;
        if single && !matches!(t, Type::Bottom) && !one {
            // a declared variable is one type where its signature says so
            match &t {
                Type::TVar(r) if r.is_rigid() => {
                    self.constrain(env, &t, &Type::Bound(Bound::Singleton))?
                }
                Type::TVar(r) if quantified(r) => {
                    let mut ok = false;
                    for own in r.cell_above().iter() {
                        if own.implies(env, &Type::Bound(Bound::Singleton))? {
                            ok = true;
                            break;
                        }
                    }
                    if !ok {
                        not_one(env, &t)?
                    }
                }
                _ => not_one(env, &t)?,
            }
        }
        Ok(Some(t))
    }

    /// Validate that an unmade empty cell's written upper bounds have a
    /// non-empty compatible meet and (outside instance derivation) that at
    /// least one member of that meet satisfies its predicates.
    fn check_unmade_empty(&mut self, env: &Env, v: &TVar) -> Result<Type> {
        let says = |env: &Env, u: &Type| {
            !matches!(u, Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any)
                && !u.is_trait_ref(env)
        };
        let mut written: SmallVec<[Type; 4]> = SmallVec::new();
        let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen_above: LPooled<AHashSet<usize>> = LPooled::take();
        seen_above.insert(v.cell_addr());
        let mut above_work: SmallVec<[Type; 4]> = v.cell_above().into_iter().collect();
        let mut idx = 0;
        while idx < above_work.len() {
            let u = above_work[idx].clone();
            idx += 1;
            if is_predicate(env, &u) {
                if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                    predicates.push(u);
                }
            } else if let Type::TVar(c) = &u {
                if copied(c) {
                    for b in c.cell_above() {
                        if says(env, &b) && !matches!(b, Type::Bottom | Type::Any) {
                            written.push(b);
                        }
                    }
                }
                if c.binding().is_none_or(|b| matches!(b, Type::Bottom))
                    && !c.is_rigid()
                    && !quantified(c)
                    && !reads_type(c)
                    && !singleton(c)
                    && seen_above.insert(c.cell_addr())
                {
                    above_work.extend(c.cell_above());
                }
            } else if says(env, &u) {
                written.push(u);
            }
        }
        if written.is_empty() {
            return Ok(Type::Bottom);
        }
        let mut q_gates: SmallVec<[super::tvar::RigidGate; 2]> = SmallVec::new();
        if written.len() > 1 {
            for d in written.iter() {
                let mut cells = SmallVec::new();
                cells_of(d, false, &mut cells);
                for c in cells {
                    if quantified(&c) {
                        q_gates.push(c.open_rigid());
                    }
                }
            }
        }
        let has_quantified = |u: &Type| {
            let mut cells = SmallVec::new();
            cells_of(u, true, &mut cells);
            cells.iter().any(quantified)
        };
        let w = match self
            .meet(env, &written)
            .or_else(|_| self.meet_compatible(env, &written))
        {
            Ok(t) => t,
            Err(_) if copied(v) => Type::Bottom,
            Err(e) => {
                let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
                for u in written.iter() {
                    if !undecided_member(env, u)? && !has_quantified(u) {
                        asked.push(u.clone());
                    }
                }
                if asked.len() == written.len() {
                    return Err(e);
                }
                self.meet(env, &asked).or_else(|_| self.meet_compatible(env, &asked))?
            }
        };
        drop(q_gates);
        if self.deriving || matches!(w, Type::Bottom) {
            return Ok(w);
        }
        let is_copied = copied(v);
        predicates.retain(|p| match p {
            Type::Bound(Bound::NoError | Bound::Concrete | Bound::Function) => false,
            p if is_copied && p.is_trait_ref(env) => false,
            _ => true,
        });
        if predicates.is_empty() {
            return Ok(w);
        }
        let w_deep = deep(&w);
        let members = flatten_members(env, &w_deep)?;
        if members.is_empty() {
            return Ok(w);
        }
        for m in members.iter() {
            let mut ok = self.hold(env, &v.name, &predicates, m).is_ok();
            if ok && !m.has_unbound() {
                for tr in predicates.iter().filter(|p| p.is_trait_ref(env)) {
                    if !tr.contains(env, m)? {
                        ok = false;
                        break;
                    }
                }
            }
            if ok {
                return Ok(w);
            }
        }
        self.hold(env, &v.name, &predicates, &w_deep)?;
        for tr in predicates.iter().filter(|p| p.is_trait_ref(env)) {
            if let Some(e) = Type::bound_refusal(env, tr, &w_deep, &mut Vec::new()) {
                return Err(e);
            }
        }
        Ok(w)
    }

    /// The type of the type-directed cell `v`, which nothing has flowed into
    /// and nothing is asked of, from the cells that flow into it: each open
    /// one of its level is fixed by what is asked of that one, and `v` holds
    /// what they became, as it holds one fixed so before it.
    fn held_below(&mut self, env: &Env, v: &TVar) -> Result<Type> {
        let mut below: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut held: SmallVec<[Type; 2]> = SmallVec::new();
        let fed = feeders(v).into_iter().map(Type::TVar);
        for l in v.cell_lower().into_iter().chain(fed) {
            match (&l, &shallow(&l)) {
                (_, Type::TVar(u)) => {
                    if !u.same_cell(v)
                        && !quantified(u)
                        && !u.is_rigid()
                        && (u.level().depth() == v.level().depth()
                            || (!v.level().is_generic()
                                && u.level().depth() >= self.fixing_min
                                && u.level().depth() < v.level().depth()))
                        && !below.iter().any(|b| b.same_cell(u))
                    {
                        below.push(u.clone())
                    }
                }
                (Type::TVar(u), t) if demanded(u) && !matches!(t, Type::Bottom) => {
                    held.push(t.clone())
                }
                _ => (),
            }
        }
        let (around, apart): (SmallVec<[TVar; 2]>, SmallVec<[TVar; 2]>) =
            below.into_iter().partition(|u| self.fixing.contains(&u.cell_addr()));
        if let ([one], []) = (&around[..], &apart[..])
            && held.is_empty()
        {
            return Ok(Type::TVar(one.clone()));
        }
        for u in apart.iter() {
            self.fix(env, u)?;
            let t = shallow(&Type::TVar(u.clone()));
            if !matches!(t, Type::Bottom | Type::TVar(_)) {
                held.push(t)
            }
        }
        // the one cell below it was left open to follow a cell being
        // fixed: no type is known for it yet, and `v` follows it
        if let ([], [one]) = (&around[..], &apart[..])
            && held.is_empty()
            && !one.is_bound()
            && self.follows_one_being_fixed(one, v)
        {
            return Ok(Type::TVar(one.clone()));
        }
        Ok(match &mut held[..] {
            [] => Type::Bottom,
            [one] => std::mem::take(one),
            many => join(env, many)?,
        })
    }

    /// What a lower bound `l` says once the cells in it are fixed: nothing
    /// for a cell nothing flows into that is not fixed yet (it is fixed
    /// from above, later); one fixed by what is asked of it holds that.
    fn settled(&mut self, env: &Env, l: &Type) -> Result<Option<Type>> {
        if let Type::TVar(u) = l
            && demanded(u)
            && !u.is_bound()
            && !quantified(u)
        {
            return Ok(None);
        }
        let l = shallow(l);
        Ok(match open(&l) {
            Some(u) if quantified(u) => Some(l),
            Some(u) if !decided(u) => None,
            Some(u) => {
                self.fix(env, u)?;
                u.binding()
            }
            None => {
                for u in open_cells(&l) {
                    if self.fixing.contains(&u.cell_addr()) {
                        bail!("infinite type: a variable holds itself in {l}")
                    }
                    if decided(&u) && !self.deferred.contains(&u.cell_addr()) {
                        self.fix(env, &u)?
                    }
                }
                // the cells fixed stand for their types where they are
                Some(l)
            }
        })
    }

    /// Whether a type is asked of the cell `v`, read up through the cells
    /// it flows into and never from what else flows into those.
    fn asked_of_above(&self, env: &Env, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            for u in w.cell_above() {
                // a cell is read by what is demanded of it, whatever has
                // decided it since
                match &u {
                    // each instance gives a definition's variable its type
                    Type::TVar(c) if c.is_rigid() || quantified(&c) => return true,
                    Type::TVar(c) => {
                        if !seen.contains(&c.cell_addr()) {
                            seen.push(c.cell_addr());
                            work.push(c.clone())
                        }
                    }
                    Type::Bound(_) => (),
                    u if u.is_trait_ref(env) => (),
                    _ => return true,
                }
            }
        }
        false
    }

    /// Whether `v` or any cell it flows into requires a single type (`Singleton`).
    fn singleton_above(&self, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            if singleton(&w) {
                return true;
            }
            for u in w.cell_above().iter() {
                if let Type::TVar(c) = u
                    && !seen.contains(&c.cell_addr())
                {
                    seen.push(c.cell_addr());
                    work.push(c.clone());
                }
            }
        }
        // A cell at a deeper level (e.g. a quantified arithmetic cell copied
        // into this instance) keeps `v` in its `lower` / `from` rather than
        // itself in `v.above`.
        let mut expanded = true;
        while expanded {
            expanded = false;
            for c in self.cells.iter() {
                let addr = c.cell_addr();
                if seen.contains(&addr) {
                    continue;
                }
                let holds = c.cell_lower().iter().any(|l| match &shallow(l) {
                    Type::TVar(u) => seen.contains(&u.cell_addr()),
                    _ => false,
                }) || known(c, |k| {
                    k.from.iter().any(|u| seen.contains(&u.cell_addr()))
                });
                if holds {
                    if singleton(c) {
                        return true;
                    }
                    seen.push(addr);
                    expanded = true;
                }
            }
        }
        false
    }

    /// The one of `ts` every other holds; nothing demanded is bottom.
    fn meet(&mut self, env: &Env, ts: &[Type]) -> Result<Type> {
        if ts.is_empty() {
            return Ok(Type::Bottom);
        }
        fn holds_bottom(t: &Type) -> bool {
            fn go(t: &Type, seen: &mut AHashSet<usize>) -> bool {
                ensure_sufficient(|| {
                    let s = shallow(t);
                    if matches!(s, Type::Bottom) {
                        return true;
                    }
                    if let Some(a) = node_addr(&s)
                        && !seen.insert(a)
                    {
                        return false;
                    }
                    let mut hit = false;
                    let _ = s.try_for_each_child::<()>(&mut |c| {
                        if go(c, seen) {
                            hit = true;
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    });
                    hit
                })
            }
            go(t, &mut LPooled::take())
        }
        // Try fully-decided candidates first so e.g. `i64` matches `['b, null]`
        // and decides `'b := i64` rather than letting `['b, null]` fail first.
        for t in ts.iter().filter(|t| !t.has_free()) {
            if self.attempting(|s| ts.iter().try_for_each(|o| s.constrain(env, t, o))) {
                return Ok(t.clone());
            }
        }
        // a name is the union or the primitives it stands for
        let stood: SmallVec<[Type; 4]> =
            ts.iter().map(|t| stands_for(env, t)).collect::<Result<_>>()?;
        let has_non_bottom = ts.iter().any(|o| !holds_bottom(o));
        // the members of a union that every other bound holds meet them all
        for t in stood.iter() {
            let Type::Set(ms) = t else { continue };
            // XCR gemini for gemini: [bug/high] In `Solving::fixed`, open cells inside
            // upper bounds are fixed before `Solving::meet` runs, so a demand like
            // `['b, null]` (from `opt::is_some`) or `[bytes, Array<'_e>]` (from
            // indexing `z[0]$`) has its open cell prematurely fixed to `Bottom`.
            // `Solving::meet`'s union loop then keeps every member `m` where `m <= o`
            // for all demands without excluding `Bottom` (or containers holding
            // `Bottom`), so `Bottom <= i64` and `Array<Bottom> <= Array<i64>` succeed
            // trivially and `meet` returns `Bottom` or `Array<_>` instead of `i64` or
            // `Array<i64>`, falsely refusing ordinary valid programs like `let p =
            // str::parse("1")$; let a: i64 = p; (a, opt::is_some(p))`. Skip `Bottom`
            // (and members containing `Bottom`-bound cells when another demand is fully
            // decided) in `Solving::meet`'s union filter, and avoid prematurely fixing
            // open cells inside polymorphic upper bounds to `Bottom` before fixing `v`.
            // probe: design/review-2026-12-12/repro/t-bounds-c-meet-bottom-member.gx
            // (t-bounds-c-09)
            // 2026-12-13 gemini: Skipped Bottom and bottom-bound members in
            // Solving::meet union filter when another demand is decided; pinned in
            // lang::cr_types::bounds_meet_skips_bottom_member_in_polymorphic_upper_bound.
            let kept: SmallVec<[Type; 4]> = ms
                .iter()
                .filter(|m| {
                    !matches!(shallow(m), Type::Bottom)
                        && (!has_non_bottom || !holds_bottom(m))
                        && ts.iter().all(|o| self.probe(env, m, o))
                })
                .cloned()
                .collect();
            if kept.is_empty() {
                continue;
            }
            let u = union_of(kept);
            if self.attempting(|s| ts.iter().try_for_each(|o| s.constrain(env, &u, o))) {
                return Ok(u);
            }
        }
        let common = stood.iter().try_fold(None, |acc: Option<_>, t| match (acc, t) {
            (None, Type::Primitive(p)) => Some(Some(*p)),
            (Some(a), Type::Primitive(p)) => Some(Some(a & *p)),
            _ => None,
        });
        match common {
            Some(Some(p)) if !p.is_empty() => Ok(Type::Primitive(p)),
            _ => {
                for t in ts.iter().filter(|t| t.has_free()) {
                    if self.attempting(|s| {
                        ts.iter().try_for_each(|o| s.constrain(env, t, o))
                    }) {
                        return Ok(t.clone());
                    }
                }
                let inter = ts.iter().fold(None, |acc: Option<Type>, t| {
                    let s = select::split(&deep(t));
                    Some(match acc {
                        None => s,
                        Some(a) => self.both(env, false, &a, &s),
                    })
                });
                if let Some(u) = inter {
                    let u = select::unsplit(&u);
                    if !matches!(u, Type::Bottom)
                        && self.attempting(|s| {
                            ts.iter().try_for_each(|o| s.constrain(env, &u, o))
                        })
                    {
                        return Ok(u);
                    }
                }
                // two of them that share no value say it
                let apart = |a: &Type, b: &Type| {
                    let (a, b) = (select::split(&deep(a)), select::split(&deep(b)));
                    matches!(self.both(env, true, &a, &b), Type::Bottom)
                };
                let pair = ts.iter().enumerate().find_map(|(i, a)| {
                    let b = ts[i + 1..].iter().find(|b| apart(a, b))?;
                    Some([a.clone(), b.clone()])
                });
                match pair {
                    Some(pair) => bail!(used_as(&pair)),
                    None => bail!(used_as(ts)),
                }
            }
        }
    }
}

/// A declared signature variable written to a cell outside its `let`,
/// carrying the receiving cell so `check_val` can name the holding binding.
#[derive(Clone, Debug)]
pub struct SealedSink {
    pub var: TVar,
    pub receiver: TVar,
}

impl SealedSink {
    /// The declared variable's written name (e.g. `'a`).
    pub fn var_name(&self) -> CompactString {
        let name = self.var.declared_name().unwrap_or_else(|| self.var.name.clone());
        format_compact!("'{}", ShortName(&name))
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

/// A type that satisfies every type bound in `ts`, if their meet exists.
pub(crate) fn meet_types(env: &Env, ts: &[Type]) -> Option<Type> {
    if ts.is_empty() {
        return None;
    }
    let mut s = isolated();
    s.meet(env, ts).ok().filter(|t| !matches!(t, Type::Bottom))
}

fn uses(v: &TVar) -> SmallVec<[(Use, bool, Option<Made>); 1]> {
    v.peek(|c| c.solving.as_ref().map(|k| k.uses.clone()).unwrap_or_default())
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

enum CtorCollapse {
    Empty,
    Open,
    One { whole: Type },
    Mixed,
}

fn collapse_constructor(env: &Env, t: &Type) -> Result<CtorCollapse> {
    fn collect(
        env: &Env,
        t: &Type,
        seen: &mut TypeSeen,
        out: &mut SmallVec<[Type; 4]>,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Bottom => Ok(()),
                Type::Set(ms) => ms.iter().try_for_each(|m| collect(env, m, seen, out)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => collect(env, &filled, seen, out),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(r)
                    if r.params.is_empty() && !named.is_trait_ref(env) =>
                {
                    if !seen.insert(named.clone()) {
                        return Ok(());
                    }
                    let body = shallow(&named.lookup_ref(env)?);
                    match &body {
                        Type::Set(_) | Type::TVar(_) | Type::Ref(_) | Type::App(..) => {
                            collect(env, &body, seen, out)
                        }
                        _ => Ok(out.push(s)),
                    }
                }
                _ => Ok(out.push(s)),
            }
        })
    }
    let mut flat: SmallVec<[Type; 4]> = SmallVec::new();
    collect(env, t, &mut TypeSeen::new(), &mut flat)?;
    if flat.is_empty() {
        return Ok(CtorCollapse::Empty);
    }
    let mut seen_ctor: Option<Type> = None;
    let mut elems: SmallVec<[Type; 4]> = SmallVec::new();
    for m in flat.iter() {
        if open(m).is_some() {
            return Ok(CtorCollapse::Open);
        }
        let (ctor, elem) = match m {
            Type::App(c, x) => {
                let cs = shallow(c);
                if open(&cs).is_some() {
                    return Ok(CtorCollapse::Open);
                }
                (cs, (**x).clone())
            }
            _ if m.holes() > 0 => (m.clone(), Type::Hole),
            _ => match Type::app_split(m, env)? {
                Some(pair) => pair,
                None => return Ok(CtorCollapse::Mixed),
            },
        };
        match &seen_ctor {
            None => seen_ctor = Some(ctor),
            Some(prev) => {
                let same = strictly_identical(prev, &ctor)
                    || (!prev.has_free()
                        && !ctor.has_free()
                        && prev.decided_holds(env, &ctor)?
                        && ctor.decided_holds(env, prev)?);
                if !same {
                    if prev.has_free() || ctor.has_free() {
                        return Ok(CtorCollapse::Open);
                    }
                    return Ok(CtorCollapse::Mixed);
                }
            }
        }
        elems.push(elem);
    }
    let Some(ctor) = seen_ctor else { return Ok(CtorCollapse::Empty) };
    let elem = match &mut elems[..] {
        [] => Type::Bottom,
        [one] => std::mem::take(one),
        many => union_of(many.iter().cloned()),
    };
    let whole = match &ctor {
        Type::TVar(_) => Type::App(Gc::new(ctor), Gc::new(elem)),
        _ if matches!(elem, Type::Hole) => ctor,
        _ => match ctor.fill_hole(&elem) {
            Some(w) => w,
            None => return Ok(CtorCollapse::Mixed),
        },
    };
    Ok(CtorCollapse::One { whole })
}

impl Solving {
    fn extrude_use_type(
        &mut self,
        env: &Env,
        v: &TVar,
        t: &mut Type,
        pol: Polarity,
        at: Level,
    ) -> Result<()> {
        if self.effective_depth(t) <= at.depth() {
            return Ok(());
        }
        if pol == Polarity::Neg && open(&shallow(t)).is_some() {
            return Ok(());
        }
        let norm = match pol == Polarity::Pos && self.external_scheme(t) {
            true => self.instantiate(t, Level::GENERIC.depth() - 1, at),
            false => t.clone(),
        };
        let extruded = self.extrude(env, &norm, pol, at)?;
        self.escapes(&extruded, at)?;
        self.sinks_sealed(v)?;
        *t = extruded;
        Ok(())
    }

    fn normalize_use_for_cell(&mut self, env: &Env, v: &TVar, u: Use) -> Result<Use> {
        let at = v.level();
        match u {
            Use::Write { mut value } => {
                self.extrude_use_type(env, v, &mut value, Polarity::Pos, at)?;
                Ok(Use::Write { value })
            }
            Use::With { mut fields, mut out } => {
                // Normalize `Use::With` replacement types to the shallower of
                // `v`'s level and `out`'s level so neither a cyclic update nor
                // an outer open cell captures a deeper rigid variable.
                let field_at = match open(&shallow(&out)).map(|w| w.level()) {
                    Some(out_at) if out_at.depth() < at.depth() => out_at,
                    _ => at,
                };
                for (_, ft) in fields.iter_mut() {
                    self.extrude_use_type(env, v, ft, Polarity::Pos, field_at)?;
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                Ok(Use::With { fields, out })
            }
            Use::Field { field, mut out, write } => {
                let pol = if write { Polarity::Inv } else { Polarity::Neg };
                self.extrude_use_type(env, v, &mut out, pol, at)?;
                Ok(Use::Field { field, out, write })
            }
            Use::Index { i, mut out, write, from } => {
                let pol = if write { Polarity::Inv } else { Polarity::Neg };
                self.extrude_use_type(env, v, &mut out, pol, at)?;
                Ok(Use::Index { i, out, write, from })
            }
            Use::Element { mut out } => {
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                Ok(Use::Element { out })
            }
            Use::Call { mut args, mut out, mut throws } => {
                for (_, arg) in args.iter_mut() {
                    self.extrude_use_type(env, v, arg, Polarity::Pos, at)?;
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                self.extrude_use_type(env, v, &mut throws, Polarity::Neg, at)?;
                Ok(Use::Call { args, out, throws })
            }
            Use::Method {
                method,
                name,
                typings,
                receiver,
                at: recv_at,
                mut args,
                mut out,
                mut throws,
                mut level,
            } => {
                for (i, (_, arg)) in args.iter_mut().enumerate() {
                    if i != recv_at {
                        self.extrude_use_type(env, v, arg, Polarity::Pos, at)?;
                    }
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                self.extrude_use_type(env, v, &mut throws, Polarity::Neg, at)?;
                if level.depth() > at.depth() {
                    level = at;
                }
                Ok(Use::Method {
                    method,
                    name,
                    typings,
                    receiver,
                    at: recv_at,
                    args,
                    out,
                    throws,
                    level,
                })
            }
            Use::Defaults { method, name, mut labels, mut level } => {
                for (_, slot) in labels.iter_mut() {
                    self.extrude_use_type(env, v, slot, Polarity::Neg, at)?;
                }
                if level.depth() > at.depth() {
                    level = at;
                }
                Ok(Use::Defaults { method, name, labels, level })
            }
            u @ (Use::Select(_) | Use::Routed(..)) => Ok(u),
        }
    }

    fn attach_use_to_var(&mut self, env: &Env, v: &TVar, u: Use) -> Result<bool> {
        if v.is_open() && !quantified(v) {
            self.watch_inner(env, v, u)
        } else {
            let v = v.clone();
            for p in use_outs(&u).iter() {
                self.sent(p, &v);
            }
            let site = self.site();
            self.write(&v, Kept::Use(u, false, site));
            self.track(&v);
            Ok(false)
        }
    }

    fn watch_method_open(&mut self, env: &Env, recv: &Type, u: Use) -> Result<()> {
        let Use::Method {
            method,
            name,
            typings,
            receiver,
            at: recv_at,
            mut args,
            out,
            throws,
            mut level,
        } = u
        else {
            unreachable!()
        };
        if let Some(min_level) = open_cells(recv)
            .into_iter()
            .map(|v| v.level())
            .min_by_key(|l| l.depth())
            .filter(|l| l.depth() < level.depth())
        {
            level = min_level;
        }
        let (ctor_cell, elem_cell) = {
            let _at = AtLevel::enter(level);
            (
                TVar::empty_named(arcstr::literal!("_ctor")),
                TVar::empty_named(arcstr::literal!("_elem")),
            )
        };
        let app = Type::App(
            Gc::new(Type::TVar(ctor_cell.clone())),
            Gc::new(Type::TVar(elem_cell.clone())),
        );
        args[recv_at].1 = app.clone();
        let method_use = Use::Method {
            method,
            name,
            typings,
            receiver,
            at: recv_at,
            args,
            out,
            throws,
            level,
        };
        self.watch_inner(env, &ctor_cell, method_use)?;
        self.constrain(env, recv, &app)
    }

    fn watch_inner(&mut self, env: &Env, v: &TVar, u: Use) -> Result<bool> {
        let addr = v.cell_addr();
        if self.watching.contains(&addr) {
            return Ok(false);
        }
        self.watching.push(addr);
        let res = (|| -> Result<bool> {
            let u = self.normalize_use_for_cell(env, v, u)?;
            let mut met = false;
            for l in flowing(v, &mut SmallVec::new()) {
                met |= self.apply(env, &u, &l)?
            }
            let v = v.clone();
            for p in use_outs(&u).iter() {
                self.sent(p, &v)
            }
            let site = self.site();
            // XCR gemini for gemini: [bug/critical] `Solving::watch` attaches `u` to an
            // outer open cell `v` without extruding `u`'s input/output types to `v.level()`
            // or checking whether they contain a rigid declared variable of a deeper
            // closing definition, and `Solving::outlived` never inspects `uses(v)`. When
            // the inner definition closes and generalizes `'a` to `Level::GENERIC`, a later
            // write to `v` applies `u` with `'a@Generic`, which instantiates as a fresh
            // empty cell disconnected from calls to the definition. This lets `*outer_ref
            // <- x`, `{ outer_s with k: x }`, `&mut outer_s.k`, and labeled `outer_fn(#a:
            // x)` smuggle arbitrary values into mismatched types and panic `FusedKernel` at
            // runtime on a `String` in a `Scalar(I64)` slot. Reject rigid declared
            // variables deeper than `v.level()` in `Solving::watch` (or extrude `u`'s types
            // to `v.level()` with appropriate polarity while checking
            // `escapes`/`sinks_sealed`), and inspect `uses(v)` in `Solving::outlived`.
            // probe: design/review-2026-12-12/repro/t-bounds-b-watch-rigid-escape.gx
            // (t-bounds-b-02)
            // 2026-12-13 gemini: Normalized Use types to v.level() via
            // normalize_use_for_cell/extrude_use_type in Solving::watch with
            // polarity-appropriate extrusion and escapes/sinks_sealed checks, and inspected
            // uses(v) in Solving::outlived; pinned in
            // lang::cr_types::{bounds_watch_rejects_rigid_escape_through_outer_ref_write_refused,
            // bounds_watch_rejects_contravariant_rigid_escape_through_outer_ref_refused}.
            let outcome = self.write(&v, Kept::Use(u.clone(), met, site.clone()));
            self.track(&v);
            // where nothing has flowed in, a shape demanded of the cell
            // serves, since nothing wider can
            match outcome {
                WriteOutcome::Applied => {
                    for b in v.cell_above() {
                        if open(&shallow(&b)).is_none() {
                            self.demanded(env, &v, &b)?
                        }
                    }
                }
                WriteOutcome::Kept if !met => {
                    for b in v.cell_above() {
                        if open(&shallow(&b)).is_none() {
                            let b = match shallow(&b) {
                                r @ Type::Ref(_) if !r.is_trait_ref(env) => {
                                    r.lookup_ref(env)?
                                }
                                b => b,
                            };
                            self.demanded_one(env, &v, None, &u, &site, &b)?;
                        }
                    }
                }
                WriteOutcome::Kept | WriteOutcome::Skipped => (),
            }
            Ok(met)
        })();
        self.watching.pop();
        res
    }

    /// Register a use of whatever `t` turns out to be.
    pub fn watch(&mut self, env: &Env, t: &Type, u: Use) -> Result<()> {
        let u = match u {
            Use::Select(id) => {
                self.select_scrutinee(id, t.clone());
                Use::Routed(id, self.selects[id].template.clone())
            }
            u => u,
        };
        let t = shallow(t);
        let t = match &t {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(t),
            _ => t,
        };
        // XCR gemini for gemini: [bug/high] Incomplete fix for `nc-02`: `Solving::watch`
        // attaches uses only when `t` is a bare open `TVar`, returning early via
        // `Solving::apply` for `Type::App(c, elem)`. For a constructor-trait receiver
        // typed as a generic application such as `|c: C<string>| -> string C::m(c)`
        // (where `c` has type `Type::App(#c, string)`), `CallSite::check_by_bounds`
        // watches `Use::Defaults` on `Type::App(#c, string)`; `watch` drops it
        // immediately because `open(&t)` is `None` and `Type::app_split` returns `None`
        // on an unresolved constructor variable, so `--check` accepts incompatible impl
        // defaults that `typecheck1` refuses (`ELAB-AUDIT`). When watching
        // `Use::Defaults` on `Type::App(c, _)`, attach the use to the constructor cell
        // `c` (including rigid constructor parameters, updating `Use::Defaults::level`
        // and resetting `met` on instantiation in `Solving::copy_in`). probe:
        // design/review-2026-12-12/repro/t-fntyp-defaults-ctor-app.gx (t-fntyp-05)
        // 2026-12-13 gemini: Landed Use::Defaults attachment on Type::App(c, _) in
        // Solving::apply and level/met update in Solving::copy_in (pinned in
        // typ::bounds::tests::defaults_on_type_app_attaches_to_ctor_cell_and_replays);
        // end-to-end t-fntyp-defaults-ctor-app.gx awaits Wave 2-B nc-02 fix in
        // node/callsite.rs.
        // 2026-12-14 gemini: Completed with Wave 2-B nc-02 constructor-trait default
        // checking in CallSite; pin
        // lang::cr_w2b::t_fntyp_05_ctor_trait_app_receiver_impl_default_refused
        if let Some(v) = open(&t) {
            if matches!(&u, Use::Method { .. }) {
                return self.watch_method_open(env, &t, u);
            }
            return self.watch_inner(env, v, u).map(|_| ());
        }
        self.apply(env, &u, &t).map(|_| ())
    }

    /// Check one unmet use `u` against an upper bound `b` already peeled of
    /// non-trait `Type::Ref`s. Only invariant `Use::Write` commits `Kept::Met`;
    /// `Field`, `Index`, `With`, and `Call` validate structural compatibility
    /// and wait for the cell's final fixed type in [`Self::fix_cell`].
    fn demanded_one(
        &mut self,
        env: &Env,
        v: &TVar,
        idx: Option<usize>,
        u: &Use,
        made: &Option<Made>,
        b: &Type,
    ) -> Result<()> {
        if let (Use::Call { args, .. }, Type::Fn(ft)) = (u, b) {
            let given = args.iter().filter(|(l, _)| l.is_none()).count();
            let expected = ft.args.iter().filter(|a| a.is_positional()).count();
            if given > expected && ft.vargs.is_none() {
                return Err(placed(
                    made,
                    anyhow!("too many arguments: the function is {ft}"),
                ));
            }
            if given < expected {
                return Err(placed(
                    made,
                    anyhow!("missing argument: the function is {ft}"),
                ));
            }
            return Ok(());
        }
        // XCR gemini for gemini: [bug/critical] `Solving::demanded` applies
        // `Use::Field`, `Use::Index`, and `Use::With` eagerly to the first non-open
        // upper bound arriving on an open cell and records `Kept::Met`, so
        // subsequent narrower upper bounds never re-check the use. For a
        // demand-fixed cell with a writable place projection (`write: true`) and
        // both a wide upper bound like `([i64, string], i64)` and a narrower one
        // like `(i64, i64)`, the reference is typed at the wider bound while the
        // cell fixes to the narrower meet, allowing unsound writes that produce
        // runtime arithmetic errors and Interp/JIT divergence; for read-only field
        // projections it also makes the checker order-dependent. Never commit
        // `Use::Field`, `Use::Index`, or `Use::With` (especially `write: true`
        // projections) via `Kept::Met` on a tentative upper bound in
        // `Solving::demanded`; instead apply unmet uses against the cell's final
        // fixed meet in `Solving::fix_cell`. probe:
        // design/review-2026-12-12/repro/t-bounds-c-demanded-write-place.gx
        // (t-bounds-c-03)
        // 2026-12-13 gemini: Stopped committing Kept::Met on
        // Use::Field/Use::Index/Use::With in Solving::demanded so they validate
        // against the final fixed meet in Solving::fix_cell; pinned in
        // lang::cr_types::bounds_demanded_rechecks_writable_place_at_final_meet_refused.
        match (u, b) {
            (Use::Field { field, .. }, Type::Struct(fs)) => {
                if !fs.iter().any(|(n, ..)| n == field) {
                    return Err(placed(made, anyhow!("{b} has no field {field}")));
                }
            }
            (Use::With { fields, .. }, Type::Struct(fs)) => {
                if let Some((n, _)) =
                    fields.iter().find(|(n, _)| !fs.iter().any(|(m, ..)| m == n))
                {
                    return Err(placed(made, anyhow!("{b} has no field {n}")));
                }
            }
            (Use::Index { i, .. }, Type::Tuple(ts)) => {
                if *i >= ts.len() {
                    return Err(placed(made, anyhow!("{b} has no element {i}")));
                }
            }
            (Use::Write { .. }, Type::ByRef(Mutability::Mut, _)) => {
                if self.apply(env, u, b).map_err(|e| placed(made, e))?
                    && let Some(i) = idx
                {
                    self.write(v, Kept::Met(i));
                }
            }
            _ => (),
        }
        Ok(())
    }

    /// `b` is an upper bound of `v`: a use that needs a shape, and that
    /// nothing reaching `v` has given one, takes it from a shape demanded
    /// of `v`. One that has its shape reads what flows in, which is no
    /// wider than any demand. A function upper bound checks only positional
    /// arity for an unmet call, since a subtype may add optional labels,
    /// default required ones, or widen parameter types.
    fn demanded(&mut self, env: &Env, v: &TVar, b: &Type) -> Result<()> {
        let b = match shallow(b) {
            r @ Type::Ref(_) if !r.is_trait_ref(env) => r.lookup_ref(env)?,
            b => b,
        };
        for i in 0..uses(v).len() {
            let (u, met, made) = uses(v)[i].clone();
            if met {
                continue;
            }
            self.demanded_one(env, v, Some(i), &u, &made, &b)?;
        }
        Ok(())
    }

    /// The part `t` of a value goes to `out`, the place a read or a
    /// reference stands for. One that may be written through takes the
    /// part's exact type: what is written must fit every value the place
    /// may be a part of.
    fn part(&mut self, env: &Env, t: &Type, out: &Type, write: bool) -> Result<()> {
        match write {
            false => self.constrain(env, t, out),
            true => self.equal(env, t, out).map_err(|e| {
                e.context(
                    "a writable reference to a part of a union needs the part to be \
                     one type in every member",
                )
            }),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn apply_method_typing(
        &mut self,
        env: &Env,
        method: TraitMethodRef,
        recv: &Type,
        typings: &[Type],
        receiver: usize,
        at: usize,
        args: &[Arg],
        out: &Type,
        throws: &Type,
        level: Level,
    ) -> Result<bool> {
        for typed in typings.iter() {
            let typed = self.instantiate(typed, 0, level);
            let Type::Fn(ft) = &typed else { continue };
            let positional =
                ft.args.iter().filter(|a| matches!(a.kind, FnArgKind::Positional { .. }));
            let Some(formal) = positional.clone().nth(receiver) else { continue };
            if self.attempt(env, recv, &formal.typ) {
                let mut args: SmallVec<[Arg; 4]> = args.iter().cloned().collect();
                args[at].1 = recv.clone();
                self.call(env, ft, &args, out)?;
                self.constrain(env, &ft.throws, throws)?;
                if let Some(mname) = env
                    .trait_def(method.trait_id)
                    .and_then(|d| d.methods.get(method.index).map(|m| m.name.clone()))
                {
                    let labels: SmallVec<[(ArcStr, Type); 1]> = ft
                        .args
                        .iter()
                        .filter_map(|fa| match &fa.kind {
                            FnArgKind::Labeled { name, default: Some(_) }
                                if !args
                                    .iter()
                                    .any(|(l, _)| l.as_ref() == Some(name)) =>
                            {
                                Some((name.clone(), fa.typ.clone()))
                            }
                            _ => None,
                        })
                        .collect();
                    if !labels.is_empty() {
                        let defaults =
                            Use::Defaults { method, name: mname, labels, level };
                        self.watch(env, recv, defaults)?;
                    }
                }
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Apply a use to one type that reaches it; false where the type says
    /// nothing (bottom).
    fn apply(&mut self, env: &Env, u: &Use, a: &Type) -> Result<bool> {
        if let Use::Select(id) | Use::Routed(id, _) = u {
            return self.select_route(env, *id, a).map(|()| true);
        }
        let a = shallow(a);
        let a = match &a {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(a),
            _ => a,
        };
        // XCR claude for gemini: [bug/high] `Solving::watch` and `Solving::apply` type a
        // constructor-trait `Use::Method` call independently for each lower bound
        // reaching its receiver (and per union member when no typing takes a union
        // whole), while elaboration in `CallSite::resolve_trait_call` resolves one impl
        // via `receiver_constructor` as a single constructor applied to the union of
        // its members' elements (and rejects differing constructors). Consequently,
        // `Collection::filter` over an inferred `[Array<i64>, Array<null>]` receiver
        // passes `--check` with return type `[Array<i64>, Array<null>]` and is refused
        // by the build (`Array<[i64, null]>`), a two-constructor inferred receiver
        // (`[Array<i64>, List<i64>]`) passes `--check` and fails build (`is not a type
        // constructor`), and through a runtime function value (`fs[0]$(u)`) both check
        // and build accept while the call silently fails to bind at runtime. Hold
        // everything reaching a `Use::Method` receiver to one constructor application
        // (`'c<'e>`) typed once against that constructor's impl, and make
        // `trait_contains` and `CallSite::resolve_trait_call` agree on two-constructor
        // unions for constructor traits without extra `self` occurrences.
        // (Type::trait_holds_inner also skips the !d.hole gate on Type::Set; decide
        // whether constructor traits dispatch over multi-constructor unions via
        // lower_trait_union or refuse them in check.) probe:
        // design/review-2026-12-12/repro/x-traits-abstract-ctor-trait-union-receiver.gx
        // (x-traits-abstract-01)
        // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — constructor traits
        // require a single constructor in both check and build: collapse
        // same-constructor unions (e.g. [Array<i64>, Array<null>] -> Array<[i64,
        // null]>) in the checker to match receiver_constructor, and refuse
        // multi-constructor unions in both Use::Method and Type::trait_holds_inner.
        // 2026-12-13 gemini: Per Eric's Option 1 ruling, collapsed same-constructor
        // unions into one constructor application and refused multi-constructor unions
        // in Use::Method (bounds/mod.rs) and Type::trait_holds_inner (contains.rs);
        // pinned in
        // lang::cr_types::{bounds_ctor_trait_collapses_same_constructor_union_receiver,
        // bounds_ctor_trait_refuses_multi_constructor_union_receiver,
        // bounds_ctor_trait_refuses_runtime_fn_over_multi_constructor_union}.
        if let Use::Method {
            method,
            name,
            typings,
            receiver,
            at,
            args,
            out,
            throws,
            level,
        } = u
        {
            if matches!(a, Type::Bottom) {
                return Ok(false);
            }
            if a.holes() > 0 {
                let recv = match &shallow(&args[*at].1) {
                    Type::App(_, elem) => a.fill_hole(elem).unwrap_or(a.clone()),
                    _ => a.clone(),
                };
                if self.apply_method_typing(
                    env, *method, &recv, typings, *receiver, *at, args, out, throws,
                    *level,
                )? {
                    return Ok(true);
                }
                bail!("{recv} has no implementation of {name}");
            }
            if let Type::TVar(v) = &a {
                if v.is_open() && !quantified(v) {
                    self.watch_method_open(env, &a, u.clone())?;
                    return Ok(false);
                }
                if v.is_rigid() {
                    if let Type::App(_, elem) = &shallow(&args[*at].1) {
                        let recv = Type::App(Gc::new(a.clone()), elem.clone());
                        if self.apply_method_typing(
                            env, *method, &recv, typings, *receiver, *at, args, out,
                            throws, *level,
                        )? {
                            return Ok(true);
                        }
                    }
                    let mut any = false;
                    for b in v.cell_above() {
                        if !is_predicate(env, &b) {
                            any |= self.apply(env, u, &b)?;
                        }
                    }
                    return match any {
                        true => Ok(true),
                        false => bail!(
                            "{} needs its type known here: annotate the binding",
                            u.needs()
                        ),
                    };
                }
                return Ok(false);
            }
            return match collapse_constructor(env, &a)? {
                CtorCollapse::Empty => Ok(false),
                CtorCollapse::Open => {
                    self.watch_method_open(env, &a, u.clone())?;
                    Ok(false)
                }
                CtorCollapse::Mixed => bail!(
                    "{a} has no implementation of {name}: a constructor trait requires \
                     one type constructor"
                ),
                CtorCollapse::One { whole } => {
                    if !strictly_identical(&a, &whole) {
                        self.constrain(env, &a, &whole)?;
                    }
                    if self.apply_method_typing(
                        env, *method, &whole, typings, *receiver, *at, args, out, throws,
                        *level,
                    )? {
                        Ok(true)
                    } else {
                        bail!("{whole} has no implementation of {name}")
                    }
                }
            };
        }
        ensure_sufficient(|| match (&a, u) {
            (Type::Bottom, _) => Ok(false),
            (Type::Set(ms), _) => {
                let mut any = false;
                for m in ms.iter() {
                    any |= self.apply(env, u, m)?
                }
                Ok(any)
            }
            (Type::Ref(_), Use::Field { field, .. })
                if field == "ori" || field == "pos" =>
            {
                self.apply(env, u, &a.lookup_ref(env)?)
            }
            (Type::Ref(_), _) => match chain_payload(env, &a) {
                Some(payload) => self.chain_read(env, u, &a, &payload),
                None => self.apply(env, u, &a.lookup_ref(env)?),
            },
            (Type::App(c, _), Use::Defaults { .. }) => {
                if let Type::TVar(cv) = &shallow(c) {
                    return self.attach_use_to_var(env, cv, u.clone());
                }
                Ok(false)
            }
            // XCR gemini for gemini: [bug/critical] In `Solving::apply`, the rigid
            // `TVar` arm forwards every use — including writable place projections
            // (`Use::Field` and `Use::Index` with `write: true`) — to the variable's
            // covariant upper bounds in `cell_above`. A rigid parameter bounded by a
            // supertype such as `'a: {x: [i64, string]}` can be instantiated with a
            // narrower subtype `{x: i64}`, so typing `&mut s.x` as `&mut [i64, string]`
            // lets the function write a `string` into a `{x: i64}` struct and return it
            // as `'a`, causing runtime type violations and Interp/JIT divergence (and
            // likewise for tuple and `Error` payload writes via `Use::Index`). Refuse
            // writable `Use::Field` and `Use::Index` projections on rigid `TVar`s
            // because an upper bound is covariant and cannot justify an invariant
            // mutable borrow of a part. probe:
            // design/review-2026-12-12/repro/t-bounds-c-rigid-write-place.gx
            // (t-bounds-c-02)
            // 2026-12-13 gemini: Refused writable Use::Field and Use::Index projections
            // on rigid TVars in Solving::apply; pinned in
            // lang::cr_types::bounds_apply_refuses_writable_place_on_rigid_tvar.
            (
                Type::TVar(v),
                Use::Field { write: true, .. } | Use::Index { write: true, .. },
            ) if v.is_rigid() => {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                bail!(
                    "cannot take a mutable reference to a part of '{}: its upper bound \
                     is covariant and a caller may pass a narrower subtype",
                    ShortName(&name)
                )
            }
            (Type::TVar(v), _) if v.is_rigid() => {
                let mut any = false;
                let mut has_trait = false;
                for b in v.cell_above() {
                    // XCR gemini for gemini: [bug/high] In `Solving::apply`, the
                    // `(Type::TVar(v), _) if v.is_rigid()` arm skips trait bounds
                    // (`!b.is_trait_ref(env)`) and immediately bails when no non-trait
                    // bound handles the use, rejecting `Use::Defaults` on every
                    // non-constructor trait-bounded generic parameter (`|v: Tr|` or
                    // `'t: Tr |v: 't|`). Any generic function calling a trait method
                    // while omitting an optional labeled argument is therefore falsely
                    // refused with `calling a method needs its type known here`, even
                    // though passing the label explicitly or leaving the parameter
                    // unannotated succeeds. In `Solving::watch` and `Solving::apply`,
                    // attach `Use::Defaults` to a rigid trait-bounded `TVar` (updating
                    // `level` and resetting `met` in `Solving::copy_in`) instead of
                    // bailing or dropping it so each concrete call site still checks
                    // its impl's default. probe:
                    // design/review-2026-12-12/repro/t-fntyp-defaults-rigid-trait.gx
                    // (t-fntyp-06)
                    // 2026-12-13 gemini: Attached Use::Defaults to rigid trait-bounded
                    // TVars in Solving::apply (updating level and resetting met in
                    // Solving::copy_in); pinned in
                    // lang::cr_types::bounds_apply_attaches_use_defaults_on_rigid_trait_tvar.
                    if b.is_trait_ref(env) {
                        has_trait = true;
                    } else if !matches!(b, Type::Bound(_)) {
                        any |= self.apply(env, u, &b)?
                    }
                }
                if matches!(u, Use::Defaults { .. }) && (has_trait || !any) {
                    return self.attach_use_to_var(env, v, u.clone());
                }
                match any {
                    true => Ok(true),
                    false => {
                        bail!(
                            "{} needs its type known here: annotate the binding",
                            u.needs()
                        )
                    }
                }
            }
            // XCR gemini for gemini: [bug/critical] `Solving::apply` recurses into
            // `self.apply` (not `Solving::watch`) on `Type::Set` and `Type::Ref`, and
            // then silently drops non-rigid open `TVar`s at `(Type::TVar(_), _) =>
            // Ok(false)` instead of watching them. Any `Use` (`Write`, `Call`, `Field`,
            // `Index`, `With`, `Method`) applied to a union or alias holding an open
            // cell skips checking what flows into that cell, enabling arbitrary type
            // confusion (`*r <- 42` into `string` panicking `FusedKernel`, calling a
            // `string` as a function panicking `CallSite::update_call`), check/build
            // divergence on struct reads, and false refusal of identity aliases like
            // `type Wrap<'a> = 'a`; similarly, the `Use::Method` fast path greedily
            // attempts whole-type matching on unions containing open cells. Register
            // `u` on any open non-rigid `Type::TVar` encountered in `Solving::apply`
            // via `Solving::watch` (guarding cycles, and skipping the `Use::Method`
            // whole-type attempt when a union contains an open cell) so lower bounds
            // already present and arriving later are enforced. probe:
            // design/review-2026-12-12/repro/c-node-mod-watch-set-tvar-unsound.gx
            // (c-node-mod-01)
            // 2026-12-13 gemini: Watched open non-rigid TVars encountered in
            // Solving::apply via watch_inner with cycle guard, and skipped whole-type
            // Use::Method matching on unions containing open cells; pinned in
            // lang::cr_types::bounds_apply_watches_open_tvar_inside_set_refused.
            (Type::TVar(v), _) if v.is_open() && !quantified(v) => {
                self.watch_inner(env, v, u.clone())
            }
            (Type::TVar(_), _) => Ok(false),
            (Type::Struct(fs), Use::Field { field, out, write }) => {
                match fs.iter().find(|(n, ..)| n == field) {
                    Some((_, t, _)) => self.part(env, t, out, *write).map(|()| true),
                    None => bail!("{a} has no field {field}"),
                }
            }
            (Type::Struct(fs), Use::With { fields, out }) => {
                if let Some((n, _)) =
                    fields.iter().find(|(n, _)| !fs.iter().any(|(m, ..)| m == n))
                {
                    bail!("{a} has no field {n}")
                }
                let new =
                    |n: &ArcStr| fields.iter().find(|(m, _)| m == n).map(|(_, t)| t);
                let fs = fs
                    .iter()
                    .map(|(n, t, at)| (n.clone(), new(n).unwrap_or(t).clone(), *at));
                let updated = Type::Struct(GcSlice::from_iter(fs));
                self.constrain(env, &updated, out).map(|()| true)
            }
            (Type::Abstract { id, params }, Use::Index { i: 0, out, write, from }) => {
                match env.abstract_rep(*id, from).and_then(|_| rep(env, id, params)) {
                    Some(rep) => self.part(env, &rep, out, *write).map(|()| true),
                    None => bail!(
                        "the definition of {a} is not visible here, so its payload \
                         cannot be read"
                    ),
                }
            }
            (Type::Error(t), Use::Index { i: 0, out, write, .. }) => {
                self.part(env, t, out, *write).map(|()| true)
            }
            (Type::Tuple(ts), Use::Index { i, out, write, .. }) => match ts.get(*i) {
                Some(t) => self.part(env, t, out, *write).map(|()| true),
                None => bail!("{a} has no element {i}"),
            },
            (Type::Array(t), Use::Element { out }) => {
                self.constrain(env, t, out).map(|()| true)
            }
            (Type::Primitive(p), Use::Element { out }) if *p == Typ::Bytes => {
                self.constrain(env, &Type::Primitive(Typ::U8.into()), out).map(|()| true)
            }
            (_, Use::Element { .. }) => bail!("{a} is no array and no bytes"),
            (Type::Fn(ft), Use::Call { args, out, throws }) => {
                self.call(env, ft, args, out)?;
                self.constrain(env, &ft.throws, throws).map(|()| true)
            }
            (Type::ByRef(Mutability::Mut, t), Use::Write { value }) => {
                self.constrain(env, value, t).map(|()| true)
            }
            (Type::ByRef(Mutability::Shared, _), Use::Write { .. }) => {
                bail!(
                    "can't write through a read-only reference ({a}): take it with \
                     `&mut`; one read out of an abstract value is writable only where \
                     a type test names the instance, `W<T> as W(r)`"
                )
            }
            (_, Use::Write { .. }) => bail!("expected a reference not {a}"),
            (t, Use::Defaults { method, name, labels, level }) => {
                let hole = env.trait_def(method.trait_id).is_some_and(|d| d.hole);
                let lookup = match hole {
                    true if t.holes() > 0 => t.clone(),
                    true => match Type::app_split(t, env)? {
                        Some((ctor, _)) => ctor,
                        None => return Ok(false),
                    },
                    false => t.clone(),
                };
                // XCR gemini for gemini: [bug/high] `Solving::apply` only splits
                // top-level `Type::Set` before `Use::Defaults`, so multi-primitive
                // unions (`[i64, string]`, `[i64, f64]`, `Number`) and folded
                // composites (``[`L(i64), `L(string)]``, normalized to `` `L([i64,
                // string]) ``) reach `Env::find_impl` directly, get `None`, and
                // silently drop every member impl's default-argument constraints during
                // `--check`. Elaboration then dispatches by member and applies each
                // impl's defaults, causing check-vs-build divergence (`ELAB-AUDIT`).
                // When `!hole && Type::trait_dispatches_by_member(env, method.trait_id,
                // t)?`, wait while `t.has_free()` and otherwise iterate
                // `Type::dispatch_members_of(env, method.trait_id, t)?` to apply every
                // member impl's defaults. probe:
                // design/review-2026-12-12/repro/t-contains-use-defaults-folded-union.gx
                // (t-contains-07)
                // 2026-12-13 gemini: Deferred open-cell non-hole Use::Defaults to
                // pending_defaults (blocking use_outs in fix_round until widened) and
                // dispatched folded-composite/multi-primitive unions via
                // Type::dispatch_members_of; pinned in
                // lang::cr_types::{bounds_use_defaults_dispatches_folded_composite_union_by_member,
                // bounds_use_defaults_folded_union_widens_return_type_refused,
                // bounds_use_defaults_defers_open_cell_receiver_until_widened_refused}.
                if !hole && t.has_free() {
                    self.pending_defaults.push((t.clone(), u.clone(), self.site()));
                    return Ok(false);
                }
                let Some(im) = env.find_impl(method.trait_id, &lookup)? else {
                    if !hole && Type::trait_dispatches_by_member(env, method.trait_id, t)?
                    {
                        let members = Type::dispatch_members_of(env, method.trait_id, t)?;
                        if !(members.len() == 1 && strictly_identical(&members[0], t)) {
                            let mut any = false;
                            for m in members.iter() {
                                any |= self.apply(env, u, m)?;
                            }
                            return Ok(any);
                        }
                    }
                    return Ok(false);
                };
                // an implementation that writes no body of the method runs
                // the trait's default one
                let body = im.methods.get(name.as_str()).copied().or_else(|| {
                    env.trait_def(method.trait_id)?.methods.get(method.index)?.default
                });
                let typ = match body.and_then(|id| env.by_id.get(&id)) {
                    Some(b) => b.typ.clone(),
                    None => return Ok(false),
                };
                let typ = match scheme(&typ) {
                    true => self.instantiate(&typ, Level::GENERIC.depth() - 1, *level),
                    false => typ,
                };
                let typ = deep(&typ);
                let Type::Fn(ft) = &typ else { return Ok(false) };
                for (label, slot) in labels.iter() {
                    if let Some(p) = ft.args.iter().find(|a| a.label() == Some(label)) {
                        self.omitted(env, label, p)?;
                        let slot = match hole {
                            true => method_typing(slot, &im.target),
                            false => slot.clone(),
                        };
                        self.constrain(env, &p.typ, &slot).map_err(|e| {
                            e.context(format!(
                                "the default of #{label} is passed where the call leaves \
                                 #{label} out"
                            ))
                        })?
                    }
                }
                Ok(true)
            }
            (_, Use::Field { field, .. }) => bail!("{a} has no field {field}"),
            (_, Use::Index { i, .. }) => bail!("{a} has no element {i}"),
            (_, Use::Call { .. }) => bail!("{a} is not a function"),
            (_, Use::With { .. }) => bail!("{a} is not a struct"),
            (_, Use::Select(_) | Use::Routed(..)) => Ok(false),
            (_, Use::Method { name, .. }) => bail!("{a} has no implementation of {name}"),
        })
    }

    /// A call of a function whose type is known: each argument fits its
    /// parameter, in the order written, and the result goes to `out`.
    pub fn call(
        &mut self,
        env: &Env,
        ft: &FnType,
        args: &[Arg],
        out: &Type,
    ) -> Result<()> {
        self.call_at(env, ft, args, out, &mut |_, e| e)
    }

    /// [`Self::call`], a refusal of the argument at index `i` of `args`
    /// told through `at(i, ..)`.
    pub fn call_at(
        &mut self,
        env: &Env,
        ft: &FnType,
        args: &[Arg],
        out: &Type,
        at: &mut dyn FnMut(usize, anyhow::Error) -> anyhow::Error,
    ) -> Result<()> {
        let labeled = |a: &FnArgType| match &a.kind {
            FnArgKind::Labeled { name, default } => {
                Some((name.clone(), default.is_some()))
            }
            FnArgKind::Positional { .. } => None,
        };
        let mut formals = ft.args.iter().filter(|a| labeled(a).is_none());
        for (i, (_, arg)) in args.iter().enumerate().filter(|(_, (l, _))| l.is_none()) {
            match (formals.next(), &ft.vargs) {
                (Some(f), _) => self
                    .constrain(env, arg, &f.typ)
                    .map_err(|e| at(i, takes_nothing(&f.typ, e)))?,
                (None, Some(v)) => self.constrain(env, arg, v).map_err(|e| at(i, e))?,
                (None, None) => bail!("too many arguments: the function is {ft}"),
            }
        }
        if formals.next().is_some() {
            bail!("missing argument: the function is {ft}")
        }
        let given = args.iter().enumerate();
        for (i, label, arg) in
            given.filter_map(|(i, (l, t))| l.as_ref().map(|l| (i, l, t)))
        {
            let named = |f: &&FnArgType| labeled(f).is_some_and(|(n, _)| &n == label);
            match ft.args.iter().find(named) {
                Some(f) => self.constrain(env, arg, &f.typ).map_err(|e| at(i, e))?,
                None => bail!("no argument #{label}: the function is {ft}"),
            }
        }
        for a in ft.args.iter() {
            let Some((name, optional)) = labeled(a) else { continue };
            match args.iter().any(|(l, _)| l.as_ref() == Some(&name)) {
                true => (),
                false if optional => self.omitted(env, &name, a)?,
                false => {
                    bail!("missing required argument #{name}: the function is {ft}")
                }
            }
        }
        self.made_by_calls(ft);
        if self.has_type_directed && !self.deriving && self.attempts == 0 {
            self.called.push(ft.clone());
        }
        self.constrain(env, &ft.rtype, out)
    }

    /// Find whether a refused ⊥ type-directed cell belongs to a user-defined
    /// call's return type or to a specific formal parameter, walked only on
    /// the error path so happy-path calls pay nothing.
    fn call_role_of(&self, target: &TVar) -> Option<CallRole> {
        let addr = target.cell_addr();
        let reaches = |start: &Type, upward: bool| -> bool {
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
            let mut work: LPooled<Vec<Type>> = LPooled::take();
            work.push(start.clone());
            while let Some(t) = work.pop() {
                match &t {
                    Type::TVar(u) => {
                        let a = u.cell_addr();
                        if a == addr {
                            return true;
                        }
                        if !seen_cells.insert(a) {
                            continue;
                        }
                        if let Some(b) = u.binding() {
                            work.push(b);
                        }
                        if upward {
                            work.extend(u.cell_above());
                        } else {
                            work.extend(u.cell_lower());
                            for f in known(u, |k| k.from.clone()) {
                                work.push(Type::TVar(f));
                            }
                        }
                    }
                    other => {
                        if node_addr(other).is_some_and(|a| !seen_nodes.insert(a)) {
                            continue;
                        }
                        let _ = other.try_for_each_child::<()>(&mut |c| {
                            work.push(c.clone());
                            ControlFlow::Continue(())
                        });
                    }
                }
            }
            false
        };
        for ft in self.called.iter() {
            if ft.lambda_ids.own().is_some() && reaches(&ft.rtype, false) {
                return Some(CallRole::UserResult);
            }
            let mut pos_idx = 0usize;
            for a in ft.args.iter() {
                let label = match &a.kind {
                    FnArgKind::Labeled { name, .. } => format_compact!("#{name}"),
                    FnArgKind::Positional { name: Some(n) } => {
                        pos_idx += 1;
                        CompactString::from(n.as_str())
                    }
                    FnArgKind::Positional { name: None } => {
                        let i = pos_idx;
                        pos_idx += 1;
                        format_compact!("arg{i}")
                    }
                };
                if reaches(&a.typ, true) {
                    return Some(CallRole::Param(label));
                }
            }
        }
        None
    }

    /// `fa`, an argument of a function that lets a call leave its label
    /// `name` out, goes where a function type's `ga` lets a call leave it
    /// out too: a call through the type that leaves it out is typed with the
    /// type's default and passes the function's, which must be one.
    fn passed_default(
        &mut self,
        env: &Env,
        name: &ArcStr,
        fa: &FnArgType,
        ga: &FnArgType,
    ) -> Result<()> {
        let (Some(given), Some(wanted)) = (fa.kind.default(), ga.kind.default()) else {
            return Ok(());
        };
        let wanted = wanted.of(&ga.typ);
        let shared = self.shared;
        let told = |e: anyhow::Error| match shared {
            true => Told::over(
                e,
                &format!(
                    "the default of #{name} is passed where a call through the \
                     trait's ?#{name}: {wanted} leaves #{name} out, and each \
                     implementation passes its own, so no default decides its type: \
                     write the default's type in the trait's declaration"
                ),
            ),
            false => Told::over(
                e,
                &format!(
                    "the default of #{name} is passed where a call through a function \
                     type with ?#{name}: {wanted} leaves #{name} out: write the \
                     default's type in the declared type (`?#{name}: {wanted} = {given}`)",
                    given = written_type(given.of(&fa.typ))
                ),
            ),
        };
        let given = given.of(&fa.typ).clone();
        let wanted = wanted.clone();
        self.constrain(env, &given, &wanted).map_err(told)
    }

    /// A call leaves out the label `name` of the argument `a`: its default
    /// goes to the parameter, as if the call had written it.
    fn omitted(&mut self, env: &Env, name: &ArcStr, a: &FnArgType) -> Result<()> {
        let Some(default) = a.kind.own_default() else { return Ok(()) };
        self.constrain(env, default, &a.typ).map_err(|e| {
            let e = super::contains::TypeMismatch::noting_settled(env, &a.typ, e);
            e.context(format!(
                "the default of #{name} is passed here, where the call leaves #{name} out"
            ))
        })
    }
}

/// `t` as an annotation would write it: a cell nothing has decided as
/// what has flowed into it so far.
fn written_type(t: &Type) -> Type {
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
    fn walk(t: &Type, seen: &mut SmallVec<[usize; 8]>) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::TVar(v) => {
                let addr = v.cell_addr();
                if seen.contains(&addr) || !v.generated() {
                    return None;
                }
                if let Some(b) = v.binding() {
                    seen.push(addr);
                    let out = walk(&b, seen).unwrap_or(b);
                    seen.pop();
                    return Some(out);
                }
                let lower = v.cell_lower();
                if lower.is_empty() {
                    return None;
                }
                seen.push(addr);
                let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
                for l in lower.iter() {
                    let resolved = walk(l, seen).unwrap_or_else(|| l.clone());
                    if !matches!(&resolved, Type::TVar(u) if u.cell_addr() == addr)
                        && !parts.iter().any(|p| strictly_identical(p, &resolved))
                    {
                        parts.push(resolved);
                    }
                }
                seen.pop();
                (!parts.is_empty()).then(|| union_of(parts))
            }
            other => other.cow_children(&mut |c| walk(c, seen)),
        })
    }
    walk(t, &mut SmallVec::new()).unwrap_or_else(|| t.clone())
}

#[cfg(test)]
mod tests {
    use super::{Solving, Use, decided, select};
    use crate::{
        LambdaId,
        env::Env,
        typ::{
            Bound, TVar, Type,
            cast::tests::{parsed, typed},
            tvar::{AtLevel, Level},
        },
    };
    use ahash::AHashMap;
    use arcstr::ArcStr;

    /// A variable of the top level.
    fn var(name: &str) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::TOP);
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    /// A variable of a definition nested `depth` deep.
    fn var_at(name: &str, depth: u32) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::Def { depth, owner: LambdaId::new() });
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    /// `t` written at the root of `env`, each variable it names standing
    /// for the type `vars` gives it.
    fn over(env: &Env, t: &str, vars: &[(&str, &Type)]) -> Type {
        let known = vars.iter().map(|(n, t)| (ArcStr::from(*n), (*t).clone()));
        parsed(env, t).replace_tvars(&AHashMap::from_iter(known))
    }

    fn shown(ts: &[Type]) -> Vec<String> {
        ts.iter().map(|t| t.to_string()).collect()
    }

    #[test]
    fn decided_types_are_related_as_they_are() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let t = |t: &str| parsed(&env, t);
        assert!(s.constrain(&env, &t("i64"), &t("[i64, string]")).is_ok());
        assert!(!s.attempt(&env, &t("string"), &t("i64")));
        assert!(s.constrain(&env, &t("Array<i64>"), &t("Array<[i64, null]>")).is_ok());
    }

    #[test]
    fn a_lower_bound_meets_a_later_upper_bound() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var("a");
        assert!(s.constrain(&env, &parsed(&env, "Array<i64>"), &ta).is_ok());
        assert!(s.constrain(&env, &ta, &parsed(&env, "Array<[i64, string]>")).is_ok());
        assert!(!s.attempt(&env, &ta, &parsed(&env, "Array<string>")));
        assert!(!a.is_bound());
        assert_eq!(shown(&a.cell_lower()), ["Array<i64>"]);
    }

    #[test]
    fn an_upper_bound_meets_a_later_lower_bound() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (_, ta) = var("a");
        assert!(s.constrain(&env, &ta, &parsed(&env, "i64")).is_ok());
        assert!(!s.attempt(&env, &parsed(&env, "string"), &ta));
        assert!(s.constrain(&env, &parsed(&env, "i64"), &ta).is_ok());
    }

    #[test]
    fn a_bound_passes_along_an_edge_between_two_variables() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((_, ta), (b, tb)) = (var("a"), var("b"));
        assert!(s.constrain(&env, &parsed(&env, "i64"), &ta).is_ok());
        assert!(s.constrain(&env, &ta, &tb).is_ok());
        assert!(shown(&b.cell_lower()).contains(&"i64".to_string()));
        assert!(!s.attempt(&env, &tb, &parsed(&env, "string")));
        assert!(b.cell_above().is_empty());
        assert!(s.constrain(&env, &tb, &parsed(&env, "[i64, null]")).is_ok());
        // what arrives later passes too
        assert!(!s.attempt(&env, &parsed(&env, "string"), &ta));
        assert!(s.constrain(&env, &parsed(&env, "null"), &ta).is_ok());
    }

    #[test]
    fn a_function_takes_its_parameters_the_other_way() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var("a");
        let f = over(&env, "fn(x: 'a) -> 'a", &[("a", &ta)]);
        let g = parsed(&env, "fn(x: i64) -> [i64, string]");
        assert!(s.constrain(&env, &f, &g).is_ok());
        assert_eq!(shown(&a.cell_lower()), ["i64"]);
        assert_eq!(shown(&a.cell_above()), ["[i64, string]"]);
        let h = parsed(&env, "fn(x: string) -> string");
        assert!(!s.attempt(&env, &f, &h));
    }

    #[test]
    fn a_recursive_typedef_is_unfolded_to_its_variable() {
        let (env, _) = typed(&[("L<'a>", "[`C('a, L<'a>), `N]")], "null");
        let mut s = Solving::default();
        let (x, tx) = var("x");
        let list = over(&env, "L<'x>", &[("x", &tx)]);
        assert!(s.constrain(&env, &parsed(&env, "`C(i64, `C(i64, `N))"), &list).is_ok());
        assert_eq!(shown(&x.cell_lower()), ["i64"]);
        assert!(!s.attempt(&env, &tx, &parsed(&env, "string")));
        // and a list of the variable is a list of what holds it
        assert!(s.constrain(&env, &list, &parsed(&env, "L<[i64, null]>")).is_ok());
    }

    #[test]
    fn a_writable_reference_holds_one_type() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var("a");
        let r = over(&env, "&mut 'a", &[("a", &ta)]);
        assert!(s.constrain(&env, &r, &parsed(&env, "&mut i64")).is_ok());
        assert_eq!(shown(&a.cell_lower()), ["i64"]);
        assert_eq!(shown(&a.cell_above()), ["i64"]);
        let (_, tb) = var("b");
        let shared = over(&env, "&'b", &[("b", &tb)]);
        assert!(s.constrain(&env, &shared, &parsed(&env, "&[i64, string]")).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "&i64"), &shared).is_ok());
    }

    #[test]
    fn a_deeper_type_is_copied_out_to_the_cell_it_reaches() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((y, ty), (x, tx)) = (var("y"), var_at("x", 1));
        // an inner variable flows out: the outer cell holds a twin of it,
        // never the inner cell
        assert!(s.constrain(&env, &over(&env, "Array<'x>", &[("x", &tx)]), &ty).is_ok());
        let [Type::Array(elem)] = &y.cell_lower()[..] else { panic!() };
        let Type::TVar(twin) = &**elem else { panic!() };
        assert!(!twin.same_cell(&x));
        assert_eq!(twin.level().depth(), 0);
        // and what flows into the inner one reaches the twin
        assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
        assert_eq!(shown(&twin.cell_lower()), ["i64"]);
        assert!(!s.attempt(&env, &ty, &parsed(&env, "Array<string>")));
        assert!(s.constrain(&env, &ty, &parsed(&env, "Array<[i64, null]>")).is_ok());
    }

    #[test]
    fn a_declared_variable_is_its_bounds_and_takes_none() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var_at("a", 1);
        a.cell().write().above.push_declared(parsed(&env, "[i64, null]"));
        let _gate = a.open_rigid();
        assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, string, null]")).is_ok());
        assert!(!s.attempt(&env, &ta, &parsed(&env, "i64")));
        assert!(!s.attempt(&env, &parsed(&env, "i64"), &ta));
        assert!(a.cell_lower().is_empty());
        // its own values may flow out to an outer cell; a value from
        // outside may not be taken for one of its
        let (y, ty) = var("y");
        assert!(s.constrain(&env, &ta, &ty).is_ok());
        assert!(
            !y.cell_lower().iter().any(|l| matches!(l, Type::TVar(v) if v.same_cell(&a)))
        );
        let (_, tz) = var("z");
        assert!(s.constrain(&env, &tz, &ta).is_err());
    }

    #[test]
    fn a_union_with_one_open_member_gives_it_what_the_others_do_not_take() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var("a");
        let opt = over(&env, "['a, null]", &[("a", &ta)]);
        assert!(s.constrain(&env, &parsed(&env, "null"), &opt).is_ok());
        assert!(a.cell_lower().is_empty());
        assert!(s.constrain(&env, &parsed(&env, "[i64, null]"), &opt).is_ok());
        assert_eq!(shown(&a.cell_lower()), ["i64"]);
    }

    #[test]
    fn what_one_cell_passes_to_an_open_member_arrives_as_one_feeder() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((_, te), (a, ta)) = (var("e"), var("a"));
        assert!(s.constrain(&env, &parsed(&env, "i64"), &te).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "Array<i64>"), &te).is_ok());
        let opt = over(&env, "['a, null]", &[("a", &ta)]);
        assert!(s.constrain(&env, &te, &opt).is_ok());
        assert_eq!(a.cell_lower().len(), 2);
    }

    #[test]
    fn a_choice_between_two_members_is_held() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((a, ta), (_, tx)) = (var("a"), var("x"));
        let both = over(&env, "[Array<'a>, Array<string>]", &[("a", &ta)]);
        let one = over(&env, "Array<'x>", &[("x", &tx)]);
        assert!(s.constrain(&env, &one, &both).is_ok());
        assert!(a.cell_lower().is_empty());
        assert_eq!(s.held.len(), 1);
        // a failed try takes back what it held
        assert!(!s.attempt(
            &env,
            &over(&env, "(Array<'x>, i64)", &[("x", &tx)]),
            &over(&env, "([Array<'a>, Array<string>], string)", &[("a", &ta)])
        ));
        assert_eq!(s.held.len(), 1);
    }

    fn fixed(v: &TVar) -> String {
        v.binding().map(|t| t.to_string()).unwrap_or_else(|| "open".into())
    }

    #[test]
    fn a_cell_is_fixed_to_what_flows_into_it() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((join, tj), (one, to)) = (var("j"), var("o"));
        for t in ["i64", "string"] {
            assert!(s.constrain(&env, &parsed(&env, t), &tj).is_ok())
        }
        // one of the values a cell of one type takes may hold the others
        for t in ["i64", "[i64, null]"] {
            assert!(s.constrain(&env, &parsed(&env, t), &to).is_ok())
        }
        assert!(s.finish(&env).is_ok());
        assert_eq!(fixed(&join), "[i64, string]");
        assert_eq!(fixed(&one), "[i64, null]");
    }

    #[test]
    fn a_cell_holds_the_union_of_what_flows_into_it() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (t, tt) = var("t");
        for t in ["i64", "string"] {
            assert!(s.constrain(&env, &parsed(&env, t), &tt).is_ok())
        }
        assert!(s.finish(&env).is_ok());
        assert_eq!(fixed(&t), "[i64, string]");
        // through another cell too
        let mut s = Solving::default();
        let ((_, te), (p, tp)) = (var("e"), var("p"));
        for t in ["i64", "string"] {
            assert!(s.constrain(&env, &parsed(&env, t), &te).is_ok())
        }
        assert!(s.constrain(&env, &te, &tp).is_ok());
        assert!(s.finish(&env).is_ok());
        assert_eq!(fixed(&p), "[i64, string]");
    }

    #[test]
    fn a_cell_nothing_flows_into_is_what_its_uses_demand() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((a, ta), (b, tb), (c, _), (d, td)) =
            (var("a"), var("b"), var("c"), var("d"));
        s.declare(&a, Type::Bound(Bound::Concrete));
        s.declare(&b, Type::Bound(Bound::Concrete));
        assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, string]")).is_ok());
        assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, null]")).is_ok());
        assert!(s.constrain(&env, &tb, &parsed(&env, "Array<i64>")).is_ok());
        assert!(s.constrain(&env, &td, &parsed(&env, "Array<i64>")).is_ok());
        s.track(&c);
        assert!(s.finish(&env).is_ok());
        assert_eq!(fixed(&a), "i64");
        assert_eq!(fixed(&b), "Array<i64>");
        assert_eq!(fixed(&c), "_");
        assert_eq!(fixed(&d), "_");
    }

    #[test]
    fn each_use_of_a_scheme_has_cells_of_its_own() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let (a, ta) = var_at("a", 1);
        s.track(&a);
        let id = over(&env, "fn(x: 'a) -> 'a", &[("a", &ta)]);
        assert!(s.generalize(&env, &id, 0, mark).is_ok());
        assert!(!a.is_bound());
        let ((r0, t0), (r1, t1)) = (var("r"), var("r"));
        for (arg, out) in [("i64", &t0), ("string", &t1)] {
            let call = over(&env, &format!("fn(x: {arg}) -> 'r"), &[("r", out)]);
            let f = s.instantiate(&id, 0, Level::TOP);
            assert!(s.constrain(&env, &f, &call).is_ok())
        }
        assert!(s.finish(&env).is_ok());
        assert_eq!((fixed(&r0), fixed(&r1)), ("i64".into(), "string".into()));
        assert!(!a.is_bound());
    }

    #[test]
    fn what_a_definition_leaves_undecided_its_instance_decides() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let ((a, ta), (x, tx)) = (var_at("a", 1), var_at("x", 1));
        // an operand of arithmetic in the definition takes its parameter
        // and an i64: it is one numeric type in each instance
        s.track(&a);
        s.declare(&x, Type::Bound(crate::typ::Bound::Singleton));
        assert!(s.constrain(&env, &ta, &tx).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
        let f = over(&env, "fn(p: 'a) -> i64", &[("a", &ta)]);
        assert!(s.generalize(&env, &f, 0, mark).is_ok());
        assert!(!x.is_bound());
        let ok = s.instantiate(&f, 0, Level::TOP);
        assert!(s.constrain(&env, &ok, &parsed(&env, "fn(p: i64) -> i64")).is_ok());
        assert!(s.finish(&env).is_ok());
        let no = s.instantiate(&f, 0, Level::TOP);
        assert!(s.constrain(&env, &no, &parsed(&env, "fn(p: f64) -> i64")).is_ok());
        assert!(s.finish(&env).is_err());
    }

    #[test]
    fn a_held_choice_is_made_when_its_type_is_decided() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((a, ta), (x, tx)) = (var("a"), var("x"));
        let both = over(&env, "[Array<'a>, Array<string>]", &[("a", &ta)]);
        let one = over(&env, "Array<'x>", &[("x", &tx)]);
        assert!(s.constrain(&env, &one, &both).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
        assert!(s.finish(&env).is_ok());
        assert_eq!((fixed(&x), fixed(&a)), ("i64".into(), "i64".into()));
    }

    #[test]
    fn a_use_meets_each_value_as_it_arrives() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((_, tv), (out, to)) = (var("v"), var("out"));
        let read =
            super::Use::Field { field: ArcStr::from("a"), out: to.clone(), write: false };
        assert!(s.watch(&env, &tv, read).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "{a: i64, b: string}"), &tv).is_ok());
        assert_eq!(shown(&out.cell_lower()), ["i64"]);
        assert!(!s.attempt(&env, &parsed(&env, "{b: string}"), &tv));
        // a call, of a cell that turns out to be a function
        let ((_, tf), (r, tr)) = (var("f"), var("r"));
        let args = [(None, parsed(&env, "i64"))];
        let (_, raised) = var("raised");
        let call = super::Use::Call {
            args: args.into_iter().collect(),
            out: tr,
            throws: raised,
        };
        assert!(s.watch(&env, &tf, call).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "fn(x: i64) -> string"), &tf).is_ok());
        assert_eq!(shown(&r.cell_lower()), ["string"]);
        assert!(!s.attempt(&env, &parsed(&env, "fn(x: string) -> string"), &tf));
    }

    #[test]
    fn a_use_nothing_reaches_is_each_instances() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let ((p, tp), (o, to)) = (var_at("p", 1), var_at("o", 1));
        s.track(&p);
        s.track(&o);
        let (field, from) = (ArcStr::from("a"), to.clone());
        let read = super::Use::Field { field, out: from, write: false };
        assert!(s.watch(&env, &tp, read).is_ok());
        let f = over(&env, "fn(p: 'p) -> 'o", &[("p", &tp), ("o", &to)]);
        assert!(s.generalize(&env, &f, 0, mark).is_ok());
        let ok = s.instantiate(&f, 0, Level::TOP);
        let has = parsed(&env, "fn(p: {a: i64}) -> i64");
        assert!(s.constrain(&env, &ok, &has).is_ok() && s.finish(&env).is_ok());
        let no = s.instantiate(&f, 0, Level::TOP);
        let lacks = parsed(&env, "fn(p: {b: i64}) -> i64");
        assert!(s.constrain(&env, &no, &lacks).is_err() || s.finish(&env).is_err());
    }

    #[test]
    fn a_select_gives_each_arm_what_its_pattern_admits() {
        use super::{Arm, Pat, Use};
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((n, tn), (r, tr)) = (var("n"), var("r"));
        let arms = vec![
            Arm {
                pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(Some(n.clone())))),
                guarded: false,
            },
            Arm { pat: Pat::Any(Some(r.clone())), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        let scrutinee = parsed(&env, "[i64, string, null]");
        assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_ok());
        assert_eq!(shown(&n.cell_lower()), ["i64"]);
        assert_eq!(shown(&r.cell_lower()), ["[null, string]"]);
        assert!(s.finish(&env).is_ok());
        let _ = (tn, tr);
    }

    #[test]
    fn a_select_must_take_every_value_and_have_no_dead_arm() {
        use super::{Arm, Pat, Use};
        let (env, _) = typed(&[], "null");
        let test = |t: &str| Arm {
            pat: Pat::Test(parsed(&env, t), Box::new(Pat::Any(None))),
            guarded: false,
        };
        let mut s = Solving::default();
        let id = s.select(vec![test("i64")], ArcStr::from("here"));
        let scrutinee = parsed(&env, "[i64, string]");
        assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_err());
        let mut s = Solving::default();
        let id = s.select(vec![test("i64"), test("string")], ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "i64"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_err());
        // a test admits what the run time cannot tell from it
        let mut s = Solving::default();
        let (v, _) = var("v");
        let arm = Arm {
            pat: Pat::Test(parsed(&env, "&i64"), Box::new(Pat::Any(Some(v.clone())))),
            guarded: false,
        };
        let id = s.select(vec![arm], ArcStr::from("here"));
        let scrutinee = parsed(&env, "[&i64, &string]");
        assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_ok());
        assert_eq!(shown(&v.cell_lower()), ["&[i64, string]"]);
    }

    #[test]
    fn arithmetic_over_one_declared_variable() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((a, ta), (sum, ts)) = (var_at("a", 1), var_at("s", 1));
        s.declare(&a, parsed(&env, "[i64, f64]"));
        let _gate = a.open_rigid();
        assert!(s.constrain(&env, &ta, &ts).is_ok());
        assert!(s.constrain(&env, &ts, &ta).is_ok());
        s.constrain(&env, &ts, &parsed(&env, "[i64, f64]")).unwrap();
        let _ = sum;
    }

    #[test]
    fn unmade_cell_stays_bottom_while_checking_transitive_ordered_bound() {
        let (env, _) = typed(&[], "null");
        // x <= join <= Ordered, x <= ret <= [i64, fn(y: i64) -> i64] => accepted, x = _
        let mut s = Solving::default();
        let ((x, tx), (join, tj), (ret, tr)) = (var("x"), var("join"), var("ret"));
        s.track(&x);
        s.track(&join);
        s.track(&ret);
        s.declare(&join, Type::Bound(Bound::Ordered));
        s.constrain(&env, &tx, &tj).unwrap();
        s.constrain(&env, &tx, &tr).unwrap();
        s.constrain(&env, &tr, &parsed(&env, "[i64, fn(y: i64) -> i64]")).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&x), "_");

        // When no member satisfies the transitive predicate on a non-copied
        // unmade cell, fixing must still refuse the contradictory demand.
        let mut s = Solving::default();
        let ((x, tx), (join, tj), (ret, tr)) = (var("x"), var("join"), var("ret"));
        s.track(&x);
        s.track(&join);
        s.track(&ret);
        s.declare(&join, Type::Bound(Bound::Ordered));
        s.constrain(&env, &tx, &tj).unwrap();
        s.constrain(&env, &tx, &tr).unwrap();
        s.constrain(&env, &tr, &parsed(&env, "fn(y: i64) -> i64")).unwrap();
        assert!(s.finish(&env).is_err());
    }

    #[test]
    fn copied_unmade_cell_falls_back_to_bottom_on_whole_union_discernible_collision() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let ((x, tx), (join, tj), (ret, tr)) =
            (var_at("x", 1), var_at("join", 1), var_at("ret", 1));
        s.track(&x);
        s.track(&join);
        s.track(&ret);
        s.declare(&join, Type::Bound(Bound::Discernible));
        s.constrain(&env, &tx, &tj).unwrap();
        s.constrain(&env, &tx, &tr).unwrap();
        let f = over(&env, "fn(x: 'x) -> 'r", &[("x", &tx), ("r", &tr)]);
        s.generalize(&env, &f, 0, mark).unwrap();
        let at = parsed(&env, "fn(x: _) -> [fn(i64) -> i64, fn(string) -> string]");
        let copies = super::instance(&env, &f, &at, &[]).unwrap();
        let x_copy = copies.get(&x.cell_addr()).expect("copied x");
        assert_eq!(fixed(x_copy), "_");
    }

    #[test]
    fn made_cell_does_not_drop_non_data_union_members() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (x, tx) = var("x");
        s.track(&x);
        s.declare(&x, Type::Bound(Bound::Concrete));
        s.declare(&x, Type::Bound(Bound::Data));
        s.constrain(&env, &tx, &parsed(&env, "[i64, fn(y: i64) -> i64]")).unwrap();
        assert!(s.finish(&env).is_err());
    }

    #[test]
    fn bottom_bound_feeder_stays_undecided_and_settled_keeps_demanded_binding() {
        let (env, _) = typed(&[], "null");
        let mut outer = Solving::default();
        let (d, td) = var("d");
        outer.track(&d);
        outer.declare(&d, Type::Bound(Bound::Singleton));
        let mark = outer.mark();
        let ((join, tj), (a, ta)) = (var_at("join", 1), var_at("a", 1));
        outer.track(&join);
        outer.track(&a);
        outer.declare(&a, Type::Bound(Bound::Concrete));
        // `d <= a` is recorded while `d` is still open; `join` is reached first
        // from `f`, so `instance` creates `join`'s copy before `a`'s copy.
        outer.constrain(&env, &td, &ta).unwrap();
        outer.constrain(&env, &ta, &parsed(&env, "[i64, f64]")).unwrap();
        outer.constrain(&env, &ta, &tj).unwrap();
        outer.constrain(&env, &parsed(&env, "string"), &tj).unwrap();
        let f = over(&env, "fn() -> Array<'j>", &[("j", &tj)]);
        outer.generalize(&env, &f, 0, mark).unwrap();
        outer.finish(&env).unwrap();
        assert_eq!(fixed(&d), "_");
        assert!(!decided(&a));

        let at = parsed(&env, "fn() -> Array<[i64, f64, string]>");
        let copies = super::instance(&env, &f, &at, &[]).unwrap();
        let a_copy = copies.get(&a.cell_addr()).expect("copied a");
        let join_copy = copies.get(&join.cell_addr()).expect("copied join");
        assert_eq!(fixed(a_copy), "[i64, f64]");
        assert_eq!(fixed(join_copy), "[i64, f64, string]");
    }

    #[test]
    fn unread_routed_downstream_keeps_upstream_cell_at_bottom() {
        use select::{Arm, Pat};
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let ((tmp, ttmp), (x, tx)) = (var("tmp"), var("x"));
        s.track(&tmp);
        s.track(&x);
        let arms = vec![
            Arm {
                pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(None))),
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        s.watch(&env, &tx, Use::Select(id)).unwrap();
        s.constrain(&env, &ttmp, &tx).unwrap();
        s.constrain(&env, &tx, &parsed(&env, "fn(i64) -> _")).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&tmp), "_");
        assert_eq!(fixed(&x), "_");
    }

    #[test]
    fn waiting_select_pattern_bindings_quantify_for_each_instance() {
        use select::{Arm, Pat};
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let ((p, tp), (r, tr), (out, tout)) =
            (var_at("p", 1), var_at("r", 1), var_at("out", 1));
        s.track(&p);
        s.track(&r);
        s.track(&out);
        let id = s.select(
            vec![
                Arm {
                    pat: Pat::Tuple(
                        None,
                        vec![
                            Pat::Any(Some(r.clone())),
                            Pat::LitVal(parsed(&env, "i64"), netidx_value::Value::I64(1)),
                        ],
                    ),
                    guarded: false,
                },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        let pair =
            Type::Tuple(crate::GcSlice::from_iter([tp.clone(), parsed(&env, "i64")]));
        s.watch(&env, &pair, Use::Select(id)).unwrap();
        s.constrain(&env, &tr, &tout).unwrap();
        let f = over(&env, "fn(p: 'p) -> 'out", &[("p", &tp), ("out", &tout)]);
        s.generalize(&env, &f, 0, mark).unwrap();
        assert!(super::quantified(&r));
        assert!(r.level().is_generic());

        let ((r0, t0), (r1, t1)) = (var("r0"), var("r1"));
        for (arg, ret) in [("i64", &t0), ("string", &t1)] {
            let call = over(&env, &format!("fn(p: {arg}) -> 'ret"), &[("ret", ret)]);
            let inst = s.instantiate(&f, 0, Level::TOP);
            s.constrain(&env, &inst, &call).unwrap();
        }
        s.finish(&env).unwrap();
        assert_eq!(fixed(&r0), "i64");
        assert_eq!(fixed(&r1), "string");
        assert!(!r.is_bound());
    }

    #[test]
    fn absorb_shifts_select_and_routed_uses_across_cells_chains_and_kept() {
        use super::{Chained, Kept, known_mut, uses};
        use select::{Arm, Pat};
        let (env, _) = typed(&[], "null");
        let mut outer = Solving::default();
        let outer_id = outer.select(
            vec![Arm { pat: Pat::Any(None), guarded: false }],
            ArcStr::from("outer"),
        );
        assert_eq!(outer_id, 0);

        let (kept_cell, _) = var("kept_cell");
        let mut task = Solving::default();
        let task_id = task.select(
            vec![Arm { pat: Pat::Any(None), guarded: false }],
            ArcStr::from("task"),
        );
        assert_eq!(task_id, 0);
        let tmpl = task.selects[task_id].template.clone();

        let (own_cell, _) = var("own_cell");
        task.track(&own_cell);
        known_mut(&own_cell, |k| {
            k.uses.push((Use::Routed(task_id, tmpl.clone()), false, None));
            k.uses.push((Use::Routed(usize::MAX, tmpl.clone()), false, None));
        });
        task.chains
            .push((Chained::Read(Use::Select(task_id), parsed(&env, "i64")), None));
        task.kept.push((
            kept_cell.clone(),
            Kept::Use(Use::Routed(task_id, tmpl.clone()), false, None),
        ));

        outer.absorb(task);
        let own_ids: Vec<usize> = uses(&own_cell)
            .into_iter()
            .filter_map(|(u, _, _)| match u {
                Use::Routed(id, _) => Some(id),
                _ => None,
            })
            .collect();
        assert_eq!(own_ids, vec![1, usize::MAX]);
        let kept_ids: Vec<usize> = uses(&kept_cell)
            .into_iter()
            .filter_map(|(u, _, _)| match u {
                Use::Routed(id, _) => Some(id),
                _ => None,
            })
            .collect();
        assert_eq!(kept_ids, vec![1]);
        assert!(matches!(&outer.chains[0].0, Chained::Read(Use::Select(1), _)));
    }

    #[test]
    fn extrude_respects_polarity_across_mut_ref_abstract_app_and_typedef_variance() {
        let (env, _) = typed(
            &[
                ("Consumer<'a>", "fn('a) -> i64"),
                ("MutBox<'a>", "&mut 'a"),
                ("Maybe<'a>", "['a, null]"),
                ("Mixed<'a>", "['a, fn('a) -> i64]"),
            ],
            "null",
        );
        // Rigid 'a escaping through &mut 'a, Consumer<'a>, MutBox<'a>, Mixed<'a>, or App is refused.
        for ty in ["&mut 'a", "Consumer<'a>", "MutBox<'a>", "Mixed<'a>"] {
            let mut s = Solving::default();
            let (outer, t_outer) = var("outer");
            let (a, ta) = var_at("a", 1);
            let _gate = a.open_rigid();
            let t = over(&env, ty, &[("a", &ta)]);
            let err = s.constrain(&env, &t, &t_outer);
            assert!(err.is_err(), "{ty} with rigid 'a must not escape to depth 0");
            let _ = outer;
        }
        // Abstract<&mut 'a> and App<'c, 'a> with rigid 'a must not escape.
        {
            let mut s = Solving::default();
            let (_, t_outer) = var("outer");
            let (a, ta) = var_at("a", 1);
            let _gate = a.open_rigid();
            let abs = Type::Abstract {
                id: crate::typ::AbstractId::of(&crate::expr::ModPath::root(), "Box"),
                params: crate::GcSlice::from_iter([ta.clone()]),
            };
            assert!(s.constrain(&env, &abs, &t_outer).is_err());
            let (c, tc) = var_at("c", 1);
            let _cgate = c.open_rigid();
            let app = Type::App(crate::Gc::new(tc), crate::Gc::new(ta));
            assert!(s.constrain(&env, &app, &t_outer).is_err());
        }
        // Covariant walked typedef Maybe<'a> still extrudes covariantly (no false refusal).
        {
            let mut s = Solving::default();
            let (_, t_outer) = var("outer");
            let (a, ta) = var_at("a", 1);
            let _gate = a.open_rigid();
            let t = over(&env, "Maybe<'a>", &[("a", &ta)]);
            assert!(s.constrain(&env, &t, &t_outer).is_ok());
        }
    }

    #[test]
    fn fix_in_terminates_on_quantified_cells() {
        use super::known_mut;
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (q, tq) = var("q");
        known_mut(&q, |k| k.quantified = true);
        q.generalize();
        s.fix_in(&env, &tq).unwrap();
        assert!(!q.is_bound());
    }

    #[test]
    fn below_union_and_set_below_set_match_primitive_map() {
        use netidx_value::Typ;
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let map_prim = Type::Primitive(Typ::Map.into());
        let map_concrete = parsed(&env, "Map<string, bool>");
        let i64_ty = parsed(&env, "i64");
        let (b, tb) = var("b");
        s.track(&b);
        let lhs =
            Type::Set(crate::GcSlice::from_iter([map_concrete.clone(), i64_ty.clone()]));
        let rhs = Type::Set(crate::GcSlice::from_iter([map_prim.clone(), tb.clone()]));
        s.constrain(&env, &lhs, &rhs).unwrap();
        s.constrain(
            &env,
            &map_concrete,
            &Type::Set(crate::GcSlice::from_iter([map_prim, i64_ty.clone()])),
        )
        .unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&b), "i64");
    }

    #[test]
    fn labeled_call_on_open_cell_respects_function_subtyping_against_upper_bound() {
        let (env, _) = typed(&[], "null");
        let make_call = |d_ty: &str, pos_ty: &str| {
            let (r, tr) = var("r");
            let (_, te) = var("e");
            let u = Use::Call {
                args: smallvec::smallvec![
                    (Some(ArcStr::from("d")), parsed(&env, d_ty)),
                    (None, parsed(&env, pos_ty)),
                ],
                out: tr,
                throws: te,
            };
            (r, u)
        };

        // Upper bound before labeled call, and labeled call before upper bound.
        for upper_first in [true, false] {
            let mut s = Solving::default();
            let (_, tg) = var("g");
            let (r1, tr1) = var("r1");
            let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
            let (r2, call) = make_call("i64", "i64");
            if upper_first {
                s.constrain(&env, &tg, &upper).unwrap();
                s.watch(&env, &tg, call).unwrap();
            } else {
                s.watch(&env, &tg, call).unwrap();
                s.constrain(&env, &tg, &upper).unwrap();
            }
            s.constrain(&env, &parsed(&env, "fn(?#d: i64 = i64, x: i64) -> i64"), &tg)
                .unwrap();
            s.finish(&env).unwrap();
            assert_eq!(fixed(&r1), "i64");
            assert_eq!(fixed(&r2), "i64");
        }

        // Contravariant parameter widening is permitted on subtype arrival.
        {
            let mut s = Solving::default();
            let (_, tg) = var("g");
            let (r1, tr1) = var("r1");
            let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
            let (r2, call) = make_call("i64", "string");
            s.constrain(&env, &tg, &upper).unwrap();
            s.watch(&env, &tg, call).unwrap();
            s.constrain(
                &env,
                &parsed(&env, "fn(?#d: i64 = i64, x: [i64, string]) -> i64"),
                &tg,
            )
            .unwrap();
            s.finish(&env).unwrap();
            assert_eq!(fixed(&r1), "i64");
            assert_eq!(fixed(&r2), "i64");
        }

        // Plain fn, wrong label type, and required label must all be refused on arrival.
        for bad in [
            "fn(x: i64) -> i64",
            "fn(?#d: string = string, x: i64) -> i64",
            "fn(#d: i64, x: i64) -> i64",
        ] {
            let mut s = Solving::default();
            let (_, tg) = var("g");
            let (_, tr1) = var("r1");
            let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
            let (_, call) = make_call("i64", "i64");
            s.constrain(&env, &tg, &upper).unwrap();
            s.watch(&env, &tg, call).unwrap();
            assert!(
                s.constrain(&env, &parsed(&env, bad), &tg).is_err(),
                "expected refusal for {bad}"
            );
        }

        // Positional arity conflict against upper bound is refused immediately.
        {
            let mut s = Solving::default();
            let (_, tg) = var("g");
            let (_, tr1) = var("r1");
            let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
            s.constrain(&env, &tg, &upper).unwrap();
            let (_, tr2) = var("r2");
            let (_, te2) = var("e2");
            let too_many = Use::Call {
                args: smallvec::smallvec![
                    (Some(ArcStr::from("d")), parsed(&env, "i64")),
                    (None, parsed(&env, "i64")),
                    (None, parsed(&env, "i64")),
                ],
                out: tr2,
                throws: te2,
            };
            assert!(s.watch(&env, &tg, too_many).is_err());
        }

        // Demand-fixed Function cell checks unmet Use::Call when fixed.
        {
            let mut s = Solving::default();
            let (q, tq) = var("q");
            s.declare(&q, Type::Bound(Bound::Function));
            let (r, call) = make_call("i64", "i64");
            s.constrain(&env, &tq, &parsed(&env, "fn(#d: i64, x: i64) -> i64")).unwrap();
            s.watch(&env, &tq, call).unwrap();
            s.finish(&env).unwrap();
            assert_eq!(fixed(&r), "i64");
        }
        {
            let mut s = Solving::default();
            let (q, tq) = var("q");
            s.declare(&q, Type::Bound(Bound::Function));
            let (_, call) = make_call("i64", "i64");
            s.constrain(&env, &tq, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
            s.watch(&env, &tq, call).unwrap();
            assert!(s.finish(&env).is_err());
        }
    }

    #[test]
    fn trying_rolls_back_met_use_made_demanded() {
        use super::{Kept, demanded, uses};
        let is_made = |v: &TVar| v.peek(|c| c.solving.as_ref().is_some_and(|k| k.made));
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (w, tw) = var("w");
        let (r, tr) = var("r");
        s.track(&w);
        s.track(&r);
        let write_use = Use::Write { value: parsed(&env, "i64") };
        s.watch(&env, &tw, write_use).unwrap();
        assert_eq!(uses(&w).len(), 1);
        assert!(!uses(&w)[0].1);
        assert!(!is_made(&w));
        assert!(!demanded(&w));

        let ok = s.trying(false, |s| {
            let _ = s.write(&w, Kept::Made);
            let _ = s.write(&w, Kept::Demanded);
            s.constrain(&env, &tw, &parsed(&env, "&mut i64"))?;
            s.watch(
                &env,
                &tw,
                Use::Field { field: ArcStr::from("foo"), out: tr.clone(), write: false },
            )?;
            assert!(uses(&w)[0].1);
            assert_eq!(uses(&w).len(), 2);
            assert!(is_made(&w));
            assert!(demanded(&w));
            anyhow::bail!("abort probe")
        });
        assert!(!ok);
        assert_eq!(uses(&w).len(), 1);
        assert!(!uses(&w)[0].1);
        assert!(!is_made(&w));
        assert!(!demanded(&w));

        // After rollback, an incompatible upper bound is still rejected by the
        // restored unmet `Use::Write`.
        assert!(s.constrain(&env, &tw, &parsed(&env, "&mut string")).is_err());
    }

    #[test]
    fn unifies_checks_predicate_bounds_and_held_unions() {
        let (env, _) = typed(&[], "null");
        let (a, ta) = var("a");
        a.cell().write().above.push_declared(Type::Bound(Bound::Ordered));
        let lhs = over(&env, "Array<'a>", &[("a", &ta)]);
        let fn_arr = parsed(&env, "Array<fn(x: i64) -> i64>");
        let int_arr = parsed(&env, "Array<i64>");
        assert!(!super::unifies(&env, &[(&lhs, &fn_arr)]));
        assert!(super::unifies(&env, &[(&lhs, &int_arr)]));

        let (b, tb) = var("b");
        b.cell().write().above.push_declared(Type::Bound(Bound::Ordered));
        let u = over(&env, "[Array<'a>, Array<'b>]", &[("a", &ta), ("b", &tb)]);
        assert!(!super::unifies(&env, &[(&u, &fn_arr)]));
        assert!(super::unifies(&env, &[(&u, &int_arr)]));
    }

    #[test]
    fn standing_whole_memoizes_deep_dag() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (mut prev_v, mut prev_t) = var("c0");
        s.constrain(&env, &parsed(&env, "i64"), &prev_t).unwrap();
        for i in 1..=30 {
            let (v, tv) = var(&format!("c{i}"));
            let pair =
                Type::Tuple(crate::GcSlice::from_iter([prev_t.clone(), prev_t.clone()]));
            s.constrain(&env, &pair, &tv).unwrap();
            prev_v = v;
            prev_t = tv;
        }
        let whole = super::standing_whole(&prev_t);
        assert!(matches!(whole, Type::Tuple(ref ts) if ts.len() == 2));
        let _ = prev_v;
    }

    #[test]
    fn iterative_reach_and_extrude_handle_deep_chains() {
        let h = std::thread::Builder::new()
            .stack_size(512 * 1024)
            .spawn(|| {
                let (env, _) = typed(&[], "null");
                // Deep chain generalized (`reach_above`) and instantiated (`reach`).
                let mut s = Solving::default();
                let mark = s.mark();
                let (x, mut prev) = var_at("a0", 1);
                s.track(&x);
                for i in 1..=6000 {
                    let (v, tv) = var_at(&format!("a{i}"), 1);
                    s.track(&v);
                    let pair = Type::Tuple(crate::GcSlice::from_iter([
                        prev,
                        parsed(&env, "i64"),
                    ]));
                    s.constrain(&env, &pair, &tv).unwrap();
                    prev = tv;
                }
                let f =
                    over(&env, "fn(x: 'x) -> 'r", &[("x", &Type::TVar(x)), ("r", &prev)]);
                s.generalize(&env, &f, 0, mark).unwrap();
                let inst = s.instantiate(&f, 0, Level::TOP);
                assert!(matches!(inst, Type::Fn(_)));

                // Deep chain extruded from depth 1 to depth 0.
                let mut s2 = Solving::default();
                let (outer, t_outer) = var("outer");
                s2.track(&outer);
                let (y, mut cur) = var_at("b0", 1);
                s2.track(&y);
                for i in 1..=3000 {
                    let (v, tv) = var_at(&format!("b{i}"), 1);
                    s2.track(&v);
                    let pair = Type::Tuple(crate::GcSlice::from_iter([
                        cur,
                        parsed(&env, "i64"),
                    ]));
                    s2.constrain(&env, &pair, &tv).unwrap();
                    cur = tv;
                }
                s2.constrain(&env, &cur, &t_outer).unwrap();
            })
            .unwrap();
        h.join().unwrap();
    }

    #[test]
    fn absorb_replays_demanded_on_buffered_upper_and_use() {
        use super::{Keeps, Kept};
        for upper_before_absorb in [true, false] {
            let (env, _) = typed(&[], "null");
            let mut outer = Solving::default();
            let (x, tx) = var("x");
            outer.track(&x);
            let _ = outer.write(&x, Kept::Made);
            outer.declare(&x, Type::Bound(Bound::Concrete));
            if upper_before_absorb {
                outer.constrain(&env, &tx, &parsed(&env, "{foo: i64}")).unwrap();
            }

            // Simulate a child module task watching `x.foo` (buffered into `kept`).
            let mut task = Solving { keeps: Keeps::All, ..Solving::default() };
            let (out, tout) = var("out");
            task.track(&out);
            task.watch(
                &env,
                &tx,
                Use::Field { field: ArcStr::from("foo"), out: tout, write: false },
            )
            .unwrap();

            outer.absorb(task);
            if !upper_before_absorb {
                outer.constrain(&env, &tx, &parsed(&env, "{foo: i64}")).unwrap();
            }
            outer.finish(&env).unwrap();
            assert_eq!(fixed(&out), "i64");
        }
    }

    #[test]
    fn defaults_on_type_app_attaches_to_ctor_cell_and_replays() {
        use crate::{
            SourcePosition,
            env::{ImplDef, Map, TraitMethodRef, TraitMethodSig},
            expr::{ModPath, Origin},
        };
        use triomphe::Arc;

        let (mut env, _) = typed(&[], "null");
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let sig_t = parsed(&env, "fn(?#d: 'a, s: self<'a>) -> 'a");
        let Type::Fn(sig_ft) = &sig_t else { panic!() };
        let def = env
            .deftrait(
                &root,
                &ArcStr::from("C"),
                &[],
                false,
                std::iter::once(TraitMethodSig {
                    name: ArcStr::from("m"),
                    pos: pos.clone(),
                    typ: sig_ft.clone(),
                    self_index: Some(1),
                    requires: Arc::from_iter([]),
                }),
                None,
                pos.clone(),
                ori.clone(),
            )
            .unwrap();
        let impl_fn = parsed(&env, "fn(?#d: i64 = i64, s: Array<'a>) -> 'a");
        let m_bind =
            env.bind_variable(&root, "__impl_m", impl_fn, pos.clone(), ori.clone()).id;
        let mut methods = Map::new();
        methods.insert_cow(compact_str::CompactString::from("m"), m_bind);
        env.register_impl(Arc::new(ImplDef {
            trait_id: def.id,
            trait_anchor: def.anchor,
            target: parsed(&env, "Array<'_>"),
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori,
        }))
        .unwrap();

        let method = TraitMethodRef { trait_id: def.id, index: 0 };
        let c_trait = parsed(&env, "C");

        for (elem, expect_ok) in [("i64", true), ("string", false)] {
            let mut s = Solving::default();
            let mark = s.mark();
            let (c, tc) = var_at("c", 1);
            s.track(&c);
            c.cell().write().above.push_declared(c_trait.clone());
            let gate = c.open_rigid();
            let elem_t = parsed(&env, elem);
            let app =
                Type::App(crate::Gc::new(tc.clone()), crate::Gc::new(elem_t.clone()));
            let u = Use::Defaults {
                method,
                name: ArcStr::from("m"),
                labels: smallvec::smallvec![(ArcStr::from("d"), elem_t.clone())],
                level: c.level(),
            };
            s.watch(&env, &app, u).unwrap();
            let f = over(&env, "fn(s: 'app) -> 'r", &[("app", &app), ("r", &elem_t)]);
            s.generalize(&env, &f, 0, mark).unwrap();
            drop(gate);
            s.own(&c);
            let inst = s.instantiate(&f, 0, Level::TOP);
            let call = parsed(&env, &format!("fn(Array<{elem}>) -> {elem}"));
            let res = s.constrain(&env, &inst, &call).and_then(|()| s.finish(&env));
            assert_eq!(res.is_ok(), expect_ok, "elem={elem}, res={res:?}");
        }
    }

    #[test]
    fn copy_frozen_keeps_copied_var_fed_by_negative_upper_edge() {
        use super::known_mut;
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let (x, tx) = var_at("_x", 1);
        let (a, ta) = var_at("a", 1);
        s.track(&x);
        s.track(&a);
        // Simulate a copied declared variable `a` reached only via `x <= a`
        // (an upper bound on negative parameter `x`, with empty `a.lower`).
        known_mut(&a, |k| k.copied = true);
        x.cell().write().above.push_upper(ta.clone());
        let inner = over(&env, "fn(x: 'x) -> 'a", &[("x", &tx), ("a", &ta)]);
        let outer = over(&env, "fn(k: i64) -> 'r", &[("r", &inner)]);
        s.generalize(&env, &outer, 0, mark).unwrap();
        let inst = s.instantiate(&outer, 0, Level::TOP);
        let call = parsed(&env, "fn(k: i64) -> fn(x: string) -> string");
        s.constrain(&env, &inst, &call).unwrap();
        s.finish(&env).unwrap();
    }
}
