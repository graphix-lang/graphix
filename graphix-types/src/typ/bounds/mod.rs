//! Inference by bounds. While a definition is checked no variable is
//! bound: what flows into a variable is a lower bound of its cell, what a
//! use demands of it an upper bound (a constraint), and each new bound is
//! met with the bounds already on the other side, so the bounds are always
//! consistent with each other.

use crate::{
    Gc, GcSlice, SourcePosition,
    env::{Env, TraitMethodRef},
    expr::{At, Expr, ModPath, Origin},
    gc::Trace,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, DefaultType, FnType, Mutability, NodeKey, TVar, Type,
        cell_hash, node_addr, node_hash,
        setops::strictly_identical,
        tvar::{Level, ShortName, TaskId, bind_epoch, current_task},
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
    sync::LazyLock,
};
use triomphe::Arc;
use uses::chain_wait_cells;

mod copy;
mod fix;
mod generalize;
mod image;
mod relate;
mod select;
#[cfg(test)]
mod test;
mod uses;

pub(crate) use copy::holds_unowned;
pub use copy::{
    instance, instance_of_owned, instantiate, instantiate_through, specialize,
    undecided_owned,
};
pub(crate) use fix::refuse_bottom_type_directed;
pub use fix::{lookup_key_compared, settle_left};
pub(super) use relate::match_head;
pub(crate) use relate::meet_types;
pub use relate::{
    bounded_by_names, fits, match_head_concrete, method_typing, take, unifies,
};
pub use select::{Arm, FALSE, Pat, TRUE, Template, admitted, unsplit};
pub use uses::{
    check_open_member_no_error, raised_payload, strip, strip_payloads, strippable,
    strips_errors, strips_nothing,
};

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
        Type::TVar(tv) if tv.is_frozen() || tv.is_rigid() => false,
        Type::TVar(tv) => tv.peek(|c| {
            c.binding.is_none() && c.solving.as_ref().is_some_and(|k| !k.only_from())
        }),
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
    if v.is_frozen() {
        return;
    }
    let held = v.with_cell(|cell| {
        let mut c = cell.write();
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

    /// Replace occurrences of cell `old_addr` in `from` with `new_v` (if given
    /// and not already present), keeping `from_addrs` in sync.
    fn replace_from(&mut self, old_addr: usize, new_v: Option<TVar>) {
        if !self.has_from(old_addr) {
            return;
        }
        let mut insert = new_v.filter(|v| !self.has_from(v.cell_addr()));
        self.from.retain(|u| u.cell_addr() != old_addr);
        if let Some(set) = &mut self.from_addrs {
            set.remove(&old_addr);
        }
        if let Some(v) = insert.take() {
            self.push_from(v);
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

impl Made {
    pub(super) fn pos(&self) -> (i32, i32) {
        (self.1.line, self.1.column)
    }
}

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
    /// Cells with a `Use` referencing a non-generic cell at depth `d > 0`,
    /// bucketed at index `d - 1`.
    with_uses: SmallVec<[Vec<TVar>; 4]>,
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
    /// Cells proved `!made_at` during the active `fix_round`, invalidated on
    /// any new lower/feeder or type-directed bound.
    not_made: Option<LPooled<AHashSet<usize>>>,
    /// Cells proved to reach no written or predicate upper bounds during the
    /// active `fix_round`, invalidated on any upper/declared/non-⊥ write.
    empty_above: Option<LPooled<AHashSet<usize>>>,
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
    /// `(cell_addr, use)` currently being watched (cycle guard for [`Self::apply`]).
    watching: SmallVec<[(usize, Use); 4]>,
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
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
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

fn strict_bucket(t: &Type) -> Option<u64> {
    let mut h = AHasher::default();
    let t = shallow(t);
    match &t {
        Type::TVar(tv) => (0u8, tv.cell_addr()).hash(&mut h),
        Type::Ref(tr) => match tr.target() {
            super::RefTarget::Def(d) => (1u8, 0u8, d, tr.params.len()).hash(&mut h),
            super::RefTarget::Trait(d) => (1u8, 1u8, d, tr.params.len()).hash(&mut h),
            super::RefTarget::Open => return None,
        },
        Type::Variant(tag, args, _) => (2u8, tag, args.len()).hash(&mut h),
        Type::Primitive(p) => (3u8, p.bits()).hash(&mut h),
        Type::Abstract { id, params } => (4u8, id, params.len()).hash(&mut h),
        Type::Struct(fs) => (5u8, fs.len(), fs.first().map(|(n, ..)| n)).hash(&mut h),
        Type::Tuple(ts) => (6u8, ts.len()).hash(&mut h),
        Type::Fn(f) => (7u8, f.args.len(), f.vargs.is_some()).hash(&mut h),
        Type::Set(ms) => (8u8, ms.len()).hash(&mut h),
        Type::ByRef(m, _) => (9u8, m.tag()).hash(&mut h),
        other => (10u8, std::mem::discriminant(other)).hash(&mut h),
    }
    Some(h.finish())
}

/// Visited-type set compared by [`strictly_identical`] so distinct open `TVar`s
/// are never equated (unlike `Type::PartialEq`). Uses an inline linear scan for
/// small sets and upgrades to a pooled hash index past 8 entries.
struct TypeSeen {
    items: SmallVec<[Type; 4]>,
    index: Option<LPooled<AHashMap<u64, SmallVec<[usize; 2]>>>>,
    open_refs: SmallVec<[usize; 2]>,
}

impl TypeSeen {
    const HASH_THRESHOLD: usize = 8;

    fn new() -> Self {
        TypeSeen { items: SmallVec::new(), index: None, open_refs: SmallVec::new() }
    }

    fn as_slice(&self) -> &[Type] {
        &self.items
    }

    fn build_index(&mut self) {
        let mut map: LPooled<AHashMap<u64, SmallVec<[usize; 2]>>> = LPooled::take();
        self.open_refs.clear();
        for (i, item) in self.items.iter().enumerate() {
            match strict_bucket(item) {
                Some(h) => map.entry(h).or_default().push(i),
                None => self.open_refs.push(i),
            }
        }
        self.index = Some(map);
    }

    fn insert(&mut self, t: Type) -> bool {
        if self.contains(&t) {
            return false;
        }
        let idx = self.items.len();
        if self.index.is_none() && idx >= Self::HASH_THRESHOLD {
            self.build_index();
        }
        if let Some(map) = &mut self.index {
            match strict_bucket(&t) {
                Some(h) => map.entry(h).or_default().push(idx),
                None => self.open_refs.push(idx),
            }
        }
        self.items.push(t);
        true
    }

    fn contains(&self, t: &Type) -> bool {
        let Some(map) = &self.index else {
            return self.items.iter().any(|s| strictly_identical(s, t));
        };
        match strict_bucket(t) {
            Some(h) => {
                map.get(&h).is_some_and(|bucket| {
                    bucket.iter().any(|&i| strictly_identical(&self.items[i], t))
                }) || (matches!(shallow(t), Type::Ref(_))
                    && self
                        .open_refs
                        .iter()
                        .any(|&i| strictly_identical(&self.items[i], t)))
            }
            None => self.open_refs.iter().any(|&i| strictly_identical(&self.items[i], t)),
        }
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
/// ([`super::contains::TypeMismatch::noting_settled`]).
fn settled_told(env: &Env, b: &Type, e: anyhow::Error) -> anyhow::Error {
    match b {
        Type::TVar(tv) if tv.settled_bottom() => {
            super::contains::TypeMismatch::noting_settled(env, b, e)
        }
        _ => e,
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
    if v.is_frozen() {
        return f(&Known::default());
    }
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

/// `f` over what the solver keeps of the cell of `v`, a cell of the
/// definition being checked.
fn known_mut(v: &TVar, f: impl FnOnce(&mut Known)) {
    v.with_cell(|cell| f(cell.write().solving.get_or_insert_default()));
}

/// Whether an operation reads the type `v` stands for to know what to do:
/// it is bounded `Concrete` or `Function`.
fn reads_type(v: &TVar) -> bool {
    v.cell_above()
        .iter()
        .any(|c| matches!(c, Type::Bound(Bound::Concrete | Bound::Function)))
}

/// Whether `v` is an open cell with no bounds, no uses, and no feeders/sinks.
pub fn untouched_cell(v: &TVar) -> bool {
    if let Some((_, cons)) = v.frozen_parts() {
        return cons.is_empty();
    }
    v.peek(|c| {
        c.binding.is_none()
            && c.lower.is_empty()
            && c.above.is_empty()
            && c.solving.as_ref().is_none_or(|k| {
                k.uses.is_empty()
                    && k.feeders.is_empty()
                    && k.from.is_empty()
                    && k.sinks.is_empty()
            })
    })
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

/// Replay any queued outer-to-copy bounds on the running check before opening
/// rigid gates over newly instantiated cells.
pub fn drain_outer_replay(env: &Env) -> Result<()> {
    with(|s| s.drain_outer_replay(env)).unwrap_or(Ok(()))
}

/// A standalone solver that leaves cells from earlier tasks untouched so an
/// ephemeral epoch arena never leaks references into a longer-lived cell.
fn isolated() -> Solving {
    Solving { keeps: Keeps::Before(current_task()), ..Solving::default() }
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
    match t {
        Type::Bottom | Type::Any | Type::Primitive(_) | Type::Bound(_) => {
            return t.clone();
        }
        Type::TVar(tv) => match tv.binding() {
            None => return t.clone(),
            Some(b) => return ensure_sufficient(|| deep(&b)),
        },
        _ => {}
    }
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
    if t.is_tvar_free() {
        return t.clone();
    }
    map_cells_in(t, f, &mut LPooled::take(), false)
}

/// [`map_cells`] with the parts mapped so far, by address, which calls
/// with one `f` share. When `keep_settled_bottom` is true, cells settled to ⊥
/// stay undereferenced so later refusals can still name the settled binding.
fn map_cells_in(
    t: &Type,
    f: &mut impl FnMut(&TVar) -> Option<Type>,
    mapped: &mut AHashMap<usize, Option<Type>>,
    keep_settled_bottom: bool,
) -> Type {
    if t.is_tvar_free() {
        return t.clone();
    }
    // a part many places share is mapped once, and one nothing changes
    // in stays shared: `f` gives a cell the same answer wherever it is
    fn go(
        t: &Type,
        f: &mut impl FnMut(&TVar) -> Option<Type>,
        mapped: &mut AHashMap<usize, Option<Type>>,
        keep_settled_bottom: bool,
    ) -> Option<Type> {
        if t.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(_) if keep_settled_bottom && tv.settled_bottom() => None,
                Some(b) => {
                    let addr = tv.cell_addr();
                    if let Some(r) = mapped.get(&addr) {
                        return r.clone();
                    }
                    let r = Some(go(&b, f, mapped, keep_settled_bottom).unwrap_or(b));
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
                let r = t.cow_children(&mut |c| go(c, f, mapped, keep_settled_bottom));
                if let Some(a) = addr {
                    mapped.insert(a, r.clone());
                }
                r
            }
        })
    }
    go(t, f, mapped, keep_settled_bottom).unwrap_or_else(|| t.clone())
}

/// The unbound cells of `t`, each once, bound cells looked through;
/// declared variables inside their definition too where `rigid`.
fn cells_of(t: &Type, rigid: bool, out: &mut SmallVec<[TVar; 4]>) {
    if t.is_tvar_free() {
        return;
    }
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
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            // a ground cell reaches no open cell
            Type::TVar(tv) if tv.ground_now() => (),
            Type::TVar(tv) => match (tv.is_bound(), tv.is_rigid_cell()) {
                (true, _) => {
                    if self.seen.insert(tv.cell_addr()) {
                        for v in self.below(tv) {
                            let declared = v.is_rigid_cell();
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
    !v.is_frozen() && v.peek(|c| c.solving.as_ref().is_some_and(|k| k.quantified))
}

/// Whether `v` is an instance's copy of a scheme's variable
/// ([`Known::copied`]).
fn copied(v: &TVar) -> bool {
    !v.is_frozen() && v.peek(|c| c.solving.as_ref().is_some_and(|k| k.copied))
}

fn copied_formal(v: &TVar) -> bool {
    !v.is_frozen() && v.peek(|c| c.solving.as_ref().is_some_and(|k| k.copied_formal))
}

/// Whether `v` is a cell of the definition closing over `depth` that its
/// check left neither decided nor the scheme's.
fn open_own(v: &TVar, depth: u32) -> bool {
    if v.is_frozen() {
        return false;
    }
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
    !v.is_frozen() && v.peek(|c| c.solving.as_ref().is_some_and(|k| k.demanded))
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
    if v.is_frozen() {
        return SmallVec::new();
    }
    v.peek(|c| c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default())
}

/// Maximum depth of any open/rigid non-generic cell referenced by `u` (0 if none).
fn use_max_depth(u: &Use) -> u32 {
    let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
    u.each(&mut |t| cells_of(t, true, &mut cs));
    if let Use::Routed(_, of) = u {
        of.cells(&mut cs);
    }
    cs.iter()
        .filter(|c| !c.is_bound() && !c.level().is_generic())
        .map(|c| c.level().depth())
        .max()
        .unwrap_or(0)
}

/// The open cells produced by a use's output positions.
fn produced_outs(u: &Use) -> SmallVec<[TVar; 4]> {
    let mut outs = SmallVec::new();
    match u {
        Use::Field { out, .. }
        | Use::Index { out, .. }
        | Use::Element { out }
        | Use::With { out, .. } => {
            cells_of(out, false, &mut outs);
        }
        Use::Call { out, throws, .. } | Use::Method { out, throws, .. } => {
            cells_of(out, false, &mut outs);
            cells_of(throws, false, &mut outs);
        }
        Use::Defaults { labels, .. } => {
            for (_, t) in labels.iter() {
                cells_of(t, false, &mut outs);
            }
        }
        Use::Routed(_, of) => of.cells(&mut outs),
        Use::Write { .. } | Use::Select(_) => (),
    }
    outs.retain(|v: &mut TVar| !v.is_bound());
    outs
}

/// Whether an operation makes values at the type of `v`, or of a cell that
/// flows into it: a builtin's read, or the argument it hands a function.
fn made_at(v: &TVar) -> bool {
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
    while let Some(u) = work.pop() {
        if !seen.insert(u.cell_addr()) {
            continue;
        }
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

/// Whether a definition closing at `min` may fix `v`: an open cell of
/// its own, no scheme's variable.
fn fixes(v: &TVar, min: u32) -> bool {
    if v.is_frozen() {
        return false;
    }
    v.peek(|c| {
        c.binding.is_none()
            && c.rigid_gates == 0
            && !super::tvar::earlier_task(c)
            && !c.solving.as_ref().is_some_and(|k| k.quantified)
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

fn uses(v: &TVar) -> SmallVec<[(Use, bool, Option<Made>); 1]> {
    if v.is_frozen() {
        return SmallVec::new();
    }
    v.peek(|c| c.solving.as_ref().map(|k| k.uses.clone()).unwrap_or_default())
}

pub(in crate::typ) fn cell_uses(v: &TVar) -> SmallVec<[Use; 1]> {
    if v.is_frozen() {
        return SmallVec::new();
    }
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

impl Solving {
    /// Add `t` to the lower bounds of the cell of `v`, or to the upper
    /// ones, unless it is there; the bounds on the cell's other side where
    /// it was added. The bound may hold the cell, so nothing is compared
    /// under the cell's lock.
    fn record(&mut self, v: &TVar, t: &Type, lower: bool) -> Option<SmallVec<[Type; 1]>> {
        let had = v.peek(|c| if lower { c.lower.clone() } else { c.above.all().into() });
        if self.prints.among(&had, t) {
            return None;
        }
        match lower {
            true => {
                if v.is_frozen() {
                    v.check_frozen_write(Some(t));
                    return None;
                }
                let res = v.with_cell(|cell| {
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
                    Some(SmallVec::<[Type; 1]>::from(c.above.all()))
                });
                if res.is_some() {
                    self.not_made = None;
                }
                res
            }
            false => {
                if matches!(t, Type::Bound(Bound::Concrete | Bound::Function)) {
                    self.has_type_directed = true;
                }
                let lower = v.cell_lower();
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

    fn record_deep_use(&mut self, v: &TVar, depth: u32) {
        if depth == 0 {
            return;
        }
        let idx = (depth - 1) as usize;
        if self.with_uses.len() <= idx {
            self.with_uses.resize_with(idx + 1, Vec::new);
        }
        let bucket = &mut self.with_uses[idx];
        if bucket.last().is_none_or(|last| !last.same_cell(v)) {
            bucket.push(v.clone());
        }
    }

    /// Make the write `k` into the cell of `v`, or keep it ([`Keeps`]).
    fn write(&mut self, v: &TVar, k: Kept) -> WriteOutcome {
        let deep_use = match &k {
            Kept::Use(u, _, _) => use_max_depth(u),
            _ => 0,
        };
        let is_upper = matches!(&k, Kept::Upper(_));
        let is_feeder = matches!(&k, Kept::Feeder(_));
        let is_type_dir =
            matches!(&k, Kept::Upper(Type::Bound(Bound::Concrete | Bound::Function)));
        enum Step {
            Kept(Kept),
            Skipped,
            Applied(Option<Added>),
        }
        if v.is_frozen() {
            if matches!(k, Kept::Upper(_) | Kept::Use(..) | Kept::Sink(_)) {
                v.check_frozen_write(None);
            }
            return WriteOutcome::Skipped;
        }
        let step = v.with_cell(|cell| {
            let mut c = cell.write();
            if self.keeps(&c) {
                return Step::Kept(k);
            }
            if super::tvar::earlier_task(&c) {
                if matches!(k, Kept::Upper(_) | Kept::Use(..) | Kept::Sink(_)) {
                    let _ = super::tvar::decided(&c);
                }
                return Step::Skipped;
            }
            Step::Applied(k.make(&mut c))
        });
        match step {
            Step::Kept(k) => {
                self.kept.push((v.clone(), k));
                WriteOutcome::Kept
            }
            Step::Skipped => WriteOutcome::Skipped,
            Step::Applied(added) => {
                if is_upper {
                    self.empty_above = None;
                }
                if is_feeder || is_type_dir {
                    self.not_made = None;
                }
                self.record_deep_use(v, deep_use);
                if let Some(what) = added {
                    self.note(v, what)
                }
                WriteOutcome::Applied
            }
        }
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
            not_made: _,
            empty_above: _,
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
                if !v.is_frozen() && shifted.insert(v.cell_addr()) {
                    v.with_cell(|cell| {
                        if let Some(k) = cell.write().solving.as_mut() {
                            for (u, _, _) in &mut k.uses {
                                shift_use(u, select_base);
                            }
                        }
                    });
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
        if self.with_uses.len() < with_uses.len() {
            self.with_uses.resize_with(with_uses.len(), Vec::new);
        }
        for (dst, src) in self.with_uses.iter_mut().zip(with_uses) {
            dst.extend(src);
        }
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
        let (cells_mark, made_at_mark) = (self.cells.len(), self.made_at.len());
        let with_uses_marks: SmallVec<[usize; 4]> =
            self.with_uses.iter().map(Vec::len).collect();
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
            self.with_uses.truncate(with_uses_marks.len());
            for (bucket, len) in self.with_uses.iter_mut().zip(with_uses_marks) {
                bucket.truncate(len);
            }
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
            self.not_made = None;
            self.empty_above = None;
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
                v.with_cell(|cell| {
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
                });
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

    fn track_open_non_generic(&mut self, t: &Type) {
        if t.is_tvar_free() {
            return;
        }
        match t {
            Type::Primitive(_)
            | Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_) => return,
            Type::TVar(v) => match (v.is_bound(), v.is_rigid_cell()) {
                (false, false) => {
                    if !v.level().is_generic() && !quantified(v) {
                        self.track(v);
                    }
                    return;
                }
                (false, true) => return,
                (true, _) => (),
            },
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
        self.held.push((a, b, scheme));
    }

    fn push_chain(&mut self, c: Chained, made: Option<Made>) {
        match &c {
            Chained::Read(u, chain) => {
                u.each(&mut |ut| self.track_open_non_generic(ut));
                self.track_open_non_generic(chain);
            }
            Chained::Relation(a, b) => {
                self.track_open_non_generic(a);
                self.track_open_non_generic(b);
            }
        }
        self.chains.push((c, made));
    }

    /// Declare `bound` of the open cell `v`, which nothing has flowed into
    /// yet: every value of it will be one of `bound`.
    pub fn declare(&mut self, v: &TVar, bound: Type) {
        if matches!(bound, Type::Bound(Bound::Concrete | Bound::Function)) {
            self.has_type_directed = true;
            self.not_made = None;
        }
        self.empty_above = None;
        v.with_cell(|cell| cell.write().above.add_declared(bound));
        self.track(v)
    }

    /// Have `v` among the cells this check fixes.
    pub fn track(&mut self, v: &TVar) {
        if v.is_frozen() {
            return;
        }
        let listed = v.with_cell(|cell| {
            let mut c = cell.write();
            self.keeps(&c)
                || super::tvar::earlier_task(&c)
                || std::mem::replace(&mut c.solving.get_or_insert_default().listed, true)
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

    /// The declared variable `v` is its scheme's from here on: its
    /// definition has closed, so it is no constant any more.
    pub fn own(&mut self, v: &TVar) {
        if !v.is_bound() && !v.is_frozen() {
            known_mut(v, |k| k.quantified = true);
            v.generalize()
        }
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
}
