mod decl;
mod narrow;
mod order;
mod task;
#[cfg(test)]
mod test;
mod type_ops;

use decl::{DECLARED, HELD, prints_held};
use order::{Ground, keep_judgment};
use task::{TASK, count_write, gated, lower_in, union_member};

pub(crate) use decl::{Declared, Message};
pub use decl::{Declaring, HeldQuantifiers};
pub(super) use decl::{
    Printing, Subst, UndeclaredBound, keep_quantifiers, printed_name, quantifiers_apart,
};
pub use narrow::OpenOverAny;
pub(super) use order::{
    Cycle, Toward, cycle_toward, would_cycle_inner, would_cycle_open,
};
pub(crate) use order::{Place, prove_ground_by_parts};
pub(crate) use task::{Above, Fresh};
pub use task::{
    AtLevel, AtStatement, CellLock, ForeignWrite, InContext, InTask, OwnWrites,
    StandingEnds, TaskContext, TaskId, current_level, current_task, new_task,
};
pub(super) use task::{
    CopyMemo, Forwards, Lowered, cell_writes, decided, decided_as, earlier_task, lower,
    written,
};

use crate::{
    AddrSet, Gc, LambdaId,
    env::{Bind, Env},
    expr::{ModPath, Origin},
    gc::{GcRwLock, GcRwLockReadGuard, GcRwLockWriteGuard, Trace},
    image,
    stack::ensure_sufficient,
    typ::{
        Bound, PRINT_FLAGS, PrintFlag, Type,
        setops::{strictly_identical, union_identical, written_identical},
    },
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::{BitFlags, bitflags};
use netidx_core::pack::{self, Pack, PackError};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    cmp::Ordering,
    fmt::{self, Debug},
    hash::Hash,
    mem::{self, ManuallyDrop},
    ops::Deref,
    sync::atomic::{self, AtomicU64},
};
use triomphe::Arc;

image_id!(TVarId);

#[cfg(test)]
thread_local! {
    pub(crate) static MAY_BE_ERROR_NAMES: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    pub(super) static SPLIT_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    static ANY_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static NARROW_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    pub(super) static CHAIN_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    static CYCLE_CELLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Advanced by every change to a bound cell that can make it reach a cell
/// it did not (a binding replaced, a constraint or lower bound added, an
/// unbind): only such a change can make a type that reached no open cell
/// reach one, so a cell's [`TCell::ground`] holds while the epoch that
/// proved it stands. A normal form's write-back reaches only its source's
/// cells and leaves it.
static GROUND_EPOCH: AtomicU64 = AtomicU64::new(1);

pub(crate) fn ground_epoch() -> u64 {
    GROUND_EPOCH.load(atomic::Ordering::SeqCst)
}

/// A bound cell is about to change.
fn bound_cell_changes() {
    GROUND_EPOCH.fetch_add(1, atomic::Ordering::SeqCst);
}

/// Advanced by every write of a binding: which cells are open, and what
/// the others are bound to, holds while the epoch it was read in stands.
static BIND_EPOCH: AtomicU64 = AtomicU64::new(1);

pub(crate) fn bind_epoch() -> u64 {
    BIND_EPOCH.load(atomic::Ordering::SeqCst)
}

/// A garbage-collected shared handle to a binding cell: cycles formed by
/// bounds, lower bounds and solver edges are collected automatically.
#[doc(hidden)]
// CR claude for claude: [perf/medium] The check of the standard library alone, which
// every `--check`, every editor check and every cold start pays, costs 1.7 times what
// the old checker's did and 1.6 times what this one's did at its merge, for a library
// 10% longer. `graphix --no-cache --check` of the file `0`, user-mode instructions,
// quick builds (paper/data/cost.tsv): 506 M at d1bc99eba (the old check), 559 M at
// 1f549af79 (the merge), 732 M at f728522d9 (12-01), 878 M at 7eb0c1084; 43 ms then and
// 85 ms now on an idle machine. A flat profile of the merge and of 7eb0c1084 (perf
// record -e instructions:u) puts 99 M of the 319 M added since the merge in the cycle
// collection that replaced the TVar arenas on 12-08 (80cc9913e):
// `trashpit::header::drop_strong_cyclic` alone is 9.4% of the run. The other 220 M is
// spread: TVar cell access +36 M, the compiler's nodes +24 M, `typ::holds` +18 M, the
// solver +14 M, the environment +14 M. netidx-admin pays it at start-up: registration
// 279 ms against 169, its graph built without fusion in 164 ms against 111
// (paper/data/admin-milestone.txt). Find whether a type that holds no open cell, and so
// can be in no cycle, needs the collector's bookkeeping at every drop, and measure the
// GUI suite's check before and after. The superlinear case is separate: (paper-01).
// (paper-11)
pub type CellRef = Gc<CellLock>;

/// Where a cell belongs (`design/tvar_constraints.md`,
/// Levels, schemes, instances).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[doc(hidden)]
pub enum Level {
    /// The top level: shared by every use.
    Top,
    /// Owned by the definition `owner`, at its nesting depth (1 and up).
    Def { depth: u32, owner: LambdaId },
    /// A scheme's variable no definition owns; deepest of all.
    Generic,
    /// A variable a body's written type owns: generic until a cell of a
    /// definition or the top level merges into it, which claims it there.
    Written,
}

impl Level {
    #[doc(hidden)]
    pub const GENERIC: Self = Self::Generic;
    #[doc(hidden)]
    pub const TOP: Self = Self::Top;

    /// The nesting depth, deepest for [`Self::Generic`]: a cell claimed
    /// for a shallower level moves up.
    #[doc(hidden)]
    pub fn depth(&self) -> u32 {
        match self {
            Self::Top => 0,
            Self::Def { depth, .. } => *depth,
            Self::Generic | Self::Written => u32::MAX,
        }
    }

    /// Does no definition own the cell yet: a scheme's or a written one.
    #[doc(hidden)]
    pub fn is_generic(&self) -> bool {
        matches!(self, Self::Generic | Self::Written)
    }

    /// The level of the definition `id` compiled now: one below the
    /// enclosing definition's.
    #[doc(hidden)]
    pub fn definition(id: LambdaId) -> Self {
        let depth = match current_level() {
            l if l.is_generic() => 1,
            l => l.depth() + 1,
        };
        Self::Def { depth, owner: id }
    }
}

impl Pack for Level {
    fn encoded_len(&self) -> usize {
        1 + match self {
            Self::Def { depth, owner } => depth.encoded_len() + owner.encoded_len(),
            Self::Top | Self::Generic | Self::Written => 0,
        }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            Self::Top => Ok(buf.put_u8(0)),
            Self::Def { depth, owner } => {
                buf.put_u8(1);
                depth.encode(buf)?;
                owner.encode(buf)
            }
            Self::Generic => Ok(buf.put_u8(2)),
            Self::Written => Ok(buf.put_u8(3)),
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match buf.get_u8() {
            0 => Ok(Self::Top),
            1 => Ok(Self::Def { depth: u32::decode(buf)?, owner: Pack::decode(buf)? }),
            2 => Ok(Self::Generic),
            3 => Ok(Self::Written),
            _ => Err(PackError::UnknownTag),
        }
    }
}

/// The shared binding cell: aliased `TVar`s hold one `Gc` of this.
/// `constraints` is a conjunction — everything the cell is ever bound
/// to must be contained by every member (empty = unconstrained); each
/// bind site checks it where an `Env` exists.
#[derive(Debug, Trace)]
pub struct TCell {
    /// Written through [`Self::set_binding`] while a walk may watch.
    pub(crate) binding: Option<Type>,
    /// Everything the cell's binding must fit ([`Above`]).
    pub(crate) above: Above,
    /// What the cell is bounded by from below: everything it is ever
    /// bound to must contain every member, and a cell still open when it
    /// settles binds to their union ([`TVar::add_lower`]).
    pub(crate) lower: SmallVec<[Type; 1]>,
    /// What the checks learned of the cell ([`CellFact`]): every copy, merge
    /// and image carries the whole set.
    #[trace(ignore)]
    pub(crate) facts: BitFlags<CellFact>,
    /// Nonzero while a declared (named) lambda tvar is inside its def's
    /// body check: a rigid unbound cell never binds, so the body must
    /// be well-typed for arbitrary 'a.
    pub(crate) rigid_gates: u32,
    /// Where the cell belongs ([`Level`]); everything it reaches is at
    /// its depth or shallower.
    #[trace(ignore)]
    pub(crate) level: Level,
    /// The compile task that created the cell ([`written`]).
    #[trace(ignore)]
    pub(crate) task: TaskId,
    /// The latest [`GROUND_EPOCH`] at which the cell, bound, was proved to
    /// reach no open cell; 0, never.
    pub(crate) ground: u64,
    /// The judgments of the ground binding the cell keeps while the proof
    /// at `ground` stands.
    #[trace(ignore)]
    pub(crate) kept: Kept,
    /// What is kept of the binding until it is written ([`OfBinding`]).
    pub(crate) of_binding: Option<Box<OfBinding>>,
    /// The cell's number by what it reaches, until its next write: boxed,
    /// so a cell no walk numbers pays one word for it.
    #[trace(ignore)]
    pub(crate) place: Option<Box<Place>>,
    /// The [`cell_writes`] count of the thread that last wrote the cell.
    pub(crate) written: u64,
    /// What the bounds solver keeps of the cell beside its bounds
    /// ([`super::bounds::Known`]), once it has something to keep.
    pub(crate) solving: Option<Box<super::bounds::Known>>,
}

/// What a bound cell keeps of its binding until the binding is written.
#[derive(Debug, Trace)]
pub(crate) enum OfBinding {
    /// Its resolved form ([`TVar::ground_resolved`]), while the proof at
    /// [`TCell::ground`] stands.
    Resolved(Type),
    /// The open cells it reaches, for a cell not proved ground.
    OpenBelow(OpenBelow),
}

/// The open cells a bound cell's binding reaches, each once in the order
/// a walk meets them, found at a [`GROUND_EPOCH`]: they hold while that
/// epoch stands and each is still open, as only a change to a bound cell
/// or the binding of an open one changes what a binding reaches.
#[derive(Debug, Trace)]
pub(crate) struct OpenBelow {
    epoch: u64,
    cells: SmallVec<[TVar; 4]>,
}

// Every node-walked activation holds a cell.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<TCell>() <= 216);

/// A judgment of a ground cell's binding the cell keeps
/// ([`TVar::ground_verdict`], [`TVar::ground_holds`]).
#[doc(hidden)]
#[bitflags]
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Judgment {
    /// Whether a comparison of a value of it is ambiguous.
    Compared,
    /// Whether an ordering of a value of it is ambiguous.
    Ordered,
    /// [`Type::holds_fn`].
    HoldsFn,
    /// [`Type::holds_unknown`].
    HoldsUnknown,
    /// [`Type::holds_abstract`].
    HoldsAbstract,
    /// Whether a function or a type reference stands in it.
    MayHoldFn,
}

/// What a ground cell keeps of the judgments of its binding: those that
/// found nothing and those that found something.
#[derive(Debug, Default, Clone, Copy)]
pub(crate) struct Kept {
    clear: BitFlags<Judgment>,
    found: BitFlags<Judgment>,
}

/// A fact about a cell, beside its binding and constraints.
#[bitflags]
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CellFact {
    /// A ⊥ was produced into the cell while it was unbound. Every other
    /// production binds a cell or bounds it from below, so one still open
    /// once its writers are checked, with no lower bound but ⊥, had only ⊥
    /// produced into it (`TVar::settle`).
    BottomFed,
    /// The cell is bound to ⊥ because something required it (`⊥ ⊇ 'x`:
    /// a `_` annotation, a `-> _` return): a fact the gate keeps, where a
    /// ⊥ nothing required is vacuous and reopens.
    BottomRequired,
    /// The end of the input that made the cell settled it
    /// ([`settle_input`](super::settle::settle_input)): what it holds is
    /// decided, so a ⊥ it holds is required of whatever a later input sends
    /// into it, and a dynamic load reopens nothing of it.
    Settled,
    /// The cell was fixed to a non-bottom type solely from its upper bounds
    /// with nothing flowing into it (`bounds::fix_cell`).
    Demanded,
    /// The cell was closed over by its definition's generalization (`TVar::generalize`):
    /// later written-type application checks must verify rather than mutate its bounds.
    Closed,
}

impl Default for TCell {
    fn default() -> Self {
        TCell {
            binding: None,
            above: Above::default(),
            lower: SmallVec::new(),
            facts: BitFlags::empty(),
            rigid_gates: 0,
            level: current_level(),
            task: TASK.get(),
            ground: 0,
            kept: Kept::default(),
            of_binding: None,
            place: None,
            written: 0,
            solving: None,
        }
    }
}

thread_local! {
    static LOCAL_RIGID_COUNT: Cell<usize> = const { Cell::new(0) };
    static LOCAL_RIGID: RefCell<SmallVec<[usize; 8]>> =
        const { RefCell::new(SmallVec::new_const()) };
}

enum RigidKind {
    Cell(CellRef),
    Local(usize),
}

/// An open rigid gate, holding the cell it counted on (or a thread-local
/// skolem cell address for read-only walks across earlier-task cells);
/// dropping it closes the gate.
pub struct RigidGate {
    kind: RigidKind,
}

impl Drop for RigidGate {
    fn drop(&mut self) {
        match &self.kind {
            RigidKind::Cell(cell) => {
                let mut cell = cell.write();
                gated(&cell);
                cell.rigid_gates = cell.rigid_gates.saturating_sub(1);
            }
            RigidKind::Local(addr) => {
                LOCAL_RIGID.with_borrow_mut(|v| {
                    if let Some(i) = v.iter().rposition(|a| *a == *addr) {
                        v.swap_remove(i);
                    }
                });
                LOCAL_RIGID_COUNT.set(LOCAL_RIGID_COUNT.get().saturating_sub(1));
            }
        }
    }
}

/// Which unbound rigid variables predicate helpers enforce bounds on.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum RigidCheck {
    None,
    Skolems,
    All,
}

impl RigidCheck {
    pub(crate) fn is_fixed(self, tv: &TVar) -> bool {
        match self {
            Self::None => false,
            Self::Skolems => tv.is_local_rigid(),
            Self::All => tv.is_rigid(),
        }
    }
}

/// `incoming` minus what `existing` (or an earlier incoming conjunct)
/// already holds, by strict identity: two conjuncts over distinct open
/// cells are different facts.
fn new_conjuncts(
    existing: &[Type],
    incoming: impl IntoIterator<Item = Type>,
) -> LPooled<Vec<Type>> {
    let mut out: LPooled<Vec<Type>> = LPooled::take();
    for c in incoming {
        if !existing.iter().chain(out.iter()).any(|e| strictly_identical(e, &c)) {
            out.push(c)
        }
    }
    out
}

impl TCell {
    fn bound(typ: Type) -> Self {
        TCell { binding: Some(typ), ..TCell::default() }
    }

    /// Bind the cell, or clear its binding with `None`.
    pub(crate) fn set_binding(&mut self, binding: Option<Type>) {
        BIND_EPOCH.fetch_add(1, atomic::Ordering::SeqCst);
        if binding.is_none() {
            self.facts.remove(CellFact::Demanded);
        }
        self.binding = binding;
        self.of_binding = None
    }

    fn place(&self) -> Option<Place> {
        self.place.as_deref().cloned()
    }
}

/// The note a refusal over `types` ends with where they reach a cell an
/// input's end settled to ⊥: the binding a later input can name that
/// holds the cell, made first, to declare.
pub fn settled_note(env: &Env, types: &[&Type]) -> Option<CompactString> {
    let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    for t in types {
        t.reached_cells(&mut cells);
    }
    let settled: SmallVec<[usize; 4]> = cells
        .values()
        .filter(|tv| tv.settled_bottom())
        .map(|tv| tv.cell_addr())
        .collect();
    settled_note_for(env, &settled)
}

fn settled_note_for(env: &Env, settled: &[usize]) -> Option<CompactString> {
    if settled.is_empty() {
        return None;
    }
    let b = binding_holding(env, settled)?;
    Some(format_compact!(
        "it holds the type of `{}` ({}), settled when its input ended; declare {}'s \
         type where it is bound",
        b.name,
        BoundAt(b, None),
        b.name
    ))
}

/// The binding a program can name, made first, whose type reaches one of
/// the cells at `cells`.
pub fn binding_holding<'a>(env: &'a Env, cells: &[usize]) -> Option<&'a Arc<Bind>> {
    (&env.lexical.binds)
        .into_iter()
        .flat_map(|(_, names)| names.into_iter().map(|(_, id)| *id))
        .filter_map(|id| env.by_id.get(&id))
        .filter(|b| {
            !crate::is_lowered(&b.name) && cells.iter().any(|c| b.typ.reaches_cell(*c))
        })
        .min_by_key(|b| b.id)
}

/// [`settled_note`] for a refusal of `container` to hold `contained`,
/// where a settled ⊥ or bound-settled cell is its cause ([`settled_cause`]);
/// `exact` where the two must be one type.
pub fn settled_cause_note(
    env: &Env,
    container: &Type,
    contained: &Type,
    exact: bool,
) -> Option<CompactString> {
    let settled = settled_cause(env, container, contained, exact);
    settled_note_for(env, &settled)
}

/// The settled-⊥ or bound-settled cells whose settling is why `container`
/// fails to hold `contained`: the relation fails on copies as they stand, and
/// passes on copies with those cells opened (preserving their upper bounds).
/// A refusal another part or union member causes still fails with them open,
/// so declaring the binding would not lift it.
fn settled_cause(
    env: &Env,
    container: &Type,
    contained: &Type,
    exact: bool,
) -> SmallVec<[usize; 4]> {
    thread_local! {
        static PROBING: Cell<bool> = const { Cell::new(false) };
    }
    if PROBING.get() {
        return SmallVec::new();
    }
    let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    container.reached_cells(&mut cells);
    contained.reached_cells(&mut cells);
    let settled: SmallVec<[(usize, TVar); 4]> = cells
        .iter()
        .filter(|(_, tv)| tv.settled_undecided())
        .map(|(&addr, tv)| (addr, tv.clone()))
        .collect();
    if settled.is_empty() {
        return SmallVec::new();
    }
    let probe_copies = |open_settled: bool| {
        let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let mut opened_cells: SmallVec<[TVar; 4]> = SmallVec::new();
        if open_settled {
            let opened: SmallVec<[(TVar, TVar); 4]> = settled
                .iter()
                .map(|(addr, tv)| {
                    let open = TVar::empty_named(tv.name.clone());
                    known.insert(*addr, open.clone());
                    (tv.clone(), open)
                })
                .collect();
            for (orig, open) in &opened {
                for c in orig.cell_above() {
                    let c = c.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or(c);
                    open.add_cell_constraint(c);
                }
                opened_cells.push(open.clone());
            }
        }
        let container = container
            .reset_tvars_int(&mut known, Fresh::Copy)
            .unwrap_or_else(|| container.clone());
        let contained = contained
            .reset_tvars_int(&mut known, Fresh::Copy)
            .unwrap_or_else(|| contained.clone());
        let mut gates: LPooled<Vec<RigidGate>> = LPooled::take();
        for (&addr, orig) in cells.iter() {
            if orig.is_rigid()
                && (!open_settled || !orig.settled_undecided())
                && let Some(copy) = known.get(&addr)
            {
                gates.push(copy.open_rigid());
            }
        }
        match exact {
            true => super::bounds::unifies(env, &[(&container, &contained)]),
            false => super::bounds::Solving::default().probe_opened(
                env,
                &contained,
                &container,
                &opened_cells,
            ),
        }
    };
    let _probing = crate::Restore::replace(&PROBING, true);
    match probe_copies(true) && !probe_copies(false) {
        true => settled.into_iter().map(|(addr, _)| addr).collect(),
        false => SmallVec::new(),
    }
}

/// Where a binding is declared, for a refusal that names it: the line and
/// column, and, unless it is the origin given, where they are: a file, a
/// module or the text of a REPL input.
pub struct BoundAt<'a>(pub &'a Bind, pub Option<&'a Origin>);

impl fmt::Display for BoundAt<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use crate::expr::Source;
        let Bind { pos, ori, .. } = self.0;
        write!(f, "line {}, column {}", pos.line, pos.column)?;
        if self.1.is_some_and(|at| *at == **ori) {
            return Ok(());
        }
        match &ori.source {
            Source::Unspecified => {
                let line = usize::try_from(pos.line - 1).ok();
                match line.and_then(|i| ori.text.lines().nth(i)).map(str::trim) {
                    Some(l) if l.chars().count() > 40 => {
                        let l: String = l.chars().take(40).collect();
                        write!(f, " in `{l}..`")
                    }
                    Some(l) => write!(f, " in `{l}`"),
                    None => Ok(()),
                }
            }
            s => write!(f, " in {s}"),
        }
    }
}

/// A var's link to its binding cell, which other vars may share.
#[derive(Debug, Trace)]
pub struct TVarLink {
    #[trace(ignore)]
    pub(crate) id: TVarId,
    pub(crate) cell: CellRef,
    /// The [`cell_writes`] count of the thread that last wrote the link.
    written: u64,
}

#[derive(Debug, Trace)]
pub struct TVarInner {
    pub name: ArcStr,
    pub(crate) link: GcRwLock<TVarLink>,
}

#[derive(Clone, Trace)]
pub struct TVar(ManuallyDrop<Gc<TVarInner>>);

/// A cell's constraints hold types that hold cells, so teardown
/// recurses and must run inside the stack guard.
impl Drop for TVar {
    fn drop(&mut self) {
        ensure_sufficient(|| unsafe { ManuallyDrop::drop(&mut self.0) })
    }
}

// Cycle-guarded: a cell's conjuncts can reach the cell itself.
impl fmt::Debug for TVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        thread_local! {
            static DEBUGGING: RefCell<AddrSet> = RefCell::new(AddrSet::default());
        }
        let addr = self.cell_addr();
        if !DEBUGGING.with_borrow_mut(|s| s.insert(addr)) {
            return f
                .debug_tuple("TVar")
                .field(&format_args!("'{}: …", self.name))
                .finish();
        }
        let r = ensure_sufficient(|| f.debug_tuple("TVar").field(&**self.0).finish());
        DEBUGGING.with_borrow_mut(|s| s.remove(&addr));
        r
    }
}

/// A generated cell's name: `_<id>`, the id short when it was minted
/// (counted from [`crate::ids::MINT_BASE`]) rather than its full width.
pub(crate) struct ShortName<'a>(pub(crate) &'a str);

impl fmt::Display for ShortName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0.strip_prefix('_').and_then(|n| n.parse::<u64>().ok()) {
            Some(n) if n >= crate::ids::MINT_BASE => {
                write!(f, "_{}", n - crate::ids::MINT_BASE)
            }
            _ => write!(f, "{}", self.0),
        }
    }
}

/// Whether `name` is one the checker makes up: `_<id>`.
fn generated(name: &str) -> bool {
    name.strip_prefix('_').is_some_and(|n| n.bytes().all(|b| b.is_ascii_digit()))
}

impl TVar {
    /// Whether the checker made this variable up (an inferred cell), as
    /// opposed to one a program wrote.
    pub fn generated(&self) -> bool {
        generated(&self.name)
    }

    /// Whether the name is one no program writes as a variable: the
    /// receiver `self`, and the `#arg` of a trait written in argument
    /// position.
    pub(super) fn unwritten(&self) -> bool {
        &*self.name == "self" || self.name.starts_with('#')
    }

    /// Whether a signature printing cells as they stand
    /// ([`crate::print_standing`]) lists this quantifier in its header: a
    /// call still picks it, so it is open and generic, as it was where the
    /// message being printed was made ([`HeldQuantifiers`]).
    pub(super) fn heads_a_printed_signature(&self) -> bool {
        self.open_cell().is_some_and(|c| {
            c.level().is_generic() && !HELD.with_borrow(|h| h.contains(&c.cell_addr()))
        })
    }

    /// An open cell nothing names as a program writes it: the variable
    /// it wrote; a cell the checker made up has no name a program can
    /// write.
    pub fn written_open(&self) -> Option<Type> {
        match self.generated() || crate::is_lowered(&self.name) {
            true => None,
            false => Some(Type::TVar(TVar::empty_named(self.name.clone()))),
        }
    }

    /// The standing binding or lower bounds a generated cell prints as
    /// under `PrintFlag::DerefTVars`, if it is not already on the print
    /// stack.
    pub(super) fn standing_parts(&self) -> Option<(Option<Type>, SmallVec<[Type; 1]>)> {
        if !prints_held(self)
            || PRINTING_CELLS.with_borrow(|s| s.contains(&self.cell_addr()))
        {
            return None;
        }
        let cell = self.cell();
        let c = cell.read();
        (c.binding.is_some() || !c.lower.is_empty())
            .then(|| (c.binding.clone(), c.lower.clone()))
    }
}

thread_local! {
    static PRINTING_CELLS: RefCell<AddrSet> = RefCell::new(AddrSet::default());
}

impl fmt::Display for TVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if !PRINT_FLAGS.get().contains(PrintFlag::DerefTVars) {
            if &*self.name == "self" {
                return write!(f, "self");
            }
            if self.name.starts_with('#') {
                // A trait in argument position (`fn(s: Read)`) is a
                // quantifier whose one conjunct is the trait.
                let cons = self.cell_above();
                if let [c] = &cons[..] {
                    return write!(f, "{c}");
                }
            }
            write!(f, "'{}", ShortName(&printed_name(self)))
        } else {
            // A cell can be reachable from its own constraints; a
            // revisit on the print stack elides. Contents are cloned
            // out before recursing (never recurse under the cell guard).
            let _printing = Printing::enter(|| Type::TVar(self.clone()));
            let addr = self.cell_addr();
            if !PRINTING_CELLS.with_borrow_mut(|s| s.insert(addr)) {
                return write!(f, "'{}: …", ShortName(&printed_name(self)));
            }
            let r = (|| {
                let (typ, cons, below) = {
                    let cell = self.cell();
                    let cell = cell.read();
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                };
                // a generated cell's binding, or else what it settles to,
                // is all a reader needs of it
                let held = (typ.is_some() || !below.is_empty()) && prints_held(self);
                match (&typ, held, &below[..]) {
                    (Some(t), true, _) => return write!(f, "{t}"),
                    (None, true, [l]) => return write!(f, "{l}"),
                    (None, true, [_, ..]) => {
                        return super::print::write_deref_set(f, &below);
                    }
                    _ => {
                        let name = printed_name(self);
                        if let Some(Type::TVar(next)) = &typ
                            && printed_name(next) == name
                        {
                            return write!(f, "{next}");
                        }
                        // the cell of a trait-typed parameter has a name no
                        // program writes: it reads as the trait it was written as
                        if crate::is_lowered(&name)
                            && typ.is_none()
                            && below.is_empty()
                            && !cons.is_empty()
                        {
                            for (n, c) in cons.iter().enumerate() {
                                write!(f, "{}{c}", if n == 0 { "" } else { " + " })?
                            }
                            return Ok(());
                        }
                        write!(f, "'{}: ", ShortName(&name))?
                    }
                }
                let Some(t) = typ else {
                    write!(f, "unbound")?;
                    // a bound that differs from one printed by its cells'
                    // identity alone reads as that one written again
                    let once = cons.iter().enumerate().filter(|(i, c)| {
                        !cons[..*i].iter().any(|p| written_identical(p, c))
                    });
                    for (n, (_, c)) in once.enumerate() {
                        write!(f, "{}{c}", if n == 0 { " within " } else { " & " })?
                    }
                    for (i, t) in below.iter().enumerate() {
                        write!(f, "{}{t}", if i == 0 { " above " } else { " | " })?
                    }
                    return Ok(());
                };
                write!(f, "{t}")
            })();
            PRINTING_CELLS.with_borrow_mut(|s| s.remove(&addr));
            r
        }
    }
}

impl Default for TVar {
    fn default() -> Self {
        let id = TVarId::new();
        let name = ArcStr::from(format_compact!("_{}", id.0).as_str());
        Self::from_parts(name, id, CellRef::new(CellLock::default()))
    }
}

impl Deref for TVar {
    type Target = TVarInner;

    fn deref(&self) -> &Self::Target {
        &*self.0
    }
}

impl TVar {
    pub(crate) fn eq_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> bool {
        self.eq_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn eq_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        let (c0, c1) = (self.end_cell(), other.end_cell());
        if CellRef::ptr_eq(&c0, &c1) {
            return true;
        }
        let (a0, a1) = (c0.addr(), c1.addr());
        if memo.hit(a0, a1) {
            return true;
        }
        let b0 = c0.read().binding.clone();
        let eq = match b0 {
            None => c1.read().binding.is_none(),
            Some(b0) => {
                let b1 = c1.read().binding.clone();
                b1.is_some_and(|b1| b0.eq_with_memo(&b1, rc, memo))
            }
        };
        if eq {
            memo.mark(a0, a1);
        }
        eq
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> Ordering {
        self.cmp_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn cmp_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        let (c0, c1) = (self.end_cell(), other.end_cell());
        if CellRef::ptr_eq(&c0, &c1) {
            return Ordering::Equal;
        }
        let (a0, a1) = (c0.addr(), c1.addr());
        if memo.hit(a0, a1) {
            return Ordering::Equal;
        }
        let b0 = c0.read().binding.clone();
        let ord = match b0 {
            None => match c1.read().binding.is_none() {
                true => Ordering::Equal,
                false => Ordering::Less,
            },
            Some(b0) => {
                let b1 = c1.read().binding.clone();
                match b1 {
                    None => Ordering::Greater,
                    Some(b1) => b0.cmp_with_memo(&b1, rc, memo),
                }
            }
        };
        if ord == Ordering::Equal {
            memo.mark(a0, a1);
        }
        ord
    }

    pub(crate) fn structural_hash<R: super::RefCmp>(
        &self,
        rc: R,
        memo: &mut super::HashMemo,
    ) -> u64 {
        use std::hash::Hasher;
        let c = self.end_cell();
        let addr = c.addr();
        if let Some(h) = memo.get_type(addr) {
            return h;
        }
        let b = c.read().binding.clone();
        let mut h = super::HashMemo::hasher();
        match b {
            None => 0u8.hash(&mut h),
            Some(t) => {
                1u8.hash(&mut h);
                t.structural_hash(rc, memo).hash(&mut h);
            }
        }
        let out = h.finish();
        memo.insert_type(addr, out);
        out
    }

    pub(crate) fn hash_with<H: std::hash::Hasher, R: super::RefCmp>(
        &self,
        state: &mut H,
        rc: R,
    ) {
        let mut memo = super::HashMemo::new();
        self.structural_hash(rc, &mut memo).hash(state);
    }
}

/// Binding equality: two vars are equal when they stand for one cell
/// ([`TVar::end_cell`]) or those cells' bindings are equal, so two
/// distinct unbound cells compare equal. Use [`union_identical`] where
/// identity is meant.
impl PartialEq for TVar {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, super::LexicalRef)
    }
}

impl Eq for TVar {}

impl PartialOrd for TVar {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TVar {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, super::LexicalRef)
    }
}

impl Hash for TVar {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.hash_with(state, super::LexicalRef)
    }
}

impl TVar {
    pub fn scope_refs(&self, scope: &ModPath) -> Self {
        match &Type::TVar(self.clone()).scope_refs(scope) {
            Type::TVar(tv) => tv.clone(),
            _ => unreachable!(),
        }
    }

    pub fn empty_named(name: ArcStr) -> Self {
        Self::from_parts(name, TVarId::new(), CellRef::new(CellLock::default()))
    }

    /// A fresh variable no definition owns yet, as written in source.
    pub fn empty_generic(name: ArcStr) -> Self {
        let tv = Self::empty_named(name);
        tv.set_level(Level::GENERIC);
        tv
    }

    /// The cell's level ([`TCell::level`]).
    #[doc(hidden)]
    pub fn level(&self) -> Level {
        self.cell().read().level
    }

    /// An empty cell of the same name and level.
    pub(crate) fn fresh_copy(&self) -> Self {
        let f = Self::empty_named(self.name.clone());
        f.set_level(self.level());
        f
    }

    /// Mark a generic cell a written type's own ([`Level::Written`]).
    #[doc(hidden)]
    pub fn own_written(&self) {
        if self.level() == Level::Generic {
            self.set_level(Level::Written)
        }
    }

    /// Mark the cell generic: its definition closed over it.
    pub(crate) fn generalize(&self) {
        self.set_level(Level::GENERIC);
        self.mark(CellFact::Closed);
    }

    pub(crate) fn is_closed(&self) -> bool {
        self.cell().read().facts.intersects(CellFact::Closed | CellFact::Settled)
    }

    pub(crate) fn set_level(&self, level: Level) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.level != level {
            written(&c);
        }
        c.level = level
    }

    /// Claim the cell, generic or not, for `level` unless it is held rigid
    /// or already belongs at that depth or shallower.
    pub(crate) fn claim(&self, level: Level) {
        ensure_sufficient(|| {
            let mut work: LPooled<Vec<TVar>> = LPooled::take();
            work.push(self.clone());
            while let Some(tv) = work.pop() {
                let cell = tv.cell();
                {
                    let c = cell.read();
                    if c.rigid_gates > 0
                        || c.level.depth() <= level.depth()
                        || earlier_task(&c)
                    {
                        continue;
                    }
                }
                let lowered = {
                    let mut c = cell.write();
                    (c.rigid_gates == 0
                        && c.level.depth() > level.depth()
                        && !earlier_task(&c))
                    .then(|| {
                        written(&c);
                        c.level = level;
                        (
                            c.binding.clone(),
                            SmallVec::<[Type; 1]>::from(c.above.all()),
                            c.lower.clone(),
                            c.solving
                                .as_ref()
                                .map(|k| k.feeders.clone())
                                .unwrap_or_default(),
                        )
                    })
                };
                if let Some((binding, cons, below, feeders)) = lowered {
                    for t in binding.iter().chain(cons.iter()).chain(below.iter()) {
                        lower(t, level)
                    }
                    for f in feeders.iter() {
                        if f.level() != Level::Generic {
                            work.push(f.clone());
                        }
                    }
                }
            }
        })
    }

    pub fn named(name: ArcStr, typ: Type) -> Self {
        lower(&typ, current_level());
        Self::from_parts(
            name,
            TVarId::new(),
            CellRef::new(CellLock::new(TCell::bound(typ))),
        )
    }

    /// A wrapper over an existing cell, as an image restores it.
    pub(crate) fn from_parts(name: ArcStr, id: TVarId, cell: CellRef) -> Self {
        Self(ManuallyDrop::new(Gc::new(TVarInner {
            name,
            link: GcRwLock::new(TVarLink { id, cell, written: 0 }),
        })))
    }

    /// A wrapper entered before its cell decodes; caller installs the real
    /// cell before anything inspects it.
    pub(crate) fn from_parts_placeholder(name: ArcStr, id: TVarId) -> Self {
        Self(ManuallyDrop::new(Gc::new(TVarInner {
            name,
            link: GcRwLock::new(TVarLink {
                id,
                cell: CellRef::new(CellLock::default()),
                written: 0,
            }),
        })))
    }

    /// The same cell under another name.
    pub fn renamed(&self, name: ArcStr) -> Self {
        let (_, cell) = self.parts();
        Self::from_parts(name, TVarId::new(), cell)
    }

    /// Point this handle at `other`'s cell: a variable a parse wrote by a
    /// name before it knew which variable the name is, whose own cell
    /// holds nothing yet ([`super::fntyp::ParseDepth::quantifiers_end`]).
    pub(crate) fn point_at(&self, other: &TVar) {
        let (id, cell) = other.parts();
        let old = {
            let mut l = self.write();
            l.id = id;
            mem::replace(&mut l.cell, cell)
        };
        drop(old);
    }

    /// The wrapper's id and its cell.
    pub(crate) fn parts(&self) -> (TVarId, CellRef) {
        let link = self.read();
        (link.id, link.cell.clone())
    }

    /// Identity of the wrapper: equal for clones of one `TVar`.
    pub(crate) fn wrapper_addr(&self) -> usize {
        Gc::as_ptr(&*self.0) as *const () as usize
    }

    /// The cell this var reads now.
    pub(crate) fn cell(&self) -> CellRef {
        self.read().cell.clone()
    }

    /// The cell's binding, cloned out (never recurse under the guard).
    pub fn binding(&self) -> Option<Type> {
        self.read().cell.read().binding.clone()
    }

    /// Read the cell's identity and contents.
    pub(crate) fn peek_if_alive<R>(
        &self,
        f: impl FnOnce(usize, &TCell) -> R,
    ) -> Option<R> {
        let cell = self.cell();
        Some(f(cell.addr(), &cell.read()))
    }

    pub fn is_bound(&self) -> bool {
        self.read().cell.read().binding.is_some()
    }

    /// `f` of the cell, read once (never recurse under the guard).
    pub(crate) fn peek<R>(&self, f: impl FnOnce(&TCell) -> R) -> R {
        f(&self.read().cell.read())
    }

    /// The open cells this bound cell's binding reaches, as kept
    /// ([`OpenBelow`]), where that still holds.
    pub(crate) fn open_below(&self) -> Option<SmallVec<[TVar; 4]>> {
        let cells = self.peek(|c| match c.of_binding.as_deref() {
            Some(OfBinding::OpenBelow(o))
                if o.epoch == ground_epoch() && c.binding.is_some() =>
            {
                Some(o.cells.clone())
            }
            _ => None,
        })?;
        cells.iter().all(|v| !v.is_bound()).then_some(cells)
    }

    /// Keep `cells`, found by a walk begun at `epoch`, as the open cells
    /// this bound cell's binding reaches.
    pub(crate) fn keep_open_below(&self, epoch: u64, cells: &[TVar]) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.binding.is_some() && c.ground != epoch {
            let below = OpenBelow { epoch, cells: cells.into() };
            c.of_binding = Some(Box::new(OfBinding::OpenBelow(below)));
        }
    }

    /// Whether the cell is neither bound nor rigid.
    pub(crate) fn is_open(&self) -> bool {
        self.peek(|c| c.binding.is_none() && c.rigid_gates == 0)
    }

    fn ground_judgment(&self, j: Judgment) -> Ground {
        let epoch = ground_epoch();
        let link = self.read();
        let c = link.cell.read();
        match &c.binding {
            Some(_) if c.ground == epoch && c.kept.clear.contains(j) => {
                Ground::Kept(false)
            }
            Some(_) if c.ground == epoch && c.kept.found.contains(j) => {
                Ground::Kept(true)
            }
            Some(b) if c.ground == epoch => {
                Ground::Unjudged { cell: link.cell.clone(), binding: b.clone(), epoch }
            }
            _ => Ground::Unproved,
        }
    }

    /// `judge` of the cell's binding when it reaches no open cell
    /// ([`Self::ground_now`]), else `None`. A judgment that found nothing,
    /// and says it rests on the binding alone (`judge`'s flag), finds
    /// nothing again while the proof stands, so the cell keeps it and is
    /// not judged `j` again.
    pub(super) fn ground_verdict<R>(
        &self,
        j: Judgment,
        judge: impl FnOnce(&Type) -> (Option<R>, bool),
    ) -> Option<Option<R>> {
        match self.ground_judgment(j) {
            Ground::Kept(false) => Some(None),
            Ground::Unproved | Ground::Kept(true) => None,
            Ground::Unjudged { cell, binding, epoch } => {
                let (r, keep) = judge(&binding);
                if keep && r.is_none() {
                    keep_judgment(&cell, epoch, j, false)
                }
                Some(r)
            }
        }
    }

    /// [`Self::ground_verdict`] of a judgment that finds a yes or a no:
    /// the cell keeps either.
    #[doc(hidden)]
    pub fn ground_holds(
        &self,
        j: Judgment,
        judge: impl FnOnce(&Type) -> (bool, bool),
    ) -> Option<bool> {
        match self.ground_judgment(j) {
            Ground::Unproved => None,
            Ground::Kept(found) => Some(found),
            Ground::Unjudged { cell, binding, epoch } => {
                let (found, keep) = judge(&binding);
                if keep {
                    keep_judgment(&cell, epoch, j, found)
                }
                Some(found)
            }
        }
    }

    /// The cell's binding resolved ([`Type::resolve_tvars`]) when it
    /// reaches no open cell ([`Self::ground_now`]), else `None`: the form
    /// the cell keeps, or `resolve`'s of the binding, which the cell keeps
    /// while the proof stands when `resolve` says it holds no cell.
    pub(super) fn ground_resolved(
        &self,
        resolve: impl FnOnce(&Type) -> (Type, bool),
    ) -> Option<Type> {
        let epoch = ground_epoch();
        let (cell, binding) = {
            let link = self.read();
            let c = link.cell.read();
            match (&c.binding, c.of_binding.as_deref()) {
                (Some(_), Some(OfBinding::Resolved(r))) if c.ground == epoch => {
                    return Some(r.clone());
                }
                (Some(b), _) if c.ground == epoch => (link.cell.clone(), b.clone()),
                _ => return None,
            }
        };
        let (r, keep) = resolve(&binding);
        if keep && ground_epoch() == epoch {
            let mut c = cell.lock.write();
            let written = c.binding.as_ref().map(Type::shared_identity);
            if c.ground == epoch && written == Some(binding.shared_identity()) {
                c.of_binding = Some(Box::new(OfBinding::Resolved(r.clone())))
            }
        }
        Some(r)
    }

    /// Whether the cell is bound and proved, at the current
    /// [`GROUND_EPOCH`], to reach no open cell. Reads the proof, walks
    /// nothing.
    pub(crate) fn ground_now(&self) -> bool {
        let link = self.read();
        let c = link.cell.read();
        c.binding.is_some() && c.ground == ground_epoch()
    }

    /// The name a definition whose body this thread checks declares the
    /// open cell this var stands for by ([`Declared`]).
    pub fn declared_name(&self) -> Option<ArcStr> {
        DECLARED.with_borrow(|d| d.name_of(self))
    }

    /// Whether the open cell this var stands for is a variable a definition
    /// whose body this thread checks writes: its bound is the signature's,
    /// `Any` where it writes none, which the body may not add to.
    pub(super) fn declared_here(&self) -> bool {
        DECLARED.with_borrow(|d| d.each_of(self, |_| true))
    }

    /// Whether this thread is checking the body of a definition that
    /// declares variables.
    pub(super) fn checking_a_body() -> bool {
        DECLARED.with_borrow(|d| d.0.is_some())
    }

    /// The open cell this var stands for: its own, or the end of a chain
    /// of bindings to vars (a merged cell's forward link); `None` when
    /// the chain ends bound.
    pub fn open_cell(&self) -> Option<TVar> {
        let mut tv = self.clone();
        loop {
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let next = match &tv.cell().read().binding {
                None => None,
                Some(Type::TVar(next)) => Some(next.clone()),
                Some(_) => return None,
            };
            match next {
                None => return Some(tv),
                Some(next) => tv = next,
            }
        }
    }

    /// Bind the cell, replacing any binding.
    #[doc(hidden)]
    pub fn bind(&self, t: Type) {
        self.write_binding(t, true)
    }

    /// Bind the cell; `reaching` when `t` may reach an open cell a
    /// binding it replaces did not.
    fn write_binding(&self, t: Type, reaching: bool) {
        self.write_binding_in(t, reaching, &mut LPooled::take())
    }

    /// [`Self::write_binding`], lowering through `seen` ([`lower_in`]).
    fn write_binding_in(&self, t: Type, reaching: bool, seen: &mut Lowered) {
        super::bounds::old_binding(self, &t);
        lower_in(&t, self.level(), seen);
        let cell = self.cell();
        let mut c = cell.write();
        if decided_as(&c, &t) {
            if reaching && c.binding.is_some() {
                bound_cell_changes();
            }
            c.set_binding(Some(t))
        }
    }

    /// Add a conjunct to this var's cell constraints (deduped).
    pub fn add_cell_constraint(&self, c: Type) {
        let cell = self.cell();
        let existing: SmallVec<[Type; 1]> = cell.read().above.declared().into();
        let new = new_conjuncts(&existing, [c]);
        let level = cell.read().level;
        for c in new.iter() {
            lower(c, level)
        }
        if new.is_empty() {
            return;
        }
        let mut c = cell.write();
        if !decided(&c) {
            return;
        }
        if c.binding.is_some() {
            bound_cell_changes();
        }
        new.iter().for_each(|t| c.above.push_declared(t.clone()))
    }

    /// The refusal of the bounds `needs` a body needs of the variable of its
    /// definition this cell is, which the variable's own bound does not
    /// imply, with the bound to write in the signature: its own conjuncts
    /// that none of `needs` implies, and `needs`.
    pub(super) fn undeclared_bound(&self, env: &Env, needs: &[&Type]) -> CompactString {
        format_compact!("{}", UndeclaredBound::new(self, env, needs))
    }

    /// The refusal naming every bound of `needs` the signature of a
    /// definition being checked does not declare for this, its variable.
    pub fn undeclared_needs(
        &self,
        env: &Env,
        needs: &[Type],
    ) -> Result<Option<CompactString>> {
        let Some(v) = self.open_cell().filter(|v| v.is_rigid() && v.declared_here())
        else {
            return Ok(None);
        };
        let target = v.stands_for();
        let mut lacking: SmallVec<[&Type; 2]> = SmallVec::new();
        for c in needs {
            if !c.reaches_cell(target) && !v.conjunct_implies(env, c)? {
                lacking.push(c)
            }
        }
        Ok((!lacking.is_empty()).then(|| v.undeclared_bound(env, &lacking)))
    }

    /// Refuse a conjunct that reaches this cell under a constructor: no
    /// finite type satisfies `self ⊆ C<..self..>`.
    pub(super) fn check_finite_conjunct(&self, env: &Env, c: &Type) -> Result<()> {
        c.seed_refs(env);
        if cycle_toward(&self.cell(), c, Toward::Above) == Some(Cycle::Constructor) {
            return Err(super::contains::InfiniteType.into());
        }
        Ok(())
    }

    /// Add the conjunct `c` a body needs of the cell: the variable of a
    /// definition being checked takes none its signature does not declare.
    pub fn add_body_bound(&self, env: &Env, c: Type) -> Result<()> {
        if matches!(&c, Type::TVar(u) if u.same_cell(self)) {
            return Ok(());
        }
        self.check_finite_conjunct(env, &c)?;
        if !self.declared_here()
            && !self.is_rigid()
            && !self.is_closed()
            && !self.earlier_task()
        {
            self.add_cell_constraint(c);
            return Ok(());
        }
        match self.conjunct_implies(env, &c)? {
            true => Ok(()),
            false => bail!("{}", self.undeclared_bound(env, &[&c])),
        }
    }

    /// What the program wrote of the cell ([`TCell::declared`]).
    pub fn cell_declared(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.declared().into()
    }

    /// What the check learned the cell flows to ([`TCell::upper`]).
    pub fn cell_upper(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.upper().into()
    }

    /// Everything the cell's binding must fit ([`TCell::above`]).
    pub fn cell_above(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.all().into()
    }

    /// Whether one of the cell's conjuncts implies the bound `c`
    /// ([`Type::implies`]).
    pub(crate) fn conjunct_implies(&self, env: &Env, c: &Type) -> Result<bool> {
        for own in self.cell_above().iter() {
            if own.implies(env, c)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Whether an open cell may be bound to a type that holds an error: no
    /// conjunct of its own says `NoError`.
    pub fn may_hold_error(&self, env: &Env) -> Result<bool> {
        Ok(!self.conjunct_implies(env, &Type::Bound(Bound::NoError))?)
    }

    /// The cell's lower bounds (cloned out).
    pub fn cell_lower(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().lower.clone()
    }

    /// Bound the open cell from below by `t` (deduped, and a bound that a
    /// union bound holds as a member is not kept beside it): whatever it
    /// binds to must contain `t`. The caller has checked the cell's
    /// conjuncts admit `t`; they are handed to `t`'s open cells as a
    /// binding's are.
    pub(crate) fn add_lower(&self, t: Type) {
        let cell = self.cell();
        let (existing, level) = {
            let c = cell.read();
            let existing = if c.lower.is_empty() {
                None
            } else {
                let mut out: LPooled<Vec<Type>> = LPooled::take();
                out.extend(c.lower.iter().cloned());
                Some(out)
            };
            (existing, c.level)
        };
        if let Some(existing) = &existing {
            let held = |m: &Type| {
                existing.iter().any(|e| union_identical(e, m) || union_member(e, m))
            };
            if held(&t) || matches!(&t, Type::Set(ms) if ms.iter().all(held)) {
                return;
            }
        }
        lower(&t, level);
        let mut drop_from: Option<LPooled<Vec<bool>>> = None;
        if let Some(existing) = &existing
            && matches!(&t, Type::Set(_))
        {
            let mut flags: LPooled<Vec<bool>> = LPooled::take();
            let mut any = false;
            for e in existing.iter() {
                let m = union_member(&t, e);
                any |= m;
                flags.push(m);
            }
            if any {
                drop_from = Some(flags);
            }
        }
        drop(existing);
        let mut c = cell.write();
        if decided_as(&c, &t) {
            if c.binding.is_some() {
                bound_cell_changes();
            }
            if let Some(drop_from) = &drop_from
                && c.lower.len() == drop_from.len()
            {
                let mut drop_iter = drop_from.iter();
                c.lower.retain(|_| !*drop_iter.next().unwrap());
            }
            c.lower.push(t)
        }
    }

    pub fn read<'a>(&'a self) -> GcRwLockReadGuard<'a, TVarLink> {
        self.link.read()
    }

    pub fn write<'a>(&'a self) -> GcRwLockWriteGuard<'a, TVarLink> {
        let writes = count_write();
        let mut link = self.link.write();
        link.written = writes;
        link
    }

    /// Whether the cell holds the bound conjunct `b`.
    pub(crate) fn requires(&self, b: Bound) -> bool {
        self.cell()
            .read()
            .above
            .all()
            .iter()
            .any(|c| matches!(c, Type::Bound(x) if *x == b))
    }

    /// Whether the cell holds the `Concrete` conjunct.
    #[doc(hidden)]
    pub fn requires_concrete(&self) -> bool {
        self.requires(Bound::Concrete)
    }

    /// Whether the cell holds the `Data` conjunct.
    pub(crate) fn requires_data(&self) -> bool {
        self.requires(Bound::Data)
    }

    pub(super) fn normalize_int(&self, cx: &mut super::normalize::NormCx) -> Self {
        // First visit only. Clone the binding out, normalize unlocked,
        // write back: the lock is non-reentrant.
        // A cell an earlier task owns keeps its binding as it stands: the
        // normal form means the same, and writing it would be a decision.
        // The normal form reaches only cells its source reached.
        if cx.visited.cells.insert(self.cell_addr())
            && !self.earlier_task()
            && let Some(t) = self.binding()
            && let Some(n) = t.normalize_int(cx)
        {
            self.write_binding(n, false);
        }
        self.clone()
    }

    /// Clear the binding, and the requirement a ⊥ binding carried; the
    /// constraints stay.
    pub fn unbind(&self) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.binding.is_some() && !decided(&c) {
            return;
        }
        if c.binding.is_some() {
            bound_cell_changes();
        }
        c.set_binding(None);
        c.facts.remove(CellFact::BottomRequired);
    }

    /// Open a rigid gate on the open cell this var stands for
    /// ([`Self::open_cell`]: a merge re-points one var and leaves the
    /// others reading a cell that forwards), else on the cell it reads;
    /// see [`TCell::rigid_gates`].
    pub fn open_rigid(&self) -> RigidGate {
        let cell = match self.open_cell() {
            Some(open) => open.cell(),
            None => self.cell(),
        };
        {
            let mut c = cell.write();
            gated(&c);
            c.rigid_gates += 1;
        }
        RigidGate { kind: RigidKind::Cell(cell) }
    }

    /// Open a thread-local rigid gate without mutating the shared `TCell`,
    /// for read-only walks (`Holds::function`) over earlier-task cells.
    pub(crate) fn open_local_rigid(&self) -> RigidGate {
        let addr = match self.open_cell() {
            Some(open) => open.cell_addr(),
            None => self.cell_addr(),
        };
        LOCAL_RIGID.with_borrow_mut(|v| v.push(addr));
        LOCAL_RIGID_COUNT.set(LOCAL_RIGID_COUNT.get() + 1);
        RigidGate { kind: RigidKind::Local(addr) }
    }

    pub(crate) fn is_local_rigid(&self) -> bool {
        LOCAL_RIGID_COUNT.get() > 0 && {
            let addr = self.cell_addr();
            LOCAL_RIGID.with_borrow(|v| v.contains(&addr))
        }
    }

    /// Whether a compile task started before the running one created the
    /// cell.
    #[doc(hidden)]
    pub fn earlier_task(&self) -> bool {
        earlier_task(&self.cell().read())
    }

    #[doc(hidden)]
    pub fn is_rigid(&self) -> bool {
        self.read().cell.read().rigid_gates > 0 || self.is_local_rigid()
    }

    /// Whether the cell holds ⊥ as its input's end settled it.
    pub(super) fn settled_bottom(&self) -> bool {
        let cell = self.cell();
        let c = cell.read();
        matches!(c.binding, Some(Type::Bottom)) && c.facts.contains(CellFact::Settled)
    }

    /// Whether the cell holds a non-bottom type settled solely from its upper
    /// bounds when its input ended (nothing flowed into it).
    pub(super) fn settled_at_bound(&self) -> bool {
        let cell = self.cell();
        let c = cell.read();
        c.facts.contains(CellFact::Settled | CellFact::Demanded)
            && c.binding.as_ref().is_some_and(|b| !matches!(b, Type::Bottom))
    }

    /// Whether the cell was settled by its input's end with nothing flowing in
    /// (to ⊥ or to its upper bound).
    pub(super) fn settled_undecided(&self) -> bool {
        self.settled_bottom() || self.settled_at_bound()
    }

    fn mark(&self, fact: CellFact) {
        let cell = self.cell();
        let mut c = cell.write();
        if !c.facts.contains(fact) && decided(&c) {
            c.facts |= fact;
        }
    }

    /// Mark the cell settled by its input's end; see [`CellFact::Settled`].
    pub(super) fn mark_settled(&self) {
        self.mark(CellFact::Settled)
    }

    /// Mark the cell as fixed solely from its upper bounds; see [`CellFact::Demanded`].
    pub(super) fn mark_demanded(&self) {
        self.mark(CellFact::Demanded)
    }

    /// Whether the cell was fixed solely from its upper bounds; see
    /// [`CellFact::Demanded`].
    #[doc(hidden)]
    pub fn is_demanded(&self) -> bool {
        self.cell().read().facts.contains(CellFact::Demanded)
    }

    /// Whether a ⊥ was produced into the cell while it was open: a
    /// binding over ⊥ that took its type from its first use.
    #[doc(hidden)]
    pub fn bottom_fed(&self) -> bool {
        self.cell().read().facts.contains(CellFact::BottomFed)
    }

    pub(super) fn would_cycle(&self, t: &Type) -> bool {
        would_cycle_inner(&self.cell(), t)
    }

    /// True iff both vars share one binding cell (aliases of each other).
    pub fn same_cell(&self, other: &Self) -> bool {
        self.cell_addr() == other.cell_addr()
    }

    /// The cell this var stands for: its own, or the end of the forward
    /// links merges left ([`Self::open_cell`], bound or not).
    fn end_cell(&self) -> CellRef {
        let mut cell = self.cell();
        loop {
            let next = match &cell.read().binding {
                Some(Type::TVar(next)) => Some(next.cell()),
                _ => None,
            };
            match next {
                Some(next) => cell = next,
                None => return cell,
            }
        }
    }

    /// The address of [`Self::end_cell`].
    pub fn stands_for(&self) -> usize {
        self.end_cell().addr()
    }

    /// Identity of the shared binding cell, for set membership tests.
    #[doc(hidden)]
    pub fn cell_addr(&self) -> usize {
        self.read().cell.addr()
    }

    /// `self`'s cell under `like`'s name when a program wrote that name: a
    /// parameter's cell merged into a declared quantifier's keeps the
    /// quantifier's name in a copy, since a signature finds its
    /// quantifiers by name. Inferred names of one cell collapse to one.
    pub(crate) fn named_as(&self, like: &Self) -> Self {
        match self.name == like.name || like.name.starts_with('_') {
            true => self.clone(),
            false => self.renamed(like.name.clone()),
        }
    }

    /// A copy's image `r` of this var's binding, under this var's name
    /// ([`Self::named_as`]) when `r` is a var: the binding is a merge's
    /// forward link, and the var a second name for the cell it reaches.
    pub(crate) fn forwarded_as(&self, r: Type) -> Type {
        match &r {
            Type::TVar(v) => Type::TVar(v.named_as(self)),
            _ => r,
        }
    }

    /// A fresh cell standing for this one in a copy: the name, and the
    /// conjuncts, refusal and binding rebuilt through `walk`; memoized
    /// by cell in `fresh`, so a copy keeps the source's alias topology. A
    /// var whose cell a merge forwarded to a cell the copy holds an image
    /// of names that image, whether or not its own cell is copied.
    fn freshen<M: Forwards>(
        &self,
        fresh: &mut AHashMap<usize, TVar>,
        memo: &mut M,
        how: Fresh,
        walk: impl Fn(&Type, &mut AHashMap<usize, TVar>, &mut M) -> Option<Type>,
    ) -> TVar {
        let addr = self.cell_addr();
        if let Some(f) = fresh.get(&addr) {
            return f.named_as(self);
        }
        if !fresh.is_empty()
            && matches!(self.read().cell.read().binding, Some(Type::TVar(_)))
            && let Some(end) = memo.ends().open_cell(self)
            && let Some(f) = fresh.get(&end)
        {
            return f.named_as(self);
        }
        let f = match how {
            Fresh::Copy => self.fresh_copy(),
            Fresh::Generic if self.level().is_generic() => {
                TVar::empty_named(self.name.clone())
            }
            Fresh::Generic => return self.clone(),
        };
        self.copy_into(&f, fresh, memo, walk);
        f
    }

    /// Make the empty cell `f` this var's copy in `fresh`: the conjuncts,
    /// lower bounds and binding rebuilt through `walk`, the facts and
    /// [`TCell::naming`] kept.
    fn copy_into<M: Forwards>(
        &self,
        f: &TVar,
        fresh: &mut AHashMap<usize, TVar>,
        memo: &mut M,
        walk: impl Fn(&Type, &mut AHashMap<usize, TVar>, &mut M) -> Option<Type>,
    ) {
        fresh.insert(self.cell_addr(), f.clone());
        for c in self.cell_above() {
            let c = walk(&c, fresh, memo).unwrap_or(c);
            f.add_cell_constraint(c);
        }
        for t in self.cell_lower() {
            f.add_lower(walk(&t, fresh, memo).unwrap_or(t));
        }
        // what the source's checks learned holds of every copy
        let facts = self.cell().read().facts;
        f.cell().write().facts |= facts;
        if let Some(t) = self.binding() {
            memo.in_binding(true);
            let t = walk(&t, fresh, memo).unwrap_or(t);
            memo.in_binding(false);
            f.write_binding_in(t, true, memo.lowered());
        }
    }
}

thread_local! {
    /// The cells whose contents the syntax codec is writing, innermost
    /// last.
    static WRITING: RefCell<SmallVec<[usize; 8]>> = RefCell::new(SmallVec::new());
}

/// What the syntax codec writes of `tv`'s cell, its bound and what it declares;
/// `None` for a cell met inside its own contents, which has no syntax: the
/// parser refuses a bound that reaches its own variable.
fn cell_contents<R>(tv: &TVar, f: impl FnOnce(Option<&Type>, &[Type]) -> R) -> Option<R> {
    struct Writing;
    impl Drop for Writing {
        fn drop(&mut self) {
            WRITING.with_borrow_mut(|w| w.pop());
        }
    }
    let cell = tv.cell();
    let key = cell.addr();
    if WRITING.with_borrow(|w| w.contains(&key)) {
        return None;
    }
    WRITING.with_borrow_mut(|w| w.push(key));
    let _writing = Writing;
    let cell = cell.read();
    Some(f(cell.binding.as_ref(), cell.above.declared()))
}

/// Under an image session the wrapper and its cell are shared objects
/// ([`image::tvar_encode`]); the syntax codec writes the cell's
/// contents (`Option<Type>`, then `Vec<Type>`) and mints a fresh variable.
impl Pack for TVar {
    fn encoded_len(&self) -> usize {
        if image::is_encoding() {
            return image::tvar_len(self);
        }
        self.name.encoded_len()
            + cell_contents(self, |bound, constraints| {
                1 + bound.map_or(0, |t| t.encoded_len())
                    + constraints
                        .iter()
                        .fold(pack::varint_len(constraints.len() as u64), |n, t| {
                            n + t.encoded_len()
                        })
            })
            .unwrap_or(0)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        if image::is_encoding() {
            return image::tvar_encode(self, buf);
        }
        self.name.encode(buf)?;
        cell_contents(self, |bound, constraints| {
            match bound {
                None => buf.put_u8(0),
                Some(t) => {
                    buf.put_u8(1);
                    t.encode(buf)?
                }
            }
            pack::encode_varint(constraints.len() as u64, buf);
            constraints.iter().try_for_each(|t| t.encode(buf))
        })
        .unwrap_or(Err(PackError::InvalidFormat))
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if image::is_decoding() {
            return image::tvar_decode(buf);
        }
        let name = <ArcStr as Pack>::decode(buf)?;
        let bound = <Option<Type> as Pack>::decode(buf)?;
        let constraints = <Vec<Type> as Pack>::decode(buf)?;
        // A fresh id is sound: the typechecker re-aliases same-named tvars
        // within a scope.
        let tv = TVar::empty_generic(name);
        if let Some(t) = bound {
            tv.bind(t)
        }
        {
            let cell = tv.cell();
            let mut cell = cell.write();
            for c in constraints {
                cell.above.add_declared(c);
            }
        }
        Ok(tv)
    }
}
