pub(crate) mod arena;
mod decl;
mod narrow;
mod order;
mod task;
#[cfg(test)]
mod test;
mod type_ops;

use decl::{DECLARED, HELD, prints_held};
use order::Ground;
use task::{lower_in, union_member};

pub use arena::{AtStatement, CellId, CellScope, ForeignWrite};
pub(crate) use arena::{CellMut, InferCell, bind_epoch, bump_ground_epoch, ground_epoch};
pub(crate) use decl::{Declared, Message};
pub use decl::{Declaring, HeldQuantifiers};
pub(super) use decl::{
    Printing, Subst, UndeclaredBound, fmt_rigid, fmt_scheme, keep_quantifiers,
    printed_name, printed_rigid_name, printed_scheme_name, quantifiers_apart,
};
pub use narrow::OpenOverAny;
pub(crate) use order::prove_ground_by_parts;
pub(super) use order::{
    Cycle, Toward, cycle_toward_tv, would_cycle_open_tv, would_cycle_tv,
};
pub(crate) use task::Fresh;
pub use task::{AtLevel, InContext, StandingEnds, TaskContext, current_level};
pub(super) use task::{CopyMemo, Forwards, Lowered, cell_writes, lower};
pub(crate) use type_ops::OpenVar;

use crate::{
    AddrSet, LambdaId,
    env::{Bind, Env},
    expr::{ModPath, Origin},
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
};
use triomphe::Arc;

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

/// What a bound cell keeps of its binding until the binding is written.
#[derive(Debug, Clone)]
pub(crate) enum OfBinding {
    /// Its resolved form ([`TVar::ground_resolved`]), while the proof at
    /// `InferCell::ground` stands.
    Resolved(Type),
    /// The open cells it reaches, for a cell not proved ground.
    OpenBelow(OpenBelow),
}

/// The open cells a bound cell's binding reaches, each once in the order
/// a walk meets them, found at a `ground_epoch`: they hold while that
/// epoch stands and each is still open, as only a change to a bound cell
/// or the binding of an open one changes what a binding reaches.
#[derive(Debug, Clone)]
pub(crate) struct OpenBelow {
    epoch: u64,
    cells: SmallVec<[TVar; 4]>,
}

// Every node-walked activation holds a cell.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<InferCell>() <= 216);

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
    /// The cell was closed over by its definition's generalization (`TVar::generalize`):
    /// later written-type application checks must verify rather than mutate its bounds.
    Closed,
}

/// Which rigid variables predicate helpers enforce bounds on.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum RigidCheck {
    None,
    Skolems,
    All,
}

impl RigidCheck {
    pub(crate) fn is_fixed(self, r: &super::RigidRef) -> bool {
        match self {
            Self::None => false,
            Self::Skolems => r.skolem_depth() > 0,
            Self::All => true,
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

/// The note a refusal over `types` ends with where they reach a cell an
/// input's end settled to ⊥: the binding a later input can name that
/// holds the cell, made first, to declare.
pub fn settled_note(env: &Env, types: &[&Type]) -> Option<CompactString> {
    let mut all: LPooled<Vec<Arc<super::Settled>>> = LPooled::take();
    for t in types {
        t.collect_settled(&mut all);
    }
    let settled: SmallVec<[super::SettledId; 4]> =
        all.drain(..).filter(|s| s.is_settled_bottom()).map(|s| s.id).collect();
    settled_note_for(env, &settled)
}

fn settled_note_for(env: &Env, settled: &[super::SettledId]) -> Option<CompactString> {
    if settled.is_empty() {
        return None;
    }
    let b = binding_holding_settled(env, settled)?;
    Some(format_compact!(
        "it holds the type of `{}` ({}), settled when its input ended; declare {}'s \
         type where it is bound",
        b.name,
        BoundAt(b, None),
        b.name
    ))
}

/// The binding a program can name, made first, whose type reaches one of
/// the settled tombstones in `ids`.
fn binding_holding_settled<'a>(
    env: &'a Env,
    ids: &[super::SettledId],
) -> Option<&'a Arc<Bind>> {
    (&env.lexical.binds)
        .into_iter()
        .flat_map(|(_, names)| names.into_iter().map(|(_, id)| *id))
        .filter_map(|id| env.by_id.get(&id))
        .filter(|b| {
            !crate::is_lowered(&b.name) && ids.iter().any(|id| b.typ.reaches_settled(*id))
        })
        .min_by_key(|b| b.id)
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

/// The settled-⊥ or bound-settled tombstones whose settling is why `container`
/// fails to hold `contained`: the relation fails on copies as they stand, and
/// passes on copies with those tombstones opened (preserving their upper bounds).
/// A refusal another part or union member causes still fails with them open,
/// so declaring the binding would not lift it.
fn settled_cause(
    env: &Env,
    container: &Type,
    contained: &Type,
    exact: bool,
) -> SmallVec<[super::SettledId; 4]> {
    thread_local! {
        static PROBING: Cell<bool> = const { Cell::new(false) };
    }
    if PROBING.get() {
        return SmallVec::new();
    }
    let mut all: LPooled<Vec<Arc<super::Settled>>> = LPooled::take();
    container.collect_settled(&mut all);
    contained.collect_settled(&mut all);
    let settled: SmallVec<[Arc<super::Settled>; 4]> =
        all.drain(..).filter(|s| s.is_settled_undecided()).collect();
    if settled.is_empty() {
        return SmallVec::new();
    }
    let probe_copies = |open_settled: bool| {
        super::bounds::scoped(|| {
            let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            let mut opened_cells: SmallVec<[TVar; 4]> = SmallVec::new();
            let (container, contained) = if open_settled {
                let mut opened: LPooled<AHashMap<super::SettledId, TVar>> =
                    LPooled::take();
                for s in settled.iter() {
                    let open = TVar::empty_named(s.name.clone());
                    known.insert(open.cell_addr(), open.clone());
                    opened.insert(s.id, open.clone());
                    opened_cells.push(open);
                }
                for (s, open) in settled.iter().zip(opened_cells.iter()) {
                    for c in s.above.iter() {
                        let c = c.open_settled(&opened).unwrap_or_else(|| c.clone());
                        let c = c.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or(c);
                        open.add_cell_constraint(c);
                    }
                }
                let c1 =
                    container.open_settled(&opened).unwrap_or_else(|| container.clone());
                let c2 =
                    contained.open_settled(&opened).unwrap_or_else(|| contained.clone());
                (
                    c1.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or(c1),
                    c2.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or(c2),
                )
            } else {
                (
                    container
                        .reset_tvars_int(&mut known, Fresh::Copy)
                        .unwrap_or_else(|| container.clone()),
                    contained
                        .reset_tvars_int(&mut known, Fresh::Copy)
                        .unwrap_or_else(|| contained.clone()),
                )
            };
            match exact {
                true => super::bounds::unifies(env, &[(&container, &contained)]),
                false => super::bounds::Solving::default().probe_opened(
                    env,
                    &contained,
                    &container,
                    &opened_cells,
                ),
            }
        })
    };
    let _probing = crate::Restore::replace(&PROBING, true);
    match probe_copies(true) && !probe_copies(false) {
        true => settled.into_iter().map(|s| s.id).collect(),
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

/// Handle to a solver-owned inference cell (`CellId`) paired with its display name.
#[derive(Clone)]
pub struct TVar {
    pub name: ArcStr,
    pub(crate) cell: CellId,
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
        let r = ensure_sufficient(|| {
            let mut s = f.debug_struct("TVar");
            s.field("name", &self.name).field("cell", &self.cell);
            let (binding, above, lower, level) = self.peek(|c| {
                (
                    c.binding.clone(),
                    SmallVec::<[Type; 1]>::from(c.above.all()),
                    c.lower.clone(),
                    c.level,
                )
            });
            s.field("binding", &binding)
                .field("above", &above)
                .field("lower", &lower)
                .field("level", &level);
            s.finish()
        });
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
        self.peek(|c| {
            (c.binding.is_some() || !c.lower.is_empty())
                .then(|| (c.binding.clone(), c.lower.clone()))
        })
    }
}

thread_local! {
    pub(super) static PRINTING_CELLS: RefCell<AddrSet> = RefCell::new(AddrSet::default());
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
                let (typ, cons, below) = self.peek(|cell| {
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                });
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
                        if let Some(Type::Rigid(r)) = &typ
                            && printed_rigid_name(r) == name
                        {
                            return write!(f, "{r}");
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
        let cell = arena::alloc(InferCell::default());
        let tag = cell.addr() >> 3;
        let name = ArcStr::from(format_compact!("_{tag}").as_str());
        Self { name, cell }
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
        let (a0, b0) = self.end_addr_and_binding();
        let (a1, b1) = other.end_addr_and_binding();
        if a0 == a1 || memo.hit(a0, a1) {
            return true;
        }
        let eq = match (b0, b1) {
            (None, None) => true,
            (Some(b0), Some(b1)) => b0.eq_with_memo(&b1, rc, memo),
            _ => false,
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
        let (a0, b0) = self.end_addr_and_binding();
        let (a1, b1) = other.end_addr_and_binding();
        if a0 == a1 || memo.hit(a0, a1) {
            return Ordering::Equal;
        }
        let ord = match (b0, b1) {
            (None, None) => Ordering::Equal,
            (None, Some(_)) => Ordering::Less,
            (Some(_), None) => Ordering::Greater,
            (Some(b0), Some(b1)) => b0.cmp_with_memo(&b1, rc, memo),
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
        let (addr, b) = self.end_addr_and_binding();
        if let Some(h) = memo.get_type(addr) {
            return h;
        }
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
        Self { name, cell: arena::alloc(InferCell::default()) }
    }

    /// A fresh variable no definition owns yet, as written in source.
    pub fn empty_generic(name: ArcStr) -> Self {
        let cell = InferCell { level: Level::GENERIC, ..InferCell::default() };
        Self { name, cell: arena::alloc(cell) }
    }

    /// The cell's level (`InferCell::level`).
    #[inline]
    #[doc(hidden)]
    pub fn level(&self) -> Level {
        self.peek(|c| c.level)
    }

    /// An empty cell of the same name and level.
    pub(crate) fn fresh_copy(&self) -> Self {
        let cell = InferCell { level: self.level(), ..InferCell::default() };
        Self { name: self.name.clone(), cell: arena::alloc(cell) }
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

    #[inline]
    pub(crate) fn is_closed(&self) -> bool {
        self.peek(|c| c.facts.contains(CellFact::Closed))
    }

    #[inline]
    pub(crate) fn is_owned(&self) -> bool {
        arena::is_owned(&self.cell)
    }

    pub(crate) fn set_level(&self, level: Level) {
        let cur = self.level();
        if cur != level {
            let _ = self.try_decide_write(|| None, |c| c.level = level);
        }
    }

    /// Claim the cell, generic or not, for `level` unless it is foreign
    /// or already belongs at that depth or shallower.
    pub(crate) fn claim(&self, level: Level) {
        ensure_sufficient(|| {
            let mut work: LPooled<Vec<TVar>> = LPooled::take();
            work.push(self.clone());
            while let Some(tv) = work.pop() {
                if !tv.is_owned() || tv.level().depth() <= level.depth() {
                    continue;
                }
                let lowered = tv
                    .try_write(|c| {
                        (c.level.depth() > level.depth()).then(|| {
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
                    })
                    .flatten();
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
        Self { name, cell: arena::alloc(InferCell::bound(typ)) }
    }

    pub fn bound(typ: Type) -> Self {
        Self::named(arcstr::literal!("_"), typ)
    }

    /// The same cell under another name.
    pub fn renamed(&self, name: ArcStr) -> Self {
        Self { name, cell: self.cell.clone() }
    }

    /// The cell's handle.
    #[inline]
    pub(crate) fn cell_id(&self) -> &CellId {
        &self.cell
    }

    /// Write to this cell if it is owned by the active scope.
    #[inline]
    pub(crate) fn try_write<R>(
        &self,
        f: impl FnOnce(&mut CellMut<'_>) -> R,
    ) -> Option<R> {
        arena::try_write(&self.cell, f)
    }

    /// Write to this cell, panicking if it is not owned by the active scope.
    #[inline]
    pub(crate) fn write_cell<R>(&self, f: impl FnOnce(&mut CellMut<'_>) -> R) -> R {
        arena::try_write(&self.cell, f)
            .expect("BUG: write_cell on unowned parent/foreign cell")
    }

    /// Write to this cell if owned; otherwise record a foreign decision attempt.
    #[inline]
    pub(crate) fn try_decide_write<R>(
        &self,
        would: impl FnOnce() -> Option<Type>,
        f: impl FnOnce(&mut CellMut<'_>) -> R,
    ) -> Option<R> {
        arena::try_decide_write(&self.cell, would, f)
    }

    /// Record a foreign decision attempt on this cell if it is not owned.
    #[inline]
    pub(crate) fn decide(&self, would: impl FnOnce() -> Option<Type>) -> bool {
        arena::decide(&self.cell, would)
    }

    /// The cell's binding, cloned out (never recurse under the borrow).
    #[inline]
    pub fn binding(&self) -> Option<Type> {
        self.peek(|c| c.binding.clone())
    }

    #[inline]
    pub fn is_bound(&self) -> bool {
        self.peek(|c| c.binding.is_some())
    }

    /// `f` of the cell, read once (never mutate cells inside `f`).
    #[inline]
    pub(crate) fn peek<R>(&self, f: impl FnOnce(&InferCell) -> R) -> R {
        arena::read(&self.cell, f)
    }

    /// The open cells this bound cell's binding reaches, as kept
    /// ([`OpenBelow`]), where that still holds.
    pub(crate) fn open_below(&self) -> Option<SmallVec<[TVar; 4]>> {
        let epoch = ground_epoch();
        let cells = self.peek(|c| match c.of_binding.as_deref() {
            Some(OfBinding::OpenBelow(o)) if o.epoch == epoch && c.binding.is_some() => {
                Some(o.cells.clone())
            }
            _ => None,
        })?;
        cells.iter().all(|v| !v.is_bound()).then_some(cells)
    }

    /// Keep `cells`, found by a walk begun at `epoch`, as the open cells
    /// this bound cell's binding reaches.
    pub(crate) fn keep_open_below(&self, epoch: u64, cells: &[TVar]) {
        if !self.is_owned() {
            return;
        }
        let is_already_ground = self.peek(|c| c.binding.is_none() || c.ground == epoch);
        if !is_already_ground {
            arena::cache_of_binding(
                &self.cell,
                epoch,
                OfBinding::OpenBelow(OpenBelow { epoch, cells: cells.into() }),
                false,
            );
        }
    }

    /// Whether the cell is unbound.
    #[inline]
    pub(crate) fn is_open(&self) -> bool {
        self.peek(|c| c.binding.is_none())
    }

    fn ground_judgment(&self, j: Judgment) -> Ground {
        let epoch = ground_epoch();
        self.peek(|c| match &c.binding {
            Some(_) if c.ground == epoch && c.kept.clear.contains(j) => {
                Ground::Kept(false)
            }
            Some(_) if c.ground == epoch && c.kept.found.contains(j) => {
                Ground::Kept(true)
            }
            Some(b) if c.ground == epoch => {
                Ground::Unjudged { binding: b.clone(), epoch }
            }
            _ => Ground::Unproved,
        })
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
            Ground::Unjudged { binding, epoch } => {
                let (r, keep) = judge(&binding);
                if keep && r.is_none() {
                    arena::keep_judgment(&self.cell, epoch, j, false);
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
            Ground::Unjudged { binding, epoch } => {
                let (found, keep) = judge(&binding);
                if keep {
                    arena::keep_judgment(&self.cell, epoch, j, found);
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
        let binding = self.peek(|c| match (&c.binding, c.of_binding.as_deref()) {
            (Some(_), Some(OfBinding::Resolved(r))) if c.ground == epoch => {
                Ok(Some(r.clone()))
            }
            (Some(b), _) if c.ground == epoch => Err(b.clone()),
            _ => Ok(None),
        });
        let binding = match binding {
            Ok(done) => return done,
            Err(b) => b,
        };
        let (r, keep) = resolve(&binding);
        if keep && ground_epoch() == epoch {
            let same = self.peek(|c| {
                c.binding.as_ref().is_some_and(|cur| {
                    cur.node_key().is_some_and(|k| binding.node_key() == Some(k))
                        || cur == &binding
                })
            });
            if same {
                arena::cache_of_binding(
                    &self.cell,
                    epoch,
                    OfBinding::Resolved(r.clone()),
                    true,
                );
            }
        }
        Some(r)
    }

    #[inline]
    pub(super) fn ground_at(&self, epoch: u64) -> bool {
        self.peek(|c| c.binding.is_some() && c.ground == epoch)
    }

    /// Whether the cell is bound and proved, at the current
    /// `ground_epoch`, to reach no open cell. Reads the proof, walks
    /// nothing.
    #[inline]
    pub(crate) fn ground_now(&self) -> bool {
        self.ground_at(ground_epoch())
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
        #[cfg(test)]
        CHAIN_STEPS.with(|n| n.set(n.get() + 1));
        if !self.is_bound() {
            return Some(self.clone());
        }
        let first = self.peek(|c| match &c.binding {
            None => Ok(None),
            Some(Type::TVar(next)) => Ok(Some(next.clone())),
            Some(_) => Err(()),
        });
        let mut tv = match first {
            Ok(None) => return Some(self.clone()),
            Ok(Some(next)) => next,
            Err(()) => return None,
        };
        loop {
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            if !tv.is_bound() {
                return Some(tv);
            }
            let next = tv.peek(|c| match &c.binding {
                None => Ok(None),
                Some(Type::TVar(next)) => Ok(Some(next.clone())),
                Some(_) => Err(()),
            });
            match next {
                Ok(None) => return Some(tv),
                Ok(Some(next)) => tv = next,
                Err(()) => return None,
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
        self.write_binding_in(t, reaching, &mut Lowered::new())
    }

    /// [`Self::write_binding`], lowering through `seen` ([`lower_in`]).
    fn write_binding_in(&self, t: Type, reaching: bool, seen: &mut Lowered) {
        super::bounds::old_binding(self, &t);
        lower_in(&t, self.level(), seen);
        if !self.is_owned() {
            self.decide(|| Some(t));
            return;
        }
        let _ = self.try_write(|c| {
            if !reaching {
                // Normal-form writeback does not change what open cells are reached.
                let had = c.binding.is_some();
                c.binding = Some(t);
                c.of_binding = None;
                if !had {
                    c.bound_cell_changes();
                }
            } else {
                c.set_binding(Some(t));
            }
        });
    }

    /// Add a conjunct to this var's cell constraints (deduped).
    pub fn add_cell_constraint(&self, c: Type) {
        let (existing, level) = self.peek(|cell| {
            (SmallVec::<[Type; 1]>::from(cell.above.declared()), cell.level)
        });
        let new = new_conjuncts(&existing, [c]);
        for c in new.iter() {
            lower(c, level)
        }
        if new.is_empty() {
            return;
        }
        let _ = self.try_decide_write(
            || None,
            |c| {
                if c.binding.is_some() {
                    c.bound_cell_changes();
                }
                new.iter().for_each(|t| c.above.push_declared(t.clone()));
            },
        );
    }

    /// Refuse a conjunct that reaches this cell under a constructor: no
    /// finite type satisfies `self ⊆ C<..self..>`.
    pub(super) fn check_finite_conjunct(&self, env: &Env, c: &Type) -> Result<()> {
        c.seed_refs(env);
        if cycle_toward_tv(self, c, Toward::Above) == Some(Cycle::Constructor) {
            return Err(super::mismatch::InfiniteType.into());
        }
        Ok(())
    }

    /// Add the conjunct `c` a body needs of the cell.
    pub fn add_body_bound(&self, env: &Env, c: Type) -> Result<()> {
        if matches!(&c, Type::TVar(u) if u.same_cell(self)) {
            return Ok(());
        }
        self.check_finite_conjunct(env, &c)?;
        if !self.is_closed() && self.is_owned() {
            self.add_cell_constraint(c);
            return Ok(());
        }
        match self.conjunct_implies(env, &c)? {
            true => Ok(()),
            false => {
                let _msg = Message::enter();
                let name = printed_name(self);
                bail!(
                    "the body needs '{name} within {c}, which the signature does not \
                     declare: add {c} to the bound of '{name}"
                )
            }
        }
    }

    /// What the program wrote of the cell (`declared` bounds).
    pub fn cell_declared(&self) -> SmallVec<[Type; 1]> {
        self.peek(|c| c.above.declared().into())
    }

    /// What the check learned the cell flows to (`upper` bounds).
    pub fn cell_upper(&self) -> SmallVec<[Type; 1]> {
        self.peek(|c| c.above.upper().into())
    }

    /// Everything the cell's binding must fit (`declared` + `upper` bounds).
    pub fn cell_above(&self) -> SmallVec<[Type; 1]> {
        self.peek(|c| c.above.all().into())
    }

    /// [`Self::cell_above`] but for the cells of it nothing has decided.
    pub fn cell_above_decided(&self) -> SmallVec<[Type; 1]> {
        let open =
            |t: &Type| matches!(t, Type::TVar(v) if !v.same_cell(self) && v.is_open());
        self.peek(|c| c.above.all().iter().filter(|t| !open(t)).cloned().collect())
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
        self.peek(|c| c.lower.clone())
    }

    /// Bound the open cell from below by `t` (deduped, and a bound that a
    /// union bound holds as a member is not kept beside it): whatever it
    /// binds to must contain `t`. The caller has checked the cell's
    /// conjuncts admit `t`; they are handed to `t`'s open cells as a
    /// binding's are.
    pub(crate) fn add_lower(&self, t: Type) {
        let (existing, level) = self.peek(|c| {
            let existing = if c.lower.is_empty() {
                None
            } else {
                let mut out: LPooled<Vec<Type>> = LPooled::take();
                out.extend(c.lower.iter().cloned());
                Some(out)
            };
            (existing, c.level)
        });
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
        if !self.is_owned() {
            self.decide(|| Some(t));
            return;
        }
        let _ = self.try_write(|c| {
            if c.binding.is_some() {
                c.bound_cell_changes();
            }
            if let Some(drop_from) = &drop_from
                && c.lower.len() == drop_from.len()
            {
                let mut drop_iter = drop_from.iter();
                c.lower.retain(|_| !*drop_iter.next().unwrap());
            }
            c.lower.push(t);
        });
    }

    /// Whether the cell holds the bound conjunct `b`.
    pub(crate) fn requires(&self, b: Bound) -> bool {
        self.peek(|c| {
            c.above.all().iter().any(|c| matches!(c, Type::Bound(x) if *x == b))
        })
    }

    /// Whether the cell holds the `Concrete` conjunct.
    #[doc(hidden)]
    pub fn requires_concrete(&self) -> bool {
        self.requires(Bound::Concrete)
    }

    /// Whether the cell holds the `Data` conjunct.
    #[cfg(test)]
    pub(crate) fn requires_data(&self) -> bool {
        self.requires(Bound::Data)
    }

    /// Whether the cell holds a data bound (`Data`, `PackData`, `JsonData`,
    /// or `TomlData`).
    pub(crate) fn requires_any_data(&self) -> bool {
        self.peek(|c| {
            c.above.all().iter().any(|c| {
                matches!(
                    c,
                    Type::Bound(
                        Bound::Data | Bound::PackData | Bound::JsonData | Bound::TomlData
                    )
                )
            })
        })
    }

    pub(super) fn normalize_int(&self, cx: &mut super::normalize::NormCx) -> Self {
        if cx.visited.cells.insert(self.cell_addr())
            && self.is_owned()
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
        let has_binding = self.is_bound();
        if has_binding && !self.decide(|| None) {
            return;
        }
        let _ = self.try_write(|c| {
            c.set_binding(None);
            c.facts.remove(CellFact::BottomRequired);
        });
    }

    // CR claude for claude: [dead/low] The one caller of `mark` passes
    // `CellFact::Closed`, and every other write to a cell's `facts` sets `Closed` or
    // copies another cell's, so `BottomFed` and `BottomRequired` are never set outside
    // a unit test. `bottom_fed` is then always false, the arm of `write_mismatch` that
    // says "inferred from an earlier use" never prints, and the mask on `Closed` in
    // `contract_passthrough` is always zero. `unbind` has only a test caller and
    // `binding_holding` none, here or in ../netidx. Delete the two variants,
    // `bottom_fed`, that arm, `unbind` and `binding_holding`, and make `facts` a
    // `closed: bool`; design/type_operation_scaling.md still names `BottomFed`. Found
    // by reading; not run. (t-tvar-b-04)
    // 2026-12-28 claude: `contract_passthrough` is gone: the mask on `Closed` is now
    // in `Solving::pins`, bounds/contract.rs.
    fn mark(&self, fact: CellFact) {
        if !self.peek(|c| c.facts.contains(fact)) {
            let _ = self.try_decide_write(|| None, |c| c.facts |= fact);
        }
    }

    /// Close this cell at its input's end, replacing a `Bottom` or provisional
    /// `Settled` binding with an input-settled `Type::Settled` tombstone.
    pub(super) fn settle_at_input_end(&self) {
        let _ = self.try_decide_write(
            || None,
            |c| {
                c.facts |= CellFact::Closed;
                match &c.binding {
                    Some(Type::Bottom) => {
                        let above: SmallVec<[Type; 1]> = c.above.all().into();
                        let s = super::Settled::bottom(self.name.clone(), above);
                        c.set_binding(Some(Type::Settled(s)));
                    }
                    Some(Type::Settled(s)) if !s.at_input_end => {
                        let s = s.with_input_end();
                        c.set_binding(Some(Type::Settled(s)));
                    }
                    _ => (),
                }
            },
        );
    }

    /// Whether a ⊥ was produced into the cell while it was open: a
    /// binding over ⊥ that took its type from its first use.
    #[inline]
    #[doc(hidden)]
    pub fn bottom_fed(&self) -> bool {
        self.peek(|c| c.facts.contains(CellFact::BottomFed))
    }

    pub(super) fn would_cycle(&self, t: &Type) -> bool {
        would_cycle_tv(self, t)
    }

    /// True iff both vars share one binding cell (aliases of each other).
    pub fn same_cell(&self, other: &Self) -> bool {
        self.cell == other.cell
    }

    /// The end-of-forwarding address and binding (`None` when unbound).
    fn end_addr_and_binding(&self) -> (usize, Option<Type>) {
        let mut owned: Option<CellId> = None;
        let mut cur: &CellId = &self.cell;
        loop {
            match arena::read(cur, |c| match &c.binding {
                Some(Type::TVar(next)) => Err(next.cell.clone()),
                other => Ok((cur.addr(), other.clone())),
            }) {
                Ok(v) => return v,
                Err(next) => cur = owned.insert(next),
            }
        }
    }

    /// Call `f` with the dereferenced binding of the end cell (`None` when unbound).
    pub(super) fn with_deref_binding<R>(&self, f: impl FnOnce(Option<&Type>) -> R) -> R {
        let (_, binding) = self.end_addr_and_binding();
        f(binding.as_ref())
    }

    /// The address of the cell this var stands for (following forwarding links).
    pub fn stands_for(&self) -> usize {
        let mut owned: Option<CellId> = None;
        let mut cur: &CellId = &self.cell;
        loop {
            match arena::read(cur, |c| match &c.binding {
                Some(Type::TVar(next)) => Err(next.cell.clone()),
                Some(Type::Rigid(r)) => Ok(r.slot_addr()),
                _ => Ok(cur.addr()),
            }) {
                Ok(addr) => return addr,
                Err(next) => cur = owned.insert(next),
            }
        }
    }

    /// Identity of the shared binding cell, for set membership tests.
    #[inline]
    #[doc(hidden)]
    pub fn cell_addr(&self) -> usize {
        self.cell.addr()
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
            && self.is_bound()
            && self.peek(|c| matches!(c.binding, Some(Type::TVar(_))))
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
        let facts = self.peek(|c| c.facts);
        if !facts.is_empty() {
            f.write_cell(|c| c.facts |= facts);
        }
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
    let key = tv.cell_addr();
    if WRITING.with_borrow(|w| w.contains(&key)) {
        return None;
    }
    WRITING.with_borrow_mut(|w| w.push(key));
    let _writing = Writing;
    let (binding, declared) =
        tv.peek(|c| (c.binding.clone(), SmallVec::<[Type; 2]>::from(c.above.declared())));
    Some(f(binding.as_ref(), &declared))
}

/// Session images never contain live `TVar` cells (zonking eliminates them
/// before any image is encoded); the syntax codec writes the cell's contents
/// (`Option<Type>`, then `Vec<Type>`) and mints a fresh variable.
impl Pack for TVar {
    fn encoded_len(&self) -> usize {
        debug_assert!(!image::is_encoding(), "BUG: Type::TVar reached image encoding");
        if image::is_encoding() {
            return 0;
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
        debug_assert!(
            !image::is_encoding(),
            "BUG: Type::TVar reached image encoding: {self:?}",
        );
        if image::is_encoding() {
            return Err(PackError::InvalidFormat);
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
            return Err(PackError::InvalidFormat);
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
        for c in constraints {
            tv.add_cell_constraint(c);
        }
        Ok(tv)
    }
}
