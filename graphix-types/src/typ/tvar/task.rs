#[cfg(test)]
use super::CHAIN_STEPS;
use super::{
    Level, TVar,
    arena::{self, StashedArenas},
    decl::{DECLARED, Declared},
};
use crate::{
    gc::Trace,
    stack::ensure_sufficient,
    typ::{Type, node_addr, setops::union_identical},
};
use ahash::{AHashMap, AHashSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::mem;

thread_local! {
    pub(super) static LEVEL: std::cell::Cell<Level> = const { std::cell::Cell::new(Level::GENERIC) };
}

/// How many writes this thread has made to cells: a verdict this thread read
/// from cells stands while the count does.
#[inline]
pub(in crate::typ) fn cell_writes() -> u64 {
    arena::cell_writes()
}

/// A compile's context on its thread: the level its cells take and its
/// ephemeral abstract scope. A job on a shared pool runs under its spawner's
/// ([`Self::enter`]), never under the thread's: a worker blocked in a join
/// runs jobs stolen from any compile of its runtime, so entering sets aside
/// the worker's arenas and declared frames for the duration of the job.
#[derive(Debug, Clone)]
#[doc(hidden)]
pub struct TaskContext {
    level: Level,
    abstracts: Option<crate::env::EphemeralKeep>,
}

impl TaskContext {
    /// The context this thread runs.
    #[doc(hidden)]
    pub fn current() -> Self {
        Self { level: LEVEL.get(), abstracts: crate::env::current_abstracts_slot() }
    }

    /// Run as this context until the guard drops. The thread's arenas and
    /// declared frames belong to its waiting task and are set aside meanwhile.
    #[doc(hidden)]
    pub fn enter(self) -> InContext {
        InContext {
            level: LEVEL.replace(self.level),
            arenas: StashedArenas::take(),
            declared: DECLARED.take(),
            _abstracts: crate::env::InAbstracts::enter_opt(self.abstracts),
        }
    }
}

/// The context a thread ran before [`TaskContext::enter`], restored when
/// this drops.
#[must_use]
#[doc(hidden)]
pub struct InContext {
    level: Level,
    arenas: StashedArenas,
    declared: Declared,
    _abstracts: crate::env::InAbstracts,
}

impl Drop for InContext {
    fn drop(&mut self) {
        LEVEL.set(self.level);
        DECLARED.set(mem::take(&mut self.declared));
        let _ = &self.arenas;
    }
}

/// Whether `u` is a union that holds `t` as one of its members.
pub(super) fn union_member(u: &Type, t: &Type) -> bool {
    matches!(u, Type::Set(s) if s.iter().any(|m| union_identical(m, t)))
}

/// The level a cell created now takes.
#[doc(hidden)]
pub fn current_level() -> Level {
    LEVEL.get()
}

/// Cells created while this lives take `level`; dropping it restores
/// the enclosing level.
#[must_use]
#[doc(hidden)]
pub struct AtLevel(Level);

impl AtLevel {
    #[doc(hidden)]
    pub fn enter(level: Level) -> Self {
        Self(LEVEL.replace(level))
    }
}

impl Drop for AtLevel {
    fn drop(&mut self) {
        LEVEL.set(self.0)
    }
}

/// Where each forwarding cell's chain of links ends, by cell address: the
/// address of [`TVar::open_cell`]'s answer, kept for chains longer than
/// [`ChainEnds::SHORT`]. Valid while no binding the chains pass changes,
/// so one copy's walk at most.
#[derive(Default)]
pub(in crate::typ) struct ChainEnds(Option<LPooled<AHashMap<usize, Option<usize>>>>);

impl ChainEnds {
    pub(in crate::typ) const SHORT: usize = 8;

    /// The address of `tv.open_cell()`.
    pub(super) fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
        let mut at = tv.clone();
        let mut walked = 0;
        let end = loop {
            let addr = at.cell_addr();
            if let Some(end) = self.0.as_ref().and_then(|m| m.get(&addr)) {
                break *end;
            }
            walked += 1;
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let next = at.peek(|c| match &c.binding {
                None => Ok(None),
                Some(Type::TVar(next)) => Ok(Some(next.clone())),
                Some(_) => Err(()),
            });
            at = match next {
                Ok(None) => break Some(addr),
                Ok(Some(next)) => next,
                Err(()) => break None,
            };
        };
        if walked > Self::SHORT {
            let memo = self.0.get_or_insert_with(LPooled::take);
            let mut at = tv.clone();
            for _ in 0..walked {
                memo.insert(at.cell_addr(), end);
                let next = at.peek(|c| match &c.binding {
                    Some(Type::TVar(next)) => Some(next.clone()),
                    _ => None,
                });
                match next {
                    Some(next) => at = next,
                    None => break,
                }
            }
        }
        end
    }
}

/// Where each chain of forwarding links longer than [`ChainEnds::SHORT`]
/// ends, by the address of its first cell, for walks one owner makes while
/// this thread writes no cell: forgotten at the next.
#[derive(Default)]
pub struct StandingEnds {
    at: u64,
    ends: Option<LPooled<AHashMap<usize, Option<usize>>>>,
}

impl StandingEnds {
    /// The address of `tv.open_cell()`.
    pub(in crate::typ) fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
        let writes = cell_writes();
        if self.at != writes {
            if let Some(ends) = &mut self.ends {
                ends.clear()
            }
            self.at = writes;
        }
        let addr = tv.cell_addr();
        if !tv.is_bound() {
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            return Some(addr);
        }
        if let Some(&end) = self.ends.as_ref().and_then(|e| e.get(&addr)) {
            return end;
        }
        let mut walked = 1usize;
        #[cfg(test)]
        CHAIN_STEPS.with(|n| n.set(n.get() + 1));
        let first = tv.peek(|c| match &c.binding {
            None => Ok(Some(addr)),
            Some(Type::TVar(next)) => Err(next.clone()),
            Some(_) => Ok(None),
        });
        let mut cur = match first {
            Ok(end) => return end,
            Err(next) => next,
        };
        let end = loop {
            walked += 1;
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let cur_addr = cur.cell_addr();
            if !cur.is_bound() {
                break Some(cur_addr);
            }
            let step = cur.peek(|c| match &c.binding {
                None => Ok(Some(cur_addr)),
                Some(Type::TVar(next)) => Err(next.clone()),
                Some(_) => Ok(None),
            });
            match step {
                Ok(end) => break end,
                Err(next) => cur = next,
            }
        };
        if walked > ChainEnds::SHORT {
            self.ends.get_or_insert_with(LPooled::take).insert(addr, end);
        }
        end
    }
}

/// A copy's walk state beside its images: where forwarding chains end.
pub(in crate::typ) trait Forwards {
    fn ends(&mut self) -> &mut ChainEnds;

    /// The composites a copy's bindings have lowered ([`lower_in`]).
    fn lowered(&mut self) -> &mut Lowered;

    /// Enter (`true`) or leave the copy of a cell's binding, the one part
    /// of a copy whose composites many cells' bindings share.
    fn in_binding(&mut self, _entered: bool) {}
}

/// The composites of a type already lowered ([`lower_in`]), each with the
/// depth it was lowered to.
pub(in crate::typ) type Lowered = LPooled<AHashSet<(usize, u32)>>;

/// What a walk rebuilds once, by address: each shared composite and each
/// bound cell's binding (a cell's address is another allocation, so the
/// two share the map); and the chain ends of its forwarding cells.
#[derive(Default)]
pub(in crate::typ) struct CopyMemo {
    pub(super) built: LPooled<AHashMap<usize, Option<Type>>>,
    ends: ChainEnds,
    lowered: Option<Lowered>,
}

impl Forwards for CopyMemo {
    fn ends(&mut self) -> &mut ChainEnds {
        &mut self.ends
    }

    fn lowered(&mut self) -> &mut Lowered {
        self.lowered.get_or_insert_with(LPooled::take)
    }
}

/// `rebuild` of `t`, made once per shared composite (`memo.built`).
pub(super) fn once(
    t: &Type,
    memo: &mut CopyMemo,
    rebuild: impl FnOnce(&mut CopyMemo) -> Option<Type>,
) -> Option<Type> {
    let Some(n) = node_addr(t) else { return rebuild(memo) };
    if let Some(r) = memo.built.get(&n) {
        return r.clone();
    }
    let r = rebuild(memo);
    memo.built.insert(n, r.clone());
    r
}

/// Lower every cell `t` reaches to at most `level`: what a cell at
/// `level` is bound to, or constrained by, belongs where the cell does.
/// A scheme's generic cell stays generic (a scheme bound into a cell is
/// still a scheme), and a cell already at or above `level`'s depth
/// reaches nothing deeper.
pub(in crate::typ) fn lower(t: &Type, level: Level) {
    if t.is_tvar_free() || level.is_generic() {
        return;
    }
    lower_in(t, level, &mut LPooled::take())
}

/// [`lower`], skipping the composites `seen` holds lowered to `level`'s
/// depth already: a walk that made them, and cells under them since, stand
/// lowered.
pub(super) fn lower_in(t: &Type, level: Level, seen: &mut Lowered) {
    fn go(t: &Type, level: Level, seen: &mut Lowered) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) if tv.level() != Level::Generic => tv.claim(level),
            Type::TVar(_) => (),
            t if node_addr(t).is_some_and(|n| !seen.insert((n, level.depth()))) => (),
            t => t.for_each_child(&mut |c| go(c, level, seen)),
        })
    }
    if !t.is_tvar_free() && !level.is_generic() {
        go(t, level, seen)
    }
}

/// How a copy of a type treats its cells: `Copy` makes a fresh cell per
/// cell at the source's level; `Generic` copies the generic cells alone, a
/// stored scheme's, and shares every live one.
#[derive(Clone, Copy)]
pub(crate) enum Fresh {
    Copy,
    Generic,
}

/// What a cell's binding must fit: first what the program declared of
/// it (a signature's bound and predicates, what a body needs of a variable
/// its definition writes without declaring), then the upper bounds the
/// check learned it flows to.
#[derive(Debug, Clone, Default, Trace)]
pub(crate) struct Above {
    all: SmallVec<[Type; 1]>,
    declared: u16,
}

impl Above {
    /// What the program wrote of the cell.
    pub(crate) fn declared(&self) -> &[Type] {
        &self.all[..self.declared as usize]
    }

    /// What the check learned the cell flows to.
    pub(crate) fn upper(&self) -> &[Type] {
        &self.all[self.declared as usize..]
    }

    /// Everything the cell's binding must fit, declared first.
    pub(crate) fn all(&self) -> &[Type] {
        &self.all
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.all.is_empty()
    }

    pub(crate) fn push_declared(&mut self, c: Type) {
        self.all.insert(self.declared as usize, c);
        self.declared += 1
    }

    pub(crate) fn push_upper(&mut self, c: Type) {
        self.all.push(c)
    }

    /// Take back the latest upper bound, an attempt's.
    pub(crate) fn pop_upper(&mut self) {
        if self.all.len() > self.declared as usize {
            self.all.pop();
        }
    }

    /// `declared`, then `upper`, in place of what the cell had.
    pub(crate) fn set(
        &mut self,
        declared: impl IntoIterator<Item = Type>,
        upper: impl IntoIterator<Item = Type>,
    ) {
        self.all.clear();
        self.all.extend(declared);
        self.declared = self.all.len() as u16;
        self.all.extend(upper)
    }

    /// Replace all bounds in place, keeping the `declared` split point.
    pub(crate) fn replace_all(&mut self, next: SmallVec<[Type; 2]>) {
        debug_assert_eq!(next.len(), self.all.len());
        self.all.clear();
        self.all.extend(next);
    }
}
