//! Immutable scheme and settled-provenance types (`Type::Settled(Arc<Settled>)`).
//!
//! `Settled` is a provenance tombstone for a cell settled to `Type::Bottom` or
//! fixed solely from its upper bounds when an earlier input ended (or fixed
//! from upper bounds during a check so defaulted-label checks can still see
//! `demanded`).

use super::{TVar, Type, node_addr};
use crate::stack::ensure_sufficient;
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use poolshark::local::LPooled;
use triomphe::Arc;

netidx_core::atomic_id!(SettledId);

/// Immutable provenance tombstone for a settled `Bottom` or upper-bound-fixed
/// (`demanded`) cell.
#[derive(Debug, Clone)]
pub struct Settled {
    pub id: SettledId,
    pub name: ArcStr,
    pub typ: Type,
    pub above: Box<[Type]>,
    pub demanded: bool,
    pub at_input_end: bool,
}

impl Settled {
    pub fn bottom(name: ArcStr, above: impl IntoIterator<Item = Type>) -> Arc<Self> {
        Arc::new(Self {
            id: SettledId::new(),
            name,
            typ: Type::Bottom,
            above: above.into_iter().collect(),
            demanded: false,
            at_input_end: true,
        })
    }

    pub fn demanded(
        name: ArcStr,
        typ: Type,
        above: impl IntoIterator<Item = Type>,
        at_input_end: bool,
    ) -> Arc<Self> {
        Arc::new(Self {
            id: SettledId::new(),
            name,
            typ,
            above: above.into_iter().collect(),
            demanded: true,
            at_input_end,
        })
    }

    /// Same provenance tombstone marked settled at its input's end.
    pub fn with_input_end(&self) -> Arc<Self> {
        Arc::new(Self {
            id: self.id,
            name: self.name.clone(),
            typ: self.typ.clone(),
            above: self.above.clone(),
            demanded: self.demanded,
            at_input_end: true,
        })
    }

    #[inline]
    pub fn is_bottom(&self) -> bool {
        matches!(self.typ, Type::Bottom)
    }

    #[inline]
    pub fn is_settled_bottom(&self) -> bool {
        self.at_input_end && self.is_bottom()
    }

    #[inline]
    pub fn is_settled_undecided(&self) -> bool {
        self.at_input_end && (self.is_bottom() || self.demanded)
    }

    #[inline]
    pub fn addr(&self) -> usize {
        (self as *const Self).addr()
    }
}

impl Type {
    /// If `self` (following bound `TVar`s) resolves directly to a `Type::Settled`,
    /// return its handle.
    pub fn settled_ref(&self) -> Option<Arc<Settled>> {
        match self {
            Type::Settled(s) => Some(s.clone()),
            Type::TVar(tv) => {
                tv.binding().and_then(|b| ensure_sufficient(|| b.settled_ref()))
            }
            _ => None,
        }
    }

    /// Whether `self` (following bound `TVar`s) is a cell settled to `Bottom`
    /// when an earlier input ended.
    #[inline]
    pub fn is_settled_bottom(&self) -> bool {
        self.settled_ref().is_some_and(|s| s.is_settled_bottom())
    }

    /// Whether `self` (following bound `TVar`s) reaches a `Type::Settled` with
    /// `id`.
    pub fn reaches_settled(&self, id: SettledId) -> bool {
        if self.is_tvar_free() {
            return false;
        }
        fn go(t: &Type, id: SettledId, seen: &mut AHashSet<usize>) -> bool {
            if t.is_tvar_free() {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if s.id == id {
                        return true;
                    }
                    if !seen.insert(s.addr()) {
                        return false;
                    }
                    go(&s.typ, id, seen)
                }
                Type::TVar(tv) => {
                    if !seen.insert(tv.cell_addr()) {
                        return false;
                    }
                    if let Some(b) = tv.binding()
                        && go(&b, id, seen)
                    {
                        return true;
                    }
                    for c in tv.cell_above().iter() {
                        if go(c, id, seen) {
                            return true;
                        }
                    }
                    for l in tv.cell_lower().iter() {
                        if go(l, id, seen) {
                            return true;
                        }
                    }
                    false
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => false,
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => false,
                t => {
                    let mut found = false;
                    let _ = t.try_for_each_child(&mut |c| {
                        if go(c, id, seen) {
                            found = true;
                            std::ops::ControlFlow::Break(())
                        } else {
                            std::ops::ControlFlow::Continue(())
                        }
                    });
                    found
                }
            })
        }
        go(self, id, &mut LPooled::take())
    }

    /// Collect every unique `Arc<Settled>` reachable from `self` (through
    /// bindings, upper/lower bounds, and children).
    pub fn collect_settled(&self, out: &mut Vec<Arc<Settled>>) {
        if self.is_tvar_free() {
            return;
        }
        fn go(
            t: &Type,
            seen: &mut AHashSet<usize>,
            seen_ids: &mut AHashSet<SettledId>,
            out: &mut Vec<Arc<Settled>>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if seen_ids.insert(s.id) {
                        out.push(s.clone());
                    }
                    if seen.insert(s.addr()) {
                        go(&s.typ, seen, seen_ids, out);
                    }
                }
                Type::TVar(tv) => {
                    if !seen.insert(tv.cell_addr()) {
                        return;
                    }
                    if let Some((_, cons)) = tv.frozen_parts() {
                        for c in cons.iter() {
                            go(c, seen, seen_ids, out);
                        }
                        return;
                    }
                    let (b, above, lower) = tv.peek(|c| {
                        (
                            c.binding.clone(),
                            smallvec::SmallVec::<[Type; 1]>::from(c.above.all()),
                            c.lower.clone(),
                        )
                    });
                    if let Some(b) = &b {
                        go(b, seen, seen_ids, out);
                    }
                    for c in above.iter() {
                        go(c, seen, seen_ids, out);
                    }
                    for l in lower.iter() {
                        go(l, seen, seen_ids, out);
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                t => t.for_each_child(&mut |c| go(c, seen, seen_ids, out)),
            })
        }
        let mut seen_ids: LPooled<AHashSet<SettledId>> = LPooled::take();
        for s in out.iter() {
            seen_ids.insert(s.id);
        }
        go(self, &mut LPooled::take(), &mut seen_ids, out);
    }

    /// Replace every `Type::Settled(s)` whose `s.id` is in `opened` with
    /// `Type::TVar(opened[&s.id])`, following bound `TVar`s when needed.
    pub(crate) fn open_settled(
        &self,
        opened: &AHashMap<SettledId, TVar>,
    ) -> Option<Type> {
        if opened.is_empty() || self.is_tvar_free() {
            return None;
        }
        fn go(
            t: &Type,
            opened: &AHashMap<SettledId, TVar>,
            memo: &mut AHashMap<usize, Option<Type>>,
            visiting: &mut smallvec::SmallVec<[usize; 8]>,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if let Some(tv) = opened.get(&s.id) {
                        return Some(Type::TVar(tv.clone()));
                    }
                    go(&s.typ, opened, memo, visiting).map(|nt| {
                        Type::Settled(Arc::new(Settled {
                            id: s.id,
                            name: s.name.clone(),
                            typ: nt,
                            above: s.above.clone(),
                            demanded: s.demanded,
                            at_input_end: s.at_input_end,
                        }))
                    })
                }
                Type::TVar(tv) => {
                    let addr = tv.cell_addr();
                    if visiting.contains(&addr) {
                        return None;
                    }
                    if let Some(cached) = memo.get(&addr) {
                        return cached.clone();
                    }
                    let b = tv.binding()?;
                    visiting.push(addr);
                    let out = go(&b, opened, memo, visiting);
                    visiting.pop();
                    memo.insert(addr, out.clone());
                    out
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
                t => {
                    if let Some(addr) = node_addr(t)
                        && let Some(cached) = memo.get(&addr)
                    {
                        return cached.clone();
                    }
                    let out = t.cow_children(&mut |c| go(c, opened, memo, visiting));
                    if let Some(addr) = node_addr(t) {
                        memo.insert(addr, out.clone());
                    }
                    out
                }
            })
        }
        go(self, opened, &mut LPooled::take(), &mut smallvec::SmallVec::new())
    }
}
