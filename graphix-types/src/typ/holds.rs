//! The relation over decided types: whether every value of one type is a
//! value of another. It decides nothing: the check by bounds decides
//! types, and this answers what the solver asks of types it has decided
//! and what the build asks of the types the check gave it.
//!
//! An undecided cell is one of three things here. A cell the check by
//! bounds left open (a scheme's variable) holds and is held by anything,
//! but where the walk asks for one type (an abstract type's parameters, a
//! writable reference's referent): there it is itself alone. A declared
//! variable a definition's check holds rigid is itself alone: it holds
//! itself and ⊥, and is held by `Any`, a union holding it, or what holds
//! one of its bounds. Any other cell stands for a type yet to be told: it
//! holds a decided type its bounds admit, and any type holds it. Two cells
//! hold each other but where both are themselves alone: then only through
//! their bounds.

use super::{
    AbstractId, Bound, CoreTrait, DefSlice, DefaultType, FnType, Mutability, TVar, Type,
    TypeDefId, node_addr,
    tvar::{RigidCheck, RigidGate},
};
use crate::{AddrSet, Gc, GcSlice, env::Env, stack::ensure_sufficient};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, ops::ControlFlow};

/// [`holds`] of two function types.
pub fn holds_fn(env: &Env, a: &FnType, b: &FnType) -> Result<bool> {
    Holds::new(env).function(a, b)
}

/// [`holds`] over a fixed signature's variables: one meets a predicate
/// only where its own bounds imply it.
pub fn holds_sealed(env: &Env, a: &Type, b: &Type) -> Result<bool> {
    let mut h = Holds::new(env);
    h.sealed = true;
    h.go(a, b)
}

/// `t`'s structural identity, its cells by their own: two types with one
/// identity are one type.
pub(crate) fn identity(env: &Env, t: &Type) -> u128 {
    Holds::new(env).ident(t)
}

/// Whether every value of `b` is a value of `a`.
pub fn holds(env: &Env, a: &Type, b: &Type) -> Result<bool> {
    Holds::new(env).go(a, b)
}

/// What a failed alternative takes back ([`Holds::attempt`]).
enum Undo {
    Memo((usize, usize, bool, usize)),
    Name((Side, Side, bool, usize)),
    CellPair((usize, usize, bool, usize)),
    Inst(usize),
}

/// One side of a pair of names: a type's identity ([`Holds::ident`]).
type Side = u128;

/// No assumption relied on.
const NONE: usize = usize::MAX;

/// A pair of names that does not hold, which no assumption changes.
const REFUSED: usize = usize::MAX - 1;

struct Holds<'e> {
    env: &'e Env,
    /// Completed pairs of names taken to hold, keyed with `inst_ver`.
    names: LPooled<AHashMap<(Side, Side, bool, usize), usize>>,
    /// Active coinductive name-pair assumptions in progress (unkeyed by `inst_ver`
    /// so speculative `try_with` rollback cannot hide enclosing active cycles).
    active_names: LPooled<AHashMap<(Side, Side, bool), usize>>,
    /// Completed open/made cell pairs, keyed with `inst_ver`.
    cell_pairs: LPooled<AHashMap<(usize, usize, bool, usize), usize>>,
    /// Active coinductive cell-pair assumptions in progress.
    active_cell_pairs: LPooled<AHashMap<(usize, usize, bool), usize>>,
    /// Active `(open_cell, rhs_ident, invariant, depth)` walks.
    open_through: SmallVec<[(usize, Side, bool, usize); 8]>,
    /// Active rigid cells being expanded in [`Self::by_bounds`].
    through: SmallVec<[usize; 8]>,
    /// Open quantifiers of the holding side of [`Self::function`], with the
    /// function nesting depth that introduced each skolem.
    skolems: SmallVec<[(usize, u32); 4]>,
    /// Current nesting depth of [`Self::function`] scopes.
    fn_depth: u32,
    /// Each node's identity per substitution version, once.
    idents: LPooled<AHashMap<(usize, usize), Side>>,
    /// Answers by pair of nodes and substitution version, the nodes kept so
    /// no other takes their address, a pair that held with the outermost
    /// assumption it relied on. A refusal stands whatever was assumed.
    memo: LPooled<AHashMap<(usize, usize, bool, usize), (bool, usize)>>,
    /// The types this walk made (a union's combinations), kept so no other
    /// takes their nodes' addresses.
    keep: LPooled<Vec<Type>>,
    /// The answers, names and local quantifier bindings that rely on an
    /// assumption, in order: an alternative that fails takes back what it
    /// took.
    trail: LPooled<Vec<Undo>>,
    /// Local instantiation of own quantifiers on the held side of
    /// [`Self::function`]: `(introducing_depth, None)` while unchosen,
    /// `(introducing_depth, Some(t))` once met.
    inst: LPooled<AHashMap<usize, (u32, Option<Type>)>>,
    /// Version of [`Self::inst`]: `0` when empty, strictly fresh on every
    /// non-empty change so memos and identities never cross substitutions.
    inst_ver: usize,
    /// Monotonic counter feeding [`Self::inst_ver`].
    inst_epoch: usize,
    /// The depth of the walk.
    depth: usize,
    /// The outermost assumption the walk so far relied on ([`NONE`]).
    relied: usize,
    /// The walk asks for one type, not a holder ([`Self::equal`]).
    invariant: bool,
    /// A declared variable meets a predicate only where its own bounds
    /// imply it: the fixed signature others read ([`holds_sealed`]).
    sealed: bool,
    /// Each name's expansion, once: one node for every meeting of it.
    expansions: LPooled<AHashMap<Side, Option<Type>>>,
    /// Expansions performed per `(def_a, def_b)` key pair; each pair is capped
    /// at `WALK_PAIRS`.
    steps: LPooled<AHashMap<(Option<super::TypeDefId>, Option<super::TypeDefId>), usize>>,
}

/// `t` with the bindings of its top cells followed.
fn decided(t: &Type) -> Cow<'_, Type> {
    let Type::TVar(tv) = t else { return Cow::Borrowed(t) };
    let Some(mut b) = tv.binding() else { return Cow::Borrowed(t) };
    loop {
        match &b {
            Type::TVar(tv) => match tv.binding() {
                Some(next) => b = next,
                None => return Cow::Owned(b),
            },
            _ => return Cow::Owned(b),
        }
    }
}

fn container_parts(t: &Type) -> Option<SmallVec<[Type; 8]>> {
    match t {
        Type::Tuple(ts) | Type::Variant(_, ts, _) => Some(ts.iter().cloned().collect()),
        Type::Error(t) => Some(smallvec::smallvec![(**t).clone()]),
        Type::Struct(fs) => Some(fs.iter().map(|(_, t, _)| t.clone()).collect()),
        _ => None,
    }
}

fn rebuild_container(template: &Type, mut fields: SmallVec<[Type; 8]>) -> Type {
    match template {
        Type::Tuple(_) => Type::Tuple(GcSlice::from_iter(fields)),
        Type::Variant(tag, _, at) => {
            Type::Variant(tag.clone(), GcSlice::from_iter(fields), *at)
        }
        Type::Error(_) => Type::Error(Gc::new(fields.swap_remove(0))),
        Type::Struct(fs) => Type::Struct(GcSlice::from_iter(
            fs.iter().zip(fields).map(|((n, _, at), t)| (n.clone(), t, *at)),
        )),
        _ => unreachable!(),
    }
}

fn same_head_parts(template: &Type, candidate: &Type) -> Option<SmallVec<[Type; 8]>> {
    match (template, candidate) {
        (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
            Some(ys.iter().cloned().collect())
        }
        (Type::Variant(t0, xs, _), Type::Variant(t1, ys, _))
            if t0 == t1 && xs.len() == ys.len() =>
        {
            Some(ys.iter().cloned().collect())
        }
        (Type::Error(_), Type::Error(y)) => Some(smallvec::smallvec![(**y).clone()]),
        (Type::Struct(xs), Type::Struct(ys))
            if xs.len() == ys.len()
                && xs.iter().zip(ys.iter()).all(|(f, g)| f.0 == g.0) =>
        {
            Some(ys.iter().map(|(_, t, _)| t.clone()).collect())
        }
        _ => None,
    }
}

enum Cell {
    /// Left open by the check by bounds.
    Made,
    /// A declared variable held rigid: one type.
    Rigid,
    /// Yet to be told.
    Open,
}

impl<'e> Holds<'e> {
    fn new(env: &'e Env) -> Self {
        Holds {
            env,
            names: LPooled::take(),
            active_names: LPooled::take(),
            cell_pairs: LPooled::take(),
            active_cell_pairs: LPooled::take(),
            open_through: SmallVec::new(),
            through: SmallVec::new(),
            skolems: SmallVec::new(),
            fn_depth: 0,
            memo: LPooled::take(),
            trail: LPooled::take(),
            inst: LPooled::take(),
            inst_ver: 0,
            inst_epoch: 0,
            depth: 0,
            relied: NONE,
            invariant: false,
            sealed: false,
            expansions: LPooled::take(),
            idents: LPooled::take(),
            keep: LPooled::take(),
            steps: LPooled::take(),
        }
    }

    fn pin(&mut self, t: Type) -> Type {
        self.keep.push(t.clone());
        t
    }

    fn bump_inst(&mut self) {
        if self.inst.is_empty() && self.skolems.is_empty() {
            self.inst_ver = 0;
        } else {
            self.inst_epoch += 1;
            self.inst_ver = self.inst_epoch;
        }
    }

    /// `t` with top cell bindings and local quantifier substitutions followed.
    fn decided_inst<'a>(&self, t: &'a Type) -> Cow<'a, Type> {
        let mut cur = decided(t);
        if self.inst.is_empty() {
            return cur;
        }
        loop {
            let Type::TVar(tv) = &*cur else { return cur };
            let Some((_, Some(next))) = self.inst.get(&tv.cell_addr()) else {
                return cur;
            };
            cur = Cow::Owned(decided(next).into_owned());
        }
    }

    fn is_unbound_quant(&self, tv: &TVar) -> bool {
        matches!(self.inst.get(&tv.cell_addr()), Some((_, None)))
    }

    fn occurs_or_escapes(&self, addr: usize, quant_depth: u32, t: &Type) -> bool {
        fn go(
            h: &Holds<'_>,
            addr: usize,
            quant_depth: u32,
            t: &Type,
            seen: &mut AddrSet,
        ) -> ControlFlow<()> {
            ensure_sufficient(|| {
                let t = h.decided_inst(t);
                let t = &*t;
                match t {
                    Type::TVar(tv) => {
                        let a = tv.cell_addr();
                        if a == addr
                            || h.skolems
                                .iter()
                                .any(|&(sa, sd)| sa == a && sd > quant_depth)
                            || matches!(
                                h.inst.get(&a),
                                Some(&(qd, None)) if qd > quant_depth
                            )
                        {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    }
                    t if node_addr(t).is_some_and(|n| !seen.insert(n)) => {
                        ControlFlow::Continue(())
                    }
                    t => t.try_for_each_child(&mut |c| go(h, addr, quant_depth, c, seen)),
                }
            })
        }
        go(self, addr, quant_depth, t, &mut LPooled::take()).is_break()
    }

    fn bind_quantifier(&mut self, addr: usize, target: &Type) -> bool {
        let Some(&(quant_depth, None)) = self.inst.get(&addr) else {
            return false;
        };
        if self.occurs_or_escapes(addr, quant_depth, target) {
            return false;
        }
        self.inst.insert(addr, (quant_depth, Some(target.clone())));
        self.trail.push(Undo::Inst(addr));
        self.bump_inst();
        true
    }

    /// `t` with every locally substituted quantifier replaced by its image.
    fn subst(&self, t: &Type) -> Type {
        fn go(h: &Holds<'_>, t: &Type) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    let d = h.decided_inst(t);
                    match &*d {
                        Type::TVar(u) if u.same_cell(tv) => None,
                        other => Some(go(h, other).unwrap_or_else(|| other.clone())),
                    }
                }
                t => t.cow_children(&mut |c| go(h, c)),
            })
        }
        if self.inst.is_empty() {
            t.clone()
        } else {
            go(self, t).unwrap_or_else(|| t.clone())
        }
    }

    fn go(&mut self, a: &Type, b: &Type) -> Result<bool> {
        ensure_sufficient(|| {
            let (a, b) = (self.decided_inst(a), self.decided_inst(b));
            let (a, b) = (&*a, &*b);
            let entry_ver = self.inst_ver;
            let key = node_addr(a)
                .zip(node_addr(b))
                .map(|(x, y)| (x, y, self.invariant, entry_ver));
            if let Some(k) = key {
                // one node holds itself, but for a name whose arguments
                // its parameters' bounds refuse, which is no type
                if k.0 == k.1 && !matches!(a, Type::Ref(_)) {
                    return Ok(true);
                }
                // one type, written twice, holds itself
                if !matches!(a, Type::Ref(_)) && self.ident(a) == self.ident(b) {
                    return Ok(true);
                }
                if let Some((r, relied)) = self.memo.get(&k) {
                    self.relied = self.relied.min(*relied);
                    return Ok(*r);
                }
            }
            self.depth += 1;
            let depth = self.depth;
            let outer = std::mem::replace(&mut self.relied, NONE);
            let r = self.step(a, b);
            // what this walk assumed is discharged by its answer
            let relied = match self.relied {
                d if d >= depth => NONE,
                d => d,
            };
            self.relied = outer.min(relied);
            self.depth -= 1;
            if let Some(k) = key
                && self.inst_ver == entry_ver
            {
                match &r {
                    Ok(false) => {
                        self.memo.insert(k, (false, NONE));
                    }
                    Ok(true) => {
                        self.memo.insert(k, (true, relied));
                        if relied != NONE {
                            self.trail.push(Undo::Memo(k));
                        }
                    }
                    Err(_) => (),
                }
            }
            r
        })
    }

    /// One alternative of several: where it does not hold, what it took
    /// as holding is taken back.
    fn attempt(&mut self, a: &Type, b: &Type) -> Result<bool> {
        self.try_with(|h| h.go(a, b))
    }

    /// Run `f` speculatively, rolling back trail entries and quantifier
    /// bindings if it returns `Ok(false)`.
    fn try_with(&mut self, f: impl FnOnce(&mut Self) -> Result<bool>) -> Result<bool> {
        let mark = self.trail.len();
        let saved_relied = self.relied;
        let r = f(self)?;
        if !r {
            self.relied = saved_relied;
            let mut undone_inst = false;
            for undo in self.trail.drain(mark..).rev() {
                match undo {
                    Undo::Memo(k) => {
                        if self.memo.get(&k).is_some_and(|(r, _)| *r) {
                            self.memo.remove(&k);
                        }
                    }
                    Undo::Name(n) => {
                        self.names.remove(&n);
                    }
                    Undo::CellPair(k) => {
                        self.cell_pairs.remove(&k);
                    }
                    Undo::Inst(addr) => {
                        if let Some((_, slot)) = self.inst.get_mut(&addr) {
                            *slot = None;
                            undone_inst = true;
                        }
                    }
                }
            }
            if undone_inst {
                self.bump_inst();
            }
        }
        Ok(r)
    }

    fn all(&mut self, a: &Type, bs: &[Type]) -> Result<bool> {
        for b in bs {
            if !self.go(a, b)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    fn each(&mut self, a: &[Type], b: &[Type]) -> Result<bool> {
        if a.len() != b.len() {
            return Ok(false);
        }
        for (a, b) in a.iter().zip(b.iter()) {
            if !self.go(a, b)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Whether `a` and `b` are one type: a scheme's variable is itself
    /// alone here.
    fn equal(&mut self, a: &Type, b: &Type) -> Result<bool> {
        let outer = std::mem::replace(&mut self.invariant, true);
        let r = (|| Ok(self.go(a, b)? && self.go(b, a)?))();
        self.invariant = outer;
        r
    }

    fn cell(&self, tv: &TVar) -> Cell {
        if tv.is_rigid() {
            Cell::Rigid
        } else if super::bounds::made(&Type::TVar(tv.clone())) {
            match self.invariant {
                true => Cell::Rigid,
                false => Cell::Made,
            }
        } else {
            Cell::Open
        }
    }

    fn step(&mut self, a: &Type, b: &Type) -> Result<bool> {
        use Type as T;
        // a trait in type position is a predicate
        if let T::Ref(tr) = a
            && let Some(tid) = self.env.trait_of_ref(tr)
        {
            let b = if self.inst.is_empty() {
                Cow::Borrowed(b)
            } else {
                Cow::Owned(self.subst(b))
            };
            return Type::implements(tid, self.env, &b);
        }
        if let T::Ref(tr) = b
            && let Some(tid) = self.env.trait_of_ref(tr)
        {
            return Ok(match a {
                T::Any => true,
                T::Ref(tr0) => self
                    .env
                    .trait_of_ref(tr0)
                    .is_some_and(|o| self.env.trait_extends(o, tid)),
                _ => false,
            });
        }
        match (a, b) {
            (T::TVar(x), T::TVar(y)) if x.same_cell(y) => Ok(true),
            (_, T::Bottom) => Ok(true),
            (T::Bound(p), t) => self.predicate(*p, t),
            (_, T::Bound(_)) => Ok(false),
            (T::Hole, T::Hole) => Ok(true),
            (T::Hole, _) | (_, T::Hole) => Ok(false),
            (T::TVar(x), T::TVar(y))
                if self.is_unbound_quant(x) && self.is_unbound_quant(y) =>
            {
                let (xa, ya) = (x.cell_addr(), y.cell_addr());
                let dx = self.inst[&xa].0;
                let dy = self.inst[&ya].0;
                if dx >= dy {
                    Ok(self.bind_quantifier(xa, b))
                } else {
                    Ok(self.bind_quantifier(ya, a))
                }
            }
            (T::TVar(x), _) if self.is_unbound_quant(x) => {
                Ok(self.bind_quantifier(x.cell_addr(), b))
            }
            (T::Any, T::TVar(y)) if self.is_unbound_quant(y) => Ok(true),
            (_, T::TVar(y)) if self.is_unbound_quant(y) => {
                Ok(self.bind_quantifier(y.cell_addr(), a))
            }
            // two cells hold each other unless both are themselves alone,
            // when only their bounds tell
            (T::TVar(x), T::TVar(y)) => match (self.cell(x), self.cell(y)) {
                (Cell::Rigid, Cell::Rigid) => self.by_bounds(a, y),
                // this one's bounds must admit the other's: what it holds
                // at least (its lower bounds), and what it may be at most
                // where it says (one of its own bounds)
                _ => {
                    let active_key = (x.cell_addr(), y.cell_addr(), self.invariant);
                    if let Some(&d) = self.active_cell_pairs.get(&active_key) {
                        self.relied = self.relied.min(d);
                        return Ok(true);
                    }
                    let entry_ver = self.inst_ver;
                    let key = (active_key.0, active_key.1, active_key.2, entry_ver);
                    match self.cell_pairs.get(&key) {
                        Some(&REFUSED) => return Ok(false),
                        Some(&d) => {
                            self.relied = self.relied.min(d);
                            return Ok(true);
                        }
                        None => (),
                    }
                    let depth = self.depth;
                    self.active_cell_pairs.insert(active_key, depth);
                    let before = std::mem::replace(&mut self.relied, NONE);
                    let res = (|| -> Result<bool> {
                        let (lower, upper) = (y.cell_lower(), y.cell_above());
                        for c in x.cell_above().iter() {
                            for l in lower.iter() {
                                if !self.go(c, l)? {
                                    return Ok(false);
                                }
                            }
                            if !upper.is_empty() {
                                let mut held = false;
                                for u in upper.iter() {
                                    if self.attempt(c, u)? {
                                        held = true;
                                        break;
                                    }
                                }
                                if !held {
                                    return Ok(false);
                                }
                            }
                        }
                        Ok(true)
                    })();
                    self.active_cell_pairs.remove(&active_key);
                    let relied = match self.relied {
                        d if d >= depth => NONE,
                        d => d,
                    };
                    self.relied = before.min(relied);
                    if self.inst_ver == entry_ver {
                        match &res {
                            Ok(true) => {
                                self.cell_pairs.insert(key, relied);
                                if relied != NONE {
                                    self.trail.push(Undo::CellPair(key));
                                }
                            }
                            Ok(false) => {
                                self.cell_pairs.insert(key, REFUSED);
                            }
                            Err(_) => (),
                        }
                    }
                    res
                }
            },
            (T::TVar(x), b) => match self.cell(x) {
                Cell::Made => Ok(true),
                Cell::Rigid => match b {
                    T::Set(ms) => self.all(a, ms),
                    T::Ref(_) => self.expanded(a, b),
                    _ => Ok(false),
                },
                Cell::Open => {
                    let b_id = self.ident(b);
                    let key = (x.cell_addr(), b_id, self.invariant);
                    if let Some(&(_, _, _, d)) = self
                        .open_through
                        .iter()
                        .find(|&&(a, bi, inv, _)| (a, bi, inv) == key)
                    {
                        self.relied = self.relied.min(d);
                        return Ok(true);
                    }
                    self.open_through.push((key.0, key.1, key.2, self.depth));
                    let res = (|| -> Result<bool> {
                        for c in x.cell_above().iter() {
                            if !self.go(c, b)? {
                                return Ok(false);
                            }
                        }
                        Ok(true)
                    })();
                    self.open_through.pop();
                    res
                }
            },
            (a, T::TVar(y)) => match self.cell(y) {
                Cell::Made | Cell::Open => Ok(true),
                Cell::Rigid => match a {
                    T::Any => Ok(true),
                    T::Ref(_) => self.expanded(a, b),
                    T::Set(ms) => {
                        for m in ms.iter() {
                            if self.attempt(m, b)? {
                                return Ok(true);
                            }
                        }
                        self.by_bounds(a, y)
                    }
                    _ => self.by_bounds(a, y),
                },
            },
            (T::Ref(_), _) | (_, T::Ref(_)) => self.expanded(a, b),
            (T::App(..), _) | (_, T::App(..)) => {
                // XCR gemini for gemini: [bug/critical] `Holds::step` allocates a
                // temporary `Type` via `Type::app_filled`, passes it into `Holds::go`
                // (caching its raw `node_addr` in `Holds::idents` and `Holds::memo`),
                // and drops it without retaining it in `Holds::keep`; `Holds::expand`
                // when `!self.inst.is_empty()` and `Holds::matching_heads` have the
                // same address-reuse bug. When the allocator reuses the freed address
                // for the next sibling allocation in the same walk, a stale
                // `Holds::idents`/`Holds::memo` hit falsely accepts mismatched types
                // (such as `(Array<i64>, Array<i64>)` holding `(Array<i64>,
                // Array<string>)`), causing JIT type confusion and raw heap-pointer
                // disclosure (`"boom" + 1` prints a heap address). Retain every freshly
                // allocated `Type` from `Type::app_filled`, uncached `Holds::expand`,
                // and `Holds::matching_heads` in `Holds::keep` before passing it to
                // `Holds::go`, `Holds::ident`, or `Holds::attempt`. probe:
                // design/review-2026-12-12/repro/t-holds-app-filled-addr-reuse.sh
                // (t-holds-01)
                // 2026-12-13 gemini: Pinned temporary
                // app_filled/expand/matching_heads/alternatives_at types into
                // Holds::keep; pinned in
                // lang::cr_types::repl_app_filled_temp_not_aliased_and_seq_fn_first_call_succeeds
                if let T::App(c, x) = a
                    && let Some(filled) = Type::app_filled(c, x)
                {
                    let filled = self.pin(filled);
                    return self.go(&filled, b);
                }
                if let T::App(c, x) = b
                    && let Some(filled) = Type::app_filled(c, x)
                {
                    let filled = self.pin(filled);
                    return self.go(a, &filled);
                }
                match (a, b) {
                    (T::App(c0, x0), T::App(c1, x1)) => {
                        Ok(self.equal(c0, c1)? && self.equal(x0, x1)?)
                    }
                    _ => Ok(false),
                }
            }
            (T::Bottom, T::Set(ms)) => self.all(a, ms),
            (T::Bottom, _) => Ok(false),
            (T::Any, _) => Ok(true),
            (T::Set(ms), T::Any) => self.member_holds(ms, b),
            (_, T::Any) => Ok(false),
            (_, T::Set(ms)) => self.all(a, ms),
            (T::Set(ms), b) => self.member_holds(ms, b),
            (T::Primitive(p0), T::Primitive(p1)) => Ok(p0.contains(*p1)),
            (T::Primitive(p), T::Array(_)) => Ok(p.contains(Typ::Array)),
            (T::Primitive(p), T::Map(_)) => Ok(p.contains(Typ::Map)),
            (T::Primitive(p), T::Error(_)) => Ok(p.contains(Typ::Error)),
            (T::Array(e), T::Primitive(p)) if *p == Typ::Array => self.go(e, &T::Any),
            (T::Map(m), T::Primitive(p)) if *p == Typ::Map => {
                Ok(self.go(&m.key, &T::Any)? && self.go(&m.value, &T::Any)?)
            }
            (T::Error(e), T::Primitive(p)) if *p == Typ::Error => self.go(e, &T::Any),
            (T::Array(x), T::Array(y))
            | (T::List(x), T::List(y))
            | (T::Error(x), T::Error(y)) => self.go(x, y),
            (T::Map(m0), T::Map(m1)) => {
                Ok(self.go(&m0.key, &m1.key)? && self.go(&m0.value, &m1.value)?)
            }
            (T::Tuple(x), T::Tuple(y)) => self.each(x, y),
            (T::Struct(x), T::Struct(y)) => {
                if x.len() != y.len() || x.iter().zip(y.iter()).any(|(f, g)| f.0 != g.0) {
                    return Ok(false);
                }
                for ((_, x, _), (_, y, _)) in x.iter().zip(y.iter()) {
                    if !self.go(x, y)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            (T::Variant(t0, x, _), T::Variant(t1, y, _)) => {
                Ok(t0 == t1 && self.each(x, y)?)
            }
            (T::ByRef(Mutability::Shared, x), T::ByRef(_, y)) => self.go(x, y),
            (T::ByRef(Mutability::Mut, x), T::ByRef(Mutability::Mut, y)) => {
                self.equal(x, y)
            }
            (T::Abstract { id: i0, params: p0 }, T::Abstract { id: i1, params: p1 }) => {
                if i0 != i1 || p0.len() != p1.len() {
                    return Ok(false);
                }
                for (x, y) in p0.iter().zip(p1.iter()) {
                    if !self.equal(x, y)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            (T::Fn(f0), T::Fn(f1)) => self.function(f0, f1),
            _ => Ok(false),
        }
    }

    /// A union holds a type that one of its members holds; a primitive
    /// type of several primitives, each by a member.
    fn member_holds(&mut self, ms: &[Type], b: &Type) -> Result<bool> {
        for m in ms.iter() {
            if self.attempt(m, b)? {
                return Ok(true);
            }
        }
        if let Type::Primitive(p) = b
            && p.len() > 1
        {
            for bit in p.iter() {
                let one = Type::Primitive(bit.into());
                if !self.member_holds(ms, &one)? {
                    return Ok(false);
                }
            }
            return Ok(true);
        }
        self.distributed(ms, b)
    }

    /// A union holds a tuple, struct, error or variant whose parts are
    /// distributed across its members: `[(`A, `C), (`B, `C)]` holds
    /// `([`A, `B], `C)`, and `` [`Node(`Val(Any)), `Node(`Node(Any))] ``
    /// holds `` `Node(B) `` by projecting matching-head members onto the
    /// differing coordinate. Remaining multi-coordinate splits decompose one
    /// coordinate at a time (descending into nested containers and, last,
    /// declared variable bounds) within a fixed leaf budget.
    fn distributed(&mut self, ms: &[Type], b: &Type) -> Result<bool> {
        const MOST: usize = 256;
        self.try_with(|h| {
            let mut budget = MOST - 1;
            h.distributed_step(ms, b, &mut budget)
        })
    }

    fn distributed_step(
        &mut self,
        ms: &[Type],
        b: &Type,
        budget: &mut usize,
    ) -> Result<bool> {
        let Some(fields) = container_parts(b) else { return Ok(false) };
        let k = fields.len();
        if k == 0 {
            return Ok(false);
        }
        let (heads, has_other) = self.matching_heads(ms, b)?;
        if heads.len() <= 1 && !has_other {
            return Ok(false);
        }
        if k == 1 {
            let mut projected: SmallVec<[(Side, Type); 8]> = SmallVec::new();
            for m in heads.iter() {
                let id = self.ident(&m[0]);
                if !projected.iter().any(|(x, _)| *x == id) {
                    projected.push((id, m[0].clone()));
                }
            }
            if projected.len() >= 2 {
                projected.sort_unstable_by_key(|(id, _)| *id);
                let proj =
                    Type::Set(GcSlice::from_iter(projected.into_iter().map(|(_, t)| t)));
                self.keep.push(proj.clone());
                if self.attempt(&proj, &fields[0])? {
                    return Ok(true);
                }
            }
            if !has_other {
                return Ok(false);
            }
        } else if !heads.is_empty() {
            let mut holds_part: SmallVec<[SmallVec<[bool; 8]>; 8]> = SmallVec::new();
            if self.inst.is_empty() {
                for m in heads.iter() {
                    let mut row: SmallVec<[bool; 8]> = SmallVec::with_capacity(k);
                    for p in 0..k {
                        row.push(self.attempt(&m[p], &fields[p])?);
                    }
                    holds_part.push(row);
                }
            }
            for i in 0..k {
                let ok = self.try_with(|h| {
                    let mut projected: SmallVec<[(Side, Type); 8]> = SmallVec::new();
                    for (mi, m) in heads.iter().enumerate() {
                        let others_hold = if !holds_part.is_empty() {
                            (0..k).all(|p| p == i || holds_part[mi][p])
                        } else {
                            let mut all = true;
                            for p in 0..k {
                                if p != i && !h.attempt(&m[p], &fields[p])? {
                                    all = false;
                                    break;
                                }
                            }
                            all
                        };
                        if others_hold {
                            let id = h.ident(&m[i]);
                            if !projected.iter().any(|(x, _)| *x == id) {
                                projected.push((id, m[i].clone()));
                            }
                        }
                    }
                    if projected.len() < 2 {
                        return Ok(false);
                    }
                    projected.sort_unstable_by_key(|(id, _)| *id);
                    let proj = Type::Set(GcSlice::from_iter(
                        projected.into_iter().map(|(_, t)| t),
                    ));
                    h.keep.push(proj.clone());
                    h.go(&proj, &fields[i])
                })?;
                if ok {
                    return Ok(true);
                }
            }
            let skip = |i: usize| -> bool {
                !has_other
                    && !holds_part.is_empty()
                    && holds_part.iter().all(|row| row[i])
            };
            let Some((coord, alts)) = self.pick_split(&fields, &skip)? else {
                return Ok(false);
            };
            return self.split_coord(ms, b, &fields, coord, alts, budget);
        }
        let Some((coord, alts)) = self.pick_split(&fields, &|_| false)? else {
            return Ok(false);
        };
        self.split_coord(ms, b, &fields, coord, alts, budget)
    }

    fn matching_heads(
        &mut self,
        ms: &[Type],
        b: &Type,
    ) -> Result<(SmallVec<[SmallVec<[Type; 8]>; 8]>, bool)> {
        let mut heads: SmallVec<[SmallVec<[Type; 8]>; 8]> = SmallVec::new();
        let mut has_other = false;
        let mut seen_refs: SmallVec<[Side; 4]> = SmallVec::new();
        let mut stack: SmallVec<[Type; 8]> = ms.iter().rev().cloned().collect();
        while let Some(m) = stack.pop() {
            let m = self.decided_inst(&m).into_owned();
            match &m {
                Type::Set(inner) => stack.extend(inner.iter().rev().cloned()),
                Type::App(c, x) => {
                    if let Some(filled) = Type::app_filled(c, x) {
                        let filled = self.pin(filled);
                        stack.push(filled);
                    } else if let Some(parts) = same_head_parts(b, &m) {
                        heads.push(parts);
                    }
                }
                Type::Ref(r) if self.env.trait_of_ref(r).is_none() => {
                    let id = self.ident(&m);
                    if !seen_refs.contains(&id) {
                        seen_refs.push(id);
                        if let Some(exp) = self.expand(&m)? {
                            stack.push(exp);
                        }
                    }
                }
                Type::Bound(_) | Type::Ref(_) => has_other = true,
                Type::TVar(tv) if matches!(self.cell(tv), Cell::Open) => {
                    has_other = true;
                }
                other => {
                    if let Some(parts) = same_head_parts(b, other) {
                        heads.push(parts);
                    }
                }
            }
        }
        Ok((heads, has_other))
    }

    fn pick_split(
        &mut self,
        fields: &[Type],
        skip: &dyn Fn(usize) -> bool,
    ) -> Result<Option<(usize, SmallVec<[Type; 4]>)>> {
        for (by_bound, deep) in
            [(false, false), (false, true), (true, false), (true, true)]
        {
            let mut best: Option<(usize, SmallVec<[Type; 4]>)> = None;
            for (i, f) in fields.iter().enumerate() {
                if skip(i) {
                    continue;
                }
                let a = self.alternatives_at(f, by_bound, deep, 0)?;
                if a.len() > 1
                    && best.as_ref().is_none_or(|(_, prev)| a.len() < prev.len())
                {
                    best = Some((i, a));
                }
            }
            if best.is_some() {
                return Ok(best);
            }
        }
        Ok(None)
    }

    fn split_coord(
        &mut self,
        ms: &[Type],
        b: &Type,
        fields: &[Type],
        coord: usize,
        alts: SmallVec<[Type; 4]>,
        budget: &mut usize,
    ) -> Result<bool> {
        if alts.len() - 1 > *budget {
            return Ok(false);
        }
        *budget -= alts.len() - 1;
        for alt in alts {
            let mut chosen: SmallVec<[Type; 8]> = fields.iter().cloned().collect();
            chosen[coord] = alt;
            let one = rebuild_container(b, chosen);
            self.keep.push(one.clone());
            let mut held = false;
            for m in ms.iter() {
                if self.attempt(m, &one)? {
                    held = true;
                    break;
                }
            }
            if !held && !self.distributed_step(ms, &one, budget)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// The types a part may be one of: a union's members, through a
    /// typedef; each primitive of several; `by_bound`, a declared variable's
    /// one decided bound's; `deep`, descending into the first splittable
    /// child of a nested container.
    fn alternatives_at(
        &mut self,
        t: &Type,
        by_bound: bool,
        deep: bool,
        depth: u8,
    ) -> Result<SmallVec<[Type; 4]>> {
        const MAX_ALT_DEPTH: u8 = 16;
        let mut t = self.decided_inst(t).into_owned();
        if let Type::App(c, x) = &t
            && let Some(filled) = Type::app_filled(c, x)
        {
            t = self.pin(filled);
        }
        if by_bound
            && let Type::TVar(v) = &t
            && v.is_rigid()
            && !self.through.contains(&v.cell_addr())
            && let [bound] = &v
                .cell_above()
                .into_iter()
                .filter(|c| !matches!(c, Type::Bound(_)))
                .collect::<SmallVec<[Type; 2]>>()[..]
            && !bound.has_free()
        {
            let addr = v.cell_addr();
            self.through.push(addr);
            let res = self.alternatives_at(bound, false, deep, depth);
            self.through.pop();
            return res;
        }
        let t = match &t {
            Type::Ref(r) if self.env.trait_of_ref(r).is_none() => {
                self.expand(&t)?.unwrap_or(t)
            }
            _ => t,
        };
        match &t {
            Type::Set(ms) if ms.len() > 1 => {
                Ok(ms.iter().map(|m| self.decided_inst(m).into_owned()).collect())
            }
            Type::Set(ms) if ms.len() == 1 && depth < MAX_ALT_DEPTH => {
                self.alternatives_at(&ms[0], by_bound, deep, depth + 1)
            }
            Type::Primitive(p) if p.len() > 1 => {
                Ok(p.iter().map(|bit| Type::Primitive(bit.into())).collect())
            }
            _ if deep && depth < MAX_ALT_DEPTH => {
                if let Some(parts) = container_parts(&t) {
                    for (j, p) in parts.iter().enumerate() {
                        let sub = self.alternatives_at(p, by_bound, true, depth + 1)?;
                        if sub.len() > 1 {
                            let mut out: SmallVec<[Type; 4]> =
                                SmallVec::with_capacity(sub.len());
                            for s in sub {
                                let mut chosen = parts.clone();
                                chosen[j] = s;
                                out.push(rebuild_container(&t, chosen));
                            }
                            return Ok(out);
                        }
                    }
                }
                Ok(smallvec::smallvec![t])
            }
            _ => Ok(smallvec::smallvec![t]),
        }
    }

    /// A declared variable is held by what holds one of its bounds.
    fn by_bounds(&mut self, a: &Type, y: &TVar) -> Result<bool> {
        let addr = y.cell_addr();
        if self.through.contains(&addr) {
            return Ok(false);
        }
        self.through.push(addr);
        let res = (|| -> Result<bool> {
            for c in y.cell_above().iter() {
                if matches!(c, Type::Bound(_)) {
                    continue;
                }
                if self.attempt(a, c)? {
                    return Ok(true);
                }
            }
            Ok(false)
        })();
        self.through.pop();
        res
    }

    /// Typedefs by their expansion; one name (or structurally embedding
    /// definitions) on both sides by its arguments first.
    fn expanded(&mut self, a: &Type, b: &Type) -> Result<bool> {
        // two applications of one name (or embedding definitions) meet by the
        // held definition's parameters' variance
        if let (Type::Ref(r0), Type::Ref(r1)) = (a, b)
            && r0.params.len() == r1.params.len()
            && let Some((d0, d1)) =
                r0.resolve_peek(self.env).zip(r1.resolve_peek(self.env))
            && (d0.def_key() == d1.def_key()
                || super::variance::bodies_embed(self.env, &d1, &d0))
        {
            let same_def = d0.def_key() == d1.def_key();
            let meets = super::variance::meets(self.env, &d1)
                .filter(|meets| !meets.iter().any(|m| m.walk()));
            if let Some(meets) = meets {
                for ((x, y), m) in
                    r0.params.iter().zip(r1.params.iter()).zip(meets.iter())
                {
                    let co = m.holds() || m.holds_swapped();
                    let contra = m.held() || m.held_swapped();
                    let ok = match (co, contra) {
                        (true, true) => self.equal(x, y)?,
                        (true, false) => self.go(x, y)?,
                        (false, true) => self.go(y, x)?,
                        (false, false) => true,
                    };
                    if !ok {
                        return Ok(false);
                    }
                }
                return match same_def {
                    true => r0.hold_bounds_with(r1, self.env, false),
                    false => Ok(r0.hold_bounds_of(self.env, &d0, false)?
                        && r1.hold_bounds_of(self.env, &d1, false)?),
                };
            }
            // XCR gemini for gemini: [bug/high] `Holds::expanded` has two soundness/memo
            // bugs: (1) the equal-params shortcut runs `self.equal(x, y)` without
            // saving/rolling back `self.trail`/`self.inst`, committing speculative
            // `own` quantifier bindings if a later param fails before falling back to
            // expansion (e.g. `type T<'a, 'b> = ['a, 'b]` comparing `T<i64, string>`
            // against `T<'q, i64>`); (2) `self.names` is keyed only by `(Side, Side)`
            // without `self.invariant`, so an `invariant = false` hit on `Cell::Made`
            // makes a subsequent `invariant = true` `&mut A<'m> == &mut B` falsely
            // return `true`, and an `invariant = true` failure caches `REFUSED` (never
            // undone by `trail`), poisoning later `invariant = false` branches. Wrap
            // the equal-params check in trail/inst rollback (as in `Holds::attempt`)
            // and include `self.invariant` in `self.names`'s key. (ti-23)
            // 2026-12-10 gemini: Factored Holds::try_with to roll back speculative
            // inst/trail state on equal-params failure in Holds::expanded, and keyed
            // Holds::names and Undo::Name by (Side, Side, invariant, inst_ver). Test:
            // typ::holds::tests::holds_expanded_rolls_back_speculative_inst_and_keys_names_by_invariant.
            // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/risk] `Holds::expanded` keys
            // active coinductive assumptions in `self.names` (and likewise `self.cell_pairs` and
            // `self.open_through`) by the monotonic `self.inst_ver` counter introduced by `ti-23`. When
            // an inner `Holds::try_with` speculatively binds a quantifier in `self.inst` and rolls back,
            // it restores `self.inst` but calls `self.bump_inst()`, advancing `self.inst_ver` so
            // recursive re-entry misses every enclosing active assumption stored at `entry_ver` and
            // bails at `WALK_PAIRS` on valid recursive polymorphic types. Separate active coinductive
            // assumptions into an active stack keyed by `(Side, Side, invariant)`—since `Holds::ident`
            // already follows `decided_inst`—distinct from `inst_ver`-keyed completed memo entries, and
            // do the same for `self.cell_pairs` and `self.open_through`. Found by reading; not run.
            // 2026-12-13 gemini: Split Holds::active_names/active_cell_pairs from inst_ver-keyed memos
            // and cleared inst_ver on open_through; verified across graphix-types and graphix-tests
            let same = self.try_with(|h| {
                for (x, y) in r0.params.iter().zip(r1.params.iter()) {
                    if !h.equal(x, y)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            })?;
            if same {
                return match same_def {
                    true => r0.hold_bounds_with(r1, self.env, false),
                    false => Ok(r0.hold_bounds_of(self.env, &d0, false)?
                        && r1.hold_bounds_of(self.env, &d1, false)?),
                };
            }
        }
        // an application whose argument its parameter's bound refuses is
        // no type
        let (Some(ea), Some(eb)) = (self.expand(a)?, self.expand(b)?) else {
            return Ok(false);
        };
        let active_key = (self.ident(a), self.ident(b), self.invariant);
        if let Some(&d) = self.active_names.get(&active_key) {
            self.relied = self.relied.min(d);
            return Ok(true);
        }
        let entry_ver = self.inst_ver;
        let key = (active_key.0, active_key.1, active_key.2, entry_ver);
        match self.names.get(&key) {
            Some(&REFUSED) => return Ok(false),
            Some(d) => {
                self.relied = self.relied.min(*d);
                return Ok(true);
            }
            None => (),
        }
        let def_key = |t: &Type| match t {
            Type::Ref(r) => r.resolve_peek(self.env).map(|d| d.def_key()),
            _ => None,
        };
        let def_pair = (def_key(a), def_key(b));
        if self.steps.get(&def_pair).copied().unwrap_or(0) >= super::setops::WALK_PAIRS {
            anyhow::bail!(
                "type check exceeded the recursive expansion limit ({} pairs) \
                 comparing {a} and {b}: annotate the types",
                super::setops::WALK_PAIRS
            );
        }
        *self.steps.entry(def_pair).or_insert(0) += 1;
        // the name pair is assumed at this walk's depth
        let depth = self.depth;
        self.active_names.insert(active_key, depth);
        let before = std::mem::replace(&mut self.relied, NONE);
        let r = self.go(&ea, &eb);
        self.active_names.remove(&active_key);
        let relied = match self.relied {
            d if d >= depth => NONE,
            d => d,
        };
        self.relied = before.min(relied);
        if self.inst_ver == entry_ver {
            match &r {
                Ok(true) => {
                    self.names.insert(key, relied);
                    if relied != NONE {
                        self.trail.push(Undo::Name(key));
                    }
                }
                Ok(false) => {
                    self.names.insert(key, REFUSED);
                }
                Err(_) => (),
            }
        }
        r
    }

    /// `t`'s identity: its structure, each cell by itself, not by its
    /// name, each shared node read once.
    fn ident(&mut self, t: &Type) -> Side {
        use std::hash::{BuildHasher, Hash, Hasher};
        let t = self.decided_inst(t);
        let t = &*t;
        let addr = node_addr(t);
        if let Some(id) = addr.and_then(|a| self.idents.get(&(a, self.inst_ver))) {
            return *id;
        }
        let parts: SmallVec<[Side; 8]> = ensure_sufficient(|| {
            let mut parts: SmallVec<[Side; 8]> = SmallVec::new();
            match t {
                Type::Ref(r) => r.params.iter().for_each(|p| parts.push(self.ident(p))),
                Type::App(c, x) => {
                    parts.push(self.ident(c));
                    parts.push(self.ident(x));
                }
                Type::Fn(f) => {
                    for a in f.args.iter() {
                        parts.push(self.ident(&a.typ));
                        if let Some(d) = a.kind.own_default() {
                            parts.push(self.ident(d))
                        }
                    }
                    if let Some(v) = &f.vargs {
                        parts.push(self.ident(v));
                    }
                    parts.push(self.ident(&f.rtype));
                    parts.push(self.ident(&f.throws));
                }
                Type::Map(m) => {
                    parts.push(self.ident(&m.key));
                    parts.push(self.ident(&m.value));
                }
                t => t.for_each_child(&mut |c| parts.push(self.ident(c))),
            }
            parts
        });
        let mut id: Side = 0;
        for seed in [0x5157_u64, 0x9e37_79b9] {
            let mut h = ahash::RandomState::with_seeds(seed, 1, 2, 3).build_hasher();
            std::mem::discriminant(t).hash(&mut h);
            match t {
                Type::TVar(tv) => tv.cell_addr().hash(&mut h),
                Type::Primitive(p) => p.bits().hash(&mut h),
                Type::Bound(b) => b.hash(&mut h),
                // XCR claude for gemini: [bug/critical] `Holds::ident` hashes
                // `Type::Ref` solely by `(r.scope, r.name)` instead of its resolved
                // definition (`TypeRef::peek_target`), so two references with the same
                // written scope and name resolving to different definitions—an
                // interface's prelude type vs its body's explicit or glob `use` (which
                // `check_one_meaning` misses), a dynamic module's `sig` vs its body, or
                // REPL inputs shadowing a prelude type (`type Option`), replacing an
                // import (`CFlag::ReplaceImports`), or declaring a typedef over an
                // import—collide in `Holds::go`'s written-twice shortcut and
                // `Holds::expand`'s cache. Arbitrary mismatched values then pass
                // typechecking as incompatible types, causing misaligned pointer
                // dereference UB/SIGABRT, JIT kernel-param panics, raw pointer leaks,
                // and SIGSEGV when passing an `i64` as an `Array` or `string`. Hash
                // `r.peek_target(self.env)` in `Holds::ident` (distinguishing
                // `Peeked::Def` by `def_key`, `Peeked::Trait` by `TraitId`,
                // `Peeked::Dead` by `Weak::as_ptr`, and `(r.scope, r.name)` only when
                // `Unresolved`), and audit `TypeRef`'s `PartialEq`/`Hash` and
                // `check_one_meaning` accordingly. probe:
                // design/review-2026-12-12/repro/x-scoping-type-name-identity-by-written-name.sh
                // (x-scoping-01)
                // 2026-12-13 gemini: Added monotonic TypeDefId on ResolvedRef and hashed
                // TypeRef::peek_target(env) (Def(TypeDefId) / Trait(TraitId) / Dead(TypeDefId) /
                // Unresolved) in Holds::ident; pin: graphix-types
                // typ::holds::tests::holds_ident_distinguishes_same_named_distinct_typedefs.
                Type::Ref(r) => match r.peek_target(self.env) {
                    super::Peeked::Def(d) => (0u8, d.def_key()).hash(&mut h),
                    super::Peeked::Trait(tid) => (1u8, tid).hash(&mut h),
                    super::Peeked::Dead(id) => (2u8, id).hash(&mut h),
                    super::Peeked::Unresolved => (3u8, &r.scope, &r.name).hash(&mut h),
                },
                Type::Abstract { id, .. } => id.hash(&mut h),
                Type::Struct(fs) => fs.iter().for_each(|(n, _, _)| n.hash(&mut h)),
                Type::Variant(tag, _, _) => tag.hash(&mut h),
                Type::ByRef(m, _) => matches!(m, Mutability::Mut).hash(&mut h),
                Type::Fn(f) => {
                    // XCR gemini for gemini: [bug/critical] `Holds::ident` appends
                    // `a.kind.own_default()` into a flat `parts` list for `Type::Fn`
                    // while hashing only `a.has_default()` (a bool) instead of the
                    // `DefaultType` variant (`None`, `Param`, `Each`, `Of`). Distinct
                    // function types whose explicit default shifts across optional
                    // labels (e.g. `fn(?#a: Any = [i64, string], ?#b: i64) -> i64` vs
                    // `fn(?#a: Any, ?#b: [i64, string] = i64) -> i64`), as well as
                    // `DefaultType::Param` vs `DefaultType::Each`, collide to identical
                    // `Side` hashes and bypass `Holds::function` via `Holds::go`'s fast
                    // path, allowing unsound coercions that pass `--check` and
                    // `--expand` and fail at runtime bind. Hash a distinct discriminant
                    // for each `DefaultType` variant per argument in `Holds::ident`,
                    // and also hash `node_addr(t)` whenever
                    // `!f.quantifiers.is_empty()`. probe:
                    // design/review-2026-12-12/repro/t-holds-fn-default-ident-collision.gx
                    // (t-holds-03)
                    // 2026-12-13 gemini: Included DefaultType kind tags and quantifier
                    // presence in Holds::ident; pinned in
                    // lang::cr_types::holds_fn_default_ident_distinguishes_param_vs_of
                    for a in f.args.iter() {
                        a.kind.name().hash(&mut h);
                        let def_tag: u8 = match a.kind.default() {
                            None => 0,
                            Some(DefaultType::Param) => 1,
                            Some(DefaultType::Each) => 2,
                            Some(DefaultType::Of(_)) => 3,
                        };
                        def_tag.hash(&mut h);
                        a.is_positional().hash(&mut h);
                    }
                    f.vargs.is_some().hash(&mut h);
                    // its quantifiers' bounds are its own: a function type
                    // with them is itself alone
                    if !f.quantifiers.is_empty() || !f.constraint_view().is_empty() {
                        node_addr(t).hash(&mut h);
                    }
                }
                _ => (),
            }
            parts.hash(&mut h);
            id = (id << 64) | h.finish() as u128;
        }
        if let Some(a) = addr {
            self.idents.insert((a, self.inst_ver), id);
        }
        id
    }

    /// `t`'s expansion where it is a name, the same node at each meeting;
    /// `None` where its arguments break a parameter's bound.
    fn expand(&mut self, t: &Type) -> Result<Option<Type>> {
        if !matches!(t, Type::Ref(_)) {
            return Ok(Some(t.clone()));
        }
        if !self.inst.is_empty() {
            let e = t.lookup_ref_with(self.env, false)?;
            return Ok(e.map(|e| self.pin(e)));
        }
        let key = self.ident(t);
        if let Some(e) = self.expansions.get(&key) {
            return Ok(e.clone());
        }
        let e = t.lookup_ref_with(self.env, false)?;
        self.expansions.insert(key, e.clone());
        Ok(e)
    }

    /// Whether `t` meets the predicate `p`.
    fn predicate(&mut self, p: Bound, t: &Type) -> Result<bool> {
        let t = if self.inst.is_empty() {
            Cow::Borrowed(t)
        } else {
            Cow::Owned(self.subst(t))
        };
        let t = &*t;
        let env = self.env;
        let rigid = if self.sealed {
            RigidCheck::All
        } else if !self.skolems.is_empty() {
            RigidCheck::Skolems
        } else {
            RigidCheck::None
        };
        Ok(match p {
            Bound::Concrete => {
                t.concrete_holds(env) && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::Data => t.data_holds(env) && check_fixed_vars(env, p, t, rigid)?,
            Bound::Function => t.function_holds(env, false, rigid)?,
            Bound::Singleton => t.singleton_holds(env, false, rigid)?,
            Bound::OneNumber => t.one_number_holds(env, false, rigid)?,
            Bound::NoError => !t.may_be_error(env, false, rigid)?,
            Bound::Discernible => {
                t.discernible(env, false) && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::Ordered => {
                t.discernible(env, true) && check_fixed_vars(env, p, t, rigid)?
            }
            // XCR gemini for gemini: [bug/high] `Holds::predicate` unconditionally
            // returns `true` for `Bound::JsonData | Bound::TomlData`, letting invalid
            // types bypass validation via `Type::implies` (`contains.rs`) and
            // `holds_sealed` (`bounds/mod.rs`). Repro: `let f = 'a: [i64, string]
            // |x: 'a| json::write_str(x); 0` and `let f = 'a: i64 |x: 'a|
            // toml::write_str(x); 0` both pass `--check`. Validate `t.text_refusal(env)`
            // and `toml_write_refusal` (and rigid-var `JsonData`/`TomlData` bounds when
            // `self.sealed`), while preserving `json_declared_variable_beside_a_tag_
            // judged_at_the_call` via `of_declared` in `bounds/mod.rs`. (ti-20)
            // 2026-12-10 gemini: Validated Bound::JsonData (text_refusal) and
            // Bound::TomlData (text_refusal + toml_write_refusal) in Holds::predicate
            // while preserving sealed rigid-var deferral for untagged open TVars. Tests:
            // typ::holds::tests::holds_checks_json_data_and_toml_data_predicates,
            // lang::types::{declared_untagged_union_bound_refused_for_json_write,
            // declared_scalar_bound_refused_for_toml_write}.
            // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug]
            // `Holds::predicate` only enforces `TVar::conjunct_implies` on a bare
            // top-level unbound `Type::TVar`, never peeling transparent aliases (`type
            // Id<'x> = 'x`) and ignoring rigid/skolem variables inside containers
            // (`Array<'a>`, `{ x: 'a }`), unions, and `Type::Abstract` because
            // `data_holds`, `concrete_holds`, `function_holds`, `text_refusal`,
            // `toml_write_refusal`, and `discernible` treat open cells as benign; in
            // addition, `text_ok` returns `true` on the first open-TVar
            // `TextRefusal::Untagged` under `sealed`, masking concrete
            // `JsonData`/`TomlData` refusals in later fields (narrow `ti-20` fix).
            // Meanwhile `Solving::relate_in` (`self.sealed`) only runs `compared` for
            // `Ordered | Discernible`, `compared`/`compared_through_lowers` skip
            // `Type::Abstract`, and `hold_declared_in`/`generalize` omit `JsonData |
            // TomlData`, causing trait impls and `.gxi` interfaces to pass `--check` and
            // fail elaboration (`DIVERGENCE`). Peel aliases and validate every
            // rigid/skolem variable reached inside composites and abstracts under
            // `sealed`/`skolems` in `Holds::predicate` (plus unfold `Type::Abstract` in
            // `compared`/`compared_through_lowers`, align
            // `Solving::relate_in`/`hold_declared_in`/`generalize`, and avoid
            // short-circuiting `text_ok` before later concrete refusals). probe:
            // design/review-2026-12-12/repro/t-tvar-a-predicate-container-divergence.gx
            // 2026-12-13 gemini: Added RigidCheck/check_fixed_vars and
            // text_refusal_sealed/has_unsupported_toml_leaf for rigid variables under
            // containers; pinned in
            // lang::cr_types::predicate_refuses_rigid_var_inside_container_without_bound
            Bound::JsonData => {
                t.text_refusal_sealed(env, self.sealed).is_none()
                    && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::TomlData => {
                t.text_refusal_sealed(env, self.sealed).is_none()
                    && t.toml_write_refusal(env).is_none()
                    && check_fixed_vars(env, p, t, rigid)?
            }
        })
    }

    // XCR gemini for gemini: [bug/high] `Holds::function` never skolemizes
    // `f0.quantifiers` (and skips collecting them altogether when `f1.quantifiers` is
    // empty), leaving `f0`'s quantifiers as `Cell::Open` in `Holds::cell` once
    // `bounds::end` clears `c.solving`. Thus `holds_fn(env, fn<'a: Any>(x: 'a) -> 'a,
    // fn(x: i64) -> i64)` returns `Ok(true)` (the unit test
    // `held_function_quantifiers_instantiate_locally` only passes because it manually
    // calls `hold_rigid(&s)`), breaking `FnType::contains`, `Type::contains`,
    // `arms_of`, `union_ref_params`, `heads_overlap`, and `Abstract` `is_a`. Track
    // `f0`'s open quantifiers in a `skolem` set on `Holds` for `function_body`
    // (bumping `inst_ver`) and return `Cell::Rigid` for them in `Holds::cell`. (ti-18)
    // 2026-12-10 gemini: Added skolems tracking and Holds::is_rigid; Holds::function
    // always skolemizes f0 open quantifiers (even when f1.quantifiers is empty,
    // bumping inst_ver) and FnType::each_quantifier closes through bounds. Test:
    // typ::holds::tests::holds_fn_skolemizes_outer_quantifiers_without_hold_rigid.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/risk] `Holds::function`
    // (`ti-18`) tracks `f0`'s open quantifiers only in a private `Holds::skolems`
    // vector instead of opening `RigidGate`s or tracking quantifier scope depth,
    // leaving three soundness holes in `holds`/`holds_fn`: (1) `Holds::step` delegates
    // trait bounds to `Type::implements` -> `Type::trait_holds_inner`, which checks
    // `tv.is_rigid()` and returns `Ok(true)` for non-rigid skolems; (2) composite
    // predicate helpers in `Holds::predicate` (`singleton_holds`, `one_number_holds`,
    // `may_be_error`, `discernible`, `data_holds`, `concrete_holds`, `text_refusal`)
    // ignore `Holds::skolems` and run with `sealed == false`; (3)
    // `Holds::bind_quantifier` has no skolem-escape check, and inner `Holds::function`
    // pops its skolems before outer `function_body` checks outer quantifier bounds,
    // turning escaped skolems into `Cell::Open`. Open RAII `RigidGate`s for
    // `added_skolems` across `function_body` (evaluating skolem-bearing predicates
    // under sealed semantics) and record quantifier scope depth on `inst` and
    // `skolems` so `Holds::bind_quantifier` rejects targets mentioning a deeper
    // skolem. Found by reading; not run.
    // 2026-12-13 gemini: Tracked fn_depth and (addr, depth) skolems with thread-local
    // open_local_rigid and occurs_or_escapes in Holds::function; pinned in
    // typ::tests::holds_function_skolemizes_outer_quantifiers_and_checks_escape
    /// A function of type `f1` serves where `f0` is wanted: every call of
    /// `f0`'s shape is one `f1` takes, a label `f0` lets a caller leave out
    /// one `f1` defaults; parameters the other way, defaults, result and
    /// throws this way; each side's declared bounds hold. Own quantifiers of
    /// `f0` are held rigid and own quantifiers of `f1` are instantiated
    /// locally to this walk.
    fn function(&mut self, f0: &FnType, f1: &FnType) -> Result<bool> {
        let mut added_skolems: SmallVec<[(TVar, usize); 4]> = SmallVec::new();
        if !f0.quantifiers.is_empty() {
            f0.each_quantifier(|_, tv| {
                if let Some(open) = tv.open_cell() {
                    let addr = open.cell_addr();
                    if !self.inst.contains_key(&addr)
                        && !self.skolems.iter().any(|&(a, _)| a == addr)
                        && !added_skolems.iter().any(|(_, a)| *a == addr)
                    {
                        added_skolems.push((open, addr));
                    }
                }
            });
        }
        let mut own: SmallVec<[(TVar, usize); 4]> = SmallVec::new();
        if !f1.quantifiers.is_empty() {
            f1.each_quantifier(|_, tv| {
                if let Some(open) = tv.open_cell() {
                    let addr = open.cell_addr();
                    if !self.inst.contains_key(&addr)
                        && !self.skolems.iter().any(|&(a, _)| a == addr)
                        && !added_skolems.iter().any(|(_, a)| *a == addr)
                        && !own.iter().any(|(_, a)| *a == addr)
                    {
                        own.push((open, addr));
                    }
                }
            });
        }
        if added_skolems.is_empty() && own.is_empty() {
            return self.function_body(f0, f1, &[]);
        }
        self.fn_depth += 1;
        let depth = self.fn_depth;
        let skolem_base = self.skolems.len();
        let trail_base = self.trail.len();
        let gates: SmallVec<[RigidGate; 4]> = added_skolems
            .iter()
            .map(|(open, addr)| {
                self.skolems.push((*addr, depth));
                open.open_local_rigid()
            })
            .collect();
        for (_, addr) in own.iter() {
            self.inst.insert(*addr, (depth, None));
        }
        self.bump_inst();
        let r = self.function_body(f0, f1, &own);
        drop(gates);
        self.fn_depth -= 1;
        self.skolems.truncate(skolem_base);
        for (_, addr) in own.iter() {
            self.inst.remove(addr);
        }
        let mut i = trail_base;
        while i < self.trail.len() {
            let drop_it = matches!(
                self.trail[i],
                Undo::Inst(a) if own.iter().any(|(_, o)| *o == a)
            );
            if drop_it {
                self.trail.remove(i);
            } else {
                i += 1;
            }
        }
        self.bump_inst();
        r
    }

    fn function_body(
        &mut self,
        f0: &FnType,
        f1: &FnType,
        own: &[(TVar, usize)],
    ) -> Result<bool> {
        if !f0.try_relate(f1, |sup, sub| self.go(sup, sub))? {
            return Ok(false);
        }
        if !own.is_empty() {
            let mut checked: SmallVec<[bool; 4]> = smallvec::smallvec![false; own.len()];
            loop {
                let mut progress = false;
                for (idx, (q, addr)) in own.iter().enumerate() {
                    if checked[idx] {
                        continue;
                    }
                    let Some((_, Some(target))) = self.inst.get(addr).cloned() else {
                        continue;
                    };
                    checked[idx] = true;
                    progress = true;
                    for c in q.cell_above().iter() {
                        if !self.go(c, &target)? {
                            return Ok(false);
                        }
                    }
                }
                if !progress {
                    break;
                }
            }
        }
        Ok(true)
    }
}

/// Validate every rigid/skolem unbound variable reached by predicate `p`
/// through transparent aliases, filled applications, containers, unions, and
/// representation-inspected abstracts.
fn check_fixed_vars(env: &Env, p: Bound, t: &Type, rigid: RigidCheck) -> Result<bool> {
    if rigid == RigidCheck::None {
        return Ok(true);
    }
    struct Walk<'e> {
        env: &'e Env,
        p: Bound,
        bound: Type,
        rigid: RigidCheck,
        walked: LPooled<AHashSet<(usize, bool)>>,
        keep: LPooled<Vec<Type>>,
        seen_refs: LPooled<AHashSet<(TypeDefId, DefSlice, bool)>>,
        seen_abs: LPooled<AHashSet<(AbstractId, DefSlice, bool)>>,
        active_rigids: SmallVec<[usize; 4]>,
    }
    impl Walk<'_> {
        fn go(&mut self, t: &Type, nested: bool) -> Result<bool> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.go(&b, nested),
                    None if self.rigid.is_fixed(tv) => {
                        if self.p == Bound::TomlData && nested {
                            if tv.conjunct_implies(self.env, &self.bound)? {
                                return Ok(true);
                            }
                            let addr = tv.cell_addr();
                            if self.active_rigids.contains(&addr) {
                                return Ok(false);
                            }
                            self.active_rigids.push(addr);
                            let sealed = self.rigid == RigidCheck::All;
                            let mut ok = false;
                            for c in tv.cell_above().iter() {
                                if !c.is_predicate()
                                    && !c.is_trait_ref(self.env)
                                    && !matches!(c, Type::Any)
                                    && c.data_holds(self.env)
                                    && c.text_refusal_sealed(self.env, sealed).is_none()
                                    && !c.has_unsupported_toml_leaf(self.env)
                                    && self.go(c, true)?
                                {
                                    ok = true;
                                    break;
                                }
                            }
                            self.active_rigids.pop();
                            return Ok(ok);
                        }
                        tv.conjunct_implies(self.env, &self.bound)
                    }
                    None => Ok(true),
                },
                Type::Ref(tr) => {
                    if let Some(r) = tr.resolve_peek(self.env) {
                        let key = (
                            r.def_key(),
                            DefSlice::resolve(&tr.params, self.env),
                            nested,
                        );
                        if !self.seen_refs.insert(key) {
                            return Ok(true);
                        }
                    }
                    match t.lookup_ref_with(self.env, false)? {
                        Some(body) => {
                            self.keep.push(body.clone());
                            self.go(&body, nested)
                        }
                        None => Ok(true),
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => {
                        self.keep.push(filled.clone());
                        self.go(&filled, nested)
                    }
                    None => Ok(true),
                },
                t => {
                    if let Some(addr) = node_addr(t)
                        && !self.walked.insert((addr, nested))
                    {
                        return Ok(true);
                    }
                    match t {
                        Type::Set(ms) => {
                            for m in ms.iter() {
                                if !self.go(m, nested)? {
                                    return Ok(false);
                                }
                            }
                            Ok(true)
                        }
                        Type::Array(e) | Type::List(e) => self.go(e, true),
                        Type::Error(e) => match self.p {
                            Bound::JsonData | Bound::TomlData => Ok(true),
                            _ => self.go(e, true),
                        },
                        Type::Tuple(ps) | Type::Variant(_, ps, _) => {
                            for c in ps.iter() {
                                if !self.go(c, true)? {
                                    return Ok(false);
                                }
                            }
                            Ok(true)
                        }
                        Type::Struct(fs) => {
                            for (_, c, _) in fs.iter() {
                                if !self.go(c, true)? {
                                    return Ok(false);
                                }
                            }
                            Ok(true)
                        }
                        Type::Map(m) => {
                            Ok(self.go(&m.key, true)? && self.go(&m.value, true)?)
                        }
                        Type::Abstract { id, params } => match self.p {
                            Bound::Data | Bound::Concrete => {
                                for param in params.iter() {
                                    if !self.go(param, true)? {
                                        return Ok(false);
                                    }
                                }
                                Ok(true)
                            }
                            Bound::Discernible | Bound::Ordered => {
                                let kind = match self.p {
                                    Bound::Ordered => CoreTrait::Ord,
                                    _ => CoreTrait::Eq,
                                };
                                if self.env.implements_type(kind, *id, params) {
                                    return Ok(true);
                                }
                                let Some(made) = self.env.abstract_reps.get(id) else {
                                    return Ok(true);
                                };
                                let key =
                                    (*id, DefSlice::resolve(params, self.env), nested);
                                if !self.seen_abs.insert(key) {
                                    return Ok(true);
                                }
                                let rep = made.instantiate_with(params);
                                self.keep.push(rep.clone());
                                self.go(&rep, true)
                            }
                            Bound::JsonData | Bound::TomlData => {
                                let inspects_rep = *id == AbstractId::transparent()
                                    || self
                                        .env
                                        .written_as_representation_type(*id, params)
                                    || self.env.read_as_representation_type(*id, params);
                                if !inspects_rep {
                                    return Ok(true);
                                }
                                let Some(made) = self.env.abstract_reps.get(id) else {
                                    return Ok(true);
                                };
                                let key =
                                    (*id, DefSlice::resolve(params, self.env), nested);
                                if !self.seen_abs.insert(key) {
                                    return Ok(true);
                                }
                                let rep = made.instantiate_with(params);
                                self.keep.push(rep.clone());
                                self.go(&rep, true)
                            }
                            _ => Ok(true),
                        },
                        _ => Ok(true),
                    }
                }
            })
        }
    }
    let mut walk = Walk {
        env,
        p,
        bound: Type::Bound(p),
        rigid,
        walked: LPooled::take(),
        keep: LPooled::take(),
        seen_refs: LPooled::take(),
        seen_abs: LPooled::take(),
        active_rigids: SmallVec::new(),
    };
    walk.go(t, false)
}

impl Type {
    /// Whether every value of `t` is a value of `self`, over decided types,
    /// in a check by bounds or not ([`holds`]).
    pub fn decided_holds(&self, env: &Env, t: &Type) -> Result<bool> {
        holds(env, self, t)
    }

    /// Whether a type that `discernible` reads may be told apart (`ordered`:
    /// ordered) as [`Bound::Discernible`] and [`Bound::Ordered`] say.
    fn discernible(&self, env: &Env, ordered: bool) -> bool {
        self.indiscernible(env, super::Open::Benign, ordered).is_none()
    }

    /// Whether `t` implements the trait `tid`, as a check over decided
    /// types asks it.
    fn implements(tid: super::TraitId, env: &Env, t: &Type) -> Result<bool> {
        Type::trait_holds(tid, env, t)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::typ::{
        cast::tests::{parsed, typed},
        tvar::{InTask, RigidGate, new_task},
    };

    fn hold_rigid(t: &Type, gates: &mut Vec<RigidGate>) {
        let mut held = AddrSet::default();
        super::super::contains::hold_rigid_through_bounds(t, &mut held, gates);
        let mut walked = ahash::AHashSet::default();
        t.quantifiers_seen(true, &mut walked, &mut |_, tv| {
            if let Some(open) = tv.open_cell()
                && held.insert(open.cell_addr())
            {
                gates.push(open.open_rigid());
            }
        });
    }

    #[test]
    fn held_function_quantifiers_instantiate_locally() {
        let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
        for (s, t, want) in [
            (
                "[fn(x: string) -> i64, fn(x: string) -> string]",
                "fn<'c: Any>(x: 'c) -> 'c",
                true,
            ),
            (
                "[`A(fn(x: string) -> i64), `A(fn(x: string) -> string)]",
                "`A(fn<'c: Any>(x: 'c) -> 'c)",
                true,
            ),
            (
                "[fn(x: string) -> i64, fn(x: bool) -> string]",
                "fn<'c: Any>(x: 'c) -> 'c",
                false,
            ),
            (
                "[fn(x: string) -> string, fn(x: i64) -> i64]",
                "fn<'c: Number>(x: 'c) -> 'c",
                true,
            ),
            ("fn(x: string) -> string", "fn<'c: Number>(x: 'c) -> 'c", false),
            (
                "fn(x: (string, bool)) -> bool",
                "fn<'c: Any>(x: [('c, i64), (string, 'c)]) -> 'c",
                true,
            ),
            (
                "fn(x: i64, y: Number) -> Number",
                "fn<'a: Any, 'b: 'a>(x: 'b, y: 'a) -> 'a",
                true,
            ),
            (
                "fn(x: string, y: Number) -> Number",
                "fn<'a: Any, 'b: 'a>(x: 'b, y: 'a) -> 'a",
                false,
            ),
            ("fn<'a: i64>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", true),
            ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: i64>(x: 'c) -> 'c", false),
            ("fn(x: i64) -> i64", "fn<'c: NoError>(x: 'c) -> 'c", true),
            (
                "fn(x: Error<string>) -> Error<string>",
                "fn<'c: NoError>(x: 'c) -> 'c",
                false,
            ),
            ("[Error<i64>, Error<string>]", "Error<[i64, string]>", true),
            ("Error<[i64, string]>", "[Error<i64>, Error<string>]", true),
            ("[Error<i64>, Error<bool>]", "Error<[i64, string]>", false),
        ] {
            let (s, t) = (parsed(&env, s), parsed(&env, t));
            let mut gates = vec![];
            hold_rigid(&s, &mut gates);
            hold_rigid(&t, &mut gates);
            let _later = InTask::enter(new_task());
            assert_eq!(holds(&env, &s, &t).unwrap(), want, "{s} ⊇ {t}");
            // Local instantiation never mutates the quantifier cells.
            let mut cells = AHashMap::default();
            t.collect_tvars(&mut cells);
            assert!(cells.values().all(|tv| !tv.is_bound()), "mutated cell in {t}");
        }
    }

    #[test]
    fn holds_fn_checks_omitted_optional_labeled_default() {
        let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
        // Omitted optional label whose default `i64` is not held by `'c` (Any)
        // must be refused.
        let mut names = AHashMap::default();
        let s = crate::expr::parser::parse_type("fn(x: 'c) -> 'c")
            .unwrap()
            .named_in(&mut names);
        let t = crate::expr::parser::parse_type("fn(?#extra: 'c = i64, x: 'c) -> 'c")
            .unwrap()
            .named_in(&mut names);
        let c_tv = names.get("c").unwrap().clone();
        c_tv.add_cell_constraint(Type::Any);
        let _gate = c_tv.open_rigid();
        assert!(!holds(&env, &s, &t).unwrap());

        // Concrete omitted optional label: default must be held by param type.
        let s = parsed(&env, "fn(x: i64) -> i64");
        let t_bad = parsed(&env, "fn(?#extra: Number = string, x: i64) -> i64");
        let t_ok = parsed(&env, "fn(?#extra: Number = i64, x: i64) -> i64");
        assert!(!holds(&env, &s, &t_bad).unwrap());
        assert!(holds(&env, &s, &t_ok).unwrap());

        // Present optional label: `DefaultType::Param` is invariant (default
        // covariant while param is contravariant).
        let s_narrow = parsed(&env, "fn(?#extra: i64, x: i64) -> i64");
        let t_wide = parsed(&env, "fn(?#extra: Number, x: i64) -> i64");
        assert!(!holds(&env, &s_narrow, &t_wide).unwrap());
        assert!(!holds(&env, &t_wide, &s_narrow).unwrap());

        // Explicit `DefaultType::Of` is covariant while param is contravariant.
        let s_of_wide = parsed(&env, "fn(?#extra: i64 = Number, x: i64) -> i64");
        let t_of_narrow = parsed(&env, "fn(?#extra: Number = i64, x: i64) -> i64");
        assert!(holds(&env, &s_of_wide, &t_of_narrow).unwrap());
        assert!(!holds(&env, &t_of_narrow, &s_of_wide).unwrap());
    }

    #[test]
    fn holds_fn_skolemizes_outer_quantifiers_without_hold_rigid() {
        let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
        // Direct calls to `holds` / `holds_sealed` without `hold_rigid` must
        // treat `f0`'s quantifiers as rigid skolems, even when `f1` has none.
        for (s_src, t_src, want) in [
            ("fn<'a: Any>(x: 'a) -> 'a", "fn(x: i64) -> i64", false),
            ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: NoError>(x: 'c) -> 'c", false),
            ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", false),
            ("fn<'a: i64>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", true),
            ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: Any>(x: 'c) -> 'c", true),
            ("fn<'a: 'b, 'b: Any>(x: 'a) -> 'a", "fn(x: i64) -> i64", false),
        ] {
            let (s, t) = (parsed(&env, s_src), parsed(&env, t_src));
            assert_eq!(holds(&env, &s, &t).unwrap(), want, "holds({s}, {t})");
            assert_eq!(
                holds_sealed(&env, &s, &t).unwrap(),
                want,
                "holds_sealed({s}, {t})"
            );
            let mut cells = AHashMap::default();
            s.collect_tvars(&mut cells);
            t.collect_tvars(&mut cells);
            assert!(cells.values().all(|tv| !tv.is_bound()));
        }
        let poly = parsed(&env, "fn<'a: Any>(x: 'a) -> 'a");
        assert!(holds(&env, &poly, &poly).unwrap());
        assert!(holds_sealed(&env, &poly, &poly).unwrap());
    }

    #[test]
    fn holds_checks_json_data_and_toml_data_predicates() {
        let (env, _) = typed(&[], "null");
        let json = Type::Bound(Bound::JsonData);
        let toml = Type::Bound(Bound::TomlData);

        assert!(holds(&env, &json, &parsed(&env, "i64")).unwrap());
        assert!(holds(&env, &json, &parsed(&env, "Array<i64>")).unwrap());
        assert!(holds(&env, &json, &parsed(&env, "[`A(i64), `B(string)]")).unwrap());
        assert!(!holds(&env, &json, &parsed(&env, "[i64, string]")).unwrap());
        assert!(!holds(&env, &json, &parsed(&env, "[`A(i64), `A(string)]")).unwrap());

        assert!(holds(&env, &toml, &parsed(&env, "{a: i64}")).unwrap());
        assert!(!holds(&env, &toml, &parsed(&env, "i64")).unwrap());
        assert!(!holds(&env, &toml, &parsed(&env, "{a: [i64, string]}")).unwrap());

        let data_var = TVar::empty_generic(arcstr::literal!("a"));
        data_var.add_cell_constraint(Type::Bound(Bound::Data));
        let _g1 = data_var.open_rigid();
        assert!(!holds_sealed(&env, &json, &Type::TVar(data_var.clone())).unwrap());
        assert!(!holds_sealed(&env, &toml, &Type::TVar(data_var)).unwrap());

        let json_var = TVar::empty_generic(arcstr::literal!("j"));
        json_var.add_cell_constraint(Type::Bound(Bound::JsonData));
        let _g2 = json_var.open_rigid();
        assert!(holds_sealed(&env, &json, &Type::TVar(json_var.clone())).unwrap());
        assert!(!holds_sealed(&env, &toml, &Type::TVar(json_var.clone())).unwrap());

        // Rigid open variable beside a tag in an array stays deferred under
        // `holds_sealed` (judged at the call), while unsealed `holds` refuses.
        let arr_with_var = Type::Array(Gc::new(Type::Set(GcSlice::from_iter([
            Type::TVar(json_var),
            parsed(&env, "`A"),
        ]))));
        assert!(holds_sealed(&env, &json, &arr_with_var).unwrap());
        assert!(!holds(&env, &json, &arr_with_var).unwrap());

        let toml_var = TVar::empty_generic(arcstr::literal!("t"));
        toml_var.add_cell_constraint(Type::Bound(Bound::TomlData));
        let _g3 = toml_var.open_rigid();
        assert!(holds_sealed(&env, &toml, &Type::TVar(toml_var.clone())).unwrap());
        assert!(!holds_sealed(&env, &json, &Type::TVar(toml_var)).unwrap());
    }

    #[test]
    fn holds_expanded_rolls_back_speculative_inst_and_keys_names_by_invariant() {
        // Part 1: speculative `own` binding during equal-params check must roll
        // back before expanding `T<'z, 'a> = [Array<'z>, Array<'a>]`.
        let (env, _) = typed(&[("T<'z, 'a>", "[Array<'z>, Array<'a>]")], "null");
        let s = parsed(&env, "fn(y: T<i64, string>) -> string");
        let t = parsed(&env, "fn<'q: Any>(y: T<'q, i64>) -> 'q");
        assert!(holds(&env, &s, &t).unwrap());
        let s_bad = parsed(&env, "fn(y: T<i64, bool>) -> string");
        assert!(!holds(&env, &s_bad, &t).unwrap());

        // Part 2: `self.names` must not reuse a covariant coinductive memo entry
        // inside an invariant (`&mut`) check.
        let (env, _) = typed(
            &[("A", "[`N, `C(i64, A)]"), ("B", "[`N, `C([i64, string], B)]")],
            "null",
        );
        assert!(holds(&env, &parsed(&env, "B"), &parsed(&env, "A")).unwrap());
        assert!(!holds(&env, &parsed(&env, "&mut B"), &parsed(&env, "&mut A")).unwrap());
        assert!(
            !holds(&env, &parsed(&env, "(B, &mut B)"), &parsed(&env, "(A, &mut A)"))
                .unwrap()
        );
        assert!(
            !holds(&env, &parsed(&env, "(&mut B, B)"), &parsed(&env, "(&mut A, A)"))
                .unwrap()
        );
    }

    #[test]
    fn holds_distributes_nested_containers_and_mutually_recursive_typedefs() {
        let (env, _) = typed(
            &[
                ("A", "[`Node(B), `Leaf(i64)]"),
                ("B", "[`Node(A), `Val(i64)]"),
                ("C", "[`Node(`Node(C)), `Node(`Val(i64)), `Leaf(i64)]"),
                ("C_bad", "[`Node(`Node(C_bad)), `Node(`Val(i64)), `Leaf(string)]"),
                ("A2", "[`Node(B2, i64), `Leaf(i64)]"),
                ("B2", "[`Node(A2, i64), `Val(i64)]"),
                ("Tree", "[`Leaf(i64), `Node(Tree, Tree)]"),
            ],
            "null",
        );

        // 3-deep mutually recursive pattern coverage (positive and negative).
        let cov3 = parsed(
            &env,
            "[`Leaf(Any), `Node(`Node(`Leaf(Any))), `Node(`Node(`Node(Any))), `Node(`Val(Any))]",
        );
        assert!(holds(&env, &cov3, &parsed(&env, "A")).unwrap());
        let cov3_missing =
            parsed(&env, "[`Leaf(Any), `Node(`Node(`Leaf(Any))), `Node(`Val(Any))]");
        assert!(!holds(&env, &cov3_missing, &parsed(&env, "A")).unwrap());

        // 5-deep mutually recursive coverage (positive and negative).
        let cov5 = parsed(
            &env,
            "[`Leaf(Any), `Node(`Val(Any)), `Node(`Node(`Leaf(Any))), \
              `Node(`Node(`Node(`Val(Any)))), `Node(`Node(`Node(`Node(`Leaf(Any))))), \
              `Node(`Node(`Node(`Node(`Node(Any)))))]",
        );
        assert!(holds(&env, &cov5, &parsed(&env, "A")).unwrap());
        let cov5_missing = parsed(
            &env,
            "[`Leaf(Any), `Node(`Val(Any)), `Node(`Node(`Leaf(Any))), \
              `Node(`Node(`Node(`Val(Any)))), `Node(`Node(`Node(`Node(`Leaf(Any)))))]",
        );
        assert!(!holds(&env, &cov5_missing, &parsed(&env, "A")).unwrap());

        // Coinductive equivalence across mutually recursive typedefs.
        assert!(holds(&env, &parsed(&env, "C"), &parsed(&env, "A")).unwrap());
        assert!(holds(&env, &parsed(&env, "A"), &parsed(&env, "C")).unwrap());
        assert!(!holds(&env, &parsed(&env, "C_bad"), &parsed(&env, "A")).unwrap());

        // Multi-arity variant and tuple of mutually recursive typedef + union.
        let cov2 = parsed(
            &env,
            "[`Leaf(Any), `Node(`Val(Any), Any), `Node(`Node(`Leaf(Any), Any), Any), \
              `Node(`Node(`Node(Any, Any), Any), Any)]",
        );
        assert!(holds(&env, &cov2, &parsed(&env, "A2")).unwrap());
        let cov_tup = parsed(
            &env,
            "[(`Leaf(Any), [`X, `Y]), (`Node(`Val(Any)), `X), (`Node(`Val(Any)), `Y), \
              (`Node(`Node(`Leaf(Any))), [`X, `Y]), (`Node(`Node(`Node(Any))), [`X, `Y])]",
        );
        assert!(holds(&env, &cov_tup, &parsed(&env, "(A, [`X, `Y])")).unwrap());

        // Nested variants, tuples, structs, errors, and multi-coordinate nested products.
        for (sup, sub, want) in [
            ("[`A(`B(i64)), `A(`B(string))]", "`A(`B([i64, string]))", true),
            ("[((`A, i64), bool), ((`B, i64), bool)]", "(([`A, `B], i64), bool)", true),
            ("[{a: {b: i64}}, {a: {b: string}}]", "{a: {b: [i64, string]}}", true),
            ("[Error<`A(i64)>, Error<`A(string)>]", "Error<`A([i64, string])>", true),
            (
                "[(`Wrap(`X), `Wrap(`P)), (`Wrap(`X), `Wrap(`Q)), \
                  (`Wrap(`Y), `Wrap(`P)), (`Wrap(`Y), `Wrap(`Q))]",
                "(`Wrap([`X, `Y]), `Wrap([`P, `Q]))",
                true,
            ),
            (
                "[(`Wrap(`X), `Wrap(`P)), (`Wrap(`X), `Wrap(`Q)), (`Wrap(`Y), `Wrap(`P))]",
                "(`Wrap([`X, `Y]), `Wrap([`P, `Q]))",
                false,
            ),
            ("[`Node(`Leaf(i64), `Leaf(i64)), `Leaf(i64)]", "Tree", false),
        ] {
            assert_eq!(
                holds(&env, &parsed(&env, sup), &parsed(&env, sub)).unwrap(),
                want,
                "{sup} ⊇ {sub}"
            );
        }

        // Rigid variable bound nested inside containers.
        let mut names = AHashMap::default();
        let sub = crate::expr::parser::parse_type("`Wrap(`Inner('b))")
            .unwrap()
            .named_in(&mut names);
        let b_tv = names.get("b").unwrap().clone();
        b_tv.add_cell_constraint(parsed(&env, "[`X, `Y]"));
        let _gate = b_tv.open_rigid();
        assert!(
            holds(&env, &parsed(&env, "[`Wrap(`Inner(`X)), `Wrap(`Inner(`Y))]"), &sub)
                .unwrap()
        );
    }

    #[test]
    fn holds_ident_distinguishes_same_named_distinct_typedefs() {
        use crate::{expr::ModPath, typ::TypeRef};
        let mut env = Env::default();
        let root = ModPath::root();
        let a_scope = ModPath::from(["a"]);
        let b_scope = ModPath::from(["b"]);
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        env.deftype(
            &a_scope,
            "T",
            triomphe::Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::I64.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        env.deftype(
            &b_scope,
            "T",
            triomphe::Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::String.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let mk_imp = |scope: &ModPath| crate::env::ImportEntry {
            scope: scope.clone(),
            name: "T".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: triomphe::Arc::new(std::sync::atomic::AtomicBool::new(false)),
        };
        env.import(&root, "T", mk_imp(&a_scope), true).unwrap();
        let t_i64 = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        )));
        t_i64.seed_refs(&env);
        env.import(&root, "T", mk_imp(&b_scope), true).unwrap();
        let t_str = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        )));
        t_str.seed_refs(&env);

        assert!(!holds(&env, &t_str, &t_i64).unwrap());
        assert!(!holds(&env, &t_i64, &t_str).unwrap());
        assert!(holds(&env, &t_i64, &t_i64).unwrap());
        assert!(holds(&env, &t_str, &t_str).unwrap());
    }
}
