//! How a typedef's body meets each of its parameters: what containment
//! of one application in another asks of the two arguments there. A
//! parameter under constructors alone is covariant (`T<a> ⊇ T<b>` asks `a
//! ⊇ b`), one under a function's argument contravariant, one under a
//! writable reference or an abstract type's parameter both ways, and one
//! the body never reaches asks nothing. Two applications of one
//! definition are then compared by their arguments, in a step each,
//! where their expansions would be walked once per application they
//! reach.
//!
//! The arguments stand for the expansions only where the walk over them
//! has no choice to make: a parameter inside a union two of whose members
//! may take one value (a bare parameter, two members of one constructor)
//! is left to the walk ([`Meets::walk`]), since which member takes a
//! value decides what its cells become, and so are one passed to a
//! bounded parameter, whose bound each expansion holds, and the payload
//! of core's `ErrChain`, where a chain of a chain is that chain.

use crate::{
    Gc, GcSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        DefaultType, FnArgType, FnType, Mutability, ResolvedRef, Type, TypeRef,
        expansive::{Named, definition, holds_formal},
        fntyp::Polarity,
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ops::ControlFlow;
use triomphe::Arc;

type DefRef = std::sync::Arc<ResolvedRef>;

/// What `T<a> ⊇ T<b>` asks of `a` and `b` at one parameter: any of the
/// four questions, or the walk.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) struct Meets(u8);

impl Meets {
    /// `a ⊇ b`: a covariant position.
    const HOLDS: u8 = 1;
    /// `a ⊇ b` with the sides swapped an odd number of times: the
    /// second half of an invariant position under a function's argument.
    const HOLDS_SWAPPED: u8 = 2;
    /// `b ⊇ a`: the second half of an invariant position.
    const HELD: u8 = 4;
    /// `b ⊇ a` with the sides swapped: a contravariant position.
    const HELD_SWAPPED: u8 = 8;
    const QUESTIONS: u8 = 15;
    const WALK: u8 = 16;
    const OPAQUE: u8 = 32;

    const UNUSED: Self = Self(0);
    const COVARIANT: Self = Self(Self::HOLDS);
    const TO_OPAQUE: Self = Self(Self::WALK | Self::OPAQUE);

    /// Only the expansions tell.
    pub(crate) fn walk(self) -> bool {
        self.0 & Self::WALK != 0
    }

    /// Whether a position is known: a walked one keeps what its places
    /// ask where the scan saw them all.
    pub(crate) fn asks(self) -> bool {
        self.0 & Self::OPAQUE == 0 && self.0 & Self::QUESTIONS != 0
    }

    pub(crate) fn holds(self) -> bool {
        self.0 & Self::HOLDS != 0
    }

    pub(crate) fn held(self) -> bool {
        self.0 & Self::HELD != 0
    }

    pub(crate) fn holds_swapped(self) -> bool {
        self.0 & Self::HOLDS_SWAPPED != 0
    }

    pub(crate) fn held_swapped(self) -> bool {
        self.0 & Self::HELD_SWAPPED != 0
    }

    /// Each question `q` of `self` as question `f(q)`: a question is its
    /// bit's index, bit 0 the swap and bit 1 the direction.
    fn each(self, f: impl Fn(u8) -> u8) -> Self {
        let mut out = self.0 & (Self::WALK | Self::OPAQUE);
        for q in (0..4).filter(|q| self.0 & (1 << q) != 0) {
            out |= 1 << f(q)
        }
        Self(out)
    }

    /// Under a function's argument.
    fn argument(self) -> Self {
        self.each(|q| q ^ 3)
    }

    /// Under a position held both ways.
    fn invariant(self) -> Self {
        Self(self.0 | self.each(|q| q ^ 2).0)
    }

    /// At a parameter its definition meets as `inner`.
    fn through(self, inner: Self) -> Self {
        let mut out = (self.0 | inner.0) & (Self::WALK | Self::OPAQUE);
        for q in (0..4).filter(|q| inner.0 & (1 << q) != 0) {
            out |= self.each(|p| p ^ q).0 & Self::QUESTIONS
        }
        Self(out)
    }
}

/// The walk steps one definition's scan may take before every parameter
/// it reached is left to the walk.
const BUDGET: usize = 1 << 16;

struct Def {
    def: DefRef,
    formals: SmallVec<[ArcStr; 4]>,
    meets: SmallVec<[Meets; 4]>,
}

struct Scan<'a> {
    env: &'a Env,
    index: LPooled<AHashMap<super::TypeDefId, usize>>,
    defs: LPooled<Vec<Def>>,
    /// The definitions looked through on the way to here.
    active: LPooled<Vec<super::TypeDefId>>,
    unknown: bool,
    changed: bool,
    steps: usize,
}

impl<'a> Scan<'a> {
    fn intern(&mut self, def: &DefRef) -> usize {
        let key = def.def_key();
        if let Some(i) = self.index.get(&key) {
            return *i;
        }
        let i = self.defs.len();
        self.defs.push(Def {
            def: def.clone(),
            formals: def.params().iter().map(|(tv, _)| tv.name.clone()).collect(),
            meets: def.params().iter().map(|_| Meets::default()).collect(),
        });
        self.index.insert(key, i);
        self.changed = true;
        i
    }

    /// How `c` meets its parameters, as far as is known.
    fn meets_of(&mut self, c: &DefRef) -> SmallVec<[Meets; 4]> {
        match c.meets.get() {
            Some(m) => SmallVec::from_slice(m),
            None => {
                let i = self.intern(c);
                self.defs[i].meets.clone()
            }
        }
    }

    fn record(&mut self, d: usize, name: &ArcStr, at: Meets) {
        let Def { formals, meets, .. } = &mut self.defs[d];
        if let Some(i) = formals.iter().position(|f| f == name) {
            let joined = Meets(meets[i].0 | at.0);
            self.changed |= joined != meets[i];
            meets[i] = joined
        }
    }

    fn holds(&self, d: usize, t: &Type) -> bool {
        self.defs[d].formals.iter().any(|f| holds_formal(t, f))
    }

    /// `c`'s body over `args`, to look through; `None` where it is being
    /// looked through already.
    fn expansion(&mut self, c: &DefRef, args: &[Type]) -> Option<Type> {
        if self.active.contains(&c.def_key()) {
            return None;
        }
        let known = c.bindings(args)?;
        Some(c.typ().replace_tvars(&known))
    }

    fn walk(&mut self, d: usize, t: &Type, at: Meets) {
        self.steps += 1;
        if self.steps > BUDGET {
            return;
        }
        ensure_sufficient(|| match t {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Hole
            | Type::Bound(_) => (),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.walk(d, &b, at),
                None => self.record(d, &tv.name, at),
            },
            Type::Ref(tr) => self.apply(d, tr, at),
            Type::Set(ms) => {
                let at = match at.walk() || self.apart(d, ms) {
                    true => at,
                    false => Meets(at.0 | Meets::WALK),
                };
                for m in ms.iter() {
                    self.walk(d, m, at)
                }
            }
            Type::Fn(f) => {
                let at = match f.quantifiers.is_empty() {
                    true => at,
                    false => Meets::TO_OPAQUE,
                };
                let _ = f.try_for_each_polarized::<()>(|t, pol| {
                    let pat = match pol {
                        Polarity::Covariant => at,
                        Polarity::Contravariant => at.argument(),
                    };
                    self.walk(d, t, pat);
                    ControlFlow::Continue(())
                });
            }
            Type::ByRef(Mutability::Mut, t) => self.walk(d, t, at.invariant()),
            Type::Abstract { id: _, params } => {
                for p in params.iter() {
                    self.walk(d, p, at.invariant())
                }
            }
            Type::App(..) => t.for_each_child(&mut |c| self.walk(d, c, Meets::TO_OPAQUE)),
            Type::ByRef(Mutability::Shared, _)
            | Type::Error(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::Map(_) => t.for_each_child(&mut |c| self.walk(d, c, at)),
        })
    }

    /// An application in `d`'s body: each argument is met as the
    /// definition applied meets its parameter, and not at all where that
    /// body never reaches it. One it leaves to the walk is looked
    /// through, since the argument may be what the walk needed: `['x,
    /// null]` over a variant has two members apart.
    fn apply(&mut self, d: usize, tr: &TypeRef, at: Meets) {
        if !tr.params.iter().any(|a| self.holds(d, a)) {
            return;
        }
        let to_opaque = |scan: &mut Self| {
            tr.params.iter().for_each(|a| scan.walk(d, a, Meets::TO_OPAQUE))
        };
        let c = match definition(tr, self.env) {
            Named::Def(c) if c.params().len() == tr.params.len() => c,
            Named::Def(_) | Named::Trait => return to_opaque(self),
            Named::Unknown => {
                self.unknown = true;
                return to_opaque(self);
            }
        };
        if self.env.is_core_errchain(&c) {
            return to_opaque(self);
        }
        let inner = self.meets_of(&c);
        let passed = |scan: &Self, j: usize| scan.holds(d, &tr.params[j]);
        let bounded =
            (0..inner.len()).any(|j| c.params()[j].1.is_some() && passed(self, j));
        if bounded {
            return to_opaque(self);
        }
        // XCR gemini for gemini: [bug/high] `Scan::apply` discards `inner`'s direction
        // bits by passing `Meets::TO_WALK` on `at.walk()`, `bounded`,
        // `is_core_errchain`, and recursive `expansion == None` (and `Scan::walk` does
        // the same for quantified `Type::Fn` and `Type::App`). When another occurrence
        // of the parameter records `HOLDS`, `Meets::asks` still returns `true` while
        // `HELD_SWAPPED`/`HELD` is lost; `Solving::unfolded` then takes the
        // `self.deriving && m.asks()` shortcut during `bounds::instance`, constraining
        // only `'x <= i64` and fixing `'x` to `_`, so valid programs pass `--check` and
        // `--expand` and fail at runtime bind when calling returned closures. Propagate
        // `at.through(*inner)` when `at.walk()` holds (and where `inner` is known), and
        // add an explicit opaque bit on `Meets` whenever a position's polarity cannot
        // be determined so `Meets::asks` returns `false` and `Solving::unfolded`
        // unfolds instead. probe:
        // design/review-2026-12-12/repro/t-settle-variance-walk-polarity.gx
        // (t-settle-04)
        // 2026-12-13 gemini: Added Meets::OPAQUE bit and propagated at.through(*m)
        // under at.walk() in variance::Scan; pinned in
        // lang::cr_types::variance_walk_preserves_contravariant_polarity_in_union
        if at.walk() {
            let reached =
                tr.params.iter().zip(inner.iter()).filter(|(_, m)| **m != Meets::UNUSED);
            return reached.for_each(|(a, m)| self.walk(d, a, at.through(*m)));
        }
        if (0..inner.len()).any(|j| inner[j].walk() && passed(self, j)) {
            return match self.expansion(&c, &tr.params) {
                None => to_opaque(self),
                Some(body) => {
                    self.active.push(c.def_key());
                    self.walk(d, &body, at);
                    self.active.pop();
                }
            };
        }
        for (arg, inner) in tr.params.iter().zip(inner.iter()) {
            self.walk(d, arg, at.through(*inner))
        }
    }

    /// Whether no value is taken by two members of the union `ms`, one of
    /// them holding a parameter of `d`: then each member of one
    /// application is met by the same member of the other and no other.
    fn apart(&mut self, d: usize, ms: &[Type]) -> bool {
        let mut heads: SmallVec<[(Type, bool); 8]> = SmallVec::new();
        for m in ms {
            if !self.heads(d, m, &mut heads) {
                return false;
            }
        }
        if !heads.iter().any(|(_, holds)| *holds) {
            return true;
        }
        heads.iter().enumerate().all(|(i, (a, holds_a))| {
            heads[i + 1..]
                .iter()
                .all(|(b, holds_b)| !(*holds_a || *holds_b) || !share(a, b))
        })
    }

    /// The members `m` stands for in a union, each with whether it holds
    /// a parameter of `d`: a name is its body's members. False where one
    /// is not known.
    fn heads(
        &mut self,
        d: usize,
        m: &Type,
        out: &mut SmallVec<[(Type, bool); 8]>,
    ) -> bool {
        self.steps += 1;
        if self.steps > BUDGET {
            return false;
        }
        ensure_sufficient(|| match m {
            Type::Set(ms) => ms.iter().all(|m| self.heads(d, m, out)),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.heads(d, &b, out),
                None => false,
            },
            Type::Ref(tr) => {
                let c = match definition(tr, self.env) {
                    Named::Def(c) => c,
                    Named::Trait => return false,
                    Named::Unknown => {
                        self.unknown = true;
                        return false;
                    }
                };
                let holds = tr.params.iter().any(|a| self.holds(d, a));
                match c.typ() {
                    Type::Set(_) | Type::Ref(_) | Type::TVar(_) => {
                        let Some(body) = self.expansion(&c, &tr.params) else {
                            return false;
                        };
                        self.active.push(c.def_key());
                        let known = self.heads(d, &body, out);
                        self.active.pop();
                        known
                    }
                    body => {
                        out.push((body.clone(), holds));
                        true
                    }
                }
            }
            m => {
                out.push((m.clone(), self.holds(d, m)));
                true
            }
        })
    }
}

/// Whether one value may be of both `a` and `b`, union members that are
/// neither unions, names nor variables, by their outermost constructors.
fn share(a: &Type, b: &Type) -> bool {
    let bit = |t: &Type| match t {
        Type::Array(_) => Some(Typ::Array),
        Type::Map(_) => Some(Typ::Map),
        Type::Error(_) => Some(Typ::Error),
        _ => None,
    };
    match (a, b) {
        (Type::Bottom, _) | (_, Type::Bottom) => false,
        (Type::Any | Type::Hole | Type::Bound(_) | Type::App(..), _)
        | (_, Type::Any | Type::Hole | Type::Bound(_) | Type::App(..)) => true,
        (Type::Primitive(p), Type::Primitive(q)) => p.intersects(*q),
        (Type::Primitive(p), t) | (t, Type::Primitive(p)) => {
            bit(t).is_some_and(|b| p.contains(b))
        }
        (a, b) => a.shares_constructor(b),
    }
}

/// How `def`'s body meets each of its parameters; `None` while a name it
/// reaches is not defined. Kept by the definition, and by each one its
/// scan reached.
pub(crate) fn meets(env: &Env, def: &DefRef) -> Option<Arc<[Meets]>> {
    if let Some(m) = def.meets.get() {
        return Some(m.clone());
    }
    let mut scan = Scan {
        env,
        index: LPooled::take(),
        defs: LPooled::take(),
        active: LPooled::take(),
        unknown: false,
        changed: false,
        steps: 0,
    };
    scan.intern(def);
    while scan.changed && scan.steps <= BUDGET {
        scan.changed = false;
        let mut d = 0;
        while d < scan.defs.len() {
            let Def { def, .. } = &scan.defs[d];
            let (body, at) = match env.is_core_errchain(def) {
                true => (def.typ().clone(), Meets::TO_OPAQUE),
                false => (def.typ().clone(), Meets::COVARIANT),
            };
            scan.walk(d, &body, at);
            d += 1;
        }
    }
    if scan.unknown {
        return None;
    }
    if scan.steps > BUDGET {
        let all = Arc::from_iter(def.params().iter().map(|_| Meets::TO_OPAQUE));
        return Some(def.meets.get_or_init(|| all).clone());
    }
    for d in scan.defs.iter() {
        let _ = d.def.meets.set(Arc::from_iter(d.meets.iter().copied()));
    }
    def.meets.get().cloned()
}

/// Whether `t` meets each variable `formals` names covariantly or not at
/// all, so that `t` with wider types put for them holds `t` with the
/// narrower ones. False where it cannot tell: a name not defined, an
/// application of an unknown variance, a definition met again while
/// looked through.
pub(crate) fn covariant_in(env: &Env, t: &Type, formals: &[ArcStr]) -> bool {
    struct Co<'a> {
        env: &'a Env,
        formals: &'a [ArcStr],
        active: LPooled<Vec<super::TypeDefId>>,
        steps: usize,
    }
    impl Co<'_> {
        fn holds(&self, t: &Type) -> bool {
            self.formals.iter().any(|f| holds_formal(t, f))
        }

        fn walk(&mut self, t: &Type, at: Meets) -> bool {
            self.steps += 1;
            if self.steps > BUDGET {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Bottom
                | Type::Any
                | Type::Primitive(_)
                | Type::Hole
                | Type::Bound(_) => true,
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.walk(&b, at),
                    None => !self.formals.contains(&tv.name) || at.0 & !Meets::HOLDS == 0,
                },
                Type::Ref(tr) => self.apply(tr, at),
                Type::Fn(f) => f
                    .try_for_each_polarized(|t, pol| {
                        let pat = match pol {
                            Polarity::Covariant => at,
                            Polarity::Contravariant => at.argument(),
                        };
                        match self.walk(t, pat) {
                            true => ControlFlow::Continue(()),
                            false => ControlFlow::Break(()),
                        }
                    })
                    .is_continue(),
                Type::ByRef(Mutability::Mut, t) => self.walk(t, at.invariant()),
                Type::Abstract { params, .. } => {
                    params.iter().all(|p| self.walk(p, at.invariant()))
                }
                Type::App(..) => !self.holds(t),
                Type::ByRef(Mutability::Shared, _)
                | Type::Error(_)
                | Type::Array(_)
                | Type::List(_)
                | Type::Tuple(_)
                | Type::Struct(_)
                | Type::Variant(..)
                | Type::Map(_)
                | Type::Set(_) => {
                    let mut co = true;
                    t.for_each_child(&mut |c| co = co && self.walk(c, at));
                    co
                }
            })
        }

        fn apply(&mut self, tr: &TypeRef, at: Meets) -> bool {
            if !tr.params.iter().any(|a| self.holds(a)) {
                return true;
            }
            let Named::Def(c) = definition(tr, self.env) else { return false };
            let Some(inner) = meets(self.env, &c) else { return false };
            if inner.len() != tr.params.len() {
                return false;
            }
            if !inner.iter().zip(tr.params.iter()).any(|(m, a)| m.walk() && self.holds(a))
            {
                return tr
                    .params
                    .iter()
                    .zip(inner.iter())
                    .all(|(a, m)| *m == Meets::UNUSED || self.walk(a, at.through(*m)));
            }
            if self.active.contains(&c.def_key()) {
                return false;
            }
            let Some(known) = c.bindings(&tr.params) else { return false };
            let body = c.typ().replace_tvars(&known);
            self.active.push(c.def_key());
            let co = self.walk(&body, at);
            self.active.pop();
            co
        }
    }
    let mut co = Co { env, formals, active: LPooled::take(), steps: 0 };
    co.walk(t, Meets::COVARIANT)
}

/// `t` as one type that holds it whatever the variables `at` names stand
/// for, each within its type there: a variable `t` reads is that type, one
/// a value is given to (a function's argument) is ⊥, a writable reference
/// over one is read-only, and a part no one type holds at every instance
/// (an abstract type's parameter, a definition met again) is `Any`.
pub(crate) fn held_at_every(env: &Env, t: &Type, at: &AHashMap<ArcStr, Type>) -> Type {
    struct View<'a> {
        env: &'a Env,
        at: &'a AHashMap<ArcStr, Type>,
        active: LPooled<Vec<super::TypeDefId>>,
        steps: usize,
    }
    fn all(above: bool) -> Type {
        match above {
            true => Type::Any,
            false => Type::Bottom,
        }
    }
    impl View<'_> {
        fn holds(&self, t: &Type) -> bool {
            self.at.keys().any(|f| holds_formal(t, f))
        }

        /// A type that holds `t` at every instance where `above`, else
        /// one that `t` holds at every instance.
        fn of(&mut self, t: &Type, above: bool) -> Type {
            if !self.holds(t) {
                return t.clone();
            }
            self.steps += 1;
            if self.steps > BUDGET {
                return all(above);
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match (tv.binding(), self.at.get(&tv.name)) {
                    (Some(b), _) => self.of(&b, above),
                    (None, Some(w)) if above => w.clone(),
                    (None, Some(_)) => Type::Bottom,
                    (None, None) => t.clone(),
                },
                Type::Fn(f) => self.function(f, above),
                Type::ByRef(Mutability::Mut, _) if !above => Type::Bottom,
                Type::ByRef(_, x) => {
                    Type::ByRef(Mutability::Shared, Gc::new(self.of(x, above)))
                }
                Type::Ref(tr) => self.named(tr, above),
                Type::Abstract { .. } | Type::App(..) => all(above),
                t => {
                    let part = t.cow_children(&mut |c| Some(self.of(c, above)));
                    part.unwrap_or_else(|| t.clone())
                }
            })
        }

        fn function(&mut self, f: &FnType, above: bool) -> Type {
            // a default's type goes out of the function as its parameter's
            // comes in: one over a variable is held both ways
            let both_ways = |a: &FnArgType| match a.kind.default() {
                Some(DefaultType::Of(d)) => self.holds(d) || self.holds(&a.typ),
                Some(DefaultType::Param) => self.holds(&a.typ),
                Some(DefaultType::Each) | None => false,
            };
            if !f.quantifiers.is_empty() || f.args.iter().any(both_ways) {
                return all(above);
            }
            let args = f.args.iter().map(|a| FnArgType {
                kind: a.kind.clone(),
                typ: self.of(&a.typ, !above),
            });
            let args = GcSlice::from_iter(args.collect::<SmallVec<[FnArgType; 4]>>());
            Type::Fn(Gc::new(FnType {
                args,
                vargs: f.vargs.as_ref().map(|t| self.of(t, !above)),
                rtype: self.of(&f.rtype, above),
                throws: self.of(&f.throws, above),
                explicit_throws: f.explicit_throws,
                quantifiers: f.quantifiers.clone(),
                lambda_ids: f.lambda_ids.clone(),
            }))
        }

        fn named(&mut self, tr: &TypeRef, above: bool) -> Type {
            let Named::Def(c) = definition(tr, self.env) else { return all(above) };
            let Some(inner) = meets(self.env, &c) else { return all(above) };
            if inner.len() != tr.params.len() {
                return all(above);
            }
            // a definition that only reads a parameter keeps its name
            let read = |m: &Meets| *m == Meets::UNUSED || *m == Meets::COVARIANT;
            if tr.params.iter().zip(inner.iter()).all(|(a, m)| read(m) || !self.holds(a))
            {
                let params = tr.params.iter().map(|a| self.of(a, above));
                let params = GcSlice::from_iter(params.collect::<SmallVec<[Type; 4]>>());
                return Type::Ref(Gc::new(tr.with_params(params)));
            }
            let Some(known) = c.bindings(&tr.params) else { return all(above) };
            if self.active.contains(&c.def_key()) {
                return all(above);
            }
            let body = c.typ().replace_tvars(&known);
            self.active.push(c.def_key());
            let t = self.of(&body, above);
            self.active.pop();
            t
        }
    }
    View { env, at, active: LPooled::take(), steps: 0 }.of(t, true)
}

/// Whether `sub`'s body structurally embeds into `sup`'s body when `sub`'s
/// recursive self-references map to `sup` and each positional parameter `i`
/// maps to `sup`'s parameter `i` — either identically or as a disjoint-head
/// subset of `sup`'s top-level union (so no extra member of `sup` can overlap
/// any member of `sub`). Neither definition may carry parameter bounds.
pub(crate) fn bodies_embed(env: &Env, sub: &ResolvedRef, sup: &ResolvedRef) -> bool {
    const EMBED_BUDGET: usize = 4096;
    let sub_params = sub.params();
    let sup_params = sup.params();
    if sub_params.len() != sup_params.len()
        || sub_params.iter().any(|(_, b)| b.is_some())
        || sup_params.iter().any(|(_, b)| b.is_some())
    {
        return false;
    }
    struct Cmp<'a> {
        env: &'a Env,
        sub_key: super::TypeDefId,
        sup_key: super::TypeDefId,
        sub_formals: SmallVec<[&'a ArcStr; 8]>,
        sup_formals: SmallVec<[&'a ArcStr; 8]>,
        strict_subset: bool,
        steps: usize,
    }
    impl Cmp<'_> {
        fn same_arg_kind(
            &mut self,
            a: &super::FnArgKind,
            b: &super::FnArgKind,
            at: Meets,
        ) -> bool {
            use super::FnArgKind;
            match (a, b) {
                (FnArgKind::Positional { .. }, FnArgKind::Positional { .. }) => true,
                (
                    FnArgKind::Labeled { name: na, default: da },
                    FnArgKind::Labeled { name: nb, default: db },
                ) => {
                    na == nb
                        && match (da, db) {
                            (None, None)
                            | (Some(DefaultType::Param), Some(DefaultType::Param))
                            | (Some(DefaultType::Each), Some(DefaultType::Each)) => true,
                            (Some(DefaultType::Of(ta)), Some(DefaultType::Of(tb))) => {
                                self.same(ta, tb, at)
                            }
                            _ => false,
                        }
                }
                _ => false,
            }
        }

        fn same(&mut self, a: &Type, b: &Type, at: Meets) -> bool {
            self.steps += 1;
            if self.steps > EMBED_BUDGET {
                return false;
            }
            ensure_sufficient(|| match (a, b) {
                (Type::TVar(ta), Type::TVar(tb)) => {
                    match (ta.binding(), tb.binding()) {
                        (Some(ba), Some(bb)) => return self.same(&ba, &bb, at),
                        (Some(ba), None) => return self.same(&ba, b, at),
                        (None, Some(bb)) => return self.same(a, &bb, at),
                        (None, None) => (),
                    }
                    let ia = self.sub_formals.iter().position(|n| **n == ta.name);
                    let ib = self.sup_formals.iter().position(|n| **n == tb.name);
                    match (ia, ib) {
                        (Some(ia), Some(ib)) => ia == ib,
                        (None, None) => ta.same_cell(tb),
                        _ => false,
                    }
                }
                (Type::TVar(ta), _) => {
                    ta.binding().is_some_and(|ba| self.same(&ba, b, at))
                }
                (_, Type::TVar(tb)) => {
                    tb.binding().is_some_and(|bb| self.same(a, &bb, at))
                }
                (Type::Ref(ra), Type::Ref(rb)) => {
                    if ra.params.len() != rb.params.len() {
                        return false;
                    }
                    let (Some(da), Some(db)) =
                        (ra.resolve_peek(self.env), rb.resolve_peek(self.env))
                    else {
                        return false;
                    };
                    let ka = da.def_key();
                    let kb = db.def_key();
                    let self_pair = ka == self.sub_key && kb == self.sup_key;
                    if ka != kb && !self_pair {
                        return false;
                    }
                    if self_pair && self.strict_subset && (at.0 & !Meets::HOLDS != 0) {
                        return false;
                    }
                    let inner =
                        meets(self.env, &da).filter(|ms| ms.len() == ra.params.len());
                    ra.params.iter().zip(rb.params.iter()).enumerate().all(
                        |(i, (pa, pb))| {
                            let pat = match inner.as_ref().map(|ms| ms[i]) {
                                Some(m) if !m.walk() && m != Meets::UNUSED => {
                                    at.through(m)
                                }
                                _ => Meets::TO_OPAQUE,
                            };
                            self.same(pa, pb, pat)
                        },
                    )
                }
                (Type::Primitive(pa), Type::Primitive(pb)) => pa == pb,
                (Type::Any, Type::Any)
                | (Type::Bottom, Type::Bottom)
                | (Type::Hole, Type::Hole) => true,
                (Type::Bound(ba), Type::Bound(bb)) => ba == bb,
                (Type::Array(ea), Type::Array(eb))
                | (Type::List(ea), Type::List(eb))
                | (Type::Error(ea), Type::Error(eb)) => self.same(ea, eb, at),
                (Type::ByRef(ma, ea), Type::ByRef(mb, eb)) => {
                    let pat = match ma {
                        Mutability::Mut => at.invariant(),
                        Mutability::Shared => at,
                    };
                    ma == mb && self.same(ea, eb, pat)
                }
                (Type::Tuple(as_), Type::Tuple(bs_)) => {
                    as_.len() == bs_.len()
                        && as_.iter().zip(bs_.iter()).all(|(x, y)| self.same(x, y, at))
                }
                (Type::Struct(as_), Type::Struct(bs_)) => {
                    as_.len() == bs_.len()
                        && as_.iter().zip(bs_.iter()).all(|((na, ta, _), (nb, tb, _))| {
                            na == nb && self.same(ta, tb, at)
                        })
                }
                (Type::Variant(ta, as_, _), Type::Variant(tb, bs_, _)) => {
                    ta == tb
                        && as_.len() == bs_.len()
                        && as_.iter().zip(bs_.iter()).all(|(x, y)| self.same(x, y, at))
                }
                (Type::Map(ma), Type::Map(mb)) => {
                    self.same(&ma.key, &mb.key, at) && self.same(&ma.value, &mb.value, at)
                }
                (
                    Type::Abstract { id: ia, params: pa },
                    Type::Abstract { id: ib, params: pb },
                ) => {
                    let pat = at.invariant();
                    ia == ib
                        && pa.len() == pb.len()
                        && pa.iter().zip(pb.iter()).all(|(x, y)| self.same(x, y, pat))
                }
                (Type::Fn(fa), Type::Fn(fb)) => {
                    let arg_at = at.argument();
                    fa.quantifiers.is_empty()
                        && fb.quantifiers.is_empty()
                        && fa.args.len() == fb.args.len()
                        && fa.args.iter().zip(fb.args.iter()).all(|(aa, ab)| {
                            let pat = match aa.kind.default() {
                                Some(DefaultType::Param) => at.invariant(),
                                _ => arg_at,
                            };
                            self.same_arg_kind(&aa.kind, &ab.kind, at)
                                && self.same(&aa.typ, &ab.typ, pat)
                        })
                        && match (&fa.vargs, &fb.vargs) {
                            (None, None) => true,
                            (Some(va), Some(vb)) => self.same(va, vb, arg_at),
                            _ => false,
                        }
                        && self.same(&fa.rtype, &fb.rtype, at)
                        && self.same(&fa.throws, &fb.throws, at)
                }
                (Type::Set(as_), Type::Set(bs_)) => {
                    if as_.len() != bs_.len() {
                        return false;
                    }
                    let mut used: SmallVec<[bool; 8]> =
                        smallvec::smallvec![false; bs_.len()];
                    as_.iter().all(|a| {
                        let Some(j) = bs_
                            .iter()
                            .enumerate()
                            .position(|(j, b)| !used[j] && self.same(a, b, at))
                        else {
                            return false;
                        };
                        used[j] = true;
                        true
                    })
                }
                (Type::App(ca, aa), Type::App(cb, ab)) => {
                    self.same(ca, cb, Meets::TO_OPAQUE)
                        && self.same(aa, ab, Meets::TO_OPAQUE)
                }
                _ => false,
            })
        }
    }

    fn disjoint_member(a: &Type, b: &Type) -> bool {
        !matches!(a, Type::TVar(_) | Type::Ref(_) | Type::Set(_))
            && !matches!(b, Type::TVar(_) | Type::Ref(_) | Type::Set(_))
            && !share(a, b)
    }

    let mut cmp = Cmp {
        env,
        sub_key: sub.def_key(),
        sup_key: sup.def_key(),
        sub_formals: sub_params.iter().map(|(tv, _)| &tv.name).collect(),
        sup_formals: sup_params.iter().map(|(tv, _)| &tv.name).collect(),
        strict_subset: false,
        steps: 0,
    };
    if cmp.same(sub.typ(), sup.typ(), Meets::COVARIANT) {
        return true;
    }
    let Type::Set(sup_ms) = sup.typ() else { return false };
    let sub_ms = match sub.typ() {
        Type::Set(ms) => &ms[..],
        t => std::slice::from_ref(t),
    };
    if sub_ms.len() >= sup_ms.len() {
        return false;
    }
    cmp.strict_subset = true;
    cmp.steps = 0;
    let mut matched: SmallVec<[bool; 8]> = smallvec::smallvec![false; sup_ms.len()];
    for sm in sub_ms {
        let Some(j) = sup_ms
            .iter()
            .enumerate()
            .position(|(j, dm)| !matched[j] && cmp.same(sm, dm, Meets::COVARIANT))
        else {
            return false;
        };
        matched[j] = true;
    }
    sup_ms
        .iter()
        .enumerate()
        .filter(|(j, _)| !matched[*j])
        .all(|(_, extra)| sub_ms.iter().all(|sm| disjoint_member(sm, extra)))
}

#[cfg(test)]
mod test {
    use super::{Meets, bodies_embed, covariant_in, held_at_every, meets};
    use crate::{env::Env, typ::Type};
    use arcstr::ArcStr;

    fn of(defs: &[(&str, &str)], name: &str) -> Vec<Meets> {
        let (env, t) = Env::typed_at_root(defs, name).expect("defined");
        let Type::Ref(tr) = &t else { panic!("{name} is no name") };
        let def = tr.resolve_peek(&env).expect("resolved");
        meets(&env, &def).expect("known").to_vec()
    }

    const CO: Meets = Meets::COVARIANT;
    const CONTRA: Meets = Meets(Meets::HELD_SWAPPED);
    const UNUSED: Meets = Meets::UNUSED;

    #[test]
    fn a_parameter_is_met_as_its_positions_are() {
        let one = |body: &str| of(&[("T<'a>", body)], "T<i64>")[0];
        assert_eq!(one("[`Leaf('a), `Node(Array<T<'a>>)]"), CO);
        assert_eq!(one("{v: 'a, next: [T<'a>, null]}"), CO);
        assert_eq!(one("[`Nil, `Cons(fn(x: 'a) -> i64, T<'a>)]"), CONTRA);
        assert_eq!(one("fn(k: fn(x: 'a) -> i64) -> i64"), CO);
        assert_eq!(one("[`N, `C(T<'a>)]"), UNUSED);
        assert_eq!(
            one("(fn(x: 'a) -> i64, 'a)"),
            Meets(Meets::HOLDS | Meets::HELD_SWAPPED)
        );
        assert_eq!(one("&mut 'a"), Meets(Meets::HOLDS | Meets::HELD));
        assert_eq!(
            one("fn(r: &mut 'a) -> i64"),
            Meets(Meets::HELD_SWAPPED | Meets::HOLDS_SWAPPED)
        );
        assert_eq!(one("Map<'a, Array<'a>>"), CO);
    }

    // What every instance's payload fits: a parameter read at its type, a
    // writable reference over one read-only, a function's parameter over
    // one ⊥, a part inside an abstract type `Any`; a definition that
    // only reads its parameter keeps its name.
    #[test]
    fn a_type_held_at_every_instance() {
        let defs = [
            ("G<'t>", "fn(x: i64) -> 't"),
            ("F<'t>", "fn(x: 't) -> i64"),
            ("B<'t>", "Abstract<'t>"),
            ("R<'t>", "[`N, `C(&mut 't, R<'t>)]"),
        ];
        let view = |body: &str| {
            let (env, t) = Env::typed_at_root(&defs, body).expect("defined");
            let at = [(ArcStr::from("a"), Type::Any)].into_iter().collect();
            held_at_every(&env, &t, &at).to_string()
        };
        assert_eq!(view("(i64, 'a)"), "(i64, Any)");
        assert_eq!(view("&mut 'a"), "&Any");
        assert_eq!(view("&mut i64"), "&mut i64");
        assert_eq!(view("(G<'a>, &'a)"), "(G<Any>, &Any)");
        assert_eq!(view("F<'a>"), "fn(x: _) -> i64");
        assert_eq!(
            view("fn(k: fn(x: 'a) -> i64) -> Array<'a>"),
            "fn(k: fn(x: Any) -> i64) -> Array<Any>"
        );
        assert_eq!(view("fn(r: &mut 'a) -> i64"), "fn(r: _) -> i64");
        assert_eq!(view("{b: B<'a>, n: i64}"), "{ b: Any, n: i64 }");
        assert_eq!(view("R<'a>"), "[`C(&Any, Any), `N]");
    }

    #[test]
    fn a_union_with_a_choice_is_left_to_the_walk() {
        let one = |body: &str| of(&[("T<'a>", body)], "T<i64>")[0];
        assert!(one("['a, null]").walk());
        assert!(one("[Array<'a>, Array<i64>]").walk());
        assert_eq!(one("[`A('a), `A('a, i64)]"), CO);
        assert!(one("[`A('a), `B(['a, null])]").walk());
        assert_eq!(one("[('a, i64), ('a, i64, i64), i64]"), CO);
        assert_eq!(one("[{a: 'a}, {b: 'a}]"), CO);
        assert_eq!(one("[Array<i64>, array, `A('a)]"), CO);
    }

    #[test]
    fn a_parameter_only_the_recursion_passes_on_is_unused() {
        let defs = [(
            "D<'a0, 'a1, 'a2>",
            "[Error<D<'a1, 'a2, 'a0>>, Error<D<'a1, 'a0, 'a2>>, `Y(D<'a1, 'a2, 'a0>)]",
        )];
        assert_eq!(of(&defs, "D<i64, i64, i64>"), [UNUSED; 3]);
        let defs = [("D<'a0, 'a1>", "[Error<D<'a1, 'a0>>, Error<D<'a0, 'a0>>, `P('a0)]")];
        let d = of(&defs, "D<i64, i64>");
        assert!(d[0].walk() && d[1].walk());
        let defs = [("D<'a0, 'a1>", "[Error<D<'a0, 'a1>>, Error<D<'a0, 'a0>>, `P('a0)]")];
        let d = of(&defs, "D<i64, i64>");
        assert!(d[0].walk());
        assert_eq!(d[1], UNUSED);
    }

    #[test]
    fn a_permuting_recursion_meets_every_parameter() {
        let defs = [(
            "D<'a0, 'a1, 'a2>",
            "[`N, `X(fn(x: 'a0) -> i64, D<'a1, 'a0, 'a2>), `Y(D<'a1, 'a2, 'a0>)]",
        )];
        assert_eq!(of(&defs, "D<i64, i64, i64>"), [CONTRA; 3]);
        let defs = [("D<'a0, 'a1>", "[`R(D<'a1, 'a0>), `U('a0)]")];
        assert_eq!(of(&defs, "D<i64, i64>"), [CO; 2]);
    }

    #[test]
    fn an_application_is_met_through_its_definition() {
        let defs = [
            ("T<'p>", "[`Nil, `Cons(fn(x: 'p) -> i64, T<'p>)]"),
            ("W<'p>", "(T<'p>, fn(k: T<'p>) -> i64)"),
        ];
        assert_eq!(of(&defs, "W<i64>"), [Meets(Meets::HELD_SWAPPED | Meets::HOLDS)]);
        let defs = [
            ("A<'p>", "[`Nil, `A(fn(x: 'p) -> i64, B<'p>)]"),
            ("B<'p>", "[`Nil, `B(A<'p>)]"),
        ];
        assert_eq!(of(&defs, "B<i64>"), [CONTRA]);
        assert_eq!(of(&defs, "A<i64>"), [CONTRA]);
    }

    #[test]
    fn an_alias_left_to_the_walk_is_looked_through() {
        let defs = [("O<'t>", "['t, null]"), ("W<'a>", "{v: 'a, next: O<W<'a>>}")];
        assert_eq!(of(&defs, "W<i64>"), [CO]);
        assert!(of(&defs, "O<i64>")[0].walk());
        let defs = [("O<'t>", "['t, null]"), ("W<'a>", "{v: O<'a>, next: O<W<'a>>}")];
        assert!(of(&defs, "W<i64>")[0].walk());
        let defs = [("O<'t>", "['t, null]"), ("L<'a>", "[`Cons('a, L<'a>), O<i64>]")];
        assert_eq!(of(&defs, "L<i64>"), [CO]);
        let defs =
            [("O<'t>", "['t, null]"), ("L<'a>", "[`Cons('a, L<'a>), O<`Cons(i64, 'a)>]")];
        assert!(of(&defs, "L<i64>")[0].walk());
    }

    #[test]
    fn a_body_is_covariant_where_each_parameter_is() {
        let co = |defs: &[(&str, &str)]| {
            let (env, t) = Env::typed_at_root(defs, "T<i64>").expect("defined");
            let Type::Ref(tr) = &t else { panic!("T is no name") };
            let def = tr.resolve_peek(&env).expect("resolved");
            let formals: Vec<arcstr::ArcStr> =
                def.params().iter().map(|(tv, _)| tv.name.clone()).collect();
            covariant_in(&env, def.typ(), &formals)
        };
        assert!(co(&[("T<'a>", "&'a")]));
        assert!(co(&[("T<'a>", "fn(k: fn(x: 'a) -> i64) -> 'a")]));
        assert!(co(&[("T<'a>", "[`N, `C('a, T<'a>)]")]));
        assert!(co(&[("O<'t>", "['t, null]"), ("T<'a>", "O<Array<'a>>")]));
        assert!(co(&[("T<'a>", "(i64, fn(x: i64) -> 'a)")]));
        assert!(!co(&[("T<'a>", "&mut 'a")]));
        assert!(!co(&[("T<'a>", "{v: i64, g: fn(x: 'a) -> i64}")]));
        assert!(!co(&[("F<'t>", "fn(x: 't) -> i64"), ("T<'a>", "[F<'a>, null]")]));
        assert!(!co(&[("O<'t>", "['t, null]"), ("T<'a>", "O<&mut 'a>")]));
        assert!(!co(&[("T<'a>", "[`N, `C(fn(x: 'a) -> i64, T<'a>)]")]));
        assert!(!co(&[("V<'a>", "Abstract<'a>"), ("T<'a>", "V<'a>")]));
    }

    #[test]
    fn bodies_embed_handles_equal_and_disjoint_subset_bodies() {
        let embeds = |defs: &[(&str, &str)], sub: &str, sup: &str| {
            let pair = format!("({sub}, {sup})");
            let (env, t) = Env::typed_at_root(defs, &pair).expect("pair");
            let Type::Tuple(ts) = &t else { panic!("tuple") };
            let (Type::Ref(ra), Type::Ref(rb)) = (&ts[0], &ts[1]) else { panic!("refs") };
            let da = ra.resolve_peek(&env).expect("da");
            let db = rb.resolve_peek(&env).expect("db");
            bodies_embed(&env, &da, &db)
        };
        let same = [
            ("F<'a0, 'a1>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0>)]"),
            ("D<'b0, 'b1>", "[`N, `X(fn(x: 'b0) -> i64, D<'b1, 'b0>)]"),
        ];
        assert!(embeds(&same, "F<i64, i64>", "D<i64, i64>"));
        assert!(embeds(&same, "D<i64, i64>", "F<i64, i64>"));
        let wider = [
            ("F<'a0, 'a1>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0>)]"),
            ("D<'b0, 'b1>", "[`N, `Z, `X(fn(x: 'b0) -> i64, D<'b1, 'b0>)]"),
        ];
        assert!(embeds(&wider, "F<i64, i64>", "D<i64, i64>"));
        assert!(!embeds(&wider, "D<i64, i64>", "F<i64, i64>"));
        // Overlapping extra tag in sup must NOT embed (would miss alternative match).
        let overlap = [("F<'a>", "[`A('a)]"), ("D<'b>", "[`A('b), `A(i64)]")];
        assert!(!embeds(&overlap, "F<i64>", "D<string>"));
        let divergent = [
            ("F<'a0, 'a1, 'a2>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0, 'a2>)]"),
            ("D<'b0, 'b1, 'b2>", "[`N, `X(fn(x: 'b0) -> i64, D<'b2, 'b1, 'b0>)]"),
        ];
        assert!(!embeds(&divergent, "F<i64, i64, i64>", "D<i64, i64, i64>"));
        let contra_same = [
            ("F<'a>", "[`N, `C(fn(x: F<'a>) -> i64)]"),
            ("D<'b>", "[`N, `C(fn(x: D<'b>) -> i64)]"),
        ];
        assert!(embeds(&contra_same, "F<i64>", "D<i64>"));
        let contra_wider = [
            ("F<'a>", "[`N, `C(fn(x: F<'a>) -> i64)]"),
            ("D<'b>", "[`N, `Z, `C(fn(x: D<'b>) -> i64)]"),
        ];
        assert!(!embeds(&contra_wider, "F<i64>", "D<i64>"));
        let mut_wider =
            [("F<'a>", "[`N, `C(&mut F<'a>)]"), ("D<'b>", "[`N, `Z, `C(&mut D<'b>)]")];
        assert!(!embeds(&mut_wider, "F<i64>", "D<i64>"));
        let neg_wider = [
            ("Neg<'t>", "fn(x: 't) -> i64"),
            ("F<'a>", "[`N, `C(Neg<F<'a>>)]"),
            ("D<'b>", "[`N, `Z, `C(Neg<D<'b>>)]"),
        ];
        assert!(!embeds(&neg_wider, "F<i64>", "D<i64>"));
        let abs_wider = [
            ("V<'t>", "Abstract<'t>"),
            ("F<'a>", "[`N, `C(V<F<'a>>)]"),
            ("D<'b>", "[`N, `Z, `C(V<D<'b>>)]"),
        ];
        assert!(!embeds(&abs_wider, "F<i64>", "D<i64>"));
        let double_neg_wider = [
            ("F<'a>", "[`N, `C(fn(k: fn(x: F<'a>) -> i64) -> i64)]"),
            ("D<'b>", "[`N, `Z, `C(fn(k: fn(x: D<'b>) -> i64) -> i64)]"),
        ];
        assert!(embeds(&double_neg_wider, "F<i64>", "D<i64>"));
    }

    #[test]
    fn fn_labeled_defaults_record_covariant_and_invariant_variance() {
        let co = |defs: &[(&str, &str)]| {
            let (env, t) = Env::typed_at_root(defs, "T<i64>").expect("defined");
            let Type::Ref(tr) = &t else { panic!("T is no name") };
            let def = tr.resolve_peek(&env).expect("resolved");
            let formals: Vec<arcstr::ArcStr> =
                def.params().iter().map(|(tv, _)| tv.name.clone()).collect();
            covariant_in(&env, def.typ(), &formals)
        };
        let inv = Meets(Meets::HOLDS | Meets::HELD_SWAPPED);
        // Optional label with implicit `DefaultType::Param` is invariant.
        assert_eq!(of(&[("F<'a>", "fn(?#x: 'a) -> i64")], "F<i64>"), [inv]);
        assert!(!co(&[("T<'a>", "fn(?#x: 'a) -> i64")]));
        // Optional label with explicit `DefaultType::Of` is covariant in the
        // default and contravariant in the parameter.
        assert_eq!(
            of(&[("G<'a>", "fn(?#x: [i64, string] = 'a) -> i64")], "G<i64>"),
            [CO]
        );
        assert!(co(&[("T<'a>", "fn(?#x: [i64, string] = 'a) -> i64")]));
        assert_eq!(
            of(
                &[("H<'a>", "fn(?#x: [i64, string] = fn(y: 'a) -> i64) -> i64")],
                "H<i64>"
            ),
            [CONTRA]
        );
        assert!(!co(&[("T<'a>", "fn(?#x: [i64, string] = fn(y: 'a) -> i64) -> i64")]));
        assert_eq!(
            of(&[("K<'a, 'b>", "fn(?#x: Array<'a> = 'b) -> i64")], "K<i64, i64>"),
            [CONTRA, CO]
        );
        // Nested under a contravariant argument flips the default's variance.
        assert_eq!(
            of(
                &[("N<'a>", "fn(cb: fn(?#x: [i64, string] = 'a) -> i64) -> i64")],
                "N<i64>",
            ),
            [CONTRA]
        );
        assert!(!co(&[("T<'a>", "fn(cb: fn(?#x: [i64, string] = 'a) -> i64) -> i64",)]));
    }
}
