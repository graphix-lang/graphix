#[cfg(test)]
use super::MAY_BE_ERROR_NAMES;
use super::{
    Level, RigidCheck, TVar,
    decl::{Subst, keep_quantifiers, under_quantifiers},
    order::would_cycle_tv,
    task::{CopyMemo, Fresh, once},
};
use crate::{
    Gc, GcSlice,
    env::Env,
    expr::TypeDefBody,
    stack::ensure_sufficient,
    typ::{
        Bound, NodeKey, RefKey, RigidGroupId, RigidId, RigidRef, SchemeGraph, SchemeRef,
        SchemeRemapMap, TVarsSeen, Type, TypeDefId, node_addr, setops::union_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{mem, ops::ControlFlow};
use triomphe::Arc;

pub(crate) enum OpenVar<'a> {
    TVar(&'a TVar),
    Rigid(&'a RigidRef),
    Scheme,
}

fn freshen_scheme<C>(
    sr: &SchemeRef,
    known: &mut AHashMap<usize, TVar>,
    cx: &mut C,
    mut map: impl FnMut(&Type, &mut AHashMap<usize, TVar>, &mut C) -> Option<Type>,
) -> TVar {
    let addr = sr.slot_addr();
    if let Some(existing) = known.get(&addr) {
        return if existing.name == sr.name {
            existing.clone()
        } else {
            existing.renamed(sr.name.clone())
        };
    }
    let tv = TVar::empty_named(sr.name.clone());
    known.insert(addr, tv.clone());
    let declared: SmallVec<[Type; 1]> = sr
        .declared()
        .iter()
        .map(|b| map(b, known, cx).unwrap_or_else(|| b.clone()))
        .collect();
    let upper: SmallVec<[Type; 1]> = sr
        .upper()
        .iter()
        .map(|b| map(b, known, cx).unwrap_or_else(|| b.clone()))
        .collect();
    let lower: SmallVec<[Type; 1]> = sr
        .lower()
        .iter()
        .map(|l| map(l, known, cx).unwrap_or_else(|| l.clone()))
        .collect();
    tv.with_cell(|cell| {
        let mut c = cell.write();
        c.above.set(declared, upper);
        c.lower = lower;
    });
    tv
}

// Each walk below spells out only the arms whose policy differs from
// plain recursion (chiefly whether `Ref` params are walked); the rest
// routes through `Type::try_for_each_child` / `Type::cow_children`.
impl Type {
    /// Whether `Function ⊇ self` holds as the type stands: a function
    /// type a generated call passes every argument of (no variadic, no
    /// defaulted label), through bindings and type references; an open
    /// cell is admitted, the terminal settle refuses it open.
    pub(crate) fn function_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        fn go(
            t: &Type,
            env: &Env,
            commit: bool,
            rigid: RigidCheck,
            seen: &mut SmallVec<[TypeDefId; 4]>,
        ) -> Result<bool> {
            ensure_sufficient(|| match t {
                Type::Fn(ft) => {
                    Ok(ft.vargs.is_none() && !ft.args.iter().any(|a| a.has_default()))
                }
                Type::Rigid(r) => match rigid.is_fixed(r) {
                    true => r.conjunct_implies(env, &Type::Bound(Bound::Function)),
                    false => Ok(true),
                },
                Type::Settled(s) => go(&s.typ, env, commit, rigid, seen),
                Type::Scheme(_) => Ok(true),
                Type::TVar(tv) => match tv.binding() {
                    None => Ok(true),
                    Some(b) => go(&b, env, commit, rigid, seen),
                },
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(&filled, env, commit, rigid, seen),
                    None => Ok(false),
                },
                Type::Ref(tr) => {
                    if let Some(r) = tr.resolve_peek(env) {
                        let key = r.def_key();
                        if seen.contains(&key) {
                            return Ok(false);
                        }
                        seen.push(key);
                        let res = match t.lookup_ref_with(env, commit)? {
                            Some(e) => go(&e, env, commit, rigid, seen),
                            None => Ok(false),
                        };
                        seen.pop();
                        res
                    } else {
                        match t.lookup_ref_with(env, commit)? {
                            Some(e) => go(&e, env, commit, rigid, seen),
                            None => Ok(false),
                        }
                    }
                }
                _ => Ok(false),
            })
        }
        go(self, env, commit, rigid, &mut SmallVec::new())
    }

    /// Whether `Singleton ⊇ self` holds as the type stands: one type, not
    /// a union of several, a primitive set of several included; bound
    /// cells judged by their bindings, type references by their
    /// expansions. An open cell, alone or a member of a union, is
    /// admitted: a bind of a `Singleton` cell narrows the open members of
    /// its binding ([`Self::require_singleton`]); two rigid ones are not,
    /// since they can't be made one.
    pub(crate) fn singleton_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        let mut parts = UnionParts::new(Measure::Members);
        self.union_parts(Some((env, commit)), &mut parts)?;
        if parts.known > 1 || parts.rigid_apart().is_some() {
            return Ok(false);
        }
        if rigid != RigidCheck::None {
            let singleton = Type::Bound(Bound::Singleton);
            for (i, r) in parts.rigid.iter().enumerate() {
                if !rigid.is_fixed(r) || parts.rigid[..i].iter().any(|o| o.same_rigid(r))
                {
                    continue;
                }
                if !r.conjunct_implies(env, &singleton)? {
                    return Ok(false);
                }
            }
        }
        Ok(true)
    }

    /// Whether `OneNumber ⊇ self` holds as the type stands: at most one
    /// numeric type among its members, read as [`Self::singleton_holds`]
    /// reads them. Against a fixed signature (`rigid`) a rigid open
    /// member counts as the numeric types its caller may pick
    /// ([`UnionParts::count_rigid_numbers`]).
    pub(crate) fn one_number_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        let mut parts = UnionParts::new(Measure::Numbers);
        self.union_parts(Some((env, commit)), &mut parts)?;
        if rigid != RigidCheck::None {
            parts.count_rigid_numbers(env, rigid)?
        }
        Ok(parts.known <= 1)
    }

    /// Whether a value of `self` may be an error as the type stands: a
    /// member is an `Error`, holds the primitive `error` or is `Any`.
    /// `NoError ⊇ self` is its negation; an open member may be anything
    /// its own conjuncts admit and is not counted, but against a fixed
    /// signature (`rigid`) a rigid one is its caller's pick: an error
    /// unless one of its conjuncts implies `NoError`.
    pub(crate) fn may_be_error(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        self.may_be_error_past(env, (commit, rigid), &mut LPooled::take())
    }

    /// [`Self::may_be_error`], each name expanded once a walk: one met
    /// again was found to hold no error, or the walk would have ended.
    fn may_be_error_past(
        &self,
        env: &Env,
        (commit, rigid): (bool, RigidCheck),
        named: &mut LPooled<Vec<RefKey>>,
    ) -> Result<bool> {
        ensure_sufficient(|| match self {
            Type::Error(_) | Type::Any => Ok(true),
            Type::Primitive(p) => Ok(p.contains(netidx_value::Typ::Error)),
            Type::Set(ts) => {
                for t in ts.iter() {
                    if t.may_be_error_past(env, (commit, rigid), named)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Type::Rigid(r) => match rigid.is_fixed(r) {
                true => Ok(!r.conjunct_implies(env, &Type::Bound(Bound::NoError))?),
                false => Ok(false),
            },
            Type::Settled(s) => s.typ.may_be_error_past(env, (commit, rigid), named),
            Type::Scheme(_) => Ok(false),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => b.may_be_error_past(env, (commit, rigid), named),
                None => Ok(false),
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => filled.may_be_error_past(env, (commit, rigid), named),
                None => Ok(false),
            },
            Type::Ref(tr) => {
                if let Some(r) = tr.resolve_peek(env) {
                    let k = (r.def_key(), tr.params.clone());
                    if named.contains(&k) {
                        return Ok(false);
                    }
                    named.push(k)
                }
                #[cfg(test)]
                MAY_BE_ERROR_NAMES.with(|n| n.set(n.get() + 1));
                match self.lookup_ref_with(env, commit)? {
                    Some(t) => t.may_be_error_past(env, (commit, rigid), named),
                    None => Ok(true),
                }
            }
            _ => Ok(false),
        })
    }

    /// The members of `self` read as a union into `parts`; a type
    /// reference counts as one member without `env`.
    fn union_parts(
        &self,
        env: Option<(&Env, bool)>,
        parts: &mut UnionParts,
    ) -> Result<()> {
        ensure_sufficient(|| match self {
            Type::Bottom => Ok(()),
            Type::Settled(s) => s.typ.union_parts(env, parts),
            Type::Set(ts) => ts.iter().try_for_each(|t| t.union_parts(env, parts)),
            Type::Rigid(r) => Ok(parts.rigid.push(r.clone())),
            Type::Scheme(_) => {
                parts.has_scheme = true;
                Ok(())
            }
            Type::TVar(tv) => match tv.binding() {
                None => Ok(parts.open.push(tv.clone())),
                Some(b) => b.union_parts(env, parts),
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => filled.union_parts(env, parts),
                None => Ok(parts.member(self)),
            },
            Type::Ref(_) if let Some((env, commit)) = env => {
                match self.lookup_ref_with(env, commit)? {
                    Some(t) => t.union_parts(Some((env, commit)), parts),
                    None => Ok(parts.member(self)),
                }
            }
            t => Ok(parts.member(t)),
        })
    }

    /// Bind each open cell of `self` to the part of `row` at its
    /// position: `self` an expression's type as an instance compiled it,
    /// `row` the same expression's type as its definition's check left
    /// it, read through the instance's cell map. Where the two differ in
    /// shape the instance's own knowledge stands. False when an open cell
    /// of `self` found no part of `row` to take.
    pub fn take_row(&self, row: &Type) -> bool {
        self.take_row_with(row, true)
    }

    /// Shared walk behind [`Self::take_row`] (`lenient: true`, letting the
    /// instance's own knowledge stand on shape/length mismatch and reading an
    /// open row cell through its single lower bound) and [`crate::typ::bounds::take`]
    /// (`lenient: false`, requiring matching structure lengths).
    pub(in crate::typ) fn take_row_with(&self, row: &Type, lenient: bool) -> bool {
        let mut seen: LPooled<AHashMap<(usize, usize), bool>> = LPooled::take();
        self.take_row_at(row, lenient, &mut seen)
    }

    /// A shared pair of nodes is taken once: what its first visit bound
    /// stands, so the walk is linear in a DAG, not in its paths.
    fn take_row_at(
        &self,
        row: &Type,
        lenient: bool,
        seen: &mut AHashMap<(usize, usize), bool>,
    ) -> bool {
        ensure_sufficient(|| {
            let key = crate::typ::node_addr(self).zip(crate::typ::node_addr(row));
            if let Some(r) = key.and_then(|k| seen.get(&k)) {
                return *r;
            }
            let r = self.take_row_inner(row, lenient, seen);
            if let Some(k) = key {
                seen.insert(k, r);
            }
            r
        })
    }

    fn take_row_inner(
        &self,
        row: &Type,
        lenient: bool,
        seen: &mut AHashMap<(usize, usize), bool>,
    ) -> bool {
        let each =
            |a: &[Type], b: &[Type], seen: &mut AHashMap<(usize, usize), bool>| match a
                .len()
                == b.len()
            {
                true => a
                    .iter()
                    .zip(b)
                    .fold(true, |ok, (a, b)| a.take_row_at(b, lenient, seen) & ok),
                false => lenient && !self.has_unbound(),
            };
        match (self, row) {
            (Type::TVar(tv), row) => match tv.binding() {
                Some(b) => b.take_row_at(row, lenient, seen),
                None => match row {
                    Type::TVar(r) if r.cell_addr() == tv.cell_addr() => true,
                    row if would_cycle_tv(tv, row) => false,
                    row => {
                        if lenient {
                            tv.bind(row.clone());
                        } else {
                            tv.with_cell(|c| c.write().set_binding(Some(row.clone())));
                        }
                        true
                    }
                },
            },
            (Type::Settled(s), row) => s.typ.take_row_at(row, lenient, seen),
            (t, Type::Settled(s)) => t.take_row_at(&s.typ, lenient, seen),
            (Type::Scheme(a), Type::Scheme(b)) if a.slot_addr() == b.slot_addr() => true,
            (t, Type::Scheme(sr)) if lenient => match &sr.lower()[..] {
                [lower] => t.take_row_at(lower, lenient, seen),
                _ => !t.has_unbound(),
            },
            (t, Type::Scheme(_)) => !t.has_unbound(),
            (t, Type::TVar(r)) => match r.binding() {
                Some(b) => t.take_row_at(&b, lenient, seen),
                None if lenient => match &r.cell_lower()[..] {
                    [lower] => t.take_row_at(lower, lenient, seen),
                    _ => !t.has_unbound(),
                },
                None => !t.has_unbound(),
            },
            (Type::App(c, x), Type::App(d, y)) => {
                c.take_row_at(d, lenient, seen) & x.take_row_at(y, lenient, seen)
            }
            (Type::App(c, x), row) => match Type::app_filled(c, x) {
                Some(filled) => filled.take_row_at(row, lenient, seen),
                None => {
                    let parts = row.decompose().or_else(|| match row {
                        Type::Ref(tr) if tr.params.is_empty() => {
                            tr.resolved().and_then(|def| def.typ.decompose())
                        }
                        _ => None,
                    });
                    match parts {
                        Some((d, y)) => {
                            c.take_row_at(&d, lenient, seen)
                                & x.take_row_at(&y, lenient, seen)
                        }
                        None => !self.has_unbound(),
                    }
                }
            },
            (t, Type::App(d, y)) => match Type::app_filled(d, y) {
                Some(filled) => t.take_row_at(&filled, lenient, seen),
                None => match t.decompose() {
                    Some((c, x)) => {
                        c.take_row_at(d, lenient, seen) & x.take_row_at(y, lenient, seen)
                    }
                    None => !t.has_unbound(),
                },
            },
            (Type::Set(a), Type::Set(b)) | (Type::Tuple(a), Type::Tuple(b)) => {
                each(a, b, seen)
            }
            (Type::Variant(ta, a, _), Type::Variant(tb, b, _))
                if !lenient || ta == tb =>
            {
                each(a, b, seen)
            }
            (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b))
            | (Type::Error(a), Type::Error(b)) => a.take_row_at(b, lenient, seen),
            (Type::ByRef(m0, a), Type::ByRef(m1, b)) if !lenient || m0 == m1 => {
                a.take_row_at(b, lenient, seen)
            }
            (Type::Struct(a), Type::Struct(b))
                if !lenient
                    || (a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| a.0 == b.0)) =>
            {
                if a.len() != b.len() {
                    return false;
                }
                a.iter().zip(b.iter()).fold(true, |ok, ((_, a, _), (_, b, _))| {
                    a.take_row_at(b, lenient, seen) & ok
                })
            }
            (Type::Map(a), Type::Map(b)) => {
                a.key.take_row_at(&b.key, lenient, seen)
                    & a.value.take_row_at(&b.value, lenient, seen)
            }
            (
                Type::Abstract { id: ia, params: a },
                Type::Abstract { id: ib, params: b },
            ) if !lenient || ia == ib => each(a, b, seen),
            (Type::Ref(a), Type::Ref(b)) if !lenient || a.name == b.name => {
                a.fill_as(b);
                each(&a.params, &b.params, seen)
            }
            (Type::Fn(f), Type::Fn(g))
                if !lenient
                    || (f.args.len() == g.args.len()
                        && f.vargs.is_some() == g.vargs.is_some()) =>
            {
                if f.args.len() != g.args.len() || f.vargs.is_some() != g.vargs.is_some()
                {
                    return false;
                }
                let args = f.args.iter().zip(g.args.iter());
                let ok = args.fold(true, |ok, (a, b)| {
                    let default = match (a.kind.own_default(), b.kind.own_default()) {
                        (Some(x), Some(y)) => x.take_row_at(y, lenient, seen),
                        _ => true,
                    };
                    a.typ.take_row_at(&b.typ, lenient, seen) & default & ok
                });
                let vargs = match (&f.vargs, &g.vargs) {
                    (Some(a), Some(b)) => a.take_row_at(b, lenient, seen),
                    _ => true,
                };
                ok & vargs
                    & f.rtype.take_row_at(&g.rtype, lenient, seen)
                    & f.throws.take_row_at(&g.throws, lenient, seen)
            }
            (t, _) => !t.has_unbound(),
        }
    }

    /// The non-union members `self` expands to: bound tvars dereferenced,
    /// typedef references expanded once each, unions flattened. An unbound
    /// tvar contributes none.
    pub fn union_members(&self, env: &Env, out: &mut SmallVec<[Type; 8]>) -> Result<()> {
        self.union_members_open(env, out).map(|_| ())
    }

    /// [`Self::union_members`], and whether an unbound tvar or rigid was among them.
    pub fn union_members_open(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
    ) -> Result<bool> {
        let mut open = false;
        self.union_members_stopping_all(env, out, &|_| false, &|_| None, &mut |_| {
            open = true
        })?;
        Ok(open)
    }

    /// [`Self::union_members`], handing each unbound tvar among them to `open`.
    pub fn union_members_with(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
        open: &mut dyn FnMut(&TVar),
    ) -> Result<()> {
        self.union_members_stopping_all(env, out, &|_| false, &|_| None, &mut |v| {
            if let OpenVar::TVar(tv) = v {
                open(tv);
            }
        })
    }

    pub(crate) fn union_members_stopping_all(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
        stop: &dyn Fn(&TVar) -> bool,
        held: &dyn Fn(&TVar) -> Option<Type>,
        open: &mut dyn FnMut(OpenVar<'_>),
    ) -> Result<()> {
        fn go(
            env: &Env,
            t: &Type,
            out: &mut SmallVec<[Type; 8]>,
            unfolded: &mut crate::typ::Unfolded,
            stop: &dyn Fn(&TVar) -> bool,
            held: &dyn Fn(&TVar) -> Option<Type>,
            open: &mut dyn FnMut(OpenVar<'_>),
        ) -> Result<()> {
            if let Type::Rigid(r) = t {
                open(OpenVar::Rigid(r));
                return Ok(());
            }
            if let Type::Scheme(_) = t {
                open(OpenVar::Scheme);
                return Ok(());
            }
            if let Type::TVar(tv) = t {
                if stop(tv) {
                    open(OpenVar::TVar(tv));
                    return Ok(());
                }
                if let Some(b) = held(tv) {
                    return go(env, &b, out, unfolded, stop, held, open);
                }
            }
            ensure_sufficient(|| match t.deref_cloned() {
                None => {
                    if let Type::TVar(tv) = t {
                        open(OpenVar::TVar(tv));
                    } else if let Type::Rigid(r) = t {
                        open(OpenVar::Rigid(r));
                    } else if let Type::Scheme(_) = t {
                        open(OpenVar::Scheme);
                    }
                    Ok(())
                }
                Some(t) => match &t {
                    Type::Set(ts) => ts
                        .iter()
                        .try_for_each(|t| go(env, t, out, unfolded, stop, held, open)),
                    Type::Ref(tr) => {
                        tr.resolve_in(env);
                        match unfolded.first(&t) {
                            true => go(
                                env,
                                &t.lookup_ref(env)?,
                                out,
                                unfolded,
                                stop,
                                held,
                                open,
                            ),
                            false => Ok(()),
                        }
                    }
                    _ => {
                        out.push(t);
                        Ok(())
                    }
                },
            })
        }
        go(env, self, out, &mut crate::typ::Unfolded::default(), stop, held, open)
    }

    /// Whether `self` is concrete now: no open cell, and `Concrete ⊇ self`
    /// holds. The type a run-time read may cast to.
    pub fn is_concrete(&self, env: &Env) -> bool {
        !self.has_unbound() && self.concrete_holds(env)
    }

    /// Drop the conjuncts of every open cell the type reaches: for a
    /// copy the caller owns ([`Self::reset_tvars`]), whose heads unify
    /// whatever their bounds say.
    pub(crate) fn drop_bounds(&self) {
        if self.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => b.drop_bounds(),
                None => {
                    tv.with_cell(|cell| cell.write().above.set([], []));
                }
            },
            Type::Fn(ft) => ft.for_each_part(&mut |t, _| t.drop_bounds()),
            t => t.for_each_child(&mut |c| c.drop_bounds()),
        })
    }

    /// Claim every cell `self` reaches, through bindings, for `level`
    /// ([`TVar::claim`]), a generic one included, but a nested fn type's
    /// own quantifiers: the type of a binding something writes, whose
    /// writers share its one instance.
    #[doc(hidden)]
    pub fn claim_free(&self, level: Level) {
        if self.is_tvar_free() {
            return;
        }
        fn go(
            t: &Type,
            level: Level,
            quantified: &mut SmallVec<[ArcStr; 4]>,
            seen: &mut AHashSet<usize>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if !quantified.contains(&tv.name) && seen.insert(tv.cell_addr()) {
                        tv.claim(level);
                        if let Some(b) = tv.binding() {
                            go(&b, level, quantified, seen)
                        }
                    }
                }
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                Type::Fn(ft) => {
                    let outer = quantified.len();
                    quantified.extend(ft.quantifiers.iter().cloned());
                    ft.for_each_type(&mut |t| go(t, level, quantified, seen));
                    quantified.truncate(outer);
                }
                t => t.for_each_child(&mut |c| go(c, level, quantified, seen)),
            })
        }
        go(self, level, &mut SmallVec::new(), &mut LPooled::take())
    }

    /// This type with the cell at `addr` replaced by `with`, bound cells
    /// looked through; `None` where it holds none such.
    pub(super) fn with_cell_as(&self, addr: usize, with: &Type) -> Option<Type> {
        fn go(t: &Type, addr: usize, with: &Type) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) if tv.cell_addr() == addr => Some(with.clone()),
                Type::TVar(tv) => tv.binding().and_then(|b| go(&b, addr, with)),
                t => t.cow_children(&mut |c| go(c, addr, with)),
            })
        }
        go(self, addr, with)
    }

    /// Whether the cell at `addr` ([`ForeignWrite`]) is one of this type's,
    /// or one a cell it holds is bound to reaches.
    pub(in crate::typ) fn reaches_cell(&self, addr: usize) -> bool {
        if self.is_tvar_free() {
            return false;
        }
        fn go(t: &Type, addr: usize, seen: &mut AHashSet<usize>) -> bool {
            if t.is_tvar_free() {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(r) => r.slot_addr() == addr,
                Type::Scheme(sr) => {
                    let cell = sr.slot_addr();
                    cell == addr
                        || (seen.insert(cell)
                            && sr.lower().iter().any(|l| go(l, addr, seen)))
                }
                // an open cell reaches what flows into it
                Type::TVar(tv) => {
                    let cell = tv.cell_addr();
                    cell == addr
                        || (seen.insert(cell)
                            && match tv.binding() {
                                Some(b) => go(&b, addr, seen),
                                None => tv.cell_lower().iter().any(|l| go(l, addr, seen)),
                            })
                }
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => false,
                t => t
                    .try_for_each_child(&mut |c| match go(c, addr, seen) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        }
        go(self, addr, &mut LPooled::take())
    }

    /// Every free syntactic parameter or type variable name occurring in `self`
    /// (excluding each nested `FnType`'s own quantifiers, walking `FnType::bounds`).
    pub fn collect_param_names(&self, out: &mut AHashSet<ArcStr>) {
        fn go(
            t: &Type,
            hidden: &mut SmallVec<[ArcStr; 4]>,
            out: &mut AHashSet<ArcStr>,
            seen: &mut AHashSet<usize>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Param(name) => {
                    if !hidden.contains(name) {
                        out.insert(name.clone());
                    }
                }
                Type::TVar(tv) => {
                    if !hidden.contains(&tv.name) {
                        out.insert(tv.name.clone());
                    }
                }
                Type::Scheme(sr) => {
                    if !hidden.contains(&sr.name) {
                        out.insert(sr.name.clone());
                    }
                }
                Type::Fn(ft) => {
                    let depth = hidden.len();
                    hidden.extend(ft.quantifiers.iter().cloned());
                    ft.for_each_type(&mut |c| go(c, hidden, out, seen));
                    for (_, b) in ft.bounds.iter() {
                        go(b, hidden, out, seen);
                    }
                    hidden.truncate(depth);
                }
                t if hidden.is_empty()
                    && node_addr(t).is_some_and(|n| !seen.insert(n)) =>
                {
                    ()
                }
                t => t.for_each_child(&mut |c| go(c, hidden, out, seen)),
            })
        }
        go(self, &mut SmallVec::new(), out, &mut LPooled::take());
    }

    pub fn collect_tvars(&self, known: &mut AHashMap<ArcStr, TVar>) {
        if self.is_tvar_free() {
            return;
        }
        self.collect_tvars_seen(known, &mut TVarsSeen::take())
    }

    /// [`Self::collect_tvars`], each shared node (`seen`) walked once.
    pub(in crate::typ) fn collect_tvars_seen(
        &self,
        known: &mut AHashMap<ArcStr, TVar>,
        seen: &mut TVarsSeen,
    ) {
        if self.is_tvar_free() {
            return;
        }
        #[cfg(test)]
        crate::typ::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        if let Some(n) = node_addr(self)
            && seen.nodes.insert(n, self.clone()).is_some()
        {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                known.entry(tv.name.clone()).or_insert_with(|| tv.clone());
            }
            // a nested fn type's own quantifiers are its own, whatever an
            // enclosing signature names alike; a node it shares with the
            // outside names them there, so it is walked apart
            Type::Fn(ft) if !ft.quantifiers.is_empty() => {
                crate::typ::fntyp::free_cells(ft, known)
            }
            Type::Fn(ft) => ft.collect_tvars_seen(known, seen),
            t => t.for_each_child(&mut |c| c.collect_tvars_seen(known, seen)),
        })
    }

    /// [`Self::collect_tvars_seen`] collecting both `TVar` and `SchemeRef` as
    /// `QuantVar`, sharing the memoized `FREE` cache on nested quantified `Fn`s.
    pub(in crate::typ) fn collect_quant_vars_seen(
        &self,
        known: &mut AHashMap<ArcStr, crate::typ::rigid::QuantVar>,
        seen: &mut TVarsSeen,
    ) {
        if self.is_tvar_free() {
            return;
        }
        #[cfg(test)]
        crate::typ::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        if let Some(n) = node_addr(self)
            && seen.nodes.insert(n, self.clone()).is_some()
        {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                known
                    .entry(tv.name.clone())
                    .or_insert_with(|| crate::typ::rigid::QuantVar::Cell(tv.clone()));
            }
            Type::Scheme(sr) => {
                known
                    .entry(sr.name.clone())
                    .or_insert_with(|| crate::typ::rigid::QuantVar::Scheme(sr.clone()));
            }
            Type::Fn(ft) if !ft.quantifiers.is_empty() => {
                crate::typ::fntyp::free_quant_vars(ft, known)
            }
            Type::Fn(ft) => ft.collect_quant_vars_seen(known, seen),
            t => t.for_each_child(&mut |c| c.collect_quant_vars_seen(known, seen)),
        })
    }

    /// Every variable name `self` holds, bound or free: its cells', their
    /// conjuncts', lower bounds' and bindings', and its function types'
    /// quantifiers. Each cell and shared node (`seen`) is walked once.
    pub(super) fn names_held(
        &self,
        out: &mut AHashSet<ArcStr>,
        seen: &mut AHashSet<usize>,
    ) {
        ensure_sufficient(|| match self {
            Type::Param(name) => {
                out.insert(name.clone());
            }
            Type::Rigid(r) => {
                out.insert(r.name().clone());
                if seen.insert(r.slot_addr()) {
                    for t in r.bounds().iter().chain(r.lower().iter()) {
                        t.names_held(out, seen)
                    }
                }
            }
            Type::Scheme(sr) => {
                out.insert(sr.name.clone());
                if seen.insert(sr.slot_addr()) {
                    for t in sr.bounds().iter().chain(sr.lower().iter()) {
                        t.names_held(out, seen)
                    }
                }
            }
            Type::TVar(tv) => {
                out.insert(tv.name.clone());
                if seen.insert(tv.cell_addr()) {
                    for t in tv.cell_above().iter().chain(tv.cell_lower().iter()) {
                        t.names_held(out, seen)
                    }
                    if let Some(b) = tv.binding() {
                        b.names_held(out, seen)
                    }
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            Type::Fn(ft) => {
                out.extend(ft.quantifiers.iter().cloned());
                ft.for_each_type(&mut |t| t.names_held(out, seen));
                for (_, c) in ft.bounds.iter() {
                    c.names_held(out, seen);
                }
            }
            t => t.for_each_child(&mut |c| c.names_held(out, seen)),
        })
    }

    /// Whether a cell named `q` other than the one at `addr` is held,
    /// through bindings and bounds.
    pub(super) fn holds_other_cell(
        &self,
        q: &ArcStr,
        addr: usize,
        seen: &mut AHashSet<usize>,
    ) -> ControlFlow<()> {
        if self.is_tvar_free() {
            return ControlFlow::Continue(());
        }
        ensure_sufficient(|| match self {
            Type::Rigid(r) => {
                if r.name() == q && r.slot_addr() != addr {
                    return ControlFlow::Break(());
                }
                if seen.insert(r.slot_addr()) {
                    for t in r.bounds().iter().chain(r.lower().iter()) {
                        t.holds_other_cell(q, addr, seen)?
                    }
                }
                ControlFlow::Continue(())
            }
            Type::Scheme(sr) => {
                if sr.name == *q && sr.slot_addr() != addr {
                    return ControlFlow::Break(());
                }
                if seen.insert(sr.slot_addr()) {
                    for t in sr.bounds().iter().chain(sr.lower().iter()) {
                        t.holds_other_cell(q, addr, seen)?
                    }
                }
                ControlFlow::Continue(())
            }
            Type::TVar(tv) => {
                if tv.name == *q && tv.cell_addr() != addr {
                    return ControlFlow::Break(());
                }
                if seen.insert(tv.cell_addr()) {
                    for t in tv.cell_above().iter().chain(tv.cell_lower().iter()) {
                        t.holds_other_cell(q, addr, seen)?
                    }
                    if let Some(b) = tv.binding() {
                        b.holds_other_cell(q, addr, seen)?
                    }
                }
                ControlFlow::Continue(())
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => {
                ControlFlow::Continue(())
            }
            Type::Fn(ft) if ft.quantifiers.contains(q) => ControlFlow::Continue(()),
            t => t.try_for_each_child(&mut |c| c.holds_other_cell(q, addr, seen)),
        })
    }

    /// Self with each occurrence of a cell `pick` takes named `name`, its
    /// function types' included; `None` where none occurs. Each shared
    /// node (`memo`) is rebuilt once.
    pub(in crate::typ) fn renamed_cells(
        &self,
        pick: &dyn Fn(&TVar) -> bool,
        name: &ArcStr,
        memo: &mut CopyMemo,
    ) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => pick(tv).then(|| Type::TVar(tv.renamed(name.clone()))),
            Type::Fn(ft) => once(self, memo, |memo| {
                ft.cow_walk(|t| t.renamed_cells(pick, name, memo))
                    .map(|f| Type::Fn(Gc::new(f)))
            }),
            t => once(t, memo, |memo| {
                t.cow_children(&mut |c| c.renamed_cells(pick, name, memo))
            }),
        })
    }

    /// [`Self::collect_quant_vars_seen`] over positions alone: a nested
    /// signature's variables by its own positions, never its conjuncts, each
    /// shared node (`seen`) walked once, so the walk is linear in the type.
    pub(in crate::typ) fn collect_position_quant_vars(
        &self,
        known: &mut AHashMap<ArcStr, crate::typ::rigid::QuantVar>,
        seen: &mut AHashSet<usize>,
    ) {
        if self.is_tvar_free() {
            return;
        }
        #[cfg(test)]
        crate::typ::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        if let Some(n) = node_addr(self)
            && !seen.insert(n)
        {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                known
                    .entry(tv.name.clone())
                    .or_insert_with(|| crate::typ::rigid::QuantVar::Cell(tv.clone()));
            }
            Type::Scheme(sr) => {
                known
                    .entry(sr.name.clone())
                    .or_insert_with(|| crate::typ::rigid::QuantVar::Scheme(sr.clone()));
            }
            Type::Fn(ft) => {
                let mut inner: LPooled<AHashMap<ArcStr, crate::typ::rigid::QuantVar>> =
                    LPooled::take();
                crate::typ::fntyp::position_quant_vars(ft, &mut inner);
                for (name, qv) in inner.drain() {
                    if !ft.quantifiers.contains(&name) {
                        known.entry(name).or_insert(qv);
                    }
                }
            }
            t => t.for_each_child(&mut |c| c.collect_position_quant_vars(known, seen)),
        })
    }

    fn check_parts_declared(&self, declared: &AHashSet<ArcStr>) -> Result<()> {
        match self.try_for_each_child(&mut |c| match c.check_tvars_declared(declared) {
            Ok(()) => ControlFlow::Continue(()),
            Err(e) => ControlFlow::Break(e),
        }) {
            ControlFlow::Continue(()) => Ok(()),
            ControlFlow::Break(e) => Err(e),
        }
    }

    pub fn check_tvars_declared(&self, declared: &AHashSet<ArcStr>) -> Result<()> {
        if self.is_tvar_free() {
            return Ok(());
        }
        ensure_sufficient(|| match self {
            Type::Param(name) => {
                if !declared.contains(name) {
                    bail!("undeclared type variable '{name}")
                } else {
                    Ok(())
                }
            }
            Type::TVar(tv) => {
                if !declared.contains(&tv.name) {
                    bail!("undeclared type variable '{}'", tv.name)
                } else {
                    Ok(())
                }
            }
            Type::Scheme(sr) => {
                if !declared.contains(&sr.name) {
                    bail!("undeclared type variable '{}'", sr.name)
                } else {
                    Ok(())
                }
            }
            // a fn type's own quantifiers are declared within it
            Type::Fn(ft) if !ft.quantifiers.is_empty() || !ft.bounds.is_empty() => {
                let mut inner: LPooled<AHashSet<ArcStr>> = LPooled::take();
                inner.extend(declared.iter().cloned());
                inner.extend(ft.quantifiers.iter().cloned());
                for (_, b) in ft.bounds.iter() {
                    b.check_tvars_declared(&inner)?;
                }
                Type::Fn(ft.clone()).check_parts_declared(&inner)
            }
            t => t.check_parts_declared(declared),
        })
    }

    /// An open cell, scheme variable, or rigid variable anywhere beneath,
    /// through bindings.
    pub fn has_unbound(&self) -> bool {
        self.open_beneath_in(false, true, true, &|_| true)
    }

    /// The lower bounds of the open cell `self` ends in, if it is one.
    pub fn open_lower(&self) -> SmallVec<[Type; 1]> {
        match self {
            Type::TVar(tv) => tv.open_cell().map(|c| c.cell_lower()).unwrap_or_default(),
            Type::Rigid(r) => r.lower().iter().cloned().collect(),
            Type::Scheme(sr) => sr.lower().iter().cloned().collect(),
            _ => SmallVec::new(),
        }
    }

    /// [`Self::has_unbound`] less the rigid variables: an open non-rigid cell
    /// or scheme variable anywhere beneath, through bindings.
    pub fn has_free(&self) -> bool {
        self.open_beneath_in(false, false, true, &|_| true)
    }

    /// [`Self::has_free`] outside every function type.
    pub fn has_free_in_data(&self) -> bool {
        self.open_beneath_in(true, false, true, &|_| true)
    }

    /// [`Self::has_unbound`] outside every function type.
    pub(crate) fn has_unbound_in_data(&self) -> bool {
        self.open_beneath_in(true, true, true, &|_| true)
    }

    /// The first open cell `counts` beneath, through bindings.
    pub fn first_open(&self, counts: &dyn Fn(&TVar) -> bool) -> Option<TVar> {
        let found = std::cell::RefCell::new(None);
        self.open_beneath_in(false, false, false, &|tv| match counts(tv) {
            false => false,
            true => {
                *found.borrow_mut() = Some(tv.clone());
                true
            }
        });
        found.into_inner()
    }

    /// A rigid variable anywhere beneath, through bindings.
    pub fn has_rigid(&self) -> bool {
        self.open_beneath_in(false, true, false, &|_| false)
    }

    /// An open cell `counts` (or rigid / scheme variable when enabled) beneath,
    /// through bindings, outside every function type where `data`.
    fn open_beneath_in(
        &self,
        data: bool,
        count_rigid: bool,
        count_scheme: bool,
        counts: &dyn Fn(&TVar) -> bool,
    ) -> bool {
        if self.is_tvar_free() {
            return false;
        }
        fn go(
            t: &Type,
            data: bool,
            count_rigid: bool,
            count_scheme: bool,
            counts: &dyn Fn(&TVar) -> bool,
            seen: &mut AHashSet<usize>,
        ) -> bool {
            if t.is_tvar_free() {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(_) => count_rigid,
                Type::Scheme(sr) => {
                    if count_scheme {
                        return true;
                    }
                    if sr.has_external_vars()
                        && seen.insert(Arc::as_ptr(&sr.graph) as usize)
                    {
                        let mut hit = false;
                        sr.graph.for_each_external(&mut |ext| {
                            hit = hit
                                || go(ext, data, count_rigid, count_scheme, counts, seen);
                        });
                        return hit;
                    }
                    false
                }
                Type::TVar(tv) => {
                    seen.insert(tv.cell_addr())
                        && !tv.ground_now()
                        && match tv.binding() {
                            Some(b) => {
                                go(&b, data, count_rigid, count_scheme, counts, seen)
                            }
                            None => counts(tv),
                        }
                }
                Type::Fn(_) if data => false,
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => false,
                t => t
                    .try_for_each_child(&mut |c| {
                        if go(c, data, count_rigid, count_scheme, counts, seen) {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    })
                    .is_break(),
            })
        }
        go(self, data, count_rigid, count_scheme, counts, &mut LPooled::take())
    }

    /// Replace every `Type::Rigid(r)` (or only those in `only_group` when `Some`)
    /// with a fresh unbound `TVar` carrying `r`'s bounds, preserving sharing.
    pub fn open_rigids(&self, only_group: Option<RigidGroupId>) -> Type {
        if self.is_tvar_free() {
            return self.clone();
        }
        fn go(
            t: &Type,
            only_group: Option<RigidGroupId>,
            opened: &mut AHashMap<RigidId, TVar>,
            graphs: &mut SchemeRemapMap,
            memo: &mut AHashMap<usize, Option<Type>>,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(r) if only_group.is_none_or(|g| r.group_id() == g) => {
                    if let Some(tv) = opened.get(&r.id()) {
                        return Some(Type::TVar(tv.clone()));
                    }
                    let tv = TVar::empty_named(r.name().clone());
                    opened.insert(r.id(), tv.clone());
                    for b in r.bounds().iter() {
                        let b = go(b, only_group, opened, graphs, memo)
                            .unwrap_or_else(|| b.clone());
                        tv.add_cell_constraint(b);
                    }
                    Some(Type::TVar(tv))
                }
                Type::Scheme(sr) => {
                    let gptr = Arc::as_ptr(&sr.graph) as usize;
                    if let Some(remap) = graphs.get(&gptr) {
                        return (!remap.is_identity(&sr.graph))
                            .then(|| Type::Scheme(remap.map_ref(sr)));
                    }
                    if !sr.has_external_vars() {
                        return None;
                    }
                    let mut inner_memo: LPooled<AHashMap<usize, Option<Type>>> =
                        LPooled::take();
                    let ng = SchemeGraph::map_types(
                        &sr.graph,
                        &mut |sub, gmap| {
                            go(sub, only_group, opened, gmap, &mut inner_memo)
                        },
                        graphs,
                    )?;
                    Some(Type::Scheme(SchemeRef {
                        graph: ng,
                        slot: sr.slot,
                        name: sr.name.clone(),
                    }))
                }
                Type::TVar(tv) => {
                    let b = tv.binding()?;
                    let addr = tv.cell_addr();
                    if let Some(cached) = memo.get(&addr) {
                        return cached.clone();
                    }
                    let out = go(&b, only_group, opened, graphs, memo);
                    memo.insert(addr, out.clone());
                    out
                }
                t => {
                    if let Some(addr) = node_addr(t)
                        && let Some(cached) = memo.get(&addr)
                    {
                        return cached.clone();
                    }
                    let out =
                        t.cow_children(&mut |c| go(c, only_group, opened, graphs, memo));
                    if let Some(addr) = node_addr(t) {
                        memo.insert(addr, out.clone());
                    }
                    out
                }
            })
        }
        go(
            self,
            only_group,
            &mut LPooled::take(),
            &mut LPooled::take(),
            &mut LPooled::take(),
        )
        .unwrap_or_else(|| self.clone())
    }

    /// A copy of self with fresh type variable cells: unbound cells
    /// freshen unbound, a bound cell freshens to a fresh cell bound to
    /// the reset of its binding. self is not modified.
    pub fn reset_tvars(&self) -> Type {
        self.reset_tvars_int(&mut LPooled::take(), Fresh::Copy)
            .unwrap_or_else(|| self.clone())
    }

    /// A typedef's params and body over fresh cells outside any epoch,
    /// with their alias topology: what [`crate::env::Env::deftype`] aliases
    /// and freezes in place, shared across epochs through [`crate::env::BlockTypes`].
    pub fn reset_typedef_tvars(
        params: &[(ArcStr, Option<Type>)],
        body: &TypeDefBody,
    ) -> (Arc<[(ArcStr, Option<Type>)]>, TypeDefBody) {
        let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let mut copy = |t: &Type| {
            t.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or_else(|| t.clone())
        };
        let params = Arc::from_iter(
            params
                .iter()
                .map(|(name, bound)| (name.clone(), bound.as_ref().map(&mut copy))),
        );
        let body = match body {
            TypeDefBody::Alias(t) => TypeDefBody::Alias(copy(t)),
            TypeDefBody::Abstract(rep) => TypeDefBody::Abstract(rep.as_ref().map(copy)),
        };
        (params, body)
    }

    /// The freshening map is keyed by cell identity, not name, so an
    /// instance preserves the source's alias topology. `None` when no
    /// TVar is beneath.
    pub(in crate::typ) fn reset_tvars_int(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Option<Type> {
        self.reset_memo(known, &mut CopyMemo::default(), how)
    }

    /// [`Self::reset_tvars_int`], each shared composite copied once
    /// (`nodes`, by address), so a shared node stays shared.
    fn reset_memo(
        &self,
        known: &mut AHashMap<usize, TVar>,
        nodes: &mut CopyMemo,
        how: Fresh,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                Some(Type::TVar(
                    tv.freshen(known, nodes, how, |t, k, n| t.reset_memo(k, n, how)),
                ))
            }
            Type::Scheme(sr) => {
                Some(Type::TVar(freshen_scheme(sr, known, nodes, |t, k, n| {
                    t.reset_memo(k, n, how)
                })))
            }
            // `cow_children` rebuilds a Ref through `with_params`, which
            // shares the resolution cell; commit copies rely on that.
            // A nested fn type is always fresh: its `lambda_ids` cell
            // must be the instance's own.
            Type::Fn(ft) => Some(Type::Fn(Gc::new(ft.reset_tvars_int(known, how)))),
            t => once(t, nodes, |nodes| {
                t.cow_children(&mut |c| c.reset_memo(known, nodes, how))
            }),
        })
    }

    /// Self with every open cell `known` maps replaced by its image and
    /// every bound cell by its binding; any other cell is kept.
    #[doc(hidden)]
    pub fn rename_with(&self, known: &AHashMap<usize, TVar>) -> Type {
        if self.is_tvar_free() {
            return self.clone();
        }
        self.rename_int(known).unwrap_or_else(|| self.clone())
    }

    pub(in crate::typ) fn rename_int(
        &self,
        known: &AHashMap<usize, TVar>,
    ) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        self.rename_memo(known, &mut CopyMemo::default())
    }

    /// [`Self::rename_int`], each bound cell's binding rebuilt once
    /// (`memo`, by cell), so a shared binding stays shared.
    fn rename_memo(
        &self,
        known: &AHashMap<usize, TVar>,
        memo: &mut CopyMemo,
    ) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => match tv.binding() {
                Some(t) => Some(tv.forwarded_as(match memo.built.get(&tv.cell_addr()) {
                    Some(r) => r.clone().unwrap_or(t),
                    None => {
                        let r = t.rename_memo(known, memo).unwrap_or(t);
                        memo.built.insert(tv.cell_addr(), Some(r.clone()));
                        r
                    }
                })),
                None => known.get(&tv.cell_addr()).map(|f| Type::TVar(f.named_as(tv))),
            },
            Type::Scheme(sr) => known.get(&sr.slot_addr()).map(|f| {
                Type::TVar(if f.name == sr.name {
                    f.clone()
                } else {
                    f.renamed(sr.name.clone())
                })
            }),
            Type::Fn(ft) => ft.cow_walk(|t| t.rename_memo(known, memo)).map(|f| {
                let image = |tv: &TVar| Type::TVar(tv.clone()).rename_memo(known, memo);
                Type::Fn(Gc::new(keep_quantifiers(ft, f, image)))
            }),
            t => {
                once(t, memo, |memo| t.cow_children(&mut |c| c.rename_memo(known, memo)))
            }
        })
    }

    /// `None` when no TVar is beneath.
    /// The bindings resolved, each open cell freshened as `how` says.
    pub(in crate::typ) fn instantiate_int(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Option<Type> {
        self.instantiate_memo(known, &mut CopyMemo::default(), how)
    }

    /// [`Self::instantiate_int`], each bound cell's binding rebuilt once
    /// (`memo`, by cell), so a shared binding stays shared.
    fn instantiate_memo(
        &self,
        known: &mut AHashMap<usize, TVar>,
        memo: &mut CopyMemo,
        how: Fresh,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                Some(match tv.binding() {
                    Some(t) => tv.forwarded_as(match memo.built.get(&tv.cell_addr()) {
                        Some(r) => r.clone().unwrap_or(t),
                        None => {
                            let r = t.instantiate_memo(known, memo, how).unwrap_or(t);
                            memo.built.insert(tv.cell_addr(), Some(r.clone()));
                            r
                        }
                    }),
                    None => Type::TVar(tv.freshen(known, memo, how, |t, k, m| {
                        t.instantiate_memo(k, m, how)
                    })),
                })
            }
            Type::Scheme(sr) => {
                Some(Type::TVar(freshen_scheme(sr, known, memo, |t, k, m| {
                    t.instantiate_memo(k, m, how)
                })))
            }
            Type::Fn(ft) => Some(Type::Fn(Gc::new(ft.instantiate_how(known, how)))),
            t => once(t, memo, |memo| {
                t.cow_children(&mut |c| c.instantiate_memo(known, memo, how))
            }),
        })
    }

    /// This type as a program can write it: a cell `name` names is the
    /// type it gives, a bound cell its binding, an open cell the union of
    /// its lower bounds, and any other open cell [`TVar::written_open`].
    /// `None` where a cell has no such form, or holds itself.
    pub fn written_form(
        &self,
        name: &mut impl FnMut(&TVar) -> Option<Type>,
    ) -> Option<Type> {
        self.written_form_with(name, &mut |_| None)
    }

    pub fn written_form_with(
        &self,
        name: &mut impl FnMut(&TVar) -> Option<Type>,
        rigid_name: &mut impl FnMut(&RigidRef) -> Option<Type>,
    ) -> Option<Type> {
        struct Walk {
            walking: LPooled<AHashSet<usize>>,
            written: LPooled<AHashMap<NodeKey, Option<Type>>>,
            unwritable: bool,
        }
        fn go(
            t: &Type,
            name: &mut impl FnMut(&TVar) -> Option<Type>,
            rigid_name: &mut impl FnMut(&RigidRef) -> Option<Type>,
            w: &mut Walk,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            let key = t.node_key();
            if let Some(r) = key.and_then(|k| w.written.get(&k)) {
                return r.clone();
            }
            let r = ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    Some(go(&s.typ, name, rigid_name, w).unwrap_or_else(|| s.typ.clone()))
                }
                Type::Rigid(r) => Some(match rigid_name(r) {
                    Some(t) => t,
                    None if !r.generated() && !crate::is_lowered(r.name()) => {
                        Type::Param(r.name().clone())
                    }
                    None => {
                        w.unwritable = true;
                        Type::Bottom
                    }
                }),
                Type::Scheme(sr) => Some({
                    if !w.walking.insert(sr.slot_addr()) {
                        w.unwritable = true;
                        Type::Bottom
                    } else {
                        let lower: SmallVec<[Type; 4]> = sr
                            .lower()
                            .iter()
                            .map(|l| {
                                go(l, name, rigid_name, w).unwrap_or_else(|| l.clone())
                            })
                            .collect();
                        w.walking.remove(&sr.slot_addr());
                        if !lower.is_empty() {
                            Type::Set(GcSlice::from_iter(lower))
                        } else if !sr.generated() && !crate::is_lowered(&sr.name) {
                            Type::Param(sr.name.clone())
                        } else {
                            w.unwritable = true;
                            Type::Bottom
                        }
                    }
                }),
                Type::TVar(tv) => Some(match name(tv) {
                    Some(t) => t,
                    None if !w.walking.insert(tv.cell_addr()) => {
                        w.unwritable = true;
                        Type::Bottom
                    }
                    None => {
                        let r = match tv.binding() {
                            Some(b) => go(&b, name, rigid_name, w).unwrap_or(b),
                            None => {
                                let lower: SmallVec<[Type; 4]> = tv
                                    .cell_lower()
                                    .iter()
                                    .map(|l| {
                                        go(l, name, rigid_name, w)
                                            .unwrap_or_else(|| l.clone())
                                    })
                                    .collect();
                                match (lower.is_empty(), tv.written_open()) {
                                    (false, _) => Type::Set(GcSlice::from_iter(lower)),
                                    (true, Some(t)) => t,
                                    (true, None) => {
                                        w.unwritable = true;
                                        Type::Bottom
                                    }
                                }
                            }
                        };
                        w.walking.remove(&tv.cell_addr());
                        r
                    }
                }),
                t => t.cow_children(&mut |c| go(c, name, rigid_name, w)),
            });
            if let Some(k) = key {
                w.written.insert(k, r.clone());
            }
            r
        }
        let mut w = Walk {
            walking: LPooled::take(),
            written: LPooled::take(),
            unwritable: false,
        };
        let t = go(self, name, rigid_name, &mut w).unwrap_or_else(|| self.clone());
        (!w.unwritable).then(|| t.normalize())
    }

    /// A copy of self with every TVar named in `known` replaced by the
    /// corresponding type; any other TVar is freshened as
    /// [`Self::reset_tvars`] does, its conjuncts and binding rewritten
    /// the same way. TVar-free structure is returned shared. Capture
    /// avoiding under each function type it holds ([`under_quantifiers`]).
    pub fn replace_tvars(&self, known: &AHashMap<ArcStr, Self>) -> Type {
        self.replace_tvars_copied(known, &mut LPooled::take())
    }

    /// [`Self::replace_tvars`], and in `copies` each cell it freshened by
    /// the address of the cell it copies.
    #[doc(hidden)]
    pub fn replace_tvars_copied(
        &self,
        known: &AHashMap<ArcStr, Self>,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        self.replace_tvars_int(&mut Subst::new(known), copies)
            .unwrap_or_else(|| self.clone())
    }

    /// `None` when no TVar is beneath.
    pub(in crate::typ) fn replace_tvars_int(
        &self,
        s: &mut Subst,
        fresh: &mut AHashMap<usize, TVar>,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Param(name) => s.known.get(name).cloned(),
            Type::TVar(tv) => {
                Some(match s.known.get(&tv.name) {
                    Some(t) => t.clone(),
                    None => Type::TVar(tv.freshen(fresh, s, Fresh::Copy, |t, f, s| {
                        t.replace_tvars_int(s, f)
                    })),
                })
            }
            Type::Scheme(sr) => Some(match s.known.get(&sr.name) {
                Some(t) => t.clone(),
                None => Type::TVar(freshen_scheme(sr, fresh, s, |t, f, s| {
                    t.replace_tvars_int(s, f)
                })),
            }),
            // a nested fn type's lambda_ids is the copy's own
            Type::Fn(ft) => {
                let scoped = under_quantifiers(ft, s, fresh);
                let mut f = match &scoped {
                    Some((inner, _)) => {
                        ft.replace_tvars_int(&mut Subst::new(inner), fresh)
                    }
                    None => ft.replace_tvars_int(s, fresh),
                }
                .unwrap_or_else(|| (**ft).clone());
                if let Some((_, renames)) = &scoped
                    && !renames.is_empty()
                {
                    let renamed =
                        |q: &ArcStr| match renames.iter().find(|(old, _)| old == q) {
                            Some((_, new)) => new.clone(),
                            None => q.clone(),
                        };
                    f.quantifiers = f.quantifiers.iter().map(renamed).collect();
                    if !f.bounds.is_empty() {
                        f.bounds = GcSlice::from_iter(
                            f.bounds.iter().map(|(q, b)| (renamed(q), b.clone())),
                        );
                    }
                }
                f.lambda_ids = ft.lambda_ids.instantiate();
                Some(Type::Fn(Gc::new(f)))
            }
            // a union substituted into a union is one union: unflattened, a
            // non-regular typedef's unfoldings nest without end
            t => {
                let node = node_addr(t).filter(|_| s.bindings > 0);
                if let Some(r) = node.and_then(|n| s.built.as_ref()?.get(&n)) {
                    return r.clone();
                }
                let r = match t {
                    Type::Set(set) => Type::cow_slice::<_, LPooled<Vec<_>>>(set, |c| {
                        c.replace_tvars_int(s, fresh)
                    })
                    .map(|mut set| Type::flatten_set(set.drain(..))),
                    t => t.cow_children(&mut |c| c.replace_tvars_int(s, fresh)),
                };
                if let Some(n) = node.filter(|_| r.is_some()) {
                    s.built.get_or_insert_with(LPooled::take).insert(n, r.clone());
                }
                r
            }
        })
    }

    /// Unbind any bound tvars, but do not unalias them. A cell its input's
    /// end settled stays as it was decided.
    #[doc(hidden)]
    pub fn unbind_tvars(&self) {
        if self.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match self {
            Type::Settled(_) => (),
            Type::TVar(tv) if tv.is_closed() => (),
            Type::TVar(tv) => tv.unbind(),
            // Sig-level Ref params are concrete or rigid: nothing to unbind.
            Type::Ref(_) => (),
            t => t.for_each_child(&mut |c| c.unbind_tvars()),
        })
    }

    /// This type with each ⊥ its input's end settled (`Type::Settled`)
    /// replaced by the part of `written` at its place, children paired in
    /// order; `None` where it holds no such ⊥ or the two differ in arity on
    /// the way to one.
    #[doc(hidden)]
    pub fn fill_settled(&self, written: &Type) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match self {
            Type::Settled(s) => {
                if s.is_settled_bottom() {
                    Some(written.clone())
                } else {
                    s.typ.fill_settled(written)
                }
            }
            Type::TVar(tv) => tv.binding()?.fill_settled(written),
            held => {
                let written = written.deref_cloned()?;
                let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
                written.for_each_child(&mut |c| parts.push(c.clone()));
                let mut n = 0;
                held.for_each_child(&mut |_| n += 1);
                if n != parts.len() {
                    return None;
                }
                let mut parts = parts.iter();
                held.cow_children(&mut |c| c.fill_settled(parts.next()?))
            }
        })
    }
}

/// What a type read as a union counts of its members.
#[derive(Clone, Copy)]
enum Measure {
    /// Every member; a primitive set by its flags, `Any` as several.
    Members,
    /// The numeric members; a primitive set by its numeric flags, `Any`
    /// as several.
    Numbers,
}

/// Why a union's rigid member keeps it from being one type.
enum Apart {
    BesideKnown,
    TwoRigid,
}

/// A type read as a union ([`Type::union_parts`]): how many known members
/// it has by its measure, the first of them, and its open cells.
struct UnionParts {
    measure: Measure,
    known: usize,
    first: Option<Type>,
    open: SmallVec<[TVar; 2]>,
    rigid: SmallVec<[RigidRef; 2]>,
    has_scheme: bool,
    /// The primitives and the other members counted so far: a member
    /// met twice is one.
    prims: BitFlags<netidx_value::Typ>,
    others: SmallVec<[Type; 2]>,
}

impl UnionParts {
    fn new(measure: Measure) -> Self {
        Self {
            measure,
            known: 0,
            first: None,
            open: SmallVec::new(),
            rigid: SmallVec::new(),
            has_scheme: false,
            prims: BitFlags::empty(),
            others: SmallVec::new(),
        }
    }

    /// A rigid member that cannot be made one type with the rest:
    /// beside a known member, or beside another rigid variable.
    fn rigid_apart(&self) -> Option<Apart> {
        let mut rigid = self.rigid.iter();
        let a = rigid.next()?;
        match self.known > 0 {
            true => Some(Apart::BesideKnown),
            false => rigid.any(|b| !b.same_rigid(a)).then_some(Apart::TwoRigid),
        }
    }

    /// Count each rigid member, a fixed signature's variable, as the
    /// numeric types its caller may pick: those every type among its
    /// conjuncts holds as a member (any, where a member of the conjunct
    /// is `Any` or open), or one more where a conjunct implies
    /// `OneNumber` and several of them are new.
    fn count_rigid_numbers(&mut self, env: &Env, rigid: RigidCheck) -> Result<()> {
        let one_number = Type::Bound(Bound::OneNumber);
        let rigids = mem::take(&mut self.rigid);
        for (i, r) in rigids.iter().enumerate() {
            if !rigid.is_fixed(r) || rigids[..i].iter().any(|o| o.same_rigid(r)) {
                continue;
            }
            let mut numbers = netidx_value::Typ::number();
            for c in r.bounds().iter() {
                if !(c.is_predicate() || c.is_trait_ref(env)) {
                    let mut own = UnionParts::new(Measure::Numbers);
                    c.union_parts(Some((env, false)), &mut own)?;
                    // `known` beyond the numeric primitives is an `Any` member
                    let named = (own.prims & netidx_value::Typ::number()).len();
                    if own.open.is_empty()
                        && own.rigid.is_empty()
                        && !own.has_scheme
                        && own.known == named
                    {
                        numbers &= own.prims
                    }
                }
            }
            let new = (numbers & !self.prims).len();
            if new > 1 && r.conjunct_implies(env, &one_number)? {
                self.known += 1
            } else {
                self.prims |= numbers;
                self.known += new
            }
        }
        self.rigid = rigids;
        Ok(())
    }

    /// Whether `t` is a member counted already.
    fn same_member(&mut self, t: &Type) -> bool {
        self.others.iter().any(|o| union_identical(o, t))
    }

    fn member(&mut self, t: &Type) {
        let n = match (self.measure, t) {
            (measure, Type::Primitive(p)) => {
                let new = *p & !self.prims;
                self.prims |= *p;
                match measure {
                    Measure::Members => new.len(),
                    Measure::Numbers => (new & netidx_value::Typ::number()).len(),
                }
            }
            (_, Type::Any) => 2,
            (_, t) if self.same_member(t) => 0,
            (measure, t) => {
                self.others.push(t.clone());
                match measure {
                    Measure::Members => 1,
                    Measure::Numbers => 0,
                }
            }
        };
        self.known += n;
        if n > 0 && self.first.is_none() {
            self.first = Some(t.clone())
        }
    }
}
