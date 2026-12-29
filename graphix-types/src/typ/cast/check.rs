#[cfg(test)]
use super::HOLDS_STEPS;
use super::shape::{
    Expanded, RepSeen, SHARED_PRIMS, compared_ref, error_only, reference_rep,
    resolved_head, uncastable_source, walk,
};
use crate::{
    PrintFlag, abstract_value,
    env::Env,
    format_with_flags, list, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, CoreTrait, Mutability, NodeKey, PinnedNodeMap, Type,
        tval::member_of, tvar::Judgment,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::{Typ, ValArray, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, convert::Infallible, mem};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum ShapeDef {
    Ref(crate::typ::TypeDefId),
    Abstract(AbstractId),
}

/// A type reference or abstract definition as a walk deciding a property that
/// composes over a type's parts keys it: its definition and whether each
/// parameter has the property: exact, and one of finitely many per definition.
type ShapeKey = (ShapeDef, SmallVec<[bool; 4]>);

/// What a walk knows of one application: it is being decided, at its
/// depth in the walk, what was decided, or a verdict that holds if the
/// application being decided at depth `read` turns out `cycle` too.
enum Verdict<T> {
    Deciding(usize),
    Decided(T),
    Provisional { read: usize, t: T },
}

/// Reusable memo for repeated structural type predicates (`may_hold_fn_in`,
/// `may_hold_fn_producer_in`, `may_hold_ref_in`, `reaches_out_in`) over a
/// shared `Env`.
#[doc(hidden)]
pub struct HoldsMemo(Verdicts<bool>);

impl Default for HoldsMemo {
    fn default() -> Self {
        Self::new()
    }
}

impl HoldsMemo {
    pub fn new() -> Self {
        Self(Verdicts::new())
    }
}

enum HoldsMode<'a> {
    Plain { walk_reps: bool },
    RefOnly,
    FnProducer(&'a mut HoldsMemo),
}

pub(super) struct Verdicts<T> {
    known: LPooled<AHashMap<ShapeKey, Verdict<T>>>,
    /// The provisional verdicts, each with the depth it was decided at.
    pending: LPooled<Vec<(ShapeKey, usize)>>,
    /// The number of applications being decided.
    depth: usize,
    /// The shallowest application being decided that the decision in
    /// progress read.
    read: usize,
    /// What a search found under the shared nodes it walked, and whether
    /// it looked a type reference up there, so a type that shares them (a
    /// DAG) is searched once: each node is held, so its address stays its
    /// own while the walk lasts.
    walked: PinnedNodeMap<(bool, bool)>,
    /// The judgment a ground cell keeps of this walk's finding beneath it.
    judgment: Option<Judgment>,
    /// Whether the walk looked a type reference up, whose expansion the
    /// env decides.
    looked_up: bool,
    /// The open cells the walk is beneath, by address: one that flows
    /// into itself holds there nothing it does not hold outside.
    beneath: SmallVec<[usize; 4]>,
}

impl<T> Verdicts<T> {
    pub(super) fn new() -> Self {
        Self {
            known: LPooled::take(),
            pending: LPooled::take(),
            depth: 0,
            read: usize::MAX,
            walked: PinnedNodeMap::new(),
            judgment: None,
            looked_up: false,
            beneath: SmallVec::new(),
        }
    }

    /// A walk whose finding beneath a ground cell the cell keeps as `j`.
    fn judging(j: Judgment) -> Self {
        Self { judgment: Some(j), ..Self::new() }
    }

    /// `search` beneath `t`, once a walk where it is a shared node. What
    /// it finds is found for good; that it finds nothing is kept only
    /// where it read no application still being decided, whose verdict
    /// it would rest on. Inside an application being decided only an
    /// application is kept: its parameters are all searched at every
    /// meeting, and the composites there are the definition's own.
    fn search_once(&mut self, t: &Type, search: impl FnOnce(&mut Self) -> bool) -> bool {
        let Some(k) = t.part_key() else {
            return search(self);
        };
        if let Some(&(found, looked_up)) = self.walked.get_key(k) {
            self.looked_up |= looked_up;
            return found;
        }
        let outer = mem::replace(&mut self.read, usize::MAX);
        let looked_outer = mem::replace(&mut self.looked_up, false);
        let found = search(self);
        let looked_up = self.looked_up;
        self.looked_up |= looked_outer;
        let kept = self.depth == 0 || matches!(t, Type::Ref(_));
        if kept && (found || self.read >= self.depth) {
            self.walked.insert_part_key(k, t, (found, looked_up));
        }
        self.read = self.read.min(outer);
        found
    }

    /// Settle the provisional verdicts that read the application decided
    /// at `depth` as `t`: refuted, every one decided inside it may have
    /// assumed it and is dropped; confirmed outright, those that read it
    /// first are decided; confirmed provisionally, they read what it read.
    fn settle(&mut self, depth: usize, refuted: bool, read: usize) {
        let mut i = 0;
        while i < self.pending.len() {
            let (k, at) = &self.pending[i];
            let Some(Verdict::Provisional { read: r, .. }) = self.known.get_mut(k) else {
                self.pending.swap_remove(i);
                continue;
            };
            if refuted && *at > depth {
                self.known.remove(k);
                self.pending.swap_remove(i);
            } else if *r < depth || refuted {
                i += 1;
            } else if read < depth {
                *r = read;
                i += 1;
            } else {
                let (k, _) = self.pending.swap_remove(i);
                if let Some(v) = self.known.get_mut(&k)
                    && let Verdict::Provisional { t, .. } =
                        mem::replace(v, Verdict::Deciding(0))
                {
                    *v = Verdict::Decided(t)
                }
            }
        }
    }
}

/// `decide` the application `k` once per walk. A repeat while it is being
/// decided answers `cycle`, an assumption that holds coinductively for
/// `k` itself; a decision that read the assumption of an application
/// further out answers `cycle` provisionally, since that application may
/// yet fail it, and is settled when that application is.
fn decide_once<T: Clone + PartialEq>(
    seen: &mut Verdicts<T>,
    k: ShapeKey,
    cycle: T,
    decide: impl FnOnce(&mut Verdicts<T>) -> T,
) -> T {
    match seen.known.get(&k) {
        Some(Verdict::Deciding(depth)) => {
            seen.read = seen.read.min(*depth);
            cycle
        }
        Some(Verdict::Provisional { read, t }) => {
            seen.read = seen.read.min(*read);
            t.clone()
        }
        Some(Verdict::Decided(t)) => t.clone(),
        None => {
            let depth = seen.depth;
            seen.depth += 1;
            seen.known.insert(k.clone(), Verdict::Deciding(depth));
            let outer = mem::replace(&mut seen.read, usize::MAX);
            let t = decide(seen);
            seen.depth -= 1;
            let refuted = t != cycle;
            seen.settle(depth, refuted, seen.read);
            if seen.read < depth && !refuted {
                seen.known.insert(
                    k.clone(),
                    Verdict::Provisional { read: seen.read, t: t.clone() },
                );
                seen.pending.push((k, depth));
            } else {
                seen.known.insert(k, Verdict::Decided(t.clone()));
            }
            seen.read = seen.read.min(outer);
            t
        }
    }
}

impl Type {
    fn check_cast_int(
        &self,
        env: &Env,
        seen: &mut Verdicts<Option<ArcStr>>,
    ) -> Result<()> {
        ensure_sufficient(|| self.check_cast_inner(env, seen))
    }

    fn check_cast_inner(
        &self,
        env: &Env,
        seen: &mut Verdicts<Option<ArcStr>>,
    ) -> Result<()> {
        match self {
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(t) => t.check_cast_int(env, seen),
                None => bail!("can't cast a value to a type constructor"),
            },
            Type::Hole => bail!("can't cast a value to a type constructor"),
            Type::Primitive(_) | Type::Any => Ok(()),
            Type::Fn(_) => bail!("can't cast a value to a function"),
            Type::Bottom => bail!("can't cast a value to bottom"),
            Type::Abstract { params, .. } => {
                params.iter().try_for_each(|p| p.check_cast_int(env, seen))
            }
            Type::TVar(_) => match self.deref_cloned() {
                Some(t) => t.check_cast_int(env, seen),
                None => bail!("can't cast a value to a free type variable"),
            },
            Type::Rigid(_) | Type::Scheme(_) => {
                bail!("can't cast a value to a free type variable")
            }
            Type::ByRef(..) => bail!("can't cast a reference"),
            Type::Ref(tr) => {
                let t = self.lookup_ref(env)?;
                let shape = tr
                    .params
                    .iter()
                    .map(|p| p.check_cast_int(env, seen).is_ok())
                    .collect();
                let Some(k) = tr.def_key().map(|k| (ShapeDef::Ref(k), shape)) else {
                    return t.check_cast_int(env, seen);
                };
                let refused = decide_once(seen, k, None, |seen| {
                    t.check_cast_int(env, seen)
                        .err()
                        .map(|e| ArcStr::from(format_compact!("{e:#}").as_str()))
                });
                match refused {
                    None => Ok(()),
                    Some(why) => bail!("{why}"),
                }
            }
            t => {
                let mut r = Ok(());
                t.for_each_child(&mut |c| {
                    if r.is_ok() {
                        r = c.check_cast_int(env, seen)
                    }
                });
                r
            }
        }
    }

    pub fn check_cast(&self, env: &Env) -> Result<()> {
        self.check_cast_int(env, &mut Verdicts::new())
    }

    /// Whether a part of this type reads a number exactly: an integer, a
    /// decimal, or a duration, or an abstract type, whose `Cast` reads what
    /// it likes.
    pub fn holds_exact_number(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Primitive(p) => {
                Some(p.intersects(Typ::integer() | Typ::Decimal | Typ::Duration))
            }
            Type::Abstract { .. } => Some(true),
            _ => None,
        })
    }

    /// Whether a value of this type can hold a reference, outside a
    /// function or an abstract type with no `Cast` implementation, which
    /// a cast never takes apart (one with an implementation may read its
    /// payload at its parameters). A cast refuses such a source: a
    /// reference names a cell, it is no data to read.
    #[doc(hidden)]
    pub fn holds_ref(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(..) => Some(true),
            Type::Fn(_) => Some(false),
            Type::Abstract { id, params } if !env.casts_type(*id, params) => Some(false),
            _ => None,
        })
    }

    /// Whether this type holds an untestable form whose type parameters,
    /// signature, or referent cannot be verified by a runtime test over `Any`.
    fn holds_untestable_test_form(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(Mutability::Mut, _) | Type::Fn(_) => Some(true),
            Type::ByRef(Mutability::Shared, inner) => {
                Some(!inner.contains(env, &Type::Any).unwrap_or(false))
            }
            Type::Abstract { id, params } => {
                Some(!params.is_empty() && !env.abstract_reps.contains_key(id))
            }
            _ => None,
        })
    }

    /// Whether a reference or untestable form this type test holds sits
    /// where `reaching` admits `Any`: there the test would take a value of
    /// another type with the same runtime form for its own.
    pub fn ref_over_any(&self, env: &Env, reaching: &Type) -> bool {
        fn widen_tvars(t: &Type) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_) => Some(Type::Any),
                t => t.cow_children(&mut widen_tvars),
            })
        }
        fn step_reaching<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => step_reaching(env, &b).map(|h| Cow::Owned(h.into_owned())),
                    None => Some(Cow::Borrowed(t)),
                },
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(f) => step_reaching(env, &f).map(|h| Cow::Owned(h.into_owned())),
                    None => Some(Cow::Borrowed(t)),
                },
                Type::Ref(_) => t.lookup_ref(env).ok().and_then(|u| {
                    step_reaching(env, &u).map(|h| Cow::Owned(h.into_owned()))
                }),
                Type::Hole | Type::Bound(_) => None,
                t => Some(Cow::Borrowed(t)),
            })
        }
        fn go(
            env: &Env,
            seen: &mut RepSeen,
            seen_tvars: &mut AHashSet<(Option<NodeKey>, usize)>,
            p: &Type,
            r: &Type,
        ) -> bool {
            ensure_sufficient(|| {
                let at = seen.pair_at(env, p, r);
                walk(seen, at, false, |seen| {
                    let (Some(p_head), Some(r_head)) =
                        (resolved_head(env, p), step_reaching(env, r))
                    else {
                        return false;
                    };
                    let p_ref = &*p_head;
                    let r_ref = &*r_head;
                    if let Type::Rigid(r) = r_ref {
                        let key = (p_ref.part_key(), r.slot_addr());
                        if !seen_tvars.insert(key) {
                            return false;
                        }
                        let bounds = r.typed_bounds(env);
                        let res = if bounds.is_empty() {
                            !(r.bounds().contains(&Type::Bound(Bound::NoError))
                                && error_only(env, p_ref))
                                && go(env, seen, seen_tvars, p_ref, &Type::Any)
                        } else {
                            bounds.iter().all(|b| go(env, seen, seen_tvars, p_ref, b))
                        };
                        seen_tvars.remove(&key);
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    if let Type::Scheme(sr) = r_ref {
                        let key = (p_ref.part_key(), sr.slot_addr());
                        if !seen_tvars.insert(key) {
                            return false;
                        }
                        let bounds = sr.typed_bounds(env);
                        let res = if bounds.is_empty() {
                            !(sr.bounds().contains(&Type::Bound(Bound::NoError))
                                && error_only(env, p_ref))
                                && go(env, seen, seen_tvars, p_ref, &Type::Any)
                        } else {
                            bounds.iter().all(|b| go(env, seen, seen_tvars, p_ref, b))
                        };
                        seen_tvars.remove(&key);
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    if let Type::TVar(tv) = r_ref {
                        let key = (p_ref.part_key(), tv.cell_addr());
                        if !seen_tvars.insert(key) {
                            return false;
                        }
                        let bounds = tv.typed_bounds(env);
                        let res = if bounds.is_empty() {
                            false
                        } else {
                            bounds.iter().all(|b| go(env, seen, seen_tvars, p_ref, b))
                        };
                        seen_tvars.remove(&key);
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    if let Type::App(c, arg) = r_ref {
                        let ctor_bounds = match &**c {
                            Type::Rigid(cv) => Some(cv.bounds()),
                            Type::Scheme(cv) => Some(cv.bounds()),
                            _ => None,
                        };
                        let res = if let Some(cbounds) = ctor_bounds {
                            let sealed: SmallVec<[crate::typ::TraitId; 2]> = cbounds
                                .iter()
                                .filter_map(|b| match b {
                                    Type::Ref(tr) => env.trait_of_ref(tr).filter(|id| {
                                        env.trait_def(*id).is_some_and(|td| td.sealed)
                                    }),
                                    _ => None,
                                })
                                .collect();
                            if sealed.is_empty() {
                                go(env, seen, seen_tvars, p_ref, &Type::Any)
                            } else {
                                sealed.iter().all(|id| {
                                    env.impls_of(*id).is_some_and(|list| {
                                        list.iter().any(|im| {
                                            let target = widen_tvars(&im.target)
                                                .unwrap_or_else(|| im.target.clone());
                                            target.fill_hole(arg).is_some_and(|filled| {
                                                go(env, seen, seen_tvars, p_ref, &filled)
                                            })
                                        })
                                    })
                                })
                            }
                        } else {
                            match p_ref {
                                Type::Map(pm) => {
                                    go(env, seen, seen_tvars, &pm.key, &Type::Any)
                                        || go(env, seen, seen_tvars, &pm.value, arg)
                                }
                                _ => Type::app_split(p_ref, env)
                                    .ok()
                                    .flatten()
                                    .is_some_and(|(_, pe)| {
                                        go(env, seen, seen_tvars, &pe, arg)
                                    }),
                            }
                        };
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    let found = seen
                        .once_pair(Some(p_ref), Some(r_ref), |seen| {
                            let hit = match (p_ref, r_ref) {
                                (_, Type::Any) => p_ref.holds_untestable_test_form(env),
                                (Type::Set(ps), _) => {
                                    ps.iter().any(|p| go(env, seen, seen_tvars, p, r_ref))
                                }
                                (_, Type::Set(rs)) => {
                                    rs.iter().any(|r| go(env, seen, seen_tvars, p_ref, r))
                                }
                                (Type::Tuple(ps), Type::Tuple(rs))
                                    if ps.len() == rs.len() =>
                                {
                                    ps.iter()
                                        .zip(rs.iter())
                                        .all(|(p, r)| p.may_pass_test(env, r))
                                        && ps
                                            .iter()
                                            .zip(rs.iter())
                                            .any(|(p, r)| go(env, seen, seen_tvars, p, r))
                                }
                                (Type::Array(p), Type::Array(r))
                                | (Type::List(p), Type::List(r))
                                | (Type::Error(p), Type::Error(r))
                                | (Type::ByRef(_, p), Type::ByRef(_, r)) => {
                                    go(env, seen, seen_tvars, p, r)
                                }
                                (Type::Array(pe), Type::Primitive(q))
                                    if q.contains(Typ::Array) =>
                                {
                                    go(env, seen, seen_tvars, pe, &Type::Any)
                                }
                                (Type::Error(pe), Type::Primitive(q))
                                    if q.contains(Typ::Error) =>
                                {
                                    go(env, seen, seen_tvars, pe, &Type::Any)
                                }
                                (Type::Map(pm), Type::Primitive(q))
                                    if q.contains(Typ::Map) =>
                                {
                                    go(env, seen, seen_tvars, &pm.key, &Type::Any)
                                        || go(
                                            env,
                                            seen,
                                            seen_tvars,
                                            &pm.value,
                                            &Type::Any,
                                        )
                                }
                                (
                                    Type::ByRef(..) | Type::Fn(_) | Type::Abstract { .. },
                                    Type::Primitive(q),
                                ) if q.contains(Typ::Abstract) => {
                                    p_ref.holds_untestable_test_form(env)
                                }
                                (Type::Struct(ps), Type::Struct(rs))
                                    if ps.len() == rs.len()
                                        && ps.iter().zip(rs.iter()).all(
                                            |((n, p, _), (m, r, _))| {
                                                n == m && p.may_pass_test(env, r)
                                            },
                                        ) =>
                                {
                                    ps.iter().zip(rs.iter()).any(
                                        |((_, p, _), (_, r, _))| {
                                            go(env, seen, seen_tvars, p, r)
                                        },
                                    )
                                }
                                (Type::Variant(pt, ps, _), Type::Variant(rt, rs, _))
                                    if pt == rt && ps.len() == rs.len() =>
                                {
                                    ps.iter()
                                        .zip(rs.iter())
                                        .all(|(p, r)| p.may_pass_test(env, r))
                                        && ps
                                            .iter()
                                            .zip(rs.iter())
                                            .any(|(p, r)| go(env, seen, seen_tvars, p, r))
                                }
                                (Type::Map(p), Type::Map(r)) => {
                                    go(env, seen, seen_tvars, &p.key, &r.key)
                                        || go(env, seen, seen_tvars, &p.value, &r.value)
                                }
                                _ => false,
                            };
                            hit.then_some(())
                        })
                        .is_some();
                    seen.keep(Some(p_head));
                    seen.keep(Some(r_head));
                    found
                })
            })
        }
        self.holds_untestable_test_form(env)
            && go(env, &mut RepSeen::default(), &mut LPooled::take(), self, reaching)
    }

    /// Whether `_`, bottom, stands in this type outside a function type,
    /// through the definitions it names.
    pub fn holds_bottom(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Bottom => Some(true),
            Type::Fn(_) => Some(false),
            _ => None,
        })
    }

    /// Whether the type holds `Any` or an open cell anywhere: a part a
    /// value-level predicate cannot be decided of.
    #[doc(hidden)]
    pub fn holds_unknown(&self, env: &Env) -> bool {
        self.holds_unknown_in(env, &mut Verdicts::judging(Judgment::HoldsUnknown))
    }

    /// Whether a value of this type can hold a function outside an
    /// abstract type: a runtime type test tells a function from a value
    /// but not one signature from another.
    #[doc(hidden)]
    pub fn holds_fn(&self, env: &Env) -> bool {
        self.holds_fn_in(env, &mut Verdicts::judging(Judgment::HoldsFn))
    }

    fn holds_fn_in(&self, env: &Env, seen: &mut Verdicts<bool>) -> bool {
        self.holds(env, seen, &|t| match t {
            Type::Fn(_) => Some(true),
            Type::Abstract { .. } => Some(false),
            _ => None,
        })
    }

    /// Whether a value of this type can hold a function anywhere a union
    /// dispatch's runtime `select` would have to test — including inside the
    /// type arguments of a parameterized abstract type (`Bx<fn(...)>`), while
    /// parameterless `Abstract<fn(...)>` tests its nominal tag alone.
    #[doc(hidden)]
    pub fn dispatch_holds_fn(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Fn(_) => Some(true),
            _ => None,
        })
    }

    /// Whether a value of this type may hold a function anywhere, an
    /// abstract type's payload included.
    #[doc(hidden)]
    pub fn may_hold_fn(&self, env: &Env) -> bool {
        self.may_hold_fn_in(env, &mut HoldsMemo::new())
    }

    /// [`Self::may_hold_fn`], sharing cached node verdicts across queries over
    /// the same `env`.
    #[doc(hidden)]
    pub fn may_hold_fn_in(&self, env: &Env, seen: &mut HoldsMemo) -> bool {
        self.holds_in(env, &mut seen.0, &mut HoldsMode::Plain { walk_reps: true }, &|t| {
            match t {
                Type::Fn(_)
                | Type::Any
                | Type::Hole
                | Type::Param(_)
                | Type::Local(_)
                | Type::Rigid(_)
                | Type::Scheme(_) => Some(true),
                Type::TVar(tv) if tv.binding().is_none() => Some(true),
                Type::Bound(b) => Some(match b {
                    Bound::Data
                    | Bound::OneNumber
                    | Bound::Ordered
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData => false,
                    Bound::Function
                    | Bound::Concrete
                    | Bound::Singleton
                    | Bound::NoError
                    | Bound::NoFun
                    | Bound::Discernible => true,
                }),
                _ => None,
            }
        })
    }

    /// Whether a value of this type may be or contain a function whose return
    /// type may hold a function.
    #[doc(hidden)]
    pub fn may_hold_fn_producer(&self, env: &Env) -> bool {
        self.may_hold_fn_producer_in(env, &mut HoldsMemo::new(), &mut HoldsMemo::new())
    }

    /// [`Self::may_hold_fn_producer`], sharing cached node verdicts across
    /// queries over the same `env`.
    #[doc(hidden)]
    pub fn may_hold_fn_producer_in(
        &self,
        env: &Env,
        seen: &mut HoldsMemo,
        fn_seen: &mut HoldsMemo,
    ) -> bool {
        self.holds_in(env, &mut seen.0, &mut HoldsMode::FnProducer(fn_seen), &|t| match t
        {
            Type::Any
            | Type::Hole
            | Type::Param(_)
            | Type::Local(_)
            | Type::Rigid(_)
            | Type::Scheme(_) => Some(true),
            Type::Bottom | Type::Primitive(_) => Some(false),
            Type::TVar(tv) if tv.binding().is_none() => Some(true),
            Type::App(c, a) if Type::app_filled(c, a).is_none() => Some(true),
            Type::Bound(b) => Some(!matches!(
                b,
                Bound::Data
                    | Bound::OneNumber
                    | Bound::Ordered
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
            )),
            _ => None,
        })
    }

    /// Whether a value of this type may hold a reference (or a function
    /// returning one), conservatively treating open/unresolved shapes as true.
    #[doc(hidden)]
    pub fn may_hold_ref_in(&self, env: &Env, seen: &mut HoldsMemo) -> bool {
        self.holds_in(env, &mut seen.0, &mut HoldsMode::RefOnly, &|t| match t {
            Type::ByRef(..)
            | Type::Any
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Local(_) => Some(true),
            Type::Bottom | Type::Primitive(_) | Type::Hole => Some(false),
            Type::TVar(tv) if tv.binding().is_none() => Some(true),
            Type::App(c, a) if Type::app_filled(c, a).is_none() => Some(true),
            Type::Bound(b) => Some(!matches!(
                b,
                Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
                    | Bound::Singleton
                    | Bound::OneNumber
            )),
            _ => None,
        })
    }

    pub(super) fn holds_unknown_in(&self, env: &Env, seen: &mut Verdicts<bool>) -> bool {
        self.holds(env, seen, &|t| match t {
            Type::Any | Type::Rigid(_) | Type::Scheme(_) => Some(true),
            Type::TVar(tv) if tv.binding().is_none() => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold a reference, a function or
    /// `Any` anywhere: what a builtin given one may reach through.
    #[doc(hidden)]
    pub fn reaches_out(&self, env: &Env) -> bool {
        self.reaches_out_in(env, &mut HoldsMemo::new())
    }

    /// [`Self::reaches_out`], sharing cached node verdicts across queries over
    /// the same `env`.
    #[doc(hidden)]
    pub fn reaches_out_in(&self, env: &Env, seen: &mut HoldsMemo) -> bool {
        self.holds(env, &mut seen.0, &|t| match t {
            Type::ByRef(..) | Type::Fn(_) | Type::Any => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold an abstract value, whose
    /// core-trait impls (`Eq`, `Ord`, `Display`) a comparison or a print
    /// runs.
    #[doc(hidden)]
    pub fn holds_abstract(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::judging(Judgment::HoldsAbstract), &|t| match t {
            Type::Abstract { .. } | Type::Any => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold an abstract value that
    /// crosses no data: a Rust-backed one, or a Graphix one with no `Cast`
    /// implementation. No cast or read reaches one and no writer writes
    /// it.
    pub fn holds_uncastable(&self, env: &Env) -> bool {
        self.uncastable(env).is_some()
    }

    /// Whether `Data ⊇ self` holds as the type stands: no reference, no
    /// function and no abstract type [`Self::holds_uncastable`] refuses;
    /// open cells hold (a bind hands them the conjunct).
    pub(crate) fn data_holds(&self, env: &Env) -> bool {
        !self.holds_beyond_data(env, false, &[])
    }

    /// Whether `Concrete ⊇ self` holds as the type stands: [`Self::data_holds`]
    /// and no ⊥ (a value read from data can't be any of them), judged
    /// through type references; bound cells by their bindings, open cells
    /// admitted.
    pub(crate) fn concrete_holds(&self, env: &Env) -> bool {
        self.concrete_holds_except(env, &[])
    }

    /// [`Self::concrete_holds`], treating any `TVar` whose address is in
    /// `open` as still open even if bound to ⊥ by a unification probe.
    pub(crate) fn concrete_holds_except(&self, env: &Env, open: &[usize]) -> bool {
        !self.holds_beyond_data(env, true, open)
    }

    /// Whether some part of this type is no data: a reference, a function,
    /// an abstract type with no cast, or, with `bottom`, ⊥.
    fn holds_beyond_data(&self, env: &Env, bottom: bool, open: &[usize]) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(..) | Type::Fn(_) => Some(true),
            Type::TVar(tv) if bottom && open.contains(&tv.cell_addr()) => Some(false),
            Type::Bottom => bottom.then_some(true),
            Type::Abstract { id, params } if !env.casts_type(*id, params) => Some(true),
            _ => None,
        })
    }

    /// The first abstract type [`Self::holds_uncastable`] finds.
    pub fn uncastable(&self, env: &Env) -> Option<Type> {
        self.uncastable_but(env, &|_| false)
    }

    /// Every abstract type this type names, through its definitions.
    pub(crate) fn abstract_ids(&self, env: &Env, out: &mut Vec<AbstractId>) {
        let out = std::cell::RefCell::new(out);
        self.holds(env, &mut Verdicts::new(), &|t| {
            if let Type::Abstract { id, .. } = t {
                out.borrow_mut().push(*id);
            }
            None
        });
    }

    /// [`Self::uncastable`], passing over the abstract types `skip` says.
    pub(crate) fn uncastable_but(
        &self,
        env: &Env,
        skip: &dyn Fn(AbstractId) -> bool,
    ) -> Option<Type> {
        let found = std::cell::RefCell::new(None);
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Abstract { id, params }
                if !env.casts_type(*id, params) && !skip(*id) =>
            {
                *found.borrow_mut() = Some(t.clone());
                Some(true)
            }
            _ => None,
        });
        found.into_inner()
    }

    /// Whether some part of this type is one `leaf` says yes to; `leaf`
    /// stops the walk at a part it decides.
    fn holds(
        &self,
        env: &Env,
        seen: &mut Verdicts<bool>,
        leaf: &dyn Fn(&Type) -> Option<bool>,
    ) -> bool {
        self.holds_in(env, seen, &mut HoldsMode::Plain { walk_reps: false }, leaf)
    }

    fn holds_in(
        &self,
        env: &Env,
        seen: &mut Verdicts<bool>,
        mode: &mut HoldsMode<'_>,
        leaf: &dyn Fn(&Type) -> Option<bool>,
    ) -> bool {
        ensure_sufficient(|| {
            #[cfg(test)]
            HOLDS_STEPS.with(|n| n.set(n.get() + 1));
            if let Some(v) = leaf(self) {
                return v;
            }
            let walk_reps = !matches!(mode, HoldsMode::Plain { walk_reps: false });
            let unknown_ref =
                matches!(mode, HoldsMode::RefOnly | HoldsMode::FnProducer(_));
            match self {
                // with no application in progress, what a ground cell's
                // binding holds rests on nothing the walk assumed
                Type::TVar(tv)
                    if seen.depth == 0
                        && let Some(j) = seen.judgment
                        && let Some(found) = tv.ground_holds(j, |b| {
                            let outer = mem::replace(&mut seen.looked_up, false);
                            let found = b.holds_in(env, seen, mode, leaf);
                            let keep = !seen.looked_up;
                            seen.looked_up |= outer;
                            (found, keep)
                        }) =>
                {
                    found
                }
                // an open cell will hold what bounds it from below
                Type::TVar(tv) => match self.deref_cloned() {
                    Some(t) => t.holds_in(env, seen, mode, leaf),
                    None => tv.open_cell().is_some_and(|c| {
                        let addr = c.cell_addr();
                        if seen.beneath.contains(&addr) {
                            return false;
                        }
                        seen.beneath.push(addr);
                        let found = c
                            .cell_lower()
                            .iter()
                            .any(|l| l.holds_in(env, seen, mode, leaf));
                        seen.beneath.pop();
                        found
                    }),
                },
                Type::Rigid(r) => {
                    let addr = r.slot_addr();
                    if seen.beneath.contains(&addr) {
                        return false;
                    }
                    seen.beneath.push(addr);
                    let found =
                        r.lower().iter().any(|l| l.holds_in(env, seen, mode, leaf));
                    seen.beneath.pop();
                    found
                }
                Type::Scheme(sr) => {
                    let addr = sr.slot_addr();
                    if seen.beneath.contains(&addr) {
                        return false;
                    }
                    seen.beneath.push(addr);
                    let found =
                        sr.lower().iter().any(|l| l.holds_in(env, seen, mode, leaf));
                    seen.beneath.pop();
                    found
                }
                // an open constructor is unknown like an open cell: its
                // argument decides
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(f) => f.holds_in(env, seen, mode, leaf),
                    None => a.holds_in(env, seen, mode, leaf),
                },
                Type::Fn(ft) if !matches!(mode, HoldsMode::Plain { .. }) => match mode {
                    HoldsMode::RefOnly => seen.search_once(self, |seen| {
                        ft.rtype.holds_in(env, seen, mode, leaf)
                    }),
                    HoldsMode::FnProducer(fn_seen) => {
                        ft.rtype.may_hold_fn_in(env, fn_seen)
                    }
                    HoldsMode::Plain { .. } => unreachable!(),
                },
                Type::Abstract { id, params } if walk_reps => {
                    seen.search_once(self, |seen| {
                        if params.iter().any(|p| p.holds_in(env, seen, mode, leaf)) {
                            return true;
                        }
                        let Some(rep) = env.abstract_reps.get(id) else {
                            return false;
                        };
                        seen.looked_up = true;
                        let shape: SmallVec<[bool; 4]> = match mode {
                            HoldsMode::FnProducer(fn_seen) => params
                                .iter()
                                .map(|p| p.may_hold_fn_in(env, fn_seen))
                                .collect(),
                            _ => SmallVec::new(),
                        };
                        decide_once(
                            seen,
                            (ShapeDef::Abstract(*id), shape),
                            false,
                            |seen| {
                                rep.instantiate_with(params)
                                    .holds_in(env, seen, mode, leaf)
                            },
                        )
                    })
                }
                Type::Ref(tr) => seen.search_once(self, |seen| {
                    seen.looked_up = true;
                    let Some(resolved) = tr.resolve_in(env) else {
                        return unknown_ref;
                    };
                    if tr.params.len() != resolved.params().len() {
                        return unknown_ref;
                    }
                    let mut shape: SmallVec<[bool; 4]> = SmallVec::new();
                    for p in tr.params.iter() {
                        shape.push(p.holds_in(env, seen, mode, leaf));
                        if let HoldsMode::FnProducer(fn_seen) = mode {
                            shape.push(p.may_hold_fn_in(env, fn_seen));
                        }
                    }
                    decide_once(
                        seen,
                        (ShapeDef::Ref(resolved.def_key()), shape),
                        false,
                        |seen| {
                            let Ok(t) = self.lookup_ref(env) else {
                                return unknown_ref;
                            };
                            t.holds_in(env, seen, mode, leaf)
                        },
                    )
                }),
                t => seen.search_once(t, |seen| {
                    let mut r = false;
                    t.for_each_child(&mut |c| r = r || c.holds_in(env, seen, mode, leaf));
                    r
                }),
            }
        })
    }

    /// Refuse statically when `src` forces an abstract value with no `Cast`
    /// implementation into a part of `self` that does not admit it directly.
    pub fn check_cast_from(&self, env: &Env, src: &Type) -> Result<()> {
        if let Some(bad) = uncastable_source(
            env,
            &mut RepSeen::default(),
            &mut SmallVec::new(),
            self,
            src,
        ) {
            format_with_flags(PrintFlag::DerefTVars, || {
                bail!("can't cast {src} to {self}: {bad} has no Cast implementation")
            })?
        }
        Ok(())
    }
}

/// Whether a part of each type a [`map_refs`] walk meets can hold a
/// reference, decided once per type.
type HoldsRef = AHashMap<Type, bool>;

fn map_refs(
    env: &Env,
    holds: &mut HoldsRef,
    t: &Type,
    v: &Value,
    f: &mut dyn FnMut(&Value) -> Value,
) -> Value {
    ensure_sufficient(|| {
        let refs = match holds.get(t) {
            Some(r) => *r,
            None => {
                let r = compared_ref(env, &mut Expanded::default(), t, CoreTrait::Eq);
                holds.insert(t.clone(), r);
                r
            }
        };
        if !refs {
            return v.clone();
        }
        let Some(t) = resolved_head(env, t) else { return v.clone() };
        let t = &*t;
        let mut each = |ts: &mut dyn Iterator<Item = (&Type, &Value)>| {
            let vs: LPooled<Vec<Value>> =
                Iterator::map(&mut &mut *ts, |(t, v)| map_refs(env, holds, t, v, f))
                    .collect();
            vs
        };
        match (t, v) {
            (Type::Any, v) => map_any_refs(env, holds, v, f).unwrap_or_else(|| v.clone()),
            (Type::Primitive(p), v) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                map_any_refs(env, holds, v, f).unwrap_or_else(|| v.clone())
            }
            (Type::ByRef(..), v) => f(v),
            (Type::Set(ts), v) => match member_of(env, ts, v) {
                Some(i) => map_refs(env, holds, &ts[i], v, f),
                None => v.clone(),
            },
            (Type::Error(e), Value::Error(x)) => {
                Value::Error(map_refs(env, holds, e, x, f).into())
            }
            (Type::Array(e), v) if let Some(x) = rep::array_elems(v) => {
                let mut vs = each(&mut x.iter().map(|v| (&**e, v)));
                Value::Array(ValArray::from_iter_exact(vs.drain(..)))
            }
            (Type::List(e), v) => {
                let vs: LPooled<Vec<Value>> = list::Iter::new(v.clone())
                    .map(|v| map_refs(env, holds, e, &v, f))
                    .collect();
                list::from_iter(vs.iter().cloned())
            }
            (Type::Tuple(ts), v)
                if let Some(x) = rep::tuple_elems(v)
                    && x.len() == ts.len() =>
            {
                let mut vs = each(&mut ts.iter().zip(x.iter()));
                rep::tuple(vs.drain(..))
            }
            (Type::Variant(tag, ts, _), v)
                if let Some((_, x)) = rep::variant(v)
                    && !x.is_empty()
                    && x.len() == ts.len() =>
            {
                let mut vs = each(&mut ts.iter().zip(x.iter()));
                rep::make_variant(tag.clone(), vs.drain(..))
            }
            (Type::Struct(fs), v)
                if let Some(x) = rep::struct_fields(v)
                    && x.len() == fs.len() =>
            {
                let mut vs: LPooled<Vec<Value>> = fs
                    .iter()
                    .zip(x.iter())
                    .map(|((_, t, _), field)| match rep::field(field) {
                        Some((n, v)) => {
                            rep::make_field(n.clone(), map_refs(env, holds, t, v, f))
                        }
                        None => field.clone(),
                    })
                    .collect();
                rep::structure_of_fields(vs.drain(..))
            }
            (Type::Map(t), Value::Map(m)) => {
                Value::Map(rep::build_map(m.into_iter().map(|(k, v)| {
                    (
                        map_refs(env, holds, &t.key, k, f),
                        map_refs(env, holds, &t.value, v, f),
                    )
                })))
            }
            (Type::Abstract { id, params }, v)
                if let Some(g) = abstract_value::get(v)
                    && g.id == *id
                    && let Some(rep) = reference_rep(env, *id, params, CoreTrait::Eq) =>
            {
                let payload = map_refs(env, holds, &rep, &g.payload, f);
                g.with_payload(payload)
            }
            (_, v) => v.clone(),
        }
    })
}

fn map_any_refs(
    env: &Env,
    holds: &mut HoldsRef,
    v: &Value,
    f: &mut dyn FnMut(&Value) -> Value,
) -> Option<Value> {
    ensure_sufficient(|| {
        if crate::reference::cell(v).is_some() {
            return Some(f(v));
        }
        if let Some(g) = abstract_value::get(v) {
            let rep = reference_rep(env, g.id, &g.params, CoreTrait::Eq)?;
            if !compared_ref(env, &mut Expanded::default(), &rep, CoreTrait::Eq) {
                return None;
            }
            let payload = map_refs(env, holds, &rep, &g.payload, f);
            return Some(g.with_payload(payload));
        }
        rep::map_parts(v, &mut |v| Ok::<_, Infallible>(map_any_refs(env, holds, v, f)))
            .unwrap_or_else(|never| match never {})
    })
}

impl Type {
    /// Whether comparing values of this type meets a reference: `==`
    /// compares such values by [`Self::map_refs`].
    pub fn compares_refs(&self, env: &Env) -> bool {
        compared_ref(env, &mut Expanded::default(), self, CoreTrait::Eq)
    }

    pub fn orders_refs(&self, env: &Env) -> bool {
        compared_ref(env, &mut Expanded::default(), self, CoreTrait::Ord)
    }

    /// `v`, a value of this type, with each reference a comparison meets
    /// replaced by `f` of it.
    pub fn map_refs(
        &self,
        env: &Env,
        v: &Value,
        f: &mut dyn FnMut(&Value) -> Value,
    ) -> Value {
        map_refs(env, &mut LPooled::take(), self, v, f)
    }

    pub(crate) fn abstract_bottom_below(
        env: &Env,
        id: &AbstractId,
        i: usize,
        x: &Type,
    ) -> bool {
        crate::typ::bounds::bottom_below(env, id, i, x)
    }
}
