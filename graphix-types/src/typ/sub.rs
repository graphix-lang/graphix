//! Unified structural subtyping (`sub <= sup`): every value of `sub` is a
//! value of `sup`.
//!
//! One engine (`step`, `unfolded_variance`, `relate_fn_core`) serves both
//! modes via static dispatch on [`SubMode`]:
//! - [`Decided`]: read-only subtyping over decided types (`holds`,
//!   `holds_sealed`, `holds_fn`), with local quantifier skolemization /
//!   instantiation, coinductive name & cell-pair assumptions, and container
//!   distribution over unions.
//! - [`super::bounds::Solving`]: constraint-recording subtyping during
//!   inference, routing open cells, deferred union choices, and type-directed
//!   bounds while sharing every structural, `App`, `Abstract` (D50), `Ref`
//!   variance, and `FnType` rule with `Decided`.

use super::{
    AbstractId, Bound, CoreTrait, DefSlice, DefaultType, FnArgKind, FnArgType, FnType,
    Mutability, PinnedKeySet, PinnedNodeMap, PinnedNodeSet, RigidGroup, TraitId, Type,
    TypeDefId, TypeRef, setops::strictly_identical, tvar::RigidCheck, variance,
};
use crate::{
    TypArc, TypSlice, dbgenv::graphix_dbg_bind, env::Env, expr::Told,
    stack::ensure_sufficient,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, ops::ControlFlow};

/// Subtyping outcome error: structural mismatch allocates nothing during
/// `Decided` checks or `Solving` probes; `MismatchAt` carries the leaf pair
/// only for top-level `Solving` diagnostics; `Error` carries an explicit
/// diagnostic or limit error.
pub(crate) enum SubErr {
    Mismatch,
    MismatchAt(Box<(Type, Type)>),
    Message(anyhow::Error),
    Error(anyhow::Error),
}

pub(crate) type SubResult<T = ()> = std::result::Result<T, SubErr>;

impl From<anyhow::Error> for SubErr {
    fn from(e: anyhow::Error) -> Self {
        Self::Error(e)
    }
}

/// Policy differences between `Decided` and `Solving` in [`relate_fn_core`].
pub(crate) enum FnPolicy<'a> {
    Decided,
    Solving {
        signature: bool,
        decl_sig: bool,
        allow_known_defaults: bool,
        leaves: &'a [ArcStr],
    },
}

/// Mode-specific hooks for the unified subtyping engine (`sub <= sup`).
pub(crate) trait SubMode: Sized {
    /// Mode-specific fast path before preparing `raw_sub`/`raw_sup` (used by
    /// `Solving` when `self.signature` matches two `Type::Fn` directly).
    fn fast_fn_sig(
        &mut self,
        _env: &Env,
        _sub: &Type,
        _sup: &Type,
    ) -> SubResult<Option<()>> {
        Ok(None)
    }

    /// Dereference top bindings / local quantifier substitutions and fill
    /// concrete `Type::App` applications.
    fn prepare(&mut self, env: &Env, t: &Type) -> SubResult<Type>;

    /// Mode-specific hook right after `prepare`, before base cases (used by
    /// `Solving` for `decl_sig` and `one_node` fast path).
    fn pre_base(
        &mut self,
        _env: &Env,
        _sub: &Type,
        _sup: &Type,
    ) -> SubResult<Option<()>> {
        Ok(None)
    }

    /// Recurse on `sub <= sup`.
    fn sub(&mut self, env: &Env, sub: &Type, sup: &Type) -> SubResult;

    /// Invariant equality `a == b`.
    fn equal(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult;

    /// Run `f` speculatively, rolling back state on failure.
    fn try_sub(&mut self, f: impl FnOnce(&mut Self) -> SubResult) -> SubResult<bool>;

    /// Construct a structural mismatch error for `sub </= sup`.
    fn mismatch(&self, sub: &Type, sup: &Type) -> SubErr;

    /// Track non-generic open cells inside `t` when short-circuiting.
    fn track(&mut self, _t: &Type) {}

    /// Handle mode-specific cells / non-rigid variables / fast paths before
    /// trait & structural dispatch.
    fn handle_cells(
        &mut self,
        env: &Env,
        sub: &Type,
        sup: &Type,
        raw_sup: &Type,
    ) -> SubResult<Option<()>>;

    /// Check `sub <= Bound(bound)`.
    fn relate_bound(&mut self, env: &Env, sub: &Type, bound: Bound) -> SubResult;

    /// Check `sub <= sup` where `sup` is trait reference `tid`.
    fn relate_trait(
        &mut self,
        env: &Env,
        sub: &Type,
        sup: &Type,
        tid: TraitId,
    ) -> SubResult;

    /// Check `sub <= Set(ms)` (`sup` is the union).
    fn below_union(
        &mut self,
        env: &Env,
        sub: &Type,
        ms: &[Type],
        sup: &Type,
    ) -> SubResult;

    /// Relate `sub <= sup` where at least one side is a non-trait `Type::Ref`.
    fn unfolded(&mut self, env: &Env, sub: &Type, sup: &Type) -> SubResult;

    /// Relate `Fn(sub) <= Fn(sup)`.
    fn relate_fn(&mut self, env: &Env, sub: &FnType, sup: &FnType) -> SubResult;

    /// Cycle guard for expanding a rigid variable's upper bounds.
    fn push_through(&mut self, addr: usize) -> bool;
    fn pop_through(&mut self);

    /// Called by [`relate_fn_core`] when a direct call omits a defaulted label.
    fn omitted(&mut self, _env: &Env, _name: &ArcStr, _a: &FnArgType) -> SubResult {
        Ok(())
    }

    /// Enrich a parameter mismatch error in `Solving` (`takes_nothing`).
    fn enrich_param_err(&self, _env: &Env, _fa: &Type, _ga: &Type, e: SubErr) -> SubErr {
        e
    }

    /// Whether `t` (already prepared / shallow-derefed) is a bare open cell
    /// that accepts arbitrary types into itself.
    fn is_bare_open(&self, _t: &Type) -> bool {
        false
    }

    /// Whether `t` (a non-trait `Type::Ref`) might expand to a union or bare
    /// open cell.
    fn may_hide_open(&self, _t: &Type) -> bool {
        false
    }

    /// Expand a single `Type::Ref` using this mode's rules (`lookup_ref` in
    /// `Solving`, `expand` in `Decided`).
    fn expand_one_ref(&mut self, env: &Env, t: &Type) -> SubResult<Option<Type>> {
        Ok(Some(t.lookup_ref(env)?))
    }
}

/// One structural subtyping step (`raw_sub <= raw_sup`) shared by `Decided`
/// and `Solving`.
pub(crate) fn step<M: SubMode>(
    m: &mut M,
    env: &Env,
    raw_sub: &Type,
    raw_sup: &Type,
) -> SubResult {
    if m.fast_fn_sig(env, raw_sub, raw_sup)?.is_some() {
        return Ok(());
    }
    let sub = m.prepare(env, raw_sub)?;
    let sup = m.prepare(env, raw_sup)?;
    if m.pre_base(env, &sub, &sup)?.is_some() {
        return Ok(());
    }
    match (&sub, &sup) {
        (Type::TVar(x), Type::TVar(y)) if x.same_cell(y) => return Ok(()),
        (Type::Rigid(x), Type::Rigid(y)) if x.same_rigid(y) => return Ok(()),
        (Type::Scheme(x), Type::Scheme(y)) if x.same_scheme(y) => return Ok(()),
        (Type::Param(x), Type::Param(y)) if x == y => return Ok(()),
        (Type::Bottom, _) => {
            m.track(&sup);
            return Ok(());
        }
        (_, Type::Any) => {
            m.track(&sub);
            return Ok(());
        }
        (Type::Hole, Type::Hole) => return Ok(()),
        (Type::Hole, _) | (_, Type::Hole) => return Err(m.mismatch(&sub, &sup)),
        (Type::Ref(tr), Type::Bound(_)) if env.trait_of_ref(tr).is_some() => {
            return Err(m.mismatch(&sub, &sup));
        }
        (_, Type::Bound(p)) => return m.relate_bound(env, &sub, *p),
        (Type::Bound(_), _) => return Err(m.mismatch(&sub, &sup)),
        _ => (),
    }
    if m.handle_cells(env, &sub, &sup, raw_sup)?.is_some() {
        return Ok(());
    }
    // A trait on `sup` judges a union `sub` as a whole (checking collisions,
    // crossings, and `self` beyond receiver) before any left-union split.
    if let Type::Ref(tr) = &sup
        && let Some(tid) = env.trait_of_ref(tr)
    {
        return m.relate_trait(env, &sub, &sup, tid);
    }
    if let Type::Set(ms) = &sub {
        return ms.iter().try_for_each(|elem| m.sub(env, elem, &sup));
    }
    // A trait on `sub` fits `Any` (above), a supertrait (above), or a union
    // containing one (`below_union`).
    if let Type::Ref(tr) = &sub
        && env.trait_of_ref(tr).is_some()
    {
        return match &sup {
            Type::Set(ms) => m.below_union(env, &sub, ms, &sup),
            _ => Err(m.mismatch(&sub, &sup)),
        };
    }
    match (&sub, &sup) {
        (Type::Ref(_), Type::App(c, y)) => {
            return relate_ref_app_left(m, env, &sub, c, y, &sup);
        }
        (Type::App(c, x), Type::Ref(_)) => {
            return relate_ref_app_right(m, env, c, x, &sup, &sub);
        }
        (Type::Ref(_), Type::Set(ms))
            if Type::app_split(&sub, env)?.is_some() && union_holds_app(env, ms)? =>
        {
            return m.below_union(env, &sub, ms, &sup);
        }
        (Type::Ref(ra), Type::Ref(rb))
            if ra.def_key_peek(env) != rb.def_key_peek(env)
                && Type::app_split(&sub, env)?.is_some()
                && ref_holds_app_union(env, &sup)? =>
        {
            return match m.expand_one_ref(env, &sup)? {
                Some(esup) => m.sub(env, &sub, &esup),
                None => Err(m.mismatch(&sub, &sup)),
            };
        }
        (Type::Ref(_), _) | (_, Type::Ref(_)) => return m.unfolded(env, &sub, &sup),
        _ => (),
    }
    // Only rigid/quantified variables reach here in both modes.
    match &sup {
        Type::Rigid(w) if above_lower(m, env, &sub, &sup, &w.lower())? => return Ok(()),
        Type::Scheme(w) if above_lower(m, env, &sub, &sup, &w.lower())? => return Ok(()),
        Type::TVar(w) if above_lower(m, env, &sub, &sup, &w.cell_lower())? => {
            return Ok(());
        }
        _ => (),
    }
    match &sub {
        Type::Rigid(v) => {
            return below_upper(
                m,
                env,
                &sub,
                &sup,
                v.slot_addr(),
                &v.bounds(),
                |_, e| Ok(matches!(&*decided(e), Type::Rigid(w) if w.same_rigid(v))),
            );
        }
        Type::Scheme(v) => {
            return below_upper(
                m,
                env,
                &sub,
                &sup,
                v.slot_addr(),
                &v.bounds(),
                |_, e| Ok(matches!(&*decided(e), Type::Scheme(w) if w.same_scheme(v))),
            );
        }
        Type::TVar(v) => {
            let bounds = v.cell_above();
            return below_upper(m, env, &sub, &sup, v.cell_addr(), &bounds, |m, e| {
                Ok(matches!(m.prepare(env, e)?, Type::TVar(ref w) if w.same_cell(v)))
            });
        }
        _ => (),
    }
    if let Type::Set(ms) = &sup {
        return m.below_union(env, &sub, ms, &sup);
    }
    match (&sub, &sup) {
        (Type::Array(x), Type::Array(y))
        | (Type::List(x), Type::List(y))
        | (Type::Error(x), Type::Error(y))
        | (Type::ByRef(_, x), Type::ByRef(Mutability::Shared, y)) => m.sub(env, x, y),
        (Type::ByRef(Mutability::Mut, x), Type::ByRef(Mutability::Mut, y)) => {
            m.equal(env, x, y)
        }
        (Type::App(c, x), Type::App(d, y)) => {
            m.equal(env, c, d)?;
            m.equal(env, x, y)
        }
        (_, Type::App(c, y)) => match Type::app_split(&sub, env)? {
            Some((ctor, arg)) => {
                m.sub(env, &ctor, c)?;
                match ctor.fill_hole(y) {
                    Some(filled) => m.sub(env, &sub, &filled),
                    None => m.equal(env, &arg, y),
                }
            }
            None => Err(m.mismatch(&sub, &sup)),
        },
        (Type::App(c, x), _) => match Type::app_split(&sup, env)? {
            Some((ctor, arg)) => {
                m.sub(env, c, &ctor)?;
                match ctor.fill_hole(x) {
                    Some(filled) => m.sub(env, &filled, &sup),
                    None => m.equal(env, x, &arg),
                }
            }
            None => Err(m.mismatch(&sub, &sup)),
        },
        (Type::Map(m0), Type::Map(m1)) => {
            m.sub(env, &m0.key, &m1.key)?;
            m.sub(env, &m0.value, &m1.value)
        }
        (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
            for (x, y) in xs.iter().zip(ys.iter()) {
                m.sub(env, x, y)?;
            }
            Ok(())
        }
        (Type::Variant(t0, xs, _), Type::Variant(t1, ys, _))
            if t0 == t1 && xs.len() == ys.len() =>
        {
            for (x, y) in xs.iter().zip(ys.iter()) {
                m.sub(env, x, y)?;
            }
            Ok(())
        }
        (Type::Struct(xs), Type::Struct(ys))
            if xs.len() == ys.len()
                && xs.iter().zip(ys.iter()).all(|(f, g)| f.0 == g.0) =>
        {
            for ((_, x, _), (_, y, _)) in xs.iter().zip(ys.iter()) {
                m.sub(env, x, y)?;
            }
            Ok(())
        }
        (
            Type::Abstract { id: i0, params: xs },
            Type::Abstract { id: i1, params: ys },
        ) if i0 == i1 && xs.len() == ys.len() => {
            for (i, (x, y)) in xs.iter().zip(ys.iter()).enumerate() {
                if super::bounds::bottom_below(env, i0, i, x) {
                    m.track(y);
                } else {
                    m.equal(env, x, y)?;
                }
            }
            Ok(())
        }
        (Type::Fn(f), Type::Fn(g)) => m.relate_fn(env, f, g),
        (Type::Primitive(p), Type::Primitive(q)) if q.contains(*p) => Ok(()),
        (Type::Error(_), Type::Primitive(p)) if p.contains(Typ::Error) => {
            m.track(&sub);
            Ok(())
        }
        (Type::Array(_), Type::Primitive(p)) if p.contains(Typ::Array) => {
            m.track(&sub);
            Ok(())
        }
        (Type::Map(_), Type::Primitive(p)) if p.contains(Typ::Map) => {
            m.track(&sub);
            Ok(())
        }
        (Type::Primitive(p), Type::Array(e)) if *p == Typ::Array => {
            m.sub(env, &Type::Any, e)
        }
        (Type::Primitive(p), Type::Map(mp)) if *p == Typ::Map => {
            m.sub(env, &Type::Any, &mp.key)?;
            m.sub(env, &Type::Any, &mp.value)
        }
        (Type::Primitive(p), Type::Error(e)) if *p == Typ::Error => {
            m.sub(env, &Type::Any, e)
        }
        _ => Err(m.mismatch(&sub, &sup)),
    }
}

fn above_lower<M: SubMode>(
    m: &mut M,
    env: &Env,
    sub: &Type,
    sup: &Type,
    lower: &[Type],
) -> SubResult<bool> {
    for l in lower {
        if m.try_sub(|m| m.sub(env, sub, l))? {
            return Ok(true);
        }
    }
    if !matches!(sub, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_)) {
        return Err(m.mismatch(sub, sup));
    }
    Ok(false)
}

fn split_union_open<M: SubMode>(
    m: &mut M,
    env: &Env,
    ms: &[Type],
) -> SubResult<Option<SmallVec<[Type; 4]>>> {
    let mut non_open: SmallVec<[Type; 4]> = SmallVec::new();
    let mut has_open = false;
    let mut seen_refs = super::bounds::TypeSeen::new();
    let mut stack: SmallVec<[Type; 4]> = ms.iter().rev().cloned().collect();
    while let Some(elem) = stack.pop() {
        let p = m.prepare(env, &elem)?;
        if m.is_bare_open(&p) {
            has_open = true;
            continue;
        }
        match p {
            Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
            Type::Ref(ref tr)
                if env.trait_of_ref(tr).is_none() && m.may_hide_open(&p) =>
            {
                if !seen_refs.contains(&p)
                    && let Some(body) = p.lookup_ref_with(env, false)?
                {
                    let sb = m.prepare(env, &body)?;
                    let peel = matches!(sb, Type::Set(_))
                        || m.is_bare_open(&sb)
                        || matches!(
                            &sb,
                            Type::Ref(tr2)
                                if env.trait_of_ref(tr2).is_none()
                                    && m.may_hide_open(&sb)
                        );
                    if peel {
                        seen_refs.insert(p);
                        stack.push(sb);
                        continue;
                    }
                }
                non_open.push(p);
            }
            other => non_open.push(other),
        }
    }
    Ok(has_open.then_some(non_open))
}

fn probe_sub<M: SubMode>(
    m: &mut M,
    env: &Env,
    sub: &Type,
    sup: &Type,
) -> SubResult<bool> {
    let mut hit = false;
    let _ = m.try_sub(|m| {
        m.sub(env, sub, sup)?;
        hit = true;
        Err(SubErr::Mismatch)
    })?;
    Ok(hit)
}

fn upper_overlaps_decided<M: SubMode>(
    m: &mut M,
    env: &Env,
    u: &Type,
    decided_sup: &Type,
    seen_defs: &mut super::bounds::TypeSeen,
    seen_nodes: &mut PinnedNodeSet,
) -> SubResult<bool> {
    ensure_sufficient(|| {
        let up = m.prepare(env, u)?;
        match &up {
            Type::Set(us) => {
                if !seen_nodes.visit_part(&up) {
                    return Ok(false);
                }
                for elem in us.iter() {
                    if probe_sub(m, env, elem, decided_sup)?
                        || upper_overlaps_decided(
                            m,
                            env,
                            elem,
                            decided_sup,
                            seen_defs,
                            seen_nodes,
                        )?
                    {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Type::Primitive(p) if p.len() > 1 => {
                for bit in p.iter() {
                    if probe_sub(m, env, &Type::Primitive(bit.into()), decided_sup)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Type::Ref(tr) if env.trait_of_ref(tr).is_none() => {
                if !seen_defs.insert(up.clone()) {
                    return Ok(false);
                }
                let Some(body) = up.lookup_ref_with(env, false)? else {
                    return Ok(false);
                };
                upper_overlaps_decided(m, env, &body, decided_sup, seen_defs, seen_nodes)
            }
            Type::Rigid(w) => var_bounds_overlap_decided(
                m,
                env,
                w.slot_addr(),
                &w.bounds(),
                decided_sup,
                seen_defs,
                seen_nodes,
            ),
            Type::Scheme(w) => var_bounds_overlap_decided(
                m,
                env,
                w.slot_addr(),
                &w.bounds(),
                decided_sup,
                seen_defs,
                seen_nodes,
            ),
            Type::TVar(w) => {
                let bounds = w.cell_above();
                var_bounds_overlap_decided(
                    m,
                    env,
                    w.cell_addr(),
                    &bounds,
                    decided_sup,
                    seen_defs,
                    seen_nodes,
                )
            }
            _ => Ok(false),
        }
    })
}

fn var_bounds_overlap_decided<M: SubMode>(
    m: &mut M,
    env: &Env,
    addr: usize,
    bounds: &[Type],
    decided_sup: &Type,
    seen_defs: &mut super::bounds::TypeSeen,
    seen_nodes: &mut PinnedNodeSet,
) -> SubResult<bool> {
    if !m.push_through(addr) {
        return Ok(false);
    }
    let res = (|| -> SubResult<bool> {
        for u in bounds {
            if matches!(u, Type::Bound(_)) {
                continue;
            }
            if upper_overlaps_decided(m, env, u, decided_sup, seen_defs, seen_nodes)? {
                return Ok(true);
            }
        }
        Ok(false)
    })();
    m.pop_through();
    res
}

fn below_upper<M: SubMode>(
    m: &mut M,
    env: &Env,
    sub: &Type,
    sup: &Type,
    addr: usize,
    bounds: &[Type],
    mut same_var: impl FnMut(&mut M, &Type) -> SubResult<bool>,
) -> SubResult {
    if let Type::Set(ms) = sup {
        for elem in ms.iter() {
            if same_var(m, elem)? {
                m.track(sub);
                m.track(sup);
                return Ok(());
            }
        }
    }
    let open_decided = match sup {
        Type::Set(ms) => split_union_open(m, env, ms)?,
        _ => None,
    };
    let Some(decided_ms) = open_decided else {
        if !m.push_through(addr) {
            return Err(m.mismatch(sub, sup));
        }
        let res = (|| -> SubResult<bool> {
            for u in bounds {
                if matches!(u, Type::Bound(_)) {
                    continue;
                }
                if m.try_sub(|m| m.sub(env, u, sup))? {
                    return Ok(true);
                }
            }
            Ok(false)
        })();
        m.pop_through();
        return match (res?, sup) {
            (true, _) => Ok(()),
            (false, Type::Set(ms)) => m.below_union(env, sub, ms, sup),
            (false, _) => Err(m.mismatch(sub, sup)),
        };
    };
    let Type::Set(ms) = sup else { unreachable!() };
    let mut tried: SmallVec<[bool; 4]> = SmallVec::new();
    tried.resize(bounds.len(), false);
    if !decided_ms.is_empty() {
        if !m.push_through(addr) {
            return Err(m.mismatch(sub, sup));
        }
        let decided_sup = match &decided_ms[..] {
            [one] => one.clone(),
            many => Type::Set(TypSlice::from_iter(many.iter().cloned())),
        };
        let res = (|| -> SubResult<bool> {
            for (i, u) in bounds.iter().enumerate() {
                if matches!(u, Type::Bound(_)) {
                    continue;
                }
                if m.try_sub(|m| m.sub(env, u, &decided_sup))? {
                    return Ok(true);
                }
                let mut seen_defs = super::bounds::TypeSeen::new();
                let mut seen_nodes = PinnedNodeSet::new();
                if upper_overlaps_decided(
                    m,
                    env,
                    u,
                    &decided_sup,
                    &mut seen_defs,
                    &mut seen_nodes,
                )? {
                    tried[i] = true;
                    if m.try_sub(|m| m.sub(env, u, sup))? {
                        return Ok(true);
                    }
                }
            }
            Ok(false)
        })();
        m.pop_through();
        if res? {
            return Ok(());
        }
    }
    if m.try_sub(|m| m.below_union(env, sub, ms, sup))? {
        return Ok(());
    }
    if m.push_through(addr) {
        let res = (|| -> SubResult<bool> {
            for (i, u) in bounds.iter().enumerate() {
                if tried[i]
                    || matches!(u, Type::Bound(_))
                    || matches!(u, Type::Ref(tr) if env.trait_of_ref(tr).is_some())
                {
                    continue;
                }
                if m.try_sub(|m| m.sub(env, u, sup))? {
                    return Ok(true);
                }
            }
            Ok(false)
        })();
        m.pop_through();
        if res? {
            return Ok(());
        }
    }
    m.below_union(env, sub, ms, sup)
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum AppBits {
    Small(u64),
    Large(Box<[u64]>),
}

impl AppBits {
    fn new(len: usize) -> Self {
        if len <= 64 {
            Self::Small(0)
        } else {
            Self::Large(vec![0; len.div_ceil(64)].into_boxed_slice())
        }
    }

    fn set(&mut self, i: usize) {
        match self {
            Self::Small(b) => *b |= 1u64 << i,
            Self::Large(words) => words[i / 64] |= 1u64 << (i % 64),
        }
    }

    fn get(&self, i: usize) -> bool {
        match self {
            Self::Small(b) => (*b & (1u64 << i)) != 0,
            Self::Large(words) => (words[i / 64] & (1u64 << (i % 64))) != 0,
        }
    }
}

struct AppSearch<'e> {
    env: &'e Env,
    active: LPooled<Vec<(TypeDefId, AppBits)>>,
    known: LPooled<AHashMap<(TypeDefId, AppBits), bool>>,
    seen_sets: PinnedNodeMap<bool>,
    leaned_depth: usize,
}

impl<'e> AppSearch<'e> {
    fn new(env: &'e Env) -> Self {
        Self {
            env,
            active: LPooled::take(),
            known: LPooled::take(),
            seen_sets: PinnedNodeMap::new(),
            leaned_depth: usize::MAX,
        }
    }

    fn type_has_app(&mut self, t: &Type) -> Result<bool> {
        ensure_sufficient(|| {
            let cur = decided(t);
            let t = &*cur;
            match t {
                Type::App(..) => Ok(true),
                Type::Set(ms) => {
                    if let Some(&r) = self.seen_sets.get_part(t) {
                        return Ok(r);
                    }
                    let mut found = false;
                    for m in ms.iter() {
                        if self.type_has_app(m)? {
                            found = true;
                            break;
                        }
                    }
                    self.seen_sets.insert_part(t, found);
                    Ok(found)
                }
                Type::Ref(tr) if self.env.trait_of_ref(tr).is_none() => {
                    let Some(d) = tr.resolve_peek(self.env) else { return Ok(false) };
                    let params = d.params();
                    if params.len() != tr.params.len() {
                        return Ok(false);
                    }
                    let mut bits = AppBits::new(params.len());
                    for (i, arg) in tr.params.iter().enumerate() {
                        if self.type_has_app(arg)? {
                            bits.set(i);
                        }
                    }
                    self.def_has_app(&d, bits)
                }
                _ => Ok(false),
            }
        })
    }

    fn def_has_app(&mut self, d: &super::ResolvedRef, bits: AppBits) -> Result<bool> {
        let key = (d.def_key(), bits);
        if let Some(&r) = self.known.get(&key) {
            return Ok(r);
        }
        if let Some(pos) = self.active.iter().position(|k| k == &key) {
            self.leaned_depth = self.leaned_depth.min(pos);
            return Ok(false);
        }
        let my_depth = self.active.len();
        let prev_leaned = std::mem::replace(&mut self.leaned_depth, usize::MAX);
        self.active.push(key.clone());
        let r = self.body_has_app(d.typ(), d.params(), &key.1)?;
        self.active.pop();
        if r {
            self.known.insert(key, true);
            self.leaned_depth = prev_leaned;
        } else if self.leaned_depth >= my_depth {
            self.known.insert(key, false);
            self.leaned_depth = prev_leaned;
        } else {
            self.leaned_depth = prev_leaned.min(self.leaned_depth);
        }
        Ok(r)
    }

    fn body_has_app(
        &mut self,
        t: &Type,
        params: &[(ArcStr, Option<Type>)],
        bits: &AppBits,
    ) -> Result<bool> {
        ensure_sufficient(|| match &*decided(t) {
            Type::App(..) => Ok(true),
            Type::Param(name) => Ok(params
                .iter()
                .position(|(p, _)| p == name)
                .is_some_and(|i| bits.get(i))),
            Type::TVar(tv) => Ok(params
                .iter()
                .position(|(p, _)| p == &tv.name)
                .is_some_and(|i| bits.get(i))),
            Type::Set(ms) => {
                for m in ms.iter() {
                    if self.body_has_app(m, params, bits)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Type::Ref(tr) if self.env.trait_of_ref(tr).is_none() => {
                let Some(d2) = tr.resolve_peek(self.env) else { return Ok(false) };
                let p2 = d2.params();
                if p2.len() != tr.params.len() {
                    return Ok(false);
                }
                let mut child_bits = AppBits::new(p2.len());
                for (i, arg) in tr.params.iter().enumerate() {
                    if self.body_has_app(arg, params, bits)? {
                        child_bits.set(i);
                    }
                }
                self.def_has_app(&d2, child_bits)
            }
            _ => Ok(false),
        })
    }
}

fn union_holds_app(env: &Env, ms: &[Type]) -> Result<bool> {
    let mut search = AppSearch::new(env);
    for m in ms {
        if search.type_has_app(m)? {
            return Ok(true);
        }
    }
    Ok(false)
}

fn ref_holds_app_union(env: &Env, sup: &Type) -> Result<bool> {
    let Type::Ref(tr) = sup else { return Ok(false) };
    if env.trait_of_ref(tr).is_some() {
        return Ok(false);
    }
    AppSearch::new(env).type_has_app(sup)
}

pub(crate) fn apply_ref_app_left<M: SubMode>(
    m: &mut M,
    env: &Env,
    sub: &Type,
    c: &Type,
    y: &Type,
    sup: &Type,
) -> SubResult {
    match Type::app_split(sub, env)? {
        Some((ctor, arg)) => {
            m.sub(env, &ctor, c)?;
            match ctor.fill_hole(y) {
                Some(filled) => m.sub(env, sub, &filled),
                None => m.equal(env, &arg, y),
            }
        }
        None => Err(m.mismatch(sub, sup)),
    }
}

pub(crate) fn apply_ref_app_right<M: SubMode>(
    m: &mut M,
    env: &Env,
    c: &Type,
    x: &Type,
    sup: &Type,
    sub: &Type,
) -> SubResult {
    match Type::app_split(sup, env)? {
        Some((ctor, arg)) => {
            m.sub(env, c, &ctor)?;
            match ctor.fill_hole(x) {
                Some(filled) => m.sub(env, &filled, sup),
                None => m.equal(env, x, &arg),
            }
        }
        None => Err(m.mismatch(sub, sup)),
    }
}

fn relate_ref_app_left<M: SubMode>(
    m: &mut M,
    env: &Env,
    sub: &Type,
    c: &Type,
    y: &Type,
    sup: &Type,
) -> SubResult {
    if Type::app_split(sub, env)?.is_some() {
        if sub
            .lookup_ref_with(env, false)?
            .is_some_and(|body| matches!(&*decided(&body), Type::Abstract { .. }))
        {
            return apply_ref_app_left(m, env, sub, c, y, sup);
        }
        if m.try_sub(|m| apply_ref_app_left(m, env, sub, c, y, sup))? {
            return Ok(());
        }
    }
    m.unfolded(env, sub, sup)
}

pub(crate) fn ctor_satisfies_traits(env: &Env, c: &Type, ctor: &Type) -> Result<bool> {
    let mut seen: SmallVec<[usize; 4]> = SmallVec::new();
    let mut work: SmallVec<[Type; 4]> = SmallVec::from_iter([c.clone()]);
    while let Some(cur) = work.pop() {
        let cur = decided(&cur);
        let bounds: SmallVec<[Type; 2]> = match &*cur {
            Type::TVar(tv) => {
                if seen.contains(&tv.cell_addr()) {
                    continue;
                }
                seen.push(tv.cell_addr());
                tv.cell_above().into_iter().collect()
            }
            Type::Rigid(r) => {
                if seen.contains(&r.slot_addr()) {
                    continue;
                }
                seen.push(r.slot_addr());
                r.bounds().iter().cloned().collect()
            }
            Type::Scheme(sr) => {
                if seen.contains(&sr.slot_addr()) {
                    continue;
                }
                seen.push(sr.slot_addr());
                sr.bounds().iter().cloned().collect()
            }
            _ => continue,
        };
        for b in bounds {
            if let Type::Ref(btr) = &b
                && let Some(tid) = env.trait_of_ref(btr)
            {
                if !Type::trait_holds(tid, env, ctor)? {
                    return Ok(false);
                }
            } else if matches!(b, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_)) {
                work.push(b);
            }
        }
    }
    Ok(true)
}

fn relate_ref_app_right<M: SubMode>(
    m: &mut M,
    env: &Env,
    c: &Type,
    x: &Type,
    sup: &Type,
    sub: &Type,
) -> SubResult {
    if let Some((ctor, _)) = Type::app_split(sup, env)? {
        if sup
            .lookup_ref_with(env, false)?
            .is_some_and(|body| matches!(&*decided(&body), Type::Abstract { .. }))
        {
            return apply_ref_app_right(m, env, c, x, sup, sub);
        }
        if ctor_satisfies_traits(env, c, &ctor)?
            && m.try_sub(|m| apply_ref_app_right(m, env, c, x, sup, sub))?
        {
            return Ok(());
        }
    }
    m.unfolded(env, sub, sup)
}

/// Shared variance fast path for `(Type::Ref(ra), Type::Ref(rb))` (`sub <= sup`).
/// Returns `Ok(Some(()))` if handled, `Ok(None)` to fall back to unfolding.
pub(crate) fn unfolded_variance<M: SubMode>(
    m: &mut M,
    env: &Env,
    ra: &TypeRef,
    rb: &TypeRef,
    check_ref_bounds: bool,
) -> SubResult<Option<()>> {
    if ra.params.len() != rb.params.len() {
        return Ok(None);
    }
    // A parameter at ⊥ is met by what the name stands for (D50).
    if ra.params.iter().any(|p| matches!(&*decided(p), Type::Bottom)) {
        return Ok(None);
    }
    let Some((da, db)) = ra.resolve_peek(env).zip(rb.resolve_peek(env)) else {
        return Ok(None);
    };
    let same_def = da.def_key() == db.def_key();
    if !same_def && !variance::bodies_embed(env, &da, &db) {
        return Ok(None);
    }
    let check_bounds = || -> SubResult<Option<()>> {
        if !check_ref_bounds {
            return Ok(Some(()));
        }
        let ok = match same_def {
            true => rb.hold_bounds_with(ra, env, false)?,
            false => {
                rb.hold_bounds_of(env, &db, false)?
                    && ra.hold_bounds_of(env, &da, false)?
            }
        };
        match ok {
            true => Ok(Some(())),
            false => Err(SubErr::Mismatch),
        }
    };
    if let Some(meets) = variance::meets(env, &da) {
        let pairs = || ra.params.iter().zip(rb.params.iter()).zip(meets.iter());
        if pairs().all(|((x, y), mt)| !mt.walk() || strictly_identical(x, y)) {
            for ((x, y), mt) in pairs().filter(|(_, mt)| !mt.walk()) {
                let co = mt.holds() || mt.holds_swapped();
                let contra = mt.held() || mt.held_swapped();
                if check_ref_bounds {
                    match (co, contra) {
                        (true, true) => m.equal(env, x, y)?,
                        (true, false) => m.sub(env, x, y)?,
                        (false, true) => m.sub(env, y, x)?,
                        (false, false) => (),
                    }
                } else if !same_def && mt.held_swapped() {
                    m.sub(env, y, x)?;
                    if co {
                        m.sub(env, x, y)?;
                    }
                } else {
                    if co {
                        m.sub(env, x, y)?;
                    }
                    if contra {
                        m.sub(env, y, x)?;
                    }
                }
            }
            return check_bounds();
        }
    }
    if check_ref_bounds {
        let same = m.try_sub(|m| {
            for (x, y) in ra.params.iter().zip(rb.params.iter()) {
                m.equal(env, x, y)?;
            }
            Ok(())
        })?;
        if same {
            return check_bounds();
        }
    }
    Ok(None)
}

/// Unified function subtyping (`f <= g`, i.e. `f` can be used wherever `g` is
/// expected).
pub(crate) fn relate_fn_core<M: SubMode>(
    m: &mut M,
    env: &Env,
    f: &FnType,
    g: &FnType,
    policy: FnPolicy<'_>,
) -> SubResult {
    let positional = |ft: &FnType| -> SmallVec<[Type; 4]> {
        ft.args
            .iter()
            .filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
            .map(|a| a.typ.clone())
            .collect()
    };
    let labeled = |ft: &FnType| -> SmallVec<[(ArcStr, FnArgType); 4]> {
        ft.args.iter().filter_map(|a| a.label().map(|n| (n.clone(), a.clone()))).collect()
    };
    let (fp, gp) = (positional(f), positional(g));
    let signature = matches!(policy, FnPolicy::Solving { signature: true, .. });
    let rest = match (&f.vargs, &g.vargs) {
        (Some(fv), None) if signature => Some(fv),
        (Some(fv), Some(gv)) => {
            m.sub(env, gv, fv)?;
            None
        }
        (None, None) => None,
        (Some(_), None) => match policy {
            FnPolicy::Decided => return Err(SubErr::Mismatch),
            FnPolicy::Solving { .. } => {
                return Err(SubErr::Message(anyhow!(
                    "type mismatch: a variadic function where one of {} arguments is \
                     wanted",
                    gp.len()
                )));
            }
        },
        (None, Some(_)) => match policy {
            FnPolicy::Decided => return Err(SubErr::Mismatch),
            FnPolicy::Solving { .. } => {
                return Err(SubErr::Message(anyhow!(
                    "type mismatch: a function of {} arguments where a variadic one is \
                     wanted",
                    fp.len()
                )));
            }
        },
    };
    if fp.len() > gp.len() || (fp.len() < gp.len() && rest.is_none()) {
        return match policy {
            FnPolicy::Decided => Err(SubErr::Mismatch),
            FnPolicy::Solving { .. } => Err(SubErr::Message(anyhow!(
                "type mismatch: a function of {} arguments where one of {} is wanted",
                fp.len(),
                gp.len()
            ))),
        };
    }
    for (i, ga) in gp.iter().enumerate() {
        match (fp.get(i), rest) {
            (Some(fa), _) => {
                m.sub(env, ga, fa).map_err(|e| m.enrich_param_err(env, fa, ga, e))?;
            }
            (None, Some(fv)) => m.sub(env, ga, fv)?,
            (None, None) => (),
        }
    }
    let (fl, gl) = (labeled(f), labeled(g));
    match policy {
        FnPolicy::Decided => {
            for (name, ga) in gl.iter() {
                let Some((_, fa)) = fl.iter().find(|(n, _)| n == name) else {
                    return Err(SubErr::Mismatch);
                };
                if ga.kind.has_default() && !fa.kind.has_default() {
                    return Err(SubErr::Mismatch);
                }
                if let (Some(fd), Some(gd)) = (fa.kind.default(), ga.kind.default()) {
                    m.sub(env, fd.of(&fa.typ), gd.of(&ga.typ))?;
                }
                m.sub(env, &ga.typ, &fa.typ)?;
            }
            if fl.iter().any(|(n, _)| !gl.iter().any(|(k, _)| k == n)) {
                return Err(SubErr::Mismatch);
            }
        }
        FnPolicy::Solving { signature, decl_sig, allow_known_defaults, leaves } => {
            for (name, fa) in fl.iter().filter(|(_, a)| a.kind.has_default()) {
                match gl.iter().find(|(n, _)| n == name) {
                    Some((_, ga)) if !ga.kind.has_default() => (),
                    Some((_, ga)) if signature => {
                        if leaves.contains(name) {
                            m.omitted(env, name, fa)?;
                            if let (Some(given), Some(wanted)) =
                                (fa.kind.own_default(), ga.kind.default())
                            {
                                let (given, wanted) =
                                    (given.clone(), wanted.of(&ga.typ).clone());
                                m.sub(env, &given, &wanted)?;
                            }
                        }
                    }
                    None if signature => m.omitted(env, name, fa)?,
                    Some((_, ga)) if decl_sig => {
                        if let (Some(given), Some(wanted)) =
                            (fa.kind.default(), ga.kind.default())
                        {
                            let (given, wanted) =
                                (given.of(&fa.typ).clone(), wanted.of(&ga.typ).clone());
                            m.sub(env, &given, &wanted).map_err(|e| {
                                let ae = match e {
                                    SubErr::Error(ae) | SubErr::Message(ae) => ae,
                                    SubErr::MismatchAt(pair) => {
                                        super::mismatch::TypeMismatch::noting(
                                            env, &pair.1, &pair.0,
                                        )
                                    }
                                    SubErr::Mismatch => {
                                        super::mismatch::TypeMismatch::noting(
                                            env, &wanted, &given,
                                        )
                                    }
                                };
                                // CR claude for claude: [bug/low] The message prints
                                // `wanted`, the declared default's type, as the
                                // parameter's type. For `?#d: [i64, string] = i64` over
                                // `|#d: [i64, string] = 1, x|` it says the default does
                                // not fit `?#d: i64` and advises `?#d: i64 = [i64,
                                // string]`. That narrows the parameter to i64, and then
                                // `f(3)` and `f(#d: "a", 3)` are both refused. Quote
                                // the declaration as written in the first place (`?#d:
                                // [i64, string] = i64`: the default does fit the
                                // parameter, and what it does not fit is the `= i64`).
                                // In the advice print `ga.typ` as the parameter, and
                                // drop the `= ..` where the default's type equals it,
                                // so the advice here is `?#d: [i64, string]`. probe:
                                // design/review-2026-12-26/repro/t-fntyp-default-refusal-names-default.gx
                                // (t-fntyp-04)
                                SubErr::Error(Told::over(
                                    ae,
                                    &format!(
                                        "the default of #{name} does not fit `?#{name}: \
                                         {wanted}`: write the default's type in the \
                                         declared type (`?#{name}: {wanted} = {given}`)",
                                        given = super::bounds::written_type(&given)
                                    ),
                                ))
                            })?;
                        }
                    }
                    Some((_, ga)) if allow_known_defaults => {
                        if let (Some(given), Some(wanted)) =
                            (fa.kind.default(), ga.kind.default())
                        {
                            let (given, wanted) =
                                (given.of(&fa.typ).clone(), wanted.of(&ga.typ).clone());
                            m.sub(env, &given, &wanted)?;
                        }
                    }
                    Some(_) => {
                        return Err(anyhow!(
                            "a function with defaulted label ?#{name} cannot be \
                             passed through a function type with optional ?#{name}: \
                             defaults are only allowed on direct calls (wrap the call \
                             in a lambda)"
                        )
                        .into());
                    }
                    None => {
                        return Err(anyhow!(
                            "a function with defaulted label ?#{name} cannot be \
                             passed where #{name} is omitted: defaults are only allowed \
                             on direct calls (wrap the call in a lambda)"
                        )
                        .into());
                    }
                }
            }
            for (name, ga) in gl.iter() {
                match fl.iter().find(|(n, _)| n == name) {
                    Some((_, fa)) if ga.kind.has_default() && !fa.kind.has_default() => {
                        return Err(SubErr::Message(anyhow!(
                            "type mismatch: #{name} is required"
                        )));
                    }
                    Some((_, fa)) => m.sub(env, &ga.typ, &fa.typ)?,
                    None => {
                        return Err(SubErr::Message(anyhow!(
                            "type mismatch: no argument #{name}"
                        )));
                    }
                }
            }
            if let Some((name, _)) = fl
                .iter()
                .find(|(n, a)| !a.kind.has_default() && !gl.iter().any(|(k, _)| k == n))
            {
                return Err(SubErr::Message(anyhow!(
                    "type mismatch: #{name} is required"
                )));
            }
        }
    }
    m.sub(env, &f.rtype, &g.rtype)?;
    // CR claude for claude: [bug/medium] A function that raises, where the wanted type
    // declares no `throws`, is refused with the raw mismatch of this line: `_ does not
    // contain Error<ErrChain<'_1: unbound>>` for a callback with a `?`, and `val f is
    // declared fn(x: i64) -> i64 but implemented fn(x: i64) -> i64: type mismatch _
    // does not contain ..` for an interface, whose two types print the same. Nothing
    // says the difference is in what is thrown or what to write. Tell it here: the
    // function throws T, which the type wanted does not declare; write `throws T`
    // there, or handle the error in the function. The pins
    // `throws_mismatch_names_nothing` (interfaces.rs) and `uncaught_in_lambda_throws`
    // (errors.rs) hold the raw text and change with it. probe:
    // design/review-2026-12-26/repro/x-diagnostics-throws-mismatch.sh
    // (x-diagnostics-05)
    m.sub(env, &f.throws, &g.throws)
}

/// [`holds`] of two function types: whether `sub <= sup`.
pub fn holds_fn(env: &Env, sup: &FnType, sub: &FnType) -> Result<bool> {
    Decided::new(env).check_fn(sub, sup)
}

/// [`holds`] over a fixed signature's variables: one meets a predicate
/// only where its own bounds imply it.
pub fn holds_sealed(env: &Env, sup: &Type, sub: &Type) -> Result<bool> {
    let mut d = Decided::new(env);
    d.sealed = true;
    d.check(sub, sup)
}

/// [`holds_sealed`] for an unsealed local lambda body check, where an untagged
/// rigid variable beside tagged union members under `JsonData`/`TomlData` is
/// deferred to each call site.
pub(crate) fn holds_sealed_defer_rigid(
    env: &Env,
    sup: &Type,
    sub: &Type,
) -> Result<bool> {
    let mut d = Decided::new(env);
    d.sealed = true;
    d.defer_rigid_untagged = true;
    d.check(sub, sup)
}

/// `t`'s structural identity, its cells by their own — except cells currently
/// in `UNIFYING_OPEN`, which all hash to [`UNIFYING_OPEN_IDENT`] so trait
/// memos keep open placeholders distinct from decided `⊥` while sharing hits
/// across open copies. Outside `in_unifying_open()`, two types with one
/// identity are one type. Uses a single local memo map without allocating a
/// full [`Decided`] state.
pub(crate) fn identity(env: &Env, t: &Type) -> u128 {
    let mut memo = PinnedNodeMap::new();
    type_ident(env, t, &mut memo)
}

/// Whether every value of `sub` is a value of `sup` (`sub <= sup`).
pub fn holds(env: &Env, sup: &Type, sub: &Type) -> Result<bool> {
    Decided::new(env).check(sub, sup)
}

/// One side of a pair of names: a type's structural identity.
type Side = u128;

fn hash_type_node(env: &Env, t: &Type, parts: &[Side]) -> Side {
    use std::hash::{BuildHasher, Hash, Hasher};
    let mut id: Side = 0;
    for seed in [0x5157_u64, 0x9e37_79b9] {
        let mut h = ahash::RandomState::with_seeds(seed, 1, 2, 3).build_hasher();
        std::mem::discriminant(t).hash(&mut h);
        match t {
            Type::TVar(tv) => tv.cell_addr().hash(&mut h),
            Type::Rigid(r) => r.id().hash(&mut h),
            Type::Scheme(sr) => sr.id().hash(&mut h),
            Type::Param(n) => n.hash(&mut h),
            Type::Local(s) => s.hash(&mut h),
            Type::Primitive(p) => p.bits().hash(&mut h),
            Type::Bound(b) => b.hash(&mut h),
            Type::Ref(r) => match r.peek_target(env) {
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
                for a in f.args.iter() {
                    a.kind.name().hash(&mut h);
                    let def_tag: u8 = match a.kind.default() {
                        None => 0,
                        Some(DefaultType::Param) => 1,
                        Some(DefaultType::Of(_)) => 2,
                    };
                    def_tag.hash(&mut h);
                    a.is_positional().hash(&mut h);
                }
                f.vargs.is_some().hash(&mut h);
                if !f.quantifiers.is_empty() || !f.constraint_view().is_empty() {
                    TypArc::as_ptr(f).addr().hash(&mut h);
                }
            }
            _ => (),
        }
        parts.hash(&mut h);
        id = (id << 64) | h.finish() as u128;
    }
    id
}

fn collect_ident_parts(
    t: &Type,
    mut f: impl FnMut(&Type) -> Side,
) -> SmallVec<[Side; 8]> {
    let mut parts: SmallVec<[Side; 8]> = SmallVec::new();
    match t {
        Type::Ref(r) => r.params.iter().for_each(|p| parts.push(f(p))),
        Type::App(c, x) => {
            parts.push(f(c));
            parts.push(f(x));
        }
        Type::Fn(ft) => {
            for a in ft.args.iter() {
                parts.push(f(&a.typ));
                if let Some(d) = a.kind.own_default() {
                    parts.push(f(d));
                }
            }
            if let Some(v) = &ft.vargs {
                parts.push(f(v));
            }
            parts.push(f(&ft.rtype));
            parts.push(f(&ft.throws));
        }
        Type::Map(m) => {
            parts.push(f(&m.key));
            parts.push(f(&m.value));
        }
        t => t.for_each_child(&mut |c| parts.push(f(c))),
    }
    parts
}

/// Fixed structural identity for any cell currently in `UNIFYING_OPEN`, so
/// `ACTIVE_MEMO` keeps open placeholders distinct from decided `⊥` while still
/// sharing memo hits across open copies.
const UNIFYING_OPEN_IDENT: Side = 0x7a3f_9c51_e2b8_40d6_a194_6f2c_8b7e_3519;

fn type_ident(env: &Env, t: &Type, memo: &mut PinnedNodeMap<Side>) -> Side {
    let cur = if super::bounds::in_unifying_open() {
        match decided_stopping(t, super::bounds::unifying_open_has) {
            Some(c) => c,
            None => return UNIFYING_OPEN_IDENT,
        }
    } else {
        decided(t)
    };
    let t = &*cur;
    if let Some(&id) = memo.get_part(t) {
        return id;
    }
    let parts =
        ensure_sufficient(|| collect_ident_parts(t, |c| type_ident(env, c, memo)));
    let id = hash_type_node(env, t, &parts);
    memo.insert_part(t, id);
    id
}

/// What a failed alternative takes back ([`Decided::try_sub`]).
enum Undo {
    Memo((super::NodeKey, super::NodeKey, bool, usize)),
    Name((Side, Side, bool, usize)),
    CellPair((usize, usize, bool, usize)),
    Inst(usize),
}

const NONE: usize = usize::MAX;
const REFUSED: usize = usize::MAX - 1;

struct Decided<'e> {
    env: &'e Env,
    /// Completed `(sub_id, sup_id, invariant, inst_ver)` name pairs.
    names: LPooled<AHashMap<(Side, Side, bool, usize), usize>>,
    /// Active coinductive `(sub_id, sup_id, invariant)` assumptions.
    active_names: LPooled<AHashMap<(Side, Side, bool), usize>>,
    /// Completed `(sub_cell, sup_cell, invariant, inst_ver)` cell pairs.
    cell_pairs: LPooled<AHashMap<(usize, usize, bool, usize), usize>>,
    /// Active coinductive `(sub_cell, sup_cell, invariant)` cell-pair assumptions.
    active_cell_pairs: LPooled<AHashMap<(usize, usize, bool), usize>>,
    /// Active `(open_sup_cell, sub_ident, invariant, depth)` walks.
    open_through: SmallVec<[(usize, Side, bool, usize); 8]>,
    /// Active rigid cells whose bounds are being expanded.
    through: SmallVec<[usize; 8]>,
    /// Number of active `sup` skolem quantifiers in `relate_fn`.
    skolem_count: u32,
    fn_depth: u32,
    idents: LPooled<AHashMap<(super::NodeKey, usize), Side>>,
    /// Memoized `(sub_key, sup_key, invariant, inst_ver) -> (holds, relied)`.
    memo: LPooled<AHashMap<(super::NodeKey, super::NodeKey, bool, usize), (bool, usize)>>,
    keep: LPooled<Vec<Type>>,
    trail: LPooled<Vec<Undo>>,
    /// Local instantiation of `sub`'s own quantifiers in `relate_fn`.
    inst: LPooled<AHashMap<usize, (u32, Option<Type>)>>,
    inst_ver: usize,
    inst_epoch: usize,
    depth: usize,
    relied: usize,
    invariant: bool,
    sealed: bool,
    defer_rigid_untagged: bool,
    expansions: LPooled<AHashMap<Side, Option<Type>>>,
    steps: LPooled<AHashMap<(Option<TypeDefId>, Option<TypeDefId>), usize>>,
    set_index: Option<(
        LPooled<AHashSet<(usize, usize)>>,
        LPooled<AHashMap<(usize, usize, Side), usize>>,
    )>,
}

fn decided_stopping<'a>(
    t: &'a Type,
    stop_cell: impl Fn(usize) -> bool,
) -> Option<Cow<'a, Type>> {
    let mut b = match t {
        Type::TVar(tv) => {
            if stop_cell(tv.cell_addr()) {
                return None;
            }
            match tv.binding() {
                Some(b) => b,
                None => return Some(Cow::Borrowed(t)),
            }
        }
        Type::Settled(s) => s.typ.clone(),
        _ => return Some(Cow::Borrowed(t)),
    };
    loop {
        match &b {
            Type::TVar(tv) => {
                if stop_cell(tv.cell_addr()) {
                    return None;
                }
                match tv.binding() {
                    Some(next) => b = next,
                    None => return Some(Cow::Owned(b)),
                }
            }
            Type::Settled(s) => b = s.typ.clone(),
            _ => return Some(Cow::Owned(b)),
        }
    }
}

/// `t` with the bindings of its top cells followed.
pub(crate) fn decided(t: &Type) -> Cow<'_, Type> {
    decided_stopping(t, |_| false).unwrap()
}

fn container_parts(t: &Type) -> Option<SmallVec<[Type; 8]>> {
    match t {
        Type::Tuple(ts) | Type::Variant(_, ts, _) => Some(ts.iter().cloned().collect()),
        Type::Error(t) | Type::ByRef(Mutability::Shared, t) => {
            Some(smallvec::smallvec![(**t).clone()])
        }
        Type::Struct(fs) => Some(fs.iter().map(|(_, t, _)| t.clone()).collect()),
        _ => None,
    }
}

fn rebuild_container(template: &Type, mut fields: SmallVec<[Type; 8]>) -> Type {
    match template {
        Type::Tuple(_) => Type::Tuple(TypSlice::from_iter(fields)),
        Type::Variant(tag, _, at) => {
            Type::Variant(tag.clone(), TypSlice::from_iter(fields), *at)
        }
        Type::Error(_) => Type::Error(TypArc::new(fields.swap_remove(0))),
        Type::ByRef(Mutability::Shared, _) => {
            Type::ByRef(Mutability::Shared, TypArc::new(fields.swap_remove(0)))
        }
        Type::Struct(fs) => Type::Struct(TypSlice::from_iter(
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
        (Type::Error(_), Type::Error(y))
        | (Type::ByRef(Mutability::Shared, _), Type::ByRef(Mutability::Shared, y)) => {
            Some(smallvec::smallvec![(**y).clone()])
        }
        (Type::Struct(xs), Type::Struct(ys))
            if xs.len() == ys.len()
                && xs.iter().zip(ys.iter()).all(|(f, g)| f.0 == g.0) =>
        {
            Some(ys.iter().map(|(_, t, _)| t.clone()).collect())
        }
        _ => None,
    }
}

enum CellKind {
    Made,
    Rigid,
    Open,
}

impl<'e> Decided<'e> {
    fn new(env: &'e Env) -> Self {
        Self {
            env,
            names: LPooled::take(),
            active_names: LPooled::take(),
            cell_pairs: LPooled::take(),
            active_cell_pairs: LPooled::take(),
            open_through: SmallVec::new(),
            through: SmallVec::new(),
            skolem_count: 0,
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
            defer_rigid_untagged: false,
            expansions: LPooled::take(),
            idents: LPooled::take(),
            keep: LPooled::take(),
            steps: LPooled::take(),
            set_index: None,
        }
    }

    fn check(&mut self, sub: &Type, sup: &Type) -> Result<bool> {
        match self.sub(self.env, sub, sup) {
            Ok(()) => Ok(true),
            Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_)) => {
                Ok(false)
            }
            Err(SubErr::Error(e)) => Err(e),
        }
    }

    fn check_fn(&mut self, sub: &FnType, sup: &FnType) -> Result<bool> {
        match self.relate_fn(self.env, sub, sup) {
            Ok(()) => Ok(true),
            Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_)) => {
                Ok(false)
            }
            Err(SubErr::Error(e)) => Err(e),
        }
    }

    fn pin(&mut self, t: Type) -> Type {
        self.keep.push(t.clone());
        t
    }

    fn bump_inst(&mut self) {
        if self.inst.is_empty() && self.skolem_count == 0 {
            self.inst_ver = 0;
        } else {
            self.inst_epoch += 1;
            self.inst_ver = self.inst_epoch;
        }
    }

    fn var_addr(t: &Type) -> Option<usize> {
        match t {
            Type::TVar(tv) => Some(tv.cell_addr()),
            Type::Scheme(sr) => Some(sr.slot_addr()),
            _ => None,
        }
    }

    fn decided_inst<'a>(&self, t: &'a Type) -> Cow<'a, Type> {
        let mut cur = decided(t);
        if self.inst.is_empty() {
            return cur;
        }
        loop {
            let Some(addr) = Self::var_addr(&cur) else { return cur };
            let Some((_, Some(next))) = self.inst.get(&addr) else {
                return cur;
            };
            cur = Cow::Owned(decided(next).into_owned());
        }
    }

    fn is_unbound_quant_addr(&self, addr: usize) -> bool {
        matches!(self.inst.get(&addr), Some((_, None)))
    }

    fn occurs_or_escapes(&self, addr: usize, quant_depth: u32, t: &Type) -> bool {
        fn go(
            d: &Decided<'_>,
            addr: usize,
            quant_depth: u32,
            t: &Type,
            seen: &mut PinnedNodeSet,
        ) -> ControlFlow<()> {
            ensure_sufficient(|| {
                let t = d.decided_inst(t);
                let t = &*t;
                match t {
                    Type::Rigid(r) => {
                        if r.skolem_depth() > quant_depth {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    }
                    Type::TVar(_) | Type::Scheme(_) => {
                        let a = Decided::var_addr(t).unwrap();
                        if a == addr
                            || matches!(
                                d.inst.get(&a),
                                Some(&(qd, None)) if qd > quant_depth
                            )
                        {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    }
                    t if !seen.visit_part(t) => ControlFlow::Continue(()),
                    t => t.try_for_each_child(&mut |c| go(d, addr, quant_depth, c, seen)),
                }
            })
        }
        go(self, addr, quant_depth, t, &mut PinnedNodeSet::new()).is_break()
    }

    fn bind_quantifier(&mut self, addr: usize, target: &Type) -> SubResult {
        let Some(&(quant_depth, None)) = self.inst.get(&addr) else {
            return Err(SubErr::Mismatch);
        };
        if self.occurs_or_escapes(addr, quant_depth, target) {
            return Err(SubErr::Mismatch);
        }
        self.inst.insert(addr, (quant_depth, Some(target.clone())));
        self.trail.push(Undo::Inst(addr));
        self.bump_inst();
        Ok(())
    }

    fn subst(&self, t: &Type) -> Type {
        fn go(d: &Decided<'_>, t: &Type) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    let cur = d.decided_inst(t);
                    match &*cur {
                        Type::TVar(u) if u.same_cell(tv) => None,
                        other => Some(go(d, other).unwrap_or_else(|| other.clone())),
                    }
                }
                Type::Scheme(sr) => {
                    let cur = d.decided_inst(t);
                    match &*cur {
                        Type::Scheme(u) if u.same_scheme(sr) => None,
                        other => Some(go(d, other).unwrap_or_else(|| other.clone())),
                    }
                }
                t => t.cow_children(&mut |c| go(d, c)),
            })
        }
        if self.inst.is_empty() {
            t.clone()
        } else {
            go(self, t).unwrap_or_else(|| t.clone())
        }
    }

    fn cell_kind_var(&self, t: &Type) -> Option<CellKind> {
        let is_made = match t {
            Type::TVar(_) => super::bounds::made(t),
            Type::Scheme(sr) => sr.is_solver_made(),
            _ => return None,
        };
        Some(if is_made {
            match self.invariant {
                true => CellKind::Rigid,
                false => CellKind::Made,
            }
        } else {
            CellKind::Open
        })
    }

    fn ident(&mut self, t: &Type) -> Side {
        let t = self.decided_inst(t);
        let t = &*t;
        let key = t.part_key();
        if let Some(&id) = key.and_then(|k| self.idents.get(&(k, self.inst_ver))) {
            return id;
        }
        let parts = ensure_sufficient(|| collect_ident_parts(t, |c| self.ident(c)));
        let id = hash_type_node(self.env, t, &parts);
        if let Some(k) = key
            && self.idents.insert((k, self.inst_ver), id).is_none()
        {
            self.keep.push(t.clone());
        }
        id
    }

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

    fn attempt(&mut self, sub: &Type, sup: &Type) -> SubResult<bool> {
        let env = self.env;
        self.try_sub(|d| d.sub(env, sub, sup))
    }

    /// Container distribution over a union: `[(`A, `C), (`B, `C)]` holds
    /// `([`A, `B], `C)`.
    fn distributed(&mut self, sub: &Type, ms: &[Type]) -> SubResult<bool> {
        const MOST: usize = 256;
        self.try_sub(|d| {
            // CR claude for claude: [perf/low] This budget does not bound the walk: a
            // nested `distributed` (reached through `attempt` and `below_union` from
            // `split_coord` and the projections) starts again with a full one, so when
            // the relation fails every level multiplies the work of the one below. A 17
            // line program over nested unions of pairs checks in 0.2 s at depth 5, 1.25
            // s at depth 6 and 48 s at depth 7 (debug build). An accepted program pays
            // too, when one member of a union refuses before another holds (0.3 s, 1.1
            // s and 5.9 s at depths 6, 7 and 8). It takes a union at two or more fields
            // of every level, nested six deep; recursive types and ordinary nested
            // records stay instant. Repeats are not caught, since `memo` is keyed by
            // node address and the containers and projected unions are rebuilt each
            // time. Key `memo` by the structural `ident` that `Decided::sub` already
            // computes, and measure again. If the budget must also be shared by the
            // nested calls, a refusal reached because it ran out must not be stored in
            // `memo`: it would depend on what was walked before it. probe:
            // design/review-2026-12-26/repro/t-sub-distribute-exponential.py (t-sub-02)
            let mut budget = MOST - 1;
            if d.distributed_step(sub, ms, &mut budget)? {
                Ok(())
            } else {
                Err(SubErr::Mismatch)
            }
        })
    }

    fn distributed_step(
        &mut self,
        sub: &Type,
        ms: &[Type],
        budget: &mut usize,
    ) -> SubResult<bool> {
        let Some(fields) = container_parts(sub) else { return Ok(false) };
        let k = fields.len();
        if k == 0 {
            return Ok(false);
        }
        let (heads, has_other) = self.matching_heads(ms, sub)?;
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
                    Type::Set(TypSlice::from_iter(projected.into_iter().map(|(_, t)| t)));
                self.keep.push(proj.clone());
                if self.attempt(&fields[0], &proj)? {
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
                        row.push(self.attempt(&fields[p], &m[p])?);
                    }
                    holds_part.push(row);
                }
            }
            for i in 0..k {
                let env = self.env;
                let ok = self.try_sub(|d| {
                    let mut projected: SmallVec<[(Side, Type); 8]> = SmallVec::new();
                    for (mi, m) in heads.iter().enumerate() {
                        let others_hold = if !holds_part.is_empty() {
                            (0..k).all(|p| p == i || holds_part[mi][p])
                        } else {
                            let mut all = true;
                            for p in 0..k {
                                if p != i && !d.attempt(&fields[p], &m[p])? {
                                    all = false;
                                    break;
                                }
                            }
                            all
                        };
                        if others_hold {
                            let id = d.ident(&m[i]);
                            if !projected.iter().any(|(x, _)| *x == id) {
                                projected.push((id, m[i].clone()));
                            }
                        }
                    }
                    if projected.len() < 2 {
                        return Err(SubErr::Mismatch);
                    }
                    projected.sort_unstable_by_key(|(id, _)| *id);
                    let proj = Type::Set(TypSlice::from_iter(
                        projected.into_iter().map(|(_, t)| t),
                    ));
                    d.keep.push(proj.clone());
                    d.sub(env, &fields[i], &proj)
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
            return self.split_coord(sub, ms, &fields, coord, alts, budget);
        }
        let Some((coord, alts)) = self.pick_split(&fields, &|_| false)? else {
            return Ok(false);
        };
        self.split_coord(sub, ms, &fields, coord, alts, budget)
    }

    fn matching_heads(
        &mut self,
        ms: &[Type],
        sub: &Type,
    ) -> Result<(SmallVec<[SmallVec<[Type; 8]>; 8]>, bool)> {
        let mut heads: SmallVec<[SmallVec<[Type; 8]>; 8]> = SmallVec::new();
        let mut has_other = false;
        let mut seen_refs: LPooled<AHashSet<Side>> = LPooled::take();
        let mut stack: SmallVec<[Type; 8]> = ms.iter().rev().cloned().collect();
        while let Some(m) = stack.pop() {
            let m = self.decided_inst(&m).into_owned();
            match &m {
                Type::Set(inner) => stack.extend(inner.iter().rev().cloned()),
                Type::App(c, x) => {
                    if let Some(filled) = Type::app_filled(c, x) {
                        let filled = self.pin(filled);
                        stack.push(filled);
                    } else if let Some(parts) = same_head_parts(sub, &m) {
                        heads.push(parts);
                    }
                }
                Type::Ref(r) if self.env.trait_of_ref(r).is_none() => {
                    let id = self.ident(&m);
                    if seen_refs.insert(id)
                        && let Some(exp) = self.expand(&m)?
                    {
                        stack.push(exp);
                    }
                }
                Type::Bound(_) | Type::Ref(_) => has_other = true,
                other if matches!(self.cell_kind_var(other), Some(CellKind::Open)) => {
                    has_other = true;
                }
                other => {
                    if let Some(parts) = same_head_parts(sub, other) {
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
        sub: &Type,
        ms: &[Type],
        fields: &[Type],
        coord: usize,
        alts: SmallVec<[Type; 4]>,
        budget: &mut usize,
    ) -> SubResult<bool> {
        if alts.len() - 1 > *budget {
            return Ok(false);
        }
        *budget -= alts.len() - 1;
        for alt in alts {
            let mut chosen: SmallVec<[Type; 8]> = fields.iter().cloned().collect();
            chosen[coord] = alt;
            let one = rebuild_container(sub, chosen);
            self.keep.push(one.clone());
            let mut held = false;
            for m in ms.iter() {
                if self.attempt(&one, m)? {
                    held = true;
                    break;
                }
            }
            if !held && !self.distributed_step(&one, ms, budget)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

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
            && let Type::Rigid(v) = &t
            && !self.through.contains(&v.slot_addr())
            && let [bound] = &v
                .bounds()
                .iter()
                .filter(|c| !matches!(c, Type::Bound(_)))
                .cloned()
                .collect::<SmallVec<[Type; 2]>>()[..]
            && !bound.has_free()
        {
            let addr = v.slot_addr();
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

    fn relate_cell_pair(
        &mut self,
        sub_addr: usize,
        sub_lower: &[Type],
        sub_upper: &[Type],
        sup_addr: usize,
        sup_upper: &[Type],
    ) -> SubResult {
        let active_key = (sub_addr, sup_addr, self.invariant);
        if let Some(&d) = self.active_cell_pairs.get(&active_key) {
            self.relied = self.relied.min(d);
            return Ok(());
        }
        let entry_ver = self.inst_ver;
        let key = (active_key.0, active_key.1, active_key.2, entry_ver);
        match self.cell_pairs.get(&key) {
            Some(&REFUSED) => return Err(SubErr::Mismatch),
            Some(&d) => {
                self.relied = self.relied.min(d);
                return Ok(());
            }
            None => (),
        }
        let depth = self.depth;
        self.active_cell_pairs.insert(active_key, depth);
        let before = std::mem::replace(&mut self.relied, NONE);
        let env = self.env;
        let res = (|| -> SubResult {
            for c in sup_upper.iter() {
                for l in sub_lower.iter() {
                    self.sub(env, l, c)?;
                }
                if !sub_upper.is_empty() {
                    let mut held = false;
                    for u in sub_upper.iter() {
                        if self.attempt(u, c)? {
                            held = true;
                            break;
                        }
                    }
                    if !held {
                        return Err(SubErr::Mismatch);
                    }
                }
            }
            Ok(())
        })();
        self.active_cell_pairs.remove(&active_key);
        let relied = match self.relied {
            d if d >= depth => NONE,
            d => d,
        };
        self.relied = before.min(relied);
        if self.inst_ver == entry_ver {
            match &res {
                Ok(()) => {
                    self.cell_pairs.insert(key, relied);
                    if relied != NONE {
                        self.trail.push(Undo::CellPair(key));
                    }
                }
                Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_))
                    if self.through.is_empty() =>
                {
                    self.cell_pairs.insert(key, REFUSED);
                }
                Err(_) => (),
            }
        }
        res
    }

    fn rollback(&mut self, mark: usize, saved_relied: usize) {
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

    fn relate_fn_body(
        &mut self,
        f_sub: &FnType,
        f_sup: &FnType,
        own: &[(super::rigid::QuantVar, usize)],
    ) -> SubResult {
        let env = self.env;
        relate_fn_core(self, env, f_sub, f_sup, FnPolicy::Decided)?;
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
                    let above = q.above();
                    let has_data = above.contains(&Type::Bound(Bound::Data));
                    let has_toml = above.contains(&Type::Bound(Bound::TomlData));
                    for c in above.iter() {
                        self.sub(env, &target, c)?;
                    }
                    if has_data && has_toml && target.toml_write_refusal(env).is_some() {
                        return Err(SubErr::Mismatch);
                    }
                }
                if !progress {
                    break;
                }
            }
        }
        Ok(())
    }
}

impl SubMode for Decided<'_> {
    fn prepare(&mut self, _env: &Env, t: &Type) -> SubResult<Type> {
        let cur = self.decided_inst(t).into_owned();
        if let Type::App(c, x) = &cur
            && let Some(filled) = Type::app_filled(c, x)
        {
            return Ok(self.pin(filled));
        }
        Ok(cur)
    }

    fn sub(&mut self, env: &Env, sub: &Type, sup: &Type) -> SubResult {
        ensure_sufficient(|| {
            let (sub, sup) = (self.decided_inst(sub), self.decided_inst(sup));
            let (sub, sup) = (&*sub, &*sup);
            let entry_ver = self.inst_ver;
            let key = sub
                .part_key()
                .zip(sup.part_key())
                .map(|(x, y)| (x, y, self.invariant, entry_ver));
            if let Some(k) = key {
                if k.0 == k.1 && !matches!(sup, Type::Ref(_)) {
                    return Ok(());
                }
                if !matches!(sup, Type::Ref(_)) && self.ident(sub) == self.ident(sup) {
                    return Ok(());
                }
                if let Some(&(r, relied)) = self.memo.get(&k) {
                    self.relied = self.relied.min(relied);
                    return if r { Ok(()) } else { Err(SubErr::Mismatch) };
                }
            }
            self.depth += 1;
            let depth = self.depth;
            let outer = std::mem::replace(&mut self.relied, NONE);
            let r = step(self, env, sub, sup);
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
                    Err(
                        SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_),
                    ) if self.through.is_empty() => {
                        if self.memo.insert(k, (false, NONE)).is_none() {
                            self.keep.push(sub.clone());
                            self.keep.push(sup.clone());
                        }
                    }
                    Ok(()) => {
                        if self.memo.insert(k, (true, relied)).is_none() {
                            self.keep.push(sub.clone());
                            self.keep.push(sup.clone());
                        }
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

    fn equal(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult {
        let outer = std::mem::replace(&mut self.invariant, true);
        let r = (|| {
            self.sub(env, a, b)?;
            self.sub(env, b, a)
        })();
        self.invariant = outer;
        r
    }

    fn try_sub(&mut self, f: impl FnOnce(&mut Self) -> SubResult) -> SubResult<bool> {
        let mark = self.trail.len();
        let saved_relied = self.relied;
        match f(self) {
            Ok(()) => Ok(true),
            Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_)) => {
                self.rollback(mark, saved_relied);
                Ok(false)
            }
            Err(SubErr::Error(e)) => {
                self.rollback(mark, saved_relied);
                Err(SubErr::Error(e))
            }
        }
    }

    fn mismatch(&self, _sub: &Type, _sup: &Type) -> SubErr {
        SubErr::Mismatch
    }

    fn handle_cells(
        &mut self,
        env: &Env,
        sub: &Type,
        sup: &Type,
        _raw_sup: &Type,
    ) -> SubResult<Option<()>> {
        // Trait on `sup` runs before local quantifiers / open cells so `q <= Eq`
        // checks `trait_holds` without binding `q := Eq`; a trait on `sub` never
        // flows into a value quantifier or open cell.
        if let Type::Ref(tr) = sup
            && env.trait_of_ref(tr).is_some()
        {
            return Ok(None);
        }
        if let Type::Ref(tr) = sub
            && env.trait_of_ref(tr).is_some()
        {
            return Ok(None);
        }
        let sub_q = Self::var_addr(sub).filter(|&a| self.is_unbound_quant_addr(a));
        let sup_q = Self::var_addr(sup).filter(|&a| self.is_unbound_quant_addr(a));
        match (sub_q, sup_q) {
            (Some(ya), Some(xa)) => {
                let dx = self.inst[&xa].0;
                let dy = self.inst[&ya].0;
                if dx >= dy {
                    self.bind_quantifier(xa, sub)?;
                } else {
                    self.bind_quantifier(ya, sup)?;
                }
                return Ok(Some(()));
            }
            (_, Some(xa)) => {
                self.bind_quantifier(xa, sub)?;
                return Ok(Some(()));
            }
            (Some(ya), _) => {
                self.bind_quantifier(ya, sup)?;
                return Ok(Some(()));
            }
            (None, None) => (),
        }
        let cell_bounds =
            |t: &Type| -> (usize, SmallVec<[Type; 1]>, SmallVec<[Type; 1]>) {
                match t {
                    Type::TVar(tv) => (tv.cell_addr(), tv.cell_lower(), tv.cell_above()),
                    Type::Scheme(sr) => (
                        sr.slot_addr(),
                        sr.lower().iter().cloned().collect(),
                        sr.bounds().iter().cloned().collect(),
                    ),
                    Type::Rigid(r) => (
                        r.slot_addr(),
                        r.lower().iter().cloned().collect(),
                        r.bounds().iter().cloned().collect(),
                    ),
                    _ => unreachable!(),
                }
            };
        let sub_kind = self.cell_kind_var(sub);
        let sup_kind = self.cell_kind_var(sup);
        match (sub_kind, sup_kind) {
            (Some(yk), Some(xk)) => match (yk, xk) {
                (CellKind::Rigid, CellKind::Rigid) => Ok(None),
                _ => {
                    let (ya, yl, yu) = cell_bounds(sub);
                    let (xa, _, xu) = cell_bounds(sup);
                    self.relate_cell_pair(ya, &yl, &yu, xa, &xu)?;
                    Ok(Some(()))
                }
            },
            (None, Some(xk)) if matches!(sub, Type::Rigid(_)) => match xk {
                CellKind::Rigid => Ok(None),
                CellKind::Made | CellKind::Open => {
                    let (ya, yl, yu) = cell_bounds(sub);
                    let (xa, _, xu) = cell_bounds(sup);
                    self.relate_cell_pair(ya, &yl, &yu, xa, &xu)?;
                    Ok(Some(()))
                }
            },
            (Some(yk), None) if matches!(sup, Type::Rigid(_)) => match yk {
                CellKind::Rigid => Ok(None),
                CellKind::Made | CellKind::Open => {
                    let (ya, yl, yu) = cell_bounds(sub);
                    let (xa, _, xu) = cell_bounds(sup);
                    self.relate_cell_pair(ya, &yl, &yu, xa, &xu)?;
                    Ok(Some(()))
                }
            },
            (None, Some(xk)) => match xk {
                CellKind::Made => Ok(Some(())),
                CellKind::Rigid => Ok(None),
                CellKind::Open => {
                    let (xa, _, xu) = cell_bounds(sup);
                    let sub_id = self.ident(sub);
                    let key = (xa, sub_id, self.invariant);
                    if let Some(&(_, _, _, d)) = self
                        .open_through
                        .iter()
                        .find(|&&(a, si, inv, _)| (a, si, inv) == key)
                    {
                        self.relied = self.relied.min(d);
                        return Ok(Some(()));
                    }
                    self.open_through.push((key.0, key.1, key.2, self.depth));
                    let res = (|| -> SubResult {
                        for c in xu.iter() {
                            self.sub(env, sub, c)?;
                        }
                        Ok(())
                    })();
                    self.open_through.pop();
                    res?;
                    Ok(Some(()))
                }
            },
            (Some(yk), None) => match yk {
                CellKind::Made | CellKind::Open => Ok(Some(())),
                CellKind::Rigid => Ok(None),
            },
            (None, None) => Ok(None),
        }
    }

    fn relate_bound(&mut self, env: &Env, sub: &Type, p: Bound) -> SubResult {
        let t = if self.inst.is_empty() {
            Cow::Borrowed(sub)
        } else {
            Cow::Owned(self.subst(sub))
        };
        let t = &*t;
        let rigid = if self.sealed {
            RigidCheck::All
        } else if self.skolem_count > 0 {
            RigidCheck::Skolems
        } else {
            RigidCheck::None
        };
        let ok = match p {
            Bound::Concrete => {
                t.concrete_holds(env) && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::Data => t.data_holds(env) && check_fixed_vars(env, p, t, rigid)?,
            Bound::Function => t.function_holds(env, false, rigid)?,
            Bound::Singleton => t.singleton_holds(env, false, rigid)?,
            Bound::OneNumber => t.one_number_holds(env, false, rigid)?,
            Bound::NoError => !t.may_be_error(env, false, rigid)?,
            Bound::NoFun => t.no_fun_holds(env, rigid)?,
            Bound::Discernible => {
                t.discernible(env, false) && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::Ordered => {
                t.discernible(env, true) && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::PackData => {
                let refusal = match self.defer_rigid_untagged {
                    true => t.pack_refusal_defer_rigid(env),
                    false => t.pack_refusal(env),
                };
                t.data_holds(env)
                    && refusal.is_none()
                    && check_fixed_vars(env, Bound::Data, t, rigid)?
                    && check_fixed_vars(env, p, t, rigid)?
            }
            Bound::JsonData | Bound::TomlData => {
                let refusal = match self.defer_rigid_untagged {
                    true => t.text_refusal_defer_rigid(env),
                    false => t.text_refusal(env),
                };
                t.data_holds(env)
                    && refusal.is_none()
                    && check_fixed_vars(env, Bound::Data, t, rigid)?
                    && check_fixed_vars(env, p, t, rigid)?
            }
        };
        if ok { Ok(()) } else { Err(SubErr::Mismatch) }
    }

    fn relate_trait(
        &mut self,
        env: &Env,
        sub: &Type,
        _sup: &Type,
        tid: TraitId,
    ) -> SubResult {
        let t = if self.inst.is_empty() {
            Cow::Borrowed(sub)
        } else {
            Cow::Owned(self.subst(sub))
        };
        if Type::implements(tid, env, &t)? { Ok(()) } else { Err(SubErr::Mismatch) }
    }

    fn below_union(
        &mut self,
        env: &Env,
        sub: &Type,
        ms: &[Type],
        sup: &Type,
    ) -> SubResult {
        if ms.len() > 8 && self.inst.is_empty() {
            let ptr = ms.as_ptr() as usize;
            let key = (ptr, self.inst_ver);
            let need_index = self
                .set_index
                .get_or_insert_with(|| (LPooled::take(), LPooled::take()))
                .0
                .insert(key);
            if need_index {
                self.keep.push(sup.clone());
                for (i, m) in ms.iter().enumerate() {
                    let id = self.ident(m);
                    self.set_index
                        .as_mut()
                        .unwrap()
                        .1
                        .entry((ptr, key.1, id))
                        .or_insert(i);
                    if let Type::Ref(r) = m
                        && r.params.is_empty()
                        && env.trait_of_ref(r).is_none()
                        && let Ok(Some(exp)) = self.expand(m)
                    {
                        let eid = self.ident(&exp);
                        self.set_index
                            .as_mut()
                            .unwrap()
                            .1
                            .entry((ptr, key.1, eid))
                            .or_insert(i);
                    }
                }
            }
            let sid = self.ident(sub);
            let hit = self
                .set_index
                .as_ref()
                .and_then(|(_, members)| members.get(&(ptr, key.1, sid)).copied());
            if let Some(idx) = hit
                && self.attempt(sub, &ms[idx])?
            {
                return Ok(());
            }
        }
        for m in ms.iter() {
            if self.attempt(sub, m)? {
                return Ok(());
            }
        }
        if let Type::Primitive(p) = sub
            && p.len() > 1
        {
            for bit in p.iter() {
                let one = Type::Primitive(bit.into());
                self.below_union(env, &one, ms, sup)?;
            }
            return Ok(());
        }
        if self.distributed(sub, ms)? {
            return Ok(());
        }
        if let Type::ByRef(Mutability::Mut, inner) = sub {
            let shared = self.pin(Type::ByRef(Mutability::Shared, inner.clone()));
            if self.distributed(&shared, ms)? {
                return Ok(());
            }
        }
        if let Type::Ref(tr) = sub
            && env.trait_of_ref(tr).is_none()
        {
            return self.unfolded(env, sub, sup);
        }
        Err(SubErr::Mismatch)
    }

    fn unfolded(&mut self, env: &Env, sub: &Type, sup: &Type) -> SubResult {
        if let (Type::Ref(ra), Type::Ref(rb)) = (sub, sup)
            && unfolded_variance(self, env, ra, rb, true)?.is_some()
        {
            return Ok(());
        }
        let (Some(esub), Some(esup)) = (self.expand(sub)?, self.expand(sup)?) else {
            return Err(SubErr::Mismatch);
        };
        let active_key = (self.ident(sub), self.ident(sup), self.invariant);
        if let Some(&d) = self.active_names.get(&active_key) {
            self.relied = self.relied.min(d);
            return Ok(());
        }
        let entry_ver = self.inst_ver;
        let key = (active_key.0, active_key.1, active_key.2, entry_ver);
        match self.names.get(&key) {
            Some(&REFUSED) => return Err(SubErr::Mismatch),
            Some(&d) => {
                self.relied = self.relied.min(d);
                return Ok(());
            }
            None => (),
        }
        let def_key = |t: &Type| match t {
            Type::Ref(r) => r.resolve_peek(env).map(|d| d.def_key()),
            _ => None,
        };
        let def_pair = (def_key(sub), def_key(sup));
        // CR claude for claude: [bug/low] `steps` is never lowered or cleared during a
        // walk, so this cap counts every unfolding of a pair of definitions, not how
        // deep they nest. Each member of a union on the left is compared with a named
        // type on the right under one key, so a union of more than 1000 members is
        // refused against the same union by name with "type check exceeded the
        // recursive expansion limit", though nothing in it is recursive (999 members
        // pass, 1001 fail). A literal of a recursive type is refused the same way: with
        // ``type T = [`A(T), `B(T), `P(T, T), `L]``, a tree of 512 distinct leaf chains
        // given to `let y: T` fails, and "annotate the types" is no help since it is
        // annotated. Clearing the count when `active_names` becomes empty, as
        // `Solving::unfolded` does, fixes only the first, since the tree's outermost
        // unfolding stays open to the end. Take one off the count as each unfolding
        // ends, so it measures nesting: a divergent pair still reaches the cap, and
        // `names` keeps a repeated pair from being walked again. probe:
        // design/review-2026-12-26/repro/t-sub-wide-union-limit.py (t-sub-04)
        if self.steps.get(&def_pair).copied().unwrap_or(0) >= super::setops::WALK_PAIRS {
            return Err(anyhow!(
                "type check exceeded the recursive expansion limit ({} pairs) \
                 comparing {sup} and {sub}: annotate the types",
                super::setops::WALK_PAIRS
            )
            .into());
        }
        *self.steps.entry(def_pair).or_insert(0) += 1;
        let depth = self.depth;
        self.active_names.insert(active_key, depth);
        let before = std::mem::replace(&mut self.relied, NONE);
        let r = self.sub(env, &esub, &esup);
        self.active_names.remove(&active_key);
        let relied = match self.relied {
            d if d >= depth => NONE,
            d => d,
        };
        self.relied = before.min(relied);
        if self.inst_ver == entry_ver {
            match &r {
                Ok(()) => {
                    self.names.insert(key, relied);
                    if relied != NONE {
                        self.trail.push(Undo::Name(key));
                    }
                }
                Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_))
                    if self.through.is_empty() =>
                {
                    self.names.insert(key, REFUSED);
                }
                Err(_) => (),
            }
        }
        r
    }

    fn relate_fn(&mut self, _env: &Env, f_sub: &FnType, f_sup: &FnType) -> SubResult {
        use super::rigid::QuantVar;
        let mut added_skolems: SmallVec<[QuantVar; 4]> = SmallVec::new();
        if !f_sup.quantifiers.is_empty() {
            f_sup.each_quantifier_var(|_, qv| {
                let canon = match qv {
                    QuantVar::Cell(tv) => tv.open_cell().map(QuantVar::Cell),
                    QuantVar::Scheme(sr) => Some(QuantVar::Scheme(sr.clone())),
                };
                if let Some(c) = canon {
                    let addr = c.addr();
                    if !self.inst.contains_key(&addr)
                        && !added_skolems.iter().any(|a| a.addr() == addr)
                    {
                        added_skolems.push(c);
                    }
                }
            });
        }
        let mut own: SmallVec<[(QuantVar, usize); 4]> = SmallVec::new();
        if !f_sub.quantifiers.is_empty() {
            f_sub.each_quantifier_var(|_, qv| {
                let canon = match qv {
                    QuantVar::Cell(tv) => tv.open_cell().map(QuantVar::Cell),
                    QuantVar::Scheme(sr) => Some(QuantVar::Scheme(sr.clone())),
                };
                if let Some(c) = canon {
                    let addr = c.addr();
                    if !self.inst.contains_key(&addr)
                        && !added_skolems.iter().any(|a| a.addr() == addr)
                        && !own.iter().any(|(_, a)| *a == addr)
                    {
                        own.push((c, addr));
                    }
                }
            });
        }
        if added_skolems.is_empty() && own.is_empty() {
            return self.relate_fn_body(f_sub, f_sup, &[]);
        }
        self.fn_depth += 1;
        let depth = self.fn_depth;
        let trail_base = self.trail.len();
        let added_n = added_skolems.len() as u32;
        let (f_sub_skolem, f_sup_skolem) = if !added_skolems.is_empty() {
            let map = RigidGroup::from_quant_vars(&added_skolems, None, false, depth).map;
            self.skolem_count += added_n;
            (f_sub.replace_cells(&map), f_sup.replace_cells(&map))
        } else {
            (None, None)
        };
        let f_sub_ref = f_sub_skolem.as_ref().unwrap_or(f_sub);
        let f_sup_ref = f_sup_skolem.as_ref().unwrap_or(f_sup);
        for (_, addr) in own.iter() {
            self.inst.insert(*addr, (depth, None));
        }
        self.bump_inst();
        let r = self.relate_fn_body(f_sub_ref, f_sup_ref, &own);
        self.fn_depth -= 1;
        self.skolem_count -= added_n;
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

    fn push_through(&mut self, addr: usize) -> bool {
        if self.through.contains(&addr) {
            return false;
        }
        self.through.push(addr);
        true
    }

    fn pop_through(&mut self) {
        self.through.pop();
    }

    fn is_bare_open(&self, t: &Type) -> bool {
        Self::var_addr(t).is_some_and(|a| self.is_unbound_quant_addr(a))
            || matches!(self.cell_kind_var(t), Some(CellKind::Open | CellKind::Made))
    }

    fn may_hide_open(&self, t: &Type) -> bool {
        !t.is_tvar_free()
    }

    fn expand_one_ref(&mut self, _env: &Env, t: &Type) -> SubResult<Option<Type>> {
        Ok(self.expand(t)?)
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
        walked: PinnedKeySet<bool>,
        seen_refs: LPooled<AHashSet<(TypeDefId, DefSlice, bool)>>,
        seen_abs: LPooled<AHashSet<(AbstractId, DefSlice, bool)>>,
        active_rigids: SmallVec<[usize; 4]>,
    }
    impl Walk<'_> {
        fn go(&mut self, t: &Type, nested: bool) -> Result<bool> {
            ensure_sufficient(|| match t {
                Type::Rigid(r) if self.rigid.is_fixed(r) => {
                    if self.p == Bound::TomlData && nested {
                        if r.conjunct_implies(self.env, &self.bound)? {
                            return Ok(true);
                        }
                        let addr = r.slot_addr();
                        if self.active_rigids.contains(&addr) {
                            return Ok(false);
                        }
                        self.active_rigids.push(addr);
                        let mut ok = false;
                        for c in r.bounds().iter() {
                            if !c.is_predicate()
                                && !c.is_trait_ref(self.env)
                                && !matches!(c, Type::Any)
                                && c.data_holds(self.env)
                                && c.text_refusal(self.env).is_none()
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
                    r.conjunct_implies(self.env, &self.bound)
                }
                Type::Rigid(_) | Type::Scheme(_) => Ok(true),
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.go(&b, nested),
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
                        Some(body) => self.go(&body, nested),
                        None => Ok(true),
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => self.go(&filled, nested),
                    None if self.p == Bound::PackData => self.go(x, true),
                    None => Ok(true),
                },
                t => {
                    if !self.walked.visit_part(t, nested) {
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
                            Bound::JsonData | Bound::TomlData => {
                                check_fixed_vars(self.env, Bound::PackData, e, self.rigid)
                            }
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
                        Type::Settled(s) => self.go(&s.typ, nested),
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
                                self.go(&rep, true)
                            }
                            Bound::PackData => {
                                let inspects_rep = self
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
        walked: PinnedKeySet::new(),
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

    /// Whether `self` holds `t`: in a check by bounds as the solver would
    /// relate them, binding nothing; outside one, the relation over decided
    /// types ([`holds`]).
    pub fn contains(&self, env: &Env, t: &Self) -> Result<bool> {
        if let Some(fits) = super::bounds::with(|s| s.attempt(env, t, self)) {
            return Ok(fits);
        }
        let r = holds(env, self, t);
        if graphix_dbg_bind() {
            eprintln!("CONTAINS {self} >= {t} -> {r:?}");
        }
        r
    }

    /// `self` holds `t`: in a check by bounds the solver relates the two;
    /// outside one, the relation over decided types ([`holds`]).
    pub fn check_contains(&self, env: &Env, t: &Self) -> Result<()> {
        if let Some(r) = super::bounds::with(|s| s.constrain(env, t, self)) {
            return r;
        }
        let ok = holds(env, self, t)?;
        if graphix_dbg_bind() {
            eprintln!("CHK-CONTAINS {self} >= {t} -> {ok}");
        }
        match ok {
            true => Ok(()),
            false => Err(self.contains_mismatch(env, t)),
        }
    }

    fn discernible(&self, env: &Env, ordered: bool) -> bool {
        self.indiscernible(env, super::Open::Benign, ordered).is_none()
    }

    fn implements(tid: TraitId, env: &Env, t: &Type) -> Result<bool> {
        Type::trait_holds(tid, env, t)
    }
}

#[cfg(test)]
#[path = "sub_test.rs"]
mod test;
