use super::super::{
    Chained, Solving, Use, alike, deep, map_cells, rep, shallow, union_of,
    uses::{
        ChainStatus, chain_payload, chain_status, chain_struct_ambiguous,
        chain_var_ambiguous,
    },
};
use super::{
    ELEMS, ELEMS_OPEN, LENGTHS, PAYLOAD, Pat, SelectUndo, WITHIN, admitted, blind, elems,
    elems_left, elems_open, elems_open_left, empty, format_missing, left, lengths,
    nothing, payload_left, plain, split, tag, unsplit, within_left,
};
use crate::{
    Gc, GcSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Mutability, TVar, TraitId, Type, TypeRef, cast::Indiscernible,
        node_addr, setops::strictly_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ops::ControlFlow;

/// What one pattern makes of one type: the part it admits, what it
/// leaves, and what its names are bound to.
#[derive(Clone)]
pub(super) struct Routed {
    pub(super) part: Type,
    pub(super) rest: Type,
    pub(super) binds: Vec<(TVar, Type)>,
}

#[derive(Clone, Copy)]
pub(super) struct RouteOpts {
    need_rest: bool,
    coarsen_split: bool,
    under_open_cell: bool,
}

impl RouteOpts {
    #[cfg(test)]
    pub(super) const fn default_route() -> Self {
        Self { need_rest: true, coarsen_split: false, under_open_cell: false }
    }

    fn key_bits(self, cap: bool) -> u8 {
        (cap as u8)
            | ((self.need_rest as u8) << 1)
            | ((self.coarsen_split as u8) << 2)
            | ((self.under_open_cell as u8) << 3)
    }
}

/// Memo for recursive `route` calls over unions and or-patterns.
pub(super) struct RouteMemo {
    /// Exact `Arc`-identity hits: keeping `Type` alive guarantees `node_addr`
    /// is never reused for the duration of the call, so this is O(1) and safe
    /// even when `Type` contains unbound `TVar`s.
    by_addr: LPooled<AHashMap<(usize, u8, usize), (Type, Routed)>>,
    /// Structural hits for small `TVar`-free types (catching distinct `Arc`s
    /// of the same `Type::Ref` or small union).
    by_closed: LPooled<AHashMap<(usize, u8, Type), Routed>>,
    /// Structural hits for small types containing `TVar`s, compared by
    /// `strictly_identical` (cell identity) so distinct unbound cells never collide.
    by_open: LPooled<AHashMap<(usize, u8), SmallVec<[(Type, Routed); 2]>>>,
}

impl RouteMemo {
    pub(super) fn new() -> Self {
        Self {
            by_addr: LPooled::take(),
            by_closed: LPooled::take(),
            by_open: LPooled::take(),
        }
    }
}

enum SmallKind {
    Closed,
    Open,
    TooLarge,
}

/// Classify `t` within a bounded node budget so memo hashing never walks a
/// deep shared DAG and types holding any `TVar` never enter a `Type`-keyed map.
fn small_kind(t: &Type) -> SmallKind {
    fn go(t: &Type, budget: &mut usize, open: &mut bool) -> bool {
        if *budget == 0 {
            return false;
        }
        *budget -= 1;
        ensure_sufficient(|| match t {
            Type::TVar(_) => {
                *open = true;
                true
            }
            Type::Ref(r) => {
                *open = true;
                r.params.iter().all(|c| go(c, budget, open))
            }
            Type::Fn(_) => false,
            t => t
                .try_for_each_child(&mut |c| {
                    if go(c, budget, open) {
                        ControlFlow::Continue(())
                    } else {
                        ControlFlow::Break(())
                    }
                })
                .is_continue(),
        })
    }
    let mut budget = 64;
    let mut open = false;
    match go(t, &mut budget, &mut open) {
        false => SmallKind::TooLarge,
        true if open => SmallKind::Open,
        true => SmallKind::Closed,
    }
}

/// Merge bindings targeting the same cell into one union so repeated visits
/// to a pattern over union members keep `binds` bounded by the pattern's variables.
fn merge_binds(binds: Vec<(TVar, Type)>) -> Vec<(TVar, Type)> {
    if binds.len() <= 1 {
        return binds;
    }
    let mut index: LPooled<AHashMap<usize, usize>> = LPooled::take();
    let mut grouped: LPooled<Vec<(TVar, SmallVec<[Type; 2]>)>> = LPooled::take();
    for (v, t) in binds {
        match index.get(&v.cell_addr()).copied() {
            Some(idx) => grouped[idx].1.push(t),
            None => {
                let idx = grouped.len();
                index.insert(v.cell_addr(), idx);
                grouped.push((v, SmallVec::from_elem(t, 1)));
            }
        }
    }
    grouped
        .drain(..)
        .map(|(v, ts)| {
            let t = match ts.len() {
                1 => ts.into_iter().next().unwrap(),
                _ => union_of(ts),
            };
            (v, t)
        })
        .collect()
}

/// Remaining scrutinee members during a select's arm walk, bucketed by head
/// so each arm touches only the members it can match.
pub(super) struct Reach {
    variants: LPooled<AHashMap<ArcStr, SmallVec<[Type; 1]>>>,
    tuples: LPooled<AHashMap<usize, SmallVec<[Type; 1]>>>,
    abstracts: LPooled<AHashMap<AbstractId, SmallVec<[Type; 1]>>>,
    other: LPooled<Vec<Type>>,
    wild: LPooled<Vec<Type>>,
    count: usize,
}

pub(super) enum PatTarget<'a> {
    Any,
    Variants(SmallVec<[&'a ArcStr; 2]>),
    Tuple(usize),
    Abs(AbstractId),
    Other,
    All,
}

fn is_marker_tag(tag: &ArcStr) -> bool {
    tag.as_str() == WITHIN
        || tag.as_str() == PAYLOAD
        || tag.starts_with(LENGTHS)
        || tag.starts_with(ELEMS)
        || tag.starts_with(ELEMS_OPEN)
}

pub(super) fn pat_target(pat: &Pat) -> PatTarget<'_> {
    match pat.strip_whole() {
        Pat::Any(_) => PatTarget::Any,
        Pat::Variant(_, tag, _) => PatTarget::Variants(SmallVec::from_elem(tag, 1)),
        Pat::Tuple(_, ps) => PatTarget::Tuple(ps.len()),
        Pat::Abs(_, id, _) => PatTarget::Abs(*id),
        Pat::Struct(..)
        | Pat::Elems { .. }
        | Pat::ElemsPrefix { .. }
        | Pat::ElemsSuffix { .. } => PatTarget::Other,
        Pat::Lit(lit, _) | Pat::LitVal(lit, _) if matches!(lit, Type::Primitive(_)) => {
            PatTarget::Other
        }
        Pat::Or(ps) if !ps.is_empty() => {
            let mut tags: SmallVec<[&ArcStr; 2]> = SmallVec::new();
            for p in ps {
                let Pat::Variant(_, tag, _) = p.strip_whole() else {
                    return PatTarget::All;
                };
                if !tags.contains(&tag) {
                    tags.push(tag);
                }
            }
            PatTarget::Variants(tags)
        }
        Pat::Test(test, _) => match test {
            Type::Variant(tag, ..) if !is_marker_tag(tag) => {
                PatTarget::Variants(SmallVec::from_elem(tag, 1))
            }
            Type::Tuple(ts) => PatTarget::Tuple(ts.len()),
            _ => PatTarget::All,
        },
        _ => PatTarget::All,
    }
}

impl Reach {
    pub(super) fn from_type(env: &Env, t: Type) -> Self {
        let mut r = Self {
            variants: LPooled::take(),
            tuples: LPooled::take(),
            abstracts: LPooled::take(),
            other: LPooled::take(),
            wild: LPooled::take(),
            count: 0,
        };
        r.push(env, t);
        r
    }

    pub(super) fn is_empty(&self) -> bool {
        self.count == 0
    }

    fn push(&mut self, env: &Env, t: Type) {
        if nothing(&t) || empty(env, &t) {
            return;
        }
        if let Type::Set(ms) = &t {
            for m in ms.iter() {
                self.push(env, m.clone());
            }
            return;
        }
        self.count += 1;
        if within_left(&t).is_some() {
            self.wild.push(t);
        } else if let Some((whole, _)) = payload_left(&t) {
            match whole {
                Type::Abstract { id, .. } => {
                    self.abstracts.entry(id).or_default().push(t);
                }
                _ => self.wild.push(t),
            }
        } else if lengths(&t).is_some()
            || elems_left(&t).is_some()
            || elems_open_left(&t).is_some()
        {
            self.other.push(t);
        } else {
            match &t {
                Type::Variant(tag, ..) => {
                    self.variants.entry(tag.clone()).or_default().push(t);
                }
                Type::Tuple(ts) => {
                    self.tuples.entry(ts.len()).or_default().push(t);
                }
                Type::Abstract { id, .. } => {
                    self.abstracts.entry(*id).or_default().push(t);
                }
                Type::Any
                | Type::Bound(_)
                | Type::TVar(_)
                | Type::Ref(_)
                | Type::App(..) => {
                    self.wild.push(t);
                }
                _ => self.other.push(t),
            }
        }
    }

    fn collect_all(&self, out: &mut Vec<Type>) {
        out.extend(self.variants.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.tuples.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.abstracts.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.other.iter().cloned());
        out.extend(self.wild.iter().cloned());
    }

    fn drain_all(&mut self, out: &mut Vec<Type>) {
        out.extend(self.variants.drain().flat_map(|(_, v)| v));
        out.extend(self.tuples.drain().flat_map(|(_, v)| v));
        out.extend(self.abstracts.drain().flat_map(|(_, v)| v));
        out.extend(self.other.drain(..));
        out.extend(self.wild.drain(..));
        self.count = 0;
    }

    /// Collect (without removing) the members that `target` can touch.
    pub(super) fn peek_target(&self, target: &PatTarget<'_>, out: &mut Vec<Type>) {
        match target {
            PatTarget::Any | PatTarget::All => self.collect_all(out),
            PatTarget::Variants(tags) => {
                for tag in tags {
                    if let Some(ms) = self.variants.get(*tag) {
                        out.extend(ms.iter().cloned());
                    }
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Tuple(n) => {
                if let Some(ms) = self.tuples.get(n) {
                    out.extend(ms.iter().cloned());
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Abs(id) => {
                if let Some(ms) = self.abstracts.get(id) {
                    out.extend(ms.iter().cloned());
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Other => {
                out.extend(self.other.iter().cloned());
                out.extend(self.wild.iter().cloned());
            }
        }
    }

    /// Remove and return the members that `target` can touch.
    fn take_target(&mut self, target: &PatTarget<'_>, out: &mut Vec<Type>) {
        let take_wild = |wild: &mut Vec<Type>, count: &mut usize, out: &mut Vec<Type>| {
            *count -= wild.len();
            out.extend(wild.drain(..));
        };
        match target {
            PatTarget::Any | PatTarget::All => self.drain_all(out),
            PatTarget::Variants(tags) => {
                for tag in tags {
                    if let Some(ms) = self.variants.remove(*tag) {
                        self.count -= ms.len();
                        out.extend(ms);
                    }
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Tuple(n) => {
                if let Some(ms) = self.tuples.remove(n) {
                    self.count -= ms.len();
                    out.extend(ms);
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Abs(id) => {
                if let Some(ms) = self.abstracts.remove(id) {
                    self.count -= ms.len();
                    out.extend(ms);
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Other => {
                self.count -= self.other.len();
                out.extend(self.other.drain(..));
                take_wild(&mut self.wild, &mut self.count, out);
            }
        }
    }

    fn into_type(mut self) -> Type {
        if self.count == 0 {
            return Type::Bottom;
        }
        let mut all: LPooled<Vec<Type>> = LPooled::take();
        self.drain_all(&mut all);
        union_of(all.drain(..))
    }
}

/// Whether `t` reaches any core `ErrChain` through `Ref`, `App`, or `Abstract`
/// representations; lets `select_chain_waits` return in one linear pass over
/// `t` when no chain is present.
fn has_errchain(env: &Env, t: &Type) -> Result<bool> {
    struct Walk {
        nodes: LPooled<AHashSet<usize>>,
        keep: LPooled<Vec<Type>>,
        refs_open: LPooled<Vec<Type>>,
        abs_ids: LPooled<AHashSet<AbstractId>>,
    }
    fn go(env: &Env, t: &Type, w: &mut Walk) -> Result<bool> {
        ensure_sufficient(|| {
            let t = shallow(t);
            if chain_payload(env, &t).is_some() {
                return Ok(true);
            }
            match &t {
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(body) => {
                        w.keep.push(body.clone());
                        go(env, &body, w)
                    }
                    None => Ok(false),
                },
                Type::Ref(_) => {
                    if let Some(a) = node_addr(&t)
                        && !w.nodes.insert(a)
                    {
                        return Ok(false);
                    }
                    if w.refs_open.iter().any(|s| strictly_identical(s, &t)) {
                        return Ok(false);
                    }
                    w.refs_open.push(t.clone());
                    match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                        Some(body) => {
                            w.keep.push(body.clone());
                            go(env, &body, w)
                        }
                        None => Ok(false),
                    }
                }
                Type::Abstract { id, params } => {
                    if let Some(a) = node_addr(&t)
                        && !w.nodes.insert(a)
                    {
                        return Ok(false);
                    }
                    for p in params.iter() {
                        if go(env, p, w)? {
                            return Ok(true);
                        }
                    }
                    if !w.abs_ids.insert(*id) {
                        return Ok(false);
                    }
                    match rep(env, id, params) {
                        Some(body) => {
                            w.keep.push(body.clone());
                            go(env, &body, w)
                        }
                        None => Ok(false),
                    }
                }
                Type::Fn(_) => Ok(false),
                t => {
                    if let Some(a) = node_addr(t)
                        && !w.nodes.insert(a)
                    {
                        return Ok(false);
                    }
                    let mut res = Ok(false);
                    let _ = t.try_for_each_child::<()>(&mut |c| match go(env, c, w) {
                        Ok(true) => {
                            res = Ok(true);
                            ControlFlow::Break(())
                        }
                        Ok(false) => ControlFlow::Continue(()),
                        Err(e) => {
                            res = Err(e);
                            ControlFlow::Break(())
                        }
                    });
                    res
                }
            }
        })
    }
    let mut w = Walk {
        nodes: LPooled::take(),
        keep: LPooled::take(),
        refs_open: LPooled::take(),
        abs_ids: LPooled::take(),
    };
    go(env, t, &mut w)
}

/// The open cells of `t` a pattern could look into: every one but those
/// of a function's type, which no pattern looks into.
fn undecided(t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    fn go(t: &Type, seen: &mut AHashSet<usize>, out: &mut SmallVec<[TVar; 4]>) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if let Some(b) = tv.binding() {
                    if seen.insert(tv.cell_addr()) {
                        go(&b, seen, out);
                    }
                } else if !tv.is_rigid()
                    && seen.insert(tv.cell_addr())
                    && !out.iter().any(|u| u.same_cell(tv))
                {
                    out.push(tv.clone())
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            Type::Array(t) | Type::List(t) | Type::Error(t) | Type::ByRef(_, t) => {
                go(t, seen, out)
            }
            Type::Map(m) => {
                go(&m.key, seen, out);
                go(&m.value, seen, out);
            }
            Type::Tuple(ts) | Type::Variant(_, ts, _) | Type::Set(ts) => {
                ts.iter().for_each(|t| go(t, seen, out))
            }
            Type::Abstract { params, .. } => params.iter().for_each(|t| go(t, seen, out)),
            Type::Ref(r) => r.params.iter().for_each(|t| go(t, seen, out)),
            Type::App(c, x) => {
                go(c, seen, out);
                go(x, seen, out);
            }
            Type::Struct(fs) => fs.iter().for_each(|(_, t, _)| go(t, seen, out)),
            _ => (),
        })
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    go(t, &mut seen, out);
}

/// Whether a tag `t` holds, of a variant or of one inside a tuple or a
/// payload, is not the one `pat` tests there: the pattern takes nothing of
/// `t`, whatever its undecided parts turn out to be.
fn of_another_tag(pat: &Pat, t: &Type) -> bool {
    let parts = |ps: &[Pat], ts: &[Type]| {
        ps.len() == ts.len()
            && ps.iter().zip(ts.iter()).any(|(p, t)| of_another_tag(p, t))
    };
    match (pat, t) {
        (Pat::Whole(_, p), _) => of_another_tag(p, t),
        (Pat::Variant(_, tag, ps), Type::Variant(u, ts, _)) => tag != u || parts(ps, ts),
        (Pat::Tuple(_, ps), Type::Tuple(ts)) => parts(ps, ts),
        _ => false,
    }
}

/// The cells of `t`, undecided, that `pat` looks into: a name or a
/// wildcard takes whatever is there, decided or not, and a member of
/// another tag is not the pattern's, whatever it holds.
pub(super) fn looked(env: &Env, pat: &Pat, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    ensure_sufficient(|| match (pat, t) {
        (Pat::Any(_), _) => (),
        (Pat::Whole(_, p), _) => looked(env, p, t, out),
        (Pat::Or(ps), _) => ps.iter().for_each(|p| looked(env, p, t, out)),
        (_, Type::Set(ms)) => ms.iter().for_each(|m| looked(env, pat, m, out)),
        // a pattern looks into what a typedef's name stands for
        (_, Type::Ref(_)) => match t.lookup_ref(env) {
            Ok(body) => looked(env, pat, &body, out),
            Err(_) => undecided(t, out),
        },
        _ if of_another_tag(pat, t) => (),
        (Pat::Tuple(_, ps), Type::Tuple(ts)) if ps.len() == ts.len() => {
            ps.iter().zip(ts.iter()).for_each(|(p, t)| looked(env, p, t, out))
        }
        (Pat::Variant(_, tag, ps), Type::Variant(u, ts, _))
            if tag == u && ps.len() == ts.len() =>
        {
            ps.iter().zip(ts.iter()).for_each(|(p, t)| looked(env, p, t, out))
        }
        (Pat::Struct(_, fs, exhaustive), Type::Struct(ts)) => {
            if (!exhaustive || fs.len() == ts.len())
                && fs.iter().all(|(n, _)| ts.iter().any(|(m, ..)| m == n))
            {
                for (n, p) in fs.iter() {
                    if let Some((_, ft, _)) = ts.iter().find(|(m, ..)| m == n) {
                        looked(env, p, ft, out);
                    }
                }
            }
        }
        (Pat::Abs(_, id, p), Type::Abstract { id: have, params }) => {
            if id == have
                && let Some(body) = rep(env, have, params)
            {
                looked(env, p, &body, out);
            }
        }
        // Slice patterns fall through to `undecided`: whether an Array/List can
        // have length >= 1 depends on whether its element type is inhabited.
        _ => undecided(t, out),
    })
}

impl Solving {
    pub(super) fn route_memo(
        &self,
        env: &Env,
        pat: &Pat,
        t: &Type,
        opts: RouteOpts,
        memo: Option<&mut RouteMemo>,
    ) -> Result<Routed> {
        ensure_sufficient(|| {
            if let Pat::Any(None) = pat {
                let t = self.expand(env, t);
                return Ok(match nothing(&t) {
                    true => Routed { part: Type::Bottom, rest: t, binds: vec![] },
                    false => Routed { part: t, rest: Type::Bottom, binds: vec![] },
                });
            }
            let captured = pat.captures() as u32;
            self.captures.set(self.captures.get() + captured);
            let r = match memo {
                None => self.route_in(env, pat, t, opts, None),
                Some(memo) => {
                    let pat_ptr = pat as *const Pat as usize;
                    let bits = opts.key_bits(self.captures.get() > 0);
                    let addr = node_addr(t);
                    if let Some(a) = addr
                        && let Some((_, hit)) = memo.by_addr.get(&(pat_ptr, bits, a))
                    {
                        Ok(hit.clone())
                    } else {
                        let kind = small_kind(t);
                        let cached = match kind {
                            SmallKind::Closed => {
                                memo.by_closed.get(&(pat_ptr, bits, t.clone())).cloned()
                            }
                            SmallKind::Open => {
                                memo.by_open.get(&(pat_ptr, bits)).and_then(|bucket| {
                                    bucket
                                        .iter()
                                        .find(|(k, _)| strictly_identical(k, t))
                                        .map(|(_, hit)| hit.clone())
                                })
                            }
                            SmallKind::TooLarge => None,
                        };
                        match cached {
                            Some(hit) => {
                                if let Some(a) = addr {
                                    memo.by_addr.insert(
                                        (pat_ptr, bits, a),
                                        (t.clone(), hit.clone()),
                                    );
                                }
                                Ok(hit)
                            }
                            None => match self.route_in(env, pat, t, opts, Some(memo)) {
                                Ok(r) => {
                                    if let Some(a) = addr {
                                        memo.by_addr.insert(
                                            (pat_ptr, bits, a),
                                            (t.clone(), r.clone()),
                                        );
                                    }
                                    match kind {
                                        SmallKind::Closed => {
                                            memo.by_closed.insert(
                                                (pat_ptr, bits, t.clone()),
                                                r.clone(),
                                            );
                                        }
                                        SmallKind::Open => {
                                            let bucket = memo
                                                .by_open
                                                .entry((pat_ptr, bits))
                                                .or_default();
                                            if bucket.len() < 16 {
                                                bucket.push((t.clone(), r.clone()));
                                            }
                                        }
                                        SmallKind::TooLarge => (),
                                    }
                                    Ok(r)
                                }
                                Err(e) => Err(e),
                            },
                        }
                    }
                }
            };
            self.captures.set(self.captures.get() - captured);
            r
        })
    }

    fn route_in(
        &self,
        env: &Env,
        pat: &Pat,
        t: &Type,
        opts: RouteOpts,
        mut memo: Option<&mut RouteMemo>,
    ) -> Result<Routed> {
        let orig_ref = matches!(t, Type::Ref(_)).then_some(t);
        let t = self.expand(env, t);
        if let Pat::Whole(v, p) = pat {
            let mut r = self.route_memo(env, p, orig_ref.unwrap_or(&t), opts, memo)?;
            if !nothing(&r.part) {
                r.binds.push((v.clone(), r.part.clone()))
            }
            return Ok(r);
        }
        // a pattern that looks into a declared variable sees its bound,
        // or what the arms before left of it; what it leaves is still
        // the variable, for an arm that names it
        let within = within_left(&t).or_else(|| match &t {
            Type::TVar(v) => Some((t.clone(), self.bound_of(env, v))),
            _ => None,
        });
        if let (Some((var, left)), false) = (within, matches!(pat, Pat::Any(_))) {
            let open_cell = matches!(&var, Type::TVar(v) if !v.is_rigid());
            let mut r = self.route_memo(
                env,
                pat,
                &left,
                RouteOpts { under_open_cell: opts.under_open_cell || open_cell, ..opts },
                memo,
            )?;
            // a variable that holds no error gives a pattern none
            let no_error = matches!(&var, Type::TVar(v)
                if v.cell_above().contains(&Type::Bound(Bound::NoError)));
            if no_error {
                let errors = Type::Primitive(Typ::Error.into());
                r.part = self.less(env, false, &r.part, &errors);
                if nothing(&r.part) {
                    return Ok(Routed {
                        part: Type::Bottom,
                        rest: t.clone(),
                        binds: vec![],
                    });
                }
            }
            let rest = match nothing(&r.rest) {
                true => Type::Bottom,
                false => tag(&ArcStr::from(WITHIN), [var, r.rest.clone()]),
            };
            return Ok(Routed { rest, ..r });
        }
        // a value over a declared constructor may be any implementor's:
        // a pattern that looks into it sees each, and takes nothing from
        // what is left, since another implementor may come

        if let Type::App(head, arg) = &t
            && let Type::TVar(c) = &**head
            && c.is_rigid()
            && !matches!(pat, Pat::Any(_))
        {
            let bounds = c.cell_above();
            let sealed_traits: SmallVec<[TraitId; 2]> = bounds
                .iter()
                .filter_map(|b| match b {
                    Type::Ref(tr) => env
                        .trait_of_ref(tr)
                        .filter(|id| env.trait_def(*id).is_some_and(|td| td.sealed)),
                    _ => None,
                })
                .collect();
            let sub_opts = RouteOpts { need_rest: false, ..opts };
            if sealed_traits.is_empty() {
                let r = self.route_memo(env, pat, &Type::Any, sub_opts, memo)?;
                return Ok(Routed { rest: t.clone(), ..r });
            }
            let mut narrowed: Option<Type> = None;
            for id in sealed_traits {
                let Some(list) = env.impls_of(id) else {
                    narrowed = Some(Type::Bottom);
                    break;
                };
                let members: SmallVec<[Type; 4]> = list
                    .iter()
                    .filter_map(|im| {
                        let widened = map_cells(&deep(&im.target), &mut |tv| {
                            Some(unsplit(&self.bound_of(env, tv)))
                        });
                        widened.fill_hole(arg)
                    })
                    .collect();
                let u = split(&union_of(members));
                narrowed = Some(match narrowed {
                    None => u,
                    Some(acc) => self.both(env, false, &acc, &u),
                });
            }
            let target = narrowed.unwrap_or(Type::Bottom);
            let r = self.route_memo(env, pat, &target, sub_opts, memo)?;
            return Ok(Routed { rest: t.clone(), ..r });
        }
        if let Type::Set(ms) = &t {
            let mut local = (memo.is_none() && ms.len() > 1).then(RouteMemo::new);
            let mut active = match memo {
                Some(m) => Some(m),
                None => local.as_mut(),
            };
            let mut parts: LPooled<Vec<Type>> = LPooled::take();
            let mut rests: LPooled<Vec<Type>> = LPooled::take();
            let mut binds = vec![];
            let mut all_whole = orig_ref.is_some() && !ms.is_empty();
            let mut all_rest = orig_ref.is_some() && !ms.is_empty();
            for m in ms.iter() {
                let r = self.route_memo(env, pat, m, opts, active.as_deref_mut())?;
                all_whole &= !empty(env, m) && !nothing(&r.part) && nothing(&r.rest);
                all_rest &= !nothing(&r.rest)
                    && ((node_addr(&r.rest).is_some()
                        && node_addr(&r.rest) == node_addr(m))
                        || strictly_identical(&r.rest, m));
                parts.push(r.part);
                rests.push(r.rest);
                binds.extend(r.binds)
            }
            let part = match (all_whole, orig_ref) {
                (true, Some(orig)) => orig.clone(),
                _ => union_of(parts.drain(..)),
            };
            let rest = match (all_rest, orig_ref) {
                (true, Some(orig)) => orig.clone(),
                _ => union_of(rests.drain(..)),
            };
            return Ok(Routed { part, rest, binds: merge_binds(binds) });
        }
        let named = |v: &Option<TVar>, part: &Type, mut binds: Vec<(TVar, Type)>| {
            if let Some(v) = v {
                binds.push((v.clone(), part.clone()))
            }
            binds
        };
        let none = || Routed {
            part: Type::Bottom,
            rest: orig_ref.unwrap_or(&t).clone(),
            binds: vec![],
        };
        // the products that fail in a first component

        let product_rests =
            |rs: &[Routed], xs: &[Type], wrap: &dyn Fn(Vec<Type>) -> Type| {
                if !opts.need_rest {
                    return match rs.iter().all(|r| nothing(&r.rest)) {
                        true => Type::Bottom,
                        false => wrap(xs.to_vec()),
                    };
                }
                for (r, x) in rs.iter().zip(xs.iter()) {
                    if !nothing(&r.rest)
                        && ((node_addr(&r.rest).is_some()
                            && node_addr(&r.rest) == node_addr(x))
                            || strictly_identical(&r.rest, x))
                    {
                        return orig_ref.cloned().unwrap_or_else(|| wrap(xs.to_vec()));
                    }
                }
                let mut rests: LPooled<Vec<Type>> = LPooled::take();
                let mut large_branch = false;
                for (i, r) in rs.iter().enumerate() {
                    if !nothing(&r.rest) {
                        let is_large = matches!(&r.rest, Type::Set(ms) if ms.len() >= 16);
                        let mut ts: Vec<Type> =
                            rs[..i].iter().map(|r| r.part.clone()).collect();
                        ts.push(r.rest.clone());
                        ts.extend(xs[i + 1..].iter().cloned());
                        if !ts.iter().any(nothing) {
                            if (opts.coarsen_split || large_branch || is_large)
                                && !rests.is_empty()
                            {
                                return orig_ref
                                    .cloned()
                                    .unwrap_or_else(|| wrap(xs.to_vec()));
                            }
                            large_branch |= is_large;
                            rests.push(wrap(ts))
                        }
                    }
                }
                union_of(rests.drain(..))
            };
        // each sub-pattern over its component; the part is a product, the
        // rest the products that fail in a first component
        let product = |all: &Option<TVar>,
                       ps: &[&Pat],
                       xs: &[Type],
                       mut memo: Option<&mut RouteMemo>,
                       wrap: &dyn Fn(Vec<Type>) -> Type|
         -> Result<Routed> {
            let rs: SmallVec<[Result<Routed>; 4]> = ps
                .iter()
                .zip(xs)
                .map(|(p, x)| self.route_memo(env, p, x, opts, memo.as_deref_mut()))
                .collect();
            if rs.iter().any(|r| matches!(r, Ok(r) if nothing(&r.part))) {
                return Ok(Routed {
                    part: Type::Bottom,
                    rest: orig_ref.cloned().unwrap_or_else(|| wrap(xs.to_vec())),
                    binds: vec![],
                });
            }
            let rs: SmallVec<[Routed; 4]> = rs.into_iter().collect::<Result<_>>()?;
            let rest = product_rests(&rs, xs, wrap);
            let part = wrap(rs.iter().map(|r| r.part.clone()).collect());
            let binds = rs.into_iter().flat_map(|r| r.binds).collect();
            Ok(Routed { binds: named(all, &part, binds), part, rest })
        };
        let any = |n: usize| vec![Type::Any; n];
        let route_tuples = |ps_refs: &[&Pat],
                            tuples: &Type,
                            memo: Option<&mut RouteMemo>|
         -> Result<Routed> {
            let k = ps_refs.len();
            let tuple_wrap = |ts: Vec<Type>| Type::Tuple(GcSlice::from(ts));
            Ok(match tuples {
                Type::Tuple(xs) if xs.len() == k => {
                    product(&None, ps_refs, xs, memo, &tuple_wrap)?
                }
                Type::Set(ms) => {
                    let mut local = (memo.is_none() && ms.len() > 1).then(RouteMemo::new);
                    let mut active = match memo {
                        Some(m) => Some(m),
                        None => local.as_mut(),
                    };
                    let mut parts: LPooled<Vec<Type>> = LPooled::take();
                    let mut rests: LPooled<Vec<Type>> = LPooled::take();
                    let mut binds = vec![];
                    for m in ms.iter() {
                        if let Type::Tuple(xs) = m
                            && xs.len() == k
                        {
                            let r = product(
                                &None,
                                ps_refs,
                                xs,
                                active.as_deref_mut(),
                                &tuple_wrap,
                            )?;
                            parts.push(r.part);
                            rests.push(r.rest);
                            binds.extend(r.binds);
                        } else {
                            rests.push(m.clone());
                        }
                    }
                    Routed {
                        part: union_of(parts.drain(..)),
                        rest: union_of(rests.drain(..)),
                        binds: merge_binds(binds),
                    }
                }
                _ => Routed { part: Type::Bottom, rest: tuples.clone(), binds: vec![] },
            })
        };
        match (pat, &t) {
            (_, t) if nothing(t) => Ok(none()),
            (Pat::Any(v), _) => Ok(Routed {
                part: t.clone(),
                rest: Type::Bottom,
                binds: named(v, &t, vec![]),
            }),
            (Pat::Test(test, p), _) => {
                let test = split(test);
                let r = self.route_memo(
                    env,
                    p,
                    &self.by_test(env, &t, &test, true),
                    opts,
                    memo,
                )?;
                let rest =
                    union_of([self.by_test(env, &t, &test, false), r.rest.clone()]);
                Ok(Routed { rest, ..r })
            }
            (Pat::Lit(lit, whole), _) => {
                let rest = match whole {
                    true => self.by_test(env, &t, lit, false),
                    false => orig_ref.unwrap_or(&t).clone(),
                };
                Ok(Routed { part: self.by_test(env, &t, lit, true), rest, binds: vec![] })
            }
            (Pat::LitVal(lit, v), _) => {
                let rest = match matches!(v, Value::Null) {
                    true => self.by_test(env, &t, lit, false),
                    false => orig_ref.unwrap_or(&t).clone(),
                };
                Ok(Routed { part: self.by_test(env, &t, lit, true), rest, binds: vec![] })
            }
            // which instance it is is not known: the payload is read as
            // every instance's fits, and no name takes the whole of a type
            // no one instance holds
            (Pat::Abs(all, id, p), Type::Any) => match env.abstract_reps.get(id) {
                Some(made) => {
                    let r = self.route_memo(
                        env,
                        p,
                        &split(&made.at_any_instance(env)),
                        RouteOpts { need_rest: false, ..opts },
                        memo,
                    )?;
                    if nothing(&r.part) {
                        return Ok(none());
                    }
                    if !opts.under_open_cell
                        && let Some(name) = blind(env, id, self.captures.get() > 0)
                    {
                        bail!(
                            "a name over the whole of a {name} needs its instance, as \
                             no one type holds every {name}; write the instance in a \
                             type test, `{name}<T> as ..`, or name the payload's parts \
                             alone"
                        );
                    }
                    if made.params.is_empty() {
                        let whole = Type::Abstract { id: *id, params: GcSlice::from([]) };
                        Ok(Routed {
                            part: whole.clone(),
                            rest: Type::Any,
                            binds: named(all, &whole, r.binds),
                        })
                    } else {
                        Ok(Routed {
                            part: Type::Any,
                            rest: Type::Any,
                            binds: named(all, &Type::Any, r.binds),
                        })
                    }
                }
                None => Ok(none()),
            },
            // what the arms before left of an abstract type's payload,
            // or all of it
            (Pat::Abs(all, id, p), _)
                if let Some((whole, payload)) =
                    payload_left(&t).or_else(|| match &t {
                        Type::Abstract { id: have, params } => {
                            Some((t.clone(), split(&rep(env, have, params)?)))
                        }
                        _ => None,
                    })
                    && matches!(&whole, Type::Abstract { id: have, .. } if have == id) =>
            {
                let r = self.route_memo(env, p, &payload, opts, memo)?;
                Ok(match nothing(&r.part) {
                    true => none(),
                    false => Routed {
                        part: whole.clone(),
                        rest: match nothing(&r.rest) {
                            true => Type::Bottom,
                            false => tag(
                                &ArcStr::from(PAYLOAD),
                                [whole.clone(), r.rest.clone()],
                            ),
                        },
                        binds: named(all, &whole, r.binds),
                    },
                })
            }
            (Pat::Or(ps), _) => {
                let mut local = (memo.is_none() && ps.len() > 1).then(RouteMemo::new);
                let mut active = match memo {
                    Some(m) => Some(m),
                    None => local.as_mut(),
                };
                let mut reach = t.clone();
                let mut parts: LPooled<Vec<Type>> = LPooled::take();
                let mut binds = vec![];
                for (idx, p) in ps.iter().enumerate() {
                    let alt_opts = if idx + 1 < ps.len() {
                        RouteOpts { need_rest: true, ..opts }
                    } else {
                        opts
                    };
                    let r =
                        self.route_memo(env, p, &reach, alt_opts, active.as_deref_mut())?;
                    parts.push(r.part);
                    binds.extend(r.binds);
                    reach = r.rest
                }
                Ok(Routed {
                    part: union_of(parts.drain(..)),
                    rest: reach,
                    binds: merge_binds(binds),
                })
            }
            // the arrays of one length the arms before left: a pattern
            // of that length, or a shorter one with a run, takes them as
            // the tuple of their elements
            (pat, _)
                if let Some((all, list, ps, run, suffix)) = pat.elems_parts()
                    && let Some((array, n, tuples)) = elems_left(&t) =>
            {
                let kind = matches!(&array, Type::List(_)) == list;
                let fits = match run {
                    None => ps.len() == n,
                    Some(_) => ps.len() <= n,
                };
                if !kind || !fits {
                    return Ok(none());
                }
                let any_pat = Pat::Any(None);
                let mut ps_refs: SmallVec<[&Pat; 8]> = SmallVec::with_capacity(n);
                if suffix {
                    ps_refs.resize(n - ps.len(), &any_pat);
                    ps_refs.extend(ps.iter());
                } else {
                    ps_refs.extend(ps.iter());
                    ps_refs.resize(n, &any_pat);
                }
                let r = route_tuples(&ps_refs, &tuples, memo)?;
                if nothing(&r.part) {
                    return Ok(none());
                }
                let mut binds = r.binds;
                if let Some(Some(v)) = run {
                    binds.push((v.clone(), array.clone()))
                }
                Ok(Routed {
                    binds: named(all, &array, binds),
                    rest: elems(&array, n, r.rest),
                    part: array,
                })
            }
            // the arrays of length >= n (and < from, excluding `taken`)
            // that earlier open-run arms left: their first/last `n` elements
            // are tracked in `tuples`
            // XCR claude for claude: [bug/low] A select that covers every array is
            // refused for a missing case when its open patterns test different numbers
            // of elements with the longer first, or test opposite ends, and the message
            // then names more than is missing. `graphix --no-cache --check` on the
            // debug build of 1ca0bc382:
            //    |x: Array<bool>| select x {
            //    [true, true, ..] => 0, [true, false, ..] => 1, [false, ..] => 2,
            //    [true] => 3, [] => 4 }
            // is refused with 'missing match cases: nothing matches Array<bool>', and
            //    |x: Array<bool>| select x {
            //    [true, ..] => 0, [.., true] => 1, [.., false] => 2, [] => 3 }
            // with 'nothing matches [false, ..]'. Both cover every array. The first is
            // accepted with the one-element pattern first (`[true, ..]`, `[false, true,
            // ..]`, `[false, false, ..]`, `[false]`, `[]`), and the second without its
            // first arm. The first is refused the same way over an array of two
            // variants. Where the rest is widened is not established: a rest of this
            // kind holds one `n` and one side, so a pattern with another `n` or the
            // other side presumably has no rest it can be taken from. The refusal is
            // safe; the message is not true, and nothing tells the author what to
            // write. Fix: either carry the rest across patterns of different `n` and
            // side (the tuples re-expressed at the larger `n`, the lengths below it as
            // exact lengths), or keep the refusal and have it say that these arms'
            // tests could not be combined and that a last `_` arm, or the shorter
            // pattern first, is what to write. Pin both programs either way; they are
            // cases S-open-n and S-open-n2 of paper/data/rules.cases, which expect the
            // refusal. (select-open-01)
            // 2026-12-18 gemini: Fixed product/route_tuples returning the outer
            // #elems_open rest on a non-matching tuple member (the S-open-n bug) and
            // generalized #elems_open to track both prefix and suffix widths (p, s)
            // with exact overlap unrolling (fixing S-open-n2 and missing-case
            // formatting `[false] | [false, .., false]`). Pinned in
            // typ::bounds::select::test::open_array_select_handles_longer_first_and_opposite_ends
            // and
            // lang::select::open_run_{longer_before_shorter,opposite_ends}_exhaustive.
            // paper/data/rules.cases (S-open-n, S-open-n2) left untouched for paper
            // update.
            (pat, _)
                if let Some((all, list, ps, run, pat_suffix)) = pat.elems_parts()
                    && let Some((array, taken, from, p, s, tuples)) =
                        elems_open_left(&t) =>
            {
                let e = match &array {
                    Type::Array(e) if !list => e.clone(),
                    Type::List(e) if list => e.clone(),
                    _ => return Ok(none()),
                };
                let min_len = p + s;
                let m = ps.len();
                let extend = |p_to: usize, s_to: usize| -> Type {
                    if p_to == p && s_to == s {
                        return tuples.clone();
                    }
                    let one = |xs: &[Type]| {
                        let mut v: LPooled<Vec<Type>> = LPooled::take();
                        v.extend(xs[..p].iter().cloned());
                        v.resize(p_to + (s_to - s), (*e).clone());
                        v.extend(xs[p..].iter().cloned());
                        Type::Tuple(GcSlice::from_iter(v.drain(..)))
                    };
                    match &tuples {
                        Type::Tuple(xs) if xs.len() == min_len => one(xs),
                        Type::Set(ms) => union_of(ms.iter().filter_map(|t| match t {
                            Type::Tuple(xs) if xs.len() == min_len => Some(one(xs)),
                            _ => None,
                        })),
                        _ => Type::Bottom,
                    }
                };
                let any_pat = Pat::Any(None);
                let build_open_refs = |p_len: usize, s_len: usize| {
                    let mut ps_refs: SmallVec<[&Pat; 8]> =
                        SmallVec::with_capacity(p_len + s_len);
                    if pat_suffix {
                        ps_refs.resize(p_len + (s_len - m), &any_pat);
                        ps_refs.extend(ps.iter());
                    } else {
                        ps_refs.extend(ps.iter());
                        ps_refs.resize(p_len + s_len, &any_pat);
                    }
                    ps_refs
                };
                match run {
                    None => {
                        let gone =
                            m < min_len || m >= from || (m < 64 && taken >> m & 1 == 1);
                        if gone {
                            return Ok(none());
                        }
                        let ext = extend(m - s, s);
                        let ps_refs: SmallVec<[&Pat; 8]> = ps.iter().collect();
                        let r = route_tuples(&ps_refs, &ext, memo)?;
                        if nothing(&r.part) {
                            return Ok(none());
                        }
                        let rest = match m < 64 {
                            true if opts.need_rest => union_of([
                                elems_open(&array, taken | 1 << m, from, p, s, tuples),
                                elems(&array, m, r.rest),
                            ]),
                            true => {
                                elems_open(&array, taken | 1 << m, from, p, s, tuples)
                            }
                            false => t.clone(),
                        };
                        Ok(Routed {
                            binds: named(all, &array, r.binds),
                            part: array,
                            rest,
                        })
                    }
                    Some(_) => {
                        let gone = m >= from
                            || (from <= 64
                                && (m.max(min_len)..from).all(|k| taken >> k & 1 == 1));
                        if gone {
                            return Ok(none());
                        }
                        let (p_to, s_to) =
                            if pat_suffix { (p, s.max(m)) } else { (p.max(m), s) };
                        let new_min = p_to + s_to;
                        if new_min == min_len {
                            let ps_refs = build_open_refs(p, s);
                            let r = route_tuples(&ps_refs, &tuples, memo)?;
                            if nothing(&r.part) {
                                return Ok(none());
                            }
                            let mut binds = r.binds;
                            if let Some(Some(v)) = run {
                                binds.push((v.clone(), array.clone()));
                            }
                            return Ok(Routed {
                                binds: named(all, &array, binds),
                                rest: elems_open(&array, taken, from, p, s, r.rest),
                                part: array,
                            });
                        }
                        let mut matched = false;
                        let mut binds = vec![];
                        let mut rests: LPooled<Vec<Type>> = LPooled::take();
                        let mut local = memo.is_none().then(RouteMemo::new);
                        let mut active = match memo {
                            Some(m) => Some(m),
                            None => local.as_mut(),
                        };
                        if opts.need_rest && m > min_len {
                            rests.push(elems_open(
                                &array,
                                taken,
                                m.min(from),
                                p,
                                s,
                                tuples.clone(),
                            ));
                        }
                        let overlap_start = m.max(min_len);
                        let overlap_end = new_min.min(from);
                        if overlap_end > overlap_start {
                            if overlap_end - overlap_start <= 32 {
                                for k in overlap_start..overlap_end {
                                    if k < 64 && taken >> k & 1 == 1 {
                                        continue;
                                    }
                                    let exact_k = extend(k - s, s);
                                    let mut ps_refs: SmallVec<[&Pat; 8]> =
                                        SmallVec::with_capacity(k);
                                    if pat_suffix {
                                        ps_refs.resize(k - m, &any_pat);
                                        ps_refs.extend(ps.iter());
                                    } else {
                                        ps_refs.extend(ps.iter());
                                        ps_refs.resize(k, &any_pat);
                                    }
                                    let r = route_tuples(
                                        &ps_refs,
                                        &exact_k,
                                        active.as_deref_mut(),
                                    )?;
                                    if !nothing(&r.part) {
                                        matched = true;
                                        binds.extend(r.binds);
                                    }
                                    if opts.need_rest {
                                        rests.push(elems(&array, k, r.rest));
                                    }
                                }
                            } else if opts.need_rest {
                                rests.push(elems_open(
                                    &array,
                                    taken,
                                    overlap_end,
                                    p,
                                    s,
                                    tuples.clone(),
                                ));
                            }
                        }
                        let disjoint_live = new_min < from
                            && !(from <= 64
                                && (new_min..from).all(|k| taken >> k & 1 == 1));
                        if disjoint_live {
                            let ext = extend(p_to, s_to);
                            let ps_refs = build_open_refs(p_to, s_to);
                            let r = route_tuples(&ps_refs, &ext, active.as_deref_mut())?;
                            if !nothing(&r.part) {
                                matched = true;
                                binds.extend(r.binds);
                            }
                            if opts.need_rest {
                                rests.push(elems_open(
                                    &array, taken, from, p_to, s_to, r.rest,
                                ));
                            }
                        }
                        if !matched {
                            return Ok(none());
                        }
                        let mut binds = merge_binds(binds);
                        if let Some(Some(v)) = run {
                            binds.push((v.clone(), array.clone()));
                        }
                        let rest = match opts.need_rest {
                            true => union_of(rests.drain(..)),
                            false => t.clone(),
                        };
                        Ok(Routed { binds: named(all, &array, binds), part: array, rest })
                    }
                }
            }
            (pat, _)
                if let Some((all, list, elems, run, suffix)) = pat.elems_parts()
                    && matches!(plain(t.clone()), Type::Array(_) | Type::List(_)) =>
            {
                // a pattern takes the arrays of its length, or of its
                // length and longer where it leaves a run open
                let (taken, from, array) =
                    lengths(&t).unwrap_or((0, usize::MAX, t.clone()));
                let e = match &array {
                    Type::Array(e) if !list => e.clone(),
                    Type::List(e) if list => e.clone(),
                    _ => return Ok(none()),
                };
                let n = elems.len();
                let gone = n >= from
                    || match run {
                        None => n < 64 && taken >> n & 1 == 1,
                        Some(_) => from <= 64 && (n..from).all(|k| taken >> k & 1 == 1),
                    };
                if gone {
                    return Ok(none());
                }
                let rs: SmallVec<[Result<Routed>; 4]> = elems
                    .iter()
                    .map(|p| self.route_memo(env, p, &e, opts, memo.as_deref_mut()))
                    .collect();
                if rs.iter().any(|r| matches!(r, Ok(r) if nothing(&r.part))) {
                    return Ok(none());
                }
                let rs: SmallVec<[Routed; 4]> = rs.into_iter().collect::<Result<_>>()?;
                let whole = rs.iter().all(|r| nothing(&r.rest));
                // an array of nothing is the empty array alone
                let empty_elem = nothing(&plain(Type::clone(&e)));
                let rest = match (whole, run) {
                    _ if empty_elem => Type::Bottom,
                    // the arrays of this length it does not take are
                    // kept as the tuples of their elements, for the arms
                    // after to take
                    (false, None) if n < 64 && opts.need_rest => {
                        let each: SmallVec<[Type; 4]> =
                            (0..n).map(|_| (*e).clone()).collect();
                        let rest = product_rests(&rs, &each, &|ts| {
                            Type::Tuple(GcSlice::from(ts))
                        });
                        union_of([
                            left(&array, taken | 1 << n, from),
                            self::elems(&array, n, rest),
                        ])
                    }
                    (false, Some(_)) if opts.need_rest => {
                        let each: SmallVec<[Type; 4]> =
                            (0..n).map(|_| (*e).clone()).collect();
                        let rest = product_rests(&rs, &each, &|ts| {
                            Type::Tuple(GcSlice::from(ts))
                        });
                        let (p, s) = if suffix { (0, n) } else { (n, 0) };
                        union_of([
                            left(&array, taken, n.min(from)),
                            self::elems_open(&array, taken, from, p, s, rest),
                        ])
                    }
                    (false, _) => t.clone(),
                    (true, Some(_)) => left(&array, taken, n.min(from)),
                    (true, None) if n < 64 => left(&array, taken | 1 << n, from),
                    (true, None) => t.clone(),
                };
                let mut binds: Vec<(TVar, Type)> =
                    rs.into_iter().flat_map(|r| r.binds).collect();
                if let Some(Some(v)) = run {
                    binds.push((v.clone(), array.clone()))
                }
                Ok(Routed { binds: named(all, &array, binds), part: array, rest })
            }
            (pat, Type::Primitive(p))
                if let Some((_, false, ..)) = pat.elems_parts()
                    && p.contains(Typ::Array) =>
            {
                let r = self.route_memo(
                    env,
                    pat,
                    &Type::Array(Gc::new(Type::Any)),
                    opts,
                    memo,
                )?;
                let other = *p & !Typ::Array;
                let rest = match other.is_empty() {
                    true => r.rest,
                    false => union_of([r.rest, Type::Primitive(other)]),
                };
                Ok(Routed { rest, ..r })
            }
            (
                Pat::Elems { list, .. }
                | Pat::ElemsPrefix { list, .. }
                | Pat::ElemsSuffix { list, .. },
                Type::Any,
            ) => {
                let e = Gc::new(Type::Any);
                let r = self.route_memo(
                    env,
                    pat,
                    &if *list { Type::List(e) } else { Type::Array(e) },
                    opts,
                    memo,
                )?;
                Ok(Routed { rest: Type::Any, ..r })
            }
            (Pat::Tuple(all, ps), Type::Tuple(xs)) if ps.len() == xs.len() => {
                product(all, &ps.iter().collect::<SmallVec<[_; 4]>>(), xs, memo, &|ts| {
                    Type::Tuple(GcSlice::from(ts))
                })
            }
            (Pat::Tuple(all, ps), Type::Any) => {
                let r = product(
                    all,
                    &ps.iter().collect::<SmallVec<[_; 4]>>(),
                    &any(ps.len()),
                    memo,
                    &|ts| Type::Tuple(GcSlice::from(ts)),
                )?;
                Ok(Routed { rest: Type::Any, ..r })
            }
            (Pat::Variant(all, name, ps), Type::Variant(have, xs, at))
                if name == have && ps.len() == xs.len() =>
            {
                product(all, &ps.iter().collect::<SmallVec<[_; 4]>>(), xs, memo, &|ts| {
                    Type::Variant(name.clone(), GcSlice::from(ts), *at)
                })
            }
            (Pat::Variant(all, name, ps), Type::Any) => {
                let r = product(
                    all,
                    &ps.iter().collect::<SmallVec<[_; 4]>>(),
                    &any(ps.len()),
                    memo,
                    &|ts| tag(name, ts),
                )?;
                Ok(Routed { rest: Type::Any, ..r })
            }
            (Pat::Struct(all, fs, exhaustive), Type::Struct(xs))
                if fs.iter().all(|(n, _)| xs.iter().any(|(m, ..)| m == n))
                    && (!exhaustive || fs.len() == xs.len()) =>
            {
                let ignore = Pat::Any(None);
                let ps: SmallVec<[&Pat; 4]> = xs
                    .iter()
                    .map(|(n, ..)| {
                        fs.iter().find(|(m, _)| m == n).map(|(_, p)| p).unwrap_or(&ignore)
                    })
                    .collect();
                let ts: SmallVec<[Type; 4]> =
                    xs.iter().map(|(_, t, _)| t.clone()).collect();
                product(all, &ps, &ts, memo, &|ts| {
                    let fields = xs.iter().zip(ts);
                    Type::Struct(GcSlice::from_iter(
                        fields.map(|(x, t)| (x.0.clone(), t, x.2)),
                    ))
                })
            }
            // a pattern naming every field takes the structs of those
            // fields, whatever their types
            (Pat::Struct(_, _, false), Type::Any) if !opts.under_open_cell => {
                bail!(
                    "a partial struct pattern (`..`) cannot match Any or an unbounded \
                     type variable: write a type test for the struct shape, or match \
                     every field"
                )
            }
            (Pat::Struct(all, fs, true), Type::Any) => {
                let ps: SmallVec<[&Pat; 4]> = fs.iter().map(|(_, p)| p).collect();
                let r = product(all, &ps, &any(fs.len()), memo, &|ts| {
                    Type::Struct(GcSlice::from_iter(
                        fs.iter()
                            .zip(ts)
                            .map(|((n, _), t)| (n.clone(), t, WrittenAt::default())),
                    ))
                })?;
                Ok(Routed { rest: Type::Any, ..r })
            }
            _ => Ok(none()),
        }
    }

    /// A pattern that leaves fields out reads the fields it names by one
    /// struct's layout: the struct members of what reaches the `i`th arm
    /// of select `id`, its `part`, all have the same fields.
    fn one_layout(&self, env: &Env, id: usize, i: usize, part: &Type) -> Result<()> {
        let part = self.expand(env, &unsplit(part));
        let Type::Set(ms) = &part else { return Ok(()) };
        let names = |m: &Type| match m {
            Type::Struct(fs) => {
                Some(fs.iter().map(|(n, ..)| n.clone()).collect::<Vec<_>>())
            }
            _ => None,
        };
        let mut members = ms.iter().filter_map(|m| names(m).map(|n| (m, n)));
        let Some((a, first)) = members.next() else { return Ok(()) };
        if let Some((b, _)) = members.find(|(_, n)| *n != first) {
            let s = &self.selects[id];
            let at = &s.template.at;
            match s.written.as_ref().and_then(|w| w.get(i)) {
                Some(arm) => bail!(
                    "the pattern {arm} leaves fields out, and {a} and {b} reach it, \
                     whose fields differ, so it has no one layout to read: take the \
                     member you mean, `T as {arm}` ({at})"
                ),
                None => bail!(
                    "this pattern leaves fields out, and {a} and {b} reach it, whose \
                     fields differ, so it has no one layout to read: bind the value \
                     whole and take it apart in a select ({at})"
                ),
            }
        }
        Ok(())
    }

    /// Pass one type that reaches a select's scrutinee down its arms.
    pub(in crate::typ::bounds) fn select_route(
        &mut self,
        env: &Env,
        id: usize,
        t: &Type,
    ) -> Result<()> {
        let mut arm = None;
        let r = self.select_route_at(env, id, t, &mut arm);
        r.map_err(|e| {
            let select = &self.selects[id];
            let e = select.at_arm(arm, e);
            // the check of the expression it was made at places what it
            // finds; a value that reaches the select later is refused
            // with no expression at hand
            match select.made == self.site() {
                true => e,
                false => select.placed(e),
            }
        })
    }

    /// A member of `whole` no value has (a product with a part nothing
    /// reaches) is routed down no arm, so what the arms' tests admit judges
    /// its shape, as the bound they put on a scrutinee nothing has decided
    /// does: the verdict is the same written in place or bound first.
    fn select_shape(&mut self, env: &Env, id: usize, whole: &Type) -> Result<()> {
        let members = match whole {
            Type::Set(ms) => &ms[..],
            t => std::slice::from_ref(t),
        };
        let mut most: Option<Option<Type>> = None;
        for m in members.iter().filter(|m| !nothing(m) && empty(env, m)) {
            let template = self.selects[id].template.clone();
            let Some(most) = most.get_or_insert_with(|| admitted(&template.arms)) else {
                return Ok(());
            };
            let most = most.clone();
            if !self.probe(env, m, &most) {
                return Err(template.missing_case(m));
            }
        }
        Ok(())
    }

    /// Whether routing `whole` through select `id` reaches an `ErrChain`
    /// whose payload is undecided (returns `Ok(true)` to wait) or ambiguous
    /// (returns `Err`). Checks both top-level `whole` (which `expand`
    /// unfolds unconditionally) and any nested `ErrChain` matched by a
    /// structural pattern.
    fn select_chain_waits(&self, env: &Env, id: usize, whole: &Type) -> Result<bool> {
        fn check_chain(env: &Env, p: &Type) -> Result<bool> {
            match chain_status(env, p)? {
                ChainStatus::AmbiguousVar(v) => Err(chain_var_ambiguous(&v)),
                ChainStatus::AmbiguousStruct => Err(chain_struct_ambiguous()),
                ChainStatus::Undecided => Ok(true),
                ChainStatus::Always
                | ChainStatus::NeverConcrete
                | ChainStatus::NeverVar(_) => Ok(false),
            }
        }

        struct SeenTypes {
            nodes: LPooled<AHashSet<usize>>,
            refs: LPooled<Vec<Type>>,
        }
        impl SeenTypes {
            fn new() -> Self {
                Self { nodes: LPooled::take(), refs: LPooled::take() }
            }
            fn clear(&mut self) {
                self.nodes.clear();
                self.refs.clear();
            }
            fn insert(&mut self, t: &Type) -> bool {
                if let Some(a) = node_addr(t)
                    && !self.nodes.insert(a)
                {
                    return false;
                }
                if self.refs.iter().any(|s| strictly_identical(s, t)) {
                    return false;
                }
                self.refs.push(t.clone());
                true
            }
        }
        struct SeenPairs {
            nodes: LPooled<AHashSet<(usize, usize)>>,
            refs: LPooled<Vec<(Type, Type)>>,
        }
        impl SeenPairs {
            fn new() -> Self {
                Self { nodes: LPooled::take(), refs: LPooled::take() }
            }
            fn insert(&mut self, a: &Type, b: &Type) -> bool {
                if let (Some(ka), Some(kb)) = (node_addr(a), node_addr(b))
                    && !self.nodes.insert((ka, kb))
                {
                    return false;
                }
                if self
                    .refs
                    .iter()
                    .any(|(x, y)| strictly_identical(x, a) && strictly_identical(y, b))
                {
                    return false;
                }
                self.refs.push((a.clone(), b.clone()));
                true
            }
        }

        fn check_top(env: &Env, t: &Type, seen: &mut SeenTypes) -> Result<bool> {
            ensure_sufficient(|| {
                let t = shallow(t);
                if let Some(p) = chain_payload(env, &t) {
                    return check_chain(env, &p);
                }
                match &t {
                    Type::App(c, x) => match Type::app_filled(c, x) {
                        Some(body) => check_top(env, &body, seen),
                        None => Ok(false),
                    },
                    Type::Set(ms) => {
                        for m in ms.iter() {
                            if check_top(env, m, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    Type::Ref(_) => {
                        if !seen.insert(&t) {
                            return Ok(false);
                        }
                        match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => check_top(env, &body, seen),
                            None => Ok(false),
                        }
                    }
                    _ => Ok(false),
                }
            })
        }

        fn check_test(
            env: &Env,
            ty: &Type,
            t: &Type,
            seen: &mut SeenPairs,
        ) -> Result<bool> {
            ensure_sufficient(|| {
                let (ty, t) = (shallow(ty), shallow(t));
                if matches!(ty, Type::Any) {
                    return Ok(false);
                }
                if let Type::App(c, x) = &ty {
                    return match Type::app_filled(c, x) {
                        Some(body) => check_test(env, &body, &t, seen),
                        None => Ok(false),
                    };
                }
                if let Type::App(c, x) = &t {
                    return match Type::app_filled(c, x) {
                        Some(body) => check_test(env, &ty, &body, seen),
                        None => Ok(false),
                    };
                }
                match (&ty, &t) {
                    (_, Type::Set(ms)) => {
                        for m in ms.iter() {
                            if check_test(env, &ty, m, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (Type::Set(ys), _) => {
                        for y in ys.iter() {
                            if check_test(env, y, &t, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (_, Type::Ref(_)) => {
                        if let Some(p) = chain_payload(env, &t)
                            && check_chain(env, &p)?
                        {
                            return Ok(true);
                        }
                        if !seen.insert(&ty, &t) {
                            return Ok(false);
                        }
                        match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => check_test(env, &ty, &body, seen),
                            None => Ok(false),
                        }
                    }
                    (Type::Ref(_), _) => {
                        if !seen.insert(&ty, &t) {
                            return Ok(false);
                        }
                        match ty.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => check_test(env, &body, &t, seen),
                            None => Ok(false),
                        }
                    }
                    (Type::Error(ey), Type::Error(et))
                    | (Type::Array(ey), Type::Array(et))
                    | (Type::List(ey), Type::List(et))
                    | (Type::ByRef(_, ey), Type::ByRef(_, et)) => {
                        check_test(env, ey, et, seen)
                    }
                    (Type::Map(ym), Type::Map(tm)) => {
                        Ok(check_test(env, &ym.key, &tm.key, seen)?
                            || check_test(env, &ym.value, &tm.value, seen)?)
                    }
                    (Type::Tuple(ys), Type::Tuple(ts)) if ys.len() == ts.len() => {
                        for (y, x) in ys.iter().zip(ts.iter()) {
                            if check_test(env, y, x, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (Type::Variant(ytag, ys, _), Type::Variant(ttag, ts, _))
                        if ytag == ttag && ys.len() == ts.len() =>
                    {
                        for (y, x) in ys.iter().zip(ts.iter()) {
                            if check_test(env, y, x, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (Type::Struct(ys), Type::Struct(ts)) => {
                        for (n, y, _) in ys.iter() {
                            if let Some((_, x, _)) = ts.iter().find(|(m, ..)| m == n)
                                && check_test(env, y, x, seen)?
                            {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (
                        Type::Abstract { id: yid, params: yparams },
                        Type::Abstract { id: tid, params: tparams },
                    ) if yid == tid => {
                        match (rep(env, yid, yparams), rep(env, tid, tparams)) {
                            (Some(ybody), Some(tbody)) => {
                                check_test(env, &ybody, &tbody, seen)
                            }
                            _ => Ok(false),
                        }
                    }
                    _ => Ok(false),
                }
            })
        }

        fn check_pat(
            env: &Env,
            pat: &Pat,
            t: &Type,
            seen: &mut SeenTypes,
        ) -> Result<bool> {
            ensure_sufficient(|| {
                let t = shallow(t);
                if let Type::App(c, x) = &t {
                    return match Type::app_filled(c, x) {
                        Some(body) => check_pat(env, pat, &body, seen),
                        None => Ok(false),
                    };
                }
                match (pat, &t) {
                    (Pat::Any(_), _) => Ok(false),
                    (Pat::Whole(_, p), _) => check_pat(env, p, &t, seen),
                    (Pat::Test(ty, p), _) => {
                        let mut test_seen = SeenPairs::new();
                        if check_test(env, ty, &t, &mut test_seen)? {
                            return Ok(true);
                        }
                        check_pat(env, p, &t, seen)
                    }
                    (Pat::Or(ps), _) => {
                        for p in ps.iter() {
                            if check_pat(env, p, &t, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (_, Type::Set(ms)) => {
                        for m in ms.iter() {
                            if check_pat(env, pat, m, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (_, Type::Ref(_)) => {
                        if let Some(p) = chain_payload(env, &t)
                            && check_chain(env, &p)?
                        {
                            return Ok(true);
                        }
                        if !seen.insert(&t) {
                            return Ok(false);
                        }
                        match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => check_pat(env, pat, &body, seen),
                            None => Ok(false),
                        }
                    }
                    (Pat::Abs(_, aid, p), Type::Abstract { id: have, params })
                        if aid == have =>
                    {
                        match rep(env, have, params) {
                            Some(body) => check_pat(env, p, &body, seen),
                            None => Ok(false),
                        }
                    }
                    (Pat::Tuple(_, ps), Type::Tuple(ts)) if ps.len() == ts.len() => {
                        for (p, ty) in ps.iter().zip(ts.iter()) {
                            if check_pat(env, p, ty, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (Pat::Variant(_, tag, ps), Type::Variant(u, ts, _))
                        if tag == u && ps.len() == ts.len() =>
                    {
                        for (p, ty) in ps.iter().zip(ts.iter()) {
                            if check_pat(env, p, ty, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (Pat::Struct(_, fs, _), Type::Struct(ts)) => {
                        for (n, p) in fs.iter() {
                            if let Some((_, ty, _)) = ts.iter().find(|(m, ..)| m == n)
                                && check_pat(env, p, ty, seen)?
                            {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    (
                        Pat::Elems { elems, .. }
                        | Pat::ElemsPrefix { elems, .. }
                        | Pat::ElemsSuffix { elems, .. },
                        Type::Array(e) | Type::List(e),
                    ) => {
                        for p in elems.iter() {
                            if check_pat(env, p, e, seen)? {
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    }
                    _ => Ok(false),
                }
            })
        }

        if !has_errchain(env, whole)? {
            return Ok(false);
        }
        let mut seen = SeenTypes::new();
        if check_top(env, whole, &mut seen)? {
            return Ok(true);
        }
        let template = self.selects[id].template.clone();
        for arm in template.arms.iter() {
            seen.clear();
            if check_pat(env, &arm.pat, whole, &mut seen)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Route one arm's pattern `pat` against the matching buckets of `reach`,
    /// returning the admitted part and bindings, and updating `reach` when
    /// `!guarded`.
    pub(super) fn route_reach(
        &self,
        env: &Env,
        pat: &Pat,
        guarded: bool,
        reach: &mut Reach,
    ) -> Result<(Type, Vec<(TVar, Type)>)> {
        if reach.is_empty() {
            return Ok((Type::Bottom, vec![]));
        }
        let initial_count = reach.count;
        let target = pat_target(pat);
        let mut touched: LPooled<Vec<Type>> = LPooled::take();
        if guarded {
            reach.peek_target(&target, &mut touched);
        } else {
            reach.take_target(&target, &mut touched);
        }
        if touched.is_empty() {
            return Ok((Type::Bottom, vec![]));
        }
        if matches!(target, PatTarget::Any) {
            let mut wholes: SmallVec<[TVar; 2]> = SmallVec::new();
            let mut inner = pat;
            while let Pat::Whole(v, p) = inner {
                wholes.push(v.clone());
                inner = p;
            }
            let Pat::Any(bound) = inner else { unreachable!() };
            let mut parts: LPooled<Vec<Type>> = LPooled::take();
            for m in touched.drain(..) {
                let m = match &m {
                    Type::Ref(_) | Type::TVar(_) => self.expand(env, &m),
                    _ => m,
                };
                if !nothing(&m) {
                    parts.push(m);
                }
            }
            let part = union_of(parts.drain(..));
            let mut binds = vec![];
            if !nothing(&part) {
                if let Some(v) = bound {
                    binds.push((v.clone(), part.clone()));
                }
                for v in wholes.into_iter().rev() {
                    binds.push((v, part.clone()));
                }
            }
            return Ok((part, binds));
        }
        let mut local = (touched.len() > 1).then(RouteMemo::new);
        let mut parts: LPooled<Vec<Type>> = LPooled::take();
        let mut binds = vec![];
        let total = touched.len();
        for (idx, m) in touched.drain(..).enumerate() {
            let remaining = total - idx;
            let opts = RouteOpts {
                need_rest: !guarded,
                coarsen_split: initial_count >= 64 || reach.count + remaining >= 64,
                under_open_cell: false,
            };
            let r = self.route_memo(env, pat, &m, opts, local.as_mut())?;
            if !nothing(&r.part) {
                parts.push(r.part);
            }
            if !guarded {
                reach.push(env, r.rest);
            }
            binds.extend(r.binds);
        }
        Ok((union_of(parts.drain(..)), merge_binds(binds)))
    }

    /// [`Self::select_route`], with `arm` the arm being routed when it
    /// refuses.
    fn select_route_at(
        &mut self,
        env: &Env,
        id: usize,
        t: &Type,
        arm_at: &mut Option<usize>,
    ) -> Result<()> {
        let whole = deep(t);
        if !self.looked(env, id, &whole).is_empty() {
            self.track_open_non_generic(t);
            self.selects[id].waiting.push(t.clone());
            if self.attempts > 0 {
                self.select_undo.push(SelectUndo::Waiting(id));
            }
            return Ok(());
        }
        if self.select_chain_waits(env, id, &whole)? {
            let made = self.site();
            self.push_chain(Chained::Read(Use::Select(id), t.clone()), made);
            return Ok(());
        }
        self.select_shape(env, id, &whole)?;
        let initial = self.expand(env, &split(&whole));
        if nothing(&initial) {
            return Ok(());
        }
        let reached = unsplit(&initial);
        let mut reach = Reach::from_type(env, initial);
        let mut binds: LPooled<Vec<(TVar, Type, usize)>> = LPooled::take();
        let mut hits: LPooled<Vec<usize>> = LPooled::take();
        let template = self.selects[id].template.clone();
        for (i, arm) in template.arms.iter().enumerate() {
            if reach.is_empty() {
                break;
            }
            *arm_at = Some(i);
            // a run-time test can't tell apart two types with one run-time
            // form: every reference has one
            if let Some(test) = arm.pat.written_test() {
                let mut touched: LPooled<Vec<Type>> = LPooled::take();
                reach.peek_target(&pat_target(&arm.pat), &mut touched);
                if !touched.is_empty() {
                    let reached = unsplit(&union_of(touched.drain(..)));
                    // a declared variable in a member the test does not hold whole
                    // may be another type of the test's form, which the test takes
                    // for its own unless it holds every type of that form; decided
                    // members of one form are each taken, and the bind holds them all
                    let members = match &reached {
                        Type::Set(ms) => ms.iter().cloned().collect(),
                        t => SmallVec::<[Type; 4]>::from_iter([t.clone()]),
                    };
                    let unknown =
                        |t: &Type| matches!(t, Type::TVar(v) if v.open_cell().is_some());
                    let holds_its_form = |t: &Type| {
                        let t = unsplit(&self.expand(env, t));
                        match &t {
                            Type::ByRef(Mutability::Mut, _) | Type::Fn(_) => false,
                            Type::ByRef(Mutability::Shared, inner) => {
                                inner.contains(env, &Type::Any).unwrap_or(false)
                            }
                            Type::Abstract { id, params }
                                if !params.is_empty()
                                    && !env.abstract_reps.contains_key(id) =>
                            {
                                false
                            }
                            _ => {
                                let widest = t.cow_children(&mut |_| Some(Type::Any));
                                widest
                                    .is_none_or(|w| t.contains(env, &w).unwrap_or(false))
                            }
                        }
                    };
                    for m in members.iter() {
                        if !test.contains(env, m).unwrap_or(false)
                            && let Some(c) = test.rep_collision_open_only(env, m)
                            && let Indiscernible::Pair(a, b) = &c
                            && let Some(told) = match (unknown(a), unknown(b)) {
                                (false, true) => Some(a),
                                (true, false) => Some(b),
                                _ => None,
                            }
                            && !holds_its_form(told)
                        {
                            let untold = c.untold("this pattern");
                            bail!("{untold} ({})", template.at)
                        }
                    }
                    if test.ref_over_any(env, &reached) {
                        if test.holds_ref(env) {
                            bail!(
                                "this pattern can't tell what the reference in {test} \
                                 refers to where the scrutinee may hold Any: every \
                                 reference has one runtime form ({})",
                                template.at
                            )
                        } else {
                            bail!(
                                "this pattern can't tell {test} apart from other values \
                                 with the same runtime form where the scrutinee may hold \
                                 Any ({})",
                                template.at
                            )
                        }
                    }
                }
            }
            let (part, arm_binds) =
                self.route_reach(env, &arm.pat, arm.guarded, &mut reach)?;
            if let Pat::Struct(_, _, false) = &arm.pat {
                self.one_layout(env, id, i, &part)?
            }
            if !nothing(&part) {
                hits.push(i);
                binds.extend(arm_binds.into_iter().map(|(v, t)| (v, t, i)))
            }
        }
        *arm_at = None;
        let rem = reach.into_type();
        if !nothing(&rem) {
            let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
            undecided(&rem, &mut open);
            if !open.is_empty() {
                let mut whole_open: SmallVec<[TVar; 4]> = SmallVec::new();
                undecided(&whole, &mut whole_open);
                open.retain(|v| whole_open.iter().any(|w| w.same_cell(v)));
            }
            if !open.is_empty() {
                let record = self.attempts > 0;
                let s = &mut self.selects[id];
                let mut added_residue = 0usize;
                for v in open {
                    if !s.residue_cells.iter().any(|r| r.same_cell(&v)) {
                        s.residue_cells.push(v);
                        added_residue += 1;
                    }
                }
                s.waiting.push(t.clone());
                if record {
                    for _ in 0..added_residue {
                        self.select_undo.push(SelectUndo::Residue(id));
                    }
                    self.select_undo.push(SelectUndo::Waiting(id));
                }
                return Ok(());
            }
            return Err(template.missing_case(&format_missing(env, &rem)));
        }
        let record = self.attempts > 0;
        let was_routed = std::mem::replace(&mut self.selects[id].routed, true);
        self.selects[id].seen.push(reached.clone());
        if record {
            if !was_routed {
                self.select_undo.push(SelectUndo::Routed(id));
            }
            self.select_undo.push(SelectUndo::Seen(id));
        }
        for i in hits.drain(..) {
            let was_hit = std::mem::replace(&mut self.selects[id].hit[i], true);
            if record && !was_hit {
                self.select_undo.push(SelectUndo::Hit(id, i));
            }
        }
        // a name takes every part routed to it, as one type; a refusal of it
        // is the first arm's that binds it
        let mut name_idx: LPooled<AHashMap<usize, usize>> = LPooled::take();
        let mut names: LPooled<Vec<(TVar, SmallVec<[Type; 2]>, usize)>> = LPooled::take();
        for (v, t, i) in binds.drain(..) {
            match name_idx.get(&v.cell_addr()).copied() {
                Some(idx) => names[idx].1.push(t),
                None => {
                    let idx = names.len();
                    name_idx.insert(v.cell_addr(), idx);
                    names.push((v, SmallVec::from_elem(t, 1), i));
                }
            }
        }
        // a written test takes every value of its runtime form, a member it
        // does not hold included, which its bind then cannot hold
        let by_form = |i: usize| {
            let test = template.arms[i].pat.written_test()?;
            let members = match &reached {
                Type::Set(ms) => &ms[..],
                t => std::slice::from_ref(t),
            };
            let taken = members.iter().find_map(|m| match test.contains(env, m) {
                Ok(false) => test.test_rep_collision(env, m),
                _ => None,
            })?;
            Some(anyhow!("{} ({})", taken.untold("this pattern"), template.at))
        };
        for (v, ts, i) in names.drain(..) {
            *arm_at = Some(i);
            let t = self.absorbed(env, &unsplit(&union_of(ts)));
            self.constrain(env, &t, &Type::TVar(v))
                .map_err(|e| by_form(i).unwrap_or(e))?
        }
        Ok(())
    }

    /// A decided union less each member another member holds: the part of
    /// `Array<string>` an `Array<i64>` test takes is the empty array, which
    /// `Array<i64>` holds.
    fn absorbed(&mut self, env: &Env, t: &Type) -> Type {
        let Type::Set(ms) = t else { return t.clone() };
        if t.has_free() {
            return t.clone();
        }
        let mut seen_addrs: LPooled<AHashSet<usize>> = LPooled::take();
        let mut deduped: LPooled<Vec<Type>> = LPooled::take();
        for m in ms.iter() {
            if let Some(a) = node_addr(m)
                && !seen_addrs.insert(a)
            {
                continue;
            }
            deduped.push(m.clone());
        }
        #[derive(PartialEq, Eq, Hash)]
        enum Head {
            Primitive,
            Array,
            List,
            Error,
            Map,
            Fn,
            ByRef,
            Tuple(usize),
            Variant(ArcStr, usize),
            Struct(usize),
            Abstract(AbstractId),
            Other,
        }
        let has_app = deduped.iter().any(|m| matches!(m, Type::App(..)));
        let type_head = |m: &Type| match m {
            Type::Primitive(_) => Head::Primitive,
            Type::Array(_) if !has_app => Head::Array,
            Type::List(_) if !has_app => Head::List,
            Type::Error(_) => Head::Error,
            Type::Map(_) if !has_app => Head::Map,
            Type::Fn(_) => Head::Fn,
            Type::ByRef(..) => Head::ByRef,
            Type::Tuple(xs) => Head::Tuple(xs.len()),
            Type::Variant(t, xs, _) => Head::Variant(t.clone(), xs.len()),
            Type::Struct(xs) => Head::Struct(xs.len()),
            Type::Abstract { id, .. } if !has_app => Head::Abstract(*id),
            _ => Head::Other,
        };
        let mut buckets: LPooled<AHashMap<Head, SmallVec<[Type; 4]>>> = LPooled::take();
        let mut order: LPooled<Vec<Head>> = LPooled::take();
        for m in deduped.drain(..) {
            let h = type_head(&m);
            match buckets.get_mut(&h) {
                Some(b) => b.push(m),
                None => {
                    let h2 = type_head(&m);
                    buckets.insert(h, SmallVec::from_elem(m, 1));
                    order.push(h2);
                }
            }
        }
        let mut kept: LPooled<Vec<Type>> = LPooled::take();
        let mut budget = 256usize;
        for h in order.drain(..) {
            let Some(bucket) = buckets.remove(&h) else { continue };
            if bucket.len() <= 1 || bucket.len() > 32 || budget == 0 {
                kept.extend(bucket);
                continue;
            }
            let mut bkept: SmallVec<[Type; 8]> = SmallVec::new();
            for m in bucket {
                if budget == 0 {
                    bkept.push(m);
                    continue;
                }
                let mut absorbed = false;
                for k in &bkept {
                    if alike(&m, k) && budget > 0 {
                        budget -= 1;
                        if self.attempt(env, &m, k) {
                            absorbed = true;
                            break;
                        }
                    }
                }
                if absorbed {
                    continue;
                }
                let mut j = 0;
                while j < bkept.len() {
                    if alike(&bkept[j], &m) && budget > 0 {
                        budget -= 1;
                        if self.attempt(env, &bkept[j], &m) {
                            bkept.remove(j);
                            continue;
                        }
                    }
                    j += 1;
                }
                bkept.push(m);
            }
            kept.extend(bkept);
        }
        union_of(kept.drain(..))
    }

    /// The undecided cells of `t` the arms of the select `id` look into, plus
    /// any open residue cells recorded for this select that appear in `t`.
    pub(in crate::typ::bounds) fn looked(
        &self,
        env: &Env,
        id: usize,
        t: &Type,
    ) -> SmallVec<[TVar; 4]> {
        let mut out = SmallVec::new();
        if !t.has_free_in_data() {
            return out;
        }
        let select = &self.selects[id];
        select.template.arms.iter().for_each(|a| looked(env, &a.pat, t, &mut out));
        if !select.residue_cells.is_empty() {
            let mut all = SmallVec::new();
            undecided(t, &mut all);
            for v in all {
                if select.residue_cells.iter().any(|r| r.same_cell(&v))
                    && !out.iter().any(|u| u.same_cell(&v))
                {
                    out.push(v);
                }
            }
        }
        out
    }

    /// Route what waited for a cell; true if anything was. A select waits
    /// while its scrutinee is not `ready`, or a cell an arm looks into is
    /// `awaited`: another pending use still gives it its type.
    pub(in crate::typ::bounds) fn select_waiting(
        &mut self,
        env: &Env,
        ready: &dyn Fn(&Self, usize, &Type) -> bool,
        awaited: &dyn Fn(usize, &TVar) -> bool,
    ) -> Result<bool> {
        let mut progress = false;
        for id in 0..self.selects.len() {
            for t in std::mem::take(&mut self.selects[id].waiting) {
                if !ready(self, id, &t) {
                    self.selects[id].waiting.push(t);
                    continue;
                }
                // what an arm looks into is fixed; what it only names stays
                // open for the name's uses to reach. Fixing may show a cell
                // nothing here fixes (a declared variable): it waits on
                let stuck = loop {
                    let cells = self.looked(env, id, &deep(&t));
                    if cells.is_empty() {
                        break false;
                    }
                    if cells.iter().any(|v| awaited(id, v)) {
                        break true;
                    }
                    cells.iter().try_for_each(|v| self.fix(env, v))?;
                    if !cells.iter().any(|v| v.is_bound()) {
                        break true;
                    }
                };
                match stuck {
                    true => self.selects[id].waiting.push(t),
                    false => {
                        let before_waiting = self.selects[id].waiting.len();
                        let before_residue = self.selects[id].residue_cells.len();
                        self.select_route(env, id, &t)?;
                        if self.selects[id].waiting.len() == before_waiting
                            || self.selects[id].residue_cells.len() > before_residue
                        {
                            progress = true
                        }
                    }
                }
            }
        }
        Ok(progress)
    }
}
