#[cfg(test)]
use super::{ANY_STEPS, NARROW_STEPS, SPLIT_STEPS};
use super::{
    CellFact, ShortName, TVar,
    task::{Fresh, StandingEnds},
};
use crate::{
    AddrSet,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        NodeKey, NodePairs, PinnedNodeMap, PinnedNodeSet, PinnedPairSet, RigidRef, Type,
        mismatch::{find_open_cell, rigid_admits},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{fmt, mem, ops::ControlFlow};

/// What [`Type::open_over_any`] has done: the node pairs it walked whole
/// since it last bound a cell, and the cells it bound. `inside`: every
/// cell open inside a part that is `Any` is bound too
/// ([`Type::close_over_any`]); with `abstracts`, only the parameters of
/// the abstract types there ([`Type::widen_abstracts_over_any`]); with
/// `fns`, a part holding a function type there is refused.
#[derive(Default)]
struct AnyWalk {
    walked: NodePairs,
    binds: usize,
    inside: bool,
    abstracts: bool,
    fns: bool,
}

/// A cell or rigid variable a select arm's test holds inside an `Any` part,
/// open once the arm is checked, that cannot be `Any` ([`Type::close_over_any`]).
#[derive(Debug)]
pub struct OpenOverAny(pub ArcStr);

impl fmt::Display for OpenOverAny {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match super::generated(&self.0) {
            true => "_1",
            false => &self.0,
        };
        write!(f, "the type '{} is not decided over Any", ShortName(name))
    }
}

impl std::error::Error for OpenOverAny {}

impl Type {
    /// `self ⊇ pred` for a pattern's predicate over what reaches it: over
    /// a union, by member ([`Self::narrow_per_member`]). Whether some
    /// member, or `self`, contains it.
    pub fn narrow_pattern(&self, env: &Env, pred: &Type) -> Result<bool> {
        self.narrow_pattern_in(env, pred, pred, &mut Narrowing::new())
    }

    fn narrow_pattern_in(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            if let Some(k) = walk.key(self, pred) {
                if walk.held.contains(k) {
                    return Ok(true);
                }
                if walk.failed.contains(k) {
                    return Ok(false);
                }
                let pair = walk.pair(env, self, pred);
                let depth = walk.open.len();
                if let Some(&at) = walk.open.get(&pair) {
                    walk.assumed = walk.assumed.min(at);
                    return Ok(true);
                }
                walk.open.insert(pair, depth);
                let outer = mem::replace(&mut walk.assumed, usize::MAX);
                let r = self.narrow_pattern_inner(env, pred, orig, walk);
                walk.open.remove(&pair);
                let assumed = mem::replace(&mut walk.assumed, outer);
                if assumed < depth {
                    walk.assumed = walk.assumed.min(assumed)
                }
                let r = r?;
                match r {
                    true if assumed < depth => (),
                    true => walk.held.insert(k, self, pred),
                    false => walk.failed.insert(k, self, pred),
                }
                return Ok(r);
            }
            let Some(ok) = orig.node_key().filter(|_| !walk.open(self)) else {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            };
            let scrut_id = walk.refs.param_id(self, env);
            let okey = (scrut_id, ok);
            if walk.outcomes_open.get().is_some_and(|s| s.contains(&okey)) {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            }
            let mut orig_cells: SmallVec<[usize; 4]> = SmallVec::new();
            let mut pred_cells: SmallVec<[TVar; 4]> = SmallVec::new();
            let fresh = fresh_image(orig, pred, walk, &mut orig_cells, &mut pred_cells);
            if fresh
                && let Some(hit) = walk.outcomes.get().and_then(|m| m.get(&okey))
                && hit.orig_cells == orig_cells
            {
                let held = hit.held;
                let bindings = hit.bindings.clone();
                for (cell, (bound, facts)) in pred_cells.iter().zip(bindings) {
                    if let Some(b) = bound {
                        cell.bind(b);
                    }
                    if !facts.is_empty() {
                        let _ = cell.try_decide_write(|| None, |c| c.facts |= facts);
                    }
                }
                return Ok(held);
            }
            if !fresh {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            }
            let pre: SmallVec<[(usize, BitFlags<CellFact>); 4]> = pred_cells
                .iter()
                .map(|c| c.peek(|r| (r.above.all().len(), r.facts)))
                .collect();
            walk.outcomes_open.get_mut().insert(okey);
            let r = self.narrow_pattern_inner(env, pred, orig, walk);
            walk.outcomes_open.get_mut().remove(&okey);
            let r = r?;
            let mut bindings: SmallVec<[(Option<Type>, BitFlags<CellFact>); 4]> =
                SmallVec::with_capacity(pred_cells.len());
            let mut cacheable = true;
            for (cell, &(above_len, pre_facts)) in pred_cells.iter().zip(pre.iter()) {
                let (binding, lower_empty, cur_above, cur_facts) = cell.peek(|r| {
                    (r.binding.clone(), r.lower.is_empty(), r.above.all().len(), r.facts)
                });
                match binding {
                    Some(b) if !walk.open(&b) => {
                        bindings.push((Some(b), cur_facts & !pre_facts))
                    }
                    None if lower_empty
                        && cur_above == above_len
                        && cur_facts == pre_facts =>
                    {
                        bindings.push((None, BitFlags::empty()))
                    }
                    _ => {
                        cacheable = false;
                        break;
                    }
                }
            }
            if cacheable {
                walk.outcomes.get_mut().insert(
                    okey,
                    NarrowOutcome { _pin: orig.clone(), held: r, orig_cells, bindings },
                );
            }
            Ok(r)
        })
    }

    fn narrow_pattern_inner(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        #[cfg(test)]
        NARROW_STEPS.with(|n| n.set(n.get() + 1));
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        self.union_members(env, &mut members)?;
        members.retain(|m| pred.could_match(env, m).unwrap_or(true));
        match members.len() {
            1 if members[0].needs_split(env, pred)? => {
                members[0].narrow_member(env, pred, orig, walk)
            }
            0 | 1 => self.narrow_member(env, pred, orig, walk),
            _ => pred.narrow_per_member_in(env, orig, &members, walk).map(|()| true),
        }
    }

    /// `self ⊇ pred` for one member of what reaches a pattern: by
    /// [`Self::narrow_parts`] where a union stands under a constructor
    /// `pred` has, else by containment; then a cell of `pred` left open
    /// over an `Any` part is `Any` ([`Self::open_over_any`]).
    fn narrow_member(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        let narrowed = if self.needs_split(env, pred)? {
            self.narrow_parts(env, pred, orig, walk)?
        } else {
            walk.contains(env, self, pred)?
        };
        if narrowed && pred.has_unbound() {
            self.open_over_any(env, pred)?
        }
        Ok(narrowed)
    }

    /// Bind each cell of `pred` still open where `self`'s part is `Any`,
    /// written or named, to `Any`: `Any ⊇ 'a` binds nothing, but a pattern
    /// bind receives the scrutinee's value, whatever the arm body does
    /// with it.
    fn open_over_any(&self, env: &Env, pred: &Type) -> Result<()> {
        self.open_over_any_int(env, pred, &mut AnyWalk::default())
    }

    /// The parameters of each abstract type `self` holds as a part a
    /// pattern takes, at the widest instance's.
    fn widest_abstracts(&self, env: &Env, walk: &mut AnyWalk) -> Result<()> {
        ensure_sufficient(|| match &self.deref_cloned() {
            Some(Type::Abstract { id, params }) => {
                let widest = env.abstract_reps.get(id).map(|r| r.widest(env));
                for (i, p) in params.iter().enumerate() {
                    match widest.as_ref().and_then(|w| w.get(i)) {
                        Some(w) if !matches!(w, Type::Any) => {
                            w.decided_holds(env, p)?;
                        }
                        _ => p.any_beneath(env, walk)?,
                    }
                }
                Ok(())
            }
            Some(
                t @ (Type::Tuple(_)
                | Type::Struct(_)
                | Type::Variant(..)
                | Type::Array(_)
                | Type::List(_)
                | Type::Set(_)),
            ) => {
                let mut r = Ok(());
                let _ =
                    t.try_for_each_child(&mut |c| match c.widest_abstracts(env, walk) {
                        Ok(()) => ControlFlow::Continue(()),
                        Err(e) => {
                            r = Err(e);
                            ControlFlow::Break(())
                        }
                    });
                r
            }
            Some(_) | None => Ok(()),
        })
    }

    /// Bind each free cell `self` holds as data to `Any`; a declared
    /// variable is only asked whether its bound admits `Any`. A cell
    /// another compile task owns is left to that task's refusal of the
    /// write.
    fn any_beneath(&self, env: &Env, walk: &mut AnyWalk) -> Result<()> {
        if walk.fns && self.holds_fn(env) {
            bail!(
                "can't match on a type holding a function: a test tells a function from a \
                 value, not one signature from another"
            )
        }
        let mut rigids: LPooled<Vec<RigidRef>> = LPooled::take();
        self.collect_rigids(&mut rigids);
        for r in rigids.iter() {
            if !rigid_admits(r, env, &Type::Any).unwrap_or(false) {
                bail!(OpenOverAny(r.name().clone()))
            }
        }
        let mut left: LPooled<AddrSet> = LPooled::take();
        loop {
            let mut unseen = |tv: &TVar| !left.contains(&tv.cell_addr());
            let Some(tv) = find_open_cell(self, false, &mut unseen) else { break };
            let any = Type::TVar(tv.clone()).decided_holds(env, &Type::Any);
            if !any.unwrap_or(false) {
                bail!(OpenOverAny(tv.name.clone()))
            }
            match tv.is_bound() {
                true => {
                    walk.binds += 1;
                    walk.walked.clear()
                }
                false => {
                    left.insert(tv.cell_addr());
                }
            }
        }
        Ok(())
    }

    /// [`Self::open_over_any`], each pair of shared nodes walked once
    /// while no cell is bound: a pair walked whole under the cells as they
    /// stand binds nothing when met again. A bound cell is the node it
    /// holds, so parts shared through cells are walked once too.
    fn open_over_any_int(
        &self,
        env: &Env,
        pred: &Type,
        walk: &mut AnyWalk,
    ) -> Result<()> {
        ensure_sufficient(|| {
            // CR claude for claude: [dead/low] This branch cannot run. `AnyWalk` is
            // private and only `open_over_any` builds one, by `AnyWalk::default()`, and
            // nothing sets `inside`, `abstracts` or `fns`: the entries that did,
            // `close_over_any` and `widen_abstracts_over_any`, are gone. With it
            // `widest_abstracts`, `any_beneath` and the public error `OpenOverAny` are
            // unreachable; the only other user of that error is a unit test of its
            // text. Delete the three fields, the branch, both functions, `OpenOverAny`
            // with its re-export and its assertion in tvar/test.rs, and `rigid_admits`
            // in mismatch.rs, whose one caller is `any_beneath`. Found by reading; not
            // run. (t-tvar-b-03)
            if walk.inside && matches!(self.head(env)?, Some(Type::Any)) {
                return match walk.abstracts {
                    true => pred.widest_abstracts(env, walk),
                    false => pred.any_beneath(env, walk),
                };
            }
            let Some(p) = pred.deref_cloned() else {
                if matches!(self.head(env)?, Some(Type::Any)) {
                    pred.decided_holds(env, &Type::Any)?;
                    walk.binds += 1;
                    walk.walked.clear()
                }
                return Ok(());
            };
            let Some(t) = self.deref_cloned() else { return Ok(()) };
            let key = walk.walked.key(&t, &p);
            if key.is_some_and(|k| walk.walked.contains(k)) {
                return Ok(());
            }
            let binds = walk.binds;
            t.open_over_any_inner(env, &p, walk)?;
            if let Some(k) = key.filter(|_| walk.binds == binds) {
                walk.walked.insert(k, &t, &p)
            }
            Ok(())
        })
    }

    fn open_over_any_inner(&self, env: &Env, p: &Type, walk: &mut AnyWalk) -> Result<()> {
        #[cfg(test)]
        ANY_STEPS.with(|n| n.set(n.get() + 1));
        if let Type::Set(qs) = p {
            return qs.iter().try_for_each(|q| self.open_over_any_int(env, q, walk));
        }
        let Some(shape) = self.shape_under(env, p)? else { return Ok(()) };
        match shape {
            Shape::Union(t) => {
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                t.union_members(env, &mut members)?;
                for m in members.iter() {
                    if p.could_match(env, m)? {
                        m.open_over_any_int(env, p, walk)?
                    }
                }
                Ok(())
            }
            Shape::Parts(parts) => {
                for (t, p) in parts {
                    t.open_over_any_int(env, p, walk)?
                }
                Ok(())
            }
            Shape::Elem(e, pe) => e.open_over_any_int(env, pe, walk),
        }
    }

    /// Whether a union of `self` stands where `pred` has a constructor
    /// (a tuple position, a struct field, a variant payload, an array or
    /// list element), which containment would commit to its first member
    /// that holds the constructor, or at a part of a tuple, struct or
    /// variant where `pred` has an open cell that is one of the union's
    /// cells ([`Self::binds_beside`]), which containment would leave apart
    /// from the others.
    pub(super) fn needs_split(&self, env: &Env, pred: &Type) -> Result<bool> {
        self.needs_split_int(env, pred, &mut NodePairs::default())
    }

    /// [`Self::needs_split`], each pair of shared nodes that needs none
    /// (`apart`) walked once, a bound cell as the node it holds. Exact:
    /// the walk assumes no pair in progress, so a pair's false holds
    /// wherever it is met, and a true ends it.
    fn needs_split_int(
        &self,
        env: &Env,
        pred: &Type,
        apart: &mut NodePairs,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            let (Some(t), Some(p)) = (self.deref_cloned(), pred.deref_cloned()) else {
                return Ok(false);
            };
            let key = apart.key(&t, &p);
            if key.is_some_and(|k| apart.contains(k)) {
                return Ok(false);
            }
            let split = t.needs_split_inner(env, &p, apart)?;
            if let Some(k) = key.filter(|_| !split) {
                apart.insert(k, &t, &p)
            }
            Ok(split)
        })
    }

    fn needs_split_inner(
        &self,
        env: &Env,
        p: &Type,
        apart: &mut NodePairs,
    ) -> Result<bool> {
        #[cfg(test)]
        SPLIT_STEPS.with(|n| n.set(n.get() + 1));
        if let Type::Set(qs) = p {
            for q in qs.iter() {
                if self.needs_split_int(env, q, apart)? {
                    return Ok(true);
                }
            }
            return Ok(false);
        }
        let Some(shape) = self.shape_under(env, p)? else { return Ok(false) };
        match shape {
            Shape::Union(_) => Ok(true),
            Shape::Parts(parts) => {
                for (t, p) in parts {
                    if t.binds_beside(p).is_some() || t.needs_split_int(env, p, apart)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            // each of a slice's elements stands over the whole of a union
            // element type, where containment would pair it with a member
            Shape::Elem(e, pe) => {
                let union = matches!(e.head(env)?, Some(Type::Set(_)));
                match pe.deref_cloned() {
                    Some(Type::Set(_)) if union => Ok(true),
                    _ => e.needs_split_int(env, pe, apart),
                }
            }
        }
    }

    /// The members of the union `self` stands for, where the open cell
    /// `pred` is one of them and not the only member: an open cell as it
    /// stands, a bound one as what it holds. The arms' predicates joined
    /// into that union typed the scrutinee, so each cell there is one
    /// arm's bind of this part, and receives what the others do; a member
    /// that is no cell is another arm's test, whose values reach `pred`'s
    /// arm unless an earlier arm takes them, which the select leaves out
    /// of what reaches it.
    fn binds_beside(&self, pred: &Type) -> Option<SmallVec<[Type; 8]>> {
        fn cells(
            t: &Type,
            c: &TVar,
            seen: &mut AddrSet,
            own: &mut bool,
            out: &mut SmallVec<[Type; 8]>,
        ) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.open_cell() {
                    Some(o) => {
                        if seen.insert(o.cell_addr()) {
                            *own |= o.same_cell(c);
                            out.push(Type::TVar(o))
                        }
                    }
                    None => {
                        if seen.insert(tv.cell_addr()) {
                            out.push(t.clone())
                        }
                    }
                },
                Type::Set(ms) => ms.iter().for_each(|m| cells(m, c, seen, own, out)),
                t => {
                    if !out.contains(t) {
                        out.push(t.clone())
                    }
                }
            })
        }
        let Type::TVar(c) = pred else { return None };
        let c = c.open_cell()?;
        let t @ Type::Set(_) = self.deref_cloned()? else { return None };
        let mut own = false;
        let mut out: SmallVec<[Type; 8]> = SmallVec::new();
        cells(&t, &c, &mut LPooled::take(), &mut own, &mut out);
        (own && out.len() > 1).then_some(out)
    }

    /// `self` looked through its bindings and typedef names to what they
    /// stand for; `None` for an open cell. A chain of names ends: a
    /// typedef naming itself through names alone is refused.
    fn head(&self, env: &Env) -> Result<Option<Type>> {
        let mut t = self.deref_cloned();
        while let Some(named @ Type::Ref(_)) = &t {
            t = named.lookup_ref(env)?.deref_cloned()
        }
        Ok(t)
    }

    /// `self` looked through ([`Self::head`]) paired with `p` where both are
    /// the same constructor with the same parts (arity, tag, field names), or
    /// the union as it stands where `p` is a constructor; `None` anywhere else.
    fn shape_under<'a>(&self, env: &Env, p: &'a Type) -> Result<Option<Shape<'a>>> {
        let Some(t) = self.head(env)? else { return Ok(None) };
        Ok(match (&t, p) {
            (Type::Set(_), p)
                if matches!(
                    p,
                    Type::Tuple(_)
                        | Type::Struct(_)
                        | Type::Variant(..)
                        | Type::Array(_)
                        | Type::List(_)
                ) =>
            {
                Some(Shape::Union(t))
            }
            (Type::Tuple(ts), Type::Tuple(ps)) if ts.len() == ps.len() => {
                Some(Shape::Parts(ts.iter().cloned().zip(ps.iter()).collect()))
            }
            (Type::Variant(tag, ts, _), Type::Variant(ptag, ps, _))
                if tag == ptag && ts.len() == ps.len() =>
            {
                Some(Shape::Parts(ts.iter().cloned().zip(ps.iter()).collect()))
            }
            (Type::Struct(fs), Type::Struct(pfs))
                if fs.len() == pfs.len()
                    && fs.iter().zip(pfs.iter()).all(|((n, ..), (pn, ..))| n == pn) =>
            {
                Some(Shape::Parts(
                    fs.iter()
                        .zip(pfs.iter())
                        .map(|((_, t, _), (_, p, _))| (t.clone(), p))
                        .collect(),
                ))
            }
            (Type::Array(e), Type::Array(pe)) | (Type::List(e), Type::List(pe)) => {
                Some(Shape::Elem((**e).clone(), pe))
            }
            _ => None,
        })
    }

    /// `self ⊇ pred` part by part, where [`Self::needs_split`] holds: each
    /// part of `pred` narrows against its part of `self` as a pattern does
    /// against what reaches it ([`Self::narrow_pattern`]), so a union under
    /// a constructor gives a bind the union of its parts over every member
    /// its pattern can match. An open cell of `pred` that is one of the
    /// cells of the union at its part of a tuple, struct or variant
    /// narrows over that union's members ([`Self::binds_beside`],
    /// [`Self::narrow_per_member`]): the open ones are one cell, which
    /// takes what the others hold. An element's set (a slice's
    /// elements and rest) narrows member by member, as containment of a
    /// set does.
    fn narrow_parts(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            let Some(p) = pred.deref_cloned() else {
                return walk.contains(env, self, pred);
            };
            let Some(shape) = self.shape_under(env, &p)? else {
                return walk.contains(env, self, pred);
            };
            let o = orig.deref_cloned();
            match shape {
                Shape::Parts(parts) => {
                    for (i, (t, pp)) in parts.into_iter().enumerate() {
                        let op = match (&o, &p) {
                            (Some(Type::Tuple(os)), Type::Tuple(ps))
                            | (Some(Type::Variant(_, os, _)), Type::Variant(_, ps, _))
                                if os.len() == ps.len() =>
                            {
                                &os[i]
                            }
                            (Some(Type::Struct(ofs)), Type::Struct(pfs))
                                if ofs.len() == pfs.len() =>
                            {
                                &ofs[i].1
                            }
                            _ => pp,
                        };
                        let held = match t.binds_beside(pp) {
                            Some(cells) => {
                                pp.narrow_per_member_in(env, op, &cells, walk)?;
                                t.decided_holds(env, pp)?
                            }
                            None => t.narrow_pattern_in(env, pp, op, walk)?,
                        };
                        if !held {
                            return Ok(false);
                        }
                    }
                    Ok(true)
                }
                Shape::Elem(e, pe) => {
                    let oe = match (&o, &p) {
                        (Some(Type::Array(oe)), Type::Array(_))
                        | (Some(Type::List(oe)), Type::List(_)) => &**oe,
                        _ => pe,
                    };
                    match pe.deref_cloned() {
                        Some(Type::Set(ref qs)) => {
                            let oqs = match &oe.deref_cloned() {
                                Some(Type::Set(oqs)) if oqs.len() == qs.len() => {
                                    Some(oqs.clone())
                                }
                                _ => None,
                            };
                            for (i, q) in qs.iter().enumerate() {
                                let oq = oqs.as_ref().map_or(q, |oqs| &oqs[i]);
                                if !e.narrow_pattern_in(env, q, oq, walk)? {
                                    return Ok(false);
                                }
                            }
                            Ok(true)
                        }
                        _ => e.narrow_pattern_in(env, pe, oe, walk),
                    }
                }
                Shape::Union(_) => walk.contains(env, self, pred),
            }
        })
    }

    fn narrow_per_member_in(
        &self,
        env: &Env,
        orig: &Type,
        members: &[Type],
        walk: &mut Narrowing,
    ) -> Result<()> {
        fn open(t: &Type, seen: &mut PinnedNodeSet, out: &mut SmallVec<[TVar; 8]>) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if seen.insert_id(tv.cell_addr()) {
                        match tv.binding() {
                            Some(b) => open(&b, seen, out),
                            None => out.push(tv.clone()),
                        }
                    }
                }
                t if !seen.visit_part(t) => (),
                t => t.for_each_child(&mut |c| open(c, seen, out)),
            })
        }
        // the members of the union `t`, through its bindings and nested
        // unions, less the open cell `c`, the open cells among them apart:
        // whether `c` stood among them
        fn members_beside(
            c: &TVar,
            t: &Type,
            seen: &mut AddrSet,
            (open, rest): (&mut SmallVec<[TVar; 4]>, &mut SmallVec<[Type; 4]>),
        ) -> bool {
            ensure_sufficient(|| {
                if let Type::TVar(tv) = t {
                    if let Some(o) = tv.open_cell() {
                        let own = o.same_cell(c);
                        if !own && seen.insert(o.cell_addr()) {
                            open.push(o)
                        }
                        return own;
                    }
                    if !seen.insert(tv.cell_addr()) {
                        return false;
                    }
                }
                match &t.deref_cloned() {
                    Some(Type::Set(ms)) => ms.iter().fold(false, |own, m| {
                        members_beside(c, m, seen, (&mut *open, &mut *rest)) | own
                    }),
                    _ => {
                        rest.push(t.clone());
                        false
                    }
                }
            })
        }
        // whether `t` is one open cell and nothing else, `of`: that cell, or
        // a union of it alone, through its bindings and nested unions
        fn one_cell(t: &Type, seen: &mut AddrSet, of: &mut Option<TVar>) -> bool {
            ensure_sufficient(|| {
                if let Type::TVar(tv) = t {
                    if let Some(o) = tv.open_cell() {
                        return of.get_or_insert_with(|| o.clone()).same_cell(&o);
                    }
                    if !seen.insert(tv.cell_addr()) {
                        return true;
                    }
                }
                match &t.deref_cloned() {
                    Some(Type::Set(ms)) => ms.iter().all(|m| one_cell(m, seen, of)),
                    _ => false,
                }
            })
        }
        // maps to itself each open cell of `alt` that `m` holds at the same
        // part, alone there: it is its own part of `m`, where a copy would
        // merge back into it and leave it its lower bounds twice. A slice's
        // elements and rest that are one cell are that cell alone.
        fn own_parts(
            env: &Env,
            m: &Type,
            alt: &Type,
            seen: &mut PinnedNodeSet,
            known: &mut AHashMap<usize, TVar>,
        ) -> Result<()> {
            ensure_sufficient(|| {
                let mut a = None;
                if one_cell(alt, &mut LPooled::take(), &mut a)
                    && let Some(a) = a
                {
                    let mut held = None;
                    if one_cell(m, &mut LPooled::take(), &mut held)
                        && held.is_some_and(|h| h.same_cell(&a))
                    {
                        known.insert(a.cell_addr(), a);
                    }
                    return Ok(());
                }
                let Some(p) = alt.deref_cloned() else { return Ok(()) };
                if !seen.visit_part(&p) {
                    return Ok(());
                }
                let Some(shape) = m.shape_under(env, &p)? else { return Ok(()) };
                match shape {
                    Shape::Parts(parts) => {
                        for (t, p) in parts {
                            own_parts(env, &t, p, seen, known)?
                        }
                        Ok(())
                    }
                    Shape::Elem(e, pe) => own_parts(env, &e, pe, seen, known),
                    Shape::Union(_) => Ok(()),
                }
            })
        }
        let mut cells: SmallVec<[TVar; 8]> = SmallVec::new();
        open(self, &mut PinnedNodeSet::new(), &mut cells);
        let mut parts: SmallVec<[Option<SmallVec<[(usize, Type); 4]>>; 8]> =
            cells.iter().map(|_| Some(SmallVec::new())).collect();
        let mut ends: SmallVec<[TVar; 8]> = SmallVec::new();
        let mut alts: SmallVec<[Type; 8]> = SmallVec::new();
        self.union_members(env, &mut alts)?;
        if alts.is_empty() {
            alts.push(self.clone())
        }
        let mut orig_alts: SmallVec<[Type; 8]> = SmallVec::new();
        if orig.node_key() != self.node_key() {
            orig.union_members(env, &mut orig_alts)?;
            if orig_alts.is_empty() {
                orig_alts.push(orig.clone())
            }
        }
        // a member walked as one before it gives no part that one did not
        let mut walked: SmallVec<[Type; 8]> = SmallVec::new();
        let mut chain_ends = StandingEnds::default();
        for m in members {
            if m.walks_as_one_of(&walked, &mut chain_ends) {
                continue;
            }
            let mut met = false;
            for (alt_at, alt) in alts.iter().enumerate() {
                if !alt.could_match(env, m)? {
                    continue;
                }
                met = true;
                let orig_alt =
                    if orig_alts.len() == alts.len() { &orig_alts[alt_at] } else { alt };
                let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                own_parts(env, m, alt, &mut PinnedNodeSet::new(), &mut known)?;
                // an open cell is copied before the vars that forward to it,
                // which then name its copy: no chain of links is copied
                open(alt, &mut PinnedNodeSet::new(), &mut ends);
                for e in ends.drain(..) {
                    let _ = Type::TVar(e).reset_tvars_int(&mut known, Fresh::Copy);
                }
                let copy = alt
                    .reset_tvars_int(&mut known, Fresh::Copy)
                    .unwrap_or_else(|| alt.clone());
                // read before the narrowing, which may move a cell of self the
                // member holds into its copy's; a cell of self an earlier
                // member's copy took forwards to that copy's, and its copy to
                // the copy of that
                let copies: SmallVec<[Option<TVar>; 8]> = cells
                    .iter()
                    .map(|c| match known.get(&c.cell_addr()) {
                        Some(f) => Some(f.clone()),
                        None => {
                            let end = c.open_cell()?;
                            let f = known.get(&end.cell_addr())?;
                            (!f.same_cell(&end)).then(|| {
                                let link = c.fresh_copy();
                                link.bind(Type::TVar(f.clone()));
                                link
                            })
                        }
                    })
                    .collect();
                if !m.narrow_member(env, &copy, orig_alt, walk)? {
                    continue;
                }
                // a copy left open took an open cell of the member's part,
                // whose values reach the arm as the member's others do
                let mut taken: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                crate::typ::settle::position_cells(m, &mut taken);
                for (f, p) in copies.iter().zip(parts.iter_mut()) {
                    let Some(f) = f else { continue };
                    match (f.binding(), p.as_mut()) {
                        (Some(t), Some(p)) => p.push((alt_at, t)),
                        (None, Some(p)) if taken.contains_key(&f.cell_addr()) => {
                            p.push((alt_at, Type::TVar(f.clone())))
                        }
                        (None, _) => *p = None,
                        (Some(_), None) => (),
                    }
                }
            }
            if met {
                walked.push(m.clone())
            }
        }
        for (c, p) in cells.iter().zip(parts.iter()) {
            if let Some(p) = p
                && !p.is_empty()
            {
                let cell = Type::TVar(c.clone());
                // a part that is the cell itself is a member's own part, which
                // holds the others as the arm's bind does: the open cells among
                // them are the cell, and what is left binds it
                let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
                let mut rest: SmallVec<[Type; 4]> = SmallVec::new();
                let mut rest_alts: SmallVec<[usize; 4]> = SmallVec::new();
                let own = c.open_cell().is_some_and(|c| {
                    let mut seen: LPooled<AddrSet> = LPooled::take();
                    p.iter().fold(false, |own, (alt_at, t)| {
                        let own =
                            members_beside(&c, t, &mut seen, (&mut open, &mut rest))
                                | own;
                        rest_alts.resize(rest.len(), *alt_at);
                        own
                    })
                });
                let held: SmallVec<[(usize, &Type); 4]> = match own {
                    true => {
                        for o in open.drain(..) {
                            cell.decided_holds(env, &Type::TVar(o))?;
                        }
                        rest_alts.iter().copied().zip(rest.iter()).collect()
                    }
                    false => p.iter().map(|(a, t)| (*a, t)).collect(),
                };
                if held.is_empty() {
                    continue;
                }
                let tags: SmallVec<[u32; 4]> =
                    held.iter().map(|(a, _)| *a as u32).collect();
                let p: SmallVec<[&Type; 4]> = held.iter().map(|(_, t)| *t).collect();
                let joined = Type::union_exact_of_parts(env, &p, &tags)?;
                if joined.decided_holds(env, &cell)? && c.binding().is_none() {
                    joined.open_over_any(env, &cell)?
                }
            }
        }
        Ok(())
    }
}

/// What [`Type::shape_under`] pairs a type with against a pattern `p`.
enum Shape<'a> {
    /// A union looked through against a constructor pattern.
    Union(Type),
    /// Paired parts of a matching tuple, variant or struct constructor.
    Parts(SmallVec<[(Type, &'a Type); 4]>),
    /// The element pair of a matching array or list constructor.
    Elem(Type, &'a Type),
}

/// The cached outcome of narrowing a closed scrutinee against a fresh copy
/// of an original predicate node: whether it held, the original open cells
/// in pre-order, and the ground binding and added facts each took.
struct NarrowOutcome {
    _pin: Type,
    held: bool,
    orig_cells: SmallVec<[usize; 4]>,
    bindings: SmallVec<[(Option<Type>, BitFlags<CellFact>); 4]>,
}

/// Verify that `pred` is a fresh structural image of `orig` (preserving
/// open-cell alias topology, with every open cell of both sides unbound,
/// non-rigid, without lower bounds, and with identical ground upper
/// bounds), collecting `(orig_cell_addr, pred_cell)` in pre-order.
pub(super) fn fresh_image(
    orig: &Type,
    pred: &Type,
    walk: &mut Narrowing,
    orig_cells: &mut SmallVec<[usize; 4]>,
    pred_cells: &mut SmallVec<[TVar; 4]>,
) -> bool {
    struct Match<'a> {
        walk: &'a mut Narrowing,
        cell_map: LPooled<AHashMap<usize, usize>>,
        pred_seen: LPooled<AddrSet>,
        visited: PinnedPairSet,
        orig_cells: &'a mut SmallVec<[usize; 4]>,
        pred_cells: &'a mut SmallVec<[TVar; 4]>,
    }
    fn go(o: &Type, p: &Type, m: &mut Match<'_>) -> bool {
        ensure_sufficient(|| {
            if let (Some(ok), Some(pk)) = (o.node_key(), p.node_key()) {
                if ok == pk && !m.walk.open(o) {
                    return true;
                }
                if !m.visited.visit_nodes(o, p) {
                    return true;
                }
            }
            match (o, p) {
                (Type::TVar(ov), Type::TVar(pv)) => {
                    match (ov.open_cell(), pv.open_cell()) {
                        (Some(oo), Some(po)) => {
                            let (oa, pa) = (oo.cell_addr(), po.cell_addr());
                            if let Some(&mapped) = m.cell_map.get(&oa) {
                                return mapped == pa;
                            }
                            if !m.pred_seen.insert(pa)
                                || !oo.is_owned()
                                || !po.is_owned()
                                || !oo.cell_lower().is_empty()
                                || !po.cell_lower().is_empty()
                            {
                                return false;
                            }
                            let (o_above, p_above) = (oo.cell_above(), po.cell_above());
                            if o_above.len() != p_above.len()
                                || !o_above.iter().zip(p_above.iter()).all(|(a, b)| {
                                    !m.walk.open(a)
                                        && !m.walk.open(b)
                                        && crate::typ::strictly_identical(a, b)
                                })
                            {
                                return false;
                            }
                            m.cell_map.insert(oa, pa);
                            m.orig_cells.push(oa);
                            m.pred_cells.push(po);
                            true
                        }
                        (None, None) => {
                            let (Some(ob), Some(pb)) = (ov.binding(), pv.binding())
                            else {
                                return false;
                            };
                            go(&ob, &pb, m)
                        }
                        _ => false,
                    }
                }
                (Type::Tuple(a), Type::Tuple(b)) | (Type::Set(a), Type::Set(b)) => {
                    a.len() == b.len() && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Variant(ta, a, _), Type::Variant(tb, b, _)) => {
                    ta == tb
                        && a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Struct(a), Type::Struct(b)) => {
                    a.len() == b.len()
                        && a.iter()
                            .zip(b.iter())
                            .all(|((na, a, _), (nb, b, _))| na == nb && go(a, b, m))
                }
                (Type::Array(a), Type::Array(b))
                | (Type::List(a), Type::List(b))
                | (Type::Error(a), Type::Error(b)) => go(a, b, m),
                (Type::ByRef(ma, a), Type::ByRef(mb, b)) => ma == mb && go(a, b, m),
                (Type::Map(a), Type::Map(b)) => {
                    go(&a.key, &b.key, m) && go(&a.value, &b.value, m)
                }
                (Type::App(ca, aa), Type::App(cb, ab)) => go(ca, cb, m) && go(aa, ab, m),
                (
                    Type::Abstract { id: ia, params: a },
                    Type::Abstract { id: ib, params: b },
                ) => {
                    ia == ib
                        && a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Ref(a), Type::Ref(b)) => {
                    a.name == b.name
                        && a.same_filled_definition(b)
                        && a.params.len() == b.params.len()
                        && a.params.iter().zip(b.params.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Primitive(a), Type::Primitive(b)) => a == b,
                (Type::Bound(a), Type::Bound(b)) => a == b,
                (Type::Bottom, Type::Bottom)
                | (Type::Any, Type::Any)
                | (Type::Hole, Type::Hole) => true,
                _ => false,
            }
        })
    }
    let mut m = Match {
        walk,
        cell_map: LPooled::take(),
        pred_seen: LPooled::take(),
        visited: PinnedPairSet::new(),
        orig_cells,
        pred_cells,
    };
    go(orig, pred, &mut m)
}

/// A narrowing's walk: the verdicts of the pairs of shared nodes it
/// narrowed where neither side reaches an open cell, and the outcomes of
/// closed scrutinees narrowed against copies of an original predicate
/// node.
pub(super) struct Narrowing {
    /// The names the narrowing met ([`Self::pair`]).
    refs: crate::typ::RefHist<AHashMap<crate::typ::RefPair, usize>>,
    /// Whether each shared node reaches an open cell ([`Self::open`]), the
    /// node held so its address is not recycled under its key.
    open_nodes: PinnedNodeMap<bool>,
    held: NodePairs,
    failed: NodePairs,
    /// Outcomes of closed scrutinees narrowed against copies of an original
    /// predicate node, keyed by `(param_id(scrutinee), orig.node_key())`.
    outcomes: crate::typ::Lazy<AHashMap<(usize, NodeKey), NarrowOutcome>>,
    outcomes_open: crate::typ::Lazy<AHashSet<(usize, NodeKey)>>,
    /// The pairs of shared nodes being narrowed ([`Self::pair`]), each
    /// with how many were open when it was: one met again inside itself
    /// holds, as a containment's does, so a narrowing over two recursive
    /// types ends.
    open: LPooled<AHashMap<(usize, usize), usize>>,
    /// The outermost open pair the narrowing at hand took to hold: a
    /// pair held on the word of one still open is not remembered.
    assumed: usize,
}

impl Narrowing {
    pub(super) fn new() -> Self {
        Narrowing {
            refs: crate::typ::RefHist::new(),
            open_nodes: PinnedNodeMap::new(),
            held: NodePairs::default(),
            failed: NodePairs::default(),
            outcomes: crate::typ::Lazy::new(),
            outcomes_open: crate::typ::Lazy::new(),
            open: LPooled::take(),
            assumed: usize::MAX,
        }
    }

    fn key(&mut self, t: &Type, pred: &Type) -> Option<(NodeKey, NodeKey)> {
        let k = self.held.key(t, pred)?;
        (!self.open(t) && !self.open(pred)).then_some(k)
    }

    /// A pair [`Self::key`] keys, by its sides' structure
    /// ([`crate::typ::RefHist::param_id`]): a named type's unfolding is built
    /// anew at each visit, and is the pair the narrowing left.
    fn pair(&mut self, env: &Env, t: &Type, pred: &Type) -> (usize, usize) {
        (self.refs.param_id(t, env), self.refs.param_id(pred, env))
    }

    /// Whether `t` reaches an open cell through bindings. Within a
    /// narrowing a node that reaches none stays so (cells only bind).
    fn open(&mut self, t: &Type) -> bool {
        ensure_sufficient(|| {
            if let Some(&o) = self.open_nodes.get_node(t) {
                return o;
            }
            // a binding that reaches its own cell is open
            self.open_nodes.insert_node(t, true);
            let open = match t {
                Type::TVar(tv) if tv.ground_now() => false,
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.open(&b),
                    None => true,
                },
                t => {
                    t.try_for_each_child(&mut |p| match self.open(p) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    }) == ControlFlow::Break(())
                }
            };
            self.open_nodes.insert_node(t, open);
            open
        })
    }

    /// `t ⊇ pred` over decided types ([`Type::decided_holds`]).
    fn contains(&mut self, env: &Env, t: &Type, pred: &Type) -> Result<bool> {
        t.decided_holds(env, pred)
    }
}
