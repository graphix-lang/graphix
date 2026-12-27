use crate::{
    TypArc, TypSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        AbstractId, AndAc, DefSlice, Kept, Lazy, NodeKey, NodePairs, PinnedNodeMap,
        RefHist, RefPair, Type, TypeDefId,
        fntyp::Polarity,
        setops::{Pairs, Unfoldings, memo_on},
    },
};
use ahash::AHashMap;
use anyhow::Result;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    mem,
    ops::{Deref, DerefMut},
};

#[cfg(test)]
thread_local! {
    pub(super) static MATCH_PAIRS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static REST_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static MATCH_CALLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static BOTTOM_AS_ANY_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// could_match's walk state: its pairs in progress (assumed to overlap),
/// each with its node in [`Rests`] once one is met in progress, and the
/// pairs found apart.
pub(super) struct MatchHist {
    pub(super) hist: RefHist<AHashMap<RefPair, Entered>>,
    /// The pairs found apart, wherever they were found: assuming that pairs
    /// in progress overlap only adds overlaps, so such a pair is apart with
    /// no pair in progress, as at the top of the walk, whose answer it
    /// leaves as the walk without it gives.
    refuted: Lazy<AHashMap<RefPair, Kept<()>>>,
    /// The node pairs found to overlap resting on no pair in progress,
    /// which overlap wherever they are asked.
    found: NodePairs,
    /// The node pairs found apart, wherever they were found, as `refuted`'s
    /// pairs of names are.
    apart: NodePairs,
    rests: Rests,
    unfoldings: Unfoldings,
    pairs: Pairs,
    /// Whether the walk asks if one value is a value of both types
    /// ([`Type::shares_value`]): two arrays, lists or maps share the empty
    /// one whatever they hold, and two instantiations of an abstract type
    /// made in Graphix share a value only at the same parameters, which
    /// a value carries.
    shared: bool,
    /// Whether the walk models runtime `is_a` (`Type::could_pass`): untestable
    /// interiors of `ByRef`, `Fn`, and Rust-backed `Abstract`s always match.
    pass: bool,
    /// Under `shared`, the shallowest pair in progress that the walk since
    /// the last call began read as apart ([`NO_DEPTH`] when none): a pair
    /// found apart on it holds only while that pair does, so it is kept
    /// only when none is read.
    lowest: u32,
}

/// A pair of names in progress: the node resting on it once met again,
/// and how many pairs were in progress when it began.
pub(super) struct Entered {
    node: u32,
    depth: u32,
}

impl MatchHist {
    pub(super) fn new() -> Self {
        MatchHist {
            hist: RefHist::new(),
            refuted: Lazy::new(),
            found: NodePairs::default(),
            apart: NodePairs::default(),
            rests: Rests::new(),
            unfoldings: Unfoldings::default(),
            pairs: Pairs::default(),
            shared: false,
            pass: false,
            lowest: NO_DEPTH,
        }
    }
}

const NO_LINK: u32 = u32::MAX;
const NO_NODE: u32 = u32::MAX;
const NO_DEPTH: u32 = u32::MAX;

/// What could_match's trues rest on. Each pair of names entered and each
/// node pair found to overlap by assuming a pair in progress is a node,
/// which rests on the nodes its walk read true. A pair whose walk fails
/// takes every node resting on it, directly or through others, and no
/// other; a node still standing is true wherever it is asked.
struct Rests {
    /// Whether each node is gone, and the first link of those resting on it.
    nodes: Lazy<Vec<(bool, u32)>>,
    /// A node resting on another, and the next link of that other's list.
    links: Lazy<Vec<(u32, u32)>>,
    /// The nodes the walk in progress read true, each call's from its mark.
    read: Lazy<Vec<u32>>,
    /// The node pairs found to overlap resting on a node, with that node.
    resting: Lazy<AHashMap<(NodeKey, NodeKey), Kept<u32>>>,
}

impl Rests {
    fn new() -> Self {
        Rests {
            nodes: Lazy::new(),
            links: Lazy::new(),
            read: Lazy::new(),
            resting: Lazy::new(),
        }
    }

    fn mark(&self) -> usize {
        self.read.get().map_or(0, |r| r.len())
    }

    fn read(&mut self, node: u32) {
        self.read.get_mut().push(node)
    }

    /// The walk since `mark` found nothing true.
    fn unread(&mut self, mark: usize) {
        if let Some(read) = self.read.0.as_mut() {
            read.truncate(mark)
        }
    }

    fn node(&mut self) -> u32 {
        let nodes = self.nodes.get_mut();
        nodes.push((false, NO_LINK));
        (nodes.len() - 1) as u32
    }

    /// The node a standing true of the node pair `key` rests on.
    fn standing(&self, key: (NodeKey, NodeKey)) -> Option<u32> {
        let node = self.resting.get()?.get(&key)?.answer;
        (!self.nodes.get()?[node as usize].0).then_some(node)
    }

    /// The node a true the walk since `mark` found rests on, if any: the
    /// one node that walk read, else a new node resting on each it read.
    /// The walk around it reads that node.
    fn rest(&mut self, mark: usize) -> Option<u32> {
        let read = self.read.0.as_mut()?;
        let &first = read.get(mark)?;
        if read[mark + 1..].iter().all(|on| *on == first) {
            read.truncate(mark + 1);
            return Some(first);
        }
        let node = self.node();
        self.hold(mark, node);
        Some(node)
    }

    /// `node` is true by the walk since `mark`: it rests on what that
    /// walk read, and the walk around it reads `node` where that is
    /// anything.
    fn hold(&mut self, mark: usize, node: u32) {
        let Some(read) = self.read.0.as_mut() else { return };
        let (nodes, links) = (self.nodes.get_mut(), self.links.get_mut());
        if read.len() > mark + 1 {
            read[mark..].sort_unstable();
        }
        let mut last = node;
        for &on in &read[mark..] {
            if on != last && on != node {
                #[cfg(test)]
                REST_STEPS.with(|n| n.set(n.get() + 1));
                links.push((node, nodes[on as usize].1));
                nodes[on as usize].1 = (links.len() - 1) as u32;
                last = on;
            }
        }
        read.truncate(mark);
        if last != node {
            read.push(node)
        }
    }

    /// `node`'s walk since `mark` failed: it goes, with every node
    /// resting on it.
    fn fail(&mut self, mark: usize, node: u32) {
        self.unread(mark);
        if node == NO_NODE {
            return;
        }
        let (Some(nodes), links) = (self.nodes.0.as_mut(), self.links.get()) else {
            return;
        };
        let mut todo: LPooled<Vec<u32>> = LPooled::take();
        todo.push(node);
        while let Some(n) = todo.pop() {
            let (gone, first) = &mut nodes[n as usize];
            if mem::replace(gone, true) {
                continue;
            }
            #[cfg(test)]
            REST_STEPS.with(|n| n.set(n.get() + 1));
            let mut l = *first;
            while let Some(&(on, next)) = links.and_then(|ls| ls.get(l as usize)) {
                todo.push(on);
                l = next;
            }
        }
    }
}

impl Deref for MatchHist {
    type Target = RefHist<AHashMap<RefPair, Entered>>;

    fn deref(&self) -> &Self::Target {
        &self.hist
    }
}

impl DerefMut for MatchHist {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.hist
    }
}

impl Type {
    pub(super) fn could_match_int(
        &self,
        env: &Env,
        hist: &mut MatchHist,
        t: &Self,
    ) -> Result<bool> {
        #[cfg(test)]
        MATCH_CALLS.with(|n| n.set(n.get() + 1));
        let pair = hist.found.key(self, t);
        if let Some(pair) = pair.filter(|_| memo_on()) {
            if hist.found.contains(pair) {
                return Ok(true);
            }
            if hist.apart.contains(pair) {
                return Ok(false);
            }
            if let Some(node) = hist.rests.standing(pair) {
                hist.rests.read(node);
                return Ok(true);
            }
        }
        let mark = hist.rests.mark();
        let outer = mem::replace(&mut hist.lowest, NO_DEPTH);
        let could = ensure_sufficient(|| self.could_match_inner(env, hist, t));
        let lowest = hist.lowest;
        hist.lowest = outer.min(lowest);
        match (&could, pair) {
            (Ok(true), None) => (),
            (Ok(true), Some(pair)) if hist.found.contains(pair) => {
                hist.rests.unread(mark)
            }
            (Ok(true), Some(pair)) => match hist.rests.rest(mark) {
                None => hist.found.insert(pair, self, t),
                Some(node) => {
                    hist.rests.resting.get_mut().insert(pair, Kept::new(node, self, t));
                }
            },
            (Ok(false), Some(pair)) => {
                hist.rests.unread(mark);
                if lowest == NO_DEPTH {
                    hist.apart.insert(pair, self, t)
                }
            }
            (Ok(false) | Err(_), _) => hist.rests.unread(mark),
        }
        could
    }

    fn could_match_inner(
        &self,
        env: &Env,
        hist: &mut MatchHist,
        t: &Self,
    ) -> Result<bool> {
        // A bound constructor application is its filled type.
        if let Type::App(c, a) = self
            && let Some(filled) = Type::app_filled(c, a)
        {
            return filled.could_match_int(env, hist, t);
        }
        if let Type::App(c, a) = t
            && let Some(filled) = Type::app_filled(c, a)
        {
            return self.could_match_int(env, hist, &filled);
        }
        if !hist.shared
            && !hist.pass
            && let (Self::Ref(tr0), Self::Ref(tr1)) = (self, t)
            && tr0.same_definition(tr1, env)
            && tr0.params.len() == tr1.params.len()
            && let Some(def) = tr0.resolve_peek(env)
            && let Some(meets) = super::variance::meets(env, &def)
            && meets.len() == tr0.params.len()
            && !meets.iter().any(|m| m.walk())
        {
            let mut alike = tr0.hold_bounds_with(tr1, env, false)?;
            if alike {
                for ((t0, t1), m) in
                    tr0.params.iter().zip(tr1.params.iter()).zip(meets.iter())
                {
                    let co = m.holds() || m.held();
                    let contra = m.holds_swapped() || m.held_swapped();
                    let ok = match (co, contra) {
                        (false, false) => true,
                        (true, false) => t0.could_match_int(env, hist, t1)?,
                        (false, true) => t1.could_match_int(env, hist, t0)?,
                        (true, true) => {
                            t0.could_match_int(env, hist, t1)?
                                && t1.could_match_int(env, hist, t0)?
                        }
                    };
                    if !ok {
                        alike = false;
                        break;
                    }
                }
            }
            // one definition at parameters that are apart may still share
            // a value (a parameter-free member or empty collection): its
            // expansions say
            if alike {
                return Ok(true);
            }
        }
        match (self, t) {
            (Self::Settled(s), t) => s.typ.could_match_int(env, hist, t),
            (t, Self::Settled(s)) => t.could_match_int(env, hist, &s.typ),
            (t0 @ Self::Ref(_), t1) | (t0, t1 @ Self::Ref(_)) => {
                let key = (hist.ref_id(t0, env), hist.ref_id(t1, env));
                if memo_on() && hist.refuted.get().is_some_and(|m| m.contains_key(&key)) {
                    return Ok(false);
                }
                if hist.shared
                    && let Some(entered) = hist.hist.get(&key)
                {
                    hist.lowest = hist.lowest.min(entered.depth);
                    return Ok(false);
                }
                // a pair of definitions unfolded as often as a walk may is
                // met again as the innermost of them in progress
                let defs = hist.unfoldings.def_pair(env, t0, t1);
                let again = match hist.hist.contains_key(&key) {
                    true => Some(key),
                    false => hist.unfoldings.again(defs),
                };
                if let Some(again) = again
                    && let Some(entered) = hist.hist.get_mut(&again)
                {
                    if entered.node == NO_NODE {
                        entered.node = hist.rests.node()
                    }
                    let node = entered.node;
                    hist.rests.read(node);
                    return Ok(true);
                }
                if !hist.pairs.unfold() {
                    return Ok(true);
                }
                #[cfg(test)]
                MATCH_PAIRS.with(|n| n.set(n.get() + 1));
                let (Some(t0), Some(t1)) =
                    (t0.lookup_ref_with(env, false)?, t1.lookup_ref_with(env, false)?)
                else {
                    return Ok(false);
                };
                let mark = hist.rests.mark();
                let depth = hist.hist.len() as u32;
                hist.insert(key, Entered { node: NO_NODE, depth });
                hist.unfoldings.enter(defs, key);
                let r = t0.could_match_int(env, hist, &t1);
                hist.unfoldings.leave(defs);
                let node = hist.remove(&key).map_or(NO_NODE, |e| e.node);
                if hist.lowest >= depth {
                    hist.lowest = NO_DEPTH
                }
                match r {
                    Ok(true) if node == NO_NODE => {
                        hist.rests.rest(mark);
                    }
                    Ok(true) => hist.rests.hold(mark, node),
                    Ok(false) | Err(_) => hist.rests.fail(mark, node),
                }
                if let Ok(false) = r
                    && key.0.is_some()
                    && key.1.is_some()
                    && hist.lowest == NO_DEPTH
                {
                    hist.refuted.get_mut().insert(key, Kept::new((), self, t));
                }
                r
            }
            (Type::App(c, a), t1) => {
                Self::app_could_match(c, a, env, |f| f.could_match_int(env, hist, t1))
            }
            (t0, Type::App(c, a)) => {
                Self::app_could_match(c, a, env, |f| t0.could_match_int(env, hist, f))
            }
            (Type::Param(_), _)
            | (_, Type::Param(_))
            | (Type::Local(_), _)
            | (_, Type::Local(_))
            | (Type::Hole, _)
            | (_, Type::Hole)
            | (Type::Bound(_), _)
            | (_, Type::Bound(_)) => Ok(self == t),
            (Type::Primitive(p), Self::Primitive(s)) => Ok(p.intersects(*s)),
            (Type::Primitive(p), _) | (_, Type::Primitive(p)) if p.is_empty() => {
                Ok(false)
            }
            (Type::Primitive(p), Type::Error(_))
            | (Type::Error(_), Type::Primitive(p)) => Ok(p.contains(Typ::Error)),
            (Type::Error(t0), Type::Error(t1)) => t0.could_match_int(env, hist, t1),
            (Type::Array(_), Type::Array(_))
            | (Type::List(_), Type::List(_))
            | (Type::Map(_), Type::Map(_)) => Ok(true),
            (
                Type::Abstract { id: id0, params: p0 },
                Type::Abstract { id: id1, params: p1 },
            ) if hist.shared && env.abstract_reps.contains_key(id0) => {
                let mut same = |(t0, t1): (&Type, &Type)| -> Result<bool> {
                    let holds = |a: &Type, b: &Type| a.decided_holds(env, b);
                    Ok(t0.has_unbound()
                        || t1.has_unbound()
                        || (holds(t0, t1)? && holds(t1, t0)?))
                };
                Ok(id0 == id1
                    && p0.len() == p1.len()
                    && p0
                        .iter()
                        .zip(p1.iter())
                        .map(&mut same)
                        .collect::<Result<AndAc>>()?
                        .0)
            }
            (Type::Primitive(p), Type::Array(_))
            | (Type::Array(_), Type::Primitive(p)) => Ok(p.contains(Typ::Array)),
            (Type::Primitive(p), Type::Map { .. })
            | (Type::Map { .. }, Type::Primitive(p)) => Ok(p.contains(Typ::Map)),
            (Type::Tuple(ts0), Type::Tuple(ts1)) => Ok(ts0.len() == ts1.len()
                && ts0
                    .iter()
                    .zip(ts1.iter())
                    .map(|(t0, t1)| t0.could_match_int(env, hist, t1))
                    .collect::<Result<AndAc>>()?
                    .0),
            (Type::Struct(ts0), Type::Struct(ts1)) => Ok(ts0.len() == ts1.len()
                && ts0
                    .iter()
                    .zip(ts1.iter())
                    .map(|((n0, t0, _), (n1, t1, _))| {
                        Ok(n0 == n1 && t0.could_match_int(env, hist, t1)?)
                    })
                    .collect::<Result<AndAc>>()?
                    .0),
            (Type::Variant(n0, ts0, _), Type::Variant(n1, ts1, _)) => Ok(ts0.len()
                == ts1.len()
                && n0 == n1
                && ts0
                    .iter()
                    .zip(ts1.iter())
                    .map(|(t0, t1)| t0.could_match_int(env, hist, t1))
                    .collect::<Result<AndAc>>()?
                    .0),
            (Type::ByRef(_, t0), Type::ByRef(_, t1)) => {
                if hist.pass {
                    Ok(true)
                } else {
                    t0.could_match_int(env, hist, t1)
                }
            }
            (t0, Self::Set(ts)) => {
                for t1 in ts.iter() {
                    if t0.could_match_int(env, hist, t1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            (Type::Set(ts), t1) => {
                for t0 in ts.iter() {
                    if t0.could_match_int(env, hist, t1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            // Bindings are cloned out: the recursion may lock these cells.
            (Type::TVar(t0), t1) => match t0.binding() {
                Some(t0) => t0.could_match_int(env, hist, t1),
                None => Ok(true),
            },
            (t0, Type::TVar(t1)) => match t1.binding() {
                Some(t1) => t0.could_match_int(env, hist, &t1),
                None => Ok(true),
            },
            (Type::Rigid(_), _)
            | (_, Type::Rigid(_))
            | (Type::Scheme(_), _)
            | (_, Type::Scheme(_)) => Ok(true),
            (
                Type::Abstract { id: id0, params: p0 },
                Type::Abstract { id: id1, params: p1 },
            ) if hist.pass => {
                if id0 != id1 {
                    return Ok(false);
                }
                if !env.abstract_reps.contains_key(id0) {
                    return Ok(true);
                }
                if p0.len() != p1.len() {
                    return Ok(false);
                }
                let mut inner = MatchHist::new();
                let mut merged: Option<SmallVec<[Type; 4]>> = None;
                for (i, (t0, t1)) in p0.iter().zip(p1.iter()).enumerate() {
                    if t0.could_match_int(env, &mut inner, t1)? {
                        if let Some(m) = merged.as_mut() {
                            m.push(t1.clone());
                        }
                    } else if Type::abstract_bottom_below(env, id0, i, &Type::Bottom) {
                        let m = merged
                            .get_or_insert_with(|| p1[..i].iter().cloned().collect());
                        m.push(Type::Bottom);
                    } else {
                        return Ok(false);
                    }
                }
                Ok(merged.is_none_or(|m| !abstract_empty(env, id0, &m)))
            }
            (
                Type::Abstract { id: id0, params: p0 },
                Type::Abstract { id: id1, params: p1 },
            ) => Ok(id0 == id1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .map(|(t0, t1)| t0.could_match_int(env, hist, t1))
                    .collect::<Result<AndAc>>()?
                    .0),
            (Type::Fn(_), Type::Fn(_)) if hist.pass => Ok(true),
            (Type::Fn(f0), Type::Fn(f1)) => f0.could_match_int(env, hist, f1),
            (_, Type::Bottom) => Ok(true),
            (Type::Bottom, _) => Ok(false),
            (Type::Any, _) | (_, Type::Any) => Ok(true),
            (Type::Primitive(_), _)
            | (_, Type::Primitive(_))
            | (Type::Abstract { .. }, _)
            | (_, Type::Abstract { .. })
            | (Type::Fn(_), _)
            | (_, Type::Fn(_))
            | (Type::Tuple(_), _)
            | (_, Type::Tuple(_))
            | (Type::Struct(_), _)
            | (_, Type::Struct(_))
            | (Type::Variant(_, _, _), _)
            | (_, Type::Variant(_, _, _))
            | (Type::ByRef(..), _)
            | (_, Type::ByRef(..))
            | (Type::Array(_), _)
            | (_, Type::Array(_))
            | (Type::List(_), _)
            | (_, Type::List(_))
            | (_, Type::Map { .. })
            | (Type::Map { .. }, _) => Ok(false),
        }
    }

    /// Whether an application of the open constructor `c` to `a` could
    /// match: as some head `c`'s trait bounds register, filled with `a`,
    /// could; as anything when no bound names a head.
    fn app_could_match(
        c: &Type,
        a: &Type,
        env: &Env,
        mut could: impl FnMut(&Type) -> Result<bool>,
    ) -> Result<bool> {
        let bounds: SmallVec<[Type; 2]> = match c {
            Type::TVar(cv) => cv.cell_above().into_iter().collect(),
            Type::Rigid(r) => r.bounds().iter().cloned().collect(),
            Type::Scheme(sr) => sr.bounds().iter().cloned().collect(),
            _ => return Ok(true),
        };
        super::bounds::scoped(|| {
            let mut bounded = false;
            for b in bounds.iter() {
                let Type::Ref(tr) = b else { continue };
                let Some(tid) = env.trait_of_ref(tr) else { continue };
                let Some(heads) = env.impls_of(tid) else { continue };
                for im in heads.iter() {
                    let Some(filled) = im.target.reset_tvars().fill_hole(a) else {
                        continue;
                    };
                    bounded = true;
                    if could(&filled)? {
                        return Ok(true);
                    }
                }
            }
            Ok(!bounded)
        })
    }

    pub fn could_match(&self, env: &Env, t: &Self) -> Result<bool> {
        self.could_match_int(env, &mut MatchHist::new(), t)
    }

    /// Whether one value may be a value of both `self` and `t`:
    /// [`Self::could_match`] either way, under [`MatchHist::shared`], where a
    /// pair met again inside itself is apart: a value is finite. An open
    /// cell may be any type.
    pub fn shares_value(&self, env: &Env, t: &Self) -> Result<bool> {
        let sharing = || MatchHist { shared: true, ..MatchHist::new() };
        Ok(self.could_match_int(env, &mut sharing(), t)?
            || t.could_match_int(env, &mut sharing(), self)?)
    }

    /// Whether a value of `t` may pass the run-time test (`is_a`) of the
    /// predicate `self`, where a ⊥ part, a cell nothing decided, passes
    /// any value.
    pub fn could_pass(&self, env: &Env, t: &Self) -> Result<bool> {
        type Done = AHashMap<(NodeKey, bool), (Type, Option<Type>)>;
        fn bottom_as_any(
            env: &Env,
            t: &Type,
            positive: bool,
            done: &mut Done,
            active_refs: &mut SmallVec<[TypeDefId; 4]>,
        ) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::Bottom => positive.then_some(Type::Any),
                Type::TVar(tv) => tv.binding().map(|b| {
                    bottom_as_any(env, &b, positive, done, active_refs).unwrap_or(b)
                }),
                t => {
                    #[cfg(test)]
                    BOTTOM_AS_ANY_STEPS.with(|n| n.set(n.get() + 1));
                    let key = active_refs
                        .is_empty()
                        .then(|| t.node_key().map(|k| (k, positive)))
                        .flatten();
                    if let Some((_, r)) = key.and_then(|k| done.get(&k)) {
                        return r.clone();
                    }
                    let r = match t {
                        Type::Fn(f) => f
                            .cow_polarized(&mut |c, p| {
                                let pos = match p {
                                    Polarity::Covariant => positive,
                                    Polarity::Contravariant => !positive,
                                };
                                bottom_as_any(env, c, pos, done, active_refs)
                            })
                            .map(|f| Type::Fn(TypArc::new(f))),
                        Type::Ref(tr)
                            if !tr.params.is_empty()
                                && tr.params.iter().any(Type::has_bottom) =>
                        {
                            let def = tr.resolve_peek(env);
                            let meets =
                                def.as_ref().and_then(|d| super::variance::meets(env, d));
                            let clean = meets.as_ref().is_some_and(|ms| {
                                ms.len() == tr.params.len()
                                    && tr.params.iter().zip(ms.iter()).all(|(p, m)| {
                                        if !p.has_bottom() {
                                            return true;
                                        }
                                        if m.walk() {
                                            return false;
                                        }
                                        let co = m.holds() || m.held();
                                        let contra =
                                            m.holds_swapped() || m.held_swapped();
                                        !(co && contra)
                                    })
                            });
                            if clean && let Some(ms) = meets {
                                let mut idx = 0usize;
                                Type::cow_slice(&tr.params, |p| {
                                    let m = ms[idx];
                                    idx += 1;
                                    if !p.has_bottom() {
                                        return None;
                                    }
                                    let co = m.holds() || m.held();
                                    let contra = m.holds_swapped() || m.held_swapped();
                                    match (co, contra) {
                                        (true, false) => bottom_as_any(
                                            env,
                                            p,
                                            positive,
                                            done,
                                            active_refs,
                                        ),
                                        (false, true) => bottom_as_any(
                                            env,
                                            p,
                                            !positive,
                                            done,
                                            active_refs,
                                        ),
                                        _ => None,
                                    }
                                })
                                .map(|params| {
                                    Type::Ref(TypArc::new(super::TypeRef {
                                        params,
                                        ..(**tr).clone()
                                    }))
                                })
                            } else if let Some(d) = def {
                                let did = d.def_key();
                                if active_refs.contains(&did) {
                                    None
                                } else if let Ok(Some(body)) =
                                    t.lookup_ref_with(env, false)
                                {
                                    active_refs.push(did);
                                    let out = bottom_as_any(
                                        env,
                                        &body,
                                        positive,
                                        done,
                                        active_refs,
                                    );
                                    active_refs.pop();
                                    out
                                } else {
                                    None
                                }
                            } else {
                                None
                            }
                        }
                        Type::App(c, x) => match Type::app_filled(c, x) {
                            Some(filled) => {
                                bottom_as_any(env, &filled, positive, done, active_refs)
                            }
                            None => bottom_as_any(env, c, positive, done, active_refs)
                                .map(|nc| Type::App(TypArc::new(nc), x.clone())),
                        },
                        t => t.cow_children(&mut |c| {
                            bottom_as_any(env, c, positive, done, active_refs)
                        }),
                    };
                    if let Some(k) = key {
                        done.insert(k, (t.clone(), r.clone()));
                    }
                    r
                }
            })
        }
        let mut hist = MatchHist { pass: true, ..MatchHist::new() };
        match bottom_as_any(
            env,
            self,
            true,
            &mut LPooled::<Done>::take(),
            &mut SmallVec::new(),
        ) {
            Some(p) => p.could_match_int(env, &mut hist, t),
            None => self.could_match_int(env, &mut hist, t),
        }
    }

    /// Whether the predicate `self` holds the whole of every one of
    /// `members` that `meets` (`could_match`, `could_pass`) says it may
    /// meet, so a value it admits is of `self` throughout.
    pub fn holds_what_it_meets(
        &self,
        env: &Env,
        members: &[Type],
        meets: fn(&Type, &Env, &Type) -> Result<bool>,
    ) -> bool {
        !members.is_empty()
            && members.iter().all(|m| match meets(self, env, m) {
                Ok(false) => true,
                Ok(true) => {
                    !m.has_unbound() && self.decided_holds(env, m).unwrap_or(false)
                }
                Err(_) => false,
            })
    }
}

#[cfg(test)]
#[path = "matches_test.rs"]
mod test;

/// Whether the abstract type `id<params>` is uninhabited: its instantiated
/// representation is empty (`Bottom`, empty primitive set, a product with an
/// empty part, or a union whose every member is empty). Named types and open
/// or recursive positions are taken as inhabited so `could_pass` stays sound.
fn abstract_empty(env: &Env, id: &AbstractId, params: &[Type]) -> bool {
    let Some(rep) = env.abstract_reps.get(id) else {
        return false;
    };
    let body = rep.instantiate_with(params);
    let mut judged = PinnedNodeMap::new();
    let mut seen_abs: SmallVec<[(AbstractId, DefSlice); 4]> = SmallVec::new();
    let key_params = TypSlice::from_iter(params.iter().cloned());
    seen_abs.push((*id, DefSlice::resolve(&key_params, env)));
    let mut cuts = 0usize;
    type_empty(env, &body, &mut judged, &mut seen_abs, &mut cuts)
}

fn type_empty(
    env: &Env,
    t: &Type,
    judged: &mut PinnedNodeMap<bool>,
    seen_abs: &mut SmallVec<[(AbstractId, DefSlice); 4]>,
    cuts: &mut usize,
) -> bool {
    match t {
        Type::Bottom => true,
        Type::Settled(s) => s.is_bottom(),
        Type::Primitive(p) => p.is_empty(),
        Type::TVar(tv) => {
            tv.binding().is_some_and(|b| type_empty(env, &b, judged, seen_abs, cuts))
        }
        Type::Tuple(_)
        | Type::Variant(..)
        | Type::Struct(_)
        | Type::Set(_)
        | Type::Abstract { .. } => {
            if let Some(e) = judged.get_part(t) {
                return *e;
            }
            let before = *cuts;
            let e = ensure_sufficient(|| match t {
                Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                    ts.iter().any(|t| type_empty(env, t, judged, seen_abs, cuts))
                }
                Type::Struct(fs) => {
                    fs.iter().any(|(_, t, _)| type_empty(env, t, judged, seen_abs, cuts))
                }
                Type::Set(ms) => {
                    ms.iter().all(|t| type_empty(env, t, judged, seen_abs, cuts))
                }
                Type::Abstract { id, params } => {
                    let key = (*id, DefSlice::resolve(params, env));
                    if seen_abs.len() >= 16 || seen_abs.contains(&key) {
                        *cuts += 1;
                        return false;
                    }
                    let Some(rep) = env.abstract_reps.get(id) else {
                        return false;
                    };
                    let body = rep.instantiate_with(params);
                    seen_abs.push(key);
                    let e = type_empty(env, &body, judged, seen_abs, cuts);
                    seen_abs.pop();
                    e
                }
                _ => unreachable!(),
            });
            if *cuts == before {
                judged.insert_part(t, e);
            }
            e
        }
        _ => false,
    }
}
