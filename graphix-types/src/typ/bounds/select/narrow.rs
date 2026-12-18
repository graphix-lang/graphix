use super::super::{
    Solving, alike, bottom_below, cells_in, deep, open, rep, shallow, union_of,
};
use super::{
    PAYLOAD, WITHIN, elems, elems_left, elems_open, elems_open_left, empty, has, left,
    lengths, nothing, payload_left, plain, split, tag, unsplit, within_left,
};
use crate::{
    Gc, GcSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Mutability, TVar, Type, holds, node_addr,
        setops::strictly_identical,
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// A select's walk over a pair of typedef names: the values in both (as
/// a test or not), or those of the first not in the second.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Walk {
    Both(bool),
    Less(bool),
}

impl Walk {
    /// Which of the two walks it is, whatever it walks for.
    fn kind(self) -> usize {
        match self {
            Walk::Less(_) => 0,
            Walk::Both(_) => 1,
        }
    }
}

/// The walks over pairs of typedef names in progress. Names recur, so a
/// pair met again inside itself is read without walking it, as giving no
/// value: a value is finite, so what a pair gives is the least set its
/// own unfolding makes of it, which is none where every pair so read ends
/// with none. Where one does not, the outermost pair is walked again
/// reading each pair of that walk ([`Walk::kind`]) as every value it could
/// give: all of the first type, or of the test for the values in both.
/// What a pair inside the outermost gives, where it rests on such a
/// reading, is kept as a name and never as its unfolding, which grows
/// with every pair it passes through. That reading errs only toward more
/// values.
#[derive(Default)]
pub(in crate::typ::bounds) struct Walks {
    /// Each pair in progress, and whether it was met again.
    open: SmallVec<[(Walk, Type, Type, bool); 8]>,
    /// What each pair finished inside the outermost gave, and whether it
    /// rests on a pair read without a walk.
    done: Vec<(Walk, Type, Type, Type, bool)>,
    /// How many times a pair was read without a walk.
    rested: usize,
    /// A pair read as giving nothing gave something, by [`Walk::kind`].
    wrong: [bool; 2],
    /// A pair met again gives every value it could, by [`Walk::kind`].
    whole: [bool; 2],
    /// Declared variables whose bounds are currently being computed, so a
    /// bound cycle (`'a <= '_ (:= 'a)`) resolves to `Any` (identity of `both`).
    bounds_of: SmallVec<[usize; 4]>,
    /// Nesting depth of active `both`/`less` calls; `node_memo` clears at 0.
    depth: usize,
    /// Shared-DAG memo for non-`Ref` pairs `(walk, key(a), key(b))`, used only
    /// when `open` and `bounds_of` are empty.
    node_memo: AHashMap<(Walk, usize, usize), Type>,
    /// Retains memoized input heads while `depth > 0` so `node_addr` keys stay unique.
    node_keep: Vec<(Type, Type)>,
}

/// Whether two lists of an abstract type's parameters are the same
/// types; unknown where one holds a variable, which an instance decides.
pub(super) fn same_params(
    env: &Env,
    id: &AbstractId,
    ps: &[Type],
    qs: &[Type],
) -> Option<bool> {
    if ps.len() != qs.len() {
        return Some(false);
    }
    let mut known = true;
    let differ = |(i, (p, q)): &(usize, (&Type, &Type))| {
        !strictly_identical(p, q) && !bottom_below(env, id, *i, p)
    };
    for (_, (p, q)) in ps.iter().zip(qs.iter()).enumerate().filter(differ) {
        match cells_in(p).is_empty() && cells_in(q).is_empty() {
            false => known = false,
            true => {
                let (up, uq) = (unsplit(p), unsplit(q));
                let holds = |a: &Type, b: &Type| a.contains(env, b).unwrap_or(false);
                if !holds(&up, &uq) || !holds(&uq, &up) {
                    return Some(false);
                }
            }
        }
    }
    known.then_some(true)
}

impl Solving {
    /// `t` with a typedef at its top unfolded; a type with no value is
    /// nothing.
    pub(super) fn expand(&self, env: &Env, t: &Type) -> Type {
        let t = shallow(t);
        match &t {
            // what a name stands for is read as any type a select meets:
            // its `bool`s are the two tags
            Type::Ref(_) => match t.lookup_ref(env) {
                Ok(e) => ensure_sufficient(|| self.expand(env, &split(&e))),
                Err(_) => t,
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => ensure_sufficient(|| self.expand(env, &split(&filled))),
                None => t,
            },
            t if empty(env, t) => Type::Bottom,
            _ => t,
        }
    }

    /// What a declared variable is known to be: its bounds, anything with
    /// none.
    pub(super) fn bound_of(&self, env: &Env, v: &TVar) -> Type {
        let addr = v.cell_addr();
        {
            let mut walks = self.walks.borrow_mut();
            if walks.bounds_of.contains(&addr) {
                return Type::Any;
            }
            walks.bounds_of.push(addr);
        }
        let res = v
            .cell_above()
            .iter()
            .filter(|u| {
                let s = shallow(u);
                open(&s).is_none()
                    && !matches!(&s, Type::TVar(w) if w.same_cell(v))
                    && !matches!(u, Type::Bound(_))
                    && !u.is_trait_ref(env)
            })
            .fold(Type::Any, |b, u| self.both(env, false, &b, &split(&deep(u))));
        self.walks.borrow_mut().bounds_of.pop();
        res
    }

    /// The values in both `a` and `b`; where `b` is a `test`, the values
    /// of `a` that pass it, which is more where the test cannot tell.
    pub(in crate::typ::bounds) fn both(
        &self,
        env: &Env,
        test: bool,
        a: &Type,
        b: &Type,
    ) -> Type {
        self.paired(env, Walk::Both(test), a, b, || {
            ensure_sufficient(|| self.both_in(env, test, a, b))
        })
    }

    /// Whether `t` reaches a type whose runtime test ignores its parameters or
    /// mutability (`ByRef`, `Fn`, or a Rust-backed parameterized `Abstract`).
    fn has_untestable_form(&self, env: &Env, t: &Type) -> bool {
        fn go(
            s: &Solving,
            env: &Env,
            t: &Type,
            seen_refs: &mut Vec<Type>,
            seen_nodes: &mut AHashMap<usize, Type>,
            seen_tvars: &mut SmallVec<[usize; 4]>,
        ) -> bool {
            let t = plain(shallow(t));
            if matches!(t, Type::Ref(_)) {
                if seen_refs.iter().any(|x| strictly_identical(x, &t)) {
                    return false;
                }
                seen_refs.push(t.clone());
                let exp = s.expand(env, &t);
                return go(s, env, &exp, seen_refs, seen_nodes, seen_tvars);
            }
            if let Some(addr) = node_addr(&t)
                && seen_nodes.insert(addr, t.clone()).is_some()
            {
                return false;
            }
            ensure_sufficient(|| match &t {
                Type::ByRef(..) | Type::Fn(_) => true,
                Type::Abstract { id, params } => {
                    !params.is_empty() && env.abstract_reps.get(id).is_none()
                }
                Type::TVar(v) => {
                    if seen_tvars.contains(&v.cell_addr()) {
                        return false;
                    }
                    seen_tvars.push(v.cell_addr());
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|b| !matches!(b, Type::Bound(_)) && !b.is_trait_ref(env))
                        .collect();
                    let leaked = bounds.is_empty()
                        || bounds
                            .iter()
                            .any(|b| go(s, env, b, seen_refs, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                Type::Set(ms) | Type::Tuple(ms) | Type::Variant(_, ms, _) => {
                    ms.iter().any(|m| go(s, env, m, seen_refs, seen_nodes, seen_tvars))
                }
                Type::Array(e) | Type::List(e) | Type::Error(e) => {
                    go(s, env, e, seen_refs, seen_nodes, seen_tvars)
                }
                Type::Map(m) => {
                    go(s, env, &m.key, seen_refs, seen_nodes, seen_tvars)
                        || go(s, env, &m.value, seen_refs, seen_nodes, seen_tvars)
                }
                Type::Struct(fs) => fs
                    .iter()
                    .any(|(_, t, _)| go(s, env, t, seen_refs, seen_nodes, seen_tvars)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => {
                        go(s, env, &filled, seen_refs, seen_nodes, seen_tvars)
                    }
                    None => {
                        go(s, env, c, seen_refs, seen_nodes, seen_tvars)
                            || go(s, env, x, seen_refs, seen_nodes, seen_tvars)
                    }
                },
                _ => false,
            })
        }
        let mut seen_refs: LPooled<Vec<Type>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashMap<usize, Type>> = LPooled::take();
        let mut seen_tvars = SmallVec::new();
        go(self, env, t, &mut seen_refs, &mut seen_nodes, &mut seen_tvars)
    }

    /// Whether a value of `a` can pass runtime test `b` without belonging to
    /// `b`, through an untestable form (`ByRef`, `Fn`, or Rust-backed
    /// `Abstract`) where `b` does not hold `a`.
    pub(super) fn leaks_form(&self, env: &Env, a: &Type, b: &Type) -> bool {
        if !self.has_untestable_form(env, b) {
            return false;
        }
        fn go(
            s: &Solving,
            env: &Env,
            a: &Type,
            b: &Type,
            seen: &mut Vec<(Type, Type)>,
            seen_nodes: &mut AHashMap<(usize, usize), (Type, Type)>,
            seen_tvars: &mut SmallVec<[(usize, bool); 4]>,
        ) -> bool {
            let (sa, sb) = (plain(shallow(a)), plain(shallow(b)));
            if strictly_identical(&sa, &sb) {
                return false;
            }
            if matches!(sa, Type::Ref(_)) || matches!(sb, Type::Ref(_)) {
                if seen.iter().any(|(x, y)| {
                    strictly_identical(x, &sa) && strictly_identical(y, &sb)
                }) {
                    return false;
                }
                seen.push((sa.clone(), sb.clone()));
            } else if let (Some(ka), Some(kb)) = (node_addr(&sa), node_addr(&sb))
                && seen_nodes.insert((ka, kb), (sa.clone(), sb.clone())).is_some()
            {
                return false;
            }
            let (a, b) = (plain(s.expand(env, &sa)), plain(s.expand(env, &sb)));
            ensure_sufficient(|| match (&a, &b) {
                _ if strictly_identical(&a, &b) => false,
                (Type::Bottom, _) | (_, Type::Any) => false,
                (Type::Any, _) => s.has_untestable_form(env, &b),
                (Type::TVar(v), _) => {
                    let key = (v.cell_addr(), false);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .collect();
                    let leaked = match bounds.is_empty() {
                        true => s.has_untestable_form(env, &b),
                        false => bounds
                            .iter()
                            .any(|t| go(s, env, t, &b, seen, seen_nodes, seen_tvars)),
                    };
                    seen_tvars.pop();
                    leaked
                }
                (_, Type::TVar(v)) => {
                    let key = (v.cell_addr(), true);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .collect();
                    let leaked = !bounds.is_empty()
                        && bounds
                            .iter()
                            .any(|t| go(s, env, &a, t, seen, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                (Type::Set(ms), _) => {
                    ms.iter().any(|m| go(s, env, m, &b, seen, seen_nodes, seen_tvars))
                }
                (_, Type::Set(ms)) => {
                    ms.iter().any(|m| go(s, env, &a, m, seen, seen_nodes, seen_tvars))
                        && !holds::holds(env, &unsplit(&b), &unsplit(&a)).unwrap_or(false)
                }
                (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) => {
                    !holds::holds(env, &unsplit(&b), &unsplit(&a)).unwrap_or(false)
                }
                (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                    if x == y && env.abstract_reps.get(x).is_none() =>
                {
                    !holds::holds(env, &unsplit(&b), &unsplit(&a)).unwrap_or(false)
                }
                (p, Type::Error(e)) if has(p, Typ::Error) => {
                    s.has_untestable_form(env, e)
                }
                (p, Type::Array(e)) if has(p, Typ::Array) => {
                    s.has_untestable_form(env, e)
                }
                (p, Type::Map(m)) if has(p, Typ::Map) => {
                    s.has_untestable_form(env, &m.key)
                        || s.has_untestable_form(env, &m.value)
                }
                (Type::Array(x), Type::Array(y))
                | (Type::List(x), Type::List(y))
                | (Type::Error(x), Type::Error(y)) => {
                    go(s, env, x, y, seen, seen_nodes, seen_tvars)
                }
                (Type::Map(x), Type::Map(y)) => {
                    go(s, env, &x.key, &y.key, seen, seen_nodes, seen_tvars)
                        || go(s, env, &x.value, &y.value, seen, seen_nodes, seen_tvars)
                }
                (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                    xs.iter()
                        .zip(ys.iter())
                        .all(|(x, y)| unsplit(y).may_pass_test(env, &unsplit(x)))
                        && xs
                            .iter()
                            .zip(ys.iter())
                            .any(|(x, y)| go(s, env, x, y, seen, seen_nodes, seen_tvars))
                }
                (Type::Variant(_, xs, _), Type::Variant(_, ys, _)) if alike(&a, &b) => {
                    xs.iter()
                        .zip(ys.iter())
                        .all(|(x, y)| unsplit(y).may_pass_test(env, &unsplit(x)))
                        && xs
                            .iter()
                            .zip(ys.iter())
                            .any(|(x, y)| go(s, env, x, y, seen, seen_nodes, seen_tvars))
                }
                (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => {
                    xs.iter()
                        .zip(ys.iter())
                        .all(|(x, y)| unsplit(&y.1).may_pass_test(env, &unsplit(&x.1)))
                        && xs.iter().zip(ys.iter()).any(|(x, y)| {
                            go(s, env, &x.1, &y.1, seen, seen_nodes, seen_tvars)
                        })
                }
                (Type::App(_, x), Type::App(_, y)) => {
                    go(s, env, x, y, seen, seen_nodes, seen_tvars)
                }
                (Type::App(_, x), t) => {
                    Type::app_split(t, env).ok().flatten().is_some_and(|(_, elem)| {
                        go(s, env, x, &elem, seen, seen_nodes, seen_tvars)
                    })
                }
                (t, Type::App(_, y)) => {
                    Type::app_split(t, env).ok().flatten().is_some_and(|(_, elem)| {
                        go(s, env, &elem, y, seen, seen_nodes, seen_tvars)
                    })
                }
                _ => false,
            })
        }
        let mut seen: LPooled<Vec<(Type, Type)>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashMap<(usize, usize), (Type, Type)>> =
            LPooled::take();
        let mut seen_tvars = SmallVec::new();
        go(self, env, a, b, &mut seen, &mut seen_nodes, &mut seen_tvars)
    }

    /// The walk `f` of `a` and `b`, once for a pair holding a typedef's
    /// name ([`Walks`]).
    fn paired(
        &self,
        env: &Env,
        walk: Walk,
        a: &Type,
        b: &Type,
        mut f: impl FnMut() -> Type,
    ) -> Type {
        struct WalkDepth<'a>(&'a std::cell::RefCell<Walks>);
        impl Drop for WalkDepth<'_> {
            fn drop(&mut self) {
                let mut w = self.0.borrow_mut();
                w.depth -= 1;
                if w.depth == 0 {
                    w.node_memo.clear();
                    w.node_keep.clear();
                }
            }
        }
        self.walks.borrow_mut().depth += 1;
        let _depth = WalkDepth(&self.walks);
        // names recur out of step, so a pair with one name is a pair
        let (sa, sb) = (shallow(a), shallow(b));
        if !((matches!(sa, Type::Ref(_)) || matches!(sb, Type::Ref(_)))
            && !strictly_identical(&sa, &sb))
        {
            let key_of = |t: &Type| match t {
                Type::Any => Some(0usize),
                _ => node_addr(t),
            };
            let key = key_of(&sa).zip(key_of(&sb)).map(|(ka, kb)| (walk, ka, kb));
            let can_memo = {
                let w = self.walks.borrow();
                let ok = w.open.is_empty() && w.bounds_of.is_empty();
                if ok
                    && let Some(k) = key
                    && let Some(hit) = w.node_memo.get(&k)
                {
                    return hit.clone();
                }
                ok
            };
            let out = f();
            if can_memo && let Some(k) = key {
                let mut w = self.walks.borrow_mut();
                if w.open.is_empty() && w.bounds_of.is_empty() {
                    w.node_keep.push((sa, sb));
                    w.node_memo.insert(k, out.clone());
                }
            }
            return out;
        }
        let (a, b) = (sa, sb);
        let same = |w: Walk, x: &Type, y: &Type| {
            w == walk && strictly_identical(x, &a) && strictly_identical(y, &b)
        };
        // every value the pair could give, by name
        let all = || match walk {
            Walk::Both(true) if !self.leaks_form(env, &a, &b) => b.clone(),
            Walk::Less(_) | Walk::Both(_) => a.clone(),
        };
        let before = {
            let mut walks = self.walks.borrow_mut();
            let whole = walks.whole[walk.kind()];
            if let Some(p) = walks.open.iter_mut().find(|p| same(p.0, &p.1, &p.2)) {
                p.3 = true;
                walks.rested += 1;
                drop(walks);
                return match whole {
                    false => Type::Bottom,
                    true => all(),
                };
            }
            if let Some(d) = walks.done.iter().find(|d| same(d.0, &d.1, &d.2)) {
                let (left, rests) = (d.3.clone(), d.4);
                walks.rested += rests as usize;
                return left;
            }
            walks.open.push((walk, a.clone(), b.clone(), false));
            walks.rested
        };
        let mut left = f();
        loop {
            let mut walks = self.walks.borrow_mut();
            let met = walks.open.pop().is_some_and(|p| p.3);
            let rests = walks.rested != before;
            let kind = walk.kind();
            walks.wrong[kind] |= met && !walks.whole[kind] && !nothing(&left);
            if !walks.open.is_empty() {
                drop(walks);
                let left = match rests && !nothing(&left) {
                    true => all(),
                    false => left,
                };
                self.walks.borrow_mut().done.push((
                    walk,
                    a.clone(),
                    b.clone(),
                    left.clone(),
                    rests,
                ));
                return left;
            }
            walks.done.clear();
            let wrong = std::mem::take(&mut walks.wrong);
            if wrong == [false; 2] {
                walks.whole = [false; 2];
                return left;
            }
            for (whole, wrong) in walks.whole.iter_mut().zip(wrong) {
                *whole |= wrong
            }
            walks.open.push((walk, a.clone(), b.clone(), false));
            drop(walks);
            left = f()
        }
    }

    fn both_any_test(&self, env: &Env, t: &Type) -> Type {
        fn go(
            s: &Solving,
            env: &Env,
            t: &Type,
            memo: &mut AHashMap<usize, Type>,
            keep: &mut Vec<Type>,
        ) -> Type {
            let head = plain(shallow(t));
            if matches!(head, Type::Ref(_)) {
                return s.paired(env, Walk::Both(true), &Type::Any, &head, || {
                    go(s, env, &s.expand(env, &head), memo, keep)
                });
            }
            let t = plain(s.expand(env, &head));
            let addr = node_addr(&t);
            let can_memo = s.walks.borrow().open.is_empty();
            if can_memo
                && let Some(a) = addr
                && let Some(cached) = memo.get(&a)
            {
                return cached.clone();
            }
            let out = ensure_sufficient(|| match &t {
                Type::ByRef(..) => Type::ByRef(Mutability::Shared, Gc::new(Type::Any)),
                Type::Fn(_) => Type::Any,
                Type::Abstract { id, params }
                    if !params.is_empty() && !env.abstract_reps.contains_key(id) =>
                {
                    Type::Any
                }
                Type::Set(ms) => union_of(ms.iter().map(|m| go(s, env, m, memo, keep))),
                Type::Array(e) => Type::Array(Gc::new(go(s, env, e, memo, keep))),
                Type::List(e) => Type::List(Gc::new(go(s, env, e, memo, keep))),
                Type::Error(e) => match go(s, env, e, memo, keep) {
                    r if nothing(&r) => Type::Bottom,
                    r => Type::Error(Gc::new(r)),
                },
                Type::Map(m) => Type::map(
                    go(s, env, &m.key, memo, keep),
                    go(s, env, &m.value, memo, keep),
                ),
                Type::Tuple(ys) => {
                    let ts: SmallVec<[Type; 4]> =
                        ys.iter().map(|y| go(s, env, y, memo, keep)).collect();
                    match ts.iter().any(nothing) {
                        true => Type::Bottom,
                        false => Type::Tuple(GcSlice::from_iter(ts)),
                    }
                }
                Type::Variant(name, ys, at) => {
                    let ts: SmallVec<[Type; 4]> =
                        ys.iter().map(|y| go(s, env, y, memo, keep)).collect();
                    match ts.iter().any(nothing) {
                        true => Type::Bottom,
                        false => Type::Variant(name.clone(), GcSlice::from_iter(ts), *at),
                    }
                }
                Type::Struct(ys) => {
                    let fs: SmallVec<[(ArcStr, Type, WrittenAt); 4]> = ys
                        .iter()
                        .map(|y| (y.0.clone(), go(s, env, &y.1, memo, keep), y.2))
                        .collect();
                    match fs.iter().any(|(_, t, _)| nothing(t)) {
                        true => Type::Bottom,
                        false => Type::Struct(GcSlice::from_iter(fs)),
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(s, env, &filled, memo, keep),
                    None => {
                        let nc = go(s, env, c, memo, keep);
                        let nx = go(s, env, x, memo, keep);
                        if nothing(&nc) || nothing(&nx) {
                            Type::Bottom
                        } else {
                            Type::App(Gc::new(nc), Gc::new(nx))
                        }
                    }
                },
                Type::TVar(v) => {
                    let r = s.both(env, true, &Type::Any, &s.bound_of(env, v));
                    let errors = Type::Primitive(Typ::Error.into());
                    match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                        true => s.less(env, false, &r, &errors),
                        false => r,
                    }
                }
                _ => t.clone(),
            });
            if can_memo && let Some(a) = addr {
                keep.push(t);
                memo.insert(a, out.clone());
            }
            out
        }
        let mut memo: LPooled<AHashMap<usize, Type>> = LPooled::take();
        let mut keep: LPooled<Vec<Type>> = LPooled::take();
        go(self, env, t, &mut memo, &mut keep)
    }

    fn both_elems(
        &self,
        env: &Env,
        test: bool,
        array: &Type,
        n: usize,
        tuples: &Type,
        b: &Type,
        wrap: impl Fn(&Type, Type) -> Type,
    ) -> Type {
        let is_list = matches!(array, Type::List(_));
        fn elem_of(s: &Type, is_list: bool) -> Option<&Type> {
            match (s, is_list) {
                (Type::Array(e), false) | (Type::List(e), true) => Some(e),
                _ => None,
            }
        }
        let whole_kind =
            |s: &Type| matches!(s, Type::Any) || (!is_list && has(s, Typ::Array));
        let hit = self.both(env, test, array, b);
        let one = |s: &Type| {
            if let Some(e) = elem_of(s, is_list) {
                let each = Type::Tuple(GcSlice::from_iter((0..n).map(|_| e.clone())));
                wrap(s, self.both(env, test, tuples, &each))
            } else if whole_kind(s) {
                wrap(array, tuples.clone())
            } else {
                Type::Bottom
            }
        };
        match &hit {
            t if nothing(t) => Type::Bottom,
            Type::Set(ms) => union_of(ms.iter().map(one)),
            s => one(s),
        }
    }

    fn less_elems(
        &self,
        env: &Env,
        test: bool,
        array: &Type,
        n: usize,
        tuples: Type,
        b: &Type,
        wrap: impl Fn(&Type, Type) -> Type,
    ) -> Type {
        let is_list = matches!(array, Type::List(_));
        fn elem_of(s: &Type, is_list: bool) -> Option<&Type> {
            match (s, is_list) {
                (Type::Array(e), false) | (Type::List(e), true) => Some(e),
                _ => None,
            }
        }
        let whole_kind =
            |s: &Type| matches!(s, Type::Any) || (!is_list && has(s, Typ::Array));
        let missed = self.less(env, test, array, b);
        if nothing(&missed) {
            return Type::Bottom;
        }
        let hit = self.both(env, test, array, b);
        let mut rem = tuples;
        let mut sub = |s: &Type| {
            if let Some(e) = elem_of(s, is_list) {
                let each = Type::Tuple(GcSlice::from_iter((0..n).map(|_| e.clone())));
                rem = self.less(env, test, &rem, &each);
            } else if whole_kind(s) {
                rem = Type::Bottom;
            }
        };
        match &hit {
            t if nothing(t) => (),
            Type::Set(ms) => ms.iter().for_each(&mut sub),
            s => sub(s),
        }
        wrap(array, rem)
    }

    fn both_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let a_exp = self.expand(env, a);
        if let Some((taken, from, inner)) = lengths(&a_exp) {
            let wrap = |s: &Type| match s {
                Type::Array(_) | Type::List(_) => left(s, taken, from),
                _ => s.clone(),
            };
            return match &self.both(env, test, &inner, b) {
                t if nothing(t) => Type::Bottom,
                Type::Set(ms) => union_of(ms.iter().map(wrap)),
                s => wrap(s),
            };
        }
        if let Some((array, n, tuples)) = elems_left(&a_exp) {
            return self
                .both_elems(env, test, &array, n, &tuples, b, |s, t| elems(s, n, t));
        }
        if let Some((array, taken, from, p, s, tuples)) = elems_open_left(&a_exp) {
            return self.both_elems(env, test, &array, p + s, &tuples, b, |arr, t| {
                elems_open(arr, taken, from, p, s, t)
            });
        }
        if let Some((whole, payload)) = payload_left(&a_exp) {
            let wrap = |s: &Type| match s {
                Type::Abstract { id, params } => {
                    let p = match rep(env, id, params) {
                        Some(r) => self.both(env, test, &payload, &split(&r)),
                        None => payload.clone(),
                    };
                    if nothing(&p) {
                        Type::Bottom
                    } else {
                        tag(&ArcStr::from(PAYLOAD), [s.clone(), p])
                    }
                }
                _ => s.clone(),
            };
            return match &self.both(env, test, &whole, b) {
                t if nothing(t) => Type::Bottom,
                Type::Set(ms) => union_of(ms.iter().map(wrap)),
                s => wrap(s),
            };
        }
        if let Some((var, inner)) = within_left(&a_exp) {
            let r = self.both(env, test, &inner, b);
            if nothing(&r) {
                return Type::Bottom;
            }
            let keeps_var = matches!(plain(self.expand(env, b)), Type::Any)
                || matches!(&var, Type::TVar(v) if test
                    && v.is_rigid()
                    && nothing(&self.less(env, true, &self.bound_of(env, v), b)));
            return match keeps_var {
                true => tag(&ArcStr::from(WITHIN), [var, r]),
                false => r,
            };
        }
        let (a, b) = (plain(a_exp), plain(self.expand(env, b)));
        let each = |xs: &[Type], ys: &[Type]| -> Option<GcSlice<Type>> {
            let ts: SmallVec<[Type; 4]> =
                xs.iter().zip(ys).map(|(x, y)| self.both(env, test, x, y)).collect();
            (!ts.iter().any(nothing)).then(|| GcSlice::from_iter(ts))
        };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => a,
            (t, Type::Any) => t.clone(),
            (Type::Any, t) if !test || !self.has_untestable_form(env, t) => t.clone(),
            (Type::Any, t) => self.both_any_test(env, t),
            // what passes a test holding a declared variable's whole bound
            // is the variable
            (Type::TVar(v), t)
                if test
                    && v.is_rigid()
                    && nothing(&self.less(env, true, &self.bound_of(env, v), t)) =>
            {
                a.clone()
            }
            (Type::TVar(v), t) => {
                let r = self.both(env, test, &self.bound_of(env, v), t);
                // a variable that holds no error has none in common with
                // anything
                let errors = Type::Primitive(Typ::Error.into());
                match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }
            (t, Type::TVar(v)) => {
                let r = self.both(env, test, t, &self.bound_of(env, v));
                let errors = Type::Primitive(Typ::Error.into());
                match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }
            (Type::Set(ms), t) => union_of(ms.iter().map(|m| self.both(env, test, m, t))),
            (t, Type::Set(ms)) => union_of(ms.iter().map(|m| self.both(env, test, t, m))),
            // a test tells a reference or a function from what is none,
            // and an abstract type made outside Graphix by its name: the
            // value keeps the type it had
            (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) if test => a,
            (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                if test && x == y && env.abstract_reps.get(x).is_none() =>
            {
                a
            }
            (Type::Primitive(p), Type::Primitive(q)) if p.intersects(*q) => {
                Type::Primitive(*p & *q)
            }
            (Type::Error(_), p) if has(p, Typ::Error) => a,
            (p, Type::Error(e)) if has(p, Typ::Error) => match test {
                true => match self.both(env, true, &Type::Any, e) {
                    r if nothing(&r) => Type::Bottom,
                    r => Type::Error(Gc::new(r)),
                },
                false => b,
            },
            (Type::Array(_), p) if has(p, Typ::Array) => a,
            (p, Type::Array(e)) if has(p, Typ::Array) => match test {
                true => Type::Array(Gc::new(self.both(env, true, &Type::Any, e))),
                false => b,
            },
            (Type::Array(x), Type::Array(y)) => {
                Type::Array(Gc::new(self.both(env, test, x, y)))
            }
            (Type::List(x), Type::List(y)) => {
                Type::List(Gc::new(self.both(env, test, x, y)))
            }
            (Type::Map(_), p) if has(p, Typ::Map) => a,
            (p, Type::Map(m)) if has(p, Typ::Map) => match test {
                true => Type::map(
                    self.both(env, true, &Type::Any, &m.key),
                    self.both(env, true, &Type::Any, &m.value),
                ),
                false => b,
            },
            // an empty map is a value of any two map types
            (Type::Map(x), Type::Map(y)) => Type::map(
                self.both(env, test, &x.key, &y.key),
                self.both(env, test, &x.value, &y.value),
            ),
            (Type::Error(x), Type::Error(y)) => match self.both(env, test, x, y) {
                t if nothing(&t) => Type::Bottom,
                t => Type::Error(Gc::new(t)),
            },
            (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                each(xs, ys).map(Type::Tuple).unwrap_or(Type::Bottom)
            }
            (Type::Variant(name, xs, at), Type::Variant(..)) if alike(&a, &b) => {
                let Type::Variant(_, ys, _) = &b else { unreachable!() };
                each(xs, ys)
                    .map(|ts| Type::Variant(name.clone(), ts, *at))
                    .unwrap_or(Type::Bottom)
            }
            (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => {
                let fs: SmallVec<[(ArcStr, Type, WrittenAt); 4]> = xs
                    .iter()
                    .zip(ys.iter())
                    .map(|(x, y)| (x.0.clone(), self.both(env, test, &x.1, &y.1), x.2))
                    .collect();
                match fs.iter().any(|(_, t, _)| nothing(t)) {
                    true => Type::Bottom,
                    false => Type::Struct(GcSlice::from_iter(fs)),
                }
            }
            // a value of an abstract type passes a test of it where its
            // parameters are the test's; one over a variable may
            (
                Type::Abstract { id: x, params: ps },
                Type::Abstract { id: y, params: qs },
            ) if test && x == y => match same_params(env, x, ps, qs) {
                Some(true) => a,
                Some(false) => Type::Bottom,
                None => b,
            },
            (Type::App(c, x), Type::App(_, y)) => {
                Type::App(c.clone(), Gc::new(self.both(env, test, x, y)))
            }
            (Type::App(c, x), t) => {
                if test
                    && let Type::TVar(cv) = &**c
                    && cv.is_rigid()
                    && !cv.cell_above().iter().any(|b| {
                        matches!(b, Type::Ref(tr) if env
                            .trait_of_ref(tr)
                            .and_then(|id| env.trait_def(id))
                            .is_some_and(|td| td.sealed))
                    })
                {
                    return self.both(env, true, &Type::Any, t);
                }
                if has(t, Typ::Array) || has(t, Typ::Map) {
                    t.clone()
                } else if test && let Type::Map(m) = t {
                    Type::map(
                        self.both(env, true, &Type::Any, &m.key),
                        self.both(env, true, x, &m.value),
                    )
                } else if let Ok(Some((ctor, elem))) = Type::app_split(t, env) {
                    let e = self.both(env, test, x, &elem);
                    match &ctor {
                        Type::Abstract { .. } if nothing(&e) => Type::Bottom,
                        _ => ctor.fill_hole(&e).unwrap_or(Type::Bottom),
                    }
                } else {
                    Type::Bottom
                }
            }
            (t, Type::App(_, x)) => {
                if has(t, Typ::Array) || has(t, Typ::Map) {
                    t.clone()
                } else if let Ok(Some((ctor, elem))) = Type::app_split(t, env) {
                    let e = self.both(env, test, &elem, x);
                    match &ctor {
                        Type::Abstract { .. } if nothing(&e) => Type::Bottom,
                        _ => ctor.fill_hole(&e).unwrap_or(Type::Bottom),
                    }
                } else {
                    Type::Bottom
                }
            }
            _ => Type::Bottom,
        }
    }

    /// What of `t` passes the type test `test` (`passes`), or fails it. A
    /// part of `t` the arms before left as a marker (arrays of some lengths,
    /// what is left of a payload) is narrowed inside its marker so subsequent
    /// arms see both the narrowed type and the remaining length/payload/element
    /// constraints.
    pub(super) fn by_test(&self, env: &Env, t: &Type, test: &Type, passes: bool) -> Type {
        match passes {
            true => self.both(env, true, t, test),
            false => self.less(env, true, t, test),
        }
    }

    /// The values of `a` not in `b`; where `b` is a `test`, those that do
    /// not pass it.
    pub(in crate::typ::bounds) fn less(
        &self,
        env: &Env,
        test: bool,
        a: &Type,
        b: &Type,
    ) -> Type {
        self.paired(env, Walk::Less(test), a, b, || {
            ensure_sufficient(|| self.less_in(env, test, a, b))
        })
    }

    fn less_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let a_exp = self.expand(env, a);
        if let Some((taken, from, inner)) = lengths(&a_exp) {
            let wrap = |s: &Type| match s {
                Type::Array(_) | Type::List(_) => left(s, taken, from),
                _ => s.clone(),
            };
            return match &self.less(env, test, &inner, b) {
                t if nothing(t) => Type::Bottom,
                Type::Set(ms) => union_of(ms.iter().map(wrap)),
                s => wrap(s),
            };
        }
        if let Some((array, n, tuples)) = elems_left(&a_exp) {
            return self
                .less_elems(env, test, &array, n, tuples, b, |s, t| elems(s, n, t));
        }
        if let Some((array, taken, from, p, s, tuples)) = elems_open_left(&a_exp) {
            let min_len = p + s;
            let missed = self.less(env, test, &array, b);
            if nothing(&missed) {
                return Type::Bottom;
            }
            let has_longer = from > min_len.saturating_add(1)
                && !(from <= 64 && ((min_len + 1)..from).all(|k| taken >> k & 1 == 1));
            if !has_longer {
                return self.less_elems(
                    env,
                    test,
                    &array,
                    min_len,
                    tuples,
                    b,
                    |arr, t| elems_open(arr, taken, from, p, s, t),
                );
            }
            let has_min = min_len < 64 && (taken >> min_len) & 1 == 0;
            if !has_min {
                return elems_open(&array, taken, from, p, s, tuples);
            }
            let rem_min = self.less_elems(
                env,
                test,
                &array,
                min_len,
                tuples.clone(),
                b,
                |arr, t| elems(arr, min_len, t),
            );
            if let Some((_, _, rem_tuples)) = elems_left(&rem_min)
                && strictly_identical(&rem_tuples, &tuples)
            {
                return elems_open(&array, taken, from, p, s, tuples);
            }
            return union_of([
                rem_min,
                elems_open(&array, taken | (1u64 << min_len), from, p, s, tuples),
            ]);
        }
        if let Some((whole, payload)) = payload_left(&a_exp) {
            let wrap = |s: &Type| match s {
                Type::Abstract { id, params } => {
                    let p = match rep(env, id, params) {
                        Some(r) => self.both(env, test, &payload, &split(&r)),
                        None => payload.clone(),
                    };
                    if nothing(&p) {
                        Type::Bottom
                    } else {
                        tag(&ArcStr::from(PAYLOAD), [s.clone(), p])
                    }
                }
                _ => s.clone(),
            };
            return match &self.less(env, test, &whole, b) {
                t if nothing(t) => Type::Bottom,
                Type::Set(ms) => union_of(ms.iter().map(wrap)),
                s => wrap(s),
            };
        }
        if let Some((var, inner)) = within_left(&a_exp) {
            let r = self.less(env, test, &inner, b);
            return if nothing(&r) {
                Type::Bottom
            } else {
                tag(&ArcStr::from(WITHIN), [var, r])
            };
        }
        let (a, b) = (plain(a_exp), plain(self.expand(env, b)));
        // a product less a product: the products that differ from it in a
        // first component
        let product = |xs: &[Type], ys: &[Type], wrap: &dyn Fn(GcSlice<Type>) -> Type| {
            let mut out: SmallVec<[Type; 4]> = SmallVec::new();
            for i in 0..xs.len() {
                let left = self.less(env, test, &xs[i], &ys[i]);
                if !nothing(&left) {
                    let mut ts: SmallVec<[Type; 4]> = xs[..i]
                        .iter()
                        .zip(ys)
                        .map(|(x, y)| self.both(env, test, x, y))
                        .collect();
                    ts.push(left);
                    ts.extend(xs[i + 1..].iter().cloned());
                    if !ts.iter().any(nothing) {
                        out.push(wrap(GcSlice::from_iter(ts)))
                    }
                }
            }
            union_of(out)
        };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => Type::Bottom,
            (_, Type::Any) | (Type::Bottom, _) => Type::Bottom,
            (Type::TVar(v), _) => {
                let bound = self.bound_of(env, v);
                let no_error = v.cell_above().contains(&Type::Bound(Bound::NoError));
                let errors = Type::Primitive(Typ::Error.into());
                let b_is_error = nothing(&self.less(env, false, &b, &errors));
                if (no_error && b_is_error) || nothing(&self.both(env, test, &bound, &b))
                {
                    return a.clone();
                }
                let rem = self.less(env, test, &bound, &b);
                let rem = match no_error {
                    true => self.less(env, false, &rem, &errors),
                    false => rem,
                };
                if nothing(&rem) {
                    Type::Bottom
                } else if v.is_rigid() && strictly_identical(&rem, &bound) {
                    a.clone()
                } else {
                    rem
                }
            }
            (Type::Set(ms), _) => {
                union_of(ms.iter().map(|m| self.less(env, test, m, &b)))
            }
            (_, Type::Set(ms)) => {
                ms.iter().fold(a.clone(), |a, m| self.less(env, test, &a, m))
            }
            (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) if test => {
                Type::Bottom
            }
            (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                if test && x == y && env.abstract_reps.get(x).is_none() =>
            {
                Type::Bottom
            }
            (Type::Primitive(p), Type::Primitive(q)) => match *p & !*q {
                left if left.is_empty() => Type::Bottom,
                left => Type::Primitive(left),
            },
            (Type::Error(_), p) if has(p, Typ::Error) => Type::Bottom,
            (Type::Array(_), p) if has(p, Typ::Array) => Type::Bottom,
            (Type::Map(_), p) if has(p, Typ::Map) => Type::Bottom,
            (Type::Array(x), Type::Array(y)) | (Type::List(x), Type::List(y))
                if nothing(&self.less(env, test, x, y)) =>
            {
                Type::Bottom
            }
            (Type::Map(x), Type::Map(y))
                if nothing(&self.expand(env, &x.key))
                    || nothing(&self.expand(env, &x.value))
                    || (nothing(&self.less(env, test, &x.key, &y.key))
                        && nothing(&self.less(env, test, &x.value, &y.value))) =>
            {
                Type::Bottom
            }
            (
                Type::Abstract { id: x, params: ps },
                Type::Abstract { id: y, params: qs },
            ) if test && x == y && same_params(env, x, ps, qs) == Some(true) => {
                Type::Bottom
            }
            // an error holds one value: what is left of it is an error
            // of what is left of that
            (Type::Error(x), Type::Error(y)) => match self.less(env, test, x, y) {
                left if nothing(&left) => Type::Bottom,
                left => Type::Error(Gc::new(left)),
            },
            (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                product(xs, ys, &Type::Tuple)
            }
            (Type::Variant(name, xs, at), Type::Variant(..)) if alike(&a, &b) => {
                let Type::Variant(_, ys, _) = &b else { unreachable!() };
                product(xs, ys, &|ts| Type::Variant(name.clone(), ts, *at))
            }
            (Type::Struct(fs), Type::Struct(gs)) if alike(&a, &b) => {
                let (xs, ys): (SmallVec<[Type; 4]>, SmallVec<[Type; 4]>) = fs
                    .iter()
                    .zip(gs.iter())
                    .map(|(x, y)| (x.1.clone(), y.1.clone()))
                    .unzip();
                product(&xs, &ys, &|ts| {
                    let fields = fs.iter().zip(ts.iter());
                    Type::Struct(GcSlice::from_iter(
                        fields.map(|(f, t)| (f.0.clone(), t.clone(), f.2)),
                    ))
                })
            }
            _ => a,
        }
    }
}
