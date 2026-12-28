//! Narrowing. A select is one use of its scrutinee: each decided type that
//! reaches the scrutinee is passed down the arms, each arm keeps the part
//! its pattern admits and binds its names to that part, and what the last
//! arm leaves must be nothing. A pattern tests only what is written in it,
//! and a test admits what the run time cannot tell from it.

mod narrow;
mod rem;
mod route;
#[cfg(test)]
mod test;

pub(super) use narrow::Walks;

use super::{Solving, deep, placed, rep, union_of};
use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::{At, Expr, WrittenAt},
    stack::ensure_sufficient,
    typ::{AbstractId, PinnedNodeMap, TVar, Type, setops::strictly_identical},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use rem::Rem;
use route::Reach;
use smallvec::SmallVec;
use triomphe::Arc;

#[derive(Clone, Debug)]
pub enum Pat<V = TVar> {
    /// Admits everything; binds it where named.
    Any(Option<V>),
    /// A boolean literal (`true` or `false`), optionally binding the whole (`x@ true`).
    Bool(Option<V>, bool),
    /// A run-time type test, then a structure.
    Test(Type, Box<Pat<V>>),
    /// A literal of a primitive type: `whole` where the literal is every
    /// value of the type (`null`).
    // CR claude for claude: [structure/low] The compiler never builds this shape, nor
    // `Elems` with `open: Some(_)`: `StructPatternNode::by_bounds` makes literals
    // `LitVal` or `Bool`, and open slices `ElemsPrefix` or `ElemsSuffix`. Only unit
    // tests and the graphix-bounds-spike mirror construct the two, yet every walk over
    // `Pat`, `covers`, `CoverIndex`, `SliceSide::Open`, the routing, the readoff and
    // the image codec handle them. The tests that use `open: Some(None)` as their open
    // ladder run a path no program takes; the real prefix and suffix comparison has its
    // own table in select/test.rs. Delete `Lit`, `open` and `SliceSide::Open`, and have
    // the tests and the mirror build the shapes the compiler does (the prototype's own
    // `Lit` must then carry the literal's value). Found by reading; not run.
    // (x-typecheck-patterns-05)
    Lit(Type, bool),
    /// A literal carrying its exact value so duplicate literals are detected
    /// structurally; `Value::Null` is whole for `null`.
    LitVal(Type, Value),
    Tuple(Option<V>, Vec<Pat<V>>),
    Variant(Option<V>, ArcStr, Vec<Pat<V>>),
    /// The named fields; `exhaustive` where the pattern names every field.
    Struct(Option<V>, Vec<(ArcStr, Pat<V>)>, bool),
    /// An array or list by its elements: the whole, the elements written,
    /// and the name of the run the pattern leaves open, if it leaves one.
    Elems {
        all: Option<V>,
        list: bool,
        elems: Vec<Pat<V>>,
        open: Option<Option<V>>,
    },
    /// An array or list by a prefix of its elements and an open tail.
    ElemsPrefix {
        all: Option<V>,
        list: bool,
        elems: Vec<Pat<V>>,
        tail: Option<V>,
    },
    /// An array or list by an open head and a suffix of its elements.
    ElemsSuffix {
        all: Option<V>,
        list: bool,
        head: Option<V>,
        elems: Vec<Pat<V>>,
    },
    Or(Vec<Pat<V>>),
    /// An abstract type's constructor around what it holds.
    Abs(Option<V>, AbstractId, Box<Pat<V>>),
    /// A pattern, and a cell that takes the whole of what it admits.
    Whole(V, Box<Pat<V>>),
}

impl<V> Drop for Pat<V> {
    fn drop(&mut self) {
        if matches!(
            self,
            Pat::Any(_) | Pat::Bool(_, _) | Pat::Lit(_, _) | Pat::LitVal(_, _)
        ) {
            return;
        }
        let mut stack: SmallVec<[Pat<V>; 8]> = SmallVec::new();
        let push_children = |p: &mut Pat<V>, stack: &mut SmallVec<[Pat<V>; 8]>| match p {
            Pat::Any(_) | Pat::Bool(_, _) | Pat::Lit(_, _) | Pat::LitVal(_, _) => {}
            Pat::Test(_, sub) | Pat::Abs(_, _, sub) | Pat::Whole(_, sub) => {
                stack.push(std::mem::replace(&mut **sub, Pat::Any(None)));
            }
            Pat::Tuple(_, ps)
            | Pat::Variant(_, _, ps)
            | Pat::Elems { elems: ps, .. }
            | Pat::ElemsPrefix { elems: ps, .. }
            | Pat::ElemsSuffix { elems: ps, .. }
            | Pat::Or(ps) => {
                stack.extend(ps.drain(..));
            }
            Pat::Struct(_, fields, _) => {
                stack.extend(fields.drain(..).map(|(_, sub)| sub));
            }
        };
        push_children(self, &mut stack);
        while let Some(mut cur) = stack.pop() {
            push_children(&mut cur, &mut stack);
        }
    }
}

impl<V> Pat<V> {
    pub(crate) fn map_vars<C, U>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Type,
        fv: &mut impl FnMut(&mut C, &V) -> U,
    ) -> Pat<U> {
        ensure_sufficient(|| {
            macro_rules! named {
                ($v:expr) => {
                    $v.as_ref().map(|x| fv(cx, x))
                };
            }
            macro_rules! all {
                ($ps:expr) => {
                    $ps.iter().map(|p| p.map_vars(cx, ft, fv)).collect()
                };
            }
            match self {
                Pat::Any(v) => Pat::Any(named!(v)),
                Pat::Bool(v, b) => Pat::Bool(named!(v), *b),
                Pat::Test(t, p) => {
                    let t = ft(cx, t);
                    Pat::Test(t, Box::new(p.map_vars(cx, ft, fv)))
                }
                Pat::Lit(t, whole) => Pat::Lit(ft(cx, t), *whole),
                Pat::LitVal(t, v) => Pat::LitVal(ft(cx, t), v.clone()),
                Pat::Tuple(v, ps) => {
                    let v = named!(v);
                    Pat::Tuple(v, all!(ps))
                }
                Pat::Variant(v, tag, ps) => {
                    let v = named!(v);
                    Pat::Variant(v, tag.clone(), all!(ps))
                }
                Pat::Struct(v, fs, exhaustive) => {
                    let v = named!(v);
                    let fs = fs
                        .iter()
                        .map(|(n, p)| (n.clone(), p.map_vars(cx, ft, fv)))
                        .collect();
                    Pat::Struct(v, fs, *exhaustive)
                }
                Pat::Elems { all: v, list, elems, open } => {
                    let v = named!(v);
                    let elems = all!(elems);
                    let open = open.as_ref().map(|o| named!(o));
                    Pat::Elems { all: v, list: *list, elems, open }
                }
                Pat::ElemsPrefix { all: v, list, elems, tail } => {
                    let v = named!(v);
                    let elems = all!(elems);
                    let tail = named!(tail);
                    Pat::ElemsPrefix { all: v, list: *list, elems, tail }
                }
                Pat::ElemsSuffix { all: v, list, head, elems } => {
                    let v = named!(v);
                    let head = named!(head);
                    let elems = all!(elems);
                    Pat::ElemsSuffix { all: v, list: *list, head, elems }
                }
                Pat::Or(ps) => Pat::Or(all!(ps)),
                Pat::Abs(v, id, p) => {
                    let v = named!(v);
                    Pat::Abs(v, *id, Box::new(p.map_vars(cx, ft, fv)))
                }
                Pat::Whole(v, p) => {
                    let v = fv(cx, v);
                    Pat::Whole(v, Box::new(p.map_vars(cx, ft, fv)))
                }
            }
        })
    }

    pub(crate) fn for_each_type_and_var<C: ?Sized>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type),
        fv: &mut impl FnMut(&mut C, &V),
    ) {
        ensure_sufficient(|| match self {
            Pat::Any(v) | Pat::Bool(v, _) => {
                if let Some(v) = v {
                    fv(cx, v);
                }
            }
            Pat::Test(t, p) => {
                ft(cx, t);
                p.for_each_type_and_var(cx, ft, fv);
            }
            Pat::Lit(t, _) | Pat::LitVal(t, _) => ft(cx, t),
            Pat::Tuple(v, ps) | Pat::Variant(v, _, ps) => {
                if let Some(v) = v {
                    fv(cx, v);
                }
                for p in ps {
                    p.for_each_type_and_var(cx, ft, fv);
                }
            }
            Pat::Struct(v, fs, _) => {
                if let Some(v) = v {
                    fv(cx, v);
                }
                for (_, p) in fs {
                    p.for_each_type_and_var(cx, ft, fv);
                }
            }
            Pat::Elems { all, elems, open, .. } => {
                if let Some(v) = all {
                    fv(cx, v);
                }
                for p in elems {
                    p.for_each_type_and_var(cx, ft, fv);
                }
                if let Some(Some(v)) = open {
                    fv(cx, v);
                }
            }
            Pat::ElemsPrefix { all, elems, tail, .. } => {
                if let Some(v) = all {
                    fv(cx, v);
                }
                for p in elems {
                    p.for_each_type_and_var(cx, ft, fv);
                }
                if let Some(v) = tail {
                    fv(cx, v);
                }
            }
            Pat::ElemsSuffix { all, head, elems, .. } => {
                if let Some(v) = all {
                    fv(cx, v);
                }
                if let Some(v) = head {
                    fv(cx, v);
                }
                for p in elems {
                    p.for_each_type_and_var(cx, ft, fv);
                }
            }
            Pat::Or(ps) => {
                for p in ps {
                    p.for_each_type_and_var(cx, ft, fv);
                }
            }
            Pat::Abs(v, _, p) => {
                if let Some(v) = v {
                    fv(cx, v);
                }
                p.for_each_type_and_var(cx, ft, fv);
            }
            Pat::Whole(v, p) => {
                fv(cx, v);
                p.for_each_type_and_var(cx, ft, fv);
            }
        })
    }
}

impl<V: Clone> Pat<V> {
    pub(crate) fn map_vars_cow<C>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Option<Type>,
        fv: &mut impl FnMut(&mut C, &V) -> Option<V>,
    ) -> Option<Pat<V>> {
        ensure_sufficient(|| {
            macro_rules! named {
                ($v:expr) => {
                    $v.as_ref().and_then(|x| fv(cx, x)).map(Some)
                };
            }
            macro_rules! all {
                ($ps:expr) => {{
                    let mut out: Option<Vec<Pat<V>>> = None;
                    for (i, p) in $ps.iter().enumerate() {
                        if let Some(np) = p.map_vars_cow(cx, ft, fv) {
                            let v = out.get_or_insert_with(|| $ps[..i].to_vec());
                            v.push(np);
                        } else if let Some(v) = &mut out {
                            v.push(p.clone());
                        }
                    }
                    out
                }};
            }
            match self {
                Pat::Any(v) => named!(v).map(Pat::Any),
                Pat::Bool(v, b) => named!(v).map(|nv| Pat::Bool(nv, *b)),
                Pat::Test(t, p) => {
                    let nt = ft(cx, t);
                    let np = p.map_vars_cow(cx, ft, fv);
                    if nt.is_some() || np.is_some() {
                        Some(Pat::Test(
                            nt.unwrap_or_else(|| t.clone()),
                            Box::new(np.unwrap_or_else(|| (**p).clone())),
                        ))
                    } else {
                        None
                    }
                }
                Pat::Lit(t, whole) => ft(cx, t).map(|nt| Pat::Lit(nt, *whole)),
                Pat::LitVal(t, v) => ft(cx, t).map(|nt| Pat::LitVal(nt, v.clone())),
                Pat::Tuple(v, ps) => {
                    let nv = named!(v);
                    let nps = all!(ps);
                    if nv.is_some() || nps.is_some() {
                        Some(Pat::Tuple(
                            nv.unwrap_or_else(|| v.clone()),
                            nps.unwrap_or_else(|| ps.clone()),
                        ))
                    } else {
                        None
                    }
                }
                Pat::Variant(v, tag, ps) => {
                    let nv = named!(v);
                    let nps = all!(ps);
                    if nv.is_some() || nps.is_some() {
                        Some(Pat::Variant(
                            nv.unwrap_or_else(|| v.clone()),
                            tag.clone(),
                            nps.unwrap_or_else(|| ps.clone()),
                        ))
                    } else {
                        None
                    }
                }
                Pat::Struct(v, fs, exhaustive) => {
                    let nv = named!(v);
                    let mut out: Option<Vec<(ArcStr, Pat<V>)>> = None;
                    for (i, (n, p)) in fs.iter().enumerate() {
                        if let Some(np) = p.map_vars_cow(cx, ft, fv) {
                            let vec = out.get_or_insert_with(|| fs[..i].to_vec());
                            vec.push((n.clone(), np));
                        } else if let Some(vec) = &mut out {
                            vec.push((n.clone(), p.clone()));
                        }
                    }
                    if nv.is_some() || out.is_some() {
                        Some(Pat::Struct(
                            nv.unwrap_or_else(|| v.clone()),
                            out.unwrap_or_else(|| fs.clone()),
                            *exhaustive,
                        ))
                    } else {
                        None
                    }
                }
                Pat::Elems { all: v, list, elems, open } => {
                    let nv = named!(v);
                    let nelems = all!(elems);
                    let nopen = open.as_ref().and_then(|o| named!(o)).map(Some);
                    if nv.is_some() || nelems.is_some() || nopen.is_some() {
                        Some(Pat::Elems {
                            all: nv.unwrap_or_else(|| v.clone()),
                            list: *list,
                            elems: nelems.unwrap_or_else(|| elems.clone()),
                            open: nopen.unwrap_or_else(|| open.clone()),
                        })
                    } else {
                        None
                    }
                }
                Pat::ElemsPrefix { all: v, list, elems, tail } => {
                    let nv = named!(v);
                    let nelems = all!(elems);
                    let ntail = named!(tail);
                    if nv.is_some() || nelems.is_some() || ntail.is_some() {
                        Some(Pat::ElemsPrefix {
                            all: nv.unwrap_or_else(|| v.clone()),
                            list: *list,
                            elems: nelems.unwrap_or_else(|| elems.clone()),
                            tail: ntail.unwrap_or_else(|| tail.clone()),
                        })
                    } else {
                        None
                    }
                }
                Pat::ElemsSuffix { all: v, list, head, elems } => {
                    let nv = named!(v);
                    let nhead = named!(head);
                    let nelems = all!(elems);
                    if nv.is_some() || nhead.is_some() || nelems.is_some() {
                        Some(Pat::ElemsSuffix {
                            all: nv.unwrap_or_else(|| v.clone()),
                            list: *list,
                            head: nhead.unwrap_or_else(|| head.clone()),
                            elems: nelems.unwrap_or_else(|| elems.clone()),
                        })
                    } else {
                        None
                    }
                }
                Pat::Or(ps) => all!(ps).map(Pat::Or),
                Pat::Abs(v, id, p) => {
                    let nv = named!(v);
                    let np = p.map_vars_cow(cx, ft, fv);
                    if nv.is_some() || np.is_some() {
                        Some(Pat::Abs(
                            nv.unwrap_or_else(|| v.clone()),
                            *id,
                            Box::new(np.unwrap_or_else(|| (**p).clone())),
                        ))
                    } else {
                        None
                    }
                }
                Pat::Whole(v, p) => {
                    let nv = fv(cx, v);
                    let np = p.map_vars_cow(cx, ft, fv);
                    if nv.is_some() || np.is_some() {
                        Some(Pat::Whole(
                            nv.unwrap_or_else(|| v.clone()),
                            Box::new(np.unwrap_or_else(|| (**p).clone())),
                        ))
                    } else {
                        None
                    }
                }
            }
        })
    }
}

#[derive(Clone, Copy)]
enum SliceSide {
    Exact,
    Open,
    Prefix,
    Suffix,
}

impl Pat {
    fn slice_parts(&self) -> Option<(bool, SliceSide, &[Pat])> {
        match self {
            Pat::Elems { list, elems, open: None, .. } => {
                Some((*list, SliceSide::Exact, elems))
            }
            Pat::Elems { list, elems, open: Some(_), .. } => {
                Some((*list, SliceSide::Open, elems))
            }
            Pat::ElemsPrefix { list, elems, .. } => {
                Some((*list, SliceSide::Prefix, elems))
            }
            Pat::ElemsSuffix { list, elems, .. } => {
                Some((*list, SliceSide::Suffix, elems))
            }
            _ => None,
        }
    }

    fn elems_parts(
        &self,
    ) -> Option<(&Option<TVar>, bool, &[Pat], Option<Option<&TVar>>)> {
        match self {
            Pat::Elems { all, list, elems, open } => {
                Some((all, *list, elems, open.as_ref().map(|o| o.as_ref())))
            }
            Pat::ElemsPrefix { all, list, elems, tail } => {
                Some((all, *list, elems, Some(tail.as_ref())))
            }
            Pat::ElemsSuffix { all, list, head, elems } => {
                Some((all, *list, elems, Some(head.as_ref())))
            }
            _ => None,
        }
    }

    /// Whether every value `other` admits, this pattern admits, whatever
    /// the scrutinee's type: its structure alone takes all of `other`'s.
    // XCR claude for claude: [bug/medium] Slice arms are compared only when `judged`, so
    // over an unannotated parameter a slice arm that nothing can reach is accepted.
    // `let f = |x| select x { [a, ..] => a, [a, b, ..] => a + b, _ => 0 }; f([1, 2])`
    // checks and answers 1; with `x: Array<i64>` written it is refused, and so are the
    // tuple and struct twins with no annotation. The comment here says such a ladder is
    // allowed "until a concrete scrutinee is judged", but that never happens:
    // `dead_arms` skips every instance's select. The comparison is structural and holds
    // whatever the element type turns out to be, and design/select_coverage.md and
    // design/tvar_constraints.md both say such an arm is dead over an undecided
    // parameter too. Drop `judged` here and in `CoverIndex`, and pin the unannotated
    // ladder. probe:
    // design/review-2026-12-26/repro/x-typecheck-patterns-dead-slice-arm.gx
    // (x-typecheck-patterns-02)
    // 2026-12-28 claude: judged is gone from Pat::covers and CoverIndex, so slice arms
    // are compared on every select (census of the repo and netidx: only the CR's repro
    // is newly refused). The pin nested_slice_dead_arm_unannotated_allowed held the old
    // answer and is now nested_slice_dead_arm_unannotated_refused. Fail without the
    // fix: that one and
    // lang::select::unannotated_{slice,slice_literal_prefix,slice_suffix,list}_dead_arm_refused;
    // a graphix,cases line in design/select_coverage.md.
    fn covers(&self, env: &Env, other: &Pat) -> bool {
        ensure_sufficient(|| match (self, other) {
            (Pat::Whole(_, p), q) => p.covers(env, q),
            (p, Pat::Whole(_, q)) => p.covers(env, q),
            (Pat::Any(_), _) => true,
            (Pat::Or(ps), q) if ps.iter().any(|p| p.covers(env, q)) => true,
            (p, Pat::Or(qs)) => qs.iter().all(|q| p.covers(env, q)),
            (Pat::Test(t, p), Pat::Test(u, q)) => {
                t.contains(env, u).unwrap_or(false) && p.covers(env, q)
            }
            (Pat::Test(t, p), q) => {
                (matches!(t, Type::Any)
                    || q.admits().is_some_and(|u| t.contains(env, &u).unwrap_or(false)))
                    && p.covers(env, q)
            }
            (p, Pat::Test(_, q)) => p.covers(env, q),
            (Pat::Bool(_, a), Pat::Bool(_, b)) => a == b,
            (Pat::Lit(t, true), Pat::Lit(u, true) | Pat::LitVal(u, _)) => t == u,
            (Pat::LitVal(t, v), Pat::Lit(u, true)) => matches!(v, Value::Null) && t == u,
            (Pat::LitVal(t, v1), Pat::LitVal(u, v2)) => t == u && v1 == v2,
            (Pat::Tuple(_, ps), Pat::Tuple(_, qs)) => {
                ps.len() == qs.len() && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q))
            }
            (Pat::Variant(_, a, ps), Pat::Variant(_, b, qs)) => {
                a == b
                    && ps.len() == qs.len()
                    && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q))
            }
            (Pat::Struct(_, fs, exhaustive), Pat::Struct(_, gs, other_exhaustive)) => {
                (!exhaustive || (*other_exhaustive && fs.len() == gs.len()))
                    && fs.iter().all(|(n, p)| {
                        gs.iter()
                            .find(|(m, _)| m == n)
                            .is_some_and(|(_, q)| p.covers(env, q))
                    })
            }
            (p, q)
                if let Some((l1, s1, ps)) = p.slice_parts()
                    && let Some((l2, s2, qs)) = q.slice_parts()
                    && l1 == l2 =>
            {
                match (s1, s2) {
                    (SliceSide::Exact, SliceSide::Exact) => {
                        ps.len() == qs.len()
                            && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q))
                    }
                    (SliceSide::Exact, _) => false,
                    (SliceSide::Prefix, SliceSide::Exact | SliceSide::Prefix) => {
                        ps.len() <= qs.len()
                            && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q))
                    }
                    (SliceSide::Suffix, SliceSide::Exact | SliceSide::Suffix) => {
                        ps.len() <= qs.len()
                            && ps
                                .iter()
                                .zip(&qs[qs.len() - ps.len()..])
                                .all(|(p, q)| p.covers(env, q))
                    }
                    (SliceSide::Open | SliceSide::Prefix | SliceSide::Suffix, _) => {
                        ps.len() <= qs.len() && ps.iter().all(|p| p.takes_all())
                    }
                }
            }
            (Pat::Abs(_, a, p), Pat::Abs(_, b, q)) => a == b && p.covers(env, q),
            _ => false,
        })
    }

    fn strip_whole(&self) -> &Pat {
        let mut p = self;
        while let Pat::Whole(_, inner) = p {
            p = inner;
        }
        p
    }

    fn takes_all(&self) -> bool {
        matches!(self.strip_whole(), Pat::Any(_))
    }

    /// The pattern with each cell it binds through `f`.
    // CR claude for claude: [structure/low] Three of the six mapping and visiting walks
    // over `Pat` in this file repeat the other three arm for arm: `map_cells` is
    // `map_vars` with each type cloned, `map_types` is `map_vars_cow` with no cell
    // changed, and `cells` is `for_each_type_and_var` ignoring the types, in the same
    // order. `Template::map_types` repeats `Template::map_vars_cow`, and `select_copy`
    // repeats `select_copy_scheme` but for the walk it calls. Write each as a call of
    // the general one, with `select_copy_scheme` generic over the binder type; about
    // 200 lines go, and a new pattern form then touches three of these walks instead of
    // six. Found by reading; not run. (t-narrow-a-04)
    pub(super) fn map_cells(&self, f: &mut dyn FnMut(&TVar) -> TVar) -> Pat {
        ensure_sufficient(|| {
            let named =
                |v: &Option<TVar>, f: &mut dyn FnMut(&TVar) -> TVar| v.as_ref().map(f);
            let all = |ps: &[Pat], f: &mut dyn FnMut(&TVar) -> TVar| -> Vec<Pat> {
                ps.iter().map(|p| p.map_cells(f)).collect()
            };
            match self {
                Pat::Any(v) => Pat::Any(named(v, f)),
                Pat::Bool(v, b) => Pat::Bool(named(v, f), *b),
                Pat::Test(t, p) => Pat::Test(t.clone(), Box::new(p.map_cells(f))),
                Pat::Lit(t, whole) => Pat::Lit(t.clone(), *whole),
                Pat::LitVal(t, v) => Pat::LitVal(t.clone(), v.clone()),
                Pat::Tuple(v, ps) => {
                    let v = named(v, f);
                    Pat::Tuple(v, all(ps, f))
                }
                Pat::Variant(v, tag, ps) => {
                    let v = named(v, f);
                    Pat::Variant(v, tag.clone(), all(ps, f))
                }
                Pat::Struct(v, fs, exhaustive) => {
                    let v = named(v, f);
                    let fs =
                        fs.iter().map(|(n, p)| (n.clone(), p.map_cells(f))).collect();
                    Pat::Struct(v, fs, *exhaustive)
                }
                Pat::Elems { all: v, list, elems, open } => {
                    let v = named(v, f);
                    let elems = all(elems, f);
                    let open = open.as_ref().map(|o| named(o, f));
                    Pat::Elems { all: v, list: *list, elems, open }
                }
                Pat::ElemsPrefix { all: v, list, elems, tail } => {
                    let v = named(v, f);
                    let elems = all(elems, f);
                    let tail = named(tail, f);
                    Pat::ElemsPrefix { all: v, list: *list, elems, tail }
                }
                Pat::ElemsSuffix { all: v, list, head, elems } => {
                    let v = named(v, f);
                    let head = named(head, f);
                    let elems = all(elems, f);
                    Pat::ElemsSuffix { all: v, list: *list, head, elems }
                }
                Pat::Or(ps) => Pat::Or(all(ps, f)),
                Pat::Abs(v, id, p) => {
                    let v = named(v, f);
                    Pat::Abs(v, *id, Box::new(p.map_cells(f)))
                }
                Pat::Whole(v, p) => {
                    let v = f(v);
                    Pat::Whole(v, Box::new(p.map_cells(f)))
                }
            }
        })
    }

    /// Copy-on-write transform of every `Type` embedded in this pattern
    /// (`Pat::Test`, `Pat::Lit`, `Pat::LitVal`).
    pub(super) fn map_types(
        &self,
        f: &mut dyn FnMut(&Type) -> Option<Type>,
    ) -> Option<Pat> {
        ensure_sufficient(|| {
            let all = |ps: &[Pat],
                       f: &mut dyn FnMut(&Type) -> Option<Type>|
             -> Option<Vec<Pat>> {
                let mut out: Option<Vec<Pat>> = None;
                for (i, p) in ps.iter().enumerate() {
                    if let Some(np) = p.map_types(f) {
                        let v = out.get_or_insert_with(|| ps[..i].to_vec());
                        v.push(np);
                    } else if let Some(v) = &mut out {
                        v.push(p.clone());
                    }
                }
                out
            };
            match self {
                Pat::Any(_) | Pat::Bool(_, _) => None,
                Pat::Test(t, p) => {
                    let nt = f(t);
                    let np = p.map_types(f);
                    if nt.is_some() || np.is_some() {
                        Some(Pat::Test(
                            nt.unwrap_or_else(|| t.clone()),
                            Box::new(np.unwrap_or_else(|| (**p).clone())),
                        ))
                    } else {
                        None
                    }
                }
                Pat::Lit(t, whole) => f(t).map(|nt| Pat::Lit(nt, *whole)),
                Pat::LitVal(t, v) => f(t).map(|nt| Pat::LitVal(nt, v.clone())),
                Pat::Tuple(v, ps) => all(ps, f).map(|nps| Pat::Tuple(v.clone(), nps)),
                Pat::Variant(v, tag, ps) => {
                    all(ps, f).map(|nps| Pat::Variant(v.clone(), tag.clone(), nps))
                }
                Pat::Struct(v, fs, exhaustive) => {
                    let mut out: Option<Vec<(ArcStr, Pat)>> = None;
                    for (i, (n, p)) in fs.iter().enumerate() {
                        if let Some(np) = p.map_types(f) {
                            let vec = out.get_or_insert_with(|| fs[..i].to_vec());
                            vec.push((n.clone(), np));
                        } else if let Some(vec) = &mut out {
                            vec.push((n.clone(), p.clone()));
                        }
                    }
                    out.map(|nfs| Pat::Struct(v.clone(), nfs, *exhaustive))
                }
                Pat::Elems { all: v, list, elems, open } => {
                    all(elems, f).map(|nelems| Pat::Elems {
                        all: v.clone(),
                        list: *list,
                        elems: nelems,
                        open: open.clone(),
                    })
                }
                Pat::ElemsPrefix { all: v, list, elems, tail } => {
                    all(elems, f).map(|nelems| Pat::ElemsPrefix {
                        all: v.clone(),
                        list: *list,
                        elems: nelems,
                        tail: tail.clone(),
                    })
                }
                Pat::ElemsSuffix { all: v, list, head, elems } => {
                    all(elems, f).map(|nelems| Pat::ElemsSuffix {
                        all: v.clone(),
                        list: *list,
                        head: head.clone(),
                        elems: nelems,
                    })
                }
                Pat::Or(ps) => all(ps, f).map(Pat::Or),
                Pat::Abs(v, id, p) => {
                    p.map_types(f).map(|np| Pat::Abs(v.clone(), *id, Box::new(np)))
                }
                Pat::Whole(v, p) => {
                    p.map_types(f).map(|np| Pat::Whole(v.clone(), Box::new(np)))
                }
            }
        })
    }

    /// The widest type the pattern admits, the bound a test puts on a
    /// scrutinee nothing has decided; none where it admits anything.
    pub fn admits(&self) -> Option<Type> {
        ensure_sufficient(|| {
            let all = |ps: &[Pat]| -> TypSlice<Type> {
                TypSlice::from_iter(ps.iter().map(|p| p.admits().unwrap_or(Type::Any)))
            };
            match self {
                Pat::Any(_) | Pat::Struct(_, _, false) | Pat::Abs(..) => None,
                Pat::Bool(_, _) => Some(Type::Primitive(Typ::Bool.into())),
                Pat::Test(t, _) | Pat::Lit(t, _) | Pat::LitVal(t, _) => Some(t.clone()),
                Pat::Tuple(_, ps) => Some(Type::Tuple(all(ps))),
                Pat::Variant(_, tag, ps) => {
                    Some(Type::Variant(tag.clone(), all(ps), WrittenAt::default()))
                }
                Pat::Struct(_, fs, true) => {
                    Some(Type::Struct(TypSlice::from_iter(fs.iter().map(|(n, p)| {
                        (n.clone(), p.admits().unwrap_or(Type::Any), WrittenAt::default())
                    }))))
                }
                Pat::Elems { list: false, .. }
                | Pat::ElemsPrefix { list: false, .. }
                | Pat::ElemsSuffix { list: false, .. } => {
                    Some(Type::Array(TypArc::new(Type::Any)))
                }
                Pat::Elems { list: true, .. }
                | Pat::ElemsPrefix { list: true, .. }
                | Pat::ElemsSuffix { list: true, .. } => {
                    Some(Type::List(TypArc::new(Type::Any)))
                }
                Pat::Or(ps) => {
                    let ts: Option<SmallVec<[Type; 4]>> =
                        ps.iter().map(|p| p.admits()).collect();
                    ts.map(union_of)
                }
                Pat::Whole(_, p) => p.admits(),
            }
        })
    }

    fn cells(&self, out: &mut SmallVec<[TVar; 4]>) {
        ensure_sufficient(|| match self {
            Pat::Any(v) | Pat::Bool(v, _) => {
                if let Some(v) = v {
                    out.push(v.clone());
                }
            }
            Pat::Lit(..) | Pat::LitVal(..) => {}
            Pat::Test(_, p) => p.cells(out),
            Pat::Tuple(v, ps) | Pat::Variant(v, _, ps) => {
                if let Some(v) = v {
                    out.push(v.clone());
                }
                for p in ps {
                    p.cells(out);
                }
            }
            Pat::Struct(v, fs, _) => {
                if let Some(v) = v {
                    out.push(v.clone());
                }
                for (_, p) in fs {
                    p.cells(out);
                }
            }
            Pat::Elems { all, elems, open, .. } => {
                if let Some(v) = all {
                    out.push(v.clone());
                }
                for p in elems {
                    p.cells(out);
                }
                if let Some(Some(v)) = open {
                    out.push(v.clone());
                }
            }
            Pat::ElemsPrefix { all, elems, tail, .. } => {
                if let Some(v) = all {
                    out.push(v.clone());
                }
                for p in elems {
                    p.cells(out);
                }
                if let Some(v) = tail {
                    out.push(v.clone());
                }
            }
            Pat::ElemsSuffix { all, head, elems, .. } => {
                if let Some(v) = all {
                    out.push(v.clone());
                }
                if let Some(v) = head {
                    out.push(v.clone());
                }
                for p in elems {
                    p.cells(out);
                }
            }
            Pat::Or(ps) => {
                for p in ps {
                    p.cells(out);
                }
            }
            Pat::Abs(v, _, p) => {
                if let Some(v) = v {
                    out.push(v.clone());
                }
                p.cells(out);
            }
            Pat::Whole(v, p) => {
                out.push(v.clone());
                p.cells(out);
            }
        })
    }

    /// The type a test written at the top of this pattern names.
    fn written_test(&self) -> Option<&Type> {
        match self.strip_whole() {
            Pat::Test(t, _) => Some(t),
            _ => None,
        }
    }

    /// Whether a name takes the whole of what this pattern admits. The
    /// cell of a [`Pat::Whole`] is the arm's own test, which no name reads.
    fn captures(&self) -> bool {
        match self {
            Pat::Tuple(all, _)
            | Pat::Variant(all, ..)
            | Pat::Struct(all, ..)
            | Pat::Elems { all, .. }
            | Pat::ElemsPrefix { all, .. }
            | Pat::ElemsSuffix { all, .. }
            | Pat::Abs(all, ..) => all.is_some(),
            Pat::Any(_)
            | Pat::Bool(..)
            | Pat::Lit(..)
            | Pat::LitVal(..)
            | Pat::Test(..)
            | Pat::Or(_)
            | Pat::Whole(..) => false,
        }
    }

    /// The abstract type whose constructor here takes nothing out of a
    /// value whose instance is not known ([`blind`]), `captured` where a
    /// capture stands over this pattern.
    fn blind(&self, env: &Env, captured: bool) -> Option<ArcStr> {
        ensure_sufficient(|| {
            let captured = captured || self.captures();
            match self {
                Pat::Any(_) | Pat::Bool(..) | Pat::Lit(..) | Pat::LitVal(..) => None,
                Pat::Abs(_, id, p) => {
                    blind(env, id, captured).or_else(|| p.blind(env, captured))
                }
                Pat::Test(_, p) | Pat::Whole(_, p) => p.blind(env, captured),
                Pat::Tuple(_, ps) | Pat::Variant(_, _, ps) | Pat::Or(ps) => {
                    ps.iter().find_map(|p| p.blind(env, captured))
                }
                Pat::Elems { elems, .. }
                | Pat::ElemsPrefix { elems, .. }
                | Pat::ElemsSuffix { elems, .. } => {
                    elems.iter().find_map(|p| p.blind(env, captured))
                }
                Pat::Struct(_, fs, _) => {
                    fs.iter().find_map(|(_, p)| p.blind(env, captured))
                }
            }
        })
    }
}

/// The name of the abstract type `id` where a name takes the whole of a
/// value of it whose instance is not known (`captured`), and no one type
/// holds every instance: its payload holds a parameter otherwise than to
/// read it.
fn blind(env: &Env, id: &AbstractId, captured: bool) -> Option<ArcStr> {
    let made = env.abstract_reps.get(id)?;
    (captured && !made.params.is_empty()).then(|| made.name.clone())
}

#[derive(Clone, Debug)]
pub struct Arm<V = TVar> {
    pub pat: Pat<V>,
    pub guarded: bool,
}

/// `t` with each part `f` answers for replaced, a part's own parts after
/// it; a union is rebuilt as one. A part that comes out as it went in is
/// the part itself, so what `t` shares with other types stays shared, and
/// a node `t` shares is mapped once: `t` holds every node it reaches for
/// the whole walk, so no address is reused.
fn map_parts(t: &Type, f: &mut impl FnMut(&Type) -> Option<Type>) -> Type {
    fn go(
        t: &Type,
        f: &mut impl FnMut(&Type) -> Option<Type>,
        done: &mut PinnedNodeMap<Option<Type>>,
    ) -> Option<Type> {
        ensure_sufficient(|| {
            if let Some(mapped) = done.get_part(t) {
                return mapped.clone();
            }
            let mapped = match f(t) {
                Some(t) => Some(t),
                None => match t {
                    Type::Set(ms) => {
                        let parts: SmallVec<[Type; 4]> = ms
                            .iter()
                            .map(|m| go(m, f, done).unwrap_or_else(|| m.clone()))
                            .collect();
                        // members that came to be one type are one member
                        let same = |a: &Type, b: &Type| {
                            a.same_node(b) || strictly_identical(a, b)
                        };
                        let whole = union_of(parts);
                        let unchanged = match &whole {
                            Type::Set(rs) => {
                                rs.len() == ms.len()
                                    && rs.iter().zip(ms.iter()).all(|(r, m)| same(r, m))
                            }
                            _ => false,
                        };
                        (!unchanged).then_some(whole)
                    }
                    t => t.cow_children(&mut |c| go(c, f, done)),
                },
            };
            done.insert_part(t, mapped.clone());
            mapped
        })
    }
    go(t, f, &mut PinnedNodeMap::new()).unwrap_or_else(|| t.clone())
}

fn normalize_sets(t: &Type) -> Type {
    map_parts(t, &mut |_| None)
}

fn has(t: &Type, bit: Typ) -> bool {
    matches!(t, Type::Primitive(p) if p.contains(bit))
}

fn nothing(t: &Type) -> bool {
    matches!(t, Type::Bottom)
        || matches!(t, Type::Settled(s) if s.is_bottom())
        || matches!(t, Type::Primitive(p) if p.is_empty())
}

/// No value has the type: a product with such a part, at any depth. A
/// named type is taken to have values.
fn empty(env: &Env, t: &Type) -> bool {
    type Judged = PinnedNodeMap<bool>;
    fn parts(
        env: &Env,
        t: &Type,
        judged: &mut Judged,
        seen_abs: &mut SmallVec<[Type; 4]>,
    ) -> bool {
        match t {
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().any(|t| part(env, t, judged, seen_abs))
            }
            Type::Struct(fs) => fs.iter().any(|(_, t, _)| part(env, t, judged, seen_abs)),
            Type::Set(ms) => ms.iter().all(|t| part(env, t, judged, seen_abs)),
            Type::Abstract { id, params } => {
                if seen_abs.len() >= 16
                    || seen_abs.iter().any(|s| strictly_identical(s, t))
                {
                    return false;
                }
                let Some(body) = rep(env, id, params) else {
                    return false;
                };
                seen_abs.push(t.clone());
                let e = part(env, &body, judged, seen_abs);
                seen_abs.pop();
                e
            }
            t => nothing(t),
        }
    }
    // each product shared under another judged once
    fn part(
        env: &Env,
        t: &Type,
        judged: &mut Judged,
        seen_abs: &mut SmallVec<[Type; 4]>,
    ) -> bool {
        match t {
            Type::TVar(tv) => {
                tv.binding().is_some_and(|b| part(env, &b, judged, seen_abs))
            }
            Type::Tuple(_)
            | Type::Variant(..)
            | Type::Struct(_)
            | Type::Set(_)
            | Type::Abstract { .. } => {
                if let Some(e) = judged.get_part(t) {
                    return *e;
                }
                let e = ensure_sufficient(|| parts(env, t, judged, seen_abs));
                // CR claude for claude: [perf/low] Nothing is memoized under an
                // abstract type's representation, so a select or a let that opens an
                // abstract type over a value sharing its parts checks in time 2^depth:
                // with `let x = (x, x)` 26 times and `type W<'a> = Abstract<'a>`,
                // `select W(x) { W((a, b)) => 1 }` takes 2.5 s, doubling a level, where
                // the same select over the bare tuple takes 0.14 s. `seen_abs` is
                // non-empty for everything below the representation, though only a
                // verdict reached through one of its two cuts (a repeated abstract
                // type, or the limit of 16) is not final. Record the verdict unless a
                // cut was taken under it. probe:
                // design/review-2026-12-26/repro/x-rerun-3-abstract-payload-dag.py
                // (x-rerun-3-04)
                if seen_abs.is_empty() {
                    judged.insert_part(t, e);
                }
                e
            }
            t => nothing(t),
        }
    }
    match t {
        Type::TVar(tv) => tv.binding().is_some_and(|b| empty(env, &b)),
        t => parts(env, t, &mut PinnedNodeMap::new(), &mut SmallVec::new()),
    }
}

/// The widest type the tests of `arms` admit together, the bound they put
/// on a scrutinee; none where an arm is guarded or admits everything.
pub fn admitted(arms: &[Arm]) -> Option<Type> {
    if arms.iter().any(|a| a.guarded) {
        return None;
    }
    let ts: Option<SmallVec<[Type; 8]>> = arms.iter().map(|a| a.pat.admits()).collect();
    Some(super::union_of(ts?))
}

/// A select as written: its arms, and where it is. A use of a scheme's
/// variable holds it, so each instance routes its own values down a copy.
#[derive(Clone, Debug)]
pub struct Template<V = TVar> {
    pub(super) arms: Vec<Arm<V>>,
    at: ArcStr,
    let_pattern: Option<LetPattern>,
}

/// A destructuring `let`'s pattern as written, and whether the `let` writes
/// a type: each name is then bounded above by its part of it.
pub(in crate::typ) type LetPattern = (ArcStr, bool);

impl<V> Template<V> {
    pub(in crate::typ) fn arms(&self) -> &[Arm<V>] {
        &self.arms
    }

    pub(in crate::typ) fn parts(&self) -> (&[Arm<V>], &ArcStr, &Option<LetPattern>) {
        (&self.arms, &self.at, &self.let_pattern)
    }

    pub(in crate::typ) fn of_parts(
        arms: Vec<Arm<V>>,
        at: ArcStr,
        let_pattern: Option<LetPattern>,
    ) -> Self {
        Self { arms, at, let_pattern }
    }

    pub(crate) fn map_vars<C, U>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Type,
        fv: &mut impl FnMut(&mut C, &V) -> U,
    ) -> Template<U> {
        let arms = self
            .arms
            .iter()
            .map(|a| Arm { pat: a.pat.map_vars(cx, ft, fv), guarded: a.guarded })
            .collect();
        Template { arms, at: self.at.clone(), let_pattern: self.let_pattern.clone() }
    }

    pub(crate) fn for_each_type_and_var<C: ?Sized>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type),
        fv: &mut impl FnMut(&mut C, &V),
    ) {
        for a in self.arms.iter() {
            a.pat.for_each_type_and_var(cx, ft, fv);
        }
    }
}

impl<V: Clone> Template<V> {
    pub(crate) fn map_vars_cow<C>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Option<Type>,
        fv: &mut impl FnMut(&mut C, &V) -> Option<V>,
    ) -> Option<Template<V>> {
        let mut out: Option<Vec<Arm<V>>> = None;
        for (i, a) in self.arms.iter().enumerate() {
            if let Some(np) = a.pat.map_vars_cow(cx, ft, fv) {
                let v = out.get_or_insert_with(|| self.arms[..i].to_vec());
                v.push(Arm { pat: np, guarded: a.guarded });
            } else if let Some(v) = &mut out {
                v.push(a.clone());
            }
        }
        out.map(|arms| Template {
            arms,
            at: self.at.clone(),
            let_pattern: self.let_pattern.clone(),
        })
    }
}

impl Template {
    pub(super) fn annotated_let(&self) -> bool {
        matches!(self.let_pattern, Some((_, true)))
    }

    fn missing_case(&self, what: &impl std::fmt::Display) -> anyhow::Error {
        match &self.let_pattern {
            Some((written, _)) => {
                anyhow!("let pattern {written} does not match {what} ({})", self.at)
            }
            None => anyhow!("missing match cases: nothing matches {what} ({})", self.at),
        }
    }

    /// Whether the two are the select written at one place.
    pub(super) fn written_at(&self, other: &Self) -> bool {
        self.at == other.at && self.arms.len() == other.arms.len()
    }

    /// The cells the patterns bind.
    pub(super) fn cells(&self, out: &mut SmallVec<[TVar; 4]>) {
        self.arms.iter().for_each(|a| a.pat.cells(out))
    }

    pub(super) fn map_types(
        &self,
        f: &mut dyn FnMut(&Type) -> Option<Type>,
    ) -> Option<Self> {
        let mut out: Option<Vec<Arm>> = None;
        for (i, a) in self.arms.iter().enumerate() {
            if let Some(np) = a.pat.map_types(f) {
                let v = out.get_or_insert_with(|| self.arms[..i].to_vec());
                v.push(Arm { pat: np, guarded: a.guarded });
            } else if let Some(v) = &mut out {
                v.push(a.clone());
            }
        }
        out.map(|arms| Template {
            arms,
            at: self.at.clone(),
            let_pattern: self.let_pattern.clone(),
        })
    }
}

impl Select {
    /// `e`, a refusal about the arm `arm`, placed at its pattern.
    fn at_arm(&self, arm: Option<usize>, e: anyhow::Error) -> anyhow::Error {
        match arm.and_then(|i| self.sites.as_ref()?.get(i)) {
            Some(site) => e.at(site),
            None => e,
        }
    }

    /// `e`, a refusal found outside the check of the expression the select
    /// was made at, placed there.
    fn placed(&self, e: anyhow::Error) -> anyhow::Error {
        placed(&self.made, e)
    }
}

pub(super) struct Select {
    pub(super) template: Arc<Template>,
    hit: Vec<bool>,
    pub(super) routed: bool,
    /// A copy made for an instance of a generic definition: an arm
    /// nothing reaches there is no dead arm.
    pub(super) instance: bool,
    /// Where the select is written; for an instance's copy, where the use
    /// that made the instance is.
    pub(super) made: Option<super::Made>,
    pub(super) waiting: Vec<Type>,
    /// Open cells of a non-empty residue that the select waits to have fixed
    /// before reporting missing match cases.
    residue_cells: SmallVec<[TVar; 4]>,
    /// What was passed down the arms.
    pub(super) seen: Vec<Type>,
    /// The scrutinee: a part of it nothing decides at the definition (a
    /// declared variable, a parameter) reaches the arms by its type alone.
    pub(super) scrutinees: Vec<Type>,
    /// How each arm is written, for a refusal to name it.
    written: Option<Arc<[ArcStr]>>,
    /// Where each arm's pattern is written, for a refusal to be placed.
    sites: Option<Arc<[Expr]>>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum TypeHead {
    Variant(ArcStr, usize),
    Tuple(usize),
    Struct,
    Array,
    List,
    Map,
    Error,
    Abstract(AbstractId),
    ByRef,
    Fn,
}

fn type_head(t: &Type) -> Option<TypeHead> {
    match t {
        Type::Variant(tag, ts, _) => Some(TypeHead::Variant(tag.clone(), ts.len())),
        Type::Tuple(ts) => Some(TypeHead::Tuple(ts.len())),
        Type::Struct(_) => Some(TypeHead::Struct),
        Type::Array(_) => Some(TypeHead::Array),
        Type::List(_) => Some(TypeHead::List),
        Type::Map(_) => Some(TypeHead::Map),
        Type::Error(_) => Some(TypeHead::Error),
        Type::Abstract { id, .. } => Some(TypeHead::Abstract(*id)),
        Type::ByRef(..) => Some(TypeHead::ByRef),
        Type::Fn(_) => Some(TypeHead::Fn),
        _ => None,
    }
}

/// Index of earlier unguarded arms for linear-time structural coverage checks.
struct CoverIndex {
    has_unguarded: bool,
    has_any: bool,
    bools: [Option<usize>; 2],
    variants: LPooled<AHashMap<(ArcStr, usize), SmallVec<[usize; 2]>>>,
    tuples: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>>,
    structs: LPooled<Vec<usize>>,
    abstracts: LPooled<AHashMap<AbstractId, SmallVec<[usize; 2]>>>,
    whole_lits: LPooled<Vec<usize>>,
    lits: LPooled<AHashMap<(Type, Value), SmallVec<[usize; 2]>>>,
    elems_open_all: [Option<(usize, usize)>; 2],
    elems_exact: LPooled<AHashMap<(bool, usize), SmallVec<[usize; 2]>>>,
    elems_prefix: [LPooled<Vec<usize>>; 2],
    elems_suffix: [LPooled<Vec<usize>>; 2],
    tests_by_head: LPooled<AHashMap<TypeHead, SmallVec<[usize; 2]>>>,
    tests_general: LPooled<Vec<usize>>,
    all_tests: LPooled<Vec<usize>>,
    ors: LPooled<Vec<usize>>,
}

impl CoverIndex {
    fn new() -> Self {
        Self {
            has_unguarded: false,
            has_any: false,
            bools: [None, None],
            variants: LPooled::take(),
            tuples: LPooled::take(),
            structs: LPooled::take(),
            abstracts: LPooled::take(),
            whole_lits: LPooled::take(),
            lits: LPooled::take(),
            elems_open_all: [None, None],
            elems_exact: LPooled::take(),
            elems_prefix: [LPooled::take(), LPooled::take()],
            elems_suffix: [LPooled::take(), LPooled::take()],
            tests_by_head: LPooled::take(),
            tests_general: LPooled::take(),
            all_tests: LPooled::take(),
            ors: LPooled::take(),
        }
    }

    fn note_open_all(&mut self, list: bool, len: usize, i: usize) {
        let slot = &mut self.elems_open_all[list as usize];
        if slot.is_none_or(|(min, _)| len < min) {
            *slot = Some((len, i));
        }
    }

    fn insert(&mut self, i: usize, pat: &Pat) {
        self.has_unguarded = true;
        match pat.strip_whole() {
            Pat::Any(_) => self.has_any = true,
            Pat::Bool(_, b) => {
                self.bools[*b as usize].get_or_insert(i);
            }
            Pat::Or(ps) => {
                if ps.iter().any(|p| p.takes_all()) {
                    self.has_any = true;
                } else {
                    self.ors.push(i);
                }
            }
            Pat::Test(t, _) => {
                self.all_tests.push(i);
                match type_head(t) {
                    Some(h) => self.tests_by_head.entry(h).or_default().push(i),
                    None => self.tests_general.push(i),
                }
            }
            Pat::Lit(_, true) | Pat::LitVal(_, Value::Null) => self.whole_lits.push(i),
            Pat::Lit(_, false) => (),
            Pat::LitVal(t, v) => {
                self.lits.entry((t.clone(), v.clone())).or_default().push(i);
            }
            Pat::Variant(_, tag, ps) => {
                self.variants.entry((tag.clone(), ps.len())).or_default().push(i);
            }
            Pat::Tuple(_, ps) => {
                self.tuples.entry(ps.len()).or_default().push(i);
            }
            Pat::Struct(..) => self.structs.push(i),
            Pat::Abs(_, id, _) => {
                self.abstracts.entry(*id).or_default().push(i);
            }
            Pat::Elems { list, elems, open, .. } => match open {
                None => {
                    self.elems_exact.entry((*list, elems.len())).or_default().push(i);
                }
                Some(_) if elems.iter().all(|p| p.takes_all()) => {
                    self.note_open_all(*list, elems.len(), i);
                }
                Some(_) => (),
            },
            Pat::ElemsPrefix { list, elems, .. } => {
                if elems.iter().all(|p| p.takes_all()) {
                    self.note_open_all(*list, elems.len(), i);
                } else {
                    self.elems_prefix[*list as usize].push(i);
                }
            }
            Pat::ElemsSuffix { list, elems, .. } => {
                if elems.iter().all(|p| p.takes_all()) {
                    self.note_open_all(*list, elems.len(), i);
                } else {
                    self.elems_suffix[*list as usize].push(i);
                }
            }
            Pat::Whole(..) => unreachable!(),
        }
    }

    fn any_covers(&self, env: &Env, arms: &[Arm], ids: &[usize], later: &Pat) -> bool {
        ids.iter().any(|&i| arms[i].pat.covers(env, later))
    }

    fn covered_by_nontest(&self, env: &Env, arms: &[Arm], q: &Pat, later: &Pat) -> bool {
        match q.strip_whole() {
            Pat::Any(_) => false,
            Pat::Bool(_, b) => self.bools[*b as usize]
                .is_some_and(|idx| arms[idx].pat.covers(env, later)),
            Pat::Lit(_, true) | Pat::LitVal(_, Value::Null) => {
                self.any_covers(env, arms, &self.whole_lits, later)
            }
            Pat::Lit(_, false) => false,
            Pat::LitVal(t, v) => {
                self.lits
                    .get(&(t.clone(), v.clone()))
                    .is_some_and(|ids| self.any_covers(env, arms, ids, later))
                    || (!self.whole_lits.is_empty()
                        && self.any_covers(env, arms, &self.whole_lits, later))
            }
            Pat::Variant(_, tag, ps) => self
                .variants
                .get(&(tag.clone(), ps.len()))
                .is_some_and(|ids| self.any_covers(env, arms, ids, later)),
            Pat::Tuple(_, ps) => self
                .tuples
                .get(&ps.len())
                .is_some_and(|ids| self.any_covers(env, arms, ids, later)),
            Pat::Struct(..) => self.any_covers(env, arms, &self.structs, later),
            Pat::Abs(_, id, _) => self
                .abstracts
                .get(id)
                .is_some_and(|ids| self.any_covers(env, arms, ids, later)),
            Pat::Elems { list, elems, open, .. } => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later)
                {
                    return true;
                }
                open.is_none()
                    && (self
                        .elems_exact
                        .get(&(*list, elems.len()))
                        .is_some_and(|ids| self.any_covers(env, arms, ids, later))
                        || self.any_covers(
                            env,
                            arms,
                            &self.elems_prefix[*list as usize],
                            later,
                        )
                        || self.any_covers(
                            env,
                            arms,
                            &self.elems_suffix[*list as usize],
                            later,
                        ))
            }
            Pat::ElemsPrefix { list, elems, .. } => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later)
                {
                    return true;
                }
                self.any_covers(env, arms, &self.elems_prefix[*list as usize], later)
            }
            Pat::ElemsSuffix { list, elems, .. } => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later)
                {
                    return true;
                }
                self.any_covers(env, arms, &self.elems_suffix[*list as usize], later)
            }
            Pat::Test(_, inner) => self.covered_by_nontest(env, arms, inner, later),
            Pat::Or(qs) => qs
                .first()
                .is_some_and(|first| self.covered_by_nontest(env, arms, first, later)),
            Pat::Whole(..) => unreachable!(),
        }
    }

    fn covered_by_tests(&self, env: &Env, arms: &[Arm], q: &Pat, later: &Pat) -> bool {
        if self.any_covers(env, arms, &self.tests_general, later) {
            return true;
        }
        let head = match q.strip_whole() {
            Pat::Test(u, _) => match type_head(u) {
                Some(h) => Some(h),
                None => return self.any_covers(env, arms, &self.all_tests, later),
            },
            Pat::Variant(_, tag, ps) => Some(TypeHead::Variant(tag.clone(), ps.len())),
            Pat::Tuple(_, ps) => Some(TypeHead::Tuple(ps.len())),
            Pat::Struct(..) => Some(TypeHead::Struct),
            Pat::Abs(_, id, _) => Some(TypeHead::Abstract(*id)),
            Pat::Elems { list: false, .. }
            | Pat::ElemsPrefix { list: false, .. }
            | Pat::ElemsSuffix { list: false, .. } => Some(TypeHead::Array),
            Pat::Elems { list: true, .. }
            | Pat::ElemsPrefix { list: true, .. }
            | Pat::ElemsSuffix { list: true, .. } => Some(TypeHead::List),
            Pat::Lit(lit, _) | Pat::LitVal(lit, _) => type_head(lit),
            Pat::Or(qs) => {
                return qs
                    .first()
                    .is_some_and(|first| self.covered_by_tests(env, arms, first, later));
            }
            Pat::Any(_) | Pat::Bool(..) => None,
            Pat::Whole(..) => unreachable!(),
        };
        head.and_then(|h| self.tests_by_head.get(&h))
            .is_some_and(|ids| self.any_covers(env, arms, ids, later))
    }

    // CR claude for claude: [bug/low] An arm that only several earlier arms take
    // together passes over an unannotated parameter with a catch-all below it:
    // `[] => 0, [.., v] => 1, [] | [.., _] => 2, _ => 3`, `` `A => 0, `B => 1,
    // `A | `B => 2, _ => 3 `` and `[] => 0, [_] => 1, [_, _, ..] => 2, [a, ..] => 3,
    // _ => 4` check, and each is refused with the parameter's type written.
    // `[1] => 0, [2] => 1, [1] | [2] => 2` passes even then. Every build so far does
    // this. For the or-patterns, take a later `Pat::Or` as covered where each of its
    // alternatives is. The ladder of lengths needs the lengths the earlier slice arms
    // take counted here. probe:
    // design/review-2026-12-26/repro/fix27-g-dead-arm-taken-by-several.gx
    // (fix27-g-03)
    fn is_covered(&self, env: &Env, arms: &[Arm], later: &Pat) -> bool {
        if self.has_any {
            return true;
        }
        if self.any_covers(env, arms, &self.ors, later) {
            return true;
        }
        let q = later.strip_whole();
        if let Pat::Or(qs) = q
            && qs.is_empty()
        {
            return self.has_unguarded;
        }
        self.covered_by_nontest(env, arms, q, later)
            || self.covered_by_tests(env, arms, q, later)
    }
}

impl Solving {
    /// The pattern of an arm that writes the test `t` over the structure
    /// `inner`. A variable the test writes, or `_`, stands for whatever is
    /// there: the test admits anything in its place, and the variable
    /// takes what the arm is given. `whole` is a cell for the arm's whole
    /// value, used where the structure names none.
    pub fn tested(
        &mut self,
        env: &Env,
        t: &Type,
        inner: Pat,
        whole: TVar,
    ) -> Result<Pat> {
        if let Some(v) = t.first_rigid(&|_| true) {
            bail!(
                "a test cannot name a declared type variable ('{}): write `_` there, and the name takes the value's own type",
                v.name()
            )
        }
        let t = map_parts(t, &mut |t| {
            (matches!(t, Type::Bottom) || matches!(t, Type::Settled(s) if s.is_bottom()))
                .then_some(Type::Any)
        });
        let test = super::map_cells(&t, &mut |_| Some(Type::Any));
        let whole = match &inner {
            Pat::Any(Some(v)) => v.clone(),
            _ => whole,
        };
        self.constrain(env, &Type::TVar(whole.clone()), &t)?;
        Ok(match &inner {
            Pat::Any(Some(_)) => Pat::Test(test, Box::new(inner)),
            _ => Pat::Test(test, Box::new(Pat::Whole(whole, Box::new(inner)))),
        })
    }

    /// A select of `arms`, written at `at`: a use to register on its
    /// scrutinee.
    pub fn select(&mut self, arms: Vec<Arm>, at: ArcStr) -> usize {
        let hit = vec![false; arms.len()];
        let made = self.site();
        let id = self.selects.len();
        self.selects.push(Select {
            template: Arc::new(Template { arms, at, let_pattern: None }),
            hit,
            routed: false,
            instance: false,
            made,
            waiting: vec![],
            residue_cells: SmallVec::new(),
            seen: vec![],
            scrutinees: vec![],
            written: None,
            sites: None,
        });
        id
    }

    /// Mark the one-arm select `id` a `let`'s destructuring of the pattern
    /// `written`, `annotated` if the `let` writes a type.
    pub fn destructure_written(&mut self, id: usize, written: ArcStr, annotated: bool) {
        Arc::make_mut(&mut self.selects[id].template).let_pattern =
            Some((written, annotated));
        self.touch_select(id);
    }

    /// Name the arms of the select `id` as they are written.
    pub fn name_arms(&mut self, id: usize, written: Arc<[ArcStr]>, sites: Arc<[Expr]>) {
        self.selects[id].written = Some(written);
        self.selects[id].sites = Some(sites)
    }

    /// A copy of the select `of` for an instance of the generic
    /// definition it is in, each cell its patterns bind through `f`,
    /// reusing an existing copy in `dedup` when the copied template shares
    /// the same source site and copied binders.
    pub(super) fn select_copy_dedup(
        &mut self,
        of: &Arc<Template>,
        dedup: &mut AHashMap<SelectCopyKey, usize>,
        f: &mut dyn FnMut(&mut Self, &TVar) -> TVar,
    ) -> usize {
        let arms: Vec<Arm> = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_cells(&mut |v| f(self, v)),
                guarded: a.guarded,
            })
            .collect();
        self.finish_select_copy(arms, &of.at, &of.let_pattern, dedup)
    }

    /// A copy of the select `of` for an instance of the generic
    /// definition it is in, each cell its patterns bind through `f`.
    #[cfg(test)]
    pub(super) fn select_copy(
        &mut self,
        of: &Template,
        f: &mut dyn FnMut(&mut Self, &TVar) -> TVar,
    ) -> usize {
        let arms: Vec<Arm> = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_cells(&mut |v| f(self, v)),
                guarded: a.guarded,
            })
            .collect();
        let new = self.select(arms, of.at.clone());
        if let Some((written, annotated)) = &of.let_pattern {
            self.destructure_written(new, written.clone(), *annotated);
        }
        self.selects[new].instance = true;
        self.selects[new].made = self.site();
        new
    }

    /// Copy a sealed `Template<SchemeBind>` into a live `Select` for an
    /// instance of the scheme it belongs to, deduplicating across `Use::Routed`
    /// and `Left::Waiting` copies of one template within one instantiation.
    pub(super) fn select_copy_scheme_dedup<C>(
        &mut self,
        of: &Arc<Template<crate::typ::SchemeBind>>,
        dedup: &mut AHashMap<SelectCopyKey, usize>,
        cx: &mut C,
        mut ft: impl FnMut(&mut Self, &mut C, &Type) -> Type,
        mut fb: impl FnMut(&mut Self, &mut C, &crate::typ::SchemeBind) -> TVar,
    ) -> usize {
        let arms: Vec<Arm> = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_vars(
                    &mut (&mut *self, &mut *cx),
                    &mut |(s, c), ty| ft(s, c, ty),
                    &mut |(s, c), b| fb(s, c, b),
                ),
                guarded: a.guarded,
            })
            .collect();
        self.finish_select_copy(arms, &of.at, &of.let_pattern, dedup)
    }

    fn finish_select_copy(
        &mut self,
        arms: Vec<Arm>,
        at: &ArcStr,
        let_pattern: &Option<LetPattern>,
        dedup: &mut AHashMap<SelectCopyKey, usize>,
    ) -> usize {
        let mut binders: SmallVec<[TVar; 4]> = SmallVec::new();
        for a in &arms {
            a.pat.cells(&mut binders);
        }
        let key = SelectCopyKey {
            at: at.clone(),
            let_pattern: let_pattern.clone(),
            arms_len: arms.len(),
            binders: binders.iter().map(TVar::cell_addr).collect(),
        };
        if let Some(&existing) = dedup.get(&key) {
            return existing;
        }
        let new = self.select(arms, at.clone());
        if let Some((written, annotated)) = let_pattern {
            self.destructure_written(new, written.clone(), *annotated);
        }
        self.selects[new].instance = true;
        self.selects[new].made = self.site();
        dedup.insert(key, new);
        new
    }

    /// The select `of` as written, each cell its patterns bind through
    /// `f`: the select of a copy of the scheme it is in.
    pub(super) fn template_copy(
        &mut self,
        of: &Template,
        f: &mut dyn FnMut(&mut Self, &TVar) -> TVar,
    ) -> Arc<Template> {
        let arms = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_cells(&mut |v| f(self, v)),
                guarded: a.guarded,
            })
            .collect();
        Arc::new(Template {
            arms,
            at: of.at.clone(),
            let_pattern: of.let_pattern.clone(),
        })
    }

    /// The cells a select's patterns bind.
    pub(super) fn select_cells(&self, id: usize) -> SmallVec<[TVar; 4]> {
        let mut out = SmallVec::new();
        self.selects[id].template.cells(&mut out);
        out
    }

    /// Open cells a pending select waits on: its scrutinees, waiting values,
    /// and unresolved residue cells.
    pub(super) fn select_ins(&self, id: usize) -> SmallVec<[TVar; 4]> {
        let s = &self.selects[id];
        let mut ins = SmallVec::new();
        for t in s.scrutinees.iter().chain(s.waiting.iter()) {
            super::cells_of(t, false, &mut ins);
        }
        ins.extend(s.residue_cells.iter().filter(|v| v.is_open()).cloned());
        ins
    }

    /// Whether select `id` can still produce values into its pattern
    /// binders: it has values waiting to route, or it has not routed yet
    /// and still has an open scrutinee or residue cell.
    pub(super) fn select_pending(&self, id: usize) -> bool {
        let s = &self.selects[id];
        !s.waiting.is_empty() || (!s.routed && !self.select_ins(id).is_empty())
    }

    // CR claude for claude: [bug/low] (rev1227-27) leaves some dead arms accepted. `let
    // dbl = |s: {f: i64}| s.f + s.f; let g = |s| (dbl(s), select s.f { null as _ => 0,
    // v => v }); g({f: 1})` passes with its null arm, and is refused when `dbl`'s
    // parameter is untyped. A select over `once(x)`, over `let y = x`, or over `x[0]$`
    // beside a helper that takes an `Array<i64>` passes too. Every build so far does
    // this. probe: design/review-2026-12-26/repro/rev1228-40-dead-null-arm-left.gx
    // (rev1228-40)
    /// An arm of a select that nothing reaches.
    pub(super) fn dead_arms(&self, env: &Env) -> Result<()> {
        let judged = |s: &Select| s.routed && !s.instance && s.waiting.is_empty();
        let named = |s: &Select, i: usize| match s.written.as_ref().and_then(|w| w.get(i))
        {
            Some(w) => format_compact!("{w}"),
            None => format_compact!("{}", i + 1),
        };
        // an arm an earlier one takes whole by its structure is dead
        // whatever the scrutinee turns out to be
        for s in self.selects.iter().filter(|s| !judged(s) && !s.instance) {
            let arms = &s.template.arms;
            let mut index = CoverIndex::new();
            for (j, later) in arms.iter().enumerate() {
                if index.is_covered(env, arms, &later.pat) {
                    return Err(s.at_arm(
                        Some(j),
                        anyhow!(
                            "pattern {} will never match: nothing reaches it ({}; an \
                             earlier arm takes every value it would)",
                            named(s, j),
                            s.template.at
                        ),
                    ));
                }
                if !later.guarded {
                    index.insert(j, &later.pat);
                }
            }
        }
        // an instance's arm nothing reaches is no dead arm: another
        // instance may reach it
        for s in self.selects.iter().filter(|s| !s.instance) {
            let arms = &s.template.arms;
            let mut hit = s.hit.clone();
            // what the select was given, or stands to be: a part nothing
            // decided reaches the arms anything within its bound does, so
            // an arm nothing reaches here no instance reaches. A judged
            // select routed what holds no cell already
            let mut met = judged(s);
            let mut stands: Vec<Type> = vec![];
            let mut opened_schemes: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            for t in s.scrutinees.iter().chain(s.waiting.iter()).map(deep) {
                if judged(s) && !t.has_unbound() {
                    continue;
                }
                // CR claude for claude: [bug/medium] A dead arm is accepted when the
                // function also returns the scrutinee. In `|ev| { let mut st = `Menu;
                // st <- ev ~ `Edit; let view = select st { `Menu => 1, `Edti => 2, _ =>
                // 3 }; (st, view) }` the arm `Edti` passes (so it does with a plain
                // `let st = `Menu`); return `view` alone, annotate `st`, or write the
                // statements at top level and it is refused. Returning `st` makes its
                // type a scheme variable with lower bounds only, which no call can
                // widen, but opening it here lets it stand for anything within its
                // upper bound, so every arm counts as reached, and instances are not
                // judged. Take a scheme variable that no parameter and no writable
                // reference of the function's type reaches at the union of its lower
                // bounds, and open only those a call can widen: a returned `&mut st` is
                // one (`*r <- `Edti` by the caller reaches the arm) and must stay
                // accepted. The decision `copy_frozen` and `compute_frozen` make is
                // close but bars every variable a select reads, which is every one of
                // these. probe:
                // design/review-2026-12-26/repro/x-typecheck-bounds-dead-arm-state-returned.gx
                // (x-typecheck-bounds-03)
                let t = if t.has_scheme() {
                    crate::typ::scheme::open_schemes_raw(
                        &t,
                        crate::typ::tvar::Level::GENERIC,
                        false,
                        &mut opened_schemes,
                    )
                } else {
                    t
                };
                let initial = self.expand(env, &normalize_sets(&t));
                if nothing(&initial) {
                    continue;
                }
                met = true;
                stands.push(t);
                let mut reach = Reach::from_rem(env, Rem::Plain(initial));
                for (i, arm) in arms.iter().enumerate() {
                    if reach.is_empty() {
                        break;
                    }
                    let (part, _) = self
                        .route_reach(env, &arm.pat, arm.guarded, &mut reach)
                        .map_err(|e| s.at_arm(Some(i), e))?;
                    hit[i] |= !part.is_empty();
                }
            }
            if !met {
                continue;
            }
            // an arm an earlier unguarded arm takes whole by its test or
            // structure receives no value that arm left
            let mut index = CoverIndex::new();
            for (i, arm) in arms.iter().enumerate() {
                if index.is_covered(env, arms, &arm.pat) {
                    hit[i] = false;
                }
                if !arm.guarded {
                    index.insert(i, &arm.pat);
                }
            }
            if let Some(i) = hit.iter().position(|h| !h) {
                let _msg = crate::typ::tvar::Message::enter();
                let seen = match s.seen.is_empty() {
                    true => &stands,
                    false => &s.seen,
                };
                let seen: Vec<String> =
                    seen.iter().map(|t| deep(t).to_string()).collect();
                let (at, seen) = (&s.template.at, seen.join(" | "));
                let arm = named(s, i);
                // an arm above whose test is not this one's but takes its
                // values, the two of one runtime form; an arm with no test
                // is left none of a member such a test took
                let above = |t: &Type| {
                    arms[..i].iter().filter(|a| !a.guarded).find_map(|a| {
                        let u = a.pat.written_test()?;
                        match u.contains(env, t) {
                            Ok(false) => u.test_rep_collision(env, t),
                            _ => None,
                        }
                    })
                };
                let members = || {
                    s.seen.iter().flat_map(|t| match t {
                        Type::Set(ms) => &ms[..],
                        t => std::slice::from_ref(t),
                    })
                };
                let taken = match arms[i].pat.written_test() {
                    Some(t) => above(t),
                    None => members().filter(|m| !m.has_free()).find_map(above),
                };
                let e = match arms[i].pat.blind(env, false) {
                    _ if let Some(c) = taken => {
                        let untold = c.untold("the test of an arm above");
                        anyhow!("pattern {arm} will never match: {untold} ({at})")
                    }
                    Some(name) => anyhow!(
                        "pattern {arm} takes nothing: a name over the whole of a {name} \
                         needs its instance, as no one type holds every {name} (its \
                         payload holds a parameter under a writable reference, a \
                         function's argument or an abstract type); write the instance \
                         in a type test, `{name}<T> as ..`, or name the payload's \
                         parts alone ({at}; the value is {seen})"
                    ),
                    None => anyhow!(
                        "pattern {arm} will never match: nothing reaches it ({at}; the \
                         value is {seen})"
                    ),
                };
                return Err(s.at_arm(Some(i), e));
            }
        }
        Ok(())
    }

    pub(super) fn rollback_select_undo(&mut self, u: SelectUndo) {
        match u {
            SelectUndo::Waiting(id) => {
                if let Some(s) = self.selects.get_mut(id) {
                    s.waiting.pop();
                }
            }
            SelectUndo::Residue(id) => {
                if let Some(s) = self.selects.get_mut(id) {
                    s.residue_cells.pop();
                }
            }
            SelectUndo::Routed(id) => {
                if let Some(s) = self.selects.get_mut(id) {
                    s.routed = false;
                }
            }
            SelectUndo::Seen(id) => {
                if let Some(s) = self.selects.get_mut(id) {
                    s.seen.pop();
                }
            }
            SelectUndo::Hit(id, arm) => {
                if let Some(s) = self.selects.get_mut(id)
                    && let Some(h) = s.hit.get_mut(arm)
                {
                    *h = false;
                }
            }
            SelectUndo::Scrutinee(id) => {
                if let Some(s) = self.selects.get_mut(id) {
                    s.scrutinees.pop();
                }
            }
        }
    }

    /// Have the select `id` know its scrutinee `t`.
    pub(super) fn select_scrutinee(&mut self, id: usize, t: Type) {
        if self.selects[id].scrutinees.iter().any(|prev| strictly_identical(prev, &t)) {
            return;
        }
        self.selects[id].scrutinees.push(t);
        self.touch_select(id);
        if self.attempts > 0 {
            self.select_undo.push(SelectUndo::Scrutinee(id));
        }
    }

    /// Have the select `id` wait on `t`.
    pub(super) fn select_wait(&mut self, id: usize, t: Type) {
        if self.selects[id].waiting.iter().any(|prev| strictly_identical(prev, &t)) {
            return;
        }
        self.selects[id].waiting.push(t);
        self.touch_select(id);
        if self.attempts > 0 {
            self.select_undo.push(SelectUndo::Waiting(id));
        }
    }
}

#[derive(PartialEq, Eq, Hash)]
pub(super) struct SelectCopyKey {
    at: ArcStr,
    let_pattern: Option<LetPattern>,
    arms_len: usize,
    binders: SmallVec<[usize; 4]>,
}

/// Undo entry for a mutation to an existing [`Select`] recorded while
/// `Solving::attempts > 0` so failed speculative probes roll back cleanly.
#[derive(Clone, Copy)]
pub(super) enum SelectUndo {
    Waiting(usize),
    Residue(usize),
    Routed(usize),
    Seen(usize),
    Hit(usize, usize),
    Scrutinee(usize),
}
