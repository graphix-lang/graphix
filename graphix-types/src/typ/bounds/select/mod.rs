//! Narrowing. A select is one use of its scrutinee: each decided type that
//! reaches the scrutinee is passed down the arms, each arm keeps the part
//! its pattern admits and binds its names to that part, and what the last
//! arm leaves must be nothing. A pattern tests only what is written in it,
//! and a test admits what the run time cannot tell from it.

mod narrow;
mod route;
#[cfg(test)]
mod test;

pub(super) use narrow::Walks;

use super::{Solving, deep, placed, rep, union_of};
use crate::{
    Gc, GcSlice,
    env::Env,
    expr::{At, Expr, WrittenAt},
    gc::Trace,
    stack::ensure_sufficient,
    typ::{AbstractId, TVar, Type, node_addr, setops::strictly_identical},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use route::{Reach, looked, pat_target};
use smallvec::SmallVec;
use std::fmt::Write;
use triomphe::Arc;

#[derive(Clone, Debug, Trace)]
pub enum Pat {
    /// Admits everything; binds it where named.
    Any(Option<TVar>),
    /// A run-time type test, then a structure.
    Test(Type, Box<Pat>),
    /// A literal of a primitive type: `whole` where the literal is every
    /// value of the type (`null`).
    Lit(Type, bool),
    /// A literal carrying its exact value so duplicate literals are detected
    /// structurally; `Value::Null` is whole for `null`.
    LitVal(Type, #[trace(ignore)] Value),
    Tuple(Option<TVar>, Vec<Pat>),
    Variant(Option<TVar>, ArcStr, Vec<Pat>),
    /// The named fields; `exhaustive` where the pattern names every field.
    Struct(Option<TVar>, Vec<(ArcStr, Pat)>, bool),
    /// An array or list by its elements: the whole, the elements written,
    /// and the name of the run the pattern leaves open, if it leaves one.
    Elems {
        all: Option<TVar>,
        list: bool,
        elems: Vec<Pat>,
        open: Option<Option<TVar>>,
    },
    /// An array or list by a prefix of its elements and an open tail.
    ElemsPrefix {
        all: Option<TVar>,
        list: bool,
        elems: Vec<Pat>,
        tail: Option<TVar>,
    },
    /// An array or list by an open head and a suffix of its elements.
    ElemsSuffix {
        all: Option<TVar>,
        list: bool,
        head: Option<TVar>,
        elems: Vec<Pat>,
    },
    Or(Vec<Pat>),
    /// An abstract type's constructor around what it holds.
    Abs(Option<TVar>, AbstractId, Box<Pat>),
    /// A pattern, and a cell that takes the whole of what it admits.
    Whole(TVar, Box<Pat>),
}

impl Drop for Pat {
    fn drop(&mut self) {
        if matches!(self, Pat::Any(_) | Pat::Lit(_, _) | Pat::LitVal(_, _)) {
            return;
        }
        let mut stack: LPooled<Vec<Pat>> = LPooled::take();
        let push_children = |p: &mut Pat, stack: &mut Vec<Pat>| match p {
            Pat::Any(_) | Pat::Lit(_, _) | Pat::LitVal(_, _) => {}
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
    ) -> Option<(&Option<TVar>, bool, &[Pat], Option<Option<&TVar>>, bool)> {
        match self {
            Pat::Elems { all, list, elems, open } => {
                Some((all, *list, elems, open.as_ref().map(|o| o.as_ref()), false))
            }
            Pat::ElemsPrefix { all, list, elems, tail } => {
                Some((all, *list, elems, Some(tail.as_ref()), false))
            }
            Pat::ElemsSuffix { all, list, head, elems } => {
                Some((all, *list, elems, Some(head.as_ref()), true))
            }
            _ => None,
        }
    }

    /// Whether every value `other` admits, this pattern admits, whatever
    /// the scrutinee's type: its structure alone takes all of `other`'s.
    /// Slice coverage runs only when `judged` so unannotated polymorphic
    /// slice ladders stay allowed until a concrete scrutinee is judged.
    fn covers(&self, env: &Env, other: &Pat, judged: bool) -> bool {
        ensure_sufficient(|| match (self, other) {
            (Pat::Whole(_, p), q) => p.covers(env, q, judged),
            (p, Pat::Whole(_, q)) => p.covers(env, q, judged),
            (Pat::Any(_), _) => true,
            (Pat::Or(ps), q) if ps.iter().any(|p| p.covers(env, q, judged)) => true,
            (p, Pat::Or(qs)) => qs.iter().all(|q| p.covers(env, q, judged)),
            (Pat::Test(t, p), Pat::Test(u, q)) => {
                t.contains(env, u).unwrap_or(false) && p.covers(env, q, judged)
            }
            (Pat::Test(t, p), q) => {
                (matches!(t, Type::Any)
                    || q.admits()
                        .is_some_and(|u| t.contains(env, &unsplit(&u)).unwrap_or(false)))
                    && p.covers(env, q, judged)
            }
            (p, Pat::Test(_, q)) => p.covers(env, q, judged),
            (Pat::Lit(t, true), Pat::Lit(u, true) | Pat::LitVal(u, _)) => t == u,
            (Pat::LitVal(t, v), Pat::Lit(u, true)) => matches!(v, Value::Null) && t == u,
            (Pat::LitVal(t, v1), Pat::LitVal(u, v2)) => t == u && v1 == v2,
            (Pat::Tuple(_, ps), Pat::Tuple(_, qs)) => {
                ps.len() == qs.len()
                    && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q, judged))
            }
            (Pat::Variant(_, a, ps), Pat::Variant(_, b, qs)) => {
                a == b
                    && ps.len() == qs.len()
                    && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q, judged))
            }
            (Pat::Struct(_, fs, exhaustive), Pat::Struct(_, gs, other_exhaustive)) => {
                (!exhaustive || (*other_exhaustive && fs.len() == gs.len()))
                    && fs.iter().all(|(n, p)| {
                        gs.iter()
                            .find(|(m, _)| m == n)
                            .is_some_and(|(_, q)| p.covers(env, q, judged))
                    })
            }
            (p, q)
                if judged
                    && let Some((l1, s1, ps)) = p.slice_parts()
                    && let Some((l2, s2, qs)) = q.slice_parts()
                    && l1 == l2 =>
            {
                match (s1, s2) {
                    (SliceSide::Exact, SliceSide::Exact) => {
                        ps.len() == qs.len()
                            && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q, judged))
                    }
                    (SliceSide::Exact, _) => false,
                    (SliceSide::Prefix, SliceSide::Exact | SliceSide::Prefix) => {
                        ps.len() <= qs.len()
                            && ps.iter().zip(qs).all(|(p, q)| p.covers(env, q, judged))
                    }
                    (SliceSide::Suffix, SliceSide::Exact | SliceSide::Suffix) => {
                        ps.len() <= qs.len()
                            && ps
                                .iter()
                                .zip(&qs[qs.len() - ps.len()..])
                                .all(|(p, q)| p.covers(env, q, judged))
                    }
                    (SliceSide::Open | SliceSide::Prefix | SliceSide::Suffix, _) => {
                        ps.len() <= qs.len() && ps.iter().all(|p| p.takes_all())
                    }
                }
            }
            (Pat::Abs(_, a, p), Pat::Abs(_, b, q)) => a == b && p.covers(env, q, judged),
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
    pub(super) fn map_cells(&self, f: &mut dyn FnMut(&TVar) -> TVar) -> Pat {
        ensure_sufficient(|| {
            let named =
                |v: &Option<TVar>, f: &mut dyn FnMut(&TVar) -> TVar| v.as_ref().map(f);
            let all = |ps: &[Pat], f: &mut dyn FnMut(&TVar) -> TVar| -> Vec<Pat> {
                ps.iter().map(|p| p.map_cells(f)).collect()
            };
            match self {
                Pat::Any(v) => Pat::Any(named(v, f)),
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

    /// The widest type the pattern admits, the bound a test puts on a
    /// scrutinee nothing has decided; none where it admits anything.
    pub fn admits(&self) -> Option<Type> {
        ensure_sufficient(|| {
            let all = |ps: &[Pat]| -> GcSlice<Type> {
                GcSlice::from_iter(ps.iter().map(|p| p.admits().unwrap_or(Type::Any)))
            };
            match self {
                Pat::Any(_) | Pat::Struct(_, _, false) | Pat::Abs(..) => None,
                Pat::Test(t, _) | Pat::Lit(t, _) | Pat::LitVal(t, _) => Some(t.clone()),
                Pat::Tuple(_, ps) => Some(Type::Tuple(all(ps))),
                Pat::Variant(_, tag, ps) => {
                    Some(Type::Variant(tag.clone(), all(ps), WrittenAt::default()))
                }
                Pat::Struct(_, fs, true) => {
                    Some(Type::Struct(GcSlice::from_iter(fs.iter().map(|(n, p)| {
                        (n.clone(), p.admits().unwrap_or(Type::Any), WrittenAt::default())
                    }))))
                }
                Pat::Elems { list: false, .. }
                | Pat::ElemsPrefix { list: false, .. }
                | Pat::ElemsSuffix { list: false, .. } => {
                    Some(Type::Array(Gc::new(Type::Any)))
                }
                Pat::Elems { list: true, .. }
                | Pat::ElemsPrefix { list: true, .. }
                | Pat::ElemsSuffix { list: true, .. } => {
                    Some(Type::List(Gc::new(Type::Any)))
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
            Pat::Any(v) => {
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
                Pat::Any(_) | Pat::Lit(..) | Pat::LitVal(..) => None,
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

#[derive(Clone, Debug, Trace)]
pub struct Arm {
    pub pat: Pat,
    pub guarded: bool,
}

/// Inside a select `bool` is the union of two tags, so that `true` and
/// `false` arms each take their half.
pub const TRUE: ArcStr = literal!("#true");

pub const FALSE: ArcStr = literal!("#false");

fn tag(name: &ArcStr, parts: impl IntoIterator<Item = Type>) -> Type {
    Type::Variant(name.clone(), GcSlice::from_iter(parts), WrittenAt::default())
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
        done: &mut AHashMap<usize, Option<Type>>,
    ) -> Option<Type> {
        ensure_sufficient(|| {
            let key = node_addr(t);
            if let Some(mapped) = key.and_then(|k| done.get(&k)) {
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
                        let same = |a: &Type, b: &Type| match (node_addr(a), node_addr(b))
                        {
                            (Some(x), Some(y)) => x == y,
                            _ => strictly_identical(a, b),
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
            if let Some(k) = key {
                done.insert(k, mapped.clone());
            }
            mapped
        })
    }
    go(t, f, &mut LPooled::take()).unwrap_or_else(|| t.clone())
}

pub fn split(t: &Type) -> Type {
    map_parts(t, &mut |t| match t {
        Type::Primitive(p) if p.contains(Typ::Bool) => {
            let halves = [tag(&TRUE, []), tag(&FALSE, [])];
            Some(union_of([Type::Primitive(*p & !Typ::Bool)].into_iter().chain(halves)))
        }
        _ => None,
    })
}

pub fn unsplit(t: &Type) -> Type {
    map_parts(t, &mut |t| match t {
        Type::Variant(name, _, _) if *name == TRUE || *name == FALSE => {
            Some(Type::Primitive(Typ::Bool.into()))
        }
        t => lengths(t)
            .map(|(_, _, inner)| inner)
            .or_else(|| payload_left(t).map(|(whole, _)| whole))
            .or_else(|| elems_left(t).map(|(array, ..)| array))
            .or_else(|| elems_open_left(t).map(|(array, ..)| array))
            .or_else(|| within_left(t).map(|(var, _)| var))
            .map(|inner| unsplit(&inner)),
    })
}

/// Inside a select, the values of a declared variable that earlier arms
/// left: those in the second type, a part of its bound. Written as a
/// variant around the variable and that part.
const WITHIN: &str = "#within";

fn within_left(t: &Type) -> Option<(Type, Type)> {
    match t {
        Type::Variant(name, ts, _) if name.as_str() == WITHIN && ts.len() == 2 => {
            Some((ts[0].clone(), ts[1].clone()))
        }
        _ => None,
    }
}

/// Inside a select, the arrays of one length that earlier arms left:
/// those whose elements, as a tuple of that length, are of the second
/// type. Written as a variant around the array type and the tuples.
const ELEMS: &str = "#elems:";

fn elems_left(t: &Type) -> Option<(Type, usize, Type)> {
    match t {
        Type::Variant(name, ts, _) if name.starts_with(ELEMS) && ts.len() == 2 => {
            Some((ts[0].clone(), name[ELEMS.len()..].parse().ok()?, ts[1].clone()))
        }
        _ => None,
    }
}

fn elems(array: &Type, n: usize, tuples: Type) -> Type {
    match nothing(&tuples) {
        true => Type::Bottom,
        false => {
            let name = format_compact!("{ELEMS}{n}");
            tag(&ArcStr::from(name.as_str()), [array.clone(), tuples])
        }
    }
}

/// Inside a select, the arrays of length `>= p + s` (and `< from`, excluding
/// lengths in `taken`) that earlier open-run arms left: those whose first `p`
/// and last `s` elements belong, as a `(p + s)`-tuple, to the second type.
const ELEMS_OPEN: &str = "#elems_open:";

fn elems_open_left(t: &Type) -> Option<(Type, u64, usize, usize, usize, Type)> {
    match t {
        Type::Variant(name, ts, _) if name.starts_with(ELEMS_OPEN) && ts.len() == 2 => {
            let mut parts = name[ELEMS_OPEN.len()..].split(':');
            let taken: u64 = parts.next()?.parse().ok()?;
            let from: usize = parts.next()?.parse().ok()?;
            let p: usize = parts.next()?.parse().ok()?;
            let s: usize = parts.next()?.parse().ok()?;
            Some((ts[0].clone(), taken, from, p, s, ts[1].clone()))
        }
        _ => None,
    }
}

fn elems_open(
    array: &Type,
    taken: u64,
    from: usize,
    p: usize,
    s: usize,
    tuples: Type,
) -> Type {
    let min_len = p + s;
    let empty_elem = match array {
        Type::Array(e) | Type::List(e) => nothing(&plain((**e).clone())),
        _ => false,
    };
    if nothing(&tuples)
        || min_len >= from
        || (empty_elem && (from == 0 || min_len > 0 || taken & 1 == 1))
        || (from <= 64 && (min_len..from).all(|k| taken >> k & 1 == 1))
    {
        return Type::Bottom;
    }
    let name = format_compact!("{ELEMS_OPEN}{taken}:{from}:{p}:{s}");
    tag(&ArcStr::from(name.as_str()), [array.clone(), tuples])
}

/// Inside a select, the values of an abstract type that earlier arms
/// left: those whose payload is of the second type. Written as a variant
/// around the abstract type and what is left of its payload.
const PAYLOAD: &str = "#payload";

fn payload_left(t: &Type) -> Option<(Type, Type)> {
    match t {
        Type::Variant(name, ts, _) if name.as_str() == PAYLOAD && ts.len() == 2 => {
            Some((ts[0].clone(), ts[1].clone()))
        }
        _ => None,
    }
}

/// Inside a select, the arrays of a type that earlier arms left: those
/// whose length is not in `taken` (a bit per length under 64) and is under
/// `from`. Written as a variant around the array type.
const LENGTHS: &str = "#lengths:";

fn lengths(t: &Type) -> Option<(u64, usize, Type)> {
    match t {
        Type::Variant(name, ts, _) if name.starts_with(LENGTHS) && ts.len() == 1 => {
            let (taken, from) = name[LENGTHS.len()..].split_once(':')?;
            Some((taken.parse().ok()?, from.parse().ok()?, ts[0].clone()))
        }
        _ => None,
    }
}

fn left(array: &Type, taken: u64, from: usize) -> Type {
    let empty = match array {
        Type::Array(e) | Type::List(e) => nothing(&plain((**e).clone())),
        _ => false,
    };
    if empty && (from == 0 || taken & 1 == 1) {
        return Type::Bottom;
    }
    match (taken, from) {
        (0, usize::MAX) => array.clone(),
        (taken, from) if from <= 64 && (0..from).all(|n| taken >> n & 1 == 1) => {
            Type::Bottom
        }
        (taken, from) => {
            let name = format_compact!("{LENGTHS}{taken}:{from}");
            tag(&ArcStr::from(name.as_str()), [array.clone()])
        }
    }
}

fn plain(t: Type) -> Type {
    lengths(&t)
        .map(|l| l.2)
        .or_else(|| payload_left(&t).map(|p| p.0))
        .or_else(|| elems_left(&t).map(|e| e.0))
        .or_else(|| elems_open_left(&t).map(|e| e.0))
        .or_else(|| within_left(&t).map(|w| w.0))
        .unwrap_or(t)
}

fn is_bool_half(t: &Type, half: &ArcStr) -> bool {
    matches!(t, Type::Variant(name, ts, _) if *name == *half && ts.is_empty())
}

/// Recombine `[#true, #false]` pairs back into `bool` bottom-up so untouched
/// booleans print as `bool` while narrowed halves print as `true`/`false`.
fn rejoin_bools(t: &Type) -> Type {
    fn go(t: &Type) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::Set(ms) => {
                let mut parts: SmallVec<[Type; 4]> =
                    ms.iter().map(|m| go(m).unwrap_or_else(|| m.clone())).collect();
                let has_true = parts.iter().any(|m| is_bool_half(m, &TRUE));
                let has_false = parts.iter().any(|m| is_bool_half(m, &FALSE));
                if has_true && has_false {
                    parts.retain(|m| !is_bool_half(m, &TRUE) && !is_bool_half(m, &FALSE));
                    parts.push(Type::Primitive(Typ::Bool.into()));
                    return Some(union_of(parts));
                }
                let changed =
                    parts.iter().zip(ms.iter()).any(|(a, b)| !strictly_identical(a, b));
                changed.then(|| union_of(parts))
            }
            t => t.cow_children(&mut go),
        })
    }
    go(t).unwrap_or_else(|| t.clone())
}

fn has_select_marker(t: &Type) -> bool {
    fn go(t: &Type) -> bool {
        ensure_sufficient(|| match t {
            Type::Variant(name, ts, _) => {
                if *name == TRUE
                    || *name == FALSE
                    || name.as_str() == WITHIN
                    || name.as_str() == PAYLOAD
                    || name.starts_with(LENGTHS)
                    || name.starts_with(ELEMS)
                    || name.starts_with(ELEMS_OPEN)
                {
                    return true;
                }
                ts.iter().any(go)
            }
            Type::Set(ms) | Type::Tuple(ms) => ms.iter().any(go),
            Type::Struct(fs) => fs.iter().any(|(_, t, _)| go(t)),
            Type::Array(e) | Type::List(e) | Type::Error(e) | Type::ByRef(_, e) => go(e),
            _ => false,
        })
    }
    go(t)
}

fn fmt_underscores(
    open: &str,
    close: &str,
    count: usize,
    trailing_dots: bool,
) -> CompactString {
    let mut s = CompactString::from(open);
    for i in 0..count {
        if i > 0 {
            s.push_str(", ");
        }
        s.push('_');
    }
    if trailing_dots {
        if count > 0 {
            s.push_str(", ");
        }
        s.push_str("..");
    }
    s.push_str(close);
    s
}

fn fmt_slice_tuple(
    env: &Env,
    open: &str,
    close: &str,
    xs: &[Type],
    dots_at: Option<usize>,
) -> CompactString {
    let mut s = CompactString::from(open);
    let mut first = true;
    let push_sep = |s: &mut CompactString, first: &mut bool| {
        if !*first {
            s.push_str(", ");
        }
        *first = false;
    };
    for (i, x) in xs.iter().enumerate() {
        if dots_at == Some(i) {
            push_sep(&mut s, &mut first);
            s.push_str("..");
        }
        push_sep(&mut s, &mut first);
        s.push_str(&fmt_missing_part(env, x));
    }
    if dots_at == Some(xs.len()) {
        push_sep(&mut s, &mut first);
        s.push_str("..");
    }
    s.push_str(close);
    s
}

fn fmt_missing_part(env: &Env, t: &Type) -> CompactString {
    ensure_sufficient(|| {
        if !has_select_marker(t) {
            return format_compact!("{t}");
        }
        if is_bool_half(t, &TRUE) {
            return CompactString::const_new("true");
        }
        if is_bool_half(t, &FALSE) {
            return CompactString::const_new("false");
        }
        if let Some((taken, from, array)) = lengths(t) {
            let is_list = matches!(&array, Type::List(_));
            let (open, close) = if is_list { ("[<", ">]") } else { ("[", "]") };
            let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
            if from == usize::MAX {
                let tail_start =
                    if taken == 0 { 0 } else { (64 - taken.leading_zeros()) as usize };
                if tail_start == 0 {
                    return fmt_missing_part(env, &array);
                }
                for k in 0..tail_start {
                    if (taken >> k) & 1 == 0 {
                        parts.push(if k <= 8 {
                            fmt_underscores(open, close, k, false)
                        } else {
                            format_compact!(
                                "{} (length {k})",
                                fmt_missing_part(env, &array)
                            )
                        });
                    }
                }
                parts.push(if tail_start <= 8 {
                    fmt_underscores(open, close, tail_start, true)
                } else {
                    format_compact!(
                        "{} (length >= {tail_start})",
                        fmt_missing_part(env, &array)
                    )
                });
            } else if from <= 64 {
                for k in 0..from {
                    if (taken >> k) & 1 == 0 {
                        parts.push(if k <= 8 {
                            fmt_underscores(open, close, k, false)
                        } else {
                            format_compact!(
                                "{} (length {k})",
                                fmt_missing_part(env, &array)
                            )
                        });
                    }
                }
            }
            if parts.is_empty() {
                return fmt_missing_part(env, &array);
            }
            let mut out = CompactString::new("");
            for (i, p) in parts.iter().enumerate() {
                if i > 0 {
                    out.push_str(" | ");
                }
                out.push_str(p);
            }
            return out;
        }
        if let Some((array, _n, tuples)) = elems_left(t) {
            let is_list = matches!(&array, Type::List(_));
            let (open, close) = if is_list { ("[<", ">]") } else { ("[", "]") };
            let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
            let members = match &tuples {
                Type::Set(ms) => &ms[..],
                other => std::slice::from_ref(other),
            };
            for m in members {
                if let Type::Tuple(xs) = m {
                    parts.push(fmt_slice_tuple(env, open, close, xs, None));
                }
            }
            if !parts.is_empty() {
                let mut out = CompactString::new("");
                for (i, p) in parts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(" | ");
                    }
                    out.push_str(p);
                }
                return out;
            }
            return fmt_missing_part(env, &array);
        }
        if let Some((array, taken, from, p, s, tuples)) = elems_open_left(t) {
            let is_list = matches!(&array, Type::List(_));
            let (open, close) = if is_list { ("[<", ">]") } else { ("[", "]") };
            let min_len = p + s;
            let exact_only =
                from <= 64 && ((min_len + 1)..from).all(|k| (taken >> k) & 1 == 1);
            let dots = (!exact_only).then_some(p);
            let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
            let members = match &tuples {
                Type::Set(ms) => &ms[..],
                other => std::slice::from_ref(other),
            };
            for m in members {
                if let Type::Tuple(xs) = m {
                    parts.push(fmt_slice_tuple(env, open, close, xs, dots));
                }
            }
            if !parts.is_empty() {
                let mut out = CompactString::new("");
                for (i, p) in parts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(" | ");
                    }
                    out.push_str(p);
                }
                return out;
            }
            return fmt_missing_part(env, &array);
        }
        if let Some((whole, payload)) = payload_left(t) {
            if let Type::Abstract { id, .. } = &whole
                && let Some(made) = env.abstract_reps.get(id)
            {
                return format_compact!(
                    "{}({})",
                    made.name,
                    fmt_missing_part(env, &payload)
                );
            }
            return fmt_missing_part(env, &whole);
        }
        if let Some((var, _)) = within_left(t) {
            return format_compact!("{}", unsplit(&var));
        }
        match t {
            Type::Set(ms) => {
                let has_slice = ms.iter().any(|m| {
                    lengths(m).is_some()
                        || elems_left(m).is_some()
                        || elems_open_left(m).is_some()
                });
                let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
                for m in ms.iter() {
                    let s = fmt_missing_part(env, m);
                    if !parts.contains(&s) {
                        parts.push(s);
                    }
                }
                if parts.len() == 1 {
                    return parts.pop().unwrap();
                }
                let mut out = CompactString::new("");
                if !has_slice {
                    out.push('[');
                }
                for (i, s) in parts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(if has_slice { " | " } else { ", " });
                    }
                    out.push_str(s);
                }
                if !has_slice {
                    out.push(']');
                }
                out
            }
            Type::Tuple(ts) => {
                let mut out = CompactString::new("(");
                for (i, m) in ts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(", ");
                    }
                    out.push_str(&fmt_missing_part(env, m));
                }
                out.push(')');
                out
            }
            Type::Variant(name, ts, _) => {
                let mut out = format_compact!("`{name}");
                if !ts.is_empty() {
                    out.push('(');
                    for (i, m) in ts.iter().enumerate() {
                        if i > 0 {
                            out.push_str(", ");
                        }
                        out.push_str(&fmt_missing_part(env, m));
                    }
                    out.push(')');
                }
                out
            }
            Type::Struct(fs) => {
                let mut out = CompactString::new("{ ");
                for (i, (name, m, _)) in fs.iter().enumerate() {
                    if i > 0 {
                        out.push_str(", ");
                    }
                    let _ = write!(out, "{name}: {}", fmt_missing_part(env, m));
                }
                out.push_str(" }");
                out
            }
            Type::Array(e) => format_compact!("Array<{}>", fmt_missing_part(env, e)),
            Type::List(e) => format_compact!("List<{}>", fmt_missing_part(env, e)),
            Type::Error(e) => format_compact!("Error<{}>", fmt_missing_part(env, e)),
            Type::ByRef(m, e) => {
                format_compact!("{}{}", m.prefix(), fmt_missing_part(env, e))
            }
            other => format_compact!("{}", unsplit(other)),
        }
    })
}

/// Format an unmatched select remainder as the patterns/types that are missing
/// rather than erasing internal markers back to the whole outer type.
fn format_missing(env: &Env, rem: &Type) -> CompactString {
    let rejoined = rejoin_bools(rem);
    fmt_missing_part(env, &rejoined)
}

fn has(t: &Type, bit: Typ) -> bool {
    matches!(t, Type::Primitive(p) if p.contains(bit))
}

fn nothing(t: &Type) -> bool {
    matches!(t, Type::Bottom) || matches!(t, Type::Primitive(p) if p.is_empty())
}

/// No value has the type: a product with such a part, at any depth. A
/// named type is taken to have values.
fn empty(env: &Env, t: &Type) -> bool {
    type Judged = Option<LPooled<AHashMap<usize, bool>>>;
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
                let Some(node) = node_addr(t) else {
                    return parts(env, t, judged, seen_abs);
                };
                if let Some(e) = judged.as_ref().and_then(|j| j.get(&node)) {
                    return *e;
                }
                let e = ensure_sufficient(|| parts(env, t, judged, seen_abs));
                if seen_abs.is_empty() {
                    judged.get_or_insert_with(LPooled::take).insert(node, e);
                }
                e
            }
            t => nothing(t),
        }
    }
    match t {
        Type::TVar(tv) => tv.binding().is_some_and(|b| empty(env, &b)),
        t => parts(env, t, &mut None, &mut SmallVec::new()),
    }
}

/// The widest type the tests of `arms` admit together, the bound they put
/// on a scrutinee; none where an arm is guarded or admits everything.
pub fn admitted(arms: &[Arm]) -> Option<Type> {
    if arms.iter().any(|a| a.guarded) {
        return None;
    }
    let ts: Option<SmallVec<[Type; 8]>> = arms.iter().map(|a| a.pat.admits()).collect();
    Some(unsplit(&super::union_of(ts?)))
}

/// A select as written: its arms, and where it is. A use of a scheme's
/// variable holds it, so each instance routes its own values down a copy.
#[derive(Clone, Debug, Trace)]
pub struct Template {
    pub(super) arms: Vec<Arm>,
    at: ArcStr,
    let_pattern: Option<ArcStr>,
}

impl Template {
    pub(in crate::typ) fn arms(&self) -> &[Arm] {
        &self.arms
    }

    pub(super) fn parts(&self) -> (&[Arm], &ArcStr, &Option<ArcStr>) {
        (&self.arms, &self.at, &self.let_pattern)
    }

    pub(super) fn of_parts(
        arms: Vec<Arm>,
        at: ArcStr,
        let_pattern: Option<ArcStr>,
    ) -> Self {
        Self { arms, at, let_pattern }
    }

    fn missing_case(&self, what: &impl std::fmt::Display) -> anyhow::Error {
        match &self.let_pattern {
            Some(written) => {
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
    pub(super) template: Gc<Template>,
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
    seen: Vec<Type>,
    /// The scrutinee: a part of it nothing decides at the definition (a
    /// declared variable, a parameter) reaches the arms by its type alone.
    scrutinees: Vec<Type>,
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
    judged: bool,
    has_unguarded: bool,
    has_any: bool,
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
    fn new(judged: bool) -> Self {
        Self {
            judged,
            has_unguarded: false,
            has_any: false,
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
            Pat::Elems { list, elems, open, .. } if self.judged => match open {
                None => {
                    self.elems_exact.entry((*list, elems.len())).or_default().push(i);
                }
                Some(_) if elems.iter().all(|p| p.takes_all()) => {
                    self.note_open_all(*list, elems.len(), i);
                }
                Some(_) => (),
            },
            Pat::ElemsPrefix { list, elems, .. } if self.judged => {
                if elems.iter().all(|p| p.takes_all()) {
                    self.note_open_all(*list, elems.len(), i);
                } else {
                    self.elems_prefix[*list as usize].push(i);
                }
            }
            Pat::ElemsSuffix { list, elems, .. } if self.judged => {
                if elems.iter().all(|p| p.takes_all()) {
                    self.note_open_all(*list, elems.len(), i);
                } else {
                    self.elems_suffix[*list as usize].push(i);
                }
            }
            Pat::Elems { .. } | Pat::ElemsPrefix { .. } | Pat::ElemsSuffix { .. } => (),
            Pat::Whole(..) => unreachable!(),
        }
    }

    fn any_covers(&self, env: &Env, arms: &[Arm], ids: &[usize], later: &Pat) -> bool {
        ids.iter().any(|&i| arms[i].pat.covers(env, later, self.judged))
    }

    fn covered_by_nontest(&self, env: &Env, arms: &[Arm], q: &Pat, later: &Pat) -> bool {
        match q.strip_whole() {
            Pat::Any(_) => false,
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
            Pat::Elems { list, elems, open, .. } if self.judged => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later, true)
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
            Pat::ElemsPrefix { list, elems, .. } if self.judged => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later, true)
                {
                    return true;
                }
                self.any_covers(env, arms, &self.elems_prefix[*list as usize], later)
            }
            Pat::ElemsSuffix { list, elems, .. } if self.judged => {
                if let Some((min, idx)) = self.elems_open_all[*list as usize]
                    && min <= elems.len()
                    && arms[idx].pat.covers(env, later, true)
                {
                    return true;
                }
                self.any_covers(env, arms, &self.elems_suffix[*list as usize], later)
            }
            Pat::Elems { .. } | Pat::ElemsPrefix { .. } | Pat::ElemsSuffix { .. } => {
                false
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
            Pat::Any(_) => None,
            Pat::Whole(..) => unreachable!(),
        };
        head.and_then(|h| self.tests_by_head.get(&h))
            .is_some_and(|ids| self.any_covers(env, arms, ids, later))
    }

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
        let mut own: SmallVec<[TVar; 4]> = SmallVec::new();
        super::cells_of(t, true, &mut own);
        if let Some(v) = own.iter().find(|v| v.is_rigid()) {
            bail!(
                "a test cannot name a declared type variable ('{}): write `_` there, and the name takes the value's own type",
                v.name
            )
        }
        let t = map_parts(t, &mut |t| matches!(t, Type::Bottom).then_some(Type::Any));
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
            template: Gc::new(Template { arms, at, let_pattern: None }),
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
        self.late_selects.push(id);
        id
    }

    /// Record the written pattern text for a one-arm `let` destructure select
    /// so non-exhaustive refusals name `let` and the written pattern.
    pub fn destructure_written(&mut self, id: usize, written: ArcStr) {
        Gc::make_mut(&mut self.selects[id].template).let_pattern = Some(written);
    }

    /// Name the arms of the select `id` as they are written.
    pub fn name_arms(&mut self, id: usize, written: Arc<[ArcStr]>, sites: Arc<[Expr]>) {
        self.selects[id].written = Some(written);
        self.selects[id].sites = Some(sites)
    }

    /// A copy of the select `of` for an instance of the generic
    /// definition it is in, each cell its patterns bind through `f`.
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
        if let Some(written) = &of.let_pattern {
            self.destructure_written(new, written.clone());
        }
        self.selects[new].instance = true;
        self.selects[new].made = self.site();
        new
    }

    /// The select `of` as written, each cell its patterns bind through
    /// `f`: the select of a copy of the scheme it is in.
    pub(super) fn template_copy(
        &mut self,
        of: &Template,
        f: &mut dyn FnMut(&mut Self, &TVar) -> TVar,
    ) -> Gc<Template> {
        let arms = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_cells(&mut |v| f(self, v)),
                guarded: a.guarded,
            })
            .collect();
        Gc::new(Template { arms, at: of.at.clone(), let_pattern: of.let_pattern.clone() })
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
            let mut index = CoverIndex::new(false);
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
            for t in s.scrutinees.iter().chain(s.waiting.iter()).map(deep) {
                if judged(s) && super::cells_in(&t).is_empty() {
                    continue;
                }
                let initial = self.expand(env, &split(&t));
                if nothing(&initial) {
                    continue;
                }
                met = true;
                let has_open = !judged(s) && t.has_free_in_data();
                stands.push(t);
                let mut reach = Reach::from_type(env, initial);
                for (i, arm) in arms.iter().enumerate() {
                    if reach.is_empty() {
                        break;
                    }
                    // a pattern that looks into a part nothing decided may
                    // take what an instance makes of it
                    let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
                    if has_open {
                        let mut touched: LPooled<Vec<Type>> = LPooled::take();
                        reach.peek_target(&pat_target(&arm.pat), &mut touched);
                        for m in touched.drain(..) {
                            looked(env, &arm.pat, &unsplit(&m), &mut open);
                        }
                    }
                    let (part, _) = self
                        .route_reach(env, &arm.pat, arm.guarded, &mut reach)
                        .map_err(|e| s.at_arm(Some(i), e))?;
                    hit[i] |= !nothing(&part) || !open.is_empty();
                }
            }
            if !met {
                continue;
            }
            // an arm an earlier unguarded arm takes whole by its test or
            // structure receives no value that arm left
            let mut index = CoverIndex::new(judged(s));
            for (i, arm) in arms.iter().enumerate() {
                if index.is_covered(env, arms, &arm.pat) {
                    hit[i] = false;
                }
                if !arm.guarded {
                    index.insert(i, &arm.pat);
                }
            }
            if let Some(i) = hit.iter().position(|h| !h) {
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
        self.selects[id].scrutinees.push(t);
        if self.attempts > 0 {
            self.select_undo.push(SelectUndo::Scrutinee(id));
        }
    }

    /// Have the select `id` wait on `t`.
    pub(super) fn select_wait(&mut self, id: usize, t: Type) {
        self.selects[id].waiting.push(t);
        if self.attempts > 0 {
            self.select_undo.push(SelectUndo::Waiting(id));
        }
    }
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
