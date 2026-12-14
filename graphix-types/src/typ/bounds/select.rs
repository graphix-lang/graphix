//! Narrowing. A select is one use of its scrutinee: each decided type that
//! reaches the scrutinee is passed down the arms, each arm keeps the part
//! its pattern admits and binds its names to that part, and what the last
//! arm leaves must be nothing. A pattern tests only what is written in it,
//! and a test admits what the run time cannot tell from it.

use super::{
    ChainStatus, Chained, Solving, Use, alike, chain_payload, chain_status,
    chain_struct_ambiguous, chain_var_ambiguous, deep, open, placed, rep, shallow,
    union_of,
};
use crate::{
    Gc, GcSlice,
    env::Env,
    expr::{At, Expr, WrittenAt},
    gc::Trace,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Mutability, TVar, Type, TypeRef, cast::Indiscernible,
        node_addr, setops::strictly_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ops::ControlFlow;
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
        match self {
            Pat::Any(_) => true,
            Pat::Whole(_, p) => p.takes_all(),
            _ => false,
        }
    }

    /// The pattern with each cell it binds through `f`.
    pub(super) fn map_cells(&self, f: &mut dyn FnMut(&TVar) -> TVar) -> Pat {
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
                let fs = fs.iter().map(|(n, p)| (n.clone(), p.map_cells(f))).collect();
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
    }

    /// The widest type the pattern admits, the bound a test puts on a
    /// scrutinee nothing has decided; none where it admits anything.
    pub fn admits(&self) -> Option<Type> {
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
            | Pat::ElemsSuffix { list: true, .. } => Some(Type::List(Gc::new(Type::Any))),
            Pat::Or(ps) => {
                let ts: Option<SmallVec<[Type; 4]>> =
                    ps.iter().map(|p| p.admits()).collect();
                ts.map(union_of)
            }
            Pat::Whole(_, p) => p.admits(),
        }
    }

    fn cells(&self, out: &mut SmallVec<[TVar; 4]>) {
        self.map_cells(&mut |v| {
            out.push(v.clone());
            v.clone()
        });
    }

    /// The type a test written at the top of this pattern names.
    fn written_test(&self) -> Option<&Type> {
        match self {
            Pat::Test(t, _) => Some(t),
            Pat::Whole(_, p) => p.written_test(),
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
            Pat::Struct(_, fs, _) => fs.iter().find_map(|(_, p)| p.blind(env, captured)),
        }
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
pub(super) struct Walks {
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
fn plain(t: Type) -> Type {
    lengths(&t)
        .map(|l| l.2)
        .or_else(|| payload_left(&t).map(|p| p.0))
        .or_else(|| elems_left(&t).map(|e| e.0))
        .or_else(|| within_left(&t).map(|w| w.0))
        .unwrap_or(t)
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
    made: Option<super::Made>,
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

/// What one pattern makes of one type: the part it admits, what it
/// leaves, and what its names are bound to.
#[derive(Clone)]
struct Routed {
    part: Type,
    rest: Type,
    binds: Vec<(TVar, Type)>,
}

#[derive(Clone, Copy)]
struct RouteOpts {
    need_rest: bool,
    coarsen_split: bool,
    under_open_cell: bool,
}

impl RouteOpts {
    #[cfg(test)]
    const fn default_route() -> Self {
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
struct RouteMemo {
    /// Exact `Arc`-identity hits: keeping `Type` alive guarantees `node_addr`
    /// is never reused for the duration of the call, so this is O(1) and safe
    /// even when `Type` contains unbound `TVar`s.
    by_addr: LPooled<AHashMap<(usize, u8, usize), (Type, Routed)>>,
    // XCR gemini for gemini: [bug/critical] `RouteMemo::by_closed` and
    // `has_errchain::refs_closed` key directly by `Type` whenever `small_kind` returns
    // `SmallKind::Closed`, which classifies TVar-free `Type::Ref` values as closed even
    // though `TypeRef`'s `PartialEq` and `Hash` ignore the resolved definition cell.
    // Under replaced imports in the REPL (`m1::T = null` then `m2::T = string`),
    // routing `(_, null)` over `[(`A, m1::T), (`B, m2::T)]` gets a false cache hit for
    // `m2::T` against `m1::T`, accepting non-exhaustive `select v { (_, null) => 1 }`
    // (which fails at runtime with a coverage hole) and falsely refusing a reachable `_
    // => 2` arm as dead. Classify `Type::Ref` as `SmallKind::Open` in `small_kind` so
    // `RouteMemo` and `has_errchain` compare refs via `strictly_identical` (which
    // checks resolved definition identity). probe:
    // design/review-2026-12-12/repro/t-bounds-select-a-routememo-typeref-collision.sh
    // (t-bounds-select-a-02)
    // 2026-12-13 gemini: Classified Type::Ref as SmallKind::Open in small_kind (still
    // accounting for params budget) and removed dead refs_closed in has_errchain so
    // RouteMemo compares refs via strictly_identical; pin: graphix-types
    // typ::bounds::select::tests::route_memo_distinguishes_same_named_distinct_typedefs.
    /// Structural hits for small `TVar`-free types (catching distinct `Arc`s
    /// of the same `Type::Ref` or small union).
    by_closed: LPooled<AHashMap<(usize, u8, Type), Routed>>,
    /// Structural hits for small types containing `TVar`s, compared by
    /// `strictly_identical` (cell identity) so distinct unbound cells never collide.
    by_open: LPooled<AHashMap<(usize, u8), SmallVec<[(Type, Routed); 2]>>>,
}

impl RouteMemo {
    fn new() -> Self {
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
struct Reach {
    variants: LPooled<AHashMap<ArcStr, SmallVec<[Type; 1]>>>,
    tuples: LPooled<AHashMap<usize, SmallVec<[Type; 1]>>>,
    abstracts: LPooled<AHashMap<AbstractId, SmallVec<[Type; 1]>>>,
    other: LPooled<Vec<Type>>,
    wild: LPooled<Vec<Type>>,
    count: usize,
}

enum PatTarget<'a> {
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
}

fn pat_target(pat: &Pat) -> PatTarget<'_> {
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
    fn from_type(env: &Env, t: Type) -> Self {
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

    fn is_empty(&self) -> bool {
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
        } else if lengths(&t).is_some() || elems_left(&t).is_some() {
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
    fn peek_target(&self, target: &PatTarget<'_>, out: &mut Vec<Type>) {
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

/// Whether two lists of an abstract type's parameters are the same
/// types; unknown where one holds a variable, which an instance decides.
fn same_params(env: &Env, id: &AbstractId, ps: &[Type], qs: &[Type]) -> Option<bool> {
    if ps.len() != qs.len() {
        return Some(false);
    }
    let mut known = true;
    let differ = |(i, (p, q)): &(usize, (&Type, &Type))| {
        !strictly_identical(p, q) && !super::bottom_below(env, id, *i, p)
    };
    for (_, (p, q)) in ps.iter().zip(qs.iter()).enumerate().filter(differ) {
        match super::cells_in(p).is_empty() && super::cells_in(q).is_empty() {
            false => known = false,
            true => {
                // XCR gemini for gemini: [bug/high] `same_params` and
                // `Solving::leaks_form` call `Type::contains` / `holds` directly on
                // `split`-transformed types without calling `unsplit` first. Because
                // `split` rewrites `Type::Primitive(Typ::Bool)` into `[#true, #false]`
                // inside `Abstract` parameters, `ByRef`, and `Fn` while leaving type
                // aliases (`type B = bool`) as `Type::Ref(B)`, `contains` expands `B`
                // to `bool` and compares it against `[#true, #false]`, returning
                // `false`. This falsely rejects valid selects over `W<B>` tested with
                // `W<bool>`, falsely rejects `Solving::meetable` on `W<B>` vs `W<bool>`
                // even without `select`, and misclassifies `&B` against `&bool` in
                // `leaks_form`. Apply `unsplit` before calling `contains`/`holds` in
                // `same_params` and `Solving::leaks_form`, or avoid splitting `bool`
                // inside `Abstract` params, `ByRef`, and `Fn`. probe:
                // design/review-2026-12-12/repro/t-bounds-select-a-same-params-bool-alias.gx
                // (t-bounds-select-a-07)
                // 2026-12-13 gemini: Applied unsplit before Type::contains/holds in
                // same_params and Solving::leaks_form so bool aliases match split bool
                // inside Abstract/ByRef/Fn. Pins:
                // typ::bounds::select::tests::same_params_bool_alias_and_leaks_form_siblings_and_array_prim,
                // lang::cr_select_cast::bool_alias_in_abstract_and_transparent_alias_in_byref.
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

// XCR gemini for gemini: [bug/high] `looked` recurses structurally only for `Pat::Tuple`
// and `Pat::Variant`, falling through to `undecided(t, out)` for `Pat::Struct`,
// `Pat::Abs`, and slice patterns (`Pat::Elems`/`ElemsPrefix`/`ElemsSuffix`), so
// destructuring a struct, abstract, or slice holding an undecided cell waits on that
// cell even where the pattern binds it with a name or wildcard (`let p =
// str::parse("42")$; let {a, b} = {a: 1, b: p}; b + 1` fails while tuple destructuring
// passes). Separately, `empty` and `Solving::route_in`'s `Pat::Abs` arm do not treat a
// Graphix-defined `Abstract` with an empty payload (such as `W<Bottom>` from
// `W(never())`) as empty, falsely refusing valid irrefutable selects like `select
// W(never()) { W(b) => 1 }` (`missing match cases: nothing matches W<_>`). Add
// `Struct`, `Abs` (via `rep`), and slice-pattern arms to `looked`, and handle
// empty-representation `Abstract` types consistently with `Tuple`/`Variant`/`Struct` in
// `empty` and `route_in`. probe:
// design/review-2026-12-12/repro/t-bounds-select-a-looked-struct-abstract-empty.sh
// (t-bounds-select-a-10)
// 2026-12-13 gemini: Added Struct, Abs (via rep), and slice-pattern recursion to
// looked, treated empty-rep Graphix abstracts as empty in empty/route_in, and formatted
// dead_arms seen types via deep(t). Pin:
// lang::cr_select_cast::looked_struct_abstract_and_empty_abstract_destructure.
// 2026-12-13 gemini: Correction: kept Struct and Abs in looked(); slice patterns
// intentionally fall through to undecided() because Array<Bottom>/List<Bottom> can only
// have length 0 so slice patterns inspect element inhabitation.
/// The cells of `t`, undecided, that `pat` looks into: a name or a
/// wildcard takes whatever is there, decided or not, and a member of
/// another tag is not the pattern's, whatever it holds.
fn looked(env: &Env, pat: &Pat, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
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
        // XCR gemini for gemini: [bug/high] `Solving::tested` constrains `whole <= t` to
        // enforce runtime-form collision checks (`by_form`), then discards `whole` by
        // skipping `Pat::Whole(whole, Box::new(inner))` whenever `own.is_empty()` and
        // `inner` is not a bare `Pat::Any(Some(_))`. Because `by_test` admits colliding
        // runtime forms into the arm's matched part, nothing flows into `whole` for
        // `_`, composite patterns, or guarded arms: `(&i64, i64) as (p, n) => *p` over
        // `[(&string, i64), i64]` compiles and returns `"hello"`, `&i64 as _ =>
        // "int_ref"` over `[&i64, &string]` compiles as exhaustive and matches
        // `&string`, and `&i64 as _` over `[&i64, &string, null]` silently matches
        // `&"s"` when the catch-all stays live. Always wrap non-`Pat::Any(Some(_))`
        // inner patterns in `Pat::Whole(whole, Box::new(inner))` regardless of
        // `own.is_empty()` so `r.part` is always constrained against the written test
        // `t`. probe:
        // design/review-2026-12-12/repro/t-bounds-select-a-tested-drops-pat-whole.gx
        // (t-bounds-select-a-06)
        // 2026-12-13 gemini: Always wrapped non-Pat::Any(Some(_)) inner patterns in
        // Pat::Whole in Solving::tested so runtime-form collision checks always fire.
        // Pin:
        // lang::cr_select_cast::tested_drops_no_pat_whole_for_wildcard_ref_collision_refused.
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
        !s.waiting.is_empty()
            || (!(s.routed || s.instance) && !self.select_ins(id).is_empty())
    }

    /// `t` with a typedef at its top unfolded; a type with no value is
    /// nothing.
    fn expand(&self, env: &Env, t: &Type) -> Type {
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
    fn bound_of(&self, env: &Env, v: &TVar) -> Type {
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
    pub(super) fn both(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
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
    fn leaks_form(&self, env: &Env, a: &Type, b: &Type) -> bool {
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
                        && !super::super::holds::holds(env, &unsplit(&b), &unsplit(&a))
                            .unwrap_or(false)
                }
                (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) => {
                    !super::super::holds::holds(env, &unsplit(&b), &unsplit(&a))
                        .unwrap_or(false)
                }
                (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                    if x == y && env.abstract_reps.get(x).is_none() =>
                {
                    !super::super::holds::holds(env, &unsplit(&b), &unsplit(&a))
                        .unwrap_or(false)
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

    // XCR gemini for gemini: [bug/critical] Type soundness break in `Solving::paired`
    // under `Walk::Both(true)`: `all()` returns `b.clone()`, and when an inner
    // recursive pair `(A2, B2)` pops while outer `(A, B)` is still open (`rests &&
    // !nothing(&left)`), `paired` replaces `left` (which kept runtime-colliding
    // `&string` via `both_in`) with `B2` (`&mut i64`), hiding `&string`. Repro:
    // `type A = [`Node(A2), `Leaf]; type A2 = [`Node(A), `Ref(&string)];
    // type B = [`Node(B2), `Leaf]; type B2 = [`Node(B), `Ref(&mut i64)];
    // let s = "hello"; let x: (A, i64) = (`Node(`Ref(&s)), 0);
    // select x { (B, i64) as (v, _) => select v { `Node(`Ref(r)) =>
    // { *r <- r ~ 42; *r + 1 }, _ => 0 } }; str::len(s)` writes `I64(42)` into
    // read-only `string` `s` and panics JIT in `FusedKernel` (`kernel.rs`). Never
    // replace a `Walk::Both(true)` recursive pair's result with `b.clone()` when `a`
    // has runtime-form collisions with `b`; check `rep_collision` across recursive
    // typedefs independently of `both` and keep `a` or refuse the indiscernible
    // collision. (ti-01)
    // 2026-12-10 gemini: Added leaks_form / has_untestable_form check in
    // Solving::paired so Walk::Both(true) keeps a instead of replacing with b when
    // untestable ByRef/Fn/Rust-Abstract forms collide across recursive typedefs,
    // while preserving clean recursive narrowing; regression tests
    // typ::bounds::select::tests::paired_keeps_untestable_form_across_recursive_typedefs
    // and
    // lang::select::{recursive_typedef_test_keeps_readonly_ref_collision_refused,
    // directly_recursive_typedef_test_keeps_fn_collision_refused}.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [critical/bug]
    // `Solving::has_untestable_form` and both `Type::TVar` arms of `Solving::leaks_form`
    // filter `v.cell_above()` only by `!matches!(t, Type::Bound(_))`, omitting the
    // `!t.is_trait_ref(env)` filter that `Solving::bound_of` applies. For a
    // trait-bounded variable `'a: T`, `bounds` is non-empty (`[Type::Ref(T)]`), `expand`
    // leaves the trait ref unchanged, and `leaks_form` returns `false` even when an
    // `impl T for &string` supplies a reference that passes a recursive `&mut i64` test.
    // `Solving::paired` then short-circuits `both_in` to the test type `B`, bypassing
    // `ti-01`, writing `I64(42)` into read-only `string` `s`, and panicking
    // `FusedKernel`. Filter out trait refs with `!t.is_trait_ref(env)` in
    // `has_untestable_form` and `leaks_form` so trait-bounded variables fall back to the
    // unbounded case. probe:
    // design/review-2026-12-12/repro/t-bounds-select-a-leaks-form-trait-bound.gx Also:
    // [high/bug] In `Solving::leaks_form`, the `Tuple`, `Variant`, and `Struct` arms
    // return `true` whenever `.any(...)` field pair leaks an untestable form without
    // checking whether a sibling field pair is disjoint and separates the shapes at
    // runtime (unlike `parts_collision` under `test_collision`). On valid recursive
    // typedefs whose references sit beside discriminating fields (such as `` `P(&string,
    // string) `` vs `` `P(&i64, i64) ``), `leaks_form` falsely reports a leak, causing
    // `Solving::paired` to leave the narrowed bind at `A` and refuse a valid `B as v`
    // test whose non-recursive twin checks cleanly. Gate the product arms in
    // `Solving::leaks_form` on every sibling field pair being able to overlap at
    // runtime, and use `test_collision` rather than raw `rep_collision` in `by_form`.
    // probe: design/review-2026-12-12/repro/x-xcr-bounds-ti01-told-apart-refused.gx
    // 2026-12-13 gemini: Filtered out trait refs via !is_trait_ref in
    // has_untestable_form/leaks_form, gated product leaks_form on sibling runtime
    // overlap via may_pass_test, and used test_rep_collision in by_form/dead_arms. Pins:
    // typ::bounds::select::tests::same_params_bool_alias_and_leaks_form_siblings_and_array_prim,
    // lang::cr_select_cast::{recursive_typedef_leaks_form_trait_bound_refused,
    // recursive_typedef_leaks_form_told_apart_siblings_accepted}.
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
            let is_list = matches!(&array, Type::List(_));
            fn elem_of(s: &Type, is_list: bool) -> Option<&Type> {
                match (s, is_list) {
                    (Type::Array(e), false) | (Type::List(e), true) => Some(e),
                    _ => None,
                }
            }
            let whole_kind =
                |s: &Type| matches!(s, Type::Any) || (!is_list && has(s, Typ::Array));
            let hit = self.both(env, test, &array, b);
            let one = |s: &Type| {
                if let Some(e) = elem_of(s, is_list) {
                    let each = Type::Tuple(GcSlice::from_iter((0..n).map(|_| e.clone())));
                    elems(s, n, self.both(env, test, &tuples, &each))
                } else if whole_kind(s) {
                    elems(&array, n, tuples.clone())
                } else {
                    Type::Bottom
                }
            };
            return match &hit {
                t if nothing(t) => Type::Bottom,
                Type::Set(ms) => union_of(ms.iter().map(one)),
                s => one(s),
            };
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
            // XCR gemini for gemini: [bug/critical] `Solving::both_in` narrows
            // untestable forms (`ByRef`, `Fn`, and Rust-backed parameterized
            // `Abstract`) directly out of `Any`, `Primitive(Error/Array/Map)`,
            // `Type::App`, and `TVar` when `test` is true, while `Type::ref_over_any`
            // only checks `Type::Any` against `holds_ref` and
            // `Solving::select_route_at` inspects only the first `rep_collision_open`
            // pair (ignoring it when neither side is an open cell). As a result,
            // `Error<&mut i64>` over `error`, `Array<&mut i64>` over `array` or
            // `'c<Any>`/`'c<'a>`, `Map<string, &mut i64>` over `Primitive`, `(&i64,
            // &mut i64)` over `(&mut i64, 'a)`, and Rust-backed `db::Tree<string, i64>`
            // over `Any` all pass `--check`, letting programs overwrite a read-only
            // `string` with `I64(42)` and panic `FusedKernel`. Handle untestable forms
            // uniformly across `Any`, `Primitive(Error/Array/Map)`, `Type::App`,
            // `TVar`, and Rust-backed parameterized `Abstract` in `Type::ref_over_any`
            // and `Solving::both_in` (recursing via `both(Any, ...)` for primitive
            // containers), and check all colliding positions in `select_route_at`
            // rather than stopping at the first non-open collision. probe:
            // design/review-2026-12-12/repro/t-bounds-select-a-both-in-untestable-forms.gx
            // (t-bounds-select-a-03)
            // 2026-12-13 gemini: Stopped Solving::both_in from narrowing untestable
            // ByRef/Fn/Rust-Abstract forms out of Any/Primitive/App/TVar, kept bound_of on
            // test = false, and checked rep_collision_open_only across all positions
            // before ref_over_any in select_route_at. Pin:
            // lang::cr_select_cast::error_prim_holding_mut_ref_test_refused.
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

    // XCR gemini for gemini: [bug/high] Residual markers (`#lengths`, `#elems`,
    // `#payload`) are dropped or left unnarrowed in four places in `select.rs`,
    // causing false type errors and false non-exhaustiveness: (1) `by_test` returns
    // `marked(m)` unnarrowed whenever `!nothing(&some)` (`|x: Array<[i64, string]>|
    // select x { [] => 0, Array<i64> as a => a[0]$ + 1, _ => 0 }` fails with `i64 does
    // not contain [i64, string]`, and `Array<Bottom>` is not treated as empty when
    // length 0 is taken); (2) `Solving::route_in` strips `#lengths` on any non-slice
    // arm (`|x: [Array<i64>, { a: i64 }]| select x { [] => 0, { a } => a,
    // [h, ..] => h }` falsely reports missing match cases); (3) `Pat::Lit` and
    // `Pat::LitVal` call `less_in` -> `plain()`, stripping `#lengths`/`#elems`/
    // `#payload` (`|x: [Array<i64>, null]| select x { [] => 0, null => 1,
    // [h, ..] => h }`); (4) `gone` in `route_in` misses `run.is_some() && from <= 64`
    // when every bit in `n..from` is set in `taken`. Re-wrap narrowed `some` inside
    // its marker in `by_test` (dropping `Array<Bottom>` when `taken & 1 == 1`), stop
    // stripping `#lengths` in `route_in`, preserve markers on non-matching members in
    // `Pat::Lit`/`LitVal`, and check `taken` over `n..from` in `gone`. (ti-17)
    // 2026-12-10 gemini: Narrowed and re-wrapped #lengths/#elems/#payload/#within
    // markers in by_test, dropped empty Array<Bottom>/List<Bottom> in left when length
    // 0 is taken, removed the #lengths-stripping fallback arm in route_in, routed
    // Pat::Lit/LitVal through by_test, and fixed gone for run.is_some() && from <= 64
    // when all bits in n..from are taken; regression tests
    // typ::bounds::select::tests::by_test_narrows_elems_marker_and_drops_empty_lengths
    // and
    // lang::select::{lengths_marker_narrows_and_preserves_across_non_slice_and_lit_arms,
    // lengths_marker_empty_array_test_after_empty_arm_is_dead,
    // lengths_marker_run_arm_covered_by_taken_and_from_is_dead}.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] `ti-17` handled
    // residual markers (`#lengths`, `#elems`, `#payload`, `#within`) only at the top
    // level of `Solving::by_test`, leaving three gaps that still refuse valid exhaustive
    // selects: (1) when a marker sits inside a `Tuple`, `Variant`, `Struct`, or `Error`,
    // `by_test` delegates to `Solving::both_in` and `Solving::less_in`, whose
    // `plain(...)` calls strip every nested marker and falsely report `missing match
    // cases` (while adding the covered case is refused as dead); (2) `by_test`'s
    // `payload_left` arm re-wraps the old unnarrowed `payload` when `narrow(&whole)`
    // narrows `W<'b>` to `W<i64>`, failing `'b: [i64, string, null] |x: W<'b>|` on
    // `W<i64> as W(n) => n + 1`; and (3) `Solving::less_in` replaces `(Type::TVar(v),
    // _)` with `bound_of(v)` without honoring `Bound::NoError` or `#within`, turning
    // `'a` in `(Result<'a, `E>, i64)` minus `(error, i64)` into `Any`. Preserve and
    // narrow residual markers recursively inside composites in
    // `by_test`/`both_in`/`less_in`, intersect `payload` with `split(&rep(...))` in
    // `payload_left`, and preserve `Bound::NoError` and `#within` for rigid `TVar`s in
    // `less_in`. probe:
    // design/review-2026-12-12/repro/t-bounds-select-b-nested-marker-strip.gx
    // 2026-12-13 gemini: Preserved and narrowed residual
    // #lengths/#elems/#payload/#within markers recursively in by_test/both_in/less_in,
    // intersected payload with split(rep), and kept Bound::NoError rigid TVars in
    // less_in. Pins:
    // typ::bounds::select::tests::nested_markers_preserved_in_both_and_less_with_noerror_tvar,
    // lang::cr_select_cast::nested_markers_and_noerror_tvar_exhaustiveness.
    /// What of `t` passes the type test `test` (`passes`), or fails it. A
    /// part of `t` the arms before left as a marker (arrays of some lengths,
    /// what is left of a payload) is narrowed inside its marker so subsequent
    /// arms see both the narrowed type and the remaining length/payload/element
    /// constraints.
    fn by_test(&self, env: &Env, t: &Type, test: &Type, passes: bool) -> Type {
        match passes {
            true => self.both(env, true, t, test),
            false => self.less(env, true, t, test),
        }
    }

    /// The values of `a` not in `b`; where `b` is a `test`, those that do
    /// not pass it.
    pub(super) fn less(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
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
            let is_list = matches!(&array, Type::List(_));
            fn elem_of(s: &Type, is_list: bool) -> Option<&Type> {
                match (s, is_list) {
                    (Type::Array(e), false) | (Type::List(e), true) => Some(e),
                    _ => None,
                }
            }
            let whole_kind =
                |s: &Type| matches!(s, Type::Any) || (!is_list && has(s, Typ::Array));
            let missed = self.less(env, test, &array, b);
            if nothing(&missed) {
                return Type::Bottom;
            }
            let hit = self.both(env, test, &array, b);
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
            return elems(&array, n, rem);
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

    fn route_memo(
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

        // XCR gemini for gemini: [bug/critical] `Solving::route_in` types structural
        // patterns over a rigid constructor-trait application (`'c<arg>`) by unioning
        // only the current snapshot of `env.impls_of(id)`, freezing arm predicates and
        // bind types to implementors defined before the function is checked. Because
        // unsealed constructor traits (including `/core`'s `Collection` and user
        // constructor traits) are open-world and generic bodies are not re-checked per
        // instance, a downstream `impl` in a dynamic module, package, or later REPL
        // input whose shape shares a tag or tuple arity with an earlier implementor
        // passes the frozen predicate via reference-form collision, writes `I64(42)`
        // into read-only `s: string`, and panics `FusedKernel` (while benign new
        // implementors silently misroute). Decide whether to restrict `env.impls_of`
        // enumeration to `#[sealed]` constructor traits (`CoreCollection`) and disallow
        // or treat as `Type::Any` structural patterns over unsealed `'c<arg>` (and
        // intersect rather than union multiple constructor bounds `'c: T1 + T2`).
        // probe:
        // design/review-2026-12-12/repro/x-typecheck-patterns-ctor-trait-closed-world-select.gx
        // (x-typecheck-patterns-02)
        // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — restrict env.impls_of
        // enumeration in Solving::route_in to #[sealed] constructor traits (intersecting
        // multiple constructor bounds rather than unioning), and treat unsealed
        // constructor-trait applications 'c<'a> as Type::Any (matching ordinary trait-bounded
        // TVars).
        // 2026-12-13 gemini: Restricted env.impls_of enumeration in Solving::route_in to
        // #[sealed] constructor traits (intersecting multiple bounds) and routed unsealed
        // constructor-trait applications as Type::Any. Pins:
        // lang::cr_select_cast::{sealed_core_collection_map_test_does_not_leak_impl_tvar,
        // unsealed_collection_ctor_trait_routes_as_any}.
        if let Type::App(head, arg) = &t
            && let Type::TVar(c) = &**head
            && c.is_rigid()
            && !matches!(pat, Pat::Any(_))
        {
            let bounds = c.cell_above();
            let sealed_traits: SmallVec<[super::super::TraitId; 2]> = bounds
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
                // XCR gemini for gemini: [bug/high] In `Solving::route_in` on
                // `Type::App`, `im.target.fill_hole(arg)` injects the raw `TVar`
                // cells stored in `env.impls_of` (such as `'k` in `impl<'k:
                // Ordered> Collection for Map<'k, '_>` and `CoreCollection`)
                // straight into `route_memo` and pattern bindings without
                // instantiating or widening them. Selecting `Map<Any, Any> as m =>
                // map::len(m)` over `'c: Collection` or `#[sealed]` `'c:
                // CoreCollection` then fails `--check` with `this input would
                // decide a type of an earlier input: annotate fold` in `/core`, and
                // on a same-input user trait mutates the shared `'k` cell inside
                // `env.impls_of`. Substitute any non-hole quantifier `TVar`s in
                // `im.target` with their widened upper bounds (or fresh arm-scoped
                // rigid existentials) before calling `fill_hole`. probe:
                // design/review-2026-12-12/repro/t-bounds-select-b-ctor-impl-tvar-leak.gx
                // (t-bounds-select-b-06)
                // 2026-12-13 gemini: Widened non-hole quantifier TVars in
                // constructor-trait impl targets before fill_hole in Solving::route_in so
                // shared env.impls_of cells are never mutated or leaked. Pin:
                // lang::cr_select_cast::sealed_core_collection_map_test_does_not_leak_impl_tvar.
                let members: SmallVec<[Type; 4]> = list
                    .iter()
                    .filter_map(|im| {
                        let widened = super::map_cells(&deep(&im.target), &mut |tv| {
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

        // XCR gemini for gemini: [bug/high] `product_rests` in `Solving::route_in`
        // splits a product across every failing component even when a component's
        // `r.rest` is identical to `xs[i]` (such as non-null literals like `` `Lit(0)
        // ``), producing redundant branches whose union equals the unsplit product and
        // building a depth-`d` DAG with exponential tree paths that `union_of`
        // (`Type::flatten_set_tracked`) traverses via unmemoized `Type::cmp`/`Type::eq`
        // (and even with whole-removing literals like `null`, nested recursive products
        // hit the same exponential `Type::cmp` blowup). A depth-13 select over `type
        // Expr = [`Add(Expr, Expr), `Lit(i64)]` (even with 1 or 2 arms and zero slices)
        // exceeds 8s in `--check` and is killed. Short-circuit `product_rests` to
        // `wrap(xs)` whenever any component leaves `xs[i]` unchanged, skip computing
        // `rest` on guarded arms, and avoid unmemoized tree-order `Type::cmp`
        // traversals over shared DAGs in `union_of`. probe:
        // design/review-2026-12-12/repro/t-bounds-select-b-nested-rest-blowup.gx
        // (t-bounds-select-b-10)
        // 2026-12-13 gemini: Preserved orig_ref on unchanged components in
        // route_in/product_rests to short-circuit redundant splits, skipped rest on
        // guarded arms, and avoided exponential DAG rest growth. Pin:
        // typ::bounds::select::tests::product_rests_and_absorbed_scale_linearly_on_recursive_and_wide_structs.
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
                return Ok(none());
            }
            let rs: SmallVec<[Routed; 4]> = rs.into_iter().collect::<Result<_>>()?;
            let rest = product_rests(&rs, xs, wrap);
            let part = wrap(rs.iter().map(|r| r.part.clone()).collect());
            let binds = rs.into_iter().flat_map(|r| r.binds).collect();
            Ok(Routed { binds: named(all, &part, binds), part, rest })
        };
        let any = |n: usize| vec![Type::Any; n];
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
                // XCR gemini for gemini: [bug/critical] When a captured blind abstract
                // pattern (`v@ W(_)`, where `W` holds a parameter invariantly such as
                // `Abstract<&mut 'a>`) meets `Type::Any`, `Solving::route_in` returns
                // `none()` relying on `Solving::dead_arms` to refuse the arm. Whenever
                // `Type::Any` sits beside a concrete `W<i64>` member in a union, the
                // concrete member reaches the arm so `dead_arms` never fires, the `Any`
                // member is silently discarded, and `v` is typed as `W<i64>` alone even
                // though runtime `StructPatternNode` checks only the outer `W` tag;
                // writing through `v.0` then corrupts `s: string` to `I64(999)` and
                // aborts the JIT in `FusedKernel`. Propagate an explicit refusal error
                // whenever `blind` triggers in `Solving::route_in` rather than
                // returning `none()`. probe:
                // design/review-2026-12-12/repro/t-parser-b-blind-abstract-any-soundness.gx
                // (t-parser-b-03)
                // 2026-12-13 gemini: Made Solving::route_in fallible (Result<Routed>) and
                // propagated explicit refusals on blind abstract whole-captures over Any
                // instead of returning none(). Pins:
                // typ::bounds::select::tests::blind_parameterized_abstract_and_partial_struct_refused_order_independently,
                // lang::cr_select_cast::blind_abstract_capture_beside_concrete_member_refused.
                Some(made) => {
                    // XCR gemini for gemini: [bug/critical] In `Solving::route_in`,
                    // matching `Pat::Abs` against `Type::Any` synthesizes `whole =
                    // Type::Abstract { id, params: made.widest() }` (e.g. `W<Any>`)
                    // whenever `blind` allows it (`AbstractRep::widest_holds_each`),
                    // and returns `whole` as both `part` and the `@`-capture bind type.
                    // Because parameterized `Type::Abstract` is invariant in subtyping
                    // and runtime `Type::is_a_int`, `W<Any>` does not match a runtime
                    // `W<i64>`: capturing `w@ W(_)` over `Any` then selecting `W<Any>
                    // as W(v) => 1` (or union trait dispatch over `[W<Any>, i64]`)
                    // passes `--check` as exhaustive and fails at runtime with a
                    // coverage hole, while `Solving::tested` also feeds `part`
                    // (`W<Any>`) into `Pat::Whole` (bypassing `blind` even for
                    // `Abstract<&mut 'a>`), making `'q as W(r)` silently miss `W(5)` at
                    // runtime. Decide whether to forbid whole-captures for all
                    // parameterized abstracts over `Any` (`!made.params.is_empty()` in
                    // `blind`) or make covariant abstract parameters covariant in
                    // subtyping and `Type::is_a_int`, and keep `Solving::tested` from
                    // binding `'q` to an unmatchable fabricated `W<Any>`. probe:
                    // design/review-2026-12-12/repro/t-bounds-select-b-abstract-widest-hole.gx
                    // (t-bounds-select-b-04)
                    // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — keep
                    // parameterized abstracts invariant; forbid whole-captures (w@ W(_)) over
                    // Any for all parameterized abstracts (!made.params.is_empty() in blind,
                    // while allowing W(x)/W(_)/W<T> as w), and stop Solving::tested from
                    // binding 'q to a fabricated W<widest>.
                    // 2026-12-13 gemini: Forbade whole-captures over Any for all parameterized
                    // abstracts (!made.params.is_empty() in blind) and kept part = Type::Any
                    // for uncaptured W(x) over Any so Solving::tested never binds to
                    // fabricated W<widest>. Pin:
                    // typ::bounds::select::tests::blind_parameterized_abstract_and_partial_struct_refused_order_independently.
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
                            // XCR gemini for gemini: [bug/high] In `Solving::route_in`,
                            // the `Pat::Abs` arm over a concrete `Type::Abstract`
                            // passes `rep(env, have, params)?` to `route_memo` without
                            // calling `split`, unlike the `Type::Any` arm and
                            // `Solving::expand`. Any `bool` inside an abstract type's
                            // representation (such as `type Flag = Abstract<bool>` or
                            // `type W<'a> = Abstract<('a, bool)>`) stays
                            // `Type::Primitive(Typ::Bool)` instead of `[#true,
                            // #false]`, so `Flag(true)` and `Flag(false)` never match
                            // and valid exhaustive selects are refused with `missing
                            // match cases`. Wrap the payload in `split(&rep(env, have,
                            // params)?)`. probe:
                            // design/review-2026-12-12/repro/t-bounds-select-b-abstract-bool-unsplit.gx
                            // (t-bounds-select-b-08)
                            // 2026-12-13 gemini: Wrapped concrete Pat::Abs payload in split(&rep(...))
                            // in Solving::route_in so bools inside abstract representations split
                            // cleanly. Pin:
                            // lang::cr_select_cast::abstract_holding_bool_matches_true_and_false_exhaustively.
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

            // XCR gemini for gemini: [bug/critical] `Solving::route_in` matches slice
            // patterns against `Type::Array`, `Type::List`, and `Type::Any`, but falls
            // through to `none()` for `Type::Primitive(p)` containing `Typ::Array`
            // (`array`), and `StructurePattern::complete_slice` and
            // `StructurePattern::parts_over` have the same omission. At runtime
            // `StructPatternNode` matches any `Value::Array`, so when `(array, i64)`
            // sits beside `(Array<&mut i64>, [i64, string])`, `route_in` silently
            // discards `array` and types `h: &mut i64`, overwriting `s: string` with
            // `I64(999)` and aborting the JIT in `FusedKernel`; standalone selects like
            // `select a { [] => 0, [h, ..] => 1 }` on `a: array` are also falsely
            // refused with `missing match cases: nothing matches array`. Route
            // `Type::Primitive(p)` with `!list && p.contains(Typ::Array)` as
            // `Type::Array(Any)` (keeping `p - Typ::Array` in `rest`) in
            // `Solving::route_in`, and add the same `Typ::Array` case to
            // `StructurePattern::complete_slice` and `StructurePattern::parts_over`.
            // probe:
            // design/review-2026-12-12/repro/t-parser-b-array-prim-slice-soundness.gx
            // (t-parser-b-01)
            // 2026-12-13 gemini: Routed Type::Primitive(p) containing Typ::Array as
            // Array<Any> in Solving::route_in, StructurePattern::{complete_slice,
            // parts_over}, and StructPatternNode::child_types. Pins:
            // typ::bounds::select::tests::same_params_bool_alias_and_leaks_form_siblings_and_array_prim,
            // lang::cr_select_cast::{array_primitive_slice_soundness_and_exhaustiveness,
            // array_primitive_beside_typed_ref_array_refused}.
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
                let tuple_wrap = |ts: Vec<Type>| Type::Tuple(GcSlice::from(ts));
                let r = match &tuples {
                    Type::Tuple(xs) if xs.len() == n => {
                        product(&None, &ps_refs, xs, memo, &tuple_wrap)?
                    }
                    Type::Set(ms) => {
                        let mut local =
                            (memo.is_none() && ms.len() > 1).then(RouteMemo::new);
                        let mut active = match memo {
                            Some(m) => Some(m),
                            None => local.as_mut(),
                        };
                        let mut parts: LPooled<Vec<Type>> = LPooled::take();
                        let mut rests: LPooled<Vec<Type>> = LPooled::take();
                        let mut binds = vec![];
                        for m in ms.iter() {
                            if let Type::Tuple(xs) = m
                                && xs.len() == n
                            {
                                let r = product(
                                    &None,
                                    &ps_refs,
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
                    _ => none(),
                };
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
            (pat, _)
                if let Some((all, list, elems, run, _)) = pat.elems_parts()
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
                    // XCR gemini for claude: [bug/high] Exponential O(2^d) recursion in
                    // `Solving::route_in` on nested slice patterns (`[[[...x...]]]`).
                    // `rs` above already routes each element pattern against `e`, then
                    // this branch allocates a fresh `Pat::Tuple(None, elems.to_vec())`
                    // and calls `Solving::route_memo` with `None` (no memo), re-routing
                    // depth `d - 1` a second time at every nesting level. Repro:
                    // `GRAPHIX_DEEP_SHAPE=slicepat GRAPHIX_DEEP_DEPTH=331 GRAPHIX_DEEP_MODE=check`
                    // with `deep_nesting_does_not_overflow --exact --include-ignored`
                    // hangs >4m at 99.9% CPU (`gdb` SIGXCPU stack loops through
                    // `Solving::route_in` -> `Solving::route_memo` -> `elems`), blocking
                    // the `slow-tests` release gate across all 5 non-`fmt` modes.
                    // Compute the tuple remainder directly from the already-computed `rs`
                    // (`r.part` / `r.rest`) instead of re-routing `elems` through a
                    // synthetic `Pat::Tuple`. (select-slicepat-01)
                    // 2026-12-10 gemini: Computed the length-n tuple remainder directly from
                    // already-routed rs via shared product_rests in Solving::route_in instead of
                    // constructing a synthetic Pat::Tuple and re-routing unmemoized, restoring
                    // linear scaling on nested slice patterns (deep_nesting_does_not_overflow
                    // slicepat@331 passes in 0.06s-4.94s across all modes); regression test
                    // typ::bounds::select::tests::nested_slice_pattern_routing_is_linear.
                    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] The
                    // `elems_left` branch of `Solving::route_in` clones the slice subpatterns `ps`
                    // into a fresh `Pat::Tuple(None, padded)` and calls `self.route_memo(...,
                    // None)`, discarding the active `RouteMemo` and breaking pattern-pointer
                    // stability (the exact pattern `select-slicepat-01` fixed for the
                    // `Type::Array` arm below). On a 222-byte 2-arm depth-14 nested 2-element
                    // slice pattern over `type A = [Array<A>, i64]`, `--check` blows up
                    // exponentially (`d=8` 0.14s, `d=10` 0.29s, `d=12` 1.84s, `d=14` >10s killed),
                    // and also scales exponentially with whole-removing `null`/`bool` leaves where
                    // `product_rests` cannot short-circuit. Route each tuple member of `tuples`
                    // directly through `product` over borrowed `&Pat` slices (using a static
                    // `Pat::Any(None)` for padding) while forwarding `memo`. probe:
                    // design/review-2026-12-12/repro/t-bounds-select-a-elems-left-exponential.sh
                    // 2026-12-13 gemini: Routed elems_left directly through product over borrowed
                    // SmallVec<&Pat> slices forwarding memo (removing synthetic Pat::Tuple
                    // clones). Pin:
                    // typ::bounds::select::tests::nested_slice_pattern_routing_is_linear.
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

            // XCR gemini for gemini: [bug/critical] `Solving::route_in` routes
            // `(Pat::Struct(all, fs, true), Type::Any)` but falls through to `none()`
            // for partial struct patterns (`exhaustive == false`, `{a, ..}`) over
            // `Type::Any` and unbounded rigid type variables `'t`, silently discarding
            // that member whenever a sibling concrete struct reaches the arm (which
            // also shows the `{a, ..}`-beside-`Any` rule in `select.md` is unsound).
            // Over `[{a: i64, b: i64}, 't]` instantiated with `{a: "evil", b: 2}`, the
            // scrutinee normalizes to `{a: [i64, string], b: i64}`, where
            // `fusion::emit::select` (`emit_type_test` / `SelectScrut::Composite`)
            // omits inferred predicate checks and unboxes `"evil"`'s raw ASLR `ArcStr`
            // pointer as an `i64` (`DIVERGENCE`: interp `0` vs JIT `ptr + 1`); over
            // `[(Any, i64), ({a: &mut i64, b: string}, [i64, string])]`, even the
            // interpreter's shape test matches `{a: &mut s, b: "ok"}`, mutating `s:
            // string` to `I64(999)` and aborting the JIT in `FusedKernel`. Decide
            // whether to route `(Pat::Struct(_, _, false), Type::Any)` with `Type::Any`
            // fields or explicitly refuse any arm where `Type::Any` or an unbounded
            // `'t` reaches a partial struct, and ensure `fusion::emit::select` checks
            // inferred predicates on `SelectScrut::Composite` whenever
            // `pat.type_predicate` does not hold `scrut_typ`. probe:
            // design/review-2026-12-12/repro/c-pattern-partial-struct-tvar-jit-confusion.gx
            // (c-pattern-01)
            // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — explicitly refuse any
            // arm where Type::Any or an unbounded rigid 't reaches a partial struct pattern
            // {a, ..} (propagating a real refusal error from Solving::route_in instead of
            // returning none() which gets swallowed inside unions), and also fix
            // fusion::emit::select to check inferred predicates on SelectScrut::Composite
            // whenever pat.type_predicate does not hold scrut_typ.
            // 2026-12-13 gemini: Propagated explicit refusal when Type::Any or an unbounded
            // rigid TVar reaches a partial struct pattern in Solving::route_in (with
            // order-independent product routing) and enabled inferred predicate checks for
            // SelectScrut::Composite in fusion::emit::select. Pins:
            // typ::bounds::select::tests::blind_parameterized_abstract_and_partial_struct_refused_order_independently,
            // lang::cr_select_cast::partial_struct_with_unbounded_tvar_in_union_refused.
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
    pub(super) fn select_route(&mut self, env: &Env, id: usize, t: &Type) -> Result<()> {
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

        // XCR gemini for gemini: [bug/critical] `check_top`, `check_test`, and
        // `check_pat` in `Solving::select_chain_waits` (and `chain_status` in
        // `typ/bounds/mod.rs`) track visited typedefs in `AHashSet<Type>` /
        // `AHashSet<(Type, Type)>`, whose `PartialEq`/`Hash` equates any two distinct
        // unbound `TVar`s (and ignores `TypeRef` resolution cells). Visiting a safe
        // `R<'a>` (`'a: i64`) inserts `R<'a>` into `seen` and causes a sibling `R<'b>`
        // (`'b: Any`) holding an ambiguous `ErrChain<'b>` to collide and be skipped,
        // accepting programs that unpack a flattened runtime error chain at the wrong
        // static type and panic `FusedKernel` (while logging a coverage hole in
        // `--no-fusion`). Split closed vs open refs and compare open/ref types with
        // `strictly_identical` (mirroring `has_errchain`, alongside fixing `small_kind`
        // for `Type::Ref`) in `check_top`, `check_test`, `check_pat`, and
        // `chain_status`. probe:
        // design/review-2026-12-12/repro/t-bounds-select-b-errchain-seen-collision.gx
        // (t-bounds-select-b-03)
        // 2026-12-13 gemini: Keyed select_chain_waits seen sets with cell-identity
        // SeenTypes/SeenPairs so distinct unbound TVars never collapse (chain_status
        // half in bounds/mod.rs is owned by Wave 1-B). Pin:
        // lang::cr_select_cast::errchain_seen_distinguishes_distinct_tvars_refused.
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
    fn route_reach(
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
            self.selects[id].waiting.push(t.clone());
            if self.attempts > 0 {
                self.select_undo.push(SelectUndo::Waiting(id));
            }
            return Ok(());
        }
        if self.select_chain_waits(env, id, &whole)? {
            let made = self.site();
            self.chains.push((Chained::Read(Use::Select(id), t.clone()), made));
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
                    // XCR gemini for gemini: [bug/critical] In
                    // `Solving::select_route_at`, `holds_its_form` checks
                    // `t.contains(env, &t.cow_children(|_| Some(Type::Any)))`, which
                    // preserves `mutable = true` on `Type::ByRef(true, _)` and
                    // invariant params on Rust-backed `Type::Abstract`, so both `&mut
                    // Any` and `db::Tree<Any, Any>` pass even though neither holds all
                    // values of its runtime form. Over an unbounded declared type
                    // variable `'a`, `&mut Any as r` bypasses the open collision
                    // refusal, matches a read-only `&i64` at runtime, writes `"boom"`
                    // into `n: i64`, and panics `FusedKernel` on a slot type mismatch.
                    // Return `false` in `holds_its_form` for `Type::ByRef(true, _)`,
                    // `Type::Fn(_)`, and parameterized Rust-backed `Type::Abstract`,
                    // allowing only `Type::ByRef(false, inner)` whose referent holds
                    // `Type::Any`. probe:
                    // design/review-2026-12-12/repro/t-bounds-select-b-mut-any-tvar.gx
                    // (t-bounds-select-b-01)
                    // 2026-12-13 gemini: Tightened holds_its_form so &mut Any, Fn, and
                    // parameterized Rust abstracts never bypass collision checks
                    // against open/rigid TVars. Pin:
                    // lang::cr_select_cast::mut_any_over_rigid_tvar_and_untestable_prim_containers_refused.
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
            return Err(template.missing_case(&unsplit(&rem)));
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
        // XCR gemini for gemini: [bug/high] Routing a `select` over a flat multi-field
        // struct or tuple with `n` independent 2-field arms (`{f00: null, f01: null,
        // ..} => ...`) splits the residual union `2x` per arm in `product_rests` into
        // `2^n` genuinely distinct struct members, and `Solving::absorbed` then
        // compares every member pairwise via `self.attempt` in `O(M^2) = O(4^n)` time.
        // A 784-byte program with a 20-field struct of `[i64, null]` fields and 10 arms
        // takes ~7.3s in `--check`, quadrupling per added arm while also inflating the
        // catch-all arm's inferred `type_predicate`. Cap or coarsen residual union
        // splitting in `product_rests` past a member budget and avoid `O(M^2)` pairwise
        // `self.attempt` loops in `Solving::absorbed`. probe:
        // design/review-2026-12-12/repro/x-typecheck-patterns-select-product-rests-blowup.gx
        // (x-typecheck-patterns-07)
        // 2026-12-13 gemini: Added coarsening cap on large product_rests branches and
        // bucketed/capped Solving::absorbed to prevent O(2^n) blowup on wide flat structs.
        // Pin:
        // typ::bounds::select::tests::product_rests_and_absorbed_scale_linearly_on_recursive_and_wide_structs.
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
    pub(super) fn looked(&self, env: &Env, id: usize, t: &Type) -> SmallVec<[TVar; 4]> {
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
    pub(super) fn select_waiting(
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

#[cfg(test)]
mod tests {
    use super::{Arm, FALSE, Pat, Solving, TRUE, Use};
    use crate::{
        Gc, GcSlice, LambdaId,
        env::Env,
        typ::{
            TVar, Type,
            cast::tests::{parsed, typed},
            tvar::{AtLevel, Level},
        },
    };
    use ahash::AHashMap;
    use arcstr::ArcStr;
    use compact_str::format_compact;
    use netidx_value::Value;
    use std::time::Instant;

    fn var(name: &str) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::TOP);
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    fn var_at(name: &str, depth: u32) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::Def { depth, owner: LambdaId::new() });
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    fn over(env: &Env, t: &str, vars: &[(&str, &Type)]) -> Type {
        let known = vars.iter().map(|(n, t)| (ArcStr::from(*n), (*t).clone()));
        parsed(env, t).replace_tvars(&AHashMap::from_iter(known))
    }

    fn shown(ts: &[Type]) -> Vec<String> {
        ts.iter().map(|t| t.to_string()).collect()
    }

    #[test]
    fn map_test_covers_map_holding_declared_tvar() {
        let (env, _) = typed(&[], "null");
        for (scrut_spec, map_test_spec, expected_map) in [
            ("[Map<string, 'a>, Array<'a>]", "Map<string, 'u>", "Map<string, 'a>"),
            ("[Map<string, 'a>, Array<'a>]", "Map<'k, 'v>", "Map<string, 'a>"),
            ("[Map<Any, 'a>, Array<'a>]", "Map<Any, 'v>", "Map<Any, 'a>"),
        ] {
            let mut s = Solving::default();
            let (a_decl, ta) = var_at("a", 1);
            let _gate = a_decl.open_rigid();
            let (arr_bind, _) = var_at("arr", 1);
            let (map_bind, _) = var_at("m", 1);
            let (_, tu) = var_at("u", 1);
            let (_, tk) = var_at("k", 1);
            let (_, tv) = var_at("v", 1);
            let arr_pat = s
                .tested(
                    &env,
                    &over(&env, "Array<'u>", &[("u", &tu)]),
                    Pat::Any(Some(arr_bind.clone())),
                    TVar::default(),
                )
                .unwrap();
            let map_pat = s
                .tested(
                    &env,
                    &over(&env, map_test_spec, &[("u", &tu), ("k", &tk), ("v", &tv)]),
                    Pat::Any(Some(map_bind.clone())),
                    TVar::default(),
                )
                .unwrap();
            let id = s.select(
                vec![
                    Arm { pat: arr_pat, guarded: false },
                    Arm { pat: map_pat, guarded: false },
                ],
                ArcStr::from("here"),
            );
            let scrut = over(&env, scrut_spec, &[("a", &ta)]);
            assert!(
                s.watch(&env, &scrut, Use::Select(id)).is_ok(),
                "expected {map_test_spec} to cover {scrut_spec}"
            );
            assert_eq!(shown(&arr_bind.cell_lower()), ["Array<'a>"]);
            assert_eq!(shown(&map_bind.cell_lower()), [expected_map]);
            assert!(s.finish(&env).is_ok());
        }

        // A mismatched key type or concrete value type over an unbounded declared
        // variable must still be refused.
        for bad_test in ["Map<i64, 'u>", "Map<string, i64>"] {
            let mut s = Solving::default();
            let (a_decl, ta) = var_at("a", 1);
            let _gate = a_decl.open_rigid();
            let (_, tu) = var_at("u", 1);
            let arr_pat = s
                .tested(
                    &env,
                    &over(&env, "Array<'u>", &[("u", &tu)]),
                    Pat::Any(None),
                    TVar::default(),
                )
                .unwrap();
            let map_pat = s
                .tested(
                    &env,
                    &over(&env, bad_test, &[("u", &tu)]),
                    Pat::Any(None),
                    TVar::default(),
                )
                .unwrap();
            let id = s.select(
                vec![
                    Arm { pat: arr_pat, guarded: false },
                    Arm { pat: map_pat, guarded: false },
                ],
                ArcStr::from("here"),
            );
            let scrut = over(&env, "[Map<string, 'a>, Array<'a>]", &[("a", &ta)]);
            let err = s.watch(&env, &scrut, Use::Select(id)).unwrap_err();
            assert!(
                err.to_string().contains("missing match cases"),
                "expected missing match cases for {bad_test}, got {err}"
            );
        }
    }

    #[test]
    fn residue_with_open_cell_waits_for_fixing_before_refusal() {
        let (env, _) = typed(&[], "null");
        let tuple_arm = |lit: &str| {
            let (b, _) = var("b");
            Arm {
                pat: Pat::Tuple(
                    None,
                    vec![Pat::Lit(parsed(&env, lit), false), Pat::Any(Some(b))],
                ),
                guarded: false,
            }
        };

        // `let p = never(); select (1, p) { (1, b) => 1 }` agrees with `(1, never())`.
        let mut s = Solving::default();
        let (p, tp) = var("p");
        s.track(&p);
        let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
        let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert_eq!(p.binding(), Some(Type::Bottom));

        // When `p` receives `i64`, the residue is refused with the fixed type.
        let mut s = Solving::default();
        let (p, tp) = var("p");
        s.track(&p);
        let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
        let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        assert!(s.constrain(&env, &parsed(&env, "i64"), &tp).is_ok());
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(
            err.contains("missing match cases: nothing matches (i64, i64)"),
            "unexpected error: {err}"
        );

        // When `p` is fixed to bottom but the first component mismatches the arm's shape,
        // `select_shape` still refuses.
        let mut s = Solving::default();
        let (p, tp) = var("p");
        s.track(&p);
        let id = s.select(vec![tuple_arm("string")], ArcStr::from("here"));
        let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(err.contains("missing match cases"), "unexpected error: {err}");

        // A rigid variable in the residue is refused immediately without waiting.
        let mut s = Solving::default();
        let (a, ta) = var_at("a", 1);
        let _gate = a.open_rigid();
        let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
        let scrut = over(&env, "(i64, 'a)", &[("a", &ta)]);
        let err = s.watch(&env, &scrut, Use::Select(id)).unwrap_err().to_string();
        assert!(err.contains("missing match cases"), "unexpected error: {err}");

        // A quantified cell in a residue never spins in `select_waiting`.
        let mut s = Solving::default();
        let (q, tq) = var_at("q", 1);
        q.generalize();
        let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
        let scrut = over(&env, "(i64, 'q)", &[("q", &tq)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
    }

    #[test]
    fn dead_arms_checks_structural_covers_on_judged_selects() {
        let (env, _) = typed(&[], "null");

        // `Array<i64> as [a, ..]` followed by `Array<i64> as [b, ..]` over
        // `Array<[i64, bool]>` is refused even though `reach` still holds the union.
        let mut s = Solving::default();
        let (a, _) = var("a");
        let (b, _) = var("b");
        let arms = vec![
            Arm {
                pat: Pat::Test(
                    parsed(&env, "Array<i64>"),
                    Box::new(Pat::Elems {
                        all: None,
                        list: false,
                        elems: vec![Pat::Any(Some(a))],
                        open: Some(None),
                    }),
                ),
                guarded: false,
            },
            Arm {
                pat: Pat::Test(
                    parsed(&env, "Array<i64>"),
                    Box::new(Pat::Elems {
                        all: None,
                        list: false,
                        elems: vec![Pat::Any(Some(b))],
                        open: Some(None),
                    }),
                ),
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        assert!(
            s.watch(&env, &parsed(&env, "Array<[i64, bool]>"), Use::Select(id)).is_ok()
        );
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(err.contains("will never match"), "unexpected error: {err}");

        // `[a, ..]` covers `[a, b]` on a judged select.
        let mut s = Solving::default();
        let arms = vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(None)],
                    open: Some(None),
                },
                guarded: false,
            },
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(None), Pat::Any(None)],
                    open: None,
                },
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "Array<i64>"), Use::Select(id)).is_ok());
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(err.contains("will never match"), "unexpected error: {err}");

        // `bool as true` followed by `true` (and reverse) are both refused.
        for reverse in [false, true] {
            let mut s = Solving::default();
            let plain = Arm { pat: Pat::Variant(None, TRUE, vec![]), guarded: false };
            let tested = Arm {
                pat: Pat::Test(
                    parsed(&env, "bool"),
                    Box::new(Pat::Variant(None, TRUE, vec![])),
                ),
                guarded: false,
            };
            let rest = Arm { pat: Pat::Variant(None, FALSE, vec![]), guarded: false };
            let arms = if reverse {
                vec![plain, tested, rest]
            } else {
                vec![tested, plain, rest]
            };
            let id = s.select(arms, ArcStr::from("here"));
            assert!(s.watch(&env, &parsed(&env, "bool"), Use::Select(id)).is_ok());
            let err = s.finish(&env).unwrap_err().to_string();
            assert!(err.contains("will never match"), "unexpected error: {err}");
        }

        // Open slice with non-wildcard element does not cover another open slice
        // (`[1, ..]` vs `[.., 1]` share `Pat::Elems`), and distinct non-null
        // literals remain accepted.
        let mut s = Solving::default();
        let arms = vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Lit(parsed(&env, "i64"), false)],
                    open: Some(None),
                },
                guarded: false,
            },
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Lit(parsed(&env, "i64"), false)],
                    open: Some(None),
                },
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "Array<i64>"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
    }

    #[test]
    fn many_arms_scale_linearly_for_variants_and_literals() {
        let (env, _) = typed(&[], "null");
        let n = 600usize;

        // 600-tag variant union with one arm per tag.
        let members: Vec<Type> = (0..n)
            .map(|i| {
                let tag = format_compact!("`V{i}");
                Type::Variant(
                    ArcStr::from(tag.as_str()),
                    GcSlice::from_iter([parsed(&env, "i64")]),
                    Default::default(),
                )
            })
            .collect();
        let scrut = Type::flatten_set(members);
        let arms: Vec<Arm> = (0..n)
            .map(|i| {
                let tag = format_compact!("`V{i}");
                let (x, _) = var("x");
                let (w, _) = var("w");
                Arm {
                    pat: Pat::Whole(
                        w,
                        Box::new(Pat::Variant(
                            None,
                            ArcStr::from(tag.as_str()),
                            vec![Pat::Any(Some(x))],
                        )),
                    ),
                    guarded: false,
                }
            })
            .collect();
        let start = Instant::now();
        let mut s = Solving::default();
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "600-variant select took {:?}",
            start.elapsed()
        );

        // 1000 literal arms plus catch-all.
        let m = 1000usize;
        let i64_ty = parsed(&env, "i64");
        let mut arms: Vec<Arm> = (0..m)
            .map(|_| {
                let (w, _) = var("w");
                Arm {
                    pat: Pat::Whole(w, Box::new(Pat::Lit(i64_ty.clone(), false))),
                    guarded: false,
                }
            })
            .collect();
        arms.push(Arm { pat: Pat::Any(None), guarded: false });
        let start = Instant::now();
        let mut s = Solving::default();
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "1000-literal select took {:?}",
            start.elapsed()
        );
    }

    #[test]
    fn nested_tuple_over_recursive_union_routes_linearly() {
        let nested_pat = |depth: usize, leaf: TVar| -> Pat {
            let mut p = Pat::Any(Some(leaf));
            for _ in 0..depth {
                p = Pat::Tuple(None, vec![p, Pat::Any(None)]);
            }
            p
        };

        // Recursive union with two tuple members at every level: D=22 must be fast.
        let (env, _) = typed(&[("T", "[(T, i64), ([T, null], string), null]")], "null");
        let mut s = Solving::default();
        let (v, _) = var("v");
        let (w, _) = var("w");
        let arms = vec![
            Arm { pat: nested_pat(22, v.clone()), guarded: true },
            Arm { pat: nested_pat(22, w.clone()), guarded: false },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let start = Instant::now();
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "T"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(!v.cell_lower().is_empty());
        assert!(!w.cell_lower().is_empty());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "D=22 recursive union select took {:?}",
            start.elapsed()
        );

        // Mutually recursive unions at D=22.
        let (env, _) = typed(
            &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
            "null",
        );
        let mut s = Solving::default();
        let (v, _) = var("v");
        let start = Instant::now();
        let id = s.select(
            vec![Arm { pat: nested_pat(22, v.clone()), guarded: false }],
            ArcStr::from("here"),
        );
        assert!(s.watch(&env, &parsed(&env, "T"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(!v.cell_lower().is_empty());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "D=22 mutually recursive select took {:?}",
            start.elapsed()
        );

        // Generic recursive union over a rigid type variable at D=20.
        let (env, _) =
            typed(&[("T<'a>", "[(T<'a>, i64), ([T<'a>, null], string), null]")], "null");
        let mut s = Solving::default();
        let (a_decl, ta) = var_at("a", 1);
        let _gate = a_decl.open_rigid();
        let (v, _) = var_at("v", 1);
        let start = Instant::now();
        let id = s.select(
            vec![
                Arm { pat: nested_pat(20, v.clone()), guarded: false },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        let scrut = over(&env, "T<'a>", &[("a", &ta)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(!v.cell_lower().is_empty());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "D=20 generic recursive select took {:?}",
            start.elapsed()
        );
    }

    #[test]
    fn route_memo_keeps_distinct_unbound_tvars_apart() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var_at("a", 1);
        let (b, tb) = var_at("b", 1);
        let _ga = a.open_rigid();
        let _gb = b.open_rigid();
        let (elem, _) = var_at("elem", 1);
        let arms = vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(Some(elem.clone()))],
                    open: None,
                },
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ];
        let id = s.select(arms, ArcStr::from("here"));
        let scrut = over(&env, "[Array<'a>, Array<'b>]", &[("a", &ta), ("b", &tb)]);
        assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
        let bound = shown(&elem.cell_lower()).join(",");
        assert!(
            bound.contains("'a") && bound.contains("'b"),
            "expected both 'a and 'b in elem binding, got {bound}"
        );
        assert!(s.finish(&env).is_ok());
    }

    #[test]
    fn literal_values_and_directed_slices_coverage_and_routing() {
        let (env, _) = typed(&[], "null");
        let i64_ty = parsed(&env, "i64");
        let u64_ty = parsed(&env, "u64");
        let arr_i64 = parsed(&env, "Array<i64>");
        let lit_i = |n: i64| Pat::LitVal(i64_ty.clone(), Value::I64(n));

        // Repeated literal value is refused; distinct literal values and
        // distinct primitive types with the same numeric value stay accepted.
        let mut s = Solving::default();
        let id = s.select(
            vec![
                Arm { pat: lit_i(1), guarded: false },
                Arm { pat: lit_i(1), guarded: false },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
        assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));

        // Repeated literal across written and inferred tests (`A(1) vs `A(i64) as `A(1)).
        for reverse in [false, true] {
            let mut s = Solving::default();
            let plain = Arm {
                pat: Pat::Variant(None, ArcStr::from("A"), vec![lit_i(1)]),
                guarded: false,
            };
            let tested = Arm {
                pat: Pat::Test(
                    parsed(&env, "`A(i64)"),
                    Box::new(Pat::Variant(None, ArcStr::from("A"), vec![lit_i(1)])),
                ),
                guarded: false,
            };
            let rest = Arm { pat: Pat::Any(None), guarded: false };
            let arms = if reverse {
                vec![plain, tested, rest]
            } else {
                vec![tested, plain, rest]
            };
            let id = s.select(arms, ArcStr::from("here"));
            assert!(s.watch(&env, &parsed(&env, "`A(i64)"), Use::Select(id)).is_ok());
            assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));
        }

        // Distinct literals and distinct types (`1i64` vs `1u64`) stay accepted.
        let mut s = Solving::default();
        let id = s.select(
            vec![
                Arm { pat: lit_i(1), guarded: false },
                Arm { pat: lit_i(2), guarded: false },
                Arm { pat: Pat::LitVal(u64_ty.clone(), Value::U64(1)), guarded: false },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        assert!(s.watch(&env, &parsed(&env, "[i64, u64]"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());

        // Prefix `[1, ..]` covers `[1, 2, ..]` and `[1, 2]`, NOT `[.., 1]`.
        for (a0, a1, should_fail) in [
            (
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1)],
                    tail: None,
                },
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1), lit_i(2)],
                    tail: None,
                },
                true,
            ),
            (
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1)],
                    tail: None,
                },
                Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1), lit_i(2)],
                    open: None,
                },
                true,
            ),
            (
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(2)],
                },
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(1), lit_i(2)],
                },
                true,
            ),
            (
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(2)],
                },
                Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1), lit_i(2)],
                    open: None,
                },
                true,
            ),
            (
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1)],
                    tail: None,
                },
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(1)],
                },
                false,
            ),
            (
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(1)],
                },
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![lit_i(1)],
                    tail: None,
                },
                false,
            ),
            (
                Pat::ElemsPrefix {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(None)],
                    tail: None,
                },
                Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![lit_i(1)],
                },
                true,
            ),
        ] {
            let mut s = Solving::default();
            let id = s.select(
                vec![
                    Arm { pat: a0, guarded: false },
                    Arm { pat: a1, guarded: false },
                    Arm { pat: Pat::Any(None), guarded: false },
                ],
                ArcStr::from("here"),
            );
            assert!(s.watch(&env, &arr_i64, Use::Select(id)).is_ok());
            let res = s.finish(&env);
            if should_fail {
                assert!(
                    res.unwrap_err().to_string().contains("will never match"),
                    "expected dead arm refusal"
                );
            } else {
                assert!(res.is_ok(), "unexpected refusal: {:?}", res.unwrap_err());
            }
        }

        // Suffix routing against `elems_left`: after `[`A, `A]` leaves
        // `(`A, `B) | (`B, `A) | (`B, `B)`, `[.., `A]` takes `(`B, `A)` and
        // `[`B, `A]` after it is unreachable while `[`A, `B]` remains live.
        let arr_ab = parsed(&env, "Array<[`A, `B]>");
        let a = || Pat::Variant(None, ArcStr::from("A"), vec![]);
        let b = || Pat::Variant(None, ArcStr::from("B"), vec![]);
        let mut s = Solving::default();
        let id = s.select(
            vec![
                Arm {
                    pat: Pat::Elems {
                        all: None,
                        list: false,
                        elems: vec![a(), a()],
                        open: None,
                    },
                    guarded: false,
                },
                Arm {
                    pat: Pat::ElemsSuffix {
                        all: None,
                        list: false,
                        head: None,
                        elems: vec![a()],
                    },
                    guarded: false,
                },
                Arm {
                    pat: Pat::Elems {
                        all: None,
                        list: false,
                        elems: vec![b(), a()],
                        open: None,
                    },
                    guarded: false,
                },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        assert!(s.watch(&env, &arr_ab, Use::Select(id)).is_ok());
        assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));

        // 1000 distinct `Pat::LitVal` arms stay linear.
        let mut arms: Vec<Arm> = (0..1000i64)
            .map(|n| {
                let (w, _) = var("w");
                Arm { pat: Pat::Whole(w, Box::new(lit_i(n))), guarded: false }
            })
            .collect();
        arms.push(Arm { pat: Pat::Any(None), guarded: false });
        let start = Instant::now();
        let mut s = Solving::default();
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(
            start.elapsed().as_secs_f64() < 2.0,
            "1000 LitVal arms took {:?}",
            start.elapsed()
        );
    }

    #[test]
    fn nested_slice_pattern_routing_is_linear() {
        use std::time::Instant;
        let (env, _) = typed(&[("A", "[Array<A>, i64]")], "null");
        let mut pat = Pat::LitVal(parsed(&env, "i64"), Value::I64(0));
        for _ in 0..100 {
            pat = Pat::Elems { all: None, list: false, elems: vec![pat], open: None };
        }
        let mut s = Solving::default();
        let id = s.select(
            vec![
                Arm { pat, guarded: false },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        let start = Instant::now();
        assert!(s.watch(&env, &parsed(&env, "A"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).is_ok());
        assert!(
            start.elapsed().as_secs_f64() < 1.0,
            "depth-100 slicepat routing took {:?}",
            start.elapsed()
        );
    }

    #[test]
    fn paired_keeps_untestable_form_across_recursive_typedefs() {
        // Mutually recursive &string vs &mut i64 collision keeps A/A2, never B2.
        let (env, _) = typed(
            &[
                ("A", "[`Node(A2), `Leaf]"),
                ("A2", "[`Node(A), `Ref(&string)]"),
                ("B", "[`Node(B2), `Leaf]"),
                ("B2", "[`Node(B), `Ref(&mut i64)]"),
            ],
            "null",
        );
        let s = Solving::default();
        let res = s.both(&env, true, &parsed(&env, "A"), &parsed(&env, "B"));
        let shown = format!("{res}");
        assert!(
            !shown.contains("B2") && !shown.contains("&mut"),
            "expected untestable &string collision to stay A/A2, got {shown}"
        );

        // Directly recursive Fn collision keeps A.
        let (env, _) = typed(
            &[
                ("F", "[`Node(F), `Fn(fn(i64) -> string)]"),
                ("G", "[`Node(G), `Fn(fn(string) -> i64)]"),
            ],
            "null",
        );
        let res = s.both(&env, true, &parsed(&env, "F"), &parsed(&env, "G"));
        let shown = format!("{res}");
        assert!(
            shown.contains("fn(i64) -> string") && !shown.contains("G"),
            "expected Fn collision to preserve F, got {shown}"
        );

        // Non-colliding recursive typedefs still narrow to the tested type.
        let (env, _) = typed(
            &[
                ("Val", "[`Node(Val), `Int(i64), `Str(string)]"),
                ("IntTree", "[`Node(IntTree), `Int(i64)]"),
            ],
            "null",
        );
        let res = s.both(&env, true, &parsed(&env, "Val"), &parsed(&env, "IntTree"));
        assert!(
            format!("{res}").contains("IntTree"),
            "expected clean recursive narrowing to IntTree, got {res}"
        );
    }

    #[test]
    fn by_test_narrows_elems_marker_and_drops_empty_lengths() {
        use super::{elems, elems_left, left, nothing};
        let (env, _) = typed(&[], "null");
        let s = Solving::default();
        let arr = parsed(&env, "Array<[i64, string]>");
        let rem = elems(&arr, 1, parsed(&env, "(string)"));
        assert!(nothing(&s.by_test(&env, &rem, &parsed(&env, "Array<i64>"), true)));
        let kept = s.by_test(&env, &rem, &parsed(&env, "Array<i64>"), false);
        assert!(elems_left(&kept).is_some(), "expected #elems preserved, got {kept}");
        let taken_zero = left(&parsed(&env, "Array<string>"), 1, usize::MAX);
        assert!(nothing(&s.by_test(
            &env,
            &taken_zero,
            &parsed(&env, "Array<i64>"),
            true
        )));
    }

    #[test]
    fn route_memo_distinguishes_same_named_distinct_typedefs() {
        use super::{Pat, RouteMemo, nothing};
        use crate::{Gc, expr::ModPath, typ::TypeRef};
        use arcstr::literal;
        use netidx_value::Typ;
        let mut env = Env::default();
        let root = ModPath::root();
        let m1 = ModPath::from(["m1"]);
        let m2 = ModPath::from(["m2"]);
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        env.deftype(
            &m1,
            "T",
            triomphe::Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::Null.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        env.deftype(
            &m2,
            "T",
            triomphe::Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::String.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let mk_imp = |scope: &ModPath| crate::env::ImportEntry {
            scope: scope.clone(),
            name: "T".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: triomphe::Arc::new(std::sync::atomic::AtomicBool::new(false)),
        };
        env.import(&root, "T", mk_imp(&m1), true).unwrap();
        let t_null = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        )));
        t_null.seed_refs(&env);
        env.import(&root, "T", mk_imp(&m2), true).unwrap();
        let t_str = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        )));
        t_str.seed_refs(&env);

        let a_pair = Type::Tuple(GcSlice::from_iter([
            Type::Variant(literal!("A"), GcSlice::from_iter([]), Default::default()),
            t_null,
        ]));
        let b_pair = Type::Tuple(GcSlice::from_iter([
            Type::Variant(literal!("B"), GcSlice::from_iter([]), Default::default()),
            t_str,
        ]));
        let scrut = Type::Set(GcSlice::from_iter([a_pair, b_pair]));
        let pat = Pat::Tuple(
            None,
            vec![
                Pat::Any(None),
                Pat::Test(Type::Primitive(Typ::Null.into()), Box::new(Pat::Any(None))),
            ],
        );
        let s = Solving::default();
        let mut memo = RouteMemo::new();
        let r = s
            .route_memo(
                &env,
                &pat,
                &scrut,
                super::RouteOpts::default_route(),
                Some(&mut memo),
            )
            .unwrap();
        assert!(!nothing(&r.part));
        assert!(
            !nothing(&r.rest),
            "(`B, m2::T) must remain uncovered after routing (_, null)"
        );
    }

    #[test]
    fn blind_parameterized_abstract_and_partial_struct_refused_order_independently() {
        use super::{Pat, RouteMemo, RouteOpts, nothing};
        use crate::{
            expr::{ModPath, TypeDefBody},
            typ::{AbstractId, TVar},
        };
        use arcstr::literal;
        let mut env = Env::default();
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        let param = TVar::empty_named(literal!("a"));
        env.deftype(
            &ModPath::root(),
            "W",
            triomphe::Arc::from_iter([(param.clone(), None)]),
            &TypeDefBody::Abstract(Some(Type::TVar(param))),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
        let wid = AbstractId::of(&ModPath::root(), "W");
        let s = Solving::default();
        let mut memo = RouteMemo::new();

        // v@ W(_) over [W<i64>, Any] refuses (even though W<i64> is present)
        let cap_v = TVar::default();
        let pat_cap = Pat::Abs(Some(cap_v), wid, Box::new(Pat::Any(None)));
        let scrut_union = Type::Set(GcSlice::from_iter([
            Type::Abstract { id: wid, params: GcSlice::from_iter([parsed(&env, "i64")]) },
            Type::Any,
        ]));
        let err = s
            .route_memo(
                &env,
                &pat_cap,
                &scrut_union,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .err()
            .expect("expected blind abstract refusal");
        assert!(
            err.to_string().contains("a name over the whole of a W needs its instance")
        );

        // W(x) without whole-capture over Any succeeds and keeps part = Type::Any
        let inner_v = TVar::default();
        let pat_nocap = Pat::Abs(None, wid, Box::new(Pat::Any(Some(inner_v))));
        let ok = s
            .route_memo(
                &env,
                &pat_nocap,
                &Type::Any,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .unwrap();
        assert_eq!(ok.part, Type::Any);

        // Partial struct {a, ..} over Any refuses, but ({a, ..}, `K) over (Any, `J) returns none()
        let partial = Pat::Struct(None, vec![(literal!("a"), Pat::Any(None))], false);
        let err = s
            .route_memo(
                &env,
                &partial,
                &Type::Any,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .err()
            .expect("expected partial struct refusal");
        assert!(err.to_string().contains("partial struct pattern"));

        let k_tag = Pat::Variant(None, literal!("K"), vec![]);
        let tup_pat = Pat::Tuple(None, vec![partial, k_tag]);
        let j_pair = Type::Tuple(GcSlice::from_iter([
            Type::Any,
            Type::Variant(literal!("J"), GcSlice::from_iter([]), Default::default()),
        ]));
        let res = s
            .route_memo(
                &env,
                &tup_pat,
                &j_pair,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .unwrap();
        assert!(nothing(&res.part));
    }

    #[test]
    fn nested_markers_preserved_in_both_and_less_with_noerror_tvar() {
        use super::{elems, elems_left, left, lengths, nothing};
        use crate::typ::{Bound, TVar};
        use arcstr::literal;
        let env = Env::default();
        let s = Solving::default();

        // #lengths nested inside a Tuple is preserved and narrowed through both & less
        let arr_u = parsed(&env, "Array<[i64, string]>");
        let non_empty = left(&arr_u, 1, usize::MAX);
        let tup = Type::Tuple(GcSlice::from_iter([non_empty, parsed(&env, "i64")]));
        let test = parsed(&env, "(Array<i64>, i64)");
        let hit = s.by_test(&env, &tup, &test, true);
        let Type::Tuple(parts) = &hit else { panic!("expected Tuple, got {hit}") };
        assert!(lengths(&parts[0]).is_some(), "expected nested #lengths in {hit}");
        let miss = s.by_test(&env, &tup, &test, false);
        let Type::Tuple(mparts) = &miss else { panic!("expected Tuple, got {miss}") };
        assert!(lengths(&mparts[0]).is_some(), "expected nested #lengths in miss {miss}");

        // #elems nested inside a Tuple is preserved
        let el = elems(&arr_u, 1, parsed(&env, "(string)"));
        let etup = Type::Tuple(GcSlice::from_iter([el, parsed(&env, "i64")]));
        assert!(nothing(&s.by_test(&env, &etup, &test, true)));
        let em = s.by_test(&env, &etup, &test, false);
        let Type::Tuple(eparts) = &em else { panic!("expected Tuple, got {em}") };
        assert!(elems_left(&eparts[0]).is_some());

        // NoError rigid TVar minus error stays the rigid TVar (not Any)
        let a = TVar::empty_named(literal!("a"));
        let _rg = a.open_rigid();
        a.add_cell_constraint(Type::Bound(Bound::NoError));
        let ta = Type::TVar(a.clone());
        let rem = s.by_test(&env, &ta, &parsed(&env, "error"), false);
        assert!(
            matches!(&rem, Type::TVar(v) if v.same_cell(&a)),
            "expected 'a preserved, got {rem}"
        );
    }

    #[test]
    fn product_rests_and_absorbed_scale_linearly_on_recursive_and_wide_structs() {
        use super::{Pat, RouteMemo, RouteOpts, nothing};
        use crate::{
            expr::{ModPath, TypeDefBody, WrittenAt},
            typ::TypeRef,
        };
        use arcstr::literal;
        use std::time::Instant;
        let mut env = Env::default();
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        let expr_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["Expr"]),
            GcSlice::from_iter([]),
        )));
        let body = Type::Set(GcSlice::from_iter([
            Type::Variant(
                literal!("Add"),
                GcSlice::from_iter([expr_ref.clone(), expr_ref.clone()]),
                WrittenAt::default(),
            ),
            Type::Variant(
                literal!("Lit"),
                GcSlice::from_iter([parsed(&env, "i64")]),
                WrittenAt::default(),
            ),
        ]));
        env.deftype(
            &ModPath::root(),
            "Expr",
            triomphe::Arc::from_iter([]),
            &TypeDefBody::Alias(body),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
        expr_ref.seed_refs(&env);

        let lit0 = Pat::Variant(
            None,
            literal!("Lit"),
            vec![Pat::LitVal(parsed(&env, "i64"), Value::I64(0))],
        );
        let mut pat = lit0.clone();
        for _ in 0..15 {
            pat = Pat::Variant(None, literal!("Add"), vec![pat, lit0.clone()]);
        }
        let s = Solving::default();
        let mut memo = RouteMemo::new();
        let t0 = Instant::now();
        let r = s
            .route_memo(
                &env,
                &pat,
                &expr_ref,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .unwrap();
        assert!(!nothing(&r.part));
        assert!(matches!(r.rest, Type::Ref(_)), "expected Ref preserved, got {}", r.rest);
        assert!(t0.elapsed().as_millis() < 200, "took {:?}", t0.elapsed());
    }

    #[test]
    fn same_params_bool_alias_and_leaks_form_siblings_and_array_prim() {
        use super::{Pat, RouteMemo, RouteOpts, nothing, same_params, split};
        use crate::{
            expr::{ModPath, TypeDefBody},
            typ::{AbstractId, Mutability, TVar, TypeRef},
        };
        use arcstr::literal;
        use netidx_value::Typ;
        let mut env = Env::default();
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        env.deftype(
            &ModPath::root(),
            "B",
            triomphe::Arc::from_iter([]),
            &TypeDefBody::Alias(Type::Primitive(Typ::Bool.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let param = TVar::empty_named(literal!("a"));
        env.deftype(
            &ModPath::root(),
            "W",
            triomphe::Arc::from_iter([(param.clone(), None)]),
            &TypeDefBody::Abstract(Some(Type::TVar(param))),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
        let wid = AbstractId::of(&ModPath::root(), "W");
        let b_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["B"]),
            GcSlice::from_iter([]),
        )));
        b_ref.seed_refs(&env);
        let split_bool = split(&Type::Primitive(Typ::Bool.into()));
        assert_eq!(same_params(&env, &wid, &[b_ref], &[split_bool]), Some(true));

        // Disjoint sibling separates untestable ByRef in leaks_form
        let s = Solving::default();
        let p_str = Type::Tuple(GcSlice::from_iter([
            Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "string"))),
            parsed(&env, "string"),
        ]));
        let p_int = Type::Tuple(GcSlice::from_iter([
            Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "i64"))),
            parsed(&env, "i64"),
        ]));
        assert!(!s.leaks_form(&env, &p_str, &p_int));

        // Type::Primitive(Typ::Array) routes [h, ..] to h: Any
        let h_var = TVar::default();
        let pat_slice = Pat::ElemsPrefix {
            all: None,
            list: false,
            elems: vec![Pat::Any(Some(h_var.clone()))],
            tail: None,
        };
        let mut memo = RouteMemo::new();
        let arr_prim = Type::Primitive(Typ::Array.into());
        let r = s
            .route_memo(
                &env,
                &pat_slice,
                &arr_prim,
                RouteOpts::default_route(),
                Some(&mut memo),
            )
            .unwrap();
        assert!(!nothing(&r.part));
        assert!(r.binds.iter().any(|(v, t)| v.same_cell(&h_var) && *t == Type::Any));
    }

    #[test]
    fn trying_rolls_back_select_hits_and_waiting() {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (x, tx) = var("x");
        s.track(&x);
        let id = s.select(
            vec![
                Arm {
                    pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(None))),
                    guarded: false,
                },
                Arm {
                    pat: Pat::Test(parsed(&env, "string"), Box::new(Pat::Any(None))),
                    guarded: false,
                },
            ],
            arcstr::ArcStr::from("here"),
        );
        s.watch(&env, &tx, Use::Select(id)).unwrap();
        s.constrain(&env, &parsed(&env, "i64"), &tx).unwrap();

        // A failed speculative probe pushing `string` must roll back `hit[1]`,
        // `seen`, and `waiting` so dead-arm checking still rejects the dead arm.
        let ok = s.trying(false, |s| {
            s.constrain(&env, &parsed(&env, "string"), &tx)?;
            assert!(s.selects[id].hit[1]);
            anyhow::bail!("abort probe")
        });
        assert!(!ok);
        assert!(!s.selects[id].hit[1]);
        assert!(s.selects[id].hit[0]);
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(err.contains("will never match"), "unexpected error: {err}");
    }
}
