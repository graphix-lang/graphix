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
    env::Env,
    expr::{At, Expr, WrittenAt},
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, TVar, Type, TypeRef, cast::Indiscernible, node_addr,
        setops::strictly_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

#[derive(Clone, Debug)]
pub enum Pat {
    /// Admits everything; binds it where named.
    Any(Option<TVar>),
    /// A run-time type test, then a structure.
    Test(Type, Box<Pat>),
    /// A literal of a primitive type: `whole` where the literal is every
    /// value of the type (`null`).
    Lit(Type, bool),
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
    Or(Vec<Pat>),
    /// An abstract type's constructor around what it holds.
    Abs(Option<TVar>, AbstractId, Box<Pat>),
    /// A pattern, and a cell that takes the whole of what it admits.
    Whole(TVar, Box<Pat>),
}

impl Pat {
    /// Whether every value `other` admits, this pattern admits, whatever
    /// the scrutinee's type: its structure alone takes all of `other`'s.
    fn covers(&self, other: &Pat) -> bool {
        ensure_sufficient(|| match (self, other) {
            (Pat::Whole(_, p), q) => p.covers(q),
            (p, Pat::Whole(_, q)) => p.covers(q),
            (Pat::Any(_), _) => true,
            (Pat::Or(ps), q) if ps.iter().any(|p| p.covers(q)) => true,
            (p, Pat::Or(qs)) => qs.iter().all(|q| p.covers(q)),
            (Pat::Test(t, p), Pat::Test(u, q)) => t == u && p.covers(q),
            (Pat::Lit(t, true), Pat::Lit(u, true)) => t == u,
            (Pat::Tuple(_, ps), Pat::Tuple(_, qs)) => {
                ps.len() == qs.len() && ps.iter().zip(qs).all(|(p, q)| p.covers(q))
            }
            (Pat::Variant(_, a, ps), Pat::Variant(_, b, qs)) => {
                a == b
                    && ps.len() == qs.len()
                    && ps.iter().zip(qs).all(|(p, q)| p.covers(q))
            }
            (Pat::Struct(_, fs, exhaustive), Pat::Struct(_, gs, other_exhaustive)) => {
                (!exhaustive || (*other_exhaustive && fs.len() == gs.len()))
                    && fs.iter().all(|(n, p)| {
                        gs.iter().find(|(m, _)| m == n).is_some_and(|(_, q)| p.covers(q))
                    })
            }
            (Pat::Abs(_, a, p), Pat::Abs(_, b, q)) => a == b && p.covers(q),
            _ => false,
        })
    }

    /// The test of a pattern that takes every value passing it: one
    /// written over a name or `_`.
    fn whole_test(&self) -> Option<&Type> {
        match self {
            Pat::Whole(_, p) => p.whole_test(),
            Pat::Test(t, p) if p.takes_all() => Some(t),
            _ => None,
        }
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
        let all = |ps: &[Pat]| -> Arc<[Type]> {
            Arc::from_iter(ps.iter().map(|p| p.admits().unwrap_or(Type::Any)))
        };
        match self {
            Pat::Any(_) | Pat::Struct(_, _, false) | Pat::Abs(..) => None,
            Pat::Test(t, _) | Pat::Lit(t, _) => Some(t.clone()),
            Pat::Tuple(_, ps) => Some(Type::Tuple(all(ps))),
            Pat::Variant(_, tag, ps) => {
                Some(Type::Variant(tag.clone(), all(ps), WrittenAt::default()))
            }
            Pat::Struct(_, fs, true) => {
                Some(Type::Struct(Arc::from_iter(fs.iter().map(|(n, p)| {
                    (n.clone(), p.admits().unwrap_or(Type::Any), WrittenAt::default())
                }))))
            }
            Pat::Elems { list: false, .. } => Some(Type::Array(Arc::new(Type::Any))),
            Pat::Elems { list: true, .. } => Some(Type::List(Arc::new(Type::Any))),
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
            | Pat::Abs(all, ..) => all.is_some(),
            Pat::Any(_) | Pat::Lit(..) | Pat::Test(..) | Pat::Or(_) | Pat::Whole(..) => {
                false
            }
        }
    }

    /// The abstract type whose constructor here takes nothing out of a
    /// value whose instance is not known ([`blind`]), `captured` where a
    /// capture stands over this pattern.
    fn blind(&self, env: &Env, captured: bool) -> Option<ArcStr> {
        let captured = captured || self.captures();
        match self {
            Pat::Any(_) | Pat::Lit(..) => None,
            Pat::Abs(_, id, p) => {
                blind(env, id, captured).or_else(|| p.blind(env, captured))
            }
            Pat::Test(_, p) | Pat::Whole(_, p) => p.blind(env, captured),
            Pat::Tuple(_, ps) | Pat::Variant(_, _, ps) | Pat::Or(ps) => {
                ps.iter().find_map(|p| p.blind(env, captured))
            }
            Pat::Elems { elems, .. } => elems.iter().find_map(|p| p.blind(env, captured)),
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
    (captured && !made.widest_holds_each(env)).then(|| made.name.clone())
}

#[derive(Clone, Debug)]
pub struct Arm {
    pub pat: Pat,
    pub guarded: bool,
}

/// Inside a select `bool` is the union of two tags, so that `true` and
/// `false` arms each take their half.
pub const TRUE: ArcStr = literal!("#true");
pub const FALSE: ArcStr = literal!("#false");

fn tag(name: &ArcStr, parts: impl IntoIterator<Item = Type>) -> Type {
    Type::Variant(name.clone(), Arc::from_iter(parts), WrittenAt::default())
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
#[derive(Clone, Copy, PartialEq, Eq)]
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
}
/// Whether `t` is a residual's marker around the type it is a part of.
fn marked(t: &Type) -> bool {
    lengths(t).is_some()
        || payload_left(t).is_some()
        || elems_left(t).is_some()
        || within_left(t).is_some()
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
fn empty(t: &Type) -> bool {
    type Judged = Option<LPooled<AHashMap<usize, bool>>>;
    fn parts(t: &Type, judged: &mut Judged) -> bool {
        match t {
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().any(|t| part(t, judged))
            }
            Type::Struct(fs) => fs.iter().any(|(_, t, _)| part(t, judged)),
            Type::Set(ms) => ms.iter().all(|t| part(t, judged)),
            t => nothing(t),
        }
    }
    // each product shared under another judged once
    fn part(t: &Type, judged: &mut Judged) -> bool {
        match t {
            Type::TVar(tv) => tv.binding().is_some_and(|b| part(&b, judged)),
            Type::Tuple(_) | Type::Variant(..) | Type::Struct(_) | Type::Set(_) => {
                let Some(node) = node_addr(t) else { return parts(t, judged) };
                if let Some(e) = judged.as_ref().and_then(|j| j.get(&node)) {
                    return *e;
                }
                let e = ensure_sufficient(|| parts(t, judged));
                judged.get_or_insert_with(LPooled::take).insert(node, e);
                e
            }
            t => nothing(t),
        }
    }
    match t {
        Type::TVar(tv) => tv.binding().is_some_and(|b| empty(&b)),
        t => parts(t, &mut None),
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
#[derive(Debug)]
pub struct Template {
    pub(super) arms: Vec<Arm>,
    at: ArcStr,
}

impl Template {
    pub(super) fn parts(&self) -> (&[Arm], &ArcStr) {
        (&self.arms, &self.at)
    }

    pub(super) fn of_parts(arms: Vec<Arm>, at: ArcStr) -> Self {
        Self { arms, at }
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
    pub(super) template: Arc<Template>,
    hit: Vec<bool>,
    pub(super) routed: bool,
    /// A copy made for an instance of a generic definition: an arm
    /// nothing reaches there is no dead arm.
    pub(super) instance: bool,
    /// Where the select is written; for an instance's copy, where the use
    /// that made the instance is.
    made: Option<super::Made>,
    pub(super) waiting: Vec<Type>,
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
struct Routed {
    part: Type,
    rest: Type,
    binds: Vec<(TVar, Type)>,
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
                let holds = |a: &Type, b: &Type| a.contains(env, b).unwrap_or(false);
                if !holds(p, q) || !holds(q, p) {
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
    let mut each =
        |ts: &mut dyn Iterator<Item = &Type>| ts.for_each(|t| undecided(t, out));
    match t {
        Type::TVar(tv) if tv.is_rigid() => (),
        Type::TVar(tv) => {
            if !out.iter().any(|u| u.same_cell(tv)) {
                out.push(tv.clone())
            }
        }
        Type::Array(t) | Type::List(t) | Type::Error(t) | Type::ByRef(_, t) => {
            each(&mut std::iter::once(&**t))
        }
        Type::Map(m) => each(&mut [&m.key, &m.value].into_iter()),
        Type::Tuple(ts) | Type::Variant(_, ts, _) | Type::Set(ts) => each(&mut ts.iter()),
        Type::Abstract { params, .. } => each(&mut params.iter()),
        Type::Ref(r) => each(&mut r.params.iter()),
        Type::Struct(fs) => each(&mut fs.iter().map(|(_, t, _)| t)),
        _ => (),
    }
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
        Ok(match (&inner, own.is_empty()) {
            (Pat::Any(Some(_)), _) | (_, true) => Pat::Test(test, Box::new(inner)),
            (_, false) => Pat::Test(test, Box::new(Pat::Whole(whole, Box::new(inner)))),
        })
    }

    /// A select of `arms`, written at `at`: a use to register on its
    /// scrutinee.
    pub fn select(&mut self, arms: Vec<Arm>, at: ArcStr) -> usize {
        let hit = vec![false; arms.len()];
        let made = self.site();
        self.selects.push(Select {
            template: Arc::new(Template { arms, at }),
            hit,
            routed: false,
            instance: false,
            made,
            waiting: vec![],
            seen: vec![],
            scrutinees: vec![],
            written: None,
            sites: None,
        });
        self.selects.len() - 1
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
    ) -> Arc<Template> {
        let arms = of
            .arms
            .iter()
            .map(|a| Arm {
                pat: a.pat.map_cells(&mut |v| f(self, v)),
                guarded: a.guarded,
            })
            .collect();
        Arc::new(Template { arms, at: of.at.clone() })
    }

    /// The cells a select's patterns bind.
    pub(super) fn select_cells(&self, id: usize) -> SmallVec<[TVar; 4]> {
        let mut out = SmallVec::new();
        self.selects[id].template.cells(&mut out);
        out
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
            t if empty(t) => Type::Bottom,
            _ => t,
        }
    }

    /// What a declared variable is known to be: its bounds, anything with
    /// none.
    fn bound_of(&self, env: &Env, v: &TVar) -> Type {
        v.cell_above()
            .iter()
            .filter(|u| {
                open(&shallow(u)).is_none()
                    && !matches!(u, Type::Bound(_))
                    && !u.is_trait_ref(env)
            })
            .fold(Type::Any, |b, u| self.both(env, true, &b, &split(&deep(u))))
    }

    /// The values in both `a` and `b`; where `b` is a `test`, the values
    /// of `a` that pass it, which is more where the test cannot tell.
    pub(super) fn both(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        self.paired(Walk::Both(test), a, b, || {
            ensure_sufficient(|| self.both_in(env, test, a, b))
        })
    }

    /// The walk `f` of `a` and `b`, once for a pair holding a typedef's
    /// name ([`Walks`]).
    fn paired(&self, walk: Walk, a: &Type, b: &Type, f: impl Fn() -> Type) -> Type {
        // names recur out of step, so a pair with one name is a pair
        let (a, b) = match (shallow(a), shallow(b)) {
            (a, b)
                if (matches!(a, Type::Ref(_)) || matches!(b, Type::Ref(_)))
                    && !strictly_identical(&a, &b) =>
            {
                (a, b)
            }
            _ => return f(),
        };
        let same = |w: Walk, x: &Type, y: &Type| {
            w == walk && strictly_identical(x, &a) && strictly_identical(y, &b)
        };
        // every value the pair could give, by name
        let all = || match walk {
            Walk::Both(true) => b.clone(),
            Walk::Less(_) | Walk::Both(false) => a.clone(),
        };
        let before = {
            let mut walks = self.walks.borrow_mut();
            let whole = walks.whole[walk.kind()];
            if let Some(p) = walks.open.iter_mut().find(|p| same(p.0, &p.1, &p.2)) {
                p.3 = true;
                walks.rested += 1;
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
                let left = match rests && !nothing(&left) {
                    true => all(),
                    false => left,
                };
                walks.done.push((walk, a.clone(), b.clone(), left.clone(), rests));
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

    fn both_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let (a, b) = (plain(self.expand(env, a)), plain(self.expand(env, b)));
        let each = |xs: &[Type], ys: &[Type]| -> Option<Arc<[Type]>> {
            let ts: SmallVec<[Type; 4]> =
                xs.iter().zip(ys).map(|(x, y)| self.both(env, test, x, y)).collect();
            (!ts.iter().any(nothing)).then(|| Arc::from_iter(ts))
        };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => a,
            (Type::Any, t) | (t, Type::Any) => t.clone(),
            // what passes a test holding a declared variable's whole bound
            // is the variable
            (Type::TVar(v), t)
                if test
                    && v.is_rigid()
                    && nothing(&self.less(env, true, &self.bound_of(env, v), t)) =>
            {
                a.clone()
            }
            (Type::TVar(v), t) | (t, Type::TVar(v)) => {
                let r = self.both(env, test, &self.bound_of(env, v), t);
                // a variable that holds no error has none in common with
                // anything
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
            (Type::Error(_), p) | (p, Type::Error(_)) if has(p, Typ::Error) => match &a {
                Type::Error(_) => a,
                _ => b,
            },
            (Type::Array(_), p) | (p, Type::Array(_)) if has(p, Typ::Array) => match &a {
                Type::Array(_) => a,
                _ => b,
            },
            (Type::Array(x), Type::Array(y)) => {
                Type::Array(Arc::new(self.both(env, test, x, y)))
            }
            (Type::List(x), Type::List(y)) => {
                Type::List(Arc::new(self.both(env, test, x, y)))
            }
            (Type::Map(_), p) | (p, Type::Map(_)) if has(p, Typ::Map) => match &a {
                Type::Map(_) => a,
                _ => b,
            },
            // an empty map is a value of any two map types
            (Type::Map(x), Type::Map(y)) => Type::map(
                self.both(env, test, &x.key, &y.key),
                self.both(env, test, &x.value, &y.value),
            ),
            (Type::Error(x), Type::Error(y)) => match self.both(env, test, x, y) {
                t if nothing(&t) => Type::Bottom,
                t => Type::Error(Arc::new(t)),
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
                    false => Type::Struct(Arc::from_iter(fs)),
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
            _ => Type::Bottom,
        }
    }

    /// What of `t` passes the type test `test` (`passes`), or fails it. A
    /// part of `t` the arms before left as a marker (arrays of some lengths,
    /// what is left of a payload) is a part of the type it marks: it passes
    /// whole where that type holds nothing outside the test, fails whole
    /// where it holds nothing of it, and keeps its marker either way.
    fn by_test(&self, env: &Env, t: &Type, test: &Type, passes: bool) -> Type {
        match t {
            Type::Set(ms) => {
                union_of(ms.iter().map(|m| self.by_test(env, m, test, passes)))
            }
            m if marked(m) => {
                let whole = plain(m.clone());
                let some = match passes {
                    true => self.both(env, true, &whole, test),
                    false => self.less(env, true, &whole, test),
                };
                match nothing(&some) {
                    true => Type::Bottom,
                    false => m.clone(),
                }
            }
            t => match passes {
                true => self.both(env, true, t, test),
                false => self.less(env, true, t, test),
            },
        }
    }

    /// The values of `a` not in `b`; where `b` is a `test`, those that do
    /// not pass it.
    pub(super) fn less(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        self.paired(Walk::Less(test), a, b, || {
            ensure_sufficient(|| self.less_in(env, test, a, b))
        })
    }

    fn less_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let (a, b) = (plain(self.expand(env, a)), plain(self.expand(env, b)));
        // a product less a product: the products that differ from it in a
        // first component
        let product = |xs: &[Type], ys: &[Type], wrap: &dyn Fn(Arc<[Type]>) -> Type| {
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
                        out.push(wrap(Arc::from_iter(ts)))
                    }
                }
            }
            union_of(out)
        };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => Type::Bottom,
            (_, Type::Any) | (Type::Bottom, _) => Type::Bottom,
            (Type::TVar(v), _) => self.less(env, test, &self.bound_of(env, v), &b),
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
            (Type::Array(x), Type::Array(y)) | (Type::List(x), Type::List(y))
                if nothing(&self.less(env, test, x, y)) =>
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
                left => Type::Error(Arc::new(left)),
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
                    Type::Struct(Arc::from_iter(
                        fields.map(|(f, t)| (f.0.clone(), t.clone(), f.2)),
                    ))
                })
            }
            _ => a,
        }
    }

    fn route(&self, env: &Env, pat: &Pat, t: &Type) -> Routed {
        ensure_sufficient(|| {
            let captured = pat.captures() as u32;
            self.captures.set(self.captures.get() + captured);
            let r = self.route_in(env, pat, t);
            self.captures.set(self.captures.get() - captured);
            r
        })
    }

    fn route_in(&self, env: &Env, pat: &Pat, t: &Type) -> Routed {
        let t = self.expand(env, t);
        if let Pat::Whole(v, p) = pat {
            let mut r = self.route(env, p, &t);
            if !nothing(&r.part) {
                r.binds.push((v.clone(), r.part.clone()))
            }
            return r;
        }
        // a pattern that looks into a declared variable sees its bound,
        // or what the arms before left of it; what it leaves is still
        // the variable, for an arm that names it
        let within = within_left(&t).or_else(|| match &t {
            Type::TVar(v) => Some((t.clone(), self.bound_of(env, v))),
            _ => None,
        });
        if let (Some((var, left)), false) = (within, matches!(pat, Pat::Any(_))) {
            let mut r = self.route(env, pat, &left);
            // a variable that holds no error gives a pattern none
            let no_error = matches!(&var, Type::TVar(v)
                if v.cell_above().contains(&Type::Bound(Bound::NoError)));
            if no_error {
                let errors = Type::Primitive(Typ::Error.into());
                r.part = self.less(env, false, &r.part, &errors);
                if nothing(&r.part) {
                    return Routed { part: Type::Bottom, rest: t.clone(), binds: vec![] };
                }
            }
            let rest = match nothing(&r.rest) {
                true => Type::Bottom,
                false => tag(&ArcStr::from(WITHIN), [var, r.rest.clone()]),
            };
            return Routed { rest, ..r };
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
            let traits = bounds.iter().filter_map(|b| match b {
                Type::Ref(tr) => env.trait_of_ref(tr),
                _ => None,
            });
            let impls = traits.filter_map(|id| env.impls_of(id));
            let members: Vec<Type> = impls
                .flat_map(|l| {
                    l.iter().filter_map(|im| im.target.fill_hole(arg)).collect::<Vec<_>>()
                })
                .collect();
            let r = self.route(env, pat, &split(&union_of(members)));
            return Routed { rest: t.clone(), ..r };
        }
        if let Type::Set(ms) = &t {
            let (mut parts, mut rests, mut binds) = (vec![], vec![], vec![]);
            for m in ms.iter() {
                let r = self.route(env, pat, m);
                parts.push(r.part);
                rests.push(r.rest);
                binds.extend(r.binds)
            }
            return Routed { part: union_of(parts), rest: union_of(rests), binds };
        }
        let named = |v: &Option<TVar>, part: &Type, mut binds: Vec<(TVar, Type)>| {
            if let Some(v) = v {
                binds.push((v.clone(), part.clone()))
            }
            binds
        };
        let none = || Routed { part: Type::Bottom, rest: t.clone(), binds: vec![] };
        // each sub-pattern over its component; the part is a product, the
        // rest the products that fail in a first component
        let product = |all: &Option<TVar>,
                       ps: &[&Pat],
                       xs: &[Type],
                       wrap: &dyn Fn(Vec<Type>) -> Type| {
            let rs: Vec<Routed> =
                ps.iter().zip(xs).map(|(p, x)| self.route(env, p, x)).collect();
            let mut rests = vec![];
            for (i, r) in rs.iter().enumerate() {
                if !nothing(&r.rest) {
                    let mut ts: Vec<Type> =
                        rs[..i].iter().map(|r| r.part.clone()).collect();
                    ts.push(r.rest.clone());
                    ts.extend(xs[i + 1..].iter().cloned());
                    if !ts.iter().any(nothing) {
                        rests.push(wrap(ts))
                    }
                }
            }
            match rs.iter().any(|r| nothing(&r.part)) {
                true => none(),
                false => {
                    let part = wrap(rs.iter().map(|r| r.part.clone()).collect());
                    let binds = rs.into_iter().flat_map(|r| r.binds).collect();
                    Routed {
                        binds: named(all, &part, binds),
                        part,
                        rest: union_of(rests),
                    }
                }
            }
        };
        let any = |n: usize| vec![Type::Any; n];
        match (pat, &t) {
            (_, t) if nothing(t) => none(),
            (Pat::Any(v), _) => Routed {
                part: t.clone(),
                rest: Type::Bottom,
                binds: named(v, &t, vec![]),
            },
            (Pat::Test(test, p), _) => {
                let test = split(test);
                let r = self.route(env, p, &self.by_test(env, &t, &test, true));
                let rest =
                    union_of([self.by_test(env, &t, &test, false), r.rest.clone()]);
                Routed { rest, ..r }
            }
            (Pat::Lit(lit, whole), _) => {
                let rest = match whole {
                    true => self.less(env, true, &t, lit),
                    false => t.clone(),
                };
                Routed { part: self.both(env, true, &t, lit), rest, binds: vec![] }
            }
            // which instance it is is not known: the payload is read as
            // every instance's fits, and no name takes the whole of a type
            // no one instance holds
            (Pat::Abs(all, id, p), Type::Any) => match env.abstract_reps.get(id) {
                Some(_) if blind(env, id, self.captures.get() > 0).is_some() => none(),
                Some(made) => {
                    let params: Arc<[Type]> = Arc::from_iter(made.widest());
                    let whole = Type::Abstract { id: *id, params };
                    let r = self.route(env, p, &split(&made.at_any_instance(env)));
                    match nothing(&r.part) {
                        true => none(),
                        false => Routed {
                            part: whole.clone(),
                            rest: Type::Any,
                            binds: named(all, &whole, r.binds),
                        },
                    }
                }
                None => none(),
            },
            // what the arms before left of an abstract type's payload,
            // or all of it
            (Pat::Abs(all, id, p), _)
                if let Some((whole, payload)) =
                    payload_left(&t).or_else(|| match &t {
                        Type::Abstract { id: have, params } => {
                            Some((t.clone(), rep(env, have, params)?))
                        }
                        _ => None,
                    })
                    && matches!(&whole, Type::Abstract { id: have, .. } if have == id) =>
            {
                let r = self.route(env, p, &payload);
                match nothing(&r.part) {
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
                }
            }
            (Pat::Or(ps), _) => {
                let (mut reach, mut parts, mut binds) = (t.clone(), vec![], vec![]);
                for p in ps {
                    let r = self.route(env, p, &reach);
                    parts.push(r.part);
                    binds.extend(r.binds);
                    reach = r.rest
                }
                Routed { part: union_of(parts), rest: reach, binds }
            }
            // the arrays of one length the arms before left: a pattern
            // of that length, or a shorter one with a run, takes them as
            // the tuple of their elements
            (Pat::Elems { all, list, elems: ps, open: run }, _)
                if let Some((array, n, tuples)) = elems_left(&t) =>
            {
                let kind = matches!(&array, Type::List(_)) == *list;
                let fits = match run {
                    None => ps.len() == n,
                    Some(_) => ps.len() <= n,
                };
                if !kind || !fits {
                    return none();
                }
                let mut ps = ps.clone();
                ps.resize(n, Pat::Any(None));
                let r = self.route(env, &Pat::Tuple(None, ps), &tuples);
                if nothing(&r.part) {
                    return none();
                }
                let mut binds = r.binds;
                if let Some(Some(v)) = run {
                    binds.push((v.clone(), array.clone()))
                }
                Routed {
                    binds: named(all, &array, binds),
                    rest: elems(&array, n, r.rest),
                    part: array,
                }
            }
            (Pat::Elems { all, list, elems, open: run }, _)
                if matches!(plain(t.clone()), Type::Array(_) | Type::List(_)) =>
            {
                // a pattern takes the arrays of its length, or of its
                // length and longer where it leaves a run open
                let (taken, from, array) =
                    lengths(&t).unwrap_or((0, usize::MAX, t.clone()));
                let e = match &array {
                    Type::Array(e) if !*list => e.clone(),
                    Type::List(e) if *list => e.clone(),
                    _ => return none(),
                };
                let n = elems.len();
                let gone = n >= from || (run.is_none() && n < 64 && taken >> n & 1 == 1);
                let rs: Vec<Routed> =
                    elems.iter().map(|p| self.route(env, p, &e)).collect();
                if gone || rs.iter().any(|r| nothing(&r.part)) {
                    return none();
                }
                let whole = rs.iter().all(|r| nothing(&r.rest));
                let mut binds: Vec<(TVar, Type)> =
                    rs.into_iter().flat_map(|r| r.binds).collect();
                if let Some(Some(v)) = run {
                    binds.push((v.clone(), array.clone()))
                }
                // an array of nothing is the empty array alone
                let empty = nothing(&plain(Type::clone(&e)));
                let rest = match (whole, run) {
                    _ if empty => Type::Bottom,
                    // the arrays of this length it does not take are
                    // kept as the tuples of their elements, for the arms
                    // after to take
                    (false, None) if n < 64 => {
                        let each =
                            Type::Tuple(Arc::from_iter((0..n).map(|_| (*e).clone())));
                        let tuple = Pat::Tuple(None, elems.clone());
                        let rest = self.route(env, &tuple, &each).rest;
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
                Routed { binds: named(all, &array, binds), part: array, rest }
            }
            (Pat::Elems { list, .. }, Type::Any) => {
                let e = Arc::new(Type::Any);
                let r = self.route(
                    env,
                    pat,
                    &if *list { Type::List(e) } else { Type::Array(e) },
                );
                Routed { rest: Type::Any, ..r }
            }
            (_, _) if lengths(&t).is_some() && !matches!(pat, Pat::Or(_)) => {
                self.route(env, pat, &plain(t.clone()))
            }
            (Pat::Tuple(all, ps), Type::Tuple(xs)) if ps.len() == xs.len() => {
                product(all, &ps.iter().collect::<Vec<_>>(), xs, &|ts| {
                    Type::Tuple(Arc::from(ts))
                })
            }
            (Pat::Tuple(all, ps), Type::Any) => {
                let r =
                    product(all, &ps.iter().collect::<Vec<_>>(), &any(ps.len()), &|ts| {
                        Type::Tuple(Arc::from(ts))
                    });
                Routed { rest: Type::Any, ..r }
            }
            (Pat::Variant(all, name, ps), Type::Variant(have, xs, at))
                if name == have && ps.len() == xs.len() =>
            {
                product(all, &ps.iter().collect::<Vec<_>>(), xs, &|ts| {
                    Type::Variant(name.clone(), Arc::from(ts), *at)
                })
            }
            (Pat::Variant(all, name, ps), Type::Any) => {
                let r =
                    product(all, &ps.iter().collect::<Vec<_>>(), &any(ps.len()), &|ts| {
                        tag(name, ts)
                    });
                Routed { rest: Type::Any, ..r }
            }
            (Pat::Struct(all, fs, exhaustive), Type::Struct(xs))
                if fs.iter().all(|(n, _)| xs.iter().any(|(m, ..)| m == n))
                    && (!exhaustive || fs.len() == xs.len()) =>
            {
                let ignore = Pat::Any(None);
                let ps: Vec<&Pat> = xs
                    .iter()
                    .map(|(n, ..)| {
                        fs.iter().find(|(m, _)| m == n).map(|(_, p)| p).unwrap_or(&ignore)
                    })
                    .collect();
                let ts: Vec<Type> = xs.iter().map(|(_, t, _)| t.clone()).collect();
                product(all, &ps, &ts, &|ts| {
                    let fields = xs.iter().zip(ts);
                    Type::Struct(Arc::from_iter(
                        fields.map(|(x, t)| (x.0.clone(), t, x.2)),
                    ))
                })
            }
            // a pattern naming every field takes the structs of those
            // fields, whatever their types
            (Pat::Struct(all, fs, true), Type::Any) => {
                let ps: Vec<&Pat> = fs.iter().map(|(_, p)| p).collect();
                let r = product(all, &ps, &any(fs.len()), &|ts| {
                    Type::Struct(Arc::from_iter(
                        fs.iter()
                            .zip(ts)
                            .map(|((n, _), t)| (n.clone(), t, WrittenAt::default())),
                    ))
                });
                Routed { rest: Type::Any, ..r }
            }
            _ => none(),
        }
    }

    /// A pattern that leaves fields out reads the fields it names by one
    /// struct's layout: the struct members of what reaches the `i`th arm
    /// of select `id`, its `part`, all have the same fields.
    fn one_layout(&self, id: usize, i: usize, part: &Type) -> Result<()> {
        let part = unsplit(part);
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

    // CR claude for claude: [bug/medium] In a function that declares a type variable, a
    // test of a Map does not admit a Map member whose value is that variable: `{ let h
    // = |c: [Map<string, 'a>, Array<'a>]| -> i64 select c { Array<_> as a =>
    // array::len(a), Map<string, _> as m => map::len(m) }; h([1]) }` is refused,
    // "missing match cases: nothing matches Map<string, 'a>", and so it is with the
    // test written `Map<_, _>` and with the key `Any`. The same select over [List<'a>,
    // Array<'a>] with `List<_> as l` checks, and over a Map of a written element type
    // (`[Map<Any, string>, Array<string>, List<string>]`) it checks and runs. The
    // check itself says to write `_` for a declared variable in a test, so nothing the
    // author can write covers the member. Found 11-30 while trying a union of the three
    // core collections as a parameter type; which of this function and `admitted`
    // drops the Map was not looked for. (select-map-tvar-01)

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
        for m in members.iter().filter(|m| !nothing(m) && empty(m)) {
            let template = self.selects[id].template.clone();
            let Some(most) = most.get_or_insert_with(|| admitted(&template.arms)) else {
                return Ok(());
            };
            let most = most.clone();
            if !self.probe(env, m, &most) {
                bail!("missing match cases: nothing matches {m} ({})", template.at)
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

        fn check_top(env: &Env, t: &Type, seen: &mut AHashSet<Type>) -> Result<bool> {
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
                        if !seen.insert(t.clone()) {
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
            seen: &mut AHashSet<(Type, Type)>,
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
                        if !seen.insert((ty.clone(), t.clone())) {
                            return Ok(false);
                        }
                        match t.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                            Some(body) => check_test(env, &ty, &body, seen),
                            None => Ok(false),
                        }
                    }
                    (Type::Ref(_), _) => {
                        if !seen.insert((ty.clone(), t.clone())) {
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
            seen: &mut AHashSet<Type>,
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
                        let mut test_seen: LPooled<AHashSet<(Type, Type)>> =
                            LPooled::take();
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
                        if !seen.insert(t.clone()) {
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
                    (Pat::Elems { elems, .. }, Type::Array(e) | Type::List(e)) => {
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

        let mut seen: LPooled<AHashSet<Type>> = LPooled::take();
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
            return Ok(());
        }
        if self.select_chain_waits(env, id, &whole)? {
            let made = self.site();
            self.chains.push((Chained::Read(Use::Select(id), t.clone()), made));
            return Ok(());
        }
        self.select_shape(env, id, &whole)?;
        let mut reach = self.expand(env, &split(&whole));
        if nothing(&reach) {
            return Ok(());
        }
        let reached = unsplit(&reach);
        let (mut binds, mut hits) = (vec![], vec![]);
        for (i, arm) in self.selects[id].template.clone().arms.iter().enumerate() {
            *arm_at = Some(i);
            // a run-time test can't tell apart two types with one run-time
            // form: every reference has one
            if let Some(test) = arm.pat.written_test() {
                let reached = unsplit(&reach);
                if test.ref_over_any(env, &reached) {
                    bail!(
                        "this pattern can't tell what the reference in {test} refers to \
                         where the scrutinee may hold Any: every reference has one \
                         runtime form ({})",
                        self.selects[id].template.at
                    )
                }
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
                    let widest = t.cow_children(&mut |_| Some(Type::Any));
                    widest.is_none_or(|w| t.contains(env, &w).unwrap_or(false))
                };
                for m in members.iter() {
                    if !test.contains(env, m).unwrap_or(false)
                        && let Some(c) = test.rep_collision_open(env, m)
                        && let Indiscernible::Pair(a, b) = &c
                        && let Some(told) = match (unknown(a), unknown(b)) {
                            (false, true) => Some(a),
                            (true, false) => Some(b),
                            _ => None,
                        }
                        && !holds_its_form(told)
                    {
                        let untold = c.untold("this pattern");
                        bail!("{untold} ({})", self.selects[id].template.at)
                    }
                }
            }
            let r = self.route(env, &arm.pat, &reach);
            if let Pat::Struct(_, _, false) = &arm.pat {
                self.one_layout(id, i, &r.part)?
            }
            if !nothing(&r.part) {
                hits.push(i);
                binds.extend(r.binds.into_iter().map(|(v, t)| (v, t, i)))
            }
            if !arm.guarded {
                reach = r.rest
            }
        }
        *arm_at = None;
        // CR claude for claude: [bug/low] A residue that holds an open cell is refused
        // here before the cell is fixed, so a select is judged differently with a part
        // bound first: `select (1, never()) { (1, b) => 1 }` checks (a type no value
        // has is routed down no arm) and `let p = never(); select (1, p) { (1, b) =>
        // 1 }` is refused "missing match cases: nothing matches (i64, '_N)". The arm
        // only names the part `p` is, so `looked` does not wait for it, and `p` is
        // fixed at bottom at the input's end. Either wait on the open cells of a
        // residue no arm took and report it once they are fixed (`select_waiting`
        // fixes only the cells arms look into, so the select must keep the residue's
        // own), or route a part nothing reaches by its shape in both forms. Found
        // while triaging soak nov26b, not by it. probe: `graphix --check` on the two
        // programs. (select-residue-open-part-01)
        if !nothing(&reach) {
            bail!(
                "missing match cases: nothing matches {} ({})",
                unsplit(&reach),
                self.selects[id].template.at
            )
        }
        self.selects[id].routed = true;
        self.selects[id].seen.push(reached.clone());
        hits.into_iter().for_each(|i| self.selects[id].hit[i] = true);
        // a name takes every part routed to it, as one type; a refusal of it
        // is the first arm's that binds it
        let mut names: Vec<(TVar, Vec<Type>, usize)> = vec![];
        for (v, t, i) in binds {
            match names.iter_mut().find(|(n, ..)| n.same_cell(&v)) {
                Some((_, ts, _)) => ts.push(t),
                None => names.push((v, vec![t], i)),
            }
        }
        // a written test takes every value of its runtime form, a member it
        // does not hold included, which its bind then cannot hold
        let template = self.selects[id].template.clone();
        let by_form = |i: usize| {
            let test = template.arms[i].pat.written_test()?;
            let members = match &reached {
                Type::Set(ms) => &ms[..],
                t => std::slice::from_ref(t),
            };
            let taken = members.iter().find_map(|m| match test.contains(env, m) {
                Ok(false) => test.rep_collision(env, m),
                _ => None,
            })?;
            Some(anyhow!("{} ({})", taken.untold("this pattern"), template.at))
        };
        for (v, ts, i) in names {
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
        let mut kept: Vec<Type> = vec![];
        for m in ms.iter() {
            let held =
                |s: &mut Self, m: &Type, by: &Type| alike(m, by) && s.attempt(env, m, by);
            if kept.iter().any(|k| held(self, m, k)) {
                continue;
            }
            kept.retain(|k| !held(self, k, m));
            kept.push(m.clone())
        }
        union_of(kept)
    }

    /// The undecided cells of `t` the arms of the select `id` look into.
    pub(super) fn looked(&self, env: &Env, id: usize, t: &Type) -> SmallVec<[TVar; 4]> {
        let mut out = SmallVec::new();
        self.selects[id]
            .template
            .arms
            .iter()
            .for_each(|a| looked(env, &a.pat, t, &mut out));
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
                        self.select_route(env, id, &t)?;
                        progress = true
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
        for s in self.selects.iter().filter(|s| !judged(s)) {
            let arms = &s.template.arms;
            for (j, later) in arms.iter().enumerate() {
                if arms[..j].iter().any(|a| !a.guarded && a.pat.covers(&later.pat)) {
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
                let mut reach = self.expand(env, &split(&t));
                if nothing(&reach) {
                    continue;
                }
                met = true;
                stands.push(t);
                for (i, arm) in arms.iter().enumerate() {
                    let r = self.route(env, &arm.pat, &reach);
                    // a pattern that looks into a part nothing decided may
                    // take what an instance makes of it
                    let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
                    if !judged(s) {
                        looked(env, &arm.pat, &unsplit(&reach), &mut open)
                    }
                    hit[i] |= !nothing(&r.part) || !open.is_empty();
                    if !arm.guarded {
                        reach = r.rest
                    }
                }
            }
            if !met {
                continue;
            }
            // a test an earlier arm's test holds whole passes no value
            // that arm left
            for i in 0..arms.len() {
                let Some(t) = arms[i].pat.written_test() else { continue };
                let held = |a: &Arm| {
                    let u = a.pat.whole_test();
                    !a.guarded && u.is_some_and(|u| u.contains(env, t).unwrap_or(false))
                };
                if arms[..i].iter().any(held) {
                    hit[i] = false
                }
            }
            if let Some(i) = hit.iter().position(|h| !h) {
                let seen = match s.seen.is_empty() {
                    true => &stands,
                    false => &s.seen,
                };
                let seen: Vec<String> = seen.iter().map(|t| t.to_string()).collect();
                let (at, seen) = (&s.template.at, seen.join(" | "));
                let arm = named(s, i);
                // an arm above whose test is not this one's but takes its
                // values, the two of one runtime form; an arm with no test
                // is left none of a member such a test took
                let above = |t: &Type| {
                    arms[..i].iter().filter(|a| !a.guarded).find_map(|a| {
                        let u = a.pat.written_test()?;
                        match u.contains(env, t) {
                            Ok(false) => u.rep_collision(env, t),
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

    /// Have the select `id` know its scrutinee `t`.
    pub(super) fn select_scrutinee(&mut self, id: usize, t: Type) {
        self.selects[id].scrutinees.push(t)
    }

    /// Have the select `id` wait on `t`.
    pub(super) fn select_wait(&mut self, id: usize, t: Type) {
        self.selects[id].waiting.push(t)
    }
}
