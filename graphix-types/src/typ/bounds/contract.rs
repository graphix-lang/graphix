//! The scheme of a closing definition holds a cell for each step a value
//! takes through its body, and a use of the scheme copies each: a chain of
//! helpers would double at each link. [`Solving::contract`] makes cells that
//! hold the same values at every instance one.

use super::{
    Cells, Known, Left, Made, ScopeMark, Solving, TypeSeen, Use, cells_in, cells_of,
    copied, debug, feeders,
    fix::tarjan_scc,
    generalize::{negative_cells, negative_cells_seen},
    is_predicate, known, list_steps, map_cells, reads_type,
    select::Template,
    shallow, strict_hash_with, use_outs, uses,
    uses::same_use,
};
use crate::{
    env::Env,
    expr::ModPath,
    stack::ensure_sufficient,
    typ::{
        AbstractId, NodeKey, PinnedKeySet, PinnedNodeSet, RigidRef, TVar, Type,
        setops::strictly_identical, tvar::CellFact,
    },
};
use ahash::{AHashMap, AHashSet, AHasher};
use arcstr::ArcStr;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{
    hash::{Hash, Hasher},
    ops::ControlFlow,
};
use triomphe::Arc;

/// Cells by their places in [`Flows::own`].
type Ends = SmallVec<[usize; 4]>;

/// The cells a closing definition made its scheme's, and what flows into
/// what among them.
struct Flows {
    own: LPooled<Vec<TVar>>,
    /// Stands for each cell of a type compared by its shape.
    any: TVar,
    at: LPooled<AHashMap<usize, usize>>,
    into: LPooled<Vec<Ends>>,
    out_of: LPooled<Vec<Ends>>,
    /// A value reaches the cell by a way that is no edge and no read here.
    fed: LPooled<Vec<bool>>,
    reads: LPooled<Vec<Read>>,
    /// The reads that give the cell values, each with the cell's place
    /// among what the read gives.
    given: LPooled<Vec<SmallVec<[(usize, usize); 1]>>>,
}

/// What a [`Read`] does, no matter to which cells.
#[derive(PartialEq)]
enum Reading {
    /// The select's patterns, with no types and no cells.
    Select(Template<()>),
    Field(ArcStr),
    Index(usize, ModPath),
    Element,
    Call(SmallVec<[Option<ArcStr>; 4]>),
    With(SmallVec<[ArcStr; 4]>),
    /// The parts of a type the cell is below.
    Parts,
}

/// Something the scheme's cells keep that takes a value apart: what it takes
/// decides what it gives.
struct Read {
    /// The select it is.
    of: Option<Arc<Template>>,
    does: Reading,
    /// The types it is written with, or is given.
    with: SmallVec<[Type; 2]>,
    gives: SmallVec<[TVar; 2]>,
    /// The cells it takes values from, with the type that waits on it where
    /// it is a check left ([`Left::Waiting`]).
    takes: SmallVec<[(usize, Option<Type>); 1]>,
}

/// The first of the cells found to hold what each does: itself, if none is.
struct One(LPooled<Vec<usize>>);

impl One {
    fn new(cells: usize) -> Self {
        One((0..cells).collect())
    }

    fn of(&self, mut i: usize) -> usize {
        while self.0[i] != i {
            i = self.0[i];
        }
        i
    }

    fn all(&self, cells: impl IntoIterator<Item = usize>) -> Ends {
        let mut all: Ends = cells.into_iter().map(|i| self.of(i)).collect();
        all.sort_unstable();
        all.dedup();
        all
    }
}

/// Reads by what they take and a hash of what they do with it, each once.
#[derive(Default)]
struct KeptReads {
    by: LPooled<AHashMap<(Ends, u64), SmallVec<[usize; 1]>>>,
    hashes: Hashes,
}

impl KeptReads {
    /// The first of `flows.reads` that gives what the `i`th does.
    fn first(&mut self, flows: &Flows, i: usize, one: &One) -> usize {
        let r = &flows.reads[i];
        let canon_with: SmallVec<[Type; 2]> =
            r.with.iter().map(|t| flows.canon(t, one)).collect();
        let key =
            (one.all(r.takes.iter().map(|t| t.0)), self.hashes.read_with(r, &canon_with));
        let kept = self.by.entry(key).or_default();
        list_steps(kept.len());
        let first = kept
            .iter()
            .copied()
            .find(|&j| r.alike(&flows.reads[j], &canon_with, flows, one));
        first.unwrap_or_else(|| {
            kept.push(i);
            i
        })
    }
}

/// Hashes that two things which are one share, while nothing is bound.
#[derive(Default)]
struct Hashes(LPooled<AHashMap<NodeKey, (u64, Type)>>);

impl Hashes {
    fn typ(&mut self, t: &Type) -> Option<u64> {
        strict_hash_with(t, &mut self.0, &mut SmallVec::new())
    }

    fn of<'a>(&mut self, what: impl Hash, ts: impl IntoIterator<Item = &'a Type>) -> u64 {
        let mut h = AHasher::default();
        what.hash(&mut h);
        ts.into_iter().for_each(|t| self.typ(t).hash(&mut h));
        h.finish()
    }

    fn read_with(&mut self, r: &Read, with: &[Type]) -> u64 {
        let named = match &r.does {
            Reading::Select(of) => Some(of.parts().1),
            Reading::Field(name) => Some(name),
            _ => None,
        };
        self.of((std::mem::discriminant(&r.does), named), with)
    }

    /// As [`same_use`] compares them.
    fn used(&mut self, (u, met, _): &(Use, bool, Option<Made>)) -> u64 {
        let what = (std::mem::discriminant(u), *met);
        match u {
            Use::Select(id) | Use::Routed(id, _) => self.of((what, *id), []),
            Use::Write { value: t }
            | Use::Element { out: t }
            | Use::Field { out: t, .. }
            | Use::Index { out: t, .. }
            | Use::Call { out: t, .. }
            | Use::With { out: t, .. }
            | Use::Method { out: t, .. } => self.of(what, [t]),
        }
    }

    /// As [`Left::same`] compares them.
    fn left(&mut self, l: &Left) -> u64 {
        let t = match l {
            Left::Single(v) => return self.of(v.cell_addr(), []),
            Left::Held(p) => &p.0,
            Left::Compared(p) => &p.0,
            Left::Asked(a) => &a.0,
            Left::Waiting(_, w) => w,
        };
        self.of(std::mem::discriminant(l), [t])
    }
}

/// Things each kept once, looked for by hash where there are many.
struct Once<T> {
    kept: SmallVec<[T; 1]>,
    by: LPooled<AHashMap<u64, SmallVec<[usize; 1]>>>,
}

impl<T> Once<T> {
    const FEW: usize = 8;

    fn new() -> Self {
        Once { kept: SmallVec::new(), by: LPooled::take() }
    }

    fn keep(&mut self, t: T, mut hash: impl FnMut(&T) -> u64, same: fn(&T, &T) -> bool) {
        let n = self.kept.len();
        if n < Self::FEW {
            if !self.kept.iter().any(|k| same(k, &t)) {
                self.kept.push(t)
            }
            return;
        }
        if self.by.is_empty() {
            for (i, k) in self.kept.iter().enumerate() {
                self.by.entry(hash(k)).or_default().push(i)
            }
        }
        let with = self.by.entry(hash(&t)).or_default();
        if !with.iter().any(|&i| same(&self.kept[i], &t)) {
            with.push(n);
            self.kept.push(t)
        }
    }
}

impl Read {
    fn select(of: &Arc<Template>) -> Self {
        let mut parts = (SmallVec::new(), SmallVec::new());
        let shape = of.map_vars(
            &mut parts,
            &mut |(with, _), t| {
                with.push(t.clone());
                Type::Bottom
            },
            &mut |(_, gives), v| gives.push(v.clone()),
        );
        let (with, gives) = parts;
        let does = Reading::Select(shape);
        let takes = SmallVec::new();
        Read { of: Some(of.clone()), does, with, gives, takes }
    }

    /// The read `u` makes of the values of the cell `from`, where it gives
    /// them to cells alone.
    fn used(u: &Use, from: usize) -> Option<Self> {
        let (does, with, gives): (_, SmallVec<_>, SmallVec<[&Type; 2]>) = match u {
            Use::Field { field, out, write: false } => {
                (Reading::Field(field.clone()), smallvec![], smallvec![out])
            }
            Use::Index { i, out, write: false, from } => {
                (Reading::Index(*i, from.clone()), smallvec![], smallvec![out])
            }
            Use::Element { out } => (Reading::Element, smallvec![], smallvec![out]),
            Use::Call { args, out, throws } => {
                let labels = args.iter().map(|(l, _)| l.clone()).collect();
                let with = args.iter().map(|(_, t)| t.clone()).collect();
                (Reading::Call(labels), with, smallvec![out, throws])
            }
            Use::With { fields, out } => {
                let names = fields.iter().map(|(n, _)| n.clone()).collect();
                let with = fields.iter().map(|(_, t)| t.clone()).collect();
                (Reading::With(names), with, smallvec![out])
            }
            Use::Field { .. }
            | Use::Index { .. }
            | Use::Write { .. }
            | Use::Method { .. }
            | Use::Select(_)
            | Use::Routed(..) => return None,
        };
        let cell = |t: &Type| bare(&shallow(t)).cloned();
        let gives = gives.into_iter().map(cell).collect::<Option<_>>()?;
        let takes = smallvec![(from, None)];
        Some(Read { of: None, does, with, gives, takes })
    }

    /// The read that being below `t` makes of the values of the cell `from`,
    /// where no cell of `t` both takes and gives and no union in `t` has
    /// ambiguous open-cell routing. `any` stands for the cells given to.
    fn below(env: &Env, t: &Type, from: usize, any: &TVar) -> Option<Self> {
        if has_ambiguous_union_cell(env, t) {
            return None;
        }
        let (mut takes, mut gives) = (SmallVec::new(), SmallVec::new());
        negative_cells(t, true, &mut takes);
        negative_cells(t, false, &mut gives);
        if takes.iter().any(|v| gives.iter().any(|u| u.same_cell(v))) {
            return None;
        }
        let mut given = SmallVec::new();
        let shape = map_cells(t, &mut |v| {
            (!takes.iter().any(|u| u.same_cell(v))).then(|| {
                given.push(v.clone());
                Type::TVar(any.clone())
            })
        });
        let (does, with) = (Reading::Parts, smallvec![shape]);
        let takes = smallvec![(from, None)];
        Some(Read { of: None, does, with, gives: given, takes })
    }

    /// Whether the two give the same: they do the same with the same types,
    /// and all that either takes the other does, where `one` says which cells
    /// hold the same values.
    fn alike(&self, other: &Self, self_with: &[Type], flows: &Flows, one: &One) -> bool {
        let id = strictly_identical;
        let takes_all = |a: &Self, b: &Self| {
            b.takes.iter().all(|(f, w)| {
                a.takes.iter().any(|(g, x)| {
                    one.of(*f) == one.of(*g)
                        && match (w, x) {
                            (Some(w), Some(x)) => {
                                id(&flows.canon(w, one), &flows.canon(x, one))
                            }
                            (w, x) => w.is_none() && x.is_none(),
                        }
                })
            })
        };
        takes_all(self, other)
            && takes_all(other, self)
            && self.does == other.does
            && self_with.len() == other.with.len()
            && self_with
                .iter()
                .zip(other.with.iter())
                .all(|(a, b)| id(a, &flows.canon(b, one)))
    }
}

// XCR claude for claude: [bug/critical] The check runs out of memory on ordinary
// recursive types. `type Node<'a> = {next: [null, Node<'a>], v: 'a}; let push = |l, v|
// -> Node<'a> {next: l, v: v}` takes 8 GB in 3 s, with or without a call; the fix round
// of 12-28 (ee2c0d2c3) checks it in 0.2 s. So does a widget tree typed by its message
// with an optional child, two records that hold each other, and a record with a field
// that is a function returning it. It came with (rev1228g-04)'s fix. `go` flattens a
// union with its own `flat_refs`, made new for each union, so an alias found inside a
// union never reaches `seen_refs`: the body holds the same union, and round it goes.
// `seen` cannot stop it, as each expansion makes a new node. Tried: note in `seen_refs`
// each alias the flattening opens, and do not walk again into a member that came out of
// one already noted. All 152 programs of a sweep (8 recursive types by 19 uses) then
// finish. Found by a 150 s fuzz run; no test has such a type under a return annotation.
// Pin both under a memory limit. probe:
// design/review-2026-12-26/repro/rev1231-02-check-eats-memory-nullable-recursive-record.gx,
// rev1231-02-check-eats-memory-message-tree.gx (rev1231-02)
// 2026-12-29 gemini: Tracked opened union-flattening Type::Ref aliases in seen_refs inside
// has_ambiguous_union_cell (contract.rs) and skipped recursing into members expanded from
// an already-seen alias while still checking open_members_overlap. Pinned by
// lang::types::rev1231_02_nullable_recursive_records_and_trees_check_in_bounds.
/// Whether `t` contains a union whose open-cell routing is ambiguous: two or
/// more open flattened union members can hold one value (overlapping heads or
/// a bare variable that may hold the other member), or a parameterized trait /
/// unresolvable alias appears under a union. Disjoint-head unions such as
/// `[`Text(string), `Button(string, 'm), `Row(Array<W<'m>>)]` or
/// `Result<'a, 'b>` route deterministically.
fn has_ambiguous_union_cell(env: &Env, t: &Type) -> bool {
    #[derive(PartialEq, Eq, Hash)]
    enum OpenHead {
        Array,
        List,
        Map,
        Error,
        Fn,
        ByRef,
        Tuple(usize),
        Variant(ArcStr, usize),
        Struct(SmallVec<[ArcStr; 4]>),
        Abstract(AbstractId),
    }

    fn open_members_overlap(env: &Env, open: &[Type]) -> bool {
        if open.len() <= 1 {
            return false;
        }
        let mut heads: LPooled<AHashSet<OpenHead>> = LPooled::take();
        let mut any_wild = false;
        let mut no_error_wild = 0usize;
        let mut has_non_error = false;
        for m in open {
            match m {
                Type::Array(_) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Array) {
                        return true;
                    }
                }
                Type::List(_) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::List) {
                        return true;
                    }
                }
                Type::Map(_) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Map) {
                        return true;
                    }
                }
                Type::Error(_) => {
                    if !heads.insert(OpenHead::Error) {
                        return true;
                    }
                }
                Type::Fn(_) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Fn) {
                        return true;
                    }
                }
                Type::ByRef(..) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::ByRef) {
                        return true;
                    }
                }
                Type::Tuple(ts) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Tuple(ts.len())) {
                        return true;
                    }
                }
                Type::Variant(tag, ts, _) => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Variant(tag.clone(), ts.len())) {
                        return true;
                    }
                }
                Type::Struct(fs) => {
                    has_non_error = true;
                    let names: SmallVec<[ArcStr; 4]> =
                        fs.iter().map(|(n, ..)| n.clone()).collect();
                    if !heads.insert(OpenHead::Struct(names)) {
                        return true;
                    }
                }
                Type::Abstract { id, .. } => {
                    has_non_error = true;
                    if !heads.insert(OpenHead::Abstract(*id)) {
                        return true;
                    }
                }
                Type::TVar(v) if !v.may_hold_error(env).unwrap_or(true) => {
                    no_error_wild += 1;
                }
                Type::Rigid(r) if !r.may_hold_error(env).unwrap_or(true) => {
                    no_error_wild += 1;
                }
                Type::Scheme(sr) if !sr.may_hold_error(env).unwrap_or(true) => {
                    no_error_wild += 1;
                }
                _ => {
                    any_wild = true;
                }
            }
        }
        any_wild || no_error_wild > 1 || (no_error_wild == 1 && has_non_error)
    }

    fn go(
        env: &Env,
        t: &Type,
        seen: &mut PinnedNodeSet,
        seen_refs: &mut TypeSeen,
    ) -> bool {
        if t.is_tvar_free() {
            return false;
        }
        ensure_sufficient(|| {
            let s = shallow(t);
            if !seen.visit_part(&s) {
                return false;
            }
            match &s {
                Type::Set(ms) => {
                    let mut flat: SmallVec<[(Type, bool); 4]> = SmallVec::new();
                    let mut stack: SmallVec<[(Type, bool); 4]> =
                        ms.iter().rev().map(|m| (m.clone(), false)).collect();
                    let mut flat_refs = TypeSeen::new();
                    while let Some((cur, from_seen)) = stack.pop() {
                        let cur = shallow(&cur);
                        match &cur {
                            Type::Set(inner) => {
                                stack.extend(
                                    inner.iter().rev().map(|m| (m.clone(), from_seen)),
                                );
                            }
                            Type::Settled(st) => stack.push((st.typ.clone(), from_seen)),
                            Type::Ref(r) => {
                                if cur.is_trait_ref(env) {
                                    if !r.params.is_empty() {
                                        return true;
                                    }
                                    flat.push((cur, from_seen));
                                } else if flat_refs.insert(cur.clone()) {
                                    let child_seen =
                                        from_seen || !seen_refs.insert(cur.clone());
                                    match cur.lookup_ref_probe(env) {
                                        Some((_, body)) => stack.push((body, child_seen)),
                                        None if !r.params.is_empty() => return true,
                                        None => flat.push((cur, child_seen)),
                                    }
                                }
                            }
                            Type::App(c, x) => match Type::app_filled(c, x) {
                                Some(filled) => stack.push((filled, from_seen)),
                                None => flat.push((cur, from_seen)),
                            },
                            _ => flat.push((cur, from_seen)),
                        }
                    }
                    let open: SmallVec<[(Type, bool); 4]> =
                        flat.into_iter().filter(|(m, _)| !m.is_tvar_free()).collect();
                    let open_types: SmallVec<[Type; 4]> =
                        open.iter().map(|(m, _)| m.clone()).collect();
                    if open_members_overlap(env, &open_types) {
                        return true;
                    }
                    open.iter()
                        .filter(|(_, from_seen)| !*from_seen)
                        .any(|(m, _)| go(env, m, seen, seen_refs))
                }
                Type::Ref(r) => {
                    if s.is_trait_ref(env) {
                        return !r.params.is_empty();
                    }
                    if !seen_refs.insert(s.clone()) {
                        return false;
                    }
                    match s.lookup_ref_probe(env) {
                        Some((_, body)) => go(env, &body, seen, seen_refs),
                        None => !r.params.is_empty(),
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, seen, seen_refs),
                    None => go(env, c, seen, seen_refs) || go(env, x, seen, seen_refs),
                },
                other => other
                    .try_for_each_child(&mut |c| {
                        if go(env, c, seen, seen_refs) {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    })
                    .is_break(),
            }
        })
    }
    go(env, t, &mut PinnedNodeSet::new(), &mut TypeSeen::new())
}

fn has_type_declared(env: &Env, v: &TVar) -> bool {
    v.cell_declared()
        .iter()
        .any(|d| !is_predicate(env, d) && !matches!(d, Type::Any) && bare(d).is_none())
}

/// Whether nothing is asked of what the cell holds.
fn unasked(v: &TVar) -> bool {
    v.cell_above().is_empty() && known(v, |k| k.uses.is_empty() && k.left.is_empty())
}

/// The cells the type of a definition is printed with.
struct Names {
    /// Those it names.
    outer: Cells,
    /// Those and the ones the lower bounds of any of these name.
    all: Cells,
}

impl Names {
    fn new(t: &Type) -> Self {
        let (mut outer, mut all) = (Cells::new(), Cells::new());
        outer.extend(cells_in(t));
        all.extend(cells_in(t));
        let mut next = 0;
        while let Some(v) = all.met.get(next).cloned() {
            next += 1;
            for l in v.cell_lower().iter().filter(|l| bare(l).is_none()) {
                all.extend(cells_in(l))
            }
        }
        Names { outer, all }
    }
}

/// The undecided cell `t` is.
fn bare(t: &Type) -> Option<&TVar> {
    match t {
        Type::TVar(v) if !v.is_bound() => Some(v),
        _ => None,
    }
}

impl Flows {
    fn new(own: &[TVar], newly: &AHashSet<usize>) -> Self {
        let mut f = Flows {
            own: LPooled::take(),
            any: TVar::default(),
            at: LPooled::take(),
            into: LPooled::take(),
            out_of: LPooled::take(),
            fed: LPooled::take(),
            reads: LPooled::take(),
            given: LPooled::take(),
        };
        for v in own {
            let addr = v.cell_addr();
            if newly.contains(&addr)
                && v.is_owned()
                && !v.is_bound()
                && !f.at.contains_key(&addr)
            {
                f.at.insert(addr, f.own.len());
                f.own.push(v.clone())
            }
        }
        f
    }

    fn of(&self, v: &TVar) -> Option<usize> {
        self.at.get(&v.cell_addr()).copied().filter(|_| !v.is_bound())
    }

    /// Find the flows between the cells as they stand, in the definition of
    /// type `t`.
    fn find(&mut self, env: &Env, t: &Type) {
        let n = self.own.len();
        list_steps(n);
        for edges in [&mut self.into, &mut self.out_of] {
            edges.clear();
            edges.resize_with(n, SmallVec::new)
        }
        self.fed.clear();
        self.fed.resize(n, false);
        let mut taken = SmallVec::new();
        let mut seen = PinnedKeySet::new();
        // a value given to a cell a type holds as a parameter reaches it
        let mut takes = |t: &Type| negative_cells_seen(t, true, &mut taken, &mut seen);
        let mut given = SmallVec::new();
        takes(t);
        let mut reads: LPooled<Vec<Read>> = LPooled::take();
        let mut select_at: LPooled<AHashMap<usize, usize>> = LPooled::take();
        let mut routes = |reads: &mut Vec<Read>, of: &Arc<Template>, from, waits| {
            let at = *select_at.entry(Arc::as_ptr(of) as usize).or_insert_with(|| {
                reads.push(Read::select(of));
                reads.len() - 1
            });
            reads[at].takes.push((from, waits))
        };
        let mut edges: LPooled<Vec<(usize, usize)>> = LPooled::take();
        for (i, v) in self.own.iter().enumerate().filter(|(_, v)| !v.is_bound()) {
            for l in v.cell_lower() {
                match bare(&l) {
                    None => takes(&l),
                    Some(u) => match self.of(u) {
                        Some(u) => edges.push((u, i)),
                        None => self.fed[i] = true,
                    },
                }
            }
            for u in feeders(v).iter().filter(|u| !u.is_bound()) {
                match self.of(u) {
                    Some(u) => edges.push((u, i)),
                    None => self.fed[i] = true,
                }
            }
            let from_outside = |u: &TVar| !u.is_bound() && self.of(u).is_none();
            if known(v, |k| k.from.iter().any(from_outside)) {
                self.fed[i] = true
            }
            for u in v.cell_upper() {
                if let Some(u) = bare(&u).and_then(|u| self.of(u)) {
                    edges.push((i, u))
                } else if let Some(r) = Read::below(env, &u, i, &self.any) {
                    reads.push(r)
                } else {
                    cells_of(&u, true, &mut given)
                }
            }
            // read apart: these types hold cells, `v` among them
            let (uses, left) = known(v, |k| (k.uses.clone(), k.left.clone()));
            for (u, met, _) in uses.iter() {
                match (u, Read::used(u, i).filter(|_| !met)) {
                    (Use::Routed(_, of), _) => routes(&mut reads, of, i, None),
                    (_, Some(r)) => {
                        r.with.iter().for_each(&mut takes);
                        reads.push(r)
                    }
                    (u, None) => given.extend(use_outs(u)),
                }
            }
            for l in left.iter() {
                match l {
                    Left::Waiting(of, w) => {
                        takes(w);
                        routes(&mut reads, of, i, Some(w.clone()))
                    }
                    Left::Held(p) => {
                        cells_of(&p.0, true, &mut given);
                        cells_of(&p.1, true, &mut given)
                    }
                    Left::Single(_) | Left::Compared(_) | Left::Asked(_) => (),
                }
            }
        }
        for v in taken.iter().chain(given.iter()) {
            if let Some(i) = self.of(v) {
                self.fed[i] = true
            }
        }
        for (a, b) in edges.drain(..).filter(|(a, b)| a != b) {
            self.out_of[a].push(b);
            self.into[b].push(a)
        }
        for edges in self.out_of.iter_mut().chain(self.into.iter_mut()) {
            edges.sort_unstable();
            edges.dedup()
        }
        self.reads = reads;
        self.given.clear();
        self.given.resize_with(n, SmallVec::new);
        for (i, r) in self.reads.iter().enumerate() {
            for (at, v) in r.gives.iter().enumerate() {
                if let Some(v) = self.end(v) {
                    self.given[v].push((i, at))
                }
            }
        }
    }

    /// The cell `v` is, or is bound to.
    fn end(&self, v: &TVar) -> Option<usize> {
        match &shallow(&Type::TVar(v.clone())) {
            Type::TVar(v) => self.of(v),
            _ => None,
        }
    }

    /// `t` with each own cell replaced by its representative in `one`.
    fn canon(&self, t: &Type, one: &One) -> Type {
        if let Some(u) = bare(t) {
            if let Some(idx) = self.of(u) {
                let rep = one.of(idx);
                if rep != idx {
                    return Type::TVar(self.own[rep].clone());
                }
            }
            return t.clone();
        }
        if t.is_tvar_free() {
            return t.clone();
        }
        map_cells(t, &mut |u| {
            let idx = self.of(u)?;
            let rep = one.of(idx);
            (rep != idx).then(|| Type::TVar(self.own[rep].clone()))
        })
    }

    /// Forget each read that is another and gives to the cells it does.
    fn drop_doubled_reads(&self) {
        let (none, mut kept) = (One::new(self.own.len()), KeptReads::default());
        let mut doubled: LPooled<Vec<usize>> = LPooled::take();
        let mut selects: LPooled<AHashSet<usize>> = LPooled::take();
        for (i, r) in self.reads.iter().enumerate() {
            let same = &self.reads[kept.first(self, i, &none)];
            let mut gives = r.gives.iter().zip(same.gives.iter());
            if !std::ptr::eq(r, same)
                && gives.all(|(a, b)| self.end(a).is_some_and(|a| Some(a) == self.end(b)))
            {
                doubled.extend(r.takes.iter().map(|t| t.0));
                selects.extend(r.of.as_ref().map(|of| Arc::as_ptr(of) as usize))
            }
        }
        doubled.sort_unstable();
        doubled.dedup();
        let stays = |of: &Arc<Template>| !selects.contains(&(Arc::as_ptr(of) as usize));
        for &i in doubled.iter() {
            self.own[i].write_cell(|c| {
                if let Some(k) = c.solving.as_mut() {
                    k.uses.retain(|u| !matches!(&u.0, Use::Routed(_, of) if !stays(of)));
                    k.left.retain(|l| !matches!(l, Left::Waiting(of, _) if !stays(of)))
                }
            });
            self.take(i, &[], &AHashMap::new())
        }
    }
}

// CR claude for claude: [test-gap/low] Some conditions of the contraction have no
// test. Each was undone alone, and graphix-types' unit tests and all of
// graphix-tests' fixtures (jit and jit_par) passed: in Pins::has as stand_ins asks
// it (two pinned cells of one cycle), and in Solving::pins reads_type, demanded or
// made, and the cells that are no variable of the scheme; in Read::alike the
// comparison of the types that wait; in Flows::find a read already met, the outs of
// a use that is no read, Left::Held, the parameters of a call's arguments, and a
// feeder or a flow from outside. Undoing one makes more cells one, so each is there
// for soundness, and some are said twice (a met read pins its cells too). For each,
// find the program that needs it and pin it, or show that another one covers it and
// delete it. (fix27-a-04)
/// The cells the rest of the check still names, which no other may stand
/// for.
#[derive(Default)]
struct Pins(LPooled<AHashSet<usize>>);

impl Pins {
    fn cell(&mut self, v: &TVar) {
        self.0.insert(v.cell_addr());
    }

    fn typ(&mut self, t: &Type) {
        cells_in(t).iter().for_each(|v| self.cell(v))
    }

    fn used(&mut self, u: &Use) {
        u.each(&mut |t| self.typ(t));
        if let Use::Routed(_, of) = u {
            of.for_each_type_and_var(self, &mut |p, t| p.typ(t), &mut |p, v| p.cell(v))
        }
    }

    fn left(&mut self, l: &Left) {
        let mut cells = SmallVec::new();
        l.cells(&mut cells);
        cells.iter().for_each(|v| self.cell(v));
        if let Left::Asked(a) = l {
            a.1.iter().for_each(|p| self.typ(p))
        }
    }

    fn has(&self, v: &TVar) -> bool {
        self.0.contains(&v.cell_addr())
    }
}

impl Solving {
    /// The selects of the closing definition that wait on its scheme's
    /// cells alone: each instance has its own, routed by what the cells
    /// keep of it, and nothing reads this one again.
    fn retired_selects(
        &self,
        ids: &[usize],
        newly: &AHashSet<usize>,
    ) -> LPooled<AHashSet<usize>> {
        let all =
            |vs: SmallVec<[TVar; 4]>| vs.iter().all(|v| newly.contains(&v.cell_addr()));
        ids.iter()
            .copied()
            .filter(|&id| {
                self.selects[id].instance
                    && all(self.select_ins(id))
                    && all(self.select_cells(id))
            })
            .collect()
    }

    /// The cells of `flows` and of the checks still to run that must stay.
    fn pins(
        &self,
        flows: &Flows,
        t: &Type,
        selects: &[usize],
        retired: &AHashSet<usize>,
        depth: u32,
        mark: ScopeMark,
    ) -> Pins {
        let mut pins = Pins::default();
        fn since<T>(all: &[T], from: usize) -> std::slice::Iter<'_, T> {
            all[from.min(all.len())..].iter()
        }
        since(&self.judged, mark.judged).for_each(|v| pins.cell(v));
        since(&self.singles, mark.singles).for_each(|v| pins.cell(v));
        for c in since(&self.compared, mark.compared)
            .chain(since(&self.compared_kinds, mark.compared_kinds))
        {
            pins.typ(&c.a);
            pins.typ(&c.b)
        }
        since(&self.asked, mark.asked).for_each(|a| pins.typ(&a.0));
        for (a, b, _) in since(&self.held, mark.held).filter(|(_, _, scheme)| !scheme) {
            pins.typ(a);
            pins.typ(b)
        }
        for (op, out, raised, _, _) in since(&self.strips, mark.strips) {
            [op, out].into_iter().chain(raised).for_each(|t| pins.typ(t))
        }
        for &id in selects.iter().filter(|id| !retired.contains(id)) {
            self.selects[id].waiting.iter().for_each(|w| pins.typ(w));
            self.select_ins(id).iter().for_each(|v| pins.cell(v));
            self.select_cells(id).iter().for_each(|v| pins.cell(v))
        }
        for (a, b) in self.after.iter().chain(self.cycles.iter()) {
            pins.cell(a);
            pins.cell(b)
        }
        for ((of, _, _), (twin, _, kept)) in self.twins.iter() {
            pins.0.insert(*of);
            pins.cell(twin);
            pins.cell(kept)
        }
        if let Some(closing) = &self.closing {
            pins.0.extend(closing.iter().copied())
        }
        if let Type::Fn(ft) = t
            && !ft.explicit_throws
            && let Some(v) = bare(&ft.throws)
            && v.name.starts_with('_')
        {
            pins.cell(v)
        }
        let movable = |u: &Use, met: bool| match u {
            Use::Routed(id, _) => retired.contains(id),
            Use::Select(_) | Use::Method { .. } => false,
            Use::Field { .. }
            | Use::Index { .. }
            | Use::Element { .. }
            | Use::With { .. }
            | Use::Call { .. }
            | Use::Write { .. } => !met,
        };
        for v in flows.own.iter() {
            let sinks = known(v, |k| k.sinks.clone());
            sinks.iter().for_each(|s| pins.cell(s));
            if (!v.name.starts_with('_') && !copied(v))
                || reads_type(v)
                || !sinks.is_empty()
                || v.peek(|c| c.facts.bits() & !(CellFact::Closed as u8) != 0)
                || known(v, |k| k.demanded || k.made)
            {
                pins.cell(v)
            }
            v.cell_declared().iter().for_each(|d| pins.typ(d));
            for (u, _, _) in uses(v).iter().filter(|(u, met, _)| !movable(u, *met)) {
                pins.cell(v);
                pins.used(u)
            }
            for l in known(v, |k| k.left.clone()).iter() {
                match l {
                    Left::Held(_) => {
                        pins.cell(v);
                        pins.left(l)
                    }
                    Left::Single(u) => pins.cell(u),
                    Left::Asked(a) => a.1.iter().for_each(|p| pins.typ(p)),
                    Left::Compared(_) | Left::Waiting(..) => (),
                }
            }
        }
        // a cell of the definition that is no variable of its scheme and
        // asks something of the ones it names
        for v in since(&self.cells, mark.cells) {
            let asks = || {
                v.level().depth() <= depth
                    || !v.cell_above().is_empty()
                    || known(v, |k| {
                        !k.uses.is_empty()
                            || !k.left.is_empty()
                            || !k.sinks.is_empty()
                            || k.demanded
                    })
            };
            if v.is_bound() || flows.of(v).is_some() || !asks() {
                continue;
            }
            v.cell_lower().iter().chain(v.cell_above().iter()).for_each(|t| pins.typ(t));
            uses(v).iter().for_each(|(u, _, _)| pins.used(u));
            known(v, |k| k.left.clone()).iter().for_each(|l| pins.left(l));
            feeders(v).iter().for_each(|f| pins.cell(f))
        }
        pins
    }

    /// Make cells that hold the same values at every instance of the scheme
    /// of the closing definition of type `t` one: `newly` are the cells of
    /// `own` it quantified.
    pub(super) fn contract(
        &self,
        env: &Env,
        t: &Type,
        own: &[TVar],
        newly: &AHashSet<usize>,
        depth: u32,
        mark: ScopeMark,
    ) {
        if self.attempts > 0 || newly.is_empty() {
            return;
        }
        let mut flows = Flows::new(own, newly);
        if flows.own.is_empty() {
            return;
        }
        let selects = self.selects_since(mark);
        let retired = self.retired_selects(&selects, newly);
        let pins = self.pins(&flows, t, &selects, &retired, depth, mark);
        loop {
            super::solver_step(flows.own.len());
            flows.find(env, t);
            let names = Names::new(t);
            let mut one = flows.stand_ins(env, &flows.cycles(), &names.outer, &pins);
            if one.is_empty() {
                let relays = flows.relays(&pins);
                let mut same = flows.chains(env, &relays, &names);
                same.append(&mut flows.twins(&relays));
                one = flows.stand_ins(env, &same, &names.outer, &pins)
            }
            if one.is_empty() {
                break;
            }
            debug(|| format!("contract {} scheme cells", one.len()));
            flows.merge(&one)
        }
        flows.drop_doubled_reads();
        for &id in selects.iter().filter(|&&id| !self.selects[id].instance) {
            for s in self.selects[id].scrutinees.iter() {
                for v in cells_in(s) {
                    if flows.of(&v).is_some() {
                        flows.ask_what_is_asked_above(env, &v)
                    }
                }
            }
        }
    }
}

impl Flows {
    /// Cells each of which flows into the others hold the same values.
    fn cycles(&self) -> LPooled<Vec<(usize, usize)>> {
        let n = self.own.len();
        let (_, members, ranges) = tarjan_scc(n, |v, e| self.out_of[v].get(e).copied());
        let pairs = |&(start, end): &(usize, usize)| {
            members[start..end].windows(2).map(|w| (w[0], w[1]))
        };
        ranges.iter().flat_map(pairs).collect()
    }

    /// The cells that hold, in every instance, what the graph shows of them:
    /// what flows into them, what a read gives them, and their lower bounds.
    fn relays(&self, pins: &Pins) -> LPooled<Vec<usize>> {
        let relays = |i: usize, v: &TVar| !v.is_bound() && !self.fed[i] && !pins.has(v);
        let own = self.own.iter().enumerate();
        own.filter(|(i, v)| relays(*i, v)).map(|(i, _)| i).collect()
    }

    /// The lower bounds of the cell `i` that are no cell.
    fn holds(&self, i: usize) -> SmallVec<[Type; 1]> {
        let mut lower = self.own[i].cell_lower();
        lower.retain(|l| bare(l).is_none());
        lower
    }

    /// A relay that holds only what the one cell flowing into it does holds the
    /// same values. A type prints a value it takes and one it gives as two, so
    /// a cell it names (but for one only its parts do) stays apart.
    fn chains(
        &self,
        env: &Env,
        relays: &[usize],
        names: &Names,
    ) -> LPooled<Vec<(usize, usize)>> {
        let from = |&i: &usize| {
            let &[from] = self.into[i].as_slice() else { return None };
            let (v, u) = (&self.own[i], &self.own[from]);
            if reads_type(u) && has_type_declared(env, v) {
                return None;
            }
            let takes = self.fed[from] || !self.into[from].is_empty();
            let part = names.outer.has(u) && !names.outer.has(v);
            if names.all.has(v) && takes && !part {
                return None;
            }
            let has = self.holds(from);
            let passed_on = |l: &Type| has.iter().any(|h| strictly_identical(h, l));
            let chain = self.given[i].is_empty() && self.holds(i).iter().all(passed_on);
            chain.then_some((from, i))
        };
        relays.iter().filter_map(from).collect()
    }

    /// Order `relays` so every relay's upstream dependencies (`into`, `given`
    /// reads' inputs/`with`, and cells in `holds`) come before it, collapsing
    /// doubled chains in a single pass.
    fn topo_relays(&self, relays: &[usize]) -> LPooled<Vec<usize>> {
        let n = self.own.len();
        let mut is_relay: LPooled<Vec<bool>> = LPooled::take();
        is_relay.resize(n, false);
        for &i in relays {
            is_relay[i] = true;
        }
        let mut visited: LPooled<Vec<bool>> = LPooled::take();
        visited.resize(n, false);
        let mut order: LPooled<Vec<usize>> = LPooled::take();
        order.reserve(relays.len());
        let mut stack: LPooled<Vec<(usize, bool)>> = LPooled::take();
        let mut tmp_cells: SmallVec<[TVar; 4]> = SmallVec::new();
        for &start in relays {
            if visited[start] {
                continue;
            }
            stack.push((start, false));
            while let Some((u, done)) = stack.pop() {
                if done {
                    order.push(u);
                    continue;
                }
                if visited[u] {
                    continue;
                }
                visited[u] = true;
                stack.push((u, true));
                let push_dep = |d: usize, stack: &mut Vec<(usize, bool)>| {
                    if is_relay[d] && !visited[d] {
                        stack.push((d, false));
                    }
                };
                for &d in &self.into[u] {
                    push_dep(d, &mut stack);
                }
                let mut push_ty = |t: &Type, stack: &mut Vec<(usize, bool)>| {
                    if let Some(c) = bare(t) {
                        if let Some(d) = self.of(c) {
                            push_dep(d, stack);
                        }
                    } else if !t.is_tvar_free() {
                        tmp_cells.clear();
                        cells_of(t, true, &mut tmp_cells);
                        for c in tmp_cells.drain(..) {
                            if let Some(d) = self.of(&c) {
                                push_dep(d, stack);
                            }
                        }
                    }
                };
                for &(r_idx, _) in &self.given[u] {
                    let r = &self.reads[r_idx];
                    for (from, w) in &r.takes {
                        push_dep(*from, &mut stack);
                        if let Some(w) = w {
                            push_ty(w, &mut stack);
                        }
                    }
                    for w in &r.with {
                        push_ty(w, &mut stack);
                    }
                }
                for l in self.holds(u) {
                    push_ty(&l, &mut stack);
                }
            }
        }
        order
    }

    /// Relays that the same cells flow into, the same reads give to and that
    /// have the same lower bounds hold the same values.
    fn twins(&self, relays: &[usize]) -> LPooled<Vec<(usize, usize)>> {
        let ordered = self.topo_relays(relays);
        let mut met: LPooled<AHashMap<_, usize>> = LPooled::take();
        let mut twins: LPooled<Vec<(usize, usize)>> = LPooled::take();
        let (mut one, mut kept) = (One::new(self.own.len()), KeptReads::default());
        for &i in ordered.iter() {
            // CR claude for claude: [perf/low] A select over two calls of the helper
            // below still doubles a layer over a leaf with an arm `[] => []`. The
            // element of `[]` is a cell nothing gives to, each call has one, and the
            // selects above wait on `Array<it>`. Two such cells are not made one here,
            // since something is asked of them; what is asked is the same select, but
            // for the cell itself, so the cells are one only if the selects are and the
            // selects only if the cells are. Finding both at once takes a refinement
            // that starts from all such cells as one and splits them. `|x| x.a` and
            // `|x| x[0]$` in place of the leaf are flat. probe:
            // design/review-2026-12-26/repro/fix27-a-05-select-ladder-over-empty-array.gx
            // (fix27-a-05)
            let lower: SmallVec<[Type; 1]> =
                self.holds(i).into_iter().map(|l| self.canon(&l, &one)).collect();
            // looked for anew each time: a read may give to a cell met before
            // the cells it takes from are found to be one
            let mut first = |&(r, at): &_| (kept.first(self, r, &one), at);
            let mut given: SmallVec<[(usize, usize); 1]> =
                self.given[i].iter().map(&mut first).collect();
            given.sort_unstable();
            given.dedup();
            // what is asked of a cell that holds nothing decides its type
            if self.into[i].is_empty()
                && lower.is_empty()
                && given.is_empty()
                && !unasked(&self.own[i])
            {
                continue;
            }
            let hash = |l| kept.hashes.typ(l);
            let Some(mut hashes) =
                lower.iter().map(hash).collect::<Option<SmallVec<[u64; 2]>>>()
            else {
                continue;
            };
            hashes.sort_unstable();
            let into = one.all(self.into[i].iter().copied());
            let twin = *met.entry((into, given, hashes)).or_insert(i);
            if twin != i {
                let has: SmallVec<[Type; 1]> =
                    self.holds(twin).into_iter().map(|h| self.canon(&h, &one)).collect();
                let in_has = |l: &Type| has.iter().any(|h| strictly_identical(h, l));
                let in_lower = |h: &Type| lower.iter().any(|l| strictly_identical(l, h));
                if lower.iter().all(in_has) && has.iter().all(in_lower) {
                    one.0[i] = twin;
                    twins.push((twin, i))
                }
            }
        }
        twins
    }

    /// Each cell that may go, with the one that stands for it, of those the
    /// pairs `same` say hold the same values. A cell the rest of the check names
    /// stays, as does a written name with none to stand for it.
    fn stand_ins(
        &self,
        env: &Env,
        same: &[(usize, usize)],
        names: &Cells,
        pins: &Pins,
    ) -> LPooled<AHashMap<usize, usize>> {
        let mut one: LPooled<AHashMap<usize, usize>> = LPooled::take();
        if same.is_empty() {
            return one;
        }
        let mut up: LPooled<Vec<usize>> = (0..self.own.len()).collect();
        fn top(up: &mut [usize], mut i: usize) -> usize {
            while up[i] != i {
                up[i] = up[up[i]];
                i = up[i]
            }
            i
        }
        // what a name tells of the cell is kept
        let rank = |i: usize| {
            let v = &self.own[i];
            (!pins.has(v), !names.has(v), v.name.starts_with('_'), i)
        };
        for &(a, b) in same {
            let (a, b) = (top(&mut up, a), top(&mut up, b));
            match rank(a) < rank(b) {
                true => up[b] = a,
                false => up[a] = b,
            }
        }
        for &(a, b) in same {
            for i in [a, b] {
                let rep = top(&mut up, i);
                let (v, to) = (&self.own[i], &self.own[rep]);
                let stays = i == rep
                    || pins.has(v)
                    || (!v.name.starts_with('_') && to.name.starts_with('_'))
                    || (reads_type(to) && has_type_declared(env, v));
                if !stays {
                    one.insert(i, rep);
                }
            }
        }
        one
    }

    /// Bind each cell of `one` to the cell it maps to, which takes what it
    /// held and all asked of it.
    fn merge(&self, one: &AHashMap<usize, usize>) {
        let gone = |v: &TVar| self.of(v).is_some_and(|i| one.contains_key(&i));
        let names = |t: &Type| bare(t).is_some_and(gone);
        let mut parts: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> = LPooled::take();
        for i in 0..self.own.len() {
            if let Some(&rep) = one.get(&i) {
                parts.entry(rep).or_default().push(i)
            }
        }
        for (i, v) in self.own.iter().enumerate() {
            if v.is_bound() || one.contains_key(&i) {
                continue;
            }
            let parts = parts.remove(&i).unwrap_or_default();
            if !parts.is_empty()
                || v.cell_lower().iter().any(names)
                || v.cell_upper().iter().any(names)
                || feeders(v).iter().any(gone)
                || known(v, |k| k.from.clone()).iter().any(gone)
            {
                self.take(i, &parts, one)
            }
        }
        for (&i, &rep) in one.iter() {
            self.own[i].write_cell(|c| {
                c.lower.clear();
                c.above.set([], []);
                if let Some(k) = c.solving.as_mut() {
                    k.feeders.clear();
                    k.set_from([]);
                    k.uses.clear();
                    k.left.clear()
                }
                c.set_binding(Some(Type::TVar(self.own[rep].clone())))
            })
        }
    }

    /// Give the cell `i` what the cells `parts` hold and all asked of them,
    /// each thing once, naming the cells of `one` by those they map to.
    fn take(&self, i: usize, parts: &[usize], one: &AHashMap<usize, usize>) {
        let v = &self.own[i];
        let to = |u: &TVar| {
            let rep = self.of(u).map(|i| &self.own[one.get(&i).copied().unwrap_or(i)]);
            Some(rep.unwrap_or(u).clone()).filter(|u| !u.same_cell(v))
        };
        let named = |t: Type| match bare(&t) {
            Some(u) => to(u).map(Type::TVar),
            None => Some(t),
        };
        let (mut lower, mut declared, mut upper) =
            (TypeSeen::new(), TypeSeen::new(), TypeSeen::new());
        let (mut fed, mut from) = (Cells::new(), Cells::new());
        let (mut uses, mut left) = (Once::new(), Once::new());
        let mut hashes = Hashes::default();
        for v in std::iter::once(v).chain(parts.iter().map(|&i| &self.own[i])) {
            lower.extend(v.cell_lower().into_iter().filter_map(named));
            declared.extend(v.cell_declared().into_iter().filter_map(named));
            let k = known(v, Known::clone);
            fed.extend(k.feeders.iter().filter_map(to));
            from.extend(k.from.iter().filter_map(to));
            for u in k.uses {
                uses.keep(
                    u,
                    |u| hashes.used(u),
                    |u, w| u.1 == w.1 && same_use(&u.0, &w.0),
                )
            }
            for l in k.left {
                left.keep(l, |l| hashes.left(l), Left::same)
            }
        }
        // the bounds of a part stand where it did, so what a refusal names
        // first stays first
        let mut rest: LPooled<AHashSet<usize>> = parts.iter().copied().collect();
        let mut work: LPooled<Vec<Type>> = LPooled::take();
        rest.insert(i);
        for &i in std::iter::once(&i).chain(parts) {
            if rest.remove(&i) {
                work.extend(self.own[i].cell_upper().into_iter().rev())
            }
            while let Some(t) = work.pop() {
                match bare(&t).and_then(|u| self.of(u)).filter(|u| rest.remove(u)) {
                    Some(u) => work.extend(self.own[u].cell_upper().into_iter().rev()),
                    None => upper.extend(named(t)),
                }
            }
        }
        v.write_cell(|c| {
            c.lower = lower.as_slice().iter().cloned().collect();
            c.above.set(
                declared.as_slice().iter().cloned(),
                upper.as_slice().iter().cloned(),
            );
            let k = c.solving.get_or_insert_default();
            k.feeders = fed.iter().cloned().collect();
            k.set_from(from.iter().cloned());
            k.uses = uses.kept;
            k.left = left.kept.into_iter().collect()
        })
    }

    /// The types asked of the cells the scrutinee `s` flows into are asked
    /// of `s`: its select's arms are judged by them ([`Solving::dead_arms`]).
    fn ask_what_is_asked_above(&self, env: &Env, s: &TVar) {
        if !s.name.starts_with('_') || reads_type(s) {
            return;
        }
        let asks = |t: &Type| {
            t.is_tvar_free()
                && !matches!(t, Type::Bound(_) | Type::Any)
                && !t.is_trait_ref(env)
        };
        let (mut declared, mut upper) = (TypeSeen::new(), TypeSeen::new());
        declared.extend(s.cell_declared());
        upper.extend(s.cell_upper());
        let had = (declared.as_slice().len(), upper.as_slice().len());
        let mut cells = Cells::new();
        cells.insert(s);
        let mut rigids: SmallVec<[RigidRef; 4]> = SmallVec::new();
        let (mut next, mut next_rigid) = (0, 0);
        loop {
            let (declares, uppers) = if let Some(v) = cells.met.get(next).cloned() {
                next += 1;
                if let Some(i) = self.of(&v) {
                    cells.extend(self.out_of[i].iter().map(|&o| self.own[o].clone()))
                }
                (v.cell_declared(), v.cell_upper())
            } else if let Some(r) = rigids.get(next_rigid).cloned() {
                next_rigid += 1;
                (r.bounds().iter().cloned().collect(), SmallVec::new())
            } else {
                break;
            };
            for t in declares.iter().chain(uppers.iter()) {
                match &shallow(t) {
                    Type::TVar(v) if !v.is_bound() => cells.extend([v.clone()]),
                    Type::Rigid(r)
                        if !rigids.iter().any(|x| x.slot_addr() == r.slot_addr()) =>
                    {
                        rigids.push(r.clone())
                    }
                    _ => (),
                }
            }
            declared.extend(declares.into_iter().filter(asks));
            upper.extend(uppers.into_iter().filter(asks))
        }
        if had != (declared.as_slice().len(), upper.as_slice().len()) {
            let u = upper.as_slice();
            let keep_d = |t: &&Type| !u.iter().any(|u| strictly_identical(u, t));
            s.write_cell(|c| {
                c.above.set(
                    declared.as_slice().iter().filter(keep_d).cloned(),
                    u.iter().cloned(),
                )
            })
        }
    }
}
