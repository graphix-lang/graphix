//! The scheme of a closing definition holds a cell for each step a value
//! takes through its body, and a use of the scheme copies each: a chain of
//! helpers would double at each link. [`Solving::contract`] makes cells that
//! hold the same values at every instance one.

use super::{
    Cells, Known, Left, ScopeMark, Solving, TypeSeen, Use, cells_in, cells_of, copied,
    debug, feeders,
    fix::tarjan_scc,
    generalize::{negative_cells, negative_cells_seen},
    known, map_cells, reads_type,
    select::Template,
    shallow, strict_hash_with, use_outs, uses,
    uses::same_use,
};
use crate::{
    env::Env,
    expr::ModPath,
    typ::{
        NodeKey, PinnedKeySet, RigidRef, TVar, Type, setops::strictly_identical,
        tvar::CellFact,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use triomphe::Arc;

// XCR claude for claude: [structure/medium] This one function is 3,541 lines, up
// from 1,475 on 02006be5a and 372 on b30e3195f, in nine passes that share about
// twenty tables and rebuild the graph between them. It is an optimization: with it
// off, the repros of (rev1228-20) are right. Two of its passes each cause that bug
// alone, and finding which took a switch in every pass, since none can be run or
// tested by itself. Give the graph a type of its own, with the merge of two cells
// written once and the condition for it (what a select, a use or a waiting check
// still reads) checked there; make each pass a method on it; and give each pass a
// test that fails without it, or delete it. (rev1228-35)
// 2026-12-28 claude: (rev1228-20) is fixed (7749d2599): pass 5 makes two selects
// one only where all that either takes is the same (take_same). take_same knows a
// select by its Arc, as implicit_inflow does, and pass 4 gives each cell its own
// copy of a template it rewrites. A restructure must keep the two counting alike,
// or know a select by the cells it binds (Template::same_select).
// 2026-12-28 claude: contract_passthrough (3,541 lines) is gone;
// bounds/contract.rs (900) has the graph as a type, Flows, and Solving::contract
// over it. Three methods say which cells hold the same in every instance: cycles,
// chains and twins. stand_ins alone decides which of them may go (Pins holds what
// the rest of the check still names), merge and take make them one, Read::alike
// says when two reads are one and drop_doubled_reads forgets the second,
// ask_what_is_asked_above gives a select's scrutinee what is asked above it. With
// each switched off in turn a test fails:
// lang::helper_layers::helper_schemes_do_not_grow_with_depth and
// helper_schemes_grow_by_what_each_layer_asks (cycles, chains, twins,
// drop_doubled_reads, each kind of read),
// value_put_with_others_keeps_its_type (a chain that a read gives to),
// updates_with_two_values_stay_two and
// select_undecided::calls_that_take_one_value_and_another (Read::alike),
// quantified::a_decided_cell_merged_with_a_callee_prints_named_throughout
// (stand_ins), interfaces::val_over_a_call_result_names_a_lambda (chains),
// typ::bounds::test::contract_keeps_covariant_upper_cells.. (fed) and
// dead_arm_over_untyped_param_refused_with_declared_helper
// (ask_what_is_asked_above). Pass 1b, which bound a cell squeezed between f64 and
// f64, is deleted. No verdict changed in the census; one kind of dead arm is newly
// refused, noted on (rev1228-40).
// 2026-12-28 claude: First review (soundness): it holds. About 2,500 random
// programs (~/ptmp/fix27/scratch/a/rv35/gen35.py: helpers called twice with the
// same, renamed and exchanged arguments, updates, functions passed and returned,
// references, selects) against quick, 02006be5a, b30e3195f and this code with
// contraction off, run in both engines: no wrong value, no wrong type accepted,
// and no call refused that contraction off accepts. The one kind of new refusal,
// 12 definitions of the 2,500, is an arm dead by what is asked of the value
// through a call: the direct form was already refused by every build, and no call
// tried takes such an arm. Each condition was undone alone (rv35/mutants.py) and
// run on the unit tests of graphix-types and seven groups of lang tests
// (helper_layers, select_undecided, quantified, interfaces, inference,
// cr_bounds_fix, generic).
// lang::helper_layers::reads_through_two_references_stay_two is new: nothing there
// failed when Read::below let a cell be both taken and given, or when the values a
// &mut gives were not counted as fed. These still fail none of those tests, nor
// any of 160 to 250 random programs each: Read::alike's comparison of the types
// that wait, a read already met, the outs of the other uses, Left::Held, the
// parameters of a call's arguments, the three signs of a flow from outside, and
// three of the Pins (reads_type, demanded or made, the cells that are no
// variable). Undoing one makes more cells one, so each is there for soundness; no
// witness was found.

/// The cells a closing definition made its scheme's, and what flows into
/// what among them.
struct Flows {
    own: LPooled<Vec<TVar>>,
    /// Stands for each cell of a type compared by its shape.
    any: TVar,
    at: LPooled<AHashMap<usize, usize>>,
    into: LPooled<Vec<SmallVec<[usize; 4]>>>,
    out_of: LPooled<Vec<SmallVec<[usize; 4]>>>,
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

/// Something the scheme's cells keep that takes a value apart: what it gives
/// is decided by what it takes.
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
    /// The first read that is this one in every instance.
    same: usize,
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
        Read { of: Some(of.clone()), does, with, gives, takes, same: 0 }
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
        Some(Read { of: None, does, with, gives, takes, same: 0 })
    }

    /// The read that being below `t` makes of the values of the cell `from`,
    /// where no cell of `t` both takes and gives. `any` stands for the cells
    /// given to.
    fn below(t: &Type, from: usize, any: &TVar) -> Option<Self> {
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
        Some(Read { of: None, does, with, gives: given, takes, same: 0 })
    }

    /// Whether the two give the same: they do the same with the same types,
    /// and all that either takes the other does.
    fn alike(&self, other: &Self) -> bool {
        let id = strictly_identical;
        let took = |(f, w): &(usize, Option<Type>)| {
            other.takes.iter().any(|(g, x)| {
                f == g
                    && match (w, x) {
                        (Some(w), Some(x)) => id(w, x),
                        (w, x) => w.is_none() && x.is_none(),
                    }
            })
        };
        self.takes.len() == other.takes.len()
            && self.takes.iter().all(took)
            && self.does == other.does
            && self.with.len() == other.with.len()
            && self.with.iter().zip(other.with.iter()).all(|(a, b)| id(a, b))
    }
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
    fn find(&mut self, t: &Type) {
        let n = self.own.len();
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
                } else if let Some(r) = Read::below(&u, i, &self.any) {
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
                    Left::Waiting(of, w) => routes(&mut reads, of, i, Some(w.clone())),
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
        self.find_reads()
    }

    /// Find which reads are one, and what each gives.
    fn find_reads(&mut self) {
        self.given.clear();
        self.given.resize_with(self.own.len(), SmallVec::new);
        let mut over: LPooled<AHashMap<SmallVec<[usize; 2]>, SmallVec<[usize; 1]>>> =
            LPooled::take();
        for i in 0..self.reads.len() {
            let r = &self.reads[i];
            for (at, v) in r.gives.iter().enumerate() {
                if let Some(v) = self.end(v) {
                    self.given[v].push((i, at))
                }
            }
            let mut from: SmallVec<[usize; 2]> = r.takes.iter().map(|t| t.0).collect();
            from.sort_unstable();
            let over = over.entry(from).or_default();
            let same = over.iter().copied().find(|&j| r.alike(&self.reads[j]));
            if same.is_none() {
                over.push(i)
            }
            self.reads[i].same = same.unwrap_or(i)
        }
    }

    /// The cell `v` is, or is bound to.
    fn end(&self, v: &TVar) -> Option<usize> {
        match &shallow(&Type::TVar(v.clone())) {
            Type::TVar(v) => self.of(v),
            _ => None,
        }
    }

    /// Forget each read that is another and gives to the cells it does.
    fn drop_doubled_reads(&self) {
        let mut doubled: LPooled<Vec<usize>> = LPooled::take();
        for (_, r) in self.reads.iter().enumerate().filter(|(i, r)| r.same != *i) {
            let mut gives = r.gives.iter().zip(self.reads[r.same].gives.iter());
            if !gives.all(|(a, b)| self.end(a).is_some_and(|a| Some(a) == self.end(b))) {
                continue;
            }
            for (from, _) in r.takes.iter() {
                let Some(of) = &r.of else {
                    doubled.push(*from);
                    continue;
                };
                self.own[*from].write_cell(|c| {
                    if let Some(k) = c.solving.as_mut() {
                        let is = |u: &Arc<Template>| Arc::ptr_eq(u, of);
                        k.uses.retain(|u| !matches!(&u.0, Use::Routed(_, u) if is(u)));
                        k.left.retain(|l| !matches!(l, Left::Waiting(u, _) if is(u)))
                    }
                })
            }
        }
        doubled.sort_unstable();
        doubled.dedup();
        doubled.iter().for_each(|&i| self.take(i, &[], &AHashMap::new()))
    }
}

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
            flows.find(t);
            flows.drop_doubled_reads();
            let names = Names::new(t);
            let mut one = flows.stand_ins(&flows.cycles(), &names.outer, &pins);
            if one.is_empty() {
                let relays = flows.relays(&pins);
                let mut same = flows.chains(&relays, &names);
                same.append(&mut flows.twins(&relays));
                one = flows.stand_ins(&same, &names.outer, &pins)
            }
            if one.is_empty() {
                break;
            }
            debug(|| format!("contract {} scheme cells", one.len()));
            flows.merge(&one)
        }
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

    /// A relay that holds only what one cell flowing into it does holds the
    /// same values. A type prints a value it takes and one it gives as two,
    /// so a cell the definition's names stays apart from one that takes
    /// values, but for a cell only its parts name from one it does.
    fn chains(&self, relays: &[usize], names: &Names) -> LPooled<Vec<(usize, usize)>> {
        let from = |&i: &usize| {
            let &[from] = self.into[i].as_slice() else { return None };
            let (v, u) = (&self.own[i], &self.own[from]);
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

    /// Relays that the same cells flow into, the same reads give to and that
    /// have the same lower bounds hold the same values.
    fn twins(&self, relays: &[usize]) -> LPooled<Vec<(usize, usize)>> {
        let mut first: LPooled<AHashMap<_, usize>> = LPooled::take();
        let mut twins: LPooled<Vec<(usize, usize)>> = LPooled::take();
        let mut memo: LPooled<AHashMap<NodeKey, (u64, Type)>> = LPooled::take();
        for &i in relays {
            let lower = self.holds(i);
            let mut given: SmallVec<[(usize, usize); 1]> =
                self.given[i].iter().map(|&(r, at)| (self.reads[r].same, at)).collect();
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
            let hash = |l| strict_hash_with(l, &mut memo, &mut SmallVec::new());
            let Some(mut hashes) =
                lower.iter().map(hash).collect::<Option<SmallVec<[u64; 2]>>>()
            else {
                continue;
            };
            hashes.sort_unstable();
            let twin = *first.entry((&self.into[i], given, hashes)).or_insert(i);
            let has = self.holds(twin);
            let shared = |l: &Type| has.iter().any(|h| strictly_identical(h, l));
            if twin != i && lower.iter().all(shared) {
                twins.push((twin, i))
            }
        }
        twins
    }

    /// Of each group of cells the pairs `same` say hold the same values, the
    /// one that stands for the rest: each other that may go, with it. A cell
    /// the rest of the check names stays, and so does one written with a name
    /// where the one that stands for it has none.
    fn stand_ins(
        &self,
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
                    || (!v.name.starts_with('_') && to.name.starts_with('_'));
                if !stays {
                    one.insert(i, rep);
                }
            }
        }
        one
    }

    // CR claude for claude: [perf/medium] (rev1227-25) is fixed for the
    // shapes it names, and for others layered helpers are now far slower
    // than on 02006be5a. Each layer calling the one below twice, 12 layers
    // take 2.7 s to check for a leaf of `x.a + x.b` (0.18 s before), 2.7 s
    // for `x[0]$` (0.14), 3.4 s for `array::concat(x, y)` (0.21), 1.3 s for
    // `x(1)` (0.20) and 1.1 s for `{x with a: x.b}` (0.15), and each layer
    // more costs 4 times as much where it cost 2. The scheme still doubles
    // for these: this pairs only cells with one implicit inflow, and in
    // `x.a + x.b` one cell takes both reads; `Use::Call` and `Use::With`
    // are never deduplicated. Pass 5a then compares every pair of the uses
    // that are left. Many calls on one parameter with a field read stay
    // quadratic too, 2,000 in 0.4 s and 8,000 in 5 s. Letting two calls of
    // one scheme with the same argument cells share one instance inside a
    // closing definition, as (rev1227-25) proposed, does not depend on the
    // leaf's shape. At the least bucket the uses by key. probe:
    // design/review-2026-12-26/repro/rev1228-37-layered-helper-cost.py
    // (rev1228-37)
    // 2026-12-28 claude: The shapes named here are flat in depth since the
    // rewrite of (rev1228-35), with no sharing of instances: contraction now
    // makes one every pair of reads (field, element, call, update, select, the
    // parts of a type) that do the same to the same cells, with the cells they
    // give. In 30 leaves called twice a layer, 14 layers cost what 6 do (1.34
    // to 1.40 G instructions);
    // lang::helper_layers::helper_schemes_do_not_grow_with_depth pins 23 of
    // them, each called twice, by an alias and with its arguments exchanged.
    // Sharing the instances of one scheme over the same argument cells was
    // built and measured too, and dropped: no shape was faster with it on top,
    // 2,000 calls on one parameter cost 5.9, 6.5 and 5.9 G instructions with it
    // and 5.4, 5.4 and 6.7 without (6.4, 13.3 and 13.3 before), and it needs a
    // map of copies in the compiler and a condition of its own for soundness
    // (~/ptmp/fix27/scratch/a/sharing.patch). What is left: Flows::take still
    // compares each use of a cell with each it kept, so many calls with a field
    // read on one parameter have a quadratic part, to bucket by key; and a
    // helper that selects over two calls of the one below, over a leaf of
    // select x { [h, t..] => t, [] => [] }, still doubles a layer, as it did
    // before.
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
        let mut asked = Known::default();
        for v in std::iter::once(v).chain(parts.iter().map(|&i| &self.own[i])) {
            lower.extend(v.cell_lower().into_iter().filter_map(named));
            declared.extend(v.cell_declared());
            let k = known(v, Known::clone);
            fed.extend(k.feeders.iter().filter_map(to));
            from.extend(k.from.iter().filter_map(to));
            for u in k.uses {
                if !asked.uses.iter().any(|w| w.1 == u.1 && same_use(&w.0, &u.0)) {
                    asked.uses.push(u)
                }
            }
            for l in k.left {
                if !asked.left.iter().any(|m| m.same(&l)) {
                    asked.left.push(l)
                }
            }
        }
        // the bounds of a part stand where it did, so what a refusal names
        // first stays first
        let mut left: LPooled<AHashSet<usize>> = parts.iter().copied().collect();
        let mut work: LPooled<Vec<Type>> = LPooled::take();
        left.insert(i);
        for &i in std::iter::once(&i).chain(parts) {
            if left.remove(&i) {
                work.extend(self.own[i].cell_upper().into_iter().rev())
            }
            while let Some(t) = work.pop() {
                match bare(&t).and_then(|u| self.of(u)).filter(|u| left.remove(u)) {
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
            k.uses = asked.uses;
            k.left = asked.left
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
            let d = declared.as_slice();
            let new = |t: &&Type| !d.iter().any(|d| strictly_identical(d, t));
            s.write_cell(|c| {
                c.above
                    .set(d.iter().cloned(), upper.as_slice().iter().filter(new).cloned())
            })
        }
    }
}
