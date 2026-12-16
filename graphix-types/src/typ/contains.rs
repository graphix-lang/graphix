use crate::{
    AddrSet, GcSlice, PrintFlag, SourcePosition,
    dbgenv::{graphix_dbg_bind, graphix_dbg_cycle_bt},
    env::{Env, EphemeralKeep, ImplDef, current_abstracts},
    expr::{ModPath, Told},
    format_with_flags,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Brief, CoreTrait, Indiscernible, Open, TVar, TraitId, Type,
        TypeDefId, node_addr,
        setops::{strictly_identical, union_identical},
        tvar::{
            Cycle, Declared, Fresh, HeldQuantifiers, RigidGate, Toward, UndeclaredBound,
            cycle_toward, settled_cause_note,
        },
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// The infinite-type refusal: what a unification asked for holds
/// itself, so no finite type does.
#[derive(Debug)]
pub struct InfiniteType;

impl std::fmt::Display for InfiniteType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(
            "cannot infer a finite type here: unification requires a type that \
             contains itself (e.g. a function that returns itself); declare a \
             named recursive type and annotate the binding",
        )
    }
}

impl std::error::Error for InfiniteType {}

/// The named types a member walk expanded: each definition's parameter
/// lists, told apart by [`strictly_identical`], so two open cells are two.
type Expanded = AHashMap<super::TypeDefId, SmallVec<[GcSlice<Type>; 1]>>;

/// Whether `params` of `def` is not in `seen` yet; adds it.
fn first_expansion(
    seen: &mut Expanded,
    def: super::TypeDefId,
    params: &GcSlice<Type>,
) -> bool {
    let applied = seen.entry(def).or_default();
    let same = |ps: &GcSlice<Type>| {
        ps.len() == params.len()
            && ps.iter().zip(params.iter()).all(|(p0, p1)| strictly_identical(p0, p1))
    };
    if applied.iter().any(same) {
        return false;
    }
    applied.push(params.clone());
    true
}

/// The walk of [`Type::dispatch_members`]: a named type already
/// expanded is skipped, and a member already in `out` is not added.
fn flatten_members(
    env: &Env,
    t: &Type,
    seen: &mut Expanded,
    out: &mut SmallVec<[Type; 8]>,
) -> Result<()> {
    fn add(out: &mut SmallVec<[Type; 8]>, m: Type) {
        if !out.iter().any(|o| strictly_identical(o, &m)) {
            out.push(m)
        }
    }
    ensure_sufficient(|| match t {
        Type::TVar(tv) => match tv.binding() {
            Some(b) => flatten_members(env, &b, seen, out),
            None => Ok(add(out, t.clone())),
        },
        Type::App(c, x) => match Type::app_filled(c, x) {
            Some(filled) => flatten_members(env, &filled, seen, out),
            None => Ok(add(out, t.clone())),
        },
        Type::Set(ts) => ts.iter().try_for_each(|t| flatten_members(env, t, seen, out)),
        Type::Ref(tr) => {
            if let Some(r) = tr.resolve_in(env)
                && !first_expansion(seen, r.def_key(), &tr.params)
            {
                return Ok(());
            }
            flatten_members(env, &t.lookup_ref(env)?, seen, out)
        }
        Type::Primitive(p) => {
            Ok(p.iter().for_each(|b| add(out, Type::Primitive(b.into()))))
        }
        t => Ok(add(out, t.clone())),
    })
}

/// The most members [`unfold`] takes one composite apart into.
const UNFOLDED: usize = 64;

/// The members a tuple, variant or struct over a union at a position
/// stands for, one per type of that position: a union folds members that
/// differ at one position into one composite over the union there
/// (`` [`L(i64), `L(string)] `` is `` `L([i64, string]) ``). Empty where
/// `t` has no such position, or more than [`UNFOLDED`] members.
fn unfold(t: &Type) -> SmallVec<[Type; 8]> {
    let mut memo: LPooled<AHashMap<usize, SmallVec<[Type; 8]>>> = LPooled::take();
    unfold_in(t, &mut memo)
}

fn unfold_in(
    t: &Type,
    memo: &mut AHashMap<usize, SmallVec<[Type; 8]>>,
) -> SmallVec<[Type; 8]> {
    fn position(
        t: &Type,
        memo: &mut AHashMap<usize, SmallVec<[Type; 8]>>,
        out: &mut SmallVec<[Type; 8]>,
    ) {
        match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(cached) = memo.get(&addr) {
                    match &cached[..] {
                        [] => out.push(t.clone()),
                        ms => out.extend(ms.iter().cloned()),
                    }
                    return;
                }
                match tv.binding() {
                    Some(b) => {
                        let start = out.len();
                        position(&b, memo, out);
                        let got: SmallVec<[Type; 8]> =
                            out[start..].iter().cloned().collect();
                        memo.insert(addr, got);
                    }
                    None => out.push(t.clone()),
                }
            }
            Type::Set(ms) => ms.iter().for_each(|m| position(m, memo, out)),
            Type::Primitive(p) if p.len() > 1 => {
                out.extend(p.iter().map(|b| Type::Primitive(b.into())))
            }
            Type::Tuple(_) | Type::Variant(..) | Type::Struct(_) => {
                match &unfold_in(t, memo)[..] {
                    [] => out.push(t.clone()),
                    ms => out.extend(ms.iter().cloned()),
                }
            }
            t => out.push(t.clone()),
        }
    }
    let key = node_addr(t);
    if let Some(k) = key
        && let Some(cached) = memo.get(&k)
    {
        return cached.clone();
    }
    let parts: SmallVec<[&Type; 4]> = match t {
        Type::Tuple(ts) | Type::Variant(_, ts, _) => ts.iter().collect(),
        Type::Struct(fs) => fs.iter().map(|(_, t, _)| t).collect(),
        _ => return SmallVec::new(),
    };
    let rebuilt = |parts: &[Type]| match t {
        Type::Tuple(_) => Type::Tuple(GcSlice::from_iter(parts.iter().cloned())),
        Type::Variant(tag, _, at) => {
            Type::Variant(tag.clone(), GcSlice::from_iter(parts.iter().cloned()), *at)
        }
        Type::Struct(fs) => Type::Struct(GcSlice::from_iter(
            fs.iter()
                .zip(parts.iter())
                .map(|((n, _, at), t)| (n.clone(), t.clone(), *at)),
        )),
        t => t.clone(),
    };
    let res = ensure_sufficient(|| {
        let mut all: SmallVec<[SmallVec<[Type; 4]>; 8]> =
            SmallVec::from_iter([parts.iter().map(|p| (*p).clone()).collect()]);
        let mut apart = false;
        for (i, p) in parts.iter().enumerate() {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            position(p, memo, &mut members);
            if members.len() < 2 {
                continue;
            }
            if all.len() * members.len() > UNFOLDED {
                return SmallVec::new();
            }
            apart = true;
            all = all
                .iter()
                .flat_map(|ps| {
                    members.iter().map(move |m| {
                        let mut ps = ps.clone();
                        ps[i] = m.clone();
                        ps
                    })
                })
                .collect();
        }
        match apart {
            true => all.iter().map(|ps| rebuilt(ps)).collect(),
            false => SmallVec::new(),
        }
    });
    if let Some(k) = key {
        memo.insert(k, res.clone());
    }
    res
}

/// Is `a` an open cell that `b` reaches (`'r ⊇ fn(..) -> 'r`)?
/// A rigid cell never unifies, so it makes no cycle.
fn open_cell_reaches(a: &Type, b: &Type) -> bool {
    matches!(a, Type::TVar(tv) if !tv.is_bound() && !tv.is_rigid() && tv.would_cycle(b))
}

/// True iff every conjunct of the cell's constraints contains `t`; one
/// that holds the cell itself ([`holds_cell`]) contains whatever the cell
/// takes. A pure probe.
fn conjuncts_admit(tv: &TVar, env: &Env, t: &Type) -> Result<bool> {
    for c in tv.cell_above().iter() {
        if !holds_cell(env, c, tv.cell_addr()) && !c.decided_holds(env, t)? {
            return Ok(false);
        }
    }
    Ok(true)
}

/// Whether every conjunct of the open cell's constraints contains `t`
/// ([`conjuncts_admit`]).
pub(super) fn cell_admits(tv: &TVar, env: &Env, t: &Type) -> Result<bool> {
    conjuncts_admit(tv, env, t)
}

impl Type {
    /// Whether the declared bound `self` implies the bound `c`: it is `c`,
    /// or holds it of every type it admits (a predicate only where none of
    /// those has an unknown part), `Ordered` implies `Discernible` and
    /// `Singleton` implies `OneNumber`.
    pub fn implies(&self, env: &Env, c: &Type) -> Result<bool> {
        self.implies_inner(env, c, &mut LPooled::take())
    }

    fn implies_inner(
        &self,
        env: &Env,
        c: &Type,
        seen: &mut AHashSet<usize>,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            if strictly_identical(self, c)
                || matches!(
                    (self, c),
                    (Type::Bound(Bound::Ordered), Type::Bound(Bound::Discernible))
                        | (Type::Bound(Bound::Singleton), Type::Bound(Bound::OneNumber))
                        | (Type::Bound(Bound::Concrete), Type::Bound(Bound::Data))
                )
            {
                return Ok(true);
            }
            if let (Type::Ref(r), Type::Bound(b)) = (self, c)
                && let Some(tid) = env.trait_of_ref(r)
            {
                let implied = match b {
                    Bound::Ordered => env.trait_extends(tid, CoreTrait::Ord.id()),
                    Bound::Discernible => {
                        env.trait_extends(tid, CoreTrait::Eq.id())
                            || env.trait_extends(tid, CoreTrait::Ord.id())
                    }
                    _ => false,
                };
                if implied {
                    return Ok(true);
                }
            }
            if let Type::TVar(tv) = self {
                if !seen.insert(tv.cell_addr()) {
                    return Ok(false);
                }
                match tv.binding() {
                    Some(b) => return b.implies_inner(env, c, seen),
                    None => {
                        for own in tv.cell_above().iter() {
                            if own.implies_inner(env, c, seen)? {
                                return Ok(true);
                            }
                        }
                    }
                }
            }
            if self.is_predicate()
                || matches!(c, Type::Bound(Bound::Concrete | Bound::Function))
                || (c.is_predicate() && self.holds_unknown(env))
            {
                return Ok(false);
            }
            // the bound holds whatever types the declaring side's variables take
            let mut gates: LPooled<Vec<RigidGate>> = LPooled::take();
            hold_rigid_through_bounds(self, &mut LPooled::take(), &mut gates);
            c.decided_holds(env, self)
        })
    }
}

/// [`hold_rigid`], and every open cell the conjuncts of a held cell reach,
/// to any depth: a declaring side's variables are each its callers' to
/// pick, one named only in a bound too. `held` is the cells held so far.
pub(super) fn hold_rigid_through_bounds(
    t: &Type,
    held: &mut AddrSet,
    gates: &mut Vec<RigidGate>,
) {
    each_cell_through_bounds(t, false, held, &mut |tv| {
        gates.push(tv.open_rigid());
        true
    });
}

/// Whether `f` holds of each open cell `t` reaches, and of each one the
/// conjuncts of such a cell reach, and its lower bounds where `lower`, to
/// any depth, each once: `seen` holds the cells met. Stops at the first
/// that `f` refuses.
fn each_cell_through_bounds(
    t: &Type,
    lower: bool,
    seen: &mut AddrSet,
    f: &mut impl FnMut(&TVar) -> bool,
) -> bool {
    let mut todo: LPooled<Vec<TVar>> = LPooled::take();
    let reach = |t: &Type, todo: &mut Vec<TVar>| {
        find_open_cell(t, true, &mut |tv| {
            todo.push(tv.clone());
            false
        });
    };
    reach(t, &mut todo);
    while let Some(tv) = todo.pop() {
        if !seen.insert(tv.cell_addr()) {
            continue;
        }
        if !f(&tv) {
            return false;
        }
        let lowers = match lower {
            true => tv.cell_lower(),
            false => SmallVec::new(),
        };
        for c in tv.cell_above().iter().chain(lowers.iter()) {
            reach(c, &mut todo)
        }
    }
    true
}

/// How many positional arguments a function type takes, when it takes a
/// fixed number.
fn positional_arity(t: &Type) -> Option<usize> {
    t.with_deref(|t| match t {
        Some(Type::Fn(ft)) if ft.vargs.is_none() => {
            Some(ft.args.iter().filter(|a| a.is_positional()).count())
        }
        _ => None,
    })
}

/// `t` with its bindings and named types followed to its head; `None`
/// where a named type on the way is one `seen` holds, which takes each
/// one followed.
fn named_head(env: &Env, t: &Type, seen: &mut Expanded) -> Option<Type> {
    let mut t = t.with_deref(|d| d.cloned()).unwrap_or_else(|| t.clone());
    while let Type::Ref(tr) = &t
        && let Some((def, x)) = t.lookup_ref_probe(env)
    {
        #[cfg(test)]
        HEAD_STEPS.with(|n| n.set(n.get() + 1));
        if !first_expansion(seen, def, &tr.params) {
            return None;
        }
        t = x.with_deref(|d| d.cloned()).unwrap_or(x);
    }
    Some(t)
}

/// Whether `c` holds the open cell at `addr` as it stands, so that every
/// type the cell takes is in `c`: `c` is the cell, a union one of whose
/// members holds it, through names and bound cells, or an open cell above
/// a lower bound that holds it.
pub(super) fn holds_cell(env: &Env, c: &Type, addr: usize) -> bool {
    // a name holds no cell but its parameters'
    let may_hold = |t: &Type| match t {
        Type::TVar(_) | Type::Set(_) | Type::App(..) => true,
        Type::Ref(tr) => !tr.params.is_empty(),
        _ => false,
    };
    if !may_hold(c) {
        return false;
    }
    let mut seen: LPooled<Expanded> = LPooled::take();
    let mut cells: LPooled<AddrSet> = LPooled::take();
    let mut todo: SmallVec<[Type; 4]> = SmallVec::new();
    todo.push(c.clone());
    while let Some(t) = todo.pop() {
        match &named_head(env, &t, &mut seen) {
            Some(Type::Set(ms)) => {
                todo.extend(ms.iter().filter(|m| may_hold(m)).cloned())
            }
            Some(Type::TVar(tv)) => {
                let Some(open) = tv.open_cell() else { continue };
                if open.cell_addr() == addr {
                    return true;
                }
                if cells.insert(open.cell_addr()) {
                    todo.extend(open.cell_lower().into_iter().filter(may_hold))
                }
            }
            _ => (),
        }
    }
    false
}

/// Whether `expected` is, or returns, `` [`Keep(T), null] `` and `actual`
/// holds, or returns, a value that is neither: one kept bare.
fn kept_bare(env: &Env, expected: &Type, actual: &Type) -> bool {
    let members = |t: &Type| {
        let mut found: SmallVec<[Type; 4]> = SmallVec::new();
        let mut todo: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen: LPooled<Expanded> = LPooled::take();
        todo.extend(match named_head(env, t, &mut seen) {
            Some(Type::Fn(ref ft)) => named_head(env, &ft.rtype, &mut seen),
            head => head,
        });
        while let Some(t) = todo.pop() {
            match &t {
                Type::Set(ms) => {
                    todo.extend(ms.iter().filter_map(|m| named_head(env, m, &mut seen)))
                }
                _ => found.push(t),
            }
        }
        found
    };
    let keep = |t: &Type| matches!(t, Type::Variant(tag, ts, _) if &**tag == "Keep" && ts.len() == 1);
    let null = |t: &Type| matches!(t, Type::Primitive(p) if *p == Typ::Null);
    let expected = members(expected);
    expected.iter().any(keep)
        && expected.iter().all(|m| keep(m) || null(m))
        && members(actual).iter().any(|m| !keep(m) && !null(m))
}

/// A non-containment report that formats lazily: callers probe these
/// errors, and rendering a large type eagerly is tree-cost.
pub struct TypeMismatch {
    expected: Type,
    actual: Type,
    /// Keeps ephemeral block-scoped abstract names alive until the message formats.
    _abstracts: Option<EphemeralKeep>,
    /// A name the two sides write at one place for two definitions, and
    /// where each is written: taken while the definitions are in scope.
    apart: Option<(ModPath, SourcePosition, SourcePosition)>,
    /// [`kept_bare`], taken while the named types are in scope.
    kept_bare: bool,
    /// A cycle under a constructor refused a pair of cells on the way: no
    /// finite type holds both.
    infinite: bool,
    /// [`settled_cause_note`] of the two sides.
    settled: Option<CompactString>,
    /// [`unmet_bound_note`] of the two sides.
    unmet: Option<CompactString>,
    /// [`undeclared_bound_note`] of the two sides.
    undeclared: Option<UndeclaredBound>,
    held: HeldQuantifiers,
}

impl std::fmt::Display for TypeMismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.infinite {
            return write!(f, "{InfiniteType}");
        }
        self.held.printing(|| {
            format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
                if let Some((passed, takes)) =
                    positional_arity(&self.expected).zip(positional_arity(&self.actual))
                    && passed != takes
                {
                    let s = |n: usize| if n == 1 { "" } else { "s" };
                    write!(
                        f,
                        "a function taking {takes} argument{} where {passed} argument{} \
                         are passed: ",
                        s(takes),
                        s(passed)
                    )?;
                }
                let expected = format_compact!("{}", Brief(&self.expected));
                let actual = format_compact!("{}", Brief(&self.actual));
                write!(f, "type mismatch {expected} does not contain {actual}")?;
                if self.kept_bare {
                    write!(f, ": a [`Keep(T), null] keeps v as `Keep(v)")?;
                }
                // sides that print alike name two definitions of one name
                if expected == actual
                    && let Some((name, p0, p1)) = &self.apart
                {
                    write!(
                        f,
                        ": the two {name} are different definitions, at {p0} and {p1}"
                    )?;
                }
                if let Some(note) = &self.settled {
                    write!(f, ": {note}")?;
                }
                if let Some(note) = &self.unmet {
                    write!(f, ": {note}")?;
                }
                if let Some(note) = &self.undeclared {
                    write!(f, ": {note}")?;
                }
                Ok(())
            })
        })
    }
}

/// The note a refusal ends with where a generated cell it reaches, which
/// prints as what it is above, stands within a bound that none of those
/// lower bounds meets: the bound, and the type it refuses.
fn unmet_bound_note(env: &Env, types: &[&Type]) -> Option<CompactString> {
    let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    for t in types {
        t.reached_cells(&mut cells);
    }
    let mut found: SmallVec<[&TVar; 2]> = cells
        .values()
        .filter(|tv| {
            tv.generated() && tv.binding().is_none() && !tv.cell_above().is_empty()
        })
        .collect();
    found.sort_by_key(|tv| tv.cell_addr());
    found.into_iter().find_map(|tv| {
        let lower = tv
            .cell_lower()
            .into_iter()
            .find(|l| !conjuncts_admit(tv, env, l).unwrap_or(true))?;
        let within = format_with_flags(PrintFlag::ReplacePrims, || {
            let mut s = CompactString::default();
            for (i, c) in tv.cell_above().iter().enumerate() {
                s.push_str(if i == 0 { "" } else { " & " });
                s.push_str(&format_compact!("{c}"));
            }
            s
        });
        let lower =
            format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
                format_compact!("{lower}")
            });
        Some(format_compact!(
            "it is within the bound {within}, which {lower} does not meet: a variable \
             the bound names is one type"
        ))
    })
}

/// The note a refusal ends with where `t`, a variable of a definition being
/// checked, is used as the type `s`, which its bound does not give.
fn used_beyond_its_bound(env: &Env, s: &Type, t: &Type) -> Option<UndeclaredBound> {
    match t {
        Type::TVar(tv)
            if tv.is_rigid()
                && tv.declared_here()
                && !s.has_unbound()
                && !s.reaches_cell(tv.stands_for()) =>
        {
            Some(UndeclaredBound::new(tv, env, &[s]))
        }
        _ => None,
    }
}

/// The note a refusal ends with where a variable of a definition being
/// checked meets an open cell whose bound the variable's own does not imply:
/// the body needs more of it than its signature declares.
fn undeclared_bound_note(env: &Env, s: &Type, t: &Type) -> Option<UndeclaredBound> {
    type Seen = AHashSet<(usize, usize)>;
    fn unmet(
        env: &Env,
        declared: &TVar,
        open: &TVar,
        seen: &mut Seen,
    ) -> Option<UndeclaredBound> {
        if !declared.is_rigid() || open.is_rigid() {
            return None;
        }
        open.cell_above()
            .iter()
            .find_map(|c| {
                declared.cell_above().iter().find_map(|own| {
                    let mut found = None;
                    go(env, own, c, seen, &mut found);
                    found
                })
            })
            .or_else(|| {
                let target = declared.stands_for();
                let cons = open.cell_above();
                let needs: SmallVec<[&Type; 2]> = cons
                    .iter()
                    .filter(|c| {
                        !(holds_cell(env, c, open.cell_addr())
                            || c.reaches_cell(target)
                            || declared.conjunct_implies(env, c).unwrap_or(true))
                    })
                    .collect();
                (!needs.is_empty()).then(|| UndeclaredBound::new(declared, env, &needs))
            })
    }
    fn go(
        env: &Env,
        s: &Type,
        t: &Type,
        seen: &mut Seen,
        found: &mut Option<UndeclaredBound>,
    ) -> bool {
        ensure_sufficient(|| {
            if let (Some(a), Some(b)) = (node_addr(s), node_addr(t))
                && !seen.insert((a, b))
            {
                return false;
            }
            match (s, t) {
                (Type::TVar(a), Type::TVar(b))
                    if a.binding().is_none() && b.binding().is_none() =>
                {
                    *found = unmet(env, a, b, seen).or_else(|| unmet(env, b, a, seen));
                    found.is_some()
                }
                (Type::TVar(tv), t) if tv.is_bound() => match tv.binding() {
                    Some(b) => go(env, &b, t, seen, found),
                    None => false,
                },
                (s, Type::TVar(tv)) if tv.is_bound() => match tv.binding() {
                    Some(b) => go(env, s, &b, seen, found),
                    None => false,
                },
                (s, t) if let Some(note) = used_beyond_its_bound(env, s, t) => {
                    *found = Some(note);
                    true
                }
                (Type::Ref(r0), Type::Ref(r1))
                    if r0.name == r1.name && r0.params.len() == r1.params.len() =>
                {
                    r0.params
                        .iter()
                        .zip(r1.params.iter())
                        .any(|(a, b)| go(env, a, b, seen, found))
                }
                (s, t) => any_part_pair(s, t, &mut |a, b| go(env, a, b, seen, found)),
            }
        })
    }
    let mut found = None;
    if TVar::checking_a_body() {
        go(env, s, t, &mut LPooled::take(), &mut found);
    }
    found
}

/// A type that two or more undecided members of a union could take. Which
/// takes it would follow the order the check relates things in, so the
/// check takes neither: the union is decided where it comes from.
#[derive(Debug)]
pub struct AmbiguousMember {
    union: Type,
    typ: Type,
    members: SmallVec<[Type; 2]>,
    /// The definitions being checked where the refusal was made, whose
    /// variables it names after their gates close.
    declared: Declared,
    /// Keeps ephemeral block-scoped abstract names alive until the message formats.
    _abstracts: Option<EphemeralKeep>,
}

impl AmbiguousMember {
    pub(super) fn new(s: &[Type], t: &Type, members: &[&Type]) -> anyhow::Error {
        if graphix_dbg_bind() {
            eprintln!(
                "AMBIGUOUS {} <- {t}",
                Type::Set(GcSlice::from_iter(s.iter().cloned()))
            );
        }
        if graphix_dbg_cycle_bt() {
            eprintln!("AMBIGUOUS\n{}", std::backtrace::Backtrace::force_capture());
        }
        anyhow::Error::new(AmbiguousMember {
            union: Type::Set(GcSlice::from_iter(s.iter().cloned())),
            typ: t.clone(),
            members: members.iter().map(|m| (*m).clone()).collect(),
            declared: Declared::current(),
            _abstracts: current_abstracts(),
        })
    }

    /// The refusal without what to annotate, for a site that names it.
    pub fn fact(&self) -> impl std::fmt::Display + '_ {
        struct Fact<'a>(&'a AmbiguousMember);
        impl std::fmt::Display for Fact<'_> {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                let Fact(a) = self;
                let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
                a.declared.printing(|| {
                    format_with_flags(flags, || {
                        write!(f, "{} could go to ", Brief(&a.typ))?;
                        write_members(f, &a.members)?;
                        write!(
                            f,
                            " of the union {}, which nothing has decided, and the check \
                             picks none by order",
                            Brief(&a.union)
                        )
                    })
                })
            }
        }
        Fact(self)
    }
}

impl std::fmt::Display for AmbiguousMember {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}: write the type of what holds that union (a let, a parameter), so its \
             members are decided",
            self.fact()
        )
    }
}

impl std::error::Error for AmbiguousMember {}

/// `members` as a refusal lists them: copies of one variable print alike.
fn write_members(f: &mut std::fmt::Formatter<'_>, members: &[Type]) -> std::fmt::Result {
    let shown: SmallVec<[CompactString; 2]> =
        members.iter().map(|m| format_compact!("{}", Brief(m))).collect();
    match shown.iter().all(|m| *m == shown[0]) {
        true => write!(f, "any of {} members", shown.len()),
        false => {
            for (i, m) in shown.iter().enumerate() {
                let sep = if i == 0 { "" } else { " or " };
                write!(f, "{sep}{m}")?;
            }
            Ok(())
        }
    }
}

fn has_open_data_cell(t: &Type, seen: &mut AddrSet) -> bool {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if !seen.insert(tv.cell_addr()) {
                return false;
            }
            match tv.binding() {
                Some(b) => has_open_data_cell(&b, seen),
                None => tv.requires_data(),
            }
        }
        t => {
            if let Some(n) = node_addr(t)
                && !seen.insert(n)
            {
                return false;
            }
            let mut found = false;
            t.for_each_child(&mut |c| {
                if !found {
                    found = has_open_data_cell(c, seen);
                }
            });
            found
        }
    })
}

/// The walk that finds where an open cell bounded `Data` meets a function
/// or a reference, pairing the parts of two types as `contains` does.
struct DataMeet<'a> {
    env: &'a Env,
    /// Each side's enclosing function types' own quantifiers: such a cell
    /// judges what its function is called with, never the function.
    own: [SmallVec<[ArcStr; 2]>; 2],
    /// Structural identity pairs walked (surviving fresh `Gc` allocations from
    /// `lookup_ref_probe` without retaining expanded nodes).
    seen: LPooled<AHashSet<(u128, u128)>>,
    /// Fast pointer-pair dedup before any `Type::Ref` expansion allocates fresh nodes.
    seen_addrs: LPooled<AHashSet<(usize, usize)>>,
    expanded: usize,
}

impl<'a> DataMeet<'a> {
    fn new(env: &'a Env) -> Self {
        Self {
            env,
            own: Default::default(),
            seen: LPooled::take(),
            seen_addrs: LPooled::take(),
            expanded: 0,
        }
    }

    /// The part of one side that an open `Data` cell of the other meets
    /// and that holds a function or a reference.
    fn walk(&mut self, t: [&Type; 2]) -> Option<Type> {
        ensure_sufficient(|| self.walk_inner(t))
    }

    fn walk_inner(&mut self, t: [&Type; 2]) -> Option<Type> {
        for i in 0..2 {
            let Type::TVar(tv) = t[i] else { continue };
            let other = t[1 - i];
            return match tv.binding() {
                Some(b) => {
                    let mut t = t;
                    t[i] = &b;
                    self.walk(t)
                }
                None => (tv.requires_data()
                    && !self.own[i].contains(&tv.name)
                    && (other.holds_fn(self.env) || other.holds_ref(self.env)))
                .then(|| other.clone()),
            };
        }
        if self.expanded == 0 {
            if let (Some(a), Some(b)) = (node_addr(t[0]), node_addr(t[1]))
                && !self.seen_addrs.insert((a, b))
            {
                return None;
            }
        } else {
            let key = (
                super::holds::identity(self.env, t[0]),
                super::holds::identity(self.env, t[1]),
            );
            if !self.seen.insert(key) {
                return None;
            }
        }
        let expand = |i: usize| t[i].lookup_ref_probe(self.env).map(|(_, x)| x);
        match t {
            [Type::Ref(r0), Type::Ref(r1)] if r0.same_definition(r1, self.env) => {
                self.zip(&r0.params, &r1.params)
            }
            [Type::Ref(_), _] => {
                let x = expand(0)?;
                self.expanded += 1;
                let res = self.walk([&x, t[1]]);
                self.expanded -= 1;
                res
            }
            [_, Type::Ref(_)] => {
                let x = expand(1)?;
                self.expanded += 1;
                let res = self.walk([t[0], &x]);
                self.expanded -= 1;
                res
            }
            [Type::Fn(f0), Type::Fn(f1)] => {
                let lens = [self.own[0].len(), self.own[1].len()];
                self.own[0].extend(f0.quantifiers.iter().cloned());
                self.own[1].extend(f1.quantifiers.iter().cloned());
                let mut found = None;
                f0.any_part_pair(f1, &mut |a, b| {
                    found = self.walk([a, b]);
                    found.is_some()
                });
                self.own[0].truncate(lens[0]);
                self.own[1].truncate(lens[1]);
                found
            }
            [s, t] => {
                let mut found = None;
                any_part_pair(s, t, &mut |a, b| {
                    found = self.walk([a, b]);
                    found.is_some()
                });
                found
            }
        }
    }

    fn zip(&mut self, a: &[Type], b: &[Type]) -> Option<Type> {
        a.iter().zip(b.iter()).find_map(|(x, y)| self.walk([x, y]))
    }
}

/// The first two references, at one place in `t0` and `t1`, that write one
/// name and resolve to different definitions: the name and where each
/// definition is written.
fn same_name_apart(
    t0: &Type,
    t1: &Type,
) -> Option<(ModPath, SourcePosition, SourcePosition)> {
    fn walk(
        t0: &Type,
        t1: &Type,
        seen: &mut AHashSet<(usize, usize)>,
    ) -> Option<(ModPath, SourcePosition, SourcePosition)> {
        ensure_sufficient(|| match (t0, t1) {
            (Type::TVar(tv), _) | (_, Type::TVar(tv)) => {
                let b = tv.binding()?;
                match t0 {
                    Type::TVar(_) => walk(&b, t1, seen),
                    _ => walk(t0, &b, seen),
                }
            }
            (Type::Ref(r0), Type::Ref(r1)) if r0.name == r1.name => {
                match (r0.resolved(), r1.resolved()) {
                    (Some(d0), Some(d1)) if r0.def_key() != r1.def_key() => {
                        Some((r0.name.clone(), d0.pos(), d1.pos()))
                    }
                    _ => r0
                        .params
                        .iter()
                        .zip(r1.params.iter())
                        .find_map(|(a, b)| walk(a, b, seen)),
                }
            }
            _ => {
                if let (Some(a), Some(b)) = (node_addr(t0), node_addr(t1))
                    && !seen.insert((a, b))
                {
                    return None;
                }
                let mut found = None;
                any_part_pair(t0, t1, &mut |a, b| {
                    found = walk(a, b, seen);
                    found.is_some()
                });
                found
            }
        })
    }
    walk(t0, t1, &mut LPooled::take())
}

impl TypeMismatch {
    /// Whether this refuses `actual` to `expected` themselves, not one part
    /// of them to another.
    pub fn refuses(&self, expected: &Type, actual: &Type) -> bool {
        super::setops::strictly_identical(&self.expected, expected)
            && super::setops::strictly_identical(&self.actual, actual)
    }

    /// The type refused.
    pub fn actual(&self) -> &Type {
        &self.actual
    }

    /// `expected` refusing `actual` with no note: a check by bounds refuses
    /// so, and wording a refusal decides nothing of either side.
    /// `e` with the note naming the binding an earlier input settled at ⊥
    /// in `cause`, where `e` is a mismatch that carries none yet.
    pub(crate) fn noting_settled(
        env: &Env,
        cause: &Type,
        e: anyhow::Error,
    ) -> anyhow::Error {
        match e.downcast::<TypeMismatch>() {
            Ok(mut m) => {
                if m.settled.is_none() {
                    m.settled = super::tvar::settled_note(env, &[cause])
                }
                anyhow::Error::new(m)
            }
            Err(e) => e,
        }
    }

    /// `expected` refusing `actual`, noting the binding an earlier input
    /// settled where a ⊥ its end settled is why.
    pub(crate) fn noting(env: &Env, expected: &Type, actual: &Type) -> anyhow::Error {
        Self::refusing(
            expected,
            actual,
            settled_cause_note(env, expected, actual, false),
            used_beyond_its_bound(env, expected, actual),
        )
    }

    /// `expected` refusing `actual`, a variable of a definition being
    /// checked used beyond its bound, naming the bound to write.
    pub(crate) fn beyond_bound(
        env: &Env,
        expected: &Type,
        actual: &Type,
    ) -> Option<anyhow::Error> {
        let note = used_beyond_its_bound(env, expected, actual)?;
        Some(Self::refusing(expected, actual, None, Some(note)))
    }

    fn refusing(
        expected: &Type,
        actual: &Type,
        settled: Option<CompactString>,
        undeclared: Option<UndeclaredBound>,
    ) -> anyhow::Error {
        anyhow::Error::new(TypeMismatch {
            expected: expected.clone(),
            actual: actual.clone(),
            apart: None,
            kept_bare: false,
            infinite: false,
            settled,
            unmet: None,
            undeclared,
            held: HeldQuantifiers::of([expected, actual]),
            _abstracts: current_abstracts(),
        })
    }
}

/// A refusal is read as its message, never as the cells of its types.
impl std::fmt::Debug for TypeMismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self, f)
    }
}

impl std::error::Error for TypeMismatch {}

/// The first open cell in `t` that `pick` takes, each shared node walked
/// once; a function type's parts only `into_fns`.
pub(super) fn find_open_cell(
    t: &Type,
    into_fns: bool,
    pick: &mut dyn FnMut(&TVar) -> bool,
) -> Option<TVar> {
    fn walk(
        t: &Type,
        into_fns: bool,
        pick: &mut dyn FnMut(&TVar) -> bool,
        seen: &mut AddrSet,
    ) -> Option<TVar> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => walk(&b, into_fns, pick, seen),
                None => pick(tv).then(|| tv.clone()),
            },
            Type::Fn(_) if !into_fns => None,
            t => {
                if let Some(a) = node_addr(t)
                    && !seen.insert(a)
                {
                    return None;
                }
                let mut found = None;
                t.for_each_child(&mut |c| {
                    if found.is_none() {
                        found = walk(c, into_fns, pick, seen)
                    }
                });
                found
            }
        })
    }
    walk(t, into_fns, pick, &mut LPooled::take())
}

/// An open cell in `t` with the `Discernible` or `Ordered` conjunct, and
/// the stronger of the two it holds.
fn discernible_cell(t: &Type) -> Option<(TVar, Type)> {
    let bound = |tv: &TVar| {
        let cons = tv.cell_above();
        [Type::Bound(Bound::Ordered), Type::Bound(Bound::Discernible)]
            .into_iter()
            .find(|b| cons.contains(b))
    };
    let tv = find_open_cell(t, false, &mut |tv| bound(tv).is_some())?;
    let b = bound(&tv)?;
    Some((tv, b))
}

/// Whether `f` holds of a pair of parts `s` and `t` place alike: a
/// function's arguments, variadic argument, result and throws, each member
/// of a union beside the other side, the parts of one constructor on both
/// sides.
pub(super) fn any_part_pair(
    s: &Type,
    t: &Type,
    f: &mut impl FnMut(&Type, &Type) -> bool,
) -> bool {
    fn zip(a: &[Type], b: &[Type], f: &mut impl FnMut(&Type, &Type) -> bool) -> bool {
        a.len() == b.len() && a.iter().zip(b.iter()).any(|(a, b)| f(a, b))
    }
    match (s, t) {
        (Type::Fn(f0), Type::Fn(f1)) => f0.any_part_pair(f1, f),
        (Type::Set(ms), t) => ms.iter().any(|m| f(m, t)),
        (s, Type::Set(ms)) => ms.iter().any(|m| f(s, m)),
        (Type::Array(a), Type::Array(b))
        | (Type::List(a), Type::List(b))
        | (Type::Error(a), Type::Error(b))
        | (Type::ByRef(_, a), Type::ByRef(_, b)) => f(a, b),
        (Type::Map(m0), Type::Map(m1)) => f(&m0.key, &m1.key) || f(&m0.value, &m1.value),
        (Type::App(c0, a0), Type::App(c1, a1)) => f(c0, c1) || f(a0, a1),
        (Type::Tuple(a), Type::Tuple(b)) => zip(a, b, f),
        (Type::Variant(n0, a, _), Type::Variant(n1, b, _)) if n0 == n1 => zip(a, b, f),
        (Type::Abstract { id: i0, params: a }, Type::Abstract { id: i1, params: b })
            if i0 == i1 =>
        {
            zip(a, b, f)
        }
        (Type::Ref(r0), Type::Ref(r1)) if r0.same_filled_definition(r1) => {
            zip(&r0.params, &r1.params, f)
        }
        (Type::Struct(a), Type::Struct(b)) => a.iter().any(|(n, x, _)| {
            b.iter().find(|(m, _, _)| m == n).is_some_and(|(_, y, _)| f(x, y))
        }),
        _ => false,
    }
}

impl Type {
    /// `self` holds `t`: in a check by bounds the solver relates the two;
    /// outside one, the relation over decided types ([`super::holds`]).
    pub fn check_contains(&self, env: &Env, t: &Self) -> Result<()> {
        if let Some(r) = super::bounds::with(|s| s.constrain(env, t, self)) {
            return r;
        }
        let ok = super::holds::holds(env, self, t)?;
        if graphix_dbg_bind() {
            eprintln!("CHK-CONTAINS {self} >= {t} -> {ok}");
        }
        match ok {
            true => Ok(()),
            false => Err(self.contains_mismatch(env, t)),
        }
    }

    /// Whether an open cell of `self` meets, at its place in `t`, a part
    /// holding the cell under a constructor: `self` cannot hold `t` as no
    /// finite type holds itself, and no union of the two would.
    pub fn meets_itself(&self, t: &Self) -> bool {
        fn go(s: &Type, t: &Type, seen: &mut AHashSet<(usize, usize)>) -> bool {
            ensure_sufficient(|| {
                if let (Some(a), Some(b)) = (node_addr(s), node_addr(t))
                    && !seen.insert((a, b))
                {
                    return false;
                }
                // an open cell stands for its lower bounds too
                match (s, t) {
                    (Type::TVar(tv), t) => match tv.binding() {
                        Some(b) => go(&b, t, seen),
                        None => {
                            (!matches!(t, Type::TVar(u) if u.same_cell(tv))
                                && cycle_toward(&tv.cell(), t, Toward::Any)
                                    == Some(Cycle::Constructor))
                                || tv.cell_lower().iter().any(|l| go(l, t, seen))
                        }
                    },
                    (s, Type::TVar(tv)) => match tv.binding() {
                        Some(b) => go(s, &b, seen),
                        None => tv.cell_lower().iter().any(|l| go(s, l, seen)),
                    },
                    (s, t) => any_part_pair(s, t, &mut |a, b| go(a, b, seen)),
                }
            })
        }
        go(self, t, &mut LPooled::take())
    }

    /// Whether a part of `self` under a constructor is `t`, or holds `t`'s
    /// part at its place in `t`: a value of `t`, or of its part, written
    /// inside one of `self`. An open cell stands for its lower bounds.
    pub fn nests(&self, t: &Self) -> bool {
        fn addr(t: &Type) -> Option<usize> {
            match t {
                Type::TVar(tv) => Some(tv.cell_addr()),
                t => node_addr(t),
            }
        }
        fn each(tv: &TVar, f: &mut impl FnMut(&Type) -> bool) -> bool {
            match tv.binding() {
                Some(b) => f(&b),
                None => tv.cell_lower().iter().any(f),
            }
        }
        fn under(s: &Type, t: &Type, inside: bool, seen: &mut AHashSet<usize>) -> bool {
            ensure_sufficient(|| {
                if addr(s).is_some_and(|a| !seen.insert(a)) {
                    return false;
                }
                match s {
                    Type::TVar(tv) => each(tv, &mut |s| {
                        (inside && union_identical(s, t)) || under(s, t, inside, seen)
                    }),
                    Type::Set(ms) => ms.iter().any(|m| {
                        (inside && union_identical(m, t)) || under(m, t, inside, seen)
                    }),
                    s => {
                        let mut found = false;
                        s.for_each_child(&mut |c| {
                            found =
                                found || union_identical(c, t) || under(c, t, true, seen)
                        });
                        found
                    }
                }
            })
        }
        fn paired(w: &Type, h: &Type, seen: &mut AHashSet<(usize, usize)>) -> bool {
            ensure_sufficient(|| {
                if let (Some(a), Some(b)) = (addr(w), addr(h))
                    && !seen.insert((a, b))
                {
                    return false;
                }
                match (w, h) {
                    (Type::TVar(tv), h) => each(tv, &mut |w| paired(w, h, seen)),
                    (w, Type::TVar(tv)) => each(tv, &mut |h| paired(w, h, seen)),
                    (w, h) => {
                        under(w, h, false, &mut LPooled::take())
                            || any_part_pair(h, w, &mut |h, w| paired(w, h, seen))
                    }
                }
            })
        }
        paired(self, t, &mut LPooled::take())
    }

    /// A bound cell of `self` that holds lower bounds, a type a use
    /// decided after values were built into it, whose place in `t` does
    /// not reach the cell: the cell, and that part of `t`. The union of
    /// the bounds and the part holds both, where the decided type cannot.
    pub fn decided_part(&self, t: &Self) -> Option<(TVar, Type)> {
        fn go(
            s: &Type,
            t: &Type,
            seen: &mut AHashSet<(usize, usize)>,
            found: &mut Option<(TVar, Type)>,
        ) -> bool {
            ensure_sufficient(|| {
                if let (Some(a), Some(b)) = (node_addr(s), node_addr(t))
                    && !seen.insert((a, b))
                {
                    return false;
                }
                match (s, t) {
                    (Type::TVar(tv), t) => match tv.binding() {
                        Some(_) if !tv.cell_lower().is_empty() && !tv.would_cycle(t) => {
                            *found = Some((tv.clone(), t.clone()));
                            true
                        }
                        Some(b) => go(&b, t, seen, found),
                        None => false,
                    },
                    (s, Type::TVar(tv)) => match tv.binding() {
                        Some(b) => go(s, &b, seen, found),
                        None => false,
                    },
                    (s, t) => any_part_pair(s, t, &mut |a, b| go(a, b, seen, found)),
                }
            })
        }
        let mut found = None;
        go(self, t, &mut LPooled::take(), &mut found);
        found
    }

    fn contains_mismatch(&self, env: &Env, t: &Self) -> anyhow::Error {
        if open_cell_reaches(self, t) || open_cell_reaches(t, self) {
            return anyhow::Error::new(InfiniteType);
        }
        if let Some(e) = self.discernible_refusal(env, t) {
            return e;
        }
        if let Some(e) = self.trait_refusal(env, t) {
            return e;
        }
        if let Some(e) = self.uncastable_refusal(env, t) {
            return e;
        }
        anyhow::Error::new(TypeMismatch {
            expected: self.clone(),
            actual: t.clone(),
            apart: same_name_apart(self, t),
            kept_bare: kept_bare(env, self, t),
            infinite: false,
            settled: settled_cause_note(env, self, t, false),
            unmet: unmet_bound_note(env, &[self, t]),
            undeclared: undeclared_bound_note(env, self, t),
            held: HeldQuantifiers::of([self, t]),
            _abstracts: current_abstracts(),
        })
    }

    /// A type-directed read's target or a writer's value, an open cell
    /// bounded by `Concrete` or `Data`, refuses a type holding an abstract
    /// type that crosses no data: name it.
    fn uncastable_refusal(&self, env: &Env, t: &Self) -> Option<anyhow::Error> {
        let bounded = |t: &Type, by: &dyn Fn(&TVar) -> bool| {
            find_open_cell(t, true, &mut |tv| by(tv)).is_some()
        };
        let either = |by: &dyn Fn(&TVar) -> bool| bounded(self, by) || bounded(t, by);
        if !either(&|tv| tv.requires_concrete() || tv.requires_data()) {
            return None;
        }
        // the open side's own abstract types are the operation's (a tree
        // handle), not the data's: the data's is the other side's
        let open =
            |t: &Type| bounded(t, &|tv| tv.requires_concrete() || tv.requires_data());
        let (bound, data) = if open(t) { (t, self) } else { (self, t) };
        let mut own: LPooled<Vec<AbstractId>> = LPooled::take();
        bound.abstract_ids(env, &mut *own);
        data.not_data(env, &own, [self, t])
    }

    /// Why this type, a writer's value or a read's target, is not data:
    /// an abstract type it holds crosses none (those of `own` are the
    /// operation's), or a function or a reference is part of `meet`.
    pub(crate) fn not_data(
        &self,
        env: &Env,
        own: &[AbstractId],
        meet: [&Type; 2],
    ) -> Option<anyhow::Error> {
        if let Some(a) = self.uncastable_but(env, &|id| own.contains(&id)) {
            if let Self::Abstract { .. } = &a
                && let Some(im) = env.impls_all(CoreTrait::Cast.id()).and_then(|l| {
                    l.iter()
                        .find(|im| {
                            env.impl_hidden(im)
                                && env.heads_overlap(&im.target, &a).unwrap_or(false)
                        })
                        .cloned()
                })
            {
                return Some(anyhow::anyhow!(
                    "{a} has no Cast implementation here: the impl in module {} is \
                     not in its interface (declare `impl Cast for {a};` there)",
                    crate::written_scope(&im.scope)
                ));
            }
            let minted = matches!(&a, Self::Abstract { id, .. }
                if env.abstract_reps.get(id).is_some());
            let advice = match minted {
                true => "implement Cast for it where it is defined",
                false => {
                    "it is a Rust type, which crosses data only where its package \
                          implements Cast for it"
                }
            };
            return Some(anyhow::anyhow!(
                "{a} has no Cast implementation, so no read, cast or writer reaches \
                 it: {advice}"
            ));
        }
        let mut data_seen: LPooled<AddrSet> = LPooled::take();
        if !has_open_data_cell(meet[0], &mut data_seen)
            && !has_open_data_cell(meet[1], &mut data_seen)
        {
            return None;
        }
        DataMeet::new(env).walk(meet).map(|part| part.no_data())
    }

    /// The refusal of this type, which is or holds a function or a
    /// reference, as data.
    pub(crate) fn no_data(&self) -> anyhow::Error {
        anyhow::anyhow!(
            "{} is not data: data holds no function and no reference",
            Brief(self)
        )
    }

    /// An open cell bounded by a trait refuses a type with a member that
    /// has no impl of it: name the member, and an impl a sibling module
    /// holds but leaves out of its interface.
    fn trait_refusal(&self, env: &Env, t: &Self) -> Option<anyhow::Error> {
        let Self::TVar(tv) = self else { return None };
        if tv.binding().is_some() {
            return None;
        }
        let mut asking: LPooled<Vec<(TraitId, Self)>> = LPooled::take();
        tv.cell_above().iter().find_map(|c| Self::bound_refusal(env, c, t, &mut asking))
    }

    /// Why `t` fails the trait bound `c`, when `c` is a trait reference.
    pub(super) fn bound_refusal(
        env: &Env,
        c: &Self,
        t: &Self,
        asking: &mut Vec<(TraitId, Self)>,
    ) -> Option<anyhow::Error> {
        let Self::Ref(r) = c else { return None };
        let tid = env.trait_of_ref(r)?;
        let def = env.trait_def(tid)?;
        if let Some(kind @ (CoreTrait::Eq | CoreTrait::Ord)) = CoreTrait::of_id(tid) {
            let ordered = matches!(kind, CoreTrait::Ord);
            if let Some(why) = t.indiscernible(env, Open::Benign, ordered) {
                let bound = Type::Bound(if ordered {
                    Bound::Ordered
                } else {
                    Bound::Discernible
                });
                return Some(t.not_discernible(&bound, "_", &why));
            }
        }
        let members = Self::dispatch_members_of(env, tid, t).ok()?;
        let seen = env.impls_of(tid).unwrap_or_default();
        let name = &def.name;
        if def.hole && members.len() > 1 && !Self::trait_holds(tid, env, t).ok()? {
            return Some(anyhow::anyhow!(
                "{} does not implement {name}: a constructor trait requires one type \
                 constructor",
                Brief(t)
            ));
        }
        for m in members.iter() {
            if Self::trait_holds(tid, env, m).ok()? {
                continue;
            }
            if asking.iter().any(|(i, a)| *i == tid && a == m) {
                continue;
            }
            let hidden = env.impls.get(&tid).and_then(|l| {
                l.iter()
                    .find(|im| {
                        !seen.iter().any(|s| Arc::ptr_eq(s, im))
                            && env.heads_overlap(&im.target, m).unwrap_or(false)
                    })
                    .cloned()
            });
            return Some(match hidden {
                None => match Self::asked_impl_bound_refusal(env, tid, m, asking) {
                    Some(why) => Told::over(
                        why,
                        &format_compact!(
                            "{m} does not implement {name}: a bound of its impl is \
                             not met"
                        ),
                    ),
                    None => match m {
                        Self::TVar(tv)
                            if let Some(note) =
                                tv.undeclared_needs(env, &[c.clone()]).ok().flatten() =>
                        {
                            anyhow::anyhow!("{m} does not implement {name}: {note}")
                        }
                        _ => anyhow::anyhow!("{m} does not implement {name}"),
                    },
                },
                Some(im) => anyhow::anyhow!(
                    "{m} does not implement {name} here: the impl in module {} is \
                     not in its interface (declare `impl {name} for {m};` there)",
                    crate::written_scope(&im.scope)
                ),
            });
        }
        if members.len() > 1
            && let Some(m) = def.self_beyond_receiver(env)
        {
            return Some(anyhow::anyhow!(
                "a {name} call over {} narrows only its self argument, and \
                 {name}::{} takes `self` beyond it, in another parameter, a \
                 variable's bound, or under a function parameter, a writable \
                 reference, or an abstract type's parameter in its result: select on \
                 the value and make the call for each member",
                Brief(t),
                m.name
            ));
        }
        if let Some(why) = Self::dispatch_collision(env, &members) {
            let open = |t: &Type| matches!(t, Type::TVar(tv) if tv.open_cell().is_some());
            if let Indiscernible::Pair(a, b) = &why
                && (open(a) || open(b))
            {
                let known = if open(a) { b } else { a };
                return Some(anyhow::anyhow!(
                    "a {} call over {t} tests each member, but a type variable in it \
                     isn't known here and may share {known}'s runtime form: annotate it",
                    def.name
                ));
            }
            let what = format_compact!("a {} call over {t}", def.name);
            return Some(why.untold(&what));
        }
        if let Some((a, b)) = Self::dispatch_crossing(env, &members).ok()? {
            return Some(Self::crossing_refusal(&def.name, t, a, b));
        }
        None
    }

    /// [`Self::impl_bound_refusal`] with `m` recorded as being asked about,
    /// so a type that reaches itself through the bound is not asked again.
    fn asked_impl_bound_refusal(
        env: &Env,
        tid: TraitId,
        m: &Self,
        asking: &mut Vec<(TraitId, Self)>,
    ) -> Option<anyhow::Error> {
        asking.push((tid, m.clone()));
        let why = Self::impl_bound_refusal(env, tid, m, asking);
        asking.pop();
        why
    }

    /// Why a bound of an impl of `tid` whose head holds `m` is not met by
    /// what its parameter took.
    fn impl_bound_refusal(
        env: &Env,
        tid: TraitId,
        m: &Self,
        asking: &mut Vec<(TraitId, Self)>,
    ) -> Option<anyhow::Error> {
        for im in env.impls_of(tid)?.iter().filter(|im| !im.params.is_empty()) {
            let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            let Some(head) = im.target.reset_tvars_int(&mut known, Fresh::Copy) else {
                continue;
            };
            head.drop_bounds();
            let copies: SmallVec<[TVar; 4]> = im
                .params
                .iter()
                .filter_map(|p| known.get(&p.cell_addr()).cloned())
                .collect();
            if copies.len() != im.params.len() {
                continue;
            }
            let Some(taken) = super::bounds::match_head(env, &head, m, &copies) else {
                continue;
            };
            let mut subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            for (p, t) in im.params.iter().zip(taken.iter()) {
                if let Some(t) = t {
                    subst.insert(p.name.clone(), t.clone());
                }
            }
            for (p, taken) in im.params.iter().zip(taken.iter()) {
                let Some(taken) = taken else { continue };
                let above: SmallVec<[Type; 2]> = p
                    .cell_above()
                    .iter()
                    .map(|c| {
                        if subst.is_empty() { c.clone() } else { c.replace_tvars(&subst) }
                    })
                    .collect();
                if let Self::TVar(tv) = taken
                    && let Some(note) = tv.undeclared_needs(env, &above).ok().flatten()
                {
                    let trait_name = above.iter().find_map(|c| {
                        let Self::Ref(r) = c else { return None };
                        let tid = env.trait_of_ref(r)?;
                        (!Self::trait_holds(tid, env, taken).ok()?)
                            .then(|| env.trait_def(tid).map(|d| d.name.clone()))
                            .flatten()
                    });
                    return Some(match trait_name {
                        Some(name) => {
                            anyhow::anyhow!("{taken} does not implement {name}: {note}")
                        }
                        None => anyhow::anyhow!("{note}"),
                    });
                }
                for c in above.iter() {
                    if let Some(why) = Self::bound_refusal(env, c, taken, asking) {
                        return Some(why);
                    }
                }
            }
        }
        None
    }

    /// The members a dispatch over `t` tests, each once, in the order
    /// first met: a union flattened through its type references (each
    /// named type expanded once, however many of the names it reaches
    /// name it), a union of primitives split into its primitives and an
    /// open cell kept as one member.
    pub fn dispatch_members(env: &Env, t: &Self) -> Result<SmallVec<[Type; 8]>> {
        let mut seen: LPooled<Expanded> = LPooled::take();
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        flatten_members(env, t, &mut seen, &mut members)?;
        Ok(members)
    }

    /// Whether `t` dispatches a call of non-constructor trait `tid` by
    /// member rather than by a single impl: `t` is a union, or a folded
    /// composite over a union ([`unfold`]) that no impl holds whole.
    pub fn trait_dispatches_by_member(env: &Env, tid: TraitId, t: &Self) -> Result<bool> {
        let union = match t {
            Self::Set(_) => true,
            Self::Primitive(p) => p.len() > 1,
            _ => false,
        };
        if union {
            return Ok(true);
        }
        if CoreTrait::of_id(tid).is_some_and(CoreTrait::structural)
            || unfold(t).is_empty()
        {
            return Ok(false);
        }
        Ok(find_impl(env, tid, t)?.is_none())
    }

    /// [`Self::dispatch_members`] for a dispatch of the trait `tid`: a
    /// member no impl holds whole that stands for several ([`unfold`]) is
    /// taken apart into them, since each may have an impl of its own.
    pub fn dispatch_members_of(
        env: &Env,
        tid: TraitId,
        t: &Self,
    ) -> Result<SmallVec<[Type; 8]>> {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        let structural = CoreTrait::of_id(tid).is_some_and(CoreTrait::structural);
        for m in Self::dispatch_members(env, t)? {
            let apart = if structural {
                SmallVec::new()
            } else {
                let u = unfold(&m);
                if u.is_empty() || find_impl(env, tid, &m)?.is_some() {
                    SmallVec::new()
                } else {
                    u
                }
            };
            let each = match apart.is_empty() {
                true => SmallVec::from_iter([m]),
                false => apart,
            };
            for m in each {
                if !members.iter().any(|o| strictly_identical(o, &m)) {
                    members.push(m)
                }
            }
        }
        Ok(members)
    }

    /// The arms of a dispatch over `t`, a type with no open cell and no
    /// two members that cross ([`Self::dispatch_crossing`]): its
    /// [`Self::dispatch_members`], one per type, none after a member
    /// that holds it and none the arms before it leave no value. Of two
    /// that each hold the other the first met stays, and a member
    /// another holds stands before the first that does.
    pub fn dispatch_arms(env: &Env, t: &Self) -> Result<SmallVec<[Type; 8]>> {
        Self::arms_of(env, t, Self::dispatch_members(env, t)?)
    }

    /// [`Self::dispatch_arms`] for a dispatch of the trait `tid`, over its
    /// [`Self::dispatch_members_of`].
    pub fn dispatch_arms_of(
        env: &Env,
        tid: TraitId,
        t: &Self,
    ) -> Result<SmallVec<[Type; 8]>> {
        Self::arms_of(env, t, Self::dispatch_members_of(env, tid, t)?)
    }

    fn arms_of(
        env: &Env,
        t: &Self,
        members: SmallVec<[Type; 8]>,
    ) -> Result<SmallVec<[Type; 8]>> {
        let holds = |a: &Type, b: &Type| a.decided_holds(env, b);
        let mut arms: SmallVec<[Type; 8]> = SmallVec::new();
        let mut shared = false;
        for m in members {
            let mut holder = None;
            for (i, o) in arms.iter().enumerate() {
                if !o.shares_constructor(&m) {
                    continue;
                }
                shared = true;
                if holds(o, &m)? {
                    holder = Some((i, holds(&m, o)?));
                    break;
                }
            }
            match holder {
                Some((_, true)) => (),
                Some((i, false)) => arms.insert(i, m),
                None => arms.push(m),
            }
        }
        if !shared {
            return Ok(arms);
        }
        let mut rest = t.clone();
        let mut i = 0;
        while i < arms.len() {
            if arms[i].could_match(env, &rest)? {
                rest = rest.diff(env, &arms[i])?;
                i += 1
            } else {
                arms.remove(i);
            }
        }
        Ok(arms)
    }

    /// Two members a dispatch's runtime test can't tell apart.
    fn dispatch_collision(env: &Env, members: &[Type]) -> Option<Indiscernible> {
        members.iter().enumerate().find_map(|(i, a)| {
            members[i + 1..].iter().find_map(|b| a.rep_collision_open(env, b))
        })
    }

    /// Whether some other type can cross `t` (share a value with `t` while neither
    /// holds the other).
    fn can_be_crossed(env: &Env, t: &Type) -> bool {
        fn go(
            env: &Env,
            t: &Type,
            nested: bool,
            seen: &mut AHashSet<(usize, bool)>,
            active_refs: &mut SmallVec<[TypeDefId; 4]>,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::Bottom => false,
                Type::Any => nested,
                Type::Primitive(p) => {
                    p.len() > 1
                        || p.contains(Typ::Map)
                        || p.contains(Typ::Error)
                        || p.contains(Typ::Array)
                }
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(env, &b, nested, seen, active_refs),
                    None => true,
                },
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(filled) => go(env, &filled, nested, seen, active_refs),
                    None => true,
                },
                Type::Ref(tr) => {
                    let def = tr.resolve_peek(env).map(|r| r.def_key());
                    if let Some(d) = def {
                        if active_refs.contains(&d) {
                            return false;
                        }
                        active_refs.push(d);
                    }
                    let res = match t.lookup_ref_with(env, false) {
                        Ok(Some(body)) => go(env, &body, nested, seen, active_refs),
                        _ => false,
                    };
                    if def.is_some() {
                        active_refs.pop();
                    }
                    res
                }
                Type::Array(_)
                | Type::List(_)
                | Type::Map(_)
                | Type::Error(_)
                | Type::ByRef(..)
                | Type::Fn(_) => true,
                Type::Abstract { id, params } => {
                    !params.is_empty() && !env.abstract_reps.contains_key(id)
                }
                t => {
                    if let Some(addr) = node_addr(t)
                        && !seen.insert((addr, nested))
                    {
                        return false;
                    }
                    match t {
                        Type::Set(ms) => {
                            let non_bot = ms
                                .iter()
                                .filter(|m| {
                                    !m.with_deref(|u| matches!(u, Some(Type::Bottom)))
                                })
                                .count();
                            non_bot > 1
                                || ms
                                    .iter()
                                    .any(|m| go(env, m, nested, seen, active_refs))
                        }
                        Type::Tuple(ps) | Type::Variant(_, ps, _) => {
                            ps.iter().any(|p| go(env, p, true, seen, active_refs))
                        }
                        Type::Struct(fs) => {
                            fs.iter().any(|(_, p, _)| go(env, p, true, seen, active_refs))
                        }
                        _ => false,
                    }
                }
            })
        }
        go(env, t, false, &mut LPooled::take(), &mut SmallVec::new())
    }

    /// Whether `self` and `t`, two members of a dispatch, cross: one value
    /// may be a value of both and neither holds the other, so no rule says
    /// which member the value is. A member holding an open cell may cross
    /// whatever it may share a value with. A member that is an open cell
    /// is judged by its form ([`Self::dispatch_collision`]), and by its
    /// typed bounds where it has any: it crosses a type whose form another
    /// shares where every one of them may share a value with it.
    fn crosses(&self, env: &Env, t: &Self) -> Result<bool> {
        let open = |t: &Type| match t {
            Type::TVar(tv) => tv.open_cell(),
            _ => None,
        };
        let cell = match (open(self), open(t)) {
            (Some(c), None) => Some((c, t)),
            (None, Some(c)) => Some((c, self)),
            (Some(_), Some(_)) | (None, None) => None,
        };
        if let Some((cell, t)) = cell {
            if !Self::can_be_crossed(env, t) {
                return Ok(false);
            }
            let bounds = cell.typed_bounds(env);
            for b in bounds.iter() {
                if !b.shares_value(env, t)?
                    || (!b.has_unbound() && t.decided_holds(env, b)?)
                {
                    return Ok(false);
                }
            }
            return Ok(true);
        }
        // of one abstract type made in Graphix they are one type or share
        // no value, whatever a cell in their parameters becomes
        let made = |t: &Type| match t {
            Type::Abstract { id, .. } => env.abstract_reps.contains_key(id),
            _ => false,
        };
        if (made(self) && made(t)) || !self.shares_value(env, t)? {
            return Ok(false);
        }
        if self.has_unbound() || t.has_unbound() {
            return Ok(true);
        }
        let holds = |a: &Type, b: &Type| a.decided_holds(env, b);
        Ok(!(holds(self, t)? || holds(t, self)?))
    }

    /// Two members of a dispatch that cross ([`Self::crosses`]): its arms
    /// would give a value of both to whichever stands first in the union.
    pub fn dispatch_crossing<'a>(
        env: &Env,
        members: &'a [Type],
    ) -> Result<Option<(&'a Type, &'a Type)>> {
        for (i, a) in members.iter().enumerate() {
            for b in &members[i + 1..] {
                if a.crosses(env, b)? {
                    return Ok(Some((a, b)));
                }
            }
        }
        Ok(None)
    }

    /// The refusal of a `name` call over `t`, whose members `a` and `b`
    /// cross.
    pub fn crossing_refusal(name: &str, t: &Type, a: &Type, b: &Type) -> anyhow::Error {
        anyhow::anyhow!(
            "a {name} call over {} tests each member, and a value may be both {} and \
             {}, neither of which holds the other: give the value one member's type",
            t.resolve_tvars(),
            a.resolve_tvars(),
            b.resolve_tvars()
        )
    }

    /// Why `self ⊇ t` fails when `self` holds an open `Discernible` or
    /// `Ordered` cell and `t` is not that.
    pub fn discernible_refusal(&self, env: &Env, t: &Self) -> Option<anyhow::Error> {
        let (tv, bound) = discernible_cell(self)?;
        let why =
            t.indiscernible(env, Open::Benign, bound == Type::Bound(Bound::Ordered))?;
        Some(t.not_discernible(&bound, &tv.name, &why))
    }

    /// Does `t` implement the trait `tid`? ⊥ implements everything,
    /// `Any` nothing, a union iff every member does, an open cell iff it
    /// could still become an implementor (a declared one only through its
    /// own bounds), a typedef by its expansion, anything structural by the
    /// impl table. A question met again inside its own answer holds if the
    /// rest does.
    pub(crate) fn trait_holds(tid: TraitId, env: &Env, t: &Self) -> Result<bool> {
        ensure_sufficient(|| Self::trait_holds_inner(tid, env, t))
    }

    fn core_cmp_trait_holds(
        tid: TraitId,
        env: &Env,
        t: &Self,
        ordered: bool,
    ) -> Result<bool> {
        let bound =
            Type::Bound(if ordered { Bound::Ordered } else { Bound::Discernible });
        match t {
            Self::Bottom | Self::Any => Ok(true),
            Self::TVar(tv) => match tv.binding() {
                Some(b) => Self::core_cmp_trait_holds(tid, env, &b, ordered),
                None if tv.is_rigid() => Ok(tv.conjunct_implies(env, &bound)?
                    || tv.cell_above().iter().any(|c| {
                        matches!(
                            c,
                            Self::Ref(r)
                                if env
                                    .trait_of_ref(r)
                                    .is_some_and(|o| env.trait_extends(o, tid))
                        )
                    })),
                None => Ok(true),
            },
            Self::Ref(tr) if let Some(o) = env.trait_of_ref(tr) => Ok(env
                .trait_extends(o, tid)
                || (!ordered && env.trait_extends(o, CoreTrait::Ord.id()))),
            _ => {
                if t.indiscernible(env, Open::Benign, ordered).is_some() {
                    return Ok(false);
                }
                if t.has_rigid() {
                    super::holds::holds_sealed(env, &bound, t)
                } else {
                    Ok(true)
                }
            }
        }
    }

    fn trait_holds_inner(tid: TraitId, env: &Env, t: &Self) -> Result<bool> {
        // Eq, Ord and Display have a structural default for every type

        match CoreTrait::of_id(tid) {
            Some(CoreTrait::Display) => return Ok(true),
            Some(CoreTrait::Ord) => return Self::core_cmp_trait_holds(tid, env, t, true),
            Some(CoreTrait::Eq) => return Self::core_cmp_trait_holds(tid, env, t, false),
            _ => (),
        }
        let is_hole = env.trait_def(tid).is_some_and(|d| d.hole);
        // a union implements a trait when every member does, unless a method
        // takes `self` beyond the receiver, which dispatch never narrows
        let by_member = Self::trait_dispatches_by_member(env, tid, t)?;
        if by_member
            && env.trait_def(tid).is_some_and(|d| d.self_beyond_receiver(env).is_some())
        {
            return Ok(false);
        }
        // nor when its dispatch, which tests each member, can't tell two
        // apart or gives a value of two to the one the union puts first; each
        // member is asked once, however many names reach it
        if by_member && !is_hole {
            let members = Self::dispatch_members_of(env, tid, t)?;
            if Self::dispatch_collision(env, &members).is_some()
                || Self::dispatch_crossing(env, &members)?.is_some()
            {
                return Ok(false);
            }
            for m in members.iter() {
                if !Self::trait_holds(tid, env, m)? {
                    return Ok(false);
                }
            }
            return Ok(true);
        }
        let asked = |t: &Type, f: &dyn Fn() -> Result<bool>| {
            let key = (tid, super::holds::identity(env, t));
            if ASKED.with_borrow(|a| a.contains(&key)) {
                return Ok(true);
            }
            let _asking = Asking::push(&ASKED, key);
            f()
        };
        match t {
            Self::Bottom => Ok(true),
            Self::Any => Ok(false),
            Self::TVar(tv) => match tv.binding() {
                Some(b) => Self::trait_holds(tid, env, &b),
                None if tv.is_rigid() => Ok(tv.cell_above().iter().any(|c| {
                    let Self::Ref(r) = c else { return false };
                    env.trait_of_ref(r).is_some_and(|o| env.trait_extends(o, tid))
                })),
                None => Ok(true),
            },
            Self::Set(ts) if is_hole => {
                // Constructor traits require a single constructor across all non-bottom
                // members of a union; same-constructor unions collapse to that constructor.
                fn collect(
                    env: &Env,
                    t: &Type,
                    seen: &mut SmallVec<[TypeDefId; 4]>,
                    out: &mut SmallVec<[Type; 4]>,
                ) -> Result<()> {
                    ensure_sufficient(|| match t {
                        Type::Bottom => Ok(()),
                        Type::Set(ms) => {
                            for m in ms.iter() {
                                collect(env, m, seen, out)?;
                            }
                            Ok(())
                        }
                        Type::TVar(tv) => match tv.binding() {
                            Some(b) => collect(env, &b, seen, out),
                            None => {
                                out.push(t.clone());
                                Ok(())
                            }
                        },
                        Type::App(c, x) => match Type::app_filled(c, x) {
                            Some(filled) => collect(env, &filled, seen, out),
                            None => {
                                out.push(t.clone());
                                Ok(())
                            }
                        },
                        Type::Ref(tr)
                            if tr.params.is_empty() && env.trait_of_ref(tr).is_none() =>
                        {
                            let key = tr.resolve_in(env).map(|r| r.def_key());
                            if let Some(k) = key
                                && seen.contains(&k)
                            {
                                out.push(t.clone());
                                return Ok(());
                            }
                            if let Ok(body) = t.lookup_ref(env)
                                && !matches!(body, Type::Abstract { .. })
                                && body != *t
                            {
                                if let Some(k) = key {
                                    seen.push(k);
                                }
                                let r = collect(env, &body, seen, out);
                                if key.is_some() {
                                    seen.pop();
                                }
                                return r;
                            }
                            out.push(t.clone());
                            Ok(())
                        }
                        _ => {
                            out.push(t.clone());
                            Ok(())
                        }
                    })
                }
                let mut flat: SmallVec<[Type; 4]> = SmallVec::new();
                let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
                for m in ts.iter() {
                    collect(env, m, &mut seen, &mut flat)?;
                }
                if flat.is_empty() {
                    return Ok(true);
                }
                let mut ctor: Option<Type> = None;
                let mut has_open = false;
                for m in flat.iter() {
                    match m {
                        Type::TVar(tv) if !tv.is_rigid() => {
                            has_open = true;
                            continue;
                        }
                        _ => (),
                    }
                    let c = if m.holes() > 0 {
                        m.clone()
                    } else if let Type::App(c, _) = m {
                        (**c).clone()
                    } else if let Some((c, _)) = Self::app_split(m, env)? {
                        c
                    } else if matches!(m, Type::TVar(tv) if tv.is_rigid())
                        && Self::trait_holds(tid, env, m)?
                    {
                        m.clone()
                    } else {
                        return Ok(false);
                    };
                    match &ctor {
                        None => ctor = Some(c),
                        Some(prev) => {
                            let same = strictly_identical(prev, &c)
                                || (!prev.has_free()
                                    && !c.has_free()
                                    && prev.decided_holds(env, &c)?
                                    && c.decided_holds(env, prev)?);
                            if !same {
                                return Ok(false);
                            }
                        }
                    }
                }
                match ctor {
                    Some(c) => Self::trait_holds(tid, env, &c),
                    None => Ok(has_open),
                }
            }
            Self::Set(ts) => {
                for m in ts.iter() {
                    if !Self::trait_holds(tid, env, m)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Self::Primitive(p) if p.len() > 1 => {
                if is_hole {
                    return Ok(false);
                }
                for m in p.iter() {
                    if env.find_impl(tid, &Self::Primitive(m.into()))?.is_none() {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Self::Ref(tr) => match env.trait_of_ref(tr) {
                Some(o) => Ok(env.trait_extends(o, tid)),
                // A constructor trait's reference is matched by name,
                // never expanded.
                None if env.trait_def(tid).is_some_and(|d| d.hole) => {
                    Ok(env.find_impl(tid, t)?.is_some())
                }
                None => {
                    let e = t.lookup_ref(env)?;
                    asked(t, &|| Self::trait_holds(tid, env, &e))
                }
            },
            t => asked(t, &|| Ok(find_impl(env, tid, t)?.is_some())),
        }
    }

    /// Is this a reference to a trait (in `env`)?
    pub fn is_trait_ref(&self, env: &Env) -> bool {
        matches!(self, Self::Ref(tr) if env.trait_of_ref(tr).is_some())
    }

    /// The one typed bound of an open cell (`'a: {a: i64, b: string}`,
    /// `'a: [i64, {a: i64}]`): every value the cell may hold is a value
    /// of it.
    pub fn open_bound(&self, env: &Env) -> Option<Self> {
        let Self::TVar(tv) = self else { return None };
        match &tv.open_cell()?.typed_bounds(env)[..] {
            [b] => Some(b.clone()),
            _ => None,
        }
    }

    /// Whether `self` holds `t`: in a check by bounds as the solver would
    /// relate them, binding nothing; outside one, the relation over decided
    /// types ([`super::holds`]).
    pub fn contains(&self, env: &Env, t: &Self) -> Result<bool> {
        if let Some(fits) = super::bounds::with(|s| s.attempt(env, t, self)) {
            return Ok(fits);
        }
        let r = super::holds::holds(env, self, t);
        if graphix_dbg_bind() {
            eprintln!("CONTAINS {self} >= {t} -> {r:?}");
        }
        r
    }
}

#[cfg(test)]
#[path = "contains_test.rs"]
mod test;

/// A question this thread is asking, popped when the answer is in.
struct Asking<T: 'static>(&'static std::thread::LocalKey<std::cell::RefCell<Vec<T>>>);

impl<T: 'static> Asking<T> {
    fn push(
        key: &'static std::thread::LocalKey<std::cell::RefCell<Vec<T>>>,
        q: T,
    ) -> Self {
        key.with_borrow_mut(|s| s.push(q));
        Asking(key)
    }
}

impl<T: 'static> Drop for Asking<T> {
    fn drop(&mut self) {
        self.0.with_borrow_mut(|s| s.pop());
    }
}

thread_local! {
    /// The impls being tried, each for the trait and the identity of the
    /// type it is tried for ([`find_impl`]).
    static TRYING: std::cell::RefCell<Vec<(TraitId, u128, Arc<ImplDef>)>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// Whether a type implements a trait, being asked ([`Type::trait_holds`]).
    static ASKED: std::cell::RefCell<Vec<(TraitId, u128)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// The impl of `trait_id` for `t`: the impl whose head can be made `t`. An
/// impl's bound can ask the question again of the type it is being tried
/// for (a recursive typedef under a generic impl): met again, it is
/// answered by the impl being tried.
pub(crate) fn find_impl(
    env: &Env,
    trait_id: TraitId,
    t: &Type,
) -> Result<Option<Arc<ImplDef>>> {
    let Some(list) = env.impls_all(trait_id) else { return Ok(None) };
    // An open cell inside `t` could still become anything, and two heads
    // that fit it would each commit a guess; a declared (rigid) cell is a
    // constant, which takes the impl's bounds as a body's call hands a
    // declared variable a bound it needs, so each call checks them.

    if t.has_free() {
        return Ok(None);
    }
    let key = super::holds::identity(env, t);
    let trying = TRYING.with_borrow(|s| {
        s.iter()
            .rev()
            .find(|(id, k, _)| *id == trait_id && *k == key)
            .map(|(.., im)| im.clone())
    });
    if trying.is_some() {
        return Ok(trying);
    }
    let wanted = t.with_deref(|t| t.and_then(Type::resolved_abstract));
    for im in list.iter().filter(|im| !env.impl_hidden(im)) {
        if let (Some(a), Some(b)) = (im.target.resolved_abstract(), wanted)
            && a != b
        {
            continue;
        }
        let head = if im.params.is_empty() {
            im.target.clone()
        } else {
            im.target.reset_tvars()
        };
        let fits = {
            let _trying = Asking::push(&TRYING, (trait_id, key, im.clone()));
            super::bounds::unifies(env, &[(&head, t)])
        };
        if graphix_dbg_bind() {
            eprintln!("FIND-IMPL head={head:?} t={t:?} fits={fits}");
        }
        if fits {
            return Ok(Some(im.clone()));
        }
    }
    if graphix_dbg_bind() {
        eprintln!("FIND-IMPL none for {t:?}");
    }
    Ok(None)
}

#[cfg(test)]
thread_local! {
    static CONTAINS_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static NESTING_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static HEAD_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static VERDICTS_ANSWERED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}
