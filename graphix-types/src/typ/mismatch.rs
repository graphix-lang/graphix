use crate::{
    AddrSet, PrintFlag, SourcePosition, TypSlice,
    dbgenv::{graphix_dbg_bind, graphix_dbg_cycle_bt},
    env::{Env, EphemeralKeep, current_abstracts},
    expr::{ModPath, Told},
    format_with_flags,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Brief, CoreTrait, Indiscernible, Open, PinnedNodeSet,
        PinnedPairSet, RigidRef, TVar, TraitId, Type,
        setops::{strictly_identical, union_identical},
        sub,
        trait_dispatch::{Expanded, first_expansion},
        tvar::{
            Cycle, Declared, Fresh, HeldQuantifiers, Level, Toward, UndeclaredBound,
            cycle_toward_tv, settled_cause_note,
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
use std::fmt::Write as _;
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

/// An open cell reaching `b` would form a cycle on unification.
fn open_cell_reaches(a: &Type, b: &Type) -> bool {
    matches!(a, Type::TVar(tv) if !tv.is_bound() && tv.would_cycle(b))
}

/// Whether every bound of the rigid variable `r` admits `t`.
pub(super) fn rigid_admits(r: &RigidRef, env: &Env, t: &Type) -> Result<bool> {
    for c in r.bounds().iter() {
        if !c.reaches_cell(r.slot_addr()) && !c.decided_holds(env, t)? {
            return Ok(false);
        }
    }
    Ok(true)
}

/// Whether every bound of the cell `tv` admits `t`.
pub(super) fn cell_admits(tv: &TVar, env: &Env, t: &Type) -> Result<bool> {
    let target = tv.cell_addr();
    for c in tv.cell_above().iter() {
        if !c.reaches_cell(target) && !c.decided_holds(env, t)? {
            return Ok(false);
        }
    }
    Ok(true)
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
                        | (Type::Bound(Bound::PackData), Type::Bound(Bound::Data))
                        | (Type::Bound(Bound::JsonData), Type::Bound(Bound::PackData))
                        | (Type::Bound(Bound::JsonData), Type::Bound(Bound::Data))
                        | (Type::Bound(Bound::TomlData), Type::Bound(Bound::PackData))
                        | (Type::Bound(Bound::TomlData), Type::Bound(Bound::Data))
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
            if let Type::Rigid(r) = self {
                if !seen.insert(r.slot_addr()) {
                    return Ok(false);
                }
                for own in r.bounds().iter() {
                    if own.implies_inner(env, c, seen)? {
                        return Ok(true);
                    }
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
            if let Type::Ref(rc) = c
                && let Some(tid) = env.trait_of_ref(rc)
            {
                let rigid_self = self.skolemize_free(Level::TOP);
                return rigid_self.bound_implies_trait(env, tid);
            }
            if self.is_predicate()
                || matches!(c, Type::Bound(Bound::Concrete | Bound::Function))
                || (c.is_predicate() && self.holds_unknown(env))
            {
                return Ok(false);
            }
            // the bound holds whatever types the declaring side's variables take
            let rigid_self = self.skolemize_free(Level::TOP);
            c.decided_holds(env, &rigid_self)
        })
    }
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

/// A non-containment report that stays lazy through enclosing `DefGate::close`
/// (so aliases like `'b = 'a` resolve before formatting) and is frozen into
/// `rendered` by [`Self::freeze`] before the check's cell arena drops.
pub struct TypeMismatch {
    rendered: std::sync::OnceLock<CompactString>,
    expected: Type,
    actual: Type,
    _abstracts: Option<EphemeralKeep>,
    apart: Option<(ModPath, SourcePosition, SourcePosition)>,
    kept_bare: bool,
    settled: Option<CompactString>,
    unmet: Option<CompactString>,
    undeclared: Option<UndeclaredBound>,
    held: HeldQuantifiers,
}

impl TypeMismatch {
    fn render(&self) -> CompactString {
        use std::fmt::Write;
        let mut out = CompactString::default();
        self.held.printing(|| {
            format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
                if let Some((passed, takes)) =
                    positional_arity(&self.expected).zip(positional_arity(&self.actual))
                    && passed != takes
                {
                    let s = |n: usize| if n == 1 { "" } else { "s" };
                    let _ = write!(
                        out,
                        "a function taking {takes} argument{} where {passed} argument{} \
                         are passed: ",
                        s(takes),
                        s(passed)
                    );
                }
                let expected = format_compact!("{}", Brief(&self.expected));
                let actual = format_compact!("{}", Brief(&self.actual));
                let _ = write!(out, "type mismatch {expected} does not contain {actual}");
                if self.kept_bare {
                    out.push_str(": a [`Keep(T), null] keeps v as `Keep(v)");
                }
                if expected == actual
                    && let Some((name, p0, p1)) = &self.apart
                {
                    let _ = write!(
                        out,
                        ": the two {name} are different definitions, at {p0} and {p1}"
                    );
                }
                if let Some(note) = &self.settled {
                    let _ = write!(out, ": {note}");
                }
                if let Some(note) = &self.unmet {
                    let _ = write!(out, ": {note}");
                }
                if let Some(note) = &self.undeclared {
                    let _ = write!(out, ": {note}");
                }
            })
        });
        out
    }

    /// Render and cache the message while the check's cell arena is still live.
    pub fn freeze(&self) {
        let _ = self.rendered.get_or_init(|| self.render());
    }
}

impl std::fmt::Display for TypeMismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(s) = self.rendered.get() {
            return f.write_str(s);
        }
        f.write_str(&self.render())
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
            .find(|l| !cell_admits(tv, env, l).unwrap_or(true))?;
        let _msg = super::tvar::Message::enter();
        let within = format_with_flags(
            PrintFlag::ReplacePrims | PrintFlag::StandingHeaders,
            || {
                let mut s = CompactString::default();
                for (i, c) in tv.cell_above().iter().enumerate() {
                    s.push_str(if i == 0 { "" } else { " & " });
                    s.push_str(&format_compact!("{c}"));
                }
                s
            },
        );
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
        Type::Rigid(r)
            if r.declared_here()
                // CR claude for claude: [bug/low] `has_unbound` counts the signature's
                // own rigid variables as open, so the note is dropped when the needed
                // type names another declared variable. `|x: 'a, y: 'b| { let z:
                // Array<'b> = x; z }` is refused with "Array<'b: unbound> does not
                // contain 'a: unbound" and no remedy, though writing `'a: Array<'b>`
                // makes it check, and with `Array<i64>` the message does say what to
                // write. Use `has_free`, which leaves rigid variables out, and still
                // give no note where a variable the needed type names has a bound that
                // reaches this one: under `'b: 'a` the advice `'a: 'b` is itself
                // refused, and `reaches_cell` does not look through a rigid variable's
                // bounds. probe:
                // design/review-2026-12-26/repro/t-typ-print-beyond-bound-names-var.sh
                // (t-typ-print-06)
                && !s.has_unbound()
                && !s.reaches_cell(r.slot_addr()) =>
        {
            Some(UndeclaredBound::new(r, env, &[s]))
        }
        _ => None,
    }
}

/// The note a refusal ends with where a variable of a definition being
/// checked meets an open cell whose bound the variable's own does not imply:
/// the body needs more of it than its signature declares.
fn undeclared_bound_note(env: &Env, s: &Type, t: &Type) -> Option<UndeclaredBound> {
    fn unmet(
        env: &Env,
        declared: &RigidRef,
        open: &TVar,
        seen: &mut PinnedPairSet,
    ) -> Option<UndeclaredBound> {
        open.cell_above()
            .iter()
            .find_map(|c| {
                declared.bounds().iter().find_map(|own| {
                    let mut found = None;
                    go(env, own, c, seen, &mut found);
                    found
                })
            })
            .or_else(|| {
                let target = declared.slot_addr();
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
        seen: &mut PinnedPairSet,
        found: &mut Option<UndeclaredBound>,
    ) -> bool {
        ensure_sufficient(|| {
            if !seen.visit_parts(s, t) {
                return false;
            }
            match (s, t) {
                (Type::Rigid(r), Type::TVar(tv)) | (Type::TVar(tv), Type::Rigid(r))
                    if tv.binding().is_none() =>
                {
                    *found = unmet(env, r, tv, seen);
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
        go(env, s, t, &mut PinnedPairSet::new(), &mut found);
    }
    found
}

/// A type that two or more undecided members of a union could take. Which
/// takes it would follow the order the check relates things in, so the
/// check takes neither: the union is decided where it comes from.
#[derive(Debug)]
pub struct AmbiguousMember {
    fact: CompactString,
}

impl AmbiguousMember {
    pub(super) fn new(s: &[Type], t: &Type, members: &[&Type]) -> anyhow::Error {
        use std::fmt::Write;
        let union = Type::Set(TypSlice::from_iter(s.iter().cloned()));
        if graphix_dbg_bind() {
            eprintln!("AMBIGUOUS {union} <- {t}");
        }
        if graphix_dbg_cycle_bt() {
            eprintln!("AMBIGUOUS\n{}", std::backtrace::Backtrace::force_capture());
        }
        let mut fact = CompactString::default();
        let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
        Declared::current().printing(|| {
            format_with_flags(flags, || {
                let _ = write!(fact, "{} could go to ", Brief(t));
                let _ = write_members(&mut fact, members);
                let _ = write!(
                    fact,
                    " of the union {}, which nothing has decided, and the check \
                     picks none by order",
                    Brief(&union)
                );
            })
        });
        anyhow::Error::new(AmbiguousMember { fact })
    }

    /// The refusal without what to annotate, for a site that names it.
    pub fn fact(&self) -> impl std::fmt::Display + '_ {
        &self.fact
    }
}

impl std::fmt::Display for AmbiguousMember {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}: write the type of what holds that union (a let, a parameter), so its \
             members are decided",
            self.fact
        )
    }
}

impl std::error::Error for AmbiguousMember {}

/// `members` as a refusal lists them: copies of one variable print alike.
fn write_members(f: &mut impl std::fmt::Write, members: &[&Type]) -> std::fmt::Result {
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

/// Whether `self` is a `Type::Rigid` or `Type::TVar` holding a `Data` bound.
fn has_open_data_cell(t: &Type, seen: &mut PinnedNodeSet) -> bool {
    ensure_sufficient(|| match t {
        Type::Rigid(r) => r.requires_any_data(),
        Type::TVar(tv) => {
            if !seen.insert_id(tv.cell_addr()) {
                return false;
            }
            match tv.binding() {
                Some(b) => has_open_data_cell(&b, seen),
                None => tv.requires_any_data(),
            }
        }
        t => {
            if !seen.visit_part(t) {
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
    /// Structural identity pairs walked (surviving fresh `TypArc` allocations from
    /// `lookup_ref_probe` without retaining expanded nodes).
    seen: LPooled<AHashSet<(u128, u128)>>,
    /// Fast pointer-pair dedup before any `Type::Ref` expansion allocates fresh nodes.
    seen_addrs: PinnedPairSet,
    expanded: usize,
}

impl<'a> DataMeet<'a> {
    fn new(env: &'a Env) -> Self {
        Self {
            env,
            own: Default::default(),
            seen: LPooled::take(),
            seen_addrs: PinnedPairSet::new(),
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
            let other = t[1 - i];
            match t[i] {
                Type::Rigid(r) => {
                    return (r.requires_any_data()
                        && !self.own[i].contains(r.name())
                        && (other.holds_fn(self.env) || other.holds_ref(self.env)))
                    .then(|| other.clone());
                }
                Type::TVar(tv) => {
                    return match tv.binding() {
                        Some(b) => {
                            let mut t = t;
                            t[i] = &b;
                            self.walk(t)
                        }
                        None => (tv.requires_any_data()
                            && !self.own[i].contains(&tv.name)
                            && (other.holds_fn(self.env) || other.holds_ref(self.env)))
                        .then(|| other.clone()),
                    };
                }
                _ => continue,
            }
        }
        if self.expanded == 0 {
            if !self.seen_addrs.visit_parts(t[0], t[1]) {
                return None;
            }
        } else {
            let key = (sub::identity(self.env, t[0]), sub::identity(self.env, t[1]));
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
        seen: &mut PinnedPairSet,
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
                if !seen.visit_parts(t0, t1) {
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
    walk(t0, t1, &mut PinnedPairSet::new())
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
                    m.settled = super::tvar::settled_note(env, &[cause]);
                    m.rendered = std::sync::OnceLock::new();
                }
                anyhow::Error::new(m)
            }
            Err(e) => e,
        }
    }

    /// `expected` refusing `actual`, noting the binding an earlier input
    /// settled where a ⊥ its end settled is why.
    pub(crate) fn noting(env: &Env, expected: &Type, actual: &Type) -> anyhow::Error {
        if let Some(e) = Type::dispatch_fn_refusal(env, expected, actual) {
            return e;
        }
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

    // CR claude for claude: [bug/medium] Every mismatch of a check is built here with
    // `kept_bare: false`, `unmet: None` and `apart: None`, and `handle_cells` refuses
    // decided types before `relate_trait` can ask `Type::bound_refusal`. So the `Keep
    // hint, `a bound of its impl is not met`, `the two T are different definitions` and
    // `the impl in module .. is not in its interface (declare ..)` never reach a user
    // whose types are decided: they see `Show does not contain Array<string>` or `T
    // does not contain T`. book/src/modules/interfaces.md promises the last of them for
    // `Show::show(1)`, which says `Show does not contain i64`. Only `contains_mismatch`
    // computes them, and it runs outside a check by bounds. Compute the notes in one
    // constructor when an error leaves the solver and ask `bound_refusal` there for a
    // trait. The pins `keep_hint_at_any_keep_type`, `keep_hint_at_typedef_keep_type`
    // and `filter_map_bare_value_refused` now expect the bare text: restore them, and
    // pin the other notes. probe:
    // design/review-2026-12-26/repro/x-diagnostics-trait-notes-lost.sh
    // (x-diagnostics-04)
    fn refusing(
        expected: &Type,
        actual: &Type,
        settled: Option<CompactString>,
        undeclared: Option<UndeclaredBound>,
    ) -> anyhow::Error {
        anyhow::Error::new(TypeMismatch {
            rendered: std::sync::OnceLock::new(),
            expected: expected.clone(),
            actual: actual.clone(),
            // CR claude for claude: [bug/low] The solver's refusals are built here and
            // never set `apart`, so a call refused over two block-scoped types of one
            // name says only `type mismatch T does not contain T`. `render` already
            // words the note that tells the two definitions apart, and
            // `contains_mismatch` fills it in. Set it here with
            // `same_name_apart(expected, actual)`. probe:
            // design/review-2026-12-26/repro/x-rerun-4-same-name-note.sh (x-rerun-4-07)
            apart: None,
            kept_bare: false,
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
        seen: &mut PinnedNodeSet,
    ) -> Option<TVar> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => walk(&b, into_fns, pick, seen),
                None => pick(tv).then(|| tv.clone()),
            },
            Type::Fn(_) if !into_fns => None,
            t => {
                if !seen.visit_part(t) {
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
    walk(t, into_fns, pick, &mut PinnedNodeSet::new())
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
    /// Whether an open cell of `self` meets, at its place in `t`, a part
    /// holding the cell under a constructor: `self` cannot hold `t` as no
    /// finite type holds itself, and no union of the two would.
    pub fn meets_itself(&self, t: &Self) -> bool {
        fn go(s: &Type, t: &Type, seen: &mut PinnedPairSet) -> bool {
            ensure_sufficient(|| {
                if !seen.visit_parts(s, t) {
                    return false;
                }
                // an open cell stands for its lower bounds too
                match (s, t) {
                    (Type::TVar(tv), t) => match tv.binding() {
                        Some(b) => go(&b, t, seen),
                        None => {
                            (!matches!(t, Type::TVar(u) if u.same_cell(tv))
                                && cycle_toward_tv(tv, t, Toward::Any)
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
        go(self, t, &mut PinnedPairSet::new())
    }

    /// Whether a part of `self` under a constructor is `t`, or holds `t`'s
    /// part at its place in `t`: a value of `t`, or of its part, written
    /// inside one of `self`. An open cell stands for its lower bounds.
    pub fn nests(&self, t: &Self) -> bool {
        fn each(tv: &TVar, f: &mut impl FnMut(&Type) -> bool) -> bool {
            match tv.binding() {
                Some(b) => f(&b),
                None => tv.cell_lower().iter().any(f),
            }
        }
        fn under(s: &Type, t: &Type, inside: bool, seen: &mut PinnedNodeSet) -> bool {
            ensure_sufficient(|| {
                if !seen.visit_node(s) {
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
        fn paired(w: &Type, h: &Type, seen: &mut PinnedPairSet) -> bool {
            ensure_sufficient(|| {
                if !seen.visit_nodes(w, h) {
                    return false;
                }
                match (w, h) {
                    (Type::TVar(tv), h) => each(tv, &mut |w| paired(w, h, seen)),
                    (w, Type::TVar(tv)) => each(tv, &mut |h| paired(w, h, seen)),
                    (w, h) => {
                        under(w, h, false, &mut PinnedNodeSet::new())
                            || any_part_pair(h, w, &mut |h, w| paired(w, h, seen))
                    }
                }
            })
        }
        paired(self, t, &mut PinnedPairSet::new())
    }

    /// A bound cell of `self` that holds lower bounds, a type a use
    /// decided after values were built into it, whose place in `t` does
    /// not reach the cell: the cell, and that part of `t`. The union of
    /// the bounds and the part holds both, where the decided type cannot.
    pub fn decided_part(&self, t: &Self) -> Option<(TVar, Type)> {
        fn go(
            s: &Type,
            t: &Type,
            seen: &mut PinnedPairSet,
            found: &mut Option<(TVar, Type)>,
        ) -> bool {
            ensure_sufficient(|| {
                if !seen.visit_parts(s, t) {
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
        go(self, t, &mut PinnedPairSet::new(), &mut found);
        found
    }

    pub(super) fn contains_mismatch(&self, env: &Env, t: &Self) -> anyhow::Error {
        if open_cell_reaches(self, t) || open_cell_reaches(t, self) {
            return anyhow::Error::new(InfiniteType);
        }
        if let Some(e) = self.discernible_refusal(env, t) {
            return e;
        }
        if let Some(e) = self.trait_refusal(env, t) {
            return e;
        }
        if let Some(e) = Self::dispatch_fn_refusal(env, self, t) {
            return e;
        }
        if let Some(e) = self.uncastable_refusal(env, t) {
            return e;
        }
        anyhow::Error::new(TypeMismatch {
            rendered: std::sync::OnceLock::new(),
            expected: self.clone(),
            actual: t.clone(),
            apart: same_name_apart(self, t),
            kept_bare: kept_bare(env, self, t),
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
        let open = |t: &Type| {
            find_open_cell(t, true, &mut |tv| {
                tv.requires_concrete() || tv.requires_any_data()
            })
            .is_some()
                || t.first_rigid(&|r| r.requires_concrete() || r.requires_any_data())
                    .is_some()
        };
        if !open(self) && !open(t) {
            return None;
        }
        // the open side's own abstract types are the operation's (a tree
        // handle), not the data's: the data's is the other side's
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
            if !minted
                && let Self::Abstract { id, .. } = &a
                && let Some(scope) =
                    env.lexical.typedefs.into_iter().find_map(|(s, m)| {
                        m.into_iter().any(|(_, td)| {
                        matches!(td.typ(), Self::Abstract { id: tid, .. } if tid == id)
                    })
                    .then_some(s)
                    })
                && env.package_root(scope) == "/"
            {
                return Some(anyhow::anyhow!(
                    "{a} has no Cast implementation here: declare `impl Cast for \
                     {a};` in module {}'s interface and implement Cast for it there",
                    crate::written_scope(scope)
                ));
            }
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
        let mut data_seen = PinnedNodeSet::new();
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
        let compares = match CoreTrait::of_id(tid) {
            Some(CoreTrait::Eq) => Some(false),
            Some(CoreTrait::Ord) => Some(true),
            _ => None,
        };
        if let Some(ordered) = compares {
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
                        Self::Rigid(r)
                            if let Some(note) =
                                r.undeclared_needs(env, &[c.clone()]).ok().flatten() =>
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
        // `Eq::eq` and `Ord::cmp` are operators, which test no member
        if compares.is_some() {
            return None;
        }
        // XCR claude for claude: [bug/medium] `Display::fmt(x)` is `"[x]"` (`lower_core_call`),
        // yet a call of it over a union is refused where two members share a runtime form
        // or one is a function, as a call of a user's trait is, though nothing tests the
        // members. The refusal is missed through a second function: `let g = |x: ['q,
        // null]| Display::fmt(x); let f = |x| g(x); f(u)` with `u: [Array<i64>,
        // Array<string>]` passes the check. A release build prints the right answer; a
        // debug build panics in the audit of the instance ("InstanceTypes::copied
        // succeeded but bounds::instance failed"), and so does a generic `Eq` that calls
        // `g(a.0)` when two instances of its type meet. `Impl::check_display_at_union`
        // exists for this refusal alone. D103 left `Display::fmt` as it is, so this is
        // yours to rule. Recommendation: let it take a union as `Eq::eq` and `Ord::cmp`
        // do. The condition above becomes `CoreTrait::structural`, and
        // `check_display_at_union` (about 90 lines) goes. Tried: every shape above then
        // prints what `"[x]"` prints. probe:
        // design/review-2026-12-26/repro/fix27-e-01-display-over-a-union-panics.gx,
        // fix27-e-01-display-helper-in-generic-eq.gx (fix27-e-01)
        // 2026-12-27 claude: Closed in the check, not by a ruling: the refusal was missed
        // because a declared variable's bound (none beside another member of a union, or
        // Ordered, Ord, Array<..>) counted as implying Display, so the need left the
        // function's signature and no caller saw it. It mattered more than the CR says: under
        // the default image cache a RELEASE build failed the instance too, fell back to
        // comparing payloads and answered wrong
        // (rev1228-08-generic-eq-display-helper-warm-start.gx prints false true true on the
        // second run). Type::display_holds and Type::unions_dispatch now ask for Display in
        // the bound, as Eq, Ord and a user's trait always did, or for a bound that admits no
        // union Display::fmt refuses (Number, [i64, string]). Impl::check_display_at_union is
        // gone. Both probes are refused, and the message names the bound and the
        // interpolation. Whether Display::fmt should take unions as Eq::eq does stays a wish,
        // not a bug. Fail without the fix, in lang::traits:
        // display_fmt_of_an_ordered_variable_refused,
        // display_fmt_of_two_declared_arrays_refused,
        // d100_eq_parametric_printing_the_payload_in_a_helper_refused.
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
        if members.len() > 1 {
            return Self::fn_member_refusal(env, &def, t, &members);
        }
        None
    }

    /// When `c` is a non-constructor trait ref and `t` is a multi-member union
    /// whose members all implement `c` (and do not collide or cross) except
    /// that one member is or holds a function, explain why and name the
    /// `select` form that works.
    fn dispatch_fn_refusal(env: &Env, c: &Self, t: &Self) -> Option<anyhow::Error> {
        let Self::Ref(r) = c else { return None };
        let tid = env.trait_of_ref(r)?;
        let def = env.trait_def(tid)?;
        if def.hole || CoreTrait::of_id(tid).is_some_and(CoreTrait::structural) {
            return None;
        }
        let members = Self::dispatch_members_of(env, tid, t).ok()?;
        if members.len() <= 1
            || !members.iter().any(|m| m.dispatch_holds_fn(env))
            || def.self_beyond_receiver(env).is_some()
            || Self::dispatch_collision(env, &members).is_some()
            || Self::dispatch_crossing(env, &members).ok()?.is_some()
            || members.iter().any(|m| !Self::trait_holds(tid, env, m).unwrap_or(false))
        {
            return None;
        }
        Self::fn_member_refusal(env, &def, t, &members)
    }

    fn fn_member_refusal(
        env: &Env,
        def: &crate::env::TraitDef,
        t: &Self,
        members: &[Self],
    ) -> Option<anyhow::Error> {
        let fn_mem = members.iter().find(|m| m.dispatch_holds_fn(env))?;
        let name = &def.name;
        let what = match fn_mem {
            Self::Fn(_) => "is a function",
            _ => "holds a function",
        };
        let fn_count = members.iter().filter(|m| m.dispatch_holds_fn(env)).count();
        let others: SmallVec<[&Self; 4]> =
            members.iter().filter(|m| !m.dispatch_holds_fn(env)).collect();
        if fn_count != 1 || others.is_empty() {
            return Some(anyhow::anyhow!(
                "a {name} call over {} tests each member, and {} {what}, which a \
                 runtime test cannot match",
                Brief(t),
                Brief(fn_mem)
            ));
        }
        let mut arms: LPooled<String> = LPooled::take();
        for other in others {
            let _ = write!(arms, "{} as _ => .., ", Brief(other));
        }
        let fallback = match &def.methods[..] {
            [only] => format_compact!("{name}::{}(f)", only.name),
            _ => format_compact!(".."),
        };
        Some(anyhow::anyhow!(
            "a {name} call over {} tests each member, and {} {what}, which a runtime \
             test cannot match: select on the other members first (`select v {{ \
             {arms}f => {fallback} }}`)",
            Brief(t),
            Brief(fn_mem),
        ))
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
        super::bounds::scoped(|| {
            for im in env.impls_of(tid)?.iter().filter(|im| !im.params.is_empty()) {
                let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                let Some(head) = im.target.reset_tvars_int(&mut known, Fresh::Copy)
                else {
                    continue;
                };
                head.drop_bounds();
                let copies: SmallVec<[TVar; 4]> = im
                    .params
                    .iter()
                    .filter_map(|p| known.get(&p.slot_addr()).cloned())
                    .collect();
                if copies.len() != im.params.len() {
                    continue;
                }
                let Some(taken) = super::bounds::match_head(env, &head, m, &copies)
                else {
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
                        .bounds()
                        .iter()
                        .map(|c| {
                            if subst.is_empty() {
                                c.clone()
                            } else {
                                c.replace_tvars(&subst)
                            }
                        })
                        .collect();
                    if let Self::Rigid(r) = taken
                        && let Some(note) = r.undeclared_needs(env, &above).ok().flatten()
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
                                anyhow::anyhow!(
                                    "{taken} does not implement {name}: {note}"
                                )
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
        })
    }

    /// Why `self ⊇ t` fails when `self` holds an open `Discernible` or
    /// `Ordered` cell and `t` is not that.
    pub fn discernible_refusal(&self, env: &Env, t: &Self) -> Option<anyhow::Error> {
        let (tv, bound) = discernible_cell(self)?;
        let why =
            t.indiscernible(env, Open::Benign, bound == Type::Bound(Bound::Ordered))?;
        Some(t.not_discernible(&bound, &tv.name, &why))
    }
}

#[cfg(test)]
#[path = "mismatch_test.rs"]
mod test;
