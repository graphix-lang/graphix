//! What an input's end settles: the open cells of what it made that a later
//! input can reach, decided as the check decides a cell and marked settled.

use crate::{
    AddrSet, GcSlice,
    env::Env,
    typ::{
        AbstractId, Bound, FnType, TVar, Type,
        setops::strictly_identical,
        tvar::{Fresh, Level, would_cycle_open},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// `below` less each decided bound holding ⊥ in a part that another decided
/// bound contains: it adds no value to a witness (`Array<_>` beside
/// `Array<i64>`). Of two that contain each other the first stays.
fn joined_lower<'a>(env: &Env, below: &'a [Type]) -> Result<LPooled<Vec<&'a Type>>> {
    let holds_bottom = |l: &Type| {
        l.has_bottom()
            && !l.with_deref(|l| matches!(l, Some(Type::Bottom)))
            && !l.has_unbound()
    };
    let mut kept: LPooled<Vec<&Type>> = LPooled::take();
    for (i, l) in below.iter().enumerate() {
        let mut contained = false;
        if below.len() > 1 && holds_bottom(l) {
            for (j, k) in below.iter().enumerate() {
                if j != i
                    && !k.has_unbound()
                    && k.decided_holds(env, l)?
                    && (j < i || !l.decided_holds(env, k)?)
                {
                    contained = true;
                    break;
                }
            }
        }
        if !contained {
            kept.push(l)
        }
    }
    Ok(kept)
}

/// What an open cell settles to ([`TVar::own_witness`]).
enum Witness {
    /// The union of its lower bounds.
    Lower(Type),
    /// A conjunct every other conjunct contains.
    Conjunct(Type),
}

impl Witness {
    /// The witness with a conjunct's generic cells copied and its live
    /// cells shared.
    fn shared(self) -> Type {
        match self {
            Witness::Lower(w) => w,
            Witness::Conjunct(c) => {
                c.reset_tvars_int(&mut LPooled::take(), Fresh::Generic).unwrap_or(c)
            }
        }
    }
}

impl TVar {
    /// [`Self::own_witness`], a conjunct's generic cells copied (a stored
    /// scheme's cells must not join live inference) and its live cells
    /// shared, so it keeps its relations.
    pub(crate) fn witness(&self, env: &Env) -> Result<std::result::Result<Type, bool>> {
        Ok(self.own_witness(env)?.map(Witness::shared))
    }

    /// The union of the cell's lower bounds, else the narrowest conjunct
    /// every other conjunct contains, its cells its own. `Err(true)` when
    /// there is none, `Err(false)` when no conjunct could be one (all
    /// traits or self-referential, or a set only `Singleton` refuses: a
    /// member would do, and no walk here can choose it). Bound and
    /// unbounded cells have none.
    fn own_witness(&self, env: &Env) -> Result<std::result::Result<Witness, bool>> {
        let (cons, below) = {
            let cell = self.cell();
            let cell = cell.read();
            if cell.binding.is_some() || (cell.above.is_empty() && cell.lower.is_empty())
            {
                return Ok(Err(false));
            }
            (SmallVec::<[Type; 1]>::from(cell.above.all()), cell.lower.clone())
        };
        let cell = self.cell();
        if !below.is_empty() {
            if below.iter().any(|l| would_cycle_open(&cell, l)) {
                return Ok(Err(false));
            }
            let below = joined_lower(env, &below)?;
            let w = Type::union(env, &below)?;
            for c in cons.iter() {
                if !c.decided_holds(env, &w)? {
                    return Ok(Err(true));
                }
            }
            return Ok(Ok(Witness::Lower(w)));
        }
        let mut candidates = false;
        'cand: for c in cons.iter() {
            // A trait conjunct is a predicate, not a binding, and a
            // conjunct reaching this cell has no finite witness.
            if c.is_predicate() || c.is_trait_ref(env) || would_cycle_open(&cell, c) {
                continue;
            }
            for o in cons.iter() {
                if !o.decided_holds(env, c)? {
                    // `Singleton` refuses the set, not its members: one of
                    // them may still fit
                    candidates |= !matches!(o, Type::Bound(Bound::Singleton));
                    continue 'cand;
                }
            }
            return Ok(Ok(Witness::Conjunct(c.clone())));
        }
        let type_cons: SmallVec<[Type; 4]> = cons
            .iter()
            .filter(|c| {
                !c.is_predicate() && !c.is_trait_ref(env) && !would_cycle_open(&cell, c)
            })
            .cloned()
            .collect();
        if type_cons.len() > 1
            && let Some(m) = super::bounds::meet_types(env, &type_cons)
            && !would_cycle_open(&cell, &m)
        {
            let mut fits = true;
            for o in cons.iter() {
                if !o.decided_holds(env, &m)? {
                    fits = false;
                    break;
                }
            }
            if fits {
                return Ok(Ok(Witness::Conjunct(m)));
            }
        }
        Ok(Err(candidates))
    }
}

impl Type {
    /// The open cells `self` holds as positions, when each has a lower
    /// bound: a reading of the type ([`Self::frozen`] reads them as their
    /// bounds) that an operation reading it decides by settling them.
    /// `None` when there is none or one has no lower bound.
    pub(crate) fn lowered_cells(&self) -> Option<LPooled<Vec<TVar>>> {
        let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        position_cells(self, &mut cells);
        let mut open: LPooled<Vec<TVar>> = LPooled::take();
        for tv in cells.values().filter(|tv| !tv.is_bound() && !tv.is_rigid()) {
            if tv.cell_lower().is_empty() {
                return None;
            }
            open.push(tv.clone());
        }
        (!open.is_empty()).then_some(open)
    }
}

impl FnType {
    /// Every cell the signature reaches, through bindings and conjuncts,
    /// by address.
    /// [`FnType::reached_cells`] for a type.
    #[doc(hidden)]
    pub fn reached_cells(&self, out: &mut AHashMap<usize, TVar>) {
        let mut nodes: LPooled<AddrSet> = LPooled::take();
        self.for_each_type(&mut |t| reached(t, out, &mut nodes))
    }
}

/// The end of the check of an input (a REPL input, a script, a dynamic
/// load), over `types`, each paired with whether a later input can reach
/// it: every open top-level cell of the input's own they reach settles as
/// a terminal settle does, to ⊥ where nothing bounds it, and is
/// [`CellFact::Settled`], and surviving monomorphic functions are refused
/// when a return holds a type-directed cell settled to ⊥. A scheme's cells
/// stay open, as do a quantifier of a function type they hold and what its
/// bound reaches: each use copies them. Each part is walked once, whichever
/// type reaches it first; a refusal comes with the index of that type.
pub fn settle_input(
    env: &Env,
    types: &[(&Type, bool)],
) -> std::result::Result<(), (usize, anyhow::Error)> {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    let mut nodes: LPooled<AddrSet> = LPooled::take();
    let mut reached: LPooled<Vec<(usize, TVar)>> = LPooled::take();
    let mut walked: LPooled<AHashSet<usize>> = LPooled::take();
    let mut quantifiers: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    let collect_quantifiers =
        |t: &Type,
         walked: &mut AHashSet<usize>,
         quantifiers: &mut AHashMap<usize, TVar>| {
            let mut added: LPooled<Vec<TVar>> = LPooled::take();
            t.quantifiers_seen(true, walked, &mut |_, tv| {
                if let Some(open) = tv.open_cell()
                    && quantifiers.insert(open.cell_addr(), open.clone()).is_none()
                {
                    added.push(open);
                }
            });
            for tv in added.iter() {
                for c in tv.cell_above().iter() {
                    reached_cells(c, quantifiers)
                }
            }
        };
    for (i, (t, _)) in types.iter().enumerate() {
        reach_new(t, i, &mut seen, &mut nodes, &mut reached);
        collect_quantifiers(t, &mut walked, &mut quantifiers);
    }
    let mut k = 0;
    while k < reached.len() {
        let (i, tv) = reached[k].clone();
        k += 1;
        if tv.level() != Level::Top
            || tv.earlier_task()
            || quantifiers.contains_key(&tv.cell_addr())
        {
            continue;
        }
        if !tv.is_bound() && !tv.is_rigid() {
            super::bounds::settle_left(env, &tv).map_err(|e| (i, e))?
        }
        if let Some(b) = tv.binding() {
            collect_quantifiers(&b, &mut walked, &mut quantifiers);
            reach_new(&b, i, &mut seen, &mut nodes, &mut reached);
        }
    }
    let mut bottom_td: LPooled<AddrSet> = LPooled::take();
    for (_, tv) in reached.iter() {
        if tv.level() == Level::Top
            && !tv.earlier_task()
            && !quantifiers.contains_key(&tv.cell_addr())
            && tv
                .cell_above()
                .iter()
                .any(|p| matches!(p, Type::Bound(Bound::Concrete | Bound::Function)))
            && tv
                .binding()
                .is_some_and(|b| b.with_deref(|t| matches!(t, Some(Type::Bottom))))
        {
            bottom_td.insert(tv.cell_addr());
        }
    }
    if !bottom_td.is_empty() {
        let mut fn_seen: LPooled<AddrSet> = LPooled::take();
        let empty: LPooled<AddrSet> = LPooled::take();
        for (i, (t, survives)) in types.iter().enumerate() {
            if *survives {
                check_settled_fn_returns(env, t, &empty, &bottom_td, &mut fn_seen)
                    .map_err(|e| (i, e))?;
            }
        }
    }
    for (_, tv) in reached.iter() {
        if tv.level() == Level::Top
            && !tv.earlier_task()
            && !quantifiers.contains_key(&tv.cell_addr())
        {
            tv.mark_settled();
        }
    }
    Ok(())
}

// CR gemini for gemini: [bug/critical] `check_settled_fn_returns`'s `collect_cells`
// exempts any `bottom_td` (`Concrete`/`Function`) cell occurring syntactically
// anywhere in `ft.args` or `vargs`, even inside inhabited parameters such as
// `[i64, 'a]`, `Array<'a>`, `fn('a) -> i64`, or optional labels. Repro (REPL):
// `let mk = |u| 'a: Concrete + NoError |x: [i64, 'a]| -> 'a str::parse("\"hello\"")$;
// let f = mk(0); let n: i64 = f(1); n + 1` lets `f(1)` type as `Bottom`, assigns it
// to `n: i64`, executes `str::parse` returning `"hello"`, and panics JIT in
// `FusedKernel` (`kernel.rs`). Only exempt a `bottom_td` cell when substituting
// `Type::Bottom` for it renders at least one required parameter uninhabited. (ti-04)
// 2026-12-10 gemini: Updated check_settled_fn_returns to exempt a bottom_td cell only
// when makes_uninhabited(env, &a.typ, addr) holds for at least one required
// (!a.has_default()) parameter, refusing inhabited unions/containers/fns/optional
// labels/vargs/unrelated Bottom; regression tests
// typ::settle::tests::settled_fn_return_only_exempts_uninhabited_required_params and
// lang::repl_inputs::settled_fn_return_inhabited_param_refused.
// 2026-12-12 gemini: Reopened in 2026-12-12 review: [critical/bug]
// `check_settled_fn_returns` (updated in ti-04) leaves three type-soundness holes for
// surviving monomorphic functions holding `Concrete`/`Function` cells settled to
// `Bottom` across REPL inputs or dynamic module loads: (1) `ft.throws` is walked with
// `check_settled_fn_returns` instead of `check_return`, leaking wrong-typed values
// through `catch`; (2) `ft.args`, `DefaultType::Of`, and `ft.vargs` are also walked
// only with `check_settled_fn_returns`, missing covariant callback parameters (`cb:
// fn(v: 'a) -> i64`) and invariant `&mut 'a` parameters; and (3) the
// `makes_uninhabited` exemption is unsound because Graphix lets callers pass
// `never()` or live `&z` over `let z = never()` (and `makes_uninhabited` also
// misclassifies `Type::ByRef` as uninhabited), executing parameter-independent reads
// like `str::parse` at `Bottom` and panicking `FusedKernel` on a `String` in a
// `Scalar(I64)` slot. Remove the `makes_uninhabited` exemption for type-directed
// producer cells, check all covariant/invariant positions (`ft.rtype`, `ft.throws`,
// `DefaultType::Of`, `&mut`, `Abstract`, and callback arguments) in surviving
// monomorphic `FnType`s, and refuse `Type::Bottom` as a runtime cast target in
// `cast_target`/`Type::cast_inner`. probe:
// design/review-2026-12-12/repro/t-settle-settled-fn-soundness.sh
// 2026-12-13 gemini: Eric ruled (2026-12-13): Language Simplification 1 — at
// input/load end in settle.rs, refuse any surviving binding whose type still holds an
// undecided Concrete/Function cell (asking for an annotation), deleting the
// makes_uninhabited / check_settled_fn_returns position-whitelisting heuristic.
/// Whether substituting ⊥ for `target` renders `t` uninhabited.
fn makes_uninhabited(env: &Env, t: &Type, target: usize) -> bool {
    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Inhab {
        Inhabited,
        EmptyWithoutTarget,
        EmptyWithTarget,
    }
    fn go(
        env: &Env,
        t: &Type,
        target: usize,
        tvars: &mut SmallVec<[usize; 4]>,
        defs: &mut SmallVec<[super::TypeDefId; 4]>,
        abs: &mut SmallVec<[AbstractId; 4]>,
    ) -> Inhab {
        if t.tvar_free() {
            return match t {
                Type::Bottom => Inhab::EmptyWithoutTarget,
                Type::Primitive(p) if p.is_empty() => Inhab::EmptyWithoutTarget,
                _ => Inhab::Inhabited,
            };
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::Bottom => Inhab::EmptyWithoutTarget,
            Type::Primitive(p) => match p.is_empty() {
                true => Inhab::EmptyWithoutTarget,
                false => Inhab::Inhabited,
            },
            Type::TVar(v) => {
                let addr = v.cell_addr();
                if addr == target {
                    return Inhab::EmptyWithTarget;
                }
                if tvars.contains(&addr) {
                    return Inhab::Inhabited;
                }
                let Some(b) = v.binding() else { return Inhab::Inhabited };
                tvars.push(addr);
                let res = go(env, &b, target, tvars, defs, abs);
                tvars.pop();
                res
            }
            Type::Set(ms) => {
                let mut saw_target = false;
                for m in ms.iter() {
                    match go(env, m, target, tvars, defs, abs) {
                        Inhab::Inhabited => return Inhab::Inhabited,
                        Inhab::EmptyWithTarget => saw_target = true,
                        Inhab::EmptyWithoutTarget => (),
                    }
                }
                match saw_target {
                    true => Inhab::EmptyWithTarget,
                    false => Inhab::EmptyWithoutTarget,
                }
            }
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                let mut saw_empty = false;
                for c in ts.iter() {
                    match go(env, c, target, tvars, defs, abs) {
                        Inhab::EmptyWithTarget => return Inhab::EmptyWithTarget,
                        Inhab::EmptyWithoutTarget => saw_empty = true,
                        Inhab::Inhabited => (),
                    }
                }
                match saw_empty {
                    true => Inhab::EmptyWithoutTarget,
                    false => Inhab::Inhabited,
                }
            }
            Type::Struct(fs) => {
                let mut saw_empty = false;
                for (_, c, _) in fs.iter() {
                    match go(env, c, target, tvars, defs, abs) {
                        Inhab::EmptyWithTarget => return Inhab::EmptyWithTarget,
                        Inhab::EmptyWithoutTarget => saw_empty = true,
                        Inhab::Inhabited => (),
                    }
                }
                match saw_empty {
                    true => Inhab::EmptyWithoutTarget,
                    false => Inhab::Inhabited,
                }
            }
            Type::Error(e) | Type::ByRef(_, e) => go(env, e, target, tvars, defs, abs),
            Type::Ref(r) => {
                let Some(def) = r.resolve_peek(env) else { return Inhab::Inhabited };
                let key = def.def_key();
                if defs.contains(&key) {
                    return Inhab::Inhabited;
                }
                let body = match r.params.is_empty() && def.params().is_empty() {
                    true => def.typ().clone(),
                    false => {
                        let Some(known) = def.bindings(&r.params) else {
                            return Inhab::Inhabited;
                        };
                        def.typ().replace_tvars(&known)
                    }
                };
                defs.push(key);
                let res = go(env, &body, target, tvars, defs, abs);
                defs.pop();
                res
            }
            Type::Abstract { id, params } => {
                if abs.contains(id) {
                    return Inhab::Inhabited;
                }
                let Some(rep) = env.abstract_reps.get(id) else {
                    return Inhab::Inhabited;
                };
                if rep.params.len() != params.len() {
                    return Inhab::Inhabited;
                }
                let body = rep.instantiate_with(params);
                abs.push(*id);
                let res = go(env, &body, target, tvars, defs, abs);
                abs.pop();
                res
            }
            Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Fn(_)
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::App(..) => Inhab::Inhabited,
        })
    }
    if t.tvar_free() {
        return false;
    }
    let mut tvars = SmallVec::new();
    let mut defs = SmallVec::new();
    let mut abs = SmallVec::new();
    go(env, t, target, &mut tvars, &mut defs, &mut abs) == Inhab::EmptyWithTarget
}

/// Refuse any top-level `Concrete`/`Function` cell settled to ⊥ in the return
/// type of a monomorphic function that survives this input (unless substituting
/// ⊥ for it renders a required parameter of that function uninhabited): a later
/// call through that binding would execute the type-directed read at ⊥.
fn check_settled_fn_returns(
    env: &Env,
    t: &Type,
    param_cells: &AddrSet,
    bottom_td: &AddrSet,
    seen: &mut AddrSet,
) -> anyhow::Result<()> {
    fn check_return(
        env: &Env,
        t: &Type,
        param_cells: &AddrSet,
        bottom_td: &AddrSet,
        ret_seen: &mut AddrSet,
        fn_seen: &mut AddrSet,
    ) -> anyhow::Result<()> {
        if t.tvar_free() {
            return Ok(());
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(v) => {
                let addr = v.cell_addr();
                if !ret_seen.insert(addr) {
                    return Ok(());
                }
                if bottom_td.contains(&addr) && !param_cells.contains(&addr) {
                    super::bounds::refuse_bottom_type_directed(v, true)?;
                }
                if let Some(b) = v.binding() {
                    check_return(env, &b, param_cells, bottom_td, ret_seen, fn_seen)?;
                }
                Ok(())
            }
            Type::Fn(_) => {
                check_settled_fn_returns(env, t, param_cells, bottom_td, fn_seen)
            }
            other => {
                if let Some(n) = other.shared_identity()
                    && !ret_seen.insert(n)
                {
                    return Ok(());
                }
                let mut err = Ok(());
                other.for_each_child(&mut |c| {
                    if err.is_ok() {
                        err = check_return(
                            env,
                            c,
                            param_cells,
                            bottom_td,
                            ret_seen,
                            fn_seen,
                        );
                    }
                });
                err
            }
        })
    }
    if t.tvar_free() {
        return Ok(());
    }
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(v) => {
            if !seen.insert(v.cell_addr()) {
                return Ok(());
            }
            if let Some(b) = v.binding() {
                check_settled_fn_returns(env, &b, param_cells, bottom_td, seen)?;
            }
            Ok(())
        }
        Type::Fn(ft) => {
            if let Some(n) = t.shared_identity()
                && !seen.insert(n)
            {
                return Ok(());
            }
            let mut params: LPooled<AddrSet> = LPooled::take();
            params.extend(param_cells.iter().copied());
            if params.len() < bottom_td.len() {
                for &addr in bottom_td.iter() {
                    if !params.contains(&addr)
                        && ft.args.iter().any(|a| {
                            !a.has_default() && makes_uninhabited(env, &a.typ, addr)
                        })
                    {
                        params.insert(addr);
                    }
                }
            }
            if params.len() < bottom_td.len() {
                let mut ret_seen: LPooled<AddrSet> = LPooled::take();
                if params.len() == param_cells.len() {
                    check_return(
                        env,
                        &ft.rtype,
                        &params,
                        bottom_td,
                        &mut ret_seen,
                        seen,
                    )?;
                } else {
                    let mut sub_seen: LPooled<AddrSet> = LPooled::take();
                    check_return(
                        env,
                        &ft.rtype,
                        &params,
                        bottom_td,
                        &mut ret_seen,
                        &mut sub_seen,
                    )?;
                }
            }
            for a in ft.args.iter() {
                check_settled_fn_returns(env, &a.typ, param_cells, bottom_td, seen)?;
                if let super::FnArgKind::Labeled {
                    default: Some(super::DefaultType::Of(d)),
                    ..
                } = &a.kind
                {
                    check_settled_fn_returns(env, d, param_cells, bottom_td, seen)?;
                }
            }
            if let Some(v) = ft.vargs.as_ref() {
                check_settled_fn_returns(env, v, param_cells, bottom_td, seen)?;
            }
            check_settled_fn_returns(env, &ft.throws, param_cells, bottom_td, seen)
        }
        other => {
            if let Some(n) = other.shared_identity()
                && !seen.insert(n)
            {
                return Ok(());
            }
            let mut err = Ok(());
            other.for_each_child(&mut |c| {
                if err.is_ok() {
                    err = check_settled_fn_returns(env, c, param_cells, bottom_td, seen);
                }
            });
            err
        }
    })
}

/// Visits every cell `t` reaches, through bindings, conjuncts and lower
/// bounds, entering a cell only when `first` says it is met for the first
/// time; `nodes` holds the shared nodes already walked.
fn walk_reached(t: &Type, nodes: &mut AddrSet, first: &mut dyn FnMut(&TVar) -> bool) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if first(tv) {
                let (bound, cons, below) = {
                    let cell = tv.cell();
                    let cell = cell.read();
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                };
                for t in bound.iter().chain(cons.iter()).chain(below.iter()) {
                    walk_reached(t, nodes, first)
                }
            }
        }
        t if t.shared_identity().is_some_and(|n| !nodes.insert(n)) => (),
        Type::Fn(ft) => ft.for_each_type(&mut |t| walk_reached(t, nodes, first)),
        t => t.for_each_child(&mut |c| walk_reached(c, nodes, first)),
    })
}

/// [`reached`], each cell met for the first time pushed with `owner`.
fn reach_new(
    t: &Type,
    owner: usize,
    seen: &mut AddrSet,
    nodes: &mut AddrSet,
    out: &mut Vec<(usize, TVar)>,
) {
    walk_reached(t, nodes, &mut |tv| {
        let new = seen.insert(tv.cell_addr());
        if new {
            out.push((owner, tv.clone()));
        }
        new
    })
}

impl Type {
    /// [`FnType::reached_cells`] for a type.
    #[doc(hidden)]
    pub fn reached_cells(&self, out: &mut AHashMap<usize, TVar>) {
        reached_cells(self, out)
    }

    /// The type variable, first by name, that stands in this type outside
    /// every function type, bound or not (a declaration's variable, whatever
    /// a use has bound it to): a typedef as its expansion, an abstract
    /// type's parameters included. A typedef met again inside itself over
    /// other parameters, or one that does not resolve, stands its
    /// parameters there.
    #[doc(hidden)]
    pub fn variable_outside_functions(&self, env: &Env) -> Option<TVar> {
        let mut out: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.variables_outside_functions(env, &mut out);
        out.values().min_by(|a, b| a.name.cmp(&b.name)).cloned()
    }

    /// Every type variable [`Self::variable_outside_functions`] finds,
    /// keyed by its cell.
    #[doc(hidden)]
    pub(crate) fn variables_outside_functions(
        &self,
        env: &Env,
        out: &mut AHashMap<usize, TVar>,
    ) {
        OutsideFunctions { env, expanding: Expanding::default(), nodes: LPooled::take() }
            .walk(self, out);
    }
}

/// The typedefs a walk is expanding, by key, with their parameters.
#[derive(Default)]
struct Expanding(SmallVec<[(super::TypeDefId, GcSlice<Type>); 4]>);

/// How a walk meets a reference to a typedef ([`Expanding::meets`]).
enum Meeting {
    /// Not being expanded.
    Fresh,
    /// Inside its own expansion over its own parameters.
    Again,
    /// Inside its own expansion over other parameters.
    Grown,
}

impl Expanding {
    fn meets(&self, key: super::TypeDefId, params: &[Type]) -> Meeting {
        match self.0.iter().find(|(k, _)| *k == key) {
            None => Meeting::Fresh,
            Some((_, p))
                if p.len() == params.len()
                    && p.iter()
                        .zip(params.iter())
                        .all(|(p, q)| strictly_identical(p, q)) =>
            {
                Meeting::Again
            }
            Some(_) => Meeting::Grown,
        }
    }
}

/// [`Type::variable_outside_functions`]' walk: each shared composite once.
struct OutsideFunctions<'a> {
    env: &'a Env,
    expanding: Expanding,
    nodes: LPooled<AddrSet>,
}

impl OutsideFunctions<'_> {
    fn walk(&mut self, t: &Type, out: &mut AHashMap<usize, TVar>) {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                out.insert(tv.cell_addr(), tv.clone());
            }
            t if t.shared_identity().is_some_and(|n| !self.nodes.insert(n)) => (),
            Type::Fn(_) => (),
            Type::Ref(tr) => match t.lookup_ref_probe(self.env) {
                Some((key, whole)) => match self.expanding.meets(key, &tr.params) {
                    Meeting::Again => (),
                    Meeting::Grown => tr.params.iter().for_each(|p| self.walk(p, out)),
                    Meeting::Fresh => {
                        self.expanding.0.push((key, tr.params.clone()));
                        self.walk(&whole, out);
                        self.expanding.0.pop();
                    }
                },
                None => tr.params.iter().for_each(|p| self.walk(p, out)),
            },
            t => t.for_each_child(&mut |c| self.walk(c, out)),
        })
    }
}

fn reached_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    reached(t, out, &mut LPooled::take())
}

/// `reached_cells`, each shared composite walked once (`nodes`).
fn reached(t: &Type, out: &mut AHashMap<usize, TVar>, nodes: &mut AddrSet) {
    walk_reached(t, nodes, &mut |tv| out.insert(tv.cell_addr(), tv.clone()).is_none())
}

/// The cells `t` holds as positions, through bindings, never through
/// conjuncts.
#[doc(hidden)]
pub fn position_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    walk_positions(t, &mut LPooled::take(), &mut |tv| {
        out.insert(tv.cell_addr(), tv.clone()).is_none()
    })
}

/// Visits the cells `t` holds as positions, entering a cell's binding
/// only when `first` says the cell is met for the first time; `nodes`
/// holds the shared nodes already walked.
fn walk_positions(
    t: &Type,
    nodes: &mut AHashSet<usize>,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if first(tv)
                && let Some(b) = tv.binding()
            {
                walk_positions(&b, nodes, first)
            }
        }
        t if t.shared_identity().is_some_and(|n| !nodes.insert(n)) => (),
        Type::Fn(ft) => ft.for_each_part(&mut |t, constraint| {
            if !constraint {
                walk_positions(t, nodes, first)
            }
        }),
        t => t.for_each_child(&mut |c| walk_positions(c, nodes, first)),
    })
}

impl Type {
    /// This type fixed for a value to carry: every cell resolved, an open
    /// one to its bounds' witness, else ⊥ (a value minted where the check
    /// left a parameter undecided carries no cell a later check could
    /// still decide).
    pub fn frozen(&self, env: &Env) -> Type {
        /// Each cell's fixed type, by address, with the cell held so a
        /// witness's fresh cell keeps its address for the walk.
        type Memo = AHashMap<usize, (TVar, Type)>;
        /// `None` where nothing beneath holds a cell.
        fn go(t: &Type, env: &Env, memo: &mut Memo) -> Option<Type> {
            crate::stack::ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    let addr = tv.cell_addr();
                    if let Some((_, t)) = memo.get(&addr) {
                        return Some(t.clone());
                    }
                    // a cell met again inside its own binding is ⊥ there
                    memo.insert(addr, (tv.clone(), Type::Bottom));
                    let fixed = |t: Type, memo: &mut Memo| go(&t, env, memo).unwrap_or(t);
                    let r = match tv.binding() {
                        Some(b) => fixed(b, memo),
                        None => match tv.witness(env) {
                            Ok(Ok(w)) => fixed(w, memo),
                            _ => Type::Bottom,
                        },
                    };
                    memo.insert(addr, (tv.clone(), r.clone()));
                    Some(r)
                }
                t => t.cow_children(&mut |c| go(c, env, memo)),
            })
        }
        go(self, env, &mut LPooled::take()).unwrap_or_else(|| self.clone())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Gc;
    use arcstr::literal;
    use triomphe::Arc;

    #[test]
    fn settle_input_settles_and_marks_reached_cells() {
        let env = Env::default();
        let inner = TVar::empty_named(literal!("a1"));
        inner.set_level(Level::Top);
        let leaf = TVar::empty_named(literal!("a2"));
        leaf.set_level(Level::Top);
        inner.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(leaf.clone()))));

        let top = TVar::empty_named(literal!("w"));
        top.set_level(Level::Top);
        top.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(inner.clone()))));

        let t = Type::TVar(top.clone());
        settle_input(&env, &[(&t, true)]).unwrap();

        let Some(Type::Array(ref outer)) = top.binding() else {
            panic!("expected Array binding on top cell, got {:?}", top.binding());
        };
        let Type::TVar(c1) = &**outer else {
            panic!("expected TVar in Array binding, got {outer}");
        };
        let Some(Type::Array(ref nested)) = c1.binding() else {
            panic!("expected inner cell to be settled to Array, got {:?}", c1.binding());
        };
        let Type::TVar(c2) = &**nested else {
            panic!("expected nested TVar in Array binding, got {nested}");
        };
        assert!(c2.settled_bottom());
    }

    #[test]
    fn witness_copies_generic_cells_leaving_scheme_open() {
        let env = Env::default();
        let gen1 = TVar::empty_named(literal!("a1"));
        gen1.set_level(Level::Generic);
        let top = TVar::empty_named(literal!("w"));
        top.set_level(Level::Top);
        top.add_cell_constraint(Type::Array(Gc::new(Type::TVar(gen1.clone()))));

        let w = top.witness(&env).unwrap().unwrap();
        let Type::Array(ref elem) = w else {
            panic!("expected Array witness, got {w}");
        };
        let Type::TVar(copy1) = &**elem else {
            panic!("expected fresh TVar in witness, got {elem}");
        };
        assert!(!copy1.same_cell(&gen1));
        assert!(!gen1.is_bound());
    }

    #[test]
    fn settled_fn_return_shared_across_param_and_top_level_is_refused() {
        use crate::typ::{Bound, FnArgKind, FnArgType, FnType};
        let env = Env::default();
        let a = TVar::empty_named(literal!("a"));
        a.set_level(Level::Top);
        a.add_cell_constraint(Type::Bound(Bound::Concrete));
        let b = TVar::empty_named(literal!("b"));
        b.set_level(Level::Top);
        b.add_cell_constraint(Type::Bound(Bound::Concrete));

        let shared_g = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([]),
            vargs: None,
            rtype: Type::TVar(a.clone()),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let wrapper = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("y")) },
                typ: Type::TVar(a.clone()),
            }]),
            vargs: None,
            rtype: shared_g.clone(),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let keep_b = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("z")) },
                typ: Type::TVar(b.clone()),
            }]),
            vargs: None,
            rtype: Type::TVar(b.clone()),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let pair = Type::Tuple(GcSlice::from_iter([wrapper, shared_g, keep_b]));
        assert!(settle_input(&env, &[(&pair, true)]).is_err());
    }

    #[test]
    fn witness_meets_overlapping_type_conjuncts() {
        use crate::typ::{Bound, cast::tests::parsed};
        let (env, _) = crate::typ::cast::tests::typed(
            &[
                ("Int", "[i32, i64, u32, u64, v32, v64, z32, z64]"),
                ("Real", "[f32, f64, decimal]"),
                ("Number", "[Int, Real]"),
            ],
            "null",
        );
        let tv = TVar::empty_named(literal!("v"));
        tv.set_level(Level::Top);
        tv.add_cell_constraint(Type::Bound(Bound::Concrete));
        tv.add_cell_constraint(Type::Bound(Bound::NoError));
        tv.add_cell_constraint(parsed(&env, "Number"));
        tv.add_cell_constraint(parsed(&env, "[i64, string]"));
        let w = tv.witness(&env).unwrap().unwrap();
        assert_eq!(w, Type::Primitive(netidx_value::Typ::I64.into()));
    }

    #[test]
    fn settled_fn_return_only_exempts_uninhabited_required_params() {
        use crate::typ::{Bound, DefaultType, FnArgKind, FnArgType, FnType};
        use netidx_value::Typ;
        let env = Env::default();
        let make_fn = |args: Vec<FnArgType>, vargs: Option<Type>, ret: Type| {
            Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter(args),
                vargs,
                rtype: ret,
                quantifiers: Arc::from_iter([]),
                throws: Type::Bottom,
                explicit_throws: false,
                lambda_ids: Default::default(),
            }))
        };
        let fresh_td = || {
            let a = TVar::empty_named(literal!("a"));
            a.set_level(Level::Top);
            a.add_cell_constraint(Type::Bound(Bound::Concrete));
            a
        };
        let i64_ty = Type::Primitive(Typ::I64.into());
        // Inhabited parameter shapes containing `'a` must NOT exempt `'a`.
        let mk_union =
            |a: &Type| Type::Set(GcSlice::from_iter([i64_ty.clone(), a.clone()]));
        let mk_array = |a: &Type| Type::Array(Gc::new(a.clone()));
        let mk_fn = |a: &Type| {
            make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: a.clone(),
                }],
                None,
                i64_ty.clone(),
            )
        };
        let builders: [&dyn Fn(&Type) -> Type; 3] = [&mk_union, &mk_array, &mk_fn];
        for mk_param in builders {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: mk_param(&ta),
                }],
                None,
                ta.clone(),
            );
            assert!(
                settle_input(&env, &[(&f, true)]).is_err(),
                "expected refusal for inhabited param in {f}"
            );
        }
        // Optional labeled param and vargs must NOT exempt `'a`.
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Labeled {
                        name: literal!("x"),
                        default: Some(DefaultType::Param),
                    },
                    typ: ta.clone(),
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(vec![], Some(ta.clone()), ta.clone());
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        // Unrelated `Bottom` param must NOT exempt `'a`.
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::Bottom,
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        // Product containing `'a` renders the required param uninhabited and is exempted.
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::Tuple(GcSlice::from_iter([ta.clone(), i64_ty.clone()])),
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_ok());
        }
    }
}
