use super::{
    Added, Asked, Cells, Kept, Left, Polarity, Solving, Use, cells_in, cells_of, copied,
    debug, deep, feeders,
    generalize::{frozen, negative_cells},
    isolated, known, known_mut, map_cells_in, quantified, reads_type, shallow, uses,
    with,
};
use crate::{
    Gc, GcSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, FnArgKind, FnArgType, FnType, Mutability, TVar, Type,
        setops::strictly_identical,
        tvar::{AtLevel, Level, ShortName},
        variance,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// The types of the instance of the scheme `def` that is used as `at`, a
/// decided type: a copy of each of the scheme's cells, fixed, under the
/// address of the cell it is the copy of. An instance is built from its
/// definition's check through this, in whatever task builds it.
pub fn instance(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
) -> Result<AHashMap<usize, TVar>> {
    instance_above(env, def, at, leaves, Level::GENERIC.depth() - 1)
}

/// A use of `t` at the level `at`: a copy of each cell no definition owns
/// (a scheme's variable, a written type's own), every other cell shared.
/// The one rule of what a use copies. What the copy owes is judged by the
/// running check, or, made outside one, by the check of the use.
pub fn instantiate(t: &Type, at: Level) -> Type {
    instantiate_through(t, at, &mut LPooled::take())
}

/// [`instantiate`] through `copies`, the cells copied already: a cell it
/// maps is its copy, any other cell no definition owns is copied into it
/// once, and every other cell is shared, a bound one as its binding.
pub fn instantiate_through(
    t: &Type,
    at: Level,
    copies: &mut AHashMap<usize, TVar>,
) -> Type {
    let t = match copies.is_empty() {
        true => t.clone(),
        false => t.rename_with(copies),
    };
    if !holds_unowned(&t) {
        return t;
    }
    let above = Level::GENERIC.depth() - 1;
    if let Some(t) = with(|s| s.instantiate_into(&t, above, at, copies)) {
        return t;
    }
    let mut s = isolated();
    s.instantiate_into(&t, above, at, copies)
}

/// Whether `t` holds an open cell no definition owns, which a use copies
/// ([`instantiate`]).
pub(crate) fn holds_unowned(t: &Type) -> bool {
    let mut cells = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells.iter().any(|v: &TVar| v.level().is_generic())
}

/// The open cells of `t` a definition owns and does not hold rigid: what
/// its check left undecided.
pub fn undecided_owned(t: &Type) -> SmallVec<[TVar; 4]> {
    let mut cells = SmallVec::new();
    cells_of(t, false, &mut cells);
    cells.retain(|v: &mut TVar| !v.level().is_generic() && v.level().depth() > 0);
    cells
}

/// [`instance`] of a definition no check made generic: each open cell a
/// definition owns is the instance's copy, and one the top level holds is
/// the program's one type.
pub fn instance_of_owned(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
) -> Result<AHashMap<usize, TVar>> {
    instance_above(env, def, at, leaves, Level::TOP.depth())
}

/// Replace `DefaultType::Of(_)` with `DefaultType::Param` on top-level labels
/// of `def` whose defaults `fn_below` skips under `signature == true`.
fn strip_unused_defaults(def: &Type, at: &Type, leaves: &[ArcStr]) -> Option<Type> {
    let (def_owned, at_owned);
    let f = match def {
        Type::Fn(f) => f,
        _ => {
            def_owned = shallow(def);
            let Type::Fn(f) = &def_owned else { return None };
            f
        }
    };
    let g = match at {
        Type::Fn(g) => g,
        _ => {
            at_owned = shallow(at);
            let Type::Fn(g) = &at_owned else { return None };
            g
        }
    };
    let skip = |a: &FnArgType| {
        let FnArgKind::Labeled { name, default: Some(DefaultType::Of(_)) } = &a.kind
        else {
            return false;
        };
        g.args
            .iter()
            .find(|ga| ga.label() == Some(name))
            .is_some_and(|ga| !ga.kind.has_default() || !leaves.contains(name))
    };
    if !f.args.iter().any(skip) {
        return None;
    }
    let mut f = (**f).clone();
    let args: SmallVec<[FnArgType; 4]> = f
        .args
        .iter()
        .map(|a| match skip(a) {
            false => a.clone(),
            true => FnArgType {
                kind: FnArgKind::Labeled {
                    name: a.label().unwrap().clone(),
                    default: Some(DefaultType::Param),
                },
                typ: a.typ.clone(),
            },
        })
        .collect();
    f.args = GcSlice::from_iter(args);
    Some(Type::Fn(Gc::new(f)))
}

/// [`instance`], copying the cells deeper than `above`.
fn instance_above(
    env: &Env,
    def: &Type,
    at: &Type,
    leaves: &[ArcStr],
    above: u32,
) -> Result<AHashMap<usize, TVar>> {
    let mut solving = Solving {
        deriving: true,
        leaves: leaves.iter().cloned().collect(),
        signature: true,
        ..isolated()
    };
    let mut copies = AHashMap::default();
    let stripped = strip_unused_defaults(def, at, leaves);
    let def = stripped.as_ref().unwrap_or(def);
    let one = solving.instantiate_into(def, above, Level::TOP, &mut copies);
    let derived = solving.constrain(env, &one, at).and_then(|()| solving.finish(env));
    solving.release();
    derived.map(|()| copies)
}

/// A type of a generic definition's check as one instance of the
/// definition has it: each of the definition's cells is the instance's
/// (`known`, by the cell's address), and a scheme the type holds beside
/// (a generic definition inside the first) is copied as a scheme, over the
/// instance's cells, the copies added to `known`.
pub fn specialize(t: &Type, known: &mut AHashMap<usize, TVar>) -> Type {
    let mut solving = Solving { scheming: true, ..Solving::default() };
    solving.copy(t, Level::GENERIC.depth() - 1, Level::GENERIC, known)
}

impl Solving {
    /// A copy of `t` no deeper than `at`: each deeper cell gets a twin at
    /// `at` per polarity, joined to it by a bound, and has that one twin
    /// there however often it is copied out. A declared variable has a
    /// twin only where its values flow out.
    pub(super) fn extrude(
        &mut self,
        env: &Env,
        t: &Type,
        pol: Polarity,
        at: Level,
    ) -> Result<Type> {
        ensure_sufficient(|| {
            if self.effective_depth(t) <= at.depth() {
                return Ok(t.clone());
            }
            let twin = |of: &TVar| {
                let _at = AtLevel::enter(at);
                TVar::empty_named(of.name.clone())
            };
            let t = shallow(t);
            match &t {
                Type::TVar(v) => {
                    let key = (v.cell_addr(), pol, at.depth());
                    if let Some((_, level, n)) = self.twins.get(&key)
                        && *level == at
                    {
                        return Ok(Type::TVar(n.clone()));
                    }
                    let keep = |s: &mut Self, n: &TVar| {
                        s.twins.insert(key, (v.clone(), at, n.clone()));
                        s.twinned.push(key)
                    };
                    match (v.is_rigid(), pol) {
                        (true, Polarity::Neg | Polarity::Inv) => Ok(t.clone()),
                        (true, Polarity::Pos) => {
                            if self.sealed {
                                self.sunk.get_or_insert_with(|| v.clone());
                            }
                            debug(|| {
                                let depth = v.level().depth();
                                format!(
                                    "sink of '{} (depth {depth}) at depth {}",
                                    v.name,
                                    at.depth()
                                )
                            });
                            let n = twin(v);
                            keep(self, &n);
                            self.write(v, Kept::Sink(n.clone()));
                            Ok(Type::TVar(n))
                        }
                        (false, _) => {
                            let n = twin(v);
                            keep(self, &n);
                            self.track(v);
                            self.track(&n);
                            let (lower, upper) = (v.cell_lower(), v.cell_above());
                            let link_upper = |s: &mut Self| -> Result<()> {
                                s.write(v, Kept::Upper(Type::TVar(n.clone())));
                                s.sent(&n, v);
                                let mut extruded: SmallVec<[Type; 1]> =
                                    SmallVec::with_capacity(lower.len());
                                for l in lower.iter() {
                                    let el = s.extrude(env, l, Polarity::Pos, at)?;
                                    s.escapes(&el, at)?;
                                    extruded.push(el);
                                }
                                n.with_cell(|c| c.write().lower = extruded);
                                Ok(())
                            };
                            let link_lower = |s: &mut Self| -> Result<()> {
                                let made = if v.is_frozen() {
                                    v.check_frozen_write(None);
                                    false
                                } else {
                                    v.with_cell(|cell| {
                                        let mut c = cell.write();
                                        let made = crate::typ::tvar::decided(&c)
                                            && !crate::typ::tvar::earlier_task(&c)
                                            && !s.keeps(&c);
                                        if made {
                                            c.lower.push(Type::TVar(n.clone()))
                                        }
                                        made
                                    })
                                };
                                if made {
                                    s.note(v, Added::Lower)
                                }
                                s.sent(v, &n);
                                let mut extruded: SmallVec<[Type; 1]> =
                                    SmallVec::with_capacity(upper.len());
                                for u in upper.iter() {
                                    let eu = s.extrude(env, u, Polarity::Neg, at)?;
                                    s.escapes(&eu, at)?;
                                    extruded.push(eu);
                                }
                                for u in extruded.iter() {
                                    if let Type::TVar(u) = u
                                        && !u.is_bound()
                                    {
                                        s.sent(u, &n)
                                    }
                                }
                                n.with_cell(|c| c.write().above.set([], extruded));
                                Ok(())
                            };
                            match pol {
                                Polarity::Pos => link_upper(self)?,
                                Polarity::Neg => link_lower(self)?,
                                Polarity::Inv => {
                                    link_upper(self)?;
                                    link_lower(self)?;
                                }
                            }
                            Ok(Type::TVar(n))
                        }
                    }
                }
                Type::Fn(ft) => {
                    // a default's type is passed out of the function, as its
                    // result is; a parameter whose own type is its default's
                    // goes both ways
                    let mut args: SmallVec<[FnArgType; 4]> =
                        SmallVec::with_capacity(ft.args.len());
                    for a in ft.args.iter() {
                        let arg_pol = match a.kind.default() {
                            Some(DefaultType::Param) => Polarity::Inv,
                            _ => pol.flip(),
                        };
                        let kind = match &a.kind {
                            FnArgKind::Labeled {
                                name,
                                default: Some(DefaultType::Of(d)),
                            } => FnArgKind::Labeled {
                                name: name.clone(),
                                default: Some(DefaultType::Of(
                                    self.extrude(env, d, pol, at)?,
                                )),
                            },
                            kind => kind.clone(),
                        };
                        let typ = self.extrude(env, &a.typ, arg_pol, at)?;
                        args.push(FnArgType { kind, typ });
                    }
                    let vargs = match &ft.vargs {
                        Some(t) => Some(self.extrude(env, t, pol.flip(), at)?),
                        None => None,
                    };
                    let rtype = self.extrude(env, &ft.rtype, pol, at)?;
                    let throws = self.extrude(env, &ft.throws, pol, at)?;
                    Ok(Type::Fn(Gc::new(FnType {
                        args: GcSlice::from_iter(args),
                        vargs,
                        rtype,
                        throws,
                        explicit_throws: ft.explicit_throws,
                        quantifiers: ft.quantifiers.clone(),
                        bounds: ft.bounds.clone(),
                        lambda_ids: ft.lambda_ids.clone(),
                    })))
                }
                Type::ByRef(Mutability::Mut, x) => Ok(Type::ByRef(
                    Mutability::Mut,
                    Gc::new(self.extrude(env, x, Polarity::Inv, at)?),
                )),
                Type::Abstract { id, params } => {
                    let mut out: SmallVec<[Type; 4]> =
                        SmallVec::with_capacity(params.len());
                    for p in params.iter() {
                        out.push(self.extrude(env, p, Polarity::Inv, at)?);
                    }
                    Ok(Type::Abstract { id: *id, params: GcSlice::from_iter(out) })
                }
                Type::App(c, x) => Ok(Type::App(
                    Gc::new(self.extrude(env, c, Polarity::Inv, at)?),
                    Gc::new(self.extrude(env, x, Polarity::Inv, at)?),
                )),
                Type::Ref(r) if !r.params.is_empty() => {
                    let def = r.resolve_peek(env);
                    let meets = def
                        .as_ref()
                        .and_then(|d| variance::meets(env, d))
                        .filter(|ms| ms.len() == r.params.len());
                    let mut out: SmallVec<[Type; 4]> =
                        SmallVec::with_capacity(r.params.len());
                    for (i, p) in r.params.iter().enumerate() {
                        let param_pol = match (def.as_ref(), meets.as_ref()) {
                            (Some(d), Some(ms)) => {
                                let m = ms[i];
                                if !m.walk() {
                                    let co = m.holds() || m.holds_swapped();
                                    let contra = m.held() || m.held_swapped();
                                    match (co, contra) {
                                        (true, true) => Polarity::Inv,
                                        (true, false) | (false, false) => pol,
                                        (false, true) => pol.flip(),
                                    }
                                } else if variance::covariant_in(
                                    env,
                                    d.typ(),
                                    std::slice::from_ref(&d.params()[i].0),
                                ) {
                                    pol
                                } else {
                                    Polarity::Inv
                                }
                            }
                            _ => Polarity::Inv,
                        };
                        out.push(self.extrude(env, p, param_pol, at)?);
                    }
                    Ok(Type::Ref(Gc::new(r.with_params(GcSlice::from_iter(out)))))
                }
                other => {
                    let mut err: Option<anyhow::Error> = None;
                    let rebuilt = other
                        .cow_children(&mut |c| {
                            if err.is_some() {
                                return None;
                            }
                            match self.extrude(env, c, pol, at) {
                                Ok(t) => Some(t),
                                Err(e) => {
                                    err = Some(e);
                                    None
                                }
                            }
                        })
                        .unwrap_or_else(|| other.clone());
                    match err {
                        Some(e) => Err(e),
                        None => Ok(rebuilt),
                    }
                }
            }
        })
    }

    /// A use of the scheme `t`: a copy of it, at the level `at`, with a
    /// cell of its own for each of the scheme's (those deeper than
    /// `above`), bounded as the scheme's are.
    pub fn instantiate(&mut self, t: &Type, above: u32, at: Level) -> Type {
        self.instantiate_into(t, above, at, &mut LPooled::take())
    }

    /// The cell `held`, which a definition's name was given when its
    /// value was compiled, is `value`, the value's type now it is checked:
    /// a read of a generic name is compiled as a cell its instance flows
    /// into, and the name of a block that ends in one, or of a sample of
    /// one, is that instance.
    pub fn name_as(&mut self, held: &Type, value: &Type) {
        if let Type::TVar(v) = &shallow(held)
            && !v.is_bound()
            && !v.is_frozen()
            && !cells_in(value).iter().any(|u| u.same_cell(v))
        {
            debug(|| format!("name '{} as {value}", ShortName(&v.name)));
            v.with_cell(|cell| cell.write().set_binding(Some(value.clone())));
            crate::typ::tvar::prove_ground_by_parts(v);
        }
    }

    /// [`Self::instantiate`], with the instance's cells in `copies`, each
    /// under the address of the scheme's cell it is the copy of: what
    /// reads the definition's types at this instance maps them through it.
    pub fn instantiate_into(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        let outer = std::mem::take(&mut self.copied);
        let outer_parts = self.copied_parts.replace(LPooled::take());
        self.copy_frozen(t, at, copies);
        let t = self.copy(t, above, at, copies);
        // what the definition left to its instances, each once
        let mut done: SmallVec<[Left; 4]> = SmallVec::new();
        while let Some(v) = self.copied.pop() {
            if v.is_frozen() {
                continue;
            }
            let left = v.peek(|c| c.solving.as_ref().map(|k| k.left.clone()));
            for l in left.into_iter().flatten() {
                if done.iter().any(|d| d.same(&l)) {
                    continue;
                }
                match &l {
                    Left::Held(pair) => {
                        let a = self.copy(&pair.0, above, at, copies);
                        let b = self.copy(&pair.1, above, at, copies);
                        self.push_held(a, b, false)
                    }
                    Left::Compared(pair) => {
                        let a = self.copy(&pair.0, above, at, copies);
                        let b = self.copy(&pair.1, above, at, copies);
                        self.compare(a, b, pair.2)
                    }
                    Left::Asked(asked) => {
                        let t = self.copy(&asked.0, above, at, copies);
                        self.asked.push(Gc::new(Asked(
                            t,
                            asked.1.clone(),
                            asked.2.clone(),
                        )))
                    }
                    Left::Single(u) => {
                        self.copy(&Type::TVar(u.clone()), above, at, copies);
                    }
                    // a select that waited on one of the scheme's
                    // variables is the instance's to finish
                    Left::Waiting(of, w) => {
                        let new = self.select_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        let w = self.copy(w, above, at, copies);
                        self.select_wait(new, w)
                    }
                }
                done.push(l)
            }
        }
        self.copied = outer;
        self.copied_parts = outer_parts;
        if !self.deriving && !self.scheming && !at.is_generic() {
            self.mark_return_reads_type(&t);
        }
        t
    }

    /// Settle in `copies`, before the scheme `t` is copied, each of its
    /// variables whose value no instance could change: every value that
    /// reaches it is decided inside the closed definition, or none does.
    /// No parameter of `t`, use, check left to the instances, default or
    /// type naming it inside reaches such a variable; its copy is that
    /// value, so an instance does not copy what the definition made it of.
    fn copy_frozen(&mut self, t: &Type, at: Level, copies: &mut AHashMap<usize, TVar>) {
        if t.is_tvar_free() {
            return;
        }
        let mut reached = Cells::new();
        self.reach(t, &mut reached);
        if !reached.iter().any(quantified) {
            return;
        }
        let mut inputs: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells(t, true, &mut inputs);
        let mut named: SmallVec<[TVar; 4]> = SmallVec::new();
        let inside = |l: &Type, named: &mut SmallVec<[TVar; 4]>| {
            if !matches!(deep(l), Type::TVar(_)) {
                cells_of(l, true, named)
            }
        };
        let closed_proj = |u: &Use, met: bool| {
            met && matches!(
                u,
                Use::Field { write: false, .. }
                    | Use::Index { write: false, .. }
                    | Use::Element { .. }
            )
        };
        for v in reached.iter() {
            v.cell_lower().iter().for_each(|l| negative_cells(l, true, &mut inputs));
            v.cell_above().iter().for_each(|u| inside(u, &mut named));
            let (used, left) = known(v, |k| (k.uses.clone(), k.left.clone()));
            for (u, met, _) in used.iter() {
                if closed_proj(u, *met) {
                    continue;
                }
                u.each(&mut |t| cells_of(t, true, &mut named));
                if let Use::Routed(_, of) = u {
                    of.cells(&mut named)
                }
            }
            for l in left.iter() {
                if !matches!(l, Left::Single(_)) {
                    named.push(v.clone());
                    l.cells(&mut named)
                }
            }
        }
        let barred: AHashSet<usize> =
            inputs.iter().chain(named.iter()).map(|v| v.cell_addr()).collect();
        // every variable of the scheme no input touches, then less each
        // joined to something not in the set, until none is
        // a variable the definition declared is decided by each instance
        let open = |v: &TVar| {
            !quantified(v)
                || self.closing.as_ref().is_some_and(|c| c.contains(&v.cell_addr()))
                || v.is_rigid()
                || (!v.name.starts_with('_') && !copied(v))
                || barred.contains(&v.cell_addr())
                || uses(v).iter().any(|(u, met, _)| !closed_proj(u, *met))
                || known(v, |k| k.made || k.demanded)
                || (reads_type(v) && v.cell_lower().is_empty())
        };
        let mut set: AHashMap<usize, TVar> = reached
            .iter()
            .filter(|v| quantified(v) && !v.is_bound() && !open(v))
            .map(|v| (v.cell_addr(), v.clone()))
            .collect();
        if set.is_empty() {
            return;
        }
        // a flow may be kept by either end, so a variable joined to
        // anything outside the set, either way, could take its values
        let sources = |v: &TVar| -> SmallVec<[TVar; 4]> {
            let mut out = SmallVec::new();
            v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut out));
            v.cell_above().iter().for_each(|u| cells_of(u, true, &mut out));
            out.extend(feeders(v).into_iter().filter(|u| !u.is_bound()));
            out.extend(
                known(v, |k| k.from.clone()).into_iter().filter(|u| !u.is_bound()),
            );
            for l in known(v, |k| k.left.clone()) {
                if let Left::Single(w) = l
                    && !w.is_bound()
                {
                    out.push(w);
                }
            }
            out
        };
        // A flow may be kept by either end (including an upper bound from a
        // barred input cell onto a copied declared variable): any cell in `set`
        // joined in either direction to a cell outside `set` is evicted.
        let mut adj: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> = LPooled::take();
        let mut evict: LPooled<Vec<usize>> = LPooled::take();
        for v in reached.iter() {
            let va = v.cell_addr();
            let v_in = set.contains_key(&va);
            for u in sources(v) {
                let ua = u.cell_addr();
                if ua == va {
                    continue;
                }
                let u_in = set.contains_key(&ua);
                match (v_in, u_in) {
                    (true, true) => {
                        adj.entry(va).or_default().push(ua);
                        adj.entry(ua).or_default().push(va);
                    }
                    (true, false) => evict.push(va),
                    (false, true) => evict.push(ua),
                    (false, false) => (),
                }
            }
        }
        while let Some(a) = evict.pop() {
            if set.remove(&a).is_some()
                && let Some(ns) = adj.get(&a)
            {
                for &u in ns {
                    if set.contains_key(&u) {
                        evict.push(u);
                    }
                }
            }
        }
        // what flows into a feeder is already among the cell's lower bounds
        let mut memo: LPooled<AHashMap<usize, Option<Type>>> = LPooled::take();
        let addrs: SmallVec<[usize; 8]> = set.keys().copied().collect();
        for a in addrs {
            let v = set[&a].clone();
            if copies.contains_key(&a) {
                continue;
            }
            let Some(value) = frozen(&v, &set, &mut memo) else { continue };
            let n = {
                let _at = AtLevel::enter(at);
                TVar::empty_named(v.name.clone())
            };
            // its predicates are judged of the value, as a fixed cell's
            let predicates = |of: SmallVec<[Type; 1]>| -> SmallVec<[Type; 1]> {
                of.into_iter().filter(|c| matches!(c, Type::Bound(_))).collect()
            };
            let (declared, upper) =
                (predicates(v.cell_declared()), predicates(v.cell_upper()));
            let judged = !declared.is_empty() || !upper.is_empty();
            n.with_cell(|cell| {
                let mut c = cell.write();
                c.above.set(declared, upper);
                c.set_binding(Some(value));
            });
            if judged {
                self.judged.push(n.clone())
            }
            copies.insert(a, n);
        }
    }

    /// The copy of the cell `v`, or `v` where it is no deeper than
    /// `above`.
    fn copy_cell(
        &mut self,
        v: &TVar,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> TVar {
        match &self.copy(&Type::TVar(v.clone()), above, at, copies) {
            Type::TVar(n) => n.clone(),
            _ => v.clone(),
        }
    }

    fn copy(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        ensure_sufficient(|| self.copy_in(t, above, at, copies))
    }

    fn copy_in(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        if t.is_tvar_free() {
            return t.clone();
        }
        let mut made: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        let mut parts = self.copied_parts.take();
        let mut own: LPooled<AHashMap<usize, Option<Type>>>;
        let mapped = match parts.as_mut() {
            Some(parts) => &mut **parts,
            None => {
                own = LPooled::take();
                &mut *own
            }
        };
        let closing = self.closing.as_deref();
        let copied = &mut self.copied;
        let t = map_cells_in(
            t,
            &mut |v| {
                if let Some(n) = copies.get(&v.cell_addr()) {
                    return Some(Type::TVar(n.clone()));
                }
                if v.level().depth() <= above
                    || closing.is_some_and(|c| c.contains(&v.cell_addr()))
                {
                    return None;
                }
                let n = {
                    let _at = AtLevel::enter(at);
                    TVar::empty_named(v.name.clone())
                };
                copies.insert(v.cell_addr(), n.clone());
                made.push((v.clone(), n.clone()));
                copied.push(v.clone());
                Some(Type::TVar(n))
            },
            mapped,
            true,
        );
        self.copied_parts = parts;
        // the copy is bounded and fed as the original is
        for (v, n) in made {
            let (lower, declared, mut upper) =
                (v.cell_lower(), v.cell_declared(), v.cell_upper());
            let (fed, sinks, used, from, by_calls) = if v.is_frozen() {
                Default::default()
            } else {
                v.peek(|c| match c.solving.as_ref() {
                    Some(k) => (
                        k.feeders.clone(),
                        k.sinks.clone(),
                        k.uses.clone(),
                        k.from.clone(),
                        k.made,
                    ),
                    None => Default::default(),
                })
            };
            upper.extend(sinks.into_iter().map(Type::TVar));
            let all = |s: &mut Self, ts: &[Type], copies: &mut AHashMap<usize, TVar>| {
                ts.iter().map(|t| s.copy(t, above, at, copies)).collect()
            };
            // a bound that is a cell an input's end settled stays that
            // cell, which a refusal that meets it names the binding of
            let settled = |t: &Type| matches!(t, Type::TVar(u) if u.settled_bottom());
            let (told, upper): (SmallVec<[Type; 1]>, SmallVec<[Type; 1]>) =
                upper.into_iter().partition(settled);
            let orig_lower = lower;
            let mut lower: SmallVec<[Type; 1]> = all(self, &orig_lower, copies);
            let declared: SmallVec<[Type; 1]> = all(self, &declared, copies);
            let mut upper: SmallVec<[Type; 1]> = all(self, &upper, copies);
            upper.extend(told);
            let mut feeds: SmallVec<[TVar; 1]> = SmallVec::new();
            for u in fed.iter() {
                let copied = self.copy(&Type::TVar(u.clone()), above, at, copies);
                match &shallow(&copied) {
                    Type::TVar(w) => feeds.push(w.clone()),
                    Type::Bottom => (),
                    t => {
                        if !lower.iter().any(|l| strictly_identical(l, t)) {
                            lower.push(t.clone())
                        }
                    }
                }
            }
            let sent_from: SmallVec<[TVar; 1]> = from
                .iter()
                .map(|u| copies.get(&u.cell_addr()).cloned().unwrap_or_else(|| u.clone()))
                .collect();
            if !self.has_type_directed
                && declared
                    .iter()
                    .chain(&upper)
                    .any(|b| matches!(b, Type::Bound(Bound::Concrete | Bound::Function)))
            {
                self.has_type_directed = true;
            }
            n.with_cell(|cell| {
                let mut c = cell.write();
                c.lower = lower;
                c.above.set(declared, upper);
                let k = c.solving.get_or_insert_default();
                k.copied = true;
                k.copied_formal = orig_lower.is_empty() && fed.is_empty();
                k.feeders = feeds;
                k.from = sent_from;
                // a call the definition makes makes it in every instance
                k.made = by_calls
            });
            // the copy is used as the original is: what flows into it in
            // this instance meets the same reads and calls
            for (u, met, orig_made) in used.iter() {
                let u = match u {
                    Use::Routed(_, of) if self.scheming => {
                        let of = self.template_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        Use::Routed(usize::MAX, of)
                    }
                    Use::Routed(_, of) => {
                        let new = self.select_copy(of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        self.select_scrutinee(new, Type::TVar(n.clone()));
                        Use::Routed(new, self.selects[new].template.clone())
                    }
                    u => u.map(&mut |t| self.copy(t, above, at, copies)),
                };
                let u = match u {
                    Use::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at: nth,
                        args,
                        out,
                        throws,
                        ..
                    } => Use::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at: nth,
                        args,
                        out,
                        throws,
                        level: at,
                    },
                    u => u,
                };
                let met = *met
                    && !matches!(
                        u,
                        Use::Select(_) | Use::Routed(..) | Use::Method { .. }
                    );
                let made = self.site().or_else(|| orig_made.clone());
                known_mut(&n, |k| k.uses.push((u, met, made)));
            }
            if !self.scheming || v.is_frozen() {
                if !self.scheming {
                    self.track(&n);
                }
                continue;
            }
            let left = v.peek(|c| c.solving.as_ref().map(|k| k.left.clone()));
            for l in left.into_iter().flatten() {
                let l = match l {
                    Left::Held(pair) => Left::Held(Gc::new((
                        self.copy(&pair.0, above, at, copies),
                        self.copy(&pair.1, above, at, copies),
                    ))),
                    Left::Compared(pair) => Left::Compared(Gc::new((
                        self.copy(&pair.0, above, at, copies),
                        self.copy(&pair.1, above, at, copies),
                        pair.2,
                    ))),
                    Left::Asked(asked) => Left::Asked(Gc::new(Asked(
                        self.copy(&asked.0, above, at, copies),
                        asked.1.clone(),
                        asked.2.clone(),
                    ))),
                    Left::Single(u) => {
                        Left::Single(self.copy_cell(&u, above, at, copies))
                    }
                    Left::Waiting(of, w) => {
                        let of = self.template_copy(&of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies)
                        });
                        Left::Waiting(of, self.copy(&w, above, at, copies))
                    }
                };
                known_mut(&n, |k| k.left.push(l))
            }
            known_mut(&n, |k| k.quantified = true);
            n.generalize()
        }
        t
    }
}
