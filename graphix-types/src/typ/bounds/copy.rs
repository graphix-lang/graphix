use super::{
    Added, Asked, Cells, Kept, Left, Polarity, Solving, Use, cells_in, cells_of, copied,
    debug, deep, feeders,
    generalize::{frozen, negative_cells},
    isolated, known, known_mut, quantified, reads_type,
    select::SelectCopyKey,
    shallow, uses, with,
};
use crate::{
    TypArc, TypSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, FnArgKind, FnArgType, FnType, Mutability, PinnedNodeMap,
        SchemeBind, SchemeGraph, SchemeGraphId, SchemeLeft, SchemeRef, SchemeRemapMap,
        SchemeUse, TVar, Type,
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
use triomphe::Arc;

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
    instantiate_through_with(t, at, copies, &mut LPooled::take())
}

/// [`instantiate_through`], chasing any scheme remaps in `schemes` before
/// instantiating remaining `Type::Scheme` slots.
pub fn instantiate_through_with(
    t: &Type,
    at: Level,
    copies: &mut AHashMap<usize, TVar>,
    schemes: &mut SchemeRemapMap,
) -> Type {
    let t = match copies.is_empty() && schemes.is_empty() {
        true => t.clone(),
        false => t.rename_with(copies),
    };
    if !holds_unowned(&t) {
        return t;
    }
    let above = Level::GENERIC.depth() - 1;
    if let Some(t) = with(|s| s.instantiate_into_with(&t, above, at, copies, schemes)) {
        return t;
    }
    let mut s = isolated();
    let out = s.instantiate_into_with(&t, above, at, copies, schemes);
    for v in &s.cells {
        v.try_write(|c| {
            if let Some(k) = &mut c.solving {
                k.listed = false;
            }
        });
    }
    out
}

/// Whether `t` holds an open cell or sealed scheme variable no definition owns,
/// which a use copies ([`instantiate`]).
pub(crate) fn holds_unowned(t: &Type) -> bool {
    if t.has_scheme() {
        return true;
    }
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
    f.args = TypSlice::from_iter(args);
    Some(Type::Fn(TypArc::new(f)))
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
    specialize_with(t, known, &mut LPooled::take())
}

/// [`specialize`], sharing `schemes` across multiple types of the same
/// instance so nested sealed `SchemeGraph`s specialize once and keep one
/// shared `Arc<SchemeGraph>` identity across every row of the instance.
pub fn specialize_with(
    t: &Type,
    known: &mut AHashMap<usize, TVar>,
    schemes: &mut SchemeRemapMap,
) -> Type {
    let mut solving = Solving { scheming: true, ..Solving::default() };
    let mut selects: LPooled<AHashMap<SelectCopyKey, usize>> = LPooled::take();
    let out = solving.copy_with(
        t,
        None,
        Level::GENERIC.depth() - 1,
        Level::GENERIC,
        known,
        schemes,
        &mut selects,
    );
    solving.flush_copied_from(known);
    out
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
        self.extrude_in(env, t, pol, at, &mut LPooled::take())
    }

    fn extrude_in(
        &mut self,
        env: &Env,
        t: &Type,
        pol: Polarity,
        at: Level,
        graphs: &mut SchemeRemapMap,
    ) -> Result<Type> {
        ensure_sufficient(|| {
            if self.effective_depth(t) <= at.depth() {
                return Ok(t.clone());
            }
            let twin_named = |name: &ArcStr| {
                let _at = AtLevel::enter(at);
                TVar::empty_named(name.clone())
            };
            let t = shallow(t);
            match &t {
                Type::Scheme(sr) => {
                    if let Some(remap) = graphs.get(&sr.graph.id()) {
                        return Ok(if remap.is_identity(&sr.graph) {
                            Type::Scheme(sr.clone())
                        } else {
                            Type::Scheme(remap.map_ref(sr))
                        });
                    }
                    if !sr.has_external_vars() {
                        return Ok(t.clone());
                    }
                    let mut err: Option<anyhow::Error> = None;
                    let ng = SchemeGraph::map_types(
                        &sr.graph,
                        &mut |sub, gmap| {
                            if err.is_some() {
                                return None;
                            }
                            match self.extrude_in(env, sub, Polarity::Inv, at, gmap) {
                                Ok(nt) if !strictly_identical(&nt, sub) => Some(nt),
                                Ok(_) => None,
                                Err(e) => {
                                    err = Some(e);
                                    None
                                }
                            }
                        },
                        graphs,
                    );
                    if let Some(e) = err {
                        return Err(e);
                    }
                    Ok(match ng {
                        Some(ng) => Type::Scheme(SchemeRef {
                            graph: ng,
                            slot: sr.slot,
                            name: sr.name.clone(),
                        }),
                        None => t.clone(),
                    })
                }
                Type::Rigid(r) => match pol {
                    Polarity::Neg | Polarity::Inv => Ok(t.clone()),
                    Polarity::Pos => {
                        let key = (r.id(), at.depth());
                        if let Some((level, n)) = self.rigid_twins.get(&key)
                            && *level == at
                        {
                            return Ok(Type::TVar(n.clone()));
                        }
                        debug(|| {
                            let depth = r.level().depth();
                            format!(
                                "sink of '{} (depth {depth}) at depth {}",
                                r.name(),
                                at.depth()
                            )
                        });
                        let n = twin_named(r.name());
                        if self.sealed {
                            self.sunk.get_or_insert_with(|| (r.clone(), n.clone()));
                        }
                        self.rigid_twins.insert(key, (at, n.clone()));
                        self.rigid_twinned.push(key);
                        self.add_rigid_sink(r.id(), n.clone());
                        Ok(Type::TVar(n))
                    }
                },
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
                    let n = twin_named(&v.name);
                    keep(self, &n);
                    self.track(v);
                    self.track(&n);
                    let (lower, upper) = (v.cell_lower(), v.cell_above());
                    let link_upper = |s: &mut Self,
                                      graphs: &mut SchemeRemapMap|
                     -> Result<()> {
                        s.write(v, Kept::Upper(Type::TVar(n.clone())));
                        s.sent(&n, v);
                        let mut extruded: SmallVec<[Type; 1]> =
                            SmallVec::with_capacity(lower.len());
                        for l in lower.iter() {
                            let el = s.extrude_in(env, l, Polarity::Pos, at, graphs)?;
                            s.escapes(&el, at)?;
                            extruded.push(el);
                        }
                        for el in extruded.iter() {
                            s.note_lower_negatives(&n, el);
                        }
                        n.write_cell(|c| c.lower = extruded);
                        Ok(())
                    };
                    let link_lower = |s: &mut Self,
                                      graphs: &mut SchemeRemapMap|
                     -> Result<()> {
                        let made = if v.is_owned() {
                            v.try_write(|c| c.lower.push(Type::TVar(n.clone()))).is_some()
                        } else {
                            v.decide(|| Some(Type::TVar(n.clone())));
                            false
                        };
                        if made {
                            s.note(v, Added::Lower)
                        }
                        s.sent(v, &n);
                        let mut extruded: SmallVec<[Type; 1]> =
                            SmallVec::with_capacity(upper.len());
                        for u in upper.iter() {
                            let eu = s.extrude_in(env, u, Polarity::Neg, at, graphs)?;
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
                        n.write_cell(|c| c.above.set([], extruded));
                        Ok(())
                    };
                    match pol {
                        Polarity::Pos => link_upper(self, graphs)?,
                        Polarity::Neg => link_lower(self, graphs)?,
                        Polarity::Inv => {
                            link_upper(self, graphs)?;
                            link_lower(self, graphs)?;
                        }
                    }
                    Ok(Type::TVar(n))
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
                                    self.extrude_in(env, d, pol, at, graphs)?,
                                )),
                            },
                            kind => kind.clone(),
                        };
                        let typ = self.extrude_in(env, &a.typ, arg_pol, at, graphs)?;
                        args.push(FnArgType { kind, typ });
                    }
                    let vargs = match &ft.vargs {
                        Some(t) => {
                            Some(self.extrude_in(env, t, pol.flip(), at, graphs)?)
                        }
                        None => None,
                    };
                    let rtype = self.extrude_in(env, &ft.rtype, pol, at, graphs)?;
                    let throws = self.extrude_in(env, &ft.throws, pol, at, graphs)?;
                    Ok(Type::Fn(TypArc::new(FnType {
                        args: TypSlice::from_iter(args),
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
                    TypArc::new(self.extrude_in(env, x, Polarity::Inv, at, graphs)?),
                )),
                Type::Abstract { id, params } => {
                    let mut out: SmallVec<[Type; 4]> =
                        SmallVec::with_capacity(params.len());
                    for p in params.iter() {
                        out.push(self.extrude_in(env, p, Polarity::Inv, at, graphs)?);
                    }
                    Ok(Type::Abstract { id: *id, params: TypSlice::from_iter(out) })
                }
                Type::App(c, x) => Ok(Type::App(
                    TypArc::new(self.extrude_in(env, c, Polarity::Inv, at, graphs)?),
                    TypArc::new(self.extrude_in(env, x, Polarity::Inv, at, graphs)?),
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
                        out.push(self.extrude_in(env, p, param_pol, at, graphs)?);
                    }
                    Ok(Type::Ref(TypArc::new(r.with_params(TypSlice::from_iter(out)))))
                }
                other => {
                    let mut err: Option<anyhow::Error> = None;
                    let rebuilt = other
                        .cow_children(&mut |c| {
                            if err.is_some() {
                                return None;
                            }
                            match self.extrude_in(env, c, pol, at, graphs) {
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
            && !cells_in(value).iter().any(|u| u.same_cell(v))
        {
            debug(|| format!("name '{} as {value}", ShortName(&v.name)));
            v.try_write(|c| c.set_binding(Some(value.clone())));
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
        self.instantiate_into_with(t, above, at, copies, &mut LPooled::take())
    }

    pub(crate) fn instantiate_into_with(
        &mut self,
        t: &Type,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
    ) -> Type {
        let outer = std::mem::take(&mut self.copied);
        let outer_schemes = std::mem::take(&mut self.copied_schemes);
        let outer_scheme_from = std::mem::take(&mut self.pending_scheme_from);
        let outer_var_from = std::mem::take(&mut self.pending_var_from);
        let outer_parts = self.copied_parts.replace(PinnedNodeMap::new());
        let mut copied_selects: LPooled<AHashMap<SelectCopyKey, usize>> = LPooled::take();
        self.copy_frozen(t, at, copies);
        let t = self.copy_with(t, None, above, at, copies, schemes, &mut copied_selects);
        // what the definition left to its instances, each once
        let mut done: SmallVec<[Left; 4]> = SmallVec::new();
        let mut done_schemes: LPooled<AHashSet<(SchemeGraphId, u32)>> = LPooled::take();
        // CR claude for claude: [bug/medium] Copying a function's scheme also runs the
        // checks left by a generic helper defined inside it, with the helper's
        // parameter fed by nothing. A comparison or a waiting select in the helper that
        // also reads the outer function's declared variable is left on that variable
        // too, so each call of the outer function follows it here, copies the helper's
        // own quantified cells and judges them empty. `let f = 'a: Discernible |x: 'a,
        // y: 'a| { let g = |p| [p, null] == [x]; g(y) }; f("k", "k")` is refused at the
        // call, "cannot compare Array<null> with Array<string>", even if `g` is never
        // called; it passes with `|x, y|` or with the comparison written in place of
        // `g`. A helper that selects on `(x, p)` passes the check and fails the build:
        // `let f = |x: 'a, l: Array<i64>| { let g = |p| select (x, p) { (_, 1) => 1,
        // (_, n) => n }; array::map(l, g) }; f("k", [1, 2])` is refused, "an instance
        // at fn(x: i64) -> i64 throws _ of a definition typed fn(p: _) -> i64", and
        // where `g` is called by name a debug build panics in `audit_derive`.
        // `GRAPHIX_BOUNDS_DEBUG=cells` shows the call of `f` fixing the helper's cells
        // to `null` and `_`. A check should be left to the instances of the innermost
        // scheme whose cells it reads: a use of `g` inside `f` leaves its own copy,
        // with the parameter fed, for `f`'s instances to judge, so an instance of `f`
        // needs neither `g`'s quantified cells nor `g`'s checks. probe:
        // design/review-2026-12-26/repro/x-typecheck-generics-nested-helper-check-refuses.sh
        // (x-typecheck-generics-02)
        while !self.copied.is_empty() || !self.copied_schemes.is_empty() {
            while let Some(v) = self.copied.pop() {
                let left = v.peek(|c| c.solving.as_ref().map(|k| k.left.clone()));
                for l in left.into_iter().flatten() {
                    if done.iter().any(|d| d.same(&l)) {
                        continue;
                    }
                    match &l {
                        Left::Held(pair) => {
                            let a = self.copy_with(
                                &pair.0,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            let b = self.copy_with(
                                &pair.1,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.push_held(a, b, false)
                        }
                        Left::Compared(pair) => {
                            let a = self.copy_with(
                                &pair.0,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            let b = self.copy_with(
                                &pair.1,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.compare(a, b, pair.2)
                        }
                        Left::Asked(asked) => {
                            let t = self.copy_with(
                                &asked.0,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.asked.push(Arc::new(Asked(
                                t,
                                asked.1.clone(),
                                asked.2.clone(),
                            )))
                        }
                        Left::Single(u) => {
                            self.copy_with(
                                &Type::TVar(u.clone()),
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                        }
                        // a select that waited on one of the scheme's
                        // variables is the instance's to finish
                        Left::Waiting(of, w) => {
                            let mut nested_selects: LPooled<
                                AHashMap<SelectCopyKey, usize>,
                            > = LPooled::take();
                            let new = self.select_copy_dedup(
                                of,
                                &mut copied_selects,
                                &mut |s, v| {
                                    s.copy_cell(
                                        v,
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        &mut nested_selects,
                                    )
                                },
                            );
                            for (k, v) in nested_selects.drain() {
                                copied_selects.entry(k).or_insert(v);
                            }
                            let w = self.copy_with(
                                w,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.select_wait(new, w)
                        }
                    }
                    done.push(l)
                }
            }
            while let Some((graph, slot_idx)) = self.copied_schemes.pop() {
                let gid = graph.id();
                let left_indices = graph.slots[slot_idx as usize].left.clone();
                for li in left_indices {
                    if !done_schemes.insert((gid, li)) {
                        continue;
                    }
                    match &graph.left[li as usize] {
                        SchemeLeft::Held(a, b) => {
                            let a = self.copy_with(
                                a,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            let b = self.copy_with(
                                b,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.push_held(a, b, false);
                        }
                        SchemeLeft::Compared(a, b, ord) => {
                            let a = self.copy_with(
                                a,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            let b = self.copy_with(
                                b,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.compare(a, b, *ord);
                        }
                        SchemeLeft::Asked(t, preds, name) => {
                            let t = self.copy_with(
                                t,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            let preds: SmallVec<[Type; 1]> = preds
                                .iter()
                                .map(|p| {
                                    self.copy_with(
                                        p,
                                        Some(&graph),
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        &mut copied_selects,
                                    )
                                })
                                .collect();
                            self.asked.push(Arc::new(Asked(t, preds, name.clone())));
                        }
                        SchemeLeft::Single(b) => {
                            let _ = self.copy_scheme_bind(
                                b,
                                &graph,
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                        }
                        SchemeLeft::Waiting(of, w) => {
                            let mut nested_selects: LPooled<
                                AHashMap<SelectCopyKey, usize>,
                            > = LPooled::take();
                            let new = self.select_copy_scheme_dedup(
                                of,
                                &mut copied_selects,
                                &mut (&mut *copies, &mut *schemes, &mut nested_selects),
                                |s, (copies, schemes, selects), ty| {
                                    s.copy_with(
                                        ty,
                                        Some(&graph),
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        selects,
                                    )
                                },
                                |s, (copies, schemes, selects), b| {
                                    s.copy_scheme_bind_cell(
                                        b, &graph, above, at, copies, schemes, selects,
                                    )
                                },
                            );
                            for (k, v) in nested_selects.drain() {
                                copied_selects.entry(k).or_insert(v);
                            }
                            let w = self.copy_with(
                                w,
                                Some(&graph),
                                above,
                                at,
                                copies,
                                schemes,
                                &mut copied_selects,
                            );
                            self.select_wait(new, w);
                        }
                    }
                }
            }
        }
        self.flush_copied_from(copies);
        self.copied = outer;
        self.copied_schemes = outer_schemes;
        self.pending_scheme_from = outer_scheme_from;
        self.pending_var_from = outer_var_from;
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
            // its predicates and trait bounds are judged of the value, as a fixed cell's
            let predicates = |of: SmallVec<[Type; 1]>| -> SmallVec<[Type; 1]> {
                of.into_iter()
                    .filter(|c| matches!(c, Type::Bound(_) | Type::Ref(_)))
                    .collect()
            };
            let (declared, upper) =
                (predicates(v.cell_declared()), predicates(v.cell_upper()));
            let judged = !declared.is_empty() || !upper.is_empty();
            n.write_cell(|c| {
                c.above.set(declared, upper);
                c.set_binding(Some(value));
            });
            if judged {
                self.judged.push(n.clone())
            }
            if !known(&v, |k| k.left.is_empty()) {
                self.copied.push(v.clone());
            }
            copies.insert(a, n);
        }
    }

    /// The copy of the cell `v`, or `v` where it is no deeper than
    /// `above`.
    #[allow(clippy::too_many_arguments)]
    fn copy_cell(
        &mut self,
        v: &TVar,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
        copied_selects: &mut AHashMap<SelectCopyKey, usize>,
    ) -> TVar {
        match &self.copy_with(
            &Type::TVar(v.clone()),
            None,
            above,
            at,
            copies,
            schemes,
            copied_selects,
        ) {
            Type::TVar(n) => n.clone(),
            _ => v.clone(),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn copy_scheme_bind(
        &mut self,
        b: &SchemeBind,
        graph: &Arc<SchemeGraph>,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
        copied_selects: &mut AHashMap<SelectCopyKey, usize>,
    ) -> Type {
        match b {
            SchemeBind::Local(idx) => self.copy_with(
                &Type::Local(*idx),
                Some(graph),
                above,
                at,
                copies,
                schemes,
                copied_selects,
            ),
            SchemeBind::External(t) => {
                self.copy_with(t, Some(graph), above, at, copies, schemes, copied_selects)
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn copy_scheme_bind_cell(
        &mut self,
        b: &SchemeBind,
        graph: &Arc<SchemeGraph>,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
        copied_selects: &mut AHashMap<SelectCopyKey, usize>,
    ) -> TVar {
        let t =
            self.copy_scheme_bind(b, graph, above, at, copies, schemes, copied_selects);
        if let Type::TVar(tv) = &t {
            return tv.clone();
        }
        let tv = {
            let _at = AtLevel::enter(at);
            TVar::default()
        };
        tv.write_cell(|c| c.set_binding(Some(t)));
        tv
    }

    #[allow(clippy::too_many_arguments)]
    fn copy_with(
        &mut self,
        t: &Type,
        cur_graph: Option<&Arc<SchemeGraph>>,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
        copied_selects: &mut AHashMap<SelectCopyKey, usize>,
    ) -> Type {
        ensure_sufficient(|| {
            self.copy_in(t, cur_graph, above, at, copies, schemes, copied_selects)
        })
    }

    #[allow(clippy::too_many_arguments)]
    fn copy_in(
        &mut self,
        t: &Type,
        cur_graph: Option<&Arc<SchemeGraph>>,
        above: u32,
        at: Level,
        copies: &mut AHashMap<usize, TVar>,
        schemes: &mut SchemeRemapMap,
        copied_selects: &mut AHashMap<SelectCopyKey, usize>,
    ) -> Type {
        if t.is_tvar_free() {
            return t.clone();
        }
        let mut made: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        let mut made_schemes: SmallVec<[(Arc<SchemeGraph>, u32, TVar); 4]> =
            SmallVec::new();
        let mut parts = if cur_graph.is_none() { self.copied_parts.take() } else { None };
        let mut own;
        let mapped = match parts.as_mut() {
            Some(parts) => parts,
            None => {
                own = PinnedNodeMap::new();
                &mut own
            }
        };
        let closing = self.closing.as_deref();
        let scheming = self.scheming;
        let copied = &mut self.copied;
        let copied_schemes = &mut self.copied_schemes;
        let judged = &mut self.judged;

        fn instantiate_scheme_slot(
            sr: &SchemeRef,
            at: Level,
            copies: &mut AHashMap<usize, TVar>,
            schemes: &SchemeRemapMap,
            made_schemes: &mut SmallVec<[(Arc<SchemeGraph>, u32, TVar); 4]>,
            copied_schemes: &mut Vec<(Arc<SchemeGraph>, u32)>,
            judged: &mut Vec<TVar>,
        ) -> TVar {
            let orig_name = &sr.name;
            let mut cur = sr.clone();
            loop {
                if let Some(n) = copies.get(&cur.slot_addr()) {
                    return if n.name == *orig_name {
                        n.clone()
                    } else {
                        n.renamed(orig_name.clone())
                    };
                }
                if let Some(remap) = schemes.get(&cur.graph.id()) {
                    if remap.is_identity(&cur.graph) {
                        break;
                    }
                    if let Some(next) = remap.try_map_ref(&cur) {
                        cur = next;
                        continue;
                    }
                }
                break;
            }
            let addr = cur.slot_addr();
            if let Some(val) = cur.frozen_value() {
                let n = {
                    let _at = AtLevel::enter(at);
                    TVar::empty_named(orig_name.clone())
                };
                let slot = cur.entry();
                let dlen = slot.declared_len as usize;
                let declared: SmallVec<[Type; 1]> = slot.bounds[..dlen]
                    .iter()
                    .filter(|c| matches!(c, Type::Bound(_) | Type::Ref(_)))
                    .cloned()
                    .collect();
                let upper: SmallVec<[Type; 1]> = slot.bounds[dlen..]
                    .iter()
                    .filter(|c| matches!(c, Type::Bound(_) | Type::Ref(_)))
                    .cloned()
                    .collect();
                let is_judged = !declared.is_empty() || !upper.is_empty();
                n.write_cell(|c| {
                    c.above.set(declared, upper);
                    c.set_binding(Some(val.clone()));
                });
                if is_judged {
                    judged.push(n.clone());
                }
                if !slot.left.is_empty() {
                    copied_schemes.push((cur.graph.clone(), cur.slot));
                }
                copies.insert(addr, n.clone());
                return n;
            }
            let n = {
                let _at = AtLevel::enter(at);
                TVar::empty_named(orig_name.clone())
            };
            copies.insert(addr, n.clone());
            made_schemes.push((cur.graph.clone(), cur.slot, n.clone()));
            if !cur.entry().left.is_empty() {
                copied_schemes.push((cur.graph.clone(), cur.slot));
            }
            n
        }

        struct WalkCtx<'a> {
            cur_graph: Option<&'a Arc<SchemeGraph>>,
            above: u32,
            at: Level,
            scheming: bool,
            closing: Option<&'a AHashSet<usize>>,
            copies: &'a mut AHashMap<usize, TVar>,
            schemes: &'a mut SchemeRemapMap,
            made: &'a mut SmallVec<[(TVar, TVar); 4]>,
            made_schemes: &'a mut SmallVec<[(Arc<SchemeGraph>, u32, TVar); 4]>,
            copied: &'a mut Vec<TVar>,
            copied_schemes: &'a mut Vec<(Arc<SchemeGraph>, u32)>,
            judged: &'a mut Vec<TVar>,
            mapped: &'a mut PinnedNodeMap<Option<Type>>,
        }

        fn map_copy(t: &Type, w: &mut WalkCtx<'_>) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Local(idx) if *idx & crate::typ::RIGID_LOCAL_BIT == 0 => {
                    let g = w.cur_graph?;
                    let sr = SchemeRef::of(g, *idx);
                    Some(Type::TVar(instantiate_scheme_slot(
                        &sr,
                        w.at,
                        w.copies,
                        w.schemes,
                        w.made_schemes,
                        w.copied_schemes,
                        w.judged,
                    )))
                }
                Type::Scheme(sr) => {
                    if w.scheming {
                        SchemeGraph::resolve_specialize(sr, w.copies, w.schemes)
                    } else {
                        Some(Type::TVar(instantiate_scheme_slot(
                            sr,
                            w.at,
                            w.copies,
                            w.schemes,
                            w.made_schemes,
                            w.copied_schemes,
                            w.judged,
                        )))
                    }
                }
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => {
                        let addr = tv.cell_addr();
                        if let Some(r) = w.mapped.get_id(addr) {
                            return r.clone();
                        }
                        let r = Some(map_copy(&b, w).unwrap_or(b));
                        w.mapped.insert_id(addr, r.clone());
                        r
                    }
                    None => {
                        if let Some(n) = w.copies.get(&tv.cell_addr()) {
                            return Some(Type::TVar(n.clone()));
                        }
                        if tv.level().depth() <= w.above
                            || w.closing.is_some_and(|c| c.contains(&tv.cell_addr()))
                        {
                            return None;
                        }
                        let n = {
                            let _at = AtLevel::enter(w.at);
                            TVar::empty_named(tv.name.clone())
                        };
                        w.copies.insert(tv.cell_addr(), n.clone());
                        w.made.push((tv.clone(), n.clone()));
                        w.copied.push(tv.clone());
                        Some(Type::TVar(n))
                    }
                },
                t => {
                    let key = t.part_key();
                    if let Some(r) = key.and_then(|k| w.mapped.get_key(k)) {
                        return r.clone();
                    }
                    let r = t.cow_children(&mut |c| map_copy(c, w));
                    if let Some(k) = key {
                        w.mapped.insert_part_key(k, t, r.clone());
                    }
                    r
                }
            })
        }

        let mut wctx = WalkCtx {
            cur_graph,
            above,
            at,
            scheming,
            closing,
            copies,
            schemes,
            made: &mut made,
            made_schemes: &mut made_schemes,
            copied,
            copied_schemes,
            judged,
            mapped,
        };
        let t = map_copy(t, &mut wctx).unwrap_or_else(|| t.clone());
        if cur_graph.is_none() {
            self.copied_parts = parts;
        }
        super::solver_step(made.len() + made_schemes.len());

        // Populate newly instantiated `SchemeGraph` slots.
        for (graph, slot_idx, n) in made_schemes {
            let slot = &graph.slots[slot_idx as usize];
            let dlen = slot.declared_len as usize;
            let mut lower: SmallVec<[Type; 1]> = slot
                .lower
                .iter()
                .map(|l| {
                    self.copy_with(
                        l,
                        Some(&graph),
                        above,
                        at,
                        copies,
                        schemes,
                        copied_selects,
                    )
                })
                .collect();
            let declared: SmallVec<[Type; 1]> = slot.bounds[..dlen]
                .iter()
                .map(|b| {
                    self.copy_with(
                        b,
                        Some(&graph),
                        above,
                        at,
                        copies,
                        schemes,
                        copied_selects,
                    )
                })
                .collect();
            let mut upper: SmallVec<[Type; 1]> = slot.bounds[dlen..]
                .iter()
                .map(|b| {
                    self.copy_with(
                        b,
                        Some(&graph),
                        above,
                        at,
                        copies,
                        schemes,
                        copied_selects,
                    )
                })
                .collect();
            for s in slot.sinks.iter() {
                upper.push(self.copy_scheme_bind(
                    s,
                    &graph,
                    above,
                    at,
                    copies,
                    schemes,
                    copied_selects,
                ));
            }
            let mut feeds: SmallVec<[TVar; 1]> = SmallVec::new();
            for f in slot.feeders.iter() {
                let copied = self.copy_scheme_bind(
                    f,
                    &graph,
                    above,
                    at,
                    copies,
                    schemes,
                    copied_selects,
                );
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
            let mut sent_from: SmallVec<[TVar; 1]> = SmallVec::new();
            let mut deferred_from = false;
            for fr in slot.from.iter() {
                match fr {
                    SchemeBind::Local(idx) => match copies.get(&graph.slot_addr(*idx)) {
                        Some(w) => sent_from.push(w.clone()),
                        None => deferred_from = true,
                    },
                    SchemeBind::External(Type::TVar(u)) => {
                        sent_from.push(
                            copies
                                .get(&u.cell_addr())
                                .cloned()
                                .unwrap_or_else(|| u.clone()),
                        );
                    }
                    SchemeBind::External(Type::Scheme(sr)) => {
                        match copies.get(&sr.slot_addr()) {
                            Some(w) => sent_from.push(w.clone()),
                            None => deferred_from = true,
                        }
                    }
                    SchemeBind::External(_) => (),
                }
            }
            if deferred_from {
                self.pending_scheme_from.push((graph.clone(), slot_idx, n.clone()));
            }
            if !self.has_type_directed
                && declared
                    .iter()
                    .chain(&upper)
                    .any(|b| matches!(b, Type::Bound(Bound::Concrete | Bound::Function)))
            {
                self.has_type_directed = true;
            }
            for l in lower.iter() {
                self.note_lower_negatives(&n, l);
            }
            n.write_cell(|c| {
                c.lower = lower;
                c.above.set(declared, upper);
                let k = c.solving.get_or_insert_default();
                k.copied = true;
                k.feeders = feeds;
                k.from = sent_from;
                k.made = slot.made;
            });
            for (su, met, orig_made) in slot.uses.iter() {
                let u = match su {
                    SchemeUse::Field { field, out, write } => Use::Field {
                        field: field.clone(),
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        write: *write,
                    },
                    SchemeUse::Index { i, out, write, from } => Use::Index {
                        i: *i,
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        write: *write,
                        from: from.clone(),
                    },
                    SchemeUse::Element { out } => Use::Element {
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                    },
                    SchemeUse::Call { args, out, throws } => Use::Call {
                        args: args
                            .iter()
                            .map(|(l, t)| {
                                (
                                    l.clone(),
                                    self.copy_with(
                                        t,
                                        Some(&graph),
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        copied_selects,
                                    ),
                                )
                            })
                            .collect(),
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        throws: self.copy_with(
                            throws,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                    },
                    SchemeUse::With { fields, out } => Use::With {
                        fields: fields
                            .iter()
                            .map(|(name, t)| {
                                (
                                    name.clone(),
                                    self.copy_with(
                                        t,
                                        Some(&graph),
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        copied_selects,
                                    ),
                                )
                            })
                            .collect(),
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                    },
                    SchemeUse::Write { value } => Use::Write {
                        value: self.copy_with(
                            value,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                    },
                    SchemeUse::Routed(of) => {
                        let mut nested_selects: LPooled<AHashMap<SelectCopyKey, usize>> =
                            LPooled::take();
                        let new = self.select_copy_scheme_dedup(
                            of,
                            copied_selects,
                            &mut (&mut *copies, &mut *schemes, &mut nested_selects),
                            |s, (copies, schemes, selects), ty| {
                                s.copy_with(
                                    ty,
                                    Some(&graph),
                                    above,
                                    at,
                                    copies,
                                    schemes,
                                    selects,
                                )
                            },
                            |s, (copies, schemes, selects), b| {
                                s.copy_scheme_bind_cell(
                                    b, &graph, above, at, copies, schemes, selects,
                                )
                            },
                        );
                        for (k, v) in nested_selects.drain() {
                            copied_selects.entry(k).or_insert(v);
                        }
                        if !*met {
                            self.select_scrutinee(new, Type::TVar(n.clone()));
                        }
                        Use::Routed(new, self.selects[new].template.clone())
                    }
                    SchemeUse::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at: nth,
                        args,
                        out,
                        throws,
                    } => Use::Method {
                        method: *method,
                        name: name.clone(),
                        typings: TypSlice::from_iter(typings.iter().cloned()),
                        receiver: *receiver,
                        at: *nth,
                        args: args
                            .iter()
                            .map(|(l, t)| {
                                (
                                    l.clone(),
                                    self.copy_with(
                                        t,
                                        Some(&graph),
                                        above,
                                        at,
                                        copies,
                                        schemes,
                                        copied_selects,
                                    ),
                                )
                            })
                            .collect(),
                        out: self.copy_with(
                            out,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        throws: self.copy_with(
                            throws,
                            Some(&graph),
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        level: at,
                    },
                };
                let met = *met && !matches!(u, Use::Select(_) | Use::Method { .. });
                let made = self.site().or_else(|| orig_made.clone());
                for p in super::use_outs(&u) {
                    self.sent(&p, &n);
                }
                known_mut(&n, |k| k.uses.push((u, met, made)));
            }
            self.track(&n);
        }

        // the copy is bounded and fed as the original is
        for (v, n) in made {
            let (lower, declared, mut upper) =
                (v.cell_lower(), v.cell_declared(), v.cell_upper());
            let (fed, sinks, used, from, by_calls) =
                v.peek(|c| match c.solving.as_ref() {
                    Some(k) => (
                        k.feeders.clone(),
                        k.sinks.clone(),
                        k.uses.clone(),
                        k.from.clone(),
                        k.made,
                    ),
                    None => Default::default(),
                });
            upper.extend(sinks.into_iter().map(Type::TVar));
            let all =
                |s: &mut Self,
                 ts: &[Type],
                 copies: &mut AHashMap<usize, TVar>,
                 schemes: &mut SchemeRemapMap,
                 copied_selects: &mut AHashMap<SelectCopyKey, usize>| {
                    ts.iter()
                        .map(|t| {
                            s.copy_with(
                                t,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                copied_selects,
                            )
                        })
                        .collect()
                };
            let mut lower: SmallVec<[Type; 1]> =
                all(self, &lower, copies, schemes, copied_selects);
            let declared: SmallVec<[Type; 1]> =
                all(self, &declared, copies, schemes, copied_selects);
            let upper: SmallVec<[Type; 1]> =
                all(self, &upper, copies, schemes, copied_selects);
            let mut feeds: SmallVec<[TVar; 1]> = SmallVec::new();
            for u in fed.iter() {
                let copied = self.copy_with(
                    &Type::TVar(u.clone()),
                    None,
                    above,
                    at,
                    copies,
                    schemes,
                    copied_selects,
                );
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
            let mut sent_from: SmallVec<[TVar; 1]> = SmallVec::new();
            let mut deferred_from = false;
            for u in from.iter() {
                match copies.get(&u.cell_addr()) {
                    Some(w) => sent_from.push(w.clone()),
                    None if quantified(u) || u.level().is_generic() => {
                        deferred_from = true;
                    }
                    None => sent_from.push(u.clone()),
                }
            }
            if deferred_from {
                self.pending_var_from.push((v.clone(), n.clone()));
            }
            if !self.has_type_directed
                && declared
                    .iter()
                    .chain(&upper)
                    .any(|b| matches!(b, Type::Bound(Bound::Concrete | Bound::Function)))
            {
                self.has_type_directed = true;
            }
            for l in lower.iter() {
                self.note_lower_negatives(&n, l);
            }
            n.write_cell(|c| {
                c.lower = lower;
                c.above.set(declared, upper);
                let k = c.solving.get_or_insert_default();
                k.copied = true;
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
                            s.copy_cell(v, above, at, copies, schemes, copied_selects)
                        });
                        Use::Routed(usize::MAX, of)
                    }
                    Use::Routed(_, of) => {
                        let mut nested_selects: LPooled<AHashMap<SelectCopyKey, usize>> =
                            LPooled::take();
                        let new =
                            self.select_copy_dedup(of, copied_selects, &mut |s, v| {
                                s.copy_cell(
                                    v,
                                    above,
                                    at,
                                    copies,
                                    schemes,
                                    &mut nested_selects,
                                )
                            });
                        for (k, v) in nested_selects.drain() {
                            copied_selects.entry(k).or_insert(v);
                        }
                        if !*met {
                            self.select_scrutinee(new, Type::TVar(n.clone()));
                        }
                        Use::Routed(new, self.selects[new].template.clone())
                    }
                    u => u.map(&mut |t| {
                        self.copy_with(
                            t,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        )
                    }),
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
                let met = *met && !matches!(u, Use::Select(_) | Use::Method { .. });
                let made = self.site().or_else(|| orig_made.clone());
                for p in super::use_outs(&u) {
                    self.sent(&p, &n);
                }
                known_mut(&n, |k| k.uses.push((u, met, made)));
            }
            if !self.scheming {
                self.track(&n);
                continue;
            }
            let left = v.peek(|c| c.solving.as_ref().map(|k| k.left.clone()));
            for l in left.into_iter().flatten() {
                let l = match l {
                    Left::Held(pair) => Left::Held(Arc::new((
                        self.copy_with(
                            &pair.0,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        self.copy_with(
                            &pair.1,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                    ))),
                    Left::Compared(pair) => Left::Compared(Arc::new((
                        self.copy_with(
                            &pair.0,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        self.copy_with(
                            &pair.1,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        pair.2,
                    ))),
                    Left::Asked(asked) => Left::Asked(Arc::new(Asked(
                        self.copy_with(
                            &asked.0,
                            None,
                            above,
                            at,
                            copies,
                            schemes,
                            copied_selects,
                        ),
                        asked.1.clone(),
                        asked.2.clone(),
                    ))),
                    Left::Single(u) => Left::Single(self.copy_cell(
                        &u,
                        above,
                        at,
                        copies,
                        schemes,
                        copied_selects,
                    )),
                    Left::Waiting(of, w) => {
                        let of = self.template_copy(&of, &mut |s, v| {
                            s.copy_cell(v, above, at, copies, schemes, copied_selects)
                        });
                        Left::Waiting(
                            of,
                            self.copy_with(
                                &w,
                                None,
                                above,
                                at,
                                copies,
                                schemes,
                                copied_selects,
                            ),
                        )
                    }
                };
                known_mut(&n, |k| k.left.push(l))
            }
            known_mut(&n, |k| k.quantified = true);
            n.generalize()
        }
        t
    }

    fn flush_copied_from(&mut self, copies: &AHashMap<usize, TVar>) {
        let scheme_from = std::mem::take(&mut self.pending_scheme_from);
        for (graph, slot_idx, n) in scheme_from {
            let from = &graph.slots[slot_idx as usize].from;
            for fr in from.iter() {
                match fr {
                    SchemeBind::Local(idx) => {
                        if let Some(w) = copies.get(&graph.slot_addr(*idx)) {
                            self.sent(&n, w);
                        }
                    }
                    SchemeBind::External(Type::TVar(u)) => {
                        let w = copies
                            .get(&u.cell_addr())
                            .cloned()
                            .unwrap_or_else(|| u.clone());
                        self.sent(&n, &w);
                    }
                    SchemeBind::External(Type::Scheme(sr)) => {
                        if let Some(w) = copies.get(&sr.slot_addr()) {
                            self.sent(&n, w);
                        }
                    }
                    SchemeBind::External(_) => (),
                }
            }
        }
        let var_from = std::mem::take(&mut self.pending_var_from);
        for (v, n) in var_from {
            let from = known(&v, |k| k.from.clone());
            for u in from.iter() {
                if let Some(w) = copies.get(&u.cell_addr()) {
                    self.sent(&n, w);
                }
            }
        }
    }
}
