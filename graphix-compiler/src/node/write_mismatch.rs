//! Wording of `<-` type-mismatch refusals and naming of bindings that hold
//! undecided cells in diagnostic hints.

use crate::{
    BindId, GcSlice, PrintFlag, env,
    expr::Origin,
    format_with_flags,
    typ::{Brief, NodeKey, TVar, Type, tvar::BoundAt},
};
use ahash::{AHashMap, AHashSet};
use anyhow::anyhow;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// `t` with each open cell that has lower bounds as their union: the type
/// a value written there has, which a declaration can name.
fn lower_shown(t: &Type) -> Type {
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    t.collect_tvars(&mut named);
    let known: AHashMap<ArcStr, Type> = named
        .iter()
        .filter_map(|(n, tv)| {
            let lower = tv.open_cell()?.cell_lower();
            (!lower.is_empty())
                .then(|| (n.clone(), Type::Set(GcSlice::from_iter(lower)).normalize()))
        })
        .collect();
    match known.is_empty() {
        true => t.clone(),
        false => t.replace_tvars(&known),
    }
}

/// How a binding names a cell: as its type, or as the type its
/// reference refers to.
#[derive(Clone, Copy, PartialEq)]
enum Role {
    Typ,
    Referent,
}

type Cells<'a> = LPooled<AHashMap<usize, SmallVec<[&'a env::Bind; 2]>>>;

/// The bindings a hint names for the cells a type it writes waits for,
/// by the cell each stands for, those [`Holders::nameable`] admits. The
/// cell of a reference's referent no binding names goes by the bindings
/// holding the reference. `numbered` holds the cells no binding names
/// that a hint wrote, each `'_n` by its place there.
pub(crate) struct Holders<'a> {
    by_cell: Cells<'a>,
    by_referent: Cells<'a>,
    named: SmallVec<[(TVar, &'a env::Bind, Role); 2]>,
    numbered: SmallVec<[usize; 2]>,
}

impl<'a> Holders<'a> {
    /// Each binding's cell but `except`'s, and the cells of a union its
    /// cell is bound to (`x` is `['h, 'r]`: its type waits for theirs).
    pub(crate) fn new(env: &'a env::Env, except: Option<BindId>) -> Self {
        let mut by_cell: Cells<'a> = LPooled::take();
        let mut by_referent: Cells<'a> = LPooled::take();
        let mut unnamed: LPooled<AHashSet<usize>> = LPooled::take();
        for (_, b) in env.by_id.iter() {
            if let (Some(env::Binder::Referent), Type::TVar(tv)) = (&b.binder, &b.typ) {
                unnamed.insert(tv.stands_for());
            }
            if !Self::nameable(b) || Some(b.id) == except {
                continue;
            }
            if let Some(cell) = Self::referent(&b.typ) {
                by_referent.entry(cell).or_default().push(b);
            }
            let Type::TVar(tv) = &b.typ else { continue };
            by_cell.entry(tv.stands_for()).or_default().push(b);
            if let Some(Type::Set(ref ms)) = Type::TVar(tv.clone()).deref_cloned() {
                for m in ms.iter() {
                    if let Type::TVar(m) = m {
                        by_cell.entry(m.stands_for()).or_default().push(b)
                    }
                }
            }
        }
        by_referent.retain(|cell, _| unnamed.contains(cell));
        Self { by_cell, by_referent, named: SmallVec::new(), numbered: SmallVec::new() }
    }

    /// The cell the reference type `t` refers to.
    fn referent(t: &Type) -> Option<usize> {
        let mut t = t.clone();
        loop {
            t = match &t {
                Type::ByRef(_, r) => {
                    return match &**r {
                        Type::TVar(tv) => Some(tv.stands_for()),
                        _ => None,
                    };
                }
                Type::TVar(tv) => tv.binding()?,
                _ => return None,
            }
        }
    }

    /// Whether a hint may name `b`: what a hint asks to annotate is built
    /// before a select's arms, and the type of a lowering's binding or a
    /// reference's referent cannot be written.
    fn nameable(b: &env::Bind) -> bool {
        !crate::is_lowered(&b.name)
            && !matches!(
                b.binder,
                Some(env::Binder::SelectPattern(_) | env::Binder::Referent)
            )
    }

    /// Whether a hint names `tv`: a cell no value was written to whose
    /// type still waits for a cell.
    pub(crate) fn waits(tv: &TVar) -> bool {
        !tv.open_cell().is_some_and(|c| !c.cell_lower().is_empty())
            && Type::TVar(tv.clone()).has_unbound()
    }

    /// The binding written first among those of `cells` `prefer` admits
    /// that go by the cell `tv` stands for, else among them all.
    fn first(
        cells: &Cells<'a>,
        tv: &TVar,
        prefer: impl Fn(&env::Bind) -> bool,
    ) -> Option<&'a env::Bind> {
        let holders = cells.get(&tv.stands_for())?;
        let first = |bs: &mut dyn Iterator<Item = &&'a env::Bind>| {
            bs.min_by_key(|b| (b.pos.line, b.pos.column)).copied()
        };
        first(&mut holders.iter().filter(|b| prefer(b)))
            .or_else(|| first(&mut holders.iter()))
    }

    /// The binding written first among those `prefer` admits whose type
    /// is the cell `tv` stands for, else among them all.
    fn holder(
        &self,
        tv: &TVar,
        prefer: impl Fn(&env::Bind) -> bool,
    ) -> Option<&'a env::Bind> {
        Self::first(&self.by_cell, tv, prefer)
    }

    /// `'x` for the binding `x`, standing for what `role` says.
    fn name(&mut self, b: &'a env::Bind, role: Role) -> Type {
        let named =
            |(_, n, how): &&(TVar, &env::Bind, Role)| std::ptr::eq(*n, b) && *how == role;
        if let Some((name, _, _)) = self.named.iter().find(named) {
            return Type::TVar(name.clone());
        }
        let mut name = ArcStr::from(b.name.as_str());
        let mut i = 1;
        while self.named.iter().any(|(n, _, _)| n.name == name) {
            i += 1;
            name = ArcStr::from(format_compact!("{}{i}", b.name).as_str());
        }
        let name = TVar::empty_named(name);
        self.named.push((name.clone(), b, role));
        Type::TVar(name)
    }

    /// The cell `tv` stands for named after its binding, else after the
    /// binding holding the reference it is the unnamed referent of.
    pub(crate) fn name_cell(&mut self, tv: &TVar) -> Option<Type> {
        match self.holder(tv, |_| true) {
            Some(b) => Some(self.name(b, Role::Typ)),
            None => Self::first(&self.by_referent, tv, |_| true)
                .map(|b| self.name(b, Role::Referent)),
        }
    }

    /// The cell `tv` stands for, which no binding names, as `'_1`, `'_2`
    /// and so on in the order a hint meets them.
    pub(crate) fn number(&mut self, tv: &TVar) -> Type {
        let cell = tv.stands_for();
        let i = match self.numbered.iter().position(|c| *c == cell) {
            Some(i) => i,
            None => {
                self.numbered.push(cell);
                self.numbered.len() - 1
            }
        };
        Type::TVar(TVar::empty_named(format_compact!("_{}", i + 1).as_str().into()))
    }

    /// [`Self::name_cell`] where a hint names the cell. A cell held rigid
    /// by a definition's quantifier is never named as an outer binding's
    /// type.
    pub(crate) fn name_open(&mut self, tv: &TVar) -> Option<Type> {
        match Self::waits(tv) {
            true => self.name_cell(tv),
            false => None,
        }
    }

    /// What each name stands for: `, writing for 'x the type of `x`
    /// (line 3, column 5)`, or `the type `r` refers to`, and last `for '_1
    /// and '_2 types no binding names`.
    pub(crate) fn meanings(&self, at: &Origin) -> CompactString {
        let mut out = CompactString::new("");
        let lead = |i: usize| match i {
            0 => ", writing for ",
            _ => " and for ",
        };
        for (i, (name, b, role)) in self.named.iter().enumerate() {
            let sep = lead(i);
            let (name, at) = (&name.name, BoundAt(b, Some(at)));
            out.push_str(&match role {
                Role::Typ => {
                    format_compact!("{sep}'{name} the type of `{}` ({at})", b.name)
                }
                Role::Referent => {
                    format_compact!("{sep}'{name} the type `{}` refers to ({at})", b.name)
                }
            });
        }
        let n = self.numbered.len();
        for i in 0..n {
            let sep = match i {
                0 => lead(self.named.len()),
                i if i + 1 == n => " and ",
                _ => ", ",
            };
            out.push_str(&format_compact!("{sep}'_{}", i + 1));
        }
        out.push_str(match n {
            0 => "",
            1 => " a type no binding names, annotated where its value is built",
            _ => " types no binding names, annotated where their values are built",
        });
        out
    }
}

/// Whether `t` contains a bound keyword (`Concrete`, `NoError`, ...) that
/// cannot be written in a `let` type annotation.
fn contains_bound_keyword(t: &Type) -> bool {
    crate::stack::ensure_sufficient(|| match t {
        Type::Bound(_) => true,
        Type::TVar(tv) => tv.binding().is_some_and(|b| contains_bound_keyword(&b)),
        t => {
            let mut any = false;
            t.for_each_child(&mut |c| any = any || contains_bound_keyword(c));
            any
        }
    })
}

/// A type writable on an outer binding that holds every instantiation of
/// the rigid quantifier `r`: its single writable bound, else `Any`.
fn rigid_escape_type(env: &env::Env, r: &crate::typ::RigidRef) -> Type {
    Type::Rigid(r.clone())
        .open_bound(env)
        .filter(|b| !contains_bound_keyword(b))
        .and_then(|b| b.written_form(&mut |_| None))
        .unwrap_or(Type::Any)
}

/// `held` with `cell`, which a use decided, as the union of what was
/// built into it and `part`, written where it is: what a declaration
/// holding both writes, `Some(None)` where it has no written form. `None`
/// where that union waits for, or holds a value of, a cell of a binding
/// other than the built values', as it does where what is written holds
/// the decided type itself.
fn decided_decl(
    held: &Type,
    cell: &TVar,
    part: Type,
    holders: &mut Holders,
) -> Option<Option<Type>> {
    let mut built = cell.cell_lower();
    let mut in_built: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    for t in built.iter() {
        t.collect_tvars(&mut in_built)
    }
    let in_built: LPooled<AHashSet<usize>> =
        in_built.values().map(|tv| tv.stands_for()).collect();
    let built_by = |b: &env::Bind| match &b.typ {
        Type::TVar(tv) => in_built.contains(&tv.stands_for()),
        _ => false,
    };
    built.push(part);
    let mut foreign = false;
    let built = Type::Set(GcSlice::from_iter(built)).written_form(&mut |tv| {
        let lowered = tv.open_cell().is_some_and(|c| !c.cell_lower().is_empty());
        if !lowered && !Holders::waits(tv) {
            return None;
        }
        match holders.holder(tv, built_by) {
            Some(b) if built_by(b) && !lowered => Some(holders.name(b, Role::Typ)),
            Some(b) if built_by(b) => None,
            Some(_) => {
                foreign = true;
                None
            }
            None => {
                foreign |= !lowered && tv.open_cell().is_some();
                None
            }
        }
    });
    if foreign {
        return None;
    }
    let addr = cell.stands_for();
    Some(built.and_then(|built| {
        held.written_form(&mut |tv| match tv.stands_for() == addr {
            true => Some(built.clone()),
            false => holders.name_open(tv),
        })
    }))
}

/// The union of two applications of one Graphix-minted abstract type
/// as the application of each parameter's union: a construction's payload
/// decides its parameters, and the payload is read through one
/// application.
fn params_union(env: &env::Env, held: &Type, written: &Type) -> Option<Type> {
    match (held, written) {
        (
            Type::Abstract { id: i0, params: p0 },
            Type::Abstract { id: i1, params: p1 },
        ) if i0 == i1 && p0.len() == p1.len() && env.abstract_minted(*i0) => {
            Some(Type::Abstract {
                id: *i0,
                params: GcSlice::from_iter(
                    p0.iter().zip(p1.iter()).map(|(a, b)| {
                        Type::Set(GcSlice::from_iter([a.clone(), b.clone()]))
                    }),
                ),
            })
        }
        _ => None,
    }
}

/// What a refusal of a write to `bind`, a generic binding, calls it (its
/// module path, where a module holds it) and the hint that ends the
/// refusal: the annotation that lets the write pass, none for a package's
/// binding, which the program cannot annotate.
pub(crate) fn generic_target(
    env: &env::Env,
    bind: &env::Bind,
) -> (CompactString, &'static str) {
    let mut parts = netidx_core::path::Path::parts(&bind.scope.0)
        .filter(|p| !graphix_types::is_block_component(p))
        .peekable();
    let package = parts.peek().is_some_and(|p| env.package_roots.contains(*p));
    let mut name = CompactString::new("");
    for p in parts {
        name.push_str(p);
        name.push_str("::");
    }
    name.push_str(&bind.name);
    let hint = match package {
        true => "",
        false => {
            "; to write it at one type, write that type on its let (on its val, where an \
             interface declares it)"
        }
    };
    (name, hint)
}

/// A written `<-` whose value `bind` cannot hold: the target, its type,
/// and the declaration that would hold both. `reads_target`: what is
/// written reads `bind`.
pub(super) fn write_mismatch(
    env: &env::Env,
    bind: &env::Bind,
    written: &Type,
    reads_target: bool,
    at: &Arc<Origin>,
) -> anyhow::Error {
    let deref = |t: &Type| t.deref_cloned().unwrap_or_else(|| t.clone());
    let (held, written) = (deref(&bind.typ), deref(written));
    let infinite = held.meets_itself(&written);
    // what an earlier input left open was settled to ⊥ at its end: the
    // declaration writes the type there
    let settled = bind
        .typ
        .fill_settled(&written)
        .filter(|t| t.decided_holds(env, &written).unwrap_or(false));
    let inferred = match &bind.typ {
        _ if settled.is_some() => ", settled when its input ended,",
        Type::TVar(tv) if tv.bottom_fed() => ", inferred from an earlier use,",
        _ => "",
    };
    let name = &bind.name;
    // a type variable is declared, and no declaration widens it; nor does
    // one widen what holds a function, as two function types share a
    // runtime form; what was settled is declared as what is written
    fn holds_fn(t: &Type, seen: &mut AHashSet<NodeKey>) -> bool {
        crate::stack::ensure_sufficient(|| {
            if t.node_key().is_some_and(|k| !seen.insert(k)) {
                return false;
            }
            match t {
                Type::Fn(_) => true,
                Type::TVar(tv) => tv.binding().is_some_and(|b| holds_fn(&b, seen)),
                t => {
                    let mut any = false;
                    t.for_each_child(&mut |c| any = any || holds_fn(c, seen));
                    any
                }
            }
        })
    }
    let holds_fn = |t: &Type| holds_fn(t, &mut LPooled::take());
    if !infinite
        && settled.is_none()
        && (matches!(held, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_))
            || holds_fn(&held)
            || holds_fn(&written))
    {
        return format_with_flags(
            PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
            || {
                anyhow!(
                    "{name} is {} and cannot hold {}",
                    Brief(&held),
                    Brief(&lower_shown(&written))
                )
            },
        );
    }
    let refusal = |declare: &str, meanings: &str| {
        format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
            format_compact!(
                "{name} is {}{inferred} and cannot hold {}; {declare} ({}){meanings}",
                Brief(&held),
                Brief(&lower_shown(&written)),
                BoundAt(bind, Some(at))
            )
        })
    };
    let recursive = format_compact!(
        "no finite type holds both: declare a named recursive type for {name} where it \
         is bound"
    );
    let mut holders = Holders::new(env, Some(bind.id));
    let above_allows = |cand: &Type| match &bind.typ {
        Type::TVar(tv) => {
            tv.cell_above().iter().all(|u| u.decided_holds(env, cand).unwrap_or(true))
        }
        _ => true,
    };
    let finite = match infinite {
        true => held
            .decided_part(&written)
            .and_then(|(cell, part)| decided_decl(&held, &cell, part, &mut holders))
            .map(|decl| {
                let decl = match decl.filter(|d| above_allows(d)) {
                    Some(decl) => format_compact!("declare {name}: {decl}"),
                    None => {
                        holders.named.clear();
                        format_compact!("declare {name} with a type holding both")
                    }
                };
                format_compact!(
                    "a use before this write decided {name}'s type from what was built \
                     into it then: {decl} where it is bound"
                )
            }),
        false => {
            let write = |t: &Type, holders: &mut Holders| {
                t.written_form_with(&mut |tv| holders.name_open(tv), &mut |r| {
                    Some(rigid_escape_type(env, r))
                })
                .filter(|t| Brief::within(t, Brief::DECLARATION).is_some())
            };
            // a parameter decided apart is held by no union of parameters
            let both = match settled.as_ref().and_then(|t| write(t, &mut holders)) {
                Some(t) => Some(t),
                None => match params_union(env, &held, &written)
                    .filter(|u| {
                        u.decided_holds(env, &held).unwrap_or(false)
                            && u.decided_holds(env, &written).unwrap_or(false)
                    })
                    .and_then(|t| write(&t, &mut holders))
                {
                    Some(t)
                        if held.written_form(&mut |_| None).is_none_or(|h| h != t) =>
                    {
                        Some(t)
                    }
                    _ => {
                        holders.named.clear();
                        let both = Type::Set(GcSlice::from_iter([
                            held.clone(),
                            written.clone(),
                        ]));
                        write(&both, &mut holders)
                    }
                },
            }
            .filter(|t| above_allows(t));
            if both.is_none() {
                holders.named.clear()
            }
            Some(match (&bind.binder, both) {
                // a name a destructuring let binds is declared by the
                // pattern's type
                (Some(env::Binder::LetPattern), Some(both)) => format_compact!(
                    "annotate the let's pattern type with {name}'s position as {both}"
                ),
                (Some(env::Binder::LetPattern), None) => format_compact!(
                    "annotate the let's pattern type with a type holding both at \
                     {name}'s position"
                ),
                (_, Some(both)) => {
                    format_compact!("declare {name}: {both} where it is bound")
                }
                (_, None) => format_compact!(
                    "declare {name} with a type holding both where it is bound"
                ),
            })
        }
    };
    // a finite type holds both only where what is written holds no value
    // of the target
    let may_hold_target = infinite || written.nests(&held);
    match finite {
        Some(_) if may_hold_target && reads_target => {
            anyhow!("{}", refusal(&recursive, ""))
        }
        // a use decided the target's type, and what is written may read it
        Some(finite) if infinite => anyhow!(
            "{}. If what is written reads {name} (through a function, a reference or \
             another binding), {recursive}",
            refusal(&finite, &holders.meanings(at))
        ),
        Some(finite) => anyhow!("{}", refusal(&finite, &holders.meanings(at))),
        None => anyhow!("{}", refusal(&recursive, "")),
    }
}
