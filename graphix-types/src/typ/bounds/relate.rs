use super::uses::{
    ChainStatus, chain_error, chain_payload, chain_status, chain_struct_ambiguous,
    chain_var_ambiguous, members_of,
};
use super::{
    Added, Asked, Cells, Chained, Kept, Polarity, Prints, SealedSink, Site, Solving,
    TypeSeen, UNNAMED, Unfold, Use, alike, at_lower_bound, bottom_below, cells_in,
    cells_of, copied, debug, deep, depth,
    fix::{
        compared_vars, incomparable, kinds_apart, refuse_bottom_type_directed_with_role,
    },
    flowing,
    generalize::takes_nothing,
    is_predicate, isolated, known, made_at, mismatch, open, placed, quantified,
    reads_type, scheme, settled_told, shallow, singleton, traced_cells, union_of, uses,
    with, written_type,
};
use crate::{
    Gc, GcSlice, LambdaId,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, FnArgKind, FnArgType, FnType, Mutability, PrintFlag, TVar,
        Type, node_addr,
        setops::{WALK_PAIRS, strictly_identical, union_identical},
        tvar::{AtLevel, Fresh, Level, ShortName},
        variance,
    },
};
use ahash::{AHashMap, AHashSet, AHasher};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    hash::{Hash, Hasher},
    ops::ControlFlow,
};

/// Whether each pair can be made one type at once, by a solver of its
/// own that keeps nothing. The solver marks every open cell it meets as a
/// check's, so the open cells of `pairs` are copies no one else holds.
pub fn unifies(env: &Env, pairs: &[(&Type, &Type)]) -> bool {
    let _at = AtLevel::enter(Level::TOP);
    let mut reached: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    for (a, b) in pairs {
        a.reached_cells(&mut reached);
        b.reached_cells(&mut reached);
    }
    let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    let copied: SmallVec<[(Type, Type); 2]> = pairs
        .iter()
        .map(|(a, b)| {
            let ca = a
                .reset_tvars_int(&mut known, Fresh::Copy)
                .unwrap_or_else(|| (*a).clone());
            let cb = b
                .reset_tvars_int(&mut known, Fresh::Copy)
                .unwrap_or_else(|| (*b).clone());
            (ca, cb)
        })
        .collect();
    for copy in known.values() {
        copy.set_level(Level::TOP);
    }
    let mut gates: LPooled<Vec<crate::typ::tvar::RigidGate>> = LPooled::take();
    for (&addr, orig) in reached.iter() {
        if orig.is_rigid()
            && let Some(copy) = known.get(&addr)
        {
            gates.push(copy.open_rigid());
        }
    }
    let mut s = Solving { sealed: true, unifying: true, ..Solving::default() };
    let res = copied
        .iter()
        .try_for_each(|(a, b)| s.equal(env, a, b))
        .and_then(|()| s.finish(env));
    s.release();
    res.is_ok()
}

/// Whether `head` (whose open cells are fresh copies) unifies with
/// `target` in an isolated solver without mutating `target`'s cells,
/// returning the type each cell of `params` took.
pub(in crate::typ) fn match_head(
    env: &Env,
    head: &Type,
    target: &Type,
    params: &[TVar],
) -> Option<SmallVec<[Option<Type>; 4]>> {
    let mut gates: LPooled<Vec<crate::typ::tvar::RigidGate>> = LPooled::take();
    crate::typ::contains::hold_rigid_through_bounds(
        target,
        &mut LPooled::take(),
        &mut gates,
    );
    let mut taken = None;
    let ok = Solving::default().trying(false, |s| {
        s.equal(env, head, target)?;
        taken = Some(
            params
                .iter()
                .map(|p| {
                    p.binding()
                        .or_else(|| match &p.cell_lower()[..] {
                            [] => None,
                            [one] => Some(one.clone()),
                            many => {
                                Some(Type::Set(GcSlice::from_iter(many.iter().cloned())))
                            }
                        })
                        .or_else(|| match &p.cell_above()[..] {
                            [] => None,
                            [one] => Some(one.clone()),
                            _ => None,
                        })
                })
                .collect(),
        );
        Ok(())
    });
    ok.then(|| taken.unwrap())
}

/// Unify `head` (whose open cells are fresh copies in `params`) with concrete
/// `target` in an isolated solver at `attempts == 0`, running `Solving::finish`
/// so predicate bounds and held unions are enforced. Returns one concrete,
/// normalized `Type` per cell in `params` (rejecting any unbound residual or
/// unsatisfied declared bound).
pub fn match_head_concrete(
    env: &Env,
    head: &Type,
    target: &Type,
    params: &[TVar],
) -> Option<SmallVec<[Type; 4]>> {
    let _at = AtLevel::enter(Level::TOP);
    for p in params {
        p.set_level(Level::TOP);
    }
    let declared_bounds: SmallVec<[SmallVec<[Type; 1]>; 4]> =
        params.iter().map(|p| p.cell_above().into()).collect();
    let mut gates: LPooled<Vec<crate::typ::tvar::RigidGate>> = LPooled::take();
    crate::typ::contains::hold_rigid_through_bounds(
        target,
        &mut LPooled::take(),
        &mut gates,
    );
    let mut s = Solving { sealed: true, unifying: true, ..Solving::default() };
    let res = s.equal(env, head, target).and_then(|()| s.finish(env));
    if res.is_err() {
        s.release();
        return None;
    }
    let mut out: SmallVec<[Type; 4]> = SmallVec::with_capacity(params.len());
    for p in params {
        let resolved = p.binding()?.resolve_tvars().normalize();
        if resolved.has_unbound() {
            s.release();
            return None;
        }
        out.push(resolved);
    }
    s.release();
    let mut subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    for (p, t) in params.iter().zip(out.iter()) {
        subst.insert(p.name.clone(), t.clone());
    }
    for (bounds, resolved) in declared_bounds.iter().zip(out.iter()) {
        for c in bounds {
            let bound = c.replace_tvars(&subst);
            if !bound.decided_holds(env, resolved).unwrap_or(false) {
                return None;
            }
        }
    }
    Some(out)
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum JoinHead {
    Variant(ArcStr, usize),
    Tuple(usize),
    Struct(u64, usize),
    Abstract(AbstractId, usize),
    List,
    Fn,
    ByRef,
    Broad,
}

fn join_head(env: &Env, t: &Type) -> JoinHead {
    let mut cur = shallow(t);
    for _ in 0..16 {
        match &cur {
            Type::Ref(r) if r.params.is_empty() && !cur.is_trait_ref(env) => {
                match cur.lookup_ref(env) {
                    Ok(body) => cur = shallow(&body),
                    Err(_) => return JoinHead::Broad,
                }
            }
            Type::Variant(tag, args, _) => {
                return JoinHead::Variant(tag.clone(), args.len());
            }
            Type::Tuple(ts) => return JoinHead::Tuple(ts.len()),
            Type::Struct(fs) => {
                let mut h = AHasher::default();
                for (n, _, _) in fs.iter() {
                    n.hash(&mut h);
                }
                return JoinHead::Struct(h.finish(), fs.len());
            }
            Type::Abstract { id, params } => {
                return JoinHead::Abstract(*id, params.len());
            }
            Type::List(_) => return JoinHead::List,
            Type::Fn(_) => return JoinHead::Fn,
            Type::ByRef(..) => return JoinHead::ByRef,
            _ => return JoinHead::Broad,
        }
    }
    JoinHead::Broad
}

/// The union of the decided types `ts`, less each one another holds: a
/// name and what it stands for are one type.
pub(super) fn join(env: &Env, ts: &[Type]) -> Result<Type> {
    if ts.len() <= 8 {
        // each member, and whether it reaches a free cell
        let mut kept: SmallVec<[(&Type, bool); 4]> = SmallVec::new();
        for t in ts.iter() {
            let free = t.has_free();
            let mut held = false;
            if !free {
                for (k, _) in kept.iter().filter(|(_, kf)| !kf) {
                    if k.contains(env, t)? {
                        held = true;
                        break;
                    }
                }
            }
            if !held {
                let mut holds: SmallVec<[bool; 4]> = SmallVec::new();
                for (k, kf) in kept.iter() {
                    holds.push(!kf && !free && t.contains(env, k)?)
                }
                let mut holds = holds.into_iter();
                kept.retain(|_| !holds.next().unwrap_or(false));
                kept.push((t, free))
            }
        }
        return Ok(union_of(kept.into_iter().map(|(t, _)| t.clone())));
    }
    let mut kept: LPooled<Vec<Option<(&Type, bool)>>> = LPooled::take();
    let mut by_head: LPooled<AHashMap<JoinHead, SmallVec<[usize; 2]>>> = LPooled::take();
    let mut broad: LPooled<Vec<usize>> = LPooled::take();
    let mut all_decided: LPooled<Vec<usize>> = LPooled::take();
    for t in ts.iter() {
        let free = t.has_free();
        if free {
            kept.push(Some((t, true)));
            continue;
        }
        let head = join_head(env, t);
        let mut held = false;
        if head == JoinHead::Broad {
            for &i in all_decided.iter() {
                if let Some((k, false)) = kept[i]
                    && k.contains(env, t)?
                {
                    held = true;
                    break;
                }
            }
        } else {
            if let Some(bucket) = by_head.get(&head) {
                for &i in bucket.iter() {
                    if let Some((k, false)) = kept[i]
                        && k.contains(env, t)?
                    {
                        held = true;
                        break;
                    }
                }
            }
            if !held {
                for &i in broad.iter() {
                    if let Some((k, false)) = kept[i]
                        && k.contains(env, t)?
                    {
                        held = true;
                        break;
                    }
                }
            }
        }
        if held {
            continue;
        }
        let mut evicted = false;
        if head == JoinHead::Broad {
            for &i in all_decided.iter() {
                if let Some((k, false)) = kept[i]
                    && t.contains(env, k)?
                {
                    kept[i] = None;
                    evicted = true;
                }
            }
        } else {
            if let Some(bucket) = by_head.get(&head) {
                for &i in bucket.iter() {
                    if let Some((k, false)) = kept[i]
                        && t.contains(env, k)?
                    {
                        kept[i] = None;
                        evicted = true;
                    }
                }
            }
            for &i in broad.iter() {
                if let Some((k, false)) = kept[i]
                    && t.contains(env, k)?
                {
                    kept[i] = None;
                    evicted = true;
                }
            }
        }
        if evicted {
            all_decided.retain(|&i| kept[i].is_some());
            broad.retain(|&i| kept[i].is_some());
            if head != JoinHead::Broad
                && let Some(bucket) = by_head.get_mut(&head)
            {
                bucket.retain(|i| kept[*i].is_some());
            }
        }
        let idx = kept.len();
        kept.push(Some((t, false)));
        all_decided.push(idx);
        if head == JoinHead::Broad {
            broad.push(idx);
        } else {
            by_head.entry(head).or_default().push(idx);
        }
    }
    Ok(union_of(kept.drain(..).flatten().map(|(t, _)| t.clone())))
}

/// Whether `a` and `b` are one cell or one node.
pub(super) fn one_node(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
        _ => node_addr(a).is_some_and(|n| node_addr(b) == Some(n)),
    }
}

/// Whether `t` holds an abstract type or a named type at a ⊥ parameter,
/// which the solver's own relation meets (D50), not the old one.
fn at_bottom(t: &Type) -> bool {
    // a part met again was found not to be at ⊥: the walk ends at the
    // first that is
    fn go(t: &Type, seen: &mut AHashSet<usize>) -> bool {
        if let Some(n) = node_addr(t)
            && !seen.insert(n)
        {
            return false;
        }
        let bottom = |ps: &[Type]| ps.iter().any(|p| matches!(shallow(p), Type::Bottom));
        ensure_sufficient(|| match t {
            Type::Abstract { params, .. } if bottom(params) => true,
            Type::Ref(r) if bottom(&r.params) => true,
            Type::TVar(v) => {
                seen.insert(v.cell_addr()) && v.binding().is_some_and(|b| go(&b, seen))
            }
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found = found || go(c, seen));
                found
            }
        })
    }
    go(t, &mut LPooled::take())
}

/// What `t` stands for, through its cells' bindings and every name.
pub(super) fn stands_for(env: &Env, t: &Type) -> Result<Type> {
    let mut t = shallow(t);
    while let Type::Ref(_) = &t
        && !t.is_trait_ref(env)
    {
        t = shallow(&t.lookup_ref(env)?)
    }
    Ok(t)
}

/// Whether `t` contains any function type with a defaulted label (`?#`),
/// expanding typedef references. Keeps decided ground `b.contains(&a)` from
/// bypassing `fn_below`'s refusal of higher-order defaulted labels.
fn has_default_label(env: &Env, t: &Type) -> bool {
    fn walk(
        env: &Env,
        t: &Type,
        nodes: &mut AHashSet<usize>,
        cells: &mut AHashSet<usize>,
        refs: &mut AHashSet<crate::typ::TypeDefId>,
    ) -> bool {
        ensure_sufficient(|| {
            if let Some(addr) = node_addr(t)
                && !nodes.insert(addr)
            {
                return false;
            }
            match t {
                Type::Primitive(_) | Type::Bottom | Type::Any | Type::Bound(_) => false,
                Type::TVar(tv) => {
                    if !cells.insert(tv.cell_addr()) {
                        return false;
                    }
                    tv.binding().is_some_and(|b| walk(env, &b, nodes, cells, refs))
                }
                Type::Fn(ft) => {
                    ft.args.iter().any(|a| a.has_default())
                        || ft.args.iter().any(|a| walk(env, &a.typ, nodes, cells, refs))
                        || ft
                            .vargs
                            .as_ref()
                            .is_some_and(|v| walk(env, v, nodes, cells, refs))
                        || walk(env, &ft.rtype, nodes, cells, refs)
                        || walk(env, &ft.throws, nodes, cells, refs)
                }
                Type::Ref(tr) => {
                    if tr.params.iter().any(|p| walk(env, p, nodes, cells, refs)) {
                        return true;
                    }
                    let Some(def) = tr.resolve_peek(env) else {
                        return false;
                    };
                    if !refs.insert(def.def_key()) {
                        return false;
                    }
                    walk(env, def.typ(), nodes, cells, refs)
                }
                _ => {
                    let mut hit = false;
                    t.for_each_child(&mut |c| {
                        if !hit && walk(env, c, nodes, cells, refs) {
                            hit = true;
                        }
                    });
                    hit
                }
            }
        })
    }
    if matches!(t, Type::Primitive(_) | Type::Bottom | Type::Any | Type::Bound(_)) {
        return false;
    }
    let mut nodes: LPooled<AHashSet<usize>> = LPooled::take();
    let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
    let mut refs: LPooled<AHashSet<crate::typ::TypeDefId>> = LPooled::take();
    walk(env, t, &mut nodes, &mut cells, &mut refs)
}

/// Hold each open cell `t` passes to a typedef's bounded parameter to the
/// bound, as an expansion of the name does: a signature that applies a
/// typedef writes the parameter's bound for the variable it applies it to.
pub fn bounded_by_names(env: &Env, t: &Type) -> Result<()> {
    ensure_sufficient(|| {
        if let Type::Ref(tr) = t
            && let Some(def) = tr.resolve_peek(env)
        {
            tr.hold_bounds_of(env, &def, true)?;
        }
        match t.try_for_each_child(&mut |c| match bounded_by_names(env, c) {
            Ok(()) => ControlFlow::Continue(()),
            Err(e) => ControlFlow::Break(e),
        }) {
            ControlFlow::Break(e) => Err(e),
            ControlFlow::Continue(()) => Ok(()),
        }
    })
}

/// Whether what a binding holds, whose type its check left as `made`, is
/// the `declared` type for whatever each of the declaration's variables
/// stands for: one instance of `made` fits the declaration with its
/// variables held as constants. `outer` is the level the declaration is
/// read at. Asked of the solver the check is running, where there is one,
/// since a cell of `made` the check has not decided takes the bound.
pub fn fits(env: &Env, made: &Type, declared: &Type, outer: Level) -> Result<()> {
    let _asked = Site::nowhere();
    let fits = |s: &mut Solving, is_isolated: bool| -> Result<()> {
        let mark = s.mark();
        let (asked_m, judged_m, compared_m, compared_kinds_m) =
            (s.asked.len(), s.judged.len(), s.compared.len(), s.compared_kinds.len());
        s.quantify(made, outer.depth());
        let level = Level::Def { depth: outer.depth() + 1, owner: LambdaId::new() };
        let _at = AtLevel::enter(level);
        let held = declared.reset_tvars();
        // a variable passed to a typedef's bounded parameter is within
        // the bound, as wherever the name is written: here, and in each
        // instance a client takes of the declaration
        bounded_by_names(env, &held)?;
        bounded_by_names(env, declared)?;
        // the declaration's variables, those only its bounds name among
        // them
        let mut constants = Cells::new();
        let mut named: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(&held, true, &mut named);
        for v in named.iter() {
            constants.insert(v);
        }
        let mut next = 0;
        while let Some(v) = constants.met.get(next).cloned() {
            for bound in v.cell_above().iter() {
                named.clear();
                cells_of(bound, true, &mut named);
                for u in named.iter() {
                    constants.insert(u);
                }
            }
            next += 1
        }
        constants.iter().for_each(|v| v.claim(level));
        let _held: SmallVec<[_; 4]> = constants.iter().map(|v| v.open_rigid()).collect();
        let one = s.instantiate(made, Level::GENERIC.depth() - 1, level);
        let sealed = std::mem::replace(&mut s.sealed, true);
        let res = (|| -> Result<()> {
            s.constrain_decl(env, &one, &held)?;
            // the instance is decided here, where the declaration's
            // variables are still constants and sealed remains active
            s.generalize(env, &held, outer.depth(), mark)?;
            let mentions = |t: &Type| -> bool {
                let mut cs = SmallVec::new();
                cells_of(t, true, &mut cs);
                cs.iter().any(|u| constants.has(u))
            };
            let check_predicates = |s: &mut Solving,
                                    name: &ArcStr,
                                    preds: &[Type],
                                    dt: &Type|
             -> Result<()> {
                if dt.has_rigid() {
                    for p in preds.iter().filter(|c| is_predicate(env, c)) {
                        if !dt.has_free() {
                            s.constrain(env, dt, p)?;
                        } else {
                            s.hold_declared_in(env, dt, p, Some(&constants))?;
                        }
                    }
                    Ok(())
                } else {
                    s.hold(env, name, preds, dt)
                }
            };
            let tail = s.judged.split_off(judged_m);
            for v in tail {
                let Some(t) = v.binding() else {
                    if !is_isolated {
                        s.judged.push(v);
                    }
                    continue;
                };
                let dt = deep(&t);
                let hit = mentions(&dt);
                if hit || (is_isolated && !dt.has_free()) {
                    let made_v = known(&v, |k| k.made);
                    if !s.deriving
                        && !s.unifying
                        && matches!(&shallow(&dt), Type::Bottom)
                        && (made_v || s.type_asked(&v))
                        && reads_type(&v)
                    {
                        let role = s.call_role_of(&v);
                        refuse_bottom_type_directed_with_role(&v, made_v, role.as_ref())
                            .map_err(|e| s.placed_at(&v, e))?;
                    }
                    let above = v.cell_above();
                    check_predicates(s, &v.name, &above, &dt)
                        .map_err(|e| s.placed_at(&v, e))?;
                } else if !is_isolated {
                    s.judged.push(v);
                }
            }
            let tail = s.asked.split_off(asked_m);
            for asked in tail {
                let Asked(t, predicates, name) = &*asked;
                let dt = deep(t);
                let hit = mentions(&dt);
                if hit || (is_isolated && !dt.has_free()) {
                    check_predicates(s, name, predicates, &dt)?;
                } else if !is_isolated {
                    s.asked.push(asked);
                }
            }
            let number = Type::Primitive(Typ::number());
            let tail = s.compared.split_off(compared_m);
            for c in tail {
                let (da, db) = (deep(&c.a), deep(&c.b));
                let hit = mentions(&da) || mentions(&db);
                if hit || (is_isolated && !da.has_free() && !db.has_free()) {
                    let numbers = c.ordered
                        && s.probe(env, &da, &number)
                        && s.probe(env, &db, &number);
                    if !numbers && !s.probe(env, &da, &db) && !s.probe(env, &db, &da) {
                        return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
                    }
                } else if !is_isolated {
                    s.compared.push(c);
                }
            }
            let tail = s.compared_kinds.split_off(compared_kinds_m);
            for c in tail {
                let (da, db) = (deep(&c.a), deep(&c.b));
                let hit = mentions(&da) || mentions(&db);
                if hit || is_isolated {
                    if kinds_apart(env, &da, &db)? {
                        return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
                    }
                } else {
                    s.compared_kinds.push(c);
                }
            }
            if let Some(var) = s.sunk.take() {
                let receiver = known(&var, |k| k.sinks.first().cloned())
                    .unwrap_or_else(|| var.clone());
                return Err(anyhow::Error::new(SealedSink { var, receiver }));
            }
            Ok(())
        })();
        s.sealed = sealed;
        if is_isolated {
            s.release();
        }
        res
    };
    match with(|s| fits(s, false)) {
        Some(r) => r,
        None => fits(&mut isolated(), true),
    }
}

/// Give each open cell of `own`, a type an instance compiled, the part of
/// `row` at its place, where `row` is that type as the definition's check
/// left it and the instance reads it ([`specialize`]), and each name
/// written in `own` what the definition's check resolved it to. False
/// where an open cell of `own` finds no part.
pub fn take(own: &Type, row: &Type) -> bool {
    own.take_row_with(row, false)
}

/// A method of a trait whose `self` is a constructor, as the
/// implementation for `target` (a type with a hole) types it: each
/// `self<X>` of the declared `sig` is `target` with `X` in its hole.
pub fn method_typing(sig: &Type, target: &Type) -> Type {
    fn at(t: &Type, target: &Type) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::App(head, arg) if matches!(&**head, Type::TVar(v) if &*v.name == "self") =>
            {
                let arg = at(arg, target).unwrap_or_else(|| (**arg).clone());
                target.fill_hole(&arg)
            }
            t => t.cow_children(&mut |c| at(c, target)),
        })
    }
    at(sig, target).unwrap_or_else(|| sig.clone())
}

/// Join multiple settled flow types, collapsing structurally identical members.
pub(super) fn join_flows(env: &Env, many: &[Type]) -> Result<Type> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    if many.len() <= 8 {
        for t in many.iter().map(shallow) {
            if !members.iter().any(|m| one_node(m, &t) || union_identical(m, &t)) {
                members.push(t)
            }
        }
    } else {
        let simple = |t: &Type| {
            matches!(t, Type::Primitive(_))
                || matches!(t, Type::Variant(_, args, _) if args.is_empty())
                || matches!(t, Type::Ref(r) if r.params.is_empty())
        };
        let mut seen = TypeSeen::new();
        let mut complex: SmallVec<[usize; 4]> = SmallVec::new();
        for t in many.iter().map(shallow) {
            if seen.contains(&t) {
                continue;
            }
            let is_simple = simple(&t);
            if !is_simple
                && complex.iter().any(|&i| {
                    one_node(&members[i], &t) || union_identical(&members[i], &t)
                })
            {
                continue;
            }
            let idx = members.len();
            seen.insert(t.clone());
            members.push(t);
            if !is_simple {
                complex.push(idx);
            }
        }
    }
    match &mut members[..] {
        [one] => Ok(std::mem::take(one)),
        members => join(env, members),
    }
}

pub(super) fn flatten_members(env: &Env, t: &Type) -> Result<SmallVec<[Type; 4]>> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    // a union of primitives is one member: each of them is judged
    Ok(members
        .into_iter()
        .flat_map(|m| match &m {
            Type::Primitive(p) if p.len() > 1 => {
                p.iter().map(|bit| Type::Primitive(bit.into())).collect()
            }
            _ => SmallVec::<[Type; 4]>::from_iter([m]),
        })
        .collect())
}

/// What is demanded of a type-directed cell nothing flows into, `t`, narrowed
/// by `NoError`: a value of `Result<'a, 'e>` demanded as `[i64, Error<'e>]` is
/// an `i64` there, since `'a` holds no error, and one demanded as `Error<'e>`
/// alone is ⊥ where `bounds` admits ⊥.
pub(super) fn within_no_error(env: &Env, t: Type, bounds: &[Type]) -> Result<Type> {
    if matches!(t, Type::Bottom) || !bounds.contains(&Type::Bound(Bound::NoError)) {
        return Ok(t);
    }
    let members = flatten_members(env, &t)?;
    if members.is_empty() {
        return Ok(t);
    }
    let mut kept: SmallVec<[Type; 4]> = SmallVec::new();
    for m in members.iter() {
        let s = stands_for(env, m)?;
        if matches!(s, Type::Error(_))
            || matches!(s, Type::Primitive(p) if p.contains(Typ::Error))
        {
            continue;
        }
        if m.has_unbound() || Type::Bound(Bound::NoError).contains(env, m)? {
            kept.push(m.clone())
        }
    }
    let bottom_admitted =
        bounds.iter().filter(|b| matches!(b, Type::Bound(_))).all(|b| {
            matches!(
                b,
                Type::Bound(
                    Bound::NoError
                        | Bound::Singleton
                        | Bound::OneNumber
                        | Bound::Ordered
                        | Bound::Discernible
                )
            )
        });
    Ok(match kept.len() {
        0 if bottom_admitted => Type::Bottom,
        0 => t,
        n if n == members.len() => t,
        _ => union_of(kept),
    })
}

/// The union `t` with each member that names a union replaced by that
/// union's members: a type is taken by one member of a union, whatever
/// names the union was written with.
fn flat(env: &Env, t: Type) -> Result<Type> {
    fn names_union(env: &Env, m: &Type) -> Result<Option<Type>> {
        let mut cur = shallow(m);
        let mut seen = TypeSeen::new();
        loop {
            match &cur {
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => cur = shallow(&filled),
                    None => return Ok(None),
                },
                named @ Type::Ref(r)
                    if r.params.is_empty() && !named.is_trait_ref(env) =>
                {
                    let body = shallow(&named.lookup_ref(env)?);
                    if !seen.insert(named.clone()) {
                        return Ok(None);
                    }
                    match &body {
                        Type::Set(_) | Type::Primitive(_) | Type::TVar(_) => {
                            return Ok(Some(body));
                        }
                        Type::Ref(_) | Type::App(..) => cur = body,
                        _ => return Ok(None),
                    }
                }
                _ => return Ok(None),
            }
        }
    }
    fn members(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 4]>,
        seen: &mut TypeSeen,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => ms.iter().try_for_each(|m| members(env, m, out, seen)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => members(env, &filled, out, seen),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(_) if seen.contains(named) => Ok(()),
                m => match names_union(env, m)? {
                    Some(body) => {
                        seen.insert(m.clone());
                        members(env, &body, out, seen)
                    }
                    None => Ok(out.push(m.clone())),
                },
            }
        })
    }
    let Type::Set(ms) = &t else { return Ok(t) };
    let mut named = false;
    for m in ms.iter() {
        named |= names_union(env, m)?.is_some()
    }
    if !named {
        return Ok(t);
    }
    let mut out: SmallVec<[Type; 4]> = SmallVec::new();
    let mut seen = TypeSeen::new();
    members(env, &t, &mut out, &mut seen)?;
    Ok(union_of(out))
}

/// The refusal of a value used as each of `ts`, which share no value.
fn used_as(ts: &[Type]) -> String {
    let mut said: SmallVec<[String; 2]> = SmallVec::new();
    for t in ts.iter().map(|t| t.to_string()) {
        if !said.contains(&t) {
            said.push(t)
        }
    }
    let all = match said.len() {
        2 => "both",
        _ => "all of them",
    };
    format!("a value here is used as {}, and no value is {all}", said.join(" and as "))
}

enum RefAppDispatch {
    SplitOnly,
    UnfoldOnly,
    SplitThenUnfold,
}

fn ref_app_dispatch(env: &Env, mut body: Type) -> Result<RefAppDispatch> {
    let mut seen: SmallVec<[crate::typ::TypeDefId; 4]> = SmallVec::new();
    while let Type::Ref(tr) = &body {
        if env.trait_of_ref(tr).is_some() {
            break;
        }
        let key = tr.resolve_in(env).map(|r| r.def_key());
        if let Some(k) = key
            && seen.contains(&k)
        {
            break;
        }
        let next = match body.lookup_ref(env) {
            Ok(n) if n != body => n,
            _ => break,
        };
        if let Some(k) = key {
            seen.push(k);
        }
        body = next;
    }
    if matches!(body, Type::Abstract { .. }) {
        return Ok(RefAppDispatch::SplitOnly);
    }
    let fb = flat(env, body)?;
    let member_may_app = |m: &Type| match &shallow(m) {
        Type::App(..)
        | Type::Array(_)
        | Type::List(_)
        | Type::Map(_)
        | Type::Error(_)
        | Type::TVar(_)
        | Type::Any => true,
        Type::Ref(r) => !r.params.is_empty(),
        Type::Abstract { params, .. } => !params.is_empty(),
        Type::Primitive(p) => p.intersects(Typ::Array | Typ::Map | Typ::Error),
        _ => false,
    };
    let set_may_app = match &fb {
        Type::Set(ms) => ms.iter().any(member_may_app),
        _ => false,
    };
    if set_may_app || matches!(fb, Type::TVar(_)) {
        return Ok(RefAppDispatch::UnfoldOnly);
    }
    let unfoldable = matches!(
        fb,
        Type::App(..) | Type::Array(_) | Type::List(_) | Type::Map(_) | Type::Error(_)
    ) || matches!(
        fb,
        Type::Primitive(p) if p.intersects(Typ::Array | Typ::Map | Typ::Error)
    );
    Ok(if unfoldable {
        RefAppDispatch::SplitThenUnfold
    } else {
        RefAppDispatch::SplitOnly
    })
}

/// A type that satisfies every type bound in `ts`, if their meet exists.
pub(crate) fn meet_types(env: &Env, ts: &[Type]) -> Option<Type> {
    if ts.is_empty() {
        return None;
    }
    let mut s = isolated();
    s.meet_in(env, ts, false).ok().filter(|t| !matches!(t, Type::Bottom))
}

impl Solving {
    /// `a` fits where `b` is wanted. An open cell on either side takes the
    /// other as a bound, and the bound meets every bound the cell has on
    /// its other side.
    pub fn constrain(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        self.drain_outer_replay(env)?;
        self.relate(env, a, b)
    }

    /// [`Self::constrain`] for a top-level declaration (`val` or direct
    /// annotated `let`), where a top-level function type may match defaulted
    /// labels (`?#`).
    pub fn constrain_decl(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        let prev = std::mem::replace(&mut self.decl_sig, true);
        let res = self.constrain(env, a, b);
        self.decl_sig = prev;
        res
    }

    /// [`Self::constrain`] as a question: where `a` does not fit, every
    /// bound the try added is taken back and nothing is changed.
    pub fn attempt(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        self.attempting(|s| s.constrain(env, a, b))
    }

    /// Whether `a` would fit where `b` is wanted, asked without leaving a
    /// bound behind either way.
    pub fn probe(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        self.trying(false, |s| s.constrain(env, a, b))
    }

    /// Like [`Self::probe`], and verifies that each freshly opened cell in
    /// `opened` still has compatible decided upper bounds.
    pub(in crate::typ) fn probe_opened(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        opened: &[TVar],
    ) -> bool {
        self.trying(false, |s| {
            s.constrain(env, a, b)?;
            for v in opened {
                let mut demands: SmallVec<[Type; 4]> = SmallVec::new();
                for u in v.cell_above() {
                    let u = deep(&u);
                    if !matches!(
                        u,
                        Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any
                    ) && !u.is_trait_ref(env)
                        && !u.has_free()
                    {
                        demands.push(u);
                    }
                }
                if demands.len() > 1 {
                    s.meet(env, &demands)?;
                }
            }
            Ok(())
        })
    }

    pub(super) fn relate(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        ensure_sufficient(|| self.relate_in(env, a, b))
            .map_err(|e| settled_told(env, b, e))
    }

    fn relate_in(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        if self.signature
            && let (Type::Fn(f), Type::Fn(g)) = (a, b)
        {
            debug(|| format!("relate {a} <= {b}{}", traced_cells(&[a, b])));
            if Gc::ptr_eq(f, g) {
                self.signature = false;
                return Ok(());
            }
            return self.fn_below(env, f, g);
        }
        // an application whose constructor is decided is the type it makes
        let applied = |t: Type| match &t {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(t),
            _ => t,
        };
        let given = b;
        let (a, b) = (applied(shallow(a)), applied(shallow(b)));
        let (a, b) = (flat(env, a)?, flat(env, b)?);
        if self.decl_sig {
            if let (Type::Fn(f), Type::Fn(g)) = (&a, &b) {
                let any_default = f.args.iter().any(|x| x.has_default())
                    || g.args.iter().any(|x| x.has_default());
                if any_default {
                    debug(|| format!("relate {a} <= {b}{}", traced_cells(&[&a, &b])));
                    if Gc::ptr_eq(f, g) {
                        self.decl_sig = false;
                        return Ok(());
                    }
                    return self.fn_below(env, f, g);
                }
                self.decl_sig = false;
            } else if !matches!(&a, Type::Ref(_)) && !matches!(&b, Type::Ref(_)) {
                self.decl_sig = false;
            }
        }
        debug(|| format!("relate {a} <= {b}{}", traced_cells(&[&a, &b])));
        // one type fits itself, whatever it holds
        if one_node(&a, &b) {
            self.track_open_non_generic(&a);
            return Ok(());
        }
        match (&a, &b) {
            (Type::Bottom, _) => {
                self.track_open_non_generic(&b);
                return Ok(());
            }
            (_, Type::Any) => {
                self.track_open_non_generic(&a);
                return Ok(());
            }
            (Type::Hole, Type::Hole) => {
                return Ok(());
            }
            // a declared variable holds the predicates its signature says
            // it does, and no other
            (Type::TVar(v), Type::Bound(_)) if v.is_rigid() => {
                for own in v.cell_above().iter() {
                    if own.implies(env, &b)? {
                        return Ok(());
                    }
                }
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let name = ShortName(&name);
                match self.sealed {
                    true => bail!(
                        "the implementation requires '{name}: {b}, which the signature \
                         does not declare"
                    ),
                    false => bail!(
                        "the body needs '{name} within {b}, which the signature does \
                         not declare: add {b} to the bound of '{name}"
                    ),
                }
            }
            // a signature others read says what holds of a type its
            // variables are part of, whatever they stand for: the relation
            // over decided types reads each by its declared bound
            (_, Type::Bound(_))
                if self.sealed && !matches!(a, Type::TVar(_)) && a.has_rigid() =>
            {
                // a comparison reaches the values a variable stands for
                // inside data: each such variable is held to the
                // predicate
                if let Type::Bound(
                    bound @ (Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::Concrete),
                ) = &b
                {
                    let mut reached = SmallVec::new();
                    compared_vars(env, &a, *bound, false, &mut reached);
                    for v in reached.iter() {
                        if !v.conjunct_implies(env, &b)? {
                            let name =
                                v.declared_name().unwrap_or_else(|| v.name.clone());
                            bail!(
                                "the implementation requires '{}: {b}, which the \
                                 signature does not declare",
                                ShortName(&name)
                            )
                        }
                    }
                }
                return match crate::typ::holds::holds_sealed(env, &b, &a)? {
                    true => Ok(()),
                    false => bail!(
                        "the implementation requires {a} to be {b}, which the \
                         signature's bounds do not say"
                    ),
                };
            }
            // a predicate on a cell is judged when the cell is decided
            // `Function` is of a value's shape: a function type meets it
            // or not whatever its cells become, and a decided value that
            // is none never does. Refused where it arrives
            (_, Type::Bound(Bound::Function))
                if matches!(a, Type::Fn(_)) || !a.has_free() =>
            {
                self.track_open_non_generic(&a);
                return self.hold(env, &UNNAMED, std::slice::from_ref(&b), &a);
            }
            (_, Type::Bound(Bound::Data)) if !a.has_unbound() => {
                return self.hold(env, &UNNAMED, std::slice::from_ref(&b), &a);
            }
            (_, Type::Bound(_)) if self.of_declared(&a) => {
                self.track_open_non_generic(&a);
                return self.hold_declared(env, &a, &b);
            }
            (_, Type::Bound(_)) => {
                self.track_open_non_generic(&a);
                return Ok(());
            }
            (Type::TVar(v), Type::TVar(w)) if v.same_cell(w) => return Ok(()),
            (Type::TVar(v), Type::Set(ms))
                if ms
                    .iter()
                    .any(|m| matches!(&shallow(m), Type::TVar(w) if w.same_cell(v))) =>
            {
                self.track_open_non_generic(&a);
                self.track_open_non_generic(&b);
                return Ok(());
            }
            // with no cell on either side, open or declared, this is the
            // relation over decided types. A declared variable is not
            // handed over: there it could take a bound nobody declared.
            _ if !self.signature
                && !self.decl_sig
                && !a.has_unbound()
                && !b.has_unbound()
                && !at_bottom(&a)
                && (self.deriving
                    || (!has_default_label(env, &a) && !has_default_label(env, &b))) =>
            {
                return match b.contains(env, &a)? {
                    true => Ok(()),
                    false => mismatch(env, &b, &a),
                };
            }
            _ => (),
        }
        if open(&a).is_some() || open(&b).is_some() {
            // a cell an earlier input settled bounds `a` as that cell, so
            // the refusal of what later meets the bound names its binding
            let b = match (&b, given) {
                (Type::Bottom, Type::TVar(tv)) if tv.settled_bottom() => given,
                _ => &b,
            };
            return self.cells(env, &a, b);
        }
        let (pa, pb) = (chain_payload(env, &a), chain_payload(env, &b));
        if pa.is_some() || pb.is_some() {
            if let (Some(p), Some(q)) = (&pa, &pb) {
                let (ps, qs) = (shallow(p), shallow(q));
                if strictly_identical(&ps, &qs) || matches!(qs, Type::Any) {
                    self.track_open_non_generic(&ps);
                    self.track_open_non_generic(&qs);
                    return Ok(());
                }
                if open(&qs).is_some()
                    && matches!(
                        chain_status(env, p)?,
                        ChainStatus::Always
                            | ChainStatus::NeverConcrete
                            | ChainStatus::NeverVar(_)
                    )
                {
                    let e = chain_error(env, p.clone())?;
                    return self.constrain(env, &e, &qs);
                }
            }
            let waits = |p: &Option<Type>| -> Result<bool> {
                match p {
                    Some(p) => {
                        Ok(matches!(chain_status(env, p)?, ChainStatus::Undecided))
                    }
                    None => Ok(false),
                }
            };
            if waits(&pa)? || waits(&pb)? {
                let made = self.site();
                return Ok(self.push_chain(Chained::Relation(a.clone(), b.clone()), made));
            }
        }
        match (&a, &b) {
            // what no decided member of `b` takes goes to its open member
            // as one type
            (Type::Set(xs), Type::Set(ys))
                if ys.iter().filter(|m| open(&shallow(m)).is_some()).count() == 1 =>
            {
                let ys: SmallVec<[Type; 4]> = ys.iter().map(shallow).collect();
                let mut ys_seen = TypeSeen::new();
                for m in &ys {
                    ys_seen.insert(m.clone());
                }
                let mut xs_rem: SmallVec<[Type; 4]> = SmallVec::new();
                for x in xs.iter().map(shallow) {
                    if ys_seen.contains(&x) {
                        self.track_open_non_generic(&x);
                    } else {
                        xs_rem.push(x);
                    }
                }
                if xs_rem.is_empty() {
                    return Ok(());
                }
                // a typedef's name is met as what it stands for
                let stood = |t: &Type| match t {
                    Type::Ref(_) => t.lookup_ref(env).unwrap_or_else(|_| t.clone()),
                    t => t.clone(),
                };
                let mut shapes = TypeSeen::new();
                let mut stack: SmallVec<[Type; 4]> =
                    ys.iter().filter(|m| open(m).is_none()).rev().cloned().collect();
                let mut seen = TypeSeen::new();
                let mut extra_open = false;
                while let Some(m) = stack.pop() {
                    let sm = shallow(&m);
                    match sm {
                        Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                        Type::App(ref c, ref x) => match Type::app_filled(c, x) {
                            Some(filled) => stack.push(filled),
                            None => {
                                shapes.insert(sm);
                            }
                        },
                        named @ Type::Ref(_) => {
                            let body = stood(&named);
                            if seen.insert(named) {
                                stack.push(body);
                            }
                        }
                        t if open(&t).is_some() => {
                            extra_open = true;
                            break;
                        }
                        t => {
                            shapes.insert(t);
                        }
                    }
                }
                if extra_open {
                    return xs_rem.iter().try_for_each(|m| self.constrain(env, m, &b));
                }
                let primitive = |bit: Typ| {
                    shapes
                        .as_slice()
                        .iter()
                        .any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
                };
                let mut fixed_union: Option<Option<Type>> = None;
                let mut decided = |sx: &Type| {
                    shapes.as_slice().iter().any(|m| alike(m, sx))
                        || (matches!(sx, Type::Error(_)) && primitive(Typ::Error))
                        || (matches!(sx, Type::Array(_)) && primitive(Typ::Array))
                        || (matches!(sx, Type::Map(_)) && primitive(Typ::Map))
                        || (!sx.has_free()
                            && fixed_union
                                .get_or_insert_with(|| {
                                    let fixed: SmallVec<[Type; 4]> = shapes
                                        .as_slice()
                                        .iter()
                                        .filter(|m| !m.has_free())
                                        .cloned()
                                        .collect();
                                    (!fixed.is_empty()).then(|| union_of(fixed))
                                })
                                .as_ref()
                                .is_some_and(|u| {
                                    crate::typ::holds::holds(env, u, sx).unwrap_or(false)
                                }))
                };
                let mut rest: SmallVec<[Type; 4]> = SmallVec::new();
                for x in xs_rem {
                    match &x {
                        Type::Primitive(p) => {
                            let left =
                                shapes.as_slice().iter().fold(*p, |left, m| match m {
                                    Type::Primitive(q) => left & !*q,
                                    _ => left,
                                });
                            if !left.is_empty() {
                                rest.push(Type::Primitive(left))
                            }
                        }
                        x => {
                            let is_ref = matches!(x, Type::Ref(_));
                            let sx = stood(x);
                            let safe_direct = !is_ref || chain_payload(env, x).is_none();
                            if safe_direct
                                && ((is_ref && seen.contains(x))
                                    || shapes.contains(&shallow(&sx)))
                            {
                                self.track_open_non_generic(x);
                                continue;
                            }
                            if decided(&sx) {
                                self.constrain(env, x, &b)?;
                            } else {
                                rest.push(x.clone());
                            }
                        }
                    }
                }
                let to = ys.iter().find(|m| open(m).is_some()).unwrap();
                match &rest[..] {
                    [] => Ok(()),
                    [one] => self.constrain(env, one, to),
                    many => {
                        let all: SmallVec<[&Type; 4]> = many.iter().collect();
                        self.constrain(env, &union_of(all.into_iter().cloned()), to)
                    }
                }
            }
            // whether a type has an implementation is asked of the whole
            // type, once it is decided; a declared variable in it is a
            // constant to the question
            (_, Type::Ref(_)) if b.is_trait_ref(env) => match a.has_free() {
                true => Ok(self.push_held(a.clone(), b.clone(), false)),
                false => match b.contains(env, &a)? {
                    true => Ok(()),
                    false => {
                        Err(match Type::bound_refusal(env, &b, &a, &mut Vec::new()) {
                            Some(why)
                                if matches!(&a, Type::Set(_))
                                    || matches!(&a, Type::Primitive(p) if p.len() > 1) =>
                            {
                                Told::over(
                                    why,
                                    &format_compact!("{a} does not implement {b}"),
                                )
                            }
                            Some(why) => why,
                            None => anyhow!("{a} does not implement {b}"),
                        })
                    }
                },
            },
            (Type::Set(xs), Type::Set(ys)) => {
                let mut ys_seen = TypeSeen::new();
                for m in ys.iter() {
                    ys_seen.insert(shallow(m));
                }
                let mut xs_rem: SmallVec<[Type; 4]> = SmallVec::new();
                for x in xs.iter().map(shallow) {
                    if ys_seen.contains(&x) {
                        self.track_open_non_generic(&x);
                    } else {
                        xs_rem.push(x);
                    }
                }
                if xs_rem.is_empty() {
                    return Ok(());
                }
                if xs_rem.len() == 1 {
                    return self.constrain(env, &xs_rem[0], &b);
                }
                let mut seen_refs = TypeSeen::new();
                let mut expanded = TypeSeen::new();
                let mut stack: SmallVec<[Type; 4]> = ys.iter().rev().cloned().collect();
                while let Some(m) = stack.pop() {
                    match shallow(&m) {
                        Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                        named @ Type::Ref(_) => {
                            if let Ok(body) = named.lookup_ref(env)
                                && seen_refs.insert(named)
                            {
                                stack.push(body);
                            }
                        }
                        t => {
                            expanded.insert(t);
                        }
                    }
                }
                for x in xs_rem {
                    let direct = match &x {
                        Type::Ref(_) if chain_payload(env, &x).is_none() => {
                            seen_refs.contains(&x)
                                || x.lookup_ref(env).ok().is_some_and(|body| {
                                    expanded.contains(&shallow(&body))
                                })
                        }
                        Type::Ref(_) => false,
                        other => expanded.contains(other),
                    };
                    if direct {
                        self.track_open_non_generic(&x);
                    } else {
                        self.constrain(env, &x, &b)?;
                    }
                }
                Ok(())
            }
            (Type::Set(ms), _) => ms.iter().try_for_each(|m| self.constrain(env, m, &b)),
            // a name against an application is split by its own parameters,
            // except union/identity/transparent aliases that unfold to meet it
            (Type::Ref(_), Type::App(c, y)) => {
                let body = shallow(&a.lookup_ref(env)?);
                let split = |s: &mut Self| match Type::app_split(&a, env)? {
                    Some((ctor, arg)) => {
                        s.constrain(env, &ctor, c)?;
                        match ctor.fill_hole(y) {
                            Some(filled) => s.constrain(env, &a, &filled),
                            None => s.equal(env, &arg, y),
                        }
                    }
                    None => mismatch(env, &b, &a),
                };
                match ref_app_dispatch(env, body)? {
                    RefAppDispatch::SplitOnly => split(self),
                    RefAppDispatch::UnfoldOnly => self.unfolded(env, &a, &b),
                    RefAppDispatch::SplitThenUnfold => {
                        if self.attempting(split) {
                            Ok(())
                        } else {
                            self.unfolded(env, &a, &b)
                        }
                    }
                }
            }
            (Type::App(c, x), Type::Ref(_)) => {
                let body = shallow(&b.lookup_ref(env)?);
                let split = |s: &mut Self| match Type::app_split(&b, env)? {
                    Some((ctor, arg)) => {
                        s.constrain(env, c, &ctor)?;
                        match ctor.fill_hole(x) {
                            Some(filled) => s.constrain(env, &filled, &b),
                            None => s.equal(env, x, &arg),
                        }
                    }
                    None => mismatch(env, &b, &a),
                };
                match ref_app_dispatch(env, body)? {
                    RefAppDispatch::SplitOnly => split(self),
                    RefAppDispatch::UnfoldOnly => self.unfolded(env, &a, &b),
                    RefAppDispatch::SplitThenUnfold => {
                        if self.attempting(split) {
                            Ok(())
                        } else {
                            self.unfolded(env, &a, &b)
                        }
                    }
                }
            }
            (Type::Ref(_), _) | (_, Type::Ref(_)) => self.unfolded(env, &a, &b),
            // a variable held rigid with lower bounds (a generic binding's
            // copy) is at least each of them in every instance: what fits
            // under one fits under it
            (_, Type::TVar(w))
                if w.cell_lower().iter().any(|l| self.attempt(env, &a, l)) =>
            {
                Ok(())
            }
            // a declared variable is whatever its bounds say, and one
            // suffices
            (Type::TVar(v), _) => {
                let addr = v.cell_addr();
                if self.through.contains(&addr) {
                    return mismatch(env, &b, &a);
                }
                self.through.push(addr);
                let bounds = v.cell_above();
                let fits = bounds.iter().any(|u| self.attempt(env, u, &b));
                self.through.pop();
                match (fits, &b) {
                    (true, _) => Ok(()),
                    (false, Type::Set(ms)) => self.below_union(env, &a, ms, &b),
                    (false, _) => mismatch(env, &b, &a),
                }
            }
            (_, Type::Set(ms)) => self.below_union(env, &a, ms, &b),
            (Type::Array(x), Type::Array(y))
            | (Type::List(x), Type::List(y))
            | (Type::Error(x), Type::Error(y))
            | (Type::ByRef(_, x), Type::ByRef(Mutability::Shared, y)) => {
                self.constrain(env, x, y)
            }
            (Type::ByRef(Mutability::Mut, x), Type::ByRef(Mutability::Mut, y)) => {
                self.equal(env, x, y)
            }
            // two applications of one constructor nothing has decided:
            // how it holds its argument is not known, so the arguments
            // are one type
            (Type::App(c, x), Type::App(d, y)) => {
                self.equal(env, c, d)?;
                self.equal(env, x, y)
            }
            // an application of a constructor not decided yet, against a
            // type that is one: the type's constructor, and the argument
            // as that constructor holds it (an array's element may be
            // narrower, a cell written through may not)
            (_, Type::App(c, y)) => match Type::app_split(&a, env)? {
                Some((ctor, arg)) => {
                    self.constrain(env, &ctor, c)?;
                    match ctor.fill_hole(y) {
                        Some(filled) => self.constrain(env, &a, &filled),
                        None => self.equal(env, &arg, y),
                    }
                }
                None => mismatch(env, &b, &a),
            },
            (Type::App(c, x), _) => match Type::app_split(&b, env)? {
                Some((ctor, arg)) => {
                    self.constrain(env, c, &ctor)?;
                    match ctor.fill_hole(x) {
                        Some(filled) => self.constrain(env, &filled, &b),
                        None => self.equal(env, x, &arg),
                    }
                }
                None => mismatch(env, &b, &a),
            },
            (Type::Map(m), Type::Map(n)) => {
                self.constrain(env, &m.key, &n.key)?;
                self.constrain(env, &m.value, &n.value)
            }
            (Type::Tuple(xs), Type::Tuple(ys)) if alike(&a, &b) => {
                xs.iter().zip(ys.iter()).try_for_each(|(x, y)| self.constrain(env, x, y))
            }
            (Type::Variant(_, xs, _), Type::Variant(_, ys, _)) if alike(&a, &b) => {
                xs.iter().zip(ys.iter()).try_for_each(|(x, y)| self.constrain(env, x, y))
            }
            (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => xs
                .iter()
                .zip(ys.iter())
                .try_for_each(|(x, y)| self.constrain(env, &x.1, &y.1)),
            (Type::Abstract { id, params: xs }, Type::Abstract { params: ys, .. })
                if alike(&a, &b) && xs.len() == ys.len() =>
            {
                let below = |i: usize, x: &Type| bottom_below(env, id, i, x);
                for (i, (x, y)) in xs.iter().zip(ys.iter()).enumerate() {
                    if below(i, x) {
                        self.track_open_non_generic(y);
                    } else {
                        self.equal(env, x, y)?;
                    }
                }
                Ok(())
            }
            (Type::Fn(f), Type::Fn(g)) => self.fn_below(env, f, g),
            (Type::Primitive(p), Type::Primitive(q)) if q.contains(*p) => Ok(()),
            // the primitive `error`, `array`, and `map` hold every value of
            // that constructor, whatever its type parameters
            (Type::Error(_), Type::Primitive(p)) if p.contains(Typ::Error) => {
                self.track_open_non_generic(&a);
                Ok(())
            }
            (Type::Array(_), Type::Primitive(p)) if p.contains(Typ::Array) => {
                self.track_open_non_generic(&a);
                Ok(())
            }
            (Type::Map(_), Type::Primitive(p)) if p.contains(Typ::Map) => {
                self.track_open_non_generic(&a);
                Ok(())
            }
            (Type::Primitive(p), Type::Array(e)) if *p == Typ::Array => {
                self.constrain(env, &Type::Any, e)
            }
            (Type::Primitive(p), Type::Map(m)) if *p == Typ::Map => {
                self.constrain(env, &Type::Any, &m.key)?;
                self.constrain(env, &Type::Any, &m.value)
            }
            (Type::Primitive(p), Type::Error(e)) if *p == Typ::Error => {
                self.constrain(env, &Type::Any, e)
            }
            _ => mismatch(env, &b, &a),
        }
    }

    /// Each fits where the other is wanted.
    pub(super) fn equal(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        self.constrain(env, a, b)?;
        self.constrain(env, b, a)
    }

    fn cell_depth(&self, v: &TVar) -> u32 {
        match &self.closing {
            Some(closing) if closing.contains(&v.cell_addr()) => self.fixing_min,
            _ => v.level().depth(),
        }
    }

    fn effective_depth_of(&self, t: &Type) -> (u32, bool) {
        let Some(closing) = &self.closing else { return (depth(t), false) };
        fn go(
            closing: &AHashSet<usize>,
            min: u32,
            t: &Type,
            deepest: &mut u32,
            hit: &mut bool,
            seen: &mut AHashSet<usize>,
        ) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(closing, min, &b, deepest, hit, seen),
                    None => {
                        let d = match closing.contains(&tv.cell_addr()) {
                            true => {
                                *hit = true;
                                min
                            }
                            false => tv.level().depth(),
                        };
                        *deepest = (*deepest).max(d);
                    }
                },
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                t => {
                    let _ = t.try_for_each_child::<()>(&mut |c| {
                        go(closing, min, c, deepest, hit, seen);
                        ControlFlow::Continue(())
                    });
                }
            })
        }
        let mut deepest = 0;
        let mut hit = false;
        go(closing, self.fixing_min, t, &mut deepest, &mut hit, &mut LPooled::take());
        (deepest, hit)
    }

    pub(super) fn effective_depth(&mut self, t: &Type) -> u32 {
        let (d, hit) = self.effective_depth_of(t);
        self.closing_touched |= hit;
        d
    }

    pub(super) fn external_scheme(&self, t: &Type) -> bool {
        let Some(closing) = &self.closing else { return scheme(t) };
        let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut cells);
        cells.iter().any(|v| quantified(v) && !closing.contains(&v.cell_addr()))
    }

    /// `a` or `b` is an open cell. A bound is kept by the deeper of the two
    /// sides, so nothing a cell holds is deeper than the cell: where the
    /// other side is deeper, it is first copied out to the cell's depth.
    pub(super) fn cells(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        let (va, vb) = (open(a), open(b));
        let at = va.or(vb).unwrap().level();
        if let Some(closing) = &self.closing
            && (va.is_some_and(|v| closing.contains(&v.cell_addr()))
                || vb.is_some_and(|v| closing.contains(&v.cell_addr())))
        {
            self.closing_touched = true;
        }
        match (va, vb) {
            (Some(v), _)
                if vb.map_or_else(|| self.effective_depth(b), |w| w.level().depth())
                    <= at.depth() =>
            {
                self.meets_demands(env, v, b)?;
                let Some(lower) = self.record(v, b, false) else { return Ok(()) };
                self.track(v);
                if let Some(w) = vb {
                    if !w.level().is_generic() {
                        self.track(w);
                    }
                } else {
                    self.track_open_non_generic(b);
                }
                if matches!(b, Type::Bound(Bound::Singleton)) {}
                if let Type::TVar(w) = b
                    && !w.is_bound()
                    && !w.is_rigid()
                {
                    self.sent(w, v)
                }
                if let Some(w) = vb {
                    if w.level().depth() == self.cell_depth(v) {
                        self.write(w, Kept::Feeder(v.clone()));
                    }
                } else {
                    self.demanded(env, v, b)?
                }
                self.one_at_every_call(v, &[])?;
                if let Some(w) = vb {
                    self.one_at_every_call(w, &lower)?
                }
                lower.iter().try_for_each(|l| self.relate(env, l, b))
            }
            (Some(_), Some(w)) => self.arrive(env, w, a),
            (Some(v), None) => {
                let b = match self.external_scheme(b) {
                    true => self.instantiate(b, Level::GENERIC.depth() - 1, at),
                    false => b.clone(),
                };
                let b = self.extrude(env, &b, Polarity::Neg, at)?;
                self.escapes(&b, at)?;
                self.sinks_sealed(v)?;
                self.constrain(env, a, &b)
            }
            (None, Some(w)) if self.effective_depth(a) <= at.depth() => {
                self.arrive(env, w, a)
            }
            (None, Some(w)) => {
                let a = match self.external_scheme(a) {
                    true => self.instantiate(a, Level::GENERIC.depth() - 1, at),
                    false => a.clone(),
                };
                let a = self.extrude(env, &a, Polarity::Pos, at)?;
                self.escapes(&a, at)?;
                self.sinks_sealed(w)?;
                self.constrain(env, &a, b)
            }
            (None, None) => unreachable!(),
        }
    }

    /// The decided type `b`, newly demanded of the cell `v`, shares a
    /// value with each decided type demanded of it before. Fixing `v`
    /// would refuse two that share none ([`Self::meet`]) where no use is
    /// at hand to name: the second use is refused here. A cell something
    /// flows into refuses the flow, a question decides nothing, and an
    /// instance's copy is no type there ([`Known::copied`]).
    fn meets_demands(&mut self, env: &Env, v: &TVar, b: &Type) -> Result<()> {
        if !self.places || self.attempts > 0 || !v.cell_lower().is_empty() || copied(v) {
            return Ok(());
        }
        let says = |t: &Type| {
            !matches!(t, Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any)
                && !t.is_trait_ref(env)
                && !t.has_free()
        };
        let b = deep(b);
        // the type of a cell it flows into is no type written for it
        let written = |u: &&Type| !matches!(u, Type::TVar(_));
        let mut demands: SmallVec<[Type; 4]> =
            v.cell_above().iter().filter(written).map(deep).filter(|u| says(u)).collect();
        if demands.is_empty() || !says(&b) {
            return Ok(());
        }
        demands.push(b);
        self.meet_in(env, &demands, false)
            .or_else(|_| self.meet_compatible(env, &demands))
            .map(|_| ())
    }

    /// `a` is a new lower bound of the open cell `w`: it must fit whatever
    /// is demanded of `w`.
    fn arrive(&mut self, env: &Env, w: &TVar, a: &Type) -> Result<()> {
        let Some(upper) = self.record(w, a, true) else { return Ok(()) };
        self.note(w, Added::Lower);
        self.track(w);
        if let Type::TVar(u) = a
            && !u.is_bound()
        {
            let u = u.clone();
            if !u.is_rigid() && !u.level().is_generic() {
                self.track(&u);
            }
            self.sent(w, &u);
            self.record_shallow_flow(&u, w);
            // a shallower cell keeps the types `w` is held to and not `w`:
            // that all `w` holds is one type is said of it too, but where
            // an operation makes its values, of the type asked of it
            if singleton(w)
                && u.is_open()
                && !quantified(&u)
                && !u.level().is_generic()
                && !singleton(&u)
                && !made_at(&u)
            {
                debug(|| {
                    let (u, w) = (ShortName(&u.name), ShortName(&w.name));
                    format!("one type '{u} below '{w}")
                });
                self.record(&u, &Type::Bound(Bound::Singleton), false);
                self.propagate_singleton(&u);
            }
        } else {
            self.track_open_non_generic(a);
        }
        // a use of `w` meets the bound; where the bound is a cell, what
        // that cell holds
        let met = match open(a) {
            Some(v) => flowing(v, &mut SmallVec::new()),
            None => SmallVec::from_iter([a.clone()]),
        };
        for a in met.iter() {
            for i in 0..uses(w).len() {
                let (u, met_already, made) = uses(w)[i].clone();
                if met_already
                    && let Use::Method { name, .. } = &u
                    && !matches!(shallow(a), Type::Bottom)
                {
                    let prev = flowing(w, &mut SmallVec::new());
                    if let Some(first) = prev.iter().find(|p| {
                        !matches!(shallow(p), Type::Bottom) && !strictly_identical(p, a)
                    }) && !self.attempting(|s| s.equal(env, first, a))
                    {
                        return Err(placed(
                            &made,
                            anyhow!(
                                "{} has no implementation of {name}: a constructor trait \
                                 requires one type constructor",
                                union_of(prev)
                            ),
                        ));
                    }
                    continue;
                }
                if self.apply(env, &u, a).map_err(|e| placed(&made, e))? {
                    self.write(w, Kept::Met(i));
                }
            }
        }
        self.one_at_every_call(w, &[])?;
        if let Err(first) = upper.iter().try_for_each(|u| {
            self.relate(env, a, u).inspect_err(|_| {
                debug(|| {
                    format!("'{} takes {a}, and is wanted as {u:?}", ShortName(&w.name))
                })
            })
        }) {
            if let Type::TVar(v) = a
                && v.is_rigid()
                && self.attempts == 0
            {
                let written = |u: &&Type| matches!(u, Type::Bound(_)) || !u.has_unbound();
                if !self.sealed && v.declared_here() {
                    let needs: SmallVec<[&Type; 2]> = upper
                        .iter()
                        .filter(written)
                        .filter(|u| !self.probe(env, a, u))
                        .collect();
                    if needs.len() > 1 {
                        bail!("{}", v.undeclared_bound(env, &needs))
                    }
                } else if self.sealed {
                    let mut needs: SmallVec<[&Type; 2]> = upper
                        .iter()
                        .filter(written)
                        .filter(|u| !self.probe(env, a, u))
                        .collect();
                    if needs.len() > 1 {
                        let mut minimal: SmallVec<[&Type; 2]> = SmallVec::new();
                        for (i, &c) in needs.iter().enumerate() {
                            let implied = needs.iter().enumerate().any(|(j, &o)| {
                                j != i
                                    && o.implies(env, c).unwrap_or(false)
                                    && (j < i || !c.implies(env, o).unwrap_or(false))
                            });
                            if !implied {
                                minimal.push(c);
                            }
                        }
                        needs = minimal;
                        if needs.len() > 1 {
                            needs.sort_by_key(|c| matches!(c, Type::Bound(_)));
                            let msg = crate::format_with_flags(
                                PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                                || {
                                    let name = v
                                        .declared_name()
                                        .unwrap_or_else(|| v.name.clone());
                                    let mut joined = CompactString::default();
                                    for (i, c) in needs.iter().enumerate() {
                                        if i > 0 {
                                            joined.push_str(" + ");
                                        }
                                        joined.push_str(&format_compact!("{c}"));
                                    }
                                    format_compact!(
                                        "the implementation requires '{}: {joined}, \
                                         which the signature does not declare",
                                        ShortName(&name)
                                    )
                                },
                            );
                            bail!("{msg}")
                        }
                    }
                }
            }
            return Err(first);
        }
        if !self.shallow_flow.is_empty()
            && let Some(tos) = self.shallow_flow.get(&w.cell_addr()).cloned()
        {
            for to in tos {
                if !to.is_bound() && !quantified(&to) && !to.level().is_generic() {
                    self.relate(env, a, &Type::TVar(to))?;
                }
            }
        }
        Ok(())
    }

    /// Propagate `Bound::Singleton` downward through open, non-`made_at` cells
    /// flowing into `root`.
    fn propagate_singleton(&mut self, root: &TVar) {
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([root.clone()]);
        while let Some(cur) = work.pop() {
            for l in cur.cell_lower() {
                if let Type::TVar(u) = &shallow(&l)
                    && u.is_open()
                    && !quantified(u)
                    && !u.level().is_generic()
                    && !singleton(u)
                    && !made_at(u)
                {
                    debug(|| {
                        let (u, w) = (ShortName(&u.name), ShortName(&cur.name));
                        format!("one type '{u} below '{w}")
                    });
                    self.record(u, &Type::Bound(Bound::Singleton), false);
                    work.push(u.clone());
                }
            }
        }
    }

    /// The cell `w`, asked to be one type, holds no variable of a
    /// definition being checked beside another type, `arriving` counted
    /// with what it holds: a call picks the variable, so the two are one
    /// type at some calls only.
    pub(super) fn one_at_every_call(&self, w: &TVar, arriving: &[Type]) -> Result<()> {
        if self.attempts > 0 || !singleton(w) {
            return Ok(());
        }
        let mut lower = w.cell_lower();
        lower.extend(arriving.iter().cloned());
        let declared = |t: &Type| match &shallow(t) {
            Type::TVar(v) if v.is_rigid() && v.declared_here() => Some(v.clone()),
            _ => None,
        };
        let Some(v) = lower.iter().find_map(declared) else { return Ok(()) };
        let beside = |t: &Type| match &shallow(t) {
            Type::Bottom => false,
            Type::TVar(u) => !u.same_cell(&v) && !u.is_open(),
            _ => true,
        };
        match lower.iter().any(beside) {
            false => Ok(()),
            true => {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let mut members: SmallVec<[CompactString; 2]> = SmallVec::new();
                for t in lower.iter().filter(|t| !matches!(shallow(t), Type::Bottom)) {
                    let t = format_compact!("{}", deep(t));
                    if !members.contains(&t) {
                        members.push(t)
                    }
                }
                members.sort();
                bail!(
                    "[{}] must be one type, but the declared variable '{} may differ from \
                     its other members",
                    members.join(", "),
                    ShortName(&name)
                )
            }
        }
    }

    /// A variable of a signature others read whose values the definition
    /// writes outside it: a caller reads the signature alone, and would
    /// not carry its own values there.
    pub(super) fn sinks_sealed(&mut self, receiver: &TVar) -> Result<()> {
        match self.sunk.take() {
            None => Ok(()),
            Some(var) => {
                Err(anyhow::Error::new(SealedSink { var, receiver: receiver.clone() }))
            }
        }
    }

    /// What is still deeper than `at` once its cells have twins there is a
    /// declared variable of a definition `at` is outside of.
    pub(super) fn escapes(&self, t: &Type, at: Level) -> Result<()> {
        if self.effective_depth_of(t).0 > at.depth() {
            bail!(
                "a declared type variable meets a value from outside the definition that declares it ({t})"
            )
        }
        Ok(())
    }

    /// The decided `a` goes to the one of `cells`, open members of the
    /// union `b`, whose bounds admit it; among two or more it waits.
    pub(super) fn among(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        cells: &[&Type],
    ) -> Result<()> {
        let admit: SmallVec<[&Type; 2]> =
            cells.iter().copied().filter(|m| self.probe(env, a, m)).collect();
        match &admit[..] {
            [m] => self.constrain(env, a, m),
            [] => mismatch(env, b, a),
            _ => Ok(self.push_held(a.clone(), b.clone(), false)),
        }
    }

    /// `a`, which is no open cell and no union, fits a member of the union
    /// `b`, whose members are `ms`.
    fn below_union(&mut self, env: &Env, a: &Type, ms: &[Type], b: &Type) -> Result<()> {
        // a member that is a typedef's name or a nested union is met as its members
        let mut members_set = TypeSeen::new();
        let mut seen = TypeSeen::new();
        let mut stack: SmallVec<[Type; 4]> = ms.iter().rev().cloned().collect();
        while let Some(m) = stack.pop() {
            match shallow(&m) {
                Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                named @ Type::Ref(_) => {
                    let body = named.lookup_ref(env)?;
                    if seen.insert(named) {
                        stack.push(body);
                    }
                }
                t => {
                    members_set.insert(t);
                }
            }
        }
        let members = members_set.as_slice();
        let primitive = |bit: Typ| {
            members.iter().any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
        };
        if members_set.contains(a)
            || members.iter().any(|m| matches!(m, Type::Any))
            || (matches!(a, Type::Error(_)) && primitive(Typ::Error))
            || (matches!(a, Type::Array(_)) && primitive(Typ::Array))
            || (matches!(a, Type::Map(_)) && primitive(Typ::Map))
        {
            self.track_open_non_generic(a);
            self.track_open_non_generic(b);
            return Ok(());
        }
        // two decided types: the relation over them says, a value's parts
        // spread over the members that take them
        if !a.has_free() {
            let decided: SmallVec<[Type; 4]> =
                members.iter().filter(|m| !m.has_free()).cloned().collect();
            if !decided.is_empty()
                && crate::typ::holds::holds(env, &union_of(decided), a)?
            {
                return Ok(());
            }
        }
        let cells: SmallVec<[&Type; 2]> =
            members.iter().filter(|m| open(m).is_some()).collect();
        if let Type::Primitive(p) = a {
            let rest = members.iter().fold(*p, |rest, m| match m {
                Type::Primitive(q) => rest & !*q,
                _ => rest,
            });
            return match (rest.is_empty(), &cells[..]) {
                (true, _) => Ok(()),
                (false, [m]) => self.constrain(env, &Type::Primitive(rest), m),
                (false, []) => mismatch(env, b, a),
                (false, _) if self.resolving => {
                    self.among(env, &Type::Primitive(rest), b, &cells)
                }
                (false, _) => Ok(self.push_held(a.clone(), b.clone(), false)),
            };
        }
        let takers: SmallVec<[&Type; 2]> =
            members.iter().filter(|m| open(m).is_none() && alike(m, a)).collect();
        match (&takers[..], &cells[..]) {
            ([m], []) | ([], [m]) => self.constrain(env, a, m),
            ([], []) => mismatch(env, b, a),
            // the choice is made once `a` is decided: a decided member
            // takes it or is out, and what is left takes it if it is one
            _ if self.resolving && (self.placing || !a.has_free()) => {
                let (decided, loose): (SmallVec<[&Type; 2]>, SmallVec<[&Type; 2]>) =
                    takers.iter().copied().partition(|m| !m.has_free());
                // a value with open parts goes to every decided member
                // that takes it, together: no order among them decides it
                if a.has_free() {
                    let fits: SmallVec<[&Type; 2]> = decided
                        .iter()
                        .copied()
                        .filter(|m| self.probe(env, a, m))
                        .collect();
                    if !fits.is_empty() {
                        return fits.iter().try_for_each(|m| self.constrain(env, a, m));
                    }
                } else if decided.iter().any(|m| self.attempt(env, a, m)) {
                    return Ok(());
                }
                // a member written in the value's shape takes it before a
                // bare variable does

                let loose_probed = self.attempts == 0 && loose.len() > 1;
                let able: SmallVec<[&Type; 2]> = if loose_probed {
                    let prev = std::mem::replace(&mut self.resolving, false);
                    let able =
                        loose.iter().copied().filter(|m| self.probe(env, a, m)).collect();
                    self.resolving = prev;
                    able
                } else {
                    loose
                };
                match &able[..] {
                    [m] => {
                        let resolved = self.attempting(|s| {
                            let n = s.held.len();
                            s.constrain(env, a, m)?;
                            if loose_probed && s.held.len() > n {
                                bail!("ambiguous choice still deferred")
                            }
                            Ok(())
                        });
                        match resolved {
                            true => Ok(()),
                            false if loose_probed => {
                                Ok(self.push_held(a.clone(), b.clone(), false))
                            }
                            false => self.among(env, a, b, &cells),
                        }
                    }
                    [] => self.among(env, a, b, &cells),
                    _ => Ok(self.push_held(a.clone(), b.clone(), false)),
                }
            }
            _ if self.attempts > 0 => Ok(self.push_held(a.clone(), b.clone(), false)),
            _ => {
                let able: SmallVec<[&Type; 2]> =
                    takers.iter().copied().filter(|m| self.probe(env, a, m)).collect();
                let open_feeder = || {
                    super::open_cells(a).iter().any(|c| {
                        let lower = c.cell_lower();
                        lower.is_empty()
                            || lower.iter().any(|l| l.has_free())
                            || c.peek(|cell| {
                                cell.solving
                                    .as_ref()
                                    .is_some_and(|k| !k.feeders.is_empty())
                            })
                    })
                };
                match (&able[..], &cells[..]) {
                    ([], [])
                        if !b.has_free() && !crate::typ::holds::holds(env, b, a)? =>
                    {
                        mismatch(env, b, a)
                    }
                    ([m], []) => self.constrain(env, a, m),
                    ([], [m]) if !open_feeder() => self.constrain(env, a, m),
                    _ => Ok(self.push_held(a.clone(), b.clone(), false)),
                }
            }
        }
    }

    /// Relate `ErrChain<p> <= ErrChain<q>`. Defer when either payload is still
    /// undecided (if `defer` is true); refuse when a variable or chain-shaped
    /// struct leaves flattening unknown unless `p <= q` already fails.
    pub(super) fn relate_chains(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        p: &Type,
        q: &Type,
        defer: bool,
    ) -> Result<()> {
        let (pd, qd) = (deep(p), deep(q));
        if matches!(pd, Type::Bottom)
            || strictly_identical(&pd, &qd)
            || matches!(qd, Type::Any)
        {
            self.track_open_non_generic(&pd);
            self.track_open_non_generic(&qd);
            return Ok(());
        }
        let mut ambig: Option<anyhow::Error> = None;
        for x in [p, q] {
            match chain_status(env, x)? {
                ChainStatus::AmbiguousVar(v) => {
                    ambig.get_or_insert_with(|| chain_var_ambiguous(&v));
                }
                ChainStatus::AmbiguousStruct => {
                    ambig.get_or_insert_with(chain_struct_ambiguous);
                }
                ChainStatus::Undecided if defer => {
                    let made = self.site();
                    self.push_chain(Chained::Relation(a.clone(), b.clone()), made);
                    return Ok(());
                }
                ChainStatus::Undecided
                | ChainStatus::Always
                | ChainStatus::NeverConcrete
                | ChainStatus::NeverVar(_) => (),
            }
        }
        if let Some(err) = ambig {
            if !self.probe(env, p, q) {
                return self.constrain(env, p, q);
            }
            return Err(err);
        }
        let (p, q) = (chain_error(env, p.clone())?, chain_error(env, q.clone())?);
        self.constrain(env, &p, &q)
    }

    /// A pair with a typedef's name on a side, by what the name stands for.
    fn unfolded(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        let (pa, pb) = (chain_payload(env, a), chain_payload(env, b));
        if let (Some(p), Some(q)) = (&pa, &pb) {
            return self.relate_chains(env, a, b, p, q, true);
        }
        if let Some(p) = pa.as_ref().or(pb.as_ref()) {
            match chain_status(env, p)? {
                ChainStatus::AmbiguousVar(v) => return Err(chain_var_ambiguous(&v)),
                ChainStatus::AmbiguousStruct => return Err(chain_struct_ambiguous()),
                ChainStatus::Undecided => {
                    let made = self.site();
                    self.push_chain(Chained::Relation(a.clone(), b.clone()), made);
                    return Ok(());
                }
                ChainStatus::Always
                | ChainStatus::NeverConcrete
                | ChainStatus::NeverVar(_) => (),
            }
        }
        // two applications of one definition are related by their
        // arguments, each as the definition's body meets its parameter,
        // where the body leaves that no choice, or where an instance's
        // signature is met with its definition's: each argument there is
        // what the instance made of the definition's
        // a parameter at ⊥ is met by what the name stands for (D50)
        let bottom = |r: &crate::typ::TypeRef| {
            r.params.iter().any(|p| matches!(deep(p), Type::Bottom))
        };
        if let (Type::Ref(ra), Type::Ref(rb)) = (a, b)
            && ra.params.len() == rb.params.len()
            && !bottom(ra)
            && let Some((da, db)) = ra.resolve_peek(env).zip(rb.resolve_peek(env))
            && let same_def = da.def_key() == db.def_key()
            && (same_def || variance::bodies_embed(env, &da, &db))
            && let Some(meets) = variance::meets(env, &da)
        {
            let pairs = || ra.params.iter().zip(rb.params.iter()).zip(meets.iter());
            let deriving = self.deriving;
            let by_argument = |m: &variance::Meets| !m.walk() || (deriving && m.asks());
            if pairs().all(|((x, y), m)| by_argument(m) || strictly_identical(x, y)) {
                self.decl_sig = false;
                for ((x, y), m) in pairs().filter(|(_, m)| by_argument(m)) {
                    let holds = m.holds() || m.holds_swapped();
                    let held = m.held() || m.held_swapped();
                    if !same_def && m.held_swapped() {
                        self.constrain(env, y, x)?;
                        if holds {
                            self.constrain(env, x, y)?
                        }
                    } else {
                        if holds {
                            self.constrain(env, x, y)?
                        }
                        if held {
                            self.constrain(env, y, x)?
                        }
                    }
                }
                return Ok(());
            }
        }
        let prints = (self.unfolding.len() + self.unfolded.len() > Prints::FEW)
            .then(|| self.prints.of(a).zip(self.prints.of(b)))
            .flatten();
        let pair = Unfold::new(env, a, b, prints);
        if self.unfolding.iter().chain(self.unfolded.iter()).any(|u| u.is(&pair)) {
            return Ok(());
        }
        let def_key = |t: &Type| match t {
            Type::Ref(r) => r.resolve_peek(env).map(|d| d.def_key()),
            _ => None,
        };
        let key = (def_key(a), def_key(b));
        if self.unfold_steps.get(&key).copied().unwrap_or(0) >= WALK_PAIRS {
            bail!(
                "type check exceeded the recursive expansion limit ({WALK_PAIRS} pairs) \
                 comparing {b} and {a}: annotate the types"
            );
        }
        let expand = |t: &Type| match t {
            Type::Ref(_) => t.lookup_ref(env),
            t => Ok(t.clone()),
        };
        let (x, y) = (expand(a)?, expand(b)?);
        *self.unfold_steps.entry(key).or_insert(0) += 1;
        self.unfolding.push(pair);
        let r = self.constrain(env, &x, &y);
        let pair = self.unfolding.pop();
        match self.unfolding.is_empty() {
            true => {
                self.unfolded.clear();
                self.unfold_steps.clear();
            }
            false if r.is_ok() => self.unfolded.extend(pair),
            false => (),
        }
        // a refusal names the types as they were written, with open cells at
        // their lower bounds
        r.map_err(|e| {
            let is_mismatch =
                e.downcast_ref::<crate::typ::contains::TypeMismatch>().is_some()
                    || e.to_string().starts_with("type mismatch");
            match is_mismatch {
                true => {
                    let (b, a) = (at_lower_bound(b), at_lower_bound(a));
                    crate::typ::contains::TypeMismatch::beyond_bound(env, &b, &a)
                        .unwrap_or_else(|| {
                            anyhow!(
                                "type mismatch {} does not contain {}",
                                crate::typ::print::BriefAsIs(&b),
                                crate::typ::print::BriefAsIs(&a)
                            )
                        })
                }
                false => e,
            }
        })
    }

    /// What the result of `ft` is read to make is made by its calls. An
    /// instance's types are fitted to what the check decided, where its
    /// copies carry what the check's calls made.
    pub(super) fn made_by_calls(&mut self, ft: &FnType) {
        if self.deriving {
            return;
        }
        for v in cells_in(&ft.rtype).iter().filter(|v| reads_type(v)) {
            self.has_type_directed = true;
            self.write(v, Kept::Made);
        }
    }

    /// `f` may be called wherever `g` may be.
    fn fn_below(&mut self, env: &Env, f: &FnType, g: &FnType) -> Result<()> {
        // a function that goes where a function type is held is called
        // through it: what its result's type is read to make is made
        self.made_by_calls(f);
        let signature = std::mem::take(&mut self.signature);
        let decl_sig = std::mem::take(&mut self.decl_sig);
        let positional = |ft: &FnType| -> SmallVec<[Type; 4]> {
            let args = ft.args.iter();
            args.filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
                .map(|a| a.typ.clone())
                .collect()
        };
        let labeled = |ft: &FnType| -> SmallVec<[(ArcStr, FnArgType); 4]> {
            ft.args
                .iter()
                .filter_map(|a| a.label().map(|n| (n.clone(), a.clone())))
                .collect()
        };
        let (fp, gp) = (positional(f), positional(g));
        // a site's view of its callee lists the arguments its call passes,
        // and a variadic callee takes the rest of them; a function held
        // as another type is called as that type says
        let rest = match (&f.vargs, &g.vargs) {
            (Some(fv), None) if signature => Some(fv),
            (Some(fv), Some(gv)) => {
                self.constrain(env, gv, fv)?;
                None
            }
            (None, None) => None,
            (Some(_), None) => bail!(
                "type mismatch: a variadic function where one of {} arguments is wanted",
                gp.len()
            ),
            (None, Some(_)) => bail!(
                "type mismatch: a function of {} arguments where a variadic one is wanted",
                fp.len()
            ),
        };
        if fp.len() > gp.len() || (fp.len() < gp.len() && rest.is_none()) {
            bail!(
                "type mismatch: a function of {} arguments where one of {} is wanted",
                fp.len(),
                gp.len()
            )
        }
        for (i, ga) in gp.iter().enumerate() {
            match (fp.get(i), rest) {
                (Some(fa), _) => {
                    self.constrain(env, ga, fa).map_err(|e| takes_nothing(fa, e))?
                }
                (None, Some(fv)) => self.constrain(env, ga, fv)?,
                (None, None) => (),
            }
        }
        let (fl, gl) = (labeled(f), labeled(g));
        // a label `f` lets a call leave out: a call through `g` that leaves
        // it out passes `f`'s default, as if the call had written it
        for (name, fa) in fl.iter().filter(|(_, a)| a.kind.has_default()) {
            match gl.iter().find(|(n, _)| n == name) {
                // every call through `g` passes it
                Some((_, ga)) if !ga.kind.has_default() => (),
                // an instance's signature is its own: it holds the default
                // where its call leaves a label it lists out, and no call
                // goes through it
                Some((_, ga)) if signature => {
                    if self.leaves.contains(name) {
                        self.omitted(env, name, fa)?;
                        if let (Some(given), Some(wanted)) =
                            (fa.kind.own_default(), ga.kind.default())
                        {
                            let (given, wanted) =
                                (given.clone(), wanted.of(&ga.typ).clone());
                            self.constrain(env, &given, &wanted)?;
                        }
                    }
                }
                // a direct call site's view (`fit_callee`) omits the label
                None if signature => self.omitted(env, name, fa)?,
                // top-level declaration (`val` or direct annotated `let`)
                Some((_, ga)) if decl_sig => {
                    if let (Some(given), Some(wanted)) =
                        (fa.kind.default(), ga.kind.default())
                    {
                        let (given, wanted) =
                            (given.of(&fa.typ).clone(), wanted.of(&ga.typ).clone());
                        self.constrain(env, &given, &wanted).map_err(|e| {
                            Told::over(
                                e,
                                &format!(
                                    "the default of #{name} does not fit `?#{name}: \
                                     {wanted}`: write the default's type in the \
                                     declared type (`?#{name}: {wanted} = {given}`)",
                                    given = written_type(&given)
                                ),
                            )
                        })?;
                    }
                }
                // deriving an instance of a definition already checked
                Some((_, ga)) if self.deriving => {
                    if let (Some(given), Some(wanted)) =
                        (fa.kind.default(), ga.kind.default())
                    {
                        let (given, wanted) =
                            (given.of(&fa.typ).clone(), wanted.of(&ga.typ).clone());
                        self.constrain(env, &given, &wanted)?;
                    }
                }
                Some(_) => bail!(
                    "a function with defaulted label ?#{name} cannot be \
                     passed through a function type with optional ?#{name}: defaults are \
                     only allowed on direct calls (wrap the call in a lambda)"
                ),
                None => bail!(
                    "a function with defaulted label ?#{name} cannot be \
                     passed where #{name} is omitted: defaults are only allowed on \
                     direct calls (wrap the call in a lambda)"
                ),
            }
        }
        for (name, ga) in gl.iter() {
            match fl.iter().find(|(n, _)| n == name) {
                Some((_, fa)) if ga.kind.has_default() && !fa.kind.has_default() => {
                    bail!("type mismatch: #{name} is required")
                }
                Some((_, fa)) => self.constrain(env, &ga.typ, &fa.typ)?,
                None => bail!("type mismatch: no argument #{name}"),
            }
        }
        if let Some((name, _)) = fl
            .iter()
            .find(|(n, a)| !a.kind.has_default() && !gl.iter().any(|(m, _)| m == n))
        {
            bail!("type mismatch: #{name} is required")
        }
        self.constrain(env, &f.rtype, &g.rtype)?;
        self.constrain(env, &f.throws, &g.throws)
    }

    /// Whether every type in `ts` shares a value under compatibility testing
    /// (`both(..., test = true)`): returns their common upper bound, or refuses
    /// the prefix that shares no value.
    pub(super) fn meet_compatible(&self, env: &Env, ts: &[Type]) -> Result<Type> {
        let mut active: SmallVec<[Type; 4]> = SmallVec::new();
        for u in ts.iter() {
            let d = deep(u);
            if !matches!(d, Type::Bottom | Type::Any) {
                active.push(d);
            }
        }
        if active.is_empty() {
            return Ok(Type::Bottom);
        }
        if active.len() == 1 {
            return Ok(active.swap_remove(0));
        }
        let mut common = Type::Any;
        for (i, u) in active.iter().enumerate() {
            // as a test meets them: two function types, two references
            // or two abstract types may share values no walk can list
            common = self.both(env, true, &common, u);
            if matches!(common, Type::Bottom) {
                bail!("{}", used_as(&active[..=i]))
            }
        }
        Ok(common)
    }

    /// The one of `ts` every other holds; nothing demanded is bottom.
    pub(super) fn meet(&mut self, env: &Env, ts: &[Type]) -> Result<Type> {
        self.meet_in(env, ts, true)
    }

    pub(super) fn meet_in(&mut self, env: &Env, ts: &[Type], keep: bool) -> Result<Type> {
        if ts.is_empty() {
            return Ok(Type::Bottom);
        }
        fn holds_bottom(t: &Type) -> bool {
            fn go(t: &Type, seen: &mut AHashSet<usize>) -> bool {
                ensure_sufficient(|| {
                    let s = shallow(t);
                    if matches!(s, Type::Bottom) {
                        return true;
                    }
                    if let Some(a) = node_addr(&s)
                        && !seen.insert(a)
                    {
                        return false;
                    }
                    let mut hit = false;
                    let _ = s.try_for_each_child::<()>(&mut |c| {
                        if go(c, seen) {
                            hit = true;
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    });
                    hit
                })
            }
            go(t, &mut LPooled::take())
        }
        // Try fully-decided candidates first so e.g. `i64` matches `['b, null]`
        // and decides `'b := i64` rather than letting `['b, null]` fail first.
        for t in ts.iter().filter(|t| !t.has_free()) {
            if self.trying(keep, |s| ts.iter().try_for_each(|o| s.constrain(env, t, o))) {
                return Ok(t.clone());
            }
        }
        // a name is the union or the primitives it stands for
        let stood: SmallVec<[Type; 4]> =
            ts.iter().map(|t| stands_for(env, t)).collect::<Result<_>>()?;
        let has_non_bottom = ts.iter().any(|o| !holds_bottom(o));
        // the members across all union demands that every bound holds meet them all
        let mut all_kept: SmallVec<[Type; 4]> = SmallVec::new();
        for t in stood.iter() {
            let Type::Set(ms) = t else { continue };
            for m in ms.iter() {
                if !matches!(shallow(m), Type::Bottom)
                    && (!has_non_bottom || !holds_bottom(m))
                    && ts.iter().all(|o| self.probe(env, m, o))
                    && !all_kept.iter().any(|k| strictly_identical(k, m))
                {
                    all_kept.push(m.clone());
                }
            }
        }
        if !all_kept.is_empty() {
            let u = join(env, &all_kept)?;
            if self.trying(keep, |s| ts.iter().try_for_each(|o| s.constrain(env, &u, o)))
            {
                return Ok(u);
            }
        }
        let common = stood.iter().try_fold(None, |acc: Option<_>, t| match (acc, t) {
            (None, Type::Primitive(p)) => Some(Some(*p)),
            (Some(a), Type::Primitive(p)) => Some(Some(a & *p)),
            _ => None,
        });
        match common {
            Some(Some(p)) if !p.is_empty() => Ok(Type::Primitive(p)),
            _ => {
                for t in ts.iter().filter(|t| t.has_free()) {
                    if self.trying(keep, |s| {
                        ts.iter().try_for_each(|o| s.constrain(env, t, o))
                    }) {
                        return Ok(t.clone());
                    }
                }
                let inter = ts.iter().fold(None, |acc: Option<Type>, t| {
                    let s = deep(t);
                    Some(match acc {
                        None => s,
                        Some(a) => self.both(env, false, &a, &s),
                    })
                });
                if let Some(u) = inter {
                    if !matches!(u, Type::Bottom)
                        && self.trying(keep, |s| {
                            ts.iter().try_for_each(|o| s.constrain(env, &u, o))
                        })
                    {
                        return Ok(u);
                    }
                }
                // two of them that share no value say it
                let apart = |a: &Type, b: &Type| {
                    let (a, b) = (deep(a), deep(b));
                    matches!(self.both(env, true, &a, &b), Type::Bottom)
                };
                let pair = ts.iter().enumerate().find_map(|(i, a)| {
                    let b = ts[i + 1..].iter().find(|b| apart(a, b))?;
                    Some([a.clone(), b.clone()])
                });
                match pair {
                    Some(pair) => bail!(used_as(&pair)),
                    None => bail!(used_as(ts)),
                }
            }
        }
    }
}
