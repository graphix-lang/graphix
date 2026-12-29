use super::uses::members_of;
use super::{
    Added, Asked, Cells, Kept, Polarity, Prints, SealedSink, Site, Solving, TypeSeen,
    UNNAMED, Unfold, Use, alike, at_lower_bound, cells_of, debug, deep, depth, feeders,
    fix::{
        compared_vars, incomparable, kinds_apart, refuse_bottom_type_directed_with_role,
    },
    flowing,
    generalize::takes_nothing,
    is_predicate, isolated, known, open, placed, quantified, reads_type, scheme,
    settled_told, shallow, singleton, solver_step, traced_cells, union_of, use_at,
    use_count, with,
};
use crate::{
    LambdaId, TypArc, TypSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, FnArgType, FnType, PinnedKeySet, PinnedNodeSet, PrintFlag,
        RigidGroup, RigidId, TVar, TraitId, Type,
        mismatch::TypeMismatch,
        setops::{
            WALK_PAIRS, fn_strictly_identical, strictly_identical, union_identical,
        },
        sub::{self, FnPolicy, SubErr, SubMode, SubResult},
        tvar::{
            AtLevel, Fresh, Level, Message, ShortName, bind_epoch, printed_rigid_name,
        },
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
    borrow::Cow,
    hash::{Hash, Hasher},
    ops::ControlFlow,
};

/// Whether each pair can be made one type at once, by a solver of its
/// own that keeps nothing. The solver marks every open cell it meets as a
/// check's, so the open cells of `pairs` are copies no one else holds.
pub fn unifies(env: &Env, pairs: &[(&Type, &Type)]) -> bool {
    super::scoped(|| {
        let _at = AtLevel::enter(Level::TOP);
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
        let _open_guard = super::UnifyingOpenGuard::enter();
        let mut unifying_open: SmallVec<[usize; 4]> = SmallVec::new();
        for (&old_addr, copy) in known.iter() {
            copy.set_level(Level::TOP);
            if super::unifying_open_has(old_addr) {
                unifying_open.push(copy.cell_addr());
            }
        }
        for &addr in unifying_open.iter() {
            super::UnifyingOpenGuard::push_one(addr);
        }
        let mut s =
            Solving { sealed: true, unifying: true, unifying_open, ..Solving::default() };
        let res = copied
            .iter()
            .try_for_each(|(a, b)| s.equal(env, a, b))
            .and_then(|()| s.finish(env));
        s.release();
        res.is_ok()
    })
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
    let (target_rigid, group) = target.skolemize_quant(Level::TOP);
    let mut taken: Option<SmallVec<[Option<Type>; 4]>> = None;
    let ok = Solving { unifying: true, ..Solving::default() }.trying(false, |s| {
        s.equal(env, head, &target_rigid)?;
        taken = Some(
            params
                .iter()
                .map(|p| {
                    p.binding()
                        .or_else(|| match &p.cell_lower()[..] {
                            [] => None,
                            [one] => Some(one.clone()),
                            many => {
                                Some(Type::Set(TypSlice::from_iter(many.iter().cloned())))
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
        Ok::<(), anyhow::Error>(())
    });
    ok.then(|| {
        let mut out = taken.unwrap();
        if let Some((gid, vars)) = group {
            for slot in out.iter_mut() {
                if let Some(t) = slot {
                    *t = t.unskolemize_types_cloned(gid, &vars);
                }
            }
        }
        out
    })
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
    let (target_rigid, _) = target.skolemize_quant(Level::TOP);
    let mut s = Solving { sealed: true, unifying: true, ..Solving::default() };
    let res = s.equal(env, head, &target_rigid).and_then(|()| s.finish(env));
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

fn join_head_unfolded(env: &Env, t: &Type) -> (JoinHead, Type) {
    let mut cur = shallow(t);
    for _ in 0..16 {
        match &cur {
            Type::Ref(r) if r.params.is_empty() && !cur.is_trait_ref(env) => {
                match cur.lookup_ref(env) {
                    Ok(body) => cur = shallow(&body),
                    Err(_) => return (JoinHead::Broad, cur),
                }
            }
            Type::Variant(tag, args, _) => {
                return (JoinHead::Variant(tag.clone(), args.len()), cur);
            }
            Type::Tuple(ts) => return (JoinHead::Tuple(ts.len()), cur),
            Type::Struct(fs) => {
                let mut h = AHasher::default();
                for (n, _, _) in fs.iter() {
                    n.hash(&mut h);
                }
                return (JoinHead::Struct(h.finish(), fs.len()), cur);
            }
            Type::Abstract { id, params } => {
                return (JoinHead::Abstract(*id, params.len()), cur);
            }
            Type::List(_) => return (JoinHead::List, cur),
            Type::Fn(_) => return (JoinHead::Fn, cur),
            Type::ByRef(..) => return (JoinHead::ByRef, cur),
            _ => return (JoinHead::Broad, cur),
        }
    }
    (JoinHead::Broad, cur)
}

#[derive(Default)]
struct StructBucket {
    disc_field: Option<usize>,
    by_tag: LPooled<AHashMap<(ArcStr, usize), SmallVec<[usize; 2]>>>,
    broad: SmallVec<[usize; 4]>,
}

impl StructBucket {
    fn tag_of(&self, t: &Type) -> Option<(ArcStr, usize)> {
        let d = self.disc_field?;
        let Type::Struct(fs) = t else { return None };
        let (_, ft, _) = fs.get(d)?;
        match &shallow(ft) {
            Type::Variant(tag, args, _) => Some((tag.clone(), args.len())),
            _ => None,
        }
    }

    fn init_disc(&mut self, t: &Type) {
        if self.disc_field.is_none()
            && self.by_tag.is_empty()
            && self.broad.is_empty()
            && let Type::Struct(fs) = t
        {
            self.disc_field =
                fs.iter().position(|(_, ft, _)| matches!(shallow(ft), Type::Variant(..)));
        }
    }

    fn retain_live(&mut self, kept: &[Option<(&Type, bool)>]) {
        self.broad.retain(|i| kept[*i].is_some());
        for bucket in self.by_tag.values_mut() {
            bucket.retain(|i| kept[*i].is_some());
        }
    }
}

/// Structural fingerprint for `join_flows` deduplication: any two
/// `union_identical` types produce the same key.
fn flow_key(t: &Type) -> u64 {
    let mut h = AHasher::default();
    match t {
        Type::Struct(fs) => {
            1u8.hash(&mut h);
            fs.len().hash(&mut h);
            for (n, ft, _) in fs.iter() {
                n.hash(&mut h);
                match &shallow(ft) {
                    Type::Variant(tag, args, _) => {
                        1u8.hash(&mut h);
                        tag.hash(&mut h);
                        args.len().hash(&mut h);
                    }
                    Type::Primitive(p) => {
                        2u8.hash(&mut h);
                        p.bits().hash(&mut h);
                    }
                    Type::Set(_) => 3u8.hash(&mut h),
                    Type::Tuple(xs) => {
                        4u8.hash(&mut h);
                        xs.len().hash(&mut h);
                    }
                    Type::Struct(xs) => {
                        5u8.hash(&mut h);
                        xs.len().hash(&mut h);
                    }
                    Type::Array(_) => 6u8.hash(&mut h),
                    Type::List(_) => 7u8.hash(&mut h),
                    _ => 0u8.hash(&mut h),
                }
            }
        }
        Type::Variant(tag, args, _) => {
            2u8.hash(&mut h);
            tag.hash(&mut h);
            args.len().hash(&mut h);
        }
        Type::Tuple(xs) => {
            3u8.hash(&mut h);
            xs.len().hash(&mut h);
        }
        Type::Array(_) => 4u8.hash(&mut h),
        Type::List(_) => 5u8.hash(&mut h),
        Type::Map(_) => 6u8.hash(&mut h),
        Type::Error(_) => 7u8.hash(&mut h),
        Type::Fn(_) => 8u8.hash(&mut h),
        Type::ByRef(m, _) => {
            9u8.hash(&mut h);
            (*m as u8).hash(&mut h);
        }
        Type::Abstract { id, params } => {
            10u8.hash(&mut h);
            id.hash(&mut h);
            params.len().hash(&mut h);
        }
        _ => 0u8.hash(&mut h),
    }
    h.finish()
}

/// Whether a field alone, a primitive or a bare tag in both, says that the
/// record `a` does not hold the record `b` of the same field names.
fn apart(a: &Type, b: &Type) -> bool {
    fn leaf(t: &Type) -> Cow<'_, Type> {
        match t {
            Type::TVar(_) | Type::Settled(_) => Cow::Owned(shallow(t)),
            t => Cow::Borrowed(t),
        }
    }
    let (Type::Struct(xs), Type::Struct(ys)) = (a, b) else { return false };
    xs.iter().zip(ys.iter()).any(|((_, x, _), (_, y, _))| match (&*leaf(x), &*leaf(y)) {
        (Type::Primitive(x), Type::Primitive(y)) => !x.contains(*y),
        (Type::Variant(x, ..), Type::Variant(y, ..)) => x != y,
        _ => false,
    })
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
    let mut by_struct: LPooled<AHashMap<(u64, usize), StructBucket>> = LPooled::take();
    let mut broad: LPooled<Vec<usize>> = LPooled::take();
    let mut all_decided: LPooled<Vec<usize>> = LPooled::take();
    for t in ts.iter() {
        let free = t.has_free();
        if free {
            kept.push(Some((t, true)));
            continue;
        }
        let (head, unfolded) = join_head_unfolded(env, t);
        let mut held = false;
        match head {
            JoinHead::Broad => {
                for &i in all_decided.iter() {
                    if let Some((k, false)) = kept[i]
                        && k.contains(env, t)?
                    {
                        held = true;
                        break;
                    }
                }
            }
            JoinHead::Struct(fh, n) => {
                if let Some(sb) = by_struct.get(&(fh, n)) {
                    match sb.tag_of(&unfolded) {
                        Some(tag) => {
                            if let Some(bucket) = sb.by_tag.get(&tag) {
                                solver_step(bucket.len());
                                for &i in bucket.iter() {
                                    if let Some((k, false)) = kept[i]
                                        && !apart(k, t)
                                        && k.contains(env, t)?
                                    {
                                        held = true;
                                        break;
                                    }
                                }
                            }
                            if !held {
                                for &i in sb.broad.iter() {
                                    if let Some((k, false)) = kept[i]
                                        && !apart(k, t)
                                        && k.contains(env, t)?
                                    {
                                        held = true;
                                        break;
                                    }
                                }
                            }
                        }
                        None => {
                            for &i in sb.broad.iter() {
                                if let Some((k, false)) = kept[i]
                                    && !apart(k, t)
                                    && k.contains(env, t)?
                                {
                                    held = true;
                                    break;
                                }
                            }
                            if !held {
                                'all_tags: for bucket in sb.by_tag.values() {
                                    for &i in bucket.iter() {
                                        if let Some((k, false)) = kept[i]
                                            && !apart(k, t)
                                            && k.contains(env, t)?
                                        {
                                            held = true;
                                            break 'all_tags;
                                        }
                                    }
                                }
                            }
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
            _ => {
                if let Some(bucket) = by_head.get(&head) {
                    for &i in bucket.iter() {
                        if let Some((k, false)) = kept[i]
                            && !apart(k, t)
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
        }
        if held {
            continue;
        }
        let mut evicted = false;
        match head {
            JoinHead::Broad => {
                for &i in all_decided.iter() {
                    if let Some((k, false)) = kept[i]
                        && t.contains(env, k)?
                    {
                        kept[i] = None;
                        evicted = true;
                    }
                }
            }
            JoinHead::Struct(fh, n) => {
                if let Some(sb) = by_struct.get(&(fh, n)) {
                    match sb.tag_of(&unfolded) {
                        Some(tag) => {
                            if let Some(bucket) = sb.by_tag.get(&tag) {
                                solver_step(bucket.len());
                                for &i in bucket.iter() {
                                    if let Some((k, false)) = kept[i]
                                        && !apart(t, k)
                                        && t.contains(env, k)?
                                    {
                                        kept[i] = None;
                                        evicted = true;
                                    }
                                }
                            }
                            for &i in sb.broad.iter() {
                                if let Some((k, false)) = kept[i]
                                    && !apart(t, k)
                                    && t.contains(env, k)?
                                {
                                    kept[i] = None;
                                    evicted = true;
                                }
                            }
                        }
                        None => {
                            for &i in sb.broad.iter() {
                                if let Some((k, false)) = kept[i]
                                    && !apart(t, k)
                                    && t.contains(env, k)?
                                {
                                    kept[i] = None;
                                    evicted = true;
                                }
                            }
                            for bucket in sb.by_tag.values() {
                                for &i in bucket.iter() {
                                    if let Some((k, false)) = kept[i]
                                        && !apart(t, k)
                                        && t.contains(env, k)?
                                    {
                                        kept[i] = None;
                                        evicted = true;
                                    }
                                }
                            }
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
            _ => {
                if let Some(bucket) = by_head.get(&head) {
                    for &i in bucket.iter() {
                        if let Some((k, false)) = kept[i]
                            && !apart(t, k)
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
        }
        if evicted {
            all_decided.retain(|&i| kept[i].is_some());
            broad.retain(|&i| kept[i].is_some());
            match head {
                JoinHead::Broad => {
                    for bucket in by_head.values_mut() {
                        bucket.retain(|i| kept[*i].is_some());
                    }
                    for sb in by_struct.values_mut() {
                        sb.retain_live(&kept);
                    }
                }
                JoinHead::Struct(fh, n) => {
                    if let Some(sb) = by_struct.get_mut(&(fh, n)) {
                        match sb.tag_of(&unfolded) {
                            Some(tag) => {
                                sb.broad.retain(|i| kept[*i].is_some());
                                if let Some(bucket) = sb.by_tag.get_mut(&tag) {
                                    bucket.retain(|i| kept[*i].is_some());
                                }
                            }
                            None => sb.retain_live(&kept),
                        }
                    }
                }
                _ => {
                    if let Some(bucket) = by_head.get_mut(&head) {
                        bucket.retain(|i| kept[*i].is_some());
                    }
                }
            }
        }
        let idx = kept.len();
        kept.push(Some((t, false)));
        all_decided.push(idx);
        match head {
            JoinHead::Broad => broad.push(idx),
            JoinHead::Struct(fh, n) => {
                let sb = by_struct.entry((fh, n)).or_default();
                sb.init_disc(&unfolded);
                match sb.tag_of(&unfolded) {
                    Some(tag) => sb.by_tag.entry(tag).or_default().push(idx),
                    None => sb.broad.push(idx),
                }
            }
            head => by_head.entry(head).or_default().push(idx),
        }
    }
    Ok(union_of(kept.drain(..).flatten().map(|(t, _)| t.clone())))
}

/// Whether `a` and `b` are one cell or one node.
pub(super) fn one_node(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
        (Type::Rigid(x), Type::Rigid(y)) => x.same_rigid(y),
        (Type::Scheme(x), Type::Scheme(y)) => x.same_scheme(y),
        (Type::Ref(x), Type::Ref(y)) => TypArc::ptr_eq(x, y),
        _ => a.same_node(b),
    }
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

/// Cached check on [`Solving`] for whether a type contains any function type
/// with a defaulted label (`?#`), expanding typedef references. Keeps decided
/// ground fast paths from bypassing `fn_below`'s refusal of higher-order
/// defaulted labels while amortizing typedef-chain walks to O(1) per def.
impl Solving {
    fn allow_fast(&mut self, env: &Env, t: &Type) -> bool {
        !self.check_defaulted_labels || self.decl_sig || !self.has_default_label(env, t)
    }

    fn allow_fast_pair(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        !self.check_defaulted_labels
            || self.decl_sig
            || (!self.has_default_label(env, a) && !self.has_default_label(env, b))
    }

    fn has_default_label(&mut self, env: &Env, t: &Type) -> bool {
        match t {
            Type::Primitive(_)
            | Type::Bottom
            | Type::Any
            | Type::Bound(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Local(_)
            | Type::Hole => return false,
            Type::TVar(tv) if tv.binding().is_none() => return false,
            Type::Ref(tr) if tr.params.is_empty() => {
                if let Some(def) = tr.resolve_peek(env)
                    && let Some(&cached) = self.def_default_label.get(&def.def_key())
                {
                    return cached;
                }
            }
            _ => (),
        }
        let mut nodes = PinnedNodeSet::new();
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut active_refs: SmallVec<[crate::typ::TypeDefId; 4]> = SmallVec::new();
        let mut cycle = false;
        self.has_default_label_walk(
            env,
            t,
            &mut nodes,
            &mut cells,
            &mut active_refs,
            &mut cycle,
        )
    }

    fn has_default_label_walk(
        &mut self,
        env: &Env,
        t: &Type,
        nodes: &mut PinnedNodeSet,
        cells: &mut AHashSet<usize>,
        active_refs: &mut SmallVec<[crate::typ::TypeDefId; 4]>,
        hit_cycle: &mut bool,
    ) -> bool {
        ensure_sufficient(|| {
            if !nodes.visit_part(t) {
                return false;
            }
            match t {
                Type::Primitive(_)
                | Type::Bottom
                | Type::Any
                | Type::Bound(_)
                | Type::Param(_)
                | Type::Rigid(_)
                | Type::Local(_)
                | Type::Hole => false,
                Type::TVar(tv) => {
                    if !cells.insert(tv.cell_addr()) {
                        return false;
                    }
                    tv.binding().is_some_and(|b| {
                        self.has_default_label_walk(
                            env,
                            &b,
                            nodes,
                            cells,
                            active_refs,
                            hit_cycle,
                        )
                    })
                }
                Type::Fn(ft) => {
                    ft.args.iter().any(|a| a.has_default())
                        || ft.args.iter().any(|a| {
                            self.has_default_label_walk(
                                env,
                                &a.typ,
                                nodes,
                                cells,
                                active_refs,
                                hit_cycle,
                            )
                        })
                        || ft.vargs.as_ref().is_some_and(|v| {
                            self.has_default_label_walk(
                                env,
                                v,
                                nodes,
                                cells,
                                active_refs,
                                hit_cycle,
                            )
                        })
                        || self.has_default_label_walk(
                            env,
                            &ft.rtype,
                            nodes,
                            cells,
                            active_refs,
                            hit_cycle,
                        )
                        || self.has_default_label_walk(
                            env,
                            &ft.throws,
                            nodes,
                            cells,
                            active_refs,
                            hit_cycle,
                        )
                }
                Type::Ref(tr) => {
                    if tr.params.iter().any(|p| {
                        self.has_default_label_walk(
                            env,
                            p,
                            nodes,
                            cells,
                            active_refs,
                            hit_cycle,
                        )
                    }) {
                        return true;
                    }
                    let Some(def) = tr.resolve_peek(env) else {
                        return false;
                    };
                    let key = def.def_key();
                    if let Some(&cached) = self.def_default_label.get(&key) {
                        return cached;
                    }
                    if active_refs.contains(&key) {
                        *hit_cycle = true;
                        return false;
                    }
                    active_refs.push(key);
                    let mut sub_cycle = false;
                    let found = self.has_default_label_walk(
                        env,
                        def.typ(),
                        nodes,
                        cells,
                        active_refs,
                        &mut sub_cycle,
                    );
                    active_refs.pop();
                    if found || !sub_cycle {
                        self.def_default_label.insert(key, found);
                    } else {
                        *hit_cycle = true;
                    }
                    found
                }
                _ => {
                    let mut hit = false;
                    t.for_each_child(&mut |c| {
                        if !hit
                            && self.has_default_label_walk(
                                env,
                                c,
                                nodes,
                                cells,
                                active_refs,
                                hit_cycle,
                            )
                        {
                            hit = true;
                        }
                    });
                    hit
                }
            }
        })
    }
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
        s.quantify(made, outer.depth());
        let level = Level::Def { depth: outer.depth() + 1, owner: LambdaId::new() };
        let _at = AtLevel::enter(level);
        let held = declared.open_schemes_for_fits(level);
        // a variable passed to a typedef's bounded parameter is within
        // the bound, as wherever the name is written: here, and in each
        // instance a client takes of the declaration
        bounded_by_names(env, &held)?;
        bounded_by_names(env, declared)?;
        // the declaration's variables, in declared quantifier order first, then
        // any remaining variables reached through positions or bounds
        let mut constants = Cells::new();
        if let Type::Fn(ft) = &held {
            ft.each_quantifier(|_, tv| {
                if let Some(open) = tv.open_cell() {
                    constants.insert(&open);
                }
            });
        }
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
        let built = RigidGroup::from_tvars(&constants.met, Some(level), false, 0);
        let group_id = built.id;
        let constant_ids: LPooled<AHashSet<RigidId>> =
            (0..built.vars.len() as u32).map(|i| RigidId(group_id, i)).collect();
        let held = held.replace_cells(&built.map).unwrap_or(held);
        let one = s.instantiate(made, Level::GENERIC.depth() - 1, level);
        let sealed = std::mem::replace(&mut s.sealed, true);
        let res = (|| -> Result<()> {
            // CR claude for claude: [bug/medium] An implementation whose `let` is not
            // generalized (a data literal, a call's result, a field read, a select) is
            // an outer open cell here, so the declaration's rigid variables are
            // extruded to that cell's level and refused, even where everything the cell
            // holds is decided and fits. `val c: {n: i64, on: [fn(x: 'a) -> null,
            // null]}` over `let c = {n: 1, on: null}` is refused, and so is `val f:
            // fn(x: 'a) -> i64` over `let f = k(0)` typed `fn(x: Any) -> i64`; each is
            // accepted once the let is annotated with the very type the message prints.
            // A trait method's value is judged here too and behaves the same. The
            // message says the implementation writes 'a to a binding outside its let,
            // though nothing is written, and it does not name that annotation. Where
            // `standing_whole(&one)` leaves no open cell, fix the implementation's cell
            // at that type, as the annotation does, and relate that; keep this path for
            // one that still has an undecided cell. Relating the standing type without
            // fixing the cell is unsound: a later val's check can still widen it (`val
            // r: &mut [null, i64]` over `let mut x = null; let (r, q) = (&mut x, 0)`).
            // probe:
            // design/review-2026-12-26/repro/x-check-build-val-refuses-decided-let.sh
            // (x-check-build-02)
            s.constrain_decl(env, &one, &held)?;
            // the instance is decided here, where the declaration's
            // variables are still constants and sealed remains active
            s.generalize(env, &held, outer.depth(), mark)?;
            s.fix_scope(env, outer.depth() + 1, None, true, mark)?;
            let mentions = |t: &Type| t.has_rigid_group(group_id);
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
                            s.hold_declared_in(env, dt, p, Some(&constant_ids))?;
                        }
                    }
                    Ok(())
                } else {
                    s.hold(env, name, preds, dt)
                }
            };
            let tail = s.judged.split_off(mark.judged.min(s.judged.len()));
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
                }
                if !is_isolated && (!hit || dt.has_free()) {
                    s.judged.push(v);
                }
            }
            let tail = s.asked.split_off(mark.asked.min(s.asked.len()));
            for asked in tail {
                let Asked(t, predicates, name) = &*asked;
                let dt = deep(t);
                let hit = mentions(&dt);
                if hit || (is_isolated && !dt.has_free()) {
                    check_predicates(s, name, predicates, &dt)?;
                }
                if !is_isolated && (!hit || dt.has_free()) {
                    s.asked.push(asked);
                }
            }
            let number = Type::Primitive(Typ::number());
            let tail = s.compared.split_off(mark.compared.min(s.compared.len()));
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
            let tail = s
                .compared_kinds
                .split_off(mark.compared_kinds.min(s.compared_kinds.len()));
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
            if let Some((var, receiver)) = s.sunk.take() {
                return Err(anyhow::Error::new(SealedSink { var, receiver }));
            }
            Ok(())
        })();
        s.sealed = sealed;
        if is_isolated {
            s.release();
        } else if res.is_ok() {
            s.unskolemize_since(mark, group_id, &built.vars, &[made]);
        }
        res
    };
    match with(|s| fits(s, false)) {
        Some(r) => r,
        None => super::scoped(|| {
            let mut s = Solving { check_defaulted_labels: true, ..isolated() };
            fits(&mut s, true).inspect_err(super::freeze_err)
        }),
    }
}

/// Bind an open default-value placeholder cell `tv` to the default expression's
/// type `row`, refusing a cyclic binding (`InfiniteType`).
pub fn bind_default(tv: &TVar, row: &Type) -> bool {
    if matches!(row, Type::TVar(r) if r.cell_addr() == tv.cell_addr()) {
        return true;
    }
    if tv.would_cycle(row) {
        return false;
    }
    tv.try_write(|c| c.set_binding(Some(row.clone())));
    true
}

/// A method of a trait whose `self` is a constructor, as the
/// implementation for `target` (a type with a hole) types it: each
/// `self<X>` of the declared `sig` is `target` with `X` in its hole.
pub fn method_typing(sig: &Type, target: &Type) -> Type {
    fn at(t: &Type, target: &Type) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::App(head, arg)
                if matches!(&**head, Type::TVar(v) if &*v.name == "self")
                    || matches!(&**head, Type::Scheme(sr) if &*sr.name == "self") =>
            {
                let arg = at(arg, target).unwrap_or_else(|| (**arg).clone());
                target.fill_hole(&arg)
            }
            t => t.cow_children(&mut |c| at(c, target)),
        })
    }
    at(sig, target).unwrap_or_else(|| sig.clone())
}

// CR claude for claude: [perf/medium] Four short helpers and one call take 210 G
// instructions (36 s) to check in a near-release build, and more to build: `let g = |x|
// f2(f2(x))`, where f2 calls a selecting helper three times. With `f1(f1(f2(x)))` for
// the body it is 2.6 G in a debug build, `f1(f2(x))` 1.6 G, and without the call 0.3 s.
// 97% of the time is in `Type::contains` under `join_flows`, called from
// `Solving::settled_in` as the call's cells are fixed. The same on 02006be5a; b30e3195f
// takes over 60 s. Not looked for: whether the union joined there doubles with each
// call, or the comparisons repeat over types that share their parts. About 1 of 6,000
// random programs of nested helper calls. probe:
// design/review-2026-12-26/repro/fix27-a-03-slow-check-of-called-helper.gx (fix27-a-03)

/// The members of `t`, a union or the name of one, where one is an open cell.
fn open_union(env: &Env, t: &Type) -> Result<Option<TypSlice<Type>>> {
    let ms = match t {
        Type::Set(ms) => ms.clone(),
        Type::Ref(tr)
            if !tr.params.is_empty()
                && t.has_unbound()
                && env.trait_of_ref(tr).is_none() =>
        {
            match &shallow(&t.lookup_ref(env)?) {
                Type::Set(ms) => ms.clone(),
                _ => return Ok(None),
            }
        }
        _ => return Ok(None),
    };
    let flows = |m: &Type| open(&shallow(m)).is_some_and(|v| !reads_type(v));
    Ok(ms.iter().any(flows).then_some(ms))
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
        let mut complex_by: LPooled<AHashMap<u64, SmallVec<[usize; 2]>>> =
            LPooled::take();
        for t in many.iter().map(shallow) {
            if seen.contains(&t) {
                continue;
            }
            let is_simple = simple(&t);
            let key = if is_simple { 0 } else { flow_key(&t) };
            if !is_simple
                && complex_by.get(&key).is_some_and(|bucket| {
                    solver_step(bucket.len());
                    bucket.iter().any(|&i| {
                        one_node(&members[i], &t)
                            || !apart(&members[i], &t) && union_identical(&members[i], &t)
                    })
                })
            {
                continue;
            }
            let idx = members.len();
            seen.insert(t.clone());
            members.push(t);
            if !is_simple {
                complex_by.entry(key).or_default().push(idx);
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
pub(super) fn used_as(ts: &[Type]) -> String {
    let _msg = Message::enter();
    let mut said: SmallVec<[String; 2]> = SmallVec::new();
    for t in ts.iter().map(|t| deep(&at_lower_bound(t)).to_string()) {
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

impl Solving {
    /// `a` fits where `b` is wanted. An open cell on either side takes the
    /// other as a bound, and the bound meets every bound the cell has on
    /// its other side.
    pub fn constrain(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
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
        self.attempting(|s| s.relate_sub(env, a, b))
    }

    /// Whether `a` would fit where `b` is wanted, asked without leaving a
    /// bound behind either way.
    pub fn probe(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        self.trying(false, |s| s.relate_sub(env, a, b))
    }

    /// Whether `a <= b` holds unconditionally with zero solver writes or
    /// pending constraints (for example `Array<_> <= Array<'a>`).
    pub(super) fn probe_vacuous(&mut self, env: &Env, a: &Type, b: &Type) -> bool {
        let state = |s: &Self| {
            (
                [
                    s.added.len(),
                    s.held.len(),
                    s.kept.len(),
                    s.strips.len(),
                    s.selects.len(),
                    s.select_undo.len(),
                    s.compared.len(),
                    s.twinned.len(),
                    s.rigid_twinned.len(),
                    s.rigid_sinks_log.len(),
                    s.asked.len(),
                    s.judged.len(),
                ],
                s.sunk.is_some(),
            )
        };
        self.trying(false, |s| {
            let before = state(s);
            s.relate_sub(env, a, b)?;
            if state(s) == before { Ok(()) } else { Err(SubErr::Mismatch) }
        })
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
            s.relate_sub(env, a, b)?;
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
            Ok::<(), SubErr>(())
        })
    }

    fn into_error(&self, env: &Env, a: &Type, b: &Type, e: SubErr) -> anyhow::Error {
        match e {
            SubErr::Error(ae) | SubErr::Message(ae) => ae,
            SubErr::MismatchAt(pair) => TypeMismatch::noting(env, &pair.1, &pair.0),
            SubErr::Mismatch => TypeMismatch::noting(env, b, a),
        }
    }

    pub(super) fn relate(&mut self, env: &Env, a: &Type, b: &Type) -> Result<()> {
        self.relate_sub(env, a, b).map_err(|e| self.into_error(env, a, b, e))
    }

    fn relate_sub(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult {
        let can_cache = !self.decl_sig
            && !self.signature
            && self.leaves.is_empty()
            && self.unfolding.is_empty()
            && self.through.is_empty();
        let cache_pair = if can_cache && self.relate_depth > 0 {
            let epoch = bind_epoch();
            if self.related_epoch != epoch {
                self.related.clear();
                self.related_log.clear();
                self.related_keep.clear();
                self.related_epoch = epoch;
            }
            let sa = shallow(a);
            let sb = shallow(b);
            sa.part_key().zip(sb.part_key()).map(|k| (k, sa, sb))
        } else {
            None
        };
        if let Some((key, _, _)) = &cache_pair
            && self.related.contains(key)
        {
            return Ok(());
        }
        let held_before = self.held.len();
        self.relate_depth += 1;
        let r = ensure_sufficient(|| sub::step(self, env, a, b));
        self.relate_depth -= 1;
        if self.relate_depth == 0 {
            self.related.clear();
            self.related_log.clear();
            self.related_keep.clear();
        } else if r.is_ok()
            && self.held.len() == held_before
            && self.unfolding.is_empty()
            && self.through.is_empty()
            && let Some((key, sa, sb)) = cache_pair
            && self.related_epoch == bind_epoch()
            && self.related.insert(key)
        {
            self.related_keep.push(sa);
            self.related_keep.push(sb);
            if self.attempts > 0 {
                self.related_log.push(key);
            }
        }
        match r {
            Ok(()) => Ok(()),
            Err(e) if self.attempts == 0 => {
                let hit = self
                    .mono_capture_for(a, None, Some(b))
                    .or_else(|| self.mono_capture_for(b, Some(a), None));
                if b.is_settled_bottom() || hit.is_some() {
                    let mut ae = self.into_error(env, a, b, e);
                    if b.is_settled_bottom() {
                        ae = settled_told(env, b, ae);
                    }
                    if let Some(ref v) = hit {
                        ae = self.mono_capture_told(v, ae);
                    }
                    Err(SubErr::Error(ae))
                } else {
                    Err(e)
                }
            }
            Err(e) => Err(e),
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
        if self.unifying {
            return (0, false);
        }
        let Some(closing) = &self.closing else { return (depth(t), false) };
        fn go(
            closing: &AHashSet<usize>,
            min: u32,
            t: &Type,
            deepest: &mut u32,
            hit: &mut bool,
            seen: &mut PinnedNodeSet,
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
                Type::Rigid(r) => *deepest = (*deepest).max(r.level().depth()),
                Type::Scheme(_) => *deepest = (*deepest).max(Level::GENERIC.depth()),
                t if !seen.visit_part(t) => (),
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
        go(
            closing,
            self.fixing_min,
            t,
            &mut deepest,
            &mut hit,
            &mut PinnedNodeSet::new(),
        );
        (deepest, hit)
    }

    pub(super) fn effective_depth(&mut self, t: &Type) -> u32 {
        let (d, hit) = self.effective_depth_of(t);
        self.closing_touched |= hit;
        d
    }

    pub(super) fn external_scheme(&self, t: &Type) -> bool {
        if t.has_scheme() {
            return true;
        }
        let Some(closing) = &self.closing else { return scheme(t) };
        let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut cells);
        cells.iter().any(|v| quantified(v) && !closing.contains(&v.cell_addr()))
    }

    /// `a` or `b` is an open cell. A bound is kept by the deeper of the two
    /// sides, so nothing a cell holds is deeper than the cell: where the
    /// other side is deeper, it is first copied out to the cell's depth.
    pub(super) fn cells(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult {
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
                let Some(lower) = self.record(v, b, false) else { return Ok(()) };
                self.track(v);
                if let Some(w) = vb {
                    if !w.level().is_generic() {
                        self.track(w);
                    }
                } else {
                    self.track_open_non_generic(b);
                }
                if let Type::TVar(w) = b
                    && !w.is_bound()
                {
                    self.sent(w, v)
                }
                if let Some(w) = vb {
                    if self.cell_depth(w) == self.cell_depth(v) {
                        self.write(w, Kept::Feeder(v.clone()));
                    }
                }
                self.one_at_every_call(v, &[])?;
                if let Some(w) = vb {
                    self.one_at_every_call(w, &lower)?
                }
                lower.iter().try_for_each(|l| self.relate_sub(env, l, b))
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
                self.relate_sub(env, a, &b)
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
                self.relate_sub(env, &a, b)
            }
            (None, None) => unreachable!(),
        }
    }

    /// `a` is a new lower bound of the open cell `w`: it must fit whatever
    /// is demanded of `w`.
    fn arrive(&mut self, env: &Env, w: &TVar, a: &Type) -> SubResult {
        let Some(upper) = self.record(w, a, true) else { return Ok(()) };
        self.note(w, Added::Lower);
        self.track(w);
        if let Type::TVar(u) = a
            && !u.is_bound()
        {
            let u = u.clone();
            if !u.level().is_generic() {
                self.track(&u);
            }
            self.sent(w, &u);
            // a shallower cell keeps the types `w` is held to and not `w`:
            // that all `w` holds is one type is said of it too, but where
            // an operation makes its values, of the type asked of it
            if singleton(w)
                && u.is_open()
                && !quantified(&u)
                && !u.level().is_generic()
                && !singleton(&u)
                && !reads_type(&u)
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
            for i in 0..use_count(w) {
                let (u, met_already, made) = use_at(w, i);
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
                        )
                        .into());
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
            self.relate_sub(env, a, u)
                .map_err(|err| match err {
                    SubErr::Error(e) if self.attempts == 0 && u.is_trait_ref(env) => {
                        SubErr::Error(self.placed_at(w, e))
                    }
                    other => other,
                })
                .inspect_err(|_| {
                    debug(|| {
                        format!(
                            "'{} takes {a}, and is wanted as {u:?}",
                            ShortName(&w.name)
                        )
                    })
                })
        }) {
            if let Type::Rigid(v) = a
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
                        return Err(anyhow!("{}", v.undeclared_bound(env, &needs)).into());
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
                                        printed_rigid_name(v)
                                    )
                                },
                            );
                            return Err(anyhow!("{msg}").into());
                        }
                    }
                }
            }
            return Err(first);
        }
        Ok(())
    }

    /// Propagate `Bound::Singleton` downward through open, non-`reads_type`
    /// cells flowing into `root`.
    fn propagate_singleton(&mut self, root: &TVar) {
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([root.clone()]);
        while let Some(cur) = work.pop() {
            for l in cur.cell_lower() {
                if let Type::TVar(u) = &shallow(&l)
                    && u.is_open()
                    && !quantified(u)
                    && !u.level().is_generic()
                    && !singleton(u)
                    && !reads_type(u)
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
            Type::Rigid(v) if v.declared_here() => Some(v.clone()),
            _ => None,
        };
        let Some(v) = lower.iter().find_map(declared) else { return Ok(()) };
        let beside = |t: &Type| match &shallow(t) {
            Type::Bottom => false,
            Type::Rigid(u) => !u.same_rigid(&v),
            Type::TVar(u) => !u.is_open(),
            _ => true,
        };
        match lower.iter().any(beside) {
            false => Ok(()),
            true => {
                let _msg = Message::enter();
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
                    printed_rigid_name(&v)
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
            Some((var, _)) => {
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

    fn among_sub(&mut self, env: &Env, a: &Type, b: &Type, cells: &[&Type]) -> SubResult {
        let admit: SmallVec<[&Type; 2]> =
            cells.iter().copied().filter(|m| self.probe(env, a, m)).collect();
        match &admit[..] {
            [m] => self.relate_sub(env, a, m),
            [] => Err(self.mismatch(a, b)),
            _ => Ok(self.push_held(a.clone(), b.clone(), false)),
        }
    }

    /// Mark every return-position `reads_type` (`Concrete`/`Function`) cell
    /// reachable from `t` as made (`Kept::Made`), skipping function parameters
    /// so parameter-only bounds (e.g. `net::publish`'s `#on_write`) stay
    /// unmade when uncalled.
    // CR claude for claude: [bug/medium] Only a Concrete or Function variable in a
    // function's return position is marked here, so a binding that outlives its REPL
    // input with one only in a callback's parameter, in `throws` or under `&mut` is
    // accepted, and `settle_input` settles the variable to bottom. After `let h =
    // mk(true)`, with h of type `fn(s: string, cb: fn(v: 'a) -> i64) -> i64`, the call
    // `h("5", |v: i64| v + 1)` type checks, never answers, and logs `no concrete return
    // type found`; the same happens through a select or a `let mut`, while the same
    // `let mut` and call in one input answer 6. Eric's ruling on t-settle-01 (commit
    // 0a882ecef) was to refuse every surviving binding whose type still holds an
    // undecided Concrete or Function cell, wherever it stands. Refuse it at the input's
    // end as the return position is, and extend
    // `settled_fn_return_inhabited_param_refused` to a callback parameter, `throws` and
    // `&mut`. design/tvar_constraints.md states the narrower rule (the
    // `mark_return_reads_type` row) and lists `let h = [list::nil, &[f]]` over such a
    // function as `ok`: both change with it. probe:
    // design/review-2026-12-26/repro/x-rerun-2-repl-callback-concrete-settles-bottom.sh
    // (x-rerun-2-01)
    pub(super) fn mark_return_reads_type(&mut self, t: &Type) {
        self.mark_return_reads_type_in(t, false, true)
    }

    fn mark_return_reads_type_in(
        &mut self,
        t: &Type,
        in_fn_return: bool,
        follow_lower: bool,
    ) {
        if self.deriving || t.is_tvar_free() {
            return;
        }
        fn go(
            s: &mut Solving,
            t: &Type,
            in_fn_return: bool,
            follow_lower: bool,
            seen: &mut PinnedKeySet<bool>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            if let Type::TVar(tv) = t {
                if tv.ground_now() {
                    return;
                }
                if tv.is_bound() && !seen.visit_node(t, in_fn_return) {
                    return;
                }
            }
            let cur = shallow(t);
            if cur.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match &cur {
                Type::TVar(v) => {
                    if in_fn_return {
                        if reads_type(v) {
                            s.has_type_directed = true;
                            s.write(v, Kept::Made);
                        }
                        if follow_lower && seen.visit_node(&cur, true) {
                            for l in v.cell_lower().iter() {
                                go(s, l, true, follow_lower, seen);
                            }
                            for f in feeders(v).iter() {
                                go(s, &Type::TVar(f.clone()), true, follow_lower, seen);
                            }
                        }
                    }
                }
                Type::Fn(ft) => {
                    if !seen.visit_part(&cur, true) {
                        return;
                    }
                    go(s, &ft.rtype, true, follow_lower, seen);
                }
                other => {
                    if !seen.visit_part(other, in_fn_return) {
                        return;
                    }
                    other.for_each_child(&mut |c| {
                        go(s, c, in_fn_return, follow_lower, seen)
                    });
                }
            })
        }
        go(self, t, in_fn_return, follow_lower, &mut PinnedKeySet::new());
    }

    /// What the result of `ft` is read to make is made by its calls. An
    /// instance's types are fitted to what the check decided, where its
    /// copies carry what the check's calls made.
    pub(super) fn made_by_calls(&mut self, ft: &FnType) {
        self.mark_return_reads_type_in(&ft.rtype, true, false)
    }

    /// The one member of the unions among `ts` that fits every type of `ts`,
    /// if there is just one; of the unions with no free cell unless `free`, as an
    /// open member may yet be the one the value is.
    fn one_member(&mut self, env: &Env, ts: &[Type], free: bool) -> Result<Option<Type>> {
        let mut one: Option<Type> = None;
        for t in ts.iter().filter(|t| free || !t.has_free()) {
            let ms = flatten_members(env, t)?;
            if ms.len() <= 1 {
                continue;
            }
            for m in ms {
                let sm = shallow(&m);
                if matches!(sm, Type::Bottom)
                    || open(&sm).is_some_and(|u| !quantified(u))
                    || one.as_ref().is_some_and(|o| strictly_identical(o, &m))
                    || !ts.iter().all(|o| self.probe(env, &m, o))
                {
                    continue;
                }
                if one.replace(m).is_some() {
                    return Ok(None);
                }
            }
        }
        Ok(one)
    }

    // XCR claude for claude: [bug/high] Saved state that two writers default from itself
    // is refused. `let mut name = json::read(..)$; on load { name <-
    // opt::or_default(name, "anon") }; on reset { name <- opt::or_default(name,
    // "guest") }` gives `the type of this value is ambiguous between [null, 'a]:
    // annotate it`, one candidate and a raw variable; 381c57248 runs it. Which of two
    // writes comes first decides it in the second pair of probes, which no rule may do.
    // The fix for (rev1229-32) skips a demand that holds nothing but null, and
    // `is_null_only` asks whether `null` contains it: an open variable fits in
    // anything, so `[null, 'a]` counts. Judge an open member by what has flowed into
    // it. Tried: the demand is null-only where it has a null member and every open
    // member holds only nulls below it; these programs run, and the probes of
    // (rev1229-32) and (rev1229-33) keep their answers. Still wrong with that: two
    // `opt::or_default(v, null)` say `ambiguous between [null, null]`. probe:
    // design/review-2026-12-26/repro/rev1230-07-two-handlers-default-state.gx,
    // rev1230-07-two-self-defaults-refused.gx, rev1230-07-write-order-refused.gx,
    // rev1230-07-write-order-accepted.gx, rev1230-07-null-default-ambiguous.gx
    // (rev1230-07)
    // 2026-12-29 gemini: Replaced is_null_only in bounds::relate with an open-member
    // check requiring a null member and only null below open members, avoided premature
    // fixing of null-only call demands in upper_demand ask_beside, and gated null-only
    // skipping in meet_demands on has_non_null so two null defaults accept as null and
    // write order no longer decides the verdict. Pinned by
    // lang::types::rev1230_07_self_defaults_handlers_write_order_and_null_default.
    /// Meet `(demand, from_call)` upper demands. When `read_only` is true,
    /// candidate checks probe without committing solver writes. Call-derived
    /// demands whose only common value is `null` (and null-only call demands
    /// beside other demands) are refused as ambiguous unless a direct non-call
    /// `null` demand is present.
    pub(super) fn meet_demands(
        &mut self,
        env: &Env,
        demands: &[(Type, bool)],
        read_only: bool,
    ) -> Result<Type> {
        if demands.is_empty() {
            return Ok(Type::Bottom);
        }
        let has_non_null = demands.iter().any(|(d, _)| !is_null_only(env, d));
        let any_from_call = demands.iter().any(|(_, fc)| *fc);
        let has_direct_null = demands.iter().any(|(d, fc)| !*fc && is_null_only(env, d));
        let ts: SmallVec<[Type; 4]> = demands.iter().map(|(d, _)| d.clone()).collect();
        let fits_all = |s: &mut Self, cand: &Type| {
            s.trying(!read_only, |s| {
                ts.iter().try_for_each(|o| s.constrain(env, cand, o))
            })
        };
        // Decided candidates come first, so that `i64` meets `['b, null]` as
        // `'b := i64`, and a demand is taken whole before a member of one.
        for free in [false, true] {
            for (t, from_call) in demands.iter().filter(|(t, _)| t.has_free() == free) {
                if *from_call && has_non_null && !has_direct_null && is_null_only(env, t)
                {
                    continue;
                }
                if fits_all(self, t) {
                    return Ok(deep(t));
                }
            }
            if let Some(m) = self.one_member(env, &ts, free)? {
                let null_call_meet = has_non_null
                    && any_from_call
                    && !has_direct_null
                    && is_null_only(env, &m);
                if !null_call_meet && fits_all(self, &m) {
                    return Ok(deep(&m));
                }
            }
        }
        let apart = |a: &Type, b: &Type| {
            let (a, b) = (deep(a), deep(b));
            matches!(self.both(env, true, &a, &b), Type::Bottom)
        };
        let shown: SmallVec<[&Type; 4]> = {
            let filtered: SmallVec<[&Type; 4]> = demands
                .iter()
                .filter(|(d, fc)| !(*fc && is_null_only(env, d)))
                .map(|(d, _)| d)
                .collect();
            if filtered.len() >= 2 { filtered } else { ts.iter().collect() }
        };
        let pair = shown.iter().enumerate().find_map(|(i, a)| {
            let b = shown[i + 1..].iter().find(|b| apart(a, b))?;
            Some([(*a).clone(), (*b).clone()])
        });
        if let Some(pair) = pair {
            bail!(used_as(&pair));
        }
        if any_from_call {
            let _msg = Message::enter();
            let mut said: SmallVec<[CompactString; 2]> = SmallVec::new();
            for d in shown.iter().map(|d| format_compact!("{}", deep(&at_lower_bound(d))))
            {
                if !said.contains(&d) {
                    said.push(d);
                }
            }
            bail!(
                "the type of this value is ambiguous between {}: annotate it",
                said.join(" and ")
            );
        }
        bail!(used_as(&ts))
    }

    /// The narrowest existing demand in `ts` that every other holds; nothing
    /// demanded is bottom.
    pub(super) fn meet(&mut self, env: &Env, ts: &[Type]) -> Result<Type> {
        let demands: SmallVec<[(Type, bool); 4]> =
            ts.iter().map(|t| (t.clone(), false)).collect();
        self.meet_demands(env, &demands, false)
    }
}

/// Whether `t` holds `null` and can hold nothing else, judging any open
/// member by the concrete lower bounds that have flowed into it.
pub(super) fn is_null_only(env: &Env, t: &Type) -> bool {
    let d = deep(t);
    if matches!(d, Type::Bottom) {
        return false;
    }
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    let mut seen_refs = TypeSeen::new();
    let mut work: SmallVec<[Type; 4]> = SmallVec::from_iter([d]);
    while let Some(m) = work.pop() {
        let s = shallow(&m);
        match &s {
            Type::Bottom => (),
            Type::Set(ms) => work.extend(ms.iter().cloned()),
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => work.push(filled),
                None => members.push(s),
            },
            Type::Ref(_) if !s.is_trait_ref(env) => {
                if seen_refs.insert(s.clone()) {
                    match s.lookup_ref(env) {
                        Ok(body) => work.push(body),
                        Err(_) => members.push(s),
                    }
                }
            }
            _ => members.push(s),
        }
    }
    if members.is_empty() {
        return false;
    }
    let mut has_null = false;
    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
    let mut cell_work: SmallVec<[TVar; 8]> = SmallVec::new();
    for m in &members {
        match m {
            Type::Primitive(p) if p.len() == 1 && p.contains(Typ::Null) => {
                has_null = true;
            }
            Type::TVar(u) if u.is_open() && !quantified(u) => {
                if seen_cells.insert(u.cell_addr()) {
                    cell_work.push(u.clone());
                }
            }
            _ => return false,
        }
    }
    if !has_null {
        return false;
    }
    while let Some(c) = cell_work.pop() {
        let mut lwork: SmallVec<[Type; 4]> = c.cell_lower().into_iter().collect();
        lwork.extend(feeders(&c).into_iter().filter(|u| !quantified(u)).map(Type::TVar));
        let mut lseen_refs = TypeSeen::new();
        while let Some(l) = lwork.pop() {
            let s = shallow(&l);
            match &s {
                Type::Bottom => (),
                Type::Primitive(p) if p.len() == 1 && p.contains(Typ::Null) => (),
                Type::Set(ms) => lwork.extend(ms.iter().cloned()),
                Type::App(cc, xx) => match Type::app_filled(cc, xx) {
                    Some(filled) => lwork.push(filled),
                    None => return false,
                },
                Type::Ref(_) if !s.is_trait_ref(env) => {
                    if lseen_refs.insert(s.clone()) {
                        match s.lookup_ref(env) {
                            Ok(body) => lwork.push(body),
                            Err(_) => return false,
                        }
                    }
                }
                Type::TVar(u) if u.is_open() && !quantified(u) => {
                    if seen_cells.insert(u.cell_addr()) {
                        cell_work.push(u.clone());
                    }
                }
                _ => return false,
            }
        }
    }
    true
}

fn fn_has_scheme(f: &FnType) -> bool {
    f.args
        .iter()
        .any(|a| a.typ.has_scheme() || a.kind.own_default().is_some_and(Type::has_scheme))
        || f.vargs.as_ref().is_some_and(Type::has_scheme)
        || f.rtype.has_scheme()
        || f.throws.has_scheme()
}

impl SubMode for Solving {
    fn fast_fn_sig(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult<Option<()>> {
        if self.signature
            && let (Type::Fn(f), Type::Fn(g)) = (a, b)
        {
            debug(|| format!("relate {a} <= {b}{}", traced_cells(&[a, b])));
            if TypArc::ptr_eq(f, g) {
                self.signature = false;
                return Ok(Some(()));
            }
            self.relate_fn(env, f, g)?;
            return Ok(Some(()));
        }
        Ok(None)
    }

    fn prepare(&mut self, env: &Env, t: &Type) -> SubResult<Type> {
        let s = shallow(t);
        let applied = match &s {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(s),
            _ => s,
        };
        Ok(flat(env, applied)?)
    }

    fn pre_base(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult<Option<()>> {
        if self.decl_sig {
            if let (Type::Fn(f), Type::Fn(g)) = (a, b) {
                let any_default = f.args.iter().any(|x| x.has_default())
                    || g.args.iter().any(|x| x.has_default());
                if any_default {
                    debug(|| format!("relate {a} <= {b}{}", traced_cells(&[a, b])));
                    if TypArc::ptr_eq(f, g) {
                        self.decl_sig = false;
                        return Ok(Some(()));
                    }
                    self.relate_fn(env, f, g)?;
                    return Ok(Some(()));
                }
                self.decl_sig = false;
            } else if !matches!(a, Type::Ref(_)) && !matches!(b, Type::Ref(_)) {
                self.decl_sig = false;
            }
        }
        debug(|| format!("relate {a} <= {b}{}", traced_cells(&[a, b])));
        if one_node(a, b) && (self.unfolding.is_empty() || self.allow_fast(env, a)) {
            self.track_open_non_generic(a);
            return Ok(Some(()));
        }
        Ok(None)
    }

    fn sub(&mut self, env: &Env, sub: &Type, sup: &Type) -> SubResult {
        self.relate_sub(env, sub, sup)
    }

    fn equal(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult {
        self.relate_sub(env, a, b)?;
        self.relate_sub(env, b, a)
    }

    fn try_sub(&mut self, f: impl FnOnce(&mut Self) -> SubResult) -> SubResult<bool> {
        Ok(self.attempting(f))
    }

    fn mismatch(&self, sub: &Type, sup: &Type) -> SubErr {
        if self.attempts > 0 {
            SubErr::Mismatch
        } else {
            SubErr::MismatchAt(Box::new((sub.clone(), sup.clone())))
        }
    }

    fn track(&mut self, t: &Type) {
        self.track_open_non_generic(t);
    }

    fn handle_cells(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        given: &Type,
    ) -> SubResult<Option<()>> {
        if let (Type::TVar(v), Type::Set(ms)) = (a, b)
            && ms.iter().any(|m| matches!(&shallow(m), Type::TVar(w) if w.same_cell(v)))
        {
            self.track_open_non_generic(a);
            self.track_open_non_generic(b);
            return Ok(Some(()));
        }
        if let Some(vb) = open(b)
            && let Some(ms) = open_union(env, a)?
        {
            for m in ms.iter() {
                if !open(&shallow(m)).is_some_and(|w| w.same_cell(vb)) {
                    self.relate_sub(env, m, b)?
                }
            }
            return Ok(Some(()));
        }
        if let Type::Ref(tr) = a
            && env.trait_of_ref(tr).is_some()
        {
            return Ok(None);
        }
        // With no unbound cell on either side, delegate to decided subtyping.
        if !self.signature
            && !self.decl_sig
            && !a.has_unbound()
            && !b.has_unbound()
            && self.allow_fast_pair(env, a, b)
        {
            return match sub::holds(env, b, a)? {
                true => Ok(Some(())),
                false if self.attempts == 0 && b.is_trait_ref(env) => {
                    let mismatch = TypeMismatch::noting(env, b, a);
                    Err(match Type::bound_refusal(env, b, a, &mut Vec::new()) {
                        Some(why) => SubErr::Error(Told::over(
                            mismatch,
                            &format_compact!("{why:#}"),
                        )),
                        None => SubErr::Error(mismatch),
                    })
                }
                false => Err(self.mismatch(a, b)),
            };
        }
        if open(a).is_some() || open(b).is_some() {
            let settled_b;
            let b = match b {
                Type::Bottom => {
                    match given.settled_ref().filter(|s| s.is_settled_bottom()) {
                        Some(s) => {
                            settled_b = Type::Settled(s);
                            &settled_b
                        }
                        None => b,
                    }
                }
                _ => b,
            };
            self.cells(env, a, b)?;
            return Ok(Some(()));
        }
        // What no decided member of `b` takes goes to its single open member as one type.
        let named;
        let b = match (a, b) {
            (Type::Set(_), Type::Ref(_)) => match open_union(env, b)? {
                Some(ms) => {
                    named = Type::Set(ms);
                    &named
                }
                None => b,
            },
            _ => b,
        };
        if let (Type::Set(xs), Type::Set(ys)) = (a, b) {
            if ys.iter().filter(|m| open(&shallow(m)).is_some()).count() == 1 {
                let ys: SmallVec<[Type; 4]> = ys.iter().map(shallow).collect();
                let mut ys_seen = TypeSeen::new();
                for m in &ys {
                    ys_seen.insert(m.clone());
                }
                let mut xs_rem: SmallVec<[Type; 4]> = SmallVec::new();
                for x in xs.iter().map(shallow) {
                    if ys_seen.contains(&x) && self.allow_fast(env, &x) {
                        self.track_open_non_generic(&x);
                    } else {
                        xs_rem.push(x);
                    }
                }
                if xs_rem.is_empty() {
                    return Ok(Some(()));
                }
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
                    xs_rem.iter().try_for_each(|m| self.relate_sub(env, m, b))?;
                    return Ok(Some(()));
                }
                let primitive = |shapes: &[Type], bit: Typ| {
                    shapes
                        .iter()
                        .any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
                };
                let mut fixed_union: Option<Option<Type>> = None;
                let mut is_decided = |shapes: &[Type], sx: &Type| {
                    shapes.iter().any(|m| alike(m, sx))
                        || (matches!(sx, Type::Error(_)) && primitive(shapes, Typ::Error))
                        || (matches!(sx, Type::Array(_)) && primitive(shapes, Typ::Array))
                        || (matches!(sx, Type::Map(_)) && primitive(shapes, Typ::Map))
                        || (!sx.has_free()
                            && fixed_union
                                .get_or_insert_with(|| {
                                    let fixed: SmallVec<[Type; 4]> = shapes
                                        .iter()
                                        .filter(|m| !m.has_free())
                                        .cloned()
                                        .collect();
                                    (!fixed.is_empty()).then(|| union_of(fixed))
                                })
                                .as_ref()
                                .is_some_and(|u| sub::holds(env, u, sx).unwrap_or(false)))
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
                            let allow_fast = self.allow_fast(env, x);
                            if allow_fast
                                && ((is_ref && seen.contains(x))
                                    || shapes.contains(&shallow(&sx)))
                            {
                                self.track_open_non_generic(x);
                                continue;
                            }
                            if !allow_fast
                                || is_decided(shapes.as_slice(), &sx)
                                || (is_ref
                                    && shapes
                                        .as_slice()
                                        .iter()
                                        .any(|m| matches!(m, Type::App(..)))
                                    && Type::app_split(x, env)?.is_some())
                            {
                                self.relate_sub(env, x, b)?;
                            } else {
                                rest.push(x.clone());
                            }
                        }
                    }
                }
                let to = ys.iter().find(|m| open(m).is_some()).unwrap();
                match &rest[..] {
                    [] => (),
                    [one] => self.relate_sub(env, one, to)?,
                    many => {
                        let all: SmallVec<[&Type; 4]> = many.iter().collect();
                        self.relate_sub(env, &union_of(all.into_iter().cloned()), to)?
                    }
                }
                return Ok(Some(()));
            }
            // Fast intersection when both sides are unions without a single open target.
            let mut ys_seen = TypeSeen::new();
            for m in ys.iter() {
                ys_seen.insert(shallow(m));
            }
            let mut xs_rem: SmallVec<[Type; 4]> = SmallVec::new();
            for x in xs.iter().map(shallow) {
                if ys_seen.contains(&x) && self.allow_fast(env, &x) {
                    self.track_open_non_generic(&x);
                } else {
                    xs_rem.push(x);
                }
            }
            if xs_rem.is_empty() {
                return Ok(Some(()));
            }
            if xs_rem.len() == 1 {
                self.relate_sub(env, &xs_rem[0], b)?;
                return Ok(Some(()));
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
                    Type::Ref(_) => {
                        seen_refs.contains(&x)
                            || x.lookup_ref(env)
                                .ok()
                                .is_some_and(|body| expanded.contains(&shallow(&body)))
                    }
                    other => expanded.contains(other),
                };
                if direct && self.allow_fast(env, &x) {
                    self.track_open_non_generic(&x);
                } else {
                    self.relate_sub(env, &x, b)?;
                }
            }
            return Ok(Some(()));
        }
        Ok(None)
    }

    // XCR claude for claude: [readability/low] Under a constructor the refusal for a
    // missing `NoFun` names no variable: `the body needs Array<'a> to be NoFun, which
    // the bounds of the signature's variables do not say`, where `Data` says `add Data
    // to the bound of 'a`. `NoFun` is missing from the list of bounds here and from the
    // one in `hold_declared_in` (bounds/fix.rs). It is also missing from the bounds
    // listed in design/tvar_constraints.md and from `is_union_closed_bound` in
    // design/traits.md, and the must-reject lane has no family for a trait call over a
    // union with an unguarded variable. probe:
    // design/review-2026-12-26/repro/rev1230-22-nofun-refusal-names-no-variable
    // (rev1230-22)
    // 2026-12-29 gemini: Added Bound::NoFun to relate_bound, hold_declared_in, and
    // compared_vars (descending into ByRef, App, and Abstract params), documented NoFun
    // in design/tvar_constraints.md and is_union_closed_bound in design/traits.md, and
    // added Family::TraitUnionNoFun in graphix-fuzz/src/mustreject. Pinned by
    // lang::types::rev1230_22_nofun_under_constructor_names_variable_refused and
    // mustreject::test::rev1230_22_trait_union_nofun_family_refused_at_right_site.
    fn relate_bound(&mut self, env: &Env, a: &Type, bound: Bound) -> SubResult {
        let b = Type::Bound(bound);
        if let Type::Rigid(v) = a {
            for own in v.bounds().iter() {
                if own.implies(env, &b)? {
                    return Ok(());
                }
            }
            let _msg = Message::enter();
            let name = printed_rigid_name(v);
            return Err(match self.sealed {
                true => anyhow!(
                    "the implementation requires '{name}: {b}, which the signature \
                     does not declare"
                ),
                false => anyhow!(
                    "the body needs '{name} within {b}, which the signature does \
                     not declare: add {b} to the bound of '{name}"
                ),
            }
            .into());
        }
        if self.sealed && !matches!(a, Type::TVar(_) | Type::Rigid(_)) && a.has_rigid() {
            if matches!(
                bound,
                Bound::Ordered
                    | Bound::Discernible
                    | Bound::Data
                    | Bound::Concrete
                    | Bound::PackData
                    | Bound::NoFun
            ) {
                let mut reached = SmallVec::new();
                compared_vars(env, a, bound, false, &mut reached);
                for v in reached.iter() {
                    if !v.conjunct_implies(env, &b)? {
                        let _msg = Message::enter();
                        return Err(anyhow!(
                            "the implementation requires '{}: {b}, which the \
                             signature does not declare",
                            printed_rigid_name(v)
                        )
                        .into());
                    }
                }
                if bound == Bound::PackData {
                    let mut data_reached = SmallVec::new();
                    compared_vars(env, a, Bound::Data, false, &mut data_reached);
                    let data_bound = Type::Bound(Bound::Data);
                    for v in data_reached.iter() {
                        if !v.conjunct_implies(env, &data_bound)? {
                            let _msg = Message::enter();
                            return Err(anyhow!(
                                "the implementation requires '{}: Data, which the \
                                 signature does not declare",
                                printed_rigid_name(v)
                            )
                            .into());
                        }
                    }
                }
            }
            return match sub::holds_sealed(env, &b, a)? {
                true => Ok(()),
                false => Err(anyhow!(
                    "the implementation requires {a} to be {b}, which the \
                     signature's bounds do not say"
                )
                .into()),
            };
        }
        match bound {
            Bound::Function if matches!(a, Type::Fn(_)) || !a.has_free() => {
                self.track_open_non_generic(a);
                self.hold(env, &UNNAMED, std::slice::from_ref(&b), a)?;
                Ok(())
            }
            Bound::Data if !a.has_unbound() => {
                if self.attempts > 0 {
                    if !sub::holds(env, &b, a)? {
                        return Err(SubErr::Mismatch);
                    }
                } else {
                    self.hold(env, &UNNAMED, std::slice::from_ref(&b), a)?;
                }
                Ok(())
            }
            Bound::PackData if self.attempts > 0 && !a.has_unbound() => {
                if !sub::holds(env, &b, a)? {
                    return Err(SubErr::Mismatch);
                }
                Ok(())
            }
            _ if self.of_declared(a) => {
                self.track_open_non_generic(a);
                self.hold_declared(env, a, &b)?;
                Ok(())
            }
            _ => {
                self.track_open_non_generic(a);
                Ok(())
            }
        }
    }

    fn relate_trait(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        _tid: TraitId,
    ) -> SubResult {
        if a.has_free() {
            self.push_held(a.clone(), b.clone(), false);
            return Ok(());
        }
        if sub::holds(env, b, a)? {
            return Ok(());
        }
        if self.attempts > 0 {
            return Err(SubErr::Mismatch);
        }
        Err(match Type::bound_refusal(env, b, a, &mut Vec::new()) {
            Some(why)
                if matches!(a, Type::Set(_))
                    || matches!(a, Type::Primitive(p) if p.len() > 1) =>
            {
                Told::over(why, &format_compact!("{a} does not implement {b}"))
            }
            Some(why) => why,
            None => {
                let _msg = Message::enter();
                anyhow!("{a} does not implement {b}")
            }
        }
        .into())
    }

    // CR claude for claude: [bug/low] A product whose part is a union is related to a
    // union with free members only as a whole, so a valid call is refused. With `f =
    // 'a: Number |x: [('a, i64), (string, i64)]| 0`, `|v: [(string, i64), (i64, i64)]|
    // f(v)` fails with "does not contain ([i64, string], i64)": v's type merged to one
    // tuple, and neither member takes all of it, though each half has its member.
    // `f(select b { true => ("a", 1), false => (1, 1) })` checks, so writing the type
    // down is what breaks the program; variants and structs fail the same way. The
    // decided engine splits such a value (`distributed`), but it is asked here only
    // about members with no free cell. Split a decided value the same way here, or name
    // the rewrite `(['a, string], i64)` in the refusal. probe:
    // design/review-2026-12-26/repro/x-typecheck-patterns-union-arg-merged-variants.gx
    // (x-typecheck-patterns-03)

    // CR claude for claude: [perf/medium] Each taker is now related once inside
    // `trying` and once for real, at every level, so nesting doubles the work:
    // `Option<'c<..>>` against `Option<L<..>>` with `type L<'a> = Array<'a>` takes 0.13
    // s to check at depth 14, 1.7 s at 18 and 6.8 s at 20, against 0.02 s at every
    // depth on 02006be5a. Keep what the trial decided, or try only the constructors.
    // From (rev1227-15). probe:
    // design/review-2026-12-26/repro/rev1228-23-nested-alias-exponential.sh
    // (rev1228-23)
    fn below_union(&mut self, env: &Env, a: &Type, ms: &[Type], b: &Type) -> SubResult {
        #[derive(Clone, Copy)]
        enum Taker<'a> {
            Member(&'a Type),
            RefApp(&'a Type),
            AppMember(&'a Type),
            UnfoldLeft,
        }
        let mut members_set = TypeSeen::new();
        let mut seen = TypeSeen::new();
        let mut ref_apps: SmallVec<[Type; 2]> = SmallVec::new();
        let mut stack: SmallVec<[Type; 4]> = ms.iter().rev().cloned().collect();
        while let Some(m) = stack.pop() {
            match shallow(&m) {
                Type::Set(ref inner) => stack.extend(inner.iter().rev().cloned()),
                named @ Type::Ref(_) => {
                    if let Type::Ref(tr) = &named
                        && env.trait_of_ref(tr).is_some()
                    {
                        members_set.insert(named);
                        continue;
                    }
                    let body = named.lookup_ref(env)?;
                    if let Type::App(c, _) = a
                        && let Type::Ref(tr) = &named
                        && !tr.params.is_empty()
                    {
                        let sb = shallow(&body);
                        let same_ctor = matches!(
                            &sb,
                            Type::Array(_)
                                | Type::List(_)
                                | Type::Map(_)
                                | Type::Abstract { .. }
                                | Type::App(..)
                        ) || matches!(
                            &sb,
                            Type::Ref(r2)
                                if r2
                                    .params
                                    .last()
                                    .zip(tr.params.last())
                                    .is_some_and(|(x, y)| strictly_identical(x, y))
                        );
                        if !same_ctor
                            && !ref_apps.iter().any(|r| strictly_identical(r, &named))
                            && let Some((ctor, _)) = Type::app_split(&named, env)?
                            && sub::ctor_satisfies_traits(env, c, &ctor)?
                            && self.trying(false, |s| s.relate_sub(env, c, &ctor))
                        {
                            ref_apps.push(named.clone());
                        }
                    }
                    if seen.insert(named) {
                        stack.push(body);
                    }
                }
                t => {
                    members_set.insert(t);
                }
            }
        }
        let allow_fast = self.allow_fast_pair(env, a, b);
        let in_members = allow_fast
            && (members_set.contains(a)
                || (matches!(a, Type::Ref(_)) && seen.contains(a)));
        let members = members_set.as_slice();
        let primitive = |bit: Typ| {
            members.iter().any(|m| matches!(m, Type::Primitive(p) if p.contains(bit)))
        };
        if in_members
            || members.iter().any(|m| matches!(m, Type::Any))
            || (matches!(a, Type::Error(_)) && primitive(Typ::Error))
            || (matches!(a, Type::Array(_)) && primitive(Typ::Array))
            || (matches!(a, Type::Map(_)) && primitive(Typ::Map))
        {
            self.track_open_non_generic(a);
            self.track_open_non_generic(b);
            return Ok(());
        }
        // A trait is never a value type and must never flow into open value cells.
        if let Type::Ref(tr) = a
            && env.trait_of_ref(tr).is_some()
        {
            for m in members {
                if let Type::Ref(mtr) = m
                    && env.trait_of_ref(mtr).is_some()
                    && self.attempt(env, a, m)
                {
                    return Ok(());
                }
            }
            return Err(self.mismatch(a, b));
        }
        if allow_fast && !a.has_free() {
            let decided: SmallVec<[Type; 4]> =
                members.iter().filter(|m| !m.has_free()).cloned().collect();
            if !decided.is_empty() && sub::holds(env, &union_of(decided), a)? {
                return Ok(());
            }
        }
        let cells: SmallVec<[&Type; 2]> =
            members.iter().filter(|m| open(m).is_some()).collect();
        if let Type::Primitive(p) = a {
            let mut rest = members.iter().fold(*p, |rest, m| match m {
                Type::Primitive(q) => rest & !*q,
                _ => rest,
            });
            for bit in rest.iter() {
                if matches!(bit, Typ::Array | Typ::Map | Typ::Error) {
                    let one = Type::Primitive(bit.into());
                    if members.iter().any(|m| {
                        open(m).is_none()
                            && self.attempting(|s| s.relate_sub(env, &one, m))
                    }) {
                        rest.remove(bit);
                    }
                }
            }
            return match (rest.is_empty(), &cells[..]) {
                (true, _) => Ok(()),
                (false, [m]) => self.relate_sub(env, &Type::Primitive(rest), m),
                (false, []) => Err(self.mismatch(a, b)),
                (false, _) if self.resolving => {
                    self.among_sub(env, &Type::Primitive(rest), b, &cells)
                }
                (false, _) => Ok(self.push_held(a.clone(), b.clone(), false)),
            };
        }
        let can_take = |m: &Type, e: &Type| {
            matches!(m, Type::Any)
                || alike(m, e)
                || matches!((e, m), (Type::Error(_), Type::Primitive(p)) if p.contains(Typ::Error))
                || matches!((e, m), (Type::Array(_), Type::Primitive(p)) if p.contains(Typ::Array))
                || matches!((e, m), (Type::Map(_), Type::Primitive(p)) if p.contains(Typ::Map))
        };
        let mut non_app_union: Option<Type> = None;
        let mut takers: SmallVec<[Taker<'_>; 2]> = SmallVec::new();
        match a {
            Type::App(c, _) => {
                for m in members {
                    if open(m).is_none() && alike(m, a) {
                        if !matches!(m, Type::App(..))
                            && let Some((ctor, _)) = Type::app_split(m, env)?
                            && (!sub::ctor_satisfies_traits(env, c, &ctor)?
                                || !self.trying(false, |s| s.relate_sub(env, c, &ctor)))
                        {
                            continue;
                        }
                        takers.push(Taker::Member(m));
                    }
                }
                for r in ref_apps.iter() {
                    takers.push(Taker::RefApp(r));
                }
            }
            Type::Ref(_) => {
                let ea = shallow(&a.lookup_ref(env)?);
                let is_abstract = matches!(ea, Type::Abstract { .. });
                let a_has_app = Type::app_split(a, env)?.is_some();
                if a_has_app {
                    for m in members {
                        if open(m).is_none()
                            && let Type::App(c, y) = m
                            && (is_abstract
                                || self.trying(false, |s| {
                                    sub::apply_ref_app_left(s, env, a, c, y, m)
                                }))
                        {
                            takers.push(Taker::AppMember(m));
                        }
                    }
                }
                if !is_abstract && takers.is_empty() {
                    return self.unfolded(env, a, b);
                }
                match &ea {
                    Type::Set(_) => {
                        let non_app: SmallVec<[Type; 4]> = members
                            .iter()
                            .filter(|m| open(m).is_none() && !matches!(m, Type::App(..)))
                            .cloned()
                            .collect();
                        if !non_app.is_empty() {
                            let non_app_u = union_of(non_app);
                            if self.trying(false, |s| s.unfolded(env, a, &non_app_u)) {
                                non_app_union = Some(non_app_u);
                                takers.push(Taker::UnfoldLeft);
                            }
                        }
                    }
                    _ => {
                        for m in members {
                            if open(m).is_none()
                                && !matches!(m, Type::App(..))
                                && can_take(m, &ea)
                            {
                                takers.push(Taker::Member(m));
                            }
                        }
                    }
                }
            }
            _ => {
                for m in members {
                    if open(m).is_none() && alike(m, a) {
                        takers.push(Taker::Member(m));
                    }
                }
            }
        }
        let relate_taker = |s: &mut Self, tk: Taker<'_>| -> SubResult {
            match tk {
                Taker::Member(m) => s.relate_sub(env, a, m),
                Taker::RefApp(r) => match a {
                    Type::App(c, x) => sub::apply_ref_app_right(s, env, c, x, r, a),
                    _ => unreachable!(),
                },
                Taker::AppMember(m) => match m {
                    Type::App(c, y) => sub::apply_ref_app_left(s, env, a, c, y, m),
                    _ => unreachable!(),
                },
                Taker::UnfoldLeft => s.unfolded(env, a, non_app_union.as_ref().unwrap()),
            }
        };
        let taker_has_free = |tk: Taker<'_>| match tk {
            Taker::Member(m) | Taker::RefApp(m) | Taker::AppMember(m) => m.has_free(),
            Taker::UnfoldLeft => non_app_union.as_ref().is_some_and(Type::has_free),
        };
        match (&takers[..], &cells[..]) {
            ([tk], []) => relate_taker(self, *tk),
            ([], [m]) => self.relate_sub(env, a, m),
            ([], []) => match a {
                Type::Ref(_) => self.unfolded(env, a, b),
                _ => Err(self.mismatch(a, b)),
            },
            _ if self.resolving && !a.has_free() => {
                let (decided, loose): (
                    SmallVec<[Taker<'_>; 2]>,
                    SmallVec<[Taker<'_>; 2]>,
                ) = takers.iter().copied().partition(|tk| !taker_has_free(*tk));
                if decided.iter().any(|&tk| self.attempting(|s| relate_taker(s, tk))) {
                    return Ok(());
                }
                let loose_probed = self.attempts == 0 && loose.len() > 1;
                let able: SmallVec<[Taker<'_>; 2]> = if loose_probed {
                    let prev = std::mem::replace(&mut self.resolving, false);
                    let able = loose
                        .iter()
                        .copied()
                        .filter(|&tk| self.trying(false, |s| relate_taker(s, tk)))
                        .collect();
                    self.resolving = prev;
                    able
                } else {
                    loose
                };
                match &able[..] {
                    [tk] => {
                        let resolved = self.attempting(|s| {
                            let n = s.held.len();
                            relate_taker(s, *tk)?;
                            if loose_probed && s.held.len() > n {
                                return Err(SubErr::Mismatch);
                            }
                            Ok(())
                        });
                        match resolved {
                            true => Ok(()),
                            false if loose_probed => {
                                Ok(self.push_held(a.clone(), b.clone(), false))
                            }
                            false => self.among_sub(env, a, b, &cells),
                        }
                    }
                    [] => self.among_sub(env, a, b, &cells),
                    _ => Ok(self.push_held(a.clone(), b.clone(), false)),
                }
            }
            _ if self.attempts > 0 => Ok(self.push_held(a.clone(), b.clone(), false)),
            _ => {
                let able: SmallVec<[Taker<'_>; 2]> = takers
                    .iter()
                    .copied()
                    .filter(|&tk| self.trying(false, |s| relate_taker(s, tk)))
                    .collect();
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
                    ([], []) if !b.has_free() && !allow_fast => {
                        if let Some(&tk) = takers.iter().find(|&&tk| match tk {
                            Taker::Member(m) => sub::holds(env, m, a).unwrap_or(false),
                            _ => false,
                        }) {
                            relate_taker(self, tk)
                        } else {
                            Err(self.mismatch(a, b))
                        }
                    }
                    ([], []) if !b.has_free() && !sub::holds(env, b, a)? => {
                        Err(self.mismatch(a, b))
                    }
                    ([tk], []) => relate_taker(self, *tk),
                    // CR claude for claude: [bug/medium] Whether a value may go to the
                    // open member of a union depends on when it arrives. Here a value
                    // that no other member can take goes to the open member at once and
                    // widens its variable. A value that is held first (another member
                    // could still take it, or it holds a cell with a feeder) is judged
                    // by `fix_pending` only after that has fixed the open member, and
                    // is refused with "a decided member takes no other type". So over
                    // `|v: [Array<i64>, 'b], w: 'b| v`, `f([true], ["s"])` checks and
                    // `let z = true; f([z], ["s"])` is refused, and swapping two
                    // statements or two parameters flips other calls. Both verdicts are
                    // sound, but CLAUDE.md and design/tvar_constraints.md say order
                    // does not change a verdict. `open_feeder` (305bebc17, for
                    // paper-03) made only the two statement orders of one program
                    // agree. Recommended: `fix_pending` relates a held pair again by
                    // the rule used here before it fixes the union's members, so only a
                    // value several members could take meets a fixed one; `f(true, 1,
                    // "s")` over `['a, 'b]` stays refused. That accepts what
                    // `union_bound_a_decided_variable_member_takes_no_other_type_refused`
                    // (lang/types.rs) and the pair at lang/inference.rs pin as refused;
                    // those pins change with it. Holding every value that meets an open
                    // member would also be uniform, but it would refuse calls like
                    // `opt::or_default(u, "none")` over `u: [i64, null]`, which check
                    // today. Probe:
                    // design/review-2026-12-26/repro/t-bounds-relate-held-choice-order.sh.
                    // (t-bounds-relate-01)
                    ([], [m]) if !open_feeder() => self.relate_sub(env, a, m),
                    _ => Ok(self.push_held(a.clone(), b.clone(), false)),
                }
            }
        }
    }

    fn unfolded(&mut self, env: &Env, a: &Type, b: &Type) -> SubResult {
        if let (Type::Ref(ra), Type::Ref(rb)) = (a, b) {
            let allow_fast = self.allow_fast_pair(env, a, b);
            let prev_decl = self.decl_sig;
            let matched = sub::unfolded_variance(self, env, ra, rb, false)?.is_some();
            if matched && allow_fast {
                self.decl_sig = false;
                return Ok(());
            }
            self.decl_sig = prev_decl;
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
        // CR claude for claude: [bug/medium] A side that is no typedef name has the key
        // None, so every comparison of a plain type with one typedef counts against the
        // same `(None, Some(def))` entry, and a finite walk is refused at `WALK_PAIRS`.
        // A typedef of over 1000 members is refused where its members are walked
        // against its name: `type W = [Big, null]; let y: W = x` with `x: Big`, an
        // alias `type Icon = Big` given a `Big`, `Big as _` after another arm. So is a
        // literal tree with over 1000 distinct subtree types given its declared
        // recursive type. The message says to annotate types that are annotated
        // already, and the same let with the union written out in place of the name
        // checks. The cap is there for recursive pairs that never end. Counting only
        // pairs of two names would not do: where two recursions are out of phase each
        // step compares a name with a written union, never two names, and only this cap
        // stops the walk (t-narrow-b-out-of-phase-cap.gx, which must stay refused). Cap
        // how deep the unfoldings nest (the pairs in progress) and not how many there
        // were: a wide union nests one deep, and a literal no deeper than it is
        // written. Same in the `unfolded` of typ/sub.rs. Probes:
        // design/review-2026-12-26/repro/t-narrow-b-named-union-pair-cap.sh,
        // design/review-2026-12-26/repro/t-narrow-b-out-of-phase-cap.gx (t-narrow-b-02)
        let key = (def_key(a), def_key(b));
        if self.unfold_steps.get(&key).copied().unwrap_or(0) >= WALK_PAIRS {
            return Err(anyhow!(
                "type check exceeded the recursive expansion limit ({WALK_PAIRS} pairs) \
                 comparing {b} and {a}: annotate the types"
            )
            .into());
        }
        let expand = |t: &Type| match t {
            Type::Ref(_) => t.lookup_ref(env),
            t => Ok(t.clone()),
        };
        let (x, y) = (expand(a)?, expand(b)?);
        *self.unfold_steps.entry(key).or_insert(0) += 1;
        self.unfolding.push(pair);
        let r = self.relate_sub(env, &x, &y);
        let pair = self.unfolding.pop();
        match self.unfolding.is_empty() {
            true => {
                self.unfolded.clear();
                self.unfold_steps.clear();
            }
            false if r.is_ok() => self.unfolded.extend(pair),
            false => (),
        }
        match r {
            Ok(()) => Ok(()),
            Err(SubErr::Mismatch | SubErr::MismatchAt(_) | SubErr::Message(_)) => {
                if self.attempts > 0 || !self.unfolding.is_empty() {
                    return Err(SubErr::Mismatch);
                }
                // CR claude for claude: [bug/low] This message can print one type on
                // both sides. The refused relation has already written its bound into
                // the cell inside the type, so `at_lower_bound` prints that cell as
                // what it was just asked to be: with `type W<'a> = Abstract<Array<'a>>;
                // let w = W([]); let a: W<i64> = w; let b: W<[i64, null]> = w;` the
                // refusal reads `W<[i64, null]> does not contain W<[i64, null]>`, and
                // the `i64` it conflicts with is never named (the two uses swapped
                // print it right). Say the leaf pair `SubErr::MismatchAt` carries,
                // which this arm drops, or read the cell without the bound just added.
                // probe:
                // design/review-2026-12-26/repro/x-typecheck-bounds-nominal-mismatch-same-type.gx
                // (x-typecheck-bounds-04)
                let (b, a) = (at_lower_bound(b), at_lower_bound(a));
                // CR claude for claude: [bug/medium] This words the refusal from the
                // two outermost types and drops the pair that failed, so a record's
                // message never says which field is wrong, missing or extra. For a
                // 40-field `S`, a literal whose last field has the wrong type and one
                // that lacks it get the same message: 34 right fields, then the
                // 512-byte cut. Two typedefs give only "S does not contain T". A record
                // type written out does no better: `let s: {..} = {..}` prints both
                // types cut the same way, and a value already bound gives the leaf pair
                // alone ("i64 does not contain string") with no field. Where both sides
                // are records once unfolded, end the message with the first field that
                // differs, e.g. "field_39 is string, not i64" or "field_39 is missing",
                // here and in `TypeMismatch`. probe:
                // design/review-2026-12-26/repro/t-typ-print-record-field-unnamed.py
                // (t-typ-print-04)
                let err = TypeMismatch::beyond_bound(env, &b, &a).unwrap_or_else(|| {
                    let _msg = Message::enter();
                    anyhow!(
                        "type mismatch {} does not contain {}",
                        crate::typ::print::BriefAsIs(&b),
                        crate::typ::print::BriefAsIs(&a)
                    )
                });
                Err(SubErr::Message(err))
            }
            Err(SubErr::Error(e)) => Err(SubErr::Error(e)),
        }
    }

    fn relate_fn(&mut self, env: &Env, f: &FnType, g: &FnType) -> SubResult {
        self.made_by_calls(f);
        let f_inst;
        let f = if !self.signature
            && !self.decl_sig
            && fn_has_scheme(f)
            && !fn_strictly_identical(f, g)
        {
            let ft_ty = Type::Fn(TypArc::new(f.clone()));
            let cur = crate::typ::tvar::current_level();
            let at = if cur.is_generic() { Level::TOP } else { cur };
            match self.instantiate(&ft_ty, Level::GENERIC.depth() - 1, at) {
                Type::Fn(ref inst) => {
                    f_inst = inst.clone();
                    &*f_inst
                }
                _ => f,
            }
        } else {
            f
        };
        let signature = std::mem::take(&mut self.signature);
        let decl_sig = std::mem::take(&mut self.decl_sig);
        let allow_known_defaults = !self.check_defaulted_labels;
        let leaves = std::mem::take(&mut self.leaves);
        let res = sub::relate_fn_core(
            self,
            env,
            f,
            g,
            FnPolicy::Solving {
                signature,
                decl_sig,
                allow_known_defaults,
                leaves: &leaves,
            },
        );
        self.leaves = leaves;
        res
    }

    fn push_through(&mut self, addr: usize) -> bool {
        if self.through.contains(&addr) {
            return false;
        }
        self.through.push(addr);
        true
    }

    fn pop_through(&mut self) {
        self.through.pop();
    }

    fn omitted(&mut self, env: &Env, name: &ArcStr, a: &FnArgType) -> SubResult {
        Solving::omitted(self, env, name, a).map_err(SubErr::Error)
    }

    fn enrich_param_err(&self, env: &Env, fa: &Type, ga: &Type, e: SubErr) -> SubErr {
        if self.attempts > 0
            || !matches!(shallow(fa), Type::Bottom)
            || fa.is_settled_bottom()
        {
            return e;
        }
        let ae = self.into_error(env, ga, fa, e);
        SubErr::Error(takes_nothing(fa, ae))
    }

    fn is_bare_open(&self, t: &Type) -> bool {
        open(t).is_some()
    }

    fn may_hide_open(&self, t: &Type) -> bool {
        t.has_unbound()
    }
}
