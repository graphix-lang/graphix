use super::{
    Leaf, PatMemo, SliceKind, StructPatternNode, StructWidth, decided_head, expand,
    merge_leaves, set_members, struct_fields, union_of,
};
use crate::{
    BindId, PrintFlag, TypArc, TypSlice, env::Env, expr::WrittenAt, format_with_flags,
    stack::ensure_sufficient, typ::Type,
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use netidx_value::Typ;
#[cfg(test)]
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};

impl StructPatternNode {
    /// This pattern's children, in the order [`Self::child_types`]
    /// gives their types.
    pub(super) fn children(&self) -> SmallVec<[&Self; 8]> {
        match self {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) => SmallVec::new(),
            Self::Or { alts: ps }
            | Self::Variant { binds: ps, .. }
            | Self::Slice { binds: ps, .. }
            | Self::SlicePrefix { prefix: ps, .. }
            | Self::SliceSuffix { suffix: ps, .. } => ps.iter().collect(),
            Self::Struct { binds, .. } => binds.iter().map(|(_, _, p)| p).collect(),
            Self::Abstract { bind, .. } => smallvec![&**bind],
        }
    }

    /// The part of `typ`, a type of this pattern's shape, each child
    /// stands over, with a struct child's field index; `None` when `typ`
    /// is not of the shape, and a `None` part for a field it lacks. Under
    /// an inferred predicate an or-pattern's alternatives and a slice's
    /// elements each stand over their own member of a Set; under a
    /// written one, over the whole type or its element type.
    fn child_types(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
    ) -> Option<SmallVec<[Option<(Type, usize)>; 8]>> {
        let expanded = expand(env, typ);
        let typ = expanded.as_ref().unwrap_or(typ);
        fn at(ts: &[Type]) -> SmallVec<[Option<(Type, usize)>; 8]> {
            ts.iter().enumerate().map(|(i, t)| Some((t.clone(), i))).collect()
        }
        let parts = |n: usize, variant: Option<&ArcStr>| {
            typ.with_deref(|t| match (t, variant) {
                (Some(Type::Tuple(ts)), None) if ts.len() == n => Some(at(ts)),
                (Some(Type::Variant(tag, ts, _)), Some(want))
                    if tag == want && ts.len() == n =>
                {
                    Some(at(ts))
                }
                _ => None,
            })
        };
        let elems = |n: usize, rest: bool, list: bool| {
            let et = typ.with_deref(|t| match t {
                Some(Type::Array(et)) if !list => Some((**et).clone()),
                Some(Type::List(et)) if list => Some((**et).clone()),
                Some(Type::Primitive(p)) if !list && p.contains(Typ::Array) => {
                    Some(Type::Any)
                }
                _ => None,
            })?;
            match inferred {
                true => set_members(&et, n + rest as usize),
                false => Some(TypSlice::from_iter((0..n).map(|_| et.clone()))),
            }
        };
        match self {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) => Some(SmallVec::new()),
            Self::Or { alts } => match inferred {
                true => set_members(typ, alts.len()).map(|ts| at(&ts)),
                false => Some(
                    alts.iter()
                        .enumerate()
                        .map(|(i, _)| Some((typ.clone(), i)))
                        .collect(),
                ),
            },
            Self::Variant { tag, binds, .. } => parts(binds.len(), Some(tag)),
            Self::Slice { kind: SliceKind::Tuple, binds, .. } => parts(binds.len(), None),
            Self::Slice { kind, binds, .. } => {
                elems(binds.len(), false, *kind == SliceKind::List)
                    .map(|ts| at(&ts[..binds.len()]))
            }
            Self::SlicePrefix { prefix: ps, list, .. } => {
                elems(ps.len(), true, *list).map(|ts| at(&ts[..ps.len()]))
            }
            Self::SliceSuffix { suffix: ps, .. } => {
                elems(ps.len(), true, false).map(|ts| at(&ts[..ps.len()]))
            }
            Self::Struct { binds, .. } => {
                let fields = struct_fields(env, typ)?;
                Some(
                    binds
                        .iter()
                        .map(|(name, _, _)| {
                            let i = fields.iter().position(|(n, _, _)| n == name)?;
                            Some((fields[i].1.clone(), i))
                        })
                        .collect(),
                )
            }
            Self::Abstract { rep, .. } => {
                let rep = match typ.deref_cloned() {
                    None => rep.clone(),
                    Some(Type::Set(_)) => return None,
                    Some(t) => self.member_rep(env, &t)?,
                };
                Some(smallvec![Some((rep, 0))])
            }
        }
    }

    /// An abstract pattern's representation at `m`, one member of the
    /// type at its position: `m`'s own where `m` is an instance of its
    /// type, and what every instance's fits where `m` is `Any`
    /// ([`AbstractRep::at_any_instance`]); `None` for a member it cannot
    /// match.
    fn member_rep(&self, env: &Env, m: &Type) -> Option<Type> {
        let Self::Abstract { id, rep, .. } = self else { return None };
        let made = env.abstract_reps.get(id);
        match &expand(env, m)? {
            Type::Abstract { id: t, params } if t == id => {
                Some(made.map_or_else(|| rep.clone(), |r| r.instantiate_with(params)))
            }
            Type::Any => {
                Some(made.map_or_else(|| rep.clone(), |r| r.at_any_instance(env)))
            }
            _ => None,
        }
    }

    /// [`Self::child_types`] of each member of `typ` this pattern's head
    /// can match: a union at a constructor pattern's position stands for
    /// each of its members in turn, and a struct pattern matches only a
    /// member with every field it names, at a width it admits.
    fn member_parts(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
    ) -> SmallVec<[(Type, SmallVec<[Option<(Type, usize)>; 8]>); 2]> {
        let union = expand(env, typ).is_some_and(|t| matches!(t, Type::Set(_)));
        let distributes = !matches!(
            self,
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) | Self::Or { .. }
        );
        if !(union && distributes) {
            let ts = self.child_types(env, typ, inferred);
            return ts.map(|ts| (typ.clone(), ts)).into_iter().collect();
        }
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        if typ.union_members(env, &mut members).is_err() {
            return SmallVec::new();
        }
        members
            .iter()
            .filter_map(|m| {
                let ts = self.child_types(env, m, inferred)?;
                let fits = match self {
                    Self::Struct { width, .. } => {
                        ts.iter().all(Option::is_some)
                            && struct_fields(env, m)
                                .is_some_and(|fs| width.admits(fs.len()))
                    }
                    _ => true,
                };
                fits.then(|| (m.clone(), ts))
            })
            .collect()
    }

    /// Whether this pattern's children stand over an inferred predicate,
    /// given that it does: an abstract's payload checks against its
    /// declared representation.
    fn children_inferred(&self, inferred: bool) -> bool {
        inferred && !matches!(self, Self::Abstract { .. })
    }

    /// The `all@` capture and the slice rest, each standing over the
    /// whole of this pattern's type.
    pub(super) fn whole_binds(&self) -> impl Iterator<Item = BindId> {
        let rest = match self {
            Self::SlicePrefix { tail: rest, .. }
            | Self::SliceSuffix { head: rest, .. } => *rest,
            _ => None,
        };
        self.capture().into_iter().chain(rest)
    }

    /// The `name@` capture of the whole value this pattern tests.
    fn capture(&self) -> Option<BindId> {
        match self {
            Self::Ignore | Self::Bind(_) | Self::Or { .. } => None,
            Self::Literal { all, .. }
            | Self::SlicePrefix { all, .. }
            | Self::SliceSuffix { all, .. }
            | Self::Slice { all, .. }
            | Self::Struct { all, .. }
            | Self::Variant { all, .. }
            | Self::Abstract { all, .. } => *all,
        }
    }

    /// Every leaf name with the part of `typ` it stands over, `typ`
    /// being a type of this pattern's shape; a member the pattern admits no
    /// value of (`admits_memo`) gives none. An or-pattern's
    /// alternatives share their names: each is reported once, at the
    /// union of the alternatives' parts; with `checking`, alternatives a
    /// run-time test cannot tell apart are refused, as separate arms
    /// would be.
    fn leaves_memo(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        checking: bool,
        memo: &mut PatMemo,
        out: &mut SmallVec<[Leaf; 4]>,
    ) -> Result<()> {
        ensure_sufficient(|| {
            if let Self::Bind(id) = self {
                out.push(Leaf { id: *id, typ: typ.clone(), fresh: false });
                return Ok(());
            }
            if matches!(self, Self::Ignore) {
                return Ok(());
            }
            let cacheable = !typ.has_unbound();
            let ptr = self as *const Self as usize;
            let key = cacheable.then(|| crate::typ::DefType::resolve(typ, env));
            if let Some(ref k) = key
                && let Some(m) = memo.leaves.as_ref()
                && let Some(cached) = m.get(&(ptr, k.clone(), inferred, checking))
            {
                out.extend(cached.iter().cloned());
                return Ok(());
            }
            let mut local: SmallVec<[Leaf; 4]> = SmallVec::new();
            self.leaves_inner(env, typ, inferred, checking, memo, &mut local)?;
            if let Some(k) = key
                && let Some(m) = memo.leaves.as_mut()
            {
                m.insert((ptr, k, inferred, checking), local.clone());
            }
            out.extend(local);
            Ok(())
        })
    }

    fn leaves_inner(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        checking: bool,
        memo: &mut PatMemo,
        out: &mut SmallVec<[Leaf; 4]>,
    ) -> Result<()> {
        let sub = self.children_inferred(inferred);
        if let Self::Abstract { rep, bind, .. } = self {
            for id in self.whole_binds() {
                out.push(Leaf { id, typ: typ.normalize(), fresh: true })
            }
            return bind.leaves_memo(env, rep, false, checking, memo, out);
        }
        let Self::Or { alts } = self else {
            let members = self.member_parts(env, typ, inferred);
            if members.len() > 1 {
                memo.leaves.get_or_insert_with(LPooled::take);
                memo.footprints.get_or_insert_with(LPooled::take);
                memo.admits.get_or_insert_with(LPooled::take);
            }
            let mut all: SmallVec<[Leaf; 4]> = SmallVec::new();
            for (m, ts) in members.iter() {
                if !self.admits_memo(env, m, inferred, memo)? {
                    continue;
                }
                for id in self.whole_binds() {
                    all.push(Leaf { id, typ: m.normalize(), fresh: true })
                }
                for (c, t) in self.children().into_iter().zip(ts.iter()) {
                    if let Some((t, _)) = t {
                        c.leaves_memo(env, t, sub, checking, memo, &mut all)?
                    }
                }
            }
            // over a raw member, a head of another shape matches none of it
            if members.is_empty() && (inferred || expand(env, typ).is_none()) {
                for id in self.whole_binds() {
                    all.push(Leaf { id, typ: typ.normalize(), fresh: true })
                }
            }
            return merge_leaves(env, all, out);
        };
        let Some(ts) = self.child_types(env, typ, inferred) else { return Ok(()) };
        let ts: SmallVec<[Type; 4]> = ts.into_iter().flatten().map(|(t, _)| t).collect();
        if alts.len() > 1 {
            memo.leaves.get_or_insert_with(LPooled::take);
            memo.footprints.get_or_insert_with(LPooled::take);
            memo.admits.get_or_insert_with(LPooled::take);
        }
        // CR claude for claude: [dead/low] No caller can reach this refusal: `checking`
        // is false in the one call from outside (`names_by_member_memo`) and only
        // passed on after that. `inferred` is false at every outside call of
        // `leaves_memo`, `footprint_memo` and `covers` too, so the inferred halves of
        // `child_types` and all of `children_inferred` are dead. `array_len_coverage`
        // has no caller, `is_array_slice` only calls itself, and `array_len_range` and
        // `matches_anything` serve only `array_len_coverage`; they are `pub`, so
        // nothing warns, and neither the workspace nor ../netidx uses them.
        // `Leaf::fresh` is only copied through `merge_leaves` to a consumer that drops
        // it. All of it belonged to the select check that 56282c9ad deleted: delete it,
        // with the flags in `PatMemo`'s keys. design/or_patterns.md describes this
        // refusal and `matches_anything` as live and changes with it. Found by reading
        // the callers; not run. (x-typecheck-patterns-04)
        if checking {
            for (i, a) in alts.iter().enumerate() {
                let Some(fp) = a.footprint_memo(env, &ts[i], sub, memo) else { continue };
                for (j, b) in ts.iter().enumerate() {
                    if i != j && fp.rep_collision(env, b).is_some() {
                        let (a, b) = (ts[i].resolve_tvars(), b.resolve_tvars());
                        return format_with_flags(PrintFlag::DerefTVars, || {
                            bail!(
                                "these or-pattern alternatives can't tell {a} from {b}: \
                                 an alternative is taken by its structure, which a value \
                                 of either type passes; write them as separate arms"
                            )
                        });
                    }
                }
            }
        }
        let mut all: SmallVec<[Leaf; 4]> = SmallVec::new();
        for (a, t) in alts.iter().zip(ts.iter()) {
            a.leaves_memo(env, t, sub, checking, memo, &mut all)?;
        }
        for l in all.iter_mut() {
            l.fresh = true
        }
        merge_leaves(env, all, out)
    }

    /// What this pattern's structure test admits of `typ`: `typ` with
    /// every position the structure does not test as `Any` (an abstract
    /// pattern tests its type, never the parameters), and a union
    /// as the members it admits a value of; `None` where it admits no
    /// value of `typ`. An or-alternative is taken by its structure alone,
    /// so a value of another alternative's type this admits would bind
    /// through it.
    pub(super) fn footprint_memo(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        memo: &mut PatMemo,
    ) -> Option<Type> {
        ensure_sufficient(|| {
            if let Self::Ignore | Self::Bind(_) = self {
                return Some(Type::Any);
            }
            if let Self::Literal { value, .. } = self {
                return Some(Type::of_literal(value).unwrap_or_else(|_| typ.clone()));
            }
            let cacheable = !typ.has_unbound();
            let ptr = self as *const Self as usize;
            let key = cacheable.then(|| crate::typ::DefType::resolve(typ, env));
            if let Some(ref k) = key
                && let Some(m) = memo.footprints.as_ref()
                && let Some(cached) = m.get(&(ptr, k.clone(), inferred))
            {
                return cached.clone();
            }
            let sub = self.children_inferred(inferred);
            let res = match self {
                Self::Ignore | Self::Bind(_) | Self::Literal { .. } => unreachable!(),
                Self::Slice { kind: SliceKind::Array | SliceKind::List, .. }
                | Self::SlicePrefix { .. }
                | Self::SliceSuffix { .. } => {
                    let list = matches!(
                        self,
                        Self::Slice { kind: SliceKind::List, .. }
                            | Self::SlicePrefix { list: true, .. }
                    );
                    let admitted = if inferred || !decided_head(env, typ) {
                        true
                    } else {
                        let members = self.member_parts(env, typ, false);
                        if members.len() > 1 {
                            memo.footprints.get_or_insert_with(LPooled::take);
                            memo.admits.get_or_insert_with(LPooled::take);
                        }
                        members.iter().any(|(_, ts)| {
                            self.children().into_iter().zip(ts).all(|(c, t)| match t {
                                Some((t, _)) => {
                                    c.admits_memo(env, t, false, memo).unwrap_or(true)
                                }
                                None => true,
                            })
                        })
                    };
                    let any = TypArc::new(Type::Any);
                    admitted
                        .then(|| if list { Type::List(any) } else { Type::Array(any) })
                }
                Self::Or { alts } => match self.child_types(env, typ, inferred) {
                    None => Some(typ.clone()),
                    Some(ts) => {
                        if alts.len() > 1 {
                            memo.footprints.get_or_insert_with(LPooled::take);
                        }
                        union_of(
                            alts.iter()
                                .zip(ts)
                                .filter_map(|(a, t)| {
                                    a.footprint_memo(env, &t?.0, sub, memo)
                                })
                                .collect(),
                        )
                    }
                },
                Self::Slice { kind: SliceKind::Tuple, .. }
                | Self::Variant { .. }
                | Self::Struct { .. }
                | Self::Abstract { .. } => {
                    if !decided_head(env, typ) {
                        Some(typ.clone())
                    } else {
                        let members = self.member_parts(env, typ, inferred);
                        if members.len() > 1 {
                            memo.footprints.get_or_insert_with(LPooled::take);
                        }
                        union_of(
                            members
                                .iter()
                                .filter_map(|(m, ts)| {
                                    self.member_footprint(env, m, ts, sub, memo)
                                })
                                .collect(),
                        )
                    }
                }
            };
            if let Some(k) = key
                && let Some(m) = memo.footprints.as_mut()
            {
                m.insert((ptr, k, inferred), res.clone());
            }
            res
        })
    }

    /// [`Self::footprint`] of a constructor pattern over `m`, a type its
    /// head matches, `ts` its children's parts of it.
    fn member_footprint(
        &self,
        env: &Env,
        m: &Type,
        ts: &[Option<(Type, usize)>],
        sub: bool,
        memo: &mut PatMemo,
    ) -> Option<Type> {
        let mut parts = || {
            let ps = self.children().into_iter().zip(ts);
            ps.map(|(c, t)| c.footprint_memo(env, &t.as_ref()?.0, sub, memo))
                .collect::<Option<SmallVec<[Type; 8]>>>()
        };
        match self {
            Self::Slice { kind: SliceKind::Tuple, .. } => {
                Some(Type::Tuple(TypSlice::from_iter(parts()?)))
            }
            Self::Variant { tag, .. } => Some(Type::Variant(
                tag.clone(),
                TypSlice::from_iter(parts()?),
                WrittenAt::NOWHERE,
            )),
            Self::Struct { binds, width, .. } => {
                let fields = struct_fields(env, m)?;
                (width.admits(fields.len()) && ts.iter().all(Option::is_some))
                    .then_some(())?;
                let fields = fields.iter().map(|(n, t, at)| {
                    let t = match binds.iter().find(|(bn, _, _)| bn == n) {
                        Some((_, _, p)) => p.footprint_memo(env, t, sub, memo)?,
                        None => Type::Any,
                    };
                    Some((n.clone(), t, *at))
                });
                let fields = fields.collect::<Option<SmallVec<[_; 8]>>>()?;
                Some(Type::Struct(TypSlice::from_iter(fields)))
            }
            _ => parts().map(|_| match m {
                Type::Abstract { id, params } => Type::Abstract {
                    id: *id,
                    params: params.iter().map(|_| Type::Any).collect(),
                },
                m => m.clone(),
            }),
        }
    }

    /// Whether a value of `typ` may pass this pattern's structure test.
    fn admits_memo(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        memo: &mut PatMemo,
    ) -> Result<bool> {
        let cacheable = !typ.has_unbound();
        let ptr = self as *const Self as usize;
        let key = cacheable.then(|| crate::typ::DefType::resolve(typ, env));
        if let Some(ref k) = key
            && let Some(m) = memo.admits.as_ref()
            && let Some(&cached) = m.get(&(ptr, k.clone(), inferred))
        {
            return Ok(cached);
        }
        let res = match self.footprint_memo(env, typ, inferred, memo) {
            Some(fp) => fp.could_match(env, typ)?,
            None => false,
        };
        if let Some(k) = key
            && let Some(m) = memo.admits.as_mut()
        {
            m.insert((ptr, k, inferred), res);
        }
        Ok(res)
    }

    /// Whether a value of `typ` may pass this pattern's structure test:
    /// [`Self::admits`], which types the binds, here and at every part
    /// below, a slice's elements included, each struct field at the index
    /// the test reads it. A type this cannot judge may, and so may a
    /// pattern that takes an abstract apart, which no kernel lowers. A
    /// kernel emits no arm, alternative or member this rules out.
    pub(crate) fn may_admit(&self, env: &Env, typ: &Type) -> bool {
        let mut memo = PatMemo::default();
        self.may_admit_memo(env, typ, &mut memo)
    }

    fn may_admit_memo(&self, env: &Env, typ: &Type, memo: &mut PatMemo) -> bool {
        ensure_sufficient(|| {
            if self.holds_abstract() {
                return true;
            }
            if matches!(self, Self::Ignore | Self::Bind(_)) {
                return true;
            }
            let cacheable = !typ.has_unbound();
            let ptr = self as *const Self as usize;
            let key = cacheable.then(|| crate::typ::DefType::resolve(typ, env));
            if let Some(ref k) = key
                && let Some(m) = memo.may_admit.as_ref()
                && let Some(&cached) = m.get(&(ptr, k.clone()))
            {
                return cached;
            }
            let res = if let Self::Or { alts } = self {
                if alts.len() > 1 {
                    memo.may_admit.get_or_insert_with(LPooled::take);
                    memo.footprints.get_or_insert_with(LPooled::take);
                }
                alts.iter().any(|a| a.may_admit_memo(env, typ, memo))
            } else {
                let admitted = match self.footprint_memo(env, typ, false, memo) {
                    Some(fp) => fp.could_pass(env, typ).unwrap_or(true),
                    None => false,
                };
                let children = self.children();
                if !admitted || children.is_empty() || !decided_head(env, typ) {
                    admitted
                } else {
                    let read_at = |k: usize, at: usize| match self {
                        Self::Struct { width: StructWidth::Named(_), .. } => true,
                        Self::Struct { binds, .. } => binds[k].1 == at,
                        _ => true,
                    };
                    let members = self.member_parts(env, typ, false);
                    if members.len() > 1 {
                        memo.may_admit.get_or_insert_with(LPooled::take);
                        memo.footprints.get_or_insert_with(LPooled::take);
                    }
                    members.is_empty()
                        || members.iter().any(|(_, ts)| {
                            children.iter().zip(ts).enumerate().all(|(k, (c, t))| {
                                t.as_ref().is_some_and(|(t, at)| {
                                    read_at(k, *at) && c.may_admit_memo(env, t, memo)
                                })
                            })
                        })
                }
            };
            if let Some(k) = key
                && let Some(m) = memo.may_admit.as_mut()
            {
                m.insert((ptr, k), res);
            }
            res
        })
    }

    /// Realign struct field indices and widths against the decided `typ`.
    /// Where `typ` is a union of struct types that put a field it names at
    /// different places or have different field counts, the pattern reads its
    /// fields by name ([`StructWidth::Named`]).
    pub(in crate::node) fn realign_decided(
        &mut self,
        env: &Env,
        typ: &Type,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let Self::Struct { binds, width, all: _ } = self else {
                let Some(ts) = self.decided_children(env, typ) else { return Ok(()) };
                return self.realign_children(ts, &mut |p, t| p.realign_decided(env, t));
            };
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            let Ok(open_tvar) = typ.union_members_open(env, &mut members) else {
                return Ok(());
            };
            let taken = |fs: &TypSlice<(ArcStr, Type, WrittenAt)>| {
                width.admits(fs.len())
                    && binds.iter().all(|(n, _, _)| fs.iter().any(|(f, _, _)| f == n))
            };
            let structs: SmallVec<[_; 4]> = members
                .iter()
                .filter_map(|m| struct_fields(env, m))
                .filter(taken)
                .collect();
            let has_open = open_tvar
                || members.iter().any(|m| {
                    matches!(
                        expand(env, m),
                        None | Some(Type::Any)
                            | Some(Type::TVar(_))
                            | Some(Type::App(..))
                    )
                });
            if has_open {
                let named = binds.len();
                let any = Type::Any;
                for (name, _, p) in binds.iter_mut() {
                    let mut parts: SmallVec<[&Type; 4]> = structs
                        .iter()
                        .filter_map(|fs| fs.iter().find(|(f, _, _)| f == &*name))
                        .map(|(_, t, _)| t)
                        .collect();
                    parts.push(&any);
                    p.realign_decided(env, &Type::union(env, &parts)?)?;
                }
                if !matches!(*width, StructWidth::Exact(_)) {
                    *width = StructWidth::Named(named);
                }
                return Ok(());
            }
            let Some(first) = structs.first() else { return Ok(()) };
            let place = |fs: &TypSlice<(ArcStr, Type, WrittenAt)>, name: &ArcStr| {
                fs.iter().position(|(f, _, _)| f == name)
            };
            let agree = structs.iter().all(|fs| {
                fs.len() == first.len()
                    && binds.iter().all(|(n, _, _)| place(fs, n) == place(first, n))
            });
            let named = binds.len();
            for (name, index, p) in binds.iter_mut() {
                if let Some(i) = place(first, name).filter(|_| agree) {
                    *index = i
                }
                let parts: SmallVec<[&Type; 4]> = structs
                    .iter()
                    .filter_map(|fs| fs.iter().find(|(f, _, _)| f == &*name))
                    .map(|(_, t, _)| t)
                    .collect();
                p.realign_decided(env, &Type::union(env, &parts)?)?
            }
            *width = match agree {
                true => StructWidth::Exact(first.len()),
                false => StructWidth::Named(named),
            };
            Ok(())
        })
    }

    /// `f` over each sub-pattern of a pattern that is no struct's, with
    /// the type among `ts` it stands over ([`Self::child_types`]).
    fn realign_children(
        &mut self,
        ts: SmallVec<[Option<(Type, usize)>; 8]>,
        f: &mut dyn FnMut(&mut Self, &Type) -> Result<()>,
    ) -> Result<()> {
        match self {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) | Self::Struct { .. } => {
                Ok(())
            }
            Self::Or { alts: ps }
            | Self::Variant { binds: ps, .. }
            | Self::Slice { binds: ps, .. }
            | Self::SlicePrefix { prefix: ps, .. }
            | Self::SliceSuffix { suffix: ps, .. } => {
                for (p, t) in ps.iter_mut().zip(ts) {
                    if let Some((t, _)) = t {
                        f(p, &t)?
                    }
                }
                Ok(())
            }
            Self::Abstract { bind, .. } => match ts.into_iter().next().flatten() {
                Some((t, _)) => f(bind, &t),
                None => Ok(()),
            },
        }
    }

    /// The type each sub-pattern stands over in the decided `typ`: every
    /// alternative over the whole of it, every element over the element
    /// type, and over a union the parts of each member this pattern's
    /// shape takes, joined place by place.
    fn decided_children(
        &self,
        env: &Env,
        typ: &Type,
    ) -> Option<SmallVec<[Option<(Type, usize)>; 8]>> {
        if let Some(ts) = self.child_types(env, typ, false) {
            return Some(ts);
        }
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        typ.union_members(env, &mut members).ok()?;
        let taken: SmallVec<[_; 4]> =
            members.iter().filter_map(|m| self.child_types(env, m, false)).collect();
        let places = taken.first()?.len();
        let joined = (0..places).map(|i| {
            let parts: SmallVec<[&Type; 4]> = taken
                .iter()
                .filter_map(|ts| ts.get(i)?.as_ref().map(|(t, _)| t))
                .collect();
            Some((Type::union(env, &parts).ok()?, i)).filter(|_| !parts.is_empty())
        });
        Some(joined.collect())
    }

    /// Each name this pattern binds with the union of its part of each
    /// member of `typ` that `shape`, the one view of them all it was
    /// compiled against, can match.
    pub(super) fn names_by_member_memo(
        &self,
        env: &Env,
        typ: &Type,
        shape: &Type,
        memo: &mut PatMemo,
    ) -> Result<SmallVec<[Leaf; 4]>> {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        typ.union_members(env, &mut members)?;
        if members.len() > 1 {
            memo.leaves.get_or_insert_with(LPooled::take);
            memo.footprints.get_or_insert_with(LPooled::take);
            memo.admits.get_or_insert_with(LPooled::take);
        }
        let mut parts: SmallVec<[Leaf; 4]> = SmallVec::new();
        for m in members.iter() {
            if shape.could_match(env, m)? {
                self.leaves_memo(env, m, false, false, memo, &mut parts)?
            }
        }
        let mut names = SmallVec::new();
        merge_leaves(env, parts, &mut names)?;
        Ok(names)
    }

    /// The part of `typ` this pattern covers when its only refutable parts
    /// are `null` literals and constructors: `typ` with `null` at each
    /// `null` and, where a constructor stands over a union, the members
    /// it takes, so `{a: null}` over `{a: [i64, null]}` covers `{a: null}`
    /// and `` (`B, n) `` over `` ([`A, `B], i64) `` covers `` (`B, i64) ``.
    /// A struct member passes as [`Self::is_match`] reads it: at the
    /// pattern's width, each field it names at its index.
    /// `None` for any other pattern, or where no member passes.
    #[cfg(test)]
    pub(crate) fn matched_part(&self, env: &Env, typ: &Type) -> Option<Type> {
        self.part(env, typ, false)
    }

    #[cfg(test)]
    fn part(&self, env: &Env, typ: &Type, heads: bool) -> Option<Type> {
        let parts = |binds: &[Self], ts: &[Type]| {
            (ts.len() == binds.len()).then_some(())?;
            let parts = binds
                .iter()
                .zip(ts.iter())
                .map(|(b, t)| b.part(env, t, heads))
                .collect::<Option<SmallVec<[Type; 8]>>>()?;
            Some(TypSlice::from_iter(parts))
        };
        let literal = |typ_of: Typ| {
            let t = Type::Primitive(typ_of.into());
            t.could_match(env, typ).unwrap_or(false).then_some(t)
        };
        ensure_sufficient(|| match self {
            Self::Bind(_) | Self::Ignore => Some(typ.clone()),
            Self::Literal { value: Value::Null, .. } => literal(Typ::Null),
            Self::Literal { value: Value::Bool(_), .. } if heads => literal(Typ::Bool),
            Self::Or { alts } if heads => union_of(
                alts.iter().map(|a| a.part(env, typ, heads)).collect::<Option<_>>()?,
            ),
            Self::Slice { kind: SliceKind::Tuple, binds, all: _ } => {
                match &expand(env, typ)? {
                    Type::Tuple(ts) => Some(Type::Tuple(parts(binds, ts)?)),
                    t => self.members_part(env, t, heads),
                }
            }
            Self::Variant { tag, binds, all: _ } => match &expand(env, typ)? {
                Type::Variant(t, ts, at) if t == tag => {
                    Some(Type::Variant(t.clone(), parts(binds, ts)?, *at))
                }
                t => self.members_part(env, t, heads),
            },
            Self::Struct { binds, width, all: _ } => match &expand(env, typ)? {
                Type::Struct(fs) => {
                    let named =
                        |(n, i, _): &(ArcStr, usize, Self)| width.admits_field(fs, n, *i);
                    (width.admits(fs.len()) && binds.iter().all(named)).then_some(())?;
                    let fields = fs
                        .iter()
                        .map(|(n, t, at)| {
                            let t = match binds.iter().find(|(m, _, _)| m == n) {
                                Some((_, _, p)) => p.part(env, t, heads)?,
                                None => t.clone(),
                            };
                            Some((n.clone(), t, *at))
                        })
                        .collect::<Option<SmallVec<[_; 8]>>>()?;
                    Some(Type::Struct(TypSlice::from_iter(fields)))
                }
                t => self.members_part(env, t, heads),
            },
            _ => None,
        })
    }

    /// [`Self::part`] over `t`, a union: the parts of its members.
    #[cfg(test)]
    fn members_part(&self, env: &Env, t: &Type, heads: bool) -> Option<Type> {
        let Type::Set(ms) = t else { return None };
        union_of(ms.iter().filter_map(|m| self.part(env, m, heads)).collect())
    }

    /// Whether every value of `typ` passes this pattern's structure:
    /// the pattern is irrefutable over `typ`. A constructor pattern
    /// covers only a position whose type is that constructor, so its own
    /// tag, arity or field test decides nothing there; `inferred` pairs
    /// an or-pattern's alternatives and a slice's elements with their
    /// members, as [`Self::child_types`] does.
    pub fn covers(&self, env: &Env, typ: &Type, inferred: bool) -> bool {
        let mut memo = None;
        self.covers_memo(env, typ, inferred, &mut memo)
    }

    fn covers_memo(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        memo: &mut Option<LPooled<AHashMap<(usize, crate::typ::DefType, bool), bool>>>,
    ) -> bool {
        ensure_sufficient(|| {
            if let Self::Bind(_) | Self::Ignore = self {
                return true;
            }
            if matches!(
                self,
                Self::Literal { .. }
                    | Self::Slice { kind: SliceKind::Array | SliceKind::List, .. }
                    | Self::SlicePrefix { .. }
                    | Self::SliceSuffix { .. }
            ) {
                return false;
            }
            let cacheable = !typ.has_unbound();
            let ptr = self as *const Self as usize;
            let key = cacheable.then(|| crate::typ::DefType::resolve(typ, env));
            if let Some(ref k) = key
                && let Some(m) = memo.as_ref()
                && let Some(&res) = m.get(&(ptr, k.clone(), inferred))
            {
                return res;
            }
            let res = self.covers_inner(env, typ, inferred, memo);
            if let Some(k) = key
                && let Some(m) = memo.as_mut()
            {
                m.insert((ptr, k, inferred), res);
            }
            res
        })
    }

    fn covers_inner(
        &self,
        env: &Env,
        typ: &Type,
        inferred: bool,
        memo: &mut Option<LPooled<AHashMap<(usize, crate::typ::DefType, bool), bool>>>,
    ) -> bool {
        // alternatives cover a type when each of its members is covered by
        // one of them
        if let Self::Or { alts } = self {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            if typ.union_members(env, &mut members).is_err() || members.is_empty() {
                return false;
            }
            if members.len() > 1 {
                memo.get_or_insert_with(LPooled::take);
            }
            return members
                .iter()
                .all(|m| alts.iter().any(|a| a.covers_memo(env, m, false, memo)));
        }
        // an abstract pattern's run-time test reads the tag alone: it covers
        // a union of its type's instances whose every representation its
        // payload covers
        if let Self::Abstract { id, bind, .. } = self {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            if typ.union_members(env, &mut members).is_err() || members.is_empty() {
                return false;
            }
            if members.len() > 1 {
                memo.get_or_insert_with(LPooled::take);
            }
            return members.iter().all(|m| {
                matches!(expand(env, m), Some(Type::Abstract { id: t, .. }) if t == *id)
                    && self
                        .member_rep(env, m)
                        .is_some_and(|r| bind.covers_memo(env, &r, false, memo))
            });
        }
        let mut shape = expand(env, typ);
        // a union of one type, a cell a use decided beside its binding, is that
        // type
        let one;
        let typ = match &shape {
            Some(Type::Set(_)) => {
                one = typ.resolve_tvars().normalize();
                shape = expand(env, &one);
                &one
            }
            _ => typ,
        };
        if matches!(&shape, Some(Type::Set(_))) {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            if typ.union_members(env, &mut members).is_err() || members.is_empty() {
                return false;
            }
            if members.len() > 1 {
                memo.get_or_insert_with(LPooled::take);
            }
            return members.iter().all(|m| self.covers_memo(env, m, false, memo));
        }
        let shaped = match (self, &shape) {
            (
                Self::Slice { kind: SliceKind::Tuple, binds, .. },
                Some(Type::Tuple(ts)),
            ) => ts.len() == binds.len(),
            (Self::Variant { tag, binds, .. }, Some(Type::Variant(t, ts, _))) => {
                t == tag && ts.len() == binds.len()
            }
            (Self::Struct { width, binds, .. }, Some(Type::Struct(fs))) => {
                width.admits(fs.len())
                    && binds.iter().all(|(n, i, _)| width.admits_field(fs, n, *i))
            }
            _ => false,
        };
        let Some(ts) = shaped.then(|| self.child_types(env, typ, inferred)).flatten()
        else {
            return false;
        };
        let sub = self.children_inferred(inferred);
        self.children()
            .into_iter()
            .zip(ts)
            .all(|(c, t)| t.is_some_and(|(t, _)| c.covers_memo(env, &t, sub, memo)))
    }

    /// Whether an abstract pattern is in this one.
    pub(in crate::node) fn holds_abstract(&self) -> bool {
        ensure_sufficient(|| {
            matches!(self, Self::Abstract { .. })
                || self.children().into_iter().any(|c| c.holds_abstract())
        })
    }

    /// True when the pattern matches any value of the scrutinee's type:
    /// `Select`'s wildcard test. A variant pattern with an all-bind
    /// payload is irrefutable given its tag matched, but its inferred
    /// predicate still carries the tag test.
    pub fn matches_anything(&self) -> bool {
        ensure_sufficient(|| self.matches_anything_inner())
    }

    /// Shape test only: an array slice pattern of any element
    /// refutability.
    pub fn is_array_slice(&self) -> bool {
        match self {
            Self::Slice { kind: SliceKind::Array | SliceKind::List, .. }
            | Self::SlicePrefix { .. }
            | Self::SliceSuffix { .. } => true,
            Self::Or { alts } => alts.iter().any(|a| a.is_array_slice()),
            _ => false,
        }
    }

    /// The length range of an array slice pattern, `Some((k, exact))`:
    /// it matches only arrays of length == k (`exact`) or >= k,
    /// regardless of whether its element sub-patterns can refute.
    pub fn array_len_range(&self) -> Option<(usize, bool)> {
        match self {
            Self::Slice { kind: SliceKind::Array | SliceKind::List, all: _, binds } => {
                Some((binds.len(), true))
            }
            Self::SlicePrefix { list: _, all: _, prefix, tail: _ } => {
                Some((prefix.len(), false))
            }
            Self::SliceSuffix { all: _, head: _, suffix } => Some((suffix.len(), false)),
            _ => None,
        }
    }

    /// The pattern's array-length coverage claim: the length range, but
    /// only when every element sub-pattern matches anything. The type
    /// half of the claim is the caller's to verify.
    /// Under a written type test, `explicit`, the elements must also
    /// cover its element type: nothing else tests them.
    pub fn array_len_coverage(
        &self,
        env: &Env,
        explicit: Option<&Type>,
    ) -> Option<(usize, bool)> {
        let all_cover = match self {
            Self::Slice { kind: SliceKind::Array | SliceKind::List, all: _, binds } => {
                binds.iter().all(|p| p.matches_anything())
            }
            Self::SlicePrefix { list: _, all: _, prefix, tail: _ } => {
                prefix.iter().all(|p| p.matches_anything())
            }
            Self::SliceSuffix { all: _, head: _, suffix } => {
                suffix.iter().all(|p| p.matches_anything())
            }
            _ => false,
        };
        let typed = match explicit {
            None => true,
            Some(t) => {
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                let listed = t.union_members(env, &mut members).is_ok();
                let mut shaped = members
                    .iter()
                    .filter_map(|m| self.child_types(env, m, false))
                    .peekable();
                listed
                    && shaped.peek().is_some()
                    && shaped.all(|ts| {
                        self.children().into_iter().zip(ts).all(|(c, t)| {
                            t.is_some_and(|(t, _)| c.covers(env, &t, false))
                        })
                    })
            }
        };
        if all_cover && typed { self.array_len_range() } else { None }
    }

    fn matches_anything_inner(&self) -> bool {
        match &self {
            Self::Bind(_) | Self::Ignore => true,
            // an alternative matches anything of its own member only
            Self::Or { .. }
            | Self::Literal { .. }
            | Self::Variant { .. }
            | Self::Abstract { .. } => false,
            Self::Slice { kind: SliceKind::Tuple, all: _, binds } => {
                binds.iter().all(|p| p.matches_anything())
            }
            Self::Struct { all: _, width: _, binds } => {
                binds.iter().all(|(_, _, p)| p.matches_anything())
            }
            Self::Slice { kind: SliceKind::Array | SliceKind::List, .. }
            | Self::SlicePrefix { .. }
            | Self::SliceSuffix { .. } => false,
        }
    }
}
