use super::{
    Holder, Leaf, PatMemo, SliceKind, StructPatternNode, StructWidth, expand,
    members_refusal, set_members,
};
use crate::{
    BindId, CompileCtx, PrintFlag, Scope, SourcePosition, TypArc, TypSlice,
    env::{ChangesLater, scope_kind},
    expr::{Name, Origin, StructurePattern, WrittenAt},
    format_with_flags,
    node::solving,
    stack::ensure_sufficient,
    typ::{
        Type, TypeMismatch, TypeRef,
        bounds::{Arm, Pat, Use},
        tvar::{AtLevel, Level},
    },
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_core::path::Path;
use netidx_value::Value;
use smallvec::{SmallVec, smallvec};
use triomphe::Arc;

/// How pattern-leaf names bind during compile: `Fresh` allocates;
/// `Record` allocates and records `name → (id, type)` (an or-pattern's
/// first alternative); `Reuse` looks the id up instead of allocating and
/// adds nothing to the env. A name the alternatives share types as the
/// union of their types: under a written predicate here, under an
/// inferred one once the select narrows them.
enum BindMode<'a> {
    Fresh,
    Record(&'a mut AHashMap<ArcStr, (BindId, Type)>),
    Reuse(&'a mut AHashMap<ArcStr, (BindId, Type)>),
}

impl BindMode<'_> {
    fn reborrow(&mut self) -> BindMode<'_> {
        match self {
            Self::Fresh => BindMode::Fresh,
            Self::Record(m) => BindMode::Record(&mut **m),
            Self::Reuse(m) => BindMode::Reuse(&mut **m),
        }
    }
}

/// What stays fixed across one pattern's compile.
#[derive(Clone, Copy)]
pub(super) struct PatCx<'a> {
    pub(super) scope: &'a Scope,
    pub(super) pos: SourcePosition,
    pub(super) ori: &'a Arc<Origin>,
    /// The predicate was inferred from this pattern, so an or-pattern's
    /// Set holds one member per alternative, in order.
    pub(super) inferred: bool,
    /// The arm's predicate was inferred, here or above a payload: an
    /// abstract pattern's payload is compiled against a representation
    /// at parameters of its own.
    pub(super) own_payloads: bool,
    pub(super) holder: Holder,
    /// The pattern `holder` holds, of which the one compiling is a part.
    pub(super) whole: &'a StructurePattern,
}

fn leaf_bind(
    ctx: &mut CompileCtx,
    cx: PatCx,
    name: &Name,
    typ: &Type,
    mode: &mut BindMode,
) -> Result<BindId> {
    let pos = name.pos_or(cx.pos);
    let name = &name.name;
    let fresh = |ctx: &mut CompileCtx| {
        ctx.env
            .bind_variable(&cx.scope.lexical, name, typ.clone(), pos, cx.ori.clone())
            .id
    };
    match mode {
        BindMode::Fresh => Ok(fresh(ctx)),
        BindMode::Record(map) => {
            let id = fresh(ctx);
            map.insert(name.clone(), (id, typ.clone()));
            Ok(id)
        }
        BindMode::Reuse(map) => match map.get(name) {
            // under an inferred predicate the alternatives' types are
            // judged once the select narrows them (`leaves`)
            Some((id, _)) if cx.inferred => Ok(*id),
            Some((id, t0)) => {
                let id = *id;
                if !(t0.decided_holds(&ctx.env, typ)?
                    && typ.decided_holds(&ctx.env, t0)?)
                {
                    let u = Type::union(&ctx.env, &[t0, typ])?;
                    map.insert(name.clone(), (id, u.clone()));
                    ctx.env.retype(id, u);
                }
                Ok(id)
            }
            None => bail!(
                "or-pattern alternatives must bind the same names ({name} is \
                 not bound by the first alternative)"
            ),
        },
    }
}

/// Bind a `name@` capture: the whole value at this position.
fn bind_all(
    ctx: &mut CompileCtx,
    cx: PatCx,
    all: &Option<Name>,
    typ: &Type,
    mode: &mut BindMode,
) -> Result<Option<BindId>> {
    all.as_ref().map(|n| leaf_bind(ctx, cx, n, typ, mode)).transpose()
}

/// Bind a pattern's names to the parts of a value of type `t`: a select of
/// one arm, so the pattern must take every value.
pub(crate) fn destructure(
    ctx: &CompileCtx,
    pat: Pat,
    t: &Type,
    pos: SourcePosition,
) -> Result<()> {
    destructure_with(ctx, pat, None, t, pos)
}

/// [`destructure`] for a `let` binding, carrying the pattern as written so
/// refusals name `let` and the written pattern. `annotated`: `t` is the
/// `let`'s written type, which each name's part of bounds.
pub(crate) fn destructure_let(
    ctx: &CompileCtx,
    pat: Pat,
    written: &StructurePattern,
    annotated: bool,
    t: &Type,
    pos: SourcePosition,
) -> Result<()> {
    // XCR gemini for claude: [bug/medium] `t.with_deref(|t| t.is_some())` has
    // two symmetric bugs: (1) `Type::with_deref` returns `None` for
    // `Type::Rigid`, disabling upper-bound sealing on annotated destructuring
    // of a declared bounded variable (`let f = 'x: (i64, i64) |p: 'x| { let
    // mut (a, b): 'x = p; a <- "bad"; (a, b) }` passes `--check` instead of
    // refusing `i64 does not contain string`); (2) `Type::with_deref` does not
    // expand transparent `Type::Ref` aliases, so `type Id<'p> = 'p; let mut
    // (g, _): Id<'g> = (1, 2); g <- "w"` is falsely refused (`i64 does not
    // contain string`). Expand `Type::Ref` and exempt only bare unbound `TVar`s
    // (not `Type::Rigid`). (rev1228g-41)
    // a bare open variable writes no part, and is routed once for each type
    // that reaches it: a bound above would have to hold them all
    // 2026-12-29 gemini: Pinned by
    // rev1228g_41_annotated_rigid_destructure_seals_upper_bound_refused and
    // rev1228g_41_transparent_alias_bare_open_tvar_destructure_widens.
    let annotated = annotated && !is_bare_open_tvar(&ctx.env, t);
    destructure_with(ctx, pat, Some((written, annotated)), t, pos)
}

fn is_bare_open_tvar(env: &crate::env::Env, t: &Type) -> bool {
    let mut cur = t.clone();
    let mut seen: SmallVec<[Type; 4]> = SmallVec::new();
    loop {
        match cur {
            Type::TVar(ref tv) => match tv.binding() {
                Some(b) => cur = b,
                None => return true,
            },
            Type::Settled(ref s) => cur = s.typ.clone(),
            Type::App(ref c, ref a) => match Type::app_filled(c, a) {
                Some(filled) => cur = filled,
                None => return false,
            },
            Type::Ref(_) if !cur.is_trait_ref(env) => {
                if seen.iter().any(|s| crate::typ::strictly_identical(s, &cur)) {
                    return false;
                }
                seen.push(cur.clone());
                match cur.lookup_ref_probe(env) {
                    Some((_, body)) => cur = body,
                    None => return false,
                }
            }
            _ => return false,
        }
    }
}

fn destructure_with(
    ctx: &CompileCtx,
    pat: Pat,
    written: Option<(&StructurePattern, bool)>,
    t: &Type,
    pos: SourcePosition,
) -> Result<()> {
    let at = format_compact!("{}:{}", pos.line, pos.column);
    // a value nothing has decided is at most what the pattern admits
    if t.with_deref(|t| t.is_none())
        && let Some(shape) = pat.admits()
    {
        solving(|s| s.constrain(&ctx.env, t, &shape)).map_err(|e| {
            match (written, e.downcast_ref::<TypeMismatch>()) {
                (Some((w, _)), Some(m)) => {
                    anyhow!("let pattern {w} does not match {} ({at})", m.actual())
                }
                _ => e,
            }
        })?
    }
    solving(|s| {
        let id = s.select(vec![Arm { pat, guarded: false }], at.as_str().into());
        if let Some((w, annotated)) = written {
            let w = format_compact!("{w}").as_str().into();
            s.destructure_written(id, w, annotated);
        }
        s.watch(&ctx.env, t, Use::Select(id))
    })
}

impl StructPatternNode {
    /// The pattern as the solver routes values through it: each name the
    /// cell its binding is typed by.
    pub(crate) fn by_bounds(&self, ctx: &CompileCtx) -> Result<Pat> {
        let cell = |id: &BindId| match ctx.env.by_id.get(id).map(|b| &b.typ) {
            Some(Type::TVar(tv)) => {
                crate::typ::bounds::with(|s| s.track(tv));
                Ok(tv.clone())
            }
            _ => bail!("BUG: a pattern's name {id:?} has no cell"),
        };
        let named = |id: &Option<BindId>| id.as_ref().map(cell).transpose();
        let all = |ps: &[Self]| -> Result<Vec<Pat>> {
            ps.iter().map(|p| p.by_bounds(ctx)).collect()
        };
        Ok(match self {
            Self::Ignore => Pat::Any(None),
            Self::Bind(id) => Pat::Any(Some(cell(id)?)),
            Self::Literal { all: whole, value: Value::Bool(b) } => {
                Pat::Bool(named(whole)?, *b)
            }
            Self::Literal { all: whole, value } => {
                let lit = Pat::LitVal(Type::of_literal(value)?, value.clone());
                match named(whole)? {
                    Some(whole) => Pat::Whole(whole, Box::new(lit)),
                    None => lit,
                }
            }
            Self::Slice { kind: SliceKind::Tuple, all: whole, binds } => {
                Pat::Tuple(named(whole)?, all(binds)?)
            }
            Self::Slice { kind, all: whole, binds } => Pat::Elems {
                all: named(whole)?,
                list: *kind == SliceKind::List,
                elems: all(binds)?,
                open: None,
            },
            Self::SlicePrefix { list, all: whole, prefix, tail } => Pat::ElemsPrefix {
                all: named(whole)?,
                list: *list,
                elems: all(prefix)?,
                tail: named(tail)?,
            },
            Self::SliceSuffix { all: whole, head, suffix } => Pat::ElemsSuffix {
                all: named(whole)?,
                list: false,
                head: named(head)?,
                elems: all(suffix)?,
            },
            Self::Struct { all: whole, width, binds } => {
                let fs: Result<Vec<(ArcStr, Pat)>> = binds
                    .iter()
                    .map(|(n, _, p)| Ok((n.clone(), p.by_bounds(ctx)?)))
                    .collect();
                Pat::Struct(named(whole)?, fs?, matches!(width, StructWidth::Exact(_)))
            }
            Self::Variant { tag, all: whole, binds } => {
                Pat::Variant(named(whole)?, tag.clone(), all(binds)?)
            }
            Self::Abstract { id, all: whole, bind, .. } => {
                Pat::Abs(named(whole)?, *id, Box::new(bind.by_bounds(ctx)?))
            }
            Self::Or { alts } => Pat::Or(all(alts)?),
        })
    }

    /// Compile `spec` against the explicit type `type_predicate` (a
    /// `let` or lambda parameter's type).
    pub(in crate::node) fn compile(
        ctx: &mut CompileCtx,
        type_predicate: &Type,
        spec: &StructurePattern,
        holder: Holder,
        scope: &Scope,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Self> {
        let cx = PatCx {
            scope,
            pos,
            ori: &ori,
            inferred: false,
            own_payloads: false,
            holder,
            whole: spec,
        };
        Self::compile_with(ctx, cx, type_predicate, spec)
    }

    /// A written type a pattern takes apart names no type a later
    /// statement of its block declares or may import: the name would
    /// mean that one where the pattern is checked.
    pub(in crate::node) fn named_before(ctx: &CompileCtx, written: &Type) -> Result<()> {
        let mut t = written.clone();
        while let Type::Ref(tr) = &t {
            if crate::node::later_typedef(ctx, tr) {
                return Err(declared_later(tr));
            }
            t = t.lookup_ref_peek(&ctx.env)?
        }
        Ok(())
    }

    /// Under a check by bounds, the pattern compiled by its own shape,
    /// each name a cell of its own: the check routes the value it stands
    /// over to them ([`destructure`]).
    pub(in crate::node) fn compile_shape(
        ctx: &mut CompileCtx,
        spec: &StructurePattern,
        holder: Holder,
        scope: &Scope,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Self> {
        let shape = {
            let _generic = AtLevel::enter(Level::GENERIC);
            spec.infer_type_predicate(&ctx.env, &scope.lexical)?.any_as_tvar()
        };
        let cx = PatCx {
            scope,
            pos,
            ori: &ori,
            inferred: true,
            own_payloads: true,
            holder,
            whole: spec,
        };
        let pattern = Self::compile_with(ctx, cx, &shape, spec)?;
        pattern.ids(&mut |id| ctx.env.retype(id, Type::empty_tvar()));
        Ok(pattern)
    }

    pub(super) fn compile_with(
        ctx: &mut CompileCtx,
        cx: PatCx,
        type_predicate: &Type,
        spec: &StructurePattern,
    ) -> Result<Self> {
        if !spec.binds_uniq() {
            bail!("bound variables must have unique names")
        }
        Self::compile_int(ctx, cx, type_predicate, spec, BindMode::Fresh)
    }

    fn compile_int(
        ctx: &mut CompileCtx,
        cx: PatCx,
        type_predicate: &Type,
        spec: &StructurePattern,
        mode: BindMode,
    ) -> Result<Self> {
        ensure_sufficient(|| Self::compile_int_inner(ctx, cx, type_predicate, spec, mode))
    }

    /// A slice pattern's parts against an `Array`/`List` type: the
    /// `all@` capture, the `rest..` bind (array-typed) and the elements,
    /// each against its own member of an inferred element Set.
    fn compile_slice(
        ctx: &mut CompileCtx,
        cx: PatCx,
        typ: &Type,
        list: bool,
        open: bool,
        all: &Option<Name>,
        rest: &Option<Name>,
        elems: &[StructurePattern],
        mut mode: BindMode,
    ) -> Result<(Option<BindId>, Option<BindId>, Box<[Self]>)> {
        let want = if list {
            Type::List(TypArc::new(Type::empty_tvar()))
        } else {
            Type::Array(TypArc::new(Type::empty_tvar()))
        };
        typ.check_contains(&ctx.env, &want)?;
        let et = typ.with_deref(|t| match t {
            Some(Type::Array(et)) if !list => Some((**et).clone()),
            Some(Type::List(et)) if list => Some((**et).clone()),
            _ => None,
        });
        let Some(et) = et else {
            return format_with_flags(PrintFlag::DerefTVars, || {
                bail!("slice patterns can't match {typ}")
            });
        };
        let members = match cx.inferred {
            true => set_members(&et, elems.len() + open as usize),
            false => None,
        };
        let all = bind_all(ctx, cx, all, typ, &mut mode)?;
        let rest = rest.as_ref().map(|n| leaf_bind(ctx, cx, n, typ, &mut mode));
        let rest = rest.transpose()?;
        let elems = elems
            .iter()
            .enumerate()
            .map(|(i, p)| {
                let et = members.as_ref().map_or(&et, |ts| &ts[i]);
                Self::compile_int(ctx, cx, et, p, mode.reborrow())
            })
            .collect::<Result<Box<[Self]>>>()?;
        Ok((all, rest, elems))
    }

    fn compile_int_inner(
        ctx: &mut CompileCtx,
        cx: PatCx,
        type_predicate: &Type,
        spec: &StructurePattern,
        mut mode: BindMode,
    ) -> Result<Self> {
        // an alias of an alias expands to its body: typedefs are
        // contractive, so the chain ends. The chase fills no cell, and stops
        // at a name a later statement declares or may import, which means
        // that type: a name binds at it, and a pattern that tests or takes it
        // apart is refused
        let binds = matches!(spec, StructurePattern::Bind(_) | StructurePattern::Ignore);
        // a name binds at the type as written
        let written = type_predicate.clone();
        let mut type_predicate = type_predicate.clone();
        while let Type::Ref(tr) = &type_predicate {
            if crate::node::later_typedef(ctx, tr) {
                if binds {
                    break;
                }
                return Err(declared_later(tr));
            }
            type_predicate = match type_predicate.lookup_ref_peek(&ctx.env) {
                Ok(t) => t,
                Err(e)
                    if binds
                        && (e.is::<ChangesLater>()
                            || (Path::levels(&*tr.name) == 1
                                && e.is::<crate::typ::UnresolvableRef>())) =>
                {
                    break;
                }
                Err(e) => return Err(e),
            };
        }
        let type_predicate = &type_predicate;
        // under a written type, a constructor pattern at a union narrows to
        // the members it can match, as an arm narrows over its scrutinee;
        // its own test then decides them (`covers`)
        let constructor = matches!(
            spec,
            StructurePattern::Tuple { .. }
                | StructurePattern::Variant { .. }
                | StructurePattern::Struct { .. }
                | StructurePattern::Slice { .. }
                | StructurePattern::SlicePrefix { .. }
                | StructurePattern::SliceSuffix { .. }
        );
        // CR claude for claude: [dead/medium] This branch cannot run. `inferred` is
        // false only through `StructPatternNode::compile`, and its three callers
        // (`lower_over_operands`, the `compile_pattern` closure in `bind.rs`, and the
        // parameter loop in `instance.rs`) pass it only a bare name or `_`; every other
        // pattern goes through `compile_shape` or `PatternNode::compile`. What only
        // this branch uses is dead with it: `members_refusal`, `written_named`,
        // `names_by_member_memo`, `leaves_memo`, `merge_leaves`,
        // `StructurePattern::complete_type_predicate` with its `unique_completion`
        // helpers, and `Type::narrow_pattern`, which is the only way into
        // `graphix-types/src/typ/tvar/narrow.rs` outside its tests, so that whole file
        // (1,105 lines) goes too. `covers`, `array_len_coverage` and `matches_anything`
        // have no other caller either, `StructurePattern::meets_undecided`,
        // `meets_decided` and `meets_rigid_written` have none at all, and
        // `rigid_refusal` is only ever called with `Holder::Formal`. Restrict `compile`
        // to a name or `_`, then delete the branch, these functions, the `PatCx` fields
        // that select it, and the unit tests that pin only them. Keep `child_types`,
        // `member_parts`, `footprint_memo`, `may_admit` and `realign_decided`, which
        // `Select` and fusion use. Found by reading every caller; not run. Also
        // reported as (t-parser-b-01). (c-pattern-03)
        if constructor
            && !cx.inferred
            && type_predicate.with_deref(|t| matches!(t, Some(Type::Set(_))))
        {
            let env = &ctx.env;
            let shape = spec.infer_type_predicate(env, &cx.scope.lexical)?;
            // the written type is the run-time test: the completion shapes
            // only the binds
            let shape = match spec
                .complete_type_predicate(env, &shape, type_predicate)
                .map_err(|e| members_refusal(env, e, cx.ori, cx.holder, cx.whole))?
            {
                Some(t) => t,
                None => shape,
            };
            let shape = shape.any_as_tvar();
            if !type_predicate.narrow_pattern(env, &shape)? {
                type_predicate.check_contains(env, &shape)?;
            }
            let prior: SmallVec<[(BindId, Type); 4]> = match &mode {
                BindMode::Reuse(map) => map.values().cloned().collect(),
                BindMode::Fresh | BindMode::Record(_) => SmallVec::new(),
            };
            let node = Self::compile_int_inner(ctx, cx, &shape, spec, mode.reborrow())?;
            let mut memo = PatMemo::default();
            for Leaf { id, typ, .. } in
                node.names_by_member_memo(&ctx.env, type_predicate, &shape, &mut memo)?
            {
                let typ = match prior.iter().find(|(p, _)| *p == id) {
                    Some((_, t0)) => Type::union(&ctx.env, &[t0, &typ])?,
                    None => typ,
                };
                if let BindMode::Record(map) | BindMode::Reuse(map) = &mut mode
                    && let Some((_, t)) = map.values_mut().find(|(p, _)| *p == id)
                {
                    *t = typ.clone()
                }
                ctx.env.retype(id, typ)
            }
            let env = &ctx.env;
            if let Ok(rest) = type_predicate.diff(env, &shape)
                && node
                    .footprint_memo(env, &shape, false, &mut memo)
                    .is_some_and(|fp| fp.rep_collision(env, &rest).is_some())
            {
                let (a, b) = (shape.resolve_tvars(), rest.resolve_tvars());
                return format_with_flags(PrintFlag::DerefTVars, || {
                    bail!(
                        "this pattern can't tell {a} from {b}: its structure test \
                         passes a value of either; test the type first"
                    )
                });
            }
            return Ok(node);
        }
        let t = match &spec {
            StructurePattern::Or(alts) => {
                if alts.len() < 2 {
                    bail!("an or-pattern needs at least two alternatives")
                }
                let mut names0: SmallVec<[&ArcStr; 8]> = smallvec![];
                alts[0].with_names(&mut |n| names0.push(n));
                names0.sort();
                for alt in &alts[1..] {
                    let mut names: SmallVec<[&ArcStr; 8]> = smallvec![];
                    alt.with_names(&mut |n| names.push(n));
                    names.sort();
                    let mut d = names.clone();
                    d.dedup();
                    if d.len() != names.len() {
                        bail!("bound variables must have unique names")
                    }
                    if names != names0 {
                        bail!("or-pattern alternatives must bind the same names")
                    }
                }
                for (i, alt) in alts.iter().enumerate() {
                    if alts[..i].iter().any(|prev| prev == alt) {
                        bail!(
                            "unreachable or-pattern alternative: duplicate of an \
                             earlier alternative"
                        )
                    }
                }
                // Each alternative compiles against its own member of an
                // inferred predicate; under an explicit `T as p1 | p2`
                // every alternative checks against T.
                let alt_types = match cx.inferred {
                    true => set_members(type_predicate, alts.len()),
                    false => None,
                };
                let mut local = AHashMap::default();
                let (map, reuse_first) = match &mut mode {
                    BindMode::Fresh => (&mut local, false),
                    BindMode::Record(m) => (&mut **m, false),
                    BindMode::Reuse(m) => (&mut **m, true),
                };
                let compiled = alts
                    .iter()
                    .enumerate()
                    .map(|(i, alt)| {
                        let typ = alt_types.as_ref().map_or(type_predicate, |ts| &ts[i]);
                        let mode = if i == 0 && !reuse_first {
                            BindMode::Record(&mut *map)
                        } else {
                            BindMode::Reuse(&mut *map)
                        };
                        Self::compile_int(ctx, cx, typ, alt, mode)
                    })
                    .collect::<Result<Box<[Self]>>>()?;
                // a bare name or `_` matches every value of every member; any
                // other alternative only its own member's, judged by the
                // select arm by arm
                let wild = |p: &Self| match cx.inferred {
                    true => matches!(p, Self::Bind(_) | Self::Ignore),
                    false => p.covers(&ctx.env, type_predicate, false),
                };
                for i in 1..compiled.len() {
                    if compiled[..i].iter().any(wild) {
                        bail!(
                            "unreachable or-pattern alternative: an earlier \
                             alternative already matches anything"
                        )
                    }
                }
                Self::Or { alts: compiled }
            }
            StructurePattern::Ignore => Self::Ignore,
            StructurePattern::Literal { all, value, form: _ } => {
                let typ = Type::of_literal(value)?;
                type_predicate.check_contains(&ctx.env, &typ)?;
                let all = bind_all(ctx, cx, all, &typ, &mut mode)?;
                Self::Literal { all, value: value.clone() }
            }
            StructurePattern::Bind(name) => {
                Self::Bind(leaf_bind(ctx, cx, name, &written, &mut mode)?)
            }
            StructurePattern::SlicePrefix { list, all, prefix, tail } => {
                let (all, tail, prefix) = Self::compile_slice(
                    ctx,
                    cx,
                    type_predicate,
                    *list,
                    true,
                    all,
                    tail,
                    prefix,
                    mode,
                )?;
                Self::SlicePrefix { list: *list, all, prefix, tail }
            }
            StructurePattern::SliceSuffix { all, head, suffix } => {
                let (all, head, suffix) = Self::compile_slice(
                    ctx,
                    cx,
                    type_predicate,
                    false,
                    true,
                    all,
                    head,
                    suffix,
                    mode,
                )?;
                Self::SliceSuffix { all, head, suffix }
            }
            StructurePattern::Slice { list, all, binds } => {
                let (all, _, binds) = Self::compile_slice(
                    ctx,
                    cx,
                    type_predicate,
                    *list,
                    false,
                    all,
                    &None,
                    binds,
                    mode,
                )?;
                let kind = if *list { SliceKind::List } else { SliceKind::Array };
                Self::Slice { kind, all, binds }
            }
            StructurePattern::Tuple { all, binds } => {
                // an open predicate takes the tuple's shape; a tuple has it,
                // and a check would expand the names its elements hold
                if !matches!(type_predicate.deref_cloned(), Some(Type::Tuple(_))) {
                    type_predicate.check_contains(
                        &ctx.env,
                        &Type::Tuple(TypSlice::from_iter(
                            binds.iter().map(|_| Type::empty_tvar()),
                        )),
                    )?;
                }
                let Some(Type::Tuple(elts)) = &type_predicate.deref_cloned() else {
                    return format_with_flags(PrintFlag::DerefTVars, || {
                        bail!("tuple patterns can't match {type_predicate}")
                    });
                };
                if binds.len() != elts.len() {
                    bail!("expected a tuple of length {}", elts.len())
                }
                let all = bind_all(ctx, cx, all, type_predicate, &mut mode)?;
                let binds = elts
                    .iter()
                    .zip(binds.iter())
                    .map(|(t, b)| Self::compile_int(ctx, cx, t, b, mode.reborrow()))
                    .collect::<Result<Box<[Self]>>>()?;
                Self::Slice { kind: SliceKind::Tuple, all, binds }
            }
            StructurePattern::Variant { all, tag, binds } => {
                if !matches!(type_predicate.deref_cloned(), Some(Type::Variant(..))) {
                    type_predicate.check_contains(
                        &ctx.env,
                        &Type::Variant(
                            tag.clone(),
                            TypSlice::from_iter(binds.iter().map(|_| Type::empty_tvar())),
                            WrittenAt::NOWHERE,
                        ),
                    )?;
                }
                let Some(Type::Variant(ttag, elts, _)) = &type_predicate.deref_cloned()
                else {
                    return format_with_flags(PrintFlag::DerefTVars, || {
                        bail!("variant patterns can't match {type_predicate}")
                    });
                };
                if *ttag != *tag {
                    bail!("pattern cannot match type, tag mismatch {ttag} vs {tag}")
                }
                if binds.len() != elts.len() {
                    bail!("expected a variant with {} args", elts.len())
                }
                let all = bind_all(ctx, cx, all, type_predicate, &mut mode)?;
                let binds = elts
                    .iter()
                    .zip(binds.iter())
                    .map(|(t, b)| Self::compile_int(ctx, cx, t, b, mode.reborrow()))
                    .collect::<Result<Box<[Self]>>>()?;
                Self::Variant { tag: tag.clone(), all, binds }
            }
            StructurePattern::Abstract { all, name, at, bind } => {
                let td = ctx
                    .env
                    .lookup_typedef(&cx.scope.lexical, name)?
                    .ok_or_else(|| anyhow!("unknown type {name}"))?;
                if let Some(pos) = at.get() {
                    ctx.env.push_typedef_ref(&td, name, &cx.scope.lexical, pos, cx.ori);
                }
                let Type::Abstract { id, .. } = td.typ() else {
                    bail!("{name} is not an abstract type, so it has no constructor")
                };
                let id = *id;
                let Some(r) = ctx.env.abstract_rep(id, &cx.scope.lexical) else {
                    bail!(
                        "the definition of {name} is not visible here, so its values \
                         cannot be destructured"
                    )
                };
                let (atyp, rep) = r.instantiate(id);
                let own = cx.own_payloads.then(|| r.instantiate(id));
                type_predicate.check_contains(&ctx.env, &atyp)?;
                // the arm is routed by the tag the match tests
                let all = bind_all(ctx, cx, all, type_predicate, &mut mode)?;
                // the payload checks against the declared representation; under
                // an inferred predicate, at parameters of its own, the
                // predicate's being the scrutinee's (`leaves` types its binds)
                let (own, rep) = own.unwrap_or((atyp, rep));
                // the payload stands by its own shape, as the pattern around
                // it does
                let shape =
                    bind.infer_type_predicate(&ctx.env, &cx.scope.lexical)?.any_as_tvar();
                let bind = Self::compile_int(
                    ctx,
                    PatCx { inferred: true, ..cx },
                    &shape,
                    bind,
                    mode,
                )?;
                let bind = Box::new(bind);
                Self::Abstract { id, all, own, rep, bind }
            }
            StructurePattern::Struct { exhaustive, all, binds } => {
                let elts = match expand(&ctx.env, type_predicate) {
                    Some(Type::Struct(ref elts)) => elts.clone(),
                    _ if *exhaustive => {
                        type_predicate.check_contains(
                            &ctx.env,
                            &Type::Struct(TypSlice::from_iter(binds.iter().map(
                                |(name, _, _)| {
                                    (name.clone(), Type::empty_tvar(), WrittenAt::NOWHERE)
                                },
                            ))),
                        )?;
                        let Some(Type::Struct(ref elts)) =
                            expand(&ctx.env, type_predicate)
                        else {
                            return format_with_flags(PrintFlag::DerefTVars, || {
                                bail!("struct patterns can't match {type_predicate}")
                            });
                        };
                        elts.clone()
                    }
                    _ => bail!("non exhaustive struct matches require type annotations"),
                };
                let fields = binds
                    .iter()
                    .map(|(field, pat, _)| {
                        elts.iter()
                            .position(|(name, _, _)| field == name)
                            .map(|i| (i, pat))
                            .ok_or_else(|| anyhow!("no such struct field {field}"))
                    })
                    .collect::<Result<SmallVec<[(usize, &StructurePattern); 8]>>>()?;
                if *exhaustive && fields.len() < elts.len() {
                    bail!("missing bindings for struct fields")
                }
                let width = if !*exhaustive && cx.inferred {
                    StructWidth::AtLeast(elts.len())
                } else {
                    StructWidth::Exact(elts.len())
                };
                let all = bind_all(ctx, cx, all, type_predicate, &mut mode)?;
                let binds = fields
                    .into_iter()
                    .map(|(i, pat)| {
                        let (name, typ, _) = &elts[i];
                        let p = Self::compile_int(ctx, cx, typ, pat, mode.reborrow())?;
                        Ok((name.clone(), i, p))
                    })
                    .collect::<Result<Box<[(ArcStr, usize, Self)]>>>()?;
                Self::Struct { all, width, binds }
            }
        };
        Ok(t)
    }
}

/// The refusal of a pattern over `tr`, a name a later statement of the
/// list it is written in declares.
fn declared_later(tr: &TypeRef) -> anyhow::Error {
    anyhow!(
        "{} names the type a later statement of this {} declares: declare it before \
         this pattern",
        tr.name,
        scope_kind(&tr.scope)
    )
}
