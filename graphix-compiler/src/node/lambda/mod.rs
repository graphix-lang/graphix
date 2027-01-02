mod def;
mod gate;
mod instance;
mod table;
#[cfg(test)]
mod test;

pub(super) use def::enclosing_tvars;
pub(crate) use def::{AnnotationKind, BodyCompile, Held, body_annotation};
pub use def::{
    Around, BodyShare, BodyShared, DefBody, DefKind, DefOrigin, DefShare, DefSource,
    LambdaDef, MethodRequirement, ParamCalls, SourceData,
};
pub(super) use gate::{has_declared_tvar, open_outer_capture, record_trait_ref};
pub(crate) use instance::{BuiltInLambda, fit_callee, loop_callback, same_parameters};
pub use instance::{GXLambda, SelfCall};
pub(in crate::node) use instance::{call_clocked, keeps_call_clock};
pub use table::{DefTable, DefTables, InstanceTypes, Tables};
pub(crate) use table::{tables_decode, tables_encode};

use self::instance::ActivationCharge;
use super::produce_constant;
use crate::{
    CFlag, CompileCtx, ExecCtx, LambdaId, Node, NodeView, Scope, SourcePosition,
    TagValue, TypArc, TypSlice, Update, bailat,
    effects::{LambdaFacts, RecursionKind},
    env::Env,
    expr::{self, ArgKind, Expr, ExprId, LambdaBody},
    image::{
        self, ImageBuf,
        nodes::{NodeTag, put_tag},
    },
    typ::{
        DefaultType, FnArgKind, FnArgType, FnType, TVar, Type, bounds,
        check_param_bounds_acyclic,
        tvar::{AtLevel, Level, current_level},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::sync::Arc as SArc;
use triomphe::Arc;

/// How a lambda literal is bound at its definition site.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum LambdaBinding {
    #[default]
    Unnamed,
    /// Bound by an immutable `let`: its gate generalizes its signature.
    Named,
    /// Bound by `let mut`: cannot be generalized.
    Mutable,
}

#[derive(Debug)]
pub struct Lambda {
    spec: image::LazySpec,
    def: Value,
    typ: Type,
    /// How this lambda literal is bound: an immutable `let` generalizes its
    /// signature; anywhere else its signature is one instance, its enclosing
    /// level's.
    pub(crate) binding: LambdaBinding,
    /// Compiler-synthesized eta wrapper for a trait method used as a value
    /// (`compiler::eta_dispatcher`): allowed to hold its own trait quantifier
    /// when unnamed, checked inline at `around`.
    pub(crate) eta: bool,
    /// The level around it where it was compiled. One no binding names
    /// is checked there, whatever level its check is run from: a part of
    /// a definition that is computed once is compiled at the level around
    /// the definition and checked with it.
    around: Level,
    /// A lambda literal is a constant: present from birth (see Constant).
    resident: TagValue,
    charged: ActivationCharge,
}

impl Lambda {
    /// The definition's `LambdaId`.
    pub fn lambda_id(&self) -> Option<LambdaId> {
        self.def.downcast_ref::<LambdaDef>().map(|d| d.id)
    }

    /// The wrapped `LambdaDef` `Value`, which this node emits at init.
    pub fn def_value(&self) -> &Value {
        &self.def
    }

    /// The literal's source identity (`LambdaDef::source`).
    pub fn source_id(&self) -> ExprId {
        self.def.downcast_ref::<LambdaDef>().map_or_else(|| self.spec.id, |d| d.source)
    }
}

impl Lambda {
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        l: &expr::LambdaExpr,
        _top_id: ExprId,
    ) -> Result<Node> {
        let mut flags = flags;
        flags.remove(CFlag::SeqStep | CFlag::InArm);
        let mut s: LPooled<Vec<&ArcStr>> = LPooled::take();
        for a in l.args.iter() {
            a.pattern.with_names(&mut |n| s.push(n));
        }
        let len = s.len();
        s.sort();
        s.dedup();
        if len != s.len() {
            bail!("arguments must have unique names");
        }
        let id = LambdaId::new();
        let around = current_level();
        let level = Level::definition(id);
        let _level = AtLevel::enter(level);
        // a quantifier bounded by constructor traits alone stands for a
        // constructor applied: each occurrence is `'c<'c#elem>`
        let mut ctors: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
        let ctor_bound = |tc: &Type| {
            Type::is_ctor_trait_bound(&ctx.env, &tc.scope_refs(&scope.lexical))
        };
        for (name, tc) in l.constraints.iter() {
            let bounds = || l.constraints.iter().filter(|(n, _)| n == name);
            if !ctor_bound(tc)
                || ctors.iter().any(|(n, _)| n == name)
                || !bounds().all(|(_, tc)| ctor_bound(tc))
            {
                continue;
            }
            let elem = TVar::empty_named(format_compact!("{name}#elem").as_str().into());
            ctors.push((name.clone(), Type::TVar(elem)));
        }
        let signature = l.args.iter().filter_map(|a| a.constraint.as_ref());
        let signature = signature
            .chain(l.rtype.iter())
            .chain(l.throws.iter())
            .chain(l.constraints.iter().map(|(_, tc)| tc));
        for t in signature {
            crate::warn_later_block_names(ctx, flags, &t.scope_refs(&scope.lexical))?
        }
        if l.vargs.is_some() && matches!(l.body, LambdaBody::Expr(_)) {
            bail!("a variadic argument (`@args`) is for builtins only")
        }
        // the signature's variables by name: one the definitions around
        // this one declare, and this one does not, is theirs
        let mut names: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
        enclosing_tvars(ctx, &mut names);
        names.retain(|name, _| {
            !l.constraints.iter().any(|(n, _)| n == name)
                && !ctors
                    .iter()
                    .any(|(_, e)| matches!(e, Type::TVar(e) if e.name == *name))
        });
        for (_, elem) in ctors.iter() {
            if let Type::TVar(tv) = elem {
                names.insert(tv.name.clone(), elem.clone());
            }
        }
        // one variable per quantifier: a `'a: A + B` bound is a pair per
        // conjunct over one var
        let mut constraints: LPooled<Vec<_>> = l
            .constraints
            .iter()
            .map(|(name, tc)| {
                let tv = match &Type::Param(name.clone())
                    .scope_refs_scoped(&scope.lexical, &mut names)
                {
                    Type::TVar(tv) => tv.clone(),
                    _ => bail!("BUG: a quantifier copied to no variable"),
                };
                let tc = tc.scope_refs_only(&scope.lexical);
                tc.check_bound(&ctx.env)?;
                let tc = tc.scope_refs_scoped(&scope.lexical, &mut names);
                record_trait_ref(&ctx.env, &tc);
                Ok((tv, tc))
            })
            .collect::<Result<_>>()?;
        check_param_bounds_acyclic(&l.constraints)?;
        // a written type, as the definition's signature holds it
        let mut written = |env: &Env, t: &Type| -> Result<Type> {
            Ok(t.scope_refs_only(&scope.lexical)
                .rewrite_trait_args(env)?
                .apply_ctor_quantifiers(&ctors)
                .scope_refs_scoped(&scope.lexical, &mut names))
        };
        let rtype = l.rtype.as_ref().map(|t| written(&ctx.env, t)).transpose()?;
        let throws = l.throws.as_ref().map(|t| written(&ctx.env, t)).transpose()?;
        // a trait as a parameter's type is a fresh bounded quantifier
        // (`|s: Read|` ≡ `'s: Read |s: 's|`), joined to the declared ones
        // so the def gate holds it rigid
        let mut trait_quantifiers: LPooled<Vec<(TVar, Type)>> = LPooled::take();
        let mut param = |env: &Env, base: ArcStr, typ: &Type| -> Result<Type> {
            let scoped = typ.scope_refs(&scope.lexical);
            match &scoped {
                Type::Ref(tr) if env.settled_trait_of_ref(tr)?.is_some() => {
                    record_trait_ref(env, &scoped);
                    let name = Type::fresh_trait_quantifier(base, |n| {
                        constraints.iter().any(|(tv, _)| &*tv.name == n)
                            || trait_quantifiers.iter().any(|(tv, _)| &*tv.name == n)
                    });
                    let tv = TVar::empty_named(name);
                    let bound = Type::Ref(TypArc::new(tr.unapplied()));
                    trait_quantifiers.push((tv.clone(), bound));
                    match (&Type::trait_param(env, tv, tr)?, typ) {
                        // the element as written: the definition's own
                        // variables are its
                        (Type::App(c, _), Type::Ref(raw)) if !raw.params.is_empty() => {
                            let elem = written(env, &raw.params[0])?;
                            Ok(Type::App(c.clone(), TypArc::new(elem)))
                        }
                        (t, _) => Ok(t.clone()),
                    }
                }
                _ => written(env, typ),
            }
        };
        let vargs = match l.vargs.as_ref() {
            None => None,
            Some(None) => Some(None),
            Some(Some(t)) => Some(Some(param(&ctx.env, arcstr::literal!("#args"), t)?)),
        };
        let mut param_types: LPooled<Vec<Option<Type>>> = LPooled::take();
        for (i, a) in l.args.iter().enumerate() {
            let constraint = match &a.constraint {
                None => None,
                Some(typ) => {
                    let name: ArcStr = match a.pattern.single_bind() {
                        Some(n) => format_compact!("#{n}").as_str().into(),
                        None => format_compact!("#arg{i}").as_str().into(),
                    };
                    Some(param(&ctx.env, name, typ)?)
                }
            };
            param_types.push(constraint);
        }
        let argspec = l.args.clone();
        constraints.extend(trait_quantifiers.drain(..));
        let body = DefBody::of(&l.body);
        let builtin = match &l.body {
            LambdaBody::Expr(_) => None,
            LambdaBody::Builtin(name) => Some(name),
        };
        if let DefBody::BuiltIn(builtin) = &body
            && ctx.registry.builtins.get(builtin.as_str()).is_none()
        {
            if !ctx.env.ide.is_lsp() {
                bail!("unknown builtin function {builtin}")
            }
            // the `'name` that ends the lambda's text
            let end = spec.end.0;
            let len = builtin.chars().count() as i32 + 1;
            let pos = SourcePosition { column: (end.column - len).max(1), ..end };
            let pos = if end == expr::WrittenAt::NOWHERE.0 { spec.pos } else { pos };
            let msg = format_args!(
                "unknown builtin function {builtin}: this graphix was not built \
                 with it, so calls are checked against its signature only"
            );
            ctx.env.warn(flags, &spec, pos, end, msg)?;
        }
        if let Some(builtin) = builtin {
            if flags.contains(CFlag::NoBuiltins) {
                bail!("defining builtins is not allowed in this context")
            }
            // a builtin's signature is trusted: fused code reads its
            // result as the type written here
            if !(flags.contains(CFlag::BindBuiltins)
                || ctx.env.ide.is_lsp()
                || ctx.env.package_source(&spec.ori, &scope.lexical))
            {
                bail!(
                    "builtin function {builtin} can be bound only in the source of a \
                     package: a program calls it by the name its package gives it"
                )
            }
            if argspec.iter().any(|a| a.constraint.is_none())
                || matches!(l.vargs, Some(None))
            {
                bail!(
                    "builtin function {builtin} requires all arguments to have type \
                     annotations: write them, or declare the binding's name in its \
                     module's interface (`val f: fn(..) -> ..`), which gives them"
                )
            }
            if rtype.is_none() {
                bail!(
                    "builtin function {builtin} requires a return type annotation: \
                     write it, or declare the binding's name in its module's interface \
                     (`val f: fn(..) -> ..`), which gives it"
                )
            }
            let entry = ctx.registry.builtins.get(builtin.as_str());
            if let Some(built) = entry.and_then(|b| b.built.as_ref()) {
                built.admits(builtin, l)?
            }
        }
        let typ = {
            let args = TypSlice::from_iter(argspec.iter().zip(param_types.iter()).map(
                |(a, pt)| {
                    let typ = match pt {
                        Some(t) => t.clone(),
                        None => Type::empty_tvar(),
                    };
                    let kind = match (&a.kind, a.pattern.single_bind()) {
                        (ArgKind::Positional, name) => {
                            FnArgKind::Positional { name: name.cloned() }
                        }
                        (_, None) => FnArgKind::Positional { name: None },
                        // a default's type is its own where the parameter's
                        // is written with a variable or left to inference, which
                        // a call picks: a call that leaves the label out picks
                        // it by the default
                        (kind, Some(name)) => FnArgKind::Labeled {
                            name: name.clone(),
                            default: kind.default().map(|_| match typ.tvar_free() {
                                true => DefaultType::Param,
                                false => DefaultType::Of(Type::empty_tvar()),
                            }),
                        },
                    };
                    FnArgType { kind, typ }
                },
            ));
            let vargs = match vargs {
                Some(Some(t)) => Some(t.clone()),
                Some(None) => Some(Type::empty_tvar()),
                None => None,
            };
            let rtype = rtype.clone().unwrap_or_else(|| Type::empty_tvar());
            let explicit_throws = throws.is_some();
            let throws = throws.clone().unwrap_or_else(|| Type::empty_tvar());
            let ft = FnType {
                args,
                vargs,
                rtype,
                throws,
                explicit_throws,
                ..FnType::default()
            };
            let ft = ft.declaring(&constraints)?;
            ft.check_quantifiers_held()?;
            ft
        };
        if let Some(builtin) = builtin
            && let Some(entry) = ctx.registry.builtins.get(builtin.as_str())
            && entry.built.is_none()
            && let Some(arity) = entry.arity
            && !arity.matches_fn(&typ)
        {
            let plural = if arity.params == 1 { "" } else { "s" };
            let var = if arity.variadic { " and variadic arguments" } else { "" };
            bail!(
                "builtin function {builtin} expects {} parameter{plural}{var}",
                arity.params
            )
        }
        typ.lambda_ids.set_id(id);
        typ.claim(level);
        let table = SArc::new(DefTables::default());
        let (shared, enclosing) = match &ctx.body {
            Some(outer) => {
                let share =
                    outer.share.lock().literals.entry(spec.id).or_default().clone();
                share.lock().nested = true;
                (share, outer.around.clone())
            }
            None => (BodyShare::default(), Around::nothing()),
        };
        let facts = match &body {
            DefBody::Expr(_) | DefBody::Collection(_) => LambdaFacts::PURE,
            DefBody::BuiltIn(name) => ctx.builtin_effect(name).facts(),
        };
        // No signature ref seeding here: the module tree is mid-registration
        // and a name's final target may not be registered yet. Cells fill
        // at typecheck.
        let def = ctx.registry.lambdawrap.wrap(LambdaDef::of_source(
            id,
            ctx.env.lexical(),
            scope.clone(),
            argspec,
            typ.clone(),
            table,
            shared,
            facts,
            ParamCalls::default(),
            RecursionKind::NotRecursive,
            spec.id,
            level,
            body,
            flags,
            spec.clone(),
            enclosing,
        ));
        ctx.lambda_defs.insert(id, def.clone());
        Ok(Self::with(spec, def, Type::Fn(typ), around, ActivationCharge::born()))
    }
}

impl Lambda {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let id = LambdaId::decode(buf)?;
        let typ = Type::decode(buf)?;
        let def = ctx.lambda_defs.get(&id).ok_or(PackError::InvalidFormat)?.clone();
        Ok(Self::with(spec, def, typ, Level::TOP, ActivationCharge::none()))
    }

    fn with(
        spec: impl Into<image::LazySpec>,
        def: Value,
        typ: Type,
        around: Level,
        charged: ActivationCharge,
    ) -> Node {
        Node::new(Self {
            spec: spec.into(),
            def: def.clone(),
            typ,
            binding: LambdaBinding::Unnamed,
            eta: false,
            around,
            resident: TagValue::stale(def),
            charged,
        })
    }

    /// A literal an instance compiles with no row of its definition's
    /// check (a builtin, an id two nodes share) is checked as a program's
    /// are, in a check of its own.
    fn check_alone(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let mut check = bounds::Check::begin_elaboration();
        let zmark = check.began().then(|| crate::ZonkMark::begin(ctx));
        let res = Update::typecheck0(self, ctx).and_then(|()| check.end(&ctx.env));
        match res {
            Ok(()) => {
                if let Some(zmark) = zmark {
                    let mut memo = crate::typ::ZonkMemo::input_end();
                    self.zonk_types(&mut memo);
                    zmark.zonk(ctx, &mut memo);
                }
                Ok(())
            }
            Err(e) => {
                bounds::freeze_err(&e);
                if let Some(zmark) = zmark {
                    zmark.discard(ctx);
                }
                Err(e)
            }
        }
    }
}

impl Update for Lambda {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Lambda, buf);
        self.spec.encode(buf)?;
        self.lambda_id().ok_or(PackError::InvalidFormat)?.encode(buf)?;
        self.typ.encode(buf)
    }

    /// A lambda literal is a constant.
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if let Some(def) = self.def.downcast_ref::<LambdaDef>() {
            def.pin_captures(ctx.control.lives());
        }
        produce_constant(ctx.event, &mut self.resident, || self.def.clone())
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn try_spec(&self) -> std::result::Result<&Expr, netidx_core::pack::PackError> {
        self.spec.try_get_arc().map(|e| &**e)
    }

    fn spec_id_if_loaded(&self) -> Option<ExprId> {
        self.spec.id_if_loaded()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charged.release(&ctx.control);
        if let Some(def) = self.def.downcast_ref::<LambdaDef>() {
            let share = def.shared.get();
            let (held, nested) = {
                let shared = share.lock();
                (shared.held.as_ref().is_some_and(|h| h.id == def.id), shared.nested)
            };
            if !held {
                ctx.lambda_defs.remove(&def.id);
                ctx.control.note_dead_lambda(def.id);
            }
            let mut released: SmallVec<[LambdaId; 4]> = SmallVec::new();
            if !nested {
                let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
                BodyShared::release_held(share, &mut seen, &mut |id| {
                    ctx.lambda_defs.remove(&id);
                    ctx.control.note_dead_lambda(id);
                    released.push(id);
                });
            }
            {
                let mut pending = ctx.def_assertions.lock();
                pending.remove_for_lambda(def.id);
                for &id in released.iter() {
                    pending.remove_for_lambda(id);
                }
            }
            ctx.fusion.forget_def(def.id);
            if def.captures.get().is_none() {
                ctx.open_uses.lock().remove(&def.id);
            }
            for id in released {
                ctx.fusion.forget_def(id);
            }
        }
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        if let Some(def) = self.def.downcast_ref::<LambdaDef>() {
            def.zonk(memo);
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.typecheck0_inner(ctx)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        let def = self
            .def
            .downcast_ref::<LambdaDef>()
            .ok_or_else(|| anyhow!("failed to unwrap lambda"))?;
        let tables = match def.is_builtin() {
            false => types.lambda(self.spec.id),
            true => None,
        };
        let Some(mut tables) = tables else { return self.check_alone(ctx) };
        let level = def.level;
        let row = {
            let _at = AtLevel::enter(level);
            types.typ(self.spec.id)
        };
        let Some(row) = row else {
            elab_audit::fallback(&self.spec);
            return self.check_alone(ctx);
        };
        // a definition a check by bounds made generic is that scheme, as
        // the instance holds it
        if bounds::scheme(&row) {
            if let Type::Fn(row_ft) = &row {
                let mut ft = (**row_ft).clone();
                ft.lambda_ids = def.sig().lambda_ids.clone();
                let sealed_ft = TypArc::new(ft);
                def.set_sealed_typ(sealed_ft.clone());
                self.typ = Type::Fn(sealed_ft);
            } else {
                let Some(applied) = self.typ.apply_row(&row) else {
                    bailat!(self.spec, "BUG: a lambda's signature took no row")
                };
                self.typ = applied;
            }
        } else {
            let Some(applied) = self.typ.apply_row(&row) else {
                bailat!(self.spec, "BUG: a lambda's signature took no row")
            };
            self.typ = applied;
            if self.binding == LambdaBinding::Named {
                if let Type::Fn(ref ft) = self.typ {
                    ft.generalize(def.level.depth());
                }
                let mut sealed = crate::typ::SchemeGraph::seal_closing(
                    &self.typ,
                    Some(def.level.depth().saturating_sub(1)),
                );
                if let Type::Fn(ref ft) = sealed.typ
                    && (!sealed.map.is_empty() || !sealed.graphs.is_empty())
                {
                    tables.seal(&sealed.map, &mut sealed.graphs);
                    def.set_sealed_typ(ft.clone());
                    self.typ = sealed.typ;
                } else if let Type::Fn(ref ft) = self.typ {
                    def.set_sealed_typ(ft.clone());
                }
            } else {
                self.typ.claim_free(current_level());
                if let Type::Fn(ref ft) = self.typ {
                    def.set_sealed_typ(ft.clone());
                }
            }
        }
        let own = SmallVec::from_slice(&tables.table.calls_own);
        let mut facts = tables.table.facts;
        let mut captured = SmallVec::new();
        for k in tables.table.calls_captured.iter() {
            match ctx.instance_fn_params.get(k) {
                Some(id) => captured.push(*id),
                None => facts = facts.join(LambdaFacts::ASYNC),
            }
        }
        *def.param_calls.lock() = ParamCalls { own, captured };
        def.join_facts(facts);
        def.table.set(tables);
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Lambda(self)
    }
}

/// `GRAPHIX_ELAB_AUDIT`: reports every error an instance's check raises
/// outside a definition gate, once, at the innermost instance that
/// raised it. The definition and call-site checks are meant to leave
/// elaboration nothing to refuse.
pub(crate) mod elab_audit {
    use crate::{dbgenv, expr::Expr};
    use anyhow::Result;
    use std::cell::Cell;

    thread_local! {
        static REPORTED: Cell<bool> = const { Cell::new(false) };
    }

    pub(crate) fn enter() {
        if dbgenv::graphix_elab_audit() {
            REPORTED.set(false)
        }
    }

    pub(crate) fn leave<T>(gate_depth: usize, kind: &str, spec: &Expr, res: &Result<T>) {
        if let Err(e) = res
            && dbgenv::graphix_elab_audit()
            && gate_depth == 0
            && !REPORTED.replace(true)
        {
            report(kind, spec, format_args!("{e:#}"))
        }
    }

    /// A node its definition's table has no row for (its id is shared,
    /// a default compiled at two sites) is checked in full.
    pub(crate) fn fallback(spec: &Expr) {
        if dbgenv::graphix_elab_audit() {
            report("fallback", spec, format_args!("no check-table row: checked in full"))
        }
    }

    pub(crate) fn report(kind: &str, spec: &Expr, what: std::fmt::Arguments) {
        let text = spec.to_string().replace('\n', " ");
        let text = text.get(..160).unwrap_or(&text);
        eprintln!(
            "ELAB-AUDIT {kind} at {:?}:{} `{text}`: {what}",
            spec.ori.source, spec.pos
        );
        if std::env::var_os("GRAPHIX_ELAB_AUDIT").is_some_and(|v| v == "bt") {
            eprintln!("{}", std::backtrace::Backtrace::force_capture());
        }
    }
}
