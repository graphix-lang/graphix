mod sig;
#[cfg(test)]
mod test;
mod uses;

pub use sig::check_script_sig;
pub(crate) use sig::{drain_sig_uses_in, format_sealed_sink};
pub(crate) use uses::{
    compile_use, declared_modules, declares_module, install_uses, settle_list_imports,
    sig_uses,
};

use sig::{
    Proxy, SigDecls, bind_sig, check_sig, check_sig_decls, check_val_variables,
    export_sig, interface_env, join_implemented_vals, propagate_static_fns,
    seed_module_body_refs, shadowed_declared_val_note, sig_binds,
};
use uses::bare_package_use;

use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Node, Notify, Refs, Saved, Scope, StaticCallees,
    Tag, TagValue, TypArc, TypSlice, Update, View,
    compiler::compile,
    env::{ImplDef, Lexical, LoadToken, Map, TraitDef},
    errf,
    expr::{
        At, BindSig, ErrorSite, Expr, ExprId, ExprKind, ModPath, Origin, ParserContext,
        Sig, SigItem, SigKind, Source, Told, TraitExpr, TraitMethod, WrittenAt,
        add_interface_modules, declared::declare_vals, parser,
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    node::{self, Runs, traits},
    profile::{self, Phase},
    shared_map::SharedMap,
    typ::{
        CoreTrait, Type, bounds,
        tvar::{CellScope, ForeignWrite},
    },
    wrap,
};
use anyhow::{Context, Result, anyhow};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use std::{
    fmt::Write,
    mem,
    sync::{LazyLock, atomic::Ordering},
};
use triomphe::Arc;

static ERR_TAG: ArcStr = literal!("DynamicLoadError");
/// A dynamic module's value: `null` once its text loaded, else the
/// load's error.
static DYNAMIC_TYP: LazyLock<Type> = LazyLock::new(|| {
    let t = TypSlice::from_iter([Type::Primitive(Typ::String.into())]);
    let err =
        Type::Error(TypArc::new(Type::Variant(ERR_TAG.clone(), t, WrittenAt::NOWHERE)));
    Type::Set(TypSlice::from_iter([err, Type::Primitive(Typ::Null.into())]))
});

/// Where a module's body comes from.
#[derive(Debug)]
enum Body {
    /// Compiled with the program, in its own detached cell scope: the cells it
    /// creates belong to that scope, and its check writes no enclosing cells.
    Static { scope: Option<CellScope> },
    /// Loaded at run time from the text `source` produces. The program's
    /// check of the signature and each load's run in `sig_env`: a dynamic
    /// module not exported from its parent would otherwise lose its bound
    /// signature. `sig_traits` holds the pre-compiled default method bodies of
    /// any traits declared in `sig`, compiled and checked once in `sig_env`.
    Dynamic {
        source: Node,
        sig_env: Lexical,
        sig_traits: Box<[Node]>,
        /// Host-side import tables owned by `sig` itself and by `sig_traits`
        /// default method bodies; kept across guest loads/reloads so guest
        /// `ScopeNames` never leak into `ctx.env.names` and `sig` trait
        /// default block `use`s are never wiped.
        sig_names: Map<ModPath, crate::env::ScopeNames>,
        reload_var: BindId,
    },
}

impl Body {
    fn dynamic(
        source: Node,
        sig_env: Lexical,
        sig_traits: Box<[Node]>,
        sig_names: Map<ModPath, crate::env::ScopeNames>,
    ) -> Self {
        Body::Dynamic {
            source,
            sig_env,
            sig_traits,
            sig_names,
            reload_var: BindId::new(),
        }
    }
}

/// Copy `sig` with every trait default body removed so splicing a dynamic
/// module's interface into loaded guest text re-declares dispatchers without
/// re-compiling default bodies that were already compiled in the `sig`'s env.
fn sig_without_trait_defaults(sig: &Sig) -> Sig {
    let items = sig
        .items
        .iter()
        .map(|si| match &si.kind {
            SigKind::Trait(t) if t.methods.iter().any(|m| m.default.is_some()) => {
                let methods = Arc::from_iter(
                    t.methods.iter().map(|m| TraitMethod { default: None, ..m.clone() }),
                );
                SigItem {
                    kind: SigKind::Trait(Arc::new(TraitExpr {
                        methods,
                        ..(**t).clone()
                    })),
                    ..si.clone()
                }
            }
            _ => si.clone(),
        })
        .collect();
    Sig { items, ..sig.clone() }
}

/// Check-time metadata recorded by `declare_vals` on a module's body and
/// consumed when `Module::check_body` runs (or discarded on `typecheck1`).
#[derive(Debug)]
struct DeclaredCheck {
    returns: LPooled<Vec<ExprId>>,
    vals: LPooled<Vec<(ExprId, ArcStr, Type)>>,
}

#[derive(Debug)]
pub struct Module {
    spec: image::LazySpec,
    flags: BitFlags<CFlag>,
    body: Body,
    loaded: LoadedBody,
    /// What `loaded.env` was before any body compiled: the names the module
    /// statement made. A load compiles into a copy of it, so the body it
    /// replaces keeps the names it declared until it is gone.
    base: Lexical,
    /// The signature's bindings at the module's scope, which the check
    /// pairs with the body's: the env a statement checks under may not
    /// hold them (a lambda instance's holds only the binds from before
    /// its body).
    sig_binds: Map<CompactString, BindId>,
    sig_decls: SigDecls,
    sig: Sig,
    pub(crate) scope: Scope,
    top_id: ExprId,
    resident: TagValue,
    /// A `let` among the statements re-raised at a wake in the last update
    /// that walked them, and the block around the module has not taken
    /// that back yet (`Block::reraised`).
    reraised: bool,
    /// The lets of the block around the module, which it marks when it
    /// notes a re-raise.
    pub(crate) around: Option<node::Lets>,
    /// Val-supplied annotations collected during `compile_inner` and
    /// scoped onto `CompileCtx` for `check_body` alone.
    declared: Option<Box<DeclaredCheck>>,
    /// Whether this module slept since its last update, so non-private
    /// trait-default proxies refresh stale values quietly on wake.
    slept: super::WakeBit,
}

/// A module's compiled body: held directly by `Module`, swapped out while
/// its replacement compiles, put back if the new source does not check,
/// and retired when it does.
#[derive(Debug)]
struct LoadedBody {
    env: Lexical,
    nodes: Box<[Node]>,
    /// The `let`s and modules among the statements (`Block::lets`).
    lets: Option<node::Lets>,
    /// catch-statement indices in `nodes` (see `Block::catches`).
    catches: Box<[usize]>,
    proxy: Vec<Proxy>,
    /// The statements as runs for forking, as a block's are.
    runs: Runs,
}

impl LoadedBody {
    fn empty(env: Lexical) -> Self {
        Self {
            env,
            nodes: Box::new([]),
            lets: None,
            catches: Box::new([]),
            proxy: Vec::new(),
            runs: Runs::default(),
        }
    }
}

/// The load of the module's source that `env` is the view of: none where
/// it is still `base`, whose load is the one around the module.
fn own_load<'a>(base: &Lexical, env: &'a Lexical) -> Option<&'a Arc<LoadToken>> {
    let around = base.load.own.as_ref();
    env.load.own.as_ref().filter(|b| around.is_none_or(|a| !Arc::ptr_eq(a, b)))
}

/// Why a compiled module body is being retired.
#[derive(Clone, Copy)]
enum Retire {
    /// A successful reload replaced the body.
    Reload,
    /// The module itself is being deleted.
    Delete,
    /// Rolling back a failed compile of a replacement body that never ran.
    Rollback,
}

impl Module {
    #[allow(clippy::too_many_arguments)]
    fn with(
        spec: impl Into<image::LazySpec>,
        flags: BitFlags<CFlag>,
        body: Body,
        mut loaded: LoadedBody,
        sig_binds: Map<CompactString, BindId>,
        sig_decls: SigDecls,
        sig: Sig,
        scope: Scope,
        top_id: ExprId,
    ) -> Self {
        let base = loaded.env.clone();
        loaded.lets = node::Lets::wire(&mut loaded.nodes);
        Self {
            spec: spec.into(),
            flags,
            body,
            loaded,
            base,
            sig_binds,
            sig_decls,
            sig,
            scope,
            top_id,
            resident: TagValue::phantom(),
            reraised: false,
            around: None,
            declared: None,
            slept: super::WakeBit::default(),
        }
    }

    pub(crate) fn nodes(&self) -> &[Node] {
        &self.loaded.nodes
    }

    pub(crate) fn catches(&self) -> &[usize] {
        &self.loaded.catches
    }

    pub(crate) fn runs(&self) -> &Runs {
        &self.loaded.runs
    }

    pub(crate) fn reraised(&self) -> bool {
        self.reraised
    }

    /// Take back what a wake re-raised to the `let`s among the statements
    /// (`node::take_back_reraised`).
    pub(crate) fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_>) {
        self.reraised = false;
        let LoadedBody { lets: Some(lets), nodes, .. } = &mut self.loaded else { return };
        lets.iter().for_each(|i| node::take_back_reraised(&mut nodes[i], ctx))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let flags = image::flags_decode(buf)?;
        let mut body = match u8::decode(buf)? {
            0 => Body::Static { scope: None },
            1 => Body::dynamic(
                decode_node(ctx, buf)?,
                image::lexical_decode(buf)?,
                decode_nodes(ctx, buf)?.into_boxed_slice(),
                Map::new(),
            ),
            _ => return Err(PackError::UnknownTag),
        };
        let env = image::lexical_decode(buf)?;
        let sig_binds = SharedMap::decode(buf)?.0;
        let sig_decls = SigDecls {
            traits: Vec::<Arc<TraitDef>>::decode(buf)?,
            impls: Vec::<Arc<ImplDef>>::decode(buf)?,
        };
        let sig = Sig::decode(buf)?;
        let scope = image::scope_decode(buf)?;
        if let Body::Dynamic { sig_names, .. } = &mut body {
            *sig_names = ctx.env.existing_names_under(&scope.lexical);
        }
        let proxy = Vec::<Proxy>::decode(buf)?;
        let nodes = decode_nodes(ctx, buf)?.into_boxed_slice();
        let catches = super::decode_catches(buf, nodes.len())?;
        let runs = Runs::image_decode(buf, nodes.len())?;
        let top_id = ExprId::decode(buf)?;
        // the registrations check_sig made
        for p in proxy.iter() {
            ctx.record_ref(p.inner, top_id);
            ctx.record_ref(p.outer, top_id);
            p.record_join(ctx);
        }
        let loaded = LoadedBody { env, nodes, lets: None, catches, proxy, runs };
        Ok(Node::new(Self::with(
            spec, flags, body, loaded, sig_binds, sig_decls, sig, scope, top_id,
        )))
    }

    pub(super) fn compile_dynamic(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        enclosing: &Scope,
        scope: &Scope,
        sig: Sig,
        source: Arc<Expr>,
        top_id: ExprId,
    ) -> Result<Node> {
        if let Some(si) =
            sig.items.iter().find(|si| matches!(si.kind, SigKind::Module(_)))
        {
            return Err(anyhow!(
                "a dynamic module has no sub-modules, so its sig cannot declare `{si}`"
            )
            .context(ParserContext { ori: si.ori.clone(), pos: si.pos }));
        }
        // the source expression compiles in the enclosing scope; only
        // the loaded text compiles under the module's own scope
        let source = compile(ctx, flags, (*source).clone(), enclosing, top_id)?;
        ctx.env.open_module_names(&scope.lexical);
        ctx.env.declare_module_site(&scope.lexical, &spec.ori, spec.pos);
        let outside = ctx.env.clone();
        let sig_decls =
            bind_sig(ctx, &scope, &sig, &[]).context("binding module signature")?;
        // the body sees what the sig imports and nothing else, so an import
        // is a grant: it must name something here, and is never unused
        if let Some(names) = ctx.env.names.get(&scope.lexical) {
            for (key, e) in names.imports.iter() {
                if !ctx.env.import_target_declared(e) {
                    return Err(anyhow!(
                        "the sig imports `{key}`, which nothing above this module \
                         declares: a dynamic module's body sees only what its sig imports"
                    )
                    .context(ParserContext { ori: e.ori.clone(), pos: e.pos }));
                }
                e.used.store(true, Ordering::Relaxed)
            }
        }
        let mut sig_traits: LPooled<Vec<Node>> = LPooled::take();
        for si in sig.items.iter() {
            if let SigKind::Trait(t) = &si.kind
                && t.methods.iter().any(|m| m.default.is_some())
                && let Some(def) =
                    sig_decls.traits.iter().find(|d| d.name == t.name.name).cloned()
            {
                let mut tspec = Expr::new(ExprKind::Trait(t.clone()), si.pos);
                tspec.ori = si.ori.clone();
                sig_traits.push(traits::Trait::compile_sig_defaults(
                    ctx,
                    flags,
                    Arc::new(tspec),
                    scope,
                    t,
                    def,
                    top_id,
                )?);
            }
        }
        let installed = ctx.env.names.get(&scope.lexical);
        let packages = sig
            .items
            .iter()
            .filter_map(|si| match &si.kind {
                SigKind::Use { names, .. } => Some(names.iter()),
                _ => None,
            })
            .flatten()
            .filter_map(|u| {
                let pkg = bare_package_use(&ctx.env, u)?;
                (!installed.is_some_and(|sn| sn.imports.contains_key(pkg)))
                    .then(|| ModPath::from([pkg]))
            });
        let mut env = outside.imported_view(
            &scope.lexical,
            ctx.env.names.get(&scope.lexical),
            packages,
        );
        env.lexical.modules.insert_cow(scope.lexical.clone());
        // the interface grants the traits it declares impls of, wherever
        // the imports leave them
        for si in sig.items.iter() {
            if let SigKind::Impl(im) = &si.kind
                && let Some(tid) = ctx.env.lookup_trait(&scope.lexical, &im.trait_name)?
            {
                env.grant_trait(tid)
            }
        }
        let sig_names = ctx.env.existing_names_under(&scope.lexical);
        let body = Body::dynamic(
            source,
            ctx.env.lexical(),
            sig_traits.drain(..).collect::<Vec<_>>().into_boxed_slice(),
            sig_names,
        );
        Ok(Node::new(Self::with(
            spec,
            flags,
            body,
            LoadedBody::empty(env.lexical()),
            sig_binds(&ctx.env, scope),
            sig_decls,
            sig,
            scope.clone(),
            top_id,
        )))
    }

    pub(super) fn compile_static(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        sig: Sig,
        exprs: Arc<[Expr]>,
        top_id: ExprId,
    ) -> Result<Node> {
        let mut env = ctx.env.lexical();
        // the module's own path must be visible from inside it
        env.modules.insert_cow(scope.lexical.clone());
        let sig_decls = bind_sig(ctx, &scope, &sig, &exprs).with_context(|| {
            format_compact!("binding signature for module {}", scope.lexical)
        })?;
        let mut t = Self::with(
            spec,
            flags,
            Body::Static { scope: None },
            LoadedBody::empty(env),
            sig_binds(&ctx.env, scope),
            sig_decls,
            sig,
            scope.clone(),
            top_id,
        );
        let _module = profile::module(&scope.lexical);
        let (compiled, mod_scope) = bounds::detached(|| {
            t.compile_inner(ctx, &exprs)
                .with_context(|| format_compact!("compiling module {}", scope.lexical))
                .inspect_err(bounds::freeze_err)
        });
        compiled?;
        if let Body::Static { scope: slot } = &mut t.body {
            *slot = Some(mod_scope);
        }
        Ok(Node::new(t))
    }

    /// Compile loaded text as the module's body, with the end of a
    /// program statement's checks: a deferred import must name something,
    /// analysis checks the definition assertions it reaches, and when
    /// fusion is on the loaded statements are fused and their registry
    /// attributes (`#[native]`) verified. A failure leaves nothing it
    /// registered. `replaced` is the body this load takes the name of:
    /// it gives back what it registered in the global registries first,
    /// so the new source registers as the first load did, and `saved`
    /// puts those registrations back when the new source does not check.
    fn compile_source(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        text: ArcStr,
        replaced: &mut LoadedBody,
    ) -> Result<()> {
        let load = ctx.env.block_types.next_load();
        let ori = Arc::new(Origin::new(None, Source::Unspecified, text).loaded(load));
        let spliced_sig = sig_without_trait_defaults(&self.sig);
        let exprs = add_interface_modules(parser::parse((*ori).clone())?, &spliced_sig);
        // saved before the scrub, so a failure puts back the imports the
        // body that keeps running registered
        let saved = Saved::take(ctx);
        let LoadedBody { env, nodes, proxy, .. } = replaced;
        ctx.with_restored_mut(env, |ctx| {
            nodes.iter_mut().for_each(|n| n.unregister(ctx))
        });
        let vars = proxy.iter().filter(|p| p.private_inner).map(|p| p.inner).collect();
        let _aside = StaticCallees::set_aside(&ctx.static_callees, vars);
        // `names` is a global registry: a recompile must scrub the
        // previous source's imports or they accumulate

        ctx.env.clear_names_under(&self.scope.lexical, self.loaded.env.input.as_ref());
        if let Body::Dynamic { sig_names, .. } = &self.body {
            for (s, sn) in sig_names.iter() {
                if s != &self.scope.lexical {
                    ctx.env.names.insert(s.clone(), sn.clone());
                }
            }
        }
        let env = self.loaded.env.clone();
        let interface = self.sig.items.iter().filter_map(|si| match &si.kind {
            SigKind::TypeDef(td) => Some(td.name.name.clone()),
            _ => None,
        });
        let key = ctx.with_restored(env.clone(), |ctx| {
            ctx.env.load_key(&self.scope.lexical, &self.spec.ori, self.spec.pos)
        });
        let (sig_env, reload_var) = match &self.body {
            Body::Static { .. } => unreachable!("compile_source on a static module"),
            Body::Dynamic { sig_env, reload_var, .. } => {
                (Some(sig_env.clone()), *reload_var)
            }
        };
        let load = LoadToken::new(
            env.load.own.clone(),
            self.scope.lexical.clone(),
            key,
            interface,
            reload_var,
        );
        self.loaded.env.load = env.load.with_own(load.clone());
        let pending = mem::take(&mut ctx.pending_imports);
        let names = mem::take(&mut ctx.pending_names);
        let census = mem::take(ctx.attr_census.get_mut());
        let dispatched = mem::take(ctx.attr_dispatched.get_mut());
        let absorbed = mem::take(ctx.attr_absorbed.get_mut());
        // the body is an input of its own, after the program that loads it
        let _bounds = bounds::Check::begin();
        let input = crate::Input::enter();
        let since = BindId::new();
        let since_lambda = crate::LambdaId::new();
        let res = self
            .compile_inner(ctx, &exprs)
            .and_then(|()| {
                crate::check_pending_imports(ctx)?;
                for n in self.loaded.nodes.iter() {
                    crate::check_attribute_targets(n, ctx)?;
                }
                super::coretraits::check_core_impl_captures(
                    &self.loaded.nodes,
                    self.flags,
                    !nodes.is_empty(),
                    ctx,
                )?;
                let mut loops: LPooled<Vec<crate::analysis::TailLoops>> = LPooled::take();
                for n in self.loaded.nodes.iter() {
                    loops.push(crate::analysis::analyze(n, ctx)?);
                }
                if crate::fusion_on(self.flags) {
                    if ctx.fusion.available() {
                        let top_id = self.top_id;
                        crate::fusion::in_runtime_emission(ctx, top_id, |ctx| {
                            ctx.with_restored_mut(&mut self.loaded.env, |ctx| {
                                for n in self.loaded.nodes.iter_mut() {
                                    crate::fusion::fuse(n, ctx)?;
                                }
                                Ok(())
                            })
                        })?;
                        for (due, n) in loops.drain(..).zip(self.loaded.nodes.iter()) {
                            crate::analysis::check_tail_loops(due, n)?;
                        }
                    }
                    crate::check_attribute_census(ctx)?;
                }
                Ok(())
            })
            .and_then(|()| input.end(ctx, None));
        if res.is_ok() {
            let mut memo = crate::typ::ZonkMemo::input_end();
            for n in self.loaded.nodes.iter_mut() {
                n.zonk(&mut memo);
            }
            crate::zonk_ctx(ctx, since, since_lambda, &mut memo);
        }
        *ctx.attr_census.get_mut() = census;
        *ctx.attr_dispatched.get_mut() = dispatched;
        *ctx.attr_absorbed.get_mut() = absorbed;
        ctx.pending_imports = pending;
        ctx.pending_names = names;
        if let Err(e) = &res {
            bounds::freeze_err(e);
            saved.rollback(ctx, |ctx| {
                // before `drop_deferred`: a reference the body took under the
                // module's statement cancels while it is still pending
                let failed = self.set_aside();
                self.retire(ctx, failed, Retire::Rollback);
                ctx.drop_deferred();
                self.loaded.env = env;
                if let (Body::Dynamic { sig_env, .. }, Some(saved_sig)) =
                    (&mut self.body, sig_env)
                {
                    *sig_env = saved_sig;
                }
            });
        } else {
            load.keep_names(ctx.env.names_under(&self.scope.lexical));
            ctx.env.clear_names_under(&self.scope.lexical, None);
            if let Body::Dynamic { sig_names, .. } = &self.body {
                ctx.env.restore_names(sig_names);
            }
        }
        res
    }

    /// Compile the body. A static body is checked with its module
    /// statement (`typecheck0`), a loaded one here.
    fn compile_inner(&mut self, ctx: &mut CompileCtx, exprs: &[Expr]) -> Result<()> {
        let allow_builtins = matches!(self.body, Body::Static { .. });
        let mut filled: LPooled<Vec<ExprId>> = LPooled::take();
        let mut vals: LPooled<Vec<(ExprId, ArcStr, Type)>> = LPooled::take();
        let declared = declare_vals(
            &self.sig,
            exprs,
            Some(&ctx.env),
            allow_builtins,
            |t| matches!(t, Type::Ref(tr) if ctx.env.trait_of_ref(tr).is_some()),
            |name, parsed| {
                let t = match self
                    .sig_binds
                    .get(name)
                    .and_then(|id| ctx.env.by_id.get(id))
                {
                    Some(b) => b.typ.clone(),
                    None => crate::typ::SchemeGraph::seal_declared(
                        &parsed
                            .scope_refs_named(&self.scope.lexical, &mut LPooled::take())
                            .rewrite_declared_args(&ctx.env)?,
                    ),
                };
                if allow_builtins {
                    t.seed_refs(&ctx.env);
                }
                Ok(t)
            },
            |bind_id, name, typ, ret_id| {
                vals.push((bind_id, name.clone(), typ.clone()));
                if let Some(id) = ret_id {
                    filled.push(id);
                }
            },
        )?;
        self.declared = (!filled.is_empty() || !vals.is_empty())
            .then(|| Box::new(DeclaredCheck { returns: filled, vals }));
        let exprs = declared.as_deref().map_or(exprs, |d| &d[..]);
        let flags = match self.body {
            Body::Static { .. } => self.flags,
            Body::Dynamic { .. } => self.flags | CFlag::NoBuiltins,
        };
        let dynamic = matches!(self.body, Body::Dynamic { .. });
        let since = dynamic.then(BindId::new);
        let since_lambda = dynamic.then(crate::LambdaId::new);
        // a loaded body is checked as an input is, from its compile on
        let check = dynamic.then(bounds::Check::begin);
        let scope = self.scope.in_view(&self.loaded.env);
        let compiled = ctx.with_restored_mut(&mut self.loaded.env, |ctx| {
            if dynamic {
                ctx.env.declare_module_site(
                    &self.scope.lexical,
                    &self.spec.ori,
                    self.spec.pos,
                );
            }
            crate::node::compile_block_children(
                ctx,
                flags,
                &scope,
                self.top_id,
                true,
                exprs.iter(),
            )
        });
        let (nodes, catches) = match compiled {
            Ok(pair) => pair,
            Err(e) => {
                self.declared = None;
                return Err(e);
            }
        };
        (self.loaded.nodes, self.loaded.catches) = (nodes, catches);
        self.loaded.lets = node::Lets::wire(&mut self.loaded.nodes);
        self.loaded.runs = Runs::default();
        if let Some(mut check) = check {
            self.check_body(ctx)
                .and_then(|()| {
                    ctx.with_restored_mut(&mut self.loaded.env, |ctx| {
                        match check.began() {
                            true => check.end(&ctx.env),
                            false => {
                                bounds::end(&ctx.env).inspect_err(bounds::freeze_err)
                            }
                        }
                    })
                })
                // CR claude for claude: [bug/medium] This runs after
                // `with_restored_mut` has put the loader's env back, so a type name or
                // trait bound the body's own check never expanded is looked up in the
                // host program instead of the body's view. A body whose sig imports
                // nothing loads with `let f = |x: Array<super::Secret>| 1`, `'a:
                // super::Peek |x: 'a| 1`, `type T = super::Secret`, or core's `Result`
                // without `use core;`. `|x: super::Secret| 1` is refused, so is the
                // bounded function once the body calls it, and so is a name the host
                // lacks: a guest can test which names its host declares. No value
                // crosses, but design/module_system.md says a body that reaches past
                // its view fails at the load. Judge the body's names under
                // `self.loaded.env`. `check_pending_imports` in `compile_source` needs
                // the same: an unused `use super::secret` loads. Moving the call into
                // the closure is not enough by itself. The sig's own types and traits
                // are spliced into the body and may name a host type by its path
                // without importing it, so `sig { type B = {p: super::Plain}; val v:
                // i64 }` loads today only through this host lookup. Resolve the spliced
                // declarations' names in `sig_env` first. That also fixes `sig { type B
                // = {p: super::Plain}; val f: fn(x: B) -> i64 }` with the body `let f =
                // |x: B| x.p.a`, refused today with "undefined type super::Plain". Pin
                // both sides. probe:
                // design/review-2026-12-26/repro/x-dyn-modules-unimported-type-loads.gx
                // (x-dyn-modules-01)
                .and_then(|()| crate::check_pending_names(ctx, &self.loaded.nodes))
                .map_err(|e| crate::resite_pending_name(ctx, e))?;
            {
                let mut memo = crate::typ::ZonkMemo::input_end();
                for n in self.loaded.nodes.iter_mut() {
                    n.zonk(&mut memo);
                }
                if let (Some(since), Some(since_lambda)) = (since, since_lambda) {
                    crate::zonk_ctx(ctx, since, since_lambda, &mut memo);
                }
            }
            self.proxy_lambda_defs(ctx);
            self.typecheck1_nodes(ctx)?;
            {
                let mut memo = crate::typ::ZonkMemo::input_end();
                for n in self.loaded.nodes.iter_mut() {
                    n.zonk(&mut memo);
                }
                if let (Some(since), Some(since_lambda)) = (since, since_lambda) {
                    crate::zonk_ctx(ctx, since, since_lambda, &mut memo);
                }
            }
        }
        if matches!(self.body, Body::Static { .. }) {
            propagate_static_fns(&mut ctx.env, &self.sig_binds, &self.loaded.nodes);
        }
        export_sig(&mut ctx.env, &self.loaded.env, &self.scope, &self.sig);
        Ok(())
    }
}

impl Module {
    /// Check the body's statements under the module's env, then the body
    /// against the signature.
    fn check_body(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let _profile = profile::phase(Phase::ModuleCheck);
        let Self {
            loaded: LoadedBody { env, nodes, catches, proxy, .. },
            body,
            top_id,
            scope,
            sig,
            sig_binds,
            sig_decls,
            declared,
            ..
        } = self;
        let check_env = match body {
            Body::Static { .. } => interface_env(&ctx.env, &scope.lexical, sig)?,
            Body::Dynamic { sig_env, .. } => {
                let mut e = ctx.env.clone();
                e.lexical = sig_env.clone();
                interface_env(&e, &scope.lexical, sig)?
            }
        };
        if matches!(body, Body::Static { .. }) {
            check_val_variables(&check_env, sig, sig_binds)?;
        }
        join_implemented_vals(ctx, sig_binds, nodes);
        let saved_returns = mem::take(&mut ctx.declared_returns);
        let saved_vals = mem::take(&mut ctx.declared_vals);
        if let Some(mut d) = declared.take() {
            ctx.declared_returns.extend(d.returns.drain(..));
            ctx.declared_vals.extend(d.vals.drain(..).map(|(id, n, t)| (id, (n, t))));
        }
        let _beside_aliases = (!ctx.env.hidden_impls.is_empty())
            .then(|| super::bind::beside_alias_scope(&ctx.env.hidden_impls));
        let checked = ctx.with_restored_mut(env, |ctx| -> Result<()> {
            if let Err(e) = super::typecheck0_statements(ctx, nodes, catches, false) {
                return Err(
                    match shadowed_declared_val_note(&ctx.env, &ctx.declared_vals, &e) {
                        Some(note) => Told::over(e, &note),
                        None => e,
                    },
                );
            }
            // the interface is checked outside the body's env, where a
            // type the body declares has no name: fill each closed name and
            // each body-private generic name before leaving the body's env
            seed_module_body_refs(&ctx.env, &check_env, sig_binds, nodes);
            Ok(())
        });
        ctx.declared_returns = saved_returns;
        ctx.declared_vals = saved_vals;
        checked?;
        let mut body_env = ctx.env.clone();
        body_env.lexical = env.clone();
        match body {
            Body::Static { .. } => check_sig(
                ctx,
                *top_id,
                proxy,
                scope,
                sig,
                sig_binds,
                &sig_decls.impls,
                &body_env,
                nodes,
            ),
            Body::Dynamic { sig_env, .. } => ctx.with_restored_mut(sig_env, |ctx| {
                check_sig(
                    ctx,
                    *top_id,
                    proxy,
                    scope,
                    sig,
                    sig_binds,
                    &sig_decls.impls,
                    &body_env,
                    nodes,
                )
            }),
        }
    }

    /// Whether this module has a static body.
    pub(crate) fn is_static(&self) -> bool {
        matches!(self.body, Body::Static { .. })
    }

    /// Each signature binding outside the module, which a load
    /// publishes: a static body's are linked at its compile, a dynamic
    /// body's at each load.
    pub(crate) fn exports(&self, f: &mut dyn FnMut(BindId)) {
        let sig_env = match &self.body {
            Body::Static { .. } => {
                return self.loaded.proxy.iter().for_each(|p| f(p.outer));
            }
            Body::Dynamic { sig_env, .. } => sig_env,
        };
        let binds = |scope: &Scope| sig_env.binds.get(&scope.lexical);
        for (i, si) in self.sig.items.iter().enumerate() {
            match &si.kind {
                SigKind::Bind(BindSig { name, .. }) => {
                    binds(&self.scope)
                        .and_then(|m| m.get(name.name.as_str()))
                        .map(|id| f(*id));
                }
                SigKind::Impl(_) => binds(&self.scope.append_block("impl", i as u64))
                    .into_iter()
                    .flat_map(|m| m.iter())
                    .for_each(|(_, id)| f(*id)),
                _ => (),
            }
        }
    }

    /// Whether this dynamic module's `sig` imports a name or glob that can
    /// reach `b`.
    pub(crate) fn sig_may_import(&self, b: &crate::env::Bind) -> bool {
        let Body::Dynamic { sig_names, .. } = &self.body else {
            return false;
        };
        let in_chain = |anchor: &ModPath| {
            crate::mod_root(anchor) == crate::mod_root(&b.scope)
                && netidx_core::path::Path::is_parent(&*b.scope, &**anchor)
        };
        sig_names.into_iter().any(|(_, sn)| {
            sn.imports.into_iter().any(|(_, imp)| {
                imp.name == b.name
                    && (imp.scope == b.scope
                        || (imp.keyword_anchored && in_chain(&imp.scope)))
            }) || sn.globs.iter().any(|g| match g {
                crate::env::Glob::Module(mp) => *mp == b.scope,
                crate::env::Glob::Chain(mp) => in_chain(mp),
            })
        })
    }

    /// Map each immutable alias binding and signature `BindId` to its target's
    /// `LambdaDef` or builtin info, so cross-module calls and sibling aliases
    /// (`let g = m0::h0`) resolve statically once parallel module tasks join.
    /// Returns whether any new mapping was inserted.
    pub(crate) fn proxy_lambda_defs(&self, ctx: &mut CompileCtx) -> bool {
        // a dynamic body's outer bindings are rebound at each load, so a
        // call through one dispatches dynamically
        if let Body::Dynamic { .. } = self.body {
            return false;
        }
        fn propagate_aliases(nodes: &[Node], ctx: &mut CompileCtx, changed: &mut bool) {
            for n in nodes {
                match n.view() {
                    crate::NodeView::Bind(b) => {
                        let mut aliased = false;
                        if let Some(id) = b.pattern.single_bind_id()
                            && !ctx.var_written(id)
                            && !ctx.env.by_id.get(&id).is_some_and(|e| e.mutable)
                        {
                            let mut val = &b.node;
                            while let crate::NodeView::ExplicitParens(p) = val.view() {
                                val = &p.n;
                            }
                            if let crate::NodeView::Ref(r) = val.view() {
                                aliased = true;
                                if !ctx.var_written(r.id)
                                    && !ctx
                                        .env
                                        .by_id
                                        .get(&r.id)
                                        .is_some_and(|e| e.mutable)
                                {
                                    if !ctx.bind_to_lambda.contains_key(&id)
                                        && let Some(fv) =
                                            ctx.bind_to_lambda.get(&r.id).cloned()
                                    {
                                        ctx.bind_to_lambda.insert(id, fv);
                                        *changed = true;
                                    }
                                    if !ctx.builtin_bindings.contains_key(&id)
                                        && let Some(info) =
                                            ctx.builtin_bindings.get(&r.id).cloned()
                                    {
                                        ctx.builtin_bindings.insert(id, info);
                                        *changed = true;
                                    }
                                }
                            }
                        }
                        if !aliased {
                            propagate_aliases(
                                std::slice::from_ref(&b.node),
                                ctx,
                                changed,
                            );
                        }
                    }
                    crate::NodeView::Block(blk) => {
                        propagate_aliases(&blk.children, ctx, changed);
                    }
                    crate::NodeView::Module(m) => {
                        *changed |= m.proxy_lambda_defs(ctx);
                    }
                    _ => (),
                }
            }
        }
        let mut changed = false;
        propagate_aliases(&self.loaded.nodes, ctx, &mut changed);
        for Proxy { inner, outer, .. } in self.loaded.proxy.iter() {
            let hit = ctx.bind_to_lambda.contains_key(inner);
            if crate::dbgenv::gxdbg_resolve() {
                eprintln!("B2L-PROXY {inner:?} -> {outer:?} hit={hit}");
            }
            if !ctx.bind_to_lambda.contains_key(outer)
                && let Some(fv) = ctx.bind_to_lambda.get(inner).cloned()
            {
                ctx.bind_to_lambda.insert(*outer, fv);
                changed = true;
            }
            if !ctx.builtin_bindings.contains_key(outer)
                && let Some(info) = ctx.builtin_bindings.get(inner).cloned()
            {
                ctx.builtin_bindings.insert(*outer, info);
                changed = true;
            }
        }
        changed
    }

    /// Run the children's `typecheck1` under the module's private env,
    /// its typedefs seeded there before (the check has ended) and after
    /// (for what elaboration defined), as the root's are.
    fn typecheck1_nodes(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let Self { loaded: LoadedBody { env, nodes, catches, .. }, scope, .. } = self;
        let _module = profile::module(&scope.lexical);
        ctx.with_restored_mut(env, |ctx| {
            ctx.env.seed_typedef_refs_under(&scope.lexical);
            let r = super::typecheck1_statements(ctx, nodes, catches, false);
            ctx.env.seed_typedef_refs_under(&scope.lexical);
            let seen = &mut crate::typ::PinnedNodeSet::new();
            nodes.iter().for_each(|n| crate::seed_node_types(&ctx.env, n, seen));
            r
        })
    }

    fn clear_compiled(&mut self, ctx: &mut ExecCtx<'_>) {
        let set_aside = self.set_aside();
        self.retire(ctx, set_aside, Retire::Delete)
    }

    /// Take the compiled body out of the module and start its env again
    /// from the module statement's own: a replacement compiles into
    /// fresh names, as the first load did, while a failed compile lets
    /// the previous body be put back intact.
    fn set_aside(&mut self) -> LoadedBody {
        mem::replace(&mut self.loaded, LoadedBody::empty(self.base.clone()))
    }

    /// Put a set-aside body back where it was: the load that would
    /// replace it failed, so it runs on.
    fn put_back(&mut self, body: LoadedBody) {
        self.loaded = body;
    }

    /// Tear down a set-aside body: one a reload replaced, one deleted
    /// with its module, or a failed compile being rolled back. A dynamic
    /// load retires whole: its private abstract types and core hook sites
    /// are unregistered immediately, and `reload_var` wakes any standing
    /// call sites bound to its functions so they tear down too.
    fn retire(&self, ctx: &mut ExecCtx<'_>, body: LoadedBody, kind: Retire) {
        let LoadedBody { mut env, nodes, proxy, .. } = body;
        let dynamic = matches!(self.body, Body::Dynamic { .. });
        let load = own_load(&self.base, &env).cloned();
        let retired = load.as_ref().map(|l| l.retire());
        for Proxy { inner, outer, .. } in proxy.iter() {
            ctx.unref_var(*inner, self.top_id);
            ctx.unref_var(*outer, self.top_id);
        }
        if !dynamic && matches!(kind, Retire::Delete) {
            for p in proxy.iter().filter(|p| p.private_inner) {
                ctx.static_callees.keep(p.inner, p.outer)
            }
        }
        // the body's nodes let go of the variables their bindings are
        // while those still are
        ctx.with_restored_mut(&mut env, |ctx| {
            for mut n in nodes {
                n.delete(ctx)
            }
        });
        if let Some((own_types, own_places)) = retired {
            ctx.env.block_types.remove_module_loads(&own_places);
            if !matches!(kind, Retire::Rollback) {
                for id in &own_types {
                    ctx.env.abstract_reps.remove(id);
                }
                if !own_types.is_empty() {
                    super::coretraits::drop_sites(ctx, |_, _, id| {
                        own_types.contains(&id)
                    });
                }
            }
        }
        if let Some(load) = load
            && !matches!(kind, Retire::Rollback)
        {
            ctx.deliver(load.reload_var(), TagValue::fired(Value::Null), Notify::Roots);
        }
        for Proxy { inner, outer, private_inner } in proxy {
            if !private_inner {
                continue;
            }
            if dynamic || !matches!(kind, Retire::Delete) {
                // what the body wrote through its binding and has not
                // landed goes with it, a reference to it alive or not
                ctx.rt.forget_writes(inner);
                ctx.static_callees.unjoin(inner, outer)
            } else {
                ctx.part_deleted_pair(inner, outer)
            }
        }
        if !matches!(kind, Retire::Rollback) {
            ctx.control.note_module_retired();
        }
        ctx.sync_var_aliases()
    }

    fn sleep_nodes(&mut self, ctx: &mut ExecCtx<'_>) {
        let LoadedBody { env, nodes, .. } = &mut self.loaded;
        ctx.with_restored_mut(env, |ctx| {
            for n in nodes.iter_mut() {
                n.sleep(ctx);
            }
        });
    }
}

// CR claude for claude: [bug/medium] `Module` does not override `refs`, so a debugger's
// seek for one of its interface's vals (`Proxy::outer`) finds nothing: the
// implementation's `Bind` answers only for the inner id. `why` over anything that reads
// `m::v`, where `m` has a .gxi or is a dynamic module, stops at the interface with
// "nothing in the program's nodes binds it", while the same module without an interface
// is followed to where the nothing starts. Fix: a `refs` here that, when the walk seeks
// a proxy's outer id, seeks its inner id while it walks the statements; pin it with a
// static and a dynamic module. The seek needs no more than that: adding the outer ids
// to `Refs::bound` as well would change what wakes, callee feeds and fusion take for an
// external read, so that is a change of its own with its own pins. probe:
// design/review-2026-12-26/repro/x-node-contract-why-stops-at-interface.sh Also
// reported as (x-debugger-07) with x-debugger-why-false-leads.sh. (x-node-contract-02)
impl Update for Module {
    /// A static body's statements take their definition's types, as a
    /// block's do; its signature is checked against them again.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        // the check judged a dynamic module's signature and source: an
        // instance types the source from its rows
        match &mut self.body {
            Body::Dynamic { source, sig_env, sig_traits, .. } => {
                ctx.with_restored_mut(sig_env, |ctx| {
                    check_sig_decls(
                        &ctx.env,
                        &self.scope.lexical,
                        &self.sig,
                        &self.sig_binds,
                        &self.sig_decls.impls,
                        None,
                        &self.loaded.nodes,
                    )?;
                    for n in sig_traits.iter_mut() {
                        wrap!(n, n.typecheck0_instance(ctx, types))?;
                    }
                    Ok(())
                })
                .at(&self.spec)?;
                return wrap!(source, source.typecheck0_instance(ctx, types));
            }
            Body::Static { scope } => {
                if let Some(scope) = scope.take() {
                    bounds::attach(scope);
                }
            }
        }
        let Self {
            loaded: LoadedBody { env, nodes, catches, proxy, .. },
            top_id,
            scope,
            sig,
            sig_binds,
            sig_decls,
            ..
        } = self;
        let check_env = interface_env(&ctx.env, &scope.lexical, sig)?;
        join_implemented_vals(ctx, sig_binds, nodes);
        ctx.with_restored_mut(env, |ctx| -> Result<()> {
            super::typecheck_in_order(ctx, nodes, catches, false, |n, ctx| {
                n.typecheck0_instance(ctx, types)
            })?;
            seed_module_body_refs(&ctx.env, &check_env, sig_binds, nodes);
            Ok(())
        })
        .and_then(|()| {
            let mut body_env = ctx.env.clone();
            body_env.lexical = env.clone();
            check_sig(
                ctx,
                *top_id,
                proxy,
                scope,
                sig,
                sig_binds,
                &sig_decls.impls,
                &body_env,
                nodes,
            )
        })
        .with_context(|| format_compact!("compiling module {}", scope.lexical))?;
        self.proxy_lambda_defs(ctx);
        Ok(())
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        if let Body::Dynamic { source, sig_traits, .. } = &self.body {
            f(source);
            sig_traits.iter().for_each(&mut *f);
        }
        self.loaded.nodes.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        if let Body::Dynamic { source, sig_traits, .. } = &mut self.body {
            f(source);
            sig_traits.iter_mut().for_each(&mut *f);
        }
        self.loaded.nodes.iter_mut().for_each(f)
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // A load declares its names in `env`, which `base` no longer
        // says: an image is written before any cycle, so no body has
        // loaded and the two are one.
        if let Body::Dynamic { .. } = &self.body
            && !self.loaded.nodes.is_empty()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Module, buf);
        self.spec.encode(buf)?;
        image::flags_encode(self.flags, buf)?;
        match &self.body {
            Body::Static { .. } => 0u8.encode(buf)?,
            Body::Dynamic {
                source,
                sig_env,
                sig_traits,
                sig_names: _,
                reload_var: _,
            } => {
                1u8.encode(buf)?;
                source.image_encode(buf)?;
                image::lexical_encode(sig_env, buf)?;
                encode_nodes(sig_traits, buf)?;
            }
        }
        image::lexical_encode(&self.loaded.env, buf)?;
        SharedMap(self.sig_binds.clone()).encode(buf)?;
        self.sig_decls.traits.encode(buf)?;
        self.sig_decls.impls.encode(buf)?;
        self.sig.encode(buf)?;
        image::scope_encode(&self.scope, buf)?;
        self.loaded.proxy.encode(buf)?;
        encode_nodes(&self.loaded.nodes, buf)?;
        image::slice_encode(&self.loaded.catches, buf)?;
        self.loaded.runs.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        let mut compiled = false;
        let mut primed: LPooled<Vec<BindId>> = LPooled::take();
        let mut src_tag = Tag::FIRED;
        let mut bottom = false;
        let mut failed = None;
        let src = match &mut self.body {
            Body::Static { .. } => None,
            Body::Dynamic { source, sig_traits, .. } => {
                for n in sig_traits.iter_mut() {
                    n.update(ctx);
                }
                let tv = source.update(ctx);
                let tag = tv.tag();
                if !tag.triggers() {
                    None
                } else if tag.is_bottom() {
                    // a taint placeholder never compiles or tears down; the
                    // loaded body runs on
                    bottom = true;
                    None
                } else {
                    Some((tv.value_cloned(), tag))
                }
            }
        };
        if let Some((v, tag)) = src {
            src_tag = tag;
            // a source that is no program reports, and the last good load
            // runs on
            match v {
                Value::String(s) => {
                    let mut set_aside = self.set_aside();
                    let res = self.compile_source(ctx, s, &mut set_aside);
                    // the new body's references reach the runtime first: an
                    // unref cancels a reference still pending for the same
                    // (variable, reader), so retiring the old body first would
                    // cancel the new one's
                    ctx.apply_deferred();
                    match res {
                        Err(e) => {
                            self.put_back(set_aside);
                            failed = Some(errf!(ERR_TAG, "compile error {e:?}"))
                        }
                        Ok(()) => {
                            self.retire(ctx, set_aside, Retire::Reload);
                            compiled = true
                        }
                    }
                }
                v => {
                    failed = Some(errf!(ERR_TAG, "unexpected {}", crate::typ::Naked(&v)))
                }
            }
        }
        if compiled {
            ctx.core_hook_sites.lock().reloaded();
            // prime the fresh nodes' external refs from the store: the
            // events that carried those values are long gone
            let mut refs = Refs::default();
            for n in self.loaded.nodes.iter() {
                n.refs(&mut refs);
            }
            refs.with_external_refs(|id| {
                if let Some(v) = ctx.rt.store_value(&id)
                    && ctx.try_publish(id, TagValue::fired(v)).is_ok()
                {
                    primed.push(id)
                }
            });
        }
        let view = if compiled { View::Birth } else { View::Cycle };
        ctx.under(view, |ctx| {
            self.loaded.runs.update(
                ctx,
                &mut self.loaded.nodes,
                &self.loaded.catches,
                true,
            )
        });
        if node::Lets::take_mark(&self.loaded.lets) {
            self.reraised = true;
            self.around.iter().for_each(node::Lets::mark)
        }
        // a prime is for the fresh body alone: left, it would fire readers
        // later in the cycle, and a forked merge would requeue it
        for id in primed.drain(..) {
            ctx.event.variables.remove(&id);
        }
        // a trait default's binding is shared by every impl it serves, so
        // each impl's method binding takes its production
        for Proxy { inner, outer, private_inner } in &self.loaded.proxy {
            if *private_inner {
                continue;
            }
            let tv = match ctx.event.variables.get(inner).cloned() {
                Some(tv) => tv,
                // it may have produced long before this load
                None if woke && !ctx.event.born() => match ctx.rt.store_value(inner) {
                    Some(v) => TagValue::tagged(v.clone(), Tag::MOVED),
                    None if ctx.rt.store_value(outer).is_some() => {
                        TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true))
                    }
                    None => continue,
                },
                None if compiled || ctx.rt.store_value(outer).is_none() => {
                    match ctx.rt.store_value(inner) {
                        Some(v) => TagValue::fired(v.clone()),
                        None => continue,
                    }
                }
                None => continue,
            };
            ctx.deliver(*outer, tv, Notify::Roots);
        }
        if let Some(e) = failed {
            self.resident.set(TagValue::tagged(e, src_tag))
        } else if bottom {
            self.resident.set(TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM))
        } else if compiled {
            self.resident.set(TagValue::tagged(Value::Null, src_tag))
        } else {
            self.resident.ride()
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let reload_var = match &mut self.body {
            Body::Static { .. } => None,
            Body::Dynamic { source, reload_var, .. } => {
                source.delete(ctx);
                Some(*reload_var)
            }
        };
        let keep_sig_traits = ctx.env.lexical.load.own.is_none();
        if reload_var.is_none() && keep_sig_traits {
            for def in self.sig_decls.traits.iter() {
                let body = self.loaded.env.binds.get(&def.path);
                let names = def.methods.iter().map(|m| m.name.as_str());
                let splice = names.chain([TraitDef::ANCHOR]).filter_map(|n| body?.get(n));
                ctx.keep_trait(def, splice.copied())
            }
        }
        self.clear_compiled(ctx);
        if let Some(reload_var) = reload_var {
            ctx.rt.store_release(&reload_var);
        }
        if reload_var.is_some() {
            for im in self.sig_decls.impls.iter() {
                ctx.env.unregister_impl(im);
            }
            if keep_sig_traits {
                for def in self.sig_decls.traits.iter() {
                    let live_def = ctx
                        .env
                        .trait_defs
                        .get(&def.id)
                        .cloned()
                        .unwrap_or_else(|| def.clone());
                    let has_host_impls =
                        ctx.env.impls.get(&live_def.id).is_some_and(|l| !l.is_empty())
                            || ctx.env.has_kept_impls(live_def.id, live_def.anchor);
                    let has_default =
                        live_def.methods.iter().any(|m| m.default.is_some());
                    if has_host_impls || has_default {
                        ctx.keep_trait(&live_def, std::iter::empty())
                    }
                }
            }
            if let Body::Dynamic { sig_traits, .. } = &mut self.body {
                for n in sig_traits.iter_mut() {
                    n.delete(ctx);
                }
            }
            for def in self.sig_decls.traits.iter() {
                ctx.env.unrecord_trait(def);
            }
        } else {
            self.sig_decls.unregister(&mut ctx.env);
        }
        if self.sig_decls.impls.iter().any(|im| CoreTrait::of_id(im.trait_id).is_some()) {
            super::coretraits::drop_sites(ctx, |env, of, id| {
                self.sig_decls
                    .impls
                    .iter()
                    .any(|im| CoreTrait::of_id(im.trait_id) == Some(of))
                    && !env.implements(of, id)
            });
        }
        let SigDecls { traits, impls } = &self.sig_decls;
        let methods = impls.iter().flat_map(|im| im.methods.iter());
        for (_, id) in self.sig_binds.iter().chain(methods) {
            ctx.delete_binding(*id)
        }
        for id in traits.iter().flat_map(|def| def.dispatchers()) {
            ctx.delete_dispatcher(id)
        }
        let own = match &self.body {
            Body::Static { .. } => Some(crate::env::InputHold::default()),
            Body::Dynamic { .. } => self.loaded.env.input.clone(),
        };
        // CR claude for claude: [bug/low] Deleting a dynamic module keeps its sig's
        // trait for host functions that dispatch through it (keep_sig_traits above),
        // but this call drops the import tables that trait's default methods resolve
        // their names in. `names` is a global table, not part of a definition's
        // captured view, so the next time a kept host function binds a default, a
        // sibling method called bare or a name the sig imports is "not defined" and the
        // call is bottom. A default that reads no bare name works. A static module
        // passes a fresh InputHold here, so its tables move to the views of the input
        // that made them (displace_foreign), and the same program works. Fix: when a
        // sig trait was kept, let the tables of the sig and of its defaults go to their
        // input's views the same way, and clear only the loaded body's; pin a default
        // that calls a sibling method bare and one that reads a sig import.
        // design/module_system.md still says dynamic modules skip keep_trait, which
        // this function no longer does. Probe:
        // design/review-2026-12-26/repro/t-env-b-kept-sig-default-loses-names.sh
        // (t-env-b-02)
        ctx.env.clear_names_under(&self.scope.lexical, own.as_ref());
        ctx.env.unbind_lexical_under(&self.scope.lexical);
    }

    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.unregister(ctx));
        self.sig_decls.unregister(&mut ctx.env)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        if let Body::Dynamic { source, sig_traits, .. } = &mut self.body {
            source.sleep(ctx);
            for n in sig_traits.iter_mut() {
                n.sleep(ctx);
            }
        }
        self.sleep_nodes(ctx);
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

    fn typ(&self) -> &Type {
        match &self.body {
            Body::Static { .. } => {
                self.loaded.nodes.last().map(|n| n.typ()).unwrap_or(Type::BOTTOM)
            }
            Body::Dynamic { .. } => &DYNAMIC_TYP,
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match &mut self.body {
            Body::Dynamic { source, sig_env, sig_traits, .. } => {
                ctx.with_restored_mut(sig_env, |ctx| {
                    check_sig_decls(
                        &ctx.env,
                        &self.scope.lexical,
                        &self.sig,
                        &self.sig_binds,
                        &self.sig_decls.impls,
                        None,
                        &self.loaded.nodes,
                    )?;
                    for n in sig_traits.iter_mut() {
                        wrap!(n, n.typecheck0(ctx))?;
                    }
                    Ok(())
                })
                .at(&self.spec)?;
                wrap!(source, source.typecheck0(ctx))?;
                let t = Type::Primitive(Typ::String | Typ::Error);
                wrap!(source, t.check_contains(&ctx.env, source.typ()))?;
            }
            Body::Static { scope } => {
                let own_scope = scope.take();
                let _module = profile::module(&self.scope.lexical);
                let (checked, foreign, solved) =
                    bounds::in_module_task(bounds::checking(), own_scope, || {
                        self.check_body(ctx)
                    });
                if let Some(solved) = solved {
                    bounds::absorb(solved)
                }
                let res = match (checked, foreign.first()) {
                    (res, None) => res,
                    (res, Some(w)) => {
                        // a body that checks is refused where it wrote
                        let wrote = w.statement().and_then(|i| self.loaded.nodes.get(i));
                        let shown = res.as_ref().err().and_then(shown_in);
                        let shown = shown.or(wrote.map(|n| &n.spec().ori));
                        let shown = shown.unwrap_or(&self.spec.ori);
                        let m = format_compact!(
                            "the check decides a type the code around the module \
                             left open: {}",
                            decided_binds(ctx, &self.scope.lexical, shown, w)
                        );
                        match (res, wrote) {
                            (Ok(()), Some(n)) => Err(anyhow!("{m}")).at(n.spec()),
                            (Ok(()), None) => Err(anyhow!("{m}")),
                            (Err(e), _) => Err(Told::over(e, &m)),
                        }
                    }
                };
                res.with_context(|| {
                    format_compact!("compiling module {}", self.scope.lexical)
                })?;
            }
        }
        self.proxy_lambda_defs(ctx);
        Ok(())
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.declared = None;
        if let Body::Dynamic { source, sig_env, sig_traits, .. } = &mut self.body {
            wrap!(source, source.typecheck1(ctx))?;
            ctx.with_restored_mut(sig_env, |ctx| -> Result<()> {
                for n in sig_traits.iter_mut() {
                    wrap!(n, n.typecheck1(ctx))?;
                }
                Ok(())
            })?;
        }
        self.typecheck1_nodes(ctx)
    }

    fn view(&self) -> crate::NodeView<'_> {
        crate::NodeView::Module(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // A dynamic module's loaded body compiles and fuses at run time
        // (`compile_source`); fuse any pre-compiled `sig` trait defaults here.
        let _module = profile::module(&self.scope.lexical);
        if let Body::Dynamic { source, sig_env, sig_traits, .. } = &mut self.body {
            crate::fusion::fuse(source, ctx)?;
            ctx.with_restored_mut(sig_env, |ctx| -> Result<()> {
                for n in sig_traits.iter_mut() {
                    crate::fusion::fuse(n, ctx)?;
                }
                Ok(())
            })?;
        }
        for child in self.loaded.nodes.iter_mut() {
            crate::fusion::fuse(child, ctx)?;
        }
        Ok(None)
    }
}

/// The file `e` is reported in: its site's, or the one a parse or an
/// interface item placed it in.
fn shown_in(e: &anyhow::Error) -> Option<&Arc<Origin>> {
    match e.downcast_ref::<ErrorSite>() {
        Some(site) => Some(&site.expr().ori),
        None => e.downcast_ref::<ParserContext>().map(|p| &p.ori),
    }
}

/// The bindings around `module` whose types hold what its check wrote,
/// by position, for a refusal reported in `at`: each named with its file
/// where that is not `at`'s. A binding a lowering made (a definition's
/// own throws) is never named.
fn decided_binds(
    ctx: &CompileCtx,
    module: &ModPath,
    at: &Origin,
    w: &ForeignWrite,
) -> CompactString {
    let mut lowered = false;
    let mut held: LPooled<Vec<(bool, crate::SourcePosition, &str, &Source)>> = ctx
        .env
        .by_id
        .iter()
        .map(|(_, b)| b)
        .filter(|b| {
            b.scope != *module
                && Path::is_parent(&*b.scope.0, &*module.0)
                && w.held_by(&b.typ)
        })
        .filter(|b| {
            let named = !crate::is_lowered(&b.name);
            lowered |= !named;
            named
        })
        .map(|b| {
            let src = &b.ori.source;
            (*src != at.source, b.pos, b.name.as_str(), src)
        })
        .collect();
    held.sort_by(|a, b| (a.0, a.1, a.2).cmp(&(b.0, b.1, b.2)));
    held.dedup();
    let mut out = CompactString::new("");
    for (i, (elsewhere, pos, name, src)) in held.iter().take(3).enumerate() {
        let sep = if i == 0 { "annotate " } else { ", " };
        let _ = write!(out, "{sep}`{name}` (line {}, column {}", pos.line, pos.column);
        let _ = if *elsewhere { write!(out, " in {src})") } else { write!(out, ")") };
    }
    match (out.is_empty(), lowered) {
        (false, _) => (),
        (true, true) => out.push_str(
            "an error the module raises reaches the function around it, whose \
             throws only its own check may decide: catch it inside the module",
        ),
        (true, false) => out.push_str("annotate the binding it decides"),
    }
    out
}
