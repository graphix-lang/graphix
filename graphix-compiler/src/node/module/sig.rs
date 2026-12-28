use super::uses::{
    compile_use_items, compile_use_items_at, items_bound_names, items_trait_segments,
    items_waiting_deps, list_modules, use_glob,
};
use crate::{
    BindId, CompileCtx, LambdaId, Node, PrintFlag, Scope, SourcePosition, TypArc,
    TypSlice, Update,
    env::{
        ChangesLater, Env, Glob, ImplDef, Lexical, ListModule, Map, Redeclared, TraitDef,
        TypeDef, TypeName, Unsettled, scope_is_under, scope_params,
    },
    expr::{
        At, BindSig, Doc, Expr, ExprId, ExprKind, ModPath, Origin, ParserContext, Sig,
        SigItem, SigKind, Told, TypeDefBody, TypeDefExpr, declared::method_sig_at,
    },
    format_with_flags,
    ide::{ModuleRefSite, SigImplLink, TypeSigImplLink},
    node::{bind::Bind, lambda::LambdaDef, traits},
    profile::{self, Phase},
    stack::ensure_sufficient,
    typ::{
        Brief, FnArgKind, FnArgType, FnType, NodeKey, PinnedNodeSet, PinnedPairSet,
        ResolvedRef, TVar, Type, UnresolvableRef,
        bounds::{self, SealedSink},
        tvar::{Level, settled_note},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cmp::Ordering as CmpOrdering, fmt::Write, mem};
use triomphe::Arc;

/// The traits and impls an interface declared: with its `val`s'
/// bindings, what [`bind_sig`] registered outside the lexical maps, which
/// goes when the module does.
#[derive(Debug, Default)]
pub(super) struct SigDecls {
    pub(super) traits: Vec<Arc<TraitDef>>,
    pub(super) impls: Vec<Arc<ImplDef>>,
}

impl SigDecls {
    /// Give the registries back what is still these declarations'.
    pub(super) fn unregister(&self, env: &mut Env) {
        self.impls.iter().for_each(|im| env.unregister_impl(im));
        self.traits.iter().for_each(|def| env.unrecord_trait(def))
    }
}

/// Refuse the `use` of the interface at `scope` that `err` says a module
/// still to compile may change: the interface is bound before its own do.
fn waits_on_module(err: anyhow::Error, scope: &ModPath) -> anyhow::Error {
    let own = err
        .downcast_ref::<ChangesLater>()
        .and_then(|e| e.module.as_ref())
        .is_some_and(|m| scope_is_under(m, scope));
    match own {
        false => err,
        true => anyhow!(
            "an interface is read before its own modules, so its `use` cannot go \
             through a name one of them brings: write this `use` in the \
             implementation, and in the interface name a type by its path \
             (`m::sub::T`)"
        ),
    }
}

/// Install each of an interface's `waiting` uses that can be. `modules` are
/// those its implementation declares, none compiled yet.
pub(crate) fn drain_sig_uses_in(
    env: &mut Env,
    pending: &mut Vec<crate::PendingImport>,
    scope: &ModPath,
    waiting: &mut SmallVec<[(usize, &SigItem); 8]>,
    uncompiled_traits: &[&str],
    modules: &[ListModule],
) -> Result<bool> {
    let later = Unsettled { modules: modules.into(), ..Unsettled::default() };
    let reopened = env.open_list(scope, later);
    let drained = drain_open_sig_uses(env, pending, scope, waiting, uncompiled_traits);
    env.close_list(scope, reopened);
    drained
}

fn drain_open_sig_uses(
    env: &mut Env,
    pending: &mut Vec<crate::PendingImport>,
    scope: &ModPath,
    waiting: &mut SmallVec<[(usize, &SigItem); 8]>,
    uncompiled_traits: &[&str],
) -> Result<bool> {
    let initial = waiting.len();
    loop {
        let before = waiting.len();
        let mut idx = 0;
        while idx < waiting.len() {
            let (_, si) = waiting[idx];
            let SigKind::Use { reexport, names } = &si.kind else { unreachable!() };
            if *reexport {
                return Err(anyhow!("re-exports (`pub use`) are not yet supported"))
                    .placed(&si.ori, si.pos);
            }
            let blocked = items_trait_segments(names, true)
                .any(|lead| uncompiled_traits.contains(&lead))
                || items_waiting_deps(names).any(|lead| {
                    waiting.iter().enumerate().any(|(j, (_, other))| {
                        j != idx
                            && matches!(&other.kind, SigKind::Use { names, .. }
                                if items_bound_names(names).any(|b| b == lead))
                    })
                });
            if blocked {
                idx += 1;
                continue;
            }
            match compile_use_items_at(
                env, pending, si.pos, &si.ori, scope, false, false, names,
            ) {
                Ok(()) => drop(waiting.remove(idx)),
                Err(err) if err.downcast_ref::<Redeclared>().is_some() => {
                    return Err(err).placed(&si.ori, si.pos);
                }
                Err(err) if err.is::<ChangesLater>() => {
                    return Err(waits_on_module(err, scope)).placed(&si.ori, si.pos);
                }
                Err(_) => idx += 1,
            }
        }
        if waiting.is_empty() || waiting.len() == before {
            return Ok(waiting.len() < initial);
        }
    }
}

fn drain_sig_uses(
    ctx: &mut CompileCtx,
    scope: &Scope,
    waiting: &mut SmallVec<[(usize, &SigItem); 8]>,
    uncompiled_traits: &[&str],
    modules: &[ListModule],
) -> Result<()> {
    if drain_sig_uses_in(
        &mut ctx.env,
        &mut ctx.pending_imports,
        &scope.lexical,
        waiting,
        uncompiled_traits,
        modules,
    )? {
        crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    }
    Ok(())
}

pub(super) fn bind_sig(
    ctx: &mut CompileCtx,
    scope: &Scope,
    sig: &Sig,
    body: &[Expr],
) -> Result<SigDecls> {
    ctx.env.lexical.modules.insert_cow(scope.lexical.clone());
    // a sig `use self::sub::…` may precede `mod sub;`
    for si in sig.items.iter() {
        if let SigKind::Module(name) = &si.kind {
            ctx.env.lexical.modules.insert_cow(scope.append(name).lexical);
        }
    }
    ctx.env.open_block(
        &scope.lexical,
        sig.items.iter().filter_map(|si| match &si.kind {
            SigKind::TypeDef(td) => Some(td.name.as_str()),
            SigKind::Trait(t) => Some(t.name.as_str()),
            _ => None,
        }),
    );
    let mut later = Unsettled::default();
    for (i, si) in sig.items.iter().enumerate() {
        if let SigKind::Trait(t) = &si.kind {
            later.traits.push((i, t.name.as_str().into()));
        }
    }
    let reopened = ctx.env.open_list(&scope.lexical, later);
    let res = bind_sig_phased(ctx, scope, sig, &list_modules(body.iter()));
    ctx.env.close_block(&scope.lexical);
    ctx.env.close_list(&scope.lexical, reopened);
    res
}

// CR claude for claude: [bug/medium] A type an interface names by a bare name is
// resolved here before the modules it declares compile, and a glob over one of them is
// passed over. With `mod ui; use ui::*; val r: Option<i64>` in the `.gxi`, where `ui`
// declares a `type Option`, `r` is the prelude's: `let r = null` checks and runs, and
// `let r = {opt: 3}` is refused. The same three lines with `use ui::Option` mean `ui`'s
// type, and in a block the name is refused above the `mod`. Hold the name open while a
// glob of the interface reaches a module that has not compiled, as an import does; it
// is `seed_refs` in `Module::compile_inner` that fills it if the binding does not.
// probe: design/review-2026-12-26/repro/fix27-f-03-interface-type-through-own-glob.sh
// (fix27-f-03)
fn bind_sig_phased(
    ctx: &mut CompileCtx,
    scope: &Scope,
    sig: &Sig,
    modules: &[ListModule],
) -> Result<SigDecls> {
    let mut decls = SigDecls::default();
    for (i, si) in sig.items.iter().enumerate() {
        if matches!(si.kind, SigKind::Module(_)) {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    let mut uncompiled_traits: SmallVec<[&str; 4]> = sig
        .items
        .iter()
        .filter_map(|si| match &si.kind {
            SigKind::Trait(t) => Some(t.name.as_str()),
            _ => None,
        })
        .collect();
    let mut waiting_uses: SmallVec<[(usize, &SigItem); 8]> = sig
        .items
        .iter()
        .enumerate()
        .filter(|(_, si)| matches!(si.kind, SigKind::Use { .. }))
        .collect();
    drain_sig_uses(ctx, scope, &mut waiting_uses, &uncompiled_traits, modules)?;
    for (i, si) in sig.items.iter().enumerate() {
        if let SigKind::Trait(t) = &si.kind {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
            ctx.env.settle_statement(&scope.lexical, i);
            uncompiled_traits.retain(|name| *name != t.name.as_str());
            if !waiting_uses.is_empty() {
                drain_sig_uses(
                    ctx,
                    scope,
                    &mut waiting_uses,
                    &uncompiled_traits,
                    modules,
                )?;
            }
        }
    }
    if !waiting_uses.is_empty() {
        drain_sig_uses(ctx, scope, &mut waiting_uses, &uncompiled_traits, modules)?;
        // CR claude for claude: [bug/low] Only the first `use` still waiting is bound
        // and reported here; the rest are dropped without an error. So `sig { use
        // list::len; use nosuch::list; val v: i64 }` passes the check, though `use
        // nosuch::list` alone is refused, and every load then fails with "use: no
        // module `nosuch` in scope". An import that names nothing is to be refused at
        // the check. Bind every waiting `use` in order with `?`, draining again after
        // each that succeeds. probe:
        // design/review-2026-12-26/repro/c-module-sig-use-dropped.sh (c-module-04)
        if let Some(&(i, si)) = waiting_uses.first() {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    let mut waiting_tds: SmallVec<[(usize, &SigItem); 4]> = sig
        .items
        .iter()
        .enumerate()
        .filter(|(_, si)| matches!(si.kind, SigKind::TypeDef(_)))
        .collect();
    loop {
        let before = waiting_tds.len();
        let mut idx = 0;
        while idx < waiting_tds.len() {
            let (i, si) = waiting_tds[idx];
            match bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)
            {
                Ok(()) => drop(waiting_tds.remove(idx)),
                Err(e) if e.downcast_ref::<crate::env::AppliedLate>().is_some() => {
                    idx += 1
                }
                Err(e) => return Err(e),
            }
        }
        if waiting_tds.is_empty() || waiting_tds.len() == before {
            break;
        }
    }
    if let Some(&(i, si)) = waiting_tds.first() {
        bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori).placed(&si.ori, si.pos)?;
    }
    for def in decls.traits.iter_mut() {
        *def = ctx.env.finalize_trait_methods(def.id).placed(&def.ori, def.pos)?;
    }
    for (i, si) in sig.items.iter().enumerate() {
        if matches!(si.kind, SigKind::Bind(_) | SigKind::Impl(_)) {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    Ok(decls)
}

/// Bind the interface's item `si`, the `item`th.
fn bind_sig_item(
    ctx: &mut CompileCtx,
    decls: &mut SigDecls,
    scope: &Scope,
    item: usize,
    si: &SigItem,
    si_ori: &Arc<Origin>,
) -> Result<()> {
    match &si.kind {
        SigKind::Module(name) => {
            let scope = scope.append(name);
            ctx.env.lexical.modules.insert_cow(scope.lexical.clone());
            if ctx.env.ide.is_lsp() {
                ctx.env.push_module_reference(ModuleRefSite {
                    pos: name.pos_or(si.pos),
                    ori: si_ori.clone(),
                    name: ModPath::from_iter([name.name.clone()]),
                    canonical: scope.lexical.clone(),
                    def_ori: None,
                    segments: None,
                });
            }
        }
        SigKind::Use { reexport, names } => {
            if *reexport {
                bail!("re-exports (`pub use`) are not yet supported")
            }
            // `names` is a global registry keyed by scope path, so
            // registering in the outer env covers the impl compile too
            compile_use_items(
                &mut ctx.env,
                &mut ctx.pending_imports,
                si.pos,
                si_ori,
                scope,
                false,
                false,
                names,
            )?;
            crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
        }
        SigKind::Bind(BindSig { name, typ }) => {
            // CR claude for claude: [bug/medium] An interface's `val`s and `impl`s are
            // bound before the submodules it declares are compiled, so a trait of `m`
            // does not resolve here even under a `mod m;` above it. `val f: fn(x:
            // m::Show) -> i64` keeps `m::Show` as a plain type, and
            // `check_interface_names` later refuses it with advice to write `fn(x:
            // m::Show)`, which is what the file says; `impl m::Show for string;` is
            // refused with "no trait `m::Show` in scope". A type of `m` works in the
            // same place, as do `fn<'a: m::Show>(x: 'a)`, both forms in a module with
            // no interface, and the same interface over a script. The ruling of 11-24
            // covers a `mod` below its use, not this. Either rewrite such a parameter
            // once the submodules are compiled, or have both refusals say that an
            // interface cannot name its submodule's trait there and point at the
            // quantifier form. probe:
            // design/review-2026-12-26/repro/c-ctx-iface-submodule-trait.sh Also
            // reported as (t-resolver-01) with
            // t-resolver-iface-submodule-supertrait.sh. (c-ctx-03)
            let typ = typ
                .scope_refs_named(&scope.lexical, &mut LPooled::take())
                .rewrite_declared_args(&ctx.env)?;
            // a declared signature has no gate to close over its cells:
            // every one is a quantifier, a constructor trait's element
            // included, copied at each use, and its own are its scheme's,
            // which each use picks
            if let Type::Fn(ft) = &typ {
                ft.generalize(0)
            }
            let typ = crate::typ::SchemeGraph::seal_declared(&typ);
            if ctx.env.ide.is_lsp() {
                typ.record_ide_refs(&ctx.env, &scope.lexical);
            }
            let poly = matches!(typ, Type::Fn(_)) || typ.has_scheme() || {
                let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                typ.reached_cells(&mut cells);
                cells.values().any(|tv| !tv.is_bound())
            };
            let bind = ctx.env.bind_variable(
                &scope.lexical,
                name,
                typ,
                name.pos_or(si.pos),
                si_ori.clone(),
            );
            if let Doc(Some(s)) = &si.doc {
                bind.doc = Some(s.clone());
            }
            if poly {
                let id = bind.id;
                ctx.env.poly_binds.insert(id);
            }
        }
        SigKind::TypeDef(td) => {
            let (params, body) = Type::reset_typedef_tvars(&td.params, &td.body);
            let parametric = !params.is_empty();
            let verdict = ctx.env.deftype(
                &scope.lexical,
                &td.name,
                params,
                &body,
                true,
                si.doc.0.clone(),
                td.name.pos_or(si.pos),
                si.pos,
                si_ori.clone(),
            )?;
            if parametric {
                crate::recheck_pending_typedefs(ctx, crate::Completed::Typedef)?;
            }
            if verdict == crate::typ::Unguarded::Unknown {
                let mut spec = Expr::new(ExprKind::TypeDef(Arc::new(td.clone())), si.pos);
                spec.ori = si_ori.clone();
                ctx.pending_names.push(crate::Pending::Typedef(
                    scope.lexical.clone(),
                    td.name.name.clone(),
                    spec,
                    crate::Undecided::Shape,
                ));
            }
        }
        SigKind::Trait(t) => {
            traits::trait_outside_functions(&ctx.env, &scope.lexical, &t.name)?;
            let tref = traits::trait_ref(&scope.lexical, &t.name, si.pos, si_ori);
            let mut sigs = t
                .methods
                .iter()
                .map(|m| {
                    traits::method_decl(
                        &ctx.env,
                        m,
                        &tref,
                        &scope.lexical,
                        &t.name,
                        si.pos,
                    )
                })
                .collect::<Result<LPooled<Vec<_>>>>()?;
            let supers = traits::supertraits(&ctx.env, &scope.lexical, t)?;
            decls.traits.push(ctx.env.deftrait(
                &scope.lexical,
                &t.name,
                &supers,
                t.sealed,
                sigs.drain(..),
                si.doc.0.clone(),
                t.name.pos_or(si.pos),
                si_ori.clone(),
            )?);
        }
        SigKind::Impl(im) => {
            traits::impl_outside_functions(&ctx.env, &scope.lexical, &im.trait_name)?;
            // the implementation's own registration of the same
            // (trait, target) replaces these bindings
            let Some(trait_id) = ctx.env.lookup_trait(&scope.lexical, &im.trait_name)?
            else {
                bail!("no trait `{}` in scope", im.trait_name)
            };
            let trait_def = ctx.env.trait_def(trait_id).expect("trait def");
            let (target, params) =
                traits::impl_head(&ctx.env, &scope.lexical, &trait_def, im, true)?;
            // named by its place in the interface, which every load of
            // the module, an image's included, gives it alike
            let bscope = scope.append_block("impl", item as u64);
            let mut methods: Map<CompactString, BindId> = Map::new();
            for d in trait_def.methods.iter() {
                let typ = Type::Fn(TypArc::new(method_sig_at(&d.typ, &target)));
                let bind = ctx.env.bind_variable(
                    &bscope.lexical,
                    &d.name,
                    typ,
                    si.pos,
                    si_ori.clone(),
                );
                methods.insert_cow(d.name.as_str().into(), bind.id);
            }
            let def = Arc::new(ImplDef {
                trait_id,
                trait_anchor: trait_def.anchor,
                target,
                params,
                scope: bscope.lexical,
                methods,
                declared: true,
                load: ctx.env.lexical.load.own.clone(),
                pos: si.pos,
                ori: si_ori.clone(),
            });
            ctx.env.register_impl(def.clone())?;
            decls.impls.push(def);
        }
    }
    Ok(())
}

pub(super) fn export_sig(env: &mut Env, inner_env: &Lexical, scope: &Scope, sig: &Sig) {
    let mut sub: LPooled<String> = LPooled::take();
    for si in sig.items.iter() {
        if let SigKind::Module(name) = &si.kind {
            let scope = scope.append(name);
            let at = &scope.lexical;
            sub.clear();
            write!(sub, "{}/", at.0).unwrap();
            let under = |path: &ModPath| path == at || path.starts_with(sub.as_str());
            env.lexical.modules.insert_cow(at.clone());
            for m in inner_env.modules.iter().filter(|m| under(m)) {
                env.lexical.modules.insert_cow(m.clone());
            }
            macro_rules! copy_sig {
                ($kind:ident) => {
                    for (path, inner) in inner_env.$kind.iter().filter(|(p, _)| under(p))
                    {
                        env.lexical.$kind.insert_cow(path.clone(), inner.clone());
                    }
                };
            }
            copy_sig!(binds);
            copy_sig!(typedefs);
            copy_sig!(traits);
        }
    }
}

/// A signature binding (`outer`) and the binding behind it (`inner`):
/// the implementation's own, or a trait default. An implementation's
/// binding is the signature's variable at run time
/// ([`crate::branch::VarAliases`]); only a trait default's production is
/// relayed out and a write to the outer id relayed in.
#[derive(Debug, Clone, Copy, netidx_derive::Pack)]
#[pack(unwrapped)]
pub(super) struct Proxy {
    pub(super) inner: BindId,
    pub(super) outer: BindId,
    pub(super) private_inner: bool,
}

impl Proxy {
    /// A private inner binding is the outer one's variable at run time
    /// ([`crate::branch::VarAliases`]), and one `<-` target with it: a
    /// static call through either binds only where neither is written.
    fn join(&self, ctx: &mut CompileCtx) {
        if self.private_inner {
            ctx.join_interface_pair(self.inner, self.outer)
        }
    }

    /// Deferred form of [`Self::join`] for image decoding so a rolled-back
    /// restore never mutates [`crate::StaticCallees`].
    pub(super) fn record_join(&self, ctx: &mut CompileCtx) {
        if self.private_inner {
            ctx.record_interface_join(self.inner, self.outer)
        }
    }
}

/// An impl head as the type of a function over it, quantified by the
/// head's variables, so a declaration and its implementation compare by
/// [`Type::same_up_to_renaming`] and [`crate::typ::bounds::fits`]: shape,
/// variables and bounds.
fn head_sig(im: &ImplDef) -> FnType {
    impl_sig(&im.target, &im.params)
}

/// [`head_sig`] of a head `impl<params> .. for target`.
fn impl_sig(target: &Type, params: &[crate::typ::SchemeRef]) -> FnType {
    FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: None },
            typ: target.clone(),
        }]),
        quantifiers: Arc::from_iter(params.iter().map(|sr| sr.name().clone())),
        ..FnType::default()
    }
}

fn find_typedef<'a>(
    env: &'a Env,
    r: &std::sync::Arc<ResolvedRef>,
    name: &ModPath,
) -> Option<&'a TypeDef> {
    let m = env.lexical.typedefs.get(r.canonical_scope())?;
    let base = Path::basename(&*name.0).unwrap_or(&*name.0);
    m.get(base)
        .filter(|_| {
            env.typedef_definition(r.canonical_scope(), base)
                .is_some_and(|d| std::sync::Arc::ptr_eq(&d, r))
        })
        .or_else(|| {
            m.iter().find_map(|(k, td)| {
                env.typedef_definition(r.canonical_scope(), k)
                    .is_some_and(|d| std::sync::Arc::ptr_eq(&d, r))
                    .then_some(td)
            })
        })
}

fn same_typedef_decl(
    env_a: &Env,
    a: &std::sync::Arc<ResolvedRef>,
    env_b: &Env,
    b: &std::sync::Arc<ResolvedRef>,
    name: &ModPath,
) -> bool {
    if std::sync::Arc::ptr_eq(a, b) {
        return true;
    }
    if a.canonical_scope() != b.canonical_scope() {
        return false;
    }
    match (find_typedef(env_a, a, name), find_typedef(env_b, b, name)) {
        (Some(ta), Some(tb)) => Arc::ptr_eq(ta.ori(), tb.ori()) && ta.pos() == tb.pos(),
        _ => false,
    }
}

fn describe_def(env: &Env, name: &ModPath, scope: &ModPath) -> CompactString {
    let base = Path::basename(&*name.0).unwrap_or(&*name.0);
    if let Some(td) = env.lexical.typedefs.get(scope).and_then(|m| m.get(base)) {
        format_compact!("in {scope} at {}", td.pos())
    } else {
        let mod_scope = crate::mod_root(scope);
        let scope_str: &str = scope;
        if scope_str == mod_scope {
            format_compact!("in {scope}")
        } else {
            format_compact!("a local definition in {mod_scope}")
        }
    }
}

/// Note telling apart two same-named definitions at the same position in `t0`
/// and `t1`, when both sides would otherwise print alike.
fn same_name_apart_note(env: &Env, t0: &Type, t1: &Type) -> Option<CompactString> {
    struct Seen {
        pairs: PinnedPairSet,
        tvars: LPooled<AHashSet<(usize, Option<NodeKey>, bool)>>,
        pinned: PinnedNodeSet,
    }
    fn walk(env: &Env, t0: &Type, t1: &Type, seen: &mut Seen) -> Option<CompactString> {
        ensure_sufficient(|| match (t0, t1) {
            (Type::TVar(tv), _) => {
                if let Some(b) = tv.binding() {
                    return walk(env, &b, t1, seen);
                }
                if !seen.tvars.insert((tv.cell_addr(), t1.node_key(), false)) {
                    return None;
                }
                seen.pinned.pin(t1);
                tv.cell_lower().iter().find_map(|l| walk(env, l, t1, seen))
            }
            (_, Type::TVar(tv)) => {
                if let Some(b) = tv.binding() {
                    return walk(env, t0, &b, seen);
                }
                if !seen.tvars.insert((tv.cell_addr(), t0.node_key(), true)) {
                    return None;
                }
                seen.pinned.pin(t0);
                tv.cell_lower().iter().find_map(|l| walk(env, t0, l, seen))
            }
            (Type::Ref(r0), Type::Ref(r1)) if r0.name == r1.name => {
                if let (Some(d0), Some(d1)) = (r0.resolve_in(env), r1.resolve_in(env))
                    && r0.def_key() != r1.def_key()
                    && (d0.canonical_scope() != d1.canonical_scope()
                        || t0.lookup_ref_declared(env).map(|(p, _)| p)
                            != t1.lookup_ref_declared(env).map(|(p, _)| p))
                {
                    let s0 = describe_def(env, &r0.name, d0.canonical_scope());
                    let s1 = describe_def(env, &r1.name, d1.canonical_scope());
                    return Some(format_compact!(
                        "the two {} are different definitions ({s0} and {s1})",
                        r0.name
                    ));
                }
                r0.params
                    .iter()
                    .zip(r1.params.iter())
                    .find_map(|(a, b)| walk(env, a, b, seen))
            }
            (
                Type::Abstract { id: id0, params: p0 },
                Type::Abstract { id: id1, params: p1 },
            ) => {
                if id0 != id1
                    && let (Some(n0), Some(n1)) = (id0.name(), id1.name())
                    && n0 == n1
                {
                    let name = ModPath::from([n0.clone()]);
                    let loc = |id| match env.abstract_reps.get(id) {
                        Some(r) => describe_def(env, &name, &r.scope),
                        None => CompactString::const_new("another scope"),
                    };
                    let s0 = loc(id0);
                    let s1 = loc(id1);
                    return Some(format_compact!(
                        "the two {n0} are different definitions ({s0} and {s1})"
                    ));
                }
                p0.iter().zip(p1.iter()).find_map(|(a, b)| walk(env, a, b, seen))
            }
            (Type::Ref(r), Type::Abstract { id, .. })
            | (Type::Abstract { id, .. }, Type::Ref(r)) => {
                let d = r.resolve_in(env)?;
                let Type::Abstract { id: rid, .. } = d.typ() else { return None };
                let aname = id.name()?;
                if rid != id && Path::basename(&*r.name.0) == Some(aname.as_str()) {
                    let s0 = describe_def(env, &r.name, d.canonical_scope());
                    let s1 = match env.abstract_reps.get(id) {
                        Some(rep) => describe_def(env, &r.name, &rep.scope),
                        None => CompactString::const_new("another scope"),
                    };
                    let (a, b) = match t0 {
                        Type::Ref(_) => (s0, s1),
                        _ => (s1, s0),
                    };
                    return Some(format_compact!(
                        "the two {aname} are different definitions ({a} and {b})"
                    ));
                }
                None
            }
            _ => {
                if !seen.pairs.visit_nodes(t0, t1) {
                    return None;
                }
                let mut c0: LPooled<Vec<Type>> = LPooled::take();
                let mut c1: LPooled<Vec<Type>> = LPooled::take();
                t0.for_each_child(&mut |c| c0.push(c.clone()));
                t1.for_each_child(&mut |c| c1.push(c.clone()));
                c0.iter().zip(c1.iter()).find_map(|(a, b)| walk(env, a, b, seen))
            }
        })
    }
    let mut seen = Seen {
        pairs: PinnedPairSet::new(),
        tvars: LPooled::take(),
        pinned: PinnedNodeSet::new(),
    };
    walk(env, t0, t1, &mut seen)
}

/// Format a [`SealedSink`] refusal naming the nearest captured binding holding
/// the receiving cell for `impl_id`, or `None` when no captured holder exists.
pub(crate) fn format_sealed_sink(
    ctx: &CompileCtx,
    impl_id: BindId,
    sink: &SealedSink,
) -> Option<CompactString> {
    let v = sink.var_name();
    let generalized = generalized_impl(ctx, impl_id);
    match (generalized, Holder::of(ctx, impl_id, &sink.receiver)) {
        (true, Holder::Captured(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let, \
             which has one type all uses share: give {b} a type that holds \
             every {v}, or declare the val at one type"
        )),
        (false, Holder::Captured(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let, \
             which has one type all uses share: declare the val at one type"
        )),
        (true, Holder::Written(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let that \
             something writes, which holds one type for every reader: give \
             {b} a type that holds every {v}, or declare the val at one type"
        )),
        (false, Holder::Written(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let that \
             something writes: declare the val at one type"
        )),
        (true, Holder::Instance(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let \
             holding a function that is one instance, as a call's result is: \
             declare the val at one type, or write a lambda over variables of \
             its own in that function's place"
        )),
        (false, Holder::Instance(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let \
             holding a function that is one instance, as a call's result is: \
             declare the val at one type"
        )),
        (_, Holder::Lambda | Holder::NoLambda) => None,
    }
}

/// Refuse an implementation of `val name` whose type `typ` does not fit
/// the declared `declared` (`bounds::fits`), naming the nearest holding
/// capture when a declared signature variable sinks into a cell outside its `let`.
fn check_val(
    ctx: &CompileCtx,
    impl_id: BindId,
    name: &str,
    declared: &Type,
    typ: &Type,
) -> Result<()> {
    let env = &ctx.env;
    let refused = |e: anyhow::Error| {
        let settled = match settled_note(env, &[typ]) {
            Some(n) => format_compact!(": {n}"),
            None => format_compact!(""),
        };
        let typ_str = format_with_flags(PrintFlag::DerefTVars, || {
            format_compact!("{}", Brief(typ))
        });
        let err_str = e
            .downcast_ref::<SealedSink>()
            .and_then(|sink| format_sealed_sink(ctx, impl_id, sink))
            .unwrap_or_else(|| format_compact!("{e:#}"));
        let apart = match !err_str.contains("different definitions") {
            true => match same_name_apart_note(env, declared, typ) {
                Some(n) => format_compact!(": {n}"),
                None => format_compact!(""),
            },
            false => format_compact!(""),
        };
        anyhow!(
            "val {name} is declared {declared} but implemented {typ_str}: \
             {err_str}{apart}{settled}"
        )
    };

    // a binding the check typed is its declaration where one instance of
    // it fits the declaration, its variables constants
    let outer = crate::typ::tvar::current_level();
    crate::typ::bounds::fits(env, typ, declared, outer).map_err(refused)
}

/// What holds a cell of an implementation's binding outside its value.
enum Holder {
    /// A binding the lambdas the implementation holds capture, by name.
    Captured(CompactString),
    /// A binding the lambdas the implementation holds capture that holds
    /// a function and that something writes, by name: no read copies its
    /// type.
    Written(CompactString),
    /// A binding the lambdas the implementation holds capture that holds
    /// the cell only in functions that are one instance (a call's result),
    /// by name: no lambda they hold captures what holds it.
    Instance(CompactString),
    /// The implementation is a lambda, and no binding it captures holds
    /// the cell.
    Lambda,
    /// The implementation is no lambda, and no binding the lambdas it
    /// holds capture holds the cell.
    NoLambda,
}

fn place_order(
    a: (&Arc<Origin>, SourcePosition),
    b: (&Arc<Origin>, SourcePosition),
) -> CmpOrdering {
    let ori = if Arc::ptr_eq(a.0, b.0) {
        CmpOrdering::Equal
    } else {
        a.0.load
            .cmp(&b.0.load)
            .then_with(|| a.0.partial_cmp(b.0).unwrap_or(CmpOrdering::Equal))
    };
    ori.then(a.1.cmp(&b.1))
}

/// Collect `tv` and every cell reachable through its upper bounds (`cell_above`):
/// an extruded sink twin's upper bounds point to the actual outer receiving
/// cells. Returns `(cell_addrs, stands_for_addrs)`.
fn target_cells(tv: &TVar) -> (LPooled<AHashSet<usize>>, LPooled<AHashSet<usize>>) {
    fn walk(t: &Type, addrs: &mut AHashSet<usize>, stands: &mut AHashSet<usize>) {
        ensure_sufficient(|| match t {
            Type::TVar(v) => {
                if addrs.insert(v.cell_addr()) {
                    stands.insert(v.stands_for());
                    for u in v.cell_above().iter() {
                        walk(u, addrs, stands);
                    }
                    if let Some(b) = v.binding() {
                        walk(&b, addrs, stands);
                    }
                }
            }
            t => t.for_each_child(&mut |c| walk(c, addrs, stands)),
        })
    }
    let mut addrs = LPooled::take();
    let mut stands = LPooled::take();
    walk(&Type::TVar(tv.clone()), &mut addrs, &mut stands);
    (addrs, stands)
}

/// Whether `t` reaches any cell in `targets` in data (outside any `Type::Fn`),
/// expanding typedef references and following cell bounds.
fn reaches_in_data(env: &Env, t: &Type, targets: &AHashSet<usize>) -> bool {
    fn walk(
        env: &Env,
        t: &Type,
        targets: &AHashSet<usize>,
        seen_cells: &mut AHashSet<usize>,
        seen_nodes: &mut PinnedNodeSet,
        seen_refs: &mut AHashMap<
            crate::typ::TypeDefId,
            SmallVec<[crate::TypSlice<Type>; 1]>,
        >,
        expanding: &mut SmallVec<[crate::typ::TypeDefId; 4]>,
    ) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if targets.contains(&tv.cell_addr()) {
                    return true;
                }
                if !seen_cells.insert(tv.cell_addr()) {
                    return false;
                }
                let bound = tv.binding();
                let above = tv.cell_above();
                let lower = tv.cell_lower();
                bound.iter().chain(above.iter()).chain(lower.iter()).any(|inner| {
                    walk(
                        env, inner, targets, seen_cells, seen_nodes, seen_refs, expanding,
                    )
                })
            }
            Type::Fn(_) => false,
            t if !seen_nodes.visit_node(t) => false,
            Type::Ref(tr) => match tr.def_key_peek(env) {
                Some(key) if !expanding.contains(&key) => {
                    let applied = seen_refs.entry(key).or_default();
                    let seen = applied.iter().any(|ps| {
                        ps.len() == tr.params.len()
                            && ps
                                .iter()
                                .zip(tr.params.iter())
                                .all(|(a, b)| crate::typ::strictly_identical(a, b))
                    });
                    if seen {
                        return false;
                    }
                    applied.push(tr.params.clone());
                    match t.lookup_ref_probe(env) {
                        Some((_, whole)) => {
                            expanding.push(key);
                            let hit = walk(
                                env, &whole, targets, seen_cells, seen_nodes, seen_refs,
                                expanding,
                            );
                            expanding.pop();
                            hit
                        }
                        None => tr.params.iter().any(|p| {
                            walk(
                                env, p, targets, seen_cells, seen_nodes, seen_refs,
                                expanding,
                            )
                        }),
                    }
                }
                _ => tr.params.iter().any(|p| {
                    walk(env, p, targets, seen_cells, seen_nodes, seen_refs, expanding)
                }),
            },
            t => {
                let mut hit = false;
                t.for_each_child(&mut |c| {
                    hit |= walk(
                        env, c, targets, seen_cells, seen_nodes, seen_refs, expanding,
                    );
                });
                hit
            }
        })
    }
    walk(
        env,
        t,
        targets,
        &mut LPooled::take(),
        &mut PinnedNodeSet::new(),
        &mut LPooled::take(),
        &mut SmallVec::new(),
    )
}

impl Holder {
    /// What holds `tv` for the implementation's binding `id`: a binding the
    /// lambdas it holds capture, or the lambdas those capture, whose type
    /// reaches the cell, ranked by (how closely it holds the cell, depth)
    /// then source order.
    fn of(ctx: &CompileCtx, id: BindId, tv: &TVar) -> Self {
        use crate::env::Bind as Held;
        #[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
        enum Holds {
            Itself,
            InData,
            Written,
            InInstance,
            InLambdas,
        }
        let mut level: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
        held_lambdas(ctx, id, &mut level);
        if level.is_empty() {
            return Self::NoLambda;
        }
        let (targets, target_stands) = target_cells(tv);
        let written_before = |b: &Held, f: &Held| {
            place_order((&b.ori, b.pos), (&f.ori, f.pos)).then(b.id.cmp(&f.id)).is_lt()
        };
        let reaches = |t: &Type| {
            let mut reached: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            t.reached_cells(&mut reached);
            reached.keys().any(|k| targets.contains(k))
        };
        let leads_on = |def: &LambdaDef| {
            let mut leads = false;
            def.captured_ids(&mut |id| {
                leads |= ctx.env.by_id.get(&id).is_some_and(|b| reaches(&b.typ))
            });
            leads
        };
        let mut seen: LPooled<AHashSet<BindId>> = LPooled::take();
        let mut followed: LPooled<AHashSet<LambdaId>> = LPooled::take();
        let mut best: Option<((Holds, usize), &Held)> = None;
        let mut next: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
        let mut depth = 0;
        while !level.is_empty() {
            for def in level.drain(..).filter(|d| followed.insert(d.id)) {
                def.captured_ids(&mut |id| {
                    let Some(b) = ctx.env.by_id.get(&id) else { return };
                    if !seen.insert(id) || !reaches(&b.typ) {
                        return;
                    }
                    let mut holds_fn = false;
                    let expanded =
                        b.typ.lookup_ref(&ctx.env).unwrap_or_else(|_| b.typ.clone());
                    expanded.each_held_fn(&mut |_| holds_fn = true);
                    let how = if holds_fn && ctx.var_written(id) {
                        Holds::Written
                    } else {
                        let before = next.len();
                        held_lambdas(ctx, id, &mut next);
                        if next.len() > before && held_lambda(ctx, id).is_some() {
                            return;
                        }
                        match &b.typ {
                            Type::TVar(t) if target_stands.contains(&t.stands_for()) => {
                                Holds::Itself
                            }
                            t if reaches_in_data(&ctx.env, t, &targets) => Holds::InData,
                            _ if next[before..].iter().any(|d| leads_on(d)) => {
                                Holds::InLambdas
                            }
                            _ => Holds::InInstance,
                        }
                    };
                    let rank = (how, depth);
                    if best.is_none_or(|(r, f)| {
                        rank < r || (rank == r && written_before(b, f))
                    }) {
                        best = Some((rank, b))
                    }
                });
            }
            if let Some(((Holds::Itself, _), b)) = best {
                return Self::Captured(b.name.clone());
            }
            mem::swap(&mut level, &mut next);
            depth += 1;
        }
        match (best, held_lambda(ctx, id)) {
            (Some(((Holds::Written, _), b)), _) => Self::Written(b.name.clone()),
            (Some(((Holds::InInstance, _), b)), _) => Self::Instance(b.name.clone()),
            (Some((_, b)), _) => Self::Captured(b.name.clone()),
            (None, Some(_)) => Self::Lambda,
            (None, None) => Self::NoLambda,
        }
    }
}

fn held_lambdas<'a>(
    ctx: &'a CompileCtx,
    id: BindId,
    out: &mut SmallVec<[&'a LambdaDef; 4]>,
) {
    if let Some(def) = held_lambda(ctx, id) {
        return out.push(def);
    }
    let Some(b) = ctx.env.by_id.get(&id) else { return };
    if b.typ.with_deref(|t| matches!(t, Some(Type::Fn(_)))) && !generalized_impl(ctx, id)
    {
        return;
    }
    let start = out.len();
    b.typ.each_held_fn(&mut |ft| {
        if let Some(lid) = ft.lambda_ids.own() {
            let def =
                ctx.lambda_defs.get(&lid).and_then(|v| v.downcast_ref::<LambdaDef>());
            out.extend(def);
        }
    });
    out[start..].sort_by_key(|d| d.id)
}

fn held_lambda(ctx: &CompileCtx, id: BindId) -> Option<&LambdaDef> {
    ctx.bind_to_lambda.get(&id).and_then(|v| v.downcast_ref::<LambdaDef>())
}

fn generalized_impl(ctx: &CompileCtx, id: BindId) -> bool {
    ctx.env.poly_binds.contains(&id) && !ctx.var_written(id)
}

/// Refuse `val name: typ` where its type variable stands outside every
/// function type ([`Type::variable_outside_functions`]): that is one type
/// all the val's uses share, which no declaration may leave open.
fn check_val_variable(env: &Env, name: &str, typ: &Type) -> Result<()> {
    match typ.variable_outside_functions(env) {
        None => Ok(()),
        Some(v) => bail!(
            "val {name} has its type variable '{v} outside a function type, one type \
             all its uses share: declare the val at one type"
        ),
    }
}

/// [`check_val_variable`] for each `val` of `sig`, whose binding is
/// among `sig_binds`.
pub(super) fn check_val_variables(
    env: &Env,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
) -> Result<()> {
    for si in sig.items.iter() {
        let SigKind::Bind(BindSig { name, .. }) = &si.kind else { continue };
        if let Some(b) =
            sig_binds.get(name.name.as_str()).and_then(|id| env.by_id.get(id))
        {
            check_val_variable(env, &name.name, &b.typ).placed(&si.ori, si.pos)?
        }
    }
    Ok(())
}

/// Refuse `implemented`, the implementation of the declared impl
/// `trait_name` for `target`, unless its head is the declared head
/// `declared` ([`impl_sig`]).
fn check_impl_head(
    env: &Env,
    trait_name: &ModPath,
    target: &Type,
    declared: &FnType,
    implemented: &ImplDef,
) -> Result<()> {
    let (declared, implemented_sig) = (
        Type::Fn(TypArc::new(declared.clone())),
        Type::Fn(TypArc::new(head_sig(implemented))),
    );
    if declared.same_up_to_renaming(env, &implemented_sig) {
        return Ok(());
    }
    // the relation's refusal where it has one: a bound the implementation
    // needs that the declaration does not give
    let why = match bounds::fits(env, &implemented_sig, &declared, Level::TOP) {
        Err(e) => format_compact!("{e:#}"),
        Ok(()) => format_compact!("{implemented_sig} is not {declared}"),
    };
    bail!(
        "impl {trait_name} for {} does not implement the declared impl \
         {trait_name} for {target}: {why}",
        implemented.target
    )
}

/// A type or trait the interface `si` declares is the implementation's
/// already, spliced into its body from the interface: the body's own
/// definition of one is refused, but for a hidden type's, an abstract with
/// the declared parameters.
fn check_redefinition(
    scope: &ModPath,
    si: &crate::expr::SigItem,
    nodes: &[Node],
) -> Result<()> {
    // a spliced item shares the interface item's origin
    let own = |name: &dyn Fn(&ExprKind) -> bool| {
        nodes
            .iter()
            .map(|n| n.spec())
            .find(|e| !Arc::ptr_eq(&e.ori, &si.ori) && name(&e.kind))
    };
    match &si.kind {
        SigKind::Trait(t) => {
            let named =
                |k: &ExprKind| matches!(k, ExprKind::Trait(t2) if t2.name == t.name);
            if let Some(e) = own(&named) {
                return Err(anyhow!(
                    "trait {} is declared by its interface; delete this definition",
                    t.name
                )
                .at(e));
            }
        }
        SigKind::TypeDef(sig_td) => {
            let named = |k: &ExprKind| matches!(k, ExprKind::TypeDef(td) if td.name == sig_td.name);
            let Some(e) = own(&named) else { return Ok(()) };
            let ExprKind::TypeDef(td) = &e.kind else { unreachable!() };
            check_hidden_typedef(scope, sig_td, td).at(e)?
        }
        _ => (),
    }
    Ok(())
}

/// The implementation's definition `td` of a type the interface declares
/// as `sig_td`: the interface hides it, and `td` is an abstract with the
/// declared parameters.
fn check_hidden_typedef(
    scope: &ModPath,
    sig_td: &TypeDefExpr,
    td: &TypeDefExpr,
) -> Result<()> {
    if !matches!(&sig_td.body, TypeDefBody::Abstract(None)) {
        bail!("{} is defined by its interface; delete this definition", td.name)
    }
    let sig_params = scope_params(&sig_td.params, scope);
    let params = scope_params(&td.params, scope);
    if params.len() != sig_params.len() {
        bail!(
            "signature mismatch in {}, the interface declares {} parameters, the implementation {}",
            td.name,
            sig_params.len(),
            params.len()
        )
    }
    for ((name0, con0), (name1, con1)) in params.iter().zip(sig_params.iter()) {
        if name0 != name1 {
            bail!(
                "signature mismatch in {}, parameter {} where the interface declares {}",
                td.name,
                name0,
                name1
            )
        }
        if con0 != con1 {
            let show = |c: &Option<Type>| match c {
                None => CompactString::const_new("missing"),
                Some(t) => format_compact!("{t}"),
            };
            bail!(
                "signature mismatch in {}, constraint mismatch on {}, signature constraint {} vs implementation constraint {}",
                td.name,
                name0,
                show(con1),
                show(con0)
            )
        }
    }
    if !matches!(&td.body, TypeDefBody::Abstract(_)) {
        bail!(
            "{} is hidden by the interface, so its definition must be \
             `type {} = Abstract<..>` (a Rust-backed type declares \
             `type {};`)",
            td.name,
            td.name,
            td.name
        )
    }
    Ok(())
}

/// The env as the interface `sig` of the names at `scope` sees it: the
/// names it imports and the types, traits and submodules it declares,
/// never what the implementation adds there.
pub(super) fn interface_env(env: &Env, scope: &ModPath, sig: &Sig) -> Result<Env> {
    let mut imports: LPooled<AHashSet<&str>> = LPooled::take();
    let mut declared: LPooled<AHashSet<&str>> = LPooled::take();
    let mut declared_mods: LPooled<AHashSet<&str>> = LPooled::take();
    for si in sig.items.iter() {
        match &si.kind {
            SigKind::Use { names, .. } => {
                for item in names.iter() {
                    if !item.is_glob() {
                        imports.extend(item.bound_name());
                    }
                }
            }
            SigKind::TypeDef(td) => {
                declared.insert(td.name.as_str());
            }
            SigKind::Trait(t) => {
                declared.insert(t.name.as_str());
                declared_mods.insert(t.name.as_str());
            }
            SigKind::Module(m) => {
                declared_mods.insert(m.as_str());
            }
            SigKind::Bind(_) | SigKind::Impl(_) => (),
        }
    }
    let base = env.interface_view(
        scope,
        |k| imports.contains(k),
        |_| false,
        |n| declared.contains(n),
        |m| declared_mods.contains(m),
    );
    // CR claude for claude: [bug/low] `base` holds none of the interface's globs, so a
    // glob whose path goes through what another glob brings finds no module: `use
    // super::m::*; use sub::*`, where `m` declares `sub`, is refused in a `.gxi` with
    // "use: no module `sub` in scope", and a block takes the same two lines. `bind_sig`
    // has installed both by here. Keep what each statement installed beside its place
    // in `ScopeNames::installed` and read it here, in place of resolving the path again.
    // probe: design/review-2026-12-26/repro/fix27-f-01-interface-glob-through-glob.sh
    // (fix27-f-01)
    let mut globs: LPooled<Vec<Glob>> = LPooled::take();
    for si in sig.items.iter() {
        if let SigKind::Use { names, .. } = &si.kind {
            for item in names.iter() {
                if item.is_glob()
                    && let Some(g) = use_glob(&base, scope, item)?
                {
                    globs.push(g);
                }
            }
        }
    }
    Ok(env.interface_view(
        scope,
        |k| imports.contains(k),
        |g| globs.contains(g),
        |n| declared.contains(n),
        |m| declared_mods.contains(m),
    ))
}

/// Refuse a name the interface item `si` writes that the interface
/// neither imports nor declares: each resolves in `view`
/// ([`interface_env`]) alone, which fills its cell. `val` is a `val`
/// item's declared type; `impl_def` is `bind_sig`'s recorded `ImplDef`.
fn check_interface_names(
    view: &Env,
    scope: &ModPath,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
) -> Result<()> {
    interface_types(view, scope, si, val, impl_def, &mut |t, is_bound| {
        t.resolve_names_only_in(view)?;
        if is_bound {
            t.check_bound(view)?;
        } else {
            if let Some(name) = t.trait_as_type(view) {
                bail!(
                    "trait {name} used as a type: a trait is a bound — write it as a \
                     parameter's type (`fn(x: {name})`) or a quantifier's \
                     (`fn<'a: {name}>`)"
                )
            }
            let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            t.reached_cells(&mut cells);
            for tv in cells.values() {
                for c in tv.cell_above().iter() {
                    c.check_bound(view)?;
                }
            }
            if t.has_scheme() {
                let mut seen = PinnedNodeSet::new();
                // CR claude for claude: [bug/low] This recurses through each bound of a
                // scheme variable with no ensure_sufficient. The variables of a val can
                // bound one another in a chain as long as the text, so `val f: fn<'a0:
                // 'a1, 'a1: 'a2, ..>(x: 'a0) -> i64` with 300000 bounds overflows the
                // stack and aborts --check, where the same bounds on a lambda check.
                // Wrap the body in ensure_sufficient. probe:
                // design/review-2026-12-26/repro/x-stack-scheme-bounds-overflow.sh
                // (x-stack-07)
                fn check_scheme_bounds(
                    view: &Env,
                    t: &Type,
                    seen: &mut PinnedNodeSet,
                ) -> Result<()> {
                    if t.is_tvar_free() {
                        return Ok(());
                    }
                    match t {
                        Type::Scheme(sr) => {
                            if seen.insert_id(sr.slot_addr()) {
                                for c in sr.bounds().iter() {
                                    c.check_bound(view)?;
                                    check_scheme_bounds(view, c, seen)?;
                                }
                            }
                            Ok(())
                        }
                        t if !seen.visit_node(t) => Ok(()),
                        t => {
                            let mut err = Ok(());
                            t.for_each_child(&mut |c| {
                                if err.is_ok() {
                                    err = check_scheme_bounds(view, c, seen);
                                }
                            });
                            err
                        }
                    }
                }
                check_scheme_bounds(view, t, &mut seen)?;
            }
        }
        Ok(())
    })
    .map_err(|e| told_self_target(e, si))
}

/// Refuse any name the interface item `si` writes that resolves to a
/// different type or trait in `body_env` than in `view` (`interface_env`):
/// whether shadowed by the body's own `type`, `use`, glob, or private `mod`,
/// a name is one type throughout a module.
fn check_one_meaning(
    view: &Env,
    body_env: &Env,
    scope: &ModPath,
    sig: &Sig,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
    nodes: &[Node],
) -> Result<()> {
    let from_sig = |e: &Expr| sig.items.iter().any(|s| Arc::ptr_eq(&e.ori, &s.ori));
    let own_typedef = |name: &ModPath| {
        let n = Path::basename(&name.0).filter(|_| Path::levels(&name.0) == 1)?;
        nodes.iter().map(|node| node.spec()).find(|e| {
            !from_sig(e)
                && matches!(&e.kind, ExprKind::TypeDef(td) if td.name.as_str() == n)
        })
    };
    let shadow_site = |name: &ModPath| {
        let single = Path::basename(&name.0).filter(|_| Path::levels(&name.0) == 1);
        let lead = Path::parts(&name.0).next();
        nodes.iter().map(|n| n.spec()).find(|e| {
            if from_sig(e) {
                return false;
            }
            match &e.kind {
                ExprKind::Use { names, .. } => names.iter().any(|item| {
                    item.is_glob()
                        || item.bound_name().is_some_and(|b| {
                            single.is_some_and(|s| b == s) || lead.is_some_and(|l| b == l)
                        })
                }),
                ExprKind::Module { name: m, .. } => lead.is_some_and(|l| m.as_str() == l),
                ExprKind::Trait(t) => single.is_some_and(|s| t.name.as_str() == s),
                _ => false,
            }
        })
    };
    interface_types(view, scope, si, val, impl_def, &mut |t, _| {
        let mut res = Ok(());
        t.for_each_written_name(&mut |tr| {
            if res.is_err() || tr.scope != *scope {
                return;
            }
            let view_hit = match view.resolve_type_name(&tr.scope, &tr.name) {
                Ok(Some(h)) => h,
                Ok(None) => return,
                Err(e) => {
                    res = Err(e);
                    return;
                }
            };
            let Ok(Some(body_hit)) = body_env.resolve_type_name(&tr.scope, &tr.name) else {
                return;
            };
            let same = match (&view_hit, &body_hit) {
                (TypeName::Def(dv), TypeName::Def(db)) => {
                    dv.def_key() == db.def_key()
                        || same_typedef_decl(view, dv, body_env, db, &tr.name)
                        || (dv.canonical_scope() == scope
                            && db.canonical_scope() == scope
                            && matches!(
                                (dv.typ(), db.typ()),
                                (Type::Abstract { id: a, .. }, Type::Abstract { id: b, .. })
                                    if a == b
                            ))
                }
                (TypeName::Trait(tv), TypeName::Trait(tb)) => tv == tb,
                _ => false,
            };
            if !same {
                res = if let Some(e) = own_typedef(&tr.name) {
                    Err(anyhow!(
                        "type {0} is this module's own, and the module's interface writes \
                         {0} for another type: a name is one type throughout a module, so \
                         give this one another name",
                        tr.name
                    )
                    .at(e))
                } else {
                    let err = anyhow!(
                        "{0} means one type in this module's interface and another in its \
                         implementation: a name is one type throughout a module, so give \
                         the implementation's another name",
                        tr.name
                    );
                    Err(match shadow_site(&tr.name) {
                        Some(e) => err.at(e),
                        None => err,
                    })
                };
            }
        });
        res
    })
}

/// A refused name written outside the item `si`, before it or in another
/// source, is the target of the impl the interface sits in, which the
/// item's `self` was read as: say so, and that the interface imports it.
fn told_self_target(e: anyhow::Error, si: &SigItem) -> anyhow::Error {
    let Some(u) = e.downcast_ref::<UnresolvableRef>() else { return e };
    let (Some(pos), Some(ori)) = (u.pos, u.ori.as_ref()) else { return e };
    if **ori == *si.ori && pos >= si.pos {
        return e;
    }
    let told = format_compact!(
        "{} is the impl's type, which `self` reads in this signature; the signature \
         sees only the names it imports, so it must `use` {}",
        u.name,
        u.name
    );
    Told::over(e, &told)
}

/// `f` over each type the interface item `si` writes, as `view`
/// ([`interface_env`]) holds it; `val` is a `val` item's declared type,
/// `impl_def` is `bind_sig`'s recorded `ImplDef`, and the second callback
/// argument is `true` in bound position and `false` in type position.
fn interface_types(
    view: &Env,
    scope: &ModPath,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
    f: &mut impl FnMut(&Type, bool) -> Result<()>,
) -> Result<()> {
    match &si.kind {
        SigKind::Bind(_) => val.map_or(Ok(()), |t| f(t, false)),
        SigKind::TypeDef(td) => {
            let Some(def) =
                view.lexical.typedefs.get(scope).and_then(|m| m.get(td.name.as_str()))
            else {
                return Ok(());
            };
            for (_, c) in def.params().iter() {
                c.as_ref().map_or(Ok(()), |c| f(c, true))?
            }
            f(def.typ(), false)?;
            match (&td.body, &def.rep) {
                (TypeDefBody::Abstract(None), _) | (_, None) => Ok(()),
                (_, Some(rep)) => f(rep, false),
            }
        }
        SigKind::Trait(t) => {
            let Some(id) =
                view.lexical.traits.get(scope).and_then(|m| m.get(t.name.as_str()))
            else {
                return Ok(());
            };
            let def = view.trait_def(*id).expect("a declared trait's def");
            def.methods.iter().try_for_each(|m| f(&Type::Fn(m.typ.clone()), false))
        }
        SigKind::Impl(im) => {
            if view.lookup_trait(scope, &im.trait_name)?.is_none() {
                bail!("no trait `{}` in the interface's scope", im.trait_name)
            }
            match impl_def {
                Some(def) => {
                    f(&def.target, false)?;
                    for sr in def.params.iter() {
                        for c in sr.bounds().iter() {
                            f(c, true)?;
                        }
                    }
                    Ok(())
                }
                None => {
                    f(&im.target.scope_refs(scope), false)?;
                    im.constraints
                        .iter()
                        .try_for_each(|(_, c)| f(&c.scope_refs(scope), true))
                }
            }
        }
        SigKind::Module(_) | SigKind::Use { .. } => Ok(()),
    }
}

/// The bindings `bind_sig` made at the module's own scope.
pub(super) fn sig_binds(env: &Env, scope: &Scope) -> Map<CompactString, BindId> {
    env.lexical.binds.get(&scope.lexical).cloned().unwrap_or_default()
}

/// Each binding of the body that implements an interface `val`: the
/// index of its `let` in `nodes`, the binding, and the interface's
/// binding of its name.
fn implemented_vals(
    env: &Env,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) -> LPooled<Vec<(usize, BindId, BindId)>> {
    let mut vals: LPooled<Vec<(usize, BindId, BindId)>> = LPooled::take();
    if sig_binds.is_empty() {
        return vals;
    }
    let binds = || {
        nodes.iter().enumerate().filter_map(|(i, n)| Some((i, n.downcast_ref::<Bind>()?)))
    };
    // a name a later `let` shadows is not the one the interface exports
    let mut effective: LPooled<AHashMap<CompactString, BindId>> = LPooled::take();
    for (_, bind) in binds() {
        bind.pattern.ids(&mut |id| {
            if let Some(b) = env.by_id.get(&id) {
                effective.insert(b.name.clone(), id);
            }
        });
    }
    for (i, bind) in binds() {
        bind.pattern.ids(&mut |id| {
            let Some(b) = env.by_id.get(&id) else { return };
            if effective.get(&b.name) == Some(&id)
                && let Some(outer) = sig_binds.get(&b.name)
                && env.by_id.contains_key(outer)
            {
                vals.push((i, id, *outer))
            }
        });
    }
    vals
}

/// The type of `inner`, a binding of the `let` `bind` implementing a
/// `val`: a single name's type is the whole pattern's.
fn implementation_type<'a>(bind: &'a Bind, inner: &'a crate::env::Bind) -> &'a Type {
    match bind.pattern.single_bind_id() {
        Some(_) => bind.typ(),
        None => &inner.typ,
    }
}

/// Join each implemented `val` with the binding implementing it before
/// the body's check resolves a call through either: a `<-` compiled
/// before the module's check, the root's or the body's own, is a write
/// to both.
pub(super) fn join_implemented_vals(
    ctx: &mut CompileCtx,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) {
    for (_, inner, outer) in implemented_vals(&ctx.env, sig_binds, nodes).drain(..) {
        ctx.join_interface_pair(inner, outer)
    }
}

/// Check the implementation against `sig`, adding the proxies it links;
/// their references are recorded once every item matched, and a refused
/// check adds none.
pub(super) fn check_sig(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    proxy: &mut Vec<Proxy>,
    scope: &Scope,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: &Env,
    nodes: &[Node],
) -> Result<()> {
    let _profile = profile::phase(Phase::ModuleSignature);
    let first_proxy = proxy.len();
    if let Err(e) =
        check_sig_items(ctx, proxy, scope, sig, sig_binds, sig_impls, body_env, nodes)
    {
        proxy.truncate(first_proxy);
        return Err(e);
    }
    for p in proxy[first_proxy..].iter() {
        ctx.record_ref(p.inner, top_id);
        ctx.record_ref(p.outer, top_id);
        p.join(ctx);
    }
    Ok(())
}

/// What the interface `sig` of the names at `scope` states by itself,
/// whatever implements it: each `val`'s variables stand inside a
/// function type, each name an item writes is one the interface imports
/// or declares, `nodes` redefine none of its types and traits or shadow
/// names it writes, and every declared `impl` has implementations for
/// all of its supertraits.
pub(super) fn check_sig_decls(
    env: &Env,
    scope: &ModPath,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: Option<&Env>,
    nodes: &[Node],
) -> Result<()> {
    let view = interface_env(env, scope, sig)?;
    let mut impl_idx = 0usize;
    for si in sig.items.iter() {
        let val = match &si.kind {
            SigKind::Bind(BindSig { name, .. }) => sig_binds
                .get(name.name.as_str())
                .and_then(|id| env.by_id.get(id))
                .map(|b| &b.typ),
            _ => None,
        };
        let impl_def = match &si.kind {
            SigKind::Impl(_) => {
                let d = sig_impls.get(impl_idx).map(|a| &**a);
                impl_idx += 1;
                d
            }
            _ => None,
        };
        check_redefinition(scope, si, nodes)
            .and_then(|()| check_interface_names(&view, scope, si, val, impl_def))
            .placed(&si.ori, si.pos)?;
    }
    debug_assert_eq!(impl_idx, sig_impls.len());
    check_val_variables(&view, sig, sig_binds)?;
    if let Some(body_env) = body_env {
        let mut impl_idx = 0usize;
        for si in sig.items.iter() {
            let val = match &si.kind {
                SigKind::Bind(BindSig { name, .. }) => sig_binds
                    .get(name.name.as_str())
                    .and_then(|id| env.by_id.get(id))
                    .map(|b| &b.typ),
                _ => None,
            };
            let impl_def = match &si.kind {
                SigKind::Impl(_) => {
                    let d = sig_impls.get(impl_idx).map(|a| &**a);
                    impl_idx += 1;
                    d
                }
                _ => None,
            };
            check_one_meaning(&view, body_env, scope, sig, si, val, impl_def, nodes)
                .placed(&si.ori, si.pos)?;
        }
    }
    for im in sig_impls.iter() {
        let trait_def = env.trait_def(im.trait_id).expect("bound by bind_sig");
        traits::check_supertraits_implemented(env, &trait_def, im)
            .placed(&im.ori, im.pos)?;
    }
    Ok(())
}

fn check_sig_items(
    ctx: &mut CompileCtx,
    proxy: &mut Vec<Proxy>,
    scope: &Scope,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: &Env,
    nodes: &[Node],
) -> Result<()> {
    check_sig_decls(
        &ctx.env,
        &scope.lexical,
        sig,
        sig_binds,
        sig_impls,
        Some(body_env),
        nodes,
    )?;
    let mut has_bind: LPooled<AHashSet<CompactString>> = LPooled::take();
    for (i, id, proxy_id) in implemented_vals(&ctx.env, sig_binds, nodes).drain(..) {
        let n = &nodes[i];
        let checked = || -> Result<CompactString> {
            let bind = n.downcast_ref::<Bind>().expect("an implemented val's let");
            let (Some(inner), Some(proxy_bind)) =
                (ctx.env.by_id.get(&id), ctx.env.by_id.get(&proxy_id))
            else {
                bail!("BUG: an implemented val's binding is gone")
            };
            let typ = implementation_type(bind, inner);
            check_val(ctx, id, &inner.name, &proxy_bind.typ, typ)?;
            Ok(inner.name.clone())
        };
        let name = checked().at(n.spec())?;
        proxy.push(Proxy { inner: id, outer: proxy_id, private_inner: true });
        if ctx.env.ide.is_lsp() {
            ctx.env.push_sig_link(SigImplLink {
                scope: scope.lexical.clone(),
                name: name.clone(),
                sig_id: proxy_id,
                impl_id: id,
            });
        }
        has_bind.insert(name);
    }
    let mut impl_idx = 0usize;
    for si in sig.items.iter() {
        let at = |e: anyhow::Error| e.placed(&si.ori, si.pos);
        let missing = (|| -> Result<bool> { Ok(match &si.kind {
            SigKind::Bind(BindSig { name, .. }) => !has_bind.contains(name.name.as_str()),
            SigKind::Impl(im) => {
                let sig_decl = &sig_impls[impl_idx];
                impl_idx += 1;
                let mut fulfilled = nodes.iter().filter_map(|n| {
                    n.downcast_ref::<traits::Impl>().filter(|i| {
                        i.fulfils
                            .as_ref()
                            .is_some_and(|f| f.matches_declared(sig_decl))
                    })
                });
                match (fulfilled.next(), fulfilled.next()) {
                    (None, _) => true,
                    (Some(first), Some(dup)) => {
                        let other = if first.spec().ori.source == dup.spec().ori.source {
                            format_compact!("{}", first.spec().pos)
                        } else {
                            format_compact!(
                                "{} in {}",
                                first.spec().pos,
                                first.spec().ori.source
                            )
                        };
                        return Err(anyhow!(
                            "impl {} for {} is implemented twice (first at {other})",
                            im.trait_name,
                            sig_decl.target,
                        )
                        .at(dup.spec()));
                    }
                    (Some(i), None) => {
                        let declared = &i.fulfils.as_ref().unwrap().entry;
                        let trait_def = ctx
                            .env
                            .trait_def(sig_decl.trait_id)
                            .expect("bound by bind_sig");
                        check_impl_head(
                            &ctx.env,
                            &im.trait_name,
                            &sig_decl.target,
                            &head_sig(sig_decl),
                            &i.def,
                        )
                        .at(i.spec())?;
                        for (name, outer) in declared.methods.into_iter() {
                            let (inner, private_inner) = match i.def.methods.get(name) {
                                Some(id) => (*id, true),
                                None => {
                                    let default = trait_def
                                        .methods
                                        .iter()
                                        .find(|m| m.name.as_str() == name.as_str())
                                        .and_then(|m| m.default);
                                    match default {
                                        Some(id) => (id, false),
                                        None => bail!(
                                            "impl {} for {} does not implement {name}",
                                            im.trait_name,
                                            sig_decl.target
                                        ),
                                    }
                                }
                            };
                            proxy.push(Proxy { inner, outer: *outer, private_inner });
                        }
                        false
                    }
                }
            }
            SigKind::TypeDef(sig_td) => {
                push_type_sig_link(ctx, &scope.lexical, si, sig_td, nodes);
                false
            }
            SigKind::Trait(_) | SigKind::Module(_) | SigKind::Use { .. } => false,
        }) })()
        .map_err(at)?;
        if missing {
            return Err(at(anyhow!("sig item {si} is missing an implementation")));
        }
    }
    debug_assert_eq!(impl_idx, sig_impls.len());
    Ok(())
}

fn push_type_sig_link(
    ctx: &CompileCtx,
    scope: &ModPath,
    si: &SigItem,
    sig_td: &TypeDefExpr,
    nodes: &[Node],
) {
    if !ctx.env.ide.is_lsp() {
        return;
    }
    let impl_spec = nodes.iter().map(|n| n.spec()).find(|e| {
        !Arc::ptr_eq(&e.ori, &si.ori)
            && matches!(&e.kind, ExprKind::TypeDef(td) if td.name == sig_td.name)
    });
    if let Some(e) = impl_spec {
        let ExprKind::TypeDef(td) = &e.kind else { unreachable!() };
        ctx.env.push_type_sig_link(TypeSigImplLink {
            scope: scope.clone(),
            name: sig_td.name.name.as_str().into(),
            sig_pos: sig_td.name.pos_or(si.pos),
            sig_ori: si.ori.clone(),
            impl_pos: td.name.pos_or(e.pos),
            impl_ori: e.ori.clone(),
        });
    }
}

/// A script's interface over its names at `scope` and its statements
/// `nodes`, once it compiled: each `val` is the binding of its name
/// there, of a type that matches the declaration; each declared impl is
/// implemented, under the declared head; and the script's own types and
/// traits agree with the declared ones, as a module's do (the
/// interface's others were spliced into the script).
pub fn check_script_sig(
    ctx: &CompileCtx,
    sig: &Sig,
    scope: &ModPath,
    nodes: &[Node],
) -> Result<()> {
    let view = interface_env(&ctx.env, scope, sig)?;
    for si in sig.items.iter() {
        let at = |e: anyhow::Error| e.placed(&si.ori, si.pos);
        let missing = || at(anyhow!("sig item {si} is missing an implementation"));
        if !matches!(si.kind, SigKind::Bind(_)) {
            check_interface_names(&view, scope, si, None, None).map_err(at)?;
            check_one_meaning(&view, &ctx.env, scope, sig, si, None, None, nodes)
                .map_err(at)?;
        }
        match &si.kind {
            SigKind::Bind(BindSig { name, typ: declared }) => {
                let bind = ctx
                    .env
                    .lexical
                    .binds
                    .get(scope)
                    .and_then(|m| m.get(name.name.as_str()))
                    .and_then(|id| ctx.env.by_id.get(id));
                let Some(bind) = bind else { return Err(missing()) };
                let declared = declared
                    .scope_refs(scope)
                    .rewrite_declared_args(&view)
                    .map_err(at)?;
                check_val_variable(&view, &name.name, &declared).map_err(at)?;
                if let Type::Fn(ft) = &declared {
                    ft.generalize(0)
                }
                let declared = crate::typ::SchemeGraph::seal_declared(&declared);
                check_interface_names(&view, scope, si, Some(&declared), None)
                    .map_err(at)?;
                check_one_meaning(
                    &view,
                    &ctx.env,
                    scope,
                    sig,
                    si,
                    Some(&declared),
                    None,
                    nodes,
                )
                .map_err(at)?;
                bind.typ.seed_refs(&ctx.env);
                check_val(ctx, bind.id, name.name.as_str(), &declared, &bind.typ)
                    .context(ParserContext { ori: bind.ori.clone(), pos: bind.pos })?;
                // the language server sees the val as a module's: a binding
                // of its own, with its doc, linked to the script's
                if ctx.env.ide.is_lsp() {
                    declared.record_ide_refs(&ctx.env, scope);
                    let sig = crate::env::Bind {
                        id: BindId::new(),
                        typ: declared.clone(),
                        doc: si.doc.0.clone(),
                        scope: scope.clone(),
                        name: name.name.as_str().into(),
                        pos: name.pos_or(si.pos),
                        ori: si.ori.clone(),
                        binder: None,
                        mutable: false,
                    };
                    let link = SigImplLink {
                        scope: scope.clone(),
                        name: sig.name.clone(),
                        sig_id: sig.id,
                        impl_id: bind.id,
                    };
                    ctx.env.with_ide(|ide| ide.binds.push(sig));
                    ctx.env.push_sig_link(link);
                }
            }
            SigKind::Impl(im) => {
                let tid = match view.lookup_trait(scope, &im.trait_name) {
                    Ok(Some(tid)) => tid,
                    Ok(None) => return Err(missing()),
                    Err(e) => return Err(at(e)),
                };
                let trait_def = ctx.env.trait_def(tid).expect("a trait's def");
                let (st, sp) =
                    traits::impl_head(&view, scope, &trait_def, im, true).map_err(at)?;
                st.seed_refs(&view);
                for sr in sp.iter() {
                    Type::Scheme(sr.clone()).seed_refs(&view);
                }
                let Some(entry) = ctx.env.impl_entry(tid, &st).map_err(at)? else {
                    return Err(missing());
                };
                check_impl_head(
                    &ctx.env,
                    &im.trait_name,
                    &st,
                    &impl_sig(&st, &sp),
                    &entry,
                )
                .map_err(at)?;
            }
            SigKind::TypeDef(sig_td) => {
                check_redefinition(scope, si, nodes).map_err(at)?;
                push_type_sig_link(ctx, scope, si, sig_td, nodes);
            }
            SigKind::Trait(_) => check_redefinition(scope, si, nodes).map_err(at)?,
            SigKind::Module(_) | SigKind::Use { .. } => (),
        }
    }
    Ok(())
}

/// When `typecheck0` fails on a body val whose spliced signature references a
/// type that the body shadows under the same name, explain that the two names
/// refer to different definitions.
pub(super) fn shadowed_declared_val_note(
    body_env: &Env,
    declared_vals: &AHashMap<ExprId, (ArcStr, Type)>,
    err: &anyhow::Error,
) -> Option<CompactString> {
    let full = format_compact!("{err:#}");
    if full.contains("different definitions") {
        return None;
    }
    let leaf = format_compact!("{}", err.root_cause());
    let (lhs, rhs) = leaf.split_once("does not contain")?;
    fn walk(
        body_env: &Env,
        t: &Type,
        lhs: &str,
        rhs: &str,
        seen: &mut PinnedNodeSet,
    ) -> Option<CompactString> {
        ensure_sufficient(|| {
            if !seen.visit_node(t) {
                return None;
            }
            if let Type::Ref(r) = t {
                let short = Path::basename(&*r.name.0).unwrap_or(&*r.name.0);
                if lhs.contains(short)
                    && rhs.contains(short)
                    && let Some(d_sig) = r.resolve_in(body_env)
                    && let Some(d_body) =
                        body_env.lookup_typedef(&r.scope, &r.name).ok().flatten()
                    && !same_typedef_decl(body_env, &d_sig, body_env, &d_body, &r.name)
                {
                    let s0 = describe_def(body_env, &r.name, d_sig.canonical_scope());
                    let s1 = describe_def(body_env, &r.name, d_body.canonical_scope());
                    return Some(format_compact!(
                        "the two {} are different definitions ({s0} and {s1})",
                        r.name
                    ));
                }
            }
            let mut found = None;
            t.for_each_child(&mut |c| {
                if found.is_none() {
                    found = walk(body_env, c, lhs, rhs, seen);
                }
            });
            found
        })
    }
    let mut seen = PinnedNodeSet::new();
    for (name, decl_typ) in declared_vals.values() {
        if full.contains(&*format_compact!("val {name} is declared"))
            && let Some(note) = walk(body_env, decl_typ, lhs, rhs, &mut seen)
        {
            return Some(note);
        }
    }
    None
}

/// Fill the resolution cell of every `Type::Ref` reachable from `t` that
/// `check_sig` will read outside the body's env: every closed reference and
/// every open reference whose definition in `body_env` differs from what
/// `check_env` resolves, recursing into filled private definitions' parameter
/// bounds and bodies.
fn seed_body_refs(
    body_env: &Env,
    check_env: &Env,
    t: &Type,
    seen_nodes: &mut PinnedNodeSet,
    seen_cells: &mut AHashSet<usize>,
) {
    ensure_sufficient(|| {
        if !seen_nodes.visit_node(t) {
            return;
        }
        match t {
            Type::Ref(tr) if seen_cells.insert(tr.cell_addr()) => {
                let closed = tr.params.iter().all(|p| p.tvar_free());
                let body_def =
                    body_env.lookup_typedef(&tr.scope, &tr.name).ok().flatten();
                let check_def =
                    check_env.lookup_typedef(&tr.scope, &tr.name).ok().flatten();
                let visible_outside = match (&body_def, &check_def) {
                    (Some(b), Some(c)) => {
                        same_typedef_decl(body_env, b, check_env, c, &tr.name)
                    }
                    (None, None) => {
                        body_env.lookup_trait(&tr.scope, &tr.name).ok().flatten()
                            == check_env.lookup_trait(&tr.scope, &tr.name).ok().flatten()
                    }
                    _ => false,
                };
                if closed || !visible_outside {
                    if let Some(r) = tr.resolve_in(body_env) {
                        if !visible_outside {
                            if let Some(td) = find_typedef(body_env, &r, &tr.name) {
                                for (_, c) in td.params().iter() {
                                    if let Some(c) = c {
                                        seed_body_refs(
                                            body_env, check_env, c, seen_nodes,
                                            seen_cells,
                                        );
                                    }
                                }
                            }
                            seed_body_refs(
                                body_env,
                                check_env,
                                r.typ(),
                                seen_nodes,
                                seen_cells,
                            );
                        }
                    } else {
                        let _ = tr.resolve_only_in(body_env);
                    }
                }
            }
            Type::TVar(tv) => {
                if let Some(b) = tv.binding() {
                    seed_body_refs(body_env, check_env, &b, seen_nodes, seen_cells);
                }
                for c in tv.cell_above().iter() {
                    seed_body_refs(body_env, check_env, c, seen_nodes, seen_cells);
                }
                for l in tv.cell_lower().iter() {
                    seed_body_refs(body_env, check_env, l, seen_nodes, seen_cells);
                }
            }
            _ => (),
        }
        t.for_each_child(&mut |c| {
            seed_body_refs(body_env, check_env, c, seen_nodes, seen_cells)
        });
    })
}

pub(super) fn seed_module_body_refs(
    body_env: &Env,
    check_env: &Env,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) {
    let mut seen_nodes = PinnedNodeSet::new();
    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
    for n in nodes.iter() {
        seed_body_refs(body_env, check_env, n.typ(), &mut seen_nodes, &mut seen_cells);
    }
    for (_, id, _) in implemented_vals(body_env, sig_binds, nodes).drain(..) {
        if let Some(b) = body_env.by_id.get(&id) {
            seed_body_refs(body_env, check_env, &b.typ, &mut seen_nodes, &mut seen_cells);
        }
    }
}
