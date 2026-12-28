//! `trait` declarations and `impl` blocks.
//!
//! A trait declaration registers the trait and binds one dispatcher
//! per method under the trait's scope (`Read::read`); a call through a
//! dispatcher resolves by its `self` argument's type at typecheck1
//! (`CallSite::resolve_trait_call`). Default bodies and impl methods
//! compile as typed bindings in a block below the declaring module
//! with the trait's dispatchers glob-visible.

use super::{
    Block, Nop,
    bind::{Bind, lower_over_operands},
    callsite::{ArgKey, CallSite},
    coretraits::method_ftype,
    genn::SynthCall,
    lambda::{LambdaDef, MethodRequirement},
};
use crate::{
    AddrSet, BindId, CFlag, CompileCtx, DefAssertionKind, ExecCtx, Node, NodeView, Scope,
    SourcePosition, TagValue, TypArc, TypSlice, Update, bailat,
    env::{
        Env, Glob, ImplDef, Map, TraitDef, TraitMethodDef, TraitMethodRef,
        TraitMethodSig, scope_is_under,
    },
    expr::{
        ApplyExpr, At, Attr, BinOp, BindExpr, BindKind, Decorations, ErrorSite, Expr,
        ExprId, ExprKind, ImplExpr, ImplHead, LambdaBody, ModPath, ModuleKind, Origin,
        Pattern, SelectExpr, SigKind, StructurePattern, Told, TraitExpr, TraitMethod,
        WrittenAt,
        declared::{annotate_lambda, has_lambda_tail, method_sig_at},
    },
    ide::ModuleRefSite,
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    stack::ensure_sufficient,
    typ::{
        AbstractId, AmbiguousMember, CoreTrait, FnArgKind, FnArgType, FnType,
        ResolvedRef, RigidGroup, SchemeGraph, SchemeRef, TVar, TraitId, Type, TypeDefId,
        TypeRef, bounds, check_param_bounds_acyclic, seed_conjuncts, tvar::current_level,
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError, encode_varint},
    path::Path,
};
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::fmt::{Display, Write};
use triomphe::Arc;

/// A declared signature as parsed, scoped to the module declaring it
/// and written as any declared signature is (`rewrite_declared_args`),
/// its type names resolved: a lambda elsewhere takes these types as its
/// annotations, where the names they were written by may mean nothing.
/// `known` takes its variables by name.
pub(crate) fn scoped_sig(
    env: &Env,
    parsed: &FnType,
    scope: &ModPath,
    known: &mut AHashMap<ArcStr, TVar>,
) -> Result<FnType> {
    let parsed = Type::Fn(TypArc::new(parsed.scope_refs_named(scope, known)));
    parsed.seed_refs(env);
    match &parsed.rewrite_declared_args(env)? {
        Type::Fn(ft) => Ok((**ft).clone()),
        _ => unreachable!("a rewritten function type is a function type"),
    }
}

/// The declared signature of a trait method, scoped to the declaring
/// module and written as any declared signature is
/// (`rewrite_declared_args`), with `self` a trait-bounded quantifier
/// (rigid while a default body is checked).
pub(crate) fn method_sig(
    env: &Env,
    parsed: &FnType,
    tref: &Type,
    scope: &ModPath,
) -> Result<FnType> {
    let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    let ft = scoped_sig(env, parsed, scope, &mut known)?;
    if let Some(tv) = known.get("self") {
        tv.add_cell_constraint(tref.clone());
    }
    let mut quantifiers: LPooled<Vec<ArcStr>> = ft.quantifiers.iter().cloned().collect();
    if !quantifiers.iter().any(|q| &**q == "self") {
        quantifiers.push(literal!("self"));
    }
    let ft = FnType { quantifiers: Arc::from_iter(quantifiers.drain(..)), ..ft };
    match &crate::typ::SchemeGraph::seal_declared(&Type::Fn(TypArc::new(ft))) {
        Type::Fn(ft) => Ok((**ft).clone()),
        _ => unreachable!("a sealed function type is a function type"),
    }
}

/// Under a check by bounds, whether a method's body, whose binding holds
/// the scheme `made`, is the `declared` signature for whatever each of the
/// declaration's variables stands for: one instance of the body fits the
/// declaration with its variables held as constants. The variables the
/// body's check held as constants are the scheme's from here on.
fn fits_declared(ctx: &CompileCtx, made: &Type, declared: &Type) -> Result<()> {
    bounds::fits(&ctx.env, made, declared, current_level())
}

/// A trait method as the trait declares it: its signature
/// ([`method_sig`]) and what every body of it must be, the effect
/// assertions written above it.
pub(crate) fn method_decl(
    env: &Env,
    m: &TraitMethod,
    tref: &Type,
    scope: &ModPath,
    trait_name: &str,
    pos: SourcePosition,
) -> Result<TraitMethodSig> {
    if m.self_index.is_none()
        && CoreTrait::of_id(TraitId::of(scope, trait_name)).is_none()
    {
        bail!(
            "trait method {} takes no `self` argument, so no call can dispatch it: \
             only a core trait's method, which the runtime calls, may return `self` \
             alone",
            m.name.name
        )
    }
    if let Some(label) = m.typ.args.iter().find_map(|a| match &a.kind {
        FnArgKind::Labeled { name, default: Some(_) } => Some(name),
        _ => None,
    }) {
        bail!(
            "trait method {} cannot have defaulted label ?#{label}: trait methods do \
             not support defaulted labels (use a required label `#{label}`)",
            m.name.name
        )
    }
    let mut requires: SmallVec<[ArcStr; 2]> = SmallVec::new();
    for a in m.attrs.iter() {
        let kind = DefAssertionKind::from_name(&a.name)
            .filter(|k| matches!(k, DefAssertionKind::Pure | DefAssertionKind::Sync));
        if kind.is_none() || !a.args.is_empty() {
            bail!(
                "{a} on trait method {}: a method requires only #[pure] or #[sync]",
                m.name.name
            )
        }
        if requires.contains(&a.name) {
            bail!("{a} is written twice on trait method {}", m.name.name)
        }
        requires.push(a.name.clone());
    }
    Ok(TraitMethodSig {
        name: m.name.name.clone(),
        pos: m.name.pos_or(pos),
        typ: TypArc::new(method_sig(env, &m.typ, tref, scope)?),
        self_index: m.self_index,
        requires: Arc::from_iter(requires),
    })
}

/// `requires` as the attributes that assert it of a body.
fn required_attrs(requires: &[ArcStr]) -> impl Iterator<Item = Attr> + '_ {
    requires.iter().map(|name| Attr { name: name.clone(), args: Arc::from_iter([]) })
}

/// Refuse a non-lambda method value when the trait method requires `#[pure]`
/// or `#[sync]`, naming the method, the trait's requirement and the lambda to
/// write.
fn check_required_lambda(
    trait_name: &str,
    decl: &TraitMethodDef,
    value: &Expr,
    site: &Expr,
) -> Result<()> {
    if decl.requires.is_empty() || matches!(value.unparen().kind, ExprKind::Lambda(_)) {
        return Ok(());
    }
    let mut reqs = CompactString::new("");
    for (i, r) in decl.requires.iter().enumerate() {
        if i > 0 {
            reqs.push(' ');
        }
        let _ = write!(reqs, "#[{r}]");
    }
    let simple_ref = matches!(
        value.unparen().kind,
        ExprKind::Ref { .. } | ExprKind::StructRef { .. } | ExprKind::TupleRef { .. }
    );
    if simple_ref && decl.typ.vargs.is_none() {
        let mut params = CompactString::new("");
        let mut args = CompactString::new("");
        for (i, a) in decl.typ.args.iter().enumerate() {
            if i > 0 {
                params.push_str(", ");
                args.push_str(", ");
            }
            match &a.kind {
                FnArgKind::Positional { name: Some(n) } if &**n != "self" => {
                    params.push_str(n);
                    args.push_str(n);
                }
                FnArgKind::Positional { .. } => {
                    if i == 0 {
                        params.push('s');
                        args.push('s');
                    } else {
                        let _ = write!(params, "a{i}");
                        let _ = write!(args, "a{i}");
                    }
                }
                FnArgKind::Labeled { name, .. } => {
                    let _ = write!(params, "#{name}");
                    let _ = write!(args, "#{name}: {name}");
                }
            }
        }
        bailat!(
            site,
            "method {} of trait {trait_name} requires {reqs}, which checks a lambda \
             directly; write `|{params}| {}({args})`",
            decl.name,
            value.unparen()
        )
    }
    bailat!(
        site,
        "method {} of trait {trait_name} requires {reqs}, which checks a lambda \
         directly; write a lambda literal for {}",
        decl.name,
        decl.name
    )
}

/// Verify every `#[pure]` / `#[sync]` requirement of `methods` on the checked
/// lambda bound by `lookup`, siting any refusal at the method's expression.
/// Methods that get a prototype (`prototyped`) are judged here only by what
/// the definition's check proved (leaving unresolved trait calls to
/// `check_def_assertions` after prototype analysis).
fn check_method_assertions<'a>(
    ctx: &CompileCtx,
    trait_name: &str,
    methods: &[TraitMethodDef],
    require_def: bool,
    prototyped: &IntSet<BindId>,
    mut lookup: impl FnMut(&TraitMethodDef) -> Option<(BindId, &'a Expr)>,
) -> Result<()> {
    for method in methods.iter().filter(|m| !m.requires.is_empty()) {
        let Some((bind, site)) = lookup(method) else { continue };
        let Some(def) =
            ctx.bind_to_lambda.get(&bind).and_then(|v| v.downcast_ref::<LambdaDef>())
        else {
            if require_def {
                bailat!(site, "impl method {} has no checked definition", method.name);
            }
            continue;
        };
        let _ = def.trait_method.set(MethodRequirement::new(
            ArcStr::from(trait_name),
            method.name.clone(),
            &method.requires,
        ));
        let proven = prototyped.contains(&bind).then(|| *def.known_facts.lock());
        for name in method.requires.iter() {
            let kind = DefAssertionKind::from_name(name).expect("method requirement");
            if let Some(message) =
                crate::analysis::assertion_failure(kind, def, proven, ctx)
            {
                return Err(anyhow!(
                    "method {} of trait {trait_name} requires {message}",
                    method.name
                )
                .at(site));
            }
        }
    }
    Ok(())
}

/// The binding an impl provides for `m`, falling back to `m`'s default.
pub(super) fn method_bind_opt(m: &TraitMethodDef, im: &ImplDef) -> Option<BindId> {
    im.methods.get(m.name.as_str()).copied().or(m.default)
}

/// The binding an impl provides for `m`, falling back to `m`'s default.
fn method_bind(
    def: &TraitDef,
    m: &TraitMethodDef,
    im: &ImplDef,
    target: &Type,
) -> Result<BindId> {
    method_bind_opt(m, im).ok_or_else(|| {
        anyhow!(
            "impl {} for {target} has no method {} and the trait declares no default",
            def.name,
            m.name
        )
    })
}

/// A trait or impl is a global fact: one a function body declares, in a module
/// or an interface, would be registered by every compile of the body.
fn decl_outside_functions(
    env: &Env,
    lexical: &ModPath,
    what: &str,
    name: impl Display,
    why: &str,
) -> Result<()> {
    if let Some(load) = env.lexical.load.own.as_ref() {
        let ls: &str = load.scope();
        let inside = lexical
            .strip_prefix(ls)
            .is_some_and(|rest| Path::parts(rest).any(crate::is_fn_block));
        if !inside && Path::parts(ls).any(crate::is_fn_block) {
            bail!(
                "{what} {name} is in a dynamic module declared inside a function body; \
                 {why}, so loads of a module inside a function may not declare one \
                 (declare the module outside every function)"
            )
        }
    }
    if Path::parts(&**lexical).any(crate::is_fn_block) {
        bail!(
            "{what} {name} is in a function body; {why}, declare it outside every \
             function"
        )
    }
    Ok(())
}

pub(crate) fn trait_outside_functions(
    env: &Env,
    lexical: &ModPath,
    name: &str,
) -> Result<()> {
    decl_outside_functions(env, lexical, "trait", name, "a trait is declared once")
}

pub(crate) fn impl_outside_functions(
    env: &Env,
    lexical: &ModPath,
    trait_name: &ModPath,
) -> Result<()> {
    decl_outside_functions(
        env,
        lexical,
        "impl",
        trait_name,
        "an implementation is global",
    )
}

/// Peel bare (0-arg) `Type::Ref` aliases (and bound `TVar`s), leaving
/// applied refs like `Tree<i64>` intact.
fn peel_bare_aliases(env: &Env, t: &Type) -> Result<Option<Type>> {
    const MAX_HOPS: usize = 64;
    let Some(mut cur) = t.deref_cloned() else { return Ok(None) };
    let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
    for _ in 0..MAX_HOPS {
        match &cur {
            Type::Ref(tr) if tr.params.is_empty() => {
                if let Some(r) = tr.resolve_in(env) {
                    let key = r.def_key();
                    if seen.contains(&key) {
                        return Ok(Some(cur));
                    }
                    seen.push(key);
                }
                let next = cur.lookup_ref(env)?;
                if next == cur {
                    return Ok(Some(cur));
                }
                let Some(derefed) = next.deref_cloned() else { return Ok(None) };
                cur = derefed;
            }
            _ => return Ok(Some(cur)),
        }
    }
    Ok(Some(cur))
}

/// The constructor a constructor trait selects its implementation by,
/// and the receiver as one application of it. A union's constructor is
/// the one each member applies, as the check held each member to the
/// The constructor and whole type of a constructor-trait receiver, peeling
/// bare type aliases and collapsing a union of one constructor's applications
/// (produced when an open receiver cell or generic parameter collects multiple
/// applications of the same constructor).
pub(crate) fn receiver_constructor(env: &Env, t: &Type) -> Result<Option<(Type, Type)>> {
    let Some(cur) = peel_bare_aliases(env, t)? else { return Ok(None) };
    let Type::Set(ms) = &cur else {
        // CR claude for claude: [bug/medium] The build refuses constructor trait calls
        // the check accepts when the receiver is an applied alias. `app_split` splits a
        // named type by its name, so for `type Rows<'a> = Array<{id: i64, v: 'a}>` the
        // constructor here is `Rows<'_>`, no implementation matches it, and
        // `Collection::fold(rows, ..)` fails with "no implementation of Collection for
        // Rows<'_>". `type Opt<'a> = Array<['a, null]>` and `type M<'v, 'k> = Map<'k,
        // 'v>` fail the same way. The check tries the split by name, then unfolds the
        // alias (`relate_ref_app_left` in typ/sub.rs), and passes the call. The
        // converse fails too: an `impl W for P<'_>` with `P<'a> = Array<('a, i64)>`
        // passes the check for a receiver typed `Array<(i64, i64)>` and is not found
        // here. Choose the implementation by the check's rule (the one whose
        // constructor, applied, holds the receiver): where the constructor by name has
        // none, expand the alias and split again, and compare an implementation written
        // for an alias by its expansion. design/recursive_activations.md section 7
        // still says a name is decomposed and never expanded; correct it in the same
        // change. probe: design/review-2026-12-26/repro/t-sub-param-alias-receiver.gx
        // and t-sub-param-alias-impl.gx (t-sub-01)
        return Ok(Type::app_split(&cur, env)?.map(|(ctor, _)| (ctor, cur)));
    };
    let mut work: LPooled<Vec<Type>> = ms.iter().rev().cloned().collect();
    let mut ctor: Option<Type> = None;
    let mut held: LPooled<Vec<Type>> = LPooled::take();
    while let Some(m) = work.pop() {
        let Some(m) = peel_bare_aliases(env, &m)? else { return Ok(None) };
        match &m {
            Type::Bottom => continue,
            Type::Set(inner) => {
                work.extend(inner.iter().rev().cloned());
                continue;
            }
            _ => (),
        }
        let Some((c, x)) = Type::app_split(&m, env)? else { return Ok(None) };
        match &ctor {
            None => {
                ctor = Some(c);
                held.push(x);
            }
            Some(seen)
                if *seen == c
                    || (seen.decided_holds(env, &c)?
                        && c.decided_holds(env, seen)?) =>
            {
                held.push(x);
            }
            Some(_) => return Ok(None),
        }
    }
    Ok(ctor.and_then(|c| {
        let whole = c.fill_hole(&bounds::union_of(held.drain(..)))?;
        Some((c, whole))
    }))
}

/// A labeled default compiles at every call that leaves its label out:
/// a trait or impl it declares (directly or in a module signature) would
/// be registered by each.
pub(crate) fn impl_outside_defaults(default: &Expr) -> Result<()> {
    fn check(e: &Expr) -> Result<()> {
        ensure_sufficient(|| {
            match &e.kind {
                ExprKind::Impl(im) => {
                    return Err(anyhow!(
                        "impl {} is in a labeled argument's default; an implementation \
                         is global, declare it outside every function",
                        im.head.trait_name
                    ))
                    .at(e);
                }
                ExprKind::Trait(t) => {
                    return Err(anyhow!(
                        "trait {} is in a labeled argument's default; a trait is \
                         declared once, declare it outside every function",
                        t.name
                    ))
                    .at(e);
                }
                ExprKind::Module { value, .. } => {
                    let sig = match &**value {
                        ModuleKind::Dynamic { sig, .. } => Some(sig),
                        ModuleKind::Resolved { sig, .. } => sig.as_ref(),
                        ModuleKind::Unresolved { .. } => None,
                    };
                    if let Some(sig) = sig {
                        for si in sig.items.iter() {
                            match &si.kind {
                                SigKind::Trait(t) => {
                                    return Err(anyhow!(
                                        "trait {} is in a module signature inside a \
                                         labeled argument's default; a trait is declared \
                                         once, declare it outside every function",
                                        t.name
                                    ))
                                    .at(e);
                                }
                                SigKind::Impl(im) => {
                                    return Err(anyhow!(
                                        "impl {} is in a module signature inside a \
                                         labeled argument's default; an implementation \
                                         is global, declare it outside every function",
                                        im.trait_name
                                    ))
                                    .at(e);
                                }
                                _ => (),
                            }
                        }
                    }
                }
                _ => (),
            }
            let mut res = Ok(());
            e.for_each_child(&mut |c| {
                if res.is_ok() {
                    res = check(c);
                }
            });
            res
        })
    }
    check(default)
}

/// Whether `t` mentions `self`, in a bound its function type's header
/// declares too: a signature's `val` holds its quantifiers' bounds.
fn mentions_self(t: &Type) -> bool {
    t.mentions_self() || matches!(t, Type::Fn(ft) if ft.bound_mentions_self())
}

/// Whether a type `e` writes itself, never a child's, mentions `self`.
fn writes_self_itself(e: &Expr) -> bool {
    let mut found = false;
    e.map_written_types(&mut |t| {
        found |= mentions_self(t);
        None
    });
    found
}

/// Refuse a module inside a trait's default `e` whose signature writes
/// `self`, past a trait or impl (each has a `self` of its own): there
/// `self` is the trait's variable, which a signature cannot name.
fn default_module_sigs(e: &Expr) -> Result<()> {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Trait(_) | ExprKind::Impl(_) => Ok(()),
        ExprKind::Module { name, .. } if writes_self_itself(e) => bailat!(
            e,
            "the signature of module {name} writes `self`, which in a default is the \
             trait's type variable; a signature names only variables of its own: give \
             it one"
        ),
        ExprKind::Module { value, .. } => match &**value {
            ModuleKind::Dynamic { source, .. } => default_module_sigs(source),
            ModuleKind::Resolved { exprs, .. } => {
                for c in exprs.iter() {
                    default_module_sigs(c)?;
                }
                Ok(())
            }
            ModuleKind::Unresolved { .. } => Ok(()),
        },
        _ => {
            let mut res = Ok(());
            e.for_each_child(&mut |c| {
                if res.is_ok() {
                    res = default_module_sigs(c)
                }
            });
            res
        }
    })
}

/// An impl's method `e` with `self` read as the impl's `target` in every
/// type it writes, at every depth: in an impl `self` is its target, as in a
/// trait's default it is the trait's. A trait or impl nested inside has a
/// `self` of its own. The target's names are resolved first, as the head
/// reads them: a block inside the method that declares a type of one of
/// those names does not take it. A `type` names only its own parameters,
/// and a module's signature only its own variables, so one that writes
/// `self` is refused where the target holds the impl's.
fn self_as_target(e: &Expr, target: &Type, generic: bool, env: &Env) -> Result<Expr> {
    fn writes_self(e: &Expr) -> bool {
        ensure_sufficient(|| {
            let mut found = false;
            match &e.kind {
                ExprKind::Trait(_) | ExprKind::Impl(_) => (),
                ExprKind::Module { value, .. } => {
                    found = writes_self_itself(e);
                    match &**value {
                        ModuleKind::Dynamic { source, .. } => {
                            found = found || writes_self(source);
                        }
                        ModuleKind::Resolved { exprs, .. } => {
                            for c in exprs.iter() {
                                found = found || writes_self(c);
                            }
                        }
                        ModuleKind::Unresolved { .. } => (),
                    }
                }
                _ => {
                    found = writes_self_itself(e);
                    e.for_each_child(&mut |c| found = found || writes_self(c));
                }
            }
            found
        })
    }
    fn subst(
        e: &Expr,
        known: &AHashMap<ArcStr, Type>,
        generic: bool,
        res: &mut Result<()>,
    ) -> Expr {
        ensure_sufficient(|| {
            let mut m = match &e.kind {
                ExprKind::Module { name, value } => match &**value {
                    ModuleKind::Dynamic { sig, source } => {
                        let source = match writes_self(source) {
                            true => Arc::new(subst(source, known, generic, res)),
                            false => source.clone(),
                        };
                        let mut m = e.clone();
                        m.kind = ExprKind::Module {
                            name: name.clone(),
                            value: Arc::new(ModuleKind::Dynamic {
                                sig: sig.clone(),
                                source,
                            }),
                        };
                        m
                    }
                    _ => e.map_children(&mut |c| match writes_self(c) {
                        true => subst(c, known, generic, res),
                        false => c.clone(),
                    }),
                },
                _ => e.map_children(&mut |c| match writes_self(c) {
                    true => subst(c, known, generic, res),
                    false => c.clone(),
                }),
            };
            m.id = e.id;
            let mut sub = |t: &Type| {
                mentions_self(t).then(|| {
                    crate::typ::SchemeGraph::seal_declared(&t.replace_tvars(known))
                })
            };
            let Some(written) = m.map_written_types(&mut sub) else { return m };
            if generic && res.is_ok() {
                let target = &known["self"];
                match &e.kind {
                    ExprKind::TypeDef(td) => {
                        *res = Err(anyhow!(
                            "type {} writes `self`, which here is {target}, over the \
                             impl's type variables; a type definition names only its \
                             own parameters: give it one and apply it",
                            td.name.name,
                        ))
                        .at(e)
                    }
                    ExprKind::Module { name, .. } => {
                        *res = Err(anyhow!(
                            "the signature of module {name} writes `self`, which here \
                             is {target}, over the impl's type variables; a signature \
                             names only variables of its own: write the type out over \
                             its own variables",
                        ))
                        .at(e)
                    }
                    _ => (),
                }
            }
            written
        })
    }
    if !writes_self(e) {
        return Ok(e.clone());
    }
    target.for_each_written_name(&mut |tr| {
        let _ = tr.resolve_only_in(env);
    });
    let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    known.insert(literal!("self"), target.clone());
    let mut res = Ok(());
    let e = subst(e, &known, generic, &mut res);
    res.map(|()| e)
}

/// Whether a method's `value` reads a binding: past grouping parentheses
/// and a block's final expression, a name, or a field or tuple of what
/// reads one (the shapes that forward a scheme).
fn reads_binding(value: &Expr) -> bool {
    let mut e = value;
    loop {
        match &e.kind {
            ExprKind::Ref { .. } => break true,
            ExprKind::ExplicitParens(inner) => e = inner,
            ExprKind::StructRef { source, .. } | ExprKind::TupleRef { source, .. } => {
                e = source
            }
            ExprKind::Block { exprs } => match exprs.last() {
                Some(last) => e = last,
                None => break false,
            },
            _ => break false,
        }
    }
}

/// The annotation a method's `let` takes from the declared signature
/// where the method wrote none: `sig`, but for a `value` that reads a
/// binding ([`reads_binding`]). That one is typed as a `let` of the read
/// is, so it carries a generic binding's scheme, and [`implements`] holds
/// it to `sig`.
fn signature_of(value: &Expr, sig: &FnType) -> Option<Type> {
    (!reads_binding(value)).then(|| Type::Fn(TypArc::new(sig.clone())))
}

/// A method's written type holding a variable of its own beside a member
/// of a union it shares with the declaration's: the refusal of the
/// relation says what to annotate, which a method has no place for. The
/// method's variables are its own, even one named like the declaration's.
fn taker_refusal(e: &anyhow::Error) -> Option<anyhow::Error> {
    const REMEDY: &str = "a method's own variables are not the declaration's, even \
                          one named like it: leave the method's type unwritten, so \
                          its lambda takes the declared one, or write the member the value is";
    e.downcast_ref::<AmbiguousMember>().map(|a| anyhow!("{}: {REMEDY}", a.fact()))
}

/// Mark every `Bind` child under `root` whose single bound id is in `ids` so
/// its declared signature annotation stays rigid while checking its method body.
fn mark_rigid_binds(root: &mut Node, ids: &AHashSet<BindId>) {
    if ids.is_empty() {
        return;
    }
    if let Some(b) = root.downcast_mut::<super::bind::Bind>()
        && b.pattern.single_bind_id().is_some_and(|id| ids.contains(&id))
    {
        b.set_rigid_annotation();
        return;
    }
    root.for_each_child_mut(&mut |c| mark_rigid_binds(c, ids));
}

pub(crate) fn trait_ref(
    scope: &ModPath,
    name: &ArcStr,
    pos: SourcePosition,
    ori: &Arc<Origin>,
) -> Type {
    Type::Ref(TypArc::new(TypeRef::new(
        scope.clone(),
        ModPath::from([name.clone()]),
        TypSlice::from_iter([]),
        Some(pos),
        Some(ori.clone()),
    )))
}

#[derive(Debug)]
pub struct Trait {
    spec: Arc<Expr>,
    def: Arc<TraitDef>,
    defaults: Node,
    /// Present when this node holds only the pre-compiled default methods of a
    /// dynamic module's `sig` trait (its `TraitDef` and dispatchers belong to
    /// `Module::sig_decls`), storing the defaults' scope so reloads preserve
    /// its trait-dispatcher glob import across `clear_names_under`.
    sig_dscope: Option<ModPath>,
}

impl Trait {
    fn with(
        spec: Arc<Expr>,
        def: Arc<TraitDef>,
        defaults: Node,
        sig_dscope: Option<ModPath>,
    ) -> Node {
        Node::new(Self { spec, def, defaults, sig_dscope })
    }

    fn compile_defaults_block(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: &Arc<Expr>,
        scope: &Scope,
        t: &TraitExpr,
        def: &Arc<TraitDef>,
        top_id: ExprId,
    ) -> Result<(Node, ModPath)> {
        let dscope = scope.append_place("trait", spec, None);
        ctx.env.import_glob(&dscope.lexical, Glob::Module(def.path.clone()));
        let mut exprs: LPooled<Vec<Expr>> = LPooled::take();
        for (m, d) in t.methods.iter().zip(def.methods.iter()) {
            if let Some(body) = &m.default {
                check_required_lambda(&t.name, d, body, body)?;
                default_module_sigs(body)?;
                let sig = &d.typ;
                let b = BindExpr {
                    kind: BindKind::Plain,
                    pattern: StructurePattern::Bind(m.name.clone()),
                    typ: signature_of(body, sig),
                    value: annotate_lambda(body, sig, &[literal!("self")]),
                };
                let mut e = body.clone();
                e.id = ExprId::new();
                e.kind = ExprKind::Bind(Arc::new(b));
                e.dec = (!d.requires.is_empty()).then(|| {
                    Arc::new(Decorations {
                        attrs: Arc::from_iter(required_attrs(&d.requires)),
                        ..Decorations::default()
                    })
                });
                exprs.push(e);
            }
        }
        let exprs: Arc<[Expr]> = Arc::from_iter(exprs.drain(..));
        let defaults =
            Block::compile(ctx, flags, spec.clone(), &dscope, top_id, true, None, &exprs)
                .with_context(|| format!("in the default methods of trait {}", t.name))?;
        let mut defaults_by_name: LPooled<Vec<(CompactString, BindId)>> = LPooled::take();
        if let Some(binds) = ctx.env.lexical.binds.get(&dscope.lexical) {
            for (n, id) in binds.into_iter() {
                defaults_by_name.push((n.clone(), *id));
            }
        }
        ctx.env.set_trait_defaults(def.id, defaults_by_name.drain(..));
        Ok((defaults, dscope.lexical))
    }

    pub(crate) fn declare(
        ctx: &mut CompileCtx,
        spec: &Arc<Expr>,
        scope: &Scope,
        t: &TraitExpr,
    ) -> Result<Arc<TraitDef>> {
        let supers = supertraits(&ctx.env, &scope.lexical, t).at(spec)?;
        trait_outside_functions(&ctx.env, &scope.lexical, &t.name).at(spec)?;
        let tref = trait_ref(&scope.lexical, &t.name, spec.pos, &spec.ori);
        let mut sigs = t
            .methods
            .iter()
            .map(|m| method_decl(&ctx.env, m, &tref, &scope.lexical, &t.name, spec.pos))
            .collect::<Result<LPooled<Vec<_>>>>()
            .at(spec)?;
        ctx.env
            .deftrait(
                &scope.lexical,
                &t.name,
                &supers,
                t.sealed,
                sigs.drain(..),
                None,
                t.name.pos_or(spec.pos),
                spec.ori.clone(),
            )
            .at(spec)
    }

    pub(crate) fn compile_defaults(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        t: &TraitExpr,
        def: Arc<TraitDef>,
        top_id: ExprId,
    ) -> Result<Node> {
        let (defaults, _) =
            Self::compile_defaults_block(ctx, flags, &spec, scope, t, &def, top_id)?;
        // the node keeps its own declaration: deleting it removes the
        // dispatchers it minted, and the record only when it is the record
        Ok(Self::with(spec, def, defaults, None))
    }

    /// Compile only the default methods of a trait declared in a dynamic
    /// module's `sig`, in the `sig`'s env; `def` is already registered by
    /// `bind_sig`.
    pub(crate) fn compile_sig_defaults(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        t: &TraitExpr,
        def: Arc<TraitDef>,
        top_id: ExprId,
    ) -> Result<Node> {
        let (defaults, dscope) =
            Self::compile_defaults_block(ctx, flags, &spec, scope, t, &def, top_id)?;
        Ok(Self::with(spec, def, defaults, Some(dscope)))
    }
}

impl Trait {
    /// Whether the default of method `name` took its value's type
    /// ([`signature_of`]).
    fn default_reads_binding(&self, name: &str) -> bool {
        matches!(&self.spec.kind, ExprKind::Trait(t)
        if t.methods.iter().any(|m| {
            &*m.name.name == name && m.default.as_ref().is_some_and(reads_binding)
        }))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let def = Arc::<TraitDef>::decode(buf)?;
        let defaults = decode_node(ctx, buf)?;
        let sig_dscope = Option::<ModPath>::decode(buf)?;
        Ok(Self::with(spec, def, defaults, sig_dscope))
    }
}

impl Update for Trait {
    /// An instance checks this node as its definition's check did.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        _types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.defaults)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.defaults)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Trait, buf);
        self.spec.encode(buf)?;
        self.def.encode(buf)?;
        self.defaults.image_encode(buf)?;
        self.sig_dscope.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.defaults.update(ctx);
        TagValue::phantom_ref()
    }

    /// A default is held to its method's `#[pure]` or `#[sync]` whether
    /// or not an impl or a call takes it, as each impl's method is.
    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.defaults, self.defaults.typecheck1(ctx))?;
        let Some(record) = ctx.env.trait_def(self.def.id) else { return Ok(()) };
        let site_of = |name: &str| {
            if let ExprKind::Trait(t) = &self.spec.kind
                && let Some(body) = t
                    .methods
                    .iter()
                    .find(|tm| tm.name.name.as_str() == name)
                    .and_then(|tm| tm.default.as_ref())
            {
                return body;
            }
            &*self.spec
        };
        let empty = IntSet::default();
        check_method_assertions(
            ctx,
            &self.def.name,
            &record.methods,
            false,
            &empty,
            |m| Some((m.default?, site_of(&m.name))),
        )
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        // a default that took the declared signature ([`signature_of`])
        // decides none of its variables
        let mut took: LPooled<AHashSet<BindId>> = LPooled::take();
        if let Some(record) = ctx.env.trait_def(self.def.id) {
            for m in record.methods.iter() {
                if !self.default_reads_binding(&m.name)
                    && let Some(id) = m.default
                {
                    took.insert(id);
                }
            }
        }
        mark_rigid_binds(&mut self.defaults, &took);
        wrap!(self.defaults, self.defaults.typecheck0(ctx))?;
        if ctx.env.trait_def(self.def.id).is_some() {
            ctx.env.finalize_trait_methods(self.def.id).at(&self.spec)?;
        }
        let Some(record) = ctx.env.trait_def(self.def.id) else { return Ok(()) };
        // every written name in a method's signature must name something by
        // the check's end
        for m in record.methods.iter() {
            crate::defer_written_names(ctx, &Type::Fn(m.typ.clone()), &self.spec)?;
        }
        for m in record.methods.iter() {
            let Some(id) = m.default else { continue };
            let Some(bind) = ctx.env.by_id.get(&id) else { continue };
            let declared = Type::Fn(m.typ.clone());
            fits_declared(ctx, &bind.typ.clone(), &declared).map_err(|e| {
                let told = format_compact!(
                    "the default {} of trait {} does not implement the declared {declared}",
                    m.name,
                    self.def.name
                );
                Told::over(e, &told)
            })?
        }
        Ok(())
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.sig_dscope.is_some() {
            self.defaults.delete(ctx);
            return;
        }
        if ctx.env.lexical.load.own.is_none() {
            ctx.keep_trait(&self.def, std::iter::empty());
        }
        self.defaults.delete(ctx);
        for id in self.def.dispatchers() {
            ctx.delete_dispatcher(id)
        }
        ctx.env.undeftrait(&self.def);
    }

    /// A trait's identity is its scope and name: a reload's source cannot
    /// declare it again until this declaration gives the definition of
    /// record back, or the new body dispatches through this one's
    /// methods. The record is global, not lexical, and the delete that
    /// follows finds the replacement's record by its dispatchers and
    /// leaves it.
    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        self.defaults.unregister(ctx);
        if self.sig_dscope.is_none() {
            ctx.env.unrecord_trait(&self.def);
        }
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    /// A declaration has nothing of its own to walk: every view walker
    /// treats a trait exactly as its defaults' module block.
    fn view(&self) -> NodeView<'_> {
        self.defaults.view()
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        self.defaults.fuse(ctx)
    }
}

/// The interface declaration (`impl T for X;`) an implementation
/// fulfils: the registered impl, whose bindings the implementation's
/// methods proxy to.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct Fulfils {
    /// The registered entry.
    pub(crate) entry: Arc<ImplDef>,
    /// The interface's declaration, when `entry` narrows it to the
    /// methods the implementation writes; the implementation's delete
    /// registers it again.
    narrowed: Option<Arc<ImplDef>>,
}

impl Fulfils {
    /// Whether this implementation fulfils the interface declaration `sig_decl`,
    /// comparing structural identity so decoded warm images match and checking
    /// `narrowed` when runtime methods were omitted.
    pub(crate) fn matches_declared(&self, sig_decl: &ImplDef) -> bool {
        match &self.narrowed {
            Some(orig) => orig.same_definition(sig_decl),
            None => self.entry.same_definition(sig_decl),
        }
    }
}

#[derive(Debug)]
pub struct Impl {
    pub(crate) spec: Arc<Expr>,
    pub(crate) def: Arc<ImplDef>,
    pub(crate) fulfils: Option<Fulfils>,
    pub(crate) trait_def: Arc<TraitDef>,
    pub(crate) body: Node,
    /// For a core trait, one never-run call site per method so the
    /// analysis reaches the method's body and verifies its implicit
    /// `#[sync]`.
    pub(crate) prototypes: Vec<SynthCall>,
}

/// Whether every member of a constructor typedef's union body is a tagged
/// variant (e.g. a recursive ADT `type L<'a> = [`C('a, L<'a>), `N]`), never an
/// untagged bare parameter, primitive, or structural union.
fn is_variant_adt(env: &Env, ms: &[Type]) -> Result<bool> {
    let mut work: LPooled<Vec<Type>> = ms.iter().cloned().collect();
    let mut any = false;
    while let Some(m) = work.pop() {
        let mut cur = m;
        loop {
            match cur.with_deref(|t| t.cloned()) {
                Some(r @ Type::Ref(_)) => cur = r.lookup_ref(env)?,
                Some(Type::Set(ref inner)) => {
                    work.extend(inner.iter().cloned());
                    break;
                }
                Some(Type::Variant(..)) => {
                    any = true;
                    break;
                }
                _ => return Ok(false),
            }
        }
    }
    Ok(any)
}

/// Refuse a constructor-trait head whose filled form could match an already
/// registered implementation of the same trait (other than a same-module
/// interface declaration that this implementation fulfils).
fn check_hole_overlap(
    env: &Env,
    scope: &ModPath,
    trait_def: &TraitDef,
    target: &Type,
    declared: bool,
) -> Result<()> {
    bounds::scoped(|| {
        let Some(list) = env.impls.get(&trait_def.id) else { return Ok(()) };
        let Some(filled) = target.reset_tvars().fill_hole(&Type::empty_tvar()) else {
            return Ok(());
        };
        let fulfilling = (!declared)
            .then(|| env.impl_entry(trait_def.id, target).ok().flatten())
            .flatten();
        for other in list.iter() {
            if env.is_other_dyn_private_impl(other) {
                continue;
            }
            if other.declared
                && !declared
                && Path::dirname(&*other.scope) == Some(&**scope)
                && fulfilling.as_ref().is_some_and(|f| Arc::ptr_eq(f, other))
            {
                continue;
            }
            if let Some(ofilled) =
                other.target.reset_tvars().fill_hole(&Type::empty_tvar())
                && (filled.could_match(env, &ofilled)?
                    || ofilled.could_match(env, &filled)?)
            {
                bail!(
                    "conflicting implementation: {} is already implemented for {} at {}",
                    trait_def.name,
                    other.target,
                    other.pos
                )
            }
        }
        Ok(())
    })
}

/// The canonical type behind an impl target after expanding all `Type::Ref`
/// aliases, paired with the final defining `Type::Ref`'s resolution and name.
pub(super) struct CanonicalTarget {
    pub(super) typ: Type,
    pub(super) resolved: Option<(std::sync::Arc<ResolvedRef>, ModPath)>,
}

/// Follow `Type::Ref` aliases to the canonical target type, refusing a trait
/// at any hop and retaining the final typedef's `ResolvedRef` and written name.
pub(super) fn resolve_target(env: &Env, target: &Type) -> Result<CanonicalTarget> {
    let mut cur = target.clone();
    let mut resolved = None;
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    while let Type::Ref(tr) = &cur {
        if env.trait_of_ref(tr).is_some() {
            bail!("a trait is not an implementation target")
        }
        if let Some(r) = tr.resolve_in(env) {
            let ptr = std::sync::Arc::as_ptr(&r) as usize;
            if !seen.insert(ptr) {
                break;
            }
            resolved = Some((r, tr.name.clone()));
        }
        let next = cur.lookup_ref(env)?;
        if next == cur {
            break;
        }
        cur = next;
    }
    Ok(CanonicalTarget { typ: cur, resolved })
}

/// The orphan rule: an abstract type's impl belongs to the type's
/// package or the trait's; any other target only to the trait's
/// package. A dynamic module is its own coherence boundary: it may only
/// implement a trait it declares, for a type it declares, or an impl
/// declared in its `sig`. `declared` is an interface's `impl T for X;`,
/// whose abstract kind is checked by the implementation's own `impl`
/// block.
pub(crate) fn check_target(
    env: &Env,
    scope: &ModPath,
    trait_def: &TraitDef,
    target: &Type,
    declared: bool,
) -> Result<()> {
    let load_scope = env.lexical.load.own.as_ref().map(|b| b.scope());
    let here = env.package_root(scope);
    let trait_pkg = env.package_root(&trait_def.scope);
    let owns_trait = match load_scope {
        Some(ls) => scope_is_under(&trait_def.scope, ls),
        None => here == trait_pkg,
    };
    let owns_type = |type_scope: &str| match load_scope {
        Some(ls) => scope_is_under(type_scope, ls),
        None => here == env.package_root(type_scope),
    };
    let sig_declared = !declared
        && load_scope.is_some_and(|ls| scope == ls)
        && env.has_declared_impl(scope, trait_def.id, target)?;
    let dyn_refused = || {
        anyhow!(
            "impl {} for {target}: a dynamic module may only implement a trait it \
             declares, for a type it declares, or an impl declared in its sig",
            trait_def.name
        )
    };
    if trait_def.sealed && !owns_trait && !sig_declared {
        match load_scope {
            Some(_) => bail!(
                "impl {} for {target}: {} is sealed and not declared in this dynamic \
                 module or its sig",
                trait_def.name,
                trait_def.name
            ),
            None => bail!(
                "impl {} for {target}: {} is sealed, so only its own package \
                 ({trait_pkg}) implements it",
                trait_def.name,
                trait_def.name
            ),
        }
    }
    let canonical = resolve_target(env, target)?;
    if trait_def.hole && matches!(target, Type::Ref(_)) {
        match &canonical.typ {
            Type::Hole | Type::TVar(_) => bail!(
                "impl {} for {target}: a bare type parameter is not an implementation \
                 target",
                trait_def.name
            ),
            Type::Any | Type::Bottom => bail!(
                "impl {} for {target}: not an implementation target",
                trait_def.name
            ),
            Type::Primitive(p) if p.len() > 1 => bail!(
                "impl {} for {target}: a union is never an implementation target; \
                 implement each member",
                trait_def.name
            ),
            Type::Set(ms) if !is_variant_adt(env, ms)? => bail!(
                "impl {} for {target}: a union is never an implementation target; \
                 implement each member",
                trait_def.name
            ),
            _ => (),
        }
        let type_scope = match &canonical.typ {
            Type::Abstract { id, .. } => match env.abstract_reps.get(id) {
                Some(rep) => &*rep.scope,
                None => {
                    canonical.resolved.as_ref().map_or("", |(r, _)| r.canonical_scope())
                }
            },
            _ => {
                if !owns_trait && !sig_declared {
                    if load_scope.is_some() {
                        return Err(dyn_refused());
                    }
                    bail!(
                        "impl {} for {target}: only the trait's own package ({trait_pkg}) \
                         may implement it for a non-abstract type; wrap the type in \
                         `Abstract<..>` (`type T<'a> = Abstract<..>`)",
                        trait_def.name
                    )
                }
                trait_pkg
            }
        };
        if !owns_trait && !owns_type(type_scope) && !sig_declared {
            if load_scope.is_some() {
                return Err(dyn_refused());
            }
            let type_pkg = env.package_root(type_scope);
            bail!(
                "impl {} for {target}: an abstract type's implementation must live in the \
                 type's package ({type_pkg}) or the trait's ({trait_pkg})",
                trait_def.name
            )
        }
        if matches!(&canonical.typ, Type::Tuple(_) | Type::Struct(_) | Type::Fn(_)) {
            bail!(
                "impl {} for {target}: a structural type is not a constructor-trait \
                 target; wrap it in `Abstract<..>`",
                trait_def.name
            );
        }
        check_hole_overlap(env, scope, trait_def, target, declared)?;
        return Ok(());
    }
    if let Some(native) = crate::typ::native_trait(&trait_def.path) {
        let registered = match (&canonical.typ, &canonical.resolved) {
            (Type::Abstract { id, .. }, Some((r, tr_name)))
                if !env.abstract_minted(*id) =>
            {
                let name = Path::basename(&**tr_name).unwrap_or(&**tr_name);
                crate::typ::registered_native(r.canonical_scope(), name, &native)
            }
            _ => false,
        };
        if !registered {
            bail!("impl {} for {target}: {}", trait_def.name, native.instead)
        }
    }
    // a core-trait impl is consulted through a Graphix-minted box; a
    // Rust-backed abstract carries no payload, so its impl would
    // never be called
    if !declared
        && CoreTrait::of_id(trait_def.id).is_some()
        && let Type::Abstract { id, .. } = &canonical.typ
        && !env.abstract_minted(*id)
    {
        bail!(
            "impl {} for {target}: {target} is backed by Rust, so it has no \
             payload for the implementation to read and nothing would consult \
             it — its equality, ordering and printing are the ones its package \
             defined",
            trait_def.name
        )
    }
    if !declared && CoreTrait::of_id(trait_def.id) == Some(CoreTrait::Cast) {
        match &canonical.typ {
            Type::Abstract { id, .. } if env.abstract_rep(*id, scope).is_some() => (),
            _ => bail!(
                "impl Cast for {target}: only an abstract type implements Cast, \
                 where its representation is visible"
            ),
        }
    }
    match &canonical.typ {
        Type::Abstract { id, .. } => {
            let type_scope = match env.abstract_reps.get(id) {
                Some(rep) => &*rep.scope,
                None => {
                    canonical.resolved.as_ref().map_or("", |(r, _)| r.canonical_scope())
                }
            };
            if !declared
                && CoreTrait::of_id(trait_def.id).is_some()
                && !sig_declared
                && env.is_dyn_sig_abstract(type_scope, *id)
            {
                bail!(
                    "impl {} for {target}: `{target}` is declared in this dynamic \
                     module's sig, so its core-trait implementation must be declared \
                     there too (add `impl {} for {target};` to `sig`)",
                    trait_def.name,
                    trait_def.name,
                )
            }
            if !owns_trait && !owns_type(type_scope) && !sig_declared {
                if load_scope.is_some() {
                    return Err(dyn_refused());
                }
                let type_pkg = env.package_root(type_scope);
                bail!(
                    "impl {} for {target}: an abstract type's implementation must live \
                     in the type's package ({type_pkg}) or the trait's ({trait_pkg})",
                    trait_def.name
                )
            }
        }
        Type::Set(_) => bail!(
            "impl {} for {target}: a union is never an implementation target; \
             implement each member",
            trait_def.name
        ),
        Type::Primitive(p) if p.len() > 1 => bail!(
            "impl {} for {target}: a union is never an implementation target; \
             implement each member",
            trait_def.name
        ),
        Type::TVar(_) => bail!(
            "impl {} for {target}: a bare type variable is not an implementation target",
            trait_def.name
        ),
        Type::Any | Type::Bottom => {
            bail!("impl {} for {target}: not an implementation target", trait_def.name)
        }
        _ => {
            if !owns_trait && !sig_declared {
                if load_scope.is_some() {
                    return Err(dyn_refused());
                }
                bail!(
                    "impl {} for {target}: only the trait's own package ({trait_pkg}) may \
                     implement it for a non-abstract type; give the type a name with \
                     `type T = Abstract<..>`",
                    trait_def.name
                )
            }
        }
    }
    if trait_def.hole {
        check_hole_overlap(env, scope, trait_def, target, declared)?;
    }
    Ok(())
}

/// The traits `t` names after its `:`, resolved where it is declared: each
/// is a trait already declared, named once.
pub(crate) fn supertraits(
    env: &Env,
    scope: &ModPath,
    t: &TraitExpr,
) -> Result<LPooled<Vec<TraitId>>> {
    let mut supers: LPooled<Vec<TraitId>> = LPooled::take();
    for (name, _) in t.supers.iter() {
        let Some(id) = env.lookup_trait(scope, name)? else {
            bail!(
                "trait {}: {name} is no trait in scope; a supertrait is declared \
                 before the trait that names it",
                t.name
            )
        };
        if supers.contains(&id) {
            bail!("trait {}: {name} is named twice among its supertraits", t.name)
        }
        supers.push(id)
    }
    Ok(supers)
}

/// The head of an impl, scoped: the target with its declared type
/// variables aliased across it and their bounds seeded on the cells,
/// checked for stray/unused variables and against the target rule.
pub(crate) fn impl_head(
    env: &Env,
    scope: &ModPath,
    trait_def: &TraitDef,
    head: &ImplHead,
    declared: bool,
) -> Result<(Type, Arc<[SchemeRef]>)> {
    let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    let params: Arc<[TVar]> = Arc::from_iter(head.params.iter().map(|name| {
        let tv = TVar::empty_generic(name.clone());
        known.insert(name.clone(), tv.clone());
        tv
    }));
    let mut in_target: LPooled<AHashSet<ArcStr>> = LPooled::take();
    head.target.collect_param_names(&mut in_target);
    // read before scoping the target adds its names
    let undeclared = in_target.iter().find(|name| !known.contains_key(*name)).cloned();
    // CR claude for claude: [bug/medium] The target is never asked whether it holds a
    // function type with quantifiers of its own, which is refused elsewhere
    // (`QUANTIFIED_FN`). `impl T for fn<'b: Number>(x: 'b) -> 'b {}` is accepted, its
    // `'b` belongs to no impl parameter so nothing seals it, and the check panics in a
    // debug build with "Type::TVar survived zonk on impl target". An impl declared in a
    // dynamic module's `sig` does the same. A release build has no such assertion and
    // keeps the live cell in `ImplDef.target`, which the session image cannot encode
    // (that part found by reading). Call `target.refuse_quantified_fns(env)?` once the
    // target is scoped; `impl<'b: Number> T for fn(x: 'b) -> 'b` is the spelling that
    // works. probe: design/review-2026-12-26/repro/t-fntyp-quantified-impl-target.gx
    // (t-fntyp-02)
    let target = head.target.scope_refs_named(scope, &mut known);
    for tv in params.iter() {
        if !in_target.contains(&tv.name) {
            bail!("impl type variable {tv} does not occur in the target {target}")
        }
    }
    if let Some(name) = undeclared {
        bail!("undeclared type variable '{name} in impl target {target}")
    }
    for (name, tc) in head.constraints.iter() {
        in_target.clear();
        tc.collect_param_names(&mut in_target);
        for used in in_target.iter() {
            if !known.contains_key(used) {
                bail!("undeclared type variable '{used} in the constraint on '{name}")
            }
        }
    }
    check_param_bounds_acyclic(&head.constraints)?;
    let constraints: LPooled<Vec<(TVar, Type)>> = head
        .constraints
        .iter()
        .map(|(name, tc)| {
            let tv = known
                .get(name)
                .ok_or_else(|| {
                    anyhow!("undeclared type variable '{name} in impl constraint")
                })?
                .clone();
            let tc = tc.scope_refs_named(scope, &mut known);
            tc.check_bound(env)?;
            super::lambda::record_trait_ref(env, &tc);
            Ok((tv, tc))
        })
        .collect::<Result<_>>()?;
    seed_conjuncts(&known, constraints.iter().map(|(tv, tc)| (tv, tc.clone())))?;
    let holes = target.holes();
    if trait_def.hole {
        if holes != 1 || !matches!(target.decompose(), Some((_, Type::Hole))) {
            bail!(
                "impl {} for {target}: {} is a constructor trait, so its target names a \
                 type constructor with the last parameter left as the hole '_ \
                 (`Array<'_>`, `Map<'k, '_>`, `List<'_>`)",
                trait_def.name,
                trait_def.name
            )
        }
    } else if holes != 0 {
        bail!(
            "impl {} for {target}: '_ is the hole of a constructor trait's target, and \
             {} applies `self` as a type, not a constructor",
            trait_def.name,
            trait_def.name
        )
    }
    check_target(env, scope, trait_def, &target, declared)?;
    check_core_eq_ord_head(env, trait_def, &target, &params, &constraints)?;
    if params.is_empty() {
        return Ok((target, Arc::from_iter([])));
    }
    let sealed = SchemeGraph::seal_declared(&target);
    let mut by_name: LPooled<AHashMap<ArcStr, SchemeRef>> = LPooled::take();
    sealed.collect_schemes(&mut by_name);
    let params: Arc<[SchemeRef]> =
        Arc::from_iter(params.iter().map(|tv| by_name[&tv.name].clone()));
    Ok((sealed, params))
}

fn non_union_closed_hint(env: &Env, bound: &Type) -> &'static str {
    if let Type::Ref(tr) = bound
        && let Some(tid) = env.trait_of_ref(tr)
    {
        return match CoreTrait::of_id(tid) {
            Some(CoreTrait::Eq) => " (use `Discernible` instead)",
            Some(CoreTrait::Ord) => " (use `Ordered` instead)",
            Some(CoreTrait::Display) => {
                " (omit the `Display` bound; interpolation `\"[x]\"` works for any type)"
            }
            _ => "",
        };
    }
    ""
}

/// Whether `t` is a single concrete runtime type with no open union, predicate
/// bound, function, or type variable inside it.
fn is_monomorphic_concrete(env: &Env, t: &Type, seen: &mut AHashSet<TypeDefId>) -> bool {
    ensure_sufficient(|| match t {
        Type::Bottom => true,
        Type::Primitive(p) => {
            p.len() == 1
                && !p.intersects(
                    netidx_value::Typ::Array
                        | netidx_value::Typ::Map
                        | netidx_value::Typ::Error
                        | netidx_value::Typ::Abstract,
                )
        }
        Type::Settled(s) => is_monomorphic_concrete(env, &s.typ, seen),
        Type::TVar(tv) => {
            tv.binding().is_some_and(|b| is_monomorphic_concrete(env, &b, seen))
        }
        Type::Array(e) | Type::List(e) | Type::Error(e) | Type::ByRef(_, e) => {
            is_monomorphic_concrete(env, e, seen)
        }
        Type::Tuple(ts) => ts.iter().all(|e| is_monomorphic_concrete(env, e, seen)),
        Type::Struct(fs) => {
            fs.iter().all(|(_, e, _)| is_monomorphic_concrete(env, e, seen))
        }
        Type::Variant(_, ts, _) => {
            ts.iter().all(|e| is_monomorphic_concrete(env, e, seen))
        }
        Type::Map(m) => {
            is_monomorphic_concrete(env, &m.key, seen)
                && is_monomorphic_concrete(env, &m.value, seen)
        }
        Type::Abstract { params, .. } => {
            params.iter().all(|p| is_monomorphic_concrete(env, p, seen))
        }
        Type::Ref(tr) if env.trait_of_ref(tr).is_none() => {
            let Some((key, expanded)) = t.lookup_ref_probe(env) else { return false };
            if !seen.insert(key) {
                return true;
            }
            let ok = is_monomorphic_concrete(env, &expanded, seen);
            seen.remove(&key);
            ok
        }
        _ => false,
    })
}

/// Whether `t` itself is already the exact maximal union of any two subtypes of
/// `t` (so testing a parametric `Eq`/`Ord` impl at `t` directly is both sound
/// and exact, without minting two synthetic rigids).
fn is_exact_union_bound(env: &Env, t: &Type) -> bool {
    let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    fn go(env: &Env, t: &Type, seen: &mut AHashSet<TypeDefId>) -> bool {
        match t {
            Type::Settled(s) => go(env, &s.typ, seen),
            Type::Primitive(p) => !p.intersects(
                netidx_value::Typ::Array
                    | netidx_value::Typ::Map
                    | netidx_value::Typ::Error
                    | netidx_value::Typ::Abstract,
            ),
            Type::Set(ms) => ms.iter().all(|m| go(env, m, seen)),
            Type::Ref(tr) if env.trait_of_ref(tr).is_none() => {
                let Some((key, expanded)) = t.lookup_ref_probe(env) else {
                    return false;
                };
                if !seen.insert(key) {
                    return true;
                }
                let ok = go(env, &expanded, seen);
                seen.remove(&key);
                ok
            }
            other => is_monomorphic_concrete(env, other, seen),
        }
    }
    go(env, t, &mut seen)
}

/// D100(a): an `Eq` or `Ord` impl on a parametric abstract type must take the
/// abstract type's own distinct parameters with no extra bounds beyond what the
/// type declares, and every parameter bound must be union-closed so mixed
/// instances `T<[A, B]>` always satisfy the single impl with no pair-by-pair
/// fallback.
fn check_core_eq_ord_head(
    env: &Env,
    trait_def: &TraitDef,
    target: &Type,
    impl_params: &[TVar],
    impl_constraints: &[(TVar, Type)],
) -> Result<()> {
    if !matches!(CoreTrait::of_id(trait_def.id), Some(CoreTrait::Eq | CoreTrait::Ord)) {
        return Ok(());
    }
    let canonical = resolve_target(env, target)?;
    let Type::Abstract { id, params: target_params } = &canonical.typ else {
        return Ok(());
    };
    if target_params.is_empty() {
        return Ok(());
    }
    let decl_params = env.abstract_declared_params(
        *id,
        canonical.resolved.as_ref().map(|(r, _)| r.as_ref()),
    );
    let type_name = env
        .abstract_reps
        .get(id)
        .map(|r| r.name.clone())
        .or_else(|| {
            canonical
                .resolved
                .as_ref()
                .and_then(|(_, n)| Path::basename(&**n).map(ArcStr::from))
        })
        .unwrap_or_else(|| literal!("T"));

    let mut head_tvars: SmallVec<[TVar; 4]> =
        SmallVec::with_capacity(target_params.len());
    let mut seen_cells: SmallVec<[usize; 4]> =
        SmallVec::with_capacity(target_params.len());
    let mut non_param_or_dup = false;
    for p in target_params.iter() {
        match p {
            Type::TVar(tv) if impl_params.iter().any(|ip| ip.same_cell(tv)) => {
                if seen_cells.contains(&tv.cell_addr()) {
                    non_param_or_dup = true;
                    break;
                }
                seen_cells.push(tv.cell_addr());
                head_tvars.push(tv.clone());
            }
            _ => {
                non_param_or_dup = true;
                break;
            }
        }
    }
    if non_param_or_dup {
        let mut suggested = CompactString::new("");
        for (i, _) in target_params.iter().enumerate() {
            if i > 0 {
                suggested.push_str(", ");
            }
            if let Some(dp) = decl_params.and_then(|ps| ps.get(i)) {
                let _ = write!(suggested, "'{}", dp.0);
            } else {
                let _ = write!(suggested, "'a{i}");
            }
        }
        bail!(
            "impl {} for {target}: {} on a parametric abstract type must take the \
             type's own distinct parameters with no specialization — write \
             `impl<{suggested}> {} for {type_name}<{suggested}>`",
            trait_def.name,
            trait_def.name,
            trait_def.name,
        );
    }

    let formals: SmallVec<[ArcStr; 4]> =
        head_tvars.iter().map(|tv| tv.name.clone()).collect();
    let Some(decl_params) = decl_params else {
        for (tv, bound) in impl_constraints.iter() {
            if !env.is_union_closed_bound(bound, &formals) {
                let hint = non_union_closed_hint(env, bound);
                bail!(
                    "impl {} for {target}: parameter `'{}` bound `{bound}` is not \
                     union-closed; {} bounds on a parametric abstract type must hold \
                     for unions of instances{hint}",
                    trait_def.name,
                    tv.name,
                    trait_def.name,
                );
            }
        }
        return Ok(());
    };
    if decl_params.len() != head_tvars.len() {
        return Ok(());
    }

    let mut decl_subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    for ((dname, _), tv) in decl_params.iter().zip(head_tvars.iter()) {
        decl_subst.insert(dname.clone(), Type::TVar(tv.clone()));
    }

    let mut decl_bounds: SmallVec<[Type; 4]> = SmallVec::with_capacity(decl_params.len());
    for ((_, dbound), tv) in decl_params.iter().zip(head_tvars.iter()) {
        let db = match dbound {
            Some(b) => {
                let b = b.replace_tvars(&decl_subst);
                if !env.is_union_closed_bound(&b, &formals) {
                    let hint = non_union_closed_hint(env, &b);
                    bail!(
                        "impl {} for {target}: parameter `'{}` bound `{b}` on `{type_name}` \
                         is not union-closed; {} bounds on a parametric abstract type \
                         must hold for unions of instances{hint}",
                        trait_def.name,
                        tv.name,
                        trait_def.name,
                    );
                }
                b
            }
            None => Type::Any,
        };
        decl_bounds.push(db);
    }

    bounds::scoped(|| -> Result<()> {
        let rigid_map = RigidGroup::from_tvars(
            &head_tvars,
            Some(crate::typ::tvar::Level::TOP),
            false,
            0,
        )
        .map;
        let rigid_decl: SmallVec<[Type; 4]> = decl_bounds
            .iter()
            .map(|b| b.replace_cells(&rigid_map).unwrap_or_else(|| b.clone()))
            .collect();
        for (tv, bound) in impl_constraints.iter() {
            let Some(pos) = head_tvars.iter().position(|h| h.same_cell(tv)) else {
                continue;
            };
            if !env.is_union_closed_bound(bound, &formals) {
                let hint = non_union_closed_hint(env, bound);
                bail!(
                    "impl {} for {target}: parameter `'{}` bound `{bound}` is not \
                     union-closed; {} bounds on a parametric abstract type must hold \
                     for unions of instances{hint}",
                    trait_def.name,
                    tv.name,
                    trait_def.name,
                );
            }
            if matches!(bound, Type::Any) {
                continue;
            }
            let rigid_c =
                bound.replace_cells(&rigid_map).unwrap_or_else(|| bound.clone());
            if !rigid_decl[pos].implies(env, &rigid_c)? {
                match &decl_params[pos].1 {
                    Some(orig) => bail!(
                        "impl {} for {target}: parameter `'{}` adds bound `{bound}` beyond \
                         what `{type_name}` declares (`{orig}`); {} on a parametric \
                         abstract type may add no extra bounds beyond the type's own",
                        trait_def.name,
                        tv.name,
                        trait_def.name,
                    ),
                    None => bail!(
                        "impl {} for {target}: parameter `'{}` adds bound `{bound}` beyond \
                         what `{type_name}` declares; {} on a parametric abstract type \
                         may add no extra bounds beyond the type's own (put `{bound}` on \
                         `{type_name}`'s declaration instead)",
                        trait_def.name,
                        tv.name,
                        trait_def.name,
                    ),
                }
            }
        }
        Ok(())
    })
}

/// Whether `e` directly denotes (or constructs a composite holding) a `self`
/// parameter/alias in `self_names`, or — outside a `select` arm — constructs
/// the impl's own abstract type `target_id`.
fn expr_holds_self(
    env: &Env,
    scope: &ModPath,
    target_id: AbstractId,
    e: &Expr,
    self_names: &AHashSet<ArcStr>,
    in_arm: bool,
) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => {
            let mut parts = Path::parts(&*name.0);
            match (parts.next(), parts.next()) {
                (Some(n), None) => self_names.contains(n),
                _ => false,
            }
        }
        ExprKind::ExplicitParens(inner) => {
            expr_holds_self(env, scope, target_id, inner, self_names, in_arm)
        }
        ExprKind::Construct { name, .. } if !in_arm => {
            env.lookup_typedef(scope, name).ok().flatten().is_some_and(|td| {
                matches!(
                    resolve_target(env, td.typ()),
                    Ok(CanonicalTarget { typ: Type::Abstract { id, .. }, .. })
                        if id == target_id
                )
            })
        }
        ExprKind::Tuple { args }
        | ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Variant { args, .. } => args
            .iter()
            .any(|a| expr_holds_self(env, scope, target_id, a, self_names, in_arm)),
        ExprKind::Struct(s) => s
            .args
            .iter()
            .any(|(_, a)| expr_holds_self(env, scope, target_id, a, self_names, in_arm)),
        ExprKind::StructWith(sw) => {
            expr_holds_self(env, scope, target_id, &sw.source, self_names, in_arm)
                || sw.replace.iter().any(|(_, a)| {
                    expr_holds_self(env, scope, target_id, a, self_names, in_arm)
                })
        }
        ExprKind::Map { args } => args.iter().any(|(k, v)| {
            expr_holds_self(env, scope, target_id, k, self_names, in_arm)
                || expr_holds_self(env, scope, target_id, v, self_names, in_arm)
        }),
        _ => false,
    })
}

/// Walk a core-trait method body (`Eq::eq`, `Ord::cmp`, `Display::fmt`) and
/// refuse a direct application of its own trait's operator to a `self`-typed
/// value, naming `{hint}.0` as the fix.
#[allow(clippy::too_many_arguments)]
fn check_core_method_body(
    env: &Env,
    scope: &ModPath,
    core: CoreTrait,
    target: &Type,
    target_id: AbstractId,
    hint: &str,
    e: &Expr,
    self_names: &mut AHashSet<ArcStr>,
    in_arm: bool,
) -> Result<()> {
    ensure_sufficient(|| {
        let holds = |x: &Expr, sn: &AHashSet<ArcStr>| {
            expr_holds_self(env, scope, target_id, x, sn, in_arm)
        };
        match &e.kind {
            ExprKind::BinOp { op, lhs, rhs } => {
                let own_op = match (core, op) {
                    (CoreTrait::Eq, BinOp::Eq | BinOp::Ne) => Some(("Eq", "Eq::eq")),
                    (CoreTrait::Ord, BinOp::Lt | BinOp::Lte | BinOp::Gt | BinOp::Gte) => {
                        Some(("Ord", "Ord::cmp"))
                    }
                    _ => None,
                };
                if let Some((tname, mname)) = own_op
                    && (holds(lhs, self_names) || holds(rhs, self_names))
                {
                    bailat!(
                        e,
                        "impl {tname} for {target}: `{e}` dispatches back to `{mname}` \
                         and recurses forever; unwrap the payload with `{hint}.0`"
                    );
                }
                check_core_method_body(
                    env, scope, core, target, target_id, hint, lhs, self_names, in_arm,
                )?;
                check_core_method_body(
                    env, scope, core, target, target_id, hint, rhs, self_names, in_arm,
                )
            }
            ExprKind::StringInterpolate { args } if core == CoreTrait::Display => {
                for a in args.iter() {
                    if !matches!(a.kind, ExprKind::Constant(_)) && holds(a, self_names) {
                        bailat!(
                            e,
                            "impl Display for {target}: `{e}` dispatches back to \
                             `Display::fmt` and recurses forever; unwrap the payload \
                             with `{hint}.0`"
                        );
                    }
                    check_core_method_body(
                        env, scope, core, target, target_id, hint, a, self_names, in_arm,
                    )?;
                }
                Ok(())
            }
            // CR claude for claude: [bug/medium] The self-dispatch check knows the
            // operators, interpolation and `dbg`, but not a call of the trait's own
            // method: `cmp(b, a)` in an `impl Ord`, `Eq::eq(b, a)` in an `impl Eq` and
            // `Display::fmt(w)` in an `impl Display` pass the check and then recurse
            // without end (the `cmp` and `fmt` programs are OOM-killed at 6 GB), where
            // `b < a`, `b == a` and `"[w]"` in the same places are refused. A `hash`
            // returning a composite that holds `self`, such as `(w, 0)`, never finishes
            // either: `dispatch_hash` guards only a result that is `self` itself. Match
            // an `Apply` whose function names the trait's own method, bare or by path,
            // for all three traits, and refuse it when an argument holds `self` by the
            // same test the operators use (another trait's method, `Ord::cmp(a, b)` in
            // an `impl Eq`, stays allowed); check `hash`'s result too. probe:
            // design/review-2026-12-26/repro/c-traits-core-self-call-unrefused.sh
            // (c-traits-03)
            ExprKind::Apply(app) if core == CoreTrait::Display => {
                let is_dbg = matches!(&app.function.unparen().kind, ExprKind::Ref { name }
                    if &*name.0 == "dbg" || &*name.0 == "core::dbg");
                if is_dbg && app.args.iter().any(|(_, a)| holds(a, self_names)) {
                    bailat!(
                        e,
                        "impl Display for {target}: `{e}` dispatches back to \
                         `Display::fmt` and recurses forever; unwrap the payload with \
                         `{hint}.0`"
                    );
                }
                check_core_method_body(
                    env,
                    scope,
                    core,
                    target,
                    target_id,
                    hint,
                    &app.function,
                    self_names,
                    in_arm,
                )?;
                for (_, a) in app.args.iter() {
                    check_core_method_body(
                        env, scope, core, target, target_id, hint, a, self_names, in_arm,
                    )?;
                }
                Ok(())
            }
            ExprKind::Block { exprs } => {
                let mut inner: LPooled<AHashSet<ArcStr>> =
                    self_names.iter().cloned().collect();
                for stmt in exprs.iter() {
                    match &stmt.kind {
                        ExprKind::Bind(b) => {
                            check_core_method_body(
                                env, scope, core, target, target_id, hint, &b.value,
                                &mut inner, in_arm,
                            )?;
                            if let StructurePattern::Bind(n) = &b.pattern {
                                if holds(&b.value, &inner) {
                                    inner.insert(n.name.clone());
                                } else {
                                    inner.remove(&n.name);
                                }
                            } else {
                                b.pattern.with_names(&mut |n| {
                                    inner.remove(n);
                                });
                            }
                        }
                        _ => check_core_method_body(
                            env, scope, core, target, target_id, hint, stmt, &mut inner,
                            in_arm,
                        )?,
                    }
                }
                Ok(())
            }
            ExprKind::Select(sel) => {
                check_core_method_body(
                    env, scope, core, target, target_id, hint, &sel.arg, self_names,
                    in_arm,
                )?;
                for (pat, arm) in sel.arms.iter() {
                    let mut arm_names: LPooled<AHashSet<ArcStr>> =
                        self_names.iter().cloned().collect();
                    pat.structure_predicate.with_names(&mut |n| {
                        arm_names.remove(n);
                    });
                    if let Some(g) = &pat.guard {
                        check_core_method_body(
                            env,
                            scope,
                            core,
                            target,
                            target_id,
                            hint,
                            g,
                            &mut arm_names,
                            true,
                        )?;
                    }
                    check_core_method_body(
                        env,
                        scope,
                        core,
                        target,
                        target_id,
                        hint,
                        arm,
                        &mut arm_names,
                        true,
                    )?;
                }
                Ok(())
            }
            ExprKind::Lambda(lam) => {
                let mut inner: LPooled<AHashSet<ArcStr>> =
                    self_names.iter().cloned().collect();
                for a in lam.args.iter() {
                    if let Some(d) = a.kind.default() {
                        check_core_method_body(
                            env, scope, core, target, target_id, hint, d, &mut inner,
                            in_arm,
                        )?;
                    }
                }
                for a in lam.args.iter() {
                    a.pattern.with_names(&mut |n| {
                        inner.remove(n);
                    });
                }
                if let LambdaBody::Expr(b) = &lam.body {
                    check_core_method_body(
                        env, scope, core, target, target_id, hint, b, &mut inner, true,
                    )?;
                }
                Ok(())
            }
            _ => {
                let mut res = Ok(());
                e.for_each_child(&mut |c| {
                    if res.is_ok() {
                        res = check_core_method_body(
                            env, scope, core, target, target_id, hint, c, self_names,
                            in_arm,
                        );
                    }
                });
                res
            }
        }
    })
}

impl Impl {
    fn with(
        spec: Arc<Expr>,
        def: Arc<ImplDef>,
        fulfils: Option<Fulfils>,
        trait_def: Arc<TraitDef>,
        body: Node,
        prototypes: Vec<SynthCall>,
    ) -> Node {
        Node::new(Self { spec, def, fulfils, trait_def, body, prototypes })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        im: &ImplExpr,
        top_id: ExprId,
    ) -> Result<Node> {
        impl_outside_functions(&ctx.env, &scope.lexical, &im.head.trait_name)
            .at(&spec)?;
        let trait_id =
            match ctx.env.lookup_trait(&scope.lexical, &im.head.trait_name).at(&spec)? {
                Some(id) => id,
                None => bailat!(spec, "no trait `{}` in scope", im.head.trait_name),
            };
        let trait_def = ctx.env.trait_def(trait_id).ok_or_else(|| {
            anyhow!("trait {} has no definition", im.head.trait_name).at(&spec)
        })?;
        if ctx.env.ide.is_lsp() {
            ctx.env.push_module_reference(ModuleRefSite {
                pos: im.head.trait_at.0.first().copied().unwrap_or(spec.pos),
                ori: spec.ori.clone(),
                name: im.head.trait_name.clone(),
                canonical: trait_def.path.clone(),
                def_ori: None,
                segments: Some(im.head.trait_at.clone()),
            });
        }
        let (target, params) =
            impl_head(&ctx.env, &scope.lexical, &trait_def, &im.head, false).at(&spec)?;
        let mut seen = crate::typ::PinnedNodeSet::new();
        target.seed_refs_seen(&ctx.env, &mut seen);
        for sr in params.iter() {
            Type::Scheme(sr.clone()).seed_refs_seen(&ctx.env, &mut seen);
        }
        let mut seen_names: LPooled<AddrSet> = LPooled::take();
        crate::defer_written_names(ctx, &target, &spec)?;
        for sr in params.iter() {
            crate::defer_unresolved_names_seen(
                ctx,
                &Type::Scheme(sr.clone()),
                &mut seen_names,
                &spec,
            )?;
        }
        let bscope = scope.append_place("impl", &spec, None);
        // XCR claude for claude: [bug/medium] The trait's dispatchers are imported into
        // the impl's scope and the impl's methods are then bound there under their own
        // names, so a bare `size(x)` in a method is the dispatcher if `size` is written
        // later and this impl's own method if it is written earlier. Swapping two
        // methods changes an answer (1 against 100 when `x` is another impl's type) or
        // turns a valid program into a type mismatch: `impl<'a: Show> Show for
        // Array<'a>` whose `debug` calls `show` on its elements is refused when `show`
        // comes first. A trait's default bodies always dispatch, because
        // `Trait::compile_defaults_block` binds them as `#name` (pin
        // `default_calls_its_sibling_through_dispatch`). Bind the impl's methods the
        // same way, keeping a `let rec` method's own name for its own body, and pin
        // both orders. A runtime-only method (`Cast`'s two, `Eq::hash`) called bare by
        // a sibling is accepted today only when it is written first, and refused as
        // "never by a program" when it is written later: decide that case too, since
        // binding as `#name` refuses it in both orders. probe:
        // design/review-2026-12-26/repro/c-traits-impl-bare-sibling-order.sh
        // (c-traits-02)
        // 2026-12-28 claude: A method block binds its names at its end
        // (compile_block_children), so a bare method name in a method or default is the
        // dispatcher in either order, and a let rec's own name is itself in its body.
        // Defaults lose their '#' names. A runtime method is refused bare in both
        // orders, the message naming the remedy. Writing or &mut-borrowing a method's
        // name is still refused (dispatchers carry Binder::ImplMethod). Tests that fail
        // without it: lang::traits::impl_method_calls_its_sibling_through_dispatch,
        // generic_impl_method_calls_its_sibling_on_its_elements,
        // impl_method_runtime_sibling_{above,below}_is_not_called_by_a_program.
        ctx.env.import_glob(&bscope.lexical, Glob::Module(trait_def.path.clone()));
        let head_vars: LPooled<Vec<ArcStr>> =
            params.iter().map(|sr| sr.name().clone()).collect();
        let mut exprs: LPooled<Vec<Expr>> = LPooled::take();
        let mut provided: LPooled<AHashSet<ArcStr>> = LPooled::take();
        for m in im.methods.iter() {
            let m = &self_as_target(m, &target, !params.is_empty(), &ctx.env)?;
            let ExprKind::Bind(b) = &m.kind else {
                unreachable!("impl methods are binds")
            };
            let StructurePattern::Bind(name) = &b.pattern else {
                unreachable!("impl methods are simple binds")
            };
            let Some(decl) = trait_def.methods.iter().find(|d| d.name == name.name)
            else {
                bailat!(m, "{} is not a method of trait {}", name, trait_def.name)
            };
            if !provided.insert(name.name.clone()) {
                bailat!(m, "method {name} is implemented twice");
            }
            check_required_lambda(&trait_def.name, decl, &b.value, m)?;
            let sig = method_sig_at(&decl.typ, &target);
            // a lambda takes the declaration on its parameters and its
            // result, and its binding is its own scheme, which the impl's
            // check holds to the declaration with the declaration's
            // variables as constants; any other value takes it as its
            // let's annotation
            let declared = if has_lambda_tail(&b.value)
                || matches!(&b.value.unparen().kind, ExprKind::Lambda(_))
            {
                None
            } else {
                signature_of(&b.value, &sig)
            };
            let b = BindExpr {
                kind: b.kind,
                pattern: b.pattern.clone(),
                typ: b.typ.clone().or(declared),
                value: annotate_lambda(&b.value, &sig, &head_vars),
            };
            let dec = match &m.dec {
                _ if decl.requires.is_empty() => m.dec.clone(),
                None => Some(Arc::new(Decorations {
                    attrs: Arc::from_iter(required_attrs(&decl.requires)),
                    ..Decorations::default()
                })),
                Some(d) => Some(Arc::new(Decorations {
                    attrs: Arc::from_iter(
                        d.attrs.iter().cloned().chain(required_attrs(&decl.requires)),
                    ),
                    ..(**d).clone()
                })),
            };
            let mut e = m.clone();
            e.kind = ExprKind::Bind(Arc::new(b));
            e.dec = dec;
            exprs.push(e);
        }
        if CoreTrait::representation_default(trait_id)
            && trait_def.methods.iter().any(|d| !provided.contains(&d.name))
            && let Ok(CanonicalTarget {
                typ: Type::Abstract { id, params: ref tparams },
                ..
            }) = resolve_target(&ctx.env, &target)
            && let Some(rep) = ctx.env.abstract_reps.get(&id)
        {
            let inst = rep.instantiate_with(&tparams);
            // CR claude for claude: [bug/medium] An `impl Cast for R {}` whose
            // representation holds an abstract type with no `Cast` passes here, and
            // `holds_beyond_data` and `uncastable_but` stop at `R` because it has an
            // implementation, so nothing refuses it. Every write of `R`, and every read
            // of it from data, then checks and fails at run time: with `type R =
            // Abstract<{x: T, y: i64}>` and no `impl Cast for T`,
            // `json::write_str(R(..))` always gives `JsonError("T has no Cast
            // implementation")`, where `json::write_str({x: T(1), y: 2})` is refused by
            // the check, as design/abstract_cast.md says it should be. Where the impl
            // leaves a method to the representation, refuse it as a function or a
            // reference is refused, and name the inner type. Judge it once the
            // implementations beside it are registered, since `impl Cast for T` may be
            // written below. probe:
            // design/review-2026-12-26/repro/x-traits-abstract-cast-default-dead.gx
            // (x-traits-abstract-05)
            if inst.holds_ref(&ctx.env) || inst.holds_fn(&ctx.env) {
                bailat!(
                    spec,
                    "impl Cast for {target}: its representation holds a function or a \
                     reference, which no data carries; write to_value and from_value"
                )
            }
        }
        for d in trait_def.methods.iter() {
            if !provided.contains(&d.name)
                && d.default.is_none()
                && !CoreTrait::runtime_method(trait_id, &d.name)
            {
                bailat!(
                    spec,
                    "impl {} for {target} is missing the required method {}",
                    trait_def.name,
                    d.name
                )
            }
        }
        let exprs: Arc<[Expr]> = Arc::from_iter(exprs.drain(..));
        let body =
            Block::compile(ctx, flags, spec.clone(), &bscope, top_id, true, None, &exprs)
                .with_context(|| format!("in impl {} for {target}", trait_def.name))?;
        let mut methods: Map<CompactString, BindId> = Map::new();
        if let Some(binds) = ctx.env.lexical.binds.get(&bscope.lexical) {
            for (n, id) in binds.into_iter() {
                methods.insert_cow(n.clone(), *id);
            }
        }
        let def = Arc::new(ImplDef {
            trait_id,
            trait_anchor: trait_def.anchor,
            target,
            params,
            scope: bscope.lexical.clone(),
            methods,
            declared: false,
            load: ctx.env.lexical.load.own.clone(),
            pos: spec.pos,
            ori: spec.ori.clone(),
        });
        let fulfils = ctx
            .env
            .register_impl(def.clone())
            .at(&spec)?
            .map(|declared| narrow_to_implementation(ctx, declared, &def));
        Ok(Self::with(spec, def, fulfils, trait_def, body, Vec::new()))
    }

    // CR claude for claude: [bug/high] This check refuses ordinary generic `Eq` and `Ord`
    // methods that ran before. `impl<'a: Discernible> Eq for Stack<'a>` whose method
    // has `let rec go = |x: List<'a>, y: List<'a>| -> bool ..` is refused with "a
    // generic function cannot capture `go` .. annotate `go`", though `go` is annotated.
    // So are an inner lambda that captures `let av = a.0` and a labelled default `#d:
    // 'a = a.0`: checking the finished body a second time, at a union, meets rules that
    // hold only for a definition. `Ord::cmp(b.0, a.0)` on the payload is refused too,
    // and there the check has a reason: without it a sort over `Job(1)` and `Job("b")`
    // calls a method that takes no union and comes out in the wrong order. The cause is
    // `TraitDef::self_beyond_receiver`, which refuses a union as the self of `Ord::cmp`
    // and `Eq::eq`, though `lower_core_call` makes them the operators `<` and `==`,
    // which take one. With that function answering `None` for the structural core
    // traits, this check and `LambdaDef::check_body_at_union` (about 300 lines) have
    // nothing left to find: every probe runs, and mixed instances sort and compare
    // right in both engines. It makes five `d100_*_refused` tests and
    // `variadic_trait_param_is_one_type` pass programs they pin as refused, so it is
    // Eric's to rule: D103 in cr-discuss.md. If the rule stays, the first three still
    // need a fix. New since 02006be5a. probe:
    // design/review-2026-12-26/repro/rev1228-08-generic-eq-let-rec-refused.gx,
    // rev1228-08-generic-eq-captured-payload-refused.gx,
    // rev1228-08-generic-eq-labelled-default-refused.gx,
    // rev1228-08-generic-ord-calls-cmp-refused.gx,
    // rev1228-08-generic-ord-mixed-instances.gx (rev1228-08)
    // 2026-12-27 claude: Eric ruled (2026-12-27), D103 (a): `Ord::cmp` and `Eq::eq`
    // take a union as `<` and `==` do. Make `self_beyond_receiver` answer `None` for
    // the structural core traits, delete this check and
    // `LambdaDef::check_body_at_union`, and change the six pins named above.
    // `Display::fmt` and `Cast` stay as they are.
    /// Verify that every method of a parametric `Eq` or `Ord` impl typechecks
    /// when two distinct instantiations of the abstract type meet at the union
    /// of their parameters (closing runtime `build_site` failures such as
    /// calling `Ord::cmp`/`Eq::eq`/`Display::fmt` on a parametric payload).
    fn check_parametric_eq_ord_union_safe(&self, ctx: &mut CompileCtx) -> Result<()> {
        if !matches!(
            CoreTrait::of_id(self.def.trait_id),
            Some(CoreTrait::Eq | CoreTrait::Ord)
        ) || self.def.params.is_empty()
        {
            return Ok(());
        }
        let Ok(CanonicalTarget { typ: Type::Abstract { .. }, .. }) =
            resolve_target(&ctx.env, &self.def.target)
        else {
            return Ok(());
        };
        let methods = self.def.methods.clone();
        let site_of = |name: &str| {
            if let ExprKind::Impl(im) = &self.spec.kind
                && let Some(m) = im.methods.iter().find(|m| {
                    matches!(&m.kind, ExprKind::Bind(b)
                        if b.pattern.single_bind().is_some_and(|n| &**n == name))
                })
            {
                return m;
            }
            &*self.spec
        };
        let (res, _discarded) = bounds::in_task(true, || -> Result<()> {
            let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            let opened_target = self.def.target.reset_tvars_with(&mut known);
            let Ok(canonical) = resolve_target(&ctx.env, &opened_target) else {
                return Ok(());
            };
            let Type::Abstract { id, params: opened_params } = &canonical.typ else {
                return Ok(());
            };
            let mut param_tvars: SmallVec<[TVar; 4]> =
                SmallVec::with_capacity(opened_params.len());
            for p in opened_params.iter() {
                match p {
                    Type::TVar(tv) => param_tvars.push(tv.clone()),
                    _ => return Ok(()),
                }
            }
            let decl_params = ctx
                .env
                .abstract_declared_params(
                    *id,
                    canonical.resolved.as_ref().map(|(r, _)| r.as_ref()),
                )
                .filter(|ps| ps.len() == param_tvars.len());
            fn bound_mentions(t: &Type, cell: Option<&TVar>, name: &ArcStr) -> bool {
                fn go(
                    t: &Type,
                    cell: Option<&TVar>,
                    name: &ArcStr,
                    seen: &mut crate::typ::PinnedNodeSet,
                ) -> bool {
                    ensure_sufficient(|| {
                        if !seen.visit_node(t) {
                            return false;
                        }
                        match t {
                            Type::TVar(v) => {
                                cell.is_some_and(|tv| v.same_cell(tv))
                                    || v.name == *name
                                    || v.binding()
                                        .is_some_and(|b| go(&b, cell, name, seen))
                            }
                            Type::Param(n) => n == name,
                            _ => {
                                let mut hit = false;
                                t.for_each_child(&mut |c| {
                                    if !hit && go(c, cell, name, seen) {
                                        hit = true;
                                    }
                                });
                                hit
                            }
                        }
                    })
                }
                go(t, cell, name, &mut crate::typ::PinnedNodeSet::new())
            }
            let n = param_tvars.len();
            let mut order: SmallVec<[usize; 4]> = SmallVec::with_capacity(n);
            let mut done: SmallVec<[bool; 4]> = smallvec::smallvec![false; n];
            for _ in 0..n {
                let mut progressed = false;
                for i in 0..n {
                    if done[i] {
                        continue;
                    }
                    let ready = (0..n).all(|j| {
                        j == i || done[j] || {
                            let in_decl = decl_params.is_some_and(|ps| {
                                ps[i]
                                    .1
                                    .as_ref()
                                    .is_some_and(|b| bound_mentions(b, None, &ps[j].0))
                            });
                            let in_cell = param_tvars[i].cell_above().iter().any(|b| {
                                bound_mentions(
                                    b,
                                    Some(&param_tvars[j]),
                                    &param_tvars[j].name,
                                )
                            });
                            !in_decl && !in_cell
                        }
                    });
                    if ready {
                        done[i] = true;
                        order.push(i);
                        progressed = true;
                    }
                }
                if !progressed {
                    for i in 0..n {
                        if !done[i] {
                            done[i] = true;
                            order.push(i);
                        }
                    }
                    break;
                }
            }
            let mut union_subst: LPooled<AHashMap<usize, Type>> = LPooled::take();
            let mut decl_name_subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            let mut impl_name_subst: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            for &i in order.iter() {
                let tv = &param_tvars[i];
                let mut bounds_list: SmallVec<[Type; 2]> = SmallVec::new();
                if let Some(Some(db)) = decl_params.map(|ps| &ps[i].1) {
                    let sub = db.replace_tvars(&decl_name_subst).normalize();
                    if !matches!(sub, Type::Any) {
                        bounds_list.push(sub);
                    }
                }
                for c in tv.cell_above().iter() {
                    let sub = c
                        .replace_cells(&union_subst)
                        .unwrap_or_else(|| c.clone())
                        .replace_tvars(&impl_name_subst)
                        .normalize();
                    if !matches!(sub, Type::Any) && !bounds_list.contains(&sub) {
                        bounds_list.push(sub);
                    }
                }
                let union_ty = if bounds_list.len() == 1
                    && (is_exact_union_bound(&ctx.env, &bounds_list[0])
                        || matches!(&bounds_list[0], Type::Set(ms) if ms.len() >= 2))
                {
                    bounds_list[0].clone()
                } else {
                    let l_name = format_compact!("{}#l", tv.name);
                    let r_name = format_compact!("{}#r", tv.name);
                    let l_tv = TVar::empty_named(ArcStr::from(l_name.as_str()));
                    let r_tv = TVar::empty_named(ArcStr::from(r_name.as_str()));
                    for b in bounds_list.iter() {
                        l_tv.add_cell_constraint(b.clone());
                        r_tv.add_cell_constraint(b.clone());
                    }
                    let group = RigidGroup::from_tvars(
                        &[l_tv.clone(), r_tv.clone()],
                        Some(crate::typ::tvar::Level::TOP),
                        false,
                        0,
                    );
                    let l_r = group.map[&l_tv.cell_addr()].clone();
                    let r_r = group.map[&r_tv.cell_addr()].clone();
                    Type::Set(TypSlice::from_iter([l_r, r_r]))
                };
                union_subst.insert(tv.cell_addr(), union_ty.clone());
                impl_name_subst.insert(tv.name.clone(), union_ty.clone());
                if let Some((dname, _)) = decl_params.map(|ps| &ps[i]) {
                    decl_name_subst.insert(dname.clone(), union_ty);
                }
            }
            let union_target =
                opened_target.replace_cells(&union_subst).unwrap_or(opened_target);

            for (mname, bind) in methods.iter() {
                let Some(ftype) = method_ftype(&ctx.env, *bind) else { continue };
                let arity = ftype.args.len();
                let arg_types: SmallVec<[Type; 2]> =
                    (0..arity).map(|_| union_target.clone()).collect();
                let site = site_of(mname.as_str());
                let wrap_err = |e: anyhow::Error| {
                    bounds::freeze_err(&e);
                    Told::over(
                        e,
                        &format_compact!(
                            "impl {} for {}: method {mname} must work when two \
                             instantiations meet as a union (`{union_target}`); use \
                             `<`/`>`/`==` or `\"[...]\"` instead of `Ord::cmp`/`Eq::eq`/\
                             `Display::fmt` on a parametric payload",
                            self.trait_def.name,
                            self.def.target,
                        ),
                    )
                    .at(site)
                };
                let (inst_res, _) = bounds::in_task(true, || -> Result<()> {
                    let inst = ftype.instantiate(crate::typ::tvar::Level::TOP);
                    for (formal, actual) in inst.args.iter().zip(arg_types.iter()) {
                        formal
                            .typ
                            .check_contains(&ctx.env, actual)
                            .inspect_err(bounds::freeze_err)?;
                    }
                    bounds::end(&ctx.env).inspect_err(bounds::freeze_err)
                });
                if let Err(e) = inst_res {
                    return Err(wrap_err(e));
                }
                let def_val = ctx
                    .bind_to_lambda
                    .get(bind)
                    .or_else(|| {
                        ctx.fn_forward_resolutions
                            .get(bind)
                            .and_then(|lid| ctx.lambda_defs.get(lid))
                    })
                    .cloned();
                if let Some(def) =
                    def_val.as_ref().and_then(|v| v.downcast_ref::<LambdaDef>())
                {
                    let (body_res, _) = bounds::in_task(true, || -> Result<()> {
                        let inst = ftype.instantiate(crate::typ::tvar::Level::TOP);
                        for (formal, actual) in inst.args.iter().zip(arg_types.iter()) {
                            formal
                                .typ
                                .check_contains(&ctx.env, actual)
                                .inspect_err(bounds::freeze_err)?;
                        }
                        let mut args: SmallVec<[Node; 2]> =
                            arg_types.iter().map(|t| Nop::new(t.clone())).collect();
                        def.check_body_at_union(ctx, TypArc::new(inst), &mut args)
                            .inspect_err(bounds::freeze_err)?;
                        bounds::end(&ctx.env).inspect_err(bounds::freeze_err)
                    });
                    if let Err(e) = body_res {
                        return Err(wrap_err(e));
                    }
                }
            }
            Ok(())
        });
        res
    }

    // CR claude for claude: [bug/high] An `impl` with parameters gets no prototype any
    // more, so its methods are judged pure from the definition alone, where a trait
    // call resolves only if its argument is a plain annotated name
    // (`trait_call_receiver_type`). A generic `Eq` whose method calls
    // `Show::show(a.0.0)`, `array::sum([n, 1])`, `array::max` or `Collection::len` on a
    // concrete type is refused as impure at the build, after `--check` accepted it;
    // `let n: i64 = a.0.0; Show::show(n)` passes. 02006be5a runs it. The same change
    // lets an impure one through: a `Display` that calls `app({f: |v| count(v)},
    // p.0.0)`, with `let app = |{f}, x| f(x)`, builds and prints n=1, n=2, n=3 for one
    // value, and a map with such an `Ord` keeps one of three keys. That half is
    // (c-lambda-b-03), which the prototype used to cover. Read the receiver's type once
    // the definition has settled, or build the prototype at the impl's own parameters.
    // probe:
    // design/review-2026-12-26/repro/rev1228-09-generic-impl-trait-call-refused.gx,
    // rev1228-09-generic-impl-held-callback-impure.gx (rev1228-09)
    /// The core-trait prototypes: a call site per method over
    /// synthesized argument bindings of the target type, typechecked
    /// and statically resolved like any call, never updated. Returns the
    /// method bindings that received a prototype.
    fn build_prototypes(
        &mut self,
        ctx: &mut CompileCtx,
    ) -> Result<LPooled<IntSet<BindId>>> {
        let mut built: LPooled<IntSet<BindId>> = LPooled::take();
        let is_core = CoreTrait::of_id(self.def.trait_id).is_some();
        if !self.def.params.is_empty()
            || (!is_core
                && !self.trait_def.methods.iter().any(|m| !m.requires.is_empty()))
        {
            return Ok(built);
        }
        let scope = Scope { lexical: self.def.scope.clone(), ..Scope::root() };
        let top_id = self.spec.id;
        for (k, (name, bind)) in self.def.methods.clone().into_iter().enumerate() {
            if !is_core
                && !self
                    .trait_def
                    .methods
                    .iter()
                    .any(|m| *name == m.name && !m.requires.is_empty())
            {
                continue;
            }
            let Some(ftype) = method_ftype(&ctx.env, *bind) else {
                bail!("impl method {:?} is not a function", bind)
            };
            if !is_core
                && (ftype.vargs.is_some()
                    || !ftype.quantifiers.is_empty()
                    || ftype.args.iter().any(|a| !a.is_positional()))
            {
                continue;
            }
            let prefix = format_compact!("#proto{}_{k}", self.spec.id.inner());
            let call = bounds::scoped(|| -> Result<Option<SynthCall>> {
                let zmark = crate::ZonkMark::begin(ctx);
                let res = (|| -> Result<Option<SynthCall>> {
                    let instance = ftype.instantiate(current_level());
                    if !is_core
                        && instance.args.iter().any(|a| {
                            a.typ.has_unbound()
                                || crate::analysis::may_be_function(&a.typ, &ctx.env)
                        })
                    {
                        return Ok(None);
                    }
                    let types = instance.args.iter().map(|a| a.typ.clone());
                    Ok(Some(SynthCall::build(
                        ctx, &scope, &prefix, *bind, &ftype, types, top_id,
                    )?))
                })();
                match res {
                    Ok(call) => {
                        let mut memo = crate::typ::ZonkMemo::input_end();
                        zmark.zonk(ctx, &mut memo);
                        Ok(call)
                    }
                    Err(e) => {
                        bounds::freeze_err(&e);
                        zmark.discard(ctx);
                        Err(e)
                    }
                }
            })?;
            if let Some(call) = call {
                built.insert(*bind);
                self.prototypes.push(call);
            }
        }
        Ok(built)
    }
}

/// A declared impl keeps only the runtime methods
/// (`CoreTrait::runtime_method`) its implementation writes: a `Cast`
/// method it leaves out is the representation, an `Eq::hash` the type
/// alone. Registered here, where the implementation registers, never in
/// a module's check, which runs beside its siblings'.
fn narrow_to_implementation(
    ctx: &mut CompileCtx,
    declared: Arc<ImplDef>,
    implementation: &ImplDef,
) -> Fulfils {
    let mut methods = declared.methods.clone();
    for (name, _) in declared.methods.into_iter() {
        if CoreTrait::runtime_method(declared.trait_id, name)
            && !implementation.methods.contains_key(name)
        {
            methods.remove_cow(name);
        }
    }
    if methods.len() == declared.methods.len() {
        return Fulfils { entry: declared, narrowed: None };
    }
    // The narrowed entry is the implementation's own: it is identified
    // by the implementation that narrowed the declaration, so each load
    // gives back what it took and no other load's entry.
    let entry = Arc::new(ImplDef {
        methods,
        scope: implementation.scope.clone(),
        pos: implementation.pos,
        ..(*declared).clone()
    });
    ctx.env.replace_impl(&declared, entry.clone());
    Fulfils { entry, narrowed: Some(declared) }
}

/// Every supertrait of `trait_def` must have an implementation for
/// `im.target`, with `im.params` held rigid.
pub(crate) fn check_supertraits_implemented(
    env: &Env,
    trait_def: &TraitDef,
    im: &ImplDef,
) -> Result<()> {
    let target = if im.params.is_empty() {
        im.target.clone()
    } else {
        bounds::scoped(|| {
            let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            let opened = im.target.reset_tvars_with(&mut known);
            let tvs: SmallVec<[TVar; 4]> =
                im.params.iter().map(|sr| known[&sr.slot_addr()].clone()).collect();
            let map = RigidGroup::from_tvars(
                &tvs,
                Some(crate::typ::tvar::Level::TOP),
                false,
                0,
            )
            .map;
            opened.replace_cells(&map).unwrap_or(opened)
        })
    };
    for sup in trait_def.supers.iter() {
        if !env.type_implements(*sup, &target)? {
            let sup = env.trait_def(*sup).map(|d| d.name.clone());
            bail!(
                "impl {} for {}: {} is a supertrait of {}, so the type implements \
                 it too; write `impl {} for {}`",
                trait_def.name,
                im.target,
                sup.as_deref().unwrap_or("?"),
                trait_def.name,
                sup.as_deref().unwrap_or("?"),
                im.target
            )
        }
    }
    Ok(())
}

impl Impl {
    /// An implementation of a trait stands on one of each supertrait for
    /// the same target: what holds the trait is used where a supertrait is
    /// asked for. Judged once every implementation of the block is
    /// registered, so the order they are written in decides nothing.
    fn supertraits_implemented(&self, env: &Env) -> Result<()> {
        check_supertraits_implemented(env, &self.trait_def, &self.def)
    }

    /// `e` as [`taker_refusal`] says it where it arose at a method's value:
    /// the relation of what the method writes with the signature its `let`
    /// took.
    fn method_written(&self, e: anyhow::Error) -> anyhow::Error {
        let ExprKind::Impl(im) = &self.spec.kind else { return e };
        let Some(site) = e.downcast_ref::<ErrorSite>().map(|s| s.expr().id) else {
            return e;
        };
        let at = im.methods.iter().find_map(|m| match &m.kind {
            ExprKind::Bind(b) if b.value.unparen().id == site => Some(&b.value),
            _ => None,
        });
        match (at, taker_refusal(&e)) {
            (Some(value), Some(refusal)) => refusal.at(value.unparen()),
            _ => e,
        }
    }

    /// The scheme of the value the annotated `let` of method `id` holds,
    /// where the value is a definition.
    fn annotated_value(&self, id: BindId) -> Option<Type> {
        let mut value = None;
        self.body.for_each_child(&mut |n| {
            if let Some(b) = n.downcast_ref::<Bind>()
                && b.pattern.single_bind_id() == Some(id)
                && matches!(&b.spec.kind, ExprKind::Bind(e) if e.typ.is_some())
                && bounds::scheme(b.node.typ())
            {
                value = Some(b.node.typ().clone())
            }
        });
        value
    }

    /// Whether method `name` took the declared signature as its
    /// annotation ([`signature_of`]).
    fn method_took_declared(&self, name: &str) -> bool {
        matches!(&self.spec.kind, ExprKind::Impl(im)
            if im.methods.iter().any(|m| matches!(&m.kind, ExprKind::Bind(b)
                if b.typ.is_none()
                    && b.pattern.single_bind().is_some_and(|n| &**n == name)
                    && !has_lambda_tail(&b.value)
                    && !matches!(&b.value.unparen().kind, ExprKind::Lambda(_))
                    && !reads_binding(&b.value))))
    }

    /// Refuse a core-trait method (`Eq::eq`, `Ord::cmp`, `Display::fmt`) whose
    /// body directly applies its own trait's operator to a value of the impl's
    /// abstract type (which dispatches back to the same hook forever).
    fn check_core_self_recursion(&self, env: &Env) -> Result<()> {
        let Some(core) = CoreTrait::of_id(self.def.trait_id) else { return Ok(()) };
        let (method_name, self_params): (&str, &[usize]) = match core {
            CoreTrait::Eq => ("eq", &[0, 1]),
            CoreTrait::Ord => ("cmp", &[0, 1]),
            CoreTrait::Display => ("fmt", &[0]),
            CoreTrait::Cast => return Ok(()),
        };
        let target_id = match resolve_target(env, &self.def.target) {
            Ok(CanonicalTarget { typ: Type::Abstract { id, .. }, .. }) => id,
            _ => return Ok(()),
        };
        let ExprKind::Impl(im) = &self.spec.kind else { return Ok(()) };
        let Some(body_expr) = im.methods.iter().find_map(|m| match &m.kind {
            ExprKind::Bind(b)
                if b.pattern.single_bind().is_some_and(|n| &**n == method_name) =>
            {
                Some(&b.value)
            }
            _ => None,
        }) else {
            return Ok(());
        };
        let ExprKind::Lambda(lam) = &body_expr.unparen().kind else { return Ok(()) };
        let LambdaBody::Expr(body) = &lam.body else { return Ok(()) };
        let mut self_names: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut hint_name: Option<ArcStr> = None;
        for &idx in self_params {
            if let Some(arg) = lam.args.get(idx)
                && let StructurePattern::Bind(n) = &arg.pattern
            {
                if hint_name.is_none() {
                    hint_name = Some(n.name.clone());
                }
                self_names.insert(n.name.clone());
            }
        }
        let hint = hint_name.as_deref().unwrap_or("a");
        check_core_method_body(
            env,
            &self.def.scope,
            core,
            &self.def.target,
            target_id,
            hint,
            body,
            &mut self_names,
            false,
        )
    }

    fn unregister_impl(&self, env: &mut Env) {
        match &self.fulfils {
            None => env.unregister_impl(&self.def),
            Some(Fulfils { entry, narrowed: Some(declared) }) => {
                env.replace_impl(entry, declared.clone())
            }
            Some(Fulfils { narrowed: None, .. }) => (),
        }
    }

    /// Give back to the registry what this implementation registered:
    /// its own entry, or the declaration it narrowed. Another
    /// implementation's entry is not identified with this one, so a
    /// reload that unregistered this body and registered a new one
    /// finds nothing to give back. The hook sites of a type left with no
    /// implementation of a core trait go with it.
    fn give_back(&self, ctx: &mut ExecCtx<'_>) {
        // CR claude for claude: [bug/medium] An impl of Eq, Ord, Display or Cast is
        // lost to a function that outlives the block declaring it, while a user trait's
        // impl is kept. give_back unregisters the impl and drops its hook sites, and
        // take_site looks the hook up in the run-time env, whose view names no kept
        // entry (keep_impl). So `==`, sorting, map keys, printing and writers go back
        // to the default, and so does a function that calls `Eq::eq` or `Display::fmt`
        // by name. In the REPL, a function kept in a `let mut` past its block finds
        // none of the keys of a map it captured (the map was built in the impl's
        // order), prints `A(1)` where it printed `A<1>`, and fails a cast the check
        // accepted. design/module_system.md says what a kept function's view names
        // keeps its meaning; its 'Not kept' list has no exception for core traits. Only
        // a host that drops an expression reaches this: an impl in a function body is
        // refused. Fix: when the type is declared in the same block, keep its core
        // impls while a function made in that block lives, and let the hook lookup find
        // the kept entry by abstract id. Decide too what a bare value of the type held
        // outside prints and compares by: today it changes the same way. Probe:
        // design/review-2026-12-26/repro/t-env-b-core-impl-lost-on-drop.sh Also
        // reported as (x-rerun-2-02) with
        // x-rerun-2-core-impl-dropped-under-saved-fn.sh. (t-env-b-01)
        if self.fulfils.is_none() && self.def.load.is_none() {
            ctx.keep_impl(&self.def);
        }
        self.unregister_impl(&mut ctx.env);
        if self.fulfils.is_none()
            && let Some(t) = CoreTrait::of_id(self.def.trait_id)
        {
            super::coretraits::drop_sites(ctx, |env, of, id| {
                of == t && !env.implements(t, id)
            })
        }
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let def = Arc::<ImplDef>::decode(buf)?;
        let fulfils = Option::<Fulfils>::decode(buf)?;
        let trait_def = Arc::<TraitDef>::decode(buf)?;
        let body = decode_node(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut prototypes = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            let site = decode_node(ctx, buf)?;
            let args = SmallVec::<[BindId; 2]>::decode(buf)?;
            prototypes.push(SynthCall { site, args });
        }
        Ok(Self::with(spec, def, fulfils, trait_def, body, prototypes))
    }
}

impl Update for Impl {
    /// An instance checks this node as its definition's check did.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        _types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.body);
        self.prototypes.iter().for_each(|p| f(&p.site))
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.body);
        self.prototypes.iter_mut().for_each(|p| f(&mut p.site))
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Impl, buf);
        self.spec.encode(buf)?;
        self.def.encode(buf)?;
        self.fulfils.encode(buf)?;
        self.trait_def.encode(buf)?;
        self.body.image_encode(buf)?;
        encode_varint(self.prototypes.len() as u64, buf);
        for p in self.prototypes.iter() {
            p.site.image_encode(buf)?;
            p.args.encode(buf)?;
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.body.update(ctx);
        TagValue::phantom_ref()
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let mut seen = crate::typ::PinnedNodeSet::new();
        self.def.target.seed_refs_seen(&ctx.env, &mut seen);
        for sr in self.def.params.iter() {
            Type::Scheme(sr.clone()).seed_refs_seen(&ctx.env, &mut seen);
            for c in sr.bounds().iter() {
                c.check_bound(&ctx.env).at(&self.spec)?;
            }
        }
        if matches!(
            CoreTrait::of_id(self.def.trait_id),
            Some(CoreTrait::Eq | CoreTrait::Ord)
        ) {
            bounds::scoped(|| -> Result<()> {
                let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                let opened_target = self.def.target.reset_tvars_with(&mut known);
                let mut opened_params: SmallVec<[TVar; 4]> =
                    SmallVec::with_capacity(self.def.params.len());
                let mut opened_constraints: LPooled<Vec<(TVar, Type)>> = LPooled::take();
                for sr in self.def.params.iter() {
                    if let Some(tv) = known.get(&sr.slot_addr()) {
                        opened_params.push(tv.clone());
                        for c in tv.cell_above().iter() {
                            opened_constraints.push((tv.clone(), c.clone()));
                        }
                    }
                }
                check_core_eq_ord_head(
                    &ctx.env,
                    &self.trait_def,
                    &opened_target,
                    &opened_params,
                    &opened_constraints,
                )
            })
            .at(&self.spec)?;
        }
        self.supertraits_implemented(&ctx.env).at(&self.spec)?;
        // a method that took the declared signature ([`signature_of`])
        // decides none of its variables
        let mut took: LPooled<AHashSet<BindId>> = LPooled::take();
        for (name, id) in self.def.methods.iter() {
            if self.method_took_declared(name) {
                took.insert(*id);
            }
        }
        mark_rigid_binds(&mut self.body, &took);
        wrap!(self.body, self.body.typecheck0(ctx).map_err(|e| self.method_written(e)))?;
        for d in self.trait_def.methods.iter() {
            let Some(id) = self.def.methods.get(d.name.as_str()) else { continue };
            let Some(bind) = ctx.env.by_id.get(id) else { continue };
            let declared = Type::Fn(TypArc::new(method_sig_at(&d.typ, &self.def.target)));
            let told = |e: anyhow::Error| {
                let told = format_compact!(
                    "method {} of impl {} for {} does not implement the declared {}",
                    d.name,
                    self.trait_def.name,
                    self.def.target,
                    declared.resolve_tvars()
                );
                Told::over(e, &told)
            };
            fits_declared(ctx, &bind.typ.clone(), &declared).map_err(told)?;
            // an annotated let is its annotation, which may be the
            // declaration itself: the value it holds is what must be the
            // declared signature, where that is a definition of its own
            if let Some(value) = self.annotated_value(*id) {
                fits_declared(ctx, &value, &declared).map_err(told)?
            }
        }
        self.check_core_self_recursion(&ctx.env)?;
        self.check_parametric_eq_ord_union_safe(ctx)?;
        Ok(())
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.body, self.body.typecheck1(ctx))?;
        let prototyped = if self.prototypes.is_empty() {
            wrap!(self.body, self.build_prototypes(ctx))?
        } else {
            LPooled::take()
        };
        let site_of = |name: &str| {
            if let ExprKind::Impl(im) = &self.spec.kind
                && let Some(m) = im.methods.iter().find(|m| {
                    matches!(&m.kind, ExprKind::Bind(b)
                        if b.pattern.single_bind().is_some_and(|n| &**n == name))
                })
            {
                return m;
            }
            &*self.spec
        };
        check_method_assertions(
            ctx,
            &self.trait_def.name,
            &self.trait_def.methods,
            true,
            &prototyped,
            |m| Some((*self.def.methods.get(m.name.as_str())?, site_of(&m.name))),
        )?;
        Ok(())
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if CoreTrait::of_id(self.def.trait_id) == Some(CoreTrait::Ord)
            && self.def.load.is_some()
            && let Some(fulfils) = &self.fulfils
        {
            super::coretraits::forget_replaced_ord(
                ctx,
                fulfils.entry.methods.get("cmp").copied(),
            );
        }
        self.body.delete(ctx);
        for p in self.prototypes.iter_mut() {
            p.delete(ctx)
        }
        self.give_back(ctx);
    }

    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        if CoreTrait::of_id(self.def.trait_id) == Some(CoreTrait::Ord)
            && self.def.load.is_some()
            && let Some(fulfils) = &self.fulfils
        {
            super::coretraits::record_replaced_ord(
                ctx,
                fulfils.entry.methods.get("cmp").copied(),
                &self.spec,
            );
        }
        self.for_each_child_mut(&mut |c| c.unregister(ctx));
        self.unregister_impl(&mut ctx.env);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.body.sleep(ctx)
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn view(&self) -> NodeView<'_> {
        NodeView::Impl(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        self.body.fuse(ctx)
    }
}

impl CallSite {
    /// Resolve a trait method call to an implementation by the self
    /// argument's type. A self type nothing produced into settles to ⊥
    /// and the call is a standing bottom; a union self type lowers to a
    /// select.
    pub(super) fn resolve_trait_call(
        &mut self,
        ctx: &mut CompileCtx,
        tm: TraitMethodRef,
    ) -> Result<Option<Node>> {
        let Some(def) = ctx.env.trait_def(tm.trait_id) else {
            bailat!(self.spec, "trait method call through an unknown trait")
        };
        let m = &def.methods[tm.index];
        let Some(ftype) = self.ftype.as_ref() else { return Ok(None) };
        // Dispatch reasons per union member, so the self type must be in
        // union normal form with its cells settled first.
        let receiver_pos = m
            .self_index
            .map(|idx| m.typ.args[..idx].iter().filter(|a| a.is_positional()).count());
        let self_slot = receiver_pos.and_then(|pos| {
            ftype.args.iter().enumerate().filter(|(_, a)| a.is_positional()).nth(pos)
        });
        let (self_idx, mut self_t) = match self_slot {
            Some((i, a)) => {
                let mut tvs: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
                a.typ.collect_tvars(&mut tvs);
                for (_, tv) in tvs.drain() {
                    wrap!(self, bounds::settle_left(&ctx.env, &tv))?;
                }
                (i, a.typ.resolve_tvars().normalize())
            }
            None => {
                bailat!(
                    self.spec,
                    "{}::{} called without its self argument",
                    def.name,
                    m.name
                )
            }
        };
        // a self only ⊥ reached is never produced: nothing to dispatch
        let bottom = |t: &Type| matches!(t, Type::Bottom);
        match &self_t {
            Type::Bottom => return self.lower_bottom_self(ctx),
            Type::App(head, _) if head.with_deref(|h| h.is_some_and(bottom)) => {
                return self.lower_bottom_self(ctx);
            }
            _ => (),
        }
        if !def.hole {
            while let Type::Ref(tr) = &self_t
                && ctx.env.trait_of_ref(tr).is_none()
            {
                self_t = self_t.lookup_ref(&ctx.env)?;
            }
        }
        // a function type's own quantifiers are known: it is generic in them
        let unknown = {
            let mut tvs: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
            self_t.collect_tvars(&mut tvs);
            tvs.values().any(|tv| Type::TVar(tv.clone()).has_unbound())
        };
        if unknown {
            if ctx.def_gate_depth > 0 {
                return Ok(None);
            }
            bailat!(
                self.spec,
                "cannot resolve {}::{}: the type of its self argument ({}) is not \
                 known at this call; annotate it",
                def.name,
                m.name,
                self_t
            )
        }
        if let Some(core) = CoreTrait::of_id(def.id).filter(|c| c.structural()) {
            return self.lower_core_call(ctx, core);
        }
        // a union self dispatches per member, as the check judged it
        if !def.hole && Type::trait_dispatches_by_member(&ctx.env, def.id, &self_t)? {
            let members = Type::dispatch_members_of(&ctx.env, def.id, &self_t)?;
            if let Some((a, b)) = Type::dispatch_crossing(&ctx.env, &members)? {
                let why = Type::crossing_refusal(&def.name, &self_t, a, b);
                return Err(why.at(&self.spec));
            }
            let members = Type::dispatch_arms_of(&ctx.env, def.id, &self_t)?;
            return self.lower_trait_union(ctx, &def, tm.index, &self_t, &members);
        }
        // A constructor trait selects by the receiver's outermost form.
        if def.hole {
            // CR claude for claude: [bug/medium] The check accepts a constructor-trait
            // call whose receiver is a bare variant, since `` `Some(i64) `` fits the
            // implementation's filled target `Opt<'a>` in `apply_method_typing`
            // (typ/bounds/uses.rs), but `receiver_constructor` cannot split a variant
            // type into a constructor and a last parameter, so the build refuses the
            // same call: `` Fun::fm(`Some(1), f) `` under `impl Fun for Opt<'_>` checks
            // and then fails with "`Some(i64) is not a type constructor". The check
            // already refuses the whole union written structurally (`` [`Some(i64),
            // `None] ``: "a constructor trait requires one type constructor"), so it
            // should refuse the lone variant too, where the method use is applied, and
            // say to annotate the value with the named type: with `let v: Opt<i64> =
            // ..` both accept. probe:
            // design/review-2026-12-26/repro/x-traits-abstract-ctor-trait-unnamed-variant.gx
            // (x-traits-abstract-03)
            self_t = match receiver_constructor(&ctx.env, &self_t)? {
                Some((ctor, receiver)) => {
                    // the implementation is called with the receiver as
                    // the one application its signature writes
                    if receiver != self_t {
                        let args = ftype.args.iter().enumerate().map(|(j, a)| {
                            let typ = if j == self_idx {
                                receiver.clone()
                            } else {
                                a.typ.clone()
                            };
                            FnArgType { kind: a.kind.clone(), typ }
                        });
                        let args = TypSlice::from_iter(args);
                        self.ftype =
                            Some(TypArc::new(FnType { args, ..(**ftype).clone() }))
                    }
                    ctor
                }
                None => bailat!(
                    self.spec,
                    "cannot resolve {}::{}: {} is not a type constructor (it has no \
                     last type parameter for {} to abstract over)",
                    def.name,
                    m.name,
                    self_t,
                    def.name
                ),
            };
        }
        let Some(im) = ctx.env.find_impl(def.id, &self_t)? else {
            bailat!(self.spec, "no implementation of {} for {}", def.name, self_t)
        };
        let bind = method_bind(&def, m, &im, &self_t).at(&self.spec)?;
        self.retarget(ctx, bind);
        if !ctx.var_written(bind)
            && let Some(fv) = ctx.bind_to_lambda.get(&bind).cloned()
            && let Some(ldef) = fv.downcast_ref::<LambdaDef>()
        {
            self.record_resolved_def(Some(bind), ldef);
            self.resolve_static(ctx, ldef)?;
        }
        Ok(None)
    }

    /// A call whose self argument is never produced: `never(<args>)`,
    /// its arguments still live.
    fn lower_bottom_self(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        let (mut operands, names) = self.take_operands(None)?;
        let spec = (*self.spec).clone();
        let args = names.iter().map(|(_, n)| {
            Expr::synth(&spec, ExprKind::Ref { name: ModPath::from([n.clone()]) })
        });
        let e =
            Expr::synth(&spec, ExprKind::Never { typ: None, args: Arc::from_iter(args) });
        let scope = self.scope.clone();
        let node = lower_over_operands(
            ctx,
            self.flags,
            &scope,
            &spec,
            self.top_id,
            operands.drain(..).map(|(n, node)| (n, node, None)),
            e,
        )?;
        self.lowering(ctx, node).map(Some)
    }

    /// A core trait's dispatcher is the operator it stands behind:
    /// `Eq::eq(a, b)` is `a == b`, `Display::fmt(x)` is `"[x]"`,
    /// `Ord::cmp(a, b)` is a three-way `Cmp` node.
    fn lower_core_call(
        &mut self,
        ctx: &mut CompileCtx,
        core: CoreTrait,
    ) -> Result<Option<Node>> {
        let (mut operands, names) = self.take_operands(None)?;
        let spec = (*self.spec).clone();
        if core == CoreTrait::Ord {
            let mut iter = operands.drain(..);
            let (Some((_, lhs)), Some((_, rhs))) = (iter.next(), iter.next()) else {
                bailat!(spec, "core trait call without its other argument")
            };
            let node = super::op::Cmp::new(self.spec.clone(), lhs, rhs);
            return self.lowering(ctx, node).map(Some);
        }
        let mk = |kind: ExprKind| Expr::synth(&spec, kind);
        let mut positional = names
            .iter()
            .filter(|(l, _)| l.is_none())
            .map(|(_, n)| mk(ExprKind::Ref { name: ModPath::from([n.clone()]) }));
        let (Some(a), b) = (positional.next(), positional.next()) else {
            bailat!(spec, "core trait call without its self argument")
        };
        let (a, b) = (&a, b.as_ref());
        let e = match (core, b) {
            (CoreTrait::Display, _) => {
                mk(ExprKind::StringInterpolate { args: Arc::from_iter([a.clone()]) })
            }
            (CoreTrait::Eq, Some(b)) => mk(ExprKind::BinOp {
                op: crate::expr::BinOp::Eq,
                lhs: Arc::new(a.clone()),
                rhs: Arc::new(b.clone()),
            }),
            (CoreTrait::Ord, _) => unreachable!("Ord lowered directly to Cmp"),
            (CoreTrait::Eq, None) => {
                bailat!(spec, "core trait call without its other argument")
            }
            (CoreTrait::Cast, _) => unreachable!("Cast has no operator"),
        };
        let scope = self.scope.clone();
        let node = lower_over_operands(
            ctx,
            self.flags,
            &scope,
            &spec,
            self.top_id,
            operands.drain(..).map(|(n, node)| (n, node, None)),
            e,
        )?;
        self.lowering(ctx, node).map(Some)
    }

    /// Dispatch over a union self type: the call becomes
    ///
    /// ```text
    /// { let #s = <self>; let #a0 = <arg0>; ..;
    ///   select #s { M1 as #t => <impl M1>(#t, #a0, ..), M2 as #t => .. } }
    /// ```
    ///
    /// The implementation bindings are named by id (`#bind::N`). An arm
    /// whose member shares a constructor with another calls over `let #t:
    /// M = #t`. The select is compiled as a dispatch ([`CFlag::Dispatch`]):
    /// it is a call, and emits what the method it takes emits.
    fn lower_trait_union(
        &mut self,
        ctx: &mut CompileCtx,
        def: &TraitDef,
        index: usize,
        self_t: &Type,
        members: &[Type],
    ) -> Result<Option<Node>> {
        let m = &def.methods[index];
        let mut targets: LPooled<Vec<(Type, BindId)>> = LPooled::take();
        for mem in members.iter() {
            let Some(im) = ctx.env.find_impl(def.id, mem)? else {
                bailat!(
                    self.spec,
                    "no implementation of {} for {mem}, a member of the self type {}",
                    def.name,
                    Type::Set(TypSlice::from_iter(members.iter().cloned()))
                )
            };
            let bind = method_bind(def, m, &im, mem).at(&self.spec)?;
            targets.push((mem.clone(), bind));
        }
        let spec = (*self.spec).clone();
        let mk = |kind: ExprKind| Expr::synth(&spec, kind);
        let self_key = self
            .ftype
            .as_ref()
            .and_then(|ft| ArgKey::of_formals(&ft.args).nth(m.self_index?));
        let (mut operands, names) = self.take_operands(self_key.as_ref())?;
        let call_args: LPooled<Vec<(Option<ArcStr>, Expr)>> = names
            .iter()
            .map(|(label, name)| {
                let arg = if name == "#s" { literal!("#t") } else { name.clone() };
                (label.clone(), mk(ExprKind::Ref { name: ModPath::from([arg]) }))
            })
            .collect();
        let arms = targets.drain(..).enumerate().map(|(i, (mem, bind))| {
            let bind = format_compact!("{}", bind.inner());
            let f = mk(ExprKind::Ref {
                name: ModPath::from([literal!("#bind"), ArcStr::from(bind.as_str())]),
            });
            let call = mk(ExprKind::Apply(ApplyExpr {
                function: Arc::new(f),
                args: Arc::from_iter(call_args.iter().cloned()),
            }));
            // the select types the bind as `mem` and its part of each
            // member sharing the constructor: every one a value of `mem`
            let shared = members
                .iter()
                .enumerate()
                .any(|(j, o)| j != i && o.shares_constructor(&mem));
            let call = match shared {
                false => call,
                true => {
                    let own = mk(ExprKind::Bind(Arc::new(BindExpr {
                        kind: BindKind::Plain,
                        pattern: StructurePattern::Bind(literal!("#t").into()),
                        typ: Some(mem.clone()),
                        value: mk(ExprKind::Ref {
                            name: ModPath::from([literal!("#t")]),
                        }),
                    })));
                    mk(ExprKind::Block { exprs: Arc::from_iter([own, call]) })
                }
            };
            // CR claude for claude: [bug/medium] The arm for a member is a written test
            // of the member's type, and `Solving::tested` reads a ⊥ in a written test
            // as `Any`. For a member such as `B<Array<_>>` (what `B([])` is, under
            // `type B<'a> = Abstract<'a>`) the arm tests for `B<Array<Any>>`, and since
            // abstract parameters are invariant the member matches no arm: the check
            // accepts `let mut v = null; v <- B([]); Show::show(v)` and the build
            // refuses it with "missing match cases: nothing matches B<Array<_>>".
            // `bottom_below` (D50) lets through only a parameter that is itself ⊥.
            // Where the representation only reads the parameter, one that holds ⊥
            // inside it should pass too when it is below the other side's parameter
            // (`Array<⊥>` under `Array<T>`, never under `string`), so the test has to
            // see both parameters. Its three callers need the same rule: the relation
            // in `sub.rs`, the routing in `same_params`, and the run-time test in
            // `is_a_int`. probe:
            // design/review-2026-12-26/repro/x-traits-abstract-union-dispatch-empty-param.gx
            // (x-traits-abstract-02)
            let pat = Pattern {
                type_predicate: Some(mem),
                structure_predicate: StructurePattern::Bind(literal!("#t").into()),
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            };
            (pat, call)
        });
        let select = mk(ExprKind::Select(SelectExpr {
            arg: Arc::new(mk(ExprKind::Ref { name: ModPath::from([literal!("#s")]) })),
            arms: Arc::from_iter(arms),
        }));
        let scope = self.scope.clone();
        let node = lower_over_operands(
            ctx,
            self.flags | CFlag::Dispatch,
            &scope,
            &spec,
            self.top_id,
            operands.drain(..).map(|(n, node)| {
                let typ = (n == "#s").then(|| self_t.clone());
                (n, node, typ)
            }),
            select,
        )?;
        self.lowering(ctx, node).map(Some)
    }
}
