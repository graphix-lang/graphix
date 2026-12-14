use super::{
    Any, Block, Connect, ConnectDeref, Constant, Never, Owed, Sample, StringInterpolate,
    TypeCast,
    array::{Array, ArrayRef, ArraySlice, ListLit},
    bind::{Bind, ByRef, Deref, Ref},
    callsite::{CallSite, SiteKind},
    data::{Construct, Struct, StructRef, StructWith, Tuple, TupleRef, Variant},
    error::{Qop, SeqAbort, SeqGuard},
    fork_control::{ForkControl, ForkKind},
    lambda::Lambda,
    module::Module,
    op::{Add, And, Div, Eq, Gt, Gte, Lt, Lte, Mod, Mul, Ne, Or, Sub, Unary, UnaryOp},
    select::Select,
    seq_machine::{SeqCapture, SeqMachine},
};
use crate::{
    BindId, CFlag, CompileCtx, DefAssertion, DefAssertionKind, Node, NodeView, PrintFlag,
    Scope, bailat,
    expr::{
        ApplyExpr, Arg, ArgKind, At, Attr, BinOp, Decorations, Expr, ExprId, ExprKind,
        LambdaBody, LambdaExpr, ModPath, ModuleKind, Name, SelectExpr, StructExpr,
        StructWithExpr, StructurePattern, print::PrettyDisplay,
    },
    format_with_flags,
    ide::{ModuleRefSite, ScopeMapEntry},
    node::{
        ExplicitParens, Nop,
        map::{Map, MapRef},
        op::{CheckedAdd, CheckedDiv, CheckedMod, CheckedMul, CheckedSub},
    },
    stack::ensure_sufficient,
    typ::{TVar, Type, tvar::AtLevel},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// What expression forms a position admits.
#[derive(Clone, Copy)]
enum Pos {
    /// A value is read here: neither declarations (`let`) nor connects (`<-`).
    Value,
    /// A body or discard position where a connect (`<-`) is allowed, not `let`.
    Sink,
    /// Statement position: declarations (`let`) and connects (`<-`) are allowed.
    Statement,
}

impl Pos {
    fn allows_connect(self) -> bool {
        !matches!(self, Self::Value)
    }

    fn allows_bind(self) -> bool {
        matches!(self, Self::Statement)
    }
}

/// Every per-kind `compile` recurses back through here or through
/// [`compile_module`], so these two are where graph construction
/// descends the program tree, and where it takes stack headroom for
/// however deeply the program nests.
pub(crate) fn compile(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Expr,
    scope: &Scope,
    top_id: ExprId,
) -> Result<Node> {
    // a part of a definition's value that is no definition itself is
    // one value, of the level around the definition
    let _outside = super::bind::outside(&spec).map(AtLevel::enter);
    ensure_sufficient(|| compile_inner(ctx, flags, spec, scope, top_id, Pos::Value))
}

/// [`compile`] a body or discard position: a connect (`<-`) compiles here,
/// and nowhere a value is read.
pub(crate) fn compile_sink(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Expr,
    scope: &Scope,
    top_id: ExprId,
) -> Result<Node> {
    let _outside = super::bind::outside(&spec).map(AtLevel::enter);
    ensure_sufficient(|| compile_inner(ctx, flags, spec, scope, top_id, Pos::Sink))
}

/// [`compile`] a statement: a `let` compiles here, and nowhere a value
/// is expected.
pub(crate) fn compile_statement_expr(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Expr,
    scope: &Scope,
    top_id: ExprId,
) -> Result<Node> {
    let _outside = super::bind::outside(&spec).map(AtLevel::enter);
    ensure_sufficient(|| compile_inner(ctx, flags, spec, scope, top_id, Pos::Statement))
}

/// The lambda a definition-asserting attribute annotates: the node's
/// own, or its `let`'s value, seen through parentheses.
fn annotated_lambda(node: &Node) -> Option<crate::LambdaId> {
    let mut view = node.view();
    loop {
        view = match view {
            NodeView::Bind(b) => b.node.view(),
            NodeView::ExplicitParens(p) => p.n.view(),
            NodeView::Lambda(l) => return l.lambda_id(),
            _ => return None,
        }
    }
}

/// The fork control `attr` asks for, if it is `#[parallel]`,
/// `#[parallel(grain)]` or `#[serial]`.
fn fork_kind(spec: &Expr, attr: &crate::expr::Attr) -> Result<Option<ForkKind>> {
    let grain = match &*attr.args {
        [] => None,
        [g] if attr.name == "parallel" => match &g.kind {
            ExprKind::Constant(Value::I64(n)) if *n > 0 && *n <= u32::MAX as i64 => {
                Some(*n as u32)
            }
            _ => bailat!(spec, "#[parallel(grain)] takes a positive integer literal"),
        },
        _ if attr.name == "parallel" => {
            bailat!(
                spec,
                "#[parallel] takes at most one argument, a positive integer literal"
            )
        }
        _ if ForkKind::of(&attr.name, None).is_some() => {
            bailat!(spec, "#[{}] takes no arguments here", attr.name)
        }
        _ => None,
    };
    Ok(ForkKind::of(&attr.name, grain))
}

/// `spec`'s decorations split in two: the fork-control attributes, and
/// everything else.
fn split_fork(dec: &Decorations) -> (SmallVec<[Attr; 2]>, Decorations) {
    let (fork, kept): (SmallVec<[_; 2]>, SmallVec<[_; 2]>) =
        dec.attrs.iter().cloned().partition(|a| ForkKind::of(&a.name, None).is_some());
    (fork, Decorations { attrs: kept.into_iter().collect(), ..dec.clone() })
}

/// `e` with `attrs` added to its decorations.
fn decorated(e: &Expr, attrs: impl IntoIterator<Item = Attr>) -> Expr {
    let mut e = e.clone();
    let mut dec = e.dec.as_deref().cloned().unwrap_or_default();
    dec.attrs = dec.attrs.iter().cloned().chain(attrs).collect();
    e.dec = Some(Arc::new(dec));
    e
}

/// A lambda literal, under any parens, with the fork-control attributes
/// `fork` moved onto its body: they apply to every instance's body. The
/// parens' own attributes stay on the lambda.
fn fork_on_lambda(e: &Expr, fork: &[Attr]) -> Option<Expr> {
    let mut lambda = e;
    let mut outer: SmallVec<[Attr; 2]> = SmallVec::new();
    loop {
        if let Some(dec) = &lambda.dec {
            outer.extend(dec.attrs.iter().cloned());
        }
        match &lambda.kind {
            ExprKind::ExplicitParens(inner) => lambda = inner,
            _ => break,
        }
    }
    let ExprKind::Lambda(l) = &lambda.kind else { return None };
    let LambdaBody::Expr(body) = &l.body else { return None };
    let mut l = (**l).clone();
    l.body = LambdaBody::Expr(decorated(body, fork.iter().cloned()));
    let mut value = lambda.clone();
    value.kind = ExprKind::Lambda(Arc::new(l));
    value.dec = None;
    Some(decorated(&value, outer))
}

/// `spec`, carrying a fork-control attribute, with the attribute moved
/// where it governs: onto a `let`'s value, or onto the body of the
/// lambda a `let` defines or `spec` is; `None` for anything else.
fn fork_on_body(spec: &Expr) -> Option<Expr> {
    let dec = spec.dec.as_ref()?;
    let (fork, kept) = split_fork(dec);
    let mut spec = match &spec.kind {
        ExprKind::Bind(b) => {
            let value = fork_on_lambda(&b.value, &fork)
                .unwrap_or_else(|| decorated(&b.value, fork.iter().cloned()));
            let mut bind = (**b).clone();
            bind.value = value;
            let mut spec = spec.clone();
            spec.kind = ExprKind::Bind(Arc::new(bind));
            spec.dec = None;
            spec
        }
        // parens are grouping: fork_on_lambda sees through them
        ExprKind::Lambda(_) | ExprKind::ExplicitParens(_) => {
            let mut bare = spec.clone();
            bare.dec = None;
            fork_on_lambda(&bare, &fork)?
        }
        _ => return None,
    };
    let attrs: SmallVec<[Attr; 2]> = kept
        .attrs
        .iter()
        .cloned()
        .chain(spec.dec.iter().flat_map(|d| d.attrs.iter().cloned()))
        .collect();
    spec.dec = Some(Arc::new(Decorations { attrs: attrs.into_iter().collect(), ..kept }));
    Some(spec)
}

fn compile_inner(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Expr,
    scope: &Scope,
    top_id: ExprId,
    pos: Pos,
) -> Result<Node> {
    if ctx.env.ide.is_lsp() {
        ctx.env.push_scope_map_entry(ScopeMapEntry {
            pos: spec.pos,
            end: spec.end.get(),
            ori: spec.ori.clone(),
            scope: scope.lexical.clone(),
        });
    }
    // Definition-asserting and fork-control attribute names are
    // compiler-reserved; any other attribute must be registered or it is
    // an error.
    let mut def_asserts: SmallVec<[DefAssertionKind; 2]> = SmallVec::new();
    let mut fork: Option<ForkKind> = None;
    let mut flags = flags;
    if let Some(dec) = &spec.dec {
        for attr in dec.attrs.iter() {
            if attr.name == crate::expr::seq::RUN_EVENT {
                flags |= CFlag::RunEvent;
                continue;
            }
            if let Some(k) = fork_kind(&spec, attr)? {
                if fork.replace(k).is_some() {
                    bailat!(spec, "at most one of #[parallel] and #[serial]");
                }
                continue;
            }
            if !attr.args.is_empty() {
                bailat!(spec, "#[{}] takes no arguments", attr.name)
            }
            match DefAssertionKind::from_name(&attr.name) {
                Some(k) => def_asserts.push(k),
                None => {
                    if ctx.lookup_attribute(&attr.name).is_none() {
                        bailat!(spec, "unknown attribute #[{}]", attr.name);
                    }
                    if ctx.body.as_ref().is_some_and(|body| body.checking) {
                        continue;
                    }
                    let mut census = ctx.attr_census.lock();
                    if !census.iter().any(|e| e.id == spec.id) {
                        census.push(spec.clone());
                    }
                }
            }
        }
    }
    if let Some(kind) = fork {
        // on a definition it applies to the body of every instance
        if let Some(spec) = fork_on_body(&spec) {
            return compile_inner(ctx, flags, spec, scope, top_id, pos);
        }
        // the child keeps its id and every other attribute; the wrapper is
        // an expression of its own carrying the fork alone
        let dec = spec.dec.as_ref().expect("a fork attribute decorates");
        let (fork, kept) = split_fork(dec);
        let mut child = spec.clone();
        child.dec = Some(Arc::new(kept));
        let mut wrapper = spec.clone();
        wrapper.id = ExprId::new();
        wrapper.dec = Some(Arc::new(Decorations {
            attrs: fork.into_iter().collect(),
            ..Decorations::default()
        }));
        let node = compile_inner(ctx, flags, child, scope, top_id, pos)?;
        return Ok(ForkControl::new(ctx.shared_spec(wrapper), kind, node));
    }
    if !def_asserts.is_empty() {
        let shared = ctx.shared_spec(spec.clone());
        let node =
            compile_kind(ctx, flags, &shared, scope, top_id, pos).sited(&shared)?;
        let Some(id) = annotated_lambda(&node) else {
            bailat!(spec, "#[{}] annotates a function definition", def_asserts[0].name());
        };
        // a check never analyzes, so nothing would retire the assertion
        if flags.contains(CFlag::CheckOnly) {
            return Ok(node);
        }
        let mut pending = ctx.def_assertions.lock();
        for kind in def_asserts.drain(..) {
            if !pending.iter().any(|a| a.id == id && a.kind == kind) {
                pending.push(DefAssertion {
                    id,
                    kind,
                    spec: spec.clone(),
                    flags,
                    said: false,
                });
            }
        }
        return Ok(node);
    }
    let spec = ctx.shared_spec(spec);
    compile_kind(ctx, flags, &spec, scope, top_id, pos).sited(&spec)
}

/// Compile a `mod` declaration, from statement position (a block or
/// module body, [`crate::compile_stmt`]) or a dynamic module in value
/// position. `predeclared`: the enclosing block registered the module's
/// path already, so it is not a duplicate.
pub(crate) fn compile_module(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Arc<Expr>,
    scope: &Scope,
    top_id: ExprId,
    name: &Name,
    value: &ModuleKind,
    predeclared: bool,
) -> Result<Node> {
    ensure_sufficient(|| {
        compile_module_inner(ctx, flags, spec, scope, top_id, name, value, predeclared)
    })
}

fn compile_module_inner(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Arc<Expr>,
    scope: &Scope,
    top_id: ExprId,
    name: &Name,
    value: &ModuleKind,
    predeclared: bool,
) -> Result<Node> {
    let enclosing = scope;
    let scope = scope.append(name);
    if matches!(value, ModuleKind::Unresolved { .. }) {
        bailat!(spec, "external modules are not allowed in this context")
    }
    let claimed =
        predeclared && ctx.env.claim_predeclared_module(&enclosing.lexical, name);
    if !claimed && ctx.env.lexical.modules.contains(&scope.lexical) {
        bailat!(spec, "duplicate module definition {}", scope.lexical)
    }
    ctx.env.lexical.modules.insert_cow(scope.lexical.clone());
    // the module's own file, where its body's errors are
    let body_ori = value.implementation_origin().cloned();
    if ctx.env.ide.is_lsp() {
        ctx.env.push_module_reference(ModuleRefSite {
            pos: name.pos_or(crate::SourcePosition::NOWHERE),
            ori: spec.ori.clone(),
            name: crate::expr::ModPath::from([name.as_str()]),
            canonical: scope.lexical.clone(),
            def_ori: body_ori.clone(),
            segments: None,
        });
    }
    match value {
        ModuleKind::Unresolved { .. } => unreachable!(),
        ModuleKind::Resolved { exprs, sig: None, from_interface: _ } => {
            let declared = Some(scope.lexical.clone());
            let res =
                Block::compile(ctx, flags, spec, &scope, top_id, true, declared, exprs);
            // no interface hides anything, an abstract type's representation
            // included
            if res.is_ok() {
                ctx.env.publish_abstract_reps_at(&scope.lexical);
            }
            match body_ori {
                Some(ori) => res.with_context(|| ori),
                None => res,
            }
        }
        ModuleKind::Resolved { exprs, sig: Some(sig), from_interface: _ } => {
            Module::compile_static(
                ctx,
                flags,
                spec.clone(),
                &scope,
                sig.clone(),
                exprs.clone(),
                top_id,
            )
        }
        ModuleKind::Dynamic { sig, source } => Module::compile_dynamic(
            ctx,
            flags,
            spec.clone(),
            enclosing,
            &scope,
            sig.clone(),
            source.clone(),
            top_id,
        ),
    }
}

/// The refusal of a declaration where a value is expected.
fn not_an_expression(spec: &Expr, what: &str) -> Result<Node> {
    bailat!(
        spec,
        "{what} is not an expression — it may only appear as a statement in a \
         block or module body, not where a value is expected"
    )
}

fn compile_kind(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: &Arc<Expr>,
    scope: &Scope,
    top_id: ExprId,
    pos: Pos,
) -> Result<Node> {
    macro_rules! binop {
        ($op:ident, $lhs:expr, $rhs:expr) => {
            $op::compile(ctx, flags, spec.clone(), scope, top_id, $lhs, $rhs)
        };
    }
    match &spec.kind {
        ExprKind::NoOp => Ok(Nop::new(Type::Bottom)),
        ExprKind::ExplicitParens(s) => ExplicitParens::compile(
            ctx,
            flags,
            spec.clone(),
            (**s).clone(),
            scope,
            top_id,
            pos.allows_connect(),
        ),
        ExprKind::Constant(v) => {
            let typ = Type::of_literal(v).at(spec)?;
            Ok(Constant::new(v.clone(), typ, spec.clone()))
        }
        ExprKind::Block { exprs }
            if exprs.last().is_some_and(|e| matches!(e.kind, ExprKind::Bind(_))) =>
        {
            bailat!(
                exprs[exprs.len() - 1],
                "a block's value is its last statement, and a let has none: end the \
                 block with an expression"
            )
        }
        ExprKind::Block { exprs } => {
            let scope = scope.append_place("do", &spec, None);
            Block::compile(ctx, flags, spec.clone(), &scope, top_id, false, None, exprs)
        }
        ExprKind::Array { args } => {
            Array::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::List { args } => {
            ListLit::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::ArrayRef { source, i } => {
            ArrayRef::compile(ctx, flags, spec.clone(), scope, top_id, source, i)
        }
        ExprKind::ArraySlice { source, start, end } => ArraySlice::compile(
            ctx,
            flags,
            spec.clone(),
            scope,
            top_id,
            source,
            start,
            end,
        ),
        ExprKind::StringInterpolate { args } => {
            StringInterpolate::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::Tuple { args } => {
            Tuple::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::Construct { name, arg } => {
            Construct::compile(ctx, flags, spec.clone(), scope, top_id, name, arg)
        }
        ExprKind::Variant { tag, args } => {
            Variant::compile(ctx, flags, spec.clone(), scope, top_id, tag, args)
        }
        ExprKind::Struct(StructExpr { args }) => {
            Struct::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        // Declarations (`let`, `use`, static `mod`, `type`, `trait`, `impl`)
        // are compiled in statement position only; a dynamic module
        // produces a real `[error, null]` value, so it is an expression.
        ExprKind::Module { name, value } => match &**value {
            ModuleKind::Dynamic { .. } => {
                // XCR gemini for gemini: [bug/high] `predeclared` asks whether any
                // statement in the enclosing list declared `name`, while
                // `module::declared_modules` skips `ExprKind::Select`,
                // `ExprKind::Catch`, and `ExprKind::Seq` without visiting
                // subexpressions that compile in the enclosing lexical scope (select
                // scrutinee and guards, catch handler, seq/on/fresh trigger). A second
                // `mod <name> dynamic` in any of those positions bypasses both
                // `compile_block_children`'s duplicate check and
                // `compile_module_inner`'s duplicate guard, compiling a second module
                // at the exact same `scope.lexical` as an existing static or dynamic
                // module; this allows mutating the first module's read-only `val`
                // bindings via `<-` and injecting orphan trait impls such as `impl Eq`
                // for its opaque abstract types. Teach `module::declared_modules` to
                // visit enclosing-scope subexpressions of `Select`, `Catch`, and `Seq`,
                // and consume or track compiled module paths so `compile_module_inner`
                // unconditionally refuses any second module compiled at the same
                // `scope.lexical`. probe:
                // design/review-2026-12-12/repro/c-data-map-duplicate-dynmod-bypass.gx
                // (c-data-map-01)
                // 2026-12-13 gemini: Added Env::claim_predeclared_module to consume
                // predeclarations once in compile_module_inner, unconditionally
                // registering scope.lexical and refusing duplicate module definitions,
                // and extended module::declared_modules to descend into Select.arg,
                // CatchRole::Machine.manual, SeqKind::Fresh trigger, SeqMachine.pc, and
                // SeqCapture; pins:
                // lang::cr_w2a::{duplicate_dyn_mod_in_select_scrutinee_after_dyn_mod_refused,
                // duplicate_dyn_mod_in_fresh_trigger_refused,
                // duplicate_dyn_mod_in_own_source_refused,
                // duplicate_dyn_mod_same_name_in_distinct_select_arms_ok}
                let predeclared = ctx.env.list_declares_module(&scope.lexical, name);
                compile_module(
                    ctx,
                    flags,
                    spec.clone(),
                    scope,
                    top_id,
                    name,
                    value,
                    predeclared,
                )
            }
            _ => not_an_expression(spec, "a module definition"),
        },
        ExprKind::Use { .. } => not_an_expression(spec, "a use declaration"),
        ExprKind::Connect { deref, .. } if !pos.allows_connect() => match deref {
            false => bailat!(
                spec,
                "a connect (`<-`) produces no value — it may only appear as a statement, \
                 select arm body, lambda body, or block's last expression (for less-than \
                 a negative number, add a space: `< -`)"
            ),
            true => bailat!(
                spec,
                "a connect (`<-`) produces no value — it may only appear as a statement, \
                 select arm body, lambda body, or block's last expression"
            ),
        },
        ExprKind::Connect { name, value, deref: true, .. } => {
            ConnectDeref::compile(ctx, flags, spec.clone(), scope, top_id, name, value)
        }
        ExprKind::Connect { name, value, deref: false, .. } => {
            Connect::compile(ctx, flags, spec.clone(), scope, top_id, name, value)
        }
        ExprKind::Lambda(l) => {
            super::select::warn_undriven_writes(ctx, flags, spec, l)?;
            Lambda::compile(ctx, flags, spec.clone(), scope, l, top_id)
        }
        ExprKind::Builtin(name) => bailat!(
            spec,
            "'{name} alone takes its signature from a declaration: bind it by a name \
             its module's interface declares (`val f: fn(..) -> ..`), or write its \
             parameters and their types (`|x: T| -> U '{name}`)"
        ),
        ExprKind::Any { args } => {
            Any::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::Apply(ApplyExpr { args, function: f }) => {
            CallSite::compile(ctx, flags, spec.clone(), scope, top_id, args, f)
        }
        ExprKind::Bind(b) if pos.allows_bind() => {
            Bind::compile(ctx, flags, spec.clone(), scope, top_id, b)
        }
        ExprKind::Bind(_) => not_an_expression(spec, "a let binding"),
        ExprKind::Qop { arg: e, .. } | ExprKind::Rethrow(e) | ExprKind::OrNever(e) => {
            Qop::compile(ctx, flags, spec.clone(), scope, top_id, e)
        }
        ExprKind::SeqGuard(e) => {
            SeqGuard::compile(ctx, flags, spec.clone(), scope, top_id, e)
        }
        ExprKind::SeqAbort(e) => {
            SeqAbort::compile(ctx, flags, spec.clone(), scope, top_id, e)
        }
        ExprKind::Fresh(call) => {
            CallSite::compile_marked(ctx, flags, scope, top_id, call, SiteKind::Fresh)
        }
        ExprKind::SeqAwait(call) => {
            CallSite::compile_marked(ctx, flags, scope, top_id, call, SiteKind::Await)
        }
        ExprKind::SeqMachine(m) => {
            SeqMachine::compile(ctx, flags, spec.clone(), scope, top_id, m)
        }
        ExprKind::SeqCapture(c) => {
            SeqCapture::compile(ctx, flags, spec.clone(), scope, top_id, c)
        }
        ExprKind::Catch(_) => {
            bailat!(
                spec,
                "catch is only valid in statement position (a direct child of \
                 a block or module body)"
            )
        }
        ExprKind::ByRef(m, e) => {
            ByRef::compile(ctx, flags, spec.clone(), scope, top_id, *m, e)
        }
        ExprKind::Deref(e) => Deref::compile(ctx, flags, spec.clone(), scope, top_id, e),
        ExprKind::Neg(e) => {
            Unary::compile(ctx, flags, spec.clone(), scope, top_id, e, UnaryOp::Neg)
        }
        ExprKind::Ref { name } => {
            Ref::compile_value(ctx, flags, spec.clone(), scope, top_id, name)
        }
        ExprKind::TupleRef { source, field } => {
            TupleRef::compile(ctx, flags, spec.clone(), scope, top_id, source, field)
        }
        ExprKind::StructRef { source, field } => {
            StructRef::compile(ctx, flags, spec.clone(), scope, top_id, source, field)
        }
        ExprKind::StructWith(StructWithExpr { source, replace }) => {
            StructWith::compile(ctx, flags, spec.clone(), scope, top_id, source, replace)
        }
        ExprKind::Seq(_) => {
            let lower = |ctx: &CompileCtx| -> Result<Expr> {
                for u in crate::expr::seq::fixed_untils(spec) {
                    ctx.env.warn(
                        flags,
                        &u,
                        u.pos,
                        u.end.0,
                        "this until reads only the step's entry snapshot and calls nothing, \
                         so it cannot change after the step is entered: wrap what it waits \
                         for in live(..)",
                    )?;
                }
                for l in crate::expr::seq::idle_lives(spec) {
                    ctx.env.warn(
                        flags,
                        &l,
                        l.pos,
                        l.end.0,
                        "this step is a `live` read of a variable, which waits for \
                         nothing: it completes at once on the value the variable holds, \
                         as a plain read does. To wait for the variable's next event, \
                         write await(..)",
                    )?;
                }
                let lowered = crate::expr::seq::desugar(spec, &ctx.env, &scope.lexical)?;
                if flags.contains(CFlag::ExpandSeq) {
                    let text = format_with_flags(
                        PrintFlag::ReplacePrims | PrintFlag::Lowered,
                        || lowered.to_string_pretty(80),
                    );
                    let word = match &spec.kind {
                        ExprKind::Seq(s) => s.kind.keyword(),
                        _ => "seq",
                    };
                    println!("// {word} at {}\n{}\n", spec.pos, text);
                }
                Ok(lowered)
            };
            let lowered = lowering(ctx, spec, |ctx| lower(ctx).map(Some))?;
            compile(ctx, flags, lowered.expect("a seq always lowers"), scope, top_id)
        }
        ExprKind::Until(_) => {
            bailat!(spec, "`until` is only legal in a seq block")
        }
        ExprKind::Live(_) => {
            bailat!(
                spec,
                "`live` reads a variable live inside a seq step; it means nothing outside \
                 a seq block"
            )
        }
        ExprKind::Await(_) => {
            bailat!(
                spec,
                "`await(e)` waits for the next event of `e` as a step of a seq block: \
                 write it as a statement of the seq, `let r = await(e)`, and use `r` \
                 after"
            )
        }
        ExprKind::TryWith(_) => {
            bailat!(spec, "`try … with` is only legal as a seq statement")
        }
        ExprKind::Select(SelectExpr { arg, arms }) => {
            Select::compile(ctx, flags, spec.clone(), scope, top_id, arg, arms)
        }
        ExprKind::TypeCast { expr, typ } => {
            TypeCast::compile(ctx, flags, spec.clone(), scope, top_id, expr, typ)
        }
        ExprKind::Never { typ, args } => {
            Never::compile(ctx, flags, spec.clone(), scope, top_id, typ, args)
        }
        ExprKind::TypeDef(_) => not_an_expression(spec, "a type definition"),
        ExprKind::Trait(_) => not_an_expression(spec, "a trait definition"),
        ExprKind::Impl(_) => not_an_expression(spec, "an impl"),
        ExprKind::Map { args } => {
            Map::compile(ctx, flags, spec.clone(), scope, top_id, args)
        }
        ExprKind::MapRef { source, key } => {
            MapRef::compile(ctx, flags, spec.clone(), scope, top_id, source, key)
        }
        ExprKind::Not { expr } => {
            Unary::compile(ctx, flags, spec.clone(), scope, top_id, expr, UnaryOp::Not)
        }
        ExprKind::BinOp { op, lhs, rhs } => match op {
            BinOp::Eq => binop!(Eq, lhs, rhs),
            BinOp::Ne => binop!(Ne, lhs, rhs),
            BinOp::Lt => binop!(Lt, lhs, rhs),
            BinOp::Gt => binop!(Gt, lhs, rhs),
            BinOp::Lte => binop!(Lte, lhs, rhs),
            BinOp::Gte => binop!(Gte, lhs, rhs),
            BinOp::And => binop!(And, lhs, rhs),
            BinOp::Or => binop!(Or, lhs, rhs),
            BinOp::Add => binop!(Add, lhs, rhs),
            BinOp::CheckedAdd => binop!(CheckedAdd, lhs, rhs),
            BinOp::Sub => binop!(Sub, lhs, rhs),
            BinOp::CheckedSub => binop!(CheckedSub, lhs, rhs),
            BinOp::Mul => binop!(Mul, lhs, rhs),
            BinOp::CheckedMul => binop!(CheckedMul, lhs, rhs),
            BinOp::Div => binop!(Div, lhs, rhs),
            BinOp::CheckedDiv => binop!(CheckedDiv, lhs, rhs),
            BinOp::Mod => binop!(Mod, lhs, rhs),
            BinOp::CheckedMod => binop!(CheckedMod, lhs, rhs),
            BinOp::Sample => Sample::compile(
                ctx,
                flags,
                spec.clone(),
                scope,
                top_id,
                lhs,
                rhs,
                Some(Owed::One),
            ),
            BinOp::BankedSample => Sample::compile(
                ctx,
                flags,
                spec.clone(),
                scope,
                top_id,
                lhs,
                rhs,
                Some(Owed::Each),
            ),
            BinOp::StrictSample => {
                Sample::compile(ctx, flags, spec.clone(), scope, top_id, lhs, rhs, None)
            }
        },
    }
}

/// `lower`'s rewrite of `spec`, once per definition body: every compile of
/// the body takes the first compile's, so its expression ids are the ones
/// the check's table has rows for.
pub(super) fn lowering(
    ctx: &CompileCtx,
    spec: &Expr,
    lower: impl FnOnce(&CompileCtx) -> Result<Option<Expr>>,
) -> Result<Option<Expr>> {
    let Some(share) = ctx.body.as_ref().map(|b| &b.share) else { return lower(ctx) };
    let key = spec.id;
    if let Some(e) = share.lock().lowerings.get(&key) {
        return Ok(Some(e.clone()));
    }
    Ok(lower(ctx)?.map(|e| share.lock().lowerings.entry(key).or_insert(e).clone()))
}

/// A path to the binding `id` that no parameter of a lambda written at
/// `scope` can hide, from the paths that reach it as written there: the
/// trait's own, or the name from the module's root.
fn unhidden_path(
    ctx: &CompileCtx,
    scope: &ModPath,
    name: &ModPath,
    id: BindId,
    trait_name: &str,
    method: &str,
) -> Option<ModPath> {
    [ModPath::from([trait_name, method]), ModPath::from(["self", &*name.to_string()])]
        .into_iter()
        .find(|p| matches!(ctx.env.lookup_bind(scope, p), Ok(Some((_, b))) if b.id == id))
}

/// A trait method named as a value (`let d = Desc::desc`) is its
/// eta-expansion at the method's signature, `|x| Desc::desc(x)`: a
/// dispatcher binding holds no value, the call resolves by its
/// receiver. A call's own function stays a reference. `None` for any
/// other name; a variadic method has no expansion (a lambda cannot pass
/// its rest on) and is refused.
pub(super) fn eta_dispatcher(
    ctx: &CompileCtx,
    spec: &Expr,
    scope: &ModPath,
    name: &ModPath,
    bind: &crate::env::Bind,
) -> Result<Option<Expr>> {
    let Some(tm) = ctx.env.trait_methods.get(&bind.id) else { return Ok(None) };
    let Some(def) = ctx.env.trait_def(tm.trait_id) else { return Ok(None) };
    let Some(m) = def.methods.get(tm.index) else { return Ok(None) };
    let ft = &m.typ;
    // its names mean what they meant where the trait wrote them
    Type::Fn(ft.clone()).seed_refs(&ctx.env);
    if ft.vargs.is_some() {
        bailat!(
            spec,
            "{name} is variadic: a trait method with a rest argument can be called, \
             not used as a value"
        )
    }
    // the default of an optional label is each impl's, which no value of
    // the method can give
    if let Some(label) = ft.args.iter().find_map(|a| match &a.kind {
        crate::typ::FnArgKind::Labeled { name, default: Some(_) } => Some(name),
        _ => None,
    }) {
        bailat!(
            spec,
            "{name} takes the optional label #{label}, whose default each impl gives: \
             a trait method with an optional label can be called, not used as a value \
             (wrap the call in a lambda)"
        )
    }

    // the signature over variables of its own under the trait's names, the
    // receiver's `#self` as `|self: T|` names it (`self` names an impl's);
    // an unbounded one a definition around this one declares would be that
    // one's by name, so it is numbered apart
    let view = ft.constraint_view();
    let mut tvs: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    ft.collect_tvars(&mut tvs);
    let mut enclosing: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    super::lambda::enclosing_tvars(ctx, &mut enclosing);
    let mut taken: LPooled<AHashSet<ArcStr>> =
        enclosing.keys().chain(tvs.keys()).cloned().collect();
    let mut renamed: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    for n in tvs.keys() {
        let own = match n.as_str() {
            "self" => arcstr::literal!("#self"),
            _ => n.clone(),
        };
        let bounded = view.iter().any(|(tv, _)| tv.name == *n);
        let own = match bounded || !enclosing.contains_key(&own) {
            true => own,
            false => {
                let apart = (1u64..)
                    .map(|i| arcstr::format!("{own}{i}"))
                    .find(|a| !taken.contains(a))
                    .unwrap();
                taken.insert(apart.clone());
                apart
            }
        };
        renamed.insert(n.clone(), Type::TVar(TVar::empty_generic(own)));
    }
    let constraints: SmallVec<[(TVar, Type); 2]> = view
        .iter()
        .filter_map(|(tv, bound)| match renamed.get(&tv.name) {
            Some(Type::TVar(r)) => Some((r.clone(), bound.replace_tvars(&renamed))),
            _ => None,
        })
        .collect();
    let ft = ft.replace_tvars(&renamed);
    let at = |kind| Expr::synth(spec, kind);
    let mut args: SmallVec<[Arg; 4]> = SmallVec::new();
    let mut call: SmallVec<[(Option<ArcStr>, Expr); 4]> = SmallVec::new();

    // a positional parameter takes the trait's name for it unless it would
    // hide the method the body calls
    for (i, a) in ft.args.iter().enumerate() {
        let (kind, label, var) = match (a.label(), a.name()) {
            (Some(l), _) => (ArgKind::Labeled, Some(l.clone()), l.clone()),
            (None, Some(n)) if *name != [n.as_str()] => {
                (ArgKind::Positional, None, n.clone())
            }
            (None, _) => (ArgKind::Positional, None, arcstr::format!("#eta{i}")),
        };
        args.push(Arg {
            comments: Default::default(),
            kind,
            pattern: StructurePattern::Bind(Name::from(var.clone())),
            constraint: Some(a.typ.clone()),
            pos: Default::default(),
        });
        call.push((label, at(ExprKind::Ref { name: ModPath::from([var]) })));
    }
    let hidden = ft.args.iter().any(|a| a.label().is_some_and(|l| *name == [l.as_str()]));
    let callee = match hidden {
        false => name.clone(),
        true => match unhidden_path(ctx, scope, name, bind.id, &def.name, &m.name) {
            Some(path) => path,
            None => bailat!(
                spec,
                "{name} is also the label #{name} of its own signature, which the \
                 value's body would call instead (call the method in a lambda, or \
                 `use` it at the top of its module)"
            ),
        },
    };
    let body = at(ExprKind::Apply(ApplyExpr {
        args: Arc::from_iter(call),
        function: Arc::new(at(ExprKind::Ref { name: callee })),
    }));
    Ok(Some(at(ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter(args),
        vargs: None,
        rtype: Some(ft.rtype.clone()),
        constraints: Arc::from_iter(constraints),
        throws: ft.explicit_throws.then(|| ft.throws.clone()),
        body: LambdaBody::Expr(body),
    })))))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ide::{Ide, IdeMode};
    use arcstr::literal;
    use parking_lot::Mutex;

    #[test]
    fn lsp_module_ref_preserves_unwritten_pos_as_none() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let ide = Arc::new(Mutex::new(Ide::default()));
        state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
        let ori =
            Arc::new(crate::expr::Origin::unspecified("mod written { let x = 1 };"));
        let value = ModuleKind::Resolved {
            exprs: Arc::from_iter([]),
            sig: None,
            from_interface: false,
        };
        let mut unwritten = Expr::new(
            ExprKind::Module {
                name: crate::expr::Name::from(literal!("pkg")),
                value: Arc::new(value.clone()),
            },
            crate::SourcePosition { line: 1, column: 1 },
        );
        unwritten.ori = ori.clone();
        let _ = compile_module(
            &mut state.cx,
            BitFlags::empty(),
            Arc::new(unwritten),
            &Scope::root(),
            ExprId::new(),
            &crate::expr::Name::from(literal!("pkg")),
            &value,
            false,
        )?;
        let written_name = crate::expr::Name::written(
            literal!("m"),
            crate::SourcePosition { line: 1, column: 5 },
        );
        let mut written = Expr::new(
            ExprKind::Module {
                name: written_name.clone(),
                value: Arc::new(value.clone()),
            },
            crate::SourcePosition { line: 1, column: 1 },
        );
        written.ori = ori;
        let _ = compile_module(
            &mut state.cx,
            BitFlags::empty(),
            Arc::new(written),
            &Scope::root(),
            ExprId::new(),
            &written_name,
            &value,
            false,
        )?;
        let ide = ide.lock();
        let pkg_ref = ide
            .module_references
            .iter()
            .find(|r| r.canonical.ends_with("/pkg"))
            .expect("pkg module ref");
        assert!(
            pkg_ref.written_pos().is_none(),
            "expected unwritten pos, got {pkg_ref:?}"
        );
        let written_ref = ide
            .module_references
            .iter()
            .find(|r| r.canonical.ends_with("/m"))
            .expect("written module ref");
        assert!(
            written_ref.written_pos().is_some(),
            "expected written pos, got {written_ref:?}"
        );
        Ok(())
    }
}
