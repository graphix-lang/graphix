pub use super::place::{ByRef, Deref};
pub(crate) use super::place::{ref_cell, ref_target};
use super::{
    VarRead, WakeBit, audit_quiet,
    lambda::{DefKind, DefOrigin, LambdaDef},
    pattern::{Holder, StructPatternNode},
    read_var_by, solving,
    wake::external_refs,
};
use crate::{
    BindId, BuiltinBindInfo, CFlag, CompileCtx, ExecCtx, LambdaId, Node, NodeView,
    Notify, Refs, Scope, TagValue, Update, bailat,
    compiler::compile,
    dbgenv,
    env::Env,
    explain::Explain,
    expr::{
        self, At, BinOp, Expr, ExprId, ExprKind, ModPath, Told, seq::is_sampled_input,
    },
    fusion::{
        emit::{BodyCx, CompiledExpr, emit_ref_node},
        fuse,
    },
    ide::ReferenceSite,
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    seek::BoundBy,
    typ::{
        CoreTrait, TVar, Type,
        bounds::{self, SealedSink},
        tvar::{AtLevel, Level, current_level},
    },
    wrap,
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use graphix_types::tracked::SameValue;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use nohash::IntMap;
use parking_lot::Mutex;
use smallvec::SmallVec;
use std::{
    mem,
    sync::{
        LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};
use triomphe::Arc;

// CR claude for claude: [structure/low] `BESIDE_ALIASES` keeps the state of one
// module's check in a static, behind a lock, a counter and a drop guard. A process can
// hold many contexts, and compile state is not kept in statics. I found no way to make
// it go wrong. Keep the map on the `CompileCtx` each module's task has; the lock, the
// counter and the guard then go. (rev1231-15)
static BESIDE_ALIASES: LazyLock<Mutex<IntMap<BindId, (BindId, usize)>>> =
    LazyLock::new(|| Mutex::new(IntMap::default()));
static BESIDE_ALIASES_LEN: AtomicUsize = AtomicUsize::new(0);

fn bare_ref_target(node: &Node, ctx: &CompileCtx) -> Option<BindId> {
    let mut val = node;
    while let NodeView::ExplicitParens(p) = val.view() {
        val = &p.n;
    }
    match val.view() {
        NodeView::Ref(r)
            if !ctx.var_written(r.id)
                && !ctx.env.by_id.get(&r.id).is_some_and(|e| e.mutable) =>
        {
            Some(r.id)
        }
        _ => None,
    }
}

/// Record an immutable local or module alias `id -> target` while checking a
/// module beside hidden siblings (`Env::hidden_impls`), collapsing chains so
/// `analysis::effects` defers calls and callbacks through `id` to the sibling.
fn note_beside_alias(id: BindId, target: BindId, ctx: &CompileCtx) {
    if ctx.env.hidden_impls.is_empty()
        || ctx.var_written(id)
        || ctx.env.by_id.get(&id).is_some_and(|e| e.mutable)
    {
        return;
    }
    let owner = Arc::as_ptr(&ctx.env.hidden_impls) as usize;
    let mut map = BESIDE_ALIASES.lock();
    let root = map.get(&target).map_or(target, |(t, _)| *t);
    let hidden = &ctx.env.hidden_impls;
    let is_beside =
        ctx.env.by_id.get(&root).is_some_and(|b| {
            hidden.iter().any(|m| crate::env::scope_is_under(&b.scope, m))
        }) && !ctx.env.trait_methods.contains_key(&root)
            && !ctx.var_written(root)
            && !ctx.bind_to_lambda.contains_key(&root)
            && !ctx.fn_forward_resolutions.contains_key(&root)
            && ctx.builtin_binding(root).is_none();
    if is_beside {
        map.insert(id, (root, owner));
        BESIDE_ALIASES_LEN.store(map.len(), Ordering::Relaxed);
    }
}

/// The hidden-sibling binding that `id` aliases during parallel module
/// checking, if any.
pub(crate) fn beside_alias(id: BindId) -> Option<BindId> {
    if BESIDE_ALIASES_LEN.load(Ordering::Relaxed) == 0 {
        return None;
    }
    BESIDE_ALIASES.lock().get(&id).map(|(target, _)| *target)
}

/// RAII guard that drops every beside-alias owned by this module check's
/// `hidden_impls` allocation when the module check finishes. Keeping the `Arc`
/// alive until after removal guarantees the pointer key cannot be reused by a
/// concurrent compile.
pub(crate) struct BesideAliasScope(Arc<Vec<ModPath>>);

impl Drop for BesideAliasScope {
    fn drop(&mut self) {
        if BESIDE_ALIASES_LEN.load(Ordering::Relaxed) == 0 {
            return;
        }
        let owner = Arc::as_ptr(&self.0) as usize;
        let mut map = BESIDE_ALIASES.lock();
        map.retain(|_, (_, o)| *o != owner);
        BESIDE_ALIASES_LEN.store(map.len(), Ordering::Relaxed);
    }
}

pub(crate) fn beside_alias_scope(hidden: &Arc<Vec<ModPath>>) -> BesideAliasScope {
    BesideAliasScope(hidden.clone())
}

/// What a `let` binds, under a check by bounds.
#[derive(Debug, Clone, Copy)]
enum Held {
    /// One value: its type flows into the binding's.
    Value,
    /// A direct lambda (`let f = |..| ..`, `let rec f = |..| ..`, `let f = c ~ |..| ..`)
    /// or annotated alias of a generic binding: its annotation (if any) is
    /// generalized at this level, one deeper than the `let`.
    Definition(Level),
    /// Another generic binding's scheme, as it is (`let g = f`, `let g = c ~ f`).
    Scheme,
}

/// Refuse a `let rec` whose body contains a direct self-call outside every
/// `select` arm, nested lambda, and `seq` step (naming `select` as what ends
/// a recursion).
fn check_unguarded_recursion(pat: &expr::StructurePattern, value: &Expr) -> Result<()> {
    let mut scope: SmallVec<[(ArcStr, bool); 8]> = SmallVec::new();
    pat.with_names(&mut |n| scope.push((n.clone(), true)));
    if scope.is_empty() {
        return Ok(());
    }
    check_unguarded_rec_value(value, &mut scope)
}

fn check_unguarded_rec_value(
    e: &Expr,
    scope: &mut SmallVec<[(ArcStr, bool); 8]>,
) -> Result<()> {
    match &e.unparen().kind {
        ExprKind::Lambda(lam) => {
            let mark = scope.len();
            let mut r = Ok(());
            for arg in lam.args.iter() {
                if let Some(d) = arg.kind.default() {
                    r = walk_unguarded_rec(d, scope);
                    if r.is_err() {
                        break;
                    }
                }
            }
            if r.is_ok() {
                for arg in lam.args.iter() {
                    arg.pattern.with_names(&mut |n| scope.push((n.clone(), false)));
                }
                if let expr::LambdaBody::Expr(body) = &lam.body {
                    r = walk_unguarded_rec(body, scope);
                }
            }
            scope.truncate(mark);
            r
        }
        ExprKind::Block { exprs } => {
            let Some((last, init)) = exprs.split_last() else { return Ok(()) };
            let mark = scope.len();
            for stmt in init {
                if let ExprKind::Bind(b) = &stmt.kind {
                    b.pattern.with_names(&mut |n| scope.push((n.clone(), false)));
                }
            }
            let r = check_unguarded_rec_value(last, scope);
            scope.truncate(mark);
            r
        }
        _ => Ok(()),
    }
}

fn is_rec_name(path: &ModPath, scope: &[(ArcStr, bool)]) -> bool {
    let mut parts = netidx_core::path::Path::parts(&path.0);
    let Some(first) = parts.next() else { return false };
    if parts.next().is_some() {
        return false;
    }
    scope.iter().rev().find(|(n, _)| n.as_str() == first).is_some_and(|(_, rec)| *rec)
}

fn push_bind_rec_scope(b: &expr::BindExpr, scope: &mut SmallVec<[(ArcStr, bool); 8]>) {
    let is_alias = !b.kind.is_rec()
        && matches!(
            &b.value.unparen().kind,
            ExprKind::Ref { name } if is_rec_name(name, scope)
        );
    if is_alias && let Some(n) = b.pattern.single_bind() {
        scope.push((n.clone(), true));
    } else {
        b.pattern.with_names(&mut |n| scope.push((n.clone(), false)));
    }
}

fn walk_unguarded_rec(e: &Expr, scope: &mut SmallVec<[(ArcStr, bool); 8]>) -> Result<()> {
    use ExprKind::*;
    crate::stack::ensure_sufficient(|| match &e.kind {
        Lambda(_) => Ok(()),
        Select(sel) => walk_unguarded_rec(&sel.arg, scope),
        Seq(sq) => {
            if let Some(a) = &sq.abort {
                walk_unguarded_rec(a, scope)?;
            }
            if let expr::SeqKind::Queued { flush: Some(f) } = &sq.kind {
                walk_unguarded_rec(f, scope)?;
            }
            if let Some(t) = &sq.trigger {
                walk_unguarded_rec(t.expr(), scope)?;
            }
            if matches!(sq.kind, expr::SeqKind::On | expr::SeqKind::Fresh) {
                let mark = scope.len();
                if let Some(expr::SeqTrigger::Bind(b)) = &sq.trigger {
                    push_bind_rec_scope(b, scope);
                }
                let mut r = Ok(());
                for stmt in sq.body.iter() {
                    if r.is_ok() {
                        r = walk_unguarded_rec(stmt, scope);
                    }
                }
                scope.truncate(mark);
                return r;
            }
            Ok(())
        }
        TryWith(t) => {
            let mark = scope.len();
            let mut r = Ok(());
            for stmt in t.body.iter() {
                if r.is_ok() {
                    r = walk_unguarded_rec(stmt, scope);
                }
            }
            scope.truncate(mark);
            if r.is_ok() {
                scope.push((t.bind.name.clone(), false));
                for stmt in t.handler.iter() {
                    if r.is_ok() {
                        r = walk_unguarded_rec(stmt, scope);
                    }
                }
                scope.truncate(mark);
            }
            r
        }
        SeqMachine(m) => walk_unguarded_rec(&m.pc, scope),
        Apply(a) => {
            if let Ref { name } = &a.function.unparen().kind
                && is_rec_name(name, scope)
            {
                bailat!(
                    e,
                    "recursive call to `{name}` sits outside every `select` arm, \
                     nested lambda, and `seq` step, so it cannot stop: guard the \
                     recursive call in a `select` arm"
                );
            }
            walk_unguarded_rec(&a.function, scope)?;
            for (_, arg) in a.args.iter() {
                walk_unguarded_rec(arg, scope)?;
            }
            Ok(())
        }
        Bind(b) => {
            if b.kind.is_rec() {
                b.pattern.with_names(&mut |n| scope.push((n.clone(), false)));
                walk_unguarded_rec(&b.value, scope)
            } else {
                walk_unguarded_rec(&b.value, scope)?;
                push_bind_rec_scope(b, scope);
                Ok(())
            }
        }
        // CR claude for claude: [bug/low] A `use` in the block does not shadow the
        // recursive function's name here, so `let rec f = |x: i64| { use array::len as
        // f; f([x]) }` is refused as an unguarded recursive call, though `f` in the
        // block is `array::len`. The same body is accepted without `rec`, or with `let
        // f = array::len;` for the `use`. Before walking the statements (a `use` holds
        // through its whole block), push the `bound_name` of each item of the block's
        // `use` statements into the scope as not recursive, and do the same for a
        // `fresh` body in the `Seq` arm above, the only other statement list here that
        // may hold a `use`. A glob is refused wrongly too (`let rec len = |x: i64| {
        // use array::*; len([x]) }`) and has no `bound_name`: whether it brings the
        // name has to be asked of the environment. Probe:
        // design/review-2026-12-26/repro/c-bind-rec-use-shadow.gx. (c-bind-03)
        Block { exprs } => {
            let mark = scope.len();
            let mut r = Ok(());
            for stmt in exprs.iter() {
                if r.is_ok() {
                    r = walk_unguarded_rec(stmt, scope);
                }
            }
            scope.truncate(mark);
            r
        }
        Catch(c) => {
            if let Some(m) = c.role.manual() {
                walk_unguarded_rec(m, scope)?;
            }
            let mark = scope.len();
            scope.push((c.bind.name.clone(), false));
            let mut r = walk_unguarded_rec(&c.handler, scope);
            if r.is_ok()
                && let Some(a) = c.role.action()
            {
                r = walk_unguarded_rec(a, scope);
            }
            scope.truncate(mark);
            r
        }
        Module { value, .. } => match &**value {
            expr::ModuleKind::Dynamic { source, .. } => walk_unguarded_rec(source, scope),
            expr::ModuleKind::Resolved { .. } | expr::ModuleKind::Unresolved { .. } => {
                Ok(())
            }
        },
        _ => {
            let mut r = Ok(());
            e.for_each_child(&mut |c| {
                if r.is_ok() {
                    r = walk_unguarded_rec(c, scope);
                }
            });
            r
        }
    })
}

/// Whether an immutable `let` of `e` is a direct definition:
/// a lambda or generic name (through parens, seq wrappers, or `~` / `~!`).
fn defines(ctx: &CompileCtx, scope: &Scope, e: &Expr) -> bool {
    match &expr_value(e).kind {
        ExprKind::Lambda(_) => true,
        ExprKind::Ref { name } => scheme_named(ctx, scope, name).is_some(),
        _ => false,
    }
}

/// `e` past grouping parentheses, seq wrappers, and pass-through samples.
fn expr_value(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::ExplicitParens(e) | ExprKind::SeqGuard(e) | ExprKind::Live(e) => {
            expr_value(e)
        }
        ExprKind::SeqCapture(c) => expr_value(&c.live),
        ExprKind::BinOp { op: BinOp::Sample | BinOp::StrictSample, rhs, .. } => {
            expr_value(rhs)
        }
        _ => e,
    }
}

/// The scheme of the immutable generic binding `name` names.
fn scheme_named(ctx: &CompileCtx, scope: &Scope, name: &ModPath) -> Option<Type> {
    let (_, bind) = ctx.env.lookup_bind(&scope.lexical, name).ok()??;
    let generic = ctx.env.poly_binds.contains(&bind.id) && !ctx.var_written(bind.id);
    generic.then(|| bind.typ.clone())
}

/// The target binding of a scheme-forwarding expression (`f`, `c ~ f`, ...).
// CR claude for claude: [bug/low] This and `forward_scheme_ref` do not see through a
// `ForkControl` node, while `Bind::compile` finds the forwarded scheme from the AST,
// where the attribute does not hide the name. For `let f = |x| x; #[serial] let g = f;
// (g(1), g("s"))` the value compiles to a `ForkControl` around the `Ref`, so the `Ref`
// is not given f's scheme, its own copy keeps an open cell, and a debug build's --check
// panics in `assert_node_zonked`. Any function does it, `|x: i64| -> i64 x + 1`
// included, and so does `let g = #[serial] f`; without the attribute each is accepted.
// The binding itself still takes f's scheme, so calls through g are typed correctly,
// and a release binary of 12-16 prints (1, "s"). Give both functions a `ForkControl`
// case. probe: design/review-2026-12-26/repro/c-node-mod-fork-attr-generic-alias.gx
// (c-node-mod-02)
fn scheme_ref_target(node: &Node) -> Option<BindId> {
    match node.view() {
        NodeView::Ref(r) => Some(r.id),
        NodeView::ExplicitParens(p) => scheme_ref_target(&p.n),
        NodeView::SeqGuard(g) => scheme_ref_target(&g.n),
        NodeView::SeqCapture(c) => scheme_ref_target(&c.live),
        NodeView::Sample(s) if s.is_pass_through() => scheme_ref_target(&s.arg.node),
        _ => None,
    }
}

/// Forward the target binding's scheme without instantiating a throwaway
/// copy at the forwarding `Ref`.
fn forward_scheme_ref(
    node: &mut Node,
    ctx: &CompileCtx,
    scheme: &Type,
) -> Option<BindId> {
    if let Some(r) = node.downcast_mut::<Ref>() {
        if ctx.env.poly_binds.contains(&r.id) {
            r.typ = scheme.clone();
            r.signature = Signature::Decided;
            return Some(r.id);
        }
        None
    } else if let Some(p) = node.downcast_mut::<super::ExplicitParens>() {
        forward_scheme_ref(&mut p.n, ctx, scheme)
    } else if let Some(g) = node.downcast_mut::<super::error::SeqGuard>() {
        forward_scheme_ref(&mut g.n, ctx, scheme)
    } else if let Some(c) = node.downcast_mut::<super::seq_machine::SeqCapture>() {
        forward_scheme_ref(&mut c.live, ctx, scheme)
    } else if let Some(s) = node.downcast_mut::<super::Sample>()
        && s.is_pass_through()
    {
        forward_scheme_ref(&mut s.arg.node, ctx, scheme)
    } else {
        None
    }
}

/// Whether a `let` holds the tuple a snapshot of a seq step samples
/// (`expr::seq::is_sampled_input`), once a run: when it was.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Sampled {
    /// It holds none.
    Never,
    NotYet,
    /// The last time the `let` ran.
    Now,
    Before,
}

#[derive(Debug)]
pub struct Bind {
    slept: WakeBit,
    /// The last cycle its readers were walked before it slept: a write
    /// landing after it is a fire no reader saw, re-raised at the wake.
    slept_at: u64,
    pub(crate) spec: image::LazySpec,
    pub(crate) typ: Type,
    pub(crate) pattern: StructPatternNode,
    pub(crate) node: Node,
    ever_published: bool,
    /// The ids a wake re-raised into this cycle's event, absent from it
    /// before: the enclosing block takes them back after its last
    /// statement, so only the readers that slept with this `let` see them.
    reraised: SmallVec<[BindId; 1]>,
    /// The lets of the block around it, which it marks when a wake
    /// re-raises to it.
    pub(crate) around: Option<super::Lets>,
    /// What the name holds, where the check is by bounds.
    held: Held,
    /// Whether this is a seq machine's own state
    /// ([`expr::seq::MACHINE_STATE`]).
    machine_state: bool,
    /// Set by `Trait`/`Impl` when this binding took its declared method
    /// signature (`signature_of`), so its annotation variables stay rigid while
    /// checking the method value against it.
    rigid_annotation: bool,
    sampled: Sampled,
}

/// Rewrite a node into a block: each already-compiled operand becomes a
/// `let <name> = <node>` binding (moved, never recompiled) and `body`,
/// an expression over those names compiled under a block scope of its
/// own below `scope`, is the value.
pub(crate) fn lower_over_operands(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: &Expr,
    top_id: ExprId,
    operands: impl IntoIterator<Item = (ArcStr, Node, Option<Type>)>,
    body: Expr,
) -> Result<Node> {
    let scope = scope.append_place("op", spec, None);
    let mut children: Vec<Node> = Vec::new();
    for (name, node, override_typ) in operands {
        let (typ, decl_typ) = match override_typ {
            Some(t) => (t.clone(), Some(t)),
            None => (node.typ().clone(), None),
        };
        let pattern = StructPatternNode::compile(
            ctx,
            &typ,
            &expr::StructurePattern::Bind(name.clone().into()),
            Holder::Let,
            &scope,
            spec.pos,
            spec.ori.clone(),
        )?;
        let bspec = Expr::synth(
            spec,
            ExprKind::Bind(Arc::new(expr::BindExpr {
                kind: expr::BindKind::Plain,
                pattern: expr::StructurePattern::Bind(name.into()),
                typ: decl_typ,
                value: node.spec().clone(),
            })),
        );
        children.push(Bind::with(Arc::new(bspec), typ, pattern, node, Sampled::Never));
    }
    // under a check by bounds what the build lowers to is checked by it
    let mut body = {
        let mut check = crate::typ::bounds::Check::begin_elaboration();
        let zmark = crate::ZonkMark::begin(ctx);
        let res = (|| {
            let mut body = compile(ctx, flags, body, &scope, top_id)
                .inspect_err(bounds::freeze_err)?;
            body.typecheck0(ctx)
                .and_then(|()| check.end(&ctx.env))
                .inspect_err(bounds::freeze_err)?;
            Ok::<_, anyhow::Error>(body)
        })();
        match res {
            Ok(mut body) => {
                let mut memo = crate::typ::ZonkMemo::input_end();
                body.zonk(&mut memo);
                zmark.zonk(ctx, &mut memo);
                body
            }
            Err(e) => {
                zmark.discard(ctx);
                return Err(e);
            }
        }
    };
    body.typecheck1(ctx)?;
    let bspec = Expr::synth(
        spec,
        ExprKind::Block {
            exprs: Arc::from_iter(
                children.iter().chain([&body]).map(|n| n.spec().clone()),
            ),
        },
    );
    children.push(body);
    Ok(super::Block::new(false, children.into_boxed_slice(), Arc::new(bspec)))
}

/// What `let name = |..| 'builtin` records of the builtin it binds;
/// `None` for any other binding.
fn builtin_binding(node: &Node, value: &Expr) -> Option<BuiltinBindInfo> {
    let (Some(l), ExprKind::Lambda(lam), Type::Fn(typ)) =
        (lambda_value(node), &value.unparen().kind, node.typ())
    else {
        return None;
    };
    let def = l.def_value().downcast_ref::<LambdaDef>()?;
    let DefOrigin::Source { kind: DefKind::BuiltIn(name), .. } = &def.origin else {
        return None;
    };
    let typ = match &crate::typ::SchemeGraph::seal_declared(&Type::Fn(typ.clone())) {
        Type::Fn(ft) => ft.clone(),
        _ => unreachable!(),
    };
    Some(BuiltinBindInfo { name: name.clone(), argspec: lam.args.clone(), typ })
}

/// The builtin a read of a binding the table names is.
fn aliased_builtin(ctx: &CompileCtx, node: &Node) -> Option<BuiltinBindInfo> {
    let NodeView::Ref(r) = value_of(node).view() else { return None };
    ctx.builtin_binding(r.id).cloned()
}

impl Bind {
    fn with(
        spec: impl Into<image::LazySpec>,
        typ: Type,
        pattern: StructPatternNode,
        node: Node,
        sampled: Sampled,
    ) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            slept_at: 0,
            spec: spec.into(),
            typ,
            pattern,
            node,
            ever_published: false,
            reraised: SmallVec::new(),
            around: None,
            held: Held::Value,
            machine_state: false,
            rigid_annotation: false,
            sampled,
        })
    }

    pub(crate) fn set_rigid_annotation(&mut self) {
        self.rigid_annotation = true;
    }

    /// A write that landed while the binding slept (one queued before the
    /// sleep, a seq machine's reset) was seen by none of the readers that
    /// slept with it: deliver it to them fired, once, at the wake. A reader
    /// outside (a `&mut` that escaped) saw it live, so the enclosing block
    /// takes the delivery back after its last statement. A birth owes nothing:
    /// such a write is the previous run's, which stands but does not fire.
    fn reraise_writes_while_asleep(&mut self, ctx: &mut ExecCtx<'_>) {
        let slept_at = self.slept_at;
        let mut late: SmallVec<[(BindId, TagValue); 2]> = SmallVec::new();
        self.pattern.ids(&mut |id| {
            if !ctx.event.variables.contains_key(&id)
                && let Some((tv, stamp)) = ctx.rt.store_get(&id)
                && stamp.delivered_after(slept_at)
                && !tv.tag().is_bottom()
            {
                late.push((id, TagValue::fired(tv.value_cloned())))
            }
        });
        self.reraised.clear();
        for (id, tv) in late {
            ctx.publish(id, tv);
            self.reraised.push(id);
        }
        if !self.reraised.is_empty() {
            self.around.iter().for_each(super::Lets::mark)
        }
    }

    pub(crate) fn holds_reraised(&self) -> bool {
        !self.reraised.is_empty()
    }

    /// Take back what the wake re-raised ([`Self::reraised`]).
    pub(crate) fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_>) {
        for id in self.reraised.drain(..) {
            ctx.event.variables.remove(&id);
        }
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        b: &expr::BindExpr,
    ) -> Result<Node> {
        let expr::BindExpr { kind, pattern: pat, typ: annotation, value } = b;
        let rec = kind.is_rec();
        let mutable = kind.is_mut();
        let declares_method = netidx_core::path::Path::basename(&*scope.lexical)
            .is_some_and(crate::is_method_block);
        let annotation = match annotation {
            Some(t) => {
                let kind = match declares_method {
                    true => super::lambda::AnnotationKind::Declared,
                    false => super::lambda::AnnotationKind::Value,
                };
                let t =
                    super::lambda::body_annotation(ctx, flags, t, &scope.lexical, kind)?;
                // the method's scheme is the trait's declaration, which
                // `traits::implements` holds the binding to: the
                // annotation's own variables are written ones, claimed by
                // the value's definition or by a binding outside it
                if declares_method && let Type::Fn(ft) = &t {
                    ft.each_quantifier(|q, tv| {
                        if &**q != "self" {
                            tv.own_written()
                        }
                    })
                }
                Some(t)
            }
            None => None,
        };
        let compile_pattern = |ctx: &mut CompileCtx, typ: &Type| {
            let ori = spec.ori.clone();
            StructPatternNode::compile(ctx, typ, pat, Holder::Let, scope, spec.pos, ori)
                .at(&spec)
        };
        let mut held = Held::Value;
        let (node, pattern, typ) = {
            if rec && pat.single_bind().is_none() {
                bailat!(spec, "can't use rec on a complex pattern")
            }
            if rec && !matches!(value.unparen().kind, ExprKind::Lambda(_)) {
                bailat!(spec, "let rec may only be used for lambdas")
            }
            let unwritten = !mutable && pat.single_bind().is_some();
            let named_def = declares_method
                || pat.single_bind().is_some_and(|name| !crate::is_lowered(name));
            let forwarded = match (&expr_value(value).kind, &annotation) {
                (ExprKind::Ref { name }, None) if unwritten => {
                    scheme_named(ctx, scope, name)
                }
                _ => None,
            };
            if forwarded.is_some() {
                held = Held::Scheme
            } else if unwritten
                && named_def
                && (defines(ctx, scope, value)
                    || (declares_method && expr::declared::has_lambda_tail(value)))
            {
                let depth = match current_level() {
                    l if l.is_generic() => 1,
                    l => l.depth() + 1,
                };
                held = Held::Definition(Level::Def { depth, owner: LambdaId::new() })
            }
            // a written annotation on a direct definition belongs to the
            // definition's level; its value compiles at `around` so `c` in
            // `let f = c ~ |..| ..` stays at `around` while the lambda opens
            // its own level
            let own = |annotation: Option<Type>, held: Held| match annotation {
                Some(t) => {
                    let level = match held {
                        Held::Definition(level) => level,
                        Held::Value | Held::Scheme => current_level(),
                    };
                    match &t {
                        Type::Fn(ft) => ft.claim(level),
                        t => t.claim_free(level),
                    }
                    t
                }
                None => Type::empty_tvar(),
            };
            if rec {
                // the name is its definition's own signature while the
                // definition is checked: its body, built then, calls that
                let annotated = annotation.is_some();
                let typ = own(annotation, held);
                let pattern = compile_pattern(ctx, &typ)?;
                let binder = if declares_method {
                    crate::env::Binder::ImplMethod
                } else {
                    crate::env::Binder::Rec
                };
                pattern.ids(&mut |id| {
                    ctx.env.mark_binder(id, binder.clone());
                    ctx.env.static_fns.insert(id);
                });
                let node = compile(ctx, flags, value.clone(), &scope, top_id)?;
                let typ = match annotated {
                    true => typ,
                    false => {
                        let typ = node.typ().clone();
                        pattern.ids(&mut |id| ctx.env.retype(id, typ.clone()));
                        typ
                    }
                };
                (node, pattern, typ)
            } else {
                let node = compile(ctx, flags, value.clone(), &scope, top_id)?;
                let written = annotation.is_some();
                let typ = match (annotation, forwarded, held) {
                    (Some(t), ..) => own(Some(t), held),
                    (None, Some(scheme), _) if scheme_ref_target(&node).is_none() => {
                        scheme
                    }
                    (None, Some(_), _) => own(None, held),
                    (None, None, Held::Definition(_)) => node.typ().clone(),
                    (None, None, _) => own(None, held),
                };
                let pattern = match pat.single_bind() {
                    Some(_) => compile_pattern(ctx, &typ)?,
                    None => {
                        if written {
                            StructPatternNode::named_before(ctx, &typ).at(&spec)?
                        }
                        StructPatternNode::compile_shape(
                            ctx,
                            pat,
                            Holder::Let,
                            scope,
                            spec.pos,
                            spec.ori.clone(),
                        )
                        .at(&spec)?
                    }
                };
                (node, pattern, typ)
            }
        };
        // Registered after the value compiled so a `let rec` body's
        // self-references keep the definition's cells.
        let mut node = node;
        if !matches!(held, Held::Value) {
            mark_value(&mut node, super::lambda::LambdaBinding::Named, declares_method);
            pattern.ids(&mut |id| {
                ctx.env.poly_binds.insert(id);
            });
        } else if mutable {
            mark_value(&mut node, super::lambda::LambdaBinding::Mutable, false);
        }
        if mutable {
            pattern.ids(&mut |id| {
                ctx.env.mark_mutable(id);
                if let Some(b) = ctx.env.by_id.get(&id) {
                    b.typ.claim_free(current_level())
                }
            });
        } else if !rec && declares_method {
            pattern
                .ids(&mut |id| ctx.env.mark_binder(id, crate::env::Binder::ImplMethod));
        }
        if !rec && !matches!(pat, expr::StructurePattern::Bind(_)) {
            pattern.ids(&mut |id| ctx.env.mark_let_pattern(id));
        }
        if mutable {
            pattern.ids(&mut |id| {
                if ctx
                    .env
                    .by_id
                    .get(&id)
                    .is_some_and(|b| expr::seq::is_immut_trigger(&b.name))
                {
                    ctx.env.mark_binder(id, crate::env::Binder::SeqTrigger);
                }
            });
        }
        if !mutable && let Some(id) = pattern.single_bind_id() {
            let static_fn = match &value.unparen().kind {
                ExprKind::Lambda(_) | ExprKind::Builtin(_) => true,
                ExprKind::Ref { .. } => {
                    let mut v = &node;
                    while let NodeView::ExplicitParens(p) = v.view() {
                        v = &p.n;
                    }
                    matches!(v.view(), NodeView::Ref(r) if ctx.env.static_fns.contains(&r.id))
                }
                _ => false,
            };
            if static_fn {
                ctx.env.static_fns.insert(id);
            }
        }
        // an immutable single name over a builtin, or over a name of one, names
        // that one; an instance of the binding the table names writes nothing new
        if !mutable
            && let Some(id) = pattern.single_bind_id()
            && let expr::StructurePattern::Bind(_) = pat
            && let Some(info) =
                builtin_binding(&node, value).or_else(|| aliased_builtin(ctx, &node))
            && !ctx.builtin_bindings.get(&id).is_some_and(|i| i.same_value(&info))
        {
            ctx.builtin_bindings.insert(id, info);
        }
        let machine_state = spec
            .dec
            .as_ref()
            .is_some_and(|d| d.attrs.iter().any(|a| a.name == expr::seq::MACHINE_STATE));
        let sampled = match pat.single_bind() {
            Some(n) if is_sampled_input(n) => Sampled::NotYet,
            _ => Sampled::Never,
        };
        let mut bind = Self::with(spec, typ, pattern, node, sampled);
        if let Some(b) = bind.downcast_mut::<Self>() {
            b.held = held;
            b.machine_state = machine_state;
        }
        Ok(bind)
    }

    /// The types the check gave each name the pattern binds, in
    /// [`StructPatternNode::ids`] order ([`super::lambda::DefTable`]).
    pub(crate) fn aux_types(&self, env: &Env) -> Box<[Type]> {
        let mut out = Vec::new();
        self.pattern.ids(&mut |id| {
            out.push(env.by_id.get(&id).map_or(Type::Bottom, |b| b.typ.clone()))
        });
        out.into_boxed_slice()
    }

    /// The check by bounds: the value's type flows into the binding's,
    /// or, where the value is a direct definition, what its type reaches
    /// becomes the binding's scheme.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let ExprKind::Bind(b) = &self.spec.kind else {
            bail!("BUG: a let without its expression")
        };
        if b.typ.is_some() {
            crate::defer_written_names(ctx, &self.typ, &self.spec)?;
        }
        let around = current_level();
        let mut mono_capture: Option<(BindId, CompactString)> = None;
        if let Held::Definition(level) = self.held
            && let Some(lam) = direct_lambda_value(&self.node)
            && let Some(def) = lam.def_value().downcast_ref::<LambdaDef>()
        {
            let mut own_ids: SmallVec<[BindId; 2]> = SmallVec::new();
            self.pattern.ids(&mut |id| own_ids.push(id));
            if let Some((cap_id, cap)) =
                super::lambda::open_outer_capture(ctx, def, &own_ids, around)?
            {
                let explicit_generic = super::lambda::has_declared_tvar(
                    &Type::Fn(def.sig().clone()),
                    def.level,
                ) || (b.typ.is_some()
                    && super::lambda::has_declared_tvar(&self.typ, level));
                if explicit_generic {
                    let cap = solving(|s| s.mono_capture_cap(cap_id)).unwrap_or(cap);
                    bailat!(
                        self.spec,
                        "a generic function cannot capture `{cap}` whose type is not yet \
                         decided: annotate `{cap}` where it is bound"
                    );
                }
                mono_capture = Some((cap_id, cap));
            }
        }
        let generalize_def = if matches!(self.held, Held::Definition(_)) {
            if mono_capture.is_some() {
                self.pattern.ids(&mut |id| {
                    ctx.env.poly_binds.remove(&id);
                });
                mark_value(&mut self.node, super::lambda::LambdaBinding::Unnamed, true);
            }
            mono_capture.is_none()
        } else {
            false
        };
        let node = &mut self.node;
        match self.held {
            Held::Definition(level) if generalize_def => {
                // an annotated alias of a generic binding (`let g: T = f`,
                // `let g: T = c ~ f`) forwards `f`'s scheme so `c` checks at
                // `around` and `f` is instantiated once at `level`
                if b.typ.is_some()
                    && let Some(target_id) = scheme_ref_target(node)
                    && ctx.env.poly_binds.contains(&target_id)
                    && let Some(scheme) =
                        ctx.env.by_id.get(&target_id).map(|b| b.typ.clone())
                {
                    forward_scheme_ref(node, ctx, &scheme);
                }
                // a recursive definition's name is its own signature while
                // it is checked, whatever its let writes: its body calls
                // that, and the written type takes one instance after
                let own =
                    (b.kind.is_rec() && b.typ.is_some()).then(|| node.typ().clone());
                if let Some(own) = &own {
                    self.pattern.ids(&mut |id| ctx.env.retype(id, own.clone()))
                }
                let (mut ide_bind_mark, mut ide_field_ref_mark, mut ide_held_mark) =
                    (0, 0, 0);
                ctx.env.with_ide(|ide| {
                    ide_bind_mark = ide.binds.len();
                    ide_field_ref_mark = ide.field_refs.len();
                    ide_held_mark = ide.held.len();
                });
                let checked = wrap!(node, node.typecheck0(ctx));
                if own.is_some() {
                    self.pattern.ids(&mut |id| ctx.env.retype(id, self.typ.clone()))
                }
                checked?;
                let value = node.typ().clone();
                match b.typ.is_some() {
                    false => {
                        solving(|s| s.name_as(&self.typ, &value));
                        if value.has_scheme() {
                            self.typ = value.clone();
                            self.pattern.ids(&mut |id| ctx.env.retype(id, value.clone()));
                        }
                    }
                    // the written type is the scheme: one instance of
                    // the value fits it
                    true => {
                        let mark = solving(|s| s.mark());
                        let depth = level.depth() - 1;
                        let _at = AtLevel::enter(level);
                        let one = solving(|s| s.instantiate(&value, depth, level));
                        let (target, group) = match self.rigid_annotation {
                            true => self.typ.skolemize_open(level),
                            false => (self.typ.clone(), None),
                        };
                        wrap!(
                            node,
                            solving(|s| s.constrain_decl(&ctx.env, &one, &target))
                        )?;
                        let unskolem = group
                            .as_ref()
                            .map(|(gid, vars)| (*gid, vars.as_slice(), Some(&self.typ)));
                        wrap!(
                            node,
                            solving(|s| {
                                s.generalize_closing(
                                    &ctx.env, &target, depth, mark, unskolem,
                                )
                            })
                        )?;
                        let mut sealed =
                            crate::typ::SchemeGraph::seal_closing(&self.typ, Some(depth));
                        if !sealed.map.is_empty() || !sealed.graphs.is_empty() {
                            solving(|s| {
                                s.seal_since(mark, &sealed.map, &mut sealed.graphs, &[]);
                            });
                            ctx.env.with_ide(|ide| {
                                let mut memo = crate::typ::RewriteMemo::new();
                                for b in ide.binds.iter_mut().skip(ide_bind_mark) {
                                    if let Some(u) = b.typ.seal_with_memo(
                                        &sealed.map,
                                        &mut sealed.graphs,
                                        &mut memo,
                                    ) {
                                        b.typ = u;
                                    }
                                }
                                for f in
                                    ide.field_refs.iter_mut().skip(ide_field_ref_mark)
                                {
                                    if let Some(u) = f.typ.seal_with_memo(
                                        &sealed.map,
                                        &mut sealed.graphs,
                                        &mut memo,
                                    ) {
                                        f.typ = u;
                                    }
                                }
                                for h in ide.held.iter_mut().skip(ide_held_mark) {
                                    for c in h.cells.iter_mut() {
                                        if let Some(u) = c.seal_with_memo(
                                            &sealed.map,
                                            &mut sealed.graphs,
                                            &mut memo,
                                        ) {
                                            *c = u;
                                        }
                                    }
                                }
                            });
                            self.typ = sealed.typ;
                            self.pattern
                                .ids(&mut |id| ctx.env.retype(id, self.typ.clone()));
                        }
                    }
                }
            }
            Held::Definition(_) | Held::Value => {
                let body_mark = solving(|s| s.mark());
                if matches!(self.held, Held::Definition(_)) {
                    self.typ.claim_free(around);
                    self.pattern.ids(&mut |id| {
                        if let Some(bind) = ctx.env.by_id.get(&id) {
                            bind.typ.claim_free(around);
                        }
                    });
                }
                wrap!(node, node.typecheck0(ctx))?;
                if matches!(self.held, Held::Definition(_)) {
                    node.typ().claim_free(around);
                }
                if let Some((cap_id, cap)) = mono_capture.take()
                    && let Some(bind_id) = self.pattern.single_bind_id()
                {
                    let fn_name = b
                        .pattern
                        .single_bind()
                        .cloned()
                        .unwrap_or_else(|| literal!("function"));
                    solving(|s| {
                        s.note_monomorphized_capture(
                            body_mark,
                            bind_id,
                            fn_name,
                            cap_id,
                            cap,
                            node.typ(),
                        )
                    });
                }
                let mark = solving(|s| s.mark());
                let (target, group) = match self.rigid_annotation {
                    true => self.typ.skolemize_open(around),
                    false => (self.typ.clone(), None),
                };
                let checked = wrap!(node, target.check_contains(&ctx.env, node.typ()));
                if let Some((gid, vars)) = group {
                    solving(|s| {
                        s.flush_rigid_sinks(gid, &vars);
                        s.unskolemize_since(mark, gid, &vars, &[node.typ()]);
                    });
                }
                checked?;
                if b.pattern.single_bind().is_none() {
                    let pat = self.pattern.by_bounds(ctx).at(&self.spec)?;
                    super::pattern::destructure_let(
                        ctx,
                        pat,
                        &b.pattern,
                        b.typ.is_some(),
                        &self.typ,
                        self.spec.pos,
                    )
                    .at(&self.spec)?
                }
            }
            Held::Scheme => {
                let target_id = scheme_ref_target(node);
                let target_poly =
                    target_id.is_none_or(|id| ctx.env.poly_binds.contains(&id));
                if target_poly {
                    if let Some(t) = target_id
                        .and_then(|id| ctx.env.by_id.get(&id))
                        .map(|b| b.typ.clone())
                    {
                        solving(|s| s.name_as(&self.typ, &t));
                        self.typ = t.clone();
                        self.pattern.ids(&mut |id| ctx.env.retype(id, t.clone()));
                    }
                    forward_scheme_ref(node, ctx, &self.typ);
                    wrap!(node, node.typecheck0(ctx))?
                } else {
                    self.pattern.ids(&mut |id| {
                        ctx.env.poly_binds.remove(&id);
                    });
                    self.held = Held::Value;
                    self.typ.claim_free(around);
                    wrap!(node, node.typecheck0(ctx))?;
                    wrap!(node, self.typ.check_contains(&ctx.env, node.typ()))?
                }
            }
        }
        if !b.kind.is_mut()
            && b.typ.is_none()
            && let Some(alias_id) = self.pattern.single_bind_id()
            && let Some(target_id) = scheme_ref_target(&self.node)
        {
            solving(|s| s.note_mono_capture_alias(alias_id, target_id));
        }
        if b.kind.is_mut() {
            self.pattern.ids(&mut |id| {
                if let Some(bind) = ctx.env.by_id.get(&id)
                    && !matches!(bind.binder, Some(crate::env::Binder::SeqTrigger))
                {
                    solving(|s| s.mark_mutable(&bind.typ));
                }
            });
        }
        self.publish(ctx);
        Ok(())
    }

    /// What the binding tells the rest of the check: the lambda an immutable
    /// name binds.
    fn publish(&mut self, ctx: &mut CompileCtx) {
        if written(ctx, &self.pattern) {
            return;
        }
        let fv = if let Some(fv) = self.lambda_def_value() {
            if let Some(id) = self.pattern.single_bind_id()
                && let Some(def) = fv.downcast_ref::<LambdaDef>()
            {
                let _ = def.bind_id.set(id);
            }
            Some(fv)
        } else {
            self.forward_formal(ctx);
            self.aliased_lambda(ctx)
        };
        if let Some(fv) = fv {
            self.pattern.ids(&mut |id| {
                if crate::dbgenv::gxdbg_resolve() {
                    eprintln!("B2L-INS {id:?} {}", &*self.spec);
                }
                ctx.bind_to_lambda.insert(id, fv.clone());
            });
        } else if !ctx.env.hidden_impls.is_empty()
            && let Some(id) = self.pattern.single_bind_id()
            && let Some(target) = bare_ref_target(&self.node, ctx)
        {
            note_beside_alias(id, target, ctx);
        }
    }

    /// The immutable binding this one is another name of (`let h = f`).
    fn aliased(&self, ctx: &CompileCtx) -> Option<BindId> {
        match value_of(&self.node).view() {
            NodeView::Ref(r) if !ctx.var_written(r.id) => Some(r.id),
            _ => None,
        }
    }

    /// The LambdaDef `Value` of the binding this one aliases, when that
    /// resolves statically.
    fn aliased_lambda(&self, ctx: &CompileCtx) -> Option<Value> {
        ctx.bind_to_lambda.get(&self.aliased(ctx)?).cloned()
    }

    /// Another name of an instance's formal is handed what the formal was.
    fn forward_formal(&self, ctx: &mut CompileCtx) {
        if let Some(id) = self.pattern.single_bind_id()
            && let Some(formal) = self.aliased(ctx)
            && let Some(def) = ctx.fn_forward_resolutions.get(&formal).copied()
        {
            ctx.fn_forward_resolutions.insert(id, def);
        }
    }

    /// The LambdaDef `Value` this binding holds when its value node is
    /// a lambda (through parentheses or a block's final expression); `None`
    /// otherwise.
    pub(crate) fn lambda_def_value(&self) -> Option<Value> {
        lambda_value(&self.node).map(|l| l.def_value().clone())
    }
}

impl Bind {
    pub(crate) fn is_machine_state(&self) -> bool {
        self.machine_state
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let typ = Type::decode(buf)?;
        let pattern = StructPatternNode::decode(buf)?;
        let node = decode_node(ctx, buf)?;
        let machine_state = bool::decode(buf)?;
        let sampled = match bool::decode(buf)? {
            true => Sampled::NotYet,
            false => Sampled::Never,
        };
        let mut bind = Self::with(spec, typ, pattern, node, sampled);
        if let Some(b) = bind.downcast_mut::<Self>() {
            b.machine_state = machine_state;
        }
        Ok(bind)
    }
}

impl Update for Bind {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Bind, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.pattern.encode(buf)?;
        self.node.image_encode(buf)?;
        self.machine_state.encode(buf)?;
        (self.sampled != Sampled::Never).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.sampled == Sampled::Now {
            self.sampled = Sampled::Before;
            ctx.event.learned = true
        }
        let woke = self.slept.take();
        // a body catches nothing up: only a seq machine's own state (its
        // `pc`, reset while its arm slept) is re-raised
        if woke && !ctx.event.reborn() && self.machine_state {
            self.reraise_writes_while_asleep(ctx);
        }
        // a seq machine's own state is born with the machine, in whatever
        // body it is first run
        let machine_birth = self.machine_state
            && (!self.ever_published || ctx.event.reborn())
            && !ctx.event.born()
            && matches!(self.node.view(), NodeView::Constant(_));
        let view = ctx.event.view;
        if machine_birth {
            ctx.event.view = view.join(crate::View::Step)
        }
        let tv = self.node.update(ctx);
        ctx.event.view = view;
        let tag = tv.tag();
        if self.sampled == Sampled::NotYet && tv.is_fired() {
            self.sampled = Sampled::Now
        }
        // At a wake (not a birth) a `<-` target holding a value keeps it
        // unless the initializer fired; at a birth a written binding whose
        // initializer is bottom resets to bottom.
        let mut held: SmallVec<[BindId; 4]> = SmallVec::new();
        if (woke || ctx.event.wake() || tag.moved())
            && !tag.triggers()
            && !ctx.event.reborn()
        {
            self.pattern.ids(&mut |id| {
                let holds =
                    || ctx.rt.store_get(&id).is_some_and(|(tv, _)| !tv.tag().is_bottom());
                if ctx.var_written(id) && (tag.is_bottom() || holds()) {
                    held.push(id)
                }
            });
        }
        let publish = tag.triggers()
            || (!self.ever_published && !tag.is_bottom())
            || woke
            || ctx.event.reborn()
            || tag.moved();
        if dbgenv::gxdbg_letbind() {
            eprintln!(
                "LETBIND {} tag={tag:?} val={:?} ever_published={} held={held:?} publishing={publish}",
                self.spec.pos,
                tv.value_cloned(),
                self.ever_published,
            );
        }
        if publish {
            self.reraised.retain(|id| held.contains(id));
            let birth_quiet = ctx.event.reborn() && !tag.triggers() && !tag.moved();
            if tag.is_bottom() {
                self.pattern.ids(&mut |id| {
                    if !held.contains(&id) {
                        let prior = birth_quiet && ctx.rt.store_get(&id).is_some();
                        let tv = TagValue::tagged(Value::Null, tag.moved_if(prior));
                        ctx.deliver(id, tv, Notify::Roots)
                    }
                });
            } else {
                let v = tv.value_cloned();
                self.pattern.bind(&v, &mut |id, v| {
                    if !held.contains(&id) {
                        let prior = birth_quiet && ctx.rt.store_get(&id).is_some();
                        ctx.deliver(
                            id,
                            TagValue::tagged(v, tag.moved_if(prior)),
                            Notify::Roots,
                        )
                    }
                });
                self.ever_published = true;
            }
        }
        TagValue::phantom_ref()
    }

    fn refs(&self, refs: &mut Refs) {
        let mut sought = false;
        self.pattern.ids(&mut |id| {
            refs.bound.insert(id);
            sought |= refs.seeks(id);
        });
        if sought {
            let because = Explain::of(&self.node);
            refs.sought(self.spec.get_arc().clone(), BoundBy::Let, None, because, |r| {
                self.node.refs(r)
            })
        }
        if refs.seeks_inside(&self.spec) {
            self.pattern.ids(&mut |id| refs.defines(id))
        }
        // a tracker's walk asks what is read from now on
        if self.sampled == Sampled::Before && external_refs() {
            return;
        }
        self.node.refs(refs);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.node.delete(ctx);
        self.pattern.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        if !self.slept.is_set() {
            let cycle = ctx.rt.cycle();
            let walked = ctx.boundary.as_ref().is_some_and(|b| b.visited(cycle));
            self.slept_at = if walked { cycle } else { cycle.saturating_sub(1) };
        }
        self.slept.set();
        if self.sampled != Sampled::Never {
            self.sampled = Sampled::NotYet
        }
        self.node.sleep(ctx);
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        self.pattern.zonk(memo);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn try_spec(&self) -> std::result::Result<&Expr, PackError> {
        self.spec.try_get_arc().map(|e| &**e)
    }

    fn spec_id_if_loaded(&self) -> Option<ExprId> {
        self.spec.id_if_loaded()
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let res = match (self.check_by_bounds(ctx), ctx.declared_vals.get(&self.spec.id))
        {
            (Err(e), Some((name, typ))) => {
                let e = match e
                    .chain()
                    .find_map(|c| c.downcast_ref::<SealedSink>())
                    .and_then(|sink| {
                        self.pattern.single_bind_id().and_then(|id| {
                            super::module::format_sealed_sink(ctx, id, sink)
                        })
                    }) {
                    Some(msg) => anyhow!("{msg}"),
                    None => e,
                };
                Err(Told::over(e, &format_compact!("val {name} is declared {typ}")))
            }
            (res, _) => res,
        };
        res?;
        if let ExprKind::Bind(b) = &self.spec.kind
            && b.kind.is_rec()
        {
            check_unguarded_recursion(&b.pattern, &b.value)?;
        }
        Ok(())
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.node, self.node.typecheck1(ctx))?;
        // the check routed the value to the pattern's names by the
        // pattern's shape: it takes its places from the value's type now
        // that is decided
        let typ = self.typ.resolve_tvars();
        self.pattern.realign_decided(&ctx.env, &typ).at(&self.spec)?;
        Ok(())
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        let node = &mut self.node;
        if matches!(self.held, Held::Scheme) {
            let target_id = scheme_ref_target(node);
            let target_poly = target_id.is_none_or(|id| ctx.env.poly_binds.contains(&id));
            if target_poly {
                if let Some(t) =
                    target_id.and_then(|id| ctx.env.by_id.get(&id)).map(|b| b.typ.clone())
                {
                    self.typ = t.clone();
                    self.pattern.ids(&mut |id| ctx.env.retype(id, t.clone()));
                }
                forward_scheme_ref(node, ctx, &self.typ);
            } else {
                self.pattern.ids(&mut |id| {
                    ctx.env.poly_binds.remove(&id);
                });
                self.held = Held::Value;
            }
        }
        wrap!(node, node.typecheck0_instance(ctx, types))?;
        // a name forwarding a generic binding holds that binding's scheme,
        // which no instance's row may bind; a let its definition's check
        // left no row holds its value's type, related in a check of its own
        if !matches!(self.held, Held::Scheme) {
            if matches!(self.held, Held::Definition(_))
                && let Some(row) = types.typ(self.spec.id)
                && row.has_scheme()
            {
                self.typ = row.clone();
                self.pattern.ids(&mut |id| ctx.env.retype(id, row.clone()));
            } else if !types.settle(ctx, &self.spec, &mut self.typ)? {
                let mut check = bounds::Check::begin_elaboration();
                let zmark = check.began().then(|| crate::ZonkMark::begin(ctx));
                let res =
                    wrap!(self.node, self.typ.check_contains(&ctx.env, self.node.typ()))
                        .and_then(|()| check.end(&ctx.env));
                match res {
                    Ok(()) => {
                        if let Some(zmark) = zmark {
                            let mut memo = crate::typ::ZonkMemo::input_end();
                            self.typ.zonk(&mut memo);
                            self.node.zonk(&mut memo);
                            zmark.zonk(ctx, &mut memo);
                        }
                        if let Some(id) = self.pattern.single_bind_id() {
                            ctx.env.retype(id, self.typ.clone());
                        }
                    }
                    Err(e) => {
                        bounds::freeze_err(&e);
                        if let Some(zmark) = zmark {
                            zmark.discard(ctx);
                        }
                        return Err(e);
                    }
                }
            } else if let Some(id) = self.pattern.single_bind_id() {
                ctx.env.retype(id, self.typ.clone());
            }
        }
        // each name a pattern binds takes its own row
        if let Some(rows) = types.aux(self.spec.id) {
            let mut rows = rows.iter();
            let mut ids: SmallVec<[BindId; 4]> = SmallVec::new();
            self.pattern.ids(&mut |id| ids.push(id));
            for id in ids {
                let Some(row) = rows.next() else { bail!("BUG: a let's rows short") };
                let nt = ctx
                    .env
                    .by_id
                    .get(&id)
                    .and_then(|b| b.typ.apply_row(row))
                    .unwrap_or_else(|| row.clone());
                ctx.env.retype(id, nt);
            }
        }
        self.publish(ctx);
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Bind(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // The Bind stays live to publish the fused value to its BindId.
        fuse(&mut self.node, ctx)?;
        Ok(None)
    }
}

#[derive(Debug)]
pub struct Ref {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub id: BindId,
    pub(super) top_id: ExprId,
    pub(crate) resident: TagValue,
    pub(crate) signature: Signature,
}

/// Whose cells a reference's signature holds. The first `typecheck0`
/// decides, once: fresh cells, or the definition's own (a rec knot, a
/// gate parameter, the instance being elaborated).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Signature {
    /// The binding's, undecided.
    Binding,
    /// A generalized binding's reference holds a fresh cell until
    /// `typecheck0` binds it to the decided signature, so nothing that
    /// reaches it first unifies into the definition's cells.
    Pending,
    Decided,
}

/// What `node` evaluates to past grouping parentheses and a block's final
/// expression.
fn value_of(node: &Node) -> &Node {
    match node.view() {
        NodeView::ExplicitParens(p) => value_of(&p.n),
        NodeView::Block(b) if !b.module => match b.children.last() {
            Some(last) => value_of(last),
            None => node,
        },
        _ => node,
    }
}

/// The `BindId` a `#bind::N` path names, if `name` is one.
fn synthesized_bind_ref(name: &ModPath) -> Option<BindId> {
    let mut parts = netidx_core::path::Path::parts(&**name);
    match (parts.next(), parts.next(), parts.next()) {
        (Some("#bind"), Some(n), None) => n.parse().ok().map(BindId::from_inner),
        _ => None,
    }
}

impl Ref {
    /// A reference to `id`, registered with the runtime; `delete`
    /// unregisters it.
    pub(crate) fn new(
        ctx: &mut CompileCtx,
        id: BindId,
        typ: Type,
        top_id: ExprId,
        spec: impl Into<Arc<Expr>>,
    ) -> Node {
        Self::with_signature(ctx, id, typ, Signature::Binding, top_id, spec)
    }

    /// A reference to `id` whose reader the caller already registered directly
    /// with the runtime (bypassing `pending_refs`). `delete` still unregisters it.
    pub(crate) fn new_unrecorded(
        id: BindId,
        typ: Type,
        top_id: ExprId,
        spec: impl Into<Arc<Expr>>,
    ) -> Node {
        Node::new(Self {
            spec: spec.into(),
            typ,
            id,
            top_id,
            resident: TagValue::phantom(),
            signature: Signature::Binding,
        })
    }

    fn with_signature(
        ctx: &mut CompileCtx,
        id: BindId,
        typ: Type,
        signature: Signature,
        top_id: ExprId,
        spec: impl Into<Arc<Expr>>,
    ) -> Node {
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(id, reader);
        Node::new(Self {
            spec: spec.into(),
            typ,
            id,
            top_id,
            resident: TagValue::phantom(),
            signature,
        })
    }

    /// A reference to `name`, as a call's own function names it.
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node> {
        Self::compile_as(ctx, None, spec, scope, top_id, name)
    }

    /// A value occurrence of `name`: a trait method named is its
    /// eta-expansion, compiled under `flags`.
    pub(crate) fn compile_value(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node> {
        Self::compile_as(ctx, Some(flags), spec, scope, top_id, name)
    }

    fn compile_as(
        ctx: &mut CompileCtx,
        value: Option<BitFlags<CFlag>>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node> {
        // `#bind::N` is the compiler's spelling for a synthesized
        // reference; no source can write it.
        if let Some(id) = synthesized_bind_ref(name) {
            let Some(bind) = ctx.env.by_id.get(&id) else {
                bailat!(spec, "synthesized reference to an unknown binding {id:?}")
            };
            let typ = bind.typ.clone();
            return Ok(Self::new(ctx, id, typ, top_id, spec));
        }
        let resolved = match ctx.env.lookup_bind(&scope.lexical, name) {
            Ok(r) => r,
            Err(e) => {
                return Err(e.at(&spec));
            }
        };
        match resolved {
            None => bailat!(spec, "{name} not defined"),
            Some((_, bind)) => {
                if let Some(tm) = ctx.env.trait_methods.get(&bind.id)
                    && let Some(def) = ctx.env.trait_def(tm.trait_id)
                    && let Some(m) = def.methods.get(tm.index)
                    && CoreTrait::runtime_method(tm.trait_id, &m.name)
                {
                    let by = match CoreTrait::of_id(tm.trait_id) {
                        Some(CoreTrait::Cast) => "casts and writers",
                        _ => "hashing",
                    };
                    bailat!(
                        spec,
                        "{name} is called by {by}, never by a program: move what \
                         a program shares with it into a function of its own"
                    )
                }
                if let Some(flags) = value
                    && let Some(eta) = super::compiler::lowering(ctx, &spec, |ctx| {
                        super::compiler::eta_dispatcher(
                            ctx,
                            &spec,
                            &scope.lexical,
                            name,
                            bind,
                        )
                    })?
                {
                    let mut node = compile(ctx, flags, eta, scope, top_id)?;
                    if let Some(l) = node.downcast_mut::<super::lambda::Lambda>() {
                        l.eta = true;
                    }
                    return Ok(node);
                }
                let bind_id = bind.id;
                let (typ, signature) = match ctx.env.poly_binds.contains(&bind_id) {
                    true => match ctx.instance_node_type(spec.id) {
                        Some(typ) => (typ, Signature::Decided),
                        None => (Type::empty_tvar(), Signature::Pending),
                    },
                    false => (
                        active_rec_sig(ctx, &bind.typ)
                            .unwrap_or_else(|| bind.typ.clone()),
                        Signature::Binding,
                    ),
                };
                if ctx.env.ide.is_lsp() {
                    ctx.env.push_reference(ReferenceSite {
                        pos: spec.pos,
                        ori: spec.ori.clone(),
                        scope: scope.lexical.clone(),
                        name: name.clone(),
                        bind_id,
                    });
                }
                Ok(Self::with_signature(ctx, bind_id, typ, signature, top_id, spec))
            }
        }
    }
}

impl Ref {
    /// Set a constructor-trait dispatcher `Ref`'s type directly from its
    /// binding's sealed signature when `CallSite::typecheck0` dispatches via
    /// `constructor_method` without instantiating the dispatcher itself.
    pub(crate) fn set_dispatcher_typ(&mut self, ctx: &CompileCtx) {
        if let Some(b) = ctx.env.by_id.get(&self.id) {
            self.typ = b.typ.clone();
            self.signature = Signature::Decided;
        }
    }

    /// Under a check by bounds, a read of a scheme takes a copy of the
    /// cells that are the scheme's by now; any other name is its
    /// binding's one type. The copy's cells, by the address of the
    /// scheme's cell each copies: a call through the read builds its
    /// instance at them.
    pub(crate) fn copy_scheme(
        &mut self,
        ctx: &mut CompileCtx,
    ) -> Result<Option<AHashMap<usize, TVar>>> {
        let generic = ctx.env.poly_binds.contains(&self.id);
        match self.signature {
            Signature::Decided => return Ok(None),
            // a read made before its binding was known takes the binding's
            // one type
            Signature::Pending if !generic => {
                let Some(t) = ctx.env.by_id.get(&self.id).map(|b| {
                    active_rec_sig(ctx, &b.typ).unwrap_or_else(|| b.typ.clone())
                }) else {
                    return Ok(None);
                };
                let held = mem::replace(&mut self.typ, t);
                self.signature = Signature::Decided;
                solving(|s| s.resolve_placeholder(&ctx.env, &held, &self.typ))
                    .map_err(|e| e.at(&*self.spec))?;
                return Ok(None);
            }
            Signature::Binding if !generic => {
                if self.typ.has_unbound()
                    && let Some(t) = ctx.env.by_id.get(&self.id).map(|b| b.typ.clone())
                    && !t.has_unbound()
                {
                    self.typ = t;
                }
                return Ok(None);
            }
            _ if !generic => return Ok(None),
            _ => (),
        }
        let Some(scheme) = ctx
            .env
            .by_id
            .get(&self.id)
            .map(|b| active_rec_sig(ctx, &b.typ).unwrap_or_else(|| b.typ.clone()))
        else {
            bail!("BUG missing bind {:?}", self.id)
        };
        let mut copies = AHashMap::default();
        let at = current_level();
        let one = solving(|s| {
            let above = Level::GENERIC.depth() - 1;
            s.instantiate_into(&scheme, above, at, &mut copies)
        });
        let held = mem::replace(&mut self.typ, one);
        if matches!(
            mem::replace(&mut self.signature, Signature::Decided),
            Signature::Pending
        ) {
            solving(|s| s.resolve_placeholder(&ctx.env, &held, &self.typ))
                .map_err(|e| e.at(&*self.spec))?;
        }
        Ok(Some(copies))
    }

    /// Replays the reference registration `compile` made with the runtime.
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::new(ctx, id, typ, top_id, spec))
    }
}

pub(in crate::node) fn active_rec_sig(ctx: &CompileCtx, t: &Type) -> Option<Type> {
    if ctx.rec_defs.is_empty() {
        return None;
    }
    t.with_deref(|t| match t {
        Some(Type::Fn(ft)) => ft
            .lambda_ids
            .own()
            .and_then(|id| ctx.rec_defs.get(&id))
            .map(|sig| Type::Fn(sig.clone())),
        _ => None,
    })
}

impl Update for Ref {
    /// An instance checks this node as its definition's check did, refreshing
    /// monomorphic binding reads from `ctx.env.by_id` after pure `env.retype`
    /// updates from enclosing `Select` / `Bind` / `Catch` / formal rows.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        if matches!(self.signature, Signature::Binding) {
            let b_typ = ctx.env.by_id.get(&self.id).map(|b| b.typ.clone());
            if let Some(t) = &b_typ
                && !t.has_unbound()
            {
                self.typ = t.clone();
                return Ok(());
            }
            if let Some(row) = types.typ(self.spec.id) {
                self.typ = row;
                return Ok(());
            }
            if let Some(t) = b_typ {
                self.typ = t;
            }
        }
        if matches!(self.signature, Signature::Pending)
            && let Some(row) = types.typ(self.spec.id)
        {
            self.typ = row;
            self.signature = Signature::Decided;
            return Ok(());
        }
        self.typecheck0(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Ref, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.id.encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // Overlays first, then the store; a store miss rides the resident.
        let dbg = dbgenv::gxdbg_ref();
        let r = match read_var_by(ctx, &self.id, self.top_id, None) {
            Some(VarRead::Delivered(tv)) if !dbg && tv.tag().triggers() => {
                self.resident.set(tv.clone())
            }
            Some(read) => {
                let tv = read.production(ctx, &self.id);
                if !tv.tag().triggers() {
                    audit_quiet(ctx, &self.id, &self.resident, &tv, &self.spec)
                }
                if dbg {
                    let how = match read {
                        VarRead::Delivered(_) => "DELIVERED",
                        VarRead::Late(_) => "LATE",
                        VarRead::Standing(..) => "STANDING",
                    };
                    eprintln!(
                        "REF {} @{} {:?} {how} (ei={} wi={}) tag={:?} val={:?}",
                        self.spec,
                        self.spec.pos,
                        self.id,
                        ctx.event.init(),
                        ctx.event.wake(),
                        tv.tag(),
                        tv.value_cloned()
                    );
                }
                self.resident.set(tv)
            }
            None => {
                if dbg {
                    eprintln!(
                        "REF {} {:?} MISS ride tag={:?}",
                        self.spec,
                        self.id,
                        self.resident.tag()
                    );
                }
                if ctx.event.reborn() {
                    self.resident.set(TagValue::phantom())
                } else {
                    self.resident.ride()
                }
            }
        };
        r
    }

    fn refs(&self, refs: &mut Refs) {
        refs.read(self.id);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let reader = ctx.late_reader(self.top_id);
        ctx.unref_reader(self.id, reader)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    /// A value occurrence of a generalized binding (`Env::poly_binds`)
    /// mints fresh cells for its signature, like a call, and for each
    /// closed definition's signature a holder's type holds
    /// ([`Type::scheme_read`]). Exempt: a self-reference inside the
    /// definition's gate, a fn-typed parameter during its gate, and a
    /// reference to the instance being elaborated, which must share the
    /// definition's cells.
    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        // outside a check (the build reading a call's arguments again) a
        // read decides nothing: the check took its copy
        if !bounds::active() {
            return Ok(());
        }
        solving(|s| s.note_mono_capture_use(self.id));
        self.copy_scheme(ctx).map(|_| ())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Ref(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_ref_node(cx, self.spec.as_ref(), self.id, &self.typ)
    }
}

/// Whether a name `pattern` binds was declared `let mut`.
fn written(ctx: &CompileCtx, pattern: &StructPatternNode) -> bool {
    let mut written = false;
    pattern.ids(&mut |id| written |= ctx.var_written(id));
    written
}

fn mark_value(
    node: &mut Node,
    binding: super::lambda::LambdaBinding,
    method_block: bool,
) {
    if let Some(l) = node.downcast_mut::<super::lambda::Lambda>() {
        l.binding = binding;
    } else if let Some(p) = node.downcast_mut::<super::ExplicitParens>() {
        mark_value(&mut p.n, binding, method_block)
    } else if let Some(g) = node.downcast_mut::<super::error::SeqGuard>() {
        mark_value(&mut g.n, binding, method_block)
    } else if let Some(c) = node.downcast_mut::<super::seq_machine::SeqCapture>() {
        mark_value(&mut c.live, binding, method_block)
    } else if let Some(s) = node.downcast_mut::<super::Sample>()
        && s.is_pass_through()
    {
        mark_value(&mut s.arg.node, binding, method_block)
    } else if method_block
        && let Some(b) = node.downcast_mut::<super::Block>()
        && !b.module
        && let Some(last) = b.children.last_mut()
    {
        mark_value(last, binding, true)
    }
}

/// The direct lambda `node` is, through grouping parentheses, seq wrappers,
/// and pass-through samples, without descending into blocks.
fn direct_lambda_value(node: &Node) -> Option<&super::lambda::Lambda> {
    if let Some(l) = node.downcast_ref::<super::lambda::Lambda>() {
        Some(l)
    } else if let Some(p) = node.downcast_ref::<super::ExplicitParens>() {
        direct_lambda_value(&p.n)
    } else if let Some(g) = node.downcast_ref::<super::error::SeqGuard>() {
        direct_lambda_value(&g.n)
    } else if let Some(c) = node.downcast_ref::<super::seq_machine::SeqCapture>() {
        direct_lambda_value(&c.live)
    } else if let Some(s) = node.downcast_ref::<super::Sample>()
        && s.is_pass_through()
    {
        direct_lambda_value(&s.arg.node)
    } else {
        None
    }
}

/// The lambda `node` is, seen through grouping parentheses and a block's
/// final expression.
fn lambda_value(node: &Node) -> Option<&super::lambda::Lambda> {
    match value_of(node).view() {
        NodeView::Lambda(l) => Some(l),
        _ => None,
    }
}
