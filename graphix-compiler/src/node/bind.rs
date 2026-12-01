use super::{
    VarRead, WakeBit, audit_quiet,
    coretraits::with_hooks,
    lambda::{DefBody, DefOrigin, LambdaDef},
    pattern::{Holder, StructPatternNode},
    place::{self, Path, RefPath},
    read_var_by, solving,
};
use crate::{
    BindId, BuiltinBindInfo, CFlag, CompileCtx, ExecCtx, LambdaId, Node, NodeView,
    Notify, Refs, Rt, Scope, StaticHold, Tag, TagValue, Update, bailat,
    compiler::compile,
    dbgenv,
    env::{self, Env},
    explain::Explain,
    expr::{self, At, BinOp, Expr, ExprId, ExprKind, ModPath, PlaceAccess, Told},
    fusion::{
        descend,
        emit::{BodyCx, CompiledExpr, emit_ref_node},
        fuse, fuse_parts,
    },
    ide::{FieldRefSite, ReferenceSite},
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    prune::ReadStamp,
    seek::BoundBy,
    typ::{
        CoreTrait, DefaultType, FnArgKind, FnArgType, FnType, Mutability, TVar, Type,
        bounds::{self, Use},
        tvar::{AtLevel, Level, current_level},
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use graphix_types::tracked::SameValue;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::{Cell, RefCell},
    mem,
};
use triomphe::Arc;

/// The parts recorded for a definition's compile or check ([`OUTSIDE`]),
/// dropped with it.
struct OutsideParts(usize);

impl OutsideParts {
    fn record(parts: impl IntoIterator<Item = (ExprId, Level)>) -> Self {
        OUTSIDE.with_borrow_mut(|held| {
            let before = held.len();
            held.extend(parts);
            Self(before)
        })
    }
}

impl Drop for OutsideParts {
    fn drop(&mut self) {
        OUTSIDE.with_borrow_mut(|parts| parts.truncate(self.0))
    }
}

/// What a `let` binds, under a check by bounds.
#[derive(Debug, Clone, Copy)]
enum Held {
    /// One value: its type flows into the binding's.
    Value,
    /// A definition (a lambda, data holding lambdas, a read of a generic
    /// name's part) nothing writes: its value is checked at this level,
    /// one deeper than the `let`, and what its type reaches there is the
    /// binding's scheme.
    Definition(Level),
    /// Another generic binding's scheme, as it is (`let g = f`).
    Scheme,
}

/// The copies the value reads of a holder's literal share: each generic
/// binding it reads is one copy of that binding's scheme, made at the
/// holder's level, so a chain of holders each reading the last twice holds
/// one copy a link. A call through a read takes a copy of its own.
pub(crate) struct HolderReads {
    level: Level,
    /// The binding read, its scheme, and the copy: a binding that is
    /// another's scheme as it is (`let t = x`) shares that one's copy.
    copies: SmallVec<[(BindId, Type, Type); 4]>,
}

impl HolderReads {
    fn copy_of(&self, id: BindId, scheme: &Type) -> Option<&Type> {
        self.copies
            .iter()
            .find(|(of, s, _)| *of == id || s.same_node(scheme))
            .map(|(_, _, copy)| copy)
    }
}

/// Whether `e` is a literal that holds its parts, under any grouping
/// parentheses: an array, list, map, tuple, variant or struct.
fn holds_literally(e: &Expr) -> bool {
    matches!(
        e.unparen().kind,
        ExprKind::Array { .. }
            | ExprKind::List { .. }
            | ExprKind::Map { .. }
            | ExprKind::Tuple { .. }
            | ExprKind::Variant { .. }
            | ExprKind::Struct(_)
    )
}

/// Whether a `let` of `e` that nothing writes is a definition: a lambda,
/// a generic name, a read of a part of one, a sample of one, or data, a
/// block or an `any` that holds one of those.
fn defines<R: Rt>(ctx: &CompileCtx<R>, scope: &Scope, e: &Expr) -> bool {
    defines_among(ctx, scope, e, &mut SmallVec::new())
}

/// A name a block around an expression has bound so far, and whether it
/// is bound to a definition: the latest binding of a name shadows the
/// others.
type Local = (ArcStr, bool);

/// The lets a block writes ([`super::written_ahead`]).
type Written = AHashSet<(ExprId, CompactString)>;

/// Whether `stmt`, a statement of a block that writes the lets `written`,
/// binds one name to a definition: a write makes its let one value, which
/// every instance of what the block defines shares.
fn binds_definition<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    stmt: &Expr,
    written: &Written,
    locals: &mut SmallVec<[Local; 4]>,
) -> bool {
    let ExprKind::Bind(b) = &stmt.kind else { return false };
    let unwritten = b
        .pattern
        .single_bind()
        .is_some_and(|n| !written.contains(&(stmt.id, CompactString::from(n.as_str()))));
    unwritten && b.typ.is_none() && defines_among(ctx, scope, &b.value, locals)
}

/// The names `stmts`, statements before the value of a block that writes
/// the lets `written`, bind, after those `locals` holds.
fn bind_locals<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    stmts: &[Expr],
    written: &Written,
    locals: &mut SmallVec<[Local; 4]>,
) {
    for stmt in stmts {
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let defined = binds_definition(ctx, scope, stmt, written, locals);
        b.pattern.with_names(&mut |name| locals.push((name.clone(), defined)))
    }
}

/// Whether the latest of `locals` to bind the plain name `name` binds a
/// definition; `None` where none binds it.
fn local_defines(locals: &[Local], name: &str) -> Option<bool> {
    let base = netidx_core::path::Path::basename(name)
        .filter(|_| netidx_core::path::Path::levels(name) == 1)?;
    locals.iter().rev().find(|(l, _)| l.as_str() == base).map(|(_, d)| *d)
}

/// [`defines`], where `locals` are the names the blocks around `e` have
/// bound so far.
fn defines_among<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    e: &Expr,
    locals: &mut SmallVec<[Local; 4]>,
) -> bool {
    let any = |es: &[Expr], locals: &mut SmallVec<[Local; 4]>| {
        es.iter().any(|e| defines_among(ctx, scope, e, locals))
    };
    match &e.kind {
        ExprKind::Lambda(_) => true,
        ExprKind::ExplicitParens(e) | ExprKind::SeqGuard(e) | ExprKind::Live(e) => {
            defines_among(ctx, scope, e, locals)
        }
        // a seqq's capture of a definition is that definition, whichever
        // of the queued copy and the name it reads
        ExprKind::SeqCapture(c) => defines_among(ctx, scope, &c.live, locals),
        ExprKind::Block { exprs } => {
            let bound = locals.len();
            let Some((last, before)) = exprs.split_last() else { return false };
            bind_locals(ctx, scope, before, &super::written_ahead(exprs), locals);
            let defined = defines_among(ctx, scope, last, locals);
            locals.truncate(bound);
            defined
        }
        ExprKind::Struct(s) => {
            s.args.iter().any(|(_, e)| defines_among(ctx, scope, e, locals))
        }
        ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. }
        | ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Any { args } => any(args, locals),
        ExprKind::StructWith(w) => {
            defines_among(ctx, scope, &w.source, locals)
                || w.replace.iter().any(|(_, e)| defines_among(ctx, scope, e, locals))
        }
        ExprKind::StructRef { source, .. } | ExprKind::TupleRef { source, .. } => {
            defines_among(ctx, scope, source, locals)
        }
        ExprKind::Ref { name } => match local_defines(locals, &**name) {
            Some(defined) => defined,
            None => scheme_named(ctx, scope, name).is_some(),
        },
        // a sample of a definition is that definition
        ExprKind::BinOp {
            op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
            rhs,
            ..
        } => defines_among(ctx, scope, rhs, locals),
        _ => false,
    }
}

thread_local! {
    /// The parts of the definitions being compiled or checked that are no
    /// definition themselves, each with the level it is computed at.
    static OUTSIDE: RefCell<Vec<(ExprId, Level)>> = const { RefCell::new(Vec::new()) };
    /// The definition whose value is being compiled, and the level its
    /// once-computed parts are of.
    static DEFINING: Cell<Option<(Level, Level)>> = const { Cell::new(None) };
}

/// [`DEFINING`] while a definition's value compiles.
struct Defining(Option<(Level, Level)>);

impl Defining {
    fn enter(definition: Level, around: Level) -> Self {
        Self(DEFINING.replace(Some((definition, around))))
    }

    /// The level a part computed once is of, for a definition compiled
    /// now: the level around it, or, where it is itself a part of another
    /// definition's value, the level that one's parts are of. A part of
    /// either is computed once whatever instance reads it, so its cells
    /// are no scheme's.
    fn around() -> Level {
        let here = current_level();
        match DEFINING.get() {
            Some((definition, around)) if definition == here => around,
            _ => here,
        }
    }
}

impl Drop for Defining {
    fn drop(&mut self) {
        DEFINING.set(self.0)
    }
}

/// The level `e` is computed at, where `e` is a part of a definition's
/// value that is no definition itself ([`outside_parts`]): it is compiled
/// and checked there.
pub(crate) fn outside(e: &Expr) -> Option<Level> {
    OUTSIDE.with_borrow(|parts| {
        parts.iter().rev().find(|(id, _)| *id == e.id).map(|(_, level)| *level)
    })
}

/// The parts of a definition's value `e` that are computed once, outside
/// it: a part of the data it is built of that is no definition itself,
/// and what a sample of one is sampled by.
fn outside_parts<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    e: &Expr,
    out: &mut SmallVec<[ExprId; 4]>,
) {
    outside_among(ctx, scope, e, &mut SmallVec::new(), out)
}

/// [`outside_parts`], where `locals` are the names the blocks around `e`
/// have bound so far.
fn outside_among<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    e: &Expr,
    locals: &mut SmallVec<[Local; 4]>,
    out: &mut SmallVec<[ExprId; 4]>,
) {
    let part =
        |e: &Expr, locals: &mut SmallVec<[Local; 4]>, out: &mut SmallVec<[ExprId; 4]>| {
            match defines_among(ctx, scope, e, locals) {
                true => outside_among(ctx, scope, e, locals, out),
                false => out.push(e.id),
            }
        };
    match &e.kind {
        ExprKind::ExplicitParens(e) | ExprKind::SeqGuard(e) | ExprKind::Live(e) => {
            outside_among(ctx, scope, e, locals, out)
        }
        ExprKind::SeqCapture(c) => {
            out.push(c.snapshot.id);
            outside_among(ctx, scope, &c.live, locals, out)
        }
        // a statement that binds no definition runs once, and every
        // instance shares what it binds
        ExprKind::Block { exprs } => {
            let bound = locals.len();
            let Some((last, before)) = exprs.split_last() else { return };
            let written = super::written_ahead(exprs);
            for stmt in before.iter() {
                if !binds_definition(ctx, scope, stmt, &written, locals) {
                    out.push(stmt.id)
                }
                bind_locals(ctx, scope, std::slice::from_ref(stmt), &written, locals)
            }
            outside_among(ctx, scope, last, locals, out);
            locals.truncate(bound)
        }
        ExprKind::Struct(s) => s.args.iter().for_each(|(_, e)| part(e, locals, out)),
        ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. }
        | ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Any { args } => args.iter().for_each(|e| part(e, locals, out)),
        ExprKind::StructWith(w) => {
            part(&w.source, locals, out);
            w.replace.iter().for_each(|(_, e)| part(e, locals, out))
        }
        ExprKind::StructRef { source, .. } | ExprKind::TupleRef { source, .. } => {
            part(source, locals, out)
        }
        ExprKind::BinOp {
            op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
            lhs,
            rhs,
        } => {
            out.push(lhs.id);
            part(rhs, locals, out)
        }
        _ => (),
    }
}

/// Where `pat` takes apart a literal of its own shape (a tuple pattern
/// over a tuple literal, a struct pattern over a struct literal, nested),
/// each name it binds with the expression it names; false where it does
/// not, or where it tests anything.
fn literal_parts<'a>(
    pat: &'a expr::StructurePattern,
    e: &'a Expr,
    out: &mut SmallVec<[(&'a ArcStr, &'a Expr); 4]>,
) -> bool {
    use expr::StructurePattern as P;
    let e = e.unparen();
    match (pat, &e.kind) {
        (P::Ignore, _) => true,
        (P::Bind(n), _) => {
            out.push((&n.name, e));
            true
        }
        (P::Tuple { all: None, binds }, ExprKind::Tuple { args }) => {
            binds.len() == args.len()
                && binds.iter().zip(args.iter()).all(|(p, e)| literal_parts(p, e, out))
        }
        (P::Struct { exhaustive: true, all: None, binds }, ExprKind::Struct(s)) => {
            binds.len() == s.args.len()
                && binds.iter().all(|(field, p, _)| {
                    match s.args.iter().find(|(name, _)| name == field) {
                        Some((_, e)) => literal_parts(p, e, out),
                        None => false,
                    }
                })
        }
        _ => false,
    }
}

/// The type each name of `pat` has where `pat` takes apart a literal `e`
/// ([`literal_parts`]) of type `t`.
fn literal_part_types<'a>(
    pat: &'a expr::StructurePattern,
    e: &Expr,
    t: &Type,
    out: &mut SmallVec<[(&'a ArcStr, Type); 4]>,
) -> bool {
    use expr::StructurePattern as P;
    let e = e.unparen();
    match (pat, &e.kind, &t.with_deref(|t| t.cloned())) {
        (P::Ignore, ..) => true,
        // a part nothing has decided yet is its name's type as it stands
        (P::Bind(n), _, decided) => {
            out.push((&n.name, decided.clone().unwrap_or_else(|| t.clone())));
            true
        }
        (P::Tuple { binds, .. }, ExprKind::Tuple { args }, Some(Type::Tuple(ts))) => {
            binds.len() == ts.len()
                && binds
                    .iter()
                    .zip(args.iter())
                    .zip(ts.iter())
                    .all(|((p, e), t)| literal_part_types(p, e, t, out))
        }
        (P::Struct { binds, .. }, ExprKind::Struct(s), Some(Type::Struct(fs))) => {
            binds.iter().all(|(field, p, _)| {
                let e = s.args.iter().find(|(name, _)| name == field);
                let t = fs.iter().find(|(name, ..)| name == field);
                match (e, t) {
                    (Some((_, e)), Some((_, t, _))) => literal_part_types(p, e, t, out),
                    _ => false,
                }
            })
        }
        _ => false,
    }
}

/// `e` past grouping parentheses and seq wrappers.
fn expr_value(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::ExplicitParens(e) | ExprKind::SeqGuard(e) | ExprKind::Live(e) => {
            expr_value(e)
        }
        ExprKind::SeqCapture(c) => expr_value(&c.live),
        _ => e,
    }
}

/// The scheme of the generic binding `name` names, which nothing writes.
fn scheme_named<R: Rt>(
    ctx: &CompileCtx<R>,
    scope: &Scope,
    name: &ModPath,
) -> Option<Type> {
    let (_, bind) = ctx.env.lookup_bind(&scope.lexical, name).ok()??;
    let generic =
        ctx.env.poly_binds.contains(&bind.id) && !ctx.connect_targets.contains(&bind.id);
    generic.then(|| bind.typ.clone())
}

#[derive(Debug)]
pub struct Bind<R: Rt> {
    slept: WakeBit,
    /// The last cycle its readers were walked before it slept: a write
    /// landing after it is a fire no reader saw, re-raised at the wake.
    slept_at: u64,
    pub(crate) spec: Arc<Expr>,
    pub(crate) typ: Type,
    pub(crate) pattern: StructPatternNode,
    pub(crate) node: Node<R>,
    ever_published: bool,
    /// The ids a wake re-raised into this cycle's event, absent from it
    /// before: the enclosing block takes them back after its last
    /// statement, so only the readers that slept with this `let` see them.
    reraised: SmallVec<[BindId; 1]>,
    /// The lets of the block around it, which it marks when a wake
    /// re-raises to it.
    pub(crate) around: Option<super::Lets>,
    /// The binding an alias (`let h = f`) binds statically.
    static_hold: Option<StaticHold>,
    /// What the name holds, where the check is by bounds.
    held: Held,
    /// The parts of a definition's value computed once, each with the
    /// level it is computed at ([`outside_parts`]).
    outside: SmallVec<[(ExprId, Level); 4]>,
}

/// Rewrite a node into a block: each already-compiled operand becomes a
/// `let <name> = <node>` binding (moved, never recompiled) and `body`,
/// an expression over those names compiled under a block scope of its
/// own below `scope`, is the value.
pub(crate) fn lower_over_operands<R: Rt>(
    ctx: &mut CompileCtx<R>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: &Expr,
    top_id: ExprId,
    operands: impl IntoIterator<Item = (ArcStr, Node<R>)>,
    body: Expr,
) -> Result<Node<R>> {
    let scope = scope.append_place("op", spec, None);
    let mut children: Vec<Node<R>> = Vec::new();
    for (name, node) in operands {
        let typ = node.typ().clone();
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
                rec: false,
                pattern: expr::StructurePattern::Bind(name.into()),
                typ: None,
                value: node.spec().clone(),
            })),
        );
        children.push(Bind::with(Arc::new(bspec), typ, pattern, node));
    }
    // under a check by bounds what the build lowers to is checked by it
    let check = crate::typ::bounds::Check::begin();
    let mut body = compile(ctx, flags, body, &scope, top_id)?;
    body.typecheck0(ctx)?;
    check.end(&ctx.env)?;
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
fn builtin_binding<R: Rt>(node: &Node<R>, value: &Expr) -> Option<BuiltinBindInfo> {
    let (Some(l), ExprKind::Lambda(lam), Type::Fn(typ)) =
        (lambda_value(node), &value.unparen().kind, node.typ())
    else {
        return None;
    };
    let def = l.def_value().downcast_ref::<LambdaDef<R>>()?;
    let DefOrigin::Source { body: DefBody::BuiltIn(name), .. } = &def.origin else {
        return None;
    };
    Some(BuiltinBindInfo {
        name: name.clone(),
        argspec: lam.args.clone(),
        typ: typ.clone(),
    })
}

/// The builtin a read of a binding the table names is.
fn aliased_builtin<R: Rt>(
    ctx: &CompileCtx<R>,
    node: &Node<R>,
) -> Option<BuiltinBindInfo> {
    let NodeView::Ref(r) = value_of(node).view() else { return None };
    ctx.builtin_binding(r.id).cloned()
}

impl<R: Rt> Bind<R> {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        pattern: StructPatternNode,
        node: Node<R>,
    ) -> Node<R> {
        Node::new(Self {
            slept: WakeBit::default(),
            slept_at: 0,
            spec,
            typ,
            pattern,
            node,
            ever_published: false,
            reraised: SmallVec::new(),
            around: None,
            static_hold: None,
            held: Held::Value,
            outside: SmallVec::new(),
        })
    }

    /// A write that landed while the binding slept (one queued before the
    /// sleep, a seq machine's reset) was seen by none of the readers that
    /// slept with it: deliver it to them fired, once, at the wake. A reader
    /// outside (a `&mut` that escaped) saw it live, so the enclosing block
    /// takes the delivery back after its last statement. A birth owes nothing:
    /// such a write is the previous run's, which stands but does not fire.
    fn reraise_writes_while_asleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        let slept_at = self.slept_at;
        let mut late: SmallVec<[(BindId, TagValue); 2]> = SmallVec::new();
        self.pattern.ids(&mut |id| {
            if !ctx.event.variables.contains_key(&id)
                && let Some((tv, stamp)) = ctx.rt.store_get(&id)
                && *stamp > slept_at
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

    /// Whether the binding is a lowering's (a seq machine's state).
    fn binds_lowered(&self, ctx: &ExecCtx<'_, R>) -> bool {
        let mut lowered = false;
        self.pattern.ids(&mut |id| {
            lowered |= ctx.env.by_id.get(&id).is_some_and(|b| crate::is_lowered(&b.name))
        });
        lowered
    }

    pub(crate) fn holds_reraised(&self) -> bool {
        !self.reraised.is_empty()
    }

    /// Take back what the wake re-raised ([`Self::reraised`]).
    pub(crate) fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_, R>) {
        for id in self.reraised.drain(..) {
            ctx.event.variables.remove(&id);
        }
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx<R>,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        b: &expr::BindExpr,
    ) -> Result<Node<R>> {
        let expr::BindExpr { rec, pattern: pat, typ: annotation, value } = b;
        let declares_method = netidx_core::path::Path::basename(&*scope.lexical)
            .is_some_and(crate::is_method_block);
        let annotation = match annotation {
            Some(t) => {
                let t = super::lambda::body_annotation(ctx, t, &scope.lexical);
                crate::warn_later_block_names(ctx, flags, &t)?;
                let t = match declares_method {
                    true => t.rewrite_declared_args(&ctx.env)?,
                    false => t.rewrite_trait_args(&ctx.env)?,
                };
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
        let compile_pattern = |ctx: &mut CompileCtx<R>, typ: &Type| {
            let ori = spec.ori.clone();
            StructPatternNode::compile(ctx, typ, pat, Holder::Let, scope, spec.pos, ori)
                .at(&spec)
        };
        let mut held = Held::Value;
        let mut outside: SmallVec<[(ExprId, Level); 4]> = SmallVec::new();
        let mut defining = None;
        let parts_generic: Option<SmallVec<[ArcStr; 4]>>;
        let (node, pattern, typ) = {
            if *rec && pat.single_bind().is_none() {
                bailat!(spec, "can't use rec on a complex pattern")
            }
            if *rec && !matches!(value.unparen().kind, ExprKind::Lambda(_)) {
                bailat!(spec, "let rec may only be used for lambdas")
            }
            let unwritten = pat.single_bind().is_some_and(|n| {
                !ctx.written.innermost().is_some_and(|w| {
                    w.contains(&(spec.id, CompactString::from(n.as_str())))
                })
            });
            let forwarded = match (&expr_value(value).kind, &annotation) {
                (ExprKind::Ref { name }, None) if unwritten => {
                    scheme_named(ctx, scope, name)
                }
                _ => None,
            };
            // a pattern over a literal of its own shape names the
            // literal's parts: those that are definitions are generic
            let mut named: SmallVec<[(&ArcStr, &Expr); 4]> = SmallVec::new();
            let parts_defined = pat.single_bind().is_none()
                && annotation.is_none()
                && literal_parts(pat, value, &mut named)
                && named.iter().any(|(_, e)| defines(ctx, scope, e))
                && !named.iter().any(|(n, _)| {
                    ctx.written.innermost().is_some_and(|w| {
                        w.contains(&(spec.id, CompactString::from(n.as_str())))
                    })
                });
            if forwarded.is_some() {
                held = Held::Scheme
            } else if parts_defined || (unwritten && defines(ctx, scope, value)) {
                let depth = match current_level() {
                    l if l.is_generic() => 1,
                    l => l.depth() + 1,
                };
                held = Held::Definition(Level::Def { depth, owner: LambdaId::new() })
            }
            let generic_parts: SmallVec<[ArcStr; 4]> = match parts_defined {
                true => named
                    .iter()
                    .filter(|(_, e)| defines(ctx, scope, e))
                    .map(|(n, _)| (*n).clone())
                    .collect(),
                false => SmallVec::new(),
            };
            parts_generic = Some(generic_parts).filter(|_| parts_defined);
            if let Held::Definition(level) = held {
                let around = Defining::around();
                let mut ids: SmallVec<[ExprId; 4]> = SmallVec::new();
                outside_parts(ctx, scope, value, &mut ids);
                outside = ids.into_iter().map(|id| (id, around)).collect();
                defining = Some(Defining::enter(level, around))
            }
            let _defining = defining;
            let _parts = OutsideParts::record(outside.iter().copied());
            let _at = match held {
                Held::Definition(level) => Some(AtLevel::enter(level)),
                Held::Value | Held::Scheme => None,
            };
            // a name stands for its value's type as a scheme only where
            // it is one; any other takes a cell of its own, which the
            // value flows into
            let own = |annotation: Option<Type>| match annotation {
                // a written function type's own variables are the
                // binding's, as any other it writes
                Some(t) => {
                    match &t {
                        Type::Fn(ft) => ft.claim(current_level()),
                        t => t.claim_free(current_level()),
                    }
                    t
                }
                None => Type::empty_tvar(),
            };
            // CR claude for eric: [risk/medium] A `let rec` whose self-call sits
            // outside every select arm, nested lambda and seq step can never stop, and
            // nothing says so: a call is an activation whether or not its argument has
            // a value, so `walk(n.next$)` unfolds past the last node. The node-walk
            // binds activations until a budget or memory ends it; fused, the tail loop
            // spins in native code that no budget counts and prints nothing until the
            // interrupt. The check accepts it with no warning. Either warn or refuse
            // here where the body reaches a self-call with none of those three around
            // it, naming `select` as what ends a recursion, or state the rule in the
            // skill and the book. probe:
            // design/review-2026-11-16/repro/x-recursion-bottom-ended-recursion.gx
            // (x-recursion-02)
            if *rec {
                // the name is its definition's own signature while the
                // definition is checked: its body, built then, calls that
                let annotated = annotation.is_some();
                let typ = own(annotation);
                let pattern = compile_pattern(ctx, &typ)?;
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
                    (Some(t), ..) => own(Some(t)),
                    (None, Some(scheme), _) => scheme,
                    (None, None, Held::Definition(_)) => node.typ().clone(),
                    (None, None, _) => own(None),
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
            name_value(&mut node, true);
            let mut generic: SmallVec<[BindId; 4]> = SmallVec::new();
            pattern.ids(&mut |id| {
                let named = |names: &SmallVec<[ArcStr; 4]>| {
                    ctx.env
                        .by_id
                        .get(&id)
                        .is_some_and(|b| names.iter().any(|n| n.as_str() == b.name))
                };
                if parts_generic.as_ref().is_none_or(named) {
                    generic.push(id)
                }
            });
            for id in generic {
                ctx.env.poly_binds.insert(id);
            }
        }
        // a name its block writes, wherever the writer stands, is a `<-`
        // target from its binding on
        if let Some(written) = ctx.written.innermost()
            && !written.is_empty()
        {
            let mut targets: SmallVec<[BindId; 4]> = SmallVec::new();
            pattern.ids(&mut |id| {
                let name = ctx.env.by_id.get(&id).map(|b| b.name.clone());
                if name.is_some_and(|n| written.contains(&(spec.id, n))) {
                    targets.push(id)
                }
            });
            for id in targets {
                ctx.mark_connect_target(id).map_err(|e| e.at(&spec))?;
                if let Some(b) = ctx.env.by_id.get(&id) {
                    b.typ.claim_free(current_level())
                }
            }
        }
        if !matches!(pat, expr::StructurePattern::Bind(_)) {
            pattern.ids(&mut |id| ctx.env.mark_let_pattern(id));
        }
        // a single name over a builtin, or over a name of one, names that
        // one; an instance of the binding the table names writes nothing new
        if let Some(id) = pattern.single_bind_id()
            && let expr::StructurePattern::Bind(_) = pat
            && let Some(info) =
                builtin_binding(&node, value).or_else(|| aliased_builtin(ctx, &node))
            && !ctx.builtin_bindings.get(&id).is_some_and(|i| i.same_value(&info))
        {
            ctx.builtin_bindings.insert(id, info);
        }
        let mut bind = Self::with(spec, typ, pattern, node);
        if let Some(b) = bind.downcast_mut::<Self>() {
            b.held = held;
            b.outside = outside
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
    /// or, where the value is a definition, what its type reaches at the
    /// definition's level becomes the binding's scheme.
    /// The check of the `let`. A written or annotated one's value reads
    /// copies of their own, inside a holder's literal too.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        let ExprKind::Bind(b) = &self.spec.kind else {
            bail!("BUG: a let without its expression")
        };
        let own = b.typ.is_some() || written(ctx, &self.pattern);
        let outer = own.then(|| ctx.holder_reads.take()).flatten();
        let _parts = OutsideParts::record(self.outside.iter().copied());
        let checked = self.check_value(ctx);
        if outer.is_some() {
            ctx.holder_reads = outer
        }
        checked
    }

    fn check_value(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        let ExprKind::Bind(b) = &self.spec.kind else {
            bail!("BUG: a let without its expression")
        };
        // CR claude for claude: [bug/low] The deferred check reaches only
        // annotations the let's compile got through. A bare `let x: T = 1` above
        // `trait T` is refused by `Bind::compile`, before the block's names are
        // registered, as "undefined type T", on the line that declares T; `let x:
        // (T, i64)` gets "trait T used as a type above its declaration", and a
        // `type T` declared below is in force above. Let the compile leave a name
        // it cannot resolve to this check, which knows by then that it is a trait,
        // and pin the bare form beside lang::types::annotation_above_its_trait.
        // probe:
        // design/review-2026-11-16/repro/c-bind-bare-trait-annotation-undefined-type.sh
        // (c-bind-09)
        // 2026-11-18 claude: Moved with the deferred-name check into
        // Bind::check_by_bounds, where the check by bounds runs it; the old typecheck0
        // path is deleted.
        if b.typ.is_some() {
            crate::defer_written_names(ctx, &self.typ, &self.spec)?;
        }
        // CR claude for claude: [bug/low] `written` is true when any name of the
        // pattern is written, and the whole value is then held to one instance:
        // `let (f, n) = (|x| x, 1); n <- 2; (f(1), f("s"))` is refused at `f("s")`
        // ("i64 does not contain string", naming neither the write nor a fix)
        // though nothing writes `f`, while `Bind::compile` generalizes the
        // unwritten names of such a pattern and the forwarded form (`let s = (|x|
        // x, 1); let (f, n) = s; n <- 2`) keeps `f` generic through `type_leaves`.
        // Hold only the written leaves to one instance, as `type_leaves` does, or
        // say in generics.md that one written name makes every sibling one instance
        // and name the write in the refusal. probe:
        // design/review-2026-11-16/repro/c-bind-written-sibling-pins-unwritten-lambda.sh
        // (c-bind-07)
        // 2026-11-19 claude: Moved here from Bind::check_value, deleted with Bind's
        // instance fallback (a let with no row is related in a check of its own now).
        // The check by bounds accepts the probe's three programs: a written name of a
        // pattern over a literal holds only itself to one instance (Held::Definition's
        // parts, check_by_bounds). Pin:
        // lang::quantified::a_literal_s_name_beside_a_written_one_is_generic ([i64:1,
        // "s"]).
        // 2026-12-01 claude: A second look (2026-12-01) found the note above false on
        // the tree: a written name still holds every name of its pattern to one
        // instance. bind.rs's parts_defined is false when any name of the pattern is
        // written, so the whole let is Held::Value, and check_value's 'written' is
        // any-name too. 'let (f, n) = (|x| x + x, 1); (f(1), f(1.5))' checks; with 'n <-
        // 2;' added it is refused ('cannot compute with [i64, f64]: both operands must
        // be one numeric type'), and so is 'let (f, g) = (|x| x, |y| y + y); f <- |x:
        // i64| x + 1; (f(1), g(1), g(1.5))'. The probe's three programs print ok only
        // because one instance of '|x| x' widens to [i64, string], which is also why the
        // pin a_literal_s_name_beside_a_written_one_is_generic cannot fail: it uses the
        // identity. Neither remedy this CR offers was applied: written leaves are not
        // held alone, generics.md says nothing of a written sibling, and the refusal
        // names neither the write nor a fix. A pin that tells the two apart: '|x| x + x'
        // at (f(1), f(1.5)) beside a written sibling.

        // a write compiled after this let makes it one value after all
        let written = written(ctx, &self.pattern);
        if written {
            mark_value(&mut self.node, true, Naming::Unnamed)
        }
        let node = &mut self.node;
        match self.held {
            Held::Definition(level) if !written => {
                let mark = solving(|s| s.mark());
                let depth = level.depth() - 1;
                let generalize = |ctx: &CompileCtx<R>, t: &Type| {
                    solving(|s| s.generalize(&ctx.env, t, depth, mark))
                };
                let _at = AtLevel::enter(level);
                let opens = b.typ.is_none()
                    && ctx.holder_reads.is_none()
                    && holds_literally(&b.value);
                if opens {
                    ctx.holder_reads =
                        Some(HolderReads { level, copies: SmallVec::new() })
                }
                // a recursive definition's name is its own signature while
                // it is checked, whatever its let writes: its body calls
                // that, and the written type takes one instance after
                let own = (b.rec && b.typ.is_some()).then(|| node.typ().clone());
                if let Some(own) = &own {
                    self.pattern.ids(&mut |id| ctx.env.retype(id, own.clone()))
                }
                let checked = wrap!(node, node.typecheck0(ctx));
                if own.is_some() {
                    self.pattern.ids(&mut |id| ctx.env.retype(id, self.typ.clone()))
                }
                if opens {
                    ctx.holder_reads = None
                }
                checked?;
                let value = node.typ().clone();
                match b.typ.is_some() {
                    false => {
                        solving(|s| s.name_as(&self.typ, &value));
                        wrap!(node, generalize(ctx, &value))?;
                        // a pattern over a literal: each name is its part
                        let mut parts: SmallVec<[(&ArcStr, Type); 4]> = SmallVec::new();
                        if b.pattern.single_bind().is_none() {
                            if !literal_part_types(
                                &b.pattern, &b.value, &value, &mut parts,
                            ) {
                                bailat!(
                                    self.spec,
                                    "BUG: a pattern over a literal lost its parts"
                                )
                            }
                            let mut ids: SmallVec<[BindId; 4]> = SmallVec::new();
                            self.pattern.ids(&mut |id| ids.push(id));
                            for id in ids {
                                let part = ctx.env.by_id.get(&id).and_then(|bind| {
                                    parts.iter().find(|(n, _)| n.as_str() == bind.name)
                                });
                                // a definition's name is its scheme; any
                                // other part flows into its name's cell
                                match part {
                                    Some((_, t)) if ctx.env.poly_binds.contains(&id) => {
                                        ctx.env.retype(id, t.clone())
                                    }
                                    Some((_, t)) => {
                                        let held =
                                            ctx.env.by_id.get(&id).map(|b| b.typ.clone());
                                        if let Some(held) = held {
                                            wrap!(node, held.check_contains(&ctx.env, t))?
                                        }
                                    }
                                    None => (),
                                }
                            }
                        }
                    }
                    // the written type is the scheme: one instance of
                    // the value fits it
                    true => {
                        wrap!(node, generalize(ctx, &value))?;
                        let one = solving(|s| s.instantiate(&value, depth, level));
                        wrap!(node, self.typ.check_contains(&ctx.env, &one))?;
                        wrap!(node, generalize(ctx, &self.typ))?
                    }
                }
            }
            Held::Definition(level) => {
                let _at = AtLevel::enter(level);
                wrap!(node, node.typecheck0(ctx))?;
                wrap!(node, self.typ.check_contains(&ctx.env, node.typ()))?;
                if b.pattern.single_bind().is_none() {
                    let pat = self.pattern.by_bounds(ctx).at(&self.spec)?;
                    super::pattern::destructure(ctx, pat, &self.typ, self.spec.pos)
                        .at(&self.spec)?
                }
            }
            Held::Scheme => wrap!(node, node.typecheck0(ctx))?,
            Held::Value => {
                wrap!(node, node.typecheck0(ctx))?;
                wrap!(node, self.typ.check_contains(&ctx.env, node.typ()))?;
                if b.pattern.single_bind().is_none() {
                    let pat = self.pattern.by_bounds(ctx).at(&self.spec)?;
                    super::pattern::destructure(ctx, pat, &self.typ, self.spec.pos)
                        .at(&self.spec)?
                }
            }
        }
        if let Some(t) = defaults_taken(&self.typ, self.node.typ()) {
            self.pattern.ids(&mut |id| ctx.env.retype(id, t.clone()));
            self.typ = t
        }
        self.settle_builtin_alias(ctx);
        if let Some(fv) = self.lambda_def_value().or_else(|| self.aliased_lambda(ctx)) {
            self.pattern.ids(&mut |id| {
                ctx.bind_to_lambda.insert(id, fv.clone());
            });
        }
        Ok(())
    }

    /// What the binding tells the rest of the check: the lambda a name
    /// binds.
    fn publish(&mut self, ctx: &mut CompileCtx<R>) {
        self.settle_builtin_alias(ctx);
        if let Some(fv) = self.lambda_def_value().or_else(|| self.aliased_lambda(ctx)) {
            self.pattern.ids(&mut |id| {
                if crate::dbgenv::gxdbg_resolve() {
                    eprintln!("B2L-INS {id:?} {}", self.spec);
                }
                ctx.bind_to_lambda.insert(id, fv.clone());
            });
        }
    }

    /// Whether the builtin this binding names stands: a write to the
    /// binding it aliases, which compile had not seen, retracts it, and
    /// while it stands that binding is held static.
    fn settle_builtin_alias(&mut self, ctx: &mut CompileCtx<R>) {
        let Some(id) = self.pattern.single_bind_id() else { return };
        let NodeView::Ref(r) = value_of(&self.node).view() else { return };
        if !ctx.builtin_bindings.contains_key(&id) {
            return;
        }
        match ctx.builtin_binding(r.id).is_some() {
            false => {
                ctx.builtin_bindings.remove(&id);
            }
            true if self.static_hold.is_none() => {
                self.static_hold = Some(ctx.hold_static(r.id, &self.spec))
            }
            true => (),
        }
    }

    /// The LambdaDef `Value` of the binding this one aliases (`let h =
    /// f`), when `f` resolves statically and no `<-` writes it, which this
    /// one then holds.
    fn aliased_lambda(&mut self, ctx: &mut CompileCtx<R>) -> Option<Value> {
        let id = match value_of(&self.node).view() {
            NodeView::Ref(r) if !ctx.rebinds(r.id) => r.id,
            _ => return None,
        };
        let fv = ctx.bind_to_lambda.get(&id).cloned()?;
        if self.static_hold.is_none() {
            self.static_hold = Some(ctx.hold_static(id, &self.spec));
        }
        Some(fv)
    }

    /// The LambdaDef `Value` this binding holds when its value node is
    /// a lambda; `None` otherwise.
    pub(crate) fn lambda_def_value(&self) -> Option<Value> {
        // CR claude for claude: [perf/medium] `lambda_value` sees a lambda through
        // parentheses only, while `names_generic` and `aliased_lambda` read the value
        // past a block's final expression (`value_of`). So `let f = { let n = 1; |x:
        // i64| x + n }`, which generics.md lists among the bindings that name a
        // function, records nothing in `bind_to_lambda`: every call through `f`
        // dispatches at run time and `#[native] f(y) * 2` is refused ("no static
        // callee"), where `let f = { let n = 1; let h = |x: i64| x + n; h }` fuses.
        // Read the lambda through `value_of` here. probe:
        // design/review-2026-11-16/repro/c-bind-block-lambda-no-static-callee.gx Also
        // reported as (tests-lang-rest-c-02). (c-bind-06)
        lambda_value(&self.node).map(|l| l.def_value().clone())
    }
}

impl<R: Rt> Bind<R> {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let pattern = StructPatternNode::decode(buf)?;
        let node = decode_node(ctx, buf)?;
        let held = Option::<BindId>::decode(buf)?;
        let static_hold = held.map(|id| ctx.hold_static(id, &spec));
        let mut bind = Self::with(spec, typ, pattern, node);
        if let Some(b) = bind.downcast_mut::<Self>() {
            b.static_hold = static_hold;
        }
        Ok(bind)
    }
}

impl<R: Rt> Update<R> for Bind<R> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        f(&self.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        f(&mut self.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Bind, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.pattern.encode(buf)?;
        self.node.image_encode(buf)?;
        self.static_hold.as_ref().map(|h| h.id).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
        let woke = self.slept.take();
        // a body catches nothing up: only a seq machine's own names (its
        // `pc`, reset while its arm slept) are re-raised, as built
        if woke && !ctx.event.born() && self.binds_lowered(ctx) {
            self.reraise_writes_while_asleep(ctx);
        }
        // a seq machine's own state (its `pc`, a `seqq`'s first credit)
        // is born with the machine, in whatever body it is first run
        let machine_birth = !self.ever_published
            && !ctx.event.born()
            && matches!(self.node.view(), NodeView::Constant(_))
            && self.binds_lowered(ctx);
        let view = ctx.event.view;
        if machine_birth {
            ctx.event.view = view.join(crate::View::Step)
        }
        let tv = self.node.update(ctx);
        ctx.event.view = view;
        let tag = tv.tag();
        // At a wake a `<-` target holding a value keeps it unless the
        // initializer fired; otherwise a production publishes when it
        // fires, first, or quietly after a sleep.
        let mut held: SmallVec<[BindId; 4]> = SmallVec::new();
        // CR claude for eric: [bug/medium] A written binding keeps its value at a seq
        // step's birth as at a wake, so a seq inside a function a step calls reads as
        // the last run's result until this run's lands: `pair(go)` returning (a slow
        // seq, a fast seq) completes its step on the fast one with the slow one's value
        // from the run before, (0, 30) for (20, 30), and the slow run is then aborted
        // with the passed step, so it never answers again. The same seqs written in the
        // step's own text give (20, 30), and design/seq_blocks.md 5 says the enclosing
        // step completes only on this run's production. To decide: whether a birth
        // returns a written binding whose initializer is bottom to bottom, for the
        // lowering's result cell at least; the doc's "a let whose initializer never
        // fires keeps its last value" is the rule this would change. probe:
        // design/review-2026-11-16/repro/x-engine-seq-errors-callee-seq-result-stands-across-runs.gx
        // (x-engine-seq-errors-05)
        if (woke || ctx.event.wake() || tag.moved()) && !tag.triggers() {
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
            if tag.is_bottom() {
                self.pattern.ids(&mut |id| {
                    if !held.contains(&id) {
                        let tv = TagValue::tagged(Value::Null, tag);
                        ctx.deliver(id, tv, Notify::Roots)
                    }
                });
            } else {
                let v = tv.value_cloned();
                self.pattern.bind(&v, &mut |id, v| {
                    if !held.contains(&id) {
                        ctx.deliver(id, TagValue::tagged(v, tag), Notify::Roots)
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
            refs.sought(self.spec.clone(), BoundBy::Let, None, because, |r| {
                self.node.refs(r)
            })
        }
        if refs.seeks_inside(&self.spec) {
            self.pattern.ids(&mut |id| refs.defines(id))
        }
        refs.static_holds(&self.static_hold);
        self.node.refs(refs);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pattern.ids(&mut |id| ctx.forget_binding(id));
        self.node.delete(ctx);
        self.pattern.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if !self.slept.is_set() {
            let cycle = ctx.rt.cycle();
            let walked = ctx.boundary.as_ref().is_some_and(|b| b.visited(cycle));
            self.slept_at = if walked { cycle } else { cycle.saturating_sub(1) };
        }
        self.slept.set();
        self.node.sleep(ctx);
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        match (self.check_by_bounds(ctx), ctx.declared_vals.get(&self.spec.id)) {
            (Err(e), Some((name, typ))) => {
                Err(Told::over(e, &format_compact!("val {name} is declared {typ}")))
            }
            (res, _) => res,
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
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
        ctx: &mut CompileCtx<R>,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        let node = &mut self.node;
        wrap!(node, node.typecheck0_instance(ctx, types))?;
        // a name forwarding a generic binding holds that binding's scheme,
        // which no instance's row may bind; a let its definition's check
        // left no row holds its value's type, related in a check of its own
        if !matches!(self.held, Held::Scheme)
            && !types.settle(ctx, &self.spec, &self.typ)?
        {
            let check = bounds::Check::begin();
            wrap!(self.node, self.typ.check_contains(&ctx.env, self.node.typ()))
                .and_then(|()| check.end(&ctx.env))?
        }
        // each name a pattern binds takes its own row
        if let Some(rows) = types.aux(self.spec.id) {
            let mut rows = rows.iter();
            let mut ids: SmallVec<[BindId; 4]> = SmallVec::new();
            self.pattern.ids(&mut |id| ids.push(id));
            for id in ids {
                let Some(row) = rows.next() else { bail!("BUG: a let's rows short") };
                if let Some(b) = ctx.env.by_id.get(&id) {
                    b.typ.take_row(row);
                }
            }
        }
        self.publish(ctx);
        Ok(())
    }

    fn view(&self) -> NodeView<'_, R> {
        NodeView::Bind(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<Option<Node<R>>> {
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
    pub(crate) naming: Naming,
}

/// Whether a binding names the value a reference reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Naming {
    /// A generalized binding's read is one instance of it.
    Unnamed,
    /// A binding names it (`let g = f`, or a data literal a generalized
    /// `let` holds): the read is a copy of the scheme.
    Named,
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

/// Whether `node`, past grouping parentheses and a block's final
/// expression, reads a generalized binding or a field or tuple of one.
pub(super) fn reads_generic<R: Rt>(env: &Env, node: &Node<R>) -> bool {
    match value_of(node).view() {
        NodeView::Ref(r) => env.poly_binds.contains(&r.id),
        NodeView::StructRef(s) => reads_generic(env, &s.source),
        NodeView::TupleRef(t) => reads_generic(env, &t.source),
        _ => false,
    }
}

/// The scheme [`reads_generic`]'s read names: the generalized binding's
/// type, or its field or element; `None` where a part is not decided.
pub(super) fn read_scheme<R: Rt>(env: &Env, node: &Node<R>) -> Option<Type> {
    let decided = |t: Type| -> Option<Type> {
        match t.deref_cloned()? {
            r @ Type::Ref(_) => r.lookup_ref(env).ok(),
            t => Some(t),
        }
    };
    match value_of(node).view() {
        NodeView::Ref(r) if env.poly_binds.contains(&r.id) => {
            env.by_id.get(&r.id).map(|b| b.typ.clone())
        }
        NodeView::StructRef(s) => match &decided(read_scheme(env, &s.source)?)? {
            Type::Struct(fs) => {
                fs.iter().find(|(n, ..)| *n == s.field_name).map(|(_, t, _)| t.clone())
            }
            _ => None,
        },
        NodeView::TupleRef(t) => match &decided(read_scheme(env, &t.source)?)? {
            Type::Tuple(ts) => ts.get(t.field).cloned(),
            _ => None,
        },
        _ => None,
    }
}

/// What `node` evaluates to past grouping parentheses and a block's final
/// expression.
fn value_of<R: Rt>(node: &Node<R>) -> &Node<R> {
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
    pub(crate) fn new<R: Rt>(
        ctx: &mut CompileCtx<R>,
        id: BindId,
        typ: Type,
        top_id: ExprId,
        spec: impl Into<Arc<Expr>>,
    ) -> Node<R> {
        Self::with_signature(ctx, id, typ, Signature::Binding, top_id, spec)
    }

    fn with_signature<R: Rt>(
        ctx: &mut CompileCtx<R>,
        id: BindId,
        typ: Type,
        signature: Signature,
        top_id: ExprId,
        spec: impl Into<Arc<Expr>>,
    ) -> Node<R> {
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(id, reader);
        Node::new(Self {
            spec: spec.into(),
            typ,
            id,
            top_id,
            resident: TagValue::phantom(),
            signature,
            naming: Naming::Unnamed,
        })
    }

    /// A reference to `name`, as a call's own function names it.
    pub(crate) fn compile<R: Rt>(
        ctx: &mut CompileCtx<R>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node<R>> {
        Self::compile_as(ctx, None, spec, scope, top_id, name)
    }

    /// A value occurrence of `name`: a trait method named is its
    /// eta-expansion, compiled under `flags`.
    pub(crate) fn compile_value<R: Rt>(
        ctx: &mut CompileCtx<R>,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node<R>> {
        Self::compile_as(ctx, Some(flags), spec, scope, top_id, name)
    }

    fn compile_as<R: Rt>(
        ctx: &mut CompileCtx<R>,
        value: Option<BitFlags<CFlag>>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
    ) -> Result<Node<R>> {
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
                    bailat!(spec, "{name} is called by {by}, never by a program")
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
                    return compile(ctx, flags, eta, scope, top_id);
                }
                let bind_id = bind.id;
                let (typ, signature) = match ctx.env.poly_binds.contains(&bind_id) {
                    true => match ctx.instance_node_type(spec.id) {
                        Some(typ) => (typ, Signature::Decided),
                        None => (Type::empty_tvar(), Signature::Pending),
                    },
                    false => (bind.typ.clone(), Signature::Binding),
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
    /// Under a check by bounds, a read of a scheme takes a copy of the
    /// cells that are the scheme's by now; any other name is its
    /// binding's one type. The copy's cells, by the address of the
    /// scheme's cell each copies: a call through the read builds its
    /// instance at them.
    pub(crate) fn copy_scheme<R: Rt>(
        &mut self,
        ctx: &mut CompileCtx<R>,
        shared: bool,
    ) -> Result<Option<AHashMap<usize, TVar>>> {
        let generic = ctx.env.poly_binds.contains(&self.id);
        match self.signature {
            Signature::Decided => return Ok(None),
            // a read made before its binding was known takes the binding's
            // one type
            Signature::Pending if !generic => {
                let Some(t) = ctx.env.by_id.get(&self.id).map(|b| b.typ.clone()) else {
                    return Ok(None);
                };
                let held = mem::replace(&mut self.typ, t);
                self.signature = Signature::Decided;
                held.check_contains(&ctx.env, &self.typ)
                    .map_err(|e| e.at(&*self.spec))?;
                return Ok(None);
            }
            _ if !generic => return Ok(None),
            _ => (),
        }
        let Some(scheme) = ctx.env.by_id.get(&self.id).map(|b| b.typ.clone()) else {
            bail!("BUG missing bind {:?}", self.id)
        };
        let mut copies = AHashMap::default();
        let mut reads = ctx.holder_reads.as_mut().filter(|_| shared);
        let one = match reads.as_ref().and_then(|r| r.copy_of(self.id, &scheme)) {
            Some(one) => one.clone(),
            None => {
                let at = reads.as_ref().map_or_else(current_level, |r| r.level);
                let one = solving(|s| {
                    let above = Level::GENERIC.depth() - 1;
                    s.instantiate_into(&scheme, above, at, &mut copies)
                });
                if let Some(r) = reads.as_mut() {
                    r.copies.push((self.id, scheme.clone(), one.clone()))
                }
                one
            }
        };
        let held = mem::replace(&mut self.typ, one);
        if matches!(
            mem::replace(&mut self.signature, Signature::Decided),
            Signature::Pending
        ) {
            held.check_contains(&ctx.env, &self.typ).map_err(|e| e.at(&*self.spec))?;
        }
        Ok(Some(copies))
    }

    /// Replays the reference registration `compile` made with the runtime.
    pub(crate) fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::new(ctx, id, typ, top_id, spec))
    }
}

impl<R: Rt> Update<R> for Ref {
    /// An instance checks this node as its definition's check did.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Ref, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.id.encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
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
                self.resident.ride()
            }
        };
        r
    }

    fn refs(&self, refs: &mut Refs) {
        refs.read(self.id);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        let reader = ctx.late_reader(self.top_id);
        ctx.unref_reader(self.id, reader)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    /// A value occurrence of a generalized binding (`Env::poly_binds`)
    /// mints fresh cells for its signature, like a call, and for each
    /// closed definition's signature a holder's type holds
    /// ([`Type::scheme_read`]). Exempt: a self-reference inside the
    /// definition's gate, a fn-typed parameter during its gate, and a
    /// reference to the instance being elaborated, which must share the
    /// definition's cells.
    fn typecheck0(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        // outside a check (the build reading a call's arguments again) a
        // read decides nothing: the check took its copy
        if !bounds::active() {
            return Ok(());
        }
        self.copy_scheme(ctx, true).map(|_| ())
    }

    fn view(&self) -> NodeView<'_, R> {
        NodeView::Ref(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_ref_node(cx, self.spec.as_ref(), self.id, &self.typ)
    }
}

/// One accessor of a place reference's path, with its key expression
/// where the key is dynamic.
#[derive(Debug)]
// CR claude for claude: [structure/low] From here to the end of the file (some 1150
// lines: `PlaceStep`, `Place`, `Referent`, `ByRef`, `Deref`, `Addr`, `ref_target`, less
// the few generalization helpers between them) is the reference and place machinery, in
// the file of `let` and the variable read, while node/place.rs, which owns `Path`,
// `Step`, `RefPath` and the read and write along a path, is 480 lines. Move these nodes
// to place.rs so bind.rs keeps `Bind`, `Ref` and what generalizes them; nothing changes
// but the module paths `NodeView`, the image decoder and `ExecCtx::ref_targets` name.
// Found by reading; not run. (c-bind-12)
enum PlaceStep<R: Rt> {
    Index(Node<R>),
    Tuple(usize),
    Field(expr::Name),
    Key(Node<R>, bool),
}

/// The place a `&root[i].f` reference stands for: the root node (a
/// variable reference or a dereference) and the path's steps
/// (design/place_references.md), typed from `scope`. `path` is the path
/// as last resolved.
#[derive(Debug)]
struct Place<R: Rt> {
    root: Node<R>,
    steps: Vec<PlaceStep<R>>,
    scope: ModPath,
    path: Path,
}

impl<R: Rt> PlaceStep<R> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match self {
            PlaceStep::Index(n) => {
                buf.put_u8(0);
                n.image_encode(buf)
            }
            PlaceStep::Tuple(i) => {
                buf.put_u8(1);
                i.encode(buf)
            }
            PlaceStep::Field(f) => {
                buf.put_u8(2);
                f.encode(buf)
            }
            PlaceStep::Key(n, check) => {
                buf.put_u8(3);
                n.image_encode(buf)?;
                check.encode(buf)
            }
        }
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match buf.get_u8() {
            0 => Ok(PlaceStep::Index(decode_node(ctx, buf)?)),
            1 => Ok(PlaceStep::Tuple(usize::decode(buf)?)),
            2 => Ok(PlaceStep::Field(expr::Name::decode(buf)?)),
            3 => Ok(PlaceStep::Key(decode_node(ctx, buf)?, bool::decode(buf)?)),
            _ => Err(PackError::UnknownTag),
        }
    }
}

enum PlaceSpec {
    Index(Expr),
    Tuple(usize),
    Field(expr::Name),
    Key(Expr),
}

/// Whether something writes a name `pattern` binds.
fn written<R: Rt>(ctx: &CompileCtx<R>, pattern: &StructPatternNode) -> bool {
    let mut written = false;
    pattern.ids(&mut |id| written |= ctx.connect_targets.contains(&id));
    written
}

/// Mark the lambdas and references a binding names in its value `node`:
/// the value itself past parentheses and a block's final expression, the
/// binding a field or tuple read reads, and where `data`, every part of the
/// data literals it is built of ([`holds_function`]'s walk).
pub(crate) fn name_value<R: Rt>(node: &mut Node<R>, data: bool) {
    mark_value(node, data, Naming::Named)
}

/// [`name_value`]'s walk, giving each reference it reaches `naming`; a
/// lambda is named only by [`Naming::Named`].
fn mark_value<R: Rt>(node: &mut Node<R>, data: bool, naming: Naming) {
    if let Some(l) = node.downcast_mut::<super::lambda::Lambda>() {
        return l.named |= naming == Naming::Named;
    }
    if let Some(r) = node.downcast_mut::<Ref>() {
        return r.naming = naming;
    }
    if let Some(p) = node.downcast_mut::<super::ExplicitParens<R>>() {
        return mark_value(&mut p.n, data, naming);
    }
    if let Some(b) = node.downcast_mut::<super::Block<R>>() {
        if !b.module
            && let Some(last) = b.children.last_mut()
        {
            mark_value(last, data, naming)
        }
        return;
    }
    if let Some(s) = node.downcast_mut::<super::data::StructRef<R>>() {
        return mark_value(&mut s.source, false, naming);
    }
    if let Some(t) = node.downcast_mut::<super::data::TupleRef<R>>() {
        return mark_value(&mut t.source, false, naming);
    }
    // CR claude for claude: [structure/low] The data literal kinds are listed here and
    // again in `holds_function`, and what a `let` names past parentheses and a block's
    // final expression is walked three ways (`value_of`, this function, `name_passed`'s
    // fallback) beside `ungrouped`, which stops at parentheses. `holds_function`
    // generalizes a binding (`poly_binds`) whose parts this walk must then name, so the
    // copies have to agree: a kind added to one list alone leaves a generalized binding
    // with unnamed parts, and `lambda_def_value` already stops short through
    // `ungrouped`. One `fn data_literal(view) -> bool` for both lists, and
    // `lambda_value` over `value_of`, remove the copies. Found by reading; not run.
    // (c-bind-10)
    let literal = matches!(
        node.view(),
        NodeView::Struct(_)
            | NodeView::StructWith(_)
            | NodeView::Tuple(_)
            | NodeView::Variant(_)
            | NodeView::Array(_)
            | NodeView::ListLit(_)
            | NodeView::Map(_)
    );
    if data && literal {
        node.for_each_child_mut(&mut |c| mark_value(c, true, naming))
    }
}

/// The lambda `node` is, seen through grouping parentheses.
fn lambda_value<R: Rt>(node: &Node<R>) -> Option<&super::lambda::Lambda> {
    match ungrouped(node) {
        NodeView::Lambda(l) => Some(l),
        _ => None,
    }
}

/// What `node` is under its grouping parentheses.
fn ungrouped<R: Rt>(node: &Node<R>) -> NodeView<'_, R> {
    let mut view = node.view();
    while let NodeView::ExplicitParens(p) = view {
        view = p.n.view();
    }
    view
}

/// Where a place resolved to this cycle.
struct Address<'a> {
    /// The binding at the bottom of the reference chain.
    bind: BindId,
    /// The path from `bind`'s value.
    path: &'a Path,
    /// The tail of `path` the place's own steps resolved: the path
    /// from the root node's production.
    steps: &'a [place::Step],
}

/// What a place resolved to this cycle.
struct Resolved<'a> {
    /// `None` while the root's address or a key is undetermined.
    address: Option<Address<'a>>,
    /// The root's production.
    root: TagValue,
    /// Did the root or a key fire?
    moved: bool,
}

/// The binding a place's root stands for and the path already under
/// it (a dereferenced place reference composes); `None` while a
/// dereferenced reference is bottom.
fn root_place<R: Rt>(root: &Node<R>) -> Option<(BindId, &Path)> {
    let any = &**root as &dyn Any;
    match any.downcast_ref::<Ref>() {
        Some(r) => Some((r.id, Path::empty())),
        None => {
            let a = any.downcast_ref::<Deref<R>>()?.addr.as_ref()?;
            Some((a.id, &a.path))
        }
    }
}

impl<R: Rt> Place<R> {
    fn with(root: Node<R>, steps: Vec<PlaceStep<R>>, scope: ModPath) -> Self {
        Place { root, steps, scope, path: Path::new() }
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.root.image_encode(buf)?;
        encode_varint(self.steps.len() as u64, buf);
        for s in &self.steps {
            s.image_encode(buf)?;
        }
        self.scope.encode(buf)
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let root = decode_node(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut steps = Vec::with_capacity(n);
        for _ in 0..n {
            steps.push(PlaceStep::image_decode(ctx, buf)?);
        }
        let scope = ModPath::decode(buf)?;
        Ok(Self::with(root, steps, scope))
    }

    /// The accessor chain of `expr` down to a variable or a
    /// dereference, root first, a bare dereference (`*r`) included;
    /// `None` for anything else, a bare variable included.
    fn of(expr: &Expr) -> Option<(Expr, Vec<PlaceSpec>)> {
        let (root, steps) = expr.place()?;
        if steps.is_empty() && !matches!(root.unparen().kind, ExprKind::Deref(_)) {
            return None;
        }
        let specs = steps
            .into_iter()
            .map(|s| match s {
                PlaceAccess::Index(i) => PlaceSpec::Index(i.clone()),
                PlaceAccess::Tuple(f) => PlaceSpec::Tuple(f),
                PlaceAccess::Field(f) => PlaceSpec::Field(f.clone()),
                PlaceAccess::Key(k) => PlaceSpec::Key(k.clone()),
            })
            .collect();
        Some((root.clone(), specs))
    }

    fn compile(
        ctx: &mut CompileCtx<R>,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        top_id: ExprId,
        root: Expr,
        specs: Vec<PlaceSpec>,
    ) -> Result<Self> {
        let root = compile(ctx, flags, root, scope, top_id)?;
        let steps = specs
            .into_iter()
            .map(|s| {
                Ok(match s {
                    PlaceSpec::Index(e) => {
                        PlaceStep::Index(compile(ctx, flags, e, scope, top_id)?)
                    }
                    PlaceSpec::Tuple(i) => PlaceStep::Tuple(i),
                    PlaceSpec::Field(f) => PlaceStep::Field(f),
                    PlaceSpec::Key(e) => {
                        PlaceStep::Key(compile(ctx, flags, e, scope, top_id)?, true)
                    }
                })
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Self::with(root, steps, scope.lexical.clone()))
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> Resolved<'_> {
        let root = self.root.update(ctx).clone();
        let mut moved = root.tag().triggers();
        let mut suffix: LPooled<Vec<place::Step>> = LPooled::take();
        let mut complete = true;
        for step in &mut self.steps {
            match step {
                PlaceStep::Index(n) => {
                    let tv = n.update(ctx);
                    moved |= tv.tag().triggers();
                    let i = if tv.tag().is_bottom() {
                        None
                    } else {
                        tv.with_value(super::array::index_i64)
                    };
                    match i {
                        Some(i) => suffix.push(place::Step::Index(i)),
                        None => complete = false,
                    }
                }
                PlaceStep::Tuple(i) => suffix.push(place::Step::Index(*i as i64)),
                PlaceStep::Field(name) => {
                    suffix.push(place::Step::Field(name.name.clone()))
                }
                PlaceStep::Key(n, check) => {
                    let tv = n.update(ctx);
                    moved |= tv.tag().triggers();
                    if tv.tag().is_bottom() {
                        complete = false
                    } else {
                        suffix.push(place::Step::Key(tv.value_cloned(), *check))
                    }
                }
            }
        }
        let own_steps = suffix.len();
        let address = if complete {
            root_place(&self.root).map(|(bind, prefix)| {
                self.path.set(prefix, &suffix);
                Address {
                    bind,
                    path: &self.path,
                    steps: if own_steps == 0 { &[] } else { self.path.suffix() },
                }
            })
        } else {
            None
        };
        Resolved { address, root, moved }
    }

    fn each(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        f(&mut self.root);
        for step in &mut self.steps {
            match step {
                PlaceStep::Index(n) | PlaceStep::Key(n, _) => f(n),
                PlaceStep::Tuple(_) | PlaceStep::Field(_) => (),
            }
        }
    }

    fn each_ref<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        f(&self.root);
        for step in &self.steps {
            match step {
                PlaceStep::Index(n) | PlaceStep::Key(n, _) => f(n),
                PlaceStep::Tuple(_) | PlaceStep::Field(_) => (),
            }
        }
    }

    /// The keys fuse as parts; the root only descends, so it stays the
    /// variable or dereference `root_place` reads.
    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        descend(&mut self.root, ctx)?;
        let keys = self.steps.iter_mut().filter_map(|s| match s {
            PlaceStep::Index(n) | PlaceStep::Key(n, _) => Some(n),
            PlaceStep::Tuple(_) | PlaceStep::Field(_) => None,
        });
        fuse_parts(keys, ctx).map(|_| ())
    }

    /// Whether the part the steps reach in the type of the binding `r`
    /// names holds a variable a read of the binding copies; where a step
    /// does not resolve, whether what it stands on does.
    fn part_holds_generic(&self, ctx: &CompileCtx<R>, r: &Ref) -> bool {
        let Some(bind) = ctx.env.by_id.get(&r.id) else { return true };
        let mut t = bind.typ.clone();
        for step in &self.steps {
            let Some(mut whole) = t.with_deref(|b| b.cloned()) else {
                return crate::holds_generic(&t);
            };
            if let Type::Ref(_) = &whole {
                match whole.lookup_ref(&ctx.env) {
                    Ok(named) => whole = named,
                    Err(_) => return crate::holds_generic(&whole),
                }
            }
            let part = match (step, &whole) {
                (PlaceStep::Field(n), Type::Struct(fs)) => {
                    fs.iter().find(|(f, ..)| *f == n.name).map(|(_, t, _)| t.clone())
                }
                (PlaceStep::Tuple(i), Type::Tuple(ts)) => ts.get(*i).cloned(),
                (PlaceStep::Index(_), Type::Array(e)) => Some(Type::clone(e)),
                (PlaceStep::Key(..), Type::Map(m)) => Some(m.value.clone()),
                _ => None,
            };
            match part {
                Some(part) => t = part,
                None => return crate::holds_generic(&whole),
            }
        }
        crate::holds_generic(&t)
    }

    /// The element type: each step's accessor rule over the root's type,
    /// without the access's failure (a place handles that at runtime). A
    /// writable field step over a union needs every member's field to be
    /// one type, so a write keeps the root in its own member.
    fn elem_type(
        &self,
        ctx: &mut CompileCtx<R>,
        spec: &Expr,
        writable: bool,
    ) -> Result<Type> {
        let mut cur = self.root.typ().clone();
        for step in &self.steps {
            cur = match step {
                // a writable step's part is the part's own type: a write
                // through it is a write of the whole
                PlaceStep::Index(i) => {
                    super::array::check_index(&ctx.env, i)?;
                    let et = Type::empty_tvar();
                    let at = Type::Array(Arc::new(et.clone()));
                    at.check_contains(&ctx.env, &cur)?;
                    if writable {
                        cur.check_contains(&ctx.env, &at)?
                    }
                    et
                }
                PlaceStep::Key(k, _) => {
                    let (kt, vt) = (Type::empty_tvar(), Type::empty_tvar());
                    let mt = Type::map(kt.clone(), vt.clone());
                    mt.check_contains(&ctx.env, &cur)?;
                    kt.check_contains(&ctx.env, k.typ())?;
                    if writable {
                        cur.check_contains(&ctx.env, &mt)?
                    }
                    vt
                }
                PlaceStep::Tuple(i) => {
                    let out = Type::empty_tvar();
                    let (out_, from) = (out.clone(), self.scope.clone());
                    let read = Use::Index { i: *i, out: out_, write: writable, from };
                    solving(|s| s.watch(&ctx.env, &cur, read))?;
                    out
                }
                PlaceStep::Field(name) => {
                    let out = Type::empty_tvar();
                    // the language server shows the field at the read's
                    // type, which the check fills
                    if ctx.env.ide.is_lsp() {
                        ctx.env.push_field_ref(FieldRefSite {
                            pos: name.pos_or(spec.pos),
                            ori: spec.ori.clone(),
                            name: name.name.clone(),
                            typ: out.clone(),
                        });
                    }
                    let read = Use::Field {
                        field: name.name.clone(),
                        out: out.clone(),
                        write: writable,
                    };
                    solving(|s| s.watch(&ctx.env, &cur, read))?;
                    out
                }
            };
        }
        Ok(cur)
    }
}

/// What a reference stands for: a binding's value channel (`&x`, or a
/// derived channel for any other expression), or a place.
#[derive(Debug)]
enum Referent<R: Rt> {
    Channel(Node<R>),
    Place(Place<R>),
}

impl<R: Rt> Referent<R> {
    fn each(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        match self {
            Referent::Channel(n) => f(n),
            Referent::Place(p) => p.each(f),
        }
    }

    fn each_ref<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        match self {
            Referent::Channel(n) => f(n),
            Referent::Place(p) => p.each_ref(f),
        }
    }
}

#[derive(Debug)]
pub struct ByRef<R: Rt> {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    referent: Referent<R>,
    pub id: BindId,
    resident: TagValue,
    /// What the runtime holds the cell stands for, when it holds anything.
    registered: Option<RefPath>,
    /// Shared by every reference value this site published: the last to
    /// drop releases the cell, its place and what it names.
    keep: Option<triomphe::Arc<crate::reference::Keep>>,
}

impl<R: Rt> ByRef<R> {
    fn with(spec: Arc<Expr>, typ: Type, referent: Referent<R>, id: BindId) -> Node<R> {
        Node::new(Self {
            spec,
            typ,
            referent,
            id,
            resident: TagValue::phantom(),
            registered: None,
            keep: None,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let id = BindId::decode(buf)?;
        let referent = match bool::decode(buf)? {
            false => Referent::Channel(decode_node(ctx, buf)?),
            true => Referent::Place(Place::image_decode(ctx, buf)?),
        };
        Ok(Self::with(spec, typ, referent, id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx<R>,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        mutability: Mutability,
        expr: &Expr,
    ) -> Result<Node<R>> {
        let id = BindId::new();
        // A place reference types as a reference to the element and
        // still mints a cell so embedders keep reading the mirror.
        let (referent, typ) = match Place::<R>::of(expr) {
            Some((root, specs)) => {
                let mut place = Place::compile(ctx, flags, scope, top_id, root, specs)?;
                // a writable place in a generalized binding is its scheme's
                if let Mutability::Mut = mutability
                    && let Some(r) = place.root.downcast_mut::<Ref>()
                {
                    r.naming = Naming::Named;
                }
                (
                    Referent::Place(place),
                    Type::ByRef(mutability, Arc::new(Type::empty_tvar())),
                )
            }
            None => {
                let child = compile(ctx, flags, expr.unparen().clone(), scope, top_id)?;
                let named = match (&*child as &dyn Any).downcast_ref::<Ref>() {
                    Some(c) => {
                        ctx.env.byref_chain.insert(id, c.id);
                        true
                    }
                    None => false,
                };
                let referent = match mutability {
                    Mutability::Mut if !named => Type::empty_tvar(),
                    _ => child.typ().clone(),
                };
                // a reference to an unnamed expression is its own cell: its
                // binding types an embedder's write through it
                if !named {
                    let cell = env::Bind {
                        id,
                        typ: referent.clone(),
                        doc: None,
                        scope: scope.lexical.clone(),
                        name: format_compact!("{spec}"),
                        pos: spec.pos,
                        ori: spec.ori.clone(),
                        binder: Some(env::Binder::Referent),
                    };
                    ctx.env.by_id.insert(id, Arc::new(cell));
                }
                (Referent::Channel(child), Type::ByRef(mutability, Arc::new(referent)))
            }
        };
        // a binding a writable reference names is written as a `<-` target
        // is: a wake keeps its last write, and a call through it dispatches
        if let Mutability::Mut = mutability {
            let (named, place) = match &referent {
                Referent::Place(p) => {
                    ((&*p.root as &dyn Any).downcast_ref::<Ref>(), Some(p))
                }
                Referent::Channel(c) => ((&**c as &dyn Any).downcast_ref::<Ref>(), None),
            };
            if let Some(r) = named {
                if let Some(bind) = ctx.env.by_id.get(&r.id) {
                    super::check_same_module_write(bind, scope, true)
                        .map_err(|e| e.at(&spec))?;
                }
                if narrows_generic(ctx, r)
                    && place.is_none_or(|p| p.part_holds_generic(ctx, r))
                {
                    return Err(narrowing_refusal(ctx, r).at(&spec));
                }
                ctx.mark_connect_target(r.id).map_err(|e| e.at(&spec))?;
            }
        }
        Ok(Self::with(spec, typ, referent, id))
    }

    /// Write the cell, which `Deref` reads for a chainless reference and
    /// embedders read directly: a fire this cycle, bottoms included, as a
    /// `let` publishes; a quiet production under an init view stands in
    /// it, so the cell exists from the reference's birth.
    fn publish(&self, ctx: &mut ExecCtx<'_, R>, tv: TagValue) {
        // CR claude for claude: [bug/high] A `&mut e` over an unnamed expression is a
        // cell only the reference reaches, so the cell is the state, yet every quiet
        // production under an init view stands the initializer over it: a write through
        // the reference is lost at each wake of the arm that made it (`&mut 0`, `&mut
        // null`, a default `#sel: &mut [T, null] = &mut never()` as tui's browser and
        // gui's window declare). The named form (`let v = 0; &mut v`) keeps the write,
        // as design/sleep_and_wake.md says of a `&mut`'s referent. Stand a quiet
        // production in a writable chainless cell only while the store holds nothing
        // for it, as `Bind::update` holds a `<-` target; a read-only one recomputes as
        // now. Pin both forms beside findings/wake-mut-referent-nov2026. probe:
        // design/review-2026-11-16/repro/c-bind-mut-cell-reset-at-wake.gx (c-bind-01)
        if tv.tag().triggers() {
            ctx.deliver(self.id, tv, Notify::Roots)
        // CR claude for claude: [bug/medium] At a wake this stands the initializer over
        // the fresh cell of a `&mut <expr>`, so a value written through the reference
        // is lost with no event: `&mut 0` and `&mut (base + 0)` written 50 read 0 and 1
        // again after their arm sleeps and wakes, while `&mut z` over a `let z` keeps
        // 50. A `&mut`'s referent is state and keeps the value it holds at a wake. For
        // a writable reference to an unnamed expression, stand a quiet production only
        // while the cell holds nothing, as Bind::update holds a written binding. probe:
        // design/review-2026-11-16/repro/x-refs-fresh-mut-cell-reset-at-wake.gx
        // (x-refs-02)
        } else if ctx.event.init() || tv.tag().moved() {
            ctx.stand(self.id, tv);
        }
    }

    /// Drop the place registration.
    fn unregister(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if self.registered.take().is_some() {
            ctx.rt.clear_ref_path(&self.id);
        }
    }

    /// The cell when the place has no element: bottom.
    fn bottom_mirror(&self, ctx: &mut ExecCtx<'_, R>) {
        ctx.rt.store_insert(self.id, TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM));
    }
}

/// The cell a reference value names.
pub(crate) fn ref_cell(v: &Value) -> Option<BindId> {
    crate::reference::cell(v)
}

/// What the reference `cell` names: its registered place, else the
/// binding at the end of its byref chain, else the cell itself (a
/// chainless reference's own cell is its only storage).
pub(crate) fn ref_target<'a, R: Rt>(
    ctx: &'a ExecCtx<'_, R>,
    cell: BindId,
) -> (BindId, &'a Path) {
    // CR claude for claude: [bug/medium] The binding returned is the one the reference
    // was written against, not its variable: an interface `val` and the binding
    // implementing it are one variable (`CompileCtx::join_interface_pair`) under two
    // ids, so `m::r == &m::x` is false where the module's `r` is `&x`, though a write
    // to `m::x` is read through both; `uniq` over references compares the same way.
    // `ExecCtx::ref_targets` should name the root by its variable (`rt.var_of`) before
    // comparing; `Deref::address` must keep registering the id it has. probe:
    // design/review-2026-11-16/repro/c-bind-ref-equality-across-val.sh (c-bind-05)
    match ctx.rt.ref_path(&cell) {
        Some(RefPath::At(root, path)) => (*root, path),
        Some(RefPath::Nowhere) => (cell, Path::empty()),
        None => (ctx.env.byref_chain.get(&cell).copied().unwrap_or(cell), Path::empty()),
    }
}

impl<R: Rt> Update<R> for ByRef<R> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        self.referent.each_ref(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        self.referent.each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::ByRef, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.id.encode(buf)?;
        match &self.referent {
            Referent::Channel(n) => {
                false.encode(buf)?;
                n.image_encode(buf)
            }
            Referent::Place(p) => {
                true.encode(buf)?;
                p.image_encode(buf)
            }
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
        // the reference fires when its address changes; a write of its
        // root only refreshes the mirror
        let retargeted = match &mut self.referent {
            Referent::Channel(n) => {
                let tv = n.update(ctx).clone();
                self.publish(ctx, tv);
                false
            }
            Referent::Place(place) => {
                let Resolved { address, root, moved } = place.update(ctx);
                let Some(Address { bind, path, steps }) = address else {
                    let lost = matches!(self.registered, Some(RefPath::At(..)));
                    if !matches!(self.registered, Some(RefPath::Nowhere)) {
                        ctx.rt.set_ref_path(self.id, RefPath::Nowhere);
                        self.registered = Some(RefPath::Nowhere);
                    }
                    if lost {
                        self.bottom_mirror(ctx);
                    }
                    return self.resident.set_bottom(lost || ctx.event.born());
                };
                let same = matches!(&self.registered,
                    Some(RefPath::At(r, p)) if *r == bind && p == path);
                // CR claude for claude: [bug/medium] An address that changed with no
                // fire behind it is published as a fire: the mirror gets `Tag::FIRED`
                // and the reference re-fires its readers. That happens at a wake when
                // the key changed while the arm slept, and for a reference outside the
                // arm whose key is a moved value, so `w <- *r` over `&arr[n % 3]`
                // writes in the wake cycle and `count(*r)` ticks. A wake fires nothing
                // for anyone. Separate a retarget a fire caused from a quiet one, and
                // for the quiet one publish the mirror `Tag::MOVED` and stand the
                // reference moved. probe:
                // design/review-2026-11-16/repro/x-sleep-wake-moving-ref-fires-on-quiet-key.gx
                // (x-sleep-wake-02)
                // CR claude for claude: [bug/medium] A changed address is taken as an
                // event even when no input of the place fired: `!same` is true the
                // first time a place reference registers and when its index moved while
                // its arm slept, so the mirror is published fired and the reference
                // fires. `*r` over `&src[0]`, `&st.p` or `&src[b - 1]` then fires at a
                // guard-flip entry and at a wake, where `w <- *r` writes and a count
                // ticks, while `&x` and the plain read `src[i]$` are quiet. That breaks
                // "a wake fires nothing" and this node's own rule ("standing where a
                // body first makes it"). Fire only at a birth or when the address
                // changed and the place's root or index fired; otherwise stand the
                // mirror and set the resident stale, moved if retargeted. Deref's
                // comment about catch-up deciding at a wake describes machinery that is
                // gone. probe:
                // design/review-2026-11-16/repro/x-engine-firing-place-ref-fires-at-entry.gx
                // (x-engine-firing-04)
                let moved = moved || !same;
                if !same {
                    let to = RefPath::At(bind, path.clone());
                    ctx.rt.set_ref_path(self.id, to.clone());
                    self.registered = Some(to);
                }
                // the cell mirrors the element, read through the address;
                // a bottom root sets it bottom
                if moved || ctx.event.init() {
                    let read = match root.tag().is_bottom() {
                        true => None,
                        false => Some(with_hooks(ctx, || {
                            root.with_value(|v| place::read_path(v, steps))
                        })),
                    };
                    match read {
                        Some(Ok(v)) => {
                            let tag = if moved { Tag::FIRED } else { root.tag() };
                            self.publish(ctx, TagValue::tagged(v, tag))
                        }
                        Some(Err(e)) => {
                            // CR claude for claude: [bug/medium] A failed read through
                            // a place reference is a running program's failure, but
                            // this logs it at warn under the module target, not
                            // FAILURE_TARGET, and with no site: "read through a
                            // reference: index 2 out of range for length 1". The
                            // deref's path read below does the same. Under the target
                            // but also siteless are coretraits' "references have no
                            // order, including under Any" and
                            // collection::log_init_oversize. Report all of them with
                            // report_failure! and diagnostic_site of the reading
                            // expression, as arith errors and unhandled `?` are. probe:
                            // design/review-2026-11-16/repro/x-diagnostics-failure-no-site.sh
                            // (x-diagnostics-07)
                            log::warn!("read through a reference: {e}");
                            self.bottom_mirror(ctx);
                        }
                        None => self.bottom_mirror(ctx),
                    }
                }
                !same
            }
        };
        // a reference is a constant: fired where it is born or moves,
        // standing where a body first makes it
        let first = self.resident.tag().is_bottom() && self.keep.is_none();
        if ctx.event.born() || retargeted || first {
            // CR claude for claude: [bug/high] A place reference (`&a[i]`, `&(*r).f`)
            // fires where a body first makes it and at a wake that finds its path
            // moved: `retargeted` is true whenever the path differs from `registered`,
            // which is None on a body's first run and stale after a sleep. Entering or
            // waking a body is not an event, and a plain `&x` stands in both cases;
            // here the reference, its `*r` and every effect over them fire on arm
            // entry, and a holder of a copy outside the arm ticks at the wake
            // (Deref::update makes a moved path fresh). Fire only when the root or a
            // key fired this cycle; otherwise publish the reference stale (first make)
            // or moved (resume), stand the mirror cell with that tag, and let Deref
            // take the cell's tag for a moved path. The Deref comment about catch-up at
            // a wake names a mechanism that is gone. probe:
            // design/review-2026-11-16/repro/x-refs-place-ref-fires-on-entry-and-wake.gx
            // Also reported as (c-bind-02). (x-refs-01)
            let fires = ctx.event.born() || retargeted;
            let target = ctx.env.byref_chain.get(&self.id).copied();
            let target = target.or_else(|| match &self.registered {
                Some(RefPath::At(r, _)) => Some(*r),
                Some(RefPath::Nowhere) | None => None,
            });
            let keep = match &self.keep {
                Some(keep) => {
                    if let Some(t) = target {
                        keep.retarget(t)
                    }
                    keep
                }
                None => self.keep.insert(crate::reference::Lives::keep(
                    ctx.control.lives(),
                    self.id,
                    target,
                )),
            };
            let r = crate::reference::reference(self.id, Some(keep.clone()));
            self.resident.set(match fires {
                true => TagValue::fired(r),
                false => TagValue::stale(r),
            })
        } else {
            self.resident.ride()
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        match self.keep.take() {
            // the references it published keep the cell, its place and what
            // it names until the last one drops (ExecCtx::release_references)
            Some(_) => {
                self.registered = None;
                self.resident = TagValue::phantom();
            }
            None => {
                ctx.env.byref_chain.remove(&self.id);
                ctx.env.by_id.remove(&self.id);
                ctx.rt.store_release(&self.id);
                self.unregister(ctx);
            }
        }
        self.referent.each(&mut |n| n.delete(ctx));
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<Option<Node<R>>> {
        match &mut self.referent {
            Referent::Channel(n) => fuse_parts([n], ctx),
            Referent::Place(p) => p.fuse(ctx).map(|()| None),
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        let mut result = Ok(());
        self.referent.each(&mut |n| {
            if result.is_ok() {
                result = wrap!(n, n.typecheck1(ctx));
            }
        });
        result?;
        if let Referent::Place(place) = &mut self.referent {
            for step in &mut place.steps {
                if let PlaceStep::Key(n, check) = step {
                    *check = n.typ().orders_refs(&ctx.env);
                }
            }
        }
        Ok(())
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_, R> {
        NodeView::ByRef(self)
    }
}

#[derive(Debug)]
pub struct Deref<R: Rt> {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub child: Node<R>,
    pub(super) top_id: ExprId,
    resident: TagValue,
    /// Where the reference points; `None` while it is bottom.
    addr: Option<Addr>,
    /// Its target may fire later in the walk of its own boundary (a
    /// nested block or a call after it in its statement makes it).
    read: ReadStamp,
}

/// A reference's target as a `Deref` reads it: the reference's own
/// cell, which a moving place reference notifies when its path moves,
/// the binding it resolves to and the path into that binding's value
/// (empty unless the reference is a place).
#[derive(Debug, Clone, netidx_derive::Pack)]
struct Addr {
    cell: BindId,
    id: BindId,
    path: Path,
}

/// How a `Deref`'s target changed at an update.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Moved {
    No,
    /// Same binding, another path: a moving place reference's key moved.
    Path,
    /// Another binding than the one it read.
    Target,
    /// The first binding since it read none.
    First,
}

impl<R: Rt> Deref<R> {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        child: Node<R>,
        top_id: ExprId,
        addr: Option<Addr>,
        read: ReadStamp,
    ) -> Node<R> {
        let resident = TagValue::phantom();
        Node::new(Self { spec, typ, child, top_id, resident, addr, read })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let child = decode_node(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        let addr = Option::<Addr>::decode(buf)?;
        let read = ReadStamp::default();
        if let Some(a) = &addr {
            let reader = ctx.stamped_reader(top_id, Some(&read));
            if a.cell != a.id {
                ctx.record_reader(a.cell, reader.clone());
            }
            ctx.record_reader(a.id, reader);
        }
        Ok(Self::with(spec, typ, child, top_id, addr, read))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx<R>,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        expr: &Expr,
    ) -> Result<Node<R>> {
        let child = compile(ctx, flags, expr.clone(), scope, top_id)?;
        let typ = Type::empty_tvar();
        Ok(Self::with(spec, typ, child, top_id, None, ReadStamp::default()))
    }

    /// Address `cell`'s referent: the place it stands for, else the
    /// binding at the end of its byref chain (`&x`'s cell mirrors x a
    /// cycle late, the referent does not; a chainless reference's own
    /// cell is its only storage). Returns the binding and how it moved.
    fn address(&mut self, ctx: &mut ExecCtx<'_, R>, cell: BindId) -> (BindId, Moved) {
        let (id, path) = ref_target(ctx, cell);
        let (same_id, same_path) = match &self.addr {
            Some(a) => (a.id == id, a.id == id && &a.path == path),
            None => (false, false),
        };
        let path: Option<Path> = (!same_path).then(|| path.clone());
        let moved = match (&mut self.addr, path) {
            (Some(a), None) => {
                Self::swap_cell(ctx, a, cell, self.top_id, &self.read);
                Moved::No
            }
            (Some(a), Some(p)) if same_id => {
                Self::swap_cell(ctx, a, cell, self.top_id, &self.read);
                a.path = p;
                Moved::Path
            }
            (prev, p) => {
                let moved = match prev {
                    Some(_) => Moved::Target,
                    None => Moved::First,
                };
                ctx.event.learned = true;
                self.release(ctx);
                let reader = ctx.stamped_reader(self.top_id, Some(&self.read));
                // CR claude for claude: [perf/low] A Deref registers as a late reader
                // of the reference's cell whenever the cell is not the referent, but
                // for a chained reference (`&b`, whose target the byref chain fixes) it
                // never reads the cell: it reads `b`, and the cell only tells it of a
                // place whose path moved. ByRef::publish fires that cell at every fire
                // of `b`, so each Deref of `&b` is marked twice, and one walked before
                // the `&b` expression (a reference written back to an earlier binding)
                // takes the cell's fire late: GX::deliver_late schedules a cycle of its
                // own and walks every such reader again for a value none of them reads.
                // Register on the cell only when it names a place (Rt::ref_path answers
                // for it), and keep that in Addr so release and swap_cell unregister
                // what was registered. probe:
                // design/review-2026-11-16/repro/x-prune-deref-cell-late-walk.gx
                // (x-prune-02)
                if cell != id {
                    ctx.ref_reader(cell, reader.clone());
                }
                ctx.ref_reader(id, reader);
                self.addr = Some(Addr { cell, id, path: p.unwrap_or_default() });
                moved
            }
        };
        (id, moved)
    }

    /// Follow another reference cell to the same binding.
    fn swap_cell(
        ctx: &mut ExecCtx<'_, R>,
        a: &mut Addr,
        cell: BindId,
        top_id: ExprId,
        read: &ReadStamp,
    ) {
        if a.cell == cell {
            return;
        }
        ctx.event.learned = true;
        let reader = ctx.stamped_reader(top_id, Some(read));
        if a.cell != a.id {
            ctx.unref_reader(a.cell, reader.clone());
        }
        if cell != a.id {
            ctx.ref_reader(cell, reader);
        }
        a.cell = cell;
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if let Some(a) = self.addr.take() {
            let reader = ctx.stamped_reader(self.top_id, Some(&self.read));
            if a.cell != a.id {
                ctx.unref_reader(a.cell, reader.clone());
            }
            ctx.unref_reader(a.id, reader);
        }
    }
}

impl<R: Rt> Update<R> for Deref<R> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        f(&self.child)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
        f(&mut self.child)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Deref, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.child.image_encode(buf)?;
        self.top_id.encode(buf)?;
        // CR claude for claude: [dead/low] `addr` is state `update` sets, and an image
        // is taken before any cycle (`Update::image_encode`'s contract), so this always
        // writes `None`: the branch of `Deref::image_decode` that registers readers for
        // a decoded address never runs, and `Addr` derives `Pack` for it alone. Drop
        // the field from the image and decode with `None`. Found by reading; not run.
        // (c-bind-11)
        self.addr.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
        let tv = self.child.update(ctx);
        let addr = tv.tag();
        let cell = match addr.is_bottom() {
            true => None,
            false => tv.with_value(ref_cell),
        };
        let Some(cell) = cell else {
            self.release(ctx);
            return self.resident.set_bottom(addr.triggers());
        };
        let (id, moved) = self.address(ctx, cell);
        // a target the arm around it learns only now may owe a fire
        let owed = super::wake::owed(ctx, &id);
        self.read.read(ctx.rt.cycle());
        let res = read_var_by(ctx, &id, self.top_id, Some(&self.read)).map(|read| {
            let tv = read.production(ctx, &id);
            let tag = tv.tag();
            match owed && !tag.triggers() && !tag.is_bottom() {
                true => TagValue::fired(tv.value_cloned()),
                false => tv,
            }
        });
        let res = match (res, &self.addr) {
            (Some(tv), Some(a)) if !a.path.is_empty() && !tv.tag().is_bottom() => {
                let read =
                    with_hooks(ctx, || tv.with_value(|v| place::read_path(v, &a.path)));
                match read {
                    Ok(v) => {
                        let mut c = TagValue::fired(v);
                        c.retag(tv.tag());
                        Some(c)
                    }
                    Err(e) => {
                        // CR claude for claude: [bug/low] This warning is logged at
                        // every update that finds the element missing, fired or not,
                        // with no source position and under the module's own log
                        // target: a reference left pointing past the end logs one line
                        // per cycle its reader is walked (10 lines for one move in the
                        // probe), and nothing says which `*r` it is. Log once, where
                        // the bottom is fresh, with this node's spec position, under
                        // `FAILURE_TARGET` as the dropped write through the same
                        // reference is; `ByRef::update`'s copy of the message likewise.
                        // probe:
                        // design/review-2026-11-16/repro/c-bind-missing-place-read-logs-every-cycle.sh
                        // (c-bind-08)
                        log::warn!("read through a reference: {e}");
                        // CR claude for claude: [bug/medium] When the reference's path
                        // moved to a place that does not exist and neither the root nor
                        // the reference fired (a copy held by a `<-`, read here), this
                        // bottom is stale, and a `let` over the dereference does not
                        // publish it: `let copy = *held` keeps 20, the element of the
                        // place the reference left, while `*r` over the reference
                        // itself is bottom. A value that becomes bottom is a fresh
                        // bottom. Make it fresh for Moved::Path and Moved::Target
                        // outside a wake, as the `None if moved != Moved::No` branch
                        // below does. probe:
                        // design/review-2026-11-16/repro/x-refs-held-copy-reads-vanished-place.gx
                        // (x-refs-03)
                        // CR claude for claude: [bug/medium] When the read through the
                        // path fails after the path moved (a held copy of `&a[i]` whose
                        // key went past the end), neither the reference nor the root
                        // fired, so this bottom is not fresh; `Bind::update` publishes
                        // nothing for it and a `let v = *h` keeps the old element while
                        // `*r` on the reference itself goes bottom. The arm for a moved
                        // address with nothing to read below already makes its bottom
                        // fresh: do the same here (`moved` is `Path` or `Target`,
                        // outside a wake). probe:
                        // design/review-2026-11-16/repro/c-bind-deref-moved-to-missing-element-keeps-value.gx
                        // (c-bind-04)
                        return self.resident.set_bottom(tv.tag().join(addr).triggers());
                    }
                }
            }
            (res, _) => res,
        };
        match res {
            Some(mut tv) => {
                // a move to another element is read fired
                // CR claude for claude: [bug/medium] A retarget is read fired unless
                // this deref is itself under a wake view, so a deref outside the arm
                // fires when the reference it reads was retargeted quietly by the arm's
                // wake (its production is `Tag::MOVED`): `count(*r2)` ticks and `w <-
                // *r2` writes at the wake. The pins move the referent's value under a
                // fixed reference, never the reference. Read the new target fresh only
                // when the address production fired; when it moved, stand the result
                // moved. The bottom branch below takes the same test. probe:
                // design/review-2026-11-16/repro/x-sleep-wake-deref-fires-on-quiet-retarget.gx
                // (x-sleep-wake-03)
                // CR claude for claude: [bug/medium] Whether a moved address is read
                // fired is decided by this node's own view, so a `*h` outside the arm
                // (View::Cycle) fires when a wake inside the arm moved what `h` names
                // quietly: `**h` over an arm's `let t = select which { 0 => &x, _ => &y
                // }` ticks a `count` at the wake, and so does `*h` over an arm's
                // `&a[i]` whose key moved while it slept; the same program over values
                // reads the new value with no event (design/bind_driven_bodies.md 1.4).
                // A target move needs no `fresh`: the reference changed, so its own tag
                // says fired or moved. A path move needs the tag of the move, which the
                // reference's cell can carry (FIRED for a live key, MOVED at a wake).
                // The comment on the arm below names the deleted wake catch-up. probe:
                // design/review-2026-11-16/repro/c-bind-deref-outside-fires-at-wake.gx
                // (c-bind-03)
                let t = match moved {
                    // at a wake, catch-up decides through the reference's fire
                    Moved::Path | Moved::Target if !ctx.event.wake() => {
                        tv.tag().join(addr).fresh()
                    }
                    Moved::Path | Moved::Target | Moved::No | Moved::First => {
                        tv.tag().join(addr)
                    }
                };
                tv.retag(t);
                if moved == Moved::No && !t.triggers() {
                    audit_quiet(ctx, &id, &self.resident, &tv, &self.spec)
                }
                self.resident.set(tv)
            }
            // a moved address with nothing to read is bottom
            None if moved != Moved::No => {
                let fresh =
                    matches!(moved, Moved::Path | Moved::Target) && !ctx.event.wake();
                self.resident.set_bottom(addr.triggers() || fresh)
            }
            None => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.release(ctx);
        self.child.delete(ctx);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn refs(&self, refs: &mut Refs) {
        self.child.refs(refs);
        if let Some(a) = &self.addr {
            refs.read(a.id);
            refs.read(a.cell);
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<Option<Node<R>>> {
        fuse_parts([&mut self.child], ctx)
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_, R> {
        NodeView::Deref(self)
    }
}

/// Whether a writable reference to `r` could narrow a binding generalized
/// before the reference compiled.
fn narrows_generic<R: Rt>(ctx: &CompileCtx<R>, r: &Ref) -> bool {
    ctx.env.poly_binds.contains(&r.id) && ctx.generalized_earlier(r.id)
}

fn narrowing_refusal<R: Rt>(ctx: &CompileCtx<R>, r: &Ref) -> anyhow::Error {
    let (name, hint) = match ctx.env.by_id.get(&r.id) {
        Some(bind) => super::generic_target(&ctx.env, bind),
        None => (format_compact!("{}", r.spec), ""),
    };
    anyhow::anyhow!(
        "{name} is generic, and a writable reference to it would let a write narrow it: \
         write it with <- a value as general{hint}"
    )
}

impl<R: Rt> ByRef<R> {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx<R>,
        child: &mut super::Child<'_, R>,
        check: bool,
    ) -> Result<()> {
        let mut res = Ok(());
        self.referent.each(&mut |n| {
            if res.is_ok() {
                res = child(n, ctx).map_err(|e| e.at(n.spec()));
            }
        });
        res?;
        if !check {
            return Ok(());
        }
        let Type::ByRef(mutability, cell) = &self.typ else {
            bail!("BUG: a reference not typed as one")
        };
        // a reference to a value of the referent's type: a writable
        // one of exactly that type. A writable reference to an
        // expression no binding names is to a cell of its own, which
        // the expression's values flow into and its uses decide
        let t = match &self.referent {
            Referent::Channel(n)
                if *mutability == Mutability::Mut && !(&**n as &dyn Any).is::<Ref>() =>
            {
                return wrap!(self, cell.check_contains(&ctx.env, n.typ()));
            }
            Referent::Channel(n) => n.typ().clone(),
            Referent::Place(p) => {
                let writable = *mutability == Mutability::Mut;
                // a writable place through `*r` writes through `r`: what
                // `*r` reads is written back whole
                if writable
                    && let Some(d) = (&*p.root as &dyn Any).downcast_ref::<Deref<R>>()
                {
                    let write = Use::Write { value: d.typ.clone() };
                    wrap!(self, solving(|s| s.watch(&ctx.env, d.child.typ(), write)))?;
                }
                wrap!(self, p.elem_type(ctx, &self.spec, writable))?
            }
        };
        let rtype = Type::ByRef(*mutability, Arc::new(t));
        wrap!(self, self.typ.check_contains(&ctx.env, &rtype))
    }
}

impl<R: Rt> Deref<R> {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx<R>,
        child: &mut super::Child<'_, R>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.child, child(&mut self.child, ctx))?;
        if !check {
            return Ok(());
        }
        let read = Type::ByRef(Mutability::Shared, Arc::new(self.typ.clone()));
        wrap!(self, read.check_contains(&ctx.env, self.child.typ()))
    }
}

/// `annotation` with each label it leaves to each implementation
/// ([`DefaultType::Each`]) defaulting as `value`, the function the binding
/// holds, does: the binding keeps its own defaults' types. `None` where the
/// annotation leaves none.
fn defaults_taken(annotation: &Type, value: &Type) -> Option<Type> {
    let Type::Fn(a) = annotation else { return None };
    if !a.args.iter().any(|x| matches!(x.kind.default(), Some(DefaultType::Each))) {
        return None;
    }
    let value = value.with_deref(|t| match t {
        Some(Type::Fn(v)) => Some(v.clone()),
        _ => None,
    })?;
    let args = a.args.iter().map(|x| match &x.kind {
        FnArgKind::Labeled { name, default: Some(DefaultType::Each) } => {
            let own = value
                .args
                .iter()
                .find(|v| v.label() == Some(name))
                .and_then(|v| v.kind.own_default())
                .cloned();
            FnArgType {
                kind: FnArgKind::Labeled {
                    name: name.clone(),
                    default: Some(own.map_or(DefaultType::Each, DefaultType::Of)),
                },
                typ: x.typ.clone(),
            }
        }
        _ => x.clone(),
    });
    Some(Type::Fn(Arc::new(FnType { args: Arc::from_iter(args), ..(**a).clone() })))
}
