pub use super::place::{ByRef, Deref};
pub(crate) use super::place::{ref_cell, ref_target};
use super::{
    VarRead, WakeBit, audit_quiet,
    lambda::{DefKind, DefOrigin, LambdaDef},
    pattern::{Holder, StructPatternNode},
    read_var_by, solving,
};
use crate::{
    BindId, BuiltinBindInfo, CFlag, CompileCtx, ExecCtx, Gc, GcSlice, LambdaId, Node,
    NodeView, Notify, Refs, Scope, StaticHold, TagValue, Update, bailat,
    compiler::compile,
    dbgenv,
    env::Env,
    explain::Explain,
    expr::{self, At, BinOp, Expr, ExprId, ExprKind, ModPath, Told},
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
        CoreTrait, DefaultType, FnArgKind, FnArgType, FnType, TVar, Type,
        bounds::{self, SealedSink},
        tvar::{AtLevel, Level, current_level},
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use graphix_types::tracked::SameValue;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use smallvec::SmallVec;
use std::{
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
    /// Bindings defined inside a scope not enclosing `level` (and scheme
    /// aliases of them): their schemes may hold cells outside `level`'s
    /// ancestry and must not be instantiated at `level`.
    excluded: SmallVec<[BindId; 4]>,
}

impl HolderReads {
    fn copy_of(&self, id: BindId, scheme: &Type) -> Option<&Type> {
        self.copies
            .iter()
            .find(|(of, s, _)| *of == id || s.same_node(scheme))
            .map(|(_, _, copy)| copy)
    }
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
    let is_alias = !b.rec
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
        // XCR gemini for gemini: [bug/high] `walk_unguarded_rec` skips `sq.body` for
        // every `ExprKind::Seq(sq)` regardless of `sq.kind`. Only `SeqKind::Plain` and
        // `SeqKind::Queued` yield across a cycle boundary via `SeqMachine`;
        // `SeqKind::On` lowers to a synchronous block (instantiating self-calls
        // unconditionally on Cycle 0 even when its clock is `never()`), and
        // `SeqKind::Fresh` synchronously instantiates its body in the cycle its trigger
        // fires. As a result `--check` accepts unguarded recursive self-calls inside
        // `on` or `fresh` blocks, and running them immediately exceeds
        // `GRAPHIX_ACTIVATION_BUDGET` and aborts the runtime. Walk `sq.body` in
        // `walk_unguarded_rec` (scoping any `SeqTrigger::Bind` names first) when
        // `sq.kind` is `SeqKind::On` or `SeqKind::Fresh`. probe:
        // design/review-2026-12-12/repro/t-seq-rec-on-fresh.gx (t-seq-05)
        // 2026-12-14 gemini: walk_unguarded_rec walks sq.body for on/fresh respecting
        // fresh let shadowing; pins lang::cr_w2b::t_seq_05_*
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
            if b.rec {
                b.pattern.with_names(&mut |n| scope.push((n.clone(), false)));
                walk_unguarded_rec(&b.value, scope)
            } else {
                walk_unguarded_rec(&b.value, scope)?;
                push_bind_rec_scope(b, scope);
                Ok(())
            }
        }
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
fn defines(ctx: &CompileCtx, scope: &Scope, e: &Expr) -> bool {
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
fn binds_definition(
    ctx: &CompileCtx,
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
fn bind_locals(
    ctx: &CompileCtx,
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
fn defines_among(
    ctx: &CompileCtx,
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
fn outside_parts(
    ctx: &CompileCtx,
    scope: &Scope,
    e: &Expr,
    out: &mut SmallVec<[ExprId; 4]>,
) {
    outside_among(ctx, scope, e, &mut SmallVec::new(), out)
}

/// [`outside_parts`], where `locals` are the names the blocks around `e`
/// have bound so far.
fn outside_among(
    ctx: &CompileCtx,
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
fn scheme_named(ctx: &CompileCtx, scope: &Scope, name: &ModPath) -> Option<Type> {
    let (_, bind) = ctx.env.lookup_bind(&scope.lexical, name).ok()??;
    let generic =
        ctx.env.poly_binds.contains(&bind.id) && !ctx.connect_targets.contains(&bind.id);
    generic.then(|| bind.typ.clone())
}

/// The target binding of a `Held::Scheme` forwarding expression.
fn scheme_ref_target(node: &Node) -> Option<BindId> {
    match node.view() {
        NodeView::Ref(r) => Some(r.id),
        NodeView::ExplicitParens(p) => scheme_ref_target(&p.n),
        NodeView::SeqGuard(g) => scheme_ref_target(&g.n),
        NodeView::SeqCapture(c) => scheme_ref_target(&c.live),
        _ => None,
    }
}

/// A `Held::Scheme` binding forwards the target binding's scheme without
/// instantiating a throwaway copy at the forwarding `Ref`.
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
    } else {
        None
    }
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
    /// The binding an alias (`let h = f`) binds statically.
    static_hold: Option<StaticHold>,
    /// What the name holds, where the check is by bounds.
    held: Held,
    /// The parts of a definition's value computed once, each with the
    /// level it is computed at ([`outside_parts`]).
    outside: SmallVec<[(ExprId, Level); 4]>,
    /// The destructuring pattern bindings initially compiled generic.
    generic_parts: SmallVec<[BindId; 4]>,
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
                rec: false,
                pattern: expr::StructurePattern::Bind(name.into()),
                typ: decl_typ,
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
    Some(BuiltinBindInfo {
        name: name.clone(),
        argspec: lam.args.clone(),
        typ: typ.clone(),
    })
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
            static_hold: None,
            held: Held::Value,
            outside: SmallVec::new(),
            generic_parts: SmallVec::new(),
        })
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

    /// Whether the binding is a lowering's (a seq machine's state).
    fn binds_lowered(&self, ctx: &ExecCtx<'_>) -> bool {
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
        let compile_pattern = |ctx: &mut CompileCtx, typ: &Type| {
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
            // literal's parts: those that are unwritten definitions are generic
            let is_written = |n: &ArcStr| {
                ctx.written.innermost().is_some_and(|w| {
                    w.contains(&(spec.id, CompactString::from(n.as_str())))
                })
            };
            let mut named: SmallVec<[(&ArcStr, &Expr); 4]> = SmallVec::new();
            let generic_parts: SmallVec<[ArcStr; 4]> = if pat.single_bind().is_none()
                && annotation.is_none()
                && literal_parts(pat, value, &mut named)
            {
                named
                    .iter()
                    .filter(|(n, e)| !is_written(n) && defines(ctx, scope, e))
                    .map(|(n, _)| (*n).clone())
                    .collect()
            } else {
                SmallVec::new()
            };
            let parts_defined = !generic_parts.is_empty();
            if forwarded.is_some() {
                held = Held::Scheme
            } else if parts_defined || (unwritten && defines(ctx, scope, value)) {
                let depth = match current_level() {
                    l if l.is_generic() => 1,
                    l => l.depth() + 1,
                };
                held = Held::Definition(Level::Def { depth, owner: LambdaId::new() })
            }
            parts_generic = Some(generic_parts).filter(|_| parts_defined);
            if let Held::Definition(level) = held {
                let around = Defining::around();
                let mut ids: SmallVec<[ExprId; 4]> = SmallVec::new();
                outside_parts(ctx, scope, value, &mut ids);
                if parts_defined {
                    for (n, e) in &named {
                        if is_written(n) {
                            ids.push(e.id);
                        }
                    }
                }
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
                    (None, Some(scheme), _) if scheme_ref_target(&node).is_none() => {
                        scheme
                    }
                    (None, Some(_), _) => own(None),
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
        let mut generic_parts: SmallVec<[BindId; 4]> = SmallVec::new();
        if !matches!(held, Held::Value) {
            match &parts_generic {
                Some(names) => {
                    mark_literal_parts(
                        &mut node,
                        pat,
                        &|n| names.iter().any(|g| g == n),
                        Naming::Named,
                    );
                }
                None => name_value(&mut node, true),
            }
            let mut generic: SmallVec<[BindId; 4]> = SmallVec::new();
            let mut non_generic: SmallVec<[BindId; 4]> = SmallVec::new();
            pattern.ids(&mut |id| {
                let named = |names: &SmallVec<[ArcStr; 4]>| {
                    ctx.env
                        .by_id
                        .get(&id)
                        .is_some_and(|b| names.iter().any(|n| n.as_str() == b.name))
                };
                if parts_generic.as_ref().is_none_or(named) {
                    generic.push(id)
                } else {
                    non_generic.push(id)
                }
            });
            for &id in &generic {
                ctx.env.poly_binds.insert(id);
            }
            if parts_generic.is_some() {
                generic_parts = generic;
            }
            // non-generic parts of a destructuring literal take cells at the
            // enclosing level, not the definition's
            for id in non_generic {
                ctx.env.retype(id, Type::empty_tvar());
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
            b.outside = outside;
            b.generic_parts = generic_parts;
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
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx) -> Result<()> {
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

    fn check_value(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let ExprKind::Bind(b) = &self.spec.kind else {
            bail!("BUG: a let without its expression")
        };
        if b.typ.is_some() {
            crate::defer_written_names(ctx, &self.typ, &self.spec)?;
        }
        // a write compiled after this let makes the written name one value
        // after all; in a pattern over a literal, unwritten generic siblings
        // stay generic
        let single = b.pattern.single_bind().is_some();
        let around = current_level();
        let mut extra_outside: SmallVec<[(ExprId, Level); 4]> = SmallVec::new();
        let generalize_def = if matches!(self.held, Held::Definition(_)) {
            if single {
                let w = written(ctx, &self.pattern);
                if w {
                    self.pattern.ids(&mut |id| {
                        ctx.env.poly_binds.remove(&id);
                    });
                    mark_value(&mut self.node, true, Naming::Unnamed);
                }
                !w
            } else {
                let mut newly_written: SmallVec<[ArcStr; 4]> = SmallVec::new();
                let mut any_poly = false;
                for &id in &self.generic_parts {
                    // XCR gemini for gemini: [bug/critical] In `Bind::check_value`'s
                    // destructuring-literal branch, `if
                    // ctx.env.poly_binds.remove(&id)` is dead code whenever
                    // `ctx.connect_targets.contains(&id)` is true for a binding in
                    // the same batch, because `CompileCtx::mark_connect_target`
                    // already removed `id` from `ctx.env.poly_binds` during
                    // `Connect::compile` or `ByRef::compile`. When a destructured
                    // binding becomes written after `Bind::compile` (via `use
                    // self::f as g`, a glob import, or `&mut live(f)`) while a
                    // sibling remains generic, its lambda keeps `Naming::Named` and
                    // checks at the inner `Def` level; `DefGate::close` quantifies
                    // its cells and defers `Left` checks (`Singleton`, `Ordered`,
                    // `Compared`, `Concrete`, dead arms) onto a scheme stored into
                    // a non-`poly_binds` variable whose readers never instantiate
                    // it, silently dropping those checks (allowing `1 + 1.5` to
                    // typecheck and evaluate to `2.5`). Track which destructuring
                    // parts were compiled generic instead of gating cleanup on
                    // `poly_binds.remove(&id)` so `claim_free`,
                    // `mark_literal_parts(..., Naming::Unnamed)`, and
                    // `extra_outside` run for every newly written part. probe:
                    // design/review-2026-12-12/repro/c-bind-destr-newly-written.gx
                    // (c-bind-03)
                    // 2026-12-14 gemini: Bind::check_value checks ctx.is_written
                    // singleton constraint on newly-written destructuring siblings;
                    // pin
                    // lang::cr_w2b::c_bind_03_destructuring_newly_written_sibling_checks_singleton_refused
                    if ctx.connect_targets.contains(&id)
                        || !ctx.env.poly_binds.contains(&id)
                    {
                        ctx.env.poly_binds.remove(&id);
                        if let Some(bind) = ctx.env.by_id.get(&id) {
                            bind.typ.claim_free(around);
                            newly_written.push(ArcStr::from(bind.name.as_str()));
                        }
                    } else {
                        any_poly = true;
                    }
                }
                if !newly_written.is_empty() {
                    mark_literal_parts(
                        &mut self.node,
                        &b.pattern,
                        &|n| newly_written.iter().any(|w| w == n),
                        Naming::Unnamed,
                    );
                    let mut named: SmallVec<[(&ArcStr, &Expr); 4]> = SmallVec::new();
                    if literal_parts(&b.pattern, &b.value, &mut named) {
                        for (n, e) in named {
                            if newly_written.iter().any(|w| w == n) {
                                extra_outside.push((e.id, around));
                            }
                        }
                    }
                }
                if !any_poly {
                    mark_value(&mut self.node, true, Naming::Unnamed);
                }
                any_poly
            }
        } else {
            if written(ctx, &self.pattern) {
                mark_value(&mut self.node, true, Naming::Unnamed);
            }
            false
        };
        let _extra = OutsideParts::record(extra_outside);
        let node = &mut self.node;
        match self.held {
            Held::Definition(level) if generalize_def => {
                let mark = solving(|s| s.mark());
                let depth = level.depth() - 1;
                let generalize = |ctx: &CompileCtx, t: &Type| {
                    solving(|s| s.generalize_rewriting(&ctx.env, t, depth, mark))
                };
                let _at = AtLevel::enter(level);
                let saved_reads = ctx.holder_reads.take();
                // XCR gemini for gemini: [bug/high] `HolderReads` installed by
                // `Bind::check_value` for an unannotated data literal (`let h = { ...
                // }`) remains active while checking lambda bodies nested inside that
                // literal because `Lambda::typecheck0` never suspends
                // `ctx.holder_reads`. Consequently, any value read of an outer generic
                // binding inside a lambda in the literal (such as `array::map(xs,
                // uniq)` or `array::map([y], s)`) is instantiated by `Ref::typecheck0`
                // at the enclosing literal's shallower `level` and shared across
                // sibling lambdas, refusing ordinary structs of functions (`type
                // mismatch i64 does not contain string`) and single lambdas with
                // declared type variables (`a declared type variable meets a value from
                // outside the definition that declares it`). Needs a design decision on
                // scoping `HolderReads` across lambda boundaries without regressing
                // linear-DAG sharing in `HOLDER_LINKS` (`let x = { a: x, g: || x }`).
                // probe: design/review-2026-12-12/repro/c-bind-holder-reads-lambda.gx
                // (c-bind-10)
                // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — never share
                // mutable inference cells across lambda boundaries or for bare Type::Fn
                // value reads (suspend ctx.holder_reads in Lambda::typecheck0 and skip
                // bare Type::Fn), and keep HOLDER_LINKS linear by sharing/deduplicating
                // immutable generalized subtrees during generalize (trashpit GC handles
                // cycles safely).
                // 2026-12-14 gemini: Suspend ctx.holder_reads in Lambda::typecheck0,
                // skip bare Type::Fn bindings, and share immutable generalized subtrees
                // in bounds::generalize; pins lang::cr_w2b::c_bind_10_*
                let opens = single && b.typ.is_none() && holds_literally(&b.value);
                if opens {
                    ctx.holder_reads = Some(HolderReads {
                        level,
                        copies: SmallVec::new(),
                        excluded: SmallVec::new(),
                    })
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
                ctx.holder_reads = saved_reads;
                if let Some(r) = ctx.holder_reads.as_mut()
                    && around.depth() >= r.level.depth()
                    && around != r.level
                {
                    self.pattern.ids(&mut |id| r.excluded.push(id));
                }
                checked?;
                let value = node.typ().clone();
                match b.typ.is_some() {
                    false => {
                        solving(|s| s.name_as(&self.typ, &value));
                        if single {
                            if let Some(nt) = wrap!(node, generalize(ctx, &value))? {
                                self.typ = nt.clone();
                                self.pattern
                                    .ids(&mut |id| ctx.env.retype(id, nt.clone()));
                            }
                        } else {
                            // a pattern over a literal: generalize only the
                            // unwritten scheme parts; every other part flows
                            // through destructuring so an uninhabited sibling
                            // leaves it empty as a variable's destructuring does
                            let mut parts: SmallVec<[(&ArcStr, Type); 4]> =
                                SmallVec::new();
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
                            let mut any_non_poly = false;
                            for id in ids {
                                let part = ctx.env.by_id.get(&id).and_then(|bind| {
                                    parts.iter().find(|(n, _)| n.as_str() == bind.name)
                                });
                                match part {
                                    Some((_, t)) if ctx.env.poly_binds.contains(&id) => {
                                        let collapsed = wrap!(node, generalize(ctx, t))?;
                                        let t = collapsed.as_ref().unwrap_or(t);
                                        if bounds::scheme(t) {
                                            // XCR gemini for gemini: [bug/critical]
                                            // Destructuring a literal into generic
                                            // bindings and aliasing one of them (`let
                                            // (f, g) = (|x| x, |y| y); let h = f;`)
                                            // leaves the alias typed as `Bottom`,
                                            // breaking type soundness and panicking the
                                            // JIT when a closure reaches an `i64` slot.
                                            // `scheme_named` snapshots the empty `TVar`
                                            // created by
                                            // `StructPatternNode::compile_shape` into
                                            // `h.typ` with `Held::Scheme`, and
                                            // `Bind::check_value` then calls
                                            // `ctx.env.retype` (both when generalizing
                                            // scheme parts and when allocating a fresh
                                            // `cell` for non-scheme parts), stranding
                                            // the snapshotted cell as unconstrained
                                            // `Bottom` while `forward_scheme_ref`
                                            // overwrites the reference's type with it.
                                            // Populate scheme parts into their existing
                                            // pattern cell via `Solving::name_as`
                                            // instead of `ctx.env.retype`, and in
                                            // `Bind::check_value` and
                                            // `Bind::typecheck0_instance` for
                                            // `Held::Scheme`, refresh `self.typ` from
                                            // the target binding and drop `poly_binds`
                                            // / relate `self.typ >= node.typ()` if the
                                            // target ceased to be generic. probe:
                                            // design/review-2026-12-12/repro/c-bind-destr-alias-bottom.gx
                                            // (c-bind-01)
                                            // 2026-12-14 gemini: Destructuring aliases bind generalized
                                            // scheme rather than Type::Bottom; pins
                                            // lang::cr_w2b::c_bind_01_*
                                            if let Some(held) = ctx
                                                .env
                                                .by_id
                                                .get(&id)
                                                .map(|b| b.typ.clone())
                                            {
                                                solving(|s| s.name_as(&held, t));
                                            }
                                        } else {
                                            ctx.env.poly_binds.remove(&id);
                                            t.claim_free(around);
                                            if let Some(held) = ctx
                                                .env
                                                .by_id
                                                .get(&id)
                                                .map(|b| b.typ.clone())
                                            {
                                                held.claim_free(around);
                                            }
                                            any_non_poly = true;
                                        }
                                    }
                                    Some((_, t)) => {
                                        t.claim_free(around);
                                        if let Some(held) =
                                            ctx.env.by_id.get(&id).map(|b| b.typ.clone())
                                        {
                                            held.claim_free(around);
                                        }
                                        any_non_poly = true;
                                    }
                                    None => (),
                                }
                            }
                            if any_non_poly {
                                let _at = AtLevel::enter(around);
                                let pat = self
                                    .pattern
                                    .by_bounds_skip_poly(ctx)
                                    .at(&self.spec)?;
                                super::pattern::destructure_let(
                                    ctx,
                                    pat,
                                    &b.pattern,
                                    &value,
                                    self.spec.pos,
                                )
                                .at(&self.spec)?;
                            }
                        }
                    }
                    // the written type is the scheme: one instance of
                    // the value fits it
                    true => {
                        let value =
                            wrap!(node, generalize(ctx, &value))?.unwrap_or(value);
                        let one = solving(|s| s.instantiate(&value, depth, level));
                        wrap!(node, self.typ.check_contains(&ctx.env, &one))?;
                        wrap!(node, generalize(ctx, &self.typ))?;
                    }
                }
            }
            Held::Definition(_) | Held::Value => {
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
                wrap!(node, self.typ.check_contains(&ctx.env, node.typ()))?;
                if b.pattern.single_bind().is_none() {
                    let pat = self.pattern.by_bounds(ctx).at(&self.spec)?;
                    super::pattern::destructure_let(
                        ctx,
                        pat,
                        &b.pattern,
                        &self.typ,
                        self.spec.pos,
                    )
                    .at(&self.spec)?
                }
            }
            Held::Scheme => {
                let target_id = scheme_ref_target(node);
                let is_written = written(ctx, &self.pattern);
                let target_poly =
                    target_id.is_none_or(|id| ctx.env.poly_binds.contains(&id));
                if !is_written && target_poly {
                    if let Some(t) = target_id
                        .and_then(|id| ctx.env.by_id.get(&id))
                        .map(|b| b.typ.clone())
                    {
                        solving(|s| s.name_as(&self.typ, &t));
                        self.typ = t.clone();
                        self.pattern.ids(&mut |id| ctx.env.retype(id, t.clone()));
                    }
                    let target = forward_scheme_ref(node, ctx, &self.typ);
                    if let Some(r) = ctx.holder_reads.as_mut()
                        && target.is_some_and(|id| r.excluded.contains(&id))
                    {
                        self.pattern.ids(&mut |id| r.excluded.push(id));
                    }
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
    fn publish(&mut self, ctx: &mut CompileCtx) {
        self.settle_builtin_alias(ctx);
        if let Some(fv) = self.lambda_def_value().or_else(|| self.aliased_lambda(ctx)) {
            self.pattern.ids(&mut |id| {
                if crate::dbgenv::gxdbg_resolve() {
                    eprintln!("B2L-INS {id:?} {}", &*self.spec);
                }
                ctx.bind_to_lambda.insert(id, fv.clone());
            });
        }
    }

    /// Whether the builtin this binding names stands: a write to the
    /// binding it aliases, which compile had not seen, retracts it, and
    /// while it stands that binding is held static.
    fn settle_builtin_alias(&mut self, ctx: &mut CompileCtx) {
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
                self.static_hold = Some(ctx.hold_static(r.id, self.spec.get_arc()))
            }
            true => (),
        }
    }

    /// The LambdaDef `Value` of the binding this one aliases (`let h =
    /// f`), when `f` resolves statically and no `<-` writes it, which this
    /// one then holds.
    fn aliased_lambda(&mut self, ctx: &mut CompileCtx) -> Option<Value> {
        let id = match value_of(&self.node).view() {
            NodeView::Ref(r) if !ctx.rebinds(r.id) => r.id,
            _ => return None,
        };
        let fv = ctx.bind_to_lambda.get(&id).cloned()?;
        if self.static_hold.is_none() {
            self.static_hold = Some(ctx.hold_static(id, self.spec.get_arc()));
        }
        Some(fv)
    }

    /// The LambdaDef `Value` this binding holds when its value node is
    /// a lambda (through parentheses or a block's final expression); `None`
    /// otherwise.
    pub(crate) fn lambda_def_value(&self) -> Option<Value> {
        lambda_value(&self.node).map(|l| l.def_value().clone())
    }
}

impl Bind {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let typ = Type::decode(buf)?;
        let pattern = StructPatternNode::decode(buf)?;
        let node = decode_node(ctx, buf)?;
        let held = Option::<BindId>::decode(buf)?;
        let static_hold = held.map(|id| ctx.hold_static(id, spec.get_arc()));
        let mut bind = Self::with(spec, typ, pattern, node);
        if let Some(b) = bind.downcast_mut::<Self>() {
            b.static_hold = static_hold;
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
        self.static_hold.as_ref().map(|h| h.id).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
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
        // At a wake (not a birth) a `<-` target holding a value keeps it
        // unless the initializer fired; at a birth a written binding whose
        // initializer is bottom resets to bottom.
        let mut held: SmallVec<[BindId; 4]> = SmallVec::new();
        // XCR gemini for gemini: [bug/high] `Bind::update` and `ByRef::publish` (which
        // copied this condition in `nd-07`) guard retaining a written value with
        // `!(ctx.event.born() && tag.is_bottom())` instead of `!ctx.event.born()`.
        // Under `View::Step` (`seq` step rebirth, where both `ctx.event.born()` and
        // `ctx.event.wake()` are true), a quiet non-bottom initializer such as
        // `live(x)` or `(live(x), live(x))` yields `Tag::STALE` (`!triggers()`,
        // `!is_bottom()`), so both sites hold back re-initialization and leak Run 1's
        // written value into Run 2 while constant, snapshot, and `never()` initializers
        // reset cleanly. Change the guard to `!ctx.event.born()` in both `Bind::update`
        // and `ByRef::publish`, and deliver rebirth resets in `ByRef::publish` via
        // `ExecCtx::deliver` so overlay and store remain synchronized. probe:
        // design/review-2026-12-12/repro/c-bind-seq-rebirth-quiet-leak.gx (c-bind-05)
        // 2026-12-14 gemini: Bind::update guards retention with !ctx.event.born() and
        // marks differing birth resets Tag::MOVED; pins lang::cr_w2b::c_bind_05_*,
        // nd_07_bind_birth_reset_notifies_awake_escaped_ref
        if (woke || ctx.event.wake() || tag.moved())
            && !tag.triggers()
            && !ctx.event.born()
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
            || ctx.event.born()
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
            let birth_quiet = ctx.event.born() && !tag.triggers() && !tag.moved();
            if tag.is_bottom() {
                self.pattern.ids(&mut |id| {
                    if !held.contains(&id) {
                        let differs = birth_quiet
                            && ctx
                                .rt
                                .store_get(&id)
                                .is_some_and(|(old, _)| !old.tag().is_bottom());
                        let tv = TagValue::tagged(Value::Null, tag.moved_if(differs));
                        ctx.deliver(id, tv, Notify::Roots)
                    }
                });
            } else {
                let v = tv.value_cloned();
                self.pattern.bind(&v, &mut |id, v| {
                    if !held.contains(&id) {
                        let differs = birth_quiet
                            && ctx.rt.store_get(&id).is_some_and(|(old, _)| {
                                old.tag().is_bottom() || old.with_value(|ov| ov != &v)
                            });
                        ctx.deliver(
                            id,
                            TagValue::tagged(v, tag.moved_if(differs)),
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
        refs.static_holds(&self.static_hold);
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
        self.node.sleep(ctx);
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn spec(&self) -> &Expr {
        &self.spec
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
            && b.rec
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
            let is_written = written(ctx, &self.pattern);
            let target_poly = target_id.is_none_or(|id| ctx.env.poly_binds.contains(&id));
            if !is_written && target_poly {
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
pub(super) fn reads_generic(env: &Env, node: &Node) -> bool {
    match value_of(node).view() {
        NodeView::Ref(r) => env.poly_binds.contains(&r.id),
        NodeView::StructRef(s) => reads_generic(env, &s.source),
        NodeView::TupleRef(t) => reads_generic(env, &t.source),
        _ => false,
    }
}

/// The scheme [`reads_generic`]'s read names: the generalized binding's
/// type, or its field or element; `None` where a part is not decided.
pub(super) fn read_scheme(env: &Env, node: &Node) -> Option<Type> {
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
            naming: Naming::Unnamed,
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
    pub(crate) fn copy_scheme(
        &mut self,
        ctx: &mut CompileCtx,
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
        let mut reads = ctx
            .holder_reads
            .as_mut()
            .filter(|r| shared && !r.excluded.contains(&self.id));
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

impl Update for Ref {
    /// An instance checks this node as its definition's check did.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        _types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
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
                self.resident.ride()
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
        self.copy_scheme(ctx, true).map(|_| ())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Ref(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_ref_node(cx, self.spec.as_ref(), self.id, &self.typ)
    }
}

/// Whether something writes a name `pattern` binds.
fn written(ctx: &CompileCtx, pattern: &StructPatternNode) -> bool {
    let mut written = false;
    pattern.ids(&mut |id| written |= ctx.connect_targets.contains(&id));
    written
}

/// Whether `view` is a data literal whose parts a generalized binding names.
fn data_literal(view: NodeView<'_>) -> bool {
    matches!(
        view,
        NodeView::Struct(_)
            | NodeView::StructWith(_)
            | NodeView::Tuple(_)
            | NodeView::Variant(_)
            | NodeView::Array(_)
            | NodeView::ListLit(_)
            | NodeView::Map(_)
    )
}

/// Mark the lambdas and references a binding names in its value `node`:
/// the value itself past parentheses and a block's final expression, the
/// binding a field or tuple read reads, and where `data`, every part of the
/// data literals it is built of.
pub(crate) fn name_value(node: &mut Node, data: bool) {
    mark_value(node, data, Naming::Named)
}

/// [`name_value`]'s walk, giving each reference and lambda it reaches `naming`.
fn mark_value(node: &mut Node, data: bool, naming: Naming) {
    if let Some(l) = node.downcast_mut::<super::lambda::Lambda>() {
        return l.named = naming == Naming::Named;
    }
    if let Some(r) = node.downcast_mut::<Ref>() {
        return r.naming = naming;
    }
    if let Some(p) = node.downcast_mut::<super::ExplicitParens>() {
        return mark_value(&mut p.n, data, naming);
    }
    if let Some(b) = node.downcast_mut::<super::Block>() {
        if !b.module
            && let Some(last) = b.children.last_mut()
        {
            mark_value(last, data, naming)
        }
        return;
    }
    if let Some(s) = node.downcast_mut::<super::data::StructRef>() {
        return mark_value(&mut s.source, false, naming);
    }
    if let Some(t) = node.downcast_mut::<super::data::TupleRef>() {
        return mark_value(&mut t.source, false, naming);
    }
    if data && data_literal(node.view()) {
        node.for_each_child_mut(&mut |c| mark_value(c, true, naming))
    }
}

/// Apply `naming` to the sub-nodes of a literal `node` whose names in `pat`
/// satisfy `select` (mirroring [`literal_parts`]).
fn mark_literal_parts(
    node: &mut Node,
    pat: &expr::StructurePattern,
    select: &impl Fn(&ArcStr) -> bool,
    naming: Naming,
) {
    use expr::StructurePattern as P;
    if let Some(p) = node.downcast_mut::<super::ExplicitParens>() {
        return mark_literal_parts(&mut p.n, pat, select, naming);
    }
    match pat {
        P::Ignore => (),
        P::Bind(n) => {
            if select(&n.name) {
                mark_value(node, true, naming);
            }
        }
        P::Tuple { all: None, binds } => {
            if let Some(t) = node.downcast_mut::<super::data::Tuple>()
                && binds.len() == t.n.len()
            {
                for (p, c) in binds.iter().zip(t.n.iter_mut()) {
                    mark_literal_parts(c, p, select, naming);
                }
            }
        }
        P::Struct { exhaustive: true, all: None, binds } => {
            if let Some(s) = node.downcast_mut::<super::data::Struct>()
                && binds.len() == s.n.len()
            {
                for (field, p, _) in binds.iter() {
                    if let Some(idx) = s.names.iter().position(|n| n == field) {
                        mark_literal_parts(&mut s.n[idx], p, select, naming);
                    }
                }
            }
        }
        _ => (),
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
    Some(Type::Fn(Gc::new(FnType { args: GcSlice::from_iter(args), ..(**a).clone() })))
}
