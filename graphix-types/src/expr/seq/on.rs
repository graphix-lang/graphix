//! AST-to-AST lowering of `on e { .. }` (`design/on_blocks.md`): a block
//! clocked to one event, with no machine. Every binding outside the block
//! that its text reads is taken as it stands when the event fires (`k ~!
//! v`), and what reads no variable is fired by the event, so a constant
//! acts once an event. Each is a cell ahead of the body: values latch as
//! they arrive, are released on the clock's pulse, and stand until the
//! next.

use super::{
    Parts, block, callee_ref, captured, find_outside_lambdas, fold_outside_lambdas,
    inline_lambda, is_declaration, let_bind, let_pat, r#ref, ref_key, refuse_rec,
    renewed,
    rewrite::{EntryBase, Names, Redirect, Resolve, Rewrite, rewrite_stmts},
    simple_name, simple_ref_name, strip_live, written_cell,
};
use crate::{
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, At, BinOp, BindExpr, CatchExpr, CatchRole, ConnectKind,
        Expr, ExprId, ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, Pattern,
        SelectExpr, SeqTrigger, TryWithExpr,
    },
    stack::ensure_sufficient,
    typ::{Bound, FnType, Mutability, Type, TypeDefId},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use indexmap::IndexMap;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use triomphe::Arc;

/// The prefix of a block's clock, `let #onk<id> = e`.
const CLOCK: &str = "#onk";

/// The prefix of a block's sample of a binding it reads, `let
/// #ons<id>_<n>_<v> = #onk<id> ~! v`.
pub(super) const SAMPLE: &str = "#ons";

/// The prefix of a block's read through a reference it samples, `let
/// #ond<id>_<n>_<r> = #onk<id> ~! *#ons<id>_<n>_<r>`.
pub(super) const TARGET: &str = "#ond";

/// The prefix of a constant fired by the event, `let #onc<id>_<n> =
/// #onk<id> ~! c`.
const FIRED: &str = "#onc";

/// A block's clock and the constants the event fires, each a cell of its
/// own ahead of the body, as a read's sample is: it stands between two
/// events wherever it is read, in an arm that wakes between them too, and
/// no sample stands in the text of a call that takes it, which a
/// `#[native]` over the call would be refused for.
struct Clock<'a> {
    name: &'a str,
    id: u64,
    fired: Vec<(ArcStr, Expr)>,
    /// What a cell ahead of the body cannot name: every name a `let` or a
    /// select arm of the block binds.
    bound: &'a AHashSet<ArcStr>,
    /// Local `let f = |...| ...` inline lambda bindings currently in scope
    /// (standing values that do not fire on the clock).
    standing_fns: LPooled<AHashSet<ArcStr>>,
    /// Lambdas called synchronously inside the `on` block (never escaping),
    /// whose parameter and local-alias derefs are clocked to `name`.
    called_lambdas: LPooled<AHashSet<ExprId>>,
}

impl Clock<'_> {
    /// `constant` fired by the event: its cell, or a sample where it is
    /// written when it is not hoistable or names what no cell ahead of the
    /// body reaches (a local binding the block defines).
    fn fired(&mut self, constant: Expr) -> Expr {
        if !hoistable(&constant) {
            return at(self.name, constant);
        }
        let mut read: LPooled<AHashSet<ArcStr>> = LPooled::take();
        constant.fold((), &mut |(), x| {
            if let ExprKind::Ref { name } | ExprKind::Connect { name, .. } = &x.kind {
                read.insert(ArcStr::from(ref_key(name)));
            }
        });
        let reached = !read.iter().any(|n| self.bound.contains(n));
        if !reached {
            return at(self.name, constant);
        }
        let pos = constant.pos;
        let n = self.fired.len();
        let cell = ArcStr::from(format_compact!("{FIRED}{}_{n}", self.id).as_str());
        self.fired.push((cell.clone(), constant));
        r#ref(pos, &cell)
    }
}

/// Whether `e` contains a literal whose `+`/`-`/`*` arithmetic can overflow
/// at runtime rather than wrap.
fn has_fallible_arith_literal(e: &Expr) -> bool {
    let mut found = false;
    e.fold((), &mut |(), x| {
        if found {
            return;
        }
        if let ExprKind::Constant(
            Value::Decimal(_) | Value::DateTime(_) | Value::Duration(_),
        ) = &x.kind
        {
            found = true;
        }
    });
    found
}

/// Whether `rhs` is a constant divisor that cannot fail `op` (never zero, and
/// for integer division never `-1`, which would overflow `MIN / -1`).
fn safe_divisor(op: BinOp, rhs: &Expr) -> bool {
    match &rhs.unparen().kind {
        ExprKind::Constant(v) => match v {
            Value::U8(n) => *n != 0,
            Value::U16(n) => *n != 0,
            Value::U32(n) | Value::V32(n) => *n != 0,
            Value::U64(n) | Value::V64(n) => *n != 0,
            Value::I8(n) => *n != 0 && (op != BinOp::Div || *n != -1),
            Value::I16(n) => *n != 0 && (op != BinOp::Div || *n != -1),
            Value::I32(n) | Value::Z32(n) => *n != 0 && (op != BinOp::Div || *n != -1),
            Value::I64(n) | Value::Z64(n) => *n != 0 && (op != BinOp::Div || *n != -1),
            Value::F32(_) | Value::F64(_) => true,
            _ => false,
        },
        ExprKind::Neg(inner) => match &inner.unparen().kind {
            ExprKind::Constant(v) => match v {
                Value::I8(n) => *n != 0 && (op != BinOp::Div || *n != 1),
                Value::I16(n) => *n != 0 && (op != BinOp::Div || *n != 1),
                Value::I32(n) | Value::Z32(n) => *n != 0 && (op != BinOp::Div || *n != 1),
                Value::I64(n) | Value::Z64(n) => *n != 0 && (op != BinOp::Div || *n != 1),
                Value::F32(_) | Value::F64(_) => true,
                _ => false,
            },
            _ => false,
        },
        _ => false,
    }
}

/// Whether `e` is safe to hoist ahead of the block's body into a top-level
/// `#onc` cell without running calls, raising errors, failing ops, or
/// creating mutable cells for untaken arms and guards.
fn hoistable(e: &Expr) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::NoOp | ExprKind::Constant(_) | ExprKind::Lambda(_) => true,
        ExprKind::ExplicitParens(inner)
        | ExprKind::Neg(inner)
        | ExprKind::Not { expr: inner }
        | ExprKind::StructRef { source: inner, .. }
        | ExprKind::TupleRef { source: inner, .. } => hoistable(inner),
        ExprKind::StringInterpolate { args }
        | ExprKind::Never { args, .. }
        | ExprKind::Any { args }
        | ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. } => args.iter().all(hoistable),
        ExprKind::Map { args } => args.iter().all(|(k, v)| hoistable(k) && hoistable(v)),
        ExprKind::Struct(s) => s.args.iter().all(|(_, v)| hoistable(v)),
        ExprKind::StructWith(s) => {
            hoistable(&s.source) && s.replace.iter().all(|(_, v)| hoistable(v))
        }
        ExprKind::BinOp { op, lhs, rhs } => {
            let safe_op = match op {
                BinOp::Eq
                | BinOp::Ne
                | BinOp::Lt
                | BinOp::Gt
                | BinOp::Lte
                | BinOp::Gte
                | BinOp::And
                | BinOp::Or
                | BinOp::CheckedAdd
                | BinOp::CheckedSub
                | BinOp::CheckedMul
                | BinOp::CheckedDiv
                | BinOp::CheckedMod => true,
                BinOp::Add | BinOp::Sub | BinOp::Mul => {
                    !has_fallible_arith_literal(lhs) && !has_fallible_arith_literal(rhs)
                }
                BinOp::Div | BinOp::Mod => {
                    !has_fallible_arith_literal(lhs)
                        && !has_fallible_arith_literal(rhs)
                        && safe_divisor(*op, rhs)
                }
                BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample => false,
            };
            safe_op && hoistable(lhs) && hoistable(rhs)
        }
        ExprKind::Apply(_)
        | ExprKind::Qop { .. }
        | ExprKind::Rethrow(_)
        | ExprKind::OrNever(_)
        | ExprKind::TypeCast { .. }
        | ExprKind::ArrayRef { .. }
        | ExprKind::ArraySlice { .. }
        | ExprKind::MapRef { .. }
        | ExprKind::ByRef(..)
        | ExprKind::Deref(_)
        | ExprKind::Construct { .. }
        | ExprKind::Connect { .. }
        | ExprKind::Bind(_)
        | ExprKind::Block { .. }
        | ExprKind::Select(_)
        | ExprKind::Seq(_)
        | ExprKind::SeqMachine(_)
        | ExprKind::SeqCapture(_)
        | ExprKind::SeqGuard(_)
        | ExprKind::SeqAbort(_)
        | ExprKind::SeqAwait(_)
        | ExprKind::Fresh(_)
        | ExprKind::Until(_)
        | ExprKind::Live(_)
        | ExprKind::Await(_)
        | ExprKind::TryWith(_)
        | ExprKind::Catch(_)
        | ExprKind::Module { .. }
        | ExprKind::Use { .. }
        | ExprKind::Ref { .. }
        | ExprKind::Builtin(_)
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => false,
    })
}

fn refuse(e: &Expr) -> Result<()> {
    let dynamic = |x: &Expr| {
        matches!(&x.kind, ExprKind::Module { value, .. }
            if matches!(**value, ModuleKind::Dynamic { .. }))
    };
    if let Some(m) = find_outside_lambdas(e, dynamic) {
        return Err(anyhow!(
            "a dynamic module is not allowed inside an on block: load it outside the \
             block"
        )
        .at(&m));
    }
    if let Some(d) = find_outside_lambdas(e, is_declaration) {
        return Err(anyhow!(
            "a declaration is not allowed inside an on block: write it outside the \
             block or inside a lambda"
        )
        .at(&d));
    }
    match find_outside_lambdas(e, |x| matches!(x.kind, ExprKind::Catch(_))) {
        None => Ok(()),
        Some(c) => Err(anyhow!(
            "catch is not allowed inside an on block: its handler runs when an error \
             is raised, not at the event. Write it around the block, where a `?` in \
             the block raises to it"
        )
        .at(&c)),
    }
}

/// `v` at the fire of `clock`, and nothing where it has no value.
fn at(clock: &str, v: Expr) -> Expr {
    let pos = v.pos;
    ExprKind::BinOp {
        op: BinOp::StrictSample,
        lhs: Arc::new(r#ref(pos, clock)),
        rhs: Arc::new(v),
    }
    .to_expr(pos)
}

/// Whether anything in a place expression fires on the clock: a `Ref` place
/// root is the variable's address (does not fire); an inner `Deref` pointer,
/// array index, or map key fires when its expression does.
fn place_fires(e: &Expr, standing_fns: &AHashSet<ArcStr>) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::ExplicitParens(inner)
        | ExprKind::TupleRef { source: inner, .. }
        | ExprKind::StructRef { source: inner, .. } => place_fires(inner, standing_fns),
        ExprKind::ArrayRef { source, i } => {
            place_fires(source, standing_fns) || fires(i, standing_fns)
        }
        ExprKind::MapRef { source, key } => {
            place_fires(source, standing_fns) || fires(key, standing_fns)
        }
        ExprKind::Ref { .. } => false,
        ExprKind::Deref(inner) => fires(inner, standing_fns),
        _ => fires(e, standing_fns),
    })
}

/// Whether anything in `e` fires by itself: a read of a firing variable,
/// live or not, a nested seq or on block. A call's function is where the call
/// resolves it, a local inline lambda binding and a lambda literal are
/// standing values, and a `&place` fires only if its pointer/index/key does.
fn fires(e: &Expr, standing_fns: &AHashSet<ArcStr>) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => {
            !simple_name(name).is_some_and(|n| standing_fns.contains(n))
        }
        ExprKind::Seq(_) | ExprKind::Live(_) => true,
        ExprKind::Lambda(_) => false,
        ExprKind::ByRef(_, x) if x.place().is_some() => place_fires(x, standing_fns),
        _ => {
            let callee = callee_ref(e);
            let mut found = false;
            e.for_each_child(&mut |c| {
                found = found
                    || (!callee.is_some_and(|k| std::ptr::eq(k, c))
                        && fires(c, standing_fns))
            });
            found
        }
    })
}

/// A call argument that stands beside a firing sibling (never, an inline
/// lambda, or a local inline lambda binding), fired in place only when the
/// call has no firing argument at all.
fn is_standing_arg(e: &Expr, standing_fns: &AHashSet<ArcStr>) -> bool {
    let inner = e.unparen();
    matches!(inner.kind, ExprKind::Never { .. })
        || inline_lambda(inner)
        || matches!(&inner.kind, ExprKind::Ref { name }
            if simple_name(name).is_some_and(|n| standing_fns.contains(n)))
}

/// `e` fired by `clock` where nothing in it fires.
fn root(e: Expr, clock: &mut Clock) -> Expr {
    match fires(&e, &clock.standing_fns)
        || matches!(e.unparen().kind, ExprKind::Never { .. })
    {
        true => e,
        // CR claude for claude: [bug/low] A `?` over a constant is wrapped whole: `on k
        // { cast<i64>("bad")? }` becomes `#onk ~! cast<i64>("bad")?`, whose `?` sits
        // under the sample and raises when the constant fires, once at program start
        // and never at an event. design/on_blocks.md rule 2 says a value that reads no
        // variable is fired by the event, and ``error(`Bad)?`` in the same place does
        // raise at each one. Fix: in `clocked`, fire the operand of a `Qop` and leave
        // the `?` outside the sample. probe:
        // design/review-2026-12-26/repro/x-on-fresh-on-constant-raise-at-start.gx
        // (x-on-fresh-08)
        false => clock.fired(e),
    }
}

/// Map subexpressions of a place without rewriting its `Ref` or outermost
/// `Deref` place root: only inner pointer expressions (`Deref`), array
/// indices (`ArrayRef::i`), and map keys (`MapRef::key`) are mapped.
fn map_place(e: &Expr, f: &mut impl FnMut(&Expr) -> Expr) -> Expr {
    ensure_sufficient(|| {
        let kind = match &e.kind {
            ExprKind::ExplicitParens(inner) => {
                ExprKind::ExplicitParens(Arc::new(map_place(inner, f)))
            }
            ExprKind::ArrayRef { source, i } => ExprKind::ArrayRef {
                source: Arc::new(map_place(source, f)),
                i: Arc::new(f(i)),
            },
            ExprKind::MapRef { source, key } => ExprKind::MapRef {
                source: Arc::new(map_place(source, f)),
                key: Arc::new(f(key)),
            },
            ExprKind::TupleRef { source, field } => ExprKind::TupleRef {
                source: Arc::new(map_place(source, f)),
                field: *field,
            },
            ExprKind::StructRef { source, field } => ExprKind::StructRef {
                source: Arc::new(map_place(source, f)),
                field: field.clone(),
            },
            ExprKind::Ref { .. } => return e.clone(),
            ExprKind::Deref(inner) => ExprKind::Deref(Arc::new(f(inner))),
            _ => return f(e),
        };
        renewed(e, kind)
    })
}

struct Derefs<'a> {
    id: u64,
    direct: &'a AHashMap<ArcStr, ArcStr>,
    sampled: LPooled<AHashSet<ArcStr>>,
    hoisted: LPooled<Vec<(ArcStr, Expr)>>,
    direct_emitted: LPooled<AHashSet<ArcStr>>,
}

/// Whether `e` is a pure, infallible reference expression built solely over
/// sampled `#ons`/`#ond` cells (through parens and struct/tuple projections).
fn hoistable_deref_operand(e: &Expr, sampled: &AHashSet<ArcStr>) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => simple_name(name).is_some_and(|n| sampled.contains(n)),
        ExprKind::ExplicitParens(inner)
        | ExprKind::StructRef { source: inner, .. }
        | ExprKind::TupleRef { source: inner, .. } => {
            hoistable_deref_operand(inner, sampled)
        }
        _ => false,
    })
}

/// `e` with each pure read through a sampled reference hoisted bottom-up to
/// its own `#ond` cell ahead of the body (preserving `ByRef` place roots):
/// the target's value at the event wherever the read stands, in an arm that
/// wakes between two events and in a lambda the block writes.
fn through(e: &Expr, derefs: &mut Derefs) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Live(_) | ExprKind::Seq(_) | ExprKind::Module { .. } => e.clone(),
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let inner = map_place(x, &mut |c| through(c, derefs));
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let inner = through(x, derefs);
            // CR claude for claude: [bug/medium] Only a deref of a sampled cell or a
            // field of one gets a cell at the head of the block. `*loc` over a `let` of
            // the block and `*(refs[0]$)` are sampled where they stand, so the sample
            // ends up inside the lambda's body or the arm and has a value only while
            // the event fires. A callback written by `on ask { let loc = refs[0]$; cb
            // <- |u| u ~ *loc }` gives nothing when it is called later, and so does an
            // arm that a `live` read wakes between events. Rule 1 of
            // design/on_blocks.md says both read the value the last event took; its
            // Lowering section says a read through a reference the block makes is
            // sampled where it stands, which cannot give that. Fix: give `*loc` a cell
            // right after the binding it reads. An operand that can fail (`refs[0]$`)
            // may go no further out than just outside the lambda, in the arm it stands
            // in, or an untaken arm would report its failure (pin
            // `untaken_arm_calls_raises_ops_and_mut_refs_are_not_hoisted`). probe:
            // design/review-2026-12-26/repro/x-on-fresh-on-callback-compound-deref-bottom.gx
            // (x-on-fresh-04)
            if hoistable_deref_operand(&inner, &derefs.sampled) {
                let cell = if let Some(n) = simple_ref_name(inner.unparen())
                    && let Some(target) = derefs.direct.get(&n)
                {
                    if derefs.direct_emitted.insert(target.clone()) {
                        let read = renewed(
                            e,
                            ExprKind::Deref(Arc::new(inner.unparen().clone())),
                        );
                        derefs.hoisted.push((target.clone(), read));
                        derefs.sampled.insert(target.clone());
                    }
                    target.clone()
                } else {
                    let n = derefs.hoisted.len();
                    let cell = ArcStr::from(
                        format_compact!("{TARGET}{}_{n}", derefs.id).as_str(),
                    );
                    let read = renewed(e, ExprKind::Deref(Arc::new(inner)));
                    derefs.hoisted.push((cell.clone(), read));
                    derefs.sampled.insert(cell.clone());
                    cell
                };
                renewed(e, ExprKind::Ref { name: ModPath::from([&*cell]) })
            } else {
                renewed(e, ExprKind::Deref(Arc::new(inner)))
            }
        }
        _ => e.map_children(&mut |c| through(c, derefs)),
    })
}

/// Whether `e` reads any variable outside the lambda-local names in `locals`.
fn expr_reads_outside(e: &Expr, locals: &mut LPooled<Vec<ArcStr>>) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => {
            simple_name(name).is_none_or(|n| !locals.iter().any(|l| l.as_str() == n))
        }
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => false,
        ExprKind::Lambda(lam) => {
            let mark = locals.len();
            let mut outside = false;
            for arg in lam.args.iter() {
                if let Some(d) = arg.kind.default()
                    && expr_reads_outside(d, locals)
                {
                    outside = true;
                    break;
                }
                arg.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            if !outside && let LambdaBody::Expr(body) = &lam.body {
                outside = expr_reads_outside(body, locals);
            }
            locals.truncate(mark);
            outside
        }
        ExprKind::Block { exprs } => {
            let mark = locals.len();
            let mut outside = false;
            for stmt in exprs.iter() {
                match &stmt.kind {
                    ExprKind::Bind(b) if b.kind.is_rec() => {
                        b.pattern.with_names(&mut |n| locals.push(n.clone()));
                        if expr_reads_outside(&b.value, locals) {
                            outside = true;
                            break;
                        }
                    }
                    ExprKind::Bind(b) => {
                        if expr_reads_outside(&b.value, locals) {
                            outside = true;
                            break;
                        }
                        b.pattern.with_names(&mut |n| locals.push(n.clone()));
                    }
                    _ => {
                        if expr_reads_outside(stmt, locals) {
                            outside = true;
                            break;
                        }
                    }
                }
            }
            locals.truncate(mark);
            outside
        }
        ExprKind::Select(sel) => {
            if expr_reads_outside(&sel.arg, locals) {
                return true;
            }
            for (pat, arm) in sel.arms.iter() {
                let mark = locals.len();
                pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                let hit =
                    pat.guard.as_ref().is_some_and(|g| expr_reads_outside(g, locals))
                        || expr_reads_outside(arm, locals);
                locals.truncate(mark);
                if hit {
                    return true;
                }
            }
            false
        }
        ExprKind::Catch(c) => {
            let mark = locals.len();
            locals.push(c.bind.name.clone());
            let mut hit = expr_reads_outside(&c.handler, locals);
            if !hit && let CatchRole::Machine { action, .. } = &c.role {
                hit = expr_reads_outside(action, locals);
            }
            locals.truncate(mark);
            hit
        }
        ExprKind::TryWith(t) => {
            let mark = locals.len();
            let mut hit = false;
            for stmt in t.body.iter() {
                if expr_reads_outside(stmt, locals) {
                    hit = true;
                    break;
                }
                if let ExprKind::Bind(b) = &stmt.kind {
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
            }
            locals.truncate(mark);
            if !hit {
                locals.push(t.bind.name.clone());
                for stmt in t.handler.iter() {
                    if expr_reads_outside(stmt, locals) {
                        hit = true;
                        break;
                    }
                    if let ExprKind::Bind(b) = &stmt.kind {
                        b.pattern.with_names(&mut |n| locals.push(n.clone()));
                    }
                }
                locals.truncate(mark);
            }
            hit
        }
        _ => {
            let mut hit = false;
            e.for_each_child(&mut |c| {
                if !hit && expr_reads_outside(c, locals) {
                    hit = true;
                }
            });
            hit
        }
    })
}

/// Whether `t` may hold a function value (a concrete `Fn`, `Any`, `Abstract`,
/// `Bound::Function`, unresolved alias/constructor application, or an unnamed
/// generated inference cell such as an unannotated function's return type).
/// Named polymorphic type parameters (such as `'b` in `array::map`/`fold`) do
/// not count as holding a function.
fn type_may_hold_fn(t: &Type, env: &Env, seen: &mut AHashSet<TypeDefId>) -> bool {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => match tv.binding() {
            Some(b) => type_may_hold_fn(&b, env, seen),
            None => tv.name.starts_with('_'),
        },
        Type::Rigid(r) => r.generated(),
        Type::Scheme(s) => s.name.starts_with('_'),
        Type::Settled(s) => type_may_hold_fn(&s.typ, env, seen),
        Type::Fn(_)
        | Type::Any
        | Type::Bound(Bound::Function)
        | Type::Abstract { .. } => true,
        Type::Primitive(p) => p.contains(Typ::Abstract),
        Type::Set(ms) => ms.iter().any(|m| type_may_hold_fn(m, env, seen)),
        Type::Ref(_) => match t.lookup_ref_probe(env) {
            Some((id, expanded)) => {
                if !seen.insert(id) {
                    return false;
                }
                let res = type_may_hold_fn(&expanded, env, seen);
                seen.remove(&id);
                res
            }
            None => true,
        },
        Type::App(c, arg) => match Type::app_filled(c, arg) {
            Some(filled) => type_may_hold_fn(&filled, env, seen),
            None => true,
        },
        other => {
            let mut hit = false;
            other.for_each_child(&mut |c| {
                if !hit && type_may_hold_fn(c, env, seen) {
                    hit = true;
                }
            });
            hit
        }
    })
}

/// Inspect `t` as a resolved [`FnType`], expanding `Type::Ref` aliases.
fn with_fn_type<R>(
    t: &Type,
    env: &Env,
    seen: &mut AHashSet<TypeDefId>,
    f: impl FnOnce(&FnType) -> R,
) -> Option<R> {
    ensure_sufficient(|| {
        t.with_deref(|inner| match inner {
            Some(Type::Fn(ft)) => Some(f(ft)),
            Some(Type::Ref(_)) => {
                let (id, expanded) = t.lookup_ref_probe(env)?;
                if !seen.insert(id) {
                    return None;
                }
                let res = with_fn_type(&expanded, env, seen, f);
                seen.remove(&id);
                res
            }
            _ => None,
        })
    })
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CallPos {
    Called,
    Escape,
}

struct CalledWalk<'a> {
    env: &'a Env,
    scope: &'a ModPath,
    locals: LPooled<Vec<(ArcStr, Option<ExprId>)>>,
    escaped: LPooled<AHashSet<ExprId>>,
    called: LPooled<AHashSet<ExprId>>,
}

impl CalledWalk<'_> {
    fn lookup_local(&self, name: &str) -> Option<Option<ExprId>> {
        self.locals.iter().rev().find(|(n, _)| n.as_str() == name).map(|(_, id)| *id)
    }

    // CR claude for claude: [bug/high] The fix for x-on-fresh-03 makes two kinds of
    // `on` block silently wrong that b30e3195f had right. (a) `on open {
    // array::map(fetch(open), |r| *r) }` gives nothing when the reply comes, only at
    // the next `open`: the sample `clock ~! *r` stands inside the callback's slot, and
    // a slot or an arm made after the event has no sample. Rule 1 of
    // design/on_blocks.md says it reads the value the last event took. (b) A callback
    // the callee keeps (`|f| { cb <- f; null }`) or calls on events of its own is
    // treated as called by the block, so the kept one never answers and the other reads
    // old values; D95 1(a) says such a lambda stays live. This looks only at the
    // callee's return type and `&mut` parameters, which don't say whether it calls the
    // callback at once. probe:
    // design/review-2026-12-26/repro/rev1227-32-on-callback-late-rows.gx,
    // rev1227-32-on-callback-kept.gx (rev1227-32)
    /// Whether positional argument `pos_idx` of `func` is positively known to
    /// be a synchronously-called callback slot: `func` is an outer `Ref` whose
    /// `env` signature has a `fn(..)` formal at positional index `pos_idx`, no
    /// `&mut` parameter that could stash a function, and a resolved return type
    /// that cannot hold a function, `Any`, or an abstract value.
    fn callee_sync_callback_arg(&self, func: &Expr, pos_idx: usize) -> bool {
        // CR claude for claude: [bug/medium] x-on-fresh-03 is fixed for some spellings
        // of the call and not others. `array::map` and a function with a written `->
        // i64` put the callback on the block's clock; `Collection::map`, the same
        // function without `-> i64`, a labelled callback and a function called through
        // a struct field do not, and answer again at every change of the cell. So
        // adding a return type changes what the program does. design/on_blocks.md lists
        // most of these but not the trait method. Decide by what the callee does with
        // the callback, together with (rev1227-32). probe:
        // design/review-2026-12-26/repro/rev1227-33-on-callee-forms.gx (rev1227-33)
        let ExprKind::Ref { name } = &func.unparen().kind else { return false };
        if simple_name(name).is_some_and(|n| self.lookup_local(n).is_some()) {
            return false;
        }
        let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) else {
            return false;
        };
        let mut seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
        with_fn_type(&bind.typ, self.env, &mut seen, |ft| {
            let Some(formal) = ft.args.iter().filter(|a| a.is_positional()).nth(pos_idx)
            else {
                return false;
            };
            let mut arg_seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
            if with_fn_type(&formal.typ, self.env, &mut arg_seen, |_| ()).is_none() {
                return false;
            }
            let mut ret_seen: LPooled<AHashSet<TypeDefId>> = LPooled::take();
            if type_may_hold_fn(&ft.rtype, self.env, &mut ret_seen) {
                return false;
            }
            !ft.args.iter().any(|a| {
                a.typ.with_deref(|t| {
                    matches!(
                        t,
                        Some(Type::ByRef(Mutability::Mut, inner))
                            if type_may_hold_fn(inner, self.env, &mut ret_seen)
                    )
                })
            })
        })
        .unwrap_or(false)
    }

    fn mark_refs_escaped(&mut self, e: &Expr) {
        ensure_sufficient(|| match &e.kind {
            ExprKind::Ref { name } => {
                if let Some(n) = simple_name(name)
                    && let Some(Some(id)) = self.lookup_local(n)
                {
                    self.escaped.insert(id);
                }
            }
            ExprKind::Module { .. } => (),
            ExprKind::Lambda(lam) => {
                let mark = self.locals.len();
                for arg in lam.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        self.mark_refs_escaped(d);
                    }
                    arg.pattern.with_names(&mut |n| self.locals.push((n.clone(), None)));
                }
                if let LambdaBody::Expr(b) = &lam.body {
                    self.mark_refs_escaped(b);
                }
                self.locals.truncate(mark);
            }
            ExprKind::Block { exprs } => {
                let mark = self.locals.len();
                for stmt in exprs.iter() {
                    match &stmt.kind {
                        ExprKind::Bind(b) if b.kind.is_rec() => {
                            b.pattern
                                .with_names(&mut |n| self.locals.push((n.clone(), None)));
                            self.mark_refs_escaped(&b.value);
                        }
                        ExprKind::Bind(b) => {
                            self.mark_refs_escaped(&b.value);
                            b.pattern
                                .with_names(&mut |n| self.locals.push((n.clone(), None)));
                        }
                        _ => self.mark_refs_escaped(stmt),
                    }
                }
                self.locals.truncate(mark);
            }
            ExprKind::Select(sel) => {
                self.mark_refs_escaped(&sel.arg);
                for (pat, arm) in sel.arms.iter() {
                    let mark = self.locals.len();
                    pat.structure_predicate
                        .with_names(&mut |n| self.locals.push((n.clone(), None)));
                    if let Some(g) = &pat.guard {
                        self.mark_refs_escaped(g);
                    }
                    self.mark_refs_escaped(arm);
                    self.locals.truncate(mark);
                }
            }
            ExprKind::Catch(c) => {
                let mark = self.locals.len();
                self.locals.push((c.bind.name.clone(), None));
                self.mark_refs_escaped(&c.handler);
                if let CatchRole::Machine { action, .. } = &c.role {
                    self.mark_refs_escaped(action);
                }
                self.locals.truncate(mark);
            }
            ExprKind::TryWith(t) => {
                let mark = self.locals.len();
                for stmt in t.body.iter() {
                    match &stmt.kind {
                        ExprKind::Bind(b) => {
                            self.mark_refs_escaped(&b.value);
                            b.pattern
                                .with_names(&mut |n| self.locals.push((n.clone(), None)));
                        }
                        _ => self.mark_refs_escaped(stmt),
                    }
                }
                self.locals.truncate(mark);
                self.locals.push((t.bind.name.clone(), None));
                for stmt in t.handler.iter() {
                    match &stmt.kind {
                        ExprKind::Bind(b) => {
                            self.mark_refs_escaped(&b.value);
                            b.pattern
                                .with_names(&mut |n| self.locals.push((n.clone(), None)));
                        }
                        _ => self.mark_refs_escaped(stmt),
                    }
                }
                self.locals.truncate(mark);
            }
            ExprKind::Seq(sq) => {
                if let Some(t) = &sq.trigger {
                    self.mark_refs_escaped(t.expr());
                }
                let mark = self.locals.len();
                if let Some(SeqTrigger::Bind(b)) = &sq.trigger {
                    b.pattern.with_names(&mut |n| self.locals.push((n.clone(), None)));
                }
                if let Some(a) = &sq.abort {
                    self.mark_refs_escaped(a);
                }
                if let Some(f) = sq.kind.flush() {
                    self.mark_refs_escaped(f);
                }
                for stmt in sq.body.iter() {
                    match &stmt.kind {
                        ExprKind::Bind(b) => {
                            self.mark_refs_escaped(&b.value);
                            b.pattern
                                .with_names(&mut |n| self.locals.push((n.clone(), None)));
                        }
                        _ => self.mark_refs_escaped(stmt),
                    }
                }
                self.locals.truncate(mark);
            }
            _ => e.for_each_child(&mut |c| self.mark_refs_escaped(c)),
        })
    }

    fn walk_lambda_body(&mut self, lam_expr: &Expr) {
        let ExprKind::Lambda(lam) = &lam_expr.kind else { return };
        let mark = self.locals.len();
        for arg in lam.args.iter() {
            if let Some(d) = arg.kind.default() {
                self.walk_expr(d, CallPos::Escape);
            }
            arg.pattern.with_names(&mut |n| self.locals.push((n.clone(), None)));
        }
        if let LambdaBody::Expr(b) = &lam.body {
            self.walk_expr(b, CallPos::Escape);
        }
        self.locals.truncate(mark);
    }

    fn walk_stmts(&mut self, stmts: &[Expr], block_pos: CallPos) {
        let mark = self.locals.len();
        let last = stmts.len().saturating_sub(1);
        for (i, stmt) in stmts.iter().enumerate() {
            match &stmt.kind {
                ExprKind::Bind(b)
                    if !b.kind.is_mut()
                        && b.pattern.single_bind().is_some()
                        && matches!(b.value.unparen().kind, ExprKind::Lambda(_)) =>
                {
                    let name = b.pattern.single_bind().unwrap();
                    let lam = b.value.unparen();
                    if b.kind.is_rec() {
                        self.locals.push((name.clone(), Some(lam.id)));
                    }
                    if self.escaped.contains(&lam.id) {
                        self.mark_refs_escaped(lam);
                    } else {
                        self.walk_lambda_body(lam);
                    }
                    if !b.kind.is_rec() {
                        self.locals.push((name.clone(), Some(lam.id)));
                    }
                }
                ExprKind::Bind(b) if b.kind.is_rec() => {
                    b.pattern.with_names(&mut |n| self.locals.push((n.clone(), None)));
                    self.walk_expr(&b.value, CallPos::Escape);
                }
                ExprKind::Bind(b) => {
                    self.walk_expr(&b.value, CallPos::Escape);
                    b.pattern.with_names(&mut |n| self.locals.push((n.clone(), None)));
                }
                ExprKind::Connect { value, .. } => {
                    self.walk_expr(value, CallPos::Escape);
                }
                _ => {
                    let pos = if i == last { block_pos } else { CallPos::Escape };
                    self.walk_expr(stmt, pos);
                }
            }
        }
        self.locals.truncate(mark);
    }

    fn walk_expr(&mut self, e: &Expr, pos: CallPos) {
        ensure_sufficient(|| match &e.kind {
            ExprKind::ExplicitParens(inner) => self.walk_expr(inner, pos),
            ExprKind::Ref { name } => {
                if let Some(n) = simple_name(name)
                    && let Some(Some(id)) = self.lookup_local(n)
                {
                    match pos {
                        CallPos::Called => {
                            self.called.insert(id);
                        }
                        CallPos::Escape => {
                            self.escaped.insert(id);
                        }
                    }
                }
            }
            ExprKind::Lambda(_) => match pos {
                CallPos::Called => {
                    self.called.insert(e.id);
                    self.walk_lambda_body(e);
                }
                CallPos::Escape => self.mark_refs_escaped(e),
            },
            ExprKind::Apply(a) => {
                self.walk_expr(&a.function, CallPos::Called);
                let mut pos_idx = 0usize;
                for (label, arg) in a.args.iter() {
                    let arg_pos = if label.is_none() {
                        let idx = pos_idx;
                        pos_idx += 1;
                        if self.callee_sync_callback_arg(&a.function, idx) {
                            CallPos::Called
                        } else {
                            CallPos::Escape
                        }
                    } else {
                        CallPos::Escape
                    };
                    self.walk_expr(arg, arg_pos);
                }
            }
            ExprKind::Block { exprs } => self.walk_stmts(exprs, pos),
            ExprKind::Select(sel) => {
                self.walk_expr(&sel.arg, CallPos::Escape);
                for (pat, arm) in sel.arms.iter() {
                    let mark = self.locals.len();
                    pat.structure_predicate
                        .with_names(&mut |n| self.locals.push((n.clone(), None)));
                    if let Some(g) = &pat.guard {
                        self.walk_expr(g, CallPos::Escape);
                    }
                    self.walk_expr(arm, pos);
                    self.locals.truncate(mark);
                }
            }
            ExprKind::Catch(c) => {
                let mark = self.locals.len();
                self.locals.push((c.bind.name.clone(), None));
                self.walk_expr(&c.handler, CallPos::Escape);
                if let CatchRole::Machine { action, .. } = &c.role {
                    self.walk_expr(action, CallPos::Escape);
                }
                self.locals.truncate(mark);
            }
            ExprKind::TryWith(t) => {
                self.walk_stmts(&t.body, pos);
                let mark = self.locals.len();
                self.locals.push((t.bind.name.clone(), None));
                self.walk_stmts(&t.handler, pos);
                self.locals.truncate(mark);
            }
            ExprKind::Seq(_) | ExprKind::Live(_) => self.mark_refs_escaped(e),
            ExprKind::Module { .. } => (),
            _ => e.for_each_child(&mut |c| self.walk_expr(c, CallPos::Escape)),
        })
    }
}

/// The `ExprId`s of lambdas inside `body` that are called synchronously in
/// the `on` block and never escape (directly invoked, passed positionally to a
/// `fn(..)` formal of a known `env` function whose resolved return type and
/// `&mut` parameters cannot hold a function or abstract value, or bound to a
/// local `let` used only in those positions).
fn called_lambdas(
    body: &[Expr],
    env: &Env,
    scope: &ModPath,
) -> LPooled<AHashSet<ExprId>> {
    let mut cx = CalledWalk {
        env,
        scope,
        locals: LPooled::take(),
        escaped: LPooled::take(),
        called: LPooled::take(),
    };
    loop {
        let prev = cx.escaped.len();
        cx.called.clear();
        cx.locals.clear();
        cx.walk_stmts(body, CallPos::Escape);
        if cx.escaped.len() == prev {
            break;
        }
    }
    cx.called.retain(|id| !cx.escaped.contains(id));
    cx.called
}

fn clocked_derefs_stmts(
    exprs: &[Expr],
    clock: &str,
    called: &AHashSet<ExprId>,
    clock_all: bool,
    locals: &mut LPooled<Vec<ArcStr>>,
) -> Arc<[Expr]> {
    let mark = locals.len();
    let out: Arc<[Expr]> = exprs
        .iter()
        .map(|stmt| match &stmt.kind {
            ExprKind::Bind(b) if b.kind.is_rec() => {
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                let value = clocked_derefs(&b.value, clock, called, clock_all, locals);
                renewed(
                    stmt,
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() })),
                )
            }
            ExprKind::Bind(b) => {
                let value = clocked_derefs(&b.value, clock, called, clock_all, locals);
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                renewed(
                    stmt,
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() })),
                )
            }
            _ => clocked_derefs(stmt, clock, called, clock_all, locals),
        })
        .collect();
    locals.truncate(mark);
    out
}

/// Clock every remaining non-live `Deref` inside a lambda written in an `on`
/// block: every deref (including parameters and local aliases) when the lambda
/// is called synchronously inside the block (`clock_all`), and only derefs of
/// captured references when the lambda escapes.
fn clocked_derefs(
    e: &Expr,
    clock: &str,
    called: &AHashSet<ExprId>,
    clock_all: bool,
    locals: &mut LPooled<Vec<ArcStr>>,
) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::Lambda(lam) => {
            let inner_all = called.contains(&e.id);
            let mark = locals.len();
            let args: Arc<[Arg]> = lam
                .args
                .iter()
                .map(|arg| {
                    let kind = match &arg.kind {
                        ArgKind::Defaulted(d) => ArgKind::Defaulted(clocked_derefs(
                            d, clock, called, inner_all, locals,
                        )),
                        other => other.clone(),
                    };
                    arg.pattern.with_names(&mut |n| locals.push(n.clone()));
                    Arg { kind, ..arg.clone() }
                })
                .collect();
            let body = match &lam.body {
                LambdaBody::Expr(b) => {
                    LambdaBody::Expr(clocked_derefs(b, clock, called, inner_all, locals))
                }
                other => other.clone(),
            };
            locals.truncate(mark);
            renewed(
                e,
                ExprKind::Lambda(Arc::new(LambdaExpr { args, body, ..(**lam).clone() })),
            )
        }
        ExprKind::Block { exprs } => {
            let exprs = clocked_derefs_stmts(exprs, clock, called, clock_all, locals);
            renewed(e, ExprKind::Block { exprs })
        }
        ExprKind::Select(sel) => {
            let arg =
                Arc::new(clocked_derefs(&sel.arg, clock, called, clock_all, locals));
            let arms: Arc<[(Pattern, Expr)]> = sel
                .arms
                .iter()
                .map(|(pat, arm)| {
                    let mark = locals.len();
                    pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                    let guard = pat
                        .guard
                        .as_ref()
                        .map(|g| clocked_derefs(g, clock, called, clock_all, locals));
                    let arm = clocked_derefs(arm, clock, called, clock_all, locals);
                    locals.truncate(mark);
                    (Pattern { guard, ..pat.clone() }, arm)
                })
                .collect();
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        ExprKind::Catch(c) => {
            let mark = locals.len();
            locals.push(c.bind.name.clone());
            let handler =
                Arc::new(clocked_derefs(&c.handler, clock, called, clock_all, locals));
            let role = match &c.role {
                CatchRole::Machine { action, manual, pc, clock: c_clk } => {
                    CatchRole::Machine {
                        action: Arc::new(clocked_derefs(
                            action, clock, called, clock_all, locals,
                        )),
                        manual: manual.clone(),
                        pc: pc.clone(),
                        clock: c_clk.clone(),
                    }
                }
                other => other.clone(),
            };
            locals.truncate(mark);
            renewed(
                e,
                ExprKind::Catch(Arc::new(CatchExpr { handler, role, ..(**c).clone() })),
            )
        }
        ExprKind::TryWith(t) => {
            let body = clocked_derefs_stmts(&t.body, clock, called, clock_all, locals);
            let mark = locals.len();
            locals.push(t.bind.name.clone());
            let handler =
                clocked_derefs_stmts(&t.handler, clock, called, clock_all, locals);
            locals.truncate(mark);
            renewed(
                e,
                ExprKind::TryWith(Arc::new(TryWithExpr {
                    body,
                    handler,
                    ..(**t).clone()
                })),
            )
        }
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let inner = map_place(x, &mut |c| {
                clocked_derefs(c, clock, called, clock_all, locals)
            });
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let reads_captured = clock_all || expr_reads_outside(x, locals);
            let read = renewed(
                e,
                ExprKind::Deref(Arc::new(clocked_derefs(
                    x, clock, called, clock_all, locals,
                ))),
            );
            if reads_captured { at(clock, read) } else { read }
        }
        _ => e.map_children(&mut |c| clocked_derefs(c, clock, called, clock_all, locals)),
    })
}

/// `e` with what reads no variable fired by `clock` ([`Clock::fired`]):
/// each argument of a call that reads none, so every argument a call
/// takes is the event's, whichever the callee is driven by, and the value
/// of a connect, a `let`, a select's scrutinee and a block that nothing
/// fires. A function an argument is stands, and is fired only where the
/// call has nothing else to be issued by. A read through a reference the
/// block made follows its target, so it is taken at the event. A lambda
/// literal's body clocks only its non-live derefs; a nested seq and what
/// a `live` reads are their own.
fn clocked(e: &Expr, clock: &mut Clock) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_) => {
            let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
            let clock_all = clock.called_lambdas.contains(&e.id);
            clocked_derefs(e, clock.name, &clock.called_lambdas, clock_all, &mut locals)
        }
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let inner = map_place(x, &mut |c| clocked(c, clock));
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let read = renewed(e, ExprKind::Deref(Arc::new(clocked(x, clock))));
            at(clock.name, read)
        }
        ExprKind::Apply(a) => {
            let function = match callee_ref(e) {
                Some(f) => f.clone(),
                None => clocked(&a.function, clock),
            };
            let mut args: LPooled<Vec<(Option<ArcStr>, Expr)>> = a
                .args
                .iter()
                .map(|(label, arg)| (label.clone(), clocked(arg, clock)))
                .collect();
            let mut issued = false;
            for (_, arg) in args.iter_mut() {
                if !fires(arg, &clock.standing_fns)
                    && !is_standing_arg(arg, &clock.standing_fns)
                {
                    *arg = clock.fired(arg.clone())
                }
                issued |= fires(arg, &clock.standing_fns)
            }
            if !issued {
                for (_, arg) in args.iter_mut() {
                    if !matches!(arg.unparen().kind, ExprKind::Never { .. }) {
                        *arg = at(clock.name, arg.clone())
                    }
                }
            }
            let call = ApplyExpr {
                function: Arc::new(function),
                args: Arc::from_iter(args.drain(..)),
            };
            renewed(e, ExprKind::Apply(call))
        }
        ExprKind::Bind(b) => {
            let value = clocked(&b.value, clock);
            let value = match b.pattern.single_bind() {
                Some(n) if inline_lambda(&b.value) => {
                    clock.standing_fns.insert(n.clone());
                    value
                }
                _ => {
                    let value = root(value, clock);
                    b.pattern.with_names(&mut |n| {
                        clock.standing_fns.remove(n);
                    });
                    value
                }
            };
            let bind = BindExpr { value, ..(**b).clone() };
            renewed(e, ExprKind::Bind(Arc::new(bind)))
        }
        ExprKind::Connect { name, at: written, value, kind } => {
            let value = clocked(value, clock);
            let value = Arc::new(root(value, clock));
            let kind = ExprKind::Connect {
                name: name.clone(),
                at: *written,
                value,
                kind: *kind,
            };
            renewed(e, kind)
        }
        ExprKind::Select(s) => {
            let arg = clocked(&s.arg, clock);
            let arg = Arc::new(root(arg, clock));
            let arms = Arc::from_iter(s.arms.iter().map(|(p, body)| {
                let saved = clock.standing_fns.clone();
                p.structure_predicate.with_names(&mut |n| {
                    clock.standing_fns.remove(n);
                });
                let mut p = p.clone();
                p.guard = p.guard.as_ref().map(|g| clocked(g, clock));
                let body = clocked(body, clock);
                clock.standing_fns = saved;
                (p, body)
            }));
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        ExprKind::Block { exprs } => {
            let exprs = clocked_stmts(exprs, clock);
            renewed(e, ExprKind::Block { exprs })
        }
        ExprKind::Any { args } => {
            let args = Arc::from_iter(args.iter().map(|a| {
                let a = clocked(a, clock);
                root(a, clock)
            }));
            renewed(e, ExprKind::Any { args })
        }
        // CR claude for claude: [bug/medium] A `?` falls here, so its operand is
        // rewritten (a constant becomes `#onc..`, a borrow or a deref `#onk.. ~! ..`)
        // while `ExprKind::Qop::written` stays `None`, and `null_error` prints the
        // lowered operand into the error the program catches: `on go { f(1)? }` raises
        // `NullError("f(#onc4611686018427397940_0)")` where `seq go`, `seqq go` and
        // `fresh go` raise `NullError("f(1)")`. The id comes from a process-wide
        // counter, so the string also changes when the run starts from a warm
        // registration image. `clocked_derefs` has the same hole for a lambda in the
        // block: with `let r = &v` in the block, `|q: i64| (*r)?` prints `(#onk.. ~!
        // *r)`. Give both a `Qop` arm that records the original operand in `written`
        // when the rewrite changed it and keeps one already recorded, as the `Qop` arm
        // in `seq/rewrite.rs` does, with that rule in one helper the three share, and
        // pin the text for `on` beside `seq_null_error_names_the_operand`. probe:
        // design/review-2026-12-26/repro/t-expr-on-null-error-lowered.gx (t-expr-01)
        _ => e.map_children(&mut |c| clocked(c, clock)),
    })
}

/// The statements of one block, the last of which is its value.
fn clocked_stmts(stmts: &[Expr], clock: &mut Clock) -> Arc<[Expr]> {
    let saved = clock.standing_fns.clone();
    let last = stmts.len().saturating_sub(1);
    let out = Arc::from_iter(stmts.iter().enumerate().map(|(i, x)| {
        let x = clocked(x, clock);
        let value = !matches!(
            x.kind,
            ExprKind::Bind(_)
                | ExprKind::Connect { .. }
                | ExprKind::NoOp
                | ExprKind::Use { .. }
                | ExprKind::TypeDef(_)
        );
        match i == last && value {
            true => root(x, clock),
            false => x,
        }
    }));
    clock.standing_fns = saved;
    out
}

/// Every name a `let` or a select arm of `body` binds outside lambdas.
fn bound_in(body: &[Expr]) -> LPooled<AHashSet<ArcStr>> {
    let mut bound: LPooled<AHashSet<ArcStr>> = LPooled::take();
    for stmt in body {
        fold_outside_lambdas(stmt, (), &mut |(), x| {
            let mut bind = |n: &ArcStr| {
                bound.insert(n.clone());
            };
            match &x.kind {
                ExprKind::Bind(b) => b.pattern.with_names(&mut bind),
                ExprKind::Select(s) => {
                    for (p, _) in s.arms.iter() {
                        p.structure_predicate.with_names(&mut bind)
                    }
                }
                _ => (),
            }
        })
    }
    bound
}

/// Every name `e` reads as a variable or writes through, by its key.
fn names_read(e: &Expr, out: &mut AHashSet<ArcStr>) {
    e.fold((), &mut |(), x| {
        if let ExprKind::Ref { name }
        | ExprKind::Connect { name, kind: ConnectKind::Deref, .. } = &x.kind
        {
            out.insert(ArcStr::from(ref_key(name)));
        }
    })
}

pub(super) fn desugar(seq: &Parts, env: &Env, scope: &ModPath) -> Result<Expr> {
    let pos = seq.spec.pos;
    let Some(trigger) = seq.trigger else { bail!("BUG: an on block with no event") };
    if let SeqTrigger::Bind(b) = trigger {
        refuse_rec(seq.spec, b)?
    }
    seq.body.iter().try_for_each(refuse)?;
    let id = seq.spec.id.inner();
    let clock = ArcStr::from(format_compact!("{CLOCK}{id}").as_str());
    // `on let` binds its own names locally; a bare trigger variable is sampled
    // like every other captured variable so its value stands between events.
    let mut own: LPooled<AHashSet<ArcStr>> = LPooled::take();
    if let SeqTrigger::Bind(b) = trigger {
        b.pattern.with_names(&mut |n| {
            own.insert(n.clone());
        });
    }
    let mut vars: LPooled<IndexMap<ArcStr, Expr>> = LPooled::take();
    for stmt in seq.body.iter() {
        captured(stmt, false, &mut |r| {
            let (name, at_pos) = match &r.kind {
                ExprKind::Ref { name } => (name, r.pos),
                ExprKind::Connect { name, at, kind: ConnectKind::Deref, .. } => {
                    (name, at.get().unwrap_or(r.pos))
                }
                _ => return,
            };
            let key = ref_key(name);
            // CR claude for claude: [perf/medium] This samples a function passed by
            // name along with the values, so in `on k { o <- array::map(xs, f) }` the
            // callback is a run-time value: the loop does not fuse, and `#[native]` on
            // it is refused. Measured over 20000 elements, an event costs about 10
            // times what it does with `|x| f(x)`. The same line fuses in a plain
            // expression, in a seq and in a seqq, whose lowerings leave function names
            // out, and design/on_blocks.md rule 2 says a function that is an argument
            // stands as written. Leave out a name bound to a function definition (a
            // `let` of a lambda or an alias of one, a `val`), and count it as standing
            // in `fires` and `is_standing_arg`, so a call whose only argument is a
            // function is still issued by the event. Do not reuse the seq's
            // `is_function`, which goes by type: a name whose function changes (`let g
            // = select b { true => f1, false => f2 }`, a `let mut`) must stay sampled,
            // or `on k { o <- array::map(xs, g) }` writes `o` when `g` changes, between
            // two events. Pin both. probe:
            // design/review-2026-12-26/repro/t-seq-on-named-callback.sh (t-seq-03)
            let outer = !own.contains(key)
                && !vars.contains_key(key)
                && matches!(env.lookup_bind(scope, name), Ok(Some(_)));
            if outer {
                let mut read = r.clone();
                read.pos = at_pos;
                read.kind = ExprKind::Ref { name: name.clone() };
                vars.insert(ArcStr::from(key), read);
            }
        })
    }
    let mut map: LPooled<Names> = LPooled::take();
    let mut samples: LPooled<Vec<(ArcStr, Expr)>> = LPooled::take();
    let mut targets: LPooled<AHashMap<ArcStr, ArcStr>> = LPooled::take();
    for (i, (key, read)) in vars.drain(..).enumerate() {
        let cell = written_cell(&format_compact!("{SAMPLE}{id}_{i}"), &key);
        let target = written_cell(&format_compact!("{TARGET}{id}_{i}"), &key);
        targets.insert(cell.clone(), target);
        map.insert(key, Redirect::Entry(cell.clone(), EntryBase::Source));
        samples.push((cell, read))
    }
    let body = rewrite_stmts(seq.body, &map, Rewrite::Bindings, Resolve { env, scope });
    let mut derefs = Derefs {
        id,
        direct: &targets,
        sampled: samples.iter().map(|(c, _)| c.clone()).collect(),
        hoisted: LPooled::take(),
        direct_emitted: LPooled::take(),
    };
    let body: LPooled<Vec<Expr>> = body.iter().map(|x| through(x, &mut derefs)).collect();
    let bound = bound_in(seq.body);
    let called_lambdas = called_lambdas(&body, env, scope);
    let mut fired = Clock {
        name: &clock,
        id,
        fired: Vec::new(),
        bound: &bound,
        standing_fns: LPooled::take(),
        called_lambdas,
    };
    let body = clocked_stmts(&body, &mut fired);
    let body: LPooled<Vec<Expr>> = body.iter().map(strip_live).collect();
    for (_, c) in fired.fired.iter_mut() {
        *c = strip_live(c);
    }
    // a name every read of which the block shadows takes no sample
    let mut used: LPooled<AHashSet<ArcStr>> = LPooled::take();
    body.iter().for_each(|x| names_read(x, &mut used));
    fired.fired.iter().for_each(|(_, c)| names_read(c, &mut used));
    for (cell, read) in derefs.hoisted.iter().rev() {
        if used.contains(cell) {
            names_read(read, &mut used);
        }
    }
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    out.push(let_bind(pos, &clock, None, trigger.expr().clone()));
    if let SeqTrigger::Bind(b) = trigger {
        out.push(let_pat(
            pos,
            b.kind,
            b.pattern.clone(),
            b.typ.clone(),
            at(&clock, r#ref(pos, &clock)),
        ))
    }
    for (cell, read) in samples.drain(..) {
        if used.contains(&cell) {
            let pos = read.pos;
            out.push(let_bind(pos, &cell, None, at(&clock, read)));
        }
    }
    for (cell, read) in derefs.hoisted.drain(..) {
        if used.contains(&cell) {
            let pos = read.pos;
            out.push(let_bind(pos, &cell, None, at(&clock, read)));
        }
    }
    for (cell, constant) in fired.fired.drain(..) {
        let pos = constant.pos;
        out.push(let_bind(pos, &cell, None, at(&clock, constant)))
    }
    out.extend(body.iter().cloned());
    Ok(block(pos, out.drain(..)))
}

#[cfg(test)]
#[path = "on_test.rs"]
mod test;
