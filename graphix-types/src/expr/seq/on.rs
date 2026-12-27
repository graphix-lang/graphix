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
    rewrite::{Names, Redirect, Resolve, Rewrite, rewrite_stmts},
    simple_name, simple_ref_name, strip_live, trigger_aliases, written_cell,
};
use crate::{
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, At, BinOp, BindExpr, CatchExpr, CatchRole, ConnectKind,
        Expr, ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, Pattern, SelectExpr,
        SeqTrigger, TryWithExpr,
    },
    stack::ensure_sufficient,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use indexmap::IndexMap;
use netidx_value::Value;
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

fn clocked_derefs_stmts(
    exprs: &[Expr],
    clock: &str,
    locals: &mut LPooled<Vec<ArcStr>>,
) -> Arc<[Expr]> {
    let mark = locals.len();
    let out: Arc<[Expr]> = exprs
        .iter()
        .map(|stmt| match &stmt.kind {
            ExprKind::Bind(b) if b.kind.is_rec() => {
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                let value = clocked_derefs(&b.value, clock, locals);
                renewed(
                    stmt,
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() })),
                )
            }
            ExprKind::Bind(b) => {
                let value = clocked_derefs(&b.value, clock, locals);
                b.pattern.with_names(&mut |n| locals.push(n.clone()));
                renewed(
                    stmt,
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() })),
                )
            }
            _ => clocked_derefs(stmt, clock, locals),
        })
        .collect();
    locals.truncate(mark);
    out
}

/// Clock every remaining non-live `Deref` of a captured reference inside a
/// lambda written in an `on` block, leaving derefs of lambda parameters and
/// lambda-local references unclocked so `&T` params and off-clock lambdas
/// work as written.
fn clocked_derefs(e: &Expr, clock: &str, locals: &mut LPooled<Vec<ArcStr>>) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::Lambda(lam) => {
            let mark = locals.len();
            let args: Arc<[Arg]> = lam
                .args
                .iter()
                .map(|arg| {
                    let kind = match &arg.kind {
                        ArgKind::Defaulted(d) => {
                            ArgKind::Defaulted(clocked_derefs(d, clock, locals))
                        }
                        other => other.clone(),
                    };
                    arg.pattern.with_names(&mut |n| locals.push(n.clone()));
                    Arg { kind, ..arg.clone() }
                })
                .collect();
            let body = match &lam.body {
                LambdaBody::Expr(b) => LambdaBody::Expr(clocked_derefs(b, clock, locals)),
                other => other.clone(),
            };
            locals.truncate(mark);
            renewed(
                e,
                ExprKind::Lambda(Arc::new(LambdaExpr { args, body, ..(**lam).clone() })),
            )
        }
        ExprKind::Block { exprs } => {
            let exprs = clocked_derefs_stmts(exprs, clock, locals);
            renewed(e, ExprKind::Block { exprs })
        }
        ExprKind::Select(sel) => {
            let arg = Arc::new(clocked_derefs(&sel.arg, clock, locals));
            let arms: Arc<[(Pattern, Expr)]> = sel
                .arms
                .iter()
                .map(|(pat, arm)| {
                    let mark = locals.len();
                    pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                    let guard =
                        pat.guard.as_ref().map(|g| clocked_derefs(g, clock, locals));
                    let arm = clocked_derefs(arm, clock, locals);
                    locals.truncate(mark);
                    (Pattern { guard, ..pat.clone() }, arm)
                })
                .collect();
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        ExprKind::Catch(c) => {
            let mark = locals.len();
            locals.push(c.bind.name.clone());
            let handler = Arc::new(clocked_derefs(&c.handler, clock, locals));
            let role = match &c.role {
                CatchRole::Machine { action, manual, pc, clock: c_clk } => {
                    CatchRole::Machine {
                        action: Arc::new(clocked_derefs(action, clock, locals)),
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
            let body = clocked_derefs_stmts(&t.body, clock, locals);
            let mark = locals.len();
            locals.push(t.bind.name.clone());
            let handler = clocked_derefs_stmts(&t.handler, clock, locals);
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
            let inner = map_place(x, &mut |c| clocked_derefs(c, clock, locals));
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let reads_captured = expr_reads_outside(x, locals);
            let read =
                renewed(e, ExprKind::Deref(Arc::new(clocked_derefs(x, clock, locals))));
            // CR claude for eric: [bug/high] A deref of a lambda's parameter is left
            // live even when the lambda runs inside the block, so the block acts when
            // its event did not fire. `on save { saved <- array::map(fields, |f| *f) }`
            // over an array of references writes `saved` again at every later change of
            // a field; the same read without the lambda writes once.
            // design/on_blocks.md says a read through a reference is taken at the event
            // and that nothing in the block moves between two events. Either clock
            // these reads in a lambda the block itself calls (an inline callback, a
            // local function) and keep them live only in one that leaves the block, or
            // rule them live and say so in the doc and the book. probe:
            // design/review-2026-12-26/repro/x-on-fresh-on-lambda-param-deref-live.gx
            // Also reported as (x-rerun-4-01) with x-rerun-4-on-lambda-ref-live.gx. The
            // choice is D95 in cr-discuss.md. (x-on-fresh-03)
            if reads_captured { at(clock, read) } else { read }
        }
        _ => e.map_children(&mut |c| clocked_derefs(c, clock, locals)),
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
            clocked_derefs(e, clock.name, &mut locals)
        }
        // CR claude for eric: [risk/medium] A `seq { .. }` with no trigger inside an
        // `on` block, or one with a constant trigger (`seq 1 { .. }`), runs once when
        // the program starts, before any event, and never at an event: `on click { seq
        // { save(); toast <- "saved" } }` saves at startup and ignores every click.
        // This follows design/seq_blocks.md (a triggerless seq runs in the birth that
        // reaches it) and design/on_blocks.md (a nested seq's trigger is its own), but
        // the block's rule 2 says what reads no variable acts once an event, so a
        // reader expects a run at each click. The check warns of the same seq in a
        // select arm and in a collection callback (`warn_triggerless_seq`) and says
        // nothing here. Proposed: warn or refuse here too and say to write `seq click {
        // .. }`, or clock a triggerless seq by the block's event; state the choice in
        // design/on_blocks.md. probe:
        // design/review-2026-12-26/repro/x-on-fresh-triggerless-seq-in-on.gx The choice
        // is D95 in cr-discuss.md. (x-on-fresh-06)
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
    // the event the block is clocked by (and its aliases) is no sample
    let mut own: LPooled<AHashSet<ArcStr>> = LPooled::take();
    match trigger {
        SeqTrigger::Bind(b) => b.pattern.with_names(&mut |n| {
            own.insert(n.clone());
        }),
        SeqTrigger::Expr(e) => {
            if let ExprKind::Ref { name } = &e.unparen().kind {
                own.insert(ArcStr::from(ref_key(name)));
                own.extend(trigger_aliases(seq, env, scope));
            }
        }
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
        map.insert(key, Redirect::Entry(cell.clone()));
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
    let mut fired = Clock {
        name: &clock,
        id,
        fired: Vec::new(),
        bound: &bound,
        standing_fns: LPooled::take(),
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
    // CR claude for eric: [bug/medium] The block's samples stand until the next event,
    // but the event's own value is the live expression, so the two disagree between
    // events. `on let r = row { "row [r]" }` goes bottom as soon as `row` does, where a
    // block that reads any other variable stands and `fresh let` holds its event. A
    // callback `on let r = row { cb <- |u| u ~ r }` gives nothing when called between
    // events and is paid later with the next event's value. After an arm sleeps through
    // an event, `on let r = last { (r, step) }` wakes to (6, 3), a pair no event had.
    // design/on_blocks.md says the event "is read as it fires" and is not sampled; it
    // also says a woken arm and a lambda read the value the last event took, and the
    // book says a read of the event is the value that fired. Proposed: hold the event's
    // value in a cell taken at the event like the other samples, read by the pattern
    // and by the event's name, keep `#onk` as the trigger only, and correct the doc.
    // probe: design/review-2026-12-26/repro/x-on-fresh-on-event-value-not-latched.gx
    // The choice is D95 in cr-discuss.md. (x-on-fresh-05)
    out.push(let_bind(pos, &clock, None, trigger.expr().clone()));
    if let SeqTrigger::Bind(b) = trigger {
        out.push(let_pat(
            pos,
            b.kind,
            b.pattern.clone(),
            b.typ.clone(),
            r#ref(pos, &clock),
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
