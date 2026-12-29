//! AST-to-AST lowering of `on e { .. }` (`design/on_blocks.md`): a block
//! clocked to one event, with no machine. Every binding outside the block
//! that its text reads is taken as it stands when the event fires (`k ~!
//! v`), and what reads no variable is fired by the event, so a constant
//! acts once an event. Each is a cell ahead of the body: values latch as
//! they arrive, are released on the clock's pulse, and stand until the
//! next.

use super::{
    ON_ARM_DEREF, ON_BLOCK, ON_CLOCK, ON_DEREF, ON_TRIGGER, Parts, block, callee_ref,
    captured, find_outside_lambdas, fold_outside_lambdas, inline_lambda, is_declaration,
    let_bind, let_pat, pat_wild, r#ref, ref_key, refuse_rec, renewed,
    rewrite::{
        EntryBase, Names, Redirect, Resolve, Rewrite, imported_reads, rewrite_stmts,
    },
    select, simple_name, simple_ref_name, strip_live, with_attr, with_internal_attr,
    written_cell,
};
use crate::{
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, At, Attr, BinOp, BindExpr, ConnectKind, Expr, ExprKind,
        LambdaBody, LambdaExpr, ModPath, ModuleKind, SelectExpr, SeqTrigger,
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

/// The prefix of a block's latched event pulse, `let #onh<id> = #onk<id> ~! null`,
/// emitted when an arm of the block reads through a reference, or the block
/// makes a call, which may run a lambda that does.
const PULSE: &str = "#onh";

/// The prefix of a block's sample of a binding it reads, `let
/// #ons<id>_<n>_<v> = #onk<id> ~! v`.
pub(super) const SAMPLE: &str = "#ons";

/// The prefix of a read at the block's own level through a reference it samples, `let
/// #ond<id>_<n>_<r> = #onk<id> ~! *#ons<id>_<n>_<r>`.
pub(super) const TARGET: &str = "#ond";

/// The prefix of a constant fired by the event, `let #onc<id>_<n> =
/// #onk<id> ~! c`.
const FIRED: &str = "#onc";

/// What kind of firing inputs an expression inside an `on` block reads.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
struct ExprDeps {
    /// Reads at least one binding clocked to this `on` block.
    clock: bool,
    /// Reads at least one lambda formal parameter (or binding derived from one).
    formal: bool,
    /// Reads a `live(...)`, `let mut`, nested `seq`/`on`, or unknown source.
    other: bool,
}

impl ExprDeps {
    const CLOCK: Self = Self { clock: true, formal: false, other: false };
    const FORMAL: Self = Self { clock: false, formal: true, other: false };
    const OTHER: Self = Self { clock: false, formal: false, other: true };

    fn join(self, rhs: Self) -> Self {
        Self {
            clock: self.clock || rhs.clock,
            formal: self.formal || rhs.formal,
            other: self.other || rhs.other,
        }
    }
}

fn clone_deps(deps: &AHashMap<ArcStr, ExprDeps>) -> LPooled<AHashMap<ArcStr, ExprDeps>> {
    deps.iter().map(|(k, v)| (k.clone(), *v)).collect()
}

fn bind_deps(b: &BindExpr, deps: &AHashMap<ArcStr, ExprDeps>) -> ExprDeps {
    if b.kind.is_mut() {
        ExprDeps::OTHER
    } else if inline_lambda(&b.value) {
        ExprDeps::default()
    } else {
        expr_deps(&b.value, deps)
    }
}

fn place_deps(e: &Expr, deps: &AHashMap<ArcStr, ExprDeps>) -> ExprDeps {
    ensure_sufficient(|| match &e.kind {
        ExprKind::ExplicitParens(inner)
        | ExprKind::TupleRef { source: inner, .. }
        | ExprKind::StructRef { source: inner, .. } => place_deps(inner, deps),
        ExprKind::ArrayRef { source, i } => {
            place_deps(source, deps).join(expr_deps(i, deps))
        }
        ExprKind::MapRef { source, key } => {
            place_deps(source, deps).join(expr_deps(key, deps))
        }
        ExprKind::Ref { .. } => ExprDeps::default(),
        ExprKind::Deref(inner) => expr_deps(inner, deps),
        _ => expr_deps(e, deps),
    })
}

fn expr_deps(e: &Expr, deps: &AHashMap<ArcStr, ExprDeps>) -> ExprDeps {
    ensure_sufficient(|| match &e.kind {
        ExprKind::NoOp
        | ExprKind::Constant(_)
        | ExprKind::Lambda(_)
        | ExprKind::Never { .. }
        | ExprKind::Builtin(_)
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_)
        | ExprKind::Use { .. } => ExprDeps::default(),
        ExprKind::Live(_)
        | ExprKind::Seq(_)
        | ExprKind::SeqMachine(_)
        | ExprKind::SeqAwait(_)
        | ExprKind::Fresh(_)
        | ExprKind::Module { .. } => ExprDeps::OTHER,
        ExprKind::Ref { name } => simple_name(name)
            .and_then(|n| deps.get(n))
            .copied()
            .unwrap_or(ExprDeps::OTHER),
        ExprKind::ByRef(_, x) if x.place().is_some() => place_deps(x, deps),
        ExprKind::Apply(a) => {
            let mut out = match callee_ref(e) {
                Some(Expr { kind: ExprKind::Ref { name }, .. }) => simple_name(name)
                    .and_then(|n| deps.get(n))
                    .copied()
                    .unwrap_or_default(),
                _ => expr_deps(&a.function, deps),
            };
            for (_, arg) in a.args.iter() {
                out = out.join(expr_deps(arg, deps));
            }
            out
        }
        ExprKind::Block { exprs } => {
            let mut local = clone_deps(deps);
            let mut last = ExprDeps::default();
            for stmt in exprs.iter() {
                if let ExprKind::Bind(b) = &stmt.kind {
                    let d = bind_deps(b, &local);
                    b.pattern.with_names(&mut |n| {
                        local.insert(n.clone(), d);
                    });
                    last = ExprDeps::default();
                } else {
                    last = expr_deps(stmt, &local);
                }
            }
            last
        }
        ExprKind::Select(s) => {
            let arg_d = expr_deps(&s.arg, deps);
            let mut out = arg_d;
            for (p, body) in s.arms.iter() {
                let mut arm_local = clone_deps(deps);
                p.structure_predicate.with_names(&mut |n| {
                    arm_local.insert(n.clone(), arg_d);
                });
                if let Some(g) = &p.guard {
                    out = out.join(expr_deps(g, &arm_local));
                }
                out = out.join(expr_deps(body, &arm_local));
            }
            out
        }
        _ => {
            let mut out = ExprDeps::default();
            e.for_each_child(&mut |c| out = out.join(expr_deps(c, deps)));
            out
        }
    })
}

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
    /// Firing provenance of bindings currently in scope.
    deps: LPooled<AHashMap<ArcStr, ExprDeps>>,
    /// How many select arms of the block the walk is in.
    arms: usize,
    /// Whether an arm of the block reads through a reference on its pulse.
    pulsed: bool,
}

impl Clock<'_> {
    // XCR gemini for claude: [bug/high] When `hoistable(&constant)` is false
    // (which includes `ByRef` like `&v`, `&rows[0]`, `[&v]`, and 0-arg calls
    // `f()` where `fires` skips `callee_ref`), `Clock::fired` wraps `constant`
    // in an in-place `#onk ~! ...` (`Sample::Strict`) inside a `select` arm.
    // When `select live(show) { true => ..., false => 0 }` wakes between `k`
    // events, `#onk` does not fire, so `{ let y = f(); y }` returns bottom on
    // first wake and stale `20` instead of `30` on re-wake (contradicting bare
    // `true => f()`), and `{ let p = &v; *p }`, `read(&v)`, and
    // `array::map([&v], |p| *p)` all return bottom on first wake. Do not wrap
    // non-firing borrows or 0-arg `on`-lambda calls in an inline `#onk ~! ...`
    // inside waking arms (or pulse them on arm wake). (rev1228g-21)
    // 2026-12-28 gemini: Pinned by
    // on_waking_arm_borrows_and_zero_arg_calls_produce_values and
    // fallible_and_stateful_expressions_are_not_hoisted_out_of_arms.
    /// `expr` fired where it stands: a strict sample of the clock at the
    /// block's own level, and a select over the latched pulse (`#onh`) inside
    /// a select arm so it stays bottom before the first event, fires at each
    /// event, and produces its current value when an arm wakes between events.
    fn in_place(&mut self, expr: Expr) -> Expr {
        if self.arms > 0 {
            self.pulsed = true;
            let pos = expr.pos;
            let pulse = format_compact!("{PULSE}{}", self.id);
            return select(pos, r#ref(pos, &pulse), [(pat_wild(), expr)]);
        }
        at(self.name, expr)
    }

    /// `constant` fired by the event: its cell, or fired where it is written
    /// when it is not hoistable or names what no cell ahead of the body
    /// reaches (a local binding the block defines).
    fn fired(&mut self, constant: Expr) -> Expr {
        if !hoistable(&constant) {
            return self.in_place(constant);
        }
        let mut read: LPooled<AHashSet<ArcStr>> = LPooled::take();
        constant.fold((), &mut |(), x| {
            if let ExprKind::Ref { name } | ExprKind::Connect { name, .. } = &x.kind {
                read.insert(ArcStr::from(ref_key(name)));
            }
        });
        let reached = !read.iter().any(|n| self.bound.contains(n));
        if !reached {
            return self.in_place(constant);
        }
        let pos = constant.pos;
        let n = self.fired.len();
        let cell = ArcStr::from(format_compact!("{FIRED}{}_{n}", self.id).as_str());
        self.deps.insert(cell.clone(), ExprDeps::CLOCK);
        self.fired.push((cell.clone(), constant));
        r#ref(pos, &cell)
    }

    /// `read`, a `*x` of the block's own text. At the block's own level it is
    /// one sample of the event, in a cell ahead of the body where `x` is a
    /// sample itself. In an arm or a guard it is made where it stands, on the
    /// block's pulse ([`ON_ARM_DEREF`]): an arm that wakes reads its target
    /// then.
    fn through(&mut self, read: Expr) -> Expr {
        if self.arms > 0 {
            self.pulsed = true;
            return with_internal_attr(read, ON_ARM_DEREF);
        }
        let ExprKind::Deref(x) = &read.kind else { return read };
        if !sampled_reference(x) {
            return at(self.name, read);
        }
        let cell = match simple_ref_name(x.unparen()) {
            Some(n) if n.starts_with(SAMPLE) => {
                format_compact!("{TARGET}{}", &n[SAMPLE.len()..])
            }
            _ => format_compact!("{TARGET}{}_{}", self.id, self.fired.len()),
        };
        let pos = read.pos;
        let cell = ArcStr::from(cell.as_str());
        self.deps.insert(cell.clone(), ExprDeps::CLOCK);
        if !self.fired.iter().any(|(c, _)| c == &cell) {
            self.fired.push((cell.clone(), read));
        }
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

// CR claude for claude: [bug/low] `&rows[sel]` counts as firing at the event because
// its index does, but `ByRef` rides while the place it names is unchanged. So `on click
// { hits(&rows[sel]) }` is issued at the first click only, where `hits(&row)` is issued
// at each ("every argument of a call in the block is the event's"). Treat a `&place`
// that dereferences no pointer as standing, so that it is sampled on the clock. Older
// than this round. probe:
// design/review-2026-12-26/repro/rev1228-04-on-place-arg-not-issued.gx (rev1228-04)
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
        ExprKind::Deref(inner) => clocked_in_place(e) || fires(inner, standing_fns),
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
        ExprKind::Deref(_) if clocked_in_place(e) => true,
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

/// Map subexpressions of a place without rewriting its `Ref` place root: inner
/// pointer expressions (`Deref`), array indices (`ArrayRef::i`), and map keys
/// (`MapRef::key`) are mapped, and any `Deref` root passes through `deref`.
fn map_place(
    e: &Expr,
    f: &mut impl FnMut(&Expr) -> Expr,
    deref: &mut impl FnMut(Expr) -> Expr,
) -> Expr {
    ensure_sufficient(|| {
        let kind = match &e.kind {
            ExprKind::ExplicitParens(inner) => {
                ExprKind::ExplicitParens(Arc::new(map_place(inner, f, deref)))
            }
            ExprKind::ArrayRef { source, i } => ExprKind::ArrayRef {
                source: Arc::new(map_place(source, f, deref)),
                i: Arc::new(f(i)),
            },
            ExprKind::MapRef { source, key } => ExprKind::MapRef {
                source: Arc::new(map_place(source, f, deref)),
                key: Arc::new(f(key)),
            },
            ExprKind::TupleRef { source, field } => ExprKind::TupleRef {
                source: Arc::new(map_place(source, f, deref)),
                field: *field,
            },
            ExprKind::StructRef { source, field } => ExprKind::StructRef {
                source: Arc::new(map_place(source, f, deref)),
                field: field.clone(),
            },
            ExprKind::Ref { .. } => return e.clone(),
            // XCR gemini for claude: [bug/high] `map_place` maps the operand of
            // `ExprKind::Deref` without marking the `Deref` itself with
            // `ON_DEREF` / `ON_ARM_DEREF`, so `&(*r).x` compiles its
            // `Place::root` as an unclocked live `Deref`. When `r = &arr[idx]`
            // and `idx` changes between `on k` events, `ByRef(&(*r).x)` fires
            // live and triggers `read(&(*r).x)` at step 6 between `k` events
            // (`[(2, 10), (6, 20), (8, 20)]` instead of `[(2, 10), (8, 20)]`).
            // Mark the `Deref` inside `map_place` so `Place::root` respects
            // the `on` clock. (rev1228g-22)
            // 2026-12-28 gemini: Pinned by on_byref_through_deref_is_clocked
            // and derefs_are_clocked_by_where_they_stand.
            ExprKind::Deref(inner) => {
                return deref(renewed(e, ExprKind::Deref(Arc::new(f(inner)))));
            }
            _ => return f(e),
        };
        renewed(e, kind)
    })
}

/// Whether `e` is a reference that a sample ahead of the body holds, or a field
/// of one: reading through it there runs nothing the block's text does not.
fn sampled_reference(e: &Expr) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => simple_name(name)
            .is_some_and(|n| n.starts_with(SAMPLE) || n.starts_with(TARGET)),
        ExprKind::ExplicitParens(inner)
        | ExprKind::StructRef { source: inner, .. }
        | ExprKind::TupleRef { source: inner, .. } => sampled_reference(inner),
        _ => false,
    })
}

/// Whether `e` is a read through a reference that the compiler clocks where it
/// stands.
fn clocked_in_place(e: &Expr) -> bool {
    matches!(e.kind, ExprKind::Deref(_))
        && e.dec.as_ref().is_some_and(|d| {
            d.attrs.iter().any(|a| a.name == ON_DEREF || a.name == ON_ARM_DEREF)
        })
}

// XCR gemini for claude: [bug/high] `in_lambda` falls through to
// `e.map_children(&mut in_lambda)` for `ExprKind::Lambda`, decorating `*r`
// inside labeled defaults (`|#d = *r, x: i64| d + x`) with `ON_DEREF`. When a
// call omits `#d`, `checked_default` compiles the default with the call site's
// `scope.dynamic` (before `f.instantiate` allocates `f`'s `on_call`), where
// `on_call()` is `None`. `OnClock::of` returns `None`, so `*r` compiles as an
// unclocked live `Deref` that drifts on every write to `v` between `k` events
// (`[(2, 11), (6, 21), (8, 21)]` instead of `[(2, 11), (8, 21)]`). Compile
// defaults under the callee's `on_call` clock (or decorate default derefs with
// `ON_ARM_DEREF` when compiled at the call site). (rev1228g-18)
// 2026-12-28 gemini: Pinned by on_labeled_default_deref_is_clocked and
// derefs_are_clocked_by_where_they_stand.
/// Mark a `Deref` inside a lambda or default, recording `block_id` (and
/// whether a lambda formal is also read) when the target expression derives
/// from this `on` block's clock without live/mutable inputs.
fn mark_deref(
    read: Expr,
    attr: ArcStr,
    block_id: u64,
    deps: &AHashMap<ArcStr, ExprDeps>,
) -> Expr {
    let ExprKind::Deref(inner) = &read.kind else { return read };
    let d = expr_deps(inner, deps);
    if d.clock && !d.other {
        let pos = read.pos;
        let mut args: LPooled<Vec<Expr>> = LPooled::take();
        args.push(ExprKind::Constant(Value::U64(block_id)).to_expr(pos));
        if d.formal {
            args.push(ExprKind::Constant(Value::Bool(true)).to_expr(pos));
        }
        with_attr(read, Attr { name: attr, args: Arc::from_iter(args.drain(..)) })
    } else {
        with_internal_attr(read, attr)
    }
}

/// `e`, a lambda (or labeled default) written in the block, with each read
/// through a reference marked for the compiler ([`ON_DEREF`] in bodies,
/// [`ON_ARM_DEREF`] in defaults), whatever the reference is or is called.
fn mark_in_lambda(
    e: &Expr,
    block_id: u64,
    deref_attr: &ArcStr,
    deps: &AHashMap<ArcStr, ExprDeps>,
) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::Lambda(l) => {
            let args = Arc::from_iter(l.args.iter().map(|a| match &a.kind {
                ArgKind::Defaulted(d) => Arg {
                    kind: ArgKind::Defaulted(mark_in_lambda(
                        d,
                        block_id,
                        &ON_ARM_DEREF,
                        deps,
                    )),
                    ..a.clone()
                },
                _ => a.clone(),
            }));
            let mut body_deps = clone_deps(deps);
            for a in l.args.iter() {
                a.pattern.with_names(&mut |n| {
                    body_deps.insert(n.clone(), ExprDeps::FORMAL);
                });
            }
            let body = match &l.body {
                LambdaBody::Expr(b) => {
                    LambdaBody::Expr(mark_in_lambda(b, block_id, &ON_DEREF, &body_deps))
                }
                LambdaBody::Builtin(b) => LambdaBody::Builtin(b.clone()),
            };
            renewed(
                e,
                ExprKind::Lambda(Arc::new(LambdaExpr { args, body, ..(**l).clone() })),
            )
        }
        ExprKind::Block { exprs } => {
            let mut local = clone_deps(deps);
            let mut out: LPooled<Vec<Expr>> = LPooled::take();
            out.reserve(exprs.len());
            for stmt in exprs.iter() {
                let mapped = mark_in_lambda(stmt, block_id, deref_attr, &local);
                if let ExprKind::Bind(b) = &mapped.kind {
                    let d = bind_deps(b, &local);
                    b.pattern.with_names(&mut |n| {
                        local.insert(n.clone(), d);
                    });
                }
                out.push(mapped);
            }
            renewed(e, ExprKind::Block { exprs: Arc::from_iter(out.drain(..)) })
        }
        ExprKind::Select(s) => {
            let arg = Arc::new(mark_in_lambda(&s.arg, block_id, deref_attr, deps));
            let arg_d = expr_deps(&arg, deps);
            let arms = Arc::from_iter(s.arms.iter().map(|(p, body)| {
                let mut arm_local = clone_deps(deps);
                p.structure_predicate.with_names(&mut |n| {
                    arm_local.insert(n.clone(), arg_d);
                });
                let mut p = p.clone();
                p.guard = p
                    .guard
                    .as_ref()
                    .map(|g| mark_in_lambda(g, block_id, deref_attr, &arm_local));
                let body = mark_in_lambda(body, block_id, deref_attr, &arm_local);
                (p, body)
            }));
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let inner = map_place(
                x,
                &mut |c| mark_in_lambda(c, block_id, deref_attr, deps),
                &mut |d| mark_deref(d, deref_attr.clone(), block_id, deps),
            );
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let inner = mark_in_lambda(x, block_id, deref_attr, deps);
            let read = renewed(e, ExprKind::Deref(Arc::new(inner)));
            mark_deref(read, deref_attr.clone(), block_id, deps)
        }
        _ => e.map_children(&mut |c| mark_in_lambda(c, block_id, deref_attr, deps)),
    })
}

/// `e` with what reads no variable fired by `clock` ([`Clock::fired`]):
/// each argument of a call that reads none, so every argument a call
/// takes is the event's, whichever the callee is driven by, and the value
/// of a connect, a `let`, a select's scrutinee and a block that nothing
/// fires. A function an argument is stands, and is fired only where the
/// call has nothing else to be issued by. A read through a reference is
/// clocked where it runs ([`Clock::through`], [`mark_in_lambda`]), and nothing
/// else in a lambda is; a nested seq and what a `live` reads are their own.
fn clocked(e: &Expr, clock: &mut Clock) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_) => mark_in_lambda(e, clock.id, &ON_DEREF, &clock.deps),
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let mut pulsed = false;
            let inner = map_place(x, &mut |c| clocked(c, clock), &mut |d| {
                pulsed = true;
                with_internal_attr(d, ON_ARM_DEREF)
            });
            clock.pulsed |= pulsed;
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let read = renewed(e, ExprKind::Deref(Arc::new(clocked(x, clock))));
            clock.through(read)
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
                        *arg = clock.in_place(arg.clone())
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
            // XCR gemini for claude: [bug/low] `let mut f = |...| ...` is
            // inserted into `clock.standing_fns` without checking
            // `!b.kind.is_mut()`, so `fires(f)` returns `false` and reads of a
            // mutated function binding (`out <- f` after `f <- live(sw) ~ ...`)
            // get wrapped in `#onk ~! f`. Check `!b.kind.is_mut()` before
            // inserting into `standing_fns`. (rev1228g-56)
            // 2026-12-28 gemini: Pinned by
            // on_mut_lambda_binding_is_not_standing and
            // on_clocks_function_and_ref_values.
            let value = match b.pattern.single_bind() {
                Some(n) if !b.kind.is_mut() && inline_lambda(&b.value) => {
                    clock.standing_fns.insert(n.clone());
                    clock.deps.insert(n.clone(), ExprDeps::default());
                    value
                }
                _ => {
                    let value = root(value, clock);
                    let d = if b.kind.is_mut() {
                        ExprDeps::OTHER
                    } else {
                        expr_deps(&value, &clock.deps)
                    };
                    b.pattern.with_names(&mut |n| {
                        clock.standing_fns.remove(n);
                        clock.deps.insert(n.clone(), d);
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
            let arg_d = expr_deps(&arg, &clock.deps);
            let arms = Arc::from_iter(s.arms.iter().map(|(p, body)| {
                let saved_fns = clock.standing_fns.clone();
                let saved_deps = clone_deps(&clock.deps);
                p.structure_predicate.with_names(&mut |n| {
                    clock.standing_fns.remove(n);
                    clock.deps.insert(n.clone(), arg_d);
                });
                let mut p = p.clone();
                clock.arms += 1;
                p.guard = p.guard.as_ref().map(|g| clocked(g, clock));
                let body = clocked(body, clock);
                clock.arms -= 1;
                clock.standing_fns = saved_fns;
                clock.deps = saved_deps;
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
        // 2026-12-28 claude: The deref of a lambda's own parameter has the Qop arm now
        // (LambdaDerefs::expr), and the rule is one helper, seq::qop, which
        // seq/rewrite.rs uses too. What is left: clocked's arm, and (*r)? in a lambda
        // over a reference the block captures, which through rewrites before.
        // 2026-12-28 claude: The lambda half is fixed: a read through a reference in a
        // lambda is marked where it stands and its text is never rewritten, so (*r)?
        // there raises NullError("(*r)") whichever reference it is. What is left is
        // clocked's own arm: on go { f(1)? }.
        _ => e.map_children(&mut |c| clocked(c, clock)),
    })
}

/// The statements of one block, the last of which is its value.
fn clocked_stmts(stmts: &[Expr], clock: &mut Clock) -> Arc<[Expr]> {
    let saved_fns = clock.standing_fns.clone();
    let saved_deps = clone_deps(&clock.deps);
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
    clock.standing_fns = saved_fns;
    clock.deps = saved_deps;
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

/// Whether `e` makes a call, in a lambda or a nested block too.
fn calls(e: &Expr) -> bool {
    e.fold(false, &mut |found, x| found || matches!(x.kind, ExprKind::Apply(_)))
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
    let imports = imported_reads(seq.body, Resolve::new(env, scope));
    for stmt in seq.body.iter().chain(imports.iter()) {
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
    for (i, (key, read)) in vars.drain(..).enumerate() {
        let cell = written_cell(&format_compact!("{SAMPLE}{id}_{i}"), &key);
        map.insert(key, Redirect::Entry(cell.clone(), EntryBase::Source));
        samples.push((cell, read))
    }
    let body = rewrite_stmts(seq.body, &map, Rewrite::Bindings, Resolve::new(env, scope));
    let bound = bound_in(seq.body);
    let mut deps: LPooled<AHashMap<ArcStr, ExprDeps>> = LPooled::take();
    deps.insert(clock.clone(), ExprDeps::CLOCK);
    deps.insert(ArcStr::from(format_compact!("{PULSE}{id}").as_str()), ExprDeps::CLOCK);
    if let SeqTrigger::Bind(b) = trigger {
        let d = if b.kind.is_mut() { ExprDeps::OTHER } else { ExprDeps::CLOCK };
        b.pattern.with_names(&mut |n| {
            deps.insert(n.clone(), d);
        });
    }
    for (cell, _) in samples.iter() {
        deps.insert(cell.clone(), ExprDeps::CLOCK);
    }
    let mut fired = Clock {
        name: &clock,
        id,
        fired: Vec::new(),
        bound: &bound,
        standing_fns: LPooled::take(),
        deps,
        arms: 0,
        pulsed: false,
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
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    out.push(with_internal_attr(
        let_bind(pos, &clock, None, trigger.expr().clone()),
        ON_TRIGGER,
    ));
    if fired.pulsed || seq.body.iter().any(calls) {
        let pulse = ArcStr::from(format_compact!("{PULSE}{id}").as_str());
        let null_expr = ExprKind::Constant(Value::Null).to_expr(pos);
        out.push(with_internal_attr(
            let_bind(pos, &pulse, None, at(&clock, null_expr)),
            ON_CLOCK,
        ));
    }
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
    for (cell, constant) in fired.fired.drain(..) {
        let pos = constant.pos;
        out.push(let_bind(pos, &cell, None, at(&clock, constant)))
    }
    out.extend(body.iter().cloned());
    Ok(with_internal_attr(block(pos, out.drain(..)), ON_BLOCK))
}

#[cfg(test)]
#[path = "on_test.rs"]
mod test;
