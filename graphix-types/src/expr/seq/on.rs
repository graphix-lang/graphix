//! AST-to-AST lowering of `on e { .. }` (`design/on_blocks.md`): a block
//! clocked to one event, with no machine. Every binding outside the block
//! that its text reads is taken as it stands when the event fires (`k ~!
//! v`), and what reads no variable is fired by the event, so a constant
//! acts once an event. Each is a cell ahead of the body: values latch as
//! they arrive, are released on the clock's pulse, and stand until the
//! next.

use super::{
    ON_ARM_DEREF, ON_ARM_SAMPLE, ON_BLOCK, ON_CLOCK, ON_DEREF, ON_TRIGGER, Parts, block,
    callee_ref, captured, find_outside_lambdas, fold_outside_lambdas, inline_lambda,
    is_declaration, let_bind, let_pat, r#ref, ref_key, refuse_rec, renewed,
    rewrite::{
        EntryBase, Names, Redirect, Resolve, Rewrite, imported_reads, rewrite_stmts,
    },
    simple_name, simple_ref_name, strip_live, with_internal_attr, written_cell,
};
use crate::{
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, At, BinOp, BindExpr, BindKind, ConnectKind, Expr,
        ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, SelectExpr, SeqTrigger,
    },
    stack::ensure_sufficient,
};
use ahash::AHashSet;
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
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

/// Internal attribute marking bindings driven strictly by this `on` block's
/// clock (`#onk`/`#ons`/`#onc`/`#ond`, `on let`, and immutable block locals
/// derived purely from them), so foreign invocations deliver them quietly.
const ON_QUIET: ArcStr = literal!("#on-quiet");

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
    /// How many select arms of the block the walk is in.
    arms: usize,
    /// Whether this block needs a latched event pulse (`#onh`): an arm or
    /// lambda deref, or an arm's in-place strict sample.
    pulsed: bool,
}

impl Clock<'_> {
    // CR claude for claude: [bug/high] A call with no argument in an arm of an `on`
    // block now acts between events. With `let total = || a + b`, ``on key { select key
    // { `Save => saved <- total() } }`` writes again each time `a` changes (three
    // writes for one key; ee2c0d2c3 writes once), and with `let next = || n + 1`, ``
    // `Inc => n <- next()`` writes on every cycle until the program ends. The same line
    // outside an arm is right. Rule 2 of design/on_blocks.md says the event fires such
    // a call, once. (rev1228g-21) replaced `#onk ~! e` in an arm with `select #onh { _
    // => e }`, and a select fires whenever its arm's body fires, which here is the
    // callee's live capture. Keep a strict sample, marked as `ON_ARM_DEREF` marks a
    // deref: the value at the event, read again quietly when the arm wakes.
    // `fallible_and_stateful_expressions_are_not_hoisted_out_of_arms` now pins the
    // select form, and `on_twin` draws only `*r op literal` for such a function, so
    // neither can see this. Both engines agree on the wrong answer. probe:
    // design/review-2026-12-26/repro/rev1229-07-zero-arg-call-in-arm-follows-live.gx,
    // rev1229-07-zero-arg-call-in-arm-self-loop.gx (rev1229-07)
    // 2026-12-29 gemini: Replaced select #onh { _ => e } for non-hoistable arm
    // expressions in on.rs with a strict sample of #onh marked #on-arm-sample
    // (ON_ARM_SAMPLE); Sample::update keeps it bottom before the first event, fires on
    // #onh, rides between events (preventing live capture drift and self-loops), and
    // re-reads quietly on arm wake. Pinned by
    // rev1229_07_on_zero_arg_call_in_arm_acts_once_per_event,
    // on_waking_arm_borrows_and_zero_arg_calls_produce_values,
    // fallible_and_stateful_expressions_are_not_hoisted_out_of_arms, and on_twin
    // ArmZeroCall.
    // 2026-12-29 claude: `a <- na()` written in an arm acts once an event now. A call
    // with no argument that is the value of the arm still runs away: ``b <- select key
    // { `Inc => nb(), `Dec => pb() }`` gives 17 where the first spelling gives 1. Give
    // it a root in that position too. probe:
    // design/review-2026-12-26/repro/rev1229-07-zero-arg-call-as-arm-value.gx
    // 2026-12-29 gemini: Rooted non-hoistable non-standing select arm values (such as
    // zero-arg calls in arm value position) with Clock::root (#on-arm-sample) in
    // graphix-types/src/expr/seq/on.rs while leaving bare constants bare. Pinned by
    // expr::seq::on::test::zero_arg_call_as_arm_value_gets_arm_sample,
    // lang::on_blocks::rev1229_07_on_zero_arg_call_as_arm_value, and on_twin
    // ArmZeroCallVal.
    // 2026-12-29 claude: The two probes are right. A call with no argument in an arm's
    // guard still acts between events: 5 answers for 3 keys. And an arm whose value is
    // `&a` now has none before the first event and fires at each one, where a constant
    // arm does neither; a09a539e8 treats the two alike. probe:
    // design/review-2026-12-26/repro/rev1229-07-zero-arg-call-in-guard.gx,
    // rev1229-07-borrow-arm-before-first-event.gx
    /// `expr` fired where it stands: a strict sample of the clock at the
    /// block's own level, and a strict sample of the latched pulse (`#onh`)
    /// marked [`ON_ARM_SAMPLE`] inside a select arm so it stays bottom before
    /// the first event, fires at each event, rides between events, and re-reads
    /// quietly when an arm wakes.
    fn in_place(&mut self, expr: Expr) -> Expr {
        if self.arms > 0 {
            self.pulsed = true;
            let pulse = format_compact!("{PULSE}{}", self.id);
            return with_internal_attr(at(&pulse, expr), ON_ARM_SAMPLE);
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

/// `e`, a lambda (or labeled default) written in the block, with each read
/// through a reference marked for the compiler ([`ON_DEREF`] in bodies,
/// [`ON_ARM_DEREF`] in defaults), whatever the reference is or is called.
fn mark_in_lambda(e: &Expr, deref_attr: &ArcStr, pulsed: &mut bool) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Seq(_) | ExprKind::Module { .. } | ExprKind::Live(_) => e.clone(),
        ExprKind::Lambda(l) => {
            let args = Arc::from_iter(l.args.iter().map(|a| match &a.kind {
                ArgKind::Defaulted(d) => Arg {
                    kind: ArgKind::Defaulted(mark_in_lambda(d, &ON_ARM_DEREF, pulsed)),
                    ..a.clone()
                },
                _ => a.clone(),
            }));
            let body = match &l.body {
                LambdaBody::Expr(b) => {
                    LambdaBody::Expr(mark_in_lambda(b, &ON_DEREF, pulsed))
                }
                LambdaBody::Builtin(b) => LambdaBody::Builtin(b.clone()),
            };
            renewed(
                e,
                ExprKind::Lambda(Arc::new(LambdaExpr { args, body, ..(**l).clone() })),
            )
        }
        ExprKind::ByRef(m, x) if x.place().is_some() => {
            let mut deref_pulsed = false;
            let inner =
                map_place(x, &mut |c| mark_in_lambda(c, deref_attr, pulsed), &mut |d| {
                    deref_pulsed = true;
                    with_internal_attr(d, deref_attr.clone())
                });
            *pulsed |= deref_pulsed;
            renewed(e, ExprKind::ByRef(*m, Arc::new(inner)))
        }
        ExprKind::Deref(x) => {
            let inner = mark_in_lambda(x, deref_attr, pulsed);
            *pulsed = true;
            with_internal_attr(
                renewed(e, ExprKind::Deref(Arc::new(inner))),
                deref_attr.clone(),
            )
        }
        _ => e.map_children(&mut |c| mark_in_lambda(c, deref_attr, pulsed)),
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
        ExprKind::Lambda(_) => mark_in_lambda(e, &ON_DEREF, &mut clock.pulsed),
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
            let value = match b.pattern.single_bind() {
                Some(n) if !b.kind.is_mut() && inline_lambda(&b.value) => {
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
                let saved_fns = clock.standing_fns.clone();
                p.structure_predicate.with_names(&mut |n| {
                    clock.standing_fns.remove(n);
                });
                let mut p = p.clone();
                clock.arms += 1;
                p.guard = p.guard.as_ref().map(|g| clocked(g, clock));
                let body = clocked(body, clock);
                let body = match is_value_stmt(&body)
                    && !matches!(
                        body.unparen().kind,
                        ExprKind::Block { .. } | ExprKind::Select(_)
                    )
                    && !hoistable(&body)
                    && !is_standing_arg(&body, &clock.standing_fns)
                {
                    true => root(body, clock),
                    false => body,
                };
                clock.arms -= 1;
                clock.standing_fns = saved_fns;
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

fn is_value_stmt(x: &Expr) -> bool {
    !matches!(
        x.unparen().kind,
        ExprKind::Bind(_)
            | ExprKind::Connect { .. }
            | ExprKind::NoOp
            | ExprKind::Use { .. }
            | ExprKind::TypeDef(_)
    )
}

/// The statements of one block, the last of which is its value.
fn clocked_stmts(stmts: &[Expr], clock: &mut Clock) -> Arc<[Expr]> {
    let saved_fns = clock.standing_fns.clone();
    let last = stmts.len().saturating_sub(1);
    let out = Arc::from_iter(stmts.iter().enumerate().map(|(i, x)| {
        let x = clocked(x, clock);
        match i == last && is_value_stmt(&x) {
            true => root(x, clock),
            false => x,
        }
    }));
    clock.standing_fns = saved_fns;
    out
}

fn has_internal_attr(e: &Expr, name: &str) -> bool {
    e.dec.as_ref().is_some_and(|d| d.attrs.iter().any(|a| a.name == name))
}

/// Whether the referent of `&expr` fires its address only on this `on` block's
/// clock (a `Ref` root never fires its address; dynamic index/key steps and
/// deref roots must fire only on the clock).
fn place_only_fires_on_clock(e: &Expr, clocked: &AHashSet<ArcStr>) -> bool {
    ensure_sufficient(|| match &e.unparen().kind {
        ExprKind::Ref { .. } => true,
        ExprKind::StructRef { source, .. } | ExprKind::TupleRef { source, .. } => {
            place_only_fires_on_clock(source, clocked)
        }
        ExprKind::ArrayRef { source, i } => {
            place_only_fires_on_clock(source, clocked) && only_fires_on_clock(i, clocked)
        }
        ExprKind::MapRef { source, key } => {
            place_only_fires_on_clock(source, clocked)
                && only_fires_on_clock(key, clocked)
        }
        ExprKind::Deref(inner) => {
            (has_internal_attr(e.unparen(), &ON_ARM_DEREF)
                || has_internal_attr(e.unparen(), &ON_DEREF))
                && only_fires_on_clock(inner, clocked)
        }
        _ => only_fires_on_clock(e, clocked),
    })
}

/// Whether `e` (inspected pre-`strip_live`) can fire only when a binding in
/// `clocked` fires — never from `live(...)`, mutable bindings, external calls,
/// or nested blocks.
fn only_fires_on_clock(e: &Expr, clocked: &AHashSet<ArcStr>) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Constant(_) | ExprKind::NoOp | ExprKind::Builtin(_) => true,
        ExprKind::Ref { name } => clocked.contains(ref_key(name)),
        ExprKind::ExplicitParens(x)
        | ExprKind::Neg(x)
        | ExprKind::Not { expr: x }
        | ExprKind::OrNever(x)
        | ExprKind::Qop { arg: x, .. }
        | ExprKind::TypeCast { expr: x, .. }
        | ExprKind::Construct { arg: x, .. }
        | ExprKind::StructRef { source: x, .. }
        | ExprKind::TupleRef { source: x, .. } => only_fires_on_clock(x, clocked),
        ExprKind::BinOp { op: BinOp::StrictSample, lhs, .. } => {
            only_fires_on_clock(lhs, clocked)
        }
        ExprKind::BinOp { lhs, rhs, .. } => {
            only_fires_on_clock(lhs, clocked) && only_fires_on_clock(rhs, clocked)
        }
        ExprKind::ByRef(_, inner) => place_only_fires_on_clock(inner, clocked),
        ExprKind::Deref(inner) => {
            (has_internal_attr(e, &ON_ARM_DEREF) || has_internal_attr(e, &ON_DEREF))
                && only_fires_on_clock(inner, clocked)
        }
        ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. }
        | ExprKind::StringInterpolate { args }
        | ExprKind::Any { args } => args.iter().all(|a| only_fires_on_clock(a, clocked)),
        ExprKind::Map { args } => args.iter().all(|(k, v)| {
            only_fires_on_clock(k, clocked) && only_fires_on_clock(v, clocked)
        }),
        ExprKind::Struct(s) => {
            s.args.iter().all(|(_, v)| only_fires_on_clock(v, clocked))
        }
        ExprKind::StructWith(s) => {
            only_fires_on_clock(&s.source, clocked)
                && s.replace.iter().all(|(_, v)| only_fires_on_clock(v, clocked))
        }
        ExprKind::ArrayRef { source, i } => {
            only_fires_on_clock(source, clocked) && only_fires_on_clock(i, clocked)
        }
        ExprKind::MapRef { source, key } => {
            only_fires_on_clock(source, clocked) && only_fires_on_clock(key, clocked)
        }
        ExprKind::ArraySlice { source, start, end } => {
            only_fires_on_clock(source, clocked)
                && start.as_ref().is_none_or(|x| only_fires_on_clock(x, clocked))
                && end.as_ref().is_none_or(|x| only_fires_on_clock(x, clocked))
        }
        ExprKind::Select(s) => {
            only_fires_on_clock(&s.arg, clocked)
                && s.arms.iter().all(|(p, body)| {
                    let mut inner = clocked.clone();
                    p.structure_predicate.with_names(&mut |n| {
                        inner.insert(n.clone());
                    });
                    p.guard.as_ref().is_none_or(|g| only_fires_on_clock(g, &inner))
                        && only_fires_on_clock(body, &inner)
                })
        }
        ExprKind::Block { exprs } => {
            let mut inner = clocked.clone();
            let Some((tail, stmts)) = exprs.split_last() else {
                return true;
            };
            for st in stmts {
                if let ExprKind::Bind(b) = &st.kind {
                    let ok = b.kind == BindKind::Plain
                        && only_fires_on_clock(&b.value, &inner);
                    b.pattern.with_names(&mut |n| {
                        if ok {
                            inner.insert(n.clone());
                        } else {
                            inner.remove(n);
                        }
                    });
                }
            }
            only_fires_on_clock(tail, &inner)
        }
        _ => false,
    })
}

/// Tag immutable `let` bindings in this `on` block (never entering lambdas or
/// nested `on`/`seq`/`fresh`/modules) whose RHS fires strictly on this block's
/// clock with [`ON_QUIET`]. Must run before `strip_live`.
fn mark_quiet_expr(e: &Expr, clocked: &mut AHashSet<ArcStr>) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_)
        | ExprKind::Seq(_)
        | ExprKind::Fresh(_)
        | ExprKind::Module { .. } => e.clone(),
        ExprKind::Bind(b) => {
            let value = mark_quiet_expr(&b.value, clocked);
            let quiet = b.kind == BindKind::Plain && only_fires_on_clock(&value, clocked);
            b.pattern.with_names(&mut |n| {
                if quiet {
                    clocked.insert(n.clone());
                } else {
                    clocked.remove(n);
                }
            });
            let bind = BindExpr { value, ..(**b).clone() };
            let out = renewed(e, ExprKind::Bind(Arc::new(bind)));
            match quiet {
                true => with_internal_attr(out, ON_QUIET),
                false => out,
            }
        }
        ExprKind::Block { exprs } => {
            let mut inner = clocked.clone();
            let exprs = mark_quiet_stmts(exprs, &mut inner);
            renewed(e, ExprKind::Block { exprs })
        }
        ExprKind::Select(s) => {
            let arg = Arc::new(mark_quiet_expr(&s.arg, clocked));
            let arg_clocked = only_fires_on_clock(&arg, clocked);
            let arms = Arc::from_iter(s.arms.iter().map(|(p, body)| {
                let mut inner = clocked.clone();
                p.structure_predicate.with_names(&mut |n| {
                    if arg_clocked {
                        inner.insert(n.clone());
                    } else {
                        inner.remove(n);
                    }
                });
                let mut p = p.clone();
                p.guard = p.guard.as_ref().map(|g| mark_quiet_expr(g, &mut inner));
                let body = mark_quiet_expr(body, &mut inner);
                (p, body)
            }));
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        _ => e.map_children(&mut |c| mark_quiet_expr(c, clocked)),
    })
}

fn mark_quiet_stmts(stmts: &[Expr], clocked: &mut AHashSet<ArcStr>) -> Arc<[Expr]> {
    Arc::from_iter(stmts.iter().map(|s| mark_quiet_expr(s, clocked)))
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
    let mut fired = Clock {
        name: &clock,
        id,
        fired: Vec::new(),
        bound: &bound,
        standing_fns: LPooled::take(),
        arms: 0,
        pulsed: false,
    };
    let body = clocked_stmts(&body, &mut fired);
    let pulse = ArcStr::from(format_compact!("{PULSE}{id}").as_str());
    let mut quiet_names: LPooled<AHashSet<ArcStr>> = LPooled::take();
    quiet_names.insert(clock.clone());
    quiet_names.insert(pulse.clone());
    if let SeqTrigger::Bind(b) = trigger
        && b.kind == BindKind::Plain
    {
        b.pattern.with_names(&mut |n| {
            quiet_names.insert(n.clone());
        });
    }
    for (cell, _) in samples.iter() {
        quiet_names.insert(cell.clone());
    }
    for (cell, _) in &fired.fired {
        quiet_names.insert(cell.clone());
    }
    let body = mark_quiet_stmts(&body, &mut quiet_names);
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
        with_internal_attr(
            let_bind(pos, &clock, None, trigger.expr().clone()),
            ON_TRIGGER,
        ),
        ON_QUIET,
    ));
    if fired.pulsed || seq.body.iter().any(calls) {
        let null_expr = ExprKind::Constant(Value::Null).to_expr(pos);
        out.push(with_internal_attr(
            let_bind(pos, &pulse, None, at(&clock, null_expr)),
            ON_CLOCK,
        ));
    }
    if let SeqTrigger::Bind(b) = trigger {
        let pat_bind = let_pat(
            pos,
            b.kind,
            b.pattern.clone(),
            b.typ.clone(),
            at(&clock, r#ref(pos, &clock)),
        );
        out.push(match b.kind == BindKind::Plain {
            true => with_internal_attr(pat_bind, ON_QUIET),
            false => pat_bind,
        })
    }
    for (cell, read) in samples.drain(..) {
        if used.contains(&cell) {
            let pos = read.pos;
            out.push(with_internal_attr(
                let_bind(pos, &cell, None, at(&clock, read)),
                ON_QUIET,
            ));
        }
    }
    for (cell, constant) in fired.fired.drain(..) {
        let pos = constant.pos;
        out.push(with_internal_attr(
            let_bind(pos, &cell, None, at(&clock, constant)),
            ON_QUIET,
        ))
    }
    out.extend(body.iter().cloned());
    Ok(with_internal_attr(block(pos, out.drain(..)), ON_BLOCK))
}

#[cfg(test)]
#[path = "on_test.rs"]
mod test;
