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
    BindId,
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, At, BinOp, BindExpr, ConnectKind, Expr, ExprKind,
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
    /// and whether the event issues a zero-arg call of each.
    standing_fns: LPooled<StandingFns>,
    /// How many select arms of the block the walk is in.
    arms: usize,
    /// Whether this block needs a latched event pulse (`#onh`): an arm or
    /// lambda deref, or an arm's in-place strict sample.
    pulsed: bool,
}

impl Clock<'_> {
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

    /// `call`, which takes no argument, at the event: in a cell ahead of the
    /// body at the block's own level, unless it calls what the block binds.
    fn call_fired(&mut self, call: Expr) -> Expr {
        let outside = matches!(&call.kind, ExprKind::Apply(a)
            if matches!(&a.function.kind, ExprKind::Ref { name }
                if !self.bound.contains(ref_key(name))));
        match self.arms == 0 && outside {
            true => self.cell(call),
            false => self.in_place(call),
        }
    }

    fn cell(&mut self, e: Expr) -> Expr {
        let pos = e.pos;
        let cell = ArcStr::from(
            format_compact!("{FIRED}{}_{}", self.id, self.fired.len()).as_str(),
        );
        self.fired.push((cell.clone(), e));
        r#ref(pos, &cell)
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
        self.cell(constant)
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
fn place_fires(e: &Expr, standing_fns: &StandingFns) -> bool {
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
fn fires(e: &Expr, standing_fns: &StandingFns) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { name } => !standing_fns.contains_key(ref_key(name)),
        ExprKind::Seq(_) | ExprKind::Live(_) => true,
        ExprKind::Deref(_) if clocked_in_place(e) => true,
        ExprKind::Lambda(_) => false,
        ExprKind::Apply(a)
            if a.args.is_empty() && by_event(&a.function, standing_fns) =>
        {
            true
        }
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

/// Standing function bindings in scope (outer static function definitions and
/// local inline lambda bindings or aliases of them), and whether the event
/// issues a call of each that takes no argument.
type StandingFns = AHashMap<ArcStr, bool>;

/// Whether `e` is an inline lambda or a reference to a standing function.
fn standing_fn(e: &Expr, stands: &StandingFns) -> bool {
    inline_lambda(e)
        || matches!(&e.unparen().kind, ExprKind::Ref { name }
            if stands.contains_key(ref_key(name)))
}

/// Whether `id` is a static function definition that never changes or fires
/// after birth.
fn is_static_fn(env: &Env, id: BindId) -> bool {
    env.static_fns.contains(&id) || env.trait_methods.contains_key(&id)
}

// XCR claude for claude: [bug/high] A function with no parameters, written in an `on`
// block, answers once when the program starts and never at an event, if its answer is a
// constant. ``on click { let save = || { msg <- "bye [click]"; `Stop }; save() }``
// gives `` `Stop `` before any click and nothing at the clicks; the write inside it
// lands. Both engines agree. 92dc2ab17 and 3d48d1413 answer at every click, as the docs
// say ("a constant acts once an event"). The cause: `reads` asks whether anything in
// the body reads what the block took, so a write, an unused `let` or an earlier
// statement counts, and the call then gets no sample of the event. It should ask
// whether the answer comes of such a read. The fault is from my own `by_event` in
// rev1232-trial-fixes.diff; my test compared `||` with `|_|`, which has the same gap.
// Tried, rev1233-trial-fixes.diff beside the probe: judge the last statement, each
// `let` by its value, an inner function by its own answer where it is called or passed
// on, and a write as nothing. That is 44 lines shorter, also fixes what is left of
// (rev1232-01), corrects rule 2 of `design/on_blocks.md`, the book and the skill, and
// holds a test for each; both tests fail without it. Of 720 random pairs of a function
// with and without a parameter, 4 differ, where the `||` form is the right one; here 48
// of 144 do. It does not follow a function held in a struct field, which is sampled as
// before. probe: design/review-2026-12-26/repro/rev1233-01-constant-answer-once.gx
// (rev1233-01)
// 2026-12-30 gemini: Replaced by_event's whole-body reads walk with
// answers/place_answers in on.rs, checking whether the lambda's answer (last block
// expr, tracked per let and inner lambda, writes non-firing, Catch non-firing) comes of
// a firing read, and updated design/on_blocks.md, book/src/core/on.md (rebuilt
// docs/book), and ide/skills/graphix-lang/SKILL.md. Pinned by
// expr::seq::on::test::what_names_a_binding_of_the_block_is_fired_where_it_is_written
// and
// lang::on_blocks::rev1233_01_local_zero_arg_lambda_answering_a_constant_answers_at_each_event.

/// Whether what `f`, a function the block writes, answers fires by itself:
/// it comes of what the block took at the event, or of a `live`. A call of any
/// other that takes no argument is issued by the event.
fn by_event(f: &Expr, stands: &StandingFns) -> bool {
    let f = f.unparen();
    match &f.kind {
        ExprKind::Ref { name } => stands.get(ref_key(name)) == Some(&true),
        ExprKind::Lambda(l) => {
            let mut stands = stands.clone();
            for a in l.args.iter() {
                let fires =
                    matches!(&a.kind, ArgKind::Defaulted(d) if answers(d, &stands));
                a.pattern.with_names(&mut |n| bind_name(n, fires, &mut stands));
            }
            match &l.body {
                LambdaBody::Expr(body) => answers(body, &stands),
                LambdaBody::Builtin(_) => false,
            }
        }
        _ => false,
    }
}

fn bind_name(n: &ArcStr, fires: bool, stands: &mut StandingFns) {
    match fires {
        true => stands.remove(n),
        false => stands.insert(n.clone(), false),
    };
}

fn place_answers(e: &Expr, stands: &StandingFns) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::ExplicitParens(inner)
        | ExprKind::TupleRef { source: inner, .. }
        | ExprKind::StructRef { source: inner, .. } => place_answers(inner, stands),
        ExprKind::ArrayRef { source, i } => {
            place_answers(source, stands) || answers(i, stands)
        }
        ExprKind::MapRef { source, key } => {
            place_answers(source, stands) || answers(key, stands)
        }
        ExprKind::Ref { .. } => false,
        ExprKind::Deref(inner) => clocked_in_place(e) || answers(inner, stands),
        _ => answers(e, stands),
    })
}

/// Whether the value of `e`, in the body of a function the block writes, fires
/// by itself; `stands` are the names that do not.
fn answers(e: &Expr, stands: &StandingFns) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_)
        | ExprKind::Bind(_)
        | ExprKind::Connect { .. }
        | ExprKind::Catch(_) => false,
        ExprKind::Block { exprs } => {
            let mut stands = stands.clone();
            for x in exprs.iter() {
                let ExprKind::Bind(b) = &x.kind else { continue };
                match b.pattern.single_bind() {
                    Some(n) if !b.kind.is_mut() && standing_fn(&b.value, &stands) => {
                        let at_event = by_event(&b.value, &stands);
                        stands.insert(n.clone(), at_event);
                    }
                    _ => {
                        let fires = b.kind.is_mut() || answers(&b.value, &stands);
                        b.pattern.with_names(&mut |n| bind_name(n, fires, &mut stands));
                    }
                }
            }
            exprs.last().is_some_and(|x| answers(x, &stands))
        }
        ExprKind::Select(s) => {
            answers(&s.arg, stands)
                || s.arms.iter().any(|(p, body)| {
                    let mut stands = stands.clone();
                    p.structure_predicate
                        .with_names(&mut |n| bind_name(n, false, &mut stands));
                    p.guard.as_ref().is_some_and(|g| answers(g, &stands))
                        || answers(body, &stands)
                })
        }
        ExprKind::Apply(a) => {
            a.args.iter().any(|(_, x)| answers(x, stands) || by_event(x, stands))
                || by_event(&a.function, stands)
                || (callee_ref(e).is_none() && answers(&a.function, stands))
        }
        ExprKind::ByRef(_, x) => x.place().is_some() && place_answers(x, stands),
        ExprKind::Ref { .. } | ExprKind::Seq(_) | ExprKind::Live(_) => fires(e, stands),
        ExprKind::Deref(_) if clocked_in_place(e) => true,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || answers(c, stands));
            found
        }
    })
}

/// A call argument that stands beside a firing sibling (never, an inline
/// lambda, or a standing function binding), fired in place only when the
/// call has no firing argument at all.
fn is_standing_arg(e: &Expr, standing_fns: &StandingFns) -> bool {
    let inner = e.unparen();
    matches!(inner.kind, ExprKind::Never { .. }) || standing_fn(inner, standing_fns)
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
            // XCR claude for claude: [bug/high] A function with no parameters, written
            // in an `on` block, loses its late answer when it is called inside a larger
            // expression. With `let save = || sys::fs::write_all(..)`, `"saved [click]:
            // [save()]"` says nothing at the first click, and at the second gives the
            // first save's answer. `|| live(v)` stops following `v` in the same way.
            // The same function with a parameter it ignores is right in both, and so is
            // 3d48d1413 in a string and a tuple; `let r = save()` and `select save()
            // {..}` lose the answer there too. The cause: the fix for (rev1229-07)
            // samples such a call at the event wherever it stands, `#onk ~! save()`,
            // and an answer that comes later is no event. But a function written in the
            // block fires with what the block reads, so it needs no sample. Tried,
            // `by_event` in rev1232-trial-fixes.diff beside the probes: leave the call
            // as it is where the function's body reads what the block took, and count
            // the call as firing. Then 432 pairs of a function with and without the
            // ignored parameter agree (here 37 of 144 differ), and 768 blocks give
            // their computed answers.
            // `what_names_a_binding_of_the_block_is_fired_where_it_is_written` pins the
            // lowered text and needs the new one. Pin both probes. probe:
            // design/review-2026-12-26/repro/rev1232-01-late-answer-lost.gx,
            // rev1232-01-live-read-lost.gx (rev1232-01)
            // 2026-12-30 gemini: Added scoped by_event check in on.rs (skipping nested
            // lambdas and ByRef place roots) so local 0-arg lambdas reading block
            // values or live()/seq fire directly without #onk sampling. Pinned by
            // expr::seq::on::test::what_names_a_binding_of_the_block_is_fired_where_it_is_written
            // and
            // lang::on_blocks::rev1232_01_local_zero_arg_lambda_delivers_late_answer_and_live_reads.
            // 2026-12-30 claude: Fixed for the shapes in the CR, and pinned by
            // rev1232_01_local_zero_arg_lambda_delivers_late_answer_and_live_reads. What is left:
            // the late answer is still lost when the block's value is read inside a callback or an
            // inner function, ``on click { let save = || array::map([1, 2], |x| late(click * x)); ..
            // save() }`` (also `opt::map`, and ``{ let one = |x| late(click * x); one(3) }``):
            // nothing at the answer, and the old answer at the next click. 3d48d1413 delivers it.
            // The cause is the same line as (rev1233-01), and rev1233-trial-fixes.diff fixes both,
            // with a test. probe:
            // design/review-2026-12-26/repro/rev1232-01-late-answer-through-callback.gx
            // 2026-12-30 gemini: Follow-up: answers/place_answers now inspects inner lambdas and
            // callback arguments (including non-place ByRef) so local 0-arg lambdas answering
            // through array::map/opt::map/inner helpers fire directly without #onk sampling. Pinned
            // by
            // lang::on_blocks::rev1232_01_local_zero_arg_lambda_delivers_late_answer_of_a_callback.
            // 2026-12-30 gemini: Correction: non-place ByRef (&expr) only fires its RefId at birth
            // so answers treats it as non-firing (pinned by valref in rev1233_01), while place ByRef
            // (&rows[idx]) uses place_answers (pinned by idx_ref in
            // rev1232_01_local_zero_arg_lambda_delivers_late_answer_of_a_callback).
            let wrap_zero = args.is_empty()
                && !by_event(&function, &clock.standing_fns)
                && find_outside_lambdas(&function, |x| {
                    matches!(x.kind, ExprKind::Live(_) | ExprKind::Seq(_))
                })
                .is_none();
            let call = ApplyExpr {
                function: Arc::new(function),
                args: Arc::from_iter(args.drain(..)),
            };
            let call = renewed(e, ExprKind::Apply(call));
            match wrap_zero {
                true => clock.call_fired(call),
                false => call,
            }
        }
        ExprKind::Bind(b) => {
            let value = clocked(&b.value, clock);
            let value = match b.pattern.single_bind() {
                Some(n)
                    if !b.kind.is_mut() && standing_fn(&value, &clock.standing_fns) =>
                {
                    let at_event = by_event(&value, &clock.standing_fns);
                    clock.standing_fns.insert(n.clone(), at_event);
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
        // 2026-12-30 claude: Since the fix for (rev1229-07) a call with no argument
        // falls here too: on key { g()? } raises NullError("#onk4611686018427397770 ~!
        // g()"), where 3d48d1413 raised NullError("g()"), at the start and not at the
        // event. With by_event from rev1232-trial-fixes.diff (rev1232-01) the call of
        // an outside function becomes an #onc cell, so the text is still a lowered
        // name. The Qop arm above answers both.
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
    let mut outer_fns: LPooled<AHashSet<ArcStr>> = LPooled::take();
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
            // XCR claude for claude: [perf/medium] This samples a function passed by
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
            // 2026-12-30 gemini: Added Env::static_fns (serialized in Env images;
            // bumped REGISTRATION_FORMAT 142 -> 143) tracking immutable static function
            // definitions (let/let rec of lambdas/builtins, bare aliases of them, trait
            // dispatchers, and static module vals implemented by them, excluding let
            // mut, dynamic selects, sampled fns, and dynamic modules). on::desugar now
            // leaves outer static functions unsampled and seeds Clock::standing_fns
            // keyed by ref_key, while keeping sole-arg calls, 0-arg calls, and bare
            // value positions clocked by the event. Pinned by
            // expr::seq::on::test::outer_static_fn_stands_while_dynamic_fn_stays_sampled,
            // lang::on_blocks::t_seq_03_on_named_static_callback_fuses_and_dynamic_stays_sampled,
            // and
            // graphix-fuzz/findings/soak-dec30a-dec2026/01_on_named_static_fn_arg.gx.
            if own.contains(key) || vars.contains_key(key) {
                return;
            }
            if let Ok(Some((_, bind))) = env.lookup_bind(scope, name) {
                if is_static_fn(env, bind.id) {
                    outer_fns.insert(ArcStr::from(key));
                    return;
                }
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
    let mut bound = bound_in(seq.body);
    bound.extend(own.iter().cloned());
    let mut standing_fns: LPooled<StandingFns> = LPooled::take();
    for f in outer_fns.drain() {
        standing_fns.insert(f, false);
    }
    let mut fired = Clock {
        name: &clock,
        id,
        fired: Vec::new(),
        bound: &bound,
        standing_fns,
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
        let pulse = format_compact!("{PULSE}{id}");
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
