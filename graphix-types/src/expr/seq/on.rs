//! AST-to-AST lowering of `on e { .. }` (`design/on_blocks.md`): a block
//! clocked to one event, with no machine. Every binding outside the block
//! that its text reads is taken as it stands when the event fires (`k ~!
//! v`), and what reads no variable is fired by the event, so a constant
//! acts once an event. Each is a cell ahead of the body: values latch as
//! they arrive, are released on the clock's pulse, and stand until the
//! next.

use super::*;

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
    /// A declaration (`use`, a type, a module) stands below the block's
    /// top level, where it is in force for nothing ahead of the body.
    declares_below: bool,
}

impl Clock<'_> {
    /// `constant` fired by the event: its cell, or a sample where it is
    /// written when it is not hoistable or names what no cell ahead of the
    /// body reaches (a function or local declaration the block defines).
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
        let needs_scope =
            self.declares_below && (!read.is_empty() || names_declared(&constant));
        if !reached || needs_scope {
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

/// Whether `t` names any type reference (`Type::Ref`), which a nested
/// `type` or `use` declaration in the block could define.
fn has_type_ref(t: &crate::typ::Type) -> bool {
    ensure_sufficient(|| match t {
        crate::typ::Type::Ref(_) => true,
        _ => t
            .try_for_each_child(&mut |c| match has_type_ref(c) {
                true => std::ops::ControlFlow::Break(()),
                false => std::ops::ControlFlow::Continue(()),
            })
            .is_break(),
    })
}

// CR gemini for gemini: [bug/high] `names_declared` checks `ExprKind::Construct`,
// `ExprKind::Trait`, `ExprKind::Impl`, and `Expr::map_written_types`, but omits
// `StructurePattern::Abstract` in lambda parameters, `Bind`, `Select`, and
// `SeqTrigger::Bind` patterns. When a nested block inside an `on` block declares a
// local abstract `type W = Abstract<i64>` and constructs a constant containing a lambda
// with an abstract pattern and no variable `Ref` (such as `{ check: |W(_)| 1 }`),
// `Clock::fired` hoists that constant into `#onc_N` above the inner block, either
// refusing valid code inside the inner block (`unknown type W`) or silently resolving
// `W(_)` to an outer shadowed nominal `W` and accepting an ill-typed match. Walk
// `StructurePattern` trees via `StructurePattern::for_each_sub` in `names_declared` and
// return `true` when any `StructurePattern::Abstract` is present. probe:
// design/review-2026-12-12/repro/t-expr-core-on-hoist-abstract-pattern.gx
// (t-expr-core-03)
// 2026-12-13 gemini: Eric ruled (2026-12-13): Language Simplification 2 — declarations
// (use, mod, type, trait, impl) are forbidden inside on bodies (outside lambdas).
/// Whether `e` mentions a type reference, constructor, trait, or impl
/// that a nested declaration below the block's top level could resolve.
fn names_declared(e: &Expr) -> bool {
    let mut found = false;
    e.fold((), &mut |(), x| {
        if found {
            return;
        }
        if matches!(
            x.kind,
            ExprKind::Construct { .. } | ExprKind::Trait(_) | ExprKind::Impl(_)
        ) {
            found = true;
            return;
        }
        let _ = x.map_written_types(&mut |t| {
            if has_type_ref(t) {
                found = true;
            }
            None
        });
    });
    found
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

// CR gemini for gemini: [bug/critical] `on` blocks leave named functions (both outer
// bindings and local `let` inline lambdas), lambda literals in `root`, `&place`
// references, and containers holding only those unclocked, and read written
// function-typed variables live between events. `on::desugar` excludes every outer
// binding where `is_function` holds from `#ons` sampling even in value position (`saved
// <- strategy` tracks writes between events), `fires` returns `true` for unsampled
// function refs, local `standing` lambda bindings, and `ExprKind::ByRef` place roots
// (so `cb <- settings`, `cur <- &b`, `bump(inc)`, and `bump(local_inc)` fire at Cycle 0
// before the event, never on the event, and never execute in select arms), and
// `standing` skips `inline_lambda` in `root` (leaving `lit <- |x| ...` unclocked too).
// Sample outer function bindings in value position (leaving only `callee_ref`
// unsampled), track non-firing function bindings and exclude `ByRef` place roots in
// `fires`, and clock `Lambda` values in `root`. probe:
// design/review-2026-12-12/repro/x-on-fresh-fn-and-ref-values-not-clocked.gx
// (x-on-fresh-03)
/// Whether anything in `e` fires by itself: a read of a variable, live or
/// not, a nested seq or on block. A call's function is where the call
/// resolves it, and a lambda literal is a value.
fn fires(e: &Expr) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Ref { .. } | ExprKind::Seq(_) | ExprKind::Live(_) => true,
        ExprKind::Lambda(_) => false,
        _ => {
            let callee = callee_ref(e);
            let mut found = false;
            e.for_each_child(&mut |c| {
                found = found || (!callee.is_some_and(|k| std::ptr::eq(k, c)) && fires(c))
            });
            found
        }
    })
}

/// A value the event has nothing to fire: a function, or no value.
fn standing(e: &Expr) -> bool {
    inline_lambda(e) || matches!(e.kind, ExprKind::Never { .. })
}

/// `e` fired by `clock` where nothing in it fires.
fn root(e: Expr, clock: &mut Clock) -> Expr {
    match fires(&e) || standing(&e) {
        true => e,
        false => clock.fired(e),
    }
}

// CR claude for gemini: [bug/critical] `on::through` and `on::clocked` descend into
// `ExprKind::ByRef` place chains and rewrite `ExprKind::Deref` roots (`&mut (*r)[0]`,
// `&mut (*r).f`, `&mut *r`) into synthetic value copies (`#ond_r` for sampled outer
// refs, `#onk ~! *lr` for local refs). Writes through the resulting reference silently
// mutate the temporary copy and never reach the real referent, and because the copy is
// a fresh unannotated local binding, `--check` unsoundly accepts wrong-typed writes
// (`*s <- "kiwi"` over `Array<i64>`) and `&mut` places taken through read-only `&`
// references. Handle `ExprKind::ByRef` over places in both `through` and `clocked`
// matching `seq::rewrite_place`, keeping `Deref` place roots untouched and sampling
// only inner pointer/index/key subexpressions. probe:
// design/review-2026-12-12/repro/x-check-build-on-place-through-deref.gx
// (x-check-build-02)
/// `e` with each read through a reference the block samples as that
/// read's own cell: the target's value at the event wherever the read
/// stands, in an arm that wakes between two events and in a lambda the
/// block writes, as a variable's is.
fn through(e: &Expr, targets: &AHashMap<ArcStr, ArcStr>) -> Expr {
    ensure_sufficient(|| {
        let target = match &e.kind {
            ExprKind::Deref(r) => simple_ref_name(r).and_then(|r| targets.get(&r)),
            _ => None,
        };
        match target {
            Some(cell) => renewed(e, ExprKind::Ref { name: ModPath::from([&**cell]) }),
            None => e.map_children(&mut |c| through(c, targets)),
        }
    })
}

/// `e` with what reads no variable fired by `clock` ([`Clock::fired`]):
/// each argument of a call that reads none, so every argument a call
/// takes is the event's, whichever the callee is driven by, and the value
/// of a connect, a `let`, a select's scrutinee and a block that nothing
/// fires. A function an argument is stands, and is fired only where the
/// call has nothing else to be issued by. A read through a reference the
/// block made follows its target, so it is taken at the event. A lambda
/// literal's body, a nested seq and what a `live` reads are their own.
fn clocked(e: &Expr, clock: &mut Clock) -> Expr {
    ensure_sufficient(|| match &e.kind {
        // CR gemini for gemini: [bug/high] `on::through` rewrites `ExprKind::Deref`
        // only when its operand is an unparenthesized `simple_ref_name` in `targets`,
        // missing parenthesized `*(r)`, double derefs `**rr`, struct/tuple field derefs
        // `*(s.r)` / `*s.p`, and local refs `let loc = &v; *loc`; `on::clocked` then
        // returns immediately on `ExprKind::Lambda(_)`. Consequently, any non-trivial
        // deref inside a lambda written in an `on` block is left completely unclocked
        // and reads its target live between events, violating `design/on_blocks.md`,
        // while outside lambdas those derefs stay inline `#onk ~! *...` instead of
        // hoisting to `#ond` cells and yield bottom in a `select live(..)` arm woken
        // between events. Unwrap parentheses and hoist pure deref expressions over
        // sampled cells into `#ond` cells in `through` (preserving `ExprKind::ByRef`
        // place roots), and clock remaining non-live derefs inside lambdas in
        // `clocked`. probe:
        // design/review-2026-12-12/repro/x-on-fresh-on-deref-compound-and-lambda.gx
        // (x-on-fresh-07)
        ExprKind::Lambda(_)
        | ExprKind::Seq(_)
        | ExprKind::Module { .. }
        | ExprKind::Live(_) => e.clone(),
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
                if !fires(arg) && !standing(arg) {
                    *arg = clock.fired(arg.clone())
                }
                issued |= fires(arg)
            }
            if !issued {
                for (_, arg) in args.iter_mut() {
                    if !matches!(arg.kind, ExprKind::Never { .. }) {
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
            let bind = BindExpr { value: root(value, clock), ..(**b).clone() };
            renewed(e, ExprKind::Bind(Arc::new(bind)))
        }
        ExprKind::Connect { name, at: written, value, deref } => {
            let value = clocked(value, clock);
            let value = Arc::new(root(value, clock));
            let kind = ExprKind::Connect {
                name: name.clone(),
                at: *written,
                value,
                deref: *deref,
            };
            renewed(e, kind)
        }
        ExprKind::Select(s) => {
            let arg = clocked(&s.arg, clock);
            let arg = Arc::new(root(arg, clock));
            let arms = Arc::from_iter(s.arms.iter().map(|(p, body)| {
                let mut p = p.clone();
                p.guard = p.guard.as_ref().map(|g| clocked(g, clock));
                (p, clocked(body, clock))
            }));
            renewed(e, ExprKind::Select(SelectExpr { arg, arms }))
        }
        ExprKind::Block { exprs } => {
            let exprs = clocked_stmts(exprs, clock);
            renewed(e, ExprKind::Block { exprs })
        }
        // CR gemini for gemini: [bug/high] `on::clocked` has no arm for `ExprKind::Any`
        // and falls through to `map_children` without clocking its constant arguments.
        // Because `any` is non-strict and `fires(any(#ons_late, 0))` returns `true`,
        // constant arms in `on k { out <- any(late, 0) }` or `on k { any(v, 999) }`
        // stay unclocked: they fire at Cycle 0 before `k` ever fires and remain stale
        // on subsequent `k` events when the other arm is bottom, so the fallback never
        // fires on `k`. Handle `ExprKind::Any { args }` explicitly in `clocked` by
        // applying `root(clocked(arg, clock), clock)` to each arm. probe:
        // design/review-2026-12-12/repro/x-on-fresh-on-any-constant-not-clocked.gx
        // (x-on-fresh-04)
        _ => e.map_children(&mut |c| clocked(c, clock)),
    })
}

/// The statements of one block, the last of which is its value.
fn clocked_stmts(stmts: &[Expr], clock: &mut Clock) -> Arc<[Expr]> {
    let last = stmts.len().saturating_sub(1);
    Arc::from_iter(stmts.iter().enumerate().map(|(i, x)| {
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
    }))
}

/// Every name a `let` or a select arm of `body` binds, and whether a
/// declaration stands below its top level.
fn bound_in(body: &[Expr]) -> (LPooled<AHashSet<ArcStr>>, bool) {
    // CR gemini for gemini: [bug/high] `on::bound_in` omits `ExprKind::Trait` and
    // `ExprKind::Impl` from `declares` and excludes top-level declarations via
    // `!std::ptr::eq(x, stmt)`, even though `on::desugar` emits all hoisted `#onc`
    // cells ahead of `body` (above top-level `mod` and `trait` declarations, which are
    // statement-ordered). Valid `on` blocks declaring a top-level `mod` or `trait` or a
    // nested `trait` (e.g. inside a select arm) hoist pure composite-wrapped lambdas
    // ahead of the declaration, failing compilation with `m::v not defined`, `trait Foo
    // used as a type above its declaration`, or `Foo::g not defined`, or silently
    // dispatching to an outer shadowed `trait Foo` and computing the wrong result.
    // Include `ExprKind::Trait` and `ExprKind::Impl` in `bound_in`'s declaration check
    // and block hoisting above top-level order-sensitive declarations (`mod`, `trait`,
    // `impl`) as well as nested declarations. probe:
    // design/review-2026-12-12/repro/t-seq-on-hoist-above-decl.sh (t-seq-10)
    // 2026-12-13 gemini: Eric ruled (2026-12-13): Language Simplification 2 —
    // declarations (use, mod, type, trait, impl) are forbidden inside on bodies
    // (outside lambdas), eliminating hoisting past local traits/impls.
    let declares = |x: &Expr| {
        matches!(
            x.kind,
            ExprKind::Use { .. } | ExprKind::TypeDef(_) | ExprKind::Module { .. }
        )
    };
    let mut bound: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut declares_below = false;
    for stmt in body {
        stmt.fold((), &mut |(), x| {
            declares_below |= declares(x) && !std::ptr::eq(x, stmt);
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
    (bound, declares_below)
}

/// Every name `e` reads as a variable or writes through, by its key.
fn names_read(e: &Expr, out: &mut AHashSet<ArcStr>) {
    e.fold((), &mut |(), x| {
        if let ExprKind::Ref { name } | ExprKind::Connect { name, deref: true, .. } =
            &x.kind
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
    // what the block makes itself, the event it is clocked by, and the
    // functions it names are no samples
    let mut own: LPooled<AHashSet<ArcStr>> = fn_names(seq.body, env, scope);
    match trigger {
        SeqTrigger::Bind(b) => b.pattern.with_names(&mut |n| {
            own.insert(n.clone());
        }),
        SeqTrigger::Expr(e) => own.extend(simple_ref_name(e.unparen())),
    }
    let mut vars: LPooled<IndexMap<ArcStr, Expr>> = LPooled::take();
    for stmt in seq.body.iter() {
        captured(stmt, false, &mut |r| {
            let (name, at_pos) = match &r.kind {
                ExprKind::Ref { name } => (name, r.pos),
                ExprKind::Connect { name, at, deref: true, .. } => {
                    (name, at.get().unwrap_or(r.pos))
                }
                _ => return,
            };
            let key = ref_key(name);
            let outer = !own.contains(key)
                && !vars.contains_key(key)
                && matches!(env.lookup_bind(scope, name),
                    Ok(Some((_, bind))) if !is_function(env, bind));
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
    let body: LPooled<Vec<Expr>> = body.iter().map(|x| through(x, &targets)).collect();
    let (bound, declares_below) = bound_in(seq.body);
    let mut fired =
        Clock { name: &clock, id, fired: Vec::new(), bound: &bound, declares_below };
    let body = clocked_stmts(&body, &mut fired);
    let body: LPooled<Vec<Expr>> = body.iter().map(strip_live).collect();
    // a name every read of which the block shadows takes no sample
    let mut used: LPooled<AHashSet<ArcStr>> = LPooled::take();
    body.iter().for_each(|x| names_read(x, &mut used));
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    out.push(let_bind(pos, &clock, None, trigger.expr().clone()));
    if let SeqTrigger::Bind(b) = trigger {
        out.push(let_pat(pos, b.pattern.clone(), b.typ.clone(), r#ref(pos, &clock)))
    }
    for (cell, read) in samples.drain(..) {
        let target = &targets[&cell];
        let through = used.contains(target);
        if used.contains(&cell) || through {
            let pos = read.pos;
            out.push(let_bind(pos, &cell, None, at(&clock, read)));
            if through {
                let read = ExprKind::Deref(Arc::new(r#ref(pos, &cell))).to_expr(pos);
                out.push(let_bind(pos, target, None, at(&clock, read)))
            }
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
mod test {
    use super::*;
    use crate::{PrintFlag, expr::parser::parse_one};

    fn lowered(src: &str) -> String {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = desugar(
            &Parts {
                spec: &e,
                trigger: match &e.kind {
                    ExprKind::Seq(s) => s.trigger.as_ref(),
                    _ => panic!("{src} is no on block"),
                },
                abort: None,
                flush: None,
                body: match &e.kind {
                    ExprKind::Seq(s) => &s.body,
                    _ => unreachable!(),
                },
            },
            &Env::default(),
            &ModPath::root(),
        )
        .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        // the clock and the fired constants without the block's id
        let clock = format_compact!("{CLOCK}{}", e.id.inner());
        let fired = format_compact!("{FIRED}{}", e.id.inner());
        crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
            .replace(clock.as_str(), CLOCK)
            .replace(fired.as_str(), FIRED)
    }

    fn refused(src: &str) -> String {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let err = crate::expr::seq::desugar(&e, &Env::default(), &ModPath::root())
            .expect_err(src);
        format!("{err:#}")
    }

    /// A connect, a `let`, a select's scrutinee and a block that read no
    /// variable are fired by the event, each as a cell ahead of the body.
    #[test]
    fn what_reads_no_variable_is_fired_by_the_event() {
        let l = lowered("on k { x <- 0; let n = 5; select true { _ => y <- n }; `Stop }");
        assert!(
            l.starts_with(
                "{ let #onk = k; let #onc_0 = #onk ~! 0; let #onc_1 = #onk ~! 5; \
                 let #onc_2 = #onk ~! true; let #onc_3 = #onk ~! `Stop; x <- #onc_0; \
                 let n = #onc_1; select #onc_2 { _ => y <- n }; #onc_3 }"
            ),
            "{l}"
        );
    }

    /// A constant in an arm is a cell ahead of the body too, so it stands
    /// in an arm that wakes between two events, as a read does.
    #[test]
    fn a_constant_in_an_arm_is_a_cell_ahead_of_the_body() {
        let l = lowered(
            "on k { select live(y) { 4 => { let s = 7; a <- f(s, 8) }, _ => a <- 9 } }",
        );
        assert!(l.contains("let #onc_0 = #onk ~! 7; let #onc_1 = #onk ~! 8;"), "{l}");
        assert!(l.contains("let #onc_2 = #onk ~! 9;"), "{l}");
        assert!(
            l.ends_with("select y { 4 => { let s = #onc_0; a <- f(s, #onc_1) }, _ => a <- #onc_2 } }"),
            "{l}"
        );
    }

    /// Calls, local-binding references, and nested declarations stay in place
    /// rather than hoisting ahead of the body; pure constants still hoist.
    #[test]
    fn what_names_a_binding_of_the_block_is_fired_where_it_is_written() {
        let l =
            lowered("on k { let z = || 5; a <- f(z(), k); b <- z(); c <- g(); d <- 7 }");
        assert!(l.contains("let #onc_0 = #onk ~! 7;"), "{l}");
        assert!(!l.contains("#onc_1"), "{l}");
        assert!(l.contains("a <- f(#onk ~! z(), k)"), "{l}");
        assert!(l.contains("b <- #onk ~! z()"), "{l}");
        assert!(l.contains("c <- #onk ~! g()"), "{l}");
        assert!(l.ends_with("d <- #onc_0 }"), "{l}");
        // a declaration below the top level keeps references to it inline
        let l = lowered(
            "on k { select k { 1 => { use m; a <- (1, |y| h(y)) }, _ => a <- 2 } }",
        );
        assert!(l.contains("a <- #onk ~! (1, |y| h(y))"), "{l}");
        assert!(l.contains("a <- #onc_0"), "{l}");
    }

    /// Side-effecting calls, raising `?`, failing ops, casts, indexing, and
    /// `&mut` cells inside arms stay inline instead of hoisting to `#onc_N`.
    #[test]
    fn fallible_and_stateful_expressions_are_not_hoisted_out_of_arms() {
        let l = lowered(
            r#"on k {
                select flag {
                    true => {
                        let a = boom();
                        let b = cast<i64>("bad")?;
                        let c = [1][5]?;
                        let d = 1 / 0;
                        let r = &mut 0;
                        out <- a + b + c + d + *r
                    },
                    false => out <- 42
                }
            }"#,
        );
        assert!(l.contains("let #onc_0 = #onk ~! 42;"), "{l}");
        assert!(!l.contains("#onc_1"), "only pure constant 42 may hoist: {l}");
        assert!(l.contains("let a = #onk ~! boom()"), "{l}");
        assert!(l.contains(r#"let b = #onk ~! cast<i64>("bad")?"#), "{l}");
        assert!(l.contains("let c = #onk ~! [1][5]?"), "{l}");
        assert!(l.contains("let d = #onk ~! 1 / 0"), "{l}");
        assert!(l.contains("let r = #onk ~! &mut 0"), "{l}");
        let l = lowered(
            "on k { select live(y) { 1 => a <- 5 % 3, 2 => a <- 10 / 2, \
             3 => a <- 10 % -3, 4 => a <- 1 / -1, _ => a <- 1 % 0 } }",
        );
        assert!(l.contains("let #onc_0 = #onk ~! 5 % 3;"), "{l}");
        assert!(l.contains("let #onc_1 = #onk ~! 10 / 2;"), "{l}");
        assert!(l.contains("let #onc_2 = #onk ~! 10 % -3;"), "{l}");
        assert!(!l.contains("#onc_3"), "fallible div/mod must stay inline: {l}");
        assert!(l.contains("a <- #onk ~! 1 / -1"), "{l}");
        assert!(l.contains("a <- #onk ~! 1 % 0"), "{l}");
    }

    /// A call none of whose arguments fires is issued by the event: each
    /// argument is, as a cell ahead of the body, and its result needs no
    /// second sample.
    #[test]
    fn a_call_over_constants_is_issued_by_the_event() {
        let l = lowered("on k { x <- f(1, \"a\"); g(x) }");
        assert!(l.contains("let #onc_0 = #onk ~! 1; let #onc_1 = #onk ~! \"a\";"), "{l}");
        assert!(l.contains("x <- f(#onc_0, #onc_1)"), "{l}");
        assert!(l.ends_with("g(x) }"), "{l}");
    }

    /// A constant a call takes beside an argument that fires is the
    /// event's too: which argument is written as a literal changes nothing
    /// a callee can see. A function an argument is stands.
    #[test]
    fn a_constant_beside_an_argument_that_fires_is_fired_too() {
        let l = lowered("on k { f(x, 1, |y| y) }");
        assert!(l.contains("let #onc_0 = #onk ~! 1;"), "{l}");
        assert!(l.ends_with("f(x, #onc_0, |y| y) }"), "{l}");
        let l = lowered("on k { f(|y| y) }");
        assert!(l.ends_with("f(#onk ~! |y| y) }"), "{l}");
    }

    /// A function is a value the event does not fire, and its body is its
    /// own; a nested block of either kind is its own too.
    #[test]
    fn a_function_and_a_nested_block_are_left_alone() {
        let l = lowered(
            "on k { let f = |x| x + 1; seq t { a <- 1 }; on j { b <- 2 }; f(3) }",
        );
        assert!(l.contains("let f = |x| x + 1"), "{l}");
        assert!(l.contains("seq t { a <- 1 }"), "{l}");
        assert!(l.contains("on j { b <- 2 }"), "{l}");
        assert!(l.contains("let #onc_0 = #onk ~! 3;"), "{l}");
        assert!(l.ends_with("f(#onc_0) }"), "{l}");
    }

    /// `on let` names the event's value, and `live` is read where it stands.
    #[test]
    fn the_event_is_named_and_live_is_stripped() {
        let l = lowered("on let (a, b) = e { x <- a; y <- live(b) }");
        assert!(
            l.starts_with("{ let #onk = e; let (a, b) = #onk; x <- a; y <- b }"),
            "{l}"
        );
    }

    #[test]
    fn a_catch_in_the_block_is_refused() {
        let e = refused("on k { catch(e) x <- e; f(k)? }");
        assert!(e.contains("catch is not allowed inside an on block"), "{e}");
    }

    #[test]
    fn glob_use_keeps_unrelated_samples_in_on_block() {
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        env.bind_variable(&root, "step", Type::Bottom, Default::default(), ori.clone());
        let m = ModPath::from(["m"]);
        env.lexical.modules.insert_cow(m.clone());
        env.bind_variable(&m, "len", Type::Bottom, Default::default(), ori);
        let e = parse_one("on k { let v = { use m::*; step }; out <- v }").unwrap();
        let lowered = crate::expr::seq::desugar(&e, &env, &root).unwrap();
        let text = crate::format_with_flags(PrintFlag::Lowered, || lowered.to_string());
        let sample = format_compact!("{SAMPLE}{}_0_step", e.id.inner());
        assert!(text.contains(&format!("use m::*; {sample}")), "{text}");
    }
}
