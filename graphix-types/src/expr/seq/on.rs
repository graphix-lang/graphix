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

// XCR gemini for gemini: [bug/high] `names_declared` checks `ExprKind::Construct`,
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
// 2026-12-13 gemini: Forbidden declarations (use, mod, type, trait, impl) outside
// lambdas in on::refuse per Simplification 2, deleting
// Clock::declares_below/names_declared/has_type_ref and blessing finding
// 06_on_block_nested_typedef_not_hoisted; pinned by
// on::test::on_refuses_all_declarations_outside_lambdas and
// lang::on_blocks::{on_block_nested_typedef_in_block_wrapped_cast_refused,
// on_block_typedef_inside_lambda_is_allowed}.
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

// XCR gemini for gemini: [bug/critical] `on` blocks leave named functions (both outer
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
// 2026-12-13 gemini: Sampled outer function bindings in value position in on::desugar,
// tracked standing_fns in Clock, added place_fires, and removed the inline_lambda
// exemption in root so functions, lambdas, and &place values are clocked in on blocks;
// pinned by on::test::on_clocks_any_fn_ref_and_preserves_byref_places and
// lang::on_blocks::on_clocks_function_and_ref_values.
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

// XCR claude for gemini: [bug/critical] `on::through` and `on::clocked` descend into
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
// 2026-12-13 gemini: Added map_place in on.rs and routed ExprKind::ByRef places
// through it in through, clocked, and clocked_derefs so &mut (*r)[0]/(*r).f/*r mutate
// the real referent rather than a sampled value; pinned by
// on::test::on_clocks_any_fn_ref_and_preserves_byref_places and
// lang::on_blocks::{on_place_through_deref_mutates_real_referent,
// on_place_through_deref_refuses_ill_typed_write,
// on_place_through_deref_refuses_mut_through_readonly}.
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
                    ExprKind::Bind(b) if b.rec => {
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
            ExprKind::Bind(b) if b.rec => {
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
        // XCR gemini for gemini: [bug/high] `on::through` rewrites `ExprKind::Deref`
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
        // 2026-12-13 gemini: Hoisted pure compound derefs over #ons/#ond cells
        // bottom-up in through, added clocked_derefs for lambdas in clocked, and ran
        // strip_live/names_read across both body and fired cells plus reverse
        // transitive used walk over hoisted derefs; pinned by
        // lang::on_blocks::on_compound_and_lambda_derefs_are_clocked.
        ExprKind::Lambda(_) => {
            let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
            clocked_derefs(e, clock.name, &mut locals)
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
        // XCR gemini for gemini: [bug/high] `on::clocked` has no arm for `ExprKind::Any`
        // and falls through to `map_children` without clocking its constant arguments.
        // Because `any` is non-strict and `fires(any(#ons_late, 0))` returns `true`,
        // constant arms in `on k { out <- any(late, 0) }` or `on k { any(v, 999) }`
        // stay unclocked: they fire at Cycle 0 before `k` ever fires and remain stale
        // on subsequent `k` events when the other arm is bottom, so the fallback never
        // fires on `k`. Handle `ExprKind::Any { args }` explicitly in `clocked` by
        // applying `root(clocked(arg, clock), clock)` to each arm. probe:
        // design/review-2026-12-12/repro/x-on-fresh-on-any-constant-not-clocked.gx
        // (x-on-fresh-04)
        // 2026-12-13 gemini: Added explicit ExprKind::Any arm in on::clocked rooting
        // each arm so constant arms in any(...) inside on blocks fire on the clock;
        // pinned by on::test::on_clocks_any_fn_ref_and_preserves_byref_places and
        // lang::on_blocks::on_any_constant_arms_are_clocked.
        ExprKind::Any { args } => {
            let args = Arc::from_iter(args.iter().map(|a| {
                let a = clocked(a, clock);
                root(a, clock)
            }));
            renewed(e, ExprKind::Any { args })
        }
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
    // XCR gemini for gemini: [bug/high] `on::bound_in` omits `ExprKind::Trait` and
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
    // 2026-12-13 gemini: Forbidden declarations outside lambdas in on::refuse per
    // Simplification 2 and simplified bound_in with fold_outside_lambdas so hoisted
    // #onc cells can never cross local mod/trait/impl declarations; pinned by
    // on::test::on_refuses_all_declarations_outside_lambdas and
    // lang::on_blocks::on_block_nested_typedef_in_block_wrapped_cast_refused.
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
                ExprKind::Connect { name, at, deref: true, .. } => {
                    (name, at.get().unwrap_or(r.pos))
                }
                _ => return,
            };
            let key = ref_key(name);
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
    out.push(let_bind(pos, &clock, None, trigger.expr().clone()));
    if let SeqTrigger::Bind(b) = trigger {
        out.push(let_pat(pos, b.pattern.clone(), b.typ.clone(), r#ref(pos, &clock)))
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
        // declarations inside an on block outside lambdas are refused; inside a lambda they are allowed
        let e = refused(
            "on k { select k { 1 => { use m; a <- (1, |y| h(y)) }, _ => a <- 2 } }",
        );
        assert!(e.contains("a declaration is not allowed inside an on block"), "{e}");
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
        // Bare declaration inside `on` outside a lambda is refused.
        let bare = parse_one("on k { let v = { use m::*; step }; out <- v }").unwrap();
        let err = crate::expr::seq::desugar(&bare, &env, &root).unwrap_err();
        assert!(
            format!("{err:#}")
                .contains("a declaration is not allowed inside an on block"),
            "{err:#}"
        );
        // Inside a lambda, `use m::*;` keeps unrelated sampled reads intact.
        let e = parse_one("on k { let f = || { use m::*; step }; out <- f() }").unwrap();
        let lowered = crate::expr::seq::desugar(&e, &env, &root).unwrap();
        let text = crate::format_with_flags(PrintFlag::Lowered, || lowered.to_string());
        let sample = format_compact!("{SAMPLE}{}_0_step", e.id.inner());
        assert!(text.contains(&format!("use m::*; {sample}")), "{text}");
    }

    #[test]
    fn on_refuses_all_declarations_outside_lambdas() {
        for src in [
            "on k { use m::x; x }",
            "on k { type T = i64; 1 }",
            "on k { trait Foo { val g: fn(self) -> i64 }; 1 }",
            "on k { impl Foo for i64 {}; 1 }",
            "on k { select k { 1 => { type W = Abstract<i64>; 1 }, _ => 0 } }",
        ] {
            let err = refused(src);
            assert!(
                err.contains("a declaration is not allowed inside an on block"),
                "{src}: {err}"
            );
        }
    }

    #[test]
    fn on_clocks_any_fn_ref_and_preserves_byref_places() {
        // x-on-fresh-04: constant arms of `any` are clocked
        let l = lowered("on k { out <- any(late, 0) }");
        assert!(l.contains("let #onc_0 = #onk ~! 0;"), "{l}");
        assert!(l.contains("out <- any(late, #onc_0)"), "{l}");
        // x-on-fresh-03: lambda literals, local standing lambdas, and &place are clocked
        let l = lowered("on k { lit <- |x: i64| x + 1; cur <- &b }");
        assert!(l.contains("let #onc_0 = #onk ~! |x: i64| x + 1;"), "{l}");
        assert!(l.contains("lit <- #onc_0"), "{l}");
        assert!(l.contains("cur <- #onk ~! &b"), "{l}");
        let l = lowered("on k { let f = |x: i64| x + 1; bump(f); cb <- f }");
        assert!(l.contains("let f = |x: i64| x + 1;"), "{l}");
        assert!(l.contains("bump(#onk ~! f)"), "{l}");
        assert!(l.contains("cb <- #onk ~! f"), "{l}");
        // x-check-build-02: ByRef place roots through deref are NOT rewritten to #ond value copies
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        env.bind_variable(&root, "r", Type::Bottom, Default::default(), ori);
        let e = parse_one("on k { let s = &mut (*r)[0]; *s <- 5; 0 }").unwrap();
        let l = crate::expr::seq::desugar(&e, &env, &root).unwrap();
        let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string());
        assert!(!text.contains("#ond"), "ByRef place must not hoist *r to #ond: {text}");
        assert!(text.contains("&mut (*#ons"), "{text}");
    }
}
