//! Seed mutation: parse a seed, apply 1..=N type-blind structural
//! mutations to its AST (transplant a donor subtree, swap a binary
//! operator within its class, push a literal toward an edge value,
//! create a shadowing rename, strip a type annotation), print it back
//! and hand it to the oracle, whose compile step is the validity filter.
//! The RNG is a seeded xorshift, so any run replays from its seed.

use graphix_compiler::expr::{
    BinOp, BindExpr, Expr, ExprKind, Origin, StructurePattern,
    parser::{self, parse_one},
};
use netidx_value::Value;
use triomphe::Arc;

/// Deterministic, replayable xorshift64 RNG.
pub struct Rng(u64);

impl Rng {
    /// The stream for `seed`, scrambled (splitmix64) so neighbouring
    /// seeds give unrelated streams.
    pub fn new(seed: u64) -> Self {
        let mut z = seed.wrapping_add(0x9E37_79B9_7F4A_7C15);
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^= z >> 31;
        Rng(if z == 0 { 1 } else { z })
    }

    pub fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        self.0 = x;
        x
    }

    pub fn below(&mut self, n: usize) -> usize {
        if n == 0 { 0 } else { (self.next_u64() % n as u64) as usize }
    }

    pub fn pick<'a, T>(&mut self, xs: &'a [T]) -> &'a T {
        &xs[self.below(xs.len())]
    }

    pub fn shuffle<T>(&mut self, xs: &mut [T]) {
        for i in (1..xs.len()).rev() {
            xs.swap(i, self.below(i + 1));
        }
    }
}

fn aslice(v: Vec<Expr>) -> Arc<[Expr]> {
    Arc::from_iter(v)
}

fn collect_preorder(e: &Expr, out: &mut Vec<Expr>) {
    out.push(e.clone());
    e.for_each_child(&mut |c| collect_preorder(c, out));
}

/// The canonical preorder as a flat clone list — index `i` here is the
/// same node [`replace`] addresses. Shared with `typemorph`'s site
/// enumeration.
pub(crate) fn preorder(e: &Expr) -> Vec<Expr> {
    let mut out = Vec::new();
    collect_preorder(e, &mut out);
    out
}

/// The top-level statements of a block `root`: each one's index, its
/// preorder index (`sizes` from [`sizes`]) and the statement; empty when
/// `root` is not a block. The one indexing [`replace`] and the site ids
/// agree on.
pub(crate) fn top_statements<'a>(
    root: &'a Expr,
    sizes: &[usize],
) -> Vec<(usize, usize, &'a Expr)> {
    let ExprKind::Block { exprs } = &root.kind else { return Vec::new() };
    let mut at = 1;
    exprs
        .iter()
        .enumerate()
        .map(|(si, e)| {
            let s = (si, at, e);
            at += sizes[at];
            s
        })
        .collect()
}

/// Rebuild `e` with the node at preorder index `target` replaced by
/// `repl`. `ctr` threads the running preorder index.
fn replace_at(e: &Expr, target: usize, ctr: &mut usize, repl: &Expr) -> Expr {
    let here = *ctr;
    *ctr += 1;
    if here == target {
        return repl.clone();
    }
    e.map_children(&mut |c| replace_at(c, target, ctr, repl))
}

const ARITH: &[BinOp] = &[BinOp::Add, BinOp::Sub, BinOp::Mul, BinOp::Div, BinOp::Mod];
const CHECKED: &[BinOp] = &[
    BinOp::CheckedAdd,
    BinOp::CheckedSub,
    BinOp::CheckedMul,
    BinOp::CheckedDiv,
    BinOp::CheckedMod,
];
const CMP: &[BinOp] =
    &[BinOp::Eq, BinOp::Ne, BinOp::Lt, BinOp::Gt, BinOp::Lte, BinOp::Gte];
const BOOLOP: &[BinOp] = &[BinOp::And, BinOp::Or];

/// If `e` is a binop, return a same-class swap with its operands.
fn try_swap_binop(e: &Expr, rng: &mut Rng) -> Option<ExprKind> {
    let ExprKind::BinOp { op, lhs, rhs } = &e.kind else { return None };
    let class = [ARITH, CHECKED, CMP, BOOLOP].into_iter().find(|c| c.contains(op))?;
    let others: Vec<BinOp> = class.iter().copied().filter(|o| o != op).collect();
    Some(ExprKind::BinOp { op: *rng.pick(&others), lhs: lhs.clone(), rhs: rhs.clone() })
}

/// If `e` is a numeric/bool constant, return an edge-value perturbation,
/// never the value it holds. A non-finite float has no literal, so it is
/// the quotient that computes it.
fn try_perturb_literal(e: &Expr, rng: &mut Rng) -> Option<ExprKind> {
    let ExprKind::Constant(v) = &e.kind else { return None };
    let computed = |rng: &mut Rng, t: &str| {
        let q = ["(T:1.0 / T:0.0)", "(T:-1.0 / T:0.0)", "(T:0.0 / T:0.0)"];
        let text = rng.pick(&q).replace('T', t);
        parser::parse_one(&text).ok().map(|e| e.kind.clone())
    };
    let cands: Vec<Value> = match v {
        Value::I64(_) => {
            [0, 1, -1, i64::MAX, i64::MIN, 2, 100, -100].map(Value::I64).into()
        }
        Value::U64(_) => [0u64, 1, u64::MAX, 2, 100].map(Value::U64).into(),
        Value::I32(_) => [0i32, 1, -1, i32::MAX, i32::MIN].map(Value::I32).into(),
        Value::U8(_) => [0u8, 1, 255, 100, 200].map(Value::U8).into(),
        Value::I8(_) => [0i8, 1, -1, i8::MAX, i8::MIN].map(Value::I8).into(),
        Value::I16(_) => [0i16, 1, -1, i16::MAX, i16::MIN].map(Value::I16).into(),
        Value::U16(_) => [0u16, 1, u16::MAX].map(Value::U16).into(),
        Value::U32(_) => [0u32, 1, u32::MAX].map(Value::U32).into(),
        Value::V32(_) => [0u32, 1, u32::MAX].map(Value::V32).into(),
        Value::V64(_) => [0u64, 1, u64::MAX].map(Value::V64).into(),
        Value::Z32(_) => [0i32, 1, -1, i32::MAX, i32::MIN].map(Value::Z32).into(),
        Value::Z64(_) => [0i64, 1, -1, i64::MAX, i64::MIN].map(Value::Z64).into(),
        // the longest duration that prints back
        Value::Duration(_) => {
            use std::time::Duration;
            [
                Duration::ZERO,
                Duration::from_nanos(1),
                Duration::from_secs(u32::MAX as u64),
            ]
            .map(Value::from)
            .into()
        }
        Value::F64(_) if rng.below(3) == 0 => return computed(rng, "f64"),
        Value::F64(_) => [0.0, 1.0, -1.0, f64::MAX, 5e-324].map(Value::F64).into(),
        Value::F32(_) if rng.below(3) == 0 => return computed(rng, "f32"),
        Value::F32(_) => [0.0f32, 1.0, -1.0, f32::MAX].map(Value::F32).into(),
        Value::Bool(b) => vec![Value::Bool(!b)],
        _ => return None,
    };
    let cands: Vec<Value> = cands.into_iter().filter(|c| c != v).collect();
    (!cands.is_empty()).then(|| ExprKind::Constant(rng.pick(&cands).clone()))
}

/// If `e` is a block with ≥2 simple binds, rename a later one to an
/// earlier one's name, creating a shadow. Type-blind.
fn try_shadow_rename(e: &Expr, rng: &mut Rng) -> Option<ExprKind> {
    let exprs = match &e.kind {
        ExprKind::Block { exprs } => exprs,
        _ => return None,
    };
    let binds: Vec<usize> = exprs
        .iter()
        .enumerate()
        .filter_map(|(i, ex)| match &ex.kind {
            ExprKind::Bind(b) if matches!(&b.pattern, StructurePattern::Bind(_)) => {
                Some(i)
            }
            _ => None,
        })
        .collect();
    if binds.len() < 2 {
        return None;
    }
    let i = rng.below(binds.len() - 1);
    let j = i + 1 + rng.below(binds.len() - 1 - i);
    let name = match &exprs[binds[i]].kind {
        ExprKind::Bind(b) => match &b.pattern {
            StructurePattern::Bind(n) => n.clone(),
            _ => unreachable!(),
        },
        _ => unreachable!(),
    };
    let new_exprs: Vec<Expr> = exprs
        .iter()
        .enumerate()
        .map(|(k, ex)| match &ex.kind {
            ExprKind::Bind(b) if k == binds[j] => Expr::new(
                ExprKind::Bind(Arc::new(BindExpr {
                    rec: b.rec,
                    pattern: StructurePattern::Bind(name.clone()),
                    typ: b.typ.clone(),
                    value: b.value.clone(),
                })),
                ex.pos,
            ),
            _ => ex.clone(),
        })
        .collect();
    Some(ExprKind::Block { exprs: aslice(new_exprs) })
}

/// If `e` is a lambda (or a bind of one), strip one type annotation:
/// a param constraint, the return type, or the bind's annotation.
/// Type-blind.
fn try_strip_annotation(e: &Expr, rng: &mut Rng) -> Option<ExprKind> {
    match &e.kind {
        ExprKind::Bind(b) if b.typ.is_some() && rng.below(2) == 0 => {
            Some(ExprKind::Bind(Arc::new(BindExpr {
                rec: b.rec,
                pattern: b.pattern.clone(),
                typ: None,
                value: b.value.clone(),
            })))
        }
        ExprKind::Lambda(l) => {
            let annotated: Vec<usize> = l
                .args
                .iter()
                .enumerate()
                .filter_map(|(i, a)| a.constraint.is_some().then_some(i))
                .collect();
            let strip_ret = l.rtype.is_some();
            if annotated.is_empty() && !strip_ret {
                return None;
            }
            let mut nl = (**l).clone();
            if strip_ret && (annotated.is_empty() || rng.below(2) == 0) {
                nl.rtype = None;
            } else {
                let i = annotated[rng.below(annotated.len())];
                let mut args: Vec<_> = l.args.iter().cloned().collect();
                args[i].constraint = None;
                nl.args = Arc::from_iter(args);
            }
            Some(ExprKind::Lambda(Arc::new(nl)))
        }
        _ => None,
    }
}

/// Wrap a value-position expression in a definition position (labeled
/// default called without the label, function body, or nested lambda) so
/// check-vs-build covers instantiation from a definition's table.
fn try_wrap_position(e: &Expr, rng: &mut Rng) -> Option<ExprKind> {
    if matches!(
        e.kind,
        ExprKind::Bind(_)
            | ExprKind::Connect { .. }
            | ExprKind::Use { .. }
            | ExprKind::Module { .. }
            | ExprKind::TypeDef(_)
            | ExprKind::Trait(_)
            | ExprKind::Impl(_)
            | ExprKind::Catch(_)
            | ExprKind::NoOp
    ) {
        return None;
    }
    let body = e.to_string();
    let wrapped = match rng.below(3) {
        0 if rng.below(2) == 0 => {
            format!("{{ let tm_f = |#tm_d = ({body}), tm_x: i64| tm_x; tm_f(i64:0) }}")
        }
        0 => format!("{{ let tm_f = |#tm_d = ({body}), tm_x: i64| tm_d; tm_f(i64:0) }}"),
        1 => format!("{{ let tm_f = |tm_x: i64| ({body}); tm_f(i64:0) }}"),
        _ => format!(
            "{{ let tm_f = |tm_a: i64| {{ let tm_g = |tm_b: i64| ({body}); tm_g(i64:0) }}; tm_f(i64:0) }}"
        ),
    };
    parse(&wrapped).map(|p| p.kind.clone())
}

/// Apply one random mutation to `prog`, drawing transplant donors from
/// `donor_nodes` (a flat preorder pool of subtrees from the seed corpus).
pub fn mutate_once(prog: &Expr, donor_nodes: &[Expr], rng: &mut Rng) -> Expr {
    let nodes = preorder(prog);
    let total = nodes.len();
    for _ in 0..4 {
        let target = rng.below(total);
        let node = &nodes[target];
        let kind = match rng.below(5) {
            0 => try_swap_binop(node, rng),
            1 => try_perturb_literal(node, rng),
            2 => try_shadow_rename(node, rng),
            3 => try_strip_annotation(node, rng),
            _ => try_wrap_position(node, rng),
        };
        if let Some(k) = kind {
            let repl = Expr::new(k, node.pos);
            let mut ctr = 0;
            return replace_at(prog, target, &mut ctr, &repl);
        }
    }
    let target = rng.below(total);
    let donor = if donor_nodes.is_empty() {
        nodes[rng.below(total)].clone()
    } else {
        rng.pick(donor_nodes).clone()
    };
    let mut ctr = 0;
    replace_at(prog, target, &mut ctr, &donor)
}

/// Parse `seed`, apply 1..=`max_muts` mutations and return the mutated
/// text. Every intermediate must still parse; type validity is the
/// oracle's job. `None` if the seed itself doesn't parse.
pub fn mutate_program(
    seed: &str,
    donor_nodes: &[Expr],
    rng: &mut Rng,
    max_muts: usize,
) -> Option<String> {
    let mut expr = parse_body(seed)?;
    let n = 1 + rng.below(max_muts);
    let mut applied = 0;
    let mut tries = 0;
    while applied < n && tries < n * 4 {
        tries += 1;
        let cand = mutate_once(&expr, donor_nodes, rng);
        let text = cand.to_string();
        // Keep only syntactically-valid intermediates; if a mutation
        // produces unparseable text, retry from the current expr (the
        // mutate-deep "cross the valley" loop).
        if parse_one(&text).is_ok() {
            expr = cand;
            applied += 1;
        }
    }
    if applied == 0 {
        return None;
    }
    Some(expr.to_string())
}

/// Wrapper-aware mutation: the schedule header, callable header and file
/// sections are split off before the AST round-trip (which drops
/// comments) and reattached verbatim; only the main body mutates. A
/// scheduled seed may also get a schedule op, alone or alongside.
pub fn mutate_wrapper(
    seed: &str,
    donor_nodes: &[Expr],
    rng: &mut Rng,
    max_muts: usize,
) -> Option<String> {
    let (mut sched, body) = crate::schedule::Schedule::parse(seed).ok()?;
    let (cspec, body_owned) = crate::callable::CallSpec::parse(&body).ok()?;
    let (body, files) = crate::files::split(&body_owned).ok()?;
    let sched_op = !sched.epochs.is_empty() && rng.below(100) < 40;
    let body_only_keep = sched_op && rng.below(100) < 50;
    let new_body = if body_only_keep {
        body.trim().to_string()
    } else {
        mutate_program(body, donor_nodes, rng, max_muts)?
    };
    if sched_op {
        mutate_schedule(&mut sched, rng);
    }
    let text = sched.render(&crate::files::render(&new_body, &files));
    Some(match &cspec {
        Some(c) => c.render(&text),
        None => text,
    })
}

/// One schedule op. Epoch structure stays valid by construction; caps
/// are left alone (shrinking them is the minimizer's business).
fn mutate_schedule(s: &mut crate::schedule::Schedule, rng: &mut Rng) {
    use crate::schedule::Lit;
    let n = s.epochs.len();
    match rng.below(5) {
        0 => {
            let i = rng.below(n);
            let m = s.epochs[i].len();
            let v = &mut s.epochs[i][rng.below(m)].1;
            *v = match *v {
                Lit::I64(_) => Lit::I64([0, 1, -1, i64::MAX, i64::MIN][rng.below(5)]),
                Lit::F64(_) => Lit::F64(
                    [
                        0.0,
                        -0.0,
                        1.0,
                        f64::NAN,
                        f64::INFINITY,
                        f64::NEG_INFINITY,
                        f64::MIN_POSITIVE,
                    ][rng.below(7)],
                ),
                Lit::Bool(b) => Lit::Bool(!b),
            };
        }
        // remove an epoch, unless it is the last to carry some input
        1 => {
            let i = rng.below(n);
            let sole = s.epochs[i].iter().any(|(name, _)| {
                !s.epochs
                    .iter()
                    .enumerate()
                    .any(|(j, ep)| j != i && ep.iter().any(|(other, _)| other == name))
            });
            if !sole {
                s.epochs.remove(i);
            }
        }
        // duplicate an epoch in place
        2 => {
            let i = rng.below(n);
            let ep = s.epochs[i].clone();
            s.epochs.insert(i, ep);
        }
        3 => {
            if n >= 2 {
                let i = rng.below(n - 1);
                s.epochs.swap(i, i + 1);
            }
        }
        _ => {
            if let Some(last) = s.epochs.last().cloned() {
                s.epochs.push(last);
                let i = s.epochs.len() - 1;
                let m = s.epochs[i].len();
                let v = &mut s.epochs[i][rng.below(m)].1;
                *v = match *v {
                    Lit::I64(x) => Lit::I64(x.wrapping_add(1)),
                    Lit::F64(x) => Lit::F64(x + 1.0),
                    Lit::Bool(b) => Lit::Bool(!b),
                };
            }
        }
    }
}

/// AST shape signature for ring admission: an order-independent hash
/// over (node kind, child arity) pairs, the node count, and whether the
/// tree contains a lambda, select or application. Headers and file
/// sections are split off first. `None` = unparseable.
pub fn shape_stats(prog: &str) -> Option<(u64, usize, bool)> {
    let (_, body) = crate::schedule::Schedule::parse(prog).ok()?;
    let (body, _) = crate::files::split(&body).ok()?;
    let e = parse_body(body)?;
    let mut sig = 0u64;
    let mut nodes = 0usize;
    let mut interesting = false;
    fn walk(e: &Expr, sig: &mut u64, nodes: &mut usize, interesting: &mut bool) {
        use std::hash::{Hash, Hasher};
        *nodes += 1;
        if matches!(
            &e.kind,
            ExprKind::Lambda(_) | ExprKind::Select { .. } | ExprKind::Apply(_)
        ) {
            *interesting = true;
        }
        let mut arity = 0usize;
        e.for_each_child(&mut |_| arity += 1);
        // fixed keys: a child's signature means the same in the parent
        let mut h = std::hash::BuildHasher::build_hasher(
            &ahash::RandomState::with_seeds(1, 2, 3, 4),
        );
        std::mem::discriminant(&e.kind).hash(&mut h);
        arity.hash(&mut h);
        // order-independent, so a statement shuffle is not novel
        *sig = sig.wrapping_add(h.finish());
        e.for_each_child(&mut |c| walk(c, sig, nodes, interesting));
    }
    walk(&e, &mut sig, &mut nodes, &mut interesting);
    Some((sig, nodes, interesting))
}

pub fn donor_pool(seeds: &[&str]) -> Vec<Expr> {
    let mut pool = Vec::new();
    for s in seeds {
        if let Some(e) = parse_body(s) {
            collect_preorder(&e, &mut pool);
        }
    }
    pool
}

/// Parse an expression, or `None` if it doesn't parse.
pub fn parse(s: &str) -> Option<Expr> {
    parse_one(s).ok()
}

/// Parse a subject's body: one expression, or a statement sequence
/// as the block `Subject::parse` compiles it as.
pub fn parse_body(s: &str) -> Option<Expr> {
    let block = parse_items(s)?;
    match &block.kind {
        ExprKind::Block { exprs } if exprs.len() == 1 => Some(exprs[0].clone()),
        _ => Some(block),
    }
}

/// Parse a top-level item SEQUENCE — a `.gx` module section, which is
/// a run of statements rather than the single expression `parse` takes.
/// Returned as a block so one set of reduction machinery serves both;
/// render it back with [`render_items`], not `to_string`.
pub fn parse_items(s: &str) -> Option<Expr> {
    let items = parser::parse(Origin::unspecified(s)).ok()?;
    let pos = items.first()?.pos;
    Some(Expr::new(ExprKind::Block { exprs: items }, pos))
}

/// Render a [`parse_items`] block back to module-section text: the items
/// bare and semicolon-separated, NOT wrapped in the block braces
/// `to_string` would emit.
pub fn render_items(e: &Expr) -> String {
    match &e.kind {
        ExprKind::Block { exprs } => {
            exprs.iter().map(|e| e.to_string()).collect::<Vec<_>>().join(";\n")
        }
        _ => e.to_string(),
    }
}

/// Preorder subtree sizes: `sizes(e)[i]` is the node count rooted at
/// preorder index `i`, so `i..i + sizes[i]` is that node's extent. The
/// reducer needs it to tell INDEPENDENT targets apart — two reductions
/// compose only if neither sits inside the other.
pub fn sizes(e: &Expr) -> Vec<usize> {
    let mut out = Vec::new();
    size_at(e, &mut out);
    out
}

fn size_at(e: &Expr, out: &mut Vec<usize>) -> usize {
    let here = out.len();
    out.push(0);
    let mut n = 1;
    e.for_each_child(&mut |c| n += size_at(c, out));
    out[here] = n;
    n
}

/// Replace the node at preorder index `target` with `repl`.
pub fn replace(prog: &Expr, target: usize, repl: &Expr) -> Expr {
    let mut ctr = 0;
    replace_at(prog, target, &mut ctr, repl)
}

/// Candidate replacements for EVERY preorder target, in one walk —
/// `out[i]` is the list for the node at index `i`: each of its direct
/// children (hoist a sub-expression up), plus a few minimal constants
/// (collapse a whole computation to a literal). Type-blind — the
/// reducer keeps any candidate that still parses, still typechecks, and
/// reproduces the same divergence, so the oracle filters them.
pub fn reductions_all(prog: &Expr) -> Vec<Vec<Expr>> {
    preorder(prog)
        .iter()
        .map(|node| {
            let mut out = Vec::new();
            node.for_each_child(&mut |c| out.push(c.clone()));
            for v in [Value::I64(0), Value::F64(0.0), Value::Bool(true), Value::Null] {
                out.push(Expr::new(ExprKind::Constant(v), node.pos));
            }
            out
        })
        .collect()
}

/// Every droppable block statement: `(block's preorder index, position
/// in the block, the statement's OWN preorder index)`. Blocks with one
/// statement are skipped — dropping it empties the block.
///
///
/// Drops are keyed by the STATEMENT's preorder index, not the block's,
/// so a whole round of them composes: statements are disjoint.
pub fn statements(e: &Expr) -> Vec<(usize, usize, usize)> {
    let sz = sizes(e);
    let mut out = Vec::new();
    let mut ctr = 0;
    statements_at(e, &sz, &mut ctr, &mut out);
    out
}

fn statements_at(
    e: &Expr,
    sz: &[usize],
    ctr: &mut usize,
    out: &mut Vec<(usize, usize, usize)>,
) {
    let here = *ctr;
    *ctr += 1;
    if let ExprKind::Block { exprs } = &e.kind
        && exprs.len() >= 2
    {
        let mut idx = here + 1;
        for pos in 0..exprs.len() {
            out.push((here, pos, idx));
            idx += sz[idx];
        }
    }
    e.for_each_child(&mut |c| statements_at(c, sz, ctr, out));
}

/// Drop the statement at `pos` from the block at preorder index `at`.
/// Returns `prog` unchanged if that node isn't a block (the caller's
/// parse check still guards a drop that empties one).
pub fn drop_statement(prog: &Expr, at: usize, pos: usize) -> Expr {
    let nodes = preorder(prog);
    let Some(ExprKind::Block { exprs }) = nodes.get(at).map(|e| &e.kind) else {
        return prog.clone();
    };
    let kept: Vec<Expr> = exprs
        .iter()
        .enumerate()
        .filter(|(k, _)| *k != pos)
        .map(|(_, e)| e.clone())
        .collect();
    let block = Expr::new(ExprKind::Block { exprs: aslice(kept) }, nodes[at].pos);
    replace(prog, at, &block)
}

#[cfg(test)]
mod test {
    use super::*;

    const PROG: &str =
        "{let a = i64:1; let b = {let c = i64:2; c + a}; let d = [a, b]; a + b}";

    /// `sizes[i]` must be the extent of node `i` in the same preorder
    /// `replace` and `statements` index by.
    #[test]
    fn sizes_are_preorder_extents() {
        let e = parse(PROG).unwrap();
        let nodes = preorder(&e);
        let sz = sizes(&e);
        assert_eq!(sz.len(), nodes.len());
        for (i, n) in nodes.iter().enumerate() {
            let sub = preorder(n);
            assert_eq!(sz[i], sub.len(), "size at {i}");
            for (k, s) in sub.iter().enumerate() {
                assert_eq!(s.to_string(), nodes[i + k].to_string(), "extent {i}+{k}");
            }
        }
    }

    #[test]
    fn statement_targets_agree_with_drops() {
        let e = parse(PROG).unwrap();
        let nodes = preorder(&e);
        let stmts = statements(&e);
        assert_eq!(stmts.len(), 4 + 2); // outer block, inner block
        for (block, pos, stmt) in stmts {
            let ExprKind::Block { exprs } = &nodes[block].kind else {
                panic!("statement {stmt}'s block {block} is not a block")
            };
            assert_eq!(exprs[pos].to_string(), nodes[stmt].to_string());
            let mut want: Vec<String> = exprs.iter().map(|e| e.to_string()).collect();
            want.remove(pos);
            let after = preorder(&drop_statement(&e, block, pos));
            let ExprKind::Block { exprs } = &after[block].kind else { panic!() };
            let got: Vec<String> = exprs.iter().map(|e| e.to_string()).collect();
            assert_eq!(got, want);
        }
    }

    #[test]
    fn items_round_trip() {
        let src = "let a: i64 = i64:1;\nlet b = |x: i64| -> i64 x + a;\nb(a)";
        let e = parse_items(src).unwrap();
        assert!(matches!(&e.kind, ExprKind::Block { exprs } if exprs.len() == 3));
        assert!(parse_items(&render_items(&e)).is_some());
        // a section renders bare: no block braces
        assert!(!render_items(&e).starts_with('{'));
        let dropped = render_items(&drop_statement(&e, 0, 1));
        assert!(!dropped.contains("|x: i64|"));
        assert!(parse_items(&dropped).is_some());
    }

    #[test]
    fn reductions_cover_every_node() {
        let e = parse(PROG).unwrap();
        assert_eq!(reductions_all(&e).len(), preorder(&e).len());
    }

    #[test]
    fn wrap_position_produces_parseable_definition_wrappers() {
        let e = parse(PROG).unwrap();
        let mut rng = Rng::new(7);
        let mut seen = [false; 3];
        for _ in 0..64 {
            let kind = try_wrap_position(&e, &mut rng).expect("value expr wraps");
            let text = Expr::new(kind, e.pos).to_string();
            assert!(parse(&text).is_some(), "wrapper failed to reparse: {text}");
            if text.contains("#tm_d") {
                seen[0] = true;
            } else if text.contains("tm_b") {
                seen[2] = true;
            } else if text.contains("tm_x") {
                seen[1] = true;
            }
        }
        assert!(seen.iter().all(|&s| s), "missing wrapper kind: {seen:?}");
        let bind = parse_items("let x = i64:1; x").unwrap();
        let ExprKind::Block { exprs } = &bind.kind else { panic!() };
        assert!(try_wrap_position(&exprs[0], &mut rng).is_none());
    }
}
