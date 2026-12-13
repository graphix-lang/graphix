//! Metamorphic typecheck probes: take a program the checker accepts,
//! apply an acceptance-preserving transform, and check acceptance
//! again. A flip is a typechecker finding the differential oracle
//! cannot see.
//!
//! Transforms are `Expr -> Expr` on the parsed body, printed back
//! through the pretty printer; a candidate that fails to re-parse is
//! dropped and counted (`noparse`). Site indices are [`crate::mutate`]
//! preorder indices and transforms are deterministic in the body text,
//! so a `(kind, site)` id re-derives the same candidate in a fresh
//! process. Grades: parens-wrap and label-permute are sound (a flip is
//! a compiler bug); the rest are expected-preserving (a flip files for
//! triage).

use crate::mutate;
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{
    expr::{
        ApplyExpr, Arg, ArgKind, BindExpr, Expr, ExprKind, LambdaBody, LambdaExpr,
        ModPath, ModuleKind, Name, SeqExpr, SeqTrigger, SigKind, StructurePattern,
        TypeDefBody, TypeDefExpr, UseItem,
    },
    typ::{TVar, Type, TypeRef},
};
use poolshark::local::LPooled;
use std::collections::{HashMap, HashSet};
use triomphe::Arc;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TmKind {
    ParensWrap,
    BlockWrap,
    LetExtract,
    LetInline,
    StmtPermute,
    AliasSwap,
    LabelPermute,
    DefaultMaterialize,
    DefaultElide,
}

impl TmKind {
    pub const ALL: [TmKind; 9] = [
        TmKind::ParensWrap,
        TmKind::BlockWrap,
        TmKind::LetExtract,
        TmKind::LetInline,
        TmKind::StmtPermute,
        TmKind::AliasSwap,
        TmKind::LabelPermute,
        TmKind::DefaultMaterialize,
        TmKind::DefaultElide,
    ];
}

impl std::fmt::Display for TmKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let s = match self {
            TmKind::ParensWrap => "parens-wrap",
            TmKind::BlockWrap => "block-wrap",
            TmKind::LetExtract => "let-extract",
            TmKind::LetInline => "let-inline",
            TmKind::StmtPermute => "stmt-permute",
            TmKind::AliasSwap => "alias-swap",
            TmKind::LabelPermute => "label-permute",
            TmKind::DefaultMaterialize => "default-materialize",
            TmKind::DefaultElide => "default-elide",
        };
        write!(f, "{s}")
    }
}

/// One transformed candidate: the body text to substitute for the
/// subject's body, addressed by the deterministic `(kind, site)` pair.
pub struct TmProbe {
    pub kind: TmKind,
    pub site: usize,
    pub body: String,
}

impl TmProbe {
    pub fn id(&self) -> String {
        format!("{}#{}", self.kind, self.site)
    }
}

/// Reserved fresh names. Binding names must start alphabetic, so the
/// reserve marker is the interior double underscore; subjects already
/// containing it are skipped.
const VAL: &str = "tm__0";
const TYP: &str = "Tm__0";

/// `body`'s lines but its whole-line comments: a finding's header quotes
/// the mutant it reports, its synthetic names and attributes with it.
fn code_lines(body: &str) -> impl Iterator<Item = &str> {
    body.lines().filter(|l| !l.trim_start().starts_with("//"))
}

/// Whether `e` is data that holds a lambda as one of its parts: a `let` of
/// it is a definition, checked on its own where it closes, and the lambda
/// in place is one instance its uses decide.
fn holds_lambda(e: &Expr) -> bool {
    let part = |e: &Expr| {
        matches!(unparen(e).kind, ExprKind::Lambda(_)) || holds_lambda(unparen(e))
    };
    match &unparen(e).kind {
        ExprKind::Struct(s) => s.args.iter().any(|(_, e)| part(e)),
        ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. }
        | ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Any { args } => args.iter().any(part),
        ExprKind::Map { args } => args.iter().any(|(k, v)| part(k) || part(v)),
        _ => false,
    }
}

/// Whether `e` holds a lambda with an unannotated parameter and a select
/// in its body: a binding that names it is judged at each call, where the
/// lambda in place is one instance, in which an arm no value reaches is
/// dead.
fn judged_at_calls(e: &Expr) -> bool {
    let selects = |body: &Expr| {
        body.fold(false, &mut |m, n| m || matches!(n.kind, ExprKind::Select(_)))
    };
    e.fold(false, &mut |m, n| {
        m || match &n.kind {
            ExprKind::Lambda(l) => {
                l.args.iter().any(|a| a.constraint.is_none())
                    && matches!(&l.body, LambdaBody::Expr(body) if selects(body))
            }
            _ => false,
        }
    })
}

/// Whether `body` already holds a name the mutations write (`tm__0`,
/// `Tm__1`): a mutant's would shadow it or meet it.
pub(crate) fn holds_synthetic(body: &str) -> bool {
    code_lines(body).any(|l| ["tm__", "Tm__"].iter().any(|n| l.contains(n)))
}

/// Enumerate up to `cap` candidates PER TRANSFORM over `body`.
/// Returns the probes and the count of candidates dropped because
/// their printed form failed to re-parse.
pub fn probes(body: &str, cap: usize) -> (Vec<TmProbe>, usize) {
    probes_with_types(body, cap, None)
}

/// Like [`probes`], with the base program's checked [`crate::mustreject::TypeMap`]
/// when available so `stmt-permute` also treats open-return calls as open cells.
pub(crate) fn probes_with_types(
    body: &str,
    cap: usize,
    types: Option<&crate::mustreject::TypeMap>,
) -> (Vec<TmProbe>, usize) {
    let mut out: Vec<TmProbe> = Vec::new();
    let mut noparse = 0usize;
    // A transform that rebuilds its target from the kind loses the target's
    // attributes, one that relocates a node moves them, and the reparse
    // check sees neither (Expr equality ignores attributes), so an
    // attr-bearing body could flip on its attributes rather than typing.
    if holds_synthetic(body) || code_lines(body).any(|l| l.contains("#[")) {
        return (out, 0);
    }
    let Some(root) = mutate::parse_body(body) else {
        return (out, 0);
    };
    let pre = mutate::preorder(&root);
    let sizes = mutate::sizes(&root);
    // a candidate is its printed text only when that text reads back as
    // the candidate: a print that parses as another program probes that one
    let push = |out: &mut Vec<TmProbe>, noparse: &mut usize, kind, site, cand: &Expr| {
        let text = cand.to_string();
        if mutate::parse(&text).is_some_and(|back| back == *cand) {
            out.push(TmProbe { kind, site, body: text });
        } else {
            *noparse += 1;
        }
    };
    // parens-wrap: `e` -> `(e)`
    {
        let sites: Vec<usize> =
            (0..pre.len()).filter(|&i| value_pos(&pre[i].kind)).collect();
        for i in sample(&sites, cap) {
            let repl = ExprKind::ExplicitParens(Arc::new(pre[i].clone())).to_expr_nopos();
            let cand = mutate::replace(&root, i, &repl);
            push(&mut out, &mut noparse, TmKind::ParensWrap, i, &cand);
        }
    }
    // block-wrap: `e` -> `{ let tm__0 = e; tm__0 }`; not on lambda
    // literals (let-extract's probe) or blocks, nor on `never()`: a `let`
    // over ⊥ is typed by its writers, an open cell where `never()` is ⊥;
    // nor under `&`, where `e` may be a place's root; nor a call's
    // function, which would dispatch dynamically where it was static
    {
        let under_ref = |i: usize| {
            (0..i).any(|j| {
                matches!(pre[j].kind, ExprKind::ByRef(..) | ExprKind::Await(_))
                    && i < j + sizes[j]
            })
        };
        let callee = |i: usize| i > 0 && matches!(pre[i - 1].kind, ExprKind::Apply(_));
        let sites: Vec<usize> = (0..pre.len())
            .filter(|&i| {
                !under_ref(i)
                    && !callee(i)
                    && value_pos(&pre[i].kind)
                    && !matches!(
                        unparen(&pre[i]).kind,
                        ExprKind::Lambda(_)
                            | ExprKind::Block { .. }
                            | ExprKind::Never { .. }
                    )
                    && !holds_lambda(&pre[i])
                    && !leaks_binds(&pre[i])
            })
            .collect();
        for i in sample(&sites, cap) {
            let bind = ExprKind::Bind(Arc::new(BindExpr {
                rec: false,
                pattern: StructurePattern::Bind(Name::from(VAL)),
                typ: None,
                value: pre[i].clone(),
            }))
            .to_expr_nopos();
            let r = ExprKind::Ref { name: mp(VAL) }.to_expr_nopos();
            let repl =
                ExprKind::Block { exprs: Arc::from_iter([bind, r]) }.to_expr_nopos();
            let cand = mutate::replace(&root, i, &repl);
            push(&mut out, &mut noparse, TmKind::BlockWrap, i, &cand);
        }
    }
    // label-permute: rotate a call's labeled arguments; labels bind by
    // name, so the order is never observable
    {
        let sites: Vec<usize> = (0..pre.len())
            .filter(|&i| match &pre[i].kind {
                ExprKind::Apply(ap) => {
                    ap.args.iter().filter(|(l, _)| l.is_some()).count() > 1
                }
                _ => false,
            })
            .collect();
        for i in sample(&sites, cap) {
            let ExprKind::Apply(ap) = &pre[i].kind else { continue };
            let n = ap.args.iter().filter(|(l, _)| l.is_some()).count();
            let mut args: Vec<_> = ap.args.to_vec();
            args[..n].rotate_left(1);
            let repl = ExprKind::Apply(ApplyExpr {
                args: Arc::from_iter(args),
                function: ap.function.clone(),
            })
            .to_expr_nopos();
            let cand = mutate::replace(&root, i, &repl);
            push(&mut out, &mut noparse, TmKind::LabelPermute, i, &cand);
        }
    }
    let ExprKind::Block { exprs: stmts } = &root.kind else {
        return (out, noparse);
    };
    let stmts: Vec<Expr> = stmts.to_vec();
    let offsets: Vec<usize> =
        mutate::top_statements(&root, &sizes).iter().map(|(_, at, _)| *at).collect();
    // let-extract: `f(.., |x| body)` -> `let tm__0 = |x| body; f(.., tm__0)`.
    // Only at Apply sites reachable from the statement root through
    // non-scoping nodes, else the lambda's captures would be stranded;
    // nor in a statement that binds names inside itself, which the
    // hoisted lambda may read.
    {
        let mut found: Vec<(usize, usize)> = Vec::new();
        for (si, stmt) in stmts.iter().enumerate() {
            let inner_binds = match &stmt.kind {
                ExprKind::Bind(b) => leaks_binds(&b.value),
                _ => leaks_binds(stmt),
            };
            if inner_binds {
                continue;
            }
            let mut idx = offsets[si];
            find_lambda_args(stmt, &mut idx, false, &mut |gi| found.push((si, gi)));
        }
        for (si, gi) in sample(&found, cap) {
            let Some(cand) = extracted(&root, si, gi, pre[gi].clone()) else { continue };
            push(&mut out, &mut noparse, TmKind::LetExtract, gi, &cand);
        }
    }
    // a let over ⊥ (or an empty collection, or an open-return call when types
    // are known) is a cell its first reader decides, so two of its readers do
    // not commute
    let open = open_lets(&stmts, types);

    // let-inline: substitute a single-use, unannotated, non-shadowed
    // `let x = e` into its one later use; not what may be a generic function
    // into a field or tuple read, whose `let` names a generic binding's
    // field but holds one instance of a literal's
    {
        let generic = generic_names(&root);
        let mut done = 0usize;
        for si in 0..stmts.len() {
            if done >= cap {
                break;
            }
            let ExprKind::Bind(b) = &stmts[si].kind else { continue };
            // a `let` over `never()` is an open cell, the value inlined ⊥;
            // a value that binds names binds them for the statements between
            if b.rec || b.typ.is_some() || open_value(&b.value) || leaks_binds(&b.value) {
                continue;
            }
            if judged_at_calls(&b.value) {
                continue;
            }
            let StructurePattern::Bind(name) = &b.pattern else { continue };
            let nm = name.to_string();
            let vnames = stmt_names(&stmts[si]);
            if vnames.glob_use {
                continue;
            }
            let vrefs = vnames.refs;
            let mut uses = 0usize;
            let mut ok = true;
            // a later binder of the name shadows the use; a later binder
            // of a name the value references, at any depth, captures it
            for later in &stmts[si + 1..] {
                later.fold((), &mut |(), n| match &n.kind {
                    ExprKind::Ref { name } if name.to_string() == nm => uses += 1,
                    ExprKind::Connect { name, .. } if name.to_string() == nm => {
                        ok = false
                    }
                    ExprKind::Use { names, .. } if use_items_mention(names, &nm) => {
                        ok = false
                    }
                    ExprKind::Module { value, .. } => match &**value {
                        ModuleKind::Dynamic { sig, .. }
                        | ModuleKind::Resolved { sig: Some(sig), .. }
                            if sig.iter().any(|item| match &item.kind {
                                SigKind::Use { names, .. } => {
                                    use_items_mention(names, &nm)
                                }
                                _ => false,
                            }) =>
                        {
                            ok = false
                        }
                        _ => (),
                    },
                    _ if binds(n, &nm) || vrefs.iter().any(|r| binds(n, r)) => ok = false,
                    _ => (),
                });
            }
            if !ok || uses != 1 || stmts.len() < 3 {
                continue;
            }
            let start = offsets[si] + sizes[offsets[si]];
            let Some(gi) = (start..pre.len()).find(
                |&i| matches!(&pre[i].kind, ExprKind::Ref { name } if name.to_string() == nm),
            ) else {
                continue;
            };
            let under = |k: fn(&ExprKind) -> bool| {
                (0..gi).any(|j| k(&pre[j].kind) && gi < j + sizes[j])
            };
            let projected = (0..gi)
                .rev()
                .filter(|&j| gi < j + sizes[j])
                .find(|&j| !matches!(pre[j].kind, ExprKind::ExplicitParens(_)))
                .is_some_and(|j| match &pre[j].kind {
                    ExprKind::StructRef { .. } | ExprKind::TupleRef { .. } => true,
                    ExprKind::Bind(b2) => b2.pattern.single_bind().is_none(),
                    _ => false,
                });
            if projected && may_be_generic(&b.value, &generic) {
                continue;
            }
            // the inline moves the value's check to its use, past the reads
            // between: a reader of an open let the value reads would decide
            // it first
            let uj = (si..stmts.len())
                .find(|&j| gi < offsets[j] + sizes[offsets[j]])
                .unwrap_or(si);
            let opens = cells_of(&open, &vrefs);
            if !opens.is_empty()
                && stmts[si + 1..=uj]
                    .iter()
                    .any(|st| !cells_of(&open, &stmt_names(st).refs).is_disjoint(&opens))
            {
                continue;
            }
            // a value that can raise must not move past a `catch`, whose
            // handler would take its raise
            let raises = b.value.fold(false, &mut |a, n| {
                a || matches!(n.kind, ExprKind::Qop { .. } | ExprKind::Apply(_))
            });
            let catch_between = (offsets[si] + sizes[offsets[si]]..gi)
                .any(|j| matches!(pre[j].kind, ExprKind::Catch(_)));
            if raises && catch_between {
                continue;
            }
            // a raise moved into a lambda's body changes the lambda's type
            if raises && under(|k| matches!(k, ExprKind::Lambda(_))) {
                continue;
            }
            // a name under `&` may be a place root and `await(v)` takes a
            // bare variable ref; a seq/on body refuses `catch` and declarations
            // outside lambdas; a function body refuses a trait or an impl
            let holds = |k: fn(&ExprKind) -> bool| {
                b.value.fold(false, &mut |a, n| a || k(&n.kind))
            };
            let seq_refuses = seq_refuses_expr(&b.value);
            let declares = holds(|k| match k {
                ExprKind::Trait(_) | ExprKind::Impl(_) => true,
                ExprKind::Module { value, .. } => {
                    let sig = match &**value {
                        ModuleKind::Dynamic { sig, .. } => Some(sig),
                        ModuleKind::Resolved { sig, .. } => sig.as_ref(),
                        ModuleKind::Unresolved { .. } => None,
                    };
                    sig.is_some_and(|s| {
                        s.items.iter().any(|si| {
                            matches!(si.kind, SigKind::Trait(_) | SigKind::Impl(_))
                        })
                    })
                }
                _ => false,
            });
            if under(|k| matches!(k, ExprKind::ByRef(..) | ExprKind::Await(_)))
                || (seq_refuses && under(|k| matches!(k, ExprKind::Seq(_))))
                || (declares && under(|k| matches!(k, ExprKind::Lambda(_))))
            {
                continue;
            }
            let value =
                ExprKind::ExplicitParens(Arc::new(b.value.clone())).to_expr_nopos();
            let replaced = mutate::replace(&root, gi, &value);
            let ExprKind::Block { exprs } = &replaced.kind else { continue };
            let v: Vec<Expr> = exprs
                .iter()
                .enumerate()
                .filter(|(j, _)| *j != si)
                .map(|(_, e)| e.clone())
                .collect();
            let cand = ExprKind::Block { exprs: Arc::from_iter(v) }.to_expr_nopos();
            push(&mut out, &mut noparse, TmKind::LetInline, si, &cand);
            done += 1;
        }
    }
    // stmt-permute: swap adjacent independent statements
    {
        let mut sites = Vec::new();
        for i in 0..stmts.len().saturating_sub(2) {
            if permutable(&stmts[i], &stmts[i + 1], &open) {
                sites.push(i);
            }
        }
        for i in sample(&sites, cap) {
            let mut v = stmts.clone();
            v.swap(i, i + 1);
            let cand = ExprKind::Block { exprs: Arc::from_iter(v) }.to_expr_nopos();
            push(&mut out, &mut noparse, TmKind::StmtPermute, i, &cand);
        }
    }
    // default-materialize / default-elide: write an omitted default out
    // at a call, or drop an explicit argument that is the default. Only
    // a default that reads no name moves (elsewhere a name could be
    // captured), and only to a call the lambda's own binding reaches,
    // where nothing writes the binding: one written may hold a function
    // that takes other labels.
    {
        let mut defaults: Vec<(usize, ArcStr, ArcStr, Expr)> = Vec::new();
        for (si, stmt) in stmts.iter().enumerate() {
            let ExprKind::Bind(b) = &stmt.kind else { continue };
            let (StructurePattern::Bind(f), ExprKind::Lambda(l)) =
                (&b.pattern, &b.value.kind)
            else {
                continue;
            };
            if crate::mustreject::writes(&stmts, &f.name) {
                continue;
            }
            for a in l.args.iter() {
                if let (ArgKind::Defaulted(d), StructurePattern::Bind(label)) =
                    (&a.kind, &a.pattern)
                    && reads_no_name(d)
                    && !leaks_binds(d)
                {
                    defaults.push((si, f.name.clone(), label.name.clone(), d.clone()));
                }
            }
        }
        let (mut materialize, mut elide): (Vec<(usize, Expr)>, Vec<(usize, Expr)>) =
            (Vec::new(), Vec::new());
        for (si, f, label, d) in &defaults {
            let mut calls: Vec<usize> = Vec::new();
            for (j, st) in stmts.iter().enumerate().skip(si + 1) {
                let mut idx = offsets[j];
                calls_reached(st, f, true, &mut idx, &mut calls);
                if binds_after(st, f) {
                    break;
                }
            }
            for i in calls {
                let ExprKind::Apply(ap) = &pre[i].kind else { continue };
                let given =
                    ap.args.iter().position(|(l, _)| l.as_deref() == Some(&**label));
                let mut args: Vec<_> = ap.args.to_vec();
                let list = match given {
                    None => {
                        let in_seq = (0..i).any(|j| {
                            matches!(pre[j].kind, ExprKind::Seq(_)) && i < j + sizes[j]
                        });
                        if in_seq && seq_refuses_expr(d) {
                            continue;
                        }
                        args.insert(0, (Some(label.clone()), d.clone()));
                        &mut materialize
                    }
                    Some(j) if args[j].1 == *d => {
                        args.remove(j);
                        &mut elide
                    }
                    Some(_) => continue,
                };
                let repl = ExprKind::Apply(ApplyExpr {
                    args: Arc::from_iter(args),
                    function: ap.function.clone(),
                })
                .to_expr_nopos();
                list.push((i, mutate::replace(&root, i, &repl)));
            }
        }
        for (kind, cands) in
            [(TmKind::DefaultMaterialize, materialize), (TmKind::DefaultElide, elide)]
        {
            for (i, cand) in cands.into_iter().take(cap) {
                push(&mut out, &mut noparse, kind, i, &cand);
            }
        }
    }
    // alias-swap: hoist a bind's annotation into `type Tm__0 = T`
    {
        let mut done = 0usize;
        for si in 0..stmts.len() {
            if done >= cap {
                break;
            }
            let ExprKind::Bind(b) = &stmts[si].kind else { continue };
            // a typedef with no parameters names no type variable
            let Some(t) = b.typ.as_ref().filter(|t| t.tvar_free()) else { continue };
            let td = ExprKind::TypeDef(Arc::new(TypeDefExpr {
                name: Name::from(TYP),
                params: Arc::from_iter(std::iter::empty::<(TVar, Option<Type>)>()),
                body: TypeDefBody::Alias(t.clone()),
                notes: Default::default(),
            }))
            .to_expr_nopos();
            let nb = ExprKind::Bind(Arc::new(BindExpr {
                rec: b.rec,
                pattern: b.pattern.clone(),
                typ: Some(Type::Ref(graphix_compiler::Gc::new(TypeRef::synthetic(
                    ModPath::root(),
                    mp(TYP),
                    graphix_compiler::GcSlice::from_iter(std::iter::empty::<Type>()),
                )))),
                value: b.value.clone(),
            }))
            .to_expr_nopos();
            let mut v = stmts.clone();
            v[si] = nb;
            v.insert(si, td);
            let cand = ExprKind::Block { exprs: Arc::from_iter(v) }.to_expr_nopos();
            push(&mut out, &mut noparse, TmKind::AliasSwap, si, &cand);
            done += 1;
        }
    }
    (out, noparse)
}

/// Whether `e` contains a form `seq`/`seqq`/`on` refuses outside lambdas.
fn seq_refuses_expr(e: &Expr) -> bool {
    e.fold(false, &mut |a, n| {
        a || matches!(
            n.kind,
            ExprKind::Catch(_)
                | ExprKind::Use { .. }
                | ExprKind::TypeDef(_)
                | ExprKind::Trait(_)
                | ExprKind::Impl(_)
                | ExprKind::Module { .. }
        )
    })
}

fn mp(s: &str) -> ModPath {
    [s].into_iter().collect()
}

/// A node a value can stand at — statement forms wrapped in parens or
/// a block are nonsense, not probes.
fn value_pos(k: &ExprKind) -> bool {
    match k {
        ExprKind::NoOp
        | ExprKind::Bind(_)
        | ExprKind::Use { .. }
        | ExprKind::Module { .. }
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_)
        | ExprKind::Connect { .. }
        | ExprKind::Catch(_)
        | ExprKind::Until(_)
        | ExprKind::TryWith(_)
        // a step of its seq: the whole of a statement's value, nothing inside one
        | ExprKind::Await(_) => false,
        ExprKind::ExplicitParens(e) => value_pos(&e.kind),
        // a seq's statement group may end in a `let`, and has no value then
        ExprKind::Block { exprs } => exprs.last().is_none_or(|e| value_pos(&e.kind)),
        _ => true,
    }
}

/// Deterministic spread of up to `cap` sites (stride over the list —
/// first sites cluster at the top of small bodies otherwise).
fn sample<T: Copy>(sites: &[T], cap: usize) -> Vec<T> {
    if sites.len() <= cap {
        return sites.to_vec();
    }
    let step = (sites.len() / cap).max(1);
    sites.iter().copied().step_by(step).take(cap).collect()
}

/// `root` with the lambda at preorder `gi`, in top statement `si`, hoisted
/// into `let tm__0 = lambda` before that statement and read by name where
/// it stood.
fn extracted(root: &Expr, si: usize, gi: usize, lambda: Expr) -> Option<Expr> {
    let r = ExprKind::Ref { name: mp(VAL) }.to_expr_nopos();
    let replaced = mutate::replace(root, gi, &r);
    let ExprKind::Block { exprs } = &replaced.kind else { return None };
    let bind = ExprKind::Bind(Arc::new(BindExpr {
        rec: false,
        pattern: StructurePattern::Bind(Name::from(VAL)),
        typ: None,
        value: lambda,
    }))
    .to_expr_nopos();
    let mut v: Vec<Expr> = exprs.to_vec();
    v.insert(si, bind);
    Some(ExprKind::Block { exprs: Arc::from_iter(v) }.to_expr_nopos())
}

/// The let-extract candidate at `site` with each unannotated parameter of
/// the hoisted lambda annotated by the type the base's check gave it at
/// its call, `typ` reading the lambda's checked function type off the
/// base. `None` where that type cannot be written: no function type of
/// the lambda's arity, or an open cell carrying a bound or a lower bound,
/// which a written variable would drop.
pub fn extract_typed(
    body: &str,
    site: usize,
    typ: impl FnOnce(&Expr) -> Option<Type>,
) -> Option<String> {
    let root = mutate::parse_body(body)?;
    let pre = mutate::preorder(&root);
    let sizes = mutate::sizes(&root);
    let lambda = pre.get(site)?;
    let ExprKind::Lambda(l) = &lambda.kind else { return None };
    let (si, _, _) = mutate::top_statements(&root, &sizes)
        .into_iter()
        .find(|(_, at, _)| *at <= site && site < at + sizes[*at])?;
    let ft = typ(lambda)?.with_deref(|d| match d {
        Some(Type::Fn(ft)) => Some(ft.clone()),
        _ => None,
    })?;
    if ft.args.len() != l.args.len() {
        return None;
    }
    let mut names: LPooled<Vec<(TVar, Type)>> = LPooled::take();
    let mut args: LPooled<Vec<Arg>> = LPooled::take();
    for (a, fa) in l.args.iter().zip(ft.args.iter()) {
        let constraint = match &a.constraint {
            Some(t) => Some(t.clone()),
            None => Some(written(&fa.typ, &mut names)?),
        };
        args.push(Arg { constraint, ..a.clone() });
    }
    let typed = LambdaExpr { args: Arc::from_iter(args.drain(..)), ..(**l).clone() };
    let typed = ExprKind::Lambda(Arc::new(typed)).to_expr_nopos();
    let cand = extracted(&root, si, site, typed)?;
    let text = cand.to_string();
    mutate::parse(&text).is_some_and(|back| back == cand).then_some(text)
}

/// `t` as an annotation writes it: every binding followed, each open cell
/// a variable of its own (`'tm__0`, ..). `None` at an open cell with a
/// bound or a lower bound.
fn written(t: &Type, names: &mut Vec<(TVar, Type)>) -> Option<Type> {
    match t {
        Type::TVar(tv) => match tv.open_cell() {
            None => written(&tv.binding()?, names),
            Some(c) => {
                if !c.cell_above().is_empty() || !c.cell_lower().is_empty() {
                    return None;
                }
                if let Some((_, n)) = names.iter().find(|(o, _)| o.same_cell(&c)) {
                    return Some(n.clone());
                }
                let name = format_compact!("tm__{}", names.len());
                let n = Type::TVar(TVar::empty_named(name.as_str().into()));
                names.push((c, n.clone()));
                Some(n)
            }
        },
        t => {
            let mut ok = true;
            let r = t.cow_children(&mut |c| match ok {
                false => None,
                true => {
                    let w = written(c, names);
                    ok = w.is_some();
                    w
                }
            });
            ok.then(|| r.unwrap_or_else(|| t.clone()))
        }
    }
}

/// Lambda literals in ARGUMENT position of an Apply reachable from the
/// statement root without crossing a scope-introducing node. `idx`
/// enters as the node's own preorder index and tracks
/// `Expr::for_each_child`'s exact order, so the reported index is
/// the lambda node in [`mutate::replace`]'s address space.
fn find_lambda_args(e: &Expr, idx: &mut usize, blocked: bool, f: &mut impl FnMut(usize)) {
    let at_apply = !blocked && matches!(e.kind, ExprKind::Apply(_));
    let blocked = blocked
        || matches!(
            e.kind,
            ExprKind::Lambda(_)
                | ExprKind::Select(_)
                | ExprKind::Catch(_)
                | ExprKind::Block { .. }
                | ExprKind::Seq(_)
                | ExprKind::TryWith(_)
        );
    *idx += 1;
    e.for_each_child(&mut |c| {
        if at_apply
            && let ExprKind::Lambda(l) = &c.kind
            && !reads_param_type(l)
        {
            f(*idx);
        }
        find_lambda_args(c, idx, blocked, f);
    });
}

/// `e` under any parentheses.
pub(crate) fn unparen(mut e: &Expr) -> &Expr {
    while let ExprKind::ExplicitParens(inner) = &e.kind {
        e = inner;
    }
    e
}

/// Whether a `let` over `e` is a cell its first reader decides: `e` is ⊥
/// (through parens, a block's tail, a select whose every arm is) or an
/// empty collection, whose element is open.
pub(crate) fn open_value(e: &Expr) -> bool {
    match &unparen(e).kind {
        ExprKind::Never { .. }
        | ExprKind::Connect { .. }
        | ExprKind::Bind(_)
        | ExprKind::NoOp => true,
        ExprKind::Block { exprs } => exprs.last().is_some_and(open_value),
        ExprKind::Select(se) => {
            !se.arms.is_empty() && se.arms.iter().all(|(_, b)| open_value(b))
        }
        ExprKind::Array { args } | ExprKind::List { args } => args.is_empty(),
        ExprKind::Map { args } => args.is_empty(),
        _ => false,
    }
}

/// Whether the body needs an unannotated parameter's type before it
/// checks: a select over a value the parameter's type decides (a type
/// test binds it, coverage reads it), a field read or a `with` update on
/// it, a call through it, a deref of it, or a `?` or `$` of it. Only the call supplies that
/// type, so a `let` of the lambda is refused by language rule, not by an
/// ordering bug. A write to it (`x <- v`), or a written composite type its
/// value flows into (a union leaves it the members nothing else takes), decides
/// it where the `let` is, which the call would have decided first. A lambda
/// in the body is held to the same: under a `let` its parameters are the
/// scheme's, where one written in place takes what its uses give it.
fn reads_param_type(l: &LambdaExpr) -> bool {
    let mut untyped: HashSet<&str> = HashSet::new();
    for a in l.args.iter().filter(|a| a.constraint.is_none()) {
        a.pattern.with_names(&mut |n| {
            untyped.insert(n.as_str());
        });
    }
    let LambdaBody::Expr(body) = &l.body else { return false };
    let writes_param = |n: &Expr| matches!(&n.kind, ExprKind::Connect { name, .. } if untyped.contains(name.to_string().as_str()));
    let is_param = |e: &Expr| matches!(&unparen(e).kind, ExprKind::Ref { name } if untyped.contains(name.to_string().as_str()));
    let mentions_param = |e: &Expr| e.fold(false, &mut |found, n| found || is_param(n));
    let composite = |t: &Type| !matches!(t, Type::Primitive(_));
    if l.rtype.as_ref().is_some_and(composite) && mentions_param(body) {
        return true;
    }
    body.fold(false, &mut |found, n| {
        found
            || match &n.kind {
                ExprKind::Bind(b) => {
                    b.typ.as_ref().is_some_and(composite) && mentions_param(&b.value)
                }
                ExprKind::Connect { .. } => writes_param(n),
                ExprKind::Select(s) => mentions_param(&s.arg),
                ExprKind::StructRef { source, .. }
                | ExprKind::TupleRef { source, .. } => is_param(source),
                ExprKind::StructWith(w) => is_param(&w.source),
                ExprKind::Apply(ap) => is_param(&ap.function),
                ExprKind::Deref(x)
                | ExprKind::OrNever(x)
                | ExprKind::Qop { arg: x, .. } => is_param(x),
                ExprKind::Lambda(inner) => reads_param_type(inner),
                _ => false,
            }
    })
}

pub(crate) struct StmtNames {
    /// `None` = the statement binds through a pattern this analysis
    /// doesn't enumerate — treat as unknown and disqualify.
    bound: Option<Vec<ArcStr>>,
    pub(crate) refs: HashSet<String>,
    connects: bool,
    glob_use: bool,
}

fn collect_use_items(names: &[UseItem], refs: &mut HashSet<String>, glob_use: &mut bool) {
    for item in names {
        if item.is_glob() {
            *glob_use = true;
            continue;
        }
        let s = item.path.to_string();
        for seg in s.split("::") {
            let seg = seg.trim_start_matches('/');
            if !seg.is_empty() && seg != "super" && seg != "package" {
                refs.insert(seg.to_string());
            }
        }
        refs.insert(s);
    }
}

fn use_items_mention(names: &[UseItem], target: &str) -> bool {
    names.iter().any(|item| {
        item.is_glob()
            || item.path.to_string().split("::").any(|seg| {
                let seg = seg.trim_start_matches('/');
                seg != "super" && seg != "package" && seg == target
            })
    })
}

pub(crate) fn stmt_names(e: &Expr) -> StmtNames {
    let bound = match &e.kind {
        // a bind whose value leaks further names binds more than its
        // pattern says
        ExprKind::Bind(b) if leaks_binds(&b.value) => None,
        ExprKind::Bind(b) => match &b.pattern {
            StructurePattern::Bind(n) => Some(vec![n.name.clone()]),
            _ => None,
        },
        _ if leaks_binds(e) => None,
        _ => Some(Vec::new()),
    };
    let mut refs = HashSet::new();
    let mut connects = false;
    let mut glob_use = false;
    e.fold((), &mut |(), n| match &n.kind {
        ExprKind::Ref { name } => {
            // the full spelling and the leading segment: `dr0::f` depends
            // on whichever sibling binds `dr0`
            let s = name.to_string();
            for sep in ["::", "/"] {
                if let Some((first, _)) = s.split_once(sep) {
                    let first = first.trim_start_matches('/');
                    if !first.is_empty() {
                        refs.insert(first.to_string());
                    }
                }
            }
            refs.insert(s);
        }
        ExprKind::Connect { .. } => connects = true,
        ExprKind::Use { names, .. } => {
            collect_use_items(names, &mut refs, &mut glob_use);
        }
        ExprKind::Module { value, .. } => match &**value {
            ModuleKind::Dynamic { sig, .. }
            | ModuleKind::Resolved { sig: Some(sig), .. } => {
                for item in sig.iter() {
                    if let SigKind::Use { names, .. } = &item.kind {
                        collect_use_items(names, &mut refs, &mut glob_use);
                    }
                }
            }
            _ => (),
        },
        _ => (),
    });
    StmtNames { bound, refs, connects, glob_use }
}

/// Each open name and the cells of open lets it reaches.
pub(crate) type Open = HashMap<String, HashSet<String>>;

/// Each unannotated let over an open initializer among `stmts`, with its
/// cell, and every let reading one with the cells it reaches (a lambda
/// capturing it, an alias): their first reader decides them.
pub(crate) fn open_lets(
    stmts: &[Expr],
    types: Option<&crate::mustreject::TypeMap>,
) -> Open {
    let mut open: Open = HashMap::new();
    for (si, st) in stmts.iter().enumerate() {
        let ExprKind::Bind(b) = &st.kind else { continue };
        let mut cells = cells_of(&open, &stmt_names(st).refs);
        let is_open = b.typ.is_none()
            && match types {
                Some(t) => crate::mustreject::open_init(t, stmts, si, &b.value),
                None => open_value(&b.value),
            };
        if is_open {
            b.pattern.with_names(&mut |n| {
                cells.insert(n.to_string());
            });
        }
        if !cells.is_empty() {
            b.pattern.with_names(&mut |n| {
                open.insert(n.to_string(), cells.clone());
            });
        }
    }
    open
}

/// The open cells `refs` reach.
fn cells_of(open: &Open, refs: &HashSet<String>) -> HashSet<String> {
    refs.iter().filter_map(|r| open.get(r)).flatten().cloned().collect()
}

fn permutable(a: &Expr, b: &Expr, open: &Open) -> bool {
    let kind_ok = |e: &Expr| {
        !matches!(
            e.kind,
            ExprKind::NoOp
                | ExprKind::Use { .. }
                | ExprKind::Module { .. }
                | ExprKind::TypeDef(_)
                | ExprKind::Trait(_)
                | ExprKind::Impl(_)
                | ExprKind::Connect { .. }
                | ExprKind::Catch(_)
        )
    };
    if !kind_ok(a) || !kind_ok(b) {
        return false;
    }
    let na = stmt_names(a);
    let nb = stmt_names(b);
    let (Some(ba), Some(bb)) = (&na.bound, &nb.bound) else {
        return false;
    };
    !na.connects
        && !nb.connects
        && !na.glob_use
        && !nb.glob_use
        && ba.iter().all(|n| {
            let n = n.to_string();
            !nb.refs.contains(&n) && !bb.iter().any(|m| m.as_str() == n)
        })
        && bb.iter().all(|n| !na.refs.contains(&n.to_string()))
        && cells_of(open, &na.refs).is_disjoint(&cells_of(open, &nb.refs))
}

/// Does this subtree introduce names the enclosing statement list can
/// read? A declaration does, and a dynamic module wherever it stands; an
/// interior block or lambda contains its own.
pub(crate) fn leaks_binds(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::TypeDef(_)
        | ExprKind::Use { .. }
        | ExprKind::Module { .. }
        | ExprKind::Trait(_)
        | ExprKind::Impl(_)
        | ExprKind::Catch(_) => true,
        ExprKind::Block { .. } | ExprKind::Lambda(_) => false,
        ExprKind::Select(s) => leaks_binds(&s.arg),
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || leaks_binds(c));
            found
        }
    }
}

/// Visit, with its preorder index (from `idx`), every node under `e`
/// that the binding of `f` in force at `e` reaches: the statements of a
/// block, a seq body or a `try` lose it after one rebinds `f`
/// ([`binds_after`]), and a form that binds `f` itself (a lambda
/// parameter, a select arm, a catch) hides all of its children.
pub(crate) fn for_each_reached(
    e: &Expr,
    f: &str,
    reached: bool,
    idx: &mut usize,
    visit: &mut impl FnMut(usize, &Expr),
) {
    if reached {
        visit(*idx, e);
    }
    *idx += 1;
    fn stmts(
        stmts: &[Expr],
        f: &str,
        mut reached: bool,
        idx: &mut usize,
        visit: &mut impl FnMut(usize, &Expr),
    ) {
        for st in stmts {
            for_each_reached(st, f, reached, idx, visit);
            reached &= !binds_after(st, f);
        }
    }
    // each child is under the binding of `f` its own scope sees
    let mut child = |c: &Expr, reached: bool, idx: &mut usize| {
        for_each_reached(c, f, reached, idx, visit)
    };
    match &e.kind {
        ExprKind::Block { exprs } => stmts(exprs, f, reached, idx, visit),
        ExprKind::Seq(s) => {
            let SeqExpr { kind, trigger, abort, body } = &**s;
            let inner = reached && !binds(e, f);
            if let Some(t) = trigger {
                child(t.expr(), reached, idx);
            }
            for h in
                abort.iter().map(|a| &**a).chain(kind.flush().into_iter().map(|a| &**a))
            {
                child(h, inner, idx);
            }
            stmts(body, f, inner, idx, visit)
        }
        ExprKind::TryWith(t) => {
            stmts(&t.body, f, reached, idx, visit);
            stmts(&t.handler, f, reached && *t.bind != *f, idx, visit)
        }
        ExprKind::Select(se) => {
            child(&se.arg, reached, idx);
            for (p, body) in se.arms.iter() {
                let arm = reached && !pattern_binds(&p.structure_predicate, f);
                if let Some(g) = &p.guard {
                    child(g, arm, idx);
                }
                child(body, arm, idx);
            }
        }
        ExprKind::Bind(b) if !b.rec => child(&b.value, reached, idx),
        // a labeled default compiles in the definition's scope, which no
        // parameter is in
        ExprKind::Lambda(l) => {
            for d in l.args.iter().filter_map(|a| a.kind.default()) {
                child(d, reached, idx);
            }
            if let LambdaBody::Expr(body) = &l.body {
                child(body, reached && !binds(e, f), idx);
            }
        }
        _ => {
            let inner = reached && !binds(e, f);
            e.for_each_child(&mut |c| child(c, inner, idx))
        }
    }
}

/// The preorder indices of the calls of `f` under `e` that the binding
/// of `f` in force at `e` reaches ([`for_each_reached`]).
pub(crate) fn calls_reached(
    e: &Expr,
    f: &str,
    reached: bool,
    idx: &mut usize,
    out: &mut Vec<usize>,
) {
    for_each_reached(e, f, reached, idx, &mut |at, n| {
        if let ExprKind::Apply(ap) = &n.kind
            && matches!(&ap.function.kind, ExprKind::Ref { name } if name.to_string() == f)
        {
            out.push(at)
        }
    });
}

/// The names a `let` in `root` binds to what may be a generic function
/// ([`may_be_generic`]), by name whatever the scope.
fn generic_names(root: &Expr) -> HashSet<String> {
    let mut names = HashSet::new();
    for e in mutate::preorder(root) {
        if let ExprKind::Bind(b) = &e.kind
            && may_be_generic(&b.value, &names)
        {
            b.pattern.with_names(&mut |n| {
                names.insert(n.to_string());
            })
        }
    }
    names
}

/// Whether `e` may be a generic function, or data holding one: a lambda,
/// a module path or a name of `generic`, a projection of one, or a data
/// literal holding one.
fn may_be_generic(e: &Expr, generic: &HashSet<String>) -> bool {
    match &unparen(e).kind {
        ExprKind::Lambda(_) => true,
        ExprKind::Ref { name } => {
            let name = name.to_string();
            name.contains("::") || generic.contains(&name)
        }
        ExprKind::StructRef { source, .. } | ExprKind::TupleRef { source, .. } => {
            may_be_generic(source, generic)
        }
        ExprKind::Array { .. }
        | ExprKind::List { .. }
        | ExprKind::Map { .. }
        | ExprKind::Tuple { .. }
        | ExprKind::Variant { .. }
        | ExprKind::Struct(_)
        | ExprKind::StructWith(_) => {
            let mut found = false;
            unparen(e)
                .for_each_child(&mut |c| found = found || may_be_generic(c, generic));
            found
        }
        _ => false,
    }
}

/// Whether an expression reads no name at all (a literal, an operator
/// over literals), so it means the same thing anywhere.
fn reads_no_name(e: &Expr) -> bool {
    !e.fold(false, &mut |found, n| found || matches!(n.kind, ExprKind::Ref { .. }))
}

/// Each name `n` itself introduces, `None` for one that binds any name: a
/// `use` binds each item's rename or last segment, a glob anything; a form
/// whose names this does not enumerate (`mod`, traits and impls) binds
/// anything.
pub(crate) fn each_bound<'a>(n: &'a Expr, f: &mut impl FnMut(Option<&'a str>)) {
    fn pattern<'a>(p: &'a StructurePattern, f: &mut impl FnMut(Option<&'a str>)) {
        p.with_names(&mut |n| f(Some(n.as_str())))
    }
    match &n.kind {
        ExprKind::Bind(b) => pattern(&b.pattern, f),
        ExprKind::Lambda(l) => l.args.iter().for_each(|a| pattern(&a.pattern, f)),
        ExprKind::Select(s) => {
            s.arms.iter().for_each(|(p, _)| pattern(&p.structure_predicate, f))
        }
        ExprKind::Catch(c) => f(Some(c.bind.as_str())),
        ExprKind::TryWith(t) => f(Some(t.bind.as_str())),
        ExprKind::Seq(s) if let Some(SeqTrigger::Bind(b)) = &s.trigger => {
            pattern(&b.pattern, f)
        }
        ExprKind::Use { names, .. } => names.iter().for_each(|u| f(u.bound_name())),
        ExprKind::Module { .. } | ExprKind::Trait(_) | ExprKind::Impl(_) => f(None),
        _ => (),
    }
}

/// Whether `n` itself introduces `name` ([`each_bound`]).
pub(crate) fn binds(n: &Expr, name: &str) -> bool {
    let mut found = false;
    each_bound(n, &mut |b| found |= b.is_none_or(|b| b == name));
    found
}

/// Whether statement `st` binds `name` for the statements after it: by
/// its own form, or by a dynamic module nested where it leaks out
/// (`let a = mod m dynamic { .. }` binds `m` too; see [`leaks_binds`]).
pub(crate) fn binds_after(st: &Expr, name: &str) -> bool {
    fn leaks(e: &Expr, name: &str) -> bool {
        let mut found = false;
        let mut child = |c: &Expr| {
            let declares = matches!(c.kind, ExprKind::Module { .. });
            found = found || (declares && binds(c, name)) || leaks(c, name)
        };
        match &e.kind {
            ExprKind::Block { .. } | ExprKind::Lambda(_) => (),
            ExprKind::Select(s) => child(&s.arg),
            _ => e.for_each_child(&mut child),
        }
        found
    }
    binds(st, name) || leaks(st, name)
}

/// Does the pattern bind `name` anywhere? Conservative: an
/// unrecognized pattern form claims it does.
fn pattern_binds(p: &StructurePattern, name: &str) -> bool {
    let mut binds = false;
    p.with_names(&mut |n| binds |= &**n == name);
    binds
}

#[cfg(test)]
mod test {
    use super::*;

    const BODY: &str = "{ let a = i64:1; let b = array::map([i64:1], |x| x + i64:2); let c = a + i64:3; c }";

    #[test]
    fn probes_generate_and_reparse() {
        let (probes, noparse) = probes(BODY, 3);
        assert!(noparse == 0, "printer failed to round-trip {noparse} candidates");
        assert!(
            probes.iter().any(|p| p.kind == TmKind::LetExtract),
            "the map callback must yield a let-extract site"
        );
        assert!(probes.iter().any(|p| p.kind == TmKind::ParensWrap));
        for p in &probes {
            assert!(
                mutate::parse(&p.body).is_some(),
                "{}: candidate does not reparse: {}",
                p.id(),
                p.body
            );
        }
        let extract = probes.iter().find(|p| p.kind == TmKind::LetExtract).unwrap();
        assert!(extract.body.contains("tm__0"), "{}", extract.body);
    }

    /// A written type a parameter flows into decides it where a `let` of the
    /// lambda stands.
    #[test]
    fn let_extract_leaves_a_parameter_a_written_type_decides() {
        for body in [
            "{ let y = array::map([1], |x| { let r: [i64, Error<`B>] = select 0 { 0 => 2, _ => x }; 1 }); y }",
            "{ let y = array::map([1], |x| -> [i64, Error<`B>] select 0 { 0 => 2, _ => x }); y }",
        ] {
            let (probes, _) = probes(body, 3);
            assert!(!probes.iter().any(|p| p.kind == TmKind::LetExtract), "{body}");
        }
    }

    /// The typed re-derivation annotates only what the lambda left
    /// unannotated, one variable per open cell, and writes nothing for a
    /// cell whose bound or lower bound a variable would drop.
    #[test]
    fn extract_typed_writes_the_call_types() {
        use graphix_compiler::typ::{FnArgKind, FnArgType, FnType};
        use netidx_value::Typ;
        let body = "{ let k = i64:1; g(k, |a, b: i64, c| a) }";
        let (probes, _) = probes(body, 8);
        let site = probes.iter().find(|p| p.kind == TmKind::LetExtract).unwrap().site;
        let arg = |n: &str, typ: Type| FnArgType {
            kind: FnArgKind::Positional { name: Some(ArcStr::from(n)) },
            typ,
        };
        let open = Type::TVar(TVar::empty_named(ArcStr::from("q")));
        let fn_of = |a: Type, c: Type| {
            let args =
                [arg("a", a), arg("b", Type::Primitive(Typ::String.into())), arg("c", c)];
            Type::Fn(graphix_compiler::Gc::new(FnType {
                args: graphix_compiler::GcSlice::from_iter(args),
                ..FnType::default()
            }))
        };
        let f64_ = Type::Primitive(Typ::F64.into());
        let typed =
            extract_typed(body, site, |_| Some(fn_of(open.clone(), open.clone())));
        assert_eq!(
            typed.as_deref(),
            Some(
                "{ let k = 1; let tm__0 = |a: 'tm__0, b: i64, c: 'tm__0| a; g(k, tm__0) }"
            )
        );
        let other = Type::TVar(TVar::empty_named(ArcStr::from("q")));
        let typed = extract_typed(body, site, |_| Some(fn_of(f64_.clone(), other)));
        assert_eq!(
            typed.as_deref(),
            Some("{ let k = 1; let tm__0 = |a: f64, b: i64, c: 'tm__0| a; g(k, tm__0) }")
        );
        let bounded = TVar::empty_named(ArcStr::from("n"));
        bounded.add_cell_constraint(f64_.clone());
        let typed =
            extract_typed(body, site, |_| Some(fn_of(f64_.clone(), Type::TVar(bounded))));
        assert_eq!(typed, None);
        let short = Type::Fn(graphix_compiler::Gc::new(FnType {
            args: graphix_compiler::GcSlice::from_iter([arg("a", f64_)]),
            ..FnType::default()
        }));
        assert_eq!(extract_typed(body, site, |_| Some(short)), None);
    }

    /// A body of bare statements is probed as the block it compiles as.
    #[test]
    fn probes_a_statement_sequence() {
        let bare = "let a = [i64:1, i64:2];\nlet s = a[1..];\nprintln(\"[s]\")";
        let (probes, noparse) = probes(bare, 3);
        assert_eq!(noparse, 0);
        assert!(probes.iter().any(|p| p.kind == TmKind::ParensWrap), "no probes");
    }

    #[test]
    fn inline_keeps_a_generic_value_out_of_a_projection() {
        let body = "{ let s = {f: |x| x}; let n = i64:1; let k = s.f; (k(n), k(\"s\")) }";
        let (probes, _) = probes(body, 64);
        assert!(
            probes
                .iter()
                .all(|p| p.kind != TmKind::LetInline || p.body.contains("let s = ")),
            "inlined a generic holder into a field read"
        );
    }

    #[test]
    fn probes_deterministic() {
        let (a, _) = probes(BODY, 3);
        let (b, _) = probes(BODY, 3);
        let a: Vec<_> = a.iter().map(|p| (p.id(), p.body.clone())).collect();
        let b: Vec<_> = b.iter().map(|p| (p.id(), p.body.clone())).collect();
        assert_eq!(a, b);
    }

    #[test]
    fn inline_respects_shadowing() {
        // `a` is used twice — no inline site.
        let body = "{ let a = i64:1; let b = a + a; b + b }";
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::LetInline),
            "double use must not inline"
        );
    }

    #[test]
    fn inline_does_not_capture() {
        // (body, the let whose one use sits where a name its value reads
        // is rebound)
        for (body, kept) in [
            (
                "{ let v6 = &f64:3.14; let v7 = [v6, v6]; let z = { let v6: f64 = f64:0.1; *(v7[0]$) }; z }",
                "let v7",
            ),
            (
                "{ let a = i64:1; let b = a + i64:1; let z = select i64:2 { a => b + a }; z }",
                "let b",
            ),
            (
                "{ let a = i64:1; let b = a + i64:1; let f = |a: i64| b + a; f(i64:3) }",
                "let b",
            ),
        ] {
            let (probes, _) = probes(body, 8);
            assert!(
                probes
                    .iter()
                    .all(|p| p.kind != TmKind::LetInline || p.body.contains(kept)),
                "`{kept}` inlined into a scope that rebinds its reads: {body}"
            );
        }
    }

    #[test]
    fn inline_keeps_a_raise_out_of_a_lambda() {
        for body in [
            "{ let h = |x: i64| -> i64 x; let w = error(`B)? + 1; let f = |x: i64| -> i64 x + w; (h, f) }",
            "{ let g = |x: i64| -> i64 x; let h = |x: i64| -> i64 x; let w = g(1) + 1; let f = |x: i64| -> i64 x + w; (h, f) }",
        ] {
            let (probes, _) = probes(body, 8);
            assert!(
                probes
                    .iter()
                    .all(|p| p.kind != TmKind::LetInline || p.body.contains("let w")),
                "inlined a raise into a lambda: {body}"
            );
        }
    }

    #[test]
    fn inline_keeps_places_seq_bodies_and_binders() {
        // (body, the let that must stay: its use is a place root, its
        // value holds a catch or a dynamic module and its use sits in a
        // seq body, or a trait and its use sits in a lambda)
        for (body, kept) in [
            ("{ let a = [10, 20]; let r = &a[1]; let t = *r; t }", "let a"),
            (
                "{ let v = { catch(e) 1; (in0 %? in0)? }; let t = in0; seq t { v } }",
                "let v",
            ),
            (
                "{ let v = { let s = mod m dynamic { sig { val k: i64 }; \
                 source \"let k = 1\" }; select s { error as e => never(e), \
                 null as _ => m::k } }; let t = in0; seq t { v } }",
                "let v",
            ),
            ("{ let x = { trait T { val v: fn(self) -> i64 }; 1 }; 2; |i| x }", "let x"),
        ] {
            let (probes, _) = probes(body, 8);
            assert!(
                probes
                    .iter()
                    .all(|p| p.kind != TmKind::LetInline || p.body.contains(kept)),
                "`{kept}` inlined: {body}"
            );
        }
    }

    #[test]
    fn block_wrap_keeps_place_roots() {
        let (probes, _) = probes("{ let a = [10, 20]; let r = &a[1]; *r }", 16);
        assert!(
            probes
                .iter()
                .all(|p| p.kind != TmKind::BlockWrap || p.body.contains("&a[1]")),
            "a place root wrapped"
        );
    }

    #[test]
    fn a_step_group_ending_in_a_let_is_no_value() {
        let (probes, _) = probes("{ let x = 1; seq { { 2; let r = 3 }; x } }", 16);
        assert!(
            probes.iter().all(|p| !p.body.contains("({ 2; let r = 3 })")),
            "a let-ending group wrapped"
        );
    }

    #[test]
    fn never_moves_through_no_let() {
        let body =
            "{ let n = never(); let a = [((1, never()), 10), ((100, 4), 20)]; (a, n) }";
        let (probes, _) = probes(body, 16);
        for p in &probes {
            match p.kind {
                TmKind::BlockWrap => {
                    assert!(!p.body.contains("tm__0 = never()"), "wrapped: {}", p.body)
                }
                TmKind::LetInline => {
                    assert!(p.body.contains("let n = never()"), "inlined: {}", p.body)
                }
                _ => (),
            }
        }
        assert!(probes.iter().any(|p| p.kind == TmKind::BlockWrap), "other sites wrap");
    }

    fn bodies(body: &str, kind: TmKind) -> Vec<String> {
        let (probes, noparse) = probes(body, 8);
        assert_eq!(noparse, 0, "{body}");
        probes.into_iter().filter(|p| p.kind == kind).map(|p| p.body).collect()
    }

    #[test]
    fn label_transforms() {
        let f = "let f = |#a: i64 = 3, #b: string, x: i64| -> i64 a + x";
        let permuted =
            bodies(&format!("{{ {f}; f(#a: 1, #b: \"s\", 2) }}"), TmKind::LabelPermute);
        assert!(
            permuted.iter().any(|b| b.contains("f(#b: \"s\", #a: 1, 2)")),
            "{permuted:?}"
        );
        let made =
            bodies(&format!("{{ {f}; f(#b: \"s\", 4) }}"), TmKind::DefaultMaterialize);
        assert!(made.iter().any(|b| b.contains("f(#a: 3, #b: \"s\", 4)")), "{made:?}");
        let elided =
            bodies(&format!("{{ {f}; f(#a: 3, #b: \"s\", 4) }}"), TmKind::DefaultElide);
        assert!(elided.iter().any(|b| b.contains("f(#b: \"s\", 4)")), "{elided:?}");
    }

    #[test]
    fn defaults_move_only_where_they_mean_the_same() {
        // the default reads a name
        let reads = "{ let k = 3; let f = |#a: i64 = k, x: i64| -> i64 a + x; f(4) }";
        assert!(bodies(reads, TmKind::DefaultMaterialize).is_empty());
        // `f` is rebound after its definition
        let shadowed = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; let f = |x: i64| -> i64 x; f(4) }";
        assert!(bodies(shadowed, TmKind::DefaultMaterialize).is_empty());
        // a lambda parameter named `f` hides only its own body's calls
        let nested = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; \
                      let g = |f: i64| f + 1; let z = f(4); g(z) }";
        let made = bodies(nested, TmKind::DefaultMaterialize);
        assert!(made.iter().any(|b| b.contains("f(#a: 3, 4)")), "{made:?}");
        let hidden = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; \
                      let g = |f: fn(x: i64) -> i64| f(4); g(|x| x) }";
        assert!(bodies(hidden, TmKind::DefaultMaterialize).is_empty());
        // something writes `f`: it may hold a function that takes no `#a`
        let written = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; f <- once; f(4) }";
        assert!(bodies(written, TmKind::DefaultMaterialize).is_empty());
    }

    #[test]
    fn inline_keeps_a_function_judged_at_its_calls() {
        let body = "{ let f = |v| select v { `Red => true, _ => false }; \
                    let a = [1, 2]; array::map(a, f) }";
        let (probes, _) = probes(body, 8);
        assert!(probes.iter().any(|p| p.kind == TmKind::LetInline), "{body}");
        assert!(
            probes
                .iter()
                .all(|p| p.kind != TmKind::LetInline || p.body.contains("let f")),
            "inlined a function whose select its calls judge: {body}"
        );
    }

    #[test]
    fn inline_keeps_the_value_whole() {
        // `~` binds loosest: unparenthesized, `.. - v1` with `v1 = in0 ~ e`
        // prints as `(.. - in0) ~ e`, another program
        let body =
            "{ let v0 = in0 ~ i64:1; let v1 = in0 ~ (i64:7 * v0); (v0 - v0) - v1 }";
        let (probes, noparse) = probes(body, 8);
        assert_eq!(noparse, 0);
        let inlined: Vec<_> =
            probes.iter().filter(|p| p.kind == TmKind::LetInline).collect();
        assert!(!inlined.is_empty(), "v1 has one use");
        for p in inlined {
            let back = mutate::parse(&p.body).expect("a probe parses");
            assert_eq!(back.to_string(), p.body, "a probe reads back as printed");
        }
        let bodies: Vec<&str> = probes.iter().map(|p| p.body.as_str()).collect();
        assert!(bodies.iter().any(|b| b.contains("- (in0 ~")), "{bodies:?}");
    }

    #[test]
    fn guard_refs_are_dependencies() {
        // `m`'s only use is inside a select guard: a dependency for
        // stmt-permute and a single use for let-inline
        let body = "{ let m = i64:1; let rec f = |n: i64| -> i64 \
                    select n { i64:0 if m == i64:0 => i64:1, i64:0 => i64:2, _ => f(n - i64:1) }; \
                    f(i64:2) }";
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 0),
            "must not swap a def past a guard-only use"
        );
        let inlined: Vec<_> = probes
            .iter()
            .filter(|p| p.kind == TmKind::LetInline && p.site == 0)
            .collect();
        assert_eq!(inlined.len(), 1, "one inline of the guard use");
        assert!(
            inlined[0].body.contains("(1) == 0") && !inlined[0].body.contains("let m"),
            "the guard use takes the value: {}",
            inlined[0].body
        );
    }

    #[test]
    fn the_block_value_stays_last() {
        let (probes, _) = probes("{ let a = i64:1; let b = i64:2; i64:42 }", 8);
        let swaps: Vec<_> = probes
            .iter()
            .filter(|p| p.kind == TmKind::StmtPermute)
            .map(|p| p.site)
            .collect();
        assert_eq!(swaps, [0], "only the two lets swap");
    }

    #[test]
    fn a_dynamic_module_binds_its_name() {
        // `let v = mod m dynamic { .. }` binds `m` for the statements after
        // it (sep29b)
        let body = "{ let src = \"let f = |x: i64| -> i64 x\"; \
                    let v = mod m dynamic { sig { use core; val f: fn(x: i64) -> i64 }; source src }; \
                    let r = m::f(i64:1); r }";
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 1),
            "must not move a use of `m` above its module"
        );
    }

    #[test]
    fn readers_of_a_bottom_let_do_not_commute() {
        for init in ["never()", "(never())", "{ let z = 1; never() }", "[]"] {
            let body = format!(
                "{{ let g = {init}; let a: Array<fn(?#x: i64) -> i64> = [g]; \
                 let b: Array<fn(#x: i64) -> i64> = [g]; array::len(a) + array::len(b) }}"
            );
            let (probes, _) = probes(&body, 8);
            assert!(
                probes.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 1),
                "the first reader of `g = {init}` decides its type"
            );
        }
    }

    #[test]
    fn extract_skips_param_type_reads() {
        for body in [
            "{ let k = i64:0; array::map([k], |x| select x { i64 as n => n, _ => i64:0 }) }",
            "{ let k = u8:1; array::filter([(\"k\", k)], |kv| str::len(kv.0) > i64:1) }",
            "{ let k = i64:1; array::map([{a: k}], |r| (r).a) }",
            "{ let k = u8:1; array::map([{n: k, y: k}], |r| { r with y: k }) }",
            "{ let k = u8:1; array::fold([true], k, |acc, x| select (acc %? acc) { error as _ => acc, u8 as n => n }) }",
            "{ let k = 1; array::map([((1, 2), k)], |(pt, n)| pt.0 + n) }",
            "{ let k = i64:2; array::map([|n: i64| n + k], |g| g(2)) }",
            "{ let k = i64:1; let c = &k; array::map([c], |r| *r + 1) }",
            "{ let k: [i64, null] = 1; array::map([k], |x| x$ + 1) }",
            "{ let k: [bool, null] = false; array::filter([k], |x| { catch(e) false; x? }) }",
            "{ let k = i64:1; array::flat_map([k], |v| [|x| x?]) }",
            "{ let k = i64:1; array::map([k], |v| |r| r.a) }",
        ] {
            let (probes, _) = probes(body, 8);
            assert!(
                probes.iter().all(|p| p.kind != TmKind::LetExtract),
                "the callback reads its parameter's type: {body}"
            );
        }
        let (probes, _) =
            probes("{ let k = i64:1; array::map([k], |x: i64| select x { n => n }) }", 8);
        assert!(
            probes.iter().any(|p| p.kind == TmKind::LetExtract),
            "an annotated parameter is extractable"
        );
    }

    #[test]
    fn extract_does_not_cross_scopes() {
        for body in [
            // the callback lambda sits inside another lambda's body
            "{ let f = |y: i64| array::map([i64:1], |x| x + y); f(i64:1) }",
        ] {
            let (probes, _) = probes(body, 8);
            assert!(
                probes.iter().all(|p| p.kind != TmKind::LetExtract),
                "must not extract out of the callback's scope: {body}"
            );
        }
    }

    #[test]
    fn block_wrap_skips_parenthesized_connect() {
        let body = "{ let a = 0; ((a <- 1)); a }";
        let (probes, noparse) = probes(body, 16);
        assert_eq!(noparse, 0);
        for p in &probes {
            if p.kind == TmKind::BlockWrap {
                assert!(
                    !p.body.contains("tm__0 = (a <- 1)"),
                    "wrapped connect: {}",
                    p.body
                );
                assert!(
                    !p.body.contains("tm__0 = a <- 1"),
                    "wrapped connect: {}",
                    p.body
                );
            }
        }
    }

    #[test]
    fn default_materialize_skips_leaking_defaults() {
        let body = r#"{ let f = |#d = mod m dynamic { sig { val x: i64 }; source "let x = 1" }, y: i64| d; f(0) }"#;
        assert!(bodies(body, TmKind::DefaultMaterialize).is_empty());
    }

    #[test]
    fn stmt_permute_and_let_inline_respect_use_and_dynamic_sig_use() {
        let dyn_sig = r#"{ let g = |x: i64| x + 1; let h = |y: i64| { let _ = mod m dynamic { sig { use super::g; val v: i64 }; source "let v = g(2)" }; y }; (g(1), h(2)) }"#;
        assert!(
            bodies(dyn_sig, TmKind::StmtPermute).is_empty(),
            "stmt-permute must not swap past dynamic module sig `use super::g`"
        );
        assert!(
            bodies(dyn_sig, TmKind::LetInline).iter().all(|b| b.contains("let g =")),
            "let-inline must not delete `g` when imported by dynamic module sig"
        );
        let dyn_glob = r#"{ let g = |x: i64| x + 1; let h = |y: i64| { let _ = mod m dynamic { sig { use super::*; val v: i64 }; source "let v = g(2)" }; y }; (g(1), h(2)) }"#;
        assert!(
            bodies(dyn_glob, TmKind::StmtPermute).is_empty(),
            "stmt-permute must not swap past dynamic module sig glob `use super::*`"
        );
        assert!(
            bodies(dyn_glob, TmKind::LetInline).iter().all(|b| b.contains("let g =")),
            "let-inline must not delete `g` when dynamic module sig has glob `use`"
        );
    }

    #[test]
    fn await_and_seq_declarations_respected() {
        let aw = "{ let v = 1 + 2; seq { await(v) } }";
        assert!(
            bodies(aw, TmKind::BlockWrap)
                .iter()
                .all(|b| !b.contains("await({ let tm__0 =")),
            "block-wrap must not wrap await's variable ref"
        );
        assert!(
            bodies(aw, TmKind::LetInline).iter().all(|b| b.contains("let v =")),
            "let-inline must not inline a non-ref into await(v)"
        );
        let decl = "{ let x = { type T = i64; 1 }; seq { x + 1 } }";
        assert!(
            bodies(decl, TmKind::LetInline).iter().all(|b| b.contains("let x =")),
            "let-inline must not inline a declaration into seq"
        );
        let on_decl = "{ let t = 1; let x = { type T = i64; 1 }; on t { x + 1 } }";
        let (on_probes, _) = probes(on_decl, 8);
        assert!(
            on_probes
                .iter()
                .all(|p| p.kind != TmKind::LetInline || p.body.contains("let x =")),
            "let-inline must not inline a declaration into on"
        );
    }
}
