//! AST-to-AST lowering of `seq` (`design/seq_blocks.md`) to its
//! machine (`ExprKind::SeqMachine`, `node/seq_machine.rs`).
//!
//! Lets, connects, expression steps, `{ … }` blocks, `until`, and
//! `try … with`. `catch` is refused in a seq body. The machine installs
//! one handler that resets and rethrows; each try-body step carries a
//! generated handler that jumps to the with body. Every statement is a
//! step; the analysis decides which cycle each step enters in. A call
//! consumes one argument snapshot per entry.

use super::{
    ApplyExpr, Arg, ArgKind, Attr, BinOp, BindExpr, BindKind, ConnectKind, Decorations,
    Expr, ExprId, ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, Pattern,
    SelectExpr, SeqExpr, SeqKind, SeqTrigger, StructurePattern, TryWithExpr, WrittenAt,
};
use crate::{
    SourcePosition,
    env::Env,
    expr::{At, Name, Origin, OriginScope},
    ide::Lowered,
    stack::ensure_sufficient,
    typ::Type,
};
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::RefCell, iter, slice};
use triomphe::Arc;

mod fresh;
mod machine;
mod on;
mod queued;
mod rewrite;
pub use rewrite::free_binds;
#[cfg(test)]
mod test;

/// The synthetic root module prefix for lowered `core::*` helpers (`#core`),
/// unparseable from user source so local `mod core;` or `use ... as core;`
/// cannot shadow seq lowering helpers.
pub(crate) const CORE_ROOT: &str = "#core";

/// The label of a machine with no run in progress.
pub const IDLE: i64 = -1;

/// The prefix of a mutable `seq let mut` trigger cell: `#seqt<id>_<written>`.
const TRIGGER: &str = "#seqt";

/// The prefix of a run's snapshot of its trigger (`seq go`), or of an
/// immutable `seq let` trigger cell: `#seqti<id>_<written>`. Declared `let mut`
/// so the machine may write it each run, while marked
/// [`crate::env::Binder::SeqTrigger`] so user writes and `&mut` are refused
/// and its single run-start write stays closed to generic captures.
const IMMUT_TRIGGER: &str = "#seqti";

/// Separates a cell's numbers from each other and from the written name
/// it holds.
const CELL_SEP: char = '_';

/// Stands for `/` in a cell's written name, which a path must not split.
const PATH_SEP: char = '~';

/// The prefix of a `try`'s cell for the error its `with` binds:
/// `#seqe<id>_<written>`.
const CAUGHT: &str = "#seqe";

/// The cells named for what the program wrote, and how many numbers
/// precede the written name in each.
const WRITTEN_CELLS: [(&str, usize); 7] = [
    (IMMUT_TRIGGER, 1),
    (TRIGGER, 1),
    (ENTRY_SNAPSHOT, 3),
    (CAPTURE, 2),
    (CAUGHT, 1),
    (on::SAMPLE, 2),
    (on::TARGET, 2),
];

/// Whether `cell` is an immutable `seq let` trigger cell (`#seqti<id>_<name>`).
pub fn is_immut_trigger(cell: &str) -> bool {
    written_part(cell, IMMUT_TRIGGER, 1).is_some()
}

/// The cell `<numbered>_<written>`, which [`written_name`] reads back.
fn written_cell(numbered: &str, written: &str) -> ArcStr {
    let mut cell = CompactString::from(numbered);
    cell.push(CELL_SEP);
    cell.extend(written.chars().map(|c| if c == '/' { PATH_SEP } else { c }));
    ArcStr::from(cell.as_str())
}

/// The written part of `cell`, `prefix` and then `numbers` numbers.
fn written_part<'a>(cell: &'a str, prefix: &str, numbers: usize) -> Option<&'a str> {
    let mut rest = cell.strip_prefix(prefix)?;
    for _ in 0..numbers {
        let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
        rest = rest[digits..].strip_prefix(CELL_SEP).filter(|_| digits > 0)?;
    }
    (!rest.is_empty()).then_some(rest)
}

/// The path a program wrote for a cell of [`WRITTEN_CELLS`], through the
/// cells that read other cells.
pub fn written_name(cell: &str) -> Option<ModPath> {
    fn part(cell: &str) -> Option<&str> {
        WRITTEN_CELLS.iter().find_map(|(prefix, n)| written_part(cell, prefix, *n))
    }
    let mut written = part(cell)?;
    while let Some(inner) = part(written) {
        written = inner
    }
    Some(ModPath::from_iter(written.split(PATH_SEP).filter(|p| !p.is_empty())))
}

/// A seq's parts, as `desugar` matched them.
#[derive(Clone, Copy)]
struct Parts<'a> {
    spec: &'a Expr,
    trigger: Option<&'a SeqTrigger>,
    abort: Option<&'a Expr>,
    flush: Option<&'a Expr>,
    body: &'a Arc<[Expr]>,
}

thread_local! {
    /// Under a language server's check, what each cell the lowering in
    /// progress sends a written name to stands for.
    static LOWERED: RefCell<Option<LPooled<Vec<(ArcStr, Lowered)>>>> =
        const { RefCell::new(None) };
}

/// The cell `cell` stands for `written`: read or written by the source at
/// `site`, or declared at `decl` when the seq declares the name.
fn note_lowered(
    cell: &str,
    written: &str,
    site: Option<SourcePosition>,
    decl: Option<(SourcePosition, &Arc<Origin>)>,
) {
    if cell != written {
        LOWERED.with_borrow_mut(|l| {
            if let Some(l) = l {
                let lowered = Lowered {
                    written: ArcStr::from(written),
                    decl: decl.map(|(pos, ori)| (pos, ori.clone())),
                    sites: site.into_iter().collect(),
                };
                l.push((ArcStr::from(cell), lowered))
            }
        })
    }
}

/// The prefix of a step's entry snapshot, `let #seqs<id>_<n> = .. ~!
/// #seqsin<id>_<n>`: the sampled tuple of what the step reads, which its
/// reads take apart and nothing writes (`Machine::enter`).
const ENTRY_SNAPSHOT: &str = "#seqs";

/// The prefix of a step's value, `let #seqv.. = any(pc ~! v, v)`: `v`
/// fired at the step's entry with its standing value, then tracked
/// ([`entry_fire`], `Machine::step`).
const STEP_VALUE: &str = "#seqv";

/// The prefix of a `{ .. }` statement's item values (`Machine::lower_block`),
/// each a step value's kind.
const STATEMENT_VALUE: &str = "#seqb";

/// The prefix of the tuple a step's entry snapshot samples, `let
/// #seqsin<id>_<n> = (pc, ..)`.
const ENTRY_INPUT: &str = "#seqsin";

/// The binder of the machine's own handler.
const HANDLED: &str = "#seqcatch";

/// The parameter of the function a busy-drop filter samples by.
const SAMPLED: &str = "#seqarg";

/// The prefix of a machine's program counter.
const PC: &str = "#seqpc";

/// The prefix of a `seqq` request's capture of a variable its body reads,
/// `let #seqqcap<id>_<n>_<v> = capture(input.1.n or live v)`: the dequeued
/// request's snapshot of `v`, or `v` itself where a step writes it.
const CAPTURE: &str = "#seqqcap";

/// The prefix of the tuple a call a step issues takes its arguments
/// from, `let #seqargs<id> = (pc, ..)`.
const ISSUE_INPUT: &str = "#seqargs";

/// Whether `name` is the tuple a step's entry snapshot
/// ([`ENTRY_INPUT`]) or a call it issues ([`ISSUE_INPUT`]) samples
/// ([`entry_snapshot`]).
pub fn is_sampled_input(name: &str) -> bool {
    numbered(name, ENTRY_INPUT, &[2]) || numbered(name, ISSUE_INPUT, &[1])
}

/// Whether `name` is a step's entry clock (`#seqpc<id>`) or one of its entry
/// snapshot bindings (`#seqs<id>_<n>` or `#seqs<id>_<n>_<i>_<written>`).
pub fn is_step_entry(name: &str) -> bool {
    numbered(name, PC, &[1])
        || numbered(name, ENTRY_SNAPSHOT, &[2])
        || written_part(name, ENTRY_SNAPSHOT, 3).is_some()
}

/// `name` is `prefix` and then one of `parts` numbers joined by `_`.
fn numbered(name: &str, prefix: &str, parts: &[usize]) -> bool {
    name.strip_prefix(prefix).is_some_and(|rest| {
        parts.contains(&rest.split('_').count())
            && rest
                .split('_')
                .all(|p| !p.is_empty() && p.bytes().all(|b| b.is_ascii_digit()))
    })
}

/// The seq `spec` lowered to its machine, every expression of which
/// comes from `spec`'s source. Under a language server, the cells it
/// sends written names to are told to the IDE ([`Env::note_lowered`]).
pub fn desugar(spec: &Expr, env: &Env, scope: &ModPath) -> Result<Expr> {
    if !env.ide.is_lsp() {
        return lower(spec, env, scope);
    }
    let outer = LOWERED.replace(Some(LPooled::take()));
    let lowered = lower(spec, env, scope);
    let mut noted = LOWERED.replace(outer).unwrap_or_default();
    for (cell, l) in noted.drain(..) {
        env.note_lowered(cell, l)
    }
    lowered
}

/// `e` as `kind`, a new expression where `e` stood.
fn renewed(e: &Expr, kind: ExprKind) -> Expr {
    Expr {
        id: ExprId::new(),
        ori: e.ori.clone(),
        pos: e.pos,
        kind,
        dec: e.dec.clone(),
        str_form: e.str_form,
        radix: e.radix,
        end: e.end,
    }
}

/// `arg?` where the program wrote `original?`, or, lowered before, `written?`:
/// what a null raises names the operand as it was written.
fn qop(original: &Arc<Expr>, written: Option<&Arc<Expr>>, arg: Arc<Expr>) -> ExprKind {
    let original = written.unwrap_or(original);
    let written = (arg != *original).then(|| original.clone());
    ExprKind::Qop { arg, written }
}

/// `stmts` with each `await(e)` that is a statement of its own, or a
/// `let`'s whole value, as `live(core::once(e))` marked
/// [`ExprKind::SeqAwait`]: the step completes on the first fire of `e`
/// its machine owes it. One anywhere else is left for the compile to
/// refuse.
fn lower_awaits(stmts: &[Expr]) -> Result<Arc<[Expr]>> {
    let awaited = |a: &Expr, e: &Expr| -> Result<Expr> {
        let inner = e.unparen();
        if !matches!(inner.kind, ExprKind::Ref { .. }) {
            return Err(anyhow!(
                "`await(v)` takes only a variable name: bind the stream outside the seq \
                 (`let s = ..`) and `await(s)`"
            )
            .at(a));
        }
        let once = apply_core(inner.pos, "once", [(None, inner.clone())]);
        let marked = ExprKind::SeqAwait(Arc::new(once)).to_expr(inner.pos);
        Ok(renewed(a, ExprKind::Live(Arc::new(marked))))
    };
    // a statement, or the value of a `let` or `<-`
    let step = |s: &Expr| -> Result<Option<Expr>> {
        match &s.kind {
            ExprKind::Await(e) => Ok(Some(awaited(s, e)?)),
            ExprKind::TryWith(t) => {
                let lowered = TryWithExpr {
                    body: lower_awaits(&t.body)?,
                    handler: lower_awaits(&t.handler)?,
                    ..(**t).clone()
                };
                Ok(Some(renewed(s, ExprKind::TryWith(Arc::new(lowered)))))
            }
            _ => Ok(None),
        }
    };
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    out.reserve(stmts.len());
    for s in stmts {
        let next = match &s.kind {
            ExprKind::Bind(b) => match step(&b.value)? {
                Some(value) => {
                    let bind = BindExpr { value, ..(**b).clone() };
                    renewed(s, ExprKind::Bind(Arc::new(bind)))
                }
                None => s.clone(),
            },
            ExprKind::Connect { name, at, value, kind } => match step(value)? {
                Some(value) => renewed(
                    s,
                    ExprKind::Connect {
                        name: name.clone(),
                        at: *at,
                        value: Arc::new(value),
                        kind: *kind,
                    },
                ),
                None => s.clone(),
            },
            _ => step(s)?.unwrap_or_else(|| s.clone()),
        };
        out.push(next);
    }
    Ok(Arc::from_iter(out.drain(..)))
}

/// In a dynamic module, `seq` and `seqq` lower to calls through `core::*`,
/// which requires `use core;` in the module's sig.
fn require_core(spec: &Expr, env: &Env, scope: &ModPath, kind: &SeqKind) -> Result<()> {
    if env.lexical.load.own.is_none() {
        return Ok(());
    }
    let helpers: &[&str] = match kind {
        SeqKind::Plain => &["filter", "once", "uniq"],
        SeqKind::Queued { .. } => &["filter", "once", "uniq", "queue"],
        SeqKind::On | SeqKind::Fresh => return Ok(()),
    };
    for h in helpers {
        if env
            .lookup_bind(scope, &ModPath::from([CORE_ROOT, *h]))
            .map_err(|e| e.at(spec))?
            .is_none()
        {
            let what = match kind {
                SeqKind::Queued { .. } => "seqq",
                _ => "seq",
            };
            return Err(anyhow!(
                "{what} in a dynamic module requires `use core;` in its sig"
            )
            .at(spec));
        }
    }
    Ok(())
}

fn lower(spec: &Expr, env: &Env, scope: &ModPath) -> Result<Expr> {
    let _ori = OriginScope::enter(spec.ori.clone());
    let ExprKind::Seq(s) = &spec.kind else { bail!("BUG: seq lowering of a non-seq") };
    let SeqExpr { kind, trigger, abort, body } = &**s;
    require_core(spec, env, scope, kind)?;
    // only a body that awaits is written again
    fn awaits(stmts: &[Expr]) -> bool {
        stmts.iter().any(|s| {
            let step = match &s.kind {
                ExprKind::Bind(b) => &b.value,
                ExprKind::Connect { value, .. } => value,
                _ => s,
            };
            match &step.kind {
                ExprKind::Await(_) => true,
                ExprKind::TryWith(t) => awaits(&t.body) || awaits(&t.handler),
                _ => false,
            }
        })
    }
    let awaits = match kind {
        SeqKind::Plain | SeqKind::Queued { .. } if awaits(body) => {
            Some(lower_awaits(body)?)
        }
        _ => None,
    };
    let body = awaits.as_ref().unwrap_or(body);
    let seq = Parts {
        spec,
        trigger: trigger.as_ref(),
        abort: abort.as_deref(),
        flush: kind.flush().map(|e| &**e),
        body,
    };
    match (kind, seq.trigger) {
        (SeqKind::On, _) => on::desugar(&seq, env, scope),
        (SeqKind::Fresh, _) => fresh::desugar(&seq),
        (SeqKind::Queued { .. }, Some(SeqTrigger::Bind(b))) => {
            queued::desugar_let(&seq, b)
        }
        (SeqKind::Queued { .. }, _) => queued::desugar_queued(&seq, env, scope),
        (SeqKind::Plain, _) => {
            let aliases = trigger_aliases(&seq, env, scope);
            machine::desugar_plain(&seq, None, &aliases, env, scope)
        }
    }
}

fn refuse_rec(spec: &Expr, b: &BindExpr) -> Result<()> {
    if b.kind.is_rec() {
        return Err(
            anyhow!("a seq trigger cannot be rec: it has no self to recurse on").at(spec)
        );
    }
    Ok(())
}

/// The other spellings the body, abort and flush clauses read the
/// trigger's variable by (`use m::t; seq t { .. m::t .. }`), keyed as
/// reads are.
fn trigger_aliases(seq: &Parts, env: &Env, scope: &ModPath) -> SmallVec<[ArcStr; 2]> {
    let mut out: SmallVec<[ArcStr; 2]> = SmallVec::new();
    let Some(SeqTrigger::Expr(e)) = seq.trigger else { return out };
    let ExprKind::Ref { name } = &e.unparen().kind else { return out };
    let Ok(Some((_, b))) = env.lookup_bind(scope, name) else { return out };
    let (id, key) = (b.id, ref_key(name));
    let res = rewrite::Resolve::new(env, scope);
    let clauses = seq.abort.into_iter().chain(seq.flush).map(slice::from_ref);
    let mut imports: LPooled<Vec<Expr>> = LPooled::take();
    for c in iter::once(&seq.body[..]).chain(clauses) {
        imports.extend(rewrite::imported_reads(c, res).drain(..));
    }
    let stmts = seq.body.iter().chain(seq.abort).chain(seq.flush).chain(imports.iter());
    for s in stmts {
        s.fold((), &mut |(), e| {
            if let ExprKind::Ref { name: n }
            | ExprKind::Connect { name: n, kind: ConnectKind::Deref, .. } = &e.kind
                && ref_key(n) != key
                && !out.iter().any(|o| o.as_str() == ref_key(n))
                && let Ok(Some((_, other))) = env.lookup_bind(scope, n)
                && other.id == id
            {
                out.push(ArcStr::from(ref_key(n)))
            }
        })
    }
    out
}

/// The attribute the lowering puts on a `use`: its arguments are the names
/// of the statement's that the lowering reads by the paths they import, so
/// each import counts as read; no source can spell it.
pub const SEQ_READS: ArcStr = literal!("#seq-reads");

/// The attribute the lowering puts on a `let` of the machine's own state (its
/// `pc`, its cells, a `seqq`'s first credit), which is made at the machine's
/// first update and catches up at a wake; no source can spell it.
pub const MACHINE_STATE: ArcStr = literal!("#seq-state");

fn machine_state(e: Expr) -> Expr {
    with_internal_attr(e, MACHINE_STATE)
}

/// Attach an internal compiler attribute to `e`, preserving any existing
/// decorations.
fn with_internal_attr(e: Expr, name: ArcStr) -> Expr {
    with_attr(e, Attr { name, args: Arc::from_iter([]) })
}

fn with_attr(mut e: Expr, attr: Attr) -> Expr {
    let mut dec = e.dec.as_deref().cloned().unwrap_or_default();
    if !dec.attrs.iter().any(|a| a.name == attr.name) {
        dec.attrs = dec.attrs.iter().cloned().chain([attr]).collect();
        e.dec = Some(Arc::new(dec));
    }
    e
}

/// The attribute the lowering puts on a run event's select
/// ([`crate::CFlag::RunEvent`]); no source can spell it.
pub const RUN_EVENT: ArcStr = literal!("seq-run");

/// The attribute the lowering puts on a desugared `on` block so the compiler
/// tracks its dynamic scope; no source can spell it.
pub const ON_BLOCK: ArcStr = literal!("#on-block");

/// The attribute the lowering puts on an `on` block's event (`let #onk = e`),
/// which stands outside the block's scope; no source can spell it.
pub const ON_TRIGGER: ArcStr = literal!("#on-trigger");

/// The attribute the lowering puts on an `on` block's latched event pulse cell
/// (`let #onh = #onk ~! null`) so the compiler binds it onto the enclosing
/// `OnScope`; no source can spell it.
pub const ON_CLOCK: ArcStr = literal!("#on-clock");

/// The attribute the lowering puts on a `Deref` in a lambda written in an `on`
/// block. Called within that block, it is read at the lambda's calls and at the
/// event of the innermost block around the call; called outside it, it is an
/// ordinary one. No source can spell it.
pub const ON_DEREF: ArcStr = literal!("#on-deref");

/// The attribute the lowering puts on a `Deref` in a select arm or a guard of an
/// `on` block's own text, which is read at the block's event; no source can
/// spell it.
pub const ON_ARM_DEREF: ArcStr = literal!("#on-arm-deref");

/// The attribute the lowering puts on a strict sample of an `on` block's
/// latched pulse (`#onh ~! e`) inside a select arm, so it stays bottom before
/// the first event, fires at each event, rides between events, and re-reads
/// quietly when the arm wakes. No source can spell it.
pub const ON_ARM_SAMPLE: ArcStr = literal!("#on-arm-sample");

/// Whether a binding is a function: a trait method, or of a function type.
fn is_function(env: &Env, bind: &crate::env::Bind) -> bool {
    env.trait_methods.get(&bind.id).is_some()
        || bind.typ.with_deref(|t| matches!(t, Some(Type::Fn(_))))
}

/// Whether any of `stmts` reads the name `n` (including `*n <- ..`, which
/// reads the reference `n`).
fn reads_name(stmts: &[Expr], n: &str) -> bool {
    stmts.iter().any(|s| {
        s.fold(false, &mut |found, e| {
            found
                || matches!(
                    &e.kind,
                    ExprKind::Ref { name }
                        | ExprKind::Connect { name, kind: ConnectKind::Deref, .. }
                        if ref_key(name) == n
                )
        })
    })
}

/// Whether any of `stmts` reads or writes the name `n`.
fn mentions_name(stmts: &[Expr], n: &str) -> bool {
    stmts.iter().any(|s| {
        s.fold(false, &mut |found, e| {
            found
                || matches!(
                    &e.kind,
                    ExprKind::Ref { name } | ExprKind::Connect { name, .. }
                        if ref_key(name) == n
                )
        })
    })
}

/// `catch` is refused anywhere in a seq body: an install cannot produce
/// the value the next step waits for. So is `#[parallel]`: a seq runs
/// serially inside, so nothing under it forks. So are dynamic modules and
/// declarations (`use`, `mod`, `type`, `trait`, `impl`). A lambda literal
/// is its own dynamic scope, so its body and defaults are exempt.
fn refuse_in_seq(e: &Expr) -> Result<()> {
    let dynamic = |x: &Expr| {
        matches!(&x.kind, ExprKind::Module { value, .. }
            if matches!(**value, ModuleKind::Dynamic { .. }))
    };
    if let Some(m) = find_outside_lambdas(e, dynamic) {
        return Err(anyhow!(
            "a dynamic module is not allowed inside a seq: load it outside the seq"
        )
        .at(&m));
    }
    if let Some(d) = find_outside_lambdas(e, is_declaration) {
        return Err(declaration_refused(&d));
    }
    if let Some(c) = find_outside_lambdas(e, |x| matches!(x.kind, ExprKind::Catch(_))) {
        return Err(anyhow!(
            "catch is not allowed inside a seq: `?` aborts the run, \
             `try {{ .. }} with(e) {{ .. }}` handles it, and a catch around the \
             seq sees the abort"
        )
        .at(&c));
    }
    let parallel = |x: &Expr| {
        x.dec.as_ref().is_some_and(|d| d.attrs.iter().any(|a| a.name == "parallel"))
    };
    match find_outside_lambdas(e, parallel) {
        None => Ok(()),
        Some(p) => Err(anyhow!(
            "#[parallel] is not allowed inside a seq: a seq runs its steps serially, \
             so nothing under it forks"
        )
        .at(&p)),
    }
}

/// `Expr::fold` over every node that is not inside a lambda literal's
/// body or defaults, a module's body, or a nested seq/seqq/on/fresh's
/// body/abort/flush clauses: the lambda, module, or nested seq itself
/// (and a nested seq's trigger) is visited, its inner body is not.
fn fold_outside_lambdas<T>(e: &Expr, init: T, f: &mut impl FnMut(T, &Expr) -> T) -> T {
    ensure_sufficient(|| {
        let mut acc = Some(f(init, e));
        match &e.kind {
            ExprKind::Lambda(_) | ExprKind::Module { .. } => (),
            ExprKind::Seq(s) => {
                if let Some(t) = &s.trigger {
                    let v = acc.take().unwrap();
                    acc = Some(fold_outside_lambdas(t.expr(), v, f));
                }
            }
            _ => e.for_each_child(&mut |c| {
                let v = acc.take().unwrap();
                acc = Some(fold_outside_lambdas(c, v, f));
            }),
        }
        acc.unwrap()
    })
}

/// The first node satisfying `pred` that is not inside a lambda literal's
/// body or defaults.
fn find_outside_lambdas(e: &Expr, pred: impl Fn(&Expr) -> bool) -> Option<Expr> {
    fold_outside_lambdas(e, None, &mut |found: Option<Expr>, x| {
        found.or_else(|| pred(x).then(|| x.clone()))
    })
}

/// The variable a place expression is rooted at, if it names one,
/// looking through parentheses and `live(..)`.
fn place_root(mut e: &Expr) -> Option<&ModPath> {
    loop {
        e = match &e.kind {
            ExprKind::ExplicitParens(inner)
            | ExprKind::Live(inner)
            | ExprKind::ArrayRef { source: inner, .. }
            | ExprKind::TupleRef { source: inner, .. }
            | ExprKind::StructRef { source: inner, .. }
            | ExprKind::MapRef { source: inner, .. } => inner,
            ExprKind::Ref { name } => return Some(name),
            _ => return None,
        }
    }
}

/// `value` carrying a statement's decorations too: an attribute on a
/// seq statement annotates its computation, where the compiler applies
/// or refuses it.
fn decorated(value: &Expr, dec: &Option<Arc<Decorations>>) -> Expr {
    let Some(dec) = dec else { return value.clone() };
    let mut value = value.clone();
    value.dec = Some(match &value.dec {
        None => dec.clone(),
        Some(own) => Arc::new(Decorations {
            comments: own.comments.iter().chain(dec.comments.iter()).cloned().collect(),
            attrs: dec.attrs.iter().chain(own.attrs.iter()).cloned().collect(),
            eol: own.eol.clone().or_else(|| dec.eol.clone()),
            below: own.below.iter().chain(dec.below.iter()).cloned().collect(),
        }),
    });
    value
}

/// A `use`, `type`, `trait`, `impl` or static `mod`: a statement with no
/// value.
fn is_declaration(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Use { .. }
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => true,
        ExprKind::Module { value, .. } => !matches!(&**value, ModuleKind::Dynamic { .. }),
        _ => false,
    }
}

fn declaration_refused(e: &Expr) -> anyhow::Error {
    anyhow!(
        "a declaration is not a seq step: write it outside the seq or inside a lambda"
    )
    .at(e)
}

fn boolean(pos: SourcePosition, value: bool) -> Expr {
    ExprKind::Constant(Value::Bool(value)).to_expr(pos)
}

fn apply_core(
    pos: SourcePosition,
    name: &str,
    args: impl IntoIterator<Item = (Option<ArcStr>, Expr)>,
) -> Expr {
    ExprKind::Apply(ApplyExpr {
        function: Arc::new(
            ExprKind::Ref { name: ModPath::from([CORE_ROOT, name]) }.to_expr(pos),
        ),
        args: Arc::from_iter(args),
    })
    .to_expr(pos)
}

fn idle_of(pos: SourcePosition, pc: &str) -> Expr {
    select(
        pos,
        r#ref(pos, pc),
        [
            (
                pat_lit(Value::I64(IDLE)),
                ExprKind::Constant(Value::Bool(true)).to_expr(pos),
            ),
            (pat_wild(), ExprKind::Constant(Value::Bool(false)).to_expr(pos)),
        ],
    )
}

fn lambda_sampling(pos: SourcePosition, level: &str) -> Expr {
    let x = literal!(SAMPLED);
    ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter([Arg {
            comments: Default::default(),
            kind: ArgKind::Positional,
            pattern: StructurePattern::Bind(x.clone().into()),
            constraint: None,
            pos: WrittenAt(pos),
        }]),
        vargs: None,
        rtype: None,
        constraints: Arc::from(Vec::<(ArcStr, Type)>::new()),
        throws: None,
        body: LambdaBody::Expr(sample(pos, r#ref(pos, &x), r#ref(pos, level))),
    }))
    .to_expr(pos)
}

fn apply_filter(pos: SourcePosition, trig: Expr, pred: Expr) -> Expr {
    apply_core(pos, "filter", [(None, trig), (None, pred)])
}

fn simple_ref_name(e: &Expr) -> Option<ArcStr> {
    match &e.kind {
        ExprKind::Ref { name } => simple_name(name).map(ArcStr::from),
        _ => None,
    }
}

fn simple_name(p: &ModPath) -> Option<&str> {
    if Path::levels(&p.0) == 1 { Path::parts(&p.0).next() } else { None }
}

/// What a read of `p` is keyed by in a [`Names`] map: its name, or the
/// path a qualified read spells.
fn ref_key(p: &ModPath) -> &str {
    simple_name(p).unwrap_or(p.0.as_ref())
}

// CR claude for claude: [bug/low] `await` takes an event from before its run where the
// awaited value reads it through an expression this function wraps. In an arm of a
// step's select, `let y = select live(rep) { v => v + 1 }; seq go { let r = await(y); r }`
// answers at once with the `rep` that stood before the run, where `let y = live(rep) + 1`
// waits for the next one, as design/seq_blocks.md says (`await(e)`: a fire from before
// the run is not the run's). The scrutinee is lowered to `any(pc ~! v, v)`, and `pc` is a
// genuine event of this cycle, so the sample is `Tag::FIRED` whatever `v` is. A `let` in
// a step's block and an argument of a call there are wrapped too. The sample is what lets
// a step complete at its entry, so the wrapped value would have to keep the age of `v`.
// Both engines do this, and b30e3195f did. probe:
// design/review-2026-12-26/repro/fix27-c-01-await-select-in-step-arm.gx (fix27-c-01)
/// `e` fired at entry with its standing value, then tracked: `any(pc
/// ~! e, e)`. A compound `e` is bound once so its nodes are not
/// duplicated (a `?` inside it must raise once).
fn entry_fire(e: Expr, pc: &str) -> Expr {
    let pos = e.pos;
    let at_entry = |v: Expr| {
        ExprKind::BinOp {
            op: BinOp::StrictSample,
            lhs: Arc::new(r#ref(pos, pc)),
            rhs: Arc::new(v),
        }
        .to_expr(pos)
    };
    let any =
        |a: Expr, b: Expr| ExprKind::Any { args: Arc::from_iter([a, b]) }.to_expr(pos);
    match &e.kind {
        ExprKind::Ref { .. } | ExprKind::Constant(_) => {
            any(at_entry(e.with_kind(e.kind.clone())), e)
        }
        _ => {
            let v = format_compact!("{STEP_VALUE}{}", e.id.inner());
            block(
                pos,
                [
                    let_bind(pos, &v, None, e),
                    any(at_entry(r#ref(pos, &v)), r#ref(pos, &v)),
                ],
            )
        }
    }
}

/// The `until`s of the seq `spec`'s own body (a nested seq's are its own)
/// whose condition has no `live` part, reads through no reference and
/// calls nothing: read from the step's snapshot, it cannot change after
/// the step's entry. A `seqq let` has none of its own: it lowers to a
/// `seqq` over its body, whose untils they are.
pub fn fixed_untils(spec: &Expr) -> SmallVec<[Expr; 1]> {
    fn walk(e: &Expr, out: &mut SmallVec<[Expr; 1]>) {
        ensure_sufficient(|| match &e.kind {
            ExprKind::Seq(_) | ExprKind::Lambda(_) => (),
            ExprKind::Until(c) => {
                let mut moves = false;
                c.fold((), &mut |(), x| {
                    moves |= matches!(
                        x.kind,
                        ExprKind::Live(_) | ExprKind::Apply(_) | ExprKind::Deref(_)
                    )
                });
                if !moves {
                    out.push(e.clone())
                }
            }
            _ => e.for_each_child(&mut |c| walk(c, out)),
        })
    }
    let mut out = SmallVec::new();
    if let ExprKind::Seq(s) = &spec.kind
        && !matches!(
            (&s.kind, &s.trigger),
            (SeqKind::Queued { .. }, Some(SeqTrigger::Bind(_)))
        )
    {
        s.body.iter().for_each(|e| walk(e, &mut out));
    }
    out
}

/// The steps of the seq `spec`'s own body whose whole value is `live(v)`
/// over a variable: such a step completes at once on the value `v`
/// holds, as a plain read of it does, and waits for nothing. An `on` or
/// `fresh` block has no steps, and a `seqq let` lowers to a `seqq` over
/// its body, whose steps they are.
pub fn idle_lives(spec: &Expr) -> SmallVec<[Expr; 1]> {
    fn idle(e: &Expr) -> bool {
        matches!(&e.kind, ExprKind::Live(v) if matches!(v.kind, ExprKind::Ref { .. }))
    }
    fn walk(stmts: &[Expr], out: &mut SmallVec<[Expr; 1]>) {
        for s in stmts {
            // the statement, or the value of a `let` or `<-`
            let step = match &s.kind {
                ExprKind::Bind(b) => &b.value,
                ExprKind::Connect { value, .. } => value,
                _ => s,
            };
            match &step.kind {
                ExprKind::TryWith(t) => {
                    walk(&t.body, out);
                    walk(&t.handler, out)
                }
                _ if idle(step) => out.push(step.clone()),
                _ => (),
            }
        }
    }
    let mut out = SmallVec::new();
    if let ExprKind::Seq(s) = &spec.kind
        && matches!(
            (&s.kind, &s.trigger),
            (SeqKind::Plain, _)
                | (SeqKind::Queued { .. }, None | Some(SeqTrigger::Expr(_)))
        )
    {
        walk(&s.body, &mut out)
    }
    out
}

/// Each expression in `e` that may read a variable of the seq's world: all
/// but a call's function named by a `Ref` ([`callee_ref`]), and, unless
/// `nested`, those under a `live` and in a nested seq, which takes its own
/// snapshots.
fn captured(e: &Expr, nested: bool, f: &mut impl FnMut(&Expr)) {
    ensure_sufficient(|| {
        if !nested && matches!(e.kind, ExprKind::Live(_) | ExprKind::Seq(_)) {
            return;
        }
        f(e);
        if let ExprKind::Module { value, .. } = &e.kind {
            if let ModuleKind::Dynamic { source, .. } = &**value {
                captured(source, nested, f);
            }
            return;
        }
        let callee = callee_ref(e);
        e.for_each_child(&mut |c| {
            if !callee.is_some_and(|k| std::ptr::eq(k, c)) {
                captured(c, nested, f)
            }
        });
    })
}

/// The function of a call `e` when a `Ref` names it: the call reads the
/// binding where it resolves it, never a snapshot or a capture of it.
fn callee_ref(e: &Expr) -> Option<&Expr> {
    match &e.kind {
        ExprKind::Apply(a) if matches!(a.function.kind, ExprKind::Ref { .. }) => {
            Some(&a.function)
        }
        _ => None,
    }
}

/// `e` with each `live(x)` of this seq's written as `x`, its reads having
/// been kept from the step's snapshot. A nested seq's body and clauses
/// are its own; its trigger belongs to the outer step.
fn strip_live(e: &Expr) -> Expr {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Live(x) => strip_live(x),
        ExprKind::Seq(s) => match &s.trigger {
            None => e.clone(),
            Some(trigger) => renewed(
                e,
                ExprKind::Seq(Arc::new(SeqExpr {
                    kind: s.kind.clone(),
                    trigger: Some(trigger.map(strip_live)),
                    abort: s.abort.clone(),
                    body: s.body.clone(),
                })),
            ),
        },
        _ => e.map_children(&mut strip_live),
    })
}

fn inline_lambda(mut e: &Expr) -> bool {
    while let ExprKind::ExplicitParens(inner) = &e.kind {
        e = inner;
    }
    matches!(e.kind, ExprKind::Lambda(_))
}

/// Whether `e` evaluates directly to a lambda literal through grouping
/// parentheses, `live(..)`, and pass-through samples (`~`, `~!`), matching
/// the shapes `Bind` treats as a direct lambda definition.
fn direct_lambda(mut e: &Expr) -> bool {
    loop {
        match &e.kind {
            ExprKind::ExplicitParens(inner) | ExprKind::Live(inner) => e = inner,
            ExprKind::BinOp { op: BinOp::Sample | BinOp::StrictSample, rhs, .. } => {
                e = rhs
            }
            ExprKind::Lambda(_) => return true,
            _ => return false,
        }
    }
}

/// `input` as it stands at the entry clock `pc`, or at its first arrival
/// if it was absent then, held until the next entry: `any(pc,
/// once(input)) ~! input`.
fn entry_snapshot(pos: SourcePosition, pc: &str, input: &str) -> Expr {
    let ready = apply_core(pos, "once", [(None, r#ref(pos, input))]);
    ExprKind::BinOp {
        op: BinOp::StrictSample,
        lhs: Arc::new(
            ExprKind::Any { args: Arc::from_iter([r#ref(pos, pc), ready]) }.to_expr(pos),
        ),
        rhs: Arc::new(r#ref(pos, input)),
    }
    .to_expr(pos)
}

fn let_bind(pos: SourcePosition, name: &str, typ: Option<Type>, value: Expr) -> Expr {
    let_pat(pos, BindKind::Plain, StructurePattern::Bind(Name::from(name)), typ, value)
}

fn let_mut_bind(pos: SourcePosition, name: &str, typ: Option<Type>, value: Expr) -> Expr {
    let pat = StructurePattern::Bind(Name::from(name));
    machine_state(let_pat(pos, BindKind::Mut, pat, typ, value))
}

fn let_pat(
    pos: SourcePosition,
    kind: BindKind,
    pattern: StructurePattern,
    typ: Option<Type>,
    value: Expr,
) -> Expr {
    ExprKind::Bind(Arc::new(BindExpr { kind, pattern, typ, value })).to_expr(pos)
}

fn connect(pos: SourcePosition, name: &str, value: Expr) -> Expr {
    connect_path(
        pos,
        ModPath::from([name]),
        WrittenAt::NOWHERE,
        ConnectKind::Internal,
        value,
    )
}

fn connect_path(
    pos: SourcePosition,
    name: ModPath,
    at: WrittenAt,
    kind: ConnectKind,
    value: Expr,
) -> Expr {
    ExprKind::Connect { name, at, value: Arc::new(value), kind }.to_expr(pos)
}

fn r#ref(pos: SourcePosition, name: &str) -> Expr {
    ExprKind::Ref { name: ModPath::from([name]) }.to_expr(pos)
}

fn never(pos: SourcePosition) -> Expr {
    ExprKind::Never { typ: None, args: Arc::from(Vec::<Expr>::new()) }.to_expr(pos)
}

fn integer(pos: SourcePosition, value: i64) -> Expr {
    ExprKind::Constant(Value::I64(value)).to_expr(pos)
}

fn sample(pos: SourcePosition, lhs: Expr, rhs: Expr) -> Expr {
    ExprKind::BinOp { op: BinOp::Sample, lhs: Arc::new(lhs), rhs: Arc::new(rhs) }
        .to_expr(pos)
}

fn guard(e: Expr) -> Expr {
    let pos = e.pos;
    ExprKind::SeqGuard(Arc::new(e)).to_expr(pos)
}

fn select(
    pos: SourcePosition,
    arg: Expr,
    arms: impl IntoIterator<Item = (Pattern, Expr)>,
) -> Expr {
    ExprKind::Select(SelectExpr { arg: Arc::new(arg), arms: Arc::from_iter(arms) })
        .to_expr(pos)
}

fn block(pos: SourcePosition, exprs: impl IntoIterator<Item = Expr>) -> Expr {
    let mut exprs: LPooled<Vec<Expr>> = exprs.into_iter().collect();
    match exprs.len() {
        0 => never(pos),
        1 => exprs.pop().unwrap(),
        _ => ExprKind::Block { exprs: Arc::from_iter(exprs.drain(..)) }.to_expr(pos),
    }
}

fn pat_bind(name: &str) -> Pattern {
    Pattern {
        type_predicate: None,
        structure_predicate: StructurePattern::Bind(Name::from(name)),
        guard: None,
        pos: WrittenAt::NOWHERE,
        end: WrittenAt::NOWHERE,
    }
}

fn pat_wild() -> Pattern {
    Pattern {
        type_predicate: None,
        structure_predicate: StructurePattern::Ignore,
        guard: None,
        pos: WrittenAt::NOWHERE,
        end: WrittenAt::NOWHERE,
    }
}

fn pat_lit(v: Value) -> Pattern {
    Pattern {
        type_predicate: None,
        structure_predicate: StructurePattern::literal(v),
        guard: None,
        pos: WrittenAt::NOWHERE,
        end: WrittenAt::NOWHERE,
    }
}
