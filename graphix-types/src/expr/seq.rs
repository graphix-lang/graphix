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
    ApplyExpr, Arg, ArgKind, Attr, BinOp, BindExpr, CatchExpr, CatchRole, Decorations,
    Expr, ExprId, ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, Pattern,
    SelectExpr, SeqCaptureExpr, SeqExpr, SeqKind, SeqMachineExpr, SeqStep, SeqTrigger,
    StructurePattern, TraitExpr, TraitMethod, TryWithExpr, WrittenAt,
};
use crate::{
    BindId, SourcePosition,
    env::Env,
    expr::{At, Name, Origin, OriginScope},
    ide::Lowered,
    stack::ensure_sufficient,
    typ::{TVar, Type},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use indexmap::IndexMap;
use netidx_core::path::Path;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::cell::RefCell;
use triomphe::Arc;

mod fresh;
mod on;

/// The synthetic root module prefix for lowered `core::*` helpers (`#core`),
/// unparseable from user source so local `mod core;` or `use ... as core;`
/// cannot shadow seq lowering helpers.
pub(crate) const CORE_ROOT: &str = "#core";

/// The label of a machine with no run in progress.
pub const IDLE: i64 = -1;

/// Where the rewrite sends a name. A cell (a `seq let` trigger's name, a
/// try's `e`) takes every use. A snapshot (a trigger's value), a capture
/// (a `seqq` request's external values) and an entry (a step's snapshot)
/// take only reads: a write, a `&` or a call's function reaches the
/// variable itself. A nested seq takes its own entries, and a `live`
/// neither. A local identifies a completed let for later steps' snapshots
/// and hides outer bindings of the same name.
/// A function is a local or outer name bound to a function: it stays
/// itself, and an issued call takes it at the call site, where the call
/// resolves it.
#[derive(Clone)]
enum Redirect {
    Cell(ArcStr),
    Snapshot(ArcStr),
    Capture(ArcStr),
    Entry(ArcStr),
    Local(ArcStr),
    Function(ArcStr),
    /// A pattern bind of a scrutinee read live: read live, as its source.
    Live(ArcStr),
}

impl Redirect {
    fn name(&self) -> &ArcStr {
        match self {
            Self::Cell(n)
            | Self::Snapshot(n)
            | Self::Capture(n)
            | Self::Entry(n)
            | Self::Local(n)
            | Self::Function(n)
            | Self::Live(n) => n,
        }
    }

    fn snapshot(&self) -> bool {
        matches!(self, Self::Snapshot(_) | Self::Capture(_) | Self::Entry(_))
    }
}

type Names = AHashMap<ArcStr, Redirect>;

#[derive(Clone, Copy)]
enum Rewrite<'a> {
    Bindings,
    Issue(Issue<'a>),
}

/// How a step issues its calls: on the machine's `pc`.
#[derive(Clone, Copy)]
struct Issue<'a> {
    pc: &'a str,
}

/// Resolution context for glob `use` shadowing during AST rewrites.
#[derive(Clone, Copy)]
struct Resolve<'a> {
    env: &'a Env,
    scope: &'a ModPath,
}

impl Resolve<'_> {
    fn glob_binds(&self, prefix: &[&str], key: &str) -> bool {
        if self.env.use_anchor(self.scope, prefix).ok().flatten().is_none() {
            return false;
        }
        if key.starts_with('/') {
            let Some(first) = Path::parts(key).next() else { return false };
            let path = ModPath::from_iter(prefix.iter().copied().chain([first]));
            !matches!(self.env.canonical_modpath(self.scope, &path), Ok(None))
        } else {
            let path = ModPath::from_iter(prefix.iter().copied().chain([key]));
            !matches!(self.env.lookup_bind(self.scope, &path), Ok(None))
        }
    }
}

/// Block-local `mod`, `trait`, and `use` declarations tracked alongside
/// `Resolve` so a glob `use` of a locally declared or aliased module or trait
/// shadows only the keys it binds.
struct LocalScope<'a> {
    res: Resolve<'a>,
    mods: SmallVec<[(&'a str, &'a ModuleKind); 2]>,
    traits: SmallVec<[(&'a str, &'a TraitExpr); 1]>,
    uses: SmallVec<[(&'a str, &'a ModPath); 2]>,
}

impl<'a> LocalScope<'a> {
    fn new(res: Resolve<'a>) -> Self {
        Self {
            res,
            mods: SmallVec::new(),
            traits: SmallVec::new(),
            uses: SmallVec::new(),
        }
    }

    fn key_matches(key: &str, name: &str) -> bool {
        key == name || (key.starts_with('/') && Path::parts(key).next() == Some(name))
    }

    fn module_binds(&self, kind: &ModuleKind, key: &str) -> bool {
        let ModuleKind::Resolved { exprs, .. } = kind else { return false };
        let simple = !key.starts_with('/');
        let first = if simple { key } else { Path::parts(key).next().unwrap_or("") };
        for s in exprs.iter() {
            match &s.kind {
                ExprKind::Bind(b) if simple => {
                    let mut hit = false;
                    b.pattern.with_names(&mut |n| hit |= n.as_str() == key);
                    if hit {
                        return true;
                    }
                }
                ExprKind::Module { name, .. } if !simple && name.as_str() == first => {
                    return true;
                }
                ExprKind::Trait(t) if simple => {
                    if t.methods.iter().any(|m| m.name.as_str() == key) {
                        return true;
                    }
                }
                ExprKind::Use { names, .. } => {
                    for u in names.iter() {
                        if u.is_glob() {
                            let parts: SmallVec<[&str; 4]> =
                                Path::parts(&u.path.0).collect();
                            if let Some((_, p)) = parts.split_last()
                                && self.res.glob_binds(p, key)
                            {
                                return true;
                            }
                        } else if u.bound_name() == Some(first) {
                            return true;
                        }
                    }
                }
                _ => (),
            }
        }
        false
    }

    fn find_local_mod(&self, prefix: &[&str]) -> Option<&'a ModuleKind> {
        let (&first, rest) = prefix.split_first()?;
        let mut cur = self.mods.iter().rev().find(|(n, _)| *n == first)?.1;
        for &seg in rest {
            let ModuleKind::Resolved { exprs, .. } = cur else { return None };
            cur = exprs.iter().rev().find_map(|e| match &e.kind {
                ExprKind::Module { name, value } if name.as_str() == seg => {
                    Some(&**value)
                }
                _ => None,
            })?;
        }
        Some(cur)
    }

    fn find_local_trait(&self, prefix: &[&str]) -> Option<&'a TraitExpr> {
        let [name] = prefix else { return None };
        self.traits.iter().rev().find(|(n, _)| n == name).map(|(_, t)| *t)
    }

    fn trait_binds(t: &TraitExpr, key: &str) -> bool {
        !key.starts_with('/') && t.methods.iter().any(|m| m.name.as_str() == key)
    }

    fn glob_binds(&self, prefix: &[&str], key: &str) -> bool {
        if let Some(m) = self.find_local_mod(prefix) {
            return self.module_binds(m, key);
        }
        if let Some(t) = self.find_local_trait(prefix) {
            return Self::trait_binds(t, key);
        }
        let mut expanded: SmallVec<[&str; 6]> = prefix.iter().copied().collect();
        for _ in 0..8 {
            let Some(&first) = expanded.first() else { break };
            let Some((_, target)) = self.uses.iter().rev().find(|(n, _)| *n == first)
            else {
                break;
            };
            let mut next: SmallVec<[&str; 6]> = Path::parts(&target.0).collect();
            next.extend_from_slice(&expanded[1..]);
            if next == expanded {
                break;
            }
            expanded = next;
            if let Some(m) = self.find_local_mod(&expanded) {
                return self.module_binds(m, key);
            }
            if let Some(t) = self.find_local_trait(&expanded) {
                return Self::trait_binds(t, key);
            }
        }
        self.res.glob_binds(&expanded, key)
    }

    // XCR claude for gemini: [bug/high] `seq`, `seqq`, and `on` lowering does not model
    // block-local `use` declarations (and `LocalScope::shadow` also omits
    // `ExprKind::Trait` methods). First, `Machine::snapshot`, `desugar_queued`, and
    // `on::desugar` resolve outer reads solely via `env.lookup_bind` in the enclosing
    // scope blind to local `use`s, so variables imported by `use m::x`, `use m::*`,
    // `use m::x as q`, or `use m; m::x` inside a `seq`/`seqq` step block or `on` block
    // get no entry/capture/sample cell: mutable module bindings read live and constant
    // module bindings in `on` fire at Cycle 0 and never on the clock. Second,
    // `rewrite_stmts` and `Machine::lower_block` call `LocalScope::shadow` only after
    // rewriting each statement even though `use` applies block-wide, so `{ let y = x;
    // use m::x; y }` beside an outer `let x` redirects `x` to the outer snapshot and
    // warns `unused import`; similarly, `LocalScope::shadow` omitting `ExprKind::Trait`
    // lets `seq let m = 1` hijack `m(self)` inside a trait default body. Pre-scan each
    // statement list's `use` declarations before rewriting its statements, shadow
    // `ExprKind::Trait` methods inside trait defaults, and resolve reads through active
    // local `use` imports when collecting outer samples, snapshots, and captures.
    // probe: design/review-2026-12-12/repro/x-seq-sampling-use-in-step-block.sh
    // (x-seq-sampling-01)
    // 2026-12-13 gemini: Eric ruled (2026-12-13): Language Simplification 2 — forbid
    // declarations (use, mod, type, trait, impl) anywhere inside on blocks and seq/seqq
    // step sub-blocks outside lambda literals (extending seq's existing 'a declaration
    // is not a seq step' rule uniformly).
    // 2026-12-13 gemini: Refused declarations outside lambdas in seq/seqq
    // (refuse_in_seq) and updated rewrite_stmts/LocalScope to pre-scan mod/trait/use
    // block-wide inside lambdas and shadow trait methods inside defaults; pinned by
    // lang::seq_lowering::{lowering_refusals, declaration_in_lambda_in_seq,
    // use_shadows} and lang::modules::seq_bare_module_outside_lambda_refused.
    /// Drop from `map` the names statement `e` binds for the statements
    /// after it: a `let`'s, a `mod`'s, and a `use`'s (a glob drops only
    /// what its module binds). A `let` of one name to a lambda literal
    /// makes its name a function.
    fn shadow(&mut self, e: &'a Expr, map: &mut Names) {
        match &e.kind {
            ExprKind::Bind(b) => match b.pattern.single_bind() {
                Some(n) if inline_lambda(&b.value) => {
                    map.insert(n.clone(), Redirect::Function(n.clone()));
                }
                _ => b.pattern.with_names(&mut |n| {
                    map.remove(n);
                }),
            },
            ExprKind::Module { name, value } => {
                self.mods.push((name.as_str(), value));
                map.retain(|k, _| !Self::key_matches(k, name));
            }
            ExprKind::Trait(t) => {
                self.traits.push((t.name.as_str(), t));
                map.retain(|k, _| !Self::key_matches(k, &t.name.name));
            }
            ExprKind::Use { names, .. } => {
                for u in names.iter() {
                    if u.is_glob() {
                        let parts: SmallVec<[&str; 4]> = Path::parts(&u.path.0).collect();
                        if let Some((_, prefix)) = parts.split_last() {
                            map.retain(|k, _| !self.glob_binds(prefix, k));
                        }
                    } else if let Some(n) = u.bound_name() {
                        self.uses.push((n, &u.path));
                        map.retain(|k, _| !Self::key_matches(k, n));
                    }
                }
            }
            _ => (),
        }
    }
}

impl Rewrite<'_> {
    fn deferred(self) -> Self {
        match self {
            Self::Issue(_) => Self::Bindings,
            mode => mode,
        }
    }
}

/// The prefix of a run's snapshot of its trigger, or of a name a `seq
/// let` binds: `#seqt<id>_<written>`.
const TRIGGER: &str = "#seqt";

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
const WRITTEN_CELLS: [(&str, usize); 6] = [
    (TRIGGER, 1),
    (ENTRY_SNAPSHOT, 3),
    (CAPTURE, 2),
    (CAUGHT, 1),
    (on::SAMPLE, 2),
    (on::TARGET, 2),
];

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

/// Whether `name` is the tuple a step's entry snapshot samples
/// ([`ENTRY_INPUT`]).
pub fn is_entry_input(name: &str) -> bool {
    numbered(name, ENTRY_INPUT, &[2])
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

// XCR claude for gemini: [bug/high] `lower_awaits` lowers `await(e)` to
// `live(SeqAwait(core::once(e)))` evaluated inside its step under `View::Step` (a birth
// where constants and lambda literals fire and static calls run born). Consequently,
// whenever `e` is a compound expression containing a constant, lambda, call, or index —
// such as `await(filter(ev, |n| n > 0))`, `await(ev + 1)`, `await((ev, 1))`,
// `await("e=[ev]")`, `await(double(ev))`, `await(select ev { ... })`, or
// `await(evs[0]$)` — `e` fires immediately at step entry over stale pre-run values and
// completes `once` with the event from before the run (and consecutive steps `await(y);
// await(y + 1)` both complete on a single fire of `y`), violating
// `design/seq_blocks.md` in both engines with no warning (`*r` and dynamic callees also
// have runtime tracking bugs in `SeqMachine::awaited`). Decide whether to evaluate
// `await(e)`'s operand outside step birth (e.g. hoisting free operands or adding a
// non-firing init view for constants/lambdas) or refuse compound operands and direct
// users to bind them outside the seq. (CallSite::update_call could alternatively
// evaluate await arguments under View::Wake on rebirth and clear CFlag::SeqStep inside
// SeqAwait.) probe:
// design/review-2026-12-12/repro/x-engine-seq-errors-await-compound-takes-stale-event.gx
// (x-engine-seq-errors-01)
// 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — restrict await(v) to a bare
// variable reference (refusing compound operands, derefs, calls, etc. at compile time
// with a clear message directing users to bind the stream outside the seq and await that
// variable).
// 2026-12-13 gemini: Restricted await(v) in lower_awaits to bare variable references
// (unparenthesized ExprKind::Ref), updated typemorph.rs guards, and blessed affected
// finding; pinned by lang::seq_await::{await_compound_expr_is_refused,
// await_call_is_refused, await_deref_is_refused, await_parenthesized_var_is_accepted,
// await_over_nested_defaulted_lambda_compound_is_refused} and
// typemorph::tests::await_and_seq_declarations_respected.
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
    // XCR gemini for gemini: [bug/high] Both `awaits` and `lower_awaits` unwrap
    // `ExprKind::Bind` and bare statements but omit `ExprKind::Connect`, unlike
    // `try_of` which handles `Bind`, `Connect`, and bare statements. As a result, a
    // valid `await` step inside `out <- try { let a = await(ev); a } with(e) { 0 }` is
    // skipped by `lower_awaits` and wrongly refused at compile time as a misplaced
    // `await`, even though `let tmp = try { let a = await(ev); a } with(e) { 0 }; out
    // <- tmp` checks and runs. Handle `ExprKind::Connect` alongside `ExprKind::Bind` in
    // both `awaits` and `lower_awaits` (matching `try_of`'s statement shapes). probe:
    // design/review-2026-12-12/repro/t-seq-connect-try-await.gx (t-seq-11)
    // 2026-12-13 gemini: Handled ExprKind::Connect in lower_awaits, awaits, and
    // idle_lives so out <- await(v) and out <- try { await(v) } lower cleanly; pinned
    // by lang::seq_await::await_inside_connect_try_and_connect_await.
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
            ExprKind::Connect { name, at, value, deref } => match step(value)? {
                Some(value) => renewed(
                    s,
                    ExprKind::Connect {
                        name: name.clone(),
                        at: *at,
                        value: Arc::new(value),
                        deref: *deref,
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
        (SeqKind::Queued { .. }, Some(SeqTrigger::Bind(b))) => desugar_let(&seq, b),
        (SeqKind::Queued { .. }, _) => desugar_queued(&seq, env, scope),
        (SeqKind::Plain, _) => {
            let aliases = trigger_aliases(&seq, env, scope);
            desugar_plain(&seq, None, &aliases, env, scope)
        }
    }
}

/// What a `seqq` hands its machine: the credit clock an abort returns a
/// credit on, and the queue its flush empties.
struct Queue<'a> {
    clock: &'a str,
    /// The variable the flush is written to when the flush reads the run's
    /// request, a cycle late, and the count of requests it carries: the
    /// queue keeps those that arrived with the flush or after. `None` when
    /// the queue reads the flush event itself, in its own cycle.
    flush: Option<(&'a str, &'a str)>,
    /// The queue and the lets that read it: emitted after a flush the
    /// queue reads, before the events that read the run's request.
    lets: LPooled<Vec<Expr>>,
    /// The cells the lets bind to the run's captures.
    captures: LPooled<AHashSet<ArcStr>>,
}

fn refuse_rec(spec: &Expr, b: &BindExpr) -> Result<()> {
    if b.rec {
        return Err(
            anyhow!("a seq trigger cannot be rec: it has no self to recurse on").at(spec)
        );
    }
    Ok(())
}

/// `seqq let pat = e { body }` is `{ let seqbind = e; seqq seqbind { let
/// pat = seqbind; body } }`: a run destructures the request it dequeued,
/// and so does an abort or flush event. The request is never the body's
/// own name, which a body write would enqueue.
fn desugar_let(seq: &Parts, b: &BindExpr) -> Result<Expr> {
    let pos = seq.spec.pos;
    refuse_rec(seq.spec, b)?;
    let BindExpr { pattern, typ, value, .. } = b;
    let name = ArcStr::from(format_compact!("#seqbind{}", seq.spec.id.inner()).as_str());
    let destructure = let_pat(pos, pattern.clone(), typ.clone(), r#ref(pos, &name));
    let mut bound: SmallVec<[ArcStr; 4]> = SmallVec::new();
    pattern.with_names(&mut |n| bound.push(n.clone()));
    let event = |e: &Expr| {
        if bound.iter().any(|n| mentions_name(std::slice::from_ref(e), n)) {
            Arc::new(block(e.pos, [destructure.clone(), e.clone()]))
        } else {
            Arc::new(e.clone())
        }
    };
    let body = Arc::from_iter(
        std::iter::once(destructure.clone()).chain(seq.body.iter().cloned()),
    );
    let queued = ExprKind::Seq(Arc::new(SeqExpr {
        kind: SeqKind::Queued { flush: seq.flush.map(&event) },
        trigger: Some(SeqTrigger::Expr(Arc::new(r#ref(pos, &name)))),
        abort: seq.abort.map(&event),
        body,
    }))
    .to_expr(pos);
    Ok(block(pos, [let_bind(pos, &name, typ.clone(), value.clone()), queued]))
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
    let stmts = seq.body.iter().chain(seq.abort).chain(seq.flush);
    for s in stmts {
        s.fold((), &mut |(), e| {
            if let ExprKind::Ref { name: n }
            | ExprKind::Connect { name: n, deref: true, .. } = &e.kind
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

/// `p` with every bound name rewritten by `rename` (preserving positions and
/// struct field names).
fn rename_pattern(
    p: &StructurePattern,
    rename: &impl Fn(&str) -> ArcStr,
) -> StructurePattern {
    let rn = |n: &Name| Name { name: rename(n.as_str()), at: n.at };
    ensure_sufficient(|| match p {
        StructurePattern::Ignore => StructurePattern::Ignore,
        StructurePattern::Literal { all, value, form } => StructurePattern::Literal {
            all: all.as_ref().map(rn),
            value: value.clone(),
            form: *form,
        },
        StructurePattern::Bind(n) => StructurePattern::Bind(rn(n)),
        StructurePattern::Slice { list, all, binds } => StructurePattern::Slice {
            list: *list,
            all: all.as_ref().map(rn),
            binds: Arc::from_iter(binds.iter().map(|b| rename_pattern(b, rename))),
        },
        StructurePattern::SlicePrefix { list, all, prefix, tail } => {
            StructurePattern::SlicePrefix {
                list: *list,
                all: all.as_ref().map(rn),
                prefix: Arc::from_iter(prefix.iter().map(|b| rename_pattern(b, rename))),
                tail: tail.as_ref().map(rn),
            }
        }
        StructurePattern::SliceSuffix { all, head, suffix } => {
            StructurePattern::SliceSuffix {
                all: all.as_ref().map(rn),
                head: head.as_ref().map(rn),
                suffix: Arc::from_iter(suffix.iter().map(|b| rename_pattern(b, rename))),
            }
        }
        StructurePattern::Tuple { all, binds } => StructurePattern::Tuple {
            all: all.as_ref().map(rn),
            binds: Arc::from_iter(binds.iter().map(|b| rename_pattern(b, rename))),
        },
        StructurePattern::Variant { all, tag, binds } => StructurePattern::Variant {
            all: all.as_ref().map(rn),
            tag: tag.clone(),
            binds: Arc::from_iter(binds.iter().map(|b| rename_pattern(b, rename))),
        },
        StructurePattern::Abstract { all, name, at, bind } => {
            StructurePattern::Abstract {
                all: all.as_ref().map(rn),
                name: name.clone(),
                at: *at,
                bind: Arc::new(rename_pattern(bind, rename)),
            }
        }
        StructurePattern::Struct { exhaustive, all, binds } => StructurePattern::Struct {
            exhaustive: *exhaustive,
            all: all.as_ref().map(rn),
            binds: Arc::from_iter(
                binds
                    .iter()
                    .map(|(f, b, at)| (f.clone(), rename_pattern(b, rename), *at)),
            ),
        },
        StructurePattern::Or(alts) => StructurePattern::Or(Arc::from_iter(
            alts.iter().map(|a| rename_pattern(a, rename)),
        )),
    })
}

/// The trigger a machine filters, and the run's snapshot of it: the cell
/// declarations, the writes the start event makes into them, and the
/// body's names for them. A bare variable's reads see the value the run
/// started with; the names a `seq let` binds are the body's own.
fn trigger_snapshot(
    seq: &Parts,
    go: &str,
    decls: &mut SmallVec<[Expr; 2]>,
    writes: &mut SmallVec<[Expr; 2]>,
    visible: &mut Names,
    aliases: &[ArcStr],
) -> Result<Expr> {
    let Parts { spec, trigger, body, .. } = *seq;
    let (pos, id) = (spec.pos, spec.id.inner());
    let cell = |n: &str| written_cell(&format_compact!("{TRIGGER}{id}"), n);
    match trigger {
        None => Ok(boolean(pos, true)),
        Some(SeqTrigger::Expr(e)) => {
            // the abort clause reads the run's trigger too
            let reads = |n: &str| {
                reads_name(body, n)
                    || seq.abort.is_some_and(|a| reads_name(std::slice::from_ref(a), n))
            };
            let inner = e.unparen();
            if let ExprKind::Ref { name } = &inner.kind
                && let n = ArcStr::from(ref_key(name))
                && (reads(&n) || aliases.iter().any(|a| reads(a)))
            {
                let c = cell(&n);
                decls.push(let_bind(inner.pos, &c, None, never(inner.pos)));
                writes.push(connect(pos, &c, r#ref(pos, go)));
                for a in aliases {
                    visible.insert(a.clone(), Redirect::Snapshot(c.clone()));
                }
                visible.insert(n, Redirect::Snapshot(c));
            }
            Ok((**e).clone())
        }
        Some(SeqTrigger::Bind(b)) => {
            refuse_rec(spec, b)?;
            let vpos = b.value.pos;
            let single = matches!(b.pattern, StructurePattern::Bind(_));
            let mut body: LPooled<Vec<Expr>> = LPooled::take();
            if !single {
                body.push(let_pat(pos, b.pattern.clone(), b.typ.clone(), r#ref(pos, go)));
            }
            let mut has_names = false;
            b.pattern.with_bound_names(&mut |n| {
                has_names = true;
                let c = cell(n.as_str());
                note_lowered(&c, n, None, Some((n.pos_or(pos), &spec.ori)));
                // XCR gemini for gemini: [bug/high] `trigger_snapshot` declares each
                // `#seqt` trigger-binding cell with `typ: None`, and
                // `Machine::lower_try` similarly declares each `#seqe` error cell with
                // `typ: None`. Although the written type annotation is checked on
                // `#seqtv` or `CatchRole::Try`, the lowered cell itself is unannotated,
                // so ill-typed writes in the body (`seq let x: i64 = 1 { x <- "bad"; x
                // }`, `seq let (a, b): (i64, i64) = (1, 2) { a <- "bad"; a }`, and `try
                // { error(`A)?; 1 } with(e: Error<ErrChain<`A>>) { e <- "bad"; 2 }`)
                // pass `--check` and silently widen the binding instead of being
                // refused like `seqq let`, `on let`, `fresh let`, and `catch`.
                // Propagate `b.typ` onto single-bind `#seqt` cells and `t.constraint`
                // onto `#seqe` cells, and for destructured annotated `seq let` patterns
                // seal each component cell's type from the annotated pattern binding.
                // probe: design/review-2026-12-12/repro/t-seq-let-annotation-widened.gx
                // (t-seq-06)
                // 2026-12-13 gemini: Propagated trigger_snapshot annotation onto #seqt
                // (and typed destructuring via rename_pattern) and Machine::lower_try
                // constraint onto #seqe, guarding
                // Catch::typecheck0_with/typecheck0_instance against overwriting sealed
                // annotated error cells; pinned by
                // lang::seq_lowering::seq_let_annotation_seals_trigger_cell and
                // lang::seq_try::{typed_with_binder_seals_error_cell,
                // typed_with_binder_inside_generic_lambda_instantiates}.
                if single || b.typ.is_none() {
                    let typ = if single { b.typ.clone() } else { None };
                    decls.push(let_bind(n.pos_or(vpos), &c, typ, never(vpos)));
                }
                let v = if single { r#ref(pos, go) } else { r#ref(pos, n) };
                body.push(connect(pos, &c, v));
                visible.insert(n.name.clone(), Redirect::Cell(c));
            });
            if !single && b.typ.is_some() && has_names {
                decls.push(let_pat(
                    vpos,
                    rename_pattern(&b.pattern, &cell),
                    b.typ.clone(),
                    never(vpos),
                ));
            }
            writes.push(block(pos, body.drain(..)));
            Ok(match &b.typ {
                None => b.value.clone(),
                Some(t) => {
                    let v = format_compact!("#seqtv{id}");
                    block(
                        vpos,
                        [
                            let_bind(vpos, &v, Some(t.clone()), b.value.clone()),
                            r#ref(vpos, &v),
                        ],
                    )
                }
            })
        }
    }
}

fn desugar_plain(
    seq: &Parts,
    queue: Option<Queue>,
    aliases: &[ArcStr],
    env: &Env,
    scope_path: &ModPath,
) -> Result<Expr> {
    let Parts { spec, abort, flush, body, .. } = *seq;
    let manual = abort.is_some() || flush.is_some();
    let pos = spec.pos;
    let id = spec.id.inner();
    let mut steps: SmallVec<[&Expr; 8]> = SmallVec::new();
    for e in body.iter() {
        refuse_in_seq(e)?;
        if !matches!(e.kind, ExprKind::NoOp) {
            steps.push(e);
        }
    }
    if steps.is_empty() {
        return Err(anyhow!("a seq block must contain at least one step").at(spec));
    }
    let pc = format_compact!("{PC}{id}");
    let idle = format_compact!("#seqidle{id}");
    let result = format_compact!("#seqr{id}");
    let go = format_compact!("#seqgo{id}");
    let aborted = format_compact!("#seqab{id}");

    let mut snapshot_decls: SmallVec<[Expr; 2]> = SmallVec::new();
    let mut snapshot_writes: SmallVec<[Expr; 2]> = SmallVec::new();
    let mut visible: LPooled<Names> = LPooled::take();
    let trig_expr = trigger_snapshot(
        seq,
        &go,
        &mut snapshot_decls,
        &mut snapshot_writes,
        &mut visible,
        aliases,
    )?;
    let mut seed: SmallVec<[ArcStr; 4]> = SmallVec::new();
    if let Some(SeqTrigger::Bind(b)) = seq.trigger {
        b.pattern.with_names(&mut |n| seed.push(n.clone()));
    }
    for n in fn_names(body, &seed, env, scope_path).drain() {
        visible.entry(n.clone()).or_insert(Redirect::Function(n));
    }
    let err_bind = literal!(HANDLED);
    let catch_node = {
        let mut abort_body: SmallVec<[Expr; 2]> = SmallVec::new();
        abort_body.push(connect(pos, &pc, integer(pos, IDLE)));
        if let Some(q) = &queue {
            abort_body.push(connect(pos, q.clock, boolean(pos, true)));
        }
        ExprKind::Catch(Arc::new(CatchExpr {
            bind: err_bind.clone().into(),
            constraint: None,
            handler: Arc::new(
                ExprKind::Rethrow(Arc::new(r#ref(pos, &err_bind))).to_expr(pos),
            ),
            role: CatchRole::Machine {
                action: Arc::new(block(pos, abort_body)),
                manual: manual.then(|| Arc::new(r#ref(pos, &aborted))),
                pc: ArcStr::from(pc.as_str()),
                clock: queue.as_ref().map(|q| ArcStr::from(q.clock)),
            },
        }))
        .to_expr(pos)
    };

    let no_captures = AHashSet::new();
    let mut machine = Machine {
        issue: Issue { pc: &pc },
        result: &result,
        id,
        env,
        scope_path,
        captures: queue.as_ref().map_or(&no_captures, |q| &q.captures),
        snapshots: 0,
        steps: LPooled::take(),
        scopes: LPooled::take(),
        scope: 0,
        decls: LPooled::take(),
    };
    machine.scopes.push(0);
    let mut sink = Sink::new();
    sink.push(Write::Result);
    machine.lower_stmts(&steps, &sink, &visible)?;
    let Machine { steps: mut built, scopes, decls: mut join_cells, .. } = machine;
    let labels: SmallVec<[ArcStr; 8]> = (0..built.len()).map(label).collect();

    let mut exprs: LPooled<Vec<Expr>> = LPooled::take();
    exprs.push(let_bind(
        pos,
        &pc,
        Some(Type::Primitive(Typ::I64.into())),
        integer(pos, IDLE),
    ));
    exprs.push(let_bind(pos, &idle, None, idle_of(pos, &pc)));
    exprs.push(let_bind(pos, &result, None, never(pos)));
    exprs.extend(snapshot_decls);
    exprs.extend(join_cells.drain(..));
    let res = Resolve { env, scope: scope_path };
    let flush_handoff = queue.as_ref().and_then(|q| q.flush.map(|_| q.clock));
    run_events(&mut exprs, spec, &idle, &aborted, abort, flush, queue, &visible, res);
    // the trigger is outside the machine's handler: a busy machine drops
    // a trigger, and an error the trigger raises is not the run's. When a
    // flush reads the dequeued request it reaches the queue a cycle late,
    // so cancel a release arriving in the same cycle as the flush and
    // return its queue credit.
    let filter = match flush_handoff {
        Some(clock) => {
            let flushed = format_compact!("#seqfl{id}");
            let go_ok = format_compact!("#seqgook{id}");
            let cancel = format_compact!("#seqflcancel{id}");
            exprs.push(let_bind(
                pos,
                &go_ok,
                None,
                ExprKind::Any {
                    args: Arc::from_iter([
                        sample(pos, r#ref(pos, &flushed), boolean(pos, false)),
                        sample(pos, trig_expr.clone(), r#ref(pos, &idle)),
                    ]),
                }
                .to_expr(pos),
            ));
            exprs.push(let_bind(
                pos,
                &cancel,
                None,
                ExprKind::Any {
                    args: Arc::from_iter([
                        sample(pos, r#ref(pos, &flushed), r#ref(pos, &idle)),
                        sample(pos, trig_expr.clone(), boolean(pos, false)),
                    ]),
                }
                .to_expr(pos),
            ));
            let dropped =
                apply_filter(pos, trig_expr.clone(), lambda_sampling(pos, &cancel));
            exprs.push(connect(pos, clock, sample(pos, dropped, boolean(pos, true))));
            apply_filter(pos, trig_expr, lambda_sampling(pos, &go_ok))
        }
        None => apply_filter(pos, trig_expr, lambda_sampling(pos, &idle)),
    };
    exprs.push(let_bind(pos, &go, None, filter));
    exprs.push(catch_node);
    if manual {
        exprs.push(ExprKind::SeqAbort(Arc::new(r#ref(pos, &aborted))).to_expr(pos));
    }
    exprs.push(connect(pos, &pc, sample(pos, r#ref(pos, &go), integer(pos, 0))));
    exprs.extend(snapshot_writes);
    let steps = built.drain(..).zip(labels).map(|(s, label)| SeqStep {
        label,
        scope: s.scope,
        until: s.until,
        value: s.value,
        items: Arc::from_iter(s.items.iter().map(strip_live)),
        next: s.next,
    });
    exprs.push(
        ExprKind::SeqMachine(Arc::new(SeqMachineExpr {
            id: spec.id,
            pc: Arc::new(r#ref(pos, &pc)),
            scopes: Arc::from_iter(scopes.iter().copied()),
            steps: Arc::from_iter(steps),
        }))
        .to_expr(pos),
    );
    exprs.push(r#ref(pos, &result));
    Ok(block(pos, exprs.drain(..)))
}

/// The prelude that makes a seq's `abort(..)` and `flush(..)` one event
/// bound to `aborted`, and a `seqq`'s queue. The queue takes the flush
/// event in the cycle it fires, so a request that arrives with it stays,
/// unless the flush reads the run's request, which the queue produces:
/// then the flush reaches the queue through a variable, a cycle late.
fn run_events(
    out: &mut Vec<Expr>,
    spec: &Expr,
    idle: &str,
    aborted: &str,
    abort: Option<&Expr>,
    flush: Option<&Expr>,
    queue: Option<Queue>,
    visible: &Names,
    res: Resolve<'_>,
) {
    let (pos, id) = (spec.pos, spec.id.inner());
    let edge = format_compact!("#seqedge{id}");
    let armed = format_compact!("#seqarmed{id}");
    let running = format_compact!("#seqrunning{id}");
    if abort.is_some() {
        out.push(let_bind(
            pos,
            &edge,
            None,
            apply_core(pos, "uniq", [(None, r#ref(pos, idle))]),
        ));
        out.push(let_bind(pos, &armed, None, boolean(pos, false)));
        out.push(connect(
            pos,
            &armed,
            ExprKind::Not { expr: Arc::new(r#ref(pos, &edge)) }.to_expr(pos),
        ));
    }
    if flush.is_some() {
        out.push(let_bind(
            pos,
            &running,
            None,
            ExprKind::Not { expr: Arc::new(r#ref(pos, idle)) }.to_expr(pos),
        ));
    }
    let mut events: SmallVec<[Expr; 2]> = SmallVec::new();
    let flushed = format_compact!("#seqfl{id}");
    let flush_var = queue.as_ref().and_then(|q| q.flush);
    let push_flush = |out: &mut Vec<Expr>, events: &mut SmallVec<[Expr; 2]>| {
        if let Some(e) = flush {
            out.push(let_bind(
                e.pos,
                &flushed,
                None,
                strip_live(&rewrite(e, visible, res)),
            ));
            if let Some((v, count)) = flush_var {
                let mark = sample(e.pos, r#ref(e.pos, &flushed), r#ref(e.pos, count));
                out.push(connect(e.pos, v, mark));
            }
            events.push(apply_filter(
                e.pos,
                r#ref(e.pos, &flushed),
                lambda_sampling(e.pos, &running),
            ));
        }
    };
    match queue {
        Some(mut q) if flush_var.is_none() => {
            push_flush(out, &mut events);
            out.extend(q.lets.drain(..));
        }
        Some(mut q) => {
            out.extend(q.lets.drain(..));
            push_flush(out, &mut events);
        }
        None => push_flush(out, &mut events),
    }
    if let Some(e) = abort {
        events
            .insert(0, run_event(&strip_live(&rewrite(e, visible, res)), &edge, &armed));
    }
    match events.len() {
        0 => (),
        1 => out.push(let_bind(pos, aborted, None, events.pop().unwrap())),
        _ => out.push(let_bind(
            pos,
            aborted,
            None,
            ExprKind::Any { args: Arc::from_iter(events) }.to_expr(pos),
        )),
    }
}

/// The attribute the lowering puts on a run event's select
/// ([`crate::CFlag::RunEvent`]); no source can spell it.
pub const RUN_EVENT: ArcStr = literal!("seq-run");

/// A run's abort event: `e` is an initial step, born
/// when a run starts and asleep between runs, and only its fires after
/// the entry cycle count. What stands at entry, and the fires it missed
/// asleep, belong to no run.
fn run_event(e: &Expr, edge: &str, armed: &str) -> Expr {
    let pos = e.pos;
    let mut live = select(
        pos,
        r#ref(pos, edge),
        [
            (pat_lit(Value::Bool(true)), never(pos)),
            (pat_lit(Value::Bool(false)), e.clone()),
        ],
    );
    live.dec = Some(Arc::new(Decorations {
        attrs: Arc::from_iter([Attr { name: RUN_EVENT, args: Arc::from_iter([]) }]),
        ..Decorations::default()
    }));
    apply_filter(pos, live, lambda_sampling(pos, armed))
}

// XCR gemini for gemini: [bug/high] `fn_names` (called by `on::desugar` and
// `desugar_plain`) and `desugar_queued`'s `fn_args` fold perform a flat, scope-blind
// `Expr::fold` over the entire body, collecting every `simple_ref_name` passed to a
// function-typed formal regardless of shadowing by lambda parameters, local `let`s, or
// `select` patterns. If an `on`, `seq`, or `seqq` block reads an outer non-function
// variable `x` and anywhere else binds a shadowed `x` passed to a function-typed formal
// (such as `|x| array::map([1], x)` or a later `let x = |a| a + 1; apply(x)`), outer
// `x` is silently excluded from `on` sampling, `seq` entry/call snapshotting, and
// `seqq` request capture and read live; in addition, using `simple_ref_name` misses
// qualified function callbacks (`m::f`), causing `seq 1 { #[native] array::map([1, 2],
// m::f) }` to fail fusion. Replace both scope-blind folds with a scope-aware walk that
// records only unshadowed free names (keyed via `ref_key` so qualified function refs
// stay bare at call sites). probe:
// design/review-2026-12-12/repro/x-on-fresh-fn-names-ignores-shadowing.gx
// (x-on-fresh-05)
// 2026-12-13 gemini: Replaced flat folds in fn_names with scope-aware walk_scoped_stmts
// keyed by ref_key (seeded with SeqTrigger::Bind), unparenthesizing args in issue_call,
// and removed fn_names from on::desugar; pinned by
// lang::seq_lowering::{shadowed_param_not_sampled_as_fn,
// seq_let_trigger_shadows_outer_fn},
// lang::modules::seq_qualified_module_callback_fuses_native, and
// lang::on_blocks::on_shadowed_fn_name_still_samples_outer.
/// Scope-aware AST walker tracking local value bindings, module/trait
/// declarations, and `use` imports so callers inspecting free references or
/// writes never mistake shadowed local names for outer bindings.
struct ScopeWalk<'a, F> {
    local: LocalScope<'a>,
    val_shadow: LPooled<AHashMap<CompactString, usize>>,
    val_stack: LPooled<Vec<CompactString>>,
    mod_shadow: LPooled<AHashMap<CompactString, usize>>,
    mod_stack: LPooled<Vec<CompactString>>,
    glob_stack: LPooled<Vec<SmallVec<[&'a str; 4]>>>,
    visit: F,
}

impl<'a, F> ScopeWalk<'a, F>
where
    F: FnMut(&ScopeWalkView<'_, 'a>, &'a Expr),
{
    fn new(res: Resolve<'a>, seed: &[ArcStr], visit: F) -> Self {
        let mut w = Self {
            local: LocalScope::new(res),
            val_shadow: LPooled::take(),
            val_stack: LPooled::take(),
            mod_shadow: LPooled::take(),
            mod_stack: LPooled::take(),
            glob_stack: LPooled::take(),
            visit,
        };
        for n in seed {
            w.bind_val(n.as_str());
        }
        w
    }

    fn bind_val(&mut self, n: &str) {
        let k: CompactString = n.into();
        *self.val_shadow.entry(k.clone()).or_insert(0) += 1;
        self.val_stack.push(k);
    }

    fn bind_mod(&mut self, n: &str) {
        let k: CompactString = n.into();
        *self.mod_shadow.entry(k.clone()).or_insert(0) += 1;
        self.mod_stack.push(k);
    }

    fn bind_pat(&mut self, p: &StructurePattern) {
        p.with_names(&mut |n| self.bind_val(n.as_str()));
    }

    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        let (vl, ml, gl) =
            (self.val_stack.len(), self.mod_stack.len(), self.glob_stack.len());
        let (lm, lt, lu) =
            (self.local.mods.len(), self.local.traits.len(), self.local.uses.len());
        f(self);
        for k in self.val_stack.drain(vl..) {
            if let Some(c) = self.val_shadow.get_mut(&k) {
                *c -= 1;
            }
        }
        for k in self.mod_stack.drain(ml..) {
            if let Some(c) = self.mod_shadow.get_mut(&k) {
                *c -= 1;
            }
        }
        self.glob_stack.truncate(gl);
        self.local.mods.truncate(lm);
        self.local.traits.truncate(lt);
        self.local.uses.truncate(lu);
    }

    fn walk_stmts(&mut self, stmts: &'a [Expr]) {
        self.scoped(|w| {
            // `mod`, `trait`, and `use` apply block-wide.
            for s in stmts {
                match &s.kind {
                    ExprKind::Module { name, value } => {
                        w.local.mods.push((name.as_str(), value));
                        w.bind_mod(name.as_str());
                    }
                    ExprKind::Trait(t) => {
                        w.local.traits.push((t.name.as_str(), t));
                        w.bind_mod(t.name.as_str());
                    }
                    ExprKind::Use { names, .. } => {
                        for u in names.iter() {
                            if u.is_glob() {
                                let parts: SmallVec<[&str; 4]> =
                                    Path::parts(&u.path.0).collect();
                                if let Some((_, prefix)) = parts.split_last() {
                                    w.glob_stack.push(prefix.iter().copied().collect());
                                }
                            } else if let Some(n) = u.bound_name() {
                                w.local.uses.push((n, &u.path));
                                w.bind_val(n);
                                w.bind_mod(n);
                            }
                        }
                    }
                    _ => (),
                }
            }
            for s in stmts {
                match &s.kind {
                    ExprKind::Bind(b) if b.rec => {
                        w.bind_pat(&b.pattern);
                        w.walk_expr(&b.value);
                    }
                    ExprKind::Bind(b) => {
                        w.walk_expr(&b.value);
                        w.bind_pat(&b.pattern);
                    }
                    _ => w.walk_expr(s),
                }
            }
        });
    }

    fn walk_expr(&mut self, e: &'a Expr) {
        ensure_sufficient(|| {
            {
                let view = ScopeWalkView {
                    local: &self.local,
                    val_shadow: &self.val_shadow,
                    mod_shadow: &self.mod_shadow,
                    glob_stack: &self.glob_stack,
                };
                (self.visit)(&view, e);
            }
            match &e.kind {
                ExprKind::Block { exprs } => self.walk_stmts(exprs),
                ExprKind::Bind(b) if b.rec => self.scoped(|w| {
                    w.bind_pat(&b.pattern);
                    w.walk_expr(&b.value);
                }),
                ExprKind::Bind(b) => self.walk_expr(&b.value),
                ExprKind::Lambda(l) => {
                    for a in l.args.iter() {
                        if let Some(d) = a.kind.default() {
                            self.walk_expr(d);
                        }
                    }
                    self.scoped(|w| {
                        for a in l.args.iter() {
                            w.bind_pat(&a.pattern);
                        }
                        if let LambdaBody::Expr(b) = &l.body {
                            w.walk_expr(b);
                        }
                    });
                }
                ExprKind::Select(s) => {
                    self.walk_expr(&s.arg);
                    for (p, body) in s.arms.iter() {
                        self.scoped(|w| {
                            w.bind_pat(&p.structure_predicate);
                            if let Some(g) = &p.guard {
                                w.walk_expr(g);
                            }
                            w.walk_expr(body);
                        });
                    }
                }
                ExprKind::TryWith(t) => {
                    self.walk_stmts(&t.body);
                    self.scoped(|w| {
                        w.bind_val(t.bind.as_str());
                        w.walk_stmts(&t.handler);
                    });
                }
                ExprKind::Catch(c) => {
                    if let Some(m) = c.role.manual() {
                        self.walk_expr(m);
                    }
                    self.scoped(|w| {
                        w.bind_val(c.bind.as_str());
                        w.walk_expr(&c.handler);
                        if let Some(a) = c.role.action() {
                            w.walk_expr(a);
                        }
                    });
                }
                ExprKind::Seq(sq) => {
                    match &sq.trigger {
                        Some(SeqTrigger::Expr(t)) => self.walk_expr(t),
                        Some(SeqTrigger::Bind(b)) => self.walk_expr(&b.value),
                        None => (),
                    }
                    self.scoped(|w| {
                        if let Some(SeqTrigger::Bind(b)) = &sq.trigger {
                            w.bind_pat(&b.pattern);
                        }
                        if let Some(a) = &sq.abort {
                            w.walk_expr(a);
                        }
                        if let SeqKind::Queued { flush: Some(f) } = &sq.kind {
                            w.walk_expr(f);
                        }
                        w.walk_stmts(&sq.body);
                    });
                }
                ExprKind::Trait(t) => {
                    self.scoped(|w| {
                        w.bind_mod(t.name.as_str());
                        for m in t.methods.iter() {
                            w.bind_val(m.name.as_str());
                        }
                        for m in t.methods.iter() {
                            if let Some(d) = &m.default {
                                w.walk_expr(d);
                            }
                        }
                    });
                }
                ExprKind::Module { value, .. } => {
                    if let ModuleKind::Dynamic { source, .. } = &**value {
                        self.walk_expr(source);
                    }
                }
                _ => e.for_each_child(&mut |c| self.walk_expr(c)),
            }
        })
    }
}

struct ScopeWalkView<'v, 'a> {
    local: &'v LocalScope<'a>,
    val_shadow: &'v AHashMap<CompactString, usize>,
    mod_shadow: &'v AHashMap<CompactString, usize>,
    glob_stack: &'v [SmallVec<[&'a str; 4]>],
}

impl ScopeWalkView<'_, '_> {
    fn is_shadowed(&self, p: &ModPath) -> bool {
        let mut parts = Path::parts(&p.0);
        let Some(first) = parts.next() else { return false };
        if parts.next().is_none() {
            self.val_shadow.get(first).is_some_and(|c| *c > 0)
                || self
                    .glob_stack
                    .iter()
                    .any(|prefix| self.local.glob_binds(prefix, first))
        } else if matches!(first, "self" | "super" | "package") {
            false
        } else {
            self.mod_shadow.get(first).is_some_and(|c| *c > 0)
                || self
                    .glob_stack
                    .iter()
                    .any(|prefix| self.local.glob_binds(prefix, p.0.as_ref()))
        }
    }
}

fn walk_scoped_stmts<'a>(
    stmts: &'a [Expr],
    seed: &[ArcStr],
    res: Resolve<'a>,
    visit: impl FnMut(&ScopeWalkView<'_, 'a>, &'a Expr),
) {
    let mut w = ScopeWalk::new(res, seed, visit);
    w.walk_stmts(stmts);
}

/// The names a seq body passes to a call that are functions where the seq
/// starts: an outer function binding, or a name passed where the callee,
/// resolved now, declares a function. Each is a [`Redirect::Function`]
/// until something in the body binds its name; a `let` of the body to a
/// lambda literal makes one too ([`shadow_step`]).
fn fn_names(
    body: &[Expr],
    seed: &[ArcStr],
    env: &Env,
    scope: &ModPath,
) -> LPooled<AHashSet<ArcStr>> {
    let mut fn_args: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut args: LPooled<AHashMap<ArcStr, ModPath>> = LPooled::take();
    walk_scoped_stmts(body, seed, Resolve { env, scope }, |w, e| {
        if let ExprKind::Apply(a) = &e.kind {
            for (_, arg) in a.args.iter() {
                if let ExprKind::Ref { name } = &arg.unparen().kind
                    && !w.is_shadowed(name)
                {
                    args.entry(ArcStr::from(ref_key(name)))
                        .or_insert_with(|| name.clone());
                }
            }
            fn_position_args(a, w, env, scope, &mut fn_args);
        }
    });
    args.drain()
        .filter_map(|(key, path)| {
            let is_fn = fn_args.contains(&key)
                || env
                    .lookup_bind(scope, &path)
                    .ok()
                    .flatten()
                    .is_some_and(|(_, b)| is_function(env, b));
            is_fn.then_some(key)
        })
        .collect()
}

/// The unshadowed names `a` passes where its unshadowed callee, resolved now,
/// declares a function: each is one, whatever the check will make of its own
/// binding.
fn fn_position_args(
    a: &ApplyExpr,
    w: &ScopeWalkView<'_, '_>,
    env: &Env,
    scope: &ModPath,
    out: &mut AHashSet<ArcStr>,
) {
    if let ExprKind::Ref { name } = &a.function.unparen().kind
        && !w.is_shadowed(name)
        && let Ok(Some((_, b))) = env.lookup_bind(scope, name)
        && let Some(Type::Fn(ref ft)) = b.typ.deref_cloned()
    {
        let mut positional = ft.args.iter().filter(|f| f.is_positional());
        for (label, arg) in a.args.iter() {
            let formal = match label {
                Some(l) => ft.args.iter().find(|f| f.label() == Some(l)),
                None => positional.next(),
            };
            if let ExprKind::Ref { name } = &arg.unparen().kind
                && !w.is_shadowed(name)
                && formal
                    .is_some_and(|f| f.typ.with_deref(|t| matches!(t, Some(Type::Fn(_)))))
            {
                out.insert(ArcStr::from(ref_key(name)));
            }
        }
    }
}

/// Whether a binding is a function: a trait method, or of a function type.
fn is_function(env: &Env, bind: &crate::env::Bind) -> bool {
    env.trait_methods.get(&bind.id).is_some()
        || bind.typ.with_deref(|t| matches!(t, Some(Type::Fn(_))))
}

// XCR gemini for gemini: [bug/high] `reads_name` matches only `ExprKind::Ref` and
// ignores `ExprKind::Connect { deref: true, .. }` (as well as `deref: false` in
// `desugar_let`'s `abort`/`flush` clauses). This breaks all three callers when a
// trigger reference is only deref-written: `trigger_snapshot` omits `#seqt_r` in `seq r
// { until live(ready); *r <- 42; 0 }` so changing `r` mid-run writes the wrong
// referent; `desugar_queued`'s `flush_reads_request` misses `*r <- 1` in `seqq r;
// flush({ *r <- 1; fl }) { 0 }` and leaks an internal `#seqqrun... is undefined` error;
// and `desugar_let` omits `let r = #seqbind` in `seqq let r = r0; abort({ *r <- 1;
// cancel }) { 0 }`, failing with `r is undefined`. Match `ExprKind::Connect { name,
// deref: true, .. }` in `reads_name` (and any `Connect` targeting a pattern-bound name
// in `desugar_let`). probe: design/review-2026-12-12/repro/t-seq-reads-name-deref.sh
// (t-seq-07)
// 2026-12-13 gemini: Matched ExprKind::Connect { deref: true, .. } in reads_name and
// trigger_aliases and switched desugar_let to mentions_name so deref-connects to
// trigger references keep snapshots live; pinned by
// lang::seq_lowering::{deref_connect_keeps_trigger_snapshot_live,
// seq_qualified_self_deref_and_seqq_write_liveness}.
/// Whether any of `stmts` reads the name `n` (including `*n <- ..`, which
/// reads the reference `n`).
fn reads_name(stmts: &[Expr], n: &str) -> bool {
    stmts.iter().any(|s| {
        s.fold(false, &mut |found, e| {
            found
                || matches!(
                    &e.kind,
                    ExprKind::Ref { name }
                        | ExprKind::Connect { name, deref: true, .. }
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
        // XCR gemini for gemini: [bug/high] `fold_outside_lambdas` stops only at
        // `ExprKind::Lambda` and `ExprKind::Module`, recursing into nested
        // `ExprKind::Seq` bodies including `SeqKind::Fresh`. Because `refuse_in_seq`
        // and `on::refuse` rely on `fold_outside_lambdas`, valid `fresh` blocks
        // containing `catch` (or `#[parallel]` / dynamic `mod`) nested inside `on` or
        // `seq` (`on k { fresh k { catch(e) 0; k } }`, `seq k { fresh k { catch(e) 0; k
        // } }`) are wrongly refused, contradicting `design/fresh_blocks.md` (which
        // states a `fresh` block allows `catch` and is its own scope inside `on` and
        // `seq`). Stop `fold_outside_lambdas` from descending into a nested
        // `ExprKind::Seq`'s `body`, `abort`, and `flush` clauses (visiting only its
        // trigger expression) so each nested `seq`/`seqq`/`on`/`fresh` enforces its own
        // rules during its own lowering. probe:
        // design/review-2026-12-12/repro/t-seq-fresh-catch-refused.gx (t-seq-09)
        // 2026-12-13 gemini: Stopped fold_outside_lambdas at nested ExprKind::Seq after
        // visiting s.trigger.expr() so nested fresh/on/seq bodies own their own scopes
        // and catch/declaration checks; pinned by
        // lang::on_blocks::fresh_with_catch_inside_on_and_seq.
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

/// The variable a place expression is rooted at, if it names one.
fn place_root(e: &Expr) -> Option<&ModPath> {
    match &e.place()?.0.kind {
        ExprKind::Ref { name } => Some(name),
        _ => None,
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

/// The `try` a statement is: bare, or a let's or a connect's value.
fn try_of(e: &Expr) -> Option<(&Expr, &TryWithExpr)> {
    let v = match &e.kind {
        ExprKind::Bind(b) => &b.value,
        ExprKind::Connect { value, .. } => value,
        _ => e,
    };
    match &v.kind {
        ExprKind::TryWith(t) => Some((v, t)),
        _ => None,
    }
}

/// What the last statement of a list writes with its value, in order:
/// bind a `let`'s pattern, write a connect's target, write a `try`'s
/// join cell, publish the block's result.
#[derive(Clone)]
enum Write {
    Let {
        pattern: StructurePattern,
        typ: Option<Type>,
    },
    Connect {
        name: ModPath,
        at: WrittenAt,
        deref: bool,
    },
    /// A try's join cell, typed as the write it stands for.
    Join(ArcStr, Option<Type>),
    Result,
}

type Sink = SmallVec<[Write; 2]>;

/// The steps of a statement list that continue to whatever follows it.
type Tails = SmallVec<[usize; 2]>;

/// A step under construction; its label is `S{index}`.
struct StepBuild {
    scope: u32,
    until: bool,
    value: ArcStr,
    items: SmallVec<[Expr; 4]>,
    next: Option<u32>,
}

/// The steps under construction, in the order they are lowered, the
/// lexical scopes they compile in (each a parent index; 0 is the
/// machine's), and the cells the prelude declares: each try's `e` and
/// join cells.
struct Machine<'a> {
    issue: Issue<'a>,
    result: &'a str,
    id: u64,
    /// Where the seq's free names resolve: its captures are the ones that
    /// name a variable here.
    env: &'a Env,
    scope_path: &'a ModPath,
    /// A `seqq`'s capture cells, read like the variables they capture.
    captures: &'a AHashSet<ArcStr>,
    /// Entry snapshots made so far, for their names.
    snapshots: usize,
    steps: LPooled<Vec<StepBuild>>,
    scopes: LPooled<Vec<u32>>,
    scope: u32,
    decls: LPooled<Vec<Expr>>,
}

/// A step's entry snapshot, made before the step: what its text reads sent
/// to cells ([`Machine::snapshot`]), and each cell's read, which the step
/// takes once it is built ([`Machine::enter`]).
struct Snapshot {
    map: LPooled<Names>,
    reads: LPooled<Vec<(ArcStr, Expr)>>,
    n: usize,
    pos: SourcePosition,
}

fn label(k: usize) -> ArcStr {
    ArcStr::from(format_compact!("S{k}").as_str())
}

impl<'a> Machine<'a> {
    fn res(&self) -> Resolve<'a> {
        Resolve { env: self.env, scope: self.scope_path }
    }

    /// The step's entry snapshot of `e`'s external variables and completed
    /// local lets, `live` aside (`design/seq_blocks.md` §5). Each read goes
    /// to a cell filled at the
    /// step's entry, or when all named inputs are present, as an issued
    /// call takes its argument tuple. The references the
    /// step's `sink` writes through are read at its entry too, and so are a
    /// `seqq`'s capture cells, whose variables a callee's write makes live.
    fn snapshot(&mut self, e: &Expr, sink: &[Write], visible: &Names) -> Snapshot {
        let mut vars: LPooled<IndexMap<ArcStr, Expr>> = LPooled::take();
        let (env, scope_path, captures) = (self.env, self.scope_path, self.captures);
        let mut read = |name: &ModPath, at: &Expr, pos: SourcePosition| {
            let key = ref_key(name);
            if vars.contains_key(key) {
                return;
            }
            let outer = match redirect(name, visible) {
                Some(Redirect::Local(_)) => true,
                Some(_) => false,
                None => {
                    captures.contains(key)
                        || matches!(env.lookup_bind(scope_path, name),
                        Ok(Some((_, bind))) if !is_function(env, bind))
                }
            };
            if outer {
                let mut read = at.clone();
                read.pos = pos;
                read.kind = ExprKind::Ref { name: name.clone() };
                vars.insert(ArcStr::from(key), read);
            }
        };
        captured(e, false, &mut |r| {
            let (name, pos) = match &r.kind {
                ExprKind::Ref { name } => (name, r.pos),
                ExprKind::Connect { name, at, deref: true, .. } => {
                    (name, at.get().unwrap_or(r.pos))
                }
                _ => return,
            };
            read(name, r, pos)
        });
        for w in sink {
            if let Write::Connect { name, at, deref: true } = w {
                read(name, e, at.get().unwrap_or(e.pos))
            }
        }
        let n = self.snapshots;
        self.snapshots += 1;
        let id = self.id;
        let mut map = scope(visible);
        let mut reads: LPooled<Vec<(ArcStr, Expr)>> = LPooled::take();
        for (i, (k, read)) in vars.drain(..).enumerate() {
            let c = written_cell(&format_compact!("{ENTRY_SNAPSHOT}{id}_{n}_{i}"), &k);
            map.insert(k, Redirect::Entry(c.clone()));
            reads.push((c, read));
        }
        Snapshot { map, reads, n, pos: e.pos }
    }

    /// Put step `k`'s entry snapshot ahead of its value: the cells its items
    /// read. A name every read of which an inner binding shadows takes no
    /// cell, which would wait for it.
    fn enter(&mut self, k: usize, snap: Snapshot) {
        let Snapshot { reads: mut taken, n, pos, .. } = snap;
        let items = &mut self.steps[k].items;
        let mut used: LPooled<AHashSet<ArcStr>> = LPooled::take();
        for item in items.iter() {
            item.fold((), &mut |(), x| {
                if let ExprKind::Ref { name }
                | ExprKind::Connect { name, deref: true, .. } = &x.kind
                    && let Some(s) = simple_name(name)
                {
                    used.insert(ArcStr::from(s));
                }
            })
        }
        taken.retain(|(c, _)| used.contains(c));
        if taken.is_empty() {
            return;
        }
        let (pc, id) = (self.issue.pc, self.id);
        let input = format_compact!("{ENTRY_INPUT}{id}_{n}");
        let snap = format_compact!("{ENTRY_SNAPSHOT}{id}_{n}");
        let tuple = ExprKind::Tuple {
            args: Arc::from_iter(
                std::iter::once(r#ref(pos, pc))
                    .chain(taken.iter().map(|(_, r)| r.clone())),
            ),
        }
        .to_expr(pos);
        let sampled = entry_snapshot(pos, pc, &input);
        let fields = taken.iter().enumerate().map(|(i, (c, _))| {
            let field =
                ExprKind::TupleRef { source: Arc::new(r#ref(pos, &snap)), field: i + 1 }
                    .to_expr(pos);
            let_bind(pos, c, None, field)
        });
        let lets =
            [let_bind(pos, &input, None, tuple), let_bind(pos, &snap, None, sampled)]
                .into_iter()
                .chain(fields);
        items.insert_many(0, lets);
    }

    /// A step: `let <value> = value; writes..`, the writes built over
    /// the value's name.
    fn step(
        &mut self,
        until: bool,
        value: Expr,
        writes: impl FnOnce(&str) -> LPooled<Vec<Expr>>,
    ) -> usize {
        let k = self.steps.len();
        let name = ArcStr::from(format_compact!("{STEP_VALUE}{}_{k}", self.id).as_str());
        let mut items: SmallVec<[Expr; 4]> = SmallVec::new();
        // an until's condition is a boolean
        let typ = until.then(|| Type::Primitive(Typ::Bool.into()));
        items.push(let_bind(value.pos, &name, typ, value));
        items.extend(writes(&name).drain(..));
        self.steps.push(StepBuild {
            scope: self.scope,
            until,
            value: name,
            items,
            next: None,
        });
        k
    }

    /// Lower `stmts` in a lexical scope of their own, below the current,
    /// unless `stmts` introduces no bindings or declarations of its own.
    fn lower_scoped(
        &mut self,
        stmts: &[&Expr],
        sink: &Sink,
        visible: &Names,
    ) -> Result<Tails> {
        let needs_scope = sink.iter().any(|w| matches!(w, Write::Let { .. }))
            || stmts.iter().any(|s| {
                matches!(
                    s.kind,
                    ExprKind::Bind(_)
                        | ExprKind::TypeDef(_)
                        | ExprKind::Use { .. }
                        | ExprKind::Module { .. }
                        | ExprKind::Trait(_)
                        | ExprKind::Impl(_)
                )
            });
        if !needs_scope {
            return self.lower_stmts(stmts, sink, visible);
        }
        let parent = self.scope;
        self.scope = self.scopes.len() as u32;
        self.scopes.push(parent);
        let res = self.lower_stmts(stmts, sink, visible);
        self.scope = parent;
        res
    }

    fn patch(&mut self, tails: &[usize], next: usize) {
        for t in tails {
            self.steps[*t].next = Some(next as u32);
        }
    }

    /// Lower `stmts` in order, each statement's steps continuing to the
    /// next statement's first; the last writes `sink`. A `let`'s names
    /// are visible to the statements after it.
    fn lower_stmts(
        &mut self,
        stmts: &[&Expr],
        sink: &Sink,
        visible: &Names,
    ) -> Result<Tails> {
        let mut vis = scope(visible);
        let mut local = LocalScope::new(self.res());
        let mut tails = Tails::new();
        let none = Sink::new();
        for (i, stmt) in stmts.iter().enumerate() {
            let first = self.steps.len();
            let sink = if i + 1 == stmts.len() { sink } else { &none };
            let next = ensure_sufficient(|| self.lower_stmt(stmt, sink, &vis))?;
            self.patch(&tails, first);
            tails = next;
            local.shadow(stmt, &mut vis);
            if let ExprKind::Bind(b) = &stmt.kind {
                b.pattern.with_names(&mut |n| {
                    vis.entry(n.clone()).or_insert_with(|| Redirect::Local(n.clone()));
                });
            }
        }
        Ok(tails)
    }

    fn lower_stmt(&mut self, stmt: &Expr, sink: &Sink, visible: &Names) -> Result<Tails> {
        let pos = stmt.pos;
        if let ExprKind::Until(cond) = &stmt.kind {
            if !sink.is_empty() {
                return Err(anyhow!(
                    "until has no value: the last statement of a seq, or of a try \
                     or with body whose value is used, must be an expression"
                )
                .at(stmt));
            }
            let cond = decorated(cond, &stmt.dec);
            let snap = self.snapshot(&cond, &[], visible);
            let value =
                guard(entry_fire(rewrite(&cond, &snap.map, self.res()), self.issue.pc));
            let k = self.step(true, value, |_| LPooled::take());
            self.enter(k, snap);
            return Ok(Tails::from_iter([k]));
        }
        if let ExprKind::Bind(b) = &stmt.kind {
            if b.rec {
                return Err(anyhow!("let rec is not a seq step").at(stmt));
            }
            if !sink.is_empty() {
                return Err(anyhow!(
                    "a let has no value: the last statement of a seq, or of a try \
                     or with body whose value is used, must be an expression"
                )
                .at(stmt));
            }
        }
        if let Some((spec, t)) = try_of(stmt) {
            if stmt.dec.as_ref().is_some_and(|d| !d.attrs.is_empty()) {
                return Err(anyhow!(
                    "a try statement takes no attribute: annotate a statement in its body"
                )
                .at(stmt));
            }
            let mut sink = sink.clone();
            match &stmt.kind {
                ExprKind::Bind(b) => sink.insert(
                    0,
                    Write::Let { pattern: b.pattern.clone(), typ: b.typ.clone() },
                ),
                ExprKind::Connect { name, at, deref, .. } => sink.insert(
                    0,
                    Write::Connect { name: name.clone(), at: *at, deref: *deref },
                ),
                _ => (),
            }
            return self.lower_try(spec, t, &sink, visible);
        }
        if is_declaration(stmt) {
            return Err(declaration_refused(stmt));
        }
        let (k, snap) = match &stmt.kind {
            ExprKind::Bind(b) => {
                let value = decorated(&b.value, &stmt.dec);
                let snap = self.snapshot(&value, sink, visible);
                let snapped = &snap.map;
                let mut vis = scope(snapped);
                LocalScope::new(self.res()).shadow(stmt, &mut vis);
                let result = self.result;
                let k = match self.bound_lambda(b, &value, snapped) {
                    Some((name, bind)) => {
                        let value = guard(entry_fire(r#ref(pos, &name), self.issue.pc));
                        let k = self
                            .step(false, value, |v| writes(sink, result, pos, v, &vis));
                        self.steps[k].items.insert(0, bind);
                        k
                    }
                    None => {
                        let value = self.stmt_value(&value, snapped)?;
                        self.step(false, value, |v| {
                            let mut out = writes(sink, result, pos, v, &vis);
                            out.insert(
                                0,
                                let_pat(
                                    pos,
                                    b.pattern.clone(),
                                    b.typ.clone(),
                                    r#ref(pos, v),
                                ),
                            );
                            out
                        })
                    }
                };
                (k, snap)
            }
            ExprKind::Connect { name, at, value, deref } => {
                let value = decorated(value, &stmt.dec);
                let snap = self.snapshot(stmt, sink, visible);
                let value = self.stmt_value(&value, &snap.map)?;
                let target =
                    rewrite_target(name, at.get().unwrap_or(pos), *deref, &snap.map);
                let result = self.result;
                let k = self.step(false, value, |v| {
                    let mut out = writes(sink, result, pos, v, &snap.map);
                    out.insert(0, connect_path(pos, target, *at, *deref, r#ref(pos, v)));
                    out
                });
                (k, snap)
            }
            _ => {
                let snap = self.snapshot(stmt, sink, visible);
                let value = self.stmt_value(stmt, &snap.map)?;
                let result = self.result;
                (
                    self.step(false, value, |v| writes(sink, result, pos, v, &snap.map)),
                    snap,
                )
            }
        };
        self.enter(k, snap);
        Ok(Tails::from_iter([k]))
    }

    /// Each try-body step carries a generated handler that captures the
    /// first error into the with body's cell (`CatchRole::Try`) and whose
    /// drain action jumps to the with body's first step. When the try's
    /// value is used, both bodies end by writing a join cell, and a join
    /// step reads it and writes `sink`.
    fn lower_try(
        &mut self,
        spec: &Expr,
        t: &TryWithExpr,
        sink: &Sink,
        visible: &Names,
    ) -> Result<Tails> {
        let pos = spec.pos;
        let body: SmallVec<[&Expr; 8]> =
            t.body.iter().filter(|e| !matches!(e.kind, ExprKind::NoOp)).collect();
        let handler: SmallVec<[&Expr; 8]> =
            t.handler.iter().filter(|e| !matches!(e.kind, ExprKind::NoOp)).collect();
        if body.is_empty() || handler.is_empty() {
            return Err(
                anyhow!("a try body and a with body each need a statement").at(spec)
            );
        }
        let e_cell =
            written_cell(&format_compact!("{CAUGHT}{}", spec.id.inner()), &t.bind.name);
        self.decls.push(let_bind(
            t.bind.pos_or(pos),
            &e_cell,
            t.constraint.clone(),
            never(pos),
        ));
        // a try whose value only writes variables has each body write them,
        // typed as they are
        let direct = !sink.is_empty()
            && sink.iter().all(|w| {
                matches!(w, Write::Connect { name, .. }
                    if !simple_name(name).is_some_and(|n| try_binds(t, n)))
            });
        let join = (!sink.is_empty() && !direct).then(|| {
            let cell = ArcStr::from(format_compact!("#seqj{}", spec.id.inner()).as_str());
            let typ = match sink.first() {
                Some(Write::Let { typ, .. } | Write::Join(_, typ)) => typ.clone(),
                _ => None,
            };
            self.decls.push(let_bind(pos, &cell, typ.clone(), never(pos)));
            (cell, typ)
        });
        let mut branch = Sink::new();
        match &join {
            Some((c, typ)) => branch.push(Write::Join(c.clone(), typ.clone())),
            None if direct => branch.extend(sink.iter().cloned()),
            None => (),
        }
        let mark = self.steps.len();
        let mut tails = self.lower_scoped(&body, &branch, visible)?;
        let with_entry = self.steps.len() as i64;
        let caught = ArcStr::from(format_compact!("#seqtry{}", spec.id.inner()).as_str());
        // an inner try catches every error its body raises (a constraint
        // must hold them all), so none reaches this one
        let inner_try = |e: &Expr| matches!(&e.kind, ExprKind::Catch(c) if matches!(c.role, CatchRole::Try { .. }));
        for step in self.steps[mark..].iter_mut() {
            if step.items.iter().any(inner_try) {
                continue;
            }
            let jump = ExprKind::Catch(Arc::new(CatchExpr {
                bind: caught.clone().into(),
                constraint: t.constraint.clone(),
                handler: Arc::new(never(pos)),
                role: CatchRole::Try {
                    action: Arc::new(connect(
                        pos,
                        self.issue.pc,
                        integer(pos, with_entry),
                    )),
                    capture: e_cell.clone(),
                },
            }))
            .to_expr(pos);
            step.items.insert(0, jump);
        }
        let mut wvis = scope(visible);
        note_lowered(&e_cell, &t.bind, None, Some((t.bind.pos_or(spec.pos), &spec.ori)));
        wvis.insert(t.bind.name.clone(), Redirect::Cell(e_cell));
        tails.extend(self.lower_scoped(&handler, &branch, &wvis)?);
        match join {
            None => Ok(tails),
            Some((cell, _)) => {
                let value = guard(entry_fire(r#ref(pos, &cell), self.issue.pc));
                let snap = self.snapshot(&value, sink, visible);
                let result = self.result;
                let j =
                    self.step(false, value, |v| writes(sink, result, pos, v, &snap.map));
                self.enter(j, snap);
                self.patch(&tails, j);
                Ok(Tails::from_iter([j]))
            }
        }
    }

    /// A `let` of one name to a lambda literal: the name and its binding
    /// to the lambda itself, so calls through it resolve statically.
    fn bound_lambda(
        &self,
        b: &BindExpr,
        value: &Expr,
        visible: &Names,
    ) -> Option<(ArcStr, Expr)> {
        let name = b.pattern.single_bind()?;
        if !inline_lambda(value) {
            return None;
        }
        let lambda = rewrite_with(value, visible, Rewrite::Issue(self.issue), self.res());
        let bind = let_pat(value.pos, b.pattern.clone(), b.typ.clone(), lambda);
        Some((name.clone(), bind))
    }

    /// A statement's value. A block in statement position, or as a
    /// let's or a connect's right-hand side, is lowered as a block;
    /// anything else is issued.
    fn stmt_value(&self, e: &Expr, visible: &Names) -> Result<Expr> {
        ensure_sufficient(|| match &e.kind {
            ExprKind::Block { exprs } => self.lower_block(e, exprs, visible),
            _ => Ok(issue_expr(e, visible, self.issue, self.res())),
        })
    }

    /// A `{ … }` statement: every statement issued at entry, lets local to
    /// the block, connects clocked to the entry, and the value the last
    /// statement's once every statement has produced.
    fn lower_block(&self, spec: &Expr, exprs: &[Expr], visible: &Names) -> Result<Expr> {
        if spec.dec.as_ref().is_some_and(|d| !d.attrs.is_empty()) {
            return Err(anyhow!(
                "a `{{ .. }}` statement takes no attribute: annotate a statement in it"
            )
            .at(spec));
        }
        if let Some(last) = exprs.iter().rev().find(|e| !matches!(e.kind, ExprKind::NoOp))
            && matches!(last.kind, ExprKind::Bind(_))
        {
            return Err(anyhow!(
                "a block's value is its last statement, and a let has none: end the \
                 block with an expression"
            )
            .at(last));
        }
        let pos = spec.pos;
        let res = self.res();
        let mut vis = scope(visible);
        let mut local = LocalScope::new(res);
        let mut body: LPooled<Vec<Expr>> = LPooled::take();
        let mut vals: LPooled<Vec<Expr>> = LPooled::take();
        for (i, s) in exprs.iter().enumerate() {
            if try_of(s).is_some() {
                return Err(
                    anyhow!("try is a seq statement; write it at the seq level").at(s)
                );
            }
            if let ExprKind::Until(_) = s.kind {
                return Err(anyhow!(
                    "until is a seq statement; write it at the seq level"
                )
                .at(s));
            }
            let v = format_compact!("{STATEMENT_VALUE}{}_{i}", spec.id.inner());
            match &s.kind {
                ExprKind::NoOp => continue,
                ExprKind::Bind(b) if b.rec => {
                    let Some(name) = b.pattern.single_bind() else {
                        return Err(anyhow!("can't use rec on a complex pattern").at(s));
                    };
                    local.shadow(s, &mut vis);
                    let value = rewrite(&b.value, &vis, res);
                    let mut bind = ExprKind::Bind(Arc::new(BindExpr {
                        rec: true,
                        pattern: b.pattern.clone(),
                        typ: b.typ.clone(),
                        value,
                    }))
                    .to_expr(s.pos);
                    bind.dec = s.dec.clone();
                    body.push(bind);
                    let bound = issue_expr(&r#ref(s.pos, name), &vis, self.issue, res);
                    body.push(let_bind(s.pos, &v, None, bound));
                }
                ExprKind::Bind(b) => {
                    let value = decorated(&b.value, &s.dec);
                    match self.bound_lambda(b, &value, &vis) {
                        Some((name, bind)) => {
                            body.push(bind);
                            let value =
                                guard(entry_fire(r#ref(s.pos, &name), self.issue.pc));
                            body.push(let_bind(s.pos, &v, None, value));
                        }
                        None => {
                            let value = self.stmt_value(&value, &vis)?;
                            body.push(let_bind(s.pos, &v, None, value));
                            body.push(let_pat(
                                s.pos,
                                b.pattern.clone(),
                                b.typ.clone(),
                                r#ref(s.pos, &v),
                            ));
                        }
                    }
                    local.shadow(s, &mut vis);
                }
                ExprKind::Connect { name, at, value, deref } => {
                    let value = self.stmt_value(&decorated(value, &s.dec), &vis)?;
                    body.push(let_bind(s.pos, &v, None, value));
                    body.push(connect_path(
                        s.pos,
                        rewrite_target(name, at.get().unwrap_or(s.pos), *deref, &vis),
                        *at,
                        *deref,
                        // the value's first fire after entry: an answer, or the
                        // level as it stands at entry
                        apply_core(s.pos, "once", [(None, r#ref(s.pos, &v))]),
                    ));
                }
                _ if is_declaration(s) => {
                    body.push(rewrite(s, &vis, res));
                    local.shadow(s, &mut vis);
                    continue;
                }
                _ => body.push(let_bind(s.pos, &v, None, self.stmt_value(s, &vis)?)),
            }
            vals.push(r#ref(s.pos, &v));
        }
        let value = match vals.len() {
            0 => return Err(declaration_refused(spec)),
            1 => vals.pop().unwrap(),
            n => ExprKind::TupleRef {
                source: Arc::new(
                    ExprKind::Tuple { args: Arc::from_iter(vals.drain(..)) }.to_expr(pos),
                ),
                field: n - 1,
            }
            .to_expr(pos),
        };
        body.push(value);
        Ok(block(pos, body.drain(..)))
    }
}

/// Whether the try `t` binds `n` where its bodies' last statements see it:
/// the with body's error, or a `let` of either body or of a try nested in
/// one.
fn try_binds(t: &TryWithExpr, n: &str) -> bool {
    let binds = |stmts: &[Expr]| {
        stmts.iter().any(|s| {
            let mut found = false;
            if let ExprKind::Bind(b) = &s.kind {
                b.pattern.with_names(&mut |m| found |= m == n);
            }
            found || try_of(s).is_some_and(|(_, t)| try_binds(t, n))
        })
    };
    ensure_sufficient(|| t.bind.name == n || binds(&t.body) || binds(&t.handler))
}

fn declaration_refused(e: &Expr) -> anyhow::Error {
    anyhow!(
        "a declaration is not a seq step: write it outside the seq or inside a lambda"
    )
    .at(e)
}

/// What a statement's completion writes of its value `v`.
fn writes(
    sink: &Sink,
    result: &str,
    pos: SourcePosition,
    v: &str,
    visible: &Names,
) -> LPooled<Vec<Expr>> {
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    for w in sink.iter() {
        out.push(match w {
            Write::Let { pattern, typ } => {
                let_pat(pos, pattern.clone(), typ.clone(), r#ref(pos, v))
            }
            Write::Connect { name, at, deref } => connect_path(
                pos,
                rewrite_target(name, at.get().unwrap_or(pos), *deref, visible),
                *at,
                *deref,
                r#ref(pos, v),
            ),
            Write::Join(cell, _) => connect(pos, cell, r#ref(pos, v)),
            Write::Result => connect(pos, result, r#ref(pos, v)),
        })
    }
    out
}

fn desugar_queued(seq: &Parts, env: &Env, scope: &ModPath) -> Result<Expr> {
    let Parts { spec, trigger, abort, flush, body } = *seq;
    for e in body.iter() {
        refuse_in_seq(e)?;
    }
    let pos = spec.pos;
    let id = spec.id.inner();
    let flushed = format_compact!("#seqqflush{id}");
    let requests = format_compact!("#seqqrequests{id}");
    let dequeued = format_compact!("#seqqrun{id}");
    let request = format_compact!("#seqqrequest{id}");
    let clock = format_compact!("#seqqclock{id}");
    let activation = format_compact!("#seqqactivation{id}");
    let input = format_compact!("#seqqinput{id}");
    let result = format_compact!("#seqqresult{id}");
    // every spelling of the trigger's variable is the run's request
    let trigger_id = match trigger.map(|t| &t.expr().unparen().kind) {
        Some(ExprKind::Ref { name }) => {
            env.lookup_bind(scope, name).ok().flatten().map(|(_, b)| b.id)
        }
        _ => None,
    };
    let trigger_names: SmallVec<[ArcStr; 2]> =
        match trigger.map(|t| &t.expr().unparen().kind) {
            Some(ExprKind::Ref { name }) => std::iter::once(ArcStr::from(ref_key(name)))
                .chain(trigger_aliases(seq, env, scope))
                .collect(),
            _ => SmallVec::new(),
        };
    let is_trigger = |n: &str| trigger_names.iter().any(|t| t.as_str() == n);
    let res = Resolve { env, scope };
    let mut fn_args: LPooled<AHashSet<ArcStr>> = LPooled::take();
    // a capture the body writes or takes a reference to stays live; a run reads
    // its own request, so the trigger's variable is never live
    let mut live_ids: LPooled<AHashSet<BindId>> = LPooled::take();
    walk_scoped_stmts(body, &[], res, |w, e| match &e.kind {
        ExprKind::Apply(a) => fn_position_args(a, w, env, scope, &mut fn_args),
        ExprKind::Connect { name, deref: false, .. } if !w.is_shadowed(name) => {
            if let Ok(Some((_, b))) = env.lookup_bind(scope, name)
                && Some(b.id) != trigger_id
            {
                live_ids.insert(b.id);
            }
        }
        ExprKind::ByRef(_, place) => {
            if let Some(name) = place_root(place)
                && !w.is_shadowed(name)
                && let Ok(Some((_, b))) = env.lookup_bind(scope, name)
                && Some(b.id) != trigger_id
            {
                live_ids.insert(b.id);
            }
        }
        _ => (),
    });
    let mut captures: LPooled<IndexMap<ArcStr, (Expr, ArcStr, BindId)>> = LPooled::take();
    // XCR gemini for gemini: [bug/high] `desugar_queued` populates `captures` (and
    // therefore `cell_of`) only from `ExprKind::Ref` and `ExprKind::Connect { deref:
    // true }`, omitting direct writes (`ExprKind::Connect { deref: false }`) and
    // `ExprKind::ByRef` place roots. When a `seqq` body writes an outer variable via a
    // different path spelling than it reads (e.g. `self::y <- 1; y`), the written path
    // is missing from `cell_of`, so `live_cells` and `live_ids` omit that variable's
    // `BindId` and keep `y` in `BankedSample`'s payload tuple; if `y` starts bottom
    // (`never()`), `BankedSample` deadlocks permanently before `self::y <- 1` can ever
    // run. Resolve non-shadowed `Connect { deref: false }` and `ByRef` place roots
    // through `env.lookup_bind` directly into `live_ids` instead of depending on
    // read-path spelling equality in `cell_of`. probe:
    // design/review-2026-12-12/repro/t-seq-seqq-alias-write-deadlock.gx (t-seq-12)
    // 2026-12-13 gemini: Replaced flat cell_of in desugar_queued with
    // walk_scoped_stmts resolving Connect/ByRef roots via env.lookup_bind and
    // preserved original paths for Function/Local/Live in rewrite_path/rewrite_target;
    // pinned by lang::seq_lowering::seq_qualified_self_deref_and_seqq_write_liveness.
    for stmt in body.iter() {
        captured(stmt, true, &mut |e| {
            let (name, at_pos) = match &e.kind {
                ExprKind::Ref { name } => (name, e.pos),
                ExprKind::Connect { name, at, deref: true, .. } => {
                    (name, at.get().unwrap_or(e.pos))
                }
                _ => return,
            };
            if let Ok(Some((_, bind))) = env.lookup_bind(scope, name)
                && !is_function(env, bind)
                && !fn_args.contains(ref_key(name))
            {
                let n = captures.len();
                captures.entry(ArcStr::from(ref_key(name))).or_insert_with(|| {
                    let mut expr = e.clone();
                    expr.pos = at_pos;
                    expr.kind = ExprKind::Ref { name: name.clone() };
                    (
                        expr,
                        written_cell(
                            &format_compact!("{CAPTURE}{id}_{n}"),
                            ref_key(name),
                        ),
                        bind.id,
                    )
                });
            }
        });
    }
    let snapshots: LPooled<Names> = captures
        .iter()
        .filter(|(_, (_, _, id))| !live_ids.contains(id))
        .map(|(n, (_, c, _))| {
            let redirect = match is_trigger(n) {
                true => Redirect::Snapshot(c.clone()),
                false => Redirect::Capture(c.clone()),
            };
            (n.clone(), redirect)
        })
        .collect();
    let body = rewrite_stmts(body, &snapshots, Rewrite::Bindings, res);
    let used = body.iter().fold(LPooled::<AHashSet<ArcStr>>::take(), |u, stmt| {
        stmt.fold(u, &mut |mut u, e| {
            if let ExprKind::Ref { name } | ExprKind::Connect { name, deref: true, .. } =
                &e.kind
                && let Some(n) = simple_name(name)
            {
                u.insert(ArcStr::from(n));
            }
            u
        })
    });
    let captures: LPooled<Vec<_>> =
        captures.drain(..).filter(|(_, (_, c, _))| used.contains(c)).collect();
    let mut prelude: LPooled<Vec<Expr>> = LPooled::take();
    prelude.extend([
        let_bind(pos, &clock, None, never(pos)),
        let_bind(pos, &activation, None, boolean(pos, true)),
        let_bind(
            pos,
            &request,
            None,
            trigger.map_or_else(|| boolean(pos, true), |t| t.expr().clone()),
        ),
    ]);
    // a flush that reads the run's request reads what the queue produces,
    // so the queue cannot read the flush in the same cycle
    let flush_reads_request = flush.is_some_and(|f| {
        trigger_names.iter().any(|n| reads_name(std::slice::from_ref(f), n))
    });
    if flush_reads_request {
        prelude.push(let_bind(pos, &flushed, None, never(pos)));
    }
    if flush.is_some() {
        // the requests arrived so far; read in a cycle, those before it. A
        // flush drops every one before it, queued or still waiting for a
        // capture, which reaches the queue numbered below the flush
        prelude.push(let_bind(
            pos,
            &requests,
            None,
            ExprKind::Constant(Value::I64(0)).to_expr(pos),
        ));
        let next = ExprKind::BinOp {
            op: BinOp::Add,
            lhs: Arc::new(r#ref(pos, &requests)),
            rhs: Arc::new(ExprKind::Constant(Value::I64(1)).to_expr(pos)),
        }
        .to_expr(pos);
        prelude.push(connect(pos, &requests, sample(pos, r#ref(pos, &request), next)));
    }
    let mut qlets: LPooled<Vec<Expr>> = LPooled::take();
    let mut args: LPooled<Vec<Expr>> = LPooled::take();
    for (name, (expr, _, _)) in captures.iter() {
        if !is_trigger(name) {
            args.push(expr.clone());
        }
    }
    let payload = if args.is_empty() {
        ExprKind::Constant(Value::Null).to_expr(pos)
    } else {
        ExprKind::Tuple { args: Arc::from_iter(args.drain(..)) }.to_expr(pos)
    };
    let dequeued_request = || {
        ExprKind::TupleRef { source: Arc::new(r#ref(pos, &input)), field: 0 }.to_expr(pos)
    };
    let mut queue_args: SmallVec<[(Option<ArcStr>, Expr); 3]> = SmallVec::new();
    queue_args.push((
        Some(literal!("clock")),
        ExprKind::Any {
            args: Arc::from_iter([r#ref(pos, &activation), r#ref(pos, &clock)]),
        }
        .to_expr(pos),
    ));
    if flush.is_some() {
        let before = match flush_reads_request {
            true => r#ref(pos, &flushed),
            false => sample(
                pos,
                r#ref(pos, &format_compact!("#seqfl{id}")),
                r#ref(pos, &requests),
            ),
        };
        queue_args.push((Some(literal!("flush_before")), before));
    }
    // every queued request is paid its captures, however many find one
    // absent
    queue_args.push((
        None,
        ExprKind::BinOp {
            op: BinOp::BankedSample,
            lhs: Arc::new(r#ref(pos, &request)),
            rhs: Arc::new(payload),
        }
        .to_expr(pos),
    ));
    qlets.push(let_bind(pos, &input, None, apply_core(pos, "queue", queue_args)));
    let mut field = 0;
    for (var, (live, name, _)) in captures.iter() {
        let capture = if is_trigger(var) {
            dequeued_request()
        } else {
            let payload =
                ExprKind::TupleRef { source: Arc::new(r#ref(pos, &input)), field: 1 }
                    .to_expr(pos);
            let snapshot =
                ExprKind::TupleRef { source: Arc::new(payload), field }.to_expr(pos);
            field += 1;
            ExprKind::SeqCapture(Arc::new(SeqCaptureExpr {
                machine: seq.spec.id,
                snapshot: Arc::new(snapshot),
                live: Arc::new(live.clone()),
            }))
            .to_expr(pos)
        };
        qlets.push(let_bind(pos, name, None, capture));
    }
    // an abort or flush event reads everything live but the trigger's
    // name, which is the request this run dequeued
    let mut run_names: LPooled<Names> = LPooled::take();
    if !trigger_names.is_empty() {
        for n in &trigger_names {
            run_names
                .insert(n.clone(), Redirect::Snapshot(ArcStr::from(dequeued.as_str())));
        }
        if abort.is_some() || flush.is_some() {
            qlets.push(let_bind(pos, &dequeued, None, dequeued_request()));
        }
    }
    let machine_trigger = SeqTrigger::Expr(Arc::new(r#ref(pos, &input)));
    let abort = abort.map(|e| rewrite(e, &run_names, res));
    let flush = flush.map(|e| rewrite(e, &run_names, res));
    let machine = Parts {
        spec,
        trigger: Some(&machine_trigger),
        abort: abort.as_ref(),
        flush: flush.as_ref(),
        body: &body,
    };
    let queue = Queue {
        clock: &clock,
        flush: flush_reads_request.then_some((flushed.as_str(), requests.as_str())),
        lets: qlets,
        captures: captures.iter().map(|(_, (_, cell, _))| cell.clone()).collect(),
    };
    prelude.push(let_bind(
        pos,
        &result,
        None,
        desugar_plain(&machine, Some(queue), &[], env, scope)?,
    ));
    prelude.push(connect(
        pos,
        &clock,
        sample(pos, r#ref(pos, &result), boolean(pos, true)),
    ));
    prelude.push(r#ref(pos, &result));
    Ok(block(pos, prelude.drain(..)))
}

fn boolean(pos: SourcePosition, value: bool) -> Expr {
    ExprKind::Constant(Value::Bool(value)).to_expr(pos)
}

// XCR claude for gemini: [bug/high] `apply_core` emits lowered seq helper calls
// (`core::filter`, `core::once`, `core::uniq`, `core::queue`) using a relative
// `ModPath::from(["core", name])`, which resolves from the seq's own scope like
// user-written code. Any module declaring a submodule `mod core;` or block importing
// `use str as core;` captures those calls: a `seq` fails compilation with `core::filter
// not defined`, or if the user `core` defines `filter`/`once`/`uniq`, the seq silently
// calls the user functions and computes wrong results or hangs with no diagnostic.
// Reference core's helpers via a root-anchored path or direct pre-resolved core
// bindings that user declarations cannot shadow. probe:
// design/review-2026-12-12/repro/x-scoping-seq-lowering-captured-by-core.sh
// (x-scoping-03)
// 2026-12-13 gemini: Changed seq lowering internal core calls to synthetic #core::*
// paths resolved directly to /core in Env::resolve_path (skipped by IDE references)
// while keeping require_core checking genuine core visibility; pinned by
// lang::modules::{seq_lowering_hygienic_against_shadowed_core,
// dynamic_module_without_core_still_refuses_seq}.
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
        constraints: Arc::from(Vec::<(TVar, Type)>::new()),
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

fn redirect<'a>(p: &ModPath, map: &'a Names) -> Option<&'a Redirect> {
    map.get(ref_key(p))
}

/// A read of `p`.
fn rewrite_path(p: &ModPath, at: SourcePosition, map: &Names) -> ModPath {
    match redirect(p, map) {
        Some(Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)) | None => {
            p.clone()
        }
        Some(r) => {
            note_lowered(r.name(), ref_key(p), Some(at), None);
            ModPath::from([r.name().as_str()])
        }
    }
}

/// A connect's target `p`: a write, or with `deref` a read of the
/// reference written through.
fn rewrite_target(p: &ModPath, at: SourcePosition, deref: bool, map: &Names) -> ModPath {
    match redirect(p, map) {
        Some(Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)) => p.clone(),
        Some(r) if deref => {
            note_lowered(r.name(), ref_key(p), Some(at), None);
            ModPath::from([r.name().as_str()])
        }
        Some(Redirect::Cell(c)) => {
            note_lowered(c, ref_key(p), Some(at), None);
            ModPath::from([c.as_str()])
        }
        _ => p.clone(),
    }
}

fn rewrite(e: &Expr, map: &Names, res: Resolve<'_>) -> Expr {
    rewrite_with(e, map, Rewrite::Bindings, res)
}

/// A copy of `names` for a scope to shadow in.
fn scope(names: &Names) -> LPooled<Names> {
    let mut inner: LPooled<Names> = LPooled::take();
    inner.extend(names.iter().map(|(k, v)| (k.clone(), v.clone())));
    inner
}

/// `map` without the names `binds` reports, for a scope that binds them:
/// a copy only when it holds one.
fn unbound(
    map: &Names,
    binds: impl Fn(&mut dyn FnMut(&ArcStr)),
) -> Option<LPooled<Names>> {
    let mut held = false;
    binds(&mut |n| held |= map.contains_key(n));
    held.then(|| {
        let mut inner = scope(map);
        binds(&mut |n| {
            inner.remove(n);
        });
        inner
    })
}

/// The entries of `map` that `keep` holds: a copy only when it drops one.
fn only(map: &Names, keep: impl Fn(&Redirect) -> bool) -> Option<LPooled<Names>> {
    (!map.values().all(&keep)).then(|| {
        let mut kept = scope(map);
        kept.retain(|_, r| keep(r));
        kept
    })
}

/// A step's scrutinee. A step completes on a fired production after entry;
/// a call is re-issued at entry and answers fired, while a level read as
/// it stands is fired at entry here.
fn issue_expr(e: &Expr, map: &Names, issue: Issue, res: Resolve<'_>) -> Expr {
    let issued = has_call(e);
    let e = rewrite_with(e, map, Rewrite::Issue(issue), res);
    match &e.kind {
        ExprKind::SeqGuard(_) => e,
        _ => guard(if issued { e } else { entry_fire(e, issue.pc) }),
    }
}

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
        ExprKind::Ref { .. } | ExprKind::Constant(_) => any(at_entry(e.clone()), e),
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

/// Whether a step produces later rather than standing as a level: it
/// holds a call, or a nested seq, whose result cell stands from its
/// previous run. A call under `live` is not issued, so it does not count.
/// The rewrite keeps the answer, so it is the same before and after.
fn has_call(e: &Expr) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Apply(_) | ExprKind::Seq(_) => true,
        ExprKind::Lambda(_) | ExprKind::Live(_) => false,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || has_call(c));
            found
        }
    })
}

/// Whether `e` reads this seq's world live: it holds a `live(..)` of its
/// own, not one a lambda or a nested seq in it holds, or a pattern bind
/// of a scrutinee read live.
fn reads_live(e: &Expr, map: &Names) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Live(_) => true,
        ExprKind::Ref { name } => matches!(redirect(name, map), Some(Redirect::Live(_))),
        ExprKind::Lambda(_) | ExprKind::Seq(_) => false,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || reads_live(c, map));
            found
        }
    })
}

fn inline_lambda(mut e: &Expr) -> bool {
    while let ExprKind::ExplicitParens(inner) = &e.kind {
        e = inner;
    }
    matches!(e.kind, ExprKind::Lambda(_))
}

/// One call issued per entry over a snapshot of the arguments taken on
/// the entry event, and again at each fire of an argument read live;
/// only the call's own fired production is this invocation's answer. A
/// nullary call is issued on the entry clock as any other.
fn issue_call(spec: &Expr, mut call: ApplyExpr, map: &Names, issue: Issue) -> Expr {
    let pc = issue.pc;
    let pos = spec.pos;
    let input = format_compact!("#seqargs{}", spec.id.inner());
    let issued = format_compact!("#seqissued{}", spec.id.inner());
    let mut args: LPooled<Vec<Expr>> = LPooled::take();
    args.reserve(call.args.len() + 1);
    args.push(r#ref(pos, pc));
    call.args = Arc::from_iter(call.args.iter().map(|(label, arg)| {
        // a function stays at the call site, where the call resolves it: a
        // name bare, a lambda literal sampled at entry
        let value = if let ExprKind::Ref { name } = &arg.unparen().kind
            && let Some(Redirect::Function(_)) = redirect(name, map)
        {
            arg.clone()
        } else if reads_live(arg, map) {
            // read live, so each of its fires issues the call again
            arg.clone()
        } else if inline_lambda(arg) {
            ExprKind::BinOp {
                op: BinOp::StrictSample,
                lhs: Arc::new(r#ref(arg.pos, pc)),
                rhs: Arc::new(arg.clone()),
            }
            .to_expr(arg.pos)
        } else {
            let field = args.len();
            args.push(arg.clone());
            ExprKind::TupleRef { source: Arc::new(r#ref(arg.pos, &issued)), field }
                .to_expr(arg.pos)
        };
        (label.clone(), value)
    }));
    let input_tuple = if args.len() == 1 {
        args.pop().unwrap()
    } else {
        ExprKind::Tuple { args: Arc::from_iter(args.drain(..)) }.to_expr(pos)
    };
    let mut expr = spec.clone();
    expr.id = ExprId::new();
    expr.kind = ExprKind::Apply(call);
    let snapshot = entry_snapshot(pos, pc, &input);
    block(
        pos,
        [
            let_bind(pos, &input, None, input_tuple),
            select(pos, snapshot, [(pat_bind(&issued), guard(expr))]),
        ],
    )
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

/// One statement of a sequential scope rewritten, its names shadowing
/// the statements after it; a `let rec`'s names are its own value's too.
fn rewrite_step<'a>(
    x: &'a Expr,
    inner: &mut Names,
    local: &mut LocalScope<'a>,
    mode: Rewrite<'_>,
) -> Expr {
    let rec = matches!(&x.kind, ExprKind::Bind(b) if b.rec);
    if rec {
        local.shadow(x, inner);
    }
    let r = rewrite_with(x, inner, mode, local.res);
    if !rec {
        local.shadow(x, inner);
    }
    r
}

/// `stmts` rewritten as one sequential scope.
fn rewrite_stmts(
    stmts: &[Expr],
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Arc<[Expr]> {
    let mut inner = scope(map);
    let mut local = LocalScope::new(res);
    // `mod`, `trait`, and `use` apply block-wide (`mod`/`trait` first, then
    // non-glob `use` aliases, then glob `use` so aliases expand cleanly).
    for x in stmts {
        if matches!(x.kind, ExprKind::Module { .. } | ExprKind::Trait(_)) {
            local.shadow(x, &mut inner);
        }
    }
    for x in stmts {
        if let ExprKind::Use { names, .. } = &x.kind {
            for u in names.iter() {
                if !u.is_glob()
                    && let Some(n) = u.bound_name()
                {
                    local.uses.push((n, &u.path));
                    inner.retain(|k, _| !LocalScope::key_matches(k, n));
                }
            }
        }
    }
    for x in stmts {
        if let ExprKind::Use { names, .. } = &x.kind {
            for u in names.iter() {
                if u.is_glob() {
                    let parts: SmallVec<[&str; 4]> = Path::parts(&u.path.0).collect();
                    if let Some((_, prefix)) = parts.split_last() {
                        inner.retain(|k, _| !local.glob_binds(prefix, k));
                    }
                }
            }
        }
    }
    Arc::from_iter(stmts.iter().map(|x| {
        if matches!(
            x.kind,
            ExprKind::Module { .. } | ExprKind::Trait(_) | ExprKind::Use { .. }
        ) {
            rewrite_with(x, &inner, mode, local.res)
        } else {
            rewrite_step(x, &mut inner, &mut local, mode)
        }
    }))
}

fn rewrite_with(e: &Expr, map: &Names, mode: Rewrite<'_>, res: Resolve<'_>) -> Expr {
    ensure_sufficient(|| rewrite_with_inner(e, map, mode, res))
}

fn rewrite_with_inner(
    e: &Expr,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    if map.is_empty() && !matches!(mode, Rewrite::Issue(_)) {
        return e.clone();
    }
    let rewrite = |e: &Expr, map: &Names| rewrite_with(e, map, mode, res);
    let kind = match &e.kind {
        // what a `live` reads is never a snapshot
        ExprKind::Live(x) => {
            let live = only(map, |r| !r.snapshot());
            let live = live.as_deref().unwrap_or(map);
            ExprKind::Live(Arc::new(rewrite_with(x, live, mode.deferred(), res)))
        }
        ExprKind::Ref { name } => ExprKind::Ref { name: rewrite_path(name, e.pos, map) },
        // a module's body names nothing of the seq's: it is a scope of its own,
        // but a dynamic module's source is an expression here
        ExprKind::Module { name, value } => match &**value {
            ModuleKind::Dynamic { sig, source } => ExprKind::Module {
                name: name.clone(),
                value: Arc::new(ModuleKind::Dynamic {
                    sig: sig.clone(),
                    source: Arc::new(rewrite(source, map)),
                }),
            },
            _ => return e.clone(),
        },
        // a trait's default bodies see the trait's own methods glob-imported
        ExprKind::Trait(t) => {
            let mut inner = scope(map);
            inner.retain(|k, _| !LocalScope::key_matches(k, &t.name.name));
            for m in t.methods.iter() {
                inner.remove(&m.name.name);
            }
            let methods = Arc::from_iter(t.methods.iter().map(|m| {
                let default = m
                    .default
                    .as_ref()
                    .map(|d| rewrite_with(d, &inner, mode.deferred(), res));
                TraitMethod { default, ..m.clone() }
            }));
            ExprKind::Trait(Arc::new(TraitExpr { methods, ..(**t).clone() }))
        }
        ExprKind::Connect { name, at, value, deref } => ExprKind::Connect {
            name: rewrite_target(name, at.get().unwrap_or(e.pos), *deref, map),
            at: *at,
            value: Arc::new(rewrite(value, map)),
            deref: *deref,
        },
        ExprKind::Until(x) => {
            ExprKind::Until(Arc::new(rewrite_with(x, map, mode.deferred(), res)))
        }
        ExprKind::TryWith(t) => {
            let with_map = unbound(map, |f| f(&t.bind.name));
            ExprKind::TryWith(Arc::new(TryWithExpr {
                body: rewrite_stmts(&t.body, map, mode, res),
                bind: t.bind.clone(),
                constraint: t.constraint.clone(),
                handler: rewrite_stmts(
                    &t.handler,
                    with_map.as_deref().unwrap_or(map),
                    mode,
                    res,
                ),
            }))
        }
        // the trigger is the outer step's, issued with it; the clauses
        // and the body belong to the inner machine's own runs
        ExprKind::Seq(s) => {
            let SeqExpr { kind, trigger, abort, body } = &**s;
            let outer =
                only(map, |r| !matches!(r, Redirect::Entry(_) | Redirect::Capture(_)));
            let outer = outer.as_deref().unwrap_or(map);
            let trigger = trigger.as_ref().map(|t| t.map(|e| rewrite(e, outer)));
            let inner = match &trigger {
                Some(SeqTrigger::Bind(b)) => {
                    unbound(outer, |f| b.pattern.with_names(&mut |n| f(n)))
                }
                _ => None,
            };
            let inner = inner.as_deref().unwrap_or(outer);
            let clause =
                |e: &Arc<Expr>| Arc::new(rewrite_with(e, inner, mode.deferred(), res));
            let abort = abort.as_ref().map(clause);
            let kind = match kind {
                SeqKind::Plain => SeqKind::Plain,
                SeqKind::On => SeqKind::On,
                SeqKind::Fresh => SeqKind::Fresh,
                SeqKind::Queued { flush } => {
                    SeqKind::Queued { flush: flush.as_ref().map(clause) }
                }
            };
            let body = rewrite_stmts(body, inner, mode.deferred(), res);
            let seq = ExprKind::Seq(Arc::new(SeqExpr { kind, trigger, abort, body }));
            // issued with its step, it answers only once this run's fires
            match mode {
                Rewrite::Issue(_) => ExprKind::SeqGuard(Arc::new(seq.to_expr(e.pos))),
                _ => seq,
            }
        }
        ExprKind::Qop { arg: x, written } => {
            let original = written.clone().unwrap_or_else(|| x.clone());
            let x = rewrite(x, map);
            let arg = match mode {
                // A `?` over a level fires at entry as it stands, so a
                // carried error raises at every entry, and tracks after.
                Rewrite::Issue(issue) if !has_call(&x) => {
                    Arc::new(entry_fire(x, issue.pc))
                }
                _ => Arc::new(x),
            };
            let written = (arg != original).then_some(original);
            ExprKind::Qop { arg, written }
        }
        // a place's root reaches the variable itself; its indices, keys,
        // dereferenced roots and any non-place operand read through the full map
        ExprKind::ByRef(m, x) => {
            let inner = match x.place() {
                Some(_) => {
                    let cells = only(map, |r| matches!(r, Redirect::Cell(_)));
                    let cells = cells.as_deref().unwrap_or(map);
                    rewrite_place(x, cells, map, mode, res)
                }
                None => rewrite_with(x, map, mode, res),
            };
            ExprKind::ByRef(*m, Arc::new(inner))
        }
        ExprKind::Block { exprs } => {
            ExprKind::Block { exprs: rewrite_stmts(exprs, map, mode, res) }
        }
        ExprKind::Apply(a) => {
            let function = match callee_ref(e) {
                Some(f) => {
                    let unsnapped = only(map, |r| !r.snapshot());
                    rewrite(f, unsnapped.as_deref().unwrap_or(map))
                }
                None => rewrite(&a.function, map),
            };
            let call = ApplyExpr {
                function: Arc::new(function),
                args: Arc::from_iter(
                    a.args.iter().map(|(n, v)| (n.clone(), rewrite(v, map))),
                ),
            };
            if let Rewrite::Issue(issue) = mode {
                return issue_call(e, call, map, issue);
            }
            ExprKind::Apply(call)
        }
        // A call-free scrutinee fires at entry, so a re-match re-emits a level
        // arm while an arm holding an issued call waits on its own completion.
        ExprKind::Select(s) => ExprKind::Select(SelectExpr {
            arg: Arc::new(match mode {
                Rewrite::Issue(issue) if !has_call(&s.arg) => {
                    entry_fire(rewrite(&s.arg, map), issue.pc)
                }
                _ => rewrite(&s.arg, map),
            }),
            arms: Arc::from_iter(s.arms.iter().map(|(p, b)| {
                let inner = if reads_live(&s.arg, map) {
                    let mut inner = scope(map);
                    p.structure_predicate.with_names(&mut |n| {
                        inner.insert(n.clone(), Redirect::Live(n.clone()));
                    });
                    Some(inner)
                } else {
                    unbound(map, |f| p.structure_predicate.with_names(&mut |n| f(n)))
                };
                let inner = inner.as_deref().unwrap_or(map);
                let guard = p.guard.as_ref().map(|g| rewrite(g, inner));
                let mut p = p.clone();
                p.guard = guard;
                (p, rewrite(b, inner))
            })),
        }),
        ExprKind::Catch(c) => {
            let inner = unbound(map, |f| f(&c.bind.name));
            let inner = inner.as_deref().unwrap_or(map);
            ExprKind::Catch(Arc::new(CatchExpr {
                bind: c.bind.clone(),
                constraint: c.constraint.clone(),
                handler: Arc::new(rewrite_with(&c.handler, inner, mode.deferred(), res)),
                // a machine's and a try's roles are built after every rewrite
                role: c.role.clone(),
            }))
        }
        ExprKind::Lambda(l) => {
            let inner = unbound(map, |f| {
                l.args.iter().for_each(|a| a.pattern.with_names(&mut |n| f(n)))
            });
            let inner = inner.as_deref().unwrap_or(map);
            let args = Arc::from_iter(l.args.iter().map(|a| Arg {
                comments: a.comments.clone(),
                kind: match &a.kind {
                    ArgKind::Defaulted(d) => {
                        ArgKind::Defaulted(rewrite_with(d, map, mode.deferred(), res))
                    }
                    other => other.clone(),
                },
                pattern: a.pattern.clone(),
                constraint: a.constraint.clone(),
                pos: a.pos,
            }));
            let body = match &l.body {
                LambdaBody::Expr(b) => {
                    LambdaBody::Expr(rewrite_with(b, inner, mode.deferred(), res))
                }
                LambdaBody::Builtin(s) => LambdaBody::Builtin(s.clone()),
            };
            ExprKind::Lambda(Arc::new(LambdaExpr {
                vargs_comments: l.vargs_comments.clone(),
                below: l.below.clone(),
                args,
                vargs: l.vargs.clone(),
                rtype: l.rtype.clone(),
                constraints: l.constraints.clone(),
                throws: l.throws.clone(),
                body,
            }))
        }
        _ => return e.map_children(&mut |c| rewrite(c, map)),
    };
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

fn let_bind(pos: SourcePosition, name: &str, typ: Option<Type>, value: Expr) -> Expr {
    ExprKind::Bind(Arc::new(BindExpr {
        rec: false,
        pattern: StructurePattern::Bind(Name::from(name)),
        typ,
        value,
    }))
    .to_expr(pos)
}

fn let_pat(
    pos: SourcePosition,
    pattern: StructurePattern,
    typ: Option<Type>,
    value: Expr,
) -> Expr {
    ExprKind::Bind(Arc::new(BindExpr { rec: false, pattern, typ, value })).to_expr(pos)
}

fn connect(pos: SourcePosition, name: &str, value: Expr) -> Expr {
    connect_path(pos, ModPath::from([name]), WrittenAt::NOWHERE, false, value)
}

fn connect_path(
    pos: SourcePosition,
    name: ModPath,
    at: WrittenAt,
    deref: bool,
    value: Expr,
) -> Expr {
    ExprKind::Connect { name, at, value: Arc::new(value), deref }.to_expr(pos)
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

fn rewrite_place(
    e: &Expr,
    cells: &Names,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    ensure_sufficient(|| {
        let kind = match &e.kind {
            ExprKind::ExplicitParens(inner) => ExprKind::ExplicitParens(Arc::new(
                rewrite_place(inner, cells, map, mode, res),
            )),
            ExprKind::ArrayRef { source, i } => ExprKind::ArrayRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                i: Arc::new(rewrite_with(i, map, mode, res)),
            },
            ExprKind::MapRef { source, key } => ExprKind::MapRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                key: Arc::new(rewrite_with(key, map, mode, res)),
            },
            ExprKind::TupleRef { source, field } => ExprKind::TupleRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                field: *field,
            },
            ExprKind::StructRef { source, field } => ExprKind::StructRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                field: field.clone(),
            },
            ExprKind::Ref { .. } => return rewrite_with(e, cells, mode.deferred(), res),
            ExprKind::Deref(inner) => {
                ExprKind::Deref(Arc::new(rewrite_with(inner, map, mode, res)))
            }
            _ => return rewrite_with(e, map, mode, res),
        };
        e.with_kind(kind)
    })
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

#[cfg(test)]
mod test {
    use super::*;
    use crate::expr::parser::{max_nesting, parse_one};

    /// Every expression of a lowered machine comes from the seq's
    /// source, whatever the thread built last.
    #[test]
    fn a_machine_has_the_seq_origin() {
        use crate::expr::{Origin, Source, parser::parse};
        let ori = |name: &str| {
            Origin::new(
                None,
                Source::Vfs(ArcStr::from(name)),
                ArcStr::from("seq { a <- 1; b <- a; let c = f(b); c }"),
            )
        };
        let seq = parse(ori("seq")).expect("parses");
        let _elsewhere = OriginScope::enter(Arc::new(ori("elsewhere")));
        let lowered = desugar(&seq[0], &Env::default(), &ModPath::root()).unwrap();
        let foreign = lowered.fold(0, &mut |n, e| {
            n + (e.ori.source != Source::Vfs(ArcStr::from("seq"))) as usize
        });
        assert_eq!(foreign, 0);
    }

    /// The compiler asks each seq it compiles for its fixed untils, the
    /// source seq and every seq its lowering builds: a `seqq let`'s until
    /// is named once over both.
    #[test]
    fn a_seqq_let_names_a_fixed_until_once() {
        let seq = parse_one("seqq let c = t { until flag; c }").expect("parses");
        let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
        let named = lowered.fold(fixed_untils(&seq).len(), &mut |n, e| match &e.kind {
            ExprKind::Seq(_) => n + fixed_untils(e).len(),
            _ => n,
        });
        assert_eq!(named, 1, "{lowered}");
    }

    #[test]
    fn the_pc_type_has_constant_size() {
        for n in [1, 32] {
            let mut body: LPooled<String> = LPooled::take();
            for _ in 0..n {
                body.push_str("f(1); ");
            }
            let seq = parse_one(&format_compact!("seq {{ {body} }}")).expect("parses");
            let lowered = desugar(&seq, &Env::default(), &ModPath::root()).unwrap();
            let mut found = false;
            lowered.fold((), &mut |(), e| {
                if let ExprKind::Bind(b) = &e.kind
                    && b.pattern.single_bind().is_some_and(|n| numbered(n, PC, &[1]))
                {
                    assert_eq!(b.typ, Some(Type::Primitive(Typ::I64.into())));
                    found = true;
                }
            });
            assert!(found);
        }
    }

    /// A seq lowers to a flat list of steps however long it is: no
    /// step nests the next.
    #[test]
    fn a_long_seq_lowers_flat() {
        let n = 4 * max_nesting();
        let body = (0..n).map(|i| format!("a <- {i}")).collect::<Vec<_>>().join("; ");
        let seq = parse_one(&format_compact!("seq {{ {body} }}")).expect("parses");
        let lowered = std::thread::Builder::new()
            .stack_size(512 * 1024)
            .spawn(move || {
                desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers")
            })
            .expect("spawn")
            .join()
            .expect("seq lowering overflowed the stack");
        let steps = lowered.fold(0, &mut |n, e| match &e.kind {
            ExprKind::SeqMachine(m) => n + m.steps.len(),
            _ => n,
        });
        assert_eq!(steps, n);
    }

    /// A step under nested trys carries one jump catch, its innermost
    /// try's: that try catches every error its body raises.
    #[test]
    fn nested_trys_put_one_catch_on_a_step() {
        let d = 40;
        let mut body = String::from("let v0 = f()?");
        for i in 1..=d {
            body = format!("let v{i} = try {{ {body}; 1 }} with(e) {{ 0 }}");
        }
        let seq = parse_one(&format!("seq {{ {body}; v{d} }}")).expect("parses");
        let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
        let tries = lowered.fold(0, &mut |n, e| match &e.kind {
            ExprKind::Catch(c) if matches!(c.role, CatchRole::Try { .. }) => n + 1,
            _ => n,
        });
        let steps = lowered.fold(0, &mut |n, e| match &e.kind {
            ExprKind::SeqMachine(m) => n + m.steps.len(),
            _ => n,
        });
        assert!(tries <= steps, "{tries} try catches over {steps} steps");
    }

    /// A function the body binds is passed bare to an issued call, though
    /// a callback elsewhere binds its name: only the callback's own body
    /// sees that binding.
    #[test]
    fn a_function_stays_at_the_call_site_past_an_unrelated_binding() {
        let seq = parse_one(
            "seq t { let inc = |x| x + 1; let a = array::map([t, 2], inc); \
             let b = array::map([3], |inc| inc); (a, b) }",
        )
        .expect("parses");
        let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
        let bare = lowered.fold(0, &mut |n, e| match &e.kind {
            ExprKind::Apply(a) if a.args.len() == 2 => {
                n + matches!(&a.args[1].1.kind,
                    ExprKind::Ref { name } if simple_name(name) == Some("inc"))
                    as usize
            }
            _ => n,
        });
        assert_eq!(bare, 1, "{lowered}");
    }

    fn names(entries: &[(&str, Redirect)]) -> Names {
        entries.iter().map(|(n, r)| (ArcStr::from(*n), r.clone())).collect()
    }

    #[test]
    fn cells_name_what_was_written() {
        let w = |c: &str| written_name(c).map(|n| n.to_string());
        assert_eq!(w(&written_cell("#seqt12", "y")).as_deref(), Some("y"));
        assert_eq!(w(&written_cell("#seqt12", "/m/t")).as_deref(), Some("m::t"));
        assert_eq!(w(&written_cell("#seqs12_0_3", "a_1")).as_deref(), Some("a_1"));
        assert_eq!(w(&written_cell("#seqs12_0_3", "/m/t")).as_deref(), Some("m::t"));
        assert_eq!(w(&written_cell("#seqqcap12_0", "y")).as_deref(), Some("y"));
        assert_eq!(w(&written_cell("#seqe12", "e")).as_deref(), Some("e"));
        let cap = written_cell("#seqqcap12_0", "/m/t");
        assert_eq!(w(&written_cell("#seqs12_0_3", &cap)).as_deref(), Some("m::t"));
        for lowered in [
            "#seqtv12",
            "#seqt_y",
            "#seqt12_",
            "#seqs12_0",
            "#seqsin12_0",
            "#seqedge12",
            "#seqqcap12_0",
            "y",
        ] {
            assert_eq!(w(lowered), None, "{lowered}");
        }
    }

    fn cell(n: &str) -> Redirect {
        Redirect::Cell(ArcStr::from(n))
    }

    fn snapshot(n: &str) -> Redirect {
        Redirect::Snapshot(ArcStr::from(n))
    }

    /// The rewrite's scoping: a name bound inside the rewritten
    /// expression is not redirected where that binding is in scope, and
    /// a snapshot takes only reads, never a call's function.
    #[test]
    fn the_rewrite_respects_scopes() {
        let map = names(&[
            ("f", cell("cf")),
            ("x", cell("cx")),
            ("e", cell("ce")),
            ("t", snapshot("st")),
            ("c", snapshot("sc")),
        ]);
        let bindings = Rewrite::Bindings;
        for (src, expected, mode) in [
            (
                "{ let rec f = |n| f(n - 1); f(x) }",
                "{ let rec f = |n| f(n - 1); f(cx) }",
                bindings,
            ),
            ("{ let f = |n| f(n); f(x) }", "{ let f = |n| cf(n); f(cx) }", bindings),
            ("select x { f => f, _ => f }", "select cx { f => f, _ => cf }", bindings),
            ("|f, y| f + x", "|f, y| f + cx", bindings),
            (
                "seq { try { e } with(e) { e } }",
                "seq { try { ce } with(e) { e } }",
                bindings,
            ),
            ("t <- t + 1", "t <- st + 1", bindings),
            ("x <- x + 1", "cx <- cx + 1", bindings),
            ("{ let q = &t; *q <- 10 }", "{ let q = &t; *q <- 10 }", bindings),
            ("{ let q = &x; *q <- t }", "{ let q = &cx; *q <- st }", bindings),
            ("&x[t]", "&cx[st]", bindings),
            ("&mut x[t]{c}", "&mut cx[st]{sc}", bindings),
            ("&mut (*t)[c]", "&mut (*st)[sc]", bindings),
            ("&(t + c)", "&(st + sc)", bindings),
            ("&x[t..c]", "&cx[st..sc]", bindings),
            ("seq let (f, y) = t { f + x }", "seq let (f, y) = st { f + cx }", bindings),
            ("c(c, f(x))", "c(sc, cf(cx))", bindings),
            (
                "seq abort(g(c)) { h(c) }",
                "seq abort(g(sc)) { h(sc) }",
                Rewrite::Issue(Issue { pc: "pc" }),
            ),
        ] {
            let env = Env::default();
            let root = ModPath::root();
            let got = rewrite_with(
                &parse_one(src).expect("parses"),
                &map,
                mode,
                Resolve { env: &env, scope: &root },
            );
            let want = parse_one(expected).expect("parses");
            assert_eq!(got.to_string(), want.to_string(), "{src}");
        }
    }

    #[test]
    fn nested_seq_keeps_request_and_takes_own_entries() {
        let map = names(&[
            ("request", snapshot("request_snapshot")),
            ("bound", cell("bound_cell")),
            ("captured", Redirect::Capture(literal!("captured_snapshot"))),
            ("entry", Redirect::Entry(literal!("entry_snapshot"))),
        ]);
        let env = Env::default();
        let root = ModPath::root();
        let source = parse_one("seq request { (bound, captured, entry) }").unwrap();
        let expected =
            parse_one("seq request_snapshot { (bound_cell, captured, entry) }").unwrap();
        assert_eq!(
            rewrite(&source, &map, Resolve { env: &env, scope: &root }).to_string(),
            expected.to_string()
        );
    }

    #[test]
    fn parenthesized_trigger_is_snapshotted() {
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        env.bind_variable(
            &root,
            "t",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            ori,
        );
        let plain = parse_one("seq (t) { t }").unwrap();
        let lowered = desugar(&plain, &env, &root).unwrap();
        let trig_cell = format_compact!("{TRIGGER}{}_t", plain.id.inner());
        let has_cell = lowered.fold(false, &mut |found, e| {
            found
                || matches!(&e.kind, ExprKind::Bind(b)
                    if b.pattern.single_bind().is_some_and(|n| n.as_str() == trig_cell.as_str()))
        });
        assert!(has_cell, "expected trigger snapshot cell {trig_cell} in {lowered}");

        let queued = parse_one("seqq (t) { t <- 1; t }").unwrap();
        let lowered_q = desugar(&queued, &env, &root).unwrap();
        let has_cap = lowered_q.fold(false, &mut |found, e| {
            found
                || matches!(&e.kind, ExprKind::Bind(b)
                    if b.pattern.single_bind().is_some_and(|n| n.starts_with(CAPTURE) && n.ends_with("_t")))
        });
        assert!(has_cap, "expected seqq trigger capture in {lowered_q}");
    }

    #[test]
    fn deref_connect_preserves_target_position() {
        use crate::ide::{Ide, IdeMode};
        use parking_lot::Mutex;

        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        env.bind_variable(&root, "r", Type::Bottom, Default::default(), ori);
        let ide = Arc::new(Mutex::new(Ide::new()));
        env.ide = IdeMode::Lsp(Some(ide.clone()));

        // `seq t { *r <- 5 }` — `*` is at column 9, `r` is at column 10.
        let src = "seq t { *r <- 5 }";
        let seq = parse_one(src).unwrap();
        let lowered = desugar(&seq, &env, &root).unwrap();

        let connect_at = lowered.fold(None, &mut |found, e| {
            found.or_else(|| match &e.kind {
                ExprKind::Connect { deref: true, at, .. } => at.get(),
                _ => None,
            })
        });
        assert_eq!(connect_at, Some(SourcePosition { line: 1, column: 10 }));

        let snap_ref_pos = lowered.fold(None, &mut |found, e| {
            found.or_else(|| match &e.kind {
                ExprKind::Ref { name } if simple_name(name) == Some("r") => Some(e.pos),
                _ => None,
            })
        });
        assert_eq!(snap_ref_pos, Some(SourcePosition { line: 1, column: 10 }));

        let sites: Vec<_> = ide
            .lock()
            .lowered
            .values()
            .filter(|l| l.written == "r")
            .flat_map(|l| l.sites.iter().copied())
            .collect();
        assert_eq!(sites, vec![SourcePosition { line: 1, column: 10 }]);
    }

    #[test]
    fn dynamic_module_seq_without_core_is_refused() {
        use crate::env::LoadToken;

        let mut env = Env::default();
        let root = ModPath::root();
        let token = LoadToken::new(
            None,
            ModPath::from(["foo"]),
            literal!("foo"),
            std::iter::empty(),
            BindId::new(),
        );
        env.lexical.load = env.lexical.load.with_own(token);
        for (src, kw) in [("seq x { x }", "seq"), ("seqq x { x }", "seqq")] {
            let e = parse_one(src).unwrap();
            let err = desugar(&e, &env, &root).unwrap_err();
            let msg = format!("{err:#}");
            assert!(
                msg.contains(&format!(
                    "{kw} in a dynamic module requires `use core;` in its sig"
                )),
                "{msg}"
            );
        }
    }

    #[test]
    fn strip_live_handles_clauses_and_nested_triggers() {
        let env = Env::default();
        let root = ModPath::root();
        let has_live = |e: &Expr| {
            e.fold(false, &mut |found, x| found || matches!(x.kind, ExprKind::Live(_)))
        };
        let abort_seq = parse_one("seq t; abort(live(x)) { t }").unwrap();
        let lowered = desugar(&abort_seq, &env, &root).unwrap();
        assert!(!has_live(&lowered), "unexpected live in {lowered}");

        let flush_seq = parse_one("seqq t; flush(live(x)) { t }").unwrap();
        let lowered = desugar(&flush_seq, &env, &root).unwrap();
        assert!(!has_live(&lowered), "unexpected live in {lowered}");

        let nested = parse_one("seq t { seq live(x) { live(y) } }").unwrap();
        let lowered = desugar(&nested, &env, &root).unwrap();
        let inner = lowered.fold(None, &mut |found, x| {
            found.or_else(|| match &x.kind {
                ExprKind::Seq(s) => Some(s.clone()),
                _ => None,
            })
        });
        let inner = inner.expect("nested seq");
        assert!(!has_live(inner.trigger.as_ref().unwrap().expr()));
        assert!(has_live(&inner.body[0]), "inner body live must stay for inner lowering");
    }

    #[test]
    fn glob_use_drops_only_module_bindings() {
        let mut env = Env::default();
        let root = ModPath::root();
        let m = ModPath::from(["m"]);
        env.lexical.modules.insert_cow(m.clone());
        let ori = Arc::new(Origin::default());
        env.bind_variable(&m, "len", Type::Bottom, Default::default(), ori);
        let map = names(&[
            ("x", cell("cx")),
            ("len", snapshot("slen")),
            ("y", Redirect::Capture(literal!("cy"))),
        ]);
        let res = Resolve { env: &env, scope: &root };
        let src = parse_one("{ use m::*; (x, len, y) }").unwrap();
        let got = rewrite(&src, &map, res);
        let want = parse_one("{ use m::*; (cx, len, cy) }").unwrap();
        assert_eq!(got.to_string(), want.to_string());

        let alias_src = parse_one("{ use m as a; use a::*; (x, len, y) }").unwrap();
        let got_alias = rewrite(&alias_src, &map, res);
        let want_alias = parse_one("{ use m as a; use a::*; (cx, len, cy) }").unwrap();
        assert_eq!(got_alias.to_string(), want_alias.to_string());

        let loc_mod = ExprKind::Module {
            name: Name::from("loc"),
            value: Arc::new(ModuleKind::Resolved {
                exprs: Arc::from_iter([parse_one("let y = 1").unwrap()]),
                sig: None,
                from_interface: false,
            }),
        }
        .to_expr(Default::default());
        let local_block = ExprKind::Block {
            exprs: Arc::from_iter([
                loc_mod.clone(),
                parse_one("use loc::*").unwrap(),
                parse_one("(x, y)").unwrap(),
            ]),
        }
        .to_expr(Default::default());
        let got_local = rewrite(&local_block, &map, res);
        let ExprKind::Block { exprs } = &got_local.kind else { panic!("expected block") };
        assert_eq!(exprs[2].to_string(), "(cx, y)");
    }

    #[test]
    fn nested_trys_without_local_decls_share_one_scope() {
        let env = Env::default();
        let root = ModPath::root();
        let d = 20;
        let src = format!(
            "seq {{ {}1; 1{} }}",
            "try { 1; ".repeat(d),
            " } with(e) { 0 }".repeat(d)
        );
        let seq = parse_one(&src).unwrap();
        let lowered = desugar(&seq, &env, &root).unwrap();
        let scope_count = lowered.fold(0, &mut |n, e| match &e.kind {
            ExprKind::SeqMachine(m) => n + m.scopes.len(),
            _ => n,
        });
        assert_eq!(scope_count, 1);

        let with_let = parse_one("seq { try { let a = 1; a } with(e) { 0 } }").unwrap();
        let lowered_let = desugar(&with_let, &env, &root).unwrap();
        let let_scopes = lowered_let.fold(0, &mut |n, e| match &e.kind {
            ExprKind::SeqMachine(m) => n + m.scopes.len(),
            _ => n,
        });
        assert_eq!(let_scopes, 2);
    }
}
