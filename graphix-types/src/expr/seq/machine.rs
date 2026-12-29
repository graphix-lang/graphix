use super::{
    CAUGHT, ENTRY_INPUT, ENTRY_SNAPSHOT, HANDLED, IDLE, IMMUT_TRIGGER, PC, Parts,
    RUN_EVENT, STATEMENT_VALUE, STEP_VALUE, TRIGGER, apply_core, apply_filter, block,
    boolean, captured, connect, connect_path, declaration_refused, decorated,
    direct_lambda, entry_fire, entry_snapshot, guard, idle_of, integer, is_declaration,
    is_function, lambda_sampling, let_bind, let_mut_bind, let_pat, machine_state, never,
    note_lowered, pat_lit, reads_name, r#ref, ref_key, refuse_in_seq, refuse_rec,
    rewrite::{
        EntryBase, EnvRewriter, Issue, Names, Redirect, Resolve, Rewrite, fn_names,
        imported_reads, redirect, rewrite, rewrite_target,
    },
    sample, select, simple_name, strip_live, written_cell,
};
use crate::{
    SourcePosition,
    env::Env,
    expr::{
        At, Attr, BindExpr, BindKind, CatchExpr, CatchRole, ConnectKind, Decorations,
        Expr, ExprKind, ModPath, Name, SeqMachineExpr, SeqStep, SeqTrigger,
        StructurePattern, TryWithExpr, WrittenAt,
    },
    stack::ensure_sufficient,
    typ::Type,
};
use ahash::AHashSet;
use anyhow::{Result, anyhow};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use indexmap::IndexMap;
use netidx_core::path::Path;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::mem;
use triomphe::Arc;

/// What a `seqq` hands its machine: the credit clock an abort returns a
/// credit on, and the queue its flush empties.
pub(super) struct Queue<'a> {
    pub(super) clock: &'a str,
    /// The variable the flush is written to when the flush reads the run's
    /// request, a cycle late, and the count of requests it carries: the
    /// queue keeps those that arrived with the flush or after. `None` when
    /// the queue reads the flush event itself, in its own cycle.
    pub(super) flush: Option<(&'a str, &'a str)>,
    /// The queue and the lets that read it: emitted after a flush the
    /// queue reads, before the events that read the run's request.
    pub(super) lets: LPooled<Vec<Expr>>,
    /// The cells the lets bind to the run's captures.
    pub(super) captures: LPooled<AHashSet<ArcStr>>,
    /// The outer variables the body lends by `&mut`.
    pub(super) lent: Arc<[ModPath]>,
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
                && (reads(&n) || !aliases.is_empty())
            {
                let c = written_cell(&format_compact!("{IMMUT_TRIGGER}{id}"), &n);
                decls.push(let_mut_bind(inner.pos, &c, None, never(inner.pos)));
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
            let prefix = if b.kind.is_mut() { TRIGGER } else { IMMUT_TRIGGER };
            let cell = |n: &str| written_cell(&format_compact!("{prefix}{id}"), n);
            let vpos = b.value.pos;
            let single = matches!(b.pattern, StructurePattern::Bind(_));
            let mut body: LPooled<Vec<Expr>> = LPooled::take();
            if !single {
                body.push(let_pat(
                    pos,
                    BindKind::Plain,
                    b.pattern.clone(),
                    b.typ.clone(),
                    r#ref(pos, go),
                ));
            }
            let mut has_names = false;
            b.pattern.with_bound_names(&mut |n| {
                has_names = true;
                let c = cell(n.as_str());
                note_lowered(&c, n, None, Some((n.pos_or(pos), &spec.ori)));
                if single || b.typ.is_none() {
                    let typ = if single { b.typ.clone() } else { None };
                    decls.push(let_mut_bind(n.pos_or(vpos), &c, typ, never(vpos)));
                }
                let v = if single { r#ref(pos, go) } else { r#ref(pos, n) };
                body.push(connect(pos, &c, v));
                visible.insert(n.name.clone(), Redirect::Cell(c));
            });
            if !single && b.typ.is_some() && has_names {
                decls.push(machine_state(let_pat(
                    vpos,
                    BindKind::Mut,
                    rename_pattern(&b.pattern, &cell),
                    b.typ.clone(),
                    never(vpos),
                )));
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

pub(super) fn desugar_plain(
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

    let res = Resolve::new(env, scope_path);
    let no_captures = AHashSet::new();
    let captures = queue.as_ref().map_or(&no_captures, |q| &q.captures);
    let (rew, rew_scope) = EnvRewriter::new_for_block(
        res,
        &visible,
        (!captures.is_empty()).then_some(captures),
    );
    let mut machine = Machine {
        issue: Issue { pc: &pc },
        result: &result,
        id,
        env,
        scope_path,
        captures,
        rew,
        rew_scope,
        vis: ScopedNames::new(visible),
        snapshots: 0,
        steps: LPooled::take(),
        scopes: LPooled::take(),
        scope: 0,
        decls: LPooled::take(),
    };
    machine.scopes.push(0);
    let mut sink = Sink::new();
    sink.push(Write::Result);
    machine.lower_stmts(&steps, &sink)?;
    let Machine { steps: mut built, scopes, decls: mut join_cells, vis, .. } = machine;
    let visible = vis.into_map();
    let labels: SmallVec<[ArcStr; 8]> = (0..built.len()).map(label).collect();

    let mut exprs: LPooled<Vec<Expr>> = LPooled::take();
    exprs.push(let_mut_bind(
        pos,
        &pc,
        Some(Type::Primitive(Typ::I64.into())),
        integer(pos, IDLE),
    ));
    exprs.push(let_bind(pos, &idle, None, idle_of(pos, &pc)));
    exprs.push(let_mut_bind(pos, &result, None, never(pos)));
    exprs.extend(snapshot_decls);
    exprs.extend(join_cells.drain(..));
    let lent = queue.as_ref().map_or_else(|| Arc::from_iter([]), |q| q.lent.clone());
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
            let trig = || trig_expr.with_kind(trig_expr.kind.clone());
            exprs.push(let_bind(
                pos,
                &go_ok,
                None,
                ExprKind::Any {
                    args: Arc::from_iter([
                        sample(pos, r#ref(pos, &flushed), boolean(pos, false)),
                        sample(pos, trig(), r#ref(pos, &idle)),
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
                        sample(pos, trig(), boolean(pos, false)),
                    ]),
                }
                .to_expr(pos),
            ));
            let dropped = apply_filter(pos, trig(), lambda_sampling(pos, &cancel));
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
            lent,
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
        out.push(let_mut_bind(pos, &armed, None, boolean(pos, false)));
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
        kind: BindKind,
        pattern: StructurePattern,
        typ: Option<Type>,
    },
    Connect {
        name: ModPath,
        at: WrittenAt,
        kind: ConnectKind,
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

/// Visible redirects with a scoped undo log for nested blocks and per-step
/// entry snapshots.
struct ScopedNames {
    map: LPooled<Names>,
    frames: SmallVec<[usize; 4]>,
    undo: LPooled<Vec<(ArcStr, Option<Redirect>)>>,
}

impl ScopedNames {
    fn new(map: LPooled<Names>) -> Self {
        Self { map, frames: SmallVec::new(), undo: LPooled::take() }
    }

    fn into_map(self) -> LPooled<Names> {
        debug_assert!(self.frames.is_empty());
        self.map
    }

    fn push_frame(&mut self) {
        self.frames.push(self.undo.len());
    }

    fn pop_frame(&mut self) {
        let start = self.frames.pop().expect("balanced frames");
        for (k, prev) in self.undo.drain(start..).rev() {
            match prev {
                Some(v) => {
                    self.map.insert(k, v);
                }
                None => {
                    self.map.remove(&k);
                }
            }
        }
    }

    fn insert(&mut self, k: ArcStr, v: Redirect) {
        let prev = self.map.insert(k.clone(), v);
        self.undo.push((k, prev));
    }

    fn insert_if_absent(&mut self, k: ArcStr, v: Redirect) {
        if !self.map.contains_key(&k) {
            self.insert(k, v);
        }
    }

    fn remove(&mut self, k: &str) {
        if let Some((k, prev)) = self.map.remove_entry(k) {
            self.undo.push((k, Some(prev)));
        }
    }

    fn shadow(&mut self, e: &Expr) {
        match &e.kind {
            ExprKind::Bind(b) => match b.pattern.single_bind() {
                Some(n) if !b.kind.is_mut() && direct_lambda(&b.value) => {
                    self.insert(n.clone(), Redirect::Function(n.clone()));
                }
                _ => b.pattern.with_names(&mut |n| self.remove(n.as_str())),
            },
            ExprKind::Module { name, .. } => {
                let mut dropped: SmallVec<[ArcStr; 4]> = SmallVec::new();
                for k in self.map.keys() {
                    if k == name.as_str()
                        || (k.starts_with('/')
                            && Path::parts(k.as_str()).next() == Some(name.as_str()))
                    {
                        dropped.push(k.clone());
                    }
                }
                for k in dropped {
                    self.remove(k.as_str());
                }
            }
            _ => (),
        }
    }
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
    /// Persistent rewriter shared across the seq's steps.
    rew: EnvRewriter<'a>,
    /// Current lexical scope in `rew`.
    rew_scope: ModPath,
    /// Visible redirects for snapshots and connect targets.
    vis: ScopedNames,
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
    entries: LPooled<Vec<(ArcStr, Redirect)>>,
    reads: LPooled<Vec<(ArcStr, Expr)>>,
    n: usize,
    pos: SourcePosition,
}

fn label(k: usize) -> ArcStr {
    ArcStr::from(format_compact!("S{k}").as_str())
}

impl<'a> Machine<'a> {
    fn enter_rew_scope(&mut self) -> ModPath {
        let child = self.rew.child_scope(&self.rew_scope);
        mem::replace(&mut self.rew_scope, child)
    }

    fn with_snapshot<T>(
        &mut self,
        entries: &[(ArcStr, Redirect)],
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.vis.push_frame();
        for (k, r) in entries {
            self.vis.insert(k.clone(), r.clone());
        }
        self.rew.set_step_entries(&self.rew_scope, entries);
        let out = f(self);
        self.rew.clear_step_entries();
        self.vis.pop_frame();
        out
    }

    /// The step's entry snapshot of `e`'s external variables and completed
    /// local lets, `live` aside (`design/seq_blocks.md` §5). Each read goes
    /// to a cell filled at the
    /// step's entry, or when all named inputs are present, as an issued
    /// call takes its argument tuple. The references the
    /// step's `sink` writes through are read at its entry too, and so are a
    /// `seqq`'s capture cells, whose variables a callee's write makes live.
    fn snapshot(&mut self, e: &Expr, sink: &[Write]) -> Snapshot {
        let mut vars: LPooled<IndexMap<ArcStr, (Expr, EntryBase)>> = LPooled::take();
        let (env, scope_path, captures, visible) =
            (self.env, self.scope_path, self.captures, &self.vis.map);
        let mut read = |name: &ModPath, at: &Expr, pos: SourcePosition| {
            let key = ref_key(name);
            if vars.contains_key(key) {
                return;
            }
            let source = match redirect(name, visible) {
                Some(Redirect::Local(_)) => Some((name.clone(), EntryBase::Local)),
                Some(Redirect::Cell(c)) => {
                    Some((ModPath::from([c.as_str()]), EntryBase::Cell(c.clone())))
                }
                Some(Redirect::Snapshot(c)) => {
                    Some((ModPath::from([c.as_str()]), EntryBase::Snapshot(c.clone())))
                }
                Some(_) => None,
                None => (captures.contains(key)
                    || matches!(env.lookup_bind(scope_path, name),
                        Ok(Some((_, bind))) if !is_function(env, bind)))
                .then(|| (name.clone(), EntryBase::Source)),
            };
            if let Some((read_name, base)) = source {
                let mut read = at.clone();
                read.pos = pos;
                read.kind = ExprKind::Ref { name: read_name };
                vars.insert(ArcStr::from(key), (read, base));
            }
        };
        let imports =
            imported_reads(std::slice::from_ref(e), Resolve::new(env, scope_path));
        for x in std::iter::once(e).chain(imports.iter()) {
            captured(x, false, &mut |r| {
                let (name, pos) = match &r.kind {
                    ExprKind::Ref { name } => (name, r.pos),
                    ExprKind::Connect { name, at, kind: ConnectKind::Deref, .. } => {
                        (name, at.get().unwrap_or(r.pos))
                    }
                    _ => return,
                };
                read(name, r, pos)
            });
        }
        for w in sink {
            if let Write::Connect { name, at, kind: ConnectKind::Deref } = w {
                read(name, e, at.get().unwrap_or(e.pos))
            }
        }
        let n = self.snapshots;
        self.snapshots += 1;
        let id = self.id;
        let mut entries: LPooled<Vec<(ArcStr, Redirect)>> = LPooled::take();
        let mut reads: LPooled<Vec<(ArcStr, Expr)>> = LPooled::take();
        for (i, (k, (read, base))) in vars.drain(..).enumerate() {
            let c = written_cell(&format_compact!("{ENTRY_SNAPSHOT}{id}_{n}_{i}"), &k);
            entries.push((k, Redirect::Entry(c.clone(), base)));
            reads.push((c, read));
        }
        Snapshot { entries, reads, n, pos: e.pos }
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
                | ExprKind::Connect { name, kind: ConnectKind::Deref, .. } = &x.kind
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
        writes: impl FnOnce(&str, &Names) -> LPooled<Vec<Expr>>,
    ) -> usize {
        let k = self.steps.len();
        let name = ArcStr::from(format_compact!("{STEP_VALUE}{}_{k}", self.id).as_str());
        let mut items: SmallVec<[Expr; 4]> = SmallVec::new();
        // an until's condition is a boolean
        let typ = until.then(|| Type::Primitive(Typ::Bool.into()));
        items.push(let_bind(value.pos, &name, typ, value));
        items.extend(writes(&name, &self.vis.map).drain(..));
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
    fn lower_scoped(&mut self, stmts: &[&Expr], sink: &Sink) -> Result<Tails> {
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
            return self.lower_stmts(stmts, sink);
        }
        let parent = self.scope;
        self.scope = self.scopes.len() as u32;
        self.scopes.push(parent);
        let res = self.lower_stmts(stmts, sink);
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
    fn lower_stmts(&mut self, stmts: &[&Expr], sink: &Sink) -> Result<Tails> {
        let prev_rew = self.enter_rew_scope();
        self.vis.push_frame();
        let res = (|| -> Result<Tails> {
            let mut tails = Tails::new();
            let none = Sink::new();
            for (i, stmt) in stmts.iter().enumerate() {
                let first = self.steps.len();
                let sink = if i + 1 == stmts.len() { sink } else { &none };
                let next = ensure_sufficient(|| self.lower_stmt(stmt, sink))?;
                self.patch(&tails, first);
                tails = next;
                self.vis.shadow(stmt);
                if let ExprKind::Bind(b) = &stmt.kind {
                    b.pattern.with_names(&mut |n| {
                        self.vis.insert_if_absent(n.clone(), Redirect::Local(n.clone()));
                    });
                }
                self.rew.add_step_binding(&self.rew_scope, stmt);
            }
            Ok(tails)
        })();
        self.vis.pop_frame();
        self.rew_scope = prev_rew;
        res
    }

    fn lower_stmt(&mut self, stmt: &Expr, sink: &Sink) -> Result<Tails> {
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
            let snap = self.snapshot(&cond, &[]);
            let pc = self.issue.pc;
            let rewritten = self.with_snapshot(&snap.entries, |m| {
                m.rew.rewrite_at(&m.rew_scope, &cond, Rewrite::Bindings)
            });
            let value = guard(entry_fire(rewritten, pc));
            let k = self.step(true, value, |_, _| LPooled::take());
            self.enter(k, snap);
            return Ok(Tails::from_iter([k]));
        }
        if let ExprKind::Bind(b) = &stmt.kind {
            if b.kind.is_rec() {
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
                    Write::Let {
                        kind: b.kind,
                        pattern: b.pattern.clone(),
                        typ: b.typ.clone(),
                    },
                ),
                ExprKind::Connect { name, at, kind, .. } => sink.insert(
                    0,
                    Write::Connect { name: name.clone(), at: *at, kind: *kind },
                ),
                _ => (),
            }
            return self.lower_try(spec, t, &sink);
        }
        if is_declaration(stmt) {
            return Err(declaration_refused(stmt));
        }
        let (k, snap) = match &stmt.kind {
            ExprKind::Bind(b) => {
                let value = decorated(&b.value, &stmt.dec);
                let snap = self.snapshot(&value, sink);
                let result = self.result;
                let pc = self.issue.pc;
                let k = self.with_snapshot(&snap.entries, |m| -> Result<usize> {
                    match m.bound_lambda(b, &value) {
                        Some((name, bind)) => {
                            m.vis.push_frame();
                            m.vis.shadow(stmt);
                            let val_expr = guard(entry_fire(r#ref(pos, &name), pc));
                            let k = m.step(false, val_expr, |v, vis| {
                                writes(sink, result, pos, v, vis)
                            });
                            m.vis.pop_frame();
                            m.steps[k].items.insert(0, bind);
                            Ok(k)
                        }
                        None => {
                            let val_expr = m.stmt_value(&value)?;
                            m.vis.push_frame();
                            m.vis.shadow(stmt);
                            let k = m.step(false, val_expr, |v, vis| {
                                let mut out = writes(sink, result, pos, v, vis);
                                out.insert(
                                    0,
                                    let_pat(
                                        pos,
                                        b.kind,
                                        b.pattern.clone(),
                                        b.typ.clone(),
                                        r#ref(pos, v),
                                    ),
                                );
                                out
                            });
                            m.vis.pop_frame();
                            Ok(k)
                        }
                    }
                })?;
                (k, snap)
            }
            ExprKind::Connect { name, at, value, kind } => {
                let value = decorated(value, &stmt.dec);
                let snap = self.snapshot(stmt, sink);
                let result = self.result;
                let k = self.with_snapshot(&snap.entries, |m| -> Result<usize> {
                    let value = m.stmt_value(&value)?;
                    let target = rewrite_target(
                        name,
                        at.get().unwrap_or(pos),
                        kind.is_deref(),
                        &m.vis.map,
                    );
                    Ok(m.step(false, value, |v, vis| {
                        let mut out = writes(sink, result, pos, v, vis);
                        out.insert(
                            0,
                            connect_path(pos, target, *at, *kind, r#ref(pos, v)),
                        );
                        out
                    }))
                })?;
                (k, snap)
            }
            _ => {
                let snap = self.snapshot(stmt, sink);
                let result = self.result;
                let k = self.with_snapshot(&snap.entries, |m| -> Result<usize> {
                    let value = m.stmt_value(stmt)?;
                    Ok(m.step(false, value, |v, vis| writes(sink, result, pos, v, vis)))
                })?;
                (k, snap)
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
    fn lower_try(&mut self, spec: &Expr, t: &TryWithExpr, sink: &Sink) -> Result<Tails> {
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
        self.decls.push(machine_state(let_bind(
            t.bind.pos_or(pos),
            &e_cell,
            t.constraint.clone(),
            never(pos),
        )));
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
            self.decls.push(let_mut_bind(pos, &cell, typ.clone(), never(pos)));
            (cell, typ)
        });
        let mut branch = Sink::new();
        match &join {
            Some((c, typ)) => branch.push(Write::Join(c.clone(), typ.clone())),
            None if direct => branch.extend(sink.iter().cloned()),
            None => (),
        }
        let mark = self.steps.len();
        let mut tails = self.lower_scoped(&body, &branch)?;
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
        note_lowered(&e_cell, &t.bind, None, Some((t.bind.pos_or(spec.pos), &spec.ori)));
        let prev_rew = self.enter_rew_scope();
        self.rew.add_cell(&self.rew_scope, &t.bind.name, e_cell.clone());
        self.vis.push_frame();
        self.vis.insert(t.bind.name.clone(), Redirect::Cell(e_cell));
        let handler_tails = self.lower_scoped(&handler, &branch);
        self.vis.pop_frame();
        self.rew_scope = prev_rew;
        tails.extend(handler_tails?);
        match join {
            None => Ok(tails),
            Some((cell, _)) => {
                let value = guard(entry_fire(r#ref(pos, &cell), self.issue.pc));
                let snap = self.snapshot(&value, sink);
                let result = self.result;
                self.vis.push_frame();
                for (k, r) in snap.entries.iter() {
                    self.vis.insert(k.clone(), r.clone());
                }
                let j =
                    self.step(false, value, |v, vis| writes(sink, result, pos, v, vis));
                self.vis.pop_frame();
                self.enter(j, snap);
                self.patch(&tails, j);
                Ok(Tails::from_iter([j]))
            }
        }
    }

    /// A `let` of one name to a lambda literal: the name and its binding
    /// to the lambda itself, so calls through it resolve statically.
    fn bound_lambda(&mut self, b: &BindExpr, value: &Expr) -> Option<(ArcStr, Expr)> {
        let name = b.pattern.single_bind()?;
        if !direct_lambda(value) {
            return None;
        }
        let lambda =
            self.rew.rewrite_at(&self.rew_scope, value, Rewrite::Issue(self.issue));
        let bind = let_pat(value.pos, b.kind, b.pattern.clone(), b.typ.clone(), lambda);
        Some((name.clone(), bind))
    }

    /// A statement's value. A block in statement position, or as a
    /// let's or a connect's right-hand side, is lowered as a block;
    /// anything else is issued.
    fn stmt_value(&mut self, e: &Expr) -> Result<Expr> {
        ensure_sufficient(|| {
            let mut cur = e;
            let mut has_attrs = cur.dec.as_ref().is_some_and(|d| !d.attrs.is_empty());
            while let ExprKind::ExplicitParens(inner) = &cur.kind {
                cur = inner;
                has_attrs |= cur.dec.as_ref().is_some_and(|d| !d.attrs.is_empty());
            }
            match &cur.kind {
                ExprKind::Block { exprs } => self.lower_block(e, has_attrs, exprs),
                _ => Ok(self.rew.issue_expr_at(&self.rew_scope, e, self.issue)),
            }
        })
    }

    /// A `{ … }` statement: every statement issued at entry, lets local to
    /// the block, connects clocked to the entry, and the value the last
    /// statement's once every statement has produced.
    fn lower_block(
        &mut self,
        spec: &Expr,
        has_attrs: bool,
        exprs: &[Expr],
    ) -> Result<Expr> {
        if has_attrs {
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
        let prev_rew = self.enter_rew_scope();
        self.vis.push_frame();
        let res = (|| -> Result<Expr> {
            let mut body: LPooled<Vec<Expr>> = LPooled::take();
            let mut vals: LPooled<Vec<Expr>> = LPooled::take();
            for (i, s) in exprs.iter().enumerate() {
                if try_of(s).is_some() {
                    return Err(anyhow!(
                        "try is a seq statement; write it at the seq level"
                    )
                    .at(s));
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
                    ExprKind::Bind(b) if b.kind.is_rec() => {
                        let Some(name) = b.pattern.single_bind() else {
                            return Err(
                                anyhow!("can't use rec on a complex pattern").at(s)
                            );
                        };
                        self.vis.shadow(s);
                        self.rew.add_block_binding(&self.rew_scope, s);
                        let value = self.rew.rewrite_at(
                            &self.rew_scope,
                            &b.value,
                            Rewrite::Bindings,
                        );
                        let mut bind = ExprKind::Bind(Arc::new(BindExpr {
                            kind: BindKind::Rec,
                            pattern: b.pattern.clone(),
                            typ: b.typ.clone(),
                            value,
                        }))
                        .to_expr(s.pos);
                        bind.dec = s.dec.clone();
                        body.push(bind);
                        let bound = self.rew.issue_expr_at(
                            &self.rew_scope,
                            &r#ref(s.pos, name),
                            self.issue,
                        );
                        body.push(let_bind(s.pos, &v, None, bound));
                    }
                    ExprKind::Bind(b) => {
                        let value = decorated(&b.value, &s.dec);
                        match self.bound_lambda(b, &value) {
                            Some((name, bind)) => {
                                body.push(bind);
                                let value =
                                    guard(entry_fire(r#ref(s.pos, &name), self.issue.pc));
                                body.push(let_bind(s.pos, &v, None, value));
                            }
                            None => {
                                let value = self.stmt_value(&value)?;
                                body.push(let_bind(s.pos, &v, None, value));
                                body.push(let_pat(
                                    s.pos,
                                    b.kind,
                                    b.pattern.clone(),
                                    b.typ.clone(),
                                    r#ref(s.pos, &v),
                                ));
                            }
                        }
                        self.vis.shadow(s);
                        self.rew.add_block_binding(&self.rew_scope, s);
                    }
                    ExprKind::Connect { name, at, value, kind } => {
                        let value = self.stmt_value(&decorated(value, &s.dec))?;
                        body.push(let_bind(s.pos, &v, None, value));
                        body.push(connect_path(
                            s.pos,
                            rewrite_target(
                                name,
                                at.get().unwrap_or(s.pos),
                                kind.is_deref(),
                                &self.vis.map,
                            ),
                            *at,
                            *kind,
                            // the value's first fire after entry: an answer, or the
                            // level as it stands at entry
                            apply_core(s.pos, "once", [(None, r#ref(s.pos, &v))]),
                        ));
                    }
                    _ if is_declaration(s) => {
                        body.push(self.rew.rewrite_at(
                            &self.rew_scope,
                            s,
                            Rewrite::Bindings,
                        ));
                        self.vis.shadow(s);
                        self.rew.add_block_binding(&self.rew_scope, s);
                        continue;
                    }
                    _ => body.push(let_bind(s.pos, &v, None, self.stmt_value(s)?)),
                }
                vals.push(r#ref(s.pos, &v));
            }
            let value = match vals.len() {
                0 => return Err(declaration_refused(spec)),
                1 => vals.pop().unwrap(),
                n => ExprKind::TupleRef {
                    source: Arc::new(
                        ExprKind::Tuple { args: Arc::from_iter(vals.drain(..)) }
                            .to_expr(pos),
                    ),
                    field: n - 1,
                }
                .to_expr(pos),
            };
            body.push(value);
            Ok(block(pos, body.drain(..)))
        })();
        self.vis.pop_frame();
        self.rew_scope = prev_rew;
        res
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
            Write::Let { kind, pattern, typ } => {
                let_pat(pos, *kind, pattern.clone(), typ.clone(), r#ref(pos, v))
            }
            Write::Connect { name, at, kind } => connect_path(
                pos,
                rewrite_target(name, at.get().unwrap_or(pos), kind.is_deref(), visible),
                *at,
                *kind,
                r#ref(pos, v),
            ),
            Write::Join(cell, _) => connect(pos, cell, r#ref(pos, v)),
            Write::Result => connect(pos, result, r#ref(pos, v)),
        })
    }
    out
}
