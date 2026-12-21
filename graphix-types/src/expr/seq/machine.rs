use super::{
    CAUGHT, ENTRY_INPUT, ENTRY_SNAPSHOT, HANDLED, IDLE, PC, Parts, RUN_EVENT,
    STATEMENT_VALUE, STEP_VALUE, TRIGGER, apply_core, apply_filter, block, boolean,
    captured, connect, connect_path, declaration_refused, decorated, entry_fire,
    entry_snapshot, guard, idle_of, inline_lambda, integer, is_declaration, is_function,
    lambda_sampling, let_bind, let_mut_bind, let_pat, never, note_lowered, pat_lit,
    place_root, reads_name, r#ref, ref_key, refuse_in_seq, refuse_rec,
    rewrite::{
        Issue, LocalScope, Names, Redirect, Resolve, Rewrite, fn_names, issue_expr,
        redirect, rewrite, rewrite_target, rewrite_with, scope,
    },
    sample, select, simple_name, strip_live, written_cell,
};
use crate::{
    SourcePosition,
    env::Env,
    expr::{
        At, Attr, BindExpr, CatchExpr, CatchRole, Decorations, Expr, ExprKind,
        LambdaBody, ModPath, Name, SeqMachineExpr, SeqStep, SeqTrigger, StructurePattern,
        TryWithExpr, WrittenAt,
    },
    stack::ensure_sufficient,
    typ::{Mutability, Type},
};
use ahash::AHashSet;
use anyhow::{Result, anyhow};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use indexmap::IndexMap;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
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

// CR claude for claude: [bug/high] `&mut live(n)` writes an immutable
// `seq let n`: the `ByRef(Mut, ..)` arm finds the root with `place_root`,
// which does not look through `live(..)` or parentheses around it, and the
// lowered trigger cell is itself `let mut`, so `check_mutable_write` passes
// too. `&mut (live(n))`, `&mut live(n).a` and a destructured `seq let (a, b)`
// get through the same way; `&mut n` is refused. Peel `Live` and
// `ExplicitParens` before `place_root`, or carry the declared mutability on
// the lowered cell so `check_mutable_write` decides and this walk can go.
// probe: design/review-2026-12-21/repro/rev1221-01.gx, `--check` accepts it
// and both engines print v=5. (rev1221-01)
// 2026-12-21 gemini: Gemini review found two more bugs in
// refuse_immutable_writes: (1) ExprKind::Module returns Ok(()), while
// refuse_in_seq exempts lambdas and rewrite_with_inner rewrites
// ModuleKind::Dynamic.source, so both x <- 42 and &mut x inside a dynamic
// module source in a lambda mutate an immutable seq let x (probe:
// design/review-2026-12-21/repro/rev1221-01-dynmod.gx, prints 42); (2)
// walk_stmts ignores block-wide use shadowing (e.g. use self::a as x; x <- ...
// inside a lambda in seq let x) and falsely refuses valid writes to a
// same-module let mut binding (probe:
// design/review-2026-12-21/repro/rev1221-01-use-shadow.gx), and walks b.value
// before shadowing b.pattern on let rec so self-writes are misattributed to seq
// let mut. Reusing ScopeWalk (plus peeling Live/ExplicitParens) or enforcing
// immutability on the lowered cell fixes all three.
/// Refuse direct `<-` writes or `&mut` references targeting any non-`mut`
/// `seq let` trigger binding in `stmts`, respecting lexical shadowing.
fn refuse_immutable_writes(stmts: &[Expr], immut: &AHashSet<ArcStr>) -> Result<()> {
    fn walk_stmts(
        stmts: &[Expr],
        immut: &AHashSet<ArcStr>,
        shadowed: &mut AHashSet<ArcStr>,
    ) -> Result<()> {
        for s in stmts {
            walk_expr(s, immut, shadowed)?;
            if let ExprKind::Bind(b) = &s.kind {
                b.pattern.with_names(&mut |n| {
                    shadowed.insert(n.clone());
                });
            }
        }
        Ok(())
    }
    fn walk_expr(
        e: &Expr,
        immut: &AHashSet<ArcStr>,
        shadowed: &AHashSet<ArcStr>,
    ) -> Result<()> {
        ensure_sufficient(|| match &e.kind {
            ExprKind::Connect { name, deref: false, value, .. } => {
                walk_expr(value, immut, shadowed)?;
                if let Some(n) = simple_name(name)
                    && immut.contains(n)
                    && !shadowed.contains(n)
                {
                    return Err(anyhow!(
                        "cannot write `{n}`: it is not declared mutable; write \
                         `seq let mut ...`"
                    )
                    .at(e));
                }
                Ok(())
            }
            ExprKind::ByRef(Mutability::Mut, inner) => {
                if let Some(root) = place_root(inner)
                    && let Some(n) = simple_name(root)
                    && immut.contains(n)
                    && !shadowed.contains(n)
                {
                    return Err(anyhow!(
                        "cannot take a writable reference (&mut) to `{n}`: it is not \
                         declared mutable; write `seq let mut ...`"
                    )
                    .at(e));
                }
                walk_expr(inner, immut, shadowed)
            }
            ExprKind::Block { exprs } => {
                let mut inner = shadowed.clone();
                walk_stmts(exprs, immut, &mut inner)
            }
            ExprKind::Lambda(l) => {
                for a in l.args.iter() {
                    if let crate::expr::ArgKind::Defaulted(d) = &a.kind {
                        walk_expr(d, immut, shadowed)?;
                    }
                }
                if let LambdaBody::Expr(body) = &l.body {
                    let mut inner = shadowed.clone();
                    for a in l.args.iter() {
                        a.pattern.with_names(&mut |n| {
                            inner.insert(n.clone());
                        });
                    }
                    walk_expr(body, immut, &mut inner)?;
                }
                Ok(())
            }
            ExprKind::Select(s) => {
                walk_expr(&s.arg, immut, shadowed)?;
                for (p, arm) in s.arms.iter() {
                    let mut inner = shadowed.clone();
                    p.structure_predicate.with_names(&mut |n| {
                        inner.insert(n.clone());
                    });
                    if let Some(g) = &p.guard {
                        walk_expr(g, immut, &inner)?;
                    }
                    walk_expr(arm, immut, &inner)?;
                }
                Ok(())
            }
            ExprKind::Catch(c) => {
                let mut inner = shadowed.clone();
                inner.insert(c.bind.name.clone());
                walk_expr(&c.handler, immut, &inner)
            }
            ExprKind::TryWith(t) => {
                let mut b_sh = shadowed.clone();
                walk_stmts(&t.body, immut, &mut b_sh)?;
                let mut h_sh = shadowed.clone();
                h_sh.insert(t.bind.name.clone());
                walk_stmts(&t.handler, immut, &mut h_sh)
            }
            ExprKind::Seq(s) => {
                let mut inner = shadowed.clone();
                if let Some(trig) = &s.trigger {
                    walk_expr(trig.expr(), immut, shadowed)?;
                    if let SeqTrigger::Bind(b) = trig {
                        b.pattern.with_names(&mut |n| {
                            inner.insert(n.clone());
                        });
                    }
                }
                if let Some(a) = &s.abort {
                    walk_expr(a, immut, &inner)?;
                }
                if let crate::expr::SeqKind::Queued { flush: Some(fl) } = &s.kind {
                    walk_expr(fl, immut, &inner)?;
                }
                walk_stmts(&s.body, immut, &mut inner)
            }
            ExprKind::Module { .. } => Ok(()),
            _ => {
                let mut err = None;
                e.for_each_child(&mut |c| {
                    if err.is_none() {
                        if let Err(e) = walk_expr(c, immut, shadowed) {
                            err = Some(e);
                        }
                    }
                });
                match err {
                    Some(e) => Err(e),
                    None => Ok(()),
                }
            }
        })
    }
    let mut shadowed = AHashSet::default();
    walk_stmts(stmts, immut, &mut shadowed)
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
            if !b.mutable {
                let mut immut = AHashSet::default();
                b.pattern.with_names(&mut |n| {
                    immut.insert(n.clone());
                });
                if !immut.is_empty() {
                    if let Some(a) = seq.abort {
                        refuse_immutable_writes(std::slice::from_ref(a), &immut)?;
                    }
                    if let Some(fl) = seq.flush {
                        refuse_immutable_writes(std::slice::from_ref(fl), &immut)?;
                    }
                    refuse_immutable_writes(body, &immut)?;
                }
            }
            let vpos = b.value.pos;
            let single = matches!(b.pattern, StructurePattern::Bind(_));
            let mut body: LPooled<Vec<Expr>> = LPooled::take();
            if !single {
                body.push(let_pat(
                    pos,
                    false,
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
                decls.push(let_pat(
                    vpos,
                    true,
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
        mutable: bool,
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
                    Write::Let {
                        mutable: b.mutable,
                        pattern: b.pattern.clone(),
                        typ: b.typ.clone(),
                    },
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
                                    b.mutable,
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
        let bind =
            let_pat(value.pos, b.mutable, b.pattern.clone(), b.typ.clone(), lambda);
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
                        mutable: false,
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
                                b.mutable,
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
            Write::Let { mutable, pattern, typ } => {
                let_pat(pos, *mutable, pattern.clone(), typ.clone(), r#ref(pos, v))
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
