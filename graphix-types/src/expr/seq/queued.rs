use super::{
    CAPTURE, Parts, apply_core, block, boolean, captured, connect, is_function, let_bind,
    let_mut_bind, let_pat,
    machine::{Queue, desugar_plain},
    machine_state, mentions_name, never, place_root, reads_name, r#ref, ref_key,
    refuse_in_seq, refuse_rec,
    rewrite::{
        Names, Redirect, Resolve, Rewrite, fn_position_args, imported_reads, rewrite,
        rewrite_stmts, walk_scoped_stmts,
    },
    sample, simple_name, trigger_aliases, written_cell,
};
use crate::{
    BindId,
    env::Env,
    expr::{
        BinOp, BindExpr, ConnectKind, Expr, ExprKind, ModPath, Mutability,
        SeqCaptureExpr, SeqExpr, SeqKind, SeqTrigger,
    },
};
use ahash::AHashSet;
use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use indexmap::IndexMap;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// `seqq let pat = e { body }` is `{ let seqbind = e; seqq seqbind { let
/// pat = seqbind; body } }`: a run destructures the request it dequeued,
/// and so does an abort or flush event. The request is never the body's
/// own name, which a body write would enqueue.
pub(super) fn desugar_let(seq: &Parts, b: &BindExpr) -> Result<Expr> {
    let pos = seq.spec.pos;
    refuse_rec(seq.spec, b)?;
    let BindExpr { kind, pattern, typ, value, .. } = b;
    let name = ArcStr::from(format_compact!("#seqbind{}", seq.spec.id.inner()).as_str());
    let destructure =
        || let_pat(pos, *kind, pattern.clone(), typ.clone(), r#ref(pos, &name));
    let mut bound: SmallVec<[ArcStr; 4]> = SmallVec::new();
    pattern.with_names(&mut |n| bound.push(n.clone()));
    let event = |e: &Expr| {
        if bound.iter().any(|n| mentions_name(std::slice::from_ref(e), n)) {
            Arc::new(block(e.pos, [destructure(), e.clone()]))
        } else {
            Arc::new(e.clone())
        }
    };
    let body =
        Arc::from_iter(std::iter::once(destructure()).chain(seq.body.iter().cloned()));
    let queued = ExprKind::Seq(Arc::new(SeqExpr {
        kind: SeqKind::Queued { flush: seq.flush.map(&event) },
        trigger: Some(SeqTrigger::Expr(Arc::new(r#ref(pos, &name)))),
        abort: seq.abort.map(&event),
        body,
    }))
    .to_expr(pos);
    Ok(block(pos, [let_bind(pos, &name, typ.clone(), value.clone()), queued]))
}

pub(super) fn desugar_queued(seq: &Parts, env: &Env, scope: &ModPath) -> Result<Expr> {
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
    let res = Resolve::new(env, scope);
    let mut fn_args: LPooled<AHashSet<ArcStr>> = LPooled::take();
    // a capture the body writes or takes a reference to stays live; a run reads
    // its own request, so the trigger's variable is never live
    let mut live_ids: LPooled<AHashSet<BindId>> = LPooled::take();
    let mut lent: LPooled<IndexMap<BindId, ModPath>> = LPooled::take();
    walk_scoped_stmts(body, &[], res, |w, e| match &e.kind {
        ExprKind::Apply(a) => fn_position_args(a, w, env, scope, &mut fn_args),
        ExprKind::Connect { name, kind: ConnectKind::Direct, .. } => {
            if let Some(name) = w.outside(name)
                && let Ok(Some((_, b))) = env.lookup_bind(scope, &name)
                && Some(b.id) != trigger_id
            {
                live_ids.insert(b.id);
            }
        }
        ExprKind::ByRef(m, place) => {
            if let Some(name) = place_root(place).and_then(|n| w.outside(n))
                && let Ok(Some((_, b))) = env.lookup_bind(scope, &name)
            {
                // a lent trigger variable is the outer one, not the request
                if let Mutability::Mut = m {
                    lent.insert(b.id, name);
                }
                if Some(b.id) != trigger_id {
                    live_ids.insert(b.id);
                }
            }
        }
        _ => (),
    });
    let mut captures: LPooled<IndexMap<ArcStr, (Expr, ArcStr, BindId)>> = LPooled::take();
    let imports = imported_reads(body, res);
    for stmt in body.iter().chain(imports.iter()) {
        captured(stmt, true, &mut |e| {
            let (name, at_pos) = match &e.kind {
                ExprKind::Ref { name } => (name, e.pos),
                ExprKind::Connect { name, at, kind: ConnectKind::Deref, .. } => {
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
                    let mut expr = e.with_kind(ExprKind::Ref { name: name.clone() });
                    expr.pos = at_pos;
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
            if let ExprKind::Ref { name }
            | ExprKind::Connect { name, kind: ConnectKind::Deref, .. } = &e.kind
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
        let_mut_bind(pos, &clock, None, never(pos)),
        machine_state(let_bind(pos, &activation, None, boolean(pos, true))),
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
        prelude.push(let_mut_bind(pos, &flushed, None, never(pos)));
    }
    if flush.is_some() {
        // the requests arrived so far; read in a cycle, those before it. A
        // flush drops every one before it, queued or still waiting for a
        // capture, which reaches the queue numbered below the flush
        prelude.push(let_mut_bind(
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
            args.push(expr.with_kind(expr.kind.clone()));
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
    // CR claude for claude: [bug/low] `await(ev)` misses an event that comes while a seqq
    // in a function an earlier step calls (or in the step's text) is running, if the
    // seqq's body names `ev`. A run takes `ev` once, with its request, but this sample's
    // right side is a read of `ev` that stays among what the outer step reads until it
    // passes, so the event is lost. The same function over a
    // `seq` leaves the event to the `await`: its steps' snapshots tell the tracker when
    // they are done reading (`Bind::sampled`, `SeqMachine::refs`). The banked sample could
    // tell it the same once no request is owed. Old builds do this too. probe:
    // design/review-2026-12-26/repro/fix27-c-02-await-after-nested-seqq.gx (fix27-c-02)
    // 2026-12-28 claude: An on block in a step does it too: seq t { let a = { let o = on 1
    // { ev }; o + slow(0) }; let b = await(ev); (a, b) } loses an ev that fires while slow
    // works, though the block read ev once, at its event. TrackedFires::tell_entry now
    // lets a reader say it took what stands as it did, so the sample's right side need not
    // stay among the step's reads.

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
        lent: Arc::from_iter(lent.drain(..).map(|(_, name)| name)),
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
