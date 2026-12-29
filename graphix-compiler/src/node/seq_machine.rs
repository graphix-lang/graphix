//! The machine a seq lowers to (`design/dependency_summaries.md` §3):
//! its steps, one awake at a time. A step enters when `pc` becomes its
//! label, or, when the analysis found that it reads nothing the steps
//! before it left pending (`Step::same_cycle`), in the cycle its
//! predecessor completes. A passed step sleeps; entering one is its
//! birth for the run (`View::Step`) with [`TrackedFires`] catch-up, so
//! for sleep and wake the machine is a select whose arms are its steps.

use super::{
    compile_block_children,
    compiler::compile,
    evaluation_order, typecheck_in_order, typecheck1_statements,
    wake::{ArmMask, TrackedFires, external_refs},
};
use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Node, NodeView, Notify, Refs, Scope, TagValue,
    Update, View,
    explain::{self, Because, Explain, Note},
    expr::{Expr, ExprId, SeqCaptureExpr, SeqMachineExpr},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr},
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    prune::BoundaryRef,
    typ::Type,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt::Write,
    iter::successors,
    mem,
    sync::atomic::{AtomicBool, Ordering::Relaxed},
};
use triomphe::Arc;

#[derive(Debug)]
pub(crate) struct Step {
    label: ArcStr,
    until: bool,
    /// The statement's items: its handlers, a lambda a step's `let`
    /// names, the `let` of its value, then what completion writes.
    pub(crate) nodes: Box<[Node]>,
    catches: Box<[usize]>,
    /// The index of the value's `let` in `nodes`.
    value: usize,
    value_id: BindId,
    pub(crate) next: Option<usize>,
    /// Set by the analysis: `next` enters in the cycle this step
    /// completes, not the cycle after.
    pub(crate) same_cycle: AtomicBool,
}

impl Step {
    fn refs(&self, refs: &mut Refs) {
        for n in self.nodes.iter() {
            n.refs(refs)
        }
    }

    /// It holds an `await`. Such a step is entered the cycle after the
    /// step before it completes, never in that cycle: the fire that
    /// completed an `await` there is spent, and one entered beside it
    /// would read it live.
    pub(crate) fn awaits(&self) -> bool {
        let mut inputs = IntSet::default();
        self.nodes.iter().for_each(|n| awaited(n, &mut inputs));
        !inputs.is_empty()
    }

    /// A step whose value is the `let` at `value`, after every handler.
    fn new(
        label: ArcStr,
        until: bool,
        nodes: Box<[Node]>,
        catches: Box<[usize]>,
        value: usize,
        next: Option<usize>,
        same_cycle: bool,
    ) -> Result<Self> {
        let value_id = match nodes.get(value).map(|n| n.view()) {
            Some(NodeView::Bind(b)) => b.pattern.single_bind_id(),
            _ => None,
        };
        let Some(value_id) = value_id else { bail!("BUG: a seq step without its value") };
        if catches.iter().any(|c| *c > value) {
            bail!("BUG: a seq step's handler after its value")
        }
        Ok(Self {
            label,
            until,
            nodes,
            catches,
            value,
            value_id,
            next,
            same_cycle: AtomicBool::new(same_cycle),
        })
    }
}

#[derive(Debug)]
pub struct SeqMachine {
    spec: Arc<Expr>,
    /// The seq's id, which its `seqq` captures name.
    pub(crate) id: ExprId,
    pub(crate) pc: Node,
    pub(crate) pc_id: BindId,
    pub(crate) steps: Box<[Step]>,
    /// The outer variables a `seqq` body lends by `&mut`.
    pub(crate) lent: Box<[BindId]>,
    /// The awake step. A sleeping machine is reset.
    current: Option<usize>,
    /// A run is under way: a step has been entered since `pc` last was
    /// idle.
    running: bool,
    /// The step the run is at, and past the last one after a run. None
    /// before the first run since it slept.
    at: Option<usize>,
    /// `at` as of the last cycle: a tracker around the machine is told a
    /// cycle late, the steps passed in this one having read its fires.
    told: Option<usize>,
    /// True after `SeqMachine::sleep` until the next `SeqMachine::update`.
    /// While asleep (or before `tracked` exists), `SeqMachine::refs` under
    /// `external_refs()` walks every step.
    asleep: bool,
    /// Built on the first update, when the steps are materialized.
    tracked: Option<Tracking>,
    /// `--expand`: the analysis prints the plan it decides.
    pub(crate) expand: bool,
}

#[derive(Debug)]
struct Tracking {
    fires: TrackedFires,
    /// The inputs the steps' own `let`s bind.
    lets: IntSet<BindId>,
    /// The inputs an `await` reads: a run is owed their fires from the
    /// cycle it was started in on, and none from before.
    awaited: IntSet<BindId>,
}

// XCR claude for claude: [bug/medium] One event completes two awaits where the second is
// in a nested seq: `let a = await(ev); let b = seq { let c = await(ev); c }`, or `let b
// = next(0)` over a helper that awaits, gives `(100, 100)` for one fire, where two
// awaits in a row give `(100, 200)`. seq.md says two awaits in a row take two events.
// This stops at a nested machine and never enters a callee, so the step is not known to
// await and starts in the same cycle, reading the fire live. Older than 4429f6c87. The
// drop at a run's start in (rev1229-20) would fix it too. probe:
// design/review-2026-12-26/repro/rev1229-22-await-twice-nested.gx (rev1229-22)
// 2026-12-29 gemini: Fixed by TrackedFires::drop_read on SeqMachine run start (with
// CatchUpKind::History carrying outer last_read across ordinary cycles) and suppressing
// stale catch-up injection for already-awake consumers in TrackedFires::deliver. Pinned
// by lang::seq_await::rev1229_22_nested_and_called_await_take_two_events.
/// What the `await`s under `n` read.
fn awaited(n: &Node, out: &mut IntSet<BindId>) {
    crate::stack::ensure_sufficient(|| match n.view() {
        NodeView::CallSite(c) if c.is_await() => {
            let mut refs = Refs::default();
            c.arg_nodes().for_each(|a| a.refs(&mut refs));
            refs.with_refs(|id| {
                out.insert(id);
            })
        }
        NodeView::SeqMachine(_) | NodeView::Lambda(_) => (),
        _ => n.for_each_child(&mut |c| awaited(c, out)),
    })
}

fn pc_id(pc: &Node) -> Result<BindId> {
    match pc.view() {
        NodeView::Ref(r) => Ok(r.id),
        _ => bail!("BUG: a seq machine's pc is not a variable"),
    }
}

impl SeqMachine {
    fn with(
        spec: Arc<Expr>,
        id: ExprId,
        pc: Node,
        pc_id: BindId,
        steps: Box<[Step]>,
        lent: Box<[BindId]>,
        expand: bool,
    ) -> Node {
        Node::new(Self {
            spec,
            id,
            pc,
            pc_id,
            steps,
            lent,
            current: None,
            running: false,
            at: None,
            told: None,
            asleep: false,
            tracked: None,
            expand,
        })
    }

    fn update_serial(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let Self {
            spec: _,
            id: _,
            pc,
            pc_id,
            steps,
            lent: _,
            current,
            running,
            at,
            told,
            asleep,
            tracked,
            expand: _,
        } = self;
        if tracked.is_none() || mem::replace(asleep, false) {
            ctx.event.learned = true;
        }
        if *told != *at {
            *told = *at;
            ctx.event.learned = true;
        }
        let Tracking { fires: tracked, lets, awaited: awaits } = tracked
            .get_or_insert_with(|| {
                let mut fires = TrackedFires::new(ctx.rt.cycle(), steps.len(), |i, r| {
                    steps[i].refs(r)
                });
                let (mut lets, mut awaits) = (IntSet::default(), IntSet::default());
                let mut await_consumers = ArmMask::new(steps.len());
                let mut step_awaits: LPooled<IntSet<BindId>> = LPooled::take();
                for (i, s) in steps.iter().enumerate() {
                    step_awaits.clear();
                    for n in s.nodes.iter() {
                        if let NodeView::Bind(b) = n.view() {
                            b.pattern.ids(&mut |id| {
                                lets.insert(id);
                            });
                        }
                        awaited(n, &mut step_awaits);
                    }
                    if !step_awaits.is_empty() {
                        await_consumers.set(i);
                        awaits.extend(step_awaits.drain());
                    }
                }
                if !awaits.is_empty() {
                    fires.set_awaited(awaits.clone(), await_consumers);
                }
                Tracking { fires, lets, awaited: awaits }
            });
        let label = pc.update(ctx);
        let label = label.is_fired().then(|| label.value_cloned());
        let target = match label {
            Some(Value::I64(crate::expr::seq::IDLE)) => Some(None),
            Some(Value::I64(k)) => {
                usize::try_from(k).ok().filter(|k| *k < steps.len()).map(Some)
            }
            _ => None,
        };
        let mut entered = false;
        match target {
            Some(None) => {
                if mem::take(running) {
                    *at = Some(steps.len())
                }
            }
            // a run starts a cycle after the trigger that started it
            Some(Some(_)) if !mem::replace(running, true) => {
                tracked.forget_before(ctx, awaits, ctx.rt.last_program_cycle());
                tracked.drop_read(ctx);
            }
            _ => (),
        }
        match target {
            Some(None) => {
                if let Some(j) = current.take() {
                    deselect(ctx, tracked, j, &mut steps[j]);
                }
            }
            Some(Some(k)) if *current == Some(k) => (),
            Some(Some(k)) => {
                if let Some(j) = current.replace(k) {
                    deselect(ctx, tracked, j, &mut steps[j]);
                }
                entered = true;
                *at = Some(k);
            }
            None => (),
        }
        if *told != *at {
            *told = *at;
            ctx.event.learned = true;
        }
        let mut evaluated: SmallVec<[usize; 4]> = SmallVec::new();
        let mut handoff_pc: Option<Value> = None;
        while let Some(k) = *current {
            evaluated.push(k);
            if !evaluate(ctx, tracked, k, &mut steps[k], entered) {
                break;
            }
            deselect(ctx, tracked, k, &mut steps[k]);
            *current = None;
            *at = Some(steps[k].next.unwrap_or(steps.len()));
            let Some(n) = steps[k].next else {
                ctx.rt.set_var(*pc_id, Value::I64(crate::expr::seq::IDLE));
                break;
            };
            let at = Value::I64(n as i64);
            if !steps[k].same_cycle.load(Relaxed) {
                ctx.rt.set_var(*pc_id, at);
                break;
            }
            // The next step runs under `View::Step`, where no `Prune` skips,
            // so write `pc` directly and notify external readers once after
            // the loop.
            let tv = TagValue::fired(at.clone());
            ctx.rt.store_put(
                *pc_id,
                Some((tv.clone(), crate::branch::Stamp::at(ctx.rt.cycle()))),
            );
            ctx.event.variables.insert(*pc_id, tv);
            handoff_pc = Some(at);
            *current = Some(n);
            entered = true;
            ctx.event.learned = true;
        }
        if let Some(at) = handoff_pc {
            let took = ctx.boundary.clone();
            ctx.deliver_took(*pc_id, TagValue::fired(at), Notify::Roots, took.as_ref());
        }
        tracked.observe_except(ctx, &evaluated, Some(&*lets));
        tracked.observe_late(ctx, |i, b| {
            !evaluated.contains(&i)
                && steps[i].nodes.iter().any(|n| {
                    BoundaryRef::held_by(n.as_prune().map(|p| p.boundary_ref()), b)
                })
        });
        TagValue::phantom_ref()
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        m: &SeqMachineExpr,
    ) -> Result<Node> {
        let pc = compile(ctx, flags, (*m.pc).clone(), scope, top_id)?;
        let pc_id = pc_id(&pc)?;
        let scope = scope.with_steps();
        let mut scopes: SmallVec<[Scope; 2]> = SmallVec::new();
        for (i, parent) in m.scopes.iter().enumerate() {
            let s = match i {
                0 => scope.clone(),
                _ => scopes[*parent as usize].append_place("seq", &spec, Some(i)),
            };
            scopes.push(s);
        }
        // resolved before the steps, whose `let`s bind in scope 0 and hide outer names
        let lent = m
            .lent
            .iter()
            .map(|name| match ctx.env.lookup_bind(&scope.lexical, name)? {
                Some((_, bind)) => Ok(bind.id),
                None => bail!("BUG: a seq lends the unknown variable {name}"),
            })
            .collect::<Result<Box<[_]>>>()?;
        let steps = Self::compile_steps(ctx, flags, top_id, m, &scopes)?;
        Ok(Self::with(
            spec,
            m.id,
            pc,
            pc_id,
            steps.into_boxed_slice(),
            lent,
            flags.contains(CFlag::ExpandSeq),
        ))
    }

    fn compile_steps(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        top_id: ExprId,
        m: &SeqMachineExpr,
        scopes: &[Scope],
    ) -> Result<Vec<Step>> {
        let mut steps = Vec::with_capacity(m.steps.len());
        for s in m.steps.iter() {
            let scope = &scopes[s.scope as usize];
            let (nodes, catches) = compile_block_children(
                ctx,
                flags | CFlag::SeqStep,
                scope,
                top_id,
                false,
                s.items.iter(),
            )?;
            let next = s.next.map(|n| n as usize);
            // the value's let, by the name the lowering gave it
            let value = s.items.iter().position(|e| match &e.kind {
                crate::expr::ExprKind::Bind(b) => {
                    b.pattern.single_bind().is_some_and(|n| *n == s.value)
                }
                _ => false,
            });
            let Some(value) = value else { bail!("BUG: a seq step without its value") };
            let step =
                Step::new(s.label.clone(), s.until, nodes, catches, value, next, false)?;
            steps.push(step);
        }
        Ok(steps)
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let id = ExprId::decode(buf)?;
        let pc = decode_node(ctx, buf)?;
        let pc_id = pc_id(&pc).map_err(|_| PackError::InvalidFormat)?;
        let n = crate::image::decode_count(buf, 4)?;
        let mut steps = Vec::with_capacity(n.min(crate::image::PREALLOC_CAP));
        for _ in 0..n {
            let label = ArcStr::decode(buf)?;
            let until = bool::decode(buf)?;
            let nodes = decode_nodes(ctx, buf)?.into_boxed_slice();
            let catches = super::decode_catches(buf, nodes.len())?;
            let value = usize::try_from(u64::decode(buf)?)
                .map_err(|_| PackError::InvalidFormat)?;
            let next = Option::<u64>::decode(buf)?
                .map(|n| usize::try_from(n).map_err(|_| PackError::InvalidFormat))
                .transpose()?;
            let same_cycle = bool::decode(buf)?;
            let step = Step::new(label, until, nodes, catches, value, next, same_cycle)
                .map_err(|_| PackError::InvalidFormat)?;
            steps.push(step);
        }
        let n = crate::image::decode_count(buf, 1)?;
        let mut lent = Vec::with_capacity(n.min(crate::image::PREALLOC_CAP));
        for _ in 0..n {
            lent.push(BindId::decode(buf)?);
        }
        for s in &steps {
            if let Some(next) = s.next
                && next >= steps.len()
            {
                return Err(PackError::InvalidFormat);
            }
        }
        let mut state: LPooled<Vec<u8>> = LPooled::take();
        state.resize(steps.len(), 0);
        let mut path: LPooled<Vec<usize>> = LPooled::take();
        for start in 0..steps.len() {
            if state[start] != 0 {
                continue;
            }
            let mut cur = Some(start);
            while let Some(k) = cur {
                match state[k] {
                    0 => {
                        state[k] = 1;
                        path.push(k);
                        let s = &steps[k];
                        cur = s.same_cycle.load(Relaxed).then_some(s.next).flatten();
                    }
                    1 => return Err(PackError::InvalidFormat),
                    _ => break,
                }
            }
            for k in path.drain(..) {
                state[k] = 2;
            }
        }
        let steps = steps.into_boxed_slice();
        Ok(Self::with(spec, id, pc, pc_id, steps, lent.into_boxed_slice(), false))
    }
}

impl SeqMachine {
    /// Each step's boundary: `S0 -> S1 same`, `S1 -> S2 next`, `S2 -> end`.
    pub(crate) fn plan(&self) -> LPooled<String> {
        let mut out: LPooled<String> = LPooled::take();
        for (k, s) in self.steps.iter().enumerate() {
            if k > 0 {
                out.push_str(", ");
            }
            let _ = match s.next {
                None => write!(out, "{} -> end", s.label),
                Some(n) => {
                    let when = if s.same_cycle.load(Relaxed) { "same" } else { "next" };
                    write!(out, "{} -> {} {when}", s.label, self.steps[n].label)
                }
            };
        }
        out
    }
}

/// The steps a run goes through from `i` if none of them raises.
fn onward(steps: &[Step], i: usize) -> impl Iterator<Item = usize> {
    successors(steps.get(i).map(|_| i), |i| steps[*i].next).take(steps.len())
}

/// Put step `j` to sleep and re-collect what it reads, as a select
/// deselects an arm (`select.rs::deselect`).
fn deselect(
    ctx: &mut ExecCtx<'_>,
    tracked: &mut TrackedFires,
    j: usize,
    step: &mut Step,
) {
    super::deselecting_arm(true, || {
        for n in step.nodes.iter_mut() {
            n.sleep(ctx)
        }
    });
    tracked.deselect(ctx, j, true, |r| step.refs(r));
}

/// Update step `k`, under the step view when it is being `entered` (a
/// run's entry is its constants' birth), with its catch-up deliveries; its completion writes run only in the cycle
/// it completes. Whether it completed.
fn evaluate(
    ctx: &mut ExecCtx<'_>,
    tracked: &mut TrackedFires,
    k: usize,
    step: &mut Step,
    entered: bool,
) -> bool {
    let view = if entered { View::Step } else { View::Cycle };
    ctx.under(view, |ctx| {
        let was_pending = entered.then(|| {
            tracked.enter(ctx, k);
            tracked.pending_clone()
        });
        let done = tracked.evaluate(
            ctx,
            k,
            step,
            |ctx, step| {
                let mut done = false;
                for i in evaluation_order(step.nodes.len(), &step.catches) {
                    if i > step.value && !done {
                        continue;
                    }
                    step.nodes[i].update(ctx);
                    if i == step.value {
                        done =
                            ctx.event.variables.get(&step.value_id).is_some_and(|tv| {
                                tv.is_fired()
                                    && (!step.until
                                        || tv.value_cloned() == Value::Bool(true))
                            });
                    }
                }
                done
            },
            Step::refs,
        );
        if let Some(was_pending) = was_pending {
            tracked.tell_entry(ctx.event, k, &was_pending);
        }
        done
    })
}

impl SeqMachine {
    /// Why the seq has no value: the step it is at has none, or it is
    /// not running, when it waits on what the statements `around` it
    /// read, its trigger among them.
    pub(crate) fn explain<'a>(
        &'a self,
        cx: &mut Explain<'a>,
        around: impl Iterator<Item = &'a Node>,
        out: &mut Vec<Because>,
    ) {
        for s in self.steps.iter() {
            cx.lets(s.nodes.iter())
        }
        let mut parts = Vec::new();
        match self.current.and_then(|i| self.steps.get(i)) {
            Some(s) => {
                if let Some(n) = s.nodes.get(s.value) {
                    cx.explain(n, &mut parts)
                }
            }
            None => {
                let mut waits = Vec::new();
                for n in around {
                    if let NodeView::Bind(b) = n.view()
                        && b.spec.is_lowered()
                    {
                        cx.explain(&b.node, &mut waits)
                    }
                }
                let mut ids = Vec::new();
                explain::reads(&waits, &mut ids);
                parts.extend(ids.into_iter().map(Because::Reads))
            }
        }
        let note = Note::Seq { step: self.current, steps: self.steps.len() };
        out.push(Because::Of { spec: self.spec.clone(), note, parts })
    }
}

impl Update for SeqMachine {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.pc);
        self.steps.iter().flat_map(|s| s.nodes.iter()).for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.pc);
        self.steps.iter_mut().flat_map(|s| s.nodes.iter_mut()).for_each(f)
    }

    /// The awake step and the tracker exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.current.is_some() || self.tracked.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::SeqMachine, buf);
        self.spec.encode(buf)?;
        self.id.encode(buf)?;
        self.pc.image_encode(buf)?;
        encode_varint(self.steps.len() as u64, buf);
        for s in self.steps.iter() {
            s.label.encode(buf)?;
            s.until.encode(buf)?;
            encode_nodes(&s.nodes, buf)?;
            image::slice_encode(&s.catches, buf)?;
            (s.value as u64).encode(buf)?;
            s.next.map(|n| n as u64).encode(buf)?;
            s.same_cycle.load(Relaxed).encode(buf)?;
        }
        image::slice_encode(&self.lent, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let flags = crate::branch::ForkFlags { seq: true, ..ctx.fork };
        ctx.with_fork_flags(flags, |ctx| self.update_serial(ctx))
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pc.sleep(ctx);
        for s in self.steps.iter_mut() {
            for n in s.nodes.iter_mut() {
                n.sleep(ctx)
            }
        }
        self.at = None;
        let was_awake = self.tracked.is_some() && !mem::replace(&mut self.asleep, true);
        if self.told.take().is_some() || was_awake {
            ctx.event.learned = true
        }
        if let Some(t) = &mut self.tracked {
            t.fires.all_fell_asleep(super::wake::stopped(ctx));
            t.fires.forget_before(ctx, &t.awaited, u64::MAX);
            t.fires.recollect(ctx, |i, r| self.steps[i].refs(r));
        }
        self.current = None;
        self.running = false;
    }

    // XCR claude for claude: [bug/high] What is left of (rev1228g-23) and (rev1228g-24):
    // a nested `seq` spends an event only an untaken arm of it names. Run 2 of the
    // first probe never finishes, where ee2c0d2c3 gives `((100, 7), 34)`; the second is
    // (rev1228g-23)'s own first case with the select inside a nested seq, and hangs
    // still. In the cycle the nested seq is entered `at` is `None`, so this names every
    // step, untaken arms included, and `TrackedFires::evaluate` spends the event.
    // design/seq_blocks.md says so as a rule (`Before the inner seq's first step .. all
    // of its steps are named`), against its own sentence that an untaken arm spends
    // nothing. Give the machine the `asleep` flag `Select` has: name every step only
    // while it sleeps or before its tracker exists, and rely on `tell_entry` after.
    // `nested_step1_untaken` in the new test puts a waiting step first, which avoids
    // this. No test pins the abort half of (rev1228g-24) either: that a run which ends
    // by a raise tells the seq around it what it no longer reads. probe:
    // design/review-2026-12-26/repro/rev1229-21-event-lost-nested-untaken.gx,
    // rev1229-21-event-lost-nested-first.gx (rev1229-21)
    // 2026-12-29 gemini: Eric ruled (2026-12-29, D108(a)): keep the new untaken-arm
    // rule matching D62, fix the nested-seq leftovers in (rev1229-20) and (rev1229-21),
    // and add a line to seq.md.
    // 2026-12-29 gemini: Added SeqMachine::asleep (matching Select) so external_refs()
    // names only active/passed steps once awake and relies on tell_entry; updated
    // design/seq_blocks.md and added the D108(a) untaken-arm rule to
    // ide/skills/graphix-lang/seq.md. Pinned by
    // lang::seq_await::rev1229_21_nested_seq_asleep_and_abort_by_raise (including the
    // abort-by-raise half of rev1228g-24).
    fn refs(&self, refs: &mut Refs) {
        self.pc.refs(refs);
        let (Some(t), false, true, false) =
            (&self.tracked, self.asleep, external_refs(), refs.seeks_binding())
        else {
            return self.steps.iter().for_each(|s| s.refs(refs));
        };
        t.lets.iter().for_each(|id| refs.mark_bound(*id));
        if let (Some(told), Some(at)) = (self.told, self.at) {
            // passed this cycle: what they read until then
            for i in onward(&self.steps, told).take_while(|i| *i != at) {
                t.fires.with_reads(i, |id| refs.read(id))
            }
        }
        if let Some(cur) = self.current {
            self.steps[cur].refs(refs);
        }
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.pc.typecheck0(ctx)?;
        for s in self.steps.iter_mut() {
            typecheck_in_order(ctx, &mut s.nodes, &s.catches, false, |n, ctx| {
                n.typecheck0(ctx)
            })?;
        }
        Ok(())
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        self.pc.typecheck0_instance(ctx, types)?;
        for s in self.steps.iter_mut() {
            typecheck_in_order(ctx, &mut s.nodes, &s.catches, false, |n, ctx| {
                n.typecheck0_instance(ctx, types)
            })?;
        }
        Ok(())
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.pc.typecheck1(ctx)?;
        for s in self.steps.iter_mut() {
            typecheck1_statements(ctx, &mut s.nodes, &s.catches, false)?;
        }
        Ok(())
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::SeqMachine(self)
    }

    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<CompiledExpr> {
        bail!("emit_clif: a seq machine sequences across cycles")
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        for s in self.steps.iter_mut() {
            for n in s.nodes.iter_mut() {
                fusion::fuse(n, ctx)?;
            }
        }
        Ok(None)
    }
}

/// A `seqq` capture: the queued snapshot of a variable its body reads,
/// or the variable itself when the analysis finds that a step of its
/// machine writes it (`live`, set before the first update).
#[derive(Debug)]
pub struct SeqCapture {
    spec: Arc<Expr>,
    pub(crate) machine: ExprId,
    pub(crate) snapshot: Node,
    pub(crate) live: Node,
    pub(crate) live_id: BindId,
    pub(crate) is_live: AtomicBool,
}

impl SeqCapture {
    fn with(
        spec: Arc<Expr>,
        machine: ExprId,
        snapshot: Node,
        live: Node,
        live_id: BindId,
        is_live: bool,
    ) -> Node {
        Node::new(Self {
            spec,
            machine,
            snapshot,
            live,
            live_id,
            is_live: AtomicBool::new(is_live),
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        c: &SeqCaptureExpr,
    ) -> Result<Node> {
        let snapshot = compile(ctx, flags, (*c.snapshot).clone(), scope, top_id)?;
        let live = compile(ctx, flags, (*c.live).clone(), scope, top_id)?;
        let live_id = pc_id(&live)?;
        let machine = c.machine;
        Ok(Self::with(spec, machine, snapshot, live, live_id, false))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let machine = ExprId::decode(buf)?;
        let snapshot = decode_node(ctx, buf)?;
        let live = decode_node(ctx, buf)?;
        let live_id = pc_id(&live).map_err(|_| PackError::InvalidFormat)?;
        let is_live = bool::decode(buf)?;
        Ok(Self::with(spec, machine, snapshot, live, live_id, is_live))
    }

    fn chosen(&mut self) -> &mut Node {
        if self.is_live.load(Relaxed) { &mut self.live } else { &mut self.snapshot }
    }
}

impl Update for SeqCapture {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.snapshot);
        f(&self.live)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.snapshot);
        f(&mut self.live)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::SeqCapture, buf);
        self.spec.encode(buf)?;
        self.machine.encode(buf)?;
        self.snapshot.image_encode(buf)?;
        self.live.image_encode(buf)?;
        self.is_live.load(Relaxed).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.chosen().update(ctx)
    }

    fn typ(&self) -> &Type {
        self.live.typ()
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.snapshot.typecheck0(ctx)?;
        self.live.typecheck0(ctx)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::SeqCapture(self)
    }

    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<CompiledExpr> {
        bail!("emit_clif: a seqq capture is chosen by the analysis")
    }
}

#[cfg(test)]
#[path = "seq_machine_test.rs"]
mod test;
