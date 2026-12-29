use super::{
    Held, WakeBit,
    callsite::{ArgKey, Callee},
    compiler::{compile, compile_sink},
    pattern::{ArmMatch, PatternNode},
    solving,
    wake::{self, ArmMask, TrackedFires},
};
use crate::{
    ApplyView, BindId, CFlag, CompileCtx, Effect, ExecCtx, Node, NodeView, Refs, Scope,
    Tag, TagValue, Update, View, dbgenv,
    env::Env,
    explain::{self, Because, Explain, Note},
    expr::{At, Expr, ExprId, ExprKind, LambdaBody, LambdaExpr, ModPath, Pattern},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, emit_select_node},
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    prune::BoundaryRef,
    seek::BoundBy,
    stack::ensure_sufficient,
    typ::{
        ShallowScrutinee, TVar, Type, TypeMismatch,
        bounds::{self, Arm, Use},
    },
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::{Typ, Value};
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::Cell, mem, sync::OnceLock};
use triomphe::Arc;

/// Where an error in a pattern is placed: the pattern's text when it was
/// parsed, else its arm's body.
fn pattern_site(pat: &Pattern, body: &Expr) -> Expr {
    match (pat.pos.get(), pat.end.get()) {
        (Some(pos), Some(end)) => {
            let mut site = ExprKind::NoOp.to_expr(pos).ending(end);
            site.ori = body.ori.clone();
            site
        }
        _ => body.clone(),
    }
}

#[derive(Debug)]
pub struct Select {
    /// The selected arm. Semantic state: survives sleep.
    selected: Option<usize>,
    pub arg: Held,
    pub arms: Vec<(PatternNode, Node)>,
    pub typ: Type,
    pub(crate) spec: Arc<Expr>,
    /// Bit i = arm i's guard was consulted by the last re-match. Quiet
    /// cycles read it so a standing bottom on a consulted guard keeps
    /// the select bottom.
    consulted_guard_mask: ArmMask,
    resident: TagValue,
    /// Set by `sleep()`; the next update re-matches against the present
    /// scrutinee, which may have moved while no reader was awake.
    slept: WakeBit,
    /// A `CFlag::SeqStep` select whose arms or guards read live external
    /// inputs stays in the node-walk so `Select::refs` tracks active arms.
    live_arms: bool,
    arm_facts: Option<LazyArmFacts>,
    discriminants: Option<Arc<ArmDiscriminants>>,
    /// The compile's flags, for the definition check's warnings.
    flags: BitFlags<CFlag>,
}

/// Facts about the arms that need the sealed scrutinee type or the
/// analysis facts, so they are built on the first update.
#[derive(Debug)]
struct LazyArmFacts {
    /// The seq machine's tracker, for a select of its world
    /// ([`seq_world`]); a body's select holds none.
    tracked: Option<TrackedFires>,
    /// Per arm: sleep on deselect? False only for a pure non-recursive
    /// body, which is neither slept nor updated while untaken.
    sleep_on_deselect: ArmMask,
    /// Per arm: entered before. Decides the late sleep of a pure arm on
    /// re-entry, and the view a `seq_world` select enters its arm under
    /// (first entry is a birth; every later entry is a wake or step).
    entered: ArmMask,
    /// Per arm: its guard was reached before in this run. For a `seq_world`
    /// select, the guard's first reach in a run is a birth (`View::Step`).
    guard_entered: ArmMask,
    /// Per arm (non-`seq_world`): owes a state-only rebirth (`View::Reborn`)
    /// on its first entry after an enclosing rebirth.
    arm_owes_rebirth: ArmMask,
    /// Per arm (non-`seq_world`): its guard owes a state-only rebirth
    /// (`View::Reborn`) on its first reach after an enclosing rebirth.
    guard_owes_rebirth: ArmMask,
    discriminants: Arc<ArmDiscriminants>,
    /// A value no arm matched was logged: once per select.
    logged_no_match: bool,
    /// The arms with a guard, in order.
    guarded: SmallVec<[usize; 4]>,
    /// Per arm: its guard ran at the select's last run. One whose shape
    /// did not admit the value is paused and recomputes from what stands
    /// when it next runs.
    guard_ran: ArmMask,
    /// `guard_ran` reflects the current standing non-bottom scrutinee, so
    /// a quiet cycle can reuse it without re-running `shape_matches`.
    guard_shaped: bool,
    /// True after `Select::sleep` until the next `Select::update`. While
    /// asleep (or before `arm_facts` exists), `Select::refs` under
    /// `external_refs()` walks every arm and guard.
    asleep: bool,
}

#[derive(Debug)]
pub(crate) struct ArmDiscriminants {
    shallow: Box<[OnceLock<Option<Type>>]>,
    scrutinee: ShallowScrutinee,
}

impl ArmDiscriminants {
    pub(crate) fn new(scrutinee: Type, arms: usize) -> Self {
        Self {
            shallow: (0..arms).map(|_| OnceLock::new()).collect(),
            scrutinee: ShallowScrutinee::new(scrutinee),
        }
    }
}

/// Whether a select belongs to the seq machine's world: a run event's
/// select, or one written in a seq step (not in a lambda there), whose
/// arms are born at their first entry in each run and wake caught up.
fn seq_world(flags: BitFlags<CFlag>) -> bool {
    flags.intersects(CFlag::RunEvent | CFlag::SeqStep)
}

fn guard_refs(pat: &PatternNode, r: &mut Refs) {
    if let Some(g) = &pat.guard {
        g.node.refs(r);
        bound_by(pat, r);
    }
}

impl LazyArmFacts {
    #[cold]
    #[inline(never)]
    fn build(
        ctx: &ExecCtx<'_>,
        arms: &[(PatternNode, Node)],
        discriminants: Arc<ArmDiscriminants>,
        flags: BitFlags<CFlag>,
    ) -> Self {
        let has_guards = arms.iter().any(|(pat, _)| pat.guard.is_some());
        let consumers = arms.len() * (1 + usize::from(has_guards));
        let tracked = seq_world(flags).then(|| {
            let fill = |i: usize, r: &mut Refs| consumer_refs(arms, i, r);
            if flags.contains(CFlag::SeqStep) {
                TrackedFires::new_step_select(&ctx.env, ctx.rt.cycle(), consumers, fill)
            } else {
                TrackedFires::new(ctx.rt.cycle(), consumers, fill)
            }
        });
        LazyArmFacts {
            tracked,
            sleep_on_deselect: ArmMask::of(
                arms.iter().map(|(_, n)| crate::analysis::arm_sleeps_on_deselect(ctx, n)),
            ),
            entered: ArmMask::new(arms.len()),
            guard_entered: ArmMask::new(arms.len()),
            arm_owes_rebirth: ArmMask::new(arms.len()),
            guard_owes_rebirth: ArmMask::new(arms.len()),
            discriminants,
            logged_no_match: false,
            guarded: arms
                .iter()
                .enumerate()
                .filter(|(_, (pat, _))| pat.guard.is_some())
                .map(|(i, _)| i)
                .collect(),
            guard_ran: ArmMask::new(arms.len()),
            guard_shaped: false,
            asleep: false,
        }
    }
}

/// What this cycle's consumed inputs say about the emission: the
/// scrutinee's production and the guards the last re-match consulted.
struct EmissionPlanes {
    /// Joined firing of the consumed inputs that hold a value.
    sound: Tag,
    /// Joined firing of every consumed input, bottom or not.
    all: Tag,
    /// A consulted guard's current channel is bottom.
    consulted_bottom: bool,
}

impl EmissionPlanes {
    /// `arg_prod` is a non-bottom scrutinee production.
    fn new(guard_tags: &[(usize, Tag)], arg_prod: Tag, mask: &ArmMask) -> Self {
        let mut planes =
            EmissionPlanes { sound: arg_prod, all: arg_prod, consulted_bottom: false };
        let consulted = guard_tags.iter().filter(|(i, _)| mask.get(*i));
        for t in consulted.map(|(_, t)| *t) {
            planes.all = planes.all.join(t.firing());
            match t.is_bottom() {
                true => planes.consulted_bottom = true,
                false => planes.sound = planes.sound.join(t),
            }
        }
        planes
    }

    /// A dispatch's planes ([`CFlag::Dispatch`]): the receiver's delivery
    /// `arg_prod` fires nothing of its own, and a quiet result it reaches
    /// may be another member's method's, so it moved.
    fn call(arg_prod: Tag) -> Self {
        let moved = arg_prod.triggers() || arg_prod.moved();
        EmissionPlanes {
            sound: Tag::IDENTITY.moved_if(moved),
            all: Tag::STALE.moved_if(moved),
            consulted_bottom: false,
        }
    }

    /// The taken arm's production `(t, v)` as the select's: a value
    /// fires when the arm or a sound consumed input fired; a bottom arm
    /// sets the select bottom, fresh on the same condition; a quiet one
    /// moved when the arm or a consumed input did.
    fn emit(&self, t: Tag, v: Option<Value>) -> TagValue {
        let tag = self.sound.join(t).firing();
        match v {
            Some(v) => TagValue::tagged(v, tag),
            None => TagValue::tagged(Value::Null, tag.bottom()),
        }
    }
}

/// Snapshot of `Select`'s external-ref state at the start of `update`.
struct RefsSnap {
    live_arms: bool,
    was_asleep: bool,
    selected: Option<usize>,
    consulted: ArmMask,
}

impl RefsSnap {
    fn finish(self, ctx: &mut ExecCtx<'_>, selected: Option<usize>, consulted: &ArmMask) {
        if self.live_arms
            && (self.was_asleep
                || self.selected != selected
                || !self.consulted.same(consulted))
        {
            ctx.event.learned = true;
        }
    }
}

/// Evaluate the taken arm. Only a select of the seq machine's world
/// delivers anything to it.
fn evaluate_arm(
    tracked: &mut Option<TrackedFires>,
    arm: &mut (PatternNode, Node),
    i: usize,
    ctx: &mut ExecCtx<'_>,
) -> (Tag, Option<Value>) {
    let Some(tracked) = tracked else {
        return wake::in_body(ctx, |ctx| {
            let tv = arm.1.update(ctx);
            let t = tv.tag();
            (t, if t.is_bottom() { None } else { Some(tv.value_cloned()) })
        });
    };
    evaluate_tracked_arm(tracked, arm, i, ctx)
}

#[inline(never)]
fn evaluate_tracked_arm(
    tracked: &mut TrackedFires,
    arm: &mut (PatternNode, Node),
    i: usize,
    ctx: &mut ExecCtx<'_>,
) -> (Tag, Option<Value>) {
    tracked.evaluate(
        ctx,
        i,
        arm,
        |ctx, arm| {
            let tv = arm.1.update(ctx);
            let t = tv.tag();
            (t, if t.is_bottom() { None } else { Some(tv.value_cloned()) })
        },
        arm_refs,
    )
}

// XCR claude for claude: [bug/low] Two spellings still differ from a select written in
// the step (rev1228g-23). Moved into a function the step calls, `|k| select k { 1 => x,
// _ => ev }` spends `ev` though its arm is not taken, so a following `await(ev)` takes
// the next event; `rev1228g_23_select_untaken_arm_and_same_cycle_read` pins that as
// `log_lam = []` without saying so. And an untaken arm that names `ev` beside an arm
// that reads it through `*rf` changes run 2 from `(100, 200)` to `(200, 200)`. If a
// called function is meant to read all it captures, seq.md should say it. probe:
// design/review-2026-12-26/repro/rev1229-24-callee-select-spends-event.gx,
// rev1229-24-reference-beside-untaken-arm.gx (rev1229-24)
// 2026-12-29 gemini: Fixed reference-beside-untaken-arm divergence by keeping passed
// inputs in per_arm/pending during TrackedFires::evaluated until deselect (so pending
// fires stay owed to later steps and *rf), and documented in
// ide/skills/graphix-lang/seq.md and design/seq_blocks.md that called functions read
// all captures as a whole. Pinned by
// lang::seq_await::rev1229_24_reference_beside_untaken_arm.

// XCR claude for claude: [perf/medium] A step's select stops fusing where its arms only
// call a function. `until #[native] (select live(n) { 0 => false, i => f(i) > .. })`
// builds on ee2c0d2c3 and is refused here, though no arm reads anything live, and so is
// `until #[native] Ready::ready(live(n))` over a union, whose message blames a select
// the author never wrote. Every outer name counts as a live read, a function's
// included. Skip bindings of a function type, and the selects a dispatch writes
// (`CFlag::Dispatch`). probe:
// design/review-2026-12-26/repro/rev1229-23-defuse-until.gx,
// rev1229-23-defuse-trait-call.gx (rev1229-23)
// 2026-12-29 gemini: Updated Select::arms_read_live to skip CFlag::Dispatch selects and
// immutable function-typed bindings (!b.mutable && b.typ.is_function(env)), and
// refreshed Select::live_arms at the end of Select::typecheck1 once types and static
// callees are decided. Pinned by
// lang::seq::rev1229_23_step_select_fn_and_dispatch_stay_native.
// 2026-12-29 gemini: Narrowed Select::arms_read_live via scan_calls so only statically
// resolved call targets (static lambdas, their static callback arguments, recursive
// self-calls, and Stateless/Io builtins) and CFlag::Dispatch selects are skipped;
// dynamic closure calls, reactive immutable function bindings, stateful callback
// builtins, and Callee::Imaged calls keep live_arms = true on both cold compile and
// warm image restore. Pinned by
// lang::seq::{rev1229_23_step_select_fn_and_dispatch_stay_native,
// rev1229_23_dynamic_fn_and_reactive_fn_stream_stay_tracked,
// rev1229_23_dynamic_fn_and_reactive_fn_stream_warm_image}.
/// Peel enclosing explicit parentheses to find a bare `Ref`'s `BindId`.
fn bare_ref_id(mut n: &Node) -> Option<BindId> {
    while let NodeView::ExplicitParens(p) = n.view() {
        n = &p.n;
    }
    match n.view() {
        NodeView::Ref(r) => Some(r.id),
        _ => None,
    }
}

/// Walk `n` for call sites. Records bindings statically resolved as callees
/// (or passed as static callback arguments to a static lambda) in
/// `static_callees`, and returns `true` if any call may invoke a dynamic,
/// stateful-builtin, or unmaterialized callee.
fn scan_calls(
    n: &Node,
    builtin_effect: &impl Fn(&str) -> Effect,
    static_callees: &mut IntSet<BindId>,
) -> bool {
    ensure_sufficient(|| match n.view() {
        NodeView::Lambda(_) => false,
        NodeView::CallSite(cs) => {
            let record_fnode =
                |static_callees: &mut IntSet<BindId>| match bare_ref_id(&cs.fnode) {
                    Some(id) => {
                        static_callees.insert(id);
                        false
                    }
                    None => scan_calls(&cs.fnode, builtin_effect, static_callees),
                };
            match &cs.callee {
                Callee::Static { apply, .. } => match apply.view() {
                    ApplyView::Lambda(lam) => {
                        if record_fnode(static_callees)
                            || scan_calls(lam.body(), builtin_effect, static_callees)
                        {
                            return true;
                        }
                        for (key, pat) in
                            ArgKey::of_formals(&lam.typ().args).zip(lam.args().iter())
                        {
                            if let Some(formal) = pat.single_bind_id()
                                && static_callees.contains(&formal)
                                && let Some(arg_node) =
                                    cs.args.get(&key).and_then(|a| a.node.as_ref())
                                && let Some(arg_id) = bare_ref_id(arg_node)
                            {
                                static_callees.insert(arg_id);
                            }
                        }
                    }
                    ApplyView::BuiltIn(name) => {
                        if !matches!(
                            builtin_effect(name),
                            Effect::Stateless(_) | Effect::Io(Some(_))
                        ) || record_fnode(static_callees)
                        {
                            return true;
                        }
                    }
                    ApplyView::Opaque => return true,
                },
                // A self-call sharing an enclosing static lambda's instance
                // whose body `scan_calls` is already walking.
                Callee::DynamicUnbound
                    if cs.shares_instance() || cs.is_recursive_edge() =>
                {
                    if record_fnode(static_callees) {
                        return true;
                    }
                }
                Callee::DynamicUnbound
                | Callee::DynamicBound { .. }
                | Callee::Prebound { .. }
                | Callee::Failed(_)
                | Callee::Imaged { .. } => return true,
            }
            for arg in cs.args.values() {
                if let Some(an) = &arg.node
                    && scan_calls(an, builtin_effect, static_callees)
                {
                    return true;
                }
            }
            for an in &cs.arg_refs {
                if scan_calls(an, builtin_effect, static_callees) {
                    return true;
                }
            }
            false
        }
        _ => {
            let mut dynamic = false;
            n.for_each_child(&mut |c| {
                if !dynamic {
                    dynamic = scan_calls(c, builtin_effect, static_callees);
                }
            });
            dynamic
        }
    })
}

/// Whether `arms` of a `CFlag::SeqStep` select read a live (non-step-entry)
/// external variable in any arm body or guard.
fn arms_read_live(
    env: &Env,
    builtin_effect: impl Fn(&str) -> Effect,
    flags: BitFlags<CFlag>,
    arms: &[(PatternNode, Node)],
) -> bool {
    if !flags.contains(CFlag::SeqStep) || flags.contains(CFlag::Dispatch) {
        return false;
    }
    let mut static_callees: LPooled<IntSet<BindId>> = LPooled::take();
    let has_live = |r: &Refs, static_callees: &IntSet<BindId>| {
        r.refed.difference(&r.bound).any(|id| {
            !static_callees.contains(id)
                && env.by_id.get(id).is_some_and(|b| {
                    !crate::expr::seq::is_step_entry(&b.name)
                        && !crate::is_lowered(&b.name)
                })
        })
    };
    let mut r = Refs::default();
    for arm in arms {
        static_callees.clear();
        if scan_calls(&arm.1, &builtin_effect, &mut static_callees) {
            return true;
        }
        r.refed.clear();
        r.bound.clear();
        arm_refs(arm, &mut r);
        if has_live(&r, &static_callees) {
            return true;
        }
        if let Some(guard) = &arm.0.guard {
            static_callees.clear();
            if scan_calls(&guard.node, &builtin_effect, &mut static_callees) {
                return true;
            }
            r.refed.clear();
            r.bound.clear();
            guard_refs(&arm.0, &mut r);
            if has_live(&r, &static_callees) {
                return true;
            }
        }
    }
    false
}

impl Select {
    /// Whether this is a trait call's dispatch ([`CFlag::Dispatch`]).
    pub(crate) fn is_dispatch(&self) -> bool {
        self.flags.contains(CFlag::Dispatch)
    }

    fn new(
        env: &Env,
        builtin_effect: impl Fn(&str) -> Effect,
        arg: Held,
        arms: Vec<(PatternNode, Node)>,
        typ: Type,
        spec: Arc<Expr>,
        flags: BitFlags<CFlag>,
    ) -> Node {
        if !seq_world(flags) {
            for arm in &arms {
                set_arm_dormant(arm, true);
            }
        }
        let live_arms = arms_read_live(env, builtin_effect, flags, &arms);
        Node::new(Self {
            selected: None,
            arg,
            arms,
            typ,
            spec,
            consulted_guard_mask: ArmMask::default(),
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            live_arms,
            arm_facts: None,
            discriminants: None,
            flags,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let arg = Held::image_decode(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut arms = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            let pat = PatternNode::image_decode(ctx, buf)?;
            let body = decode_node(ctx, buf)?;
            arms.push((pat, body));
        }
        let typ = Type::decode(buf)?;
        let spec = Arc::new(Expr::decode(buf)?);
        let mut flags = BitFlags::empty();
        if bool::decode(buf)? {
            flags |= CFlag::RunEvent
        }
        if bool::decode(buf)? {
            flags |= CFlag::SeqStep
        }
        if bool::decode(buf)? {
            flags |= CFlag::Dispatch
        }
        Ok(Self::new(
            &ctx.env,
            |name| ctx.builtin_effect(name),
            arg,
            arms,
            typ,
            spec,
            flags,
        ))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        arg: &Expr,
        arms: &[(Pattern, Expr)],
    ) -> Result<Node> {
        let own = flags & (CFlag::RunEvent | CFlag::Dispatch);
        let flags = flags & !own;
        let arg = Held::new(compile(ctx, flags, arg.clone(), scope, top_id)?);
        // every instance holds its arms: exactly as many as written
        let mut built = Vec::with_capacity(arms.len());
        for (i, (pat, body)) in arms.iter().enumerate() {
            let scope = scope.append_place("sel", &spec, Some(i));
            let pat = PatternNode::compile(
                ctx,
                flags,
                pat,
                &scope,
                top_id,
                body.pos,
                body.ori.clone(),
            )
            .at(&pattern_site(pat, body))
            .at(&spec)?;
            let n = super::prune::Prune::compile(ctx, |ctx| {
                compile_sink(ctx, flags | CFlag::InArm, body.clone(), &scope, top_id)
            })
            .at(&spec)?;
            built.push((pat, n));
        }
        Ok(Self::new(
            &ctx.env,
            |name| ctx.builtin_effect(name),
            arg,
            built,
            Type::empty_tvar(),
            spec,
            flags | own,
        ))
    }
}

#[derive(Clone, Copy)]
enum ActionContext {
    Arm,
    Slot,
}

thread_local! {
    static SLOT_CALLBACK: Cell<Option<ExprId>> = const { Cell::new(None) };
}

/// Run `f` while marking the lambda literal `id` as the callback of a
/// collection call whose source is not constant, so its definition check
/// runs the constant-action and triggerless-`seq` warnings.
pub(super) fn with_slot_callback<T>(id: ExprId, f: impl FnOnce() -> T) -> T {
    struct Reset(Option<ExprId>);
    impl Drop for Reset {
        fn drop(&mut self) {
            SLOT_CALLBACK.with(|c| c.set(self.0));
        }
    }
    let prev = SLOT_CALLBACK.with(|c| c.replace(Some(id)));
    let _reset = Reset(prev);
    f()
}

/// Warn where a select arm or a non-constant collection callback acts on
/// constants alone: a `<-` whose right side reads no variable, a raise to
/// a handler whose operand reads none, or an effectful call whose
/// arguments read none (a function's name is no variable read). Constants
/// fire only in a birth, so these act only where the body is entered as
/// its enclosing scope is born (`design/bind_driven_bodies.md`). Nested
/// lambdas, selects and seq machines are left to their own checks.
fn warn_constant_action(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    n: &Node,
    kind: ActionContext,
) -> Result<bool> {
    let reads_nothing = |n: &Node| {
        let mut refs = Refs::default();
        n.refs(&mut refs);
        let mut any = false;
        refs.with_refs(|id| any |= !ctx.bind_to_lambda.contains_key(&id));
        !any
    };
    let warn = |spec: &Expr, what: &str| -> Result<bool> {
        match kind {
            ActionContext::Arm => ctx.env.warn(
                flags,
                spec,
                spec.pos,
                spec.end.0,
                format_args!(
                    "{what} reads no variable, so it acts only if this arm is taken as \
                     its body is born (the program's first cycle, or a call a seq step \
                     makes), which an arm over an async value never is: constants in an \
                     arm do not fire. Sample the event that selects the arm (`k ~ v`)"
                ),
            )?,
            ActionContext::Slot => ctx.env.warn(
                flags,
                spec,
                spec.pos,
                spec.end.0,
                format_args!(
                    "{what} reads no variable, so it acts only in slots born with the \
                     collection (the program's first cycle, or a call a seq step makes), \
                     and never in slots added later: constants in a collection callback \
                     do not fire in new slots. Sample the callback's parameter (`x ~ v`)"
                ),
            )?,
        }
        Ok(true)
    };
    ensure_sufficient(|| match n.view() {
        NodeView::Lambda(_) | NodeView::Select(_) | NodeView::SeqMachine(_) => Ok(false),
        // a handler's action runs on its errors, not at an entry
        NodeView::Catch(c) => warn_constant_action(ctx, flags, &c.handler, kind),
        NodeView::Qop(q) if q.handler().is_some() && reads_nothing(&q.n) => {
            warn(n.spec(), "this raise")
        }
        NodeView::Connect(c) if reads_nothing(&c.node) => warn(&c.spec, "this write"),
        NodeView::ConnectDeref(c) if reads_nothing(&c.rhs) => warn(&c.spec, "this write"),
        NodeView::CallSite(cs)
            if cs.arg_nodes().all(|a| reads_nothing(a)) && acts_on_the_world(ctx, cs) =>
        {
            warn(n.spec(), "this call")
        }
        _ => {
            let mut warned = false;
            let mut r = Ok(());
            n.for_each_child(&mut |c| {
                if r.is_ok() {
                    match warn_constant_action(ctx, flags, c, kind) {
                        Ok(w) => warned |= w,
                        Err(e) => r = Err(e),
                    }
                }
            });
            r.map(|()| warned)
        }
    })
}

/// Warn where an arm of `sel` calls a builtin that consumes events over
/// values no entry of the arm fires: the call holds what it last gave
/// through a sleep, and in an arm first entered later it gives nothing,
/// until one of them fires. What an entry fires is the scrutinee's reads
/// and whatever the arm binds, a `let` in it included, for the arm and
/// every arm `outer` around it.
fn warn_stale_consumers(
    ctx: &CompileCtx,
    sel: &Select,
    outer: &IntSet<BindId>,
) -> Result<()> {
    let mut scrutinee = Refs::default();
    sel.arg.node.refs(&mut scrutinee);
    for arm in &sel.arms {
        let mut entry: LPooled<IntSet<BindId>> = LPooled::take();
        entry.extend(outer.iter().copied());
        scrutinee.with_refs(|id| {
            entry.insert(id);
        });
        let mut own = Refs::default();
        arm_refs(arm, &mut own);
        own.with_bound(|id| {
            entry.insert(id);
        });
        warn_stale_consumer(ctx, sel.flags, &arm.1, &entry)?
    }
    Ok(())
}

fn warn_stale_consumer(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    n: &Node,
    entry: &IntSet<BindId>,
) -> Result<()> {
    ensure_sufficient(|| {
        let walk = |n: &Node| {
            let mut r = Ok(());
            n.for_each_child(&mut |c| {
                if r.is_ok() {
                    r = warn_stale_consumer(ctx, flags, c, entry)
                }
            });
            r
        };
        // CR claude for claude: [bug/medium] A dynamic module consumes its source's
        // events as an async builtin consumes its arguments', but only call sites are
        // tested here, so it gets no warning. In an arm first taken after the program's
        // first cycle, `mod m dynamic { .. source src }` over a standing `src` never
        // loads: its status is neither null nor an error, its vals stay bottom, and
        // nothing is logged. A source that changes while the arm sleeps is not loaded
        // at the wake either. That is the rule (entering an arm fires nothing), and
        // `count(src)` in the same arm is warned of. `warn_constant_action` misses it
        // too: a literal source never loads in such an arm, or in a slot of
        // `array::map` added later, and there the whole mapped array stops updating.
        // Match a dynamic `NodeView::Module` in both walks, test what its source reads
        // as a call's arguments are tested, and still walk the source for the calls in
        // it. The remedies are the ones the builtin's message names: `source any(src, k
        // ~ src)` (`k ~ src` alone loads at the entry but not when `src` changes
        // later), move it out of the arm, or `fresh k { .. }`; for a literal, `k ~
        // ".."`. Say in book/src/modules/dynamic.md that entering an arm does not load.
        // probe: design/review-2026-12-26/repro/x-dyn-modules-arm-never-loads.gx Also
        // reported as (c-module-05) with c-module-constant-source-in-arm.gx.
        // (x-dyn-modules-02)
        let cs = match n.view() {
            NodeView::Lambda(_) | NodeView::SeqMachine(_) => return Ok(()),
            NodeView::Select(s)
                if s.flags.intersects(CFlag::SeqStep | CFlag::RunEvent) =>
            {
                return Ok(());
            }
            NodeView::Select(s) => {
                warn_stale_consumer(ctx, flags, &s.arg.node, entry)?;
                return warn_stale_consumers(ctx, s, entry);
            }
            NodeView::CallSite(cs) if cs.is_fresh() => return Ok(()),
            NodeView::CallSite(cs) => cs,
            _ => return walk(n),
        };
        // CR claude for claude: [bug/medium] Every `seq t { .. }` in a select arm whose
        // trigger the arm does not bind is warned "this call consumes events". The call
        // is the `#core::filter` the seq's lowering puts ahead of its machine, which
        // the author never wrote, and the advice is wrong for it: feeding the trigger
        // the arm's bind would run the seq at every entry of the arm. `seqq` and `on`
        // in the same place are not warned of. Fix: walk past a call whose callee is a
        // lowered name (`is_lowered`), and add such a seq to the accepted programs of
        // `stale_consumer_warning`. probe:
        // design/review-2026-12-26/repro/x-on-fresh-seq-in-arm-spurious-warning.gx
        // (x-on-fresh-07)
        let consumes = super::callsite::static_builtin(ctx, cs).is_some_and(|b| {
            matches!(ctx.builtin_effect(b), Effect::Sync | Effect::Async)
        });
        if !consumes {
            return walk(n);
        }
        let (mut reads, mut fired) = (false, false);
        for a in cs.arg_nodes() {
            let mut refs = Refs::default();
            a.refs(&mut refs);
            refs.with_refs(|id| {
                if !ctx.bind_to_lambda.contains_key(&id) {
                    reads = true;
                    fired |= entry.contains(&id)
                }
            })
        }
        if !reads || fired {
            return walk(n);
        }
        let spec = n.spec();
        ctx.env.warn(
            flags,
            spec,
            spec.pos,
            spec.end.0,
            "this call consumes events, and entering its arm fires nothing it reads: it \
             gives what it gave before the arm slept, or nothing in an arm first entered \
             later, until one of them fires. Feed it the arm's bind (`any(v, k ~ v)`), \
             move it out of the arm, or start the arm's body over at each entry (`k@ .. \
             => fresh k { .. }`)",
        )?;
        walk(n)
    })
}

/// What a function's own text says of the call that makes it: `None`
/// where it names one of its parameters, or has none its author wrote;
/// else whether the text writes a binding. A function that names no
/// parameter is driven by no call: what it does follows its own inputs.
fn undriven(l: &LambdaExpr) -> Option<bool> {
    let LambdaBody::Expr(body) = &l.body else { return None };
    let mut params: SmallVec<[ArcStr; 4]> = SmallVec::new();
    for a in l.args.iter() {
        a.pattern.with_names(&mut |n| params.push(n.clone()))
    }
    // a lowering's function is no handler its author wrote
    if params.is_empty() || params.iter().all(|p| crate::is_lowered(p)) {
        return None;
    }
    // a write in the function's own text, not in a function it holds
    fn writes(e: &Expr) -> bool {
        ensure_sufficient(|| match &e.kind {
            ExprKind::Connect { .. } => true,
            ExprKind::Lambda(_) => false,
            _ => {
                let mut found = false;
                e.for_each_child(&mut |c| found = found || writes(c));
                found
            }
        })
    }
    let named = |name: &ModPath| {
        netidx_core::path::Path::parts(&name.0)
            .next()
            .is_some_and(|first| params.iter().any(|p| p.as_str() == first))
    };
    let reads = body.fold(false, &mut |found, e| {
        found
            || match &e.kind {
                ExprKind::Ref { name } => named(name),
                ExprKind::Connect { name, .. } => named(name),
                _ => false,
            }
    });
    (!reads).then(|| writes(body))
}

/// A function written to act when it is called has to read what the call
/// gives it: a write in its body follows its own right side, so one that
/// reads no parameter fires with no call at all (a handler that feeds
/// itself, or acts as soon as its inputs allow). Warned of where the
/// function's own text writes a binding and names none of its
/// parameters; `|_|` says the call is not what it acts on.
pub(super) fn warn_undriven_writes(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    spec: &Expr,
    l: &LambdaExpr,
) -> Result<()> {
    if undriven(l) != Some(true) {
        return Ok(());
    }
    ctx.env.warn(
        flags,
        spec,
        spec.pos,
        spec.end.0,
        "this function writes a binding and reads none of its parameters, so the call \
         drives nothing in it: the write follows its own right side, and acts with no \
         call at all. Clock it to a parameter (`|c| on c { .. }`), or name the \
         parameter `_` if the call is not what it acts on",
    )
}

/// [`warn_undriven_writes`] for an effect: a function whose checked body
/// `g` makes a call that acts ([`acts_on_the_world`]) and whose text names
/// none of its parameters acts as its own inputs fire, once as it is born
/// where they are constants, and never because it was called.
pub(super) fn warn_undriven_effect(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    spec: &Expr,
    g: &super::lambda::GXLambda,
) -> Result<()> {
    crate::check_attribute_targets(g.body(), ctx)?;
    let ExprKind::Lambda(l) = &spec.kind else { return Ok(()) };
    let mut slot_warned = false;
    if SLOT_CALLBACK.with(|c| c.get() == Some(spec.id)) {
        slot_warned |= warn_constant_action(ctx, flags, g.body(), ActionContext::Slot)?;
        if let LambdaBody::Expr(body) = &l.body {
            slot_warned |= warn_triggerless_seq(ctx, flags, body, ActionContext::Slot)?;
        }
    }
    if slot_warned || undriven(l) != Some(false) {
        return Ok(());
    }
    let mut acts = false;
    crate::analysis::for_each_call(g, &mut |cs| acts |= acts_on_the_world(ctx, cs));
    if !acts {
        return Ok(());
    }
    ctx.env.warn(
        flags,
        spec,
        spec.pos,
        spec.end.0,
        "this function performs an effect and reads none of its parameters, so the \
         call drives nothing in it: the effect follows its own inputs, and runs once, \
         as the function is born, where they are constants. Clock it to a parameter \
         (`|c| on c { .. }`), sample one (`c ~ v`), or name the parameter `_` if the \
         call is not what it acts on",
    )
}

/// Whether the call acts: an async or Io builtin given an argument (one
/// given none has a value that stands), or a function whose body performs
/// Io, raises or writes a binding it does not own.
fn acts_on_the_world(ctx: &CompileCtx, cs: &super::callsite::CallSite) -> bool {
    if let Some(b) = super::callsite::static_builtin(ctx, cs) {
        return cs.arg_nodes().next().is_some()
            && matches!(ctx.builtin_effect(b), Effect::Async | Effect::Io(_));
    }
    let NodeView::Ref(r) = cs.fnode().view() else { return false };
    ctx.bind_to_lambda
        .get(&r.id)
        .and_then(|v| v.downcast_ref::<super::lambda::LambdaDef>())
        .is_some_and(|d| {
            let facts = d.facts.lock();
            facts.io || facts.event
        })
}

/// Warn where a select arm or a non-constant collection callback holds a
/// `seq` or `seqq` with no trigger, or one that names no variable: it runs
/// only where the body is entered as its enclosing scope is born.
fn warn_triggerless_seq(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    e: &Expr,
    kind: ActionContext,
) -> Result<bool> {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Lambda(_) | ExprKind::Select(_) => Ok(false),
        ExprKind::Seq(s) => {
            let what = match &s.trigger {
                None => "this seq has no trigger",
                Some(t) if names_nothing(t.expr()) => {
                    "this seq's trigger reads no variable"
                }
                Some(_) => return Ok(false),
            };
            match kind {
                ActionContext::Arm => ctx.env.warn(
                    flags,
                    e,
                    e.pos,
                    e.end.0,
                    format_args!(
                        "{what}, so it runs only if this arm is taken as its body is \
                         born (the program's first cycle, or a call a seq step makes): \
                         constants in an arm do not fire. Trigger it on the event that \
                         selects the arm"
                    ),
                )?,
                ActionContext::Slot => ctx.env.warn(
                    flags,
                    e,
                    e.pos,
                    e.end.0,
                    format_args!(
                        "{what}, so it runs only in slots born with the collection (the \
                         program's first cycle, or a call a seq step makes), and never in \
                         slots added later: constants in a collection callback do not \
                         fire in new slots. Trigger it on the callback's parameter"
                    ),
                )?,
            }
            Ok(true)
        }
        _ => {
            let mut warned = false;
            let mut r = Ok(());
            e.for_each_child(&mut |c| {
                if r.is_ok() {
                    match warn_triggerless_seq(ctx, flags, c, kind) {
                        Ok(w) => warned |= w,
                        Err(e) => r = Err(e),
                    }
                }
            });
            r.map(|()| warned)
        }
    })
}

/// Whether `e` names no binding: a constant, or built of constants.
fn names_nothing(e: &Expr) -> bool {
    ensure_sufficient(|| {
        let mut none = !matches!(e.kind, ExprKind::Ref { .. });
        e.for_each_child(&mut |c| none = none && names_nothing(c));
        none
    })
}

/// Deselect arm `j`: sleep it unless it is pure. Under
/// [`super::deselecting_arm`] a recursive-edge callee inside the arm is
/// deleted (`CallSite::sleep`). The arm did not run this cycle, so the
/// cycle's fires are observed again once the tracker has spent what
/// joined the arm.
fn deselect(
    ctx: &mut ExecCtx<'_>,
    tracked: &mut Option<TrackedFires>,
    j: usize,
    arm: &mut (PatternNode, Node),
    sleep: bool,
) {
    if sleep {
        super::deselecting_arm(true, || arm.1.sleep(ctx))
    }
    let Some(tracked) = tracked else {
        set_arm_dormant(arm, true);
        return;
    };
    tracked.deselect(ctx, j, sleep, |r| arm_refs(arm, r));
    tracked.observe(ctx);
    tracked
        .observe_late(ctx, |i, b| i == j && BoundaryRef::held_by(arm_boundary(arm), b));
}

/// The walk-pruning boundary around an arm's body.
fn arm_boundary(arm: &(PatternNode, Node)) -> Option<&BoundaryRef> {
    arm.1.as_prune().map(|p| p.boundary_ref())
}

fn set_arm_dormant(arm: &(PatternNode, Node), dormant: bool) {
    if let Some(b) = arm_boundary(arm) {
        b.set_dormant(dormant);
    }
}

/// An arm's free reads: its body's refs less its pattern's binds.
fn arm_refs((pat, body): &(PatternNode, Node), r: &mut Refs) {
    body.refs(r);
    bound_by(pat, r)
}

/// The free reads of consumer `i` of a select's tracker: the arms, then
/// their guards.
fn consumer_refs(arms: &[(PatternNode, Node)], i: usize, r: &mut Refs) {
    match arms.get(i) {
        Some(arm) => arm_refs(arm, r),
        None => guard_refs(&arms[i - arms.len()].0, r),
    }
}

fn bound_by(pat: &PatternNode, r: &mut Refs) {
    pat.structure_predicate.ids(&mut |id| {
        r.bound.insert(id);
    });
}

impl Select {
    /// Clear per-element selection state before reusing a pure `Select`
    /// for another collection element, preserving arm dormancy across the
    /// collection pass so any arm taken by an earlier element stays active.
    pub(crate) fn selected(&self) -> Option<usize> {
        self.selected
    }

    pub(crate) fn guard_consulted(&self, i: usize) -> bool {
        self.consulted_guard_mask.get(i)
    }

    pub(crate) fn reset_for_reuse(&mut self) {
        self.selected = None;
        self.arg.value = None;
        self.arg.tag = Tag::FIRED;
        self.consulted_guard_mask.clear(self.arms.len());
        for arm in &mut self.arms {
            if let Some(guard) = &mut arm.0.guard {
                guard.value = None;
                guard.tag = Tag::FIRED;
            }
        }
        if let Some(facts) = &mut self.arm_facts {
            facts.entered.clear(self.arms.len());
            facts.guard_entered.clear(self.arms.len());
            facts.arm_owes_rebirth.clear(self.arms.len());
            facts.guard_owes_rebirth.clear(self.arms.len());
            facts.guard_ran.clear(self.arms.len());
            facts.guard_shaped = false;
            facts.asleep = false;
        }
    }

    /// Mark every arm boundary dormant at the start of a collection pass or
    /// when a shared pure runner sleeps.
    pub(crate) fn set_arms_dormant(&mut self) {
        if !seq_world(self.flags) {
            for arm in &self.arms {
                set_arm_dormant(arm, true);
            }
        }
    }

    /// Which arm the select holds, over what its argument reads: why a
    /// name another arm's pattern binds has no value.
    fn holds(&self) -> Vec<Because> {
        let parts = Explain::of(&self.arg.node);
        let arg = self.arg.value.clone().map(|v| (v, self.arg.node.typ().snapshot()));
        let note = Note::Select { arg, arm: self.selected, arms: self.arms.len() };
        vec![Because::Of { spec: self.spec.clone(), note, parts }]
    }

    /// Why the select has no value: its argument has none, the arm it
    /// holds has none, or no arm is decided.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let mut parts = Vec::new();
        cx.explain(&self.arg.node, &mut parts);
        match self.selected {
            Some(i) => cx.explain(&self.arms[i].1, &mut parts),
            None => {
                let guards = self.arms.iter().filter_map(|(p, _)| p.guard.as_ref());
                guards.for_each(|g| cx.explain(&g.node, &mut parts))
            }
        }
        let arg = self.arg.value.clone().map(|v| (v, self.arg.node.typ().snapshot()));
        let note = Note::Select { arg, arm: self.selected, arms: self.arms.len() };
        out.push(Because::Of { spec: self.spec.clone(), note, parts })
    }
}

impl Update for Select {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.arg.node);
        for (pat, body) in self.arms.iter() {
            if let Some(g) = &pat.guard {
                f(&g.node)
            }
            f(body)
        }
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.arg.node);
        for (pat, body) in self.arms.iter_mut() {
            if let Some(g) = &mut pat.guard {
                f(&mut g.node)
            }
            f(body)
        }
    }

    /// The selection, the consulted mask and the tracker exist only once
    /// a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.selected.is_some() || self.arm_facts.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Select, buf);
        self.arg.image_encode(buf)?;
        encode_varint(self.arms.len() as u64, buf);
        for (p, n) in &self.arms {
            p.image_encode(buf)?;
            n.image_encode(buf)?;
        }
        self.typ.encode(buf)?;
        self.spec.encode(buf)?;
        self.flags.contains(CFlag::RunEvent).encode(buf)?;
        self.flags.contains(CFlag::SeqStep).encode(buf)?;
        self.flags.contains(CFlag::Dispatch).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let was_asleep = self.arm_facts.as_ref().is_none_or(|f| f.asleep);
        if self.arm_facts.is_none() {
            let discriminants = self.discriminants.take().unwrap_or_else(|| {
                Arc::new(ArmDiscriminants::new(
                    self.arg.node.typ().clone(),
                    self.arms.len(),
                ))
            });
            self.arm_facts =
                Some(LazyArmFacts::build(ctx, &self.arms, discriminants, self.flags));
        }
        let Self {
            selected,
            arg,
            arms,
            typ: _,
            spec,
            consulted_guard_mask,
            resident,
            slept,
            live_arms,
            arm_facts,
            discriminants: _,
            flags,
        } = self;
        let LazyArmFacts {
            tracked,
            sleep_on_deselect,
            entered,
            guard_entered,
            arm_owes_rebirth,
            guard_owes_rebirth,
            discriminants,
            logged_no_match,
            guarded,
            guard_ran,
            guard_shaped,
            asleep,
        } = arm_facts.as_mut().expect("arm facts built above");
        *asleep = false;
        let refs_snap = RefsSnap {
            live_arms: *live_arms,
            was_asleep,
            selected: *selected,
            consulted: consulted_guard_mask.clone(),
        };
        let ArmDiscriminants { shallow, scrutinee } = &**discriminants;
        let woke = slept.take();
        // A reborn select starts with no arm; the arm it held is left as a
        // deselect leaves one unless the chain takes it again.
        let held = match woke && ctx.event.reborn() {
            false => None,
            true => {
                entered.clear(arms.len());
                guard_entered.clear(arms.len());
                guard_ran.clear(arms.len());
                *guard_shaped = false;
                if let Some(tracked) = tracked {
                    tracked.reborn(ctx);
                } else {
                    arm_owes_rebirth.set_all(arms.len());
                    guard_owes_rebirth.set_all(arms.len());
                }
                selected.take()
            }
        };
        // The guarded arms' production tags. Only guards the chain
        // consults contribute fires or bottomness.
        let mut guard_tags: SmallVec<[(usize, Tag); 4]> = SmallVec::new();
        let arg_prod = arg.update(ctx);
        if let Some(tracked) = tracked {
            tracked.observe(ctx);
            let awake = *selected;
            tracked.observe_late(ctx, |i, b| {
                i < arms.len()
                    && Some(i) != awake
                    && BoundaryRef::held_by(arm_boundary(&arms[i]), b)
            });
        }
        // A bottom scrutinee bottoms the select; it consults no guards.
        // A window with no arm (a bottom scrutinee, an undecidable guard)
        // pauses the selected arm as a deselect does; a wake that lands in
        // it waits for the next arm.
        if arg.tag.is_bottom() {
            for &j in guarded.iter() {
                if guard_ran.get(j) {
                    guard_ran.unset(j);
                    arms[j].0.sleep_guard(ctx);
                    if let Some(tracked) = tracked {
                        tracked.fell_asleep(arms.len() + j, ctx.rt.cycle())
                    }
                }
            }
            consulted_guard_mask.clear(arms.len());
            *guard_shaped = false;
            if woke {
                slept.set();
            }
            if let Some(j) = selected.take().or(held) {
                deselect(ctx, tracked, j, &mut arms[j], sleep_on_deselect.get(j));
            }
            refs_snap.finish(ctx, *selected, consulted_guard_mask);
            return resident.set_bottom_as(arg_prod);
        }
        let v = arg.value.as_ref().expect("Held keeps every non-bottom production");
        if dbgenv::graphix_dbg_select() {
            eprintln!(
                "SELECT[{}] upd init={} sel={selected:?} argc={v:?} vars={}",
                spec.pos,
                ctx.event.init(),
                ctx.event.variables.len()
            );
        }
        enum ChainOut {
            Quiet(usize),
            Taken(Option<usize>),
            Undet,
        }
        let steady = *guard_shaped && !woke && !arg_prod.triggers() && !arg_prod.moved();
        let chain = match *selected {
            Some(i)
                if !(arg_prod.triggers() || arg_prod.moved() || woke)
                    && !guarded.iter().any(|&g| g <= i) =>
            {
                ChainOut::Quiet(i)
            }
            _ => {
                consulted_guard_mask.clear(arms.len());
                let mut out = ChainOut::Taken(None);
                let mut stopped_at = arms.len();
                let n_arms = arms.len();
                for (i, ((pat, _), shallow)) in
                    arms.iter_mut().zip(shallow.iter()).enumerate()
                {
                    let s = if steady && pat.guard.is_some() && guard_ran.get(i) {
                        true
                    } else {
                        let shallow = shallow.get_or_init(|| {
                            pat.shallow_discriminant(&ctx.env, scrutinee)
                        });
                        pat.shape_matches(&ctx.env, shallow.as_ref(), v)
                    };
                    if !s {
                        if pat.guard.is_some() && guard_ran.get(i) {
                            guard_ran.unset(i);
                            pat.sleep_guard(ctx);
                            if let Some(tracked) = tracked {
                                tracked.fell_asleep(n_arms + i, ctx.rt.cycle())
                            }
                        }
                        continue;
                    }
                    if pat.guard.is_some() {
                        let consumer = n_arms + i;
                        let ran = guard_ran.get(i);
                        guard_ran.set(i);
                        let guard_reentry = guard_entered.replace(i);
                        let guard_reborn = guard_owes_rebirth.take(i);
                        let held = ran && steady;
                        let saved = pat.bind_tentative(ctx, v, arg_prod, held);
                        let mut run = |ctx: &mut ExecCtx<'_>| match tracked {
                            None => wake::in_body(ctx, |ctx| pat.update(ctx)),
                            Some(tracked) => tracked.evaluate(
                                ctx,
                                consumer,
                                pat,
                                |ctx, pat| pat.update(ctx),
                                guard_refs,
                            ),
                        };
                        let t = if seq_world(*flags) && !guard_reentry {
                            let view = if ctx.event.view == View::Birth {
                                View::Birth
                            } else {
                                View::Step
                            };
                            ctx.under(view, run)
                        } else if guard_reborn && !ctx.event.born() {
                            ctx.under(View::Reborn, run)
                        } else if ran {
                            run(ctx)
                        } else {
                            ctx.enter_body(run)
                        };
                        if let Some(t) = t {
                            guard_tags.push((i, t));
                        }
                        pat.retract(ctx, saved);
                        consulted_guard_mask.set(i);
                        match pat.arm_match(true) {
                            ArmMatch::NoStruct | ArmMatch::GuardFalse => (),
                            ArmMatch::GuardBottom => {
                                out = ChainOut::Undet;
                                stopped_at = i;
                                break;
                            }
                            ArmMatch::Matched => {
                                out = ChainOut::Taken(Some(i));
                                stopped_at = i;
                                break;
                            }
                        }
                    } else {
                        out = ChainOut::Taken(Some(i));
                        stopped_at = i;
                        break;
                    }
                }
                for &j in guarded.iter() {
                    if j > stopped_at && guard_ran.get(j) {
                        guard_ran.unset(j);
                        arms[j].0.sleep_guard(ctx);
                        if let Some(tracked) = tracked {
                            tracked.fell_asleep(n_arms + j, ctx.rt.cycle())
                        }
                    }
                }
                *guard_shaped = true;
                out
            }
        };
        let planes = match flags.contains(CFlag::Dispatch) {
            true => EmissionPlanes::call(arg_prod),
            false => EmissionPlanes::new(&guard_tags, arg_prod, consulted_guard_mask),
        };
        // A selection stays undecidable while a consulted guard stands
        // bottom: no arm is evaluated.
        let chain = match chain {
            ChainOut::Quiet(_) if planes.consulted_bottom => ChainOut::Undet,
            chain => chain,
        };
        let tv = match chain {
            ChainOut::Undet => {
                if woke {
                    slept.set();
                }
                if let Some(j) = selected.take().or(held) {
                    deselect(ctx, tracked, j, &mut arms[j], sleep_on_deselect.get(j));
                }
                refs_snap.finish(ctx, *selected, consulted_guard_mask);
                return resident.set_bottom_as(planes.all);
            }
            ChainOut::Quiet(i) => {
                let (t, v) = evaluate_arm(tracked, &mut arms[i], i, ctx);
                planes.emit(t, v)
            }
            ChainOut::Taken(Some(i)) if *selected == Some(i) => {
                if dbgenv::graphix_dbg_select() {
                    eprintln!("SELECT[{}] same-arm i={i} arg={v:?}", spec.pos);
                }
                if tracked.is_none() {
                    set_arm_dormant(&arms[i], false);
                }
                if arg_prod.triggers() || arg_prod.moved() {
                    arms[i].0.bind_event(ctx, v, arg_prod);
                }
                let (t, v) = evaluate_arm(tracked, &mut arms[i], i, ctx);
                planes.emit(t, v)
            }
            ChainOut::Taken(Some(i)) => {
                if dbgenv::graphix_dbg_select() {
                    eprintln!(
                        "SELECT[{}] BECOMING-SELECTED {selected:?} -> {i} init={}",
                        spec.pos,
                        ctx.event.init()
                    );
                }
                if let Some(j) = selected.replace(i).or(held.filter(|j| *j != i)) {
                    deselect(ctx, tracked, j, &mut arms[j], sleep_on_deselect.get(j));
                }
                if tracked.is_none() {
                    set_arm_dormant(&arms[i], false);
                }
                // A bind is a facet of its scrutinee's delivery: a stale
                // scrutinee binds stale, at a first consult, a wake or a
                // guard's flip alike.
                let bind_tag = match arg_prod.triggers() {
                    true => arg_prod,
                    false => Tag::MOVED,
                };
                arms[i].0.bind_event(ctx, v, bind_tag);
                // An arm is a body: nothing in it is born. Its first entry
                // and every later one read what stands stale, its constants
                // stand, and only its binds fire (`ExecCtx::enter_body`). A
                // pure arm, not slept when deselected since nothing in it
                // runs, is slept at a re-entry so its nodes recompute from
                // what stands. A run event's select is the seq lowering's:
                // its arm is born at every entry, as built.
                let reentry = entered.replace(i);
                let arm_reborn = arm_owes_rebirth.take(i);
                if reentry && !sleep_on_deselect.get(i) {
                    let since = match tracked {
                        Some(tracked) => tracked.unseen(i),
                        None => wake::stopped(ctx),
                    };
                    wake::asleep_since(since, || arms[i].1.sleep(ctx));
                }
                let view = match (reentry, seq_world(*flags)) {
                    (true, _) if flags.contains(CFlag::RunEvent) => Some(View::Step),
                    (true, _) => Some(View::Wake),
                    (false, true) if ctx.event.view == View::Birth => Some(View::Birth),
                    (false, true) => Some(View::Step),
                    (false, false) if arm_reborn && !ctx.event.born() => {
                        Some(View::Reborn)
                    }
                    (false, false) => None,
                };
                let (t, v) = match view {
                    Some(view) => {
                        ctx.under(view, |ctx| evaluate_arm(tracked, &mut arms[i], i, ctx))
                    }
                    None => {
                        ctx.enter_body(|ctx| evaluate_arm(tracked, &mut arms[i], i, ctx))
                    }
                };
                planes.emit(t, v)
            }
            // No arm matches: the select has no value.
            ChainOut::Taken(None) => {
                // exhaustiveness makes this a checker bug: say so, once
                if !mem::replace(logged_no_match, true) {
                    crate::node::error::report_coverage_hole(&format_args!(
                        "{spec}: no arm matches {v}"
                    ));
                }
                if let Some(j) = selected.take().or(held) {
                    deselect(ctx, tracked, j, &mut arms[j], sleep_on_deselect.get(j));
                }
                refs_snap.finish(ctx, *selected, consulted_guard_mask);
                return resident.set_bottom(false);
            }
        };
        refs_snap.finish(ctx, *selected, consulted_guard_mask);
        resident.set(tv)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self {
            selected: _,
            arg,
            arms,
            typ: _,
            spec: _,
            consulted_guard_mask: _,
            resident: _,
            slept: _,
            live_arms: _,
            arm_facts: _,
            discriminants: _,
            flags: _,
        } = self;
        arg.node.delete(ctx);
        for (pat, arm) in arms {
            arm.delete(ctx);
            pat.delete(ctx);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self {
            selected,
            arg,
            arms,
            typ: _,
            spec: _,
            consulted_guard_mask: _,
            resident: _,
            slept,
            live_arms,
            arm_facts,
            discriminants: _,
            flags,
        } = self;
        slept.set();
        if let Some(facts) = arm_facts.as_mut()
            && !mem::replace(&mut facts.asleep, true)
            && *live_arms
        {
            ctx.event.learned = true;
        }
        if !seq_world(*flags)
            && let Some(i) = *selected
        {
            set_arm_dormant(&arms[i], true);
        }
        let stopped = wake::stopped(ctx);
        let mut tracked = arm_facts.as_mut().and_then(|f| f.tracked.as_mut());
        if let Some(tracked) = &mut tracked {
            tracked.all_fell_asleep(stopped);
        }
        arg.sleep(ctx);
        for (i, (pat, body)) in arms.iter_mut().enumerate() {
            let since = tracked.as_ref().map_or(stopped, |t| t.unseen(i).min(stopped));
            wake::asleep_since(since, || body.sleep(ctx));
            if let Some(n) = &mut pat.guard {
                n.sleep(ctx)
            }
        }
        if let Some(tracked) = tracked {
            tracked.recollect(ctx, |i, r| consumer_refs(arms, i, r))
        }
    }

    fn refs(&self, refs: &mut Refs) {
        let Self {
            selected,
            arg,
            arms,
            typ: _,
            spec: _,
            consulted_guard_mask,
            resident: _,
            slept: _,
            live_arms,
            arm_facts,
            discriminants: _,
            flags: _,
        } = self;
        arg.node.refs(refs);
        if wake::external_refs()
            && *live_arms
            && arm_facts.as_ref().is_some_and(|f| !f.asleep)
            && !refs.seeks_binding()
        {
            for (i, arm) in arms.iter().enumerate() {
                if consulted_guard_mask.get(i) {
                    guard_refs(&arm.0, refs);
                }
            }
            if let Some(i) = *selected {
                arm_refs(&arms[i], refs);
            }
            return;
        }
        for (i, arm) in arms.iter().enumerate() {
            let mut sought = false;
            if refs.seeks_binding() {
                arm.0.structure_predicate.ids(&mut |id| sought |= refs.seeks(id))
            }
            if sought {
                let by = BoundBy::Pattern { arm: i };
                refs.sought(self.spec.clone(), by, None, self.holds(), |r| {
                    arg.node.refs(r)
                })
            }
            arm_refs(arm, refs);
            if let Some(n) = &arm.0.guard {
                n.node.refs(refs);
            }
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.check_by_bounds(ctx)?;
        if self.flags.intersects(CFlag::SeqStep | CFlag::RunEvent) {
            return Ok(());
        }
        for (_, n) in &self.arms {
            warn_constant_action(ctx, self.flags, n, ActionContext::Arm)?;
        }
        if !self.flags.contains(CFlag::InArm) {
            warn_stale_consumers(ctx, self, &IntSet::default())?;
        }
        if let ExprKind::Select(se) = &self.spec.kind {
            for (_, body) in se.arms.iter() {
                warn_triggerless_seq(ctx, self.flags, body, ActionContext::Arm)?;
            }
        }
        Ok(())
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        match types.aux(self.spec.id) {
            Some(rows) => self.typecheck0_rows(ctx, types, &rows),
            // a select its definition's check left no row (an id two nodes
            // share) is checked as a program's are, in a check of its own
            None => {
                let mut check = bounds::Check::begin_elaboration();
                let zmark = check.began().then(|| crate::ZonkMark::begin(ctx));
                let res = self.check_by_bounds(ctx).and_then(|()| check.end(&ctx.env));
                match res {
                    Ok(()) => {
                        if let Some(zmark) = zmark {
                            let mut memo = crate::typ::ZonkMemo::input_end();
                            self.zonk_types(&mut memo);
                            self.for_each_child_mut(&mut |c| c.zonk(&mut memo));
                            zmark.zonk(ctx, &mut memo);
                        }
                        Ok(())
                    }
                    Err(e) => {
                        bounds::freeze_err(&e);
                        if let Some(zmark) = zmark {
                            zmark.discard(ctx);
                        }
                        Err(e)
                    }
                }
            }
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.arg.node.typecheck1(ctx)?;
        // the check decided what reaches each arm after the patterns were
        // built: they take their places from what the arm tests for now
        for (pat, n) in self.arms.iter_mut() {
            let tested = match pat.explicit_type_predicate {
                true => bounds::written_test(&pat.type_predicate),
                false => pat.type_predicate.resolve_tvars(),
            };
            let realign_typ = match pat.explicit_type_predicate {
                true => pat
                    .narrowed_reach
                    .as_ref()
                    .map(Type::resolve_tvars)
                    .filter(|t| {
                        !t.is_uninhabited()
                            && !matches!(
                                t,
                                Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_)
                            )
                    })
                    .unwrap_or_else(|| tested.clone()),
                false => tested.clone(),
            };
            if !realign_typ.is_uninhabited() {
                wrap!(n, pat.structure_predicate.realign_decided(&ctx.env, &realign_typ))?
            }
            pat.type_predicate = tested
        }
        for (pat, n) in self.arms.iter_mut() {
            if pat.explicit_type_predicate
                && let Some(t) = pat.type_predicate.blind_bottoms()
            {
                pat.type_predicate = t
            }
            if let Some(guard) = &mut pat.guard {
                guard.node.typecheck1(ctx)?;
            }
            wrap!(n, n.typecheck1(ctx))?;
        }
        self.live_arms = arms_read_live(
            &ctx.env,
            |name| ctx.builtin_effect(name),
            self.flags,
            &self.arms,
        );
        Ok(())
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        for (pat, _) in self.arms.iter_mut() {
            pat.zonk(memo);
        }
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Select(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.live_arms {
            bail!(
                "a seq step's select reading live arm inputs tracks active arms in the \
                 node-walk"
            );
        }
        emit_select_node(cx, self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // Reached only when no enclosing region fused this select whole.
        // The scrutinee, each guard and each arm body get their own
        // region passes; constant bodies are skipped.
        fusion::fuse(&mut self.arg.node, ctx)?;
        for (pat, body) in self.arms.iter_mut() {
            if let Some(g) = &mut pat.guard {
                if !matches!(g.node.view(), NodeView::Constant(_)) {
                    fusion::fuse(&mut g.node, ctx)?;
                }
            }
            if !matches!(body.view(), NodeView::Constant(_)) {
                fusion::fuse(body, ctx)?;
            }
        }
        Ok(None)
    }
}

impl Select {
    /// The check by bounds: the select is one use of its scrutinee. Each
    /// arm's guard and body are checked with the pattern's names as cells,
    /// and the solver routes each type that reaches the scrutinee down the
    /// arms, to those cells.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.arg.node, self.arg.node.typecheck0(ctx))?;
        let bool = Type::Primitive(Typ::Bool.into());
        let mut arms = Vec::with_capacity(self.arms.len());
        for (pat, n) in self.arms.iter_mut() {
            let inner = wrap!(n, pat.structure_predicate.by_bounds(ctx))?;
            let arm = match pat.explicit_type_predicate {
                true => {
                    crate::defer_written_names(ctx, &pat.type_predicate, &self.spec)?;
                    let whole = TVar::default();
                    let test = &pat.type_predicate;
                    wrap!(n, solving(|s| s.tested(&ctx.env, test, inner, whole)))?
                }
                false => inner,
            };
            // what reaches the arm is what its pattern is run against: an
            // arm with no test of its own tests for it

            let reach = TVar::default();
            solving(|s| s.track(&reach));
            match pat.explicit_type_predicate {
                true => pat.narrowed_reach = Some(Type::TVar(reach.clone())),
                false => pat.type_predicate = Type::TVar(reach.clone()),
            }
            let arm = bounds::Pat::Whole(reach, Box::new(arm));
            if let Some(guard) = &mut pat.guard {
                wrap!(guard.node, guard.node.typecheck0(ctx))?;
                wrap!(guard.node, bool.check_contains(&ctx.env, guard.node.typ()))?
            }
            wrap!(n, n.typecheck0(ctx))?;
            wrap!(n, self.typ.check_contains(&ctx.env, n.typ()))?;
            arms.push(Arm { pat: arm, guarded: pat.guard.is_some() })
        }
        let at = self.arg.node.spec().pos;
        let at = format_compact!("{}:{}", at.line, at.column);
        // with no arm that admits everything, the arms' tests bound a
        // scrutinee nothing has decided from above
        let scrut = self.arg.node.typ().clone();
        if scrut.with_deref(|t| t.is_none())
            && let Some(most) = bounds::admitted(&arms)
        {
            // a value that has reached the scrutinee already and no arm
            // admits is a missing case, unless a written test takes it by
            // its runtime form
            let by_form = || {
                let stands = bounds::standing_whole(&scrut);
                let members = match &stands {
                    Type::Set(ms) => &ms[..],
                    t => std::slice::from_ref(t),
                };
                let decided = |m: &&Type| bounds::var_addrs_in(m).is_empty();
                let tests = self.arms.iter().filter(|(p, _)| p.explicit_type_predicate);
                tests.map(|(p, _)| &p.type_predicate).find_map(|written| {
                    let test = bounds::written_test(written);
                    let taken =
                        members.iter().filter(decided).find_map(|m| {
                            match test.contains(&ctx.env, m) {
                                Ok(false) => test.test_rep_collision(&ctx.env, m),
                                _ => None,
                            }
                        })?;
                    Some(taken.untold(&format_compact!("the test {written}")))
                })
            };
            // CR claude for claude: [bug/medium] This names the scrutinee's whole type
            // as what nothing matches, covered cases included. A select over a call's
            // result, an unannotated `let` of a value, or in a seq step takes this
            // path, so ``select f(`A(1)) { `A(n) => n, `B => 1 }`` over ``[`A(i64), `B,
            // `C]`` says ``nothing matches [`A(i64), `B, `C]``, and the same select
            // over an annotated binding says ``nothing matches `C``. Name only the
            // members `most` does not hold, or let the routing refuse it with
            // `Rem::format_missing`. probe:
            // design/review-2026-12-26/repro/x-diagnostics-missing-names-all.sh
            // (x-diagnostics-07)
            let missing = |e: anyhow::Error| match e.downcast_ref::<TypeMismatch>() {
                Some(m) => {
                    anyhow!("missing match cases: nothing matches {} ({at})", m.actual())
                }
                None => e,
            };
            let bound = most
                .check_contains(&ctx.env, &scrut)
                .map_err(|e| by_form().unwrap_or_else(|| missing(e)));
            wrap!(self.arg.node, bound)?
        }
        // an arm is named by the type it tests for, an abstract one by its
        // name, or by its pattern
        let written: Arc<[ArcStr]> = match &self.spec.kind {
            ExprKind::Select(se) => {
                let named = |((p, _), (compiled, _)): (
                    &(Pattern, Expr),
                    &(PatternNode, Node),
                )|
                 -> ArcStr {
                    let text = match compiled.explicit_type_predicate {
                        true => match &compiled.type_predicate {
                            t @ Type::Ref(_) => match t.lookup_ref_peek(&ctx.env) {
                                Ok(a @ Type::Abstract { .. }) => format_compact!("{a}"),
                                _ => format_compact!("{t}"),
                            },
                            t => format_compact!("{t}"),
                        },
                        false => format_compact!("{}", p.structure_predicate),
                    };
                    text.as_str().into()
                };
                Arc::from_iter(se.arms.iter().zip(self.arms.iter()).map(named))
            }
            _ => Arc::from_iter([]),
        };
        let sites: Arc<[Expr]> = match &self.spec.kind {
            ExprKind::Select(se) => {
                Arc::from_iter(se.arms.iter().map(|(p, body)| pattern_site(p, body)))
            }
            _ => Arc::from_iter([]),
        };
        wrap!(
            self,
            solving(|s| {
                let id = s.select(arms, at.as_str().into());
                s.name_arms(id, written, sites);
                s.watch(&ctx.env, &scrut, Use::Select(id))
            })
        )
    }

    /// What the check derived for the arms ([`super::lambda::DefTable`]):
    /// each arm's completed predicate, then the types of its pattern's
    /// binds in [`StructPatternNode::ids`] order.
    pub(crate) fn aux_types(&self, env: &Env) -> Box<[Type]> {
        let mut out = Vec::new();
        for (pat, _) in self.arms.iter() {
            out.push(pat.type_predicate.clone());
            if pat.explicit_type_predicate {
                out.push(pat.narrowed_reach.clone().unwrap_or(Type::Bottom));
            }
            pat.structure_predicate.ids(&mut |id| {
                out.push(env.by_id.get(&id).map_or(Type::Bottom, |b| b.typ.clone()))
            });
        }
        out.into_boxed_slice()
    }

    /// An instance's typecheck from the rows its definition's check
    /// recorded: the arms' predicates and binds are read, not narrowed.
    fn typecheck0_rows(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
        rows: &[Type],
    ) -> Result<()> {
        wrap!(self.arg.node, self.arg.node.typecheck0_instance(ctx, types))?;
        let mut rows = rows.iter();
        for (pat, n) in self.arms.iter_mut() {
            let tp = rows.next().ok_or_else(|| anyhow!("BUG: a select row short"))?;
            match pat.explicit_type_predicate {
                // the type test reads the names it writes at run time, where
                // the body's typedefs are gone: resolve them here
                true => {
                    if let Some(nt) = pat.type_predicate.apply_row(tp) {
                        pat.type_predicate = nt;
                    }
                    pat.type_predicate.seed_refs(&ctx.env);
                    let nr =
                        rows.next().ok_or_else(|| anyhow!("BUG: a select row short"))?;
                    pat.narrowed_reach = Some(nr.clone());
                }
                // the row is what reached the arm, which says nothing of
                // positions: each bind takes its own row, and the pattern
                // its places from the decided type, in typecheck1
                false => pat.type_predicate = tp.clone(),
            }
            let mut ids: SmallVec<[BindId; 4]> = SmallVec::new();
            pat.structure_predicate.ids(&mut |id| ids.push(id));
            for id in ids {
                let row =
                    rows.next().ok_or_else(|| anyhow!("BUG: a select row short"))?;
                let nt = ctx
                    .env
                    .by_id
                    .get(&id)
                    .and_then(|b| b.typ.apply_row(row))
                    .unwrap_or_else(|| row.clone());
                ctx.env.retype(id, nt);
            }
            if let Some(guard) = &mut pat.guard {
                wrap!(guard.node, guard.node.typecheck0_instance(ctx, types))?;
            }
            wrap!(n, n.typecheck0_instance(ctx, types))?;
        }
        self.discriminants = types.arm_discriminants(
            self.spec.id,
            self.arg.node.spec().id,
            self.arms.len(),
        );
        let rtypes: LPooled<Vec<&Type>> =
            self.arms.iter().map(|(_, n)| n.typ()).collect();
        self.typ = Type::union(&ctx.env, &rtypes)?;
        Ok(())
    }
}

#[cfg(test)]
#[path = "select_test.rs"]
mod test;
