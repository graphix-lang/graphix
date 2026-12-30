use super::{
    def::{Around, LambdaDef, written_tvars},
    elab_audit,
    gate::{method_value, picked_return},
    table::{DefTables, InstanceTypes},
};
use crate::{
    Apply, ApplyView, BindId, BindMode, CFlag, CompileCtx, ExecCtx, LambdaId,
    LambdaInstanceId, Node, NodeView, Notify, Refs, Scope, Tag, TagValue, TypArc, dbgenv,
    env::Lexical,
    explain::{Because, Explain},
    expr::{self, Arg, Expr, ExprId, Origin},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, adapt_call_result},
    },
    image::{self, ImageBuf, lexical_decode, lexical_encode, nodes::decode_node},
    node::{
        VarRead, WakeBit,
        callsite::{CallSite, Feeds, QuietAtRoot, publish_production},
        collection::CollectionIntrinsic,
        compiler::compile_sink,
        delivered_view,
        pattern::{Holder, StructPatternNode, rigid_refusal},
        read_var_by,
    },
    profile::{self, Phase},
    prune::{BoundaryRef, Reader},
    typ::{FnArgType, FnType, Type, bounds, tvar::current_level},
    wrap,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::{mem, sync::Arc as SArc};
use triomphe::Arc;

/// One runtime activation-budget charge (`stack::activation_born`), released
/// on `delete` or if dropped while that runtime's cycle is still active.
#[derive(Debug)]
pub(super) struct ActivationCharge(Option<crate::stack::ControlId>);

impl ActivationCharge {
    pub(super) fn born() -> Self {
        Self(crate::stack::activation_born())
    }

    pub(super) fn none() -> Self {
        Self(None)
    }

    pub(super) fn release(&mut self, control: &Arc<crate::Control>) {
        if self.0.take() == Some(control.id()) {
            control.activation_died();
        }
    }
}

impl Drop for ActivationCharge {
    fn drop(&mut self) {
        if let Some(id) = self.0.take() {
            crate::stack::with_current_control(|c| {
                if let Some(c) = c
                    && c.id() == id
                {
                    c.activation_died();
                }
            });
        }
    }
}

/// A call-site instance of a Graphix lambda, produced by
/// [`LambdaDef::init`] when a `CallSite` resolves to it (lazily at
/// runtime or statically in `typecheck1`). Fusion reaches the body
/// through [`ApplyView::Lambda`].
#[derive(Debug)]
pub struct GXLambda {
    slept: WakeBit,
    id: LambdaId,
    instance_id: LambdaInstanceId,
    args: Box<[StructPatternNode]>,
    pub(super) body: Node,
    typ: TypArc<FnType>,
    /// How the body calls itself ([`SelfCall`]), when it does.
    self_call: Mutex<Option<SelfCall>>,
    /// The dispatch's return slot, lent to the owning `CallSite`.
    resident: TagValue,
    /// `true` until the first dispatch, which seeds the fresh formal
    /// ids' value channel from the args' quiet productions; true in an
    /// image, which is written before any cycle.
    first_dispatch: bool,
    /// The def-side lexical env the body was compiled under. The body
    /// typechecks under it too: the caller's env, which drives the
    /// checks, may lack the defining module's private typedefs.
    pub(super) env: Lexical,
    typing: Typing,
    /// The runtime this activation counts against, when a cycle bound it
    /// (`stack::activation_born`).
    charged: ActivationCharge,
    /// Call-clock event variable published on each firing dispatch when this
    /// instance is invoked within the `on` block that defined it and contains
    /// call-clocked derefs (`ON_DEREF`).
    on_call: Option<BindId>,
    /// Enclosing `on`-latched lambda's call-clock binding and this call's
    /// top id, forwarded into `on_call` so nested constant-arg lambdas also
    /// fire on their enclosing lambda's calls.
    outer_on_call: Option<(BindId, ExprId)>,
    /// Foreign `on`-block captures masked to `Tag::MOVED` during updates.
    quiet: Option<Box<QuietState>>,
}

/// Foreign `on`-block captures masked to `Tag::MOVED` during body updates,
/// boxed on [`GXLambda`] so lambdas outside `on` blocks pay one null pointer.
#[derive(Debug)]
struct QuietState {
    captures: Box<[BindId]>,
    on: Option<(Option<crate::scope::OnScope>, Option<crate::scope::OnScope>)>,
}

// CR claude for claude: [bug/high] The fix for (rev1230-04) and (rev1230-11) hides the
// fires of a block's own bindings from a function written in the block and called
// elsewhere. That was my suggestion there, and it breaks more than it mends. (1) A
// `seq` step that calls such a function never gets an answer: `on click { save(#label:
// doc, click, || sys::fs::write_all(#path: path, doc)) }`, where `save` runs a `seqq`,
// stops after `saving a` and never writes the file, and `let r = f(open)` in a step can
// give the last run's value with no sign of it. a09a539e8 is right. A step issues its
// call by firing the captures, and the mask undoes that. (2) The engines disagree where
// the call is inside a loop: the mask is asked about by `CallSite` and `GXLambda` but
// not by `FoldQ` and `MapQ`. (3) `live(v)` of a block's local is no longer live in a
// function of a nested `on`. (4) What is hidden depends on spelling: `let d = k * 10`
// is, `let d = ten(k)`, a name bound by a select arm, or a capture read inside a `fold`
// is not. (5) A loop calling such a function loses native code, 0.2 s to 3.1 s, and
// `#[native]` on it is refused. (D110) asks for the rule. I would drop the mask: a
// function written in a block is then a function like any other, whose captures are
// live where it is called. Tried by making this return nothing: all five are gone,
// every spelling of (rev1229-08) agrees, and the probes of (rev1230-04) and
// (rev1230-11) stay right. probe:
// design/review-2026-12-26/repro/rev1231-04-on-callback-in-seq-never-acts.gx,
// rev1231-04-on-seq-step-call-stalls-or-is-stale.gx,
// rev1231-04-on-engines-differ-in-a-loop.gx, rev1231-04-on-live-local-lost.gx,
// rev1231-04-on-quiet-depends-on-spelling.gx,
// rev1231-04-on-outer-lambda-loses-native.gx (rev1231-04)
// 2026-12-29 gemini: Eric ruled (2026-12-29, D110): (a) hide nothing; drop the
// quiet-capture mask so a function written in an on block behaves like any other
// function whose captures are live where it is called.
/// External captures in `refs` that are strictly clocked by a foreign `on`
/// block (not `call_on`).
pub(in crate::node) fn collect_quiet_captures(
    def_on: Option<&crate::scope::OnScope>,
    call_on: Option<&crate::scope::OnScope>,
    refs: &Refs,
) -> Box<[BindId]> {
    let mut foreign: LPooled<Vec<BindId>> = LPooled::take();
    let mut cur = def_on.cloned();
    while let Some(os) = cur {
        if !call_on.is_some_and(|a| a.same(&os)) {
            os.extend_quiet(&mut foreign);
        }
        cur = os.parent();
    }
    if foreign.is_empty() {
        return Box::default();
    }
    foreign.sort_unstable();
    foreign.dedup();
    let mut out: LPooled<Vec<BindId>> = LPooled::take();
    refs.with_refs(|id| {
        if !refs.bound.contains(&id) && foreign.binary_search(&id).is_ok() {
            out.push(id);
        }
    });
    out.sort_unstable();
    out.dedup();
    out.drain(..).collect()
}

fn quiet_moved(tv: &TagValue) -> TagValue {
    match tv.tag().is_bottom() {
        true => TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true)),
        false => TagValue::tagged(tv.value_cloned(), Tag::MOVED),
    }
}

#[cold]
#[inline(never)]
fn mask_quiet_captures(
    ctx: &mut ExecCtx<'_>,
    ids: &[BindId],
) -> LPooled<Vec<(BindId, crate::branch::Prior<TagValue>)>> {
    let cycle = ctx.rt.cycle();
    let mut saved: LPooled<Vec<(BindId, crate::branch::Prior<TagValue>)>> =
        LPooled::take();
    for &id in ids {
        let quiet = if let Some(tv) = ctx.event.variables.get(&id) {
            tv.tag().triggers().then(|| quiet_moved(tv))
        } else {
            let var = ctx.event.variables.var_of(id);
            let same_cycle = ctx.rt.store_get_var(var).and_then(|(tv, stamp)| {
                (stamp.delivered_in(cycle) && tv.tag().triggers())
                    .then(|| quiet_moved(tv))
            });
            same_cycle.or_else(|| {
                let late = ctx.event.late.as_ref()?;
                let _ = late.get(&var.id())?;
                let (tv, _) = ctx.rt.store_get_var(var)?;
                Some(quiet_moved(tv))
            })
        };
        if let Some(qtv) = quiet {
            let prior = ctx.event.variables.put(id, qtv);
            saved.push((id, prior));
        }
    }
    saved
}

#[cold]
#[inline(never)]
fn restore_quiet_captures(
    ctx: &mut ExecCtx<'_>,
    mut saved: LPooled<Vec<(BindId, crate::branch::Prior<TagValue>)>>,
) {
    for (id, prior) in saved.drain(..).rev() {
        ctx.event.variables.put_back(id, prior);
    }
}

#[cold]
#[inline(never)]
fn with_quiet_captures_slow<R>(
    ctx: &mut ExecCtx<'_>,
    ids: &[BindId],
    f: impl FnOnce(&mut ExecCtx<'_>) -> R,
) -> R {
    let saved = mask_quiet_captures(ctx, ids);
    let res = f(ctx);
    restore_quiet_captures(ctx, saved);
    res
}

/// Run `f` with any triggering deliveries of `ids` masked to `Tag::MOVED`
/// in `ctx.event.variables`, restoring the overlay afterward.
#[inline]
pub(in crate::node) fn with_quiet_captures<R>(
    ctx: &mut ExecCtx<'_>,
    ids: &[BindId],
    f: impl FnOnce(&mut ExecCtx<'_>) -> R,
) -> R {
    if ids.is_empty() { f(ctx) } else { with_quiet_captures_slow(ctx, ids, f) }
}

/// Whether `e`, a lambda's body (or default), may run a clocked deref on a
/// call clock: a marked deref directly, a call (which may invoke a helper or
/// callback that reads through a reference), or a nested block whose trigger
/// does.
pub(in crate::node) fn call_clocked(e: &Expr) -> bool {
    crate::stack::ensure_sufficient(|| match &e.kind {
        expr::ExprKind::Module { .. } | expr::ExprKind::Live(_) => false,
        expr::ExprKind::Seq(s) => {
            s.trigger.as_ref().is_some_and(|t| call_clocked(t.expr()))
        }
        expr::ExprKind::Apply(_) => true,
        expr::ExprKind::Deref(_)
            if e.dec.as_ref().is_some_and(|d| {
                d.attrs.iter().any(|a| {
                    a.name == expr::seq::ON_DEREF || a.name == expr::seq::ON_ARM_DEREF
                })
            }) =>
        {
            true
        }
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || call_clocked(c));
            found
        }
    })
}

/// Whether `t` mentions a function type anywhere in its visible structure
/// (expanding `Type::Ref` without mutating resolution cells).
fn type_mentions_fn(env: &crate::env::Env, t: &Type, depth: usize) -> bool {
    if depth == 0 {
        return true;
    }
    crate::stack::ensure_sufficient(|| {
        t.with_deref(|inner| match inner {
            Some(Type::Fn(_)) => true,
            Some(Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _)) => {
                ts.iter().any(|t| type_mentions_fn(env, t, depth - 1))
            }
            Some(Type::Struct(fs)) => {
                fs.iter().any(|(_, t, _)| type_mentions_fn(env, t, depth - 1))
            }
            Some(Type::Array(t) | Type::List(t) | Type::Error(t) | Type::ByRef(_, t)) => {
                type_mentions_fn(env, t, depth - 1)
            }
            Some(Type::Map(m)) => {
                type_mentions_fn(env, &m.key, depth - 1)
                    || type_mentions_fn(env, &m.value, depth - 1)
            }
            Some(r @ Type::Ref(_)) => match r.lookup_ref_peek(env) {
                Ok(expanded) => type_mentions_fn(env, &expanded, depth - 1),
                Err(_) => true,
            },
            Some(Type::Abstract { params, .. }) => {
                params.iter().any(|t| type_mentions_fn(env, t, depth - 1))
            }
            _ => false,
        })
    })
}

/// Whether `body` reads `clock` directly (through a deref or statically bound
/// callee) or holds a deferred call that may bind a clocked callback at runtime.
pub(in crate::node) fn keeps_call_clock(
    env: &crate::env::Env,
    body: &Node,
    clock: BindId,
) -> bool {
    let mut refs = Refs::default();
    body.refs(&mut refs);
    let mut used = false;
    refs.with_refs(|id| used |= id == clock);
    if used {
        return true;
    }
    fn has_deferred_call(env: &crate::env::Env, n: &Node) -> bool {
        crate::stack::ensure_sufficient(|| match n.view() {
            NodeView::CallSite(cs) => {
                if !cs.bound_statically() || cs.is_runtime_recursive() {
                    return true;
                }
                match cs.callee.apply().map(|a| (a.view(), a)) {
                    Some((ApplyView::Lambda(gxl), _))
                        if matches!(
                            gxl.body.view(),
                            NodeView::MapQ(_) | NodeView::FoldQ(_)
                        ) && loop_callback(&gxl.body).is_none() =>
                    {
                        return true;
                    }
                    Some((ApplyView::Opaque, _)) => return true,
                    Some((ApplyView::BuiltIn(_), a))
                        if a.typ()
                            .args
                            .iter()
                            .any(|arg| type_mentions_fn(env, &arg.typ, 16)) =>
                    {
                        return true;
                    }
                    _ => (),
                }
                let mut found = false;
                n.for_each_child(&mut |c| found = found || has_deferred_call(env, c));
                found
            }
            NodeView::Lambda(_) => false,
            _ => {
                let mut found = false;
                n.for_each_child(&mut |c| found = found || has_deferred_call(env, c));
                found
            }
        })
    }
    has_deferred_call(env, body)
}

impl GXLambda {
    /// The index of the parameter whose pattern binds an id `sought`
    /// holds for.
    pub(crate) fn param(&self, sought: impl Fn(BindId) -> bool) -> Option<usize> {
        self.args.iter().position(|pat| {
            let mut binds = false;
            pat.ids(&mut |id| binds |= sought(id));
            binds
        })
    }

    /// Why the body has no value. Its parameters are the call's to
    /// account for.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        for pat in self.args.iter() {
            pat.ids(&mut |id| cx.param(id))
        }
        cx.explain(&self.body, out)
    }
}

/// How an instance's check types its body.
#[derive(Debug)]
pub(crate) enum Typing {
    /// It is its definition's check, which checks the body.
    Definition,
    /// From the definition's check, substituted by the instance's
    /// signature: the definition's tables and signature.
    Substituted(SArc<DefTables>, TypArc<FnType>),
    /// Like [`Self::Substituted`], carrying the construction's substitution
    /// map consumed by the first check.
    Prepared(Box<(SArc<DefTables>, TypArc<FnType>, InstanceTypes)>),
    /// Restored from an image, written after its check.
    Restored,
}

/// The callback instance whose body the collection loop at `node` (a
/// collection-bodied lambda's body) runs, which a fused loop emits inline.
pub(crate) fn loop_callback(node: &Node) -> Option<&GXLambda> {
    match node.view() {
        NodeView::MapQ(map) => map.callback(),
        NodeView::FoldQ(fold) => fold.callback(),
        _ => None,
    }
}

impl GXLambda {
    /// The definition's id, shared by every instance of it.
    pub fn id(&self) -> LambdaId {
        self.id
    }

    pub fn instance_id(&self) -> LambdaInstanceId {
        self.instance_id
    }

    /// The compiled body.
    pub fn body(&self) -> &Node {
        &self.body
    }

    pub(crate) fn body_mut(&mut self) -> &mut Node {
        &mut self.body
    }

    /// The walk-pruning boundary around the body.
    pub(crate) fn body_boundary(&self) -> Option<&BoundaryRef> {
        self.body.as_prune().map(|p| p.boundary_ref())
    }

    /// The enclosing lambda's call clock and its reader, in the body's
    /// boundary: a collection skips a slot when that boundary alone is clean.
    fn outer_clock_reader(&self) -> Option<(BindId, Reader)> {
        let (id, root) = self.outer_on_call?;
        let boundary = self.body_boundary().cloned();
        Some((id, Reader { root, boundary, late: true, read: None }))
    }

    /// The callback instance of a collection-bodied lambda, whose body a
    /// fused loop emits inline.
    pub(crate) fn inline_callback(&self) -> Option<&GXLambda> {
        loop_callback(&self.body)
    }

    fn quiet_captures(&self) -> &[BindId] {
        self.quiet.as_deref().map_or(&[], |q| &q.captures)
    }

    /// Whether this instance masks foreign `on`-block captures during updates.
    pub(crate) fn has_quiet_captures(&self) -> bool {
        !self.quiet_captures().is_empty()
    }

    /// Argument-binding patterns, parallel to `self.typ().args`.
    pub fn args(&self) -> &[StructPatternNode] {
        &self.args
    }

    /// This instance's resolved `FnType` (same as `Apply::typ()`).
    pub fn typ(&self) -> &TypArc<FnType> {
        &self.typ
    }

    /// The tail-loop gate (see the `self_call` field).
    pub fn tail_loop(&self) -> bool {
        self.self_call.lock().is_some_and(|s| s.tail_loop)
    }

    /// The binding the body calls itself through.
    pub fn self_bind(&self) -> Option<BindId> {
        self.self_call.lock().map(|s| s.bind)
    }

    /// Set how the body calls itself; `&self` so analysis can mark
    /// through a shared `&Node`.
    pub fn set_self_call(&self, call: Option<SelfCall>) {
        *self.self_call.lock() = call;
    }
}

/// How an instance's body calls itself: through `bind`, and as one native
/// loop when `tail_loop` (its self-calls are tails over loop-able
/// formals; set by `analysis::analyze`, the JIT emits the loop and the
/// node-walk dispatches every call).
#[derive(Debug, Clone, Copy, netidx_derive::Pack)]
pub struct SelfCall {
    pub bind: BindId,
    pub tail_loop: bool,
}

impl GXLambda {
    /// The types an instance takes from its definition's check; `None`
    /// for the definition's own check, which checks the body. An
    /// instance its definition's check cannot type is a compiler bug.
    fn instance_types(&mut self, ctx: &CompileCtx) -> Result<Option<InstanceTypes>> {
        self.typing.take_instance_types(ctx, self.id, &self.typ)
    }
}

impl Typing {
    fn take_instance_types(
        &mut self,
        ctx: &CompileCtx,
        id: LambdaId,
        typ: &TypArc<FnType>,
    ) -> Result<Option<InstanceTypes>> {
        if matches!(self, Typing::Prepared(_)) {
            let Typing::Prepared(b) = mem::replace(self, Typing::Definition) else {
                unreachable!()
            };
            let (table, def, types) = *b;
            *self = Typing::Substituted(table, def);
            return Ok(Some(types));
        }
        self.instance_types(ctx, id, typ)
    }

    fn instance_types(
        &self,
        ctx: &CompileCtx,
        id: LambdaId,
        typ: &TypArc<FnType>,
    ) -> Result<Option<InstanceTypes>> {
        let (table, def) = match self {
            Typing::Definition => return Ok(None),
            Typing::Restored => {
                bail!("a restored instance of {:?} is checked again", id)
            }
            Typing::Prepared(b) => return Ok(Some(b.2.clone())),
            Typing::Substituted(table, def) => (table, def),
        };
        let Some(tables) = table.get() else {
            bail!("an instance of {:?}, whose definition's check recorded no types", id)
        };
        // CR claude for claude: [bug/medium] The instance's signature is solved in the
        // definition's saved environment, but its types come from the call site, which
        // can name a module compiled after the definition. Where the check never filled
        // that name's resolution cell it is undefined here, so a program `--check`
        // accepts is refused by the build, with a message that says nothing of the
        // module. The annotation need not stand above the `mod`: with `let id = |x| x`
        // in `lib` and `type N = {x: i64}` in `a`, `mod lib; mod a; let g: fn(x: a::N)
        // -> a::N = lib::id; g({x: 1})` is refused and runs with the two `mod`s
        // swapped; `let f: fn(x: a::N) -> a::N = |x| x; mod a; f("s")` is refused too.
        // A build of 12-16 ran both. Fill the names the signature carries where the
        // call stands, before solving in the definition's environment
        // (`check_and_fuse_inner` seeds only typedef bodies before `typecheck1`, and
        // `seed_node_types` runs after it); refusing the annotation at the check would
        // refuse the first program, which is in order. probe:
        // design/review-2026-12-26/repro/x-scoping-fn-annotation-above-mod.sh
        // (x-scoping-04)
        match InstanceTypes::new(ctx, tables.clone(), def, typ) {
            Some(types) => Ok(Some(types)),
            None => crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
                bail!("an instance at {} of a definition typed {def}", typ)
            }),
        }
    }
}

impl Apply for GXLambda {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.id.encode(buf)?;
        self.instance_id.encode(buf)?;
        image::slice_encode(&self.args, buf)?;
        self.typ.encode(buf)?;
        self.body.image_encode(buf)?;
        self.self_call.lock().encode(buf)?;
        lexical_encode(&self.env, buf)?;
        self.on_call.encode(buf)?;
        self.outer_on_call.encode(buf)?;
        image::slice_encode(self.quiet_captures(), buf)
    }

    fn view(&self) -> ApplyView<'_> {
        ApplyView::Lambda(self)
    }

    fn for_each_body_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.body)
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        if let Some(z) = self.typ.zonk_with(memo) {
            self.typ = TypArc::new(z);
        }
        for pat in self.args.iter_mut() {
            pat.zonk(memo);
        }
        self.body.zonk(memo);
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let woke = self.slept.take();
        let first = mem::replace(&mut self.first_dispatch, false);
        // the formals' value channel seeds from a quiet arg production on
        // the first dispatch and after a wake
        let root = if first || woke || ctx.event.reborn() {
            QuietAtRoot::Stand
        } else {
            QuietAtRoot::Skip
        };
        let mut call_tag: Option<Tag> = None;
        for (arg, pat) in from.iter_mut().zip(&self.args) {
            let tv = arg.update(ctx);
            if tv.is_fired() {
                let t = tv.tag();
                call_tag = Some(match call_tag {
                    Some(prev) => prev.join(t),
                    None => t,
                });
            }
            publish_production(ctx, Feeds::Pattern(pat), tv, root);
        }
        if let Some(clock_id) = self.on_call {
            let mut outer_stamp = None;
            if let Some((outer_id, tid)) = self.outer_on_call {
                match read_var_by(ctx, &outer_id, tid, None) {
                    Some(VarRead::Late(tv)) if tv.tag().is_fired() => {
                        let t = tv.tag();
                        call_tag = Some(match call_tag {
                            Some(prev) => prev.join(t),
                            None => t,
                        });
                    }
                    Some(VarRead::Delivered(tv)) => {
                        let t = delivered_view(ctx.event, tv).tag();
                        if t.is_fired() {
                            call_tag = Some(match call_tag {
                                Some(prev) => prev.join(t),
                                None => t,
                            });
                        }
                    }
                    Some(VarRead::Standing((_, stamp))) => {
                        outer_stamp = stamp.cycle();
                    }
                    Some(VarRead::Late(_)) | None => (),
                }
            }
            if let Some(t) = ctx.active_call.reinvoke() {
                call_tag = Some(call_tag.map_or(t, |prev| prev.join(t)));
            }
            let tag = call_tag.or_else(|| {
                (self.args.is_empty() && ctx.event.born())
                    .then_some(Tag::FIRED.caught_up_if(ctx.event.caught_up_birth()))
            });
            if let Some(tag) = tag {
                ctx.deliver(clock_id, TagValue::tagged(Value::Null, tag), Notify::Walk);
            } else if (woke || ctx.event.wake())
                && let Some(outer_cyc) = outer_stamp
            {
                let own_cyc =
                    ctx.rt.store_get(&clock_id).and_then(|(_, stamp)| stamp.cycle());
                if own_cyc.is_none_or(|c| outer_cyc > c) {
                    ctx.stand(clock_id, TagValue::tagged(Value::Null, Tag::MOVED));
                }
            }
        }
        // an interrupted dispatch is not a bottom: it rides its last result
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        // a collection intrinsic is part of its call site
        let flags = match self.body.view() {
            NodeView::MapQ(_) | NodeView::FoldQ(_) => ctx.fork,
            _ => ctx.fork.body(),
        };
        let res = ctx.with_fork_flags(flags, |ctx| match self.quiet.as_deref() {
            Some(q) if !q.captures.is_empty() => {
                with_quiet_captures_slow(ctx, &q.captures, |ctx| {
                    self.body.update(ctx).clone()
                })
            }
            _ => self.body.update(ctx).clone(),
        });
        self.resident.set(res)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, args: &mut [Node]) -> Result<()> {
        let mut p = profile::phase(Phase::InstanceCheck);
        profile::instance(&mut p, self.instance_id, self.id, self.body.spec());
        elab_audit::enter();
        let res = (|| {
            // an instance's formals and return are its site's, which the
            // definition's check covers
            let types = self.instance_types(ctx)?;
            for (arg, FnArgType { typ, .. }) in args.iter_mut().zip(self.typ.args.iter())
            {
                wrap!(arg, arg.typecheck0(ctx))?;
                if types.is_none() {
                    wrap!(arg, typ.check_contains(&ctx.env, &arg.typ()))?;
                }
            }
            let env = self.env.clone();
            ctx.with_restored(env, |ctx| match types {
                Some(mut types) => {
                    types.take_formals(&mut ctx.env, &self.args)?;
                    wrap!(self.body, self.body.typecheck0_instance(ctx, &mut types))
                }
                None => {
                    wrap!(self.body, self.body.typecheck0(ctx))?;
                    let body = self.body.typ().clone();
                    let rtype = &self.typ.rtype;
                    let contain = rtype.check_contains(&ctx.env, &body).map_err(|e| {
                        let declared_return = ctx
                            .lambda_defs
                            .get(&self.id)
                            .and_then(|d| d.downcast_ref::<LambdaDef>())
                            .is_some_and(|d| {
                                method_value(&d.scope)
                                    || ctx.declared_returns.contains(&d.source)
                            });
                        match declared_return {
                            true => e,
                            false => picked_return(&ctx.env, rtype, &body, e),
                        }
                    });
                    wrap!(self.body, contain)
                }
            })
        })();
        elab_audit::leave(ctx.def_gate_depth, "typecheck0", self.body.spec(), &res);
        res?;
        profile::instance_signature(self.instance_id, &self.typ, || None);
        Ok(())
    }

    /// Drives the body's `typecheck1`; the driving `CallSite::typecheck1`
    /// already walked the args.
    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        let _elaboration = profile::elaboration(self.instance_id);
        // a formal taken apart was compiled by its own shape: it takes its
        // places from the signature now that is decided
        for (pat, at) in self.args.iter_mut().zip(self.typ.args.iter()) {
            if pat.single_bind_id().is_none() {
                pat.realign_decided(&ctx.env, &at.typ.resolve_tvars())?
            }
        }
        elab_audit::enter();
        let env = self.env.clone();
        let body = &mut self.body;
        let res = ctx.with_restored(env, |ctx| wrap!(body, body.typecheck1(ctx)));
        elab_audit::leave(ctx.def_gate_depth, "typecheck1", self.body.spec(), &res);
        if res.is_ok() {
            if let Some(clock) = self.on_call
                && !keeps_call_clock(&ctx.env, &self.body, clock)
            {
                if let Some((id, reader)) = self.outer_clock_reader() {
                    ctx.discard_reader(id, reader);
                }
                self.on_call = None;
                self.outer_on_call = None;
            }
            if let Some((def_on, call_on)) = self.quiet.as_mut().and_then(|q| q.on.take())
            {
                let mut refs = Refs::default();
                self.refs(&mut refs);
                let captures =
                    collect_quiet_captures(def_on.as_ref(), call_on.as_ref(), &refs);
                if captures.is_empty() {
                    self.quiet = None;
                } else if let Some(q) = self.quiet.as_mut() {
                    q.captures = captures;
                }
            }
        }
        res
    }

    fn emit_clif(
        &self,
        callsite: &CallSite,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if self.inline_callback().is_some_and(GXLambda::has_quiet_captures) {
            return Err(fusion::blocker(
                callsite.spec(),
                "collection callback quiets foreign on-block captures".into(),
            ));
        }
        let recursion =
            callsite.recursion_callback().or_else(|| callsite.shared_loop_callback(self));
        let res = match self.body.view() {
            NodeView::MapQ(map) => map.emit_clif_call(callsite, recursion, cx)?,
            NodeView::FoldQ(fold) => fold.emit_clif_call(callsite, recursion, cx)?,
            _ => None,
        };
        match res {
            Some(cv) => {
                Ok(Some(adapt_call_result(cx, callsite.typ(), &self.typ.rtype, cv)?))
            }
            None => Ok(None),
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        if dbgenv::gxdbg_instance_fusion() {
            let before = ctx.fusion.stats.failed.len();
            let fused_before = ctx.fusion.stats.fused;
            let r = fusion::fuse_instance_body(self, ctx);
            eprintln!(
                "INSTANCE-FUSION GXLambda::fuse id={:?} fused_delta={} new_failures:",
                self.id,
                ctx.fusion.stats.fused - fused_before
            );
            for failure in &ctx.fusion.stats.failed[before..] {
                eprintln!("  INSTANCE-FUSION-FAIL {:?}: {}", failure.id, failure.reason);
            }
            return r;
        }
        fusion::fuse_instance_body(self, ctx)
    }

    fn typ(&self) -> TypArc<FnType> {
        self.typ.clone()
    }

    fn refs(&self, refs: &mut Refs) {
        for pat in &self.args {
            pat.ids(&mut |id| {
                refs.bound.insert(id);
            })
        }
        if let Some(id) = self.on_call {
            refs.bound.insert(id);
        }
        if let Some((outer_id, _)) = self.outer_on_call {
            refs.read(outer_id);
        }
        self.body.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charged.release(&ctx.control);
        self.body.delete(ctx);
        if let Some(id) = self.on_call {
            ctx.rt.store_release(&id);
        }
        if let Some((id, reader)) = self.outer_clock_reader() {
            ctx.unref_reader(id, reader);
        }
        for n in &self.args {
            n.ids(&mut |id| {
                ctx.fn_forward_resolutions.remove(&id);
            });
            n.delete(ctx)
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        // a recursion shrinking one level does not shrink the external
        // calls it made
        crate::node::deselecting_arm(false, || self.body.sleep(ctx));
    }
}

impl GXLambda {
    #[allow(clippy::too_many_arguments)]
    fn with(
        id: LambdaId,
        instance_id: LambdaInstanceId,
        args: Box<[StructPatternNode]>,
        body: Node,
        typ: TypArc<FnType>,
        self_call: Option<SelfCall>,
        env: Lexical,
        typing: Typing,
        charged: ActivationCharge,
        on_call: Option<BindId>,
        outer_on_call: Option<(BindId, ExprId)>,
        quiet_captures: Box<[BindId]>,
    ) -> Self {
        Self {
            slept: WakeBit::default(),
            id,
            instance_id,
            args,
            body,
            typ,
            self_call: Mutex::new(self_call),
            resident: TagValue::phantom(),
            first_dispatch: true,
            env,
            typing,
            charged,
            on_call,
            outer_on_call,
            quiet: (!quiet_captures.is_empty())
                .then(|| Box::new(QuietState { captures: quiet_captures, on: None })),
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(in crate::node) fn new(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        id: LambdaId,
        typ: TypArc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        args: &[Node],
        scope: &Scope,
        tid: ExprId,
        body: Expr,
    ) -> Result<Self> {
        let origin = body.ori.clone();
        let instance_id = LambdaInstanceId::new();
        let (typing, types) = match typing {
            Typing::Prepared(b) => {
                let (table, def, types) = *b;
                // CR claude for claude: [bug/low] A debug build panics here on a valid
                // program, "InstanceTypes::copied succeeded but bounds::instance
                // failed": an instance at `fn(x: null) -> [i64, null, (i64, i64),
                // (null, null)]`, where the definition's type gives every member but
                // the bare `null`. The value is `(null, null)`, so the live copy's
                // type is wider than it need be, not wrong, and a release build prints
                // the right answer. The bare null comes from the arm `(a18, _) =>
                // x`, which a null does not reach. Not caused by
                // `contract_passthrough`: it stays with that function off. Found by
                // random programs, about 1 of 1,500; eaf5f7108 has it too. probe:
                // design/review-2026-12-26/repro/fix27-a-01-instance-audit.gx (fix27-a-01)
                #[cfg(debug_assertions)]
                if !typ.has_unbound() {
                    if let Err(e) = super::table::audit_derive(ctx, &def, &typ) {
                        panic!(
                            "BUG: InstanceTypes::copied succeeded but bounds::instance \
                             failed for {id:?}: {e:#}"
                        );
                    }
                }
                (Typing::Substituted(table, def), Some(types))
            }
            typing => {
                let mut p = profile::phase(Phase::InstanceCheck);
                profile::instance(&mut p, instance_id, id, &body);
                elab_audit::enter();
                let res = typing.instance_types(ctx, id, &typ);
                elab_audit::leave(ctx.def_gate_depth, "instance-signature", &body, &res);
                (typing, res?)
            }
        };
        // what a type the body writes names: the instance's variables,
        // under the definition's names
        let written = match (&types, &typing) {
            (Some(types), Typing::Substituted(_, def)) => {
                written_tvars(def, Some(&mut types.known.lock()))
            }
            _ => written_tvars(&typ, None),
        };
        let own = typ.clone();
        let def_on = ctx
            .lambda_defs
            .get(&id)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
            .and_then(|d| d.scope.dynamic.on_scope().cloned());
        let in_on = match def_on.as_ref() {
            None => scope.dynamic.on_scope().is_some(),
            Some(os) => scope.dynamic.has_on_scope(os),
        };
        let is_def = matches!(typing, Typing::Definition);
        let (on_call, outer_on_call, body_scope) = match (is_def, in_on) {
            (true, _) => (None, None, scope.with_on_call(None)),
            (false, true) => {
                let has_call = call_clocked(&body);
                let caller_clock = scope.dynamic.on_call();
                let (on_call, outer_on_call, body_call) = match (has_call, caller_clock) {
                    (false, _) => (None, None, caller_clock),
                    (true, outer) => {
                        let own_clock = BindId::new();
                        (Some(own_clock), outer.map(|o| (o, tid)), Some(own_clock))
                    }
                };
                (on_call, outer_on_call, scope.with_on_call(body_call))
            }
            (false, false) => (None, None, scope.without_on()),
        };
        let build = |ctx: &mut CompileCtx, _argpats: &[StructPatternNode]| {
            let outer = ctx.body.as_mut().map(|b| {
                let around = &b.around;
                let declared = match written.is_empty() {
                    true => around.declared.clone(),
                    false => {
                        around.declared.iter().chain(written.iter()).cloned().collect()
                    }
                };
                let instances = around.instances.iter().chain([&own]).cloned().collect();
                (
                    mem::replace(&mut b.types, types.clone()),
                    mem::replace(&mut b.around, Around { declared, instances }),
                )
            });
            let body = compile_sink(ctx, flags, body, &body_scope, tid);
            if let Some((types, around)) = outer {
                let b = ctx.body.as_mut().expect("compiling body");
                b.types = types;
                b.around = around;
            }
            body
        };
        let mut instance = Self::new_with_body(
            ctx,
            id,
            instance_id,
            typ,
            typing,
            argspec,
            args.len(),
            scope,
            origin,
            on_call,
            outer_on_call,
            build,
        )?;
        if let Some(clock) = instance.on_call
            && !keeps_call_clock(&ctx.env, &instance.body, clock)
        {
            instance.on_call = None;
            instance.outer_on_call = None;
        }
        if let Some((id, reader)) = instance.outer_clock_reader() {
            ctx.record_reader(id, reader);
        }
        if !is_def && def_on.is_some() {
            let call_on = in_on.then(|| scope.dynamic.on_scope().cloned()).flatten();
            let mut refs = Refs::default();
            instance.refs(&mut refs);
            let captures =
                collect_quiet_captures(def_on.as_ref(), call_on.as_ref(), &refs);
            instance.quiet =
                Some(Box::new(QuietState { captures, on: Some((def_on, call_on)) }));
        }
        if let Some(types) = types
            && matches!(instance.typing, Typing::Substituted(..))
        {
            let Typing::Substituted(table, def) =
                mem::replace(&mut instance.typing, Typing::Definition)
            else {
                unreachable!()
            };
            instance.typing = Typing::Prepared(Box::new((table, def, types)));
        }
        Ok(instance)
    }

    #[allow(clippy::too_many_arguments)]
    pub(in crate::node) fn new_collection(
        ctx: &mut CompileCtx,
        id: LambdaId,
        typ: TypArc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        arg_count: usize,
        scope: &Scope,
        tid: ExprId,
        spec: Arc<Expr>,
        intrinsic: CollectionIntrinsic,
        prototype: ExprId,
    ) -> Result<Self> {
        let origin = spec.ori.clone();
        Self::new_with_body(
            ctx,
            id,
            LambdaInstanceId::new(),
            typ.clone(),
            typing,
            argspec,
            arg_count,
            scope,
            origin,
            None,
            None,
            |ctx, argpats| {
                intrinsic.build(ctx, spec, scope, tid, &typ, argpats, prototype)
            },
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn new_with_body(
        ctx: &mut CompileCtx,
        id: LambdaId,
        instance_id: LambdaInstanceId,
        typ: TypArc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        arg_count: usize,
        scope: &Scope,
        origin: Arc<Origin>,
        on_call: Option<BindId>,
        outer_on_call: Option<(BindId, ExprId)>,
        build_body: impl FnOnce(&mut CompileCtx, &[StructPatternNode]) -> Result<Node>,
    ) -> Result<Self> {
        if arg_count != argspec.len() {
            bail!("arity mismatch, expected {} arguments", argspec.len())
        }
        // a narrower `typ` would truncate the zip below and silently drop
        // parameters
        if argspec.len() != typ.args.len() {
            bail!(
                "instance signature has {} parameters, the definition has {}",
                typ.args.len(),
                argspec.len()
            )
        }
        // the instance's env is read for type names alone: the binds from
        // before the formals are the definition's, shared by every instance
        let binds = ctx.env.lexical.binds.clone();
        let mut argpats: LPooled<Vec<StructPatternNode>> = LPooled::take();
        for (a, atyp) in argspec.iter().zip(typ.args.iter()) {
            {
                let ids = expr::StructurePattern::abstracts_at(&ctx.env, &scope.lexical);
                if let Some(tv) = a.pattern.meets_rigid(&ctx.env, &ids, &atyp.typ)? {
                    let (pat, typ) = (&a.pattern, &atyp.typ);
                    let e = rigid_refusal(&ctx.env, &ids, pat, typ, &tv, Holder::Formal);
                    return Err(e);
                }
            }
            // a parameter taken apart is a select of one arm over it in its
            // definition's check; an instance's takes its names' types from
            // that check ([`DefTable::formals`])
            if a.pattern.single_bind().is_none()
                && !matches!(a.pattern, expr::StructurePattern::Ignore)
            {
                let checked = matches!(typing, Typing::Definition);
                if checked && a.constraint.is_some() {
                    StructPatternNode::named_before(ctx, &atyp.typ)?
                }
                let pattern = StructPatternNode::compile_shape(
                    ctx,
                    &a.pattern,
                    Holder::Formal,
                    scope,
                    a.pos.0,
                    origin.clone(),
                )?;
                if checked {
                    let parts = pattern.by_bounds(ctx)?;
                    crate::node::pattern::destructure(ctx, parts, &atyp.typ, a.pos.0)?;
                }
                pattern
                    .ids(&mut |id| ctx.env.mark_binder(id, crate::env::Binder::Formal));
                argpats.push(pattern);
                continue;
            }
            let pattern = StructPatternNode::compile(
                ctx,
                &atyp.typ,
                &a.pattern,
                Holder::Formal,
                scope,
                a.pos.0,
                origin.clone(),
            )?;
            pattern.ids(&mut |id| ctx.env.mark_binder(id, crate::env::Binder::Formal));
            argpats.push(pattern);
        }
        let mut p = profile::phase(Phase::InstanceGraph);
        let body =
            crate::node::prune::Prune::compile(ctx, |ctx| build_body(ctx, &argpats))?;
        profile::instance(&mut p, instance_id, id, body.spec());
        drop(p);
        Ok(Self::with(
            id,
            instance_id,
            Box::from_iter(argpats.drain(..)),
            body,
            typ,
            None,
            Lexical { binds, ..ctx.env.lexical() },
            typing,
            ActivationCharge::born(),
            on_call,
            outer_on_call,
            Box::default(),
        ))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let id = LambdaId::decode(buf)?;
        let instance_id = LambdaInstanceId::decode(buf)?;
        let args = Vec::<StructPatternNode>::decode(buf)?.into_boxed_slice();
        let typ: TypArc<FnType> = Pack::decode(buf)?;
        if args.len() != typ.args.len() {
            return Err(PackError::InvalidFormat);
        }
        let body = decode_node(ctx, buf)?;
        let self_call = Option::<SelfCall>::decode(buf)?;
        let env = lexical_decode(buf)?;
        let on_call = Option::<BindId>::decode(buf)?;
        let outer_on_call = Option::<(BindId, ExprId)>::decode(buf)?;
        let quiet_captures = Vec::<BindId>::decode(buf)?.into_boxed_slice();
        // an image holds compile-time instances, which no cycle charged
        let instance = Self::with(
            id,
            instance_id,
            args,
            body,
            typ,
            self_call,
            env,
            Typing::Restored,
            ActivationCharge::none(),
            on_call,
            outer_on_call,
            quiet_captures,
        );
        if let Some((id, reader)) = instance.outer_clock_reader() {
            ctx.record_reader(id, reader);
        }
        Ok(instance)
    }
}

#[derive(Debug)]
pub(crate) struct BuiltInLambda {
    typ: TypArc<FnType>,
    name: ArcStr,
    apply: Box<dyn Apply + Send + Sync + 'static>,
}

impl BuiltInLambda {
    pub(super) fn with(
        typ: TypArc<FnType>,
        name: ArcStr,
        apply: Box<dyn Apply + Send + Sync + 'static>,
    ) -> Self {
        Self { typ, name, apply }
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let typ = TypArc::new(FnType::decode(buf)?);
        let name = ArcStr::decode(buf)?;
        let (decode, arity) = ctx
            .registry
            .builtins
            .get(name.as_str())
            .map(|b| (b.decode, b.arity))
            .ok_or_else(|| {
                log::warn!("the image names an unregistered builtin {name}");
                PackError::InvalidFormat
            })?;
        if from.len() < typ.args.len()
            || (from.len() > typ.args.len() && typ.vargs.is_none())
        {
            return Err(PackError::InvalidFormat);
        }
        if let Some(arity) = arity
            && !arity.matches_fn(&typ)
        {
            return Err(PackError::InvalidFormat);
        }
        let apply = decode(ctx, from, buf)?;
        Ok(Self::with(typ, name, apply))
    }
}

/// Stands in for a builtin this binary does not have, under an IDE
/// check: a package under development declares builtins only its own
/// build registers. Like any builtin it is typed by its declared
/// signature alone; it never produces, and the check never runs it.
#[derive(Debug)]
pub(super) struct UnknownBuiltIn(TagValue);

impl UnknownBuiltIn {
    pub(super) fn init(
        _: &mut CompileCtx,
        _: &FnType,
        _: Option<&FnType>,
        _: &Scope,
        _: &[Node],
        _: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self(TagValue::phantom())))
    }
}

impl Apply for UnknownBuiltIn {
    fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
        &self.0
    }

    fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
        Err(PackError::Application(crate::image::NOT_IMAGED))
    }

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
}

impl Apply for BuiltInLambda {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.typ.encode(buf)?;
        self.name.encode(buf)?;
        self.apply.image_encode(buf)
    }

    /// Fusion sees the wrapped builtin's own view, named.
    fn view(&self) -> ApplyView<'_> {
        match self.apply.view() {
            ApplyView::BuiltIn(_) | ApplyView::Opaque => ApplyView::BuiltIn(&self.name),
            v => v,
        }
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        if let Some(z) = self.typ.zonk_with(memo) {
            self.typ = TypArc::new(z);
        }
        self.apply.zonk_types(memo);
    }

    fn emit_clif(
        &self,
        callsite: &CallSite,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        // the trait default's `Ok(None)` would silently de-fuse every builtin
        self.apply.emit_clif(callsite, cx)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.apply.fuse(ctx)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        self.apply.update(ctx, from)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, args: &mut [Node]) -> Result<()> {
        if args.len() < self.typ.args.len()
            || (args.len() > self.typ.args.len() && self.typ.vargs.is_none())
        {
            let vargs = if self.typ.vargs.is_some() { "at least " } else { "" };
            bail!(
                "expected {}{} arguments got {}",
                vargs,
                self.typ.args.len(),
                args.len()
            )
        }
        for i in 0..args.len() {
            wrap!(args[i], args[i].typecheck0(ctx))?;
            let atyp = if i < self.typ.args.len() {
                &self.typ.args[i].typ
            } else {
                self.typ.vargs.as_ref().unwrap()
            };
            wrap!(args[i], atyp.check_contains(&ctx.env, &args[i].typ()))?
        }
        self.apply.typecheck0(ctx, args)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        args: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.apply.typecheck1(ctx, args, resolved)
    }

    fn typ(&self) -> TypArc<FnType> {
        self.typ.clone()
    }

    fn refs(&self, refs: &mut Refs) {
        self.apply.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.delete(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.sleep(ctx);
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.reborn(ctx);
    }
}

/// Do `a` and `b` list the same parameters, kind for kind?
pub(crate) fn same_parameters(a: &FnType, b: &FnType) -> bool {
    a.vargs.is_some() == b.vargs.is_some()
        && a.args.len() == b.args.len()
        && a.args.iter().zip(b.args.iter()).all(|(a, b)| a.kind.same_shape(&b.kind))
}

/// Build an instance at the signature `mode` names ([`instance_type`]).
pub(super) fn instantiate(
    ctx: &mut CompileCtx,
    mode: BindMode<'_>,
    def_typ: &TypArc<FnType>,
    table: &SArc<DefTables>,
    build: impl FnOnce(&mut CompileCtx, TypArc<FnType>, Typing) -> Result<GXLambda>,
) -> Result<Box<dyn Apply>> {
    let typing = match mode {
        BindMode::Definition => Typing::Definition,
        BindMode::Static { copies: Some(copies), .. }
            if let Some(types) = InstanceTypes::copied(table, def_typ, copies) =>
        {
            Typing::Prepared(Box::new((table.clone(), def_typ.clone(), types)))
        }
        BindMode::Static { .. } | BindMode::Dynamic(..) => {
            Typing::Substituted(table.clone(), def_typ.clone())
        }
    };
    let typ = instance_type(ctx, mode, def_typ)?;
    Ok(Box::new(build(ctx, typ, typing)?))
}

/// The signature an instance is built at: the site's, unless a dynamic
/// bind's runtime callee lists other parameters than the site's view (a
/// label the site omits, defaulted): then a call's copy of the
/// definition's, fitted to the site's view as a call fits it.
pub(super) fn instance_type(
    ctx: &mut CompileCtx,
    mode: BindMode<'_>,
    def_typ: &TypArc<FnType>,
) -> Result<TypArc<FnType>> {
    Ok(match mode {
        BindMode::Static { instance, .. } => TypArc::new(instance.clone()),
        BindMode::Dynamic(r, _) if same_parameters(r, def_typ) => TypArc::new(r.clone()),
        BindMode::Dynamic(r, _) => TypArc::new(fit_callee(ctx, r, def_typ)?),
        BindMode::Definition => def_typ.clone(),
    })
}

/// A call's copy of the definition's signature `def_typ`, fitted to the
/// site's view `site` of it as a call fits it: the one rule a static and
/// a dynamic bind both take when the views list other parameters.
pub(crate) fn fit_callee(
    ctx: &CompileCtx,
    site: &FnType,
    def_typ: &FnType,
) -> Result<FnType> {
    // a definition the check made generic: the instance the site's view
    // decides, with its types; one it decided whole is held to the view by
    // the same relation
    let scheme = Type::Fn(TypArc::new(def_typ.clone()));
    if bounds::scheme(&scheme) || !scheme.has_unbound() {
        let view = Type::Fn(TypArc::new(site.clone()));
        let mut known = bounds::instance(&ctx.env, &scheme, &view, &[])?;
        return match &bounds::specialize(&scheme, &mut known) {
            Type::Fn(ft) => Ok((**ft).clone()),
            _ => bail!("BUG: a function type's instance is no function type"),
        };
    }
    let copy = def_typ.instantiate(current_level());
    site.check_contains(&ctx.env, &copy)?;
    Ok(copy)
}
