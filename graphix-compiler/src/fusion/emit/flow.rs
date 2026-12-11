//! Statement-position emission: blocks, lets, scope drops, the
//! body tail (tail selects and self-tail-calls), and the `?`/`$`
//! error-propagation (qop) nodes.

use super::lower::{OwnCall, freeze_node_typ};
use crate::{
    BindId, Node, NodeView, Refs,
    expr::ExprKind,
    fusion::{
        self,
        kernel_abi::{self, AbiKind, PrimType},
        lowering::formal_arg,
    },
    node::{callsite::CallSite, select::Select},
    typ::Type,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use cranelift_codegen::ir::{
    BlockArg, InstBuilder, Value as ClifValue, condcodes::IntCC, types,
};
use netidx_value::Typ;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;

use super::{
    abi::{
        CompiledExpr, LocalKind, ValueVar, bind_local, clean_disc, is_fresh, is_tainted,
        propagate_flags, scalar_disc, taint_if, value_disc,
    },
    body::{
        BodyCx, TailRebind, emit_into_slot, emit_kernel_return, emit_return_from_node,
        emit_tail_rebind_jump, ensure_owned_composite_src, ensure_owned_value_src,
        fold_consumed, node_composite_source, scrutinee_delivery,
    },
    call::{CompositeSource, emit_drop_local, emit_owned_drop, owned_drop_kind},
    nodes::{emit_bottom_placeholder, emit_bottom_placeholder_of_kind, emit_never},
    scalar::{cast_u64_to_prim, zero_const},
    select::{classify_select_scrutinee, emit_let_binds, emit_select_arms},
};

/// True when no node in the subtree carries an effect (`CallSite`, `Qop`
/// `?`/`$`, or [`fusion::effect_blocker`]). Unused unchecked `Div`/`Mod` and
/// fallible decimal arithmetic statements may be elided; dropped
/// `FAILURE_TARGET` diagnostics from unused statements are unspecified across
/// interpreter and JIT.
pub(super) fn stmt_subtree_effect_free(node: &Node) -> bool {
    let mut ok = true;
    fusion::for_each_node(node, &mut |n| {
        // XCR gemini for gemini: [bug/medium] `stmt_subtree_effect_free` only treats
        // `CallSite`, `Qop`, and `effect_blocker` as effectful, so `block_live` and
        // `call::emit_lambda_call_args` elide dead unchecked `Div`/`Mod` (e.g.
        // `{ 10 / y; 42 }` or `{ let _ = 10 / y; 42 }` at `y = 0` or `i64::MIN / -1`)
        // and fallible decimal `Add`/`Sub`/`Mul` statements. The interpreter's
        // `Block::update` runs them and logs to `FAILURE_TARGET`, whereas JIT suppresses
        // the diagnostic. Design decision: (1) keep `NodeView::Div(_) | NodeView::Mod(_)`
        // and decimal-overflowing ops live in `stmt_subtree_effect_free` for strict
        // interpreter diagnostic parity, or (2) permit dead-statement elision and treat
        // dropped `FAILURE_TARGET` diagnostics on unused statements as unspecified.
        // Recommendation: (1) to preserve differential parity. (fe-07)
        // 2026-12-10 gemini: Eric ruled (2026-12-10, D88): Option 2 — permit
        // dead-statement elision in JIT and treat dropped FAILURE_TARGET diagnostics on
        // unused statements as unspecified across interp vs JIT; update
        // stmt_subtree_effect_free doc comment / docs accordingly.
        // 2026-12-10 gemini: Applied D88 Option 2: updated stmt_subtree_effect_free doc
        // comment in fusion/emit/flow.rs and design/distributed_jit.md to state
        // dead-statement elision permits dropping FAILURE_TARGET diagnostics on unused
        // Div/Mod and decimal-overflow statements across engines.
        let delivers = matches!(n.view(), NodeView::CallSite(_) | NodeView::Qop(_));
        ok &= !delivers && fusion::effect_blocker(n).is_none();
    });
    ok
}

/// Which statements of a block emit: the tail, every statement that
/// may carry an effect, and every one binding a name a later emitted
/// statement reads. A skipped statement's reads keep nothing alive.
fn block_live(cx: &BodyCx, children: &[Node]) -> LPooled<Vec<bool>> {
    let mut needed: LPooled<IntSet<BindId>> = LPooled::take();
    let mut live: LPooled<Vec<bool>> = LPooled::take();
    live.resize(children.len(), false);
    let last = children.len().saturating_sub(1);
    for (i, child) in children.iter().enumerate().rev() {
        let mut refs = Refs::default();
        child.refs(&mut refs);
        let mut read = i == last;
        refs.with_bound(|id| {
            read |= needed.contains(&id) || cx.ctx.parent_let_slot(id).is_some()
        });
        live[i] = read || !stmt_subtree_effect_free(child);
        if live[i] {
            refs.with_refs(|id| {
                needed.insert(id);
            });
        }
    }
    live
}

/// A block: bind each let, compile the tail, clone it out if it
/// borrows a local about to drop, emit the scope drops.
pub(crate) fn emit_block_node(
    cx: &mut BodyCx,
    children: &[Node],
) -> Result<CompiledExpr> {
    let Some((tail, init)) = children.split_last() else {
        bail!("emit_clif: empty block");
    };
    let mark = cx.env.mark();
    let live = block_live(cx, children);
    for (child, live) in init.iter().zip(live.iter()) {
        if *live {
            emit_block_stmt(cx, child)?;
        }
    }
    // the tail may alias a block-scoped local about to drop
    let result = emit_owned_node(cx, tail)?;
    emit_scope_drops(cx, mark)?;
    cx.env.truncate(mark);
    Ok(result)
}

/// Compile `node` to a result its consumer owns: one that borrows (a
/// binding read) is cloned out. A type that doesn't classify is an error,
/// never a passthrough (the passthrough is a use-after-free).
fn emit_owned_node(cx: &mut BodyCx, node: &Node) -> Result<CompiledExpr> {
    let cv = node.emit_clif(cx)?;
    let src = node_composite_source(node);
    let frozen = kernel_abi::freeze_for_abi_normalized(node.typ());
    match frozen.as_ref().and_then(|t| kernel_abi::abi_kind(t)) {
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let v = ensure_owned_composite_src(cx, src, cv.payload)?;
            Ok(CompiledExpr::new(cv.disc, v))
        }
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            let (disc, payload) = ensure_owned_value_src(cx, src, cv.disc, cv.payload)?;
            Ok(CompiledExpr::new(disc, payload))
        }
        // Scalars need no clone; a String read is already an owned
        // clone (the Ref/Const arms bump the refcount).
        Some(AbiKind::Scalar(_) | AbiKind::String | AbiKind::Unit | AbiKind::Null) => {
            Ok(cv)
        }
        None => bail!(
            "emit_clif: a result of type {} doesn't classify — can't make it \
             outlive what it borrows",
            node.typ()
        ),
    }
}

/// Emit one non-tail block child: a `let` binds, declarations are
/// skipped, anything else evaluates and discards.
fn emit_block_stmt(cx: &mut BodyCx, child: &Node) -> Result<()> {
    match child.view() {
        NodeView::Bind(bind) => {
            let bspec = match &bind.spec.kind {
                ExprKind::Bind(be) => be,
                _ => {
                    return Err(anyhow!(
                        "emit_clif: Bind node spec isn't ExprKind::Bind"
                    ));
                }
            };
            // A rec fn binding is a function-valued let (`emit_let_node`
            // reports it); a rec non-fn let depends on its own previous cycle.
            if bspec.rec && !matches!(bind.node.typ(), Type::Fn(_)) {
                return Err(anyhow!(
                    "emit_clif: recursive non-function let not supported"
                ));
            }
            match bspec.pattern.single_bind() {
                Some(name) => {
                    let bind_id = bind.pattern.single_bind_id();
                    emit_let_node(cx, name, bind_id, &bind.typ, &bind.node)?;
                }
                None => emit_let_binds(
                    cx,
                    &bind.pattern,
                    &bind.typ,
                    &bind.node,
                    bind.spec.id,
                )?,
            }
        }
        // Compile-time-only declarations — nothing to emit.
        NodeView::Nop(_) | NodeView::TypeDef(_) => {}
        // A discarded result is consumed; owned non-scalar results drop.
        _ => {
            let cv = child.emit_clif(cx)?;
            emit_discard_result(cx, child, cv)?;
        }
    }
    Ok(())
}

/// Tail-position body emission for a self-recursive kernel. Tail
/// positions are [`fusion::TailPosition`]'s; a self-call leaf becomes
/// the rebind-and-jump loop, every other leaf returns. Every path
/// leaves the current block terminated.
pub(super) fn emit_body_tail(cx: &mut BodyCx, node: &Node, ret: &Type) -> Result<()> {
    use fusion::TailPosition;
    match fusion::tail_position(node) {
        TailPosition::Block(blk) => {
            let mark = cx.env.mark();
            let (last, init) = blk
                .children
                .split_last()
                .ok_or_else(|| anyhow!("emit_clif: empty block in tail position"))?;
            let live = block_live(cx, &blk.children);
            for (child, live) in init.iter().zip(live.iter()) {
                if *live {
                    emit_block_stmt(cx, child)?;
                }
            }
            emit_body_tail(cx, last, ret)?;
            // Every path terminated and dropped its owned locals; pop the
            // compile-time scope.
            cx.env.truncate(mark);
            Ok(())
        }
        TailPosition::Parens(ep) => emit_body_tail(cx, &ep.n, ret),
        TailPosition::Select(s) => {
            // Without a loop head no arm can tail-jump, so the select is an
            // ordinary value expression.
            if cx.ctx.tail.loop_head.is_none() {
                emit_return_from_node(cx, ret, node)
            } else {
                emit_select_node_tail(cx, s, ret)
            }
        }
        TailPosition::Leaf(n) => {
            if let NodeView::Never(nv) = n.view() {
                let kind = kernel_abi::abi_kind(ret)
                    .ok_or_else(|| anyhow!("emit_clif: no never of {ret}"))?;
                let cv = emit_never(cx, &nv.n, kind)?;
                return emit_kernel_return(cx, ret, cv, CompositeSource::Owned);
            }
            // Matched by the self BindId. Only a looping kernel jumps; a
            // stateful body has no loop head and calls itself natively.
            if let Some(own) = cx.ctx.self_call
                && cx.ctx.tail.loop_head.is_some()
            {
                if let NodeView::CallSite(cs) = n.view() {
                    if matches!(cs.fnode().view(), NodeView::Ref(r) if r.id == own.bind) {
                        return emit_self_tail_call(cx, cs);
                    }
                }
            }
            emit_return_from_node(cx, ret, n)
        }
    }
}

/// Tail-position select: the shared pattern chain with arms that
/// TERMINATE (return or self tail-call jump) instead of widening to a
/// merge block. An adopted owned scrutinee is dropped by every
/// terminator with the rest of the env.
fn emit_select_node_tail(cx: &mut BodyCx, sel: &Select, ret: &Type) -> Result<()> {
    if sel.arms.is_empty() {
        bail!("emit_clif: select with no arms");
    }
    let mark = cx.env.mark();
    let (scrut, scrut_typ, _adopted) = classify_select_scrutinee(cx, sel)?;
    let scrut_disc = scrut.disc();
    // A fired scrutinee is one of this select's own fires; on the tail
    // spine the accumulator is the only channel that carries it to the
    // return. band keeps a fired bit cleared across iterations.
    let delivered = scrutinee_delivery(cx.b, sel.is_dispatch(), scrut_disc);
    let cur = cx.b.use_var(cx.ctx.tail.tail_scrut_stale_acc);
    let n = fold_consumed(cx.b, cur, delivered);
    cx.b.def_var(cx.ctx.tail.tail_scrut_stale_acc, n);
    emit_select_arms(
        cx,
        sel,
        scrut,
        &scrut_typ,
        &mut |cx, body, mark, _drops_from, guards_stale| {
            // A consulted guard's fire is an own fire too.
            let cur = cx.b.use_var(cx.ctx.tail.tail_scrut_stale_acc);
            let n = cx.b.ins().band(cur, guards_stale);
            cx.b.def_var(cx.ctx.tail.tail_scrut_stale_acc, n);
            emit_body_tail(cx, body, ret)?;
            // The terminator already dropped the arm's owned binds; this
            // truncate is compile-time scope only.
            cx.env.truncate(mark);
            Ok(())
        },
        // A standing bottom scrutinee is not an event: the return's
        // freshness is the scrutinee's.
        &mut |cx| {
            let ph = emit_bottom_placeholder(cx, ret, scrut_disc)?;
            emit_kernel_return(cx, ret, ph, CompositeSource::Owned)
        },
        // A bottomed guard with no history stops the chain: return the
        // bottom with the outcome's freshness.
        &mut |cx, stale_bits| {
            let ph = emit_bottom_placeholder(cx, ret, stale_bits)?;
            emit_kernel_return(cx, ret, ph, CompositeSource::Owned)
        },
    )?;
    cx.env.truncate(mark);
    Ok(())
}

/// A self-call in tail position: evaluate the new formal values in the
/// order the node-walk updates them, rebind the leading tail-call slots
/// via `emit_tail_rebind_jump`, and jump to the loop head.
fn emit_self_tail_call(cx: &mut BodyCx, cs: &CallSite) -> Result<()> {
    let Some(OwnCall { info, .. }) = cx.ctx.self_call else {
        bail!("emit_clif: a self tail-call outside a self-recursive body");
    };
    let ftype = cs
        .resolved_ftype()
        .or_else(|| cs.ftype())
        .ok_or_else(|| anyhow!("emit_clif: self tail-call has no FnType"))?;
    let (skipped, invariant) = (&info.kernel.skipped_args, &info.kernel.tail_invariant);
    // per rebound formal, its slot and its argument
    let mut carried: SmallVec<[(usize, &Node); 8]> = SmallVec::new();
    let mut slot_idx = 0usize;
    for i in 0..ftype.args.len() {
        let iu = i as u32;
        // A skipped formal has no slot; an invariant formal keeps its slot
        // but is never rebound.
        if skipped.contains(&iu) {
            continue;
        }
        let slot = slot_idx;
        slot_idx += 1;
        if invariant.contains(&iu) {
            continue;
        }
        let arg = formal_arg(cs, &ftype, i)
            .ok_or_else(|| anyhow!("emit_clif: self tail-call arg {i} missing"))?;
        carried.push((slot, arg));
    }
    let nodes: SmallVec<[Option<&Node>; 8]> =
        carried.iter().map(|(_, n)| Some(*n)).collect();
    let mut rebinds: SmallVec<[TailRebind; 8]> = SmallVec::new();
    // an owned value is held while the later args emit
    let mut held = 0;
    for j in cs.update_order(&nodes) {
        let (slot, arg) = carried[j];
        let kind = LocalKind::of_param(&cx.ctx.tail.call_slots[slot].kind);
        let s = emit_into_slot(cx, arg, kind)?;
        if let Some(k) = s.owns {
            cx.hold(k, s.cv);
            held += 1;
        }
        let (val, source) = (s.cv, s.source);
        rebinds.push(TailRebind { slot, val, source });
    }
    super::call::release_owned(cx, held);
    emit_tail_rebind_jump(cx.b, cx.env, cx.ctx, rebinds)
}

/// Bind `value` as a local of the binding's type `typ`, in that type's
/// representation; a borrowed composite or value source is cloned so
/// this scope owns it.
fn emit_let_node(
    cx: &mut BodyCx,
    name: &ArcStr,
    bind_id: Option<BindId>,
    typ: &Type,
    value: &Node,
) -> Result<()> {
    // `freeze_for_abi_normalized` so a select-valued let (whose type is the
    // un-normalized arm union) still classifies.
    let frozen = freeze_node_typ(cx.ctx, typ);
    let ak = frozen.as_ref().and_then(|t| kernel_abi::abi_kind(t));
    if cx.node_kind(value.typ()) == Some(AbiKind::Unit)
        && let Some(want) = ak
        && let Some(local_kind) = LocalKind::of(want)
    {
        let produced = value.emit_clif(cx)?;
        let cv = emit_bottom_placeholder_of_kind(cx, want, produced.disc)?;
        bind_local(cx, name.clone(), cv.disc, cv.payload, local_kind, bind_id);
        return Ok(());
    }
    match ak {
        Some(AbiKind::Scalar(p)) => {
            // The disc carries the binding's taint; an unconsumed bottom is
            // dropped, never bottoming.
            let s = emit_into_slot(cx, value, LocalKind::Scalar(p))?;
            bind_local(
                cx,
                name.clone(),
                s.cv.disc,
                s.cv.payload,
                LocalKind::Scalar(p),
                bind_id,
            );
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let s = emit_into_slot(cx, value, LocalKind::Composite)?;
            let owned = ensure_owned_composite_src(cx, s.source, s.cv.payload)?;
            bind_local(cx, name.clone(), s.cv.disc, owned, LocalKind::Composite, bind_id);
        }
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null) => {
            let s = emit_into_slot(cx, value, LocalKind::Value)?;
            let (disc, payload) =
                ensure_owned_value_src(cx, s.source, s.cv.disc, s.cv.payload)?;
            bind_local(cx, name.clone(), disc, payload, LocalKind::Value, bind_id);
        }
        Some(AbiKind::String) => {
            // String reads/consts are already owned clones.
            let s = emit_into_slot(cx, value, LocalKind::String)?;
            bind_local(
                cx,
                name.clone(),
                s.cv.disc,
                s.cv.payload,
                LocalKind::String,
                bind_id,
            );
        }
        // A kernel calls a local lambda statically and never reads it as
        // a value; a value read is an undefined local, refused.
        _ if is_lambda_literal(value) => (),
        other => {
            // A lambda is not a kernel value: the binding node-walks, its call
            // sites fuse. Distinct message so probes can tell it from a gap.
            if matches!(value.typ(), Type::Fn(_)) {
                return Err(anyhow!(
                    "emit_clif: function-valued let — the binding \
                     node-walks, call sites fuse"
                ));
            }
            return Err(anyhow!(
                "emit_clif: let value of shape {other:?} — not yet supported"
            ));
        }
    }
    Ok(())
}

/// Is `node` a lambda literal, seen through grouping parentheses?
fn is_lambda_literal(node: &Node) -> bool {
    let mut view = node.view();
    loop {
        view = match view {
            NodeView::ExplicitParens(p) => p.n.view(),
            NodeView::Lambda(_) => return true,
            _ => return false,
        }
    }
}

/// Drop a discarded statement's result if it owns an allocation.
/// Borrowed reads (a bare `Ref` statement) own nothing; strings are
/// always owned at production (reads clone).
pub(super) fn emit_discard_result(
    cx: &mut BodyCx,
    node: &Node,
    cv: CompiledExpr,
) -> Result<()> {
    let source = node_composite_source(node);
    match cx.node_kind(node.typ()) {
        Some(kind) => match owned_drop_kind(kind, source) {
            Some(k) => emit_owned_drop(cx.b, cx.ctx, k, cv),
            None => Ok(()),
        },
        None if source == CompositeSource::Owned => bail!(
            "emit_clif: discarded result of type {} doesn't classify — can't \
             drop it",
            node.typ()
        ),
        None => Ok(()),
    }
}

/// Drop every owned local above `mark`.
pub(super) fn emit_scope_drops(cx: &mut BodyCx, mark: usize) -> Result<()> {
    // Snapshot so the `cx.env` borrow ends before driving `cx.b`.
    let drops: SmallVec<[(LocalKind, ValueVar); 8]> = cx.env.locals_above(mark).collect();
    for (kind, vv) in drops {
        emit_drop_local(cx.b, cx.ctx, kind, vv)?;
    }
    Ok(())
}

/// True iff a frozen type has any `marker` (error or null) member.
fn type_may_be(t: &Type, marker: Typ) -> bool {
    match t {
        Type::Error(_) => marker == Typ::Error,
        Type::Primitive(p) => p.contains(marker),
        Type::Set(members) => members.iter().any(|m| type_may_be(m, marker)),
        _ => false,
    }
}

/// True iff every value of a frozen type is a `marker` (error or null).
fn type_always(t: &Type, marker: Typ) -> bool {
    match t {
        Type::Error(_) => marker == Typ::Error,
        Type::Primitive(p) => p.contains(marker) && p.iter().count() == 1,
        Type::Set(members) => {
            !members.is_empty() && members.iter().all(|m| type_always(m, marker))
        }
        _ => false,
    }
}

/// Where a `?`/`$` site's fresh stripped value goes. The first two
/// strip the operand's errors, the rest its null.
#[derive(Clone, Copy)]
pub(crate) enum QopSink {
    /// A handler-ful `?`: raised onto the invocation's delivery queue,
    /// keyed by the interned `QopSite`.
    Deliver(ClifValue),
    /// `$` (or a handler-less `?` when `unhandled`): logged against the
    /// interned "origin at position" string, then dropped.
    Log { site: ClifValue, unhandled: bool },
    /// A handler-ful `?` over a nullable: `NullError` raised onto the
    /// delivery queue, keyed by the interned `QopSite`.
    DeliverNull(ClifValue),
    /// A handler-less `?` over a nullable: the interned diagnostic is
    /// logged whole.
    UnhandledNull(ClifValue),
    /// `$` over a nullable: a null is not a failure, nothing is said.
    DropNull,
}

impl QopSink {
    fn marker(self) -> Typ {
        match self {
            Self::Deliver(_) | Self::Log { .. } => Typ::Error,
            Self::DeliverNull(_) | Self::UnhandledNull(_) | Self::DropNull => Typ::Null,
        }
    }

    /// The clean disc of the value this site strips.
    fn bad_disc(self) -> i64 {
        match self.marker() {
            Typ::Null => value_disc::NULL,
            _ => value_disc::ERROR,
        }
    }
}

/// The `?`/`$` bad path: a deliverable (real, fresh) error or null goes
/// to its sink, then it is dropped if the inner owns it (a borrowed
/// inner is dropped by its env slot).
fn emit_qop_error_disposal(
    cx: &mut BodyCx,
    sink: QopSink,
    deliverable: ClifValue,
    clean: ClifValue,
    payload: ClifValue,
    inner_owned: bool,
) -> Result<()> {
    let sink_bl = cx.b.create_block();
    let cont_bl = cx.b.create_block();
    cx.b.ins().brif(deliverable, sink_bl, &[], cont_bl, &[]);
    cx.b.switch_to_block(sink_bl);
    cx.b.seal_block(sink_bl);
    match sink {
        QopSink::Deliver(site) => {
            cx.call_helper("graphix_qop_raise", &[site, clean, payload])?;
        }
        QopSink::Log { site, unhandled } => {
            let unhandled = cx.b.ins().iconst(types::I8, unhandled as i64);
            cx.call_helper(
                "graphix_swallowed_error",
                &[site, unhandled, clean, payload],
            )?;
        }
        QopSink::DeliverNull(site) => {
            cx.call_helper("graphix_qop_raise_null", &[site])?;
        }
        QopSink::UnhandledNull(msg) => {
            cx.call_helper("graphix_report_failure", &[msg])?;
        }
        QopSink::DropNull => {}
    }
    cx.b.ins().jump(cont_bl, &[]);
    cx.b.switch_to_block(cont_bl);
    cx.b.seal_block(cont_bl);
    if inner_owned {
        cx.call_helper("graphix_value_drop", &[clean, payload])?;
    }
    Ok(())
}

/// `?`/`$` over an inner that is always what the site strips: a fresh
/// one goes to its sink; the result is a fresh bottom, stale iff the
/// inner was.
fn emit_qop_always_bad(
    cx: &mut BodyCx,
    inner: &Node,
    result_typ: &Type,
    sink: QopSink,
) -> Result<CompiledExpr> {
    let cv = inner.emit_clif(cx)?;
    let clean = clean_disc(cx.b, cv.disc);
    let is_err = cx.b.ins().icmp_imm_s(IntCC::Equal, clean, sink.bad_disc());
    let fresh = is_fresh(cx.b, cv.disc);
    let deliverable = cx.b.ins().band(is_err, fresh);
    let inner_owned = node_composite_source(inner) == CompositeSource::Owned;
    emit_qop_error_disposal(cx, sink, deliverable, clean, cv.payload, inner_owned)?;
    emit_bottom_placeholder_of_kind(cx, stripped_kind(result_typ), cv.disc)
}

/// The shape of the placeholder a strip that leaves nothing gives: the
/// one its consumers read, its result type's, which a bottom-fed cell took
/// from its consumer; shapeless only for ⊥.
fn stripped_kind(result_typ: &Type) -> AbiKind {
    kernel_abi::freeze_for_abi_normalized(result_typ)
        .and_then(|t| kernel_abi::abi_kind(&t))
        .filter(|k| !matches!(k, AbiKind::Unit | AbiKind::Null))
        .unwrap_or(AbiKind::Value)
}

/// `?` / `$`: unwrap a `[T, Error<E>]` inner to `T`, or a `[T, null]`
/// inner under a null sink; an inner with nothing to strip passes
/// through. `result_typ` is the qop node's static type, which selects
/// the arm: the typechecker strips every error member of the flattened
/// inner union, so it can differ from the inner's one-layer success type.
pub(crate) fn emit_qop_node(
    cx: &mut BodyCx,
    inner: &Node,
    result_typ: &Type,
    sink: QopSink,
) -> Result<CompiledExpr> {
    // Normalized, in lockstep with the discovery-side freeze.
    let Some(inner_typ) = kernel_abi::freeze_for_abi_normalized(inner.typ()) else {
        return Err(anyhow!(
            "emit_clif: `?` inner type {} doesn't freeze concrete",
            inner.typ()
        ));
    };
    let marker = sink.marker();
    if kernel_abi::nullable_inner(&inner_typ).is_none() {
        // `nullable_inner` only detects a two member union.
        if !type_may_be(&inner_typ, marker) {
            // an inner no value reaches is a shapeless bottom, and this
            // node's consumers read its own type's shape
            if inner_typ.is_uninhabited() {
                let cv = inner.emit_clif(cx)?;
                let kind = stripped_kind(result_typ);
                return emit_bottom_placeholder_of_kind(cx, kind, cv.disc);
            }
            // Nothing to strip: the sink never fires, and the result is
            // owned as every other strip's is.
            return emit_owned_node(cx, inner);
        }
        if !type_always(&inner_typ, marker) {
            return Err(anyhow!(
                "emit_clif: `?`/`$` inner type {inner_typ} can be {marker:?} \
                 but is not a two member union — node-walk handles it"
            ));
        }
        return emit_qop_always_bad(cx, inner, result_typ, sink);
    }
    let Some(success_typ) = kernel_abi::freeze_for_abi_normalized(result_typ) else {
        return Err(anyhow!(
            "emit_clif: `?` result type {:?} doesn't freeze concrete",
            result_typ
        ));
    };
    let cv = inner.emit_clif(cx)?;
    let (disc, payload) = (cv.disc, cv.payload);
    // `clean(disc) == sink.bad_disc()` means bottom (mask taint first —
    // a tainted disc is not a structural Error).
    let clean = clean_disc(cx.b, disc);
    let is_err = cx.b.ins().icmp_imm_s(IntCC::Equal, clean, sink.bad_disc());
    // Delivery requires a fresh error: a tainted error is a phantom
    // computed from placeholders and a stale one never fired.
    let fresh = is_fresh(cx.b, disc);
    let deliverable = cx.b.ins().band(is_err, fresh);
    match kernel_abi::abi_kind(&success_typ) {
        // Branchless on the success path. The error case is a heap-boxed
        // ValError even for a scalar success, so an owned error must be
        // disposed or it leaks once per cycle.
        Some(AbiKind::Scalar(p)) => {
            let inner_owned = node_composite_source(inner) == CompositeSource::Owned;
            let err_block = cx.b.create_block();
            let after = cx.b.create_block();
            cx.b.ins().brif(is_err, err_block, &[], after, &[]);
            cx.b.switch_to_block(err_block);
            cx.b.seal_block(err_block);
            emit_qop_error_disposal(cx, sink, deliverable, clean, payload, inner_owned)?;
            cx.b.ins().jump(after, &[]);
            cx.b.switch_to_block(after);
            cx.b.seal_block(after);
            // XCR gemini for gemini: [bug/high] When `success_typ` is `PrimType::Bool`
            // (e.g. `[bool, Error<`E>]` under `?` or `$`), `is_err == 1` leaves
            // `payload` holding the heap `Arc<Value>` pointer of `Value::Error` whose
            // low byte is arbitrary (not 0 or 1). Running `cast_u64_to_prim` (`ireduce`
            // to `I8`) unconditionally produces `(BOOL | TAINT, <non-bool byte>)`;
            // materializing `Value::Bool` via `TagValue::drop`/`clone`, return widening,
            // loop caching, or `fast_dispatch` is immediate Rust UB. The same bug exists
            // in `nodes::read_local_as` (`LocalKind::Value` -> `Scalar(Bool)`), which
            // narrows without checking `clean_disc == value_disc::BOOL`. Zero `value`
            // when `is_err` here (via `select(is_err, zero_const(p), value)`) and zero
            // `payload` in `nodes::read_local_as` when `p == PrimType::Bool` and
            // `clean_disc != value_disc::BOOL`. (fe-03)
            // 2026-12-10 gemini: Guarded scalar narrowing in emit_qop_node (checking
            // clean != value_disc::BOOL for PrimType::Bool and is_err for other scalars)
            // and in nodes::read_local_as (checking clean_disc == value_disc::BOOL for
            // PrimType::Bool) so non-bool payloads zero to 0 instead of producing
            // invalid bool bit patterns. Regression tests: graphix-compiler
            // fusion::emit::flow::tests::qop_bool_error_clears_payload,
            // fusion::emit::nodes::tests::read_local_as_value_to_bool_zeros_non_bool_payload,
            // and graphix-tests lang::fusion_review::qop_bool_result_error_path_parity.
            let raw = cast_u64_to_prim(cx.b, payload, p);
            let zero = zero_const(cx.b, p);
            let bad = match p {
                PrimType::Bool => {
                    cx.b.ins().icmp_imm_s(IntCC::NotEqual, clean, value_disc::BOOL)
                }
                _ => is_err,
            };
            let value = cx.b.ins().select(bad, zero, raw);
            let base = scalar_disc(cx.b, p);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            let disc = taint_if(cx.b, disc, is_err);
            // A dropped error is a fresh bottom.
            Ok(CompiledExpr::new(disc, value))
        }
        // The bad path produces a tainted placeholder and continues.
        Some(
            k @ (AbiKind::String | AbiKind::Array | AbiKind::Tuple | AbiKind::Struct),
        ) => {
            let is_string = k == AbiKind::String;
            let base_disc =
                if is_string { value_disc::STRING } else { value_disc::ARRAY };
            let inner_owned = node_composite_source(inner) == CompositeSource::Owned;
            let bad_bl = cx.b.create_block();
            let continue_block = cx.b.create_block();
            let qmerge = cx.b.create_block();
            cx.b.append_block_param(qmerge, types::I64); // disc
            cx.b.append_block_param(qmerge, types::I64); // payload
            // A tainted inner may carry the Value::Null placeholder, whose
            // clean disc is not Error; the success path would unbox it as an
            // Array/ArcStr.
            let tainted = is_tainted(cx.b, disc);
            let bad = cx.b.ins().bor(is_err, tainted);
            cx.b.ins().brif(bad, bad_bl, &[], continue_block, &[]);
            cx.b.switch_to_block(bad_bl);
            cx.b.seal_block(bad_bl);
            emit_qop_error_disposal(cx, sink, deliverable, clean, payload, inner_owned)?;
            // The inner's STALE carries; TAINT marks no-value.
            let ph = emit_bottom_placeholder_of_kind(cx, k, cv.disc)?;
            cx.b.ins()
                .jump(qmerge, &[BlockArg::Value(ph.disc), BlockArg::Value(ph.payload)]);
            cx.b.switch_to_block(continue_block);
            cx.b.seal_block(continue_block);
            // A Borrowed inner's success must be cloned (the unwrap result is
            // Owned). The composite narrowing stays checked: the unboxers
            // abort on a non-Array.
            let v = match k {
                AbiKind::String => {
                    if inner_owned {
                        payload
                    } else {
                        let call = cx.call_helper("graphix_arcstr_clone", &[payload])?;
                        call[0]
                    }
                }
                _ => {
                    let helper_name = if inner_owned {
                        "graphix_value_into_array"
                    } else {
                        "graphix_value_into_array_borrowed"
                    };
                    cx.call_helper(helper_name, &[clean, payload])?[0]
                }
            };
            let base = cx.b.ins().iconst(types::I64, base_disc);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            cx.b.ins().jump(qmerge, &[BlockArg::Value(disc), BlockArg::Value(v)]);
            cx.b.switch_to_block(qmerge);
            cx.b.seal_block(qmerge);
            let params = cx.b.block_params(qmerge);
            // A dropped error is a fresh bottom.
            Ok(CompiledExpr::new(params[0], params[1]))
        }
        // The non-error Value is the result; the bad path continues on a
        // tainted Null placeholder.
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null) => {
            let src = node_composite_source(inner);
            let inner_owned = src == CompositeSource::Owned;
            let bad_bl = cx.b.create_block();
            let continue_block = cx.b.create_block();
            let qmerge = cx.b.create_block();
            cx.b.append_block_param(qmerge, types::I64); // disc
            cx.b.append_block_param(qmerge, types::I64); // payload
            cx.b.ins().brif(is_err, bad_bl, &[], continue_block, &[]);
            cx.b.switch_to_block(bad_bl);
            cx.b.seal_block(bad_bl);
            emit_qop_error_disposal(cx, sink, deliverable, clean, payload, inner_owned)?;
            // Tainted Value::Null placeholder (helper-safe by
            // construction); the inner's STALE carries.
            let ph = emit_bottom_placeholder_of_kind(cx, AbiKind::Value, cv.disc)?;
            cx.b.ins()
                .jump(qmerge, &[BlockArg::Value(ph.disc), BlockArg::Value(ph.payload)]);
            cx.b.switch_to_block(continue_block);
            cx.b.seal_block(continue_block);
            // A Borrowed inner aliases its env slot, which is dropped at scope
            // exit; the result is Owned, so clone it.
            let (od, op) = ensure_owned_value_src(cx, src, clean, payload)?;
            // `e?` fires iff its operand fired (single input); STALE folds.
            let disc = propagate_flags(cx.b, od, &[cv.disc]);
            cx.b.ins().jump(qmerge, &[BlockArg::Value(disc), BlockArg::Value(op)]);
            cx.b.switch_to_block(qmerge);
            cx.b.seal_block(qmerge);
            let params = cx.b.block_params(qmerge);
            // A dropped error is a fresh bottom.
            Ok(CompiledExpr::new(params[0], params[1]))
        }
        Some(AbiKind::Unit) | None => {
            Err(anyhow!("emit_clif: `?` with unsupported success type {}", success_typ))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{
        super::{
            abi::{STALE, TAINT},
            call::test_rig::{EmitNode, emit_test_fn},
        },
        *,
    };
    use crate::tval::value_words;
    use arcstr::literal;
    use graphix_types::{Gc, GcSlice};
    use netidx_value::Value;
    use std::mem::ManuallyDrop;

    #[test]
    fn qop_bool_error_clears_payload() -> Result<()> {
        let bool_typ = Type::Primitive(Typ::Bool.into());
        let err_typ = Type::Error(Gc::new(Type::Any));
        let union_typ = Type::Set(GcSlice::from_iter([bool_typ.clone(), err_typ]));
        let emitted = emit_test_fn(
            &[types::I64, types::I64],
            &[types::I64, types::I8],
            |cx, params| {
                let disc = params[0];
                let payload = params[1];
                let inner = EmitNode::new(union_typ.clone(), move |_| {
                    Ok(CompiledExpr::new(disc, payload))
                });
                let site = cx.b.ins().iconst(types::I64, 0);
                let out = emit_qop_node(
                    cx,
                    &inner,
                    &bool_typ,
                    QopSink::Log { site, unhandled: false },
                )?;
                Ok(Some(vec![out.disc, out.payload]))
            },
        )?;
        let (_module, ptr) = emitted.compile_jit()?;
        let f: extern "C" fn(i64, i64) -> (i64, u8) = unsafe { std::mem::transmute(ptr) };

        // Allocate a real Value::Error whose Arc pointer has a low byte outside {0, 1}.
        let mut keep = Vec::new();
        let err = loop {
            let v = Value::error(literal!("err"));
            let w = value_words(&v);
            if (w[1] & 0xff) > 1 {
                break v;
            }
            keep.push(v);
        };
        let err = ManuallyDrop::new(err);
        let [ed, ep] = value_words(&err);
        let (out_d, out_b) = f((ed as i64) | STALE, ep as i64);
        assert_eq!(out_b, 0, "error path must produce valid bool 0, got 0x{out_b:02x}");
        assert_ne!(out_d & TAINT, 0);
        assert_ne!(out_d & STALE, 0);

        let (td, tb) = f(value_disc::BOOL, 1);
        assert_eq!(tb, 1);
        assert_eq!(td, value_disc::BOOL);
        let (fd, fb) = f(value_disc::BOOL, 0);
        assert_eq!(fb, 0);
        assert_eq!(fd, value_disc::BOOL);
        Ok(())
    }
}
