//! Per-node value emitters: constants, refs, scalar and checked
//! arithmetic, boolean and comparison operators, casts, string
//! interpolation, abstract construction and payload reads, `never` and
//! bottom placeholders, and composite producers/accessors/slices/reads
//! (tuple/struct/variant/array/list/map).

use crate::{
    BindId, Node, NodeView,
    expr::{Expr, ExprId},
    fusion::{
        self,
        kernel_abi::{self, AbiKind, PrimType},
        lowering::{self},
    },
    node::op::{ArithOp, BoolOp, CmpOp},
    rep,
    typ::{Brief, Type},
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use cranelift_codegen::ir::{
    BlockArg, InstBuilder, Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::FunctionBuilder;
use netidx_value::{Num, Typ, Value};
use smallvec::{SmallVec, smallvec};

use super::{
    abi::{
        CompiledExpr, LocalKind, STALE, TAGS, TAINT, clean_disc, const_stale_gate,
        is_tainted, prim_to_value_disc, propagate_flags, scalar_disc, taint_if,
        value_disc,
    },
    body::{
        BodyCx, ensure_owned_composite_src, ensure_owned_value_src,
        node_composite_source, ref_local_name,
    },
    call::{
        BufKind, CompositeSource, close_buf, emit_builtin_call_node, emit_owned_drop,
        finalize_valarray, open_buf, open_value_buf, owned_drop_kind,
    },
    lower::{freeze_node_typ, resolve_node_typ},
    scaffold::{self, ArraySrc, Parts},
    scalar::{
        ElementRead, cast_u64_to_prim, compile_bin, compile_cast, compile_cmp,
        compile_const, compile_element_read, element_read_helper, kind_disc,
        prim_to_clif, scalar_to_payload_i64, string_buf_push_helper, widen_to_i64,
        zero_const,
    },
};

/// Constant literal, dispatched on its runtime shape:
///
/// - Scalar: inline `iconst`/`f64const`.
/// - String: stable interned `*const ArcStr` + refcount bump via
///   `graphix_arcstr_clone_from_static` → an OWNED ArcStr word.
/// - Value-shape (datetime/duration/bytes/map literals): stable
///   interned `*const Value` + `graphix_value_clone_from_static` →
///   an OWNED two-word Value.
pub(crate) fn emit_const_node(
    cx: &mut BodyCx,
    value: &Value,
    typ: &Type,
) -> Result<CompiledExpr> {
    // A constant fires where it is born and is never tainted.
    let born = cx.born_flag();
    match kernel_abi::abi_kind(typ) {
        Some(AbiKind::Scalar(prim)) => {
            let disc = scalar_disc(cx.b, prim);
            let disc = const_stale_gate(cx.b, born, disc);
            Ok(CompiledExpr::new(disc, compile_const(cx.b, value, prim)?))
        }
        Some(AbiKind::String) => {
            let s = match value {
                Value::String(s) => s,
                v => {
                    return Err(anyhow!("emit_clif: String-typed Constant holds {v:?}"));
                }
            };
            let ptr = cx.interned_str(s)?;
            let call = cx.call_helper("graphix_arcstr_clone_from_static", &[ptr])?;
            let payload = call[0];
            let disc = cx.b.ins().iconst(types::I64, value_disc::STRING);
            let disc = const_stale_gate(cx.b, born, disc);
            Ok(CompiledExpr::new(disc, payload))
        }
        Some(AbiKind::Value) => {
            let ptr = cx.interned_value(value)?;
            let call = cx.call_helper("graphix_value_clone_from_static", &[ptr])?;
            let (r0, r1) = (call[0], call[1]);
            let disc = const_stale_gate(cx.b, born, r0);
            Ok(CompiledExpr::new(disc, r1))
        }
        Some(AbiKind::Null) => {
            let disc = cx.b.ins().iconst(types::I64, value_disc::NULL);
            let disc = const_stale_gate(cx.b, born, disc);
            let payload = cx.b.ins().iconst(types::I64, 0);
            Ok(CompiledExpr::new(disc, payload))
        }
        other => {
            Err(anyhow!("emit_clif: Constant of shape {other:?} — not yet supported"))
        }
    }
}

/// A `{k => v, ...}` map literal: one whose every key and value is a
/// compile-time constant is built here and emitted as an interned Value
/// constant; otherwise its keys and values, alternating, go into a value
/// buf that `graphix_map_finalize` turns into the map.
pub(crate) fn emit_map_new_node(
    cx: &mut BodyCx,
    entries: &[Node],
    typ: &Type,
) -> Result<CompiledExpr> {
    if let Some(v) = lowering::const_map(entries) {
        let typ = kernel_abi::freeze_for_abi(typ).unwrap_or_else(kernel_abi::map_type);
        return emit_const_node(cx, &v, &typ);
    }
    let (buf, discs) = emit_fields_into_buf(cx, None, entries)?;
    close_buf(cx);
    let check =
        entries.chunks_exact(2).any(|kv| kv[0].typ().orders_refs(cx.ctx.type_env));
    let (base, payload) = emit_unless_tainted(
        cx,
        &discs,
        |cx| {
            cx.call_helper("graphix_value_buf_drop", &[buf])?;
            Ok(())
        },
        |cx| {
            let check = cx.b.ins().iconst(types::I64, check as i64);
            let call = cx.call_helper("graphix_map_finalize", &[buf, check])?;
            Ok((cx.b.ins().band_imm_u(call[0], !STALE), call[1]))
        },
    )?;
    let disc = producer_disc(cx, base, &discs);
    Ok(CompiledExpr::new(disc, payload))
}

fn any_tainted(b: &mut FunctionBuilder, discs: &[ClifValue]) -> ClifValue {
    let mut or = discs[0];
    for &d in &discs[1..] {
        or = b.ins().bor(or, d);
    }
    is_tainted(b, or)
}

pub(super) fn emit_unless_tainted(
    cx: &mut BodyCx,
    discs: &[ClifValue],
    on_tainted: impl FnOnce(&mut BodyCx) -> Result<()>,
    on_live: impl FnOnce(&mut BodyCx) -> Result<(ClifValue, ClifValue)>,
) -> Result<(ClifValue, ClifValue)> {
    if discs.is_empty() {
        return on_live(cx);
    }
    let tainted = any_tainted(cx.b, discs);
    let skip_bl = cx.b.create_block();
    let live_bl = cx.b.create_block();
    let merge = cx.b.create_block();
    cx.b.append_block_param(merge, types::I64);
    cx.b.append_block_param(merge, types::I64);
    cx.b.ins().brif(tainted, skip_bl, &[], live_bl, &[]);
    cx.b.switch_to_block(skip_bl);
    cx.b.seal_block(skip_bl);
    on_tainted(cx)?;
    let d_bot = cx.b.ins().iconst(types::I64, value_disc::NULL | TAINT);
    let p_bot = cx.b.ins().iconst(types::I64, 0);
    cx.b.ins().jump(merge, &[BlockArg::Value(d_bot), BlockArg::Value(p_bot)]);
    cx.b.switch_to_block(live_bl);
    cx.b.seal_block(live_bl);
    let (d_live, p_live) = on_live(cx)?;
    cx.b.ins().jump(merge, &[BlockArg::Value(d_live), BlockArg::Value(p_live)]);
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let params = cx.b.block_params(merge);
    Ok((params[0], params[1]))
}

/// The local at `index`, borrowed, as a local of kind `to` (its own where
/// `None`), and that kind. A scalar widens to a value's payload, and a
/// string's and a composite's words are a value's. A value local narrows
/// to the kind its reader declares: a value of another kind, which only a
/// tainted local holds, reads as that kind's empty placeholder.
pub(super) fn read_local_as(
    cx: &mut BodyCx,
    index: usize,
    to: Option<LocalKind>,
) -> Result<(CompiledExpr, LocalKind)> {
    let (vv, from) = {
        let l = &cx.env.locals[index];
        (l.words, l.kind)
    };
    let to = to.unwrap_or(from);
    // A wake reads a standing binding with its STALE disc intact; only a
    // genuine init upgrades: the kernel's at the boundary, a slot's here.
    let disc = cx.read_disc(index);
    let payload = cx.b.use_var(vv.payload);
    let narrowed = |cx: &mut BodyCx, base: i64, payload: ClifValue| {
        let tags = cx.b.ins().band_imm_u(disc, TAGS);
        CompiledExpr::new(cx.b.ins().bor_imm_u(tags, base), payload)
    };
    let held_or = |cx: &mut BodyCx, base: i64, empty: &str| -> Result<CompiledExpr> {
        let cd = clean_disc(cx.b, disc);
        let holds = cx.b.ins().icmp_imm_s(IntCC::Equal, cd, base);
        let empty = cx.call_helper(empty, &[])?[0];
        let payload = cx.b.ins().select(holds, payload, empty);
        Ok(narrowed(cx, base, payload))
    };
    let cv = match (from, to) {
        (from, to) if from == to => CompiledExpr::new(disc, payload),
        (LocalKind::Scalar(p), LocalKind::Value) => {
            CompiledExpr::new(disc, scalar_to_payload_i64(cx.b, p, payload))
        }
        (LocalKind::String | LocalKind::Composite, LocalKind::Value) => {
            CompiledExpr::new(disc, payload)
        }
        (LocalKind::Value, LocalKind::Scalar(p)) => {
            let base = prim_to_value_disc(p);
            let mut value = cast_u64_to_prim(cx.b, payload, p);
            if p == PrimType::Bool {
                let cd = clean_disc(cx.b, disc);
                let holds = cx.b.ins().icmp_imm_s(IntCC::Equal, cd, base);
                let zero = zero_const(cx.b, p);
                value = cx.b.ins().select(holds, value, zero);
            }
            narrowed(cx, base, value)
        }
        // the static empty string owns nothing
        (LocalKind::Value, LocalKind::String) => {
            held_or(cx, value_disc::STRING, "graphix_arcstr_empty")?
        }
        (LocalKind::Value, LocalKind::Composite) => {
            held_or(cx, value_disc::ARRAY, "graphix_valarray_empty_borrowed")?
        }
        (from, to) => bail!(
            "emit_clif: a read of `{}` as a {to:?} where the local holds a {from:?}",
            cx.env.locals[index].name
        ),
    };
    Ok((cv, to))
}

/// A binding read: the local's disc (with any `TAINT`/`STALE`) and its
/// payload, in the representation the read's type `typ` declares.
pub(crate) fn emit_ref_node(
    cx: &mut BodyCx,
    spec: &Expr,
    id: BindId,
    typ: &Type,
) -> Result<CompiledExpr> {
    // BindId first (exact under shadowing); a synthetic Ref has no name
    // and resolves by id alone.
    let name = ref_local_name(spec);
    let index = cx.env.position(id, name);
    if index.is_none() && crate::dbgenv::gxdbg_refmiss() {
        eprintln!(
            "REFMISS `{name:?}` id={id:?} locals={:?}",
            cx.env
                .locals
                .iter()
                .map(|l| (l.name.as_str(), l.bind_id))
                .collect::<Vec<_>>()
        );
    }
    let index = index.ok_or_else(|| {
        anyhow!("emit_clif: undefined local `{}` ({id:?})", name.unwrap_or("<synthetic>"))
    })?;
    // a local holds a value of its binding's type, which no read types ⊥
    if typ.with_deref(|t| matches!(t, Some(Type::Bottom))) {
        bail!(
            "emit_clif: a read of `{}` typed ⊥ where the local holds a {:?}",
            name.unwrap_or("<synthetic>"),
            cx.env.locals[index].kind
        )
    }
    let declared = cx.node_kind(typ).and_then(LocalKind::of);
    match read_local_as(cx, index, declared)? {
        // Each consumer gets its own ArcStr ref; the slot keeps its own
        // until scope exit.
        (cv, LocalKind::String) => {
            let call = cx.call_helper("graphix_arcstr_clone", &[cv.payload])?;
            Ok(CompiledExpr::new(cv.disc, call[0]))
        }
        // Non-scalar kinds are borrowed reads: the env owns the slot and
        // consumers clone when they need ownership.
        (cv, _) => Ok(cv),
    }
}

/// A node must emit the representation its own type declares, since
/// consumers classify on `abi_kind(node.typ())`. Arithmetic computes
/// in the operands' scalar; if the node's type froze to a Value shape,
/// widen the payload (a scalar's disc is already its Value disc).
fn widen_to_declared_repr(
    cx: &mut BodyCx,
    out_typ: &Type,
    prim: PrimType,
    cv: CompiledExpr,
) -> CompiledExpr {
    match kernel_abi::freeze_for_abi_normalized(out_typ)
        .as_ref()
        .and_then(|t| kernel_abi::abi_kind(t))
    {
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            let payload = scalar_to_payload_i64(cx.b, prim, cv.payload);
            CompiledExpr::new(cv.disc, payload)
        }
        _ => cv,
    }
}

/// Arithmetic: `compile_bin` on register scalars with the integer
/// div/mod guard; a numeric type with no register form (a decimal, a
/// varint) through the Value helpers.
pub(crate) fn emit_arith_node(
    cx: &mut BodyCx,
    op: ArithOp,
    spec: &Expr,
    out_typ: &Type,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    match (cx.node_kind(lhs.typ()), cx.node_kind(rhs.typ())) {
        (Some(AbiKind::Value), Some(AbiKind::Value | AbiKind::Scalar(_)))
        | (Some(AbiKind::Scalar(_)), Some(AbiKind::Value)) => {
            emit_value_arith_node(cx, op, false, Some(spec), lhs, rhs)
        }
        (Some(AbiKind::Scalar(prim)), Some(AbiKind::Scalar(rprim))) if prim == rprim => {
            let lcv = lhs.emit_clif(cx)?;
            let rcv = rhs.emit_clif(cx)?;
            let l = lcv.payload;
            let r = rcv.payload;
            let base = scalar_disc(cx.b, prim);
            let disc = propagate_flags(cx.b, base, &[lcv.disc, rcv.disc]);
            let int_div = matches!(op, ArithOp::Div | ArithOp::Mod) && prim.is_integer();
            let (value, disc) = if int_div && node_int_div_may_bottom(lhs, rhs, prim) {
                let (value, bad, zero) = emit_int_div(cx, op, prim, l, r)?;
                report_int_div(cx, op, spec, disc, bad, zero)?;
                (value, taint_if(cx.b, disc, bad))
            } else {
                (emit_scalar_bin(cx, op, prim, l, r)?, disc)
            };
            Ok(widen_to_declared_repr(cx, out_typ, prim, CompiledExpr::new(disc, value)))
        }
        (Some(AbiKind::Unit), _) | (_, Some(AbiKind::Unit)) => {
            let Some(out_kind) = cx.node_kind(out_typ) else {
                return Err(fusion::blocker(
                    spec,
                    format_compact!(
                        "emit_clif: arith result of non-ABI type {}",
                        Brief(out_typ)
                    ),
                ));
            };
            let lcv = lhs.emit_clif(cx)?;
            super::flow::emit_discard_result(cx, lhs, lcv)?;
            let rcv = rhs.emit_clif(cx)?;
            super::flow::emit_discard_result(cx, rhs, rcv)?;
            let bot = emit_bottom_of_kind(cx, out_kind)?;
            let disc = propagate_flags(cx.b, bot.disc, &[lcv.disc, rcv.disc]);
            Ok(CompiledExpr::new(disc, bot.payload))
        }
        _ => Err(fusion::blocker(
            spec,
            format_compact!(
                "emit_clif: arith operands of incompatible types {} and {}",
                Brief(lhs.typ()),
                Brief(rhs.typ())
            ),
        )),
    }
}

/// `l op r` over register scalars of `prim`. Cranelift has no `frem`: a
/// float `%` is Rust's, the node-walk's.
fn emit_scalar_bin(
    cx: &mut BodyCx,
    op: ArithOp,
    prim: PrimType,
    l: ClifValue,
    r: ClifValue,
) -> Result<ClifValue> {
    match (op, prim) {
        (ArithOp::Mod, PrimType::F32) => {
            Ok(cx.call_helper("graphix_f32_rem", &[l, r])?[0])
        }
        (ArithOp::Mod, PrimType::F64) => {
            Ok(cx.call_helper("graphix_f64_rem", &[l, r])?[0])
        }
        _ => compile_bin(cx.b, op, prim, l, r),
    }
}

/// An integer `/` or `%` over `prim` with its divisor made safe: the
/// value, whether the operation fails (a zero divisor, a signed `MIN /
/// -1`) and whether its divisor is zero. `x % -1` is `x % 1`, 0, without
/// the `MIN % -1` the hardware traps on.
fn emit_int_div(
    cx: &mut BodyCx,
    op: ArithOp,
    prim: PrimType,
    l: ClifValue,
    r: ClifValue,
) -> Result<(ClifValue, ClifValue, ClifValue)> {
    let is_zero = cx.b.ins().icmp_imm_s(IntCC::Equal, r, 0);
    let (bad, divisor_one) = match (prim.signed_int_min(), op) {
        (None, _) => (is_zero, is_zero),
        (Some(_), ArithOp::Mod) => {
            let is_neg1 = cx.b.ins().icmp_imm_s(IntCC::Equal, r, -1);
            (is_zero, cx.b.ins().bor(is_zero, is_neg1))
        }
        (Some(min), _) => {
            let is_min = cx.b.ins().icmp_imm_s(IntCC::Equal, l, min);
            let is_neg1 = cx.b.ins().icmp_imm_s(IntCC::Equal, r, -1);
            let overflow = cx.b.ins().band(is_min, is_neg1);
            let bad = cx.b.ins().bor(is_zero, overflow);
            (bad, bad)
        }
    };
    let one = cx.b.ins().iconst(prim_to_clif(prim), 1);
    let safe_r = cx.b.ins().select(divisor_one, one, r);
    Ok((compile_bin(cx.b, op, prim, l, safe_r)?, bad, is_zero))
}

/// Report an integer division that bottoms as the node-walk does: its
/// site and the failure, once a fire of an operand. `disc` is the
/// operands' tags: a bottom operand fails nothing, and operands that
/// stand were reported when they fired.
fn report_int_div(
    cx: &mut BodyCx,
    op: ArithOp,
    spec: &Expr,
    disc: ClifValue,
    bad: ClifValue,
    zero: ClifValue,
) -> Result<()> {
    let site = crate::node::error::diagnostic_site(spec);
    let mut msg = |what: &str| {
        let m = format_compact!("arith error {site} \"{what}\"");
        cx.interned_str(&ArcStr::from(m.as_str()))
    };
    let by_zero = msg(match op {
        ArithOp::Mod => "attempt to calculate the remainder with a divisor of zero",
        _ => "attempt to divide by zero",
    })?;
    let overflow = msg("attempt to divide with overflow")?;
    let msg = cx.b.ins().select(zero, by_zero, overflow);
    let quiet = cx.b.ins().band_imm_u(disc, TAINT | STALE);
    let fired = cx.b.ins().icmp_imm_s(IntCC::Equal, quiet, 0);
    let report = cx.b.ins().band(bad, fired);
    let report_bl = cx.b.create_block();
    let cont_bl = cx.b.create_block();
    cx.b.set_cold_block(report_bl);
    cx.b.ins().brif(report, report_bl, &[], cont_bl, &[]);
    cx.b.switch_to_block(report_bl);
    cx.b.seal_block(report_bl);
    cx.call_helper("graphix_report_failure", &[msg])?;
    cx.b.ins().jump(cont_bl, &[]);
    cx.b.switch_to_block(cont_bl);
    cx.b.seal_block(cont_bl);
    Ok(())
}

/// An operand as a Value pair for a borrowing helper, uncloned; `owned`
/// is the kind to drop once the helper returned, `None` when there is
/// nothing to drop.
#[derive(Clone, Copy)]
struct ValueOperand {
    cv: CompiledExpr,
    owned: Option<LocalKind>,
}

fn emit_value_operand_node(cx: &mut BodyCx, node: &Node) -> Result<ValueOperand> {
    let kind = cx.node_kind(node.typ());
    let cv = match kind {
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            node.emit_clif(cx)?
        }
        Some(AbiKind::Scalar(_) | AbiKind::Null | AbiKind::String) => {
            emit_owned_value_operand_node(cx, node)?
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let cv = node.emit_clif(cx)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
            CompiledExpr::new(propagate_flags(cx.b, base, &[cv.disc]), cv.payload)
        }
        other => {
            return Err(fusion::blocker(
                node.spec(),
                format_compact!("emit_clif: value operand has unexpected type {other:?}"),
            ));
        }
    };
    let owned = kind.and_then(|k| owned_drop_kind(k, node_composite_source(cx, node)));
    Ok(ValueOperand { cv, owned })
}

/// Two operands for a borrowing helper, the first held while the
/// second emits, so a pending exit there frees it.
fn emit_value_pair(
    cx: &mut BodyCx,
    lhs: &Node,
    rhs: &Node,
) -> Result<(ValueOperand, ValueOperand)> {
    let l = emit_value_operand_node(cx, lhs)?;
    let r = with_held(cx, l, |cx| emit_value_operand_node(cx, rhs))?;
    Ok((l, r))
}

/// `f`'s emission with `op`, when owned, held for a pending exit there.
fn with_held<T>(
    cx: &mut BodyCx,
    op: ValueOperand,
    f: impl FnOnce(&mut BodyCx) -> Result<T>,
) -> Result<T> {
    let Some(kind) = op.owned else { return f(cx) };
    cx.hold(kind, op.cv);
    let r = f(cx);
    cx.release();
    r
}

/// Drop what a borrowing helper's operands own.
fn drop_operands(cx: &mut BodyCx, ops: &[ValueOperand]) -> Result<()> {
    for op in ops {
        if let Some(kind) = op.owned {
            emit_owned_drop(cx.b, cx.ctx, kind, op.cv)?;
        }
    }
    Ok(())
}

/// Checked arithmetic (`+?` / `-?` / `*?` / `/?` / `%?`). The result is
/// a Value: the scalar, or the catchable `ArithError` (Nullable wire
/// shape) — never bottom. Over one integer prim the success path is
/// inline, and a failure builds its error through
/// `graphix_value_checked_<op>`, the node-walk's `node::op::arith`
/// core; over one float prim it is the unchecked operation, since float
/// arithmetic follows IEEE and never fails; any other operands take
/// that helper every time, borrowed.
pub(crate) fn emit_checked_arith_node(
    cx: &mut BodyCx,
    op: ArithOp,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    match (cx.node_kind(lhs.typ()), cx.node_kind(rhs.typ())) {
        (Some(AbiKind::Scalar(p)), Some(AbiKind::Scalar(q)))
            if p == q && p.is_integer() =>
        {
            emit_checked_int_arith(cx, op, p, lhs, rhs)
        }
        (Some(AbiKind::Scalar(p)), Some(AbiKind::Scalar(q)))
            if p == q && p.is_float() =>
        {
            let lcv = lhs.emit_clif(cx)?;
            let rcv = rhs.emit_clif(cx)?;
            let value = emit_scalar_bin(cx, op, p, lcv.payload, rcv.payload)?;
            let base = scalar_disc(cx.b, p);
            let disc = propagate_flags(cx.b, base, &[lcv.disc, rcv.disc]);
            Ok(CompiledExpr::new(disc, scalar_to_payload_i64(cx.b, p, value)))
        }
        _ => emit_value_arith_node(cx, op, true, None, lhs, rhs),
    }
}

/// [`emit_checked_arith_node`] over two integers of `prim`: the operation
/// and whether it fails (an overflow, a zero divisor, `MIN / -1`) in
/// plain instructions every host lowers.
fn emit_checked_int_arith(
    cx: &mut BodyCx,
    op: ArithOp,
    prim: PrimType,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    let lcv = lhs.emit_clif(cx)?;
    let rcv = rhs.emit_clif(cx)?;
    let (l, r) = (lcv.payload, rcv.payload);
    let signed = prim.is_signed();
    let ty = prim_to_clif(prim);
    let (value, bad) = match op {
        ArithOp::Div | ArithOp::Mod => {
            let (value, bad, _) = emit_int_div(cx, op, prim, l, r)?;
            (value, bad)
        }
        // narrower than 64 bits: the exact result in 64, then whether it
        // fits back
        _ if ty != types::I64 => {
            let (wl, wr) = match signed {
                true => {
                    (cx.b.ins().sextend(types::I64, l), cx.b.ins().sextend(types::I64, r))
                }
                false => {
                    (cx.b.ins().uextend(types::I64, l), cx.b.ins().uextend(types::I64, r))
                }
            };
            let wide = match op {
                ArithOp::Add => cx.b.ins().iadd(wl, wr),
                ArithOp::Sub => cx.b.ins().isub(wl, wr),
                _ => cx.b.ins().imul(wl, wr),
            };
            let value = cx.b.ins().ireduce(ty, wide);
            let back = match signed {
                true => cx.b.ins().sextend(types::I64, value),
                false => cx.b.ins().uextend(types::I64, value),
            };
            (value, cx.b.ins().icmp(IntCC::NotEqual, back, wide))
        }
        ArithOp::Add => {
            let v = cx.b.ins().iadd(l, r);
            let bad = match signed {
                // both operands' signs differ from the result's
                true => {
                    let a = cx.b.ins().bxor(l, v);
                    let b = cx.b.ins().bxor(r, v);
                    let both = cx.b.ins().band(a, b);
                    cx.b.ins().icmp_imm_s(IntCC::SignedLessThan, both, 0)
                }
                false => cx.b.ins().icmp(IntCC::UnsignedLessThan, v, l),
            };
            (v, bad)
        }
        ArithOp::Sub => {
            let v = cx.b.ins().isub(l, r);
            let bad = match signed {
                // the operands' signs differ and the result's is not l's
                true => {
                    let a = cx.b.ins().bxor(l, r);
                    let b = cx.b.ins().bxor(l, v);
                    let both = cx.b.ins().band(a, b);
                    cx.b.ins().icmp_imm_s(IntCC::SignedLessThan, both, 0)
                }
                false => cx.b.ins().icmp(IntCC::UnsignedLessThan, l, r),
            };
            (v, bad)
        }
        ArithOp::Mul => {
            let v = cx.b.ins().imul(l, r);
            let bad = match signed {
                // the high word is not the low word's sign
                true => {
                    let hi = cx.b.ins().smulhi(l, r);
                    let sign = cx.b.ins().sshr_imm_u(v, 63);
                    cx.b.ins().icmp(IntCC::NotEqual, hi, sign)
                }
                false => {
                    let hi = cx.b.ins().umulhi(l, r);
                    cx.b.ins().icmp_imm_s(IntCC::NotEqual, hi, 0)
                }
            };
            (v, bad)
        }
    };
    let merge = cx.b.create_block();
    cx.b.append_block_param(merge, types::I64);
    cx.b.append_block_param(merge, types::I64);
    let (ok_bl, bad_bl) = (cx.b.create_block(), cx.b.create_block());
    cx.b.ins().brif(bad, bad_bl, &[], ok_bl, &[]);
    cx.b.switch_to_block(ok_bl);
    cx.b.seal_block(ok_bl);
    let disc = scalar_disc(cx.b, prim);
    let payload = scalar_to_payload_i64(cx.b, prim, value);
    cx.b.ins().jump(merge, &[BlockArg::Value(disc), BlockArg::Value(payload)]);
    cx.b.switch_to_block(bad_bl);
    cx.b.seal_block(bad_bl);
    let helper = match op {
        ArithOp::Add => "graphix_value_checked_add",
        ArithOp::Sub => "graphix_value_checked_sub",
        ArithOp::Mul => "graphix_value_checked_mul",
        ArithOp::Div => "graphix_value_checked_div",
        ArithOp::Mod => "graphix_value_checked_rem",
    };
    let (ld, lp) = (scalar_disc(cx.b, prim), scalar_to_payload_i64(cx.b, prim, l));
    let (rd, rp) = (scalar_disc(cx.b, prim), scalar_to_payload_i64(cx.b, prim, r));
    let call = cx.call_helper(helper, &[ld, lp, rd, rp])?;
    let (ed, ep) = (call[0], call[1]);
    cx.b.ins().jump(merge, &[BlockArg::Value(ed), BlockArg::Value(ep)]);
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let (rdisc, rpay) = (cx.b.block_params(merge)[0], cx.b.block_params(merge)[1]);
    let disc = propagate_flags(cx.b, rdisc, &[lcv.disc, rcv.disc]);
    Ok(CompiledExpr::new(disc, rpay))
}

/// `lhs op rhs` through the Value helpers, which borrow both operands.
fn emit_value_arith_node(
    cx: &mut BodyCx,
    op: ArithOp,
    checked: bool,
    spec: Option<&Expr>,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    let (l, r) = emit_value_pair(cx, lhs, rhs)?;
    let helper = match (op, checked) {
        (ArithOp::Add, false) => "graphix_value_add",
        (ArithOp::Sub, false) => "graphix_value_sub",
        (ArithOp::Mul, false) => "graphix_value_mul",
        (ArithOp::Div, false) => "graphix_value_div",
        (ArithOp::Mod, false) => "graphix_value_rem",
        (ArithOp::Add, true) => "graphix_value_checked_add",
        (ArithOp::Sub, true) => "graphix_value_checked_sub",
        (ArithOp::Mul, true) => "graphix_value_checked_mul",
        (ArithOp::Div, true) => "graphix_value_checked_div",
        (ArithOp::Mod, true) => "graphix_value_checked_rem",
    };
    let call = match spec {
        Some(spec) => {
            let site = cx.interned_str(&crate::node::error::diagnostic_site(spec))?;
            cx.call_helper(
                helper,
                &[l.cv.disc, l.cv.payload, r.cv.disc, r.cv.payload, site],
            )?
        }
        None => {
            cx.call_helper(helper, &[l.cv.disc, l.cv.payload, r.cv.disc, r.cv.payload])?
        }
    };
    let (rdisc, rpay) = (call[0], call[1]);
    drop_operands(cx, &[l, r])?;
    let disc = propagate_flags(cx.b, rdisc, &[l.cv.disc, r.cv.disc]);
    Ok(CompiledExpr::new(disc, rpay))
}

/// Comparison: `compile_cmp` on scalar operands; on others, `==`/`!=`
/// by `Value` equality and the orderings by the total order of values,
/// through helpers that borrow both operands.
pub(crate) fn emit_cmp_node(
    cx: &mut BodyCx,
    op: CmpOp,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    if [lhs.typ(), rhs.typ()].iter().any(|t| match op {
        CmpOp::Eq | CmpOp::Ne => t.compares_refs(cx.ctx.type_env),
        _ => t.orders_refs(cx.ctx.type_env),
    }) {
        return Err(anyhow!(
            "emit_clif: comparison over references requires runtime context"
        ));
    }
    let lprim = kernel_abi::freeze_for_abi_normalized(lhs.typ())
        .as_ref()
        .and_then(|t| kernel_abi::scalar_prim(t));
    let rprim = kernel_abi::freeze_for_abi_normalized(rhs.typ())
        .as_ref()
        .and_then(|t| kernel_abi::scalar_prim(t));
    if let (Some(lp), Some(rp)) = (lprim, rprim)
        && lp == rp
    {
        let lcv = lhs.emit_clif(cx)?;
        let rcv = rhs.emit_clif(cx)?;
        let value = compile_cmp(cx.b, op, lp, lcv.payload, rcv.payload);
        let base = scalar_disc(cx.b, PrimType::Bool);
        let disc = propagate_flags(cx.b, base, &[lcv.disc, rcv.disc]);
        return Ok(CompiledExpr::new(disc, value));
    }
    for n in [lhs, rhs] {
        let t = n.typ();
        if matches!(cx.node_kind(t), Some(AbiKind::Unit) | None) {
            return Err(fusion::blocker(
                n.spec(),
                format_compact!(
                    "emit_clif: operand of type {} has no comparable runtime form",
                    Brief(t)
                ),
            ));
        }
    }
    let (l, r) = emit_value_pair(cx, lhs, rhs)?;
    let args = [l.cv.disc, l.cv.payload, r.cv.disc, r.cv.payload];
    let result = match op {
        CmpOp::Eq | CmpOp::Ne => {
            let call = cx.call_helper("graphix_value_eq", &args)?;
            let eq = call[0];
            match op {
                CmpOp::Ne => cx.b.ins().bxor_imm_u(eq, 1),
                _ => eq,
            }
        }
        CmpOp::Lt | CmpOp::Gt | CmpOp::Lte | CmpOp::Gte => {
            let call = cx.call_helper("graphix_value_cmp", &args)?;
            let ord = call[0];
            let cc = match op {
                CmpOp::Lt => IntCC::SignedLessThan,
                CmpOp::Gt => IntCC::SignedGreaterThan,
                CmpOp::Lte => IntCC::SignedLessThanOrEqual,
                _ => IntCC::SignedGreaterThanOrEqual,
            };
            cx.b.ins().icmp_imm_s(cc, ord, 0)
        }
    };
    drop_operands(cx, &[l, r])?;
    let base = scalar_disc(cx.b, PrimType::Bool);
    let disc = propagate_flags(cx.b, base, &[l.cv.disc, r.cv.disc]);
    Ok(CompiledExpr::new(disc, result))
}

/// Strict `band`/`bor`: both operands always evaluated, like the
/// node-walk's `bool_op!`.
pub(crate) fn emit_bool_node(
    cx: &mut BodyCx,
    op: BoolOp,
    lhs: &Node,
    rhs: &Node,
) -> Result<CompiledExpr> {
    for n in [lhs, rhs] {
        if cx.node_kind(n.typ()) != Some(AbiKind::Scalar(PrimType::Bool)) {
            return Err(fusion::blocker(
                n.spec(),
                format_compact!(
                    "emit_clif: boolean operand of non-bool type {}",
                    Brief(n.typ())
                ),
            ));
        }
    }
    let lcv = lhs.emit_clif(cx)?;
    let rcv = rhs.emit_clif(cx)?;
    let value = match op {
        BoolOp::And => cx.b.ins().band(lcv.payload, rcv.payload),
        BoolOp::Or => cx.b.ins().bor(lcv.payload, rcv.payload),
    };
    let base = scalar_disc(cx.b, PrimType::Bool);
    let disc = propagate_flags(cx.b, base, &[lcv.disc, rcv.disc]);
    Ok(CompiledExpr::new(disc, value))
}

/// Logical NOT.
pub(crate) fn emit_not_node(cx: &mut BodyCx, inner: &Node) -> Result<CompiledExpr> {
    if cx.node_kind(inner.typ()) != Some(AbiKind::Scalar(PrimType::Bool)) {
        return Err(fusion::blocker(
            inner.spec(),
            format_compact!(
                "emit_clif: logical not operand of non-bool type {}",
                Brief(inner.typ())
            ),
        ));
    }
    let cv = inner.emit_clif(cx)?;
    let one = cx.b.ins().iconst(types::I8, 1);
    let value = cx.b.ins().bxor(cv.payload, one);
    let base = scalar_disc(cx.b, PrimType::Bool);
    let disc = propagate_flags(cx.b, base, &[cv.disc]);
    Ok(CompiledExpr::new(disc, value))
}

/// `-x` on a register scalar or a borrowed Value.
pub(crate) fn emit_neg_node(
    cx: &mut BodyCx,
    inner: &Node,
    out_typ: &Type,
) -> Result<CompiledExpr> {
    let Some(prim) = freeze_node_typ(cx.ctx, inner.typ())
        .as_ref()
        .and_then(|t| kernel_abi::scalar_prim(t))
    else {
        let operand = emit_value_operand_node(cx, inner)?;
        let call =
            cx.call_helper("graphix_value_neg", &[operand.cv.disc, operand.cv.payload])?;
        let (disc, payload) = (call[0], call[1]);
        drop_operands(cx, &[operand])?;
        let disc = propagate_flags(cx.b, disc, &[operand.cv.disc]);
        return Ok(CompiledExpr::new(disc, payload));
    };
    let cv = inner.emit_clif(cx)?;
    let value = if prim.is_integer() {
        cx.b.ins().ineg(cv.payload)
    } else {
        cx.b.ins().fneg(cv.payload)
    };
    let base = scalar_disc(cx.b, prim);
    let disc = propagate_flags(cx.b, base, &[cv.disc]);
    Ok(widen_to_declared_repr(cx, out_typ, prim, CompiledExpr::new(disc, value)))
}

/// `cast<T>(x)`.
pub(crate) fn emit_cast_node(
    cx: &mut BodyCx,
    inner: &Node,
    target: &Type,
    expr_id: ExprId,
) -> Result<CompiledExpr> {
    if let Some(cast) = lowering::inline_cast(inner.typ(), target) {
        let tgt = cast.tgt();
        let cv = inner.emit_clif(cx)?;
        let value = compile_cast(cx.b, cv.payload, cast);
        let base = scalar_disc(cx.b, tgt);
        let disc = propagate_flags(cx.b, base, &[cv.disc]);
        // The cast node's static type is the fallible `[T, Error]`
        // union, so consumers expect the 2-word Value payload; the
        // qop unwrap narrows back.
        let payload = scalar_to_payload_i64(cx.b, tgt, value);
        return Ok(CompiledExpr::new(disc, payload));
    }
    // Otherwise the discovered `SiteDispatch::Cast` site calls
    // `target.cast_value`, the node-walk's own fn; the `[T, Error]`
    // result rides the 2-word Value shape.
    let info = match cx.builtin_site(expr_id) {
        Some(i) => i.clone(),
        None => {
            return Err(anyhow!(
                "emit_clif: cast site {expr_id:?} not discovered — doesn't fuse"
            ));
        }
    };
    emit_builtin_call_node(cx, &info, &[inner], &[0])
}

/// String interpolation `"x is [x]"`: push each part into a heap
/// `String` (string parts consumed, scalars Display-rendered, any other
/// part rendered at its type `typs[i]` as the node-walk renders it) and
/// finalize to an owned ArcStr.
pub(crate) fn emit_string_interpolate_node(
    cx: &mut BodyCx,
    args: &[Node],
    typs: &[Type],
) -> Result<CompiledExpr> {
    enum InterpPart<'a> {
        Str(ClifValue),
        Scalar(PrimType, ClifValue),
        Val(CompiledExpr, &'a Type),
    }
    let mut parts: SmallVec<[InterpPart; 8]> = SmallVec::new();
    let mut part_discs: SmallVec<[ClifValue; 8]> = SmallVec::new();
    let mut held_count = 0usize;
    // XCR gemini for gemini: [bug/high] `emit_string_interpolate_node` evaluates each
    // interpolation part and immediately calls `graphix_string_buf_push_value` (which
    // checks only that single part's `is_bottom` bit and dispatches `Display::fmt`
    // hooks via `TVal`) without checking whether another part of the interpolation is
    // tainted. By contrast, `StringInterpolate::update` evaluates all parts first and
    // short-circuits via `dense_gate!` without formatting any part when any part is
    // bottom. Consequently, when one part is bottom (`never()` or `y$` on `null`) and
    // another part has a diverging or panicking `Display` impl, the JIT still runs
    // `Display::fmt` and hangs or hits the activation budget while the interpreter
    // completes cleanly. Evaluate all parts first (holding owned operands across
    // sibling emissions), check `any_tainted` across `part_discs`, and skip `StringBuf`
    // formatting when tainted (dropping owned parts and returning an empty tainted
    // `ArcStr` with `propagate_flags` over `part_discs`). probe:
    // design/review-2026-12-12/repro/f-nodes-scalar-interp-tainted-display-hook.gx
    // (f-nodes-scalar-02)
    // 2026-12-13 gemini: emit_string_interpolate_node evaluates all parts before
    // branching on taint, skipping StringBuf/Display and dropping owned parts when
    // tainted; pin lang::cr_w2d::f_nodes_scalar_02_interp_tainted_skips_display_hook
    for (part, typ) in args.iter().zip(typs.iter()) {
        match cx.node_kind(part.typ()) {
            Some(AbiKind::String) => {
                let cv = part.emit_clif(cx)?;
                cx.hold(LocalKind::String, cv);
                held_count += 1;
                part_discs.push(cv.disc);
                parts.push(InterpPart::Str(cv.payload));
            }
            Some(AbiKind::Scalar(p)) => {
                let cv = part.emit_clif(cx)?;
                part_discs.push(cv.disc);
                parts.push(InterpPart::Scalar(p, cv.payload));
            }
            Some(AbiKind::Unit) => {
                return Err(fusion::blocker(
                    part.spec(),
                    "emit_clif: string-interpolate part has unexpected type Unit".into(),
                ));
            }
            Some(_) => {
                let cv = emit_owned_value_operand_node(cx, part)?;
                cx.hold(LocalKind::Value, cv);
                held_count += 1;
                part_discs.push(cv.disc);
                parts.push(InterpPart::Val(cv, typ));
            }
            None => {
                return Err(anyhow!(
                    "emit_clif: string-interpolate part of type {} has no ABI kind",
                    Brief(part.typ())
                ));
            }
        }
    }
    for _ in 0..held_count {
        cx.release();
    }
    let payload = if parts.is_empty() {
        cx.call_helper("graphix_arcstr_empty", &[])?[0]
    } else {
        let tainted = any_tainted(cx.b, &part_discs);
        let skip_bl = cx.b.create_block();
        let live_bl = cx.b.create_block();
        let merge = cx.b.create_block();
        cx.b.append_block_param(merge, types::I64);
        cx.b.ins().brif(tainted, skip_bl, &[], live_bl, &[]);

        cx.b.switch_to_block(skip_bl);
        cx.b.seal_block(skip_bl);
        let str_disc = cx.b.ins().iconst(types::I64, value_disc::STRING);
        for part in &parts {
            match *part {
                InterpPart::Str(s) => {
                    emit_owned_drop(
                        cx.b,
                        cx.ctx,
                        LocalKind::String,
                        CompiledExpr::new(str_disc, s),
                    )?;
                }
                InterpPart::Scalar(_, _) => {}
                InterpPart::Val(cv, _) => {
                    emit_owned_drop(cx.b, cx.ctx, LocalKind::Value, cv)?;
                }
            }
        }
        let empty = cx.call_helper("graphix_arcstr_empty", &[])?[0];
        cx.b.ins().jump(merge, &[BlockArg::Value(empty)]);

        cx.b.switch_to_block(live_bl);
        cx.b.seal_block(live_bl);
        let buf = cx.call_helper("graphix_string_buf_new", &[])?[0];
        open_buf(cx, BufKind::String, buf);
        for part in &parts {
            match *part {
                InterpPart::Str(s) => {
                    cx.call_helper("graphix_string_buf_push_arcstr", &[buf, s])?;
                }
                InterpPart::Scalar(p, v) => {
                    cx.call_helper(string_buf_push_helper(p), &[buf, v])?;
                }
                InterpPart::Val(cv, typ) => {
                    let typ = cx.interned_type(typ)?;
                    cx.call_helper(
                        "graphix_string_buf_push_value",
                        &[buf, typ, cv.disc, cv.payload],
                    )?;
                }
            }
        }
        close_buf(cx);
        let finalized = cx.call_helper("graphix_string_buf_finalize", &[buf])?[0];
        cx.b.ins().jump(merge, &[BlockArg::Value(finalized)]);

        cx.b.switch_to_block(merge);
        cx.b.seal_block(merge);
        cx.b.block_params(merge)[0]
    };
    let base = cx.b.ins().iconst(types::I64, value_disc::STRING);
    let disc = propagate_flags(cx.b, base, &part_discs);
    Ok(CompiledExpr::new(disc, payload))
}

/// Compile an operand as an owned `(disc, payload)` Value for a
/// consuming helper. A scalar widens its payload (its disc is already
/// the Value disc); String/composite bits are already the Value payload
/// word, so only the disc is minted with the source's flags folded on.
pub(crate) fn emit_owned_value_operand_node(
    cx: &mut BodyCx,
    node: &Node,
) -> Result<CompiledExpr> {
    // Normalized: a select's type is its raw arm union, its emission
    // follows the normalized one.
    let kind = cx.node_kind(node.typ());
    match kind {
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            // A missing 2-word input is a `Value::Null` placeholder the
            // helpers run harmlessly on; its taint guards the result.
            let cv = node.emit_clif(cx)?;
            let (disc, payload) = ensure_owned_value_src(
                cx,
                node_composite_source(cx, node),
                cv.disc,
                cv.payload,
            )?;
            Ok(CompiledExpr::new(disc, payload))
        }
        Some(AbiKind::Scalar(p)) => {
            let cv = node.emit_clif(cx)?;
            let payload = scalar_to_payload_i64(cx.b, p, cv.payload);
            Ok(CompiledExpr::new(cv.disc, payload))
        }
        Some(AbiKind::String) => {
            // Fold the source's flags on, else a placeholder input's `""`
            // computes an untainted result.
            let cv = node.emit_clif(cx)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::STRING);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            Ok(CompiledExpr::new(disc, cv.payload))
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            // Same flag fold as the String arm: an empty placeholder must
            // not compute an untainted result.
            let cv = node.emit_clif(cx)?;
            let bits = ensure_owned_composite_src(
                cx,
                node_composite_source(cx, node),
                cv.payload,
            )?;
            let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            Ok(CompiledExpr::new(disc, bits))
        }
        // A Null node's raw pair is already a valid Value.
        Some(AbiKind::Null) => node.emit_clif(cx),
        other => Err(fusion::blocker(
            node.spec(),
            format_compact!("emit_clif: value operand has unexpected type {other:?}"),
        )),
    }
}

/// An owned value-shaped production narrowed to a specific target ABI
/// kind (`Array`/`Tuple`/`Struct`, `String`, `Scalar`, or `Null`): a
/// present value's payload is decoded as `target`, and a tainted one
/// drops whatever owned value it held and produces an owned empty
/// placeholder of `target`.
pub(crate) fn narrow_value_to_kind(
    cx: &mut BodyCx,
    cv: CompiledExpr,
    target: AbiKind,
) -> Result<CompiledExpr> {
    let pay_ty = match target {
        AbiKind::Scalar(p) => prim_to_clif(p),
        AbiKind::Array
        | AbiKind::Tuple
        | AbiKind::Struct
        | AbiKind::String
        | AbiKind::Null => types::I64,
        other => bail!("emit_clif: cannot narrow Value to {other:?}"),
    };
    let tainted = is_tainted(cx.b, cv.disc);
    let keep_bl = cx.b.create_block();
    let skip_bl = cx.b.create_block();
    let merge = cx.b.create_block();
    cx.b.append_block_param(merge, pay_ty);
    cx.b.ins().brif(tainted, skip_bl, &[], keep_bl, &[]);
    cx.b.switch_to_block(keep_bl);
    cx.b.seal_block(keep_bl);
    let kept = match target {
        AbiKind::Scalar(p) => cast_u64_to_prim(cx.b, cv.payload, p),
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct | AbiKind::String => cv.payload,
        AbiKind::Null => cx.b.ins().iconst(types::I64, 0),
        _ => unreachable!(),
    };
    cx.b.ins().jump(merge, &[BlockArg::Value(kept)]);
    cx.b.switch_to_block(skip_bl);
    cx.b.seal_block(skip_bl);
    emit_owned_drop(cx.b, cx.ctx, LocalKind::Value, cv)?;
    let empty = match target {
        AbiKind::Scalar(p) => zero_const(cx.b, p),
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => {
            cx.call_helper("graphix_valarray_empty", &[])?[0]
        }
        AbiKind::String => cx.call_helper("graphix_arcstr_empty", &[])?[0],
        AbiKind::Null => cx.b.ins().iconst(types::I64, 0),
        _ => unreachable!(),
    };
    cx.b.ins().jump(merge, &[BlockArg::Value(empty)]);
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let payload = cx.b.block_params(merge)[0];
    let base = match target {
        AbiKind::Scalar(p) => scalar_disc(cx.b, p),
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => {
            cx.b.ins().iconst(types::I64, value_disc::ARRAY)
        }
        AbiKind::String => cx.b.ins().iconst(types::I64, value_disc::STRING),
        AbiKind::Null => cx.b.ins().iconst(types::I64, value_disc::NULL),
        _ => unreachable!(),
    };
    let disc = propagate_flags(cx.b, base, &[cv.disc]);
    Ok(CompiledExpr::new(disc, payload))
}

/// Adapt an owned in-register call result produced in `produced_typ`'s
/// ABI shape to the `site_typ` shape the callsite promises (widening a
/// scalar to a Value, narrowing a Value to a specific shape, or dropping
/// to Unit).
pub(crate) fn adapt_call_result(
    cx: &mut BodyCx,
    site_typ: &Type,
    produced_typ: &Type,
    cv: CompiledExpr,
) -> Result<CompiledExpr> {
    let Some(site) = cx.node_kind(site_typ) else {
        return Err(anyhow!(
            "emit_clif: a call site of type {} has no kernel shape",
            Brief(site_typ)
        ));
    };
    let Some(prod) = cx.node_kind(produced_typ) else {
        return Err(anyhow!(
            "emit_clif: call result type {} has no kernel shape",
            Brief(produced_typ)
        ));
    };
    match (prod, site) {
        (AbiKind::Scalar(p1), AbiKind::Scalar(p2)) if p1 == p2 => Ok(cv),
        (AbiKind::Scalar(p), AbiKind::Variant | AbiKind::Nullable | AbiKind::Value) => {
            Ok(CompiledExpr::new(cv.disc, scalar_to_payload_i64(cx.b, p, cv.payload)))
        }
        (
            AbiKind::Array | AbiKind::Tuple | AbiKind::Struct,
            AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::Variant
            | AbiKind::Nullable
            | AbiKind::Value,
        )
        | (
            AbiKind::String,
            AbiKind::String | AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        )
        | (
            AbiKind::Null,
            AbiKind::Null | AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        )
        | (
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
        ) => Ok(cv),
        (
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value,
            target @ (AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::String
            | AbiKind::Scalar(_)
            | AbiKind::Null),
        ) => narrow_value_to_kind(cx, cv, target),
        (prod_k, AbiKind::Unit) => {
            if let Some(k) = owned_drop_kind(prod_k, CompositeSource::Owned) {
                emit_owned_drop(cx.b, cx.ctx, k, cv)?;
            }
            let base = cx.b.ins().iconst(types::I64, value_disc::NULL);
            let disc = propagate_flags(cx.b, base, &[cv.disc]);
            let zero = cx.b.ins().iconst(types::I64, 0);
            Ok(CompiledExpr::new(disc, zero))
        }
        (prod_k, site_k) => Err(anyhow!(
            "emit_clif: call result shape {prod_k:?} does not match call site shape \
             {site_k:?} — subtree node-walks"
        )),
    }
}

/// Compile one producer field and push it into `buf`
/// ([`scaffold::push_field`]); returns the field's disc.
fn emit_push_field_node(
    cx: &mut BodyCx,
    buf: ClifValue,
    field: &Node,
) -> Result<ClifValue> {
    let typ = freeze_node_typ(cx.ctx, field.typ()).ok_or_else(|| {
        fusion::blocker(
            field.spec(),
            format_compact!(
                "emit_clif: producer field of type {} — not representable",
                Brief(field.typ())
            ),
        )
    })?;
    if matches!(kernel_abi::abi_kind(&typ), Some(AbiKind::Unit) | None) {
        return Err(fusion::blocker(
            field.spec(),
            format_compact!(
                "emit_clif: producer field of type {} — not representable",
                Brief(field.typ())
            ),
        ));
    }
    let cv = field.emit_clif(cx)?;
    scaffold::push_field(cx, buf, cv, &typ, node_composite_source(cx, field))?;
    Ok(cv.disc)
}

/// Emit `fields` (preceded by `marker` when given) into a fresh
/// registered value buf; returns the buf and the fields' discs.
fn emit_fields_into_buf(
    cx: &mut BodyCx,
    marker: Option<rep::Kind>,
    fields: &[Node],
) -> Result<(ClifValue, SmallVec<[ClifValue; 8]>)> {
    let cap =
        cx.b.ins().iconst(types::I64, (fields.len() + marker.is_some() as usize) as i64);
    let buf = open_value_buf(cx, cap)?;
    if let Some(kind) = marker {
        push_marker(cx, buf, kind)?;
    }
    let mut field_discs: SmallVec<[ClifValue; 8]> = SmallVec::new();
    for f in fields {
        field_discs.push(emit_push_field_node(cx, buf, f)?);
    }
    Ok((buf, field_discs))
}

/// A producer's disc: fires iff any field fired; zero fields is a
/// constant and fires where it is born.
fn producer_disc(
    cx: &mut BodyCx,
    base: ClifValue,
    field_discs: &[ClifValue],
) -> ClifValue {
    if field_discs.is_empty() {
        let born = cx.born_flag();
        const_stale_gate(cx.b, born, base)
    } else {
        propagate_flags(cx.b, base, field_discs)
    }
}

/// `[<a, b, c>]`: the elements are pushed into a value buf that
/// `graphix_list_finalize` turns into the list.
pub(crate) fn emit_list_new_node(
    cx: &mut BodyCx,
    fields: &[Node],
) -> Result<CompiledExpr> {
    let (buf, field_discs) = emit_fields_into_buf(cx, None, fields)?;
    close_buf(cx);
    let call = cx.call_helper("graphix_list_finalize", &[buf])?;
    let (base, payload) = (call[0], call[1]);
    let disc = producer_disc(cx, base, &field_discs);
    Ok(CompiledExpr::new(disc, payload))
}

/// Push the marker of `kind` onto `buf`: a tuple, struct or variant
/// opens with it.
pub(super) fn push_marker(
    cx: &mut BodyCx,
    buf: ClifValue,
    kind: rep::Kind,
) -> Result<()> {
    let kind = cx.b.ins().iconst(types::I64, kind as i64);
    cx.call_helper("graphix_value_buf_push_marker", &[buf, kind])?;
    Ok(())
}

/// Tuple literal (`kind` is the tuple marker) or array literal (none):
/// push each field, finalize into an owned ValArray.
pub(crate) fn emit_seq_new_node(
    cx: &mut BodyCx,
    kind: Option<rep::Kind>,
    fields: &[Node],
) -> Result<CompiledExpr> {
    let (buf, field_discs) = emit_fields_into_buf(cx, kind, fields)?;
    let payload = finalize_valarray(cx, buf)?;
    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    let disc = producer_disc(cx, base, &field_discs);
    Ok(CompiledExpr::new(disc, payload))
}

/// Push a struct's `[name, value]` pair onto its `outer` buf; `value`
/// pushes the field into the pair's buf and returns its disc.
fn push_struct_pair(
    cx: &mut BodyCx,
    outer: ClifValue,
    name: &ArcStr,
    value: impl FnOnce(&mut BodyCx, ClifValue) -> Result<ClifValue>,
) -> Result<ClifValue> {
    let cap = cx.b.ins().iconst(types::I64, 2);
    let pair = open_value_buf(cx, cap)?;
    let name_ptr = cx.interned_str(name)?;
    cx.call_helper("graphix_value_buf_push_arcstr", &[pair, name_ptr])?;
    let disc = value(cx, pair)?;
    let pair_bits = finalize_valarray(cx, pair)?;
    cx.call_helper("graphix_value_buf_push_array", &[outer, pair_bits])?;
    Ok(disc)
}

/// Struct literal: an outer ValArray of `[name, value]` pairs sorted by
/// name (the canonical struct layout).
pub(crate) fn emit_struct_new_node(
    cx: &mut BodyCx,
    names: &[ArcStr],
    fields: &[Node],
) -> Result<CompiledExpr> {
    if names.len() != fields.len() {
        return Err(anyhow!("emit_clif: struct literal name/field arity mismatch"));
    }
    let mut indexed: SmallVec<[(&ArcStr, &Node); 8]> =
        names.iter().zip(fields.iter()).collect();
    indexed.sort_by(|a, b| a.0.cmp(b.0));
    let cap = cx.b.ins().iconst(types::I64, indexed.len() as i64 + 1);
    let outer = open_value_buf(cx, cap)?;
    push_marker(cx, outer, rep::Kind::Struct)?;
    let mut field_discs: SmallVec<[ClifValue; 8]> = SmallVec::new();
    for (name, field) in indexed {
        // Names are interned constants; only the value discs gate freshness.
        let disc = push_struct_pair(cx, outer, name, |cx, pair| {
            emit_push_field_node(cx, pair, field)
        })?;
        field_discs.push(disc);
    }
    let payload = finalize_valarray(cx, outer)?;
    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    let disc = producer_disc(cx, base, &field_discs);
    Ok(CompiledExpr::new(disc, payload))
}

/// `{ source with f: v, ... }`: a new struct copying the source's sorted
/// pairs, reading unchanged fields from the source and emitting each
/// replacement. `Replace.index` is the field's sorted position when the
/// source is one struct shape; over a union of structs (whose field sets
/// may differ), `graphix_struct_with_entries` replaces by field name. The
/// bufs and an owned source are registered for pending-exit cleanup so a
/// may-bottom replacement does not leak them.
pub(crate) fn emit_struct_with_node(
    cx: &mut BodyCx,
    source: &Node,
    replace: &[crate::node::data::Replace],
) -> Result<CompiledExpr> {
    let frozen = freeze_node_typ(cx.ctx, source.typ()).ok_or_else(|| {
        anyhow!("emit_clif: struct-with source {} doesn't freeze", Brief(source.typ()))
    })?;
    let single_fields: Option<poolshark::local::LPooled<Vec<(ArcStr, Type)>>> =
        match &frozen {
            Type::Struct(flds) if replace.iter().all(|r| r.index.is_some()) => {
                Some(flds.iter().map(|(n, t, _)| (n.clone(), t.clone())).collect())
            }
            Type::Struct(_) => None,
            t if all_union_members(t, |m| matches!(m, Type::Struct(_))) => None,
            _ => bail!("emit_clif: struct-with source isn't a struct"),
        };
    let arr = emit_accessor_source_node(cx, source, AbiKind::Struct)?;
    let (arr_ptr, src_disc) = (arr.ptr, arr.disc);
    // A tainted source does not abort: the reads below are guarded and
    // its taint folds into the result. An owned source is held so a
    // bottom-abort before the finalize frees it.
    arr.hold(cx);
    // Fires iff the source or any replacement fired.
    let mut field_discs: SmallVec<[ClifValue; 8]> = smallvec![src_disc];
    let payload = match single_fields {
        Some(fields) => {
            let cap = cx.b.ins().iconst(types::I64, fields.len() as i64 + 1);
            let outer = open_value_buf(cx, cap)?;
            push_marker(cx, outer, rep::Kind::Struct)?;
            // a field's `[name, value]` pair is an unmarked array
            let pair = Type::Array(crate::Gc::new(Type::Any));
            for (i, (name, _)) in fields.iter().enumerate() {
                match replace.iter().find(|r| r.index == Some(i)) {
                    Some(r) => {
                        let disc = push_struct_pair(cx, outer, name, |cx, pair| {
                            emit_push_field_node(cx, pair, &r.n)
                        })?;
                        field_discs.push(disc);
                    }
                    // a kept field's `[name, value]` pair is the source's, shared
                    None => {
                        let idx =
                            cx.b.ins()
                                .iconst(types::I64, (crate::rep::STRUCT_BASE + i) as i64);
                        // Guarded: a tainted source's placeholder has no fields.
                        let cv = emit_taint_guarded_read(cx, src_disc, &pair, |cx| {
                            let read = ElementRead::ArrayIndex;
                            compile_element_read(cx.b, arr_ptr, idx, &pair, read, cx.ctx)
                        })?;
                        scaffold::push_field(
                            cx,
                            outer,
                            cv,
                            &pair,
                            CompositeSource::Owned,
                        )?;
                    }
                }
            }
            finalize_valarray(cx, outer)?
        }
        None => {
            let cap = cx.b.ins().iconst(types::I64, (replace.len() * 2) as i64);
            let pairs_buf = open_value_buf(cx, cap)?;
            for r in replace {
                let name_ptr = cx.interned_str(&r.name)?;
                cx.call_helper("graphix_value_buf_push_arcstr", &[pairs_buf, name_ptr])?;
                field_discs.push(emit_push_field_node(cx, pairs_buf, &r.n)?);
            }
            close_buf(cx);
            cx.call_helper("graphix_struct_with_entries", &[arr_ptr, pairs_buf])?[0]
        }
    };
    arr.drop_held(cx)?;
    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    let disc = propagate_flags(cx.b, base, &field_discs);
    Ok(CompiledExpr::new(disc, payload))
}

/// Variant constructor: `[marker, tag, p0, ...]`. With no payload it is
/// a constant and fires where it is born; else iff any payload fired.
pub(crate) fn emit_variant_new_node(
    cx: &mut BodyCx,
    tag: &ArcStr,
    payloads: &[Node],
) -> Result<CompiledExpr> {
    let tag_ptr = cx.interned_str(tag)?;
    let cap = cx.b.ins().iconst(types::I64, (payloads.len() + 2) as i64);
    let buf = open_value_buf(cx, cap)?;
    push_marker(cx, buf, rep::Kind::Variant)?;
    cx.call_helper("graphix_value_buf_push_arcstr", &[buf, tag_ptr])?;
    let mut payload_discs: SmallVec<[ClifValue; 8]> = SmallVec::new();
    for p in payloads {
        payload_discs.push(emit_push_field_node(cx, buf, p)?);
    }
    let bits = finalize_valarray(cx, buf)?;
    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    let disc = producer_disc(cx, base, &payload_discs);
    Ok(CompiledExpr::new(disc, bits))
}

fn all_union_members(t: &Type, mut pred: impl FnMut(&Type) -> bool) -> bool {
    match t {
        Type::Set(ms) if !ms.is_empty() => ms.iter().all(|m| pred(m)),
        _ => false,
    }
}

fn emit_accessor_source_node(
    cx: &mut BodyCx,
    source: &Node,
    want: AbiKind,
) -> Result<ArraySrc> {
    if cx.node_kind(source.typ()) == Some(want) {
        let ownership = node_composite_source(cx, source);
        let cv = source.emit_clif(cx)?;
        return Ok(ArraySrc {
            ptr: cv.payload,
            ownership,
            disc: cv.disc,
            parts: Parts::Array,
        });
    }
    let is_same_shape_union =
        freeze_node_typ(cx.ctx, source.typ()).is_some_and(|t| match want {
            AbiKind::Tuple => all_union_members(&t, |m| matches!(m, Type::Tuple(_))),
            AbiKind::Struct => all_union_members(&t, |m| matches!(m, Type::Struct(_))),
            _ => false,
        });
    if !is_same_shape_union {
        return Err(anyhow!(
            "emit_clif: accessor source of type {} isn't {want:?}",
            Brief(source.typ())
        ));
    }
    let ownership = node_composite_source(cx, source);
    let cv = source.emit_clif(cx)?;
    let tainted = is_tainted(cx.b, cv.disc);
    let read_bl = cx.b.create_block();
    let skip_bl = cx.b.create_block();
    let merge = cx.b.create_block();
    cx.b.append_block_param(merge, types::I64);
    cx.b.ins().brif(tainted, skip_bl, &[], read_bl, &[]);
    cx.b.switch_to_block(read_bl);
    cx.b.seal_block(read_bl);
    let helper = match ownership {
        CompositeSource::Owned => "graphix_value_into_array",
        CompositeSource::Borrowed => "graphix_value_into_array_borrowed",
    };
    let arr_ptr = cx.call_helper(helper, &[cv.disc, cv.payload])?[0];
    cx.b.ins().jump(merge, &[BlockArg::Value(arr_ptr)]);
    cx.b.switch_to_block(skip_bl);
    cx.b.seal_block(skip_bl);
    if ownership == CompositeSource::Owned {
        cx.call_helper("graphix_value_drop", &[cv.disc, cv.payload])?;
    }
    let empty = cx.call_helper("graphix_valarray_empty", &[])?[0];
    cx.b.ins().jump(merge, &[BlockArg::Value(empty)]);
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let ptr = cx.b.block_params(merge)[0];
    Ok(ArraySrc {
        ptr,
        ownership: CompositeSource::Owned,
        disc: cv.disc,
        parts: Parts::Array,
    })
}

/// A shape-safe, owned, tainted bottom of `elem`'s ABI kind for a
/// position with no value this cycle.
///
/// A bottom is a production, so its STALE bit folds from the governing
/// disc (a fresh bottom returned unfolded re-fires every cycle). The
/// absent-delivery twin, `select::placeholder_for_kind`, is
/// unconditionally standing.
pub(super) fn emit_bottom_placeholder(
    cx: &mut BodyCx,
    elem: &Type,
    governing: ClifValue,
) -> Result<CompiledExpr> {
    let kind = kernel_abi::abi_kind(elem)
        .ok_or_else(|| anyhow!("emit_clif: no placeholder for {}", Brief(elem)))?;
    emit_bottom_placeholder_of_kind(cx, kind, governing)
}

/// [`emit_bottom_placeholder`] for a placeholder of ABI kind `kind`.
pub(super) fn emit_bottom_placeholder_of_kind(
    cx: &mut BodyCx,
    kind: AbiKind,
    governing: ClifValue,
) -> Result<CompiledExpr> {
    let cv = emit_bottom_of_kind(cx, kind)?;
    let disc = propagate_flags(cx.b, cv.disc, &[governing]);
    Ok(CompiledExpr::new(disc, cv.payload))
}

/// `never(args)` as an expression node: evaluates and discards its
/// arguments and returns a STALE bottom placeholder of `typ`'s ABI kind
/// (`Value` for `Type::Bottom`).
pub(crate) fn emit_never_node(
    cx: &mut BodyCx,
    args: &[Node],
    typ: &Type,
) -> Result<CompiledExpr> {
    let kind = match cx.node_kind(typ) {
        Some(AbiKind::Unit) | None => AbiKind::Value,
        Some(k) => k,
    };
    emit_never(cx, args, kind)
}

/// `never(args)` as a value of ABI kind `kind`: its arguments run and
/// are discarded, and it is a STALE bottom, so its fire is the
/// enclosing select's scrutinee and consulted guards alone.
pub(super) fn emit_never(
    cx: &mut BodyCx,
    args: &[Node],
    kind: AbiKind,
) -> Result<CompiledExpr> {
    for arg in args.iter() {
        let av = arg.emit_clif(cx)?;
        super::flow::emit_discard_result(cx, arg, av)?;
    }
    let cv = emit_bottom_of_kind(cx, kind)?;
    Ok(CompiledExpr::new(cx.b.ins().bor_imm_u(cv.disc, STALE), cv.payload))
}

/// A fresh tainted placeholder of the given ABI kind: an owned empty
/// payload under a bottom disc, with no STALE bit.
pub(super) fn emit_bottom_of_kind(
    cx: &mut BodyCx,
    kind: AbiKind,
) -> Result<CompiledExpr> {
    Ok(match kind {
        AbiKind::Scalar(p) => {
            let disc = cx.b.ins().iconst(types::I64, prim_to_value_disc(p) | TAINT);
            CompiledExpr::new(disc, zero_const(cx.b, p))
        }
        AbiKind::String => {
            let call = cx.call_helper("graphix_arcstr_empty", &[])?;
            let s = call[0];
            let disc = cx.b.ins().iconst(types::I64, value_disc::STRING | TAINT);
            CompiledExpr::new(disc, s)
        }
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => {
            let call = cx.call_helper("graphix_valarray_empty", &[])?;
            let a = call[0];
            let disc = cx.b.ins().iconst(types::I64, value_disc::ARRAY | TAINT);
            CompiledExpr::new(disc, a)
        }
        AbiKind::Variant
        | AbiKind::Nullable
        | AbiKind::Value
        | AbiKind::Null
        | AbiKind::Unit => {
            let disc = cx.b.ins().iconst(types::I64, value_disc::NULL | TAINT);
            let zero = cx.b.ins().iconst(types::I64, 0);
            CompiledExpr::new(disc, zero)
        }
    })
}

/// `read` of a value of type `elem` out of a source with disc
/// `src_disc`, guarded on its taint: a tainted source holds a placeholder
/// the unchecked read helpers cannot touch, so the read is skipped and the
/// result is a bottom placeholder. `is_tainted` folds to false for proven-
/// untainted sources, so the branch disappears.
pub(super) fn emit_taint_guarded_read(
    cx: &mut BodyCx,
    src_disc: ClifValue,
    elem: &Type,
    read: impl FnOnce(&mut BodyCx) -> Result<CompiledExpr>,
) -> Result<CompiledExpr> {
    let tainted = is_tainted(cx.b, src_disc);
    let read_bl = cx.b.create_block();
    let skip_bl = cx.b.create_block();
    let merge = cx.b.create_block();
    let pay_ty = match kernel_abi::abi_kind(elem) {
        Some(AbiKind::Scalar(p)) => prim_to_clif(p),
        _ => types::I64,
    };
    cx.b.append_block_param(merge, types::I64);
    cx.b.append_block_param(merge, pay_ty);
    cx.b.ins().brif(tainted, skip_bl, &[], read_bl, &[]);
    cx.b.switch_to_block(read_bl);
    cx.b.seal_block(read_bl);
    let rv = read(cx)?;
    cx.b.ins().jump(merge, &[BlockArg::Value(rv.disc), BlockArg::Value(rv.payload)]);
    cx.b.switch_to_block(skip_bl);
    cx.b.seal_block(skip_bl);
    let ph = emit_bottom_placeholder(cx, elem, src_disc)?;
    cx.b.ins().jump(merge, &[BlockArg::Value(ph.disc), BlockArg::Value(ph.payload)]);
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let params = cx.b.block_params(merge);
    Ok(CompiledExpr::new(params[0], params[1]))
}

/// `T(v)`: box an owned Value operand with the abstract type's tag.
pub(crate) fn emit_construct_node(
    cx: &mut BodyCx,
    typ: &Type,
    name: &ArcStr,
    arg: &Node,
) -> Result<CompiledExpr> {
    let cv = emit_owned_value_operand_node(cx, arg)?;
    // the type as Construct::update stores it: its params frozen
    let site = cx.interned_construct_site(
        &resolve_node_typ(cx.ctx, typ).frozen(cx.ctx.type_env),
        name,
    )?;
    let call = cx.call_helper("graphix_abstract_wrap", &[site, cv.disc, cv.payload])?;
    let (rdisc, rpay) = (call[0], call[1]);
    let disc = propagate_flags(cx.b, rdisc, &[cv.disc]);
    Ok(CompiledExpr::new(disc, rpay))
}

/// `x.0` on a Graphix-minted abstract value: a taint-guarded read of the
/// payload, of type `rep`, at the shape `rep` freezes to, that borrows the
/// source and returns an owned clone.
pub(crate) fn emit_abstract_ref_node(
    cx: &mut BodyCx,
    source: &Node,
    rep: &Type,
) -> Result<CompiledExpr> {
    let rep = freeze_node_typ(cx.ctx, rep).ok_or_else(|| {
        anyhow!("emit_clif: abstract payload type {} doesn't freeze", Brief(rep))
    })?;
    let helper = element_read_helper(&rep, ElementRead::Abstract)?;
    let src = node_composite_source(cx, source);
    let cv = source.emit_clif(cx)?;
    let rv = emit_taint_guarded_read(cx, cv.disc, &rep, |cx| {
        let call = cx.call_helper(helper, &[cv.disc, cv.payload])?;
        Ok(if kernel_abi::is_value_shape(&rep) {
            let (d, p) = (call[0], call[1]);
            CompiledExpr::new(d, p)
        } else {
            let r0 = call[0];
            CompiledExpr::new(kind_disc(cx.b, &rep), r0)
        })
    })?;
    let (rdisc, rpay) = (rv.disc, rv.payload);
    if matches!(src, CompositeSource::Owned) {
        cx.call_helper("graphix_value_drop", &[cv.disc, cv.payload])?;
    }
    let disc = propagate_flags(cx.b, rdisc, &[cv.disc]);
    Ok(CompiledExpr::new(disc, rpay))
}

/// What a field read reads out of.
#[derive(Clone, Copy)]
pub(crate) enum FieldOf {
    Tuple,
    /// A struct; the field's index is its sorted position.
    Struct,
}

/// `t.<idx>` and `s.field`: a field read of a tuple or a struct, at the
/// shape the field's type `elem_typ` freezes to.
pub(crate) fn emit_field_ref_node(
    cx: &mut BodyCx,
    source: &Node,
    idx: usize,
    elem_typ: &Type,
    of: FieldOf,
) -> Result<CompiledExpr> {
    // a tuple's elements start at its base in its array; a struct field
    // is read by its sorted index through `rep`
    let (kind, read, base) = match of {
        FieldOf::Tuple => {
            (AbiKind::Tuple, ElementRead::ArrayIndex, crate::rep::TUPLE_BASE)
        }
        FieldOf::Struct => (AbiKind::Struct, ElementRead::StructField, 0),
    };
    // a tuple bound as its fields reads the field's own local
    if let (FieldOf::Tuple, NodeView::Ref(r)) = (of, source.view())
        && let Some(field) = cx.env.unpacked_field(r.id, idx)
    {
        return emit_ref_node(cx, source.spec(), field, elem_typ);
    }
    // `.0` over an Error or Abstract (or a union of them) unwraps its payload
    if matches!(of, FieldOf::Tuple)
        && idx == 0
        && freeze_node_typ(cx.ctx, source.typ()).is_some_and(|t| {
            matches!(t, Type::Error(_) | Type::Abstract { .. })
                || all_union_members(&t, |m| {
                    matches!(m, Type::Error(_) | Type::Abstract { .. })
                })
        })
    {
        return emit_abstract_ref_node(cx, source, elem_typ);
    }
    let elem_typ = freeze_node_typ(cx.ctx, elem_typ).ok_or_else(|| {
        anyhow!("emit_clif: field type {} doesn't freeze", Brief(elem_typ))
    })?;
    let arr = emit_accessor_source_node(cx, source, kind)?;
    let idx_const = cx.b.ins().iconst(types::I64, (base + idx) as i64);
    let result = emit_taint_guarded_read(cx, arr.disc, &elem_typ, |cx| {
        compile_element_read(cx.b, arr.ptr, idx_const, &elem_typ, read, cx.ctx)
    })?;
    arr.drop(cx)?;
    // The element read's disc is fresh; the source's STALE gates it.
    let disc = propagate_flags(cx.b, result.disc, &[arr.disc]);
    Ok(CompiledExpr::new(disc, result.payload))
}

fn is_integer_type(t: &Type) -> bool {
    match t {
        Type::Primitive(flags) => !flags.is_empty() && Typ::integer().contains(*flags),
        Type::Set(ms) => !ms.is_empty() && ms.iter().all(is_integer_type),
        _ => false,
    }
}

/// Emit an array index or slice bound widened to `i64`, returning
/// `(idx_i64, disc)`. Scalar integer prims widen inline; varints and
/// integer unions widen through `graphix_value_index_i64`.
fn emit_index_i64(
    cx: &mut BodyCx,
    idx: &Node,
    what: &str,
) -> Result<(ClifValue, ClifValue)> {
    if let Some(p) = kernel_abi::scalar_prim(idx.typ()).filter(|p| p.is_integer()) {
        let cv = idx.emit_clif(cx)?;
        return Ok((widen_to_i64(cx.b, cv.payload, p)?, cv.disc));
    }
    if !freeze_node_typ(cx.ctx, idx.typ()).is_some_and(|t| is_integer_type(&t)) {
        return Err(anyhow!(
            "emit_clif: {what} of non-integer type {}",
            Brief(idx.typ())
        ));
    }
    let v = emit_value_operand_node(cx, idx)?;
    let idx_i64 =
        cx.call_helper("graphix_value_index_i64", &[v.cv.disc, v.cv.payload])?[0];
    drop_operands(cx, &[v])?;
    Ok((idx_i64, v.cv.disc))
}

/// `a[i]` / `bytes[i]`: always `Nullable<elem>` (out-of-bounds is the
/// `ArrayIndexError` Value) via the bounds-checked helpers the
/// node-walk shares.
pub(crate) fn emit_array_ref_node(
    cx: &mut BodyCx,
    source: &Node,
    idx: &Node,
) -> Result<CompiledExpr> {
    if cx.node_kind(source.typ()) == Some(AbiKind::Array) {
        // Unforced: the helper is bounds-checked (safe on a placeholder)
        // and the source's taint folds into the result below.
        let arr = emit_accessor_source_node(cx, source, AbiKind::Array)?;
        let (arr_ptr, src_disc) = (arr.ptr, arr.disc);
        arr.hold(cx);
        let idx_res = emit_index_i64(cx, idx, "index");
        if arr.ownership == CompositeSource::Owned {
            cx.release();
        }
        let (idx_i64, idx_disc) = idx_res?;
        let call = cx.call_helper("graphix_valarray_index", &[arr_ptr, idx_i64])?;
        let (rdisc, rpay) = (call[0], call[1]);
        arr.drop(cx)?;
        // Fires iff the array or the index fired.
        let disc = propagate_flags(cx.b, rdisc, &[src_disc, idx_disc]);
        return Ok(CompiledExpr::new(disc, rpay));
    }
    if lowering::is_bytes(source.typ(), cx.ctx.type_env) {
        let b = emit_value_operand_node(cx, source)?;
        let bcv = b.cv;
        let (idx_i64, idx_disc) =
            with_held(cx, b, |cx| emit_index_i64(cx, idx, "index"))?;
        let call =
            cx.call_helper("graphix_bytes_index", &[bcv.disc, bcv.payload, idx_i64])?;
        let (rdisc, rpay) = (call[0], call[1]);
        drop_operands(cx, &[b])?;
        // Fires iff the bytes or the index fired.
        let disc = propagate_flags(cx.b, rdisc, &[bcv.disc, idx_disc]);
        return Ok(CompiledExpr::new(disc, rpay));
    }
    Err(anyhow!(
        "emit_clif: index source of type {} isn't an array or bytes",
        Brief(source.typ())
    ))
}

/// `m{key}`: `graphix_map_ref` borrows both operands, shares
/// `node::map::map_get` and returns `Nullable<V>`.
pub(crate) fn emit_map_ref_node(
    cx: &mut BodyCx,
    source: &Node,
    key: &Node,
) -> Result<CompiledExpr> {
    // XCR gemini for gemini: [bug/high] `emit_map_ref_node` tests
    // `lowering::is_map(source.typ())` (and `emit_array_ref_node` and
    // `emit_array_slice_node` test `lowering::is_bytes(source.typ())`) without
    // expanding `Type::Ref` through `cx.ctx.type_env`, because `lowering::is_map` and
    // `lowering::is_bytes` only call `Type::with_deref`. Indexing a `Map` or
    // indexing/slicing `bytes` through a transparent type alias such as `type Dict =
    // Map<string, i64>` or `type Buf = bytes` therefore fails `emit_clif`, refusing
    // valid `#[native]` expressions under JIT (`map-ref source of type Dict isn't a
    // Map`) while `--check`, `--no-fusion`, and direct `Map`/`bytes` types succeed.
    // Expand typedefs via `resolve_node_typ` or `freeze_node_typ` (or pass `env: &Env`
    // into `lowering::is_map` and `lowering::is_bytes`) at all three sites. probe:
    // design/review-2026-12-12/repro/c-data-map-typedef-map-bytes-native.gx
    // (c-data-map-04)
    // 2026-12-13 gemini: lowering::is_map and lowering::is_bytes expand transparent
    // typedefs via freeze_in_env at MapRef/ArrayRef/ArraySlice sites; pin
    // lang::cr_w2d::c_data_map_04_typedef_map_and_bytes_native
    if !lowering::is_map(source.typ(), cx.ctx.type_env) {
        return Err(anyhow!(
            "emit_clif: map-ref source of type {} isn't a Map",
            Brief(source.typ())
        ));
    }
    let (m, k) = emit_value_pair(cx, source, key)?;
    let (mcv, kcv) = (m.cv, k.cv);
    let check = key.typ().orders_refs(cx.ctx.type_env);
    let (rdisc, rpay) = emit_unless_tainted(
        cx,
        &[mcv.disc, kcv.disc],
        |_| Ok(()),
        |cx| {
            let check = cx.b.ins().iconst(types::I64, check as i64);
            let call = cx.call_helper(
                "graphix_map_ref",
                &[mcv.disc, mcv.payload, kcv.disc, kcv.payload, check],
            )?;
            Ok((cx.b.ins().band_imm_u(call[0], !STALE), call[1]))
        },
    )?;
    drop_operands(cx, &[m, k])?;
    // Fires iff the map or the key fired.
    let disc = propagate_flags(cx.b, rdisc, &[mcv.disc, kcv.disc]);
    Ok(CompiledExpr::new(disc, rpay))
}

/// `a[i..j]` — the source as a Value the helper borrows, present bounds as integer scalars with a flag bit each, absent
/// bounds pass 0 with the bit cleared. Result is `Nullable<source>`
/// (shared `node::array::array_slice` semantics).
pub(crate) fn emit_array_slice_node(
    cx: &mut BodyCx,
    source: &Node,
    start: Option<&Node>,
    end: Option<&Node>,
) -> Result<CompiledExpr> {
    if !(cx.node_kind(source.typ()) == Some(AbiKind::Array)
        || lowering::is_bytes(source.typ(), cx.ctx.type_env))
    {
        return Err(anyhow!(
            "emit_clif: slice source of type {} isn't an array or bytes",
            Brief(source.typ())
        ));
    }
    let src = emit_value_operand_node(cx, source)?;
    let scv = src.cv;
    let mut taint_discs: SmallVec<[ClifValue; 8]> = smallvec![scv.disc];
    let emit_bound = |cx: &mut BodyCx,
                      n: Option<&Node>,
                      flag: i64,
                      flags: &mut i64,
                      taint: &mut SmallVec<[ClifValue; 8]>|
     -> Result<ClifValue> {
        match n {
            None => Ok(cx.b.ins().iconst(types::I64, 0)),
            Some(n) => {
                *flags |= flag;
                let (v, disc) = emit_index_i64(cx, n, "slice bound")?;
                taint.push(disc);
                Ok(v)
            }
        }
    };
    let mut flags = 0i64;
    let (start_v, end_v) = with_held(cx, src, |cx| {
        let s = emit_bound(cx, start, 1, &mut flags, &mut taint_discs)?;
        Ok((s, emit_bound(cx, end, 2, &mut flags, &mut taint_discs)?))
    })?;
    let flags_v = cx.b.ins().iconst(types::I64, flags);
    let call = cx.call_helper(
        "graphix_array_slice",
        &[scv.disc, scv.payload, start_v, end_v, flags_v],
    )?;
    let (rdisc, rpay) = (call[0], call[1]);
    drop_operands(cx, &[src])?;
    // Fires iff the source or any present bound fired.
    let disc = propagate_flags(cx.b, rdisc, &taint_discs);
    Ok(CompiledExpr::new(disc, rpay))
}

/// Whether an integer `/` or `%` needs its divisor guarded: false only
/// when the divisor is a constant that provably cannot be zero or meet
/// a MIN dividend as -1. Sees through `ExplicitParens`.
fn node_int_div_may_bottom(lhs: &Node, rhs: &Node, prim: PrimType) -> bool {
    fn const_int(n: &Node) -> Option<i128> {
        match n.view() {
            NodeView::Constant(c) => match Num::of(&c.value) {
                Some(Num::Int(i)) => Some(i),
                _ => None,
            },
            NodeView::ExplicitParens(p) => const_int(&p.n),
            _ => None,
        }
    }
    match const_int(rhs) {
        None | Some(0) => true,
        Some(-1) => match (prim.signed_int_min(), const_int(lhs)) {
            (Some(min), Some(lv)) => lv == i128::from(min),
            (Some(_), None) => true,
            (None, _) => false,
        },
        Some(_) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::{
        super::{
            abi::bind_local,
            call::test_rig::{EmitNode, emit_test_fn},
        },
        *,
    };
    use crate::typ::MapType;
    use arcstr::literal;
    use graphix_types::Gc;

    #[test]
    fn read_local_as_value_to_bool_zeros_non_bool_payload() -> Result<()> {
        let emitted = emit_test_fn(
            &[types::I64, types::I64],
            &[types::I64, types::I8],
            |cx, params| {
                bind_local(
                    cx,
                    literal!("v"),
                    params[0],
                    params[1],
                    LocalKind::Value,
                    None,
                );
                let idx = cx.env.locals.len() - 1;
                let (cv, kind) =
                    read_local_as(cx, idx, Some(LocalKind::Scalar(PrimType::Bool)))?;
                assert_eq!(kind, LocalKind::Scalar(PrimType::Bool));
                Ok(Some(vec![cv.disc, cv.payload]))
            },
        )?;
        let (_module, ptr) = emitted.compile_jit()?;
        let f: extern "C" fn(i64, i64) -> (i64, u8) = unsafe { std::mem::transmute(ptr) };

        let (ed, eb) = f(value_disc::ERROR | TAINT, 0x1234_5678_9abc_0024u64 as i64);
        assert_eq!(eb, 0, "non-bool value local must narrow to 0, got 0x{eb:02x}");
        assert_eq!(ed, value_disc::BOOL | TAINT);

        let (td, tb) = f(value_disc::BOOL, 1);
        assert_eq!(tb, 1);
        assert_eq!(td, value_disc::BOOL);
        let (fd, fb) = f(value_disc::BOOL, 0);
        assert_eq!(fb, 0);
        assert_eq!(fd, value_disc::BOOL);
        Ok(())
    }

    #[test]
    fn map_new_and_ref_strip_stale_and_skip_when_tainted() -> Result<()> {
        let key_typ = Type::Error(Gc::new(Type::Any));
        let val_typ = Type::Primitive(Typ::I64.into());
        let map_typ =
            Type::Map(Gc::new(MapType { key: key_typ.clone(), value: val_typ.clone() }));

        let map_new_ir = emit_test_fn(
            &[types::I64, types::I64, types::I64, types::I64],
            &[types::I64, types::I64],
            |cx, p| {
                let (kd, kp, vd, vp) = (p[0], p[1], p[2], p[3]);
                let k = EmitNode::new(key_typ.clone(), move |_| {
                    Ok(CompiledExpr::new(kd, kp))
                });
                let v = EmitNode::new(val_typ.clone(), move |_| {
                    Ok(CompiledExpr::new(vd, vp))
                });
                let out = emit_map_new_node(cx, &[k, v], &map_typ)?;
                Ok(Some(vec![out.disc, out.payload]))
            },
        )?;
        let new_calls = map_new_ir.helper_calls();
        assert!(
            new_calls.contains(&"graphix_value_buf_drop"),
            "tainted map literal must drop buf instead of finalizing, calls: {new_calls:?}"
        );
        assert!(
            new_calls.contains(&"graphix_map_finalize"),
            "live map literal must call graphix_map_finalize, calls: {new_calls:?}"
        );

        let map_ref_ir = emit_test_fn(
            &[types::I64, types::I64, types::I64, types::I64],
            &[types::I64, types::I64],
            |cx, p| {
                let (md, mp, kd, kp) = (p[0], p[1], p[2], p[3]);
                let m = EmitNode::new(map_typ.clone(), move |_| {
                    Ok(CompiledExpr::new(md, mp))
                });
                let k = EmitNode::new(key_typ.clone(), move |_| {
                    Ok(CompiledExpr::new(kd, kp))
                });
                let out = emit_map_ref_node(cx, &m, &k)?;
                Ok(Some(vec![out.disc, out.payload]))
            },
        )?;
        // A tainted operand skips `graphix_map_ref` and must have >1 block.
        assert!(
            map_ref_ir.func.layout.blocks().count() > 1,
            "emit_map_ref_node must branch around graphix_map_ref when tainted"
        );
        let (_m1, new_ptr) = map_new_ir.compile_jit()?;
        let new_fn: extern "C" fn(i64, i64, i64, i64) -> (i64, i64) =
            unsafe { std::mem::transmute(new_ptr) };
        let (nd, _np) = new_fn(value_disc::NULL | TAINT, 0, value_disc::I64, 1);
        assert_eq!(nd & TAINT, TAINT);
        assert_eq!(nd & STALE, 0, "fired tainted map literal must be FRESH_BOTTOM");

        let (_m2, ref_ptr) = map_ref_ir.compile_jit()?;
        let ref_fn: extern "C" fn(i64, i64, i64, i64) -> (i64, i64) =
            unsafe { std::mem::transmute(ref_ptr) };
        let (rd, _rp) = ref_fn(value_disc::NULL | TAINT, 0, value_disc::NULL | TAINT, 0);
        assert_eq!(rd & TAINT, TAINT);
        assert_eq!(rd & STALE, 0, "fired tainted map ref must be FRESH_BOTTOM");
        Ok(())
    }

    #[test]
    fn emit_never_emits_args_before_valarray_empty() -> Result<()> {
        let emitted = emit_test_fn(&[], &[types::I64, types::I64], |cx, _| {
            let arg = EmitNode::new(Type::Primitive(Typ::I64.into()), |cx| {
                let _ = cx.call_helper("graphix_arcstr_empty", &[])?;
                let d = cx.b.ins().iconst(types::I64, value_disc::I64);
                let p = cx.b.ins().iconst(types::I64, 0);
                Ok(CompiledExpr::new(d, p))
            });
            let out = emit_never(cx, &[arg], AbiKind::Array)?;
            Ok(Some(vec![out.disc, out.payload]))
        })?;
        let calls = emitted.helper_calls();
        let arg_pos = calls
            .iter()
            .position(|&c| c == "graphix_arcstr_empty")
            .expect("arg helper emitted");
        let empty_pos = calls
            .iter()
            .position(|&c| c == "graphix_valarray_empty")
            .expect("valarray_empty emitted");
        assert!(
            arg_pos < empty_pos,
            "emit_never must evaluate args before allocating EMPTY_ARR, got calls: {calls:?}"
        );
        Ok(())
    }

    #[test]
    fn node_composite_source_classifies_normalized_and_fallback_string_ref_as_owned()
    -> Result<()> {
        use crate::node::genn;
        use graphix_types::GcSlice;

        let mut state = crate::rt::GXRt::new_state()?;
        let id = BindId::new();
        let top = ExprId::new();
        let collapsed_str = Type::Set(GcSlice::from_iter([
            Type::Bottom,
            Type::Primitive(Typ::String.into()),
        ]));
        let str_ref = genn::reference(&mut state.cx, id, collapsed_str, top);
        let fallback_ref = genn::reference(&mut state.cx, id, Type::Any, top);
        let arr_ref = genn::reference(
            &mut state.cx,
            BindId::new(),
            Type::Array(Gc::new(Type::Primitive(Typ::I64.into()))),
            top,
        );
        emit_test_fn(&[types::I64, types::I64], &[], |cx, params| {
            bind_local(
                cx,
                literal!("s"),
                params[0],
                params[1],
                LocalKind::String,
                Some(id),
            );
            assert_eq!(node_composite_source(cx, &str_ref), CompositeSource::Owned);
            assert_eq!(node_composite_source(cx, &fallback_ref), CompositeSource::Owned);
            assert_eq!(node_composite_source(cx, &arr_ref), CompositeSource::Borrowed);
            Ok(Some(Vec::new()))
        })?;
        Ok(())
    }
}
