//! `select` emission: scrutinee classification, pattern
//! conditions, arm dispatch, and the merge-shape protocol.

use crate::{
    BindId, Node, Refs, TypArc, TypSlice, Update,
    env::Env,
    expr::{ExprId, union_members},
    fusion::{
        self,
        kernel_abi::{self, AbiKind, PrimType},
    },
    node::{
        op::CmpOp,
        pattern::{PatternNode, SliceKind, StructPatternNode, StructWidth},
        select::Select,
    },
    stack,
    typ::{Brief, Type, bounds::union_of},
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use cranelift_codegen::ir::{
    Block, BlockArg, InstBuilder, Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::FunctionBuilder;
use netidx_value::{Typ, Value};
use smallvec::SmallVec;
use std::borrow::Cow;
use triomphe::Arc;

use super::{
    abi::{
        CompiledExpr, LocalKind, MOVED, OwnedKind, STALE, TAINT, ValueVar, bind_local,
        clean_disc, is_tainted, is_untainted, local_payload_ty, owned_words,
        propagate_flags, propagate_stale, propagate_taint, scalar_disc, value_disc,
    },
    body::{
        BodyCx, CONSUMED_NONE, apply_consumed, consumed_tag, emit_into_slot,
        ensure_owned_composite_src, fold_consumed, fold_stale, node_composite_source,
        scrutinee_delivery,
    },
    call::{CompositeSource, emit_drop_local},
    flow::emit_scope_drops,
    lower::{freeze_node_typ, resolve_node_typ},
    nodes::{emit_bottom_of_kind, emit_owned_value_operand_node},
    record::{KernelConst, NoMatchSite},
    scalar::{
        ElementRead, cast_u64_to_prim, compile_cmp, compile_const, element_read_helper,
        prim_to_clif, scalar_to_payload_i64, struct_get_helper, valarray_get_helper,
        variant_payload_helper, zero_const,
    },
};

/// How a `select`'s arms merge into one result, derived from the
/// select node's frozen result type. Every shape phis (disc, payload),
/// so a tainted arm value propagates its bottom to the merged result.
#[derive(Clone, Copy)]
enum SelectMerge {
    Scalar(PrimType),
    Value,
    Composite,
    String,
}

impl SelectMerge {
    fn abi_kind(self) -> AbiKind {
        match self {
            SelectMerge::Scalar(p) => AbiKind::Scalar(p),
            SelectMerge::Value => AbiKind::Value,
            SelectMerge::Composite => AbiKind::Tuple,
            SelectMerge::String => AbiKind::String,
        }
    }
}

/// The select scrutinee, emitted once up front; every arm condition
/// and pattern bind reuses these SSA values. `disc` carries the
/// scrutinee's flags: a tainted scrutinee takes no arm (the chain
/// branches to the miss block), and its STALE bit folds into the
/// select's fire.
#[derive(Clone, Copy)]
pub(super) enum SelectScrut {
    Scalar {
        disc: ClifValue,
        value: ClifValue,
        prim: PrimType,
    },
    Value {
        kind: ValueKind,
        disc: ClifValue,
        payload: ClifValue,
    },
    /// An array/tuple/struct scrutinee whose pointer stays live across
    /// the whole arm chain; structural patterns read elements through it.
    /// `exact`: its static type is its value's, so an element's typed
    /// read is faithful.
    Composite {
        disc: ClifValue,
        ptr: ClifValue,
        exact: bool,
    },
}

/// What a value scrutinee holds.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ValueKind {
    Variant,
    /// An option or a result.
    Nullable,
    /// A primitive union, or any other value.
    Value,
    String,
}

impl SelectScrut {
    pub(super) fn disc(&self) -> ClifValue {
        match self {
            SelectScrut::Scalar { disc, .. }
            | SelectScrut::Value { disc, .. }
            | SelectScrut::Composite { disc, .. } => *disc,
        }
    }
}

/// Where a scalar pattern leaf lives in the composite scrutinee.
#[derive(Clone, Copy)]
enum ElemIdx {
    /// `a[idx]` — tuple / slice / slice-prefix leaves.
    FromStart(usize),
    /// `a[len - back]` — slice-suffix leaves (`len` is the scrutinee
    /// length SSA value read by the arm's structure condition).
    FromEnd { back: usize, len: ClifValue },
    /// `a[idx][1]` — a struct field's value (idx is the canonically-
    /// sorted field index resolved by typecheck).
    StructField(usize),
}

/// Read one scalar pattern leaf off the composite scrutinee. Total: an
/// out-of-range or mismatched slot reads 0 (a tainted scrutinee's
/// placeholder is an empty array).
fn read_scrut_elem(
    cx: &mut BodyCx,
    ptr: ClifValue,
    idx: ElemIdx,
    prim: PrimType,
) -> Result<ClifValue> {
    let (read, idx_v) = elem_index(cx, idx);
    let helper_name = match read {
        ElementRead::ArrayIndex => valarray_get_helper(prim),
        ElementRead::StructField => struct_get_helper(prim),
        ElementRead::Abstract => unreachable!("abstract read has no element index"),
    };
    Ok(cx.call_helper(helper_name, &[ptr, idx_v])?[0])
}

/// The read family and index value of an element position.
fn elem_index(cx: &mut BodyCx, idx: ElemIdx) -> (ElementRead, ClifValue) {
    match idx {
        ElemIdx::FromStart(j) => {
            (ElementRead::ArrayIndex, cx.b.ins().iconst(types::I64, j as i64))
        }
        ElemIdx::FromEnd { back, len } => {
            let b = cx.b.ins().iconst(types::I64, back as i64);
            (ElementRead::ArrayIndex, cx.b.ins().isub(len, b))
        }
        ElemIdx::StructField(i) => {
            (ElementRead::StructField, cx.b.ins().iconst(types::I64, i as i64))
        }
    }
}

/// A pattern binding installed in the arm's matched region under the
/// pattern's `BindId`.
#[derive(Clone)]
enum SelectArmBind {
    /// `n => ...` — bind the scalar scrutinee itself.
    Scrut(BindId),
    /// A read out of a value scrutinee: an option's payload, a union's
    /// member, the scrutinee narrowed to one type (the whole scrutinee
    /// included). A non-scalar is cloned out as an owned local, dropped at
    /// the arm's scope exit; legal under a mask, where a mismatch yields a
    /// drop-safe default.
    Value { id: BindId, kind: LocalKind },
    /// `` `Tag(x) `` — bind payload `idx` of the variant whose borrowed
    /// words are `on`; a wrong-tag read yields 0, or a drop-safe default
    /// behind a tainted disc for a non-scalar, cloned out as an owned local.
    Payload { id: BindId, idx: usize, kind: LocalKind, on: (ClifValue, ClifValue) },
    /// `[<a, b>]` / `[<h, rest..>]` — bind the j-th head of the list
    /// whose words are `list` (the scrutinee, or a borrowed leaf or
    /// payload), cloned out as an owned local of `kind` (legal under a
    /// mask).
    ListHead { id: BindId, idx: usize, kind: LocalKind, list: (ClifValue, ClifValue) },
    /// The rest bind: the k-th TAIL of `list` itself — O(1), shares the
    /// spine.
    ListTail { id: BindId, k: usize, list: (ClifValue, ClifValue) },
    /// `(x, y)` / `{f, ..}` / `[h, ..]` — bind one leaf of type `typ` of a
    /// composite scrutinee (the scrutinee, or a borrowed interior pointer
    /// for a nested pattern); a non-scalar is cloned out as an owned local,
    /// a short or mismatched read yielding a drop-safe default.
    Elem { id: BindId, idx: ElemIdx, typ: Type, kind: LocalKind, parent_ptr: ClifValue },
    /// `[h, rest..]` / `[init.., l]` / `all@ [_, ..]` — bind the elements
    /// `[start, len - back)` of an array scrutinee, cloned out as an
    /// owned composite local.
    Subslice { id: BindId, start: usize, back: usize, parent_ptr: ClifValue },
    /// A binding or-pattern below the arm's top (`(`A(x) | `B(x), n)`):
    /// each alternative's test and binds, the first that matches binding
    /// the names they share; `None` for one no value of the leaf passes.
    Or(Box<[Option<AltMatch>]>),
}

impl SelectArmBind {
    /// The names this binds.
    fn ids(&self, f: &mut impl FnMut(BindId)) {
        match self {
            Self::Scrut(id)
            | Self::Value { id, .. }
            | Self::Payload { id, .. }
            | Self::ListHead { id, .. }
            | Self::ListTail { id, .. }
            | Self::Elem { id, .. }
            | Self::Subslice { id, .. } => f(*id),
            // the alternatives bind the same names
            Self::Or(alts) => {
                for b in alts.iter().flatten().take(1).flat_map(|(_, b)| b.iter()) {
                    b.ids(f)
                }
            }
        }
    }
}

/// Keep only the binds whose names `reads` reads.
fn retain_read(binds: &mut SmallVec<[SelectArmBind; 8]>, reads: &Refs) {
    binds.retain(|b| match b {
        SelectArmBind::Or(alts) => {
            for (_, b) in alts.iter_mut().flatten() {
                retain_read(b, reads)
            }
            alts.iter().flatten().next().is_some_and(|(_, b)| !b.is_empty())
        }
        b => {
            let mut read = false;
            b.ids(&mut |id| read |= reads.refed.contains(&id));
            read
        }
    });
}

/// `select` at expression position. Canonical semantics are
/// `Select::update` / `PatternNode::is_match`: the scrutinee is
/// evaluated once and its disc folds into every arm's result; an
/// explicit type predicate is tested; a guard runs after the pattern
/// matches with its binds in scope, and a bottom guard stops the chain;
/// the first matching arm wins.
pub(crate) fn emit_select_node(cx: &mut BodyCx, sel: &Select) -> Result<CompiledExpr> {
    if sel.arms.is_empty() {
        return Err(anyhow!("emit_clif: select with no arms"));
    }
    let result_typ =
        kernel_abi::freeze_for_abi_normalized(sel.typ()).ok_or_else(|| {
            anyhow!(
                "emit_clif: select result type {} doesn't freeze concrete",
                Brief(sel.typ())
            )
        })?;
    let merge_shape = match kernel_abi::abi_kind(&result_typ) {
        Some(AbiKind::Scalar(p)) => SelectMerge::Scalar(p),
        // a null merges as the Value it is
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null) => {
            SelectMerge::Value
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => SelectMerge::Composite,
        Some(AbiKind::String) => SelectMerge::String,
        other @ (Some(AbiKind::Unit) | None) => {
            return Err(anyhow!(
                "emit_clif: select result shape {other:?} not representable"
            ));
        }
    };
    let (scrut, scrut_typ, scrut_drop) = classify_select_scrutinee(cx, sel)?;
    let merge = cx.b.create_block();
    cx.b.append_block_param(merge, types::I64);
    let payload_ty = match merge_shape {
        SelectMerge::Scalar(p) => prim_to_clif(p),
        _ => types::I64,
    };
    cx.b.append_block_param(merge, payload_ty);
    let scrut_disc = scrut.disc();
    // A select fires iff a consumed input fires: the scrutinee's or a
    // consulted guard's STALE bit folds into every arm result.
    let delivered = scrutinee_delivery(cx.b, sel.is_dispatch(), scrut_disc);
    emit_select_arms(
        cx,
        sel,
        scrut,
        &scrut_typ,
        &mut |cx, body, mark, drops_from, guards_stale| {
            emit_select_value_arm(
                cx,
                body,
                mark,
                drops_from,
                merge_shape,
                merge,
                delivered,
                guards_stale,
            )
        },
        // A standing bottom scrutinee does not re-fire the select, and
        // one a wake moved moved it.
        &mut |cx| {
            let s = cx.b.ins().band_imm_u(scrut_disc, STALE | MOVED);
            emit_select_bottom_value(cx, merge_shape, merge, s)
        },
        &mut |cx, stale_bits| {
            emit_select_bottom_value(cx, merge_shape, merge, stale_bits)
        },
    )?;
    cx.b.switch_to_block(merge);
    cx.b.seal_block(merge);
    let (rdisc, rpayload) = {
        let params = cx.b.block_params(merge);
        (params[0], params[1])
    };
    // Every normal path crosses the merge, so an owned scrutinee drops
    // exactly once here; unbinding it keeps a later pending exit from
    // double-dropping it.
    if let Some(ScrutDrop { kind, vv, mark }) = scrut_drop {
        emit_drop_local(cx.b, cx.ctx, kind, vv)?;
        cx.env.truncate(mark);
    }
    Ok(CompiledExpr::new(rdisc, rpayload))
}

/// Jump to the merge with a drop-safe tainted bottom whose freshness
/// is `stale_bits` (0 = fresh), with MOVED where a consumed input moved.
fn emit_select_bottom_value(
    cx: &mut BodyCx,
    merge_shape: SelectMerge,
    merge: Block,
    stale_bits: ClifValue,
) -> Result<()> {
    let cv = emit_bottom_of_kind(cx, merge_shape.abi_kind())?;
    let disc = cx.b.ins().bor(cv.disc, stale_bits);
    cx.b.ins().jump(merge, &[BlockArg::Value(disc), BlockArg::Value(cv.payload)]);
    Ok(())
}

/// The merge-point obligation for an owned scrutinee: it is bound as an
/// env local so a mid-arm pending exit drops it, and the merge drops
/// then unbinds it on the normal path.
pub(super) struct ScrutDrop {
    kind: LocalKind,
    vv: ValueVar,
    mark: usize,
}

/// Classify and emit the read of a select scrutinee. An owned one is
/// adopted as an env local, the returned [`ScrutDrop`]: every
/// terminator drops the env, and a value-position select drops it at
/// its merge.
pub(super) fn classify_select_scrutinee(
    cx: &mut BodyCx,
    sel: &Select,
) -> Result<(SelectScrut, Type, Option<ScrutDrop>)> {
    let typ = sel.arg.node.typ();
    let scrut_typ = kernel_abi::freeze_for_abi_normalized(typ).ok_or_else(|| {
        anyhow!("emit_clif: select scrutinee type {} doesn't freeze concrete", Brief(typ))
    })?;
    classify_scrutinee(cx, &sel.arg.node, scrut_typ, sel.spec.id)
}

/// A destructuring `let pat = value`: its pattern's leaves bound over
/// `value` as a select arm's are, into the block's scope. An owned value
/// stays a block local, dropped with the block's others. The pattern is
/// irrefutable, so its test fails only over a bottom value, whose flags
/// the binds already carry: they install unmasked.
pub(super) fn emit_let_binds(
    cx: &mut BodyCx,
    pattern: &StructPatternNode,
    typ: &Type,
    value: &Node,
    id: ExprId,
) -> Result<()> {
    let typ = freeze_node_typ(cx.ctx, typ).ok_or_else(|| {
        anyhow!("emit_clif: let pattern type {} doesn't freeze", Brief(typ))
    })?;
    let (scrut, scrut_typ, _kept) = classify_scrutinee(cx, value, typ, id)?;
    let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
    emit_structure_cond(
        cx, pattern, &scrut_typ, false, scrut, &scrut_typ, None, true, &mut binds,
    )?;
    install_arm_binds(cx, &binds, scrut, None)
}

/// An irrefutable composite pattern's names bound over the composite
/// `(disc, ptr)` of the frozen type `typ`, as a `let` destructure binds
/// them: a loop's element or accumulator.
pub(super) fn emit_composite_binds(
    cx: &mut BodyCx,
    pattern: &StructPatternNode,
    typ: &Type,
    disc: ClifValue,
    ptr: ClifValue,
) -> Result<()> {
    emit_formal_binds(cx, pattern, typ, LocalKind::Composite, disc, ptr)
}

/// An irrefutable pattern's names bound over a formal parameter's
/// `(disc, payload)` of `kind` and frozen type `typ`.
pub(super) fn emit_formal_binds(
    cx: &mut BodyCx,
    pattern: &StructPatternNode,
    typ: &Type,
    kind: LocalKind,
    disc: ClifValue,
    payload: ClifValue,
) -> Result<()> {
    let scrut = match kind {
        LocalKind::Composite => {
            SelectScrut::Composite { disc, ptr: payload, exact: true }
        }
        LocalKind::Scalar(prim) => SelectScrut::Scalar { disc, value: payload, prim },
        LocalKind::String => {
            SelectScrut::Value { kind: ValueKind::String, disc, payload }
        }
        LocalKind::Value => {
            let vkind = match kernel_abi::abi_kind(typ) {
                Some(AbiKind::Variant) => ValueKind::Variant,
                Some(AbiKind::Nullable) => ValueKind::Nullable,
                _ => ValueKind::Value,
            };
            SelectScrut::Value { kind: vkind, disc, payload }
        }
    };
    let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
    emit_structure_cond(cx, pattern, typ, false, scrut, typ, None, true, &mut binds)?;
    install_arm_binds(cx, &binds, scrut, None)
}

/// [`classify_select_scrutinee`] for the value `node`, of the frozen
/// type `scrut_typ`, of the expression `id`.
fn classify_scrutinee(
    cx: &mut BodyCx,
    node: &Node,
    scrut_typ: Type,
    id: ExprId,
) -> Result<(SelectScrut, Type, Option<ScrutDrop>)> {
    let scrut_kind = kernel_abi::abi_kind(&scrut_typ)
        .ok_or_else(|| anyhow!("emit_clif: select scrutinee shape not classifiable"))?;
    let mut drop_ob: Option<ScrutDrop> = None;
    let mut adopt = |cx: &mut BodyCx,
                     kind: LocalKind,
                     disc: ClifValue,
                     payload: ClifValue,
                     owned: bool| {
        if owned {
            let mark = cx.env.mark();
            let name: ArcStr =
                compact_str::format_compact!("__scrut{}", id.inner()).as_str().into();
            let vv = bind_local(cx, name, disc, payload, kind, None);
            drop_ob = Some(ScrutDrop { kind, vv, mark });
        }
    };
    let scrut = match scrut_kind {
        AbiKind::Scalar(p) => {
            let s = emit_into_slot(cx, node, LocalKind::Scalar(p))?;
            SelectScrut::Scalar { disc: s.cv.disc, value: s.cv.payload, prim: p }
        }
        AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null => {
            let s = emit_into_slot(cx, node, LocalKind::Value)?;
            adopt(cx, LocalKind::Value, s.cv.disc, s.cv.payload, s.owns.is_some());
            let kind = match scrut_kind {
                AbiKind::Variant => ValueKind::Variant,
                AbiKind::Nullable => ValueKind::Nullable,
                _ => ValueKind::Value,
            };
            SelectScrut::Value { kind, disc: s.cv.disc, payload: s.cv.payload }
        }
        // a value-shaped production (a union of composites, a let's
        // value read at the let's type) reads as the composite
        AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => {
            let s = emit_into_slot(cx, node, LocalKind::Composite)?;
            let owned = s.source == CompositeSource::Owned;
            adopt(cx, LocalKind::Composite, s.cv.disc, s.cv.payload, owned);
            SelectScrut::Composite { disc: s.cv.disc, ptr: s.cv.payload, exact: true }
        }
        // A string is a value whose read is always owned: the select
        // keeps it until the merge.
        AbiKind::String => {
            let s = emit_into_slot(cx, node, LocalKind::String)?;
            let base = cx.b.ins().iconst(types::I64, value_disc::STRING);
            let disc = propagate_flags(cx.b, base, &[s.cv.disc]);
            adopt(cx, LocalKind::String, disc, s.cv.payload, true);
            SelectScrut::Value { kind: ValueKind::String, disc, payload: s.cv.payload }
        }
        AbiKind::Unit => {
            return Err(fusion::blocker(
                node.spec(),
                compact_str::format_compact!(
                    "emit_clif: select scrutinee of shape {scrut_kind:?}"
                ),
            ));
        }
    };
    Ok((scrut, scrut_typ, drop_ob))
}

/// Structure condition + scalar leaf binds for a tuple/struct/slice
/// pattern over a composite scrutinee, mirroring
/// `StructPatternNode::is_match` / `bind`: Slice tests `len == N`,
/// SlicePrefix/SliceSuffix `len >= N`, Struct its width; suffix leaves index from
/// the end, struct leaves read `a[i][1]`.
///
/// Element reads are total, so the condition is the AND of the length
/// test and every leaf's own test ([`emit_leaf_cond`]), in one block. An
/// array, tuple or struct `@` or rest bind lowers as a subslice. `exact`:
/// `scrut_typ` is the value's own type ([`SelectScrut::Composite`]).
fn emit_composite_pattern_cond(
    cx: &mut BodyCx,
    ptr: ClifValue,
    scrut_typ: &Type,
    own_typ: Option<&Type>,
    pat: &StructPatternNode,
    exact: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<ClifValue> {
    stack::ensure_sufficient(|| {
        emit_composite_pattern_cond_inner(cx, ptr, scrut_typ, own_typ, pat, exact, binds)
    })
}

fn emit_composite_pattern_cond_inner(
    cx: &mut BodyCx,
    ptr: ClifValue,
    scrut_typ: &Type,
    own_typ: Option<&Type>,
    pat: &StructPatternNode,
    exact: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<ClifValue> {
    let call = cx.call_helper("graphix_valarray_len", &[ptr])?;
    let len = call[0];
    let styp = resolve_node_typ(cx.ctx, scrut_typ);
    let own_styp = own_typ.map(|t| resolve_node_typ(cx.ctx, t));
    struct LeafSpec<'p> {
        idx: ElemIdx,
        sub: &'p StructPatternNode,
        typ: Type,
        own_typ: Option<Type>,
    }
    let (leaves, len_cc, n): (SmallVec<[LeafSpec; 8]>, IntCC, usize) = match pat {
        StructPatternNode::Slice {
            kind: kind @ (SliceKind::Tuple | SliceKind::Array),
            all,
            binds: pbinds,
        } => {
            if let Some(id) = all {
                binds.push(SelectArmBind::Subslice {
                    id: *id,
                    start: 0,
                    back: 0,
                    parent_ptr: ptr,
                });
            }
            let elt = |j: usize| -> Result<Type> {
                if matches!(kind, SliceKind::Tuple) {
                    match &styp {
                        Type::Tuple(elts) if elts.len() == pbinds.len() => {
                            Ok(elts[j].clone())
                        }
                        t => Err(anyhow!(
                            "emit_clif: tuple pattern over non-tuple \
                             scrutinee {}",
                            Brief(t)
                        )),
                    }
                } else {
                    match &styp {
                        Type::Array(t) => Ok((**t).clone()),
                        t => Err(anyhow!(
                            "emit_clif: slice pattern over non-array \
                             scrutinee {}",
                            Brief(t)
                        )),
                    }
                }
            };
            let own_elt = |j: usize| -> Option<Type> {
                match (kind, own_styp.as_ref()?) {
                    (SliceKind::Tuple, Type::Tuple(elts))
                        if elts.len() == pbinds.len() =>
                    {
                        Some(elts[j].clone())
                    }
                    (SliceKind::Array, Type::Array(t)) => Some((**t).clone()),
                    _ => None,
                }
            };
            // a tuple's elements start at its base in its array
            let base = match kind {
                SliceKind::Tuple => crate::rep::TUPLE_BASE,
                _ => 0,
            };
            let leaves = pbinds
                .iter()
                .enumerate()
                .map(|(j, sub)| {
                    Ok(LeafSpec {
                        idx: ElemIdx::FromStart(base + j),
                        sub,
                        typ: elt(j)?,
                        own_typ: own_elt(j),
                    })
                })
                .collect::<Result<SmallVec<[_; 8]>>>()?;
            (leaves, IntCC::Equal, base + pbinds.len())
        }
        StructPatternNode::SlicePrefix { list: false, all, prefix, tail } => {
            for (id, start) in all
                .iter()
                .map(|id| (id, 0))
                .chain(tail.iter().map(|id| (id, prefix.len())))
            {
                binds.push(SelectArmBind::Subslice {
                    id: *id,
                    start,
                    back: 0,
                    parent_ptr: ptr,
                });
            }
            let t = match &styp {
                Type::Array(t) => (**t).clone(),
                t => {
                    return Err(anyhow!(
                        "emit_clif: slice pattern over non-array scrutinee {}",
                        Brief(t)
                    ));
                }
            };
            let own_t = match own_styp.as_ref() {
                Some(Type::Array(t)) => Some((**t).clone()),
                _ => None,
            };
            let leaves = prefix
                .iter()
                .enumerate()
                .map(|(j, sub)| LeafSpec {
                    idx: ElemIdx::FromStart(j),
                    sub,
                    typ: t.clone(),
                    own_typ: own_t.clone(),
                })
                .collect();
            (leaves, IntCC::SignedGreaterThanOrEqual, prefix.len())
        }
        StructPatternNode::SliceSuffix { all, head, suffix } => {
            for (id, back) in all
                .iter()
                .map(|id| (id, 0))
                .chain(head.iter().map(|id| (id, suffix.len())))
            {
                binds.push(SelectArmBind::Subslice {
                    id: *id,
                    start: 0,
                    back,
                    parent_ptr: ptr,
                });
            }
            let t = match &styp {
                Type::Array(t) => (**t).clone(),
                t => {
                    return Err(anyhow!(
                        "emit_clif: slice pattern over non-array scrutinee {}",
                        Brief(t)
                    ));
                }
            };
            let own_t = match own_styp.as_ref() {
                Some(Type::Array(t)) => Some((**t).clone()),
                _ => None,
            };
            let n = suffix.len();
            let leaves = suffix
                .iter()
                .enumerate()
                .map(|(j, sub)| LeafSpec {
                    idx: ElemIdx::FromEnd { back: n - j, len },
                    sub,
                    typ: t.clone(),
                    own_typ: own_t.clone(),
                })
                .collect();
            (leaves, IntCC::SignedGreaterThanOrEqual, n)
        }
        StructPatternNode::Struct { all, width, binds: sbinds } => {
            if let Some(id) = all {
                binds.push(SelectArmBind::Subslice {
                    id: *id,
                    start: 0,
                    back: 0,
                    parent_ptr: ptr,
                });
            }
            let flds = match &styp {
                Type::Struct(flds) => flds,
                t => {
                    return Err(anyhow!(
                        "emit_clif: struct pattern over non-struct scrutinee {}",
                        Brief(t)
                    ));
                }
            };
            let own_flds = match own_styp.as_ref() {
                Some(Type::Struct(flds)) => Some(flds),
                _ => None,
            };
            let leaves = sbinds
                .iter()
                .map(|(fname, i, sub)| {
                    let typ =
                        flds.get(*i).map(|(_, t, _)| t.clone()).ok_or_else(|| {
                            anyhow!(
                                "emit_clif: struct pattern field index {i} out \
                                 of range"
                            )
                        })?;
                    let own_typ = own_flds.and_then(|fs| {
                        fs.get(*i)
                            .filter(|(n, _, _)| n == fname)
                            .map(|(_, t, _)| t.clone())
                    });
                    Ok(LeafSpec { idx: ElemIdx::StructField(*i), sub, typ, own_typ })
                })
                .collect::<Result<SmallVec<[_; 8]>>>()?;
            // a struct's fields start at its base in its array
            match width {
                StructWidth::Exact(n) => {
                    (leaves, IntCC::Equal, crate::rep::STRUCT_BASE + n)
                }
                StructWidth::AtLeast(n) => {
                    (leaves, IntCC::SignedGreaterThanOrEqual, crate::rep::STRUCT_BASE + n)
                }
                StructWidth::Named(_) => {
                    return Err(anyhow!(
                        "emit_clif: a struct pattern over struct types that put its \
                         fields at different places reads them by name"
                    ));
                }
            }
        }
        _ => return Err(anyhow!("emit_clif: not a composite structural pattern")),
    };
    let n_c = cx.b.ins().iconst(types::I64, n as i64);
    let mut cond = cx.b.ins().icmp(len_cc, len, n_c);
    for leaf in &leaves {
        let at = LeafAt::Elem { ptr, idx: leaf.idx };
        if let Some(c) = emit_leaf_cond(
            cx,
            at,
            leaf.sub,
            &leaf.typ,
            leaf.own_typ.as_ref(),
            exact,
            binds,
        )? {
            cond = cx.b.ins().band(cond, c);
        }
    }
    Ok(cond)
}

/// Where a sub-pattern's value lives: every read of it is total.
#[derive(Clone, Copy)]
enum LeafAt {
    /// An element or field of the composite `ptr`.
    Elem { ptr: ClifValue, idx: ElemIdx },
    /// Payload `idx` of the variant whose borrowed words are `v`.
    Payload { v: (ClifValue, ClifValue), idx: usize },
    /// Head `idx` of the list whose words are `list`.
    ListHead { list: (ClifValue, ClifValue), idx: usize },
}

impl LeafAt {
    /// The bind of the value here, of type `typ`, as a local of `kind`.
    fn bind(self, id: BindId, typ: &Type, kind: LocalKind) -> SelectArmBind {
        match self {
            LeafAt::Elem { ptr, idx } => {
                SelectArmBind::Elem { id, idx, typ: typ.clone(), kind, parent_ptr: ptr }
            }
            LeafAt::Payload { v, idx } => SelectArmBind::Payload { id, idx, kind, on: v },
            LeafAt::ListHead { list, idx } => {
                SelectArmBind::ListHead { id, idx, kind, list }
            }
        }
    }

    /// The value's words, borrowed; null where there is none.
    fn words(self, cx: &mut BodyCx) -> Result<(ClifValue, ClifValue)> {
        let (helper, (d, p), idx) = match self {
            LeafAt::Elem { ptr, idx } => return value_leaf_words(cx, ptr, idx),
            LeafAt::Payload { v, idx } => ("graphix_variant_payload_borrowed", v, idx),
            LeafAt::ListHead { list, idx } => ("graphix_list_head_borrowed", list, idx),
        };
        let idx = cx.b.ins().iconst(types::I64, idx as i64);
        let call = cx.call_helper(helper, &[d, p, idx])?;
        Ok((call[0], call[1]))
    }

    /// The value of the composite type `typ` as a borrowed array, the empty
    /// array where it is none, and the test that it is of `typ` where its
    /// type does not say so: a payload's type is its arm's predicate's,
    /// which another case of the same tag and arity may share, and so is an
    /// element's or a head's under a composite that is not `exact`.
    fn array(
        self,
        cx: &mut BodyCx,
        typ: &Type,
        scrut_typ: Option<&Type>,
        exact: bool,
    ) -> Result<(ClifValue, Option<ClifValue>, bool)> {
        if let LeafAt::Elem { ptr, idx } = self
            && exact
        {
            let (read, idx_v) = elem_index(cx, idx);
            let helper = match read {
                ElementRead::ArrayIndex => "graphix_valarray_get_array_borrowed",
                ElementRead::StructField => "graphix_struct_get_array_borrowed",
                ElementRead::Abstract => {
                    unreachable!("abstract read has no element index")
                }
            };
            return Ok((cx.call_helper(helper, &[ptr, idx_v])?[0], None, true));
        }
        let typed =
            exact && matches!(self, LeafAt::ListHead { .. } | LeafAt::Payload { .. });
        let words = self.words(cx)?;
        let (ptr, test, whole) = value_array(cx, words, typ, scrut_typ, typed)?;
        Ok((ptr, (!typed).then_some(test), whole))
    }
}

/// The borrowed words `v` of a value of the composite type `typ` as a
/// borrowed array, the empty array where they are none (an element past
/// the length, a payload of no variant) or, unless `exact`, of another
/// type; the test that they are of `typ`; and whether passing that test
/// proves the value has `typ` whole (false when a shallow shape test
/// admits a wider member of `scrut_typ`).
fn value_array(
    cx: &mut BodyCx,
    (disc, payload): (ClifValue, ClifValue),
    typ: &Type,
    scrut_typ: Option<&Type>,
    exact: bool,
) -> Result<(ClifValue, ClifValue, bool)> {
    let (test, whole) = match exact {
        false => {
            let (test_typ, whole) = match scrut_typ {
                Some(st) => {
                    let env = cx.ctx.type_env;
                    match typ.shallow_discriminant(env, st) {
                        Some(shallow) => {
                            (Cow::Owned(shallow), holds_what_it_meets(env, typ, st))
                        }
                        None => (Cow::Borrowed(typ), true),
                    }
                }
                None => (Cow::Borrowed(typ), true),
            };
            let t = cx.interned_type(&test_typ)?;
            let call =
                cx.call_helper("graphix_inferred_type_matches", &[disc, payload, t])?;
            (cx.b.ins().icmp_imm_s(IntCC::NotEqual, call[0], 0), whole)
        }
        true => {
            let cd = clean_disc(cx.b, disc);
            (cx.b.ins().icmp_imm_s(IntCC::Equal, cd, value_disc::ARRAY), true)
        }
    };
    let empty = cx.call_helper("graphix_valarray_empty_borrowed", &[])?[0];
    Ok((cx.b.ins().select(test, payload, empty), test, whole))
}

/// The condition of the sub-pattern `sub` over the value of type `typ`
/// at `at`, pushing its binds onto `binds`; `None` when every value
/// matches. A tuple, array or struct pattern reads the value as an array.
/// `exact`: `typ` is the value's own type, not its arm's predicate's,
/// which may name one member of a union the value is any member of;
/// `scrut_typ` is the value's own type in the scrutinee when known.
fn emit_leaf_cond(
    cx: &mut BodyCx,
    at: LeafAt,
    sub: &StructPatternNode,
    typ: &Type,
    scrut_typ: Option<&Type>,
    exact: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<Option<ClifValue>> {
    stack::ensure_sufficient(|| {
        emit_leaf_cond_inner(cx, at, sub, typ, scrut_typ, exact, binds)
    })
}

fn emit_leaf_cond_inner(
    cx: &mut BodyCx,
    at: LeafAt,
    sub: &StructPatternNode,
    typ: &Type,
    scrut_typ: Option<&Type>,
    exact: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<Option<ClifValue>> {
    Ok(match sub {
        StructPatternNode::Abstract { .. } => {
            bail!("emit_clif: abstract pattern leaf not lowerable")
        }
        StructPatternNode::Ignore => None,
        StructPatternNode::Bind(id) => {
            let kind = payload_local_kind(typ).ok_or_else(|| {
                anyhow!(
                    "emit_clif: select pattern leaf bind {} not lowerable",
                    Brief(typ)
                )
            })?;
            binds.push(at.bind(*id, typ, kind));
            None
        }
        StructPatternNode::Literal { all: Some(id), value } => {
            let lit = Type::of_literal(value)?;
            let kind = payload_local_kind(&lit).ok_or_else(|| {
                anyhow!("emit_clif: select pattern capture {} not lowerable", Brief(&lit))
            })?;
            binds.push(at.bind(*id, &lit, kind));
            let bare = StructPatternNode::Literal { all: None, value: value.clone() };
            emit_leaf_cond_inner(cx, at, &bare, typ, scrut_typ, exact, binds)?
        }
        // The typed element read is total: a slot not of `prim`'s family
        // reads as 0, which a `0` literal would match. Only the value's
        // own static type proves the read faithful; any other literal
        // tests the value.
        StructPatternNode::Literal { all: None, value: v }
            if let LeafAt::Elem { ptr, idx } = at
                && exact
                && let Some(prim) = kernel_abi::scalar_prim_of_value(v)
                && kernel_abi::scalar_prim(typ) == Some(prim) =>
        {
            let elem = read_scrut_elem(cx, ptr, idx, prim)?;
            let lit = compile_const(cx.b, v, prim)?;
            Some(compile_cmp(cx.b, CmpOp::Eq, prim, elem, lit))
        }
        StructPatternNode::Literal { all: None, .. } => {
            let words = at.words(cx)?;
            Some(emit_value_leaf_cond(cx, sub, typ, scrut_typ, exact, words)?)
        }
        StructPatternNode::Or { .. } if !binds_any(sub) => {
            let words = at.words(cx)?;
            Some(emit_value_leaf_cond(cx, sub, typ, scrut_typ, exact, words)?)
        }
        StructPatternNode::Or { alts } => {
            let alts = alts
                .iter()
                .map(|alt| {
                    if !alt.may_admit(cx.ctx.type_env, typ) {
                        return Ok(None);
                    }
                    let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
                    let c =
                        emit_leaf_cond(cx, at, alt, typ, scrut_typ, exact, &mut binds)?;
                    Ok(Some((c, binds)))
                })
                .collect::<Result<Box<[Option<AltMatch>]>>>()?;
            let any = or_of_alts(cx, alts.iter().map(Option::as_ref));
            binds.push(SelectArmBind::Or(alts));
            any
        }
        StructPatternNode::Variant { tag, all, binds: payloads } => {
            if let Some(id) = all {
                binds.push(at.bind(*id, typ, LocalKind::Value));
            }
            let words = at.words(cx)?;
            let scrut_frozen = scrut_typ
                .or_else(|| exact.then_some(typ))
                .and_then(|t| freeze_node_typ(cx.ctx, t));
            Some(emit_variant_cond(
                cx,
                words,
                tag,
                payloads,
                typ,
                scrut_frozen.as_ref(),
                binds,
            )?)
        }
        StructPatternNode::Slice { kind: SliceKind::List, .. }
        | StructPatternNode::SlicePrefix { list: true, .. } => {
            let words = at.words(cx)?;
            let whole = |id| at.bind(id, typ, LocalKind::Value);
            Some(emit_list_pattern_cond(
                cx, sub, words, typ, scrut_typ, exact, whole, binds,
            )?)
        }
        StructPatternNode::Slice { .. }
        | StructPatternNode::SlicePrefix { .. }
        | StructPatternNode::SliceSuffix { .. }
        | StructPatternNode::Struct { .. } => match kernel_abi::abi_kind(typ) {
            Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
                let (ptr, test, whole) = at.array(cx, typ, scrut_typ, exact)?;
                let child_scrut = (!whole)
                    .then(|| {
                        scrut_typ.and_then(|st| composite_member(cx, sub, Some(typ), st))
                    })
                    .flatten();
                let c = emit_composite_pattern_cond(
                    cx,
                    ptr,
                    typ,
                    child_scrut.as_ref(),
                    sub,
                    whole,
                    binds,
                )?;
                Some(match test {
                    Some(t) => cx.b.ins().band(t, c),
                    None => c,
                })
            }
            other => {
                let Some(member) = composite_member(cx, sub, None, typ) else {
                    bail!(
                        "emit_clif: nested pattern over a leaf of shape {other:?} \
                         not lowerable"
                    )
                };
                let st = scrut_typ.or_else(|| exact.then_some(typ));
                let (ptr, test, whole) = at.array(cx, &member, st, false)?;
                let child_scrut = (!whole)
                    .then(|| {
                        st.and_then(|st| composite_member(cx, sub, Some(&member), st))
                    })
                    .flatten();
                let c = emit_composite_pattern_cond(
                    cx,
                    ptr,
                    &member,
                    child_scrut.as_ref(),
                    sub,
                    whole,
                    binds,
                )?;
                Some(match test {
                    Some(t) => cx.b.ins().band(t, c),
                    None => c,
                })
            }
        },
    })
}

/// The borrowed Value words of the leaf at `idx` of the composite `ptr`.
fn value_leaf_words(
    cx: &mut BodyCx,
    ptr: ClifValue,
    idx: ElemIdx,
) -> Result<(ClifValue, ClifValue)> {
    let (read, idx_v) = elem_index(cx, idx);
    let helper = match read {
        ElementRead::ArrayIndex => "graphix_valarray_get_value_borrowed",
        ElementRead::StructField => "graphix_struct_get_value_borrowed",
        ElementRead::Abstract => unreachable!("abstract read has no element index"),
    };
    let call = cx.call_helper(helper, &[ptr, idx_v])?;
    Ok((call[0], call[1]))
}

/// Whether a pattern binds a name.
fn binds_any(p: &StructPatternNode) -> bool {
    let mut any = false;
    p.ids(&mut |_| any = true);
    any
}

/// Whether a pattern reads its value as an array: a tuple, array or
/// struct pattern, not a list's.
fn is_composite_pattern(p: &StructPatternNode) -> bool {
    match p {
        StructPatternNode::Slice { kind: SliceKind::List, .. }
        | StructPatternNode::SlicePrefix { list: true, .. } => false,
        StructPatternNode::Slice { .. }
        | StructPatternNode::SlicePrefix { .. }
        | StructPatternNode::SliceSuffix { .. }
        | StructPatternNode::Struct { .. } => true,
        _ => false,
    }
}

/// Whether values of `t` are arrays the kernel reads by element.
fn is_composite(t: &Type) -> bool {
    matches!(
        kernel_abi::abi_kind(t),
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct)
    )
}

/// The composite member of the union `typ` that the structure `sp`, and
/// the predicate `pred` where there is one, may pass, frozen; several
/// that are arrays of one form read as that form ([`one_form`]). `None`
/// where there is none, or they share no form.
fn composite_member(
    cx: &BodyCx,
    sp: &StructPatternNode,
    pred: Option<&Type>,
    typ: &Type,
) -> Option<Type> {
    let env = cx.ctx.type_env;
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    union_members(env, typ, &mut members).ok()?;
    let passing = members
        .iter()
        .filter(|m| {
            sp.may_admit(env, m)
                && pred.is_none_or(|p| p.could_pass(env, m).unwrap_or(true))
        })
        .map(|m| freeze_node_typ(cx.ctx, m).filter(is_composite))
        .collect::<Option<SmallVec<[Type; 2]>>>()?;
    one_form(&passing)
}

/// The type the values of every one of the composites `members` read as:
/// tuples of one arity, structs of the same fields or arrays, each part
/// of any of its members' types.
fn one_form(members: &[Type]) -> Option<Type> {
    let (first, rest) = members.split_first()?;
    if rest.is_empty() {
        return Some(first.clone());
    }
    let part = |of: &dyn Fn(&Type) -> Option<Type>| {
        members.iter().map(of).collect::<Option<SmallVec<[Type; 2]>>>().map(union_of)
    };
    match first {
        Type::Array(_) => {
            let elt = part(&|m| match m {
                Type::Array(e) => Some((**e).clone()),
                _ => None,
            })?;
            Some(Type::Array(TypArc::new(elt)))
        }
        Type::Tuple(ts) => {
            let at = |i: usize| {
                part(&|m| match m {
                    Type::Tuple(us) if us.len() == ts.len() => Some(us[i].clone()),
                    _ => None,
                })
            };
            let parts = (0..ts.len()).map(at).collect::<Option<SmallVec<[Type; 8]>>>()?;
            Some(Type::Tuple(TypSlice::from_iter(parts)))
        }
        Type::Struct(fs) => {
            let at = |i: usize| {
                part(&|m| match m {
                    Type::Struct(gs)
                        if gs.len() == fs.len()
                            && gs.iter().zip(fs.iter()).all(|(g, f)| g.0 == f.0) =>
                    {
                        Some(gs[i].1.clone())
                    }
                    _ => None,
                })
            };
            let fields = fs
                .iter()
                .enumerate()
                .map(|(i, (n, _, w))| Some((n.clone(), at(i)?, w.clone())))
                .collect::<Option<SmallVec<[_; 8]>>>()?;
            Some(Type::Struct(TypSlice::from_iter(fields)))
        }
        _ => None,
    }
}

/// The test of a pattern that binds nothing (a literal of any type, an
/// or-pattern of such) against borrowed Value words `v` of type `typ`:
/// an element, a payload. The arm's own scrutinee tests run the same.
/// A composite alternative reads `v` as `typ`'s composite member only
/// where it is that member ([`value_array`]): the words may be none, and,
/// unless `typ` is `exact` ([`emit_leaf_cond`]), of another type.
fn emit_value_leaf_cond(
    cx: &mut BodyCx,
    sub: &StructPatternNode,
    typ: &Type,
    scrut_typ: Option<&Type>,
    exact: bool,
    v: (ClifValue, ClifValue),
) -> Result<ClifValue> {
    let kind = match kernel_abi::abi_kind(typ) {
        Some(AbiKind::Variant) => ValueKind::Variant,
        Some(AbiKind::Nullable) => ValueKind::Nullable,
        Some(AbiKind::String) => ValueKind::String,
        _ => ValueKind::Value,
    };
    let scrut = SelectScrut::Value { kind, disc: v.0, payload: v.1 };
    let member = kernel_abi::nullable_inner(typ)
        .filter(is_composite)
        .or_else(|| freeze_node_typ(cx.ctx, typ).filter(is_composite));
    // every alternative a value of the type may pass tests the whole
    // type; the reads are total, so their tests OR in one block
    let alts = match sub {
        StructPatternNode::Or { alts } => &alts[..],
        sub => std::slice::from_ref(sub),
    };
    let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
    let mut cond: Option<ClifValue> = None;
    for alt in alts.iter().filter(|a| a.may_admit(cx.ctx.type_env, typ)) {
        let c = match is_composite_pattern(alt) {
            true => {
                let (member, exact_m, st) = match &member {
                    Some(member) => (member.clone(), exact, scrut_typ),
                    None => match composite_member(cx, alt, None, typ) {
                        Some(member) => {
                            (member, false, scrut_typ.or_else(|| exact.then_some(typ)))
                        }
                        None => bail!(
                            "emit_clif: slice/tuple/struct select pattern over {} \
                             not lowerable",
                            Brief(typ)
                        ),
                    },
                };
                let (ptr, test, whole) = value_array(cx, v, &member, st, exact_m)?;
                let child_scrut = (!whole)
                    .then(|| {
                        st.and_then(|st| composite_member(cx, alt, Some(&member), st))
                    })
                    .flatten();
                let c = emit_composite_pattern_cond(
                    cx,
                    ptr,
                    &member,
                    child_scrut.as_ref(),
                    alt,
                    whole,
                    &mut binds,
                )?;
                Some(cx.b.ins().band(test, c))
            }
            false => emit_structure_cond(
                cx, alt, typ, false, scrut, typ, scrut_typ, exact, &mut binds,
            )?,
        };
        let c = match c {
            Some(c) => c,
            None => cx.b.ins().iconst(types::I8, 1),
        };
        cond = Some(match cond {
            None => c,
            Some(acc) => cx.b.ins().bor(acc, c),
        });
    }
    if !binds.is_empty() {
        bail!("emit_clif: a value leaf pattern binds")
    }
    Ok(cond.unwrap_or_else(|| cx.b.ins().iconst(types::I8, 0)))
}

/// Arm `pat`'s pattern condition against `scrut`, pushing its binds
/// onto `binds`; `None` when the arm matches unconditionally. An
/// or-pattern installs its shared binds itself, in the chain's done
/// block ([`emit_or_chain`]): a miss goes to `nomatch`, else binds
/// standing placeholders.
fn emit_arm_condition(
    cx: &mut BodyCx,
    pat: &PatternNode,
    scrut: SelectScrut,
    scrut_typ: &Type,
    nomatch: Option<Block>,
    mask: Option<ClifValue>,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<Option<ClifValue>> {
    if let StructPatternNode::Or { alts } = &pat.structure_predicate {
        let arm = or_arm(cx, pat, alts, scrut, scrut_typ)?;
        let pred = &pat.type_predicate;
        let nomatch = match nomatch {
            Some(b) => NoMatch::Fail(b),
            None => {
                NoMatch::Placeholders(cx.b.ins().band_imm_u(scrut.disc(), STALE | MOVED))
            }
        };
        let mut alt = |cx: &mut BodyCx, k: usize| {
            emit_alt_match(cx, alts, k, &arm, pred, scrut, scrut_typ)
        };
        let m = emit_or_chain(cx, alts.len(), &mut alt, scrut, nomatch, mask)?;
        return Ok(Some(m));
    }
    let (tcond, scond) = emit_arm_cond(cx, pat, scrut, scrut_typ, binds)?;
    Ok(match (tcond, scond) {
        (None, None) => None,
        (Some(c), None) | (None, Some(c)) => Some(c),
        (Some(a), Some(b)) => Some(cx.b.ins().band(a, b)),
    })
}

/// The shared arm chain: pattern conditions, per-arm binds and the
/// fail-block plumbing, identical between value and tail position.
/// `emit_arm` runs in the matched block with the arm's binds installed
/// and must leave it terminated; it gets the env mark to truncate to,
/// the mark every local above which it drops, and the fold of the
/// consulted guards ([`CONSUMED_NONE`]) at its point (structure-failed
/// arms and arms below the taken one contribute nothing). `emit_miss`
/// handles a tainted scrutinee, which makes no selection and consults
/// no guard; `emit_undet` the undecidable outcome (a bottom consulted
/// guard), given its STALE and MOVED bits (0 = fresh).
pub(super) fn emit_select_arms(
    cx: &mut BodyCx,
    sel: &Select,
    scrut: SelectScrut,
    scrut_typ: &Type,
    emit_arm: &mut dyn FnMut(&mut BodyCx, &Node, usize, usize, ClifValue) -> Result<()>,
    emit_miss: &mut dyn FnMut(&mut BodyCx) -> Result<()>,
    emit_undet: &mut dyn FnMut(&mut BodyCx, ClifValue) -> Result<()>,
) -> Result<()> {
    let sdisc = scrut.disc();
    let miss_bl = cx.b.create_block();
    let n = sel.arms.len();
    // an arm no value of this scrutinee passes is never taken, and its
    // pattern need not fit the scrutinee's layout: an instance's scrutinee
    // may be one member of a declared variable's bound
    let live: SmallVec<[bool; 8]> = sel
        .arms
        .iter()
        .map(|(pat, _)| {
            let env = cx.ctx.type_env;
            let pred = resolve_node_typ(cx.ctx, &pat.type_predicate);
            pred.could_pass(env, scrut_typ).unwrap_or(true)
                && pat.structure_predicate.may_admit(env, scrut_typ)
        })
        .collect();
    let Some(last) = live.iter().rposition(|l| *l) else {
        bail!("emit_clif: no select arm can match {}", Brief(scrut_typ))
    };
    // At any read this holds the fold over exactly the consultation
    // points control flow executed.
    let acc = cx.b.declare_var(types::I64);
    let init = cx.b.ins().iconst(types::I64, CONSUMED_NONE);
    cx.b.def_var(acc, init);
    let chain_bl = cx.b.create_block();
    let clean = is_untainted(cx.b, sdisc);
    cx.b.ins().brif(clean, chain_bl, &[], miss_bl, &[]);
    cx.b.switch_to_block(chain_bl);
    cx.b.seal_block(chain_bl);
    let mut undet_bl: Option<Block> = None;
    for (i, (pat, body)) in sel.arms.iter().enumerate() {
        if !live[i] {
            continue;
        }
        let is_last = i == last;
        let has_guard = pat.guard.is_some();
        // typecheck forbids a guarded final arm. A guarded arm is the last
        // live one where every arm below it is dead at this scrutinee: a
        // value its guard refuses matches no arm, as in the node-walk.
        if has_guard && i + 1 == n {
            bail!(
                "emit_clif: guard on the final select arm — the chain could miss \
                 every arm"
            );
        }
        // An or-chain binds the shared BindIds in its done block, so the
        // mark is taken before it and the arm-exit drops cover them.
        let mark = cx.env.mark();
        let or_fail = matches!(&pat.structure_predicate, StructPatternNode::Or { .. })
            .then(|| cx.b.create_block());
        let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
        let pcond =
            emit_arm_condition(cx, pat, scrut, scrut_typ, or_fail, None, &mut binds)?;
        let matched = cx.b.create_block();
        let fail: Option<Block> = match or_fail {
            Some(f) => Some(f),
            None if pcond.is_some() || has_guard => Some(cx.b.create_block()),
            None => None,
        };
        match (pcond, fail) {
            (Some(c), Some(f)) => {
                cx.b.ins().brif(c, matched, &[], f, &[]);
            }
            _ => {
                cx.b.ins().jump(matched, &[]);
            }
        }
        cx.b.switch_to_block(matched);
        cx.b.seal_block(matched);
        let mut reads = Refs::default();
        body.refs(&mut reads);
        if let Some(g) = &pat.guard {
            g.node.refs(&mut reads);
        }
        retain_read(&mut binds, &reads);
        install_arm_binds(cx, &binds, scrut, None)?;
        if let (Some(g), Some(fail)) = (&pat.guard, fail) {
            let gmark = cx.env.mark();
            let gcv = g.node.emit_clif(cx)?;
            let gbot = is_tainted(cx.b, gcv.disc);
            let eff = emit_guard_eff(cx, &g.node, gcv)?;
            emit_scope_drops(cx, gmark)?;
            cx.env.truncate(gmark);
            let cur = cx.b.use_var(acc);
            let n = fold_consumed(cx.b, cur, gcv.disc);
            cx.b.def_var(acc, n);
            let ub = *undet_bl.get_or_insert_with(|| cx.b.create_block());
            let cont = cx.b.create_block();
            // Drop this arm's owned binds before the shared undet block.
            let ubdrop = cx.b.create_block();
            cx.b.ins().brif(gbot, ubdrop, &[], cont, &[]);
            cx.b.switch_to_block(ubdrop);
            cx.b.seal_block(ubdrop);
            emit_scope_drops(cx, mark)?;
            cx.b.ins().jump(ub, &[]);
            cx.b.switch_to_block(cont);
            cx.b.seal_block(cont);
            let body_blk = cx.b.create_block();
            // Guard-false falls through to the next arm; the matched
            // region's owned binds drop on the way out.
            let gfail = cx.b.create_block();
            cx.b.ins().brif(eff, body_blk, &[], gfail, &[]);
            cx.b.switch_to_block(gfail);
            cx.b.seal_block(gfail);
            emit_scope_drops(cx, mark)?;
            cx.b.ins().jump(fail, &[]);
            cx.b.switch_to_block(body_blk);
            cx.b.seal_block(body_blk);
        }
        let guards_stale = cx.b.use_var(acc);
        emit_arm(cx, body, mark, mark, guards_stale)?;
        match fail {
            Some(f) => {
                cx.b.switch_to_block(f);
                cx.b.seal_block(f);
                if is_last {
                    // a valid scrutinee matches an exhaustive chain: this is
                    // a hole in the check, said as the node-walk says it
                    let site = cx.const_ptr(KernelConst::NoMatchSite(Box::new(
                        NoMatchSite::new(sel.spec.clone()),
                    )))?;
                    cx.call_helper("graphix_select_no_match", &[site])?;
                    cx.b.ins().jump(miss_bl, &[]);
                }
            }
            // An unconditional arm consumed control flow.
            None => break,
        }
    }
    cx.b.switch_to_block(miss_bl);
    cx.b.seal_block(miss_bl);
    emit_miss(cx)?;
    if let Some(ub) = undet_bl {
        cx.b.switch_to_block(ub);
        cx.b.seal_block(ub);
        // The undecidable outcome is fresh iff a consumed input fired,
        // the scrutinee or a consulted guard, and moved iff one did.
        let af = cx.b.use_var(acc);
        let all = fold_consumed(cx.b, af, sdisc);
        let undet_tag = consumed_tag(cx.b, all);
        emit_undet(cx, undet_tag)?;
    }
    Ok(())
}

fn emit_guard_eff(cx: &mut BodyCx, guard: &Node, gcv: CompiledExpr) -> Result<ClifValue> {
    match cx.node_kind(guard.typ()) {
        Some(AbiKind::Scalar(PrimType::Bool)) => {
            let valid = is_untainted(cx.b, gcv.disc);
            Ok(cx.b.ins().band(gcv.payload, valid))
        }
        Some(AbiKind::Unit) => Ok(cx.b.ins().iconst(types::I8, 0)),
        _ => Err(fusion::blocker(
            guard.spec(),
            format_compact!(
                "emit_clif: select guard of non-bool type {}",
                Brief(guard.typ())
            ),
        )),
    }
}

/// The test of the inferred predicate `pred` over `scrut`, as the
/// node-walk's shape test reads it (`None`: every value passes), and
/// whether a value it admits is of `pred` whole. A shallow test admits a
/// member by its outermost shape, and the predicate may be narrower than
/// that member: `(false, n)` over `([bool, null], i64)` types its first
/// element `bool`.
fn emit_inferred_guard_cond(
    cx: &mut BodyCx,
    pred: &Type,
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<(Option<ClifValue>, bool)> {
    let pred = resolve_node_typ(cx.ctx, pred);
    if pred == *scrut_typ || matches!(pred, Type::Any) {
        return Ok((None, true));
    }
    let env = cx.ctx.type_env;
    let (pred, whole) = match pred.shallow_discriminant(env, scrut_typ) {
        Some(shallow) => {
            let whole = holds_what_it_meets(env, &pred, scrut_typ);
            (shallow, whole)
        }
        None => (pred, true),
    };
    if pred.decided_holds(env, scrut_typ).unwrap_or(false) {
        return Ok((None, whole));
    }
    let cond = match &pred {
        Type::Primitive(prims) => {
            let disc = clean_disc(cx.b, scrut.disc());
            let mut cond = cx.b.ins().iconst(types::I8, 0);
            for prim in prims.iter() {
                let matches = cx.b.ins().icmp_imm_s(IntCC::Equal, disc, prim as i64);
                cond = cx.b.ins().bor(cond, matches);
            }
            cond
        }
        Type::Any => return Ok((None, whole)),
        _ => {
            let payload = match scrut {
                SelectScrut::Scalar { value, prim, .. } => {
                    scalar_to_payload_i64(cx.b, prim, value)
                }
                SelectScrut::Value { payload, .. } => payload,
                SelectScrut::Composite { ptr, .. } => ptr,
            };
            let typ = cx.interned_type(&pred)?;
            cx.call_helper(
                "graphix_inferred_type_matches",
                &[scrut.disc(), payload, typ],
            )?[0]
        }
    };
    Ok((Some(cond), whole))
}

/// Whether `pred` holds the whole of every member of `scrut_typ` it could
/// pass, so a value of one has `pred`'s types throughout.
fn holds_what_it_meets(env: &Env, pred: &Type, scrut_typ: &Type) -> bool {
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    union_members(env, scrut_typ, &mut members).is_ok()
        && pred.holds_what_it_meets(env, &members, Type::could_pass)
}

/// The type to test against `scrut_typ` for a written predicate `pred_typ`:
/// its O(1) shallow discriminator when `pred_typ` holds the whole of every
/// member of `scrut_typ` it could pass, else `pred_typ` itself.
fn written_test_type<'a>(
    cx: &BodyCx,
    pred_typ: &'a Type,
    scrut_typ: &Type,
    held: Option<bool>,
) -> Cow<'a, Type> {
    let env = cx.ctx.type_env;
    let held = held.unwrap_or_else(|| holds_what_it_meets(env, pred_typ, scrut_typ));
    if held && let Some(shallow) = pred_typ.shallow_discriminant(env, scrut_typ) {
        return Cow::Owned(shallow);
    }
    Cow::Borrowed(pred_typ)
}

/// Emit arm `pat`'s pattern condition against `scrut`: the type
/// predicate (`tcond`) and the structure condition (`scond`), pushing
/// the pattern's binds onto `binds`.
fn emit_arm_cond(
    cx: &mut BodyCx,
    pat: &PatternNode,
    scrut: SelectScrut,
    scrut_typ: &Type,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<(Option<ClifValue>, Option<ClifValue>)> {
    let exact = match scrut {
        SelectScrut::Composite { exact, .. } => exact,
        _ => true,
    };
    let member_test = match scrut {
        SelectScrut::Composite { .. } => !type_test_is_trivial(cx, pat, scrut_typ),
        _ => pat.explicit_type_predicate,
    };
    if member_test
        && let Some(m) = emit_member_cond(
            cx,
            &pat.structure_predicate,
            &pat.type_predicate,
            pat.explicit_type_predicate,
            scrut,
            scrut_typ,
            exact,
            binds,
        )?
    {
        return Ok((Some(m.0), m.1));
    }
    let tcond = emit_type_test(cx, pat, scrut, scrut_typ)?;
    let scond = emit_structure_cond(
        cx,
        &pat.structure_predicate,
        &pat.type_predicate,
        tcond.is_some(),
        scrut,
        scrut_typ,
        None,
        exact,
        binds,
    )?;
    Ok((tcond, scond))
}

/// An arm's written type test against `scrut`: `None` for an inferred
/// predicate, or one every value of the scrutinee's type passes.
fn emit_type_test(
    cx: &mut BodyCx,
    pat: &PatternNode,
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<Option<ClifValue>> {
    match pat.explicit_type_predicate {
        true => emit_predicate_test(cx, pat, scrut, scrut_typ),
        false => Ok(None),
    }
}

/// The test of `scrut` against an arm's type predicate: `None` where
/// every value of the scrutinee's type passes.
fn emit_predicate_test(
    cx: &mut BodyCx,
    pat: &PatternNode,
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<Option<ClifValue>> {
    Ok(if type_test_is_trivial(cx, pat, scrut_typ) {
        None
    } else {
        let pred = freeze_node_typ(cx.ctx, &pat.type_predicate).ok_or_else(|| {
            anyhow!(
                "emit_clif: select type predicate {} doesn't \
                         freeze concrete",
                Brief(&pat.type_predicate)
            )
        })?;
        match &pred {
            // Over a primitive union, a primitive predicate is a test of
            // the value's tag against each of its members.
            Type::Primitive(p)
                if matches!(scrut_typ, Type::Primitive(_))
                    && matches!(
                        scrut,
                        SelectScrut::Value { kind: ValueKind::Value, .. }
                    ) =>
            {
                let disc = scrut.disc();
                let cd = clean_disc(cx.b, disc);
                let mut cond: Option<ClifValue> = None;
                for t in p.iter() {
                    let td = cx.b.ins().iconst(types::I64, t as i64);
                    let eq = cx.b.ins().icmp(IntCC::Equal, cd, td);
                    cond = Some(match cond {
                        None => eq,
                        Some(c) => cx.b.ins().bor(c, eq),
                    });
                }
                cond
            }
            Type::Primitive(p)
                if p.contains(netidx_value::Typ::Null) && p.iter().count() == 1 =>
            {
                Some(emit_null_cond(cx, scrut, scrut_typ)?)
            }
            // Over a union or a lone variant, the value's own test against
            // the predicate, as the node-walk tests a written one.
            // CR claude for claude: [perf/medium] An option or a result (`[List<i64>,
            // null]`, `[i64, Error<string>]`, and `[i64, null, Error<string>]` or
            // `[i64, string, Error<string>]`, whose primitives merge) is a
            // `ValueKind::Nullable` scrutinee, which this test does not admit. So a
            // written type other than one primitive or the union's own array, tuple or
            // struct is refused as not lowerable: `Error<string> as e`, `[i64, null] as
            // n`, `List<i64> as l`, `` `A(i64) as v `` over `` [`A(i64), null] ``.
            // `emit_null_cond` likewise refuses a `null` arm over a result union,
            // though its disc test is right for any Value. The whole function, and a
            // fold or map around it, falls to the node-walk: 0.5 s for 200000 elements
            // against 0.16 s when the arm is written `error as _`. The same tests over
            // a union of three composite members fuse, and design/strict_fusion.md
            // lists written type tests over any union as covered. Fix: admit `Nullable`
            // here for predicates that are not a single primitive (those keep the tag
            // test below), and remove the error-marked refusal in `emit_null_cond`.
            // probe:
            // design/review-2026-12-26/repro/f-select-result-union-loses-fusion.gx
            // (f-select-03)
            _ if matches!(scrut_typ, Type::Set(_) | Type::Variant(..))
                && matches!(
                    scrut,
                    SelectScrut::Value {
                        kind: ValueKind::Value | ValueKind::Variant,
                        ..
                    }
                ) =>
            {
                let SelectScrut::Value { disc, payload, .. } = scrut else {
                    unreachable!()
                };
                let test_typ =
                    written_test_type(cx, &pat.type_predicate, scrut_typ, None);
                let typ = cx.interned_type(&test_typ)?;
                let call = cx.call_helper("graphix_value_is_a", &[typ, disc, payload])?;
                Some(cx.b.ins().icmp_imm_s(IntCC::NotEqual, call[0], 0))
            }
            Type::Primitive(p)
                if !p.contains(netidx_value::Typ::Null) && p.iter().count() == 1 =>
            {
                let pt = p.iter().next().unwrap();
                match scrut {
                    SelectScrut::Scalar { prim, .. }
                        if PrimType::from_typ(pt) == Some(prim) =>
                    {
                        None
                    }
                    SelectScrut::Value { kind: ValueKind::Nullable, disc, .. } => {
                        let cd = clean_disc(cx.b, disc);
                        let exact = kernel_abi::nullable_inner(&scrut_typ).is_some_and(
                            |t| matches!(t, Type::Primitive(q) if q.exactly_one() == Some(pt)),
                        );
                        let tag = match PrimType::from_typ(pt) {
                            Some(prim) => Some(scalar_disc(cx.b, prim)),
                            None if pt == netidx_value::Typ::String => {
                                Some(cx.b.ins().iconst(types::I64, value_disc::STRING))
                            }
                            None if pt == netidx_value::Typ::Error => {
                                Some(cx.b.ins().iconst(types::I64, value_disc::ERROR))
                            }
                            None => None,
                        };
                        match (kernel_abi::nullable_error_marked(&scrut_typ), exact, tag)
                        {
                            // `[T, null]` tested for `T`: "is a T" is "is not null"
                            (Some(false), true, _) => Some(cx.b.ins().icmp_imm_s(
                                IntCC::NotEqual,
                                cd,
                                value_disc::NULL,
                            )),
                            // the value's own tag against the predicate's
                            (Some(_), _, Some(td)) => {
                                Some(cx.b.ins().icmp(IntCC::Equal, cd, td))
                            }
                            (Some(_), _, None) => {
                                return Err(anyhow!(
                                    "emit_clif: non-register type predicate \
                                     {} over {} not lowerable",
                                    Brief(&pred),
                                    Brief(scrut_typ)
                                ));
                            }
                            (None, ..) => {
                                return Err(anyhow!(
                                    "emit_clif: Nullable scrutinee \
                                     {} has no marker shape",
                                    Brief(scrut_typ)
                                ));
                            }
                        }
                    }
                    _ => {
                        return Err(anyhow!(
                            "emit_clif: type predicate {} over \
                                 scrutinee {} not lowerable",
                            Brief(&pred),
                            Brief(scrut_typ)
                        ));
                    }
                }
            }
            _ => {
                return Err(anyhow!(
                    "emit_clif: type predicate {} not lowerable",
                    Brief(&pred)
                ));
            }
        }
    })
}

/// Whether every value of the scrutinee's type passes `pred_typ`: the
/// predicate holds the type, which holds no abstract type (whose test
/// is nominal).
fn pred_test_is_trivial(cx: &BodyCx, pred_typ: &Type, scrut_typ: &Type) -> bool {
    let env = cx.ctx.type_env;
    !scrut_typ.holds_abstract(env)
        && resolve_node_typ(cx.ctx, pred_typ)
            .decided_holds(env, scrut_typ)
            .unwrap_or(false)
}

/// Whether every value of the scrutinee's type passes an arm's type test.
fn type_test_is_trivial(cx: &BodyCx, pat: &PatternNode, scrut_typ: &Type) -> bool {
    pred_test_is_trivial(cx, &pat.type_predicate, scrut_typ)
}

fn emit_null_cond(cx: &mut BodyCx, scrut: SelectScrut, typ: &Type) -> Result<ClifValue> {
    match scrut {
        SelectScrut::Value { kind: ValueKind::Nullable, .. }
            if kernel_abi::nullable_error_marked(typ) != Some(false) =>
        {
            bail!("emit_clif: null predicate over a result union {}", Brief(typ))
        }
        SelectScrut::Value {
            kind: ValueKind::Nullable | ValueKind::Value, disc, ..
        } => {
            let disc = clean_disc(cx.b, disc);
            Ok(cx.b.ins().icmp_imm_s(IntCC::Equal, disc, value_disc::NULL))
        }
        _ => bail!("emit_clif: null predicate over {}", Brief(typ)),
    }
}

/// OR `TAINT|STALE` into `disc` when `cond` is false: the pattern did
/// not match, so nothing was delivered to this bind and a guard reading
/// it bottoms. `None` = the caller already branched on the condition.
// CR claude for claude: [dead/low] This never does anything: every caller of
// `install_arm_binds` and `emit_arm_condition` passes `None` for `mask`, and
// `emit_or_chain` only receives that same value, so the `Some` branch cannot run. Two
// more parameters are fixed in the same way: `emit_arm_condition`'s `nomatch` is always
// Some for an or-pattern arm, the only kind that reads it, and the `drops_from` that
// `emit_select_arms` hands its callback always equals `mark`. They and their comments
// describe a guard prologue that installed an arm's binds before branching on its
// pattern, which is gone. Fix: delete this function, the `mask` and `drops_from`
// parameters, the `None` case of `nomatch`, and the comments about masks and the
// prologue. Keep the reads' drop-safe defaults and `NoMatch::Placeholders` for a nested
// or-pattern: a destructuring `let` and a loop's element (`emit_let_binds`,
// `emit_composite_binds`) still install binds unbranched over a bottom value. Found by
// reading; not run. (f-select-04)
fn mask_unmatched(
    cx: &mut BodyCx,
    disc: ClifValue,
    cond: Option<ClifValue>,
) -> ClifValue {
    match cond {
        None => disc,
        Some(c) => {
            let t = cx.b.ins().iconst(types::I64, TAINT | STALE);
            let z = cx.b.ins().iconst(types::I64, 0);
            let m = cx.b.ins().select(c, z, t);
            cx.b.ins().bor(disc, m)
        }
    }
}

/// The list-pattern condition + binds over the list whose words are
/// `list`, of type `list_typ`: one `graphix_list_match` spine walk (`k`
/// cells, `exact` requires nil after); head binds clone out by ABI kind;
/// the rest bind is the k-th tail, shared; `whole` is the `@` bind of
/// the list where it was read. Each head's own pattern is a leaf, its
/// type the value's own where `typed` ([`emit_leaf_cond`]'s `exact`).
/// The `List<T>` type of a list pattern over `scrut_typ` (a bare `List` or
/// a union holding one or more `List` members), and whether `scrut_typ` is
/// that bare `List` alone.
fn list_pattern_type(cx: &BodyCx, scrut_typ: &Type) -> Result<(Type, bool)> {
    if scrut_typ.with_deref(|t| matches!(t, Some(Type::List(_)))) {
        return Ok((scrut_typ.clone(), true));
    }
    let env = cx.ctx.type_env;
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    union_members(env, scrut_typ, &mut members)?;
    let mut elems: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        let frozen = freeze_node_typ(cx.ctx, m).ok_or_else(|| {
            anyhow!("emit_clif: list pattern over non-list {}", Brief(scrut_typ))
        })?;
        match &frozen {
            Type::Any => {
                bail!("emit_clif: list pattern over {} not lowerable", Brief(scrut_typ))
            }
            Type::List(et) => elems.push((**et).clone()),
            _ => (),
        }
    }
    if elems.is_empty() {
        bail!("emit_clif: list pattern over non-list {}", Brief(scrut_typ));
    }
    Ok((Type::List(TypArc::new(union_of(elems))), false))
}

fn emit_list_pattern_cond(
    cx: &mut BodyCx,
    pat: &StructPatternNode,
    list: (ClifValue, ClifValue),
    list_typ: &Type,
    scrut_list_typ: Option<&Type>,
    typed: bool,
    whole: impl FnOnce(BindId) -> SelectArmBind,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<ClifValue> {
    let et = list_typ
        .with_deref(|t| match t {
            Some(Type::List(et)) => Some((**et).clone()),
            _ => None,
        })
        .ok_or_else(|| {
            anyhow!("emit_clif: list pattern over non-list {}", Brief(list_typ))
        })?;
    let scrut_et = scrut_list_typ.and_then(|st| list_pattern_type(cx, st).ok()).and_then(
        |(lt, _)| {
            lt.with_deref(|t| match t {
                Some(Type::List(et)) => Some((**et).clone()),
                _ => None,
            })
        },
    );
    let (all, elems, exact, tail) = match pat {
        StructPatternNode::Slice { kind: SliceKind::List, all, binds: pb } => {
            (all, pb, true, None)
        }
        StructPatternNode::SlicePrefix { list: true, all, prefix, tail } => {
            (all, prefix, false, tail.as_ref())
        }
        _ => bail!("emit_clif: a list pattern condition of a non-list pattern"),
    };
    if let Some(id) = all {
        binds.push(whole(*id));
    }
    let k = elems.len();
    let kc = cx.b.ins().iconst(types::I64, k as i64);
    let ex = cx.b.ins().iconst(types::I8, exact as i64);
    let mut cond = cx.call_helper("graphix_list_match", &[list.0, list.1, kc, ex])?[0];
    for (idx, sub) in elems.iter().enumerate() {
        if let Some(c) = emit_leaf_cond(
            cx,
            LeafAt::ListHead { list, idx },
            sub,
            &et,
            scrut_et.as_ref(),
            typed,
            binds,
        )? {
            cond = cx.b.ins().band(cond, c);
        }
    }
    if let Some(id) = tail {
        binds.push(SelectArmBind::ListTail { id: *id, k, list });
    }
    Ok(cond)
}

/// The [`LocalKind`] a non-scalar bind takes (a variant payload, a
/// leaf, a list head, a nullable's payload), by its ABI kind.
/// `Unit`/`Null` (and shapes with no kernel encoding) refuse.
fn payload_local_kind(t: &Type) -> Option<LocalKind> {
    kernel_abi::abi_kind(t).and_then(LocalKind::of)
}

/// [`payload_local_kind`] of a non-scalar.
fn owned_kind(t: &Type) -> Option<OwnedKind> {
    payload_local_kind(t).and_then(|l| l.owned().ok())
}

/// The container an owned bind is read out of.
#[derive(Clone, Copy)]
enum ReadFrom {
    /// The scrutinee itself, an option's payload or a union's member.
    Value,
    /// A variant payload.
    Payload,
    /// A list head.
    ListHead,
}

/// The helper reading an owned `kind` out of `from`.
fn owned_read_helper(from: ReadFrom, kind: OwnedKind) -> &'static str {
    match (from, kind) {
        (ReadFrom::Value, OwnedKind::Composite) => "graphix_nullable_array",
        (ReadFrom::Value, OwnedKind::String) => "graphix_nullable_string",
        (ReadFrom::Value, OwnedKind::Value) => "graphix_value_clone",
        (ReadFrom::Payload, OwnedKind::Composite) => "graphix_variant_payload_array",
        (ReadFrom::Payload, OwnedKind::String) => "graphix_variant_payload_string",
        (ReadFrom::Payload, OwnedKind::Value) => "graphix_variant_payload_value",
        (ReadFrom::ListHead, OwnedKind::Composite) => "graphix_list_get_array",
        (ReadFrom::ListHead, OwnedKind::String) => "graphix_list_get_string",
        (ReadFrom::ListHead, OwnedKind::Value) => "graphix_list_get_value",
    }
}

/// The `kind` list head the helper call over `args` reads.
fn owned_list_head(
    cx: &mut BodyCx,
    kind: OwnedKind,
    args: &[ClifValue],
) -> Result<(ClifValue, ClifValue)> {
    let call = cx.call_helper(owned_read_helper(ReadFrom::ListHead, kind), args)?;
    Ok(owned_words(cx.b, kind.into(), &call))
}

/// Install an arm's `binds` into the env.
fn cast_u64_to_prim_checked(
    b: &mut FunctionBuilder,
    disc: ClifValue,
    raw: ClifValue,
    prim: PrimType,
) -> ClifValue {
    let mut value = cast_u64_to_prim(b, raw, prim);
    if prim == PrimType::Bool {
        let cd = clean_disc(b, disc);
        let is_bool = b.ins().icmp_imm_s(IntCC::Equal, cd, value_disc::BOOL);
        let zero = zero_const(b, prim);
        value = b.ins().select(is_bool, value, zero);
    }
    value
}

/// `mask` is the arm's pattern condition when the caller has NOT
/// branched on it (the guard prologue); the take chain installs
/// inside the matched block and passes `None`.
fn install_arm_binds(
    cx: &mut BodyCx,
    binds: &[SelectArmBind],
    scrut: SelectScrut,
    mask: Option<ClifValue>,
) -> Result<()> {
    for bind in binds {
        let (sdisc, spayload) = match scrut {
            SelectScrut::Value { disc, payload, .. } => (disc, Some(payload)),
            s => (s.disc(), None),
        };
        let value_payload = || {
            spayload.ok_or_else(|| {
                anyhow!("emit_clif: a variant or nullable bind without a value scrutinee")
            })
        };
        // The bound (disc, payload, kind); the disc takes the
        // scrutinee's flags below.
        let (id, disc, payload, kind) = match bind {
            SelectArmBind::Scrut(id) => {
                let SelectScrut::Scalar { value, prim, .. } = scrut else {
                    bail!("emit_clif: scrutinee bind without a scalar scrutinee");
                };
                (*id, scalar_disc(cx.b, prim), value, LocalKind::Scalar(prim))
            }
            SelectArmBind::Value { id, kind: LocalKind::Scalar(prim) } => {
                let value =
                    cast_u64_to_prim_checked(cx.b, sdisc, value_payload()?, *prim);
                (*id, scalar_disc(cx.b, *prim), value, LocalKind::Scalar(*prim))
            }
            SelectArmBind::Value { id, kind } => {
                let owned = kind.owned()?;
                let helper = owned_read_helper(ReadFrom::Value, owned);
                let call = cx.call_helper(helper, &[sdisc, value_payload()?])?;
                let (d, p) = owned_words(cx.b, *kind, &call);
                (*id, d, p, *kind)
            }
            SelectArmBind::Payload { id, idx, kind, on: (vd, vp) } => {
                let (vd, vp) = (*vd, *vp);
                let idx_c = cx.b.ins().iconst(types::I64, *idx as i64);
                match kind {
                    LocalKind::Scalar(prim) => {
                        let call = cx.call_helper(
                            variant_payload_helper(*prim),
                            &[vd, vp, idx_c],
                        )?;
                        (*id, scalar_disc(cx.b, *prim), call[0], *kind)
                    }
                    kind => {
                        let helper = owned_read_helper(ReadFrom::Payload, kind.owned()?);
                        let call = cx.call_helper(helper, &[vd, vp, idx_c])?;
                        let (d, p) = owned_words(cx.b, *kind, &call);
                        (*id, d, p, *kind)
                    }
                }
            }
            SelectArmBind::ListHead { id, idx, kind, list } => {
                let j = cx.b.ins().iconst(types::I64, *idx as i64);
                let args = [list.0, list.1, j];
                let (d, p) = match *kind {
                    LocalKind::Scalar(p) => {
                        let call = cx.call_helper("graphix_list_head_borrowed", &args)?;
                        let (hdisc, raw) = (call[0], call[1]);
                        (
                            scalar_disc(cx.b, p),
                            cast_u64_to_prim_checked(cx.b, hdisc, raw, p),
                        )
                    }
                    LocalKind::Composite => {
                        owned_list_head(cx, OwnedKind::Composite, &args)?
                    }
                    LocalKind::String => owned_list_head(cx, OwnedKind::String, &args)?,
                    LocalKind::Value => owned_list_head(cx, OwnedKind::Value, &args)?,
                };
                (*id, d, p, *kind)
            }
            SelectArmBind::ListTail { id, k, list } => {
                let kc = cx.b.ins().iconst(types::I64, *k as i64);
                let call = cx.call_helper("graphix_list_tail", &[list.0, list.1, kc])?;
                (*id, call[0], call[1], LocalKind::Value)
            }
            SelectArmBind::Elem { id, idx, typ, kind, parent_ptr } => match kind {
                LocalKind::Scalar(prim) => {
                    let v = read_scrut_elem(cx, *parent_ptr, *idx, *prim)?;
                    (*id, scalar_disc(cx.b, *prim), v, *kind)
                }
                kind => {
                    let (read, idx_v) = elem_index(cx, *idx);
                    let call = cx.call_helper(
                        element_read_helper(typ, read)?,
                        &[*parent_ptr, idx_v],
                    )?;
                    let (d, p) = owned_words(cx.b, *kind, &call);
                    (*id, d, p, *kind)
                }
            },
            SelectArmBind::Subslice { id, start, back, parent_ptr } => {
                let start = cx.b.ins().iconst(types::I64, *start as i64);
                let back = cx.b.ins().iconst(types::I64, *back as i64);
                let call = cx.call_helper(
                    "graphix_valarray_subslice",
                    &[*parent_ptr, start, back],
                )?;
                let bits = call[0];
                (
                    *id,
                    cx.b.ins().iconst(types::I64, value_disc::ARRAY),
                    bits,
                    LocalKind::Composite,
                )
            }
            SelectArmBind::Or(alts) => {
                let stale = cx.b.ins().band_imm_u(sdisc, STALE | MOVED);
                let nomatch = NoMatch::Placeholders(stale);
                let mut alt = |_: &mut BodyCx, k: usize| Ok(alts[k].clone());
                stack::ensure_sufficient(|| {
                    emit_or_chain(cx, alts.len(), &mut alt, scrut, nomatch, mask)
                })?;
                continue;
            }
        };
        let disc = propagate_flags(cx.b, disc, &[sdisc]);
        let disc = mask_unmatched(cx, disc, mask);
        bind_local(cx, PAT_BIND_NAME, disc, payload, kind, Some(id));
    }
    Ok(())
}

/// Value-position arm-body emission: widen the arm's result to the
/// select's merge shape and jump to the merge block. `guards_stale` is
/// the consulted guards' fold at this arm ([`CONSUMED_NONE`]).
fn emit_select_value_arm(
    cx: &mut BodyCx,
    body: &Node,
    mark: usize,
    drops_from: usize,
    merge_shape: SelectMerge,
    merge: Block,
    scrut_disc: ClifValue,
    guards_stale: ClifValue,
) -> Result<()> {
    let body_frozen =
        kernel_abi::freeze_for_abi_normalized(body.typ()).ok_or_else(|| {
            anyhow!(
                "emit_clif: select arm type {} doesn't freeze concrete",
                Brief(body.typ())
            )
        })?;
    // A never arm's fire follows the scrutinee and consulted guards,
    // independent of its arguments' fires. Its arguments still run.
    // Any other bottom-typed body's production contributes its own fire.
    let (disc, payload) = match body_frozen {
        Type::Bottom => {
            let produced = body.emit_clif(cx)?;
            let cv = emit_bottom_of_kind(cx, merge_shape.abi_kind())?;
            (propagate_flags(cx.b, cv.disc, &[produced.disc]), cv.payload)
        }
        _ => emit_select_arm_value(cx, body, &body_frozen, merge_shape)?,
    };
    // TAINT = OR(arm, scrutinee). Firing = OR(arm production, scrutinee
    // delivery, consulted guard productions), as the STALE AND-fold
    // (the interp's `own_fired`).
    let base = clean_disc(cx.b, disc);
    let d = propagate_taint(cx.b, base, &[disc, scrut_disc]);
    let d = propagate_stale(cx.b, d, &[disc]);
    let scrut_stale = cx.b.ins().band_imm_u(scrut_disc, STALE);
    let d = fold_stale(cx.b, d, scrut_stale);
    let d = apply_consumed(cx.b, d, guards_stale);
    // Drop the arm's owned pattern binds; the widening above made the
    // result independently owned.
    emit_scope_drops(cx, drops_from)?;
    cx.env.truncate(mark);
    cx.b.ins().jump(merge, &[BlockArg::Value(d), BlockArg::Value(payload)]);
    Ok(())
}

/// An ordinary arm's result widened to the select's merge shape.
fn emit_select_arm_value(
    cx: &mut BodyCx,
    body: &Node,
    body_frozen: &Type,
    merge_shape: SelectMerge,
) -> Result<(ClifValue, ClifValue)> {
    let body_kind = kernel_abi::abi_kind(body_frozen);
    Ok(match merge_shape {
        SelectMerge::Scalar(rp) => {
            if kernel_abi::scalar_prim(body_frozen) != Some(rp) {
                bail!(
                    "emit_clif: select arm type {} doesn't match the \
                     scalar merge {rp:?}",
                    Brief(body_frozen)
                );
            }
            let cv = body.emit_clif(cx)?;
            (cv.disc, cv.payload)
        }
        SelectMerge::Value => {
            let cv = emit_owned_value_operand_node(cx, body)?;
            (cv.disc, cv.payload)
        }
        SelectMerge::Composite => {
            if !matches!(
                body_kind,
                Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct)
            ) {
                bail!(
                    "emit_clif: select arm type {} doesn't match the \
                     composite merge",
                    Brief(body_frozen)
                );
            }
            let cv = body.emit_clif(cx)?;
            let v = ensure_owned_composite_src(
                cx,
                node_composite_source(cx, body),
                cv.payload,
            )?;
            (cv.disc, v)
        }
        SelectMerge::String => {
            if body_kind != Some(AbiKind::String) {
                bail!(
                    "emit_clif: select arm type {} doesn't match the \
                     string merge",
                    Brief(body_frozen)
                );
            }
            let cv = body.emit_clif(cx)?;
            (cv.disc, cv.payload)
        }
    })
}

/// The bind of the whole scrutinee, read as a value of `typ`, to `id`.
fn bind_scrut(
    id: BindId,
    typ: &Type,
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<SelectArmBind> {
    Ok(match scrut {
        SelectScrut::Scalar { .. } => SelectArmBind::Scrut(id),
        // A bind under a primitive union: the scalar `typ` names, its
        // string, or the value itself.
        SelectScrut::Value { kind: ValueKind::Value | ValueKind::String, .. }
            if matches!(scrut_typ, Type::Primitive(_)) =>
        {
            let typ = kernel_abi::freeze_for_abi(typ);
            match typ.as_ref().and_then(kernel_abi::scalar_prim) {
                Some(prim) => SelectArmBind::Value { id, kind: LocalKind::Scalar(prim) },
                None => {
                    let kind = match typ.as_ref().and_then(kernel_abi::abi_kind) {
                        Some(AbiKind::String) => OwnedKind::String,
                        _ => OwnedKind::Value,
                    };
                    SelectArmBind::Value { id, kind: kind.into() }
                }
            }
        }
        // Every payload read is total (a scalar reads bits, a clone
        // defaults on a mismatch), so a bind needs no test of its own:
        // the chain took this arm.
        SelectScrut::Value { kind: ValueKind::Nullable, .. } => {
            let frozen = kernel_abi::freeze_for_abi(typ);
            match frozen.as_ref().and_then(kernel_abi::scalar_prim) {
                Some(prim) => SelectArmBind::Value { id, kind: LocalKind::Scalar(prim) },
                None => {
                    let kind = frozen.as_ref().and_then(owned_kind).ok_or_else(|| {
                        anyhow!(
                            "emit_clif: nullable scrutinee bind predicate {} \
                             not lowerable",
                            Brief(typ)
                        )
                    })?;
                    SelectArmBind::Value { id, kind: kind.into() }
                }
            }
        }
        // the whole value, cloned out as an owned local of the bind's kind
        SelectScrut::Value { .. } => {
            let frozen = kernel_abi::freeze_for_abi_normalized(typ);
            let kind = frozen.as_ref().and_then(payload_local_kind).ok_or_else(|| {
                anyhow!("emit_clif: scrutinee bind of type {} not lowerable", Brief(typ))
            })?;
            SelectArmBind::Value { id, kind }
        }
        SelectScrut::Composite { ptr, .. } => {
            SelectArmBind::Subslice { id, start: 0, back: 0, parent_ptr: ptr }
        }
    })
}

/// One structure pattern's condition against the scrutinee: the
/// per-shape half of [`emit_arm_cond`], also called by [`emit_or_chain`]
/// once per alternative with that alternative's member of the arm's
/// inferred predicate (`has_tcond` false).
fn emit_structure_cond(
    cx: &mut BodyCx,
    sp: &StructPatternNode,
    pred_typ: &Type,
    has_tcond: bool,
    scrut: SelectScrut,
    scrut_typ: &Type,
    own_typ: Option<&Type>,
    exact: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<Option<ClifValue>> {
    if let StructPatternNode::Literal { all: Some(id), value } = sp {
        if let SelectScrut::Composite { .. } = scrut {
            bail!(
                "emit_clif: a literal's capture over the composite {}",
                Brief(scrut_typ)
            )
        }
        binds.push(bind_scrut(*id, &Type::of_literal(value)?, scrut, scrut_typ)?)
    }
    let scond: Option<ClifValue> = match sp {
        // CR claude for claude: [perf/medium] An abstract pattern (`W(p)`) refuses
        // emission here and in `emit_leaf_cond_inner`, so a pure function that matches
        // or destructures an abstract value by its constructor node-walks, while the
        // same function reading `w.0` fuses. A 100,000-pass tail recursion over `select
        // w { W(0) => .., W(i) => .. }` takes 8.5 s in a debug build against 0.16 s for
        // `select w.0 { 0 => .., i => .. }`. Where the scrutinee (or leaf) is the one
        // abstract type, read the payload with the `graphix_abstract_get_*` helper that
        // `.0` uses, then emit the inner pattern over it at the pattern's `rep`. Over a
        // union, a nullable or `Any` the pattern is also a test of the value's type id
        // (`StructPatternNode::is_match`): `W(p)` beside `i64 as n`, `null` or another
        // abstract type checks and runs, so either emit that id test before the read or
        // keep refusing there; never read the payload unguarded. strict_fusion.md's
        // coverage list does not name this limit. probe:
        // design/review-2026-12-26/repro/f-lowering-abstract-pattern.gx (f-lowering-02)
        StructPatternNode::Abstract { .. } => {
            return Err(anyhow!("emit_clif: abstract patterns are not lowered"));
        }
        StructPatternNode::Or { .. } => {
            return Err(anyhow!(
                "emit_clif: nested or-pattern alternative — flatness violated \
                 (the parser folds chains flat)"
            ));
        }
        StructPatternNode::Ignore => None,
        StructPatternNode::Bind(id) => {
            binds.push(bind_scrut(*id, pred_typ, scrut, scrut_typ)?);
            None
        }
        // a string literal: the value's tag and its string
        StructPatternNode::Literal { value: Value::String(lit), .. } => match scrut {
            SelectScrut::Value { disc, payload, .. } => {
                let lit = cx.interned_str(lit)?;
                let call =
                    cx.call_helper("graphix_value_is_str", &[disc, payload, lit])?;
                Some(call[0])
            }
            _ => {
                return Err(anyhow!(
                    "emit_clif: a string literal pattern over {}",
                    Brief(scrut_typ)
                ));
            }
        },
        StructPatternNode::Literal { value: Value::Null, .. } => {
            Some(emit_null_cond(cx, scrut, scrut_typ)?)
        }
        StructPatternNode::Literal { value: v, .. } => {
            let lit_prim = kernel_abi::scalar_prim_of_value(v)
                .ok_or_else(|| anyhow!("emit_clif: non-scalar literal pattern {v:?}"))?;
            match scrut {
                SelectScrut::Scalar { value, prim, .. } if prim == lit_prim => {
                    let lit = compile_const(cx.b, v, lit_prim)?;
                    Some(compile_cmp(cx.b, CmpOp::Eq, lit_prim, value, lit))
                }
                // Over an option, a result or a primitive union: the
                // literal's tag, then its payload.
                SelectScrut::Value {
                    kind: ValueKind::Nullable | ValueKind::Value,
                    disc,
                    payload,
                } => {
                    let cd = clean_disc(cx.b, disc);
                    let td = cx.b.ins().iconst(types::I64, Typ::get(v) as i64);
                    let is_prim = cx.b.ins().icmp(IntCC::Equal, cd, td);
                    let value = cast_u64_to_prim(cx.b, payload, lit_prim);
                    let lit = compile_const(cx.b, v, lit_prim)?;
                    let eq = compile_cmp(cx.b, CmpOp::Eq, lit_prim, value, lit);
                    Some(cx.b.ins().band(is_prim, eq))
                }
                _ => {
                    return Err(anyhow!(
                        "emit_clif: literal pattern prim {lit_prim:?} \
                             doesn't match scrutinee {}",
                        Brief(scrut_typ)
                    ));
                }
            }
        }
        StructPatternNode::Variant { tag, all, binds: pbinds } => {
            if let Some(id) = all {
                binds.push(SelectArmBind::Value { id: *id, kind: LocalKind::Value });
            }
            // the tag test is false of any other value, null included
            let (disc, payload) = match scrut {
                SelectScrut::Value {
                    kind: ValueKind::Variant | ValueKind::Nullable | ValueKind::Value,
                    disc,
                    payload,
                } => (disc, payload),
                _ => {
                    return Err(anyhow!(
                        "emit_clif: variant pattern over non-variant \
                             scrutinee {}",
                        Brief(scrut_typ)
                    ));
                }
            };
            // A wildcard payload types as `Any` in an inferred predicate;
            // the scrutinee's member for the tag has the payload types.
            let scrut_frozen = kernel_abi::freeze_for_abi_normalized(scrut_typ);
            let pred = kernel_abi::freeze_for_abi(pred_typ)
                .or_else(|| scrut_frozen.clone())
                .ok_or_else(|| {
                    anyhow!(
                        "emit_clif: variant pattern predicate {} \
                                 doesn't freeze concrete",
                        Brief(pred_typ)
                    )
                })?;
            let own_frozen = match own_typ {
                Some(ot) => freeze_node_typ(cx.ctx, ot),
                None => exact.then_some(scrut_frozen).flatten(),
            };
            Some(emit_variant_cond(
                cx,
                (disc, payload),
                tag,
                pbinds,
                &pred,
                own_frozen.as_ref(),
                binds,
            )?)
        }
        p @ (StructPatternNode::Slice { kind: SliceKind::List, .. }
        | StructPatternNode::SlicePrefix { list: true, .. }) => {
            if has_tcond {
                return Err(anyhow!(
                    "emit_clif: explicit type predicate on a list pattern \
                         not lowerable"
                ));
            }
            let SelectScrut::Value { disc, payload, .. } = scrut else {
                bail!(
                    "emit_clif: list pattern over a non-value scrutinee {}",
                    Brief(scrut_typ)
                )
            };
            let whole = |id| SelectArmBind::Value { id, kind: LocalKind::Value };
            let (list_typ, typed) = list_pattern_type(cx, scrut_typ)?;
            Some(emit_list_pattern_cond(
                cx,
                p,
                (disc, payload),
                &list_typ,
                own_typ,
                exact && typed,
                whole,
                binds,
            )?)
        }
        p @ (StructPatternNode::Slice { .. }
        | StructPatternNode::SlicePrefix { .. }
        | StructPatternNode::SliceSuffix { .. }
        | StructPatternNode::Struct { .. }) => match scrut {
            SelectScrut::Composite { ptr, exact: scrut_exact, .. } => {
                if has_tcond {
                    return Err(anyhow!(
                        "emit_clif: explicit type predicate on a \
                             structural composite pattern not lowerable"
                    ));
                }
                Some(emit_composite_pattern_cond(
                    cx,
                    ptr,
                    scrut_typ,
                    own_typ,
                    p,
                    exact && scrut_exact,
                    binds,
                )?)
            }
            _ => {
                let member = match has_tcond {
                    true => None,
                    false => emit_member_cond(
                        cx, p, pred_typ, false, scrut, scrut_typ, exact, binds,
                    )?,
                };
                match member {
                    Some((test, Some(c))) => Some(cx.b.ins().band(test, c)),
                    Some((test, None)) => Some(test),
                    None => {
                        return Err(anyhow!(
                            "emit_clif: slice/tuple/struct select pattern over \
                             {} not lowerable",
                            Brief(scrut_typ)
                        ));
                    }
                }
            }
        },
    };
    Ok(scond)
}

/// `sp` over the composite member of a value scrutinee (an option or a
/// result of a composite, a union holding composites, or a composite a
/// `written` predicate tests) that the arm's predicate `pred_typ` names:
/// the test that the value is that member, and `sp`'s condition over the
/// member. A value failing the test reads as the empty array, which every
/// read of it survives, and so does a bottom's placeholder. An option's or
/// a result's composite is the one array the value may be; any other
/// member is tested by type, a `written` predicate strictly, an inferred
/// one as the node-walk's shape test reads it. A predicate with no
/// composite frozen form (`Any` where a written one's own variable stands
/// at ⊥, a wildcard in an inferred one) reads the value as
/// the one composite member of the scrutinee it may pass; a written one
/// passes it by its type alone and holds the whole of it, so its binds
/// have the member's types. `None` where the scrutinee is no such value or
/// the member no composite. The one member a structure admits is tested
/// to be it where the predicate's own test passes every value.
fn emit_member_cond(
    cx: &mut BodyCx,
    sp: &StructPatternNode,
    pred_typ: &Type,
    written: bool,
    scrut: SelectScrut,
    scrut_typ: &Type,
    exact_in: bool,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<Option<(ClifValue, Option<ClifValue>)>> {
    let (disc, payload) = match scrut {
        SelectScrut::Value {
            kind: ValueKind::Nullable | ValueKind::Value,
            disc,
            payload,
        } => (disc, payload),
        SelectScrut::Composite { disc, ptr, .. } => (disc, ptr),
        _ => return Ok(None),
    };
    let pred = freeze_node_typ(cx.ctx, pred_typ).filter(is_composite);
    let (test, member, exact) =
        match (kernel_abi::nullable_inner(scrut_typ).filter(is_composite), pred) {
            (Some(inner), pred) if !written || pred.as_ref() == Some(&inner) => {
                let cd = clean_disc(cx.b, disc);
                (
                    cx.b.ins().icmp_imm_s(IntCC::Equal, cd, value_disc::ARRAY),
                    inner,
                    exact_in,
                )
            }
            (_, pred) if written => {
                let exact = pred.is_some() || exact_in;
                let any_structure = StructPatternNode::Ignore;
                let held = holds_what_it_meets(cx.ctx.type_env, pred_typ, scrut_typ);
                let member = pred.or_else(|| {
                    held.then(|| {
                        composite_member(cx, &any_structure, Some(pred_typ), scrut_typ)
                    })
                    .flatten()
                });
                let Some(member) = member else { return Ok(None) };
                let test_typ = written_test_type(cx, pred_typ, scrut_typ, Some(held));
                let typ = cx.interned_type(&test_typ)?;
                let call = cx.call_helper("graphix_value_is_a", &[typ, disc, payload])?;
                (cx.b.ins().icmp_imm_s(IntCC::NotEqual, call[0], 0), member, exact)
            }
            (_, pred) => {
                let (pred, unique) = match pred {
                    Some(pred) => (pred, false),
                    None => match composite_member(cx, sp, Some(pred_typ), scrut_typ) {
                        Some(member) => (member, true),
                        None => return Ok(None),
                    },
                };
                let (test, mut exact) =
                    emit_inferred_guard_cond(cx, pred_typ, scrut, scrut_typ)?;
                let test = match test {
                    Some(test) => test,
                    // a test every value passes tells this member's values
                    // from no other's
                    None if (unique || !exact_in)
                        && !matches!(scrut, SelectScrut::Composite { .. }) =>
                    {
                        let env = cx.ctx.type_env;
                        let test_typ = if exact_in
                            && let Some(shallow) =
                                pred.shallow_discriminant(env, scrut_typ)
                        {
                            exact = holds_what_it_meets(env, &pred, scrut_typ);
                            Cow::Owned(shallow)
                        } else {
                            exact = true;
                            Cow::Borrowed(&pred)
                        };
                        let t = cx.interned_type(&test_typ)?;
                        let args = [disc, payload, t];
                        let call =
                            cx.call_helper("graphix_inferred_type_matches", &args)?;
                        cx.b.ins().icmp_imm_s(IntCC::NotEqual, call[0], 0)
                    }
                    None => is_untainted(cx.b, disc),
                };
                (test, pred, exact_in && (exact || unique))
            }
        };
    let own_member = (!exact)
        .then(|| {
            if is_composite(scrut_typ) {
                Some(scrut_typ.clone())
            } else {
                composite_member(cx, sp, Some(pred_typ), scrut_typ)
            }
        })
        .flatten();
    let empty = cx.call_helper("graphix_valarray_empty_borrowed", &[])?[0];
    let ptr = cx.b.ins().select(test, payload, empty);
    let member_scrut = SelectScrut::Composite { disc, ptr, exact };
    let c = emit_structure_cond(
        cx,
        sp,
        pred_typ,
        false,
        member_scrut,
        &member,
        own_member.as_ref(),
        exact,
        binds,
    )?;
    Ok(Some((test, c)))
}

/// If `scrut` holds no other member whose runtime representation can
/// match `graphix_variant_tag_eq(tag, arity)` and has exactly one
/// variant case of `(tag, arity)`, return that case's payload types.
fn unique_variant_payloads<'a>(
    scrut: &'a Type,
    tag: &ArcStr,
    arity: usize,
) -> Option<&'a [Type]> {
    if arity == 0 {
        return None;
    }
    let members = match scrut {
        Type::Set(members) => &members[..],
        t => std::slice::from_ref(t),
    };
    let mut found: Option<&'a [Type]> = None;
    for m in members {
        match m {
            Type::Variant(t, e, _) => {
                if t == tag && e.len() == arity {
                    if found.is_some() {
                        return None;
                    }
                    found = Some(&e[..]);
                }
            }
            Type::Primitive(flags) if !flags.contains(Typ::Array) => (),
            Type::Bottom
            | Type::Fn(_)
            | Type::Error(_)
            | Type::ByRef(..)
            | Type::Map(_)
            | Type::Abstract { .. } => (),
            Type::Any
            | Type::Primitive(_)
            | Type::Ref(_)
            | Type::Set(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Settled(_)
            | Type::Local(_)
            | Type::TVar(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::App(..)
            | Type::Hole
            | Type::Bound(_) => return None,
        }
    }
    found
}

/// A variant pattern's condition over the value whose words are `v`
/// (the scrutinee, or a borrowed leaf or payload): its tag and arity,
/// then each payload's own pattern against its member of `pred`, the
/// frozen predicate. A member of `pred` that is no variant (a null)
/// fails the tag test. When `scrut` has a single case of this tag and
/// arity and its payload type matches `pred`'s, the payload leaf is
/// emitted with `exact = true`.
fn emit_variant_cond(
    cx: &mut BodyCx,
    v: (ClifValue, ClifValue),
    tag: &ArcStr,
    pbinds: &[StructPatternNode],
    pred: &Type,
    scrut: Option<&Type>,
    binds: &mut SmallVec<[SelectArmBind; 8]>,
) -> Result<ClifValue> {
    // each payload is read at its one type: the predicate's cases of this
    // tag and arity must agree on it
    let members = match pred {
        Type::Set(members) => &members[..],
        pred => std::slice::from_ref(pred),
    };
    let mut cases = members
        .iter()
        .filter_map(kernel_abi::variant_case)
        .filter(|(t, e)| t == tag && e.len() == pbinds.len())
        .map(|(_, e)| e);
    let elts = cases.next().ok_or_else(|| {
        anyhow!(
            "emit_clif: variant pattern `{tag}` doesn't match its predicate {}",
            Brief(pred)
        )
    })?;
    if cases.any(|e| e != elts) {
        bail!(
            "emit_clif: variant pattern `{tag}` over cases of {} whose payloads differ",
            Brief(pred)
        )
    }
    let tag_ptr = cx.interned_str(tag)?;
    // The helper checks arity as well as tag: same-tag arms at different
    // arities are distinct cases.
    let arity = cx.b.ins().iconst(types::I64, pbinds.len() as i64);
    let call = cx.call_helper("graphix_variant_tag_eq", &[v.0, v.1, tag_ptr, arity])?;
    let mut cond = call[0];
    let scrut_elts = scrut.and_then(|s| unique_variant_payloads(s, tag, pbinds.len()));
    for (idx, (sub, elt)) in pbinds.iter().zip(elts.iter()).enumerate() {
        let scrut_elt = scrut_elts.map(|se| &se[idx]);
        let exact = scrut_elt.is_some_and(|se| *se == *elt);
        if let Some(c) = emit_leaf_cond(
            cx,
            LeafAt::Payload { v, idx },
            sub,
            elt,
            scrut_elt,
            exact,
            binds,
        )? {
            cond = cx.b.ins().band(cond, c);
        }
    }
    Ok(cond)
}

/// The name every pattern bind installs under; binds resolve by
/// BindId, so the name is never looked up.
const PAT_BIND_NAME: ArcStr = arcstr::literal!("__pat");

/// A drop-safe tainted placeholder pair for a local of `kind` whose
/// STALE bits are `stale`: the or-chain's no-match binds.
fn placeholder_for_kind(
    cx: &mut BodyCx,
    kind: LocalKind,
    stale: ClifValue,
) -> Result<(ClifValue, ClifValue)> {
    let abi = match kind {
        LocalKind::Scalar(p) => AbiKind::Scalar(p),
        LocalKind::String => AbiKind::String,
        LocalKind::Composite => AbiKind::Array,
        LocalKind::Value => AbiKind::Value,
    };
    let cv = emit_bottom_of_kind(cx, abi)?;
    Ok((cx.b.ins().bor(cv.disc, stale), cv.payload))
}

/// Where an or-chain goes when no alternative matches.
#[derive(Clone, Copy)]
enum NoMatch {
    /// The caller's fail block, with no binds.
    Fail(Block),
    /// The done block, binding tainted placeholders whose STALE bits are
    /// these: STALE for an arm that was not delivered (a delivery that
    /// never happened is not an event), the scrutinee's for a leaf, which
    /// misses only over a bottom scrutinee.
    Placeholders(ClifValue),
}

/// An or-pattern alternative's structure condition (`None`: it takes
/// every value) and its bind specs.
type AltMatch = (Option<ClifValue>, SmallVec<[SelectArmBind; 8]>);

/// What an or-arm's alternatives test against: each its own member of the
/// arm's inferred Set, or under a written test the members of the written
/// type it may pass, with the written test, which every alternative's
/// condition holds; a non-Set predicate applies whole.
struct OrArm {
    alt_types: Option<Arc<[Type]>>,
    test: Option<ClifValue>,
}

/// The [`OrArm`] of the or-pattern arm `pat`, whose alternatives are
/// `alts`: each tests against the members of the arm's predicate its
/// structure may admit. Its written test, if any, is emitted here.
fn or_arm(
    cx: &mut BodyCx,
    pat: &PatternNode,
    alts: &[StructPatternNode],
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<OrArm> {
    let pred = &pat.type_predicate;
    let env = cx.ctx.type_env;
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    union_members(env, pred, &mut members)?;
    let alt_types = alts
        .iter()
        .map(|a| {
            let held: SmallVec<[Type; 4]> =
                members.iter().filter(|m| a.may_admit(env, m)).cloned().collect();
            match &held[..] {
                [] => pred.clone(),
                [m] => m.clone(),
                _ => Type::Set(TypSlice::from_iter(held)),
            }
        })
        .collect();
    let test = match pat.explicit_type_predicate {
        true => emit_type_test(cx, pat, scrut, scrut_typ)?,
        false => None,
    };
    Ok(OrArm { alt_types: Some(alt_types), test })
}

/// Alternative `k`'s [`AltMatch`]: it tests against its type in `arm`,
/// with `arm`'s written test. `None` where no value of the scrutinee
/// passes that type or the alternative: its pattern need not fit the
/// scrutinee's layout, as a whole arm's need not in [`emit_select_arms`].
fn emit_alt_match(
    cx: &mut BodyCx,
    alts: &[StructPatternNode],
    k: usize,
    arm: &OrArm,
    pred_typ: &Type,
    scrut: SelectScrut,
    scrut_typ: &Type,
) -> Result<Option<AltMatch>> {
    let at = arm.alt_types.as_deref().map_or(pred_typ, |ts| &ts[k]);
    let env = cx.ctx.type_env;
    if !resolve_node_typ(cx.ctx, at).could_pass(env, scrut_typ).unwrap_or(true)
        || !alts[k].may_admit(env, scrut_typ)
    {
        return Ok(None);
    }
    let mut binds: SmallVec<[SelectArmBind; 8]> = SmallVec::new();
    let exact = match scrut {
        SelectScrut::Composite { exact, .. } => exact,
        _ => true,
    };
    let typed = arm.test.is_some();
    if !typed
        && matches!(scrut, SelectScrut::Composite { .. })
        && !pred_test_is_trivial(cx, at, scrut_typ)
        && let Some((test, c)) = emit_member_cond(
            cx, &alts[k], at, false, scrut, scrut_typ, exact, &mut binds,
        )?
    {
        let c = match c {
            Some(c) => Some(cx.b.ins().band(test, c)),
            None => Some(test),
        };
        return Ok(Some((c, binds)));
    }
    let c = emit_structure_cond(
        cx, &alts[k], at, typed, scrut, scrut_typ, None, exact, &mut binds,
    )?;
    let c = match (arm.test, c) {
        (Some(t), Some(c)) => Some(cx.b.ins().band(t, c)),
        (t, c) => t.or(c),
    };
    Ok(Some((c, binds)))
}

/// Whether any alternative matched; `None` when one takes every value.
/// A `None` alternative is one no value passes.
fn or_of_alts<'m>(
    cx: &mut BodyCx,
    m: impl IntoIterator<Item = Option<&'m AltMatch>>,
) -> Option<ClifValue> {
    let mut any: Option<ClifValue> = None;
    for (c, _) in m.into_iter().flatten() {
        let c = (*c)?;
        any = Some(match any {
            None => c,
            Some(a) => cx.b.ins().bor(a, c),
        });
    }
    Some(any.unwrap_or_else(|| cx.b.ins().iconst(types::I8, 0)))
}

/// Emit an or-pattern's alternative chain over the `n` alternatives
/// `alt` yields (each emitted where the chain reaches it, or handed over
/// from a block dominating this one; `None` for one no value passes,
/// which the chain skips): alternatives test left to right;
/// the first match installs its binds and jumps to one `done` block whose
/// params bind the locals once under the shared BindIds, each at its
/// alternatives' common kind, or as a Value where they differ (a shared
/// name's type is the union of theirs). Where `mask` is false the binds
/// read as bottom too (where the pattern condition or, below an unguarded
/// arm, the narrowed test fails). Returns the
/// matched i8 with the builder in `done` and the binds installed; the
/// caller's env mark, taken before this, scopes the arm-exit drops over
/// them.
fn emit_or_chain(
    cx: &mut BodyCx,
    n: usize,
    alt: &mut dyn FnMut(&mut BodyCx, usize) -> Result<Option<AltMatch>>,
    scrut: SelectScrut,
    nomatch: NoMatch,
    mask: Option<ClifValue>,
) -> Result<ClifValue> {
    let tests: SmallVec<[Block; 4]> = (0..n).map(|_| cx.b.create_block()).collect();
    // the last alternative fails to `nomatch`, else to a block of its own
    // that hands the done block placeholders
    let last_fail = match nomatch {
        NoMatch::Fail(b) => b,
        NoMatch::Placeholders(_) => cx.b.create_block(),
    };
    cx.b.ins().jump(tests[0], &[]);
    // each matched alternative hands its binds, at its own kinds, to a
    // block of its own, which joins them to the done block's layout
    let mut matched: SmallVec<[(Block, SmallVec<[(BindId, LocalKind); 8]>); 4]> =
        SmallVec::new();
    for k in 0..n {
        cx.b.switch_to_block(tests[k]);
        cx.b.seal_block(tests[k]);
        let fail_to = if k + 1 < n { tests[k + 1] } else { last_fail };
        let Some((scond, binds)) = alt(cx, k)? else {
            cx.b.ins().jump(fail_to, &[]);
            continue;
        };
        let mk = cx.b.create_block();
        match scond {
            Some(c) => {
                cx.b.ins().brif(c, mk, &[], fail_to, &[]);
            }
            // An irrefutable alternative (last position only) takes unconditionally.
            None => {
                cx.b.ins().jump(mk, &[]);
            }
        }
        cx.b.switch_to_block(mk);
        cx.b.seal_block(mk);
        let amark = cx.env.mark();
        install_arm_binds(cx, &binds, scrut, None)?;
        let mut ids: SmallVec<[BindId; 8]> = SmallVec::new();
        for b in binds.iter() {
            b.ids(&mut |id| ids.push(id));
        }
        ids.sort_by_key(|id| id.inner());
        if let Some((_, first)) = matched.first()
            && (ids.len() != first.len()
                || ids.iter().zip(first.iter()).any(|(a, (b, _))| a != b))
        {
            return Err(anyhow!(
                "emit_clif: or-pattern alternatives bind different id sets"
            ));
        }
        let joined = cx.b.create_block();
        let mut kinds: SmallVec<[(BindId, LocalKind); 8]> = SmallVec::new();
        let mut args: SmallVec<[BlockArg; 16]> = SmallVec::new();
        for id in ids.iter() {
            let l = cx.env.lookup_id(*id).ok_or_else(|| {
                anyhow!("emit_clif: or-chain bind not in env after install")
            })?;
            kinds.push((*id, l.kind));
            cx.b.append_block_param(joined, types::I64);
            cx.b.append_block_param(joined, local_payload_ty(l.kind));
            let (dv, pv) = (cx.b.use_var(l.words.disc), cx.b.use_var(l.words.payload));
            args.push(dv.into());
            args.push(pv.into());
        }
        // Ownership is forwarded to the done block's binds; no drops.
        cx.env.truncate(amark);
        cx.b.ins().jump(joined, &args);
        matched.push((joined, kinds));
    }
    let Some((_, first)) = matched.first() else {
        bail!("emit_clif: empty or-pattern chain")
    };
    let layout: SmallVec<[(BindId, LocalKind); 8]> = first
        .iter()
        .enumerate()
        .map(|(i, (id, kind))| {
            let same = matched.iter().all(|(_, ks)| ks[i].1 == *kind);
            (*id, if same { *kind } else { LocalKind::Value })
        })
        .collect();
    let done = cx.b.create_block();
    cx.b.append_block_param(done, types::I8);
    for (_, kind) in layout.iter() {
        cx.b.append_block_param(done, types::I64);
        cx.b.append_block_param(done, local_payload_ty(*kind));
    }
    for (joined, kinds) in matched.iter() {
        cx.b.switch_to_block(*joined);
        cx.b.seal_block(*joined);
        let params: SmallVec<[ClifValue; 16]> =
            cx.b.block_params(*joined).iter().copied().collect();
        let one = cx.b.ins().iconst(types::I8, 1);
        let mut args: SmallVec<[BlockArg; 20]> = SmallVec::new();
        args.push(one.into());
        for (i, ((_, from), (_, to))) in kinds.iter().zip(layout.iter()).enumerate() {
            let (disc, payload) = (params[2 * i], params[2 * i + 1]);
            // a composite's and a string's words already are a Value's
            let payload = match (*from, *to) {
                (LocalKind::Scalar(p), LocalKind::Value) => {
                    scalar_to_payload_i64(cx.b, p, payload)
                }
                _ => payload,
            };
            args.push(disc.into());
            args.push(payload.into());
        }
        cx.b.ins().jump(done, &args);
    }
    if let NoMatch::Placeholders(stale) = nomatch {
        let ph = last_fail;
        cx.b.switch_to_block(ph);
        cx.b.seal_block(ph);
        let zero = cx.b.ins().iconst(types::I8, 0);
        let mut args: SmallVec<[BlockArg; 20]> = SmallVec::new();
        args.push(zero.into());
        for (_, kind) in layout.iter() {
            let (d, pv) = placeholder_for_kind(cx, *kind, stale)?;
            args.push(d.into());
            args.push(pv.into());
        }
        cx.b.ins().jump(done, &args);
    }
    cx.b.switch_to_block(done);
    cx.b.seal_block(done);
    let params: SmallVec<[ClifValue; 20]> =
        cx.b.block_params(done).iter().copied().collect();
    let matched = params[0];
    for (i, (id, kind)) in layout.iter().enumerate() {
        let disc = mask_unmatched(cx, params[1 + 2 * i], mask);
        bind_local(cx, PAT_BIND_NAME, disc, params[2 + 2 * i], *kind, Some(*id));
    }
    Ok(matched)
}
