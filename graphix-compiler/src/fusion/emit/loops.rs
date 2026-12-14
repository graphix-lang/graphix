//! The fused loops of the collection intrinsics (`node/collection.rs`):
//! each traversal's gate and its loop over the scaffold.

use super::{
    self as emit, BodyCx, CompiledExpr, CompositeSource,
    abi::{LocalKind, MOVED, STALE, TAINT, local_payload_ty},
    body::{emit_into_slot, node_fits_slot},
    lower::{Channel, freeze_node_typ},
    scaffold::{self, Parts},
    scalar::{payload_i64_to_scalar, scalar_to_payload_i64},
};
use crate::{
    BindId, Node, NodeView, Refs,
    expr::Expr,
    fusion::{
        self,
        kernel_abi::{self, AbiKind, PrimType},
    },
    node::{collection::Flavor, lambda::GXLambda, pattern::StructPatternNode},
    typ::{FnArgKind, Type},
};
use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use cranelift_codegen::ir::{
    BlockArg, InstBuilder, MemFlagsData, Value as ClifValue, condcodes::IntCC, types,
};
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;

#[derive(Debug)]
pub(crate) struct CallbackParam<'p> {
    name: ArcStr,
    id: Option<BindId>,
    binds: Vec<(BindId, usize)>,
    /// A destructure past a flat tuple, bound as a `let` binds it.
    pattern: Option<&'p StructPatternNode>,
}

impl CallbackParam<'_> {
    /// A parameter whose value the loop binds under `id`, which a
    /// collection prototype's argument reads.
    pub(crate) fn bound(name: ArcStr, id: BindId) -> Self {
        Self { name, id: Some(id), binds: Vec::new(), pattern: None }
    }

    /// The loop's element bind for this parameter.
    fn elem<'a>(
        &'a self,
        typ: &'a Type,
        leaves: &'a [scaffold::Leaf],
    ) -> scaffold::HofElem<'a> {
        scaffold::HofElem {
            name: &self.name,
            id: self.id,
            typ,
            leaves,
            pattern: self.pattern,
        }
    }
}

/// What a loop's callback takes of its collection: one parameter for an
/// element, two for a map's key and value, and their types.
#[derive(Clone, Copy)]
pub(crate) struct Elements<'a> {
    pub(crate) params: &'a [CallbackParam<'a>],
    pub(crate) types: &'a [Type],
}

/// Each element's frozen type and destructure leaves.
type Bindable = SmallVec<[(Type, scaffold::Leaves); 2]>;

impl<'a> Elements<'a> {
    /// `None` where an element has no kernel shape.
    fn bindable(&self) -> Option<Bindable> {
        let each = self.types.iter().zip(self.params);
        each.map(|(typ, param)| bindable_array_element(typ, &param.binds)).collect()
    }

    /// The loop's binds for the elements.
    fn elems<'b>(
        &'b self,
        bindable: &'b Bindable,
    ) -> SmallVec<[scaffold::HofElem<'b>; 2]> {
        let each = self.params.iter().zip(bindable.iter());
        each.map(|(param, (typ, leaves))| param.elem(typ, leaves)).collect()
    }
}

/// The callback's `n` positional parameters from `first`
/// ([`callback_param`]).
pub(crate) fn callback_params<'c>(
    callback: &'c GXLambda,
    first: usize,
    n: usize,
    spec: &Expr,
) -> Result<Option<SmallVec<[CallbackParam<'c>; 2]>>> {
    (first..first + n)
        .map(|i| callback_param(callback, i, literal!("__elem"), spec))
        .collect::<Result<Option<_>>>()
}

/// The callback's `index`-th positional parameter. A callback with
/// labeled parameters, which the collection interprets, is a blocker
/// naming the first.
pub(crate) fn callback_param<'c>(
    callback: &'c GXLambda,
    index: usize,
    fallback: ArcStr,
    spec: &Expr,
) -> Result<Option<CallbackParam<'c>>> {
    if let Some(FnArgKind::Labeled { name, .. }) =
        callback.typ().args.first().map(|a| &a.kind)
    {
        return Err(fusion::blocker(
            spec,
            format_compact!(
                "a collection callback with a labeled parameter (`#{name}`) has no fused loop"
            ),
        ));
    }
    let Some(arg) = callback.args().get(index) else { return Ok(None) };
    let mut names = false;
    arg.ids(&mut |_| names = true);
    Ok(match arg.tuple_leaves() {
        Some(binds) => {
            Some(CallbackParam { name: fallback, id: None, binds, pattern: None })
        }
        None if names && arg.single_bind_id().is_none() => Some(CallbackParam {
            name: fallback,
            id: None,
            binds: Vec::new(),
            pattern: Some(arg),
        }),
        None => match &callback.typ().args.get(index).map(|a| &a.kind) {
            Some(FnArgKind::Positional { name: Some(name) }) => Some(CallbackParam {
                name: name.clone(),
                id: arg.single_bind_id(),
                binds: Vec::new(),
                pattern: None,
            }),
            _ => None,
        },
    })
}

fn bindable_array_element(
    typ: &Type,
    binds: &[(BindId, usize)],
) -> Option<(Type, scaffold::Leaves)> {
    let typ = kernel_abi::freeze_for_abi_normalized(typ)?;
    let leaves = scaffold::elem_leaves(&typ, binds)?;
    match kernel_abi::abi_kind(&typ) {
        Some(
            AbiKind::Scalar(_)
            | AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::String
            | AbiKind::Variant
            | AbiKind::Nullable
            | AbiKind::Value
            | AbiKind::Null,
        ) => Some((typ, leaves)),
        _ => None,
    }
}

/// Whether a loop's elements are ⊥: a slot produces nothing to keep.
fn is_unit(typ: &Type) -> bool {
    matches!(kernel_abi::abi_kind(typ), Some(AbiKind::Unit))
}

/// What a filter_map callback's frozen result keeps: the `v` of its one
/// `Keep(v)` member; `None` where it has none or several.
fn kept_element(t: &Type) -> Option<Type> {
    t.with_deref(|t| match t? {
        Type::Variant(tag, args, _) if &**tag == "Keep" => match &**args {
            [v] => Some(v.clone()),
            _ => None,
        },
        Type::Set(ms) => {
            let mut kept = ms.iter().filter_map(kept_element);
            match (kept.next(), kept.next()) {
                (Some(v), None) => Some(v),
                _ => None,
            }
        }
        _ => None,
    })
}

/// A loop's raw evaluated source before constructing a walked cursor, so a
/// cache hit can drop it without allocating a walker.
#[derive(Clone, Copy)]
enum RawSource {
    Array { cv: CompiledExpr, ownership: CompositeSource },
    Value(CompiledExpr),
}

impl RawSource {
    fn eval(flavor: Flavor, cx: &mut BodyCx, source: &Node) -> Result<Self> {
        match flavor {
            Flavor::Array => {
                let array = emit_into_slot(cx, source, LocalKind::Composite)?;
                Ok(Self::Array { cv: array.cv, ownership: array.source })
            }
            Flavor::List | Flavor::CMap => {
                Ok(Self::Value(emit::emit_owned_value_operand_node(cx, source)?))
            }
        }
    }

    fn disc(&self) -> ClifValue {
        match self {
            Self::Array { cv, .. } | Self::Value(cv) => cv.disc,
        }
    }

    fn drop_unused(&self, cx: &mut BodyCx) -> Result<()> {
        match *self {
            Self::Array { cv, ownership: CompositeSource::Owned } => {
                cx.call_helper("graphix_valarray_drop", &[cv.payload])?;
            }
            Self::Array { ownership: CompositeSource::Borrowed, .. } => (),
            Self::Value(cv) => {
                cx.call_helper("graphix_value_drop", &[cv.disc, cv.payload])?;
            }
        }
        Ok(())
    }

    fn into_array_src(
        self,
        flavor: Flavor,
        cx: &mut BodyCx,
    ) -> Result<scaffold::ArraySrc> {
        match (self, flavor) {
            (Self::Array { cv, ownership }, Flavor::Array) => Ok(scaffold::ArraySrc {
                ptr: cv.payload,
                disc: cv.disc,
                ownership,
                parts: Parts::Array,
            }),
            (Self::Value(value), Flavor::List) => {
                let ptr =
                    cx.call_helper("graphix_walk", &[value.disc, value.payload])?[0];
                Ok(scaffold::ArraySrc {
                    ptr,
                    disc: value.disc,
                    ownership: CompositeSource::Owned,
                    parts: Parts::Walked,
                })
            }
            (Self::Value(value), Flavor::CMap) => {
                let ptr =
                    cx.call_helper("graphix_walk", &[value.disc, value.payload])?[0];
                Ok(scaffold::ArraySrc {
                    ptr,
                    disc: value.disc,
                    ownership: CompositeSource::Owned,
                    parts: Parts::Keyed,
                })
            }
            _ => unreachable!("RawSource matches its Flavor"),
        }
    }

    fn into_fold_src(
        self,
        flavor: Flavor,
        stateless: bool,
        cx: &mut BodyCx,
    ) -> Result<scaffold::FoldSrc> {
        match (self, flavor) {
            (Self::Value(value), Flavor::List) if stateless => {
                let ptr = cx
                    .call_helper("graphix_list_cells", &[value.disc, value.payload])?[0];
                Ok(scaffold::FoldSrc::Cells(scaffold::ArraySrc {
                    ptr,
                    disc: value.disc,
                    ownership: CompositeSource::Owned,
                    parts: Parts::Array,
                }))
            }
            (raw, flavor) => {
                Ok(scaffold::FoldSrc::Slots(raw.into_array_src(flavor, cx)?))
            }
        }
    }
}

/// The exit boundary for collection-returning loops: consume the
/// loop's finalize'd ValArray and rebuild the collection Value
/// (`graphix_valarray_into_list` / `graphix_valarray_into_cmap`).
fn convert_collection_result(
    cx: &mut BodyCx,
    ptr: ClifValue,
    helper: &'static str,
) -> Result<CompiledExpr> {
    let rs = cx.call_helper(helper, &[ptr])?;
    let (disc, payload) = (rs[0], rs[1]);
    Ok(CompiledExpr::new(disc, payload))
}

impl Flavor {
    fn result_kind(self) -> LocalKind {
        match self {
            Self::Array => LocalKind::Composite,
            Self::List | Self::CMap => LocalKind::Value,
        }
    }

    // XCR gemini for gemini: [bug/high] `Flavor::CMap` in `Flavor::emit_elements` and
    // `Flavor::emit_result` invokes `graphix_valarray_into_cmap_entries` and
    // `graphix_valarray_into_cmap` unconditionally without checking whether the source
    // or `SlotFlags` accumulated `TAINT`, whereas the node-walk (`MapQ::finish`) skips
    // `pairs_to_map` and `entries_to_map` whenever any slot is bottom. On a tainted map
    // HOF (`map::map_kv`, `map::filter_map_kv`, `map::filter`, `map::flat_map`), the
    // JIT finalizes partial and bottom-placeholder buffers, executing user `Ord::cmp`
    // hooks on untainted keys (hanging indefinitely or exhausting the activation budget
    // where the interpreter finishes cleanly) and logging spurious malformed-pair and
    // unorderable-key `FAILURE_TARGET` errors. Gate `Flavor::CMap` finalization on the
    // loop's combined source and slot taint, dropping the finalized `ValArray` via
    // `graphix_valarray_drop` and returning a tainted `Value::Null` placeholder when
    // tainted. probe: design/review-2026-12-12/repro/f-helpers-cmap-hof-tainted.gx
    // (f-helpers-02)
    // 2026-12-13 gemini: Flavor::CMap emit_elements/emit_result guard
    // graphix_valarray_into_cmap* with emit_unless_tainted and drop ValArray on taint;
    // pin lang::cr_w2d::f_helpers_02_cmap_hof_tainted_skips_ord
    /// The exit boundary of a loop that gathers the collection's own
    /// elements, a filter's kept ones or a flat_map's results': its
    /// finalized ValArray of them (a map's as keys and values,
    /// alternating, a later entry of a key replacing an earlier) as this
    /// flavor's collection Value.
    fn emit_elements(
        self,
        cx: &mut BodyCx,
        ptr: ClifValue,
        taint_discs: &[ClifValue],
    ) -> Result<CompiledExpr> {
        match self {
            Self::CMap => {
                let (disc, payload) = emit::nodes::emit_unless_tainted(
                    cx,
                    taint_discs,
                    |cx| {
                        cx.call_helper("graphix_valarray_drop", &[ptr])?;
                        Ok(())
                    },
                    |cx| {
                        let rs =
                            cx.call_helper("graphix_valarray_into_cmap_entries", &[ptr])?;
                        Ok((rs[0], rs[1]))
                    },
                )?;
                Ok(CompiledExpr::new(disc, payload))
            }
            Self::Array | Self::List => {
                self.emit_result(cx, ptr, &Type::Bottom, taint_discs)
            }
        }
    }

    /// The exit boundary for collection-returning loops: the loop's
    /// finalized ValArray as this flavor's collection Value, a map's from
    /// the pairs its callback answered.
    fn emit_result(
        self,
        cx: &mut BodyCx,
        ptr: ClifValue,
        elem: &Type,
        taint_discs: &[ClifValue],
    ) -> Result<CompiledExpr> {
        match self {
            Self::Array => Ok(emit::array_result(cx, ptr)),
            Self::List => {
                convert_collection_result(cx, ptr, "graphix_valarray_into_list")
            }
            Self::CMap => {
                let check = elem.with_deref(|t| match t {
                    Some(Type::Tuple(ts)) if ts.len() == 2 => {
                        ts[0].orders_refs(cx.ctx.type_env)
                    }
                    _ => true,
                });
                let (disc, payload) = emit::nodes::emit_unless_tainted(
                    cx,
                    taint_discs,
                    |cx| {
                        cx.call_helper("graphix_valarray_drop", &[ptr])?;
                        Ok(())
                    },
                    |cx| {
                        let check = cx.b.ins().iconst(types::I64, check as i64);
                        let rs =
                            cx.call_helper("graphix_valarray_into_cmap", &[ptr, check])?;
                        Ok((rs[0], rs[1]))
                    },
                )?;
                Ok(CompiledExpr::new(disc, payload))
            }
        }
    }
}

/// Whether emitting `node` can reach a self-recursive call or a callee
/// rooting an activation tree (whose reach stamp must run every invocation).
fn node_roots_trees(cx: &BodyCx, node: &Node) -> bool {
    let mut roots = false;
    fusion::for_each_emitted_node(node, &mut |n| {
        if roots {
            return;
        }
        if let NodeView::CallSite(cs) = n.view() {
            if cx.own_call(cs).is_some() {
                roots = true;
            } else if let Some(info) = cx.called_kernel(cs) {
                if std::ptr::eq(&*info.kernel, cx.ctx.kernel) {
                    roots = true;
                } else if let Some(l) =
                    cx.callee_site_layout(kernel_abi::kernel_key(&info.kernel))
                    && (!l.self_blocks.is_empty()
                        || l.anchors.iter().any(kernel_abi::SiteAnchor::roots_trees))
                {
                    roots = true;
                }
            }
        }
    });
    roots
}

fn merge_region_slots(acc: &mut Option<SmallVec<[u32; 8]>>, slots: Option<&[u32]>) {
    let Some(dst) = acc.as_mut() else { return };
    let Some(src) = slots else {
        *acc = None;
        return;
    };
    for &s in src {
        if !dst.contains(&s) {
            if dst.len() >= fusion::lowering::MAX_SHARED_REGION_CAPS {
                *acc = None;
                return;
            }
            dst.push(s);
        }
    }
}

fn collect_external_reads(
    cx: &BodyCx,
    node: &Node,
    out: &mut IntSet<BindId>,
    region_slots: &mut Option<SmallVec<[u32; 8]>>,
) {
    let mut refs = Refs::default();
    node.refs(&mut refs);
    refs.with_external_refs(|id| {
        out.insert(id);
    });
    fusion::for_each_emitted_node(node, &mut |n| {
        if let NodeView::CallSite(cs) = n.view()
            && let Some(callee) = cx.called_kernel(cs)
        {
            out.extend(callee.captures.iter().map(|c| c.bind_id));
            merge_region_slots(region_slots, callee.transitive_region_slots.as_deref());
        }
    });
}

/// All in-scope bindings and indirect region-input slots whose firing, move,
/// or bottom transition invalidates a loop's cached result (the body's
/// external reads, `init`'s if a fold, callee region captures, and any
/// unpacked tuple fields standing for them). Returns `None` for the region
/// slot list if a callee chain exceeds `MAX_SHARED_REGION_CAPS`.
fn watched_reads(
    cx: &BodyCx,
    body: &Node,
    facts: &scaffold::LoopBody,
    init: Option<&Node>,
) -> (LPooled<IntSet<BindId>>, Option<SmallVec<[u32; 8]>>) {
    let mut watched: LPooled<IntSet<BindId>> = LPooled::take();
    let mut raw_slots: Option<SmallVec<[u32; 8]>> = Some(SmallVec::new());
    watched.extend(facts.reads.iter().copied());
    fusion::for_each_emitted_node(body, &mut |n| {
        if let NodeView::CallSite(cs) = n.view()
            && let Some(callee) = cx.called_kernel(cs)
        {
            merge_region_slots(&mut raw_slots, callee.transitive_region_slots.as_deref());
        }
    });
    if let Some(init) = init {
        collect_external_reads(cx, init, &mut watched, &mut raw_slots);
    }
    let extra_slots = raw_slots.map(|slots| {
        let mut extra: SmallVec<[u32; 8]> = SmallVec::new();
        for slot_idx in slots {
            if let Some(rc) =
                cx.ctx.region_captures.iter().find(|rc| rc.slot_idx == slot_idx)
            {
                watched.insert(rc.bind_id);
            } else {
                extra.push(slot_idx);
            }
        }
        extra
    });
    for (tuple_id, fields, _) in &cx.env.unpacked {
        if watched.contains(tuple_id) {
            watched.extend(fields.iter().copied());
        }
    }
    (watched, extra_slots)
}

/// Whether this loop can skip recomputing when its source and captures stand
/// quiet. Skips loops inside tail loops, loops whose body or init roots an
/// activation tree, loops watching more than `MAX_SHARED_REGION_CAPS` indirect
/// region inputs, and parent-level loops in 0/1-input regions where the
/// kernel's own feeder gate already skips the whole invocation.
fn can_cache_loop(
    cx: &BodyCx,
    source: &Node,
    body: &Node,
    init: Option<&Node>,
    watched: &IntSet<BindId>,
    extra_region_slots: Option<&[u32]>,
) -> bool {
    let Some(extra_slots) = extra_region_slots else {
        return false;
    };
    if cx.ctx.kernel.has_tail_loop
        || node_roots_trees(cx, body)
        || init.is_some_and(|n| node_roots_trees(cx, n))
    {
        return false;
    }
    if cx.ctx.claims == Channel::State {
        let params = &cx.ctx.kernel.params;
        if params.is_empty() {
            return false;
        }
        if params.len() == 1
            && let Some(pid) = params[0].bind_id
        {
            if watched.contains(&pid) || extra_slots.contains(&0) {
                return false;
            }
            let mut src_reads: LPooled<IntSet<BindId>> = LPooled::take();
            let mut src_slots: Option<SmallVec<[u32; 8]>> = Some(SmallVec::new());
            collect_external_reads(cx, source, &mut src_reads, &mut src_slots);
            if src_reads.contains(&pid)
                || src_slots.as_ref().is_none_or(|s| s.contains(&0))
            {
                return false;
            }
        }
    }
    true
}

/// Wrap a loop's execution in a per-loop result cache: when `!born && !wake`,
/// `src_disc` is present/stale/unmoved, every watched capture is stale/unmoved
/// with matching bottomness, and the cache holds the immediately preceding
/// invocation's result (`last_gen == run_gen - 1`), drop the unused source and
/// return the cached result with `STALE` set and `MOVED` cleared.
#[allow(clippy::too_many_arguments)]
fn emit_cached_loop<'a, 'f, 'c>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    source: &Node,
    body: &Node,
    init: Option<&Node>,
    facts: &scaffold::LoopBody,
    src_disc: ClifValue,
    result_kind: LocalKind,
    drop_on_hit: impl FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<()>,
    run_miss: impl FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<(CompiledExpr, ClifValue)>,
) -> Result<CompiledExpr> {
    let (watched, extra_region_slots) = watched_reads(cx, body, facts, init);
    if !can_cache_loop(cx, source, body, init, &watched, extra_region_slots.as_deref()) {
        let (res, _) = run_miss(cx)?;
        return Ok(res);
    }
    let mut cap_discs: SmallVec<[ClifValue; 8]> = cx
        .env
        .locals
        .iter()
        .filter(|l| l.bind_id.map_or(!l.name.is_empty(), |id| watched.contains(&id)))
        .map(|l| cx.b.use_var(l.words.disc))
        .collect();
    if let Some(slots) = extra_region_slots {
        let base = cx.region_inputs_ptr();
        for slot_idx in slots {
            let off = (16 * slot_idx as usize) as i32;
            let disc = cx.b.ins().load(types::I64, MemFlagsData::trusted(), base, off);
            cap_discs.push(disc);
        }
    }
    let cache_word = cx.claim_loop_cache()?;
    let born = cx.born_flag();
    let not_born = cx.b.ins().icmp_imm_s(IntCC::Equal, born, 0);
    let not_wake = cx.b.ins().icmp_imm_s(IntCC::Equal, cx.ctx.wake_flag, 0);
    let src_bits = cx.b.ins().band_imm_u(src_disc, STALE | TAINT | MOVED);
    let src_quiet = cx.b.ins().icmp_imm_s(IntCC::Equal, src_bits, STALE);
    let mut eligible = cx.b.ins().band(not_born, not_wake);
    eligible = cx.b.ins().band(eligible, src_quiet);
    let mut taint_mask = cx.b.ins().iconst(types::I64, 0);
    let mut caps_store_ok = cx.b.ins().iconst(types::I8, 1);
    for (idx, disc) in cap_discs.iter().copied().enumerate() {
        let bits = cx.b.ins().band_imm_u(disc, STALE | MOVED);
        let quiet = cx.b.ins().icmp_imm_s(IntCC::Equal, bits, STALE);
        eligible = cx.b.ins().band(eligible, quiet);
        let tainted = cx.b.ins().band_imm_u(disc, TAINT);
        if idx < 64 {
            let is_tainted = cx.b.ins().icmp_imm_s(IntCC::NotEqual, tainted, 0);
            let bit = cx.b.ins().iconst(types::I64, (1u64 << idx) as i64);
            let zero = cx.b.ins().iconst(types::I64, 0);
            let add = cx.b.ins().select(is_tainted, bit, zero);
            taint_mask = cx.b.ins().bor(taint_mask, add);
        } else {
            let ok = cx.b.ins().icmp_imm_s(IntCC::Equal, tainted, 0);
            eligible = cx.b.ins().band(eligible, ok);
            caps_store_ok = cx.b.ins().band(caps_store_ok, ok);
        }
    }

    let check_bl = cx.b.create_block();
    let hit_bl = cx.b.create_block();
    let miss_bl = cx.b.create_block();
    let store_bl = cx.b.create_block();
    let clear_bl = cx.b.create_block();
    let after_store_bl = cx.b.create_block();
    let merge_bl = cx.b.create_block();
    cx.b.append_block_param(merge_bl, types::I64);
    cx.b.append_block_param(merge_bl, local_payload_ty(result_kind));

    cx.b.ins().brif(eligible, check_bl, &[], miss_bl, &[]);

    cx.b.switch_to_block(check_bl);
    cx.b.seal_block(check_bl);
    let ptr = cx.call_helper(
        "graphix_loop_cache_hit",
        &[cache_word, cx.ctx.run_gen, taint_mask],
    )?[0];
    let is_hit = cx.b.ins().icmp_imm_s(IntCC::NotEqual, ptr, 0);
    cx.b.ins().brif(is_hit, hit_bl, &[], miss_bl, &[]);

    cx.b.switch_to_block(hit_bl);
    cx.b.seal_block(hit_bl);
    drop_on_hit(cx)?;
    let raw_disc = cx.b.ins().load(types::I64, MemFlagsData::trusted(), ptr, 8);
    let raw_pay = cx.b.ins().load(types::I64, MemFlagsData::trusted(), ptr, 16);
    let no_moved = cx.b.ins().band_imm_u(raw_disc, !MOVED);
    let hit_disc = cx.b.ins().bor_imm_u(no_moved, STALE);
    let (out_disc, out_pay) = match result_kind {
        LocalKind::Scalar(p) => (hit_disc, payload_i64_to_scalar(cx.b, p, raw_pay)),
        LocalKind::Composite => {
            let p = cx.call_helper("graphix_valarray_clone", &[raw_pay])?[0];
            (hit_disc, p)
        }
        LocalKind::String => {
            let p = cx.call_helper("graphix_arcstr_clone", &[raw_pay])?[0];
            (hit_disc, p)
        }
        LocalKind::Value => {
            let rs = cx.call_helper("graphix_value_clone", &[hit_disc, raw_pay])?;
            (rs[0], rs[1])
        }
    };
    cx.b.ins().jump(merge_bl, &[BlockArg::Value(out_disc), BlockArg::Value(out_pay)]);

    cx.b.switch_to_block(miss_bl);
    cx.b.seal_block(miss_bl);
    let (res, final_src_disc) = run_miss(cx)?;
    let final_taint = cx.b.ins().band_imm_u(final_src_disc, TAINT);
    let src_ok = cx.b.ins().icmp_imm_s(IntCC::Equal, final_taint, 0);
    let store_ok = cx.b.ins().band(src_ok, caps_store_ok);
    cx.b.ins().brif(store_ok, store_bl, &[], clear_bl, &[]);

    cx.b.switch_to_block(store_bl);
    cx.b.seal_block(store_bl);
    let pay_i64 = match result_kind {
        LocalKind::Scalar(p) => scalar_to_payload_i64(cx.b, p, res.payload),
        _ => res.payload,
    };
    cx.call_helper(
        "graphix_loop_cache_store",
        &[cache_word, res.disc, pay_i64, cx.ctx.run_gen, taint_mask],
    )?;
    cx.b.ins().jump(after_store_bl, &[]);

    cx.b.switch_to_block(clear_bl);
    cx.b.seal_block(clear_bl);
    cx.call_helper("graphix_loop_cache_clear", &[cache_word])?;
    cx.b.ins().jump(after_store_bl, &[]);

    cx.b.switch_to_block(after_store_bl);
    cx.b.seal_block(after_store_bl);
    cx.b.ins().jump(merge_bl, &[BlockArg::Value(res.disc), BlockArg::Value(res.payload)]);

    cx.b.switch_to_block(merge_bl);
    cx.b.seal_block(merge_bl);
    let params = cx.b.block_params(merge_bl);
    Ok(CompiledExpr::new(params[0], params[1]))
}

/// The filter/find gate: the callback must compile to a bool scalar.
fn predicate_is_bool(body: &Node) -> bool {
    kernel_abi::freeze_for_abi_normalized(body.typ())
        .as_ref()
        .and_then(|typ| kernel_abi::scalar_prim(typ))
        == Some(PrimType::Bool)
}

/// Emit a fold over `source` built by `emit`. A list or a map is walked
/// in place: a list whose body keeps no per-slot state (`facts`) by its
/// cells alone, with no count; any other through a cursor, its length
/// known before the loop. The source's firing folds into the result.
#[allow(clippy::too_many_arguments)]
fn emit_fold<'a, 'f, 'c>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    source: &Node,
    body: &Node,
    init: &Node,
    flavor: Flavor,
    facts: &scaffold::LoopBody,
    result_kind: LocalKind,
    emit: impl FnOnce(
        &mut BodyCx<'a, 'f, 'c>,
        scaffold::FoldSrc,
    ) -> Result<(CompiledExpr, scaffold::SlotFlags)>,
) -> Result<Option<CompiledExpr>> {
    let raw = RawSource::eval(flavor, cx, source)?;
    let src_disc = raw.disc();
    let stateless = facts.stateless();
    let res = emit_cached_loop(
        cx,
        source,
        body,
        Some(init),
        facts,
        src_disc,
        result_kind,
        |cx| raw.drop_unused(cx),
        |cx| {
            let src = raw.into_fold_src(flavor, stateless, cx)?;
            let disc = src.disc();
            let (result, flags) = emit(cx, src)?;
            Ok((flags.apply(cx, result, disc), disc))
        },
    )?;
    Ok(Some(res))
}

/// Emit a loop over `source` built by `emit`, which gets what its slots
/// read; the source's firing folds into the loop's result.
fn emit_loop<'a, 'f, 'c>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    source: &Node,
    body: &Node,
    flavor: Flavor,
    result_kind: LocalKind,
    emit: impl FnOnce(
        &mut BodyCx<'a, 'f, 'c>,
        scaffold::ArraySrc,
        &scaffold::LoopBody,
    ) -> Result<(CompiledExpr, scaffold::SlotFlags)>,
) -> Result<Option<CompiledExpr>> {
    let raw = RawSource::eval(flavor, cx, source)?;
    let src_disc = raw.disc();
    let sites = emit::loop_body(cx, body);
    let res = emit_cached_loop(
        cx,
        source,
        body,
        None,
        &sites,
        src_disc,
        result_kind,
        |cx| raw.drop_unused(cx),
        |cx| {
            let src = raw.into_array_src(flavor, cx)?;
            let disc = src.disc;
            let (result, flags) = emit(cx, src, &sites)?;
            Ok((flags.apply(cx, result, disc), disc))
        },
    )?;
    Ok(Some(res))
}

pub(crate) fn emit_init_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let [param] = elements.params else { return Ok(None) };
    if !param.binds.is_empty() {
        return Ok(None);
    }
    let count_prim = match kernel_abi::freeze_for_abi_normalized(source.typ())
        .as_ref()
        .and_then(|typ| kernel_abi::scalar_prim(typ))
    {
        Some(prim) if prim.is_integer() => prim,
        _ => return Ok(None),
    };
    let Some(output_type) = kernel_abi::freeze_for_abi_normalized(body.typ()) else {
        return Ok(None);
    };
    if is_unit(&output_type) {
        return Ok(None);
    }
    let count = source.emit_clif(cx)?;
    let output_source = emit::node_composite_source(cx, body);
    let sites = emit::loop_body(cx, body);
    let res = emit_cached_loop(
        cx,
        source,
        body,
        None,
        &sites,
        count.disc,
        flavor.result_kind(),
        |_| Ok(()),
        |cx| {
            let (ptr, flags, count_disc) = scaffold::emit_init_loop(
                cx,
                count.payload,
                count.disc,
                count_prim,
                &param.name,
                param.id,
                &output_type,
                output_source,
                &sites,
                |cx| body.emit_clif(cx),
            )?;
            let taint = [count_disc, flags.slot_taint(cx)];
            let result = flavor.emit_result(cx, ptr, &output_type, &taint)?;
            // The firing wrap must see an over-limit count as a tainted source.
            Ok((flags.apply(cx, result, count_disc), count_disc))
        },
    )?;
    Ok(Some(res))
}

pub(crate) fn emit_map_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let Some(output_type) = kernel_abi::freeze_for_abi_normalized(body.typ()) else {
        return Ok(None);
    };
    if is_unit(&output_type) {
        return Ok(None);
    }
    emit_loop(cx, source, body, flavor, flavor.result_kind(), |cx, src, sites| {
        let src_disc = src.disc;
        let output_source = emit::node_composite_source(cx, body);
        let (ptr, flags) = scaffold::emit_map_loop(
            cx,
            src,
            &elements.elems(&bindable),
            &output_type,
            output_source,
            sites,
            |cx| body.emit_clif(cx),
        )?;
        let taint = [src_disc, flags.slot_taint(cx)];
        Ok((flavor.emit_result(cx, ptr, &output_type, &taint)?, flags))
    })
}

pub(crate) fn emit_filter_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    if !predicate_is_bool(body) {
        return Ok(None);
    }
    emit_loop(cx, source, body, flavor, flavor.result_kind(), |cx, src, sites| {
        let src_disc = src.disc;
        let (ptr, flags) = scaffold::emit_filter_loop(
            cx,
            src,
            &elements.elems(&bindable),
            sites,
            |cx| body.emit_clif(cx),
        )?;
        let taint = [src_disc, flags.slot_taint(cx)];
        Ok((flavor.emit_elements(cx, ptr, &taint)?, flags))
    })
}

pub(crate) fn emit_filter_map_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(output_type) = kernel_abi::freeze_for_abi_normalized(body.typ()) else {
        return Ok(None);
    };
    if !matches!(
        kernel_abi::abi_kind(&output_type),
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null)
    ) {
        return Ok(None);
    }
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let kept = kept_element(&output_type).unwrap_or(Type::Bottom);
    emit_loop(cx, source, body, flavor, flavor.result_kind(), |cx, src, sites| {
        let src_disc = src.disc;
        let output_source = emit::node_composite_source(cx, body);
        let (ptr, flags) = scaffold::emit_filter_map_loop(
            cx,
            src,
            &elements.elems(&bindable),
            output_source,
            sites,
            |cx| body.emit_clif(cx),
        )?;
        let taint = [src_disc, flags.slot_taint(cx)];
        Ok((flavor.emit_result(cx, ptr, &kept, &taint)?, flags))
    })
}

pub(crate) fn emit_flat_map_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    // A List or Map callback's return is an opaque Value, which the
    // extend helper walks.
    let output_kind = cx.node_kind(body.typ());
    // XCR gemini for gemini: [bug/high] `emit_flat_map_kind` only admits
    // `(Flavor::Array, Some(AbiKind::Array))`, rejecting `AbiKind::Value` even though
    // the standard filter-and-expand callback `select x > 1 { true => [x, x + 1], false
    // => [] }` freezes to `[Array<i64>, Array<Bottom>]` (and heterogeneous array unions
    // also classify as `AbiKind::Value`). As a result, `#[native]` rejects ordinary
    // pure `array::flat_map` programs with a misleading `lambda call site ... not
    // discovered` compile error (causing interp-vs-JIT divergence while
    // `list::flat_map`, `map::flat_map_kv`, `array::map`, and `array::fold` all fuse
    // cleanly), and non-`#[native]` code silently de-fuses enclosing regions. Accept
    // `(Flavor::Array, Some(AbiKind::Array | AbiKind::Value))` and emit the callback
    // body through `emit_into_slot(cx, body, LocalKind::Composite)` before
    // `ensure_owned_composite_src`. probe:
    // design/review-2026-12-12/repro/f-call-flow-flat-map-empty-array-union.gx
    // (f-call-flow-03)
    // 2026-12-13 gemini: emit_flat_map_kind uses cx.node_kind and admits Value-shaped
    // Array/List/Map unions via emit_into_slot / emit_owned_value_operand_node; pin
    // lang::cr_w2d::f_call_flow_03_array_flat_map_value_union
    let extend = match (flavor, output_kind) {
        (Flavor::Array, Some(AbiKind::Array | AbiKind::Value)) => {
            scaffold::FlatMapExtend::Array
        }
        (Flavor::List, Some(AbiKind::Value)) => scaffold::FlatMapExtend::List,
        (Flavor::CMap, Some(AbiKind::Value)) => scaffold::FlatMapExtend::Map,
        _ => return Ok(None),
    };
    emit_loop(cx, source, body, flavor, flavor.result_kind(), |cx, src, sites| {
        let src_disc = src.disc;
        let (ptr, flags) = scaffold::emit_flat_map_loop(
            cx,
            src,
            &elems,
            extend,
            sites,
            |cx| match extend {
                scaffold::FlatMapExtend::Array => {
                    let s = emit_into_slot(cx, body, LocalKind::Composite)?;
                    let payload =
                        emit::ensure_owned_composite_src(cx, s.source, s.cv.payload)?;
                    Ok(CompiledExpr::new(s.cv.disc, payload))
                }
                scaffold::FlatMapExtend::List | scaffold::FlatMapExtend::Map => {
                    emit::emit_owned_value_operand_node(cx, body)
                }
            },
        )?;
        let taint = [src_disc, flags.slot_taint(cx)];
        Ok((flavor.emit_elements(cx, ptr, &taint)?, flags))
    })
}

pub(crate) fn emit_find_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    if !predicate_is_bool(body) {
        return Ok(None);
    }
    emit_loop(cx, source, body, flavor, LocalKind::Value, |cx, src, sites| {
        let ((disc, payload), flags) =
            scaffold::emit_find_loop(cx, src, &elems, sites, |cx| body.emit_clif(cx))?;
        Ok((CompiledExpr::new(disc, payload), flags))
    })
}

pub(crate) fn emit_find_map_kind(
    cx: &mut BodyCx,
    source: &Node,
    body: &Node,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    // The callback answers a value or null; one that can answer only
    // one of them is a narrower member, which the operand emit widens.
    match cx.node_kind(body.typ()) {
        Some(AbiKind::Unit) | None => return Ok(None),
        Some(_) => (),
    }
    emit_loop(cx, source, body, flavor, LocalKind::Value, |cx, src, sites| {
        let ((disc, payload), flags) =
            scaffold::emit_find_map_loop(cx, src, &elems, sites, |cx| {
                let value = emit::emit_owned_value_operand_node(cx, body)?;
                Ok((value.disc, value.payload))
            })?;
        Ok((CompiledExpr::new(disc, payload), flags))
    })
}

/// A fold's callback parts: its init, body and parameters.
pub(crate) struct FoldParts<'a> {
    pub(crate) init: &'a Node,
    pub(crate) body: &'a Node,
    pub(crate) acc: &'a CallbackParam<'a>,
    /// What the callback takes after its accumulator.
    pub(crate) elements: Elements<'a>,
}

/// A fold's acc carried one register per field: a tuple of scalars
/// built by a tuple literal, its parameter destructured into names or
/// one name read only field by field (`p.0`).
fn unpackable_acc(
    cx: &BodyCx,
    acc_type: &Type,
    acc: &CallbackParam,
    body: &Node,
) -> Option<(scaffold::AccNames, SmallVec<[PrimType; 4]>)> {
    let Type::Tuple(ts) = acc_type else { return None };
    let prims: SmallVec<[PrimType; 4]> = ts
        .iter()
        .map(|t| match kernel_abi::abi_kind(t) {
            Some(AbiKind::Scalar(p)) => Some(p),
            _ => None,
        })
        .collect::<Option<_>>()?;
    let NodeView::Tuple(t) = body.view() else { return None };
    let fields_fit = t.n.len() == prims.len()
        && t.n
            .iter()
            .zip(prims.iter())
            .all(|(f, p)| cx.node_kind(f.typ()) == Some(AbiKind::Scalar(*p)));
    if !fields_fit {
        return None;
    }
    if !acc.binds.is_empty() {
        return Some((scaffold::AccNames::Fields(acc.binds.clone()), prims));
    }
    let id = acc.id?;
    let (mut reads, mut field_reads, mut captured) = (0usize, 0usize, false);
    // XCR gemini for gemini: [bug/high] `unpackable_acc` scans `body` with
    // `fusion::for_each_emitted_node`, which does not inspect non-inline lambda callees
    // or their capture lists. When a scalar-tuple fold body defines and calls a local
    // lambda that captures `acc`, `reads == field_reads` still holds, so
    // `emit_fold_kind` chooses `scaffold::emit_fold_fields_loop` (which unpacks only
    // field locals into `JitEnv::unpacked` without binding `acc`'s `BindId` in
    // `JitEnv::locals`), and `call::marshal_args` fails with `capture 'acc' not in the
    // calling kernel's env`, refusing valid `#[native]` folds that `FoldAcc::Composite`
    // fuses cleanly. Also match `NodeView::CallSite(cs)` in this walk and disqualify
    // unpacking whenever `cx.called_kernel(cs)` has any capture with `c.bind_id == id`.
    // probe:
    // design/review-2026-12-12/repro/f-call-flow-unpackable-acc-callee-capture.gx
    // (f-call-flow-02)
    // 2026-12-13 gemini: unpackable_acc rejects unpacking when any CallSite in body
    // targets a kernel capturing acc; pin
    // lang::cr_w2d::f_call_flow_02_unpackable_acc_callee_capture
    fusion::for_each_emitted_node(body, &mut |n| match n.view() {
        NodeView::Ref(r) if r.id == id => reads += 1,
        NodeView::TupleRef(f)
            if f.field < prims.len()
                && matches!(f.source.view(), NodeView::Ref(r) if r.id == id) =>
        {
            field_reads += 1
        }
        NodeView::CallSite(cs)
            if cx.called_kernel(cs).is_some_and(|callee| {
                callee.captures.iter().any(|c| c.bind_id == id)
            }) =>
        {
            captured = true;
        }
        _ => (),
    });
    (!captured && reads == field_reads).then_some((scaffold::AccNames::Whole(id), prims))
}

/// The fold kind. A List- or Map-valued accumulator has no `FoldAcc`
/// carry and stays interpreted.
pub(crate) fn emit_fold_kind(
    cx: &mut BodyCx,
    source: &Node,
    fold: FoldParts,
    acc_type: &Type,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let FoldParts { init, body, acc, elements } = fold;
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    let Some(acc_type) = freeze_node_typ(cx.ctx, acc_type) else {
        return Ok(None);
    };
    // A Bottom-typed body unifies with any acc type but emits a
    // shapeless placeholder that violates the owned-acc discipline.
    // XCR gemini for gemini: [bug/critical] `emit_fold_kind` gates `node_is_bottom(body)`
    // but omits `node_is_bottom(init)` for `unpackable_acc` and `LocalKind::Scalar` /
    // `LocalKind::String` accumulators (`FoldAcc::Value` and `LocalKind::Composite`
    // already handle `AbiKind::Unit`). Passing `never()` as `init` emits
    // `(NULL|TAINT|STALE, I64(0))` with `CompositeSource::Owned`: (1) scalar-tuple
    // `unpackable_acc` passes `0` to `graphix_valarray_drop` in
    // `scaffold::emit_fold_fields_loop` (NULL deref / UB); (2) `string` acc loads `0`
    // into owned `acc_vv`, hitting `graphix_arcstr_drop(0)` in `scaffold::emit_fold_loop`
    // (NULL deref / UB); (3) non-i64 scalar accs (`f64`, `f32`, `i8`/`i16`/`i32`, `bool`)
    // pass `I64(0)` to `def_var` on `acc_vv.payload` (Cranelift IR verifier panic).
    // Gate `emit::node_is_bottom(init)` alongside `emit::node_is_bottom(body)` (or route
    // `init` through `emit_into_slot` in both `unpackable_acc` and `Scalar`/`String`
    // arms). (fe-02)
    // 2026-12-10 gemini: Gated emit::node_is_bottom(init) and AbiKind::Unit on init and
    // body in emit_fold_kind so bottom-typed fold initializers de-fuse cleanly for all
    // accumulator shapes. Regression tests: graphix-compiler
    // fusion::emit::loops::tests::emit_fold_kind_rejects_bottom_init and graphix-tests
    // lang::fusion_review::fold_with_bottom_init_all_acc_shapes.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [critical/bug] The fix for
    // `fe-02` only gated `node_is_bottom(init)` and `AbiKind::Unit`, leaving the
    // `unpackable_acc` branch emitting `init.emit_clif(cx)` directly with
    // `node_composite_source(init)` instead of routing through `emit_into_slot(cx, init,
    // LocalKind::Composite)` like `FoldAcc::Composite` does. When `init` is an
    // uncollapsed union of incomparable tuple subtypes such as `[(Bottom, i64), (i64,
    // Bottom)]`, `abi_kind` classifies it as `AbiKind::Value`, so a tainted evaluation
    // produces `(NULL | TAINT | STALE, 0)` with `CompositeSource::Owned` and
    // `scaffold::emit_fold_fields_loop` passes payload `0` to `graphix_valarray_drop`,
    // aborting the runtime (`zero ValArray bits`) on plain Graphix programs without
    // `#[native]`. Route `init` through `emit_into_slot(cx, init, LocalKind::Composite)`
    // and pass the slotted `(cv, source)` pair into `scaffold::emit_fold_fields_loop`
    // (and similarly route `LocalKind::Scalar(_) | LocalKind::String` in `emit_fold_kind`
    // through `emit_into_slot`). probe:
    // design/review-2026-12-12/repro/f-call-flow-fold-fields-init-crash.gx
    // 2026-12-13 gemini: emit_fold_kind and emit_fold_fields_loop gate node_fits_slot and
    // route init/body through emit_into_slot; pins
    // fusion::emit::loops::tests::emit_fold_kind_rejects_mismatched_init_slot and
    // lang::cr_w2d::fe_02_fold_value_shaped_init_{union,live_union}
    if emit::node_is_bottom(body)
        || emit::node_is_bottom(init)
        || cx.node_kind(body.typ()) == Some(AbiKind::Unit)
        || cx.node_kind(init.typ()) == Some(AbiKind::Unit)
    {
        return Ok(None);
    }
    let sites = emit::loop_body(cx, body);
    if let Some((names, prims)) = unpackable_acc(cx, &acc_type, acc, body) {
        if !node_fits_slot(cx, init, LocalKind::Composite) {
            return Ok(None);
        }
        return emit_fold(
            cx,
            source,
            body,
            init,
            flavor,
            &sites,
            LocalKind::Composite,
            |cx, src| {
                scaffold::emit_fold_fields_loop(
                    cx,
                    src,
                    &prims,
                    &acc.name,
                    &names,
                    &elems,
                    &sites,
                    |cx| {
                        emit_into_slot(cx, init, LocalKind::Composite)
                            .map(|s| (s.cv, s.source))
                    },
                    |cx| {
                        let NodeView::Tuple(t) = body.view() else {
                            unreachable!("unpackable_acc took a tuple literal")
                        };
                        t.n.iter().map(|f| f.emit_clif(cx)).collect()
                    },
                )
            },
        );
    }
    let acc_leaves;
    let acc_shape = match kernel_abi::abi_kind(&acc_type) {
        Some(AbiKind::Scalar(prim)) if acc.binds.is_empty() && acc.pattern.is_none() => {
            scaffold::FoldAcc::Scalar(prim)
        }
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => {
            let Some(leaves) = scaffold::elem_leaves(&acc_type, &acc.binds) else {
                return Ok(None);
            };
            acc_leaves = leaves;
            scaffold::FoldAcc::Composite {
                leaves: &acc_leaves,
                pattern: acc.pattern.map(|p| (p, &acc_type)),
            }
        }
        Some(AbiKind::String) if acc.binds.is_empty() && acc.pattern.is_none() => {
            scaffold::FoldAcc::Str
        }
        // The init and body may emit narrower members of the acc union;
        // `emit_owned_value_operand_node` normalizes them to an owned Value.
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null)
            if acc.binds.is_empty() && acc.pattern.is_none() =>
        {
            scaffold::FoldAcc::Value
        }
        _ => return Ok(None),
    };
    let acc_kind = acc_shape.local_kind();
    if !node_fits_slot(cx, init, acc_kind) || !node_fits_slot(cx, body, acc_kind) {
        return Ok(None);
    }
    let operand = move |cx: &mut BodyCx, n: &Node| match acc_kind {
        LocalKind::Value => {
            Ok((emit::emit_owned_value_operand_node(cx, n)?, CompositeSource::Owned))
        }
        LocalKind::Composite | LocalKind::Scalar(_) | LocalKind::String => {
            emit_into_slot(cx, n, acc_kind).map(|s| (s.cv, s.source))
        }
    };
    emit_fold(cx, source, body, init, flavor, &sites, acc_kind, |cx, src| {
        scaffold::emit_fold_loop(
            cx,
            src,
            acc_shape,
            &acc.name,
            acc.id,
            &elems,
            &sites,
            |cx| operand(cx, init),
            |cx| operand(cx, body),
        )
    })
}

#[cfg(test)]
mod tests {
    use super::{
        super::call::test_rig::{EmitNode, emit_test_fn},
        *,
    };
    use crate::node::Constant;
    use graphix_types::{Gc, SourcePosition};
    use netidx_value::{Typ, Value};
    use triomphe::Arc;

    #[test]
    fn emit_fold_kind_rejects_bottom_init() -> Result<()> {
        let elem_typ = Type::Primitive(Typ::I64.into());
        let arr_typ = Type::Array(Gc::new(elem_typ.clone()));
        let spec = Arc::new(Expr::new(
            crate::expr::ExprKind::Constant(Value::Null),
            SourcePosition::default(),
        ));
        let cases: &[(Type, Value)] = &[
            (Type::Primitive(Typ::F64.into()), Value::F64(1.0)),
            (Type::Primitive(Typ::Bool.into()), Value::Bool(true)),
            (Type::Primitive(Typ::I32.into()), Value::I32(1)),
            (Type::Primitive(Typ::String.into()), Value::String(literal!("x"))),
        ];
        for (acc_typ, body_val) in cases {
            let source = EmitNode::new(arr_typ.clone(), |cx| {
                let d =
                    cx.b.ins().iconst(types::I64, super::super::abi::value_disc::ARRAY);
                let p = cx.call_helper("graphix_valarray_empty", &[])?[0];
                Ok(CompiledExpr::new(d, p))
            });
            let init = EmitNode::new(Type::Bottom, |cx| {
                let d = cx.b.ins().iconst(
                    types::I64,
                    super::super::abi::value_disc::NULL | TAINT | STALE,
                );
                let p = cx.b.ins().iconst(types::I64, 0);
                Ok(CompiledExpr::new(d, p))
            });
            let body = Constant::new(body_val.clone(), acc_typ.clone(), spec.clone());
            let acc = CallbackParam::bound(literal!("acc"), BindId::new());
            let elem = [CallbackParam::bound(literal!("x"), BindId::new())];
            let elem_typs = [elem_typ.clone()];
            emit_test_fn(&[], &[], |cx, _| {
                let fold = FoldParts {
                    init: &init,
                    body: &body,
                    acc: &acc,
                    elements: Elements { params: &elem, types: &elem_typs },
                };
                let got = emit_fold_kind(cx, &source, fold, acc_typ, Flavor::Array)?;
                assert!(
                    got.is_none(),
                    "emit_fold_kind must reject Bottom init for acc_typ {acc_typ}"
                );
                Ok(Some(Vec::new()))
            })?;
        }
        Ok(())
    }

    #[test]
    fn emit_fold_kind_rejects_mismatched_init_slot() -> Result<()> {
        use graphix_types::GcSlice;

        let elem_typ = Type::Primitive(Typ::I64.into());
        let arr_typ = Type::Array(Gc::new(elem_typ.clone()));
        let spec = Arc::new(Expr::new(
            crate::expr::ExprKind::Constant(Value::Null),
            SourcePosition::default(),
        ));
        let source = EmitNode::new(arr_typ, |cx| {
            let d = cx.b.ins().iconst(types::I64, super::super::abi::value_disc::ARRAY);
            let p = cx.call_helper("graphix_valarray_empty", &[])?[0];
            Ok(CompiledExpr::new(d, p))
        });
        let null_init =
            Constant::new(Value::Null, Type::Primitive(Typ::Null.into()), spec.clone());
        let str_typ = Type::Primitive(Typ::String.into());
        let str_body =
            Constant::new(Value::String(literal!("ok")), str_typ.clone(), spec.clone());
        let acc = CallbackParam::bound(literal!("acc"), BindId::new());
        let elem = [CallbackParam::bound(literal!("x"), BindId::new())];
        let elem_typs = [elem_typ.clone()];
        let val_tuple_union = Type::Set(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([Type::Bottom, elem_typ.clone()])),
            Type::Tuple(GcSlice::from_iter([elem_typ.clone(), Type::Bottom])),
        ]));
        let val_tuple_node = EmitNode::new(val_tuple_union, |cx| {
            let d = cx
                .b
                .ins()
                .iconst(types::I64, super::super::abi::value_disc::NULL | TAINT | STALE);
            let p = cx.b.ins().iconst(types::I64, 0);
            Ok(CompiledExpr::new(d, p))
        });
        emit_test_fn(&[], &[], |cx, _| {
            assert!(!node_fits_slot(cx, &null_init, LocalKind::String));
            assert!(!node_fits_slot(cx, &null_init, LocalKind::Composite));
            assert!(node_fits_slot(cx, &val_tuple_node, LocalKind::Composite));
            let fold = FoldParts {
                init: &null_init,
                body: &str_body,
                acc: &acc,
                elements: Elements { params: &elem, types: &elem_typs },
            };
            assert!(
                emit_fold_kind(cx, &source, fold, &str_typ, Flavor::Array)?.is_none()
            );
            Ok(Some(Vec::new()))
        })?;
        Ok(())
    }
}
