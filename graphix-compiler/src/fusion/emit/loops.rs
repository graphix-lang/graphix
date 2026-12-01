//! The fused loops of the collection intrinsics (`node/collection.rs`):
//! each traversal's gate and its loop over the scaffold.

use super::{
    self as emit, BodyCx, CompiledExpr, CompositeSource,
    abi::LocalKind,
    body::emit_into_slot,
    scaffold::{self, Parts},
};
use crate::{
    BindId, Node, NodeView, Rt,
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
use cranelift_codegen::ir::{InstBuilder, Value as ClifValue, types};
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
pub(crate) fn callback_params<'c, R: Rt>(
    callback: &'c GXLambda<R>,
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
pub(crate) fn callback_param<'c, R: Rt>(
    callback: &'c GXLambda<R>,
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

/// Emit a List/Map HOF source: marshal the collection Value owned and
/// hand it to `helper`, which consumes it and answers what the loop reads
/// its slots from (`parts`): the collection to walk (`graphix_walk`), or
/// a list's first cell (`graphix_list_cells`). The [`scaffold::ArraySrc`]
/// owns it.
fn emit_walked_source<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    helper: &'static str,
    parts: Parts,
) -> Result<scaffold::ArraySrc> {
    let value = emit::emit_owned_value_operand_node(cx, source)?;
    let ptr = cx.call_helper(helper, &[value.disc, value.payload])?[0];
    Ok(scaffold::ArraySrc {
        ptr,
        disc: value.disc,
        ownership: CompositeSource::Owned,
        parts,
    })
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
    /// Emit the loop source as the scaffold's ValArray, whose disc drives
    /// the firing wrap.
    fn emit_source<R: Rt>(
        self,
        cx: &mut BodyCx,
        source: &Node<R>,
    ) -> Result<scaffold::ArraySrc> {
        match self {
            Self::Array => {
                let array = emit_into_slot(cx, source, LocalKind::Composite)?;
                Ok(scaffold::ArraySrc {
                    ptr: array.cv.payload,
                    disc: array.cv.disc,
                    ownership: array.source,
                    parts: Parts::Array,
                })
            }
            Self::List => emit_walked_source(cx, source, "graphix_walk", Parts::Walked),
            Self::CMap => emit_walked_source(cx, source, "graphix_walk", Parts::Keyed),
        }
    }

    /// The exit boundary of a loop that gathers the collection's own
    /// elements, a filter's kept ones or a flat_map's results': its
    /// finalized ValArray of them (a map's as keys and values,
    /// alternating, a later entry of a key replacing an earlier) as this
    /// flavor's collection Value.
    fn emit_elements(self, cx: &mut BodyCx, ptr: ClifValue) -> Result<CompiledExpr> {
        match self {
            Self::CMap => {
                convert_collection_result(cx, ptr, "graphix_valarray_into_cmap_entries")
            }
            Self::Array | Self::List => self.emit_result(cx, ptr, &Type::Bottom),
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
                let check = cx.b.ins().iconst(types::I64, check as i64);
                let rs = cx.call_helper("graphix_valarray_into_cmap", &[ptr, check])?;
                Ok(CompiledExpr::new(rs[0], rs[1]))
            }
        }
    }
}

/// The filter/find gate: the callback must compile to a bool scalar.
fn predicate_is_bool<R: Rt>(body: &Node<R>) -> bool {
    kernel_abi::freeze_for_abi_normalized(body.typ())
        .as_ref()
        .and_then(|typ| kernel_abi::scalar_prim(typ))
        == Some(PrimType::Bool)
}

/// Emit a fold over `source` built by `emit`. A list or a map is walked
/// in place: a list whose body keeps no per-slot state (`facts`) by its
/// cells alone, with no count; any other through a cursor, its length
/// known before the loop. The source's firing folds into the result.
fn emit_fold<'a, 'f, 'c, R: Rt>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    source: &Node<R>,
    flavor: Flavor,
    facts: &scaffold::LoopBody,
    emit: impl FnOnce(
        &mut BodyCx<'a, 'f, 'c>,
        scaffold::FoldSrc,
    ) -> Result<(CompiledExpr, scaffold::SlotFlags)>,
) -> Result<Option<CompiledExpr>> {
    let src = match flavor {
        Flavor::List if facts.stateless() => scaffold::FoldSrc::Cells(
            emit_walked_source(cx, source, "graphix_list_cells", Parts::Array)?,
        ),
        Flavor::List => scaffold::FoldSrc::Slots(emit_walked_source(
            cx,
            source,
            "graphix_walk",
            Parts::Walked,
        )?),
        Flavor::CMap => scaffold::FoldSrc::Slots(emit_walked_source(
            cx,
            source,
            "graphix_walk",
            Parts::Keyed,
        )?),
        Flavor::Array => scaffold::FoldSrc::Slots(flavor.emit_source(cx, source)?),
    };
    let disc = src.disc();
    let (result, flags) = emit(cx, src)?;
    Ok(Some(flags.apply(cx, result, disc)))
}

/// Emit a loop over `source` built by `emit`, which gets what its slots
/// read; the source's firing folds into the loop's result.
fn emit_loop<'a, 'f, 'c, R: Rt>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    source: &Node<R>,
    flavor: Flavor,
    emit: impl FnOnce(
        &mut BodyCx<'a, 'f, 'c>,
        scaffold::ArraySrc,
    ) -> Result<(CompiledExpr, scaffold::SlotFlags)>,
) -> Result<Option<CompiledExpr>> {
    let src = flavor.emit_source(cx, source)?;
    let disc = src.disc;
    let (result, flags) = emit(cx, src)?;
    Ok(Some(flags.apply(cx, result, disc)))
}

pub(crate) fn emit_init_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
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
    let output_source = emit::node_composite_source(body);
    let sites = emit::loop_body(cx, body);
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
    let result = flavor.emit_result(cx, ptr, &output_type)?;
    // The firing wrap must see an over-limit count as a tainted source.
    Ok(Some(flags.apply(cx, result, count_disc)))
}

pub(crate) fn emit_map_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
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
    emit_loop(cx, source, flavor, |cx, src| {
        let output_source = emit::node_composite_source(body);
        let sites = emit::loop_body(cx, body);
        let (ptr, flags) = scaffold::emit_map_loop(
            cx,
            src,
            &elements.elems(&bindable),
            &output_type,
            output_source,
            &sites,
            |cx| body.emit_clif(cx),
        )?;
        Ok((flavor.emit_result(cx, ptr, &output_type)?, flags))
    })
}

pub(crate) fn emit_filter_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    if !predicate_is_bool(body) {
        return Ok(None);
    }
    emit_loop(cx, source, flavor, |cx, src| {
        let sites = emit::loop_body(cx, body);
        let (ptr, flags) = scaffold::emit_filter_loop(
            cx,
            src,
            &elements.elems(&bindable),
            &sites,
            |cx| body.emit_clif(cx),
        )?;
        Ok((flavor.emit_elements(cx, ptr)?, flags))
    })
}

pub(crate) fn emit_filter_map_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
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
    emit_loop(cx, source, flavor, |cx, src| {
        let output_source = emit::node_composite_source(body);
        let sites = emit::loop_body(cx, body);
        let (ptr, flags) = scaffold::emit_filter_map_loop(
            cx,
            src,
            &elements.elems(&bindable),
            output_source,
            &sites,
            |cx| body.emit_clif(cx),
        )?;
        Ok((flavor.emit_result(cx, ptr, &kept)?, flags))
    })
}

pub(crate) fn emit_flat_map_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    // A List or Map callback's return is an opaque Value, which the
    // extend helper walks.
    let output_kind = kernel_abi::freeze_for_abi_normalized(body.typ())
        .as_ref()
        .and_then(|typ| kernel_abi::abi_kind(typ));
    let extend = match (flavor, output_kind) {
        (Flavor::Array, Some(AbiKind::Array)) => scaffold::FlatMapExtend::Array,
        (Flavor::List, Some(AbiKind::Value)) => scaffold::FlatMapExtend::List,
        (Flavor::CMap, Some(AbiKind::Value)) => scaffold::FlatMapExtend::Map,
        _ => return Ok(None),
    };
    emit_loop(cx, source, flavor, |cx, src| {
        let body_source = emit::node_composite_source(body);
        let sites = emit::loop_body(cx, body);
        let (ptr, flags) =
            scaffold::emit_flat_map_loop(cx, src, &elems, extend, &sites, |cx| {
                let value = body.emit_clif(cx)?;
                match extend {
                    scaffold::FlatMapExtend::Array => {
                        let payload = emit::ensure_owned_composite_src(
                            cx,
                            body_source,
                            value.payload,
                        )?;
                        Ok(CompiledExpr::new(value.disc, payload))
                    }
                    scaffold::FlatMapExtend::List | scaffold::FlatMapExtend::Map => {
                        let (disc, payload) = emit::ensure_owned_value_src(
                            cx,
                            body_source,
                            value.disc,
                            value.payload,
                        )?;
                        Ok(CompiledExpr::new(disc, payload))
                    }
                }
            })?;
        Ok((flavor.emit_elements(cx, ptr)?, flags))
    })
}

pub(crate) fn emit_find_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
    elements: Elements,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    if !predicate_is_bool(body) {
        return Ok(None);
    }
    emit_loop(cx, source, flavor, |cx, src| {
        let sites = emit::loop_body(cx, body);
        let ((disc, payload), flags) =
            scaffold::emit_find_loop(cx, src, &elems, &sites, |cx| body.emit_clif(cx))?;
        Ok((CompiledExpr::new(disc, payload), flags))
    })
}

pub(crate) fn emit_find_map_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    body: &Node<R>,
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
    emit_loop(cx, source, flavor, |cx, src| {
        let sites = emit::loop_body(cx, body);
        let ((disc, payload), flags) =
            scaffold::emit_find_map_loop(cx, src, &elems, &sites, |cx| {
                let value = emit::emit_owned_value_operand_node(cx, body)?;
                Ok((value.disc, value.payload))
            })?;
        Ok((CompiledExpr::new(disc, payload), flags))
    })
}

/// A fold's callback parts: its init, body and parameters.
pub(crate) struct FoldParts<'a, R: Rt> {
    pub(crate) init: &'a Node<R>,
    pub(crate) body: &'a Node<R>,
    pub(crate) acc: &'a CallbackParam<'a>,
    /// What the callback takes after its accumulator.
    pub(crate) elements: Elements<'a>,
}

/// A fold's acc carried one register per field: a tuple of scalars
/// built by a tuple literal, its parameter destructured into names or
/// one name read only field by field (`p.0`).
fn unpackable_acc<R: Rt>(
    cx: &BodyCx,
    acc_type: &Type,
    acc: &CallbackParam,
    body: &Node<R>,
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
    let (mut reads, mut field_reads) = (0usize, 0usize);
    fusion::for_each_emitted_node(body, &mut |n| match n.view() {
        NodeView::Ref(r) if r.id == id => reads += 1,
        NodeView::TupleRef(f)
            if f.field < prims.len()
                && matches!(f.source.view(), NodeView::Ref(r) if r.id == id) =>
        {
            field_reads += 1
        }
        _ => (),
    });
    (reads == field_reads).then_some((scaffold::AccNames::Whole(id), prims))
}

/// The fold kind. A List- or Map-valued accumulator has no `FoldAcc`
/// carry and stays interpreted.
pub(crate) fn emit_fold_kind<R: Rt>(
    cx: &mut BodyCx,
    source: &Node<R>,
    fold: FoldParts<R>,
    acc_type: &Type,
    flavor: Flavor,
) -> Result<Option<CompiledExpr>> {
    let FoldParts { init, body, acc, elements } = fold;
    let Some(bindable) = elements.bindable() else { return Ok(None) };
    let elems = elements.elems(&bindable);
    let Some(acc_type) = kernel_abi::freeze_for_abi_normalized(acc_type) else {
        return Ok(None);
    };
    // A Bottom-typed body unifies with any acc type but emits a
    // shapeless placeholder that violates the owned-acc discipline.
    if emit::node_is_bottom(body) {
        return Ok(None);
    }
    let sites = emit::loop_body(cx, body);
    if let Some((names, prims)) = unpackable_acc(cx, &acc_type, acc, body) {
        return emit_fold(cx, source, flavor, &sites, |cx, src| {
            scaffold::emit_fold_fields_loop(
                cx,
                src,
                &prims,
                &acc.name,
                &names,
                &elems,
                &sites,
                emit::node_composite_source(init),
                |cx| init.emit_clif(cx),
                |cx| {
                    let NodeView::Tuple(t) = body.view() else {
                        unreachable!("unpackable_acc took a tuple literal")
                    };
                    t.n.iter().map(|f| f.emit_clif(cx)).collect()
                },
            )
        });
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
            for n in [init, body] {
                match kernel_abi::abi_kind(n.typ()) {
                    Some(AbiKind::Unit) | None => return Ok(None),
                    Some(_) => {}
                }
            }
            scaffold::FoldAcc::Value
        }
        _ => return Ok(None),
    };
    let acc_kind = acc_shape.local_kind();
    let operand = move |cx: &mut BodyCx, n: &Node<R>| match acc_kind {
        LocalKind::Value => {
            Ok((emit::emit_owned_value_operand_node(cx, n)?, CompositeSource::Owned))
        }
        LocalKind::Composite => emit_into_slot(cx, n, acc_kind).map(|s| (s.cv, s.source)),
        LocalKind::Scalar(_) | LocalKind::String => {
            Ok((n.emit_clif(cx)?, CompositeSource::Owned))
        }
    };
    emit_fold(cx, source, flavor, &sites, |cx, src| {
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
