//! Fusion analysis: fastcall-site discovery, lambda kernel signature
//! derivation, and the env-free type-ref expander. Code generation
//! lives with each node's `emit_clif`; this module supplies what those
//! emitters consume.

use crate::{
    ApplyView, BindId, CompileCtx, Gc, LambdaDef, LambdaId, LambdaInstanceId, Node,
    NodeView, PrintFlag, Refs,
    effects::NoLoop,
    env::Env,
    expr::{Expr, ExprId, ExprKind, ModPath},
    fusion::{
        self, FusionBlocker,
        kernel_abi::{
            self, AbiKind, FreezeError, KernelParam, KernelSig, ParamKind, RefSet,
            TypeFp, abi_kind, freeze_for_abi_normalized, scalar_prim,
            try_freeze_for_abi_normalized,
        },
    },
    node::{
        bind::Bind,
        callsite::CallSite,
        lambda::{DefOrigin, GXLambda},
        pattern::StructPatternNode,
    },
    profile::{self, Phase},
    typ::{Brief, FnArgKind, FnArgType, FnType, Type, TypeRef},
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Value;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    collections::hash_map::Entry,
};
use triomphe::Arc;

pub use kernel_abi::PrimType;

/// Maximum distinct transitive region captures tracked explicitly in a
/// callee's cache key and loop-cache watch set. Chains reading more fall
/// back to a per-region key so discovery stays linear in call depth.
pub(crate) const MAX_SHARED_REGION_CAPS: usize = 64;

/// Region-input layout a callee's code depends on: exact `(BindId, slot_idx)`
/// pairs for cross-region sharing when transitive region captures are bounded
/// (empty when none are read), or a per-region id when more than
/// [`MAX_SHARED_REGION_CAPS`] region captures are reached.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum RegionLayout {
    Exact(Arc<[(BindId, u32)]>),
    Scoped(u64),
}

impl RegionLayout {
    #[cfg(test)]
    pub(crate) fn empty() -> Self {
        Self::Exact(Arc::from_iter(std::iter::empty()))
    }
}

/// A region-level capture a body loads directly from the region input array
/// (`wire slot 3`) at a fixed `slot_idx`.
#[derive(Debug, Clone)]
pub struct RegionCapture {
    pub bind_id: BindId,
    pub name: ArcStr,
    pub kind: ParamKind,
    pub slot_idx: u32,
}

/// A lambda kernel, cached per monomorphization in the emission
/// (`FusionCtx::kernel`, `FusionCtx::cache_kernel`) — one layer per
/// context and compile task, rolled back if the enclosing region attempt
/// fails — and shared by every call site that reaches it.
#[derive(Debug)]
pub struct CachedKernel {
    /// The kernel; calls resolve by its identity ([`kernel_abi::kernel_key`]).
    pub kernel: Arc<KernelSig>,
    /// The callee's input types in signature order, formals then non-region
    /// captures, frozen at build time: the caller's type authority for
    /// arg classification (env is unavailable at emit time).
    pub arg_types: Vec<Type>,
    /// Captured outer bindings not in the enclosing region's input array,
    /// appended to the signature after the formals in this order; callers
    /// forward each capture's current value.
    pub captures: Vec<CaptureSlot>,
    /// Region-input bindings this callee directly reads from the region input
    /// array (`wire slot 3`).
    pub region_captures: Vec<RegionCapture>,
    /// Sorted distinct region-input slot indices read by this callee or any of
    /// its callees, or `None` when more than [`MAX_SHARED_REGION_CAPS`] are
    /// reached.
    pub transitive_region_slots: Option<Arc<[u32]>>,
    /// The binding a self-recursive body calls itself through; body
    /// emission recognises self-calls by it.
    pub self_call: Option<BindId>,
    /// Fastcall/cast sites in the body, by `Apply` expr id.
    pub apply_sites: nohash::IntMap<ExprId, BuiltinCallSiteInfo>,
}

/// One captured outer-scope binding lifted into a lambda kernel's
/// signature.
#[derive(Debug, Clone)]
pub struct CaptureSlot {
    /// Keyed by id, not name, so a same-named shadow in the parent
    /// cannot mis-route the capture.
    pub bind_id: BindId,
    /// The kernel input slot name the body's `Ref` resolves to.
    pub name: ArcStr,
    /// Frozen type of the capture.
    pub typ: Type,
}

/// How a discovered site dispatches inside a kernel: a `FastFn` called
/// directly on the site's stack buffer, or a `TypedFastFn` with the
/// `Type` that directs its result (a resolved return type, or a cast's
/// target).
#[derive(Debug, Clone)]
pub enum SiteDispatch {
    /// A builtin's plain fast fn, by the builtin's name.
    Fast { name: ArcStr, f: crate::FastFn },
    /// A builtin's typed fast fn, directed by the site's resolved type.
    Typed { name: ArcStr, f: crate::TypedFastFn, typ: Gc<FnType> },
    /// A cast from `source` to `target`, through [`cast_typed`].
    Cast { target: Type, source: Type, check_keys: bool },
    /// An `Effect::Io` builtin: `f` is its result, and each fire of
    /// argument `trigger` (`arg`, typed `typ`) queues it to perform.
    Io { name: ArcStr, f: crate::FastFn, trigger: usize, arg: Expr, typ: Type },
}

/// The cast pseudo-site's fn: the same `cast_with` call `TypeCast::update`
/// makes on the node-walk. `typ` is the site's `(target, source)` pair.
pub(crate) type CastFn = fn(&Env, &Type, &[Value], bool) -> Option<Value>;

pub(crate) fn cast_typed(
    env: &Env,
    typ: &Type,
    args: &[Value],
    check_keys: bool,
) -> Option<Value> {
    let Type::Tuple(ts) = typ else { return None };
    Some(
        ts[0]
            .cast_with(
                env,
                Some(&ts[1]),
                args[0].clone(),
                crate::typ::CastInput::Data,
                check_keys,
                crate::typ::Unnamed::Refused,
            )
            .unwrap_or_else(|e| e),
    )
}

/// Where one buffer slot of a fastcall site comes from: an arg the call
/// wrote (its index in the source-order arg list), or a labeled default
/// the call left to the callee (the CallSite's compiled default node,
/// by name).
#[derive(Debug, Clone)]
pub enum MarshalArg {
    Call(usize),
    Default(ArcStr),
}

/// Layout of one fusable call site (a builtin with a fast fn, or a
/// non-inline `cast<T>(x)`). `marshal_args[i]` feeds buffer slot `i`,
/// typed `arg_types[i]` (frozen; variadic args carry the element type).
#[derive(Debug, Clone)]
pub struct BuiltinCallSiteInfo {
    pub marshal_args: Vec<MarshalArg>,
    pub arg_types: Vec<Type>,
    pub return_type: Type,
    pub dispatch: SiteDispatch,
}

/// Output of [`walk_node_for_builtin_calls`], keyed by `Apply` expr id.
#[derive(Debug, Default, Clone)]
pub struct BuiltinCallDiscovery {
    pub apply_sites: nohash::IntMap<ExprId, BuiltinCallSiteInfo>,
}

impl BuiltinCallDiscovery {
    /// Two instances of one callback in a region share their sites'
    /// ids, and emission finds a site by id, so a site that two
    /// instances type apart refuses the region.
    fn insert(
        &mut self,
        spec: &Expr,
        info: BuiltinCallSiteInfo,
    ) -> Result<(), FusionBlocker> {
        match self.apply_sites.entry(spec.id) {
            Entry::Vacant(e) => {
                e.insert(info);
                Ok(())
            }
            Entry::Occupied(e)
                if e.get().arg_types == info.arg_types
                    && e.get().return_type == info.return_type =>
            {
                Ok(())
            }
            Entry::Occupied(_) => Err(FusionBlocker {
                spec: spec.clone(),
                reason: "two instances in one region type this call apart".into(),
            }),
        }
    }
}

/// Discover the fusable call sites in a subtree: every `CallSite` on a
/// builtin with a fast fn and every non-inline `cast<T>(x)`. Descent
/// is [`fusion::for_each_emitted_node`], so collection callbacks are
/// included and ordinary lambda bodies are not. An [`fusion::effect_blocker`]
/// anywhere, a [`root_blocker`] at the root, or a builtin without a
/// fast-call entry rejects the region. Other unsupported sites are
/// omitted and checked by emission.
pub(crate) fn walk_node_for_builtin_calls(
    node: &Node,
    ctx: &CompileCtx,
    out: &mut BuiltinCallDiscovery,
) -> Result<(), FusionBlocker> {
    let mut failure = None;
    fusion::for_each_emitted_node(node, &mut |n| {
        if failure.is_some() {
            return;
        }
        let reason = match n.view() {
            NodeView::CallSite(cs) => {
                failure = try_register_builtin_call_from_callsite(cs, ctx, out);
                return;
            }
            NodeView::TypeCast(tc) => {
                failure = try_register_cast(tc, out).err();
                return;
            }
            NodeView::Bind(b) if binds_written(b, ctx) => {
                Some("a binding something writes keeps its value at a wake")
            }
            _ => fusion::effect_blocker(n)
                .or_else(|| std::ptr::eq(n, node).then(|| root_blocker(n)).flatten()),
        };
        let Some(reason) = reason else { return };
        failure = Some(FusionBlocker { spec: n.spec().clone(), reason: reason.into() });
    });
    match failure {
        Some(failure) => Err(failure),
        None => Ok(()),
    }
}

/// Whether `b` binds a name something writes (a `<-` target, a `&mut`'s
/// referent): its value is state, which a kernel local cannot hold.
fn binds_written(b: &Bind, ctx: &CompileCtx) -> bool {
    let mut written = false;
    b.pattern.ids(&mut |id| written |= ctx.var_written(id));
    written
}

/// A root that can never emit a value. Nested, the same node may sit
/// in a statement block emission discards, so only the root rejects.
fn root_blocker(node: &Node) -> Option<&'static str> {
    match node.view() {
        NodeView::Sample(_) => Some("sample keeps cross-cycle state"),
        NodeView::Any(_) => Some("any depends on partial argument delivery"),
        NodeView::Never(_) => Some("never consumes inputs without producing a value"),
        NodeView::ByRef(_) | NodeView::Deref(_) => {
            Some("references require the node-walk")
        }
        _ => None,
    }
}

/// The `(source, target)` prims of a cast emitted inline: numeric
/// scalar to numeric scalar, branchless and infallible. Every other
/// cast is a discovered call site.
pub(crate) fn inline_cast(source: &Type, target: &Type) -> Option<FittingCast> {
    let src = scalar_prim(source).filter(|p| p.is_numeric())?;
    let tgt = PrimType::from_type(target).filter(|p| p.is_numeric())?;
    always_fits(src, tgt).then_some(FittingCast { src, tgt })
}

/// A numeric cast every source value survives: an integer widened,
/// any number to a float. Only [`inline_cast`] makes one.
#[derive(Debug, Clone, Copy)]
pub(crate) struct FittingCast {
    src: PrimType,
    tgt: PrimType,
}

impl FittingCast {
    pub(crate) fn src(self) -> PrimType {
        self.src
    }

    pub(crate) fn tgt(self) -> PrimType {
        self.tgt
    }
}

/// Whether every `src` value converts to `tgt` with no refusal: any number
/// to a float, an integer to one whose range holds the source's. The rest
/// cast through `Type::cast_value`, which refuses a value that does not fit.
fn always_fits(src: PrimType, tgt: PrimType) -> bool {
    let bits = |p: PrimType| match p {
        PrimType::I8 | PrimType::U8 => 8,
        PrimType::I16 | PrimType::U16 => 16,
        PrimType::I32 | PrimType::U32 | PrimType::F32 => 32,
        _ => 64,
    };
    match (src.is_integer(), tgt.is_integer()) {
        (_, false) => true,
        (false, true) => false,
        (true, true) => match (src.is_signed(), tgt.is_signed()) {
            (false, false) | (true, true) => bits(tgt) >= bits(src),
            (false, true) => bits(tgt) > bits(src),
            (true, false) => false,
        },
    }
}

/// `t` frozen for the kernel ABI, or the blocker naming it at `spec`.
fn frozen_or_blocked(t: &Type, spec: &Expr, what: &str) -> Result<Type, FusionBlocker> {
    freeze_for_abi_normalized(t).ok_or_else(|| FusionBlocker {
        spec: spec.clone(),
        reason: format_compact!("{what} type {} has no kernel ABI form", Brief(t)),
    })
}

/// Register a cast that is not emitted inline.
fn try_register_cast(
    tc: &crate::node::TypeCast,
    out: &mut BuiltinCallDiscovery,
) -> Result<(), FusionBlocker> {
    let source = tc.n.typ();
    if inline_cast(source, &tc.target).is_some() {
        return Ok(());
    }
    let arg_frozen = frozen_or_blocked(source, &tc.spec, "the cast source's")?;
    let ret_frozen = frozen_or_blocked(&tc.typ, &tc.spec, "the cast result's")?;
    out.insert(
        &tc.spec,
        BuiltinCallSiteInfo {
            marshal_args: vec![MarshalArg::Call(0)],
            arg_types: vec![arg_frozen],
            return_type: ret_frozen,
            dispatch: SiteDispatch::Cast {
                target: tc.target.clone(),
                source: source.clone(),
                check_keys: tc.check_keys,
            },
        },
    )
}

/// Register one CallSite as a fastcall site, if it qualifies. Types
/// come from the CallSite's resolved FnType and its compiled arg and
/// return nodes, never the AST, which is unresolved for generic
/// builtins.
fn try_register_builtin_call_from_callsite(
    cs: &CallSite,
    ctx: &CompileCtx,
    out: &mut BuiltinCallDiscovery,
) -> Option<FusionBlocker> {
    let apply_expr = cs.spec();
    let a = match &apply_expr.kind {
        ExprKind::Apply(a) => a,
        _ => return None,
    };
    let path = match &a.function.kind {
        ExprKind::Ref { name } => name,
        _ => return None,
    };
    let NodeView::Ref(r) = cs.fnode().view() else { return None };
    let info = ctx.builtin_binding(r.id)?.clone();
    let effect = ctx.builtin_effect(info.name.as_str());
    let fastcall = match effect.fastcall() {
        Some(fastcall) => fastcall,
        None => {
            return Some(FusionBlocker {
                spec: apply_expr.clone(),
                reason: format_compact!("builtin `{path}` has no fast-call entry"),
            });
        }
    };
    // `cs.ftype()` is `None` when typecheck did not reach this site;
    // the binding's generic FnType then usually fails to freeze.
    let fn_type: FnType = match cs.ftype() {
        Some(ft) => ft.resolve_tvars(),
        None => (*info.typ).clone(),
    };
    if !passes_builtin_args(&fn_type, &info.typ) {
        return None;
    }
    if let Some(arg) = ctx.builtin_order_arg(info.name.as_str())
        && fn_type.args[arg].typ.orders_refs(&ctx.env)
    {
        return Some(FusionBlocker {
            spec: apply_expr.clone(),
            reason: format_compact!("`{path}` orders values holding Any"),
        });
    }
    if let Some(arg) = ctx.builtin_eq_arg(info.name.as_str())
        && fn_type.args.get(arg).is_some_and(|a| a.typ.compares_refs(&ctx.env))
    {
        return Some(FusionBlocker {
            spec: apply_expr.clone(),
            reason: format_compact!("`{path}` compares values holding references"),
        });
    }
    let mut call_positional: SmallVec<[usize; 8]> = SmallVec::new();
    let mut call_labeled: LPooled<ahash::AHashMap<&str, usize>> = LPooled::take();
    for (call_idx, (label, _)) in a.args.iter().enumerate() {
        match label {
            Some(name) => {
                call_labeled.insert(name.as_str(), call_idx);
            }
            None => call_positional.push(call_idx),
        }
    }
    let mut arg_types: Vec<Type> = Vec::new();
    let mut written_types: SmallVec<[Type; 8]> = SmallVec::new();
    let mut marshal_args: Vec<MarshalArg> = Vec::new();
    let mut pos_iter = call_positional.iter().enumerate();
    for fa in fn_type.args.iter() {
        match &fa.kind {
            FnArgKind::Positional { .. } => {
                let (pos_idx, call_idx) = match pos_iter.next() {
                    Some(p) => p,
                    None => return None,
                };
                let arg_typ = cs
                    .arg_positional(pos_idx)
                    .map(|n| n.typ().clone())
                    .unwrap_or_else(|| fa.typ.clone());
                let kt = match frozen_or_blocked(&arg_typ, apply_expr, "an argument's") {
                    Ok(t) => t,
                    Err(b) => return Some(b),
                };
                arg_types.push(kt);
                written_types.push(arg_typ);
                marshal_args.push(MarshalArg::Call(*call_idx));
            }
            FnArgKind::Labeled { name, default } => {
                // A fast fn sees the buffer as the whole argument list,
                // so an unwritten label marshals the compiled default.
                let (source, arg_typ) = match call_labeled.remove(name.as_str()) {
                    Some(call_idx) => (
                        MarshalArg::Call(call_idx),
                        cs.arg_named(name)
                            .map(|n| n.typ().clone())
                            .unwrap_or_else(|| fa.typ.clone()),
                    ),
                    None => {
                        if default.is_none() {
                            return None;
                        }
                        let Some(n) = cs.arg_named(name) else { return None };
                        (MarshalArg::Default(name.clone()), n.typ().clone())
                    }
                };
                let kt = match frozen_or_blocked(&arg_typ, apply_expr, "an argument's") {
                    Ok(t) => t,
                    Err(b) => return Some(b),
                };
                arg_types.push(kt);
                written_types.push(arg_typ);
                marshal_args.push(source);
            }
        }
    }
    let remaining: SmallVec<[_; 8]> = pos_iter.collect();
    if !remaining.is_empty() {
        if fn_type.vargs.is_none() {
            return None;
        }
        for (pos_idx, call_idx) in remaining {
            let arg_typ = cs
                .arg_positional(pos_idx)
                .map(|n| n.typ().clone())
                .or_else(|| fn_type.vargs.as_ref().and_then(|t| t.deref_cloned()));
            let arg_typ = match arg_typ {
                Some(t) => t,
                None => return None,
            };
            let kt = match frozen_or_blocked(&arg_typ, apply_expr, "an argument's") {
                Ok(t) => t,
                Err(b) => return Some(b),
            };
            arg_types.push(kt);
            written_types.push(arg_typ);
            marshal_args.push(MarshalArg::Call(*call_idx));
        }
    }
    if !call_labeled.is_empty() {
        return None;
    }
    let ret_typ = cs.typ().clone();
    let return_type = match frozen_or_blocked(&ret_typ, apply_expr, "its result's") {
        Ok(t) => t,
        Err(b) => return Some(b),
    };
    if !arg_types.iter().all(kernel_abi::crosses_boundary) {
        return None;
    }
    if abi_kind(&return_type).is_none() {
        return None;
    }
    let name: ArcStr = info.name.as_str().into();
    let dispatch = match (effect, fastcall) {
        (crate::Effect::Io(Some(io)), _) => {
            let MarshalArg::Call(i) = marshal_args[io.trigger] else {
                return Some(FusionBlocker {
                    spec: apply_expr.clone(),
                    reason: format_compact!("`{path}`'s trigger is its default"),
                });
            };
            SiteDispatch::Io {
                name,
                f: io.result,
                trigger: io.trigger,
                arg: a.args[i].1.clone(),
                typ: written_types[io.trigger].clone(),
            }
        }
        (_, crate::FastCall::Plain(f)) => SiteDispatch::Fast { name, f },
        (_, crate::FastCall::Typed(f)) => {
            SiteDispatch::Typed { name, f, typ: Gc::new(fn_type.clone()) }
        }
    };
    out.insert(
        apply_expr,
        BuiltinCallSiteInfo { marshal_args, arg_types, return_type, dispatch },
    )
    .err()
}

/// Whether a call through `ft` marshals the arguments `builtin` declares,
/// in its order: an alias whose written type leaves out a defaulted label
/// passes fewer, and the builtin's trigger counts its own.
fn passes_builtin_args(ft: &FnType, builtin: &FnType) -> bool {
    ft.vargs.is_some() == builtin.vargs.is_some()
        && ft.args.len() == builtin.args.len()
        && ft
            .args
            .iter()
            .zip(builtin.args.iter())
            .all(|(a, b)| a.kind.label() == b.kind.label())
}

/// The bare identifier of a single-level path; a kernel reads a `Ref`
/// from a local slot, so a module-qualified path has none.
pub(crate) fn ident_of(path: &ModPath) -> Option<&str> {
    let s: &str = path.0.as_ref();
    let base = netidx_core::path::Path::basename(s)?;
    if netidx_core::path::Path::levels(s) != 1 {
        return None;
    }
    Some(base)
}

/// The constant `Value` of a node, seeing through `ExplicitParens`.
/// `None` for anything that isn't a compile-time-known literal.
pub(crate) fn node_const_value(node: &Node) -> Option<Value> {
    crate::stack::ensure_sufficient(|| node_const_value_inner(node))
}

fn node_const_value_inner(node: &Node) -> Option<Value> {
    match node.view() {
        NodeView::Constant(c) => Some(c.value.clone()),
        NodeView::ExplicitParens(ep) => node_const_value(&ep.n),
        NodeView::Array(a) => const_valarray(&a.n),
        NodeView::ListLit(l) => const_valarray(&l.n).map(|v| match v {
            Value::Array(a) => crate::node::list::from_iter(a.iter().cloned()),
            v => v,
        }),
        NodeView::Tuple(t) => {
            let mut vals = const_values(&t.n)?;
            Some(crate::rep::tuple(vals.drain(..)))
        }
        NodeView::Variant(v) => {
            let mut vals = const_values(&v.n)?;
            Some(crate::rep::make_variant(v.tag.clone(), vals.drain(..)))
        }
        NodeView::Struct(st) => {
            let mut vals = const_values(&st.n)?;
            let fields = st.names.iter().cloned().zip(vals.drain(..));
            Some(crate::rep::structure(fields))
        }
        NodeView::Map(m) => const_map(&m.n),
        _ => None,
    }
}

/// Fold element nodes into a constant `Value::Array` (the runtime shape
/// of array and tuple literals), or `None` if any element isn't constant.
fn const_valarray(elems: &[Node]) -> Option<Value> {
    let mut vals = const_values(elems)?;
    Some(Value::Array(netidx_value::ValArray::from_iter_exact(vals.drain(..))))
}

/// The constant value of each node, or `None` if one isn't constant.
fn const_values(elems: &[Node]) -> Option<LPooled<Vec<Value>>> {
    let mut vals: LPooled<Vec<Value>> = LPooled::take();
    for c in elems.iter() {
        vals.push(node_const_value(c)?);
    }
    Some(vals)
}

/// Fold a map literal's entries (each key, then its value) into a
/// constant `Value::Map`, or `None` if any entry isn't constant.
pub(crate) fn const_map(entries: &[Node]) -> Option<Value> {
    let mut map = netidx_value::Map::new();
    for kv in entries.chunks_exact(2) {
        map.insert_cow(node_const_value(&kv[0])?, node_const_value(&kv[1])?);
    }
    Some(Value::Map(map))
}

// XCR gemini for gemini: [bug/high] `meets_abstract` checks only the output type
// `map_key_holds_abstract(x.typ(), env)` for `NodeView::MapQ` (omitting input
// `m.source.typ()`) and omits `NodeView::FoldQ` completely. For `map::find`,
// `map::find_map`, key-remapped `map::map`/`map::flat_map`, and `map::fold` over
// `Map<AbstractKey, V>` with custom `Eq`/`Ord` (where the callback does not compare
// keys directly), `FusedKernel::update` runs without `with_display_hooks`, causing
// `graphix_walk_keyed` to corrupt merge-join key state and allowing `par_loop::run`
// (`!value_hooks_loaned()`) to fork `Walked::cursor` (`held.range`) using structural
// `Ord` on a custom-`Ord` B-tree. Also, `map_key_holds_abstract` inserts
// `(tr.scope, tr.name)` into `seen` without `tr.params` or pop-on-unwind, so a union
// `[MyMap<i64>, MyMap<AbstractKey>]` skips the second instantiation. Check
// `m.source.typ()` in `NodeView::MapQ`, handle `NodeView::FoldQ(f)` via
// `f.source.typ()`, and track active typedef expansions (including params, or pop on
// return) in `map_key_holds_abstract`. (fc-04)
// 2026-12-10 gemini: Checked map_key_holds_abstract(m.source.typ(), env) in MapQ and
// handled FoldQ in meets_abstract; keyed map_key_holds_abstract cycle set by (scope,
// name, resolved params) with pop-on-unwind; regression tests:
// lang::cr_compiler_fusion::fused_map_ops_with_abstract_keys_install_hooks,
// fusion::lowering::tests::map_key_holds_abstract_checks_distinct_typedef_instantiations.
// 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] Removing `key` from `seen`
// on unwind (added by `fc-04`) turns `map_key_holds_abstract` into an exponential
// O(phi^n) tree walk over union-typedef DAGs, hanging fusion (`--expand` and normal runs)
// on small valid programs without `#[native]` while `--check` completes in ~0.15s.
// Because `key` already includes `(scope, name, resolved_params)` and the walk is
// existential reachability (`any`), keeping visited keys permanently in `seen` handles
// both distinct parametric instantiations and cycles exactly in linear time. Delete
// `seen.remove(&key)` and pass `key` directly to `seen.insert(key)`. probe:
// design/review-2026-12-12/repro/x-xcr-fusion-core-fc04-map-key-abstract-blowup.gx
// 2026-12-13 gemini: map_key_holds_abstract memoizes visited typedef instantiations
// permanently and deduplicates Type::Set DAG nodes via seen_sets; pins
// fusion::lowering::tests::map_key_holds_abstract_is_linear_on_typedef_dag and
// lang::cr_w2d::fc_04_map_key_abstract_typedef_dag_bounded

/// Whether a kernel built from `n`, its callees included, has any node
/// that can dispatch through a core-trait value hook (equality, ordering,
/// map key hashing/ordering, print, cast, or a builtin call) over a type
/// holding an abstract type or `Any`. Carrying an abstract value without
/// dispatching a hook through it does not need the hook loan.
pub(crate) fn meets_abstract(n: &Node, env: &Env) -> bool {
    let mut meets = false;
    fusion::for_each_reachable_node(n, &mut |x| {
        if meets {
            return;
        }
        meets = match x.view() {
            NodeView::Eq(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Ne(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Lt(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Gt(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Lte(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Gte(e) => {
                e.lhs.typ().holds_abstract(env) || e.rhs.typ().holds_abstract(env)
            }
            NodeView::Map(m) => {
                m.n.chunks_exact(2).any(|kv| kv[0].typ().holds_abstract(env))
            }
            NodeView::MapRef(m) => {
                m.key.typ().holds_abstract(env)
                    || map_key_holds_abstract(m.source.typ(), env)
            }
            NodeView::MapQ(m) => {
                map_key_holds_abstract(x.typ(), env)
                    || map_key_holds_abstract(m.source.typ(), env)
            }
            NodeView::FoldQ(f) => map_key_holds_abstract(f.source.typ(), env),
            NodeView::TypeCast(tc) => {
                tc.n.typ().holds_abstract(env) || tc.target.holds_abstract(env)
            }
            NodeView::StringInterpolate(si) => {
                si.args.iter().any(|a| a.typ().holds_abstract(env))
            }
            NodeView::Select(sel) => {
                sel.arg.node.typ().holds_abstract(env)
                    && sel
                        .arms
                        .iter()
                        .any(|(p, _)| pattern_has_literal(&p.structure_predicate))
            }
            NodeView::CallSite(cs) => {
                if matches!(cs.resolved_apply(), Some(ApplyView::Lambda(_))) {
                    false
                } else {
                    let mut hit = cs.typ().holds_abstract(env);
                    if !hit {
                        each_arg_node(cs, &mut |a| {
                            hit |= a.typ().holds_abstract(env);
                        });
                    }
                    hit
                }
            }
            _ => false,
        };
    });
    meets
}

fn pattern_has_literal(pat: &StructPatternNode) -> bool {
    crate::stack::ensure_sufficient(|| match pat {
        StructPatternNode::Literal { .. } => true,
        StructPatternNode::Ignore | StructPatternNode::Bind(_) => false,
        StructPatternNode::Slice { binds, .. }
        | StructPatternNode::Variant { binds, .. } => {
            binds.iter().any(pattern_has_literal)
        }
        StructPatternNode::SlicePrefix { prefix, .. } => {
            prefix.iter().any(pattern_has_literal)
        }
        StructPatternNode::SliceSuffix { suffix, .. } => {
            suffix.iter().any(pattern_has_literal)
        }
        StructPatternNode::Struct { binds, .. } => {
            binds.iter().any(|(_, _, sub)| pattern_has_literal(sub))
        }
        StructPatternNode::Abstract { bind, .. } => pattern_has_literal(bind),
        StructPatternNode::Or { alts } => alts.iter().any(pattern_has_literal),
    })
}

fn map_key_holds_abstract(typ: &Type, env: &Env) -> bool {
    type RefKey = (ModPath, ModPath, SmallVec<[Type; 2]>);
    fn walk(
        t: &Type,
        env: &Env,
        seen_refs: &mut ahash::AHashSet<RefKey>,
        seen_sets: &mut crate::AddrSet,
    ) -> bool {
        crate::stack::ensure_sufficient(|| {
            t.with_deref(|r| match r {
                Some(Type::Map(m)) => m.key.holds_abstract(env),
                Some(Type::Any) => true,
                Some(Type::Set(ms)) => {
                    if !seen_sets.insert(ms.as_ptr() as usize) {
                        return false;
                    }
                    ms.iter().any(|m| walk(m, env, seen_refs, seen_sets))
                }
                Some(Type::Ref(tr)) => {
                    let key: RefKey = (
                        tr.scope.clone(),
                        tr.name.clone(),
                        tr.params.iter().map(Type::resolve_tvars).collect(),
                    );
                    if !seen_refs.insert(key) {
                        return false;
                    }
                    t.lookup_ref_peek(env)
                        .is_ok_and(|inner| walk(&inner, env, seen_refs, seen_sets))
                }
                _ => false,
            })
        })
    }
    walk(typ, env, &mut LPooled::take(), &mut LPooled::take())
}

/// Expand named types to their definitions through composites so
/// `abi_kind`/`freeze_for_abi` can classify a shape env-free. Abstract
/// types are leaves. A recursive expansion is left as-is (the kernel
/// then does not fuse). Truncation only ever de-fuses, so
/// the work budget is small.
pub(crate) fn expand_refs(typ: &Type, env: &Env) -> Type {
    super::TypeMemo::expanded(typ, || {
        let _profile = profile::phase(Phase::ExpandRefs);
        let cx = ResolveCx {
            budget: 2_048,
            size_cap: FUSION_SIZE_CAP,
            ..ResolveCx::default()
        };
        expand_ref_d(typ, env, &cx).unwrap_or_else(|| typ.clone())
    })
}

/// `t`'s kernel ABI form. The freeze expands a named type where it
/// reaches it, sharing a part named twice; only a type it cannot read as
/// written is frozen through [`expand_refs`], whose tree it walks whole.
pub(crate) fn freeze_in_env(t: &Type, env: &Env) -> Option<Type> {
    match try_freeze_for_abi_normalized(t) {
        Ok(t) => Some(t),
        Err(FreezeError::Unsupported) => None,
        Err(FreezeError::NonCanonical | FreezeError::Unresolved) => {
            freeze_for_abi_normalized(&expand_refs(t, env))
        }
    }
}

/// No kernel encodes a type that unfolds past this; resolving further
/// is work the freeze would discard.
pub(crate) const FUSION_SIZE_CAP: u32 = 4_096;

/// Whether `t` unfolds, as a tree, past `cap` nodes. A shared part
/// counts at every place it unfolds but is walked once, so the check is
/// linear in the type's allocations however much it shares.
pub(crate) fn unfolds_past(t: &Type, cap: u32) -> bool {
    fn size(t: &Type, cap: u64, memo: &mut ahash::AHashMap<super::Identity, u64>) -> u64 {
        crate::stack::ensure_sufficient(|| {
            if cap == 0 {
                return 1;
            }
            if let Type::TVar(tv) = t {
                return tv.binding().map_or(1, |b| size(&b, cap, memo));
            }
            let key = match t {
                Type::Abstract { params, .. } => {
                    Some((std::mem::discriminant(t), params.as_ptr() as usize, 0))
                }
                _ => super::identity(t).map(|(key, _)| key),
            };
            if let Some(n) = key.as_ref().and_then(|k| memo.get(k)) {
                return *n;
            }
            let mut n = 1;
            let mut visit = |c: &Type| {
                if n <= cap {
                    n += size(c, cap - n, memo);
                }
            };
            match t {
                Type::Fn(ft) => ft.for_each_part(&mut |c, _| visit(c)),
                t => t.for_each_child(&mut visit),
            }
            if n <= cap
                && let Some(k) = key
            {
                memo.insert(k, n);
            }
            n
        })
    }
    let mut memo = LPooled::take();
    size(t, cap as u64, &mut memo) > cap as u64
}

/// State of one top-level resolve. Refs are interned once to dense indices
/// so path membership, memo dependencies and frame merges are bitset ops.
struct ResolveCx {
    fp: RefCell<TypeFp>,
    /// Index in `refs` of each ref, by [`TypeFp::fp_ref`].
    index: RefCell<LPooled<ahash::AHashMap<u64, SmallVec<[usize; 1]>>>>,
    /// Each ref the walk has met, with its memoized expansions.
    refs: RefCell<LPooled<Vec<RefSlot>>>,
    /// Shared composite subtrees between expansions.
    nodes: RefCell<LPooled<ahash::AHashMap<crate::typ::NormKey, NodeEntry>>>,
    /// Refs currently being expanded on the active path from the root.
    open: RefCell<RefSet>,
    /// `open` refs the current frame consulted; a frame's own ref is
    /// not a dependency on its caller's path.
    consulted: RefCell<RefSet>,
    /// Refs the current frame expanded: a ref on the path would have been
    /// left as it stands there.
    expanded: RefCell<RefSet>,
    /// The current frame's result was truncated and must not be memoized.
    poisoned: Cell<bool>,
    expansions: Cell<u32>,
    budget: u32,
    /// Output nodes so far, tree-wise; a memo hit charges its recorded
    /// size. Past `size_cap` the resolve stops.
    unfolded: Cell<u32>,
    size_cap: u32,
}

impl Default for ResolveCx {
    fn default() -> Self {
        Self {
            fp: Default::default(),
            index: Default::default(),
            refs: Default::default(),
            nodes: Default::default(),
            open: Default::default(),
            consulted: Default::default(),
            expanded: Default::default(),
            poisoned: Default::default(),
            expansions: Default::default(),
            budget: 65_536,
            unfolded: Default::default(),
            size_cap: u32::MAX,
        }
    }
}

struct RefSlot {
    key: Gc<TypeRef>,
    /// Whether `key`'s parameters are TVar-free (an unbound cell compares
    /// equal to any other, so only closed keys can be memoized across sites).
    closed: bool,
    memo: SmallVec<[MemoEntry; 1]>,
}

struct NodeEntry {
    /// The key's owner: the key is its address.
    _key: Type,
    deps: RefSet,
    expanded: RefSet,
    resolved: Option<Type>,
    size: u32,
}

struct FrameResult {
    deps: RefSet,
    expanded: RefSet,
    poisoned: bool,
    size: u32,
}

struct MemoEntry {
    deps: RefSet,
    expanded: RefSet,
    /// `None` when nothing beneath the ref resolved: the ref stays opaque.
    resolved: Option<Type>,
    /// Tree-wise node count of `resolved`, charged on every hit.
    size: u32,
}

impl std::fmt::Debug for MemoEntry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "MemoEntry(size {})", self.size)
    }
}

impl ResolveCx {
    /// Intern `tr` to a dense index and return `(id, closed)`.
    fn intern(&self, tr: &Gc<TypeRef>, env: &Env) -> (usize, bool) {
        let (fp, closed) = self.fp.borrow_mut().fp_ref_in(tr, Some(env));
        let index = self.index.borrow();
        if let Some(bucket) = index.get(&fp) {
            let refs = self.refs.borrow();
            if let Some(&r) =
                bucket.iter().find(|&&r| refs[r].key.eq_with_defs_in(tr, env))
            {
                return (r, refs[r].closed);
            }
        }
        drop(index);
        let mut refs = self.refs.borrow_mut();
        let r = refs.len();
        refs.push(RefSlot { key: tr.clone(), closed, memo: SmallVec::new() });
        self.index.borrow_mut().entry(fp).or_default().push(r);
        (r, closed)
    }

    /// Record that the current frame's result depends on `r` being on
    /// the path.
    fn consult(&self, r: usize) {
        self.consulted.borrow_mut().insert(r);
    }

    /// Whether an entry with these dependencies and expansions reads the
    /// same on `open`'s path: every dependency is on it and no expansion is.
    fn holds(deps: &RefSet, expanded: &RefSet, open: &RefSet) -> bool {
        deps.is_subset_of(open) && expanded.is_disjoint(open)
    }

    fn lookup(&self, r: usize) -> Option<Option<Type>> {
        let open = self.open.borrow();
        let refs = self.refs.borrow();
        let e = refs[r].memo.iter().find(|e| Self::holds(&e.deps, &e.expanded, &open))?;
        self.count_nodes(e.size);
        self.consulted.borrow_mut().union_with(&e.deps);
        let mut exp = self.expanded.borrow_mut();
        exp.union_with(&e.expanded);
        exp.insert(r);
        Some(e.resolved.clone())
    }

    /// Count `n` output nodes against the size cap; `false` once past it.
    fn count_nodes(&self, n: u32) -> bool {
        let total = self.unfolded.get().saturating_add(n);
        self.unfolded.set(total);
        if total > self.size_cap {
            self.poisoned.set(true);
            return false;
        }
        true
    }

    /// `Some(result)` when `key` has an entry whose dependencies are all
    /// on the current path; charges its size and re-registers them.
    fn node_lookup(&self, key: &crate::typ::NormKey) -> Option<Option<Type>> {
        let open = self.open.borrow();
        let nodes = self.nodes.borrow();
        let e = nodes.get(key)?;
        if !Self::holds(&e.deps, &e.expanded, &open) {
            return None;
        }
        self.count_nodes(e.size);
        self.consulted.borrow_mut().union_with(&e.deps);
        self.expanded.borrow_mut().union_with(&e.expanded);
        Some(e.resolved.clone())
    }

    /// Run `f` as a tracked frame, returning what it consulted, whether
    /// it was truncated and its output size; merges both into the
    /// enclosing frame.
    fn node_frame<R>(&self, f: impl FnOnce(&Self) -> R) -> (R, FrameResult) {
        let saved_consulted = std::mem::take(&mut *self.consulted.borrow_mut());
        let saved_expanded = std::mem::take(&mut *self.expanded.borrow_mut());
        let saved_poisoned = self.poisoned.replace(false);
        let before = self.unfolded.get();
        let r = f(self);
        let delta = std::mem::replace(&mut *self.consulted.borrow_mut(), saved_consulted);
        let expanded =
            std::mem::replace(&mut *self.expanded.borrow_mut(), saved_expanded);
        let poisoned = self.poisoned.get();
        let size = self.unfolded.get() - before;
        self.consulted.borrow_mut().union_with(&delta);
        self.expanded.borrow_mut().union_with(&expanded);
        self.poisoned.set(saved_poisoned || poisoned);
        (r, FrameResult { deps: delta, expanded, poisoned, size })
    }

    /// Charge one expansion against the budget; `false` when exhausted.
    fn charge(&self) -> bool {
        let n = self.expansions.get();
        if n >= self.budget {
            if n == self.budget {
                self.expansions.set(n + 1);
                log::warn!(
                    "expand_refs: expansion budget ({}) exhausted — \
                     leaving the remainder opaque",
                    self.budget
                );
            }
            self.poisoned.set(true);
            return false;
        }
        self.expansions.set(n + 1);
        true
    }

    /// Run `f` as one expansion frame; memoize an untruncated result
    /// against the refs it consulted when `memoize`.
    fn expand(
        &self,
        r: usize,
        closed: bool,
        memoize: bool,
        f: impl FnOnce() -> Option<Type>,
    ) -> Option<Type> {
        let saved_consulted = std::mem::take(&mut *self.consulted.borrow_mut());
        let saved_expanded = std::mem::take(&mut *self.expanded.borrow_mut());
        let saved_poisoned = self.poisoned.replace(false);
        let unfolded_before = self.unfolded.get();
        self.open.borrow_mut().insert(r);
        let resolved = f();
        self.open.borrow_mut().remove(r);
        let mut deps =
            std::mem::replace(&mut *self.consulted.borrow_mut(), saved_consulted);
        let expanded =
            std::mem::replace(&mut *self.expanded.borrow_mut(), saved_expanded);
        let poisoned = self.poisoned.get();
        deps.remove(r);
        self.consulted.borrow_mut().union_with(&deps);
        {
            let mut cur_exp = self.expanded.borrow_mut();
            cur_exp.insert(r);
            cur_exp.union_with(&expanded);
        }
        if memoize && !poisoned && closed {
            let entry = MemoEntry {
                deps,
                expanded,
                resolved: resolved.clone(),
                size: self.unfolded.get() - unfolded_before,
            };
            self.refs.borrow_mut()[r].memo.push(entry);
        }
        self.poisoned.set(saved_poisoned || poisoned);
        resolved
    }
}

/// `None` when nothing beneath resolved (the caller keeps the original)
/// or the resolve was truncated (`cx.poisoned` set).
fn expand_ref_d(typ: &Type, env: &Env, cx: &ResolveCx) -> Option<Type> {
    crate::stack::ensure_sufficient(|| expand_ref_d_inner(typ, env, cx))
}

fn expand_ref_d_inner(typ: &Type, env: &Env, cx: &ResolveCx) -> Option<Type> {
    if !cx.count_nodes(1) {
        return None;
    }
    let nkey = crate::typ::norm_key(typ);
    if let Some(k) = &nkey
        && let Some(hit) = cx.node_lookup(k)
    {
        return hit;
    }
    let (r, frame) = cx.node_frame(|cx| expand_ref_node(typ, env, cx));
    if let Some(k) = nkey
        && !frame.poisoned
    {
        cx.nodes.borrow_mut().insert(
            k,
            NodeEntry {
                _key: typ.clone(),
                deps: frame.deps,
                expanded: frame.expanded,
                resolved: r.clone(),
                size: frame.size,
            },
        );
    }
    r
}

fn expand_ref_node(typ: &Type, env: &Env, cx: &ResolveCx) -> Option<Type> {
    match typ {
        // The inner type is cloned out so the tvar's read guard is not
        // held across `lookup_ref`'s lock acquisitions (a deadlock under
        // concurrent compiles). A deref is not an expansion: `open`
        // passes through.
        Type::TVar(_) => match typ.deref_cloned() {
            Some(t) => Some(expand_ref_d(&t, env, cx).unwrap_or(t)),
            None => None,
        },
        Type::Ref(tr) => {
            let (r, closed) = cx.intern(tr, env);
            if cx.open.borrow().contains(r) {
                cx.consult(r);
                return None;
            }
            if let Some(t) = cx.lookup(r) {
                return t;
            }
            if !cx.charge() {
                return None;
            }
            match typ.lookup_ref(env) {
                Ok(resolved) => cx.expand(r, closed, true, || {
                    Some(expand_ref_d(&resolved, env, cx).unwrap_or(resolved))
                }),
                _ => None,
            }
        }
        Type::Abstract { .. } => None,
        t => t.cow_children(&mut |c| expand_ref_d(c, env, cx)),
    }
}

/// One `?`/`$` site's catch coverage in [`BodyPrint`]: either unhandled
/// or routed to `(handler, handler_top)` under `own_top`, matching
/// `KernelConst::QopSite` and `FusedKernel::update`'s redirect lookup.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum QopCover {
    Unhandled,
    Handled { handler: BindId, handler_top: ExprId, own_top: ExprId },
}

/// The catch-coverage fingerprint of a lambda instance's body: each
/// `?`/`$` site's resolved handler and raise top in walk order. Part of
/// the kernel cache key, because a kernel bakes its handler and `own_top`
/// ids into its deliver sites and links the callee kernels built with
/// theirs.
pub(crate) type QopCoverage = SmallVec<[QopCover; 4]>;

/// Handler coverage normalized by order of first appearance for
/// [`crate::fusion::BoundKey`].
pub(crate) type BoundQopCoverage = SmallVec<[u64; 4]>;

/// The lambda-resolution fingerprint of a lambda instance's body: per
/// statically-resolved call site, the callee's definition and that of
/// each fn-typed argument forwarded (`u64::MAX` when unresolvable). Part
/// of the kernel cache key, because a kernel bakes those resolutions as
/// CLIF calls.
pub(crate) type FnResolutions = SmallVec<[u64; 4]>;

/// DAG-shared body fingerprint for [`crate::fusion::KernelCacheKey`]:
/// one instance's own emitted Qop coverage and direct fn resolutions,
/// plus shared references to each statically-resolved callee's
/// fingerprint. Comparing two prints short-circuits on `Arc::ptr_eq`.
#[derive(Debug, Clone)]
pub(crate) struct BodyPrint(Arc<BodyPrintNode>);

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
struct BodyPrintNode {
    coverage: QopCoverage,
    resolutions: FnResolutions,
    callees: SmallVec<[BodyPrint; 4]>,
}

impl BodyPrint {
    pub(crate) fn new(
        coverage: QopCoverage,
        resolutions: FnResolutions,
        callees: SmallVec<[BodyPrint; 4]>,
    ) -> Self {
        Self(Arc::new(BodyPrintNode { coverage, resolutions, callees }))
    }

    #[cfg(test)]
    pub(crate) fn from_parts(coverage: QopCoverage, resolutions: FnResolutions) -> Self {
        Self::new(coverage, resolutions, SmallVec::new())
    }

    /// Visit every resolved definition id (`!= u64::MAX`) across this
    /// print and its callees, each shared node once.
    pub(crate) fn for_each_resolution(&self, f: &mut impl FnMut(u64)) {
        fn walk(
            node: &BodyPrintNode,
            seen: &mut crate::AddrSet,
            f: &mut impl FnMut(u64),
        ) {
            if !seen.insert(node as *const BodyPrintNode as usize) {
                return;
            }
            crate::stack::ensure_sufficient(|| {
                for &r in &node.resolutions {
                    if r != u64::MAX {
                        f(r);
                    }
                }
                for c in &node.callees {
                    walk(&c.0, seen, f);
                }
            })
        }
        walk(&self.0, &mut LPooled::take(), f);
    }

    /// Whether any resolved definition id across this print or its
    /// callees satisfies `pred`, visiting each shared node once.
    pub(crate) fn any_resolution(&self, pred: &mut impl FnMut(u64) -> bool) -> bool {
        fn walk(
            node: &BodyPrintNode,
            seen: &mut crate::AddrSet,
            pred: &mut impl FnMut(u64) -> bool,
        ) -> bool {
            if !seen.insert(node as *const BodyPrintNode as usize) {
                return false;
            }
            crate::stack::ensure_sufficient(|| {
                node.resolutions.iter().any(|&r| r != u64::MAX && pred(r))
                    || node.callees.iter().any(|c| walk(&c.0, seen, pred))
            })
        }
        walk(&self.0, &mut LPooled::take(), pred)
    }

    /// Visit every handled `?` site `(handler, handler_top, own_top)`
    /// across this print and its callees, each shared node once.
    pub(crate) fn for_each_handler(&self, f: &mut impl FnMut(BindId, ExprId, ExprId)) {
        fn walk(
            node: &BodyPrintNode,
            seen: &mut crate::AddrSet,
            f: &mut impl FnMut(BindId, ExprId, ExprId),
        ) {
            if !seen.insert(node as *const BodyPrintNode as usize) {
                return;
            }
            crate::stack::ensure_sufficient(|| {
                for &c in &node.coverage {
                    if let QopCover::Handled { handler, handler_top, own_top } = c {
                        f(handler, handler_top, own_top);
                    }
                }
                for c in &node.callees {
                    walk(&c.0, seen, f);
                }
            })
        }
        walk(&self.0, &mut LPooled::take(), f);
    }

    /// Whether any handled `?` site `(handler, handler_top, own_top)`
    /// across this print or its callees satisfies `pred`, visiting each
    /// shared node once.
    pub(crate) fn any_handler(
        &self,
        pred: &mut impl FnMut(BindId, ExprId, ExprId) -> bool,
    ) -> bool {
        fn walk(
            node: &BodyPrintNode,
            seen: &mut crate::AddrSet,
            pred: &mut impl FnMut(BindId, ExprId, ExprId) -> bool,
        ) -> bool {
            if !seen.insert(node as *const BodyPrintNode as usize) {
                return false;
            }
            crate::stack::ensure_sufficient(|| {
                node.coverage.iter().any(|&c| match c {
                    QopCover::Handled { handler, handler_top, own_top } => {
                        pred(handler, handler_top, own_top)
                    }
                    QopCover::Unhandled => false,
                }) || node.callees.iter().any(|c| walk(&c.0, seen, pred))
            })
        }
        walk(&self.0, &mut LPooled::take(), pred)
    }
}

impl PartialEq for BodyPrint {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
            || crate::stack::ensure_sufficient(|| self.0 == other.0)
    }
}

impl Eq for BodyPrint {}

impl PartialOrd for BodyPrint {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for BodyPrint {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        if Arc::ptr_eq(&self.0, &other.0) {
            std::cmp::Ordering::Equal
        } else {
            crate::stack::ensure_sufficient(|| self.0.cmp(&other.0))
        }
    }
}

fn fn_arg_lambda_id(a: &Node, ec: &CompileCtx) -> Option<LambdaId> {
    match a.view() {
        NodeView::Lambda(l) => l.lambda_id(),
        NodeView::Ref(r) => ec
            .bind_to_lambda
            .get(&r.id)
            .and_then(|v| v.downcast_ref::<LambdaDef>().map(|d| d.id))
            // A forwarded fn formal's `bind_to_lambda` entry is gone by
            // fingerprint time; the snapshot keeps it.
            .or_else(|| ec.fn_forward_resolutions.get(&r.id).copied()),
        _ => None,
    }
}

/// Walk only `body`'s own emitted nodes (not its statically called
/// bodies), returning its own Qop coverage, direct fn resolutions, and
/// deduplicated direct callee instances so `FusionCtx::fingerprint` can
/// build a DAG-shared [`BodyPrint`] in one pass per body.
pub(crate) fn body_own_fingerprint<'a>(
    body: &'a Node,
    ec: &CompileCtx,
) -> (QopCoverage, FnResolutions, SmallVec<[&'a GXLambda; 4]>) {
    let mut cov = QopCoverage::new();
    let mut res = FnResolutions::new();
    let mut callees: SmallVec<[&'a GXLambda; 4]> = SmallVec::new();
    fusion::for_each_emitted_node(body, &mut |n| match n.view() {
        // XCR gemini for gemini: [bug/critical] `body_own_fingerprint` records only
        // `q.handler().map(|h| h.id())` (`(handler_bind, handler_top)`) in
        // `QopCoverage` and omits `own_top` (`q.raise_site()`), even though
        // `Qop::emit_clif` bakes `QopSite { handler, own_top, .. }` into
        // `KernelConst::QopSite` and `FusedKernel::update` matches `self.redirects` by
        // both `handler` and `own_top`. Across multi-input compilations sharing an
        // outer `catch` (such as REPL inputs or embedder `compile()` calls), a cached
        // callee compiled under `(H1, T1)` is reused by a dynamically bound wrapper
        // prototype at `(H1, T2)` while `RegionPrint` records `(H1, T2)`; when a later
        // slot binds that wrapper under inner `catch` `(H2, T3)`, `share::reuse`'s
        // redirect `((H1, T2), (H2, T3))` misses `site.own_top == T1` and silently
        // delivers `T3`'s error to the wrong handler `H1` instead of `H2`. Match
        // `q.raise_site()` in `body_own_fingerprint` and include `own_top.inner()`
        // alongside `(bind.inner(), handler_top.inner())` in `QopCoverage`. probe:
        // design/review-2026-12-12/repro/f-jit-qop-own-top-redirect.sh (f-jit-02)
        // 2026-12-13 gemini: QopCover::Handled records own_top in body_own_fingerprint
        // and BoundQopCoverage; pins
        // fusion::lowering::tests::body_print_distinguishes_own_top_and_visits_handlers
        // and lang::cr_w2d::f_jit_02_qop_own_top_redirect
        NodeView::Qop(q) if q.raises() => match q.raise_site() {
            Some((h, own_top)) => {
                let (handler, handler_top) = h.id();
                cov.push(QopCover::Handled { handler, handler_top, own_top });
            }
            None => cov.push(QopCover::Unhandled),
        },
        NodeView::CallSite(cs) => {
            let Some(ApplyView::Lambda(callee)) = cs.resolved_apply() else {
                return;
            };
            res.push(callee.id().inner());
            if !callees.iter().any(|c| c.instance_id() == callee.instance_id()) {
                callees.push(callee);
            }
            each_arg_node(cs, &mut |a: &Node| {
                if !a.typ().is_function(&ec.env) {
                    return;
                }
                res.push(fn_arg_lambda_id(a, ec).map_or(u64::MAX, |id| id.inner()));
            });
        }
        _ => (),
    });
    (cov, res, callees)
}

/// Resolved enclosing instance signatures of `def` (a type written in
/// the body may name their type variables).
pub(crate) fn def_enclosing(def: &LambdaDef, env: &Env) -> Box<[crate::typ::DefFnType]> {
    match &def.origin {
        DefOrigin::Source { data, .. } => data
            .get()
            .map(|d| {
                d.enclosing
                    .instances
                    .iter()
                    .map(|t| crate::typ::DefFnType::resolve(t, env))
                    .collect()
            })
            .unwrap_or_default(),
        DefOrigin::Runtime(_) => Box::default(),
    }
}

/// Resolved enclosing instance signatures of the lambda definition `id`.
pub(crate) fn callee_enclosing(
    id: LambdaId,
    ec: &CompileCtx,
) -> Box<[crate::typ::DefFnType]> {
    ec.lambda_defs
        .get(&id)
        .and_then(|v| v.downcast_ref::<LambdaDef>())
        .map(|d| def_enclosing(d, &ec.env))
        .unwrap_or_default()
}

/// One statically-resolved callee or forwarded function-typed argument
/// in a run-time bound instance's body fingerprint ([`BoundResolutions`]):
/// its lambda source identity, its enclosing instance signatures, and
/// its resolved type at the call site.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum BoundResolution {
    Callee {
        source: u64,
        enclosing: Box<[crate::typ::DefFnType]>,
        typ: crate::typ::DefFnType,
    },
    Arg {
        source: u64,
        enclosing: Box<[crate::typ::DefFnType]>,
        typ: crate::typ::DefType,
    },
}

impl BoundResolution {
    pub(crate) fn enclosing(&self) -> &[crate::typ::DefFnType] {
        match self {
            Self::Callee { enclosing, .. } | Self::Arg { enclosing, .. } => enclosing,
        }
    }
}

pub(crate) type BoundResolutions = SmallVec<[BoundResolution; 4]>;

/// Fingerprint `body` by source identity (a definition by its lambda
/// expression, its enclosing instance signatures and resolved type, and a
/// handler by order of first appearance), also collecting every external
/// statically resolved `LambdaId` (callees and forwarded fn args not
/// defined within `body`) that lives in `ec.lambda_defs` so
/// `BoundKernels` can evict entries whose callees have been deleted.
pub(crate) fn body_fingerprint_bound(
    body: &Node,
    ec: &CompileCtx,
    exclude: LambdaId,
) -> (BoundQopCoverage, BoundResolutions, SmallVec<[LambdaId; 2]>) {
    let mut cov = BoundQopCoverage::new();
    let mut res = BoundResolutions::new();
    let mut callees: SmallVec<[LambdaId; 2]> = SmallVec::new();
    let mut own_lambdas: LPooled<IntSet<u64>> = LPooled::take();
    let mut handlers: LPooled<Vec<(BindId, ExprId, ExprId)>> = LPooled::take();
    let def_info = |id: LambdaId| {
        ec.lambda_defs
            .get(&id)
            .and_then(|v| v.downcast_ref::<LambdaDef>())
            .map_or((u64::MAX, Box::default()), |d| {
                (d.source.inner(), def_enclosing(d, &ec.env))
            })
    };
    fusion::for_each_reachable_node(body, &mut |n| match n.view() {
        NodeView::Lambda(l) => {
            if let Some(id) = l.lambda_id() {
                own_lambdas.insert(id.inner());
            }
        }
        NodeView::Qop(q) if q.raises() => match q.raise_site() {
            Some((h, own_top)) => {
                let (handler, handler_top) = h.id();
                let key = (handler, handler_top, own_top);
                let first =
                    handlers.iter().position(|k| *k == key).unwrap_or_else(|| {
                        handlers.push(key);
                        handlers.len() - 1
                    });
                cov.push(first as u64)
            }
            None => cov.push(u64::MAX),
        },
        NodeView::CallSite(cs) => {
            let (callee_id, callee_typ) = match cs.resolved_apply() {
                Some(ApplyView::Lambda(callee)) => (
                    callee.id(),
                    crate::typ::DefFnType::resolve(
                        cs.resolved_ftype().unwrap_or_else(|| callee.typ()),
                        &ec.env,
                    ),
                ),
                _ => match cs.deferred_collection(ec).and_then(|v| {
                    let d = v.downcast_ref::<LambdaDef>()?;
                    Some((
                        d.id,
                        crate::typ::DefFnType::resolve(
                            cs.ftype().unwrap_or(&d.typ),
                            &ec.env,
                        ),
                    ))
                }) {
                    Some(pair) => {
                        // A deferred collection has not yet built its callback body,
                        // so any `?` inside that callback will resolve against this
                        // site's dynamic catch handler on materialization.
                        match cs.raise_handler() {
                            Some((h, own_top)) => {
                                let (handler, handler_top) = h.id();
                                let key = (handler, handler_top, own_top);
                                let first = handlers
                                    .iter()
                                    .position(|k| *k == key)
                                    .unwrap_or_else(|| {
                                        handlers.push(key);
                                        handlers.len() - 1
                                    });
                                cov.push(first as u64);
                            }
                            None => cov.push(u64::MAX),
                        }
                        pair
                    }
                    None => return,
                },
            };
            if !callees.contains(&callee_id) {
                callees.push(callee_id);
            }
            let (source, enclosing) = def_info(callee_id);
            res.push(BoundResolution::Callee { source, enclosing, typ: callee_typ });
            each_arg_node(cs, &mut |a: &Node| {
                if !a.typ().is_function(&ec.env) {
                    return;
                }
                let id = fn_arg_lambda_id(a, ec);
                if let Some(id) = id
                    && !callees.contains(&id)
                {
                    callees.push(id);
                }
                let (source, enclosing) = id.map_or((u64::MAX, Box::default()), def_info);
                res.push(BoundResolution::Arg {
                    source,
                    enclosing,
                    typ: crate::typ::DefType::resolve(a.typ(), &ec.env),
                });
            });
        }
        _ => (),
    });
    callees.retain(|id| {
        *id != exclude
            && !own_lambdas.contains(&id.inner())
            && ec.lambda_defs.contains_key(id)
    });
    (cov, res, callees)
}

/// Visit a call site's arg nodes in source order.
fn each_arg_node(cs: &CallSite, f: &mut impl FnMut(&Node)) {
    let mut pos = 0usize;
    for (label, _) in cs.spec_args().clone().iter() {
        let n = match label {
            Some(name) => cs.arg_named(name),
            None => {
                let n = cs.arg_positional(pos);
                pos += 1;
                n
            }
        };
        if let Some(n) = n {
            f(n)
        }
    }
}

/// Per formal: is it passed unchanged (a `Ref` to its own binding) by
/// every self-call the body emits? Such a formal needs no rebind slot.
/// Vacuously true with no self-calls; a destructured formal is never
/// invariant.
pub(crate) fn invariant_formals(
    g: &GXLambda,
    self_bind: Option<BindId>,
) -> SmallVec<[bool; 8]> {
    let ids: SmallVec<[Option<BindId>; 8]> =
        g.args().iter().map(|p| p.single_bind_id()).collect();
    let mut inv: SmallVec<[bool; 8]> = ids.iter().map(|id| id.is_some()).collect();
    let Some(sb) = self_bind else { return inv };
    for_each_self_call(g.body(), sb, &mut |cs| {
        for i in 0..inv.len() {
            if !inv[i] {
                continue;
            }
            let arg = formal_arg(cs, g.typ(), i);
            let keep = matches!(
                (ids[i], arg),
                (Some(fid), Some(a))
                    if matches!(a.view(), NodeView::Ref(r) if r.id == fid)
            );
            if !keep {
                inv[i] = false;
            }
        }
    });
    inv
}

/// Each self-call through `self_bind` the body emits: a call naming it,
/// and the prototype call of a loop whose callback is its bare name
/// (`CallSite::recursion_callback`), which each slot makes.
fn for_each_self_call<'a>(
    body: &'a Node,
    self_bind: BindId,
    f: &mut dyn FnMut(&'a CallSite),
) {
    fusion::for_each_emitted_node(body, &mut |n| {
        let NodeView::CallSite(cs) = n.view() else { return };
        match cs.recursion_callback() {
            Some((call, name)) if name == self_bind => f(call),
            _ if matches!(cs.fnode().view(), NodeView::Ref(r) if r.id == self_bind) => {
                f(cs)
            }
            _ => (),
        }
    })
}

/// The argument a call passes formal `i` of `ftype`: a labeled one by
/// its name, a positional one by its place among the positionals.
pub(crate) fn formal_arg<'a>(
    cs: &'a CallSite,
    ftype: &FnType,
    i: usize,
) -> Option<&'a Node> {
    match &ftype.args.get(i)?.kind {
        FnArgKind::Labeled { name, .. } => cs.arg_named(name),
        FnArgKind::Positional { .. } => {
            let positional =
                |a: &&FnArgType| matches!(a.kind, FnArgKind::Positional { .. });
            cs.arg_positional(ftype.args[..i].iter().filter(positional).count())
        }
    }
}

/// `g`'s own ids for the formal parameters of `kernel`, which may have
/// been built for another instance of `g`'s definition: each pair the
/// kernel's id and `g`'s where they differ.
pub(crate) fn rebound_formals(
    g: &GXLambda,
    kernel: &KernelSig,
) -> SmallVec<[(BindId, BindId); 4]> {
    let formals =
        (0..g.typ().args.len()).filter(|i| !kernel.skipped_args.contains(&(*i as u32)));
    formals
        .zip(kernel.params.iter())
        .filter_map(|(i, p)| {
            let (old, new) = (p.bind_id?, g.args().get(i)?.single_bind_id()?);
            (old != new).then_some((old, new))
        })
        .collect()
}

/// Why a lambda has no kernel; its call sites node-walk.
pub(crate) type Refusal = CompactString;

/// Build, or fetch from the emission cache (`FusionCtx::kernel`,
/// `FusionCtx::cache_kernel`), the kernel for the lambda `g` at the call
/// site's resolved type. Signature derivation only: the body is validated
/// by the compile attempt. `kernel_name` labels a fresh kernel's symbols.
pub(crate) fn build_lambda_kernel(
    g: &GXLambda,
    site_ftype: &FnType,
    kernel_name: &ArcStr,
    ec: &CompileCtx,
    region_inputs: &nohash::IntMap<BindId, u32>,
    region_id: u64,
    reads: &mut ReadsMemo,
) -> Result<triomphe::Arc<CachedKernel>, Refusal> {
    // The key is the site's type, not `g.typ()`: the instance shares
    // tvar cells with the def, so `g.typ()` reports whichever
    // monomorphization unified first.
    let self_bind = g.self_bind();
    let lambda_reads = external_reads(g, ec, region_inputs, reads);
    let region_layout = region_layout_of(
        lambda_reads.transitive_region.as_deref(),
        self_bind,
        region_inputs,
        region_id,
    );
    // XCR gemini for gemini: [bug/critical] `build_lambda_kernel` keys `KernelCacheKey`
    // by `site_ftype.resolve_tvars()`, leaving `Type::Ref` unexpanded while
    // `TypeRef::Eq`/`Ord`/`Hash` deliberately ignore `TypeRef::resolved` and compare
    // only `(scope, name, params)`; `BoundKey::of`, `def_enclosing`,
    // `body_fingerprint_bound`, `RegionPrint::of` (`CalleePrint`), and
    // `instance_agrees` share the same unexpanded `Type::Ref` equality/ordering flaw.
    // When a dynamic module reloads at the same `ModPath` redefining a local alias
    // `type T` (e.g. `string` then `i64`), or when REPL `CFlag::ReplaceImports` rebinds
    // an alias (`use core::Pos as T` then `use core::Number as T`), a later call to a
    // persistent polymorphic function collides in `Emission::caches.kernels` before
    // `formal_slots` and invokes the old ABI's compiled code on the new type, causing
    // immediate `SIGABRT` misaligned pointer dereference, `SIGSEGV`, or silent value
    // corruption. Key fusion caches and compare `instance_agrees` on expanded/frozen
    // types (or assign a monotonic `atomic_id!` `TypeDefId` to `ResolvedRef` with
    // eviction, since pointer-based `def_key()` can be reused after dynamic retirement)
    // so distinct definitions never collide. probe:
    // design/review-2026-12-12/repro/f-jit-typeref-abi-segfault.gx (f-jit-01)
    // 2026-12-13 gemini: Introduced monotonic TypeDefId, definition-aware RefCmp
    // comparison, and DefType/DefFnType/DefSlice wrappers across KernelCacheKey,
    // BoundKey, BoundResolution, def_enclosing, callee_enclosing, CalleePrint,
    // TypeMemo, and instance_agrees; pin: graphix-tests
    // lang::modules::dynamic_reload_redefining_type_does_not_collide_in_jit_kernel_cache.
    let resolved_typ =
        triomphe::Arc::new(crate::typ::DefFnType::resolve(site_ftype, &ec.env));
    let print = ec.fusion.fingerprint(g, ec);
    let key = (g.id(), resolved_typ, print, region_layout);
    if let Some(cached) = ec.fusion.kernel(&key) {
        return Ok(cached);
    }
    let mut discovery = BuiltinCallDiscovery::default();
    walk_node_for_builtin_calls(g.body(), ec, &mut discovery)
        .map_err(|b| format_compact!("its body: {}", b.reason))?;
    instance_agrees(g, &key.1, ec)?;
    let mut formals = formal_slots(g, self_bind, ec)?;
    let mut captures = capture_slots(&lambda_reads.local, self_bind, ec)?;
    let region_captures =
        region_capture_slots(&lambda_reads.direct_region, self_bind, ec, region_inputs)?;
    let transitive_region_slots = transitive_slots_of(
        lambda_reads.transitive_region.as_deref(),
        self_bind,
        region_inputs,
    );
    let return_type = freeze_in_env(&g.typ().rtype, &ec.env)
        .ok_or("its return type has no kernel encoding")?;
    if matches!(abi_kind(&return_type), Some(AbiKind::Unit)) {
        return Err("it returns no value".into());
    }
    let self_call = self_bind;
    // Defense in depth behind static instance checking: a self-call
    // feeding a formal a differently-shaped value would marshal it under
    // the wrong ABI.
    if let Some(sb) = self_call
        && !self_calls_abi_consistent(g, sb, &formals.by_position, &return_type, ec)
    {
        return Err(
            "a self-call passes a formal or expects a return of another shape".into()
        );
    }
    let mut arg_types = std::mem::take(&mut formals.arg_types);
    let mut params = std::mem::take(&mut formals.params);
    let mut capture_slots = Vec::with_capacity(captures.len());
    for (cap, kind) in captures.drain(..) {
        params.push(KernelParam {
            name: cap.name.clone(),
            kind,
            bind_id: Some(cap.bind_id),
        });
        arg_types.push(cap.typ.clone());
        capture_slots.push(cap);
    }
    let mut sig = fusion::sig_from_params(kernel_name.clone(), params, return_type);
    sig.has_tail_loop = g.tail_loop();
    sig.skipped_args = formals.skipped;
    sig.tail_invariant = formals.tail_invariant;
    if crate::dbgenv::graphix_dbg_kernels() {
        crate::format_with_flags(PrintFlag::DerefTVars, || {
            eprintln!(
                "KERNEL BUILT {kernel_name}: ret={} kind={:?}",
                sig.return_type,
                abi_kind(&sig.return_type)
            );
            Ok::<_, anyhow::Error>(())
        })
        .unwrap();
    }
    let cached = triomphe::Arc::new(CachedKernel {
        kernel: triomphe::Arc::new(sig),
        arg_types,
        captures: capture_slots,
        region_captures,
        transitive_region_slots,
        self_call,
        apply_sites: discovery.apply_sites,
    });
    let abstract_ids = fusion::fn_abstract_ids(&key.1, &ec.env);
    ec.fusion.cache_kernel(key, cached.clone(), abstract_ids);
    Ok(cached)
}

/// Emission reads the instance's node types, so an instance that
/// disagrees with the site would emit a kernel whose CLIF types
/// mismatch the call. Constraint lists differ benignly; compare only
/// args, vargs and return.
fn instance_agrees(g: &GXLambda, site: &FnType, ec: &CompileCtx) -> Result<(), Refusal> {
    let gt = g.typ().resolve_tvars();
    let args_agree = gt.args.len() == site.args.len()
        && gt.args.iter().zip(site.args.iter()).all(|(a, b)| {
            // An fn-typed arg is never a value slot and is keyed by
            // `FnResolutions`; its `throws` differs benignly here.
            let (af, bf) = (a.typ.is_function(&ec.env), b.typ.is_function(&ec.env));
            if af || bf { af && bf } else { a.typ.eq_with_defs_in(&b.typ, &ec.env) }
        });
    let vargs_agree = match (&gt.vargs, &site.vargs) {
        (None, None) => true,
        (Some(a), Some(b)) => a.eq_with_defs_in(b, &ec.env),
        _ => false,
    };
    if !args_agree || !vargs_agree || !gt.rtype.eq_with_defs_in(&site.rtype, &ec.env) {
        return Err(format_compact!(
            "the instance's type {gt} disagrees with the site's {site}"
        ));
    }
    Ok(())
}

/// A lambda's formals as kernel params.
struct FormalSlots {
    params: Vec<KernelParam>,
    /// Each param's frozen type.
    arg_types: Vec<Type>,
    /// `(formal position, frozen slot type)` per param.
    by_position: SmallVec<[(usize, Type); 8]>,
    /// Formal positions with no slot (see `KernelSig::skipped_args`).
    skipped: Vec<u32>,
    /// Formal positions every self-call forwards unchanged.
    tail_invariant: Vec<u32>,
}

/// Slots carry the formal's BindId because a declared fn type's
/// parameter names may differ from the lambda literal's own; body
/// `Ref`s resolve by id first.
fn formal_slots(
    g: &GXLambda,
    self_bind: Option<BindId>,
    ec: &CompileCtx,
) -> Result<FormalSlots, Refusal> {
    let inv = invariant_formals(g, self_bind);
    let mut out = FormalSlots {
        params: Vec::new(),
        arg_types: Vec::new(),
        by_position: SmallVec::new(),
        skipped: Vec::new(),
        tail_invariant: Vec::new(),
    };
    for (i, fa) in g.typ().args.iter().enumerate() {
        let id = g.args().get(i).and_then(|p| p.single_bind_id());
        let name = match &fa.kind {
            FnArgKind::Positional { name: Some(n) } => n.clone(),
            FnArgKind::Labeled { name, .. } => name.clone(),
            // a declared signature leaves its receiver unnamed: the
            // formal's binding names it
            FnArgKind::Positional { name: None } => {
                match id.and_then(|id| ec.env.by_id.get(&id)) {
                    Some(b) => ArcStr::from(b.name.as_str()),
                    None => return Err("a formal has no name".into()),
                }
            }
        };
        let arg_typ = expand_refs(&fa.typ, &ec.env);
        // An invariant fn-typed formal drops out of the signature: its
        // uses are statically-resolved calls, and a body that needs it
        // as a value fails to emit. A rebind slot cannot carry a lambda.
        if arg_typ.is_function(&ec.env) {
            if inv[i] {
                out.skipped.push(i as u32);
                continue;
            }
            return Err(format_compact!(
                "fn-typed formal `{name}` is not forwarded unchanged by its self-calls"
            ));
        }
        let no_slot = || format_compact!("formal `{name}` has no kernel encoding");
        let kt = freeze_in_env(&fa.typ, &ec.env).ok_or_else(no_slot)?;
        let kind = param_kind(&kt).ok_or_else(no_slot)?;
        // A destructured formal refuses: a name-only slot would let a
        // same-named body leaf resolve to the whole composite.
        if id.is_none() {
            let mut has_ids = false;
            if let Some(p) = g.args().get(i) {
                p.ids(&mut |_| has_ids = true);
            }
            if has_ids {
                return Err(format_compact!("formal `{name}` is destructured"));
            }
        }
        out.params.push(KernelParam { name, kind, bind_id: id });
        out.arg_types.push(kt.clone());
        out.by_position.push((i, kt));
    }
    out.tail_invariant = inv
        .iter()
        .enumerate()
        .filter(|(i, v)| **v && !out.skipped.contains(&(*i as u32)))
        .map(|(i, _)| i as u32)
        .collect();
    Ok(out)
}

/// One lambda instance's external reads, partitioned between local captures
/// forwarded as kernel parameters and region-input captures loaded directly
/// through wire slot 3.
#[derive(Clone)]
struct LambdaReads {
    /// Non-region external bindings read by this body or any callee.
    local: Arc<[BindId]>,
    /// Region-input bindings directly read by this body (including inline
    /// collection callbacks).
    direct_region: Arc<[BindId]>,
    /// Region-input bindings read by this body or any callee, capped at
    /// [`MAX_SHARED_REGION_CAPS`] (`None` when exceeded).
    transitive_region: Option<Arc<[BindId]>>,
}

/// One discovery's [`external_reads`] of each lambda instance, and
/// whether each binding they meet holds a function.
#[derive(Default)]
pub(crate) struct ReadsMemo {
    reads: nohash::IntMap<LambdaInstanceId, LambdaReads>,
    captured: nohash::IntMap<BindId, bool>,
}

impl ReadsMemo {
    /// A function-valued binding is called, never captured, and an id
    /// with no binding (a banked `~`'s debt) is runtime state, not a
    /// value the caller could forward.
    fn captured(&mut self, id: BindId, ec: &CompileCtx) -> bool {
        *self.captured.entry(id).or_insert_with(|| {
            ec.env.by_id.get(&id).is_some_and(|b| !b.typ.is_function(&ec.env))
        })
    }
}

/// What `g`'s body reads from outside `g` that is not a function,
/// partitioning region-input reads (loaded via wire slot 3 by the body that
/// directly reads them) from non-region captures forwarded as parameters.
fn external_reads(
    g: &GXLambda,
    ec: &CompileCtx,
    region_inputs: &nohash::IntMap<BindId, u32>,
    memo: &mut ReadsMemo,
) -> LambdaReads {
    if let Some(r) = memo.reads.get(&g.instance_id()) {
        return r.clone();
    }
    let reads = crate::stack::ensure_sufficient(|| {
        let mut formals: LPooled<IntSet<BindId>> = LPooled::take();
        for pat in g.args() {
            pat.ids(&mut |id| {
                formals.insert(id);
            });
        }
        let mut refs = Refs::stopping_at_callees();
        g.body().refs(&mut refs);
        let callees = refs.take_callees();
        let mut by_id: LPooled<nohash::IntMap<LambdaInstanceId, (&GXLambda, bool)>> =
            LPooled::take();
        if !callees.is_empty() {
            fusion::for_each_node(g.body(), &mut |n| {
                if let Some(cb) = crate::node::lambda::loop_callback(n) {
                    by_id.insert(cb.instance_id(), (cb, true));
                }
                if let NodeView::CallSite(cs) = n.view()
                    && let Some(ApplyView::Lambda(c)) = cs.resolved_apply()
                {
                    let inlined = c.inline_callback().is_some();
                    by_id
                        .entry(c.instance_id())
                        .and_modify(|(_, flag)| *flag |= inlined)
                        .or_insert((c, inlined));
                }
            });
        }
        let mut local: LPooled<IntSet<BindId>> = LPooled::take();
        let mut direct_region: LPooled<IntSet<BindId>> = LPooled::take();
        let mut trans_region: LPooled<IntSet<BindId>> = LPooled::take();
        let mut trans_overflow = false;
        let record_trans = |id: BindId, set: &mut IntSet<BindId>, overflow: &mut bool| {
            if !*overflow {
                set.insert(id);
                if set.len() > MAX_SHARED_REGION_CAPS {
                    *overflow = true;
                    set.clear();
                }
            }
        };
        // a callee the node walk does not reach is read the long way
        let mut own: LPooled<Vec<BindId>> = LPooled::take();
        if callees.iter().any(|id| !by_id.contains_key(id)) {
            let mut refs = Refs::default();
            g.body().refs(&mut refs);
            refs.with_external_refs(|id| own.push(id));
            for id in own.drain(..) {
                if formals.contains(&id) || !memo.captured(id, ec) {
                    continue;
                }
                if region_inputs.contains_key(&id) {
                    direct_region.insert(id);
                    record_trans(id, &mut trans_region, &mut trans_overflow);
                } else {
                    local.insert(id);
                }
            }
            return LambdaReads {
                local: Arc::from_iter(local.drain()),
                direct_region: Arc::from_iter(direct_region.drain()),
                transitive_region: (!trans_overflow)
                    .then(|| Arc::from_iter(trans_region.drain())),
            };
        }
        refs.with_external_refs(|id| own.push(id));
        for id in own.drain(..) {
            if formals.contains(&id) || !memo.captured(id, ec) {
                continue;
            }
            if region_inputs.contains_key(&id) {
                direct_region.insert(id);
                record_trans(id, &mut trans_region, &mut trans_overflow);
            } else {
                local.insert(id);
            }
        }
        for id in callees.iter() {
            let (callee, inlined) = by_id[id];
            let cr = external_reads(callee, ec, region_inputs, memo);
            for b in cr.local.iter() {
                if !refs.bound.contains(b) && !formals.contains(b) {
                    local.insert(*b);
                }
            }
            if inlined {
                for b in cr.direct_region.iter() {
                    if !refs.bound.contains(b) && !formals.contains(b) {
                        direct_region.insert(*b);
                    }
                }
            }
            match &cr.transitive_region {
                None => {
                    trans_overflow = true;
                    trans_region.clear();
                }
                Some(ids) => {
                    for b in ids.iter() {
                        if !refs.bound.contains(b) && !formals.contains(b) {
                            record_trans(*b, &mut trans_region, &mut trans_overflow);
                        }
                    }
                }
            }
        }
        LambdaReads {
            local: Arc::from_iter(local.drain()),
            direct_region: Arc::from_iter(direct_region.drain()),
            transitive_region: (!trans_overflow)
                .then(|| Arc::from_iter(trans_region.drain())),
        }
    });
    memo.reads.insert(g.instance_id(), reads.clone());
    reads
}

fn region_layout_of(
    transitive: Option<&[BindId]>,
    self_bind: Option<BindId>,
    region_inputs: &nohash::IntMap<BindId, u32>,
    region_id: u64,
) -> RegionLayout {
    let Some(ids) = transitive else {
        return RegionLayout::Scoped(region_id);
    };
    let mut pairs: LPooled<Vec<(BindId, u32)>> = ids
        .iter()
        .copied()
        .filter(|id| Some(*id) != self_bind)
        .filter_map(|id| region_inputs.get(&id).map(|&idx| (id, idx)))
        .collect();
    pairs.sort_by_key(|(id, _)| id.inner());
    RegionLayout::Exact(Arc::from_iter(pairs.drain(..)))
}

fn transitive_slots_of(
    transitive: Option<&[BindId]>,
    self_bind: Option<BindId>,
    region_inputs: &nohash::IntMap<BindId, u32>,
) -> Option<Arc<[u32]>> {
    let ids = transitive?;
    let mut slots: LPooled<Vec<u32>> = ids
        .iter()
        .copied()
        .filter(|id| Some(*id) != self_bind)
        .filter_map(|id| region_inputs.get(&id).copied())
        .collect();
    slots.sort_unstable();
    slots.dedup();
    Some(Arc::from_iter(slots.drain(..)))
}

/// Non-region outer bindings a lambda's body reads, in BindId order, as kernel
/// params the caller forwards from its own env.
fn capture_slots(
    reads: &[BindId],
    self_bind: Option<BindId>,
    ec: &CompileCtx,
) -> Result<LPooled<Vec<(CaptureSlot, ParamKind)>>, Refusal> {
    let mut external: LPooled<Vec<BindId>> =
        reads.iter().copied().filter(|id| Some(*id) != self_bind).collect();
    external.sort_by_key(|id| id.inner());
    let mut out: LPooled<Vec<(CaptureSlot, ParamKind)>> = LPooled::take();
    for bind_id in external.drain(..) {
        let b = ec.env.by_id.get(&bind_id).ok_or("a capture has no binding")?;
        let no_slot = || format_compact!("capture `{}` has no kernel encoding", b.name);
        let kt = freeze_in_env(&b.typ, &ec.env).ok_or_else(no_slot)?;
        let kind = param_kind(&kt).ok_or_else(no_slot)?;
        let name = ArcStr::from(b.name.as_str());
        out.push((CaptureSlot { bind_id, name, typ: kt }, kind));
    }
    Ok(out)
}

/// Direct region-input bindings a lambda's body loads from wire slot 3, in
/// BindId order.
fn region_capture_slots(
    reads: &[BindId],
    self_bind: Option<BindId>,
    ec: &CompileCtx,
    region_inputs: &nohash::IntMap<BindId, u32>,
) -> Result<Vec<RegionCapture>, Refusal> {
    let mut external: LPooled<Vec<BindId>> =
        reads.iter().copied().filter(|id| Some(*id) != self_bind).collect();
    external.sort_by_key(|id| id.inner());
    let mut out = Vec::with_capacity(external.len());
    for bind_id in external.drain(..) {
        let slot_idx =
            *region_inputs.get(&bind_id).ok_or("a region capture has no input slot")?;
        let b = ec.env.by_id.get(&bind_id).ok_or("a capture has no binding")?;
        let no_slot = || format_compact!("capture `{}` has no kernel encoding", b.name);
        let kt = freeze_in_env(&b.typ, &ec.env).ok_or_else(no_slot)?;
        let kind = param_kind(&kt).ok_or_else(no_slot)?;
        let name = ArcStr::from(b.name.as_str());
        out.push(RegionCapture { bind_id, name, kind, slot_idx });
    }
    Ok(out)
}

/// The reason `g` cannot run as a structural tail loop (`None` when it
/// can), shared by the JIT's native-loop gate and the interpreter's
/// `tail_loop` gate so both backends loop the same lambdas. A loop
/// requires `g` to be self-recursive through `self_bind`, take no
/// variadic, carry only kernel-encodable loop-carried formals, and place
/// a self-call in tail position. Not sync-gated; the interpreter's
/// `analyze` adds that gate.
pub(crate) fn tail_loop_blocker(
    g: &GXLambda,
    self_bind: BindId,
    ec: &CompileCtx,
) -> Option<NoLoop> {
    let mut refs = Refs::default();
    g.body().refs(&mut refs);
    let mut is_rec = false;
    refs.with_external_refs(|id| {
        if id == self_bind {
            is_rec = true;
        }
    });
    if !is_rec {
        return Some(NoLoop::Memory);
    }
    // The rebind maps the self-call's args 1:1 onto the formals.
    if g.typ().vargs.is_some() {
        return Some(NoLoop::Formals);
    }
    let inv = invariant_formals(g, Some(self_bind));
    for (i, fa) in g.typ().args.iter().enumerate() {
        if inv[i] {
            continue;
        }
        match freeze_in_env(&fa.typ, &ec.env) {
            Some(kt) if param_kind(&kt).is_some() => (),
            _ => return Some(NoLoop::Formals),
        }
    }
    if !body_has_self_tail_call(g.body(), self_bind) {
        return Some(NoLoop::Memory);
    }
    let mut visiting: LPooled<Vec<LambdaInstanceId>> = LPooled::take();
    visiting.push(g.instance_id());
    site_memory(g.body(), Some(self_bind), &mut visiting, ec)
}

/// The per-call-site memory a body holds that a native tail loop's
/// passes would share where the node-walk's activations each hold their
/// own: a collection loop's words, a non-tail self-call's block root, a
/// call back into an instance on the `visiting` path (a cycle through
/// another function), a callee whose body holds any; `None` when it holds none. Such
/// a body recurses natively.
fn site_memory(
    body: &Node,
    self_bind: Option<BindId>,
    visiting: &mut LPooled<Vec<LambdaInstanceId>>,
    ec: &CompileCtx,
) -> Option<NoLoop> {
    let is_self = |cs: &CallSite| {
        self_bind
            .is_some_and(|sb| matches!(cs.fnode().view(), NodeView::Ref(r) if r.id == sb))
    };
    let mut tail_calls: LPooled<IntSet<ExprId>> = LPooled::take();
    fusion::for_each_tail_leaf(body, &mut |n| match n.view() {
        NodeView::CallSite(cs) if is_self(cs) => {
            tail_calls.insert(n.spec().id);
            true
        }
        _ => false,
    });
    let mut held = None;
    fusion::for_each_emitted_node(body, &mut |n| {
        if held.is_some() {
            return;
        }
        held = match n.view() {
            NodeView::MapQ(_) | NodeView::FoldQ(_) => Some(NoLoop::Memory),
            NodeView::CallSite(cs) if is_self(cs) => {
                (!tail_calls.contains(&n.spec().id)).then_some(NoLoop::Memory)
            }
            // XCR gemini for gemini: [bug/critical] `lowering::site_memory` checks only
            // materialized `MapQ`/`FoldQ` nodes and `CallSite::resolved_apply()`,
            // ignoring `CallSite::deferred_collection(ctx)` created during runtime
            // binds. Because `analysis::analyze` invokes `tail_loop_blocker` ->
            // `site_memory` before `prepare_for_try_fuse` materializes deferred
            // collections, a runtime-bound tail-recursive function containing
            // `array::map`/`fold` is wrongly marked `tail_loop = true` (also falsely
            // passing `#[tail_recursive]`) and compiled into a native tail loop that
            // shares one `prev_len` state word, slot table, and `SelfBlock` root across
            // all tail passes instead of per-activation state, causing interp-vs-JIT
            // divergence (and letting `graphix_site_child_block` double-count
            // `SELF_BLOCK_REACHED` so `FusedKernel::update` skips reclamation). Pass
            // `ctx: &CompileCtx` into `site_memory` and return `Some(NoLoop::Memory)`
            // whenever `cs.deferred_collection(ctx).is_some()`, and only increment
            // `SELF_BLOCK_REACHED` in `graphix_site_child_block` when `v[words] !=
            // gen`. probe:
            // design/review-2026-12-12/repro/f-kernel-rt-tail-deferred-collection.gx
            // (f-kernel-02)
            // 2026-12-13 gemini: lowering::site_memory returns NoLoop::Memory when
            // cs.deferred_collection(ec).is_some(); pins
            // lang::cr_w2d::f_kernel_02_{rt_tail_deferred_collection,tail_recursive_refuses_deferred_collection}
            NodeView::CallSite(cs) if cs.deferred_collection(ec).is_some() => {
                Some(NoLoop::Memory)
            }
            NodeView::CallSite(cs) => {
                let callee = match cs.resolved_apply() {
                    Some(ApplyView::Lambda(g)) => Some(g),
                    _ => None,
                };
                let target = callee
                    .map(|g| g.instance_id())
                    .or(cs.static_target().map(|t| t.instance));
                match callee {
                    _ if target.is_some_and(|t| visiting.contains(&t)) => {
                        Some(NoLoop::Memory)
                    }
                    Some(g) => {
                        visiting.push(g.instance_id());
                        let held = site_memory(g.body(), g.self_bind(), visiting, ec);
                        visiting.pop();
                        held
                    }
                    None => None,
                }
            }
            _ => None,
        }
    });
    held
}

/// Does the body contain a self-call in tail position (as
/// [`fusion::for_each_tail_leaf`] defines it)? A tail call is emitted
/// only when this said so, so a kernel never emits one without its loop
/// head; a rejected tail call leaves a harmless vestigial head.
pub(crate) fn body_has_self_tail_call(node: &Node, self_bind: BindId) -> bool {
    fusion::for_each_tail_leaf(node, &mut |n| match n.view() {
        NodeView::CallSite(cs) => {
            matches!(cs.fnode().view(), NodeView::Ref(r) if r.id == self_bind)
        }
        _ => false,
    })
}

/// Does every self-call the body emits feed each positional formal a
/// value whose frozen type fits that formal's slot type? Conservative:
/// an unfreezable arg or a self-call that does not map 1:1 onto the
/// formals counts as inconsistent.
fn self_calls_abi_consistent(
    g: &GXLambda,
    self_bind: BindId,
    formal_slot_types_by_position: &[(usize, Type)],
    return_type: &Type,
    ec: &CompileCtx,
) -> bool {
    let mut ok = true;
    let ftype = g.typ();
    for_each_self_call(g.body(), self_bind, &mut |cs| {
        if !ok {
            return;
        }
        let Some(cs_ret) = freeze_in_env(cs.typ(), &ec.env) else {
            ok = false;
            return;
        };
        if !cs_ret.decided_holds(&ec.env, return_type).unwrap_or(false) {
            ok = false;
            return;
        }
        for (i, formal_kt) in formal_slot_types_by_position.iter() {
            let Some(arg) = formal_arg(cs, ftype, *i) else {
                ok = false;
                return;
            };
            let Some(arg_kt) = freeze_in_env(arg.typ(), &ec.env) else {
                ok = false;
                return;
            };
            // A probe: fusion must not bind a cell the typechecker sees.
            if !formal_kt.decided_holds(&ec.env, &arg_kt).unwrap_or(false) {
                ok = false;
                return;
            }
        }
    });
    ok
}

/// The kernel param shape of a frozen value type; `None` for `Unit`, fn
/// types, and a type whose top level is not concrete (an opaque recursive
/// leaf). A bare `null` travels as a value.
pub(crate) fn param_kind(t: &Type) -> Option<ParamKind> {
    Some(match abi_kind(t)? {
        AbiKind::Scalar(p) => ParamKind::Scalar(p),
        AbiKind::Array => ParamKind::Array { elem: kernel_abi::array_elem(t)?.clone() },
        AbiKind::Tuple => {
            ParamKind::Tuple { elems: kernel_abi::tuple_slots(t)?.to_vec() }
        }
        AbiKind::Struct => ParamKind::Struct {
            fields: kernel_abi::struct_fields(t)?
                .iter()
                .map(|(n, t, _)| (n.clone(), t.clone()))
                .collect(),
        },
        AbiKind::Variant => ParamKind::Variant { cases: kernel_abi::variant_cases(t)? },
        AbiKind::Nullable => ParamKind::Nullable { elem: kernel_abi::nullable_inner(t)? },
        AbiKind::String => ParamKind::String,
        AbiKind::Value | AbiKind::Null => ParamKind::Value { typ: t.clone() },
        AbiKind::Unit => return None,
    })
}

/// True if `t` derefs (or resolves through typedef aliases in `env`)
/// to the single-bit `bytes` primitive.
pub(crate) fn is_bytes(t: &Type, env: &Env) -> bool {
    let check = |r: Option<&Type>| match r {
        Some(Type::Primitive(p)) => {
            p.contains(netidx_value::Typ::Bytes) && p.iter().count() == 1
        }
        _ => false,
    };
    t.with_deref(check)
        || freeze_in_env(t, env).as_ref().is_some_and(|f| f.with_deref(check))
}

/// True if `t` derefs (or resolves through typedef aliases in `env`)
/// to the single-bit `Map` shape.
pub(crate) fn is_map(t: &Type, env: &Env) -> bool {
    let check = |r: Option<&Type>| matches!(r, Some(Type::Map { .. }));
    t.with_deref(check)
        || freeze_in_env(t, env).as_ref().is_some_and(|f| f.with_deref(check))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::GcSlice;
    use netidx_value::Typ;

    #[test]
    fn variant_unfolding_is_bounded() {
        let mut typ = Type::Primitive(Typ::I64.into());
        for level in 1..=40 {
            typ = Type::Variant(
                arcstr::literal!("A"),
                GcSlice::from_iter([typ.clone(), typ]),
                Default::default(),
            );
            if level <= 10 {
                let size = (1 << (level + 1)) - 1;
                assert!(!unfolds_past(&typ, size));
                assert!(unfolds_past(&typ, size - 1));
            }
        }
        assert!(unfolds_past(&typ, FUSION_SIZE_CAP));
        assert!(unfolds_past(&typ, u32::MAX));
    }

    #[test]
    fn map_key_holds_abstract_checks_distinct_typedef_instantiations() {
        use crate::{
            SourcePosition,
            expr::{Origin, TypeDefBody},
            typ::{AbstractId, MapType, TVar},
        };
        let mut env = Env::default();
        let scope = ModPath::root();
        let name = ModPath::from(["MyMap"]);
        let param = TVar::empty_named(arcstr::literal!("k"));
        let map_body = Type::Map(Gc::new(MapType {
            key: Type::TVar(param.clone()),
            value: Type::Primitive(Typ::I64.into()),
        }));
        env.deftype(
            &scope,
            "MyMap",
            Arc::from_iter([(param, None)]),
            &TypeDefBody::Alias(map_body),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
        let int_map = Type::Ref(Gc::new(TypeRef::new(
            scope.clone(),
            name.clone(),
            GcSlice::from_iter([Type::Primitive(Typ::I64.into())]),
            None,
            None,
        )));
        let abs_key = Type::Abstract {
            id: AbstractId::of(&scope, "AbsKey"),
            params: GcSlice::from_iter([]),
        };
        let abs_map = Type::Ref(Gc::new(TypeRef::new(
            scope,
            name,
            GcSlice::from_iter([abs_key]),
            None,
            None,
        )));
        assert!(!map_key_holds_abstract(&int_map, &env));
        assert!(map_key_holds_abstract(&abs_map, &env));
        let union = Type::Set(GcSlice::from_iter([int_map, abs_map]));
        assert!(map_key_holds_abstract(&union, &env));
    }

    #[test]
    fn map_key_holds_abstract_is_linear_on_typedef_dag() {
        use crate::{
            SourcePosition,
            expr::{Origin, TypeDefBody},
            typ::{AbstractId, MapType},
        };
        let mut env = Env::default();
        let scope = ModPath::root();
        let i64_map = Type::Map(Gc::new(MapType {
            key: Type::Primitive(Typ::I64.into()),
            value: Type::Primitive(Typ::I64.into()),
        }));
        let def_alias = |env: &mut Env, name: &str, body: Type| {
            env.deftype(
                &scope,
                name,
                Arc::from_iter([]),
                &TypeDefBody::Alias(body),
                true,
                None,
                SourcePosition::default(),
                SourcePosition::default(),
                Arc::new(Origin::default()),
            )
            .unwrap();
        };
        let mk_ref = |name: &str| {
            Type::Ref(Gc::new(TypeRef::new(
                scope.clone(),
                ModPath::from([name]),
                GcSlice::from_iter([]),
                None,
                None,
            )))
        };
        def_alias(&mut env, "T0", i64_map.clone());
        def_alias(&mut env, "T1", i64_map);
        for i in 2..=35 {
            let a = mk_ref(&format_compact!("T{}", i - 1));
            let b = mk_ref(&format_compact!("T{}", i - 2));
            def_alias(
                &mut env,
                &format_compact!("T{i}"),
                Type::Set(GcSlice::from_iter([a, b])),
            );
        }
        assert!(!map_key_holds_abstract(&mk_ref("T35"), &env));

        let abs_map = Type::Map(Gc::new(MapType {
            key: Type::Abstract {
                id: AbstractId::of(&scope, "DagKey"),
                params: GcSlice::from_iter([]),
            },
            value: Type::Primitive(Typ::I64.into()),
        }));
        def_alias(&mut env, "A0", abs_map);
        def_alias(
            &mut env,
            "A1",
            Type::Set(GcSlice::from_iter([mk_ref("T35"), mk_ref("A0")])),
        );
        assert!(map_key_holds_abstract(&mk_ref("A1"), &env));
    }

    #[test]
    fn body_print_distinguishes_own_top_and_visits_handlers() {
        let h = BindId::new();
        let ht = ExprId::new();
        let ot1 = ExprId::new();
        let ot2 = ExprId::new();
        let mut c1 = QopCoverage::new();
        c1.push(QopCover::Handled { handler: h, handler_top: ht, own_top: ot1 });
        let mut c2 = QopCoverage::new();
        c2.push(QopCover::Handled { handler: h, handler_top: ht, own_top: ot2 });
        let p1 = BodyPrint::from_parts(c1, FnResolutions::new());
        let p2 = BodyPrint::from_parts(c2, FnResolutions::new());
        assert_ne!(p1, p2, "different own_top with same handler must not collide");

        let shared_leaf = BodyPrint::new(
            smallvec::smallvec![QopCover::Handled {
                handler: h,
                handler_top: ht,
                own_top: ot1,
            }],
            FnResolutions::new(),
            SmallVec::new(),
        );
        let parent = BodyPrint::new(
            QopCoverage::new(),
            FnResolutions::new(),
            smallvec::smallvec![shared_leaf.clone(), shared_leaf],
        );
        let mut visits = 0usize;
        parent.for_each_handler(&mut |bh, bht, bot| {
            assert_eq!((bh, bht, bot), (h, ht, ot1));
            visits += 1;
        });
        assert_eq!(visits, 1, "DAG-shared callee should be visited once");
        assert!(parent.any_handler(&mut |_, _, ot| ot == ot1));
        assert!(!parent.any_handler(&mut |_, _, ot| ot == ot2));
    }
}
