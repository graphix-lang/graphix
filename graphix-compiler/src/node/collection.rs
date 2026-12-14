use super::{
    NOP, VarRead, WakeBit,
    bind::Ref,
    callsite::{ArgKey, CallNode, CallSite},
    coretraits::with_value_hooks,
    genn,
    lambda::GXLambda,
    list,
    op::compared_refs,
    pattern::StructPatternNode,
    prune::Prune,
    read_var,
    select::Select,
};
use crate::cost::{self, Parts, ProbeSite, SlotPlan, SlotSite};
use crate::{
    AddrSet, ApplyView, BindId, CompileCtx, Effect, ExecCtx, Gc, GcSlice,
    LambdaInstanceId, Node, NodeView, Notify, ParMode, PruneMode, Refs, Scope,
    SourcePosition, Tag, TagValue, Update, View, analysis,
    dbgenv::gxdbg_slot,
    env::Env,
    expr::{Expr, ExprId},
    fusion::{
        emit::{
            self, BodyCx, CompiledExpr,
            loops::{
                CallbackParam, Elements, FoldParts, callback_param, callback_params,
                emit_filter_kind, emit_filter_map_kind, emit_find_kind,
                emit_find_map_kind, emit_flat_map_kind, emit_fold_kind, emit_init_kind,
                emit_map_kind,
            },
        },
        share::{self, SlotShare},
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
        scope_decode, scope_encode,
    },
    typ::{FnArgKind, FnArgType, FnType, Type},
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::literal;
use bytes::BufMut;
use compact_str::format_compact;
use immutable_chunkmap::map::Map as CMap;
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Typ, ValArray, Value};
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{cmp::Ordering, fmt::Debug, sync::OnceLock};
use triomphe::Arc;

/// A traversal that calls its callback once per element.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum MapOp {
    Init,
    Map,
    Filter,
    FilterMap,
    FlatMap,
    Find,
    FindMap,
}

impl MapOp {
    /// The result reads the source's elements, so a moved source changes
    /// it even when no callback slot fires.
    fn reads_elements(self) -> bool {
        matches!(self, Self::Filter | Self::Find)
    }
}

/// The collection a HOF traverses and builds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum Flavor {
    Array,
    List,
    CMap,
}

/// A collection HOF: its traversal and its collection.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum CollectionIntrinsic {
    Map(MapOp, Flavor),
    Fold(Flavor),
}

/// The intrinsic's node over its collection type.
macro_rules! by_collection {
    ($intrinsic:expr, $f:ident($($arg:expr),*)) => {
        match $intrinsic {
            CollectionIntrinsic::Map(MapOp::Init, _) => MapQ::<IndexRange>::$f($($arg),*),
            CollectionIntrinsic::Map(_, Flavor::Array) => MapQ::<ValArray>::$f($($arg),*),
            CollectionIntrinsic::Map(_, Flavor::List) => {
                MapQ::<ListCollection>::$f($($arg),*)
            }
            CollectionIntrinsic::Map(_, Flavor::CMap) => MapQ::<ValueMap>::$f($($arg),*),
            CollectionIntrinsic::Fold(Flavor::Array) => FoldQ::<ValArray>::$f($($arg),*),
            CollectionIntrinsic::Fold(Flavor::List) => {
                FoldQ::<ListCollection>::$f($($arg),*)
            }
            CollectionIntrinsic::Fold(Flavor::CMap) => FoldQ::<ValueMap>::$f($($arg),*),
        }
    };
}

impl CollectionIntrinsic {
    /// The intrinsic a reserved marker name (`'array_map`, …) names.
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        let (flavor, op) = if let Some(op) = name.strip_prefix("array_") {
            (Flavor::Array, op)
        } else if let Some(op) = name.strip_prefix("list_") {
            (Flavor::List, op)
        } else if let Some(op) = name.strip_prefix("map_") {
            (Flavor::CMap, op)
        } else {
            return None;
        };
        let op = match op {
            "fold" => return Some(Self::Fold(flavor)),
            "init" => MapOp::Init,
            "map" => MapOp::Map,
            "filter" => MapOp::Filter,
            "filter_map" => MapOp::FilterMap,
            "flat_map" => MapOp::FlatMap,
            "find" => MapOp::Find,
            "find_map" => MapOp::FindMap,
            _ => return None,
        };
        match (op, flavor) {
            (MapOp::Init, Flavor::CMap) => None,
            (op, flavor) => Some(Self::Map(op, flavor)),
        }
    }

    pub(crate) fn build(
        self,
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Gc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node> {
        by_collection!(self, new(self, ctx, spec, scope, top_id, typ, args, prototype))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let intrinsic = Self::decode(buf)?;
        by_collection!(intrinsic, image_decode(intrinsic, ctx, buf))
    }
}

/// What a slot's call takes of its collection: its element, or a map's
/// key and value.
type Args = SmallVec<[Value; 2]>;
type ArgTypes = SmallVec<[Type; 2]>;
type ArgIds = SmallVec<[BindId; 2]>;

trait MapCollection: Debug + Clone + Default + Send + Sync + 'static {
    fn len(&self) -> usize;
    /// What each slot's call takes of the collection: its element, or a
    /// map's key and value.
    fn slot_args(&self) -> impl Iterator<Item = Args>;
    /// Random-access lookup for `index` when O(1); `None` for walked
    /// collections (`ListCollection`, `ValueMap`).
    fn get_args(&self, _index: usize) -> Option<Args> {
        None
    }
    /// The types of [`Self::slot_args`], from the intrinsic's signature.
    /// Number of arguments each slot passes to its callback (`1` for element,
    /// `2` for map key+value).
    const SLOT_ARITY: usize;
    fn slot_types(env: &Env, ft: &FnType) -> Result<ArgTypes>;
    /// The collection a source value holds; `fired` = the value was
    /// just produced, so a refusal is news worth logging.
    fn select(value: Value, fired: bool, spec: &Expr) -> Option<Self>;
    /// The elements `keep` keeps, as this collection is under `flavor`.
    fn kept(&self, flavor: Flavor, keep: impl Iterator<Item = bool>) -> Option<Value> {
        let kept =
            self.slot_args().zip(keep).filter_map(|(a, k)| k.then(|| element(a))?);
        flavor.build(&mut kept.collect(), false, None)
    }
    /// What a find answers of the slot it takes: its element, or a map's
    /// entry as a pair.
    fn found(args: Args) -> Option<Value> {
        element(args)
    }
    /// Where the slots of `prev` go when they follow something other
    /// than their position: for each of `self`'s elements in order, the
    /// slot `prev` held for it, or none for an element it did not hold.
    /// `None` where a slot is a position (an array, a list), and where
    /// position answers the same.
    fn kept_slots(&self, _prev: &Self) -> Option<Kept> {
        None
    }
}

/// See [`MapCollection::kept_slots`].
type Kept = LPooled<Vec<Option<u32>>>;

/// The element a slot's call took of a collection of single elements.
fn element(args: Args) -> Option<Value> {
    args.into_iter().next()
}

/// Collect element types from the intrinsic's source argument, walking
/// unions, typedef references and bound type variables.
fn collect_source_members(
    env: &Env,
    t: &Type,
    kind: &str,
    mut one: impl FnMut(&Type) -> bool,
) -> Result<()> {
    fn go(
        env: &Env,
        t: &Type,
        seen_nodes: &mut AddrSet,
        seen_refs: &mut ahash::AHashMap<
            crate::typ::TypeDefId,
            SmallVec<[GcSlice<Type>; 1]>,
        >,
        kind: &str,
        one: &mut impl FnMut(&Type) -> bool,
    ) -> Result<()> {
        // XCR gemini for gemini: [bug/high] `collect_source_members` guards typedef
        // recursion by inserting `TypeRef::def_key()` alone into a non-backtracking
        // `seen` set, ignoring type arguments. A nested wrapper typedef such as
        // `Id<Id<fn(i64) -> i64>>` or a union of distinct instantiations such as
        // `[MyFn<i64>, MyFn<string>]` collides on the same `def_key`, silently dropping
        // the inner or second instantiation so `Callback::of_args` builds a wrong
        // callback signature (`fn(i64) -> _` or a truncated return union), causing
        // runtime bind failure and an interpreter/JIT divergence. Key typedef expansion
        // deduplication on `(def_key, params)` (comparing params structurally, as
        // `typ::contains::first_expansion` does) rather than `def_key()` alone. probe:
        // design/review-2026-12-12/repro/c-collection-defkey-typedef-drop.gx
        // (c-collection-01)
        // 2026-12-13 gemini: Split collect_source_members recursion guards into AddrSet
        // seen_nodes and AHashMap<TypeDefId, SmallVec<[GcSlice<Type>; 1]>> seen_refs
        // comparing params via strictly_identical inside ensure_sufficient; pin:
        // graphix-tests
        // lang::collection::nested_and_union_parameterized_fn_typedefs_in_map.
        crate::stack::ensure_sufficient(|| {
            if let Some(id) = t.shared_identity()
                && !seen_nodes.insert(id)
            {
                return Ok(());
            }
            match t {
                Type::Bottom => Ok(()),
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(env, &b, seen_nodes, seen_refs, kind, one),
                    None => bail!("expected {kind}, got {t}"),
                },
                Type::Ref(r) => {
                    if let Some(def) = r.resolve_in(env) {
                        let applied = seen_refs.entry(def.def_key()).or_default();
                        let same = |ps: &GcSlice<Type>| {
                            ps.len() == r.params.len()
                                && ps.iter().zip(r.params.iter()).all(|(p0, p1)| {
                                    crate::typ::strictly_identical(p0, p1)
                                })
                        };
                        if applied.iter().any(same) {
                            return Ok(());
                        }
                        applied.push(r.params.clone());
                    }
                    let expanded = t.lookup_ref(env)?;
                    go(env, &expanded, seen_nodes, seen_refs, kind, one)
                }
                Type::Set(ms) => {
                    for m in ms.iter() {
                        go(env, m, seen_nodes, seen_refs, kind, one)?;
                    }
                    Ok(())
                }
                t if one(t) => Ok(()),
                t => bail!("expected {kind}, got {t}"),
            }
        })
    }
    let mut seen_nodes: LPooled<AddrSet> = LPooled::take();
    let mut seen_refs: LPooled<
        ahash::AHashMap<crate::typ::TypeDefId, SmallVec<[GcSlice<Type>; 1]>>,
    > = LPooled::take();
    go(env, t, &mut seen_nodes, &mut seen_refs, kind, &mut one)
}

fn union_elems(mut elems: LPooled<Vec<Type>>) -> Type {
    match elems.len() {
        0 => Type::Bottom,
        1 => elems.pop().unwrap(),
        _ => Type::Set(GcSlice::from_iter(elems.drain(..))).normalize(),
    }
}

impl MapCollection for ValArray {
    fn len(&self) -> usize {
        self.as_ref().len()
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        self.iter().map(|v| smallvec![v.clone()])
    }

    fn get_args(&self, index: usize) -> Option<Args> {
        Some(smallvec![self[index].clone()])
    }

    fn select(value: Value, _: bool, _: &Expr) -> Option<Self> {
        match value {
            Value::Array(a) => Some(a),
            _ => None,
        }
    }

    const SLOT_ARITY: usize = 1;
    fn slot_types(env: &Env, ft: &FnType) -> Result<ArgTypes> {
        let mut elems: LPooled<Vec<Type>> = LPooled::take();
        collect_source_members(env, &ft.args[0].typ, "Array", |t| match t {
            Type::Array(e) => {
                elems.push((**e).clone());
                true
            }
            _ => false,
        })?;
        Ok(smallvec![union_elems(elems)])
    }
}

type ValueMap = CMap<Value, Value, 32>;

/// The element a filter_map result keeps: `v` for `Keep(v)`, none for
/// null, the callback's only other result.
pub(crate) fn kept(v: &Value) -> Option<&Value> {
    match crate::rep::variant(v) {
        Some((tag, [kept])) if &**tag == "Keep" => Some(kept),
        _ => None,
    }
}

/// A map's entry as the tuple `(k, v)`: what a callback that rebuilds a
/// map answers and what a map's find answers. Both engines make one here
/// and read one through [`split_pair`].
pub(crate) fn make_pair(key: &Value, value: &Value) -> Value {
    crate::rep::tuple([key.clone(), value.clone()])
}

/// See [`make_pair`].
pub(crate) fn split_pair(value: &Value) -> Option<(Value, Value)> {
    match crate::rep::tuple_elems(value)? {
        [k, v] => Some((k.clone(), v.clone())),
        _ => None,
    }
}

/// The map a Map HOF builds from its `[k, v]` pairs, both engines; the
/// last pair of a key wins, as in a literal, and a malformed pair is
/// logged and skipped. Key order reads the core-trait hooks, so the
/// caller runs this under them.
pub(crate) fn pairs_to_map<'a>(
    pairs: impl IntoIterator<Item = &'a Value>,
    check_keys: bool,
) -> Option<Value> {
    pairs_to_map_at(pairs, check_keys, None)
}

fn pairs_to_map_at<'a>(
    pairs: impl IntoIterator<Item = &'a Value>,
    check_keys: bool,
    spec: Option<&Expr>,
) -> Option<Value> {
    let mut kv: LPooled<Vec<(Value, Value)>> = LPooled::take();
    kv.extend(pairs.into_iter().filter_map(|v| {
        let pair = split_pair(v);
        if pair.is_none() {
            log::error!("map result: malformed pair {v:?}");
        }
        pair
    }));
    if check_keys && !kv.iter().all(|(k, _)| super::coretraits::ordered_at(k, spec)) {
        return None;
    }
    Some(entries_to_map(&mut kv))
}

/// The map of `kv`'s entries, which it drains; the last entry of a key
/// wins. Both engines build a Map HOF's result here, under the
/// core-trait hooks.
pub(crate) fn entries_to_map(kv: &mut LPooled<Vec<(Value, Value)>>) -> Value {
    // Under a value-hook loan a user `Ord` impl need not be a total order,
    // which would panic `CMap::from_iter`'s sort; insert pair by pair instead.
    if crate::abstract_value::value_hooks_loaned() {
        let mut m = CMap::new();
        for (k, v) in kv.drain(..) {
            m.insert_cow(k, v);
        }
        return Value::Map(m);
    }
    Value::Map(CMap::from_iter(kv.drain(..)))
}

impl MapCollection for ValueMap {
    fn len(&self) -> usize {
        CMap::len(self)
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        self.into_iter().map(|(k, v)| smallvec![k.clone(), v.clone()])
    }

    const SLOT_ARITY: usize = 2;
    fn slot_types(env: &Env, ft: &FnType) -> Result<ArgTypes> {
        let mut ks: LPooled<Vec<Type>> = LPooled::take();
        let mut vs: LPooled<Vec<Type>> = LPooled::take();
        collect_source_members(env, &ft.args[0].typ, "Map", |t| match t {
            Type::Map(m) => {
                ks.push(m.key.clone());
                vs.push(m.value.clone());
                true
            }
            _ => false,
        })?;
        Ok(smallvec![union_elems(ks), union_elems(vs)])
    }

    /// The kept entries are the source's.
    fn kept(&self, _: Flavor, keep: impl Iterator<Item = bool>) -> Option<Value> {
        let kept = self.into_iter().zip(keep).filter(|(_, k)| *k);
        let mut kept = kept.map(|((k, v), _)| (k.clone(), v.clone())).collect();
        Some(entries_to_map(&mut kept))
    }

    fn found(args: Args) -> Option<Value> {
        match &args[..] {
            [k, v] => Some(make_pair(k, v)),
            _ => None,
        }
    }

    /// A map's slot follows its key. Key order reads the core-trait
    /// hooks, so the caller runs this under them.
    fn kept_slots(&self, prev: &Self) -> Option<Kept> {
        fn keys(m: &ValueMap) -> impl Iterator<Item = &Value> {
            m.into_iter().map(|(k, _)| k)
        }
        if keys(self).zip(keys(prev)).all(|(k, p)| k == p) {
            return None;
        }
        let (mut old, mut at) = (keys(prev).peekable(), 0u32);
        let mut kept: Kept = LPooled::take();
        for k in keys(self) {
            let mut held = None;
            while let Some(o) = old.peek() {
                match (*o).cmp(k) {
                    Ordering::Greater => break,
                    ord => {
                        old.next();
                        at += 1;
                        if ord == Ordering::Equal {
                            held = Some(at - 1);
                            break;
                        }
                    }
                }
            }
            kept.push(held)
        }
        Some(kept)
    }

    fn select(value: Value, _: bool, _: &Expr) -> Option<Self> {
        match value {
            Value::Map(m) => Some(m),
            _ => None,
        }
    }
}

#[derive(Debug, Clone)]
struct ListCollection {
    value: Value,
    len: usize,
}

impl Default for ListCollection {
    fn default() -> Self {
        Self { value: list::nil(), len: 0 }
    }
}

impl MapCollection for ListCollection {
    fn len(&self) -> usize {
        self.len
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        list::Iter::new(self.value.clone()).map(|v| smallvec![v])
    }

    fn select(value: Value, _: bool, _: &Expr) -> Option<Self> {
        let len = list::len(&value)?;
        Some(Self { value, len })
    }

    const SLOT_ARITY: usize = 1;
    fn slot_types(env: &Env, ft: &FnType) -> Result<ArgTypes> {
        let mut elems: LPooled<Vec<Type>> = LPooled::take();
        collect_source_members(env, &ft.args[0].typ, "List", |t| match t {
            Type::List(e) => {
                elems.push((**e).clone());
                true
            }
            _ => false,
        })?;
        Ok(smallvec![union_elems(elems)])
    }
}

/// The largest count `array::init`/`list::init` build; a larger one is
/// bottom on both engines, and the node-walk logs it once per fired count.
pub const MAX_ARRAY_INIT_LEN: i64 = 16 * 1024 * 1024;

/// The diagnostic of a collection init count past the element limit,
/// from both engines.
pub(crate) fn log_init_oversize(n: i64) {
    log_init_oversize_at(n, None)
}

fn log_init_oversize_at(n: i64, spec: Option<&Expr>) {
    match spec {
        Some(spec) => super::error::report_failure!(&format_compact!(
            "collection init size {n} exceeds the {MAX_ARRAY_INIT_LEN} element limit {}",
            crate::diagnostic_site(spec)
        )),
        None => super::error::report_failure!(&format_compact!(
            "collection init size {n} exceeds the {MAX_ARRAY_INIT_LEN} element limit"
        )),
    }
}

#[derive(Debug, Clone, Default)]
struct IndexRange(usize);

impl MapCollection for IndexRange {
    fn len(&self) -> usize {
        self.0
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        (0..self.0).map(|i| smallvec![Value::I64(i as i64)])
    }

    fn get_args(&self, index: usize) -> Option<Args> {
        Some(smallvec![Value::I64(index as i64)])
    }

    fn select(value: Value, fired: bool, spec: &Expr) -> Option<Self> {
        let Value::I64(n) = value else { return None };
        if n > MAX_ARRAY_INIT_LEN {
            if fired {
                log_init_oversize_at(n, Some(spec));
            }
            return None;
        }
        Some(Self(n.max(0) as usize))
    }

    const SLOT_ARITY: usize = 1;
    fn slot_types(_: &Env, _: &FnType) -> Result<ArgTypes> {
        Ok(smallvec![Type::Primitive(Typ::I64.into())])
    }
}

/// A slot's last production. A fresh slot is bottom until its first
/// run, which precedes every read of it.
#[derive(Debug, Default)]
enum SlotState {
    Value(Value),
    #[default]
    Bottom,
}

impl SlotState {
    /// Every production, fired or standing, replaces the state: a bottom
    /// is never answered from an earlier value.
    fn set(&mut self, tv: &TagValue) {
        *self = if tv.tag().is_bottom() {
            Self::Bottom
        } else {
            Self::Value(tv.value_cloned())
        }
    }

    fn value(&self) -> Option<&Value> {
        match self {
            Self::Value(v) => Some(v),
            Self::Bottom => None,
        }
    }

    fn is_bottom(&self) -> bool {
        matches!(self, Self::Bottom)
    }
}

/// The callback a collection intrinsic calls, and where it calls it.
#[derive(Debug)]
struct Callback {
    scope: Scope,
    id: BindId,
    typ: Gc<FnType>,
    top_id: ExprId,
    /// The kernels a slot takes from the fused prototype.
    share: Option<SlotShare>,
    /// The argument the callback was at the call, once a check saw it.
    arg: Option<Arc<Expr>>,
    /// Synthetic slot call expressions, indexed by whether the callee is resolved.
    slot_spec: [OnceLock<genn::CallSpec>; 2],
}

impl Callback {
    fn with(
        scope: Scope,
        id: BindId,
        typ: Gc<FnType>,
        top_id: ExprId,
        share: Option<SlotShare>,
        arg: Option<Arc<Expr>>,
    ) -> Self {
        Self { scope, id, typ, top_id, share, arg, slot_spec: Default::default() }
    }

    /// The source's bind and the callback of an intrinsic whose formals
    /// are `args`: the source first, the callback last, taking `arg_types`
    /// beside the labels it defaults, which its call fills.
    fn of_args(
        env: &Env,
        scope: &Scope,
        top_id: ExprId,
        typ: &FnType,
        args: &[StructPatternNode],
        arg_types: &[Type],
    ) -> Result<(BindId, Self)> {
        let name = |p: &StructPatternNode, what: &str| {
            p.single_bind_id()
                .ok_or_else(|| anyhow!("collection {what} argument must be a name"))
        };
        let (Some(source), Some(callback)) = (args.first(), args.last()) else {
            bail!("a collection intrinsic takes a source and a callback")
        };
        let Some(cb_typ) = typ.args.last().map(|a| &a.typ) else {
            bail!("a collection intrinsic takes a callback")
        };
        let mut fns: LPooled<Vec<Gc<FnType>>> = LPooled::take();
        collect_source_members(env, cb_typ, "function", |t| match t {
            Type::Fn(ft) => {
                fns.push(ft.clone());
                true
            }
            _ => false,
        })?;
        let arity = arg_types.len();
        let strip = |ft: Gc<FnType>| -> Result<Gc<FnType>> {
            let ft = match ft.args.iter().any(FnArgType::has_default) {
                false => ft,
                true => {
                    let passed = ft.args.iter().filter(|a| !a.has_default()).cloned();
                    Gc::new(FnType { args: GcSlice::from_iter(passed), ..(*ft).clone() })
                }
            };
            if ft.args.len() != arity {
                let s = if arity == 1 { "" } else { "s" };
                bail!(
                    "this collection's callback takes {arity} argument{s}, but its type {ft} takes {}",
                    ft.args.len()
                )
            }
            Ok(ft)
        };
        let typ = match fns.len() {
            0 => {
                let args = arg_types.iter().map(|t| FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: t.clone(),
                });
                Gc::new(FnType {
                    args: GcSlice::from_iter(args),
                    vargs: None,
                    rtype: Type::Bottom,
                    throws: Type::Bottom,
                    explicit_throws: false,
                    quantifiers: Arc::from_iter([]),
                    lambda_ids: Default::default(),
                })
            }
            1 => strip(fns.pop().unwrap())?,
            _ => {
                let mut rtypes: LPooled<Vec<Type>> = LPooled::take();
                let mut throws: LPooled<Vec<Type>> = LPooled::take();
                let mut explicit_throws = false;
                for ft in fns.drain(..) {
                    let ft = strip(ft)?;
                    rtypes.push(ft.rtype.clone());
                    throws.push(ft.throws.clone());
                    explicit_throws |= ft.explicit_throws;
                }
                let args = arg_types.iter().map(|t| FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: t.clone(),
                });
                Gc::new(FnType {
                    args: GcSlice::from_iter(args),
                    vargs: None,
                    rtype: union_elems(rtypes),
                    throws: union_elems(throws),
                    explicit_throws,
                    quantifiers: Arc::from_iter([]),
                    lambda_ids: Default::default(),
                })
            }
        };
        let id = name(callback, "callback")?;
        let cb = Self::with(scope.clone(), id, typ, top_id, None, None);
        Ok((name(source, "source")?, cb))
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        scope_encode(&self.scope, buf)?;
        self.id.encode(buf)?;
        self.typ.encode(buf)?;
        self.top_id.encode(buf)?;
        match &self.share {
            None => buf.put_u8(0),
            Some(share) => {
                buf.put_u8(1);
                share.image_encode(buf)?
            }
        }
        self.arg.as_deref().cloned().encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let scope = scope_decode(buf)?;
        let id = BindId::decode(buf)?;
        let typ = Pack::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let share = match u8::decode(buf)? {
            0 => None,
            1 => Some(SlotShare::image_decode(ctx, buf)?),
            _ => return Err(PackError::UnknownTag),
        };
        let arg = Option::<Expr>::decode(buf)?.map(Arc::new);
        Ok(Self::with(scope, id, typ, top_id, share, arg))
    }

    fn see_arg(&mut self, ctx: &CompileCtx) {
        if let Some(arg) = ctx.fn_param_args.get(&self.id) {
            self.arg = Some(arg.clone());
        }
    }

    /// A slot's argument: a variable only the slot's call reads, so no
    /// name in the environment.
    fn slot_arg(
        &self,
        ctx: &mut CompileCtx,
        index: usize,
        name: &str,
        typ: &Type,
    ) -> (BindId, Node) {
        let id = BindId::new();
        let spec = match self.slot_spec.iter().find_map(OnceLock::get) {
            Some(spec) => spec.args[index].clone(),
            None => {
                let expr = match &self.arg {
                    Some(arg) => genn::name_spec(name, arg.pos, arg.ori.clone()),
                    None => genn::name_spec(
                        name,
                        SourcePosition::default(),
                        genn::SYNTHETIC.clone(),
                    ),
                };
                Arc::new(expr)
            }
        };
        (id, Ref::new(ctx, id, typ.clone(), self.top_id, spec))
    }

    /// The callback parameter as written, the source a slot's call of a
    /// resolved definition reports.
    fn spec(&self, ctx: &CompileCtx) -> Arc<Expr> {
        if let Some(spec) = self.slot_spec[1].get() {
            return spec.function().clone();
        }
        match ctx.env.by_id.get(&self.id) {
            Some(b) => Arc::new(genn::name_spec(&b.name, b.pos, b.ori.clone())),
            None => NOP.clone(),
        }
    }

    /// A call of the callback over `args`: the prototype, whose dispatch
    /// the typecheck resolves, or a slot, which calls the definition the
    /// prototype resolved to when it resolved one.
    fn call(
        &self,
        ctx: &mut CompileCtx,
        args: SmallVec<[Node; 2]>,
        kind: CallKind,
    ) -> Node {
        let (Self { scope, id, typ, top_id, share, .. }, fty) =
            (self, Type::Fn(self.typ.clone()));
        let call = match kind {
            CallKind::Prototype(spec_id) => {
                let function = genn::reference(ctx, *id, fty, *top_id);
                genn::apply_prototype(
                    function,
                    scope.clone(),
                    args,
                    typ,
                    *top_id,
                    spec_id,
                )
            }
            CallKind::Slot(def) => {
                let resolved = def.is_some();
                let function = match def {
                    Some(def) => super::Constant::new(def, fty, self.spec(ctx)),
                    None => genn::reference(ctx, *id, fty, *top_id),
                };
                genn::apply_slot(
                    function,
                    scope.clone(),
                    args,
                    typ,
                    *top_id,
                    &self.slot_spec[usize::from(resolved)],
                )
                .map(|mut call| {
                    if resolved
                        && let Some(cs) =
                            call.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
                    {
                        cs.share = share.clone();
                    }
                    call
                })
            }
        };
        call.expect("of_args held the callback to the intrinsic's arity")
    }
}

/// Which call of its callback a collection builds.
#[derive(Clone)]
enum CallKind {
    /// The call the check types, by its expression id.
    Prototype(ExprId),
    /// A slot; the definition value when the prototype call resolved
    /// statically, else it calls through the callback parameter.
    Slot(Option<Value>),
}

impl CallKind {
    /// The slot call a prototype settled on.
    fn slot(ctx: &ExecCtx<'_>, prototype: &Node) -> Self {
        let NodeView::CallSite(site) = prototype.view() else { return Self::Slot(None) };
        let def = site
            .static_target
            .as_ref()
            .and_then(|target| ctx.lambda_defs.get(&target.definition).cloned());
        Self::Slot(def)
    }
}

/// Resize `slots` to `n`, deleting the excess and adding with `add`:
/// true when the length changed.
fn resize<S>(
    ctx: &mut ExecCtx<'_>,
    slots: &mut Vec<S>,
    n: usize,
    delete: fn(&mut S, &mut ExecCtx<'_>),
    mut add: impl FnMut(&mut ExecCtx<'_>) -> S,
) -> bool {
    let old = slots.len();
    for mut s in slots.drain(n.min(old)..) {
        delete(&mut s, ctx)
    }
    if slots.len() < n {
        while slots.len() < n {
            if ctx.interrupted() {
                break;
            }
            let s = add(ctx);
            slots.push(s)
        }
        ctx.apply_deferred();
    }
    old != n
}

/// Run a check pass `f` over `nodes` in order, each error in its node's
/// context.
fn each<const N: usize>(
    nodes: [&mut Node; N],
    mut f: impl FnMut(&mut Node) -> Result<()>,
) -> Result<()> {
    nodes.into_iter().try_for_each(|n| {
        let r = f(n);
        wrap!(n, r)
    })
}

/// A collection's source once read and verified non-bottom.
struct SourceUpdate<C> {
    tag: Tag,
    source: C,
    /// The source returned from bottom.
    back: bool,
    /// It paused the slots, which resume.
    paused: bool,
    /// Its elements moved: it fired, or the collection woke.
    moved: bool,
}

/// The source as the slots last saw it.
#[derive(Debug, Default)]
enum SourceSeen {
    /// Never read, or bottom with no slot: its length is forgotten, so
    /// its return changes the result.
    #[default]
    Absent,
    /// Bottom while slots stood: they are paused.
    Paused,
    Present,
}

/// What a collection's slots are to [`fit_slots`].
struct SlotKind<S> {
    delete: fn(&mut S, &mut ExecCtx<'_>),
    prebind: fn(&mut S, &mut CompileCtx),
    /// The variables its call reads of the collection ([`Args`]).
    elements: fn(&S) -> &[BindId],
}

/// Update a collection's source. On a bottom or non-collection value,
/// pause any standing slots and return `Err(tag)`.
fn read_source<C: MapCollection>(
    ctx: &mut ExecCtx<'_>,
    source: &mut Node,
    spec: &Expr,
    seen: &mut SourceSeen,
    woke: bool,
    has_elements: bool,
    pause: impl FnOnce(&mut ExecCtx<'_>),
) -> std::result::Result<SourceUpdate<C>, Tag> {
    let (tag, sval) = {
        let tv = source.update(ctx);
        let tag = tv.tag();
        (tag, if tag.is_bottom() { None } else { Some(tv.value_cloned()) })
    };
    let moved = tag.triggers() || tag.moved() || woke;
    let Some(source) = sval.and_then(|value| C::select(value, tag.triggers(), spec))
    else {
        match seen {
            SourceSeen::Paused => (),
            _ if !has_elements => *seen = SourceSeen::Absent,
            _ => {
                pause(ctx);
                *seen = SourceSeen::Paused;
            }
        }
        return Err(tag);
    };
    let (back, paused) = match std::mem::replace(seen, SourceSeen::Present) {
        SourceSeen::Absent => (true, false),
        SourceSeen::Paused => (true, true),
        SourceSeen::Present => (false, false),
    };
    Ok(SourceUpdate { tag, source, back, paused, moved })
}

/// Fit per-element `slots` to `su.source`: by position, or where `prev`'s
/// slots follow their elements (`kept_slots`), each kept with its element.
/// `prebuilt` supplies an already-constructed, prebound slot for index 0
/// when transitioning from empty or a pure runner. Returns
/// `(resized, born)`.
#[allow(clippy::too_many_arguments)]
fn fit_slots<C: MapCollection, S: Send>(
    ctx: &mut ExecCtx<'_>,
    prototype: &Node,
    prev: &C,
    su: &SourceUpdate<C>,
    prev_len: usize,
    slots: &mut Vec<S>,
    mut prebuilt: Option<S>,
    build: &mut ProbeSite,
    kind: SlotKind<S>,
    mut make: impl FnMut(&mut ExecCtx<'_>, CallKind) -> S,
) -> (bool, Option<LPooled<Vec<bool>>>) {
    let old_slots = slots.len();
    let had_prebuilt = prebuilt.is_some();
    let tag = su.tag;
    let mut call_kind = None;
    let mut make_slot = |ctx: &mut ExecCtx<'_>| {
        if let Some(slot) = prebuilt.take() {
            return slot;
        }
        let k = call_kind.get_or_insert_with(|| CallKind::slot(ctx, prototype)).clone();
        make(ctx, k)
    };
    let deliver = |ctx: &mut ExecCtx<'_>, slot: &S, args: Args| {
        for (id, value) in (kind.elements)(slot).iter().zip(args) {
            ctx.deliver(*id, TagValue::tagged(value, tag), Notify::Walk);
        }
    };
    let kept = match su.moved || su.back {
        true => with_value_hooks(ctx, || su.source.kept_slots(prev)),
        false => None,
    };
    let Some(kept) = kept else {
        resize(ctx, slots, su.source.len(), kind.delete, &mut make_slot);
        if let Some(mut s) = prebuilt {
            (kind.delete)(&mut s, ctx);
        }
        if ctx.interrupted() {
            return (prev_len != slots.len(), None);
        }
        let fresh = old_slots.min(slots.len());
        let build_from =
            if had_prebuilt && fresh == 0 { 1.min(slots.len()) } else { fresh };
        build_fresh(ctx, &mut slots[build_from..], build, kind.prebind);
        if ctx.interrupted() {
            return (prev_len != slots.len(), None);
        }
        let from = if su.moved { 0 } else { fresh };
        for (slot, args) in slots[from..].iter().zip(su.source.slot_args().skip(from)) {
            deliver(ctx, slot, args)
        }
        return (prev_len != slots.len(), None);
    };
    let mut old: LPooled<Vec<S>> = slots.drain(..).collect();
    let mut old = old.drain(..).enumerate();
    let mut born: LPooled<Vec<bool>> = LPooled::take();
    for held in kept.iter() {
        let found = held.and_then(|at| {
            old.by_ref().find_map(|(i, mut slot)| match i == at as usize {
                true => Some(slot),
                false => {
                    (kind.delete)(&mut slot, ctx);
                    None
                }
            })
        });
        if found.is_none() && ctx.interrupted() {
            break;
        }
        born.push(found.is_none());
        let slot = match found {
            Some(slot) => slot,
            None => make_slot(ctx),
        };
        slots.push(slot)
    }
    for (_, mut slot) in old {
        (kind.delete)(&mut slot, ctx)
    }
    if let Some(mut s) = prebuilt {
        (kind.delete)(&mut s, ctx);
    }
    ctx.apply_deferred();
    if ctx.interrupted() {
        return (prev_len != slots.len(), Some(born));
    }
    for (slot, args) in slots.iter().zip(su.source.slot_args()) {
        deliver(ctx, slot, args)
    }
    (prev_len != slots.len(), Some(born))
}

/// Dense bitmask over [`ExternalDeps::ids`].
#[derive(Debug, Clone, Default)]
struct DepMask(SmallVec<[u64; 1]>);

impl DepMask {
    fn zeros(len: usize) -> Self {
        let mut words = SmallVec::new();
        words.resize(len.div_ceil(64), 0);
        Self(words)
    }

    fn all(len: usize) -> Self {
        let mut m = Self::zeros(len);
        for i in 0..len {
            m.set(i);
        }
        m
    }

    fn set(&mut self, i: usize) {
        if let Some(w) = self.0.get_mut(i / 64) {
            *w |= 1 << (i % 64);
        }
    }

    fn get(&self, i: usize) -> bool {
        self.0.get(i / 64).is_some_and(|w| w & (1 << (i % 64)) != 0)
    }

    fn or_with(&mut self, other: &Self) {
        if other.0.len() > self.0.len() {
            self.0.resize(other.0.len(), 0);
        }
        for (a, b) in self.0.iter_mut().zip(other.0.iter()) {
            *a |= *b;
        }
    }
}

#[derive(Debug, Clone)]
struct SelectEntry {
    scrutinee: DepMask,
    arms: Box<[(DepMask, DepMask)]>,
}

#[derive(Debug, Clone)]
struct SelectPlan {
    always_mask: DepMask,
    by_select: ahash::AHashMap<usize, SelectEntry>,
}

impl SelectPlan {
    fn build(call: &Node, external_ids: &[BindId]) -> Self {
        let len = external_ids.len();
        let mut idx: LPooled<nohash::IntMap<BindId, usize>> = LPooled::take();
        for (i, &id) in external_ids.iter().enumerate() {
            idx.insert(id, i);
        }
        let mut by_select: ahash::AHashMap<usize, SelectEntry> =
            ahash::AHashMap::default();
        fn walk(
            n: &Node,
            len: usize,
            idx: &nohash::IntMap<BindId, usize>,
            mask: &mut DepMask,
            by_select: &mut ahash::AHashMap<usize, SelectEntry>,
        ) {
            crate::stack::ensure_sufficient(|| match n.view() {
                NodeView::Ref(r) => {
                    if let Some(&i) = idx.get(&r.id) {
                        mask.set(i);
                    }
                }
                NodeView::Select(sel) => {
                    let mut scrutinee = DepMask::zeros(len);
                    walk(&sel.arg.node, len, idx, &mut scrutinee, by_select);
                    let arms: Box<[(DepMask, DepMask)]> = sel
                        .arms
                        .iter()
                        .map(|(pat, arm)| {
                            let mut gm = DepMask::zeros(len);
                            if let Some(g) = &pat.guard {
                                walk(&g.node, len, idx, &mut gm, by_select);
                            }
                            let mut bm = DepMask::zeros(len);
                            walk(arm, len, idx, &mut bm, by_select);
                            (gm, bm)
                        })
                        .collect();
                    by_select.insert(
                        sel as *const Select as usize,
                        SelectEntry { scrutinee, arms },
                    );
                }
                NodeView::CallSite(cs) => {
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) {
                        walk(cs.fnode(), len, idx, mask, by_select);
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node {
                            walk(a, len, idx, mask, by_select);
                        }
                    }
                    if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                        walk(g.body(), len, idx, mask, by_select);
                    }
                }
                NodeView::FusedKernel(k) => {
                    for c in k.feeders() {
                        walk(c, len, idx, mask, by_select);
                    }
                }
                _ => n.for_each_child(&mut |c| walk(c, len, idx, mask, by_select)),
            });
        }
        let mut always_mask = DepMask::zeros(len);
        walk(call, len, &idx, &mut always_mask, &mut by_select);
        Self { always_mask, by_select }
    }

    fn collect_live(&self, call: &Node, mask: &mut DepMask) {
        fn walk(n: &Node, plan: &SelectPlan, mask: &mut DepMask) {
            crate::stack::ensure_sufficient(|| match n.view() {
                NodeView::Select(sel) => {
                    let key = sel as *const Select as usize;
                    if let Some(entry) = plan.by_select.get(&key) {
                        mask.or_with(&entry.scrutinee);
                        walk(&sel.arg.node, plan, mask);
                        match sel.selected() {
                            Some(k) => {
                                for (g, _) in entry.arms.iter().take(k + 1) {
                                    mask.or_with(g);
                                }
                                for (p, _) in sel.arms.iter().take(k + 1) {
                                    if let Some(g) = &p.guard {
                                        walk(&g.node, plan, mask);
                                    }
                                }
                                if let Some((_, body_mask)) = entry.arms.get(k) {
                                    mask.or_with(body_mask);
                                }
                                if let Some((_, arm)) = sel.arms.get(k) {
                                    walk(arm, plan, mask);
                                }
                            }
                            None => {
                                for (g, _) in entry.arms.iter() {
                                    mask.or_with(g);
                                }
                                for (p, _) in sel.arms.iter() {
                                    if let Some(g) = &p.guard {
                                        walk(&g.node, plan, mask);
                                    }
                                }
                            }
                        }
                    }
                }
                NodeView::CallSite(cs) => {
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) {
                        walk(cs.fnode(), plan, mask);
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node {
                            walk(a, plan, mask);
                        }
                    }
                    if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                        walk(g.body(), plan, mask);
                    }
                }
                NodeView::FusedKernel(k) => {
                    for c in k.feeders() {
                        walk(c, plan, mask);
                    }
                }
                _ => n.for_each_child(&mut |c| walk(c, plan, mask)),
            });
        }
        walk(call, self, mask);
    }
}

/// External bindings read by a pure callback runner.
#[derive(Debug, Clone)]
struct ExternalDeps {
    ids: Box<[BindId]>,
}

#[derive(Debug, Clone)]
struct PureInfo {
    has_select: bool,
    external: ExternalDeps,
}

#[derive(Debug, Clone, Copy, Default)]
struct ExternalActivity {
    /// Any live external input was delivered this cycle.
    any: bool,
    /// Any live external input stood moved this cycle.
    moved: bool,
    /// Any live external input has a late fire queued for this cycle.
    late: bool,
}

// XCR gemini for gemini: [bug/high] `external_activity` inspects every static binding in
// `ExternalDeps::ids`, including captures that belong only to dormant `select` arms
// inside a `PureRunner` (`MapQ` and `FoldQ`). When a dormant arm's capture fires or
// arrives `Tag::MOVED`, `PureRunner` evaluates its body on an unmarked boundary, where
// inner `Bind` nodes queue `RtOp::NotifySet` (crashing `GRAPHIX_PRUNE=audit` in both
// default and `--no-fusion` runs) and `genuine_moved` from dormant `ext.moved` can tag
// an unchanged collection result `Tag::MOVED`. Gate `PureRunner` external activity and
// `genuine_moved` on live reads of active arms rather than all static captures across
// sleeping arms, and avoid queuing `Notify::Roots` for `PureRunner`-local bindings that
// cannot be externally referenced. probe:
// design/review-2026-12-12/repro/x-sleep-wake-purerunner-dormant-prune.gx
// (x-sleep-wake-07)
// 2026-12-13 gemini: Tracked per-select active external-dep masks in PureRunner
// (SelectPlan) so external_activity only watches live arms and suppresses Notify::Roots
// via Event::local_only; pinned in
// lang::cr_w2c::x_sleep_wake_07_purerunner_dormant_arm_clean.
fn external_activity(
    ctx: &ExecCtx<'_>,
    deps: &ExternalDeps,
    live_mask: Option<&DepMask>,
    top_id: ExprId,
) -> ExternalActivity {
    // XCR gemini for gemini: [bug/high] When `ExternalDeps::opaque` is true (set by
    // `inspect_pure_call` for any pure callback touching an `Abstract` type, a
    // core-trait hook, or a `compares_refs` builtin), `external_activity`
    // unconditionally returns `ExternalActivity { any: true, moved: true, .. }` even on
    // quiet cycles. In `MapQ::update` and `FoldQ::update`, `ext.moved` forces
    // `genuine_moved`/`genuine_base` true so `normalize_pure_tag` preserves the
    // synthetic `Tag::MOVED` injected by `PureRunner::eval`, emitting `Tag::STALE |
    // Tag::MOVED` and running core-trait hooks on every unpruned cycle while walk
    // pruning skips the unmarked boundary. This panics under `GRAPHIX_PRUNE=audit`,
    // diverges between pruned and unpruned walks (unpruned livelocks forever when an
    // earlier reader observes the result via late fires), and livelocks even under
    // default `GRAPHIX_PRUNE=on` when the callback reads that earlier binding. Remove
    // `ExternalDeps::opaque` once `compared_refs` is rejected from `inspect_pure_call`,
    // or never fabricate `any`/`moved` on quiet cycles. probe:
    // design/review-2026-12-12/repro/x-prune-puremap-opaque-livelock.gx (x-prune-02)
    // 2026-12-13 gemini: Removed ExternalDeps::opaque from pure collection callbacks so
    // quiet cycles never fabricate any/moved or livelock; pinned in
    // lang::cr_w2c::x_prune_02_puremap_abstract_eq_no_livelock.
    let mut act = ExternalActivity::default();
    for (i, &id) in deps.ids.iter().enumerate() {
        if live_mask.is_some_and(|m| !m.get(i)) {
            continue;
        }
        if let Some(late) = &ctx.event.late
            && ctx.event.variables.get(&id).is_none()
            && let Some(fires) = late.get(&ctx.event.variables.var_of(id).id())
        {
            for (r, tv) in fires {
                if r.root == top_id {
                    act.any = true;
                    act.late = true;
                    act.moved |= tv.tag().moved();
                    if act.moved {
                        break;
                    }
                }
            }
        }
        if let Some(VarRead::Delivered(tv)) = read_var(ctx, &id) {
            act.any = true;
            act.moved |= tv.tag().moved();
        }
    }
    act
}

/// Current non-bottom function value held by `callback_id`.
fn callback_value(ctx: &ExecCtx<'_>, callback_id: BindId) -> Option<Value> {
    let tv = read_var(ctx, &callback_id)?.production(ctx, &callback_id);
    (!tv.tag().is_bottom()).then(|| tv.value_cloned())
}

/// Prebind a slot call site: from its constant `fnode`, or from `fv` for a
/// dynamically bound callback.
fn prebind_slot(call: &mut Node, ctx: &mut CompileCtx, fv: Option<Value>) {
    let Some(cs) = call.downcast_mut::<CallNode>().and_then(CallNode::call_mut) else {
        return;
    };
    match fv {
        Some(v) => cs.prebind_value(ctx, v),
        None => cs.prebind(ctx),
    }
}

/// Walk a bound slot call and decide whether it is pure enough to share one
/// instance across all elements: sync, stateless, no IO/events, no escaping
/// references/closures, no dynamic deref subscriptions, no nested collections,
/// no recursive or unresolved calls, and no stateful fused kernels.
fn inspect_pure_call(
    call: &Node,
    callback_id: BindId,
    slot_ids: &[BindId],
    ctx: &ExecCtx<'_>,
) -> Option<(Box<[BindId]>, PureInfo)> {
    struct State {
        visited: LPooled<IntSet<LambdaInstanceId>>,
        has_select: bool,
    }
    // XCR gemini for gemini: [bug/high] `inspect_pure_call::walk` and `walk_selects`
    // descend through `for_each_child`/`for_each_child_mut` and across `CallSite` edges
    // into `GXLambda` bodies without `stack::ensure_sufficient`. Because a call chain
    // of functions each within the parser nesting cap can build an arbitrarily deep
    // pure node tree, passing it as a collection callback passes `--check` and direct
    // invocation but aborts the runtime thread with a fatal stack overflow under both
    // default fusion and `--no-fusion`. Wrap both `inspect_pure_call::walk` and
    // `walk_selects` in `crate::stack::ensure_sufficient` (or use explicit worklists).
    // probe: design/review-2026-12-12/repro/x-stack-collection-walk-deep.sh
    // (x-stack-04)
    // 2026-12-13 gemini: Wrapped inspect_pure_call::walk, walk_selects, and
    // SelectPlan::build::walk in stack::ensure_sufficient; pinned in
    // lang::cr_w2c::x_stack_04_deep_pure_collection_walk_no_overflow.
    fn walk(n: &Node, ctx: &ExecCtx<'_>, st: &mut State) -> bool {
        crate::stack::ensure_sufficient(|| {
            let env = &ctx.env;
            let children = |n: &Node, st: &mut State| {
                let mut ok = true;
                n.for_each_child(&mut |c| {
                    if ok {
                        ok = walk(c, ctx, st);
                    }
                });
                ok
            };
            match n.view() {
                NodeView::CallSite(cs) => {
                    if cs.is_recursive_edge() {
                        return false;
                    }
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) && !walk(cs.fnode(), ctx, st)
                    {
                        return false;
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node
                            && !walk(a, ctx, st)
                        {
                            return false;
                        }
                    }
                    match cs.resolved_apply() {
                        Some(ApplyView::BuiltIn(name)) => {
                            if !matches!(ctx.builtin_effect(name), Effect::Stateless(_)) {
                                return false;
                            }
                            if let Some(start) = ctx.builtin_eq_arg(name)
                                && cs.args.iter().any(|(k, a)| {
                                    matches!(k, ArgKey::Positional(i) if *i >= start)
                                        && a.node
                                            .as_ref()
                                            .is_some_and(|n| n.typ().compares_refs(env))
                                })
                            {
                                return false;
                            }
                            true
                        }
                        Some(ApplyView::Lambda(g)) => {
                            if st.visited.insert(g.instance_id()) {
                                walk(g.body(), ctx, st)
                            } else {
                                true
                            }
                        }
                        None | Some(ApplyView::Opaque) => false,
                    }
                }
                NodeView::FusedKernel(k) => {
                    let f = k.facts();
                    if k.has_state() || f.raises || f.io || f.recurses {
                        return false;
                    }
                    k.feeders().iter().all(|c| walk(c, ctx, st))
                }
                NodeView::Select(_) => {
                    st.has_select = true;
                    children(n, st)
                }
                // XCR gemini for gemini: [bug/high] `inspect_pure_call` admits
                // `NodeView::Eq` and `NodeView::Ne` when `compared_refs` holds, sharing one
                // `PureRunner` across every element. Because `Eq`/`Ne` over references
                // dynamically subscribes to moving place reference cells via `TargetWatch`
                // and `PureRunner::reset` sleeps the shared node between elements
                // (`TargetWatch::release`), only the last element's moving place references
                // remain subscribed after the pass. When an earlier element's moving
                // reference later moves while the collection itself is unchanged, neither
                // `MapQ`/`FoldQ`'s `Prune` boundary nor its root is marked, so walk pruning
                // skips the update and returns stale results (and `GRAPHIX_PRUNE=audit`
                // panics). Return `false` from `inspect_pure_call` for `NodeView::Eq` and
                // `NodeView::Ne` when `compared_refs` holds (matching `NodeView::Deref`) so
                // collections comparing references use per-element slots. probe:
                // design/review-2026-12-12/repro/x-prune-puremap-ref-eq-targetwatch.gx
                // (x-prune-01)
                // 2026-12-13 gemini: Rejected Eq/Ne with compared_refs from
                // inspect_pure_call so reference-comparing callbacks use per-element slots
                // with intact TargetWatch subscriptions; pinned in
                // lang::cr_w2c::x_prune_01_puremap_ref_eq_tracks_moving_places.
                NodeView::Eq(o) => {
                    if compared_refs(env, o.lhs.typ(), o.rhs.typ()) {
                        return false;
                    }
                    children(n, st)
                }
                NodeView::Ne(o) => {
                    if compared_refs(env, o.lhs.typ(), o.rhs.typ()) {
                        return false;
                    }
                    children(n, st)
                }
                NodeView::Lt(_)
                | NodeView::Gt(_)
                | NodeView::Lte(_)
                | NodeView::Gte(_)
                | NodeView::StringInterpolate(_)
                | NodeView::Map(_)
                | NodeView::MapRef(_)
                | NodeView::TypeCast(_) => children(n, st),
                NodeView::Qop(q) => !q.raises() && children(n, st),
                NodeView::Module(m) => !analysis::is_dynamic_module(m) && children(n, st),
                NodeView::ByRef(_)
                | NodeView::Deref(_)
                | NodeView::Lambda(_)
                | NodeView::MapQ(_)
                | NodeView::FoldQ(_)
                | NodeView::Connect(_)
                | NodeView::ConnectDeref(_)
                | NodeView::Catch(_)
                | NodeView::SeqGuard(_)
                | NodeView::SeqAbort(_)
                | NodeView::SeqMachine(_)
                | NodeView::SeqCapture(_)
                | NodeView::Sample(_)
                | NodeView::Any(_) => false,
                NodeView::Bind(_)
                | NodeView::Block(_)
                | NodeView::ExplicitParens(_)
                | NodeView::ForkControl(_)
                | NodeView::Never(_)
                | NodeView::Struct(_)
                | NodeView::StructWith(_)
                | NodeView::Tuple(_)
                | NodeView::Variant(_)
                | NodeView::Construct(_)
                | NodeView::Array(_)
                | NodeView::ListLit(_)
                | NodeView::StructRef(_)
                | NodeView::TupleRef(_)
                | NodeView::ArrayRef(_)
                | NodeView::ArraySlice(_)
                | NodeView::Ref(_)
                | NodeView::Add(_)
                | NodeView::Sub(_)
                | NodeView::Mul(_)
                | NodeView::Div(_)
                | NodeView::Mod(_)
                | NodeView::CheckedAdd(_)
                | NodeView::CheckedSub(_)
                | NodeView::CheckedMul(_)
                | NodeView::CheckedDiv(_)
                | NodeView::CheckedMod(_)
                | NodeView::And(_)
                | NodeView::Or(_)
                | NodeView::Not(_)
                | NodeView::Neg(_)
                | NodeView::Constant(_)
                | NodeView::TypeDef(_)
                | NodeView::Impl(_)
                | NodeView::Nop(_) => children(n, st),
            }
        })
    }
    let mut st = State { visited: LPooled::take(), has_select: false };
    if !walk(call, ctx, &mut st) {
        return None;
    }
    let mut refs = Refs::default();
    refs.bound.extend(slot_ids.iter().copied());
    call.refs(&mut refs);
    if refs.bound.iter().any(|&id| ctx.var_written(id)) {
        return None;
    }
    let own_binds: Box<[BindId]> = refs.bound.iter().copied().collect();
    let mut external_ids: LPooled<Vec<BindId>> = refs
        .refed
        .iter()
        .copied()
        .filter(|id| !refs.bound.contains(id) && *id != callback_id)
        .collect();
    external_ids.sort_unstable();
    external_ids.dedup();
    let external_ids: Box<[BindId]> = external_ids.drain(..).collect();
    Some((
        own_binds,
        PureInfo {
            has_select: st.has_select,
            external: ExternalDeps { ids: external_ids },
        },
    ))
}

/// Visit every `Select` inside a pure runner's call tree.
fn walk_selects(n: &mut Node, f: &mut impl FnMut(&mut Select)) {
    crate::stack::ensure_sufficient(|| {
        if let Some(p) = n.as_prune_mut() {
            return walk_selects(p.child_mut(), f);
        }
        if let Some(CallNode::Lowered(inner, _)) = n.downcast_mut::<CallNode>() {
            return walk_selects(inner, f);
        }
        if let Some(sel) = n.downcast_mut::<Select>() {
            f(sel);
        }
        if let Some(cs) = n.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
            && let Some(apply) = cs.callee.apply_mut()
        {
            apply.for_each_body_mut(&mut |body| walk_selects(body, f));
        }
        n.for_each_child_mut(&mut |c| walk_selects(c, f));
    });
}

/// Activation-budget charge for a collection slot whose call does not hold its
/// own lambda activation (an unbound shell or a builtin callee).
#[derive(Debug, Default)]
struct SlotCharge(Option<usize>);

impl SlotCharge {
    fn for_kind(kind: &CallKind) -> Self {
        match kind {
            CallKind::Slot(_) => Self(crate::stack::activation_born()),
            CallKind::Prototype(_) => Self(None),
        }
    }

    fn is_lambda(call: &Node) -> bool {
        matches!(
            call.view(),
            NodeView::CallSite(site)
                if matches!(site.resolved_apply(), Some(ApplyView::Lambda(_)))
        )
    }

    fn is_bound(call: &Node) -> bool {
        matches!(call.view(), NodeView::CallSite(site) if site.resolved_apply().is_some())
    }

    fn release(&mut self, control: &Arc<crate::Control>) {
        if self.0.take() == Some(Arc::as_ptr(control) as usize) {
            control.activation_died();
        }
    }

    /// Release any shell charge before a bind/rebind so instantiating a lambda
    /// does not transiently double-charge the slot.
    fn prepare_bind(
        &mut self,
        control: &Arc<crate::Control>,
        call: &Node,
        rebound: bool,
    ) {
        if self.0.is_some() && (rebound || !Self::is_bound(call)) {
            self.release(control);
        }
    }

    /// Hold the charge iff the slot does not hold a lambda instance (which
    /// charges itself on instantiation).
    fn settle(&mut self, control: &Arc<crate::Control>, call: &Node) {
        if Self::is_lambda(call) {
            self.release(control);
        } else if self.0.is_none() {
            self.0 = crate::stack::activation_born();
        }
    }
}

/// One reusable callback instance evaluated across elements in order (or per
/// worker chunk when forked).
#[derive(Debug)]
struct PureRunner {
    acc_id: Option<BindId>,
    ids: ArgIds,
    call: Node,
    own_binds: Box<[BindId]>,
    select_plan: Option<SelectPlan>,
    used: bool,
    charge: SlotCharge,
}

impl PureRunner {
    fn try_from_map(
        slot: Slot,
        callback_id: BindId,
        ctx: &ExecCtx<'_>,
    ) -> std::result::Result<(Self, PureInfo), Slot> {
        let Some((own_binds, info)) =
            inspect_pure_call(&slot.call, callback_id, &slot.ids, ctx)
        else {
            return Err(slot);
        };
        let select_plan = (info.has_select && !info.external.ids.is_empty())
            .then(|| SelectPlan::build(&slot.call, &info.external.ids));
        Ok((
            Self {
                acc_id: None,
                ids: slot.ids,
                call: slot.call,
                own_binds,
                select_plan,
                used: false,
                charge: slot.charge,
            },
            info,
        ))
    }

    fn try_from_fold(
        slot: FoldSlot,
        callback_id: BindId,
        ctx: &ExecCtx<'_>,
    ) -> std::result::Result<(Self, PureInfo), FoldSlot> {
        let mut all_ids: SmallVec<[BindId; 3]> = smallvec![slot.acc_id];
        all_ids.extend(slot.element_ids.iter().copied());
        let Some((own_binds, info)) =
            inspect_pure_call(&slot.call, callback_id, &all_ids, ctx)
        else {
            return Err(slot);
        };
        let select_plan = (info.has_select && !info.external.ids.is_empty())
            .then(|| SelectPlan::build(&slot.call, &info.external.ids));
        Ok((
            Self {
                acc_id: Some(slot.acc_id),
                ids: slot.element_ids,
                call: slot.call,
                own_binds,
                select_plan,
                used: false,
                charge: slot.charge,
            },
            info,
        ))
    }

    fn always_mask(&self) -> DepMask {
        self.select_plan.as_ref().map(|p| p.always_mask.clone()).unwrap_or_default()
    }

    fn record_live(&self, mask: &mut DepMask) {
        if let Some(plan) = &self.select_plan {
            plan.collect_live(&self.call, mask);
        }
    }

    fn is_retired(&self) -> bool {
        matches!(self.call.view(), NodeView::CallSite(site) if site.is_retired())
    }

    fn bound_def(&self) -> Option<&Value> {
        match self.call.view() {
            NodeView::CallSite(site) => site.bound_def(),
            _ => None,
        }
    }

    fn clear_locals(&self, ctx: &mut ExecCtx<'_>) {
        for &id in &self.own_binds {
            ctx.event.variables.remove(&id);
            ctx.rt.store_remove(&id);
        }
    }

    fn begin_pass(&mut self) {
        walk_selects(&mut self.call, &mut Select::set_arms_dormant);
    }

    fn reset(&mut self, ctx: &mut ExecCtx<'_>, has_select: bool) {
        self.clear_locals(ctx);
        if has_select {
            // Clear `selected` before `sleep` so `Select::sleep` does not
            // mark arms taken by earlier elements of this pass dormant.
            walk_selects(&mut self.call, &mut Select::reset_for_reuse);
        }
        self.call.sleep(ctx);
    }

    #[allow(clippy::too_many_arguments)]
    fn eval(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        acc: Option<TagValue>,
        args: Args,
        elem_tag: Tag,
        is_fresh: bool,
        standing: View,
        has_select: bool,
    ) -> TagValue {
        if self.used {
            self.reset(ctx, has_select);
        }
        self.used = true;
        // Local deliveries are private to this element's evaluation: clearing
        // event.root keeps store_fire from treating the runner's already-visited
        // boundaries as passed readers and queuing late fires into the next cycle.
        let saved_root = ctx.event.root.take();
        let saved_local = std::mem::replace(&mut ctx.event.local_only, true);
        if let (Some(acc_id), Some(acc_tv)) = (self.acc_id, acc) {
            let acc_deliver = if acc_tv.tag().triggers() {
                acc_tv
            } else if acc_tv.tag().is_bottom() {
                TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true))
            } else {
                TagValue::tagged(acc_tv.value_cloned(), Tag::MOVED)
            };
            ctx.deliver(acc_id, acc_deliver, Notify::Walk);
        }
        let deliver_tag = if elem_tag.triggers() { elem_tag } else { Tag::MOVED };
        for (&id, value) in self.ids.iter().zip(args) {
            ctx.deliver(id, TagValue::tagged(value, deliver_tag), Notify::Walk);
        }
        let res = if is_fresh {
            ctx.enter_body(|ctx| self.call.update(ctx).clone())
        } else {
            ctx.under(standing, |ctx| self.call.update(ctx).clone())
        };
        ctx.event.local_only = saved_local;
        ctx.event.root = saved_root;
        res
    }

    fn refs(&self, refs: &mut Refs) {
        if let Some(acc) = self.acc_id {
            refs.bound.insert(acc);
        }
        refs.bound.extend(self.ids.iter().copied());
        self.call.refs(refs);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>, has_select: bool) {
        if has_select {
            walk_selects(&mut self.call, &mut Select::set_arms_dormant);
        }
        self.call.sleep(ctx);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        if let Some(acc) = &self.acc_id {
            ctx.rt.store_release(acc);
        }
        for id in self.ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

/// Random-access view of a collection's element arguments for chunked
/// parallel evaluation; O(1) zero-copy for `ValArray` and `IndexRange`,
/// materialized once only when a walked collection (`List`, `Map`) forks.
enum SourceArgs<'a, C> {
    Direct(&'a C),
    Materialized(LPooled<Vec<Args>>),
}

impl<'a, C: MapCollection> SourceArgs<'a, C> {
    fn of(source: &'a C) -> Self {
        if source.len() == 0 || source.get_args(0).is_some() {
            Self::Direct(source)
        } else {
            Self::Materialized(source.slot_args().collect())
        }
    }

    fn get(&self, index: usize) -> Args {
        match self {
            Self::Direct(c) => c.get_args(index).expect("Direct requires O(1) get_args"),
            Self::Materialized(v) => v[index].clone(),
        }
    }
}

/// Strip a synthetic `Tag::MOVED` (injected solely to carry element values
/// across a shared runner) when no real input moved.
#[inline]
fn normalize_pure_tag(raw: Tag, genuine_moved: bool) -> Tag {
    if raw.triggers() || genuine_moved {
        raw
    } else if raw.is_bottom() {
        Tag::STALE_BOTTOM
    } else {
        Tag::STALE
    }
}

/// Whether a pure runner's dynamic callback stayed unchanged, re-delivered the
/// same definition, or changed (including while paused or asleep, or retired).
#[derive(Clone, Copy, PartialEq, Eq)]
enum CallbackState {
    Unchanged,
    SameDelivered { moved: bool },
    Changed,
}

fn callback_state_of(
    ctx: &ExecCtx<'_>,
    prototype: &Node,
    retired: bool,
    bound_def: Option<&Value>,
    callback_id: BindId,
) -> CallbackState {
    if retired {
        return CallbackState::Changed;
    }
    if matches!(CallKind::slot(ctx, prototype), CallKind::Slot(Some(_))) {
        return CallbackState::Unchanged;
    }
    let Some(read) = read_var(ctx, &callback_id) else {
        return CallbackState::Changed;
    };
    let tv = read.production(ctx, &callback_id);
    if tv.tag().is_bottom() || bound_def != Some(&tv.value_cloned()) {
        return CallbackState::Changed;
    }
    match read {
        VarRead::Delivered(dtv) | VarRead::Late(dtv) => {
            CallbackState::SameDelivered { moved: dtv.tag().moved() }
        }
        VarRead::Standing(_) => CallbackState::Unchanged,
    }
}

fn callback_state(
    ctx: &ExecCtx<'_>,
    prototype: &Node,
    runner: &PureRunner,
    callback_id: BindId,
) -> CallbackState {
    callback_state_of(
        ctx,
        prototype,
        runner.is_retired(),
        runner.bound_def(),
        callback_id,
    )
}

#[derive(Debug)]
struct PureMap {
    runners: SmallVec<[PureRunner; 1]>,
    info: PureInfo,
    live_mask: Option<DepMask>,
    len: usize,
}

impl PureMap {
    fn new(runner: PureRunner, info: PureInfo) -> Self {
        let live_mask = (info.has_select && !info.external.ids.is_empty())
            .then(|| DepMask::all(info.external.ids.len()));
        Self { runners: smallvec![runner], info, live_mask, len: 0 }
    }

    fn ensure_runners(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        count: usize,
        callback: &Callback,
        element_types: &[Type],
        prototype: &Node,
    ) {
        if self.runners.len() >= count {
            return;
        }
        let kind = CallKind::slot(ctx, prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => self.runners[0].bound_def().cloned(),
        };
        let mut added = false;
        while self.runners.len() < count {
            if ctx.interrupted() {
                break;
            }
            let mut slot = Slot::new(ctx, callback, element_types, kind.clone());
            slot.charge.prepare_bind(&ctx.control, &slot.call, false);
            prebind_slot(&mut slot.call, ctx, fv.clone());
            slot.charge.settle(&ctx.control, &slot.call);
            match PureRunner::try_from_map(slot, callback.id, ctx) {
                Ok((runner, _)) => {
                    self.runners.push(runner);
                    added = true;
                }
                Err(mut slot) => {
                    slot.delete(ctx);
                    break;
                }
            }
        }
        if added {
            ctx.apply_deferred();
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        for r in self.runners.iter_mut() {
            r.delete(ctx);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        let has_select = self.info.has_select;
        for r in self.runners.iter_mut() {
            r.sleep(ctx, has_select);
        }
    }

    fn refs(&self, refs: &mut Refs) {
        for r in self.runners.iter() {
            r.refs(refs);
        }
    }
}

#[derive(Debug)]
enum MapSlots {
    Empty,
    PerElement(LPooled<Vec<Slot>>),
    Pure(PureMap),
}

impl MapSlots {
    fn is_empty(&self) -> bool {
        matches!(self, Self::Empty)
    }

    fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::PerElement(slots) => slots.len(),
            Self::Pure(pure) => pure.len,
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.call.sleep(ctx);
                }
            }
            Self::Pure(pure) => pure.sleep(ctx),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.delete(ctx);
                }
            }
            Self::Pure(pure) => pure.delete(ctx),
        }
    }

    fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter() {
                    refs.bound.extend(slot.ids.iter().copied());
                    slot.call.refs(refs);
                }
            }
            Self::Pure(pure) => pure.refs(refs),
        }
    }
}

#[derive(Debug)]
struct PureFold {
    runner: PureRunner,
    info: PureInfo,
    live_mask: Option<DepMask>,
    len: usize,
}

impl PureFold {
    fn new(runner: PureRunner, info: PureInfo) -> Self {
        let live_mask = (info.has_select && !info.external.ids.is_empty())
            .then(|| DepMask::all(info.external.ids.len()));
        Self { runner, info, live_mask, len: 0 }
    }
}

#[derive(Debug)]
enum FoldSlots {
    Empty,
    PerElement(LPooled<Vec<FoldSlot>>),
    Pure(PureFold),
}

impl FoldSlots {
    fn is_empty(&self) -> bool {
        matches!(self, Self::Empty)
    }

    fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::PerElement(slots) => slots.len(),
            Self::Pure(pure) => pure.len,
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.call.sleep(ctx);
                }
            }
            Self::Pure(pure) => pure.runner.sleep(ctx, pure.info.has_select),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.delete(ctx);
                }
            }
            Self::Pure(pure) => pure.runner.delete(ctx),
        }
    }

    fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter() {
                    refs.bound.insert(slot.acc_id);
                    refs.bound.extend(slot.element_ids.iter().copied());
                    slot.call.refs(refs);
                }
            }
            Self::Pure(pure) => pure.runner.refs(refs),
        }
    }
}

#[derive(Debug)]
struct Slot {
    /// The variables its call reads of the collection ([`Args`]).
    ids: ArgIds,
    call: Node,
    state: SlotState,
    charge: SlotCharge,
}

/// The arguments a slot's call takes of its collection, from the
/// callback's `first`: each variable and the node that reads it.
fn element_args(
    ctx: &mut CompileCtx,
    callback: &Callback,
    first: usize,
    element_types: &[Type],
) -> (ArgIds, SmallVec<[Node; 2]>) {
    let names: &[&str] = match element_types.len() {
        1 => &["collection_element"],
        _ => &["collection_key", "collection_value"],
    };
    let (mut ids, mut args) = (ArgIds::new(), SmallVec::new());
    for (i, (name, typ)) in names.iter().zip(element_types).enumerate() {
        let (id, element) = callback.slot_arg(ctx, first + i, name, typ);
        ids.push(id);
        args.push(element);
    }
    (ids, args)
}

impl Slot {
    fn new(
        ctx: &mut CompileCtx,
        callback: &Callback,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let charge = SlotCharge::for_kind(&kind);
        let (ids, args) = element_args(ctx, callback, 0, element_types);
        let call = callback.call(ctx, args, kind);
        Self { ids, call, state: SlotState::Bottom, charge }
    }

    fn prebind_in(&mut self, ctx: &mut CompileCtx) {
        self.charge.prepare_bind(&ctx.control, &self.call, false);
        if let Some(cs) =
            self.call.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
        {
            cs.prebind(ctx);
        }
        self.charge.settle(&ctx.control, &self.call);
    }

    /// The slot's value; `finish` runs only once every slot holds one.
    fn value(&self) -> &Value {
        self.state.value().expect("finish runs once every slot holds a value")
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        for id in self.ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

/// The parameters a fused loop binds under a prototype's variables.
fn bound_params(ids: &[BindId]) -> SmallVec<[CallbackParam<'static>; 2]> {
    ids.iter().map(|id| CallbackParam::bound(literal!("__elem"), *id)).collect()
}

/// The types of what a slot's call takes of its collection and the
/// prototype's variables for them, as an image holds them.
fn encode_elements(
    types: &[Type],
    ids: &[BindId],
    buf: &mut ImageBuf,
) -> Result<(), PackError> {
    (types.len() as u8).encode(buf)?;
    for (t, id) in types.iter().zip(ids) {
        t.encode(buf)?;
        id.encode(buf)?;
    }
    Ok(())
}

/// See [`encode_elements`].
fn decode_elements(
    expected: usize,
    buf: &mut &[u8],
) -> Result<(ArgTypes, ArgIds), PackError> {
    let n = u8::decode(buf)? as usize;
    if n != expected {
        return Err(PackError::InvalidFormat);
    }
    let (mut types, mut ids) = (ArgTypes::new(), ArgIds::new());
    for _ in 0..n {
        types.push(Type::decode(buf)?);
        ids.push(BindId::decode(buf)?);
    }
    Ok((types, ids))
}

#[derive(Debug)]
pub struct MapQBase {
    pub(crate) source: Node,
    pub(crate) prototype: Node,
    op: MapOp,
    flavor: Flavor,
    /// What a slot's call takes of the collection ([`Args`]).
    element_types: ArgTypes,
    prototype_ids: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
    check_keys: bool,
}

impl MapQBase {
    fn with(
        source: Node,
        prototype: Node,
        op: MapOp,
        flavor: Flavor,
        element_types: ArgTypes,
        prototype_ids: ArgIds,
        spec: Arc<Expr>,
        typ: Type,
        check_keys: bool,
    ) -> Self {
        Self {
            source,
            prototype,
            op,
            flavor,
            element_types,
            prototype_ids,
            spec,
            typ,
            check_keys,
        }
    }

    /// The source and the prototype, in check order.
    fn nodes_mut(&mut self) -> [&mut Node; 2] {
        [&mut self.source, &mut self.prototype]
    }

    pub(crate) fn flavor(&self) -> Flavor {
        self.flavor
    }

    pub(crate) fn prototype_ids(&self) -> &[BindId] {
        &self.prototype_ids
    }

    /// The fused loop for a call site's intrinsic call; `recursion` is
    /// the prototype call and the name of the recursion the slots call,
    /// where the call names it bare.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite,
        recursion: Option<(&CallSite, BindId)>,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let Some(source) = callsite.arg_positional(0) else {
            return Ok(None);
        };
        let prev = cx.swap_collection_site(Some(callsite.spec.id));
        let r = match recursion {
            Some((call, name)) => self.emit_recursion(source, call, name, cx),
            None => self.emit(source, &callsite.spec, cx),
        };
        cx.swap_collection_site(prev);
        r
    }

    /// The loop whose slots make the prototype's `call` of the recursion
    /// the collection's call names `name` (`CallSite::recursion_callback`),
    /// each over its element.
    fn emit_recursion(
        &self,
        source: &Node,
        call: &CallSite,
        name: BindId,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) || cx.recursion_kernel(call, name).is_none() {
            return Ok(None);
        }
        let params = bound_params(&self.prototype_ids);
        let prev = cx.swap_recursion_call(Some((call.spec().id, name)));
        let r = self.emit_op(source, &self.prototype, &params, cx);
        cx.swap_recursion_call(prev);
        r
    }

    fn emit(
        &self,
        source: &Node,
        spec: &Expr,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) {
            return Ok(None);
        }
        let Some(callback) = callback(&self.prototype) else { return Ok(None) };
        let Some(params) = callback_params(callback, 0, self.element_types.len(), spec)?
        else {
            return Ok(None);
        };
        self.emit_op(source, callback.body(), &params, cx)
    }

    /// The loop of this traversal over `source`, each slot running `body`
    /// with what it takes of the collection bound as `params`.
    fn emit_op(
        &self,
        source: &Node,
        body: &Node,
        params: &[CallbackParam],
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let (et, flavor) = (&self.element_types[..], self.flavor);
        let elements = Elements { params, types: et };
        match self.op {
            MapOp::Init => emit_init_kind(cx, source, body, elements, flavor),
            MapOp::Map => emit_map_kind(cx, source, body, elements, flavor),
            MapOp::Filter => emit_filter_kind(cx, source, body, elements, flavor),
            MapOp::FilterMap => emit_filter_map_kind(cx, source, body, elements, flavor),
            MapOp::FlatMap => emit_flat_map_kind(cx, source, body, elements, flavor),
            MapOp::Find => emit_find_kind(cx, source, body, elements, flavor),
            MapOp::FindMap => emit_find_map_kind(cx, source, body, elements, flavor),
        }
    }

    pub(crate) fn callback(&self) -> Option<&GXLambda> {
        callback(&self.prototype)
    }

    /// The traversal's result once every slot holds a value.
    fn finish<'a, C: MapCollection>(
        &self,
        mut vals: impl Iterator<Item = &'a Value> + Clone,
        source: &C,
    ) -> Option<Value> {
        let taken = |v: &Value| matches!(v, Value::Bool(true));
        let not_null = |v: &&Value| !matches!(v, Value::Null);
        let mut elems: LPooled<Vec<Value>> = match self.op {
            MapOp::Init | MapOp::Map => vals.cloned().collect(),
            MapOp::Filter => return source.kept(self.flavor, vals.map(taken)),
            MapOp::FilterMap => vals.filter_map(kept).cloned().collect(),
            MapOp::FlatMap if self.flavor == Flavor::CMap => {
                let maps = vals.filter_map(|v| match v {
                    Value::Map(m) => Some(m),
                    _ => None,
                });
                let entries = maps.flat_map(|m| m.into_iter());
                let mut kv = entries.map(|(k, v)| (k.clone(), v.clone())).collect();
                return Some(entries_to_map(&mut kv));
            }
            MapOp::FlatMap => {
                let mut elems = LPooled::take();
                for v in vals {
                    self.flavor.extend(&mut elems, v)
                }
                elems
            }
            MapOp::Find => {
                let found = vals.zip(source.slot_args()).find(|(v, _)| taken(v));
                return Some(found.and_then(|(_, a)| C::found(a)).unwrap_or(Value::Null));
            }
            MapOp::FindMap => {
                let found = vals.find(not_null);
                return Some(found.cloned().unwrap_or(Value::Null));
            }
        };
        self.flavor.build(&mut elems, self.check_keys, Some(&self.spec))
    }
}

#[derive(Debug)]
struct MapQ<C: MapCollection> {
    slept: WakeBit,
    base: MapQBase,
    callback: Callback,
    slots: MapSlots,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    fork: SlotSite,
}

impl<C: MapCollection> MapQ<C> {
    fn with(base: MapQBase, callback: Callback) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            slots: MapSlots::Empty,
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            fork: SlotSite::default(),
        })
    }

    fn new(
        intrinsic: CollectionIntrinsic,
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Gc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node> {
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a map intrinsic")
        };
        if typ.args.len() != 2 || args.len() != 2 {
            bail!("collection map intrinsic requires two arguments")
        }
        let element_types = C::slot_types(&ctx.env, typ)?;
        let (source_id, callback) =
            Callback::of_args(&ctx.env, scope, top_id, typ, args, &element_types)?;
        let source = genn::reference(ctx, source_id, typ.args[0].typ.clone(), top_id);
        let prototype =
            Slot::new(ctx, &callback, &element_types, CallKind::Prototype(prototype));
        let base = MapQBase::with(
            source,
            prototype.call,
            op,
            flavor,
            element_types,
            prototype.ids,
            spec,
            typ.rtype.clone(),
            true,
        );
        Ok(Self::with(base, callback))
    }

    fn image_decode(
        intrinsic: CollectionIntrinsic,
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, prototype) = (decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_ids) = decode_elements(C::SLOT_ARITY, buf)?;
        let base = MapQBase::with(
            source,
            prototype,
            op,
            flavor,
            element_types,
            prototype_ids,
            Arc::new(Expr::decode(buf)?),
            Type::decode(buf)?,
            bool::decode(buf)?,
        );
        let callback = Callback::image_decode(ctx, buf)?;
        if callback.typ.args.len() != C::SLOT_ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Self::with(base, callback))
    }

    fn finish_vals<'a>(
        &self,
        ctx: &mut ExecCtx<'_>,
        vals: impl Iterator<Item = &'a Value> + Clone,
    ) -> Option<Value> {
        with_value_hooks(ctx, || self.base.finish(vals, &self.current))
    }

    fn build_candidate(&self, ctx: &mut ExecCtx<'_>) -> Slot {
        let kind = CallKind::slot(ctx, &self.base.prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => callback_value(ctx, self.callback.id),
        };
        let mut slot = Slot::new(ctx, &self.callback, &self.base.element_types, kind);
        slot.charge.prepare_bind(&ctx.control, &slot.call, false);
        prebind_slot(&mut slot.call, ctx, fv);
        slot.charge.settle(&ctx.control, &slot.call);
        ctx.apply_deferred();
        slot
    }
}

/// Fold one slot production into the collection's tag via [`Tag::join`].
fn merge_tag(current: Option<Tag>, next: Tag) -> Option<Tag> {
    Some(match current {
        None => next,
        Some(tag) => tag.join(next),
    })
}

/// Update `slots`, in order or forked where the site's plans say: the
/// join of their triggering productions, or `None` when an interrupt
/// stopped the loop. A slot at `old_len` or past it is fresh, and its
/// first dispatch is entered (`ExecCtx::enter_body`). The slots run in
/// order when `rebound`, the cycle their callback changes, and are decided
/// again once they are bound to it.
fn update_slots(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    site: &mut SlotSite,
    views: SlotViews,
    rebound: bool,
) -> Option<Option<Tag>> {
    if rebound {
        site.redecide();
        return update_slots_in_order(ctx, slots, 0, views);
    }
    if views.born.is_some() {
        return update_slots_in_order(ctx, slots, 0, views);
    }
    site.decide_siblings(ctx, slots.len(), slots.iter().take(2).map(|s| &s.call));
    if site.in_order() {
        return update_slots_in_order(ctx, slots, 0, views);
    }
    let (standing, fresh) = slots.split_at_mut(views.old_len.min(slots.len()));
    let n = standing.len();
    let production = match site.plan(ctx, n) {
        SlotPlan::Serial => update_slots_in_order(ctx, standing, 0, views)?,
        SlotPlan::Measure(t0) => {
            let r = update_slots_in_order(ctx, standing, 0, views)?;
            site.measured(t0, n);
            r
        }
        SlotPlan::Fork { grain } => {
            let (t0, mut parts) = (cost::ticks(), Parts::default());
            let r = update_ranges(ctx, standing, 0, views, grain, &mut parts)?;
            site.forked(t0, n, &parts);
            r
        }
    };
    site.fresh.run(
        ctx,
        fresh,
        n,
        production,
        |ctx, slot, at| update_slots_in_order(ctx, std::slice::from_mut(slot), at, views),
        |ctx, slots, at, grain| match grain {
            None => update_slots_in_order(ctx, slots, at, views),
            Some(grain) => {
                update_ranges(ctx, slots, at, views, grain, &mut Parts::default())
            }
        },
        merge_tags,
    )
}

fn merge_tags(a: Option<Tag>, b: Option<Tag>) -> Option<Tag> {
    match b {
        Some(tag) => merge_tag(a, tag),
        None => a,
    }
}

/// Run `update` over a collection's slots, `old_len` of them standing:
/// when the source `paused` them, they resume.
fn woken_slots<T>(
    ctx: &mut ExecCtx<'_>,
    old_len: usize,
    born: Option<&[bool]>,
    paused: bool,
    update: impl FnOnce(&mut ExecCtx<'_>, SlotViews) -> T,
) -> T {
    let outer = ctx.event.view;
    if !paused {
        let views = SlotViews {
            old_len,
            born,
            standing: outer,
            skip_idle: false,
            rebound: false,
        };
        return update(ctx, views);
    }
    // a standing slot resumes; a fresh one is entered as any body is, while
    // an enclosing birth or step stays one
    let standing = match outer {
        View::Cycle => View::Wake,
        v => v,
    };
    let views = SlotViews { old_len, born, standing, skip_idle: false, rebound: false };
    ctx.under(standing, |ctx| super::wake::in_body(ctx, |ctx| update(ctx, views)))
}

/// The view each slot updates under: a fresh slot's entry, a standing
/// one's cycle, or its wake when the source came back from bottom.
#[derive(Clone, Copy)]
struct SlotViews<'a> {
    old_len: usize,
    /// The fresh slots, where they are not the ones from `old_len` on
    /// ([`Sourced::born`]).
    born: Option<&'a [bool]>,
    standing: View,
    skip_idle: bool,
    rebound: bool,
}

impl SlotViews<'_> {
    fn fresh(self, i: usize) -> bool {
        match self.born {
            Some(born) => born.get(i).copied().unwrap_or(true),
            None => i >= self.old_len,
        }
    }

    /// Run slot `i`'s update `f`: a fresh slot is a body entered, a
    /// standing one runs under the standing view.
    fn run<T>(
        self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        f: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> T {
        if self.fresh(i) { ctx.enter_body(f) } else { ctx.under(self.standing, f) }
    }

    fn idle(self, i: usize) -> bool {
        !self.fresh(i) && self.standing == View::Cycle
    }
}

/// Update `slots`, the first at index `at`, in sibling branches of
/// `grain` slots each, adding each branch's ticks to `timed`.
fn update_ranges(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    at: usize,
    views: SlotViews,
    grain: usize,
    timed: &mut Parts,
) -> Option<Option<Tag>> {
    let n = slots.len();
    let grain = grain.max(1);
    if n < 2 * grain {
        return update_slots_in_order(ctx, slots, at, views);
    }
    let ranges = ranges(n, grain);
    let parts = crate::branch::cut(slots, &ranges);
    let parts = parts.into_iter().zip(ranges.iter().map(|r| at + r.0));
    let mut production = None;
    for (p, ticks) in crate::branch::fork_each(ctx, parts, |c, (p, at)| {
        let t0 = cost::ticks();
        let p = update_slots_in_order(c, p, at, views);
        (p, cost::ticks_since(t0))
    }) {
        timed.add(ticks);
        production = merge_tags(production, p?);
    }
    Some(production)
}

/// `0..n` in ranges of `grain`.
fn ranges(n: usize, grain: usize) -> LPooled<Vec<(usize, usize)>> {
    (0..n).step_by(grain).map(|lo| (lo, (lo + grain).min(n))).collect()
}

/// Build the instances of `fresh` slots' callbacks in compile tasks,
/// ahead of their first updates, where `site` says the builds pay for
/// it; a slot built in order binds at its first update.
fn build_fresh<S: Send>(
    ctx: &mut ExecCtx<'_>,
    fresh: &mut [S],
    site: &mut ProbeSite,
    prebind_one: fn(&mut S, &mut CompileCtx),
) {
    if fresh.is_empty() || ctx.interrupted() {
        return;
    }
    let prebind = |ctx: &mut CompileCtx, slots: &mut [S]| {
        for slot in slots {
            if ctx.control.interrupted() {
                return;
            }
            prebind_one(slot, ctx);
        }
    };
    site.run(
        ctx,
        fresh,
        0,
        (),
        |ctx, slot, _| Some(prebind(ctx, std::slice::from_mut(slot))),
        |ctx, slots, _, grain| {
            if let Some(grain) = grain {
                let ranges = ranges(slots.len(), grain);
                crate::branch::compile_each(
                    ctx,
                    crate::branch::cut(slots, &ranges),
                    prebind,
                )
            }
            Some(())
        },
        |(), ()| (),
    );
    ctx.apply_deferred();
}

fn skip_idle_slot(ctx: &mut ExecCtx<'_>, slot: &mut Slot) -> bool {
    let NodeView::CallSite(site) = slot.call.view() else { return false };
    if site.slept.is_set() || site.is_retired() || site.args.len() != slot.ids.len() {
        return false;
    }
    let passed = site.args.values().zip(slot.ids.iter()).all(|(arg, id)| {
        !arg.stage.is_default()
            && arg.node.as_ref().is_some_and(
                |node| matches!(node.view(), NodeView::Ref(r) if r.id == *id),
            )
    });
    if !passed {
        return false;
    }
    let Some(ApplyView::Lambda(callback)) = site.resolved_apply() else { return false };
    let Some(body) = callback.body().as_prune() else { return false };
    if !body.can_skip(ctx) {
        return false;
    }
    body.visit(ctx);
    if ctx.prune == PruneMode::Audit {
        let resident = match &slot.state {
            SlotState::Bottom => TagValue::phantom(),
            SlotState::Value(v) => TagValue::tagged(v.clone(), Tag::STALE),
        };
        Prune::audit(&mut slot.call, ctx, &resident);
    }
    true
}

fn update_slots_in_order(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    at: usize,
    views: SlotViews,
) -> Option<Option<Tag>> {
    let mut production = None;
    for (j, slot) in slots.iter_mut().enumerate() {
        let i = at + j;
        if ctx.interrupted() {
            return None;
        }
        if views.skip_idle && views.idle(i) && skip_idle_slot(ctx, slot) {
            continue;
        }
        slot.charge.prepare_bind(&ctx.control, &slot.call, views.rebound);
        let tv = views.run(ctx, i, |ctx| slot.call.update(ctx));
        let tag = tv.tag();
        if gxdbg_slot() {
            eprintln!(
                "SLOT call[{i}] produced tag={} fresh={}",
                tag.bits(),
                views.fresh(i)
            );
        }
        // Only triggering productions fold into the firing decision, and
        // what a wake moved into whether the quiet result moved.
        if tag.triggers() || tag.moved() {
            production = merge_tag(production, tag);
        }
        slot.state.set(tv);
        slot.charge.settle(&ctx.control, &slot.call);
    }
    Some(production)
}

impl<C: MapCollection> Update for MapQ<C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.base.source);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.base.source);
        f(&mut self.base.prototype)
    }

    /// The slots and the current collection exist only once a cycle has
    /// run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.slots.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Collection, buf);
        CollectionIntrinsic::Map(self.base.op, self.base.flavor).encode(buf)?;
        self.base.source.image_encode(buf)?;
        self.base.prototype.image_encode(buf)?;
        encode_elements(&self.base.element_types, &self.base.prototype_ids, buf)?;
        self.base.spec.encode(buf)?;
        self.base.typ.encode(buf)?;
        self.base.check_keys.encode(buf)?;
        self.callback.image_encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        let has_elements = self.slots.len() > 0;
        let su = match read_source::<C>(
            ctx,
            &mut self.base.source,
            &self.base.spec,
            &mut self.seen,
            woke,
            has_elements,
            |ctx| self.slots.sleep(ctx),
        ) {
            Ok(su) => su,
            Err(tag) => {
                if ctx.event.born() && !matches!(self.slots, MapSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.seen = SourceSeen::Absent;
                    self.fork.redecide();
                }
                return self.resident.set_bottom_as(tag);
            }
        };
        let old_len = self.slots.len();
        let new_len = su.source.len();
        let resized = old_len != new_len;
        let mut production = None;
        {
            // a resize or a return is a new result, fired as the source
            // fired; so are moved elements under a result that reads them
            let tag = su.tag.moved_if(resized || su.back);
            if resized || su.back || (self.base.op.reads_elements() && su.moved) {
                production = merge_tag(production, tag);
            }
            if new_len == 0 {
                if !matches!(self.slots, MapSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.fork.redecide();
                }
                self.current = su.source;
                let v = self.finish_vals(ctx, std::iter::empty());
                return match v {
                    Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                    None => self.resident.set_bottom_as(tag),
                };
            }
        }
        // Check for a dynamic callback change while in Pure mode.
        let mut pure_rebound = false;
        let mut pure_cb_delivered = false;
        let mut callback_moved = false;
        let mut prebuilt: Option<Slot> = None;
        if let MapSlots::Pure(pure) = &mut self.slots {
            match callback_state(
                ctx,
                &self.base.prototype,
                &pure.runners[0],
                self.callback.id,
            ) {
                CallbackState::Unchanged => (),
                CallbackState::SameDelivered { moved } => {
                    pure_cb_delivered = true;
                    callback_moved = moved;
                }
                CallbackState::Changed => {
                    pure_rebound = true;
                    pure_cb_delivered = true;
                    callback_moved = true;
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.fork.redecide();
                }
            }
        }
        if matches!(self.slots, MapSlots::Empty) {
            let slot = self.build_candidate(ctx);
            match PureRunner::try_from_map(slot, self.callback.id, ctx) {
                Ok((runner, info)) => {
                    let mut pure = PureMap::new(runner, info);
                    pure.len = old_len;
                    self.slots = MapSlots::Pure(pure);
                }
                Err(slot) => {
                    prebuilt = Some(slot);
                    self.slots = MapSlots::PerElement(LPooled::take());
                }
            }
        }
        if let MapSlots::Pure(pure) = &mut self.slots {
            let kept = match su.moved || su.back {
                true => with_value_hooks(ctx, || su.source.kept_slots(&self.current)),
                false => None,
            };
            let reseated = kept.is_some();
            if reseated {
                production = merge_tag(production, su.tag.moved_if(true));
            }
            self.current = su.source;
            let ext = external_activity(
                ctx,
                &pure.info.external,
                pure.live_mask.as_ref(),
                self.callback.top_id,
            );
            if !su.moved
                && !su.back
                && !resized
                && !reseated
                && !pure_cb_delivered
                && !woke
                && ctx.event.view == View::Cycle
                && !ext.any
            {
                return self.resident.ride();
            }
            let genuine_moved = su.tag.moved()
                || woke
                || su.paused
                || callback_moved
                || ext.moved
                || reseated;
            let mut out: LPooled<Vec<SlotState>> = LPooled::take();
            out.resize_with(new_len, || SlotState::Bottom);
            let has_select = pure.info.has_select;
            if has_select {
                for r in pure.runners.iter_mut() {
                    r.begin_pass();
                }
            }
            let elem_tag = su.tag;
            let (callback, element_types, prototype, current, fork) = (
                &self.callback,
                &self.base.element_types,
                &self.base.prototype,
                &self.current,
                &mut self.fork,
            );
            let merge_prod_mask =
                |(a_tag, mut a_mask): (Option<Tag>, DepMask),
                 (b_tag, b_mask): (Option<Tag>, DepMask)| {
                    a_mask.or_with(&b_mask);
                    (merge_tags(a_tag, b_tag), a_mask)
                };
            let slots_prod = woken_slots(ctx, old_len, None, su.paused, |ctx, views| {
                let standing = views.standing;
                if pure_rebound {
                    fork.redecide();
                } else {
                    fork.decide_siblings(
                        ctx,
                        new_len,
                        [&pure.runners[0].call, &pure.runners[0].call].into_iter(),
                    );
                }
                let eval_serial_iter =
                    |ctx: &mut ExecCtx<'_>,
                     runner: &mut PureRunner,
                     out: &mut [SlotState]| {
                        let mut prod = None;
                        let mut live = runner.always_mask();
                        for (i, (slot_out, args)) in
                            out.iter_mut().zip(current.slot_args()).enumerate()
                        {
                            if ctx.interrupted() {
                                runner.clear_locals(ctx);
                                return None;
                            }
                            let is_fresh = views.fresh(i);
                            let tv = runner.eval(
                                ctx, None, args, elem_tag, is_fresh, standing, has_select,
                            );
                            runner.record_live(&mut live);
                            let tag =
                                normalize_pure_tag(tv.tag(), genuine_moved || is_fresh);
                            if tag.triggers() || tag.moved() {
                                prod = merge_tag(prod, tag);
                            }
                            slot_out.set(&tv);
                        }
                        runner.clear_locals(ctx);
                        Some((prod, live))
                    };
                if pure_rebound
                    || ext.late
                    || fork.in_order()
                    || ctx.fork_mode() == ParMode::Off
                    || new_len < 2
                    || ctx.control.eval_unavailable()
                {
                    return eval_serial_iter(ctx, &mut pure.runners[0], &mut out);
                }
                let args_src = SourceArgs::of(current);
                let eval_slice = |ctx: &mut ExecCtx<'_>,
                                  runner: &mut PureRunner,
                                  slice: &mut [SlotState],
                                  at: usize| {
                    let mut prod = None;
                    let mut live = runner.always_mask();
                    for (j, slot_out) in slice.iter_mut().enumerate() {
                        if ctx.interrupted() {
                            runner.clear_locals(ctx);
                            return None;
                        }
                        let i = at + j;
                        let is_fresh = views.fresh(i);
                        let tv = runner.eval(
                            ctx,
                            None,
                            args_src.get(i),
                            elem_tag,
                            is_fresh,
                            standing,
                            has_select,
                        );
                        runner.record_live(&mut live);
                        let tag = normalize_pure_tag(tv.tag(), genuine_moved || is_fresh);
                        if tag.triggers() || tag.moved() {
                            prod = merge_tag(prod, tag);
                        }
                        slot_out.set(&tv);
                    }
                    runner.clear_locals(ctx);
                    Some((prod, live))
                };
                let eval_chunks = |ctx: &mut ExecCtx<'_>,
                                   pure: &mut PureMap,
                                   slice: &mut [SlotState],
                                   at: usize,
                                   grain: usize,
                                   timed: &mut Parts| {
                    let workers = crate::branch::eval_workers().max(1);
                    let chunks = slice.len().div_ceil(grain.max(1)).min(workers);
                    if chunks < 2 {
                        return eval_slice(ctx, &mut pure.runners[0], slice, at);
                    }
                    pure.ensure_runners(ctx, chunks, callback, element_types, prototype);
                    let actual = pure.runners.len().min(chunks);
                    if actual < 2 {
                        return eval_slice(ctx, &mut pure.runners[0], slice, at);
                    }
                    let step = slice.len().div_ceil(actual);
                    let rs = ranges(slice.len(), step);
                    let cuts = crate::branch::cut(slice, &rs);
                    let parts = pure.runners[..rs.len()]
                        .iter_mut()
                        .zip(cuts)
                        .zip(rs.iter().map(|r| at + r.0));
                    let mut acc = (None, DepMask::default());
                    for (p, ticks) in
                        crate::branch::fork_each(ctx, parts, |c, ((runner, s), start)| {
                            let t0 = cost::ticks();
                            let p = eval_slice(c, runner, s, start);
                            (p, cost::ticks_since(t0))
                        })
                    {
                        timed.add(ticks);
                        acc = merge_prod_mask(acc, p?);
                    }
                    Some(acc)
                };
                let (standing_out, fresh_out) = out.split_at_mut(old_len.min(new_len));
                let n_stand = standing_out.len();
                let mut acc = if n_stand == 0 {
                    (None, DepMask::default())
                } else {
                    match fork.plan(ctx, n_stand) {
                        SlotPlan::Serial => {
                            eval_slice(ctx, &mut pure.runners[0], standing_out, 0)?
                        }
                        SlotPlan::Measure(t0) => {
                            let r =
                                eval_slice(ctx, &mut pure.runners[0], standing_out, 0)?;
                            fork.measured(t0, n_stand);
                            r
                        }
                        SlotPlan::Fork { grain } => {
                            let (t0, mut parts) = (cost::ticks(), Parts::default());
                            let r = eval_chunks(
                                ctx,
                                pure,
                                standing_out,
                                0,
                                grain,
                                &mut parts,
                            )?;
                            fork.forked(t0, n_stand, &parts);
                            r
                        }
                    }
                };
                if !fresh_out.is_empty() {
                    acc = fork.fresh.run_with(
                        ctx,
                        pure,
                        fresh_out,
                        n_stand,
                        acc,
                        |ctx, pure, item, at| {
                            eval_slice(
                                ctx,
                                &mut pure.runners[0],
                                std::slice::from_mut(item),
                                at,
                            )
                        },
                        |ctx, pure, slice, at, grain| match grain {
                            None => eval_slice(ctx, &mut pure.runners[0], slice, at),
                            Some(grain) => eval_chunks(
                                ctx,
                                pure,
                                slice,
                                at,
                                grain,
                                &mut Parts::default(),
                            ),
                        },
                        merge_prod_mask,
                    )?;
                }
                Some(acc)
            });
            match slots_prod {
                None => return self.resident.ride(),
                Some((tag, live)) => {
                    if pure.live_mask.is_some() {
                        pure.live_mask = Some(live);
                    }
                    if let Some(tag) = tag {
                        production = merge_tag(production, tag);
                    }
                }
            }
            pure.len = new_len;
            let poisoned = out.iter().any(SlotState::is_bottom);
            let tag = match production {
                Some(tag) => tag,
                None if poisoned => return self.resident.set_bottom(false),
                None if woke => Tag::STALE,
                None => return self.resident.ride(),
            };
            if tag.is_bottom() || poisoned {
                return self.resident.set_bottom_as(tag);
            }
            let v = self.finish_vals(
                ctx,
                out.iter().map(|s| {
                    s.value().expect("finish runs once every slot holds a value")
                }),
            );
            return match v {
                Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                None => self.resident.set_bottom_as(tag),
            };
        }
        let MapSlots::PerElement(slots_vec) = &mut self.slots else {
            unreachable!("Empty handled above");
        };
        let old_slot_len = slots_vec.len();
        let (callback, element_types) = (&self.callback, &self.base.element_types);
        // XCR gemini for gemini: [bug/high] `MapQ::update` and `FoldQ::update` treat a
        // same-length `ValueMap` key replacement (`born.is_some()` from `fit_slots`,
        // with `resized == false`) as unmoved when slots produce quiet values (such as
        // a newly born stateful slot entering under `View::Wake` or starting at
        // bottom). In `MapQ::update`, `production` stays `None` so it rides the old
        // `resident` (or sets `STALE_BOTTOM` without `MOVED` when poisoned) instead of
        // rebuilding from `slots_vec`; in `FoldQ::update`, `prod` omits `Tag::MOVED` on
        // `reseated`, so a `Bind` never publishes a new last slot that ignored `acc` or
        // started at bottom, leaving both stuck on the deleted key's value forever.
        // Merge `Tag::MOVED` into `production` whenever `born.is_some()` in
        // `MapQ::update` and into `prod` whenever `reseated` in `FoldQ::update` (and
        // plumb `reseated` into `SlotFlags::exact_stale` if keyed fused map loops can
        // change quiet per-slot state). probe:
        // design/review-2026-12-12/repro/c-collection-map-same-len-key-swap.gx
        // (c-collection-03)
        // 2026-12-13 gemini: Merged Tag::MOVED on same-length ValueMap key replacements
        // (born.is_some() in MapQ::update, reseated in FoldQ::update); pinned in
        // lang::cr_w2c::c_collection_03_map_same_len_key_swap_rebuilds_residents.
        let (_, born) = fit_slots::<C, _>(
            ctx,
            &self.base.prototype,
            &self.current,
            &su,
            old_len,
            slots_vec,
            prebuilt,
            &mut self.fork.build,
            SlotKind {
                delete: Slot::delete,
                prebind: Slot::prebind_in,
                elements: |s| &s.ids,
            },
            |ctx, kind| Slot::new(ctx, callback, element_types, kind),
        );
        if ctx.interrupted() {
            return self.resident.ride();
        }
        if born.is_some() {
            production = merge_tag(production, su.tag.moved_if(true));
        }
        self.current = su.source;
        let callback = self.callback.id;
        let prototype = &self.base.prototype;
        let slots = woken_slots(
            ctx,
            old_slot_len,
            born.as_ref().map(|born| &born[..]),
            su.paused,
            |ctx, mut views| {
                let retired = slots_vec.iter().any(|s| {
                    matches!(s.call.view(), NodeView::CallSite(site) if site.is_retired())
                });
                let sample = slots_vec
                    .iter()
                    .enumerate()
                    .find(|(i, _)| !views.fresh(*i))
                    .map(|(_, s)| s)
                    .or_else(|| slots_vec.first());
                let bound_def = sample.and_then(|s| match s.call.view() {
                    NodeView::CallSite(site) => site.bound_def(),
                    _ => None,
                });
                let (rebound, cb_delivered) =
                    match callback_state_of(ctx, prototype, retired, bound_def, callback)
                    {
                        CallbackState::Unchanged => (false, false),
                        CallbackState::SameDelivered { .. } => (false, true),
                        CallbackState::Changed => (true, true),
                    };
                views.rebound = rebound;
                views.skip_idle =
                    !su.moved && !cb_delivered && ctx.event.view == View::Cycle;
                update_slots(ctx, slots_vec, &mut self.fork, views, rebound)
            },
        );
        match slots {
            None => return self.resident.ride(),
            Some(Some(tag)) => production = merge_tag(production, tag),
            Some(None) => (),
        }
        // Bottomness is a question about the slots now; the production
        // tag decides only the fired bit.
        let poisoned = slots_vec.iter().any(|slot| slot.state.is_bottom());
        if gxdbg_slot() {
            eprintln!(
                "SLOT map prod={:?} poisoned={poisoned} slots={:?}",
                production.map(|t| t.bits()),
                slots_vec.iter().map(|s| &s.state).collect::<LPooled<Vec<_>>>(),
            );
        }
        let tag = match production {
            Some(tag) => tag,
            None if poisoned => return self.resident.set_bottom(false),
            // After a sleep the resident may lag the stale-refreshed
            // slots; rebuild quietly (design/sleep_and_wake.md).
            None if woke => Tag::STALE,
            None => return self.resident.ride(),
        };
        if tag.is_bottom() || poisoned {
            return self.resident.set_bottom_as(tag);
        }
        let v = with_value_hooks(ctx, || {
            self.base.finish(slots_vec.iter().map(Slot::value), &self.current)
        });
        match v {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.set_bottom_as(tag),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.prototype.delete(ctx);
        for id in base.prototype_ids.iter() {
            ctx.rt.store_release(id);
        }
        slots.delete(ctx);
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.callback.see_arg(ctx);
        each(self.base.nodes_mut(), |n| n.typecheck1(ctx))?;
        self.base.check_keys = self.base.typ.with_deref(|t| match t {
            Some(Type::Map(m)) => m.key.orders_refs(&ctx.env),
            _ => false,
        });
        Ok(())
    }

    fn typ(&self) -> &Type {
        &self.base.typ
    }

    /// The source, the prototype and every slot's call, whose instance
    /// a run-time callback binds: what it reads is the collection's.
    fn refs(&self, refs: &mut Refs) {
        self.base.source.refs(refs);
        refs.bound.extend(self.base.prototype_ids.iter().copied());
        self.base.prototype.refs(refs);
        self.slots.refs(refs);
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        // Slot values survive sleep: sleep is pause.
        self.base.source.sleep(ctx);
        self.slots.sleep(ctx);
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::MapQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection operation does not emit CLIF"))
    }
}

#[derive(Debug)]
struct FoldSlot {
    acc_id: BindId,
    element_ids: ArgIds,
    call: Node,
    state: SlotState,
    charge: SlotCharge,
}

impl FoldSlot {
    fn new(
        ctx: &mut CompileCtx,
        callback: &Callback,
        acc_type: &Type,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let charge = SlotCharge::for_kind(&kind);
        let (acc_id, acc) = callback.slot_arg(ctx, 0, "collection_acc", acc_type);
        let (element_ids, elements) = element_args(ctx, callback, 1, element_types);
        let mut args: SmallVec<[Node; 2]> = smallvec![acc];
        args.extend(elements);
        let call = callback.call(ctx, args, kind);
        Self { acc_id, element_ids, call, state: SlotState::Bottom, charge }
    }

    fn prebind_in(&mut self, ctx: &mut CompileCtx) {
        self.charge.prepare_bind(&ctx.control, &self.call, false);
        if let Some(cs) =
            self.call.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
        {
            cs.prebind(ctx);
        }
        self.charge.settle(&ctx.control, &self.call);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        ctx.rt.store_release(&self.acc_id);
        for id in self.element_ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

#[derive(Debug)]
pub struct FoldQBase {
    pub(crate) source: Node,
    pub(crate) init: Node,
    pub(crate) prototype: Node,
    flavor: Flavor,
    /// What a slot's call takes after its accumulator ([`Args`]).
    element_types: ArgTypes,
    prototype_acc: BindId,
    prototype_elements: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
}

impl FoldQBase {
    fn with(
        source: Node,
        init: Node,
        prototype: Node,
        flavor: Flavor,
        element_types: ArgTypes,
        prototype_acc: BindId,
        prototype_elements: ArgIds,
        spec: Arc<Expr>,
        typ: Type,
    ) -> Self {
        Self {
            source,
            init,
            prototype,
            flavor,
            element_types,
            prototype_acc,
            prototype_elements,
            spec,
            typ,
        }
    }

    /// The source, the init and the prototype, in check order.
    fn nodes_mut(&mut self) -> [&mut Node; 3] {
        [&mut self.source, &mut self.init, &mut self.prototype]
    }

    pub(crate) fn flavor(&self) -> Flavor {
        self.flavor
    }

    pub(crate) fn prototype_acc(&self) -> BindId {
        self.prototype_acc
    }

    pub(crate) fn prototype_elements(&self) -> &[BindId] {
        &self.prototype_elements
    }

    /// The fused loop for a call site's intrinsic call, as
    /// [`MapQBase::emit_clif_call`]'s.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite,
        recursion: Option<(&CallSite, BindId)>,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let (Some(source), Some(init)) =
            (callsite.arg_positional(0), callsite.arg_positional(1))
        else {
            return Ok(None);
        };
        let prev = cx.swap_collection_site(Some(callsite.spec.id));
        let r = match recursion {
            Some((call, name)) => self.emit_recursion(source, init, call, name, cx),
            None => self.emit(source, init, &callsite.spec, cx),
        };
        cx.swap_collection_site(prev);
        r
    }

    /// The fold whose slots make the prototype's `call` of the recursion
    /// the collection's call names `name` (`CallSite::recursion_callback`),
    /// each over the accumulator and its element.
    fn emit_recursion(
        &self,
        source: &Node,
        init: &Node,
        call: &CallSite,
        name: BindId,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source)
            || emit::node_is_bottom(init)
            || cx.recursion_kernel(call, name).is_none()
        {
            return Ok(None);
        }
        if call.resolved_ftype().is_none() {
            return Ok(None);
        }
        let acc = CallbackParam::bound(literal!("__acc"), self.prototype_acc);
        let params = bound_params(&self.prototype_elements);
        let elements = Elements { params: &params, types: &self.element_types };
        let fold = FoldParts { init, body: &self.prototype, acc: &acc, elements };
        let prev = cx.swap_recursion_call(Some((call.spec().id, name)));
        // XCR gemini for gemini: [bug/critical] `FoldQBase::emit_recursion` passes
        // `&ftype.rtype` (the recursive callback's declared return type) to
        // `emit_fold_kind` instead of `&self.typ` (the fold's accumulator and result
        // type), and `FoldQBase::emit` similarly passes `&callback.typ().rtype`.
        // Because the callback's return type can be strictly narrower than the
        // accumulator type (or disjoint from `init`'s type, e.g. `null` or `string`
        // `init` with a callback returning `string`, `i32`, `i64`, or a tuple),
        // `emit_fold_kind` picks the wrong `FoldAcc` representation and passes `init`'s
        // raw CLIF payload directly without conversion while `GXLambda::emit_clif`
        // adapts against `&self.typ.rtype`, causing SIGSEGV via
        // `graphix_arcstr_drop(0)`, Cranelift IR verifier panics, zero-`ValArray`
        // panics, or silent type confusion leaking raw `ArcStr` heap pointers as `i64`.
        // Pass `&self.typ` to `emit_fold_kind` in both `FoldQBase::emit_recursion` and
        // `FoldQBase::emit`, and validate in `emit_fold_kind` that `init` and `body`
        // match `acc_shape`'s `AbiKind` rather than only gating `node_is_bottom` and
        // `AbiKind::Unit` (reopening the narrow `fe-02` fix). probe:
        // design/review-2026-12-12/repro/f-nodes-scalar-fold-recursion-acc-type.gx
        // (f-nodes-scalar-01)
        // 2026-12-13 gemini: Passed &self.typ (accumulator type) to emit_fold_kind in
        // FoldQBase::emit_recursion and FoldQBase::emit (paired with W2-D
        // emit_fold_kind validation); pinned in
        // lang::cr_w2c::f_nodes_scalar_01_recursive_fold_uses_acc_type.
        let r = emit_fold_kind(cx, source, fold, &self.typ, self.flavor);
        cx.swap_recursion_call(prev);
        r
    }

    fn emit(
        &self,
        source: &Node,
        init: &Node,
        spec: &Expr,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) || emit::node_is_bottom(init) {
            return Ok(None);
        }
        let Some(callback) = callback(&self.prototype) else { return Ok(None) };
        let Some(acc) = callback_param(callback, 0, literal!("__acc"), spec)? else {
            return Ok(None);
        };
        let Some(params) = callback_params(callback, 1, self.element_types.len(), spec)?
        else {
            return Ok(None);
        };
        let elements = Elements { params: &params, types: &self.element_types };
        let fold = FoldParts { init, body: callback.body(), acc: &acc, elements };
        emit_fold_kind(cx, source, fold, &self.typ, self.flavor)
    }

    pub(crate) fn callback(&self) -> Option<&GXLambda> {
        callback(&self.prototype)
    }
}

#[derive(Debug)]
struct FoldQ<C: MapCollection> {
    slept: WakeBit,
    base: FoldQBase,
    callback: Callback,
    acc_type: Type,
    slots: FoldSlots,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    build: ProbeSite,
}

impl<C: MapCollection> FoldQ<C> {
    fn with(base: FoldQBase, callback: Callback, acc_type: Type) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            acc_type,
            slots: FoldSlots::Empty,
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            build: ProbeSite::default(),
        })
    }

    fn build_candidate(&self, ctx: &mut ExecCtx<'_>) -> FoldSlot {
        let kind = CallKind::slot(ctx, &self.base.prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => callback_value(ctx, self.callback.id),
        };
        let mut slot = FoldSlot::new(
            ctx,
            &self.callback,
            &self.acc_type,
            &self.base.element_types,
            kind,
        );
        slot.charge.prepare_bind(&ctx.control, &slot.call, false);
        prebind_slot(&mut slot.call, ctx, fv);
        slot.charge.settle(&ctx.control, &slot.call);
        ctx.apply_deferred();
        slot
    }

    fn new(
        intrinsic: CollectionIntrinsic,
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Gc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a fold intrinsic")
        };
        if typ.args.len() != 3 || args.len() != 3 {
            bail!("collection fold intrinsic requires three arguments")
        }
        let element_types = C::slot_types(&ctx.env, typ)?;
        let acc_type = typ.args[1].typ.clone();
        let mut cb_arg_types: SmallVec<[Type; 3]> = SmallVec::new();
        cb_arg_types.push(acc_type.clone());
        cb_arg_types.extend(element_types.iter().cloned());
        let (source_id, callback) =
            Callback::of_args(&ctx.env, scope, top_id, typ, args, &cb_arg_types)?;
        let init_id = args[1]
            .single_bind_id()
            .ok_or_else(|| anyhow!("collection init argument must be a name"))?;
        let source = genn::reference(ctx, source_id, typ.args[0].typ.clone(), top_id);
        let init = genn::reference(ctx, init_id, acc_type.clone(), top_id);
        let prototype = FoldSlot::new(
            ctx,
            &callback,
            &acc_type,
            &element_types,
            CallKind::Prototype(prototype),
        );
        let base = FoldQBase::with(
            source,
            init,
            prototype.call,
            flavor,
            element_types,
            prototype.acc_id,
            prototype.element_ids,
            spec,
            typ.rtype.clone(),
        );
        Ok(Self::with(base, callback, acc_type))
    }

    fn image_decode(
        intrinsic: CollectionIntrinsic,
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, init, prototype) =
            (decode_node(ctx, buf)?, decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_elements) = decode_elements(C::SLOT_ARITY, buf)?;
        let base = FoldQBase::with(
            source,
            init,
            prototype,
            flavor,
            element_types,
            BindId::decode(buf)?,
            prototype_elements,
            Arc::new(Expr::decode(buf)?),
            Type::decode(buf)?,
        );
        let callback = Callback::image_decode(ctx, buf)?;
        if callback.typ.args.len() != 1 + C::SLOT_ARITY {
            return Err(PackError::InvalidFormat);
        }
        let acc_type = Type::decode(buf)?;
        Ok(Self::with(base, callback, acc_type))
    }
}

impl<C: MapCollection> Update for FoldQ<C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.base.source);
        f(&self.base.init);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.base.source);
        f(&mut self.base.init);
        f(&mut self.base.prototype)
    }

    /// The slots exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.slots.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Collection, buf);
        CollectionIntrinsic::Fold(self.base.flavor).encode(buf)?;
        self.base.source.image_encode(buf)?;
        self.base.init.image_encode(buf)?;
        self.base.prototype.image_encode(buf)?;
        encode_elements(&self.base.element_types, &self.base.prototype_elements, buf)?;
        self.base.prototype_acc.encode(buf)?;
        self.base.spec.encode(buf)?;
        self.base.typ.encode(buf)?;
        self.callback.image_encode(buf)?;
        self.acc_type.encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        let has_elements = self.slots.len() > 0;
        let su = read_source::<C>(
            ctx,
            &mut self.base.source,
            &self.base.spec,
            &mut self.seen,
            woke,
            has_elements,
            |ctx| self.slots.sleep(ctx),
        );
        // A bottom init is a poisoned delivery to slot 0's acc, not a
        // whole-fold abort: a callback that never consumes the acc
        // recovers.
        let init = self.base.init.update(ctx).clone();
        let su = match su {
            Ok(su) => su,
            Err(tag) => {
                if ctx.event.born() && !matches!(self.slots, FoldSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                    old.delete(ctx);
                    self.seen = SourceSeen::Absent;
                }
                return self.resident.set_bottom_as(tag);
            }
        };
        let old_len = self.slots.len();
        let new_len = su.source.len();
        let resized = old_len != new_len;
        if new_len == 0 {
            if !matches!(self.slots, FoldSlots::Empty) {
                let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                old.delete(ctx);
            }
            self.current = su.source;
            // a resize or a return is a new result, fired as the source fired
            let tag = su.tag.moved_if(resized || su.back);
            return match init.tag() {
                // XCR gemini for gemini: [bug/high] When `FoldQ::update` evaluates an
                // empty collection (`new_len == 0`) with a bottom `init`, calling
                // `self.resident.set_bottom(tag.join(t).triggers())` strips
                // `Tag::MOVED` from `tag.join(t)` and emits plain `Tag::STALE_BOTTOM`.
                // Whether a previously non-empty fold shrinks quietly to empty with a
                // bottom `init` or an empty fold's `init` transitions quietly to bottom
                // (`STALE_BOTTOM | MOVED`), downstream `Bind::update` and `Any::update`
                // fail to observe the transition to bottom and remain permanently stuck
                // on the stale pre-bottom value in the node-walk while the JIT
                // preserves `MOVED` and publishes bottom (`interp != jit` divergence).
                // Replace `self.resident.set_bottom(tag.join(t).triggers())` with
                // `self.resident.set_bottom_as(tag.join(t))` to preserve `Tag::MOVED`,
                // matching the adjacent bottom-source and non-bottom-init branches and
                // `MapQ::update`. probe:
                // design/review-2026-12-12/repro/c-collection-fold-empty-bottom-moved.gx
                // (c-collection-02)
                // 2026-12-13 gemini: Used self.resident.set_bottom_as(tag.join(t)) in
                // FoldQ::update for empty collection with bottom init so Tag::MOVED is
                // preserved; pinned in
                // lang::cr_w2c::c_collection_02_fold_empty_bottom_preserves_moved.
                t if t.is_bottom() => self.resident.set_bottom_as(tag.join(t)),
                t => {
                    self.resident.set(TagValue::tagged(init.value_cloned(), tag.join(t)))
                }
            };
        }
        let mut pure_rebound = false;
        let mut callback_moved = false;
        let mut prebuilt: Option<FoldSlot> = None;
        if let FoldSlots::Pure(pure) = &mut self.slots {
            match callback_state(
                ctx,
                &self.base.prototype,
                &pure.runner,
                self.callback.id,
            ) {
                CallbackState::Unchanged => (),
                CallbackState::SameDelivered { moved } => {
                    pure_rebound = true;
                    callback_moved = moved;
                }
                CallbackState::Changed => {
                    pure_rebound = true;
                    callback_moved = true;
                    let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                    old.delete(ctx);
                }
            }
        }
        if matches!(self.slots, FoldSlots::Empty) {
            let slot = self.build_candidate(ctx);
            match PureRunner::try_from_fold(slot, self.callback.id, ctx) {
                Ok((runner, info)) => {
                    let mut pure = PureFold::new(runner, info);
                    pure.len = old_len;
                    self.slots = FoldSlots::Pure(pure);
                }
                Err(slot) => {
                    prebuilt = Some(slot);
                    self.slots = FoldSlots::PerElement(LPooled::take());
                }
            }
        }
        if let FoldSlots::Pure(pure) = &mut self.slots {
            let kept = match su.moved || su.back {
                true => with_value_hooks(ctx, || su.source.kept_slots(&self.current)),
                false => None,
            };
            self.current = su.source;
            let init_tag = init.tag();
            let init_active = init_tag.triggers() || init_tag.moved();
            let ext = external_activity(
                ctx,
                &pure.info.external,
                pure.live_mask.as_ref(),
                self.callback.top_id,
            );
            if !su.moved
                && !su.back
                && !resized
                && !pure_rebound
                && !woke
                && !init_active
                && kept.is_none()
                && ctx.event.view == View::Cycle
                && !ext.any
            {
                return self.resident.ride();
            }
            let born: Option<LPooled<Vec<bool>>> =
                kept.map(|k| k.iter().map(Option::is_none).collect());
            let reseated = born.is_some();
            let genuine_base = su.tag.moved()
                || woke
                || su.paused
                || callback_moved
                || ext.moved
                || reseated;
            let mut prod: Option<Tag> = None;
            if resized || su.back || reseated {
                prod = merge_tag(prod, su.tag.moved_if(true));
            }
            let has_select = pure.info.has_select;
            if has_select {
                pure.runner.begin_pass();
            }
            let elem_tag = su.tag;
            let current = &self.current;
            let mut acc = init;
            let mut live = pure.runner.always_mask();
            let result = woken_slots(
                ctx,
                old_len,
                born.as_ref().map(|b| &b[..]),
                su.paused,
                |ctx, views| {
                    let standing = views.standing;
                    for (i, args) in current.slot_args().enumerate() {
                        if ctx.interrupted() {
                            pure.runner.clear_locals(ctx);
                            return None;
                        }
                        let is_fresh = views.fresh(i);
                        let acc_in = if reseated && !acc.tag().is_bottom() {
                            TagValue::tagged(acc.value_cloned(), acc.tag().moved_if(true))
                        } else {
                            acc
                        };
                        let acc_moved = acc_in.tag().moved();
                        let tv = pure.runner.eval(
                            ctx,
                            Some(acc_in),
                            args,
                            elem_tag,
                            is_fresh,
                            standing,
                            has_select,
                        );
                        pure.runner.record_live(&mut live);
                        let tag = normalize_pure_tag(
                            tv.tag(),
                            genuine_base || is_fresh || acc_moved,
                        );
                        let tv = if tag.is_bottom() {
                            TagValue::tagged(Value::Null, tag)
                        } else {
                            TagValue::tagged(tv.value_cloned(), tag)
                        };
                        prod = merge_tag(prod, tag);
                        acc = tv;
                    }
                    pure.runner.clear_locals(ctx);
                    Some((prod, acc))
                },
            );
            let Some((prod, acc)) = result else { return self.resident.ride() };
            if pure.live_mask.is_some() {
                pure.live_mask = Some(live);
            }
            pure.len = new_len;
            let prod = prod.unwrap_or(Tag::STALE);
            return if acc.tag().is_bottom() {
                self.resident.set_bottom_as(prod)
            } else {
                let tag = match prod.triggers() {
                    true => Tag::FIRED,
                    false => Tag::STALE.moved_if(prod.moved()),
                };
                self.resident.set(TagValue::tagged(acc.value_cloned(), tag))
            };
        }
        let FoldSlots::PerElement(slots) = &mut self.slots else {
            unreachable!("Empty handled above");
        };
        let old_slot_len = slots.len();
        let (callback, acc_type, elt) =
            (&self.callback, &self.acc_type, &self.base.element_types);
        let (_, born) = fit_slots::<C, _>(
            ctx,
            &self.base.prototype,
            &self.current,
            &su,
            old_len,
            slots,
            prebuilt,
            &mut self.build,
            SlotKind {
                delete: FoldSlot::delete,
                prebind: FoldSlot::prebind_in,
                elements: |s| &s.element_ids,
            },
            |ctx, kind| FoldSlot::new(ctx, callback, acc_type, elt, kind),
        );
        if ctx.interrupted() {
            return self.resident.ride();
        }
        self.current = su.source;
        // a quiet acc is news to no slot: it only stands, unless the
        // slots read their accs anew
        let anew = su.moved || woke || su.back;
        // a slot kept with its element may follow another slot now: the
        // accumulator it reads moved, whatever fed it
        let reseated = born.is_some();
        let pass_acc = |ctx: &mut ExecCtx<'_>, id, tv: TagValue, fresh: bool| {
            let moved = reseated || (fresh && !ctx.event.born());
            let tv = match moved && !tv.tag().is_bottom() {
                true => TagValue::tagged(tv.value_cloned(), tv.tag().moved_if(true)),
                false => tv,
            };
            if tv.tag().triggers() || fresh || anew {
                ctx.deliver(id, tv, Notify::Walk)
            } else {
                ctx.stand(id, tv)
            }
        };
        // Only slot productions seed the firing decision: a source or
        // init delivery reaches the result only through a slot that
        // consumes it, past a resize or a return. A triggering taint still
        // counts, for the bottom arm.
        let mut prod: Option<Tag> = None;
        if resized || su.back || reseated {
            prod = merge_tag(prod, su.tag.moved_if(true));
        }
        let prototype = &self.base.prototype;
        let callback_id = self.callback.id;
        let prod = woken_slots(
            ctx,
            old_slot_len,
            born.as_ref().map(|born| &born[..]),
            su.paused,
            |ctx, views| {
                let retired = slots.iter().any(|s| {
                    matches!(s.call.view(), NodeView::CallSite(site) if site.is_retired())
                });
                let sample = slots
                    .iter()
                    .enumerate()
                    .find(|(i, _)| !views.fresh(*i))
                    .map(|(_, s)| s)
                    .or_else(|| slots.first());
                let bound_def = sample.and_then(|s| match s.call.view() {
                    NodeView::CallSite(site) => site.bound_def(),
                    _ => None,
                });
                let fold_rebound = matches!(
                    callback_state_of(ctx, prototype, retired, bound_def, callback_id),
                    CallbackState::Changed
                );
                if let Some(slot) = slots.first() {
                    pass_acc(ctx, slot.acc_id, init.clone(), views.fresh(0));
                }
                for i in 0..slots.len() {
                    if ctx.interrupted() {
                        return None;
                    }
                    let slot = &mut slots[i];
                    slot.charge.prepare_bind(&ctx.control, &slot.call, fold_rebound);
                    let tv = views.run(ctx, i, |ctx| slot.call.update(ctx).clone());
                    slot.charge.settle(&ctx.control, &slot.call);
                    prod = merge_tag(prod, tv.tag());
                    slot.state.set(&tv);
                    // The production, a bottom included, travels the acc chain.
                    if let Some(next) = slots.get(i + 1) {
                        pass_acc(ctx, next.acc_id, tv, views.fresh(i + 1));
                    }
                }
                Some(prod)
            },
        );
        let Some(prod) = prod else { return self.resident.ride() };
        // An interior slot's poison bottoms the fold only if a downstream
        // callback consumes it; only the last slot's state is the result.
        let prod = prod.unwrap_or(Tag::STALE);
        match slots.last().map(|s| &s.state) {
            Some(SlotState::Bottom) => self.resident.set_bottom_as(prod),
            // A fold fires iff it resized, a slot fired, or the source came
            // back from bottom.
            Some(SlotState::Value(v)) => {
                let tag = match prod.triggers() {
                    true => Tag::FIRED,
                    false => Tag::STALE.moved_if(prod.moved()),
                };
                let v = v.clone();
                self.resident.set(TagValue::tagged(v, tag))
            }
            None => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.init.delete(ctx);
        base.prototype.delete(ctx);
        ctx.rt.store_release(&base.prototype_acc);
        for id in base.prototype_elements.iter() {
            ctx.rt.store_release(id);
        }
        slots.delete(ctx);
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.callback.see_arg(ctx);
        each(self.base.nodes_mut(), |n| n.typecheck1(ctx))
    }

    fn typ(&self) -> &Type {
        &self.base.typ
    }

    /// The source, the init, the prototype and every slot's call
    /// ([`MapQ::refs`]).
    fn refs(&self, refs: &mut Refs) {
        self.base.source.refs(refs);
        self.base.init.refs(refs);
        refs.bound.insert(self.base.prototype_acc);
        refs.bound.extend(self.base.prototype_elements.iter().copied());
        self.base.prototype.refs(refs);
        self.slots.refs(refs);
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        // The slot states survive sleep: sleep is pause.
        self.slept.set();
        self.base.source.sleep(ctx);
        self.base.init.sleep(ctx);
        self.slots.sleep(ctx);
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::FoldQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.init, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection fold does not emit CLIF"))
    }
}

fn callback(prototype: &Node) -> Option<&GXLambda> {
    let NodeView::CallSite(site) = prototype.view() else { return None };
    let ApplyView::Lambda(callback) = site.resolved_apply()? else { return None };
    Some(callback)
}

/// Fuse the prototype's instance of a statically resolved callback,
/// whose kernels the slots' instances share.
fn fuse_callback(
    ctx: &mut CompileCtx,
    prototype: &mut Node,
    callback: &mut Callback,
) -> Result<Option<Node>> {
    let Some(site) = prototype.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
    else {
        return Ok(None);
    };
    if site.static_target.is_none() {
        return Ok(None);
    }
    let Some(apply) = site.callee.apply_mut() else { return Ok(None) };
    if matches!(apply.view(), ApplyView::Lambda(_)) {
        callback.share = share::fuse_prototype(ctx, |ctx| apply.fuse(ctx))?;
    }
    Ok(None)
}

impl Flavor {
    /// This flavor's collection over `elems`, which it drains.
    fn build(
        self,
        elems: &mut LPooled<Vec<Value>>,
        check_keys: bool,
        spec: Option<&Expr>,
    ) -> Option<Value> {
        match self {
            Self::Array => Some(Value::Array(ValArray::from_iter_exact(elems.drain(..)))),
            Self::List => Some(list::from_iter(elems.drain(..))),
            Self::CMap => pairs_to_map_at(elems.iter(), check_keys, spec),
        }
    }

    /// Append a flat_map callback's result: its elements when it is this
    /// flavor's collection, else itself.
    pub(crate) fn extend(self, elems: &mut LPooled<Vec<Value>>, v: &Value) {
        match (self, v) {
            (Self::Array, Value::Array(a)) => elems.extend(a.iter().cloned()),
            (Self::List, v) => elems.extend(list::Iter::new(v.clone())),
            (Self::Array | Self::CMap, _) => (),
        }
    }
}

#[cfg(test)]
mod decode_validation_tests {
    use super::*;
    use crate::{
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        node::Nop,
        rt::GXRt,
        typ::{FnArgKind, FnArgType},
    };

    fn fn_of_arity(n: usize) -> Gc<FnType> {
        Gc::new(FnType {
            args: GcSlice::from_iter((0..n).map(|_| FnArgType {
                kind: FnArgKind::Positional { name: None },
                typ: Type::Bottom,
            })),
            ..FnType::default()
        })
    }

    #[test]
    fn collection_decode_rejects_mismatched_element_and_callback_arities() {
        let decode_map = |elem_n: usize, cb_arity: usize| -> Result<Node, PackError> {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            let nop = Nop::new(Type::Bottom);
            let types: ArgTypes = (0..elem_n).map(|_| Type::Bottom).collect();
            let ids: ArgIds = (0..elem_n).map(|_| BindId::new()).collect();
            let cb = Callback::with(
                Scope::root(),
                BindId::new(),
                fn_of_arity(cb_arity),
                ExprId::new(),
                None,
                None,
            );
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                nop.image_encode(&mut buf)?;
                nop.image_encode(&mut buf)?;
                encode_elements(&types, &ids, &mut buf)?;
                crate::node::NOP.encode(&mut buf)?;
                Type::Bottom.encode(&mut buf)?;
                true.encode(&mut buf)?;
                cb.image_encode(&mut buf)
            })
            .expect("encode mapq");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let shared = ImageDecoder::new(counts, bytes.clone(), offsets)
                .expect("decoder")
                .share();
            let mut state = GXRt::new_state().expect("state");
            let mut dec = shared.lock();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                MapQ::<ValArray>::image_decode(
                    CollectionIntrinsic::Map(MapOp::Map, Flavor::Array),
                    &mut state.view(),
                    &mut slice,
                )
            })
        };

        let decode_fold = |elem_n: usize, cb_arity: usize| -> Result<Node, PackError> {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            let nop = Nop::new(Type::Bottom);
            let types: ArgTypes = (0..elem_n).map(|_| Type::Bottom).collect();
            let ids: ArgIds = (0..elem_n).map(|_| BindId::new()).collect();
            let cb = Callback::with(
                Scope::root(),
                BindId::new(),
                fn_of_arity(cb_arity),
                ExprId::new(),
                None,
                None,
            );
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                nop.image_encode(&mut buf)?;
                nop.image_encode(&mut buf)?;
                nop.image_encode(&mut buf)?;
                encode_elements(&types, &ids, &mut buf)?;
                BindId::new().encode(&mut buf)?;
                crate::node::NOP.encode(&mut buf)?;
                Type::Bottom.encode(&mut buf)?;
                cb.image_encode(&mut buf)?;
                Type::Bottom.encode(&mut buf)
            })
            .expect("encode foldq");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let shared = ImageDecoder::new(counts, bytes.clone(), offsets)
                .expect("decoder")
                .share();
            let mut state = GXRt::new_state().expect("state");
            let mut dec = shared.lock();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                FoldQ::<ValArray>::image_decode(
                    CollectionIntrinsic::Fold(Flavor::Array),
                    &mut state.view(),
                    &mut slice,
                )
            })
        };

        assert!(decode_map(1, 1).is_ok());
        assert!(matches!(decode_map(0, 0), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_map(2, 2), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_map(1, 0), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_map(1, 2), Err(PackError::InvalidFormat)));

        assert!(decode_fold(1, 2).is_ok());
        assert!(matches!(decode_fold(0, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_fold(1, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_fold(1, 3), Err(PackError::InvalidFormat)));
    }
}
