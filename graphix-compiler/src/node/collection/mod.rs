mod foldq;
mod mapq;
mod pure;
#[cfg(test)]
mod test;

pub use foldq::FoldQBase;
pub use mapq::MapQBase;

use foldq::FoldQ;
use mapq::MapQ;

use super::{
    NOP, bind::Ref, callsite::CallNode, coretraits::with_value_hooks, genn,
    lambda::GXLambda, list, pattern::StructPatternNode, wake::external_refs,
};
use crate::{
    ApplyView, BindId, CompileCtx, ExecCtx, Node, NodeView, Notify, Refs, Scope,
    SourcePosition, Tag, TagValue, TypArc, TypSlice, View,
    cost::ProbeSite,
    env::Env,
    expr::{Expr, ExprId},
    fusion::{
        emit::loops::CallbackParam,
        share::{self, SlotShare},
    },
    image::{ImageBuf, scope_decode, scope_encode},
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
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{cmp::Ordering, fmt::Debug, sync::OnceLock};
use triomphe::Arc;

/// A traversal that calls its callback once per element.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
pub enum MapOp {
    Init,
    Map,
    MapVals,
    Filter,
    FilterMap,
    FilterMapVals,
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
            CollectionIntrinsic::Map(
                MapOp::MapVals | MapOp::FilterMapVals,
                Flavor::CMap,
            ) => MapQ::<ValueMapVals>::$f($($arg),*),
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
            "map_vals" => MapOp::MapVals,
            "filter" => MapOp::Filter,
            "filter_map" => MapOp::FilterMap,
            "filter_map_vals" => MapOp::FilterMapVals,
            "flat_map" => MapOp::FlatMap,
            "find" => MapOp::Find,
            "find_map" => MapOp::FindMap,
            _ => return None,
        };
        match (op, flavor) {
            (MapOp::Init, Flavor::CMap) => None,
            (MapOp::MapVals | MapOp::FilterMapVals, Flavor::Array | Flavor::List) => None,
            (op, flavor) => Some(Self::Map(op, flavor)),
        }
    }

    pub(crate) fn build(
        self,
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &TypArc<FnType>,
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
    /// Rebuild a map keeping its keys in order paired with `vals`, skipping
    /// entries whose value is `None`. Only implemented by [`ValueMapVals`].
    fn with_keys<'a>(
        &self,
        _vals: impl Iterator<Item = Option<&'a Value>>,
    ) -> Option<Value> {
        unreachable!("with_keys is only called on value-only map traversals")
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
        seen_nodes: &mut crate::typ::PinnedNodeSet,
        seen_refs: &mut ahash::AHashMap<
            crate::typ::TypeDefId,
            SmallVec<[TypSlice<Type>; 1]>,
        >,
        kind: &str,
        one: &mut impl FnMut(&Type) -> bool,
    ) -> Result<()> {
        crate::stack::ensure_sufficient(|| {
            if !seen_nodes.visit_node(t) {
                return Ok(());
            }
            match t {
                Type::Bottom => Ok(()),
                Type::Settled(s) => go(env, &s.typ, seen_nodes, seen_refs, kind, one),
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(f) => go(env, &f, seen_nodes, seen_refs, kind, one),
                    None if one(t) => Ok(()),
                    None => bail!("expected {kind}, got {t}"),
                },
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(env, &b, seen_nodes, seen_refs, kind, one),
                    None => bail!("expected {kind}, got {t}"),
                },
                Type::Ref(r) => {
                    if let Some(def) = r.resolve_in(env) {
                        let applied = seen_refs.entry(def.def_key()).or_default();
                        let same = |ps: &TypSlice<Type>| {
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
    let mut seen_nodes = crate::typ::PinnedNodeSet::new();
    let mut seen_refs: LPooled<
        ahash::AHashMap<crate::typ::TypeDefId, SmallVec<[TypSlice<Type>; 1]>>,
    > = LPooled::take();
    go(env, t, &mut seen_nodes, &mut seen_refs, kind, &mut one)
}

fn union_elems(mut elems: LPooled<Vec<Type>>) -> Type {
    match elems.len() {
        0 => Type::Bottom,
        1 => elems.pop().unwrap(),
        _ => Type::Set(TypSlice::from_iter(elems.drain(..))).normalize(),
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

/// Whether two maps hold the exact same sequence of keys. Skips shared
/// AVL subtrees by node identity (`O(1)` when unchanged, `O(log N)` for
/// persistent value updates, falling back to zipped iteration when tree
/// shapes diverge). Key equality reads the core-trait hooks, so the caller
/// runs this under them.
pub(crate) fn same_map_keys(a: &ValueMap, b: &ValueMap) -> bool {
    if a.len() != b.len() {
        return false;
    }
    enum Shape {
        Same,
        Diff,
        Mismatch,
    }
    fn walk(
        a: Option<immutable_chunkmap::map::NodeRef<'_, Value, Value, 32>>,
        b: Option<immutable_chunkmap::map::NodeRef<'_, Value, Value, 32>>,
    ) -> Shape {
        match (a, b) {
            (None, None) => Shape::Same,
            (Some(na), Some(nb)) => {
                if na.identity() == nb.identity() {
                    return Shape::Same;
                }
                match walk(na.left(), nb.left()) {
                    Shape::Same => {}
                    other => return other,
                }
                let mut pa = na.pairs();
                let mut pb = nb.pairs();
                loop {
                    match (pa.next(), pb.next()) {
                        (None, None) => break,
                        (Some((ka, _)), Some((kb, _))) => {
                            if ka != kb {
                                return Shape::Diff;
                            }
                        }
                        _ => return Shape::Mismatch,
                    }
                }
                walk(na.right(), nb.right())
            }
            _ => Shape::Mismatch,
        }
    }
    match walk(a.root(), b.root()) {
        Shape::Same => true,
        Shape::Diff => false,
        Shape::Mismatch => {
            a.into_iter().zip(b.into_iter()).all(|((ka, _), (kb, _))| ka == kb)
        }
    }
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
        if same_map_keys(self, prev) {
            return None;
        }
        fn keys(m: &ValueMap) -> impl Iterator<Item = &Value> {
            m.into_iter().map(|(k, _)| k)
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

/// Value-only map traversal (`'map_map_vals`, `'map_filter_map_vals`):
/// each slot passes only the entry's value to the callback and keeps its
/// key on output, while slot identity still follows the key.
#[derive(Debug, Clone, Default)]
struct ValueMapVals(ValueMap);

impl MapCollection for ValueMapVals {
    fn len(&self) -> usize {
        self.0.len()
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        self.0.into_iter().map(|(_, v)| smallvec![v.clone()])
    }

    const SLOT_ARITY: usize = 1;
    fn slot_types(env: &Env, ft: &FnType) -> Result<ArgTypes> {
        let mut vs: LPooled<Vec<Type>> = LPooled::take();
        collect_source_members(env, &ft.args[0].typ, "Map", |t| match t {
            Type::Map(m) => {
                vs.push(m.value.clone());
                true
            }
            _ => false,
        })?;
        Ok(smallvec![union_elems(vs)])
    }

    fn with_keys<'a>(
        &self,
        vals: impl Iterator<Item = Option<&'a Value>>,
    ) -> Option<Value> {
        let mut kv: LPooled<Vec<(Value, Value)>> = self
            .0
            .into_iter()
            .zip(vals)
            .filter_map(|((k, _), v)| Some((k.clone(), v?.clone())))
            .collect();
        Some(entries_to_map(&mut kv))
    }

    fn kept_slots(&self, prev: &Self) -> Option<Kept> {
        self.0.kept_slots(&prev.0)
    }

    fn select(value: Value, fired: bool, spec: &Expr) -> Option<Self> {
        ValueMap::select(value, fired, spec).map(Self)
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
    typ: TypArc<FnType>,
    top_id: ExprId,
    /// The kernels a slot takes from the fused prototype.
    share: Option<SlotShare>,
    /// The argument the callback was at the call, once a check saw it.
    arg: Option<Arc<Expr>>,
    /// Synthetic slot call expressions, indexed by whether the callee is resolved.
    slot_spec: [OnceLock<genn::CallSpec>; 2],
    /// Prototype positional argument `BindId`s, shared onto every slot call so
    /// analysis copies their recorded reads onto the slot's callback formals.
    proto_args: OnceLock<Arc<SmallVec<[BindId; 3]>>>,
}

impl Callback {
    fn zonk(&mut self, memo: &mut crate::typ::ZonkMemo) {
        if let Some(z) = self.typ.zonk_with(memo) {
            self.typ = TypArc::new(z);
        }
    }

    fn with(
        scope: Scope,
        id: BindId,
        typ: TypArc<FnType>,
        top_id: ExprId,
        share: Option<SlotShare>,
        arg: Option<Arc<Expr>>,
    ) -> Self {
        Self {
            scope,
            id,
            typ,
            top_id,
            share,
            arg,
            slot_spec: Default::default(),
            proto_args: OnceLock::new(),
        }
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
        let mut fns: LPooled<Vec<TypArc<FnType>>> = LPooled::take();
        collect_source_members(env, cb_typ, "function", |t| match t {
            Type::Fn(ft) => {
                fns.push(ft.clone());
                true
            }
            _ => false,
        })?;
        let arity = arg_types.len();
        let strip = |ft: TypArc<FnType>| -> Result<TypArc<FnType>> {
            let ft = match ft.args.iter().any(FnArgType::has_default) {
                false => ft,
                true => {
                    let passed = ft.args.iter().filter(|a| !a.has_default()).cloned();
                    TypArc::new(FnType {
                        args: TypSlice::from_iter(passed),
                        ..(*ft).clone()
                    })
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
                TypArc::new(FnType {
                    args: TypSlice::from_iter(args),
                    vargs: None,
                    rtype: Type::Bottom,
                    throws: Type::Bottom,
                    explicit_throws: false,
                    quantifiers: Arc::from_iter([]),
                    bounds: TypSlice::from_iter([]),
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
                TypArc::new(FnType {
                    args: TypSlice::from_iter(args),
                    vargs: None,
                    rtype: union_elems(rtypes),
                    throws: union_elems(throws),
                    explicit_throws,
                    quantifiers: Arc::from_iter([]),
                    bounds: TypSlice::from_iter([]),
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
        self.arg.as_deref().cloned().encode(buf)?;
        let proto_args = self.proto_args.get().map_or(&[][..], |v| v.as_slice());
        buf.put_u8(proto_args.len() as u8);
        for id in proto_args {
            id.encode(buf)?;
        }
        Ok(())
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
        let n = u8::decode(buf)? as usize;
        let mut proto_args: SmallVec<[BindId; 3]> = SmallVec::with_capacity(n);
        for _ in 0..n {
            proto_args.push(BindId::decode(buf)?);
        }
        let cb = Self::with(scope, id, typ, top_id, share, arg);
        if !proto_args.is_empty() {
            let _ = cb.proto_args.set(Arc::new(proto_args));
        }
        Ok(cb)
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
                let ids: SmallVec<[BindId; 3]> = args
                    .iter()
                    .filter_map(|n| match n.view() {
                        NodeView::Ref(r) => Some(r.id),
                        _ => None,
                    })
                    .collect();
                if !ids.is_empty() {
                    let _ = self.proto_args.set(Arc::new(ids));
                }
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
                    if let Some(cs) =
                        call.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
                    {
                        if resolved {
                            cs.share = share.clone();
                        }
                        cs.proto_args = self.proto_args.get().cloned();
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

/// Activation-budget charge for a collection slot whose call does not hold its
/// own lambda activation (an unbound shell or a builtin callee).
#[derive(Debug, Default)]
struct SlotCharge(Option<crate::stack::ControlId>);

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
        if self.0.take() == Some(control.id()) {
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

/// Fold one slot production into the collection's tag via [`Tag::join`].
fn merge_tag(current: Option<Tag>, next: Tag) -> Option<Tag> {
    Some(match current {
        None => next,
        Some(tag) => tag.join(next),
    })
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

fn callback(prototype: &Node) -> Option<&GXLambda> {
    let NodeView::CallSite(site) = prototype.view() else { return None };
    let ApplyView::Lambda(callback) = site.resolved_apply()? else { return None };
    Some(callback)
}

/// The reads of a collection's `prototype`: a tracker's walk asks what
/// runs, which where there are any is the slots.
fn prototype_refs(prototype: &Node, slots: usize, refs: &mut Refs) {
    if slots == 0 || !external_refs() {
        prototype.refs(refs)
    }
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
    if matches!(site.resolved_apply(), Some(ApplyView::Lambda(_))) {
        callback.share =
            share::fuse_prototype(ctx, |ctx| site.fuse_defaults_and_apply(ctx))?;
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
