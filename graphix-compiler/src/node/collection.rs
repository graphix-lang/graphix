use super::{
    NOP, WakeBit,
    bind::Ref,
    callsite::{CallNode, CallSite},
    coretraits::with_hooks,
    genn,
    lambda::GXLambda,
    list,
    pattern::StructPatternNode,
    prune::Prune,
};
use crate::cost::{self, Parts, ProbeSite, SlotPlan, SlotSite};
use crate::{
    ApplyView, BindId, CompileCtx, ExecCtx, Node, NodeView, Notify, PruneMode, Refs, Rt,
    Scope, SourcePosition, Tag, TagValue, Update, View,
    dbgenv::gxdbg_slot,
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
    typ::{FnArgType, FnType, Type},
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::literal;
use bytes::BufMut;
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
            CollectionIntrinsic::Map(MapOp::Init, _) => MapQ::<R, IndexRange>::$f($($arg),*),
            CollectionIntrinsic::Map(_, Flavor::Array) => MapQ::<R, ValArray>::$f($($arg),*),
            CollectionIntrinsic::Map(_, Flavor::List) => {
                MapQ::<R, ListCollection>::$f($($arg),*)
            }
            CollectionIntrinsic::Map(_, Flavor::CMap) => MapQ::<R, ValueMap>::$f($($arg),*),
            CollectionIntrinsic::Fold(Flavor::Array) => FoldQ::<R, ValArray>::$f($($arg),*),
            CollectionIntrinsic::Fold(Flavor::List) => {
                FoldQ::<R, ListCollection>::$f($($arg),*)
            }
            CollectionIntrinsic::Fold(Flavor::CMap) => FoldQ::<R, ValueMap>::$f($($arg),*),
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

    pub(crate) fn build<R: Rt>(
        self,
        ctx: &mut CompileCtx<R>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Arc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node<R>> {
        by_collection!(self, new(self, ctx, spec, scope, top_id, typ, args, prototype))
    }

    pub(crate) fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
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
    /// The types of [`Self::slot_args`], from the intrinsic's signature.
    fn slot_types(ft: &FnType) -> Result<ArgTypes>;
    /// The collection a source value holds; `fired` = the value was
    /// just produced, so a refusal is news worth logging.
    fn select(value: Value, fired: bool) -> Option<Self>;
    /// The elements `keep` keeps, as this collection is under `flavor`.
    fn kept(&self, flavor: Flavor, keep: impl Iterator<Item = bool>) -> Option<Value> {
        let kept =
            self.slot_args().zip(keep).filter_map(|(a, k)| k.then(|| element(a))?);
        flavor.build(&mut kept.collect(), false)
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

/// The intrinsic's source argument type, dereferenced.
fn source_type(ft: &FnType) -> Option<Type> {
    ft.args[0].typ.deref_cloned()
}

impl MapCollection for ValArray {
    fn len(&self) -> usize {
        self.as_ref().len()
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        self.iter().map(|v| smallvec![v.clone()])
    }

    fn select(value: Value, _: bool) -> Option<Self> {
        match value {
            Value::Array(a) => Some(a),
            _ => None,
        }
    }

    fn slot_types(ft: &FnType) -> Result<ArgTypes> {
        match &source_type(ft) {
            Some(Type::Array(t)) => Ok(smallvec![(**t).clone()]),
            _ => bail!("expected Array, got {}", ft.args[0].typ),
        }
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
    let mut kv: LPooled<Vec<(Value, Value)>> = LPooled::take();
    kv.extend(pairs.into_iter().filter_map(|v| {
        let pair = split_pair(v);
        if pair.is_none() {
            log::error!("map result: malformed pair {v:?}");
        }
        pair
    }));
    if check_keys && !kv.iter().all(|(k, _)| super::coretraits::ordered(k)) {
        return None;
    }
    Some(entries_to_map(&mut kv))
}

/// The map of `kv`'s entries, which it drains; the last entry of a key
/// wins. Both engines build a Map HOF's result here, under the
/// core-trait hooks.
pub(crate) fn entries_to_map(kv: &mut LPooled<Vec<(Value, Value)>>) -> Value {
    // insert_many keeps the first of equal keys, so it sees them last
    // first; an Ord that is no total order (a user impl) may panic its
    // sort, and the map is then built a pair at a time, wrong but whole
    // CR claude for claude: [bug/high] This catch, and the one in core's sorted() for
    // array::sort, are the only places that survive the sort panic a user Ord with no
    // total order raises. Every other bulk build of a Value-keyed map sorts under the
    // same hooks with no catch, and the panic kills the runtime ('graphix runtime is
    // dead'). The unguarded sites are fc_map_union's insert_many, the two
    // Map::from_iter in Type::cast_inner, and MapCollection::kept for ValueMap. In
    // cast_inner the keys come from data (json, pack, netidx reads), so whether the
    // sort trips is the data's choice. The kept site is the node-walk map::filter: the
    // fused filter survives and prints 'filter 26', while --no-fusion dies. Fix: build
    // every Value-keyed map through one helper that never runs Rust's sort under user
    // hooks. It can insert pair by pair, and for kept it can remove the dropped keys
    // from the already-ordered source. Then no catch_unwind needs to wrap code that
    // runs Graphix hooks. probe:
    // design/review-2026-11-16/repro/x-panics-map-ord-sort.gx,
    // design/review-2026-11-16/repro/x-panics-map-ord-cast.gx (x-panics-01)
    // 2026-11-30 claude: The kept site is closed: ValueMap::kept (the node-walk
    // map::filter) and the fused filter's result now build through entries_to_map,
    // which holds this catch, so --no-fusion survives a filter under an Ord that is no
    // total order and prints 'filter 26' as the fused run does (a variant of
    // x-panics-map-ord-sort.gx with map::filter and map::filter_kv in place of the
    // union, both engines, exit 0). What stands: fc_map_union's insert_many (the probe
    // as written still dies on it, both engines) and the two Map::from_iter in
    // Type::cast_inner.
    // 2026-11-30 claude: fc_map_union, which this CR names, is map_union in the map
    // package since 2026-11-30 (stdlib/graphix-package-map/src/lib.rs): the builtin
    // moved to the package that binds it, its insert_many unchanged.
    let bulk = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        CMap::from_iter(kv.iter().rev().cloned())
    }));
    Value::Map(bulk.unwrap_or_else(|_| {
        let mut m = CMap::new();
        for (k, v) in kv.drain(..) {
            m.insert_cow(k, v);
        }
        m
    }))
}

impl MapCollection for ValueMap {
    fn len(&self) -> usize {
        CMap::len(self)
    }

    fn slot_args(&self) -> impl Iterator<Item = Args> {
        self.into_iter().map(|(k, v)| smallvec![k.clone(), v.clone()])
    }

    fn slot_types(ft: &FnType) -> Result<ArgTypes> {
        match &source_type(ft) {
            Some(Type::Map(m)) => Ok(smallvec![m.key.clone(), m.value.clone()]),
            _ => bail!("expected Map, got {}", ft.args[0].typ),
        }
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

    fn select(value: Value, _: bool) -> Option<Self> {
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

    fn select(value: Value, _: bool) -> Option<Self> {
        let len = list::len(&value)?;
        Some(Self { value, len })
    }

    fn slot_types(ft: &FnType) -> Result<ArgTypes> {
        match &source_type(ft) {
            Some(Type::List(t)) => Ok(smallvec![(**t).clone()]),
            _ => bail!("expected List, got {}", ft.args[0].typ),
        }
    }
}

/// The largest count `array::init`/`list::init` build; a larger one is
/// bottom on both engines, and the node-walk logs it once per fired count.
pub const MAX_ARRAY_INIT_LEN: i64 = 16 * 1024 * 1024;

/// The diagnostic of a collection init count past the element limit,
/// from both engines.
pub(crate) fn log_init_oversize(n: i64) {
    log::error!(
        target: crate::FAILURE_TARGET,
        "collection init size {n} exceeds the {MAX_ARRAY_INIT_LEN} element limit"
    );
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

    fn select(value: Value, fired: bool) -> Option<Self> {
        let Value::I64(n) = value else { return None };
        if n > MAX_ARRAY_INIT_LEN {
            if fired {
                log_init_oversize(n);
            }
            return None;
        }
        Some(Self(n.max(0) as usize))
    }

    fn slot_types(_: &FnType) -> Result<ArgTypes> {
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
    typ: Arc<FnType>,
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
        typ: Arc<FnType>,
        top_id: ExprId,
        share: Option<SlotShare>,
        arg: Option<Arc<Expr>>,
    ) -> Self {
        Self { scope, id, typ, top_id, share, arg, slot_spec: Default::default() }
    }

    /// The source's bind and the callback of an intrinsic whose formals
    /// are `args`: the source first, the callback last, taking `arity`
    /// arguments beside the labels it defaults, which its call fills.
    fn of_args(
        scope: &Scope,
        top_id: ExprId,
        typ: &FnType,
        args: &[StructPatternNode],
        arity: usize,
    ) -> Result<(BindId, Self)> {
        let name = |p: &StructPatternNode, what: &str| {
            p.single_bind_id()
                .ok_or_else(|| anyhow!("collection {what} argument must be a name"))
        };
        let (Some(source), Some(callback)) = (args.first(), args.last()) else {
            bail!("a collection intrinsic takes a source and a callback")
        };
        let typ = match typ.args.last().map(|a| &a.typ) {
            Some(Type::Fn(ft)) => ft.clone(),
            Some(t) => bail!("collection callback must be a function, got {t}"),
            None => bail!("a collection intrinsic takes a callback"),
        };
        let typ = match typ.args.iter().any(FnArgType::has_default) {
            false => typ,
            true => {
                let passed = typ.args.iter().filter(|a| !a.has_default()).cloned();
                Arc::new(FnType { args: Arc::from_iter(passed), ..(*typ).clone() })
            }
        };
        if typ.args.len() != arity {
            let s = if arity == 1 { "" } else { "s" };
            bail!(
                "this collection's callback takes {arity} argument{s}, but its type {typ} takes {}",
                typ.args.len()
            )
        }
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

    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let scope = scope_decode(buf)?;
        let id = BindId::decode(buf)?;
        let typ = Pack::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let share = match u8::decode(buf)? {
            0 => None,
            _ => Some(SlotShare::image_decode(ctx, buf)?),
        };
        let arg = Option::<Expr>::decode(buf)?.map(Arc::new);
        Ok(Self::with(scope, id, typ, top_id, share, arg))
    }

    fn see_arg<R: Rt>(&mut self, ctx: &CompileCtx<R>) {
        if let Some(arg) = ctx.fn_param_args.get(&self.id) {
            self.arg = Some(arg.clone());
        }
    }

    /// A slot's argument: a variable only the slot's call reads, so no
    /// name in the environment.
    fn slot_arg<R: Rt>(
        &self,
        ctx: &mut CompileCtx<R>,
        index: usize,
        name: &str,
        typ: &Type,
    ) -> (BindId, Node<R>) {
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
    fn spec<R: Rt>(&self, ctx: &CompileCtx<R>) -> Arc<Expr> {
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
    fn call<R: Rt>(
        &self,
        ctx: &mut CompileCtx<R>,
        args: SmallVec<[Node<R>; 2]>,
        kind: CallKind,
    ) -> Node<R> {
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
                        && let Some(cs) = call
                            .downcast_mut::<CallNode<R>>()
                            .and_then(CallNode::call_mut)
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
    fn slot<R: Rt>(ctx: &ExecCtx<'_, R>, prototype: &Node<R>) -> Self {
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
fn resize<R: Rt, S>(
    ctx: &mut ExecCtx<'_, R>,
    slots: &mut Vec<S>,
    n: usize,
    delete: fn(&mut S, &mut ExecCtx<'_, R>),
    mut add: impl FnMut(&mut ExecCtx<'_, R>) -> S,
) -> bool {
    let old = slots.len();
    for mut s in slots.drain(n.min(old)..) {
        delete(&mut s, ctx)
    }
    if slots.len() < n {
        while slots.len() < n {
            let s = add(ctx);
            slots.push(s)
        }
        ctx.apply_deferred();
    }
    old != n
}

/// Run a check pass `f` over `nodes` in order, each error in its node's
/// context.
fn each<R: Rt, const N: usize>(
    nodes: [&mut Node<R>; N],
    mut f: impl FnMut(&mut Node<R>) -> Result<()>,
) -> Result<()> {
    nodes.into_iter().try_for_each(|n| {
        let r = f(n);
        wrap!(n, r)
    })
}

/// A collection's source as one update read it.
struct Sourced<C> {
    tag: Tag,
    /// `None` while the source is bottom or not a collection.
    source: Option<C>,
    /// The slot count changed.
    resized: bool,
    /// The source returned from bottom.
    back: bool,
    /// It paused the slots, which resume.
    paused: bool,
    /// Its elements moved: it fired, or the collection woke.
    moved: bool,
    /// Which slots are fresh, where they are not the ones past the old
    /// length: slots that follow their elements ([`MapCollection::kept_slots`]).
    born: Option<LPooled<Vec<bool>>>,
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

/// What a collection's slots are to [`take_source`].
struct SlotKind<R: Rt, S> {
    delete: fn(&mut S, &mut ExecCtx<'_, R>),
    call: fn(&mut S) -> &mut Node<R>,
    /// The variables its call reads of the collection ([`Args`]).
    elements: fn(&S) -> &[BindId],
}

/// Update a collection's source and, when it holds a collection, fit
/// the slots to it (`make` builds a slot of the call kind the prototype
/// settled on): by position, or, where `prev`'s slots follow their
/// elements, each kept with its element. Build the fresh slots' instances
/// where `build` says, and deliver each slot its element, or a map's key
/// and value: a fresh slot always, any slot when the elements moved. A
/// bottom source forgets the length; the slots stay,
/// paused when it turns bottom (`kind.call`'s sleep, as a deselected arm's)
/// and resumed when it returns ([`SourceSeen::Paused`]).
#[allow(clippy::too_many_arguments)]
fn take_source<R: Rt, C: MapCollection, S: Send>(
    ctx: &mut ExecCtx<'_, R>,
    source: &mut Node<R>,
    prototype: &Node<R>,
    prev: &C,
    slots: &mut Vec<S>,
    seen: &mut SourceSeen,
    woke: bool,
    build: &mut ProbeSite,
    kind: SlotKind<R, S>,
    mut make: impl FnMut(&mut ExecCtx<'_, R>, CallKind) -> S,
) -> Sourced<C> {
    let old_len = slots.len();
    let (tag, sval) = {
        let tv = source.update(ctx);
        let tag = tv.tag();
        (tag, if tag.is_bottom() { None } else { Some(tv.value_cloned()) })
    };
    let moved = tag.triggers() || tag.moved() || woke;
    let source = sval.and_then(|value| C::select(value, tag.triggers()));
    let Some(source) = source else {
        match seen {
            SourceSeen::Paused => (),
            _ if slots.is_empty() => *seen = SourceSeen::Absent,
            _ => {
                for slot in slots.iter_mut() {
                    (kind.call)(slot).sleep(ctx);
                }
                *seen = SourceSeen::Paused;
            }
        }
        return Sourced {
            tag,
            source: None,
            resized: false,
            back: false,
            paused: false,
            moved,
            born: None,
        };
    };
    let (back, paused) = match std::mem::replace(seen, SourceSeen::Present) {
        SourceSeen::Absent => (true, false),
        SourceSeen::Paused => (true, true),
        SourceSeen::Present => (false, false),
    };
    // what a slot calls, decided once a slot is added
    let mut call_kind = None;
    let mut make = |ctx: &mut ExecCtx<'_, R>| {
        let k = call_kind.get_or_insert_with(|| CallKind::slot(ctx, prototype)).clone();
        make(ctx, k)
    };
    let deliver = |ctx: &mut ExecCtx<'_, R>, slot: &S, args: Args| {
        for (id, value) in (kind.elements)(slot).iter().zip(args) {
            ctx.deliver(*id, TagValue::tagged(value, tag), Notify::Walk);
        }
    };
    // a standing source holds what it held: its slots stand where they are
    let kept = match moved || back {
        true => with_hooks(ctx, || source.kept_slots(prev)),
        false => None,
    };
    let Some(kept) = kept else {
        let resized = resize(ctx, slots, source.len(), kind.delete, &mut make);
        let fresh = old_len.min(slots.len());
        build_fresh(ctx, &mut slots[fresh..], build, kind.call);
        let from = if moved { 0 } else { fresh };
        for (slot, args) in slots[from..].iter().zip(source.slot_args().skip(from)) {
            deliver(ctx, slot, args)
        }
        return Sourced {
            tag,
            source: Some(source),
            resized,
            back,
            paused,
            moved,
            born: None,
        };
    };
    let mut old: LPooled<Vec<S>> = slots.drain(..).collect();
    let mut old = old.drain(..).enumerate();
    let mut born: LPooled<Vec<bool>> = LPooled::take();
    for held in kept.iter() {
        // the slots kept keep their order, so one pass over the old ones
        // finds each and deletes what stands before it
        let found = held.and_then(|at| {
            old.by_ref().find_map(|(i, mut slot)| match i == at as usize {
                true => Some(slot),
                false => {
                    (kind.delete)(&mut slot, ctx);
                    None
                }
            })
        });
        born.push(found.is_none());
        let slot = match found {
            Some(slot) => slot,
            None => make(ctx),
        };
        slots.push(slot)
    }
    for (_, mut slot) in old {
        (kind.delete)(&mut slot, ctx)
    }
    ctx.apply_deferred();
    for (slot, args) in slots.iter().zip(source.slot_args()) {
        deliver(ctx, slot, args)
    }
    Sourced {
        tag,
        source: Some(source),
        resized: old_len != slots.len(),
        back,
        paused,
        moved,
        born: Some(born),
    }
}

// CR claude for eric: [perf/medium] A node-walked slot costs several KB. array::init +
// array::map(arr, |x| x + 1) over 1M elements is killed past 6 GB under --no-fusion,
// while 500k fits (in 6.8 s) and init alone at 1M fits. With default flags, a 1M map
// whose callback calls str::parse (node-walked, so the map cannot fuse) is killed the
// same way after about 10 s. Any program that maps a million rows with an unfusable
// callback cannot run in a few GB. Heap-profile what one slot holds (its CallSite and
// instance, the element's store entry, its state) and shrink the largest part, or
// decide that this per-element cost is the model to keep. Record the cost in
// design/collection_intrinsics.md either way. probe:
// design/review-2026-11-16/repro/x-rerun-5-nodewalk-slot-memory.sh (x-rerun-5-05)
#[derive(Debug)]
struct Slot<R: Rt> {
    /// The variables its call reads of the collection ([`Args`]).
    ids: ArgIds,
    call: Node<R>,
    state: SlotState,
}

/// The arguments a slot's call takes of its collection, from the
/// callback's `first`: each variable and the node that reads it.
fn element_args<R: Rt>(
    ctx: &mut CompileCtx<R>,
    callback: &Callback,
    first: usize,
    element_types: &[Type],
) -> (ArgIds, SmallVec<[Node<R>; 2]>) {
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

impl<R: Rt> Slot<R> {
    fn new(
        ctx: &mut CompileCtx<R>,
        callback: &Callback,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let (ids, args) = element_args(ctx, callback, 0, element_types);
        // CR claude for claude: [bug/low] A slot whose callback is a builtin
        // (`array::init(n, count)`) is never charged to the activation budget. Only a
        // lambda instance's construction calls stack::activation_born, and a builtin
        // callee builds none. With GRAPHIX_ACTIVATION_BUDGET=1000, 300000 `count` slots
        // run to completion while `|i| count(i)` stops at the budget, though
        // design/atomic_recursion.md and the book's recursion page say the budget
        // counts collection slots. Fix: charge a slot whose call builds no lambda
        // instance here and release it in Slot::delete (a lambda callback is already
        // charged through its instance), or say in both docs that only lambda
        // activations count. probe:
        // design/review-2026-11-16/repro/x-rerun-3-builtin-slots-uncharged.sh
        // (x-rerun-3-04)
        let call = callback.call(ctx, args, kind);
        Self { ids, call, state: SlotState::Bottom }
    }

    /// The slot's value; `finish` runs only once every slot holds one.
    fn value(&self) -> &Value {
        self.state.value().expect("finish runs once every slot holds a value")
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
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
fn decode_elements(buf: &mut &[u8]) -> Result<(ArgTypes, ArgIds), PackError> {
    let (mut types, mut ids) = (ArgTypes::new(), ArgIds::new());
    for _ in 0..u8::decode(buf)? {
        types.push(Type::decode(buf)?);
        ids.push(BindId::decode(buf)?);
    }
    Ok((types, ids))
}

#[derive(Debug)]
pub struct MapQBase<R: Rt> {
    pub(crate) source: Node<R>,
    pub(crate) prototype: Node<R>,
    op: MapOp,
    flavor: Flavor,
    /// What a slot's call takes of the collection ([`Args`]).
    element_types: ArgTypes,
    prototype_ids: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
    check_keys: bool,
}

impl<R: Rt> MapQBase<R> {
    fn with(
        source: Node<R>,
        prototype: Node<R>,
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
    fn nodes_mut(&mut self) -> [&mut Node<R>; 2] {
        [&mut self.source, &mut self.prototype]
    }

    /// The fused loop for a call site's intrinsic call; `recursion` is
    /// the prototype call and the name of the recursion the slots call,
    /// where the call names it bare.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite<R>,
        recursion: Option<(&CallSite<R>, BindId)>,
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
        source: &Node<R>,
        call: &CallSite<R>,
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
        source: &Node<R>,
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
        source: &Node<R>,
        body: &Node<R>,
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

    pub(crate) fn callback(&self) -> Option<&GXLambda<R>> {
        callback(&self.prototype)
    }

    /// The traversal's result once every slot holds a value.
    fn finish<C: MapCollection>(&self, slots: &[Slot<R>], source: &C) -> Option<Value> {
        let taken = |slot: &Slot<R>| matches!(slot.value(), Value::Bool(true));
        let not_null = |v: &&Value| !matches!(v, Value::Null);
        let mut elems: LPooled<Vec<Value>> = match self.op {
            MapOp::Init | MapOp::Map => slots.iter().map(|s| s.value().clone()).collect(),
            MapOp::Filter => return source.kept(self.flavor, slots.iter().map(taken)),
            MapOp::FilterMap => {
                slots.iter().filter_map(|s| kept(s.value())).cloned().collect()
            }
            MapOp::FlatMap if self.flavor == Flavor::CMap => {
                let maps = slots.iter().filter_map(|s| match s.value() {
                    Value::Map(m) => Some(m),
                    _ => None,
                });
                let entries = maps.flat_map(|m| m.into_iter());
                let mut kv = entries.map(|(k, v)| (k.clone(), v.clone())).collect();
                return Some(entries_to_map(&mut kv));
            }
            MapOp::FlatMap => {
                let mut elems = LPooled::take();
                for s in slots {
                    self.flavor.extend(&mut elems, s.value())
                }
                elems
            }
            MapOp::Find => {
                let found = slots.iter().zip(source.slot_args()).find(|(s, _)| taken(s));
                return Some(found.and_then(|(_, a)| C::found(a)).unwrap_or(Value::Null));
            }
            MapOp::FindMap => {
                let found = slots.iter().map(Slot::value).find(not_null);
                return Some(found.cloned().unwrap_or(Value::Null));
            }
        };
        self.flavor.build(&mut elems, self.check_keys)
    }
}

#[derive(Debug)]
struct MapQ<R: Rt, C: MapCollection> {
    slept: WakeBit,
    base: MapQBase<R>,
    callback: Callback,
    slots: LPooled<Vec<Slot<R>>>,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    fork: SlotSite,
}

impl<R: Rt, C: MapCollection> MapQ<R, C> {
    fn with(base: MapQBase<R>, callback: Callback) -> Node<R> {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            slots: LPooled::take(),
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            fork: SlotSite::default(),
        })
    }

    fn new(
        intrinsic: CollectionIntrinsic,
        ctx: &mut CompileCtx<R>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Arc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node<R>> {
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a map intrinsic")
        };
        if typ.args.len() != 2 || args.len() != 2 {
            bail!("collection map intrinsic requires two arguments")
        }
        let element_types = C::slot_types(typ)?;
        let arity = element_types.len();
        let (source_id, callback) = Callback::of_args(scope, top_id, typ, args, arity)?;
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
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, prototype) = (decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_ids) = decode_elements(buf)?;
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
        Ok(Self::with(base, Callback::image_decode(ctx, buf)?))
    }

    fn finish(&self, ctx: &mut ExecCtx<'_, R>) -> Option<Value> {
        with_hooks(ctx, || self.base.finish(&self.slots, &self.current))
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
/// first dispatch runs under a forced init view. The slots run in order
/// when `rebound`, the cycle their callback changes, and are decided again
/// once they are bound to it.
// CR claude for claude: [doc-drift/low] The doc above says a fresh slot's first
// dispatch 'runs under a forced init view'. It runs under ExecCtx::enter_body
// (SlotViews::run): it is entered, nothing in it is born
// (design/bind_driven_bodies.md). The same pre-bind-driven wording stands in
// CallSite::prime_bound's doc ('under the init view', while its code calls enter_body)
// and in ChildBlock's doc in fusion/emit_helpers.rs ('born with the init view'). Say
// 'entered', or drop the clause, in all three. Found by reading; not run.
// (c-collection-03)
fn update_slots<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    slots: &mut [Slot<R>],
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
fn woken_slots<R: Rt, T>(
    ctx: &mut ExecCtx<'_, R>,
    old_len: usize,
    born: Option<&[bool]>,
    paused: bool,
    update: impl FnOnce(&mut ExecCtx<'_, R>, SlotViews) -> T,
) -> T {
    if !paused {
        let views = SlotViews { old_len, born, standing: View::Cycle, skip_idle: false };
        return update(ctx, views);
    }
    // a standing slot resumes; a fresh one is entered as any body is
    let views = SlotViews { old_len, born, standing: View::Wake, skip_idle: false };
    ctx.under(View::Wake, |ctx| super::wake::in_body(ctx, |ctx| update(ctx, views)))
}

/// The view each slot updates under: a fresh slot's birth, a standing
/// one's cycle, or its wake when the source came back from bottom.
#[derive(Clone, Copy)]
struct SlotViews<'a> {
    old_len: usize,
    /// The fresh slots, where they are not the ones from `old_len` on
    /// ([`Sourced::born`]).
    born: Option<&'a [bool]>,
    standing: View,
    skip_idle: bool,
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
    fn run<R: Rt, T>(
        self,
        ctx: &mut ExecCtx<'_, R>,
        i: usize,
        f: impl FnOnce(&mut ExecCtx<'_, R>) -> T,
    ) -> T {
        if self.fresh(i) { ctx.enter_body(f) } else { ctx.under(self.standing, f) }
    }

    fn idle(self, i: usize) -> bool {
        !self.fresh(i) && self.standing == View::Cycle
    }
}

/// Update `slots`, the first at index `at`, in sibling branches of
/// `grain` slots each, adding each branch's ticks to `timed`.
fn update_ranges<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    slots: &mut [Slot<R>],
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
/// it; a slot built in order binds at its first update. `call` is a
/// slot's call.
// CR claude for eric: [perf/high] A collection builds, checks and analyzes one instance
// of its callback per element at run time (`CallSite::prebind`, `build_bound`), so a
// callback that does not fuse costs a node graph per element. Filtering 400,000 short
// strings with `re::is_match` peaks at 3.0 GB and 33 s of CPU on the debug binary,
// against 97 MB and 1.2 s with `str::ends_with`; `str::parse` over 100,000 strings
// takes 1.1 GB. Every `Effect::Stateless(None)` builtin (`str::parse`, the `re::*`
// calls, the sorts, the json/toml/pack writers) puts an ordinary data loop on this
// path, and nothing warns of it. A callback whose body `analysis::def_body_facts` finds
// pure holds no per-slot state: evaluate one instance over the elements in order, as
// the kernel loop and the tail driver do, and keep an instance per slot only for a body
// that keeps state; or give those builtins fast-call entries. probe:
// design/review-2026-11-16/repro/a-compiler-slot-cliff.sh (a-compiler-01)
fn build_fresh<R: Rt, S: Send>(
    ctx: &mut ExecCtx<'_, R>,
    fresh: &mut [S],
    site: &mut ProbeSite,
    call: fn(&mut S) -> &mut Node<R>,
) {
    if fresh.is_empty() {
        return;
    }
    let prebind = |ctx: &mut CompileCtx<R>, slots: &mut [S]| {
        // CR claude for claude: [bug/medium] The activation budget does not stop a
        // collection's growth. Each prebound instance is charged
        // (stack::activation_born), and the charge that passes the budget stops the
        // runtime. But this loop never polls ctx.control.interrupted(), so it keeps
        // building every remaining slot's instance. resize has already built every slot
        // shell before anything checks the stop. With GRAPHIX_ACTIVATION_BUDGET=1000, a
        // 2M-element array::init over a stateful callback is OOM-killed under the
        // default GRAPHIX_PAR=auto instead of stopping, and under PAR=off it stops only
        // after 4 s of shell building. Return here once ctx.control.interrupted() is
        // true. In resize, stop adding slots once ctx.interrupted() is true, or charge
        // a shell to the budget. probe:
        // design/review-2026-11-16/repro/x-rerun-4-budget-slot-growth.gx (x-rerun-4-01)
        for slot in slots {
            if let Some(cs) =
                call(slot).downcast_mut::<CallNode<R>>().and_then(CallNode::call_mut)
            {
                cs.prebind(ctx)
            }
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

// CR claude for claude: [bug/high] This skips a standing slot's whole call when its
// body's boundary is clean, but nothing checks the slot's function. A callback that
// changed quietly (Tag::MOVED: a function value an arm's wake recomputed, held outside
// through a reference) reaches the intrinsic's formal through ExecCtx::stand. That
// never enters event.variables, so `rebound` in MapQ::update stays false. The body does
// not read the function, so its boundary is clean too. Every idle slot keeps calling
// the old callee: a pruned array::map, filter or find keeps the old callback's results
// until the source moves or the callback fires, while unpruned they switch, and
// GRAPHIX_PRUNE=audit panics. Fix: treat a callback whose store entry is stamped this
// cycle (fired or stood moved) as rebound, or decline here when the slot's fnode was
// marked this cycle. Pin a fired and a moved callback over a standing source in
// lang::prune. probe:
// design/review-2026-11-16/repro/c-collection-prune-skips-moved-callback.gx
// (c-collection-01)
fn skip_idle_slot<R: Rt>(ctx: &mut ExecCtx<'_, R>, slot: &mut Slot<R>) -> bool {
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

fn update_slots_in_order<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    slots: &mut [Slot<R>],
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
    }
    Some(production)
}

impl<R: Rt, C: MapCollection> Update<R> for MapQ<R, C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        f(&self.base.source);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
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

    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<Option<Node<R>>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
        let woke = self.slept.take();
        let old_len = self.slots.len();
        let mut production = None;
        let (callback, element_types) = (&self.callback, &self.base.element_types);
        let sourced = take_source::<_, C, _>(
            ctx,
            &mut self.base.source,
            &self.base.prototype,
            &self.current,
            &mut self.slots,
            &mut self.seen,
            woke,
            &mut self.fork.build,
            SlotKind {
                delete: Slot::delete,
                call: |s| &mut s.call,
                elements: |s| &s.ids,
            },
            |ctx, kind| Slot::new(ctx, callback, element_types, kind),
        );
        let Sourced { tag, source, resized, back, paused, moved, born } = sourced;
        let Some(source) = source else {
            return self.resident.set_bottom_as(tag);
        };
        self.current = source;
        {
            // a resize or a return is a new result, fired as the source
            // fired; so are moved elements under a result that reads them
            let tag = tag.moved_if(resized || back);
            if resized || back || (self.base.op.reads_elements() && moved) {
                production = merge_tag(production, tag);
            }
            if self.slots.is_empty() {
                let v = self.finish(ctx);
                return match v {
                    Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                    None => self.resident.set_bottom_as(tag),
                };
            }
        }
        let callback = self.callback.id;
        // CR claude for claude: [bug/high] `rebound` sees only a callback written in
        // the cycle the slots run. A callback that changes while the source is bottom
        // (the early return above, before update_slots) is never treated as a rebind,
        // and by the same reading neither is one that changes while this node sleeps.
        // SlotSite::redecide never runs, so the slots keep the independence verdict the
        // old callback earned. Under GRAPHIX_PAR=force, slots whose new callback calls
        // an ORDERED queuefn fork and reach the queue in a different order each run,
        // unlike the serial walk. The comment below describes the wake catch-up this
        // fix relied on, which bind-driven bodies deleted. Fix: record the missed
        // change (a pending-redecide bit set on the bottom return and in sleep, or a
        // comparison of the callback value the slots last ran with) and redecide before
        // update_slots; delete the catch-up comment. probe:
        // design/review-2026-11-16/repro/x-rerun-1-collection-pause-rebind-fork.gx
        // (x-rerun-1-01)
        let slots = woken_slots(
            ctx,
            old_len,
            born.as_ref().map(|born| &born[..]),
            paused,
            |ctx, mut views| {
                // after the paused slots' catch-up, which delivers a callback
                // that changed meanwhile
                // CR claude for claude: [perf/low] `rebound` is true whenever the callback
                // binding is delivered, also when it fires with the function the slots
                // already call: the slot calls keep their instances, yet `update_slots`
                // runs them in order and redecides the site. A callback that fires every
                // cycle (`let f = select n { .. => g1, .. }` over an `n` that fires) never
                // forks. Take the cycle as a rebind only when the delivered function is not
                // the one slot 0's call is bound to. probe:
                // design/review-2026-11-16/repro/x-parallel-callback-refired-never-forks.gx
                // (x-parallel-03)
                // CR claude for claude: [bug/high] `rebound` reads the event overlay alone,
                // and a callback a wake moved is stood in the store with no overlay entry
                // (`publish_production` -> `ExecCtx::stand`). So `skip_idle` stays on and
                // `skip_idle_slot` skips every slot's call: the slots keep the old
                // function's results where an unpruned walk rebinds them, and
                // `update_slots` is not told to run them in order. `array::map`,
                // `array::filter` and `list::map` diverge under `Pair::Prune`, and
                // `GRAPHIX_PRUNE=audit` panics. Take the callback as rebound when its entry
                // was delivered this cycle by overlay or by stamp (`read_var` answering
                // `VarRead::Delivered`), and pin a moved callback in `lang::prune`. probe:
                // design/review-2026-11-16/repro/c-prune-wake-idle-slot-moved-callback.gx
                // (c-prune-wake-01)
                let retired = self.slots.iter().any(|s| {
                    matches!(s.call.view(), NodeView::CallSite(site) if site.is_retired())
                });
                let rebound = ctx.event.variables.contains_key(&callback) || retired;
                views.skip_idle = !moved && !rebound && ctx.event.view == View::Cycle;
                update_slots(ctx, &mut self.slots, &mut self.fork, views, rebound)
            },
        );
        match slots {
            None => return self.resident.ride(),
            Some(Some(tag)) => production = merge_tag(production, tag),
            Some(None) => (),
        }
        // Bottomness is a question about the slots now; the production
        // tag decides only the fired bit.
        let poisoned = self.slots.iter().any(|slot| slot.state.is_bottom());
        if gxdbg_slot() {
            eprintln!(
                "SLOT map prod={:?} poisoned={poisoned} slots={:?}",
                production.map(|t| t.bits()),
                self.slots.iter().map(|s| &s.state).collect::<LPooled<Vec<_>>>(),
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
        match self.finish(ctx) {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.set_bottom_as(tag),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.prototype.delete(ctx);
        for id in base.prototype_ids.iter() {
            ctx.rt.store_release(id);
        }
        for slot in slots.iter_mut() {
            slot.delete(ctx);
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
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
        for slot in self.slots.iter() {
            refs.bound.extend(slot.ids.iter().copied());
            slot.call.refs(refs);
        }
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.slept.set();
        // Slot values survive sleep: sleep is pause.
        self.base.source.sleep(ctx);
        for slot in self.slots.iter_mut() {
            slot.call.sleep(ctx);
        }
    }

    fn view(&self) -> NodeView<'_, R> {
        NodeView::MapQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection operation does not emit CLIF"))
    }
}

#[derive(Debug)]
struct FoldSlot<R: Rt> {
    acc_id: BindId,
    element_ids: ArgIds,
    call: Node<R>,
    state: SlotState,
}

impl<R: Rt> FoldSlot<R> {
    fn new(
        ctx: &mut CompileCtx<R>,
        callback: &Callback,
        acc_type: &Type,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let (acc_id, acc) = callback.slot_arg(ctx, 0, "collection_acc", acc_type);
        let (element_ids, elements) = element_args(ctx, callback, 1, element_types);
        let mut args: SmallVec<[Node<R>; 2]> = smallvec![acc];
        args.extend(elements);
        let call = callback.call(ctx, args, kind);
        Self { acc_id, element_ids, call, state: SlotState::Bottom }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.call.delete(ctx);
        ctx.rt.store_release(&self.acc_id);
        for id in self.element_ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

#[derive(Debug)]
pub struct FoldQBase<R: Rt> {
    pub(crate) source: Node<R>,
    pub(crate) init: Node<R>,
    pub(crate) prototype: Node<R>,
    flavor: Flavor,
    /// What a slot's call takes after its accumulator ([`Args`]).
    element_types: ArgTypes,
    prototype_acc: BindId,
    prototype_elements: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
}

impl<R: Rt> FoldQBase<R> {
    fn with(
        source: Node<R>,
        init: Node<R>,
        prototype: Node<R>,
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
    fn nodes_mut(&mut self) -> [&mut Node<R>; 3] {
        [&mut self.source, &mut self.init, &mut self.prototype]
    }

    /// The fused loop for a call site's intrinsic call, as
    /// [`MapQBase::emit_clif_call`]'s.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite<R>,
        recursion: Option<(&CallSite<R>, BindId)>,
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
        source: &Node<R>,
        init: &Node<R>,
        call: &CallSite<R>,
        name: BindId,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source)
            || emit::node_is_bottom(init)
            || cx.recursion_kernel(call, name).is_none()
        {
            return Ok(None);
        }
        let Some(ftype) = call.resolved_ftype() else { return Ok(None) };
        let acc = CallbackParam::bound(literal!("__acc"), self.prototype_acc);
        let params = bound_params(&self.prototype_elements);
        let elements = Elements { params: &params, types: &self.element_types };
        let fold = FoldParts { init, body: &self.prototype, acc: &acc, elements };
        let prev = cx.swap_recursion_call(Some((call.spec().id, name)));
        let r = emit_fold_kind(cx, source, fold, &ftype.rtype, self.flavor);
        cx.swap_recursion_call(prev);
        r
    }

    fn emit(
        &self,
        source: &Node<R>,
        init: &Node<R>,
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
        emit_fold_kind(cx, source, fold, &callback.typ().rtype, self.flavor)
    }

    pub(crate) fn callback(&self) -> Option<&GXLambda<R>> {
        callback(&self.prototype)
    }
}

#[derive(Debug)]
struct FoldQ<R: Rt, C: MapCollection> {
    slept: WakeBit,
    base: FoldQBase<R>,
    callback: Callback,
    acc_type: Type,
    slots: LPooled<Vec<FoldSlot<R>>>,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    build: ProbeSite,
}

impl<R: Rt, C: MapCollection> FoldQ<R, C> {
    fn with(base: FoldQBase<R>, callback: Callback, acc_type: Type) -> Node<R> {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            acc_type,
            slots: LPooled::take(),
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            build: ProbeSite::default(),
        })
    }

    fn new(
        intrinsic: CollectionIntrinsic,
        ctx: &mut CompileCtx<R>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Arc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node<R>> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a fold intrinsic")
        };
        if typ.args.len() != 3 || args.len() != 3 {
            bail!("collection fold intrinsic requires three arguments")
        }
        let element_types = C::slot_types(typ)?;
        let arity = 1 + element_types.len();
        let (source_id, callback) = Callback::of_args(scope, top_id, typ, args, arity)?;
        let init_id = args[1]
            .single_bind_id()
            .ok_or_else(|| anyhow!("collection init argument must be a name"))?;
        let acc_type = typ.args[1].typ.clone();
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
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Node<R>, PackError> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, init, prototype) =
            (decode_node(ctx, buf)?, decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_elements) = decode_elements(buf)?;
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
        let acc_type = Type::decode(buf)?;
        Ok(Self::with(base, callback, acc_type))
    }
}

impl<R: Rt, C: MapCollection> Update<R> for FoldQ<R, C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node<R>)) {
        f(&self.base.source);
        f(&self.base.init);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node<R>)) {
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

    fn fuse(&mut self, ctx: &mut CompileCtx<R>) -> Result<Option<Node<R>>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> &TagValue {
        let woke = self.slept.take();
        let old_len = self.slots.len();
        let (callback, acc, elt) =
            (&self.callback, &self.acc_type, &self.base.element_types);
        let sourced = take_source::<_, C, _>(
            ctx,
            &mut self.base.source,
            &self.base.prototype,
            &self.current,
            &mut self.slots,
            &mut self.seen,
            woke,
            &mut self.build,
            SlotKind {
                delete: FoldSlot::delete,
                call: |s| &mut s.call,
                elements: |s| &s.element_ids,
            },
            |ctx, kind| FoldSlot::new(ctx, callback, acc, elt, kind),
        );
        let Sourced { tag, source, resized, back, paused, moved, born } = sourced;
        // A bottom init is a poisoned delivery to slot 0's acc, not a
        // whole-fold abort: a callback that never consumes the acc
        // recovers.
        let init = self.base.init.update(ctx).clone();
        let Some(source) = source else {
            return self.resident.set_bottom_as(tag);
        };
        self.current = source;
        // a quiet acc is news to no slot: it only stands, unless the
        // slots read their accs anew
        let anew = moved || woke || back;
        // a slot kept with its element may follow another slot now: the
        // accumulator it reads moved, whatever fed it
        let reseated = born.is_some();
        let pass_acc = |ctx: &mut ExecCtx<'_, R>, id, tv: TagValue| {
            let tv = match reseated && !tv.tag().is_bottom() {
                true => TagValue::tagged(tv.value_cloned(), tv.tag().moved_if(true)),
                false => tv,
            };
            if tv.tag().triggers() || anew {
                ctx.deliver(id, tv, Notify::Walk)
            } else {
                ctx.stand(id, tv)
            }
        };
        if let Some(slot) = self.slots.first() {
            pass_acc(ctx, slot.acc_id, init.clone());
        }
        if self.slots.is_empty() {
            // a resize or a return is a new result, fired as the source fired
            let tag = tag.moved_if(resized || back);
            return match init.tag() {
                t if t.is_bottom() => self.resident.set_bottom(tag.join(t).triggers()),
                t => {
                    self.resident.set(TagValue::tagged(init.value_cloned(), tag.join(t)))
                }
            };
        }
        // Only slot productions seed the firing decision: a source or
        // init delivery reaches the result only through a slot that
        // consumes it, past a resize or a return. A triggering taint still
        // counts, for the bottom arm.
        let mut prod: Option<Tag> = None;
        if resized || back {
            prod = merge_tag(prod, tag.moved_if(true));
        }
        let slots = &mut self.slots;
        let prod = woken_slots(
            ctx,
            old_len,
            born.as_ref().map(|born| &born[..]),
            paused,
            |ctx, views| {
                for i in 0..slots.len() {
                    if ctx.interrupted() {
                        return None;
                    }
                    // A fresh slot is entered with its acc seeded by the chain's
                    // state as it stands.
                    if views.fresh(i) {
                        // CR claude for claude: [bug/medium] A fresh slot's accumulator is
                        // seeded as a fire whatever feeds it, and deliver_acc_to_new_slot
                        // does the same in a kernel, so a fold fires in a cycle where
                        // nothing fired for it: at its arm's wake when its source grew
                        // during the sleep, and at any entry of a body after the birth (a
                        // guard's flip over a standing scrutinee). There `x <-
                        // array::fold(..)` writes and a count over the fold ticks, while a
                        // map or array::len over the same source is quiet. CLAUDE.md says a
                        // wake fires nothing and nothing fires in a body but its binds;
                        // bind_driven_bodies.md says an accumulator fires when what feeds
                        // it fires. Seed the slot with the tag of the init or of the slot
                        // before it, in both engines, fix kernel_instance_state.md's "takes
                        // its accumulator as delivered", and pin a fold at an outer wake
                        // and at a guard-flip entry. probe:
                        // design/review-2026-11-16/repro/x-engine-firing-fold-fires-at-entry.gx
                        // (x-engine-firing-03)
                        let seed = match i {
                            0 if init.tag().is_bottom() => {
                                TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM)
                            }
                            // CR claude for claude: [bug/high] A fresh slot's acc is
                            // delivered as a fire whatever its init did, so a fold whose
                            // callback reads `acc` fires when its slots are first built in
                            // a body entered after a birth (a select arm, a callee
                            // activated with a standing argument).
                            // design/bind_driven_bodies.md says an accumulator fires only
                            // when the init or the slot before it fires. `select m { 0 =>
                            // 100, _ => count(array::fold([1, 2, 3], 5, |acc, e| acc)) }`
                            // counts 1 at the arm's first entry. `s <- array::fold(..)`
                            // there writes, although the check warns that write acts only
                            // in the program's first cycle; `|acc, e| e` and `array::map`
                            // stay quiet. The kernel does the same in
                            // `deliver_acc_to_new_slot` (fusion/emit/scaffold.rs), so both
                            // engines agree on the wrong answer. Fix: seed a fresh slot's
                            // acc with the tag of what feeds it (the init's tag for slot 0,
                            // the previous slot's production for the rest), keep the
                            // carried STALE in `deliver_acc_to_new_slot`, and pin both an
                            // arm and a callee. probe:
                            // design/review-2026-11-16/repro/tests-select-a-fold-acc-fires-at-entry.gx
                            // (tests-select-a-01)
                            0 => TagValue::fired(init.value_cloned()),
                            _ => match &slots[i - 1].state {
                                SlotState::Bottom => {
                                    TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM)
                                }
                                SlotState::Value(v) => TagValue::fired(v.clone()),
                            },
                        };
                        ctx.deliver(slots[i].acc_id, seed, Notify::Walk);
                    }
                    let slot = &mut slots[i];
                    let tv = views.run(ctx, i, |ctx| slot.call.update(ctx).clone());
                    prod = merge_tag(prod, tv.tag());
                    slot.state.set(&tv);
                    // The production, a bottom included, travels the acc chain.
                    if let Some(next) = slots.get(i + 1) {
                        pass_acc(ctx, next.acc_id, tv);
                    }
                }
                Some(prod)
            },
        );
        let Some(prod) = prod else { return self.resident.ride() };
        // An interior slot's poison bottoms the fold only if a downstream
        // callback consumes it; only the last slot's state is the result.
        let prod = prod.unwrap_or(Tag::STALE);
        match self.slots.last().map(|s| &s.state) {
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

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.init.delete(ctx);
        base.prototype.delete(ctx);
        ctx.rt.store_release(&base.prototype_acc);
        for id in base.prototype_elements.iter() {
            ctx.rt.store_release(id);
        }
        for slot in slots.iter_mut() {
            slot.delete(ctx);
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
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
        for slot in self.slots.iter() {
            refs.bound.insert(slot.acc_id);
            refs.bound.extend(slot.element_ids.iter().copied());
            slot.call.refs(refs);
        }
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        // The slot states survive sleep: sleep is pause.
        self.slept.set();
        self.base.source.sleep(ctx);
        self.base.init.sleep(ctx);
        for slot in self.slots.iter_mut() {
            slot.call.sleep(ctx);
        }
    }

    fn view(&self) -> NodeView<'_, R> {
        NodeView::FoldQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.init, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection fold does not emit CLIF"))
    }
}

fn callback<R: Rt>(prototype: &Node<R>) -> Option<&GXLambda<R>> {
    let NodeView::CallSite(site) = prototype.view() else { return None };
    let ApplyView::Lambda(callback) = site.resolved_apply()? else { return None };
    Some(callback)
}

/// Fuse the prototype's instance of a statically resolved callback,
/// whose kernels the slots' instances share.
fn fuse_callback<R: Rt>(
    ctx: &mut CompileCtx<R>,
    prototype: &mut Node<R>,
    callback: &mut Callback,
) -> Result<Option<Node<R>>> {
    let Some(site) = prototype.downcast_mut::<CallNode<R>>().and_then(CallNode::call_mut)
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
    fn build(self, elems: &mut LPooled<Vec<Value>>, check_keys: bool) -> Option<Value> {
        match self {
            Self::Array => Some(Value::Array(ValArray::from_iter_exact(elems.drain(..)))),
            Self::List => Some(list::from_iter(elems.drain(..))),
            Self::CMap => pairs_to_map(elems.iter(), check_keys),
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
