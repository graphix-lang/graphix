use super::{
    WakeBit,
    compiler::compile,
    coretraits::with_value_hooks,
    data::{composite_plumbing, gathered},
    dense_gate,
};
use crate::{
    CFlag, CompileCtx, ExecCtx, Node, NodeView, Scope, TagValue, TypSlice, Update,
    cost::ForkSite,
    defetyp, err, errf,
    expr::{Expr, ExprId},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, emit_map_new_node, emit_map_ref_node},
    },
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    typ::{Bound, NakedPrefix, Type, bounds},
    wrap,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use immutable_chunkmap::map::Map as CMap;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;
use triomphe::Arc;

defetyp!(ERR, ERR_TAG, "MapKeyError", "Error<`{}(string)>");

#[derive(Debug)]
pub struct Map {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    /// Each entry's key then its value, in written order: the order
    /// they update in.
    pub n: Box<[Node]>,
    resident: TagValue,
    check_keys: bool,
    pub(crate) fork: ForkSite,
}

impl Map {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        n: Box<[Node]>,
        fork: ForkSite,
        check_keys: bool,
    ) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            spec,
            typ,
            n,
            resident: TagValue::phantom(),
            fork,
            check_keys,
        })
    }

    /// Each entry's key and value, in written order.
    pub(crate) fn entries(&self) -> impl Iterator<Item = (&Node, &Node)> {
        self.n.chunks_exact(2).map(|kv| (&kv[0], &kv[1]))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = crate::image::count_decode(buf)?;
        let total = n.checked_mul(2).ok_or(PackError::BufferShort)?;
        let mut entries = Vec::with_capacity(crate::image::prealloc(total));
        for _ in 0..total {
            entries.push(decode_node(ctx, buf)?);
        }
        let entries = entries.into_boxed_slice();
        Ok(Self::with(
            spec,
            typ,
            entries,
            ForkSite::image_decode(buf)?,
            bool::decode(buf)?,
        ))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &Arc<[(Expr, Expr)]>,
    ) -> Result<Node> {
        let n = args
            .iter()
            .flat_map(|(k, v)| [k, v])
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<_>>()?;
        let typ = Type::map(Type::empty_tvar(), Type::empty_tvar());
        Ok(Self::with(spec, typ, n, ForkSite::default(), true))
    }
}

/// Build a `Value::Map` from `(key, value)` pairs, checking key orderability
/// when `check_keys` is set. Caller runs under `coretraits::with_value_hooks`.
pub(crate) fn build_map(
    entries: impl IntoIterator<Item = (Value, Value)>,
    check_keys: bool,
    spec: Option<&Expr>,
) -> Option<Value> {
    let mut m = CMap::new();
    for (k, v) in entries {
        if check_keys && !super::coretraits::ordered_at(&k, spec) {
            return None;
        }
        m.insert_cow(k, v);
    }
    Some(Value::Map(m))
}

impl Update for Map {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Map, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_varint(self.n.len() as u64 / 2, buf);
        for (k, v) in self.entries() {
            k.image_encode(buf)?;
            v.image_encode(buf)?;
        }
        self.fork.image_encode(buf)?;
        self.check_keys.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let (mut vals, tag) = gathered!(self, ctx, Value::Map(CMap::new()));
        let spec = &self.spec;
        let entries = std::iter::from_fn(|| Some((vals.next()?, vals.next()?)));
        let m = with_value_hooks(ctx, || build_map(entries, self.check_keys, Some(spec)));
        match m {
            Some(m) => self.resident.set(TagValue::tagged(m, tag)),
            None => self.resident.set_bottom_as(tag),
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        for n in &mut self.n {
            wrap!(n, n.typecheck1(ctx))?;
        }
        let check_keys = self.entries().any(|(k, _)| k.typ().orders_refs(&ctx.env));
        self.check_keys = check_keys;
        Ok(())
    }

    composite_plumbing!(Map);

    super::typed_by_row!();

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_map_new_node(cx, &self.n, &self.typ)
    }
}

impl Map {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        if !check {
            return Ok(());
        }
        // the keys flow into one cell and the values into another,
        // each of which may join what it takes
        let Type::Map(m) = &self.typ else { bail!("BUG: a map literal's type") };
        // a key has an order
        if let Type::TVar(key) = &m.key {
            super::solving(|s| s.declare(key, Type::Bound(Bound::Ordered)))
        }
        if self.n.is_empty()
            && let Type::TVar(val) = &m.value
        {
            bounds::with(|s| s.track(val));
        }
        for (k, v) in self.entries() {
            wrap!(k, m.key.check_contains(&ctx.env, k.typ()))?;
            wrap!(v, m.value.check_contains(&ctx.env, v.typ()))?
        }
        Ok(())
    }
}

#[derive(Debug)]
pub struct MapRef {
    slept: WakeBit,
    pub source: Node,
    pub key: Node,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub vtyp: Type,
    resident: TagValue,
    check_key: bool,
}

/// Look up `key` in a `Value::Map`, returning the value or the
/// `map key not found` error. Shared by the node-walk and the JIT so
/// both agree bit-for-bit. `src` must be a `Value::Map`.
pub(crate) fn map_get(src: &Value, key: &Value, check_key: bool) -> Option<Value> {
    map_get_at(src, key, check_key, None)
}

fn map_get_at(
    src: &Value,
    key: &Value,
    check_key: bool,
    spec: Option<&Expr>,
) -> Option<Value> {
    if check_key && !super::coretraits::ordered_at(key, spec) {
        return None;
    }
    Some(match src {
        Value::Map(map) => match map.get(key) {
            Some(value) => value.clone(),
            // the printer a message uses: an abstract key by its Display
            None => errf!(ERR_TAG, "map key {} not found", NakedPrefix(key)),
        },
        _ => err!(ERR_TAG, "COMPILER BUG! expected a map"),
    })
}

impl MapRef {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        vtyp: Type,
        source: Node,
        key: Node,
        check_key: bool,
    ) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            source,
            key,
            spec,
            typ,
            vtyp,
            resident: TagValue::phantom(),
            check_key,
        })
    }

    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.source, child(&mut self.source, ctx))?;
        wrap!(self.key, child(&mut self.key, ctx))?;
        // an instance's type is its row
        if !check {
            self.vtyp = match &self.typ {
                Type::Set(ms) if !ms.is_empty() => ms[0].clone(),
                _ => Type::Bottom,
            };
            return Ok(());
        }
        let mt = Type::map(Type::empty_tvar(), self.vtyp.clone());
        wrap!(self, mt.check_contains(&ctx.env, self.source.typ()))?;
        wrap!(
            self.key,
            bounds::lookup_key_compared(&ctx.env, self.source.typ(), self.key.typ())
        )
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let source = decode_node(ctx, buf)?;
        let key = decode_node(ctx, buf)?;
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let vtyp = Type::decode(buf)?;
        Ok(Self::with(spec, typ, vtyp, source, key, bool::decode(buf)?))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        source: &Expr,
        key: &Expr,
    ) -> Result<Node> {
        let source = compile(ctx, flags, source.clone(), scope, top_id)?;
        let key = compile(ctx, flags, key.clone(), scope, top_id)?;
        let vtyp = match &source.typ() {
            Type::Map(m) => m.value.clone(),
            _ => Type::empty_tvar(),
        };
        let typ = Type::Set(TypSlice::from_iter([vtyp.clone(), ERR.clone()]));
        Ok(Self::with(spec, typ, vtyp, source, key, true))
    }
}

impl Update for MapRef {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.source);
        f(&self.key)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.source);
        f(&mut self.key)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::MapRef, buf);
        self.source.image_encode(buf)?;
        self.key.image_encode(buf)?;
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.vtyp.encode(buf)?;
        self.check_key.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let s = self.source.update(ctx);
        let k = self.key.update(ctx);
        let tag = s.tag().join(k.tag());
        dense_gate!(self, tag, tag.is_bottom());
        let spec = &self.spec;
        let v = with_value_hooks(ctx, || {
            s.with_value(|s| {
                k.with_value(|k| map_get_at(s, k, self.check_key, Some(spec)))
            })
        });
        match v {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.set_bottom_as(tag),
        }
    }

    super::typed_by_row!();

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.source, self.source.typecheck1(ctx))?;
        wrap!(self.key, self.key.typecheck1(ctx))?;
        self.check_key = self.key.typ().orders_refs(&ctx.env);
        Ok(())
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        self.vtyp.zonk(memo);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.source.sleep(ctx);
        self.key.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.source, &mut self.key], ctx)
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::MapRef(self)
    }

    fn standing(&self) -> Option<&TagValue> {
        Some(&self.resident)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_map_ref_node(cx, &self.source, &self.key)
    }
}
