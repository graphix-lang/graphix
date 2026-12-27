use super::{WakeBit, compiler::compile, dense_gate, one_bound, read_bound, solving};
use crate::cost::ForkSite;
use crate::{
    CFlag, CompileCtx, ExecCtx, Node, NodeView, Scope, TagValue, TypSlice, Update,
    abstract_value, bailat, deref_typ,
    expr::{At, Expr, ExprId, ExprKind, ModPath, WrittenAt},
    fusion::{
        self,
        emit::{
            BodyCx, CompiledExpr, FieldOf, emit_abstract_ref_node, emit_construct_node,
            emit_field_ref_node, emit_seq_new_node, emit_struct_new_node,
            emit_struct_with_node, emit_variant_new_node,
        },
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    rep,
    typ::{AbstractId, Type, bounds::Use},
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::iter;
use triomphe::Arc;

/// The `Update` methods Struct, Tuple and Variant share: children `n`
/// gathered into one value, a resident, a wake bit.
macro_rules! composite_plumbing {
    ($name:ident) => {
        fn spec(&self) -> &Expr {
            &self.spec
        }

        fn typ(&self) -> &Type {
            &self.typ
        }

        fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
            self.typ.zonk(memo);
        }

        fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
            self.n.iter().for_each(f)
        }

        fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
            self.n.iter_mut().for_each(f)
        }

        fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
            self.slept.set();
            self.n.iter_mut().for_each(|n| n.sleep(ctx))
        }

        fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
            fusion::fuse_parts(self.n.iter_mut(), ctx)
        }

        fn view(&self) -> NodeView<'_> {
            NodeView::$name(self)
        }
    };
}

/// A composite's children gathered and gated: returns from the caller
/// with `$empty` for a childless one, a bottom, or a ride; otherwise
/// the children's values and the tag of the result.
macro_rules! gathered {
    ($self:ident, $ctx:ident, $empty:expr) => {{
        if $self.n.is_empty() {
            return $crate::node::produce_constant(
                $ctx.event,
                &mut $self.resident,
                || $empty,
            );
        }
        let (tag, prods) = $crate::node::gather($ctx, &mut $self.n, &mut $self.fork);
        dense_gate!($self, tag, tag.is_bottom());
        (prods.into_iter().map(|tv| tv.value_cloned()), tag)
    }};
}
pub(super) use {composite_plumbing, gathered};

#[derive(Debug)]
pub struct Struct {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    /// Field names in written order, aligned with [`Self::n`].
    pub names: Box<[ArcStr]>,
    /// Field expressions in written order, so effects, raises and writes run
    /// in written order.
    pub n: Box<[Node]>,
    /// Written indices in canonical sorted-name order: `sorted[s]` is the
    /// index into `names` and `n` for sorted field slot `s`.
    pub sorted: Box<[usize]>,
    resident: TagValue,
    pub(crate) fork: ForkSite,
}

impl Struct {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        names: Box<[ArcStr]>,
        n: Box<[Node]>,
        fork: ForkSite,
    ) -> Node {
        let mut sorted: Box<[usize]> = (0..names.len()).collect();
        sorted.sort_unstable_by(|&a, &b| names[a].cmp(&names[b]));
        Node::new(Self {
            spec,
            typ,
            names,
            n,
            sorted,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            fork,
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &[(ArcStr, Expr)],
    ) -> Result<Node> {
        let names: Box<[ArcStr]> = args.iter().map(|(n, _)| ctx.tag(n)).collect();
        let n = args
            .iter()
            .map(|(_, e)| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        let mut sorted: SmallVec<[usize; 8]> = (0..names.len()).collect();
        sorted.sort_unstable_by(|&a, &b| names[a].cmp(&names[b]));
        let typs = sorted
            .iter()
            .map(|&i| (names[i].clone(), n[i].typ().clone(), WrittenAt::NOWHERE));
        let typ = Type::Struct(TypSlice::from_iter(typs));
        Ok(Self::with(spec, typ, names, n, Default::default()))
    }
}

impl Struct {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let names: Box<[ArcStr]> =
            Vec::<ArcStr>::decode(buf)?.iter().map(|n| ctx.tag(n)).collect();
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, names, n, ForkSite::image_decode(buf)?))
    }
}

impl Update for Struct {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Struct, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        image::slice_encode(&self.names, buf)?;
        encode_nodes(&self.n, buf)?;
        self.fork.image_encode(buf)
    }

    composite_plumbing!(Struct);

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let fields = self.n.len();
        let (tag, prods) = super::gather(ctx, &mut self.n, &mut self.fork);
        let woke = self.slept.take();
        dense_gate!(self.resident, tag, tag.is_bottom(), woke);
        // a field that did not fire holds what its pair in the resident
        // holds, unless a wake recomputed it
        let held = match self.resident.is_bottom() || woke {
            true => None,
            false => self.resident.with_value(|v| {
                rep::struct_fields(v)
                    .is_some_and(|f| f.len() == fields)
                    .then(|| v.clone())
            }),
        };
        let held = held.as_ref().and_then(rep::struct_fields);
        let iter = self.sorted.iter().enumerate().map(|(s, &w)| {
            let tv = &prods[w];
            match held {
                Some(held) if !(tv.tag().triggers() || tv.tag().moved()) => {
                    held[s].clone()
                }
                _ => rep::make_field(self.names[w].clone(), tv.value_cloned()),
            }
        });
        let v = rep::structure_of_fields(iter);
        self.resident.set(TagValue::tagged(v, tag))
    }

    super::typed_by_row!();

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_struct_new_node(cx, &self.names, &self.n, &self.sorted)
    }
}

#[derive(Debug)]
pub struct Replace {
    /// The field's position in the struct's sorted layout, resolved by
    /// typecheck0.
    pub(crate) index: Option<usize>,
    pub name: ArcStr,
    pub n: Node,
}

impl Replace {
    fn with(index: Option<usize>, name: ArcStr, n: Node) -> Self {
        Self { index, name, n }
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.index.encode(buf)?;
        self.name.encode(buf)?;
        self.n.image_encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let index = Option::<usize>::decode(buf)?;
        let name = ArcStr::decode(buf)?;
        let n = decode_node(ctx, buf)?;
        Ok(Self::with(index, name, n))
    }
}

#[derive(Debug)]
pub struct StructWith {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub source: Node,
    pub replace: Box<[Replace]>,
    resident: TagValue,
}

impl StructWith {
    fn with(spec: Arc<Expr>, typ: Type, source: Node, replace: Box<[Replace]>) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            spec,
            typ,
            source,
            replace,
            resident: TagValue::phantom(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let source = decode_node(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut replace = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            replace.push(Replace::image_decode(ctx, buf)?);
        }
        Ok(Self::with(spec, typ, source, replace.into_boxed_slice()))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        source: &Expr,
        replace: &[(ArcStr, Expr)],
    ) -> Result<Node> {
        let source = compile(ctx, flags, source.clone(), scope, top_id)?;
        let replace = replace
            .iter()
            .map(|(name, e)| {
                let n = compile(ctx, flags, e.clone(), scope, top_id)?;
                Ok(Replace::with(None, name.clone(), n))
            })
            .collect::<Result<Box<[_]>>>()?;
        Ok(Self::with(spec, Type::empty_tvar(), source, replace))
    }
}

impl Update for StructWith {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.source);
        self.replace.iter().for_each(|r| f(&r.n))
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.source);
        self.replace.iter_mut().for_each(|r| f(&mut r.n))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.source, self.source.typecheck1(ctx))?;
        for rep in self.replace.iter_mut() {
            wrap!(rep.n, rep.n.typecheck1(ctx))?
        }
        // the check decides the struct after the update is checked: each
        // field's place is known only now
        let source = self.source.typ().resolve_tvars();
        for rep in self.replace.iter_mut().filter(|r| r.index.is_none()) {
            rep.index = wrap!(rep.n, field_place(ctx, &source, &rep.name))?
        }
        Ok(())
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::StructWith, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.source.image_encode(buf)?;
        encode_varint(self.replace.len() as u64, buf);
        for r in self.replace.iter() {
            r.image_encode(buf)?;
        }
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let src = self.source.update(ctx);
        let index: SmallVec<[Option<usize>; 8]> = src.with_value(|v| {
            let fields = rep::struct_fields(v);
            self.replace
                .iter()
                .map(|r| {
                    r.index.or_else(|| rep::field_named(fields?, &r.name).map(|(i, _)| i))
                })
                .collect()
        });
        let vals: SmallVec<[&TagValue; 8]> =
            self.replace.iter_mut().map(|r| r.n.update(ctx)).collect();
        let tag = vals.iter().fold(src.tag(), |t, v| t.join(v.tag()));
        // an unshaped (non-struct-rep) source is bottom
        let shaped = src.with_value(|v| rep::struct_fields(v).is_some());
        dense_gate!(self, tag, tag.is_bottom() || !shaped);
        let v = src.with_value(|src| {
            let src = rep::struct_fields(src).expect("gated on the shape");
            let mut fields: LPooled<Vec<Value>> = src.iter().cloned().collect();
            for (i, v) in index.iter().zip(vals.iter()) {
                if let Some(i) = *i
                    && let Some((name, _)) = rep::field_at(src, i)
                {
                    fields[i] = rep::make_field(name.clone(), v.value_cloned());
                }
            }
            rep::structure_of_fields(fields.drain(..))
        });
        self.resident.set(TagValue::tagged(v, tag))
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.source.sleep(ctx);
        self.replace.iter_mut().for_each(|r| r.n.sleep(ctx))
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(
            iter::once(&mut self.source).chain(self.replace.iter_mut().map(|r| &mut r.n)),
            ctx,
        )
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::StructWith(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_struct_with_node(cx, &self.source, &self.replace)
    }
}

#[derive(Debug)]
pub struct StructRef {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub source: Node,
    pub sorted_field_idx: Option<usize>,
    pub field_name: ArcStr,
    resident: TagValue,
}

impl StructRef {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        source: Node,
        sorted_field_idx: Option<usize>,
        field_name: ArcStr,
    ) -> Node {
        Node::new(Self {
            spec,
            typ,
            source,
            sorted_field_idx,
            field_name,
            resident: TagValue::phantom(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let source = decode_node(ctx, buf)?;
        let sorted_field_idx = Option::<usize>::decode(buf)?;
        let field_name = ArcStr::decode(buf)?;
        Ok(Self::with(spec, typ, source, sorted_field_idx, field_name))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        source: &Expr,
        field_name: &ArcStr,
    ) -> Result<Node> {
        let source = compile(ctx, flags, source.clone(), scope, top_id)?;
        let field_name = field_name.clone();
        Ok(Self::with(spec, Type::empty_tvar(), source, None, field_name))
    }
}

impl Update for StructRef {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.source)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.source)
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.source, self.source.typecheck1(ctx))?;
        // the check decides the struct after the read is checked: the
        // field's place is known only now
        if self.sorted_field_idx.is_none() {
            let source = self.source.typ().resolve_tvars();
            self.sorted_field_idx =
                wrap!(self, field_place(ctx, &source, &self.field_name))?
        }
        Ok(())
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::StructRef, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.source.image_encode(buf)?;
        self.sorted_field_idx.encode(buf)?;
        self.field_name.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.source.update(ctx);
        let tag = tv.tag();
        if tag.is_bottom() {
            return self.resident.set(TagValue::tagged(Value::Null, tag));
        }
        let res = tv.with_value(|v| {
            let fields = rep::struct_fields(v)?;
            match self.sorted_field_idx {
                Some(i) => rep::field_at(fields, i).map(|(_, v)| v.clone()),
                None => {
                    rep::field_named(fields, &self.field_name).map(|(_, v)| v.clone())
                }
            }
        });
        match res {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.ride(),
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.source], ctx)
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::StructRef(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        let sorted_idx = self
            .sorted_field_idx
            .ok_or_else(|| anyhow!("emit_clif: struct field index unresolved"))?;
        emit_field_ref_node(cx, &self.source, sorted_idx, &self.typ, FieldOf::Struct)
    }
}

#[derive(Debug)]
pub struct Tuple {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Box<[Node]>,
    resident: TagValue,
    pub(crate) fork: ForkSite,
}

impl Tuple {
    fn with(spec: Arc<Expr>, typ: Type, n: Box<[Node]>, fork: ForkSite) -> Node {
        Node::new(Self {
            spec,
            typ,
            n,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            fork,
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &[Expr],
    ) -> Result<Node> {
        let n = args
            .iter()
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        let typ = Type::Tuple(TypSlice::from_iter(n.iter().map(|n| n.typ().clone())));
        Ok(Self::with(spec, typ, n, Default::default()))
    }
}

impl Tuple {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, n, ForkSite::image_decode(buf)?))
    }
}

impl Update for Tuple {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Tuple, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_nodes(&self.n, buf)?;
        self.fork.image_encode(buf)
    }
    composite_plumbing!(Tuple);

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let (vals, tag) = gathered!(self, ctx, rep::tuple([]));
        let v = rep::tuple(vals);
        self.resident.set(TagValue::tagged(v, tag))
    }

    super::typed_by_row!();

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_seq_new_node(cx, Some(rep::Kind::Tuple), &self.n)
    }
}

#[derive(Debug)]
pub struct Variant {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub tag: ArcStr,
    pub n: Box<[Node]>,
    resident: TagValue,
    pub(crate) fork: ForkSite,
}

impl Variant {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        tag: ArcStr,
        n: Box<[Node]>,
        fork: ForkSite,
    ) -> Node {
        Node::new(Self {
            spec,
            typ,
            tag,
            n,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            fork,
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        tag: &ArcStr,
        args: &[Expr],
    ) -> Result<Node> {
        let n = args
            .iter()
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        let typs = TypSlice::from_iter(n.iter().map(|n| n.typ().clone()));
        let typ = Type::Variant(tag.clone(), typs, WrittenAt::NOWHERE);
        let tag = ctx.tag(tag);
        Ok(Self::with(spec, typ, tag, n, Default::default()))
    }
}

impl Variant {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let tag = ctx.tag(&ArcStr::decode(buf)?);
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, tag, n, ForkSite::image_decode(buf)?))
    }
}

impl Update for Variant {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Variant, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.tag.encode(buf)?;
        encode_nodes(&self.n, buf)?;
        self.fork.image_encode(buf)
    }
    composite_plumbing!(Variant);

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let (vals, tag) = gathered!(self, ctx, rep::make_variant(self.tag.clone(), []));
        let v = rep::make_variant(self.tag.clone(), vals);
        self.resident.set(TagValue::tagged(v, tag))
    }

    super::typed_by_row!();

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_variant_new_node(cx, &self.tag, &self.n)
    }
}

/// `T(v)`: the constructor of an abstract type — boxes its argument with
/// the type's tag. Compiles only where the definition is visible.
#[derive(Debug)]
pub struct Construct {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub id: AbstractId,
    pub name: ArcStr,
    /// The representation at this instance's parameters — what `arg`
    /// must be contained by.
    pub rep: Type,
    pub arg: Node,
    /// `typ`'s parameters as the checker left them, taken at the first
    /// construction along with the shared key cell every value minted here
    /// shares.
    params: Option<Box<(TypSlice<Type>, abstract_value::ParamsKey)>>,
    resident: TagValue,
    slept: WakeBit,
}

impl Construct {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        id: AbstractId,
        name: ArcStr,
        rep: Type,
        arg: Node,
    ) -> Node {
        Node::new(Self {
            spec,
            typ,
            id,
            name,
            rep,
            arg,
            params: None,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let id = AbstractId::decode(buf)?;
        let name = ArcStr::decode(buf)?;
        let rep = Type::decode(buf)?;
        let arg = decode_node(ctx, buf)?;
        Ok(Self::with(spec, typ, id, name, rep, arg))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
        arg: &Expr,
    ) -> Result<Node> {
        let arg = compile(ctx, flags, arg.clone(), scope, top_id)?;
        let td = ctx
            .env
            .lookup_typedef(&scope.lexical, name)
            .at(&spec)?
            .ok_or_else(|| anyhow!("unknown type {name}").at(&spec))?;
        ctx.env.push_typedef_ref(&td, name, &scope.lexical, spec.pos, &spec.ori);
        let Type::Abstract { id, .. } = td.typ() else {
            bailat!(spec, "{name} is not an abstract type, so it has no constructor")
        };
        let id = *id;
        let Some(r) = ctx.env.abstract_rep(id, &scope.lexical) else {
            bailat!(
                spec,
                "the definition of {name} is not visible here, so it cannot be constructed"
            )
        };
        let (typ, rep) = r.instantiate(id);
        let name = r.name.clone();
        Ok(Self::with(spec, typ, id, name, rep, arg))
    }
}

impl Update for Construct {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.arg)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.arg)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Construct, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.id.encode(buf)?;
        self.name.encode(buf)?;
        self.rep.encode(buf)?;
        self.arg.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.arg.update(ctx);
        let tag = tv.tag();
        dense_gate!(self, tag, tag.is_bottom());
        let (params, params_key) = &**self.params.get_or_insert_with(|| {
            let params = match &self.typ.frozen(&ctx.env) {
                Type::Abstract { params, .. } => params.clone(),
                _ => TypSlice::from_iter([]),
            };
            let params_key = abstract_value::params_key_for(&params);
            Box::new((params, params_key))
        });
        let v = abstract_value::wrap_with_key(
            self.id,
            self.name.clone(),
            params.clone(),
            params_key.clone(),
            tv.value_cloned(),
        );
        self.resident.set(TagValue::tagged(v, tag))
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        self.rep.zonk(memo);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.arg.sleep(ctx)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.arg], ctx)
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::Construct(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_construct_node(cx, &self.typ, &self.name, &self.arg)
    }
}

/// The field's sorted position, when every member of a union source agrees
/// on it, and its type in each member (one type for any other source):
/// what a write through the field must fit, each of them.
pub(crate) fn struct_field_types(
    ctx: &CompileCtx,
    source: &Type,
    name: &ArcStr,
) -> Result<(Option<usize>, LPooled<Vec<Type>>)> {
    let field = |flds: &[(ArcStr, Type, WrittenAt)]| match flds
        .iter()
        .enumerate()
        .find(|(_, (n, _, _))| n == name)
    {
        Some((i, (_, t, _))) => Ok((i, t.clone())),
        None => bail!("in struct, unknown field {name}"),
    };
    if let Some(members) = union_of(&ctx.env, source, |t| match t {
        Type::Struct(flds) => Some(flds.clone()),
        _ => None,
    })? {
        let mut index = None;
        let mut ts: LPooled<Vec<Type>> = LPooled::take();
        for flds in members.iter() {
            let (i, t) = field(flds)?;
            index = if ts.is_empty() { Some(i) } else { index.filter(|j| *j == i) };
            ts.push(t);
        }
        return Ok((index, ts));
    }
    deref_typ!("struct", ctx, source,
        Some(Type::Bottom) => Ok((None, LPooled::take())),
        Some(Type::Struct(flds)) => field(flds).map(|(i, t)| (Some(i), LPooled::from_iter([t])))
    )
}

/// The sorted place of the field `name` in the struct the check decided
/// `source` to be ([`struct_field_types`]). `None` too where the check
/// decided nothing of it: no value reaches what reads it.
fn field_place(ctx: &CompileCtx, source: &Type, name: &ArcStr) -> Result<Option<usize>> {
    Ok(struct_field_types(ctx, source, name)?.0)
}

/// The members of `t`, a union once expanded, each expanded (an open cell
/// through its one bound, as [`deref_typ!`] reads one; a nested union
/// flattened) and taken apart by `part`, when every one of them is that.
fn union_of<T>(
    env: &crate::env::Env,
    t: &Type,
    part: impl Fn(&Type) -> Option<T>,
) -> Result<Option<LPooled<Vec<T>>>> {
    let expand = |t: &Type| -> Result<Option<Type>> {
        let mut cur = t.clone();
        loop {
            match cur.with_deref(|t| t.cloned()) {
                Some(r @ Type::Ref(_)) => cur = r.lookup_ref(env)?,
                Some(t) => return Ok(Some(t)),
                None => {
                    let mut b = one_bound(&cur);
                    while let Some(rt @ Type::Ref(_)) = &b
                        && !rt.is_trait_ref(env)
                    {
                        b = Some(rt.lookup_ref(env)?);
                    }
                    return Ok(match b {
                        Some(s @ Type::Set(_)) => Some(s),
                        other => read_bound(env, other)?,
                    });
                }
            }
        }
    };
    let set = expand(t)?;
    let Some(Type::Set(ref members)) = set else { return Ok(None) };
    let mut out: LPooled<Vec<T>> = LPooled::take();
    let mut work: LPooled<Vec<Type>> = members.iter().rev().cloned().collect();
    while let Some(m) = work.pop() {
        match expand(&m)? {
            Some(Type::Set(ref inner)) => work.extend(inner.iter().rev().cloned()),
            Some(Type::Bottom) => (),
            Some(m) => match part(&m) {
                Some(p) => out.push(p),
                None => return Ok(None),
            },
            None => return Ok(None),
        }
    }
    Ok(Some(out))
}

#[derive(Debug)]
pub struct TupleRef {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub source: Node,
    pub field: usize,
    scope: ModPath,
    resident: TagValue,
}

impl TupleRef {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        source: Node,
        field: usize,
        scope: ModPath,
    ) -> Node {
        Node::new(Self { spec, typ, source, field, scope, resident: TagValue::phantom() })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let source = decode_node(ctx, buf)?;
        let field = usize::decode(buf)?;
        let scope = ModPath::decode(buf)?;
        Ok(Self::with(spec, typ, source, field, scope))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        source: &Expr,
        field: &usize,
    ) -> Result<Node> {
        let source = compile(ctx, flags, source.clone(), scope, top_id)?;
        let field = *field;
        let typ = Type::empty_tvar();
        let scope = scope.lexical.clone();
        Ok(Self::with(spec, typ, source, field, scope))
    }
}

impl Update for TupleRef {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.source)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.source)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::TupleRef, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.source.image_encode(buf)?;
        self.field.encode(buf)?;
        self.scope.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.source.update(ctx);
        let tag = tv.tag();
        if tag.is_bottom() {
            return self.resident.set(TagValue::tagged(Value::Null, tag));
        }
        let v = tv.value_cloned();
        let res = match &v {
            Value::Array(_) => {
                rep::tuple_elems(&v).and_then(|e| e.get(self.field)).cloned()
            }
            Value::Error(v) => Some((**v).clone()),
            Value::Abstract(_) if self.field == 0 => {
                abstract_value::get(&v).map(|g| g.payload.clone())
            }
            _ => None,
        };
        match res {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.ride(),
        }
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.source], ctx)
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::TupleRef(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        // an abstract's payload and an error's read alike, including a union of them
        fn is_payload_source(t: &Type) -> bool {
            crate::stack::ensure_sufficient(|| {
                t.with_deref(|t| match t {
                    Some(Type::Abstract { .. } | Type::Error(_)) => true,
                    Some(Type::Set(ms)) => {
                        let mut any = false;
                        for m in ms.iter() {
                            if m.with_deref(|t| matches!(t, Some(Type::Bottom))) {
                                continue;
                            }
                            if !is_payload_source(m) {
                                return false;
                            }
                            any = true;
                        }
                        any
                    }
                    _ => false,
                })
            })
        }
        let resolved = crate::fusion::emit::resolve_node_typ(cx.ctx, self.source.typ());
        if is_payload_source(&resolved) {
            emit_abstract_ref_node(cx, &self.source, &self.typ)
        } else {
            emit_field_ref_node(cx, &self.source, self.field, &self.typ, FieldOf::Tuple)
        }
    }
}

fn typecheck_parts<'a>(
    ctx: &mut CompileCtx,
    child: &mut super::Child<'_>,
    check: bool,
    nodes: &mut [Node],
    typs: impl Iterator<Item = &'a Type>,
) -> Result<()> {
    for n in nodes.iter_mut() {
        wrap!(n, child(n, ctx))?
    }
    if !check {
        return Ok(());
    }
    for (t, n) in typs.zip(nodes.iter()) {
        wrap!(n, t.check_contains(&ctx.env, n.typ()))?
    }
    Ok(())
}

impl Struct {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        let Type::Struct(typs) = &self.typ else { unreachable!("Struct::typ") };
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        if !check {
            return Ok(());
        }
        for ((_, t, _), &w) in typs.iter().zip(self.sorted.iter()) {
            let n = &self.n[w];
            wrap!(n, t.check_contains(&ctx.env, n.typ()))?
        }
        Ok(())
    }
}

impl StructWith {
    /// An instance's types are its rows, and typecheck1 finds each
    /// field's place.
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.source, child(&mut self.source, ctx))?;
        for rep in self.replace.iter_mut() {
            wrap!(rep.n, child(&mut rep.n, ctx))?;
        }
        if !check {
            return Ok(());
        }
        let fields = self.replace.iter().map(|r| (r.name.clone(), r.n.typ().clone()));
        let u = Use::With { fields: fields.collect(), out: self.typ.clone() };
        wrap!(self, solving(|s| s.watch(&ctx.env, self.source.typ(), u)))
    }
}

impl StructRef {
    /// The field's index is state: an instance finds it too.
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.source, child(&mut self.source, ctx))?;
        // an instance's type is its row, and typecheck1 finds the field's
        // place
        if !check {
            return Ok(());
        }
        // the language server shows the field at the read's type, which the
        // check fills
        if let ExprKind::StructRef { field, .. } = &self.spec.kind
            && ctx.env.ide.is_lsp()
        {
            ctx.env.push_field_ref(crate::ide::FieldRefSite {
                pos: field.pos_or(self.spec.pos),
                ori: self.spec.ori.clone(),
                name: field.name.clone(),
                typ: self.typ.clone(),
            });
        }
        let u = Use::Field {
            field: self.field_name.clone(),
            out: self.typ.clone(),
            write: false,
        };
        wrap!(self, solving(|s| s.watch(&ctx.env, self.source.typ(), u)))
    }
}

impl Tuple {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        let Type::Tuple(typs) = &self.typ else { unreachable!("Tuple::typ") };
        typecheck_parts(ctx, child, check, &mut self.n, typs.iter())
    }
}

impl Variant {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        let Type::Variant(_, typs, _) = &self.typ else { unreachable!("Variant::typ") };
        typecheck_parts(ctx, child, check, &mut self.n, typs.iter())
    }
}

impl Construct {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.arg, child(&mut self.arg, ctx))?;
        if !check {
            self.rep = match &self.typ {
                Type::Abstract { id, params } => {
                    ctx.env.abstract_reps.get(id).map_or_else(
                        || self.arg.typ().clone(),
                        |r| r.instantiate_with(params),
                    )
                }
                _ => self.arg.typ().clone(),
            };
            return Ok(());
        }
        let contain = |t: &Type| t.check_contains(&ctx.env, &self.arg.typ());
        wrap!(self.arg, contain(&self.rep))
    }
}

impl TupleRef {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.source, child(&mut self.source, ctx))?;
        if !check {
            return Ok(());
        }
        let (i, out, from) = (self.field, self.typ.clone(), self.scope.clone());
        let u = Use::Index { i, out, write: false, from };
        wrap!(self, solving(|s| s.watch(&ctx.env, self.source.typ(), u)))
    }
}
