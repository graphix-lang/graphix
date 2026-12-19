use super::{
    Child, Held, VarRead, WakeBit, bind, callsite,
    compiler::{self, compile},
    coretraits, dense_gate, gather, generic_target, lambda, place, read_var_by, solving,
    typed_by_row,
    write_mismatch::write_mismatch,
};
use crate::{
    BindId, CAST_ERR, CAST_ERR_TAG, CFlag, CompileCtx, ExecCtx, Node, NodeView,
    PrintFlag, Refs, Scope, Tag, TagValue, TypSlice, Update, bailat,
    cost::ForkSite,
    env, errf,
    explain::{self, Because, Explain, Note},
    expr::{At, Expr, ExprId, ExprKind, ModPath},
    format_with_flags,
    fusion::{
        self,
        emit::{
            BodyCx, CompiledExpr, emit_cast_node, emit_never_node,
            emit_string_interpolate_node,
        },
    },
    ide::ReferenceSite,
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    typ::{
        AmbiguousMember, CastInput, TVal, TVar, Type, TypeMismatch, Unnamed, bounds,
        tvar::{BoundAt, current_level},
    },
    wrap,
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use compact_str::CompactString;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use std::collections::VecDeque;
use triomphe::Arc;

#[derive(Debug)]
pub struct StringInterpolate {
    /// set by `sleep()`, taken by the next update
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub(crate) typs: Box<[Type]>,
    pub args: Box<[Node]>,
    resident: TagValue,
    pub(crate) fork: ForkSite,
}

impl StringInterpolate {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        typs: Box<[Type]>,
        args: Box<[Node]>,
        fork: ForkSite,
    ) -> Node {
        Node::new(Self {
            spec,
            typ,
            typs,
            args,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            fork,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let typs = Vec::<Type>::decode(buf)?.into_boxed_slice();
        let args = decode_nodes(ctx, buf)?.into_boxed_slice();
        let fork = ForkSite::image_decode(buf)?;
        Ok(Self::with(spec, typ, typs, args, fork))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &[Expr],
    ) -> Result<Node> {
        let args: Box<[Node]> = args
            .iter()
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<_>>()?;
        let typs = args.iter().map(|n| n.typ().clone()).collect();
        let typ = Type::Primitive(Typ::String.into());
        Ok(Self::with(spec, typ, typs, args, Default::default()))
    }
}

impl Update for StringInterpolate {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.args.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.args.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::StringInterpolate, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        image::slice_encode(&self.typs, buf)?;
        encode_nodes(&self.args, buf)?;
        self.fork.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        use std::fmt::Write;
        // rendered under the value-hook loan so a core `Display` impl on
        // an abstract part applies (`coretraits::with_value_display_hooks`)
        let (tag, prods) = gather(ctx, &mut self.args, &mut self.fork);
        dense_gate!(self, tag, tag.is_bottom());
        let mut buf: LPooled<String> = LPooled::take();
        coretraits::with_value_display_hooks(ctx, |env| {
            for (typ, tv) in self.typs.iter().zip(prods.iter()) {
                tv.with_value(|v| match v {
                    Value::String(s) => write!(buf, "{s}"),
                    v => write!(buf, "{}", TVal { env, typ, v }),
                })
                .unwrap()
            }
        });
        self.resident.set(TagValue::tagged(Value::String(buf.as_str().into()), tag))
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
        for t in self.typs.iter_mut() {
            t.zonk(memo);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        for n in &mut self.args {
            n.sleep(ctx);
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(self.args.iter_mut(), ctx)
    }

    typed_by_row!(children);

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        for (i, a) in self.args.iter_mut().enumerate() {
            wrap!(a, a.typecheck1(ctx))?;
            // a cell still open at tc0 is bound by now
            self.typs[i] = part_type(a.typ());
        }
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::StringInterpolate(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_string_interpolate_node(cx, &self.args, &self.typs)
    }
}

/// A part's type for the typed printer: dereferenced at the top, `Any`
/// for an open cell.
fn part_type(t: &Type) -> Type {
    t.with_deref(|t| match t {
        None => Type::Any,
        Some(t) => t.clone(),
    })
}

#[derive(Debug)]
pub struct Connect {
    pub(crate) spec: Arc<Expr>,
    pub(crate) node: Node,
    pub(crate) id: BindId,
}

/// Where a connect's target name is written, past a `*`.
fn target_pos(spec: &Expr) -> crate::SourcePosition {
    match &spec.kind {
        ExprKind::Connect { at, .. } => at.get().unwrap_or(spec.pos),
        _ => spec.pos,
    }
}

/// Whether a binding declared in `bind.scope` may be written directly
/// (via `<-` or `&mut`) from `scope`: only within the same module.
pub(crate) fn check_same_module_write(
    bind: &env::Bind,
    scope: &Scope,
    by_ref: bool,
) -> Result<()> {
    let owner = crate::mod_root(&bind.scope);
    let here = crate::mod_root(&scope.lexical);
    if owner == here {
        return Ok(());
    }
    let what = match by_ref {
        true => "take a writable reference (&mut) to",
        false => "write",
    };
    let owner_name = graphix_types::written_scope(owner);
    let owner_desc = match owner_name.as_str() {
        "/" => CompactString::const_new("the root module"),
        path => {
            let mut s = CompactString::const_new("module ");
            for (i, part) in netidx_core::path::Path::parts(path).enumerate() {
                if i > 0 {
                    s.push_str("::");
                }
                s.push_str(part);
            }
            s
        }
    };
    bail!(
        "cannot {what} `{}`: it belongs to {owner_desc}, not this module; \
         export a `&mut` reference or a setter function to allow writes from outside",
        bind.name
    )
}

impl Connect {
    fn with(spec: Arc<Expr>, node: Node, id: BindId) -> Node {
        Node::new(Self { spec, node, id })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let node = decode_node(ctx, buf)?;
        let id = BindId::decode(buf)?;
        Ok(Self::with(spec, node, id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
        value: &Expr,
    ) -> Result<Node> {
        let id =
            match ctx.env.lookup_bind(&scope.lexical, name).map_err(|e| e.at(&spec))? {
                None => bailat!(spec, "{name} is undefined"),
                Some((_, b)) => b.id,
            };
        if ctx.env.ide.is_lsp() {
            ctx.env.push_reference(ReferenceSite {
                pos: target_pos(&spec),
                ori: spec.ori.clone(),
                scope: scope.lexical.clone(),
                name: name.clone(),
                bind_id: id,
            });
        }
        if let Some(bind) = ctx.env.by_id.get(&id) {
            check_same_module_write(bind, scope, false).map_err(|e| e.at(&spec))?;
        }
        // a `<-` target is never a static call target
        ctx.mark_connect_target(id).map_err(|e| e.at(&spec))?;
        let mut node = compile(ctx, flags, value.clone(), scope, top_id)?;
        // a generalized binding names what is written to it
        if ctx.env.poly_binds.contains(&id) {
            bind::name_value(&mut node);
        }
        Ok(Self::with(spec, node, id))
    }
}

impl Update for Connect {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Connect, buf);
        self.spec.encode(buf)?;
        self.node.image_encode(buf)?;
        self.id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // only a fired RHS writes
        let tv = self.node.update(ctx);
        if ctx.control.interrupted() {
            return TagValue::phantom_ref();
        }
        if tv.is_fired() {
            ctx.rt.set_var(self.id, tv.value_cloned())
        }
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.node], ctx)
    }

    // The target's type is its binding's row: the write was judged in
    // the check.
    typed_by_row!(source);

    fn view(&self) -> NodeView<'_> {
        NodeView::Connect(self)
    }

    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<CompiledExpr> {
        Err(anyhow!("emit_clif: connect is an effect — node-walks"))
    }
}

/// Where a write through a reference lands: a bound variable, or a
/// place inside one (`design/place_references.md`).
#[derive(Debug, Clone, PartialEq)]
pub enum WriteTarget {
    Bind(BindId),
    Place(BindId, place::Path),
}

#[derive(Debug)]
pub struct ConnectDeref {
    pub(crate) spec: Arc<Expr>,
    pub(crate) rhs: Node,
    pub(crate) src_id: BindId,
    /// The reference's cell; where it writes is resolved at each write,
    /// so a moving place writes where its key names then.
    pub(crate) cell: Option<BindId>,
    pub(crate) top_id: ExprId,
    /// Whether the reference has resolved to a real cell since birth.
    arrived: bool,
    /// The value the RHS wrote before the reference arrived: its first
    /// target lands it. A reference that goes bottom after having arrived
    /// drops the write, as does sleeping before arrival.
    pending: Option<Value>,
    slept: WakeBit,
}

impl ConnectDeref {
    fn with(spec: Arc<Expr>, rhs: Node, src_id: BindId, top_id: ExprId) -> Node {
        Node::new(Self {
            spec,
            rhs,
            src_id,
            cell: None,
            top_id,
            arrived: false,
            pending: None,
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let rhs = decode_node(ctx, buf)?;
        let src_id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(src_id, reader);
        Ok(Self::with(spec, rhs, src_id, top_id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
        value: &Expr,
    ) -> Result<Node> {
        let src_id =
            match ctx.env.lookup_bind(&scope.lexical, name).map_err(|e| e.at(&spec))? {
                None => bailat!(spec, "{name} is undefined"),
                Some((_, b)) => b.id,
            };
        if ctx.env.ide.is_lsp() {
            ctx.env.push_reference(ReferenceSite {
                pos: target_pos(&spec),
                ori: spec.ori.clone(),
                scope: scope.lexical.clone(),
                name: name.clone(),
                bind_id: src_id,
            });
        }
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(src_id, reader);
        let rhs = compile(ctx, flags, value.clone(), scope, top_id)?;
        Ok(Self::with(spec, rhs, src_id, top_id))
    }

    /// The cell a delivered reference value names; where a write lands
    /// is resolved from it at the write (`ExecCtx::write_target`).
    fn cell(tv: &TagValue) -> Option<BindId> {
        if tv.tag().is_bottom() {
            return None;
        }
        tv.with_value(bind::ref_cell)
    }
}

impl Update for ConnectDeref {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.rhs)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.rhs)
    }

    /// `target` is resolved at update: a resolved one is runtime state.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.cell.is_some() || self.arrived || self.pending.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::ConnectDeref, buf);
        self.spec.encode(buf)?;
        self.rhs.image_encode(buf)?;
        self.src_id.encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // a fired RHS writes; a write before the reference first arrives
        // lands when the reference fires its first target; a reference that
        // goes bottom after arrival drops writes, and sleep drops pending
        let woke = self.slept.take();
        if woke && ctx.event.born() {
            self.cell = None;
            self.arrived = false;
            self.pending = None;
        }
        let written = {
            let tv = self.rhs.update(ctx);
            if ctx.control.interrupted() {
                return TagValue::phantom_ref();
            }
            let t = tv.tag();
            (t.is_fired() && !t.is_bottom()).then(|| tv.value_cloned())
        };
        let mut r_fired = false;
        match read_var_by(ctx, &self.src_id, self.top_id, None) {
            Some(VarRead::Delivered(tv) | VarRead::Late(tv)) => {
                r_fired = tv.tag().triggers();
                self.cell = Self::cell(tv);
            }
            Some(VarRead::Standing((tv, _))) if self.cell.is_none() || woke => {
                self.cell = Self::cell(tv);
            }
            None if woke => {
                self.cell = None;
            }
            Some(VarRead::Standing(_)) | None => (),
        }
        if self.cell.is_some() {
            self.arrived = true;
        }
        let addressless = self.arrived && self.cell.is_none();
        let rhs_fired = written.is_some();
        if addressless {
            self.pending = None;
        } else if rhs_fired {
            self.pending = written;
        }
        if let Some(cell) = self.cell
            && (rhs_fired || r_fired)
            && let Some(v) = self.pending.take()
        {
            match ctx.write_target(cell) {
                Some(WriteTarget::Bind(id)) => ctx.rt.set_var(id, v),
                Some(WriteTarget::Place(root, path)) => {
                    ctx.rt.patch_var(root, path, v, Some(self.spec.clone()))
                }
                None => (),
            }
        }
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn refs(&self, refs: &mut Refs) {
        refs.read(self.src_id);
        self.rhs.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let reader = ctx.late_reader(self.top_id);
        ctx.unref_reader(self.src_id, reader);
        self.rhs.delete(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.pending = None;
        self.rhs.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.rhs], ctx)
    }

    // The target's type is its binding's row: the write was judged in
    // the check.
    typed_by_row!(source);

    fn view(&self) -> NodeView<'_> {
        NodeView::ConnectDeref(self)
    }
}

#[derive(Debug)]
pub struct TypeCast {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub target: Type,
    pub n: Node,
    /// The source can hold a reference: every value casts to the cast
    /// error. Known only once the source's type is, so the check refuses
    /// what it can see and an instance of a generic body fails here.
    src_ref: bool,
    pub(crate) check_keys: bool,
    resident: TagValue,
}

impl TypeCast {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        target: Type,
        n: Node,
        src_ref: bool,
        check_keys: bool,
    ) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            spec,
            typ,
            target,
            n,
            src_ref,
            check_keys,
            resident: TagValue::phantom(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let target = Type::decode(buf)?;
        let n = decode_node(ctx, buf)?;
        let src_ref = n.typ().holds_ref(&ctx.env);
        let check_keys = target.holds_abstract(&ctx.env);
        Ok(Self::with(spec, typ, target, n, src_ref, check_keys))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        expr: &Expr,
        typ: &Type,
    ) -> Result<Node> {
        let n = compile(ctx, flags, expr.clone(), scope, top_id)?;
        let target = typ.scope_refs(&scope.lexical);
        crate::warn_later_block_names(ctx, flags, &target)?;
        target.refuse_quantified_fns(&ctx.env).at(&spec)?;
        if let Some(name) = target.trait_as_type(&ctx.env) {
            bailat!(
                spec,
                "trait {name} used as a type: a trait is a bound — write it as a \
                 parameter's type (`fn(x: {name})`) or a quantifier's (`fn<'a: {name}>`)"
            )
        }
        target.check_cast(&ctx.env).at(&spec)?;
        let typ = Type::union(&ctx.env, &[&target, &CAST_ERR])?;
        Ok(Self::with(spec, typ, target, n, false, true))
    }
}

impl Update for TypeCast {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::TypeCast, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.target.encode(buf)?;
        self.n.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.n.update(ctx);
        let tag = tv.tag();
        dense_gate!(self, tag, tag.is_bottom());
        let v = tv.value_cloned();
        let v = if self.src_ref {
            errf!(CAST_ERR_TAG, "can't cast a reference")
        } else {
            let (target, src) = (&self.target, self.n.typ());
            let v = coretraits::with_display_hooks(ctx, |env| {
                target
                    .cast_with(
                        env,
                        Some(src),
                        v,
                        CastInput::Data,
                        self.check_keys,
                        Unnamed::Refused,
                    )
                    .unwrap_or_else(|e| e)
            });
            if ctx.control.interrupted() {
                return self.resident.ride();
            }
            v
        };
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
        self.target.zonk(memo);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.n.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.n], ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        crate::defer_written_names(ctx, &self.target, &self.spec)?;
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx))?;
        if self.n.typ().holds_ref(&ctx.env) {
            bailat!(self.spec, "can't cast a reference")
        }
        if self.target.holds_uncastable(&ctx.env) {
            bailat!(
                self.spec,
                "can't cast to {}: it holds an abstract type with no Cast implementation",
                self.target
            )
        }
        self.target.check_cast_from(&ctx.env, self.n.typ()).at(&self.spec)?;
        Ok(())
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0_instance(ctx, types))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.n, self.n.typecheck1(ctx))?;
        self.src_ref = self.n.typ().holds_ref(&ctx.env);
        self.check_keys = self.target.holds_abstract(&ctx.env);
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::TypeCast(self)
    }

    fn standing(&self) -> Option<&TagValue> {
        Some(&self.resident)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.src_ref {
            bail!("a cast of a reference does not emit CLIF")
        }
        emit_cast_node(cx, &self.n, &self.target, self.spec.id)
    }
}

/// `never<T>(args…)`: produces nothing, ever; its arguments stay live
/// and are consumed. Typed `T` where given, bottom otherwise — known at
/// compile time, so a select unions it away and a field or argument
/// carries the declared shape.
#[derive(Debug)]
pub struct Never {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Box<[Node]>,
}

impl Never {
    fn with(spec: Arc<Expr>, typ: Type, n: Box<[Node]>) -> Node {
        Node::new(Self { spec, typ, n })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Option<Arc<Type>>,
        args: &[Expr],
    ) -> Result<Node> {
        let n = args
            .iter()
            .map(|e| compiler::compile_sink(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        let typ = match typ {
            Some(t) => {
                let t = lambda::body_annotation(ctx, t, &scope.lexical);
                crate::warn_later_block_names(ctx, flags, &t)?;
                t.rewrite_trait_args(&ctx.env)?
            }
            None => Type::Bottom,
        };
        Ok(Self::with(spec, typ, n))
    }
}

impl Never {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, n))
    }
}

impl Update for Never {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.n.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.n.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Never, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_nodes(&self.n, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        for n in self.n.iter_mut() {
            n.update(ctx);
        }
        TagValue::phantom_ref()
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
        fusion::fuse_parts(self.n.iter_mut(), ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        crate::defer_written_names(ctx, &self.typ, &self.spec)?;
        // each application of a definition T names holds its parameter
        // bounds, as where a contains expands it
        fn applications(t: &Type, env: &env::Env, r: &mut Result<()>) {
            if r.is_err() {
                return;
            }
            if let Type::Ref(tr) = t
                && tr.resolve_in(env).is_some()
            {
                *r = t.lookup_ref(env).map(|_| ());
            }
            crate::stack::ensure_sufficient(|| {
                t.for_each_child(&mut |c| applications(c, env, r))
            })
        }
        let mut r = Ok(());
        applications(&self.typ, &ctx.env, &mut r);
        wrap!(self, r)?;
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx))
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0_instance(ctx, types))
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Never(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_never_node(cx, &self.n, &self.typ)
    }
}

#[derive(Debug)]
pub struct Any {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Box<[Node]>,
    resident: TagValue,
    /// The child whose production the resident is.
    from: Option<usize>,
    slept: WakeBit,
}

impl Any {
    fn with(spec: Arc<Expr>, typ: Type, n: Box<[Node]>) -> Node {
        Node::new(Self {
            spec,
            typ,
            n,
            resident: TagValue::phantom(),
            from: None,
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, n))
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
        Ok(Self::with(spec, Type::empty_tvar(), n))
    }
}

impl Update for Any {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.n.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.n.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Any, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_nodes(&self.n, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // the first triggering value-bearing production wins; a
        // triggering bottom never beats one (`any(risky?, default)`); at a
        // wake, or when the child the resident came from moves to bottom,
        // the resident stands bottom, moved

        let woke = self.slept.take();
        if woke && ctx.event.born() {
            self.resident = TagValue::phantom();
            self.from = None;
        }
        let mut winner: Option<(usize, TagValue)> = None;
        let mut bottomed = false;
        let mut lost = false;
        for (i, s) in self.n.iter_mut().enumerate() {
            let tv = s.update(ctx);
            let tag = tv.tag();
            if tag.triggers() {
                if tag.is_bottom() {
                    bottomed = true;
                } else if winner.is_none() {
                    winner = Some((i, tv.clone()));
                }
            } else if (woke || tag.moved()) && tag.is_bottom() && self.from == Some(i) {
                lost = true;
            }
        }
        match winner {
            Some((i, tv)) => {
                self.from = Some(i);
                self.resident.set(tv)
            }
            None if bottomed => {
                self.from = None;
                self.resident.set_bottom(true)
            }
            None if lost => {
                self.from = None;
                self.resident.set_bottom_as(Tag::MOVED)
            }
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

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.n.iter_mut().for_each(|n| n.sleep(ctx))
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(self.n.iter_mut(), ctx)
    }

    typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::Any(self)
    }
}

/// How `~` answers a trigger that finds its RHS absent.
#[derive(Debug)]
enum Banking {
    /// `~!`: the trigger produces bottom and banks nothing.
    Strict,
    /// `~`: one answer is owed however many triggers found the RHS
    /// absent, given from the held RHS in the cycle it arrives.
    One { owed: bool },
    /// `BinOp::BankedSample` (the `seqq` request queue): an answer per
    /// trigger, paired with its captured RHS.
    Each(Payments),
}

/// The private variable a [`Banking::Each`] sample pays through.
#[derive(Debug)]
struct Payments {
    id: BindId,
    /// Paid through `id` and not yet received.
    sent: usize,
    /// The first `sent` entries have been mailed but not received.
    pending: LPooled<VecDeque<Payment>>,
}

#[derive(Debug)]
enum Payment {
    Waiting(Value),
    Ready(Value),
}

impl Payments {
    fn new(id: BindId) -> Self {
        Self { id, sent: 0, pending: LPooled::take() }
    }

    fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        trigger: &TagValue,
        arg: Option<&Value>,
    ) -> Option<TagValue> {
        if trigger.is_fired() {
            self.pending.push_back(Payment::Waiting(trigger.value_cloned()));
        }
        let mut answer = ctx.event.variables.get(&self.id).cloned();
        if answer.is_some() {
            self.sent -= 1;
            self.pending.pop_front().expect("a sent payment is pending");
        }
        for payment in self.pending.iter_mut().skip(self.sent) {
            if let Payment::Waiting(request) = payment {
                let Some(arg) = arg else { break };
                *payment =
                    Payment::Ready(crate::rep::tuple([request.clone(), arg.clone()]));
            }
        }
        if answer.is_none()
            && self.sent == 0
            && matches!(self.pending.front(), Some(Payment::Ready(_)))
            && let Some(Payment::Ready(value)) = self.pending.pop_front()
        {
            answer = Some(TagValue::fired(value));
        }
        for payment in self.pending.iter().skip(self.sent) {
            let Payment::Ready(value) = payment else { break };
            ctx.rt.set_var(self.id, value.clone());
            self.sent += 1;
        }
        answer
    }
}

impl Banking {
    /// A sample's banking: strict (`None`), one answer owed, or each paid
    /// through the variable `pay`, which the sample at `top_id` reads.
    fn new(ctx: &mut CompileCtx, owed: Option<Option<BindId>>, top_id: ExprId) -> Self {
        match owed {
            None => Banking::Strict,
            Some(None) => Banking::One { owed: false },
            Some(Some(pay)) => {
                ctx.record_ref(pay, top_id);
                Banking::Each(Payments::new(pay))
            }
        }
    }
    fn result_type(&self, trigger: &Type, arg: &Type) -> Type {
        match self {
            Self::Each(_) => {
                Type::Tuple(TypSlice::from_iter([trigger.clone(), arg.clone()]))
            }
            Self::Strict | Self::One { .. } => arg.clone(),
        }
    }
}

/// What a banking sample owes the triggers that found its argument absent.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Owed {
    /// One payment however many fired: `~`.
    One,
    /// A payment per trigger: the `seqq` request queue's
    /// (`BinOp::BankedSample`).
    Each,
}

#[derive(Debug)]
pub struct Sample {
    pub(crate) spec: Arc<Expr>,
    banking: Banking,
    pub typ: Type,
    top_id: ExprId,
    pub trigger: Node,
    pub arg: Held,
    resident: TagValue,
    slept: WakeBit,
}

impl Sample {
    fn with(
        spec: Arc<Expr>,
        banking: Banking,
        typ: Type,
        top_id: ExprId,
        trigger: Node,
        arg: Held,
    ) -> Node {
        Node::new(Self {
            spec,
            banking,
            typ,
            top_id,
            trigger,
            arg,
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
        let top_id = ExprId::decode(buf)?;
        let banking = Banking::new(ctx, Option::<Option<BindId>>::decode(buf)?, top_id);
        let trigger = decode_node(ctx, buf)?;
        let arg = Held::image_decode(ctx, buf)?;
        Ok(Self::with(spec, banking, typ, top_id, trigger, arg))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        lhs: &Arc<Expr>,
        rhs: &Arc<Expr>,
        owed: Option<Owed>,
    ) -> Result<Node> {
        let pay = owed.map(|owed| match owed {
            Owed::One => None,
            Owed::Each => Some(BindId::new()),
        });
        let banking = Banking::new(ctx, pay, top_id);
        let trigger = compile(ctx, flags, (**lhs).clone(), scope, top_id)?;
        let arg = Held::new(compile(ctx, flags, (**rhs).clone(), scope, top_id)?);
        let typ = banking.result_type(trigger.typ(), arg.node.typ());
        Ok(Self::with(spec, banking, typ, top_id, trigger, arg))
    }

    /// Whether this sample passes its RHS value and type straight through
    /// (every sample except `~@`, which pairs values with a queue payment).
    pub(crate) fn is_pass_through(&self) -> bool {
        !matches!(self.banking, Banking::Each(_))
    }

    /// The payment variable of a [`Banking::Each`] sample.
    fn pay_id(&self) -> Option<BindId> {
        match &self.banking {
            Banking::Strict | Banking::One { .. } => None,
            Banking::Each(pay) => Some(pay.id),
        }
    }
}

impl Sample {
    /// Why the sample has no value: its trigger has not fired, or what
    /// it samples has none. One a lowering wrote says nothing of itself.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let held = self.arg.value.is_some();
        let mut parts = Vec::new();
        cx.explain(&self.trigger, &mut parts);
        if !held {
            cx.explain(&self.arg.node, &mut parts)
        }
        match self.spec.reads_lowered() {
            true => out.append(&mut parts),
            false => {
                let spec = self.spec.clone();
                out.push(Because::Of { spec, note: Note::Sample { held }, parts })
            }
        }
    }
}

impl Update for Sample {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.trigger);
        f(&self.arg.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.trigger);
        f(&mut self.arg.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Sample, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.top_id.encode(buf)?;
        let banking = match &self.banking {
            Banking::Strict => None,
            Banking::One { owed: false } => Some(None),
            Banking::Each(pay) if pay.pending.is_empty() && pay.sent == 0 => {
                Some(Some(pay.id))
            }
            Banking::One { .. } | Banking::Each(_) => {
                return Err(PackError::Application(image::NOT_QUIESCENT));
            }
        };
        banking.encode(buf)?;
        self.trigger.image_encode(buf)?;
        self.arg.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.slept.take() && ctx.event.born() {
            self.resident = TagValue::phantom();
            match &mut self.banking {
                Banking::Strict => (),
                Banking::One { owed } => *owed = false,
                Banking::Each(pay) => pay.pending.clear(),
            }
        }
        let trigger = self.trigger.update(ctx);
        let fired = trigger.is_fired();
        let arg_tag = self.arg.update(ctx);
        let owed = match &mut self.banking {
            Banking::Strict => {
                return match (fired, self.arg.value.as_ref(), self.arg.tag.is_bottom()) {
                    (true, Some(v), false) => {
                        self.resident.set(TagValue::fired(v.clone()))
                    }
                    (true, _, _) => self.resident.set_bottom(true),
                    (false, _, _) => self.resident.ride(),
                };
            }
            Banking::One { owed } => {
                *owed |= fired;
                owed
            }
            Banking::Each(pay) => {
                let arg = self.arg.value.as_ref().filter(|_| !self.arg.tag.is_bottom());
                return match pay.update(ctx, trigger, arg) {
                    Some(tv) => self.resident.set(tv),
                    None => self.resident.ride(),
                };
            }
        };

        let live = self.arg.value.as_ref().filter(|_| !self.arg.tag.is_bottom());
        match live {
            Some(value) if *owed && (fired || arg_tag.triggers()) => {
                *owed = false;
                self.resident.set(TagValue::fired(value.clone()))
            }
            _ => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(id) = self.pay_id() {
            ctx.release_var(id, self.top_id);
        }
        self.arg.node.delete(ctx);
        self.trigger.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        match &mut self.banking {
            Banking::Strict => (),
            Banking::One { owed } => *owed = false,
            Banking::Each(pay) if pay.sent > 0 => {
                ctx.release_var(pay.id, self.top_id);
                pay.id = BindId::new();
                ctx.ref_var(pay.id, self.top_id);
                pay.sent = 0;
            }
            Banking::Each(_) => (),
        }
        self.arg.sleep(ctx);
        self.trigger.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.trigger, &mut self.arg.node], ctx)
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

    fn refs(&self, refs: &mut Refs) {
        if let Some(id) = self.pay_id() {
            refs.read(id);
        }
        refs.banked += 1;
        self.arg.node.refs(refs);
        refs.banked -= 1;
        self.trigger.refs(refs);
    }

    typed_by_row!(children);

    fn view(&self) -> NodeView<'_> {
        NodeView::Sample(self)
    }
}

impl StringInterpolate {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        for (i, a) in self.args.iter_mut().enumerate() {
            wrap!(a, child(a, ctx))?;
            self.typs[i] = part_type(a.typ());
        }
        Ok(())
    }
}

impl Connect {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.node, child(&mut self.node, ctx))?;
        if !check {
            return Ok(());
        }
        let bind = match ctx.env.by_id.get(&self.id) {
            None => bail!("BUG missing bind {:?}", self.id),
            Some(bind) => bind,
        };
        // a binding generalized before the write holds what is written
        // as its every instance: a copy of its type, the variables rigid
        let generic = ctx.env.poly_binds.contains(&self.id);
        // a read of a generic name writes the scheme it names: a copy of
        // the scheme is held to the binding, as a lambda's is, never the
        // read's own instance
        let scheme = generic.then(|| bind::read_scheme(&ctx.env, &self.node)).flatten();
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let written = &bounds::instantiate_through(
            scheme.as_ref().unwrap_or(self.node.typ()),
            current_level(),
            &mut copies,
        );
        let held = match generic {
            true => {
                let mut own: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                let held =
                    bounds::instantiate_through(&bind.typ, current_level(), &mut own);
                copies.extend(own.drain());
                held
            }
            false => bind.typ.clone(),
        };
        let mark = solving(|s| s.mark());
        let (held_check, rigid_group) = match generic {
            true => held.skolemize_open(current_level()),
            false => (held.clone(), None),
        };
        let contain = |t: &Type| {
            t.check_contains(&ctx.env, written).map_err(|e| {
                match e.downcast_ref::<TypeMismatch>() {
                    Some(_) if generic => format_with_flags(
                        PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                        || {
                            let (name, hint) = generic_target(&ctx.env, bind);
                            anyhow!(
                                "{name} is {}, a generic binding, so what is written to \
                                 it must be as general, and {written} is not{hint}",
                                bind.typ
                            )
                        },
                    ),
                    None => match e.downcast_ref::<AmbiguousMember>() {
                        Some(a) if !crate::is_lowered(&bind.name) => format_with_flags(
                            PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                            || {
                                anyhow!(
                                    "{} is {held}: {}; declare {}'s type where it \
                                         is bound ({})",
                                    bind.name,
                                    a.fact(),
                                    bind.name,
                                    BoundAt(bind, Some(&self.spec.ori))
                                )
                            },
                        ),
                        _ => e,
                    },
                    // a write a lowering built has no declaration to point
                    // at, and a refusal of parts of the two is told as it is,
                    // unless it is of what an earlier input settled
                    Some(m)
                        if !crate::is_lowered(&bind.name)
                            && (m.refuses(t, written)
                                || bind.typ.fill_settled(written).is_some()) =>
                    {
                        let mut refs = Refs::without_callees();
                        self.node.refs(&mut refs);
                        let mut reads = false;
                        refs.with_refs(|id| reads |= id == self.id);
                        write_mismatch(&ctx.env, bind, written, reads, &self.spec.ori)
                    }
                    _ => e,
                }
            })
        };
        let checked = wrap!(self, contain(&held_check));
        let carried_out = rigid_group.as_ref().is_some_and(|(gid, _)| {
            callsite::carried_out(*gid, self.node.typ()).is_some()
        });
        if let Some((gid, vars)) = rigid_group {
            solving(|s| {
                s.flush_rigid_sinks(gid, &vars);
                s.unskolemize_since(mark, gid, &vars, &[self.node.typ()]);
            });
        }
        checked?;
        // as general as the binding: the written value may not carry one of
        // its variables into the environment, as a function's parameter would
        if generic && carried_out {
            return format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
                let (name, hint) = generic_target(&ctx.env, bind);
                Err(anyhow!(
                    "{name} is {}, a generic binding, so what is written to it must be as \
                     general, and {written} is not: it holds a type variable of the code \
                     around the write{hint}",
                    bind.typ,
                ))
            })
            .map_err(|e| e.at(&self.spec));
        }
        // the two copies of a generic comparison are its own, and nothing
        // outside reaches them once it holds: no value is of their types
        if generic {
            solving(|s| copies.values().for_each(|v| s.own(v)))
        }
        Ok(())
    }
}

impl ConnectDeref {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.rhs, child(&mut self.rhs, ctx))?;
        if !check {
            return Ok(());
        }
        let rhs = &bounds::instantiate(self.rhs.typ(), current_level());
        let btyp = match ctx.env.by_id.get(&self.src_id) {
            None => bail!("BUG missing bind {:?}", self.src_id),
            Some(bind) => bind.typ.clone(),
        };
        let write = bounds::Use::Write { value: rhs.clone() };
        wrap!(self, solving(|s| s.watch(&ctx.env, &btyp, write)))
    }
}

impl TypeCast {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        Ok(wrap!(self.n, child(&mut self.n, ctx))?)
    }
}

impl Never {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        Ok(())
    }
}

impl Any {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        if !check {
            return Ok(());
        }
        // whichever fires is the value: each flows into a cell that
        // may join them
        for n in self.n.iter() {
            wrap!(n, self.typ.check_contains(&ctx.env, n.typ()))?
        }
        Ok(())
    }
}

impl Sample {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        wrap!(self.trigger, child(&mut self.trigger, ctx))?;
        wrap!(self.arg.node, child(&mut self.arg.node, ctx))?;
        self.typ = self.banking.result_type(self.trigger.typ(), self.arg.node.typ());
        Ok(())
    }
}
