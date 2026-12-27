use super::{
    CFlag, VarRead, WakeBit, compiler::compile, coretraits, delivered_view, dense_gate,
    place::RefPath, read_var_by,
};
use crate::{
    BindId, CompileCtx, ExecCtx, Node, NodeView, Refs, Scope, Tag, TagValue, Update,
    defetyp,
    env::Env,
    expr::{Expr, ExprId, Told},
    fusion::{
        self,
        emit::{
            BodyCx, CompiledExpr, emit_arith_node, emit_bool_node,
            emit_checked_arith_node, emit_cmp_node, emit_neg_node, emit_not_node,
            emit_three_way_cmp_node,
        },
    },
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    node::error::{diagnostic_site, report_failure},
    prune::ReadStamp,
    typ::{Bound, TVar, Type, bounds},
    wrap,
};
use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Typ, Value};
use smallvec::SmallVec;
use std::sync::LazyLock;
use triomphe::Arc;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
/// An arithmetic operator, checked or not as its node says.
pub enum ArithOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CmpOp {
    Eq,
    Ne,
    Lt,
    Gt,
    Lte,
    Gte,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BoolOp {
    And,
    Or,
}

/// The node of a binary operator: its operands, resident and wake bit,
/// their codec, plumbing and checks. `$typ` is the result type at
/// construction; the operator supplies `update`, `emit_clif` and
/// `typecheck_own`, which an instance runs again only for an operator that
/// `settles` and whose row its definition's check did not record.
macro_rules! binary_node {
    ($name:ident, $typ:expr, $(state: $state:ty,)? $(settles: $settles:literal,)? $(top_id: $has_top:ident,)? { $($methods:tt)* }) => {
        #[derive(Debug)]
        pub struct $name {
            pub(crate) spec: Arc<Expr>,
            pub typ: Type,
            pub lhs: Node,
            pub rhs: Node,
            resident: TagValue,
            slept: WakeBit,
            pub(crate) fork: crate::cost::ForkSite,
            $(
                /// the operator's own
                state: $state,
            )?
            $($has_top: ExprId,)?
        }

        impl $name {
            // CR claude for claude: [dead/low] This hides that `Cmp::compile` is never
            // called: `binary_node!` makes a `compile` for every operator, and `Cmp` is
            // now built another way. Leave it out of the macro for `Cmp`, and the
            // attribute with it. (rev1227-41)
            #[allow(dead_code)]
            pub(crate) fn compile(
                ctx: &mut CompileCtx,
                flags: BitFlags<CFlag>,
                spec: Arc<Expr>,
                scope: &Scope,
                top_id: ExprId,
                lhs: &Expr,
                rhs: &Expr,
            ) -> Result<Node> {
                let lhs = compile(ctx, flags, lhs.clone(), scope, top_id)?;
                let rhs = compile(ctx, flags, rhs.clone(), scope, top_id)?;
                let typ = ctx.instance_node_type(spec.id).unwrap_or_else(|| $typ);
                $(let $has_top = top_id;)?
                Ok(Self::node(spec, typ, lhs, rhs, Default::default() $(, $has_top)?))
            }

            pub(crate) fn image_decode(
                ctx: &mut ExecCtx<'_>,
                buf: &mut &[u8],
            ) -> Result<Node, PackError> {
                let spec = Arc::new(Expr::decode(buf)?);
                let typ = Type::decode(buf)?;
                let lhs = decode_node(ctx, buf)?;
                let rhs = decode_node(ctx, buf)?;
                $(let $has_top = ExprId::decode(buf)?;)?
                let fork = crate::cost::ForkSite::image_decode(buf)?;
                Ok(Self::node(spec, typ, lhs, rhs, fork $(, $has_top)?))
            }

            fn node(
                spec: Arc<Expr>,
                typ: Type,
                lhs: Node,
                rhs: Node,
                fork: crate::cost::ForkSite,
                $($has_top: ExprId,)?
            ) -> Node {
                Node::new(Self {
                    spec,
                    typ,
                    lhs,
                    rhs,
                    resident: TagValue::phantom(),
                    slept: WakeBit::default(),
                    fork,
                    $(state: <$state>::default(),)?
                    $($has_top,)?
                })
            }
        }

        impl Update for $name {
            fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
                $(
                    let _ = self.$has_top;
                    if self.state.has_watched() {
                        return Err(PackError::Application(crate::image::NOT_QUIESCENT));
                    }
                )?
                put_tag(NodeTag::$name, buf);
                self.spec.encode(buf)?;
                self.typ.encode(buf)?;
                self.lhs.image_encode(buf)?;
                self.rhs.image_encode(buf)?;
                $(self.$has_top.encode(buf)?;)?
                self.fork.image_encode(buf)
            }

            $(
                fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
                    self.state.release(ctx, self.$has_top);
                    self.lhs.delete(ctx);
                    self.rhs.delete(ctx);
                }

                fn refs(&self, refs: &mut Refs) {
                    self.lhs.refs(refs);
                    self.rhs.refs(refs);
                    self.state.refs(refs);
                }
            )?

            fn spec(&self) -> &Expr {
                &self.spec
            }

            fn typ(&self) -> &Type {
                &self.typ
            }

            fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
                self.typ.zonk(memo);
            }

            fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
                wrap!(self.lhs, self.lhs.typecheck0(ctx))?;
                wrap!(self.rhs, self.rhs.typecheck0(ctx))?;
                self.typecheck_own(ctx)
            }

            fn typecheck0_instance(
                &mut self,
                ctx: &mut CompileCtx,
                types: &mut super::lambda::InstanceTypes,
            ) -> Result<()> {
                wrap!(self.lhs, self.lhs.typecheck0_instance(ctx, types))?;
                wrap!(self.rhs, self.rhs.typecheck0_instance(ctx, types))?;
                if false $(|| $settles)? && !types.settle(ctx, &self.spec, &mut self.typ)? {
                    self.typecheck_own(ctx)?;
                }
                Ok(())
            }

            fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
                f(&self.lhs);
                f(&self.rhs)
            }

            fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
                f(&mut self.lhs);
                f(&mut self.rhs)
            }

            fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
                self.slept.set();
                self.lhs.sleep(ctx);
                self.rhs.sleep(ctx);
            }

            fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
                fusion::fuse_parts([&mut self.lhs, &mut self.rhs], ctx)
            }

            fn view(&self) -> NodeView<'_> {
                NodeView::$name(self)
            }

            $($methods)*
        }
    };
}

/// Update both operands of a `binary_node!` and gate on them: a bottom
/// operand bottoms and a quiet cycle rides the resident, both returning
/// from the caller; otherwise the operands, whether they triggered and
/// the result's tag.
macro_rules! gated_operands {
    ($self:ident, $ctx:ident) => {{
        let woke = $self.slept.take();
        let (lhs, rhs) = (&mut $self.lhs, &mut $self.rhs);
        $self.fork.decide_siblings($ctx, 2, [&*lhs, &*rhs].into_iter());
        let (l, r) = $crate::branch::join2(
            &mut $self.fork,
            $ctx,
            |c| lhs.update(c),
            |c| rhs.update(c),
        );
        let (lt, rt) = (l.tag(), r.tag());
        let tag = lt.join(rt);
        dense_gate!($self.resident, tag, tag.is_bottom(), woke);
        (l, r, tag.triggers(), tag)
    }};
}

/// Under a check by bounds, the one type both operands of an operator
/// have: a cell each flows into and that flows into each; `singleton`
/// where it must be a single type, as arithmetic's is.
fn same_by_bounds(env: &Env, lt: &Type, rt: &Type, holds: Bound) -> Result<Type> {
    let v = TVar::default();
    super::solving(|s| {
        s.declare(&v, Type::Bound(holds));
        s.track(&v)
    });
    let v = Type::TVar(v);
    // an operand that is never there is of every type: it ties nothing
    let never = |t: &Type| t.with_deref(|t| matches!(t, Some(Type::Bottom)));
    for t in [lt, rt].into_iter().filter(|t| !never(t)) {
        v.check_contains(env, t)?;
        t.check_contains(env, &v)?
    }
    Ok(v)
}

/// A comparison's operands under a check by bounds: what both may be
/// holds the predicate `holds`, and one's type holds the other's
/// (`Solving::compare`); neither decides the other's.
fn compared_by_bounds(env: &Env, lt: &Type, rt: &Type, holds: Bound) -> Result<()> {
    let v = TVar::default();
    super::solving(|s| {
        s.declare(&v, Type::Bound(holds));
        s.track(&v);
        s.compare(lt.clone(), rt.clone(), holds == Bound::Ordered)
    });
    let v = Type::TVar(v);
    [lt, rt].into_iter().try_for_each(|t| v.check_contains(env, t))
}

macro_rules! compare_op {
    ($name:ident, $op:tt, false) => {
        binary_node!($name, Type::boolean(), state: Equality, top_id: top_id, {
            fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
                if matches!(self.state, Equality::Undecided) {
                    self.state = Equality::of(&ctx.env, self.lhs.typ(), self.rhs.typ(), false);
                }
                let woke = self.slept.take();
                let (lhs, rhs) = (&mut self.lhs, &mut self.rhs);
                self.fork.decide_siblings(ctx, 2, [&*lhs, &*rhs].into_iter());
                let (l, r) = crate::branch::join2(
                    &mut self.fork,
                    ctx,
                    |c| lhs.update(c),
                    |c| rhs.update(c),
                );
                let mut tag = l.tag().join(r.tag());
                if tag.is_bottom() {
                    self.state.release(ctx, self.top_id);
                    return self.resident.set_bottom_as(tag);
                }
                if let Equality::Targets(w) = &mut self.state {
                    w.read.read(ctx.rt.cycle());
                    tag = tag.join(w.watch_tag(ctx, self.top_id));
                }
                dense_gate!(self.resident, tag, false, woke);
                let v = match &mut self.state {
                    Equality::Targets(w) => {
                        let mut cells: SmallVec<[BindId; 4]> = SmallVec::new();
                        let lv = match &w.lhs_typ {
                            Some(t) => {
                                l.with_value(|v| ctx.ref_targets_collecting(t, v, &mut cells))
                            }
                            None => l.value_cloned(),
                        };
                        let rv = match &w.rhs_typ {
                            Some(t) => {
                                r.with_value(|v| ctx.ref_targets_collecting(t, v, &mut cells))
                            }
                            None => r.value_cloned(),
                        };
                        w.sync(ctx, self.top_id, &cells);
                        coretraits::with_value_hooks(ctx, || (lv $op rv).into())
                    }
                    Equality::Values { hooks: false } => {
                        l.with_value(|lv| r.with_value(|rv| (lv $op rv).into()))
                    }
                    _ => coretraits::with_value_hooks(ctx, || {
                        l.with_value(|lv| r.with_value(|rv| (lv $op rv).into()))
                    }),
                };
                let tag = tag.moved_if(
                    woke && !tag.triggers()
                        && !matches!(self.state, Equality::Values { hooks: false }),
                );
                self.resident.set(TagValue::tagged(v, tag))
            }

            fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
                emit_cmp_node(cx, CmpOp::$name, &self.lhs, &self.rhs)
            }
        });

        impl $name {
            fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
                let (lt, rt) = (self.lhs.typ(), self.rhs.typ());
                wrap!(self, compared_by_bounds(&ctx.env, lt, rt, Bound::Discernible))?;
                Ok(())
            }
        }
    };
    ($name:ident, $op:tt, true) => {
        binary_node!($name, Type::boolean(), state: Equality, {
            fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
                if matches!(self.state, Equality::Undecided) {
                    self.state = Equality::of(&ctx.env, self.lhs.typ(), self.rhs.typ(), true);
                }
                let (l, r, trig, tag) = gated_operands!(self, ctx);
                if matches!(self.state, Equality::OrderRefs) {
                    let valid = coretraits::with_value_hooks(ctx, || {
                        l.with_value(crate::reference::orderable)
                            && r.with_value(crate::reference::orderable)
                    });
                    if !valid {
                        if trig {
                            let site = diagnostic_site(&self.spec);
                            report_failure!(&format_compact!(
                                "references have no order, including under Any {site}"
                            ));
                        }
                        return self.resident.set_bottom_as(tag);
                    }
                }
                let v = match &self.state {
                    Equality::Values { hooks: false } => {
                        l.with_value(|lv| r.with_value(|rv| (lv $op rv).into()))
                    }
                    _ => coretraits::with_value_hooks(ctx, || {
                        l.with_value(|lv| r.with_value(|rv| (lv $op rv).into()))
                    }),
                };
                self.resident.set(TagValue::tagged(v, tag))
            }

            fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
                emit_cmp_node(cx, CmpOp::$name, &self.lhs, &self.rhs)
            }
        });

        impl $name {
            fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
                let (lt, rt) = (self.lhs.typ(), self.rhs.typ());
                wrap!(self, compared_by_bounds(&ctx.env, lt, rt, Bound::Ordered))?;
                Ok(())
            }
        }
    };
}

compare_op!(Eq, ==, false);
compare_op!(Ne, !=, false);
compare_op!(Lt, <, true);
compare_op!(Gt, >, true);
compare_op!(Lte, <=, true);
compare_op!(Gte, >=, true);

pub(crate) static LESS: LazyLock<Value> =
    LazyLock::new(|| crate::rep::make_variant(literal!("Less"), []));
pub(crate) static EQUAL: LazyLock<Value> =
    LazyLock::new(|| crate::rep::make_variant(literal!("Equal"), []));
pub(crate) static GREATER: LazyLock<Value> =
    LazyLock::new(|| crate::rep::make_variant(literal!("Greater"), []));

fn ordering_type() -> Type {
    use crate::{TypSlice, expr::WrittenAt};
    static TYP: LazyLock<Type> = LazyLock::new(|| {
        Type::Set(TypSlice::from_iter([
            Type::Variant(literal!("Less"), TypSlice::from_iter([]), WrittenAt::NOWHERE),
            Type::Variant(literal!("Equal"), TypSlice::from_iter([]), WrittenAt::NOWHERE),
            Type::Variant(
                literal!("Greater"),
                TypSlice::from_iter([]),
                WrittenAt::NOWHERE,
            ),
        ]))
        .normalize()
    });
    TYP.clone()
}

binary_node!(Cmp, ordering_type(), state: Equality, {
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if matches!(self.state, Equality::Undecided) {
            self.state = Equality::of(&ctx.env, self.lhs.typ(), self.rhs.typ(), true);
        }
        let (l, r, trig, tag) = gated_operands!(self, ctx);
        if matches!(self.state, Equality::OrderRefs) {
            let valid = coretraits::with_value_hooks(ctx, || {
                l.with_value(crate::reference::orderable)
                    && r.with_value(crate::reference::orderable)
            });
            if !valid {
                if trig {
                    let site = diagnostic_site(&self.spec);
                    report_failure!(&format_compact!(
                        "references have no order, including under Any {site}"
                    ));
                }
                return self.resident.set_bottom_as(tag);
            }
        }
        let ord = match &self.state {
            Equality::Values { hooks: false } => {
                l.with_value(|lv| r.with_value(|rv| lv.cmp(rv)))
            }
            _ => coretraits::with_value_hooks(ctx, || {
                l.with_value(|lv| r.with_value(|rv| lv.cmp(rv)))
            }),
        };
        let v = match ord {
            std::cmp::Ordering::Less => LESS.clone(),
            std::cmp::Ordering::Equal => EQUAL.clone(),
            std::cmp::Ordering::Greater => GREATER.clone(),
        };
        self.resident.set(TagValue::tagged(v, tag))
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_three_way_cmp_node(cx, &self.lhs, &self.rhs)
    }
});

impl Cmp {
    pub(crate) fn new(spec: Arc<Expr>, lhs: Node, rhs: Node) -> Node {
        Self::node(spec, ordering_type(), lhs, rhs, Default::default())
    }

    fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let (lt, rt) = (self.lhs.typ(), self.rhs.typ());
        wrap!(self, compared_by_bounds(&ctx.env, lt, rt, Bound::Ordered))?;
        Ok(())
    }
}

/// Moving place reference cells watched by an `==`/`!=` over references so
/// comparisons over held copies wake and recompute when a cell's path moves.
#[derive(Debug)]
struct TargetWatch {
    lhs_typ: Option<Type>,
    rhs_typ: Option<Type>,
    watched: SmallVec<[(BindId, RefPath); 2]>,
    read: ReadStamp,
}

impl TargetWatch {
    fn new(lhs_typ: Option<Type>, rhs_typ: Option<Type>) -> Self {
        Self { lhs_typ, rhs_typ, watched: SmallVec::new(), read: ReadStamp::default() }
    }

    fn watch_tag(&self, ctx: &ExecCtx<'_>, top_id: ExprId) -> Tag {
        let mut out = Tag::STALE;
        for (cell, prev) in self.watched.iter() {
            if let crate::branch::RtView::Fork(f) = &ctx.rt {
                f.note_read(*cell);
            }
            if ctx.rt.ref_path(cell) == Some(prev) {
                continue;
            }
            if super::wake::owed(ctx, cell) {
                out = out.join(Tag::CAUGHT_UP);
                continue;
            }
            let ctag = match read_var_by(ctx, cell, top_id, Some(&self.read)) {
                Some(VarRead::Late(ctv)) => ctv.tag(),
                Some(VarRead::Delivered(ctv)) => delivered_view(ctx.event, ctv).tag(),
                Some(VarRead::Standing(..)) | None => Tag::STALE,
            };
            let etag = if ctag.triggers() {
                Tag::FIRED.caught_up_if(ctag.is_caught_up())
            } else if ctag.moved() {
                Tag::MOVED
            } else {
                Tag::STALE
            };
            out = out.join(etag);
        }
        out
    }

    fn sync(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId, cells: &[BindId]) {
        let same_set = self.watched.len() == cells.len()
            && self.watched.iter().all(|(c, _)| cells.contains(c));
        if same_set {
            for (cell, path) in self.watched.iter_mut() {
                if let Some(cur) = ctx.rt.ref_path(cell)
                    && cur != path
                {
                    *path = cur.clone();
                }
            }
            return;
        }
        ctx.event.learned = true;
        let reader = ctx.stamped_reader(top_id, Some(&self.read));
        for (old, _) in self.watched.iter() {
            if !cells.contains(old) {
                ctx.unref_reader(*old, reader.clone());
            }
        }
        for &new in cells.iter() {
            if !self.watched.iter().any(|(c, _)| *c == new) {
                ctx.ref_reader(new, reader.clone());
            }
        }
        self.watched.clear();
        for &cell in cells.iter() {
            if let Some(cur) = ctx.rt.ref_path(&cell) {
                self.watched.push((cell, cur.clone()));
            }
        }
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        if self.watched.is_empty() {
            return;
        }
        let reader = ctx.stamped_reader(top_id, Some(&self.read));
        for (cell, _) in self.watched.drain(..) {
            ctx.unref_reader(cell, reader.clone());
        }
    }
}

/// How a comparison compares, decided at the first update from the
/// operand type: by value, through the core-trait hooks only where an
/// operand can hold an abstract value, or (`==` and `!=`) with each
/// reference replaced by what it names (a reference's value is its own
/// cell).
#[derive(Debug, Default)]
enum Equality {
    #[default]
    Undecided,
    Values {
        hooks: bool,
    },
    OrderRefs,
    Targets(Box<TargetWatch>),
}

impl Equality {
    fn of(env: &Env, lhs: &Type, rhs: &Type, ordered: bool) -> Self {
        if ordered {
            if lhs.orders_refs(env) || rhs.orders_refs(env) {
                return Self::OrderRefs;
            }
        } else {
            let lhs_typ = lhs.compares_refs(env).then(|| lhs.clone());
            let rhs_typ = rhs.compares_refs(env).then(|| rhs.clone());
            if lhs_typ.is_some() || rhs_typ.is_some() {
                return Self::Targets(Box::new(TargetWatch::new(lhs_typ, rhs_typ)));
            }
        }
        Self::Values {
            hooks: [lhs, rhs]
                .into_iter()
                .any(|t| t.has_unbound() || t.holds_abstract(env)),
        }
    }

    fn has_watched(&self) -> bool {
        matches!(self, Self::Targets(w) if !w.watched.is_empty())
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        if let Self::Targets(w) = self {
            w.release(ctx, top_id);
        }
    }

    fn refs(&self, refs: &mut Refs) {
        if let Self::Targets(w) = self {
            for (cell, _) in w.watched.iter() {
                refs.read(*cell);
            }
        }
    }
}

/// Whether an `==` or `!=` over `lhs` and `rhs` replaces references by
/// what they name.
pub(crate) fn compared_refs(env: &Env, lhs: &Type, rhs: &Type) -> bool {
    lhs.compares_refs(env) || rhs.compares_refs(env)
}

macro_rules! bool_op {
    ($name:ident, $op:tt) => {
        binary_node!($name, Type::boolean(), {
            // Strict, not short-circuit: `false && ⊥ = ⊥`.
            fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
                let (l, r, _, tag) = gated_operands!(self, ctx);
                let v = l.with_value(|lv| {
                    r.with_value(|rv| match (lv, rv) {
                        (Value::Bool(b0), Value::Bool(b1)) => Some(Value::Bool(*b0 $op *b1)),
                        _ => None,
                    })
                });
                match v {
                    Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                    None => self.resident.ride(),
                }
            }

            fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
                emit_bool_node(cx, BoolOp::$name, &self.lhs, &self.rhs)
            }
        });

        impl $name {
            fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
                let bt = Type::boolean();
                wrap!(self.lhs, bt.check_contains(&ctx.env, self.lhs.typ()))?;
                wrap!(self.rhs, bt.check_contains(&ctx.env, self.rhs.typ()))
            }
        }
    };
}

bool_op!(And, &&);
bool_op!(Or, ||);

/// A prefix operator: `!` over a bool or `-` over a signed number.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnaryOp {
    Not,
    Neg,
}

#[derive(Debug)]
pub struct Unary {
    pub op: UnaryOp,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Node,
    resident: TagValue,
    slept: WakeBit,
}

impl Unary {
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        n: &Expr,
        op: UnaryOp,
    ) -> Result<Node> {
        let n = compile(ctx, flags, n.clone(), scope, top_id)?;
        let typ = match op {
            UnaryOp::Not => Type::boolean(),
            UnaryOp::Neg => Type::empty_tvar(),
        };
        Ok(Self::node(op, spec, typ, n))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
        op: UnaryOp,
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_node(ctx, buf)?;
        Ok(Self::node(op, spec, typ, n))
    }

    fn node(op: UnaryOp, spec: Arc<Expr>, typ: Type, n: Node) -> Node {
        Node::new(Self {
            op,
            spec,
            typ,
            n,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
        })
    }

    fn negatable() -> Type {
        Type::Primitive(Typ::signed_integer() | Typ::float() | Typ::Decimal)
    }

    /// The operand is a bool, or negatable once the check settles its cell.
    fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match self.op {
            UnaryOp::Not => {
                wrap!(self.n, Type::boolean().check_contains(&ctx.env, self.n.typ()))
            }
            UnaryOp::Neg => {
                wrap!(self.n, Self::negatable().check_contains(&ctx.env, self.n.typ()))?;
                wrap!(self, self.typ.check_contains(&ctx.env, self.n.typ()))?;
                Ok(())
            }
        }
    }
}

impl Update for Unary {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(
            match self.op {
                UnaryOp::Not => NodeTag::Not,
                UnaryOp::Neg => NodeTag::Neg,
            },
            buf,
        );
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.n.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.n.update(ctx);
        let tag = tv.tag();
        dense_gate!(self, tag, tag.is_bottom());
        // integers wrap, matching the JIT's `ineg`
        let v = tv.with_value(|v| match (self.op, v) {
            (UnaryOp::Not, Value::Bool(b)) => Some(Value::Bool(!*b)),
            (UnaryOp::Not, _) => None,
            (UnaryOp::Neg, v) => neg(v),
        });
        match v {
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

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.n.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.n], ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.n, self.n.typecheck0(ctx))?;
        self.typecheck_own(ctx)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        wrap!(self.n, self.n.typecheck0_instance(ctx, types))?;
        match self.op == UnaryOp::Not || types.settle(ctx, &self.spec, &mut self.typ)? {
            true => Ok(()),
            false => self.typecheck_own(ctx),
        }
    }

    fn view(&self) -> NodeView<'_> {
        match self.op {
            UnaryOp::Not => NodeView::Not(self),
            UnaryOp::Neg => NodeView::Neg(self),
        }
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        match self.op {
            UnaryOp::Not => emit_not_node(cx, &self.n),
            UnaryOp::Neg => emit_neg_node(cx, &self.n, &self.typ),
        }
    }
}

pub(crate) fn neg(v: &Value) -> Option<Value> {
    match v {
        Value::I8(x) => Some(Value::I8(x.wrapping_neg())),
        Value::I16(x) => Some(Value::I16(x.wrapping_neg())),
        Value::I32(x) => Some(Value::I32(x.wrapping_neg())),
        Value::Z32(x) => Some(Value::Z32(x.wrapping_neg())),
        Value::I64(x) => Some(Value::I64(x.wrapping_neg())),
        Value::Z64(x) => Some(Value::Z64(x.wrapping_neg())),
        Value::F32(x) => Some(Value::F32(-*x)),
        Value::F64(x) => Some(Value::F64(-*x)),
        Value::Decimal(x) => Some(Value::Decimal(Arc::new(-**x))),
        _ => None,
    }
}

defetyp!(ARITH_ERR, ARITH_ERR_TAG, "ArithError", "Error<`{}(string)>");

/// A checked op's raw failure as the catchable `ArithError`; success
/// passes through.
fn wrap_arith_error(result: Value) -> Value {
    match result {
        Value::Error(e) => {
            let msg = match &*e {
                Value::String(s) => Value::String(s.clone()),
                e => Value::from(format_compact!("{e}")),
            };
            Value::Error(crate::rep::make_variant(ARITH_ERR_TAG.clone(), [msg]).into())
        }
        v => v,
    }
}

const ADD_OVERFLOW: ArcStr = literal!("attempt to add with overflow");
const SUB_OVERFLOW: ArcStr = literal!("attempt to subtract with overflow");
const MUL_OVERFLOW: ArcStr = literal!("attempt to multiply with overflow");
const DIV_ZERO: ArcStr = literal!("attempt to divide by zero");
const DIV_OVERFLOW: ArcStr = literal!("attempt to divide with overflow");
const REM_ZERO: ArcStr =
    literal!("attempt to calculate the remainder with a divisor of zero");

/// `l op r` for a same-variant integer pair, in that variant (netidx's
/// operators fold `v32`/`z32`/`v64`/`z64` into their fixed-width twins).
/// Unchecked `+ - *` wrap, matching the JIT; `x % -1` is 0; any other
/// overflow and a zero divisor are an error value naming the failure.
/// `None` for every other shape.
fn int_arith(op: ArithOp, checked: bool, l: &Value, r: &Value) -> Option<Value> {
    macro_rules! int {
        ($va:ident, $a:expr, $b:expr) => {{
            let (a, b) = ($a, $b);
            let v = match (op, checked) {
                (ArithOp::Add, false) => Ok(a.wrapping_add(b)),
                (ArithOp::Sub, false) => Ok(a.wrapping_sub(b)),
                (ArithOp::Mul, false) => Ok(a.wrapping_mul(b)),
                (ArithOp::Add, true) => a.checked_add(b).ok_or(ADD_OVERFLOW),
                (ArithOp::Sub, true) => a.checked_sub(b).ok_or(SUB_OVERFLOW),
                (ArithOp::Mul, true) => a.checked_mul(b).ok_or(MUL_OVERFLOW),
                (ArithOp::Div, _) if b == 0 => Err(DIV_ZERO),
                (ArithOp::Div, _) => a.checked_div(b).ok_or(DIV_OVERFLOW),
                (ArithOp::Mod, _) if b == 0 => Err(REM_ZERO),
                (ArithOp::Mod, _) => Ok(a.wrapping_rem(b)),
            };
            Some(match v {
                Ok(v) => Value::$va(v),
                Err(msg) => Value::error(msg),
            })
        }};
    }
    match (l, r) {
        (Value::I8(a), Value::I8(b)) => int!(I8, *a, *b),
        (Value::I16(a), Value::I16(b)) => int!(I16, *a, *b),
        (Value::I32(a), Value::I32(b)) => int!(I32, *a, *b),
        (Value::I64(a), Value::I64(b)) => int!(I64, *a, *b),
        (Value::U8(a), Value::U8(b)) => int!(U8, *a, *b),
        (Value::U16(a), Value::U16(b)) => int!(U16, *a, *b),
        (Value::U32(a), Value::U32(b)) => int!(U32, *a, *b),
        (Value::U64(a), Value::U64(b)) => int!(U64, *a, *b),
        (Value::V32(a), Value::V32(b)) => int!(V32, *a, *b),
        (Value::V64(a), Value::V64(b)) => int!(V64, *a, *b),
        (Value::Z32(a), Value::Z32(b)) => int!(Z32, *a, *b),
        (Value::Z64(a), Value::Z64(b)) => int!(Z64, *a, *b),
        _ => None,
    }
}

/// A checked `l op r` of two decimals, its failure naming its cause as
/// an integer's does. `None` for every other shape and unchecked op.
fn decimal_checked(op: ArithOp, checked: bool, l: &Value, r: &Value) -> Option<Value> {
    let (Value::Decimal(a), Value::Decimal(b)) = (l, r) else { return None };
    if !checked {
        return None;
    }
    let (a, b) = (**a, **b);
    let v = match op {
        ArithOp::Add => a.checked_add(b).ok_or(ADD_OVERFLOW),
        ArithOp::Sub => a.checked_sub(b).ok_or(SUB_OVERFLOW),
        ArithOp::Mul => a.checked_mul(b).ok_or(MUL_OVERFLOW),
        ArithOp::Div if b.is_zero() => Err(DIV_ZERO),
        ArithOp::Div => a.checked_div(b).ok_or(DIV_OVERFLOW),
        ArithOp::Mod if b.is_zero() => Err(REM_ZERO),
        ArithOp::Mod => a.checked_rem(b).ok_or(DIV_OVERFLOW),
    };
    Some(match v {
        Ok(v) => Value::Decimal(triomphe::Arc::new(v)),
        Err(msg) => Value::error(msg),
    })
}

/// `l op r` as both engines compute it. A failure is an error value, a
/// checked op's the catchable `ArithError`.
pub(crate) fn arith(op: ArithOp, checked: bool, l: Value, r: Value) -> Value {
    let v = match int_arith(op, checked, &l, &r)
        .or_else(|| decimal_checked(op, checked, &l, &r))
    {
        Some(v) => v,
        None => match (op, checked) {
            (ArithOp::Add, false) => l + r,
            (ArithOp::Sub, false) => l - r,
            (ArithOp::Mul, false) => l * r,
            (ArithOp::Div, false) => l / r,
            (ArithOp::Mod, false) => l % r,
            (ArithOp::Add, true) => l.checked_add(r),
            (ArithOp::Sub, true) => l.checked_sub(r),
            (ArithOp::Mul, true) => l.checked_mul(r),
            (ArithOp::Div, true) => l.checked_div(r),
            (ArithOp::Mod, true) => l.checked_rem(r),
        },
    };
    if checked { wrap_arith_error(v) } else { v }
}

macro_rules! arith_emit_clif {
    (false, $base:ident) => {
        fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
            emit_arith_node(
                cx,
                ArithOp::$base,
                &self.spec,
                &self.typ,
                &self.lhs,
                &self.rhs,
            )
        }
    };
    (true, $base:ident) => {
        fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
            emit_checked_arith_node(cx, ArithOp::$base, &self.lhs, &self.rhs)
        }
    };
}

/// What makes arithmetic over operands of `lt` and `rt` pass, read off
/// the two: `$` where one holds a null or an error beside its number, a
/// cast where they are two numeric types, interpolation where one is a
/// string; nothing where none of these is it.
fn arith_advice(env: &Env, lt: &Type, rt: &Type) -> &'static str {
    // the numeric types an operand holds, whether a `$` takes anything
    // off it, and whether it holds a string
    let held = |t: &Type| {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        let (mut numbers, mut strips, mut string) = (BitFlags::empty(), false, false);
        if bounds::standing_whole(t).union_members(env, &mut members).is_ok() {
            for m in members.iter() {
                match m {
                    Type::Primitive(p) => {
                        numbers |= *p & Typ::number();
                        strips |= p.intersects(Typ::Null | Typ::Error);
                        string |= p.contains(Typ::String);
                    }
                    Type::Error(_) => strips = true,
                    _ => (),
                }
            }
        }
        (numbers, strips, string)
    };
    let ((ln, ls, lstr), (rn, rs, rstr)) = (held(lt), held(rt));
    if (ls && !ln.is_empty()) || (rs && !rn.is_empty()) {
        ": `$` takes the null or the error off an operand (`x$ + 1`), `?` raises it"
    } else if ln.exactly_one().is_some() && rn.exactly_one().is_some() && ln != rn {
        ": cast one operand to the other's type (`cast<f64>(x)$ + y`)"
    } else if lstr || rstr {
        ": to join strings, interpolate (\"[a][b]\")"
    } else {
        ""
    }
}

/// `fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a`: both operands
/// `lt` and `rt` and the result `out` are one numeric type. Idempotent.
pub(crate) fn arith_rule(
    env: &Env,
    op: crate::expr::BinOp,
    lt: &Type,
    rt: &Type,
    out: &Type,
) -> Result<()> {
    let checked = op.is_checked();
    let told = |e| {
        let told = format_compact!(
            "cannot compute with {}: arithmetic is fn<'a: Number + Singleton>(x: \
             'a, y: 'a) -> 'a — both operands must be one numeric type{}",
            op.token(),
            arith_advice(env, lt, rt)
        );
        Told::over(e, &told)
    };
    // a declared variable computed with itself, or with a type nothing has
    // decided, is told every bound it lacks
    let needs = [Type::Primitive(Typ::number()), Type::Bound(Bound::Singleton)];
    let open_or_rigid = |t: &Type| match t {
        Type::Rigid(r) => Some(Some(r.clone())),
        Type::TVar(tv) => match tv.binding() {
            Some(Type::Rigid(ref r)) => Some(Some(r.clone())),
            Some(_) => None,
            None => Some(None),
        },
        _ => None,
    };
    if let (Some(l), Some(r)) = (open_or_rigid(lt), open_or_rigid(rt)) {
        for r in [l, r].into_iter().flatten() {
            if let Some(lacks) = r.undeclared_needs(env, &needs)? {
                return Err(told(anyhow::anyhow!("{lacks}")));
            }
        }
    }
    // CR claude for claude: [bug/medium] A declared variable beside a decided type is
    // refused here with advice that cannot work. `|x: 'a| x + 1` says to add Singleton
    // to the bound of 'a; with Singleton, or the `Number + Singleton` the message
    // quotes, it is refused again, `['a, i64] must be one type`, with no remedy, and no
    // bound passes. What passes is `|x: i64|` or an untyped parameter: say that where
    // one operand is a declared variable and the other a decided type. `==` and `<`
    // advise `Discernible` and `Ordered` and then refuse through `incomparable`
    // (bounds/fix.rs), whose `the two are never equal` is untrue of a variable a call
    // may pick as i64; there a bound at the other operand's type passes (`'a: i64`,
    // `'a: Number` for `<`), and nothing says so. probe:
    // design/review-2026-12-26/repro/x-diagnostics-bound-advice-dead-end.sh
    // (x-diagnostics-08)
    let t = same_by_bounds(env, lt, rt, Bound::Singleton).map_err(told)?;
    // the operands are one type here: one that holds no number is named
    Type::Primitive(Typ::number()).check_contains(env, &t).map_err(|e| {
        let one = match bounds::standing(&t) {
            Type::Set(_)
            | Type::TVar(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Bottom
            | Type::Any => {
                return told(e);
            }
            Type::Primitive(p) if p.len() != 1 => return told(e),
            one => one,
        };
        let join = match &one {
            Type::Primitive(p) if *p == Typ::String => {
                " (to join strings, interpolate: \"[a][b]\")"
            }
            _ => "",
        };
        let told = crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
            format_compact!(
                "cannot compute {one} {} {one}: arithmetic takes numbers{join}",
                op.token()
            )
        });
        Told::over(e, &told)
    })?;
    match checked {
        true => out.check_contains(env, &bounds::union_of([t, ARITH_ERR.clone()])),
        false => out.check_contains(env, &t),
    }
}

macro_rules! arith_op {
    ($name:ident, $checked:tt, $base:ident) => {
        binary_node!($name, Type::empty_tvar(), settles: true, {
            arith_emit_clif!($checked, $base);

            fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
                let (l, r, trig, tag) = gated_operands!(self, ctx);
                let v = l.with_value(|lv| {
                    r.with_value(|rv| {
                        arith(ArithOp::$base, $checked, lv.clone(), rv.clone())
                    })
                });
                match v {
                    Value::Error(e) if !$checked => {
                        if trig {
                            let site = diagnostic_site(&self.spec);
                            report_failure!(&format_compact!(
                                "arith error {site} {}",
                                crate::typ::Naked(&e)
                            ));
                        }
                        self.resident.set_bottom_as(tag)
                    }
                    v => self.resident.set(TagValue::tagged(v, tag)),
                }
            }

        });

        impl $name {
            fn typecheck_own(&mut self, ctx: &mut CompileCtx) -> Result<()> {
                let (lt, rt) = (self.lhs.typ(), self.rhs.typ());
                wrap!(
                    self,
                    arith_rule(
                        &ctx.env,
                        crate::expr::BinOp::$name,
                        lt,
                        rt,
                        &self.typ
                    )
                )?;
                Ok(())
            }
        }
    };
}

arith_op!(Add, false, Add);
arith_op!(Sub, false, Sub);
arith_op!(Mul, false, Mul);
arith_op!(Div, false, Div);
arith_op!(Mod, false, Mod);
arith_op!(CheckedAdd, true, Add);
arith_op!(CheckedSub, true, Sub);
arith_op!(CheckedMul, true, Mul);
arith_op!(CheckedDiv, true, Div);
arith_op!(CheckedMod, true, Mod);
