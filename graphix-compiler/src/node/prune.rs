//! A boundary of walk pruning (`design/walk_pruning.md`): a statement,
//! an instance body or a select arm, which rides its resident in a cycle
//! that delivered nothing its subtree reads. Transparent to every
//! analysis: its view, children, spec and type are its child's.

use crate::{
    CompileCtx, ExecCtx, Node, NodeView, PruneMode, Refs, TagValue, Update, View, branch,
    expr::Expr,
    fusion::emit::{BodyCx, CompiledExpr},
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    node::lambda::InstanceTypes,
    prune::BoundaryRef,
    typ::Type,
};
use anyhow::Result;
use graphix_types::BindId;
use netidx_core::pack::PackError;
use poolshark::local::LPooled;

#[derive(Debug)]
pub struct Prune {
    boundary: BoundaryRef,
    child: Node,
    /// What a cycle that skips the boundary rides.
    resident: TagValue,
    /// Walked at least once: until then nothing stands to ride.
    walked: bool,
}

impl Prune {
    /// `child`, compiled by `f` inside a new boundary within the current one.
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        f: impl FnOnce(&mut CompileCtx) -> Result<Node>,
    ) -> Result<Node> {
        let boundary = Self::boundary(ctx);
        let child = ctx.in_boundary(Some(&boundary), f)?;
        Ok(Self::wrap(boundary, child))
    }

    /// A new boundary inside the current one.
    pub(crate) fn boundary(ctx: &CompileCtx) -> BoundaryRef {
        BoundaryRef::new(ctx.boundary.clone())
    }

    /// `child`, compiled inside `boundary`.
    pub(crate) fn wrap(boundary: BoundaryRef, child: Node) -> Node {
        Node::new(Self { boundary, child, resident: TagValue::phantom(), walked: false })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let boundary = BoundaryRef::new(ctx.boundary.clone());
        let child = ctx.in_boundary(Some(&boundary), |ctx| decode_node(ctx, buf))?;
        Ok(Self::wrap(boundary, child))
    }

    /// Fuse the child, as a region or by its parts, inside the boundary.
    pub(crate) fn fuse_child(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        ctx.in_boundary(Some(&self.boundary), |ctx| {
            crate::fusion::fuse(&mut self.child, ctx)
        })
    }

    pub(crate) fn child(&self) -> &Node {
        &self.child
    }

    pub(crate) fn boundary_ref(&self) -> &BoundaryRef {
        &self.boundary
    }

    pub(crate) fn child_mut(&mut self) -> &mut Node {
        &mut self.child
    }

    pub(crate) fn can_skip(&self, ctx: &ExecCtx<'_>) -> bool {
        ctx.prune != PruneMode::Off
            && self.walked
            && ctx.event.view == View::Cycle
            && !ctx.rt.dirty(&self.boundary)
    }

    pub(crate) fn visit(&self, ctx: &ExecCtx<'_>) {
        self.boundary.visit(ctx.rt.cycle());
    }

    /// Whether `post` matches `pre` as a quiet standing entry (no fire,
    /// no move, same bottomness and value).
    fn matches_standing(pre: Option<&TagValue>, post: Option<&TagValue>) -> bool {
        match (pre, post) {
            (None, None) => true,
            (Some(s), Some(p)) => {
                !p.tag().triggers()
                    && !p.tag().moved()
                    && s.tag().is_bottom() == p.tag().is_bottom()
                    && (p.tag().is_bottom() || s.with_value(|a| p.with_value(|b| a == b)))
            }
            _ => false,
        }
    }

    /// Whether a store delta left the entry unchanged: either an exact
    /// save/restore (such as `PatternNode::retract` putting back a prior
    /// cycle's entry verbatim) or a quiet standing rewrite of the same value.
    fn store_unchanged(
        pre: Option<&(TagValue, branch::Stamp)>,
        post: Option<&(TagValue, branch::Stamp)>,
    ) -> bool {
        match (pre, post) {
            (None, None) => true,
            (Some((s, sc)), Some((p, pc))) => {
                let same_val = s.tag().is_bottom() == p.tag().is_bottom()
                    && (p.tag().is_bottom()
                        || s.with_value(|a| p.with_value(|b| a == b)));
                same_val
                    && ((s.tag() == p.tag() && sc == pc)
                        || (!p.tag().triggers() && !p.tag().moved()))
            }
            _ => false,
        }
    }

    /// The walk of `child`, which pruning would have skipped: it must
    /// deliver the ridden `resident`, change no store or reference-path
    /// entry, publish nothing beyond what stood, and queue no effect.
    pub(crate) fn audit(
        child: &mut Node,
        ctx: &mut ExecCtx<'_>,
        resident: &TagValue,
    ) -> TagValue {
        let mut expected = resident.clone();
        expected.ride();
        if ctx.control.interrupted() {
            return expected;
        }
        let (tv, audit) = branch::alone_audited(ctx, |ctx| child.update(ctx).clone());
        if ctx.control.interrupted() {
            return expected;
        }
        let published: LPooled<Vec<(BindId, TagValue)>> = audit
            .own
            .iter()
            .filter(|(_, post, pre)| !Self::matches_standing(pre.as_ref(), Some(post)))
            .map(|(id, post, _)| (*id, post.clone()))
            .collect();
        let store: LPooled<Vec<(BindId, Option<TagValue>)>> = audit
            .store_deltas
            .iter()
            .filter(|(_, pre, post)| !Self::store_unchanged(pre.as_ref(), post.as_ref()))
            .map(|(id, _, post)| (*id, post.as_ref().map(|(p, _)| p.clone())))
            .collect();
        let quiet = !tv.tag().triggers()
            && tv.tag().moved() == expected.tag().moved()
            && tv.tag().is_bottom() == expected.tag().is_bottom()
            && (tv.tag().is_bottom()
                || tv.with_value(|a| expected.with_value(|b| a == b)));
        if !quiet
            || !published.is_empty()
            || !store.is_empty()
            || !audit.paths_changed.is_empty()
            || !audit.effects.is_empty()
        {
            panic!(
                "GRAPHIX_PRUNE=audit: a boundary nothing marked changed in a cycle: \
                 {:?} -> {:?}, published {:?}, store {:?}, paths {:?}, queued {:?}, at {} `{}`",
                expected,
                tv,
                published,
                store,
                audit.paths_changed,
                audit.effects,
                child.spec().pos,
                child.spec()
            )
        }
        tv
    }
}

impl Update for Prune {
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.visit(ctx);
        let skip = self.can_skip(ctx);
        let Self { boundary, child, resident, walked } = self;
        if skip {
            if ctx.prune == PruneMode::Audit {
                let tv = ctx
                    .in_boundary(Some(boundary), |ctx| Self::audit(child, ctx, resident));
                return resident.set(tv);
            }
            ctx.control.note_boundary(false);
            return resident.ride();
        }
        *walked = true;
        ctx.control.note_boundary(true);
        let tv = ctx.in_boundary(Some(boundary), |ctx| child.update(ctx).clone());
        if ctx.control.interrupted() {
            return resident.ride();
        }
        resident.set(tv)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.child.for_each_child(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.child.for_each_child_mut(f)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.in_boundary(Some(&self.boundary), |ctx| self.child.delete(ctx))
    }

    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.in_boundary(Some(&self.boundary), |ctx| self.child.unregister(ctx))
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.walked = false;
        ctx.in_boundary(Some(&self.boundary), |ctx| self.child.sleep(ctx))
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        ctx.in_boundary(Some(&self.boundary), |ctx| self.child.typecheck0(ctx))
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        ctx.in_boundary(Some(&self.boundary), |ctx| {
            self.child.typecheck0_instance(ctx, types)
        })
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        ctx.in_boundary(Some(&self.boundary), |ctx| self.child.typecheck1(ctx))
    }

    fn typ(&self) -> &Type {
        self.child.typ()
    }

    fn refs(&self, refs: &mut Refs) {
        self.child.refs(refs)
    }

    fn spec(&self) -> &Expr {
        self.child.spec()
    }

    fn view(&self) -> NodeView<'_> {
        self.child.view()
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Prune, buf);
        self.child.image_encode(buf)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.child.emit_clif(cx)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // reached through `descend`, which tries no region here
        ctx.in_boundary(Some(&self.boundary), |ctx| {
            crate::fusion::descend(&mut self.child, ctx)
        })?;
        Ok(None)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        Notify, Tag,
        node::place::{Path, RefPath},
    };
    use netidx_value::Value;
    use std::fmt;

    struct ProbeNode {
        spec: Expr,
        typ: Type,
        resident: TagValue,
        action: Box<dyn FnMut(&mut ExecCtx<'_>) -> TagValue + Send + Sync>,
    }

    impl fmt::Debug for ProbeNode {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.write_str("ProbeNode")
        }
    }

    impl Update for ProbeNode {
        fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
            let tv = (self.action)(ctx);
            self.resident.set(tv)
        }

        fn for_each_child<'a>(&'a self, _: &mut dyn FnMut(&'a Node)) {}
        fn for_each_child_mut(&mut self, _: &mut dyn FnMut(&mut Node)) {}
        fn typ(&self) -> &Type {
            &self.typ
        }
        fn spec(&self) -> &Expr {
            &self.spec
        }
        fn view(&self) -> NodeView<'_> {
            unreachable!("ProbeNode::view")
        }
    }

    fn probe(
        action: impl FnMut(&mut ExecCtx<'_>) -> TagValue + Send + Sync + 'static,
    ) -> Node {
        Node::new(ProbeNode {
            spec: Expr::new(
                crate::expr::ExprKind::Constant(Value::Null),
                Default::default(),
            ),
            typ: Type::BOTTOM.clone(),
            resident: TagValue::phantom(),
            action: Box::new(action),
        })
    }

    #[test]
    #[should_panic(expected = "GRAPHIX_PRUNE=audit")]
    fn audit_catches_quiet_deliver_changing_binding() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let id = BindId::new();
        let mut ctx = state.view();
        ctx.rt.store_insert(id, TagValue::fired(Value::I64(11)));
        let mut child = probe(move |ctx| {
            ctx.deliver(id, TagValue::stale(Value::I64(2010)), Notify::Walk);
            TagValue::stale(Value::Null)
        });
        let resident = TagValue::stale(Value::Null);
        Prune::audit(&mut child, &mut ctx, &resident);
    }

    #[test]
    #[should_panic(expected = "GRAPHIX_PRUNE=audit")]
    fn audit_catches_store_only_write() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let id = BindId::new();
        let mut ctx = state.view();
        ctx.rt.store_insert(id, TagValue::fired(Value::I64(1)));
        let mut child = probe(move |ctx| {
            ctx.rt.store_insert(id, TagValue::stale(Value::I64(2)));
            TagValue::stale(Value::Null)
        });
        let resident = TagValue::stale(Value::Null);
        Prune::audit(&mut child, &mut ctx, &resident);
    }

    #[test]
    #[should_panic(expected = "GRAPHIX_PRUNE=audit")]
    fn audit_catches_ref_path_change() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let cell = BindId::new();
        let root = BindId::new();
        let mut ctx = state.view();
        let mut child = probe(move |ctx| {
            ctx.rt.set_ref_path(cell, RefPath::At(root, Path::default()));
            TagValue::stale(Value::Null)
        });
        let resident = TagValue::stale(Value::Null);
        Prune::audit(&mut child, &mut ctx, &resident);
    }

    #[test]
    #[should_panic(expected = "GRAPHIX_PRUNE=audit")]
    fn audit_catches_moved_production() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let mut ctx = state.view();
        let mut child = probe(|_| TagValue::tagged(Value::I64(5), Tag::MOVED));
        let resident = TagValue::stale(Value::I64(5));
        Prune::audit(&mut child, &mut ctx, &resident);
    }

    #[test]
    fn audit_accepts_quiet_deliver_matching_standing_store() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let id = BindId::new();
        let mut ctx = state.view();
        ctx.rt.store_insert(id, TagValue::fired(Value::I64(7)));
        let mut child = probe(move |ctx| {
            ctx.deliver(id, TagValue::stale(Value::I64(7)), Notify::Walk);
            TagValue::stale(Value::I64(7))
        });
        let resident = TagValue::fired(Value::I64(7));
        let tv = Prune::audit(&mut child, &mut ctx, &resident);
        assert_eq!(tv.value(), Value::I64(7));
    }

    #[test]
    fn audit_accepts_tentative_retract_restoring_prior_store_entry() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let id = BindId::new();
        let mut ctx = state.view();
        ctx.rt.store_insert(id, TagValue::fired(Value::I64(7)));
        let mut child = probe(move |ctx| {
            let prev = ctx.rt.store_get(&id).cloned();
            ctx.rt.store_insert(id, TagValue::stale(Value::I64(8)));
            ctx.rt.store_put(id, prev);
            TagValue::stale(Value::Null)
        });
        let resident = TagValue::stale(Value::Null);
        let tv = Prune::audit(&mut child, &mut ctx, &resident);
        assert_eq!(tv.value(), Value::Null);
    }
}
