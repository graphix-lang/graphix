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
    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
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
        spec: Expr::new(crate::expr::ExprKind::Constant(Value::Null), Default::default()),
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
