use super::*;
use crate::{Notify, View, node::prune::Prune};
use arcstr::literal;

#[test]
fn untaken_arm_stays_dormant_and_does_not_mark_enclosing_boundary() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let flag = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "flag",
            Type::Primitive(netidx_value::Typ::Bool.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let tick = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "tick",
            Type::Primitive(netidx_value::Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let spec = crate::expr::parser::parse_one(&literal!(
        "select flag { true => tick, false => 0 }"
    ))?;
    let mut wrapped = crate::typ::bounds::scoped(|| {
        Prune::compile(&mut state.cx, |ctx| {
            crate::compiler::compile(ctx, BitFlags::empty(), spec, &scope, ExprId::new())
        })
    })?;
    let outer = wrapped.as_prune().expect("outer prune").boundary_ref().clone();
    let (arm0, arm1) = match wrapped.as_prune().unwrap().child().view() {
        NodeView::Select(sel) => (
            arm_boundary(&sel.arms[0]).unwrap().clone(),
            arm_boundary(&sel.arms[1]).unwrap().clone(),
        ),
        _ => panic!("expected Select"),
    };
    let mut ctx = state.view();
    ctx.apply_deferred();
    ctx.deliver(flag, TagValue::fired(Value::Bool(false)), Notify::Walk);
    ctx.deliver(tick, TagValue::fired(Value::I64(1)), Notify::Walk);
    ctx.under(View::Birth, |ctx| {
        let tv = wrapped.update(ctx);
        assert_eq!(tv.value_cloned(), Value::I64(0));
    });
    // Untaken arm 0 is dormant: marking it must not climb to `outer`.
    arm0.mark(10);
    assert!(arm0.marked(10));
    assert!(!outer.marked(10));
    // Active arm 1 climbs to `outer`.
    arm1.mark(11);
    assert!(outer.marked(11));
    // Switching to arm 0 makes arm 0 active and arm 1 dormant.
    ctx.deliver(flag, TagValue::fired(Value::Bool(true)), Notify::Walk);
    ctx.under(View::Cycle, |ctx| {
        let tv = wrapped.update(ctx);
        assert_eq!(tv.value_cloned(), Value::I64(1));
    });
    arm1.mark(12);
    assert!(arm1.marked(12));
    assert!(!outer.marked(12));
    arm0.mark(13);
    assert!(outer.marked(13));
    Ok(())
}

#[test]
fn sequential_guard_sleeps_below_claiming_arm_and_resumes_on_fallthrough() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let x = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "x",
            Type::Primitive(netidx_value::Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let spec = crate::expr::parser::parse_one(&literal!(
        "select x { 0 => 10, n if n > 1 => n * 2, _ => 99 }"
    ))?;
    let mut node = {
        let _level = crate::typ::tvar::AtLevel::enter(crate::typ::tvar::Level::TOP);
        let _bounds = crate::typ::bounds::Check::begin();
        let mut node = crate::compiler::compile(
            &mut state.cx,
            BitFlags::empty(),
            spec,
            &scope,
            ExprId::new(),
        )?;
        node.typecheck0(&mut state.cx)?;
        crate::typ::bounds::end(&state.cx.env)?;
        let mut memo = crate::typ::ZonkMemo::input_end();
        node.zonk(&mut memo);
        node
    };
    node.typecheck1(&mut state.cx)?;
    let mut ctx = state.view();
    ctx.apply_deferred();

    // Arm 0 claims x = 0: arm 1's guard must not run (`guard_ran(1) == false`).
    ctx.deliver(x, TagValue::fired(Value::I64(0)), Notify::Walk);
    ctx.under(View::Birth, |ctx| {
        let tv = node.update(ctx);
        assert_eq!(tv.value_cloned(), Value::I64(10));
    });
    let ran_on_zero = match node.view() {
        NodeView::Select(sel) => sel.arm_facts.as_ref().unwrap().guard_ran.get(1),
        _ => panic!("expected Select"),
    };
    assert!(!ran_on_zero, "arm 1 guard must stay asleep while arm 0 claims x = 0");

    // Falling through to arm 1 runs its guard and takes arm 1.
    ctx.deliver(x, TagValue::fired(Value::I64(5)), Notify::Walk);
    ctx.under(View::Cycle, |ctx| {
        let tv = node.update(ctx);
        assert_eq!(tv.value_cloned(), Value::I64(10));
    });
    let ran_on_five = match node.view() {
        NodeView::Select(sel) => sel.arm_facts.as_ref().unwrap().guard_ran.get(1),
        _ => panic!("expected Select"),
    };
    assert!(ran_on_five, "arm 1 guard must run when chain reaches arm 1");

    // Returning to arm 0 sleeps arm 1's guard again.
    ctx.deliver(x, TagValue::fired(Value::I64(0)), Notify::Walk);
    ctx.under(View::Cycle, |ctx| {
        let tv = node.update(ctx);
        assert_eq!(tv.value_cloned(), Value::I64(10));
    });
    let ran_back_zero = match node.view() {
        NodeView::Select(sel) => sel.arm_facts.as_ref().unwrap().guard_ran.get(1),
        _ => panic!("expected Select"),
    };
    assert!(!ran_back_zero, "arm 1 guard must sleep when arm 0 claims x = 0 again");
    Ok(())
}
