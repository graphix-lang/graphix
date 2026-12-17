use super::{
    ArgMap, CallSite, Callee, Feeds, ImagedRefs, QuietAtRoot, carried_out,
    defaults::{Expanded, first_expansion, same_type_strict},
    escape::WALK_STEPS,
    publish_production,
};
use crate::{
    ApplyView, CFlag, Gc, GcSlice, LambdaId, LambdaInstanceId, Node, NodeView, Notify,
    Scope, Tag, TagValue, View,
    expr::{Expr, ExprId},
    image,
    node::pattern::StructPatternNode,
    typ::{FnArgKind, FnArgType, FnType, TVar, Type, tvar::StandingEnds},
};
use anyhow::Result;
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use netidx_core::pack::PackError;
use netidx_value::{Typ, Value};
use nohash::IntMap;
use std::sync::OnceLock;
use triomphe::Arc as TArc;

// A call's escape checks walk the argument's shared nodes once:
// `carried_out` over a 24-deep shared tuple holding a cell.
#[test]
fn carried_out_walks_a_shared_node_once() {
    let mut t = Type::Tuple(GcSlice::from_iter([
        Type::empty_tvar(),
        Type::Primitive(Typ::I64.into()),
    ]));
    for _ in 0..24 {
        t = Type::Tuple(GcSlice::from_iter([t.clone(), t.clone()]));
    }
    WALK_STEPS.with(|n| n.set(0));
    assert!(carried_out(&[], &t).is_none());
    assert!(WALK_STEPS.with(|n| n.get()) <= 2 * (2 * 25 + 2));
}

#[test]
fn first_expansion_distinguishes_distinct_open_cells() {
    let a = Type::TVar(TVar::empty_named(literal!("a")));
    let b = Type::TVar(TVar::empty_named(literal!("b")));
    let mut seen: Expanded = IntMap::default();
    let mut ends = StandingEnds::default();
    let pa: GcSlice<Type> = GcSlice::from_iter([a.clone()]);
    let pb: GcSlice<Type> = GcSlice::from_iter([b.clone()]);
    let def = crate::typ::TypeDefId::new();
    assert!(first_expansion(&mut seen, def, &pa, &mut ends));
    assert!(first_expansion(&mut seen, def, &pb, &mut ends));
    assert!(!first_expansion(&mut seen, def, &pa, &mut ends));
    assert!(!first_expansion(&mut seen, def, &pb, &mut ends));
    assert!(!same_type_strict(&a, &b, &mut ends));
    assert!(same_type_strict(&a, &a, &mut ends));
}

#[test]
fn clear_prepared_bind_releases_dynamic_bind_holds() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let flag = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "flag",
            Type::Primitive(Typ::Bool.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let compile_stmts = |state: &mut crate::ExecState,
                         src: ArcStr|
     -> Result<Vec<Node>> {
        let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
        let exprs = crate::expr::parser::parse(ori)?;
        let mut out = Vec::new();
        for e in exprs.iter() {
            out.push(crate::compile(
                &mut state.view(),
                CFlag::FusionDisabled.into(),
                &Scope::root(),
                e.clone(),
            )?);
        }
        Ok(out)
    };
    let mut nodes = compile_stmts(
        &mut state,
        literal!(
            "let h = |x: i64| x + 1; \
             let call_g = |g: fn(i64) -> i64| g(1); \
             let ignore_g = |_: fn(i64) -> i64| 0; \
             let d = select flag { true => call_g, false => ignore_g }; \
             d(h)"
        ),
    )?;
    // Cycle 0: `flag = true`, `d(h)` binds `call_g`, placing a dynamic bind hold on `h`.
    {
        let mut ctx = state.view();
        ctx.deliver(flag, TagValue::fired(Value::Bool(true)), Notify::Walk);
        ctx.under(View::Birth, |ctx| {
            let mut last = Value::Null;
            for n in &mut nodes {
                last = n.update(ctx).value_cloned();
            }
            assert_eq!(last, Value::I64(2));
        });
    }
    // Cycle 1: `flag = false`, `d(h)` rebinds to `ignore_g`, releasing `h`'s bind hold.
    {
        let mut ctx = state.view();
        ctx.event.variables.clear();
        ctx.deliver(flag, TagValue::fired(Value::Bool(false)), Notify::Walk);
        let mut last = Value::Null;
        for n in &mut nodes {
            last = n.update(&mut ctx).value_cloned();
        }
        assert_eq!(last, Value::I64(0));
    }
    // A later input writing `h <- ...` must succeed now that `d(h)` no longer calls `h`.
    let _rebind = compile_stmts(&mut state, literal!("h <- |x: i64| x + 2"))?;
    Ok(())
}

#[test]
fn deselected_recursive_edge_sleep_clears_bound_state() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let n_var = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "n_var",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let src = literal!(
        "{ \
            let rec f = |k: i64| -> i64 { \
                let g = |#d: i64 = 1, m: i64| -> i64 select m { 0 => d, _ => f(m - 1) }; \
                select k { 0 => 0, m => g(m - 1) } \
            }; \
            f(n_var) \
        }"
    );
    let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
    let exprs = crate::expr::parser::parse(ori)?;
    let mut root = crate::compile(
        &mut state.view(),
        CFlag::FusionDisabled.into(),
        &scope,
        exprs[0].clone(),
    )?;
    // Cycle 0: `n_var = 2` enters the `m => g(m - 1)` arm and runs `g`.
    {
        let mut ctx = state.view();
        ctx.deliver(n_var, TagValue::fired(Value::I64(2)), Notify::Walk);
        ctx.under(View::Birth, |ctx| {
            let tv = root.update(ctx);
            assert_eq!(tv.value_cloned(), Value::I64(0));
        });
    }
    // Cycle 1: `n_var = 0` deselects `m => g(m - 1)` and tears down the recursive edge.
    {
        let mut ctx = state.view();
        ctx.deliver(n_var, TagValue::fired(Value::I64(0)), Notify::Walk);
        let tv = root.update(&mut ctx);
        assert_eq!(tv.value_cloned(), Value::I64(0));
    }

    fn check_recursive_sites(node: &Node) -> usize {
        let mut found = 0;
        if let NodeView::CallSite(site) = node.view() {
            if site.is_recursive_edge() {
                assert!(
                    matches!(site.callee, Callee::DynamicUnbound),
                    "recursive edge should be DynamicUnbound after deselected sleep"
                );
                assert!(
                    site.arg_refs.is_empty(),
                    "arg_refs not cleared on deselected recursive sleep"
                );
                assert!(
                    !site.args.values().any(|a| a.stage.is_default()),
                    "default ArgStage::Running args not cleared on deselected recursive sleep"
                );
                assert!(
                    site.absent.is_none(),
                    "absent not cleared on deselected recursive sleep"
                );
                assert!(
                    site.load_watch.is_none(),
                    "load_watch not cleared on deselected recursive sleep"
                );
                assert!(
                    !site.shares_instance(),
                    "static_target left behind making shares_instance() true"
                );
                assert!(
                    site.static_holds.is_empty(),
                    "static_holds not cleared on deselected recursive sleep"
                );
                found += 1;
            }
            if let Some(ApplyView::Lambda(g)) = site.callee.apply().map(|a| a.view()) {
                found += check_recursive_sites(g.body());
            }
        }
        node.for_each_child(&mut |c| {
            found += check_recursive_sites(c);
        });
        found
    }

    let checked = check_recursive_sites(&root);
    assert!(checked > 0, "expected at least one recursive CallSite");
    Ok(())
}

#[test]
fn resolve_trait_call_records_static_hold_on_impl_method() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let src = literal!(
        "trait T { val get: fn(self) -> i64 }; \
         impl T for i64 { let get = |x| x + 1 }; \
         T::get(1)"
    );
    let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
    let exprs = crate::expr::parser::parse(ori)?;
    let mut nodes = Vec::new();
    for e in exprs.iter() {
        nodes.push(crate::compile(
            &mut state.view(),
            CFlag::FusionDisabled.into(),
            &scope,
            e.clone(),
        )?);
    }
    let trait_id = state
        .cx
        .env
        .lookup_trait(&scope.lexical, &crate::expr::ModPath::from(["T"]))?
        .expect("trait T registered");
    let im = state
        .cx
        .env
        .find_impl(trait_id, &Type::Primitive(Typ::I64.into()))?
        .expect("impl T for i64 registered");
    let method_bind = *im.methods.get("get").expect("method get registered");
    assert!(
        state.cx.static_callees.held(method_bind).is_some(),
        "expected resolve_trait_call to record a static hold on impl method bind"
    );
    assert!(
        state.cx.mark_connect_target(method_bind).is_err(),
        "expected static hold on impl method bind to refuse a later connect target"
    );
    fn has_hold(node: &Node) -> bool {
        let mut found = matches!(
            node.view(),
            NodeView::CallSite(site) if !site.static_holds.is_empty()
        );
        node.for_each_child(&mut |c| {
            found |= has_hold(c);
        });
        found
    }
    assert!(nodes.iter().any(has_hold), "expected trait CallSite to own its static hold");
    Ok(())
}

#[test]
fn materialize_arity_mismatch_drops_decoder_lock_before_delete() -> Result<()> {
    use crate::{
        image::{EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
        node::{Nop, lambda::SelfCall},
    };
    use netidx_core::pack::Pack;

    let mut state = crate::rt::GXRt::new_state()?;
    let inst_id = LambdaInstanceId::new();
    let one_arg_fn = FnType {
        args: GcSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: None },
            typ: Type::Bottom,
        }]),
        ..FnType::default()
    };
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    let inst_at = EncodeImage::with(&mut enc, || -> Result<u64, PackError> {
        let at = buf.len() as u64;
        LambdaId::new().encode(&mut buf)?;
        inst_id.encode(&mut buf)?;
        image::slice_encode(&[StructPatternNode::Ignore], &mut buf)?;
        Gc::new(one_arg_fn.clone()).encode(&mut buf)?;
        Nop::new(Type::Bottom).image_encode(&mut buf)?;
        Option::<SelfCall>::None.encode(&mut buf)?;
        image::lexical_encode(&crate::env::Lexical::default(), &mut buf)?;
        Ok(at)
    })
    .expect("encode instance");
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared =
        ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
    {
        let mut dec = shared.lock();
        dec.ext::<image::Restored>().instances.insert(inst_id, inst_at);
        dec.commit();
    }
    let _ = state.view().image_decoder.set(shared.clone());

    let spec = TArc::new(Expr::new(
        crate::expr::ExprKind::Constant(Value::Null),
        Default::default(),
    ));
    let mut site = CallSite::unbound(
        spec,
        Some(FnType::default()),
        Type::Bottom,
        Nop::new(Type::Bottom),
        ArgMap::default(),
        Scope::root(),
        BitFlags::empty(),
        ExprId::new(),
    );
    let refs = ImagedRefs {
        table: shared.lock().ext::<image::Restored>().instance_refs.clone(),
        flat: OnceLock::new(),
    };
    let reader = state.view().reader(ExprId::new());
    site.callee = Callee::Imaged {
        instance: inst_id,
        first_update: true,
        refs,
        reader,
        held: false,
    };
    let err = site
        .materialize(&mut state.view())
        .expect_err("arity mismatch must fail materialize cleanly");
    assert!(err.to_string().contains("arity"), "got: {err}");
    // Shared decoder mutex must remain unlocked after failed materialize.
    assert!(shared.try_lock().is_some(), "decoder lock leaked");
    Ok(())
}

#[test]
fn deselected_sleep_preserves_unrun_static_recursive_edge() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let outer = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "outer",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let inner = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "inner",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    let src = literal!(
        "{ \
            let rec a = |k: i64| -> i64 { \
                let b = |m: i64| -> i64 select m { 0 => 42, _ => a(m - 1) }; \
                select outer { 0 => 0, _ => select inner { 0 => 0, _ => b(k) } } \
            }; \
            a(0) \
        }"
    );
    let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
    let exprs = crate::expr::parser::parse(ori)?;
    let mut root = crate::compile(
        &mut state.view(),
        CFlag::FusionDisabled.into(),
        &scope,
        exprs[0].clone(),
    )?;
    // Cycle 0: `outer = 1`, `inner = 0` so `b(k)` is never dispatched.
    {
        let mut ctx = state.view();
        ctx.deliver(outer, TagValue::fired(Value::I64(1)), Notify::Walk);
        ctx.deliver(inner, TagValue::fired(Value::I64(0)), Notify::Walk);
        ctx.under(View::Birth, |ctx| {
            assert_eq!(root.update(ctx).value_cloned(), Value::I64(0));
        });
    }
    // Cycle 1: `outer = 0` deselects the outer arm while `b(k)` is still unrun.
    {
        let mut ctx = state.view();
        ctx.deliver(outer, TagValue::fired(Value::I64(0)), Notify::Walk);
        assert_eq!(root.update(&mut ctx).value_cloned(), Value::I64(0));
    }
    fn find_unrun_rec_static(n: &Node) -> bool {
        let mut found = matches!(
            n.view(),
            NodeView::CallSite(site)
                if site.is_recursive_edge()
                    && matches!(site.callee, Callee::Static { first_update: true, .. })
        );
        n.for_each_child(&mut |c| found |= find_unrun_rec_static(c));
        if let NodeView::CallSite(site) = n.view()
            && let Some(ApplyView::Lambda(g)) = site.callee.apply().map(|a| a.view())
        {
            found |= find_unrun_rec_static(g.body());
        }
        found
    }
    assert!(
        find_unrun_rec_static(&root),
        "unrun static recursive edge must survive deselected arm sleep"
    );
    Ok(())
}

#[test]
fn publish_production_preserves_written_formal_on_wake() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let id = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "p",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    state.cx.mark_connect_target(id)?;
    let pat = StructPatternNode::Bind(id);
    {
        let mut ctx = state.view();
        ctx.deliver(id, TagValue::fired(Value::from(99i64)), Notify::Walk);
        ctx.event.variables.remove(&id);
        ctx.event.view = View::Wake;
        publish_production(
            &mut ctx,
            Feeds::Pattern(&pat),
            &TagValue::tagged(Value::from(1i64), Tag::STALE),
            QuietAtRoot::Stand,
        );
        let stored = ctx.rt.store_get(&id).map(|(tv, _)| tv.value_cloned());
        assert_eq!(
            stored,
            Some(Value::from(99i64)),
            "quiet wake refresh must not overwrite written formal's stored value"
        );
        ctx.event.view = View::Step;
        publish_production(
            &mut ctx,
            Feeds::Pattern(&pat),
            &TagValue::tagged(Value::from(1i64), Tag::STALE),
            QuietAtRoot::Stand,
        );
        let reset = ctx.rt.store_get(&id).map(|(tv, _)| tv.value_cloned());
        assert_eq!(
            reset,
            Some(Value::from(1i64)),
            "step rebirth must reset written formal to initializer value"
        );
    }
    Ok(())
}
