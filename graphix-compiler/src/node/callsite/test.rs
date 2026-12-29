use super::{ArgMap, CallNode, CallSite, Callee, Capped, ImagedRefs};
use crate::{
    ApplyView, CFlag, LambdaId, LambdaInstanceId, Node, NodeView, Notify, Scope,
    TagValue, TypArc, TypSlice, View,
    expr::{Expr, ExprId},
    image,
    node::pattern::StructPatternNode,
    typ::{FnArgKind, FnArgType, FnType, Type},
};
use anyhow::Result;
use arcstr::literal;
use enumflags2::BitFlags;
use netidx_core::pack::PackError;
use netidx_value::{Typ, Value};
use std::sync::OnceLock;
use triomphe::Arc as TArc;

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
                    site.resolved_callees.is_empty(),
                    "resolved_callees not cleared on deselected recursive sleep"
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
fn resolve_trait_call_records_resolved_callee_on_impl_method() -> Result<()> {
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
    fn has_callee(node: &Node, id: crate::BindId) -> bool {
        let mut found = matches!(
            node.view(),
            NodeView::CallSite(site) if site.resolved_callees.contains(&id)
        );
        node.for_each_child(&mut |c| {
            found |= has_callee(c, id);
        });
        found
    }
    assert!(
        nodes.iter().any(|n| has_callee(n, method_bind)),
        "expected trait CallSite to record its resolved impl method callee"
    );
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
        args: TypSlice::from_iter([FnArgType {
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
        TypArc::new(one_arg_fn.clone()).encode(&mut buf)?;
        Nop::new(Type::Bottom).image_encode(&mut buf)?;
        Option::<SelfCall>::None.encode(&mut buf)?;
        image::lexical_encode(&crate::env::Lexical::default(), &mut buf)?;
        Option::<crate::BindId>::None.encode(&mut buf)?;
        Option::<(crate::BindId, ExprId)>::None.encode(&mut buf)?;
        image::slice_encode::<crate::BindId>(&[], &mut buf)?;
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
fn is_seq_pc_and_lambda_literal_recognize_entry_sampled_lambda() -> Result<()> {
    use super::{is_seq_pc, lambda_literal};
    use crate::expr::{BinOp, ExprKind, ModPath};

    assert!(is_seq_pc(&ModPath::from(["#seqpc0"])));
    assert!(is_seq_pc(&ModPath::from(["#seqpc42"])));
    assert!(!is_seq_pc(&ModPath::from(["m", "#seqpc42"])));
    assert!(!is_seq_pc(&ModPath::from(["#seqpc"])));
    assert!(!is_seq_pc(&ModPath::from(["#seqpc42_x"])));
    assert!(!is_seq_pc(&ModPath::from(["seqpc42"])));

    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    state.cx.env.bind_variable(
        &scope.lexical,
        "#seqpc42",
        Type::Primitive(Typ::I64.into()),
        Default::default(),
        crate::node::genn::SYNTHETIC.clone(),
    );
    state.cx.env.bind_variable(
        &scope.lexical,
        "k",
        Type::Primitive(Typ::I64.into()),
        Default::default(),
        crate::node::genn::SYNTHETIC.clone(),
    );
    let pos = Default::default();
    let lam = crate::expr::parser::parse_one("|x: i64| x + 1")?;
    let pc_ref = ExprKind::Ref { name: ModPath::from(["#seqpc42"]) }.to_expr(pos);
    let sampled = ExprKind::BinOp {
        op: BinOp::StrictSample,
        lhs: TArc::new(pc_ref),
        rhs: TArc::new(lam.clone()),
    }
    .to_expr(pos);
    let node = crate::node::compiler::compile(
        &mut state.cx,
        BitFlags::empty(),
        sampled,
        &scope,
        ExprId::new(),
    )?;
    assert!(
        lambda_literal(&node).is_some(),
        "lambda_literal must see through `#seqpc42 ~! |x| ..`"
    );

    let other_ref = ExprKind::Ref { name: ModPath::from(["k"]) }.to_expr(pos);
    let other_sampled = ExprKind::BinOp {
        op: BinOp::StrictSample,
        lhs: TArc::new(other_ref),
        rhs: TArc::new(lam),
    }
    .to_expr(pos);
    let other_node = crate::node::compiler::compile(
        &mut state.cx,
        BitFlags::empty(),
        other_sampled,
        &scope,
        ExprId::new(),
    )?;
    assert!(
        lambda_literal(&other_node).is_none(),
        "lambda_literal must not see through non-seqpc sample"
    );
    Ok(())
}

#[test]
fn callsite_capped_round_trips_through_image() -> Result<()> {
    use crate::node::Nop;

    for want in
        [None, Some(Capped::Recursion), Some(Capped::Nest), Some(Capped::StmtLimit)]
    {
        let state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let top_id = ExprId::new();
        let spec = TArc::new(Expr::new(
            crate::expr::ExprKind::Constant(Value::Null),
            Default::default(),
        ));
        let mut site = CallSite::unbound(
            spec,
            None,
            Type::Bottom,
            Nop::new(Type::Bottom),
            ArgMap::default(),
            scope.clone(),
            BitFlags::empty(),
            top_id,
        );
        site.capped = want;
        let node = Node::new(CallNode::Call(site));
        let image = state
            .write_registration(&[(top_id, &node)], &scope, None)
            .expect("write_registration");
        let mut target = crate::rt::GXRt::new_state()?;
        let reg = target.view().read_registration(image).expect("read_registration");
        assert_eq!(reg.nodes.len(), 1);
        let NodeView::CallSite(restored) = reg.nodes[0].1.view() else {
            panic!("expected CallSite");
        };
        assert_eq!(
            restored.capped, want,
            "CallSite::capped did not round-trip through image"
        );
    }
    assert!(matches!(Capped::of_image(4), Err(PackError::UnknownTag)));
    Ok(())
}
