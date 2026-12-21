use super::*;
use crate::{TypArc, expr::parser::parse_one, typ::TVar};
use netidx_value::Typ;

#[test]
fn nested_tuple_pattern_memo_scales_linearly() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ctx = &mut state.cx;
    let scope = Scope::root();
    let ori = Arc::new(Origin::default());
    let parse_t = |s: &str| -> Result<Type> {
        let e = parse_one(&format!("let x: {s} = 0"))?;
        let crate::expr::ExprKind::Bind(b) = &e.kind else { unreachable!() };
        Ok(b.typ.clone().unwrap().scope_refs(&scope.lexical))
    };
    let t_body = crate::expr::TypeDefBody::Alias(parse_t("[(T, i64), (U, string)]")?);
    let u_body = crate::expr::TypeDefBody::Alias(parse_t("[(T, bool), (U, f64)]")?);
    let no_params: Arc<[(ArcStr, Option<Type>)]> = Arc::from_iter([]);
    ctx.env.deftype(
        &scope.lexical,
        "T",
        no_params.clone(),
        &t_body,
        false,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        ori.clone(),
    )?;
    ctx.env.deftype(
        &scope.lexical,
        "U",
        no_params,
        &u_body,
        false,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        ori.clone(),
    )?;
    let mut pat = String::from("v");
    for _ in 0..22 {
        pat = format!("({pat}, _)");
    }
    let e = parse_one(&format!("let {pat}: T = 0"))?;
    let crate::expr::ExprKind::Bind(b) = &e.kind else { unreachable!() };
    let t_ref = b.typ.clone().unwrap().scope_refs(&scope.lexical);
    crate::typ::bounds::scoped(|| -> Result<()> {
        let shape =
            b.pattern.infer_type_predicate(&ctx.env, &scope.lexical)?.any_as_tvar();
        let node = StructPatternNode::compile_shape(
            ctx,
            &b.pattern,
            Holder::Let,
            &scope,
            e.pos,
            ori,
        )?;
        let start = std::time::Instant::now();
        let mut memo = PatMemo::default();
        let leaves = node.names_by_member_memo(&ctx.env, &t_ref, &shape, &mut memo)?;
        assert_eq!(leaves.len(), 1);
        assert!(node.footprint_memo(&ctx.env, &t_ref, false, &mut memo).is_some());
        assert!(node.covers(&ctx.env, &t_ref, false));
        assert!(node.may_admit(&ctx.env, &t_ref));
        assert!(
            start.elapsed() < std::time::Duration::from_secs(1),
            "depth-22 pattern walks took {:?}",
            start.elapsed()
        );
        Ok(())
    })
}

#[test]
fn distinct_unbound_tvars_do_not_collide_in_pattern_memo() -> Result<()> {
    crate::typ::bounds::scoped(|| {
        let mut state = crate::rt::GXRt::new_state()?;
        let ctx = &mut state.cx;
        let ori = Arc::new(Origin::default());
        let scope = Scope::root();
        let e = parse_one("let ([x], _) = 0")?;
        let crate::expr::ExprKind::Bind(b) = &e.kind else { unreachable!() };
        let node = StructPatternNode::compile_shape(
            ctx,
            &b.pattern,
            Holder::Let,
            &scope,
            e.pos,
            ori,
        )?;
        let a = TVar::empty_named(arcstr::literal!("a"));
        let b_tv = TVar::empty_named(arcstr::literal!("b"));
        let scr = Type::Set(TypSlice::from_iter([
            Type::Tuple(TypSlice::from_iter([
                Type::Array(TypArc::new(Type::TVar(a.clone()))),
                Type::Primitive(Typ::I64.into()),
            ])),
            Type::Tuple(TypSlice::from_iter([
                Type::Array(TypArc::new(Type::TVar(b_tv.clone()))),
                Type::Primitive(Typ::I64.into()),
            ])),
        ]));
        let shape =
            b.pattern.infer_type_predicate(&ctx.env, &scope.lexical)?.any_as_tvar();
        let mut memo = PatMemo::default();
        let leaves = node.names_by_member_memo(&ctx.env, &scr, &shape, &mut memo)?;
        assert_eq!(leaves.len(), 1);
        let mut vars: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        leaves[0].typ.collect_tvars(&mut vars);
        assert!(
            vars.values().any(|tv| tv.cell_addr() == a.cell_addr()),
            "missing 'a in {}",
            leaves[0].typ
        );
        assert!(
            vars.values().any(|tv| tv.cell_addr() == b_tv.cell_addr()),
            "missing 'b in {}",
            leaves[0].typ
        );
        Ok(())
    })
}

#[test]
fn named_width_struct_pattern_admits_and_matches_parts() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ctx = &mut state.cx;
    let scope = Scope::root();
    let ori = Arc::new(Origin::default());
    let bind = parse_one(
        "let x: ([{a: i64, b: i64}, {a: i64, b: i64, c: i64}, null], i64) = (null, 0)",
    )?;
    let crate::expr::ExprKind::Bind(b) = &bind.kind else { unreachable!() };
    let scr = b.typ.clone().unwrap().scope_refs(&scope.lexical);
    let pat_expr = parse_one("let ({ b, .. }, _) = 0")?;
    let crate::expr::ExprKind::Bind(pb) = &pat_expr.kind else { unreachable!() };
    let mut node = crate::typ::bounds::scoped(|| {
        StructPatternNode::compile_shape(
            ctx,
            &pb.pattern,
            Holder::Let,
            &scope,
            pat_expr.pos,
            ori,
        )
    })?;
    node.realign_decided(&ctx.env, &scr)?;
    assert!(node.may_admit(&ctx.env, &scr));
    let part = node.matched_part(&ctx.env, &scr);
    assert!(part.is_some(), "expected matched_part for StructWidth::Named");
    Ok(())
}

#[test]
fn realign_decided_descends_into_nested_partial_struct_inside_single_struct() -> Result<()>
{
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let ctx = &mut state.cx;
    let ori = Arc::new(Origin::default());

    let bind_direct = parse_one(
        "let x: { inner: [{a: i64, b: i64}, {a: i64, b: i64, c: string}], k: i64 } = 0",
    )?;
    let crate::expr::ExprKind::Bind(bd) = &bind_direct.kind else { unreachable!() };
    let scr_direct = bd.typ.clone().unwrap().scope_refs(&scope.lexical);
    let pat_direct = parse_one("let { inner: { b, .. }, k } = 0")?;
    let crate::expr::ExprKind::Bind(pbd) = &pat_direct.kind else { unreachable!() };
    let mut node = crate::typ::bounds::scoped(|| {
        StructPatternNode::compile_shape(
            ctx,
            &pbd.pattern,
            Holder::Let,
            &scope,
            pat_direct.pos,
            ori.clone(),
        )
    })?;
    node.realign_decided(&ctx.env, &scr_direct)?;
    let StructPatternNode::Struct { width, binds, .. } = &node else {
        panic!("expected outer Struct")
    };
    assert_eq!(*width, StructWidth::Exact(2));
    let StructPatternNode::Struct { width: inner_w, .. } = &binds[0].2 else {
        panic!("expected inner Struct")
    };
    assert_eq!(*inner_w, StructWidth::Named(1));
    assert!(node.may_admit(&ctx.env, &scr_direct));

    // Also through a tuple inside a single concrete struct.
    let bind_tup = parse_one(
        "let x: { pair: ([{a: i64, b: i64}, {a: i64, b: i64, c: string}], i64), k: i64 } = 0",
    )?;
    let crate::expr::ExprKind::Bind(bt) = &bind_tup.kind else { unreachable!() };
    let scr_tup = bt.typ.clone().unwrap().scope_refs(&scope.lexical);
    let pat_tup = parse_one("let { pair: ({ b, .. }, n), k } = 0")?;
    let crate::expr::ExprKind::Bind(pbt) = &pat_tup.kind else { unreachable!() };
    let mut node_tup = crate::typ::bounds::scoped(|| {
        StructPatternNode::compile_shape(
            ctx,
            &pbt.pattern,
            Holder::Let,
            &scope,
            pat_tup.pos,
            ori,
        )
    })?;
    node_tup.realign_decided(&ctx.env, &scr_tup)?;
    let StructPatternNode::Struct { binds: outer_b, .. } = &node_tup else {
        panic!("expected outer Struct")
    };
    let (_, _, pair_pat) =
        outer_b.iter().find(|(n, _, _)| n == "pair").expect("expected pair field");
    let StructPatternNode::Slice { binds: tup_b, .. } = pair_pat else {
        panic!("expected tuple Slice")
    };
    let StructPatternNode::Struct { width: inner_w, .. } = &tup_b[0] else {
        panic!("expected inner Struct")
    };
    assert_eq!(*inner_w, StructWidth::Named(1));
    assert!(node_tup.may_admit(&ctx.env, &scr_tup));
    Ok(())
}

#[test]
fn tentative_bind_masks_and_restores_event_variables() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let e = parse_one("select 10 { x if x > 0 => x, _ => 0 }")?;
    let crate::expr::ExprKind::Select(sel) = &e.kind else { unreachable!() };
    let pat = crate::typ::bounds::scoped(|| {
        PatternNode::compile(
            &mut state.cx,
            BitFlags::empty(),
            &sel.arms[0].0,
            &scope,
            e.id,
            e.pos,
            e.ori.clone(),
            &Arc::from_iter([]),
        )
    })?;
    let mut id = None;
    pat.structure_predicate.ids(&mut |bid| id = Some(bid));
    let x = id.expect("pattern bind");
    let mut ctx = state.view();
    ctx.apply_deferred();

    // Root overlay: Own entry must be masked during guard and restored on retract.
    for held in [true, false] {
        let written = TagValue::fired(Value::I64(99));
        ctx.deliver(x, written.clone(), crate::Notify::Walk);
        let saved = pat.bind_tentative(&mut ctx, &Value::I64(10), Tag::STALE, held);
        let during = ctx.event.variables.get(&x).expect("masked in overlay");
        assert_eq!(during.value_cloned(), Value::I64(10));
        assert!(!during.tag().triggers());
        pat.retract(&mut ctx, saved);
        let after = ctx
            .event
            .variables
            .get(&x)
            .expect("prior event.variables entry must be restored");
        assert_eq!(after.value_cloned(), Value::I64(99));
        assert!(after.tag().triggers());
        assert_eq!(
            ctx.rt.store_get(&x).map(|(tv, _)| tv.value_cloned()),
            Some(Value::I64(99))
        );
        ctx.event.variables.remove(&x);
        ctx.rt.store_remove(&x);
    }

    // Root overlay: Absent entry stays absent after retract.
    let saved = pat.bind_tentative(&mut ctx, &Value::I64(10), Tag::STALE, true);
    pat.retract(&mut ctx, saved);
    assert!(ctx.event.variables.get(&x).is_none());

    // Forked Layered overlay: Inherited entry from parent must be masked then restored.
    ctx.deliver(x, TagValue::fired(Value::I64(77)), crate::Notify::Walk);
    let (_, _) = crate::branch::alone_audited(&mut ctx, |fork_ctx| {
        let saved = pat.bind_tentative(fork_ctx, &Value::I64(10), Tag::STALE, true);
        assert_eq!(
            fork_ctx.event.variables.get(&x).map(|tv| tv.value_cloned()),
            Some(Value::I64(10))
        );
        pat.retract(fork_ctx, saved);
        let after = fork_ctx
            .event
            .variables
            .get(&x)
            .expect("inherited event.variables entry must be restored");
        assert_eq!(after.value_cloned(), Value::I64(77));
        assert!(after.tag().triggers());
    });
    Ok(())
}

#[test]
fn struct_pattern_decode_rejects_empty_or() {
    let mut buf: &[u8] = &[9, 0];
    let res = StructPatternNode::decode(&mut buf);
    assert!(
        matches!(res, Err(PackError::InvalidFormat)),
        "empty Or pattern must fail decode, got {res:?}"
    );
}

#[test]
fn struct_pattern_node_drops_iteratively_and_rejects_deep_decode() {
    let mut node = StructPatternNode::Ignore;
    for _ in 0..5_000 {
        node = StructPatternNode::Slice {
            kind: SliceKind::Tuple,
            all: None,
            binds: Box::from([node]),
        };
    }
    drop(node);

    let mut deep = Vec::new();
    for _ in 0..(MAX_STRUCT_PATTERN_DEPTH + 4) {
        deep.push(3); // Slice
        deep.push(0); // SliceKind::Tuple
        deep.push(0); // all: None
        deep.push(1); // 1 elem (varint 1)
    }
    deep.push(0); // Ignore
    let mut slice = &deep[..];
    assert!(matches!(
        StructPatternNode::decode(&mut slice),
        Err(PackError::InvalidFormat)
    ));
}

#[test]
fn realign_decided_abstract_union_exact_width_and_any_named() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let param = arcstr::literal!("a");
    state.cx.env.deftype(
        &scope.lexical,
        "W",
        Arc::from_iter([(param.clone(), None)]),
        &crate::expr::TypeDefBody::Abstract(Some(Type::Param(param))),
        true,
        None,
        pos,
        pos,
        ori,
    )?;
    let wid = AbstractId::of(&scope.lexical, "W");
    let parse_t =
        |s: &str| crate::expr::parser::parse_type(s).unwrap().scope_refs(&scope.lexical);
    let s1 = parse_t("{a: i64, b: i64}");
    let s2 = parse_t("{a: i64, b: i64, c: i64}");

    // 1. Abstract union realigns inner partial struct {b, ..} to StructWidth::Named(1)
    let mut abs_pat = StructPatternNode::Abstract {
        id: wid,
        all: None,
        own: Type::Abstract { id: wid, params: TypSlice::from_iter([Type::Bottom]) },
        rep: Type::Bottom,
        bind: Box::new(StructPatternNode::Struct {
            width: StructWidth::AtLeast(1),
            all: None,
            binds: Box::from([(arcstr::literal!("b"), 0, StructPatternNode::Ignore)]),
        }),
    };
    let u = Type::Set(TypSlice::from_iter([
        Type::Abstract { id: wid, params: TypSlice::from_iter([s1.clone()]) },
        Type::Abstract { id: wid, params: TypSlice::from_iter([s2.clone()]) },
    ]));
    abs_pat.realign_decided(&state.cx.env, &u)?;
    assert!(matches!(
        abs_pat,
        StructPatternNode::Abstract {
            bind: ref inner,
            ..
        } if matches!(**inner, StructPatternNode::Struct { width: StructWidth::Named(1), .. })
    ));

    // 2. Exact(1) against single 2-field struct must NOT widen to Exact(2)
    let mut exact_pat = StructPatternNode::Struct {
        width: StructWidth::Exact(1),
        all: None,
        binds: Box::from([(arcstr::literal!("a"), 0, StructPatternNode::Ignore)]),
    };
    exact_pat.realign_decided(&state.cx.env, &s1)?;
    assert!(matches!(
        exact_pat,
        StructPatternNode::Struct { width: StructWidth::Exact(1), .. }
    ));

    // 3. Union mixing struct and Any sets partial struct to Named(1)
    let mut partial_any = StructPatternNode::Struct {
        width: StructWidth::AtLeast(1),
        all: None,
        binds: Box::from([(arcstr::literal!("b"), 0, StructPatternNode::Ignore)]),
    };
    let u_any = Type::Set(TypSlice::from_iter([s1, Type::Any]));
    partial_any.realign_decided(&state.cx.env, &u_any)?;
    assert!(matches!(
        partial_any,
        StructPatternNode::Struct { width: StructWidth::Named(1), .. }
    ));
    Ok(())
}

#[test]
fn struct_pattern_delete_forgets_binding_metadata() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let id = state
        .cx
        .env
        .bind_variable(
            &scope.lexical,
            "x",
            Type::Primitive(Typ::I64.into()),
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        )
        .id;
    state.cx.env.mark_mutable(id);
    assert!(state.cx.var_written(id));
    let pat = StructPatternNode::Bind(id);
    let mut ctx = state.view();
    pat.delete(&mut ctx);
    assert!(!ctx.var_written(id));
    Ok(())
}
