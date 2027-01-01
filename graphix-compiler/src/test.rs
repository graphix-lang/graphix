mod handler_tests {
    use super::super::*;

    fn under(scope: &DynScope, kind: HandlerKind) -> DynScope {
        scope.with_catch((BindId::new(), ExprId::new()), kind)
    }

    #[test]
    fn nested_errors_count_only_where_a_step_waits() {
        let machine = under(&DynScope::root(), HandlerKind::Machine);
        let outer = under(&machine, HandlerKind::Catch);
        let try_ = under(&outer, HandlerKind::Try);
        let inner = under(&under(&try_, HandlerKind::Catch), HandlerKind::Catch);
        let [machine, outer, try_, inner] =
            [machine, outer, try_, inner].map(|s| s.handler().unwrap());
        assert!(inner.machine().unwrap().same(&machine));
        assert!(try_.machine().unwrap().same(&machine));
        let mut state = rt::GXRt::new_state().unwrap();
        let mut ctx = state.view();
        inner.raise(&mut ctx);
        assert!(try_.has_nested_errors() && machine.has_nested_errors());
        assert!(!outer.has_nested_errors());
        inner.handled(&mut ctx);
        assert!(!try_.has_nested_errors() && !machine.has_nested_errors());
    }

    #[test]
    fn deep_machine_handler_chain_drops_iteratively() {
        let mut scope = DynScope::root();
        for _ in 0..50_000 {
            scope = under(&scope, HandlerKind::Machine);
        }
        assert_eq!(scope.depth(), 50_000);
        drop(scope);
    }
}

mod static_callees_tests {
    use super::super::*;

    #[test]
    fn a_join_reaches_every_view_that_has_not_read_it() {
        let index = StaticCallees::default();
        let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
        assert!(index.aliases_after(0).is_none());
        index.join(a, x);
        let sibling = index.aliases_after(0).expect("the sibling's view");
        let joiner = index.aliases_after(0).expect("the joining view");
        assert_eq!((sibling.var(a), joiner.var(a)), (x, x));
        assert!(index.aliases_after(joiner.read_at()).is_none());
        index.join(b, y);
        index.unjoin(a, x);
        let later = index.aliases_after(joiner.read_at()).expect("the changes since");
        assert_eq!((later.var(a), later.var(b)), (a, y));
        assert!(later.read_at() > joiner.read_at());
        index.forget(b);
        let last = index.aliases_after(later.read_at()).expect("the forgotten join");
        assert_eq!(last.var(b), b);
    }

    #[test]
    fn a_view_takes_in_only_what_changed_since_its_table() {
        for n in [64, 4096] {
            let index = StaticCallees::default();
            let pairs: Vec<_> = (0..n).map(|_| (BindId::new(), BindId::new())).collect();
            for (inner, outer) in pairs.iter() {
                index.join(*inner, *outer)
            }
            let old = index.aliases_after(0).expect("the joins");
            let (gone, outer) = pairs[0];
            let joined = BindId::new();
            index.unjoin(gone, outer);
            index.join(joined, outer);
            let later = index.aliases_after(old.read_at()).expect("the changes since");
            let mut visited = 0;
            old.maybe_lacked(&later, |_, _| visited += 1);
            assert_eq!(visited, 1);
            let mut left = vec![];
            old.each_left(&later, |inner, outer| left.push((inner, outer)));
            assert_eq!(left, [(gone, outer)]);
            assert_eq!(
                (later.var(gone), later.var(joined), later.len()),
                (gone, outer, n)
            );
        }
    }
}

mod late_fires_tests {
    use super::super::*;
    use crate::{
        ctx::same_param_types,
        event::FEW_LATE,
        node::callsite::FINGERPRINT_WALKS,
        prune::{BoundaryRef, ReadStamp, Reader},
        scope::PollerWake,
        typ::{FnType, Type},
    };
    use arcstr::ArcStr;
    use compact_str::{CompactString, format_compact};
    use netidx_value::Value;
    use std::sync::atomic::AtomicU8;
    use triomphe::Arc;

    fn reader(
        root: ExprId,
        boundary: Option<BoundaryRef>,
        read: Option<ReadStamp>,
    ) -> Reader {
        Reader { root, boundary, late: true, read }
    }

    #[test]
    fn dedupes_first_wins_and_promotes_to_map() {
        let root = ExprId::new();
        let other = ExprId::new();
        let mut fires = LateFires::default();
        let mut seen = 0usize;
        let readers: Vec<Reader> = (0..64)
            .map(|i| {
                let b = Some(BoundaryRef::new(None));
                let stamp = (i % 2 == 0).then(ReadStamp::default);
                reader(root, b, stamp)
            })
            .collect();

        for (i, r) in readers.iter().enumerate() {
            fires.insert_new(r.clone(), TagValue::fired(Value::I64(i as i64)), |_| {
                seen += 1;
            });
            fires.insert_new(
                r.clone(),
                TagValue::fired(Value::I64((i + 1000) as i64)),
                |_| seen += 1,
            );
            if i + 1 == FEW_LATE {
                assert!(matches!(fires, LateFires::Few(_)));
            } else if i + 1 == FEW_LATE + 1 {
                assert!(matches!(fires, LateFires::Many(_)));
            }
        }
        assert_eq!(seen, readers.len());
        for (i, r) in readers.iter().enumerate() {
            let got = fires
                .get(r.root, r.boundary.as_ref(), r.read.as_ref())
                .expect("queued fire");
            assert_eq!(got.clone().value(), Value::I64(i as i64));
        }
        assert!(fires.get(other, None, None).is_none());
        assert_eq!(fires.iter().count(), readers.len());
    }

    #[test]
    fn delete_binding_cleans_analysis_maps() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let scope = Scope::root();
        let id = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "x",
                typ::Type::Bottom,
                Default::default(),
                node::genn::SYNTHETIC.clone(),
            )
            .id;
        state.cx.env.mark_mutable(id);
        let target = BindId::new();
        state.cx.bind_reads.lock().insert(id, analysis::BindReads::default());
        state.cx.static_callees.join(id, target);
        state.view().delete_binding(id);
        assert!(!state.cx.bind_reads.lock().contains_key(&id));
        assert!(!state.cx.var_written(id));
        assert_eq!(state.cx.static_callees.aliases_after(0).unwrap().var(id), id);
        // A pinned mutable binding keeps `var_written` and `bind_reads` until
        // its last pin releases it.
        let pinned_id = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "p",
                typ::Type::Bottom,
                Default::default(),
                node::genn::SYNTHETIC.clone(),
            )
            .id;
        state.cx.env.mark_mutable(pinned_id);
        state.cx.bind_reads.lock().insert(pinned_id, analysis::BindReads::default());
        let pin = reference::Lives::keep(
            state.cx.control.lives(),
            BindId::new(),
            Some(pinned_id),
        );
        state.view().delete_binding(pinned_id);
        assert!(state.cx.var_written(pinned_id));
        assert!(state.cx.bind_reads.lock().contains_key(&pinned_id));
        drop(pin);
        state.view().release_references();
        assert!(!state.cx.var_written(pinned_id));
        assert!(!state.cx.bind_reads.lock().contains_key(&pinned_id));
        let lid = LambdaId::new();
        state.cx.open_uses.lock().insert(lid, Default::default());
        {
            let _cap = reference::Lives::capture_lambda(
                state.cx.control.lives(),
                lid,
                std::iter::empty(),
            );
        }
        state.view().release_references();
        assert!(!state.cx.open_uses.lock().contains_key(&lid));

        let cached = LambdaId::new();
        state.cx.insert_fingerprint(cached, 0xdead_beef);
        assert_eq!(state.cx.get_fingerprint(cached), Some(0xdead_beef));
        {
            let _cap = reference::Lives::capture_lambda(
                state.cx.control.lives(),
                cached,
                std::iter::empty(),
            );
        }
        state.view().release_references();
        assert_eq!(state.cx.get_fingerprint(cached), None);

        let cleared = LambdaId::new();
        state.cx.insert_fingerprint(cleared, 0xcafe_babe);
        state.cx.join_interface_pair(BindId::new(), BindId::new());
        assert_eq!(state.cx.get_fingerprint(cleared), None);
    }

    #[test]
    fn same_param_types_distinguishes_rtype_and_throws() {
        let i64_t = Type::Primitive(netidx_value::Typ::I64.into());
        let f64_t = Type::Primitive(netidx_value::Typ::F64.into());
        let mk = |rtype: Type, throws: Type| FnType {
            args: TypSlice::from_iter([typ::FnArgType {
                kind: typ::FnArgKind::Positional { name: None },
                typ: i64_t.clone(),
            }]),
            rtype,
            throws,
            ..Default::default()
        };
        let a = mk(i64_t.clone(), Type::Bottom);
        let b = mk(f64_t, Type::Bottom);
        let c = mk(i64_t.clone(), Type::Error(TypArc::new(i64_t.clone())));
        assert!(same_param_types(&a, &a));
        assert!(!same_param_types(&a, &b));
        assert!(!same_param_types(&a, &c));
    }

    #[test]
    fn fingerprint_local_memo_preserves_non_cacheable_in_dag() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let mut nodes = Vec::new();
        let compile_top = |state: &mut ExecState, nodes: &mut Vec<Node>, s: &str| {
            let expr = crate::expr::parser::parse_one(s).expect("parse");
            let n = crate::compile(
                &mut state.view(),
                enumflags2::BitFlags::empty(),
                &Scope::root(),
                expr,
            )
            .expect("compile");
            nodes.push(n);
        };
        compile_top(&mut state, &mut nodes, "let x = |n: i64| -> i64 n + 1");
        let x_id = state
            .cx
            .env
            .by_id
            .iter()
            .find(|(_, b)| b.name.as_str() == "x")
            .map(|(id, _)| *id)
            .expect("x bind");
        state.cx.join_interface_pair(x_id, BindId::new());
        for stmt in [
            "let b = |n: i64| -> i64 x(n)",
            "let c = |n: i64| -> i64 b(n) + 1",
            "let d = |n: i64| -> i64 b(n) + 2",
            "let a = |n: i64| -> i64 c(n) + d(n)",
            "let p0 = |n: i64| -> i64 n + 1",
            "let p = |n: i64| -> i64 p0(n) + 1",
            "let app = |g: fn(n: i64) -> i64, n: i64| -> i64 g(n)",
            "app(a, 1) + app(p, 1)",
        ] {
            compile_top(&mut state, &mut nodes, stmt);
        }
        let by_name = |name: &str| {
            let bind_id = state
                .cx
                .env
                .by_id
                .iter()
                .find(|(_, b)| b.name.as_str() == name)
                .map(|(id, _)| *id)
                .unwrap_or_else(|| panic!("binding {name} not found"));
            state
                .cx
                .bind_to_lambda
                .get(&bind_id)
                .and_then(|v| v.downcast_ref::<crate::node::lambda::LambdaDef>())
                .map(|d| d.id)
                .unwrap_or_else(|| panic!("lambda def for {name} not found"))
        };
        let b_id = by_name("b");
        let c_id = by_name("c");
        let d_id = by_name("d");
        let a_id = by_name("a");
        let p_id = by_name("p");
        assert!(state.cx.get_fingerprint(b_id).is_none());
        assert!(state.cx.get_fingerprint(c_id).is_none());
        assert!(state.cx.get_fingerprint(d_id).is_none());
        assert!(state.cx.get_fingerprint(a_id).is_none());
        assert!(state.cx.get_fingerprint(p_id).is_some());
        for mut n in nodes.drain(..) {
            n.delete(&mut state.view());
        }
    }

    #[test]
    fn fingerprint_memoizes_layers_above_recursive_helper() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let mut nodes = Vec::new();
        let compile_top = |state: &mut ExecState, nodes: &mut Vec<Node>, s: &str| {
            let expr = crate::expr::parser::parse_one(s).expect("parse");
            let n = crate::compile(
                &mut state.view(),
                enumflags2::BitFlags::empty(),
                &Scope::root(),
                expr,
            )
            .expect("compile");
            nodes.push(n);
        };
        FINGERPRINT_WALKS.with(|n| n.set(0));
        compile_top(
            &mut state,
            &mut nodes,
            "let rec down1 = |x: i64| -> i64 select x { 0 => 0, _ => down1(x - 1) }",
        );
        compile_top(
            &mut state,
            &mut nodes,
            "let rec down2 = |x: i64| -> i64 select x { 0 => 1, _ => down2(x - 1) }",
        );
        compile_top(&mut state, &mut nodes, "let a0 = |x: i64| -> i64 down1(x)");
        compile_top(&mut state, &mut nodes, "let b0 = |x: i64| -> i64 down1(x) + 1");
        for i in 1..28 {
            let a = format!("let a{i} = |x: i64| -> i64 a{}(x) + b{}(x)", i - 1, i - 1);
            let b = format!("let b{i} = |x: i64| -> i64 a{}(x) - b{}(x)", i - 1, i - 1);
            compile_top(&mut state, &mut nodes, &a);
            compile_top(&mut state, &mut nodes, &b);
        }
        compile_top(&mut state, &mut nodes, "let c0 = |x: i64| -> i64 down2(x)");
        compile_top(
            &mut state,
            &mut nodes,
            "let pick = |f: fn(x: i64) -> i64, x: i64| -> i64 x + 1",
        );
        compile_top(&mut state, &mut nodes, "pick(a27, 3) + pick(c0, 3)");
        let walks = FINGERPRINT_WALKS.with(|n| n.get());
        assert!(walks <= 2 * 28 + 5, "{walks} walks over 28 layers");
        let by_name = |name: &str| {
            let bind_id = state
                .cx
                .env
                .by_id
                .iter()
                .find(|(_, b)| b.name.as_str() == name)
                .map(|(id, _)| *id)
                .unwrap_or_else(|| panic!("binding {name} not found"));
            state
                .cx
                .bind_to_lambda
                .get(&bind_id)
                .and_then(|v| v.downcast_ref::<crate::node::lambda::LambdaDef>())
                .map(|d| d.id)
                .unwrap_or_else(|| panic!("lambda def for {name} not found"))
        };
        let fp1 = state.cx.get_fingerprint(by_name("down1")).expect("down1 cached");
        let fp2 = state.cx.get_fingerprint(by_name("down2")).expect("down2 cached");
        assert_ne!(fp1, fp2, "distinct let rec helpers must have distinct fingerprints");
        assert!(state.cx.get_fingerprint(by_name("a0")).is_some());
        assert!(state.cx.get_fingerprint(by_name("b0")).is_some());
        assert!(state.cx.get_fingerprint(by_name("a26")).is_some());
        assert!(state.cx.get_fingerprint(by_name("b26")).is_some());
        assert!(state.cx.get_fingerprint(by_name("a27")).is_some());
        assert!(state.cx.get_fingerprint(by_name("c0")).is_some());
        for mut n in nodes.drain(..) {
            n.delete(&mut state.view());
        }
    }

    /// The value of `src` in a runtime of its own, node-walked, and the
    /// definitions its fingerprints walked.
    async fn run_counting_walks(src: &str) -> (Value, usize) {
        let ctx = rt::GXRt::new_state().expect("new_state");
        let (tx, mut rx) = tokio::sync::mpsc::channel(100);
        let gx = rt::GXConfig::builder(ctx, tx)
            .flags(CFlag::FusionDisabled.into())
            .build()
            .expect("config")
            .start()
            .await
            .expect("start");
        FINGERPRINT_WALKS.with(|n| n.set(0));
        let comp = gx.compile(ArcStr::from(src)).await.expect("compile");
        let id = comp.exprs[0].id;
        gx.wait_settled().await.expect("settle");
        let mut value = None;
        while let Ok(mut batch) = rx.try_recv() {
            for e in batch.drain(..) {
                if let rt::GXEvent::Updated(i, v) = e
                    && i == id
                {
                    value = Some(v)
                }
            }
        }
        (value.expect("a value"), FINGERPRINT_WALKS.with(|n| n.get()))
    }

    /// A fingerprint walks each definition it reaches once: through a DAG
    /// of helpers, and as a recursion wraps its closure once a level.
    #[tokio::test(flavor = "current_thread")]
    async fn fn_def_fingerprint_dag_and_closure_chain_scale_linearly() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let mut stmts = vec![
            CompactString::from("let a0 = |x: i64| -> i64 x + 1"),
            CompactString::from("let b0 = |x: i64| -> i64 x + 2"),
        ];
        for i in 1..=26 {
            let p = i - 1;
            for name in ["a", "b"] {
                stmts.push(format_compact!(
                    "let {name}{i} = |x: i64| -> i64 select x {{ 0 => a{p}(x), _ => b{p}(x) }}"
                ));
            }
        }
        stmts.push("let app = |g: fn(x: i64) -> i64, x: i64| -> i64 x".into());
        stmts.push("app(a26, 3)".into());
        FINGERPRINT_WALKS.with(|n| n.set(0));
        let mut nodes = vec![];
        for stmt in &stmts {
            let expr = crate::expr::parser::parse_one(stmt).expect("parse");
            let node = crate::compile(
                &mut state.view(),
                CFlag::FusionDisabled.into(),
                &Scope::root(),
                expr,
            )
            .expect("compile");
            nodes.push(node);
        }
        let walks = FINGERPRINT_WALKS.with(|n| n.get());
        assert!(walks <= stmts.len(), "{walks} walks over 26 layers");
        for mut node in nodes {
            node.delete(&mut state.view());
        }

        let (v, walks) = run_counting_walks(
            "{
                let rec f = |n: i64, g: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => f(n - 1, |x| g(x) + 1)
                };
                f(5000, |x| x)
            }",
        )
        .await;
        assert_eq!(v, Value::I64(0));
        assert!(walks <= 2 * 5000, "{walks} walks over 5000 levels");

        let (v, walks) = run_counting_walks(
            "{
                let rec sum = |n: i64, k: fn(x: i64) -> i64| -> i64 select n {
                    0 => k(0),
                    n => sum(n - 1, |x| k(x + n))
                };
                sum(400, |x| x)
            }",
        )
        .await;
        assert_eq!(v, Value::I64(80200));
        assert!(walks <= 2 * 400, "{walks} walks over 400 levels");
    }

    #[test]
    fn saved_restore_isolates_bind_reads_and_def_assertions() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let bid = BindId::new();
        let lid = LambdaId::new();
        let spec = node::NOP.as_ref().clone();
        state.cx.bind_reads.lock().insert(bid, analysis::BindReads::default());
        state.cx.push_def_assertion(DefAssertion {
            id: lid,
            kind: DefAssertionKind::Async,
            spec,
            flags: BitFlags::empty(),
            said: false,
        });
        let saved = Saved::take(&mut state.cx);
        state.cx.bind_reads.lock().remove(&bid);
        state.cx.remove_def_assertions_for(lid);
        assert!(state.cx.bind_reads.lock().is_empty());
        assert!(state.cx.def_assertions.lock().is_empty());

        saved.restore(&mut state.cx);
        assert!(state.cx.bind_reads.lock().contains_key(&bid));
        assert_eq!(state.cx.def_assertions.lock().iter().count(), 1);
    }

    #[test]
    fn error_handler_mark_pollers_checks_poller_root_and_read_stamp() {
        let mut state = rt::GXRt::new_state().expect("new_state");
        let catch_root = ExprId::new();
        let poller_root = ExprId::new();
        let other_root = ExprId::new();
        let handler = DynScope::root()
            .with_catch((BindId::new(), catch_root), HandlerKind::Machine)
            .handler()
            .expect("handler")
            .clone();
        let boundary = prune::BoundaryRef::new(None);
        let guard_state = Arc::new(AtomicU8::new(PollerState::Owed as u8));
        let stamp = prune::ReadStamp::default();
        handler.polled_by_guard_at(
            poller_root,
            &Some(boundary.clone()),
            &guard_state,
            Some(&stamp),
        );

        let cycle = state.rt.cycle();
        let mut ctx = state.view();
        ctx.event.root = Some(poller_root);
        ctx.boundary = Some(boundary.clone());
        let ((), audit1) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(boundary.marked(cycle));
        assert!(!audit1.effects.iter().any(|e| *e == "late_poller"));

        // Same boundary, but guard already ran and stamped `ReadStamp` this cycle.
        stamp.read(cycle);
        let ((), audit2) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(audit2.effects.iter().any(|e| *e == "late_poller"));

        // Unstamped, but current walk is on a different top-level statement root.
        let fresh_stamp = prune::ReadStamp::default();
        let b2 = prune::BoundaryRef::new(None);
        handler.polled_by_guard_at(
            poller_root,
            &Some(b2.clone()),
            &guard_state,
            Some(&fresh_stamp),
        );
        ctx.event.root = Some(other_root);
        ctx.boundary = Some(b2);
        let ((), audit3) = branch::alone_audited(&mut ctx, |ctx| {
            handler.mark_pollers(ctx, PollerWake::Drained);
        });
        assert!(audit3.effects.iter().any(|e| *e == "late_poller"));
    }

    #[test]
    fn def_assertions_indexed_by_lambda_and_unpassed_pure() {
        let mut a = DefAssertions::default();
        let l1 = LambdaId::new();
        let l2 = LambdaId::new();
        let spec = node::NOP.as_ref().clone();

        a.push(DefAssertion {
            id: l1,
            kind: DefAssertionKind::Pure,
            spec: spec.clone(),
            flags: BitFlags::empty(),
            said: false,
        });
        a.push(DefAssertion {
            id: l1,
            kind: DefAssertionKind::Sync,
            spec: spec.clone(),
            flags: BitFlags::empty(),
            said: false,
        });
        assert_eq!(a.for_lambda(l1).len(), 2);
        assert_eq!(a.unpassed_pure().count(), 1);
        let pure_id = *a.unpassed_pure().next().unwrap();

        let mut fork = a.fork();
        fork.push(DefAssertion {
            id: l2,
            kind: DefAssertionKind::Pure,
            spec,
            flags: BitFlags::empty(),
            said: false,
        });
        fork.mark_pure_passed(&pure_id);
        a.join(fork);

        assert_eq!(a.for_lambda(l1).len(), 2);
        assert_eq!(a.for_lambda(l2).len(), 1);
        assert_eq!(a.unpassed_pure().count(), 1);
        let l2_pure = a.for_lambda(l2)[0];
        assert_eq!(*a.unpassed_pure().next().unwrap(), l2_pure);

        a.remove_for_lambda(l2);
        assert!(a.for_lambda(l2).is_empty());
        assert_eq!(a.unpassed_pure().count(), 0);
        assert_eq!(a.iter().count(), 2);
    }
}
