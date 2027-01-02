mod reaped_test {
    use crate::{Reaped, await_reaps};
    use std::{sync::mpsc, thread, time::Duration};

    /// A shut-down runtime cancels a blocking spawn inline, under its pool's
    /// lock: a nested reap dropped by that cancel must not spawn again.
    #[test]
    fn nested_reap_at_shutdown() {
        let rt = tokio::runtime::Runtime::new().unwrap();
        let handle = rt.handle().clone();
        rt.shutdown_background();
        let (tx, rx) = mpsc::channel();
        thread::spawn(move || {
            let _rt = handle.enter();
            drop(Reaped::new(Reaped::new(Reaped::new(()))));
            tx.send(()).unwrap();
        });
        rx.recv_timeout(Duration::from_secs(5)).expect("a nested reap deadlocked");
    }

    /// A drop that takes time: the reap is outstanding until it has run.
    struct Slow(mpsc::Sender<()>);

    const SLOW: Duration = Duration::from_millis(200);

    impl Drop for Slow {
        fn drop(&mut self) {
            thread::sleep(SLOW);
            let _ = self.0.send(());
        }
    }

    /// `await_reaps` returns only once the reap has dropped its value, and
    /// at once when no reap is in flight.
    #[test]
    fn await_reaps_waits_for_the_reap_in_flight() {
        let rt = tokio::runtime::Runtime::new().unwrap();
        rt.block_on(async {
            await_reaps().await;
            let (tx, rx) = mpsc::channel();
            drop(Reaped::new(Slow(tx)));
            let start = std::time::Instant::now();
            tokio::time::timeout(Duration::from_secs(5), await_reaps())
                .await
                .expect("await_reaps never returned");
            let waited = start.elapsed();
            rx.recv_timeout(Duration::from_secs(5))
                .expect("await_reaps returned before the value had dropped");
            assert!(
                waited >= SLOW / 2,
                "await_reaps returned in {waited:?}, before the reap had dropped \
                 the {SLOW:?} its value takes"
            );
            await_reaps().await;
        });
    }
}

mod handle_test {
    use graphix_compiler::arg::{Read, ReadCast as _, ReadExact as _, kind};
    use netidx_value::{FromValue, Value};
    use std::sync::Arc;

    #[derive(Debug, Clone)]
    struct Probe {
        inner: Arc<u64>,
    }

    crate::impl_abstract_arc!(Probe, static PROBE = "core::handle_test::Probe");

    #[derive(Debug, Clone)]
    struct Other {
        inner: Arc<u64>,
    }

    crate::impl_abstract_arc!(Other, static OTHER = "core::handle_test::Other");

    // What `#[builtin]` reads a parameter by: a handle in place as `&T`,
    // cloned as `T` or as what holds one, and a value by `into`.
    #[test]
    fn a_handle_reads_and_answers_as_its_type() {
        let v: Value = Probe { inner: Arc::new(7) }.into();
        let r: Option<&Probe> = (&Read::<_, kind::Any, &Probe>::new(&v)).read("b", "p");
        assert_eq!(*r.unwrap().inner, 7);
        let r: Option<Probe> = (&Read::<_, kind::Any, Probe>::new(&v)).read("b", "p");
        assert_eq!(*r.unwrap().inner, 7);
        let null = Value::Null;
        let r: Option<Option<Probe>> =
            (&Read::<_, kind::Any, Option<Probe>>::new(&null)).read("b", "p");
        assert!(matches!(r, Some(None)));
        assert_eq!(Value::from(Probe::from_value(v.clone()).unwrap()), v);
    }

    #[test]
    #[should_panic(expected = "builtin b: its argument p is")]
    fn a_borrowed_handle_of_another_type_panics() {
        let v: Value = Other { inner: Arc::new(7) }.into();
        let _: Option<&Probe> = (&Read::<_, kind::Any, &Probe>::new(&v)).read("b", "p");
    }

    #[test]
    #[should_panic(expected = "builtin b: its argument p is")]
    fn an_owned_handle_of_another_type_panics() {
        let v: Value = Other { inner: Arc::new(7) }.into();
        let _: Option<Probe> = (&Read::<_, kind::Any, Probe>::new(&v)).read("b", "p");
    }
}

mod structural_eq_test {
    use crate::stream::structural_eq;
    use netidx::{protocol::valarray::ValArray, subscriber::Value};

    fn arr(vs: impl IntoIterator<Item = Value>) -> Value {
        Value::Array(ValArray::from_iter(vs))
    }

    #[test]
    fn agrees_with_value_equality() {
        let big = arr((0..100).map(Value::I64));
        let map = |vs: &[(i64, f64)]| -> Value {
            Value::Map(vs.iter().map(|(k, v)| (Value::I64(*k), Value::F64(*v))).collect())
        };
        let vals = [
            Value::F64(f64::NAN),
            Value::F64(0.0),
            big.clone(),
            arr((0..100).map(Value::I64)),
            arr((0..99).map(Value::I64)),
            arr([Value::I64(1), big.clone()]),
            arr([Value::I64(1), arr((0..100).map(Value::I64))]),
            arr([Value::I64(2), big.clone()]),
            arr([Value::F64(f64::NAN), big.clone()]),
            map(&[(1, 1.0), (2, f64::NAN)]),
            map(&[(1, 1.0), (2, f64::NAN)]),
            map(&[(1, 1.0), (2, 2.0)]),
            map(&[(1, 1.0)]),
            Value::Error(big.clone().into()),
            Value::Error(arr((0..100).map(Value::I64)).into()),
        ];
        for a in &vals {
            for b in &vals {
                assert_eq!(structural_eq(a, b), a == b, "{a} against {b}");
            }
        }
    }
}

mod order_check_test {
    use crate::{
        CachedVals, EvalCached, OrderChecked,
        ops::__core_min_ev,
        stream::Filter,
        testing::{FuseExpect, prints},
    };
    use anyhow::Result;
    use graphix_compiler::{
        BindId, Node, expr::parser::parse_fn_type, reference, rt::GXRt, typ::Type,
    };
    use netidx::subscriber::Value;

    #[tokio::test]
    async fn ordered_builtin_checks_only_unknown_types() -> Result<()> {
        let mut state = GXRt::new_state()?;
        let sentinel = reference::reference(BindId::new(), None);
        let from = CachedVals::from_values([Some(sentinel.clone())]);
        let mut eval = OrderChecked::<__core_min_ev, 0, { usize::MAX }>::default();
        for (signature, check) in
            [("fn(a: i64) -> i64", false), ("fn(a: Any) -> Any", true)]
        {
            let typ = parse_fn_type(signature)?;
            eval.typecheck1(&mut state, &mut [], &typ)?;
            assert_eq!(eval.check, check);
            let result = eval.eval(&mut state.view(), &from);
            assert_eq!(result, (!check).then(|| sentinel.clone()));
        }
        Ok(())
    }

    #[test]
    fn cached_vals_as_slice_borrows_contiguously() {
        let mut c = CachedVals::from_values([None, Some(Value::I64(2))]);
        assert!(c.as_slice().is_none());
        let c2 = CachedVals::from_values([Some(Value::I64(1)), Some(Value::I64(2))]);
        let slice = c2.as_slice().expect("all slots present");
        assert_eq!(slice, &[Value::I64(1), Value::I64(2)]);
        assert!(std::ptr::eq(&slice[0], c2.value(0).unwrap()));
        c.clear();
        assert!(c.as_slice().is_none());
    }

    #[test]
    fn cached_vals_clear_drops_heap_values() {
        use std::sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        };
        #[derive(Debug)]
        struct Counter(Arc<AtomicUsize>);
        impl Drop for Counter {
            fn drop(&mut self) {
                self.0.fetch_add(1, Ordering::Relaxed);
            }
        }
        #[derive(Debug, Clone)]
        struct Probe {
            inner: Arc<Counter>,
        }
        crate::impl_abstract_arc!(Probe, static PROBE_WRAPPER = "test::Probe");

        let drops = Arc::new(AtomicUsize::new(0));
        let mut c = CachedVals::from_values([Some(
            PROBE_WRAPPER.wrap(Probe { inner: Arc::new(Counter(drops.clone())) }),
        )]);
        assert_eq!(drops.load(Ordering::Relaxed), 0);
        c.clear();
        assert_eq!(drops.load(Ordering::Relaxed), 1);
    }

    #[test]
    fn cached_args_reborn_clears_cached_heap_values() -> Result<()> {
        use crate::CachedArgs;
        use graphix_compiler::{
            BuiltIn, Scope, View, effects::Effect, expr::ExprId, node::genn,
        };
        use std::sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        };

        #[derive(Debug)]
        struct Counter(Arc<AtomicUsize>);
        impl Drop for Counter {
            fn drop(&mut self) {
                self.0.fetch_add(1, Ordering::Relaxed);
            }
        }
        #[derive(Debug, Clone)]
        struct Probe {
            inner: Arc<Counter>,
        }
        crate::impl_abstract_arc!(Probe, static REBORN_PROBE = "test::RebornProbe");

        #[derive(Debug, Default)]
        struct IdEv;
        crate::unit_image_state!(IdEv);
        impl EvalCached for IdEv {
            const EFFECT: Effect = Effect::Stateless(None);
            const NAME: &str = "test_reborn_id";
            const CAN_PARK: bool = true;

            fn eval(
                &mut self,
                _ctx: &mut graphix_compiler::ExecCtx<'_>,
                from: &CachedVals,
            ) -> Option<Value> {
                from.value(0).cloned()
            }
        }

        let mut state = GXRt::new_state()?;
        let drops = Arc::new(AtomicUsize::new(0));
        let val = REBORN_PROBE.wrap(Probe { inner: Arc::new(Counter(drops.clone())) });
        let arg_id = BindId::new();
        let top = ExprId::new();
        let mut from = vec![genn::reference(&mut state.cx, arg_id, Type::Any, top)];
        let typ = parse_fn_type("fn(x: Any) -> Any")?;
        let mut app = CachedArgs::<IdEv>::init(
            &mut state.cx,
            &typ,
            None,
            &Scope::root(),
            &from,
            top,
        )?;
        state.event.view = View::Birth;
        state.rt.store_insert(
            state.rt.var_of(arg_id),
            graphix_compiler::TagValue::fired(val),
        );
        {
            let mut view = state.view();
            let tv = app.update(&mut view, &mut from);
            assert!(!tv.tag().is_bottom());
        }
        // Release the store's reference so only CachedArgs holds the Probe.
        state.rt.store_remove(state.rt.var_of(arg_id));
        from.clear();
        assert_eq!(drops.load(Ordering::Relaxed), 0);
        {
            let mut view = state.view();
            app.sleep(&mut view);
            app.reborn(&mut view);
        }
        assert_eq!(
            drops.load(Ordering::Relaxed),
            1,
            "CachedArgs::reborn must drop cached heap values"
        );
        Ok(())
    }

    #[test]
    fn cached_args_reborn_clears_last_result_for_sync_builtin() -> Result<()> {
        use crate::CachedArgs;
        use graphix_compiler::{
            BuiltIn, Scope, View, effects::Effect, expr::ExprId, node::genn,
        };

        #[derive(Debug, Default)]
        struct SyncCounterEv(i64);
        impl crate::ImageState for SyncCounterEv {
            fn image_encode(
                &self,
                _buf: &mut graphix_compiler::image::ImageBuf,
            ) -> std::result::Result<(), netidx_core::pack::PackError> {
                Ok(())
            }

            fn image_decode(
                _ctx: &mut graphix_compiler::ExecCtx<'_>,
                _buf: &mut &[u8],
            ) -> std::result::Result<Self, netidx_core::pack::PackError> {
                Ok(Self::default())
            }
        }
        impl EvalCached for SyncCounterEv {
            const EFFECT: Effect = Effect::Sync;
            const NAME: &str = "test_reborn_sync_counter";

            fn eval(
                &mut self,
                _ctx: &mut graphix_compiler::ExecCtx<'_>,
                from: &CachedVals,
            ) -> Option<Value> {
                let _ = from.value(0)?;
                self.0 += 1;
                Some(Value::I64(self.0))
            }
        }

        let mut state = GXRt::new_state()?;
        let arg_id = BindId::new();
        let top = ExprId::new();
        let mut from = vec![genn::reference(&mut state.cx, arg_id, Type::Any, top)];
        let typ = parse_fn_type("fn(x: Any) -> i64")?;
        let mut app = CachedArgs::<SyncCounterEv>::init(
            &mut state.cx,
            &typ,
            None,
            &Scope::root(),
            &from,
            top,
        )?;
        state.rt.store_insert(
            state.rt.var_of(arg_id),
            graphix_compiler::TagValue::fired(Value::I64(10)),
        );
        state.event.view = View::Birth;
        {
            let mut view = state.view();
            let tv = app.update(&mut view, &mut from);
            assert_eq!(tv.value_cloned(), Value::I64(1));
        }
        // Stand arg_id with Stamp::NEVER so it reads quiet standing under View::Reborn.
        state.rt.store_put(
            state.rt.var_of(arg_id),
            Some((
                graphix_compiler::TagValue::tagged(
                    Value::I64(10),
                    graphix_compiler::Tag::STALE,
                ),
                graphix_compiler::branch::Stamp::NEVER,
            )),
        );
        state.event.view = View::Reborn;
        {
            let mut view = state.view();
            app.sleep(&mut view);
            app.reborn(&mut view);
            let tv = app.update(&mut view, &mut from);
            assert_eq!(
                tv.value_cloned(),
                Value::I64(2),
                "CachedArgs::reborn must clear last_result so Effect::Sync re-evaluates quietly on rebirth"
            );
        }
        Ok(())
    }

    crate::run!(
        all_abstract_ref_in_lambda_agrees_across_modes,
        r#"{
            type W = Abstract<&i64>;
            let f = |p: W, q: W| all(p, q);
            let x = 7;
            let r = f(W(&x), W(&x));
            *(r.0)
        }"#,
        prints("i64:7");
        FuseExpect::None
    );

    crate::run!(
        range_large_span_streams_lazily,
        r#"{
            let r = range(0, 100000000)$;
            select r { 3 => r, _ => never() }
        }"#,
        prints("i64:3")
    );

    crate::run!(
        range_error_queues_behind_in_flight_elements,
        r#"{
            let mut j = 5;
            let r = range(0, j);
            j <- select r { 2 => -1, _ => never() };
            let mut log = "";
            log <- select r {
                i64 as n => n ~ "[log][n],",
                error as _ => never()
            };
            select r { error as e => e ~ log, _ => never() }
        }"#,
        prints(r#""0,1,2,3,4,""#);
        FuseExpect::None
    );

    #[test]
    fn filter_and_handler_decode_reject_mismatched_arities() -> Result<()> {
        use crate::Handler;
        use graphix_compiler::{
            BuiltIn, Scope, TypArc,
            expr::ExprId,
            image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
            node::{ErrorRelay, genn},
            typ::FnType,
        };
        use netidx_core::pack::{Pack, PackError, encode_varint};

        let mut src = GXRt::new_state()?;
        let fn0 = TypArc::new(parse_fn_type("fn() -> bool")?);
        let fn1 = TypArc::new(parse_fn_type("fn(x: i64) -> bool")?);
        let fn2 = TypArc::new(parse_fn_type("fn(x: i64, y: i64) -> bool")?);
        let cb0 =
            genn::Callback::new(&mut src.cx, &Scope::root(), &fn0, &[], ExprId::new())?;
        let cb1 = genn::Callback::new(
            &mut src.cx,
            &Scope::root(),
            &fn1,
            &["x"],
            ExprId::new(),
        )?;
        let (relay, _) = ErrorRelay::new(&mut src.cx, &Scope::root(), ExprId::new());
        let dummy_from = |n: usize| -> Vec<Node> {
            (0..n).map(|_| genn::constant(Value::Null, Type::Bottom)).collect()
        };

        // Filter::image_decode must reject wrong `from.len()` and `pred.args().len() != 1`.
        let decode_filter =
            |cb: &genn::Callback, from_len: usize| -> Result<_, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || cb.image_encode(&mut buf))?;
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
                let mut dst = GXRt::new_state().expect("state");
                let from = dummy_from(from_len);
                let mut dec = shared.lock();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    Filter::image_decode(&mut dst.view(), &from, &mut slice)
                })
            };
        assert!(decode_filter(&cb1, 2).is_ok());
        assert!(matches!(decode_filter(&cb1, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_filter(&cb0, 2), Err(PackError::InvalidFormat)));

        // Handler::image_decode must reject `call.args().len() != 1` and `ftyp.args.len() != 1`.
        let decode_handler =
            |cb: &genn::Callback, ftyp: &FnType| -> Result<_, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                    cb.image_encode(&mut buf)?;
                    relay.image_encode(&mut buf)?;
                    BindId::new().encode(&mut buf)?;
                    ftyp.encode(&mut buf)?;
                    graphix_compiler::image::scope_encode(&Scope::root(), &mut buf)?;
                    ExprId::new().encode(&mut buf)
                })?;
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
                let mut dst = GXRt::new_state().expect("state");
                let mut dec = shared.lock();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    Handler::<tokio::sync::oneshot::Sender<Value>>::image_decode(
                        &mut dst.view(),
                        &mut slice,
                    )
                })
            };
        assert!(decode_handler(&cb1, &fn1).is_ok());
        assert!(matches!(decode_handler(&cb0, &fn1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_handler(&cb1, &fn0), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_handler(&cb1, &fn2), Err(PackError::InvalidFormat)));

        // CachedVals::image_decode must reject absurd varints without OOM and
        // enforce `n == from.len()`.
        let mut huge = ImageBuf::default();
        encode_varint(1u64 << 50, &mut huge);
        let huge_bytes = huge.freeze();
        let mut slice = &huge_bytes[..];
        assert!(matches!(
            CachedVals::image_decode(&dummy_from(1), &mut slice),
            Err(PackError::InvalidFormat)
        ));
        let cv = CachedVals::new(&dummy_from(2));
        let mut buf = ImageBuf::default();
        cv.image_encode(&mut buf)?;
        let bytes = buf.freeze();
        let mut slice = &bytes[..];
        assert!(CachedVals::image_decode(&dummy_from(2), &mut slice).is_ok());
        let mut slice = &bytes[..];
        assert!(matches!(
            CachedVals::image_decode(&dummy_from(1), &mut slice),
            Err(PackError::InvalidFormat)
        ));
        Ok(())
    }

    #[test]
    fn error_relay_and_callback_do_not_add_lexical_binds() -> Result<()> {
        use graphix_compiler::{
            Scope, TypArc,
            expr::ExprId,
            node::{ErrorRelay, genn},
        };

        let mut state = GXRt::new_state()?;
        let lexical_count = |state: &graphix_compiler::ExecState| -> usize {
            (&state.cx.env.lexical.binds).into_iter().map(|(_, ns)| ns.len()).sum()
        };
        let before = lexical_count(&state);
        let fn1 = TypArc::new(parse_fn_type("fn(x: i64) -> i64")?);
        let scope = Scope::root().append_block("fn", 1);
        let (mut relay_compile, rscope) =
            ErrorRelay::new(&mut state.cx, &scope, ExprId::new());
        let (mut relay_rt, rtscope) =
            ErrorRelay::new_runtime(&mut state.cx, &scope, ExprId::new());
        let mut cb_new =
            genn::Callback::new(&mut state.cx, &rscope, &fn1, &["x"], ExprId::new())?;
        let mut cb_val = genn::Callback::of_value(
            &mut state.cx,
            &rtscope,
            &fn1,
            &["x"],
            Value::Null,
            ExprId::new(),
        )?;
        assert_eq!(lexical_count(&state), before);

        let mut view = state.view();
        cb_val.delete(&mut view);
        cb_new.delete(&mut view);
        relay_rt.delete(&mut view);
        relay_compile.delete(&mut view);
        assert_eq!(lexical_count(&state), before);
        Ok(())
    }
}

mod callable_park_core_test {
    use anyhow::{Context, Result};
    use arcstr::ArcStr;
    use enumflags2::BitFlags;
    use graphix_compiler::{
        CFlag, Scope,
        expr::ModPath,
        rt::{GXEvent, GXHandle},
    };
    use netidx_value::{ValArray, Value};
    use std::time::Duration;
    use tokio::{sync::mpsc as tmpsc, time::timeout};

    async fn start_core(
        disable_fusion: bool,
        reuse: bool,
    ) -> Result<(GXHandle, tmpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>)>
    {
        let (tx, rx) = tmpsc::channel(256);
        let mut flags = BitFlags::from(CFlag::BindBuiltins);
        if disable_fusion {
            flags |= CFlag::FusionDisabled;
        }
        let cfg = crate::testing::config(tx, &[&crate::P], vec![], |ctx| {
            ctx.control.set_callable_reuse(reuse);
        })?
        .flags(flags);
        let ctx = crate::testing::TestCtx::start(cfg).await?;
        Ok((ctx.rt, rx))
    }

    async fn lookup(gx: &GXHandle, name: &str) -> Result<Value> {
        let env = gx.get_env().await?;
        let r =
            gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name])).await?;
        r.last.clone().with_context(|| format!("{name} has no value"))
    }

    #[tokio::test(flavor = "current_thread")]
    async fn core_builtins_opt_in_and_rebirth_match_fresh() -> Result<()> {
        async fn run_case(
            src: &str,
            args: &[i64],
            reuse: bool,
            no_fuse: bool,
        ) -> Result<(Vec<Value>, usize)> {
            let (gx, mut rx) = start_core(no_fuse, reuse).await?;
            let _m = gx.compile(ArcStr::from(src)).await?;
            gx.wait_idle().await?;
            let fv = lookup(&gx, "f").await?;
            let mut out = Vec::new();
            let mut parked_between = 0usize;
            for round in 0..2 {
                let c = gx.compile_callable(fv.clone()).await?;
                let ans = c.answer;
                gx.wait_idle().await?;
                while rx.try_recv().is_ok() {}
                for &a in args {
                    c.call_answered(ValArray::from_iter_exact(
                        [Value::I64(a)].into_iter(),
                    ))?;
                    let v = timeout(Duration::from_secs(5), async {
                        while let Some(mut b) = rx.recv().await {
                            for e in b.drain(..) {
                                if let GXEvent::Updated(id, v) = e
                                    && id == ans
                                {
                                    return Some(v);
                                }
                            }
                        }
                        None
                    })
                    .await?
                    .context("callable did not answer")?;
                    out.push(v);
                }
                drop(c);
                gx.wait_idle().await?;
                if round == 0 {
                    parked_between = gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await?;
                }
            }
            gx.shutdown().await;
            Ok((out, parked_between))
        }

        let cases = [
            ("count", "let f = |c: i64| count(c);", true),
            ("uniq", "let f = |c: i64| uniq(c / 10);", true),
            ("once", "let f = |c: i64| once(c);", true),
            ("take", "let f = |c: i64| take(#n: 2, c);", true),
            ("skip", "let f = |c: i64| skip(#n: 2, c);", true),
            (
                "hold",
                "let f = |c: i64| hold(#clock: c, select c { 1 => 10, _ => never() });",
                true,
            ),
            ("math_floor", "let f = |c: i64| math::floor(cast<f64>(c)$ + 0.5);", true),
            ("filter_no_park", "let f = |c: i64| filter(c, |x| x > 1);", false),
            ("seq_no_park", "let f = |c: i64| seq c { c + 1 };", false),
        ];
        for no_fuse in [false, true] {
            for (name, src, expect_park) in cases {
                let (fresh, parked_off) =
                    run_case(src, &[1, 2, 12, 15], false, no_fuse).await?;
                let (reused, parked_on) =
                    run_case(src, &[1, 2, 12, 15], true, no_fuse).await?;
                assert_eq!(parked_off, 0, "{name} parked with reuse off");
                assert_eq!(
                    parked_on,
                    usize::from(expect_park),
                    "{name} parking mismatch (no_fuse={no_fuse})"
                );
                assert_eq!(
                    fresh, reused,
                    "{name} revived answer diverged from fresh (no_fuse={no_fuse})"
                );
            }
        }
        Ok(())
    }
}
