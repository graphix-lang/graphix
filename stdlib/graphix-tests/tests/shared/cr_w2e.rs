//! Runtime and debugger integration regression pins for Wave 2-E CRs:
//! `c-rt-01`, `c-rt-02`, `c-rt-03`, `c-rt-04`, `rt-07`, `rt-08`,
//! `x-debugger-03`, `c-debug-03`, `c-debug-04`, `c-debug-05`.

use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    BindId, PruneMode, StopCause,
    expr::{ModPath, VfsEntry},
    rt::{
        CompRes,
        debug::{
            Client, Debugger,
            proto::{Binding, Command, Outcome, Reply, When, Why},
        },
    },
};
use graphix_package_core::{
    ExitRequest,
    testing::{Events, Mode, TestCtx, fixture_runtime, next_update},
};
use netidx_value::{ValArray, Value};
use std::time::Duration;
use tokio::{
    io::{AsyncWriteExt, DuplexStream},
    task::JoinHandle,
    time::timeout,
};

struct Running {
    ctx: TestCtx,
    events: Events,
    program: CompRes,
    debugger: Debugger,
}

struct Session {
    client: Client<DuplexStream>,
    served: JoinHandle<Result<()>>,
}

async fn start_with(
    files: impl IntoIterator<Item = (&'static str, String)>,
    program: &str,
    mode: Mode,
    setup: impl FnOnce(&mut graphix_compiler::ExecState),
) -> Result<Running> {
    let vfs = files.into_iter().map(|(k, v)| (k, VfsEntry::from(ArcStr::from(v))));
    let (ctx, events) = fixture_runtime(vfs, crate::TEST_REGISTER, mode, setup).await?;
    let program = ctx.rt.compile(ArcStr::from(program)).await?;
    let debugger = Debugger::new(ctx.rt.clone());
    Ok(Running { ctx, events, program, debugger })
}

impl Running {
    async fn attach(&self) -> Result<Session> {
        let (ours, theirs) = tokio::io::duplex(1 << 16);
        let debugger = self.debugger.clone();
        let served = tokio::spawn(async move { debugger.serve(theirs).await });
        Ok(Session { client: Client::connect(ours).await?, served })
    }

    fn bind_id(&self, path: &[&str]) -> Result<BindId> {
        let mp = ModPath::from_iter(path.iter().copied());
        self.program
            .env
            .lookup_bind(&ModPath::root(), &mp)?
            .map(|(_, b)| b.id)
            .ok_or_else(|| anyhow!("missing binding {}", path.join("::")))
    }

    async fn shutdown(self) {
        let Running { ctx, mut events, program, debugger } = self;
        drop((program, debugger));
        ctx.shutdown().await;
        while events.recv().await.is_some() {}
    }
}

impl Session {
    async fn print(&mut self, target: &str) -> Result<Binding> {
        match self.client.request(Command::Print { target: target.into() }).await? {
            Reply::Bindings { mut bindings, .. } if bindings.len() == 1 => {
                Ok(bindings.pop().unwrap())
            }
            other => bail!("expected single binding for {target}: {other:?}"),
        }
    }

    async fn set_err(&mut self, target: &str, value: &str) -> Result<ArcStr> {
        match self
            .client
            .ask(Command::Set { target: target.into(), value: value.into() })
            .await?
        {
            Outcome::Err(e) => Ok(e),
            Outcome::Ok(r) => bail!("expected set {target} = {value} to fail, got {r:?}"),
        }
    }

    async fn set_ok(&mut self, target: &str, value: &str) -> Result<()> {
        match self
            .client
            .request(Command::Set { target: target.into(), value: value.into() })
            .await?
        {
            Reply::Set { .. } => Ok(()),
            other => bail!("expected Set reply: {other:?}"),
        }
    }

    async fn info(&mut self) -> Result<graphix_compiler::rt::debug::proto::Info> {
        match self.client.request(Command::Info).await? {
            Reply::Info { info } => Ok(info),
            other => bail!("expected Info reply: {other:?}"),
        }
    }

    async fn close(self) -> Result<()> {
        drop(self.client);
        let _ = self.served.await?;
        Ok(())
    }
}

/// Pins `c-rt-01`: external admission rejects `Bottom`, `Array<Bottom>`, mismatched
/// `ByRef` referent types/mutability (including static `&i64` narrowing over `&mut i64`),
/// `&mut` invariance widening, and wrong `LambdaDef` signatures across debugger `set`,
/// `GXHandle::set`, and `Callable::call`, while keeping `Any` open.
#[tokio::test(flavor = "multi_thread")]
async fn admits_rejects_bottom_unbound_bad_byref_and_bad_fn() -> Result<()> {
    const PROG: &str = r#"
let x = never();
let a = any(x, 1);
let y = a + 1;
let arr = [];
let arr_b = any(arr, [1]);
let arr_y = #[native] array::map(arr_b, |n| n + 1);
let mut s = "hello";
let rs = &mut s;
let mut n = 1;
let rn = &n;
let rn_narrow: &i64 = &mut n;
let mut mut_n = 2;
let p = &mut mut_n;
let mut u: [i64, string] = 1;
let p_union_mut: &mut [i64, string] = &mut u;
let p_union_shared: &[i64, string] = &u;
let trigger = 0;
let _ = select trigger { k if k == 1 => *p <- k ~ 42, _ => never() };
let f_i64: fn(i64) -> i64 = |v: i64| v + 1;
let f_i64_str: fn(i64) -> string = |v: i64| "[v]";
let id_poly = |v| v;
let bad_fn = |v: string| v;
let any_slot: Any = 0;
let cb_mut = |r: &mut i64| *r;
let cb_fn = |g: fn(i64) -> i64| g(5);
(y, arr_y, str::len(s), n, f_i64(10), any_slot)
"#;
    for mode in [Mode::Interp, Mode::Jit] {
        let mut rt = start_with([], PROG, mode, |_| {}).await?;
        let out = rt.program.exprs.last().unwrap().id;
        let _ = next_update(&rt.ctx.rt, &mut rt.events, out).await?;
        let mut s = rt.attach().await?;

        // 1. Bottom and Array<Bottom>
        let err = s.set_err("x", "\"boom\"").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        let err = s.set_err("arr", "[\"boom\"]").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        // Empty array still fits Array<_>
        s.set_ok("arr", "[]").await?;

        // 2. ByRef referent mismatch, mutability mismatch, static narrowing, and invariance
        let err = s.set_err("p", "rs").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        let err = s.set_err("p", "rn").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        let err = s.set_err("p", "rn_narrow").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        let err = s.set_err("p_union_mut", "p").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        // &mut i64 -> &[i64, string] is sound (&mut <: & and covariance)
        s.set_ok("p_union_shared", "p").await?;

        // 3. Function signatures: reject wrong monomorphic and uninstantiable poly, admit valid poly
        let err = s.set_err("f_i64", "bad_fn").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        let err = s.set_err("f_i64_str", "id_poly").await?;
        assert!(err.contains("is not a"), "{mode:?}: {err}");
        s.set_ok("f_i64", "id_poly").await?;
        assert_eq!(s.print("y").await?.value.as_deref(), Some("2"));

        // 4. Any stays open
        s.set_ok("any_slot", "\"hello\"").await?;
        s.set_ok("any_slot", "rn").await?;

        // 5. Verify GXHandle::set rejects Bottom directly without panicking FusedKernel
        let x_id = rt.bind_id(&["x"])?;
        rt.ctx.rt.set(x_id, Value::String(literal!("boom")))?;
        rt.ctx.rt.wait_idle().await?;
        assert_eq!(s.print("x").await?.value, None);

        // 6. Verify Callable::call rejects mismatched ByRef and Fn arguments
        let (cb_mut_val, cb_fn_val, rn_val, rs_val, p_val, bad_fn_val, id_poly_val) = rt
            .ctx
            .rt
            .with_ctx({
                let cb_mut_id = rt.bind_id(&["cb_mut"])?;
                let cb_fn_id = rt.bind_id(&["cb_fn"])?;
                let rn_id = rt.bind_id(&["rn"])?;
                let rs_id = rt.bind_id(&["rs"])?;
                let p_id = rt.bind_id(&["p"])?;
                let bad_fn_id = rt.bind_id(&["bad_fn"])?;
                let id_poly_id = rt.bind_id(&["id_poly"])?;
                move |ctx| {
                    let get = |id| ctx.rt.store_value(ctx.rt.var_of(id)).unwrap();
                    (
                        get(cb_mut_id),
                        get(cb_fn_id),
                        get(rn_id),
                        get(rs_id),
                        get(p_id),
                        get(bad_fn_id),
                        get(id_poly_id),
                    )
                }
            })
            .await?;

        let c_mut = rt.ctx.rt.compile_callable(cb_mut_val).await?;
        assert!(
            c_mut.call(ValArray::from_iter_exact([rn_val].into_iter())).await.is_err()
        );
        assert!(
            c_mut.call(ValArray::from_iter_exact([rs_val].into_iter())).await.is_err()
        );
        c_mut.call(ValArray::from_iter_exact([p_val].into_iter())).await?;

        let c_fn = rt.ctx.rt.compile_callable(cb_fn_val).await?;
        assert!(
            c_fn.call(ValArray::from_iter_exact([bad_fn_val].into_iter())).await.is_err()
        );
        c_fn.call(ValArray::from_iter_exact([id_poly_val].into_iter())).await?;

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `c-rt-02`: writes targeting a widened module `val` (`val x: [i64, string]`
/// over `let x: i64 = 1`, scalar and composite `Array`) are refused when they violate
/// the narrower joined inner binding.
#[tokio::test(flavor = "multi_thread")]
async fn admits_rejects_write_violating_narrower_joined_module_binding() -> Result<()> {
    let files = [
        ("/m.gxi", "val x: [i64, string];\nval y: i64;\n".to_owned()),
        ("/m.gx", "let x: i64 = 1;\nlet y = x + 1;\n".to_owned()),
        ("/m_arr.gxi", "val x: Array<[i64, string]>;\nval y: Array<i64>;\n".to_owned()),
        (
            "/m_arr.gx",
            "let x: Array<i64> = [1];\nlet y = #[native] array::map(x, |n| n + 1);\n"
                .to_owned(),
        ),
    ];
    const MAIN: &str = "mod m;\nmod m_arr;\n(m::y, m_arr::y)";
    for mode in [Mode::Interp, Mode::Jit] {
        let mut rt = start_with(files.clone(), MAIN, mode, |_| {}).await?;
        let out = rt.program.exprs.last().unwrap().id;
        let _ = next_update(&rt.ctx.rt, &mut rt.events, out).await?;
        let mut s = rt.attach().await?;

        // Debugger Command::Set on widened outer val must be refused against inner i64 / Array<i64>
        let err = s.set_err("m::x", "\"boom\"").await?;
        assert!(err.contains("is not a i64"), "{mode:?}: {err}");
        let err = s.set_err("m_arr::x", "[\"boom\"]").await?;
        assert!(err.contains("is not a Array<i64>"), "{mode:?}: {err}");

        // Direct GXHandle::set on outer val must also be refused without panicking or corrupting
        let mx_id = rt.bind_id(&["m", "x"])?;
        let arrx_id = rt.bind_id(&["m_arr", "x"])?;
        rt.ctx.rt.set(mx_id, Value::String(literal!("boom")))?;
        rt.ctx.rt.set(
            arrx_id,
            Value::Array(ValArray::from_iter_exact(
                [Value::String(literal!("boom"))].into_iter(),
            )),
        )?;
        rt.ctx.rt.wait_idle().await?;
        assert_eq!(s.print("m::y").await?.value.as_deref(), Some("2"));
        assert_eq!(s.print("m_arr::y").await?.value.as_deref(), Some("[2]"));

        // Valid narrowed values still land cleanly
        s.set_ok("m::x", "41").await?;
        s.set_ok("m_arr::x", "[9]").await?;
        assert_eq!(s.print("m::y").await?.value.as_deref(), Some("42"));
        assert_eq!(s.print("m_arr::y").await?.value.as_deref(), Some("[10]"));

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `c-rt-03`: untyped embedder `set_deref` place patches are validated at delivery
/// against the actual produced root (after earlier queued writes land), never failing
/// open when the pre-batch root is bottom, empty, or switches union variants.
#[tokio::test(flavor = "multi_thread")]
async fn set_deref_place_patch_validated_at_delivery_against_queued_root() -> Result<()> {
    const PROG: &str = r#"
let mut st: { x: i64 } = never();
let rst = &mut st.x;
let mut arr: Array<i64> = [];
let rarr = &mut arr[0];
let mut u: [{ a: i64 }, { a: string }] = { a: "init" };
let ru = &mut u.a;
let sum = #[native] (st.x + array::fold(arr, 0, |acc, v| acc + v));
(st, arr, u, sum)
"#;
    for mode in [Mode::Interp, Mode::Jit] {
        let rt = start_with([], PROG, mode, |_| {}).await?;
        rt.ctx.rt.wait_idle().await?;
        let st_id = rt.bind_id(&["st"])?;
        let rst_id = rt.bind_id(&["rst"])?;
        let arr_id = rt.bind_id(&["arr"])?;
        let rarr_id = rt.bind_id(&["rarr"])?;
        let u_id = rt.bind_id(&["u"])?;
        let ru_id = rt.bind_id(&["ru"])?;

        let (rst_cell, rarr_cell, ru_cell) = rt
            .ctx
            .rt
            .with_ctx(move |ctx| {
                let cell = |id| {
                    let v = ctx.rt.store_value(ctx.rt.var_of(id)).unwrap();
                    graphix_compiler::reference::cell(&v).unwrap()
                };
                (cell(rst_id), cell(rarr_id), cell(ru_id))
            })
            .await?;

        // Case 1: bottom struct initialized by queued set + bad patch in same burst -> bad patch refused
        let init_struct = graphix_compiler::rep::structure_of_fields([
            graphix_compiler::rep::make_field(literal!("x"), Value::I64(10)),
        ]);
        rt.ctx.rt.set(st_id, init_struct)?;
        rt.ctx.rt.set_deref(rst_cell, Value::String(literal!("bad")))?;
        // Case 2: empty array resized by queued set + bad patch in same burst -> bad patch refused
        rt.ctx.rt.set(
            arr_id,
            Value::Array(ValArray::from_iter_exact([Value::I64(5)].into_iter())),
        )?;
        rt.ctx.rt.set_deref(rarr_cell, Value::String(literal!("bad")))?;
        // Case 3: union root switched + invalid patch (bool fits neither variant) -> refused
        let int_variant = graphix_compiler::rep::structure_of_fields([
            graphix_compiler::rep::make_field(literal!("a"), Value::I64(7)),
        ]);
        rt.ctx.rt.set(u_id, int_variant)?;
        rt.ctx.rt.set_deref(ru_cell, Value::Bool(true))?;
        rt.ctx.rt.wait_idle().await?;

        let mut s = rt.attach().await?;
        assert_eq!(s.print("sum").await?.value.as_deref(), Some("15"));
        assert_eq!(s.print("u").await?.value.as_deref(), Some("{a: 7}"));

        // Valid patches land cleanly
        rt.ctx.rt.set_deref(rst_cell, Value::I64(20))?;
        rt.ctx.rt.set_deref(rarr_cell, Value::I64(22))?;
        rt.ctx.rt.wait_idle().await?;
        assert_eq!(s.print("sum").await?.value.as_deref(), Some("42"));

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `rt-07`: `GXRt::notify_set` marks `Prune` boundaries (even unpaused via
/// `with_ctx`), and program boundaries / wakeups parked before or during held quiet
/// debugger cycles are re-marked on resume under `PruneMode::Audit`.
#[tokio::test(flavor = "multi_thread")]
async fn notify_set_and_held_cycle_preserve_prune_boundary_marks() -> Result<()> {
    const PROG: &str = r#"
let gate = true;
let x = 1;
let out = select gate {
    true => { let y = x + 10; y },
    false => 0
};
out
"#;
    for prune_mode in [PruneMode::On, PruneMode::Audit] {
        let mut rt = start_with([], PROG, Mode::Interp, move |ctx| {
            ctx.control.set_prune_mode(prune_mode);
        })
        .await?;
        let out_expr = rt.program.exprs.last().unwrap().id;
        assert_eq!(
            next_update(&rt.ctx.rt, &mut rt.events, out_expr).await?,
            Value::I64(11)
        );
        let x_id = rt.bind_id(&["x"])?;

        // 1. Direct with_ctx store_insert + notify_set unpaused must mark Prune boundaries
        rt.ctx
            .rt
            .with_ctx(move |ctx| {
                let var = ctx.rt.var_of(x_id);
                ctx.rt
                    .store_insert(var, graphix_compiler::TagValue::fired(Value::I64(2)));
                ctx.rt.notify_set(var);
            })
            .await?;
        assert_eq!(
            timeout(
                Duration::from_secs(5),
                next_update(&rt.ctx.rt, &mut rt.events, out_expr),
            )
            .await??,
            Value::I64(12)
        );

        // 2. Pause, trigger a program wakeup + notify_set, run several quiet debugger
        //    eval cycles (advancing ctx.rt.cycle), then resume under PruneMode::Audit.
        let mut s = rt.attach().await?;
        s.client.request(Command::Pause).await?;
        rt.ctx
            .rt
            .with_ctx(move |ctx| {
                let var = ctx.rt.var_of(x_id);
                ctx.rt.notify_set(var);
            })
            .await?;
        rt.ctx.rt.set(x_id, Value::I64(5))?;
        for k in 0..3 {
            let reply = s
                .client
                .request(Command::Eval { text: format!("100 + {k}").into() })
                .await?;
            assert!(matches!(reply, Reply::Evaled { .. }));
        }
        s.client.request(Command::Continue).await?;
        assert_eq!(
            timeout(
                Duration::from_secs(5),
                next_update(&rt.ctx.rt, &mut rt.events, out_expr),
            )
            .await??,
            Value::I64(15)
        );
        assert_eq!(s.print("out").await?.value.as_deref(), Some("15"));

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `x-debugger-03`: quiet debugger cycles (`eval`) while held at a breakpoint
/// do not advance `last_program_cycle`, so `SeqMachine::update_serial` never drops
/// awaited events from the trigger's cycle.
#[tokio::test(flavor = "multi_thread")]
async fn quiet_debugger_cycles_do_not_drop_seq_await_events() -> Result<()> {
    const PROG: &str = r#"
let n = 0;
let e = n * 10;
let r = seq n {
    let v = await(e);
    v + 1
};
r
"#;
    for mode in [Mode::Interp, Mode::Jit] {
        let mut rt = start_with([], PROG, mode, |_| {}).await?;
        let out = rt.program.exprs.last().unwrap().id;
        assert_eq!(next_update(&rt.ctx.rt, &mut rt.events, out).await?, Value::I64(1));
        let n_id = rt.bind_id(&["n"])?;

        let mut s = rt.attach().await?;
        s.client
            .request(Command::Break { target: "n".into(), when: When::Value })
            .await?;

        for step in 1i64..=4 {
            rt.ctx.rt.set(n_id, Value::I64(step))?;
            assert!(matches!(
                s.client.request(Command::Wait).await?,
                Reply::Paused { .. }
            ));
            // Run multiple quiet eval cycles while held
            let _ = s.client.request(Command::Eval { text: literal!("n + 1") }).await?;
            let _ = s.client.request(Command::Eval { text: literal!("e + 2") }).await?;
            assert!(matches!(s.client.request(Command::Continue).await?, Reply::Running));
            let got = timeout(
                Duration::from_secs(5),
                next_update(&rt.ctx.rt, &mut rt.events, out),
            )
            .await??;
            assert_eq!(got, Value::I64(step * 10 + 1), "{mode:?} step {step}");
        }

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `c-debug-05`: while held (`pause`), `GX::run` stops polling spawned tasks
/// so finished tasks stay in `rt.tasks` (`info.tasks`) until `continue`.
#[tokio::test(flavor = "multi_thread")]
async fn held_runtime_does_not_poll_spawned_tasks() -> Result<()> {
    const PROG: &str = "let n = 0;\nn";
    let mut rt = start_with([], PROG, Mode::Interp, |_| {}).await?;
    let out = rt.program.exprs.last().unwrap().id;
    assert_eq!(next_update(&rt.ctx.rt, &mut rt.events, out).await?, Value::I64(0));
    let n_id = rt.bind_id(&["n"])?;

    let mut s = rt.attach().await?;
    s.client.request(Command::Pause).await?;

    let (done_tx, done_rx) = tokio::sync::oneshot::channel();
    rt.ctx
        .rt
        .with_ctx(move |ctx| {
            ctx.rt.spawn_var(async move {
                let _ = done_tx.send(());
                (n_id, Value::I64(77))
            });
        })
        .await?;
    done_rx.await?;
    // Drive a debugger round-trip while paused: task must NOT be drained while held
    assert_eq!(s.print("n").await?.value.as_deref(), Some("0"));
    let info = s.info().await?;
    assert!(info.held);
    assert_eq!(info.tasks, 1, "held runtime must not poll/drain rt.tasks");

    // Resume: task completes and updates `n`
    s.client.request(Command::Continue).await?;
    let got =
        timeout(Duration::from_secs(5), next_update(&rt.ctx.rt, &mut rt.events, out))
            .await??;
    assert_eq!(got, Value::I64(77));

    s.close().await?;
    rt.shutdown().await;
    Ok(())
}

/// Pins `c-rt-04`: `Control::interrupted()` (activation budget abort) takes strict
/// precedence over `sys::exit(0)` in the same cycle, never calling `std::process::exit`
/// and never entering `run_exited` to falsely tell debugger sessions "the program has exited".
#[tokio::test(flavor = "multi_thread")]
async fn interrupt_takes_precedence_over_exit_in_same_cycle() -> Result<()> {
    const PROG: &str = r#"
let trigger = 0;
let rec boom = |n: i64| -> i64 select n { 0 => 0, n => 1 + boom(n + 1) };
let _ = select trigger { k if k == 1 => sys::exit(k ~ 0), _ => never() };
let _ = select trigger { k if k == 1 => boom(k), _ => never() };
trigger
"#;
    // Subcase A: with ExitRequest (debugger sees "the program has ended", not "exited")
    let (exit_req, _exit_rx) = ExitRequest::new();
    let mut rt = start_with([], PROG, Mode::Interp, move |ctx| {
        ctx.control.set_activation_budget(100);
        ctx.libstate.set(exit_req);
    })
    .await?;
    let out = rt.program.exprs.last().unwrap().id;
    assert_eq!(next_update(&rt.ctx.rt, &mut rt.events, out).await?, Value::I64(0));
    let mut s = rt.attach().await?;
    let err = s.set_err("trigger", "1").await?;
    assert!(
        err.contains("the program has ended"),
        "expected 'the program has ended', got: {err}"
    );
    assert!(
        !err.contains("exited"),
        "interrupt must not falsely report program exit: {err}"
    );
    assert_eq!(rt.ctx.rt.control().stopped_by(), Some(StopCause::Activations));
    s.close().await?;
    rt.shutdown().await;

    // Subcase B: WITHOUT ExitRequest — must NOT call std::process::exit(0)
    let mut rt2 = start_with([], PROG, Mode::Interp, |ctx| {
        ctx.control.set_activation_budget(100);
    })
    .await?;
    let out2 = rt2.program.exprs.last().unwrap().id;
    assert_eq!(next_update(&rt2.ctx.rt, &mut rt2.events, out2).await?, Value::I64(0));
    let trig_id = rt2.bind_id(&["trigger"])?;
    rt2.ctx.rt.set(trig_id, Value::I64(1))?;
    let _ = rt2.ctx.rt.wait_idle().await;
    assert_eq!(rt2.ctx.rt.control().stopped_by(), Some(StopCause::Activations));
    rt2.shutdown().await;
    Ok(())
}

/// Pins `rt-08`: debugger `break <var> == <expr>` normalizes reference targets via
/// `ExecCtx::ref_targets` across `&T`, place refs (`&a[i]`), and `Abstract` payloads
/// without custom `Eq`, and prints clean user-facing `shown` values in `info`.
#[tokio::test(flavor = "multi_thread")]
async fn debugger_break_equals_resolves_reference_targets() -> Result<()> {
    const PROG: &str = r#"
type BoxRef = Abstract<&i64>;
let a = 1;
let b = 2;
let r = &a;
let arr = [10, 20];
let i = 0;
let p = &arr[i];
let br = BoxRef(&a);
(r, p, br)
"#;
    for mode in [Mode::Interp, Mode::Jit] {
        let mut rt = start_with([], PROG, mode, |_| {}).await?;
        let out = rt.program.exprs.last().unwrap().id;
        let _ = next_update(&rt.ctx.rt, &mut rt.events, out).await?;
        let mut s = rt.attach().await?;

        // Case 1: break r == &b fires when set r = &b
        let Reply::Watching { watch: w1, .. } = s
            .client
            .request(Command::Break {
                target: "r".into(),
                when: When::Equals { value: literal!("&b") },
            })
            .await?
        else {
            bail!("expected Watching")
        };
        let info = s.info().await?;
        assert!(!info.held);
        let w1_info = info.watching.iter().find(|w| w.watch == w1).unwrap();
        assert!(
            matches!(&w1_info.breaks, Some(When::Equals { value }) if !value.contains('[')),
            "info must show printed ref, not internal target array: {:?}",
            w1_info.breaks
        );

        s.set_ok("r", "&b").await?;
        assert!(s.info().await?.held, "{mode:?}: break r == &b must hold");
        s.client.request(Command::Unwatch { watch: w1 }).await?;
        s.client.request(Command::Continue).await?;

        // Case 2: break p == p at i=0 must NOT break when i changes to 1, and MUST break on return to 0
        let Reply::Watching { watch: w2, .. } = s
            .client
            .request(Command::Break {
                target: "p".into(),
                when: When::Equals { value: literal!("p") },
            })
            .await?
        else {
            bail!("expected Watching")
        };
        s.set_ok("i", "1").await?;
        assert!(
            !s.info().await?.held,
            "{mode:?}: moving place ref &arr[1] must not falsely match &arr[0]"
        );
        s.set_ok("i", "0").await?;
        assert!(
            s.info().await?.held,
            "{mode:?}: moving place ref returning to &arr[0] must break"
        );
        s.client.request(Command::Unwatch { watch: w2 }).await?;
        s.client.request(Command::Continue).await?;

        // Case 3: break br == BoxRef(&b) for Abstract without custom Eq
        let Reply::Watching { watch: w3, .. } = s
            .client
            .request(Command::Break {
                target: "br".into(),
                when: When::Equals { value: literal!("BoxRef(&b)") },
            })
            .await?
        else {
            bail!("expected Watching")
        };
        s.set_ok("br", "BoxRef(&b)").await?;
        assert!(s.info().await?.held, "{mode:?}: break br == BoxRef(&b) must hold");
        s.client.request(Command::Unwatch { watch: w3 }).await?;
        s.client.request(Command::Continue).await?;

        s.close().await?;
        rt.shutdown().await;
    }
    Ok(())
}

/// Pins `c-debug-03`: oversized incoming lines are rejected before buffering unboundedly,
/// and a stalled non-reading peer watching a fast stream has its event channel bounded
/// and is evicted when control events cannot be delivered.
#[tokio::test(flavor = "multi_thread")]
async fn debugger_rejects_oversized_line_and_bounds_stalled_client_queue() -> Result<()> {
    // Subcase 1: oversized line without newline before hello
    let rt1 = start_with([], "let x = 1;\nx", Mode::Interp, |_| {}).await?;
    let (mut client_io, server_io) = tokio::io::duplex(1 << 16);
    let dbg1 = rt1.debugger.clone();
    let served = tokio::spawn(async move { dbg1.serve(server_io).await });
    let writer = tokio::spawn(async move {
        let chunk = vec![b'a'; 64 * 1024];
        for _ in 0..20 {
            if client_io.write_all(&chunk).await.is_err() {
                break;
            }
        }
    });
    let res = timeout(Duration::from_secs(5), served).await??;
    assert!(
        res.is_err_and(|e| format!("{e:#}").contains("exceeds maximum length")),
        "oversized line must fail serve cleanly"
    );
    let _ = writer.await;
    rt1.shutdown().await;

    // Subcase 2: stalled non-reading peer watching a tight counter is bounded and evicted
    const COUNTER: &str =
        "let mut n = 0;\nn <- select n { k if k < 5000 => k + 1, _ => never() };\nn";
    let rt2 = start_with([], COUNTER, Mode::Interp, |_| {}).await?;
    let (mut stalled_io, server_stalled) = tokio::io::duplex(256);
    let dbg2 = rt2.debugger.clone();
    let stalled_served = tokio::spawn(async move { dbg2.serve(server_stalled).await });
    // Send hello + watch, then NEVER read from `stalled_io`
    stalled_io
        .write_all(
            b"{\"graphix_debug\":1}\n{\"id\":1,\"cmd\":\"watch\",\"target\":\"n\"}\n",
        )
        .await?;
    stalled_io.flush().await?;

    // Healthy peer stays responsive and can pause/inspect while stalled peer is attached
    let mut healthy = rt2.attach().await?;
    let _ = healthy.print("n").await?;
    healthy.client.request(Command::Pause).await?;
    let info = healthy.info().await?;
    assert!(info.held);
    healthy.client.request(Command::Continue).await?;
    healthy.close().await?;
    drop(stalled_io);
    let _ = timeout(Duration::from_secs(5), stalled_served).await?;
    rt2.shutdown().await;
    Ok(())
}

/// Pins `c-debug-04`: `GX::why` traverses diamond DAGs in linear time with a global
/// visited set and total node budget, while still reporting true self-cycles (`again: true`).
#[tokio::test(flavor = "multi_thread")]
async fn debugger_why_diamond_dag_is_linear() -> Result<()> {
    let mut prog = String::from("let a0: i64 = never(); let b0: i64 = never();\n");
    for k in 1..=20 {
        let p = k - 1;
        prog.push_str(&format!(
            "let mut a{k} = a{p} + b{p}; a{k} <- never(); let mut b{k} = a{p} - b{p}; b{k} <- never();\n"
        ));
    }
    prog.push_str(
        "let cyc_out = {\n\
           let cu: i64 = never();\n\
           let mut cf: fn() -> i64 = || cu;\n\
           let cyc_a = cf();\n\
           let cyc_b = cyc_a ~ 1;\n\
           cf <- || cyc_b;\n\
           cyc_a\n\
         };\n\
         (a20, b20, cyc_out)\n",
    );

    let rt = start_with([], &prog, Mode::Interp, |_| {}).await?;
    rt.ctx.rt.wait_idle().await?;
    let mut s = rt.attach().await?;

    let started = std::time::Instant::now();
    let Reply::Why { why: dag_why } =
        s.client.request(Command::Why { target: "a20".into() }).await?
    else {
        bail!("expected Why")
    };
    let elapsed = started.elapsed();
    assert!(
        elapsed < Duration::from_secs(2),
        "depth-20 diamond DAG why took {elapsed:?} (should be linear)"
    );

    fn count_and_check(w: &Why) -> (usize, bool) {
        let mut n = 1;
        let mut any_again = w.again;
        for r in &w.reads {
            let (cn, ca) = count_and_check(r);
            n += cn;
            any_again |= ca;
        }
        (n, any_again)
    }
    let (nodes, any_again) = count_and_check(&dag_why);
    assert!(nodes <= 256, "why tree exceeded node budget: {nodes}");
    assert!(!any_again, "shared DAG ancestors must not be mislabeled as cycles");

    // True cycle must still be marked `again: true`
    let Reply::Why { why: cyc_why } =
        s.client.request(Command::Why { target: "cyc_a".into() }).await?
    else {
        bail!("expected Why")
    };
    let (_, cyc_again) = count_and_check(&cyc_why);
    assert!(cyc_again, "self-feeding cycle must be reported with again: true");

    s.close().await?;
    rt.shutdown().await;
    Ok(())
}
