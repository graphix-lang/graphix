use super::*;

#[test]
fn argv0_names_the_program_as_asked_for() {
    let file = Load::File(std::path::PathBuf::from("/apps/p.gx"));
    assert_eq!(argv0(&file).as_deref(), Some("/apps/p.gx"));
    let net = Load::Netidx(netidx_core::path::Path::from("/apps/p.gx"));
    assert_eq!(argv0(&net).as_deref(), Some("netidx:/apps/p.gx"));
    assert_eq!(argv0(&Load::Text(arcstr::literal!("1"))), None);
}

#[test]
fn has_statements_ignores_empty_and_comment_lines() {
    assert!(!has_statements(&arcstr::literal!("")));
    assert!(!has_statements(&arcstr::literal!("   \n")));
    assert!(!has_statements(&arcstr::literal!("// only a comment\n")));
    assert!(has_statements(&arcstr::literal!("let x = 1;")));
    assert!(has_statements(&arcstr::literal!("g <- |x: i64| -> i64 x + 1")));
}

#[test]
fn reset_message_names_the_exceeded_budget() {
    assert_eq!(reset_message(StopCause::Interrupt), "interrupted: the session was reset");
    assert!(reset_message(StopCause::Stack).contains("GRAPHIX_STACK_BUDGET"));
    assert!(reset_message(StopCause::Activations).contains("GRAPHIX_ACTIVATION_BUDGET"));
}

/// An immutable `let` binding refuses `<-` even after displayed output is
/// cleared; a `let mut` binding accepts `<-` across inputs and updates live
/// callers, while an immutable alias of it refuses writes.
#[tokio::test(flavor = "multi_thread")]
async fn dropping_displayed_output_before_compile_releases_fixed_callee() {
    let mut shell = ShellBuilder::default()
        .mode(Mode::Repl)
        .no_init(true)
        .cache(CacheMode::Off)
        .build()
        .unwrap();
    let (tx, mut rx) = mpsc::channel(100);
    let (gx, _exit) = shell.init(tx).await.unwrap();
    let _def = gx.compile("let g = |x: i64| -> i64 x + 1".into()).await.unwrap();
    let mut display = gx.compile("g(5)".into()).await.unwrap();
    let mut output = Output::Text(display.exprs.pop().unwrap());
    let refused = gx
        .compile("g <- |x: i64| -> i64 x + 100".into())
        .await
        .expect_err("rebind of immutable binding must be refused");
    assert!(format!("{refused:#}").contains("not declared `mut`"), "{refused:#}");
    output.clear().await;
    let still_refused = gx
        .compile("g <- |x: i64| -> i64 x + 100".into())
        .await
        .expect_err("immutable binding stays unwritable after output clears");
    assert!(
        format!("{still_refused:#}").contains("not declared `mut`"),
        "{still_refused:#}"
    );
    let _mdef = gx
        .compile("let mut mg = |x: i64| -> i64 x + 1; let h = mg".into())
        .await
        .unwrap();
    let mdisp = gx.compile("mg(5)".into()).await.unwrap();
    let mid = mdisp.exprs[0].id;
    async fn next_for(
        rx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
        target: ExprId,
    ) -> Value {
        loop {
            let batch = rx.recv().await.expect("channel open");
            for ev in batch.iter() {
                if let GXEvent::Updated(id, v) = ev
                    && *id == target
                {
                    return v.clone();
                }
            }
        }
    }
    assert_eq!(next_for(&mut rx, mid).await, Value::I64(6));
    let alias_refused = gx
        .compile("h <- |x: i64| -> i64 x + 100".into())
        .await
        .expect_err("immutable alias of let mut binding must refuse write");
    assert!(
        format!("{alias_refused:#}").contains("not declared `mut`"),
        "{alias_refused:#}"
    );
    let _rebind = gx
        .compile("mg <- |x: i64| -> i64 x + 100".into())
        .await
        .expect("let mut binding accepts rebind across inputs");
    assert_eq!(next_for(&mut rx, mid).await, Value::I64(105));
}

/// `--warm` of a program the cache keeps no entry for fails, before
/// compiling anything.
#[tokio::test(flavor = "multi_thread")]
async fn warm_refuses_a_netidx_script() {
    let net = Load::Netidx(netidx_core::path::Path::from("/apps/p.gx"));
    let mut shell = ShellBuilder::default()
        .mode(Mode::Script(net))
        .cache(CacheMode::Warm)
        .build()
        .unwrap();
    let e = shell.warm().await.expect_err("warmed a netidx script");
    assert!(format!("{e:#}").contains("nothing keys a netidx script's source"), "{e:#}");
}

/// The cache key and the program both name the file the program
/// entry's record verifies, whatever directory asked for it.
#[tokio::test(flavor = "multi_thread")]
async fn a_script_file_is_configured_by_its_canonical_path() {
    let relative = std::path::PathBuf::from("Cargo.toml");
    let mut shell = ShellBuilder::default()
        .mode(Mode::Script(Load::File(relative.clone())))
        .cache(CacheMode::Off)
        .build()
        .unwrap();
    let (tx, _rx) = mpsc::channel(1);
    let (_, _exit, _) = shell.configure(tx).unwrap();
    let Mode::Script(Load::File(p)) = &shell.mode else { panic!("not a script") };
    assert_eq!(p, &dunce::canonicalize(&relative).unwrap());
}
