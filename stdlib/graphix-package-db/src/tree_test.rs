use super::*;
use std::{
    sync::mpsc,
    thread::{self, ThreadId},
    time::Duration,
};

static ENCODED_ON: Mutex<Option<ThreadId>> = Mutex::new(None);

fn probe_key_arg(tree: &Tree, args: [Value; 1]) -> Result<GPooled<Vec<u8>>> {
    *ENCODED_ON.lock() = Some(thread::current().id());
    key_arg(tree, args)
}

#[tokio::test]
async fn tree_encoding_runs_on_a_blocking_thread() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let tree = tree_inner(db.clone(), db.open_tree("t")?, Some(Typ::String));
    let get = encoded(tree, [Value::from("key")], probe_key_arg, |tree, key| {
        opt_value(tree.tree.get(&*key)?)
    });
    assert!(ENCODED_ON.lock().is_none(), "a call not yet run must not encode");
    assert_eq!(get.await.unwrap(), None);
    assert_ne!(*ENCODED_ON.lock(), Some(thread::current().id()));
    assert!(ENCODED_ON.lock().is_some());
    Ok(())
}

#[tokio::test]
async fn trees_keep_the_database_registered() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().to_str().unwrap();
    let db = open_db(path.into()).await?;
    let weak = Arc::downgrade(&db);
    let tree = wrap_tree(db.clone(), db.open_tree("t")?, Some(Typ::String));
    drop(db);
    let owner = weak.upgrade().expect("tree must retain the registered database");
    assert!(Arc::ptr_eq(&owner, &open_db(path.into()).await?));
    drop(tree);
    Ok(())
}

fn exported(name: &[u8], entries: &[(&[u8], &[u8])]) -> ExportTree {
    ExportTree {
        typ: b"tree".to_vec(),
        name: name.to_vec(),
        entries: entries.iter().map(|(k, v)| vec![k.to_vec(), v.to_vec()]).collect(),
    }
}

async fn import_result(db: Db, trees: Vec<ExportTree>) -> result::Result<(), DbError> {
    let file = tempfile::NamedTempFile::new().unwrap();
    let mut buf: LPooled<Vec<u8>> = LPooled::take();
    ExportData { trees }.encode(&mut *buf).unwrap();
    std::fs::write(file.path(), &*buf).unwrap();
    db_import(DbValue { inner: db }, file.path().to_str().unwrap().into()).await
}

fn assert_import_error(res: result::Result<(), DbError>) {
    let Err(DbError::DbError(msg)) = res else { panic!("expected DbError, got {res:?}") };
    assert!(!msg.contains("panicked"), "import panicked: {msg}");
}

#[tokio::test]
async fn import_accepts_empty_archives() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let checksum = db.checksum()?;
    assert_eq!(import_result(db.clone(), vec![]).await, Ok(()));
    assert_eq!(db.checksum()?, checksum);
    Ok(())
}

#[tokio::test]
async fn malformed_import_leaves_database_unchanged() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    let checksum = db.checksum()?;
    for invalid in [
        ExportTree { typ: b"unknown".to_vec(), name: b"bad".to_vec(), entries: vec![] },
        ExportTree {
            typ: b"tree".to_vec(),
            name: b"bad".to_vec(),
            entries: vec![vec![b"key".to_vec()]],
        },
        exported(b"bad", &[(b"same", b"1"), (b"same", b"2")]),
        exported(b"new", &[(b"other", b"value")]),
    ] {
        assert_import_error(
            import_result(db.clone(), vec![exported(b"new", &[(b"k", b"v")]), invalid])
                .await,
        );
        assert_eq!(db.checksum()?, checksum);
        assert!(!db.tree_names().iter().any(|n| &**n == b"new"));
    }
    Ok(())
}

#[tokio::test]
async fn colliding_import_leaves_database_unchanged() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let db = open_db(dir.path().to_str().unwrap().into()).await?;
    db.open_tree(META_TREE)?.insert(b"existing", b"2\0string\0i64")?;
    let checksum = db.checksum()?;
    assert_import_error(
        import_result(
            db.clone(),
            vec![
                exported(b"new", &[(b"k", b"v")]),
                exported(META_TREE, &[(b"existing", b"2\0string\0i64")]),
            ],
        )
        .await,
    );
    assert_eq!(db.checksum()?, checksum);
    assert!(!db.tree_names().iter().any(|n| &**n == b"new"));
    Ok(())
}

#[test]
fn reopening_waits_for_deferred_close() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let path = ArcStr::from(dir.path().to_str().unwrap());
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .max_blocking_threads(1)
            .enable_time()
            .build()
    };
    let reaper = runtime()?;
    let opener = runtime()?;
    let db = opener.block_on(open_db(path.clone()))?;
    let (started_tx, started) = mpsc::channel();
    let (release, released) = mpsc::channel();
    reaper.spawn_blocking(move || {
        started_tx.send(()).unwrap();
        released.recv().unwrap();
    });
    started.recv_timeout(Duration::from_secs(5))?;
    {
        let _enter = reaper.enter();
        drop(db);
    }
    let pending = try_open_db(&path);
    opener.block_on(async move {
        let mut reopened = pin!(open_db(path));
        let waiting =
            tokio::time::timeout(Duration::from_millis(30), &mut reopened).await;
        let release_copy = release.clone();
        let progress = tokio::time::timeout(
            Duration::from_secs(1),
            tokio::task::spawn_blocking(move || release_copy.send(())),
        )
        .await;
        let _ = release.send(());
        assert!(waiting.is_err(), "reopen must wait for the old database to close");
        assert!(progress.is_ok(), "waiting for close must not occupy a blocking worker");
        assert!(pending?.is_none());
        let db = tokio::time::timeout(Duration::from_secs(5), reopened).await??;
        drop(db);
        Ok::<_, anyhow::Error>(())
    })?;
    Ok(())
}

#[test]
fn parse_meta_rejects_old_version() {
    assert!(parse_meta("t", b"4\0string\0i64").is_err());
    assert_eq!(parse_meta("t", b"5\0string\0i64").unwrap(), ("string", "i64"));
}

#[test]
fn stored_type_deep_40k_array_does_not_overflow_or_hang() {
    use graphix_compiler::TypArc;
    let mut t = Type::Primitive(Typ::I64.into());
    for _ in 0..40_000 {
        t = Type::Array(TypArc::new(t));
    }
    let env = Env::default();
    let started = std::time::Instant::now();
    let s = stored_type(&t, &env);
    assert!(s.starts_with("Array<Array<"));
    assert!(
        started.elapsed() < Duration::from_secs(5),
        "stored_type took {:?} on 40k nested Array",
        started.elapsed()
    );
}

#[test]
fn stored_type_cyclic_and_deep_union_equivalence() -> Result<()> {
    use graphix_compiler::expr::{ModPath, TypeDefBody, parser::parse_type};
    let typed = |defs: &[(&str, &str)], t: &str| -> Result<(Env, Type)> {
        let root = ModPath::root();
        let mut env = Env::default();
        for (name, body) in defs {
            env.deftype(
                &root,
                name,
                triomphe::Arc::from_iter([]),
                &TypeDefBody::Alias(parse_type(body)?),
                true,
                None,
                Default::default(),
                Default::default(),
                triomphe::Arc::new(Default::default()),
            )?;
        }
        let ty = parse_type(t)?;
        Ok((env, ty))
    };

    let (env_a, ty_a) = typed(&[("A", "[`Node(A), `Nil]")], "A")?;
    let (env_b, ty_b) = typed(&[("B", "[`Node([`Node(B), `Nil]), `Nil]")], "B")?;
    let sa = stored_type(&ty_a, &env_a);
    let sb = stored_type(&ty_b, &env_b);
    assert_eq!(sa, sb, "bisimilar recursive types must render identically");
    assert!(sa.contains('#'), "recursive type must carry cycle back-ref: {sa}");

    let (env_u, ty_u) = typed(
        &[("A", "[`Node(A), `Nil]"), ("B", "[`Node([`Node(B), `Nil]), `Nil]")],
        "[A, B]",
    )?;
    assert_eq!(stored_type(&ty_u, &env_u), sa);

    let (env_c, ty_c) =
        typed(&[], "Map<string, [{ b: i64, a: [i64, string] }, (bool, List<u8>)]>")?;
    assert_eq!(
        stored_type(&ty_c, &env_c),
        "Map<string, [(bool, List<u8>), { a: [i64, string], b: i64 }]>"
    );
    Ok(())
}
