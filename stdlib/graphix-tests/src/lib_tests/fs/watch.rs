use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::rt::GXEvent;
use graphix_package_core::{
    run,
    testing::{FuseExpect, HANG_GUARD, escape_path},
};
use netidx::subscriber::Value;
use poolshark::global::GPooled;
use tokio::{fs, sync::mpsc, time::Duration};

/// Whether `kinds` holds `classes` in order, each kind matched by its
/// class's prefix (`Delete` matches `DeleteFile`).
fn saw(kinds: &[String], classes: &[&str]) -> bool {
    let mut want = classes.iter().peekable();
    for k in kinds {
        if let Some(c) = want.peek()
            && k.starts_with(**c)
        {
            want.next();
        }
    }
    want.peek().is_none()
}

/// How long a single-action test waits for the event it expects not to
/// come.
const NO_EVENT: Duration = Duration::from_secs(8);

/// Build an fs::watch test: a single action after establishment with a
/// boolean expectation, or a multi-event sequence with state tracking
/// that waits for `until`.
macro_rules! watch_test {
    (
        name: $test_name:ident,
        interest: $interest:expr,
        setup: |$temp_dir:ident| $setup:block,
        action: |$action_dir:ident| $action:block,
        expect: $expect:expr
    ) => {
        watch_test! {
            @wait if $expect { HANG_GUARD } else { NO_EVENT },
            name: $test_name,
            interest: $interest,
            setup: |$temp_dir| $setup,
            state: {
                _event_count: usize = 0,
            },
            on_event: |count, _kind, temp_dir, _event_count| {
                *_event_count = count;
                if count == 1 {
                    // Let the FSEvents debouncer flush the Established
                    // event before acting (macOS coalescing).
                    tokio::time::sleep(Duration::from_millis(500)).await;
                    eprintln!("watch established, performing action");
                    let $action_dir = &temp_dir;
                    $action
                }
            },
            until: $expect && _event_count > 1,
            verify: {
                assert!(_event_count >= 1, "the watch never established");
                let got_event = _event_count > 1;
                assert_eq!(got_event, $expect,
                    "Expected event: {}, Got event: {}", $expect, got_event)
            }
        }
    };

    (
        name: $test_name:ident,
        interest: $interest:expr,
        setup: |$setup_dir:ident| $setup:block,
        state: { $($state_name:ident: $state_type:ty = $state_init:expr),* $(,)? },
        on_event: |$event_count:ident, $kind:ident, $event_dir:ident, $($state_param:ident),*| $on_event:block,
        until: $until:expr,
        verify: { $($verify:stmt);* $(;)? }
    ) => {
        watch_test! {
            @wait HANG_GUARD,
            name: $test_name,
            interest: $interest,
            setup: |$setup_dir| $setup,
            state: { $($state_name: $state_type = $state_init),* },
            on_event: |$event_count, $kind, $event_dir, $($state_param),*| $on_event,
            until: $until,
            verify: { $($verify);* }
        }
    };
    (
        @wait $wait:expr,
        name: $test_name:ident,
        interest: $interest:expr,
        setup: |$setup_dir:ident| $setup:block,
        state: { $($state_name:ident: $state_type:ty = $state_init:expr),* $(,)? },
        on_event: |$event_count:ident, $kind:ident, $event_dir:ident, $($state_param:ident),*| $on_event:block,
        until: $until:expr,
        verify: { $($verify:stmt);* $(;)? }
    ) => {
        #[tokio::test(flavor = "current_thread")]
        async fn $test_name() -> Result<()> {
            let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(10);
            let ctx = crate::init(tx).await?;
            let temp_dir = tempfile::tempdir()?;

            let watch_path = {
                let $setup_dir = &temp_dir;
                $setup
            };

            let code = format!(
                r#"{{ use sys::fs::watch::{{self, *}}; let w = create(null)?; let e = events(watch(#interest: {}, w, "{}")?)?; "[e.event]" }}"#,
                $interest, escape_path(watch_path.display())
            );

            let compiled = ctx.rt.compile(ArcStr::from(code)).await?;
            let eid = compiled.exprs[0].id;

            let timeout = tokio::time::sleep($wait);
            tokio::pin!(timeout);
            let mut event_count = 0;
            $(let mut $state_name: $state_type = $state_init;)*

            // CR claude for claude: [structure/medium] This wait loop, and its copies
            // in test_watch_multiple_related_paths and
            // test_watch_simultaneous_events_all_delivered, bypasses
            // `testing::next_update`, which design/testing.md names as every test's
            // wait for a value. When the runtime dies, `rx.recv()` yields `None`, the
            // `Some(..)` pattern disables the branch on every pass, and the test sleeps
            // out the whole `HANG_GUARD` (600 s). It then fails with 'the watch never
            // established' or 'Did not receive ..' instead of 'the runtime died'. Drive
            // the loops with `next_update(&ctx.rt, &mut rx, eid)`, which fails at once
            // on a dead or settled runtime, and keep the no-event case as
            // `tokio::time::timeout(NO_EVENT, next_update(..))`. Found by reading; not
            // run. (tests-lib-b-c-03)
            'events: loop {
                tokio::select! {
                    _ = &mut timeout => break,
                    Some(mut batch) = rx.recv() => {
                        for event in batch.drain(..) {
                            if let GXEvent::Updated(id, Value::String(kind)) = event
                                && id == eid
                            {
                                event_count += 1;
                                eprintln!("Event #{event_count}: {kind}");
                                {
                                    let $event_count = event_count;
                                    let $kind: &str = kind.trim_start_matches('`');
                                    let $event_dir = &temp_dir;
                                    $(let $state_param = &mut $state_param;)*
                                    $on_event
                                }
                                if $until {
                                    break 'events;
                                }
                            }
                        }
                    }
                }
            }

            $($verify;)*
            Ok(())
        }
    };
}

// File creation (watches the directory since the file does not exist yet).
watch_test! {
    name: test_watch_create_file,
    interest: "[`Established, `Create]",
    setup: |temp_dir| { temp_dir.path().to_path_buf() },
    action: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"hello").await?;
    },
    expect: true
}

// File modification (watches the file directly). Skipped on macOS:
// FSEvents reports appends as Create(File), not Modify.
#[cfg(not(target_os = "macos"))]
watch_test! {
    name: test_watch_modify_file,
    interest: "[`Established, `Modify]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"initial").await?;
        test_file
    },
    action: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"modified content").await?;
    },
    expect: true
}

// macOS variant: FSEvents reports modifications as Create.
#[cfg(target_os = "macos")]
watch_test! {
    name: test_watch_modify_file,
    interest: "[`Established, `Create, `Modify]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"initial").await?;
        test_file
    },
    action: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"modified content").await?;
    },
    expect: true
}

// File deletion (watches the file directly).
watch_test! {
    name: test_watch_delete_file,
    interest: "[`Established, `Delete]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"to be deleted").await?;
        test_file
    },
    action: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::remove_file(&test_file).await?;
    },
    expect: true
}

// Interest filtering: events not matching the interest are not reported.
// Skipped on macOS: FSEvents reports O_CREAT|O_TRUNC overwrites as Create.
#[cfg(not(target_os = "macos"))]
watch_test! {
    name: test_watch_interest_filtering,
    interest: "[`Established, `Create]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"initial").await?;
        test_file
    },
    action: |temp_dir| {
        let test_file = temp_dir.path().join("test_file.txt");
        fs::write(&test_file, b"modified").await?;
    },
    expect: false
}

// Watching a non-existent file that gets created.
watch_test! {
    name: test_watch_nonexistent_file_created,
    interest: "[`Create, `Established]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("nonexistent.txt");
        let _ = std::fs::remove_file(&test_file);
        test_file
    },
    state: {
        file_created: bool = false,
        got_create: bool = false,
    },
    on_event: |count, _kind, temp_dir, file_created, got_create| {
        let test_file = temp_dir.path().join("nonexistent.txt");
        if count == 1 && !*file_created {
            eprintln!("Creating file");
            fs::write(&test_file, b"hello").await?;
            *file_created = true;
        } else if count >= 2 {
            *got_create = true;
        }
    },
    until: got_create,
    verify: {
        assert!(got_create, "Did not receive create event for non-existent file");
    }
}

// Watching an existing file, deleting it, then recreating it.
watch_test! {
    name: test_watch_delete_then_recreate,
    interest: "[`Established, `Create, `Delete, `Modify]",
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("delete_recreate.txt");
        fs::write(&test_file, b"initial").await?;
        test_file
    },
    state: {
        kinds: Vec<String> = Vec::new(),
    },
    on_event: |count, kind, temp_dir, kinds| {
        let test_file = temp_dir.path().join("delete_recreate.txt");
        kinds.push(kind.to_string());
        if count == 1 {
            eprintln!("Deleting file");
            fs::remove_file(&test_file).await?;
        } else if kind.starts_with("Delete") && !test_file.exists() {
            eprintln!("Recreating file");
            tokio::time::sleep(Duration::from_millis(100)).await;
            fs::write(&test_file, b"recreated").await?;
        }
    },
    until: saw(&kinds, &["Established", "Delete", "Create"]),
    verify: {
        assert!(saw(&kinds, &["Established", "Delete", "Create"]), "{kinds:?}");
    }
}

// Renaming the parent directory.
watch_test! {
    name: test_watch_parent_rename,
    interest: "[`Established, `Delete, `Create]",
    setup: |temp_dir| {
        let parent_dir = temp_dir.path().join("parent");
        fs::create_dir(&parent_dir).await?;
        let test_file = parent_dir.join("file.txt");
        fs::write(&test_file, b"content").await?;
        test_file
    },
    state: {
        kinds: Vec<String> = Vec::new(),
    },
    on_event: |count, kind, temp_dir, kinds| {
        kinds.push(kind.to_string());
        if count == 1 {
            let parent_dir = temp_dir.path().join("parent");
            let new_parent = temp_dir.path().join("parent_renamed");
            eprintln!("Renaming parent directory");
            fs::rename(&parent_dir, &new_parent).await?;
        }
    },
    until: saw(&kinds, &["Established", "Delete"]),
    verify: {
        assert!(saw(&kinds, &["Established", "Delete"]), "{kinds:?}");
    }
}

// Multi-level parent creation.
watch_test! {
    name: test_watch_multilevel_parent_creation,
    interest: "[`Established, `Create]",
    setup: |temp_dir| {
        let deep_file = temp_dir.path().join("a").join("b").join("c").join("file.txt");
        let _ = fs::remove_dir_all(temp_dir.path().join("a")).await;
        deep_file
    },
    state: {
        got_create: bool = false,
    },
    on_event: |count, _kind, temp_dir, got_create| {
        let deep_file = temp_dir.path().join("a").join("b").join("c").join("file.txt");
        if count == 1 {
            eprintln!("Creating /a");
            fs::create_dir(temp_dir.path().join("a")).await?;
            tokio::time::sleep(Duration::from_millis(100)).await;

            eprintln!("Creating /a/b");
            fs::create_dir(temp_dir.path().join("a/b")).await?;
            tokio::time::sleep(Duration::from_millis(100)).await;

            eprintln!("Creating /a/b/c");
            fs::create_dir(temp_dir.path().join("a/b/c")).await?;
            tokio::time::sleep(Duration::from_millis(100)).await;

            eprintln!("Creating file");
            fs::write(&deep_file, b"deep content").await?;
        } else {
            *got_create = true;
        }
    },
    until: got_create,
    verify: {
        assert!(got_create, "Did not receive create event for deep file");
    }
}

// Deep parent rename (two levels up); unsupported on Windows.
#[cfg(unix)]
watch_test! {
    name: test_watch_deep_parent_rename,
    interest: "[`Established, `Delete]",
    setup: |temp_dir| {
        let d = temp_dir.path().join("a").join("b").join("c").join("d");
        fs::create_dir_all(&d).await?;
        let test_file = d.join("file.txt");
        fs::write(&test_file, b"content").await?;
        eprintln!("test file: {}", test_file.display());
        test_file
    },
    state: {
        got_delete: bool = false,
    },
    on_event: |count, _kind, temp_dir, got_delete| {
        if count == 1 {
            let a = temp_dir.path().join("a");
            let b = a.join("b");
            let b2 = a.join("b2");
            eprintln!("Renaming /a/b to /a/b2 (two levels up)");
            eprintln!("rename {} to {}", b.display(), b2.display());
            fs::rename(&b, &b2).await?;
        } else {
            *got_delete = true;
        }
    },
    until: got_delete,
    verify: {
        assert!(got_delete, "Did not receive delete event after deep parent rename");
    }
}

// Race with parent deletion.
watch_test! {
    name: test_watch_parent_tree_deletion,
    interest: "[`Established, `Delete]",
    setup: |temp_dir| {
        let b = temp_dir.path().join("a").join("b");
        fs::create_dir_all(&b).await?;
        let test_file = b.join("file.txt");
        fs::write(&test_file, b"content").await?;
        test_file
    },
    state: {
        got_delete: bool = false,
    },
    on_event: |count, _kind, temp_dir, got_delete| {
        if count == 1 {
            let a = temp_dir.path().join("a");
            eprintln!("Deleting entire /a directory tree");
            fs::remove_dir_all(&a).await?;
        } else {
            *got_delete = true;
        }
    },
    until: got_delete,
    verify: {
        assert!(got_delete, "Did not receive delete event after parent tree deletion");
    }
}

// Multiple watches on related paths: shared watcher, flattened stream.
#[tokio::test(flavor = "current_thread")]
async fn test_watch_multiple_related_paths() -> Result<()> {
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(10);
    let ctx = crate::init(tx).await?;
    let temp_dir = tempfile::tempdir()?;

    let dir = temp_dir.path().join("watched");
    fs::create_dir(&dir).await?;

    let file1 = dir.join("file1.txt");
    let file2 = dir.join("file2.txt");

    let code = format!(
        r#"{{
  use sys::fs::watch::{{self, *}};
  let w = create(null)?;
  let h1 = watch(#interest: [`Established, `Create], w, "{file1}")?;
  let h2 = watch(#interest: [`Established, `Create], w, "{file2}")?;
  let e = events(h1, h2)?;
  select e.event {{
    `Create | `CreateFile | `CreateFolder | `CreateOther => "create [e.paths]",
    _ => "other"
  }}
}}"#,
        file1 = escape_path(file1.display()),
        file2 = escape_path(file2.display()),
    );

    let compiled = ctx.rt.compile(ArcStr::from(code)).await?;
    let eid = compiled.exprs[0].id;

    let timeout = tokio::time::sleep(HANG_GUARD);
    tokio::pin!(timeout);
    let mut event_count = 0;
    let mut created_file = false;
    let mut got_create = false;

    'events: loop {
        tokio::select! {
            _ = &mut timeout => break,
            Some(mut batch) = rx.recv() => {
                for event in batch.drain(..) {
                    if let GXEvent::Updated(id, v) = event {
                        if id == eid && matches!(v, Value::String(_)) {
                            event_count += 1;
                            eprintln!("Event #{event_count}: {v}");

                            if !created_file {
                                eprintln!("Creating file2");
                                fs::write(&file2, b"content").await?;
                                created_file = true;
                            } else if let Value::String(e) = &v
                                && e.starts_with("create ")
                                && e.contains("file2.txt")
                            {
                                got_create = true;
                                break 'events;
                            }
                        }
                    }
                }
            }
        }
    }

    assert!(got_create, "Should get create event through flattened stream");
    Ok(())
}

// Two watches establishing in one cycle each deliver their event.
#[tokio::test(flavor = "current_thread")]
async fn test_watch_simultaneous_events_all_delivered() -> Result<()> {
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(10);
    let ctx = crate::init(tx).await?;
    let temp_dir = tempfile::tempdir()?;
    let file1 = temp_dir.path().join("file1.txt");
    let file2 = temp_dir.path().join("file2.txt");
    fs::write(&file1, b"one").await?;
    fs::write(&file2, b"two").await?;
    let code = format!(
        r#"{{
  use sys::fs::watch::{{self, *}};
  let w = create(null)?;
  let h1 = watch(#interest: [`Established], w, "{file1}")?;
  let h2 = watch(#interest: [`Established], w, "{file2}")?;
  path(h1, h2)
}}"#,
        file1 = escape_path(file1.display()),
        file2 = escape_path(file2.display()),
    );
    let compiled = ctx.rt.compile(ArcStr::from(code)).await?;
    let eid = compiled.exprs[0].id;
    let timeout = tokio::time::sleep(HANG_GUARD);
    tokio::pin!(timeout);
    let mut paths: Vec<Value> = Vec::new();
    loop {
        tokio::select! {
            _ = &mut timeout => break,
            Some(mut batch) = rx.recv() => {
                for event in batch.drain(..) {
                    if let GXEvent::Updated(id, v) = event
                        && id == eid
                    {
                        paths.push(graphix_package_core::testing::data(v));
                        // a third event, if one comes, comes with the two
                        if paths.len() == 2 {
                            timeout
                                .as_mut()
                                .reset(tokio::time::Instant::now() + Duration::from_millis(500));
                        }
                    }
                }
            }
        }
    }
    assert_eq!(paths.len(), 2, "one Established per watch: {paths:?}");
    Ok(())
}

// established -> pending -> established.
watch_test! {
    name: test_watch_established_to_pending,
    interest: "[`Delete, `Create, `Established]",
    setup: |temp_dir| {
        let subdir = temp_dir.path().join("subdir");
        fs::create_dir(&subdir).await?;
        let test_file = subdir.join("file.txt");
        fs::write(&test_file, b"content").await?;
        test_file
    },
    state: {
        kinds: Vec<String> = Vec::new(),
    },
    on_event: |count, kind, temp_dir, kinds| {
        let subdir = temp_dir.path().join("subdir");
        kinds.push(kind.to_string());
        if count == 1 {
            eprintln!("Deleting parent directory");
            fs::remove_dir_all(&subdir).await?;
            tokio::time::sleep(Duration::from_millis(100)).await;
        } else if kind.starts_with("Delete") && !subdir.exists() {
            eprintln!("Parent directory deleted, recreating");
            fs::create_dir(&subdir).await?;
            fs::write(&subdir.join("file.txt"), b"content").await?
        }
    },
    until: saw(&kinds, &["Established", "Delete", "Create"]),
    verify: {
        assert!(saw(&kinds, &["Established", "Delete", "Create"]), "{kinds:?}");
    }
}

// File -> directory transition. Skipped on macOS: FSEvents coalesces
// the rapid delete+create into one event.
#[cfg(not(target_os = "macos"))]
watch_test! {
    name: test_watch_file_to_directory,
    interest: "[`Established, `Delete, `Create]",
    setup: |temp_dir| {
        let path = temp_dir.path().join("transform");
        fs::write(&path, b"file content").await?;
        path
    },
    state: {
        kinds: Vec<String> = Vec::new(),
    },
    on_event: |count, kind, temp_dir, kinds| {
        let path = temp_dir.path().join("transform");
        kinds.push(kind.to_string());
        if count == 1 {
            eprintln!("Deleting file and creating directory");
            fs::remove_file(&path).await?;
            tokio::time::sleep(Duration::from_millis(500)).await;
            fs::create_dir(&path).await?;
        }
    },
    until: saw(&kinds, &["Established", "Delete", "Create"]),
    verify: {
        assert!(saw(&kinds, &["Established", "Delete", "Create"]), "{kinds:?}");
    }
}

// A symlink with a non-existent target.
#[cfg(unix)]
watch_test! {
    name: test_watch_symlink_nonexistent_target,
    interest: "[`Established, `Create, `Modify]",
    setup: |temp_dir| {
        use std::os::unix::fs::symlink;
        let target = temp_dir.path().join("target.txt");
        let link = temp_dir.path().join("link.txt");
        symlink(&target, &link).unwrap();
        link
    },
    state: {
        got_event: bool = false,
    },
    on_event: |count, _kind, temp_dir, got_event| {
        let target = temp_dir.path().join("target.txt");
        if count == 1 {
            eprintln!("Creating symlink target");
            fs::write(&target, b"target content").await?;
        } else {
            *got_event = true;
        }
    },
    until: got_event,
    verify: {
        assert!(got_event, "Did not receive event when symlink target was created");
    }
}

// Deleting and recreating a symlink target (watches resolve through
// symlinks). Skipped on macOS: FSEvents watches the link's parent.
#[cfg(all(unix, not(target_os = "macos")))]
watch_test! {
    name: test_watch_symlink_recreate,
    interest: "[`Established, `Delete, `Create]",
    setup: |temp_dir| {
        use std::os::unix::fs::symlink;
        let target = temp_dir.path().join("target.txt");
        let link = temp_dir.path().join("link.txt");
        fs::write(&target, b"content").await?;
        symlink(&target, &link)?;
        link
    },
    state: {
        kinds: Vec<String> = Vec::new(),
    },
    on_event: |count, kind, temp_dir, kinds| {
        let target = temp_dir.path().join("target.txt");
        kinds.push(kind.to_string());
        if count == 1 {
            eprintln!("Deleting target");
            fs::remove_file(&target).await?;
            tokio::time::sleep(Duration::from_millis(500)).await;
            eprintln!("Recreating target");
            fs::write(&target, b"content").await?;
        }
    },
    until: saw(&kinds, &["Established", "Delete", "Create"]),
    verify: {
        assert!(saw(&kinds, &["Established", "Delete", "Create"]), "{kinds:?}");
    }
}

// create with params.
run!(
    test_watch_create_with_params,
    r#"{ use sys::fs::watch::{self, *}; let w = create(#poll_batch_size: 0, #poll_interval: duration:1.s, null); !is_err(w) }"#,
    |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) }
    ; FuseExpect::Jit
);

/// A watch read in an arm that sleeps and wakes hears the events after
/// the wake.
#[tokio::test(flavor = "current_thread")]
async fn watch_hears_after_a_wake() -> Result<()> {
    use graphix_package_core::testing::{
        Collect, Mode, compile_result, fixture_runtime, result_source, updates_until,
    };
    let dir = tempfile::tempdir()?;
    let d = escape_path(dir.path().display());
    // CR claude for claude: [test-gap/low] watch_hears_after_a_wake orders the sleep,
    // the wake and the write it must hear by three independent wall timers (300, 600,
    // 1000 ms). It then ends the collection with `Collect::Quiet(1500 ms)`, a wall
    // deadline on the path that must come. CLAUDE.md asks that each event follow from
    // the one before it, and design/testing.md allows a wall window only for what must
    // not come. On a loaded box the write can land before the woken `path` stream
    // re-attaches, or the path can arrive after the window, and the test fails with no
    // defect. Trigger the write on the wake (e.g. `#path: skip(#n: 1, filter(on, |o|
    // o)) ~ "{d}/b"`) and collect `Collect::First(2)` ("off", then the path).
    // watch_rebuilds_after_wake has the same shape: sample its sleep on the first
    // Established (`on <- once(established) ~ false`) and its wake on the sleep. Found
    // by reading; not run. (tests-lib-b-c-04)
    let code = format!(
        r#"{{
            use sys::fs::watch::{{self, *}};
            let w = create(null)?;
            let wd = watch(#interest: [`Create], w, "{d}")?;
            let is_on = true;
            is_on <- sys::time::timer(duration:300.ms, false) ~ false;
            is_on <- sys::time::timer(duration:600.ms, false) ~ true;
            let wrote = sys::fs::write_all(
                #path: sys::time::timer(duration:1000.ms, false) ~ "{d}/b",
                "x"
            )$;
            select is_on {{ true => path(wd)?, false => "off" }}
        }}"#
    );
    let (ctx, mut rx) = fixture_runtime(
        [("/test.gx", result_source(&code))],
        &crate::TEST_REGISTER,
        Mode::Interp,
        |_| (),
    )
    .await?;
    let res = compile_result(&ctx).await?;
    let values = updates_until(
        &ctx.rt,
        &mut rx,
        res.exprs[0].id,
        Collect::Quiet(Duration::from_millis(1500)),
    )
    .await?;
    ctx.shutdown().await;
    let b = dir.path().join("b");
    assert!(
        values
            .iter()
            .any(|v| matches!(v, Value::String(s) if std::path::Path::new(&**s) == b)),
        "{values:?}"
    );
    Ok(())
}

run!(watch_rebuilds_after_wake, r#"{
    use sys::fs::watch;
    let dir = sys::fs::tempdir::create(null)?;
    let path = sys::fs::tempdir::path(dir);
    let watcher = watch::create(null)?;
    let interest = [`Established];
    let is_on = true;
    is_on <- sys::time::after_idle(duration:100.ms, false);
    is_on <- sys::time::after_idle(duration:200.ms, true);
    let event = select is_on {
        true => watch::events(watch::watch(#interest:interest, watcher, path)?)?,
        false => never()
    };
    let established = select event.event {
        `Established => true,
        _ => never()
    };
    array::group(established, |n, _| n == 2)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a[..] == [Value::Bool(true), Value::Bool(true)])
}; FuseExpect::Jit);

// A stream over a watch that sleeps mid-burst leaves the burst to every
// other stream on the watch: the Established and the 8 creates all reach
// `events` while the `path` stream beside it is put to sleep. `z` is
// created once the burst's writer has exited and the `path` stream is
// asleep, so the events up to it are the whole burst.
#[cfg(unix)]
run!(watch_sibling_sleep_keeps_the_burst, r#"{
    use sys::{fs::watch, process};
    let dir = sys::fs::tempdir::create(null)?;
    let d = sys::fs::tempdir::path(dir);
    let w = watch::create(null)?;
    let wa = watch::watch(#interest: [`Established, `Create], w, d)?;
    let ev = watch::events(wa)?;
    let est = select ev.event { `Established => true, _ => false };
    let mode = 0;
    let side = select mode { 0 => watch::path(wa), _ => never() };
    mode <- filter(est, |e| !e) ~ 1;
    let c = process::spawn(process::options(
        #args: ["-c", "cd [d] && touch a b c d e f g h"],
        filter(est, |e| e) ~ "/bin/sh"
    ))?;
    let asleep = select (process::wait(c.proc)?, mode) { (_, 1) => true, _ => never() };
    let z = sys::fs::write_all(#path: once(asleep) ~ "[d]/z", "")?;
    let burst = array::group(ev, |_, e| select e.paths {
        [p] => str::ends_with(#sfx: "/z", p),
        _ => false
    });
    array::len(burst)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(10))); FuseExpect::Jit);
