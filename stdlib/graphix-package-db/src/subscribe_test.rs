use super::*;
use crate::{
    encoding::{encode_key, encode_value},
    tree::{Tree, open_db, tree_inner},
};
use std::{thread, time::Duration};

#[test]
fn undecodable_events_reach_accessors() {
    for change in [
        Change {
            key: 1i64.to_be_bytes().as_slice().into(),
            value: Some(b"".as_slice().into()),
        },
        Change { key: b"".as_slice().into(), value: None },
    ] {
        let mut events = EVENT_POOL.take();
        push_event(Some(Typ::I64), change, &mut events);
        let id = BindId::new();
        let event = Event::new();
        event.custom.lock().insert(id, Box::new(DbEvents(events)));
        for convert in [
            (|_: &DbEvent| None) as fn(&DbEvent) -> Option<Value>,
            (|_: &DbEvent| Some(Value::Null)) as fn(&DbEvent) -> Option<Value>,
        ] {
            let v = scan_db_events(Some(id), &event, convert)
                .expect("decode error delivered");
            let Value::Error(e) = v else { panic!("expected DbError") };
            let Some((tag, [Value::String(msg)])) = graphix_compiler::rep::variant(&e)
            else {
                panic!("expected tagged error text")
            };
            assert_eq!(tag, "DbError");
            assert!(msg.contains("undecodable"));
        }
    }
}

async fn temp_tree() -> (tempfile::TempDir, Tree) {
    let dir = tempfile::tempdir().unwrap();
    let db = open_db(dir.path().to_str().unwrap().into()).await.unwrap();
    let tree = db.open_tree("t").unwrap();
    (dir, tree_inner(db, tree, None))
}

fn key(i: u64) -> GPooled<Vec<u8>> {
    encode_key(None, &Value::U64(i)).unwrap()
}

fn value(v: Value) -> GPooled<Vec<u8>> {
    encode_value(&v).unwrap()
}

/// Every event of the deliveries `rx` receives until `done` says the
/// last has arrived.
async fn received(
    rx: &mut mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
    done: impl Fn(&[DbEvent]) -> bool,
) -> Vec<DbEvent> {
    let mut events = vec![];
    while !done(&events) {
        let batch = tokio::time::timeout(Duration::from_secs(10), rx.next())
            .await
            .expect("a change was not delivered")
            .unwrap();
        for (_, batch) in batch.iter() {
            let batch = (&**batch as &dyn Any).downcast_ref::<DbEvents>().unwrap();
            for event in batch.0.iter() {
                match event {
                    Ok(DbEvent::Insert { key, value }) => events
                        .push(DbEvent::Insert { key: key.clone(), value: value.clone() }),
                    Ok(DbEvent::Remove { key }) => {
                        events.push(DbEvent::Remove { key: key.clone() })
                    }
                    Err(e) => panic!("undecodable event {e:?}"),
                }
            }
        }
    }
    events
}

/// The runtime never takes a delivery, yet writes to the tree finish.
#[tokio::test(flavor = "multi_thread")]
async fn writes_pass_a_stalled_runtime() {
    let (_dir, tree) = temp_tree().await;
    let (tx, _never_read) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let writer = tokio::task::spawn_blocking(move || {
        let v = value(Value::Null);
        for i in 0u64..3000 {
            tree.insert(&key(i), &v).unwrap();
        }
    });
    tokio::time::timeout(Duration::from_secs(10), writer)
        .await
        .expect("a writer blocked on a watch")
        .unwrap();
}

/// A write that changes nothing is no change: thousands of them pass a
/// standing watch, and the change after them is delivered.
#[tokio::test(flavor = "multi_thread")]
async fn no_op_writes_pass_a_watch() {
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    tokio::task::spawn_blocking(move || {
        let same = value(Value::Null);
        for _ in 0..3000 {
            tree.insert(&key(0), &same).unwrap();
        }
        tree.insert(&key(0), &value(Value::U64(1))).unwrap();
    })
    .await
    .unwrap();
    let values: Vec<Value> = received(&mut rx, |e| {
        matches!(e.last(), Some(DbEvent::Insert { value: Value::U64(1), .. }))
    })
    .await
    .into_iter()
    .map(|e| match e {
        DbEvent::Insert { value, .. } => value,
        e => panic!("unexpected event {e:?}"),
    })
    .collect();
    assert_eq!(values, [Value::Null, Value::U64(1)]);
}

/// A watch registers while a write that found none is applying, and
/// still hears what that write changed.
#[tokio::test(flavor = "multi_thread")]
async fn a_watch_registers_past_a_write_in_flight() {
    let (_dir, tree) = temp_tree().await;
    let (applied_tx, applied) = std::sync::mpsc::channel();
    let (go_tx, go) = std::sync::mpsc::channel::<()>();
    let writer = {
        let tree = tree.clone();
        thread::spawn(move || {
            crate::watch::write(&[(&tree.watches, &tree.tree)], |changes| {
                let v = value(Value::U64(7));
                let old = tree.tree.insert(&*key(0), &**v)?;
                changes.record(0, &key(0), old.as_deref(), Some(&v));
                applied_tx.send(()).unwrap();
                go.recv().unwrap();
                anyhow::Ok(())
            })
            .unwrap()
        })
    };
    applied.recv().unwrap();
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    go_tx.send(()).unwrap();
    writer.join().unwrap();
    let events = received(&mut rx, |e| !e.is_empty()).await;
    assert!(matches!(&events[..], [DbEvent::Insert { value: Value::U64(7), .. }]));
}

/// Ending a tree's watches delivers the changes sent before, then one
/// error, then nothing.
#[tokio::test(flavor = "multi_thread")]
async fn ended_watches_deliver_an_error() {
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let t = tree.clone();
    tokio::task::spawn_blocking(move || {
        t.insert(&key(0), &value(Value::Null)).unwrap();
        t.watches.end();
    })
    .await
    .unwrap();
    assert_eq!(until_error(&mut rx).await, [true, false]);
    for _ in 0..100 {
        if watch.is_finished() {
            break;
        }
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    assert!(watch.is_finished());
    assert!(tree.watches.is_empty());
}

/// The success of each event delivered until one fails.
async fn until_error(
    rx: &mut mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
) -> Vec<bool> {
    let mut events = vec![];
    while events.last() != Some(&false) {
        let batch = tokio::time::timeout(Duration::from_secs(10), rx.next())
            .await
            .expect("no error was delivered")
            .unwrap();
        for (_, batch) in batch.iter() {
            let batch = (&**batch as &dyn Any).downcast_ref::<DbEvents>().unwrap();
            events.extend(batch.0.iter().map(|e| e.is_ok()));
        }
    }
    events
}

/// A watch registered on a tree's ended watches delivers the error at
/// once.
#[tokio::test(flavor = "multi_thread")]
async fn a_watch_after_the_end_delivers_an_error() {
    let (_dir, tree) = temp_tree().await;
    tree.watches.end();
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    assert_eq!(until_error(&mut rx).await, [false]);
    assert!(tree.watches.is_empty());
}

/// The end waits for a watched write in flight, whose change is
/// delivered before the error.
#[tokio::test(flavor = "multi_thread")]
async fn the_end_waits_for_a_write_in_flight() {
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let (applied_tx, applied) = std::sync::mpsc::channel();
    let (go_tx, go) = std::sync::mpsc::channel::<()>();
    let writer = {
        let tree = tree.clone();
        thread::spawn(move || {
            crate::watch::write(&[(&tree.watches, &tree.tree)], |changes| {
                let v = value(Value::U64(7));
                let old = tree.tree.insert(&*key(0), &**v)?;
                changes.record(0, &key(0), old.as_deref(), Some(&v));
                applied_tx.send(()).unwrap();
                go.recv().unwrap();
                anyhow::Ok(())
            })
            .unwrap()
        })
    };
    applied.recv().unwrap();
    let ender = {
        let tree = tree.clone();
        thread::spawn(move || tree.watches.end())
    };
    thread::sleep(Duration::from_millis(100));
    assert!(!ender.is_finished(), "the end did not wait for the write");
    go_tx.send(()).unwrap();
    writer.join().unwrap();
    ender.join().unwrap();
    assert_eq!(until_error(&mut rx).await, [true, false]);
}

/// Ending the watch unregisters it.
#[tokio::test(flavor = "multi_thread")]
async fn an_aborted_watch_unregisters() {
    let (_dir, tree) = temp_tree().await;
    let (tx, _rx) = mpsc::channel(1);
    let (changes_tx, changes) = mpsc::unbounded();
    let registered = tree.watches.add(&[], changes_tx);
    assert!(!tree.watches.is_empty());
    let watch = tokio::task::spawn(watch(registered, changes, None, BindId::new(), tx));
    watch.abort();
    let _ = watch.await;
    assert!(tree.watches.is_empty());
}

/// Writers race to count on one key by compare and swap, so the tree
/// takes the counts in order: the watch hears them in that order.
#[tokio::test(flavor = "multi_thread")]
async fn racing_writers_deliver_in_order() {
    const COUNT: u64 = 4000;
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    tree.insert(&key(0), &value(Value::U64(0))).unwrap();
    let writers: Vec<_> = (0..8)
        .map(|_| {
            let tree = tree.clone();
            thread::spawn(move || {
                loop {
                    let stored = tree.tree.get(key(0).as_slice()).unwrap().unwrap();
                    let Value::U64(n) = decode_value(&stored).unwrap() else {
                        panic!("not a count")
                    };
                    if n >= COUNT {
                        break;
                    }
                    let next = value(Value::U64(n + 1));
                    let _ = tree.compare_and_swap(&key(0), Some(&stored), Some(&next));
                }
            })
        })
        .collect();
    for w in writers {
        w.join().unwrap();
    }
    let events = received(&mut rx, |e| {
        matches!(e.last(), Some(DbEvent::Insert { value: Value::U64(n), .. }) if *n == COUNT)
    })
    .await;
    let heard: Vec<u64> = events
        .iter()
        .map(|e| match e {
            DbEvent::Insert { value: Value::U64(n), .. } => *n,
            e => panic!("unexpected event {e:?}"),
        })
        .collect();
    assert_eq!(heard, (0..=COUNT).collect::<Vec<_>>());
}

/// A batch delivers each change it makes, in order; a pop, a swap and a
/// remove are changes too.
#[tokio::test(flavor = "multi_thread")]
async fn every_write_is_heard() {
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let (k, v) = (
        |i| sled::IVec::from(key(i).as_slice()),
        |x| Some(sled::IVec::from(value(Value::U64(x)).as_slice())),
    );
    tokio::task::spawn_blocking(move || {
        let mut writes: crate::tree::Writes = poolshark::local::LPooled::take();
        writes.extend([(k(0), v(1)), (k(0), v(1)), (k(1), v(2)), (k(0), None)]);
        tree.apply_batch(&writes).unwrap();
        tree.compare_and_swap(&key(1), v(2).as_deref(), v(3).as_deref())
            .unwrap()
            .unwrap();
        tree.pop(false).unwrap();
        tree.insert(&key(2), &value(Value::U64(4))).unwrap();
        tree.remove(&key(2)).unwrap();
    })
    .await
    .unwrap();
    let events = received(&mut rx, |e| e.len() >= 7).await;
    let shown: Vec<String> = events
        .iter()
        .map(|e| match e {
            DbEvent::Insert { key, value } => format!("+{key}={value}"),
            DbEvent::Remove { key } => format!("-{key}"),
        })
        .collect();
    assert_eq!(
        shown,
        [
            "+u64:0=u64:1",
            "+u64:1=u64:2",
            "-u64:0",
            "+u64:1=u64:3",
            "-u64:1",
            "+u64:2=u64:4",
            "-u64:2"
        ]
    );
}

/// A failed `watch::write` discards its recorded changes and notifies no watch.
#[tokio::test(flavor = "multi_thread")]
async fn failed_write_sends_no_changes() {
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let t = tree.clone();
    tokio::task::spawn_blocking(move || {
        let err: anyhow::Result<()> =
            crate::watch::write(&[(&t.watches, &t.tree)], |changes| {
                changes.record(0, &key(0), None, Some(&value(Value::U64(99))));
                anyhow::bail!("simulated write failure")
            });
        assert!(err.is_err());
        t.insert(&key(1), &value(Value::U64(7))).unwrap();
    })
    .await
    .unwrap();
    let events = received(&mut rx, |e| !e.is_empty()).await;
    assert!(matches!(
        &events[..],
        [DbEvent::Insert { key: Value::U64(1), value: Value::U64(7) }]
    ));
}

/// Every change a batch or commit makes to a tree arrives whole in one
/// delivery, never split across deliveries.
#[tokio::test(flavor = "multi_thread")]
async fn commit_arrives_whole_in_one_delivery() {
    const KEYS: u64 = 50;
    const ROUNDS: u64 = 40;
    let (_dir, tree) = temp_tree().await;
    let (tx, mut rx) = mpsc::channel(1);
    let _watch = spawn_watch(&tree, &[], BindId::new(), tx);
    let t = tree.clone();
    let writer = tokio::task::spawn_blocking(move || {
        for round in 1..=ROUNDS {
            let mut writes: crate::tree::Writes = poolshark::local::LPooled::take();
            for i in 0..KEYS {
                writes.push((
                    sled::IVec::from(key(i).as_slice()),
                    Some(sled::IVec::from(value(Value::U64(round)).as_slice())),
                ));
            }
            t.apply_batch(&writes).unwrap();
        }
    });
    let mut total = 0usize;
    while total < (KEYS * ROUNDS) as usize {
        let mut batch = rx.next().await.unwrap();
        for (_, custom) in batch.drain(..) {
            let any: Box<dyn Any> = custom;
            let evs = any.downcast::<DbEvents>().unwrap().0;
            assert_eq!(
                evs.len() % KEYS as usize,
                0,
                "commit torn across deliveries: got {} events",
                evs.len()
            );
            total += evs.len();
        }
    }
    writer.await.unwrap();
    assert_eq!(total, (KEYS * ROUNDS) as usize);
}

graphix_package_core::run_with_tempdir!(
    name: decimal_null_key_order,
    code: r#"{{
        let d = db::open("{}")$;
        let t: db::Tree<[decimal, null], i64> = db::tree(d, null)$;
        let w1 = db::insert(t, null, 1)$;
        let w2 = db::insert(t, w1 ~ decimal:1.5, 2)$;
        let first = db::first(w2 ~ t)$;
        let last = db::last(w2 ~ t)$;
        (first, last)
    }}"#,
    setup: |td| {
        td.path().join("dec_null.db")
    },
    expect: |v: Value| -> Result<()> {
        assert_eq!(v.to_string(), "[[decimal:1.5, i64:2], [null, i64:1]]");
        Ok(())
    }
);

graphix_package_core::run_with_tempdir!(
    name: subscription_bottom_sleep_wake_refire_not_null,
    code: r#"{{
        let d = db::open("{}")$;
        let t: db::Tree<i64, i64> = db::tree(d, null)$;
        let mut denom = 1;
        let x = 2 / denom;
        let mut is_on = true;
        let sub = select is_on {{
            true => db::subscription::new(#prefix: x, t),
            false => never()
        }};
        let ch = db::subscription::on_change(sub)$;
        let mut sub_is_null = false;
        sub_is_null <- sub ~ (sub_is_null || "[sub]" == "null");
        let mut step = 0;
        step <- once(sub ~ 1);
        step <- select step {{ k if k > 0 && k < 8 => k + 1, _ => never() }};
        denom <- select step {{ 1 => 0, 7 => 1, _ => never() }};
        is_on <- select step {{ 3 => false, 5 => true, _ => never() }};
        let _ = db::insert(
            t,
            select count(sub) {{ 2 => 2, _ => never() }},
            20
        )$;
        (ch, ch ~ sub_is_null)
    }}"#,
    setup: |td| {
        td.path().join("sub_bottom_sleep.db")
    },
    expect: |v: Value| -> Result<()> {
        assert_eq!(v.to_string(), r#"[[["Insert", i64:2, i64:20]], false]"#);
        Ok(())
    }
);

graphix_package_core::run_with_tempdir!(
    name: subscription_refire_keeps_events,
    code: r#"{{
        let d = db::open("{}")$;
        let t: db::Tree<i64, i64> = db::tree(d, null)$;
        let mut prefix: [i64, null] = null;
        let sub = db::subscription::new(#prefix: prefix, t);
        let ch = db::subscription::on_change(sub)$;
        let rec tally = |xs: Array<[`Insert(i64, i64), `Remove(i64)]>| -> (i64, bool) select xs {{
            [] => (0, false),
            [`Insert(-1, _), rest..] => {{
                let (n, _) = tally(rest);
                (n, true)
            }},
            [_, rest..] => {{
                let (n, done) = tally(rest);
                (n + 1, done)
            }}
        }};
        let (batch_n, batch_done) = tally(ch);
        let mut seen = 0;
        seen <- ch ~ (seen + batch_n);
        let mut i = never();
        i <- once(sub ~ 0);
        i <- select i {{ k if k < 99 => k + 1, _ => never() }};
        prefix <- i ~ null;
        let w = db::insert(t, i, i)$;
        let done_w = select count(w) {{ 100 => -1, _ => never() }};
        let _ = db::insert(t, done_w, -1)$;
        select batch_done {{ true => seen + batch_n, false => never() }}
    }}"#,
    setup: |td| {
        td.path().join("sub_refire.db")
    },
    expect: |v: Value| -> Result<()> {
        assert_eq!(v, Value::I64(100));
        Ok(())
    }
);

graphix_package_core::run_with_tempdir!(
    name: subscription_sibling_sleep_keeps_events,
    code: r#"{{
        let d = db::open("{}")$;
        let t: db::Tree<i64, i64> = db::tree(d, null)$;
        let sub = db::subscription::new(t);
        let ch = db::subscription::on_change(sub)$;
        let rec tally = |xs: Array<[`Insert(i64, i64), `Remove(i64)]>| -> (i64, bool) select xs {{
            [] => (0, false),
            [`Insert(-1, _), rest..] => {{
                let (n, _) = tally(rest);
                (n, true)
            }},
            [_, rest..] => {{
                let (n, done) = tally(rest);
                (n + 1, done)
            }}
        }};
        let (batch_n, batch_done) = tally(ch);
        let mut seen = 0;
        seen <- ch ~ (seen + batch_n);
        let mut is_on = true;
        let _ = select is_on {{
            true => db::subscription::on_insert(sub)$,
            false => never()
        }};
        let mut i = never();
        i <- once(sub ~ 0);
        i <- select i {{ k if k < 99 => k + 1, _ => never() }};
        is_on <- i ~ !is_on;
        let w = db::insert(t, i, i)$;
        let done_w = select count(w) {{ 100 => -1, _ => never() }};
        let _ = db::insert(t, done_w, -1)$;
        select batch_done {{ true => seen + batch_n, false => never() }}
    }}"#,
    setup: |td| {
        td.path().join("sub_sibling_sleep.db")
    },
    expect: |v: Value| -> Result<()> {
        assert_eq!(v, Value::I64(100));
        Ok(())
    }
);
