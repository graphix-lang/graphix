use super::*;
use std::{sync::atomic::AtomicU32, time::Duration};

fn pool(threads: usize) -> EvalPool {
    EvalPool::build(threads, |t| {
        thread::Builder::new().spawn(move || t.run()).map(mem::drop)
    })
    .unwrap()
}

fn fib(pool: &EvalPool, n: u64) -> u64 {
    if n < 2 {
        return n;
    }
    let (a, b) = pool.join(|| fib(pool, n - 1), || fib(pool, n - 2));
    a + b
}

#[test]
fn nested_joins() {
    let pool = pool(4);
    assert_eq!(pool.install(|| fib(&pool, 20)), 6765);
    assert_eq!(fib(&pool, 15), 610);
}

#[test]
fn each_item_once() {
    let pool = pool(3);
    let mut items: Vec<u32> = (0..1000).collect();
    pool.for_each(&mut items, |i| *i += 1);
    assert!(items.iter().enumerate().all(|(k, i)| *i == k as u32 + 1));
    let mut out = vec![7u64];
    pool.map(&mut items, &mut out, |i| *i as u64 * 2);
    assert_eq!(out.len(), 1000);
    assert!(out.iter().enumerate().all(|(k, o)| *o == 2 * (k as u64 + 1)));
    let mut none: [u32; 0] = [];
    pool.for_each(&mut none, |_| unreachable!());
}

#[test]
fn parts_run_side_by_side() {
    let pool = pool(4);
    let arrived = AtomicU32::new(0);
    let mut parts = [(); 4];
    // each part waits for every other: only four threads at once finish
    pool.for_each(&mut parts, |_| {
        arrived.fetch_add(1, Ordering::SeqCst);
        while arrived.load(Ordering::SeqCst) < 4 {
            thread::yield_now()
        }
    });
}

#[test]
fn a_panic_resumes_after_every_part() {
    let pool = pool(2);
    let ran = AtomicU32::new(0);
    let mut parts = [0u32, 1, 2, 3];
    let r = panic::catch_unwind(AssertUnwindSafe(|| {
        pool.for_each(&mut parts, |p| {
            thread::sleep(Duration::from_millis(5));
            ran.fetch_add(1, Ordering::SeqCst);
            if *p == 2 {
                panic!("part 2")
            }
        })
    }));
    assert_eq!(ran.load(Ordering::SeqCst), 4);
    let p = r.unwrap_err();
    assert_eq!(p.downcast_ref::<&str>(), Some(&"part 2"));
    assert_eq!(pool.install(|| 5), 5, "the pool outlives a panic");
}

// a thread that finds no job parks at once: every empty search is
// followed by a park, where a spinning pool searches dozens of times
// before each
#[test]
fn idle_workers_park_at_once() {
    const WORKERS: usize = 8;
    let pool = pool(WORKERS);
    for _ in 0..200 {
        let mut parts = [0u8; 4];
        pool.for_each(&mut parts, |p| *p += 1);
    }
    let sleep = all_asleep(&pool);
    let empty = sleep.empty_searches.load(Ordering::Relaxed);
    let parks = sleep.parks.load(Ordering::Relaxed);
    assert!(empty > 0);
    assert_eq!(empty, parks, "{empty} empty searches, {parks} parks");
}

fn all_asleep(pool: &EvalPool) -> &Sleep {
    let sleep = &pool.registry.sleep;
    while !sleep.beds.iter().all(|b| *b.rest.lock() == Rest::Asleep) {
        thread::sleep(Duration::from_millis(1));
    }
    sleep
}

#[test]
fn a_searching_worker_answers_for_one_job() {
    let sleep = Sleep::new(4);
    for bed in sleep.beds.iter() {
        *bed.rest.lock() = Rest::Asleep
    }
    sleep.sleepers.store(4, Ordering::SeqCst);
    let calls = || sleep.calls.load(Ordering::Relaxed);
    sleep.announce(1);
    assert_eq!(calls(), 1);
    sleep.announce(1);
    assert_eq!(calls(), 1, "the worker called searches for the second job too");
    sleep.announce(3);
    assert_eq!(calls(), 3);
    sleep.searched();
    sleep.searched();
    assert_eq!(calls(), 3, "a searcher is left");
    sleep.searched();
    assert_eq!(calls(), 4, "the last searcher, busy, calls one in its place");
}

#[test]
fn a_called_worker_sent_to_search_again_is_still_called() {
    let sleep = Sleep::new(3);
    for bed in &sleep.beds[1..] {
        *bed.rest.lock() = Rest::Asleep
    }
    sleep.sleepers.store(2, Ordering::SeqCst);
    sleep.searching.store(1, Ordering::SeqCst);
    let calls = || sleep.calls.load(Ordering::Relaxed);
    let seen = sleep.epoch.load(Ordering::SeqCst);
    sleep.announce(1);
    sleep.announce(1);
    assert_eq!(calls(), 0, "worker 0, called, searches for both jobs");
    assert!(sleep.park(0, seen, true, || false), "its search missed them");
    assert_eq!((calls(), sleep.searching.load(Ordering::SeqCst)), (0, 1));
    sleep.searched();
    assert_eq!(calls(), 1, "busy with one job, it calls a worker for the other");
}

// each owner waits in its left side for every right side to run beside
// it, so a right side announced while the workers called were searching
// must still be searched for
#[test]
fn joins_announced_while_others_search_run_side_by_side() {
    const PARTS: usize = 4;
    let pool = pool(2 * PARTS);
    let arrived = AtomicU32::new(0);
    let meet = || {
        arrived.fetch_add(1, Ordering::SeqCst);
        while arrived.load(Ordering::SeqCst) < 2 * PARTS as u32 {
            thread::yield_now()
        }
    };
    for _ in 0..20 {
        all_asleep(&pool);
        arrived.store(0, Ordering::SeqCst);
        let mut parts = [(); PARTS];
        pool.for_each(&mut parts, |_| {
            pool.join(meet, meet);
        });
    }
}

// a busy owner's tiny joins, each of whose one job it runs itself,
// call one searcher at a time, not a sleeper a join
#[test]
fn tiny_joins_call_one_searcher_at_a_time() {
    const JOINS: u64 = 4000;
    let pool = pool(16);
    let parks = all_asleep(&pool).parks.load(Ordering::Relaxed);
    pool.install(|| {
        for _ in 0..JOINS {
            pool.join(|| (), || ());
        }
    });
    let sleep = all_asleep(&pool);
    let parks = sleep.parks.load(Ordering::Relaxed) - parks;
    let calls = sleep.calls.load(Ordering::Relaxed);
    assert!(calls < JOINS / 2, "{JOINS} joins: {calls} calls, {parks} parks");
}

#[test]
fn a_failed_spawn_ends_the_started_workers() {
    let mut started = Vec::new();
    let r = EvalPool::build(4, |t| {
        if t.index() == 2 {
            return Err(io::ErrorKind::WouldBlock.into());
        }
        started.push(thread::Builder::new().spawn(move || t.run())?);
        Ok(())
    });
    assert!(r.is_err());
    assert_eq!(started.len(), 2);
    for t in started {
        t.join().unwrap()
    }
}
