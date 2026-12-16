use super::*;

// each runtime forks onto a pool of its own: no worker of one runs
// another's parts
#[test]
fn a_pool_per_runtime() {
    let (a, b) = (Control::new(), Control::new());
    assert!(!std::ptr::eq(a.eval_pool().unwrap(), b.eval_pool().unwrap()));
    a.eval_pool().unwrap().install(|| {
        assert!(a.eval_pool().unwrap().on_worker());
        assert!(!b.eval_pool().unwrap().on_worker());
    });
}

#[test]
fn no_worker_can_start() {
    let result = std::panic::catch_unwind(|| {
        let control = Control::new();
        assert!(
            control.eval_pool_with(|_| Err(io::ErrorKind::WouldBlock.into())).is_none()
        );
        assert!(control.eval_pool().is_none());
        assert_eq!(control.eval_workers(), 1);
        assert!(control.eval_saturated());
    });
    assert!(result.is_ok(), "zero workers must leave the runtime usable");
}

// a try that fails at a thread limit has its workers exit before
// the next, so the pool is as large as the limit lets it be
#[test]
fn a_thread_limit_sizes_the_pool() {
    const LIMIT: usize = 3;
    let live = triomphe::Arc::new(AtomicUsize::new(0));
    let pool = build_eval_pool(8, |t| {
        if live.fetch_add(1, Ordering::SeqCst) >= LIMIT {
            live.fetch_sub(1, Ordering::SeqCst);
            return Err(io::ErrorKind::WouldBlock.into());
        }
        let live = live.clone();
        std::thread::Builder::new().spawn(move || {
            t.run();
            live.fetch_sub(1, Ordering::SeqCst);
        })
    })
    .expect("a pool of the workers the limit allows");
    assert_eq!(pool.current_num_threads(), LIMIT);
}

// a count variable holding what no count of its least can be is
// reported, and the default stands
#[test]
fn a_bad_count_is_reported() {
    const CHILD: &str = "GRAPHIX_STACK_BAD_COUNT_CHILD";
    let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
    if std::env::var_os(CHILD).is_some() {
        assert_eq!(eval_threads(), cores);
        set_eval_threads(2);
        assert_eq!(eval_threads(), 2);
        set_eval_threads(0);
        assert_eq!(eval_threads(), 1);
        assert_eq!(DEFAULT_ACTIVATIONS.load(Ordering::Relaxed), u64::MAX);
        return;
    }
    for bad in ["abc", "0", "-2"] {
        let out = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "stack::test::a_bad_count_is_reported", "--nocapture"])
            .env(CHILD, "1")
            .env("GRAPHIX_EVAL_THREADS", bad)
            .env("GRAPHIX_ACTIVATION_BUDGET", "-1")
            .output()
            .unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{bad}: {err}");
        let threads = format!(
            "GRAPHIX_EVAL_THREADS={bad:?} is not a count of at least 1; using one \
             worker a core"
        );
        assert!(err.contains(&threads), "{bad}: {err}");
        let activations = "GRAPHIX_ACTIVATION_BUDGET=\"-1\" is not a count of at \
             least 0; running without an activation budget";
        assert!(err.contains(activations), "{bad}: {err}");
    }
}

#[test]
fn budget_units() {
    assert_eq!(parse_budget("1073741824"), Some(1 << 30));
    assert_eq!(parse_budget(" 64M "), Some(64 << 20));
    assert_eq!(parse_budget("64 MB"), Some(64 << 20));
    assert_eq!(parse_budget("1GiB"), Some(1 << 30));
    assert_eq!(parse_budget("512k"), Some(512 << 10));
    assert_eq!(parse_budget("1e8"), None);
    assert_eq!(parse_budget("64 MBs"), None);
    assert_eq!(parse_budget("M"), None);
    assert_eq!(parse_budget("-1"), None);
    assert_eq!(parse_budget(&format!("{}G", usize::MAX)), None);
}
