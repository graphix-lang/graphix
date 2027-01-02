use crate::{
    Mode, cleanup_enabled,
    oracle::{Divergence, Job, Pair, Run, do_job, run_one_inner, serial_runs},
    outcome::{Containment, OracleTier, Outcome, Route, Strength, render},
    subject::{
        Limits, RunOpts, Session, SessionImage, Subject, budget_containment,
        drive_loaded, is_os_start_error, registration_image_source, run_subject,
        runtime_config,
    },
    watched,
};
use graphix_compiler::expr::VfsResolver;
use graphix_package_core::testing::TestCtx;
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

/// Compiler/runtime resource counts checked after deleting a loaded program.
/// Monotonic growth across repeated load → run → delete cycles is a leak.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Held {
    pub(crate) store_len: usize,
    pub(crate) aliases_len: usize,
    pub(crate) ref_var_keys: usize,
    pub(crate) ref_var_total: usize,
    pub(crate) by_id_len: usize,
    pub(crate) lambda_defs_len: usize,
    pub(crate) lowerings_len: usize,
    pub(crate) nodes_len: usize,
    pub(crate) outstanding: usize,
    pub(crate) trait_methods: usize,
    pub(crate) trait_defs: usize,
    pub(crate) impls: usize,
    pub(crate) kept_traits: usize,
    pub(crate) poly_binds: usize,
    pub(crate) lexical_binds: usize,
    pub(crate) lexical_typedefs: usize,
    pub(crate) lexical_traits: usize,
    pub(crate) lexical_modules: usize,
    pub(crate) names: usize,
    pub(crate) kept_impls: usize,
    pub(crate) abstract_reps: usize,
}

impl Held {
    async fn snapshot(ctx: &TestCtx) -> anyhow::Result<Self> {
        let s = ctx.rt.env_stats().await?;
        let env = ctx.rt.get_env().await?;
        macro_rules! names {
            ($m:expr) => {
                (&$m).into_iter().map(|(_, names)| names.len()).sum::<usize>()
            };
        }
        Ok(Held {
            store_len: s.store_len,
            aliases_len: s.aliases_len,
            ref_var_keys: s.ref_var_keys,
            ref_var_total: s.ref_var_total,
            by_id_len: s.by_id_len,
            lambda_defs_len: s.lambda_defs_len,
            lowerings_len: s.lowerings_len,
            nodes_len: s.nodes_len,
            outstanding: s.outstanding,
            trait_methods: env.trait_methods.len(),
            trait_defs: env.trait_defs.len(),
            impls: names!(*env.impls),
            kept_traits: env.kept_traits.len(),
            poly_binds: env.poly_binds.len(),
            lexical_binds: names!(env.lexical.binds),
            lexical_typedefs: names!(env.lexical.typedefs),
            lexical_traits: names!(env.lexical.traits),
            lexical_modules: env.lexical.modules.len(),
            names: env.names.len(),
            kept_impls: env.kept_impls.len(),
            abstract_reps: env.abstract_reps.len(),
        })
    }

    fn fields(&self) -> [(&'static str, usize); 21] {
        [
            ("store_len", self.store_len),
            ("aliases_len", self.aliases_len),
            ("ref_var_keys", self.ref_var_keys),
            ("ref_var_total", self.ref_var_total),
            ("by_id_len", self.by_id_len),
            ("lambda_defs_len", self.lambda_defs_len),
            ("lowerings_len", self.lowerings_len),
            ("nodes_len", self.nodes_len),
            ("outstanding", self.outstanding),
            ("trait_methods", self.trait_methods),
            ("trait_defs", self.trait_defs),
            ("impls", self.impls),
            ("kept_traits", self.kept_traits),
            ("poly_binds", self.poly_binds),
            ("lexical_binds", self.lexical_binds),
            ("lexical_typedefs", self.lexical_typedefs),
            ("lexical_traits", self.lexical_traits),
            ("lexical_modules", self.lexical_modules),
            ("names", self.names),
            ("kept_impls", self.kept_impls),
            ("abstract_reps", self.abstract_reps),
        ]
    }

    pub(crate) fn grew_over(&self, base: &Self) -> bool {
        self.fields().iter().zip(base.fields()).any(|((_, a), (_, b))| *a > b)
    }

    /// Fields that grew strictly monotonically across `base -> mid -> self`.
    pub(crate) fn grew_same(
        &self,
        mid: &Self,
        base: &Self,
    ) -> Vec<(&'static str, usize, usize, usize)> {
        self.fields()
            .into_iter()
            .zip(mid.fields())
            .zip(base.fields())
            .filter_map(|(((name, c), (_, b)), (_, a))| {
                (b > a && c > b).then_some((name, a, b, c))
            })
            .collect()
    }
}

/// A long-lived runtime reused sequentially across subjects in a batch child
/// (or across confirmation rounds in [`cleanup_check`]).
pub(crate) struct PersistentRt {
    watched: bool,
    check_cleanup: bool,
    ctx: TestCtx,
    sink: graphix_package_core::PrintSink,
    exit: oneshot::Receiver<i32>,
    drainer: tokio::task::JoinHandle<()>,
    flush_drainer: mpsc::Sender<oneshot::Sender<()>>,
    last_held: Held,
}

impl PersistentRt {
    pub(crate) async fn start(
        mode: Mode,
        watched: bool,
        activations: Option<u64>,
        timeout: Duration,
    ) -> Result<Self, Outcome> {
        let (tx, mut rx) = mpsc::channel(64);
        let (flush_drainer, mut flush_rx) = mpsc::channel::<oneshot::Sender<()>>(1);
        let sink = graphix_package_core::PrintSink::default();
        let (exit_req, exit) = graphix_package_core::ExitRequest::new();
        let seeded = sink.clone();
        let registration = registration_image_source().await;
        let limits = Limits { trace: None, activations, callable_reuse: true };
        let cfg = runtime_config(vec![], mode, registration, limits, tx, move |ctx| {
            ctx.libstate.set(seeded);
            ctx.libstate.set(exit_req);
        });
        let drainer = tokio::spawn(async move {
            loop {
                tokio::select! {
                    biased;
                    ev = rx.recv() => {
                        if ev.is_none() {
                            break;
                        }
                    }
                    ack = flush_rx.recv() => {
                        let Some(ack) = ack else { break };
                        while rx.try_recv().is_ok() {}
                        let _ = ack.send(());
                    }
                }
            }
        });
        let init = async move { TestCtx::start(cfg?).await };
        let ctx = match tokio::time::timeout(timeout, init).await {
            Ok(Ok(ctx)) => ctx,
            Ok(Err(e)) if is_os_start_error(&e) => {
                drainer.abort();
                return Err(Outcome::HarnessErr(format!("runtime init failed: {e:?}")));
            }
            Ok(Err(e)) => {
                drainer.abort();
                return Err(Outcome::RuntimeErr(format!("runtime init failed: {e:?}")));
            }
            Err(_) => {
                drainer.abort();
                return Err(Outcome::Timeout(Containment::Compile));
            }
        };
        if tokio::time::timeout(timeout, ctx.rt.wait_idle()).await.is_err() {
            ctx.rt.abort();
            let _ = tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
            drainer.abort();
            return Err(Outcome::Timeout(Containment::Compile));
        }
        let last_held = match tokio::time::timeout(timeout, Held::snapshot(&ctx)).await {
            Ok(Ok(h)) => h,
            Ok(Err(e)) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err(Outcome::RuntimeErr(format!("env_stats failed: {e:?}")));
            }
            Err(_) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err(Outcome::Timeout(Containment::Compile));
            }
        };
        let check_cleanup =
            cleanup_enabled() && !watched && matches!(mode, Mode::Interp | Mode::Jit);
        Ok(Self {
            watched,
            check_cleanup,
            ctx,
            sink,
            exit,
            drainer,
            flush_drainer,
            last_held,
        })
    }

    async fn drain_events(&self) -> bool {
        let (tx, rx) = oneshot::channel();
        if self.flush_drainer.send(tx).await.is_err() {
            return false;
        }
        tokio::time::timeout(Duration::from_secs(2), rx).await.is_ok()
    }

    pub(crate) async fn shutdown(self) {
        self.ctx.rt.abort();
        let _ = tokio::time::timeout(Duration::from_secs(2), self.ctx.shutdown()).await;
        self.drainer.abort();
    }

    /// Load, run, and delete `subj` once, returning `(outcome, post_delete_held, reusable)`.
    async fn run_once(
        &mut self,
        subj: &Subject,
        route: Route,
        timeout: Duration,
    ) -> (Outcome, Option<Held>, bool) {
        self.sink.take();
        let paused = match self.watched {
            false => None,
            true => match tokio::time::timeout(
                timeout,
                watched::PausedWatcher::connect(&self.ctx.rt),
            )
            .await
            {
                Ok(Ok(p)) => Some(p),
                Ok(Err(e)) => {
                    return (
                        Outcome::RuntimeErr(format!("debugger: {e:#}")),
                        None,
                        false,
                    );
                }
                Err(_) => return (Outcome::Timeout(Containment::Compile), None, false),
            },
        };
        if let Err(e) =
            self.ctx.rt.trace_start(subj.sched.max_events, subj.sched.max_cycles)
        {
            return (Outcome::RuntimeErr(format!("trace_start: {e}")), None, false);
        }
        let vfs: graphix_compiler::expr::ResolverRef =
            VfsResolver::new(subj.table.clone()).into();
        let loaded = tokio::time::timeout(
            timeout,
            self.ctx.rt.load_with_resolvers(subj.program(), vec![vfs]),
        )
        .await;
        let compiled = match loaded {
            Ok(Ok(c)) => c,
            Ok(Err(e)) => {
                if self.ctx.rt.budget_aborted() {
                    return (budget_containment(&self.ctx), None, false);
                }
                let resumed = match paused {
                    Some(p) => p.resume().await,
                    None => true,
                };
                let _ = self.ctx.rt.trace_stop();
                let (after, settled) = self.settle_after_delete(false).await;
                return (
                    Outcome::CompileErr(crate::outcome::CompileErr::from_error(&e)),
                    after,
                    resumed && settled,
                );
            }
            Err(_) => {
                self.ctx.rt.abort();
                return (Outcome::Timeout(Containment::Compile), None, false);
            }
        };
        let watcher = match paused {
            None => None,
            Some(p) => match tokio::time::timeout(timeout, p.watch_all()).await {
                Ok(Ok(w)) => Some(w),
                Ok(Err(e)) => {
                    drop(compiled);
                    return (
                        Outcome::RuntimeErr(format!("debugger: {e:#}")),
                        None,
                        false,
                    );
                }
                Err(_) => {
                    drop(compiled);
                    self.ctx.rt.abort();
                    return (Outcome::Timeout(Containment::Deadline), None, false);
                }
            },
        };
        let mut outcome = drive_loaded(
            &self.ctx,
            &mut self.exit,
            subj,
            route,
            timeout,
            &self.sink,
            compiled,
        )
        .await;
        let clean_detach = match watcher {
            None => true,
            Some(w) => {
                let (err, ok) =
                    w.finish_unwatching(matches!(outcome, Outcome::Trace(_))).await;
                if let Some(e) = err {
                    outcome = Outcome::RuntimeErr(format!("debugger: {e}"));
                }
                ok
            }
        };
        let exited = matches!(&outcome, Outcome::Trace(t) if t.exit.is_some());
        if exited
            || !clean_detach
            || matches!(
                outcome,
                Outcome::Timeout(_) | Outcome::RuntimeErr(_) | Outcome::HarnessErr(_)
            )
            || self.ctx.rt.budget_aborted()
        {
            if matches!(outcome, Outcome::Timeout(_)) {
                self.ctx.rt.abort();
            }
            return (outcome, None, false);
        }
        if self.ctx.rt.trace_stop().is_err() {
            return (outcome, None, false);
        }
        let (after, settled) = self.settle_after_delete(true).await;
        (outcome, after, settled)
    }

    async fn settle_after_delete(
        &mut self,
        allow_cancel_grace: bool,
    ) -> (Option<Held>, bool) {
        if tokio::time::timeout(Duration::from_secs(2), self.ctx.rt.wait_idle())
            .await
            .is_err()
        {
            self.ctx.rt.abort();
            return (None, false);
        }
        if !self.drain_events().await {
            self.ctx.rt.abort();
            return (None, false);
        }
        self.sink.take();
        // Only plain `Interp` and `Jit` slots run full `Held` leak checks
        // (matching `Pair::Cleanup` in `judged()`). Watched runtimes keep a
        // bounded LOG_CYCLES ring buffer of logged values across detaches.
        // Still recycle any slot that registered a permanent AbstractRep.
        if !self.check_cleanup {
            let reps = match tokio::time::timeout(
                Duration::from_secs(2),
                self.ctx.rt.with_ctx(|ctx| ctx.env.abstract_reps.len()),
            )
            .await
            {
                Ok(Ok(n)) => n,
                _ => return (None, false),
            };
            return (None, reps <= self.last_held.abstract_reps);
        }
        let mut after =
            match tokio::time::timeout(Duration::from_secs(2), Held::snapshot(&self.ctx))
                .await
            {
                Ok(Ok(h)) => h,
                _ => return (None, false),
            };
        // Cancelled tokio tasks from deleted async builtins may need one poll
        // tick to finish dropping after `ToGX::Delete`.
        if allow_cancel_grace && after.outstanding > self.last_held.outstanding {
            tokio::time::sleep(Duration::from_millis(50)).await;
            if tokio::time::timeout(Duration::from_secs(2), self.ctx.rt.wait_idle())
                .await
                .is_err()
            {
                self.ctx.rt.abort();
                return (None, false);
            }
            if !self.drain_events().await {
                self.ctx.rt.abort();
                return (None, false);
            }
            self.sink.take();
            after = match tokio::time::timeout(
                Duration::from_secs(2),
                Held::snapshot(&self.ctx),
            )
            .await
            {
                Ok(Ok(h)) => h,
                _ => return (None, false),
            };
        }
        (Some(after), true)
    }

    /// Run `subj` on this persistent runtime, checking whether cleanup grew
    /// `Held`. On first-time growth, runs a 2nd cycle in place to distinguish
    /// one-time stdlib lazy init from a genuine leak.
    pub(crate) async fn run_subject(
        &mut self,
        subj: &Subject,
        route: Route,
        timeout: Duration,
    ) -> (Outcome, bool /* leaked */, bool /* healthy */) {
        let before = self.last_held;
        let (outcome, after, reusable) = self.run_once(subj, route, timeout).await;
        if !reusable {
            return (outcome, false, false);
        }
        let Some(h1) = after else {
            return (outcome, false, true);
        };
        if !h1.grew_over(&before) {
            self.last_held = h1;
            return (outcome, false, true);
        }
        // Re-run once in place: one-time lazy stdlib init stabilizes on round 2,
        // while a genuine leak keeps growing.
        self.last_held = h1;
        let (_, after2, reusable2) = self.run_once(subj, route, timeout).await;
        if !reusable2 {
            return (outcome, false, false);
        }
        let Some(h2) = after2 else {
            return (outcome, false, false);
        };
        if h2.grew_over(&h1) {
            (outcome, true, false)
        } else if h2.abstract_reps > before.abstract_reps {
            // Top-level/static-module `Abstract<...>` definitions intentionally
            // remain in `env.abstract_reps` across delete to guard any held
            // `Any` values; recycle the slot so unrelated later subjects
            // reusing the same module/type name start clean.
            (outcome, false, false)
        } else {
            self.last_held = h2;
            (outcome, false, true)
        }
    }
}

/// Confirm whether `code` leaks runtime/compiler state monotonically across
/// load → run → delete cycles under `mode`.
pub(crate) async fn cleanup_check(
    code: &str,
    mode: Mode,
    tier: OracleTier,
    timeout: Duration,
    activations: Option<u64>,
) -> Option<Divergence> {
    let subj = Subject::parse(code, "test").ok()?;
    let mut rt = PersistentRt::start(mode, false, activations, timeout).await.ok()?;
    let mut rounds = Vec::with_capacity(3);
    for round in 0..3 {
        let (o, after, ok) = rt.run_once(&subj, Route::InLanguage, timeout).await;
        if !ok || !matches!(o, Outcome::Trace(_) | Outcome::CompileErr(_)) {
            rt.shutdown().await;
            return None;
        }
        let h = after?;
        rt.last_held = h;
        rounds.push(h);
        if round == 1 && !rounds[1].grew_over(&rounds[0]) {
            rt.shutdown().await;
            return None;
        }
    }
    rt.shutdown().await;
    let grew = rounds[2].grew_same(&rounds[1], &rounds[0]);
    if grew.is_empty() {
        return None;
    }
    let key: String = grew.iter().map(|(k, ..)| *k).collect::<Vec<_>>().join("+");
    let detail: String = grew
        .iter()
        .map(|(k, a, b, c)| format!("{k}: {a}->{b}->{c}"))
        .collect::<Vec<_>>()
        .join(", ");
    Some(Divergence {
        code: code.to_string(),
        reference: Outcome::RuntimeErr(key),
        tested: Outcome::RuntimeErr(detail),
        tier,
        pair: Pair::Cleanup(mode),
    })
}

/// Resident memory of this process, when the OS reports it.
fn resident_bytes() -> Option<u64> {
    #[cfg(target_os = "linux")]
    {
        let s = std::fs::read_to_string("/proc/self/statm").ok()?;
        let pages: u64 = s.split_whitespace().nth(1)?.parse().ok()?;
        // SAFETY: sysconf(_SC_PAGESIZE) is a pure read-only query.
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) }.max(0) as u64;
        Some(pages.saturating_mul(page))
    }
    #[cfg(not(target_os = "linux"))]
    {
        None
    }
}

/// Resident-set soft cap at which a persistent batch worker recycles its
/// runtimes so accumulated JIT arenas or allocations stay well under the
/// process address-space limit.
const PERSISTENT_RSS_CAP: u64 = 2 << 30;
const RECENT_CAP: usize = 16;

fn slot_idx(mode: Mode, watched: bool) -> Option<usize> {
    match (mode, watched) {
        (Mode::Interp, false) => Some(0),
        (Mode::Jit, false) => Some(1),
        (Mode::Par, false) => Some(2),
        (Mode::JitPar, false) => Some(3),
        (Mode::Unpruned, false) => Some(4),
        (Mode::Interp, true) => Some(5),
        (Mode::Jit, true) => Some(6),
        _ => None,
    }
}

/// Pool of reusable runtimes owned by one batch child: one slot per
/// non-session `(Mode, watched)` pair plus the persistent `--check` runtime.
pub(crate) struct PersistentPool {
    slots: [Option<PersistentRt>; 7],
    pub(crate) check_rt: Option<TestCtx>,
    pub(crate) recent: std::collections::VecDeque<String>,
}

impl PersistentPool {
    pub(crate) fn new() -> Self {
        Self {
            slots: [None, None, None, None, None, None, None],
            check_rt: None,
            recent: std::collections::VecDeque::with_capacity(RECENT_CAP),
        }
    }

    pub(crate) fn note_recent(&mut self, code: &str) {
        if self.recent.len() >= RECENT_CAP {
            self.recent.pop_front();
        }
        self.recent.push_back(code.to_string());
    }

    pub(crate) async fn recycle_slots(&mut self) {
        for slot in &mut self.slots {
            if let Some(rt) = slot.take() {
                rt.shutdown().await;
            }
        }
        self.recent.clear();
    }

    pub(crate) async fn maybe_recycle_on_rss(&mut self) {
        if resident_bytes().is_some_and(|b| b > PERSISTENT_RSS_CAP) {
            self.recycle_slots().await;
        }
    }

    pub(crate) async fn shutdown(mut self) {
        self.recycle_slots().await;
        if let Some(ctx) = self.check_rt.take() {
            let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
        }
    }

    /// Execute one non-session run on its persistent slot (starting lazily if
    /// absent), returning `(outcome, leaked)`.
    async fn run_one_persistent(
        &mut self,
        code: &str,
        subj: &Subject,
        r: Run,
        timeout: Duration,
        opts: RunOpts,
    ) -> (Outcome, bool) {
        let watched = r.session == Session::Watched;
        if r.route == Route::DispatchRecycle || !r.callable_reuse {
            let opts = RunOpts { watched, callable_reuse: r.callable_reuse, ..opts };
            let o = run_subject(code, r.mode, r.route, SessionImage::None, timeout, opts)
                .await
                .outcome;
            return (o, false);
        }
        let Some(idx) = slot_idx(r.mode, watched) else {
            let opts = RunOpts { watched, callable_reuse: r.callable_reuse, ..opts };
            let o = run_subject(code, r.mode, r.route, SessionImage::None, timeout, opts)
                .await
                .outcome;
            return (o, false);
        };
        let mut rt = match self.slots[idx].take() {
            Some(rt) => rt,
            None => match PersistentRt::start(r.mode, watched, None, timeout).await {
                Ok(rt) => rt,
                Err(o) => return (o, false),
            },
        };
        let (outcome, leaked, healthy) = rt.run_subject(subj, r.route, timeout).await;
        if healthy {
            self.slots[idx] = Some(rt);
        } else {
            rt.shutdown().await;
        }
        (outcome, leaked)
    }

    /// Execute a group of jobs: non-session runs execute on persistent slots
    /// (concurrently across distinct slots unless `serial_runs()`), while
    /// session jobs (`Cold`/`Warm`) still use fresh runtimes.
    pub(crate) async fn run_jobs(
        &mut self,
        code: &str,
        subj: &Subject,
        jobs: Vec<Job>,
        timeout: Duration,
        opts: RunOpts,
    ) -> (Vec<(Run, Outcome)>, bool /* any_leaked */) {
        if serial_runs() {
            let mut out = Vec::new();
            let mut leaked = false;
            for j in jobs {
                match j {
                    Job::Plain(r) => {
                        let (o, l) =
                            self.run_one_persistent(code, subj, r, timeout, opts).await;
                        leaked |= l;
                        out.push((r, o));
                    }
                    Job::Sessions { .. } => {
                        out.extend(do_job(code, j, timeout, opts).await);
                    }
                }
            }
            return (out, leaked);
        }
        // Extract distinct persistent slots so all jobs in the group can run
        // concurrently via join_all, then put healthy runtimes back.
        let mut taken: Vec<(usize, Option<PersistentRt>, Run)> = Vec::new();
        let mut overflow_plain: Vec<Run> = Vec::new();
        let mut session_jobs: Vec<Job> = Vec::new();
        let mut used = [false; 7];
        for j in jobs {
            match j {
                Job::Plain(r)
                    if r.route == Route::DispatchRecycle || !r.callable_reuse =>
                {
                    session_jobs.push(Job::Plain(r));
                }
                Job::Plain(r) => {
                    let watched = r.session == Session::Watched;
                    match slot_idx(r.mode, watched) {
                        Some(idx) if !used[idx] => {
                            used[idx] = true;
                            taken.push((idx, self.slots[idx].take(), r));
                        }
                        _ => overflow_plain.push(r),
                    }
                }
                Job::Sessions { .. } => session_jobs.push(j),
            }
        }
        let persistent_futs = taken.into_iter().map(|(idx, rt_opt, r)| {
            let watched = r.session == Session::Watched;
            async move {
                let mut rt = match rt_opt {
                    Some(rt) => rt,
                    None => {
                        match PersistentRt::start(r.mode, watched, None, timeout).await {
                            Ok(rt) => rt,
                            Err(o) => return (idx, r, o, false, None),
                        }
                    }
                };
                let (o, l, healthy) = rt.run_subject(subj, r.route, timeout).await;
                if healthy {
                    (idx, r, o, l, Some(rt))
                } else {
                    rt.shutdown().await;
                    (idx, r, o, l, None)
                }
            }
        });
        let session_futs =
            session_jobs.into_iter().map(|j| do_job(code, j, timeout, opts));
        let (p_done, s_done) = tokio::join!(
            futures::future::join_all(persistent_futs),
            futures::future::join_all(session_futs),
        );
        let mut out = Vec::new();
        let mut leaked = false;
        for (idx, r, o, l, rt_back) in p_done {
            if let Some(rt) = rt_back {
                self.slots[idx] = Some(rt);
            }
            leaked |= l;
            out.push((r, o));
        }
        out.extend(s_done.into_iter().flatten());
        for r in overflow_plain {
            let (o, l) = self.run_one_persistent(code, subj, r, timeout, opts).await;
            leaked |= l;
            out.push((r, o));
        }
        (out, leaked)
    }
}

/// Replay `priors` then `subject` on a fresh persistent pair `(ra, rb)` to
/// verify cross-program state contamination.
async fn reproduces_after_priors(
    priors: &[&str],
    subject: &str,
    ra: Run,
    rb: Run,
    strength: Strength,
    timeout: Duration,
) -> Option<(Outcome, Outcome)> {
    let subj = Subject::parse(subject, "test").ok()?;
    let mut pa =
        PersistentRt::start(ra.mode, ra.session == Session::Watched, None, timeout)
            .await
            .ok()?;
    let mut pb =
        PersistentRt::start(rb.mode, rb.session == Session::Watched, None, timeout)
            .await
            .ok()?;
    for &p in priors {
        let Ok(ps) = Subject::parse(p, "test") else {
            pa.shutdown().await;
            pb.shutdown().await;
            return None;
        };
        let ((_, _, oka), (_, _, okb)) = tokio::join!(
            pa.run_subject(&ps, Route::InLanguage, timeout),
            pb.run_subject(&ps, Route::InLanguage, timeout),
        );
        if !oka || !okb {
            pa.shutdown().await;
            pb.shutdown().await;
            return None;
        }
    }
    let ((oa, _, _), (ob, _, _)) = tokio::join!(
        pa.run_subject(&subj, ra.route, timeout),
        pb.run_subject(&subj, rb.route, timeout),
    );
    pa.shutdown().await;
    pb.shutdown().await;
    let comparable =
        |o: &Outcome| matches!(o, Outcome::Trace(_) | Outcome::CompileErr(_));
    if comparable(&oa) && comparable(&ob) && !oa.agrees_at(&ob, strength) {
        Some((oa, ob))
    } else {
        None
    }
}

/// If `(ra, rb)` diverged on a persistent pool for an `Exact` subject, check
/// whether fresh runtimes agree and whether one of `recent` reproduces the
/// contamination.
pub(crate) async fn check_contamination(
    recent: &[String],
    code: &str,
    pair: Pair,
    strength: Strength,
    timeout: Duration,
) -> Option<String> {
    if recent.is_empty() || matches!(pair, Pair::CallableReuse(_)) {
        return None;
    }
    let (ra, rb) = pair.runs()?;
    let (fa, fb) =
        tokio::join!(run_one_inner(code, ra, timeout), run_one_inner(code, rb, timeout),);
    if !fa.agrees_at(&fb, strength) {
        return None;
    }
    let deadline = tokio::time::Instant::now() + Duration::from_secs(12);
    let (la, lb) = pair.labels();
    let format_report = |priors: &[&str], oa: &Outcome, ob: &Outcome| {
        let mut s = format!(
            "// contamination: {pair:?} ({la}: {} vs {lb}: {})\n",
            render(oa),
            render(ob),
        );
        for (idx, p) in priors.iter().enumerate() {
            s.push_str(&format!("// prior-{idx}:\n{p}\n"));
        }
        s.push_str(&format!("// subject:\n{code}\n"));
        s
    };
    for p in recent.iter().rev().take(8) {
        if tokio::time::Instant::now() >= deadline {
            return None;
        }
        if let Some((oa, ob)) =
            reproduces_after_priors(&[p.as_str()], code, ra, rb, strength, timeout).await
        {
            return Some(format_report(&[p.as_str()], &oa, &ob));
        }
    }
    if recent.len() > 1 && tokio::time::Instant::now() < deadline {
        let refs: Vec<&str> = recent.iter().map(String::as_str).collect();
        if let Some((oa, ob)) =
            reproduces_after_priors(&refs, code, ra, rb, strength, timeout).await
        {
            return Some(format_report(&refs, &oa, &ob));
        }
    }
    None
}
