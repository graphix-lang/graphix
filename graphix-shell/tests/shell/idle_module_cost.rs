//! A cycle that walks none of a module's statements does no work for
//! them: a module's lets are as cheap to sit beside as the module
//! statement alone, with an interface or without one. A cycle that walks
//! them pays the walk alone: a let that re-raised nothing costs what an
//! expression statement does.

#![cfg(target_os = "linux")]

use super::common::Instructions;
use ahash::AHashMap;
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    CFlag, ParMode,
    expr::{Load, ModPath, VfsEntry, VfsResolver},
    rt::{GXConfig, GXEvent, GXRt},
};
use graphix_package::{Package, register_packages};
use netidx::publisher::Value;
use netidx_core::path::Path;
use tokio::sync::mpsc;

/// Run `program` with virtual module files `files` on the current thread
/// alone (no fusion, no forking), returning only the user-space instructions
/// retired by the cycles driven after `go` fires through the final
/// expression producing `0` — excluding startup, compilation, and teardown.
async fn walk_instructions(files: &[(&str, String)], program: &str) -> u64 {
    let (tx, mut rx) = mpsc::channel(64);
    let mut ctx = GXRt::new_state().expect("exec state");
    ctx.control.set_par_mode(ParMode::Off);
    let core = graphix_package_core::P;
    let (pkg_resolver, root) =
        register_packages(&mut ctx, std::iter::once(&core as &dyn Package))
            .expect("register core");
    let mut tbl = AHashMap::default();
    for (path, body) in files {
        tbl.insert(
            Path::from(ArcStr::from(*path)),
            VfsEntry::from(ArcStr::from(body.as_str())),
        );
    }
    let gx = GXConfig::builder(ctx, tx)
        .root(root)
        .resolvers(vec![pkg_resolver, VfsResolver::new(tbl)])
        .flags(CFlag::FusionDisabled.into())
        .build()
        .expect("build config")
        .start()
        .await
        .expect("start runtime");
    let go = gx.compile(literal!("let go: i64 = never()")).await.expect("compile go");
    let go_id = go
        .env
        .lookup_bind(&ModPath::root(), &ModPath(Path::from("go")))
        .expect("lookup go")
        .expect("go binding")
        .1
        .id;
    let prog = gx.load(Load::Text(ArcStr::from(program))).await.expect("load program");
    let done_id = prog.exprs.last().expect("done expr").id;
    gx.wait_idle().await.expect("initial cycle idle");
    while rx.try_recv().is_ok() {}
    let count = Instructions::count()
        .expect("count instructions (kernel.perf_event_paranoid must be 2 or lower)");
    gx.set(go_id, Value::I64(1)).expect("start walk");
    'done: loop {
        let batch = rx.recv().await.expect("runtime ended before reaching cycles");
        for ev in batch.iter() {
            if let GXEvent::Updated(id, Value::I64(0)) = ev
                && *id == done_id
            {
                break 'done;
            }
        }
    }
    let work = count.read();
    drop(prog);
    drop(go);
    drop(gx);
    work
}

/// A module of `lets` lets, `r` the last.
fn module(lets: usize) -> String {
    let mut s: String = (0..lets).map(|i| format!("let x{i} = {i};\n")).collect();
    s.push_str(&format!("let r = x0 + x{}\n", lets - 1));
    s
}

/// The walk instructions of a script counting to `cycles` beside the modules
/// `a` (with an interface) and `b` (without), `lets` lets each, reading both
/// once it is done.
async fn work(lets: usize, cycles: usize) -> u64 {
    let body = module(lets);
    let files = [
        ("/a.gx", body.clone()),
        ("/b.gx", body),
        ("/a.gxi", String::from("val r: i64\n")),
    ];
    let program = format!(
        "mod a;
mod b;
let mut n = go ~ 0;
n <- select n {{ k if k < {cycles} => k + 1, _ => never() }};
let s = a::r + b::r + n;
select n {{ {cycles} => s ~ 0, _ => never() }}
"
    );
    walk_instructions(&files, &program).await
}

#[tokio::test(flavor = "current_thread")]
async fn idle_module_statements_cost_a_cycle_nothing() {
    const LETS: usize = 1500;
    const CYCLES: usize = 3000;
    let big = work(LETS, CYCLES).await.saturating_sub(work(LETS, 1).await);
    let small = work(1, CYCLES).await.saturating_sub(work(1, 1).await);
    let per = big.saturating_sub(small) as f64 / (2 * LETS * CYCLES) as f64;
    eprintln!(
        "{CYCLES} cycles beside 2 x {LETS} lets: {big}; beside 2 x 1: {small}; \
         {per:.1} per statement and cycle"
    );
    assert!(per < 20.0, "{per:.1} instructions per idle statement and cycle")
}

/// The walk instructions of a self-loop counting to `cycles` inside a module
/// of `stmts`, with an interface or without one.
async fn walked(stmts: &str, interface: bool, cycles: usize) -> u64 {
    let body = format!(
        "{stmts}let mut n = super::go ~ 0;\nn <- select n {{ k if k < {cycles} => k + 1, _ => never() }}\n"
    );
    let mut files = vec![("/a.gx", body)];
    if interface {
        files.push(("/a.gxi", String::from("val n: i64\n")));
    }
    let program =
        format!("mod a;\nselect a::n {{ {cycles} => a::n ~ 0, _ => never() }}\n");
    walk_instructions(&files, &program).await
}

async fn walked_per(stmts: &str, interface: bool, count: usize, cycles: usize) -> f64 {
    let walk = walked(stmts, interface, cycles)
        .await
        .saturating_sub(walked(stmts, interface, 1).await);
    walk as f64 / ((cycles - 1) * count) as f64
}

#[tokio::test(flavor = "current_thread")]
async fn walked_module_lets_cost_what_expression_statements_do() {
    const STMTS: usize = 1500;
    const CYCLES: usize = 2000;
    let lets: String = (0..STMTS).map(|i| format!("let x{i} = {i};\n")).collect();
    let exprs: String = (0..STMTS).map(|i| format!("{i};\n")).collect();
    let base = walked_per(&exprs, false, STMTS, CYCLES).await;
    for (what, stmts, interface) in [
        ("lets", &lets, false),
        ("lets with an interface", &lets, true),
        ("expressions with an interface", &exprs, true),
    ] {
        let cost = walked_per(stmts, interface, STMTS, CYCLES).await;
        eprintln!(
            "{what}: {cost:.1} per walked statement and cycle; expressions {base:.1}"
        );
        assert!(
            cost - base < 15.0,
            "{what}: {cost:.1} instructions per walked statement and cycle, expressions \
             without an interface {base:.1}"
        )
    }
}
