// The image codecs against a real environment: the stdlib's
// registration plus a program, packed under an image session and
// restored into fresh cells, ids and maps.

use crate::{TEST_REGISTER, init};
use anyhow::{Context, Result};
use arcstr::{ArcStr, literal};
use bytes::Bytes;
use graphix_compiler::rt::{
    CompRes, GXConfigBuilder, GXEvent, GXHandle, GXRt, RegistrationImage,
};
use graphix_compiler::{
    ApplyView, BitFlags, CFlag, Node, NodeView, ParMode, PrintFlag, View,
    env::Env,
    expr::{Load, ModuleResolver, VfsEntry, VfsResolver},
    format_with_flags,
    image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
    typ::Type,
};
use graphix_package_core::testing::{
    self, Mode, PackageRef, Root, TestCtx, TestState, config, fixture_runtime,
};
use netidx::publisher::Value;
use netidx_core::pack::Pack;
use poolshark::global::GPooled;
use tokio::sync::{mpsc, oneshot};

fn show(t: &Type) -> String {
    format_with_flags(PrintFlag::DerefTVars, || t.to_string())
}

#[tokio::test]
async fn environment_round_trips() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let ctx = TestCtx::start(config(tx, TEST_REGISTER, vec![], |_| {})?).await?;
    assert!(
        !ctx.rt.env_stats().await?.restored,
        "the root was restored, where this test round-trips a compiled one"
    );
    let env = ctx
        .rt
        .compile(literal!(
            "{ type T = {a: i64, b: string}; let f = |x: T| -> i64 x.a; \
             let g = |y: i64| f({a: y, b: \"z\"}); g(1) }"
        ))
        .await?
        .env;
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::with_capacity(0);
    let bound = EncodeImage::with(&mut enc, || env.encoded_len());
    EncodeImage::with(&mut enc, || env.encode(&mut buf))?;
    assert_eq!(buf.len(), bound);
    let counts = enc.counts();
    assert!(counts.bind.len() > 100, "{counts:?}");
    let offsets = enc.finish(&mut buf);
    let image: Bytes = buf.freeze();
    let mut dec = ImageDecoder::new(counts, image.clone(), offsets)?;
    let restored = DecodeImage::with(&mut dec, || {
        let mut b = &image[..bound];
        let env = Env::decode(&mut b)?;
        assert!(b.is_empty());
        Ok::<_, anyhow::Error>(env)
    })?;
    assert_eq!(env.by_id.len(), restored.by_id.len());
    assert_eq!(env.lexical.modules.len(), restored.lexical.modules.len());
    assert!(env.lexical.modules.into_iter().eq(restored.lexical.modules.into_iter()));
    assert!(env.package_roots.iter().eq(restored.package_roots.iter()));
    assert_eq!(env.poly_binds.len(), restored.poly_binds.len());
    assert_eq!(env.trait_defs.len(), restored.trait_defs.len());
    assert_eq!(env.impls.len(), restored.impls.len());
    // every binding by name: same shape, relocated id, same type
    let mut checked = 0;
    for (scope, names) in &env.lexical.binds {
        let rnames = restored.lexical.binds.get(scope).expect("scope survives");
        assert_eq!(names.len(), rnames.len(), "{scope}");
        for (name, id) in names {
            let rid = rnames.get(name).expect("name survives");
            assert_ne!(id, rid, "ids relocate");
            let Some(b) = env.by_id.get(id) else {
                assert!(restored.by_id.get(rid).is_none(), "{scope}::{name}");
                continue;
            };
            let r = restored.by_id.get(rid).unwrap_or_else(|| panic!("{scope}::{name}"));
            assert_eq!(b.name, r.name);
            assert_eq!(b.scope, r.scope);

            assert_eq!(b.doc, r.doc);
            assert_eq!(b.pos, r.pos);
            assert_eq!(b.ori.text, r.ori.text);
            let kind = |b: &graphix_compiler::env::Bind| {
                b.binder.as_ref().map(std::mem::discriminant)
            };
            assert_eq!(kind(b), kind(r));
            assert_eq!(show(&b.typ), show(&r.typ), "{scope}::{name}");
            checked += 1;
        }
    }
    assert!(checked > 100, "{checked}");
    for (scope, defs) in &env.lexical.typedefs {
        let rdefs = restored.lexical.typedefs.get(scope).expect("typedef scope survives");
        for (name, td) in defs {
            let rtd = rdefs.get(name).expect("typedef survives");
            assert_eq!(show(td.typ()), show(rtd.typ()), "{scope}::{name}");
            assert_eq!(td.params().len(), rtd.params().len());
            assert_eq!(td.rep.as_ref().map(show), rtd.rep.as_ref().map(show));
        }
    }
    for (tid, def) in &env.trait_defs {
        let r = restored.trait_defs.get(tid).expect("trait ids are content-derived");
        assert_eq!(def.name, r.name);
        assert_eq!(def.methods.len(), r.methods.len());
        for (m, rm) in def.methods.iter().zip(r.methods.iter()) {
            assert_eq!(m.name, rm.name);
            assert_eq!(show(&Type::Fn(m.typ.clone())), show(&Type::Fn(rm.typ.clone())));
        }
    }
    ctx.shutdown().await;
    Ok(())
}

async fn eval_on(
    ctx: &TestCtx,
    rx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    code: &str,
) -> Result<Value> {
    let compiled = ctx.rt.compile(ArcStr::from(code)).await?;
    let eid = compiled.exprs[compiled.exprs.len() - 1].id;
    testing::next_update(&ctx.rt, rx, eid).await.with_context(|| code.to_owned())
}

/// A runtime restored from the registration image of another runs
/// the same programs to the same values.
#[tokio::test]
async fn registration_restores() -> Result<()> {
    let (tx, mut cold_rx) = mpsc::channel(10);
    let (image_tx, image_rx) = oneshot::channel();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(image_tx)),
    )
    .await?;
    let image = image_rx.await??;
    assert!(image.len() > 10_000, "{}", image.len());
    let (tx, mut warm_rx) = mpsc::channel(10);
    let warm = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::load(image)),
    )
    .await?;
    assert!(!cold.rt.env_stats().await?.restored);
    assert!(warm.rt.env_stats().await?.restored, "the warm runtime compiled cold");
    for code in [
        "{ let xs = [1, 2, 3]; array::fold(array::map(xs, |x| x * 2), 0, |a, b| a + b) }",
        "{ let s = \"hello world\"; str::len(s) + str::len(str::join(#sep: \", \", str::split(#pat: \" \", s))) }",
        "{ type P = {x: i64, y: i64}; let f = |p: P| -> i64 p.x * p.y; f({x: 6, y: 7}) }",
        "{ let m = {\"a\" => 1, \"b\" => 2}; select m{\"b\"} { i64 as n => n, _ => -1 } }",
        "{ let rec fact = |n: i64| -> i64 select n { 0 => 1, n => n * fact(n - 1) }; fact(10) }",
        "{ let x = 1.5; cast<string>(x + core::math::pi)$ }",
    ] {
        let a = eval_on(&cold, &mut cold_rx, code).await?;
        let b = eval_on(&warm, &mut warm_rx, code).await?;
        assert_eq!(a, b, "{code}");
    }
    cold.shutdown().await;
    warm.shutdown().await;
    Ok(())
}

/// Registration cold against warm, wall clock; run by hand:
/// `cargo test -p graphix-tests registration_timing -- --ignored --nocapture`
#[tokio::test]
#[ignore = "timing, run by hand"]
async fn registration_timing() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let (image_tx, image_rx) = oneshot::channel();
    let t0 = std::time::Instant::now();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(image_tx)),
    )
    .await?;
    let cold_time = t0.elapsed();
    let image = image_rx.await??;
    cold.shutdown().await;
    let mut warm_times = Vec::new();
    for _ in 0..5 {
        let (tx, _rx) = mpsc::channel(10);
        let t0 = std::time::Instant::now();
        let warm = TestCtx::start(
            config(tx, TEST_REGISTER, vec![], |_| {})?
                .registration(RegistrationImage::load(image.clone())),
        )
        .await?;
        warm_times.push(t0.elapsed());
        warm.shutdown().await;
    }
    eprintln!(
        "registration: cold {cold_time:?}, warm {warm_times:?}, image {} bytes",
        image.len()
    );
    Ok(())
}

/// Every root value the runtime produces until it settles, in order;
/// ids are relocated by the image, so the values are compared.
async fn first_values(
    rt: &GXHandle,
    rx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
) -> Result<Vec<Value>> {
    let mut out = Vec::new();
    let mut take = |mut batch: GPooled<Vec<GXEvent>>| {
        for e in batch.drain(..) {
            if let GXEvent::Updated(_, v) = e {
                out.push(graphix_package_core::testing::data(v));
            }
        }
    };
    let settled = tokio::time::timeout(testing::HANG_GUARD, rt.wait_settled());
    tokio::pin!(settled);
    loop {
        tokio::select! {
            r = &mut settled => {
                r.context("the program did not settle")??;
                break;
            }
            batch = rx.recv() => match batch {
                None => break,
                Some(batch) => take(batch),
            },
        }
    }
    while let Ok(batch) = rx.try_recv() {
        take(batch)
    }
    Ok(out)
}

/// A program of the node kinds package modules never produce at top
/// level: select with guards, catch with a connect, sampling, seq,
/// place references and writes through them, slices, maps, defaults,
/// casts, any, variants with payloads and lists.
const PROGRAM: &str = r#"
type P = {x: i64, y: i64};
let base = 10;
let pt: P = {x: 3, y: 4};
let arr = [1, 2, 3, 4];
let m = {"a" => 1, "b" => 2};
let f = |#scale = 2, v: i64| -> i64 v * scale + base;
let g = |v: i64| -> i64 select v { n if n < 0 => 0 - n, n => n };
let sum = array::fold(array::map(arr, |x| dbg(#dest: `Debug, x * 2)), 0, |a, b| a + b);
let text = "pt [pt.x] [pt.y] sum [sum]";
let with = {pt with x: 9};
let slice = arr[1..3];
let r = &base;
let d = *r;
let q = select m{"b"} { i64 as n => n, _ => 0 - 1 };
let checked = select 7 +? 1 { i64 as n => n, _ => 0 };
let tup = (1, "two");
let mut caught_v = 0;
let caught = { catch(e) caught_v <- e ~ 0 - 1; g(error(`Bad)?) };
let s = base ~ text;
let a = any(base, sum);
let sq = seq base { let v = base + 1; v };
type Shape = [`Circle(f64), `Rect(f64, f64), `Dot];
let shape: Shape = `Rect(2.0, 3.0);
let area = select shape { `Circle(r) => r * r, `Rect(w, h) => w * h, `Dot => 0.0 };
let l = [<1, 2, 3>];
let lsum = select l { [<h, t..>] => h + list::len(t), [<>] => 0 };
let mut cells = [10, 20, 30];
let cell = &mut cells[1];
*cell <- 99;
let mut named = {name: "n"};
let nf = &mut named.name;
*nf <- "m";
(f(#scale: 3, 4), g(0 - 5), sum, text, with.x, slice, d, q, checked, tup.1, caught_v, s, a, sq, cast<string>(base)$,
 shape, area, l, lsum, cells, named.name)
"#;

/// A program compiled with fusion on writes its kernels into the image;
/// the restored runtime runs them (the JIT, not the node-walk) to the
/// same values.
#[tokio::test]
async fn program_image_restores_kernels() -> Result<()> {
    kernels_restore(PROGRAM).await.map(|_| ())
}

/// A recursion whose collection callbacks call it: the image carries its
/// slot-root chains' layout and leaf.
#[tokio::test]
async fn program_image_restores_slot_root_chains() -> Result<()> {
    let values = kernels_restore(
        r#"
let rec t = |d: i64| -> i64 select d {
    0 => 1,
    _ => 1 + array::fold(array::map([d - 1, d - 1, 0], |c| t(c)), 0, |a, x| a + x)
};
let rec k = |n: i64| -> i64 select n { 0 => 0, _ => n + array::fold([n - 1], 0, |a, x| a + k(x)) };
(#[native] t(5), #[native] array::map([1, 2, 4], k))
"#,
    )
    .await?;
    let printed: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(printed, ["[i64:94, [i64:1, i64:3, i64:10]]"]);
    Ok(())
}

/// A recursion whose collections' callbacks are its own name: the image
/// carries the loops whose slots call the recursion's kernel.
#[tokio::test]
async fn program_image_restores_bare_recursion_loops() -> Result<()> {
    let values = kernels_restore(
        r#"
let rec t = |d: i64| -> i64 select d {
    0 => 1,
    _ => 1 + array::fold(array::map([d - 1, d - 1, 0], t), 0, |a, x| a + x)
};
let rec f = |a: i64, d: i64| -> i64 select d { 0 => a + 1, _ => array::fold([d - 1, 0], a + 1, f) };
let rec k = |n: i64| -> i64 select n { 0 => 0, _ => n + array::fold(array::map([n - 1], k), 0, |a, x| a + x) };
(#[native] t(5), #[native] f(0, 6), #[native] list::map([<1, 2, 4>], k))
"#,
    )
    .await?;
    let printed: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(printed, ["[i64:94, i64:13, [i64:1, i64:3, i64:10]]"]);
    Ok(())
}

type EventsRx = mpsc::Receiver<GPooled<Vec<GXEvent>>>;

async fn start_cold_cfg(
    cfg: GXConfigBuilder,
    program: &str,
    flags: BitFlags<CFlag>,
) -> Result<(TestCtx, Bytes)> {
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let ctx = TestCtx::start(
        cfg.flags(flags)
            .registration(RegistrationImage::save(reg_tx))
            .program(Load::Text(program.into()))
            .program_image(prog_tx),
    )
    .await?;
    let image = prog_rx.await??.image;
    Ok((ctx, image))
}

async fn start_warm_cfg(
    cfg: GXConfigBuilder,
    image: Bytes,
    flags: BitFlags<CFlag>,
    fallback: Option<&str>,
) -> Result<TestCtx> {
    let cfg = cfg.flags(flags).registration(RegistrationImage::load(image));
    let cfg = match fallback {
        Some(program) => cfg.program(Load::Text(program.into())),
        None => cfg,
    };
    TestCtx::start(cfg).await
}

async fn start_cold(
    program: &str,
    flags: BitFlags<CFlag>,
    resolvers: Vec<std::sync::Arc<dyn ModuleResolver>>,
    setup: impl FnOnce(&mut TestState) + Send + 'static,
) -> Result<(TestCtx, EventsRx, Bytes)> {
    let (tx, rx) = mpsc::channel(10);
    let cfg = config(tx, TEST_REGISTER, resolvers, setup)?;
    let (ctx, image) = start_cold_cfg(cfg, program, flags).await?;
    Ok((ctx, rx, image))
}

async fn start_warm(
    image: Bytes,
    flags: BitFlags<CFlag>,
    resolvers: Vec<std::sync::Arc<dyn ModuleResolver>>,
    fallback: Option<&str>,
    setup: impl FnOnce(&mut TestState) + Send + 'static,
) -> Result<(TestCtx, EventsRx)> {
    let (tx, rx) = mpsc::channel(10);
    let cfg = config(tx, TEST_REGISTER, resolvers, setup)?;
    let ctx = start_warm_cfg(cfg, image, flags, fallback).await?;
    Ok((ctx, rx))
}

/// `program` compiled cold with fusion on and restored from its image
/// produces the same values, the restored runtime running its kernels:
/// the values.
async fn kernels_restore(program: &str) -> Result<Vec<Value>> {
    let (cold, mut cold_rx, image) =
        start_cold(program, BitFlags::empty(), vec![], |_| {}).await?;
    let stats = cold.rt.fusion_stats().await?;
    assert!(stats.fused > 0, "the program must fuse something: {stats:?}");
    let cold_values = first_values(&cold.rt, &mut cold_rx).await?;
    cold.shutdown().await;
    let (warm, mut warm_rx) =
        start_warm(image, BitFlags::empty(), vec![], None, |_| {}).await?;
    // the root's owner; dropping it deletes the program
    let _program = warm.rt.program().await?.expect("the program restored");
    let warm_values = first_values(&warm.rt, &mut warm_rx).await?;
    assert_eq!(cold_values, warm_values);
    #[cfg(debug_assertions)]
    assert!(
        warm.rt.control().invocations().1 > 0,
        "the restored program must run its kernels"
    );
    warm.shutdown().await;
    Ok(warm_values)
}

/// How a session gets its program.
enum Run {
    /// Compiled from its source, writing its image.
    Cold,
    /// Restored from the image alone.
    Warm(Bytes),
    /// Restored from the image, else compiled from the source.
    WarmOrCold(Bytes),
}

/// What one session ran and kept.
struct Session {
    program: CompRes,
    values: Vec<Value>,
    /// The program image a cold run wrote.
    image: Option<Bytes>,
    restored: bool,
    forks: u64,
    /// The seq and eta lowerings the definitions hold once it settled.
    lowerings: usize,
}

/// One run of `program`, compiled cold, or restored from `image` alone
/// when given; the cold run also hands back the program image it wrote.
async fn session(program: &str, image: Option<Bytes>, par: ParMode) -> Result<Session> {
    let run = match image {
        None => Run::Cold,
        Some(image) => Run::Warm(image),
    };
    session_with(program, run, par, None).await
}

/// [`session`] as `run` says, under an activation budget, when given.
async fn session_with(
    program: &str,
    run: Run,
    par: ParMode,
    budget: Option<u64>,
) -> Result<Session> {
    let setup = move |ctx: &mut TestState| {
        ctx.control.set_par_mode(par);
        if let Some(b) = budget {
            ctx.control.set_activation_budget(b)
        }
    };
    let flags: BitFlags<CFlag> = CFlag::FusionDisabled.into();
    let (ctx, mut rx, written) = match run {
        Run::Cold => {
            let (ctx, rx, image) = start_cold(program, flags, vec![], setup).await?;
            (ctx, rx, Some(image))
        }
        Run::Warm(image) => {
            let (ctx, rx) = start_warm(image, flags, vec![], None, setup).await?;
            (ctx, rx, None)
        }
        Run::WarmOrCold(image) => {
            let (ctx, rx) =
                start_warm(image, flags, vec![], Some(program), setup).await?;
            (ctx, rx, None)
        }
    };
    let compiled = ctx.rt.program().await?.expect("the program compiled or restored");
    let values = first_values(&ctx.rt, &mut rx).await?;
    let stats = ctx.rt.env_stats().await?;
    let forks = ctx.rt.control().forks();
    ctx.shutdown().await;
    Ok(Session {
        program: compiled,
        values,
        image: written,
        restored: stats.restored,
        forks,
        lowerings: stats.lowerings_len,
    })
}

/// `program` compiled cold, writing its image, and restored from it:
/// each runtime's program and the root values it produced, in order.
async fn cold_and_warm(
    program: &str,
) -> Result<((CompRes, Vec<Value>), (CompRes, Vec<Value>))> {
    let Session { program: cold_program, values: cold_values, image, .. } =
        session(program, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    let Session { program: warm_program, values: warm_values, restored, .. } =
        session(program, Some(image), ParMode::from_env()).await?;
    assert!(restored, "the warm runtime compiled cold");
    Ok(((cold_program, cold_values), (warm_program, warm_values)))
}

/// Where a registration image's checksum is, after its magic and format.
const SEAL_AT: usize = 5;

/// The header's (heap, instance table, id counts) offsets and where they
/// sit in `image`. `image` is sealed at [`SEAL_AT`] and its offsets are in
/// order, or the layout this copies from `write_registration` moved.
fn image_offsets(image: &Bytes) -> (usize, u64, usize, usize) {
    use bytes::Buf;
    assert!(graphix_compiler::image::sealed(image, SEAL_AT), "the seal moved");
    let mut b = &image[SEAL_AT + 4..];
    String::decode(&mut b).expect("the isa");
    u64::decode(&mut b).expect("the build fingerprint");
    let header = image.len() - b.len();
    let (heap_at, table_at, counts_at) =
        (b.get_u64(), b.get_u64() as usize, b.get_u64() as usize);
    assert!(
        heap_at as usize <= table_at && table_at <= counts_at && counts_at <= image.len(),
        "the header moved: heap {heap_at}, table {table_at}, counts {counts_at}"
    );
    (header, heap_at, table_at, counts_at)
}

/// `image` with its instance table replaced by `rewrite` of it, the
/// header's offset of what follows moved by the change in length.
fn with_table(image: &Bytes, rewrite: impl FnOnce(&[u8]) -> Vec<u8>) -> Bytes {
    let (header, _, table_at, counts_at) = image_offsets(image);
    let rewritten = rewrite(&image[table_at..counts_at]);
    let mut out = image[..table_at].to_vec();
    out.extend_from_slice(&rewritten);
    let counts = table_at + rewritten.len();
    out.extend_from_slice(&image[counts_at..]);
    out[header + 16..header + 24].copy_from_slice(&(counts as u64).to_be_bytes());
    graphix_compiler::image::seal(&mut out, SEAL_AT);
    let out = Bytes::from(out);
    assert_eq!(image_offsets(&out).3, counts, "the rewrite moved the id counts");
    out
}

/// The number of instances `image`'s table holds.
fn instance_count(image: &Bytes) -> usize {
    let (_, _, table_at, counts_at) = image_offsets(image);
    let mut table = &image[table_at..counts_at];
    netidx_core::pack::decode_varint(&mut table).unwrap() as usize
}

/// `image` with its `k`th instance's offset `at` of the offset it had.
fn with_instance_at(image: &Bytes, k: usize, at: impl FnOnce(u64) -> u64) -> Bytes {
    use netidx_core::pack::{decode_varint, encode_varint};
    let (_, heap_at, table_at, _) = image_offsets(image);
    assert!((heap_at as usize) < table_at);
    with_table(image, |mut table| {
        let n = decode_varint(&mut table).unwrap();
        assert!(k < n as usize, "the program image holds {n} instances, not {}", k + 1);
        let mut rewritten = Vec::new();
        encode_varint(n, &mut rewritten);
        for _ in 0..k {
            for _ in 0..2 {
                encode_varint(decode_varint(&mut table).unwrap(), &mut rewritten);
            }
            let len = decode_varint(&mut table).unwrap();
            encode_varint(len, &mut rewritten);
            rewritten.extend_from_slice(&table[..len as usize]);
            table = &table[len as usize..];
        }
        encode_varint(decode_varint(&mut table).unwrap(), &mut rewritten);
        encode_varint(at(decode_varint(&mut table).unwrap()), &mut rewritten);
        rewritten.extend_from_slice(table);
        rewritten
    })
}

/// A runtime restored from an image holding a program runs it to the
/// same values, in the same order, as the runtime that compiled it.
#[tokio::test]
async fn program_image_restores() -> Result<()> {
    let ((cold_program, cold_values), (warm_program, warm_values)) =
        cold_and_warm(PROGRAM).await?;
    let last = cold_values.last().expect("the program produced its tuple");
    assert_eq!(
        format!("{last}"),
        "[i64:22, i64:5, i64:20, \"pt 3 4 sum 20\", i64:9, [i64:2, i64:3], i64:10, i64:2, \
         i64:8, \"two\", i64:-1, \"pt 3 4 sum 20\", i64:10, i64:11, \"10\", \
         [\"Rect\", f64:2., f64:3.], f64:6., [i64:1, i64:2, i64:3], i64:3, \
         [i64:10, i64:99, i64:30], \"m\"]"
    );
    assert_eq!(cold_program.exprs[0].output, warm_program.exprs[0].output);
    assert_eq!(show(&cold_program.exprs[0].typ), show(&warm_program.exprs[0].typ));
    assert_eq!(cold_values, warm_values);
    Ok(())
}

/// An image another build wrote is refused, as one written for another
/// isa is: the runtime given it compiles cold.
#[tokio::test]
async fn an_image_from_another_build_is_refused() -> Result<()> {
    let program = "let x = 20; x + 2";
    let Session { image, values: cold, .. } =
        session(program, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    let (header, ..) = image_offsets(&image);
    let mut other = image.to_vec();
    other[header - 1] ^= 1;
    graphix_compiler::image::seal(&mut other, SEAL_AT);
    let run = Run::WarmOrCold(Bytes::from(other));
    let Session { restored, values: warm, .. } =
        session_with(program, run, ParMode::from_env(), None).await?;
    assert!(!restored, "an image from another build was restored");
    assert_eq!(cold, warm);
    Ok(())
}

/// A function value prints as its source after a restore, as it does
/// cold: the lambda's spec travels in the image.
#[tokio::test]
async fn a_restored_function_prints_its_source() -> Result<()> {
    let program = "let f = |acc, x| str::len(x) + acc;\n\"[f]\"";
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    assert_eq!(cold, [Value::from("|acc, x| str::len(x) + acc")]);
    assert_eq!(cold, warm);
    Ok(())
}

/// A definition an instance defined carries the variables the
/// definitions around it declare: restored, an instance built at run time
/// names them in its body.
#[tokio::test]
async fn a_restored_nested_definition_names_its_enclosing_variables() -> Result<()> {
    let program = r#"let g = |q, p: 'a| {
  let f = |x: 'a| -> 'a { let v: 'a = x; v };
  array::map(q, |e| (e, f(p)))
};
let r = g([1, 2], "s");
"[r]""#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    assert_eq!(cold, [Value::from(r#"[(1, "s"), (2, "s")]"#)]);
    assert_eq!(cold, warm);
    Ok(())
}

/// A definition that constructs carries its parameter's lower bound in
/// its signature: restored, each call's context still decides it.
#[tokio::test]
async fn a_restored_constructor_keeps_its_lower_bound() -> Result<()> {
    let program = "type Box<'a> = Abstract<'a>;\nlet mk = |x| Box(x);\n\
                   let w: Box<[i64, string]> = mk(1);\nlet i = mk(2);\n\
                   \"[select w.0 { i64 as n => n, string as _ => 0 }] [i.0 + 1]\"";
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    assert_eq!(cold, [Value::from("1 3")]);
    assert_eq!(cold, warm);
    Ok(())
}

/// A dynamic module's interface keeps its items' positions in an image:
/// a refusal a restored module's body meets points where a cold one's
/// does.
#[tokio::test]
async fn a_restored_interface_keeps_its_positions() -> Result<()> {
    let program = r#"{ trait Val { val v: fn(self) -> i64 }; let status = mod foo dynamic { sig { use core; use super::Val; type Box<'a>; impl<'a> Val for Box<'a>; val make: fn(x: 'a) -> Box<'a> }; source r"type Box<'a> = Abstract<'a>; let make = |x| Box(x)" }; select status { error as e => e, null as _ => 2 } }"#;
    let item = program.find("impl<'a> Val").expect("the declared impl") + 1;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let refused = cold.last().expect("the module refused its body");
    assert!(
        format!("{refused}")
            .contains(&format!("compile error at line: 1, column: {item}")),
        "{refused}"
    );
    assert_eq!(cold, warm);
    Ok(())
}

/// A type a block declares is found after a restore as it is cold: a
/// default's type read into from data, and a default compiled at a call
/// that binds its callee at run time.
#[tokio::test]
async fn a_restored_block_type_is_found() -> Result<()> {
    let program = r##"{
    type L = [`X(i64)];
    let mk = |#k = { type L = [`Nil, `Cons(i64, L)]; |v: [`Y, `Z(L)]| v }, z: i64| (z, k);
    let (n, k) = mk(1);
    let h = |#d = { type K = [`Nil, `Cons(i64, K)]; let l: K = `Cons(1, `Nil); l }, x: i64| (d, x);
    let s = {k: |x: i64| h(x)};
    let t: {k: fn(x: i64) -> 'r} = s;
    let r = json::read(r#"["Z",["Cons",1,"Nil"]]"#);
    k(r$);
    (n, r, t.k(2))
}"##;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let last = cold.last().expect("the program produced its tuple");
    assert_eq!(
        format!("{last}"),
        r#"[i64:1, ["Z", ["Cons", i64:1, "Nil"]], [["Cons", i64:1, "Nil"], i64:2]]"#
    );
    assert_eq!(cold, warm);
    Ok(())
}

/// A function written above its block's typedef, kept past the deletion
/// of the activation that declared it and bound at run time, reads the
/// type the image carried: a block compiled again warm is named as it was
/// cold, so it declares the definition its rows name.
#[tokio::test]
async fn a_restored_block_type_outlives_its_activation() -> Result<()> {
    let program = r#"{
    let mk = |z: i64| {
        let f = |x: i64| -> (L, i64) { let b: L = x + z; (b, cast<L>("7")$ + x) };
        type L = i64;
        f
    };
    let mut xs = [10, 20];
    let fs = array::map(xs, |i| mk(i));
    let saved = once(fs);
    xs <- saved ~ [];
    let gone = select array::len(xs) { 0 => xs ~ saved, _ => never() };
    let mut h = never();
    h <- gone;
    let g = h[1]$;
    g(2)
}"#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let last = cold.last().expect("the program produced its tuple");
    assert_eq!(format!("{last}"), "[i64:22, i64:9]");
    assert_eq!(cold, warm);
    Ok(())
}

/// A trait a block declares is one trait warm as cold: a function bound
/// at run time after a restore dispatches it to the block's impl.
#[tokio::test]
async fn a_restored_block_trait_dispatches() -> Result<()> {
    let program = r#"{
    let r = {
        trait Tr { val m: fn(self) -> i64 };
        impl Tr for i64 { let m = |x| x + 1 };
        let mk = |z: i64| {
            let f = |x: Tr| Tr::m(x) + z;
            f
        };
        let mut xs = [10, 20];
        let fs = array::map(xs, |i| mk(i));
        let saved = once(fs);
        xs <- saved ~ [];
        let gone = select array::len(xs) { 0 => xs ~ saved, _ => never() };
        let mut h = never();
        h <- gone;
        let g = h[1]$;
        g(2)
    };
    r
}"#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let last = cold.last().expect("the program produced its value");
    assert_eq!(format!("{last}"), "i64:23");
    assert_eq!(cold, warm);
    Ok(())
}

/// A restored catch keeps the handler type its check sealed: a dynamic
/// module's later raise of another error is refused warm as cold.
#[tokio::test]
async fn a_restored_catch_stays_sealed() -> Result<()> {
    let program = r#"{ let mut caught = "none"; catch(e) caught <- select e.0.error { `A => "a" }; let a = select caught { "none" => error(`A)?, _ => 0 }; let status = mod foo dynamic { sig { use core; val y: i64 }; source r"let x = error(`B)?; let y = 1" }; status }"#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let refused = cold.last().expect("the module refused its body");
    assert!(format!("{refused}").contains("`A does not contain `B"), "{refused}");
    assert_eq!(cold, warm);
    Ok(())
}

#[tokio::test]
async fn dynamic_load_error_numbers_generated_tvars_identically_cold_and_warm()
-> Result<()> {
    let program = r#"{
        let status = mod foo dynamic {
            sig { use core; val a: i64; val w: i64 };
            source """
                let a = 1;
                let w = { catch(e: Error<`A>) e; error(`B)?; 1 }
            """
        };
        select status { error as e => "[e]", null as _ => "ok" }
    }"#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let msg = format!("{}", cold.last().expect("the module refused its body"));
    assert!(msg.contains("`A does not contain ErrChain<'_1>"), "{msg}");
    assert_eq!(cold, warm);
    Ok(())
}

#[tokio::test]
async fn dynamic_load_error_with_fresh_block_is_identical_cold_and_warm() -> Result<()> {
    let program = r#"{
        let status = mod foo dynamic {
            sig { use core; val a: i64 };
            source """
                let a = 1;
                let k = 1;
                let w = fresh k { let z: string = 1; z }
            """
        };
        select status { error as e => "[e]", null as _ => "ok" }
    }"#;
    let ((_, cold), (_, warm)) = cold_and_warm(program).await?;
    let msg = format!("{}", cold.last().expect("the module refused its body"));
    assert!(!msg.contains("#frv"), "{msg}");
    assert_eq!(cold, warm);
    Ok(())
}

/// `#[parallel]` and `#[serial]` restore with the program, on an
/// expression, a `let` and a definition alike.
#[tokio::test]
async fn program_image_restores_fork_control() -> Result<()> {
    let program = r#"
        let double = |xs: Array<i64>| #[parallel] array::map(xs, |x| x * 2);
        #[parallel]
        let triple = |xs: Array<i64>| array::map(xs, |x| x * 3);
        #[serial]
        let s = array::fold(double([1, 2, 3]), 0, |a, b| a + b);
        #[parallel] (double([s]), triple([4, 5]))
    "#;
    let Session {
        program: cold_program,
        values: cold_values,
        image,
        forks: cold_forks,
        ..
    } = session(program, None, ParMode::Auto).await?;
    let image = image.expect("the cold run wrote its image");
    let Session {
        program: warm_program,
        values: warm_values,
        restored,
        forks: warm_forks,
        ..
    } = session(program, Some(image), ParMode::Auto).await?;
    assert!(restored, "the warm runtime compiled cold");
    let last = cold_values.last().expect("the program produced its tuple");
    assert_eq!(format!("{last}"), "[[i64:24], [i64:12, i64:15]]");
    assert_eq!(cold_program.exprs[0].output, warm_program.exprs[0].output);
    assert_eq!(cold_values, warm_values);
    // Auto forks none of this program without its attributes
    assert!(cold_forks > 0, "the cold run forked nothing");
    assert_eq!(warm_forks, cold_forks, "the warm run lost fork control");
    Ok(())
}

/// `#[serial]` restores with the program: under `Force`, which forks at
/// every fork point, the program forks less with it than without it,
/// and as often warm as cold either way.
#[tokio::test]
async fn program_image_restores_serial() -> Result<()> {
    let body = "(array::map([1, 2, 3], |x| x * 2), array::map([4, 5], |x| x + 1))";
    let mut forks = Vec::new();
    for program in [format!("#[serial]\n{body}"), body.to_string()] {
        let Session { values: cold_values, image, forks: cold, .. } =
            session(&program, None, ParMode::Force).await?;
        let image = image.expect("the cold run wrote its image");
        let Session { values: warm_values, restored, forks: warm, .. } =
            session(&program, Some(image), ParMode::Force).await?;
        assert!(restored, "the warm runtime compiled cold");
        assert_eq!(cold_values, warm_values);
        forks.push((cold, warm));
    }
    let ((serial_cold, serial_warm), (plain_cold, plain_warm)) = (forks[0], forks[1]);
    assert!(serial_cold < plain_cold, "{forks:?}");
    assert!(serial_warm < plain_warm, "{forks:?}");
    assert_eq!(serial_cold, serial_warm, "{forks:?}");
    assert_eq!(plain_cold, plain_warm, "{forks:?}");
    Ok(())
}

/// A `#[parallel]` let inside a function, whose instances bind at run
/// time as its collection grows, keeps its attribute through the image:
/// the warm runtime forks as the cold one does.
#[tokio::test]
async fn program_image_restores_nested_fork_control() -> Result<()> {
    let program = r#"
        let mut n = 0;
        n <- select n { k if k < 6 => k + 1, _ => never() };
        let f = |xs: Array<i64>| {
            #[parallel]
            let ys = array::map(xs, |x| x * 2);
            array::fold(ys, 0, |a, b| a + b)
        };
        f(array::init(n * 20, |i| i))
    "#;
    let Session { values: cold_values, image, forks: cold_forks, .. } =
        session(program, None, ParMode::Auto).await?;
    let image = image.expect("the cold run wrote its image");
    let Session { values: warm_values, restored, forks: warm_forks, .. } =
        session(program, Some(image), ParMode::Auto).await?;
    assert!(restored, "the warm runtime compiled cold");
    assert_eq!(cold_values, warm_values);
    assert!(cold_forks > 0, "the cold run forked nothing");
    assert!(warm_forks > 0, "the warm run lost the nested #[parallel]");
    Ok(())
}

/// A fork point's verdict rides the image: a warm start's tuple, whose
/// callees are not decoded yet, forks from its first cycle, as it does
/// cold.
#[tokio::test]
async fn warm_fork_point_keeps_its_verdict() -> Result<()> {
    let program = r#"
        let f = |n: i64| n * 2;
        let g = |n: i64| n + 1;
        let mut k = 0;
        let r = (f(k), g(k));
        k <- r ~ select k { k if k < 6 => k + 1, _ => never() };
        r
    "#;
    let Session { values: cold_values, image, forks: cold_forks, .. } =
        session(program, None, ParMode::Force).await?;
    let image = image.expect("the cold run wrote its image");
    let Session { values: warm_values, restored, forks: warm_forks, .. } =
        session(program, Some(image), ParMode::Force).await?;
    assert!(restored, "the warm runtime compiled cold");
    assert_eq!(cold_values, warm_values);
    assert_eq!(warm_forks, cold_forks, "the warm tuple forked apart from the cold one");
    Ok(())
}

/// A warm start charges the activation budget what the cold run did: the
/// instances an image holds were built at compile time, uncharged, and
/// decoding one at its first dispatch charges nothing either.
#[tokio::test]
async fn warm_start_charges_the_budget_as_cold() -> Result<()> {
    let gs: String =
        (0..40).map(|i| format!("let g{i} = |x: i64| -> i64 x + {i};\n")).collect();
    let sum: Vec<String> = (0..40).map(|i| format!("g{i}(depth)")).collect();
    let program = format!(
        "let rec f = |n: i64| -> i64 select n {{ 0 => 0, k => k + f(k - 1) }};\n{gs}\
         let mut depth = 0;\n\
         depth <- select depth {{ d if d < 30 => d + 10, _ => never() }};\n\
         (f(depth), {})\n",
        sum.join(" + ")
    );
    let Session { values: cold, image, .. } =
        session_with(&program, Run::Cold, ParMode::Off, Some(30)).await?;
    let image = image.expect("the cold run wrote its image");
    let Session { values: warm, restored, .. } =
        session_with(&program, Run::Warm(image), ParMode::Off, Some(30)).await?;
    assert!(restored, "the warm runtime compiled cold");
    assert_eq!(cold.len(), 4, "the cold run fits the budget: {cold:?}");
    assert_eq!(cold, warm);
    Ok(())
}

/// An image whose instance table points outside its heap is refused when
/// it is read, so the session runs cold rather than fail a first call.
#[tokio::test]
async fn an_instance_outside_the_heap_is_refused() -> Result<()> {
    let Session { values: cold_values, image, .. } =
        session(PROGRAM, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    let past_the_end = image.len() as u64 + 1000;
    let bad = with_instance_at(&image, 0, |_| past_the_end);
    let Session { values, restored, .. } =
        session_with(PROGRAM, Run::WarmOrCold(bad), ParMode::from_env(), None).await?;
    assert!(!restored, "an image with an instance past its end restored");
    assert_eq!(cold_values, values);
    Ok(())
}

/// An instance whose bytes do not decode fails its site's first dispatch
/// alone: the site lets go of the reads it held for the instance and
/// binds its callee afresh, to the values the cold run made.
#[tokio::test]
async fn an_instance_that_does_not_decode_binds_afresh() -> Result<()> {
    let Session { values: cold_values, image, .. } =
        session(PROGRAM, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    for k in 0..instance_count(&image) {
        let bad = with_instance_at(&image, k, |at| at + 1);
        let Session { values, restored, .. } =
            session_with(PROGRAM, Run::WarmOrCold(bad), ParMode::from_env(), None)
                .await?;
        assert!(restored, "instance {k}: the image was refused at its read");
        assert_eq!(cold_values, values, "instance {k}");
    }
    Ok(())
}

/// An image that fails to read after its roots decoded (here the heap
/// does not start where the roots end) deletes them, the reads its imaged
/// call sites hold not yet registered, and the session runs cold.
#[tokio::test]
async fn a_read_failing_after_the_roots_runs_cold() -> Result<()> {
    let Session { values: cold_values, image, .. } =
        session(PROGRAM, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    let (header, heap_at, _, _) = image_offsets(&image);
    let mut bad = image.to_vec();
    bad[header..header + 8].copy_from_slice(&(heap_at - 1).to_be_bytes());
    graphix_compiler::image::seal(&mut bad, SEAL_AT);
    let Session { values, restored, .. } = session_with(
        PROGRAM,
        Run::WarmOrCold(Bytes::from(bad)),
        ParMode::from_env(),
        None,
    )
    .await?;
    assert!(!restored, "an image whose heap is misplaced restored");
    assert_eq!(cold_values, values);
    Ok(())
}

/// A callback whose body declares typedefs, one naming another, bound at
/// run time per slot: its instances take its check's types, whose
/// references to those typedefs the image carries resolved (a block's
/// scope is named by ids the image relocates).
#[tokio::test]
async fn program_image_restores_body_typedefs() -> Result<()> {
    const BODY_TYPEDEFS: &str = r#"
array::fold(array::init(20, |i| i), 0, |a, x| {
    type Box<'a> = { v: 'a };
    type Both = [Array<Box<i64>>, Array<Box<string>>];
    type BS = Array<Box<string>>;
    let b: Both = [{ v: x }];
    a + select b { BS as _ => 0, Array<Box<i64>> as _ => 1 }
})
"#;
    let ((_, cold_values), (_, warm_values)) = cold_and_warm(BODY_TYPEDEFS).await?;
    assert_eq!(cold_values.last(), Some(&Value::I64(20)), "{cold_values:?}");
    assert_eq!(cold_values, warm_values);
    Ok(())
}

/// An abstract type a function body declares is one type in every
/// instance of the function, cold and warm: its identity is the
/// declaration's place, not the instance's minted scope.
#[tokio::test]
async fn function_body_abstract_type_is_one_type() -> Result<()> {
    const BODY_ABSTRACT: &str = r#"
let outer = |x: i64| {
    let inner = |y: i64| {
        type T = Abstract<i64>;
        T(y)
    };
    inner(x)
};
let mk = |x: i64| {
    type U = Abstract<i64>;
    U(x)
};
let a = mk(1);
let h = select a { _ => mk };
(outer(1) == outer(1), a == h(1))
"#;
    let both = Value::Array(netidx_value::ValArray::from_iter([
        Value::Bool(true),
        Value::Bool(true),
    ]));
    let ((_, cold_values), (_, warm_values)) = cold_and_warm(BODY_ABSTRACT).await?;
    assert_eq!(cold_values.last(), Some(&both), "{cold_values:?}");
    assert_eq!(warm_values.last(), Some(&both), "{warm_values:?}");
    Ok(())
}

/// A program over a collection HOF with a recursive callee, whose
/// synthesized nodes share the process-static `NOP` expression.
const REPEATED: &str = r#"
let rec f = |n: i64| -> i64 select n { 0 => 0, _ => n + f(n - 1) };
array::fold([41], f(256), |acc, x| x + 1)
"#;

/// Images written and restored in turn in one process keep restoring:
/// each reserves its own id span, which the process's first ids do not
/// stretch (a span reaching back to them doubles the counter per round).
#[tokio::test]
async fn program_images_restore_round_after_round() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let (reg_tx, reg_rx) = oneshot::channel();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(reg_tx)),
    )
    .await?;
    let registration = reg_rx.await??;
    cold.shutdown().await;
    for i in 0..80 {
        let (tx, _rx) = mpsc::channel(10);
        let (prog_tx, prog_rx) = oneshot::channel();
        let writer = TestCtx::start(
            config(tx, TEST_REGISTER, vec![], |_| {})?
                .flags(CFlag::FusionDisabled.into())
                .registration(RegistrationImage::load(registration.clone()))
                .program(Load::Text(REPEATED.into()))
                .program_image(prog_tx),
        )
        .await?;
        let image = prog_rx.await??.image;
        writer.shutdown().await;
        let (tx, _rx) = mpsc::channel(10);
        let reader = TestCtx::start(
            config(tx, TEST_REGISTER, vec![], |_| {})?
                .flags(CFlag::FusionDisabled.into())
                .registration(RegistrationImage::load(image)),
        )
        .await?;
        assert!(reader.rt.env_stats().await?.restored, "round {i} compiled cold");
        reader.shutdown().await;
    }
    Ok(())
}

/// Builtins travel as their own bytes: the restart, cadence, option,
/// typed, unit and generated-node shapes, plus a collection intrinsic
/// passed as a value to a builtin.
const BUILTINS: &str = r#"
let n = 5;
let clock = 1;
let o = once(n);
let c = count(n);
let h = hold(#clock: clock, n);
let u = uniq(n);
let tk = take(#n: 3, n);
let sk = skip(#n: 0, n);
let q = queue(#clock: clock, n);
let th = throttle(n);
let fe = filter(n, |x| x > 1);
let fm = filter(array::flat_map, |x| true);
let om = opt::map(n, |x| x + 1);
let oe = opt::or_else(null, || 7);
let os = opt::is_some_and(n, |x| x > 1);
let p: Result<i64, `ParseError(string)> = str::parse("42");
let sq = math::sqrt(16.0);
let e = is_err(n);
(o, c, h, u, tk, sk, q, th, fe, om, oe, os, p, sq, e, dbg(n))
"#;

#[tokio::test]
async fn program_image_restores_builtins() -> Result<()> {
    let flags: BitFlags<CFlag> = CFlag::FusionDisabled.into();
    let (cold, mut cold_rx, image) = start_cold(BUILTINS, flags, vec![], |_| {}).await?;
    let cold_values = first_values(&cold.rt, &mut cold_rx).await?;
    let last = cold_values.last().expect("the program produced its tuple");
    assert_eq!(
        format!("{last}"),
        "[i64:5, i64:1, i64:5, i64:5, i64:5, i64:5, i64:5, i64:5, i64:5, i64:6, i64:7, \
         true, i64:42, f64:4., false, i64:5]"
    );
    let (warm, mut warm_rx) = start_warm(image, flags, vec![], None, |_| {}).await?;
    // the root's owner; dropping it deletes the program
    let _program = warm.rt.program().await?.expect("the program restored");
    let warm_values = first_values(&warm.rt, &mut warm_rx).await?;
    assert_eq!(cold_values, warm_values);
    cold.shutdown().await;
    warm.shutdown().await;
    Ok(())
}

/// A registration image that cannot be read (truncated, or a trailer
/// claiming more objects than any memory holds) fails the read, and the
/// runtime compiles cold as if there were no image.
#[tokio::test]
async fn a_bad_registration_image_runs_cold() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let (image_tx, image_rx) = oneshot::channel();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(image_tx)),
    )
    .await?;
    let image = image_rx.await??;
    cold.shutdown().await;
    // the instance table's count made huge: the decoder must bound it
    // by the bytes the table holds
    let huge = with_table(&image, |mut table| {
        netidx_core::pack::decode_varint(&mut table).unwrap();
        let mut rewritten = Vec::new();
        netidx_core::pack::encode_varint(1 << 62, &mut rewritten);
        rewritten.extend_from_slice(table);
        rewritten
    });
    // one letter's case flipped inside a string, which would decode: the
    // checksum refuses it before anything does
    let mut flipped = image.to_vec();
    let at = flipped
        .windows(8)
        .position(|w| w == b"ErrChain")
        .expect("the image holds the name ErrChain");
    flipped[at + 3] ^= 0x20;
    for bad in [image.slice(..image.len() / 2), huge, Bytes::from(flipped)] {
        let (tx, mut rx) = mpsc::channel(10);
        let warm = TestCtx::start(
            config(tx, TEST_REGISTER, vec![], |_| {})?
                .registration(RegistrationImage::load(bad)),
        )
        .await?;
        assert!(!warm.rt.env_stats().await?.restored, "a bad image was restored");
        let v = eval_on(&warm, &mut rx, "{ let xs = [1, 2, 3]; array::len(xs) }").await?;
        assert_eq!(v, Value::I64(3));
        warm.shutdown().await;
    }
    Ok(())
}

/// A restored module with an interface is scheduled when its interface
/// bindings are written, as the one compiled was.
#[tokio::test]
async fn a_restored_module_hears_its_interface() -> Result<()> {
    let files = || {
        vec![VfsResolver::new(ahash::AHashMap::from_iter([
            (
                netidx_core::path::Path::from("/m.gxi"),
                VfsEntry::from(literal!("val x: &mut i64; val y: i64")),
            ),
            (
                netidx_core::path::Path::from("/m.gx"),
                VfsEntry::from(literal!(
                    "let mut cell = 0; let x = &mut cell; let y = cell + 1"
                )),
            ),
        ]))]
    };
    let program = literal!(
        "mod m; let mut n = 0; select n { k if k < 3 => n <- k + 1, _ => never() }; \
         *m::x <- n ~ n * 10; m::y"
    );
    let flags: BitFlags<CFlag> = CFlag::FusionDisabled.into();
    let (cold, mut cold_rx, image) = start_cold(&program, flags, files(), |_| {}).await?;
    let cold_values = first_values(&cold.rt, &mut cold_rx).await?;
    assert_eq!(cold_values.last(), Some(&Value::I64(31)), "{cold_values:?}");
    cold.shutdown().await;
    let (warm, mut warm_rx) = start_warm(image, flags, files(), None, |_| {}).await?;
    // the root's owner; dropping it deletes the program
    let _program = warm.rt.program().await?.expect("the program restored");
    assert_eq!(cold_values, first_values(&warm.rt, &mut warm_rx).await?);
    warm.shutdown().await;
    Ok(())
}

/// A restored module takes what its interface declared when its program
/// is dropped, as the one compiled does: the same program compiles
/// again, its module, trait and core impl declared anew.
#[tokio::test]
async fn a_restored_module_dropped_is_declared_again() -> Result<()> {
    let files = || {
        vec![VfsResolver::new(ahash::AHashMap::from_iter([
            (
                netidx_core::path::Path::from("/m.gxi"),
                VfsEntry::from(literal!(
                    "trait Sh { val sh: fn(self) -> i64 }; type C; impl Sh for C; \
                     impl Cast for C; val make: fn(x: i64) -> C"
                )),
            ),
            (
                netidx_core::path::Path::from("/m.gx"),
                VfsEntry::from(literal!(
                    "type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 10 }; \
                     impl Cast for C { let to_value = |c: C| Sh::sh(c) }; \
                     let make = |x: i64| C(x)"
                )),
            ),
        ]))]
    };
    let program = literal!("mod m; json::write_str(m::make(3))$");
    let expected = [Value::String(literal!("{\"C\":30}"))];
    let (cold, mut cold_rx, image) =
        start_cold(&program, BitFlags::empty(), files(), |_| {}).await?;
    assert_eq!(first_values(&cold.rt, &mut cold_rx).await?, expected);
    cold.shutdown().await;
    let (warm, mut warm_rx) =
        start_warm(image, BitFlags::empty(), files(), None, |_| {}).await?;
    assert!(warm.rt.env_stats().await?.restored, "the warm runtime compiled cold");
    let restored = warm.rt.program().await?.expect("the program restored");
    assert_eq!(first_values(&warm.rt, &mut warm_rx).await?, expected);
    drop(restored);
    assert_eq!(eval_on(&warm, &mut warm_rx, &program).await?, expected[0]);
    warm.shutdown().await;
    Ok(())
}

/// A `<-` to either binding of an interface pair reaches every call
/// through the other, and outlasts its arm's sleep, from the image as cold.
#[tokio::test]
async fn a_restored_interface_pair_calls_what_was_written() -> Result<()> {
    use super::modules::{
        A_WRITE_IN_A_SLEEPING_ARM, BODY_WRITE_BEFORE_A_LOAD, BODY_WRITES_ITS_VAL,
        ROOT_WRITE_BEFORE_A_LOAD, ROOT_WRITES_A_VAL, ROOT_WRITES_AN_ALIASED_VAL,
    };
    let program = literal!("mod test; test::result");
    let fixtures: [(&[(&str, &str)], Value); 6] = [
        (&BODY_WRITES_ITS_VAL.files(), Value::I64(101)),
        (&ROOT_WRITES_A_VAL.files(), Value::I64(101)),
        (&ROOT_WRITES_AN_ALIASED_VAL.files(), Value::I64(101)),
        (&BODY_WRITE_BEFORE_A_LOAD.files(), Value::I64(101)),
        (&[("/test.gx", ROOT_WRITE_BEFORE_A_LOAD)], Value::I64(101)),
        (&A_WRITE_IN_A_SLEEPING_ARM.files(), Value::String("101 101".into())),
    ];
    let fused = BitFlags::empty();
    let walked = CFlag::FusionDisabled.into();
    for ((fixture, expected), flags) in
        fixtures.iter().flat_map(|f| [(f, fused), (f, walked)])
    {
        let root = fixture[0].1;
        let files = || {
            let files = fixture.iter().map(|(path, text)| {
                (
                    netidx_core::path::Path::from(*path),
                    VfsEntry::from(ArcStr::from(*text)),
                )
            });
            vec![VfsResolver::new(ahash::AHashMap::from_iter(files))]
        };
        let (cold, mut cold_rx, image) =
            start_cold(&program, flags, files(), |_| {}).await?;
        assert_eq!(
            first_values(&cold.rt, &mut cold_rx).await?,
            [expected.clone()],
            "{root} cold"
        );
        cold.shutdown().await;
        let (warm, mut warm_rx) = start_warm(image, flags, files(), None, |_| {}).await?;
        assert!(
            warm.rt.env_stats().await?.restored,
            "{root}: the warm runtime compiled cold"
        );
        // the root's owner; dropping it deletes the program
        let _program = warm.rt.program().await?.expect("the program restored");
        assert_eq!(
            first_values(&warm.rt, &mut warm_rx).await?,
            [expected.clone()],
            "{root} warm"
        );
        warm.shutdown().await;
    }
    Ok(())
}

/// `lsp_mode` is the runtime's configuration: a restore keeps the
/// runtime's own, not the writer's.
#[tokio::test]
async fn a_restored_env_keeps_the_runtimes_lsp_mode() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let (image_tx, image_rx) = oneshot::channel();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(image_tx)),
    )
    .await?;
    let image = image_rx.await??;
    cold.shutdown().await;
    let (tx, _rx) = mpsc::channel(10);
    let warm = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .lsp_mode(true)
            .registration(RegistrationImage::load(image)),
    )
    .await?;
    assert!(warm.rt.get_env().await?.ide.is_lsp());
    warm.shutdown().await;
    Ok(())
}

/// A variable only an imaged instance body reads, in an arm entered
/// after the image was taken, is read on a warm start as on a cold one:
/// the body reads the value `g` took before the arm's entry, and `late`,
/// written the cycle after the entry with nothing else firing, schedules
/// its statement and reaches the body's `count`.
#[tokio::test]
async fn imaged_body_reads_are_registered() -> Result<()> {
    let program = r#"
        let mut tick = 0;
        tick <- select tick { 0 => 1, _ => never() };
        let mut g: i64 = never();
        g <- select tick { 1 => 42, _ => never() };
        let mut sel = 0;
        sel <- g ~ 1;
        let mut late: i64 = never();
        late <- select sel { 1 => 7, _ => never() };
        let f = |x: i64| -> string "[x] [g] [count(late)]";
        select sel { 0 => "A", _ => f(sel) }
    "#;
    let ((_, cold_values), (_, warm_values)) = cold_and_warm(program).await?;
    let shown = |vs: &[Value]| vs.iter().map(|v| format!("{v}")).collect::<Vec<_>>();
    assert_eq!(shown(&cold_values), ["\"A\"", "\"1 42 1\""]);
    assert_eq!(cold_values, warm_values);
    Ok(())
}

/// A variable only a nested imaged body reads, its site in an arm of a
/// callee that already decoded, entered after the image was taken, is
/// read as on a cold start: the site that decoded outside every heap
/// instance holds the reads of its whole tree.
#[tokio::test]
async fn nested_imaged_body_reads_are_registered() -> Result<()> {
    let program = r#"
        let mut tick = 0;
        tick <- select tick { 0 => 1, _ => never() };
        let mut g: i64 = never();
        g <- select tick { 1 => 42, _ => never() };
        let mut sel = 0;
        sel <- g ~ 1;
        let mut late: i64 = never();
        late <- select sel { 1 => 7, _ => never() };
        let f = |x: i64| -> string "[x] [g] [count(late)]";
        let h = |s: i64| -> string select s { 0 => "A", _ => f(s) };
        h(sel)
    "#;
    let ((_, cold_values), (_, warm_values)) = cold_and_warm(program).await?;
    let shown = |vs: &[Value]| vs.iter().map(|v| format!("{v}")).collect::<Vec<_>>();
    assert_eq!(shown(&cold_values), ["\"A\"", "\"1 42 1\""]);
    assert_eq!(cold_values, warm_values);
    Ok(())
}

/// The program image `program` writes, compiled with fusion on.
async fn fused_program_image(program: &str) -> Result<Bytes> {
    let (ctx, _rx, image) =
        start_cold(program, BitFlags::empty(), vec![], |_| {}).await?;
    ctx.shutdown().await;
    Ok(image)
}

/// Restored bindings keep their mutability and binder kind across an image: an
/// immutable `let` refuses writes and `&mut` while the program lives and after
/// it is dropped, a `let mut` (in root or program, including a warm-restored
/// `CallSite`) accepts writes and `&mut` and updates live callers, a stdlib
/// binding refuses cross-module writes, and a restored `let rec` (`Binder::Rec`)
/// keeps its refusal reason.
#[tokio::test]
async fn a_restored_static_call_holds_its_callee_while_it_lives() -> Result<()> {
    let cfg_with_f = |tx| -> Result<GXConfigBuilder> {
        let mut ctx = graphix_compiler::rt::GXRt::new_state()?;
        let (modules, root) =
            graphix_package::register_packages(&mut ctx, TEST_REGISTER.iter().copied())?;
        let root: ArcStr = format!(
            "{root};\n\
             let f = |s: string| -> i64 str::len(s);\n\
             let mut mf: fn(s: string) -> i64 = |s: string| -> i64 str::len(s);\n\
             let rec rf = |n: i64| -> i64 select n {{ 0 => 0, n => rf(n - 1) }}"
        )
        .into();
        Ok(graphix_compiler::rt::GXConfig::builder(ctx, tx)
            .root(root)
            .resolvers(vec![modules]))
    };
    let fused = BitFlags::empty();
    let walked = CFlag::FusionDisabled.into();
    for (program, flags) in [
        ("f(\"abc\")", walked),
        ("{ let h = f; h(\"abc\") }", walked),
        ("{ let g = |s: string| -> i64 f(s); g(\"abc\") }", walked),
        (
            "{ let g = |s: string| -> i64 f(s); \
             let b = false; select b { true => g(\"abc\"), false => 0 } }",
            walked,
        ),
        ("{ let g = |s: string| -> i64 f(s) + 1; g(\"abc\") }", fused),
        ("mf(\"abc\")", walked),
        ("let mut pm: i64 = 10; (mf(\"abc\"), pm)", walked),
    ] {
        let (tx, _rx) = mpsc::channel(10);
        let (cold, image) = start_cold_cfg(cfg_with_f(tx)?, program, flags).await?;
        assert_eq!(
            cold.rt.fusion_stats().await?.fused > 0,
            flags.is_empty(),
            "{program}"
        );
        cold.shutdown().await;
        let (tx, mut warm_rx) = mpsc::channel(10);
        let warm = start_warm_cfg(cfg_with_f(tx)?, image, flags, None).await?;
        assert!(
            warm.rt.env_stats().await?.restored,
            "{program}: the warm runtime compiled cold"
        );
        let root = warm.rt.program().await?.expect("the program restored");
        let write_imm = || warm.rt.compile(literal!("f <- |s: string| 0"));
        let e = write_imm().await.expect_err(program);
        assert!(
            format!("{e:#}").contains("cannot write `f`: binding is not declared `mut`"),
            "{program}: {e:#}"
        );
        let ref_imm = warm.rt.compile(literal!("let _ = &mut f; 0")).await.unwrap_err();
        assert!(
            format!("{ref_imm:#}").contains(
                "cannot take a writable reference (&mut) to `f`: binding is not declared `mut`"
            ),
            "{program}: {ref_imm:#}"
        );
        let ref_mut = warm.rt.compile(literal!("let r = &mut mf; (*r)(\"abc\")")).await?;
        let rv = eval_on(&warm, &mut warm_rx, "mf(\"abc\")").await?;
        assert_eq!(rv, Value::I64(3), "{program}");
        drop(ref_mut);
        let _w = warm.rt.compile(literal!("mf <- |s: string| 0")).await?;
        warm.rt.wait_settled().await?;
        let v = eval_on(&warm, &mut warm_rx, "mf(\"abc\")").await?;
        assert_eq!(v, Value::I64(0), "{program}");
        if program.contains("let mut pm") {
            let _pmw = warm.rt.compile(literal!("pm <- 42")).await?;
            warm.rt.wait_settled().await?;
            let pv = eval_on(&warm, &mut warm_rx, "pm").await?;
            assert_eq!(pv, Value::I64(42), "{program}");
        }
        let rec_err =
            warm.rt.compile(literal!("rf <- |n: i64| -> i64 n")).await.unwrap_err();
        assert!(
            format!("{rec_err:#}").contains("recursive bindings are immutable"),
            "{program}: {rec_err:#}"
        );
        drop(root);
        let e2 = write_imm().await.expect_err(program);
        assert!(
            format!("{e2:#}").contains("cannot write `f`: binding is not declared `mut`"),
            "{program}: {e2:#}"
        );
        let stdlib_e =
            warm.rt.compile(literal!("str::len <- |s: string| 0")).await.unwrap_err();
        assert!(
            format!("{stdlib_e:#}").contains("belongs to module str, not this module"),
            "{program}: {stdlib_e:#}"
        );
        warm.shutdown().await;
    }
    Ok(())
}

/// A chain of recursive kernels, each calling the one before and itself
/// twice, shares its callees' activation layouts: its image grows with
/// the chain, not with the layouts' copies (3^n).
#[tokio::test]
async fn a_recursive_kernel_chain_images_its_layouts_once() -> Result<()> {
    let chain = |n: usize| {
        let rhs = |f: &str| format!("{f}(n - 1) + {f}(n - 2) + 1");
        let mut s = format!(
            "let rec f0 = |n: i64| -> i64 select n < 1 {{ true => 0, false => {} }};\n",
            rhs("f0")
        );
        for k in 1..n {
            s.push_str(&format!(
                "let rec f{k} = |n: i64| -> i64 select n < 1 {{ true => f{}(n), false => {} }};\n",
                k - 1,
                rhs(&format!("f{k}"))
            ));
        }
        s.push_str(&format!("let x = 3;\n#[native] f{}(x)\n", n - 1));
        s
    };
    let short = fused_program_image(&chain(8)).await?.len();
    let long = fused_program_image(&chain(12)).await?.len();
    assert!(long - short < 256 * 1024, "8 links: {short} bytes, 12 links: {long} bytes");
    Ok(())
}

/// A function defined in a block keeps its seq's lowering across a
/// restore: lowerings are keyed by expression alone, so a run-time
/// instance after a warm start finds the restored one and adds none.
#[tokio::test(flavor = "multi_thread")]
async fn a_block_function_keeps_its_lowering_warm() -> Result<()> {
    const PROGRAM: &str = "{ let g = |x: i64| -> i64 seq x { let a = x + 1; a * 2 }; \
                           let mut n = 1; select n { k if k < 4 => n <- k + 1, _ => never() }; \
                           array::map(array::init(n, |i| i), |x| g(x)) }";
    let Session { values: cold_values, image, lowerings: cold, .. } =
        session(PROGRAM, None, ParMode::from_env()).await?;
    let image = image.expect("the cold run wrote its image");
    let Session { values: warm_values, restored, lowerings: warm, .. } =
        session(PROGRAM, Some(image), ParMode::from_env()).await?;
    assert!(restored, "the warm runtime compiled cold");
    assert_eq!(cold_values, warm_values);
    assert_eq!(cold, warm, "the warm run lowered again");
    Ok(())
}

#[cfg(debug_assertions)]
#[tokio::test]
async fn nested_sample_argument_slots_restore_fusion() -> Result<()> {
    let image =
        fused_program_image(super::fusion::NESTED_SAMPLE_ARGUMENT_IN_SLOTS).await?;
    let (tx, mut rx) = mpsc::channel(10);
    let warm = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .flags(Default::default())
            .registration(RegistrationImage::load(image)),
    )
    .await?;
    let _program = warm.rt.program().await?.expect("the program restored");
    let values = first_values(&warm.rt, &mut rx).await?;
    assert!(
        matches!(&values[..], [Value::Array(a)] if a[..] == [Value::I64(2), Value::I64(3), Value::I64(4)])
    );
    assert_eq!(warm.rt.control().invocations().0, 3);
    warm.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn banked_request_values_restore() -> Result<()> {
    let ((_, cold), (_, warm)) =
        cold_and_warm(super::seqq::DELAYED_CAPTURE_REQUESTS).await?;
    assert_eq!(cold, warm);
    assert_eq!(warm.len(), 3);
    for (n, value) in warm.iter().enumerate() {
        assert!(
            matches!(value, Value::Array(a)
            if a[..] == [Value::I64(n as i64 + 1), Value::I64(22)]),
            "{value:?}"
        );
    }
    Ok(())
}

/// A body's abstract type whose representation names itself and another
/// typedef of the body, bound at run time by collection slots and a
/// dynamic call: each bind declares it again, and its representation is
/// the registration's, restored or not.
#[tokio::test]
async fn a_restored_body_abstract_keeps_its_representation() -> Result<()> {
    const BODY_ABSTRACT_REP: &str = r#"
let f = |x: i64| {
    type M = [i64, null];
    type N = Abstract<[`C(M, N), `Nil]>;
    N(`C(x, N(`Nil))) == N(`C(2, N(`Nil)))
};
let fs = [f, f];
let g = fs[1]$;
(array::map([1, 2, 3], f), g(2))
"#;
    let ((_, cold), (_, warm)) = cold_and_warm(BODY_ABSTRACT_REP).await?;
    let slots = Value::Array(netidx_value::ValArray::from_iter(
        [false, true, false].map(Value::Bool),
    ));
    let expect =
        Value::Array(netidx_value::ValArray::from_iter([slots, Value::Bool(true)]));
    assert_eq!(cold.last(), Some(&expect), "{cold:?}");
    assert_eq!(warm, cold);
    Ok(())
}

#[tokio::test]
async fn a_restored_closure_outlives_its_slot() -> Result<()> {
    let ((_, cold), (_, warm)) =
        cold_and_warm(super::functions::CLOSURE_OUTLIVES_SLOT).await?;
    assert_eq!(cold.last(), Some(&Value::I64(80)));
    assert_eq!(warm, cold);
    Ok(())
}

/// A fixture's runtime restores its package root from the process's image
/// of it in every mode, `Unpruned` included, unless `GRAPHIX_TEST_ROOT`
/// has it compile.
async fn fixtures_restore_their_root(mode: Mode) -> Result<()> {
    let restores = Root::Restored.chosen() == Root::Restored;
    for mode in [mode, Mode::Unpruned] {
        let (ctx, _rx) = fixture_runtime([], TEST_REGISTER, mode, |_| {}).await?;
        assert_eq!(ctx.rt.env_stats().await?.restored, restores, "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

modes!(fixtures_restore_their_root);

/// Each package root restores an image of its own: a runtime of core
/// alone restored no other package.
#[tokio::test(flavor = "current_thread")]
async fn each_package_root_restores_its_own_image() -> Result<()> {
    let core: &[PackageRef] = &[&graphix_package_core::P];
    let (tx, _rx) = mpsc::channel(10);
    let all = init(tx.clone()).await?;
    let only_core = testing::init(tx, core).await?;
    let restores = Root::Restored.chosen() == Root::Restored;
    assert_eq!(all.rt.env_stats().await?.restored, restores);
    assert_eq!(only_core.rt.env_stats().await?.restored, restores);
    let len = literal!("array::len([1, 2])");
    let compiled = all.rt.compile(len.clone()).await?;
    let refused = only_core.rt.compile(len).await.err().map(|e| format!("{e:#}"));
    drop(compiled);
    all.shutdown().await;
    only_core.shutdown().await;
    let undefined = |e: &str| e.contains("array::len not defined");
    assert!(refused.as_deref().is_some_and(undefined), "{refused:?}");
    Ok(())
}

/// Restored definitions keep their body, spec, enclosing context and
/// `BodyShare` unloaded until first use, and calling one dynamically
/// after restore (plus re-imaging across rounds) matches cold output
/// and seeds `BodyShared::specs` once for subsequent instances.
#[tokio::test]
async fn restored_lazy_defs_instantiate_and_print_on_demand() -> Result<()> {
    const PROG: &str = r#"
let h = |a: i64, b: i64| a + b;
let unused0 = |x: i64| { let a = x * 2; let b = a + 3; let c = b * 5; h(x, c) };
let unused1 = |x: i64| {
    let inner = |y: i64| y + x;
    inner(x * 7)
};
let used = |x: i64| {
    let a = x + 10;
    let b = a * 2;
    h(x, b)
};
let mut k = 0;
k <- select k { 0 => 1, 1 => 2, _ => never() };
select k {
    0 => 0,
    1 => array::fold([1, 2, 3], 0, |acc, v| acc + used(v)),
    _ => unused0(k) + unused1(k)
}
"#;
    let ((_, cold), (_, warm)) = cold_and_warm(PROG).await?;
    assert_eq!(cold, warm);
    assert_eq!(warm, vec![Value::I64(0), Value::I64(78), Value::I64(53)]);
    Ok(())
}

/// A nested definition whose table is imaged carries its enclosing
/// instantiations inside scheme cell bounds across multiple nesting levels,
/// so warm restoration matches cold execution on recursive calls, raised
/// defaults, and nested `fresh` blocks.
#[tokio::test]
async fn restored_nested_instances_specialize_enclosing_bounds() -> Result<()> {
    let cases = [
        (
            r#"{
                let rec f = |n, acc| select n {
                    0 => acc,
                    _ => {
                        let a = |i: i64| {
                            let b = |j: i64| ({ let d = |#k = f, x: i64| k; d(0) })(n - 1, acc);
                            b(0)
                        };
                        a(0)
                    }
                };
                [0, f(3, "hi"), 0]
            }"#,
            r#"[i64:0, "hi", i64:0]"#,
        ),
        (
            r#"{
                let mk = |k: Result<i64, 'e>| {
                    let g = |#d = k?, x: i64| d - x;
                    (|a: i64| (|b: i64| g(1))(0))(0)
                };
                let mut r: [null, string] = null;
                {
                    catch(e) r <- e ~ "caught";
                    ((|a: i64| (|b: i64| mk)(0))(0))(error(0))
                };
                r$
            }"#,
            r#""caught""#,
        ),
        (
            r#"{
                let mut x = 0;
                x <- select x { 0 => 1, _ => never() };
                let mut out = 0;
                let v = fresh let p = x {
                    out <- p;
                    let r = fresh x {
                        let a = |i: i64| {
                            let b = |j: i64| count(x) + { let d = |#k = p, z: i64| k; d(0) };
                            b(0)
                        };
                        a((|q: i64| -1)(0))
                    };
                    r
                };
                (out, (|z: i64| v)(0))
            }"#,
            "[i64:1, i64:2]",
        ),
        (
            r#"{
                let outer = |#d = {
                    let f = |x: i64| {
                        let t = ("foo", 42.0, 23.5);
                        let a = |p: i64| {
                            let b = |q: i64| {
                                let g = |#d = select t {
                                    ("foo", x, y) => { let h = |z: i64| x + y; h(0) },
                                    _ => never()
                                }, z: i64| z;
                                g(0)
                            };
                            (|u: i64| (|v: i64| b)(0))(0)(0)
                        };
                        ({ let k = |#d = a, z: i64| d; k(0) })(0)
                    };
                    f(0)
                }, x: i64| d;
                outer(0)
            }"#,
            "i64:0",
        ),
        (
            r#"{
                let f = (|a: i64| (|b: i64| |x: i64| {
                    type U = [Array<f64>, (i64, i64)];
                    let v: U = (1, 2);
                    let p: Result<U, pack::ReadError> = pack::read(pack::write_bytes(v)$);
                    let a: U = [1.5];
                    let pa: Result<U, pack::ReadError> = {
                        let g = |#d = (|z: i64| pack::read((|w: i64| pack::write_bytes)(0)(a)$))(0), z: i64| d;
                        g(0)
                    };
                    { let g = |#d = (p$ == v, pa$ == a), z: i64| z; g(0) }
                })(0))(0);
                f(0)
            }"#,
            "i64:0",
        ),
        (
            r#"{
                let f = { 1; all };
                let g = { 1; min };
                let h = { 1; array::concat };
                (f(0), g(1), h([2]))
            }"#,
            "[i64:0, i64:1, [i64:2]]",
        ),
    ];
    for (prog, expected) in cases {
        let ((_, cold), (_, warm)) = cold_and_warm(prog).await?;
        assert_eq!(cold, warm, "{prog}");
        let last = cold.last().expect("program produced a value");
        assert_eq!(format!("{last}"), expected, "{prog}");
    }
    Ok(())
}

/// Restored definitions keep each binding `Name`'s written position so dynamic
/// load diagnostics name the exact same source column warm and cold.
#[tokio::test]
async fn program_image_preserves_bind_name_position() -> Result<()> {
    let prog = r#"{
        let mk = |k: i64| |#d = {
            let mut y = never();
            let r = &mut y;
            let status = mod d dynamic {
                sig { use super::y; use super::r; val h: fn(x: i64) -> i64; val g: fn(u: i64) -> i64 };
                source "let h = |x| { *super::r <- x; x }; let g = |u: i64| -> i64 u + super::y"
            };
            select status { error as e => "[e]", null as _ => "[d::g(d::h(k))]" }
        }, x: i64| "[d]:[x]";
        mk(5)(7)
    }"#;
    let ((_, cold), (_, warm)) = cold_and_warm(prog).await?;
    assert_eq!(cold, warm);
    let last = format!("{}", cold.last().expect("program produced error string"));
    assert!(last.contains("type of `y`"), "{last}");
    assert!(last.contains("column 21"), "expected `y` column 21, got: {last}");
    Ok(())
}

/// Parse `(body_at, heap_at, table_at, counts_at)` from a valid registration
/// image header so mutations can target every section deterministically.
fn registration_sections(image: &[u8]) -> (usize, usize, usize, usize) {
    use bytes::Buf;
    let mut b = &image[9..];
    let _isa = String::decode(&mut b).expect("isa");
    let _fp = u64::decode(&mut b).expect("fingerprint");
    let heap_at = b.get_u64() as usize;
    let table_at = b.get_u64() as usize;
    let counts_at = b.get_u64() as usize;
    let body_at = image.len() - b.remaining();
    (body_at, heap_at, table_at, counts_at)
}

/// Corrupt mutations of real registration and fused program images —
/// truncations, unsealed and re-sealed byte flips across every section,
/// header/offset corruptions, huge varint splices, and bad `IdCounts` —
/// must never panic, OOM, poison global ID counters, or leave dirty state
/// behind on rollback.
#[tokio::test]
async fn corrupt_registration_and_fused_program_images_never_panic_oom_or_poison_ids()
-> Result<()> {
    use graphix_compiler::{
        BindId, LambdaId, LambdaInstanceId,
        expr::ExprId,
        image::{NOT_QUIESCENT, seal},
        rt::GXRt,
    };
    use netidx_core::pack::{PackError, encode_varint};

    const MINT_BASE: u64 = 1 << 62;

    // 1. Capture a real registration image (stdlib packages only).
    let (tx, _rx) = mpsc::channel(10);
    let (image_tx, image_rx) = oneshot::channel();
    let cold_reg = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(image_tx)),
    )
    .await?;
    let reg_image = image_rx.await??;
    cold_reg.shutdown().await;

    // 2. Capture a real fused program image covering fused kernels,
    // collections, callbacks, select/or patterns, seq+catch, and a module
    // with an interface pair.
    const PROG: &str = r#"
mod m;
let base = 7;
let rec fib = |n: i64| -> i64 select n {
    0 | 1 => n,
    k => fib(k - 1) + fib(k - 2)
};
let xs = [1, 2, 3, 4];
let ys = array::map(xs, |x| x + base);
let total = array::fold(ys, 0, |a, b| a + b);
let evens = filter(array::iter(xs), |x| x % 2 == 0);
let grouped = array::group(evens, |n, _| n == 2);
let mut caught_v = 0;
let caught = { catch(e) caught_v <- e ~ 0 - 1; m::bump(error(`Bad)?) };
let stepped = seq total {
    let a = total + m::bump(1);
    a * 2
};
(#[native] fib(5), total, grouped, caught_v, stepped)
"#;
    let files = vec![VfsResolver::new(ahash::AHashMap::from_iter([
        (
            netidx_core::path::Path::from("/m.gxi"),
            VfsEntry::from(literal!("val bump: fn(x: i64) -> i64")),
        ),
        (
            netidx_core::path::Path::from("/m.gx"),
            VfsEntry::from(literal!("let bump = |x: i64| x + 1")),
        ),
    ]))];
    let (cold_prog, _rx, prog_image) =
        start_cold(PROG, BitFlags::empty(), files, |_| {}).await?;
    assert!(cold_prog.rt.fusion_stats().await?.fused > 0);
    cold_prog.shutdown().await;

    let fresh_state = || -> Result<graphix_compiler::ExecState> {
        let mut st = GXRt::new_state()?;
        let _ =
            graphix_package::register_packages(&mut st, TEST_REGISTER.iter().copied())?;
        Ok(st)
    };
    let mut state = fresh_state()?;

    let ids_before = (
        BindId::new().inner(),
        LambdaId::new().inner(),
        LambdaInstanceId::new().inner(),
        ExprId::new().inner(),
    );

    let try_must_err =
        |state: &mut graphix_compiler::ExecState, bytes: Vec<u8>, label: &str| {
            let err = state
                .view()
                .read_registration(Bytes::from(bytes))
                .err()
                .unwrap_or_else(|| panic!("{label}: expected Err, got Ok"));
            assert!(
                !matches!(err, PackError::Application(NOT_QUIESCENT)),
                "{label}: previous failed read left session non-quiescent"
            );
        };

    let huge_varint: [u8; 9] = [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x7f];
    let mut benign_ok = 0usize;
    let mut total_err = 0usize;

    for (name, base) in [("registration", &reg_image), ("fused_program", &prog_image)] {
        let (body_at, heap_at, table_at, counts_at) = registration_sections(base);
        let offsets_at = body_at - 24;

        // A. Truncations (unsealed and re-sealed).
        let trunc_points = [
            0,
            1,
            4,
            5,
            8,
            9,
            offsets_at,
            body_at.saturating_sub(1),
            body_at,
            body_at + (heap_at - body_at) / 2,
            heap_at,
            table_at,
            counts_at,
            base.len() - 1,
        ];
        for len in trunc_points {
            if len >= base.len() {
                continue;
            }
            let raw = base[..len].to_vec();
            try_must_err(
                &mut state,
                raw.clone(),
                &format!("{name}: unsealed trunc {len}"),
            );
            total_err += 1;
            if len >= 9 {
                let mut sealed_raw = raw;
                seal(&mut sealed_raw, 5);
                try_must_err(
                    &mut state,
                    sealed_raw,
                    &format!("{name}: sealed trunc {len}"),
                );
                total_err += 1;
            }
        }

        // B. Bad magic, bad format version, and unsealed single-byte flips.
        for (pos, tag) in [
            (0, "magic"),
            (4, "format"),
            (5, "seal"),
            (body_at, "unsealed_body"),
            (table_at, "unsealed_table"),
            (counts_at, "unsealed_counts"),
        ] {
            let mut raw = base.to_vec();
            raw[pos] ^= 0x55;
            try_must_err(&mut state, raw, &format!("{name}: {tag} flip"));
            total_err += 1;
        }

        // C. Re-sealed header offset corruptions (`heap_at`, `table_at`, `counts_at`).
        for (slot, bad_val) in [
            (0usize, 0u64),
            (0, (body_at - 1) as u64),
            (0, (table_at + 1) as u64),
            (0, u64::MAX),
            (8, 0),
            (8, (counts_at + 1) as u64),
            (8, u64::MAX),
            (16, 0),
            (16, (base.len() + 1) as u64),
            (16, u64::MAX),
        ] {
            let mut raw = base.to_vec();
            raw[offsets_at + slot..offsets_at + slot + 8]
                .copy_from_slice(&bad_val.to_be_bytes());
            seal(&mut raw, 5);
            try_must_err(
                &mut state,
                raw,
                &format!("{name}: bad header offset +{slot}={bad_val}"),
            );
            total_err += 1;
        }

        // D. Re-sealed corrupt `IdCounts` (crafted massive spans near MINT_BASE / u64::MAX).
        {
            let mut raw = base[..counts_at].to_vec();
            let mut tail = ImageBuf::default();
            for _ in 0..5 {
                encode_varint(0, &mut tail);
                encode_varint(1 << 40, &mut tail);
                encode_varint(MINT_BASE, &mut tail);
                encode_varint(MINT_BASE + (1 << 40), &mut tail);
            }
            raw.extend_from_slice(&tail.freeze());
            seal(&mut raw, 5);
            try_must_err(&mut state, raw, &format!("{name}: absurd IdCounts"));
            total_err += 1;
        }

        // E. Re-sealed huge varint splices at structural section boundaries and
        // deterministic offsets across body/heap/trailer/counts.
        let mut splice_positions = vec![body_at, table_at, counts_at];
        if heap_at < table_at {
            splice_positions.push(heap_at);
        }
        let body_span = heap_at - body_at;
        for k in 1..=12 {
            splice_positions.push(body_at + (body_span * k) / 13);
        }
        for pos in splice_positions {
            if pos + huge_varint.len() <= base.len() {
                let mut raw = base.to_vec();
                raw[pos..pos + huge_varint.len()].copy_from_slice(&huge_varint);
                seal(&mut raw, 5);
                let res = state.view().read_registration(Bytes::from(raw));
                match res {
                    Err(e) => {
                        assert!(
                            !matches!(e, PackError::Application(NOT_QUIESCENT)),
                            "{name}: huge varint @{pos} saw non-quiescent state"
                        );
                        total_err += 1;
                    }
                    Ok(reg) => {
                        // A splice inside opaque string/doc bytes can remain valid;
                        // exercise node teardown (`Drop`) cleanly and reset state.
                        for (_, mut n) in reg.nodes {
                            n.delete(&mut state.view());
                        }
                        state = fresh_state()?;
                        benign_ok += 1;
                    }
                }
            }
        }

        // F. Re-sealed deterministic single-byte flips sampled across every section
        // (header, env, defs/tables, nodes, heap, instance table, offsets, id counts).
        let samples = if name == "fused_program" { 160 } else { 80 };
        let start = 9usize;
        let span = base.len() - start;
        for i in 0..samples {
            let pos = start + (i * span) / samples;
            for mask in [0xffu8, 0x01u8] {
                let mut raw = base.to_vec();
                raw[pos] ^= mask;
                seal(&mut raw, 5);
                let res = state.view().read_registration(Bytes::from(raw));
                match res {
                    Err(e) => {
                        assert!(
                            !matches!(e, PackError::Application(NOT_QUIESCENT)),
                            "{name}: flip @{pos}^{mask:#x} saw non-quiescent state"
                        );
                        total_err += 1;
                    }
                    Ok(reg) => {
                        for (_, mut n) in reg.nodes {
                            n.delete(&mut state.view());
                        }
                        state = fresh_state()?;
                        benign_ok += 1;
                    }
                }
            }
        }
    }

    assert!(
        total_err >= 350,
        "expected heavy error coverage, got {total_err} errs ({benign_ok} benign)"
    );

    // Global ID counters across domains must never have been poisoned by any
    // corrupt image mutation (even under parallel test execution, genuine
    // allocations stay orders of magnitude below the 1 << 40 splice).
    let ids_after = (
        BindId::new().inner(),
        LambdaId::new().inner(),
        LambdaInstanceId::new().inner(),
        ExprId::new().inner(),
    );
    assert!(
        ids_after.0 - ids_before.0 < (1 << 28),
        "BindId counter jumped: {ids_before:?} -> {ids_after:?}"
    );
    assert!(
        ids_after.1 - ids_before.1 < (1 << 28),
        "LambdaId counter jumped: {ids_before:?} -> {ids_after:?}"
    );
    assert!(
        ids_after.2 - ids_before.2 < (1 << 28),
        "LambdaInstanceId counter jumped: {ids_before:?} -> {ids_after:?}"
    );
    assert!(
        ids_after.3 - ids_before.3 < (1 << 28),
        "ExprId counter jumped: {ids_before:?} -> {ids_after:?}"
    );

    // The exact ExecState that absorbed all failed corrupt reads must still
    // restore the uncorrupted fused program image cleanly (which also proves
    // reserved ID headroom below MINT_BASE was never poisoned).
    let restored = state.view().read_registration(prog_image)?;
    assert!(restored.program.is_some());
    for (_, mut n) in restored.nodes {
        n.delete(&mut state.view());
    }
    Ok(())
}

#[tokio::test]
async fn warm_image_static_module_delete_preserves_scope_names() -> Result<()> {
    let mk_vfs = || -> Vec<std::sync::Arc<dyn ModuleResolver>> {
        vec![VfsResolver::new(ahash::AHashMap::from_iter([
            (
                netidx_core::path::Path::from("/m.gxi"),
                VfsEntry::from(literal!("val f: fn(x: Array<'a>) -> i64;")),
            ),
            (
                netidx_core::path::Path::from("/m.gx"),
                VfsEntry::from(literal!("use array::len;\nlet f = |x| len(x);")),
            ),
        ]))]
    };
    let program = r#"
        let mut xs = [1, 2];
        let mut trigger = 0;
        let out = array::map(xs, |e| {
            mod m;
            let mut f: [fn(x: Array<i64>) -> i64, null] = null;
            f <- e ~ m::f;
            select trigger {
                t@ 2 => (t ~ f)$([1, 2, e]),
                _ => 0
            }
        });
        let mut step = 0;
        step <- select step { 0 => 1, 1 => 2, _ => never() };
        xs <- select step { 1 => [1], _ => never() };
        trigger <- select step { 2 => 2, _ => never() };
        select (step, out) { (2, [3]) => 3, _ => never() }
    "#;
    let (cold, mut cold_rx, image) =
        start_cold(program, BitFlags::empty(), mk_vfs(), |_| {}).await?;
    let cold_vals = first_values(&cold.rt, &mut cold_rx).await?;
    assert_eq!(cold_vals, vec![Value::I64(3)]);
    cold.shutdown().await;

    let (warm, mut warm_rx) =
        start_warm(image, BitFlags::empty(), mk_vfs(), None, |_| {}).await?;
    let _program = warm.rt.program().await?.expect("program restored");
    let warm_vals = first_values(&warm.rt, &mut warm_rx).await?;
    assert_eq!(warm_vals, vec![Value::I64(3)]);
    warm.shutdown().await;
    Ok(())
}

/// A function bound after the restore compiles its body over the restored
/// import table, whose `use` statements stand installed.
#[tokio::test]
async fn a_restored_bodys_uses_stay_installed() -> Result<()> {
    let files = || -> Vec<std::sync::Arc<dyn ModuleResolver>> {
        let file = |path: &'static str, text: ArcStr| {
            (netidx_core::path::Path::from(path), VfsEntry::from(text))
        };
        vec![VfsResolver::new(ahash::AHashMap::from_iter([
            file("/sub.gx", literal!("let q = 1")),
            file("/m.gx", literal!("mod sub; let w = 1")),
            file("/m/sub.gx", literal!("let v = 5")),
        ]))]
    };
    let program = r#"
        mod sub;
        mod m;
        let v = "outer";
        let mut h = |p: i64| -> string "first";
        h <- |p: i64| -> string { use {sub::*, m::*}; v };
        h(1)
    "#;
    let flags: BitFlags<CFlag> = CFlag::FusionDisabled.into();
    let expected = [Value::from("first"), Value::from("outer")];
    let (cold, mut cold_rx, image) = start_cold(program, flags, files(), |_| {}).await?;
    assert_eq!(first_values(&cold.rt, &mut cold_rx).await?, expected);
    cold.shutdown().await;
    let (warm, mut warm_rx) = start_warm(image, flags, files(), None, |_| {}).await?;
    // the root's owner; dropping it deletes the program
    let _program = warm.rt.program().await?.expect("the program restored");
    assert_eq!(first_values(&warm.rt, &mut warm_rx).await?, expected);
    warm.shutdown().await;
    Ok(())
}

/// A node or `Apply` without an image codec (`ApplyView::Opaque`) refuses the
/// image write with `NOT_IMAGED`: nothing is saved and the runtime runs cold.
#[tokio::test]
async fn unimaged_opaque_apply_refuses_save_with_not_imaged() -> Result<()> {
    use graphix_compiler::{
        Apply, BuiltIn, CompileCtx, Effect, ExecCtx, Node, Scope, TagValue, TypArc,
        image::NOT_IMAGED, rt::GXRt, typ::FnType,
    };
    use netidx_core::pack::PackError;

    #[derive(Debug)]
    struct OpaqueUnimaged {
        typ: TypArc<FnType>,
        resident: TagValue,
    }

    impl Apply for OpaqueUnimaged {
        fn update(&mut self, ctx: &mut ExecCtx<'_>, args: &mut [Node]) -> &TagValue {
            let tv = args[0].update(ctx).clone();
            let tag = tv.tag();
            if tag.is_bottom() {
                self.resident.set_bottom_as(tag)
            } else {
                let n = match tv.value() {
                    Value::I64(n) => n + 1,
                    _ => 0,
                };
                self.resident.set(TagValue::tagged(Value::I64(n), tag))
            }
        }

        fn typ(&self) -> TypArc<FnType> {
            self.typ.clone()
        }

        fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {}

        fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

        fn image_encode(
            &self,
            _buf: &mut ImageBuf,
        ) -> std::result::Result<(), PackError> {
            Err(PackError::Application(NOT_IMAGED))
        }
    }

    impl BuiltIn for OpaqueUnimaged {
        const NAME: &str = "test_opaque_unimaged";
        const EFFECT: Effect = Effect::Sync;

        fn init(
            _ctx: &mut CompileCtx,
            typ: &FnType,
            _resolved: Option<&FnType>,
            _scope: &Scope,
            _from: &[Node],
            _top_id: graphix_compiler::expr::ExprId,
        ) -> Result<Box<dyn Apply>> {
            Ok(Box::new(Self {
                typ: TypArc::new(typ.clone()),
                resident: TagValue::default(),
            }))
        }

        fn image_decode(
            _ctx: &mut ExecCtx<'_>,
            _args: &[Node],
            _buf: &mut &[u8],
        ) -> std::result::Result<Box<dyn Apply>, PackError> {
            Err(PackError::Application(NOT_IMAGED))
        }
    }

    const PROG: &str = "{ let f = |x: i64| -> i64 'test_opaque_unimaged; f(41) }";

    // Direct write_registration fails with PackError::Application(NOT_IMAGED).
    let mut state = GXRt::new_state()?;
    state.register_builtin::<OpaqueUnimaged>()?;
    let mut flags: BitFlags<CFlag> = CFlag::BindBuiltins.into();
    flags.insert(CFlag::FusionDisabled);
    let expr = graphix_compiler::expr::parser::parse_one(PROG)?;
    let scope = Scope::root();
    let compiled = graphix_compiler::compile(&mut state.view(), flags, &scope, expr)?;
    let root_id = compiled.spec().id;
    let err = state
        .write_registration(&[(root_id, &compiled)], &scope, None)
        .expect_err("Opaque Apply must refuse image save");
    assert!(
        matches!(err, PackError::Application(NOT_IMAGED)),
        "expected PackError::Application(NOT_IMAGED), got {err:?}"
    );

    // Through a full runtime, saving the program image fails (no partial image
    // is emitted) while the program still executes cold to its expected value.
    let (tx, mut rx) = mpsc::channel(10);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cfg = config(tx, TEST_REGISTER, vec![], |st| {
        st.register_builtin::<OpaqueUnimaged>().expect("register builtin");
    })?
    .flags(flags)
    .registration(RegistrationImage::save(reg_tx))
    .program(Load::Text(PROG.into()))
    .program_image(prog_tx);
    let ctx = TestCtx::start(cfg).await?;
    let save_err = match prog_rx.await? {
        Err(e) => e,
        Ok(_) => anyhow::bail!("program_image save must fail for ApplyView::Opaque"),
    };
    assert!(
        format!("{save_err:?}").contains(&format!("Application({NOT_IMAGED})")),
        "expected NOT_IMAGED in save error, got {save_err:?}"
    );
    let values = first_values(&ctx.rt, &mut rx).await?;
    assert_eq!(values, vec![Value::I64(42)]);
    ctx.shutdown().await;
    Ok(())
}

/// Three-way `Cmp` (`Ord::cmp`) round-trips through a program image in both
/// fused and walked modes.
#[tokio::test]
async fn ord_cmp_node_image_roundtrip() -> Result<()> {
    let program = literal!(
        r#"{
            type K = Abstract<i64>;
            impl Ord for K {
                let cmp = |a, b| Ord::cmp(b.0, a.0)
            };
            (Ord::cmp(K(1), K(2)), Ord::cmp(1, 2), Ord::cmp(2, 2))
        }"#
    );
    for flags in [BitFlags::empty(), CFlag::FusionDisabled.into()] {
        let (cold, mut cold_rx, image) =
            start_cold(&program, flags, vec![], |_| {}).await?;
        let cold_vals = first_values(&cold.rt, &mut cold_rx).await?;
        cold.shutdown().await;
        let (warm, mut warm_rx) = start_warm(image, flags, vec![], None, |_| {}).await?;
        assert!(warm.rt.env_stats().await?.restored);
        let _program = warm.rt.program().await?.expect("program restored");
        let warm_vals = first_values(&warm.rt, &mut warm_rx).await?;
        assert_eq!(cold_vals, warm_vals);
        warm.shutdown().await;
    }
    Ok(())
}

/// The instances a cold compile of `program` builds, and the values it gives.
async fn built(program: &str) -> Result<(usize, Vec<Value>)> {
    let Session { values, image, .. } = session(program, None, ParMode::Off).await?;
    Ok((instance_count(&image.expect("the cold run wrote its image")), values))
}

/// A recursion that hands each level a new function is built down to the
/// re-entry cap, and each call that leads back into it counts, whether it is
/// handed the recursion, under any name, or captures it: arms added do not
/// multiply the build.
#[tokio::test]
async fn a_recursion_with_a_helper_per_arm_builds_few_instances() -> Result<()> {
    let k = "fn(x: i64) -> i64";
    for (n, instances) in [(2, 94), (3, 86), (4, 162), (6, 422), (8, 98), (10, 142)] {
        let each = |f: &dyn Fn(usize) -> String, sep: &str| {
            (0..n).map(f).collect::<Vec<_>>().join(sep)
        };
        let typ = each(&|i| format!("`Op{i}(E)"), ", ");
        let handed = |by: &str| {
            format!(
                "{{ type E = [`Lit(i64), {typ}]; {};
                 let rec eval = |e: E, k: {k}| -> i64 select e {{ `Lit(x) => k(x), {} }};
                 eval(`Op0(`Op1(`Lit(1))), |x| x) }}",
                each(
                    &|i| format!(
                        "let op{i} = |ev: fn(e: E, k: {k}) -> i64, a: E, k: {k}| -> i64
                             {by}"
                    ),
                    "; "
                ),
                each(&|i| format!("`Op{i}(a) => op{i}(eval, a, k)"), ", "),
            )
        };
        let captured = format!(
            "{{ type E = [`Lit(i64), {typ}];
             let rec eval = |e: E, k: {k}| -> i64 {{ {};
                 select e {{ `Lit(x) => k(x), {} }} }};
             eval(`Op0(`Op1(`Lit(1))), |x| x) }}",
            each(&|i| format!("let op{i} = |a: E| -> i64 eval(a, |x| k(x + 1))"), "; "),
            each(&|i| format!("`Op{i}(a) => op{i}(a)"), ", "),
        );
        let named = handed("{ let f = ev; let g = |x: i64| k(x + 1); f(a, g) }");
        for program in [handed("ev(a, |x| k(x + 1))"), named, captured] {
            let want = (instances, vec![Value::I64(3)]);
            assert_eq!(built(&program).await?, want, "{n} helpers: {program}");
        }
    }
    Ok(())
}

/// So do two collection calls a level, and two calls a level of the function
/// the level before made.
#[tokio::test]
async fn a_recursion_that_branches_builds_few_instances() -> Result<()> {
    let collections = "{
        let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
            0 => e(0),
            _ => list::fold(list::map([<n - 1>], |x| f(x, |x| e(x) + 1)), 0, |a, b| a + b)
                + map::fold({\"a\" => n - 1}, 0, |acc, kv| acc + f(kv, |x| e(x)))
        };
        f(2, |x| x)
    }";
    assert_eq!(built(collections).await?, (199, vec![Value::I64(4)]));
    let closures = "{
        let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
            0 => e(0),
            _ => f(n - 1, |x| e(x) + e(1))
        };
        f(3, |x| x)
    }";
    assert_eq!(built(closures).await?, (238, vec![Value::I64(7)]));
    Ok(())
}

#[tokio::test]
async fn branching_hof_nest_caps_static_instances() -> Result<()> {
    let nest_sum =
        (0..20).rev().fold(String::from("x19"), |s, i| format!("h(|x{i}| {s})"));
    let untaken = format!(
        "{{ let h = |cb: fn(x: i64) -> i64| -> i64 cb(0) + cb(1); \
         select false {{ true => {nest_sum}, false => 42 }} }}"
    );
    let (n, vals) = built(&untaken).await?;
    assert_eq!(vals, vec![Value::I64(42)]);
    assert!(n < 2000, "D=20 branching HOF built {n} static instances");

    let nest_sel =
        (0..20).rev().fold(String::from("x19 + 1"), |s, i| format!("h(0, |x{i}| {s})"));
    let taken = format!(
        "{{ let h = |n: i64, cb: fn(x: i64) -> i64| -> i64 \
         select n {{ 0 => cb(0), _ => cb(1) }}; {nest_sel} }}"
    );
    let (n, vals) = built(&taken).await?;
    assert_eq!(vals, vec![Value::I64(1)]);
    assert!(n < 2000, "D=20 select-branching HOF built {n} static instances");

    // A D=20 branching collection HOF with fusion enabled must stay bounded
    // across `materialize_deferred_collections`.
    let nest_col =
        (0..20).rev().fold(String::from("x19"), |s, i| format!("sum(xs, |x{i}| {s})"));
    let col_prog = format!(
        "{{ let sum = |xs: Array<i64>, g: fn(x: i64) -> i64| -> i64 \
         array::fold(xs, 0, |a, x| a + g(x)) + array::fold(xs, 0, |a, x| a + g(x)); \
         let xs = [1]; select false {{ true => {nest_col}, false => 7 }} }}"
    );
    let (cold, mut cold_rx, image) =
        start_cold(&col_prog, BitFlags::empty(), vec![], |_| {}).await?;
    let n = instance_count(&image);
    let vals = first_values(&cold.rt, &mut cold_rx).await?;
    cold.shutdown().await;
    assert_eq!(vals, vec![Value::I64(7)]);
    assert!(n < 4000, "D=20 branching collection HOF built {n} instances with fusion on");

    // A D=20 direct branching `array::fold` chain (no wrapper function) must
    // stay bounded across `materialize_deferred_collections` via `in_deferred`.
    let mut direct_col = String::from("{ let xs = [1]; let k19 = |x: i64| -> i64 x; ");
    for i in (0..19).rev() {
        direct_col.push_str(&format!(
            "let k{i} = |x: i64| -> i64 \
             array::fold(xs, 0, |a, _| a + k{}(x)) + \
             array::fold(xs, 0, |a, _| a + k{}(x + 1)); ",
            i + 1,
            i + 1
        ));
    }
    direct_col.push_str("select false { true => k0(0), false => 7 } }");
    let (cold, mut cold_rx, image) =
        start_cold(&direct_col, BitFlags::empty(), vec![], |_| {}).await?;
    let n = instance_count(&image);
    let vals = first_values(&cold.rt, &mut cold_rx).await?;
    cold.shutdown().await;
    assert_eq!(vals, vec![Value::I64(7)]);
    assert!(
        n < 10_000,
        "D=20 direct branching array::fold built {n} instances with fusion on"
    );
    Ok(())
}

#[tokio::test]
async fn stmt_instance_cap_bounds_distinct_helper_and_chain_nests() -> Result<()> {
    // 1. Two local helpers per level calling a shared local `a` (D=14).
    let two_helpers = {
        let mut e = String::from("1");
        for i in (0..14).rev() {
            e = format!(
                "h(|x{i}: i64| {{ let a = |u: i64| -> i64 {e}; \
                 let p = |u: i64| -> i64 a(u); let q = |u: i64| -> i64 a(u + 1); \
                 p(x{i}) + q(x{i}) }})"
            );
        }
        format!(
            "{{ let h = |cb: fn(x: i64) -> i64| -> i64 cb(0); \
             select false {{ true => {e}, false => 17 }} }}"
        )
    };
    let (n, vals) = built(&two_helpers).await?;
    assert_eq!(vals, vec![Value::I64(17)]);
    assert!(n <= 8500, "D=14 two-helper branching nest built {n} static instances");

    // 2. Same shape under `array::flat_map` callbacks (D=12).
    let flat_map = {
        let mut e = String::from("[1]");
        for i in (0..12).rev() {
            e = format!(
                "array::flat_map([x{i}], |x{}: i64| {{ \
                 let a = |u: i64| -> Array<i64> {e}; \
                 let p = |u: i64| -> Array<i64> a(u); \
                 let q = |u: i64| -> Array<i64> a(u + 1); \
                 array::concat(p(x{}), q(x{})) }})",
                i + 1,
                i + 1,
                i + 1
            );
        }
        format!("{{ let x0 = 0; select false {{ true => {e}, false => [9] }} }}")
    };
    let (n, vals) = built(&flat_map).await?;
    assert_eq!(vals, vec![Value::from([9i64])]);
    assert!(n <= 8500, "D=12 flat_map branching nest built {n} static instances");

    // 3. Chain of 16 distinct functions (`2^16` call tree), single expr &
    //    parallel-statement block; instance count is bounded and deterministic
    //    across serial vs parallel elaboration.
    let mut chain_expr = String::from("{ let f0 = |x: i64| -> i64 x + 1; ");
    let mut chain_blk = String::from("{ let f0 = |x: i64| -> i64 x + 1; ");
    for i in 1..=16 {
        chain_expr.push_str(&format!(
            "let f{i} = |x: i64| -> i64 f{}(x) + f{}(x); ",
            i - 1,
            i - 1
        ));
        chain_blk.push_str(&format!(
            "let f{i} = |x: i64| -> i64 {{ let a = f{}(x); let b = f{}(x); a + b }}; ",
            i - 1,
            i - 1
        ));
    }
    chain_expr.push_str("f16(0) }");
    chain_blk.push_str("f16(0) }");
    for (label, prog) in [("expr-chain", &chain_expr), ("block-chain", &chain_blk)] {
        let serial = session(prog, None, ParMode::Off).await?;
        let par = session(prog, None, ParMode::Force).await?;
        let ns = instance_count(&serial.image.expect("serial image"));
        let np = instance_count(&par.image.expect("parallel image"));
        assert_eq!(serial.values, vec![Value::I64(65536)], "{label} serial value");
        assert_eq!(par.values, vec![Value::I64(65536)], "{label} parallel value");
        assert!(ns <= 8500, "{label} built {ns} static instances");
        assert_eq!(ns, np, "{label} cap was not deterministic: serial={ns}, par={np}");
    }

    // 4. Nested blocks inside instantiations draw sequentially from the full
    //    8,192 budget without splitting per wave: a 1,030-instance tree stays
    //    uncapped and deterministic across serial vs parallel elaboration.
    let nested_tree = r#"{
        let t0 = |x: i64| -> i64 x + 1;
        let t1 = |x: i64| -> i64 t0(x) + t0(x + 1);
        let t2 = |x: i64| -> i64 t1(x) + t1(x + 1);
        let t3 = |x: i64| -> i64 t2(x) + t2(x + 1);
        let t4 = |x: i64| -> i64 t3(x) + t3(x + 1);
        let t5 = |x: i64| -> i64 t4(x) + t4(x + 1);
        let t6 = |x: i64| -> i64 t5(x) + t5(x + 1);
        let t7 = |x: i64| -> i64 t6(x) + t6(x + 1);
        let t8 = |x: i64| -> i64 t7(x) + t7(x + 1);
        let t9 = |x: i64| -> i64 t8(x) + t8(x + 1);
        let scene = |x: i64| -> i64 { let a = t9(x) + t0(x); let b = t0(x); a + b };
        let frame = |x: i64| -> i64 { let a = scene(x); let b = t0(x); a + b };
        let view = |x: i64| -> i64 { let a = frame(x); let b = t0(x); a + b };
        let k = 1;
        view(k)
    }"#;
    let serial = session(nested_tree, None, ParMode::Off).await?;
    let par = session(nested_tree, None, ParMode::Force).await?;
    let ns = instance_count(&serial.image.expect("serial image"));
    let np = instance_count(&par.image.expect("parallel image"));
    assert_eq!(serial.values, vec![Value::I64(3336)]);
    assert_eq!(par.values, vec![Value::I64(3336)]);
    assert!(ns >= 1020 && ns < 1200, "nested-block tree built {ns} instances");
    assert_eq!(ns, np, "nested-block tree not deterministic: serial={ns}, par={np}");
    Ok(())
}

#[tokio::test]
async fn non_disjoint_trait_walk_caps_static_instances() -> Result<()> {
    let seven_tuple = r#"{
        trait M { val m: fn(self, n: i64) -> i64 };
        impl M for i64 { let m = |x, n| x + n };
        impl<'a: M, 'b: M, 'c: M, 'd: M, 'e: M, 'f: M, 'g: M> M for ('a, 'b, 'c, 'd, 'e, 'f, 'g) {
            let m = |x, n| select n {
                0 => M::m(x.0, 0),
                1 => M::m(x.0, 1),
                2 => M::m(x.0, 2),
                3 => M::m(x.0, 3),
                4 => M::m(x.0, 4),
                5 => M::m(x.0, 5),
                _ => M::m(x.0, 6)
            }
        };
        let t0 = 1;
        let t1 = (t0, t0, t0, t0, t0, t0, t0);
        let t2 = (t1, t1, t1, t1, t1, t1, t1);
        let t3 = (t2, t2, t2, t2, t2, t2, t2);
        let t4 = (t3, t3, t3, t3, t3, t3, t3);
        let t5 = (t4, t4, t4, t4, t4, t4, t4);
        let t6 = (t5, t5, t5, t5, t5, t5, t5);
        M::m(t6, 3)
    }"#;
    let (n, vals) = built(seven_tuple).await?;
    assert_eq!(vals, vec![Value::I64(4)]);
    assert!(n < 200, "6-deep 7-tuple non-disjoint walk built {n} static instances");

    let mut two_lets = String::from("let t0 = 1; ");
    for i in 1..=14 {
        two_lets.push_str(&format!("let t{i} = (t{}, t{}); ", i - 1, i - 1));
    }
    let two_tuple = format!(
        "{{ trait M {{ val m: fn(self, n: i64) -> i64 }}; \
         impl M for i64 {{ let m = |x, n| x + n }}; \
         impl<'a: M, 'b: M> M for ('a, 'b) {{ \
             let m = |x, n| select n {{ 0 => M::m(x.0, 0), _ => M::m(x.0, 1) }} \
         }}; {two_lets} M::m(t14, 0) }}"
    );
    let (n, vals) = built(&two_tuple).await?;
    assert_eq!(vals, vec![Value::I64(1)]);
    assert!(n < 100, "14-deep 2-tuple non-disjoint walk built {n} static instances");

    let dag_disjoint = r#"{
        trait M { val m: fn(self) -> i64 };
        impl M for i64 { let m = |x| x };
        impl<'a: M, 'b: M, 'c: M, 'd: M, 'e: M, 'f: M, 'g: M> M for ('a, 'b, 'c, 'd, 'e, 'f, 'g) {
            let m = |x| M::m(x.0) + M::m(x.1) + M::m(x.2) + M::m(x.3) + M::m(x.4) + M::m(x.5) + M::m(x.6)
        };
        let t0 = 1;
        let t1 = (t0, t0, t0, t0, t0, t0, t0);
        let t2 = (t1, t1, t1, t1, t1, t1, t1);
        let t3 = (t2, t2, t2, t2, t2, t2, t2);
        let t4 = (t3, t3, t3, t3, t3, t3, t3);
        let t5 = (t4, t4, t4, t4, t4, t4, t4);
        let t6 = (t5, t5, t5, t5, t5, t5, t5);
        select false { true => M::m(t6), false => 9 }
    }"#;
    let (n, vals) = built(dag_disjoint).await?;
    assert_eq!(vals, vec![Value::I64(9)]);
    assert!(n < 200, "6-deep DAG-shared 7-tuple walk built {n} static instances");

    // Disjoint trait walk passing through `~` stays uncapped at depth 9 (>256 leaves).
    let sample_walk = r#"{
        trait S { val s: fn(self) -> i64 };
        impl S for i64 { let s = |x| x };
        impl<'a: S, 'b: S> S for ('a, 'b) {
            let s = |x| S::s(1 ~ x.0) + S::s(1 ~ x.1)
        };
        let b0 = 1;
        let b1 = (b0, b0);
        let b2 = (b1, b1);
        let b3 = (b2, b2);
        let b4 = (b3, b3);
        let b5 = (b4, b4);
        let b6 = (b5, b5);
        let b7 = (b6, b6);
        let b8 = (b7, b7);
        let b9 = (b8, b8);
        S::s(b9)
    }"#;
    let (n, vals) = built(sample_walk).await?;
    assert_eq!(vals, vec![Value::I64(512)]);
    assert!(n >= 1000, "disjoint `~` walk on 512-leaf tree was capped ({n} instances)");
    Ok(())
}

#[tokio::test]
async fn a_restored_capped_recursion_matches_cold_and_keeps_cap_state() -> Result<()> {
    fn count_capped(node: &Node) -> usize {
        let mut n = 0;
        if let NodeView::CallSite(cs) = node.view() {
            if cs.is_capped() {
                n += 1;
            }
            if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                n += count_capped(g.body());
            }
        }
        node.for_each_child(&mut |c| n += count_capped(c));
        n
    }

    let program = r#"{
        let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
            0 => e(0),
            _ => f(n - 1, |y| e(y) + 1)
        };
        let rec g = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
            0 => e(0),
            _ => array::fold([n - 1], 0, |acc, x| acc + g(x, |y| e(y) + 1))
        };
        f(20, |x| x) * 100 + g(4, |x| x)
    }"#;
    for flags in [BitFlags::empty(), CFlag::FusionDisabled.into()] {
        let (cold, mut cold_rx, image) =
            start_cold(program, flags, vec![], |_| {}).await?;
        let cold_vals = first_values(&cold.rt, &mut cold_rx).await?;
        cold.shutdown().await;
        let (warm, mut warm_rx) =
            start_warm(image.clone(), flags, vec![], None, |_| {}).await?;
        assert!(warm.rt.env_stats().await?.restored);
        let _prog = warm.rt.program().await?.expect("program restored");
        let warm_vals = first_values(&warm.rt, &mut warm_rx).await?;
        warm.shutdown().await;
        assert_eq!(cold_vals, vec![Value::I64(2004)]);
        assert_eq!(cold_vals, warm_vals);

        let mut state = GXRt::new_state()?;
        graphix_package::register_packages(&mut state, TEST_REGISTER.iter().copied())?;
        let mut reg = state.view().read_registration(image)?;
        {
            let mut ctx = state.view();
            ctx.under(View::Birth, |ctx| {
                for (_, node) in &mut reg.nodes {
                    node.update(ctx);
                }
            });
        }
        let capped: usize = reg.nodes.iter().map(|(_, n)| count_capped(n)).sum();
        assert!(
            capped > 0,
            "restored program image lost CallSite::capped state (flags={flags:?})"
        );
    }
    Ok(())
}

#[tokio::test]
async fn nested_callback_three_deep_map_and_deref_warm_image_parity() -> Result<()> {
    let program = r#"{
        let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
            let runs = array::map([0], |i| body);
            let mut run: [fn(x: i64) -> i64, null] = null;
            array::map([&mut run], |r| *r <- once(x) ~ runs[0]$);
            let get = || run$;
            select open { true => get()(x), false => -1 }
        };
        let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
        let open = select step { 7 | 8 | 12 => false, _ => true };
        let open2 = select step { 10 | 11 => false, _ => true };
        panel(open, |x| panel(open2, |x| panel(true, |x| count(x), x), x), step)
    }"#;
    let expected: Vec<Value> = [1, 2, 3, 4, -1, -1, 5, -1, -1, -1, 6, 7, 8]
        .into_iter()
        .map(Value::I64)
        .collect();
    for flags in [BitFlags::empty(), CFlag::FusionDisabled.into()] {
        let (cold, mut cold_rx, image) =
            start_cold(program, flags, vec![], |_| {}).await?;
        let cold_vals = first_values(&cold.rt, &mut cold_rx).await?;
        cold.shutdown().await;
        let (warm, mut warm_rx) = start_warm(image, flags, vec![], None, |_| {}).await?;
        assert!(warm.rt.env_stats().await?.restored);
        let _prog = warm.rt.program().await?.expect("program restored");
        let warm_vals = first_values(&warm.rt, &mut warm_rx).await?;
        warm.shutdown().await;
        assert_eq!(cold_vals, expected, "cold mismatch for flags={flags:?}");
        assert_eq!(warm_vals, expected, "warm mismatch for flags={flags:?}");
    }
    Ok(())
}
