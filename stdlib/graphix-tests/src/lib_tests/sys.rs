use anyhow::Result;
use arcstr::{ArcStr, literal};
use graphix_compiler::rt::GXEvent;
use graphix_package_core::{
    ExitRequest, PrintSink, ProgramArgs, run,
    testing::{self, FuseExpect, HANG_GUARD, Mode, is, prints, refused},
};
use netidx::publisher::Value;
use tokio::time::timeout;

const ARGS_EMPTY: &str = r#"
    sys::args()
"#;

run!(args_empty, ARGS_EMPTY, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => a.is_empty(),
    _ => false,
}; FuseExpect::None);
// None: sys::args is once-latched state.

#[tokio::test(flavor = "current_thread")]
async fn args_injected() -> Result<()> {
    let code = r#"sys::args()"#;
    let (v, ctx) = testing::eval_with_setup(code, &crate::TEST_REGISTER, |ctx| {
        ctx.libstate.set(ProgramArgs(vec![
            ArcStr::from("script.gx"),
            ArcStr::from("--port"),
            ArcStr::from("8080"),
        ]));
    })
    .await?;
    match &v {
        Value::Array(a) => {
            assert_eq!(a.len(), 3);
            assert_eq!(a[0], Value::String(ArcStr::from("script.gx")));
            assert_eq!(a[1], Value::String(ArcStr::from("--port")));
            assert_eq!(a[2], Value::String(ArcStr::from("8080")));
        }
        other => panic!("expected Array, got {other:?}"),
    }
    ctx.shutdown().await;
    Ok(())
}

const STDOUT_WRITE: &str = r#"
{
    use sys::io::Write;
    let out = sys::io::stdout(null);
    let written = Write::write_exact(out, buffer::from_string("hello stdout\n"));
    let flushed = Write::flush(written? ~ out);
    !is_err(flushed)
}
"#;

run!(stdout_write, STDOUT_WRITE, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

const STDERR_WRITE: &str = r#"
{
    use sys::io::Write;
    let err = sys::io::stderr(null);
    let written = Write::write_exact(err, buffer::from_string("hello stderr\n"));
    let flushed = Write::flush(written? ~ err);
    !is_err(flushed)
}
"#;

run!(stderr_write, STDERR_WRITE, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// stdin produces a stream (no data can be fed in a test).
const STDIN_CREATE: &str = r#"
  sys::io::stdin(null) ~ true
"#;

run!(stdin_create, STDIN_CREATE, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

// Stdin does not write: a write to it is a type error.
const STDIN_WRITE_ERR: &str = r#"
{
    use sys::io::Write;
    let inp = sys::io::stdin(null);
    Write::write_exact(inp, buffer::from_string("nope"))
}
"#;

run!(
    stdin_write_err,
    STDIN_WRITE_ERR,
    refused("type mismatch Write does not contain Stdin");
    FuseExpect::None
);

const WRITE_EXACT_ZERO: &str = r#"
{
    use sys::io::Write;
    type Sink = Abstract<null>;
    impl Write for Sink {
        let write = |s, data| {
            let result: Result<u64, sys::io::IOError> = select count((s, data)) {
                1 => u64:0,
                _ => error(`IOError(`Other, "write retried after returning zero"))
            };
            result
        };
        let flush = |s| {
            let result: Result<null, sys::io::IOError> = s ~ null;
            result
        }
    };
    let sink = Sink(null);
    let empty = Write::write_exact(sink, buffer::from_string(""));
    let full = Write::write_exact(sink, buffer::from_string("hello"));
    let mut result = never();
    catch(e) select (e.0).error {
        `IOError(_, message) => result <- empty ~ (message == "write returned 0 bytes")
    };
    full?;
    result
}
"#;

run!(write_exact_zero, WRITE_EXACT_ZERO, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// An IOError says what kind of failure it is, for a select to test: a
// missing file, a file that is there already, a stream that is closed.
// "Read it, or start empty if it is not there" tests the kind, never the
// operating system's words.
run!(io_errors_say_their_kind, r#"{
    use sys::io::{Read, Close, IOError};
    let kind = |e: IOError| select e { `IOError(k, _) => k };
    let temp = sys::fs::tempdir::create(null)$;
    let path = sys::join_path(sys::fs::tempdir::path(temp), "notes.txt");
    let first = select sys::fs::read_all(path) {
        error as e => select e.0 { `IOError(`NotFound, _) => "", _ => "failed" },
        s => s
    };
    let wrote = sys::fs::write_all(#path: first ~ path, "kept")$;
    let again = sys::fs::open(wrote ~ path, `CreateNew);
    let there = select again { error as e => kind(e.0), _ => `Other };
    let c = sys::io::cursor("x");
    let closed = Close::close(c)$;
    let late = select Read::read(closed ~ c, u64:1) { error as e => kind(e.0), _ => `Other };
    (first, there, late)
}"#, prints(r#"["", "AlreadyExists", "Closed"]"#); FuseExpect::Jit);

// A timer's timeout is a duration, which is never invalid, so no timer
// can be handed a bad one: a number is refused by the check, and becomes a
// duration through a cast, where a negative one is the cast's error.
run!(a_timer_takes_a_duration, r#"{
    let made: Result<duration, `InvalidCast(string)> = cast<duration>(0.05);
    let bad: Result<duration, `InvalidCast(string)> = cast<duration>(-1.0);
    let result = sys::time::after_idle(made$, 7);
    result ~ (result, is_err(bad))
}"#, prints("[i64:7, true]"); FuseExpect::Jit);

run!(after_idle_refuses_a_number, r#"sys::time::after_idle(0.05, 7)"#,
    refused("duration does not contain f64"); FuseExpect::None);

run!(timer_refuses_a_number, r#"sys::time::timer(1, true)"#,
    refused("duration does not contain i64"); FuseExpect::None);

run!(handle_accessors_are_sync, r#"{
    #[sync]
    let peer = |s: sys::tcp::TcpStream| sys::tcp::Socket::peer_addr(s);
    #[sync]
    let local = |s: sys::tcp::TcpStream| sys::tcp::Socket::local_addr(s);
    #[sync]
    let server = |s: sys::tcp::Server| sys::tcp::server_addr(s);
    #[sync]
    let pid = |p: sys::process::Proc| sys::process::pid(p);
    (peer(never()), local(never()), server(never()), pid(never()));
    true
}"#, is(Value::Bool(true)); FuseExpect::Jit);

run!(born_builtins_and_parse_are_sync, r#"{
    #[sync]
    let cfg = |name: string| "[sys::dirs::config_dir()]/[name]";
    #[sync]
    let argv = |n: i64| (n, sys::args());
    #[sync]
    let parse = |c: args::Command| args::parse(c);
    (cfg("x.toml"), argv(1), parse(never()));
    true
}"#, is(Value::Bool(true)); FuseExpect::None);

run!(stdio_constructors_are_sync, r#"{
    #[sync]
    let input = |x| sys::io::stdin(x);
    #[sync]
    let output = |x| sys::io::stdout(x);
    #[sync]
    let error = |x| sys::io::stderr(x);
    input(null) == input(null)
        && output(null) == output(null)
        && error(null) == error(null)
}"#, is(Value::Bool(true)); FuseExpect::None);

// A cursor reads bytes in memory as a stream. A fill shows what is unread
// and takes nothing: it reads as many bytes as it is asked where the
// stream holds none, and reads none where it holds some. A consume takes
// what was shown, a seek moves the one position every read starts from,
// and a fill at the end of the stream answers its end.
run!(a_cursor_reads_fills_and_seeks, r#"{
    use sys::io::{Read, BufRead};
    use sys::fs::Seek;
    let c = sys::io::cursor("hello\nworld\n");
    let a = Read::read(c, u64:3)$;
    let f = BufRead::fill(a ~ c, u64:4)$;
    let k = BufRead::consume(f ~ c, u64:3)$;
    let g = BufRead::fill(k ~ c, u64:100)$;
    let over = BufRead::consume(g ~ c, u64:99);
    let at = Seek::seek(over ~ c, `Start(u64:0))$;
    let all = Read::read_all(at ~ c)$;
    let end = BufRead::fill(all ~ c, u64:4)$;
    let s = |b: [bytes, `Eof]| select b { `Eof => "<eof>", b => buffer::to_string(b)$ };
    (s(a), s(f), s(g), over, at, s(all), s(end))
}"#, prints(r#"["hel", "lo\nw", "w", error:["IOError", "InvalidInput", "consume of more than the stream holds"], u64:0, "hello\nworld\n", "<eof>"]"#); FuseExpect::Jit);

// A stream written in Graphix that only reads, here three bytes a read,
// takes a buffer from `buffered`. The wrapper fills from it, consumes,
// reads what it holds before it reads more, and is what a typed reader
// takes.
run!(a_stream_of_ones_own_reads_under_a_buffer, r##"{
    use sys::io::{Read, BufRead};
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let b = sys::io::buffered(Slow(sys::io::cursor("10 20 30 40 50 60 70")));
    let one: Result<i64, json::ReadError> = json::read(b);
    let gap = BufRead::consume(one ~ b, u64:1)$;
    let ahead = BufRead::fill(gap ~ b, u64:100)$;
    let two = Read::read(ahead ~ b, u64:2)$;
    let rest: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: 2, two ~ b);
    let s = |b: [bytes, `Eof]| select b { `Eof => "<eof>", b => buffer::to_string(b)$ };
    (one, s(ahead), s(two), array::group(rest, |n, _| n == 6))
}"##, prints(r#"[i64:10, "20 ", "20", [[i64:30], [i64:40], [i64:50], [i64:60], [i64:70], "Eof"]]"#); FuseExpect::Jit);

// Every reader answers `Eof at the end of its stream, after the last of
// what it holds: a line reader after its last line, one the stream ends
// without a newline included, a batched one after its last batch, a read
// after its last bytes. A read of no bytes is no end, and `read_exact`
// answers the short rest of a stream before its end.
run!(readers_answer_the_end_of_their_stream, r#"{
    use sys::io::{Read, Lines};
    let s = |b: [bytes, `Eof]| select b { `Eof => "<eof>", b => buffer::to_string(b)$ };
    let lines = array::group(Lines::lines(sys::io::cursor("one\ntwo\nthree"))$, |_, l| l == `Eof);
    let batches = array::group(Lines::lines_batched(sys::io::cursor("a\nb\n"))$, |_, l| l == `Eof);
    let c = sys::io::cursor("abcd");
    let r0 = Read::read(c, u64:0)$;
    let r1 = Read::read(r0 ~ c, u64:3)$;
    let r2 = Read::read(r1 ~ c, u64:3)$;
    let r3 = Read::read(r2 ~ c, u64:3)$;
    let d = sys::io::cursor("abcde");
    let x1 = Read::read_exact(d, u64:3)$;
    let x2 = Read::read_exact(x1 ~ d, u64:3)$;
    let x3 = Read::read_exact(x2 ~ d, u64:3)$;
    (lines, batches, [s(r0), s(r1), s(r2), s(r3)], [s(x1), s(x2), s(x3)])
}"#, prints(r#"[["one", "two", "three", "Eof"], [["a", "b"], "Eof"], ["", "abc", "d", "<eof>"], ["abc", "de", "<eof>"]]"#); FuseExpect::Jit);

// `read_all_str` is a stream's text to its end: of a runtime stream, of a
// reader written in Graphix, which takes it from the trait, and an error
// where the bytes are not UTF-8.
run!(read_all_str_is_a_streams_text, r#"{
    use sys::io::Read;
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let a = Read::read_all_str(sys::io::cursor("of a cursor"));
    let b = Read::read_all_str(Slow(sys::io::cursor("of a reader of its own")));
    let c = Read::read_all_str(sys::io::cursor(bytes:/+4=));
    (a, b, c)
}"#, prints(r#"["of a cursor", "of a reader of its own", error:["IOError", "InvalidInput", "the stream is not valid UTF-8"]]"#); FuseExpect::Jit);

// A reader whose type is a union of a runtime stream and a stream written
// in Graphix is buffered as either is: the read that feeds the buffer is
// dispatched over the union, and each chunk is fed once.
run!(a_union_of_readers_reads_under_a_buffer, r#"{
    use sys::io::Read;
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let r: [sys::io::Cursor, Slow] = Slow(sys::io::cursor("three bytes at a time"));
    buffer::to_string(Read::read_all(sys::io::buffered(r))$)$
}"#, prints(r#""three bytes at a time""#); FuseExpect::Jit);

// A writable cursor is a file in memory: a write at its position
// overwrites and grows it, a read reads what was written, and `take`
// empties it.
run!(a_cursor_mut_writes_grows_and_is_taken, r#"{
    use sys::io::{Read, Write};
    use sys::fs::Seek;
    let m = sys::io::cursor_mut("ab");
    let w = Write::write_exact(m, buffer::from_string("XYZ"))$;
    let at = Seek::seek(w ~ m, `Start(u64:1))$;
    let r = Read::read_all(at ~ m)$;
    let t = sys::io::take(r ~ m)$;
    let t2 = sys::io::take(t ~ m)$;
    (buffer::to_string(r)$, buffer::to_string(t)$, buffer::len(t2))
}"#, prints(r#"["YZ", "XYZ", u64:0]"#); FuseExpect::Jit);

// A `BufRead` is a stream the runtime provides, which the readers written
// in Rust ask for its handle: a type written in Graphix is refused the
// impl, and told how its reader becomes one.
run!(a_graphix_type_does_not_implement_bufread, r#"{
    type Mine = Abstract<i64>;
    impl sys::io::BufRead for Mine {
        let fill = |s, n| buffer::from_string("x");
        let consume = |s, n| null
    };
    0
}"#, refused("BufRead is a stream the runtime provides"); FuseExpect::None);

run!(a_cursor_does_not_write, r#"{
    use sys::io::Write;
    Write::write(sys::io::cursor("a"), buffer::from_string("b"))
}"#, refused("type mismatch Write does not contain Cursor"); FuseExpect::None);

// sys::exit under an embedder that seeded an ExitRequest and stopped
// listening ends the program and not the process, which is the
// embedder's. The program runs in a child of this binary, which a process
// exit would end with the program's code.
#[tokio::test(flavor = "current_thread")]
async fn exit_without_a_listener_keeps_the_process() -> Result<()> {
    const CHILD: &str = "GRAPHIX_TEST_EXIT_CHILD";
    const NAME: &str = "lib_tests::sys::exit_without_a_listener_keeps_the_process";
    if std::env::var_os(CHILD).is_some() {
        let (v, ctx) = testing::eval_with_setup(
            "{ let x = 3; sys::exit(x); x }",
            &crate::TEST_REGISTER,
            |ctx| {
                ctx.libstate.set(ExitRequest::new().0);
            },
        )
        .await?;
        assert_eq!(v, Value::I64(3));
        ctx.shutdown().await;
        return Ok(());
    }
    let out = std::process::Command::new(std::env::current_exe()?)
        .args([NAME, "--exact", "--include-ignored"])
        .env(CHILD, "1")
        .output()?;
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success() && stdout.contains("1 passed"),
        "{:?}\n{stdout}",
        out.status
    );
    Ok(())
}

// sys::exit under an embedder that seeded no ExitRequest ends the
// process after the cycle that asked, which runs whole: what its walk
// reaches after the exit prints. The program runs in a child of this
// binary, which the process exit ends with the program's code.
#[tokio::test(flavor = "current_thread")]
async fn exit_without_a_request_ends_the_process_after_its_cycle() -> Result<()> {
    const CHILD: &str = "GRAPHIX_TEST_EXIT_PROCESS_CHILD";
    const NAME: &str =
        "lib_tests::sys::exit_without_a_request_ends_the_process_after_its_cycle";
    if std::env::var_os(CHILD).is_some() {
        let _ctx = testing::eval(
            r#"{
                let mut n = 0;
                n <- n + 1;
                sys::exit(select n { m if m == 20 => 7, _ => never() });
                println("n=[n]");
                n
            }"#,
            &crate::TEST_REGISTER,
        )
        .await?;
        tokio::time::sleep(HANG_GUARD).await;
        std::process::exit(99)
    }
    let out = std::process::Command::new(std::env::current_exe()?)
        .args([NAME, "--exact", "--include-ignored", "--nocapture"])
        .env(CHILD, "1")
        .output()?;
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(7), "{:?}\n{stdout}", out.status);
    assert_eq!(
        stdout.lines().filter(|l| l.starts_with("n=")).last(),
        Some("n=20"),
        "{stdout}"
    );
    Ok(())
}

// sys::exit ends the program in the cycle that asks. That cycle runs
// whole, what its walk reaches after the exit included, and its batch is
// delivered; no cycle runs after it, so a counter that runs flat out stops
// there. The runtime then answers its embedder as an idle one, and what the
// embedder compiles never runs.
#[tokio::test(flavor = "current_thread")]
async fn exit_is_the_programs_last_cycle() -> Result<()> {
    const LAST: i64 = 20;
    const CODE: &str = r#"{
        let mut n = 0;
        n <- n + 1;
        sys::exit(select n { m if m == 20 => m - 20, _ => never() });
        let twice = array::map([n, n], |x| x * 2);
        println("[n] [twice]");
        n
    }"#;
    for mode in Mode::ALL {
        let sink = PrintSink::default();
        let (exit, asked) = ExitRequest::new();
        let seeded = sink.clone();
        let (ctx, mut rx) = testing::fixture_runtime(
            [("/test.gx", testing::result_source(CODE))],
            &crate::TEST_REGISTER,
            mode,
            move |ctx| {
                ctx.libstate.set(seeded);
                ctx.libstate.set(exit);
            },
        )
        .await?;
        let res = testing::compile_result(&ctx).await?;
        assert_eq!(timeout(HANG_GUARD, asked).await??, 0, "{mode:?}");
        // answered once the cycle that asked has run
        ctx.rt.compile(literal!("println(\"late\")")).await?;
        ctx.rt.get_env().await?;
        let printed: String =
            (0..=LAST).map(|n| format!("{n} [{}, {}]\n", n * 2, n * 2)).collect();
        assert_eq!(sink.take(), printed, "{mode:?}");
        timeout(HANG_GUARD, ctx.rt.wait_idle()).await??;
        let mut values = vec![];
        while let Ok(mut batch) = rx.try_recv() {
            values.extend(batch.drain(..).filter_map(|e| match e {
                GXEvent::Updated(id, v) if id == res.exprs[0].id => Some(v),
                _ => None,
            }))
        }
        let counted: Vec<Value> = (0..=LAST).map(Value::I64).collect();
        assert_eq!(values, counted, "{mode:?}");
        assert_eq!(sink.take(), "", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

run!(
    env_and_cwd,
    r#"(opt::is_some(sys::env("PATH")), sys::env("GRAPHIX_TESTS_NO_SUCH_VARIABLE"), opt::is_some(sys::cwd()))"#,
    prints("[true, null, true]");
    FuseExpect::None
);

run!(
    time_format_parse_parts_unix,
    r#"{
  use sys::time;
  let t = datetime:"2024-02-29T13:05:09.5Z";
  let p = time::parts(t);
  (
    (time::format(t, "%Y-%m-%d %H:%M:%S")$, time::format(t, "%A %e %B")$, is_err(time::format(t, "%Q"))),
    (time::parse(#fmt: "%Y-%m-%d %H:%M:%S", "2024-02-29 13:05:09")$, time::parse(#fmt: "%Y-%m-%d", "2024-02-29")$),
    (time::parse(#fmt: "%Y-%m-%d %H:%M %z", "2024-02-29 13:05 +0200")$, is_err(time::parse(#fmt: "%Y-%m-%d", "nope")), is_err(time::parse(#fmt: "%H:%M", "13:05"))),
    (p.year, p.month, p.day, p.hour, p.minute, p.second, p.nanosecond, p.weekday),
    (time::unix(t), time::unix(datetime:"1969-12-31T23:59:59Z"))
  )
}"#,
    prints(
        r#"[["2024-02-29 13:05:09", "Thursday 29 February", true], [datetime:"2024-02-29 13:05:09 UTC", datetime:"2024-02-29 00:00:00 UTC"], [datetime:"2024-02-29 11:05:00 UTC", true, true], [i64:2024, i64:2, i64:29, i64:13, i64:5, i64:9, i64:500000000, "Thu"], [i64:1709211909, i64:-1]]"#
    )
);

// Same-cycle writes, seek, and read on a file execute in program text order.
run!(
    same_cycle_file_writes_seek_and_read_in_text_order,
    r#"{
  use sys::io::{Read, Write};
  use sys::fs::Seek;
  let td = sys::fs::tempdir::create(null)$;
  let dir = sys::fs::tempdir::path(td);
  let one = |i: i64| {
    let path = sys::join_path(dir, "w[i].txt");
    let f = sys::fs::open(path, `Create)$;
    let a = Write::write_exact(f, buffer::from_string("A"))$;
    let b = Write::write_exact(f, buffer::from_string("B"))$;
    let c = Write::write_exact(f, buffer::from_string("C"))$;
    let d = Write::write_exact(f, buffer::from_string("D"))$;
    let s = Seek::seek(f, `Start(u64:0))$;
    let got = Read::read_all_str(f)$;
    select (a, b, c, d, s, got) {
      (null, null, null, null, u64:0, text) => text,
      _ => "bad"
    }
  };
  [one(0), one(1), one(2), one(3), one(4), one(5), one(6), one(7)]
}"#,
    prints(r#"["ABCD", "ABCD", "ABCD", "ABCD", "ABCD", "ABCD", "ABCD", "ABCD"]"#);
    FuseExpect::Jit
);

// Close followed by Read in the same cycle refuses the read as closed.
run!(
    same_cycle_close_before_read_refuses_read,
    r#"{
  use sys::io::{Read, Close};
  let one = |i: i64| {
    let c = sys::io::cursor(i ~ buffer::from_string("hello"));
    let cl = Close::close(c)$;
    let r = Read::read(c, u64:5);
    let closed_err = select r {
      error as e => select e.0 { `IOError(`Closed, _) => true, _ => false },
      _ => false
    };
    select (cl, closed_err) {
      (null, true) => true,
      _ => false
    }
  };
  [one(0), one(1), one(2), one(3), one(4), one(5)]
}"#,
    prints("[true, true, true, true, true, true]");
    FuseExpect::Jit
);
