use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints},
};
use netidx::subscriber::Value;

// Every fixture serves at port `:0` and reads the assigned address via
// `sys::tcp::server_addr`; the four modes run concurrently. A fixture
// that wants both ends of one connection has its handler hand the
// stream it is given on, to `server`.

// A server hands its handler the stream of a connection made to it.
const TCP_CONNECT_ACCEPT: &str = r#"
{
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  (client, server) ~ true
}
"#;

run!(tcp_connect_accept, TCP_CONNECT_ACCEPT, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Connecting to port 1 (reserved, nothing listening) fails.
const TCP_CONNECT_FAIL: &str = r#"
  is_err(sys::tcp::connect("127.0.0.1:1"))
"#;

run!(tcp_connect_fail, TCP_CONNECT_FAIL, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

// Serving at an address a server is bound to fails.
const TCP_SERVE_BOUND_ADDRESS: &str = r#"
{
  let quiet = |c: sys::tcp::TcpStream| c ~ never();
  let first = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: quiet)?;
  let second = sys::tcp::serve(#addr: sys::tcp::server_addr(first), #handler: quiet);
  select second { error as e => str::contains(#part: "bind to", "[e]"), _ => false }
}
"#;

run!(tcp_serve_bound_address, TCP_SERVE_BOUND_ADDRESS, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A read whose arm sleeps finishes asleep and is never answered, and the
// bytes it took go back to the stream: the read the wake issues gets them,
// so nothing taken before the sleep is lost.
const TCP_READ_ACROSS_SLEEP: &str = r#"
{
  use sys::io::{Read, Write};
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  let w1 = Write::write_exact(server, buffer::from_string("hello"))?;
  let mut is_on = true;
  is_on <- w1 ~ false;
  let later = select is_on { false => is_on ~ server, true => never() };
  let w2 = Write::write_exact(later, buffer::from_string("0123456789"))?;
  is_on <- w2 ~ true;
  let got = select is_on { true => Read::read_exact(is_on ~ client, u64:10)?, false => never() };
  select got { `Eof => "<eof>", b => buffer::to_string(b)? }
}
"#;

run!(tcp_read_across_sleep, TCP_READ_ACROSS_SLEEP, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello01234")
}; FuseExpect::Jit);

// Write on the client, read on the server.
const TCP_WRITE_READ: &str = r#"
{
  use sys::io::{Read, Write};
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Write::write(client, buffer::from_string("hello"))?;
  select Read::read(server, u64:1024)? { `Eof => "<eof>", b => buffer::to_string(b)? }
}
"#;

run!(tcp_write_read, TCP_WRITE_READ, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
}; FuseExpect::Jit);

// write_exact on the client, read on the server.
const TCP_WRITE_EXACT: &str = r#"
{
  use sys::io::{Read, Write};
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Write::write_exact(client, buffer::from_string("world"))?;
  select Read::read(server, u64:1024)? { `Eof => "<eof>", b => buffer::to_string(b)? }
}
"#;

run!(tcp_write_exact, TCP_WRITE_EXACT, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "world")
}; FuseExpect::Jit);

// read_exact on the server.
const TCP_READ_EXACT: &str = r#"
{
  use sys::io::{Read, Write};
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Write::write(client, buffer::from_string("exact"))?;
  select Read::read_exact(server, u64:5)? { `Eof => "<eof>", b => buffer::to_string(b)? }
}
"#;

run!(tcp_read_exact, TCP_READ_EXACT, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "exact")
}; FuseExpect::Jit);

// shutdown returns null (after accept).
const TCP_SHUTDOWN: &str = r#"
{
  use sys::tcp::Socket;
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Socket::shutdown(server ~ client)?
}
"#;

run!(tcp_shutdown, TCP_SHUTDOWN, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
}; FuseExpect::Jit);

// peer_addr on the client is the server's bound address.
const TCP_PEER_ADDR: &str = r#"
{
  use sys::tcp::Socket;
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  (server ~ Socket::peer_addr(client)?) == addr
}
"#;

run!(tcp_peer_addr, TCP_PEER_ADDR, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// local_addr on the server is the server's address.
const TCP_LOCAL_ADDR: &str = r#"
{
  use sys::tcp::Socket;
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Socket::local_addr(server)? == addr
}
"#;

run!(tcp_local_addr, TCP_LOCAL_ADDR, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// write returns the number of bytes written.
const TCP_WRITE_RETURNS_LEN: &str = r#"
{
  use sys::io::Write;
  let mut server: sys::tcp::TcpStream = never();
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
  let addr = sys::tcp::server_addr(srv);
  let client = sys::tcp::connect(addr)?;
  Write::write(server ~ client, buffer::from_string("hello"))?
}
"#;

run!(tcp_write_returns_len, TCP_WRITE_RETURNS_LEN, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(5)))
}; FuseExpect::Jit);

// CR claude for claude: [test-gap/low] This test goes on connecting to a port it gave
// up, and the kernel may hand that port to another test's server: this one then
// answers false, and the other serves a client that is not its own. In one gate of
// about ten `tcp_serve_deleted::par` gave false and `tcp_serve_handed_on_stream::jit`,
// which ran beside it, gave "". Both pass alone and squeezed onto two cores (73 runs),
// and most runs fail where there are 41 ports to hand out. Have the test connect only
// while no other server can take the port, or let it judge by the server's own log
// that the listener closed. probe:
// design/review-2026-12-26/repro/fix27-a-06-tcp-test-ports.sh (fix27-a-06)

// A deleted server frees its port. The drop is the tokio runtime's, after
// the server's task is aborted: a connect is tried every 100 ms until one
// is refused.
const TCP_SERVE_DELETED: &str = r#"
{
  let mut addrs = ["127.0.0.1:0"];
  let las = array::map(addrs, |a| {
    let srv = sys::tcp::serve(#addr: a, #handler: |c: sys::tcp::TcpStream| c ~ never())?;
    sys::tcp::server_addr(srv)
  });
  let mut first = never();
  first <- once(las[0]$);
  addrs <- first ~ [];
  let settled = sys::time::after_idle(duration:300.ms, array::len(las));
  let mut attempt = never();
  attempt <- settled ~ 0;
  let refused = is_err(sys::tcp::connect(attempt ~ first));
  let missed = filter(refused, |r| !r);
  attempt <- sys::time::after_idle(duration:100.ms, missed ~ attempt + 1);
  select (refused, attempt) { (true, _) => true, (false, n) if n >= 50 => false, _ => never() }
}
"#;

run!(tcp_serve_deleted, TCP_SERVE_DELETED, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// The retry the test above uses: a connect that is not refused is tried
// again after 100 ms, so a server that stays up is tried until the count
// runs out.
const TCP_CONNECT_RETRY: &str = r#"
{
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| c ~ never())?;
  let first = once(sys::tcp::server_addr(srv));
  let mut attempt = never();
  attempt <- sys::time::after_idle(duration:50.ms, first ~ 0);
  let refused = is_err(sys::tcp::connect(attempt ~ first));
  let missed = filter(refused, |r| !r);
  attempt <- sys::time::after_idle(duration:50.ms, missed ~ attempt + 1);
  select (refused, attempt) { (true, _) => true, (false, n) if n >= 5 => false, _ => never() }
}
"#;

run!(tcp_connect_retry, TCP_CONNECT_RETRY, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(false)))
}; FuseExpect::Jit);

// Each connection runs an instance of the handler of its own: two clients
// served at once count their own lines, and each reply follows its line.
// The handler's values, one a reply, end nothing: its connection lives
// until it closes the stream, here at a line that says goodbye or at the
// end of what its client sends, so each client reads its replies to the
// end.
const TCP_SERVE_AN_INSTANCE_A_CONNECTION: &str = r#"
{
  use sys::io::{Read, Write, Lines, Close};
  let counting = |c: sys::tcp::TcpStream| {
    let mut n = 0;
    seqq let line = Lines::lines(c)$ {
      n <- n + 1;
      select line {
        `Eof => Close::close(c)$,
        string as l => Write::write_exact(c, buffer::from_string("[n] [l]\n"))$
      };
      select line { "bye" => Close::close(c)$, _ => null }
    }
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: counting)?;
  let addr = sys::tcp::server_addr(srv);
  let talk = |a: string, b: string| {
    let s = sys::tcp::connect(a ~ addr)?;
    let sent = Write::write_exact(s, buffer::from_string("[a]\n[b]\nbye\n"))?;
    Read::read_all_str(sent ~ s)?
  };
  (talk("one", "two"), talk("three", "four"))
}
"#;

run!(tcp_serve_an_instance_a_connection, TCP_SERVE_AN_INSTANCE_A_CONNECTION,
    prints(r#"["1 one\n2 two\n3 bye\n", "1 three\n2 four\n3 bye\n"]"#); FuseExpect::Jit);

// A client that stops sending is the end of its stream: a line handler's
// reader answers `Eof after the last line, where the handler closes, and
// the client reads every reply and then the end of its own.
const TCP_SERVE_ENDS_WHEN_ITS_CLIENT_LEAVES: &str = r#"
{
  use sys::io::{Read, Write, Lines, Close};
  use sys::tcp::Socket;
  let echo = |c: sys::tcp::TcpStream| seqq let line = Lines::lines(c)$ {
    select line {
      `Eof => Close::close(c)$,
      string as l => Write::write_exact(c, buffer::from_string("[l]\n"))$
    }
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: echo)?;
  let s = sys::tcp::connect(sys::tcp::server_addr(srv))?;
  let sent = Write::write_exact(s, buffer::from_string("one\ntwo\n"))?;
  let done = Socket::shutdown(sent ~ s)?;
  Read::read_all_str(done ~ s)?
}
"#;

run!(tcp_serve_ends_when_its_client_leaves, TCP_SERVE_ENDS_WHEN_ITS_CLIENT_LEAVES,
    prints(r#""one\ntwo\n""#); FuseExpect::Jit);

// A handler that raises ends its connection, its error logged and its
// stream closed, and the server serves the next.
const TCP_SERVE_RAISING_HANDLER: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let handler = |c: sys::tcp::TcpStream| {
    let asked = select Read::read(c, u64:16)$ { `Eof => "<eof>", b => buffer::to_string_lossy(b) };
    let checked: Result<string, `Refused> = select asked { "bad" => error(`Refused), s => s };
    let wrote = Write::write_exact(c, buffer::from_string("you said [checked?]"))$;
    Close::close(wrote ~ c)$
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: handler)$;
  let addr = sys::tcp::server_addr(srv);
  let ask = |text: string| {
    let s = sys::tcp::connect(text ~ addr)$;
    let sent = Write::write_exact(s, buffer::from_string(text))$;
    Read::read_all_str(sent ~ s)$
  };
  let refused = ask("bad");
  (refused, ask(refused ~ "good"))
}
"#;

run!(tcp_serve_raising_handler, TCP_SERVE_RAISING_HANDLER,
    prints(r#"["", "you said good"]"#); FuseExpect::Jit);

// A handler that closes its stream ends its instance: its timer stops
// ticking, so the program goes idle and answers. One left running ticks
// forever and the program never answers.
const TCP_SERVE_CLOSED_STREAM_ENDS_ITS_INSTANCE: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let mut ticks = 0;
  let handler = |c: sys::tcp::TcpStream| {
    let t = sys::time::timer(c ~ duration:20.ms, true);
    ticks <- t ~ ticks + 1;
    let asked = Read::read(c, u64:16)$;
    Close::close(asked ~ c)$
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: handler)$;
  let s = sys::tcp::connect(sys::tcp::server_addr(srv))$;
  let sent = Write::write_exact(s, buffer::from_string("go"))$;
  let rest = Read::read_all_str(sent ~ s)$;
  sys::time::after_idle(duration:300.ms, (rest, ticks)).0
}
"#;

run!(tcp_serve_closed_stream_ends_its_instance, TCP_SERVE_CLOSED_STREAM_ENDS_ITS_INSTANCE,
    prints(r#""""#); FuseExpect::Jit);

// A stream a handler hands on is the program's to close, and closing it
// ends the handler's instance: its timer stops ticking, so the program
// goes idle and answers. One left running ticks forever and the program
// never answers.
const TCP_SERVE_HANDED_ON_STREAM: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let mut ticks = 0;
  let mut handed: sys::tcp::TcpStream = never();
  let handler = |c: sys::tcp::TcpStream| {
    let t = sys::time::timer(c ~ duration:20.ms, true);
    ticks <- t ~ ticks + 1;
    handed <- c
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: handler)$;
  let s = sys::tcp::connect(sys::tcp::server_addr(srv))$;
  let wrote = Write::write_exact(handed, buffer::from_string("from outside the handler"))$;
  let closed = Close::close(wrote ~ handed)$;
  let got = Read::read_all_str(closed ~ s)$;
  sys::time::after_idle(duration:300.ms, (got, ticks)).0
}
"#;

run!(tcp_serve_handed_on_stream, TCP_SERVE_HANDED_ON_STREAM,
    prints(r#""from outside the handler""#); FuseExpect::Jit);

// With one connection allowed, a second client is accepted when the
// first's is closed: its reply comes after the first's.
const TCP_SERVE_MAX_CONNECTIONS: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let mut order: Array<string> = [];
  let handler = |c: sys::tcp::TcpStream| {
    let asked = select Read::read(c, u64:16)$ { `Eof => "<eof>", b => buffer::to_string_lossy(b) };
    order <- asked ~ array::push(order, asked);
    let wrote = Write::write_exact(asked ~ c, buffer::from_string(asked))$;
    Close::close(wrote ~ c)$
  };
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #max_connections: 1, #handler: handler)$;
  let addr = sys::tcp::server_addr(srv);
  let first = sys::tcp::connect(addr)$;
  let second = sys::tcp::connect(first ~ addr)$;
  let b = Write::write_exact(second, buffer::from_string("second"))$;
  let a = Write::write_exact(b ~ first, buffer::from_string("first"))$;
  let got = (Read::read_all_str(a ~ first)$, Read::read_all_str(second)$);
  got ~ (got, order)
}
"#;

run!(tcp_serve_max_connections, TCP_SERVE_MAX_CONNECTIONS,
    prints(r#"[["first", "second"], ["first", "second"]]"#); FuseExpect::Jit);

// A connect whose arm sleeps while it runs is aborted and never answered.
const TCP_CONNECT_IS_NOT_ANSWERED_AFTER_A_SLEEP: &str = r#"
{
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| sys::io::Close::close(c)$)?;
  let addr = sys::tcp::server_addr(srv);
  let mut is_on = true;
  is_on <- addr ~ false;
  is_on <- is_on ~ select is_on { false => true, true => never() };
  let client = select is_on { true => sys::tcp::connect(addr)?, false => never() };
  let mut answered = false;
  answered <- client ~ true;
  let settled = sys::time::after_idle(duration: 80.ms, filter(is_on, |o| o));
  settled ~ answered
}
"#;

run!(
    tcp_connect_is_not_answered_after_a_sleep,
    TCP_CONNECT_IS_NOT_ANSWERED_AFTER_A_SLEEP,
    |v: Result<&Value>| matches!(v, Ok(Value::Bool(false)));
    FuseExpect::Jit
);

// Waking a sleeping Serve arm restarts the server quietly (`Tag::MOVED`)
// without firing its handle, while downstream readers see the live server.
const TCP_SERVE_WAKE_EMITS_MOVED_NOT_FIRED: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let mut phase = 0;
  let mut hits = 0;
  let srv = select phase != 1 {
    true => {
      let s = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {
        let w = Write::write_exact(c, buffer::from_string("pong"))$;
        Close::close(w ~ c)$
      })$;
      hits <- s ~ hits + 1;
      s
    },
    false => never()
  };
  let addr = sys::tcp::server_addr(srv);
  phase <- once(addr) ~ 1;
  phase <- select phase { 1 => 2, _ => never() };
  let woken = select phase { 2 => addr, _ => never() };
  let client = sys::tcp::connect(woken)$;
  let reply = Read::read_all_str(client)$;
  reply ~ (hits, reply)
}
"#;

run!(
    tcp_serve_wake_emits_moved_not_fired,
    TCP_SERVE_WAKE_EMITS_MOVED_NOT_FIRED,
    prints(r#"[i64:1, "pong"]"#);
    FuseExpect::Jit
);

// Stream evals queue per stream, not per call site: a pending read on a
// quiet stream does not head-of-line block reading a ready stream handed
// to the same site.
const READ_SITE_DOES_NOT_BLOCK_OTHER_STREAM: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let quiet_srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| Read::read_all(c)$)$;
  let ready_srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {
    let w = Write::write_exact(c, buffer::from_string("BBBB"))$;
    Close::close(w ~ c)$
  })$;
  let a = sys::tcp::connect(sys::tcp::server_addr(quiet_srv))$;
  let b = sys::tcp::connect(a ~ sys::tcp::server_addr(ready_srv))$;
  let mut step = 0;
  step <- a ~ 1;
  step <- b ~ 2;
  let s: sys::tcp::TcpStream = select step { 1 => a, 2 => b, _ => never() };
  let got = once(select Read::read(s, u64:100) {
    bytes as data => buffer::to_string_lossy(data),
    `Eof => "<eof>",
    error as _ => never()
  });
  let closed = Close::close(got ~ a)$;
  closed ~ got
}
"#;

run!(
    read_site_does_not_block_other_stream,
    READ_SITE_DOES_NOT_BLOCK_OTHER_STREAM,
    prints(r#""BBBB""#);
    FuseExpect::Jit
);

// Same-cycle writes and close on one stream run in program text order:
// writes before close complete and land in order, and a write issued
// after close in the same cycle sees the closed stream.
const SAME_CYCLE_WRITES_BEFORE_CLOSE_DELIVER_ALL_BYTES: &str = r#"
{
  use sys::io::{Read, Write, Close};
  let mut received: Array<string> = [];
  let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {
    let body = Read::read_all_str(c)$;
    received <- body ~ array::push(received, body);
    Close::close(body ~ c)$
  })$;
  let addr = sys::tcp::server_addr(srv);
  let one = |trigger: string| {
    let c = sys::tcp::connect(trigger)$;
    let w1 = Write::write_exact(c, buffer::from_string("hello "));
    let w2 = Write::write_exact(c, buffer::from_string("bye"));
    let cl = Close::close(c);
    let after = Write::write_exact(c, buffer::from_string("late"));
    (w1, w2, cl, is_err(after))
  };
  let n = array::len(received);
  let clients = [
    one(once(addr)),
    one(once(select n { 1 => addr, _ => never() })),
    one(once(select n { 2 => addr, _ => never() })),
    one(once(select n { 3 => addr, _ => never() })),
    one(once(select n { 4 => addr, _ => never() }))
  ];
  let server_done = select n {
    5 => received,
    _ => never()
  };
  (clients, server_done)
}
"#;

run!(
    same_cycle_writes_before_close_deliver_all_bytes,
    SAME_CYCLE_WRITES_BEFORE_CLOSE_DELIVER_ALL_BYTES,
    prints(r#"[[[null, null, null, true], [null, null, null, true], [null, null, null, true], [null, null, null, true], [null, null, null, true]], ["hello bye", "hello bye", "hello bye", "hello bye", "hello bye"]]"#);
    FuseExpect::Jit
);
