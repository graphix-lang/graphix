use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{Collect, FuseExpect, Mode, collect, prints},
};
use netidx::subscriber::Value;

run!(http_round_trip, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        body: "hello [req.method]",
        headers: [],
        status: u16:200
    };
    let server = http::serve(
        #addr: "127.0.0.1:0",
        #handler: handler
    )$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let resp = http::request(client, "http://[addr]/")$;
    text(resp.body)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello GET")
}; FuseExpect::None);

run!(https_round_trip, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let handler = |req: http::Request| {{
        body: "hello [req.method]",
        headers: [],
        status: u16:200
    }};
    let server = http::serve(
        #addr: "127.0.0.1:0",
        #cert: cert,
        #key: key,
        #handler: handler
    )$;
    let addr = http::server_addr(server);
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let client = http::client(#ca_cert: ca, server)$;
    let resp = http::request(client, "https://[addr]/")$;
    text(resp.body)
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello GET")
}; FuseExpect::None);

// A client that connects and never speaks holds only its own handshake:
// a request beside it answers at once, well inside the handshake timeout.
run!(https_beside_a_silent_client, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let handler = |req: http::Request| {{
        body: "hello [req.method]",
        headers: [],
        status: u16:200
    }};
    let server = http::serve(
        #addr: "127.0.0.1:0",
        #cert: cert,
        #key: key,
        #handler: handler
    )$;
    let addr = http::server_addr(server);
    let silent = sys::tcp::connect(addr)$;
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let client = http::client(#ca_cert: ca, server)$;
    let resp = http::request(client, silent ~ "https://[addr]/")$;
    text(resp.body)
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello GET")
}; FuseExpect::None);

// A #ca_cert holding no certificate is refused, never a client that
// trusts nothing (x-security-07).
run!(http_client_refuses_a_ca_without_certificate, r#"{
    let c = http::client(#ca_cert: buffer::from_string("this is not a certificate"), null);
    select c { error as e => "[e]", _ => "built" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == "error:`HTTPError(\"invalid ca_cert PEM: no certificate in it\")")
}; FuseExpect::Jit);

run!(http_status_round_trip, r#"{
    let handler = |req: http::Request| {
        body: "created [req.method]",
        headers: [],
        status: u16:201
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let resp = http::request(client, "http://[addr]/")$;
    resp.status
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::U16(201)))
}; FuseExpect::Jit);

run!(http_invalid_status_is_500, r#"{
    let handler = |req: http::Request| {
        body: "[req.method]",
        headers: [],
        status: u16:1000
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let resp = http::request(client, "http://[addr]/")$;
    resp.status
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::U16(500)))
}; FuseExpect::Jit);

run!(http_invalid_header_is_500, r#"{
    let handler = |req: http::Request| {
        body: "[req.method]",
        headers: [("not a header", "x")],
        status: u16:200
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let resp = http::request(client, "http://[addr]/")$;
    resp.status
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::U16(500)))
}; FuseExpect::Jit);

// A request the server holds when it sleeps is answered 500.
// CR claude for claude: [bug/low] The server's arm sleeps on
// `sys::time::timer(duration:300.ms, false)`, which does not come from the request
// reaching the handler. When the server start plus the request take longer than 300 ms,
// the server is torn down before it holds the request. The result is then an HTTPError
// ("connection closed before message completed"), not the 500 this test is about. Drop
// the timer and make `up <- req ~ false;` the handler's first statement: the 500 then
// follows from the held request on every run. probe:
// design/review-2026-11-16/repro/tests-lib-b-b-http-sleep-timer-races.sh
// (tests-lib-b-b-02)
run!(http_request_held_at_the_sleep_is_500, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let up = true;
    up <- sys::time::timer(duration:300.ms, false) ~ false;
    let handler = |req: http::Request| {
        let t = sys::time::timer(duration:10.s, false);
        t ~ {body: "late [req.path]", headers: [], status: u16:200}
    };
    let addr: string = never();
    addr <- select up {
        true => http::server_addr(http::serve(#addr: "127.0.0.1:0", #handler: handler)$),
        false => never()
    };
    let client = http::default_client(null)$;
    let r = http::request(#timeout: duration:5.s, client, "http://[addr]/");
    select r { error as e => "[e]", r => "[r.status] [text(r.body)]" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "500 Internal Server Error")
}; FuseExpect::Jit);

// A handler's content-length is replaced by the body's own.
run!(http_handler_content_length_is_the_bodys, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        body: "hello [req.path]",
        headers: [("Content-Length", "1"), ("x-kept", "yes")],
        status: u16:200
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(#timeout: duration:5.s, client, "http://[addr]/world");
    select r {
        error as e => "[e]",
        r => {
            let named = |n| array::map(array::filter(r.headers, |(k, _)| k == n), |(_, v)| v);
            "[text(r.body)] [named("content-length")] [named("x-kept")]"
        }
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"hello /world ["12"] ["yes"]"#)
}; FuseExpect::Jit);

// A request whose handler raises is answered 500 and does not hold up
// the next.
run!(http_raising_handler_then_good, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let text: Result<string, `Empty> = select text(req.body) {
            "" => error(`Empty),
            s => s
        };
        { body: "hi [text?]", headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r1 = http::request(client, "http://[addr]/")$;
    let r2 = http::request(#method: `POST, #body: "bob", r1 ~ client, "http://[addr]/")$;
    "[r1.status] [r2.status] [text(r2.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "500 200 hi bob")
}; FuseExpect::None);

// A handler with no value for a request leaves it unanswered; once its
// client gives up, its connection is let go and the next request is
// served on the one connection the server allows.
run!(http_abandoned_request_then_good, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let text = select text(req.body) { "" => never(), s => s };
        { body: "hi [text]", headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #max_connections: 1, #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r1 = http::request(#timeout: duration:200.ms, client, "http://[addr]/");
    let r2 = http::request(
        #timeout: duration:5.s,
        #method: `POST,
        #body: "bob",
        r1 ~ client,
        "http://[addr]/"
    );
    select r2 { error as e => "[e]", r => "[r.status] [text(r.body)]" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "200 hi bob")
}; FuseExpect::Jit);

// A request whose client gives up is dropped in a cycle its leaving
// starts, so a later cycle that walks the server (the audit walks every
// boundary) finds nothing to drop.
run!(http_abandoned_request_dropped_when_its_client_leaves, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let silent = never<null>();
    let handler = |req: http::Request| silent ~ {body: "x", headers: [], status: u16:200};
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(#timeout: duration:200.ms, client, "http://[addr]/");
    let out = select r { error as _ => "error", r => text(r.body) };
    sys::time::after_idle(duration:300.ms, out)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "error")
}; FuseExpect::None);

// The instance of a request whose client gave up is deleted: its timer
// stops ticking, so the program goes idle and answers. One left running
// ticks forever and the program never answers.
run!(http_abandoned_request_instance_stops, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let ticks = 0;
    let silent = never<null>();
    let handler = |req: http::Request| {
        let t = sys::time::timer(req ~ duration:20.ms, true);
        ticks <- t ~ ticks + 1;
        silent ~ {body: "x", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(#timeout: duration:200.ms, client, "http://[addr]/");
    let out = select r { error as _ => "error", r => text(r.body) };
    sys::time::after_idle(duration:300.ms, (out, ticks)).0
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "error")
}; FuseExpect::None);

// A request whose instance raises is answered 500, and a concurrent one
// whose instance answers gets its own page.
run!(http_raises_answer_their_own_requests, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let late = sys::time::after_idle(duration:300.ms, req.path);
        let p = select req.path { "/a" => late, p => p };
        let e: Result<string, `Bad(string)> = select p { "/a" => error(`Bad(p)), p => p };
        { body: e?, headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(client, "http://[addr]/a")$;
    let b = http::request(sys::time::after_idle(duration:100.ms, client), "http://[addr]/b")$;
    "[a.status] [b.status] [text(b.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "500 200 /b")
}; FuseExpect::None);

// Concurrent requests each get their own instance's answer.
run!(http_concurrent_requests_pair, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let page = sys::time::after_idle(duration:50.ms, "page [req.path]");
        { body: page, headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(client, "http://[addr]/a")$;
    let b = http::request(client, "http://[addr]/b")$;
    let c = http::request(client, "http://[addr]/c")$;
    "[text(a.body)] [text(b.body)] [text(c.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "page /a page /b page /c")
}; FuseExpect::None);

// A fire the request did not cause (a shared counter's write) answers
// nothing: each sequential request gets its own page.
run!(http_sequential_requests_pair, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let hits = 0;
    let handler = |req: http::Request| {
        hits <- req ~ hits + 1;
        let page = sys::time::after_idle(duration:50.ms, "page [req.path]");
        { body: page, headers: [("x-hits", "[hits]")], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(client, "http://[addr]/a")$;
    let b = http::request(a ~ client, "http://[addr]/b")$;
    let c = http::request(b ~ client, "http://[addr]/c")$;
    "[text(a.body)] [text(b.body)] [text(c.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "page /a page /b page /c")
}; FuseExpect::None);

// A reply that waits on an async value is sent when the value arrives.
run!(http_async_handler_answers, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let page = sys::time::after_idle(duration:50.ms, "p [req.path]");
        { body: "[req.method] [page]", headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(client, "http://[addr]/a")$;
    "[r.status] [text(r.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "200 GET p /a")
}; FuseExpect::None);

// A restart on the same address keeps the socket: the port is the same and
// the restarted server answers.
run!(http_restart_same_address, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        body: "ok [req.path]",
        headers: [],
        status: u16:200
    };
    let mc = 10;
    let server = http::serve(#addr: "127.0.0.1:0", #max_connections: mc, #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(once(server))$;
    let r1 = http::request(client, "http://[once(addr)]/a")$;
    mc <- r1 ~ 20;
    let addr2 = skip(#n: 1, addr);
    let r2 = http::request(client, "http://[addr2]/b")$;
    "[once(addr) == addr2] [text(r2.body)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "true ok /b")
}; FuseExpect::None);

// A body over #max_body is answered 413 without reaching the handler.
run!(http_max_body, r#"{
    let handler = |req: http::Request| {
        body: "[req.path]",
        headers: [],
        status: u16:200
    };
    let server = http::serve(#addr: "127.0.0.1:0", #max_body: 4, #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(#method: `POST, #body: "hello", client, "http://[addr]/")$;
    r.status
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::U16(413)))
}; FuseExpect::Jit);

// Bytes that are not UTF-8 go out and come back as they are, both ways.
run!(http_raw_body, r#"{
    use sys::io::Read;
    let handler = |req: http::Request| {
        let sent = Read::read_all(req.body)$;
        sent ~ {body: buffer::concat([sent, sent]), headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let back = http::request(#method: `POST, #body: bytes:/+4=, client, "http://[addr]/")$;
    Read::read_all(back.body)$ == bytes:/+7/7g==
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

// rest::post sends JSON headers, the bearer and the body.
run!(http_rest_post, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let has = |name: string, value: string|
            array::len(array::filter(req.headers, |h: (string, string)| (h.0 == name) && (h.1 == value))) == 1;
        {
            body: "[req.method] [has("content-type", "application/json")] [has("authorization", "Bearer t")] [text(req.body)]",
            headers: [],
            status: u16:200
        }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::rest::post(#bearer: "t", #body: "x", client, "http://[addr]/")$;
    text(r.body)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "POST true true x")
}; FuseExpect::Jit);

// A cert that has not arrived is not a missing one: no server runs, plain
// or otherwise, until every argument holds a value.
run!(http_serve_waits_for_its_cert, r#"{
    let cert: [bytes, null] = never();
    let server = http::serve(
        #addr: "127.0.0.1:0",
        #cert: cert,
        #key: null,
        #handler: |req: http::Request| {body: "plain", headers: [], status: u16:200}
    );
    any(server ~ "started", sys::time::timer(duration:200.ms, false) ~ "waiting")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "waiting")
}; FuseExpect::None);

/// A server that slept and wakes with no address gives no handle: the old
/// one, aborted at the sleep, does not stand as its value.
#[tokio::test(flavor = "multi_thread")]
async fn http_serve_forgets_its_server_asleep() -> Result<()> {
    // CR claude for claude: [bug/low] This program puts the server's arm to sleep on
    // `sys::time::timer(duration:300.ms, false)` and wakes it on a second, independent
    // 600 ms timer. Neither comes from the event it must follow. When starting the
    // server and answering the first request take longer than 300 ms (a debug build
    // under the suite's load), the sleep aborts the request. The run then collects only
    // "-", and the test fails although nothing is wrong. If the two timers land in one
    // batch, the wake does not follow the sleep, and the claim goes untested. Derive
    // both from the program: drop the timers, bind the last select as `out`, and write
    // `n <- select out { "hello" => 1, "-" => 2, _ => never() }`. It still collects
    // ["hello", "-"]. probe:
    // design/review-2026-11-16/repro/tests-lib-b-b-http-sleep-timer-races.sh
    // (tests-lib-b-b-01)
    const CODE: &str = r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let n = 0;
    n <- sys::time::timer(duration:300.ms, false) ~ 1;
    n <- sys::time::timer(duration:600.ms, false) ~ 2;
    let addr = select n { 0 => "127.0.0.1:0", _ => never() };
    let handler = |req: http::Request| req ~ {body: "hello", headers: [], status: u16:200};
    let v = select n % 2 == 0 {
        true => http::server_addr(http::serve(#addr: addr, #handler: handler)$),
        false => "asleep"
    };
    let client = http::default_client(null)$;
    select v {
        "asleep" => "-",
        a => {
            let resp = http::request(#timeout: duration:200.ms, client, "http://[a]/");
            select resp { error as _ => "error", rs => text(rs.body) }
        }
    }
}"#;
    for mode in Mode::ALL {
        let got = collect(CODE, crate::TEST_REGISTER, mode, Collect::Settled).await?;
        let want: Vec<Value> =
            ["hello", "-"].into_iter().map(|s| Value::String(s.into())).collect();
        assert_eq!(got, want, "{mode:?}");
    }
    Ok(())
}

/// A connection that never sends a request gives its permit back at the
/// header read timeout: with one permit, a request after it is served.
#[tokio::test]
async fn http_silent_socket_releases_its_permit() -> Result<()> {
    const CODE: &str = r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| req ~ {body: "served", headers: [], status: u16:200};
    let server = http::serve(
        #addr: "127.0.0.1:0",
        #max_connections: 1,
        #header_timeout: duration:1.s,
        #handler: handler
    )$;
    let addr = http::server_addr(server);
    let silent = sys::tcp::connect(addr)$;
    let client = http::default_client(null)$;
    let later = sys::time::timer(duration:2.s, false);
    let resp = http::request(#timeout: duration:10.s, client, (later ~ silent) ~ "http://[addr]/");
    select resp { error as e => "[e]", r => text(r.body) }
}"#;
    // the modes wait out the timeout together
    let run = |mode| {
        let first = Collect::First(1);
        collect(CODE, crate::TEST_REGISTER, mode, first)
    };
    let [interp, jit, par, jit_par] = Mode::ALL;
    let (a, b, c, d) = tokio::join!(run(interp), run(jit), run(par), run(jit_par));
    for got in [a?, b?, c?, d?] {
        assert_eq!(got, [Value::String("served".into())]);
    }
    Ok(())
}

// A header the caller gives replaces rest's default of that name, whatever
// its case, rather than going out beside it.
run!(http_rest_caller_header_replaces_default, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let srv = http::serve(#addr: "127.0.0.1:0", #handler: |req: http::Request| {
        body: str::join(#sep: "|", array::map(array::filter(req.headers, |(k, _)| (k == "content-type") || (k == "accept")), |(k, v)| "[k]=[v]")),
        headers: [],
        status: u16:200
    })$;
    let addr = http::server_addr(srv);
    let client = http::default_client(addr)$;
    let r = http::rest::post(#headers: [("Content-Type", "application/merge-patch+json")], #body: "{}", client, "http://[addr]/x");
    text((r$).body)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "accept=application/json|content-type=application/merge-patch+json")
}; FuseExpect::Jit);

// A request's HTTPError names its cause, which reqwest's own message
// leaves out (http-sqlite-db1-03).
run!(http_error_names_its_cause, r#"{
    let c = http::default_client(null)$;
    let msg = |r: Any| select r { error as e => "[e]", _ => "answered" };
    let refused = msg(http::get(c, "http://127.0.0.1:1/x"));
    let relative = msg(http::get(c, "notaurl"));
    (str::contains(#part: "refused", refused), str::contains(#part: "relative URL without a base", relative))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[true, true]")
}; FuseExpect::Jit);

// A raising handler's 500 says nothing of the error: no payload, no source
// position, no program text.
run!(http_500_body_is_generic, r#"{
    let text = |b: http::Body| buffer::to_string_lossy(sys::io::Read::read_all(b)$);
    let handler = |req: http::Request| {
        let e: Result<string, `Internal(string)> = error(`Internal(req.path));
        { body: e?, headers: [], status: u16:200 }
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(client, "http://[addr]/raise")$;
    (a.status, text(a.body))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"[u16:500, "Internal Server Error"]"#)
}; FuseExpect::None);

// A reply's body that reads is sent as it is read, with no length
// declared, and the client reads it as a stream: here a line at a time.
run!(http_a_reply_streams_a_reader, r#"{
    let handler = |req: http::Request|
        req ~ {body: sys::io::cursor("one\ntwo\nthree\n"), headers: [], status: u16:200};
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(client, "http://[addr]/")$;
    let framing = array::filter(r.headers, |(k, _)| k == "transfer-encoding" || k == "content-length");
    let line = select sys::io::Lines::lines(r.body)$ { `Eof => never(), l => l };
    let lines: Array<string> = [];
    lines <- line ~ array::push(lines, line);
    select array::len(lines) { 3 => "[framing] [lines]", _ => never() }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"[("transfer-encoding", "chunked")] ["one", "two", "three"]"#)
}; FuseExpect::Jit);

// A reader written in Graphix is a reply's body: the handler's instance
// feeds it, three bytes a read, until the whole of it has been sent.
run!(http_a_reply_streams_a_reader_of_its_own, r#"{
    use sys::io::Read;
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let handler = |req: http::Request|
        req ~ {body: Slow(sys::io::cursor("read three bytes at a time")), headers: [], status: u16:200};
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(client, "http://[addr]/")$;
    buffer::to_string_lossy(Read::read_all(r.body)$)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "read three bytes at a time")
}; FuseExpect::None);

// A handler's instance is deleted once its streamed reply has been sent:
// its timer stops ticking, so the program goes idle and answers. One left
// running ticks forever and the program never answers.
run!(http_a_streamed_reply_lets_its_instance_go, r#"{
    let ticks = 0;
    let handler = |req: http::Request| {
        let t = sys::time::timer(req ~ duration:20.ms, true);
        ticks <- t ~ ticks + 1;
        req ~ {body: sys::io::cursor("a streamed reply"), headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(client, "http://[addr]/")$;
    let out = buffer::to_string_lossy(sys::io::Read::read_all(r.body)$);
    sys::time::after_idle(duration:300.ms, (out, ticks)).0
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "a streamed reply")
}; FuseExpect::None);

// A client's #max_body bounds a response's body: a read past it is an
// error, whether the server declares the body's length or sends it as it
// comes, and the response's head is answered all the same.
run!(http_client_max_body, r#"{
    use sys::io::Read;
    let handler = |req: http::Request| select req.path {
        "/chunked" => req ~ {body: sys::io::cursor("hello"), headers: [], status: u16:200},
        _ => req ~ {body: "hello", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let small = http::request(#max_body: 4, client, "http://[addr]/")$;
    let fits = http::request(#max_body: 5, client, "http://[addr]/")$;
    let chunked = http::request(#max_body: 4, client, "http://[addr]/chunked")$;
    let negative = http::request(#max_body: -1, client, "http://[addr]/");
    (
        small.status,
        Read::read_all_str(small.body),
        Read::read_all_str(fits.body),
        Read::read_all_str(chunked.body),
        negative
    )
}"#, prints(r#"[u16:200, error:["IOError", "InvalidInput", "read_all failed: body over #max_body (4 bytes)"], "hello", error:["IOError", "InvalidInput", "read_all failed: body over #max_body (4 bytes)"], error:["HTTPError", "max_body must be at least 0, got -1"]]"#); FuseExpect::Jit);

// `get` and the rest helpers pass `#max_body` to the request they make.
run!(http_get_and_rest_take_max_body, r#"{
    use sys::io::Read;
    let handler = |req: http::Request| req ~ {body: "hello", headers: [], status: u16:200};
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let url = "http://[addr]/";
    let over = |r: http::Response| select Read::read_all_str(r.body) {
        error as _ => "over",
        string as s => s
    };
    (
        over(http::get(#max_body: 4, client, url)$),
        over(http::get(client, url)$),
        over(http::rest::get(#max_body: 4, client, url)$),
        over(http::rest::post(#max_body: 4, #body: "x", client, url)$),
        over(http::rest::put(#max_body: 4, #body: "x", client, url)$),
        over(http::rest::delete(#max_body: 4, client, url)$),
        over(http::rest::patch(#max_body: 5, #body: "x", client, url)$)
    )
}"#, prints(r#"["over", "hello", "over", "over", "over", "over", "hello"]"#); FuseExpect::Jit);

// A body's text is `Read::read_all_str` of it, in a handler and in a
// client.
run!(http_read_all_str_is_a_bodys_text, r#"{
    use sys::io::Read;
    let handler = |req: http::Request| {
        let sent = Read::read_all_str(req.body)$;
        sent ~ {body: "you sent [sent]", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::request(#method: `POST, #body: "text", client, "http://[addr]/")$;
    Read::read_all_str(r.body)$
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "you sent text")
}; FuseExpect::Jit);

// A handler whose replies are readers of two types, one of them written
// in Graphix, sends each as it is: the body's type is a union, and the
// read that feeds it is dispatched over it.
run!(http_a_reply_of_two_reader_types, r#"{
    use sys::io::Read;
    let text = |b: http::Body| buffer::to_string_lossy(Read::read_all(b)$);
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let handler = |req: http::Request| select req.path {
        "/cursor" => req ~ {body: sys::io::cursor("from a cursor"), headers: [], status: u16:200},
        _ => req ~ {body: Slow(sys::io::cursor("from a reader of its own")), headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(client, "http://[addr]/cursor")$;
    let b = http::request(client, "http://[addr]/own")$;
    (text(a.body), text(b.body))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"["from a cursor", "from a reader of its own"]"#)
}; FuseExpect::None);

// A request's body that reads is sent as it is read, a stream of the
// runtime's and a reader written in Graphix alike.
run!(http_a_request_streams_its_body, r#"{
    use sys::io::Read;
    let text = |b: http::Body| buffer::to_string_lossy(Read::read_all(b)$);
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let handler = |req: http::Request| {
        let sent = text(req.body);
        let framing = array::filter(req.headers, |(k, _)| k == "transfer-encoding" || k == "content-length");
        sent ~ {body: "[array::len(framing)] [sent]", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let a = http::request(#method: `POST, #body: sys::io::cursor("a cursor"), client, "http://[addr]/")$;
    let b = http::request(#method: `POST, #body: Slow(sys::io::cursor("a reader of its own")), client, "http://[addr]/")$;
    (text(a.body), text(b.body))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"["1 a cursor", "1 a reader of its own"]"#)
}; FuseExpect::Jit);

// The typed readers take a body as they take any stream: one value from
// a request's, and a response's values in batches to its end.
run!(http_json_reads_a_body, r##"{
    type Item = {name: string, qty: i64};
    let handler = |req: http::Request| {
        let item: Item = json::read(req.body)$;
        let line = |i: i64| json::write_str({item with qty: item.qty + i})$;
        item ~ {body: str::join(#sep: "\n", array::init(3, line)), headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let r = http::rest::post(#body: r#"{"name": "bolt", "qty": 4}"#, client, "http://[addr]/")$;
    let batch: [`Eof, Array<Item>] = json::read_many(r.body)$;
    select batch { `Eof => never(), items => array::map(items, |i: Item| i.qty) }
}"##, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:4, i64:5, i64:6]")
}; FuseExpect::Jit);

// A request body that declares no length reaches the handler, and a read
// of it past #max_body is the handler's error to answer.
run!(http_a_stream_past_max_body_is_a_read_error, r#"{
    use sys::io::Read;
    let handler = |req: http::Request| select Read::read_all(req.body) {
        error as e => e ~ {body: "refused", headers: [], status: u16:413},
        bytes as b => b ~ {body: "read", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #max_body: 4, #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let fits = http::request(#method: `POST, #body: sys::io::cursor("four"), client, "http://[addr]/")$;
    let over = http::request(#method: `POST, #body: sys::io::cursor("hello"), client, "http://[addr]/")$;
    (fits.status, over.status)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[u16:200, u16:413]")
}; FuseExpect::Jit);

// rest::post, put and patch take bytes and any Read stream as #body,
// keeping the default JSON headers.
run!(http_rest_accepts_bytes_and_streams, r##"{
    use sys::io::Read;
    let text = |b: http::Body| Read::read_all_str(b)$;
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let handler = |req: http::Request| {
        let sent = text(req.body);
        let ct = select array::find(req.headers, |(k, _)| k == "content-type") {
            (_, v) => v,
            null => ""
        };
        sent ~ {body: "[req.method] [ct] [sent]", headers: [], status: u16:200}
    };
    let server = http::serve(#addr: "127.0.0.1:0", #handler: handler)$;
    let addr = http::server_addr(server);
    let client = http::default_client(server)$;
    let url = "http://[addr]/";
    let a = http::rest::post(#body: json::write_bytes({a: 1})$, client, url)$;
    let b = http::rest::put(#body: sys::io::cursor(r#"{"b":2}"#), client, url)$;
    let c = http::rest::patch(#body: Slow(sys::io::cursor(r#"{"c":3}"#)), client, url)$;
    (text(a.body), text(b.body), text(c.body))
}"##, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"["POST application/json {\"a\":1}", "PUT application/json {\"b\":2}", "PATCH application/json {\"c\":3}"]"#)
}; FuseExpect::Jit);
