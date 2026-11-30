use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is},
};
use netidx::subscriber::Value;

// TLS round-trip: connect + accept, then write/read through upgraded
// streams.
run!(tls_round_trip, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    use sys::io::{{Read, Write}};
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let server_tcp: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{ server_tcp <- c; never() }})?;
    let addr = sys::tcp::server_addr(srv);
    let client_tcp = sys::tcp::connect(addr)?;
    let server = sys::tls::accept(#cert: cert, #key: key, server_tcp)?;
    let client = sys::tls::connect(#ca_cert: ca, "127.0.0.1", client_tcp)?;
    Write::write_exact(client ~ server, buffer::from_string("hello tls"))?;
    select Read::read(server ~ client, u64:1024)? {{ `Eof => "<eof>", b => buffer::to_string(b)? }}
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello tls")
}; FuseExpect::Jit);

// Trait dispatch over a union of two Rust-backed abstract types: each
// member's tag test answers by its registered wrapper UUID.
run!(socket_union_dispatch, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    use sys::io::{{Read, Write}};
    use sys::tcp::Socket;
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let server_tcp: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{ server_tcp <- c; never() }})?;
    let addr = sys::tcp::server_addr(srv);
    let client_tcp = sys::tcp::connect(addr)?;
    let server = sys::tls::accept(#cert: cert, #key: key, server_tcp)?;
    let client = sys::tls::connect(#ca_cert: ca, "127.0.0.1", client_tcp)?;
    let either: [sys::tcp::TcpStream, sys::tls::TlsStream] = client;
    str::len(Socket::peer_addr(server ~ either)?) > 0
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A client that never speaks connects first; the handshakes run at once,
// so client 2's completes while the silent one is still pending.
// CR claude for claude: [test-gap/low] This test and `tls_stream_before_cert` order
// their two events by a 200 ms timer racing the other side's async work: here `silent`
// must connect before `c2`, there both streams must arrive before the certificates.
// Under the gate's load the race can go the other way (and `timer ~ addr` pays at
// `addr`'s arrival, issuing both connects in one cycle), and the test then passes
// without exercising what it is for. Derive each order from the earlier event:
// `sys::tcp::connect(silent ~ addr)` here; in `tls_stream_before_cert`, gate `cert` and
// `ca` on a binding written from the accepted streams (`go <- (server_tcp, client_tcp)
// ~ true`) instead of `late`. Found by reading; not run. (tests-lib-b-a-04)
run!(tls_accept_silent_client, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{
        sys::tls::accept(#cert: cert, #key: key, c);
        never()
    }})?;
    let addr = sys::tcp::server_addr(srv);
    let silent = sys::tcp::connect(addr)?;
    let c2 = sys::tcp::connect(sys::time::timer(duration:200.ms, false) ~ addr)?;
    let client = sys::tls::connect(#ca_cert: ca, "127.0.0.1", c2)?;
    client ~ true
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A new certificate, key or CA applies to later streams: it starts no
// handshake on a stream already upgraded, so each side answers once.
run!(tls_config_update_no_rehandshake, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let ca = sys::fs::read_all_bin("{cd}/ca.pem")$;
    let server_tcp: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{ server_tcp <- c; never() }})?;
    let addr = sys::tcp::server_addr(srv);
    let client_tcp = sys::tcp::connect(addr)?;
    let server = sys::tls::accept(#cert: cert, #key: key, server_tcp);
    let client = sys::tls::connect(#ca_cert: ca, "127.0.0.1", client_tcp);
    cert <- client ~ cert;
    ca <- server ~ ca;
    let settled = sys::time::after_idle(duration:300.ms, (count(server), count(client)));
    settled ~ [count(server), count(client)]
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a.len() == 2 && a[0] == Value::I64(1) && a[1] == Value::I64(1))
}; FuseExpect::Jit);

// The streams arrive before the certificates: each handshake starts when
// its site first holds everything, not only at the stream's own fire.
run!(tls_stream_before_cert, { let cd = crate::lib_tests::cert_dir(); format!(r#"{{
    let late = sys::time::timer(duration:200.ms, false);
    let cert = late ~ sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let ca = late ~ sys::fs::read_all_bin("{cd}/ca.pem")$;
    let server_tcp: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{ server_tcp <- c; never() }})?;
    let addr = sys::tcp::server_addr(srv);
    let client_tcp = sys::tcp::connect(addr)?;
    let server = sys::tls::accept(#cert: cert, #key: key, server_tcp)?;
    let client = sys::tls::connect(#ca_cert: ca, "127.0.0.1", client_tcp)?;
    (server, client) ~ true
}}"#) }, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A #ca_cert holding no certificate is refused, never an empty trust
// store every handshake then fails against (x-security-07).
run!(tls_connect_refuses_a_ca_without_certificate, r#"{
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| c ~ never())?;
    let client_tcp = sys::tcp::connect(sys::tcp::server_addr(srv))?;
    let ca = buffer::from_string("this is not a certificate");
    let c = sys::tls::connect(#ca_cert: ca, "127.0.0.1", client_tcp);
    select c { error as e => "[e]", _ => "connected" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == "error:`TLSError(\"invalid ca_cert PEM: no certificate in it\")")
}; FuseExpect::Jit);

/// A client that never speaks fails its server's handshake at the timeout
/// rather than holding the socket until it hangs up.
#[tokio::test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
async fn tls_accept_times_out() -> Result<()> {
    use graphix_package_core::testing::{Collect, Mode, collect};
    let cd = crate::lib_tests::cert_dir();
    let code = format!(
        r#"{{
    let cert = sys::fs::read_all_bin("{cd}/server.pem")$;
    let key = sys::fs::read_all_bin("{cd}/server.key")$;
    let shaken = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| {{
        shaken <- sys::tls::accept(#cert: cert, #key: key, c);
        never()
    }})?;
    let silent = sys::tcp::connect(sys::tcp::server_addr(srv))?;
    shaken
}}"#
    );
    // the modes wait out the timeout together
    let run = |mode| {
        let first = Collect::First(1);
        collect(&code, &crate::TEST_REGISTER, mode, first)
    };
    let [interp, jit, par, jit_par] = Mode::ALL;
    let got = tokio::try_join!(run(interp), run(jit), run(par), run(jit_par))?;
    for (mode, v) in Mode::ALL.into_iter().zip([got.0, got.1, got.2, got.3]) {
        assert_eq!(
            v[0].to_string(),
            r#"error:["TLSError", "TLS handshake timed out after 120s"]"#,
            "{mode:?}"
        );
    }
    Ok(())
}

run!(tls_upgrade_after_lines, r#"{
    use sys::io::{Read, Write, Lines, Close};
    let server: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| { server <- c; never() })?;
    let address = sys::tcp::server_addr(srv);
    let client = sys::tcp::connect(address)?;
    let greeted = Write::write_exact(server, buffer::from_string("STARTTLS\n"))?;
    let line = select Lines::lines(client)? { `Eof => never(), l => l };
    let upgrade = sys::tls::connect(#ca_cert:null, "localhost", line ~ client);
    let hello = Read::read(greeted ~ server, u64:4096)?;
    Close::close(hello ~ server)?;
    upgrade ~ (is_err(upgrade) && select hello { `Eof => false, b => buffer::len(b) > u64:0 })
}"#, is(Value::Bool(true)); FuseExpect::Jit);
