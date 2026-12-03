//! With no netidx config file, `graphix` defaults to `NetConfig::Internal`
//! instead of touching the shared machine-local resolver port. Passing
//! `--local-resolver` opts into the machine-local resolver explicitly,
//! whose lookup blocks on a runtime of its own and so must run off the
//! shell's.

use super::common;
use std::{
    io::ErrorKind,
    net::TcpListener,
    process::{Command, Stdio},
};

#[test]
fn netidx_script_with_local_resolver_loads_without_a_config_file() {
    let home = tempfile::tempdir().expect("tempdir");
    // a bound port reads as a running local resolver: no daemon starts
    let resolver = TcpListener::bind("127.0.0.1:0").expect("bind");
    let port = resolver.local_addr().expect("local addr").port();
    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .args([
            "--no-cache",
            "--local-resolver",
            "--resolve-timeout",
            "1",
            "netidx:/graphix-test/none",
        ])
        .env_remove("NETIDX_CFG")
        .env("HOME", home.path())
        .env("XDG_CONFIG_HOME", home.path())
        .env("XDG_CACHE_HOME", home.path().join("cache"))
        .env("XDG_DATA_HOME", home.path().join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .env("NETIDX_LOCAL_ONLY_RESOLVER_PORT", port.to_string())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run graphix");
    let out = common::within_deadline(child);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "expected resolve timeout failure: {stderr}");
    assert!(!stderr.contains("panicked"), "{stderr}");
    let lower = stderr.to_lowercase();
    assert!(
        lower.contains("timeout") || lower.contains("timed out"),
        "expected resolve timeout error in stderr:\n{stderr}"
    );
}

#[test]
fn netidx_script_without_config_or_local_resolver_is_refused() {
    let home = tempfile::tempdir().expect("tempdir");
    let resolver = TcpListener::bind("127.0.0.1:0").expect("bind");
    resolver.set_nonblocking(true).expect("nonblocking");
    let port = resolver.local_addr().expect("local addr").port();
    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .args(["--no-cache", "netidx:/graphix-test/none"])
        .env_remove("NETIDX_CFG")
        .env("HOME", home.path())
        .env("XDG_CONFIG_HOME", home.path())
        .env("XDG_CACHE_HOME", home.path().join("cache"))
        .env("XDG_DATA_HOME", home.path().join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .env("NETIDX_LOCAL_ONLY_RESOLVER_PORT", port.to_string())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run graphix");
    let out = common::within_deadline(child);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "expected refusal without config");
    assert!(
        stderr.contains("--local-resolver"),
        "expected error to mention --local-resolver:\n{stderr}"
    );
    assert!(
        matches!(resolver.accept(), Err(e) if e.kind() == ErrorKind::WouldBlock),
        "graphix must not connect to the shared local resolver by default"
    );
}

#[test]
fn script_without_config_defaults_to_internal_netidx() {
    let home = tempfile::tempdir().expect("tempdir");
    let script = home.path().join("net.gx");
    std::fs::write(
        &script,
        r#"let _ = sys::net::publish("/internal/x", "ok");
let v: Result<string, [`SubscribeError(string), `InvalidCast(string)]> = sys::net::subscribe("/internal/x");
let got = select v { string as s => s, error as _ => never() };
println(got);
sys::exit(got ~ 0)
"#,
    )
    .expect("write script");
    let resolver = TcpListener::bind("127.0.0.1:0").expect("bind");
    resolver.set_nonblocking(true).expect("nonblocking");
    let port = resolver.local_addr().expect("local addr").port();
    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .args(["--no-cache"])
        .arg(&script)
        .env_remove("NETIDX_CFG")
        .env("HOME", home.path())
        .env("XDG_CONFIG_HOME", home.path())
        .env("XDG_CACHE_HOME", home.path().join("cache"))
        .env("XDG_DATA_HOME", home.path().join("data"))
        .env("TMPDIR", home.path())
        .env_remove("GRAPHIX_MODPATH")
        .env("NETIDX_LOCAL_ONLY_RESOLVER_PORT", port.to_string())
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run graphix");
    let out = common::within_deadline(child);
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "expected internal netidx to succeed:\n{stderr}");
    assert_eq!(stdout.trim(), "ok");
    assert!(
        matches!(resolver.accept(), Err(e) if e.kind() == ErrorKind::WouldBlock),
        "graphix must not connect to the shared local resolver by default"
    );
}
