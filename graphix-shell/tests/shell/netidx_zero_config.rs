//! A `netidx:` script with no netidx config file falls back to the
//! machine-local resolver, whose lookup blocks on a runtime of its own,
//! and so must run off the shell's.

use super::common;
use std::{
    net::TcpListener,
    process::{Command, Stdio},
};

#[test]
fn netidx_script_loads_without_a_config_file() {
    let home = tempfile::tempdir().expect("tempdir");
    // a bound port reads as a running local resolver: no daemon starts
    let resolver = TcpListener::bind("127.0.0.1:0").expect("bind");
    let port = resolver.local_addr().expect("local addr").port();
    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .args(["--no-cache", "--resolve-timeout", "1", "netidx:/graphix-test/none"])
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
