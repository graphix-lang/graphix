//! A builtin whose `eval` gave no value over arguments that do not
//! change stands bottom: the node-walk does not evaluate it again, and
//! it logs once.

use super::common;
use common::graphix;

/// An `encode` that fails over args that fire only at init, beside a
/// counter that keeps its statement updating.
const PROGRAM: &str = r#"
let pad = u64:100000000000;
let mut ep = 0;
ep <- select ep { n if n < 20 => n + 1, _ => never() };
let t = (ep, buffer::encode([`Pad(pad)]));
sys::exit(select ep { 20 => 0, _ => never() })
"#;

#[test]
fn a_standing_failure_logs_once() {
    let dir = tempfile::tempdir().expect("tempdir");
    let args = &["--no-cache", "--no-fusion"];
    let ran = graphix(dir.path(), PROGRAM, args, &[("RUST_LOG", "error")]);
    assert!(ran.status.success(), "graphix failed: {}", ran.stderr);
    assert_eq!(ran.log.matches("buffer::encode").count(), 1);
}

/// A failing builtin is reported on stderr, in either engine.
#[test]
fn a_failing_builtin_is_reported() {
    let program = "let pad = u64:100000000000;\nlet r = buffer::encode([`Pad(pad)]);\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0))\n";
    for args in [&["--no-cache"][..], &["--no-cache", "--no-fusion"]] {
        let dir = tempfile::tempdir().expect("tempdir");
        let ran = graphix(dir.path(), program, args, &[]);
        assert!(ran.stderr.contains("buffer::encode:"), "{args:?}: {}", ran.stderr);
    }
}
