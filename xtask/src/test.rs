use super::{has_target_selector, is_lib_artifact};
use serde_json::json;

#[test]
fn target_selector_detection() {
    let s = |xs: &[&str]| xs.iter().map(|s| (*s).to_string()).collect::<Vec<_>>();
    assert!(!has_target_selector(&s(&[])));
    assert!(!has_target_selector(&s(&["-p", "graphix-types", "--features", "foo"])));
    for args in [
        &["--lib"][..],
        &["--bins"][..],
        &["--bin", "graphix"][..],
        &["--bin=graphix"][..],
        &["--test", "shared"][..],
        &["--test=shared"][..],
        &["--tests"][..],
        &["--examples"][..],
        &["--example", "gxfmt"][..],
        &["--example=gxfmt"][..],
        &["--benches"][..],
        &["--bench", "foo"][..],
        &["--bench=foo"][..],
        &["--all-targets"][..],
        &["--doc"][..],
    ] {
        assert!(has_target_selector(&s(args)), "expected selector in {args:?}");
    }
}

#[test]
fn lib_artifact_detection() {
    assert!(is_lib_artifact(&json!({"target": {"kind": ["lib"]}})));
    assert!(is_lib_artifact(&json!({"target": {"kind": ["proc-macro"]}})));
    assert!(is_lib_artifact(&json!({"target": {"kind": ["rlib"]}})));
    assert!(!is_lib_artifact(&json!({"target": {"kind": ["bin"]}})));
    assert!(!is_lib_artifact(&json!({"target": {"kind": ["test"]}})));
}
