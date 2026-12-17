use super::*;

#[test]
fn no_marker_roundtrip() {
    let (main, files) = split("{ 1 + 1 }").unwrap();
    assert_eq!(main, "{ 1 + 1 }");
    assert!(files.is_empty());
}

#[test]
fn split_render_roundtrip() {
    let body = "m0::f(i64:2)";
    let files = vec![
        ("m0.gxi".to_string(), "val f: fn(x: i64) -> i64;".to_string()),
        ("m0.gx".to_string(), "let f = |x: i64| -> i64 x + i64:1".to_string()),
    ];
    let text = render(body, &files);
    let (main, parsed) = split(&text).unwrap();
    assert_eq!(main.trim_end(), body);
    assert_eq!(parsed, files);
    assert_eq!(mod_decls(&parsed), "mod m0;\n");
}

#[test]
fn malformed_names_reject() {
    for bad in [
        "// file-v1: nope.txt\nx",
        "// file-v1: 0m.gx\nx",
        "// file-v1: \nx",
        "i64:1\n// file-v1: test.gx\nlet result = i64:2",
        "i64:1\n// file-v1: test.gxi\nval result: i64;",
        "i64:1\n// file-v1: inputs.gx\nlet in0 = i64:2",
    ] {
        assert!(split(bad).is_err(), "{bad}");
    }
}
