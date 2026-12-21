use super::*;

#[test]
fn round_trip() {
    let c = CallSpec {
        handler: "m0::handler".into(),
        epochs: vec![
            vec![("cx0".into(), Lit::I64(7)), ("cx1".into(), Lit::Bool(true))],
            vec![("cx0".into(), Lit::I64(-9)), ("cx1".into(), Lit::Bool(false))],
        ],
    };
    let body = "{ m0::observe }\n// file-v1: m0.gx\nlet observe = 0";
    let text = c.render(body);
    let (c2, body2) = CallSpec::parse(&text).expect("parse");
    assert_eq!(c2.as_ref(), Some(&c));
    assert_eq!(body2.trim(), body);
    let d = c.decls();
    assert!(d.contains("let mut cx0: i64 = i64:0;"));
    assert!(d.contains("let mut cx1: bool = false;"));
    assert!(d.contains("let cdrv = m0::handler(skip(#n: 1, cx0), skip(#n: 1, cx1));"));
}

#[test]
fn no_header_passes_through() {
    let (c, body) = CallSpec::parse("{ 1 + 1 }").expect("parse");
    assert!(c.is_none());
    assert_eq!(body, "{ 1 + 1 }");
}

#[test]
fn header_below_schedule_line_is_found() {
    let text = "// schedule-v1: cap=64 events=512; in0=i64:1\n\
                // callable-v1: handler=m0::h; cx0=i64:2\n\
                { m0::observe }";
    let (c, body) = CallSpec::parse(text).expect("parse");
    assert!(c.is_some());
    assert!(body.contains("schedule-v1"), "schedule line must survive: {body}");
    assert!(!body.contains("callable-v1"));
}

#[test]
fn mismatched_epoch_args_refused() {
    let text = "// callable-v1: handler=m0::h; cx0=i64:1; cx1=i64:2\n{ 0 }";
    assert!(CallSpec::parse(text).is_err());
}
