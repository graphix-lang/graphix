use super::*;

#[test]
fn round_trip() {
    let s = Schedule {
        epochs: vec![
            vec![("in0".into(), Lit::I64(3)), ("in1".into(), Lit::F64(1.5))],
            vec![("in0".into(), Lit::I64(-4))],
            vec![("in1".into(), Lit::F64(f64::NAN)), ("in2".into(), Lit::Bool(true))],
        ],
        max_cycles: 32,
        max_events: 256,
    };
    let body = "{ let acc = 0; acc <- in0 ~ (acc + in0); acc }";
    let text = s.render(body);
    let (s2, body2) = Schedule::parse(&text).expect("parse");
    assert_eq!(body2.trim(), body);
    assert_eq!(s2.max_cycles, 32);
    assert_eq!(s2.max_events, 256);
    assert_eq!(s2.epochs.len(), 3);
    // NaN != NaN under IEEE; compare rendered forms instead.
    assert_eq!(s.render(body), s2.render(&body2));
}

#[test]
fn other_header_lines_survive_either_order() {
    let callable = "// callable-v1: handler=m0::h; cx0=i64:2";
    let schedule = "// schedule-v1: cap=64 events=512; in0=i64:1";
    for text in [
        format!("{callable}\n{schedule}\n{{ m0::observe }}"),
        format!("{schedule}\n{callable}\n{{ m0::observe }}"),
    ] {
        let (s, body) = Schedule::parse(&text).expect("parse");
        assert_eq!(s.epochs.len(), 1);
        assert!(body.contains(callable), "the callable line is kept: {body}");
        let (c, body) = crate::callable::CallSpec::parse(&body).expect("parse");
        assert!(c.is_some(), "{text}");
        assert_eq!(body.trim(), "{ m0::observe }");
    }
}

#[test]
fn headerless_is_empty() {
    let text = "{ let x = i64:5; x * i64:3 }";
    let (s, body) = Schedule::parse(text).expect("parse");
    assert!(s.is_empty());
    assert_eq!(body, text);
    assert_eq!(s.render(&body), text);
    // Leading ordinary comments are NOT headers.
    let with_comment = "// minimized:\n{ i64:1 }";
    let (s, body) = Schedule::parse(with_comment).expect("parse");
    assert!(s.is_empty());
    assert_eq!(body, with_comment);
}

#[test]
fn decls_follow_first_appearance() {
    let (s, _) = Schedule::parse(
        "// schedule-v1: cap=8 events=64; b=f64:2.5 a=i64:1; a=i64:2\nbody",
    )
    .expect("parse");
    let d = s.decls();
    assert_eq!(
        d,
        "let mut b: f64 = f64:0.0;\nb <- never(f64:0.0);\n\
         let mut a: i64 = i64:0;\na <- never(i64:0);\n"
    );
}

#[test]
fn rejects() {
    assert!(Schedule::parse("// schedule-v1: cap=8; \nbody").is_err());
    assert!(Schedule::parse("// schedule-v1: cap=8 events=1; in0=q:1\nbody").is_err());
    assert!(
        Schedule::parse("// schedule-v1: cap=8 events=1; in0=i64:1; in0=f64:1\nbody")
            .is_err()
    );
    assert!(Schedule::parse("// schedule-v1: zap=8\nbody").is_err());
}
