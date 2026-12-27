use super::*;
use compact_str::format_compact;

struct Naked<'a>(&'a Value);
impl fmt::Display for Naked<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt_naked(f, self.0)
    }
}

#[test]
fn printed_error_preserves_brackets() {
    let value = Value::Error(Value::from("a[b]").into());
    let text = format_compact!("{}", Naked(&value));
    assert_eq!(text, r#"error:"a[b]""#);
    let values = Value::Array([value, Value::from("a[b]")].into());
    assert_eq!(format_compact!("{}", Naked(&values)), r#"[error:"a[b]", "a\[b\]"]"#);
}

#[test]
fn deep_value_prints_iteratively() {
    let mut v = Value::I64(0);
    for i in 0..100_000i64 {
        v = Value::Array([Value::I64(i), v].into_iter().collect());
    }
    let s = format_compact!("{}", Naked(&v));
    assert!(s.starts_with("[99999, [99998, "));
    let head = s.trim_end_matches(']');
    assert!(head.ends_with("[0, 0") && s.len() - head.len() == 100_000);
}

// Typed printing grows the stack as the value's depth needs and
// checks each level once: deep and wide values both print.
#[test]
fn deep_typed_value_prints() {
    use crate::{TypArc, expr::ModPath, expr::parser::parse_type, typ::Type};
    use triomphe::Arc;
    let env = Env::default();
    let mut v = Value::I64(0);
    let mut typ = Type::Primitive(netidx_value::Typ::I64.into());
    for _ in 0..1000 {
        v = Value::Array([v].into_iter().collect());
        typ = Type::Array(TypArc::new(typ));
    }
    assert!(typ.is_a(&env, &v));
    let s = format_compact!("{}", TVal { env: &env, typ: &typ, v: &v });
    assert!(s.starts_with("[[[") && s.ends_with("]]]"), "{}", &s[s.len() - 20..]);
    assert!(s.contains("0]]"), "{}", &s[s.len() - 40..]);
    // a recursive union: each level picks its member by shape
    let mut env = Env::default();
    env.deftype(
        &ModPath::root(),
        "L",
        Arc::from_iter([]),
        &crate::expr::TypeDefBody::Alias(parse_type("[`Cons(i64, L), `Nil]").unwrap()),
        true,
        None,
        Default::default(),
        Default::default(),
        Arc::new(Default::default()),
    )
    .unwrap();
    let typ = parse_type("L").unwrap().scope_refs(&ModPath::root());
    let mut v = rep::make_variant("Nil".into(), []);
    for i in 0..200_000i64 {
        v = rep::make_variant("Cons".into(), [Value::I64(i), v]);
    }
    let s = format_compact!("{}", TVal { env: &env, typ: &typ, v: &v });
    assert!(s.starts_with("`Cons(199999, "));
    let head = s.trim_end_matches(')');
    assert!(head.ends_with("`Nil") && s.len() - head.len() == 200_000);
}

#[test]
fn abstract_payload_prints_in_composite_context() {
    use crate::typ::AbstractId;
    use arcstr::literal;
    let id = AbstractId::declared(
        &crate::expr::ModPath::root(),
        "Box",
        Default::default(),
        &Default::default(),
        None,
    );
    let env = Env::default();
    let v_str = abstract_value::wrap(
        id,
        literal!("Box"),
        crate::TypSlice::from_iter([]),
        Value::from("hello"),
    );
    let v_num = abstract_value::wrap(
        id,
        literal!("Box"),
        crate::TypSlice::from_iter([]),
        Value::U32(7),
    );
    assert_eq!(format_compact!("{}", Naked(&v_str)), r#"Box("hello")"#);
    assert_eq!(
        format_compact!("{}", TVal { env: &env, typ: &Type::Any, v: &v_str }),
        r#"Box("hello")"#
    );
    assert_eq!(
        format_compact!("{:?}", abstract_value::get(&v_str).unwrap()),
        r#"Box("hello")"#
    );
    assert_eq!(format_compact!("{}", Naked(&v_num)), "Box(u32:7)");
    assert_eq!(
        format_compact!("{}", TVal { env: &env, typ: &Type::Any, v: &v_num }),
        "Box(u32:7)"
    );
    // deep nested abstract values format iteratively without stack growth
    let mut deep = Value::from("leaf");
    for _ in 0..20_000 {
        deep = abstract_value::wrap(
            id,
            literal!("Box"),
            crate::TypSlice::from_iter([]),
            deep,
        );
    }
    let s = format_compact!("{}", Naked(&deep));
    let head = s.trim_end_matches(')');
    assert!(
        s.starts_with("Box(Box(")
            && head.ends_with(r#"Box("leaf""#)
            && s.len() - head.len() == 20_000
    );
}

#[test]
fn naked_prefix_caps() {
    let mut v = Value::I64(0);
    for i in 0..1000i64 {
        v = Value::Array([Value::I64(i), v].into_iter().collect());
    }
    let s = format_compact!("{}", NakedPrefix(&v));
    assert!(s.ends_with("…"));
    assert!(s.len() < 1024);
}

#[test]
fn naked_prefix_is_bounded() {
    let wide = Value::Array((0..100_000).map(Value::I64).collect());
    let s = NakedPrefix(&wide).to_string();
    assert!(s.starts_with("[0, 1, 2") && s.ends_with("…") && s.len() < 1024, "{s}");
    let long = Value::String("x".repeat(100_000).into());
    let s = NakedPrefix(&long).to_string();
    assert!(s.len() < MAX_LEAF + 16 && s.ends_with("…"), "{s}");
    let m: netidx_value::Map =
        [(Value::I64(1), Value::from("a")), (Value::I64(2), wide.clone())]
            .into_iter()
            .collect();
    let v = Value::Array([Value::Map(m), Value::Null].into_iter().collect());
    let mut whole = String::new();
    fmt_naked(&mut whole, &v).unwrap();
    assert!(
        whole.starts_with(r#"[{1 => "a", 2 => [0, 1, "#)
            && whole.ends_with("99999]}, null]")
    );
}

#[test]
fn naked_capped_and_prefix_truncate_nested_bytes_and_quoted_strings() {
    let big_bytes =
        Value::Bytes(bytes::Bytes::from(vec![0xabu8; 10 * 1024 * 1024]).into());
    let big_quoted = Value::String(arcstr::ArcStr::from(r#"a"b[c]"#.repeat(1_500_000)));
    let nested_bytes = Value::Array([Value::I64(1), big_bytes].into());
    let nested_quoted = Value::Array([Value::I64(2), big_quoted].into());

    let t0 = std::time::Instant::now();
    let mut out_bytes = String::new();
    super::Naked(&nested_bytes).fmt_capped(&mut out_bytes, 256).unwrap();
    let mut out_str = String::new();
    super::Naked(&nested_quoted).fmt_capped(&mut out_str, 256).unwrap();
    let pref_bytes = NakedPrefix(&nested_bytes).to_string();
    let pref_str = NakedPrefix(&nested_quoted).to_string();
    assert!(t0.elapsed() < std::time::Duration::from_secs(1));

    assert!(
        out_bytes.starts_with("[1, bytes:") && out_bytes.contains('…'),
        "{out_bytes}"
    );
    assert!(out_bytes.len() < 512, "len={}", out_bytes.len());
    assert!(
        out_str.starts_with(r#"[2, "a\"b\[c\]"#) && out_str.contains('…'),
        "{out_str}"
    );
    assert!(out_str.len() < 768, "len={}", out_str.len());
    assert!(pref_bytes.starts_with("[1, ") && pref_bytes.contains('…'), "{pref_bytes}");
    assert!(pref_bytes.len() < 512, "len={}", pref_bytes.len());
    assert!(pref_str.starts_with("[2, ") && pref_str.contains('…'), "{pref_str}");
    assert!(pref_str.len() < 512, "len={}", pref_str.len());
}
