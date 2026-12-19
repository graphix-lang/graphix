use super::*;
use crate::expr::ExprKind;
use arcstr::literal;
use netidx_value::Typ;

fn parse_pat(pat: &str) -> StructurePattern {
    let src = format!("select x {{ {pat} => 0 }}");
    let e = parser::parse_one(&src).expect("parse select");
    let ExprKind::Select(s) = &e.kind else { panic!("expected select") };
    s.arms[0].0.structure_predicate.clone()
}

#[test]
fn or_slice_collection_view_unions_both_orders() {
    let env = Env::default();
    let elem = Type::TVar(TVar::empty_named(literal!("a")));
    let ctor = Type::App(
        TypArc::new(Type::TVar(TVar::empty_named(literal!("c")))),
        TypArc::new(elem.clone()),
    );
    let arr = Type::Array(TypArc::new(elem.clone()));
    let lst = Type::List(TypArc::new(elem));

    let arr_first = parse_pat("[h, t..] | [<h, t..>]");
    let v1 = arr_first.collection_view(&env, &ctor).expect("view arr first");
    assert!(matches!(&v1, Type::Set(ms) if ms.len() == 2));
    let Type::Set(ms1) = &v1 else { unreachable!() };
    assert!(ms1.iter().any(|m| strictly_identical(m, &arr)));
    assert!(ms1.iter().any(|m| strictly_identical(m, &lst)));

    let lst_first = parse_pat("[<h, t..>] | [h, t..]");
    let v2 = lst_first.collection_view(&env, &ctor).expect("view list first");
    assert!(matches!(&v2, Type::Set(ms) if ms.len() == 2));
    let Type::Set(ms2) = &v2 else { unreachable!() };
    assert!(ms2.iter().any(|m| strictly_identical(m, &arr)));
    assert!(ms2.iter().any(|m| strictly_identical(m, &lst)));

    let same = parse_pat("[1] | [2]");
    let v3 = same.collection_view(&env, &ctor).expect("view same");
    assert!(strictly_identical(&v3, &arr));
}

#[test]
fn complete_slice_reads_applied_constructor_elem() {
    let env = Env::default();
    let i64_t = Type::Primitive(Typ::I64.into());
    let st = Type::Struct(TypSlice::from_iter([
        (literal!("a"), i64_t.clone(), WrittenAt::NOWHERE),
        (literal!("b"), i64_t.clone(), WrittenAt::NOWHERE),
    ]));
    let open_ctor = Type::App(
        TypArc::new(Type::TVar(TVar::empty_named(literal!("c")))),
        TypArc::new(st.clone()),
    );
    let scope = ModPath::root();

    let arr_pat = parse_pat("[{a, ..}, ..]");
    let ptype = arr_pat.infer_type_predicate(&env, &scope).unwrap();
    let completed = arr_pat
        .complete_type_predicate(&env, &ptype, &open_ctor)
        .unwrap()
        .expect("array slice completed over open constructor");
    let Type::Array(el) = &completed else { panic!("expected Array, got {completed}") };
    let Type::Set(parts) = el.as_ref() else { panic!("expected Set, got {el}") };
    let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
    assert_eq!(fs.len(), 2);
    assert_eq!(fs[0].0, "a");
    assert_eq!(fs[1].0, "b");

    let list_pat = parse_pat("[<{a, ..}, ..>]");
    let ptype = list_pat.infer_type_predicate(&env, &scope).unwrap();
    let completed = list_pat
        .complete_type_predicate(&env, &ptype, &open_ctor)
        .unwrap()
        .expect("list slice completed over open constructor");
    let Type::List(el) = &completed else { panic!("expected List, got {completed}") };
    let Type::Set(parts) = el.as_ref() else { panic!("expected Set, got {el}") };
    let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
    assert_eq!(fs.len(), 2);

    let tup_pat = parse_pat("([{a, ..}, ..], _)");
    let tup_scrut = Type::Tuple(TypSlice::from_iter([open_ctor, i64_t]));
    let ptype = tup_pat.infer_type_predicate(&env, &scope).unwrap();
    let completed = tup_pat
        .complete_type_predicate(&env, &ptype, &tup_scrut)
        .unwrap()
        .expect("tuple-nested slice completed over open constructor");
    let Type::Tuple(ts) = &completed else { panic!("expected Tuple") };
    let Type::Array(el) = &ts[0] else { panic!("expected Array") };
    let Type::Set(parts) = el.as_ref() else { panic!("expected Set") };
    let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
    assert_eq!(fs.len(), 2);

    let filled_list =
        Type::App(TypArc::new(Type::List(TypArc::new(Type::Hole))), TypArc::new(st));
    let ptype = arr_pat.infer_type_predicate(&env, &scope).unwrap();
    assert!(
        arr_pat.complete_type_predicate(&env, &ptype, &filled_list).unwrap().is_none()
    );
}

#[test]
fn has_partial_struct_stops_at_abstract() {
    assert!(!parse_pat("W({a, ..})").has_partial_struct());
    assert!(!parse_pat("(W({a, ..}), _)").has_partial_struct());
    assert!(parse_pat("(W({a, ..}), {b, ..})").has_partial_struct());
    assert!(parse_pat("{a, ..}").has_partial_struct());
}

#[test]
fn meets_and_may_hold_scale_linearly_over_mutual_recursive_unions() {
    let (env, t_ref) = Env::typed_at_root(
        &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
        "T",
    )
    .unwrap();
    let mut pat_src = String::from("v");
    for _ in 0..22 {
        pat_src = format!("({pat_src}, _)");
    }
    let pat = parse_pat(&pat_src);
    let no_abs = |_: &StructurePattern| None;
    let start = std::time::Instant::now();
    assert!(pat.may_hold(&env, &no_abs, &t_ref).unwrap());
    assert!(pat.meets_rigid(&env, &no_abs, &t_ref).unwrap().is_none());
    assert!(
        start.elapsed() < std::time::Duration::from_secs(1),
        "meets_rigid / may_hold over D=22 mutual recursive unions took {:?}",
        start.elapsed()
    );
}

#[test]
fn structure_pattern_drops_iteratively_and_rejects_corrupt_pack() {
    use bytes::{BufMut, BytesMut};
    use netidx_core::pack::{Pack, PackError, encode_varint};

    // Deeply nested StructurePattern drops iteratively without stack overflow.
    let mut pat = StructurePattern::Ignore;
    for _ in 0..5_000 {
        pat = StructurePattern::Tuple { all: None, binds: Arc::from_iter([pat]) };
    }
    drop(pat);

    // Empty Or pattern is rejected.
    let mut empty_or = BytesMut::new();
    empty_or.put_u8(10); // Or
    encode_varint(0, &mut empty_or);
    let mut cur = empty_or.freeze();
    assert!(matches!(StructurePattern::decode(&mut cur), Err(PackError::InvalidFormat)));

    // Excessively nested StructurePattern is rejected before stack overflow.
    let mut deep = BytesMut::new();
    for _ in 0..(MAX_PATTERN_DECODE_DEPTH + 4) {
        deep.put_u8(6); // Tuple
        deep.put_u8(0); // all: None
        encode_varint(1, &mut deep);
    }
    deep.put_u8(0); // Ignore
    let mut cur = deep.freeze();
    assert!(matches!(StructurePattern::decode(&mut cur), Err(PackError::InvalidFormat)));
}
