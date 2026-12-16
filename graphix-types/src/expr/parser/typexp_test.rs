use super::super::parse_type;
use crate::typ::{DefaultType, FnArgKind, Type};

#[test]
fn fnlabeled_default_type_distinguishes_distinct_named_tvars() {
    let parsed = parse_type("fn(?#x: 'a = 'b) -> i64").unwrap();
    let Type::Fn(ref ft) = parsed else {
        panic!("expected fn type");
    };
    let FnArgKind::Labeled { default: Some(DefaultType::Of(Type::TVar(d))), .. } =
        &ft.args[0].kind
    else {
        panic!("expected DefaultType::Of('b), got {:?}", ft.args[0].kind);
    };
    assert_eq!(&*d.name, "b");

    let parsed_arr = parse_type("fn(?#x: Array<'a> = Array<'b>) -> i64").unwrap();
    let Type::Fn(ref ft_arr) = parsed_arr else {
        panic!("expected fn type");
    };
    assert!(
        matches!(
            &ft_arr.args[0].kind,
            FnArgKind::Labeled { default: Some(DefaultType::Of(Type::Array(_))), .. }
        ),
        "expected DefaultType::Of(Array<'b>), got {:?}",
        ft_arr.args[0].kind
    );

    let parsed_same = parse_type("fn(?#x: 'a = 'a) -> i64").unwrap();
    let Type::Fn(ref ft_same) = parsed_same else {
        panic!("expected fn type");
    };
    assert!(
        matches!(
            &ft_same.args[0].kind,
            FnArgKind::Labeled { default: Some(DefaultType::Param), .. }
        ),
        "expected DefaultType::Param for identical 'a = 'a, got {:?}",
        ft_same.args[0].kind
    );

    let printed = format!("{ft}");
    assert!(
        printed.contains("= 'b"),
        "expected Display to preserve distinct default 'b, got {printed}"
    );
}
