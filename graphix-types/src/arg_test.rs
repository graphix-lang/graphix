use super::*;
use netidx_value::ValArray;

fn s(s: &str) -> Value {
    Value::String(ArcStr::from(s))
}

// What reads a kind in place is read in place, a wrong variant
// answering nothing; a scalar is never cast.
#[test]
fn exact_reads_stand() {
    let v = s("a");
    let r: Option<&str> = (&Read::<_, kind::String, &str>::new(&v)).read("b", "p");
    assert_eq!(r, Some("a"));
    let n = Value::I64(3);
    let r: Option<&str> = (&Read::<_, kind::String, &str>::new(&n)).read("b", "p");
    assert_eq!(r, None);
    let r: Option<i64> = (&Read::<_, kind::I64, i64>::new(&n)).read("b", "p");
    assert_eq!(r, Some(3));
    let rest = [n.clone(), v.clone()];
    let r: Option<&[Value]> =
        (&Read::<_, kind::Any, &[Value]>::new(&rest[..])).read("b", "args");
    assert_eq!(r.map(|r| r.len()), Some(2));
}

// What has parts is read by `FromValue` where no reader in place
// takes the Rust type, and answered by `Into<Value>`.
#[test]
fn casts_read_what_has_parts() {
    let a = Value::Array(ValArray::from_iter_exact(
        [Value::I64(1), Value::I64(2)].into_iter(),
    ));
    let r: Option<Vec<i64>> =
        (&Read::<_, kind::Array, Vec<i64>>::new(&a)).read("b", "xs");
    assert_eq!(r, Some(vec![1, 2]));
    let v = s("a");
    let r: Option<String> = (&Read::<_, kind::String, String>::new(&v)).read("b", "p");
    assert_eq!(r.as_deref(), Some("a"));
    let null = Value::Null;
    let r: Option<Option<String>> =
        (&Read::<_, kind::Any, Option<String>>::new(&null)).read("b", "p");
    assert_eq!(r, Some(None));
    assert_eq!((&Wrote::<kind::Array, _>::new(vec![1i64, 2])).ret(), Some(a.clone()));
    assert_eq!((&Wrote::<kind::I64, _>::new(3i64)).ret(), Some(Value::I64(3)));
    assert_eq!((&Wrote::<kind::Any, Option<Value>>::new(None)).ret(), None);
    assert_eq!((&Wrote::<kind::Array, _>::new(vec![1i64, 2])).answer(), a);
}

#[test]
#[should_panic(expected = "builtin b: its argument xs is \"a\"")]
fn a_cast_that_fails_panics() {
    let v = s("a");
    let _: Option<Vec<i64>> =
        (&Read::<_, kind::Array, Vec<i64>>::new(&v)).read("b", "xs");
}

#[test]
fn result_and_null_answers() {
    let err_payload = crate::rep::make_variant(arcstr::literal!("E"), [s("bad")]);
    let err_val = Value::Error(err_payload.clone().into());
    assert_eq!((&Wrote::<kind::Null, ()>::new(())).answer(), Value::Null);
    assert_eq!((&Wrote::<kind::Null, ()>::new(())).ret(), Some(Value::Null));
    let ok_u64: result::Result<u64, Value> = Ok(7);
    assert_eq!(
        (&Wrote::<kind::Result<kind::U64>, _>::new(ok_u64)).answer(),
        Value::U64(7)
    );
    let ok_unit: result::Result<(), Value> = Ok(());
    assert_eq!(
        (&Wrote::<kind::Result<kind::Null>, _>::new(ok_unit)).ret(),
        Some(Value::Null)
    );
    let ok_opt: result::Result<Option<i64>, Value> = Ok(None);
    assert_eq!(
        (&Wrote::<kind::Result<kind::Nullable<kind::I64>>, _>::new(ok_opt)).answer(),
        Value::Null
    );
    let ok_cast: result::Result<String, Value> = Ok("hi".into());
    assert_eq!((&Wrote::<kind::Result<kind::String>, _>::new(ok_cast)).answer(), s("hi"));
    // an error payload is wrapped as Value::Error; an existing Value::Error is kept
    let err_raw: result::Result<u64, Value> = Err(err_payload);
    assert_eq!((&Wrote::<kind::Result<kind::U64>, _>::new(err_raw)).answer(), err_val);
    let err_already: result::Result<u64, Value> = Err(err_val.clone());
    assert_eq!(
        (&Wrote::<kind::Result<kind::U64>, _>::new(err_already)).answer(),
        err_val
    );
    let err_cast: result::Result<Vec<i64>, Value> = Err(err_val.clone());
    assert_eq!(
        (&Wrote::<kind::Result<kind::Array>, _>::new(err_cast)).ret(),
        Some(err_val)
    );
}

#[test]
fn result_and_option_kinds_of_types() {
    let of = |src: &str| Kind::of(&crate::expr::parser::parse_type(src).unwrap());
    assert_eq!(of("null"), Kind::Value(ValKind::One("Null")));
    assert_eq!(of("Option<i64>"), Kind::Value(ValKind::Nullable("I64")));
    assert_eq!(of("Result<u64, `E(string)>"), Kind::Result(ValKind::One("U64")));
    assert_eq!(of("[u64, Error<`E(string)>]"), Kind::Result(ValKind::One("U64")));
    assert_eq!(of("Result<null, `E>"), Kind::Result(ValKind::One("Null")));
    assert_eq!(
        of("Result<Option<string>, `E>"),
        Kind::Result(ValKind::Nullable("String"))
    );
    assert_eq!(
        of("[string, null, Error<`E>]"),
        Kind::Result(ValKind::Nullable("String"))
    );
    assert_eq!(of("Result<Foo, `E>"), Kind::Result(ValKind::Any));
    assert_eq!(of("Error<`E>"), Kind::ANY);
    assert!(!Kind::Result(ValKind::One("U64")).answers(Kind::Value(ValKind::One("U64"))));
    assert!(Kind::Result(ValKind::One("U64")).answers(Kind::Result(ValKind::One("U64"))));
    assert!(
        !Kind::Result(ValKind::One("U64")).answers(Kind::Result(ValKind::One("I64")))
    );
    assert!(Kind::Value(ValKind::One("U64")).answers(Kind::Result(ValKind::One("U64"))));
}
