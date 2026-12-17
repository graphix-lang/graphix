use super::*;

/// Each format holds what it round-trips, as the codecs answer: toml
/// has no duration, bytes, wide integer or decimal, and a null only as
/// a struct field; json keys are scalars.
#[test]
fn formats_hold_what_round_trips() {
    use Format::*;
    use GenType::*;
    let b = |t: GenType| Box::new(t);
    let opt = Nullable(b(I64));
    let field = |t: GenType| Struct(vec![("x".into(), t)]);
    for f in [Json, Pack] {
        for t in [List(b(I64)), Dur, Time, Bytes, Array(b(opt.clone()))] {
            assert!(f.holds(&t, false), "{t:?}");
        }
    }
    let tuple_key = Map { key: b(Tuple(vec![I64, Str])), val: b(I64) };
    assert!(Pack.holds(&tuple_key, false) && !Json.holds(&tuple_key, false));
    assert!(Json.holds(&Map { key: b(I64), val: b(Str) }, false));
    assert!(Toml.holds(&field(opt.clone()), false));
    assert!(Toml.holds(&field(List(b(I64))), false));
    for t in [
        Dur,
        Bytes,
        Num(NumTy::Decimal),
        Num(NumTy::U64),
        Array(b(opt.clone())),
        Tuple(vec![I64, opt.clone()]),
    ] {
        assert!(!Toml.holds(&field(t.clone()), false), "{t:?}");
    }
}
