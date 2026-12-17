use super::value_disc;
use crate::tval::value_words;
use netidx_value::{ValArray, Value};

#[test]
fn value_disc_matches_value_layout() {
    let cases = [
        (Value::U8(0), value_disc::U8),
        (Value::I8(0), value_disc::I8),
        (Value::U16(0), value_disc::U16),
        (Value::I16(0), value_disc::I16),
        (Value::U32(0), value_disc::U32),
        (Value::I32(0), value_disc::I32),
        (Value::U64(0), value_disc::U64),
        (Value::I64(0), value_disc::I64),
        (Value::F32(0.), value_disc::F32),
        (Value::F64(0.), value_disc::F64),
        (Value::Bool(false), value_disc::BOOL),
        (Value::Null, value_disc::NULL),
        (Value::String(arcstr::ArcStr::new()), value_disc::STRING),
        (Value::error(arcstr::ArcStr::new()), value_disc::ERROR),
        (Value::Array(ValArray::from([])), value_disc::ARRAY),
    ];
    for (v, disc) in cases {
        assert_eq!(value_words(&v)[0], disc as u64, "{v:?}");
    }
}
