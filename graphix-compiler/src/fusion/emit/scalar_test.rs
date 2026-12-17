use super::*;

#[test]
fn helper_families_follow_prims() {
    use PrimType::*;
    for p in [I8, I16, I32, I64, U8, U16, U32, U64, F32, F64, Bool] {
        let suffix = format!("_{}", format!("{p:?}").to_lowercase());
        for family in [
            VALUE_BUF_PUSH,
            VALARRAY_GET,
            CURSOR_GET,
            ABSTRACT_GET,
            STRUCT_GET,
            STRING_BUF_PUSH,
            VARIANT_PAYLOAD,
        ] {
            assert!(
                family[p as usize].ends_with(&suffix),
                "{p:?}: {}",
                family[p as usize]
            );
        }
    }
}
