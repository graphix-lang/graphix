// For graphix-types/src/typ/bounds/test.rs. Fails with `TypeSeen::ensure_epoch` turned off.
#[test]
fn type_seen_finds_a_type_whose_cell_was_bound_after_it_was_added() {
    use super::TypeSeen;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let (cell, var) = var_at("x", 1);
        let mut seen = TypeSeen::new();
        for t in ["i64", "string", "bool", "f64", "bytes"] {
            assert!(seen.insert(parsed(&env, t)));
        }
        assert!(seen.insert(Type::Array(crate::TypArc::new(var))));
        assert!(!seen.contains(&parsed(&env, "Array<i64>")));
        cell.bind(parsed(&env, "i64"));
        assert!(seen.contains(&parsed(&env, "Array<i64>")));
        assert!(!seen.insert(parsed(&env, "Array<i64>")));
    });
}
