//! Regression pins for Wave 2-E CRs (`x-panics-05`, `x-stack-06`).

use graphix_package_core::{
    run,
    testing::{FuseExpect, is},
};
use netidx::publisher::Value;

run!(
    hbs_two_million_literal_parens_renders,
    r#"{
        let text = str::repeat("(", 2000000);
        str::len(hbs::render(text, {})$)
    }"#,
    is(Value::I64(2_000_000));
    FuseExpect::Jit
);

run!(
    hbs_unclosed_excessive_nesting_returns_hbs_error,
    r#"{
        let bad = "{{[str::repeat("(", 2000)]";
        is_err(hbs::render(bad, {}))
    }"#,
    is(Value::Bool(true));
    FuseExpect::Jit
);

run!(
    db_deep_nested_array_compiles_without_stack_overflow,
    r#"{
        let a0 = 1;
        let a1 = [[[[[[[[[[[[[[[[[[[[a0]]]]]]]]]]]]]]]]]]]];
        let a2 = [[[[[[[[[[[[[[[[[[[[a1]]]]]]]]]]]]]]]]]]]];
        let a3 = [[[[[[[[[[[[[[[[[[[[a2]]]]]]]]]]]]]]]]]]]];
        let a4 = [[[[[[[[[[[[[[[[[[[[a3]]]]]]]]]]]]]]]]]]]];
        let a5 = [[[[[[[[[[[[[[[[[[[[a4]]]]]]]]]]]]]]]]]]]];
        let d: db::Db = never();
        let t = db::tree(d, "t")$;
        let r = db::insert(t, 1, a5)$;
        42
    }"#,
    is(Value::I64(42));
    FuseExpect::Jit
);
