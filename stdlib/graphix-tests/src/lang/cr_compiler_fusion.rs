use graphix_package_core::{
    run,
    testing::{FuseExpect, is},
};
use netidx_value::Value;

run!(
    tail_rebind_wildcard_formal_capture_name,
    r#"{
        let a = 100;
        let rec f: fn(a: i64, n: i64) -> i64 = |_, n| select n {
            0 => a,
            k => f(k * 1000, k - 1)
        };
        let r = |n: i64| -> i64 f(7, n);
        #[native] r(3)
    }"#,
    is(Value::I64(100));
    FuseExpect::Jit
);

run!(
    tail_rebind_wildcard_formal_capture_drop,
    r#"{
        let a = 100;
        let rec f: fn(a: string, n: i64) -> i64 = |_, n| select n {
            0 => a,
            k => f("[k]", k - 1)
        };
        let r = |n: i64| -> i64 f("x", n);
        #[native] r(3)
    }"#,
    is(Value::I64(100));
    FuseExpect::Jit
);
