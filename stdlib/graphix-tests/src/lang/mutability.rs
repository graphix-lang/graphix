// Tests for explicit `let mut` mutability and immutability enforcement.

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused},
};
use netidx::publisher::Value;

// --- Positive cases ---

run!(
    let_mut_connect,
    r#"{
        let mut x = 0;
        x <- select x { n if n < 4 => n + 1, _ => never() };
        array::group(x, |i, _| i == 5)
    }"#,
    prints("[i64:0, i64:1, i64:2, i64:3, i64:4]");
    FuseExpect::Jit
);

run!(
    let_mut_tuple_pattern_makes_all_leaves_mutable,
    r#"{
        let mut (a, b) = (1, 10);
        let t = once(null);
        a <- t ~ 2;
        b <- t ~ 20;
        array::group((a, b), |i, _| i == 2)
    }"#,
    prints("[[i64:1, i64:10], [i64:2, i64:20]]");
    FuseExpect::Jit
);

run!(
    let_mut_struct_and_alias_pattern,
    r#"{
        let mut s @ { x, y } = { x: 1, y: 2 };
        let t = once(null);
        x <- t ~ 10;
        y <- t ~ 20;
        s <- t ~ { x: 3, y: 4 };
        array::group((s.x, x, y), |i, _| i == 2)
    }"#,
    prints("[[i64:1, i64:1, i64:2], [i64:3, i64:10, i64:20]]");
    FuseExpect::Jit
);

run!(
    let_mut_place_refs,
    r#"{
        let mut arr = [1, 2, 3];
        let mut st = { a: 10, b: 20 };
        let ra = &mut arr[1];
        let rs = &mut st.a;
        let t = once(null);
        *ra <- t ~ 99;
        *rs <- t ~ 42;
        array::group((arr[1]$, st.a), |i, _| i == 2)
    }"#,
    prints("[[i64:2, i64:10], [i64:99, i64:42]]");
    FuseExpect::Jit
);

run!(
    let_mut_rebindable_function,
    r#"{
        let mut f = |x: i64| -> i64 x + 1;
        let t = once(null);
        f <- t ~ (|x: i64| -> i64 x * 10);
        array::group(f(3), |i, _| i == 2)
    }"#,
    prints("[i64:4, i64:30]");
    FuseExpect::None
);

run!(
    seq_let_mut_allows_write_and_byref,
    r#"{
        let mut out = 0;
        let _ = seq {
            let mut n = 1;
            n <- 2;
            let r = &mut n;
            *r <- 3;
            out <- n;
            n
        };
        array::group(out, |i, _| i == 2)
    }"#,
    prints("[i64:0, i64:3]");
    FuseExpect::Jit
);

run!(
    seq_let_mut_trigger_binding,
    r#"{
        let t = 1;
        seq let mut x = t {
            x <- x + 10;
            let r = &mut x;
            *r <- *r + 1;
            x
        }
    }"#,
    is(Value::I64(12));
    FuseExpect::Jit
);

// CR gemini for gemini: [test-gap/high] `on_and_fresh_let_mut` uses
// `t = array::iter([1, 2])` and a loose `a.len() == 2` predicate that masks
// completely unobserved writes: `t = 2` overwrites `x` / resets `fresh` on
// cycle 1 before `x <- 2` and `y <- 11` are seen, so the program actually
// produces `([1, 2], [1, 2])`. Switch to `once(1)` and pin the exact value
// `[[i64:1, i64:2], [i64:1, i64:11]]`. Also expand `lang::mutability` with
// missing coverage: warm image restore of `Bind.mutable` and `Binder::*`,
// REPL cross-input `let mut` and immutable alias, `seqq let` refusal and
// `seqq let mut`, `on`/`fresh let mut (a, b)`, dynamic module `let mut` and
// reload, `.gxi` `val` backed by `let mut`, multi-level `&mut` place chains,
// closure-in-closure `let mut`, `let mut` alias of polymorphic fn, `#[pure]`
// on unwritten `let mut`, destructured/labeled formals, select `@` alias,
// `impl` `self`/default method formal, `let mut W(x)` abstract destructuring,
// and `graphix fmt` round-trip. (lm-04)
run!(
    on_and_fresh_let_mut,
    r#"{
        let t = array::iter([1, 2]);
        let r = on let mut x = t {
            x <- x ~ (x + 1);
            x
        };
        let f = fresh let mut y = t {
            y <- y ~ (y + 10);
            y
        };
        (array::group(r, |i, _| i == 2), array::group(f, |i, _| i == 2))
    }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a.len() == 2);
    FuseExpect::None
);

run!(
    shadow_immutable_with_let_mut,
    r#"{
        let x = 1;
        let inner = {
            let mut x = x;
            x <- once(null) ~ 2;
            array::group(x, |i, _| i == 2)
        };
        (x, inner)
    }"#,
    prints("[i64:1, [i64:1, i64:2]]");
    FuseExpect::Jit
);

run!(
    copy_formal_and_select_bind_into_let_mut,
    r#"{
        let bump = |x: i64| -> Array<i64> {
            let mut m = x;
            m <- once(null) ~ (m + 1);
            array::group(m, |i, _| i == 2)
        };
        let s = select 10 {
            n => {
                let mut m = n;
                m <- once(null) ~ (m + 5);
                array::group(m, |i, _| i == 2)
            }
        };
        (bump(1), s)
    }"#,
    prints("[[i64:1, i64:2], [i64:10, i64:15]]");
    FuseExpect::None
);

run!(
    module_exports_mut_ref_and_setter,
    prints("[i64:1, i64:2, i64:3]"),
    "/test.gx" => r#"
        mod m;
        let t = once(null);
        let r = m::ref_n;
        *r <- t ~ 2;
        m::set_n(t ~ 3);
        let result = array::group(m::get_n(), |i, _| i == 3)
    "#,
    "/test/m.gx" => r#"
        let mut n = 1;
        let ref_n = &mut n;
        let set_n = |v: i64| n <- v;
        let get_n = || n
    "#
);

// --- Immutability refusals ---

run!(
    write_immutable_let_refused,
    r#"{ let x = 0; x <- 1; x }"#,
    refused("cannot write `x`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    byref_mut_immutable_let_refused,
    r#"{ let x = 0; let r = &mut x; *r }"#,
    refused("cannot take a writable reference (&mut) to `x`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    byref_mut_place_index_immutable_let_refused,
    r#"{ let a = [1, 2]; let r = &mut a[0]; *r }"#,
    refused("cannot take a writable reference (&mut) to `a`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    byref_mut_place_field_immutable_let_refused,
    r#"{ let s = { x: 1 }; let r = &mut s.x; *r }"#,
    refused("cannot take a writable reference (&mut) to `s`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    write_immutable_destructured_let_refused,
    r#"{ let (a, b) = (1, 2); a <- 3; (a, b) }"#,
    refused("cannot write `a`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    byref_mut_immutable_destructured_let_refused,
    r#"{ let (a, b) = (1, 2); let r = &mut b; (a, *r) }"#,
    refused("cannot take a writable reference (&mut) to `b`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    write_formal_parameter_refused,
    r#"{ let f = |x: i64| { x <- 1; x }; f(0) }"#,
    refused("cannot write `x`: function parameters are immutable");
    FuseExpect::None
);

run!(
    byref_mut_formal_parameter_refused,
    r#"{ let f = |x: i64| { let r = &mut x; *r }; f(0) }"#,
    refused("cannot take a writable reference (&mut) to `x`: function parameters are immutable");
    FuseExpect::None
);

run!(
    write_select_pattern_bind_refused,
    r#"select 1 { n => { n <- 2; n } }"#,
    refused("cannot write `n`: select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    byref_mut_select_pattern_bind_refused,
    r#"select 1 { n => { let r = &mut n; *r } }"#,
    refused("cannot take a writable reference (&mut) to `n`: select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    write_select_pattern_bind_in_guard_refused,
    r#"select 1 { n if { n <- 2; true } => n, _ => 0 }"#,
    refused("cannot write `n`: select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    byref_mut_select_pattern_bind_in_guard_refused,
    r#"select 1 { n if { let _ = &mut n; true } => n, _ => 0 }"#,
    refused("cannot take a writable reference (&mut) to `n`: select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    write_catch_bind_refused,
    r#"{ catch(e) { e <- error(2); 0 }; error(1)? }"#,
    refused("cannot write `e`: catch bindings are immutable");
    FuseExpect::None
);

run!(
    byref_mut_catch_bind_refused,
    r#"{ catch(e) { let _ = &mut e; 0 }; error(1)? }"#,
    refused("cannot take a writable reference (&mut) to `e`: catch bindings are immutable");
    FuseExpect::None
);

run!(
    write_try_with_bind_refused,
    r#"seq { try { error(1)? } with(e) { e <- error(2); 0 } }"#,
    refused("cannot write `e`: catch bindings are immutable");
    FuseExpect::None
);

run!(
    byref_mut_try_with_bind_refused,
    r#"seq { try { error(1)? } with(e) { let _ = &mut e; 0 } }"#,
    refused("cannot take a writable reference (&mut) to `e`: catch bindings are immutable");
    FuseExpect::None
);

run!(
    write_let_rec_refused,
    r#"{ let rec f = |n: i64| -> i64 select n { 0 => 0, n => f(n - 1) }; f <- |n: i64| -> i64 n; f(1) }"#,
    refused("cannot write `f`: recursive bindings are immutable");
    FuseExpect::None
);

run!(
    byref_mut_let_rec_refused,
    r#"{ let rec f = |n: i64| -> i64 select n { 0 => 0, n => f(n - 1) }; let _ = &mut f; f(1) }"#,
    refused("cannot take a writable reference (&mut) to `f`: recursive bindings are immutable");
    FuseExpect::None
);

run!(
    write_seq_let_immutable_refused,
    r#"{ let t = 1; seq let x = t { x <- 2; x } }"#,
    refused("cannot write `x`: it is not declared mutable; write `seq let mut ...`");
    FuseExpect::None
);

run!(
    byref_mut_seq_let_immutable_refused,
    r#"{ let t = 1; seq let x = t { let _ = &mut x; x } }"#,
    refused("cannot take a writable reference (&mut) to `x`: it is not declared mutable; write `seq let mut ...`");
    FuseExpect::None
);

run!(
    write_on_let_immutable_refused,
    r#"{ let t = 1; on let x = t { x <- 2; x } }"#,
    refused("cannot write `x`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    write_fresh_let_immutable_refused,
    r#"{ let t = 1; fresh let x = t { x <- 2; x } }"#,
    refused("cannot write `x`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    write_cross_module_let_mut_refused,
    refused("not this module"),
    "/test.gx" => r#"
        mod m;
        m::x <- 2;
        let result = m::x
    "#,
    "/test/m.gx" => r#"
        let mut x = 1
    "#
);

run!(
    byref_mut_cross_module_let_mut_refused,
    refused("not this module"),
    "/test.gx" => r#"
        mod m;
        let _ = &mut m::x;
        let result = m::x
    "#,
    "/test/m.gx" => r#"
        let mut x = 1
    "#
);

// --- Parse errors ---

run!(
    let_rec_mut_parse_error,
    r#"{ let rec mut f = |x: i64| -> i64 x; f(1) }"#,
    refused("a recursive binding cannot be mutable");
    FuseExpect::None
);

run!(
    let_mut_rec_parse_error,
    r#"{ let mut rec f = |x: i64| -> i64 x; f(1) }"#,
    refused("a recursive binding cannot be mutable");
    FuseExpect::None
);

run!(
    impl_let_mut_parse_error,
    r#"{ trait T { val f: fn(self) -> i64 }; impl T for i64 { let mut f = |self| self }; 0 }"#,
    refused("an impl body holds only `let name = ..` methods");
    FuseExpect::None
);

// --- Non-generalization of `let mut` ---

run!(
    let_mut_lambda_is_monomorphic,
    r#"{ let mut f = |x| x; let _ = f("a"); f(1) + 1 }"#,
    refused("string");
    FuseExpect::None
);

run!(
    immutable_lambda_is_polymorphic,
    r#"{ let f = |x| x; let _ = f("a"); f(1) + 1 }"#,
    is(Value::I64(2));
    FuseExpect::Jit
);
