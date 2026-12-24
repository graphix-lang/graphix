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

run!(
    on_and_fresh_let_mut,
    r#"{
        let t = once(1);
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
    prints("[[i64:1, i64:2], [i64:1, i64:11]]");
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

run!(
    let_mut_alias_of_polymorphic_fn_is_monomorphic,
    r#"{ let id = |x| x; let mut f = id; let _ = f("a"); f(1) + 1 }"#,
    refused("string");
    FuseExpect::None
);

run!(
    let_mut_generic_lambda_error_names_let_mut,
    r#"{ let mut f = 'a: Any |x: 'a| x; f(1) }"#,
    refused("a type variable ('a) on a `let mut` binding cannot be generalized");
    FuseExpect::None
);

run!(
    let_mut_trait_bound_lambda_error_names_let_mut,
    r#"{
        trait T { val k: fn(self) -> i64 };
        impl T for i64 { let k = |s| s };
        let mut f = |x: T| T::k(x);
        f(1)
    }"#,
    refused("a `let mut` binding cannot be generic (trait bound on parameter `x`)");
    FuseExpect::None
);

run!(
    let_mut_missing_pattern_parse_error,
    r#"{ let mut = 1; 0 }"#,
    refused("Unexpected `=`");
    FuseExpect::None
);

// --- Fork-control wrapper peeling, seqq/on/fresh, places, closures, pure ---

run!(
    let_mut_parallel_block_wrapper_and_seq_plan,
    r#"{
        let mut v = 1;
        let w = || v <- 2;
        let _ = seq {
            w();
            v
        };
        array::group(v, |i, _| i == 2)
    }"#,
    prints("[i64:1, i64:2]");
    FuseExpect::Jit
);

run!(
    byref_mut_through_serial_wrapper_on_immutable_refused,
    r#"{ let s = { x: 1 }; let _ = &mut (#[serial] s).x; s.x }"#,
    refused("cannot take a writable reference (&mut) to `s`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    byref_mut_through_serial_wrapper_on_readonly_deref_refused,
    r#"{ let mut m = 1; let ro: &i64 = &m; let _ = &mut (#[serial] *ro); m }"#,
    refused("can't write through a read-only reference");
    FuseExpect::None
);

run!(
    byref_mut_through_serial_wrapper_on_mutable_place_works,
    r#"{
        let mut m = { x: 10 };
        let r = &mut (#[serial] m).x;
        *r <- once(null) ~ 99;
        array::group(m.x, |i, _| i == 2)
    }"#,
    prints("[i64:10, i64:99]");
    FuseExpect::Jit
);

run!(
    seq_let_immutable_destructured_refused,
    r#"{ let t = (1, 2); seq let (a, b) = t { a <- 3; b } }"#,
    refused("cannot write `a`: it is not declared mutable; write `seq let mut ...`");
    FuseExpect::None
);

run!(
    seq_let_immutable_shadowed_by_let_mut_allowed,
    r#"{
        let t = 1;
        seq let x = t {
            let mut x = x;
            x <- x + 5;
            x
        }
    }"#,
    is(Value::I64(6));
    FuseExpect::Jit
);

run!(
    seqq_let_immutable_refused,
    r#"{ let t = 1; seqq let x = t { x <- 2; x } }"#,
    refused("cannot write `x`: binding is not declared `mut`");
    FuseExpect::None
);

run!(
    seqq_let_mut_works,
    r#"{
        let t = once(1);
        seqq let mut x = t {
            x <- x + 4;
            let r = &mut x;
            *r <- *r + 1;
            x
        }
    }"#,
    is(Value::I64(6));
    FuseExpect::Jit
);

run!(
    on_and_fresh_let_mut_destructured,
    r#"{
        let t = once((1, 10));
        let r = on let mut (a, b) = t {
            a <- a ~ (a + 1);
            b <- b ~ (b + 1);
            (a, b)
        };
        let f = fresh let mut (c, d) = t {
            c <- c ~ (c + 10);
            d <- d ~ (d + 10);
            (c, d)
        };
        (array::group(r, |i, _| i == 2), array::group(f, |i, _| i == 2))
    }"#,
    prints("[[[i64:1, i64:10], [i64:2, i64:11]], [[i64:1, i64:10], [i64:11, i64:20]]]");
    FuseExpect::Jit
);

run!(
    dynamic_module_let_mut_and_reload,
    r##"{
        let mut tick = 0;
        tick <- select tick < 1 { true => tick + 1, false => never() };
        let src = select tick {
            0 => r#"let mut n = 1; n <- once(null) ~ 2; let v = n"#,
            _ => r#"let mut n = 10; n <- once(null) ~ 20; let v = n"#
        };
        let st = mod m dynamic { sig { use core; val v: i64 }; source src };
        select (tick, st, m::v) {
            (1, null, 20) => 20,
            _ => never()
        }
    }"##,
    is(Value::I64(20));
    FuseExpect::Jit
);

run!(
    gxi_val_backed_by_let_mut,
    prints("[i64:1, i64:7]"),
    "/test.gx" => r#"
        mod m;
        m::set(once(null) ~ 7);
        let result = array::group(m::v, |i, _| i == 2)
    "#,
    "/test/m.gxi" => r#"
        val v: i64;
        val set: fn(i64) -> null
    "#,
    "/test/m.gx" => r#"
        let mut v = 1;
        let set = |x: i64| v <- x
    "#
    ; FuseExpect::None
);

run!(
    multi_level_mut_place_chain,
    r#"{
        let mut s = { a: [{ b: 1 }, { b: 2 }] };
        let r = &mut s.a[1].b;
        *r <- once(null) ~ 99;
        array::group(s.a[1]$.b, |i, _| i == 2)
    }"#,
    prints("[i64:2, i64:99]");
    FuseExpect::Jit
);

run!(
    closure_in_closure_let_mut,
    r#"{
        let mut x = 1;
        let outer = || {
            let inner = |d: i64| x <- x + d;
            inner
        };
        let f = outer();
        f(once(null) ~ 5);
        array::group(x, |i, _| i == 2)
    }"#,
    prints("[i64:1, i64:6]");
    FuseExpect::None
);

run!(
    pure_refuses_unwritten_let_mut_capture,
    r#"{
        let mut x = 1;
        #[pure]
        let f = |y: i64| -> i64 x + y;
        f(2)
    }"#,
    refused("is not a pure function");
    FuseExpect::None;
    build_only
);

run!(
    destructured_and_labeled_formals_immutable,
    r#"{ let f = |#c: i64 = 1, (a, b)| { a <- 2; b + c }; f((0, 1)) }"#,
    refused("cannot write `a`: function parameters are immutable");
    FuseExpect::None
);

run!(
    labeled_formal_immutable,
    r#"{ let f = |#c: i64 = 1, x: i64| { c <- 2; c + x }; f(0) }"#,
    refused("cannot write `c`: function parameters are immutable");
    FuseExpect::None
);

run!(
    select_at_alias_immutable,
    r#"select 1 { s@ 1 => { s <- 2; s }, _ => 0 }"#,
    refused("cannot write `s`: select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    impl_method_self_write_refused,
    r#"{
        trait T {
            val f: fn(self) -> i64;
            val g: fn(self) -> i64
        };
        impl T for i64 {
            let f = |s| s;
            let g = |s| { f <- |s| 0; s }
        };
        T::g(1)
    }"#,
    refused("cannot write `f`: impl methods are immutable");
    FuseExpect::None
);

run!(
    impl_self_param_immutable,
    r#"{
        trait T { val f: fn(self) -> i64 };
        impl T for i64 { let f = |s| { s <- 2; s } };
        T::f(1)
    }"#,
    refused("cannot write `s`: function parameters are immutable");
    FuseExpect::None
);

run!(
    trait_default_method_formal_immutable,
    r#"{
        trait T {
            val f: fn(self, x: i64) -> i64 = |s, x| { x <- 1; x }
        };
        impl T for i64 {};
        T::f(1, 0)
    }"#,
    refused("cannot write `x`: function parameters are immutable");
    FuseExpect::None
);

run!(
    let_mut_abstract_destructuring,
    r#"{
        type W = Abstract<i64>;
        let mut W(x) = W(1);
        x <- once(null) ~ 9;
        array::group(x, |i, _| i == 2)
    }"#,
    prints("[i64:1, i64:9]");
    FuseExpect::Jit
);

// --- Trait soundness and monomorphized capture diagnostics ---

run!(
    rigid_any_does_not_implement_ord,
    r#"{
        let g = 'a: Ord |x: 'a, y: 'a| Ord::cmp(x, y) == `Less;
        let f = 'a: Any |x: 'a, y: 'a| g(x, y);
        f(1, 2)
    }"#,
    refused("write 'a: Ord");
    FuseExpect::None
);

run!(
    rigid_any_does_not_implement_user_trait,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "[s]" };
        let f = 'a: Any |x: 'a| Show::show(x);
        f(1)
    }"#,
    refused("write 'a: Show");
    FuseExpect::None
);

run!(
    rigid_recursive_alias_with_any_does_not_implement_ord,
    r#"{
        type R<'p> = [`N, `C('p, R<Any>)];
        let g = 'c: Ord |x: 'c, y: 'c| x < y;
        let f = 'a: R<i64> |x: 'a, y: 'a| g(x, y);
        f(`N, `N)
    }"#,
    refused("write 'a: R<i64> + Ord");
    FuseExpect::None
);

run!(
    rigid_array_bound_implies_parameterized_trait_impl,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for Array<'e> { let show = |self| "arr" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'a: Array<i64> |x: 'a| g(x);
        f([1])
    }"#,
    is(Value::String(arcstr::literal!("arr")));
    FuseExpect::Jit
);

run!(
    rigid_array_bound_does_not_imply_concrete_elem_impl,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for Array<i64> { let show = |self| "arr" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'a: Array<i64> |x: 'a| g(x);
        f([1])
    }"#,
    refused("write 'a: Array<i64> + Show");
    FuseExpect::None
);

run!(
    select_or_pattern_15_alt_8_field_cover_accepted,
    r#"{
        let f = |x: ([`A, `B, `C], [`A, `B, `C], [`A, `B, `C], [`A, `B, `C], [`A, `B, `C], [`A, `B, `C], [`A, `B, `C], [`A, `B, `C])| select x {
            (_, _, `A, _, `C, `A, _, `A)
            | (_, _, _, `A, _, _, _, `B)
            | (_, _, `B, _, _, `A, _, `A)
            | (_, _, `A, _, `A, `A, _, `A)
            | (_, `C, _, _, _, _, _, `C)
            | (_, `A, _, _, _, _, _, `C)
            | (_, _, _, `C, _, _, _, `B)
            | (_, _, _, _, _, `C, _, `A)
            | (_, _, _, _, _, `B, `C, `A)
            | (_, _, `A, _, `B, `A, _, `A)
            | (_, _, _, _, _, `B, `A, `A)
            | (_, _, _, `B, _, _, _, `B)
            | (_, _, _, _, _, `B, `B, `A)
            | (_, _, `C, _, _, `A, _, `A)
            | (_, `B, _, _, _, _, _, `C) => 0
        };
        f((`A, `A, `A, `A, `A, `A, `A, `A))
    }"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

run!(
    select_over_split_budget_refused_with_budget_error,
    r#"{
        let f = |x: (bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool)| select x {
            (true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _)
            | (_, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _)
            | (_, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _)
            | (_, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _)
            | (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _)
            | (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true) => 1
        };
        f((true, true, true, true, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false, false))
    }"#,
    refused("select is too large to check exhaustiveness exactly");
    FuseExpect::None
);

run!(
    select_product_over_17_cases_accepted,
    r#"{
        let f = |shift: bool, e: [`E0, `E1, `E2, `E3, `E4, `E5, `E6, `E7, `E8, `E9, `E10, `E11, `E12, `E13, `E14, `E15, `E16]|
            select (shift, e) {
                (true, `E0) => 0,
                (true, `E1) => 1,
                (true, `E2) => 2,
                (true, `E3) => 3,
                (true, `E4) => 4,
                (true, `E5) => 5,
                (true, `E6) => 6,
                (true, `E7) => 7,
                (true, `E8) => 8,
                (true, `E9) => 9,
                (true, `E10) => 10,
                (true, `E11) => 11,
                (true, `E12) => 12,
                (true, `E13) => 13,
                (true, `E14) => 14,
                (true, `E15) => 15,
                (true, `E16) => 16,
                (false, _) => -1
            };
        f(true, `E0)
    }"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

run!(
    select_covered_over_budget_arm_reports_missing_sibling,
    r#"{
        let f = |x: [`Big(bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool), `C]| select x {
            `Big(true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _)
            | `Big(_, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _)
            | `Big(_, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _, _, _, _, _)
            | `Big(_, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _, _, _, _, _)
            | `Big(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true, _, _, _, _)
            | `Big(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, true, true, true, true) => 1,
            `Big(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) => 2
        };
        f(`C)
    }"#,
    refused("missing match cases: nothing matches `C");
    FuseExpect::None
);

run!(
    rigid_shared_ref_without_mut_impl_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for &'e { let show = |self| "r" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'a: &i64 |x: 'a| g(x);
        let v = 1;
        f(&v)
    }"#,
    refused("write 'a: &i64 + Show");
    FuseExpect::None
);

run!(
    rigid_shared_ref_with_shared_and_mut_impls_accepted,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for &'e { let show = |self| "r" };
        impl<'e: Any> Show for &mut 'e { let show = |self| "m" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'a: &i64 |x: 'a| g(x);
        let mut v = 1;
        (f(&v), f(&mut v))
    }"#,
    prints("[\"r\", \"m\"]");
    FuseExpect::None
);

run!(
    rigid_abstract_any_no_params_implies_ord,
    r#"{
        type W = Abstract<Any>;
        let g = 'c: Ord |x: 'c, y: 'c| x < y;
        let f = 'a: W |x: 'a, y: 'a| g(x, y);
        f(W(1), W(2))
    }"#,
    is(Value::Bool(true));
    FuseExpect::None
);

run!(
    rigid_abstract_any_param_refused_ord,
    r#"{
        type W<'p> = Abstract<'p>;
        let g = 'c: Ord |x: 'c, y: 'c| x < y;
        let f = 'a: W<Any> |x: 'a, y: 'a| g(x, y);
        f(W(1), W(2))
    }"#,
    refused("write 'a: W<Any> + Ord");
    FuseExpect::None
);

run!(
    rigid_mutually_recursive_false_cycle_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        type A = [`A0, (B, string)];
        type B = [`B0, (A, i64)];
        impl Show for `A0 { let show = |self| "a" };
        impl Show for `B0 { let show = |self| "b" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'a: [A, B] |x: 'a| g(x);
        f(`B0)
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    rigid_mutually_recursive_false_cycle_multi_bound_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        type A = [(B, string), `A0];
        type B = [(A, i64), `B0];
        impl Show for `A0 { let show = |self| "a" };
        impl Show for `B0 { let show = |self| "b" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'b: A + B, 'a: ('b, i64) |x: 'a| g(x);
        0
    }"#,
    refused("write 'a: ('b, i64) + Show");
    FuseExpect::None
);

run!(
    nested_body_annotation_with_quantified_fn_type_arg_accepted,
    r#"{
        let f = 'x: NoError |a: 'x| -> i64 {
            let inner = 'a: 'x |n: 'a| -> 'x {
                let r: Result<[i64, 'x], `E> = a;
                let _ = never<'x>();
                { catch(e: Error<'x>) { let _ = e ~ 0; 0 }; 0 };
                let _ = select r { i64 as _ => 0, _ => 1 };
                n
            };
            let g = |m: 'x| -> 'x m;
            let _ = inner(a);
            let _ = g(a);
            0
        };
        f(all)
    }"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

run!(
    rigid_recursive_mut_ref_false_cycle_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        type T = [&mut T, (&mut T, string), `A];
        impl Show for i64 { let show = |self| "i" };
        impl Show for `A { let show = |self| "a" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        impl<'e: Show> Show for &mut 'e { let show = |self| "m" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'b: T + &mut T, 'a: ('b, i64) |x: 'a| g(x);
        0
    }"#,
    refused("write 'a: ('b, i64) + Show");
    FuseExpect::None
);

run!(
    impl_method_annotated_with_ctor_quantifier_accepted,
    r#"{
        trait Cnt {
            val cnt: fn<'c: Collection>(self, x: 'c) -> i64;
            val id: fn<'c: Collection, 'a: Any>(self, x: 'c, y: 'a) -> ('c, 'a)
        };
        impl Cnt for i64 {
            let cnt: fn<'c: Collection>(self, x: 'c) -> i64 = |self, x| Collection::len(x);
            let id: fn<'c: Collection, 'a: Any>(self, x: 'c, y: 'a) -> ('c, 'a) = |self, x, y| (x, y)
        };
        (Cnt::cnt(1, [1, 2]), Cnt::id(1, [3], "ok").1)
    }"#,
    prints("[i64:2, \"ok\"]");
    FuseExpect::Jit
);

run!(
    trait_holds_dag_typedef_linear,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        impl<'e: Show> Show for &mut 'e { let show = |self| "m" };
        type T0 = (T1, T1);
        type T1 = (T2, T2);
        type T2 = (T3, T3);
        type T3 = (T4, T4);
        type T4 = (T5, T5);
        type T5 = (T6, T6);
        type T6 = (T7, T7);
        type T7 = (T8, T8);
        type T8 = (T9, T9);
        type T9 = (T10, T10);
        type T10 = (T11, T11);
        type T11 = (T12, T12);
        type T12 = (T13, T13);
        type T13 = (T14, T14);
        type T14 = (T15, T15);
        type T15 = (T16, T16);
        type T16 = (T17, T17);
        type T17 = (T18, T18);
        type T18 = (T19, T19);
        type T19 = (T20, T20);
        type T20 = (T21, T21);
        type T21 = (T22, T22);
        type T22 = (T23, T23);
        type T23 = (T24, T24);
        type T24 = (T25, T25);
        type T25 = (i64, i64);
        let f = |x: T0| Show::show(x);
        let g = 'a: &mut T0 |x: 'a| Show::show(x);
        0
    }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    trait_memo_separates_concrete_and_subtype_modes,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show> Show for &'e { let show = |self| "r" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        let f = 'b: &i64 |x: (&i64, 'b)| Show::show(x);
        0
    }"#,
    refused("write 'b: &i64 + Show");
    FuseExpect::None
);

run!(
    trait_holds_cyclic_typedef_scoped_rollback_fast,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        impl<'e: Show> Show for &mut 'e { let show = |self| "m" };
        impl Show for `K0 { let show = |self| "k" };
        impl Show for `K1 { let show = |self| "k" };
        impl Show for `K2 { let show = |self| "k" };
        impl Show for `K3 { let show = |self| "k" };
        impl Show for `K4 { let show = |self| "k" };
        impl Show for `K5 { let show = |self| "k" };
        impl Show for `K6 { let show = |self| "k" };
        impl Show for `K7 { let show = |self| "k" };
        impl Show for `K8 { let show = |self| "k" };
        impl Show for `K9 { let show = |self| "k" };
        impl Show for `K10 { let show = |self| "k" };
        impl Show for `K11 { let show = |self| "k" };
        impl Show for `K12 { let show = |self| "k" };
        impl Show for `K13 { let show = |self| "k" };
        type T0 = [((T1, T2), (T3, T1)), `K0];
        type T1 = [((T2, T3), (T4, T2)), `K1];
        type T2 = [((T3, T4), (T5, T3)), `K2];
        type T3 = [((T4, T5), (T6, T4)), `K3];
        type T4 = [((T5, T6), (T7, T5)), `K4];
        type T5 = [((T6, T7), (T8, T6)), `K5];
        type T6 = [((T7, T8), (T9, T7)), `K6];
        type T7 = [((T8, T9), (T10, T8)), `K7];
        type T8 = [((T9, T10), (T11, T9)), `K8];
        type T9 = [((T10, T11), (T12, T10)), `K9];
        type T10 = [((T11, T12), (T13, T11)), `K10];
        type T11 = [((T12, T13), (T0, T12)), `K11];
        type T12 = [((T13, T0), (T1, T13)), `K12];
        type T13 = [((T0, T1), (T2, T0)), `K13];
        let f = |x: T0| Show::show(x);
        let g = 'a: &mut T0 |x: 'a| Show::show(x);
        0
    }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    generic_wrapper_passes_wrapped_arg_to_trait_bounded_fn,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show> Show for Array<'e> { let show = |self| "a" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        impl<'e: Show> Show for { a: 'e } { let show = |self| "s" };
        impl<'e: Show> Show for &'e { let show = |self| "r" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let fa = |x| g([x]);
        let fd = 'z: Show |x: 'z| g([x]);
        let fp = |x| g((x, 1));
        let fs = |x| g({ a: x });
        let fr = |x| g(&x);
        let fu = |x, b: bool| g(select b { true => [x], false => 1 });
        let fn2 = |x| fa([x]);
        (fa(1), fd(1), fp(1), fs(1), fr(1), fu(1, true), fn2(1))
    }"#,
    prints("[\"a\", \"a\", \"p\", \"s\", \"r\", \"a\", \"a\"]");
    FuseExpect::Jit
);

run!(
    generic_wrapper_bad_call_arg_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show> Show for Array<'e> { let show = |self| "a" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g([x]);
        f("nope")
    }"#,
    refused("Show does not contain Array<string>");
    FuseExpect::None
);

run!(
    generic_wrapper_nested_bad_call_arg_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show> Show for Array<'e> { let show = |self| "a" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let fa = |x| g([x]);
        let fn2 = |x| fa([x]);
        fn2("nope")
    }"#,
    refused("Show");
    FuseExpect::None
);

run!(
    generic_wrapper_uncalled_without_matching_impl_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g([x]);
        0
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    generic_wrapper_uncalled_concrete_bad_part_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| "p" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g((x, "nope"));
        0
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    generic_wrapper_declared_missing_bound_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |self| "i" };
        impl<'e: Show> Show for Array<'e> { let show = |self| "a" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = 'z: Any |x: 'z| g([x]);
        0
    }"#,
    refused("Show");
    FuseExpect::None
);

run!(
    byref_union_missing_trait_impl_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for &i64 { let show = |s| "i" };
        impl Show for &string { let show = |s| "s" };
        let show = |x: Show| Show::show(x);
        let mut r = &1;
        r <- &"a";
        show(r)
    }"#,
    refused("&[i64, string] does not implement Show");
    FuseExpect::None
);

run!(
    generic_lambda_captures_max_call_result,
    r#"{
        let y = max(1, 2);
        let dbl = |x| { let k = y; x + x };
        (dbl(1), dbl(1.5))
    }"#,
    prints("[i64:2, f64:3.]");
    FuseExpect::Jit
);

run!(
    generic_lambda_capturing_result_of_stored_poly_fn_refused,
    r#"{
        let id = 'a: Any |x: 'a| x;
        let p = (id, 1);
        let y = p.0(3);
        let f = 'b: Any |z: 'b| (y, z);
        let _ = p.0("str");
        f(1)
    }"#,
    refused("a generic function cannot capture `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    generic_lambda_capturing_pending_select_over_mutable_tuple_field_refused,
    r#"{
        let mut m = 1;
        let s = (0, m);
        let y = select s {
            (i64, i64) as (a, _) => a,
            _ => "bad"
        };
        let f = 'a: Any |x: 'a| (y, x);
        m <- "oops";
        f(1)
    }"#,
    refused("a generic function cannot capture `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    generic_lambda_capturing_non_mutable_tuple_projection_from_queue_accepted,
    r#"{
        let mut m = 0;
        let q = core::queue(#clock: true, (1, (m, 0)));
        let y = q.0;
        let f = 'a: Any |x: 'a| (y, x);
        m <- "s";
        (f(1), f("a"))
    }"#,
    prints(r#"[[i64:1, i64:1], [i64:1, "a"]]"#);
    FuseExpect::Jit
);

run!(
    monomorphized_capture_names_undecided_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        (dbl(1), dbl(1.5))
    }"#,
    refused("`dbl` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_downstream_names_undecided_capture,
    r#"{
        let mut y = 1;
        let id = |x| { let k = y; x };
        let a = id(1);
        let b = id("hi");
        a + 1
    }"#,
    refused("`id` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_annotated_conflict_names_capture,
    r#"{
        let mut y = 1;
        let id = |x| { let k = y; x };
        let a: i64 = id(1);
        let b: string = id("hi");
        (a, b)
    }"#,
    refused("`id` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_returned_fn_names_capture,
    r#"{
        let mut y = 1;
        let mk = |z| { let k = y; |x| x + x };
        (mk(0)(1), mk(0)(1.5))
    }"#,
    refused("`mk` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_returned_struct_fn_names_capture,
    r#"{
        let mut y = 1;
        let mk = |z| { let k = y; { f: |x| x + x } };
        (mk(0).f(1), mk(0).f(1.5))
    }"#,
    refused("`mk` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_alias_names_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        let d2 = dbl;
        (d2(1), d2(1.5))
    }"#,
    refused("`dbl` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_sampled_alias_names_capture,
    r#"{
        let mut y = 1;
        let c = true;
        let dbl = |x| { let k = y; x + x };
        let d2 = c ~ dbl;
        (d2(1), d2(1.5))
    }"#,
    refused("`dbl` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_wrapper_names_root_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        let go = |x| dbl(x);
        (go(1), go(1.5))
    }"#,
    refused("`dbl` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    monomorphized_capture_aliased_wrapper_names_root_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        let d2 = dbl;
        let go = |x| d2(x);
        let g2 = go;
        (g2(1), g2(1.5))
    }"#,
    refused("`dbl` was not generalized because it captures `y` whose type is not yet decided");
    FuseExpect::None
);

run!(
    explicit_generic_capturing_monomorphized_fn_names_root_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        let go = 'a: Any |v: 'a| (v, dbl(1));
        go(0)
    }"#,
    refused("a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound");
    FuseExpect::None
);

run!(
    explicit_generic_capturing_aliased_monomorphized_fn_names_root_capture,
    r#"{
        let mut y = 1;
        let dbl = |x| { let k = y; x + x };
        let d2 = dbl;
        let go = 'a: Any |v: 'a| (v, d2(1));
        go(0)
    }"#,
    refused("a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound");
    FuseExpect::None
);

#[tokio::test]
async fn monomorphized_capture_note_omitted_on_single_use_or_monomorphic_errors()
-> Result<()> {
    for (name, src, must_contain) in [
        (
            "monomorphic fn return mismatch",
            "{ let mut y = 1; let f = |x: i64| x + y; let r: string = f(1); r }",
            "string does not contain i64",
        ),
        (
            "single call conflicts with body",
            "{ let mut y = 1; let f = |x| { let k = y; x + 1 }; f(\"s\") }",
            "i64 does not contain string",
        ),
        (
            "single use in array::map",
            "{ let mut n = 1; let f = |x| x + n; array::map([\"a\"], f) }",
            "Number does not contain string",
        ),
        (
            "single use polymorphic return mismatch",
            "{ let mut y = 1; let id = |x| { let k = y; x }; let r: string = id(1); r }",
            "string does not contain i64",
        ),
        (
            "single call to factory bound to local h",
            "{ let mut y = 1; let mk = |z| { let k = y; |x| x + x }; let h = mk(0); (h(1), h(1.5)) }",
            "both operands must be one numeric type",
        ),
        (
            "single call to factory bound to local h mixed add",
            "{ let mut y = 1; let mk = |z| { let k = y; |x| x + x }; let h = mk(0); h(1) + h(\"s\") }",
            "Number does not contain string",
        ),
        (
            "single call through alias of factory",
            "{ let mut y = 1; let mk = |z| { let k = y; |x| x + x }; let mk2 = mk; let h = mk2(0); (h(1), h(1.5)) }",
            "both operands must be one numeric type",
        ),
        (
            "single call through wrapper",
            "{ let mut y = 1; let dbl = |x| { let k = y; x + x }; let go = |x| dbl(x); let r: string = go(1); r }",
            "string does not contain i64",
        ),
    ] {
        let msg =
            graphix_package_core::testing::refusal(src, crate::TEST_REGISTER).await?;
        assert!(
            msg.contains(must_contain),
            "{name}: expected `{must_contain}` in `{msg}`"
        );
        assert!(
            !msg.contains("was not generalized because it captures"),
            "{name}: unexpected capture note in `{msg}`"
        );
    }
    Ok(())
}

// --- Solving::extrude whole-program pins (bypassing B9 via higher-order factory) ---

run!(
    extrude_impl_factory_sunk_refused,
    r#"{
        let mut tm__0 = never();
        let mk = |p| |s, x| { let mut tm__c = x; *p <- s ~ &mut tm__c; x };
        trait Tm__T { val m: fn(self, x: 'a) -> 'a };
        impl Tm__T for i64 { let m = mk(&mut tm__0) };
        0
    }"#,
    refused("writes it to a binding outside its let");
    FuseExpect::None
);

run!(
    extrude_impl_factory_mut_return_escapes_refused,
    r#"{
        let mut tm__0 = never();
        let mk = |p| |s| { let mut tm__c = never(); *p <- s ~ &mut tm__c; &mut tm__c };
        trait Tm__T { val m: fn(self) -> &mut 'a };
        impl Tm__T for i64 { let m = mk(&mut tm__0) };
        0
    }"#,
    refused("declared type variable meets a value from outside");
    FuseExpect::None
);

run!(
    extrude_impl_factory_contravariant_escapes_refused,
    r#"{
        type Tm__0<'p> = fn('p) -> i64;
        let mut tm__0 = never();
        let mk = |p| |s, f| { *p <- s ~ f; 0 };
        trait Tm__T { val m: fn(self, f: Tm__0<'a>) -> i64 };
        impl Tm__T for i64 { let m = mk(&mut tm__0) };
        0
    }"#,
    refused("declared type variable meets a value from outside");
    FuseExpect::None
);

#[test]
fn fmt_round_trips_let_mut_forms() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_compiler::expr::{Origin, Source, format, parser};
    let src = r#"{
    let mut x = 1;
    let mut (a, b) = (1, 2);
    let _ = seq let mut s = x {
        s <- s + 1;
        s
    };
    let _ = on let mut o = a {
        o <- o + 1;
        o
    };
    let _ = fresh let mut f = b {
        f <- f + 1;
        f
    };
    (x, a, b)
}
"#;
    let cfg = format::FormatConfig::default();
    let formatted = format::format_source(format::SourceKind::Program, src, &cfg)?;
    assert_eq!(
        format::format_source(format::SourceKind::Program, &formatted, &cfg)?.as_str(),
        formatted.as_str()
    );
    let orig = parser::parse(Origin::new(None, Source::Unspecified, ArcStr::from(src)))?;
    let reparsed = parser::parse(Origin::new(
        None,
        Source::Unspecified,
        ArcStr::from(formatted.as_str()),
    ))?;
    assert_eq!(orig.len(), reparsed.len());
    Ok(())
}

// --- rev1221g / rev1221h pins: Concrete placeholder bounds, memo separation, unfold, union fn dispatch ---

run!(
    generic_wrapper_concrete_bound_accepted,
    r#"{
        trait Inner { val inner: fn(self) -> string };
        impl<'a: Concrete> Inner for Array<'a> { let inner = |self| "i" };
        trait Show { val show: fn(self) -> string };
        impl<'e: Concrete> Show for Array<'e> { let show = |self| "a" };
        trait Deep { val deep: fn(self) -> string };
        impl<'e: Inner> Deep for Array<'e> { let deep = |self| "d" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let h = 'c: Deep |x: 'c| Deep::deep(x);
        let f1 = |x| g([[x]]);
        let f2 = 'z: Concrete |x: 'z| g([(x, 1)]);
        let f3 = |x| h([[[x]]]);
        (f1("a"), f2("a"), f3("a"))
    }"#,
    prints("[\"a\", \"a\", \"d\"]");
    FuseExpect::Jit
);

run!(
    concrete_bound_empty_nested_array_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Concrete> Show for Array<'e> { let show = |self| "a" };
        Show::show([[]])
    }"#,
    refused("Show does not contain Array<Array<_>>");
    FuseExpect::None
);

run!(
    generic_wrapper_concrete_bound_literal_empty_array_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Concrete> Show for Array<'e> { let show = |self| "a" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g([(x, [])]);
        f("a")
    }"#,
    refused("Show");
    FuseExpect::None
);

run!(
    generic_wrapper_concrete_memo_separates_open_and_bottom_refused,
    r#"{
        trait Inner { val inner: fn(self) -> string };
        impl<'a: Concrete> Inner for Array<'a> { let inner = |self| "i" };
        impl<'a: Inner, 'b: Inner> Inner for ('a, 'b) { let inner = |self| "p" };
        trait Show { val show: fn(self) -> string };
        impl<'e: Inner> Show for Array<'e> { let show = |self| "s" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g([([[x]], [[]])]);
        0
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    generic_wrapper_concrete_bound_forced_bottom_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a: Concrete, 'b> Show for ('a, Array<'b>, Array<'b>) { let show = |self| "a" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| { let a = [x]; let e = []; g((a, a, e)) };
        0
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    generic_wrapper_unfold_struct_union_field_accepted,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for { cb: i64, y: 'e } { let show = |self| "i" };
        impl<'e: Any> Show for { cb: null, y: 'e } { let show = |self| "n" };
        let v: [i64, null] = 1;
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g({ cb: v, y: x });
        f("s")
    }"#,
    prints("\"i\"");
    FuseExpect::Jit
);

run!(
    generic_wrapper_unfold_open_select_union_accepted,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for (Array<'e>, i64) { let show = |self| "a" };
        impl Show for (null, i64) { let show = |self| "n" };
        impl<'e: Any> Show for { a: Array<'e>, b: i64 } { let show = |self| "sa" };
        impl Show for { a: null, b: i64 } { let show = |self| "sn" };
        let b = true;
        let g = 'c: Show |x: 'c| Show::show(x);
        let ft = |x| g((select b { true => [x], false => null }, 1));
        let fs = |x| g({ a: select b { true => [x], false => null }, b: 1 });
        (ft("s"), fs("s"))
    }"#,
    prints("[\"a\", \"sa\"]");
    FuseExpect::Jit
);

run!(
    generic_wrapper_unfold_open_select_missing_impl_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Any> Show for (Array<'e>, i64) { let show = |self| "a" };
        let b = true;
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g((select b { true => [x], false => null }, 1));
        0
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    generic_wrapper_concrete_ref_fn_arg_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'e: Show> Show for Array<'e> { let show = |self| "a" };
        impl<'e: Concrete> Show for &'e { let show = |self| "r" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |x| g([&x]);
        f(|q: i64| q)
    }"#,
    refused("Show");
    FuseExpect::None
);

run!(
    union_trait_dispatch_fn_member_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for fn(q: i64) -> i64 { let show = |self| "f" };
        impl Show for null { let show = |self| "n" };
        let v: [fn(q: i64) -> i64, null] = |q: i64| q;
        Show::show(v)
    }"#,
    refused("select v { null as _ => .., f => Show::show(f) }");
    FuseExpect::None
);

#[tokio::test]
async fn union_trait_dispatch_fn_holding_members_refused() -> Result<()> {
    for (name, src, expected, forbidden) in [
        (
            "array_holding_fn",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for Array<fn(q: i64) -> i64> { let show = |self| "a" };
                impl Show for null { let show = |self| "n" };
                let v: [Array<fn(q: i64) -> i64>, null] = [|q: i64| q];
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "struct_holding_fn",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for { f: fn(q: i64) -> i64 } { let show = |self| "s" };
                impl Show for null { let show = |self| "n" };
                let v: [{ f: fn(q: i64) -> i64 }, null] = { f: |q: i64| q };
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "variant_holding_fn",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for `A(fn(q: i64) -> i64) { let show = |self| "v" };
                impl Show for null { let show = |self| "n" };
                let v: [`A(fn(q: i64) -> i64), null] = `A(|q: i64| q);
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "abstract_param_holding_fn",
            r#"{
                type Bx<'a> = Abstract<'a>;
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Bx<'e> { let show = |self| "b" };
                impl Show for null { let show = |self| "n" };
                let v: [Bx<fn(q: i64) -> i64>, null] = Bx(|q: i64| q);
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "abstract_phantom_param_holding_fn",
            r#"{
                type Ph<'a> = Abstract<i64>;
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Ph<'e> { let show = |self| "p" };
                impl Show for null { let show = |self| "n" };
                let v: [Ph<fn(q: i64) -> i64>, null] = Ph(1);
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "array_of_abstract_param_holding_fn",
            r#"{
                type Bx<'a> = Abstract<'a>;
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Array<Bx<'e>> { let show = |self| "a" };
                impl Show for null { let show = |self| "n" };
                let v: [Array<Bx<fn(q: i64) -> i64>>, null] = [Bx(|q: i64| q)];
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "through_trait_bounded_fn",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for fn(q: i64) -> i64 { let show = |self| "f" };
                impl Show for null { let show = |self| "n" };
                let g = 'c: Show |x: 'c| Show::show(x);
                let v: [fn(q: i64) -> i64, null] = |q: i64| q;
                g(v)
            }"#,
            "select v { null as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "declared_union_bound_with_parameterized_array_impl",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Array<'e> { let show = |self| "a" };
                impl Show for null { let show = |self| "n" };
                let g = 'c: [Array<fn(q: i64) -> i64>, null] |x: 'c| Show::show(x);
                let v: [Array<fn(q: i64) -> i64>, null] = [|q: i64| q];
                g(v)
            }"#,
            "the body needs 'c within Show",
            None,
        ),
        (
            "declared_union_bound_with_parameterized_abstract_impl",
            r#"{
                type Bx<'a> = Abstract<'a>;
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Bx<'e> { let show = |self| "b" };
                impl Show for null { let show = |self| "n" };
                let g = 'c: [Bx<fn(q: i64) -> i64>, null] |x: 'c| Show::show(x);
                let v: [Bx<fn(q: i64) -> i64>, null] = Bx(|q: i64| q);
                g(v)
            }"#,
            "the body needs 'c within Show",
            None,
        ),
        (
            "three_member_union_lists_all_other_members",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for fn(q: i64) -> i64 { let show = |self| "f" };
                impl Show for null { let show = |self| "n" };
                impl Show for i64 { let show = |self| "i" };
                let v: [fn(q: i64) -> i64, null, i64] = |q: i64| q;
                Show::show(v)
            }"#,
            "i64 as _ => .., null as _ => .., f => Show::show(f)",
            None,
        ),
        (
            "multi_method_trait_omits_wrong_method_name",
            r#"{
                trait Show {
                    val name: fn(self) -> string;
                    val show: fn(self) -> string
                };
                impl Show for fn(q: i64) -> i64 {
                    let name = |self| "nf";
                    let show = |self| "f"
                };
                impl Show for null {
                    let name = |self| "nn";
                    let show = |self| "n"
                };
                let v: [fn(q: i64) -> i64, null] = |q: i64| q;
                Show::show(v)
            }"#,
            "select v { null as _ => .., f => .. }",
            Some("Show::name"),
        ),
        (
            "tuple_containing_abstract_param_fn_union",
            r#"{
                type Bx<'a> = Abstract<'a>;
                trait Show { val show: fn(self) -> string };
                impl<'e: Any> Show for Bx<'e> { let show = |self| "b" };
                impl Show for null { let show = |self| "n" };
                impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| Show::show(self.0) };
                let v: [Bx<fn(q: i64) -> i64>, null] = Bx(|q: i64| q);
                Show::show((v, null))
            }"#,
            "select v { (null, null) as _ => .., f => Show::show(f) }",
            None,
        ),
        (
            "two_fn_holding_members_omits_select_suggestion",
            r#"{
                trait Show { val show: fn(self) -> string };
                impl Show for fn(q: i64) -> i64 { let show = |self| "f" };
                impl Show for Array<fn(q: i64) -> i64> { let show = |self| "a" };
                impl Show for null { let show = |self| "n" };
                let v: [fn(q: i64) -> i64, Array<fn(q: i64) -> i64>, null] = |q: i64| q;
                Show::show(v)
            }"#,
            "which a runtime test cannot match",
            Some("select v {"),
        ),
    ] {
        let msg =
            graphix_package_core::testing::refusal(src, crate::TEST_REGISTER).await?;
        assert!(msg.contains(expected), "{name}: expected `{expected}` in `{msg}`");
        if let Some(bad) = forbidden {
            assert!(!msg.contains(bad), "{name}: unexpected `{bad}` in `{msg}`");
        }
    }
    Ok(())
}

run!(
    union_trait_dispatch_abstract_fn_accepted,
    r#"{
        type Wrap = Abstract<fn(q: i64) -> i64>;
        type Bx<'a> = Abstract<'a>;
        trait Show { val show: fn(self) -> string };
        impl Show for Wrap { let show = |self| "w" };
        impl<'e: Any> Show for Bx<'e> { let show = |self| "b" };
        impl Show for null { let show = |self| "n" };
        let x = 1;
        let v1: [Wrap, null] = Wrap(|q: i64| q);
        let v2: [Bx<&i64>, null] = Bx(&x);
        (Show::show(v1), Show::show(v2))
    }"#,
    prints("[\"w\", \"b\"]");
    FuseExpect::Jit
);

run!(
    trait_may_hold_unfolds_scheme_lowers_in_composite,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for (i64, null) { let show = |self| "in" };
        impl Show for (string, null) { let show = |self| "sn" };
        let g = 'c: Show |x: 'c| Show::show(x);
        let f = |n: i64, y| {
            let u = select n { 0 => y, 1 => 1, _ => "s" };
            g((u, null))
        };
        f(0, 2)
    }"#,
    prints("\"in\"");
    FuseExpect::Jit
);
