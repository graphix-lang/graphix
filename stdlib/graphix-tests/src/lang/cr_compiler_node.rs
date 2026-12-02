use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused},
};
use netidx::publisher::Value;

// A shared cell across nested call arguments cannot widen after an earlier argument
// commits it to a narrower type.

run!(
    shared_cell_declared_tvar_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let st = never();
    let h = |x: 'a, y: 'a| -> 'a { st <- y; st };
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("outside the definition");
    FuseExpect::None
);

run!(
    shared_cell_unannotated_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let st = never();
    let h = |x, y| { st <- y; st };
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    shared_cell_one_instance_factory_refused,
    r#"{
    let n: [i64, null] = null;
    let mk = |z| |x, y| y;
    let h = mk(0);
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("does not contain");
    FuseExpect::None
);

// Widening a generic call over a tuple holding an unannotated closure keeps the
// closure's parameter and return cells tied to the wider sibling in both element orders.

run!(
    widen_keeps_open_fn_cells_second_elem,
    r#"{
    let n: [i64, null] = null;
    let g: fn(q: i64) -> i64 = |q: i64| q;
    let f = |x: 'a, y: 'a| -> 'a x;
    let st = never();
    let h = |q| { st <- q; st };
    let r = f((1, h), (n, g));
    st <- "s";
    (r.1)(3) + 1
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    widen_keeps_open_fn_cells_first_elem,
    r#"{
    let n: [i64, null] = null;
    let g: fn(q: i64) -> i64 = |q: i64| q;
    let f = |x: 'a, y: 'a| -> 'a x;
    let st = never();
    let h = |q| { st <- q; st };
    let r = f((h, 1), (g, n));
    st <- "s";
    (r.0)(3) + 1
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// An omitted labeled default checked outside its enclosing generic factory must not
// settle the factory's declared type variable to bottom.

run!(
    omitted_default_preserves_enclosing_scheme_tvar,
    r#"{
    let len = |v: Array<'q>| array::len(v);
    let mk = |x: 'a| |#pre: i64 = len([x]), y: i64| (pre, y);
    let a = mk(1);
    a(2)
}"#,
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    omitted_default_hidden_by_annotation_preserves_scheme_tvar,
    r#"{
    let len = |v: Array<'q>| array::len(v);
    let mk = |x: 'a| |#pre: i64 = len([x]), y: i64| (pre, y);
    let a: fn(y: i64) -> (i64, i64) = mk(1);
    a(2)
}"#,
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    omitted_default_trait_call_preserves_scheme_tvar,
    r#"{
    trait Show {
        val show: fn(self) -> string;
    };
    impl Show for i64 {
        let show = |x| "[x]"
    };
    let mk = |x: Show| |#pre: string = Show::show(x), y: i64| (pre, y);
    let a = mk(1);
    a(2)
}"#,
    prints(r#"["1", i64:2]"#);
    FuseExpect::None
);

// An arm over an `Any` scrutinee cannot narrow an untested bind to a reference or
// an abstract type.

run!(
    any_arm_deciding_readonly_ref_refused,
    r#"{
    let f = |x: Any| select x { (r, n) => { let q: &i64 = r; *q + n }, _ => 0 };
    let s = "str";
    let v: Any = (&s, 1);
    f(v)
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_guard_deciding_ref_refused,
    r#"{
    let f = |x: Any| select x { (r, n) if *r == 1 => 0, _ => 0 };
    let s = "str";
    let v: Any = (&s, 1);
    f(v)
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_written_tvar_deciding_ref_refused,
    r#"{
    let f = |x: Any| select x { ('a, i64) as (r, n) => { *r <- n + 1; 0 }, _ => 0 };
    let s = "str";
    let v: Any = (&mut s, 1);
    f(v)
}"#,
    refused("expected a reference not Any");
    FuseExpect::None
);

run!(
    any_arm_deciding_graphix_abstract_refused,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: Any| select x { (a, b) => { let q: W<i64> = a; q.0 + 1 }, _ => 0 };
    let v: Any = (W("s"), 1);
    f(v)
}"#,
    refused("W<i64> does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_deciding_rust_abstract_refused,
    r#"{
    use sys::io;
    let f = |x: Any| select x { (a, b) => { let q: io::Stdout = a; "a Stdout" }, _ => "other" };
    let v: Any = (io::stdin(1), 1);
    f(v)
}"#,
    refused("io::Stdout does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_abstract_ctor_widest_payload_refused,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: Any| select x { W(a) => a + 1, _ => 0 };
    let v: Any = W("s");
    f(v)
}"#,
    refused("i64 does not contain Any");
    FuseExpect::None
);

// `_` in a written type test stands for any value there, never bottom.

run!(
    written_test_underscore_beside_live_member_refused,
    r#"{
    let f = |x: [`A(i64), `B]| select x { [`A(_), `B] as `A(a) => str::len(a), _ => 1 };
    f(`A(7))
}"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    written_test_underscore_over_any_refused,
    r#"{
    let f = |x: Any| select x { (_, i64) as (a, b) => str::len(a) + b, _ => 0 };
    let v: Any = (7, 1);
    f(v)
}"#,
    refused("string does not contain Any");
    FuseExpect::None
);

run!(
    written_test_underscore_whole_capture_refused,
    r#"{
    let f = |x: [(i64, i64), null]| select x {
        [(_, i64), null] as v => select v { null as _ => 0, (a, b) => str::len(a) + b },
        _ => 1
    };
    f((7, 1))
}"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    written_test_underscore_admits_real_type,
    r#"{
    let f = |x: [`A(i64), `B]| select x { [`A(_), `B] as `A(a) => a + 1, _ => 1 };
    f(`A(7))
}"#,
    is(Value::I64(8))
);
