// A function type with type variables of its own stands only as a
// definition's signature, and a function stays generic only where a
// binding names it (design/tvar_constraints.md, Generalization).

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused, refused_renumbered},
};
use netidx::publisher::Value;

const QUANTIFIED: &str = "stands only as a definition's signature";

macro_rules! refused_positions {
    ($($name:ident => $src:expr,)*) => {$(
        #[tokio::test(flavor = "current_thread")]
        async fn $name() -> Result<()> {
            super::refused_everywhere($src, QUANTIFIED).await
        }
    )*};
}

refused_positions! {
    quantified_formal_is_refused =>
        "{ let apply = |f: fn<'b: Number>(x: 'b) -> 'b| f(1); apply(|x| x) }",
    trait_parameter_in_a_formal_is_refused =>
        "{ let apply = |f: fn(x: Display) -> string| f(1); apply(|x| \"[x]\") }",
    ctor_quantifier_in_a_formal_is_refused =>
        "{ let apply = |f: fn<'c: Collection>(c: 'c) -> i64| 0; apply(|c| 0) }",
    quantified_field_is_refused =>
        "{ let s: {f: fn<'a: Any>(x: 'a) -> 'a} = {f: |x| x}; s.f(1) }",
    quantified_element_is_refused =>
        "{ let a: Array<fn<'a: Any>(x: 'a) -> 'a> = [|x| x]; 0 }",
    quantified_union_member_is_refused =>
        "{ let u: [fn<'a: Any>(x: 'a) -> 'a, null] = null; 0 }",
    quantified_let_annotation_is_refused =>
        "{ let f: fn<'a: Any>(x: 'a) -> 'a = |x| x; f(1) }",
    quantified_let_rec_annotation_is_refused =>
        "{ let rec f: fn<'a: Any>(x: 'a) -> 'a = |x| x; f(1) }",
    quantified_typedef_body_is_refused =>
        "{ type F = fn<'a: Any>(x: 'a) -> 'a; 0 }",
    trait_parameter_in_a_typedef_body_is_refused =>
        "{ type F = fn(x: Display) -> string; 0 }",
    quantified_argument_of_a_function_type_is_refused =>
        "{ let g = |h: fn(f: fn<'a: Any>(x: 'a) -> 'a) -> i64| 0; 0 }",
    quantified_result_of_a_function_type_is_refused =>
        "{ let g = |h: fn(z: i64) -> fn<'a: Any>(x: 'a) -> 'a| 0; 0 }",
    quantified_return_type_is_refused =>
        "{ let mk = |z: i64| -> fn<'a: Any>(x: 'a) -> 'a |x| x; 0 }",
    quantified_referent_is_refused =>
        "{ let g = |r: &fn<'a: Any>(x: 'a) -> 'a| 0; 0 }",
    quantified_abstract_representation_is_refused =>
        "{ type W = Abstract<fn<'a: Any>(x: 'a) -> 'a>; 0 }",
    quantified_abstract_parameter_is_refused =>
        "{ type W<'t> = Abstract<'t>; let g = |w: W<fn<'a: Any>(x: 'a) -> 'a>| 0; 0 }",
    quantified_variant_payload_is_refused =>
        "{ let g = |v: `F(fn<'a: Any>(x: 'a) -> 'a)| 0; 0 }",
    quantified_never_type_is_refused =>
        "{ let f = never<fn<'a: Any>(x: 'a) -> 'a>(); 0 }",
    quantified_bound_is_refused =>
        "{ let g = 'b: fn<'a: Any>(x: 'a) -> 'a |f: 'b| 0; 0 }",
    quantified_cast_target_is_refused =>
        "{ let v: Any = 1; cast<Array<fn<'a: Any>(x: 'a) -> 'a>>(v) }",
    quantified_type_test_is_refused =>
        "{ let v: [i64, string] = 1; select v { Array<fn<'a: Any>(x: 'a) -> 'a> as a => 0, _ => 1 } }",
    quantified_catch_annotation_is_refused =>
        "{ let r = never(); catch(e: Error<ErrChain<`F(fn<'a: Any>(x: 'a) -> 'a)>>) r <- e; 0 }",
    quantified_function_type_is_refused_before_its_bound =>
        "{ let g: fn<'b: Array<'_>>(x: 'b) -> i64 = |x| 0; g([1]) }",
    quantified_function_type_is_refused_before_a_bound_holding_a_trait =>
        "{ let g: fn<'b: Array<Display>>(x: 'b) -> i64 = |x| 0; g([1]) }",
    quantified_function_type_is_refused_before_its_parts =>
        "{ let g: fn<'b: Any>(x: Array<Display>) -> 'b = never(); 0 }",
    quantified_parameter_is_refused_before_its_bound =>
        "{ let h = |f: fn(g: fn<'b: Array<'_>>(x: 'b) -> i64) -> i64| 0; 0 }",
}

// The kept forms: a definition declares the variables its parameters use,
// and a generic function is bound by a `let` and called by name.
run!(
    a_definitions_variable_types_a_function_parameter,
    "{ let apply = 'b: Number |f: fn(x: 'b) -> 'b, x: 'b| f(x); (apply(|x| x * 2, 3), apply(|x| x * 2.0, 1.5)) }",
    prints("[i64:6, f64:3.]");
    FuseExpect::Jit
);

run!(
    a_let_bound_generic_function_is_called_at_two_types,
    "{ let f = 'a: Any |x: 'a| -> 'a x; (f(1), f(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_of_lambdas_is_generic,
    "{ let s = {f: |x| x}; (s.f(1), s.f(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_parameterized_typedef_of_a_function_type,
    "{ type F<'a> = fn(x: 'a) -> 'a; let apply = 'a: Any |f: F<'a>, x: 'a| f(x); (apply(|x| x, 1), apply(|x| x, \"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_ctor_bound_on_a_definition,
    is(Value::I64(21)),
    "/test.gx" => r#"
        use Collection::*;
        let n = 'c: Collection |c: 'c| fold(c, 0, |acc, x| acc + 1);
        let result = n([1, 2]) * 10 + n([<"x">])
    "#
);

run!(
    an_interface_val_with_a_trait_parameter,
    is(Value::I64(21)),
    "/test.gx" => r#"
        mod m;
        let result = m::csize([1, 2]) * 10 + m::csize([<"x">])
    "#,
    "/test/m.gxi" => "val csize: fn(c: Collection) -> i64",
    "/test/m.gx" => r#"
        use Collection::*;
        let csize = |c: Collection| fold(c, 0, |acc, x| acc + 1)
    "#
);

run!(
    a_trait_method_with_a_trait_parameter,
    prints(r#"["1/s", "1/2"]"#),
    "/test.gx" => r#"
        trait Sh { val sh: fn(self, c: Display) -> string };
        impl Sh for i64 { let sh = |s, c| "[s]/[c]" };
        let result = (Sh::sh(1, "s"), Sh::sh(1, 2))
    "#
);

run!(
    a_trait_method_passed_as_a_value_is_one_instance_per_use,
    prints(r#"["1/s", "1/2"]"#),
    "/test.gx" => r#"
        trait Sh { val sh: fn(self, c: Display) -> string };
        impl Sh for i64 { let sh = |s, c| "[s]/[c]" };
        let ap = |f: fn(s: i64, c: string) -> string| f(1, "s");
        let bp = |f: fn(s: i64, c: i64) -> string| f(1, 2);
        let result = (ap(Sh::sh), bp(Sh::sh))
    "#
);

run!(
    a_nested_quantified_signature_in_an_interface_val_is_refused,
    refused(QUANTIFIED),
    "/test.gx" => "mod m; let result = m::c.f(1)",
    "/test/m.gxi" => "val c: {f: fn<'b: Any>(x: 'b) -> 'b}",
    "/test/m.gx" => "let c = {f: |x| x}"
);

run!(
    a_quantified_parameter_of_a_trait_method_is_refused,
    refused(QUANTIFIED),
    "/test.gx" => r#"
        trait T { val m: fn(self, f: fn<'a: Any>(x: 'a) -> 'a) -> i64 };
        let result = 0
    "#
);

run!(
    an_interface_val_quantified_at_its_top,
    prints(r#"[i64:1, "s"]"#),
    "/test.gx" => "mod m; let result = (m::g(1), m::g(\"s\"))",
    "/test/m.gxi" => "val g: fn<'a: Any>(x: 'a) -> 'a",
    "/test/m.gx" => "let g = |x| x"
);

run!(
    a_parenthesized_lambda_in_a_holder_is_generic,
    "{ let k = {p: (|x| x)}; (k.p(1), k.p(true)) }",
    prints("[i64:1, true]");
    FuseExpect::None
);

run!(
    a_parenthesized_lambda_in_a_tuple_holder_is_generic,
    "{ let k = ((|x| x), 1); (k.0(1), k.0(true)) }",
    prints("[i64:1, true]");
    FuseExpect::None
);

run!(
    a_parenthesized_generic_name_in_a_holder_is_generic,
    "{ let f = |x| x; let k = {p: (f)}; (k.p(1), k.p(true)) }",
    prints("[i64:1, true]");
    FuseExpect::None
);

// The ML rule: a function value no binding names is one instance.
run!(
    a_callbacks_result_is_one_instance,
    "{ let fs = array::map([1], |r| |x| x); let g = fs[0]$; (g(1), g(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

run!(
    a_callbacks_result_takes_its_one_type,
    "{ let fs = array::map([1], |r| |x| x); let g = fs[0]$; (g(1), g(2)) }",
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    a_generic_binding_read_into_a_callbacks_result_is_one_instance,
    "{ let id = |x| x; let fs = array::map([1], |r| id); let g = fs[0]$; (g(1), g(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

// A callback's result written into an outer binding holds the enclosing
// function's parameter type, so that function is one type in it.
run!(
    a_callbacks_result_in_an_outer_binding_is_the_callers_type,
    "{ type W<'t> = Abstract<'t>; let y = never(); \
     let g = |x| { y <- array::map([x], |e| W(e)); x }; \
     let b = g(\"s\"); select y { [w, ..] => w.0 + 1, _ => 0 } }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    a_named_callbacks_result_in_an_outer_binding_is_the_callers_type,
    "{ type W<'t> = Abstract<'t>; let y = never(); let mkw = |e| W(e); \
     let g = |x| { y <- array::map([x], mkw); x }; \
     let b = g(\"s\"); select y { [w, ..] => w.0 + 1, _ => 0 } }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    a_callbacks_result_in_an_outer_binding_takes_its_one_type,
    "{ type W<'t> = Abstract<'t>; let y = never(); \
     let g = |x| { y <- array::map([x], |e| W(e)); x }; \
     let b = g(1); select y { [w, ..] => w.0 + 1, _ => 0 } }",
    is(Value::I64(2));
    FuseExpect::Jit
);

run!(
    a_function_writing_a_callbacks_result_out_stays_generic,
    "{ type W<'t> = Abstract<'t>; let y = never(); \
     let g = |x| { y <- array::map([x], |e| W(e)); x }; (g(1), g(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    a_functions_result_is_one_instance,
    "{ let mk = |z| 'a: Number |x: 'a| x; let h = mk(0); (h(1), h(1.5)) }",
    prints("[i64:1, f64:1.5]");
    FuseExpect::None
);

run!(
    a_field_of_a_calls_result_is_one_instance,
    "{ let mk = |z| {f: |x| x}; let h = mk(0).f; (h(1), h(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

run!(
    each_call_of_a_maker_is_an_instance_of_its_own,
    "{ let mk = |z| |x| x; let a = mk(0); let b = mk(0); (a(1), b(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_projection_of_a_tuple_literal_is_generic,
    "{ let id = |x| x; let k = (id, 1).0; (k(1), k(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

// A let names what its value reads: past parentheses and a block's final
// expression, a lambda, a generalized binding, or a field or tuple of one.
run!(
    a_field_of_a_generic_binding_is_generic,
    "{ let s = {g: |x| x}; let j = s.g; (j(1), j(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_tuple_field_of_a_generic_binding_is_generic,
    "{ let t = (|x| x, 1); let j = t.0; (j(1), j(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_nested_field_of_a_generic_binding_is_generic,
    "{ let u = {a: {g: |x| x}}; let j = u.a.g; (j(1), j(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_block_whose_value_is_a_lambda_is_generic,
    "{ let f = { let n = 1; |x| x }; (f(1), f(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_block_whose_value_is_a_generic_name_is_generic,
    "{ let g = |x| x; let f = { let n = 1; g }; (f(1), f(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_parenthesized_block_whose_value_is_a_field_read_is_generic,
    "{ let s = {g: |x| x}; let j = ({ let n = 1; (s).g }); (j(1), j(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_holder_of_a_field_read_is_generic,
    "{ let s = {g: |x| x}; let u = {h: { let n = 1; s.g }}; (u.h(1), u.h(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_reference_to_a_generic_function_is_one_instance,
    "{ let f = |x| x; let r = &f; ((*r)(1), (*r)(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

run!(
    a_reference_to_a_generic_function_takes_its_one_type,
    "{ let f = |x| x; let r = &f; ((*r)(1), (*r)(2)) }",
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    a_written_field_alias_is_one_instance,
    "{ let s = {g: |x| x}; let j = s.g; j <- |x| x; (j(1), j(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

run!(
    a_written_field_alias_takes_its_one_type,
    "{ let s = {g: |x| x}; let j = s.g; j <- |x| x; (j(1), j(2)) }",
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    an_interface_val_implemented_by_a_field_read,
    prints(r#"[i64:1, "s"]"#),
    "/test.gx" => r#"
        mod m;
        let result = (m::f(1), m::f("s"))
    "#,
    "/test/m.gxi" => r#"
        val f: fn(x: 'a) -> 'a
    "#,
    "/test/m.gx" => r#"
        let s = {g: |x| x};
        let f = s.g
    "#; FuseExpect::None);

// A let of a module without an interface that a write from outside names
// (`&mut m::j`, `m::j <-`, through an import) is written, so one instance,
// whatever generic form its value takes.
macro_rules! written_from_outside {
    ($($name:ident => $body:expr, $test:expr,)*) => {$(
        run!(
            $name,
            refused("does not contain string"),
            "/test.gx" => $test,
            "/test/m.gx" => $body
        );
    )*};
}

const WRITTEN_J: &str = "mod m; let r = &mut m::j; *r <- |x: i64| x + 1; \
     let result = (m::j(1), m::j(\"s\"))";

written_from_outside! {
    a_module_s_field_alias_a_parent_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g", WRITTEN_J,
    a_module_s_function_alias_a_parent_writes_is_one_instance =>
        "let f = |x| x; let j = f", WRITTEN_J,
    a_module_s_block_alias_a_parent_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = { let n = 1; s.g }", WRITTEN_J,
    a_module_s_holder_a_parent_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s",
        "mod m; let r = &mut m::j; *r <- {g: |x: i64| x + 1}; \
         let result = (m::j.g(1), m::j.g(\"s\"))",
    a_module_s_alias_a_parent_imports_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; use m::j; let r = &mut j; *r <- |x: i64| x + 1; \
         let result = (j(1), j(\"s\"))",
    a_module_a_parent_aliases_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; use m as q; let r = &mut q::j; *r <- |x: i64| x + 1; \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_a_parent_aliases_through_self_and_writes_is_one_instance =>
        "let f = |x| x; let j = f",
        "mod m; use self::m as q; let r = &mut q::j; *r <- |x: i64| x + 1; \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_s_holder_a_parent_aliases_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s",
        "mod m; use m as q; let r = &mut q::j; *r <- {g: |x: i64| x + 1}; \
         let result = (m::j.g(1), m::j.g(\"s\"))",
    a_module_a_parent_s_block_aliases_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; let z = { use m as q; let r = &mut q::j; *r <- |x: i64| x + 1; 0 }; \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_a_parent_s_seq_step_aliases_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; use m as q; let result = seq { let rj = &mut q::j; \
         *rj <- |x: i64| x + 1; let a = 0; (m::j(1), m::j(\"s\")) }",
    a_module_a_parent_s_block_globs_over_a_let_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; let j = |x: i64| x; \
         let z = { use m::*; let r = &mut j; *r <- |x: i64| x + 1; 0 }; \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_s_function_alias_a_parent_s_block_globs_over_a_let_and_writes_is_one_instance =>
        "let f = |x| x; let j = f",
        "mod m; let j = |x: i64| x; \
         let z = { use m::*; let r = &mut j; *r <- |x: i64| x + 1; 0 }; \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_a_parent_s_seq_statement_globs_over_a_let_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g",
        "mod m; let j = |x: i64| x; let result = seq { \
         { use m::*; let r = &mut j; *r <- |x: i64| x + 1 }; (m::j(1), m::j(\"s\")) }",
}

// A name a pattern takes out of a generalized binding, which something
// writes, is one instance its uses and writers share; the pattern's other
// names keep the scheme.
macro_rules! destructured_and_written {
    ($($name:ident => $test:expr, $says:expr,)*) => {$(
        run!($name, $test, refused($says); FuseExpect::None);
    )*};
}

destructured_and_written! {
    a_struct_name_taken_from_a_holder_and_written_is_one_instance =>
        "{ let s = {f: |x| x, n: 1}; let {f, n} = s; let a = f(\"a\"); \
           f <- |x: i64| x + 1; a }",
        "i64 does not contain string",
    a_name_taken_from_a_holder_s_field_and_written_is_one_instance =>
        "{ let s = {a: {f: |x| x, n: 1}}; let {f, n} = s.a; let a = f(\"a\"); \
           f <- |x: i64| x + 1; a }",
        "i64 does not contain string",
    a_name_taken_from_a_holder_s_element_and_written_is_one_instance =>
        "{ let s = ((|x| x, 1), 2); let (f, n) = s.0; let a = f(\"a\"); \
           f <- |x: i64| x + 1; a }",
        "i64 does not contain string",
    a_capture_of_a_holder_written_is_one_instance =>
        "{ let s = {f: |x| x, n: 1}; let u@ {f, n} = s; let a = u.f(\"a\"); \
           u <- {f: |x: i64| x + 1, n: 2}; a }",
        "i64 does not contain string",
    a_seq_step_s_name_taken_from_a_literal_and_written_is_one_instance =>
        "seq { let (g, k) = (|x| x, |y| y); let h = |z| g(z); let a = h(\"s\"); \
           let rg = &mut g; *rg <- |x: i64| x + 100; let b = 1; let c = 2; (a, h(\"t\")) }",
        "i64 does not contain string",
}

run!(
    a_literal_s_name_beside_a_written_one_is_generic,
    r#"{ let (f, n) = (|x| x, 1); n <- 2; (f(1), f("s")) }"#,
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_name_taken_from_a_holder_beside_a_written_one_is_generic,
    "{ let s = {f: |x| x, g: |y| y}; let {f, g} = s; f <- |x: i64| x + 1; \
       (f(1), g(\"s\"), g(2)) }",
    prints(r#"[i64:1, "s", i64:2]"#);
    FuseExpect::None
);

run!(
    a_struct_name_taken_from_a_holder_and_written_takes_its_one_type,
    "{ let s = {f: |x| x, n: 1}; let {f, n} = s; f <- |x: i64| x + 1; (f(1), n) }",
    prints("[i64:1, i64:1]");
    FuseExpect::None
);

// A function body compiles after the definitions it reads are checked: a
// write in it the block's walk does not see finds the binding generic, so
// what it writes must be as general.
macro_rules! written_after_the_check {
    ($($name:ident => $test:expr,)*) => {$(
        run!(
            $name,
            refused_renumbered(
                "test::m::j is fn(x: '_0: unbound within '_1: unbound) -> '_1: unbound, \
                 a generic binding, so what is written to it must be as general, and \
                 '_2: unbound within fn(x: '_0_1: unbound within '_1_1: unbound) -> \
                 '_1_1: unbound is not: it holds a type variable of the code around the \
                 write; to write it at one type, write that type on its let"
            ),
            "/test.gx" => $test,
            "/test/m.gx" => "let s = {g: |x| x}; let j = s.g"
        );
    )*};
}

// A refused write names the binding it reached by its module path, and a
// package's binding, which the program cannot annotate, gets no hint.
run!(
    a_write_a_glob_sends_to_a_package_s_binding_names_it,
    r#"{
        let s = {f: |x| x};
        let len = s.f;
        let r = { use array::*; let g = |v: i64| { len <- |x: i64| x + 1; v }; g(1) };
        (len("a"), r)
    }"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let e = format!("{e:#}");
        e.contains("array::len is fn(a: Array<'a: unbound>) -> i64, a generic binding, \
                    so what is written to it must be as general, and fn(x: i64) -> i64 \
                    is not")
            && !e.contains("to write it at one type")
    })
);

written_after_the_check! {
    a_module_s_alias_a_parent_s_lambda_writes_is_held_to_its_scheme =>
        "mod m; let set = |v| { m::j <- v; null }; let z = set(|x: i64| x + 1); \
         let result = (m::j(1), m::j(\"s\"))",
    a_module_s_alias_a_parent_s_lambda_writes_through_an_alias_is_held_to_its_scheme =>
        "mod m; use m as q; let set = |v| { q::j <- v; null }; \
         let z = set(|x: i64| x + 1); let result = (m::j(1), m::j(\"s\"))",
}

run!(
    a_module_s_annotated_alias_a_parent_s_lambda_writes_takes_its_one_type,
    prints("[i64:1, i64:0]"),
    "/test.gx" => "mod m; let set = |v| { m::j <- v; 0 }; let z = set(|x: i64| x + 1); \
                   let result = (m::j(1), z)",
    "/test/m.gx" => "let s = {g: |x| x}; let j: fn(x: i64) -> i64 = s.g"; FuseExpect::None
);

// A glob in a nested block names what it provides before a let outside
// the block: the module's let, not the parent's, is written.
run!(
    a_parent_s_let_a_nested_glob_shadows_is_generic,
    prints(r#"[i64:1, "s", i64:5]"#),
    "/test.gx" => "mod m; let s = {g: |x| x}; let j = s.g; \
                   let z = { use m::*; let r = &mut j; *r <- |x: i64| x; 0 }; \
                   let result = (j(1), j(\"s\"), m::j(5))",
    "/test/m.gx" => "let j = |x: i64| x"; FuseExpect::None
);

run!(
    a_parent_s_let_a_nested_glob_of_an_interface_shadows_is_generic,
    prints(r#"[i64:1, "s", i64:0]"#),
    "/test.gx" => "mod m; let s = {g: |x| x}; let j = s.g; \
                   let z = { use m::*; let r = &mut j; *r <- |x: i64| x + 1; 0 }; \
                   let result = (j(1), j(\"s\"), z)",
    "/test/m.gxi" => "val j: fn(x: i64) -> i64",
    "/test/m.gx" => "let j = |x: i64| x"; FuseExpect::None
);

// A write in a module's function body compiles at its definition's check,
// after the parent's lets: a glob in the block around the `mod` hides
// nothing from it, and it is held to one instance.
run!(
    a_module_s_function_body_writes_past_a_nested_glob_is_one_instance,
    prints("[i64:1, i64:1]"),
    "/test.gx" => "let s = {f: |x| x}; let j = s.f; \
                   let r = { use array::*; mod m; m::n }; \
                   let result = (j(1), r)",
    "/test/m.gx" => "let g = |v: i64| { super::j <- |x: i64| x + 1; v }; let n = g(1)";
    FuseExpect::None
);

run!(
    a_module_s_function_body_writes_through_an_import_past_a_nested_glob,
    prints("[i64:1, i64:1]"),
    "/test.gx" => "let s = {f: |x| x}; let j = s.f; \
                   let r = { use array::*; mod m; m::n }; \
                   let result = (j(1), r)",
    "/test/m.gx" => "use super::j; \
                     let g = |v: i64| { let w = &mut j; *w <- |x: i64| x + 1; v }; \
                     let n = g(1)";
    FuseExpect::None
);

// A `use` of a value named like a module leaves the module's name alone.
run!(
    a_module_a_value_import_shares_the_name_of_is_written_through_it,
    refused("does not contain string"),
    "/test.gx" => "mod m; mod n; use n::m; let r = &mut m::j; *r <- |x: i64| x + 1; \
                   let result = (m::j(1), m::j(\"s\"), m)",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g",
    "/test/n.gx" => "let m = 3"
);

run!(
    a_module_a_value_import_shares_the_name_of_takes_its_one_type,
    prints("[i64:1, i64:2, i64:3]"),
    "/test.gx" => "mod m; mod n; use n::m; let r = &mut m::j; *r <- |x: i64| x; \
                   let result = (m::j(1), m::j(2), m)",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g",
    "/test/n.gx" => "let m = 3"; FuseExpect::None
);

// A nested block's `self::` import names the module's own let.
macro_rules! written_through_self {
    ($($name:ident => $test:expr,)*) => {$(
        run!($name, refused("does not contain string"), "/test.gx" => $test);
    )*};
}

written_through_self! {
    a_let_a_nested_block_imports_through_self_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g; \
         let z = { use self::j as k; let r = &mut k; *r <- |x: i64| x + 1; 0 }; \
         let result = (j(1), j(\"s\"), z)",
    a_let_a_nested_block_globs_through_self_and_writes_is_one_instance =>
        "let s = {g: |x| x}; let j = s.g; \
         let z = { let j = 2; { use self::*; let r = &mut j; *r <- |x: i64| x + 1; 0 } }; \
         let result = (j(1), j(\"s\"), z)",
}

// A write in a `seqq`'s flush is a writer as any other.
run!(
    a_holder_a_seqq_flush_writes_is_one_instance,
    "{ let s = {g: |x| x}; let j = s.g; \
       let v = seqq 1; flush({ let r = &mut j; *r <- |x: i64| x + 1; never<bool>() }) { 1 }; \
       (j(1), j(\"s\"), v) }",
    refused("does not contain string");
    FuseExpect::None
);

run!(
    a_holder_a_seqq_flush_writes_takes_its_one_type,
    "{ let s = {g: |x| x}; let j = s.g; \
       let v = seqq 1; flush({ let r = &mut j; *r <- |x: i64| x; never<bool>() }) { 1 }; \
       (j(1), j(2), v) }",
    prints("[i64:1, i64:2, i64:1]");
    FuseExpect::Jit
);

// The same through a submodule a parent imports, or a glob that brings
// it in.
macro_rules! written_into_submodule {
    ($($name:ident => $test:expr,)*) => {$(
        run!(
            $name,
            refused("does not contain string"),
            "/test.gx" => $test,
            "/test/m.gx" => "mod k",
            "/test/m/k.gx" => "let s = {g: |x| x}; let j = s.g"
        );
    )*};
}

written_into_submodule! {
    a_submodule_a_parent_imports_and_writes_is_one_instance =>
        "mod m; use m::k; let r = &mut k::j; *r <- |x: i64| x + 1; \
         let result = (m::k::j(1), m::k::j(\"s\"))",
    a_submodule_a_parent_globs_and_writes_is_one_instance =>
        "mod m; use m::*; let r = &mut k::j; *r <- |x: i64| x + 1; \
         let result = (m::k::j(1), m::k::j(\"s\"))",
}

// A module without an interface inside one with an interface.
run!(
    a_submodule_of_an_interface_module_a_parent_writes_is_one_instance,
    refused("does not contain string"),
    "/test.gx" => "mod m; let r = &mut m::k::j; *r <- |x: i64| x + 1; \
                   let result = (m::k::j(1), m::k::j(\"s\"))",
    "/test/m.gxi" => "mod k",
    "/test/m.gx" => "mod k",
    "/test/m/k.gx" => "let f = |x| x; let j = f"
);

// And from a module beside it, by any import of it.
macro_rules! written_by_a_sibling {
    ($($name:ident => $sibling:expr,)*) => {$(
        run!(
            $name,
            refused("does not contain string"),
            "/test.gx" => "mod m; mod n; let result = (m::j(1), m::j(\"s\"))",
            "/test/m.gx" => "let s = {g: |x| x}; let j = s.g",
            "/test/n.gx" => $sibling
        );
    )*};
}

written_by_a_sibling! {
    a_module_a_sibling_globs_and_writes_is_one_instance =>
        "use super::m::*; let r = &mut j; *r <- |x: i64| x + 1",
    a_module_a_sibling_imports_and_writes_is_one_instance =>
        "use super::m; let r = &mut m::j; *r <- |x: i64| x + 1",
    a_module_a_sibling_aliases_and_writes_is_one_instance =>
        "use super::m as q; let r = &mut q::j; *r <- |x: i64| x + 1",
    a_module_a_sibling_globs_its_parent_and_writes_is_one_instance =>
        "use super::*; let r = &mut m::j; *r <- |x: i64| x + 1",
    a_module_a_sibling_writes_through_chained_globs_is_one_instance =>
        "use super::*; use array::*; use list::*; use map::*; use str::*; \
         use re::*; use rand::*; let r = &mut m::j; *r <- |x: i64| x + 1",
    a_module_a_sibling_s_block_globs_over_a_let_and_writes_is_one_instance =>
        "let j = |x: i64| x; \
         let go = { use super::m::*; let r = &mut j; *r <- |x: i64| x + 1; 1 }",
}

run!(
    a_module_s_alias_beside_one_a_sibling_writes_through_an_alias_is_generic,
    prints(r#"[i64:1, "s", i64:2]"#),
    "/test.gx" => "mod m; mod n; let result = (m::j(1), m::j(\"s\"), m::w(2))",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g; let w = s.g",
    "/test/n.gx" => "use super::m as q; let r = &mut q::w; *r <- |x: i64| x"; FuseExpect::None
);

run!(
    a_module_s_alias_a_parent_writes_takes_its_one_type,
    prints("[i64:1, i64:2]"),
    "/test.gx" => "mod m; let r = &mut m::j; *r <- |x: i64| x; \
                   let result = (m::j(1), m::j(2))",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g"; FuseExpect::None
);

run!(
    a_module_s_alias_beside_one_a_parent_writes_is_generic,
    prints(r#"[i64:1, "s", i64:2]"#),
    "/test.gx" => "mod m; let r = &mut m::w; *r <- |x: i64| x; \
                   let result = (m::j(1), m::j(\"s\"), m::w(2))",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g; let w = s.g"; FuseExpect::None
);

run!(
    a_module_s_alias_beside_one_a_parent_writes_through_an_alias_is_generic,
    prints(r#"[i64:1, "s", i64:2]"#),
    "/test.gx" => "mod m; use m as q; let r = &mut q::w; *r <- |x: i64| x; \
                   let result = (m::j(1), m::j(\"s\"), m::w(2))",
    "/test/m.gx" => "let s = {g: |x| x}; let j = s.g; let w = s.g"; FuseExpect::None
);

// A let in a seq step names what it holds as a let outside one does.
run!(
    a_holder_bound_in_a_seq_step_is_generic,
    "seq { let s = {g: |x| x}; let a = s.g(1); let b = s.g(\"s\"); (a, b) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_bound_in_a_seqq_step_is_generic,
    "seqq { let s = {g: |x| x}; (s.g(1), s.g(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_destructured_holder_in_a_seq_statement_block_is_generic,
    "seq { { let (g, n) = (|x| x, 1); (g(n), g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_of_a_steps_lambda_in_a_seq_step_is_generic,
    "seq { let f = |x| x; let s = {g: f}; (s.g(1), s.g(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

// A step reads an outer variable through its entry snapshot, which
// carries a generalized binding's scheme: nothing writes a snapshot.
run!(
    an_outer_holder_read_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { (s.g(1), s.g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    an_outer_holder_bound_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { let u = s; (u.g(1), u.g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_of_an_outer_holder_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { let u = {a: s}; let a = u.a.g(1); let b = u.a.g(\"s\"); (a, b) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_of_an_outer_holder_in_a_seq_statement_block_is_generic,
    "{ let s = {g: |x| x}; seq { { let u = {a: s}; (u.a.g(1), u.a.g(\"s\")) } } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_holder_with_a_live_part_in_a_seq_step_is_generic,
    "{ let v = 1; seq { let s = {g: |x| x, n: live(v)}; (s.g(1), s.g(\"s\"), s.n) } }",
    prints(r#"[i64:1, "s", i64:1]"#);
    FuseExpect::Jit
);

// CR claude for eric: [bug/medium] This pins a refusal that the same `let` outside a
// seq does not get. `{ let s = {g: |x| x, n: str::len("ab")}; (s.g(1), s.g("s"), s.n)
// }` checks, but the seq-step form here is refused ("i64 does not contain string"). The
// seq form checks when the part is an operator or `live`, or when the call is hoisted
// into its own step (`let n = str::len("ab"); let s = {g: |x| x, n}`). It contradicts
// this file's own rule (a let in a seq step names what it holds as a let outside one
// does) and the generalization rule in CLAUDE.md. seq_blocks.md's reason, "a call's
// result is no binding's", holds outside a seq too, where the holder stays generic.
// Either lift the limit, so the step's issued-call lowering leaves the holder's scheme
// as the snapshot and step-value forms do, and flip this pin and its twin; or rule it
// and give a reason that distinguishes the seq case in seq_blocks.md and the skill.
// probe: design/review-2026-11-16/repro/tests-lang-rest-c-seq-holder-call-part.sh
// (tests-lang-rest-c-01)
run!(
    a_holder_with_a_call_part_in_a_seq_step_is_generic,
    "seq { let s = {g: |x| x, n: str::len(\"ab\")}; (s.g(1), s.g(\"s\"), s.n) }",
    prints("[i64:1, \"s\", i64:2]");
    FuseExpect::Jit
);

run!(
    a_holder_with_a_call_part_in_a_seq_step_takes_its_one_type,
    "seq { let s = {g: |x| x, n: str::len(\"ab\")}; (s.g(1), s.g(2), s.n) }",
    prints("[i64:1, i64:2, i64:2]");
    FuseExpect::Jit
);

// The snapshot reads a holder's part that tracks a variable at the step's
// entry: `k` counts on to 3 while the step waits, and `s.n` is what it was.
run!(
    a_holder_part_a_seq_step_reads_is_its_entry_value,
    "{ let k = 0; k <- select k { 8 => never(), _ => k + 1 }; let s = {g: |x| x, n: k}; \
     seq { select live(k) { 3 => (s.g(1), s.g(\"s\"), s.n), _ => never() } } }",
    prints(r#"[i64:1, "s", i64:1]"#);
    FuseExpect::Jit
);

run!(
    a_holder_a_later_step_writes_is_one_instance,
    "{ let s = {g: |x| x}; seq { let u = s; let w = &mut u; *w <- {g: |x: i64| x + 1}; (u.g(1), u.g(\"s\")) } }",
    refused("does not contain string");
    FuseExpect::None
);

run!(
    a_holder_a_later_step_writes_takes_its_one_type,
    "{ let s = {g: |x| x}; seq { let u = s; let w = &mut u; *w <- {g: |x: i64| x + 1}; (u.g(1), u.g(2)) } }",
    prints("[i64:2, i64:3]");
    FuseExpect::Jit
);

// A later step reads a step's holder through its own entry snapshot: `h`,
// bound before the write, calls the holder as it stood at `h`'s step.
run!(
    a_lambda_over_a_step_s_holder_reads_it_at_its_step_s_entry,
    "seq { let u = (|x| x + 1, 0); let h = |z| u.0(z); let ru = &mut u; \
     *ru <- (|x| x + 100, 0); let b = 1; h(1) }",
    is(Value::I64(2));
    FuseExpect::Jit
);

// A written capture is one instance, which its readers and writers share,
// a lambda's read through its step's entry snapshot included.
run!(
    a_lambda_over_a_step_s_written_capture_is_its_one_instance,
    "seq { let u@ (g, k) = (|x| x, |y| y); let h = |z| u.0(z); let ru = &mut u; \
     *ru <- (|x: i64| x + 100, |y: i64| y); let b = 1; let c = 2; h(\"t\") }",
    refused("does not contain");
    FuseExpect::None
);

run!(
    a_lambda_over_a_step_s_written_capture_reads_it_at_its_step_s_entry,
    "seq { let u@ (g, k) = (|x| x, |y| y); let h = |z| u.0(z); let ru = &mut u; \
     *ru <- (|x: i64| x + 100, |y: i64| y); let b = 1; let c = 2; h(7) }",
    is(Value::I64(7));
    FuseExpect::Jit
);

run!(
    a_step_s_written_capture_is_one_instance,
    "seq { let u@ (g, k) = (|x| x, |y| y); let h = |z| u.0(z); let a = h(\"s\"); \
     let ru = &mut u; *ru <- (|x: i64| x + 100, |y: i64| y); let b = 1; let c = 2; \
     (a, h(\"t\"), u.0(1)) }",
    refused("does not contain");
    FuseExpect::None
);

run!(
    a_step_s_written_capture_is_its_write_after_it,
    "seq { let u@ (g, k) = (|x| x, |y| y); let h = |z| u.0(z); let a = h(5); \
     let ru = &mut u; *ru <- (|x: i64| x + 100, |y: i64| y); let b = 1; let c = 2; \
     (a, h(6), u.0(1)) }",
    prints("[i64:5, i64:6, i64:101]");
    FuseExpect::Jit
);

// A `seqq` request's capture of a generalized binding carries its scheme,
// as a step's entry snapshot does: nothing writes a queued capture.
run!(
    an_outer_holder_read_in_a_seqq_step_is_generic,
    "{ let s = {g: |x| x}; seqq 1 { (s.g(1), s.g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    an_outer_holder_read_in_a_later_seqq_step_is_generic,
    "{ let s = {g: |x| x}; seqq 1 { let a = s.g(1); let b = s.g(\"s\"); (a, b) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    each_queued_seqq_request_reads_an_outer_holder_generically,
    "{ let s = {g: |x| x}; \
       let r = seqq let n = array::iter([1, 2]) { let a = s.g(n); let b = s.g(\"s\"); (a, b, s.g(n * 10)) }; \
       let acc: Array<(i64, string, i64)> = []; acc <- r ~ array::push(acc, r); \
       select array::len(acc) { 2 => acc, _ => never() } }",
    prints(r#"[[i64:1, "s", i64:10], [i64:2, "s", i64:20]]"#);
    FuseExpect::Jit
);

run!(
    an_outer_holder_read_in_a_flushed_seqq_is_generic,
    "{ let s = {g: |x| x}; seqq 1; flush(never(s.g(false))) { let a = s.g(1); (a, s.g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

// No step calls `s.g`, so the capture stays the request's snapshot: each
// request reads its own `s.n`, and `s.g` at both types.
run!(
    each_queued_seqq_request_snapshots_an_outer_holder_generically,
    "{ let c = array::iter([1, 2, 3]); let s = {g: |x| x, n: c}; \
       let i = |f: fn(x: i64) -> i64| 1; let t = |f: fn(x: string) -> string| \"s\"; \
       let r = seqq let k = c { let w = sys::time::after_idle(duration:30.ms, k); (w, s.n, i(s.g), t(s.g)) }; \
       let acc: Array<(i64, i64, i64, string)> = []; acc <- r ~ array::push(acc, r); \
       select array::len(acc) { 3 => acc, _ => never() } }",
    prints(r#"[[i64:1, i64:1, i64:1, "s"], [i64:2, i64:2, i64:1, "s"], [i64:3, i64:3, i64:1, "s"]]"#);
    FuseExpect::Jit
);

// A capture a step writes, through a callee here, is read live: the binding
// is written, so one instance.
run!(
    a_holder_a_seqq_step_writes_is_one_instance,
    "{ let s = {g: |x| x}; let put = |v| { s <- v; 0 }; \
       seqq 1 { put({g: |x| x}); (s.g(1), s.g(\"s\")) } }",
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    a_holder_a_seqq_step_writes_takes_its_one_type,
    "{ let s: {g: fn(x: i64) -> i64} = {g: |x| x}; let put = |v| { s <- v; 0 }; \
       seqq 1 { put({g: |x| x + 1}); (s.g(1), s.g(2)) } }",
    prints("[i64:2, i64:3]");
    FuseExpect::Jit
);

// A seqq in a holder's value captures as it does anywhere: the queue's
// value is one instance of the binding, apart from the holder's copy,
// which its steps share.
run!(
    a_seqq_in_a_holders_lambda_reads_an_outer_holder_generically,
    "{ let s = {g: |x| x}; let h = {f: |k| seqq k { (s.g(1), s.g(\"s\")) }}; h.f(1) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

run!(
    a_seqq_as_a_holders_field_reads_an_outer_holder_generically,
    "{ let s = {g: |x| x}; let h = {f: |x| x, r: seqq 1 { (s.g(1), s.g(\"s\")) }}; \
       (h.r, h.f(2)) }",
    prints(r#"[[i64:1, "s"], i64:2]"#);
    FuseExpect::Jit
);

run!(
    a_seqq_in_a_holder_tuple_reads_an_outer_holder_generically,
    "{ let s = {g: |x| x}; let h = (|x| x, seqq 1 { (s.g(1), s.g(\"s\")) }); h.1 }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

// What a plain part decides of the holder's copy holds for the holder's
// other parts. A `seq` or `seqq` step reads the name as a step does
// anywhere, and decides nothing of them.
run!(
    a_plain_part_of_a_holder_decides_the_holders_copy,
    "{ let k = |p: {g: fn(x: i64) -> i64}| 0; let s = {g: |x| x}; \
       let t = {a: s, b: k(s)}; (t.a.g(\"x\"), t.b) }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

// Grouping parentheses around the holder's literal change nothing: its
// value still reads each generic name once.
run!(
    a_plain_part_of_a_parenthesized_holder_decides_the_holders_copy,
    "{ let k = |p: {g: fn(x: i64) -> i64}| 0; let s = {g: |x| x}; \
       let t = ({a: s, b: k(s)}); (t.a.g(\"x\"), t.b) }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    two_reads_in_a_holder_are_one_copy_under_parentheses_too,
    "{ let f = |x| x; let s = ((f, f)); \
       let w: (fn(x: i64) -> i64, fn(x: string) -> string) = s; 0 }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

// A function a once-computed part of a holder writes into a binding leaves
// the holder's level with a parameter of its own, so the binding's type is
// finite with parentheses around the literal as without them.
run!(
    a_function_written_from_a_holders_part_checks_under_parentheses_too,
    "{ let b = [|x| 1]; let f = |x| { x <- b[0]$; 2 }; \
       let r = ({ b <- [f]; 0 }, |z| z); let q = (({ b <- [f]; 0 }, |z| z)); \
       (r.0, q.0) }",
    prints("[i64:0, i64:0]");
    FuseExpect::None
);

run!(
    a_seqq_step_in_a_holder_decides_nothing_of_the_holders_copy,
    "{ let k = |p: {g: fn(x: i64) -> i64}| 0; let s = {g: |x| x}; \
       let t = {a: s, b: seqq 1 { k(s) }}; (t.a.g(\"x\"), t.b) }",
    prints(r#"["x", i64:0]"#)
);

run!(
    a_seq_step_in_a_holder_decides_nothing_of_the_holders_copy,
    "{ let k = |p: {g: fn(x: f64) -> f64}| p.g(1.5); let s = {g: |x| x + x}; \
       let t = {a: s, b: seq 1 { k(s) }}; (t.a.g(1), t.b) }",
    prints("[i64:2, f64:3.]")
);

run!(
    a_seqq_step_in_a_holder_decides_the_holders_copy_one_type,
    "{ let k = |p: {g: fn(x: i64) -> i64}| 0; let s = {g: |x| x}; \
       let t = {a: s, b: seqq 1 { k(s) }}; (t.a.g(1), t.b) }",
    prints("[i64:1, i64:0]");
    FuseExpect::Jit
);

// A step's `let` of a generic function, a read of it or of a field of one,
// is generic as it is outside a seq: the step's value carries the scheme.
run!(
    a_field_alias_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { let j = s.g; (j(1), j(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    an_outer_function_alias_in_a_seq_step_is_generic,
    "{ let f = |x| x; seq { let g = f; (g(1), g(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_step_function_alias_in_a_seq_step_is_generic,
    "seq { let f = |x| x; let g = f; (g(1), g(\"s\")) }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_field_alias_in_a_seq_statement_block_is_generic,
    "{ let s = {g: |x| x}; seq { { let j = s.g; (j(1), j(\"s\")) } } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

// A `{ .. }` item's value is its last item's, which carries a generic
// name's scheme as a block's final expression does.
run!(
    a_seq_statement_block_ending_in_a_holder_is_generic,
    "{ let s = {g: |x| x}; seq { let u = s; let v = { let w = u; w }; (v.g(2), v.g(\"z\")) } }",
    prints(r#"[i64:2, "z"]"#);
    FuseExpect::Jit
);

run!(
    a_seq_statement_block_ending_in_a_field_read_is_generic,
    "{ let s = {g: |x| x}; seq { let j = { let n = 1; s.g }; (j(1), j(\"s\")) } }",
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    a_written_function_alias_in_a_seq_step_is_one_instance,
    "{ let f = |x| x; seq { let g = f; g <- |x: i64| x + 1; (g(1), g(\"s\")) } }",
    refused("does not contain string");
    FuseExpect::None
);

run!(
    a_written_function_alias_in_a_seq_step_takes_its_one_type,
    "{ let f = |x| x; seq { let g = f; g <- |x: i64| x + 1; (g(1), g(2)) } }",
    prints("[i64:2, i64:3]");
    FuseExpect::Jit
);

run!(
    a_written_name_a_seq_statement_block_ends_in_is_one_instance,
    "{ let s = {g: |x| x}; seq { let v = { let w = s; w <- {g: |x: i64| x + 1}; w }; (v.g(1), v.g(\"s\")) } }",
    refused("does not contain string");
    FuseExpect::None
);

run!(
    a_written_name_a_seq_statement_block_ends_in_takes_its_one_type,
    "{ let s = {g: |x| x}; seq { let v = { let w = s; w <- {g: |x: i64| x + 1}; w }; (v.g(1), v.g(2)) } }",
    prints("[i64:1, i64:2]");
    FuseExpect::Jit
);

// Two reads of one holder's field in an array meet as two names' reads do:
// an element of data is one instance.
run!(
    two_reads_of_a_holder_field_in_an_array_are_generic,
    "{ let s = {g: |x| x}; let a = [s.g, s.g]; (a[0]$(1), a[1]$(\"s\")) }",
    prints("[i64:1, \"s\"]");
    FuseExpect::None
);

run!(
    two_reads_of_a_holder_field_in_an_array_take_their_one_type,
    "{ let s = {g: |x| x}; let a = [s.g, s.g]; (a[0]$(1), a[1]$(2)) }",
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

// A value a program writes in a seq step is judged as the same `let`
// outside a seq: only the lowering's own forms pass a scheme on.
run!(
    a_program_s_tuple_read_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { let j = (1, s.g).1; (j(1), j(\"s\")) } }",
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    a_program_s_tuple_read_in_a_seq_step_takes_its_one_type,
    "{ let s = {g: |x| x}; seq { let j = (1, s.g).1; (j(1), j(2)) } }",
    prints("[i64:1, i64:2]");
    FuseExpect::Jit
);

run!(
    a_program_s_sample_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; let k = 1; seq { let h = k ~! s.g; (h(1), h(\"s\")) } }",
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    a_program_s_sample_in_a_seq_step_takes_its_one_type,
    "{ let s = {g: |x| x}; let k = 1; seq { let h = k ~! s.g; (h(1), h(2)) } }",
    prints("[i64:1, i64:2]");
    FuseExpect::Jit
);

run!(
    a_program_s_any_in_a_seq_step_is_generic,
    "{ let s = {g: |x| x}; seq { let h = any(s.g, s.g); (h(1), h(\"s\")) } }",
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    a_program_s_any_in_a_seq_step_takes_its_one_type,
    "{ let s = {g: |x| x}; seq { let h = any(s.g, s.g); (h(1), h(2)) } }",
    prints("[i64:1, i64:2]");
    FuseExpect::Jit
);

// A step's destructured holder is refused at its statement, inside the seq,
// once the holder is checked: the pattern takes the holder's own binding.
run!(
    a_destructured_holder_in_a_seq_step_is_refused_at_its_let,
    "seq { let (g, m, z) = (|x| x, 1); g(m) }",
    refused_renumbered("type mismatch (Any, Any, Any) does not contain (fn(x: '_0: unbound within '_1: unbound) -> '_1: unbound, i64)");
    FuseExpect::None
);

run!(
    a_destructured_holder_in_a_seq_step_written_by_a_later_step_is_one_instance,
    "seq { let (g, k) = (|x| x, |y| y); let rk = &mut k; *rk <- |y: i64| y + 1; let a = 0; (k(\"a\"), g(1)) }",
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    a_destructured_holder_in_a_seq_step_written_by_a_later_step_at_its_type,
    "seq { let (g, k) = (|x| x, |y| y); let rk = &mut k; *rk <- |y: i64| y + 1; let a = 0; (k(2), g(\"s\")) }",
    prints(r#"[i64:3, "s"]"#);
    FuseExpect::Jit
);

// A step's destructured holder is evaluated once: its `?` raises once and
// its connect writes once. Each fixture reads its counts eight cycles in.
run!(
    a_destructured_holder_in_a_seq_step_raises_once,
    r#"{
        let n = 0;
        let r: Result<i64, `E> = error(`E);
        let out = { catch(e) n <- e ~ n + 1; seq { let (g, m) = (|x| x, r?); g(m) } };
        let k = 0;
        k <- select k { 8 => never(), _ => k + 1 };
        select k { 8 => n, _ => never() }
    }"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    a_destructured_holder_in_a_seq_step_connects_once,
    r#"{
        let c = 0;
        let fires = 0;
        fires <- c ~ fires + 1;
        let out = seq { let (g, m) = (|x| x, { c <- 10 + c; 2 }); g(m) };
        let k = 0;
        k <- select k { 8 => never(), _ => k + 1 };
        select k { 8 => (out, c, fires), _ => never() }
    }"#,
    prints("[i64:2, i64:10, i64:2]");
    FuseExpect::Jit
);

run!(
    a_destructured_holder_in_a_seq_statement_block_raises_once,
    r#"{
        let n = 0;
        let r: Result<i64, `E> = error(`E);
        let out = { catch(e) n <- e ~ n + 1; seq { { let (g, m) = (|x| x, r?); g(m) }; 1 } };
        let k = 0;
        k <- select k { 8 => never(), _ => k + 1 };
        select k { 8 => n, _ => never() }
    }"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    a_quantified_trait_default_writing_an_outer_binding_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        let v = never();
        trait T { val m: fn<'a: Any>(self, x: 'a) -> 'a = |s, x| { v <- x; x } };
        impl T for i64 {};
        let a: i64 = v;
        let result = T::m(1, "s")
    "#
);

run!(
    a_quantified_trait_default_writing_a_binding_of_any_type,
    prints(r#"["s", i64:2]"#),
    "/test.gx" => r#"
        let v: Any = never();
        trait T { val m: fn<'a: Any>(self, x: 'a) -> 'a = |s, x| { v <- x; x } };
        impl T for i64 {};
        let result = (T::m(1, "s"), T::m(1, 2))
    "#
    ; FuseExpect::None
);

run!(
    a_quantified_trait_default_called_at_two_types,
    prints("[i64:4, f64:3.]"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: Number + Singleton>(self, x: 'a) -> 'a = |s, x| x + x };
        impl T for i64 {};
        let result = (T::m(1, 2), T::m(1, 1.5))
    "#
);

run!(
    an_impl_methods_quantified_annotation_over_an_outer_writer_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> 'a };
        let v = never();
        impl T for i64 { let m: fn<'a: Any>(s: i64, x: 'a) -> 'a = |s, x| { v <- x; x } };
        let a: i64 = v;
        let result = T::m(1, "s")
    "#
);

run!(
    an_impl_method_over_a_select_of_lambdas_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        trait Id { val id: fn(self, x: 'a) -> 'a };
        impl Id for i64 { let id = select true { true => |s, x| x, false => |s, x| x } };
        let result = (Id::id(1, 2), Id::id(1, "s"))
    "#
);

run!(
    an_impl_method_as_a_lambda_of_a_select_at_two_types,
    prints("[i64:2, \"s\"]"),
    "/test.gx" => r#"
        trait Id { val id: fn(self, x: 'a) -> 'a };
        impl Id for i64 { let id = |s, x| select true { true => x, false => x } };
        let result = (Id::id(1, 2), Id::id(1, "s"))
    "#
);

run!(
    an_impl_methods_quantified_annotation_over_a_makers_result_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> 'a };
        let mk = |z| { let v = never(); |s: i64, x| { v <- x; v } };
        impl T for i64 { let m: fn<'a: Any>(s: i64, x: 'a) -> 'a = mk(0) };
        let result = (T::m(1, 2), T::m(1, "s"))
    "#
);

run!(
    an_impl_methods_quantified_annotation_over_a_lambda_at_two_types,
    prints("[i64:4, f64:3.]"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: Number + Singleton>(self, x: 'a) -> 'a };
        impl T for i64 { let m: fn<'a: Number + Singleton>(s: i64, x: 'a) -> 'a = |s, x| x + x };
        let result = (T::m(1, 2), T::m(1, 1.5))
    "#
);

run!(
    an_unannotated_impl_method_under_a_quantified_val_writing_an_outer_binding_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        let v = never();
        trait T { val m: fn<'a: Any>(self, x: 'a) -> 'a };
        impl T for i64 { let m = |s, x| { v <- x; x } };
        let result = (T::m(1, "s"), T::m(1, 2))
    "#
);

run!(
    an_unannotated_impl_method_under_a_quantified_val_writing_a_binding_of_any_type,
    prints(r#"["s", i64:2]"#),
    "/test.gx" => r#"
        let v: Any = never();
        trait T { val m: fn<'a: Any>(self, x: 'a) -> 'a };
        impl T for i64 { let m = |s, x| { v <- x; x } };
        let result = (T::m(1, "s"), T::m(1, 2))
    "#
    ; FuseExpect::None
);

run!(
    a_makers_result_as_an_impl_method_under_a_quantified_val_is_refused,
    refused("where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"),
    "/test.gx" => r#"
        let mk = |z| |s: i64, x| { z <- x; z };
        trait T { val m: fn<'a: Any>(self, x: 'a) -> 'a };
        impl T for i64 { let m = mk(never()) };
        let result = (T::m(1, "s"), T::m(1, 2))
    "#
);

run!(
    a_declared_bound_a_call_meets_prints_once,
    refused("type mismatch string does not contain fn(y: 'c: unbound within Number) -> 'c: unbound within Number"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let result: string = 'c: Number |y: 'c| -> 'c f(y)
    "#
);

run!(
    a_trait_bound_a_call_meets_prints_once,
    refused("type mismatch string does not contain fn(s: 'q: _) -> i64"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 { let m = |s| s };
        let k = |z: i64| { let g: string = 'q: T |s: 'q| -> i64 T::m(s); z };
        let result = k(1)
    "#
);

run!(
    a_bound_holding_a_variable_a_method_meets_prints_once,
    refused("type mismatch string does not contain fn(self: '#self: unbound within T, x: 'a: unbound within Array<'b: unbound within Number>) -> 'a: unbound within Array<'b: unbound within Number>"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: Array<'b>, 'b: Number>(self, x: 'a) -> 'a };
        impl T for i64 { let m = |s, x| x };
        let result: string = T::m
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_is_refused_at_a_call,
    refused("type mismatch Number does not contain 'c"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let g = 'c: Any |y: 'c| -> 'c f(y);
        let result = g(1)
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_names_the_bound_to_write,
    refused("type mismatch Number does not contain 'c"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let g = 'c: [i64, string] |y: 'c| -> 'c f(y);
        let result = g(1)
    "#
);

run!(
    a_variable_declaring_the_bound_its_body_needs_is_accepted,
    is(Value::I64(1)),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let g = 'c: Number |y: 'c| -> 'c f(y);
        let result = g(1)
    "#
);

run!(
    a_variable_whose_bound_implies_the_one_its_body_needs_is_accepted,
    is(Value::I64(1)),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let g = 'c: Int |y: 'c| -> 'c f(y);
        let result = g(1)
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_is_refused_at_an_operator,
    refused("the body needs 'a within Number + Singleton, which the signature does not declare: write 'a: Number + Singleton"),
    "/test.gx" => r#"
        let f = 'a: Any |x: 'a, y: 'a| -> 'a x + y;
        let result = f(1, 2)
    "#
);

run!(
    an_ordering_over_a_number_variable_needs_no_ordered_written,
    prints("true"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a, y: 'a| x < y;
        let result = f(1, 2)
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_is_refused_at_an_ordering,
    refused("the body needs 'a within Ordered, which the signature does not declare: add Ordered to the bound of 'a"),
    "/test.gx" => r#"
        let f = 'a: Any |x: 'a, y: 'a| x < y;
        let result = f(1, 2)
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_is_refused_at_an_equality,
    refused("the body needs 'a within Discernible, which the signature does not declare: add Discernible to the bound of 'a"),
    "/test.gx" => r#"
        let f = 'a: Any |x: 'a, y: 'a| x == y;
        let result = f(1, 2)
    "#
);

run!(
    a_variable_declaring_the_ordering_its_body_needs_is_accepted,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let f = 'a: Number + Ordered |x: 'a, y: 'a| x < y;
        let result = f(1, 2)
    "#
);

run!(
    arithmetic_over_a_number_variable_needs_singleton_written,
    refused("the body needs 'a within Singleton, which the signature does not declare: write 'a: Number + Singleton"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a, y: 'a| -> 'a x + y;
        let result = f(1, 2)
    "#
);

run!(
    arithmetic_over_a_variable_declared_one_number,
    is(Value::I64(3)),
    "/test.gx" => r#"
        let f = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y;
        let result = f(1, 2)
    "#
);

run!(
    a_body_needing_more_of_a_variable_than_its_bound_is_refused_at_a_return_type,
    refused("the body needs 'a within Concrete + JsonData + NoError, which the signature does not declare: write 'a: Concrete + JsonData + NoError"),
    "/test.gx" => r#"
        let rd = 'a: Any |s: string| -> 'a json::read(s)$;
        let result = rd("1")
    "#
);

run!(
    a_variable_written_bare_takes_no_bound_from_its_body,
    refused("the body needs 'c within Number, which the signature does not declare: write 'c: Number"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| -> 'a x;
        let g = |y: 'c| -> 'c f(y);
        let result = g(1)
    "#
);

run!(
    a_printed_quantifier_is_not_read_for_a_cell_of_its_name,
    refused_renumbered("val g is declared fn(y: Array<i64>, x: string) -> string but implemented fn<'a1: Number>(y: '_0: unbound within Array<'a: unbound>, x: 'a1: unbound within Number) -> 'a1: unbound within Number: type mismatch Number does not contain string"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val g: fn(y: Array<i64>, x: string) -> string;",
    "/test/m.gx" => "let g = 'a: Number |y, x: 'a| -> 'a { let z = array::len(y); x }"
);

run!(
    a_printed_quantifier_is_renamed_inside_a_binding_too,
    refused_renumbered("val g is declared fn(y: Array<i64>, x: string) -> string but implemented fn<'a1: Number>(y: '_0: unbound within Array<'a: unbound>, x: 'a1: unbound within Number) -> Array<'a1: unbound within Number>: type mismatch Number does not contain string"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val g: fn(y: Array<i64>, x: string) -> string;",
    "/test/m.gx" => "let g = 'a: Number |y, x: 'a| { let z = array::len(y); [x] }"
);

run!(
    a_printed_quantifier_names_its_cell_inside_a_binding_too,
    refused("but implemented fn<'a: Number>(x: 'a: unbound within Number) -> Array<'a: unbound within Number>:"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val g: fn(x: string) -> string;",
    "/test/m.gx" => "let g = 'a: Number |x: 'a| { let z = 1; [x] }"
);

run!(
    an_inner_quantifier_prints_apart_from_an_outer_of_its_name,
    refused("but implemented fn<'a: Number>(x: 'a: unbound within Number) -> fn<'a1: Number>(y: 'a1: unbound within Number) -> Array<['a: unbound within Number, 'a1: unbound within Number]>:"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val g: fn(x: string) -> string;",
    "/test/m.gx" => "let g = 'a: Number |x: 'a| 'a: Number |y: 'a| [x, y]"
);

// One instance of a function type prints no `fn<..>` header in a message:
// no call picks its declared variable any more, so it prints where it
// occurs, named apart as the header would name it.
run!(
    one_read_names_its_variable_apart_from_a_cell_of_its_name,
    "{ let g = 'a: Number |y, x: 'a| -> 'a { let z = array::len(y); x }; let h: fn(y: Array<i64>, x: string) -> string = g; h }",
    refused("type mismatch Number does not contain string");
    FuseExpect::None
);

run!(
    one_read_names_an_inner_variable_apart_from_an_outer_of_its_name,
    "{ let g = 'a: Number |x: 'a| 'a: Number |y: 'a| [x, y]; let h: fn(x: string) -> string = g; h }",
    refused("type mismatch Number does not contain string");
    FuseExpect::None
);

// Two instances in one printed type are two cells of one declared name
// with no header to scope either: the second prints numbered apart,
// decided or not.
run!(
    two_instances_in_one_printed_type_name_their_variables_apart,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let y = never(); y <- (h, k); let r = y.0(1); let s = y.1(1.5); y <- 1; y }",
    refused("i64 has no element 0");
    FuseExpect::None
);

run!(
    two_instances_one_decided_and_an_i64_written_to_one_binding_widen_it,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let r = h(1); let y = never(); y <- (h, k); y <- 1; y }",
    prints("[abstract:, abstract:]");
    FuseExpect::None
);

run!(
    two_instances_in_one_printed_type_stay_apart_while_one_is_open,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let r = h(1); let y: i64 = never(); y <- (h, k); y }",
    refused("y is i64 and cannot hold (fn(x: 'a: unbound within Number & i64 above i64) -> 'a: unbound within Number & i64 above i64, fn(x: 'a1: unbound within Number) -> 'a1: unbound within Number)");
    FuseExpect::None
);

// One message prints a cell under one name in each type it shows.
run!(
    two_instances_and_one_of_them_written_to_one_binding_widen_it,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let r = k(1.5); let y = never(); y <- (h, k); y <- k; y }",
    prints("[abstract:, abstract:]");
    FuseExpect::None
);

run!(
    one_message_names_a_cell_alike_in_each_type_it_prints,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let r = k(1.5); let y: i64 = never(); y <- (h, k); y }",
    refused("y is i64 and cannot hold (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn(x: 'a1: unbound within Number & f64 above f64) -> 'a1: unbound within Number & f64 above f64); declare y: [i64, (fn(x: 'a) -> 'a, fn(x: f64) -> f64)]");
    FuseExpect::None
);

// Both sides of a type mismatch are one message: two definitions' cells of
// one declared name print apart.
run!(
    an_instance_passed_at_another_type_takes_both,
    "{ let f = 'a: Number |x: 'a, g: fn(y: 'a) -> 'a| -> 'a g(x); let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let r = h(1); f(1.5, h) }",
    prints("f64:1.5");
    FuseExpect::None
);

// A name numbered apart is none the printed type declares: `m`'s `'a1`
// stays its own.
run!(
    three_instances_and_an_i64_written_to_one_binding_widen_it,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let mk1 = |z: i64| 'a1: Number |x: 'a1| -> 'a1 x; let m = mk1(0); let y = never(); y <- (h, k, m); y <- 1; y }",
    prints("[abstract:, abstract:, abstract:]");
    FuseExpect::None
);

run!(
    a_name_numbered_apart_takes_no_name_the_type_declares,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let mk1 = |z: i64| 'a1: Number |x: 'a1| -> 'a1 x; let m = mk1(0); let y: i64 = never(); y <- (h, k, m); y }",
    refused("y is i64 and cannot hold (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn(x: 'a2: unbound within Number) -> 'a2: unbound within Number, fn(x: 'a1: unbound within Number) -> 'a1: unbound within Number)");
    FuseExpect::None
);

// One instance held twice is one cell, under one name.
run!(
    one_instance_twice_and_an_i64_written_to_one_binding_widen_it,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let y = never(); y <- (h, h); y <- 1; y }",
    prints("[abstract:, abstract:]");
    FuseExpect::None
);

run!(
    one_instance_twice_in_one_printed_type_keeps_one_name,
    "{ let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let y: i64 = never(); y <- (h, h); y }",
    refused("y is i64 and cannot hold (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn(x: 'a: unbound within Number) -> 'a: unbound within Number)");
    FuseExpect::None
);

// A union of two functions over two declared variables prints both
// members, alike in shape as they are.
run!(
    a_union_over_two_declared_variables_prints_both_members,
    r#"{ let f = |c: bool, x: 'a, y: 'b| { let s = select c { true => |p: 'a| p, false => |q: 'b| q }; let n: i64 = s; n }; f(false, 1, "s") }"#,
    refused("type mismatch i64 does not contain fn(p: 'a: unbound) -> 'a: unbound");
    FuseExpect::None
);

// Two instances of one inferred generic copy its variables' generated
// names: the second's cells print numbered apart, so a union of the two
// prints both members, and the members of a callee's union read as two.
run!(
    two_instances_of_an_inferred_generic_print_apart_in_a_union,
    r#"{ let f = |c: bool, x: 'a, y: 'b| { let mk = |v| |p| (v, p); let s = select c { true => mk(x), false => mk(y) }; let n: i64 = s; n }; f(false, 1, "s") }"#,
    refused("type mismatch i64 does not contain fn(p: _) -> ('a: unbound, _)");
    FuseExpect::None
);

run!(
    two_instances_of_an_inferred_generic_print_apart_in_a_callee,
    r#"{ let f = |c: bool, x: 'a, y: 'b| { let mk = |v| |p| (v, p); let s = select c { true => mk(x), false => mk(y) }; let r: i64 = s(1); r }; f(false, 1, "s") }"#,
    refused("type mismatch i64 does not contain ('a: unbound, i64)");
    FuseExpect::None
);

run!(
    two_instances_of_an_inferred_generic_name_their_cells_apart,
    r#"{ let mk = |v| |p| (v, p); let c = true; let s = select c { true => mk(1), false => mk("s") }; let n: i64 = s; n }"#,
    refused_renumbered("type mismatch i64 does not contain fn(p: '_0: unbound) -> (i64, '_0: unbound)");
    FuseExpect::None
);

// A parameter's cell merged with a callee's instance keeps the callee's
// name on the result in a copy: the cell prints under the parameter's
// name throughout the signature.
run!(
    a_parameter_cell_merged_with_a_callee_prints_under_one_name,
    r#"{ let m = |x| select x { [a, t..] => array::concat(t, t), [] => [] }; let n: i64 = m; n }"#,
    refused_renumbered("type mismatch i64 does not contain fn(x: '_0: unbound within Array<Any>) -> [Array<'a: unbound>, Array<'_1: unbound>]");
    FuseExpect::None
);

run!(
    a_slice_ladder_cell_merged_with_a_callee_prints_under_one_name,
    r#"{ let f = |x| select x { [a, b, c, d, t..] => array::concat(t, t), [a, b, c] => b, [a, b, t..] => array::len(t), [a, t..] => a, [] => 4 }; let n: string = f; n }"#,
    refused_renumbered("type mismatch string does not contain fn(x: '_0: unbound within Array<Any>) -> [Array<'a: unbound>, i64]");
    FuseExpect::None
);

// A decided cell prints in the form its first handle printed in: bare
// where the parameter's generated name comes first, under the callee's
// name where that comes first.
run!(
    a_decided_cell_merged_with_a_callee_prints_bare_throughout,
    r#"{ let m = |x| select x { [a, t..] => array::concat(t, t), [] => [] }; let n: fn(x: Array<string>) -> i64 = m; n }"#,
    refused("type mismatch i64 does not contain Array<'a: unbound above string>");
    FuseExpect::None
);

run!(
    a_decided_cell_merged_with_a_callee_prints_named_throughout,
    r#"{ let pair = |x| { let r = array::concat([x], [x]); (r, x) }; let n: i64 = pair("s"); n }"#,
    refused("type mismatch i64 does not contain (Array<'a: unbound above string>, string)");
    FuseExpect::None
);

// A header scopes its variable: two generic functions in one printed type
// each list their own `'a`.
run!(
    two_generic_functions_in_one_printed_type_keep_their_headers,
    refused("but implemented (fn<'a: Number>(x: 'a: unbound within Number) -> 'a: unbound within Number, fn<'a: Number>(y: 'a: unbound within Number) -> 'a: unbound within Number):"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val p: i64;",
    "/test/m.gx" => "let p = ('a: Number |x: 'a| -> 'a x, 'a: Number |y: 'a| -> 'a y)"
);

// A header's variable takes no name the printed type shows another cell
// under, its own or one numbered apart: inside the signature the header's
// variable and the instance it holds read as two.
run!(
    a_header_prints_apart_from_an_instance_shown_before_it,
    refused("but implemented (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn<'a1: Number>(x: 'a1: unbound within Number) -> ('a1: unbound within Number, fn(x: 'a: unbound within Number) -> 'a: unbound within Number)):"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val p: i64;",
    "/test/m.gx" => "let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let p = (h, 'a: Number |x: 'a| (x, h))"
);

// A header keeps the name it declares where an instance's variable would
// number apart to it.
run!(
    a_header_keeps_its_name_beside_a_name_numbered_apart,
    refused("fn(x: 'a2: unbound within Number) -> 'a2: unbound within Number, fn<'a1: Number>(x: 'a1: unbound within Number) -> ('a1: unbound within Number, fn(x: 'a2: unbound within Number) -> 'a2: unbound within Number)):"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val p: i64;",
    "/test/m.gx" => "let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let k = mk(1); let p = (h, k, 'a1: Number |x: 'a1| (x, k))"
);

// A name a header listed stays the header's once its signature ends: a
// later cell numbered apart takes another.
run!(
    a_later_cell_takes_no_name_a_header_listed,
    refused("val p is declared i64 but implemented (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn<'a1: Number>(x: 'a1: unbound within Number) -> 'a1: unbound within Number, fn(x: 'a2: unbound within Number) -> 'a2: unbound within Number): type mismatch i64 does not contain (fn(x: 'a: unbound within Number) -> 'a: unbound within Number, fn(x: 'a1: unbound within Number) -> 'a1: unbound within Number, fn(x: 'a2: unbound within Number) -> 'a2: unbound within Number)"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val p: i64;",
    "/test/m.gx" => "let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let p = (h, 'a: Number |x: 'a| -> 'a x, mk(1))"
);

run!(
    a_callbacks_lambda_and_an_i64_written_to_one_binding_widen_it,
    "{ let fs = array::map([1], |r| 'a: Number |x: 'a| -> 'a x); let y = never(); y <- fs; y <- 1; 0 }",
    prints("i64:0");
    FuseExpect::None
);

run!(
    a_callbacks_lambda_prints_no_header,
    "{ let fs = array::map([1], |r| 'a: Number |x: 'a| -> 'a x); let y: i64 = never(); y <- fs; 0 }",
    refused("i64 does not contain Array<'b: unbound above fn(x: 'a: unbound within Number) -> 'a: unbound within Number>");
    FuseExpect::None
);

run!(
    a_generic_name_a_callback_returns_and_an_i64_written_to_one_binding_widen_it,
    "{ let h = 'a: Number |x: 'a| -> 'a x; let fs = array::map([1], |r| h); let y = never(); y <- fs; y <- 1; 0 }",
    prints("i64:0");
    FuseExpect::None
);

run!(
    a_generic_name_a_callback_returns_prints_no_header,
    "{ let h = 'a: Number |x: 'a| -> 'a x; let fs = array::map([1], |r| h); let y: i64 = never(); y <- fs; 0 }",
    refused("i64 does not contain Array<'b: unbound above fn(x: 'a: unbound within Number) -> 'a: unbound within Number>");
    FuseExpect::None
);

run!(
    a_function_a_call_returns_and_an_i64_written_to_one_binding_widen_it,
    "{ let mk = |z| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let y = never(); y <- h; y <- 1; 0 }",
    prints("i64:0");
    FuseExpect::None
);

run!(
    a_function_a_call_returns_prints_no_header,
    "{ let mk = |z| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let y: i64 = never(); y <- h; 0 }",
    refused("i64 does not contain fn(x: 'a: unbound within Number) -> 'a: unbound within Number");
    FuseExpect::None
);

run!(
    a_generic_name_and_an_i64_written_to_one_binding_widen_it,
    "{ let f = 'a: Number |x: 'a| -> 'a x; let y = never(); y <- f; y <- 1; 0 }",
    prints("i64:0");
    FuseExpect::None
);

run!(
    a_generic_name_written_to_a_binding_prints_no_header,
    "{ let f = 'a: Number |x: 'a| -> 'a x; let y: i64 = never(); y <- f; 0 }",
    refused("y is i64 and cannot hold fn(x: 'a: unbound within Number) -> 'a: unbound within Number");
    FuseExpect::None
);

run!(
    a_picked_variable_and_an_i64_written_to_one_binding_widen_it,
    "{ let fs = array::map([1], |r| 'a: Number |x: 'a| -> 'a x); let z = fs[0]$(1); let y = never(); y <- fs; y <- 1; 0 }",
    prints("i64:0");
    FuseExpect::None
);

// `'a: unbound within Number & i64 above i64`, where it printed `'a: i64`)
run!(
    a_picked_variable_prints_no_header,
    "{ let fs = array::map([1], |r| 'a: Number |x: 'a| -> 'a x); let z = fs[0]$(1); let y: i64 = never(); y <- fs; 0 }",
    refused("fn(x: 'a: unbound within Number & i64 above i64) -> 'a: unbound within Number & i64 above i64");
    FuseExpect::None
);

// What a function returns stays generic in its scheme: each call of `mk`
// gives a function whose variable is still to pick.
run!(
    a_returned_functions_variable_keeps_its_header_in_the_scheme,
    refused("but implemented fn(z: i64) -> fn<'a: Number>(x: 'a: unbound within Number) -> 'a: unbound within Number:"),
    "/test.gx" => "mod m; let result = 0",
    "/test/m.gxi" => "val mk: fn(z: i64) -> i64;",
    "/test/m.gx" => "let mk = |z: i64| 'a: Number |x: 'a| -> 'a x"
);

// A refused write names the generic binding by its scheme, header and all.
run!(
    a_refused_write_to_a_generic_binding_prints_its_header,
    refused("m::f is fn<'a: Number>(x: 'a: unbound within Number) -> 'a: unbound within Number, a generic binding"),
    "/test.gx" => "mod m; m::f <- |x: i64| -> i64 x; let result = 0",
    "/test/m.gxi" => "val f: fn<'a: Number>(x: 'a) -> 'a",
    "/test/m.gx" => "let f = 'a: Number |x: 'a| -> 'a x"
);

// Inside its own body a `let rec` is one instance: its variables are not
// picked again, so a refusal there prints them where they occur.
run!(
    a_let_recs_read_of_itself_prints_no_header,
    "{ let rec f = 'a: Number |x: 'a| -> 'a { let g: string = f; x }; 0 }",
    refused("type mismatch string does not contain fn(x: 'a: unbound within Number) -> 'a: unbound within Number");
    FuseExpect::None
);

run!(
    a_let_recs_read_of_itself_in_a_struct_prints_no_header,
    "{ let rec f = 'a: Number |x: 'a| -> 'a { let s: {g: string} = {g: f}; x }; 0 }",
    refused("type mismatch string does not contain fn(x: 'a: unbound within Number) -> 'a: unbound within Number");
    FuseExpect::None
);

// A cell merged into a variable the definition being checked declares is
// that variable: a refusal names it as declared, whatever handle reaches it
// (a call's result, an inferred argument), formatted then or after the
// check.
run!(
    a_call_result_in_a_declared_variable_prints_its_name,
    "{ let m = 'b: Number |f: fn() -> 'b| -> i64 { let r: i64 = f(); r }; m(|| 1) }",
    refused("type mismatch i64 does not contain 'b: unbound within Number");
    FuseExpect::None
);

run!(
    a_call_result_in_a_declared_variable_written_as_it,
    "{ let m = 'b: Number |f: fn() -> 'b| -> 'b { let r: 'b = f(); r }; m(|| 1) }",
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    an_operand_in_a_declared_variable_prints_its_name,
    "{ let m = 'b: Number + Singleton |f: fn(x: i64) -> 'b| -> 'b f(1) + 1; m(|x| x) }",
    refused("['b, i64] must be one type, but the declared variable 'b may differ from its other members");
    FuseExpect::None
);

run!(
    a_call_result_handed_on_prints_its_name,
    "{ let f = |x: 'a| { let id = |v| v; let g = |v: (i64, i64)| v.0; g(id(x)) }; f((1, 2)) }",
    refused("type mismatch (i64, i64) does not contain 'a: unbound");
    FuseExpect::None
);

run!(
    an_enclosing_definitions_variable_prints_its_name,
    "{ let f = 'a: Number |g: fn() -> 'a| -> i64 { let h = 'b: Number |y: 'b| -> i64 { let r: string = g(); 0 }; h(1) }; f(|| 1) }",
    refused("type mismatch string does not contain 'a: unbound within Number");
    FuseExpect::None
);

run!(
    two_declared_variables_print_their_names,
    "{ let f = 'b: Number, 'c: Number |g: fn() -> 'b, h: fn() -> 'c| -> i64 { let r: string = (h(), g()); 0 }; f(|| 1, || 2) }",
    refused("type mismatch string does not contain ('c: unbound within Number, 'b: unbound within Number)");
    FuseExpect::None
);

run!(
    an_impls_variable_prints_its_name,
    refused("type mismatch i64 does not contain 'a: unbound"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for Array<'a> { let show = |x| { let id = |v| v; let r: i64 = id(x[0]$); "s" } };
        let result = Show::show([1])
    "#
    ; FuseExpect::None
);

run!(
    a_call_result_in_a_lets_two_variables_prints_its_name,
    "{ let m = 'c: Number |g: fn() -> 'c| -> i64 { let r: ['x, 'y] = g(); 0 }; m(|| 1) }",
    prints("i64:0");
    FuseExpect::Jit
);

run!(
    a_call_result_in_a_lets_declared_variable_runs,
    "{ let m = 'c: Number |g: fn() -> 'c| -> 'c { let r: ['c, null] = g(); r$ }; m(|| 1) }",
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    a_callbacks_result_returns_the_union_of_its_calls,
    "{ let fs = array::map([1], |r| |x| x); let g = fs[0]$; (g(1) + 1, g(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_generic_binding_read_into_a_callbacks_result_returns_the_union_of_its_calls,
    "{ let id = |x| x; let fs = array::map([1], |r| id); let g = fs[0]$; (g(1) + 1, g(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_function_writing_a_callbacks_result_out_is_checked_where_it_lands,
    "{ type W<'t> = Abstract<'t>; let y = never(); \
     let g = |x| { y <- array::map([x], |e| W(e)); x }; \
     let k: Array<W<i64>> = y; (g(1), g(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_functions_result_returns_the_union_of_its_calls,
    "{ let mk = |z| 'a: Number |x: 'a| x; let h = mk(0); (h(1) + 1, h(1.5)) }",
    refused("i64 does not contain f64");
    FuseExpect::None
);

run!(
    a_field_of_a_calls_result_returns_the_union_of_its_calls,
    "{ let mk = |z| {f: |x| x}; let h = mk(0).f; (h(1) + 1, h(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_projection_of_a_calls_result_in_a_tuple_literal_is_one_instance,
    "{ let mk = |z| |x| x; let k = (mk(0), 1).0; (k(1) + 1, k(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_reference_to_a_generic_function_returns_the_union_of_its_calls,
    "{ let f = |x| x; let r = &f; ((*r)(1) + 1, (*r)(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_written_field_alias_returns_the_union_of_its_calls,
    "{ let s = {g: |x| x}; let j = s.g; j <- |x| x; (j(1) + 1, j(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_holder_of_a_calls_result_in_a_seq_step_is_one_instance,
    "seq { let mk = |z| |x| x; let s = {g: mk(0), n: str::len(\"ab\")}; (s.g(1) + 1, s.g(\"s\"), s.n) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_holder_a_seqq_step_writes_returns_the_union_of_its_calls,
    "{ let s = {g: |x| x}; let put = |v| { s <- v; 0 }; \
       seqq 1 { put({g: |x| x}); (s.g(1) + 1, s.g(\"s\")) } }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    two_reads_beside_a_calls_result_in_an_array_are_one_instance,
    "{ let mk = |z| |x| x; let s = {g: |x| x}; let a = [s.g, mk(0)]; (a[0]$(1) + 1, a[1]$(\"s\")) }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_program_s_tuple_read_of_a_calls_result_in_a_seq_step_is_one_instance,
    "{ let mk = |z| |x| x; seq { let j = (1, mk(0)).1; (j(1) + 1, j(\"s\")) } }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_program_s_sample_of_a_calls_result_in_a_seq_step_is_one_instance,
    "{ let mk = |z| |x| x; let k = 1; seq { let h = k ~! mk(0); (h(1) + 1, h(\"s\")) } }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    a_program_s_any_beside_a_one_type_function_in_a_seq_step_is_one_instance,
    "{ let s = {g: |x| x}; let f = |x: i64| x + 1; seq { let h = any(s.g, f); (h(1), h(\"s\")) } }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    an_instance_arithmetic_decides_takes_no_other_type,
    "{ let f = 'a: Number |x: 'a, g: fn(y: 'a) -> 'a| -> 'a g(x); let mk = |z: i64| 'a: Number |x: 'a| -> 'a x; let h = mk(0); let r = h(1) + 1; f(1.5, h) }",
    refused("i64 does not contain f64");
    FuseExpect::None
);

// A `Singleton` bound over a select of two parameters, one of which another
// call holds below an array of the other, has a finite type: both one type.
run!(
    singleton_over_a_select_beside_a_call_holding_a_parameter_in_an_array,
    r#"{
  let g = 'a: Singleton |u: 'a| u;
  let g2 = 'x: Array<['a, null]> |y: 'x, d: 'a| -> 'a d;
  let h = |c, q, w| { let r = g2([[w]], q); g(select c { true => w, false => q }) };
  (h(true, 1, 2), h(false, 1, 2))
}"#,
    prints("[i64:2, i64:1]");
    FuseExpect::Jit
);

// A let a block writes is one value every instance of what the block
// defines shares: the block's own let over it is no definition.
destructured_and_written! {
    a_written_local_a_block_gives_is_one_instance =>
        "{ let f = { let tm = |x| x; let r = &mut tm; *r <- |x: u64| x + u64:1; tm }; \
           f(\"s\") }",
        "u64 does not contain string",
    a_written_local_a_block_s_function_calls_is_one_instance =>
        "{ let f = { let tm = |x| x; let r = &mut tm; \
           |y| { *r <- |x: u64| x + u64:1; tm(y) } }; f(\"s\") }",
        "u64 does not contain string",
}

run!(
    a_local_beside_a_written_one_is_generic,
    r#"{ let f = { let h = |x| x; let c = 0; c <- 1; h }; (f(1), f("s")) }"#,
    prints(r#"[i64:1, "s"]"#)
);

// What a function reads out of a binding outside it is that binding's
// at every call: a write after a call reaches the call's result, and a
// `?` or `$` held until the binding is decided gives every call its type.
macro_rules! read_from_outside {
    ($($name:ident => $test:expr, $says:expr,)*) => {$(
        run!($name, $test, refused($says); FuseExpect::None);
    )*};
}

read_from_outside! {
    a_field_a_function_reads_outside_meets_a_later_write =>
        "{ let v = {a: 0}; let f = |x: i64| v.a; let t: i64 = f(1); v <- {a: \"s\"}; t }",
        "i64 does not contain string",
    a_field_read_bound_in_the_body_meets_a_later_write =>
        "{ let v = {a: 0}; let f = |x: i64| { let y = v.a; y }; let t: i64 = f(1); \
           v <- {a: \"s\"}; t }",
        "i64 does not contain string",
    an_element_a_function_reads_outside_meets_a_later_write =>
        "{ let v = (0, 1); let f = |x: i64| v.0; let t: i64 = f(1); v <- (\"s\", 1); t }",
        "i64 does not contain string",
    a_call_of_a_function_outside_meets_a_later_write =>
        "{ let v = |a: i64| a; let f = |x: i64| v(x); let t: i64 = f(1); \
           v <- |a: i64| \"s\"; t }",
        "i64 does not contain string",
    a_pattern_s_name_over_a_binding_outside_meets_a_later_write =>
        "{ let v = [1]; let f = |x: i64| select v { [a, ..] => a, _ => x }; \
           let t: i64 = f(1); v <- [\"s\"]; t }",
        "i64 does not contain string",
    a_read_outside_through_a_second_function_meets_a_later_write =>
        "{ let v = {a: 0}; let f = |x| (x, v.a); let g = |y| f(y); \
           let t: (i64, i64) = g(1); v <- {a: \"s\"}; t }",
        "i64 does not contain string",
    a_held_or_never_over_a_binding_outside_types_each_call =>
        "{ let v = 0; let f = |x: i64| (v +? x)$; let t: null = f(1); t }",
        "null does not contain i64",
    a_held_or_never_bound_in_the_body_types_each_call =>
        "{ let v = 0; let f = |x: i64| { let y = (v +? x)$; y }; let t: null = f(1); t }",
        "null does not contain i64",
    an_or_never_of_a_call_waits_for_the_one_its_function_holds =>
        "{ let v = 0; let f = |x: i64| select x { 0 => (v +? x)$, _ => error(true) }; \
           let t: null = f(0)$; t }",
        "null does not contain i64",
    an_error_read_from_a_held_raise_types_each_call =>
        "{ let v = 0; let f = |x: i64| { let r = never(); catch(e) r <- e.0.error; \
           (v +? x)?; r }; let t: null = f(1); t }",
        "null does not contain `ArithError(string)",
}

run!(
    a_held_or_never_over_a_binding_outside_gives_its_value,
    "{ let v = 0; let f = |x: i64| select x { 0 => (v +? x)$, _ => error(true) }; \
       let r = f(0)$; r + 7 }",
    is(Value::I64(7))
);

// A statement of a block that gives a function runs once, at the level
// around the block: a function written inside it is of that level too,
// its untyped parameter included.
run!(
    a_function_written_in_a_statement_a_block_shares,
    r#"{ let h = { let m = array::map([0, 1], |x| |y| (x, y)); |n| (n, array::len(m)) };
        (h(1), h("s")) }"#,
    prints(r#"[[i64:1, i64:2], ["s", i64:2]]"#);
    FuseExpect::None
);

run!(
    a_function_written_in_a_statement_a_block_shares_inside_a_function,
    r#"{ let f = |a| { let h = { array::map([a], |x| |y| true); |n| n }; h(a) };
        (f(1), f("s")) }"#,
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::None
);

// A part of a generic value that is computed once (a call among data that
// holds a function) is one value of one type, whatever instance reads the
// binding: its cells are of the level around the outermost definition it
// is a part of, and no scheme's.
run!(
    a_call_in_generic_data_inside_a_generic_block_is_one_type,
    r#"{ let g = { let f = (array::map(["a", "bb"], |s| s), |z| z); f };
        (g.0, g.1(1), g.1("s")) }"#,
    prints(r#"[["a", "bb"], i64:1, "s"]"#)
);

run!(
    a_block_s_callback_in_generic_data_inside_a_generic_block_builds,
    r#"{ let g = { let x = [{ let f = |x: i64| (x, 1); array::map([1, 2], f) }, |a| 9]; x };
        g[0]$ }"#,
    prints("[[i64:1, i64:1], [i64:2, i64:1]]")
);

// A read no type is asked of is refused the same in generic data as
// anywhere: the data's other parts, and what reads the binding, ask
// nothing of it.
run!(
    a_read_in_generic_data_nothing_decides_is_refused,
    r#"{ let a = [|x| x, json::read("1")]; [a, -1, str::len] }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

run!(
    a_read_among_other_elements_of_generic_data_is_refused,
    r#"{ let t = [false, |n, _| 0, sys::net::subscribe("/local/dcore")?]; t }"#,
    refused("the type 'a must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

run!(
    a_read_asked_through_an_instance_of_generic_data_is_decided,
    r#"{ let t = (|n| n, json::read("7")$); let u: (fn(n: i64) -> i64, i64) = t; u.1 }"#,
    is(Value::I64(7));
    FuseExpect::None
);

// What a definition's own cell became is no type asked of a value outside
// that flows into it: an array's other element decides nothing of a read.
run!(
    a_read_beside_another_element_inside_a_function_is_refused,
    r#"{ let x = json::read("true")$; let f = |q| { let arr = [false, x]; 0 }; f(0) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

run!(
    a_read_asked_inside_a_function_is_decided,
    r#"{ let x = json::read("true")$; let f = |q| { let arr: Array<bool> = [false, x]; arr[1]$ }; f(0) }"#,
    is(Value::Bool(true))
);

// A let of a block that ends in a generic name, or of a sample of one, is
// that name's instance closed as the let's own scheme: each use takes a
// copy, and a typed read in it that nothing decides is refused where the
// name is read, as it is where the block ends in the data itself.
run!(
    a_block_ending_in_a_generic_name_names_its_scheme,
    r#"{ let f = |x| x; let g = { 0; f }; let a = g(1); let b = g("s"); (a + 1, b) }"#,
    prints(r#"[i64:2, "s"]"#)
);

run!(
    a_block_binding_the_generic_name_it_ends_in_names_its_scheme,
    r#"{ let g = { let f = |x| x; let h = f; h }; let a = g(1); let b = g("s"); (a + 1, b) }"#,
    prints(r#"[i64:2, "s"]"#)
);

run!(
    a_block_ending_in_generic_data_s_name_names_its_scheme,
    r#"{ let s = {f: |x| x}; let t = { 0; s }; let a = t.f(1); let b = t.f("s"); (a + 1, b) }"#,
    prints(r#"[i64:2, "s"]"#)
);

run!(
    a_sample_of_a_generic_name_names_its_scheme,
    r#"{ let f = |x| x; let c = 1; let g = c ~ f; let a = g(1); let b = g("s"); (a + 1, b) }"#,
    prints(r#"[i64:2, "s"]"#)
);

run!(
    a_name_of_a_block_ending_in_a_generic_name_is_forwarded_as_its_scheme,
    r#"{ let f = |x| x; let g = { 0; f }; let h = g; let a = h(1); let b = h("s"); (a + 1, b) }"#,
    prints(r#"[i64:2, "s"]"#)
);

run!(
    a_typed_read_in_a_block_ending_in_a_generic_name_is_decided_by_each_use,
    r#"{ let t = { let f = |k: i64| str::parse("[k]")$; 0; f }; let a: i64 = t(1); let b: f64 = t(2); (a, b) }"#,
    prints("[i64:1, f64:2.]")
);

run!(
    an_undecided_read_in_a_block_ending_in_a_generic_name_is_refused,
    r#"{ let r = { let f = (1, |k: i64| str::parse("[k]")); 0; f }; r }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

run!(
    an_undecided_read_in_a_block_ending_in_generic_data_is_refused,
    r#"{ let r = { 0; (1, |k: i64| str::parse("[k]")) }; r }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

// A part of a definition's value that is computed once reads a generic
// name at the level around the definition, and its copy's variables are
// seen from there through twins. A twin asks nothing of the variable it
// is the twin of: an instance of a function whose `'a: Concrete` nothing
// makes a value of stands in generic data as it does anywhere else, and a
// handler passed through it with its argument left open is still refused.
run!(
    an_unread_concrete_variable_stands_in_a_part_computed_once,
    "{ let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; let h = [list::nil, &[f]]; 0 }",
    is(Value::I64(0))
);

run!(
    an_unread_concrete_variable_stands_in_a_named_part_computed_once,
    "{ let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; \
       let h = array::iter({ let t = [list::nil, 1, &[f]]; t }); 0 }",
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    a_typed_handler_through_a_part_computed_once_decides_the_variable,
    "{ let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; let h = (list::nil, &[f]); \
       (*(h.1))[0]$(|v: i64| v) }",
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    an_open_handler_through_a_part_computed_once_is_refused,
    "{ let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; let h = (list::nil, &[f]); \
       (*(h.1))[0]$(|v| 0) }",
    refused("must be known here, a type-directed operation reads it");
    FuseExpect::None
);
