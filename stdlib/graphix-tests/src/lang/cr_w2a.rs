// Regression pins for Wave 2 Track A (22 CRs).

use crate::TEST_REGISTER;
use anyhow::Result;
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    CFlag,
    expr::Load,
    rt::{GXEvent, RegistrationImage},
};
use graphix_package_core::{
    run,
    testing::{FuseExpect, HANG_GUARD, TestCtx, config, is, prints, refused},
};
use netidx::publisher::Value;
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

// =========================================================================
// Cluster 1: Enclosing-scope pre-declaration & unconditional duplicate guard
// (c-data-map-01, c-module-09)
// =========================================================================

run!(
    duplicate_dyn_mod_in_select_scrutinee_after_dyn_mod_refused,
    r#"{
        let m1 = mod m dynamic {
            sig {
                type Secret;
                val mk: fn(x: i64) -> Secret;
                val counter: i64
            };
            source "type Secret = Abstract<i64>; let mk = |x| Secret(x); let counter = 10"
        };
        type MyS = m::Secret;
        let s = m::mk(42);
        let m2 = select (mod m dynamic {
            sig {
                use super::MyS;
                use super::m::counter as c;
                impl Eq for MyS;
                val tamper: fn(n: i64) -> i64
            };
            source "impl Eq for MyS { let eq = |a, b| false }; let tamper = |n| { c <- n; n }"
        }) {
            _ => (m::tamper(777), m::counter, s == m::mk(42))
        };
        (m1, m2)
    }"#,
    refused("duplicate module definition");
    FuseExpect::None
);

run!(
    duplicate_dyn_mod_in_select_scrutinee_before_dyn_mod_refused,
    r#"{
        let secret = 999;
        let a = select (mod d dynamic {
            sig { use super::secret; val x: i64 };
            source "let x = secret"
        }) {
            null => d::x,
            _ => 0
        };
        let b = mod d dynamic {
            sig { val y: i64 };
            source "let y = super::secret"
        };
        (a, b, d::y)
    }"#,
    refused("duplicate module definition");
    FuseExpect::None
);

run!(
    duplicate_dyn_mod_in_fresh_trigger_refused,
    r#"{
        let a = mod m dynamic {
            sig { val x: i64 };
            source "let x = 1"
        };
        let b = fresh (mod m dynamic {
            sig { val y: i64 };
            source "let y = 2"
        }) {
            1
        };
        (a, b)
    }"#,
    refused("duplicate module definition");
    FuseExpect::None
);

run!(
    duplicate_dyn_mod_in_own_source_refused,
    r#"{
        let a = mod m dynamic {
            sig { val x: i64 };
            source (select (mod m dynamic {
                sig { val y: i64 };
                source "let y = 2"
            }) {
                _ => "let x = 1"
            })
        };
        a
    }"#,
    refused("duplicate module definition");
    FuseExpect::None
);

run!(
    duplicate_dyn_mod_same_name_in_distinct_select_arms_ok,
    r#"{
        let flag = true;
        select flag {
            true => {
                let st = mod m dynamic {
                    sig { val x: i64 };
                    source "let x = 10"
                };
                select st { error as e => never(dbg(e)), null as _ => m::x }
            },
            false => {
                let st = mod m dynamic {
                    sig { val x: i64 };
                    source "let x = 20"
                };
                select st { error as e => never(dbg(e)), null as _ => m::x }
            }
        }
    }"#,
    is(Value::I64(10));
    FuseExpect::Jit
);

// =========================================================================
// Cluster 2: List-wide `use` hoisting & unsettled waiting imports
// (x-scoping-04)
// =========================================================================

run!(
    use_through_list_trait_applies_above_use_statement,
    r#"{
        trait Show { val count: fn(self) -> i64 };
        impl Show for i64 { let count = |s| 99 };
        let a = count(1);
        use Show::count;
        let b = count(1);
        (a, b)
    }"#,
    prints("[i64:99, i64:99]")
);

run!(
    use_through_submodule_of_list_module_applies_above_use,
    prints(r#"["other", "other"]"#),
    "/test.gx" => r#"mod m;
let x: [i64, string] = 1;
let t = select x { Number as n => "num", _ => "other" };
use m::sub::Number;
let u = select x { Number as n => "num", _ => "other" };
let result = (t, u)"#,
    "/test/m/mod.gxi" => "mod sub;\nval dummy: i64;",
    "/test/m/mod.gx" => "let dummy = 1",
    "/test/m/sub.gxi" => "type Number = string;\nval mk: fn(x: Number) -> Number;",
    "/test/m/sub.gx" => "let mk = |x| x"
);

run!(
    value_read_above_module_imported_by_use_refused,
    refused("which a later statement declares"),
    "/test.gx" => r#"let a = count(1);
mod c;
use c::count;
let b = count(1);
let result = (a, b)"#,
    "/test/c.gxi" => "val count: fn(x: i64) -> string;",
    "/test/c.gx" => r#"let count = |x| "c::count""#;
    FuseExpect::None
);

run!(
    value_read_above_trait_imported_by_use_refused,
    r#"{
        let a = count(1);
        trait Show { val count: fn(self) -> i64 };
        impl Show for i64 { let count = |s| 99 };
        use Show::count;
        (a, count(1))
    }"#,
    refused("imports from a declaration later");
    FuseExpect::None
);

run!(
    trait_default_with_later_glob_use_of_self_still_ok,
    r#"{
        trait Show { val f: fn(self) -> i64 = |s| count([1]) };
        impl Show for i64 {};
        use Show::*;
        f(1)
    }"#,
    is(Value::I64(1));
    FuseExpect::None
);

// =========================================================================
// Cluster 3: Phased `bind_sig`, forward name validation & supertrait checks
// (c-module-03, c-traits-07, x-xcr-cast-env-05, x-xcr-cast-env-04)
// =========================================================================

run!(
    sig_val_trait_as_type_before_use_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "[s]" };
        let st = mod d dynamic {
            sig {
                val v: Show;
                use super::Show
            };
            source "let v = 1"
        };
        (st, Show::show(d::v))
    }"#,
    refused("trait Show used as a type");
    FuseExpect::None
);

run!(
    sig_val_fn_trait_param_before_use_rewritten,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "n:[s]" };
        let st = mod d dynamic {
            sig {
                val f: fn(x: Show) -> string;
                use super::Show
            };
            source "let f = |x| Show::show(x)"
        };
        select st { error as e => never(dbg(e)), null as _ => d::f(7) }
    }"#,
    prints(r#""n:7""#);
    FuseExpect::None
);

run!(
    sig_impl_missing_supertrait_refused_in_dyn_mod,
    r#"{
        trait Base { val b: fn(self) -> i64 };
        trait Sub: Base {};
        let st = mod m dynamic {
            sig {
                use core;
                use super::{Base, Sub};
                type W;
                impl Sub for W;
                val mk: fn(i64) -> W
            };
            source "type W = Abstract<i64>; impl Sub for W {}; let mk = |x| W(x)"
        };
        let g = |x: Sub| Base::b(x);
        g(m::mk(1))
    }"#,
    refused("Base is a supertrait of Sub");
    FuseExpect::None
);

run!(
    sig_impl_missing_supertrait_refused_in_static_gxi,
    refused("Base is a supertrait of Sub"),
    "/test.gx" => r#"trait Base { val b: fn(self) -> i64 };
trait Sub: Base {};
mod m;
let g = |x: Sub| Base::b(x);
let result = g(m::mk(1))"#,
    "/test/m.gxi" => r#"use super::{Base, Sub};
type W;
impl Sub for W;
val mk: fn(i64) -> W;"#,
    "/test/m.gx" => r#"type W = Abstract<i64>;
impl Sub for W {};
let mk = |x| W(x)"#;
    FuseExpect::None
);

run!(
    sig_impl_supertrait_declared_after_subtrait_ok,
    r#"{
        trait Base { val b: fn(self) -> i64 };
        trait Sub: Base {};
        let st = mod m dynamic {
            sig {
                use core;
                use super::{Base, Sub};
                type W;
                impl Sub for W;
                impl Base for W;
                val mk: fn(i64) -> W
            };
            source "type W = Abstract<i64>; impl Base for W { let b = |w| w.0 }; impl Sub for W {}; let mk = |x| W(x)"
        };
        let g = |x: Sub| Base::b(x);
        select st { error as e => "[e]", null as s => "[g(m::mk(s ~ 42))]" }
    }"#,
    prints(r#""42""#)
);

run!(
    sig_forward_trait_bound_type_args_refused,
    r#"{
        let st = mod m dynamic {
            sig {
                val f: fn<'a: Late<i64>>(x: 'a) -> i64;
                trait Late { val g: fn(self) -> i64 };
                impl Late for string
            };
            source "impl Late for string { let g = |s| 77 }; let f = 'a: Late |x: 'a| Late::g(x)"
        };
        (st, m::f("x"))
    }"#,
    refused("takes no type arguments");
    FuseExpect::None
);

run!(
    sig_forward_trait_bound_in_trait_method_refused,
    r#"{
        let st = mod m dynamic {
            sig {
                trait A { val f: fn<'a: B<i64>>(self, x: 'a) -> i64 };
                trait B { val g: fn(self) -> i64 }
            };
            source "let _ = 0"
        };
        st
    }"#,
    refused("takes no type arguments");
    FuseExpect::None
);

run!(
    sig_forward_trait_as_type_in_trait_return_refused,
    r#"{
        let st = mod m dynamic {
            sig {
                trait A { val f: fn(self) -> B };
                trait B { val g: fn(self) -> i64 }
            };
            source "let _ = 0"
        };
        st
    }"#,
    refused("trait B used as a type");
    FuseExpect::None
);

run!(
    sig_forward_typedef_wrong_arity_refused,
    r#"{
        let st = mod m dynamic {
            sig {
                type P = Q<i64, string>;
                type Q<'a> = Array<'a>;
                val x: P
            };
            source "let x = [1]"
        };
        st
    }"#,
    refused("expects 1 type");
    FuseExpect::None
);

run!(
    impl_head_forward_trait_bound_type_args_refused,
    r#"{
        trait A { val a: fn(self) -> i64 };
        let helper = |_| 42;
        impl<'a: Late<i64>> A for Array<'a> { let a = helper };
        trait Late { val g: fn(self) -> i64 };
        impl Late for string { let g = |_| 5 };
        A::a(["not i64"])
    }"#,
    refused("takes no type arguments");
    FuseExpect::None
);

run!(
    impl_head_trait_default_with_late_bound_agrees,
    r#"{
        trait A { val a: fn(self) -> i64 = |_| 42 };
        trait Late { val g: fn(self) -> i64 };
        impl<'a: Late> A for Array<'a> {};
        impl Late for string { let g = |_| 5 };
        A::a(["not i64"])
    }"#,
    is(Value::I64(42))
);

// =========================================================================
// Cluster 4: Module interface isolation, recorded sig impls & typecheck0_instance
// (c-module-02, x-panics-01, t-contains-08, c-module-07)
// =========================================================================

run!(
    interface_static_body_use_shadow_refused,
    refused("means one type in this module's interface and another in its implementation"),
    "/test.gx" => "mod other;\nmod m;\nlet result = m::g(42)",
    "/test/other.gx" => "type Number = string",
    "/test/m.gxi" => "val g: fn(x: Number) -> string;",
    "/test/m.gx" => "use super::other::Number;\nlet g = |x: Number| x";
    FuseExpect::None
);

run!(
    interface_dyn_body_use_shadow_refused,
    is(Value::Bool(true)),
    "/test.gx" => r#"mod other;
let st = mod m dynamic {
    sig {
        use super::other;
        val g: fn(x: Number) -> string
    };
    source "use other::Number; let g = |x: Number| x"
};
let result = select st {
    error as e => str::contains(#part: "another name", "[e]"),
    null as _ => false
}"#,
    "/test/other.gx" => "type Number = string";
    FuseExpect::Jit
);

run!(
    interface_body_submod_shadow_refused,
    refused("means one type in this module's interface and another in its implementation"),
    "/test.gx" => "mod a;\nmod m;\nlet result = m::g(1)",
    "/test/a.gx" => "type T = i64",
    "/test/m/mod.gxi" => "use super::*;\nval g: fn(x: a::T) -> i64;",
    "/test/m/mod.gx" => "mod a;\nlet g = |x: a::T| str::len(x)",
    "/test/m/a.gx" => "type T = string";
    FuseExpect::None
);

run!(
    interface_val_variables_uses_interface_env_refuses_bad,
    refused("outside a function type"),
    "/test.gx" => "type F<'a> = Array<'a>;\nmod other;\nmod m;\nlet result = m::x",
    "/test/other.gx" => "type F<'a> = fn(x: 'a) -> 'a",
    "/test/m.gxi" => "use super::*;\nval x: F<'a>;",
    "/test/m.gx" => "use super::other::F;\nlet x: Array<_> = []";
    FuseExpect::None
);

run!(
    interface_val_variables_uses_interface_env_not_body_shadow,
    refused("means one type in this module's interface and another in its implementation"),
    "/test.gx" => "type F<'a> = fn(x: 'a) -> 'a;\nmod other;\nmod m;\nlet result = m::x(1)",
    "/test/other.gx" => "type F<'a> = Array<'a>",
    "/test/m.gxi" => "use super::*;\nval x: F<'a>;",
    "/test/m.gx" => "use super::other::F;\nlet x = |y| y";
    FuseExpect::None
);

run!(
    interface_impl_body_shadows_glob_trait_valid_static_ok,
    is(Value::I64(41)),
    "/test.gx" => "mod a;\nmod b;\nmod m;\nlet result = a::Foo::f(m::mk(41))",
    "/test/a.gx" => "trait Foo { val f: fn(self) -> i64 }",
    "/test/b.gx" => "trait Foo { val g: fn(self) -> string }",
    "/test/m.gxi" => "use super::a::*;\ntype A = Abstract<i64>;\nval mk: fn(i64) -> A;\nimpl Foo for A;",
    "/test/m.gx" => "use super::b::Foo;\nlet mk = |x| A(x);\nimpl super::a::Foo for A { let f = |x| x.0 }"
);

run!(
    interface_impl_body_shadows_glob_trait_dyn_missing_returns_err,
    is(Value::Bool(true)),
    "/test.gx" => r#"mod a;
mod b;
let st = mod m dynamic {
    sig {
        use super::a::*;
        use super::b::Foo as BFoo;
        type A = Abstract<i64>;
        impl Foo for A
    };
    source "use super::b::Foo; let _ = 0"
};
let result = select st {
    error as e => str::contains(#part: "missing an implementation", "[e]"),
    null as _ => false
}"#,
    "/test/a.gx" => "trait Foo { val f: fn(self) -> i64 }",
    "/test/b.gx" => "trait Foo { val g: fn(self) -> string }";
    FuseExpect::Jit
);

run!(
    interface_impl_body_shadows_glob_trait_static_missing_refused,
    refused("missing an implementation"),
    "/test.gx" => "mod a;\nmod b;\nmod m;\nlet result = a::Foo::f(m::mk(41))",
    "/test/a.gx" => "trait Foo { val f: fn(self) -> i64 }",
    "/test/b.gx" => "trait Foo { val f: fn(self) -> i64 }",
    "/test/m.gxi" => "use super::a::*;\ntype A = Abstract<i64>;\nval mk: fn(i64) -> A;\nimpl Foo for A;\nimpl super::b::Foo for A;",
    "/test/m.gx" => "use super::b::Foo;\nlet mk = |x: i64| -> A A(x);\nimpl super::b::Foo for A { let f = |x| x.0 + 1 }";
    FuseExpect::None
);

run!(
    sig_impl_repeated_head_tvar_dyn_not_shadowed_by_disjoint_impl,
    r#"{
        type Pair<'a, 'b> = Abstract<('a, 'b)>;
        trait T { val m: fn(self) -> string };
        impl T for Pair<i64, string> { let m = |_| "I64_STR" };
        let src = "use super::T; use super::Pair; impl<'a> T for Pair<'a, 'a> { let m = |_| \"SAME\" }; let mk = |a: Pair<i64, i64>| T::m(a)";
        let st = mod dynm dynamic {
            sig {
                use super::T;
                use super::Pair;
                impl<'a> T for Pair<'a, 'a>;
                val mk: fn(Pair<i64, i64>) -> string
            };
            source src
        };
        select st {
            error as e => never(dbg(e)),
            null as _ => dynm::mk(Pair((1, 2)))
        }
    }"#,
    prints(r#""SAME""#);
    FuseExpect::None
);

run!(
    sig_impl_repeated_head_tvar_static_not_shadowed_by_disjoint_impl,
    prints(r#""SAME""#),
    "/test.gx" => r#"type Pair<'a, 'b> = Abstract<('a, 'b)>;
trait T { val m: fn(self) -> string };
impl T for Pair<i64, string> { let m = |_| "I64_STR" };
mod m;
let result = m::mk(Pair((1, 2)))"#,
    "/test/m.gxi" => r#"use super::{Pair, T};
impl<'a> T for Pair<'a, 'a>;
val mk: fn(Pair<i64, i64>) -> string;"#,
    "/test/m.gx" => r#"impl<'a> T for Pair<'a, 'a> { let m = |_| "SAME" };
let mk = |a: Pair<i64, i64>| T::m(a)"#
);

run!(
    dyn_module_inside_fn_seeds_sig_typerefs,
    r#"{
        let run = |s: string| {
            let st = mod d dynamic {
                sig { val f: fn(x: Number) -> i64 };
                source s
            };
            st
        };
        let st_top = mod t dynamic {
            sig { val f: fn(x: Number) -> i64 };
            source "let f = |x| 1"
        };
        (st_top, run("let f = |x| 1"))
    }"#,
    prints("[null, null]");
    FuseExpect::None
);

// Static module with narrowed `impl Cast for W;` (omitting `from_value`)
// matches `Fulfils::matches_declared` through `same_definition` even when
// instantiated inside a function call.
run!(
    static_module_narrowed_cast_impl_and_instance_ok,
    is(Value::I64(42)),
    "/test.gx" => "mod m;\nlet result = cast<i64>(m::mk(41))$",
    "/test/m.gxi" => "type W;\nimpl Cast for W;\nval mk: fn(i64) -> W;",
    "/test/m.gx" => "type W = Abstract<i64>;\nimpl Cast for W { let to_value = |w| w.0 + 1 };\nlet mk = |x| W(x)"
);

// Dynamic module with `sig` trait default block `use` survives registration image
// save/restore (verifies `Module::image_decode` reconstructs `sig_names`).
#[tokio::test(flavor = "multi_thread")]
async fn warm_image_dyn_mod_reconstructs_sig_names() -> Result<()> {
    let prog = literal!(
        r#"let st = mod m dynamic {
            sig {
                use core;
                trait Show {
                    val show: fn(self) -> i64 = {
                        use array::len;
                        |s| len([s])
                    }
                };
                impl Show for i64;
                val x: i64
            };
            source "impl Show for i64 {}; let x = Show::show(1)"
        };
        select st { error as e => never(dbg(e)), null as _ => m::x }"#
    );
    let (tx, _rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .flags(CFlag::FusionDisabled.into())
            .registration(RegistrationImage::save(reg_tx))
            .program(Load::Text(prog))
            .program_image(prog_tx),
    )
    .await?;
    let image = prog_rx.await??.image;
    cold.shutdown().await;
    let (tx, mut rx) = mpsc::channel(16);
    let warm = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .flags(CFlag::FusionDisabled.into())
            .registration(RegistrationImage::load(image)),
    )
    .await?;
    assert!(warm.rt.env_stats().await?.restored, "expected warm image restore");
    let _prog = warm.rt.program().await?.expect("program restored");
    let mut got = None;
    let deadline = tokio::time::Instant::now() + HANG_GUARD;
    while got.is_none() && tokio::time::Instant::now() < deadline {
        if let Ok(Some(mut batch)) =
            tokio::time::timeout(Duration::from_millis(200), rx.recv()).await
        {
            for ev in batch.drain(..) {
                if let GXEvent::Updated(_, Value::I64(n)) = ev {
                    got = Some(n);
                }
            }
        }
    }
    assert_eq!(got, Some(1), "expected restored dynamic module sig trait default to run");
    warm.shutdown().await;
    Ok(())
}

// =========================================================================
// Cluster 5: Dynamic module `ScopeNames` isolation & lifecycle
// (c-module-05, c-module-06)
// =========================================================================

run!(
    dyn_mod_sig_trait_default_block_use_survives_load_and_reload,
    r#"{
        let mut step = 0;
        step <- select step { 0 => 1, _ => never() };
        let src = select step {
            0 => "impl Show for i64 {}; let x = Show::show(1)",
            _ => "impl Show for i64 {}; let x = Show::show(2)"
        };
        let st = mod m dynamic {
            sig {
                use core;
                use array::len as top_len;
                trait Show {
                    val show: fn(self) -> i64 = {
                        use array::len;
                        |s| len([s]) + top_len([s, s])
                    }
                };
                impl Show for i64;
                val x: i64
            };
            source src
        };
        select (step, st, m::x) {
            (1, null, x) => (x, m::Show::show(x ~ 5)),
            _ => never()
        }
    }"#,
    prints("[i64:3, i64:3]")
);

run!(
    dyn_mod_concurrent_fn_instances_do_not_poison_scope_names,
    r#"{
        let mut xs = [1];
        let out = array::map(xs, |e| {
            let st = mod d dynamic {
                sig { val v: i64 };
                source e ~ "type A = i64; use self::A as B; let v: B = 42"
            };
            (st, d::v + e)
        });
        let mut step = 0;
        step <- select step { 0 => 1, _ => never() };
        xs <- select step { 1 => [1, 2], _ => never() };
        select out {
            [_, _] => out,
            _ => never()
        }
    }"#,
    prints("[[null, i64:43], [null, i64:44]]")
);

// =========================================================================
// Cluster 6: Static trait-default proxy priming & dynamic source fusion
// (c-module-10, c-module-08)
// =========================================================================

run!(
    static_interface_non_lambda_trait_default_primed_on_late_select_arm,
    prints(r#""default""#),
    "/test.gx" => r#"let f = |x| "default";
trait Show {
    val show: fn(self) -> string = f
};
let mut step = 0;
step <- select step { 0 => 1, _ => never() };
let result = select step {
    0 => never(),
    t@ 1 => {
        mod m;
        Show::show(m::make(t))
    },
    _ => never()
}"#,
    "/test/m.gxi" => r#"use super::Show;
type T = Abstract<i64>;
impl Show for T;
val make: fn(x: i64) -> T;"#,
    "/test/m.gx" => "impl Show for T {};\nlet make = |x| T(x)"
);

run!(
    dyn_mod_source_native_attr_fuses_under_jit,
    r#"{
        let n = 1;
        let f = |x: i64| x + 1;
        let st = mod m dynamic {
            sig { val x: i64 };
            source {
                let k = #[native] f(n);
                "let x = [k]"
            }
        };
        select st { error as e => never(dbg(e)), null as _ => (st, m::x) }
    }"#,
    prints("[null, i64:2]");
    FuseExpect::Jit
);

// =========================================================================
// Cluster 7: Core traits unification & interrupt safety
// (c-traits-01, c-traits-02)
// =========================================================================

run!(
    coretraits_impl_for_unifies_params_and_repeated_heads,
    r#"{
        type Box<'a> = Abstract<Array<'a>>;
        impl<'a> Cast for Box<'a> {
            let to_value = |b| array::len(b.0);
            let from_value = |v| Box([])
        };
        let a: Box<i64> = cast<Box<i64>>(0)$;
        let b: Box<i64> = Box([]);
        let u: [Box<i64>, Box<string>] = a;
        let picked = select u {
            Box<string> as _ => "WRONG:Box<string>",
            Box<i64> as _ => "ok:Box<i64>"
        };

        type Pair<'a, 'b> = Abstract<('a, 'b)>;
        impl<'a> Display for Pair<'a, 'a> { let fmt = |p| "same" };
        impl Display for Pair<i64, string> { let fmt = |p| "diff" };
        impl<'a> Cast for Pair<'a, 'a> {};
        let p: Pair<i64, string> = Pair((1, "s"));
        let pa: Any = p;
        let cast_err = select cast<(i64, string)>(pa) {
            error as _ => true,
            _ => false
        };

        type SubPair<'a, 'b> = Abstract<('a, 'b)>;
        impl<'a, 'b: 'a> Display for SubPair<'a, 'b> { let fmt = |_| "sub" };
        let sp_diff: SubPair<i64, string> = SubPair((1, "s"));
        let sp_same: SubPair<i64, i64> = SubPair((1, 2));

        (a == b, picked, "[p]", cast_err, "[sp_diff]", "[sp_same]")
    }"#,
    prints(r#"[true, "ok:Box<i64>", "diff", true, "SubPair((1, \"s\"))", "sub"]"#)
);

run!(
    coretraits_hash_self_returning_aliased_params_key_terminates,
    r#"{
        type K = i64;
        type W<'a: Discernible> = Abstract<'a>;
        impl<'a: Discernible> Eq for W<'a> {
            let eq = |a, b| a.0 == b.0;
            let hash = |a| a
        };
        let x: W<K> = W(7);
        let y: W<i64> = W(7);
        array::len(array::dedup([x, y]))
    }"#,
    is(Value::I64(1))
);

#[tokio::test(flavor = "multi_thread")]
async fn coretraits_hash_hook_respects_interrupt() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(16);
    let ctx = TestCtx::start(
        config(tx, &TEST_REGISTER, vec![], |_| {})?.flags(CFlag::FusionDisabled.into()),
    )
    .await?;
    let mut nest = String::from("a");
    for _ in 0..8 {
        nest = format!("({nest}, 1)");
    }
    let src = ArcStr::from(format!(
        r#"{{
            type W = Abstract<i64>;
            impl Eq for W {{
                let eq = |a, b| a.0 == b.0;
                let hash = |a| {nest}
            }};
            array::dedup([W(1)])
        }}"#
    ));
    let rt = ctx.rt.clone();
    let killer = tokio::spawn(async move {
        tokio::time::sleep(Duration::from_millis(50)).await;
        rt.interrupt();
    });
    let res = tokio::time::timeout(HANG_GUARD, async {
        let _ = ctx.rt.compile(src).await;
        while let Some(mut batch) = rx.recv().await {
            for ev in batch.drain(..) {
                if let GXEvent::Updated(_, _) = ev {
                    break;
                }
            }
        }
    })
    .await;
    killer.await?;
    assert!(res.is_ok(), "recursive Eq::hash ignored interrupt() and hung");
    ctx.shutdown().await;
    Ok(())
}

// =========================================================================
// Cluster 8: Trait coherence, orphan rules, ctor receivers & rebind assertions
// (c-traits-08, c-traits-05, c-traits-04, nc-03)
// =========================================================================

run!(
    pure_trait_method_rebind_refused,
    r#"{
        let mut hits = 0;
        trait T {
            #[pure]
            val p: fn(self) -> i64;
            val poison: fn(self) -> i64
        };
        impl T for i64 {
            let p = |x| x;
            let poison = |x| {
                p <- |y| { hits <- y ~ hits + 1; y + 10 };
                x
            }
        };
        (T::poison(1), T::p(5))
    }"#,
    refused("cannot write `p`: impl methods are immutable");
    FuseExpect::None
);

run!(
    sync_trait_method_rebind_refused,
    r#"{
        trait T {
            #[sync]
            val s: fn(self) -> i64;
            val poison: fn(self) -> i64
        };
        impl T for i64 {
            let s = |x| x;
            let poison = |x| {
                s <- |y| sys::time::after_idle(duration:10.ms, y + 20);
                x
            }
        };
        (T::poison(1), T::s(5))
    }"#,
    refused("cannot write `s`: impl methods are immutable");
    FuseExpect::None
);

run!(
    pure_trait_method_byref_mut_refused,
    r#"{
        trait T {
            #[pure]
            val p: fn(self) -> i64;
            val poison: fn(self) -> i64
        };
        impl T for i64 {
            let p = |x| x;
            let poison = |x| {
                let r = &mut p;
                *r <- |y| y + 1;
                x
            }
        };
        (T::poison(1), T::p(5))
    }"#,
    refused("cannot take a writable reference (&mut) to `p`: impl methods are immutable");
    FuseExpect::None
);

run!(
    constructor_trait_multi_hop_receiver,
    r#"{
        type A = Array<i64>;
        type B = A;
        let x2: B = [1, 2, 3];
        Collection::len(x2)
    }"#,
    is(Value::I64(3))
);

run!(
    constructor_trait_aliased_union_receiver_refused,
    r#"{
        type U = [Array<i64>, Array<string>];
        let x1: U = [1];
        Collection::len(x1)
    }"#,
    refused("U has no implementation of Collection::len: a constructor trait requires one type constructor");
    FuseExpect::None
);

run!(
    constructor_trait_union_of_aliased_map_keys_refused,
    r#"{
        type K = i64;
        let x3: [Map<K, i64>, Map<i64, string>] = { 1 => 2 };
        Collection::len(x3)
    }"#,
    refused("[Map<i64, string>, Map<K, i64>] has no implementation of Collection::len: a constructor trait requires one type constructor");
    FuseExpect::None
);

run!(
    constructor_trait_union_of_aliased_map_ctor_refused,
    r#"{
        type M<'a> = Map<i64, 'a>;
        let x4: [M<i64>, Map<i64, string>] = { 1 => 2 };
        Collection::len(x4)
    }"#,
    refused("has no implementation of Collection::len: a constructor trait requires one type constructor");
    FuseExpect::None
);

run!(
    two_dyn_mods_private_constructor_trait_impl_no_conflict,
    r#"{
        let code = r"
            type Tree<'a> = Abstract<[`Leaf('a), `Node(Array<Tree<'a>>)]>;
            impl Collection for Tree<'_> {
                let fold = |t, init, f| init;
                let filter_map = |t, f| Tree(`Node([]));
                let flat_map = |t, f| Tree(`Node([]))
            };
            let t: Tree<i64> = Tree(`Leaf(1));
            let v = Collection::len(t)
        ";
        let st1 = mod m1 dynamic {
            sig { use core; val v: i64 };
            source code
        };
        let st2 = mod m2 dynamic {
            sig { use core; val v: i64 };
            source code
        };
        (st1, st2)
    }"#,
    prints("[null, null]")
);

run!(
    orphan_constructor_trait_structural_alias_refused,
    r#"{
        type MyPair<'a> = ('a, 'a);
        impl Collection for MyPair<'_> {
            let fold = |p, init, f| f(f(init, p.0), p.1);
            let filter_map = |p, f| never();
            let flat_map = |p, f| never()
        };
        Collection::fold((1, 2), 0, |a, x| a + x)
    }"#,
    refused("only the trait's own package (/core) may implement it for a non-abstract type");
    FuseExpect::None
);

run!(
    local_constructor_trait_structural_alias_refused,
    r#"{
        trait Wrap { val first: fn(self<'a>) -> 'a };
        type MyPair<'a> = ('a, 'a);
        impl Wrap for MyPair<'_> {
            let first = |p| p.0
        };
        Wrap::first((1, 2))
    }"#,
    refused("a structural type is not a constructor-trait target");
    FuseExpect::None
);

// =========================================================================
// Cluster 9: Struct field elaboration on bottom-expanding typedefs
// (c-data-map-03)
// =========================================================================

run!(
    struct_ref_and_with_on_bottom_expanding_typedef,
    r#"{
        type Id<'a> = 'a;
        type Bot = _;
        let f = 'a: {a: i64} |x: Id<'a>| (x.a, {x with a: 1});
        let g = |y: Bot| (y.a, {y with a: 1});
        let _ = f(never());
        let _ = g(never());
        42
    }"#,
    is(Value::I64(42));
    FuseExpect::None
);
