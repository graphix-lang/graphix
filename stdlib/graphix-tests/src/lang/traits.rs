// Traits: declarations, implementations, bounds, static dispatch, and
// dispatch over a union self type.

use anyhow::Result;
use arcstr::{ArcStr, literal};
use graphix_compiler::{CFlag, expr::Load};
use tokio::sync::mpsc;

use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, TestCtx, TestState, config, is, prints, refused},
};
use netidx::publisher::Value;

// A trait with one required method, implemented for an abstract type;
// called through its trait path.
run!(
    trait_basic_abstract,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(42)"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let result = Show::show(Counter(42))
    "#
);

// The trait's methods are module-like items: `use Trait::*` makes them
// callable bare. An implementation over a primitive is legal in the
// trait's own package.
run!(
    trait_use_bare_and_primitive,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 7"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        use Show::*;
        let result = show(7)
    "#
);

// A default method calls a sibling method bare; the implementor
// inherits it.
run!(
    trait_default_method,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 1 int 1"),
    "/test.gx" => r#"
        trait Show {
            val show: fn(self) -> string;
            val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
        };
        impl Show for i64 { let show = |x| "int [x]" };
        let result = Show::twice(1)
    "#
);

// An implementation may override a default.
run!(
    trait_default_overridden,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "own twice"),
    "/test.gx" => r#"
        trait Show {
            val show: fn(self) -> string;
            val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
        };
        impl Show for i64 {
            let show = |x| "int [x]";
            let twice = |x| "own twice"
        };
        let result = Show::twice(1)
    "#
);

// A trait as a bound: the generic body resolves per instance.
run!(
    trait_bound_generic,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "<int 3> <Counter(4)>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        impl Show for i64 { let show = |x| "int [x]" };
        use Show::show;
        let describe = 'a: Show |x: 'a| "<[show(x)]>";
        let result = "[describe(3)] [describe(Counter(4))]"
    "#
);

// A trait written as a parameter's type is a fresh bound per parameter
// (`fn(a: Show, b: Show)` is two variables).
run!(
    trait_arg_position,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 3 Counter(4)"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        impl Show for i64 { let show = |x| "int [x]" };
        use Show::show;
        let both = |a: Show, b: Show| "[show(a)] [show(b)]";
        let result = both(3, Counter(4))
    "#
);

// Calling with a type that has no implementation is a compile error.
run!(
    trait_no_impl_refused,
    refused("type mismatch Show does not contain string"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        let result = Show::show("not an int")
    "#
    ; FuseExpect::None
);

// A select inside a value of an impl's variable names it as the impl
// declares it, met through a cell the method's body made too.
run!(
    impl_variable_met_in_a_method_body_is_tested_at_run_time,
    prints("\"o\""),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for Array<'a> { let show = |x| select [x[0]$] { [`J] => "j", _ => "o" } };
        let result = Show::show([1])
    "#
    ; FuseExpect::Jit
);

// A test inside a value a trait declares by no name a program writes as a
// variable, a trait in argument position or a default's receiver, is made
// at run time; binding inside one is told by the trait.
run!(
    test_inside_a_trait_argument_is_made_at_run_time,
    prints("i64:2"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        let f = |s: Show| select s { `J => 1, _ => 2 };
        let result = f(1)
    "#
    ; FuseExpect::Jit
);

run!(
    test_inside_a_trait_argument_met_through_a_handle_is_made_at_run_time,
    prints("i64:2"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        let f = |s: Show| select [s] { [`J] => 1, _ => 2 };
        let result = f(1)
    "#
    ; FuseExpect::Jit
);

run!(
    binding_inside_a_trait_argument_told_by_the_trait,
    refused("let pattern `J does not match Show (4:29)"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        let f = |s: Show| { let `J = s; 1 };
        let result = f(1)
    "#
    ; FuseExpect::None
);

run!(
    test_inside_a_trait_argument_declared_by_a_named_variable,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(2))),
    "/test.gx" => r#"
        let f = 'a: [`J, i64] |s: 'a| select s { [`J, i64] as `J => 1, _ => 2 };
        let result = f(1)
    "#
);

run!(
    test_inside_a_default_receiver_is_made_at_run_time,
    prints("i64:2"),
    "/test.gx" => r#"
        trait Tag { val tag: fn(self) -> i64 = |x| select x { `J => 1, _ => 2 } };
        impl Tag for i64 {};
        let result = Tag::tag(1)
    "#
    ; FuseExpect::Jit
);

run!(
    test_inside_a_default_receiver_met_through_a_handle_is_made_at_run_time,
    prints("i64:2"),
    "/test.gx" => r#"
        trait Tag { val tag: fn(self) -> i64 = |x| select [x] { [`J] => 1, _ => 2 } };
        impl Tag for i64 {};
        let result = Tag::tag(1)
    "#
    ; FuseExpect::Jit
);

run!(
    test_inside_a_default_receiver_written_as_a_type_test,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(2))),
    "/test.gx" => r#"
        trait Tag { val tag: fn(self) -> i64 = |x| select x { [`J, i64] as `J => 1, _ => 2 } };
        impl Tag for i64 {};
        let result = Tag::tag(1)
    "#
);

// A required method missing from an implementation is a compile error.
run!(
    trait_missing_method_refused,
    refused("is missing the required method other"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string; val other: fn(self) -> i64 };
        impl Show for i64 { let show = |x| "int [x]" };
        let result = Show::show(1)
    "#
    ; FuseExpect::None
);

// Heads that unify conflict whatever their bounds say and whatever impls
// come after them: no specialization.
run!(
    trait_overlapping_bounded_head_refused,
    refused("conflicting implementation: T is already implemented for Array<'a>"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a: T> T for Array<'a> { let m = |x| 1 };
        impl T for Array<i64> { let m = |x| 2 };
        impl T for i64 { let m = |x| 3 };
        let result = T::m([1])
    "#
    ; FuseExpect::None
);

// Two implementations for one type conflict.
run!(
    trait_duplicate_impl_refused,
    refused("conflicting implementation: Show is already implemented for i64"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for i64 { let show = |x| "again [x]" };
        let result = Show::show(1)
    "#
    ; FuseExpect::None
);

// Dispatch over a union self type picks the member's implementation at
// runtime.
run!(
    trait_union_dispatch,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 5 Counter(6)"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        impl Show for i64 { let show = |x| "int [x]" };
        let pick = |b: bool, i: i64, c: Counter| -> [i64, Counter] select b { true => i, false => c };
        let result = "[Show::show(pick(true, 5, Counter(6)))] [Show::show(pick(false, 5, Counter(6)))]"
    "#
    ; FuseExpect::Jit
);

// A union member that names a union dispatches on that union's members.
run!(
    trait_union_dispatch_through_alias,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(1) str a int 3"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        type U = [i64, string];
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for string { let show = |x| "str [x]" };
        let pick = |n: i64| -> [U, Counter] select n { 0 => Counter(1), 1 => "a", n => n };
        let result = "[Show::show(pick(0))] [Show::show(pick(1))] [Show::show(pick(3))]"
    "#
);

// A member two names of the union reach is one arm of the dispatch.
run!(
    trait_union_dispatch_member_reached_twice,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "str a int 3"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for string { let show = |x| "str [x]" };
        type A = [i64, string];
        let pick = |n: i64| -> [A, i64] select n { 0 => "a", n => n };
        let result = "[Show::show(pick(0))] [Show::show(pick(3))]"
    "#
);

// So over a DAG of named unions, each name holding the two below it, at a
// call and through a function bounded by the trait.
run!(
    trait_union_dispatch_over_a_dag_of_names,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "str a int 3"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for string { let show = |x| "str [x]" };
        type L0 = [i64, string];
        type M0 = [string, i64];
        type L1 = [L0, M0];
        type M1 = [M0, L0];
        type L2 = [L1, M1];
        let show = 'a: Show |v: 'a| Show::show(v);
        let pick = |n: i64| -> L2 select n { 0 => "a", n => n };
        let result = "[show(pick(0))] [Show::show(pick(3))]"
    "#
);

// One type spelled two ways, inline and behind names, is one member.
run!(
    trait_union_dispatch_one_type_spelled_twice,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "arr 1 null str a arr 2"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for string { let show = |x| "str [x]" };
        impl Show for null { let show = |x| "null" };
        impl Show for Array<[i64, string]> { let show = |x| "arr [array::len(x)]" };
        type X = [i64, string];
        type Y = [string, i64];
        type A = [Array<X>, null];
        type B = [Array<[i64, string]>, Array<Y>, string];
        let pick = |n: i64| -> [A, B] select n { 0 => [1], 1 => null, 2 => "a", _ => ["b", 2] };
        let two: [Array<X>, Array<[i64, string]>, null] = [1, "c"];
        let result = "[Show::show(pick(0))] [Show::show(pick(1))] [Show::show(pick(2))] [Show::show(two)]"
    "#
);

// A member another member holds is tested before it, whichever is met
// first, so every member keeps its arm.
run!(
    trait_union_dispatch_member_another_holds,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if s == "arr(int 1) arr(str a,int 2) null str s arr(int 1) arr(str a,int 2)"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for string { let show = |x| "str [x]" };
        impl Show for null { let show = |x| "null" };
        impl<'a: Show> Show for Array<'a> {
            let show = |x| "arr([str::join(#sep: ",", array::map(x, |e| Show::show(e)))])"
        };
        type N = [Array<i64>, string];
        type W = [Array<[i64, string]>, null];
        type Z = [Array<i64>, string];
        let wide = |n: i64| -> [W, Z] select n { 0 => [1], 1 => ["a", 2], 2 => null, _ => "s" };
        let narrow = |n: i64| -> [N, W] select n { 0 => [1], _ => ["a", 2] };
        let result = "[Show::show(wide(0))] [Show::show(wide(1))] [Show::show(wide(2))] [Show::show(wide(3))] [Show::show(narrow(0))] [Show::show(narrow(1))]"
    "#
);

// Two members that share a value where neither holds the other are
// refused: a value of both would take the member the union puts first,
// and a union's order follows the names of its members.
run!(
    trait_union_dispatch_members_that_cross_refused,
    refused("type mismatch Show does not contain [Array<[i64, null]>, Array<[i64, string]>]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for Array<[i64, string]> { let show = |x| "arr-is" };
        impl Show for Array<[i64, null]> { let show = |x| "arr-in" };
        let x: [Array<[i64, string]>, Array<[i64, null]>] = [1];
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// Whatever the two members are named.
run!(
    trait_union_dispatch_members_that_cross_named_s_n_refused,
    refused("type mismatch Show does not contain [N, S]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for Array<[i64, string]> { let show = |x| "arr-is" };
        impl Show for Array<[i64, null]> { let show = |x| "arr-in" };
        type S = Array<[i64, string]>;
        type N = Array<[i64, null]>;
        let z: [S, N] = [1];
        let result = Show::show(z)
    "#
    ; FuseExpect::None
);

run!(
    trait_union_dispatch_members_that_cross_named_a1_b1_refused,
    refused("type mismatch Show does not contain [null, string, A1, B1]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for Array<[i64, string]> { let show = |x| "arr-is" };
        impl Show for Array<[i64, null]> { let show = |x| "arr-in" };
        impl Show for string { let show = |x| "s" };
        impl Show for null { let show = |x| "n" };
        type A1 = Array<[i64, string]>;
        type B1 = Array<[i64, null]>;
        type P = [A1, string];
        type Q = [B1, null];
        let p: [P, Q] = [1];
        let result = Show::show(p)
    "#
    ; FuseExpect::None
);

// A value of one member's type takes that member's impl, and a select
// over the union gives a value of both to the arm written first, whose
// bind is given that member's type.
run!(
    trait_union_dispatch_crossing_members_one_at_a_time,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if s == "arr-is arr-in arr-in arr-is"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for Array<[i64, string]> { let show = |x| "arr-is" };
        impl Show for Array<[i64, null]> { let show = |x| "arr-in" };
        let s: Array<[i64, string]> = [1];
        let n: Array<[i64, null]> = [1];
        let x: [Array<[i64, string]>, Array<[i64, null]>] = s;
        let n_first = select x {
            Array<[i64, null]> as a => { let a: Array<[i64, null]> = a; Show::show(a) },
            Array<[i64, string]> as a => Show::show(a)
        };
        let s_first = select x {
            Array<[i64, string]> as a => { let a: Array<[i64, string]> = a; Show::show(a) },
            Array<[i64, null]> as a => Show::show(a)
        };
        let result = "[Show::show(s)] [Show::show(n)] [n_first] [s_first]"
    "#
);

// Two arrays share the empty one whatever they hold, and one generic
// impl would still run at one member's type or the other's.
run!(
    trait_union_dispatch_two_arrays_cross_refused,
    refused("type mismatch Show does not contain [Array<i64>, Array<string>]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for Array<'a> { let show = |x| "arr" };
        let e: Array<i64> = [];
        let x: [Array<i64>, Array<string>] = e;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// Two tuples cross where each holds a part of the other.
run!(
    trait_union_dispatch_two_tuples_cross_refused,
    refused("type mismatch Show does not contain [(i64, [i64, string]), ([i64, null], i64)]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for (i64, [i64, string]) { let show = |x| "t-a" };
        impl Show for ([i64, null], i64) { let show = |x| "t-b" };
        let t: (i64, i64) = (1, 1);
        let x: [(i64, [i64, string]), ([i64, null], i64)] = t;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// A type an impl's bound meets as such a union does not implement the
// trait.
run!(
    trait_union_dispatch_crossing_under_an_impl_bound_refused,
    refused("type mismatch Show does not contain Array<[Array<[i64, null]>, Array<[i64, string]>]>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int" };
        impl Show for string { let show = |x| "str" };
        impl Show for null { let show = |x| "null" };
        impl<'a: Show> Show for Array<'a> {
            let show = |x| "arr([str::join(#sep: ",", array::map(x, |e| Show::show(e)))])"
        };
        let s: Array<[i64, string]> = [1];
        let xs: Array<[Array<[i64, string]>, Array<[i64, null]>]> = [s];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

// A type whose impl's bound refuses a union is told the bound's refusal.
run!(
    trait_impl_bound_crossing_names_the_members,
    refused("type mismatch Show does not contain Array<U>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for (i64, [i64, string]) { let show = |x| "is" };
        impl Show for ([i64, null], i64) { let show = |x| "ni" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "[array::map(xs, |x| Show::show(x))]"
        };
        type U = [(i64, [i64, string]), ([i64, null], i64)];
        let xs: Array<U> = [(1, 1), (null, 1), (1, "a")];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

run!(
    trait_impl_bound_crossing_nested_under_two_impls,
    refused("type mismatch Show does not contain Array<Array<U>>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for (i64, [i64, string]) { let show = |x| "is" };
        impl Show for ([i64, null], i64) { let show = |x| "ni" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "[array::map(xs, |x| Show::show(x))]"
        };
        type U = [(i64, [i64, string]), ([i64, null], i64)];
        let xs: Array<Array<U>> = [[(1, 1)]];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

// A bound that fails by a form collision says so.
run!(
    trait_impl_bound_form_collision_names_the_members,
    refused("type mismatch Show does not contain Array<U>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for fn(x: i64) -> i64 { let show = |x| "fi" };
        impl Show for fn(x: string) -> string { let show = |x| "fs" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "[array::map(xs, |x| Show::show(x))]"
        };
        type U = [fn(x: i64) -> i64, fn(x: string) -> string];
        let f = |x: i64| x;
        let xs: Array<U> = [f];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

// A bound whose type has no impl at all keeps the plain message.
run!(
    trait_impl_bound_missing_impl_names_the_type,
    refused("type mismatch Show does not contain Array<bool>"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "[array::map(xs, |x| Show::show(x))]"
        };
        let xs: Array<bool> = [true];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

// A type that reaches itself through its impl's bound is asked once, and the
// member that fails is named.
run!(
    trait_impl_bound_recursive_type_names_the_failing_member,
    refused("type mismatch Show does not contain T"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "[array::map(xs, |x| Show::show(x))]"
        };
        type T = [Array<T>, (i64, i64)];
        let xs: T = [];
        let result = Show::show(xs)
    "#
    ; FuseExpect::None
);

// A declared variable may be any type: a member holding one crosses
// whatever it may share a value with.
run!(
    trait_union_dispatch_declared_variable_may_cross_refused,
    refused("[(string, Array<string>), ('a, Array<i64>)] does not implement Show"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for ('a, Array<i64>) { let show = |x| "t1" };
        impl Show for (string, Array<string>) { let show = |x| "t2" };
        let f = |x: [('a, Array<i64>), (string, Array<string>)]| Show::show(x);
        let result = f(("a", []))
    "#
    ; FuseExpect::None
);

// A member that is a declared variable, or holds one, beside members no
// value of it can be: nothing crosses. Nor do two instantiations of an
// abstract type, whose values carry their parameters.
run!(
    trait_union_dispatch_members_apart,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if s == "int null str arr null tup tup box"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int" };
        impl Show for string { let show = |x| "str" };
        impl Show for null { let show = |x| "null" };
        impl<'a> Show for Array<'a> { let show = |x| "arr" };
        impl<'a, 'b> Show for ('a, 'b) { let show = |x| "tup" };
        type B<'a> = Abstract<Array<'a>>;
        impl<'a> Show for B<'a> { let show = |x| "box" };
        let f = 'a: NoFun + Show |x: ['a, null]| Show::show(x);
        let g = 'a: NoFun |x: [Array<'a>, null]| Show::show(x);
        let t: [(i64, i64), (string, string)] = (1, 1);
        let u: [(i64, [i64, string]), ([i64, string], [i64, string])] = (1, 1);
        let b: B<[i64, string]> = B([1]);
        let bs: [B<[i64, string]>, B<[i64, null]>] = b;
        let result = "[f(1)] [f(null)] [f("a")] [g([1])] [g(null)] [Show::show(t)] [Show::show(u)] [Show::show(bs)]"
    "#
);

// One typedef at two parameters shares what its expansions share, the
// empty array of each, wherever the members hold it.
run!(
    trait_union_dispatch_one_typedef_at_two_parameters_refused,
    refused("type mismatch Show does not contain [(Arr<i64>, i64), (Arr<string>, i64)]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Arr<'a> = Array<'a>;
        impl Show for (Arr<i64>, i64) { let show = |x| "ai" };
        impl Show for (Arr<string>, i64) { let show = |x| "as" };
        let p: (Arr<string>, i64) = ([], 1);
        let x: [(Arr<i64>, i64), (Arr<string>, i64)] = p;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// Whatever the two members are named.
run!(
    trait_union_dispatch_one_typedef_at_two_parameters_named_refused,
    refused("type mismatch Show does not contain [Abe, Zed]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Arr<'a> = Array<'a>;
        impl Show for (Arr<i64>, i64) { let show = |x| "ai" };
        impl Show for (Arr<string>, i64) { let show = |x| "as" };
        type Zed = (Arr<i64>, i64);
        type Abe = (Arr<string>, i64);
        let p: (Arr<string>, i64) = ([], 1);
        let x: [Zed, Abe] = p;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// A recursive typedef at two parameters shares the value that holds
// neither parameter.
run!(
    trait_union_dispatch_recursive_typedef_at_two_parameters_refused,
    refused("type mismatch Show does not contain [(L<i64>, i64), (L<string>, i64)]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type L<'a> = [`Cons('a, L<'a>), `Nil];
        impl Show for (L<i64>, i64) { let show = |x| "li" };
        impl Show for (L<string>, i64) { let show = |x| "ls" };
        let p: (L<string>, i64) = (`Nil, 1);
        let x: [(L<i64>, i64), (L<string>, i64)] = p;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// Two recursive typedefs whose values are finite share none where each
// level holds the pair again: the dispatch tells every value's member.
run!(
    trait_union_dispatch_recursive_typedefs_sharing_no_value,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Ns Ls Ni"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Ti = [`L(i64), `N(Ti, Ti)];
        type Ts = [`L(string), `N(Ts, Ts)];
        impl Show for `L(i64) { let show = |x| "Li" };
        impl Show for `L(string) { let show = |x| "Ls" };
        impl Show for `N(Ti, Ti) { let show = |x| "Ni" };
        impl Show for `N(Ts, Ts) { let show = |x| "Ns" };
        let a: Ts = `N(`L("a"), `L("b"));
        let b: Ts = `L("c");
        let c: Ti = `N(`L(1), `L(2));
        let x: [Ti, Ts] = a;
        let y: [Ti, Ts] = b;
        let z: [Ti, Ts] = c;
        let result = "[Show::show(x)] [Show::show(y)] [Show::show(z)]"
    "#
    ; FuseExpect::Jit
);

// Two that share a leaf share a value, and the call is refused.
run!(
    trait_union_dispatch_recursive_typedefs_sharing_a_leaf_refused,
    refused("type mismatch Show does not contain [`L(i64), `N(Tx, Tx), `N(Ty, Ty), `X, `Y]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Tx = [`L(i64), `X, `N(Tx, Tx)];
        type Ty = [`L(i64), `Y, `N(Ty, Ty)];
        impl Show for `L(i64) { let show = |x| "l" };
        impl Show for `X { let show = |x| "x" };
        impl Show for `Y { let show = |x| "y" };
        impl Show for `N(Tx, Tx) { let show = |x| "nx" };
        impl Show for `N(Ty, Ty) { let show = |x| "ny" };
        let p: Tx = `N(`L(1), `L(2));
        let x: [Tx, Ty] = p;
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// Members that hold one typedef at two parameters and share no value are
// apart, and so are two instantiations of an abstract type where one's
// parameter is a declared variable: they are one type or share no value.
run!(
    trait_union_dispatch_one_typedef_at_two_parameters_apart,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if s == "as ls ps w 2 w 1"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Arr<'a> = Array<'a>;
        type L<'a> = [`Cons('a, L<'a>), `Nil];
        type P<'a> = ('a, i64);
        type W<'a> = Abstract<Array<'a>>;
        impl Show for (Arr<i64>, i64) { let show = |x| "ai" };
        impl Show for (Arr<string>, string) { let show = |x| "as" };
        impl Show for (L<i64>, i64) { let show = |x| "li" };
        impl Show for (L<string>, string) { let show = |x| "ls" };
        impl Show for (P<i64>, i64) { let show = |x| "pi" };
        impl Show for (P<string>, i64) { let show = |x| "ps" };
        impl<'a> Show for W<'a> { let show = |x| "w [array::len(x.0)]" };
        let a: (Arr<string>, string) = ([], "s");
        let x: [(Arr<i64>, i64), (Arr<string>, string)] = a;
        let l: (L<string>, string) = (`Nil, "s");
        let y: [(L<i64>, i64), (L<string>, string)] = l;
        let p: (P<string>, i64) = (("a", 1), 1);
        let z: [(P<i64>, i64), (P<string>, i64)] = p;
        let g = 'a: NoFun |x: [W<'a>, W<i64>]| Show::show(x);
        let ws: W<string> = W(["a", "b"]);
        let wi: W<i64> = W([1]);
        let result = "[Show::show(x)] [Show::show(y)] [Show::show(z)] [g(ws)] [g(wi)]"
    "#
);

// A value of an abstract type made where nothing decided its parameter is a
// value of every instance where the representation only reads it (D50): the
// dispatch over [W<⊥>, W<i64>] takes it.
run!(
    trait_union_dispatch_takes_a_value_made_at_bottom,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "w 0 w 1"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type W<'a> = Abstract<Array<'a>>;
        impl<'a> Show for W<'a> { let show = |x| "w [array::len(x.0)]" };
        let g = 'a: NoFun |x: [W<'a>, W<i64>]| Show::show(x);
        let e = W([]);
        let wi: W<i64> = W([1]);
        let result = "[g(e)] [g(wi)]"
    "#
);

// The refusal prints the union a select inferred.
run!(
    trait_union_dispatch_crossing_names_an_inferred_union,
    refused(
        "a Show call over [Array<[i64, null]>, Array<[i64, string]>] tests each member"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for Array<[i64, string]> { let show = |x| "arr-is" };
        impl Show for Array<[i64, null]> { let show = |x| "arr-in" };
        let s: Array<[i64, string]> = [1];
        let n: Array<[i64, null]> = [1];
        let b = true;
        let x = select b { true => s, false => n };
        let result = Show::show(x)
    "#
    ; FuseExpect::None
);

// A member whose every value the members before it take has no arm: its
// values go to theirs.
run!(
    trait_union_dispatch_member_the_others_cover,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if s == "E(A) E(B) null str s int 7 E(B)"
    ),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl Show for string { let show = |x| "str [x]" };
        impl Show for null { let show = |x| "null" };
        impl Show for `A { let show = |x| "A" };
        impl Show for `B { let show = |x| "B" };
        impl Show for `C { let show = |x| "C" };
        impl<'a: Show> Show for Error<'a> { let show = |x| "E([Show::show(x.0)])" };
        type P = [Error<`A>, null];
        type Q = [Error<`B>, string];
        type R = [Error<[`A, `B]>, i64];
        let one = |n: i64| -> [P, Q, R]
            select n { 0 => error(`A), 1 => error(`B), 2 => null, 3 => "s", _ => 7 };
        let inline: [Error<`A>, Error<`B>, Error<[`A, `B]>, null] = error(`B);
        let result = "[Show::show(one(0))] [Show::show(one(1))] [Show::show(one(2))] [Show::show(one(3))] [Show::show(one(4))] [Show::show(inline)]"
    "#
);

// Members that share a value round a ring cross pair by pair.
run!(
    trait_union_dispatch_ring_of_members_refused,
    refused("type mismatch Show does not contain [null, Error<[`A, `B]>, Error<[`A, `C]>, Error<[`B, `C]>]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for null { let show = |x| "null" };
        impl Show for `A { let show = |x| "A" };
        impl Show for `B { let show = |x| "B" };
        impl Show for `C { let show = |x| "C" };
        impl<'a: Show> Show for Error<'a> { let show = |x| "E([Show::show(x.0)])" };
        type AB = [Error<[`A, `B]>, null];
        type BC = [Error<[`B, `C]>, null];
        type CA = [Error<[`C, `A]>, null];
        let ring = |n: i64| -> [AB, BC, CA]
            select n { 0 => error(`A), 1 => error(`C), _ => error(`B) };
        let result = Show::show(ring(0))
    "#
    ; FuseExpect::None
);

// A union member without an implementation is refused at the call.
run!(
    trait_union_member_missing_refused,
    refused("type mismatch Show does not contain [i64, string]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        let pick = |b: bool| -> [i64, string] select b { true => 1, false => "s" };
        let result = Show::show(pick(true))
    "#
    ; FuseExpect::None
);

// A dispatch over members that share a runtime form is refused: its
// select could not tell them apart.
run!(
    trait_union_dispatch_same_form_refused,
    refused("type mismatch Show does not contain [fn(x: i64) -> i64, fn(x: string) -> i64]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for fn(x: i64) -> i64 { let show = |f| "int fn" };
        impl Show for fn(x: string) -> i64 { let show = |f| "str fn" };
        let f: [fn(x: i64) -> i64, fn(x: string) -> i64] = |x: string| str::len(x);
        let result = Show::show(f)
    "#
    ; FuseExpect::None
);

// A dispatch over products that share a form at one part is taken where
// another part tells them apart.
run!(
    trait_union_dispatch_told_by_another_part,
    is(Value::String(literal!("a,b"))),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for (&i64, i64) { let show = |s| "a" };
        impl Show for (&string, string) { let show = |s| "b" };
        let a = 1;
        let b = "s";
        let d = |x: [(&i64, i64), (&string, string)]| Show::show(x);
        let result = "[d((&a, 1))],[d((&b, "s"))]"
    "#
    ; FuseExpect::None
);

// Where no other part tells them apart it is refused.
run!(
    trait_union_dispatch_untold_by_other_parts_refused,
    refused("type mismatch Show does not contain [(&i64, Array<i64>), (&string, Array<string>)]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for (&i64, Array<i64>) { let show = |s| "a" };
        impl Show for (&string, Array<string>) { let show = |s| "b" };
        let a = 1;
        let d = |x: [(&i64, Array<i64>), (&string, Array<string>)]| Show::show(x);
        let result = d((&a, [1]))
    "#
    ; FuseExpect::None
);

// A member another part tells from the first clears no pair of names
// for a later one that shares its form.
run!(
    trait_union_dispatch_told_member_clears_no_pair_refused,
    refused("type mismatch Show does not contain [(X, string, bool), (Y, i64, i64), (Y, string, bool)]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type X = {r: &i64};
        type Y = {r: &string};
        impl Show for (X, string, bool) { let show = |s| "a" };
        impl Show for (Y, i64, i64) { let show = |s| "b" };
        impl Show for (Y, string, bool) { let show = |s| "c" };
        let a = 1;
        let d = |x: [(X, string, bool), (Y, i64, i64), (Y, string, bool)]| Show::show(x);
        let result = d(({r: &a}, "s", true))
    "#
    ; FuseExpect::None
);

// So is one over an open member beside one whose form it may yet share.
run!(
    trait_union_dispatch_open_member_nothing_reaches_holds,
    prints("\"ref\""),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for &i64 { let show = |r| "ref" };
        impl Show for i64 { let show = |x| "int" };
        let y = never();
        let r: [&i64, 'a] = select true { true => &1, false => y };
        let result = Show::show(r)
    "#
    ; FuseExpect::None
);

// An interface-declared `fn(c: Collection)` exports and dispatches on
// both an Array and a Map.
run!(
    collection_generic_interface_declared,
    is(Value::I64(5)),
    "/test.gx" => r#"
mod m;
let result = m::csize([i64:1, i64:2, i64:3]) + m::csize({"a" => i64:1, "b" => i64:2})
"#,
    "/test/m.gxi" => r#"
val csize: fn(c: Collection) -> i64;
"#,
    "/test/m.gx" => r#"
let csize = |c: Collection| Collection::fold(c, i64:0, |acc, x| acc + i64:1)
"#
    ; FuseExpect::Jit);

// A trait method as a higher-order argument: the callback's call sites
// resolve by the element type.
run!(
    trait_method_as_callback,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::Array(a)) if &a[..] == [Value::from("int 1"), Value::from("int 2")])
    },
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        let result = array::map([1, 2], Show::show)
    "#
);

// A parameterized head: the element bound discharges through the
// implementation table.
run!(
    trait_parameterized_head,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[int 1, int 2]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "int [x]" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| "\[[str::join(#sep: ", ", array::map(xs, Show::show))]\]"
        };
        let result = Show::show([1, 2])
    "#
    ; FuseExpect::Jit
);

// The interface declares the trait and the implementation; a consumer
// module dispatches through the interface's declarations.
run!(
    trait_interface_declared,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(9)"),
    "/test.gx" => r#"
        mod m;
        let result = m::Show::show(m::make(9))
    "#,
    "/test/m.gxi" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter;
        impl Show for Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/m.gx" => r#"
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    "#
);

// A method named as a value outside the trait's module: its signature's
// names resolve where the trait wrote them, not where it is named.
run!(
    trait_method_value_from_another_module,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(9)"),
    "/test.gx" => r#"
        mod m;
        let show = m::Show::show;
        let result = show(m::make(9))
    "#,
    "/test/m.gxi" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter;
        impl Show for Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/m.gx" => r#"
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    "#
);

// A program is one package: a sibling module may implement the trait
// for a primitive.
run!(
    trait_impl_in_sibling_module,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 1"),
    "/test.gx" => r#"
        mod t;
        mod u;
        let result = t::Show::show(1)
    "#,
    "/test/t.gxi" => r#"
        trait Show { val show: fn(self) -> string }
    "#,
    "/test/t.gx" => r#"
        let unused = 0
    "#,
    "/test/u.gx" => r#"
        use super::t::Show;
        impl Show for i64 { let show = |x| "int [x]" }
    "#
);

// Modules with interfaces reach each other only through them: an impl
// a body adds without declaring it is unseen by its siblings' checks,
// and seen by the statements after them.
run!(
    trait_undeclared_impl_hidden_from_siblings,
    refused("type mismatch Show does not contain i64"),
    "/test.gx" => r#"
        mod t;
        mod a;
        mod b;
        let result = b::shown
    "#,
    "/test/t.gxi" => r#"
        trait Show { val show: fn(self) -> string }
    "#,
    "/test/t.gx" => r#"
        let unused = 0
    "#,
    "/test/a.gxi" => r#"
        val unused: i64
    "#,
    "/test/a.gx" => r#"
        use super::t::Show;
        impl Show for i64 { let show = |x| "int [x]" };
        let unused = 0
    "#,
    "/test/b.gxi" => r#"
        val shown: string
    "#,
    "/test/b.gx" => r#"
        let shown = super::t::Show::show(1)
    "#
    ; FuseExpect::None);

run!(
    trait_undeclared_impl_seen_after_its_siblings,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 1"),
    "/test.gx" => r#"
        mod t;
        mod a;
        let result = t::Show::show(1)
    "#,
    "/test/t.gxi" => r#"
        trait Show { val show: fn(self) -> string }
    "#,
    "/test/t.gx" => r#"
        let unused = 0
    "#,
    "/test/a.gxi" => r#"
        val unused: i64
    "#,
    "/test/a.gx" => r#"
        use super::t::Show;
        impl Show for i64 { let show = |x| "int [x]" };
        let unused = 0
    "#
);

// A constructor-trait parameter in an interface is a quantifier, its
// element included: each call has its own.
run!(
    interface_ctor_trait_param_per_call,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3)]),
    "/test.gx" => r#"
        mod m;
        let result = (m::csize(["a", "b"]), m::csize([<1, 2, 3>]))
    "#,
    "/test/m.gxi" => r#"
        val csize: fn(c: Collection) -> i64
    "#,
    "/test/m.gx" => r#"
        let csize = |c: Collection| Collection::fold(c, 0, |acc, x| acc + 1)
    "#
);

// A quantifier bounded by a constructor trait is a constructor applied,
// as a trait-typed parameter is, in either form and on either side of
// an interface.
const CTOR_QUANTIFIER: &str = r#"
{
  let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1);
  let same = 'c: Collection |c: 'c| -> 'c c;
  (csize(["a", "b"]), csize(same([<1, 2, 3>])))
}
"#;
run!(ctor_quantifier, CTOR_QUANTIFIER, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3)])
});

// A generic function's own quantifiers are known: a collection of a
// polymorphic builtin dispatches as any other.
run!(
    ctor_quantifier_over_a_generic_element,
    r#"{
        let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1);
        csize([<bit_not, 2, 3>])
    }"#,
    is(Value::I64(3))
);

run!(
    ctor_quantifier_in_an_interface,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3)]),
    "/test.gx" => r#"
        mod m;
        let result = (m::csize(["a", "b"]), m::csize([<1, 2, 3>]))
    "#,
    "/test/m.gxi" => r#"
        val csize: fn<'c: Collection>(c: 'c) -> i64
    "#,
    "/test/m.gx" => r#"
        let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1)
    "#
);

run!(
    ctor_quantifier_sig_over_a_param,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3)]),
    "/test.gx" => r#"
        mod m;
        let result = (m::csize(["a", "b"]), m::csize([<1, 2, 3>]))
    "#,
    "/test/m.gxi" => r#"
        val csize: fn<'c: Collection>(c: 'c) -> i64
    "#,
    "/test/m.gx" => r#"
        let csize = |c: Collection| Collection::fold(c, 0, |acc, x| acc + 1)
    "#
);

run!(
    ctor_param_sig_over_a_quantifier,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3)]),
    "/test.gx" => r#"
        mod m;
        let result = (m::csize(["a", "b"]), m::csize([<1, 2, 3>]))
    "#,
    "/test/m.gxi" => r#"
        val csize: fn(c: Collection) -> i64
    "#,
    "/test/m.gx" => r#"
        let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1)
    "#
);

// An implementation may be more general than its interface: the bounds it
// leaves off are the interface's to impose, and the names of its variables
// decide nothing.
run!(
    implementation_more_general_than_interface,
    prints("[i64:1, i64:2, i64:3, i64:3]"),
    "/test.gx" => r#"
        mod m;
        let result = [m::id(1), m::a(1, 2), m::b(3, 3), m::c(4, 3)]
    "#,
    "/test/m.gxi" => r#"
        val id: fn<'a: Number>(x: 'a) -> 'a;
        val a: fn<'a: Number>(x: 'a, y: 'a) -> 'a;
        val b: fn<'a: Number>(x: 'a, y: 'a) -> 'a;
        val c: fn<'a: Number>(x: 'a, y: 'a) -> 'a
    "#,
    "/test/m.gx" => r#"
        let id = |x| x;
        let a = 'c: Number |x: 'b, y: 'c| -> 'c y;
        let b = 'b: Number |x: 'c, y: 'b| -> 'b y;
        let c = |x: 'b, y: 'c| -> 'c y
    "#
);

run!(
    interface_with_nested_uses_pairs,
    |v: Result<&Value>| matches!(v, Ok(Value::F64(f)) if *f == 0.0),
    "/test.gx" => r#"
        mod m;
        let result = m::f(|x: i64| x)
    "#,
    "/test/m.gxi" => r#"
        val f: fn<'a: Number>(g: fn(x: 'a) -> 'a) -> f64
    "#,
    "/test/m.gx" => r#"
        let f = 'a: Number |g: fn(x: 'a) -> 'a| -> f64 0.0
    "#
);

run!(
    ctor_quantifier_wrong_bound_refused,
    refused("val csize is declared fn<'c: Collection>(c: 'c<'c#elem>) -> i64 but implemented fn<'c: Number>(c: 'c: unbound within Number) -> i64: type mismatch Number does not contain 'c<'c#elem>"),
    "/test.gx" => r#"
        mod m;
        let result = (m::csize(["a", "b"]), m::csize([<1, 2, 3>]))
    "#,
    "/test/m.gxi" => r#"
        val csize: fn<'c: Collection>(c: 'c) -> i64
    "#,
    "/test/m.gx" => r#"
        let csize = 'c: Number |c: 'c| 0
    "#
    ; FuseExpect::None);

// An abstract type's implementation may live in the type's package.
run!(
    trait_abstract_impl_in_type_package,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(3)"),
    "/test.gx" => r#"
        mod t;
        mod u;
        let result = t::Show::show(u::make(3))
    "#,
    "/test/t.gxi" => r#"
        trait Show { val show: fn(self) -> string }
    "#,
    "/test/t.gx" => r#"
        let unused = 0
    "#,
    "/test/u.gxi" => r#"
        type Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/u.gx" => r#"
        use super::t::Show;
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    "#
);

// A polymorphic binding used as a value is instantiated per occurrence.
run!(
    poly_value_two_types,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[1] [1.5]"),
    "/test.gx" => r#"
        let f = 'a: Number |x: 'a| x;
        let result = "[array::map([1], f)] [array::map([1.5], f)]"
    "#
    ; FuseExpect::Jit
);

// The same for a trait method passed as a value, then called on
// another type inside a bounded generic.
run!(
    trait_method_value_then_generic,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "int 3 Counter(4) [\"int 1\"]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        impl Show for i64 { let show = |x| "int [x]" };
        use Show::show;
        let both = |a: Show, b: Show| "[show(a)] [show(b)]";
        let mapped = array::map([1], Show::show);
        let result = "[both(3, Counter(4))] [mapped]"
    "#
);

// The core traits Eq, Ord, Display: operators and printing consult an
// implementation wherever one sits in the static type.

// A case-insensitive key: `==` calls the implementation.
run!(
    core_eq_abstract,
    is(Value::Bool(true)),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };
        let result = Key("Foo") == Key("FOO") && Key("a") != Key("b")
    "##
);

// Values an implementation calls equal hash equal: a dedup keeps one.
run!(
    core_eq_hash_agrees,
    is(Value::I64(1)),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };
        let result = array::len(array::dedup([Key("Foo"), Key("FOO"), Key("foo")]))
    "##; FuseExpect::None);

// A type with no Eq implementation dedups by its payload, beside a type
// that has one and with none anywhere.
run!(
    core_eq_absent_dedups_by_payload,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(2)]),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        type T = Abstract<i64>;
        impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };
        let ts = array::len(array::dedup([T(1), T(2), T(1)]));
        let ks = array::len(array::dedup([Key("a"), Key("A"), Key("b")]));
        let result = (ts, ks)
    "##
);

run!(
    abstract_dedups_by_payload,
    is(Value::I64(2)),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        let result = array::len(array::dedup([T(1), T(2), T(1)]))
    "##; FuseExpect::None);

// Inside a composite the walk calls it per element; the structural
// parts compare as values.
run!(
    core_eq_nested,
    is(Value::Bool(true)),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };
        let arrays = [Key("a"), Key("B")] == [Key("A"), Key("b")];
        let tuples = (Key("x"), 1) == (Key("X"), 1) && (Key("x"), 1) != (Key("X"), 2);
        let structs = {k: Key("q"), n: "n"} == {k: Key("Q"), n: "n"};
        let maps = {"a" => Key("v")} == {"a" => Key("V")};
        let variants = `Some(Key("z")) == `Some(Key("Z"));
        let result = arrays && tuples && structs && maps && variants
    "##
);

// A reversed order: `<` consults `Ord::cmp`, and so does the walk for
// a tuple holding the type.
run!(
    core_ord_abstract,
    is(Value::Bool(true)),
    "/test.gx" => r##"
        type Rev = Abstract<i64>;
        impl Ord for Rev {
            let cmp = |a, b| select (a.0, b.0) {
                (x, y) if x > y => `Less,
                (x, y) if x < y => `Greater,
                _ => `Equal
            }
        };
        let root = Rev(1) > Rev(2) && Rev(2) <= Rev(1) && Rev(3) >= Rev(3) && !(Rev(1) < Rev(2));
        let nested = (Rev(1), 5) > (Rev(2), 9) && (Rev(1), 5) < (Rev(1), 6);
        let result = root && nested
    "##
);

// A generic impl head matches a self type holding a declared variable, as
// Rust's `fn f<A: Show>(x: Vec<A>)` does; a declared variable without the
// impl's bound is refused at the definition.
run!(
    impl_head_over_a_declared_variable,
    prints(r#""arr""#),
    "/test.gx" => r##"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
        let f = 'a: Show |x: Array<'a>| -> string Show::show(x);
        let result = f([1, 2])
    "##
);

run!(
    impl_head_bound_reaches_the_call,
    refused("Array<'a> does not implement Show"),
    "/test.gx" => r##"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
        let h = |x: Array<'a>| -> string Show::show(x);
        let result = h([1])
    "##;
    FuseExpect::None
);

run!(
    abstract_compares_by_its_rep,
    refused("U has no Eq implementation"),
    "/test.gx" => r##"
        type U = Abstract<[fn(x: i64) -> i64, fn(x: string) -> i64]>;
        let f: [fn(x: i64) -> i64, fn(x: string) -> i64] = |x: i64| x;
        let result = U(f) == U(f)
    "##;
    FuseExpect::None
);

run!(
    abstract_function_has_no_order,
    refused("F has no Ord implementation"),
    "/test.gx" => r##"
        type F = Abstract<fn(x: i64) -> i64>;
        let result = array::sort([F(|x: i64| x)])
    "##;
    FuseExpect::None
);

run!(
    abstract_reference_is_no_key,
    refused("R must be Ordered here: R has no Ord implementation, so its values compare by its representation, which can't tell them apart or order them here; implement Ord for it"),
    "/test.gx" => r##"
        type R = Abstract<&i64>;
        let x = 1;
        let result = map::len({R(&x) => 1})
    "##;
    FuseExpect::None
);

// A reference under an abstract compares by what it names, as a bare one
// does, its type a parameter or written in the representation.
run!(
    abstract_reference_compares_by_target,
    prints("[true, true]"),
    "/test.gx" => r##"
        type R = Abstract<&i64>;
        type B<'a> = Abstract<'a>;
        let x = 1;
        let result = (R(&x) == R(&x), B(&x) == B(&x))
    "##;
    FuseExpect::None
);

// One with its own Eq and Ord implementations is what they say, whatever
// its representation holds.
run!(
    abstract_with_impls_is_its_own,
    is(Value::Bool(true)),
    "/test.gx" => r##"
        type F = Abstract<(i64, fn(x: i64) -> i64)>;
        impl Eq for F { let eq = |a, b| a.0.0 == b.0.0 };
        impl Ord for F {
            let cmp = |a, b| select (a.0.0, b.0.0) {
                (x, y) if x < y => `Less,
                (x, y) if x > y => `Greater,
                _ => `Equal
            }
        };
        let sorted = array::sort([F((2, |x: i64| x)), F((1, |x: i64| x))]);
        let result = sorted[0]$.0.0 == 1 && F((1, |x: i64| x)) == F((1, |x: i64| x * 2))
    "##;
    FuseExpect::None
);

// Printing: interpolation, nested anywhere in the printed type —
// arrays, structs, tuples, variants, a union member, a recursive type.
run!(
    core_display_interp,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s))
            if s == "#123|[#123, #456]|{c: #123, n: 5}|(#456, \"s\")|`Some(#123)|#123|7|`Cons(#123, `Cons(#456, `Nil))"
    ),
    "/test.gx" => r##"
        type Color = Abstract<{r: i64, g: i64, b: i64}>;
        impl Display for Color { let fmt = |c| "#[c.0.r][c.0.g][c.0.b]" };
        type L = [`Cons(Color, L), `Nil];
        let c1 = Color({r: 1, g: 2, b: 3});
        let c2 = Color({r: 4, g: 5, b: 6});
        let u1: [Color, i64] = c1;
        let u2: [Color, i64] = 7;
        let l: L = `Cons(c1, `Cons(c2, `Nil));
        let result = "[c1]|[[c1, c2]]|[{c: c1, n: 5}]|[(c2, "s")]|[`Some(c1)]|[u1]|[u2]|[l]"
    "##
);

// The core dispatchers are the operators: they work on every type,
// implementation or not, and the core traits hold as bounds for every
// type.
run!(
    core_dispatchers_structural,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "true|false|`Less|`Equal|`Greater|(1, 2)|#123"),
    "/test.gx" => r##"
        type Color = Abstract<{r: i64, g: i64, b: i64}>;
        impl Display for Color { let fmt = |c| "#[c.0.r][c.0.g][c.0.b]" };
        let same = 'a: Eq |x: 'a, y: 'a| Eq::eq(x, y);
        let show = 'a: Display |x: 'a| Display::fmt(x);
        let result = "[same(1, 1)]|[same("a", "b")]|[Ord::cmp(1, 2)]|[Ord::cmp((1, 2), (1, 2))]|[Ord::cmp("b", "a")]|[show((1, 2))]|[show(Color({r: 1, g: 2, b: 3}))]"
    "##
    ; FuseExpect::Jit
);

// A core trait method runs inside the comparison as often as the
// comparison needs it, so core declares it `#[pure]`: an async body, a
// stateful one and one that acts on the world are compile errors.
run!(
    core_method_async_refused,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Display for Key { let fmt = |k| sys::time::timer(duration:0.01s, false) ~ k.0 };
        let result = "[Key("a")]"
    "##
    ; FuseExpect::None
);

run!(
    core_method_state_refused,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        type K = Abstract<i64>;
        impl Display for K { let fmt = |a| "k[count(a)]" };
        let result = "[K(5)]"
    "##
    ; FuseExpect::None
);

run!(
    core_method_io_refused,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        type K = Abstract<i64>;
        impl Eq for K { let eq = |a, b| { println("eq"); a.0 == b.0 } };
        let result = K(1) == K(1)
    "##
    ; FuseExpect::None
);

// A method whose only `self` is its result has no call that could
// dispatch it, so outside core its declaration is refused, by the check
// as by the build.
run!(
    self_only_result_method_refused,
    refused("trait method mk takes no `self` argument"),
    "/test.gx" => r##"
        trait Mk { val mk: fn(x: i64) -> self };
        let result = 0
    "##
);

// `dbg` is diagnostic output, which `#[pure]` allows.
run!(
    core_method_dbg_allowed,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[K(1), K(2), K(3)]"),
    "/test.gx" => r##"
        type K = Abstract<i64>;
        impl Ord for K {
            let cmp = |a, b| dbg(select (a.0 < b.0, a.0 > b.0) {
                (true, _) => `Less,
                (_, true) => `Greater,
                _ => `Equal
            })
        };
        let result = "[array::sort([K(3), K(1), K(2)])]"
    "##; FuseExpect::None);

// ..with a warning that it prints as often as the function runs, once
// per definition; a definition without `dbg` warns of nothing.
async fn pure_dbg_warns(mode: Mode) -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    ctx.rt.compile(literal!("{ #[pure] let f = |x: i64| x + 1; f(1) }")).await?;
    for code in [
        "{ #[pure] let f = |x: i64| dbg(x) + 1; f(1) }",
        "{ type K = Abstract<i64>; impl Display for K { let fmt = |k| dbg(\"[k.0]\") }; \"[K(1)]\" }",
    ] {
        let error = ctx.rt.compile(ArcStr::from(code)).await.unwrap_err();
        assert!(format!("{error:#}").contains("prints with `dbg`"), "{code}: {error:#}");
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(pure_dbg_warns);

// A trait declares what every body of a method must be; an
// implementation's body and the default inherit it.
run!(
    trait_requirement_holds_an_impl,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        trait Score {
            #[pure]
            val score: fn(self) -> i64
        };
        impl Score for i64 { let score = |x| count(x) + x };
        let result = Score::score(3)
    "##
    ; FuseExpect::None
);

run!(
    trait_requirement_holds_the_default,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        trait Score {
            #[pure]
            val score: fn(self) -> i64 = |x| count(x)
        };
        impl Score for i64;
        let result = Score::score(3)
    "##
    ; FuseExpect::None
);

run!(
    trait_requirement_sync,
    refused("#[sync]: this function is async"),
    "/test.gx" => r##"
        trait Later {
            #[sync]
            val later: fn(self) -> i64
        };
        impl Later for i64 {
            let later = |x| sys::time::after_idle(duration:1.ms, x)
        };
        let result = Later::later(3)
    "##
    ; FuseExpect::None
);

run!(
    trait_requirement_met,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(7))),
    "/test.gx" => r##"
        trait Score {
            #[pure]
            val score: fn(self) -> i64;
            #[pure]
            val twice: fn(self) -> i64 = |x| Score::score(x) * 2
        };
        impl Score for i64 { let score = |x| x + 1 };
        let result = Score::twice(3) - 1
    "##
);

run!(
    trait_requirement_names_an_assertion,
    refused("#[native] on trait method score: a method requires only #[pure] or #[sync]"),
    "/test.gx" => r##"
        trait Score {
            #[native]
            val score: fn(self) -> i64
        };
        let result = 0
    "##
);

// `#[pure]` asserts it of any function, as `#[sync]` does.
run!(
    pure_definition_holds,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(2))),
    "/test.gx" => r##"
        #[pure]
        let f = |x: i64| x + 1;
        let result = f(1)
    "##
);

run!(
    pure_definition_refused,
    refused("#[pure]: this function is not a pure function"),
    "/test.gx" => r##"
        #[pure]
        let f = |x: i64| { println(x); x };
        let result = f(1)
    "##
    ; FuseExpect::None; build_only
);

// `println`/`dbg`/`log` print through the implementation too, on
// both engines (the builtin formats through the hook from inside a
// fused kernel's DynCall as well). A block's statements are unordered,
// so are its lines.
async fn core_display_println(mode: Mode) -> Result<()> {
    let code = r##"{
        type Color = Abstract<{r: i64, g: i64, b: i64}>;
        impl Display for Color { let fmt = |c| "#[c.0.r][c.0.g][c.0.b]" };
        let c = Color({r: 1, g: 2, b: 3});
        println(c);
        println([c, c]);
        println("[c]");
        dbg(#dest: `Stdout, {c, n: 1});
        42
    }"##;
    let (values, out) =
        super::dense_deltas::run_delta_fused(code, mode, FuseExpect::Jit).await?;
    assert_eq!(graphix_package_core::testing::as_i64s(&values), vec![42]);
    let (dbg, mut lines): (Vec<&str>, Vec<&str>) =
        out.lines().partition(|l| l.ends_with("): {c: #123, n: 1}"));
    lines.sort();
    assert_eq!(dbg.len(), 1, "{out}");
    assert_eq!(lines, ["#123", "#123", "[#123, #123]"], "{out}");
    Ok(())
}

modes!(core_display_println);

// A trait call on a union self type inside a lambda: the lowered select
// binds the call's argument nodes rather than recompiling their source.
run!(
    trait_union_dispatch_in_lambda,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "A1 Bx"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        type A = Abstract<i64>;
        type B = Abstract<string>;
        impl Show for A { let show = |a| "A[a.0]" };
        impl Show for B { let show = |b| "B[b.0]" };
        let f = |x: [A, B]| Show::show(x);
        let result = "[f(A(1))] [f(B("x"))]"
    "#
    ; FuseExpect::Jit
);

// Under `Any` (or an open cell) the runtime tag is the type id: an
// abstract value finds its type's implementation by id, and a site is
// built for each tag on first use; anything else is structural.
run!(
    core_dynamic_under_any,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "true|false|false|[key:Foo, 5]|key:Foo|true"),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };
        impl Display for Key { let fmt = |k| "key:[k.0]" };
        let a: Any = cast<Any>(Key("Foo"));
        let b: Any = cast<Any>(Key("FOO"));
        let five: Any = cast<Any>(5);
        let xs: Array<Any> = [a, five];
        let result = "[a == b]|[a != b]|[a == five]|[xs]|[a]|[xs == [b, five]]"
    "##
    ; FuseExpect::None
);

// `Value`'s own eq/cmp reach a core implementation, so a map is keyed
// by the user's Ord: a reversed order reverses the key order.
run!(
    core_map_keyed_by_ord,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "{T(2) => 2, T(1) => 1, T(0) => 0}|0|2"),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        impl Ord for T {
            let cmp = |x, y| select (x.0, y.0) {
                (a, b) if a < b => `Greater,
                (a, b) if a > b => `Less,
                _ => `Equal
            }
        };
        let m = {T(0) => 0, T(1) => 1, T(2) => 2};
        let result = "[m]|[m{T(0)}$]|[m{T(2)}$]"
    "##
    ; FuseExpect::Jit
);

// A map HOF builds its result under the user's Ord too.
run!(
    core_map_hof_keyed_by_ord,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "{T(2) => 2, T(1) => 1, T(0) => 0}|0|{T(2) => 3, T(1) => 2, T(0) => 1}|{T(2) => 2}"),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        impl Ord for T {
            let cmp = |x, y| select (x.0, y.0) {
                (a, b) if a < b => `Greater,
                (a, b) if a > b => `Less,
                _ => `Equal
            }
        };
        let m = {T(0) => 0, T(1) => 1, T(2) => 2};
        let filtered = map::filter_kv(m, |_, _| true);
        let mapped = map::map_kv(m, |k, v| (k, v + 1));
        let fm = map::filter_map_kv(m, |k, v| select v { 2 => `Keep((k, v)), _ => null });
        let result = "[filtered]|[filtered{T(0)}$]|[mapped]|[fm]"
    "##
);

// An Ord that calls distinct payloads equal UNIFIES map keys: the
// second insert replaces the first, and either spelling looks it up.
run!(
    core_map_key_unified,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "1|2|2"),
    "/test.gx" => r##"
        type Key = Abstract<string>;
        impl Ord for Key {
            let cmp = |a, b| select (str::to_lower(a.0), str::to_lower(b.0)) {
                (x, y) if x < y => `Less,
                (x, y) if x > y => `Greater,
                _ => `Equal
            }
        };
        let m = {Key("a") => 1, Key("b") => 9};
        let m2 = map::insert(m, Key("A"), 2);
        let result = "[map::len(m2) - 1]|[m2{Key("a")}$]|[m2{Key("A")}$]"
    "##
);

// The comparing builtins go through the same seam: sort, min, max.
run!(
    core_sort_min_max_by_ord,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[T(3), T(2), T(1)]|T(3)|T(1)"),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        impl Ord for T {
            let cmp = |x, y| select (x.0, y.0) {
                (a, b) if a < b => `Greater,
                (a, b) if a > b => `Less,
                _ => `Equal
            }
        };
        let xs = array::sort(#dir: `Ascending, [T(2), T(3), T(1)]);
        let result = "[xs]|[min(T(2), T(3), T(1))]|[max(T(2), T(3), T(1))]"
    "##
    ; FuseExpect::Jit
);

// A bottoming Ord resolves per key like NaN: a bottom key sorts below
// every real key and equal to its fellow bottom keys.
run!(
    core_bottom_key_rule,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[T(0), T(1), T(2)]|false|true|true"),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        impl Ord for T {
            let cmp = |x, y| select ((i64:1 /? x.0)$, (i64:1 /? y.0)$) {
                (a, b) if a < b => `Greater,
                (a, b) if a > b => `Less,
                _ => `Equal
            }
        };
        impl Eq for T { let eq = |x, y| (i64:1 /? x.0)$ == (i64:1 /? y.0)$ };
        let xs = array::sort(#dir: `Ascending, [T(2), T(0), T(1)]);
        let result = "[xs]|[T(0) == T(1)]|[T(0) == T(0)]|[T(0) < T(1)]"
    "##
    ; FuseExpect::Jit
);

// The same rule with the bottom written as a `never()` arm: a pure
// standing bottom, so `#[pure]` holds.
run!(
    core_bottom_key_rule_never_arm,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "[T(0), T(1), T(2)]|false|true|true"),
    "/test.gx" => r##"
        type T = Abstract<i64>;
        impl Ord for T {
            let cmp = |x, y| select (x.0, y.0) {
                (0, _) | (_, 0) => never(),
                (a, b) if a < b => `Less,
                (a, b) if a > b => `Greater,
                _ => `Equal
            }
        };
        impl Eq for T {
            let eq = |x, y| select (x.0, y.0) { (0, _) | (_, 0) => never(), (a, b) => a == b }
        };
        let xs = array::sort(#dir: `Ascending, [T(2), T(0), T(1)]);
        let result = "[xs]|[T(0) == T(1)]|[T(0) == T(0)]|[T(0) < T(1)]"
    "##
    ; FuseExpect::Jit
);

// An implementation method may be a builtin reference; the trait's
// signature, instantiated at the target, annotates the lambda.
run!(
    trait_builtin_bodied_impl,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait Masked { val masked: fn(self, m: i64) -> i64 };
        impl Masked for i64 { let masked = |x, m| 'core_bit_and };
        let result = Masked::masked(6, 3)
    "#
    ; FuseExpect::Jit
);

// The same, through a bound rather than the dispatcher — the builtin
// body is instantiated per resolved implementation.
run!(
    trait_builtin_bodied_bound,
    is(Value::I64(4)),
    "/test.gx" => r#"
        trait Masked { val masked: fn(self, m: i64) -> i64 };
        impl Masked for i64 { let masked = |x, m| 'core_bit_and };
        let f = 'a: Masked |v: 'a| Masked::masked(v, 12);
        let result = f(6) + f(1)
    "#
    ; FuseExpect::Jit
);

// An interface's `impl` declaration does not displace the type
// declarations that follow it.
run!(
    interface_type_after_impl,
    is(Value::I64(1)),
    "/test.gx" => r#"
        mod m;
        let result = m::f(`A)
    "#,
    "/test/m.gxi" => r#"
        trait T { val g: fn(self) -> i64 };
        type X;
        impl T for X;
        type Y = [`A, `B];
        val f: fn(y: Y) -> i64
    "#,
    "/test/m.gx" => r#"
        type X = Abstract<i64>;
        impl T for X { let g = |x| x.0 };
        let f = |y: Y| select y { `A => 1, `B => 2 }
    "#
);

// A core-trait implementation for a Rust-backed abstract type is
// refused (no payload to consult).
run!(
    core_impl_rust_backed_refused,
    |v: Result<&Value>| {
        matches!(&v, Err(e) if format!("{e:#}").contains("backed by Rust"))
    },
    "/test.gx" => r#"
        impl Display for sys::fs::tempdir::T { let fmt = |_| "a tempdir" };
        let result = 1
    "#
    ; FuseExpect::None
);

// A stream written in Graphix: `Mem` supplies `read` and the trait's
// default `read_all` works over it.
run!(
    graphix_defined_read,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "hello world"),
    "/test.gx" => r#"
        use sys::io::Read;
        type Mem = Abstract<&mut bytes>;
        impl Read for Mem {
            let read = |s, n| {
                let cell = s.0;
                let b = *cell;
                let take = (s, n) ~ select buffer::len(b) < n {
                    true => buffer::len(b),
                    false => n
                };
                *cell <- take ~ b[take..]$;
                select take { u64:0 => `Eof, k => k ~ b[..k]$ }
            }
        };
        let mut src = buffer::from_string("hello world");
        let m = Mem(&mut src);
        let result = buffer::to_string(Read::read_all(m)?)?
    "#
);

// The other derived method, on the same Graphix-defined stream:
// `read_exact` loops over `read` until it has n bytes.
run!(
    graphix_defined_read_exact,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "hello"),
    "/test.gx" => r#"
        use sys::io::Read;
        type Mem = Abstract<&mut bytes>;
        // reads one byte at a time, so read_exact has to loop
        impl Read for Mem {
            let read = |s, n| {
                let cell = s.0;
                let b = *cell;
                let take = (s, n) ~ select buffer::len(b) == u64:0 {
                    true => u64:0,
                    false => u64:1
                };
                *cell <- take ~ b[take..]$;
                select take { u64:0 => `Eof, k => k ~ b[..k]$ }
            }
        };
        let mut src = buffer::from_string("hello world");
        let m = Mem(&mut src);
        let result = select Read::read_exact(m, u64:5)? { `Eof => "<eof>", b => buffer::to_string(b)? }
    "#
);

// Many chunks join in arrival order: the defaults key them by count, so
// the eleventh comes after the tenth.
run!(
    graphix_defined_reads_join_many_chunks,
    prints(r#"["abcdefghijklmno", "pqrstuvwxyz"]"#),
    "/test.gx" => r#"
        use sys::io::Read;
        type Mem = Abstract<&mut bytes>;
        impl Read for Mem {
            let read = |s, n| {
                let cell = s.0;
                let b = *cell;
                let take = (s, n) ~ select buffer::len(b) == u64:0 {
                    true => u64:0,
                    false => u64:1
                };
                *cell <- take ~ b[take..]$;
                select take { u64:0 => `Eof, k => k ~ b[..k]$ }
            }
        };
        let mut a = buffer::from_string("abcdefghijklmnopqrstuvwxyz");
        let mut b = buffer::from_string("pqrstuvwxyz");
        let first = select Read::read_exact(Mem(&mut a), u64:15)? { `Eof => "<eof>", b => buffer::to_string(b)? };
        let rest = buffer::to_string(Read::read_all(Mem(&mut b))?)?;
        let result = [first, rest]
    "#
);

// Each read_exact on one stream takes its bytes where the last left off,
// and the one after the stream's last byte answers its end.
run!(
    graphix_defined_read_exact_twice,
    prints(r#"["hello", " world", "<eof>"]"#),
    "/test.gx" => r#"
        use sys::io::Read;
        type Mem = Abstract<&mut bytes>;
        // reads one byte at a time, so read_exact has to loop
        impl Read for Mem {
            let read = |s, n| {
                let cell = s.0;
                let b = *cell;
                let take = (s, n) ~ select buffer::len(b) == u64:0 {
                    true => u64:0,
                    false => u64:1
                };
                *cell <- take ~ b[take..]$;
                select take { u64:0 => `Eof, k => k ~ b[..k]$ }
            }
        };
        let mut src = buffer::from_string("hello world");
        let m = Mem(&mut src);
        let text = |b: [bytes, `Eof]| select b { `Eof => "<eof>", b => buffer::to_string(b)$ };
        let result = seq {
            let a = Read::read_exact(m, u64:5)$;
            let b = Read::read_exact(m, u64:6)$;
            let end = Read::read_exact(m, u64:6)$;
            (text(a), text(b), text(end))
        }
    "#
);

// Dynamic modules: a signature declares an impl as a gxi does; the
// consumer's calls reach the loaded implementation, also after reload.

const DYNAMIC_IMPL_DISPATCH: &str = r#"
{
    let source = """
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    """;
    sys::net::publish("/local/dimpl0", source)?;
    let status = mod foo dynamic {
        sig { use core;
            trait Show { val show: fn(self) -> string };
            type Counter;
            impl Show for Counter;
            val make: fn(x: i64) -> Counter
        };
        source sys::net::subscribe("/local/dimpl0")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => foo::Show::show(foo::make(9))
    }
}
"#;

run!(
    trait_dynamic_impl_dispatch,
    DYNAMIC_IMPL_DISPATCH,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(9)"); FuseExpect::None
);

// The trait's default method, reached through the dynamic module.
const DYNAMIC_IMPL_DEFAULT: &str = r#"
{
    let source = """
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    """;
    sys::net::publish("/local/dimpl1", source)?;
    let status = mod foo dynamic {
        sig { use core;
            trait Show {
                val show: fn(self) -> string;
                val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
            };
            type Counter;
            impl Show for Counter;
            val make: fn(x: i64) -> Counter
        };
        source sys::net::subscribe("/local/dimpl1")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => foo::Show::twice(foo::make(2))
    }
}
"#;

run!(
    trait_dynamic_impl_default,
    DYNAMIC_IMPL_DEFAULT,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(2) Counter(2)"); FuseExpect::None
);

// The loaded source dispatches on its own implementation internally.
const DYNAMIC_IMPL_INTERNAL: &str = r#"
{
    let source = """
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let describe = |x| Show::show(Counter(x))
    """;
    sys::net::publish("/local/dimpl2", source)?;
    let status = mod foo dynamic {
        sig { use core;
            trait Show { val show: fn(self) -> string };
            type Counter;
            impl Show for Counter;
            val describe: fn(x: i64) -> string
        };
        source sys::net::subscribe("/local/dimpl2")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => foo::describe(4)
    }
}
"#;

run!(
    trait_dynamic_impl_internal,
    DYNAMIC_IMPL_INTERNAL,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(4)"); FuseExpect::None
);

// A reload replaces the implementation; the consumer's call follows.
const DYNAMIC_IMPL_RELOAD: &str = r#"
{
    let one = """
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "one" };
        let make = |x| Counter(x)
    """;
    let two = """
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "two" };
        let make = |x| Counter(x)
    """;
    let mut source = one;
    sys::net::publish("/local/dimpl3", source)?;
    let status = mod foo dynamic {
        sig { use core;
            trait Show { val show: fn(self) -> string };
            type Counter;
            impl Show for Counter;
            val make: fn(x: i64) -> Counter
        };
        source sys::net::subscribe("/local/dimpl3")?
    };
    let shown = select status {
        error as e => never(dbg(e)),
        null as _ => foo::Show::show(foo::make(1))
    };
    source <- select shown { "one" => two, _ => never() };
    select shown { "two" => shown, _ => never() }
}
"#;

run!(
    trait_dynamic_impl_reload,
    DYNAMIC_IMPL_RELOAD,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "two")
);

// The trait lives OUTSIDE the dynamic module; its signature imports
// it, and the consumer dispatches through the outer trait's own name.
run!(
    trait_dynamic_impl_outer_trait,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(7)"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        let source = """
            type Counter = Abstract<i64>;
            impl Show for Counter { let show = |c| "Counter([c.0])" };
            let make = |x| Counter(x)
        """;
        sys::net::publish("/local/dimpl4", source)?;
        let status = mod foo dynamic {
            sig { use core;
                use super::Show;
                type Counter;
                impl Show for Counter;
                val make: fn(x: i64) -> Counter
            };
            source sys::net::subscribe("/local/dimpl4")?
        };
        let result = select status {
            error as e => never(dbg(e)),
            null as _ => Show::show(foo::make(7))
        }
    "#; FuseExpect::None
);

// An outer trait's DEFAULT method through a dynamic module: the
// default's binding produced at program start, long before the load,
// so the declared method binding is fed from its standing value.
run!(
    trait_dynamic_impl_outer_default,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "Counter(2) Counter(2)"),
    "/test.gx" => r#"
        trait Show {
            val show: fn(self) -> string;
            val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
        };
        let source = """
            type Counter = Abstract<i64>;
            impl Show for Counter { let show = |c| "Counter([c.0])" };
            let make = |x| Counter(x)
        """;
        sys::net::publish("/local/dimpl5", source)?;
        let status = mod foo dynamic {
            sig { use core;
                use super::Show;
                type Counter;
                impl Show for Counter;
                val make: fn(x: i64) -> Counter
            };
            source sys::net::subscribe("/local/dimpl5")?
        };
        let result = select status {
            error as e => never(dbg(e)),
            null as _ => Show::twice(foo::make(2))
        }
    "#; FuseExpect::None
);

// The static twin: the declared impl's `twice` is the outer trait's
// default, shared with the root's own i64 impl in the same cycle.
run!(
    trait_interface_outer_default,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if s == "Counter(2) Counter(2) / int 3 int 3")
    },
    "/test.gx" => r#"
        trait Show {
            val show: fn(self) -> string;
            val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
        };
        impl Show for i64 { let show = |x| "int [x]" };
        mod m;
        let result = "[Show::twice(m::make(2))] / [Show::twice(3)]"
    "#,
    "/test/m.gxi" => r#"
        use super::Show;
        type Counter;
        impl Show for Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/m.gx" => r#"
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "Counter([c.0])" };
        let make = |x| Counter(x)
    "#
);

// A trait's signature may name a type of the module that declares it,
// and an impl in another module whose method writes no types takes the
// signature's: the name means what it meant where the trait was declared,
// though the impl's module cannot see it.
run!(
    trait_signature_names_a_type_of_its_module,
    prints(r#"["Size", i64:3, "m"]"#),
    "/test.gx" => r#"
        mod m;
        type Meters = Abstract<i64>;
        impl m::Sized for Meters { let size = |x| `Size(x.0, "m") };
        let result = m::Sized::size(Meters(3))
    "#,
    "/test/m.gxi" => r#"
        type Size = `Size(i64, string);
        trait Sized { val size: fn(self) -> Size };
        val none: Size
    "#,
    "/test/m.gx" => r#"
        let none = `Size(0, "")
    "#
);

// A loaded source is `typecheck1`'d like a file: a module-level call
// with a labeled default gets its default materialized.
const DYNAMIC_MODULE_TC1: &str = r#"
{
    let source = """
        let f = |#k = 10, x| x + k;
        let g = f(2)
    """;
    sys::net::publish("/local/dtc1", source)?;
    let status = mod foo dynamic {
        sig { use core; val g: i64 };
        source sys::net::subscribe("/local/dtc1")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => foo::g
    }
}
"#;

run!(dynamic_module_typecheck1, DYNAMIC_MODULE_TC1, is(Value::I64(12)));

// A CORE trait declared by a dynamic module's signature: the value
// seam's hook site resolves to the declared method binding, which the
// loaded implementation feeds.
const DYNAMIC_CORE_IMPL: &str = r#"
{
    let source = """
        type Counter = Abstract<i64>;
        impl Display for Counter { let fmt = |c| "C<[c.0]>" };
        let make = |x| Counter(x)
    """;
    sys::net::publish("/local/dcore", source)?;
    let status = mod foo dynamic {
        sig { use core;
            type Counter;
            impl Display for Counter;
            val make: fn(x: i64) -> Counter
        };
        source sys::net::subscribe("/local/dcore")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => "[foo::make(3)]"
    }
}
"#;

run!(
    trait_dynamic_core_impl,
    DYNAMIC_CORE_IMPL,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "C<3>"); FuseExpect::None
);

// A parameterized DECLARED impl: consumers resolve to the declared
// method bindings, which must instantiate afresh per call like the
// implementation's own.
run!(
    trait_interface_declared_parameterized,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "i1,i2 btrue"),
    "/test.gx" => r#"
        mod m;
        let a = m::Show::show([1, 2]);
        let b = m::Show::show([true]);
        let result = "[a] [b]"
    "#,
    "/test/m.gxi" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64;
        impl Show for bool;
        impl<'a: Show> Show for Array<'a>;
    "#,
    "/test/m.gx" => r#"
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for bool { let show = |b| "b[b]" };
        impl<'a: Show> Show for Array<'a> {
            let show = |xs| str::join(#sep: ",", array::map(xs, Show::show))
        }
    "#
);

// A CORE trait declared by an interface for its own hidden abstract
// type: whether the type is Graphix-minted or Rust-backed is the
// implementation's to say, so the declaration is not refused.
run!(
    core_impl_interface_declared,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "C<3>"),
    "/test.gx" => r#"
        mod m;
        let result = "[m::make(3)]"
    "#,
    "/test/m.gxi" => r#"
        type Counter;
        impl Display for Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/m.gx" => r#"
        type Counter = Abstract<i64>;
        impl Display for Counter { let fmt = |c| "C<[c.0]>" };
        let make = |x| Counter(x)
    "#
    ; FuseExpect::Jit
);

// ...and the implementation IS refused when the type turns out to be
// Rust-backed.
run!(
    core_impl_interface_rust_backed_refused,
    |v: Result<&Value>| {
        matches!(&v, Err(e) if format!("{e:#}").contains("backed by Rust"))
    },
    "/test.gx" => r#"
        mod m;
        let result = 1
    "#,
    "/test/m.gxi" => r#"
        type Counter;
        impl Display for Counter;
    "#,
    "/test/m.gx" => r#"
        type Counter;
        impl Display for Counter { let fmt = |c| "never" }
    "#
    ; FuseExpect::None
);

// Two implementations of one declared impl in the same module.
run!(
    trait_interface_impl_twice,
    |v: Result<&Value>| matches!(&v, Err(e) if format!("{e:#}").contains("implemented twice")),
    "/test.gx" => r#"
        mod m;
        let result = m::Show::show(m::make(1))
    "#,
    "/test/m.gxi" => r#"
        trait Show { val show: fn(self) -> string };
        type Counter;
        impl Show for Counter;
        val make: fn(x: i64) -> Counter
    "#,
    "/test/m.gx" => r#"
        type Counter = Abstract<i64>;
        impl Show for Counter { let show = |c| "one" };
        impl Show for Counter { let show = |c| "two" };
        let make = |x| Counter(x)
    "#
    ; FuseExpect::None
);

// A constructor-trait call's filled result type is what select
// coverage, `cast` and the typed printer see.
const TRAIT_RESULT_IS_FILLED: &str = r#"
{
  use core::Collection::{self, *};
  let c = map([i64:1, i64:2, i64:5], |x| x * x);
  let n = select c { [] => i64:0, [h, rest..] => h + array::len(rest) };
  let t = cast<Array<i64>>(c)$;
  n + t[1]$
}
"#;

run!(trait_result_is_filled, TRAIT_RESULT_IS_FILLED, is(Value::I64(7)); FuseExpect::Jit);

// A generic core implementation (`impl<'a> Eq for Box<'a>`) is the one
// the value's operator consults.
run!(
    core_eq_generic_impl,
    r#"
{
  type Box<'a> = Abstract<'a>;
  impl<'a> Eq for Box<'a> { let eq = |a, b| true };
  Box(1) == Box(2)
}
"#,
    is(Value::Bool(true));
    FuseExpect::Jit
);

// A map ordered by a core `Ord` impl on its key type is searched by
// that order through a place reference too.
run!(
    core_ord_map_place,
    r#"
{
  type Rev = Abstract<i64>;
  impl Ord for Rev {
    let cmp = |a, b| select (a.0, b.0) {
      (x, y) if x > y => `Less,
      (x, y) if x < y => `Greater,
      _ => `Equal
    }
  };
  let m = {Rev(1) => 10, Rev(2) => 20, Rev(3) => 30};
  *(&m{Rev(1)})
}
"#,
    is(Value::I64(10));
    FuseExpect::Jit
);

// A type variable in an impl head must be declared on the impl.
run!(
    impl_undeclared_tvar,
    r#"
{
  trait Mark { val mark: fn(self) -> i64 };
  impl Mark for Array<'a> { let mark = |x| 1 };
  Mark::mark([1])
}
"#,
    |v: Result<&Value>| matches!(&v, Err(e) if format!("{e:#}").contains("undeclared type variable"));
    FuseExpect::None
);

// D100(a): a specialized `Eq` impl on a parametric abstract type is refused.
run!(
    core_eq_other_instantiation_is_structural,
    r#"
{
  type Box<'a> = Abstract<'a>;
  impl Eq for Box<i64> { let eq = |a, b| true };
  (Box(1) == Box(2), Box("a") == Box("b"))
}
"#,
    refused("with no specialization");
    FuseExpect::None
);

// A phantom parameter still selects a specialized `Display` implementation:
// the value carries the type it was constructed at, not just its payload's.
run!(
    core_eq_phantom_parameter,
    r#"
{
  type Marker<'a> = Abstract<i64>;
  impl Display for Marker<i64> { let fmt = |a| "I([a.0])" };
  impl Display for Marker<string> { let fmt = |a| "S([a.0])" };
  let a: Marker<string> = Marker(1);
  let c: Marker<i64> = Marker(2);
  ("[a]", "[c]")
}
"#,
    prints(r#"["S(1)", "I(2)"]"#);
    FuseExpect::Jit
);

// A specialized `Display` implementation applies to the whole instantiation,
// not to one that overlaps it; a repeated variable binds once; a bound is checked.
run!(
    core_eq_impl_must_apply,
    r#"
{
  type Marker<'a> = Abstract<i64>;
  type Pair<'a, 'b> = Abstract<('a, 'b)>;
  type Bounded<'a> = Abstract<i64>;
  trait Mark { val mark: fn(self) -> bool };
  impl Mark for i64 { let mark = |x| true };
  impl Display for Marker<i64> { let fmt = |a| "M" };
  impl<'a> Display for Pair<'a, 'a> { let fmt = |a| "P" };
  impl<'a: Mark> Display for Bounded<'a> { let fmt = |a| "B" };
  let u: Marker<[i64, string]> = Marker(1);
  let s: Bounded<string> = Bounded(1);
  let n: Bounded<i64> = Bounded(1);
  ("[u]", "[Pair((1, "a"))]", "[Pair((1, 2))]", "[s]", "[n]")
}
"#,
    prints(r#"["Marker(1)", "Pair((1, \"a\"))", "P", "Bounded(1)", "B"]"#);
    FuseExpect::Jit
);

// A nominal type test is on the instantiation: `Box<i64> as b` does
// not take a `Box<string>`.
run!(
    abstract_test_matches_parameters,
    r#"
{
  type Box<'a> = Abstract<'a>;
  let x: [Box<i64>, Box<string>] = Box("hi");
  select x {
    Box<i64> as b => `Number(b.0),
    Box<string> as b => `Text(b.0)
  }
}
"#,
    prints(r#"["Text", "hi"]"#);
    FuseExpect::Jit
);

// Under D100(a), mixed instantiations of a parametric abstract type with an
// `Eq` impl compare through that single impl at the union of parameters in
// both directions.
run!(
    core_eq_mixed_instantiations_are_structural,
    r#"
{
  type Box<'a> = Abstract<'a>;
  impl<'a> Eq for Box<'a> { let eq = |a, b| true };
  let a: [Box<i64>, Box<string>] = Box(1);
  let b: [Box<i64>, Box<string>] = Box("hi");
  let c: [Box<i64>, Box<string>] = Box(2);
  (a == b, b == a, a == c)
}
"#,
    prints("[true, true, true]");
    FuseExpect::Jit
);

// A nested dispatch of the same trait (a Display impl printing its
// payload, itself of the type) finds the registry and its own site.
run!(
    core_display_nested_same_tag,
    r#"
{
  type Box<'a> = Abstract<'a>;
  impl<'a> Display for Box<'a> { let fmt = |a| "<[a.0]>" };
  let x = Box(Box(Box(1)));
  let n = count(sys::time::timer(duration:0.001s, true));
  select n {
    3 => "[x]",
    _ => never()
  }
}
"#,
    prints(r#""<<<1>>>""#);
    FuseExpect::Jit
);

// A labeled parameter before `self` does not shift which argument a
// union dispatch reads as `self`.
run!(
    trait_union_labeled_before_self,
    r#"
{
  type A = Abstract<i64>;
  type B = Abstract<string>;
  trait Show { val show: fn(#pre: string, self, n: i64) -> string };
  impl Show for A { let show = |#pre: string, s: A, n: i64| "[pre] A [n]" };
  impl Show for B { let show = |#pre: string, s: B, n: i64| "[pre] B [n]" };
  let x: [A, B] = A(1);
  Show::show(#pre: "p", x, 3)
}
"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "p A 3");
    FuseExpect::Jit
);

// A covariant cross-parameter bound declared on the abstract type itself is
// union-closed and accepted on `Eq`: `Pair<string, [string, null]>` and mixed
// `Pair` instances both dispatch through the single impl.
run!(
    core_eq_bound_names_other_var,
    r#"
{
  type Pair<'a, 'b: ['a, null]> = Abstract<('a, 'b)>;
  impl<'a, 'b: ['a, null]> Eq for Pair<'a, 'b> { let eq = |x, y| true };
  let q1: Pair<string, [string, null]> = Pair(("a", "x"));
  let q2: Pair<string, [string, null]> = Pair(("b", "y"));
  q1 == q2
}
"#,
    is(Value::Bool(true));
    FuseExpect::Jit
);

/// A missing impl is named as one.
const TRAIT_MISSING_IMPL_NAMED: &str = r#"
{
    trait Show { val show: fn(self) -> string };
    Show::show(2)
}
"#;

run!(trait_missing_impl_named, TRAIT_MISSING_IMPL_NAMED, refused("type mismatch Show does not contain i64"); FuseExpect::None);

// A trait method named as a value is a function: an alias, a struct
// field, a callback and an impl bound to it all dispatch.
run!(
    trait_method_as_a_value,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "desc2 desc3 [\"desc4\"] desc5"),
    "/test.gx" => r##"
        trait Desc { val desc: fn(self) -> string };
        trait Show { val show: fn(self) -> string };
        type A = Abstract<i64>;
        impl Desc for A { let desc = |a| "desc[a.0]" };
        impl Show for A { let show = Desc::desc };
        let d = Desc::desc;
        let ops = {f: Desc::desc};
        let result = "[d(A(2))] [(ops.f)(A(3))] [array::map([A(4)], d)] [Show::show(A(5))]"
    "##
);

// A comparison runs its core-trait impl, which reads what the summary
// of the comparison cannot see: forked and serial evaluation agree and
// `plan_block` keeps the comparison in a separate run after the binding
// its impl captures.
run!(
    core_impl_reads_follow_the_plan,
    r#"{
    type Key = Abstract<i64>;
    let base = 3;
    let n = array::iter([0, 1, 2, 3]);
    let k = base * 10;
    let same = Key(n) == Key(n + 30);
    impl Eq for Key { let eq = |a, b| (a.0 + k) == b.0 };
    array::group(same, |i, _| i == 4)
}"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => a.len() == 4 && a.iter().all(|v| *v == Value::Bool(true)),
        _ => false,
    }
);

run!(
    core_impl_reads_break_parallel_block_run,
    r#"{
    type Key = Abstract<i64>;
    let base = 3;
    let k = base * 10;
    impl Eq for Key { let eq = |a, b| (a.0 + k) == b.0 };
    #[parallel] {
        let m = base + 1;
        Key(base) == Key(base + 30)
    }
}"#,
    refused("reads through a reference or a call the compiler cannot resolve");
    FuseExpect::None;
    build_only
);

// A trait as a method parameter's type is written as in any signature.
run!(method_parameter_of_trait_type, r#"{
    type K = Abstract<i64>;
    type J = Abstract<string>;
    impl Display for J { let fmt = |j| "J([j.0])" };
    trait Sh { val sh: fn(self, c: Display) -> string };
    impl Sh for K { let sh = |k, c| "[k.0]:[c]" };
    Sh::sh(K(1), J("a"))
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1:J(a)"); FuseExpect::Jit);

// A union of primitives as a self dispatches per primitive.
run!(primitive_union_self, r#"{
    trait Show { val show: fn(self) -> string };
    impl Show for i64 { let show = |a| "i[a]" };
    impl Show for string { let show = |b| "s[b]" };
    let one: [i64, string] = "q";
    Show::show(one)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "sq"); FuseExpect::Jit);

// A bare sibling method in a default body dispatches, whatever the order.
run!(default_calls_its_sibling_through_dispatch, r#"{
    trait Show {
        val show: fn(self) -> string;
        val before: fn(self) -> string = |s| "[twice(s)]+[show(s)]";
        val twice: fn(self) -> string = |s| "[show(s)]+[show(s)]";
        val after: fn(self) -> string = |s| "[twice(s)]+[show(s)]"
    };
    type B = Abstract<string>;
    impl Show for B {
        let show = |b| "B[b.0]";
        let twice = |b| "BB[b.0]"
    };
    "[Show::before(B("y"))] [Show::after(B("y"))]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "BBy+By BBy+By"); FuseExpect::Jit);

// A bare method name in an impl is the dispatcher whether the method it
// names is written above or below: `wrong_first` and `wrong_last` reach the
// other impl's `size`, `pin_first` a `D`'s `k` from a `C`'s method.
run!(
    impl_method_calls_its_sibling_through_dispatch,
    r#"{
    trait T { val size: fn(self) -> i64; val total: fn(self) -> i64 };
    impl T for Array<i64> { let size = |s| 100; let total = |s| 0 };
    impl T for Array<[i64, string]> {
        let size = |s| 1;
        let total = |s| { let a: Array<i64> = [1]; size(a) }
    };
    type W = Abstract<i64>;
    impl T for W {
        let total = |s| { let a: Array<i64> = [1]; size(a) };
        let size = |s| 1
    };
    trait Sh { val sh: fn(self) -> i64; val k: fn(self) -> i64 };
    type D = Abstract<i64>;
    impl Sh for D { let sh = |d: D| 0; let k = |d: D| d.0 };
    type C = Abstract<i64>;
    impl Sh for C { let k = |c: C| c.0 * 2; let sh = |c: C| k(D(c.0)) + 1 };
    let x: Array<[i64, string]> = [1, "a"];
    (T::total(x), T::total(W(1)), Sh::sh(C(2)))
}"#,
    prints("[i64:100, i64:100, i64:3]")
);

// A method of a generic impl calls a sibling on its elements, written
// above it (`Array`) or below it (`List`).
run!(
    generic_impl_method_calls_its_sibling_on_its_elements,
    r#"{
    trait Show { val show: fn(self) -> string; val debug: fn(self) -> string };
    impl Show for i64 { let show = |s| "[s]"; let debug = |s| "i64:[s]" };
    impl<'a: Show> Show for Array<'a> {
        let show = |s| str::join(#sep: ", ", array::map(s, |x| show(x)));
        let debug = |s| str::join(#sep: "; ", array::map(s, |x| show(x)))
    };
    impl<'a: Show> Show for List<'a> {
        let debug = |s| str::join(#sep: "; ", array::map(list::to_array(s), |x| show(x)));
        let show = |s| str::join(#sep: ", ", array::map(list::to_array(s), |x| show(x)))
    };
    "[Show::debug([1, 2])]|[Show::debug([<3, 4>])]"
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1; 2|3; 4")
);

// Methods that call each other, a sibling passed as a value, and a `let rec`
// method whose own name is itself while its sibling's is the trait's.
run!(impl_methods_call_each_other, r#"{
    trait P {
        val even: fn(self, n: i64) -> bool;
        val odd: fn(self, n: i64) -> bool;
        val count: fn(self, n: i64) -> i64;
        val all: fn(self, ns: Array<i64>) -> Array<bool>
    };
    type C = Abstract<i64>;
    impl P for C {
        let all = |c, ns| array::map(ns, |n| even(c, n));
        let even = |c, n| select n { 0 => true, _ => odd(c, n - 1) };
        let odd = |c, n| select n { 0 => false, _ => even(c, n - 1) };
        let rec count = |c, n| select n {
            0 => select even(c, 2) { true => 0, false => -1 },
            _ => count(c, n - 1) + 1
        }
    };
    (P::all(C(0), [0, 1, 2]), P::odd(C(0), 7), P::count(C(0), 3))
}"#, prints("[[true, false, true], true, i64:3]"); FuseExpect::None);

// A method the runtime calls is refused by its bare name too, written above
// the method that names it or below.
run!(
    impl_method_runtime_sibling_above_is_not_called_by_a_program,
    r#"{
    type Mod = Abstract<i64>;
    impl Eq for Mod { let hash = |a| a.0; let eq = |a, b| hash(a) == hash(b) };
    Mod(1) == Mod(1)
}"#,
    refused("hash is called by hashing, never by a program: move what a program")
);

run!(
    impl_method_runtime_sibling_below_is_not_called_by_a_program,
    r#"{
    type Mod = Abstract<i64>;
    impl Eq for Mod { let eq = |a, b| hash(a) == hash(b); let hash = |a| a.0 };
    Mod(1) == Mod(1)
}"#,
    refused("hash is called by hashing, never by a program: move what a program")
);

// A sibling call is a dispatch: a generic impl's method the trait requires
// #[sync] of calls a sibling only if the trait requires it of that one too,
// written above it or below.
run!(
    generic_impl_sync_method_needs_the_requirement_of_its_sibling,
    r#"{
    trait T { val size: fn(self) -> i64; #[sync] val twice: fn(self) -> i64 };
    impl<'a> T for Array<'a> {
        let size = |s| array::len(s);
        let twice = |s| size(s) * 2
    };
    T::twice([1, 2])
}"#,
    refused("method twice of trait T requires #[sync]");
    FuseExpect::None
);

run!(
    generic_impl_sync_method_calls_a_required_sync_sibling,
    r#"{
    trait T { #[sync] val size: fn(self) -> i64; #[sync] val twice: fn(self) -> i64 };
    impl<'a> T for Array<'a> {
        let size = |s| array::len(s);
        let twice = |s| size(s) * 2
    };
    T::twice([1, 2])
}"#,
    prints("i64:4")
);

// An implementation is the declared signature: a union of primitives is no
// target, an impl in a function body would register per call, and a method
// may not need a bound the trait does not declare.
#[tokio::test(flavor = "current_thread")]
async fn implementations_are_declared_ones() {
    use graphix_package_core::testing::refusal;
    for (src, why) in [
        (
            "{ trait Show { val show: fn(self) -> string }; impl Show for [i64, string] { let show = |p| \"u\" }; 0 }",
            "a union is never an implementation target",
        ),
        (
            "{ trait Show { val show: fn(self) -> string }; type T = Abstract<i64>; let f = |x: i64| -> string { impl Show for T { let show = |t| \"t\" }; \"[x]\" }; f(1) }",
            "is in a function body",
        ),
        // an interface's impl too: the body binds the signature per compile
        (
            "{ let f = |x: i64| mod foo dynamic { sig { use core; trait Show { val show: fn(self) -> string }; type Counter; impl Show for Counter }; source \"\" }; f(0) }",
            "is in a function body",
        ),
        (
            "{ type Counter = Abstract<i64>; trait Twice { val twice: fn(self, x: 'a) -> 'a }; impl Twice for Counter { let twice = |c, x| x + x }; Twice::twice(Counter(1), 2) }",
            "the body needs 'a within Number + Singleton, which the signature does not declare: write 'a: Number + Singleton",
        ),
        // the orphan rule: a non-abstract type is the trait's package's
        (
            "{ impl Display for i64 { let fmt = |x| \"boo\" }; \"[1]\" }",
            "only the trait's own package (/core) may implement it",
        ),
        (
            "{ type P = {x: i64}; impl Eq for P { let eq = |a, b| true }; 0 }",
            "only the trait's own package (/core) may implement it",
        ),
        // an abstract type's, the trait's or the type's package's
        (
            "{ impl sys::io::Close for sys::process::Proc { let close = |p| Ok(null) }; 0 }",
            "an abstract type's implementation must live in the type's package",
        ),
        (
            "{ trait T { val t: fn(self) -> i64 }; impl<'a> T for 'a { let t = |x| 1 }; 0 }",
            "a bare type variable is not an implementation target",
        ),
        (
            "{ trait T { val t: fn(self) -> i64 }; impl T for Any { let t = |x| 1 }; 0 }",
            "impl T for Any: not an implementation target",
        ),
    ] {
        let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
        assert!(e.contains(why), "{src}: {e}");
    }
}

// A trait call whose self argument is never produced dispatches nothing:
// it is bottom, its other arguments still live, and the program builds.
async fn trait_call_over_bottom_self(mode: Mode) -> Result<()> {
    let code = r#"{
        let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1);
        let never_sized = csize(never());
        let sized = csize(["a", "b"]);
        let mut seen = false;
        seen <- never_sized ~ true;
        (sized, seen)
    }"#;
    let (values, _) =
        super::dense_deltas::run_delta_fused(code, mode, FuseExpect::Jit).await?;
    let printed: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(printed, ["[i64:2, false]"]);
    Ok(())
}

modes!(trait_call_over_bottom_self);

// The self argument written later dispatches when it arrives.
run!(
    trait_call_over_late_self,
    r#"{
    let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, |acc, x| acc + 1);
    let mut x = never();
    let s = csize(x);
    x <- ["a", "b"];
    s
}"#,
    is(Value::I64(2))
);

// Trait methods do not support defaulted labels (`?#`): use a required label.
run!(
    trait_method_defaulted_label_refused,
    r#"{
    trait Show { val show: fn(?#n: i64, self) -> string };
    impl Show for i64 { let show = |#n = 1, i| "i[i * n]" };
    array::map([1, 2], Show::show)
}"#,
    refused("trait method show cannot have defaulted label ?#n: trait methods do not support defaulted labels (use a required label `#n`)");
    FuseExpect::None
);

// An eta-expansion's labels are the method's, whatever they spell.
run!(
    trait_method_value_label_named_like_its_parameters,
    r#"{
    trait Sh { val sh: fn(#eta1: i64, self) -> string };
    impl Sh for string { let sh = |#eta1: i64, s| "[s][eta1]" };
    let g = Sh::sh;
    g(#eta1: 5, "x")
}"#,
    prints(r#""x5""#)
);

// An eta-expansion calls the method itself, whatever a parameter is named:
// the call's path is the trait's own where a label of the signature would
// hide the name.
run!(
    trait_method_value_label_named_like_the_method,
    r#"{
    trait T { val m: fn(#m: i64, self) -> i64 };
    impl T for i64 { let m = |#m, s| s + m };
    use T::m;
    let g = m;
    g(#m: 1, 2)
}"#,
    is(Value::I64(3))
);

run!(
    trait_method_value_label_named_like_the_renamed_method,
    r#"{
    trait T { val m: fn(#k: i64, self) -> i64 };
    impl T for i64 { let m = |#k, s| s + k };
    use T::m as k;
    let g = k;
    g(#k: 1, 2)
}"#,
    is(Value::I64(3))
);

// The path the body calls by is the program's, the same in every process.
run!(
    trait_method_value_label_named_like_the_method_prints_its_trait,
    r#"{
    trait T { val m: fn(#m: i64, self) -> i64 };
    impl T for i64 { let m = |#m, s| s + m };
    use T::m;
    let g = m;
    "[g]"
}"#,
    prints(r#""'#self: T |#m: i64, self: '#self| -> i64 T::m(#m, self)""#);
    FuseExpect::None
);

// Where neither the trait's own path nor `self::m` reaches the method from
// the value's scope, a label named like the method is refused with the fix.
run!(
    trait_method_value_label_named_like_the_method_out_of_reach,
    r#"{
    trait T { val m: fn(#m: i64, self) -> i64 };
    impl T for i64 { let m = |#m, s| s + m };
    use T::m;
    {
        trait T { val m: fn(#m: i64, self) -> i64 };
        impl T for i64 { let m = |#m, s| s * m };
        let g = m;
        g(#m: 3, 2)
    }
}"#,
    refused(
        "m is also the label #m of its own signature, which the value's body would call instead (call the method in a lambda, or `use` it at the top of its module)"
    )
);

// A trait method as a value prints under the trait's names: its
// parameters, its variables, and the receiver as the trait.
run!(
    trait_method_value_prints_the_traits_names,
    r#"{
    trait T { val m: fn<'b: Number>(self, x: 'b) -> 'b };
    impl T for i64 { let m = |s, x| x };
    let g: string = T::m;
    g
}"#,
    refused(
        "type mismatch string does not contain fn(self: T, x: 'b: unbound within Number) -> 'b: unbound within Number"
    )
);

// An unbounded variable of the method that a definition around the value
// declares is the value's own, named apart.
run!(
    trait_method_value_variable_named_like_an_enclosing_one,
    r#"{
    trait T { val m: fn(self, x: 'a) -> 'a };
    impl T for i64 { let m = |s, x| x };
    let f = |y: 'a| { let g = T::m; "[y] [g(1, "s")]" };
    f(2)
}"#,
    prints(r#""2 s""#)
);

run!(
    trait_method_value_variable_named_apart_in_a_message,
    r#"{
    trait T { val m: fn(self, x: 'a) -> 'a };
    impl T for i64 { let m = |s, x| x };
    let f = |y: 'a| { let g: string = T::m; y };
    f(2)
}"#,
    refused(
        "type mismatch string does not contain fn(self: '#self: _, x: 'a1: _) -> 'a1: _"
    )
);

// A bounded one keeps its name: its bound declares it the value's own.
run!(
    trait_method_value_bounded_variable_named_like_an_enclosing_one,
    r#"{
    trait T { val m: fn<'b: Number>(self, x: 'b) -> 'b };
    impl T for i64 { let m = |s, x| x };
    let f = |y: 'b| { let g = T::m; "[g(1, 2)] [g(1, 2.5)] [y]" };
    f("s")
}"#,
    prints(r#""2 2.5 s""#)
);

// A parameter named like the method a `use` brought takes a name of its
// own.
run!(
    trait_method_value_parameter_named_like_the_method,
    r#"{
    trait T { val m: fn(self, m: i64) -> i64 };
    impl T for i64 { let m = |s, x| s + x };
    use T::m;
    let g = m;
    g(1, 2)
}"#,
    is(Value::I64(3))
);

// A refusal's frames quote the program's text, never the expansion's.
#[tokio::test(flavor = "current_thread")]
async fn trait_method_value_frames_quote_the_program() {
    use graphix_package_core::testing::refusal;
    for (src, why) in [
        (
            "{ trait T { val m: fn(self, x: i64) -> i64 }; \
             impl T for i64 { let m = |s, x| s + x }; array::map([1, 2], T::m) }",
            "a function of 2 arguments where one of 1 is wanted",
        ),
        (
            "{ trait T { val m: fn<'b: Number>(self, x: 'b) -> 'b }; \
             impl T for i64 { let m = |s, x| x }; let g: string = T::m; g }",
            "string does not contain fn(self: T, x: 'b: unbound within Number)",
        ),
    ] {
        let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
        assert!(e.contains(why), "{src}: {e}");
        assert!(!e.contains("|self"), "{src}: {e}");
    }
}

// A trait method named as a value is its eta-expansion: an ordinary
// function, passed to a collection, forwarded through a parameter,
// stored, and polymorphic.
run!(
    trait_method_value_flows,
    r#"{
    trait Show { val show: fn(self) -> string };
    type A = Abstract<i64>;
    type B = Abstract<string>;
    impl Show for A { let show = |a| "A[a.0]" };
    impl Show for B { let show = |b| "B[b.0]" };
    impl Show for i64 { let show = |i| "i[i]" };
    let ys: Array<[A, B]> = [A(1), B("x")];
    let app = |f: fn(x: i64) -> string, xs: Array<i64>| array::map(xs, |x| f(x));
    let held = { f: Show::show };
    let g = Show::show;
    [
        array::map([1, 2], Display::fmt),
        array::map(ys, Show::show),
        app(Display::fmt, [1, 2]),
        [(held.f)(A(3)), g(4), g(B("y"))]
    ]
}"#,
    prints(r#"[["1", "2"], ["A1", "Bx"], ["1", "2"], ["A3", "i4", "By"]]"#)
);

#[tokio::test(flavor = "current_thread")]
async fn trait_method_variadic_value_refused() {
    use graphix_package_core::testing::refusal;
    let src = "{ trait V { val v: fn(self, @args: i64) -> i64 }; impl V for i64 { let v = |a: i64, @args: i64| -> i64 'core_max }; let f = V::v; f(1) }";
    let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
    assert!(e.contains("can be called, not used as a value"), "{e}");
}

// A bound a definition's body gives its variable resolves once, at the
// check: an instance built at run time, outside the block that declared
// the trait, checks it there.
run!(
    trait_bound_resolved_at_the_check,
    r#"{
    trait Desc { val desc: fn(self) -> string };
    type A = Abstract<i64>;
    impl Desc for A { let desc = |a| "desc[a.0]" };
    let g = |x| Desc::desc(x);
    array::map([A(4), A(5)], g)
}"#,
    prints(r#"["desc4", "desc5"]"#)
);

// A generic impl whose bound leads back to a recursive typedef: the trait
// question met again inside the bound is the one in progress.
run!(
    trait_over_recursive_typedef,
    r#"{
    trait Show { val show: fn(self) -> string };
    impl Show for i64 { let show = |x| "i" };
    impl Show for string { let show = |x| x };
    impl<'a: Show> Show for Array<'a> { let show = |a| "arr" };
    type Json = [i64, string, Array<Json>];
    let j: Json = [1, "a"];
    Show::show(j)
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "arr")
);

run!(
    trait_over_self_array,
    r#"{
    trait Show { val show: fn(self) -> string };
    impl<'a: Show> Show for Array<'a> { let show = |a| "arr" };
    type L = Array<L>;
    let l: L = [];
    Show::show(l)
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "arr")
);

run!(trait_over_recursive_typedef_missing_impl, r#"{
    trait Show { val show: fn(self) -> string };
    impl Show for i64 { let show = |x| "i" };
    impl<'a: Show> Show for Array<'a> { let show = |a| "arr" };
    type Json = [i64, bool, Array<Json>];
    let j: Json = 1;
    Show::show(j)
}"#, refused("type mismatch Show does not contain Json"); FuseExpect::None);

// A trait method bounded by Any implies no Ordered for its implementation.
run!(trait_any_bound_does_not_imply_ordered, r#"{
    trait Cmp { val lt: fn<'a: Any>(self, x: 'a, y: 'a) -> bool };
    type W = Abstract<i64>;
    impl Cmp for W { let lt = 'a: Ordered |s: W, x: 'a, y: 'a| -> bool x < y };
    let a = 1;
    Cmp::lt(W(1), &a, &a)
}"#, refused("the implementation requires 'a: Ordered, which the signature does not declare"); FuseExpect::None);

// A select over an open constructor application: a wildcard, a capture,
// a null test beside it and a tuple pattern around it each match what
// the constructor's bound admits.
run!(
    select_over_ctor_application,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a))
        if a[..] == [Value::I64(1), Value::I64(3), Value::I64(0), Value::I64(2)]),
    "/test.gx" => r#"
        let anyarm = 'c: Collection |xs: 'c<i64>| select xs { _ => 1 };
        let len = |xs: Collection| select xs { v => Collection::len(v) };
        let opt = 'c: Collection |xs: ['c<i64>, null]| select xs { null as _ => 0, _ => 2 };
        let tup = 'c: Collection |p: ('c<i64>, bool)| select p {
            (x, true) => Collection::len(x),
            (_, false) => 0
        };
        let result = (anyarm([1]), len([1, 2, 3]), opt(null), tup(([1, 2], true)))
    "#
);

// A second wildcard over an application is dead.
run!(
    select_over_ctor_application_dead_wildcard,
    refused("pattern _ will never match: nothing reaches it (2:53; the value is 'c<i64>)"),
    "/test.gx" => r#"
        let f = 'c: Collection |xs: 'c<i64>| select xs { _ => 1, _ => 2 };
        let result = f([1])
    "#
    ; FuseExpect::None
);

// No head of sealed CoreCollection is null.
run!(
    select_over_ctor_application_null_arm_dead,
    refused("pattern null will never match"),
    "/test.gx" => r#"
        let f = 'c: CoreCollection |xs: 'c<i64>| select xs { null as _ => 0, _ => 2 };
        let result = f([1])
    "#
    ; FuseExpect::None
);

// An open constructor applied to a union holds a filled type only as the
// constructor's variance allows: a Cell<i64> is no 'c<[i64, string]>,
// whose writer could put a string in it.
run!(
    an_open_constructor_respects_the_filled_variance,
    refused("Cell<[i64, string]> does not contain Cell<i64>"),
    "/test.gx" => r#"
        type Cell<'a> = Abstract<&mut 'a>;
        type Other<'a> = Abstract<Array<'a>>;
        trait Store { val put: fn(self<'a>, v: 'a) -> i64 };
        impl Store for Cell<'_> { let put = |c, v| { let r = c.0; *r <- v; 0 } };
        impl Store for Other<'_> { let put = |c, v| 1 };
        let widen = 'c: Store |c: 'c<[i64, string]>| -> i64 Store::put(c, "oops");
        let mut x: i64 = 1;
        let c: Cell<i64> = Cell(&mut x);
        let result = widen(c)
    "#
; FuseExpect::None);

// A trait as a variadic's type is a bounded quantifier, as it is for a
// positional parameter: one type across the arguments.
run!(variadic_trait_param, r#"{
    let f = |a: i64, @args: Eq| -> Any 'core_all;
    f(1, 1, 1)
}"#, is(Value::I64(1)); FuseExpect::None);

run!(variadic_trait_param_takes_a_union, r#"{
    let all_same = |a: i64, @args: Eq| -> Any 'core_all;
    let greatest = |a: i64, @args: Ord| -> Any 'core_max;
    any(all_same(1, 1, "s"), greatest(1, 1, "s"))
}"#, is(Value::from("s")); FuseExpect::None);

// A method's variable named like the impl target's is a variable of its
// own: the two `'a`s are unrelated, in a file and across an interface.
run!(
    method_tvar_named_like_target_tvar,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "s"),
    "/test.gx" => r#"
        trait Conv { val conv: fn(self, x: 'a) -> 'a };
        type Box<'a> = Abstract<'a>;
        impl<'a> Conv for Box<'a> { let conv = |b, x| x };
        let result = Conv::conv(Box(1), "s")
    "#
    ; FuseExpect::Jit
);

run!(
    method_tvar_named_like_target_tvar_interface,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "s"),
    "/test.gx" => r#"
mod m;
let result = m::Conv::conv(m::Box(1), "s")
"#,
    "/test/m.gxi" => r#"
trait Conv { val conv: fn(self, x: 'a) -> 'a };
type Box<'a> = Abstract<'a>;
impl<'a> Conv for Box<'a>;
"#,
    "/test/m.gx" => r#"
impl<'a> Conv for Box<'a> { let conv = |b, x| x };
"#
    ; FuseExpect::Jit
);

// The renamed method variable keeps its bound.
run!(
    method_tvar_renamed_keeps_its_bound,
    refused("does not contain string"),
    "/test.gx" => r#"
        trait Conv { val conv: fn<'a: Number>(self, x: 'a) -> 'a };
        type Box<'a> = Abstract<'a>;
        impl<'a> Conv for Box<'a> { let conv = |b, x| x };
        let result = Conv::conv(Box(1), "s")
    "#
    ; FuseExpect::None
);

// Parentheses around a method's lambda do not hide it from the
// signature's annotations.
run!(impl_method_in_parens_is_annotated, r#"{
    type Box = Abstract<(i64, i64)>;
    impl Eq for Box { let eq = (|a, b| a.0.1 == b.0.1) };
    (Box((1, 2)) == Box((3, 2)), Box((1, 2)) == Box((1, 3)))
}"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::Bool(true), Value::Bool(false)]); FuseExpect::Jit);

// A dispatch whose self nothing produced into (an empty literal's
// element) settles that self to ⊥: the call is a standing bottom, not a
// refusal at the build.
run!(dispatch_on_a_never_produced_self_is_bottom, r#"{
    trait Show { val show: fn(self) -> string };
    impl Show for i64 { let show = |x| "int [x]" };
    let a = [];
    any(Show::show(a[0]$), "none")
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "none"); FuseExpect::Jit);

// A core-trait impl runs only on values that exist: a kernel compares,
// orders, renders and keys an abstract value built over a late input
// only once the input has produced.
const HOOKS_ON_LATE_INPUT: &str = r#"{
    let note = |s: string| -> string 'test_note;
    type K = Abstract<i64>;
    impl Eq for K { let eq = |a, b| { note("eq [a.0] [b.0]"); a.0 == b.0 } };
    impl Ord for K {
        let cmp = |a, b| {
            note("cmp [a.0] [b.0]");
            select (a.0, b.0) {
                (x, y) if x < y => `Less,
                (x, y) if x > y => `Greater,
                _ => `Equal
            }
        }
    };
    impl Display for K { let fmt = |k| { note("fmt [k.0]"); "K[k.0]" } };
    let clock = array::iter([1, 2]);
    (
        #[native] (K(clock) == K(1)),
        #[native] (K(clock) < K(2)),
        #[native] "[K(clock)]",
        #[native] map::len({K(clock) => 1, K(5) => 2})
    )
}"#;

async fn hooks_on_late_input(mode: Mode) -> Result<()> {
    let notes = super::test_builtins::Notes::default();
    let setup = |ctx: &mut TestState| notes.install(ctx);
    let (values, _) = super::dense_deltas::run_delta_fused_with(
        HOOKS_ON_LATE_INPUT,
        mode,
        setup,
        FuseExpect::Jit,
    )
    .await?;
    let values: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(
        values,
        [r#"[true, true, "K1", i64:2]"#, r#"[false, false, "K2", i64:2]"#],
        "{mode:?}"
    );
    let mut lines = notes.take();
    lines.sort_unstable();
    let out = lines.join("\n");
    assert_eq!(
        lines,
        [
            "cmp 1 2", "cmp 2 2", "cmp 5 1", "cmp 5 1", "cmp 5 2", "cmp 5 2", "eq 1 1",
            "eq 2 1", "fmt 1", "fmt 2"
        ],
        "{mode:?}: {out}"
    );
    Ok(())
}

modes!(hooks_on_late_input);

// A core trait a dynamic module implements follows its reloads: a
// hook site built before a reload is rebuilt after it.
run!(
    core_trait_dynamic_impl_reload,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "two1"),
    "/test.gx" => r#"
        let one = """
            type Counter = Abstract<i64>;
            impl Display for Counter { let fmt = |c| "one[c.0]" };
            let make = |x| Counter(x)
        """;
        let two = """
            type Counter = Abstract<i64>;
            impl Display for Counter { let fmt = |c| "two[c.0]" };
            let make = |x| Counter(x)
        """;
        let mut source = one;
        sys::net::publish("/local/dimpl_core_reload", source)?;
        let status = mod foo dynamic {
            sig { use core;
                type Counter;
                impl Display for Counter;
                val make: fn(x: i64) -> Counter
            };
            source sys::net::subscribe("/local/dimpl_core_reload")?
        };
        let shown = select status {
            error as e => never(dbg(e)),
            null as _ => "[foo::make(1)]"
        };
        source <- select shown { "one1" => two, _ => never() };
        let result = select shown { "two1" => shown, _ => never() }
    "#; FuseExpect::Jit
);

// A call into a dynamic module compiled at run time (a collection slot)
// dispatches dynamically, so it follows a reload as a top-level call does.
run!(
    dynamic_module_slot_calls_follow_reloads,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:200, i64:201, i64:202]"),
    "/test.gx" => r#"
        let one = "let f = |x: i64| x + 100";
        let two = "let f = |x: i64| x + 200";
        let mut source = one;
        let status = mod foo dynamic {
            sig { use core; val f: fn(x: i64) -> i64 };
            source source
        };
        let mut n = 1;
        let xs = select status {
            error as e => never(dbg(e)),
            null as _ => array::map(array::init(n, |i| i), |i| foo::f(i))
        };
        n <- select xs { [100] => 3, _ => never() };
        source <- select xs { [100, 101, 102] => two, _ => never() };
        let result = select xs { [200, ..] => xs, _ => never() }
    "#; FuseExpect::Jit
);

// Every name a trait method's signature writes must name a type.
run!(trait_signature_undefined_type_refused, r#"{
  trait Q { val q: fn(self) -> Nope };
  0
}"#, refused("undefined type Nope"); FuseExpect::None);

// An impl head's variables are its declared ones: a method may not
// narrow them.
run!(impl_method_does_not_narrow_the_head, r#"{
  type Box<'a> = Abstract<'a>;
  impl<'a> Display for Box<'a> { let fmt = |b: Box<i64>| "n=[b.0 + 1]" };
  "[Box(41)]"
}"#, refused("type mismatch i64 does not contain 'a"); FuseExpect::None);

// A core-trait hook site a dynamic load retires is deleted by whichever
// dispatch finds it stale: its references are registered, and released,
// under no walk's boundary.
run!(
    retired_hook_site_deleted_from_another_statement,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "T3 T0"),
    "/test.gx" => r#"
        type T = Abstract<i64>;
        let un = |t: T| -> i64 t.0;
        impl Display for T { let fmt = |t| "T[un(t)]" };
        let mut step = 0;
        step <- select step { k if k < 3 => (k ~ step) + 1, _ => never() };
        let a = "[T(0)]";
        let src = select step { 1 => "let x = 1", _ => never() };
        let st = mod foo dynamic { sig { use core; val x: i64 }; source src };
        let result = select step { 3 => "[T(step)] [a]", _ => never() }
    "#; FuseExpect::Jit);

// A union-self trait call lowered to a select keeps the call's spec, so
// #[native] on the call is checked where it is written.
run!(
    native_on_a_union_dispatch,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "sq"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |a| "i[a]" };
        impl Show for string { let show = |b| "s[b]" };
        let one: [i64, string] = "q";
        let result = #[native] Show::show(one)
    "#);

// A dispatch is a call: a receiver that fires at each call is its
// method's argument, and the call answers once, when the method does. A
// method that answers a cycle later gives each read its own bytes, never
// the read before's again.
run!(
    union_dispatch_answers_once_a_call,
    prints("[\"ab\", \"cd\", \"ef\"]"),
    "/test.gx" => r#"
        use sys::io::Read;
        type Slow = Abstract<sys::io::Cursor>;
        impl Read for Slow { let read = |s, n| Read::read(s.0, n) };
        let two: [sys::io::Cursor, Slow] = Slow(sys::io::cursor("abcdefgh"));
        let mut n = 0;
        let y = select Read::read(n ~ two, n ~ u64:2)$ { `Eof => "<eof>", b => buffer::to_string(b)$ };
        let mut got: Array<string> = [];
        got <- y ~ array::push(got, y);
        n <- y ~ n + 1;
        let result = select array::len(got) { 3 => got, _ => never() }
    "#; FuseExpect::Jit);

// A method that does not derive its answer from its receiver fires
// nothing when the receiver does, over a union as over one type: each
// fires once, as its program starts. The union's answer follows the
// receiver's member quietly.
run!(
    union_dispatch_fires_as_a_call_does,
    prints("[i64:1, i64:1, \"text\", \"int\"]"),
    "/test.gx" => r#"
        trait Named { val name: fn(self) -> string };
        impl Named for i64 { let name = |s| "int" };
        impl Named for string { let name = |s| "text" };
        let mut x: [i64, string] = 1;
        let mut i: i64 = 1;
        let mut step = 0;
        let of_union = #[native] Named::name(x);
        let of_one = Named::name(i);
        let mut union_fires = 0;
        union_fires <- of_union ~ union_fires + 1;
        let mut one_fires = 0;
        one_fires <- of_one ~ one_fires + 1;
        x <- select step { 1 => step ~ 2, 2 => step ~ "s", _ => never() };
        i <- select step { 1 => step ~ 2, 2 => step ~ 3, _ => never() };
        step <- select step { k if k < 5 => k + 1, _ => never() };
        let result = select step {
            5 => step ~ (union_fires, one_fires, of_union, of_one),
            _ => never()
        }
    "#; FuseExpect::Jit);

// A method that derives its answer from its receiver fires once for each
// fire of the receiver, a value written again included.
run!(
    union_dispatch_fires_once_a_receiver_fire,
    prints("[\"i1\", \"i2\", \"sq\", \"sq\"]"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |a| "i[a]" };
        impl Show for string { let show = |b| "s[b]" };
        let mut x: [i64, string] = 1;
        let mut step = 0;
        let shown = #[native] Show::show(x);
        let mut seen: Array<string> = [];
        seen <- shown ~ array::push(seen, shown);
        x <- select step { 1 => step ~ 2, 2 => step ~ "q", 3 => step ~ "q", _ => never() };
        step <- select step { k if k < 6 => k + 1, _ => never() };
        let result = select step { 6 => step ~ seen, _ => never() }
    "#; FuseExpect::Jit);

// A value minted where the check left a parameter undecided carries its
// type frozen (the cell settles to its bound's witness, else ⊥), so the
// type's core trait impls apply to it: Eq, Ord as a map key, Display.
run!(
    undecided_parameter_value_takes_its_impls,
    prints("[true, \"Bx\", i64:1]"),
    "/test.gx" => r#"
        type Bx<'a> = Abstract<(i64, Array<'a>)>;
        impl<'a> Ord for Bx<'a> { let cmp = |a, b| `Equal };
        impl<'a> Eq for Bx<'a> { let eq = |a, b| true };
        impl<'a> Display for Bx<'a> { let fmt = |b| "Bx" };
        let e = Bx((1, []));
        let f = Bx((2, []));
        let m = map::insert(map::insert({}, e, 1), f, 2);
        let result = [cast<Any>(e == f)$, cast<Any>("[e]")$, cast<Any>(map::len(m))$]
    "#
);

run!(
    eq_only_abstract_does_not_supply_order,
    r#"{
    type B = Abstract<[i64, f64]>;
    impl Eq for B { let eq = |a, b| true };
    array::sort([B(2), B(1.5), B(1)])
}"#,
    prints(
        "[abstract:JVoMMX6SS05huC1vE8mkfQi6lPpwWa2zpwFCAAYAAAAAAAAAAQ==, abstract:JVoMMX6SS05huC1vE8mkfQi6lPpwWa2zpwFCAAk/+AAAAAAAAA==, abstract:JVoMMX6SS05huC1vE8mkfQi6lPpwWa2zpwFCAAYAAAAAAAAAAg==]"
    ); FuseExpect::None
);

run!(
    ord_only_abstract_does_not_supply_equality,
    r#"{
    type B = Abstract<[fn(x: i64) -> i64, fn(x: string) -> i64]>;
    impl Ord for B { let cmp = |a, b| `Equal };
    let a: [fn(x: i64) -> i64, fn(x: string) -> i64] = |x: i64| x;
    B(a) == B(a)
}"#,
    refused("B has no Eq implementation")
);

run!(
    eq_only_abstract_supplies_equality,
    r#"{
    type B = Abstract<[i64, f64]>;
    impl Eq for B { let eq = |a, b| true };
    B(2) == B(1.5)
}"#,
    is(Value::Bool(true))
);

run!(
    ord_only_abstract_supplies_order,
    r#"{
    type B = Abstract<[Array<i64>, (i64, i64)]>;
    impl Ord for B { let cmp = |a, b| `Equal };
    B([1, 2]) <= B((1, 2))
}"#,
    is(Value::Bool(true))
);

run!(
    core_inconsistent_eq_pair_is_unequal,
    r#"{
    type T = Abstract<i64>;
    impl Eq for T {
        let eq = |a, b| select a.0 == b.0 { true => true, false => never() }
    };
    (T(1) == T(2), T(1) != T(2), T(1) == T(1))
}"#,
    prints("[false, true, true]")
);

run!(
    sibling_block_cannot_see_abstract_representation,
    r#"{
    let v = { type T = Abstract<i64>; T(5) };
    { let k = 1; v.0 + k }
}"#,
    refused("the definition of T is not visible here, so its payload cannot be read")
);

run!(
    sibling_lambda_cannot_see_abstract_representation,
    r#"{
    let v = { type T = Abstract<i64>; T(5) };
    let f = |k: i64| v.0 + k;
    f(1)
}"#,
    refused("the definition of T is not visible here, so its payload cannot be read")
);

run!(
    abstract_representation_visible_in_each_instance,
    r#"{
    let f = |x: i64| {
        type T = Abstract<i64>;
        let t = T(x);
        (t.0, { let y = 1; t.0 + y })
    };
    [f(1), f(2)]
}"#,
    prints("[[i64:1, i64:2], [i64:2, i64:3]]")
);

#[test]
fn inconsistent_eq_warning_matches_answer() -> Result<()> {
    let output = std::process::Command::new(std::env::current_exe()?)
        .args([
            "--exact",
            "lang::traits::core_inconsistent_eq_pair_is_unequal::interp",
            "--include-ignored",
            "--nocapture",
        ])
        .env("RUST_LOG", "warn")
        .output()?;
    assert!(output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("answering false"), "{stderr}");
    assert!(!stderr.contains("answering Equal"), "{stderr}");
    Ok(())
}

// A select tells two instantiations of one abstract type apart, while
// ==, the orderings and map keys compare tag and payload.
run!(
    abstract_instantiations_are_distinct,
    r#"{
    type Box<'a> = Abstract<'a>;
    let p: Box<[i64, null]> = Box(1);
    let q: Box<i64> = Box(1);
    let xs: Array<[Box<i64>, Box<[i64, null]>]> = [p, q];
    let kinds = array::map(xs, |x| select x {
        Box<i64> as _ => "i64",
        Box<[i64, null]> as _ => "opt"
    });
    let m = {p => "p", q => "q"};
    (kinds, xs[0]$ == xs[1]$, map::len(m), m{p}$, m{q}$)
}"#,
    prints("[[\"opt\", \"i64\"], true, i64:1, \"q\", \"q\"]")
);

// Parameters compare as types, not as written: an alias, a cast's
// target as written and a read's are the parameter they name.
run!(
    abstract_parameter_aliases_compare_equally,
    r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    type I = i64;
    type N = [I, null];
    let s: Box<I> = cast<Box<I>>(1)$;
    let t: Box<i64> = Box(1);
    let u: Box<N> = json::read("{\"Box\": 1}")$;
    let v: Box<[i64, null]> = Box(1);
    let m = {u => "read", v => "constructed"};
    (s == t, s <= t, s >= t, u == v, map::len(m), m{u}$)
}"#,
    prints("[true, true, true, true, i64:1, \"constructed\"]")
);

// A parameter applying a recursive typedef to arguments is tested by its
// regular tree in select, while == and map keys compare tag and payload.
run!(
    abstract_applied_recursive_parameters_compare,
    r#"{
    type B<'x> = Abstract<i64>;
    type R<'a> = [`Nil, `Cons('a, R<'a>)];
    let a: B<R<u64>> = B(1);
    let b: B<R<u64>> = B(1);
    let c: B<R<i64>> = B(1);
    let xs: Array<[B<R<u64>>, B<R<i64>>]> = [a, c];
    let kinds = array::map(xs, |x| select x {
        B<R<u64>> as _ => "u64",
        B<R<i64>> as _ => "i64"
    });
    let m = {a => "a", b => "b"};
    let n: Map<[B<R<u64>>, B<R<i64>>], string> = {a => "a", c => "c"};
    (kinds, a == b, map::len(m), map::len(n))
}"#,
    prints("[[\"u64\", \"i64\"], true, i64:1, i64:1]")
);

// A recursive alias compares as the regular tree it names, however many
// times a form unfolds it.
run!(
    abstract_recursive_parameter_aliases_compare_equally,
    r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    type R = [i64, Array<R>];
    type S = [i64, Array<R>];
    let a: Box<R> = cast<Box<R>>(1)$;
    let b: Box<S> = Box(1);
    let m = {a => "a", b => "b"};
    (a == b, a <= b, a >= b, map::len(m))
}"#,
    prints("[true, true, true, i64:1]")
);

run!(
    abstract_bottom_param_equals_decided_and_dedups,
    r#"{
    type P<'a> = Abstract<[`None, `Some('a)]>;
    let none: P<i64> = P(`None);
    let undecided: P<_> = P(`None);
    let xs: Array<P<i64>> = [undecided, none];
    let c = 0;
    let x = select c { 0 => P(`None), _ => P(`Some(c)) };
    let m: Map<P<i64>, string> = {none => "found"};
    let mk: Map<string, P<i64>> = {"k" => none};
    (
        xs[0]$ == xs[1]$,
        x == none,
        undecided <= none,
        undecided >= none,
        array::len(array::dedup(xs)),
        m{undecided}$,
        {"k" => P(`None)} == mk
    )
}"#,
    prints("[true, true, true, true, i64:1, \"found\", true]")
);

run!(
    abstract_param_equivalent_union_spellings_compare_equally,
    r#"{
    type Box<'a> = Abstract<'a>;
    type P = {a: f64, b: bool};
    type Q = {a: bool, b: bool};
    let p: P = {a: 1.0, b: true};
    let named: Box<[P, Q]> = Box(p);
    let written: Box<[{a: f64, b: bool}, {a: bool, b: bool}]> = Box(p);
    let m1 = {written => "found"};

    type Opt<'a> = ['a, null];
    let v: Opt<i64> = 1;
    let w: Opt<Opt<i64>> = v;
    let three: Box<Opt<Opt<Opt<i64>>>> = Box(w);
    let direct: Box<[i64, null]> = Box(1);
    let m2 = {direct => "found"};

    type Tag<'a> = Abstract<i64>;
    type Sum = [(i64, Array<i64>), (i64, null)];
    let prod: Tag<(i64, [Array<i64>, null])> = Tag(1);
    let sum_a: Tag<Sum> = prod;
    let sum_b: Tag<Sum> = Tag(1);
    let dyn: Any = prod;
    let is_sum = select dyn { Tag<Sum> as _ => true, _ => false };

    (
        named == written,
        m1{named}$,
        three == direct,
        m2{three}$,
        sum_a == sum_b,
        {sum_a => "found"}{sum_b}$,
        is_sum
    )
}"#,
    prints("[true, \"found\", true, \"found\", true, \"found\", true]")
);

// `Eq::hash` is the part of a value `eq` reads: the runtime hashes it, so
// a dedup merges what `eq` calls equal, keeping the first.
run!(
    eq_hash_merges_what_eq_calls_equal,
    r#"{
    type Name = Abstract<{n: string, id: i64}>;
    impl Eq for Name { let eq = |a, b| a.0.n == b.0.n; let hash = |a| a.0.n };
    let a = Name({n: "a", id: 1});
    let b = Name({n: "a", id: 2});
    let c = Name({n: "c", id: 3});
    array::map(array::dedup([a, b, c, b]), |x| x.0.id)
}"#,
    prints("[i64:1, i64:3]")
);

run!(
    eq_hash_is_not_called_by_a_program,
    r#"{
    type Mod = Abstract<i64>;
    impl Eq for Mod { let eq = |a, b| a.0 == b.0; let hash = |a| a.0 };
    Eq::hash(Mod(1))
}"#,
    refused("Eq::hash is called by hashing, never by a program")
);

// An interface's `impl Eq for T;` is fulfilled by an implementation that
// leaves `hash` out, as one that writes it.
run!(
    eq_hash_left_out_fulfils_a_declared_impl,
    |v: Result<&Value>| matches!(v, Ok(Value::Bool(true))),
    "/test.gx" => r#"
mod m;
let result = m::same(m::mk(1), m::mk(3))
"#,
    "/test/m.gxi" => r#"
type T;
impl Eq for T;
val mk: fn(x: i64) -> T;
val same: fn(a: T, b: T) -> bool
"#,
    "/test/m.gx" => r#"
type T = Abstract<i64>;
impl Eq for T { let eq = |a, b| a.0 % 2 == b.0 % 2 };
let mk = |x: i64| T(x);
let same = |a: T, b: T| a == b
"#
);

run!(
    required_trait_callback_effects_stay_parametric,
    r#"{
    trait Apply {
        #[sync] val apply: fn(self, f: fn(x: i64) -> i64) -> i64;
        #[pure] val pure_apply: fn(self, f: fn(x: i64) -> i64) -> i64
    };
    impl Apply for i64 {
        let apply = |s, f| f(s);
        let pure_apply = |s, f| f(s)
    };
    (Apply::apply(1, |x| x + 1), Apply::pure_apply(2, |x| x + 1))
}"#,
    prints("[i64:2, i64:3]")
);

run!(
    uncalled_trait_impl_must_be_pure,
    r#"{
    trait Score { #[pure] val score: fn(self) -> i64 };
    impl Score for i64 { let score = |x| count(x) + x };
    0
}"#,
    refused("#[pure]: this function is not a pure function"); FuseExpect::None
);

run!(
    uncalled_trait_impl_must_be_sync,
    r#"{
    trait Score { #[sync] val score: fn(self) -> i64 };
    impl Score for i64 {
        let score = |x| sys::time::after_idle(duration:1.ms, x)
    };
    0
}"#,
    refused("#[sync]: this function is async"); FuseExpect::None
);

run!(
    uncalled_dynamic_trait_impl_must_be_pure,
    r#"{
    let status = mod foo dynamic {
        sig { use core;
            trait Score { #[pure] val score: fn(self) -> i64 };
            impl Score for i64
        };
        source "impl Score for i64 { let score = |x| count(x) + x }"
    };
    status
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Error(e))
    if e.to_string().contains("#[pure]: this function is not a pure function")); FuseExpect::None
);

run!(required_trait_checks_actual_callback_effects, r#"{
    trait Apply { #[sync] val apply: fn(self, f: fn(x: i64) -> i64) -> i64 };
    impl Apply for i64 { let apply = |s, f| f(s) };
    Apply::apply(1, |x| sys::time::after_idle(duration:1.ms, x))
}"#, refused("#[sync]: this function is async"); FuseExpect::None; build_only);

// A trait bound on a union reaches its open member: every member of a
// union implements the trait, `x`'s cell included.
run!(trait_bound_reaches_an_open_union_member, r#"{
    trait Sz { val sz: fn(self) -> i64 };
    impl Sz for i64 { let sz = |x| x };
    let g = 'c: Sz |x: 'c| -> i64 Sz::sz(x);
    let h = |b: bool, x| -> i64 g(select b { true => 1, false => x });
    h(true, "s")
}"#, refused("type mismatch Sz does not contain string"); FuseExpect::None);

run!(
    trait_bound_on_an_open_union_member_admits_an_impl,
    r#"{
    trait Sz { val sz: fn(self) -> i64 };
    impl Sz for i64 { let sz = |x| x };
    let g = 'c: Sz |x: 'c| -> i64 Sz::sz(x);
    let h = |b: bool, x| -> i64 g(select b { true => 1, false => x });
    h(false, 2)
}"#,
    is(Value::I64(2))
);

// A trait default is held to its method's assertion though no impl or
// call takes it.
run!(
    uncalled_trait_default_must_be_pure,
    r#"{
    trait Score {
        #[pure] val score: fn(self) -> i64 = |x| 1;
        #[pure] val bump: fn(self) -> i64 = |x| count(x)
    };
    impl Score for i64 { let score = |x| x; let bump = |x| x };
    0
}"#,
    refused("#[pure]: this function is not a pure function"); FuseExpect::None
);

run!(
    a_pure_trait_default_passes,
    r#"{
    trait Score { #[pure] val bump: fn(self) -> i64 = |x| 1 };
    impl Score for i64 {};
    Score::bump(3)
}"#,
    is(Value::I64(1))
);

// A method's variable is each call's to pick: an implementation that ties
// it to a binding outside, which no call copies, does not implement it.
run!(
    method_over_an_outer_binding_refused,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y = never();
    impl Put for C { let put = |s, x| { y <- x; x } };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound"
    )
);

run!(
    method_over_a_helper_names_what_the_helper_writes,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y = never();
    let keep = |x| { y <- x; x };
    impl Put for C { let put = |s, x| keep(x) };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound"
    )
);

// A generic method that captures an unannotated struct of lambdas refuses the struct capture.
run!(
    method_over_a_struct_of_lambdas_names_what_they_write,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y = never();
    let st = {k: |x| { y <- x; y }};
    impl Put for C { let put = |s, x| st.k(x) };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `st` whose type is not yet decided: annotate `st` where it is bound"
    )
);

run!(
    method_over_a_struct_of_a_named_helper_names_what_it_writes,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y = never();
    let k = |x| { y <- x; y };
    let st = {k};
    impl Put for C { let put = |s, x| st.k(x) };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `st` whose type is not yet decided: annotate `st` where it is bound"
    )
);

// A method that calls into a struct holding a call's result is refused:
// a struct holding lambdas is monomorphic.
run!(
    method_over_a_struct_holding_a_call_result_names_a_lambda,
    r#"{
    let mk = || |s, x| x;
    let s0 = {g: |s, x| x, h: mk()};
    trait Put { val put: fn(self, x: 'a) -> 'a };
    impl Put for i64 { let put = |s, x| s0.h(s, x) };
    (Put::put(1, 1), Put::put(1, "s"))
}"#,
    refused(
        "a generic function cannot capture `s0` whose type is not yet decided: annotate `s0` where it is bound"
    )
);

// A method that calls a lambda something writes is told that binding, by
// name: every read of it shares its type.
run!(
    method_over_a_written_lambda_names_it,
    r#"{
    type C = Abstract<i64>;
    let mut k = |s, x| x;
    k <- |s, x| x;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    impl Put for C { let put = |s, x| k(s, x) };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `k` whose type is not yet decided: annotate `k` where it is bound"
    )
);

run!(
    method_handing_a_written_lambda_its_argument_annotated,
    r#"{
    type C = Abstract<i64>;
    let mut k: fn(s: C, x: Any) -> Any = |s, x| x;
    k <- |s, x| x;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    impl Put for C { let put = |s, x| { k(s, x); x } };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

// A generic method capturing an undecided outer binding `q` built from `p`
// refuses `q`; annotating `p` decides both and lifts the refusal.
run!(
    method_over_outer_bindings_names_the_one_whose_type_is_the_cell,
    refused("a generic function cannot capture `p` whose type is not yet decided: annotate `p` where it is bound"),
    "/test.gx" => r#"
        let mut p = never();
        let q = [p];
        trait T { val m: fn(self, x: 'a) -> 'a };
        impl T for i64 { let m = |s, x| { let n = array::len(q); p <- x; x } };
        let result = (T::m(1, 2), T::m(1, "s"))
    "#
; FuseExpect::None);

run!(
    method_over_outer_bindings_with_the_named_one_annotated,
    prints(r#"[i64:2, "s"]"#),
    "/test.gx" => r#"
        let mut p: Any = never();
        let q = [p];
        trait T { val m: fn(self, x: 'a) -> 'a };
        impl T for i64 { let m = |s, x| { let n = array::len(q); p <- x; x } };
        let result = (T::m(1, 2), T::m(1, "s"))
    "#
; FuseExpect::None);

// A method whose value is neither a lambda nor a read of a generic binding
// keeps the types its value holds, which no call copies: a variable each
// call picks may not stand on one of them, a binding's outside or a call's
// result's.
run!(
    method_value_no_lambda_over_an_outer_binding_refused,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y = never();
    let store = |s, x| { y <- x; y };
    impl Put for C { let put = (store, 1).0 };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"
    );
    FuseExpect::None
);

run!(
    default_method_value_no_lambda_over_an_outer_binding_refused,
    r#"{
    type C = Abstract<i64>;
    let mut y = never();
    let store = |s, x| { y <- x; y };
    trait Put { val put: fn(self, x: 'a) -> 'a = select 1 { _ => store } };
    impl Put for C {};
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "where the signature declares 'self, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'self, or declare the signature at one type"
    )
);

run!(
    method_made_by_a_call_refused,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mk = |z| |s, x| x;
    impl Put for C { let put = mk(0) };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "where the signature declares 'a, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'a, or declare the signature at one type"
    )
);

run!(
    method_value_projected_from_data_is_refused,
    r#"{
    type C = Abstract<i64>;
    let id = |s, x| x;
    trait Put {
      val put: fn(self, x: 'a) -> 'a;
      val get: fn(self, x: 'a) -> 'a = select 1 { _ => |s, x| x }
    };
    impl Put for C { let put = (id, 1).0 };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"), Put::get(c, 2), Put::get(c, "t"))
}"#,
    refused(
        "where the signature declares 'self, a type each use picks, the implementation writes it to a binding outside its let, which has one type all uses share: give that binding a type that holds every 'self, or declare the signature at one type"
    )
);

// A struct holding a lambda is monomorphic, so reading its field cannot
// implement a generic trait method.
run!(
    method_value_read_from_struct_is_monomorphic_refused,
    r#"{
    type C = Abstract<i64>;
    let s = {g: |s, x| x};
    trait Put { val put: fn(self, x: 'a) -> 'a };
    impl Put for C { let put = s.g };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a declared type variable meets a value from outside the definition that declares it (fn(self: C, x: 'a) -> 'a)"
    );
    FuseExpect::None
);

run!(
    method_value_read_of_a_call_result_names_a_lambda,
    r#"{
    type C = Abstract<i64>;
    let mk = || |s, x| x;
    let s = {g: |s, x| x, h: mk()};
    trait Put { val put: fn(self, x: 'a) -> 'a };
    impl Put for C { let put = s.h };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a declared type variable meets a value from outside the definition that declares it (fn(self: C, x: 'a) -> 'a)"
    )
);

// At one type the declaration decides what a method's value leaves open,
// as an annotation on its `let` would.
run!(
    method_value_made_by_a_call_at_one_type,
    r#"{
    type C = Abstract<i64>;
    let mk = |z| |s, x| x + z;
    let g = |s, x| x;
    trait Put { val put: fn(self, x: i64) -> i64; val get: fn(self, x: i64) -> i64 };
    impl Put for C { let put = mk(1); let get = g };
    impl Put for i64 { let put = select 1 { _ => |s, x| s + x }; let get = g };
    let c = C(1);
    (Put::put(c, 1), Put::get(c, 2), Put::put(3, 4), Put::get(5, 6), g(1, "a"))
}"#,
    prints("[i64:2, i64:2, i64:7, i64:6, \"a\"]")
);

// A method whose value is neither a lambda nor a read of a binding takes
// the declared signature as its `let`'s annotation, as a lambda's does: the
// declaration may be wider than the value, and types one that never fires.
run!(
    method_value_made_by_a_call_under_a_wider_declaration,
    r#"{
    let mk = |z| |s: i64| -> i64 s + z;
    trait T {
      val m: fn(self) -> [i64, null];
      val n: fn(self, x: i64) -> [i64, null];
      val o: fn(self) -> i64
    };
    impl T for i64 {
      let m = mk(1);
      let n = select true { true => |s: i64, x: i64| s + x, false => |s: i64, x: i64| x };
      let o = never()
    };
    (T::m(1), T::n(1, 2))
}"#,
    prints("[i64:2, i64:3]");
    FuseExpect::None
);

// A method whose value reads a binding has exactly that binding's type, as
// a `val` implemented by the read has: the declaration may not be wider.
// Written as a lambda, or under an annotation on its `let`, it takes the
// declared type.
run!(
    method_value_read_with_a_narrower_result_fits,
    r#"{
    let f = |s: i64| -> i64 s + 1;
    trait T { val m: fn(self) -> [i64, null] };
    impl T for i64 { let m = f };
    T::m(1)
}"#,
    prints("i64:2")
);

run!(
    method_value_read_over_a_wider_self_fits,
    r#"{
    let g = |s: [i64, string]| -> string "<[s]>";
    trait T { val show: fn(self) -> string };
    impl T for i64 { let show = g };
    T::show(1)
}"#,
    prints("\"<1>\"")
);

run!(
    method_value_read_with_a_narrower_generic_result_fits,
    r#"{
    let g = |s, x| x;
    trait T { val k: fn(self, x: 'a) -> ['a, null] };
    impl T for i64 { let k = g };
    (T::k(1, 2), T::k(1, "s"))
}"#,
    prints("[i64:2, \"s\"]")
);

run!(
    default_method_value_read_with_a_narrower_result_fits,
    r#"{
    let c = |s| -> i64 7;
    trait D { val d: fn(self) -> [i64, null] = c };
    impl D for i64 {};
    D::d(1)
}"#,
    prints("i64:7")
);

run!(
    method_value_read_of_a_binding_written_later_fits,
    r#"{
    let mut h = never();
    trait T { val m: fn(self) -> i64 };
    impl T for i64 { let m = h };
    h <- once(|s: i64| s + 1);
    T::m(1)
}"#,
    prints("i64:2"); FuseExpect::None
);

run!(
    method_value_read_under_a_wider_declaration_as_a_lambda_or_annotated,
    r#"{
    let f = |s: i64| -> i64 s + 1;
    let g = |s: [i64, string]| -> string "<[s]>";
    let h = |s: string| -> i64 0;
    let c = |s| -> i64 7;
    let mut u = never();
    let id = |s, x| x;
    trait T {
      val m: fn(self) -> [i64, null];
      val show: fn(self) -> string;
      val k: fn(self, x: 'a) -> ['a, null];
      val o: fn(self) -> i64
    };
    trait D { val d: fn(self) -> [i64, null] = |s| c(s) };
    impl T for i64 {
      let m = |s| f(s);
      let show = |s| g(s);
      let k = |s, x| id(s, x);
      let o: fn(self) -> i64 = u
    };
    impl T for string {
      let m: fn(self) -> [i64, null] = h;
      let show: fn(self) -> string = g;
      let k: fn(self, x: 'a) -> ['a, null] = id;
      let o = |s| 1
    };
    impl D for i64 {};
    u <- once(|s: i64| s + 1);
    (T::m(1), T::show(1), T::k(1, 2), T::k(1, "s"), T::m("a"), T::show("b"), T::k("c", 1.5),
     T::k("c", "t"), D::d(1), T::o(4))
}"#,
    prints(
        "[i64:2, \"<1>\", i64:2, \"s\", i64:0, \"<b>\", f64:1.5, \"t\", i64:7, i64:5]"
    )
);

run!(
    method_over_an_outer_binding_of_every_type,
    r#"{
    type C = Abstract<i64>;
    trait Put { val put: fn(self, x: 'a) -> 'a };
    let mut y: Any = never();
    impl Put for C { let put = |s, x| { y <- x; x } };
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    prints("[i64:1, \"s\"]")
);

run!(
    default_method_over_an_outer_binding_refused,
    r#"{
    type C = Abstract<i64>;
    let mut y = never();
    trait Put { val put: fn(self, x: 'a) -> 'a = |s, x| { y <- x; x } };
    impl Put for C {};
    let c = C(1);
    (Put::put(c, 1), Put::put(c, "s"))
}"#,
    refused(
        "a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound"
    )
);

run!(
    declared_method_over_an_outer_binding_refused,
    refused("a generic function cannot capture `y` whose type is not yet decided: annotate `y` where it is bound"),
    "/test.gx" => r#"
        mod m;
        use m::Put;
        let result = (Put::put(m::c, 1), Put::put(m::c, "s"), m::n(1))
    "#,
    "/test/m.gxi" => r#"
        type C;
        trait Put { val put: fn(self, x: 'a) -> 'a };
        impl Put for C;
        val c: C;
        val n: fn(u: i64) -> i64
    "#,
    "/test/m.gx" => r#"
        type C = Abstract<i64>;
        let mut y = never();
        impl Put for C { let put = |s, x| { y <- x; x } };
        let c = C(1);
        let n = |u| u + y
    "#
);

// An impl's own written annotation of the method names the method's
// variables, which each call picks.
run!(
    an_impl_annotation_keeps_the_method_variables_per_call,
    r#"{
    trait T { val m: fn<'a: ['b, null]>(#x: 'a, self, y: 'b) -> 'a };
    impl T for string {
      let m: fn<'a: [null, 'b]>(#x: 'a, s: string, y: 'b) -> 'a = |#x, s, y| x
    };
    (T::m(#x: "a", "s", "c"), T::m(#x: 1, "s", 2))
}"#,
    prints(r#"["a", i64:1]"#);
    FuseExpect::Jit
);

run!(
    trait_method_self_applied_beside_a_written_type,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait Pk { val pk: fn(self<'a>, x: [self<'b>, i64], y: 'b) -> i64 };
        impl Pk for Array<'_> { let pk = |s, x, y| 0 };
        let result = Pk::pk([1], 3, 3)
    "#
; FuseExpect::Jit);

// `self` is the implementation's type, a written type at every impl: one
// variable beside it stands. A union an impl's head writes is the impl's.
run!(
    trait_method_self_beside_a_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [self, 'a]) -> i64 };
        impl T for i64 { let m = |s, x| 0 };
        let result = T::m(1, 2)
    "#
);

// An impl's `self` is its target in every type the impl writes: `[self,
// 'c]` in `impl T for i64` is `[i64, 'c]`, one variable beside a written
// type.
run!(
    impl_method_self_beside_a_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [i64, string]) -> i64 };
        impl T for i64 { let m = |s, x: [self, 'c]| 0 };
        let result = T::m(1, "q")
    "#
);

run!(
    impl_method_let_annotation_self_beside_a_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [i64, string]) -> i64 };
        impl T for i64 { let m: fn(s: i64, x: [self, 'c]) -> i64 = |s, x| 0 };
        let result = T::m(1, "q")
    "#
);

run!(
    impl_method_written_self_parameter_is_the_target,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "q"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: string) -> string };
        impl T for i64 { let m = |s: self, x| { let k = s + 1; x } };
        let result = T::m(1, "q")
    "#
);

run!(
    impl_method_written_self_beside_the_filled_one,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 { let m = |s, x: self| x + s };
        let result = T::m(1, 2)
    "#
);

run!(
    impl_method_let_annotation_self_is_the_target,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "q"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: string) -> string };
        impl T for i64 {
            let m: fn(s: self, x: string) -> string = |s, x| { let k = s + 1; x }
        };
        let result = T::m(1, "q")
    "#
);

// A written `self` that is not the trait's type is a method the trait does
// not declare.
run!(
    impl_method_let_annotation_self_against_the_trait_refused,
    refused("fn(s: i64, x: i64) -> i64 does not contain fn(s: i64, x: string) -> string"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: string) -> string };
        impl T for i64 { let m: fn(s: i64, x: self) -> self = |s, x| x };
        let result = T::m(1, "q")
    "#
; FuseExpect::None);

run!(
    impl_method_written_self_against_the_trait_refused,
    refused("string does not contain i64"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: string) -> string };
        impl T for i64 { let m = |s, x: self| x };
        let result = T::m(1, "q")
    "#
; FuseExpect::None);

// The declared signature at an impl holds the target in its variables'
// bounds too: a method that writes the trait's bound, with `self` or with
// the target spelled out, implements it.
run!(
    impl_method_written_bound_holding_self,
    prints("[i64:2, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: [self, null] |s, x: 'q| -> 'q x };
        let result = [T::m(1, 2), T::m(1, null)]
    "#
);

run!(
    impl_method_written_bound_under_the_trait_s_name,
    prints("[i64:2, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'b: [self, null] |s, x: 'b| -> 'b x };
        let result = [T::m(1, 2), T::m(1, null)]
    "#
);

run!(
    impl_method_written_bound_spells_the_target,
    prints("[i64:2, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: [i64, null] |s, x: 'q| -> 'q x };
        let result = [T::m(1, 2), T::m(1, null)]
    "#
);

run!(
    impl_method_written_bound_is_self_alone_or_holds_it_in_data,
    prints("[i64:2, [i64:3]]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: self>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: self |s, x: 'q| -> 'q x };
        trait U { val u: fn<'b: Array<self>>(self, x: 'b) -> 'b };
        impl U for i64 { let u = 'q: Array<self> |s, x: 'q| -> 'q x };
        let result = (T::m(1, 2), U::u(1, [3]))
    "#
);

// A bound the declared one does not imply is one the trait does not declare.
run!(
    impl_method_written_bound_narrower_than_the_trait_s_refused,
    refused("type mismatch i64 does not contain 'b"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: self |s, x: 'q| -> 'q x };
        let result = T::m(1, 2)
    "#
; FuseExpect::None);

run!(
    impl_method_written_bound_of_another_type_refused,
    refused("type mismatch [null, string] does not contain 'b"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: [string, null] |s, x: 'q| -> 'q x };
        let result = T::m(1, 2)
    "#
; FuseExpect::None);

// One the declared bound implies is admitted, as an interface `val`'s is.
run!(
    impl_method_written_bound_wider_than_the_trait_s,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: [self, string, null] |s, x: 'q| -> 'q x };
        let result = T::m(1, 2)
    "#
);

// A parameter written at the bound takes every type the variable can be.
run!(
    impl_method_parameter_written_at_the_declared_bound,
    prints("[i64:3, i64:0]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> i64 };
        impl T for i64 {
            let m = |s, x: [i64, null]| select x { null as _ => 0, v => v + s }
        };
        let result = [T::m(1, 2), T::m(1, null)]
    "#
);

run!(
    impl_method_result_written_at_the_declared_bound_refused,
    refused("type mismatch 'b: unbound within [i64, null] does not contain [i64, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = |s, x: [i64, null]| -> [i64, null] x };
        let result = T::m(1, 2)
    "#
; FuseExpect::None);

// A default's parameter written at the bound over `self`, after `self`,
// and a result written there. A label stands before `self`, where the
// bound's `self` is not decided yet: it is written as the declared
// variable, or left unwritten.
run!(
    default_method_parameter_written_at_the_declared_bound,
    prints("[i64:3, i64:0, i64:5, i64:0, i64:2, null, i64:1, i64:0]"),
    "/test.gx" => r#"
        trait T {
            val k: fn(self) -> i64;
            val m: fn<'b: [self, null]>(self, x: 'b) -> i64 = |s, x: [self, null]|
                select x { null as _ => 0, v => T::k(v) + T::k(s) }
        };
        trait U { val u: fn<'b: [self, null]>(self, x: 'b) -> [self, null] = |s, x: [self, null]| x };
        trait V {
            val v: fn<'b: [self, null]>(#k: 'b, self) -> i64 = |#k: 'b, s|
                select k { null as _ => 0, _ => 1 }
        };
        impl T for i64 { let k = |s| s };
        impl T for string { let k = |s| str::len(s) };
        impl U for i64 {};
        impl V for i64 {};
        let result = [
            T::m(1, 2), T::m(1, null), T::m("ab", "abc"), T::m("ab", null),
            U::u(1, 2), U::u(1, null), V::v(#k: 2, 1), V::v(#k: null, 1)
        ]
    "#
);

run!(
    default_method_label_written_at_the_bound_before_self_fits,
    prints("i64:1"),
    "/test.gx" => r#"
        trait V {
            val v: fn<'b: [self, null]>(#k: 'b, self) -> i64 = |#k: [self, null], s|
                select k { null as _ => 0, _ => 1 }
        };
        impl V for i64 {};
        let result = V::v(#k: 2, 1)
    "#
; FuseExpect::Jit);

run!(
    default_method_parameter_of_another_type_than_the_bound_refused,
    refused("type mismatch [i64, null] does not contain 'b"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> i64 = |s, x: [i64, null]| 0 };
        impl T for i64 {};
        let result = T::m(1, 2)
    "#
; FuseExpect::None);

// The body reads the bound at the target: a written type under it, and a
// select over the parameter it bounds.
run!(
    impl_method_body_reads_the_declared_bound_at_the_target,
    prints("[i64:4, i64:3, i64:1]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: Array<self>>(self, xs: 'b) -> i64 };
        impl T for i64 { let m = |s, xs| { let q: Array<self> = xs; q[0]$ + s } };
        trait U { val u: fn<'b: [self, null]>(self, x: 'b) -> i64 };
        impl U for i64 { let u = |s, x| select x { null as _ => s, i64 as v => v + s } };
        let result = [T::m(3, [1, 2]), U::u(1, 2), U::u(1, null)]
    "#
);

// The call is held to the bound at its own target.
run!(
    impl_method_bound_holding_self_holds_the_call,
    refused("does not contain string"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: [self, null] |s, x: 'q| -> 'q x };
        let result = T::m(1, "s")
    "#
; FuseExpect::None);

// A bounded variable standing in a callback's result is each call's to
// pick, as a parameter's is: the bound left to the signature, written, or
// holding `self` in a generic impl.
run!(
    impl_method_bound_in_a_callback_s_result,
    prints("[i64:4, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [i64, null]>(self, f: fn(x: self) -> 'b) -> 'b };
        impl T for i64 { let m = |s, f| f(s) };
        let a: i64 = T::m(3, |x| x + 1);
        let b: null = T::m(3, |x| null);
        let result = (a, b)
    "#
);

run!(
    impl_method_written_bound_in_a_callback_s_result,
    is(Value::I64(4)),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [i64, null]>(self, f: fn(x: self) -> 'b) -> 'b };
        impl T for i64 { let m = 'q: [i64, null] |s, f: fn(x: i64) -> 'q| -> 'q f(s) };
        let result: i64 = T::m(3, |x| x + 1)
    "#
);

run!(
    impl_method_bound_holding_self_in_a_callback_s_result,
    prints("[i64:4, null, [i64:1]]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, f: fn(x: self) -> 'b) -> 'b };
        impl T for i64 { let m = 'q: [self, null] |s, f: fn(x: self) -> 'q| -> 'q f(s) };
        impl<'a> T for Array<'a> { let m = |s, f| f(s) };
        let result = (T::m(3, |x| x + 1), T::m(3, |x| null), T::m([1], |x| x))
    "#
);

run!(
    impl_method_bound_in_a_callback_s_result_holds_the_call,
    refused("type mismatch [i64, null] does not contain string"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [i64, null]>(self, f: fn(x: self) -> 'b) -> 'b };
        impl T for i64 { let m = |s, f| f(s) };
        let result = T::m(3, |x| "s")
    "#
; FuseExpect::None);

// The body's value is the callback's, not its bound's.
run!(
    impl_method_bound_in_a_callback_s_result_is_not_its_bound,
    refused("'b: unbound within [i64, null] does not contain [i64, null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [i64, null]>(self, f: fn(x: self) -> 'b) -> 'b };
        impl T for i64 { let m = |s, f| { let r: [i64, null] = f(s); r } };
        let result = T::m(3, |x| x + 1)
    "#
; FuseExpect::None);

// A generic impl's target holds the impl's variables, and a variable of
// the trait named like one of them is renamed apart in the bounds too.
run!(
    generic_impl_method_written_bound_holding_self,
    prints("[[i64:2], null, [i64:3], null]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl<'a> T for Array<'a> { let m = 'q: [self, null] |s, x: 'q| -> 'q x };
        trait U { val u: fn<'a: [self, null]>(self, x: 'a) -> 'a };
        impl<'a> U for Array<'a> { let u = 'q: [Array<'a>, null] |s, x: 'q| -> 'q x };
        let result = [T::m([1], [2]), T::m([1], null), U::u([1], [3]), U::u([1], null)]
    "#
);

run!(
    generic_impl_method_written_bound_at_one_instance_refused,
    refused("type mismatch [null, Array<i64>] does not contain 'b"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> 'b };
        impl<'a> T for Array<'a> { let m = 'q: [Array<i64>, null] |s, x: 'q| -> 'q x };
        let result = T::m([1], [2])
    "#
; FuseExpect::None);

run!(
    generic_impl_renamed_bounds_name_each_other,
    prints(r#"[[[i64:2, "t"]], [null], [[i64:4, "u"]]]"#),
    "/test.gx" => r#"
        trait T {
            val m: fn<'a: [self, null], 'b: Array<'a>>(self, x: 'a, y: 'b) -> 'b
        };
        impl<'a, 'b> T for ('a, 'b) { let m = |s, x, y| y };
        trait U {
            val u: fn<'a: [self, null], 'b: Array<'a>>(self, x: 'a, y: 'b) -> 'b
        };
        impl<'a, 'b> U for ('a, 'b) {
            let u = 'p: [self, null], 'q: Array<'p> |s, x: 'p, y: 'q| -> 'q y
        };
        let result: Array<Array<[(i64, string), null]>> = [
            T::m((1, "s"), (2, "t"), [(2, "t")]),
            T::m((1, "s"), null, [null]),
            U::u((3, "s"), (4, "u"), [(4, "u")])
        ]
    "#
);

run!(
    generic_impl_renamed_bound_over_self_refused,
    refused("type mismatch Array<('a: unbound above 'a1: unbound, 'b: unbound above 'b1: unbound)> does not contain 'b11: unbound within Array<'a11: unbound within [null, ('a1: unbound, 'b1: unbound)]>"),
    "/test.gx" => r#"
        trait T {
            val m: fn<'a: [self, null], 'b: Array<'a>>(self, x: 'a, y: 'b) -> 'b
        };
        impl<'a, 'b> T for ('a, 'b) {
            let m = 'p: [self, null], 'q: Array<self> |s, x: 'p, y: 'q| -> 'q y
        };
        let result = T::m((1, "s"), (2, "t"), [(2, "t")])
    "#
; FuseExpect::None);

run!(
    generic_impl_method_body_reads_the_renamed_bound,
    refused("a test cannot name a declared type variable ('a): write `_` there, and the name takes the value's own type"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [self, null]>(self, x: 'a) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s, x| select x {
                null as _ => array::len(s),
                Array<'a> as v => array::len(v) + array::len(s)
            }
        };
        let result = [T::m([1], [2, 3]), T::m([1], null)]
    "#
);

// A default reads the bound over the trait's `self`, each impl's method
// over its target, and one calls the other.
run!(
    default_reads_a_bound_holding_self,
    refused("a test cannot name a declared type variable ('a): write `_` there, and the name takes the value's own type"),
    "/test.gx" => r#"
        trait T {
            val k: fn<'b: [self, null]>(self, x: 'b) -> i64;
            val m: fn<'b: [self, null]>(self, x: 'b) -> i64 = |s, x| T::k(s, x) + 1
        };
        impl T for i64 {
            let k = 'q: [self, null] |s, x: 'q| -> i64 select x {
                null as _ => s,
                i64 as v => v + s
            }
        };
        impl<'a> T for Array<'a> {
            let k = |s, x| select x {
                null as _ => array::len(s),
                Array<'a> as v => array::len(v)
            }
        };
        let result = [T::m(1, 2), T::m(1, null), T::m([1], [2, 3]), T::m([1], null)]
    "#
);

run!(
    interface_impl_written_bound_holding_self,
    prints("[[i64:2], null]"),
    "/test.gx" => r#"
mod m;
let result = [m::T::m([1], [2]), m::T::m([1], null)]
"#,
    "/test/m.gxi" => r#"
trait T { val m: fn<'a: [self, null]>(self, x: 'a) -> 'a };
impl<'a> T for Array<'a>;
"#,
    "/test/m.gx" => r#"
impl<'a> T for Array<'a> { let m = 'q: [self, null] |s, x: 'q| -> 'q x };
"#
);

// An impl's body reads a bound over `self` at its own target, so a union
// self, which a call narrows in the receiver alone, is refused where a
// variable's bound holds `self`, as where another parameter does
// (`lang::types::union_trait_self_argument`); the select the refusal names
// runs.
run!(
    union_self_under_a_bound_holding_self_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> i64 };
        impl T for i64 { let m = |s, x| select x { null as _ => s, i64 as v => v + s } };
        impl T for string {
            let m = |s, x| select x { null as _ => 0, string as v => str::len(v) }
        };
        let v: [i64, string] = "abc";
        let result = T::m(v, 5)
    "#
; FuseExpect::None);

run!(
    union_self_under_a_bound_holding_self_selected_by_hand,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self, x: 'b) -> i64 };
        impl T for i64 { let m = |s, x| select x { null as _ => s, i64 as v => v + s } };
        impl T for string {
            let m = |s, x| select x { null as _ => 0, string as v => str::len(v) }
        };
        let v: [i64, string] = "abc";
        let result = select v { i64 as i => T::m(i, 5), string as s => T::m(s, "xyz") }
    "#
);

// The bound of a bound, a variable only the result holds, and any method
// of the trait, whichever the call names.
run!(
    union_self_under_a_bound_of_a_bound_holding_self_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T { val m: fn<'c: Array<'b>, 'b: [self, null]>(self, x: 'c) -> i64 };
        impl T for i64 { let m = |s, x| array::len(x) };
        impl T for string { let m = |s, x| array::len(x) };
        let v: [i64, string] = "abc";
        let result = T::m(v, [null])
    "#
; FuseExpect::None);

run!(
    union_self_under_a_result_s_bound_holding_self_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T { val m: fn<'b: [self, null]>(self) -> ['b, i64] };
        impl T for i64 { let m = |s| s };
        impl T for string { let m = |s| str::len(s) };
        let v: [i64, string] = "abc";
        let result: [i64, null] = T::m(v)
    "#
; FuseExpect::None);

run!(
    union_self_of_a_trait_with_a_bound_holding_self_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T {
            val k: fn(self) -> i64;
            val m: fn<'b: [self, null]>(self, x: 'b) -> 'b
        };
        impl T for i64 { let k = |s| s; let m = |s, x| x };
        impl T for string { let k = |s| 0; let m = |s, x| x };
        let f = 'a: T |v: 'a| T::k(v);
        let v: [i64, string] = "abc";
        let result = f(v)
    "#
; FuseExpect::None);

// `self` as the result is each member's own: the union of them.
run!(
    union_self_as_the_result,
    prints(r#""abc!""#),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> self };
        impl T for i64 { let m = |s| s + 1 };
        impl T for string { let m = |s| "[s]!" };
        let v: [i64, string] = "abc";
        let result = T::m(v)
    "#
);

// `self` in the result is each member's own only where the result holds it
// as data or as what a function returns; as a function's parameter, a
// writable reference's referent, or through a typedef that puts it there,
// a union's call returns each member's function (or reference) where the
// declared result takes the union.
run!(
    union_self_as_a_returned_function_s_parameter_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(d: self) -> string, n: i64} };
        impl T for i64 { let mk = |s| {cb: |d: i64| "i", n: 1} };
        impl T for string { let mk = |s| {cb: |d: string| d, n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_as_a_returned_function_s_parameter_selected_by_hand,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(d: self) -> string, n: i64} };
        impl T for i64 { let mk = |s| {cb: |d: i64| "i", n: 1} };
        impl T for string { let mk = |s| {cb: |d: string| d, n: 2} };
        let v: [i64, string] = "u";
        let result = select v { i64 as i => T::mk(i).n, string as s => T::mk(s).n }
    "#
; FuseExpect::None);

run!(
    union_self_in_a_typedef_that_takes_it_as_a_parameter_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        type Cb<'a> = fn(d: 'a) -> string;
        trait T { val mk: fn(self) -> {cb: Cb<self>, n: i64} };
        impl T for i64 { let mk = |s| {cb: |d: i64| "i", n: 1} };
        impl T for string { let mk = |s| {cb: |d: string| d, n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_as_a_returned_function_s_parameter_through_a_name_in_a_name_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        type Cb<'a> = fn(d: 'a) -> string;
        type W<'a> = {cb: Cb<'a>, n: i64};
        trait T { val mk: fn(self) -> W<self> };
        impl T for i64 { let mk = |s| {cb: |d: i64| "i", n: 1} };
        impl T for string { let mk = |s| {cb: |d: string| d, n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_as_a_returned_writable_reference_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {r: &mut self, n: i64} };
        impl T for i64 { let mk = |s| { let mut m = s; {r: &mut m, n: 1} } };
        impl T for string { let mk = |s| { let mut m = s; {r: &mut m, n: 2} } };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_as_a_returned_abstract_param_refused,
    refused("type mismatch T does not contain [i64, string]"),
    "/test.gx" => r#"
        type Bx<'a> = Abstract<'a>;
        trait T { val mk: fn(self) -> Bx<self> };
        impl T for i64 { let mk = |s| Bx(s) };
        impl T for string { let mk = |s| Bx(s) };
        let v: [i64, string] = "u";
        let result = T::mk(v)
    "#
; FuseExpect::None);

run!(
    union_self_as_a_returned_abstract_param_selected,
    is(Value::String("u".into())),
    "/test.gx" => r#"
        type Bx<'a> = Abstract<'a>;
        trait T { val mk: fn(self) -> Bx<self> };
        impl T for i64 { let mk = |s| Bx(s) };
        impl T for string { let mk = |s| Bx(s) };
        let v: [i64, string] = "u";
        let result = select v {
            i64 as n => "[T::mk(n).0]",
            string as s => T::mk(s).0
        }
    "#
; FuseExpect::Jit);

// A `self` the result holds where a value flows out (data, what a returned
// function returns, a parameter of a parameter, a typedef's covariant
// parameter) is each member's own.
run!(
    union_self_as_a_returned_function_s_result_runs,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(d: i64) -> self, n: i64} };
        impl T for i64 { let mk = |s| {cb: |d: i64| s, n: 1} };
        impl T for string { let mk = |s| {cb: |d: i64| "x", n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_as_a_parameter_of_a_returned_function_s_parameter_runs,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(k: fn(d: self) -> i64) -> i64, n: i64} };
        impl T for i64 { let mk = |s| {cb: |k: fn(d: i64) -> i64| k(1), n: 1} };
        impl T for string { let mk = |s| {cb: |k: fn(d: string) -> i64| k("a"), n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
; FuseExpect::None);

run!(
    union_self_in_a_covariant_typedef_runs,
    is(Value::I64(2)),
    "/test.gx" => r#"
        type O<'a> = ['a, null];
        trait T { val mk: fn(self) -> {o: O<self>, n: i64} };
        impl T for i64 { let mk = |s| {o: s, n: 1} };
        impl T for string { let mk = |s| {o: s, n: 2} };
        let v: [i64, string] = "u";
        let result = T::mk(v).n
    "#
);

// Inside the method too: a lambda in its body, a lambda beside it, a cast,
// `never<T>`, a type test and a `type`.
run!(
    impl_self_in_a_body_lambda_is_the_target,
    is(Value::I64(4)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 { let m = |s, x| { let g = |y: self| y + 1; g(s) + x } };
        let result = T::m(1, 2)
    "#
);

run!(
    impl_self_in_a_block_lambda_is_the_target,
    is(Value::I64(4)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 { let m = { let g = |y: self| y + 1; |s, x| g(s) + x } };
        let result = T::m(1, 2)
    "#
; FuseExpect::Jit);

run!(
    impl_self_in_a_cast_a_never_and_a_type_test,
    is(Value::I64(5)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: Any) -> i64 };
        impl T for i64 {
            let m = |s, x| {
                let c = cast<self>(x)$;
                let n: self = never<self>();
                select x { self as v => v + c + s, _ => s }
            }
        };
        let result = T::m(1, 2)
    "#
);

run!(
    impl_self_in_a_type_definition,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 { let m = |s, x| { type X = self; let y: X = x; y + s } };
        let result = T::m(1, 2)
    "#
);

// The target's names are the head's: a `type` a block in the method
// declares under one of them is not what `self` reads there.
run!(
    impl_self_is_the_target_under_a_block_type_of_its_name,
    is(Value::I64(2)),
    "/test.gx" => r#"
        type Foo = i64;
        trait T { val m: fn(self) -> i64 };
        impl T for Array<Foo> {
            let m = |s| { type Foo = string; let f = |x: self| -> i64 x[0]$ + 1; f(s) }
        };
        let result = T::m([1])
    "#
);

run!(
    impl_self_is_the_target_above_a_block_type_of_its_name,
    is(Value::I64(2)),
    "/test.gx" => r#"
        type Foo = i64;
        trait T { val m: fn(self) -> i64 };
        impl T for Array<Foo> {
            let m = |s| { let f = |x: self| -> i64 x[0]$ + 1; type Foo = string; f(s) }
        };
        let result = T::m([1])
    "#
);

run!(
    impl_self_under_a_block_type_of_its_name_takes_the_target_alone,
    refused("type mismatch Foo does not contain string"),
    "/test.gx" => r#"
        type Foo = i64;
        trait T { val m: fn(self) -> i64 };
        impl T for Array<Foo> {
            let m = |s| { type Foo = string; let f = |x: self| -> i64 0; f(["a"]) }
        };
        let result = T::m([1])
    "#
; FuseExpect::None);

run!(
    generic_impl_self_keeps_its_bound_under_a_block_type_of_the_trait_s_name,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "i"),
    "/test.gx" => r#"
        trait Sh { val sh: fn(self) -> string };
        impl Sh for i64 { let sh = |s| "i" };
        trait T { val m: fn(self) -> string };
        impl<'a: Sh> T for Array<'a> {
            let m = |s: self| {
                type Sh = string;
                let g = |y: self| -> string Sh::sh(y[0]$);
                g(s)
            }
        };
        let result = T::m([1])
    "#
);

// A `type` names only its own parameters, so one that writes `self` in a
// generic impl, whose target holds the impl's variables, is refused; it
// takes the variable as a parameter.
run!(
    generic_impl_self_in_a_type_definition_refused,
    refused("type P writes `self`, which here is Array<'a>, over the impl's type variables"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s| {
                type P<'a> = (self, 'a);
                let p: P<string> = (["x"], "y");
                array::len(s) + array::len(p.0)
            }
        };
        let result = T::m([1, 2])
    "#
; FuseExpect::None);

run!(
    generic_impl_type_definition_applied_at_the_target,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s| { type P<'b> = (Array<'b>, i64); let p: P<'a> = (s, 1); array::len(p.0) }
        };
        let result = T::m([1, 2])
    "#
);

run!(
    constructor_impl_self_applied_in_a_type_definition,
    prints("[i64:4, i64:2]"),
    "/test.gx" => r#"
        trait C { val f: fn(self<'a>, x: 'a) -> i64 };
        impl C for Array<'_> {
            let f = |s, x| {
                type P<'e> = (self<'e>, i64);
                type Q = self<i64>;
                let p: P<'a> = (s, 1);
                let q: Q = [1];
                array::len(p.0) + array::len(q)
            }
        };
        let result = [C::f([1, 2, 3], 4), C::f(["a"], "b")]
    "#
);

// A generic impl's `self` is its target over the impl's variables.
run!(
    generic_impl_self_is_the_target,
    prints("[i64:3, i64:5, i64:4]"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'b) -> 'b };
        impl<'a> T for Array<'a> {
            let m = |s: self, x: 'b| -> 'b { let y: Array<'a> = s; x }
        };
        trait L { val l: fn(self, x: i64) -> i64 };
        impl<'a> L for Array<'a> { let l = |s: self, x| array::len(s) + x };
        let result = [T::m([1, 2], 3), L::l([1, 2], 3), L::l(["a"], 3)]
    "#
);

run!(
    constructor_impl_self_applied_is_the_target,
    prints("[i64:3, i64:1]"),
    "/test.gx" => r#"
        trait C { val f: fn(self<'a>, x: 'a) -> i64 };
        impl C for Array<'_> { let f = |s: self<'a>, x: 'a| array::len(s) };
        let result = [C::f([1, 2, 3], 4), C::f(["a"], "b")]
    "#
);

// A module's signature inside a method is written by the impl too: its
// `val`s and `type`s read `self` as the target, a dynamic module's and an
// interface's alike, and the module's body is held to that.
run!(
    impl_self_in_a_dynamic_module_signature_is_the_target,
    is(Value::I64(12)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; type X = self; val f: fn(x: X) -> X; val k: self };
                    source "let f = |x| x + 1; let k = 10"
                };
                select status { error as e => 0, null as _ => foo::f(s) + foo::k }
            }
        };
        let result = T::m(1)
    "#
; FuseExpect::None);

run!(
    impl_self_in_a_dynamic_module_signature_takes_the_target_alone,
    refused("i64 does not contain string"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: self) -> self };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => str::len(foo::f("ab")) + s }
            }
        };
        let result = T::m(1)
    "#
; FuseExpect::None);

// A target the impl names is a name the signature writes: it imports it.
run!(
    impl_self_in_a_dynamic_module_signature_names_the_target,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let e = format!("{e:#}");
        e.contains("undefined type W")
            && e.contains(
                "W is the impl's type, which `self` reads in this signature; the signature \
                 sees only the names it imports, so it must `use` W"
            )
    }),
    "/test.gx" => r#"
        type W = Abstract<i64>;
        trait T { val m: fn(self) -> i64 };
        impl T for W {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: self) -> self };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => foo::f(s).0 }
            }
        };
        let result = T::m(W(7))
    "#
; FuseExpect::None);

run!(
    impl_self_in_a_module_interface_refusal_says_self_reads_the_target,
    refused(
        "W is the impl's type, which `self` reads in this signature; the signature \
         sees only the names it imports, so it must `use` W"
    ),
    "/test.gx" => r#"
        type W = Abstract<i64>;
        trait T { val m: fn(self) -> i64 };
        impl T for W { let m = |s| { mod m; m::f(s).0 + 1 } };
        let result = T::m(W(7))
    "#,
    "/test/m.gxi" => r#"
val f: fn(x: self) -> self
"#,
    "/test/m.gx" => r#"
let f = |x| x
"#
; FuseExpect::None);

run!(
    interface_name_the_item_writes_is_refused_without_the_self_note,
    |v: Result<&Value>| matches!(v, Err(e)
        if format!("{e:#}").contains("undefined type T")
            && !format!("{e:#}").contains("which `self` reads")),
    "/test.gx" => "mod inner; let result = inner::v",
    "/test/inner.gxi" => "val v: T",
    "/test/inner.gx" => "type T = i64; let v: T = 1"
);

run!(
    impl_self_in_a_dynamic_module_signature_imports_the_target,
    is(Value::I64(7)),
    "/test.gx" => r#"
        type W = Abstract<i64>;
        trait T { val m: fn(self) -> i64 };
        impl T for W {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; use super::W; val f: fn(x: self) -> self };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => foo::f(s).0 }
            }
        };
        let result = T::m(W(7))
    "#
; FuseExpect::None);

run!(
    impl_self_in_a_module_interface_is_the_target,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 { let m = |s| { mod m; m::f(s) + 1 } };
        let result = T::m(1)
    "#,
    "/test/m.gxi" => r#"
val f: fn(x: self) -> self
"#,
    "/test/m.gx" => r#"
let f = |x: self| -> self x + 1
"#
);

run!(
    impl_self_in_a_module_interface_takes_the_target_alone,
    refused("i64 does not contain string"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 { let m = |s| { mod m; str::len(m::f("ab")) + s } };
        let result = T::m(1)
    "#,
    "/test/m.gxi" => r#"
val f: fn(x: self) -> self
"#,
    "/test/m.gx" => r#"
let f = |x| x
"#
; FuseExpect::None);

run!(
    constructor_impl_self_applied_in_a_module_signature,
    is(Value::I64(5)),
    "/test.gx" => r#"
        trait C { val f: fn(self<'a>, x: 'a) -> i64 };
        impl C for Array<'_> {
            let f = |s, x| {
                let status = mod foo dynamic {
                    sig { use core; use array; val g: fn(x: self<'e>) -> i64 };
                    source "let g = |x| array::len(x)"
                };
                select status { error as e => 0, null as _ => foo::g(s) + foo::g(["a", "b"]) }
            }
        };
        let result = C::f([1, 2, 3], 4)
    "#
; FuseExpect::None);

// A signature names only variables of its own: a `self` that holds the
// impl's variables, or a default's `self`, which is the trait's variable,
// is refused there; the signature writes a variable of its own.
run!(
    generic_impl_self_in_a_module_signature_refused,
    refused(
        "the signature of module foo writes `self`, which here is Array<'a>, over the \
         impl's type variables"
    ),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: self) -> self };
                    source "let f = |x| x"
                };
                select status {
                    error as e => 0,
                    null as _ => array::len(foo::f(["ab"])) + array::len(s)
                }
            }
        };
        let result = T::m([1, 2])
    "#
; FuseExpect::None);

run!(
    generic_impl_module_signature_over_its_own_variable,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: Array<'b>) -> Array<'b> };
                    source "let f = |x| x"
                };
                select status {
                    error as e => 0,
                    null as _ => array::len(foo::f(["ab"])) + array::len(s)
                }
            }
        };
        let result = T::m([1, 2])
    "#
; FuseExpect::None);

run!(
    default_self_in_a_module_signature_refused,
    refused(
        "the signature of module foo writes `self`, which in a default is the trait's \
         type variable"
    ),
    "/test.gx" => r#"
        trait T {
            val m: fn(self) -> i64 = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: self) -> self };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => str::len(foo::f("ab")) }
            }
        };
        impl T for i64 {};
        let result = T::m(1)
    "#
; FuseExpect::None);

run!(
    default_module_signature_over_its_own_variable,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T {
            val m: fn(self) -> i64 = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn(x: 'q) -> 'q };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => str::len(foo::f("ab")) }
            }
        };
        impl T for i64 {};
        let result = T::m(1)
    "#
; FuseExpect::None);

// A `val`'s type in a signature holds the bounds its header declares:
// a `self` there is the target too.
run!(
    impl_self_in_a_module_signature_bound_is_the_target,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn<'b: [self, null]>(x: 'b) -> 'b };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => foo::f(s) + 1 }
            }
        };
        let result = T::m(1)
    "#
; FuseExpect::None);

run!(
    impl_self_in_a_module_signature_bound_takes_the_target_alone,
    refused("[i64, null] does not contain string"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl T for i64 {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn<'b: [self, null]>(x: 'b) -> 'b };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => str::len(foo::f("ab")) + s }
            }
        };
        let result = T::m(1)
    "#
; FuseExpect::None);

run!(
    generic_impl_self_in_a_module_signature_bound_refused,
    refused("the signature of module foo writes `self`, which here is Array<'a>"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a> T for Array<'a> {
            let m = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn<'b: [self, null]>(x: 'b) -> 'b };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => array::len(s) }
            }
        };
        let result = T::m([1, 2])
    "#
; FuseExpect::None);

run!(
    default_self_in_a_module_signature_bound_refused,
    refused("the signature of module foo writes `self`, which in a default"),
    "/test.gx" => r#"
        trait T {
            val m: fn(self) -> i64 = |s| {
                let status = mod foo dynamic {
                    sig { use core; val f: fn<'b: [self, null]>(x: 'b) -> 'b };
                    source "let f = |x| x"
                };
                select status { error as e => 0, null as _ => str::len(foo::f("ab")) }
            }
        };
        impl T for i64 {};
        let result = T::m(1)
    "#
; FuseExpect::None);

run!(
    impl_method_self_beside_a_written_type,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [i64, string]) -> i64 };
        impl T for i64 { let m = |s, x: [self, string]| 0 };
        let result = T::m(1, "q")
    "#
);

run!(
    default_body_self_beside_a_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [i64, string]) -> i64 = |s, x: [self, 'c]| 0 };
        impl T for i64 {};
        let result = T::m(1, "q")
    "#
);

run!(
    impl_head_of_two_variables,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a, 'b> T for (Array<'a>, Array<'b>) { let m = |s| 0 };
        let result = T::m(([1], ["s"]))
    "#
);

// A method's `let` annotation in an impl is written as its lambda's are.
run!(
    impl_method_let_annotation_one_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> i64 };
        impl T for i64 { let m: fn(s: i64, x: 'a) -> i64 = |s, x| 0 };
        let result = T::m(1, 2)
    "#
);

// Only the method's own lambda holds an impl's head variables: every other
// lambda its value writes outside a lambda's body names variables of its
// own, as at the top level. Its `self` is the impl's target, as everywhere
// in the impl.
run!(
    impl_head_variable_in_a_block_lambda_is_generic,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a, 'b> T for (Array<'a>, Array<'b>) {
            let m = { let g = |x: 'a| -> i64 0; |s| g(1) + g("s") }
        };
        let result = T::m(([1], ["s"]))
    "#
; FuseExpect::Jit);

run!(
    self_in_a_lambda_a_call_builds_the_method_from,
    is(Value::I64(0)),
    "/test.gx" => r#"
        let mk = |f: fn(x: [i64, string], y: string) -> i64| |s: i64, n: i64| -> i64 f(n, "s");
        trait Sz { val sz: fn(self, n: i64) -> i64 };
        impl Sz for i64 { let sz = mk(|x: [self, string], y: string| -> i64 0) };
        let result = Sz::sz(1, 2)
    "#
; FuseExpect::None);

// In the body of a lambda other than the method's own, the head's names
// are that lambda's or its own.
run!(
    impl_head_variable_in_a_nested_lambda_body_is_generic,
    is(Value::I64(1)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a, 'b> T for (Array<'a>, Array<'b>) {
            let m = { let g = |x: i64| -> i64 { let h = |z: 'a| -> i64 0; h(1) + h("s") + x }; |s| g(array::len(s.0)) }
        };
        let result = T::m(([1], ["s"]))
    "#
; FuseExpect::Jit);

// The method's own lambda writes the head's variables.
run!(
    impl_method_lambda_writes_the_head_variables,
    is(Value::I64(1)),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> i64 };
        impl<'a, 'b> T for (Array<'a>, Array<'b>) {
            let m = |s: (Array<'a>, Array<'b>)| array::len(s.0)
        };
        let result = T::m(([1], ["s"]))
    "#
; FuseExpect::Jit);

run!(
    impl_method_built_by_a_call_written_types,
    is(Value::I64(2)),
    "/test.gx" => r#"
        let mk = |f: fn(x: [i64, string], y: i64, z: string) -> i64| |s: i64, n: i64| -> i64 f(n, n, "s");
        trait Sz { val sz: fn(self, n: i64) -> i64 };
        impl Sz for i64 { let sz = mk(|x: [i64, string], y: i64, z: string| -> i64 y) };
        let result = Sz::sz(1, 2)
    "#; FuseExpect::None);

// A typedef a trait's declaration, a default body or an impl's method
// applies is not looked through by the written-form rule; the value that
// could go to either variable is refused where it meets the union: at the
// call for a declaration's, at the implementation for a body's, whose
// instance every call would build.
run!(
    trait_method_typedef_union_at_the_call,
    refused("could go to more than one member"),
    "/test.gx" => r#"
        let result = {
            trait T { val m: fn(self, x: E<'a, 'b>) -> i64 = |s, x| 0 };
            type E<'p, 'q> = ['p, 'q];
            impl T for i64 {};
            T::m(0, 1)
        }
    "#
; FuseExpect::None);

run!(
    default_body_typedef_union_holds,
    refused("could go to more than one member"),
    "/test.gx" => r#"
        let result = {
            trait T { val m: fn(self, x: 'a) -> i64 = |s, x: E<'a, 'b>| 0 };
            type E<'p, 'q> = ['p, 'q];
            impl T for i64 {};
            T::m(0, 1)
        }
    "#
; FuseExpect::None);

run!(
    impl_method_typedef_union_holds,
    refused("could go to more than one member"),
    "/test.gx" => r#"
        let result = {
            trait T { val m: fn(self, x: 'a) -> i64 };
            impl T for i64 { let m = |s, x: E<'a, 'b>| -> i64 0 };
            type E<'p, 'q> = ['p, 'q];
            T::m(0, 1)
        }
    "#
; FuseExpect::None);

run!(
    impl_method_typedef_at_one_variable,
    is(Value::I64(0)),
    "/test.gx" => r#"
        let result = {
            trait T { val m: fn(self, x: 'a) -> i64 };
            impl T for i64 { let m = |s, x: E<'a, 'a>| -> i64 0 };
            type E<'p, 'q> = ['p, 'q];
            T::m(0, 1)
        }
    "#
);

run!(
    trait_method_union_of_written_types,
    is(Value::I64(3)),
    "/test.gx" => r#"
        trait Pick { val pick: fn(self, x: [i64, string], y: 'a) -> 'a };
        type C = Abstract<i64>;
        impl Pick for C { let pick = |c, x, y| y };
        let result = Pick::pick(C(1), 2, 3)
    "#
);

// A method's cell carries its trait's bound beside its own: the variables
// inside its own are judged as an interface val's are, a default's too.
run!(
    method_bound_inside_a_union_bound_must_be_declared,
    refused("type mismatch [i64, f64] does not contain 'b"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'b: ['a, `X]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'a: [i64, f64], 'b: ['a, `X] |s, x: 'b| -> 'b x };
        let result = T::m(1, "s")
    "#
);

run!(
    method_bound_inside_an_array_bound_must_be_declared,
    refused("type mismatch Array<'p: unbound within [i64, f64]> does not contain 'b: unbound within Array<'a: unbound within [i64, string]>"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'b: Array<'a>>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'p: [i64, f64], 'q: Array<'p> |s, x: 'q| -> 'q x };
        let result = T::m(1, ["s"])
    "#
);

run!(
    default_method_bound_inside_a_union_bound_must_be_declared,
    refused("type mismatch [i64, f64] does not contain 'b"),
    "/test.gx" => r#"
        trait T {
            val m: fn<'a: [i64, string], 'b: ['a, `X]>(self, x: 'b) -> 'b =
                'p: [i64, f64], 'q: ['p, `X] |s, x: 'q| -> 'q x
        };
        impl T for i64 {};
        let result = T::m(1, "s")
    "#
);

run!(
    method_declared_bound_inside_a_union_bound_holds,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "s"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'b: ['a, `X]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'p: [i64, string, f64], 'q: ['p, `X] |s, x: 'q| -> 'q x };
        let result = T::m(1, "s")
    "#
);

run!(
    method_bound_of_another_shape_holds,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "s"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'b: ['a, `X]>(self, x: 'b) -> 'b };
        impl T for i64 { let m = 'q: ['p, `Y] |s, x: 'q| -> 'q x };
        let result = T::m(1, "s")
    "#
);

// Defaulted labels (`?#`) are only allowed on direct calls, not on
// functions returned through a trait method's signature (whether optional
// or omitted in the declared function type).
run!(
    method_return_default_optional_label_refused,
    refused("a function with defaulted label ?#d cannot be passed through a function type with optional ?#d: defaults are only allowed on direct calls (wrap the call in a lambda)"),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(?#d: i64, x: i64) -> string, n: i64} };
        impl T for i64 { let mk = |s| {cb: |#d = 1, x: i64| cast<string>(d)$, n: 1} };
        let result = T::mk(1).cb(7)
    "#
    ; FuseExpect::None
);

run!(
    method_return_default_omitted_by_signature_refused,
    refused("a function with defaulted label ?#d cannot be passed where #d is omitted: defaults are only allowed on direct calls (wrap the call in a lambda)"),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> {cb: fn(x: i64) -> string, n: i64} };
        impl T for i64 { let mk = |s| {cb: |#d = 1, x: i64| cast<string>(d)$, n: 1} };
        let result = T::mk(1).cb(7)
    "#
    ; FuseExpect::None
);

run!(
    method_returned_function_default_refused,
    refused("a function with defaulted label ?#d cannot be passed through a function type with optional ?#d: defaults are only allowed on direct calls (wrap the call in a lambda)"),
    "/test.gx" => r#"
        trait T { val mk: fn(self) -> fn(?#d: i64, x: i64) -> string };
        impl T for i64 { let mk = |s| |#d = 1, x: i64| cast<string>(d)$ };
        let result = T::mk(1)(7)
    "#
    ; FuseExpect::None
);

// A method's variable only its bounds name is one type, as a val's
// implementation's is.
run!(
    method_variable_in_two_bounds_is_one_type,
    refused("['a, 'c] is more than one type, where `Singleton` asks for one"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string] + Singleton, 'c: [i64, string] + Singleton, 'b: (i64, 'a), 'd: (i64, 'c)>(self, x: 'b, y: 'd) -> i64 };
        impl T for i64 { let m = 'p: [i64, string] + Singleton, 'q: (Number, 'p), 'r: (Number, 'p) |s, x: 'q, y: 'r| -> i64 0 };
        let result = T::m(1, (1, "s"), (1, 1))
    "#
; FuseExpect::None);

run!(
    method_variable_in_two_bounds_is_its_own_bound,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'c: [i64, string], 'b: (i64, 'a), 'd: (i64, 'c)>(self, x: 'b, y: 'd) -> i64 };
        impl T for i64 { let m = 'p: [i64, string], 'q: (Number, 'p), 'r: (Number, 'p) |s, x: 'q, y: 'r| -> i64 0 };
        let result = T::m(1, (1, "s"), (1, 1))
    "#
);

// A method's cells carry its trait's bounds, so beside a variable of the
// impl's named at two places the trait's own variable is its bound's type
// too, and a function's argument does not hold it.
run!(
    method_variable_in_two_bounds_beside_a_trait_variable_in_an_argument,
    prints("i64:0"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'c: [i64, string], 'b: (i64, 'a), 'd: (i64, 'c), 'e: [i64, string], 'g: fn(x: 'e) -> i64>(self, x: 'b, y: 'd, z: 'g) -> i64 };
        impl T for i64 { let m = 'p: [i64, string], 'q: (Number, 'p), 'r: (Number, 'p) |s, x: 'q, y: 'r, z| -> i64 0 };
        let result = T::m(1, (1, "s"), (1, 1), |x: i64| x)
    "#
; FuseExpect::Jit);

run!(
    method_variables_each_in_one_bound_beside_a_trait_variable_in_an_argument_hold,
    is(Value::I64(0)),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'c: [i64, string], 'b: (i64, 'a), 'd: (i64, 'c), 'e: [i64, string], 'g: fn(x: 'e) -> i64>(self, x: 'b, y: 'd, z: 'g) -> i64 };
        impl T for i64 { let m = 'p: [i64, string], 'o: [i64, string], 'q: (Number, 'p), 'r: (Number, 'o) |s, x: 'q, y: 'r, z| -> i64 0 };
        let result = T::m(1, (1, "s"), (1, 1), |x: i64| x)
    "#
);

// A method's declared variables are the declaration's: its value decides
// none of them. So a variable beside a written member under one
// constructor, ahead of the position that decides it, is the method's own
// variable there, and the written member takes neither.
run!(
    method_variable_beside_a_written_member_ahead_of_its_decider,
    prints(r#"[i64:2, "b"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 { let m = |s, x, y| y };
        let result = (T::m(1, [1], 2), T::m(1, ["a"], "b"))
    "#
);

run!(
    method_variable_beside_a_written_member_written_as_declared,
    prints(r#"[i64:2, "b"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 { let m = |s, x: [Array<'a>, Array<string>], y: 'a| y };
        let result = (T::m(1, [1], 2), T::m(1, ["a"], "b"))
    "#
);

run!(
    method_variable_beside_a_written_member_behind_a_typedef,
    prints("[i64:2, null]"),
    "/test.gx" => r#"
        type P<'p, 'q> = [Array<'p>, Array<'q>];
        type O<'t> = ['t, null];
        trait T { val m: fn(self, x: P<'a, string>, y: O<'a>) -> O<'a> };
        impl T for i64 { let m = |s, x, y| y };
        let result = (T::m(1, [1], 2), T::m(1, ["a"], null))
    "#
);

run!(
    default_method_variable_beside_a_written_member_ahead_of_its_decider,
    prints(r#"[i64:2, "b"]"#),
    "/test.gx" => r#"
        trait T {
            val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a = |s, x, y| y
        };
        impl T for i64 {};
        let result = (T::m(1, [1], 2), T::m(1, ["a"], "b"))
    "#
);

// No other position decides the variable: the method's result holds it.
run!(
    method_variable_beside_a_written_member_alone,
    prints(r#"[[i64:1], ["a"]]"#),
    "/test.gx" => r#"
        trait T {
            val m: fn(self, x: [Array<'a>, Array<string>]) -> [Array<'a>, Array<string>]
        };
        impl T for i64 { let m = |s, x| x };
        let result = (T::m(1, [1]), T::m(1, ["a"]))
    "#
);

// The array goes to the one member that can take it, and the later
// argument widens the variable: the result holds both, and is no `i64`.
run!(
    method_variable_beside_a_written_member_widens_to_its_call,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 { let m = |s, x, y| y };
        let result = T::m(1, [1.5], 2)
    "#
);

run!(
    method_variable_beside_a_written_member_holds_every_argument,
    refused("type mismatch i64 does not contain f64"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 { let m = |s, x, y| y };
        let result: i64 = T::m(1, [1.5], 2)
    "#
);

// A lambda narrower than a declared variable is no value of the
// declaration.
run!(
    method_narrower_than_a_declared_variable_is_refused,
    refused("type mismatch i64 does not contain 'a"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> i64 };
        impl T for i64 { let m = |s, x: i64| 0 };
        let result = T::m(1, 1)
    "#
);

// The impl's head variable is no declared variable of the method: a
// function member written over it is not the declaration's member, where
// the two differ only in those variables.
run!(
    method_head_variable_for_a_declared_one_in_a_function_member_is_refused,
    refused("type mismatch [fn(q: string) -> i64, fn(q: 't: unbound) -> i64] does not contain fn(q: 'a: unbound) -> i64"),
    "/test.gx" => r#"
        trait T {
            val m: fn(self, x: [fn(q: 'a) -> i64, fn(q: string) -> i64], y: 'a) -> 'a
        };
        impl<'t> T for Array<'t> {
            let m = |s, x: [fn(q: 't) -> i64, fn(q: string) -> i64], y| y
        };
        let result = T::m([true], |q: i64| 0, 1)
    "#
);

// A method's own `let` annotation is a `let`'s: its variables are the
// value's to decide, in the order written, so one beside a written member
// ahead of its decider is the written member's, which is not the
// declaration.
run!(
    method_let_annotation_variable_ahead_of_its_decider_holds,
    prints("i64:2"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 {
            let m: fn(self, x: [Array<'c>, Array<string>], y: 'c) -> 'c = |s, x, y| y
        };
        let result = T::m(1, [1], 2)
    "#
);

run!(
    method_let_annotation_variable_after_its_decider_holds,
    is(Value::I64(2)),
    "/test.gx" => r#"
        trait T { val m: fn(self, y: 'a, x: [Array<'a>, Array<string>]) -> 'a };
        impl T for i64 {
            let m: fn(self, y: 'c, x: [Array<'c>, Array<string>]) -> 'c = |s, y, x| y
        };
        let result = T::m(1, 2, [1])
    "#
);

// A method whose value is a block takes the declaration as a lambda does;
// its calls bind at run time.
run!(
    method_variable_beside_a_written_member_in_a_block_value,
    prints(r#"[i64:2, "b"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> 'a };
        impl T for i64 { let m = { let k = 1; |s, x, y| y } };
        let result = (T::m(1, [1], 2), T::m(1, ["a"], "b"))
    "#
    ; FuseExpect::Jit
);

// A recursive method's name is its lambda's own signature while the
// lambda is checked, the declaration's variables its own: it calls itself
// at them, and a body that gives one a type is refused.
run!(
    method_rec_calls_itself_over_the_declared_variable,
    prints(r#"[i64:3, "a"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> 'a };
        impl T for i64 { let rec m = |s, x| select s { 0 => x, n => m(n - 1, x) } };
        let result = (T::m(2, 3), T::m(1, "a"))
    "#
);

run!(
    method_rec_giving_the_declared_variable_a_type_is_refused,
    refused("type mismatch 'a: unbound does not contain i64"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: 'a) -> 'a };
        impl T for i64 { let rec m = |s, x| select s { 0 => 1, n => m(n - 1, x) } };
        let result = T::m(2, "a")
    "#
);

// A method's lambda that asks more of its own variable than the
// declaration promises of what is passed there is refused: the impl is
// held to the declaration with the declaration's variables as constants.
run!(
    method_lambda_bounding_a_declared_member_by_noerror_refused,
    refused("the implementation requires ['a, `X] to be NoError, which the signature's bounds do not say"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: ['a, `X]) -> i64 };
        impl T for i64 { let m = 'q: NoError |s, x: 'q| -> i64 0 };
        let result = T::m(1, error(`E))
    "#
; FuseExpect::None);

// The same lambda under a let annotated with the declaration, or inside a
// block: the let is its annotation, and the value it holds is what must
// be the declared signature.
run!(
    method_annotated_as_declared_over_a_narrower_lambda_refused,
    refused("the implementation requires 'a: NoError, which the signature does not declare"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: ['a, `X]) -> i64 };
        impl T for i64 { let m: fn(self, x: ['a, `X]) -> i64 = 'q: NoError |s, x: 'q| -> i64 0 };
        let result = T::m(1, error(`E))
    "#
; FuseExpect::None);

run!(
    method_block_holding_a_narrower_lambda_refused,
    refused("the implementation requires ['a, `X] to be NoError, which the signature's bounds do not say"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: ['a, `X]) -> i64 };
        impl T for i64 { let m = { let k = 1; 'q: NoError |s, x: 'q| -> i64 0 } };
        let result = T::m(1, error(`E))
    "#
; FuseExpect::None);

run!(
    method_lambda_bounding_a_declared_member_by_one_number_refused,
    refused("the implementation requires [null, 'a] to be OneNumber, which the signature's bounds do not say"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: Number>(self, x: ['a, null]) -> i64 };
        impl T for i64 { let m = 'q: [Number, null] + OneNumber |s, x: 'q| -> i64 0 };
        let v: [i64, f64] = 1;
        let result = T::m(1, v)
    "#
; FuseExpect::None);

run!(
    method_rec_variable_beside_a_written_member_ahead_of_its_decider,
    prints("[i64:0, i64:0]"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: [Array<'a>, Array<string>], y: 'a) -> i64 };
        impl T for i64 {
            let rec m = |s, x, y| select s { 0 => 0, n => m(n - 1, x, y) }
        };
        let result = (T::m(1, [1], 2), T::m(1, ["a"], "b"))
    "#
);

run!(
    method_rec_written_annotation_decides_its_variable,
    is(Value::I64(5)),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 {
            let rec m: fn(self, x: 'b) -> i64 = |s, x| select s { 0 => x, n => m(n - 1, x) + 1 }
        };
        let result = T::m(2, 3)
    "#
);

run!(
    method_rec_annotation_the_value_does_not_fit_is_refused,
    refused("type mismatch fn(self: i64, x: string) -> i64 does not contain fn(s: i64, x: i64) -> i64"),
    "/test.gx" => r#"
        trait T { val m: fn(self, x: i64) -> i64 };
        impl T for i64 {
            let rec m: fn(self, x: string) -> i64 = |s, x| select s { 0 => 0, n => m(n - 1, x) }
        };
        let result = T::m(2, 3)
    "#
);

// A method's positions the declaration fills are the declaration's own
// variables: where it holds the method's type from above (its result, a
// callback's parameter) beside a written member, the value fits the member
// it gives.
run!(
    method_result_variable_beside_a_written_member,
    prints(r#"["x"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = |s| ["x"] };
        let result = T::m(1)
    "#
);

run!(
    default_result_variable_beside_a_written_member,
    prints(r#"["x"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] = |s| ["x"] };
        impl T for i64 {};
        let result = T::m(1)
    "#
);

run!(
    method_result_declared_variable_beside_a_written_member_is_refused,
    refused("does not contain"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = |s| [1] };
        let result = T::m(1)
    "#
);

run!(
    method_result_variable_beside_a_written_member_written,
    prints(r#"["x"]"#),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = |s| -> Array<string> ["x"] };
        let result = T::m(1)
    "#
);

run!(
    method_callback_variable_beside_a_written_member,
    is(Value::I64(7)),
    "/test.gx" => r#"
        trait T { val m: fn(self, k: fn(v: [{a: 'a}, {a: string}]) -> i64, y: 'a) -> i64 };
        impl T for i64 { let m = |s, k, y| k({a: "x"}) };
        let result = T::m(1, |v: [{a: i64}, {a: string}]| 7, 2)
    "#
);

run!(
    method_callback_variable_beside_a_written_member_written,
    is(Value::I64(7)),
    "/test.gx" => r#"
        trait T { val m: fn(self, k: fn(v: [{a: 'a}, {a: string}]) -> i64, y: 'a) -> i64 };
        impl T for i64 { let m = |s, k: fn(v: {a: string}) -> i64, y| k({a: "x"}) };
        let result = T::m(1, |v: [{a: i64}, {a: string}]| 7, 2)
    "#
);

run!(
    method_lambda_written_variable_beside_member_holds,
    prints("[\"x\"]"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = |s| -> [Array<'a>, Array<string>] ["x"] };
        let result = T::m(1)
    "#
    ; FuseExpect::Jit
);

run!(
    method_let_written_variable_beside_member_holds,
    prints("[\"x\"]"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m: fn(self) -> [Array<'c>, Array<string>] = |s| ["x"] };
        let result = T::m(1)
    "#
    ; FuseExpect::Jit
);

run!(
    method_read_of_generic_written_variable_beside_member_holds,
    prints("[\"x\"]"),
    "/test.gx" => r#"
        let g = |s: i64| -> [Array<'a>, Array<string>] ["x"];
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = g };
        let result = T::m(1)
    "#
    ; FuseExpect::Jit
);

run!(
    a_function_passed_where_a_trait_bounds_the_receiver,
    r#"{
  trait T { val m: fn(self) -> i64 };
  impl T for fn(x: i64) -> i64 { let m = |s| s(1) };
  let f = |x: i64| -> i64 x + 1;
  T::m(f)
}"#,
    is(Value::I64(2));
    FuseExpect::Jit
);

run!(
    default_method_label_narrower_than_its_bound_refused,
    refused("'b does not implement V"),
    "/test.gx" => r#"
        trait V {
            val v: fn<'b: [self, null]>(#k: 'b, self) -> i64 = |#k: self, s| 1
        };
        impl V for i64 {};
        let result = V::v(#k: 2, 1)
    "#
; FuseExpect::None);

run!(
    method_value_read_with_a_wider_result_than_declared_refused,
    r#"{
    let f = |s: i64| -> [i64, null] s + 1;
    trait T { val m: fn(self) -> i64 };
    impl T for i64 { let m = f };
    T::m(1)
}"#,
    refused(
        "type mismatch fn(self: i64) -> i64 does not contain fn(s: i64) -> [i64, null]"
    )
);

run!(
    method_value_read_over_a_narrower_self_refused,
    r#"{
    let g = |s: string| -> string "<[s]>";
    trait T { val show: fn(self) -> string };
    impl T for i64 { let show = g };
    T::show(1)
}"#,
    refused(
        "type mismatch fn(self: i64) -> string does not contain fn(s: string) -> string"
    )
);

run!(
    method_value_read_of_a_binding_written_at_another_result_refused,
    r#"{
    let mut h = never();
    trait T { val m: fn(self) -> i64 };
    impl T for i64 { let m = h };
    h <- once(|s: i64| "x");
    T::m(1)
}"#,
    refused("i64 does not contain string")
);

run!(
    impl_method_typedef_union_returned_as_one_member_refused,
    refused("type mismatch 'b does not contain E<'a, 'b>"),
    "/test.gx" => r#"
        let result = {
            trait T { val m: fn(self, x: 'a) -> 'a };
            impl T for i64 { let m = |s, x: E<'a, 'b>| -> 'b x };
            type E<'p, 'q> = ['p, 'q];
            T::m(0, 1)
        }
    "#
; FuseExpect::None);

run!(
    method_variable_in_two_bounds_calling_its_function_argument_at_another_type_refused,
    refused("does not contain 'g: unbound within fn(x: 'e: unbound within [i64, string]) -> i64"),
    "/test.gx" => r#"
        trait T { val m: fn<'a: [i64, string], 'c: [i64, string], 'b: (i64, 'a), 'd: (i64, 'c), 'e: [i64, string], 'g: fn(x: 'e) -> i64>(self, x: 'b, y: 'd, z: 'g) -> i64 };
        impl T for i64 { let m = 'p: [i64, string], 'q: (Number, 'p), 'r: (Number, 'p) |s, x: 'q, y: 'r, z| -> i64 z("s") };
        let result = T::m(1, (1, "s"), (1, 1), |x: i64| x)
    "#
; FuseExpect::None);

run!(
    method_lambda_returning_a_member_the_declaration_does_not_hold_refused,
    refused("type mismatch [Array<string>, Array<'a: unbound>] does not contain Array<i64>"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = |s| -> [Array<'a>, Array<string>] [1] };
        let result = T::m(1)
    "#
    ; FuseExpect::None
);

run!(
    method_let_annotated_returning_a_member_the_declaration_does_not_hold_refused,
    refused("type mismatch [Array<string>, Array<'a: unbound>] does not contain Array<i64>"),
    "/test.gx" => r#"
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m: fn(self) -> [Array<'c>, Array<string>] = |s| [1] };
        let result = T::m(1)
    "#
    ; FuseExpect::None
);

run!(
    method_read_returning_a_member_the_declaration_does_not_hold_refused,
    refused("method m of impl T for i64 does not implement the declared fn(self: i64) -> [Array<string>, Array<'a>]"),
    "/test.gx" => r#"
        let g = |s: i64| -> [Array<i64>, Array<string>] [1];
        trait T { val m: fn(self) -> [Array<'a>, Array<string>] };
        impl T for i64 { let m = g };
        let result = T::m(1)
    "#
    ; FuseExpect::None
);

// A labeled default compiles at every call that leaves its label out, so
// an impl in one would be registered by each: refused at the definition.
run!(
    an_impl_in_a_labeled_default_is_refused,
    "{ let f = |#foo: i64 = { type Tag = Abstract<string>; impl Cast for Tag; 1 }, x| foo; \
       (f(1), f(2)) }",
    refused("impl Cast is in a labeled argument's default")
);

// A constructor trait requires one type constructor; a union of applications
// is refused.
run!(
    a_constructor_trait_call_over_a_union_of_one_constructor_refused,
    "{ let y: [Array<i64>, Array<Array<i64>>] = [[1], [2, 3]]; \
       Collection::fold(y, 0, |acc, x| acc + 1) }",
    refused(
        "[Array<i64>, Array<Array<i64>>] has no implementation of Collection::fold: a constructor trait requires one type constructor"
    )
);

run!(
    a_constructor_trait_call_over_a_union_of_one_constructor_in_a_function_refused,
    "{ let csize = 'c: Collection |c: 'c| Collection::fold( \
         { let y: [Array<i64>, Array<Array<i64>>] = [1]; y }, 0, |acc, x| acc + 1); \
       csize([\"a\", [1]]) }",
    refused(
        "[Array<i64>, Array<Array<i64>>] has no implementation of Collection::fold: a constructor trait requires one type constructor"
    )
);

// Supertraits (`trait Sub: Base`): what implements the trait implements
// each trait named after its `:`, so a variable the trait bounds, and a
// parameter typed by it, is used where the supertrait is asked for.
run!(
    a_trait_stands_for_its_supertraits,
    prints("[i64:4, i64:200]"),
    "/test.gx" => r#"
        trait Base { val f: fn(self) -> i64 };
        trait Sub: Base { val g: fn(self) -> i64 };
        type T = Abstract<i64>;
        impl Sub for T { let g = |s| s.0 + 1 };
        impl Base for T { let f = |s| s.0 };
        let use_base = 'a: Base |x: 'a| Base::f(x);
        let use_sub = 'a: Sub |x: 'a| Base::f(x) + Sub::g(x) + use_base(x);
        let by_param = |x: Sub| Base::f(x) * 100;
        let result = (use_sub(T(1)), by_param(T(2)))
    "#
);

// An implementation stands on one of each supertrait for the same
// target, wherever in the block that one is written.
run!(
    an_impl_needs_its_supertraits_implemented,
    refused("Base is a supertrait of Sub, so the type implements it too; write `impl Base for T`"),
    "/test.gx" => r#"
        trait Base { val f: fn(self) -> i64 };
        trait Sub: Base { val g: fn(self) -> i64 };
        type T = Abstract<i64>;
        impl Sub for T { let g = |s| s.0 + 1 };
        let result = Sub::g(T(1))
    "#
);

run!(
    a_supertrait_is_a_trait_declared_before,
    refused("Nope is no trait in scope; a supertrait is declared before the trait that names it"),
    "/test.gx" => r#"
        trait A: Nope { val f: fn(self) -> i64 };
        let result = 1
    "#
);

// A trait's receiver is a type or a type constructor, and its
// supertraits spell it as it does.
run!(
    supertraits_spell_the_receiver_one_way,
    refused("one of its supertraits takes `self` as a type constructor (`self<'a>`) and another as a type"),
    "/test.gx" => r#"
        trait P { val f: fn(self) -> i64 };
        trait Q: P + Collection {};
        let result = 1
    "#
);

// A trait with no method of its own over a constructor trait is a
// constructor trait: its target names a constructor, a parameter typed
// by it takes an element, and every method of the supertrait is called
// on what it bounds.
run!(
    a_marker_over_a_constructor_trait_is_one,
    prints("[i64:3, i64:6, i64:5, i64:1, i64:1]"),
    "/test.gx" => r#"
        trait Mine: Collection {};
        impl Mine for Array<'_> {};
        impl Mine for List<'_> {};
        impl<'k: Ordered> Mine for Map<'k, '_> {};
        let total = 'c: Mine |c: 'c<i64>| Collection::fold(c, 0, |a, x| a + x);
        let size = |c: Mine| Collection::len(c);
        let result = (total([1, 2]), total([<1, 2, 3>]), total({"a" => 5}), size([1]), size({1 => 1}))
    "#
);

// `CoreCollection` is the three collections the runtime provides, and a
// parameter typed by it holds the element written for it.
run!(
    core_collection_is_array_list_and_map,
    prints("[\"ab\", \"c\", \"x\"]"),
    "/test.gx" => r#"
        let cat = |c: CoreCollection<string>| Collection::fold(c, "", |acc, x| "[acc][x]");
        let result = (cat(["a", "b"]), cat([<"c">]), cat({1 => "x"}))
    "#
);

run!(
    a_trait_typed_parameter_holds_its_written_element,
    refused("type mismatch string does not contain i64"),
    "/test.gx" => r#"
        let f = |c: Collection<string>| 1;
        let result = f([1, 2])
    "#
);

run!(
    a_constructor_trait_takes_one_element,
    refused("Collection is a constructor trait: it takes one type argument, the element"),
    "/test.gx" => r#"
        let f = |c: Collection<string, i64>| 1;
        let result = f(["a"])
    "#
);

run!(
    a_trait_over_a_type_takes_no_argument,
    refused("Show takes no type argument: its `self` is a type, not a constructor"),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        let f = |x: Show<i64>| 1;
        let result = 1
    "#
);

// A sealed trait is implemented by its own package alone, for a type of
// any package: what holds it is a set its author closed.
run!(
    core_collection_is_sealed,
    refused("CoreCollection is sealed, so only its own package (/core) implements it"),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        impl CoreCollection for Bag<'_> {};
        let result = 1
    "#
);

run!(
    a_collection_a_program_defines_is_no_core_collection,
    refused("type mismatch CoreCollection does not contain Bag"),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let size = |c: CoreCollection<i64>| Collection::len(c);
        let result = size(Bag([1]))
    "#
);

// An interface declares a trait's supertraits and seals it, and its
// signatures take a trait-typed parameter with its element.
run!(
    an_interface_declares_supertraits_and_seals,
    prints("[i64:7, i64:2, i64:1, i64:2, \"z\"]"),
    "/test.gx" => r#"
mod m;
let g = |x: m::B| m::A::f(x);
let result = (g(m::mk(7)), m::count(["a", "b"]), m::count([<"a">]), m::first([1, 2], 0), m::first([<"z">], "d"))
"#,
    "/test/m.gxi" => r#"
trait A { val f: fn(self) -> i64 };
#[sealed]
trait B: A {};
type T;
impl A for T;
impl B for T;
val mk: fn(x: i64) -> T;
val count: fn(c: CoreCollection<string>) -> i64;
val first: fn(c: CoreCollection<'a>, d: 'a) -> 'a
"#,
    "/test/m.gx" => r#"
type T = Abstract<i64>;
impl A for T { let f = |s| s.0 };
impl B for T {};
let mk = |x: i64| -> T T(x);
let count = |c| Collection::len(c);
let first = |c, d| Collection::fold(c, d, |acc, x| x)
"#
);

// Sealing is by package, not by module: another module of the trait's
// package implements it.
run!(
    a_sealed_trait_is_implemented_anywhere_in_its_package,
    is(Value::I64(3)),
    "/test.gx" => r#"
mod m;
type U = Abstract<i64>;
impl m::A for U { let f = |s| s.0 };
impl m::B for U {};
let via = |x: m::B| m::A::f(x);
let result = via(U(3))
"#,
    "/test/m.gxi" => r#"
trait A { val f: fn(self) -> i64 };
#[sealed]
trait B: A {};
"#,
    "/test/m.gx" => r#"
let unused = 1
"#
);

run!(
    an_interface_signature_holds_the_element_of_its_trait_parameter,
    refused("type mismatch string does not contain i64"),
    "/test.gx" => r#"
mod m;
let result = m::count([1, 2])
"#,
    "/test/m.gxi" => r#"
val count: fn(c: CoreCollection<string>) -> i64
"#,
    "/test/m.gx" => r#"
let count = |c| Collection::len(c)
"#
);

// A dynamic module is its own trait coherence boundary: it cannot attach
// global core-trait impls to an imported host abstract type unless its
// sig explicitly declares the impl.
run!(
    dynamic_module_cannot_implement_core_trait_for_host_abstract,
    is(Value::Bool(true)),
    "/test.gx" => r#"
type K = Abstract<i64>;
let m = {K(1) => "a", K(2) => "b"};
let s1 = mod d1 dynamic {
    sig { use core; use super::K; val v: i64 };
    source "impl Ord for K { let cmp = |a, b| `Less }; let v = 1"
};
let s2 = mod d2 dynamic {
    sig { use core; use super::K; val v: i64 };
    source "impl Eq for K { let eq = |a, b| false }; let v = 1"
};
let s3 = mod d3 dynamic {
    sig { use core; use super::K; val v: i64 };
    source "impl Display for K { let fmt = |k| \"hijacked\" }; let v = 1"
};
let refused = |s| select s {
    error as e => str::contains(#part: "a dynamic module may only implement a trait it declares", "[e]"),
    null as _ => false
};
let result = refused(s1) && refused(s2) && refused(s3)
    && m{K(2)}$ == "b"
    && K(1) < K(2)
"#
);

// When the host explicitly declares `impl Display for K;` in a dynamic
// module's sig, the loaded body may fulfil it.
run!(
    dynamic_module_may_implement_host_abstract_when_sig_declares_it,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "dyn"),
    "/test.gx" => r#"
type K = Abstract<i64>;
let st = mod d dynamic {
    sig { use core; use super::K; impl Display for K; val v: i64 };
    source "impl Display for K { let fmt = |k| \"dyn\" }; let v = 1"
};
let result = select st {
    error as e => never(dbg(e)),
    null as _ => "[st ~ K(7)]"
}
"#; FuseExpect::None
);

// A dynamic module cannot implement an imported host trait for a host
// type or a built-in type unless its sig declares the impl, but it may
// implement an unsealed host trait for its own abstract type.
run!(
    dynamic_module_host_trait_coherence,
    is(Value::Bool(true)),
    "/test.gx" => r#"
trait Show { val show: fn(self) -> string };
type K = Abstract<i64>;
let s_host = mod d1 dynamic {
    sig { use core; use super::Show; use super::K; val v: i64 };
    source "impl Show for K { let show = |k| \"bad\" }; let v = 1"
};
let s_builtin = mod d2 dynamic {
    sig { use core; use super::Show; val v: i64 };
    source "impl Show for i64 { let show = |x| \"bad\" }; let v = 1"
};
let s_own = mod d3 dynamic {
    sig { use core; use super::Show; val out: string };
    source """
        type Local = Abstract<i64>;
        impl Show for Local { let show = |x| "local:[x.0]" };
        let out = Show::show(Local(9))
    """
};
let s_declared = mod d4 dynamic {
    sig { use core; use super::Show; impl Show for i64; val ok: bool };
    source """impl Show for i64 { let show = |x| "i:[x]" }; let ok = true"""
};
let refused = |s| select s {
    error as e => str::contains(#part: "a dynamic module may only implement a trait it declares", "[e]"),
    null as _ => false
};
let own_ok = select s_own { error as _ => false, null as _ => d3::out == "local:9" };
let decl_ok = select s_declared { error as _ => false, null as _ => Show::show(s_declared ~ 4) == "i:4" };
let result = refused(s_host) && refused(s_builtin) && own_ok && decl_ok
"#
);

// A host's sealed trait cannot be implemented by a dynamic module even
// for the module's own abstract type, unless its sig declares the impl.
run!(
    dynamic_module_sealed_host_trait_coherence,
    is(Value::Bool(true)),
    "/test.gx" => r#"
#[sealed]
trait Secret { val val_of: fn(self) -> i64 };
let s_bad = mod d1 dynamic {
    sig { use core; use super::Secret; val v: i64 };
    source """
        type Local = Abstract<i64>;
        impl Secret for Local { let val_of = |x| x.0 };
        let v = 1
    """
};
let s_ok = mod d2 dynamic {
    sig {
        use core;
        use super::Secret;
        type T;
        impl Secret for T;
        val mk: fn(x: i64) -> T
    };
    source """
        type T = Abstract<i64>;
        impl Secret for T { let val_of = |x| x.0 };
        let mk = |x| T(x)
    """
};
let bad_refused = select s_bad {
    error as e => str::contains(#part: "is sealed and not declared in this dynamic module or its sig", "[e]"),
    null as _ => false
};
let ok_runs = select s_ok {
    error as _ => false,
    null as _ => Secret::val_of(d2::mk(5)) == 5
};
let result = bad_refused && ok_runs
"#
);

// A nested dynamic module's sig cannot grant an impl for a type the outer
// dynamic module does not own.
run!(
    nested_dynamic_module_sig_cannot_grant_host_impl,
    is(Value::Bool(true)),
    "/test.gx" => r#"
type K = Abstract<i64>;
let st = mod outer dynamic {
    sig { use core; use super::K; val v: i64 };
    source """
        let inner_st = mod inner dynamic {
            sig { use core; use super::K; impl Ord for K; val v: i64 };
            source "impl Ord for K { let cmp = |a, b| `Less }; let v = 1"
        };
        let v = 1
    """
};
let result = select st {
    error as e => str::contains(#part: "a dynamic module may only implement a trait it declares", "[e]"),
    null as _ => false
}
"#
);

// A trait or impl inside a labeled argument's default (directly or in a
// module signature) is refused by check and build alike.
run!(
    trait_in_labeled_default_refused,
    refused("is in a labeled argument's default"),
    "/test.gx" => r#"
let f = |#d = { trait Show { val show: fn(self) -> string }; 0 }, x: i64| x;
let result = f(0)
"#; FuseExpect::None
);

run!(
    dynamic_module_trait_in_labeled_default_refused,
    refused("in a module signature inside a labeled argument's default"),
    "/test.gx" => r#"
let f = |#d = {
    let status = mod foo dynamic {
        sig {
            use core;
            trait Show { val show: fn(self) -> string };
            type Counter;
            impl Show for Counter;
            val make: fn(x: i64) -> Counter
        };
        source "/local/dimpl_default_trait"
    };
    0
}, x: i64| x;
let result = f(0)
"#; FuseExpect::None
);

run!(
    dynamic_module_impl_in_labeled_default_refused,
    refused("in a module signature inside a labeled argument's default"),
    "/test.gx" => r#"
trait Show { val show: fn(self) -> string };
let f = |#d = {
    let status = mod foo dynamic {
        sig {
            use core;
            use super::Show;
            type Counter;
            impl Show for Counter
        };
        source "/local/dimpl_default_impl"
    };
    0
}, x: i64| x;
let result = f(0)
"#; FuseExpect::None
);

run!(
    union_trait_dispatch_under_narrowed_dynamic_call,
    prints(r#"["string", "tag"]"#),
    "/test.gx" => r#"
        trait Show { val show: fn(self) -> string };
        impl Show for string { let show = |s| "string" };
        impl Show for `A { let show = |a| "tag" };
        let d = |x: [string, `A]| Show::show(x);
        let wrap = |a: i64| d;
        let result = (wrap(0)("A"), wrap(0)(`A))
    "#;
    FuseExpect::None
);

run!(
    trait_bound_with_ctor_type_args_refused,
    refused("takes no type arguments in a bound"),
    "/test.gx" => r#"
        use core::Collection;
        let f = 'a: Collection<i64> |x: 'a| Collection::len(x);
        let result = f(["not i64"])
    "#;
    FuseExpect::None
);

run!(
    trait_bound_with_hole_type_arg_refused,
    refused("takes no type arguments in a bound"),
    "/test.gx" => r#"
        use core::Collection;
        let f = 'a: Collection<'_> |x: 'a| Collection::len(x);
        let result = f([1])
    "#;
    FuseExpect::None
);

run!(
    trait_bound_with_non_ctor_type_args_refused,
    refused("takes no type arguments"),
    "/test.gx" => r#"
        let f = 'a: Eq<i64> |x: 'a| x;
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    trait_bound_with_forward_trait_type_args_refused,
    refused("takes no type arguments"),
    "/test.gx" => r#"
        let f = 'a: Late<i64> |x: 'a| x;
        trait Late { val g: fn(self) -> i64 };
        impl Late for i64 { let g = |x| x };
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    typedef_trait_bound_with_type_args_refused,
    refused("takes no type arguments in a bound"),
    "/test.gx" => r#"
        use core::Collection;
        type Bad<'a: Collection<i64>> = 'a;
        let result = 1
    "#;
    FuseExpect::None
);

run!(
    trait_arg_synth_quantifier_collision_disambiguated,
    is(Value::I64(11)),
    "/test.gx" => r#"
        mod m;
        let f = |arg1: m::A, _: m::B| m::A::a(arg1);
        let g = |_: m::A, arg0: m::B| m::B::b(arg0);
        let result = m::sig_fn(1, "x") + f(3, "y") + g(2, "z")
    "#,
    "/test/m.gxi" => r#"
        trait A { val a: fn(self) -> i64 };
        trait B { val b: fn(self) -> i64 };
        impl A for i64;
        impl B for string;
        val sig_fn: fn(arg1: A, B) -> i64
    "#,
    "/test/m.gx" => r#"
        impl A for i64 { let a = |x| x };
        impl B for string { let b = |_| 7 };
        let sig_fn = |arg1: A, x: B| A::a(arg1)
    "#;
    FuseExpect::Jit
);

run!(
    trait_arg_synth_quantifier_collision_enforces_second_bound_in_sig,
    refused("does not contain i64"),
    "/test.gx" => r#"
        mod m;
        let result = m::sig_fn(1, 2)
    "#,
    "/test/m.gxi" => r#"
        trait A { val a: fn(self) -> i64 };
        trait B { val b: fn(self) -> i64 };
        impl A for i64;
        impl B for string;
        val sig_fn: fn(arg1: A, B) -> i64
    "#,
    "/test/m.gx" => r#"
        impl A for i64 { let a = |x| x };
        impl B for string { let b = |_| 7 };
        let sig_fn = |arg1: A, x: B| A::a(arg1)
    "#;
    FuseExpect::None
);

run!(
    trait_arg_synth_quantifier_collision_enforces_second_bound_in_lambda,
    refused("B does not contain i64"),
    "/test.gx" => r#"
        trait A { val a: fn(self) -> i64 };
        trait B { val b: fn(self) -> i64 };
        impl A for i64 { let a = |x| x };
        impl B for string { let b = |_| 7 };
        let f = |arg1: A, _: B| A::a(arg1);
        let result = f(1, 2)
    "#;
    FuseExpect::None
);

// Constructor trait methods forbid defaulted labels (`?#`), locate self by
// positional offset after required labels, and push Pending::Raise.
run!(
    constructor_trait_defaulted_label_refused,
    refused("trait method tag cannot have defaulted label ?#prefix: trait methods do not support defaulted labels (use a required label `#prefix`)"),
    "/test.gx" => r#"
        trait Tag { val tag: fn(?#prefix: string, self<'a>) -> string };
        impl Tag for Array<'_> { let tag = |#prefix = "arr", xs| "[prefix]:[array::len(xs)]" };
        let result = "[Tag::tag([1, 2])] [Tag::tag(#prefix: "x", [1, 2, 3])]"
    "#;
    FuseExpect::None
);

run!(
    constructor_trait_required_label_with_extra_positional,
    prints("[i64:18, i64:23]"),
    "/test.gx" => r#"
        trait Shift { val shift: fn(#by: i64, self<'a>, extra: i64) -> i64 };
        impl Shift for Array<'_> { let shift = |#by, xs, extra| array::len(xs) + by + extra };
        let result = (Shift::shift(#by: 10, [1, 2, 3], 5), Shift::shift(#by: 20, [1, 2], 1))
    "#
);

async fn constructor_trait_unhandled_throws_warns(mode: Mode) -> Result<()> {
    use arcstr::literal;
    use graphix_compiler::CFlag;
    use graphix_package_core::testing::{TestCtx, config};
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::WarnUnhandled | CFlag::WarningsAreErrors),
    )
    .await?;
    let res = ctx
        .rt
        .compile(literal!(
            r#"{
                trait Fallible { val run: fn(self<'a>) -> i64 throws Error<ErrChain<`Boom>> };
                impl Fallible for Array<'_> { let run = |xs| error(`Boom)? };
                Fallible::run([1])
            }"#
        ))
        .await;
    ctx.shutdown().await;
    let err =
        res.expect_err("expected unhandled throws warning on constructor trait call");
    let msg = format!("{err:#}");
    assert!(msg.contains("will not be caught"), "unexpected error: {msg}");
    Ok(())
}

modes!(constructor_trait_unhandled_throws_warns);

// nc-03: Orphan-rule and dynamic-module coherence checks follow aliases to
// canonical defining scope (with built-ins owned by /core).
run!(
    orphan_constructor_trait_alias_to_builtin_array_in_dyn_mod_refused,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("a dynamic module may only implement")),
    "/test.gx" => r#"
        trait Functor { val fmap: fn(self<'a>, f: fn('a) -> 'b) -> self<'b> };
        let status = mod d dynamic {
            sig { use core; use array; use super::Functor; val x: i64 };
            source "type MyArr<'a> = Array<'a>; impl Functor for MyArr<'_> { let fmap = |xs, f| array::map(xs, f) }; let x = 1"
        };
        let result = select status {
            error as e => "[e]",
            null as _ => "loaded"
        }
    "#;
    FuseExpect::Jit
);

run!(
    orphan_constructor_trait_alias_to_foreign_abstract_in_dyn_mod_refused,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("a dynamic module may only implement")),
    "/test.gx" => r#"
        type OuterBox<'a> = Abstract<Array<'a>>;
        trait Functor { val fmap: fn(self<'a>, f: fn('a) -> 'b) -> self<'b> };
        let status = mod d dynamic {
            sig { use core; use super::OuterBox; use super::Functor; val x: i64 };
            source "type LocalBox<'a> = OuterBox<'a>; impl Functor for LocalBox<'_> { let fmap = |b, f| never() }; let x = 1"
        };
        let result = select status {
            error as e => "[e]",
            null as _ => "loaded"
        }
    "#;
    FuseExpect::Jit
);

run!(
    orphan_non_hole_trait_alias_to_rust_abstract_refused,
    refused("an abstract type's implementation must live in the type's package"),
    "/test.gx" => r#"
        type LocalProc = sys::process::Proc;
        impl sys::io::Close for LocalProc { let close = |p| Ok(null) };
        let result = 0
    "#;
    FuseExpect::None
);

// nc-04: Multi-hop alias resolution across check_target, Impl::compile,
// check_core_self_recursion, coretraits::impls_on, and parameterized Cast rep.
run!(
    two_hop_alias_to_union_impl_target_refused,
    refused("a union is never an implementation target"),
    "/test.gx" => r#"
        trait T { val f: fn(self) -> i64 };
        type A = [i64, string];
        type B = A;
        impl T for B { let f = |x| 1 };
        let result = 0
    "#;
    FuseExpect::None
);

run!(
    two_hop_alias_to_any_impl_target_refused,
    refused("not an implementation target"),
    "/test.gx" => r#"
        trait T { val f: fn(self) -> i64 };
        type A = Any;
        type B = A;
        impl T for B { let f = |x| 1 };
        let result = 0
    "#;
    FuseExpect::None
);

run!(
    two_hop_alias_to_trait_impl_target_refused,
    refused("a trait is not an implementation target"),
    "/test.gx" => r#"
        trait U { val u: fn(self) -> i64 };
        trait T { val f: fn(self) -> i64 };
        type A = U;
        type B = A;
        impl T for B { let f = |x| 1 };
        let result = 0
    "#;
    FuseExpect::None
);

run!(
    two_hop_alias_to_local_abstract_cast_and_eq_work,
    prints("[i64:42, true, false]"),
    "/test.gx" => r#"
        type W = Abstract<i64>;
        type A = W;
        type B = A;
        impl Cast for B {};
        impl Eq for B { let eq = |x, y| x.0 % 10 == y.0 % 10 };
        let result = (cast<i64>(W(42))$, W(12) == W(22), W(12) == W(23))
    "#
);

run!(
    two_hop_alias_core_trait_self_recursion_refused,
    refused("recurses forever"),
    "/test.gx" => r#"
        type W = Abstract<i64>;
        type A = W;
        type B = A;
        impl Eq for B { let eq = |x, y| x == y };
        let result = W(1) == W(1)
    "#;
    FuseExpect::None
);

run!(
    cast_impl_for_parameterized_abstract_holding_fn_refused,
    refused("its representation holds a function or a reference"),
    "/test.gx" => r#"
        type Box<'a> = Abstract<'a>;
        impl Cast for Box<fn(i64) -> i64> {};
        let result = 0
    "#;
    FuseExpect::None
);

run!(
    trait_impl_method_write_refused,
    refused("cannot write `get`: impl methods are immutable"),
    "/test.gx" => r#"
        trait T {
            val get: fn(self) -> i64;
            val swap: fn(self, trig: i64) -> null
        };
        impl T for i64 {
            let get = |x| x + 1;
            let swap = |x, trig| { get <- trig ~ (|y| y + 100); null }
        };
        let mut n = 0;
        n <- select n { k if k < 4 => k + 1, _ => never() };
        let trig = select n { 2 => 1, _ => never() };
        let _ = T::swap(0, trig);
        let v = T::get(n);
        let result = select n { 4 => v, _ => never() }
    "#
; FuseExpect::None);

// Bonus parser bug: `type K<'a, 'b> = fn(?#x: 'a = 'b) -> i64` preserves `'b`.
run!(
    typedef_fn_optional_label_distinct_tvar_default_accepted,
    is(Value::I64(2)),
    "/test.gx" => r#"
        type K<'a, 'b> = fn(?#x: 'a = 'b) -> i64;
        let g = |#x = 0| select x { i64 as n => n, string as s => str::len(s) };
        let f: K<[i64, string], i64> = g;
        let result = f() + f(#x: "hi")
    "#
);

run!(
    typedef_fn_optional_label_distinct_tvar_default_checked,
    refused("does not contain"),
    "/test.gx" => r#"
        type K<'a, 'b> = fn(?#x: 'a = 'b) -> i64;
        let g = |#x = 0| select x { i64 as n => n, string as s => str::len(s) };
        let f: K<[i64, string], string> = g;
        let result = f()
    "#;
    FuseExpect::None
);

// Impl and trait-default lambdas share `annotate_val_lambda` semantics:
// partially annotated lambdas naming their own variable or widening a
// reused variable, bound-only quantifiers, and block-tail lambdas all
// check against the declared method signature.
run!(
    trait_impl_and_default_lambda_shapes_check,
    prints(r#"["hi", i64:2, i64:0, i64:4, "ok", i64:3, i64:0, i64:15]"#),
    "/test.gx" => r#"
        trait Foo { val id: fn(self, x: 'a) -> 'a };
        impl Foo for i64 { let id = |s, x: 'b| x };

        trait Widen { val m: fn<'a: Number>(self, x: 'a) -> 'a };
        impl Widen for i64 {
            let m = 'a: [Number, string] |s, x: 'a| {
                let _ = select x { string as _ => 0, Number as _ => 1 };
                x
            }
        };

        trait BoundOnly { val b: fn<'a: Number + Singleton, 'b: Array<'a>>(self, x: 'b) -> i64 };
        impl BoundOnly for i64 {
            let b = |s, x| { let g = |y: 'a| y + y; let _ = g(x[0]$); 0 }
        };

        trait BlockTail { val u: fn(self, x: [i64, null]) -> i64 };
        impl BlockTail for i64 { let u = { let k = 1; |s, x| s + x$ + k } };

        trait DefAll {
            val id: fn(self, x: 'a) -> 'a = |s, x: 'b| x;
            val w: fn<'a: Number>(self, x: 'a) -> 'a = 'a: [Number, string] |s, x: 'a| {
                let _ = select x { string as _ => 0, Number as _ => 1 };
                x
            };
            val b: fn<'a: Number + Singleton, 'b: Array<'a>>(self, x: 'b) -> i64 = |s, x| {
                let g = |y: 'a| y + y;
                let _ = g(x[0]$);
                0
            };
            val bt: fn(self, x: [i64, null]) -> i64 = { let k = 10; |s, x| x$ + k }
        };
        impl DefAll for string {};

        let result = (
            Foo::id(1, "hi"),
            Widen::m(1, 2),
            BoundOnly::b(1, [2]),
            BlockTail::u(1, 2),
            DefAll::id("a", "ok"),
            DefAll::w("a", 3),
            DefAll::b("a", [4]),
            DefAll::bt("a", 5)
        )
    "#
);

// `self` is allowed as a connect target (`self <- ...` and `*self <- ...`).
run!(
    trait_method_self_connect_target,
    is(Value::I64(15)),
    "/test.gx" => r#"
        trait Inc { val inc: fn(self, n: i64) -> null };
        impl Inc for &mut i64 {
            let inc = |self, n| { *self <- n ~ (*self + n); null }
        };
        let mut x = 10;
        let _ = Inc::inc(&mut x, 5);
        let result = select x { 15 => x, _ => never() }
    "#
);

// Interface declaration order: `val` before `trait`, subtrait before/after
// supertrait, and `.gx` `impl` before `let`.
run!(
    interface_val_before_trait_and_impl_before_let,
    is(Value::I64(42)),
    "/test.gx" => r#"
        mod m;
        let result = m::f(20) + m::Sub::g(20) + (select m::SubEq::same(1, 1) { true => 2, false => 0 })
    "#,
    "/test/m.gxi" => r#"
        val f: fn(x: i64) -> i64;
        trait Base { val b: fn(self) -> i64 };
        trait Sub: Base { val g: fn(self) -> i64 };
        trait SubEq: Eq { val same: fn(self, other: self) -> bool };
        impl Base for i64;
        impl Sub for i64;
        impl SubEq for i64;
    "#,
    "/test/m.gx" => r#"
        impl Base for i64 { let b = |self| self };
        impl Sub for i64 { let g = |self| Base::b(self) };
        impl SubEq for i64 { let same = |self, other| self == other };
        let f = |x: i64| Base::b(x)
    "#
);

// List and interface trait declarations reserve their names against outer and
// core traits for `use`, qualified calls, and `impl`.
run!(
    use_through_list_trait_shadows_outer_and_core_traits,
    r#"{
        trait Show { val count: fn(self) -> i64 };
        impl Show for i64 { let count = |s| 1 };
        let a = {
            trait Show { val count: fn(self) -> i64 };
            impl Show for i64 { let count = |s| 99 };
            use Show::count;
            use Show as S;
            (count(1), S::count(1), Show::count(1))
        };
        let b = {
            trait Display { val show: fn(self) -> string };
            impl Display for i64 { let show = |x| "mine [x]" };
            use Display::show;
            show(1)
        };
        let c = {
            trait Collection { val total: fn(self) -> i64 };
            impl Collection for i64 { let total = |s| 77 };
            use Collection as C;
            C::total(1)
        };
        let d = {
            trait Eq { val eq: fn(self, other: self) -> string };
            impl Eq for i64 { let eq = |x, y| "mine" };
            use Eq::eq;
            eq(1, 1)
        };
        (a, b, c, d)
    }"#,
    prints(r#"[[i64:99, i64:99, i64:99], "mine 1", i64:77, "mine"]"#);
    FuseExpect::Jit
);

run!(
    interface_use_of_core_named_trait_binds_own_trait,
    is(Value::I64(99)),
    "/test.gx" => r#"
        mod kd;
        let result = kd::g(1)
    "#,
    "/test/kd.gxi" => r#"
        trait Collection { val total: fn(self) -> i64 };
        use Collection as C;
        impl Collection for i64;
        val g: fn<'a: C>(x: 'a) -> i64
    "#,
    "/test/kd.gx" => r#"
        impl Collection for i64 { let total = |s| 99 };
        let g = |x| Collection::total(x)
    "#;
    FuseExpect::Jit
);

run!(
    call_above_list_trait_refused_even_with_outer_trait,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "outer" };
        {
            let v = Show::show(1);
            trait Show { val show: fn(self) -> i64 };
            impl Show for i64 { let show = |s| 100 };
            (v, Show::show(1))
        }
    }"#,
    refused("Show names the trait a later statement");
    FuseExpect::None
);

run!(
    impl_above_list_trait_refused_even_with_outer_trait,
    r#"{
        trait A { val m: fn(self) -> string };
        {
            impl A for i64 { let m = |s| "outer A" };
            trait A { val m: fn(self) -> i64 };
            impl A for i64 { let m = |s| 7 };
            A::m(1)
        }
    }"#,
    refused("A names the trait a later statement");
    FuseExpect::None
);

run!(
    use_method_above_list_trait_refused_even_with_outer_trait,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "outer" };
        {
            use Show::show;
            trait Show { val show: fn(self) -> i64 };
            impl Show for i64 { let show = |s| 100 };
            show(1)
        }
    }"#,
    refused("Show names the trait a later statement");
    FuseExpect::None
);

run!(
    use_alias_above_list_trait_refused_even_with_outer_trait,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |s| "outer" };
        {
            use Show as S;
            trait Show { val show: fn(self) -> i64 };
            impl Show for i64 { let show = |s| 100 };
            S::show(1)
        }
    }"#,
    refused("Show names the trait a later statement");
    FuseExpect::None
);

run!(
    read_through_alias_above_list_trait_refused,
    r#"{
        trait S { val show: fn(self) -> string };
        impl S for i64 { let show = |s| "outer" };
        {
            let v = S::show(1);
            trait Show { val show: fn(self) -> i64 };
            impl Show for i64 { let show = |s| 100 };
            use Show as S;
            v
        }
    }"#,
    refused("imports from a declaration later");
    FuseExpect::None
);

run!(
    pure_core_methods_calling_collection_and_array_wrappers,
    r#"{
        type T = Abstract<Array<i64>>;
        impl Display for T {
            let fmt = |t| "n=[Collection::len(t.0)],s=[Collection::sum(t.0)],e=[Collection::is_empty(t.0)],a=[array::sum(t.0)]"
        };
        impl Eq for T {
            let eq = |a, b| Collection::sum(a.0) == Collection::sum(b.0)
        };
        impl Ord for T {
            let cmp = |a, b| Ord::cmp(array::max(a.0), array::max(b.0))
        };
        let x = T([1, 2]);
        let y = T([3]);
        ("[x]", x == y, x < y)
    }"#,
    prints(r#"["n=2,s=3,e=false,a=3", true, true]"#);
    FuseExpect::Jit
);

run!(
    pure_core_display_calling_trait_on_open_expr,
    r#"{
        trait Score { val score: fn(self) -> i64 };
        impl Score for i64 { let score = |x| x * 2 };
        type T = Abstract<i64>;
        impl Display for T { let fmt = |t| "s=[Score::score(t.0 + 1)]" };
        "[T(4)]"
    }"#,
    is(Value::String("s=10".into()));
    FuseExpect::Jit
);

run!(
    pure_core_display_calling_impure_trait_on_open_expr_refused,
    r#"{
        trait Score { val score: fn(self) -> i64 };
        impl Score for i64 { let score = |x| count(x) };
        type T = Abstract<i64>;
        impl Display for T { let fmt = |t| "s=[Score::score(t.0 + 1)]" };
        "[T(4)]"
    }"#,
    refused("method fmt of trait Display requires #[pure]: this function is not a pure function");
    FuseExpect::None
);

run!(
    uncalled_pure_lambda_calling_collection_and_array_wrappers,
    r#"{
        let s1 = #[pure] |a: Array<i64>| Collection::len(a);
        let s2 = #[pure] |a: Array<i64>| Collection::sum(a);
        let s3 = #[pure] |a: Array<i64>| array::max(a);
        1
    }"#,
    is(Value::I64(1))
);

run!(
    uncalled_pure_lambda_calling_impure_collection_callback_refused,
    r#"{
        let s = #[pure] |a: Array<i64>| Collection::fold(a, 0, |acc, x| acc + count(x));
        1
    }"#,
    refused("#[pure]: this function is not a pure function");
    FuseExpect::None;
    build_only
);

run!(
    pure_and_sync_def_assertions_over_wrapper_open_arg_and_default,
    r#"{
        let app = |f, x: i64| f(x);
        let app_def = |#f = |v: i64| v, x: i64| f(x);
        let s1 = #[pure] |a: Array<i64>| array::max(a);
        let s2 = #[sync] |a: Array<i64>| array::max(a);
        let s3 = #[pure] |t: i64| app(|v| v, t + 1);
        let s4 = #[pure] |t: i64| app_def(t);
        (s1([1, 3])$, s2([2, 4])$, s3(5), s4(7))
    }"#,
    prints("[i64:3, i64:4, i64:6, i64:7]")
);

run!(
    async_def_assertion_refuses_pure_wrapper_call,
    r#"{
        let s = #[async] |a: Array<i64>| array::max(a);
        s([1])
    }"#,
    refused("#[async]: this function is sync");
    FuseExpect::None;
    build_only
);

run!(
    pure_def_assertion_refuses_impure_omitted_fn_default,
    r#"{
        let app_def = |#f = |v: i64| count(v), x: i64| f(x);
        let s = #[pure] |t: i64| app_def(t);
        s(1)
    }"#,
    refused("#[pure]: this function is not a pure function");
    FuseExpect::None;
    build_only
);

run!(
    ord_cmp_runs_once_for_recursive_abstract_list,
    r#"{
        type L = Abstract<[`Nil, `Cons(i64, L)]>;
        impl Ord for L {
            let cmp = |a, b| select (a.0, b.0) {
                (`Nil, `Nil) => `Equal,
                (`Nil, _) => `Less,
                (_, `Nil) => `Greater,
                (`Cons(x, xs), `Cons(y, ys)) => select Ord::cmp(x, y) {
                    `Equal => Ord::cmp(xs, ys),
                    o => o
                }
            }
        };
        let mk = |n: i64| -> L array::fold(array::init(n, |i| i), L(`Nil), |acc, i| L(`Cons(i, acc)));
        let a = mk(24);
        let b = mk(24);
        let c = mk(23);
        (Ord::cmp(a, b), Ord::cmp(c, a), array::len(array::sort([a, b])))
    }"#,
    prints(r#"["Equal", "Less", i64:2]"#);
    FuseExpect::Jit
);

run!(
    core_trait_capture_below_use_eq_refused,
    r#"{
        type P = Abstract<i64>;
        let r = P(1) == P(2);
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_use_ord_refused,
    r#"{
        type P = Abstract<string>;
        let m = {P("low") => 1, P("high") => 2};
        let rank = {"low" => 0, "high" => 2};
        impl Ord for P { let cmp = |x, y| Ord::cmp(rank{x.0}$, rank{y.0}$) };
        map::len(m)
    }"#,
    refused("captures `rank`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_use_display_refused,
    r#"{
        type P = Abstract<i64>;
        let r = "[P(1)]";
        let pre = "P:";
        impl Display for P { let fmt = |x| "[pre][x.0]" };
        r
    }"#,
    refused("captures `pre`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_use_cast_refused,
    r#"{
        type P = Abstract<i64>;
        let r = json::write_str(P(1));
        let scale = 10;
        impl Cast for P { let to_value = |x| x.0 * scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_use_via_helper_refused,
    r#"{
        type P = Abstract<i64>;
        let r = P(1) == P(2);
        let scale = 10;
        let helper = |x: i64| x % scale;
        impl Eq for P { let eq = |x, y| helper(x.0) == helper(y.0) };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_inline_lambda_call_refused,
    r#"{
        type P = Abstract<i64>;
        let r = (|| P(1) == P(2))();
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_hof_inline_callback_refused,
    r#"{
        type P = Abstract<i64>;
        let r = array::map([1], |_| P(1) == P(2));
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_hof_named_callback_refused,
    r#"{
        type P = Abstract<i64>;
        let check = |_| P(1) == P(2);
        let r = array::map([1], check);
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_submodule_use_refused,
    refused("captures `scale`"),
    "/test.gx" => r#"
        mod p;
        let result = p::sub::r
    "#,
    "/test/p.gxi" => r#"
        type P;
        impl Eq for P;
        val mk: fn(x: i64) -> P;
        mod sub;
    "#,
    "/test/p.gx" => r#"
        type P = Abstract<i64>;
        let mk = |x| P(x);
        mod sub;
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale }
    "#,
    "/test/p/sub.gx" => r#"
        use super::{mk};
        let r = mk(1) == mk(2)
    "#
);

run!(
    core_trait_capture_above_use_allowed,
    r#"{
        type P = Abstract<i64>;
        let scale = 10;
        let pre = "P:";
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        impl Display for P { let fmt = |x| "[pre][x.0]" };
        impl Cast for P { let to_value = |x| x.0 * scale };
        (P(1) == P(2), P(1) == P(11), "[P(1)]", json::write_str(P(1))$)
    }"#,
    prints(r#"[false, true, "P:1", "{\"P\":10}"]"#);
    FuseExpect::None
);

run!(
    dynamic_module_undeclared_core_impl_for_sig_type_refused,
    r#"{
        let st = mod d dynamic {
            sig { use core; type C; val mk: fn(x: i64) -> C };
            source r"type C = Abstract<i64>; impl Cast for C { let to_value = |c: C| c.0 * 10 }; let mk = |x| C(x)"
        };
        select st {
            error as e => select e.0 { `DynamicLoadError(msg) => msg },
            null as _ => never()
        }
    }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("add `impl Cast for C;` to `sig`"))
);

run!(
    dynamic_module_sig_type_without_cast_names_interface_not_rust,
    r#"{
        let sd = mod d dynamic {
            sig { use core; type C; val mk: fn(x: i64) -> C };
            source never()
        };
        sd ~ json::write_str(d::mk(1))$
    }"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let s = format!("{e:#}");
        s.contains("declare `impl Cast for C;` in module") && !s.contains("Rust type")
    });
    FuseExpect::None
);

run!(
    constructor_trait_non_abstract_outside_package_refused,
    r#"{
        type Opt<'a> = [`Some('a), `None];
        impl Collection for Opt<'_> {
            let fold = |o, init, f| select o { `Some(x) => f(init, x), `None => init };
            let filter_map = |o, f| select o { `Some(x) => select f(x) { null as _ => `None, `Keep(y) => `Some(y) }, `None => `None };
            let flat_map = |o, f| select o { `Some(x) => f(x), `None => `None }
        };
        1
    }"#,
    refused("only the trait's own package (/core) may implement it for a non-abstract type");
    FuseExpect::None
);

run!(
    constructor_trait_abstract_outside_package_allowed,
    r#"{
        type Opt<'a> = Abstract<[`Some('a), `None]>;
        impl Collection for Opt<'_> {
            let fold = |o, init, f| select o.0 { `Some(x) => f(init, x), `None => init };
            let filter_map = |o, f| select o.0 {
                `Some(x) => select f(x) { null as _ => Opt(`None), `Keep(y) => Opt(`Some(y)) },
                `None => Opt(`None)
            };
            let flat_map = |o, f| select o.0 { `Some(x) => f(x), `None => Opt(`None) }
        };
        Collection::fold(Opt(`Some(4)), 10, |acc, x| acc + x)
    }"#,
    is(Value::I64(14))
);

// Mixed instantiations of a parametric abstract type with `Eq`/`Ord` meet
// under `Any` and unions through the single impl at the union of parameters:
// `==` stays transitive, `array::dedup` agrees with `==`, `<` has no cycles,
// `array::sort` orders by `Ord`, and maps find every inserted key.
run!(
    core_eq_and_ord_mixed_instantiations_under_any,
    r#"{
        type Id<'a> = Abstract<i64>;
        impl<'a> Eq for Id<'a> {
            let eq = |a, b| a.0 % 10 == b.0 % 10;
            let hash = |a| a.0 % 10
        };
        let u_id: Id<`User> = Id(5);
        let u2_id: Id<`User> = Id(15);
        let o_id: Id<`Order> = Id(5);
        let u: Any = u_id;
        let u2: Any = u2_id;
        let o: Any = o_id;

        type Job<'a> = Abstract<{pri: i64, body: ['a, null]}>;
        impl<'a> Ord for Job<'a> {
            let cmp = |a, b| select a.0.pri {
                p if p < b.0.pri => `Greater,
                p if p > b.0.pri => `Less,
                _ => `Equal
            }
        };
        type Mail = Job<string>;
        type Count = Job<i64>;
        let mail = |p: i64| -> Mail Job({pri: p, body: null});
        let count_ = |p: i64| -> Count Job({pri: p, body: null});
        let a: Any = count_(1);
        let b: Any = mail(2);
        let c: Any = count_(3);
        let d: Any = mail(4);
        let sorted = array::map(
            array::sort([a, b, c, d]),
            |v: Any| select v { Mail as j => j.0.pri, Count as j => j.0.pri, _ => -1 }
        );
        let many: Array<[Mail, Count]> = array::init(200, |n| -> [Mail, Count] select n % 2 {
            0 => count_((n * 7919) % 211),
            _ => mail((n * 7919) % 211)
        });
        let m: Map<[Mail, Count], i64> = array::fold(many, {}, |m, j| map::insert(m, j, 1));
        let missing = array::len(array::filter(many, |j| is_err(m{j})));
        (
            u2 == u,
            u == o,
            u2 == o,
            array::len(array::dedup([u2, u, o])),
            sorted,
            a < b && b < c && c < a,
            missing
        )
    }"#,
    prints("[true, true, true, i64:1, [i64:4, i64:3, i64:2, i64:1], false, i64:0]")
);

async fn late_ord_in_later_input_warns_about_existing_maps(mode: Mode) -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let _e1 = ctx.rt.compile(literal!("type K = Abstract<string>")).await?;
    let _e2 = ctx.rt.compile(literal!(r#"let m = {K("a") => 1, K("b") => 2}"#)).await?;
    let err = ctx
        .rt
        .compile(literal!("impl Ord for K { let cmp = |a, b| Ord::cmp(b.0, a.0) }"))
        .await
        .expect_err("expected late Ord warning under WarningsAreErrors");
    let msg = format!("{err:#}");
    assert!(
        msg.contains("must be rebuilt"),
        "expected late Ord warning mentioning map rebuild, got: {msg}"
    );
    ctx.shutdown().await;
    Ok(())
}

modes!(late_ord_in_later_input_warns_about_existing_maps);

async fn reloaded_ord_in_dynamic_module_warns_about_existing_maps(
    mode: Mode,
) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let compiled = ctx
        .rt
        .compile(literal!(
            r#"{
                let mut src = r"type W = Abstract<i64>; impl Ord for W { let cmp = |a, b| Ord::cmp(a.0, b.0) }; let mk = |x| W(x)";
                let st = mod foo dynamic {
                    sig { use core; type W; impl Ord for W; val mk: fn(x: i64) -> W };
                    source src
                };
                src <- once(st) ~ r"type W = Abstract<i64>; impl Ord for W { let cmp = |a, b| Ord::cmp(b.0, a.0) }; let mk = |x| W(x)";
                select st {
                    error as e => select e.0 { `DynamicLoadError(msg) => msg },
                    null as _ => never()
                }
            }"#
        ))
        .await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut val = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let graphix_compiler::rt::GXEvent::Updated(id, v) = e
                && id == eid
            {
                val = Some(v);
            }
        }
    }
    ctx.shutdown().await;
    match val {
        Some(Value::String(s)) if s.contains("must be rebuilt") => Ok(()),
        other => anyhow::bail!("expected reload Ord rebuild warning, got {other:?}"),
    }
}

modes!(reloaded_ord_in_dynamic_module_warns_about_existing_maps);

// Reloading a dynamic module whose `sig`-declared `Ord` method text is
// unchanged must not emit the map-rebuild warning, even under WarningsAreErrors.
async fn reloaded_unchanged_ord_in_dynamic_module_does_not_warn(
    mode: Mode,
) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let compiled = ctx
        .rt
        .compile(literal!(
            r#"{
                let body = |n: i64| "type K = Abstract<string>; let mk = |s| K(s); impl Ord for K { let cmp = |a, b| Ord::cmp(b.0, a.0) }; let x = [n]";
                let mut src = body(1);
                let st = mod d dynamic {
                    sig { use core; type K; impl Ord for K; val mk: fn(s: string) -> K; val x: i64 };
                    source src
                };
                src <- once(st) ~ body(2);
                select st {
                    null as _ => d::x,
                    error as _ => -1
                }
            }"#
        ))
        .await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut last = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let graphix_compiler::rt::GXEvent::Updated(id, v) = e
                && id == eid
            {
                last = Some(v);
            }
        }
    }
    ctx.shutdown().await;
    match last {
        Some(Value::I64(2)) => Ok(()),
        other => anyhow::bail!("expected clean reload Value::I64(2), got {other:?}"),
    }
}

modes!(reloaded_unchanged_ord_in_dynamic_module_does_not_warn);

// D100(a): specialized, repeated-param, extra-bound, and non-union-closed
// bounds on `Eq`/`Ord` for parametric abstract types are refused; union-closed
// bounds declared on the abstract type itself are accepted.
run!(
    d100_eq_repeated_param_refused,
    r#"{
        type Pair<'a, 'b> = Abstract<('a, 'b)>;
        impl<'a> Eq for Pair<'a, 'a> { let eq = |a, b| true };
        Pair((1, 2)) == Pair((3, 4))
    }"#,
    refused("with no specialization");
    FuseExpect::None
);

run!(
    d100_eq_specialized_alias_refused,
    r#"{
        type Box<'a> = Abstract<'a>;
        type IntBox = Box<i64>;
        impl Eq for IntBox { let eq = |a, b| a.0 == b.0 };
        Box(1) == Box(1)
    }"#,
    refused("with no specialization");
    FuseExpect::None
);

run!(
    d100_eq_extra_bound_beyond_type_refused,
    r#"{
        type Box<'a> = Abstract<'a>;
        impl<'a: Ordered> Ord for Box<'a> {
            let cmp = |a, b| select a.0 < b.0 {
                true => `Less,
                false => select a.0 > b.0 { true => `Greater, false => `Equal }
            }
        };
        Box(1) < Box(2)
    }"#,
    refused("adds bound `Ordered` beyond what `Box` declares");
    FuseExpect::None
);

run!(
    d100_eq_extra_cross_param_bound_refused,
    r#"{
        type Pair<'a, 'b> = Abstract<('a, 'b)>;
        impl<'a, 'b: ['a, null]> Eq for Pair<'a, 'b> { let eq = |x, y| true };
        Pair((1, 1)) == Pair((2, 2))
    }"#,
    refused("adds bound");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_singleton_refused,
    r#"{
        type Box<'a: Singleton> = Abstract<'a>;
        impl<'a: Singleton> Eq for Box<'a> { let eq = |a, b| true };
        Box(1) == Box(2)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_function_refused,
    r#"{
        type Box<'a: Function> = Abstract<'a>;
        impl<'a: Function> Eq for Box<'a> { let eq = |a, b| true };
        Box(|x: i64| x) == Box(|x: i64| x)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_jsondata_refused,
    r#"{
        type Box<'a: JsonData> = Abstract<'a>;
        impl<'a: JsonData> Eq for Box<'a> { let eq = |a, b| true };
        Box(1) == Box(2)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_tomldata_refused,
    r#"{
        type Box<'a: TomlData> = Abstract<'a>;
        impl<'a: TomlData> Eq for Box<'a> { let eq = |a, b| true };
        Box(1) == Box(2)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_packdata_refused,
    r#"{
        type Box<'a: PackData> = Abstract<'a>;
        impl<'a: PackData> Eq for Box<'a> { let eq = |a, b| true };
        Box(1) == Box(2)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_one_number_refused,
    r#"{
        type Box<'a: OneNumber> = Abstract<'a>;
        impl<'a: OneNumber> Eq for Box<'a> { let eq = |a, b| true };
        Box(1) == Box(2)
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_ord_non_union_closed_user_trait_refused,
    r#"{
        trait Mark { val mark: fn(self) -> i64 };
        type Box<'a: Mark> = Abstract<'a>;
        impl<'a: Mark> Ord for Box<'a> { let cmp = |a, b| `Equal };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_forward_user_trait_refused,
    r#"{
        type Box<'a: Later> = Abstract<'a>;
        impl<'a: Later> Eq for Box<'a> { let eq = |a, b| true };
        trait Later { val f: fn(self) -> i64 };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_invariant_cross_param_refused,
    r#"{
        type Inner<'a> = Abstract<'a>;
        type Bad<'a, 'b: Inner<'a>> = Abstract<('a, 'b)>;
        impl<'a, 'b: Inner<'a>> Eq for Bad<'a, 'b> { let eq = |a, b| true };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_union_closed_bounds_accepted,
    r#"{
        type N<'a: Number> = Abstract<'a>;
        impl<'a: Number> Eq for N<'a> { let eq = |a, b| true };
        type D<'a: Data> = Abstract<'a>;
        impl<'a: Data> Eq for D<'a> { let eq = |a, b| true };
        type O<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for O<'a> {
            let cmp = |a, b| select a.0 < b.0 {
                true => `Less,
                false => select a.0 > b.0 { true => `Greater, false => `Equal }
            }
        };
        type E<'a: NoError> = Abstract<'a>;
        impl<'a: NoError> Eq for E<'a> { let eq = |a, b| true };
        type C<'a: Concrete> = Abstract<'a>;
        impl<'a: Concrete> Eq for C<'a> { let eq = |a, b| true };
        type U<'a: [i64, string]> = Abstract<'a>;
        impl<'a: [i64, string]> Eq for U<'a> { let eq = |a, b| true };
        let n1: Any = N(1);
        let n2: Any = N(1.5);
        let o1: Any = O(1);
        let o2: Any = O("z");
        let u1: Any = U(1);
        let u2: Any = U("s");
        (n1 == n2, D(1) == D(2), o1 < o2 || o2 < o1, E(1) == E(2), C(1) == C(2), u1 == u2)
    }"#,
    prints("[true, true, true, true, true, true]")
);

run!(
    core_eq_undecided_bottom_param_dedup_matches_eq,
    r#"{
        type Opt<'a: Discernible> = Abstract<[`None, `Some('a)]>;
        impl<'a: Discernible> Eq for Opt<'a> {
            let eq = |a, b| a.0 == b.0;
            let hash = |a| select a.0 { `None => 0, `Some(x) => x }
        };
        let one: Opt<i64> = Opt(`None);
        let none = Opt(`None);
        let xs = [none, one];
        (xs[0]$ == xs[1]$, array::len(array::dedup(xs)))
    }"#,
    prints("[true, i64:1]")
);

// rev1227-07: a passed `#[pure]` / core-trait impl stays accepted across
// subsequent REPL inputs and dynamic module loads, while a later impure call
// to a polymorphic `#[pure]` function is still refused.
async fn passed_pure_assertion_not_rejudged_on_later_build(mode: Mode) -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags()),
    )
    .await?;
    let _e1 = ctx.rt.compile(literal!("type R = Abstract<i64>")).await?;
    let _e2 = ctx
        .rt
        .compile(literal!(
            "impl Eq for R { let eq = |a, b| array::sum([a.0, 1]) == array::sum([b.0, 1]) }"
        ))
        .await?;
    let _e3 = ctx.rt.compile(literal!("1 + 1")).await?;
    let _e4 = ctx.rt.compile(literal!("R(1) == R(2)")).await?;
    let _e5 = ctx
        .rt
        .compile(literal!(
            r#"{
                let st = mod d dynamic { sig { val x: i64 }; source "let x = 41" };
                (st, d::x)
            }"#
        ))
        .await?;
    let _e6 = ctx.rt.compile(literal!("let apply = #[pure] |g, x: i64| g(x)")).await?;
    let _e7 = ctx.rt.compile(literal!("apply(|v: i64| v + 1, 2)")).await?;
    let err = ctx
        .rt
        .compile(literal!("apply(|v: i64| count(v), 2)"))
        .await
        .expect_err("expected later impure call to #[pure] apply to be refused");
    assert!(
        format!("{err:#}").contains("#[pure]"),
        "expected #[pure] refusal on later impure call, got: {err:#}"
    );
    ctx.shutdown().await;
    Ok(())
}

modes!(passed_pure_assertion_not_rejudged_on_later_build);

// rev1227-08: generic core-trait impl calling an impure trait method on its
// type parameter is refused; calling a `#[pure]` trait method is accepted.
run!(
    generic_core_display_calling_impure_trait_refused,
    r#"{
        let mut st = 0;
        trait U { val u: fn(self) -> i64 };
        impl U for i64 { let u = |x| { st <- x ~ st + 1; x } };
        type P<'a> = Abstract<'a>;
        impl<'a: U> Display for P<'a> { let fmt = |p| "[U::u(p.0)]" };
        "[P(1)]"
    }"#,
    refused("method fmt of trait Display requires #[pure]");
    FuseExpect::None
);

run!(
    generic_core_display_calling_pure_trait_accepted,
    r#"{
        trait U { #[pure] val u: fn(self) -> i64 };
        impl U for i64 { let u = |x| x + 1 };
        type P<'a> = Abstract<'a>;
        impl<'a: U> Display for P<'a> { let fmt = |p| "[U::u(p.0)]" };
        "[P(41)]"
    }"#,
    prints("\"42\"")
);

// An impl with parameters calls traits on types it names or infers, its own
// parameter apart: each is found once the check has settled the receiver.
run!(
    generic_core_impl_calls_traits_on_known_types,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[x]>" };
        impl<'a: Show> Show for Array<'a> { let show = |x| Show::show(x[0]$) };
        type B<'a> = Abstract<('a, i64)>;
        impl<'a: Show> Show for B<'a> { let show = |b| Show::show(b.0.0) };
        type Al = B<i64>;
        let apply = |f, x| f(x);
        let twice = |f, x| { let g = |y| apply(f, y); g(x) };
        let pair = |x, y| "[Show::show(x)][Show::show(y)]";
        let field = 'a: Show |x: {a: 'a, b: i64}| Show::show(x.a);
        let some = 'a: Show + NoError |x: ['a, null]| Show::show(x$);
        let alias = |b: Al| Show::show(b);
        let dflt = |#f = |x| Show::show(x), x| f(x);
        let rec down = 'a: Show |n: i64, x: 'a| -> string select n {
            0 => "e",
            n => "[Show::show(x)][down(n - 1, x)]"
        };
        type D<'a> = Abstract<(i64, 'a)>;
        impl<'a> Display for D<'a> {
            let fmt = |d| {
                let n = d.0.0;
                let shown = [
                    Show::show(n),
                    Show::show([[n]]),
                    Show::show(B((B((n, 1)), 1))),
                    twice(|v| Show::show(v), n),
                    pair(n, n + 1),
                    field({a: n, b: 1}),
                    some(n),
                    alias(B((n, 1))),
                    dflt(n),
                    down(2, n),
                    array::map([n], |v| Show::show(v))[0]$,
                    apply(Show::show, n)
                ];
                "[str::join(#sep: " ", shown)] [array::sum([n, 1])] [array::max([n, 2])$]"
            }
        };
        "[D((1, "p"))]"
    }"#,
    prints("\"<1> <1> <1> <1> <1><2> <1> <1> <1> <1> <1><1>e <1> <1> 2 2\"")
);

// The same calls where the implementation reached counts: the check refuses
// each, however the call comes by its receiver.
macro_rules! generic_impl_reaches_state {
    ($($name:ident: $body:literal),+ $(,)?) => {$(
        run!(
            $name,
            concat!(
                r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[count(x)]>" };
        impl<'a: Show> Show for Array<'a> { let show = |x| Show::show(x[0]$) };
        let apply = |f, x| f(x);
        let app = |{f}, x| f(x);
        let twice = |f, x| { let g = |y| apply(f, y); g(x) };
        let dflt = |#f = |x| Show::show(x), x| f(x);
        let same = |x, y| x == y;
        let mut st = 1;
        type D<'a> = Abstract<(i64, 'a, &i64)>;
        impl<'a> Display for D<'a> { let fmt = |d| ""#,
                $body,
                r#"" };
        "[D((1, "p", &st))]"
    }"#
            ),
            refused("method fmt of trait Display requires #[pure]");
            FuseExpect::None
        );
    )+};
}

generic_impl_reaches_state! {
    generic_impl_counts: "[count(d.0.0)]",
    generic_impl_calls_a_method_that_counts: "[Show::show(d.0.0)]",
    generic_impl_reaches_state_through_one_impl_at_two_types: "[Show::show([[d.0.0]])]",
    generic_impl_reaches_state_through_a_callback: "[twice(|v| Show::show(v), d.0.0)]",
    generic_impl_reaches_state_through_a_default: "[dflt(d.0.0)]",
    generic_impl_hands_on_a_counting_method: "[apply(Show::show, d.0.0)]",
    generic_impl_hands_state_in_a_struct: "[app({f: |v| count(v)}, d.0.0)]",
    generic_impl_maps_a_counting_method: "[array::map([d.0.0], |v| Show::show(v))]",
    generic_impl_compares_references: "[d.0.2 == d.0.2]",
    generic_impl_compares_references_in_a_helper: "[same(d.0.2, d.0.2)]",
    generic_impl_compares_references_in_a_builtin: "[all(d.0.2, d.0.2)]",
}

// What a method reaches where it hands a function on: to a recursion, which
// hands it to itself, or out of the value it is a method of.
macro_rules! impl_is_judged {
    ($($name:ident: $defs:literal, $body:literal => $pred:expr, $fuse:ident);+ $(;)?) => {$(
        run!(
            $name,
            concat!(
                "{ type W = Abstract<{n: i64, f: fn(x: i64) -> i64}>;\n",
                $defs,
                "impl Display for W { let fmt = |w| { let n = w.0.n; \"[",
                $body,
                "]\" } };\n\"[W({n: 2, f: |x| x})]\" }"
            ),
            $pred;
            FuseExpect::$fuse
        );
    )+};
}

const IMPURE_FMT: &str = "method fmt of trait Display requires #[pure]";

impl_is_judged! {
    impl_calls_a_recursion_that_hands_itself_state:
        "let rec it = |f, n: i64, x: i64| -> i64 select n { 0 => f(x), _ => it(|x| count(x), n - 1, x) };\n",
        "it(|x| x, 1, n)" => refused(IMPURE_FMT), None;
    impl_calls_a_recursion_that_swaps_its_functions:
        "let rec it = |f, g, n: i64, x: i64| -> i64 select n { 0 => f(x), _ => it(g, f, n - 1, x) };\n",
        "it(|x| x, |x| count(x), 1, n)" => refused(IMPURE_FMT), None;
    impl_calls_a_recursion_that_swaps_pure_functions:
        "let rec it = |f, g, n: i64, x: i64| -> i64 select n { 0 => f(x), _ => it(g, f, n - 1, x) };\n",
        "it(|x| x, |x| x + 5, 1, n)" => prints("\"7\""), None;
    impl_calls_a_recursion_through_a_callback_that_hands_it_state:
        "let rec it = |f, n: i64| -> i64 select n { 0 => f(0), _ => array::fold([1, 2], 0, |a, _| a + it(|x| count(x), n - 1)) };\n",
        "it(|x| x, 1)" => refused(IMPURE_FMT), None;
    impl_calls_a_recursion_through_a_callback_that_swaps_its_functions:
        "let rec it = |f, g, n: i64| -> i64 select n > 0 { true => array::fold([1], 0, |a, _| a + it(g, f, n - 1)), false => f(0) };\n",
        "it(|x| x, |x| count(x), 1)" => refused(IMPURE_FMT), None;
    impl_calls_a_recursion_through_a_callback_that_keeps_data:
        "let rec it = |f, t, n: i64| -> i64 select n > 0 { true => array::fold([1], 0, |a, _| a + it(f, t, n - 1)), false => f(array::len(t)) };\n",
        "it(|x| x, [n], 1)" => prints("\"1\""), None;
    impl_calls_a_recursion_through_a_callback:
        "let rec it = |f, n: i64| -> i64 select n { 0 => f(1), _ => array::fold([1, 2], 0, |a, _| a + it(f, n - 1)) };\n",
        "it(|x| x + 1, 1)" => prints("\"4\""), None;
    impl_calls_a_recursion_that_takes_its_impure_default:
        "let rec it = |#f = |x| count(x), n: i64| -> i64 select n { 0 => f(0), _ => it(n - 1) };\n",
        "it(#f: |x| x, 1)" => refused(IMPURE_FMT), None;
    impl_calls_a_recursion_that_takes_its_default:
        "let rec it = |#f = |x| x + 1, #k = 1 + 2, n: i64| -> i64 select n { 0 => f(k), _ => array::fold([1], 0, |a, _| a + it(n - 1)) };\n",
        "it(1)" => prints("\"4\""), None;
    impl_calls_a_recursion_that_keeps_a_held_function:
        "let rec it = |s: {f: fn(x: i64) -> i64}, n: i64| -> i64 select n { 0 => 1, _ => it(s, n - 1) };\n",
        "it({f: |x| x}, 1)" => prints("\"1\""), None;
    impl_takes_an_impure_default:
        "let c = |#k = count(1), x| x + k;\n",
        "c(n)" => refused(IMPURE_FMT), None;
    impl_takes_a_default_of_an_impure_default:
        "let c = |#k = count(1), x| x + k; let d = |#k = c(1), x| x + k;\n",
        "d(n)" => refused(IMPURE_FMT), None;
    impl_gives_the_label_of_an_impure_default:
        "let c = |#k = count(1), #f = |x| count(x), x| f(x) + k;\n",
        "c(#k: 1, #f: |x| x, n)" => prints("\"3\""), None;
    impl_takes_a_default_read_from_a_written_binding:
        "let mut v: i64 = 1; v <- 2; let b: i64 = v % 2; let c = |#k = b, x| x + k;\n",
        "c(n)" => refused(IMPURE_FMT), None;
    impl_gives_the_label_of_a_default_read_from_a_written_binding:
        "let mut v: i64 = 1; v <- 2; let b: i64 = v % 2; let c = |#k = b, x| x + k;\n",
        "c(#k: 1, n)" => prints("\"3\""), Jit;
    impl_calls_the_function_its_value_holds:
        "",
        "w.0.f(n)" => refused(IMPURE_FMT), None;
}

// Taken out by the parameter's pattern, the function is held all the same: no
// call of the method is written that could judge it.
run!(
    impl_calls_a_function_its_pattern_takes_out,
    r#"{
        type W = Abstract<fn(x: i64) -> i64>;
        impl Display for W { let fmt = |W(f)| "[f(3)]" };
        "[W(|x| count(x))]"
    }"#,
    refused("method fmt of trait Display requires #[pure]");
    FuseExpect::None
);

// Modules whose interfaces say all of them are checked side by side: a method
// that calls the other's function is judged once both have ended.
macro_rules! impl_calls_a_module_checked_beside_it {
    ($($name:ident: $b:literal, $bi:literal, $body:literal => $pred:expr, $fuse:ident);+ $(;)?) => {$(
        run!(
            $name,
            $pred,
            "/test.gx" => "mod b;\nmod a;\nlet result = \"[a::mk(3)]\"",
            "/test/b.gxi" => $bi,
            "/test/b.gx" => $b,
            "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
            "/test/a.gx" => concat!(
                "use super::b;\ntype W = Abstract<G<i64>>;\ntype G<'a> = Abstract<(i64, 'a)>;\n",
                "impl<'a> Display for G<'a> { let fmt = |g| { let n = g.0.0; \"[",
                $body,
                "]\" } };\nimpl Display for W { let fmt = |w| { let n = 3; \"[w.0] [",
                $body,
                "]\" } };\nlet mk = |x: i64| W(G((x, x)))"
            )
            ; FuseExpect::$fuse
        );
    )+};
}

impl_calls_a_module_checked_beside_it! {
    impl_calls_a_function_of_a_module_beside_it:
        "let h = |x| x + 1", "val h: fn(x: i64) -> i64;",
        "b::h(n)" => prints("\"4 4\""), Jit;
    impl_calls_a_function_that_counts_of_a_module_beside_it:
        "let h = |x| count(x)", "val h: fn(x: i64) -> i64;",
        "b::h(n)" => refused(IMPURE_FMT), None;
    impl_hands_on_a_function_of_a_module_beside_it:
        "let h = |x| x + 1", "val h: fn(x: i64) -> i64;",
        "array::map([n], b::h)" => prints("\"[4] [4]\""), Jit;
    impl_hands_on_a_function_that_counts_of_a_module_beside_it:
        "let h = |x| count(x)", "val h: fn(x: i64) -> i64;",
        "array::map([n], b::h)" => refused(IMPURE_FMT), None;
    impl_hands_state_to_a_module_beside_it:
        "let h = |f, x| f(x)",
        "val h: fn(f: fn(x: 'a) -> 'b throws 'e, x: 'a) -> 'b throws 'e;",
        "b::h(|x| count(x), n)" => refused(IMPURE_FMT), None;
    impl_gives_a_label_of_a_module_beside_it:
        "let h = |#k = count(1), x| x + k", "val h: fn(?#k: i64, x: i64) -> i64;",
        "b::h(#k: 1, n)" => prints("\"4 4\""), Jit;
    impl_leaves_out_a_label_of_a_module_beside_it:
        "let h = |#k = count(1), x| x + k", "val h: fn(?#k: i64, x: i64) -> i64;",
        "b::h(n)" => refused(IMPURE_FMT), None;
}

// One that doubles its receiver's type is refused while the type is small.
run!(
    generic_impl_doubling_receiver_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        type B<'a, 'b> = Abstract<('a, 'b, i64)>;
        impl<'a: Show, 'b: Show> Show for B<'a, 'b> {
            let show = |b| select b.0.2 { 0 => Show::show(B((b, b, 1))), _ => "e" }
        };
        impl Show for i64 { let show = |x| "[x]" };
        type D<'a> = Abstract<(i64, 'a)>;
        impl<'a> Display for D<'a> { let fmt = |d| Show::show(B((d.0.0, d.0.0, 0))) };
        "[D((1, 2))]"
    }"#,
    refused("method fmt of trait Display requires #[pure]")
);

// A `#[sync]` requirement finds the receiver the same way.
run!(
    generic_impl_sync_method_calls_a_sync_method,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[count(x)]>" };
        trait Now { #[sync] val now: fn(self) -> string };
        type D<'a> = Abstract<(i64, 'a)>;
        impl<'a> Now for D<'a> { let now = |d| Show::show(d.0.0) };
        Now::now(D((7, "p")))
    }"#,
    prints("\"<1>\"");
    FuseExpect::None
);

// A method whose trait is called at an ever larger type ends in a refusal.
run!(
    generic_impl_growing_receiver_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        type B<'a> = Abstract<('a, i64)>;
        impl<'a: Show> Show for B<'a> {
            let show = |b| select b.0.1 { 0 => Show::show(B((b, 1))), _ => "e" }
        };
        impl Show for i64 { let show = |x| "[x]" };
        type D<'a> = Abstract<(i64, 'a)>;
        impl<'a> Display for D<'a> { let fmt = |d| Show::show(B((d.0.0, 0))) };
        "[D((1, 2))]"
    }"#,
    refused("method fmt of trait Display requires #[pure]")
);

// rev1227-09: a captured `let` whose own initializer constructs the type is
// allowed when it stands above every other statement mentioning the type.
run!(
    core_trait_capture_self_constructing_let_allowed,
    r#"{
        type V = Abstract<i64>;
        let zero = V(0);
        impl Eq for V { let eq = |a, b| a.0 - zero.0 == b.0 - zero.0 };
        type S = Abstract<string>;
        let order = [S("lo"), S("mid"), S("hi")];
        let rank = |s: string| array::fold(array::enumerate(order), 0, |r, (i, o)| select o.0 == s { true => i, false => r });
        impl Ord for S { let cmp = |a, b| Ord::cmp(rank(a.0), rank(b.0)) };
        type D = Abstract<i64>;
        let first = D(1);
        impl Display for D { let fmt = |v| "+[v.0 - first.0]" };
        (V(1) == V(2), S("mid") < S("hi"), "[D(2)]")
    }"#,
    prints(r#"[false, true, "+1"]"#)
);

// A statement that only builds values runs no method, so a `let` a core method
// reads may stand below it, and every other statement that mentions the type,
// the `let` itself included, stands below what the method reads.
run!(
    core_trait_reads_constants_of_the_type,
    r#"{
        type Sev = Abstract<string>;
        let base = str::concat("lo", "w");
        let low = Sev(base);
        let high = Sev("high");
        let order = [low, high];
        let rank = |s: Sev| array::fold(array::enumerate(order), -1, |r, (i, o)| select o.0 == s.0 { true => i, false => r });
        impl Ord for Sev { let cmp = |a, b| Ord::cmp(rank(a), rank(b)) };
        (low < high, high < low, map::len({high => 1, low => 2, Sev("low") => 3}))
    }"#,
    prints("[true, false, i64:2]")
);

macro_rules! core_trait_reads_k {
    ($($name:ident: $above:literal, $pred:expr, $fuse:ident);+ $(;)?) => {$(
        run!(
            $name,
            concat!(
                "{ type P = Abstract<i64>; ",
                $above,
                "; impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k }; (r, P(1) == P(11), P(1) == P(2)) }"
            ),
            $pred;
            FuseExpect::$fuse
        );
    )+};
}

core_trait_reads_k! {
    core_trait_capture_below_a_function_and_data:
        "let f = |x: i64| P(x) == P(2); let s = {f, a: [P(1)], b: [<P(2)>], c: `X((P(3), null))}; \
         let (g, _) = (s, 1); let r = 0; let k = 10",
        prints("[i64:0, true, false]"), Jit;
    core_trait_capture_below_an_annotated_literal:
        "let r: [P, i64] = 1; let k = 10",
        prints("[i64:1, true, false]"), Jit;
    core_trait_capture_below_a_block_that_builds:
        "let r = { let a = 3; let b = P(a); [b]; a }; let k = 10",
        prints("[i64:3, true, false]"), Jit;
    core_trait_capture_below_a_call_of_a_function_refused:
        "let f = |x: i64| P(x) == P(2); let r = f(12); let k = 10",
        refused("captures `k` (declared at line: 1, column: 90), which is evaluated after `P` is used at line: 1, column: 79 (`f(12)`); move `let k` above the use"),
        None;
    core_trait_capture_below_a_call_through_two_functions_refused:
        "let f = |x: i64| P(x) == P(2); let g = |x| f(x); let r = g(12); let k = 10",
        refused("(`g(12)`); move `let k` above the use"), None;
    core_trait_capture_below_a_call_of_a_destructured_function_refused:
        "let f = |x: i64| P(x) == P(2); let (g, _) = (f, 1); let r = g(12); let k = 10",
        refused("(`g(12)`); move `let k` above the use"), None;
    core_trait_capture_below_a_callback_refused:
        "let f = |x: i64| P(x) == P(2); let r = array::map([12], f); let k = 10",
        refused("(`array::map([12], f)`); move `let k` above the use"), None;
    core_trait_capture_below_a_default_refused:
        "let f = |#b = P(12) == P(2), x| (b, x); let r = f(1); let k = 10",
        refused("(`f(1)`); move `let k` above the use"), None;
    core_trait_capture_below_a_map_in_a_tuple_refused:
        "let r = ({P(1) => 1}, 1); let k = 10",
        refused("(`{P(1) => 1}`); move `let k` above the use"), None;
    core_trait_capture_whose_initializer_compares_refused:
        "let r = 0; let k = select P(1) == P(2) { true => 1, false => 10 }",
        refused("captures `k` (declared at line: 1, column: 55), whose own initializer uses `P` at line: 1, column: 66 (`P(1) == P(2)`), before `k` has a value; have `let k` only build values"),
        None;
    core_trait_capture_whose_initializer_keys_a_map_refused:
        "let r = 0; let k = map::len({P(1) => 1, P(2) => 2})",
        refused("whose own initializer uses `P`"), None;
    core_trait_capture_whose_initializer_calls_a_function_refused:
        "let f = |x: i64| P(x) == P(2); let r = 0; let k = { let b = f(12); select b { true => 1, false => 10 } }",
        refused("whose own initializer uses `P` at line: 1, column: 100 (`f(12)`)"), None;
}

// Comparing a type whose representation holds `P` runs `P`'s methods.
run!(
    core_trait_capture_below_a_wrapper_of_the_type_refused,
    r#"{
        type P = Abstract<i64>;
        type W = Abstract<{p: [P, null]}>;
        let r = |a: W, b: W| map::len({a => 1, b => 2});
        let n = r(never(), never());
        let k = 10;
        impl Ord for P { let cmp = |a, b| Ord::cmp(a.0 % k, b.0 % k) };
        n
    }"#,
    refused("(`r(never(), never())`); move `let k` above the use");
    FuseExpect::None
);

run!(
    core_trait_capture_below_a_second_use_of_an_alias_refused,
    r#"{
        type P = Abstract<i64>;
        type Two<'a> = {l: 'a, r: ['a, null]};
        let v: (Two<i64>, Two<P>) = never();
        let r = v == v;
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_above_a_wrapper_of_the_type,
    r#"{
        type P = Abstract<i64>;
        type W = Abstract<{p: [P, null]}>;
        let w = |x: i64| W({p: P(x)});
        let k = 10;
        impl Ord for P { let cmp = |a, b| Ord::cmp(a.0 % k, b.0 % k) };
        map::len({w(1) => 1, w(11) => 2, w(2) => 3})
    }"#,
    is(Value::I64(2))
);

// An impl can run wherever its trait and its target are first mentioned, so what
// its text uses counts there, wherever it stands.
macro_rules! core_trait_reads_k_below {
    ($($name:ident: $above:literal, $below:literal, $pred:expr, $fuse:ident);+ $(;)?) => {$(
        run!(
            $name,
            concat!(
                "{ trait T { val m: fn(self) -> i64 }; type P = Abstract<i64>; type Q = Abstract<i64>; ",
                "let keys = |x: i64| map::len({P(x) => 1, P(2) => 2, P(3) => 3}); ",
                $above,
                "; let k = 10; impl Ord for P { let cmp = |a, b| Ord::cmp(a.0 % k, b.0 % k) }; ",
                $below,
                "; (r, keys(1), keys(12)) }"
            ),
            $pred;
            FuseExpect::$fuse
        );
    )+};
}

core_trait_reads_k_below! {
    core_trait_capture_below_a_call_a_later_impl_answers_refused:
        "let r = T::m(1)", "impl T for i64 { let m = |x| keys(x) }",
        refused("(declared at line: 1, column: 186), which is evaluated after `P` is used at line: 1, column: 173 (`T::m(1)`), through `impl T for i64`; move `let k` above the use"),
        None;
    core_trait_capture_below_a_bounded_call_refused:
        "let f = 'a: T |x: 'a| T::m(x); let r = f(1)", "impl T for i64 { let m = |x| keys(x) }",
        refused("(`f(1)`), through `impl T for i64`; move `let k` above the use"), None;
    core_trait_capture_below_a_dispatcher_handed_on_refused:
        "let r = array::map([1], T::m)", "impl T for i64 { let m = |x| keys(x) }",
        refused("(`array::map([1], T::m)`), through `impl T for i64`"), None;
    core_trait_capture_below_a_call_a_later_default_answers_refused:
        "trait U: T { val u: fn(self) -> i64 = |x| T::m(x) }; let r = U::u(1)",
        "impl T for i64 { let m = |x| keys(x) }; impl U for i64 {}",
        refused("(`U::u(1)`), through `impl T for i64`"), None;
    core_trait_capture_below_a_comparison_of_another_type_refused:
        "let r = Q(1) == Q(2)", "impl Eq for Q { let eq = |a, b| keys(a.0) == b.0 }",
        refused("(`Q(1) == Q(2)`), through `impl Eq for Q`"), None;
    core_trait_capture_below_a_print_of_another_type_refused:
        "let r = \"[Q(1)]\"", "impl Display for Q { let fmt = |q| { let x = q.0; \"[keys(x)]\" } }",
        refused("(`\"[Q(1)]\"`), through `impl Display for Q`"), None;
    core_trait_capture_below_a_cast_of_another_type_refused:
        "let r = cast<i64>(Q(1))", "impl Cast for Q { let to_value = |q: Q| -> Any keys(q.0) }",
        refused("(`cast<i64>(Q(1))`), through `impl Cast for Q`"), None;
    core_trait_capture_below_two_impls_refused:
        "let r = T::m(1)", "impl T for i64 { let m = |x| select Q(x) == Q(2) { true => 1, false => 0 } }; impl Eq for Q { let eq = |a, b| keys(a.0) == b.0 }",
        refused("(`T::m(1)`), through `impl Eq for Q`"), None;
    core_trait_capture_below_the_second_mention_refused:
        "let f = 'a: T |x: 'a| T::m(x); impl T for i64 { let m = |x| x }; let o = f(1); let r = f(Q(1))",
        "impl T for Q { let m = |q| keys(q.0) }",
        refused("(`f(Q(1))`), through `impl T for Q`"), None;
    core_trait_capture_below_a_call_no_impl_of_the_type_answers:
        "let r = T::m(1)", "impl T for i64 { let m = |x| x + 6 }; impl T for P { let m = |p| map::len({p => 1, P(3) => 2}) }",
        prints("[i64:7, i64:3, i64:2]"), Jit;
    core_trait_capture_below_impls_and_a_trait:
        "trait U { val u: fn(self) -> i64 = |x| keys(1) }; impl T for i64 { let m = |x| keys(x) }; impl U for i64 {}; impl Eq for Q { let eq = |a, b| P(a.0) == P(b.0) }; let r = 0",
        "let s = (T::m(12), U::u(1), Q(1) == Q(2))",
        prints("[i64:0, i64:3, i64:2]"), Jit;
}

run!(
    core_trait_capture_whose_initializer_a_later_impl_answers_refused,
    r#"{ trait T { val m: fn(self) -> i64 }; type P = Abstract<i64>; let k = T::m(1); impl Ord for P { let cmp = |a, b| Ord::cmp(a.0 % k, b.0 % k) }; impl T for i64 { let m = |x| map::len({P(x) => 1, P(2) => 2}) }; k }"#,
    refused("captures `k` (declared at line: 1, column: 80), whose own initializer uses `P` at line: 1, column: 84 (`T::m(1)`), through `impl T for i64`, before `k` has a value; have `let k` only build values");
    FuseExpect::None
);

// The `let`s a method reads through a trait it calls are its own.
run!(
    core_trait_capture_through_a_trait_call_refused,
    r#"{
        trait T { val m: fn(self) -> i64 };
        type P = Abstract<i64>;
        let f = |x: i64| T::m(x);
        let r = map::len({P(1) => 1, P(2) => 2, P(3) => 3});
        let k = 10;
        impl T for i64 { let m = |x| x % k };
        impl Ord for P { let cmp = |a, b| Ord::cmp(f(a.0), f(b.0)) };
        r
    }"#,
    refused("impl Ord for P: method cmp captures `k` (declared at line: 6, column: 13), which is evaluated after `P` is used at line: 5, column: 26 (`{P(1) => 1, P(2) => 2, P(3) => 3}`); move `let k` above the use");
    FuseExpect::None
);

run!(
    core_trait_capture_through_a_trait_call,
    r#"{
        trait T { val m: fn(self) -> i64 };
        type P = Abstract<i64>;
        let f = |x: i64| T::m(x);
        let k = 10;
        let r = map::len({P(1) => 1, P(2) => 2, P(11) => 3});
        impl T for i64 { let m = |x| x % k };
        impl Ord for P { let cmp = |a, b| Ord::cmp(f(a.0), f(b.0)) };
        r
    }"#,
    is(Value::I64(2))
);

run!(
    core_trait_capture_below_a_call_a_later_module_answers_refused,
    refused("(`T::m(12)`), through `impl T for i64`; move `let k` above the use"),
    "/test.gx" => "mod p;\nlet result = p::r",
    "/test/p.gxi" => "type P = Abstract<i64>;\ntrait T { val m: fn(self) -> bool };\n\
        impl Eq for P;\nimpl T for i64;\nval r: bool;\nmod a;",
    "/test/p.gx" => "let r = T::m(12);\nlet k = 10;\n\
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };\nmod a;\n\
        impl T for i64 { let m = |x| a::g(x) }",
    "/test/p/a.gxi" => "val g: fn(x: i64) -> bool;",
    "/test/p/a.gx" => "use super::P;\nlet g = |x| P(x) == P(2)"
);

run!(
    core_trait_capture_below_constants_in_an_arm,
    r#"{
        type P = Abstract<i64>;
        select true {
            true => {
                let a = P(3);
                let k = P(10);
                impl Eq for P { let eq = |a, b| a.0 % k.0 == b.0 % k.0 };
                (a == P(13), a == P(4))
            },
            false => (false, false)
        }
    }"#,
    prints("[true, false]")
);

// The `let`s inside the initializer of the one a method reads are part of it:
// they need no place of their own, and a refusal names the outer one.
run!(
    core_trait_capture_whose_initializer_is_a_block_that_builds,
    r#"{
        type P = Abstract<i64>;
        let (k, _) = {
            let one = P(1);
            let off = 10;
            let part = { let deep = P(off); [deep, one] };
            let near = |x| x == one;
            (P(off), (part, near))
        };
        impl Eq for P { let eq = |a, b| a.0 % k.0 == b.0 % k.0 };
        (P(1) == P(11), P(1) == P(2))
    }"#,
    prints("[true, false]")
);

run!(
    core_trait_capture_whose_block_reads_the_type_refused,
    r#"{ type P = Abstract<i64>; let k = { let one = P(11); let off = 1; P(one.0 - off) }; impl Eq for P { let eq = |a, b| a.0 % k.0 == b.0 % k.0 }; P(1) == P(11) }"#,
    refused("captures `k` (declared at line: 1, column: 44), whose own initializer uses `P` at line: 1, column: 82 (`one.0`), before `k` has a value; have `let k` only build values");
    FuseExpect::None
);

run!(
    core_trait_function_built_in_a_block,
    r#"{
        type P = Abstract<i64>;
        let f = { let k = 10; let q = [P(k)]; |x: i64| x % k };
        impl Eq for P { let eq = |a, b| f(a.0) == f(b.0) };
        (P(1) == P(11), P(1) == P(2))
    }"#,
    prints("[true, false]")
);

run!(
    core_trait_function_built_in_a_block_below_a_use_refused,
    r#"{ type P = Abstract<i64>; let r = P(1) == P(11); let f = { let k = 10; |x: i64| x % k }; impl Eq for P { let eq = |a, b| f(a.0) == f(b.0) }; r }"#,
    refused("captures `f` (declared at line: 1, column: 67), which is evaluated after `P` is used at line: 1, column: 48 (`P(1) == P(11)`); move `let f` above the use");
    FuseExpect::None
);

run!(
    core_trait_function_whose_block_uses_the_type_refused,
    r#"{ type P = Abstract<i64>; let f = { let q = P(1) == P(11); let k = 10; |x: i64| x % k }; impl Eq for P { let eq = |a, b| f(a.0) == f(b.0) }; P(1) == P(11) }"#,
    refused("captures `f` (declared at line: 1, column: 44), whose own initializer uses `P` at line: 1, column: 58 (`P(1) == P(11)`), before `f` has a value; have `let f` only build values");
    FuseExpect::None
);

run!(
    core_trait_capture_whose_block_loads_a_module_below_a_use_refused,
    refused("captures `scale` (declared at line: 4, column: 17), which is evaluated after `P` is used at line: 3, column: 17 (`P(1) == P(11)`); move `let scale` above the use"),
    "/test.gx" => r#"
        type P = Abstract<i64>;
        let r = P(1) == P(11);
        let (_, scale) = { mod m; (1, m::z) };
        impl Eq for P { let eq = |a, b| a.0 % scale == b.0 % scale };
        let result = r
    "#,
    "/test/m.gx" => "let ten = 10; let z = ten"
);

run!(
    core_trait_capture_beside_an_impl_in_a_block_refused,
    r#"{ type P = Abstract<i64>; let v = { let r = P(1) == P(11); let k = { let n = 10; n }; impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k }; r }; v }"#,
    refused("captures `k` (declared at line: 1, column: 77), which is evaluated after `P` is used at line: 1, column: 58 (`P(1) == P(11)`); move `let k` above the use");
    FuseExpect::None
);

run!(
    core_trait_capture_whose_block_computes_above_the_type,
    r#"{
        type P = Abstract<i64>;
        let n = { let one = 11; let off = 1; one - off };
        let k = P(n);
        impl Eq for P { let eq = |a, b| a.0 % k.0 == b.0 % k.0 };
        (P(1) == P(11), P(1) == P(2))
    }"#,
    prints("[true, false]")
);

run!(
    core_trait_capture_below_a_call_into_a_module_refused,
    refused("(`a::g(12)`); move `let k` above the use"),
    "/test.gx" => "mod p;\nlet result = p::r",
    "/test/p.gxi" => "type P = Abstract<i64>;\nimpl Eq for P;\nval r: bool;\nmod a;",
    "/test/p.gx" => "mod a;\nlet r = a::g(12);\nlet k = 10;\n\
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k }",
    "/test/p/a.gxi" => "val g: fn(x: i64) -> bool;",
    "/test/p/a.gx" => "use super::P;\nlet g = |x| P(x) == P(2);\nlet low = P(3)"
);

run!(
    core_trait_capture_below_a_module_of_functions,
    is(Value::Bool(true)),
    "/test.gx" => "mod p;\nlet result = p::r",
    "/test/p.gxi" => "type P = Abstract<i64>;\nimpl Eq for P;\nval r: bool;\nmod a;",
    "/test/p.gx" => "mod a;\nlet k = 10;\n\
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };\nlet r = a::g(12)",
    "/test/p/a.gxi" => "val g: fn(x: i64) -> bool;",
    "/test/p/a.gx" => "use super::P;\nlet g = |x| P(x) == P(2);\nlet low = P(3)"
);

// rev1227-10: D101(a) text-order rule catches indirect uses through structs,
// arrays, references, let mut, selects, trait methods/defaults, and sibling
// module interface vals.
run!(
    core_trait_capture_below_fn_in_struct_refused,
    r#"{
        type P = Abstract<i64>;
        let f = |x: i64| P(x) == P(2);
        let s = {f: f};
        let r = s.f(1);
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_trait_method_and_default_refused,
    r#"{
        type P = Abstract<i64>;
        trait T { val m: fn(self) -> bool = |s| P(1) == P(2) };
        impl T for i64 {};
        let r = T::m(1);
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    refused("captures `scale`");
    FuseExpect::None
);

run!(
    core_trait_capture_sibling_mod_gxi_val_below_use_refused,
    refused("captures `scale`"),
    "/test.gx" => r#"
        mod p;
        let result = p::r
    "#,
    "/test/p.gxi" => r#"
        type P;
        impl Eq for P;
        val r: bool;
        mod tbl;
    "#,
    "/test/p.gx" => r#"
        type P = Abstract<i64>;
        let r = P(1) == P(2);
        mod tbl;
        impl Eq for P { let eq = |x, y| x.0 % tbl::scale == y.0 % tbl::scale }
    "#,
    "/test/p/tbl.gxi" => r#"
        val scale: i64
    "#,
    "/test/p/tbl.gx" => r#"
        let scale = 10
    "#
);

// rev1227-11: uncalled `#[pure]` defs judge all arguments bound to a declared
// type variable and judge omitted named-function defaults.
run!(
    uncalled_pure_judges_all_args_for_declared_var_refused,
    r#"{
        trait T { val m: fn(self) -> i64 };
        impl T for i64 { let m = |x| x };
        impl T for string { let m = |s| count(s) };
        let f = 'a: T |a: 'a, b: 'a| -> i64 T::m(b);
        let g = #[pure] |x: i64| f(x, "s");
        1
    }"#,
    refused("#[pure]: this function is not a pure function of its arguments");
    FuseExpect::None;
    build_only
);

run!(
    uncalled_pure_judges_omitted_named_impure_default_refused,
    r#"{
        let imp = |v: i64| count(v);
        let app = |#f = imp, x: i64| f(x);
        let g = #[pure] |x: i64| app(x);
        1
    }"#,
    refused("#[pure]: this function is not a pure function of its arguments");
    FuseExpect::None;
    build_only
);

run!(
    uncalled_pure_allows_omitted_named_pure_default,
    r#"{
        let inc = |v: i64| v + 1;
        let app = |#f = inc, x: i64| f(x);
        let g = #[pure] |x: i64| app(x);
        g(41)
    }"#,
    is(Value::I64(42))
);

// rev1227-13: capture refusal prints clean user source (never `#seqv...`) and
// deterministically names the first type in source order.
run!(
    core_trait_capture_seq_refusal_prints_user_source,
    r#"{
        type P = Abstract<i64>;
        let r = seq { let a = P(1); a == P(2) };
        let scale = 10;
        impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };
        r
    }"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let s = format!("{e:#}");
        s.contains("captures `scale`") && s.contains("P(1)") && !s.contains("#seq")
    });
    FuseExpect::None
);

// Three types are at fault; every check and build names the first in the text.
#[tokio::test(flavor = "current_thread")]
async fn core_trait_capture_multi_type_refusal_is_deterministic() -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let src = literal!(
        r#"{
        type P = Abstract<i64>;
        type Q = Abstract<i64>;
        type R = Abstract<i64>;
        let r = (P(1), Q(1), R(1)) == (P(2), Q(2), R(2));
        let sp = 10; let sq = 20; let sr = 30;
        impl Eq for P { let eq = |x, y| x.0 % sp == y.0 % sp };
        impl Eq for Q { let eq = |x, y| x.0 % sq == y.0 % sq };
        impl Eq for R { let eq = |x, y| x.0 % sr == y.0 % sr };
        r
    }"#
    );
    for _ in 0..16 {
        let checked = ctx.rt.check(Load::Text(src.clone()), None).await.map(|_| ());
        let built = ctx.rt.compile(src.clone()).await.map(|_| ());
        for verdict in [checked, built] {
            let e = format!("{:#}", verdict.expect_err("a late capture is refused"));
            assert!(e.contains("impl Eq for P: method eq captures `sp`"), "{e}");
        }
    }
    ctx.shutdown().await;
    Ok(())
}

// Blocker 1 regressions: core traits Eq, Ord, and Display are not union-closed
// bounds for parametric Eq/Ord impls.
run!(
    d100_ord_non_union_closed_core_ord_bound_refused,
    r#"{
        type Job<'a: Ord> = Abstract<'a>;
        impl<'a: Ord> Ord for Job<'a> { let cmp = |a, b| `Equal };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_core_eq_bound_refused,
    r#"{
        type Job<'a: Eq> = Abstract<'a>;
        impl<'a: Eq> Eq for Job<'a> { let eq = |a, b| true };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

run!(
    d100_eq_non_union_closed_core_display_bound_refused,
    r#"{
        type Box<'a: Display> = Abstract<'a>;
        impl<'a: Display> Eq for Box<'a> { let eq = |a, b| true };
        1
    }"#,
    refused("is not union-closed");
    FuseExpect::None
);

// A method of a parametric `Eq` or `Ord` impl runs over a union where two
// instances of the type meet, and `Ord::cmp` and `Eq::eq` take one as `<` and
// `==` do: the payload may be compared by either, directly or in a helper.
run!(
    d100_ord_parametric_calls_ord_cmp_on_param,
    r#"{
        type Job<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for Job<'a> { let cmp = |a, b| Ord::cmp(b.0, a.0) };
        let xs: Array<Any> = [Job(1), Job("b"), Job(3), Job("a")];
        "[array::sort(xs)] [Job(1) < Job(2)] [map::len({Job(1) => 1, Job(2) => 2, Job(1) => 3})]"
    }"#,
    is(Value::from(r#"[Job("b"), Job("a"), Job(3), Job(1)] false 2"#))
);

run!(
    d100_ord_parametric_calls_ord_cmp_in_a_typed_helper,
    r#"{
        let helper = 'a: Ordered |u: 'a, v: 'a| Ord::cmp(v, u);
        type Job<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for Job<'a> { let cmp = |a, b| helper(a.0, b.0) };
        let xs: Array<Any> = [Job(1), Job("b"), Job(3), Job("a")];
        "[array::sort(xs)] [Job(1) < Job(2)]"
    }"#,
    is(Value::from(r#"[Job("b"), Job("a"), Job(3), Job(1)] false"#))
);

run!(
    d100_eq_parametric_calls_eq_eq_on_param,
    r#"{
        type Box<'a: Discernible> = Abstract<(i64, ['a, null])>;
        impl<'a: Discernible> Eq for Box<'a> { let eq = |a, b| Eq::eq(a.0.1, b.0.1) };
        let u: Any = Box((1, [1]));
        let v: Any = Box((2, ["a"]));
        let w: Any = Box((3, [1]));
        let n: Any = Box((4, null));
        let m: Any = Box((5, null));
        (u == v, u == w, n == m, n == v)
    }"#,
    prints("[false, true, true, false]")
);

run!(
    d100_ord_parametric_concrete_union_calls_ord_cmp,
    r#"{
        type U<'a: [i64, string]> = Abstract<'a>;
        impl<'a: [i64, string]> Ord for U<'a> { let cmp = |a, b| Ord::cmp(b.0, a.0) };
        let xs: Array<Any> = [U(1), U("z"), U(5)];
        "[array::sort(xs)] [U(1) < U(5)]"
    }"#,
    is(Value::from(r#"[U("z"), U(5), U(1)] false"#))
);

run!(
    d100_eq_parametric_method_holds_a_let_rec,
    r#"{
        type Stack<'a: Discernible> = Abstract<List<'a>>;
        impl<'a: Discernible> Eq for Stack<'a> {
            let eq = |a, b| {
                let rec go = |x: List<'a>, y: List<'a>| -> bool select (x, y) {
                    ([<>], [<>]) => true,
                    ([<h, t..>], [<g, u..>]) => select h == g {
                        true => go(t, u),
                        false => false
                    },
                    _ => false
                };
                go(a.0, b.0)
            }
        };
        let u: Any = Stack([<1, 2>]);
        let v: Any = Stack([<"a">]);
        (Stack([<1, 2>]) == Stack([<1, 2>]), Stack([<1, 2>]) == Stack([<1, 3>]), u == v)
    }"#,
    prints("[true, false, false]")
);

run!(
    d100_eq_parametric_inner_function_captures_the_payload,
    r#"{
        type T<'a: Discernible> = Abstract<'a>;
        impl<'a: Discernible> Eq for T<'a> {
            let eq = |a, b| { let av = a.0; let f = |x: 'b| (x, av); f(1).1 == b.0 }
        };
        let u: Any = T(1);
        let v: Any = T("1");
        (T(1) == T(1), T(1) == T(2), u == v)
    }"#,
    prints("[true, false, false]")
);

run!(
    d100_eq_parametric_labelled_default_reads_the_payload,
    r#"{
        type T<'a: Discernible> = Abstract<'a>;
        impl<'a: Discernible> Eq for T<'a> {
            let eq = |a, b| { let f = |#d: 'a = a.0, x: 'a| d == x; f(b.0) }
        };
        let u: Any = T(1);
        let v: Any = T("1");
        (T(1) == T(1), T(1) == T(2), u == v)
    }"#,
    prints("[true, false, false]")
);

// `Eq::eq` and `Ord::cmp` test no member of a union, so one whose members
// share a runtime form is taken too, and a call's self is the union of what
// its arguments hold.
run!(
    core_comparison_methods_take_a_union,
    r#"{
        let u: [i64, string] = 1;
        let v: [i64, string] = "a";
        let x: [Array<i64>, Array<string>] = [1];
        let y: [Array<i64>, Array<string>] = ["a"];
        let same = 'a: Eq |x: 'a, y: 'a| Eq::eq(x, y);
        let app = |g: fn(a: i64, b: string) -> bool| g(1, "a");
        (
            (Ord::cmp(u, v), Ord::cmp(v, u), Eq::eq(u, v), Eq::eq(u, 1)),
            (Ord::cmp(x, y), Eq::eq(x, y), Eq::eq(x, [1])),
            (Eq::eq(1, "a"), Ord::cmp(1, 2.5), same(1, "a"), app(Eq::eq)),
        )
    }"#,
    prints(
        r#"[["Less", "Greater", false, true], ["Less", false, true], [false, "Less", false, false]]"#
    )
);

run!(
    ord_cmp_over_a_union_holding_a_function_refused,
    r#"{
        let u: [i64, fn(x: i64) -> i64] = 1;
        Ord::cmp(u, u)
    }"#,
    refused("Ord does not contain [i64, fn(x: i64) -> i64]");
    FuseExpect::None
);

// `Display::fmt` does not take every union, so a declared variable is printed
// by it only where its bound says so, and a parametric `Eq` or `Ord` method,
// whose head may not say so, writes `"[x]"`.
run!(
    d100_ord_parametric_printing_the_payload_by_display_fmt_refused,
    r#"{
        type Job<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for Job<'a> {
            let cmp = |a, b| { let p = |x| Display::fmt(x); Ord::cmp(p(a.0), p(b.0)) }
        };
        1
    }"#,
    refused("write `\"[..]\"`, which prints any value");
    FuseExpect::None
);

run!(
    d100_ord_parametric_annotated_method_printing_by_display_fmt_refused,
    r#"{
        type Job<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for Job<'a> {
            let cmp: fn(a: Job<'a>, b: Job<'a>) -> Ordering =
                |a, b| Ord::cmp(Display::fmt(a.0), Display::fmt(b.0))
        };
        1
    }"#,
    refused("write `\"[..]\"`, which prints any value");
    FuseExpect::None
);

run!(
    d100_eq_parametric_display_fmt_of_a_cross_bound_refused,
    r#"{
        let show = 'q: Display |x: 'q| Display::fmt(x);
        type T<'a: ['b, null], 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'a: ['b, null], 'b: Ordered> Eq for T<'a, 'b> {
            let eq = |a, b| show(a.0.0) == show(b.0.0)
        };
        1
    }"#,
    refused("write `\"[..]\"`, which prints any value");
    FuseExpect::None
);

run!(
    d100_eq_parametric_printing_the_payload_in_a_helper_refused,
    r#"{
        type P<'a: Ordered> = Abstract<'a>;
        let show = |x: ['q, null]| Display::fmt(x);
        impl<'a: Ordered> Eq for P<'a> { let eq = |a, b| show(a.0) == show(b.0) };
        1
    }"#,
    refused("the body needs 'q within Display, which the signature does not declare: write 'q: Display");
    FuseExpect::None
);

// The bound reaches a caller of the caller, so the union is refused there.
run!(
    display_fmt_of_an_ordered_variable_refused,
    r#"{
        let show = 'q: Ordered |x: 'q| Display::fmt(x);
        let through = |x| show(x);
        let u: [Array<i64>, Array<string>] = [1];
        through(u)
    }"#,
    refused("write 'q: Ordered + Display");
    FuseExpect::None
);

run!(
    display_fmt_of_two_declared_arrays_refused,
    r#"{
        let show = |x: [Array<'p>, Array<'q>]| Display::fmt(x);
        show([1])
    }"#,
    refused("a Display call over");
    FuseExpect::None
);

run!(
    display_fmt_of_a_bound_with_two_varying_parts_refused,
    r#"{
        let show = 'q: ([i64, string], [i64, string]) |x: 'q| Display::fmt(x);
        let through = |x| show(x);
        let u: [(i64, [i64, string]), ([i64, string], i64)] = (1, 1);
        through(u)
    }"#,
    refused("the body needs 'q within Display, which the signature does not declare");
    FuseExpect::None
);

run!(
    display_fmt_through_a_second_function_refused,
    r#"{
        let show = 'q: NoFun + Display |x: ['q, null]| Display::fmt(x);
        let through = |x| show(x);
        let u: [Array<i64>, Array<string>] = [1];
        through(u)
    }"#,
    refused("Display does not contain [Array<i64>, Array<string>]");
    FuseExpect::None
);

run!(
    display_fmt_of_a_declared_variable,
    r#"{
        type W = Abstract<i64>;
        let some = 'q: NoFun + Display |x: ['q, null]| Display::fmt(x);
        let number = 'q: Number |x: ['q, null]| Display::fmt(x);
        let few = 'q: [W, {x: i64}, (i64, string), Array<i64>] |x: 'q| Display::fmt(x);
        let tagged = 'q: [`N, `C([i64, string])] |x: 'q| Display::fmt(x);
        let through = |x| some(x);
        let tag = |x| tagged(x);
        let u: [i64, string] = 1;
        let c: [`C(i64), `C(string)] = `C(1);
        (through(u), through([1]), number(2.5), few(W(1)), few({x: 1}), few([1]), tag(c))
    }"#,
    prints(r#"["1", "[1]", "2.5", "W(1)", "{x: 1}", "[1]", "`C(1)"]"#)
);

run!(
    display_fmt_of_a_recursive_bound_refused,
    r#"{
        type Node = {v: i64, next: [Node, null]};
        let show = 'q: Node |x: 'q| Display::fmt(x);
        show({v: 1, next: null})
    }"#,
    refused("write 'q: Node + Display");
    FuseExpect::None
);

run!(
    display_fmt_of_a_bound_that_names_one_type_twice,
    r#"{
        type Node = {v: i64, next: [Node, null]};
        type Two<'a> = ('a, 'a);
        let node = 'q: Node + Display |x: 'q| Display::fmt(x);
        let two = 'q: Two<Two<i64>> |x: 'q| Display::fmt(x);
        (node({v: 1, next: null}), two(((1, 2), (3, 4))))
    }"#,
    prints(r#"["{next: null, v: 1}", "((1, 2), (3, 4))"]"#)
);

run!(
    d100_eq_parametric_display_fmt_of_unlike_members_accepted,
    r#"{
        type T<'a: [i64, string]> = Abstract<'a>;
        impl<'a: [i64, string]> Eq for T<'a> {
            let eq = |a, b| Display::fmt(a.0) == Display::fmt(b.0)
        };
        type N<'a: Number> = Abstract<Array<'a>>;
        impl<'a: Number> Eq for N<'a> {
            let eq = |a, b| Display::fmt(a.0) == Display::fmt(b.0)
        };
        type J<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Ord for J<'a> { let cmp = |a, b| Ord::cmp("[a.0]", "[b.0]") };
        let u: Any = T(1);
        let v: Any = T("1");
        let j: Any = J([1]);
        let k: Any = J(["1"]);
        (u == v, N([1]) == N([2]), k < j)
    }"#,
    prints("[true, false, true]")
);

run!(
    d100_eq_parametric_calling_display_fmt_on_param_refused,
    r#"{
        type Box<'a> = Abstract<'a>;
        impl<'a> Eq for Box<'a> { let eq = |a, b| Display::fmt(a.0) == Display::fmt(b.0) };
        1
    }"#,
    refused("the body needs 'a within Display, which the signature does not declare: write 'a: Display, or write `\"[..]\"`, which prints any value");
    FuseExpect::None
);

run!(
    d100_ord_parametric_mixed_instances_using_lt_gt_stay_acyclic,
    r#"{
        type Job<'a: Ordered> = Abstract<{a_prio: i64, payload: 'a}>;
        impl<'a: Ordered> Ord for Job<'a> {
            let cmp = |a, b| select a.0.a_prio > b.0.a_prio {
                true => `Less,
                false => select a.0.a_prio < b.0.a_prio {
                    true => `Greater,
                    false => select a.0.payload < b.0.payload {
                        true => `Less,
                        false => select a.0.payload > b.0.payload {
                            true => `Greater,
                            false => `Equal
                        }
                    }
                }
            }
        };
        let j1: Any = Job({a_prio: 3, payload: 1});
        let j2: Any = Job({a_prio: 2, payload: "a"});
        let j3: Any = Job({a_prio: 1, payload: 2});
        let sorted = array::map(
            array::sort([j3, j1, j2]),
            |v: Any| select v { Job<i64> as j => j.0.a_prio, Job<string> as j => j.0.a_prio, _ => -1 }
        );
        (j1 < j3 && j3 < j2 && j2 < j1, j1 < j2 && j2 < j3 && j1 < j3, sorted)
    }"#,
    prints("[false, true, [i64:3, i64:2, i64:1]]")
);

run!(
    d100_ord_parametric_concrete_union_select_accepted,
    r#"{
        type U<'a: [i64, string]> = Abstract<'a>;
        impl<'a: [i64, string]> Ord for U<'a> {
            let cmp = |a, b| select a.0 {
                i64 as x => select b.0 { i64 as y => Ord::cmp(x, y), string as _ => `Less },
                string as x => select b.0 { i64 as _ => `Greater, string as y => Ord::cmp(x, y) }
            }
        };
        let a: Any = U(1);
        let b: Any = U("a");
        let c: Any = U(2);
        (a < c, c < b, a < b)
    }"#,
    prints("[true, true, true]")
);

// Blocker 3 regressions: D101(a) text-order capture check catches scoped
// `select` type predicates (in blocks and modules), `P(_)` constructor
// patterns, and `let` type annotations (named and `_`) while keeping
// `let zero: P = P(0)` allowed. An annotated `let` counts when its value does
// more than build.
run!(
    core_trait_capture_below_select_type_pred_in_block_refused,
    r#"{
        type P = Abstract<i64>;
        let x: Any = 1;
        let y = select x { P as _ => 1, _ => 0 };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 + k == b.0 + k };
        y
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_select_type_pred_in_mod_refused,
    refused("captures `k`"),
    "/test.gx" => r#"
        mod m;
        let result = m::y
    "#,
    "/test/m.gx" => r#"
        type P = Abstract<i64>;
        let x: Any = 1;
        let y = select x { P as _ => 1, _ => 0 };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 + k == b.0 + k }
    "#
);

run!(
    core_trait_capture_below_select_ctor_pattern_refused,
    r#"{
        type P = Abstract<i64>;
        let x: Any = 1;
        let y = select x { P(_) => 1, _ => 0 };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 + k == b.0 + k };
        y
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_bind_type_annotation_refused,
    r#"{
        type P = Abstract<i64>;
        let x: [P, i64] = max(1, 2);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 + k == b.0 + k };
        x
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_wildcard_bind_type_annotation_refused,
    r#"{
        type P = Abstract<i64>;
        let _: [P, i64] = max(1, 2);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 + k == b.0 + k };
        P(1) == P(2)
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    d100_ord_parametric_cross_param_bound_order_independent,
    r#"{
        type Job1<'b: Ordered, 'a: ['b, null]> = Abstract<('a, 'b)>;
        impl<'b: Ordered, 'a: ['b, null]> Ord for Job1<'b, 'a> {
            let cmp = |a, b| select a.0.1 < b.0.1 {
                true => `Less,
                false => select a.0.1 > b.0.1 { true => `Greater, false => `Equal }
            }
        };
        type Job2<'a: ['b, null], 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'a: ['b, null], 'b: Ordered> Ord for Job2<'a, 'b> {
            let cmp = |a, b| select a.0.1 < b.0.1 {
                true => `Less,
                false => select a.0.1 > b.0.1 { true => `Greater, false => `Equal }
            }
        };
        type Job3<'a: Array<'b>, 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'a: Array<'b>, 'b: Ordered> Ord for Job3<'a, 'b> {
            let cmp = |a, b| select a.0.1 < b.0.1 {
                true => `Less,
                false => select a.0.1 > b.0.1 { true => `Greater, false => `Equal }
            }
        };
        type Job4<'a: ['b, null], 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'b: Ordered, 'a: ['b, null]> Ord for Job4<'a, 'b> {
            let cmp = |a, b| select a.0.1 < b.0.1 {
                true => `Less,
                false => select a.0.1 > b.0.1 { true => `Greater, false => `Equal }
            }
        };
        type Job5<'a: ['b, null], 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'b: ['a, null], 'a: Ordered> Ord for Job5<'b, 'a> {
            let cmp = |a, b| select a.0.1 < b.0.1 {
                true => `Less,
                false => select a.0.1 > b.0.1 { true => `Greater, false => `Equal }
            }
        };
        let a1: Any = Job1((null, 1));
        let b1: Any = Job1(("x", "y"));
        let a2: Any = Job2((null, 1));
        let b2: Any = Job2(("x", "y"));
        let a3: Any = Job3(([1], 1));
        let b3: Any = Job3((["x"], "y"));
        let a4: Any = Job4((null, 1));
        let b4: Any = Job4(("x", "y"));
        let a5: Any = Job5((null, 1));
        let b5: Any = Job5(("x", "y"));
        (
            a1 < b1 || b1 < a1,
            a2 < b2 || b2 < a2,
            a3 < b3 || b3 < a3,
            a4 < b4 || b4 < a4,
            a5 < b5 || b5 < a5,
        )
    }"#,
    prints("[true, true, true, true, true]")
);

run!(
    d100_ord_parametric_cross_param_bound_calls_ord_cmp,
    r#"{
        type Job<'a: ['b, null], 'b: Ordered> = Abstract<('a, 'b)>;
        impl<'a: ['b, null], 'b: Ordered> Ord for Job<'a, 'b> {
            let cmp = |a, b| Ord::cmp(b.0.1, a.0.1)
        };
        let x: Any = Job((null, 1));
        let y: Any = Job(("x", "y"));
        (Job((null, 1)) < Job((null, 2)), x < y, y < x)
    }"#,
    prints("[false, false, true]")
);

run!(
    core_trait_capture_annotated_self_constructing_let_allowed,
    r#"{
        type V = Abstract<i64>;
        let zero: V = V(0);
        impl Eq for V { let eq = |a, b| a.0 - zero.0 == b.0 - zero.0 };
        (V(1) == V(2), V(3) == V(3))
    }"#,
    prints("[false, true]")
);

run!(
    display_fmt_nested_rigid_in_union_refused,
    r#"{
        type P<'a> = Abstract<'a>;
        let h = |x: [('q, i64), null]| Display::fmt(x);
        impl<'a> Eq for P<'a> { let eq = |a, b| h((a.0, 1)) == h((b.0, 1)) };
        let f = |v: i64| v;
        let g = |v: i64| v + 1;
        P(f) == P(g)
    }"#,
    refused("write 'q: NoFun");
    FuseExpect::None
);

run!(
    display_fmt_ordered_rigid_in_union_refused,
    r#"{
        type Q<'b> = Abstract<('b, i64)>;
        impl<'b> Ord for Q<'b> { let cmp = |a, b| Ord::cmp(a.0.1, b.0.1) };
        let some = 'q: Ordered + Display |x: ['q, null]| Display::fmt(x);
        let h = 'r: Ordered + Display |y: 'r| some(y);
        h(Q((|v: i64| v, 1)))
    }"#,
    refused("write 'q: Ordered + Display + NoFun");
    FuseExpect::None
);

run!(
    display_fmt_concrete_rigid_in_union_refused,
    r#"{
        let some = 'q: Concrete + Display |x: ['q, null]| Display::fmt(x);
        some(|v: i64| v)
    }"#,
    refused("is not data");
    FuseExpect::None
);

run!(
    display_fmt_nested_data_rigid_in_union_allowed,
    r#"{
        let h = 'q: Data |x: [('q, i64), null]| Display::fmt(x);
        (h((1, 2)), h(("a", 2)), h(null))
    }"#,
    prints(r#"["(1, 2)", "(\"a\", 2)", "null"]"#)
);

run!(
    display_fmt_type_ref_union_alias_refused,
    r#"{
        type U = [Array<i64>, Array<string>];
        let u: U = [1];
        Display::fmt(u)
    }"#,
    refused("Display does not contain U");
    FuseExpect::None
);

run!(
    display_fmt_type_ref_fn_union_alias_refused,
    r#"{
        type U = [fn(x: i64) -> i64, null];
        let u: U = null;
        Display::fmt(u)
    }"#,
    refused("a Display call over U tests each member, and fn(x: i64) -> i64 is a function");
    FuseExpect::None
);

run!(
    user_trait_nested_rigid_in_union_refused,
    r#"{
        trait Show { #[pure] val show: fn(self) -> string };
        impl<'a> Show for ('a, i64) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        type P<'a> = Abstract<'a>;
        let h = |x: [('q, i64), null]| Show::show(x);
        impl<'a> Eq for P<'a> { let eq = |a, b| h((a.0, 1)) == h((b.0, 1)) };
        let f = |v: i64| v;
        let g = |v: i64| v + 1;
        P(f) == P(g)
    }"#,
    refused("does not implement Show");
    FuseExpect::None
);

run!(
    user_trait_nested_rigid_in_rigid_union_bound_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a, 'b> Show for ('a, 'b) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        let h = 'r: [('q, i64), null] |x: 'r| Show::show(x);
        let f = |v: i64| v;
        h((f, 1))
    }"#,
    refused("does not declare");
    FuseExpect::None
);

run!(
    user_trait_array_any_in_rigid_union_bound_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for Array<'a> { let show = |_| "arr" };
        impl Show for null { let show = |_| "null" };
        let h = 'r: [Array<Any>, null] |x: 'r| Show::show(x);
        let u: [Array<fn(v: i64) -> i64>, null] = [|v: i64| v];
        h(u)
    }"#,
    refused("does not declare");
    FuseExpect::None
);

run!(
    user_trait_nested_data_rigid_in_union_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a, 'b> Show for ('a, 'b) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        let h = 'q: Data |x: [('q, i64), null]| Show::show(x);
        let g = 'q: Data, 'r: [('q, i64), null] |x: 'r| Show::show(x);
        let n: [(i64, i64), null] = null;
        (h((1, 2)), h(n), g(("a", 2)), g(null))
    }"#,
    prints(r#"["pair", "null", "pair", "null"]"#)
);

run!(
    display_fmt_mut_ref_crossing_union_impl_bound_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a: Display> Show for &mut 'a { let show = |r| Display::fmt(*r) };
        let h = 'b: &mut [Array<i64>, Array<string>] |r: 'b| Show::show(r);
        let mut u: [Array<i64>, Array<string>] = [1];
        h(&mut u)
    }"#,
    refused("does not declare");
    FuseExpect::None
);

run!(
    display_fmt_type_ref_valid_union_alias_allowed,
    r#"{
        type U = [i64, string];
        let u: U = 1;
        Display::fmt(u)
    }"#,
    prints(r#""1""#)
);

run!(
    pure_method_rigid_fn_bounded_param_reaches_state_refused,
    r#"{
        let apply = 'a: fn(x: i64) -> i64 |f: 'a, x: i64| array::fold([x], 0, |acc, v| acc + f(v));
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[apply(|x| count(x), w.0)]" };
        "[W(1)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_rigid_fn_bounded_param_pure_allowed,
    r#"{
        let apply = 'a: fn(x: i64) -> i64 |f: 'a, x: i64| array::fold([x], 0, |acc, v| acc + f(v));
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[apply(|x| x + 1, w.0)]" };
        "[W(1)]"
    }"#,
    prints(r#""2""#)
);

run!(
    pure_method_widened_self_reaches_impure_member_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[x]>" };
        impl Show for string { let show = |s| "<[count(s)]>" };
        trait Pair { val pair: fn(self, other: self) -> string };
        impl<'a: Show> Pair for Array<'a> { let pair = |a, b| Show::show(b[0]$) };
        type W = Abstract<i64>;
        let y: Array<[i64, string]> = ["hi"];
        impl Display for W { let fmt = |w| Pair::pair([w.0], y) };
        "[W(1)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_eq_widened_self_compares_ref_refused,
    r#"{
        let mut st = 1;
        type D = Abstract<(i64, &i64)>;
        impl Display for D { let fmt = |d| "[Eq::eq(d.0.0, d.0.1)]" };
        "[D((1, &st))]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_widened_self_empty_first_arg_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[x]>" };
        trait Pair { val pair: fn(self, other: self) -> string };
        impl<'a: Show> Pair for Array<'a> { let pair = |a, b| Show::show(b[0]$) };
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| Pair::pair([], [w.0]) };
        "[W(7)]"
    }"#,
    prints(r#""<7>""#)
);

impl_calls_a_module_checked_beside_it! {
    impl_leaves_out_fn_default_of_a_module_beside_it_refused:
        "let h = |#f = |x| count(x), x| f(x)",
        "val h: fn(?#f: fn(x: i64) -> i64, x: i64) -> i64;",
        "b::h(n)" => refused(IMPURE_FMT), None;
    impl_gives_fn_default_of_a_module_beside_it:
        "let h = |#f = |x| count(x), x| f(x)",
        "val h: fn(?#f: fn(x: i64) -> i64, x: i64) -> i64;",
        "b::h(#f: |x| x + 1, n)" => prints("\"4 4\""), Jit;
    impl_gives_pure_fn_to_a_module_beside_it:
        "let apply = |f, x| f(x)",
        "val apply: fn(f: fn(x: i64) -> i64, x: i64) -> i64;",
        "b::apply(|x| x + 1, n)" => prints("\"4 4\""), Jit;
    impl_hands_abstract_boxed_state_to_a_module_beside_it_refused:
        "let call_box = |Box(f), x| f(x)",
        "type Box<'a> = Abstract<'a>;\nval call_box: fn(b: Box<fn(x: i64) -> i64>, x: i64) -> i64;",
        "b::call_box(b::Box(|x| count(x)), n)" => refused(IMPURE_FMT), None;
}

run!(
    impl_hands_opaque_abstract_state_to_a_module_beside_it_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod b;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/b.gxi" => "type Opq;\nval mk_opq: fn(f: fn(x: i64) -> i64) -> Opq;\nval call_opq: fn(o: Opq, x: i64) -> i64;",
    "/test/b.gx" => "type Opq = Abstract<fn(x: i64) -> i64>;\nlet mk_opq = |f| Opq(f);\nlet call_opq = |Opq(f), x| f(x)",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => "use super::b;\nlet o = b::mk_opq(|x| count(x));\ntype W = Abstract<i64>;\nimpl Display for W { let fmt = |w| \"[b::call_opq(o, w.0)]\" };\nlet mk = |x: i64| W(x)"
    ; FuseExpect::None
);

run!(
    pure_method_rigid_discernible_helper_compares_refs_refused,
    r#"{
        let same = 'b: Discernible |x: 'b, y: 'b| x == y;
        let mut st = 1;
        type D = Abstract<&i64>;
        impl Display for D { let fmt = |d| "[same(d.0, d.0)]" };
        "[D(&st)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_rigid_discernible_helper_compares_values_allowed,
    r#"{
        let same = 'b: Discernible |x: 'b, y: 'b| x == y;
        type D = Abstract<i64>;
        impl Display for D { let fmt = |d| "[same(d.0, d.0)]" };
        "[D(3)]"
    }"#,
    prints(r#""true""#)
);

run!(
    core_trait_capture_below_dynamic_module_use_refused,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(11);
        mod d dynamic {
            sig { use core; use super::P; use super::p1; use super::p2; val r: bool };
            source "let r = p1 == p2"
        };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        d::r
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_dynamic_module_type_only_import_refused,
    r#"{
        type P = Abstract<i64>;
        mod d dynamic {
            sig { use core; use super::P; val r: bool };
            source "let r = P(1) == P(11)"
        };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        d::r
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_dynamic_module_trait_import_refused,
    r#"{
        trait T { val m: fn(self) -> bool };
        type P = Abstract<i64>;
        mod d dynamic {
            sig { use core; use super::T; val r: bool };
            source "let r = T::m(1)"
        };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        impl T for i64 { let m = |x| P(x) == P(11) };
        d::r
    }"#,
    refused("captures `k`");
    FuseExpect::None
);

run!(
    core_trait_capture_below_unrelated_dynamic_module_allowed,
    r#"{
        type P = Abstract<i64>;
        mod d dynamic {
            sig { use core; val r: i64 };
            source "let r = 1 + 2"
        };
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        (d::r, P(1) == P(11), P(1) == P(2))
    }"#,
    prints("[i64:3, true, false]")
);

run!(
    core_trait_capture_above_dynamic_module_use_allowed,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(11);
        let k = 10;
        mod d dynamic {
            sig { use core; use super::P; use super::p1; use super::p2; val r: bool };
            source "let r = p1 == p2"
        };
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        (d::r, P(1) == P(2))
    }"#,
    prints("[true, false]")
);

run!(
    pure_method_calls_trait_method_with_method_type_param,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[x]>" };
        trait Helper { val go: fn<'b: Show>(self, x: 'b) -> string };
        impl Helper for i64 { let go = |s, x| Show::show(x) };
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| Helper::go(w.0, w.0) };
        "[W(7)]"
    }"#,
    prints(r#""<7>""#)
);

run!(
    pure_method_calls_trait_method_with_impure_method_type_param_refused,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "<[x]>" };
        impl Show for string { let show = |s| "<[count(s)]>" };
        trait Helper { val go: fn<'b: Show>(self, x: 'b) -> string };
        impl Helper for i64 { let go = |s, x| Show::show(x) };
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| Helper::go(w.0, "hi") };
        "[W(7)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

async fn private_ord_in_dynamic_module_first_load_does_not_warn(
    mode: Mode,
) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let compiled = ctx
        .rt
        .compile(literal!(
            r#"{
                let st = mod d dynamic {
                    sig { use core; val r: bool };
                    source "type P = Abstract<i64>; impl Ord for P { let cmp = |a, b| Ord::cmp(b.0, a.0) }; let r = P(1) < P(2)"
                };
                select st {
                    null as _ => d::r,
                    error as _ => true
                }
            }"#
        ))
        .await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut last = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let graphix_compiler::rt::GXEvent::Updated(id, v) = e
                && id == eid
            {
                last = Some(v);
            }
        }
    }
    ctx.shutdown().await;
    match last {
        Some(Value::Bool(false)) => Ok(()),
        other => anyhow::bail!("expected Value::Bool(false), got {other:?}"),
    }
}

modes!(private_ord_in_dynamic_module_first_load_does_not_warn);

async fn private_ord_in_static_module_with_gxi_does_not_warn(mode: Mode) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let mut files = ahash::AHashMap::new();
    files.insert(
        netidx_core::path::Path::from("/test.gx"),
        graphix_compiler::expr::VfsEntry::from(literal!("mod m;\nlet result = m::r")),
    );
    files.insert(
        netidx_core::path::Path::from("/test/m.gxi"),
        graphix_compiler::expr::VfsEntry::from(literal!("val r: bool;")),
    );
    files.insert(
        netidx_core::path::Path::from("/test/m.gx"),
        graphix_compiler::expr::VfsEntry::from(literal!(
            "type P = Abstract<i64>;\nimpl Ord for P { let cmp = |a, b| Ord::cmp(b.0, a.0) };\nlet r = P(1) < P(2)"
        )),
    );
    let root = graphix_compiler::expr::VfsResolver::new(files);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![root], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let compiled = ctx.rt.compile(literal!("{ mod test; test::result }")).await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut last = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let graphix_compiler::rt::GXEvent::Updated(id, v) = e
                && id == eid
            {
                last = Some(v);
            }
        }
    }
    ctx.shutdown().await;
    match last {
        Some(Value::Bool(false)) => Ok(()),
        other => anyhow::bail!("expected Value::Bool(false), got {other:?}"),
    }
}

modes!(private_ord_in_static_module_with_gxi_does_not_warn);

#[tokio::test(flavor = "current_thread")]
async fn sibling_module_diamond_chain_display_check_is_linear() -> Result<()> {
    const N: usize = 25;
    let run_chain = |impure: bool| async move {
        let (tx, _rx) = mpsc::channel(100);
        let mut files = ahash::AHashMap::new();
        let mut top = String::new();
        for i in 0..N {
            top.push_str(&format!("mod m{i};\n"));
            files.insert(
                netidx_core::path::Path::from(format!("/test/m{i}.gxi")),
                graphix_compiler::expr::VfsEntry::from(ArcStr::from(
                    "val a: fn(x: i64) -> i64;\nval b: fn(x: i64) -> i64;",
                )),
            );
            let body = if i == 0 {
                if impure {
                    "let a = |x| count(x);\nlet b = |x| x + 1".to_string()
                } else {
                    "let a = |x| x + 1;\nlet b = |x| x + 2".to_string()
                }
            } else {
                let p = i - 1;
                format!(
                    "use super::m{p};\nlet a = |x| m{p}::a(x) + m{p}::b(x);\nlet b = |x| m{p}::a(x) + m{p}::b(x)"
                )
            };
            files.insert(
                netidx_core::path::Path::from(format!("/test/m{i}.gx")),
                graphix_compiler::expr::VfsEntry::from(ArcStr::from(body)),
            );
        }
        top.push_str("mod last;\nlet result = last::run(1)");
        files.insert(
            netidx_core::path::Path::from("/test.gx"),
            graphix_compiler::expr::VfsEntry::from(ArcStr::from(top)),
        );
        files.insert(
            netidx_core::path::Path::from("/test/last.gxi"),
            graphix_compiler::expr::VfsEntry::from(literal!(
                "val run: fn(x: i64) -> string;"
            )),
        );
        let prev = N - 1;
        files.insert(
            netidx_core::path::Path::from("/test/last.gx"),
            graphix_compiler::expr::VfsEntry::from(ArcStr::from(format!(
                "use super::m{prev};\ntype W = Abstract<i64>;\nimpl Display for W {{ let fmt = |w| \"[m{prev}::a(w.0) + m{prev}::b(w.0)]\" }};\nlet run = |x| \"[W(x)]\""
            ))),
        );
        let root = graphix_compiler::expr::VfsResolver::new(files);
        let ctx = TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![root], |_| {})?)
            .await?;
        let t0 = std::time::Instant::now();
        let res =
            ctx.rt.check(Load::Text(literal!("{ mod test; test::result }")), None).await;
        let elapsed = t0.elapsed();
        ctx.shutdown().await;
        Ok::<_, anyhow::Error>((res.map(|_| ()), elapsed))
    };
    let (ok_res, ok_elapsed) = run_chain(false).await?;
    ok_res?;
    assert!(
        ok_elapsed < std::time::Duration::from_secs(10),
        "pure N={N} diamond took {ok_elapsed:?}"
    );
    let (err_res, err_elapsed) = run_chain(true).await?;
    let err = format!("{:#}", err_res.expect_err("impure N=25 diamond must be refused"));
    assert!(err.contains(IMPURE_FMT), "unexpected error: {err}");
    assert!(
        err_elapsed < std::time::Duration::from_secs(10),
        "impure N={N} diamond took {err_elapsed:?}"
    );
    Ok(())
}

run!(
    pure_method_captures_impure_trait_initialized_binding_direct_refused,
    r#"{
        trait Gen { val gen: fn(self) -> i64 };
        impl Gen for i64 { let gen = |x| count(x) };
        let b = Gen::gen(1);
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[w.0 + b]" };
        "[W(1)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_captures_impure_trait_initialized_binding_through_helper_refused,
    r#"{
        trait Gen { val gen: fn(self) -> i64 };
        impl Gen for i64 { let gen = |x| count(x) };
        let b = Gen::gen(1);
        let h = |x: i64| x + b;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[h(w.0)]" };
        "[W(1)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    pure_method_captures_pure_trait_initialized_binding_allowed,
    r#"{
        trait Gen { val gen: fn(self) -> i64 };
        impl Gen for i64 { let gen = |x| x + 1 };
        let b = Gen::gen(1);
        let h = |x: i64| x + b;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[h(w.0)]" };
        "[W(1)]"
    }"#,
    prints(r#""3""#)
);

async fn pure_method_in_dynamic_module_captures_host_varying_helper_refused(
    mode: Mode,
) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
        ctx.control.set_par_mode(mode.par())
    })?)
    .await?;
    let compiled = ctx
        .rt
        .compile(literal!(
            r##"{
                let mut v = 10;
                v <- 12;
                let b = v + 0;
                let h = |x: i64| x + b;
                let st = mod d dynamic {
                    sig { use core; use super::h; val out: string };
                    source r#"type W = Abstract<i64>; impl Display for W { let fmt = |w| "FMT:[h(w.0)]" }; let out = "[W(0)]""#
                };
                select st {
                    error as e => select e.0 { `DynamicLoadError(msg) => msg },
                    null as _ => d::out
                }
            }"##
        ))
        .await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut val = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let graphix_compiler::rt::GXEvent::Updated(id, v) = e
                && id == eid
            {
                val = Some(v);
            }
        }
    }
    ctx.shutdown().await;
    match val {
        Some(Value::String(s)) if s.contains(IMPURE_FMT) => Ok(()),
        other => {
            anyhow::bail!("expected DynamicLoadError mentioning #[pure], got {other:?}")
        }
    }
}

modes!(pure_method_in_dynamic_module_captures_host_varying_helper_refused);

run!(
    rev1229_12_nullable_generic_refusal_names_no_fun,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for null { let show = |x| "null" };
        let f = 'a: Show |x: ['a, null]| Show::show(x);
        f(1)
    }"#,
    refused("write 'a: Show + NoFun");
    FuseExpect::None
);

run!(
    rev1229_12_nullable_generic_with_no_fun_admits_non_cast_abstract,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for null { let show = |x| "null" };
        type C = Abstract<i64>;
        impl Show for C { let show = |x| "c[x.0]" };
        type H = Abstract<fn(x: i64) -> i64>;
        impl Show for H { let show = |x| "h" };
        let f = 'a: Show + NoFun |x: ['a, null]| Show::show(x);
        "[f(1)] [f(C(2))] [f(H(|x| x))] [f(null)]"
    }"#,
    is(Value::from("i1 c2 h null"))
);

run!(
    rev1229_12_nullable_generic_impl_refusal_names_no_fun,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for null { let show = |x| "null" };
        type Row<'a> = Abstract<{cell: ['a, null], n: i64}>;
        impl<'a: Show> Show for Row<'a> { let show = |r| "[r.0.n]: [Show::show(r.0.cell)]" };
        let row: Row<i64> = Row({cell: 3, n: 1});
        Show::show(row)
    }"#,
    refused("write 'a: Show + NoFun");
    FuseExpect::None
);

run!(
    rev1229_12_nullable_generic_impl_with_no_fun_accepted,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for null { let show = |x| "null" };
        type C = Abstract<i64>;
        impl Show for C { let show = |x| "c[x.0]" };
        type Row<'a> = Abstract<{cell: ['a, null], n: i64}>;
        impl<'a: Show + NoFun> Show for Row<'a> { let show = |r| "[r.0.n]: [Show::show(r.0.cell)]" };
        let r1: Row<i64> = Row({cell: 3, n: 1});
        let r2: Row<C> = Row({cell: C(2), n: 2});
        let r3: Row<C> = Row({cell: null, n: 3});
        "[Show::show(r1)] | [Show::show(r2)] | [Show::show(r3)]"
    }"#,
    is(Value::from("1: i3 | 2: c2 | 3: null"))
);

run!(
    rev1229_12_hole_through_a_function_refused_without_no_fun,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for fn(x: i64) -> i64 { let show = |x| "fn" };
        impl Show for null { let show = |x| "null" };
        let f = 'a: Show + NoFun |x: ['a, null]| Show::show(x);
        let through = 'b: Show |x: 'b| f(x);
        through(|x: i64| x)
    }"#,
    refused("add NoFun to the bound of 'b");
    FuseExpect::None
);

run!(
    rev1229_12_hole_through_a_function_refuses_fn_at_call,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i[x]" };
        impl Show for fn(x: i64) -> i64 { let show = |x| "fn" };
        impl Show for null { let show = |x| "null" };
        let f = 'a: Show + NoFun |x: ['a, null]| Show::show(x);
        let through = 'b: Show + NoFun |x: 'b| f(x);
        through(|x: i64| x)
    }"#,
    refused("must be NoFun here");
    FuseExpect::None
);

run!(
    rev1229_12_hole_impl_eq_structural_refusal_names_no_fun,
    r#"{
        trait Show { #[pure] val show: fn(self) -> string };
        impl<'a> Show for ('a, i64) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        type P<'a> = Abstract<'a>;
        let h = |x: [('q, i64), null]| Show::show(x);
        impl<'a> Eq for P<'a> { let eq = |a, b| h((a.0, 1)) == h((b.0, 1)) };
        let f = |v: i64| v;
        let g = |v: i64| v + 1;
        P(f) == P(g)
    }"#,
    refused("write 'q: NoFun");
    FuseExpect::None
);

run!(
    rev1229_12_hole_impl_eq_with_no_fun_runs_custom_eq_and_refuses_fn,
    r#"{
        trait Show { #[pure] val show: fn(self) -> string };
        impl<'a> Show for ('a, i64) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        type P<'a: NoFun> = Abstract<'a>;
        let h = 'q: NoFun |x: [('q, i64), null]| Show::show(x);
        impl<'a: NoFun> Eq for P<'a> { let eq = |a, b| h((a.0, 1)) == h((b.0, 1)) };
        type C = Abstract<i64>;
        (P(1) == P(2), P(C(1)) == P(C(2)))
    }"#,
    prints("[true, true]")
);

run!(
    rev1229_12_hole_impl_eq_with_no_fun_refuses_fn_instantiation,
    r#"{
        trait Show { #[pure] val show: fn(self) -> string };
        impl<'a> Show for ('a, i64) { let show = |p| "pair" };
        impl Show for null { let show = |_| "null" };
        type P<'a: NoFun> = Abstract<'a>;
        let h = 'q: NoFun |x: [('q, i64), null]| Show::show(x);
        impl<'a: NoFun> Eq for P<'a> { let eq = |a, b| h((a.0, 1)) == h((b.0, 1)) };
        let f = |v: i64| v;
        P(f) == P(f)
    }"#,
    refused("must be NoFun here");
    FuseExpect::None
);

run!(
    rev1229_12_data_bounds_imply_no_fun_and_rigid_union_with_no_fun_works,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for Array<'a> { let show = |_| "arr" };
        impl Show for null { let show = |_| "null" };
        let f = 'a: NoFun |x: 'a| x;
        let from_data = 'a: Data |x: 'a| f(x);
        let from_conc = 'a: Concrete |x: 'a| f(x);
        let from_pack = 'a: PackData |x: 'a| f(x);
        let from_json = 'a: JsonData |x: 'a| f(x);
        let from_toml = 'a: TomlData |x: 'a| f(x);
        let h = 'q: NoFun, 'r: [Array<'q>, null] |x: 'r| Show::show(x);
        let a: Array<i64> = [1];
        (from_data(1), from_conc(2), from_pack(3), from_json(4), from_toml(5), h(a), h(null))
    }"#,
    prints(r#"[i64:1, i64:2, i64:3, i64:4, i64:5, "arr", "null"]"#)
);

run!(
    rev1229_12_no_fun_refuses_nested_rigid_and_late_fn_write,
    r#"{
        let f = 'a: NoFun |x: 'a| x;
        let g = 'b: Any |y: Array<'b>| f(y);
        g([|v: i64| v])
    }"#,
    refused("add NoFun to the bound of 'b");
    FuseExpect::None
);

run!(
    rev1229_12_no_fun_refuses_late_fn_write_into_array,
    r#"{
        let mut z = never();
        let f = 'a: NoFun |x: 'a| x;
        let _ = f([z]);
        z <- |v: i64| v;
        0
    }"#,
    refused("must be NoFun here");
    FuseExpect::None
);

run!(
    rev1229_12_one_number_does_not_imply_no_fun,
    r#"{
        let f = 'a: NoFun |x: 'a| x;
        let g = 'b: OneNumber |x: 'b| f(x);
        g(|v: i64| v)
    }"#,
    refused("add NoFun to the bound of 'b");
    FuseExpect::None
);

run!(
    rev1229_12_no_fun_gxi_interface_must_be_declared,
    refused("the implementation requires 'a: NoFun, which the signature does not declare"),
    "/test.gx" => "mod m; let result = m::f(1)",
    "/test/m.gxi" => "val f: fn<'a: Any>(x: 'a) -> 'a;",
    "/test/m.gx" => "let f = 'q: NoFun |x: 'q| -> 'q x"
    ; FuseExpect::None
);

run!(
    rev1229_12_no_fun_gxi_interface_accepts_declared_and_non_cast_abstract,
    is(Value::from("c7 null")),
    "/test.gx" => r#"
        mod m;
        type C = Abstract<i64>;
        impl m::Show for C { let show = |c| "c[c.0]" };
        let result = "[m::f(C(7))] [m::f(null)]"
    "#,
    "/test/m.gxi" => r#"
        trait Show { val show: fn(self) -> string };
        val f: fn<'a: Show + NoFun>(x: ['a, null]) -> string;
    "#,
    "/test/m.gx" => r#"
        impl Show for null { let show = |_| "null" };
        let f = 'a: Show + NoFun |x: ['a, null]| Show::show(x)
    "#
);

#[tokio::test(flavor = "current_thread")]
async fn rev1229_13_mutually_recursive_trait_methods_scale_polynomially() -> Result<()> {
    const N: usize = 10;
    let run_clique = |impure: bool| async move {
        let (tx, _rx) = mpsc::channel(100);
        let mut src = String::from("trait S { val s: fn(self) -> string };\n");
        for i in 0..N {
            let fields = (0..N)
                .map(|j| format!("k{j}: Array<T{j}>"))
                .collect::<Vec<_>>()
                .join(", ");
            src.push_str(&format!("type T{i} = Abstract<{{{fields}, v: i64}}>;\n"));
        }
        for i in 0..N {
            let calls = (0..N)
                .map(|j| format!(" [array::map(t.0.k{j}, |x| S::s(x))]"))
                .collect::<String>();
            let head = if impure && i == N - 1 { "[count(t.0.v)]" } else { "[t.0.v]" };
            src.push_str(&format!(
                "impl S for T{i} {{ let s = |t| \"{head}{calls}\" }};\n"
            ));
        }
        src.push_str("impl Display for T0 { let fmt = |t| S::s(t) };\n");
        let empty = (0..N).map(|j| format!("k{j}: []")).collect::<Vec<_>>().join(", ");
        src.push_str(&format!("let result = \"[T0({{{empty}, v: 1}})]\""));
        let ctx =
            TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![], |_| {})?).await?;
        let t0 = std::time::Instant::now();
        let res = ctx.rt.check(Load::Text(ArcStr::from(src)), None).await;
        let elapsed = t0.elapsed();
        ctx.shutdown().await;
        Ok::<_, anyhow::Error>((res.map(|_| ()), elapsed))
    };
    let (ok_res, ok_elapsed) = run_clique(false).await?;
    ok_res?;
    assert!(
        ok_elapsed < std::time::Duration::from_secs(5),
        "pure N={N} clique took {ok_elapsed:?}"
    );
    let (err_res, err_elapsed) = run_clique(true).await?;
    let err = format!("{:#}", err_res.expect_err("impure N=10 clique must be refused"));
    assert!(err.contains(IMPURE_FMT), "unexpected error: {err}");
    assert!(
        err_elapsed < std::time::Duration::from_secs(5),
        "impure N={N} clique took {err_elapsed:?}"
    );
    Ok(())
}

run!(
    rev1229_14_sibling_opaque_abstract_accessor_allowed,
    is(Value::from("Wn")),
    "/test.gx" => "mod b;\nmod a;\nlet result = \"[a::mk(1)]\"",
    "/test/b.gxi" => "type T;\nval mk: fn(n: string, f: fn(x: i64) -> i64) -> T;\nval name: fn(t: T) -> string;",
    "/test/b.gx" => "type T = Abstract<{name: string, f: fn(x: i64) -> i64}>;\nlet mk = |n, f| T({name: n, f});\nlet name = |t| t.0.name",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => "use super::b;\ntype W = Abstract<b::T>;\nimpl Display for W { let fmt = |w| \"W[b::name(w.0)]\" };\nlet mk = |x: i64| W(b::mk(\"n\", |x| x))"
    ; FuseExpect::None
);

run!(
    rev1229_14_sibling_opaque_abstract_destructuring_caller_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod b;\nmod a;\nlet result = \"[a::mk(1)]\"",
    "/test/b.gxi" => "type T;\nval mk: fn(n: string, f: fn(x: i64) -> i64) -> T;\nval run: fn(t: T, x: i64) -> string;",
    "/test/b.gx" => "type T = Abstract<{name: string, f: fn(x: i64) -> i64}>;\nlet mk = |n, f| T({name: n, f});\nlet run = |T({name, f}), x| \"[name][f(x)]\"",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => "use super::b;\ntype W = Abstract<b::T>;\nimpl Display for W { let fmt = |w| \"W[b::run(w.0, 1)]\" };\nlet mk = |x: i64| W(b::mk(\"n\", |x| count(x)))"
    ; FuseExpect::None
);

run!(
    rev1229_15_sibling_default_captured_in_let_allowed,
    is(Value::from("W5")),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| x + 1",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        let d = |#f = |y: i64| m0::h0(y), x: i64| f(x);
        let k = d(1);
        let h = |x: i64| x + k;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        let mk = |x: i64| W(x)
    "#
);

run!(
    rev1229_15_sibling_default_captured_in_let_impure_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| count(x)",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        let d = |#f = |y: i64| m0::h0(y), x: i64| f(x);
        let k = d(1);
        let h = |x: i64| x + k;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        let mk = |x: i64| W(x)
    "#
    ; FuseExpect::None
);

run!(
    rev1229_15_captured_untraced_init_refusal_names_binding_and_init,
    r#"{
        let cfg = {f: |x: i64| x + 1, n: 3};
        let b = cfg.f(1);
        let h = |x: i64| x + b;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "P([h(w.0)])" };
        "[W(1)]"
    }"#,
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            msg.contains(IMPURE_FMT)
                && msg.contains("reads binding `b`")
                && msg.contains("`cfg.f(1)`")
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    rev1229_16_method_bound_only_type_variable_allowed,
    r#"{
        trait S { val s: fn(self) -> i64 };
        impl S for i64 { let s = |x| x };
        trait T { val m: fn<'b: S, 'c: Array<'b>>(self, x: 'c) -> i64 };
        impl T for i64 { let m = |s, x| S::s(x[0]$) };
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[T::m(w.0, [2])]" };
        "[W(1)]"
    }"#,
    is(Value::from("2"))
);

run!(
    rev1229_16_method_bound_only_type_variable_impure_refused,
    r#"{
        trait S { val s: fn(self) -> i64 };
        impl S for i64 { let s = |x| count(x) };
        trait T { val m: fn<'b: S, 'c: Array<'b>>(self, x: 'c) -> i64 };
        impl T for i64 { let m = |s, x| S::s(x[0]$) };
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "[T::m(w.0, [2])]" };
        "[W(1)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    rev1229_16_sibling_default_calls_sibling_allowed,
    is(Value::from("W4")),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| x + 1",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        let d = |#f = |y: i64| m0::h0(y), x: i64| f(x);
        let h = |x: i64| d(x);
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        let mk = |x: i64| W(x)
    "#
);

run!(
    rev1229_16_sibling_default_calls_sibling_impure_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| count(x)",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        let d = |#f = |y: i64| m0::h0(y), x: i64| f(x);
        let h = |x: i64| d(x);
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        let mk = |x: i64| W(x)
    "#
    ; FuseExpect::None
);

run!(
    rev1229_16_sibling_alias_chain_allowed,
    is(Value::from("W4")),
    "/test.gx" => "mod m0;\nmod m1;\nmod m2;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| x + 1",
    "/test/m1.gxi" => "val g: fn(x: i64) -> i64;",
    "/test/m1.gx" => "use super::m0;\nlet g = m0::h0",
    "/test/m2.gxi" => "val g2: fn(x: i64) -> i64;",
    "/test/m2.gx" => "use super::m1;\nlet g2 = m1::g",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m2;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[m2::g2(w.0)]" };
        let mk = |x: i64| W(x)
    "#
);

run!(
    rev1229_16_sibling_alias_impure_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod m0;\nmod m1;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| count(x)",
    "/test/m1.gxi" => "val g: fn(x: i64) -> i64;",
    "/test/m1.gx" => "use super::m0;\nlet g = m0::h0",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m1;
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[m1::g(w.0)]" };
        let mk = |x: i64| W(x)
    "#
    ; FuseExpect::None
);

run!(
    rev1229_17_impl_ordered_var_compare_allowed,
    r#"{
        type D<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Display for D<'a> { let fmt = |d| "[d.0 == d.0]" };
        "[D(3)]"
    }"#,
    is(Value::from("true"))
);

run!(
    rev1229_17_impl_ordered_var_ref_arg_refused,
    r#"{
        let mut st = 1;
        type D<'a: Ordered> = Abstract<'a>;
        impl<'a: Ordered> Display for D<'a> { let fmt = |d| "[d.0 == d.0]" };
        "[D(&st)]"
    }"#,
    refused("must be Ordered here");
    FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_function_called_above_capture_refused,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f = |x: i64| {
            mod d dynamic {
                sig { use core; use super::p1; use super::p2; val r: bool };
                source "let r = p1 == p2"
            };
            d::r
        };
        let r0 = f(1);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        r0
    }"#,
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            msg.contains("captures `k`") && msg.contains("`f(1)`")
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_function_called_below_capture_allowed,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f = |x: i64| {
            mod d dynamic {
                sig { use core; use super::p1; use super::p2; val r: bool };
                source "let r = p1 == p2"
            };
            d::r
        };
        let k = 10;
        let r0 = f(1);
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        r0
    }"#,
    is(Value::Bool(false))
);

run!(
    rev1229_19_dispatch_empty_variant_member_at_concrete_call_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for `Some('a) { let show = |x| "some" };
        impl Show for `None { let show = |x| "none" };
        let f = 'a: NoFun |x: [`Some('a), `None]| Show::show(x);
        "[f(`Some(1))] [f(`None)]"
    }"#,
    is(Value::from("some none"))
);

run!(
    rev1229_19_dispatch_empty_tuple_member_narrows_to_scalar_and_all_empty_bottoms,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'a> Show for ('a, i64) { let show = |x| "tup" };
        impl Show for i64 { let show = |x| "i[x]" };
        impl<'a> Show for `Some('a) { let show = |x| "some" };
        impl<'a> Show for `Err('a) { let show = |x| "err" };
        let f = 'a: NoFun |x: [('a, i64), i64]| Show::show(x);
        let g = 'a: NoFun |x: [`Some('a), `Err('a)]| Show::show(x);
        let _ = g(never());
        "[f((true, 1))] [f(42)]"
    }"#,
    is(Value::from("tup i42"))
);

run!(
    rev1230_02_generic_eq_discernible_allowed,
    r#"{
        type Opt<'a: Discernible> = Abstract<[`None, `Some('a)]>;
        impl<'a: Discernible> Eq for Opt<'a> { let eq = |a, b| a.0 == b.0 };
        type Ne<'a: Discernible> = Abstract<['a, null]>;
        impl<'a: Discernible> Eq for Ne<'a> {
            let eq = |a, b| select (a.0 == null, b.0 == null) {
                (true, true) => true,
                (false, false) => !(a.0 != b.0),
                _ => false
            }
        };
        (
            Opt(`Some(1)) == Opt(`Some(1)),
            Opt(`Some("a")) == Opt(`Some("b")),
            Ne(1) == Ne(1),
            Ne(1) == Ne(null)
        )
    }"#,
    prints("[true, false, true, false]")
);

run!(
    rev1230_02_generic_eq_discernible_with_eq_only_abstract_allowed,
    r#"{
        type P = Abstract<{n: i64, f: fn(x: i64) -> i64}>;
        impl Eq for P { let eq = |a, b| a.0.n == b.0.n };
        type Opt<'a: Discernible> = Abstract<['a, null]>;
        impl<'a: Discernible> Eq for Opt<'a> { let eq = |a, b| a.0 == b.0 };
        let p = P({n: 1, f: |x| x});
        Opt(p) == Opt(p)
    }"#,
    is(Value::Bool(true))
);

run!(
    rev1230_02_eq_bounded_display_allowed,
    r#"{
        type D<'a> = Abstract<'a>;
        impl<'a: Eq> Display for D<'a> { let fmt = |d| "[Eq::eq(d.0, d.0)]" };
        "[D(1)]"
    }"#,
    is(Value::from("true"))
);

run!(
    rev1230_02_explicit_ref_bound_eq_still_refused,
    r#"{
        let mut st = 1;
        type D<'a: &i64> = Abstract<'a>;
        impl<'a: &i64> Display for D<'a> { let fmt = |d| "[Eq::eq(d.0, d.0)]" };
        "[D(&st)]"
    }"#,
    refused(IMPURE_FMT);
    FuseExpect::None
);

run!(
    rev1230_02_ref_check_deep_dag_linear,
    r#"{
        type T0 = i64;
        type T1 = (T0, T0);
        type T2 = (T1, T1);
        type T3 = (T2, T2);
        type T4 = (T3, T3);
        type T5 = (T4, T4);
        type T6 = (T5, T5);
        type T7 = (T6, T6);
        type T8 = (T7, T7);
        type T9 = (T8, T8);
        type T10 = (T9, T9);
        type T11 = (T10, T10);
        type T12 = (T11, T11);
        type T13 = (T12, T12);
        type T14 = (T13, T13);
        type T15 = (T14, T14);
        type T16 = (T15, T15);
        type T17 = (T16, T16);
        type T18 = (T17, T17);
        type T19 = (T18, T18);
        type T20 = (T19, T19);
        type T21 = (T20, T20);
        type T22 = (T21, T21);
        type T23 = (T22, T22);
        type T24 = (T23, T23);
        type W<'a: T24> = Abstract<'a>;
        impl<'a: T24> Display for W<'a> { let fmt = |w| "[w.0 == w.0]" };
        1
    }"#,
    is(Value::I64(1));
    FuseExpect::None
);

run!(
    rev1230_03_sibling_helper_open_callback_generic_and_any_allowed,
    is(Value::from(r#"W1 C["1"] G1 A1"#)),
    "/test.gx" => "mod b;\nmod a;\nlet result = a::run(1)",
    "/test/b.gxi" => "val id: fn(x: 'q) -> string;",
    "/test/b.gx" => "let id = |x| -> string \"[x]\"",
    "/test/a.gxi" => "val run: fn(x: i64) -> string;",
    "/test/a.gx" => r#"
        use super::b;
        let h = |x| b::id(x);
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        type C = Abstract<Array<i64>>;
        impl Display for C { let fmt = |w| "C[array::map(w.0, |x| b::id(x))]" };
        type G<'a> = Abstract<'a>;
        impl<'a> Display for G<'a> { let fmt = |w| "G[b::id(w.0)]" };
        type A = Abstract<Any>;
        impl Display for A { let fmt = |w| "A[b::id(w.0)]" };
        let run = |x: i64| -> string "[W(x)] [C([x])] [G(x)] [A(x)]"
    "#
);

run!(
    rev1230_03_sibling_helper_open_impure_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod b;\nmod a;\nlet result = a::run(1)",
    "/test/b.gxi" => "val id: fn(x: 'q) -> string;",
    "/test/b.gx" => "let id = |x| -> string \"[count(x)]\"",
    "/test/a.gxi" => "val run: fn(x: i64) -> string;",
    "/test/a.gx" => r#"
        use super::b;
        let h = |x| b::id(x);
        type W = Abstract<i64>;
        impl Display for W { let fmt = |w| "W[h(w.0)]" };
        let run = |x: i64| -> string "[W(x)]"
    "#
    ; FuseExpect::None
);

run!(
    rev1229_16_sibling_alias_used_in_same_module_fn_body_nested_lambda_and_map_allowed,
    is(Value::from(r#"W14 W2[4] W34 W4[4] W5["3"]"#)),
    "/test.gx" => "mod m0;\nmod m1;\nmod a;\nlet result = a::run(3)",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;\nval gen: fn(x: 'a) -> string;",
    "/test/m0.gx" => "let h0 = |x: i64| x + 1;\nlet gen = |x| \"[x]\"",
    "/test/m1.gxi" => "val g: fn(x: i64) -> i64;",
    "/test/m1.gx" => "use super::m0;\nlet g = m0::h0",
    "/test/a.gxi" => "val run: fn(x: i64) -> string;",
    "/test/a.gx" => r#"
        use super::{m0, m1};
        type W1 = Abstract<i64>;
        type W2 = Abstract<i64>;
        type W3 = Abstract<i64>;
        type W4 = Abstract<i64>;
        type W5 = Abstract<i64>;
        let q = m1::g;
        let q2 = q;
        let qg = m0::gen;
        impl Display for W1 { let fmt = |w| "W1[q2(w.0)]" };
        impl Display for W2 { let fmt = |w| "W2[array::map([w.0], q)]" };
        impl Display for W3 { let fmt = |w| { let loc = m0::h0; "W3[loc(w.0)]" } };
        impl Display for W4 {
            let fmt = |w| { let loc = m0::h0; "W4[array::map([w.0], |x| loc(x))]" }
        };
        impl Display for W5 { let fmt = |w| "W5[array::map([w.0], qg)]" };
        let run = |x: i64| -> string "[W1(x)] [W2(x)] [W3(x)] [W4(x)] [W5(x)]"
    "#
);

run!(
    rev1229_16_sibling_alias_used_in_same_module_impure_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| count(x)",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        type W = Abstract<i64>;
        impl Display for W {
            let fmt = |w| { let loc = m0::h0; "W[array::map([w.0], |x| loc(x))]" }
        };
        let mk = |x: i64| W(x)
    "#
    ; FuseExpect::None
);

run!(
    rev1229_16_sibling_mut_alias_used_in_same_module_refused,
    refused(IMPURE_FMT),
    "/test.gx" => "mod m0;\nmod a;\nlet result = \"[a::mk(3)]\"",
    "/test/m0.gxi" => "val h0: fn(x: i64) -> i64;",
    "/test/m0.gx" => "let h0 = |x: i64| x + 1",
    "/test/a.gxi" => "type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;",
    "/test/a.gx" => r#"
        use super::m0;
        type W = Abstract<i64>;
        let mut q = m0::h0;
        impl Display for W { let fmt = |w| "W[q(w.0)]" };
        let mk = |x: i64| W(x)
    "#
    ; FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_default_lambda_above_capture_refused,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f = |#g = |y: i64| {
            mod d dynamic {
                sig { use core; use super::p1; use super::p2; val r: bool };
                source "let r = p1 == p2"
            };
            d::r
        }, x: i64| g(x);
        let r0 = f(1);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        r0
    }"#,
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            msg.contains("captures `k`") && msg.contains("`f(1)`")
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_default_block_above_capture_refused,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f = |#g = {
            mod d dynamic {
                sig { use core; use super::p1; use super::p2; val r: bool };
                source "let r = p1 == p2"
            };
            d::r
        }, x: i64| g;
        let r0 = f(1);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        r0
    }"#,
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            msg.contains("captures `k`") && msg.contains("`f(1)`")
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_default_bare_above_capture_refused,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f = |#g = mod d dynamic {
            sig { use core; use super::p1; use super::p2; val r: bool };
            source "let r = p1 == p2"
        }, x: i64| x;
        let r0 = f(1);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        r0
    }"#,
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            msg.contains("captures `k`") && msg.contains("`f(1)`")
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    rev1229_18_dynamic_module_in_default_below_capture_and_same_name_sibling_allowed,
    r#"{
        type P = Abstract<i64>;
        let p1 = P(1);
        let p2 = P(2);
        let f_clean = |#g = |y: i64| {
            mod d dynamic {
                sig { use core; val r: i64 };
                source "let r = 1"
            };
            d::r
        }, x: i64| g(x);
        let r0 = f_clean(1);
        let k = 10;
        impl Eq for P { let eq = |a, b| a.0 % k == b.0 % k };
        let f_cmp = |#g = |y: i64| {
            mod d dynamic {
                sig { use core; use super::p1; use super::p2; val r: bool };
                source "let r = p1 == p2"
            };
            d::r
        }, x: i64| g(x);
        (r0, f_cmp(1))
    }"#,
    prints("[i64:1, false]")
);

run!(
    rev1229_19_dispatch_abstract_over_empty_array_and_multi_abstract_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        type Bx<'z> = Abstract<'z>;
        type Cx<'z> = Abstract<'z>;
        type Mb<'z> = Abstract<&mut 'z>;
        impl<'z> Show for Bx<'z> { let show = |x| "Bx" };
        impl<'z> Show for Cx<'z> { let show = |x| "Cx" };
        impl<'z> Show for Mb<'z> { let show = |x| "Mb" };
        impl Show for null { let show = |x| "null" };
        let f = 'a: Data |x: [Bx<'a>, null]| Show::show(x);
        let g = 'a: NoFun |x: [Bx<'a>, Cx<'a>, null]| Show::show(x);
        let h = 'a: NoFun |x: [Mb<'a>, null]| Show::show(x);
        let mut a = [];
        "[f(Bx([]))] [g(Bx([]))] [g(Cx([]))] [g(null)] [h(Mb(&mut a))]"
    }"#,
    is(Value::from("Bx Bx Cx null Mb"))
);

run!(
    rev1229_19_dispatch_abstract_empty_and_nonempty_union_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        type Bx<'z> = Abstract<'z>;
        impl<'z> Show for Bx<Array<'z>> { let show = |x| "Bx[array::len(x.0)]" };
        impl Show for null { let show = |n| "null" };
        let mut v = null;
        v <- Bx([]);
        let mut u = Bx([]);
        let mut log = [];
        log <- array::push(log, Show::show(u));
        u <- once(array::len(log) == 1) ~ Bx([1]);
        let r_u = once(select array::len(log) { 2 => "[log[0]$] [log[1]$]", _ => never() });
        let r_v = once(select v { null => never(), _ => Show::show(v) });
        "[r_v] [r_u]"
    }"#,
    is(Value::from("Bx0 Bx0 Bx1"))
);

run!(
    rev1229_19_dispatch_empty_collections_in_union_allowed,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl<'z> Show for Array<'z> { let show = |x| "arr" };
        impl<'z> Show for List<'z> { let show = |x| "list" };
        impl<'k, 'v> Show for Map<'k, 'v> { let show = |x| "map" };
        impl Show for null { let show = |x| "null" };
        let fa = 'a: NoFun |x: [Array<'a>, null]| Show::show(x);
        let fl = 'a: NoFun |x: [List<'a>, null]| Show::show(x);
        let fm = 'k: Ordered + NoFun, 'v: NoFun |x: [Map<'k, 'v>, null]| Show::show(x);
        "[fa([])] [fl([<>])] [fm({})]"
    }"#,
    is(Value::from("arr list map"))
);
