use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused},
};
use netidx::publisher::Value;

// Sequential guard evaluation: an earlier unguarded arm stops the chain, so a
// later guarded written-test arm never runs on values the earlier arm claimed.
run!(
    written_test_guard_below_claiming_arm_does_not_run,
    r#"{
    let v: [i64, string] = "hello";
    let res = select v {
        string as s => (s, 0),
        [i64, string] as n if n * 2 > 6 => ("", n),
        _ => ("", -1)
    };
    let v2: [i64, string] = 5;
    let res2 = select v2 {
        string as s => (s, 0),
        [i64, string] as n if n * 2 > 6 => ("", n),
        _ => ("", -1)
    };
    (res, res2)
}"#,
    prints(r#"[["hello", i64:0], ["", i64:5]]"#);
    FuseExpect::Jit
);

// Same-arm re-entry on a stale scrutinee does not clobber an arm-local `let mut`.
run!(
    select_same_arm_stale_reentry_preserves_arm_local_mut,
    r#"{
    let mut step = 0;
    step <- select step { k if k < 4 => k + 1, _ => never() };
    let trig = select step { 2 => 99, _ => never() };
    let r = select 10 {
        x => {
            let mut w = x;
            w <- trig;
            w
        }
    };
    select step { 4 => r, _ => never() }
}"#,
    is(Value::I64(99));
    FuseExpect::Jit
);

// Quiet wake refresh preserves an arm-local `let mut`'s stored value.
run!(
    arm_local_mut_wake_preserves_written_value,
    r#"{
    let mut step = 0;
    step <- select step { k if k < 7 => k + 1, _ => never() };
    let mode = select step { 3 | 4 => 0, _ => 1 };
    let out = select mode {
        0 => -1,
        _ => select 10 {
            x => {
                let mut w = x;
                w <- select step { 5 => 99, _ => never() };
                w
            }
        }
    };
    select step { 7 => out, _ => never() }
}"#,
    is(Value::I64(99));
    FuseExpect::Jit
);

// Shadowed local type test `T as n` inside a function uses the local typedef,
// never committing root's `T` into the raw AST.
run!(
    shadowed_local_type_test_inside_function_uses_local_typedef,
    r#"{
    type T = string;
    let m = {
        type T = i64;
        let f = |x: [T, bool]| select x {
            T as n => n + 1,
            bool as _ => 0
        };
        (f(false), f(0))
    };
    let s: T = "ok";
    (m, s)
}"#,
    prints(r#"[[i64:0, i64:1], "ok"]"#);
    FuseExpect::Jit
);

// Explicit type test with `_` realigns nested partial struct against narrowed reach.
run!(
    explicit_wildcard_test_realigns_nested_partial_struct,
    r#"{
    let x: [({a: i64, b: i64}, i64), ({a: i64, b: i64}, string)] = ({a: 1, b: 42}, 0);
    select x {
        (_, i64) as ({b, ..}, n) => b + n,
        _ => 999
    }
}"#,
    is(Value::I64(42));
    FuseExpect::Jit
);

// Partial struct inside a union of abstract types realigns to Named width.
run!(
    abstract_union_realigns_nested_partial_struct,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: [W<{a: i64, b: i64}>, W<{a: i64, b: i64, c: i64}>]| select x {
        W({b, ..}) => b
    };
    (f(W({a: 1, b: 42})), f(W({a: 1, b: 7, c: 9})))
}"#,
    prints("[i64:42, i64:7]");
    FuseExpect::None
);

// Single-struct specialization of an or-pattern never widens StructWidth::Exact(1).
run!(
    or_pattern_exact_struct_width_does_not_widen_to_two,
    r#"{
    let f = |s: [{a: i64}, {a: string, b: i64}]| select s {
        {a: x} | {a: _, b: x} => x
    };
    (f({a: 10}), f({a: "oops", b: 42}))
}"#,
    prints("[i64:10, i64:42]");
    FuseExpect::Jit
);

// Partial struct over an unbounded rigid type variable in a union is refused.
run!(
    partial_struct_with_unbounded_tvar_in_union_refused,
    r#"{
    let f = |x: [{a: i64, b: i64}, 't]| select x {
        {a, ..} => a + 1,
        _ => 0
    };
    f({a: "evil", b: 2})
}"#,
    refused("a partial struct pattern (`..`) cannot match Any or an unbounded type variable");
    FuseExpect::None
);

// Type::Bottom inside a typedef body never matches values at runtime.
run!(
    bottom_inside_typedef_body_never_matches_at_runtime,
    r#"{
    type AnyErr = Error<_>;
    let f = |x: [Error<string>, i64]| select x {
        AnyErr as _ => 1,
        _ => 2
    };
    (f(error("boom")), f(5))
}"#,
    refused("will never match");
    FuseExpect::None
);

// Runtime is_a strictly checks GxAbstract parameters and rejects non-GxAbstract abstracts.
run!(
    inferred_abstract_predicate_strictly_checks_params_and_non_gx_abstract,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: [W<i64>, W<string>]| select x {
        W<string> as W(_) => 0,
        W(n) if n > 0 => n,
        _ => -1
    };
    let a = 1;
    let g = |x: [W<i64>, &i64]| select x {
        W(n) => n,
        r => *r
    };
    (f(W("hi")), f(W(5)), g(W(7)), g(&a))
}"#,
    prints("[i64:0, i64:5, i64:7, i64:1]");
    FuseExpect::Jit
);

// pack::read into Array<Any> strips Kind::Abstract wire markers to inner data,
// and custom Cast::from_value sees bare nested abstracts matching json.
run!(
    pack_read_any_strips_abstract_marker_and_custom_cast_sees_bare_nested,
    r#"{
    use pack;
    type M = Abstract<i64>;
    impl Cast for M {};
    type Outer = Abstract<M>;
    impl Cast for Outer {
        let to_value = |o: Outer| o.0;
        let from_value = |v: Any| select cast<i64>(v) {
            error as e => e,
            n => Outer(M(n))
        }
    };
    let buf = pack::write_bytes([M(42)])$;
    let arr: Array<Any> = pack::read(buf)$;
    let got_elem = select arr[0]$ { i64 as n => n, _ => -1 };
    let obuf = pack::write_bytes(Outer(M(9)))$;
    let o: Outer = pack::read(obuf)$;
    (got_elem, o.0.0)
}"#,
    prints("[i64:42, i64:9]");
    FuseExpect::Jit
);

// Re-entrant Cast implementation returns InvalidCast cleanly instead of OOM.
run!(
    reentrant_cast_returns_invalid_cast_cleanly,
    r#"{
    type Loop = Abstract<i64>;
    impl Cast for Loop {
        let from_value = |v| cast<Loop>(v)
    };
    select cast<Loop>(1) {
        error as _ => "err",
        _ => "ok"
    }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "err");
    FuseExpect::Jit
);

// Recursive Transparent<Loop> under json::read returns InvalidCast without stack overflow.
run!(
    recursive_transparent_json_read_returns_invalid_cast,
    r#"{
    use json;
    type Loop = Transparent<Loop>;
    let r: Result<Loop, json::ReadError> = json::read("1");
    select r {
        error as _ => "err",
        _ => "ok"
    }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "err");
    FuseExpect::Jit
);

// Type::Set memoization key includes src presence so an earlier failed member
// does not poison a later List<U> member.
run!(
    cast_set_memo_does_not_poison_list_after_failed_tuple,
    r#"{
    type U = [(i64, i64), Array<i64>];
    type T = [(U, string), List<U>];
    let x: Array<Array<i64>> = [[1, 2], [3, 4]];
    let r = cast<T>(x)$;
    select r {
        [<a, b>] => (
            select a { (i64, i64) as _ => "tup", Array<i64> as _ => "arr" },
            select b { (i64, i64) as _ => "tup", Array<i64> as _ => "arr" }
        ),
        _ => ("other", "other")
    }
}"#,
    prints(r#"["arr", "arr"]"#);
    FuseExpect::Jit
);

// map_refs walks Map keys as well as values, including Ord-only abstract keys.
run!(
    map_refs_walks_ord_only_abstract_map_keys,
    r#"{
    type K = Abstract<i64>;
    impl Ord for K {
        let cmp = |a, b| select a.0 < b.0 { true => `Less, false => select a.0 > b.0 { true => `Greater, false => `Equal } }
    };
    let m: Map<K, i64> = { K(1) => 10, K(2) => 20 };
    (m{K(1)}$ == 10, m{K(2)}$ == 20)
}"#,
    prints("[true, true]");
    FuseExpect::Jit
);

// Primitive array/error honors custom Eq/Display hooks and place ref equality.
run!(
    primitive_array_and_error_honor_hooks_and_aliased_place_refs,
    r#"{
    type Mod2 = Abstract<i64>;
    impl Eq for Mod2 {
        let eq = |a, b| (a.0 % 2) == (b.0 % 2);
        let hash = |a| a.0 % 2
    };
    impl Display for Mod2 {
        let fmt = |a| "M([a.0])"
    };
    let f = |x: array, y: array| (x == y, "[x]");
    let a = [1, 2];
    let r1 = &a[0];
    let r2 = &a[0];
    let x2: array = [r1];
    let y2: array = [r2];
    let e3: error = error(r1);
    let e4: error = error(r2);
    (f([Mod2(1)], [Mod2(3)]), x2 == y2, e3 == e4)
}"#,
    prints(r#"[[true, "[M(1)]"], true, true]"#);
    FuseExpect::Jit
);

// Slice pattern over primitive `array` types elements as Any (soundness + exhaustiveness).
run!(
    array_primitive_slice_soundness_and_exhaustiveness,
    r#"{
    let f = |a: array| select a {
        [] => 0,
        [_, ..] => 1
    };
    let a1: array = [];
    let a2: array = [1, "x"];
    (f(a1), f(a2))
}"#,
    prints("[i64:0, i64:1]");
    FuseExpect::Jit
);

run!(
    array_primitive_beside_typed_ref_array_refused,
    r#"{
    let s = "hi";
    let x: [(array, i64), (Array<&mut i64>, [i64, string])] = ([&s], 0);
    select x {
        ([h, ..], i64) => *h <- 1,
        _ => never()
    }
}"#,
    refused("expected a reference not Any");
    FuseExpect::None
);

// Abstract holding bool splits bool cleanly in select.
run!(
    abstract_holding_bool_matches_true_and_false_exhaustively,
    r#"{
    type Flag = Abstract<bool>;
    let f = |x: Flag| select x {
        Flag(true) => 1,
        Flag(false) => 0
    };
    (f(Flag(true)), f(Flag(false)))
}"#,
    prints("[i64:1, i64:0]");
    FuseExpect::None
);

// Struct and abstract destructuring over undecided cells and empty Abstract<Bottom>.
run!(
    looked_struct_abstract_and_empty_abstract_destructure,
    r#"{
    type W<'a> = Abstract<'a>;
    let p = str::parse("42")$;
    let {a, b} = {a: 1, b: p};
    let q = str::parse("7")$;
    let w = select W(q) { W(n) => n + 1 };
    let e = select W(never()) { W(_) => 1 };
    (a + b, w)
}"#,
    prints("[i64:43, i64:8]");
    FuseExpect::Jit
);

// Solving::tested enforces Pat::Whole even for `_` and composite patterns.
run!(
    tested_drops_no_pat_whole_for_wildcard_ref_collision_refused,
    r#"{
    let a = 1;
    let b = "hi";
    let x: [&i64, &string] = &b;
    select x {
        &i64 as _ => "int_ref",
        &string as _ => "str_ref"
    }
}"#,
    refused("this pattern can't tell &i64 from &[i64, string]");
    FuseExpect::None
);

// Select over CoreCollection with Map<Any, Any> does not leak impl TVars.
run!(
    sealed_core_collection_map_test_does_not_leak_impl_tvar,
    r#"{
    let f = 'c: CoreCollection |x: 'c<i64>| select x {
        Map<Any, Any> as m => map::len(m),
        _ => 0
    };
    f({"a" => 1})
}"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

// Unsealed constructor trait Collection routes structurally as Any.
run!(
    unsealed_collection_ctor_trait_routes_as_any,
    r#"{
    let f = 'c: Collection |x: 'c<'b>| -> ['b, null] select x {
        [h, ..] => h,
        _ => null
    };
    f([1])
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

// Raising over distinct unbound type variables wraps each parametrically.
run!(
    errchain_over_distinct_tvars_is_parametric,
    r#"{
    type R<'x> = { e: ErrChain<'x> };
    let unpack = |e: Error<'x>| -> 'x e.0;
    let g = 'a: i64, 'b: Any |a: 'a, y: 'b| -> 'b {
        let ea = {
            let mut got = never();
            catch(e) got <- unpack(e);
            let _ = error(a)?;
            got
        };
        let eb = {
            let mut got = never();
            catch(e) got <- unpack(e);
            let _ = error(y)?;
            got
        };
        let ra: R<'a> = { e: ea };
        let rb: R<'b> = { e: eb };
        select (ra, rb) {
            ({ e: { error: _, .. } }, { e: { error, .. } }) => error
        }
    };
    g(1, "boom")
}"#,
    prints(r#""boom""#);
    FuseExpect::Jit
);

// Recursive typedef leaks_form catches trait-only-bounded TVars and accepts told-apart siblings.
run!(
    recursive_typedef_leaks_form_trait_bound_refused,
    r#"{
    trait T {};
    impl T for &string {};
    type A<'x> = [`Node(A<'x>), `V('x)];
    type B = [`Node(B), `V(&mut i64)];
    let f = 'a: T |x: A<'a>| select x {
        B as v => select v { `V(r) => { *r <- 42; *r }, _ => 0 },
        _ => 0
    };
    let s = "hi";
    f(`V(&s))
}"#,
    refused("can't tell &mut i64 from 'a");
    FuseExpect::None
);

run!(
    recursive_typedef_leaks_form_told_apart_siblings_accepted,
    r#"{
    type A = [`Node(A), `P(&string, string), `Q(&i64, i64)];
    type B = [`Node(B), `Q(&i64, i64)];
    let n = 5;
    let s = "hi";
    let f = |x: A| select x {
        B as v => select v { `Q(r, k) => *r + k, _ => 0 },
        _ => -1
    };
    (f(`Q(&n, 2)), f(`P(&s, "x")))
}"#,
    prints("[i64:7, i64:-1]");
    FuseExpect::None
);

// same_params handles bool aliases inside Abstract parameters, and rep_collision
// expands transparent aliases inside ByRef.
run!(
    bool_alias_in_abstract_and_transparent_alias_in_byref,
    r#"{
    type B = bool;
    type W<'a> = Abstract<'a>;
    let fw = |x: W<B>| select x { W<bool> as W(b) => b };
    type Int = i64;
    let a = 3;
    let r1: &Int = &a;
    let r2: &i64 = &a;
    let u: [&Int, &i64] = r1;
    (fw(W(true)), u == r2)
}"#,
    prints("[true, true]");
    FuseExpect::None
);

// Nested residual markers inside composites and NoError rigid TVar subtraction.
run!(
    nested_markers_and_noerror_tvar_exhaustiveness,
    r#"{
    let f = |x: (Array<[i64, string]>, i64)| select x {
        ([], _) => 0,
        (Array<i64>, i64) as ([h, ..], n) => h + n,
        ([_, ..], n) => n
    };
    let g = |x: (Result<'a, `E>, i64)| select x {
        (error, i64) as _ => 0,
        (_, n) => n
    };
    (f(([], 1)), f(([5], 2)), f((["s"], 3)), g((error(`E), 1)), g((9, 4)))
}"#,
    prints("[i64:0, i64:7, i64:3, i64:0, i64:4]");
    FuseExpect::Jit
);

// holds_its_form refuses `&mut Any` over an unbounded rigid TVar, and ref_over_any
// refuses untestable forms over error/array/Map/Rust-abstract.
run!(
    mut_any_over_rigid_tvar_and_untestable_prim_containers_refused,
    r#"{
    let f = |x: 'a| select x {
        &mut Any as r => { *r <- "boom"; 1 },
        _ => 0
    };
    let n = 1;
    f(&n)
}"#,
    refused("can't tell &mut Any from 'a");
    FuseExpect::None
);

run!(
    error_prim_holding_mut_ref_test_refused,
    r#"{
    let s = "hi";
    let e: error = error(&s);
    select e {
        Error<&mut i64> as err => { let p = err.0; *p <- p ~ 1; 1 },
        _ => 0
    }
}"#,
    refused("can't tell what the reference in Error<&mut i64> refers to");
    FuseExpect::None
);

// Blind parameterized abstract capture inside a union with a concrete member is refused.
run!(
    blind_abstract_capture_beside_concrete_member_refused,
    r#"{
    type W<'a> = Abstract<&mut 'a>;
    let f = |x: [W<i64>, Any]| select x {
        v@ W(_) => { let p = v.0; *p <- 999; 1 },
        _ => 0
    };
    let mut s = "ok";
    f(W(&mut s))
}"#,
    refused("a name over the whole of a W needs its instance");
    FuseExpect::None
);

// An unmarked array the source type says is one stays an array, whichever
// member of a source union it sits in: members of one outer form are told
// apart by the value.
run!(
    cast_source_union_keeps_the_member_the_value_belongs_to,
    r#"{
    type U = [(i64, i64), Array<i64>];
    type T = [(U, i64, i64), (U, string, string)];
    type A = [Array<(U, i64)>, Array<(U, string)>];
    type M = [Map<string, U>, Map<i64, U>];
    type S = [{a: U, b: i64}, {c: U, d: i64}];
    type E = [(Error<U>, i64, i64), (Error<U>, string, string)];
    type R = [(R, i64, i64), (R, string, string), U];
    let u: U = [1, 2];
    let t: T = ([1, 2], 5, 5);
    let a: A = [([1, 2], 3)];
    let m: M = {"a" => [1, 2]};
    let s: S = {c: [1, 2], d: 1};
    let e: E = (error(u), 1, 2);
    let r: R = (((u, "x", "y"), 1, 2), "v", "w");
    [
        "[cast<T>(t)$]",
        "[cast<A>(a)$]",
        "[cast<M>(m)$]",
        "[cast<S>(s)$]",
        "[cast<E>(e)$]",
        "[cast<R>(r)$]"
    ]
}"#,
    prints(
        r#"["([1, 2], 5, 5)", "[([1, 2], 3)]", "{\"a\" => [1, 2]}", "{c: [1, 2], d: 1}", "(error:[1, 2], 1, 2)", "((([1, 2], \"x\", \"y\"), 1, 2), \"v\", \"w\")"]"#
    );
    FuseExpect::Jit
);

// The source type follows a value's parts into a target of another shape.
run!(
    cast_to_another_shape_keeps_the_source,
    r#"{
    type U = [(i64, i64), Array<i64>];
    let u: U = [1, 2];
    let p: Map<string, U> = {"a" => [1, 2]};
    let keyed: Map<U, U> = {[1, 2] => [3, 4]};
    let pairs: Array<(string, U)> = [("a", [1, 2])];
    let either: Array<[(string, U), (i64, U)]> = [("a", [1, 2])];
    let elems: Array<U> = [[1, 2], [3, 4]];
    let s: {b: U} = {b: u};
    let name: [string, U] = "b";
    let value: [string, U] = u;
    let fields: Array<Array<[string, U]>> = [[name, value]];
    let tag: [string, U] = "A";
    let tagged: Array<[string, U]> = [tag, value];
    let one: Array<[string, U]> = ["a", u];
    let many: Array<[string, Array<U>]> = ["b", [u]];
    let mixed: Array<[Array<[string, U]>, Array<[string, Array<U>]>]> = [one, many];
    [
        "[cast<Array<(string, U)>>(p)$]",
        "[cast<[Array<(string, U)>, string]>(p)$]",
        "[cast<Array<(U, U)>>(keyed)$]",
        "[cast<Map<string, U>>(pairs)$]",
        "[cast<Map<string, U>>(either)$]",
        "[cast<(U, U)>(elems)$]",
        "[cast<{a: [i64, null], b: U}>(s)$]",
        "[cast<{b: U}>(fields)$]",
        "[cast<`A(U)>(tagged)$]",
        "[cast<{a: U, b: Array<U>}>(mixed)$]"
    ]
}"#,
    prints(
        r#"["[(\"a\", [1, 2])]", "[(\"a\", [1, 2])]", "[([1, 2], [3, 4])]", "{\"a\" => [1, 2]}", "{\"a\" => [1, 2]}", "([1, 2], [3, 4])", "{a: null, b: [1, 2]}", "{b: [1, 2]}", "`A([1, 2])", "{a: [1, 2], b: [[1, 2]]}"]"#
    );
    FuseExpect::Jit
);

// An abstract value is made from and read back to its representation with
// the source type it has.
run!(
    cast_into_and_out_of_an_abstract_keeps_the_source,
    r#"{
    type U = [(i64, i64), Array<i64>];
    type W = Abstract<U>;
    impl Cast for W {};
    type P = Abstract<(U, i64)>;
    impl Cast for P {};
    type G<'a> = Abstract<'a>;
    impl<'a> Cast for G<'a> {};
    let u: U = [1, 2];
    let w = W([1, 2]);
    let p = P((u, 1));
    let g: G<U> = G(u);
    [
        "[cast<U>(w)$]",
        "[cast<W>(u)$]",
        "[cast<[W, i64]>(u)$]",
        "[cast<P>((u, 1))$]",
        "[cast<(U, i64)>(p)$]",
        "[cast<U>(g)$]",
        "[cast<G<U>>(u)$]"
    ]
}"#,
    prints(
        r#"["[1, 2]", "W([1, 2])", "W([1, 2])", "P(([1, 2], 1))", "([1, 2], 1)", "[1, 2]", "G([1, 2])"]"#
    );
    FuseExpect::Jit
);

// Published data carries no markers: a union reads it as a member it is
// written as, parts included, before one it has to convert for.
run!(
    a_union_reads_published_data_as_the_member_that_wrote_it,
    r#"{
    type P = (i64, i64);
    type S = [{at: P, b: i64, c: i64}, {at: P, b: string, c: string}];
    type T = [(P, i64, i64), (P, string, string)];
    type V = [`A(i64, i64), `A(string, string)];
    type Tu = [`A(i64), (string, string)];
    type E = [{e: Error<i64>, s: i64}, {e: Error<string>, s: string}];
    type Id = Abstract<i64>;
    impl Cast for Id {};
    type I = [{id: Id, s: i64, t: i64}, {id: Id, s: string, t: string}];
    let s: S = {at: (1, 2), b: "5", c: "007"};
    let t: T = ((1, 2), "5", "007");
    let v: V = `A("5", "007");
    let tu: Tu = ("A", "007");
    let e: E = {e: error("007"), s: "008"};
    let i: I = {id: Id(1), s: "007", t: "008"};
    sys::net::publish("/local/wrote/s", s)$;
    sys::net::publish("/local/wrote/t", t)$;
    sys::net::publish("/local/wrote/v", v)$;
    sys::net::publish("/local/wrote/tu", tu)$;
    sys::net::publish("/local/wrote/e", e)$;
    sys::net::publish("/local/wrote/i", i)$;
    let s2: S = sys::net::subscribe("/local/wrote/s")$;
    let t2: T = sys::net::subscribe("/local/wrote/t")$;
    let v2: V = sys::net::subscribe("/local/wrote/v")$;
    let tu2: Tu = sys::net::subscribe("/local/wrote/tu")$;
    let e2: E = sys::net::subscribe("/local/wrote/e")$;
    let i2: I = sys::net::subscribe("/local/wrote/i")$;
    ["[s2]", "[t2]", "[v2]", "[tu2]", "[e2]", "[i2]"]
}"#,
    prints(
        r#"["{at: (1, 2), b: \"5\", c: \"007\"}", "((1, 2), \"5\", \"007\")", "`A(\"5\", \"007\")", "(\"A\", \"007\")", "{e: error:\"007\", s: \"008\"}", "{id: Id(1), s: \"007\", t: \"008\"}"]"#
    );
    FuseExpect::Jit
);

// What a writer emits of a union's value reads back as it where another
// member could read it by filling a field, or an empty array as a struct.
run!(
    a_union_fills_no_field_of_published_data_another_member_wrote,
    r#"{
    type S = [{b: i64}, {a: [i64, null], b: i64}];
    type E = [{a: [i64, null]}, Array<i64>];
    type W = Abstract<{b: i64}>;
    impl Cast for W {};
    type A = [{a: [i64, null], b: i64}, W];
    type M = [{a: [i64, null], b: i64}, Array<Any>];
    let s: S = {b: 1};
    let e: E = [];
    let a: A = W({b: 1});
    let raw: Any = [["b", 1]];
    sys::net::publish("/local/filled/s", s)$;
    sys::net::publish("/local/filled/e", e)$;
    sys::net::publish("/local/filled/a", a)$;
    let s2: S = sys::net::subscribe("/local/filled/s")$;
    let e2: E = sys::net::subscribe("/local/filled/e")$;
    let a2: A = sys::net::subscribe("/local/filled/a")$;
    let arm = select s2 { {b: i64} as _ => "whole", _ => "filled" };
    ["[s2]", "[e2]", "[a2]", arm, "[cast<M>(raw)$]"]
}"#,
    prints(r#"["{b: 1}", "[]", "W({b: 1})", "whole", "{a: null, b: 1}"]"#);
    FuseExpect::Jit
);
