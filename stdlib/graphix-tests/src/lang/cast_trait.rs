// An abstract type crosses data only through its `Cast` implementation:
// casts and typed reads make a value with `from_value`, writers write
// what `to_value` returns, and a method the implementation leaves out is
// the representation (design/abstract_cast.md).

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is, refused},
};
use netidx::publisher::Value;

const SORTED: &str = r#"
type Sorted = Abstract<Array<i64>>;
impl Cast for Sorted {
    let to_value = |s: Sorted| s.0;
    let from_value = |v| select cast<Array<i64>>(v) {
        error as e => e,
        a => select array::sort(a) == a {
            true => Sorted(a),
            false => error(`InvalidCast("not sorted"))
        }
    }
};
type Pt = Abstract<{x: i64, y: [i64, null]}>;
impl Cast for Pt {};
type Doc = {name: string, nums: Sorted, at: Pt};
"#;

fn with_sorted(body: &str) -> String {
    format!("{{{SORTED}{body}}}")
}

// A cast makes a value by `from_value`, which may refuse it; a method
// left out reads the representation; a value already of the type is held.
run!(cast_reads_through_from_value, &with_sorted(r#"
let good: Any = [1, 2, 3];
let bad: Any = [3, 1];
let p: Any = {x: 5};
"[cast<Sorted>(good)] [cast<Sorted>(bad)] [cast<Pt>(p)] [cast<Pt>(Pt({x: 3, y: 4}))]"
"#), |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"Sorted([1, 2, 3]) error:`InvalidCast("can't cast [3, 1] to Sorted: not sorted") Pt({x: 5, y: null}) Pt({x: 3, y: 4})"#)
}; FuseExpect::Jit);

// What `from_value` says of a value it refuses is what a union holding
// its type says too: the deepest refusal, never "no member admits it".
run!(
    a_union_repeats_what_from_value_refused,
    &with_sorted(
        r#"
let bad: Any = [3, 1];
"[cast<[Sorted, null]>(bad)]"
"#
    ),
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if &**s == r#"error:`InvalidCast("can't cast [3, 1] to Sorted: not sorted")"#)
    }
);

// json writes `to_value`'s data, and the representation at its own type
// (a struct is an object), inside an object its type's name keys; a read
// makes the values back, and refuses what `from_value` refuses.
run!(json_round_trip_through_cast, &with_sorted(r##"
let d: Doc = {name: "a", nums: Sorted([1, 2]), at: Pt({x: 1, y: null})};
let j = json::write_str(d)$;
let back: Result<Doc, json::ReadError> = json::read(j);
let bad: Result<Doc, json::ReadError> =
    json::read(r#"{"name": "b", "nums": {"Sorted": [2, 1]}, "at": {"Pt": {"x": 3}}}"#);
"[j] [back] [bad]"
"##), |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"{"at":{"Pt":{"x":1,"y":null}},"name":"a","nums":{"Sorted":[1,2]}} {at: Pt({x: 1, y: null}), name: "a", nums: Sorted([1, 2])} error:`InvalidCast("nums: can't cast [2, 1] to Sorted: not sorted")"#)
}; FuseExpect::Jit);

// pack and toml carry the data too, never the abstract value.
run!(pack_and_toml_round_trip_through_cast, &with_sorted(r#"
let d: Doc = {name: "a", nums: Sorted([1, 2]), at: Pt({x: 1, y: null})};
let pb: Result<Doc, pack::ReadError> =
    pack::read(pack::write_bytes(d)$);
let tb: Result<Doc, [`TomlError(string), `InvalidCast(string)]> =
    toml::read(toml::write_str(d)$);
"[pb] [tb]"
"#), |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"{at: Pt({x: 1, y: null}), name: "a", nums: Sorted([1, 2])} {at: Pt({x: 1, y: null}), name: "a", nums: Sorted([1, 2])}"#)
}; FuseExpect::Jit);

// A type with no implementation crosses no data, refused by the check: a
// cast, a read and a write.
run!(cast_without_cast_refused, r#"{
    type Box = Abstract<i64>;
    let v: Any = 3;
    cast<Box>(v)
}"#, refused("can't cast to Box: it holds an abstract type with no Cast implementation"); FuseExpect::None);

run!(read_without_cast_refused, r#"{
    type Box = Abstract<i64>;
    let r: Result<Box, json::ReadError> = json::read("3");
    r
}"#, refused("Box has no Cast implementation, so no read, cast or writer reaches it"); FuseExpect::None);

run!(write_without_cast_refused, r#"{
    type Box = Abstract<i64>;
    json::write_str(Box(3))
}"#, refused("Box has no Cast implementation, so no read, cast or writer reaches it"); FuseExpect::None);

// A tree's value type is data: a handle backed by Rust crosses none, and
// no program can give it a Cast implementation.
run!(db_tree_of_a_handle_refused, r#"{
    let t: Result<db::Tree<string, db::Db>, `DbError(string)> = db::tree(db::open("/nonexistent")$, null);
    t
}"#, refused("Db has no Cast implementation, so no read, cast or writer reaches it: it is a Rust type"); FuseExpect::None);

run!(write_of_an_rpc_id_refused, r#"json::write_str(sys::net::call_id(1))"#,
    refused("RpcId has no Cast implementation, so no read, cast or writer reaches it: it is a Rust type, which crosses data only where its package implements Cast for it"); FuseExpect::None);

// A writer writes data: a function or a reference is refused.
run!(write_of_a_function_refused, r#"json::write_str(|x: i64| x)"#,
    refused("fn(x: i64) -> i64 is not data: data holds no function and no reference"); FuseExpect::None);

// Casts and writers call the methods, a program never does.
run!(cast_method_not_called_directly, r#"{
    type Box = Abstract<i64>;
    impl Cast for Box {};
    Cast::to_value(Box(3))
}"#, refused("Cast::to_value is called by casts and writers, never by a program"); FuseExpect::None);

run!(cast_impl_needs_an_abstract_type, r#"{
    type P = {x: i64};
    impl Cast for P {};
    0
}"#, refused("only an abstract type implements Cast, where its representation is visible"); FuseExpect::None);

// A representation holding a reference is no data to read or write.
run!(cast_impl_over_a_reference_refused, r#"{
    type R = Abstract<&mut i64>;
    impl Cast for R {};
    0
}"#, refused("its representation holds a function or a reference, which no data carries"); FuseExpect::None);

// A cast reads a representation at its parameters: a parameter that is
// a reference is a reference cast.
run!(cast_of_a_reference_in_a_parameter_refused, r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    let v = 5;
    cast<Box<Any>>(Box(&v))
}"#, refused("can't cast a reference"); FuseExpect::None);

// A `to_value` that writes its own type inside its result is refused,
// not followed forever: in JSON, which writes each abstract value inside
// an object, the writer's depth bound refuses it, and in a template's
// data, written bare, the bound on abstract values written through.
run!(cast_write_nesting_without_end_refused, r#"{
    type Loop = Abstract<i64>;
    impl Cast for Loop { let to_value = |s: Loop| [s] };
    type Same = Abstract<i64>;
    impl Cast for Same { let to_value = |s: Same| s };
    let nested = select json::write_str(Loop(1)) { error as e => "[e]", s => s };
    let same = select json::write_str(Same(1)) { error as e => "[e]", s => s };
    let bare = select hbs::render("{{x}}", {x: Same(1)}) { error as e => "[e]", s => s };
    "[nested] [same] [bare]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.matches("the value nests 128 containers deep or more").count() == 2
        && s.contains("Same is written as data more than 1024 abstract values deep"))
}; FuseExpect::Jit);

// Only the module that defines the type implements Cast for it: a
// sibling sees no representation.
run!(
    cast_impl_outside_its_module_refused,
    refused("impl Cast for super::a::Box: only an abstract type implements Cast"),
    "/test.gx" => r#"
        mod a;
        mod b;
        0
    "#,
    "/test/a.gxi" => r#"
        type Box;
        val mk: fn(x: i64) -> Box
    "#,
    "/test/a.gx" => r#"
        type Box = Abstract<i64>;
        let mk = |x: i64| -> Box Box(x)
    "#,
    "/test/b.gx" => r#"
        impl Cast for super::a::Box {}
    "#; FuseExpect::None);

// An impl an interface declares may leave a method to the representation:
// the hidden type writes as its representation and reads through the
// module's check.
run!(
    cast_declared_in_an_interface,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if &**s == r#"{"Pos":[3]} error:`InvalidCast("can't cast [-1] to Pos: negative") Pos([5])"#)
    },
    "/test.gx" => r#"
        mod inner;
        let w = json::write_str(inner::mk(3))$;
        let bad: Result<inner::Pos, json::ReadError> =
            json::read("{\"Pos\": \[-1\]}");
        let good: Result<inner::Pos, json::ReadError> =
            json::read("{\"Pos\": \[5\]}");
        let result = "[w] [bad] [good]"
    "#,
    "/test/inner.gxi" => r#"
        type Pos;
        impl Cast for Pos;
        val mk: fn(x: i64) -> Pos
    "#,
    "/test/inner.gx" => r#"
        type Pos = Abstract<Array<i64>>;
        impl Cast for Pos {
            let from_value = |v| select cast<Array<i64>>(v) {
                error as e => e,
                a => select array::find(a, |x| x < 0) {
                    null as _ => Pos(a),
                    _ => error(`InvalidCast("negative"))
                }
            }
        };
        let mk = |x: i64| -> Pos Pos([x])
    "#; FuseExpect::Jit);

// Sibling modules each declaring `impl Cast for T;` and leaving methods
// to the representation check side by side: each declaration is narrowed
// where its implementation registers, not in the parallel checks.
run!(
    sibling_cast_declarations_narrow_apart,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == r#"{"Pos":[3]} {"Pos":[4]} {"T":5}"#),
    "/test.gx" => r#"
        mod a;
        mod b;
        mod c;
        let result = "[json::write_str(a::mk(3))$] [json::write_str(b::mk(4))$] [json::write_str(c::mk(5))$]"
    "#,
    "/test/a.gxi" => r#"
        type Pos;
        impl Cast for Pos;
        val mk: fn(x: i64) -> Pos
    "#,
    "/test/a.gx" => r#"
        type Pos = Abstract<Array<i64>>;
        impl Cast for Pos {
            let from_value = |v| select cast<Array<i64>>(v) {
                error as e => e,
                a => Pos(a)
            }
        };
        let mk = |x: i64| -> Pos Pos([x])
    "#,
    "/test/b.gxi" => r#"
        type Pos;
        impl Cast for Pos;
        val mk: fn(x: i64) -> Pos
    "#,
    "/test/b.gx" => r#"
        type Pos = Abstract<Array<i64>>;
        impl Cast for Pos {
            let from_value = |v| select cast<Array<i64>>(v) {
                error as e => e,
                a => Pos(a)
            }
        };
        let mk = |x: i64| -> Pos Pos([x])
    "#,
    "/test/c.gxi" => r#"
        type T;
        impl Cast for T;
        val mk: fn(x: i64) -> T
    "#,
    "/test/c.gx" => r#"
        type T = Abstract<i64>;
        impl Cast for T {};
        let mk = |x: i64| -> T T(x)
    "#; FuseExpect::Jit);

// Outside JSON and TOML core's `Transparent<T>` is its representation:
// a cast and pack read it from `T`'s data. A template's data writes an
// abstract value bare.
run!(transparent_is_its_representation_elsewhere, r#"{
    type Port = Abstract<u16>;
    impl Cast for Port {};
    let t = Transparent(Port(u16:80));
    let c: Any = 80;
    let back: Result<Transparent<Port>, pack::ReadError> =
        pack::read(pack::write_bytes(t)$);
    let shown = hbs::render("{{p}}", {p: Port(u16:80)})$;
    "[cast<Transparent<Port>>(c)$ == t] [back$ == t] [t.0 == Port(u16:80)] [shown]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "true true true 80")
}; FuseExpect::Jit);

run!(parametric_abstract_cast_checks_source_impl_and_runs_to_value, r#"{
    type Vault<'a> = Abstract<'a>;
    impl Cast for Vault<string> {};
    let secret = |x: i64| -> Vault<i64> Vault(x);
    let a: Any = secret(12345);
    let direct = select cast<Vault<string>>(a) { error as e => "[e]", _ => "leaked" };
    let union = select cast<[Vault<string>, null]>(a) { error as e => "[e]", _ => "leaked" };

    type Tag<'a> = Abstract<'a>;
    impl Cast for Tag<i64> { let to_value = |t: Tag<i64>| t.0 + 100 };
    impl Cast for Tag<string> {};
    let mk_tag = |x: i64| -> Tag<i64> Tag(x);
    let ta: Any = mk_tag(5);
    let via_direct = cast<string>(cast<Tag<string>>(ta)$)$;
    let via_union = select cast<[Tag<string>, null]>(ta)$ {
        Tag<string> as t => cast<string>(t)$,
        null as _ => "null"
    };

    type MyInt = i64;
    type AliasBox<'a> = Abstract<'a>;
    impl Cast for AliasBox<MyInt> {
        let from_value = |v| error(`InvalidCast("should not run"))
    };
    let mk_alias = |x: i64| -> AliasBox<i64> AliasBox(x);
    let ba: Any = mk_alias(42);
    let alias_ok = cast<AliasBox<MyInt>>(ba)$ == mk_alias(42);
    "[direct] | [union] | [via_direct] | [via_union] | [alias_ok]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if s.contains("it has no Cast implementation")
            && !s.contains("leaked")
            && s.ends_with("| 105 | 105 | true"))
}; FuseExpect::Jit);

run!(guarded_select_narrowed_composite_predicate_does_not_blank, r#"{
    let mut step = 0;
    step <- select step { n if n < 4 => n + 1, _ => never() };
    let inp: `Wrap([i64, string]) = select step {
        0 => `Wrap("hello"),
        1 => `Wrap(1),
        _ => never()
    };
    let mut log: Array<i64> = [];
    let r = select inp {
        `Wrap(string) as _ => 0,
        `Wrap(n) if { log <- n ~ array::push(log, n); n + 1 > 0 } => n,
        _ => 1
    };
    let mut out: Array<i64> = [];
    out <- r ~ array::push(out, r);
    select step { 4 => (out, log), _ => never() }
}"#, is(Value::Array(
    [
        Value::Array([Value::I64(0), Value::I64(1)].into_iter().collect()),
        Value::Array([Value::I64(1)].into_iter().collect()),
    ]
    .into_iter()
    .collect()
)); FuseExpect::Jit);

run!(ordered_typedef_with_numeric_union_works_in_select_and_cast, r#"{
    type OrdBox<'a: Ordered> = { v: 'a };
    let x: [OrdBox<[i64, f64]>, null] = { v: 1 };
    let s = select x {
        OrdBox<[i64, f64]> as b => b.v,
        null as _ => 0
    };
    let c = cast<OrdBox<[i64, f64]>>({ v: 2.5 })$;
    (s, c.v)
}"#, is(Value::Array(
    [Value::I64(1), Value::F64(2.5)].into_iter().collect()
)); FuseExpect::Jit);

run!(discernible_refuses_distinct_tvar_byref_union, r#"{
    let eq = |x: [&'a, &'b], y: [&'a, &'b]| x == y;
    let a = 1;
    let b = "hi";
    let x: [&i64, &string] = &a;
    let y: [&i64, &string] = &b;
    eq(x, y)
}"#, refused("Discernible"); FuseExpect::None);

run!(discernible_refuses_distinct_tvar_fn_union, r#"{
    let eq = |x: [fn() -> 'a, fn() -> 'b], y: [fn() -> 'a, fn() -> 'b]| x == y;
    eq(|| 1, || "hi")
}"#, refused("Discernible"); FuseExpect::None);

run!(discernible_refuses_distinct_tvar_rust_abstract_union, r#"{
    let eq = |x: [db::Tree<string, fn() -> 'a>, db::Tree<string, fn() -> 'b>], y: [db::Tree<string, fn() -> 'a>, db::Tree<string, fn() -> 'b>]| x == y;
    eq
}"#, refused("Discernible"); FuseExpect::None);

run!(pack_and_json_refuse_abstract_unions_differing_only_in_error_type, r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let x: [Id<Result<i64, `A>>, Id<Result<i64, `B>>] = Id(42);
    pack::write_bytes(x)
}"#, refused("PackData"); FuseExpect::None);

run!(json_refuses_abstract_unions_differing_only_in_error_type, r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let x: [Id<Result<i64, `A>>, Id<Result<i64, `B>>] = Id(42);
    json::write_str(x)
}"#, refused("JsonData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_union_inside_custom_from_value, r#"{
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Box = Abstract<[Meters, f64]>;
    impl Cast for Box {
        let from_value = |v| select cast<[Meters, f64]>(v) { error as e => e, x => Box(x) }
    };
    pack::write_bytes(Box(Meters(5.0)))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_cross_numeric_and_array_unions_inside_custom_from_value, r#"{
    type A = Abstract<i64>;
    impl Cast for A {};
    type Box = Abstract<[A, u64]>;
    impl Cast for Box {
        let from_value = |v| select cast<[A, u64]>(v) { error as e => e, x => Box(x) }
    };
    pack::write_bytes(Box(A(1)))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_array_vs_tuple_inside_custom_from_value, r#"{
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Box = Abstract<[Array<Meters>, (f64, f64)]>;
    impl Cast for Box {
        let from_value = |v| select cast<[Array<Meters>, (f64, f64)]>(v) { error as e => e, x => Box(x) }
    };
    pack::write_bytes(Box([Meters(1.0), Meters(2.0)]))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_admits_tagged_bare_abstract_union_inside_custom_from_value, r#"{
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Box = Abstract<[`M(Meters), `F(f64)]>;
    impl Cast for Box {
        let from_value = |v| select cast<[`M(Meters), `F(f64)]>(v) { error as e => e, x => Box(x) }
    };
    let a: Array<Box> = [Box(`M(Meters(5.0))), Box(`F(5.0))];
    let back: Array<Box> = pack::read(pack::write_bytes(a)$)$;
    (back == a, "[back]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && xs[0] == Value::Bool(true)
            && xs[1] == Value::from("[Box(`M(Meters(5.0))), Box(`F(5.0))]"))
}; FuseExpect::Jit);

run!(cast_read_memo_preserves_source_type_for_shared_composite, r#"{
    type U = [{x: [(i64, i64), Array<i64>]}, string];
    let elem = {x: [1, 2]};
    let typed: Array<{x: Array<i64>}> = [elem];
    let wide: Array<{x: Any}> = typed;
    let a = cast<[(Array<U>, Array<U>), i64]>((wide, typed))$;
    let b = cast<[(Array<U>, Array<U>), i64]>((typed, wide))$;
    ("[a]", "[b]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && xs[0] == Value::from("([{x: (1, 2)}], [{x: [1, 2]}])")
            && xs[1] == Value::from("([{x: [1, 2]}], [{x: (1, 2)}])"))
}; FuseExpect::Jit);

run!(pack_read_marked_changed_unions_handle_unions_nesting_strict_and_overflow, r#"{
    type Box = Abstract<{id: i64, x: f64}>;
    impl Cast for Box {};
    let r1: [({id: i64, v: string}, i64), ([{id: i64}, null], string)] =
        pack::read(pack::write_bytes(({id: 1, v: "05", x: true}, 42))$)$;
    let r2: [{outer: {id: i64}}, {outer: {id: i64, x: f64}}] =
        pack::read(pack::write_bytes({outer: {id: 1, x: 2}})$)$;
    let r3: [{outer: {id: i64}}, {outer: {id: i64, x: f64}}] =
        pack::read(#strict: true, pack::write_bytes({outer: {id: 1, x: 2}})$)$;
    let r4: [{id: i64}, Box] =
        pack::read(#strict: true, pack::write_bytes({id: 1, x: 2})$)$;
    let r5: [{id: i64, v: string}, {id: i64, v: f32, x: bool}] =
        pack::read(pack::write_bytes({id: 1, v: "1e300", x: true})$)$;
    "[r1] | [r2] | [r3] | [r4] | [r5]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"({id: 1, v: "05"}, 42) | {outer: {id: 1, x: 2.0}} | {outer: {id: 1, x: 2.0}} | Box({id: 1, x: 2.0}) | {id: 1, v: "1e300"}"#)
}; FuseExpect::Jit);

run!(cast_checks_abstract_identity_and_nested_parametric_abstracts_in_unions, r#"{
    type W = Abstract<i64>;
    impl Cast for W {};
    type S = Abstract<string>;
    impl Cast for S {};
    type A = Abstract<i64>;
    impl Cast for A {};
    type B = Abstract<i64>;
    impl Cast for B {};
    type Wrap<'a> = Abstract<'a>;
    impl<'a> Cast for Wrap<'a> {};
    let r1 = cast<[(W, i64), (string, i64)]>((S("05"), 1))$;
    let r2 = cast<[(A, i64), (B, i64)]>((B(1), i32:1))$;
    let r3 = cast<[i64, Wrap<Wrap<string>>]>("05")$;
    let r4 = cast<[Wrap<Wrap<i64>>, Wrap<Wrap<string>>]>("05")$;
    "[r1] | [r2] | [r3] | [r4]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"("05", 1) | (B(1), 1) | Wrap(Wrap("05")) | Wrap(Wrap("05"))"#)
}; FuseExpect::Jit);

run!(cast_union_filling_struct_survives_failing_whole_and_interleaved_ref_aliases, r#"{
    let raw1: Any = [["b", 1000], ["c", 2]];
    let r1 = cast<[{a: [i64, null], b: i64, c: i64}, Array<(string, i64)>, ((string, u8), (string, u8))]>(raw1)$;
    type A_Fill = {a: [i64, null], b: i64};
    type B_Map = Map<string, i64>;
    type C_Exact = {b: null};
    let raw2: Any = [["b", "7"]];
    let r2 = cast<[A_Fill, B_Map, C_Exact]>(raw2)$;
    type A_Map = Map<string, i64>;
    let raw3: Any = [];
    let r3 = cast<[A_Map, {a: [i64, null]}]>(raw3)$;
    "[r1] | [r2] | [r3]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == "{a: null, b: 1000, c: 2} | {a: null, b: 7} | {}")
}; FuseExpect::Jit);

run!(pack_read_outermost_record_beats_nested_dropped_fields, r#"{
    type V1 = {id: i64};
    type V2 = {id: i64, cfg: {k: i64}};
    type W = [{id: i64, items: Array<{k: i64}>, rev: i64}, {id: i64}];
    let r1: [V1, V2] = pack::read(pack::write_bytes({id: 1, cfg: {k: 2, x: 3, y: 4}})$)$;
    let r2: [V1, V2] = pack::read(pack::write_bytes({id: 1, cfg: {k: 2, x: 3}})$)$;
    let r3: W = pack::read(pack::write_bytes({id: 1, rev: 9, items: [{k: 1, x: 0}, {k: 2, x: 0}, {k: 3, x: 0}]})$)$;
    "[r1] | [r2] | [r3]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == "{cfg: {k: 2}, id: 1} | {cfg: {k: 2}, id: 1} | {id: 1, items: [{k: 1}, {k: 2}, {k: 3}], rev: 9}")
}; FuseExpect::Jit);

run!(cast_data_form_beats_loose_and_abstract_defers_filling_struct, r#"{
    type P = Abstract<i64>;
    impl Cast for P {};
    type Arr = Abstract<Array<(string, i64)>>;
    impl Cast for Arr {};
    let a: Any = ["A", "B"];
    let b: Any = [1, 2];
    let c: Any = [["k", "A"]];
    let d: Any = [["b", 1]];
    let r1 = cast<[Array<string>, (`A, `B)]>(a)$;
    let r2 = cast<[Array<i64>, (P, i64)]>(b)$;
    let r3 = cast<[Array<(string, string)>, {k: `A}]>(c)$;
    let r4 = cast<[{a: [i64, null], b: i64}, Arr]>(d)$;
    "[r1] | [r2] | [r3] | [r4]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"["A", "B"] | [1, 2] | [("k", "A")] | Arr([("b", 1)])"#)
}; FuseExpect::Jit);

run!(pack_admits_bare_abstract_endpoint_round_trip, r#"{
    type Port = Abstract<i64>;
    impl Cast for Port {};
    type Endpoint = Abstract<[Port, string]>;
    impl Cast for Endpoint {
        let from_value = |v| select cast<[Port, string]>(v) {
            error as e => e,
            "" => error(`InvalidCast("an endpoint needs a name")),
            x => Endpoint(x)
        }
    };
    let eps: Array<Endpoint> = [Endpoint(Port(80)), Endpoint("80"), Endpoint("http")];
    let back: Array<Endpoint> = pack::read(pack::write_bytes(eps)$)$;
    (back == eps, "[back]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && xs[0] == Value::Bool(true)
            && xs[1] == Value::from(r#"[Endpoint(Port(80)), Endpoint("80"), Endpoint("http")]"#))
}; FuseExpect::Jit);

run!(pack_admits_bare_abstract_tuple_with_string_round_trip, r#"{
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Box = Abstract<[(Meters, i64), (f64, string)]>;
    impl Cast for Box {
        let from_value = |v| select cast<[(Meters, i64), (f64, string)]>(v) { error as e => e, x => Box(x) }
    };
    let xs: Array<Box> = [Box((Meters(5.0), 1)), Box((5.0, "1"))];
    let back: Array<Box> = pack::read(pack::write_bytes(xs)$)$;
    (back == xs, "[back]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && xs[0] == Value::Bool(true)
            && xs[1] == Value::from(r#"[Box((Meters(5.0), 1)), Box((5.0, "1"))]"#))
}; FuseExpect::Jit);

run!(pack_refuses_bare_abstract_list_vs_array_and_array_vs_tuple, r#"{
    type Port = Abstract<i64>;
    impl Cast for Port {};
    type Ports = Abstract<[List<Port>, Array<Port>]>;
    impl Cast for Ports {
        let from_value = |v| select cast<[List<Port>, Array<Port>]>(v) { error as e => e, x => Ports(x) }
    };
    pack::write_bytes(Ports([<Port(1), Port(2)>]))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_array_vs_tuple_same_abstract, r#"{
    type Port = Abstract<i64>;
    impl Cast for Port {};
    type Ports = Abstract<[Array<Port>, (Port, Port)]>;
    impl Cast for Ports {
        let from_value = |v| select cast<[Array<Port>, (Port, Port)]>(v) { error as e => e, x => Ports(x) }
    };
    pack::write_bytes(Ports([Port(80), Port(443)]))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_array_vs_tuple_without_abstract, r#"{
    type N = Abstract<[Array<f64>, (f64, f64)]>;
    impl Cast for N {
        let from_value = |v| select cast<[Array<f64>, (f64, f64)]>(v) { error as e => e, x => N(x) }
    };
    pack::write_bytes(N([1.0, 2.0]))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_refuses_bare_abstract_array_vs_tuple_beside_variant_abstract, r#"{
    type Port = Abstract<i64>;
    impl Cast for Port {};
    type N = Abstract<[Array<f64>, (f64, f64), `Named(Port)]>;
    impl Cast for N {
        let from_value = |v| select cast<[Array<f64>, (f64, f64), `Named(Port)]>(v) { error as e => e, x => N(x) }
    };
    pack::write_bytes(N([1.0, 2.0]))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_admits_bare_abstract_map_vs_array_of_marked_state, r#"{
    type State = Abstract<[`On, `Off]>;
    impl Cast for State {};
    type M = Abstract<[Map<string, State>, Array<(string, State)>]>;
    impl Cast for M {
        let from_value = |v| select cast<[Map<string, State>, Array<(string, State)>]>(v) { error as e => e, x => M(x) }
    };
    let xs: Array<M> = [M({"a" => State(`On)}), M([("a", State(`Off))])];
    let back: Array<M> = pack::read(pack::write_bytes(xs)$)$;
    back == xs
}"#, is(Value::Bool(true)); FuseExpect::Jit);

run!(pack_admits_optional_custom_to_value_inside_from_value, r#"{
    type Day = Abstract<i64>;
    impl Cast for Day {
        let to_value = |d: Day| -> Any "day [d.0]";
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => select str::strip_prefix(#pfx: "day ", s) {
                null as _ => error(`InvalidCast("not a day")),
                n => select str::parse(n) {
                    error as _ => error(`InvalidCast("not a day")),
                    i64 as i => Day(i)
                }
            }
        }
    };
    type User = Abstract<{joined: [Day, null], name: string}>;
    impl Cast for User {
        let from_value = |v| select cast<{joined: [Day, null], name: string}>(v) {
            error as e => e,
            {name: "", ..} => error(`InvalidCast("a user needs a name")),
            x => User(x)
        }
    };
    let us = [User({joined: Day(3), name: "ann"}), User({joined: null, name: "bob"})];
    let back: Array<User> = pack::read(pack::write_bytes(us)$)$;
    (back == us, "[back]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && xs[0] == Value::Bool(true)
            && xs[1] == Value::from(r#"[User({joined: Day(3), name: "ann"}), User({joined: null, name: "bob"})]"#))
}; FuseExpect::Jit);

run!(pack_refuses_optional_nullable_rep_abstract_inside_from_value, r#"{
    type AOpt = Abstract<[i64, null]>;
    impl Cast for AOpt {};
    type Box = Abstract<[AOpt, null]>;
    impl Cast for Box {
        let from_value = |v| select cast<[AOpt, null]>(v) { error as e => e, x => Box(x) }
    };
    pack::write_bytes(Box(AOpt(null)))
}"#, refused("PackData"); FuseExpect::None);

run!(pack_read_deeper_nested_records_keep_shallower_fields, r#"{
    type U = [{user: {id: i64}}, {user: {id: i64, cfg: {k: i64}}}];
    type U5 = [{ver: i64, user: {id: i64}}, {ver: i64, user: {id: i64, cfg: {k: i64}}}];
    let r1: U = pack::read(pack::write_bytes({user: {id: 1, cfg: {k: 2, x: 3, y: 4}}})$)$;
    let r2: U5 = pack::read(pack::write_bytes({ver: 1, user: {id: 1, cfg: {k: 2, x: 3, y: 4}}})$)$;
    let r3: U = pack::read(pack::write_bytes({user: {id: 1, cfg: {k: 2, x: 3}}})$)$;
    "[r1] | [r2] | [r3]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == "{user: {cfg: {k: 2}, id: 1}} | {user: {cfg: {k: 2}, id: 1}, ver: 1} | {user: {cfg: {k: 2}, id: 1}}")
}; FuseExpect::Jit);

run!(json_and_toml_strict_union_refusal_names_unnamed_field, r##"{
    type S = [{id: i64}, null];
    let j: Result<S, json::ReadError> = json::read(#strict: true, r#"{"id": 1, "x": 2}"#);
    let t: Result<S, [`TomlError(string), `InvalidCast(string)]> = toml::read(#strict: true, "id = 1\nx = 2");
    let g: Result<[{id: string}, {name: string}], pack::ReadError> =
        pack::read(#strict: true, pack::write_bytes({id: 1, x: 2})$);
    ("[j]", "[t]", "[g]")
}"##, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 3
            && matches!(&xs[0], Value::String(s) if s.contains("the type names no field x"))
            && matches!(&xs[1], Value::String(s) if s.contains("the type names no field x"))
            && matches!(&xs[2], Value::String(s) if s.contains("the type names no field x")))
}; FuseExpect::Jit);

run!(cast_shared_abstract_dag_is_linear_for_non_generic_and_generic, r#"{
    type A = Abstract<T>;
    impl Cast for A {};
    type T = [`Leaf(i64), `Node(A, A)];
    type GA<'a> = Abstract<'a>;
    impl<'a> Cast for GA<'a> {};
    type GT = [`Leaf(i64), `Node(GA<GT>, GA<GT>)];
    type U = [`Leaf(string), `Node(U, U)];
    let t = array::fold(array::init(20, |i| i), `Leaf(1), |acc: T, _| -> T `Node(A(acc), A(acc)));
    let gt = array::fold(array::init(20, |i| i), `Leaf(1), |acc: GT, _| -> GT `Node(GA(acc), GA(acc)));
    (is_err(cast<U>(t)), is_err(cast<U>(gt)))
}"#, is(Value::Array([Value::Bool(false), Value::Bool(false)].into_iter().collect())); FuseExpect::Jit);

run!(pack_read_strict_union_refusal_names_unnamed_field, r#"{
    type Err = [`PackError(string), `InvalidCast(string), sys::io::IOError, `Eof];
    type A = {id: i64};
    type B = {name: string};
    let b = pack::write_bytes({id: 1, x: 2})$;
    let r1: Result<[{id: i64}, null], Err> = pack::read(#strict: true, b);
    let r2: Result<[A, B], Err> = pack::read(#strict: true, b);
    ("[r1]", "[r2]")
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(xs))
        if xs.len() == 2
            && matches!(&xs[0], Value::String(s) if s.contains("the type names no field x"))
            && matches!(&xs[1], Value::String(s) if s.contains("the type names no field x")))
}; FuseExpect::Jit);

run!(cast_converting_union_preserves_array_and_list_order, r#"{
    let a: Any = ["A", 7];
    let b: Any = [["a", "2"]];
    let c: Any = [1, true];
    let r1 = cast<[Array<string>, (string, string)]>(a)$;
    let r2 = cast<[List<Array<i64>>, Array<(string, i64)>, {a: i64}]>(b)$;
    let r3 = cast<[Array<i64>, (i64, i64)]>(c)$;
    "[r1] | [r2] | [r3]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"["A", "7"] | [("a", 2)] | [1, 1]"#)
}; FuseExpect::Jit);

run!(pack_admits_bare_abstract_custom_to_value_emitting_null_round_trip, r#"{
    type Port = Abstract<i64>;
    impl Cast for Port {};
    type Opt = Abstract<i64>;
    impl Cast for Opt {
        let to_value = |o: Opt| -> Any select o.0 { 0 => null, n => n };
        let from_value = |v| select v {
            null as _ => Opt(0),
            i64 as n => Opt(n),
            _ => error(`InvalidCast("bad"))
        }
    };
    type Day = Abstract<i64>;
    impl Cast for Day {
        let to_value = |d: Day| -> Any "day [d.0]";
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => select str::strip_prefix(#pfx: "day ", s) {
                null as _ => error(`InvalidCast("not a day")),
                n => select str::parse(n) {
                    error as _ => error(`InvalidCast("not a day")),
                    i64 as i => Day(i)
                }
            }
        }
    };
    type W1 = Abstract<[Array<(string, Opt)>, Map<string, Opt>]>;
    impl Cast for W1 {
        let from_value = |v| select cast<[Array<(string, Opt)>, Map<string, Opt>]>(v) {
            error as e => e,
            x => W1(x)
        }
    };
    type W2 = Abstract<[(Opt, Array<(string, i64)>), (Opt, Map<string, i64>)]>;
    impl Cast for W2 {
        let from_value = |v| select cast<[(Opt, Array<(string, i64)>), (Opt, Map<string, i64>)]>(v) {
            error as e => e,
            x => W2(x)
        }
    };
    type W3 = Abstract<[(Opt, `Tag), (Opt, string)]>;
    impl Cast for W3 {
        let from_value = |v| select cast<[(Opt, `Tag), (Opt, string)]>(v) {
            error as e => e,
            x => W3(x)
        }
    };
    type ADay = Day;
    type ZNull = null;
    type W4 = Abstract<[(Day, Port), (null, Port)]>;
    impl Cast for W4 {
        let from_value = |v| select cast<[(Day, Port), (null, Port)]>(v) {
            error as e => e,
            x => W4(x)
        }
    };
    type W5 = Abstract<[(ADay, Port), (ZNull, Port)]>;
    impl Cast for W5 {
        let from_value = |v| select cast<[(ADay, Port), (ZNull, Port)]>(v) {
            error as e => e,
            x => W5(x)
        }
    };
    let xs1: Array<W1> = [W1({"a" => Opt(0)}), W1([("a", Opt(0))]), W1({"b" => Opt(7)})];
    let xs2: Array<W2> = [W2((Opt(0), {"a" => 1})), W2((Opt(0), [("a", 1)]))];
    let xs3: Array<W3> = [W3((Opt(0), `Tag)), W3((Opt(0), "Tag"))];
    let xs4: Array<W4> = [W4((Day(3), Port(1))), W4((null, Port(2)))];
    let xs5: Array<W5> = [W5((Day(3), Port(1))), W5((null, Port(2)))];
    let b1: Array<W1> = pack::read(pack::write_bytes(xs1)$)$;
    let b2: Array<W2> = pack::read(pack::write_bytes(xs2)$)$;
    let b3: Array<W3> = pack::read(pack::write_bytes(xs3)$)$;
    let b4: Array<W4> = pack::read(pack::write_bytes(xs4)$)$;
    let b5: Array<W5> = pack::read(pack::write_bytes(xs5)$)$;
    [b1 == xs1, b2 == xs2, b3 == xs3, b4 == xs4, b5 == xs5]
}"#, is(Value::Array([const { Value::Bool(true) }; 5].into_iter().collect())); FuseExpect::Jit);

run!(rev1231_05_custom_from_value_waits_behind_held_and_rep_members, r#"{
    type Name = Abstract<string>;
    impl Cast for Name {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            "" => error(`InvalidCast("empty name")),
            s => Name(s)
        }
    };
    type Who = [`Anonymous, Name];
    type Count = Abstract<i64>;
    impl Cast for Count {
        let from_value = |v| select cast<i64>(v) {
            error as e => e,
            n if n < 0 => error(`InvalidCast("negative")),
            n => Count(n)
        }
    };
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Price = Abstract<decimal>;
    impl Cast for Price {
        let to_value = |p: Price| -> Any "[p.0]";
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => select cast<decimal>(s) {
                error as e => e,
                p => Price(p)
            }
        }
    };
    type Qty = Abstract<i64>;
    impl Cast for Qty {};
    let db = sqlite::open(":memory:")$;
    let rows: Array<{who: Who, size: [Count, Meters]}> = seq {
        sqlite::exec_batch(db, "create table t (who text, size real); insert into t values ('Anonymous', 1.5)")$;
        sqlite::query(db, "select who, size from t", [])$
    };
    let who: Who = str::parse("Anonymous")$;
    let who_named: Who = str::parse("Alice")$;
    let q: Any = [["amount", 5]];
    let amount = cast<[{amount: Price}, {amount: Qty}]>(q)$;
    let q_price: Any = [["amount", "12.5"]];
    let amount_price = cast<[{amount: Price}, {amount: Qty}]>(q_price)$;
    "[rows] | [who] | [who_named] | [amount] | [amount_price]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"[{size: Meters(1.5), who: `Anonymous}] | `Anonymous | Name("Alice") | {amount: Qty(5)} | {amount: Price(decimal:12.5)}"#)
}; FuseExpect::Jit);

run!(rev1231_09_unmarked_union_order_matches_documented_steps, r#"{
    type P = Abstract<i64>;
    impl Cast for P {};
    type Tp = Abstract<(i64, i64)>;
    impl Cast for Tp {};
    type V1 = {id: u32, name: string};
    type V2 = {id: i64, name: string, note: [string, null]};
    let d: Any = [["id", 5], ["name", "x"]];
    let r1 = cast<[V1, V2]>(d)$;
    let t: Any = [7, 7, 1];
    let r2 = cast<[(i64, u8, u8), Array<P>]>(t)$;
    let u: Any = [2, 1];
    let r3 = cast<[(i64, u8), (P, i64)]>(u)$;
    let s: Any = ["7", 2];
    let r4 = cast<[Array<string>, List<i64>]>(s)$;
    let w: Any = [1000, 0];
    let r5 = cast<[Tp, Array<P>]>(w)$;
    "[r1] | [r2] | [r3] | [r4] | [r5]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"{id: u32:5, name: "x"} | (7, u8:7, u8:1) | (2, u8:1) | ["7", "2"] | Tp((1000, 0))"#)
}; FuseExpect::Jit);

run!(rev1232_02_pack_refuses_custom_from_value_string_beside_i64, r#"{
    type Zip = Abstract<string>;
    impl Cast for Zip {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            "" => error(`InvalidCast("empty")),
            s => Zip(s)
        }
    };
    type Rec = {place: [Zip, i64], n: i64};
    type Contact = Abstract<Rec>;
    impl Cast for Contact {
        let from_value = |v| select cast<Rec>(v) {
            error as e => e,
            r => Contact(r)
        }
    };
    let a = Contact({place: Zip("02139"), n: 1});
    pack::write_bytes(a)
}"#, refused("PackData"); FuseExpect::None);

run!(rev1232_02_pack_refuses_custom_from_value_string_beside_bool_or_time, r#"{
    type On = Abstract<string>;
    impl Cast for On {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => On(s)
        }
    };
    type Flag = Abstract<Array<[On, bool]>>;
    impl Cast for Flag {
        let from_value = |v| select cast<Array<[On, bool]>>(v) {
            error as e => e,
            r => Flag(r)
        }
    };
    pack::write_bytes(Flag([On("true")]))
}"#, refused("PackData"); FuseExpect::None);

run!(rev1232_02_pack_refuses_custom_from_value_string_beside_datetime, r#"{
    type Ts = Abstract<string>;
    impl Cast for Ts {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => Ts(s)
        }
    };
    type Box = Abstract<[Ts, datetime]>;
    impl Cast for Box {
        let from_value = |v| select cast<[Ts, datetime]>(v) {
            error as e => e,
            r => Box(r)
        }
    };
    pack::write_bytes(Box(Ts("2020-01-01T00:00:00Z")))
}"#, refused("PackData"); FuseExpect::None);

run!(rev1232_02_pack_refuses_two_custom_from_value_types_of_number_and_string, r#"{
    type Cnt = Abstract<i64>;
    impl Cast for Cnt {
        let from_value = |v| select cast<i64>(v) {
            error as e => e,
            n => Cnt(n)
        }
    };
    type Nm = Abstract<string>;
    impl Cast for Nm {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            s => Nm(s)
        }
    };
    type Wrap = Abstract<[Cnt, Nm]>;
    impl Cast for Wrap {
        let from_value = |v| select cast<[Cnt, Nm]>(v) {
            error as e => e,
            r => Wrap(r)
        }
    };
    pack::write_bytes(Wrap(Nm("7")))
}"#, refused("PackData"); FuseExpect::None);

run!(rev1232_02_cast_order_consistent_inside_and_outside_from_value, r#"{
    type U = [{id: u32, name: string}, {id: i64, name: string, note: [string, null]}];
    type Box = Abstract<U>;
    impl Cast for Box {
        let from_value = |v| select cast<U>(v) {
            error as e => e,
            r => Box(r)
        }
    };
    let d: Any = [["id", 5], ["name", "x"]];
    let outside = cast<U>(d)$;
    let inside = cast<Box>(d)$;
    "[outside] == [inside.0]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"{id: u32:5, name: "x"} == {id: u32:5, name: "x"}"#)
}; FuseExpect::Jit);

run!(rev1232_03_to_value_only_abstract_reads_as_representation, r#"{
    type Temp = Abstract<f64>;
    impl Cast for Temp { let to_value = |t: Temp| -> Any math::round(t.0 * 10.0) / 10.0 };
    type Cents = Abstract<i64>;
    impl Cast for Cents { let to_value = |c: Cents| -> Any c.0 };
    type Amount = Abstract<i64>;
    impl Cast for Amount {
        let from_value = |v| select cast<i64>(v) {
            error as e => e,
            n if n < 0 => error(`InvalidCast("negative")),
            n => Amount(n)
        }
    };
    let u: Any = 1.5;
    let bare = cast<[Temp, i64]>(u)$;
    let l: Any = [5, 6];
    let arr = cast<[Array<Cents>, Array<decimal>]>(l)$;
    let db = sqlite::open(":memory:")$;
    let rows: Array<{t: [Temp, i64]}> = seq {
        sqlite::exec_batch(db, "create table t (t real); insert into t values (1.5)")$;
        sqlite::query(db, "select t from t", [])$
    };
    let c: Any = 5;
    let beside = cast<[Amount, Cents]>(c)$;
    "[bare] | [arr] | [rows] | [beside]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"Temp(1.5) | [Cents(5), Cents(6)] | [{t: Temp(1.5)}] | Cents(5)"#)
}; FuseExpect::Jit);

run!(rev1232_07_marked_data_reads_array_into_list_without_converting_to_strings, r#"{
    type U = [{xs: Array<string>}, {xs: List<i64>}];
    let a: Result<U, `ParseError(string)> = str::parse(r"{xs: [1, 2]}");
    type Old = {xs: Array<i64>};
    let o: Old = {xs: [1, 2]};
    let b: Result<U, pack::ReadError> = pack::read(pack::write_bytes(o)$);
    let c: Result<[(i64, Array<string>), (i64, List<i64>)], `ParseError(string)> =
        str::parse(r"(1, [1, 2])");
    "[a$] | [b$] | [c$]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"{xs: [<1, 2>]} | {xs: [<1, 2>]} | (1, [<1, 2>])"#)
}; FuseExpect::Jit);

run!(rev1232_08_tagged_variant_with_custom_from_value_payload_beats_array, r#"{
    type Name = Abstract<string>;
    impl Cast for Name {
        let from_value = |v| select cast<string>(v) {
            error as e => e,
            "" => error(`InvalidCast("empty")),
            s => Name(s)
        }
    };
    type Who = [`Named(Name), Array<string>];
    let d1: Any = ["Named", "ann"];
    let d2: Any = ["bob", "cy"];
    "[cast<Who>(d1)$] | [cast<Who>(d2)$]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if &**s == r#"`Named(Name("ann")) | ["bob", "cy"]"#)
}; FuseExpect::Jit);
