use anyhow::Result;
use arcstr::literal;
use graphix_package_core::{
    run,
    testing::{Collect, FuseExpect, Mode, collect, is, prints, refused},
};
use netidx::subscriber::Value;

const MAP_LEN: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::len(m)
}
"#;

run!(map_len, MAP_LEN, is(Value::I64(3)));

const MAP_GET_PRESENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get(m, "b")
}
"#;

run!(map_get_present, MAP_GET_PRESENT, is(Value::I64(2)));

const MAP_GET_ABSENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get(m, "d")
}
"#;

run!(map_get_absent, MAP_GET_ABSENT, is(Value::Null));

const MAP_GET_OR_PRESENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get_or(m, "b", 99)
}
"#;

run!(map_get_or_present, MAP_GET_OR_PRESENT, is(Value::I64(2)));

const MAP_GET_OR_ABSENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get_or(m, "d", 99)
}
"#;

run!(map_get_or_absent, MAP_GET_OR_ABSENT, is(Value::I64(99)));

const MAP_CHANGE_PRESENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get(map::change(m, "b", 0, |v| v + 10), "b")
}
"#;

run!(map_change_present, MAP_CHANGE_PRESENT, is(Value::I64(12)); FuseExpect::Jit);

const MAP_CHANGE_ABSENT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::get(map::change(m, "d", 100, |v| v + 10), "d")
}
"#;

run!(map_change_absent, MAP_CHANGE_ABSENT, is(Value::I64(110)); FuseExpect::Jit);

const MAP_CHANGE_PRESERVES_OTHERS: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let m2 = map::change(m, "b", 0, |v| v * 100);
  map::get(m2, "a")
}
"#;

run!(map_change_preserves_others, MAP_CHANGE_PRESERVES_OTHERS, is(Value::I64(1)); FuseExpect::Jit);

const MAP_CHANGE_CHAINED: &str = r#"
{
  let m: Map<string, i64> = {};
  let m = map::change(m, "count", 0, |n| n + 1);
  let m = map::change(m, "count", 0, |n| n + 1);
  let m = map::change(m, "count", 0, |n| n + 1);
  map::get(m, "count")
}
"#;

run!(map_change_chained, MAP_CHANGE_CHAINED, is(Value::I64(3)); FuseExpect::Jit);

const MAP_MAP: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::map_kv(m, |k, v| (k, v * 2))
}
"#;

run!(map_map, MAP_MAP, |v: Result<&Value>| match v {
    Ok(Value::Map(m)) =>
        m.len() == 3
            && m[&Value::String(literal!("a"))] == Value::I64(2)
            && m[&Value::String(literal!("b"))] == Value::I64(4)
            && m[&Value::String(literal!("c"))] == Value::I64(6),
    _ => false,
}; FuseExpect::Jit);

const MAP_FILTER: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3, "d" => 4};
  map::filter_kv(m, |k, v| v > 2)
}
"#;

run!(map_filter, MAP_FILTER, |v: Result<&Value>| match v {
    Ok(Value::Map(m)) =>
        m.len() == 2
            && m[&Value::String(literal!("c"))] == Value::I64(3)
            && m[&Value::String(literal!("d"))] == Value::I64(4),
    _ => false,
}; FuseExpect::Jit);

const MAP_FILTER_MAP: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3, "d" => 4};
  map::filter_map_kv(m, |k, v| select v { v if v > 2 => `Keep((k, v * 10)), _ => null })
}
"#;

run!(map_filter_map, MAP_FILTER_MAP, |v: Result<&Value>| match v {
    Ok(Value::Map(m)) =>
        m.len() == 2
            && m[&Value::String(literal!("c"))] == Value::I64(30)
            && m[&Value::String(literal!("d"))] == Value::I64(40),
    _ => false,
}; FuseExpect::Jit);

const MAP_FOLD: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  map::fold_kv(m, 0, |acc, k, v| acc + v)
}
"#;

run!(map_fold, MAP_FOLD, is(Value::I64(6)); FuseExpect::Jit);

const MAP_ITER: &str = r#"
{
  let m = {"a" => 1, "b" => 2};
  let (_, v) = map::iter(m);
  array::group(v, |n, _| n == 2)
}
"#;

run!(map_iter, MAP_ITER, prints("[i64:1, i64:2]"); FuseExpect::Jit);

const MAP_ITERQ: &str = r#"
{
  let mut m = {"a" => 1, "b" => 2, "c" => 3};
  m <- {"d" => 4, "e" => 5};
  let mut clock = 1;
  let (_, v) = map::iterq(#clock, m);
  array::group(v, |n, _| {
    clock <- n;
    n == 5
  })
}
"#;

run!(map_iterq, MAP_ITERQ, prints("[i64:1, i64:2, i64:3, i64:4, i64:5]"); FuseExpect::Jit);

const MAP_INSERT: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let m = map::insert(m, "d", 4);
  let m = map::insert(m, "e", 5);
  m == { "a" => 1, "b" => 2, "c" => 3, "d" => 4, "e" => 5 }
}
"#;

run!(map_insert, MAP_INSERT, is(Value::Bool(true)));

const MAP_REMOVE: &str = r#"
{
  let m = { "a" => 1, "b" => 2, "c" => 3, "d" => 4, "e" => 5 };
  let m = map::remove(m, "d");
  let m = map::remove(m, "e");
  m == {"a" => 1, "b" => 2, "c" => 3}
}
"#;

run!(map_remove, MAP_REMOVE, is(Value::Bool(true)));

// Direct Map-HOF lowering.

// The whole HOF as one kernel; `#[native]` proves the loop is in the
// kernel.
const MAP_FOLD_NATIVE: &str = r#"
{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  #[native] map::fold_kv(m, 0, |acc, k, v| acc + v)
}
"#;
run!(map_fold_native, MAP_FOLD_NATIVE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(6)))
});

const MAP_MAP_NATIVE: &str = r#"
{
  let m = {"a" => 1, "b" => 2};
  #[native] map::map_kv(m, |k, v| (k, v * 2))
}
"#;
run!(map_map_native, MAP_MAP_NATIVE, |v: Result<&Value>| match v {
    Ok(Value::Map(m)) =>
        m.len() == 2
            && m[&Value::String(literal!("a"))] == Value::I64(2)
            && m[&Value::String(literal!("b"))] == Value::I64(4),
    _ => false,
});

// When keys collide the last pair wins, in a literal as through map::map_kv
// and map::filter_map_kv.
const MAP_MAP_KEY_COLLISION: &str = r#"
{
  let m = {"a" => 1, "b" => 2};
  let collided = map::map_kv(m, |k, v| ("same", v));
  let filtered = map::filter_map_kv(m, |k, v| `Keep(("same", v)));
  (
    map::len(collided),
    map::get(collided, "same")$,
    map::get(filtered, "same")$,
    map::get({"same" => 1, "same" => 2}, "same")$
  )
}
"#;
run!(map_map_key_collision, MAP_MAP_KEY_COLLISION, |v: Result<&Value>| {
    matches!(v.map(|v| v.clone().cast_to::<(i64, i64, i64, i64)>()), Ok(Ok((1, 2, 2, 2))))
});

// A function has no order, so no map key type holds one, even beside a
// type that orders.
const MAP_KEY_REFUSES_A_FUNCTION: &str = r#"
{
  type T = Abstract<i64>;
  let f = |x: i64| x;
  let u: [T, fn(x: i64) -> i64] = T(1);
  let w: [T, fn(x: i64) -> i64] = f;
  let m = {u => 1, w => 2};
  map::len(m)
}
"#;

run!(
    map_key_refuses_a_function,
    MAP_KEY_REFUSES_A_FUNCTION,
    refused("[T, fn(x: i64) -> i64] must be Ordered here, but it holds the function fn(x: i64) -> i64: functions have no order, and only == and != compare them, by identity");
    FuseExpect::None
);

// Functions have no order: a sort and an ordering over them are refused.
run!(
    sort_refuses_functions,
    "array::sort([|x: i64| x, |x: i64| x + 1])",
    refused("functions have no order, and only == and != compare them, by identity");
    FuseExpect::None
);

run!(
    ordering_refuses_functions,
    "{ let f = |x: i64| x; let g = |x: i64| x; f < g }",
    refused("functions have no order, and only == and != compare them, by identity");
    FuseExpect::None
);

const MAP_UNION_SECOND_WINS: &str = r#"
{
  let big = {1 => "a", 2 => "a", 3 => "a", 4 => "a", 5 => "a", 6 => "a", 7 => "a", 8 => "a"};
  let one = {1 => "b"};
  let ab = map::union(big, one);
  let ba = map::union(one, big);
  let eq = map::union({1 => "a"}, {1 => "b"});
  "[map::get(ab, 1)$][map::get(ba, 1)$][map::get(eq, 1)$][map::get(ab, 8)$]"
}
"#;

run!(map_union_second_wins, MAP_UNION_SECOND_WINS, |v: Result<&Value>| match v {
    Ok(Value::String(s)) => s == "baba",
    _ => false,
});

/// `map::iter` walks every pair of a map keyed by a user `Ord`, in that
/// order.
#[tokio::test(flavor = "multi_thread")]
async fn iter_walks_a_user_ordered_map() -> Result<()> {
    const CODE: &str = r#"{
  type T = Abstract<i64>;
  impl Ord for T {
    let cmp = |x, y| select (x.0, y.0) {
      (a, b) if a < b => `Greater,
      (a, b) if a > b => `Less,
      _ => `Equal
    }
  };
  let m = {T(0) => 0, T(1) => 1, T(2) => 2, T(3) => 3};
  let (k, v) = map::iter(m);
  v
}"#;
    let want: Vec<Value> = [3, 2, 1, 0].into_iter().map(Value::I64).collect();
    for mode in Mode::ALL {
        let got = collect(CODE, crate::TEST_REGISTER, mode, Collect::Settled).await?;
        assert_eq!(got, want, "{mode:?}");
    }
    Ok(())
}

// A missing key is named in the error as a message prints it: an abstract
// key by its Display impl, never by its packed bytes.
run!(
    missing_abstract_key_prints_its_display,
    r#"{
    type K = Abstract<i64>;
    impl Display for K { let fmt = |k| "K#[k.0]" };
    let m = {K(5) => "a"};
    m{K(1)}
}"#,
    |v: Result<&Value>| format!("{}", v.unwrap()).contains("map key K#1 not found")
);

// A string and a bare variant are two keys, in a map a cast or a type
// test makes as in a literal.
run!(written_map_key_cast, r#"{
    let raw: Map<string, i64> = {"A" => 1};
    let m = cast<Map<[string, `A], i64>>(raw)$;
    let a = select m{`A} { error as _ => 0, n => n };
    (m{"A"}$, a)
}"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:0]"); FuseExpect::Jit);

run!(written_map_key_type_test, r#"{
    let v: Any = {"A" => 1};
    select v { Map<[string, `A], i64> as m => m{"A"}$, _ => 0 }
}"#, is(Value::I64(1)); FuseExpect::Jit);

// A map is a collection of its values: the traversals give their callback
// a value and keep the keys, as `Collection`'s methods over a map do.
run!(
    map_traversals_see_values,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  (
    map::map(m, |v| v * 10),
    map::filter(m, |v| v > 1),
    map::filter_map(m, |v| select v { 2 => null, v => `Keep(v + 1) }),
    map::fold(m, 0, |a, v| a + v),
    map::find(m, |v| v > 1),
    map::find_map(m, |v| select v { 3 => "three", _ => null }),
    map::flat_map(m, |v| {"k[v]" => v})
  )
}"#,
    prints(
        "[{\"a\" => i64:10, \"b\" => i64:20, \"c\" => i64:30}, {\"b\" => i64:2, \"c\" => i64:3}, {\"a\" => i64:2, \"c\" => i64:4}, i64:6, i64:2, \"three\", {\"k1\" => i64:1, \"k2\" => i64:2, \"k3\" => i64:3}]"
    )
);

// Each traversal has a keyed form whose callback takes the pair.
run!(
    map_kv_traversals_see_pairs,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  (
    map::map_kv(m, |k, v| ("[k]!", v)),
    map::filter_kv(m, |k, v| k == "b"),
    map::filter_map_kv(m, |k, v| select v { 1 => null, v => `Keep((v, k)) }),
    map::fold_kv(m, "", |a, k, v| "[a][k][v]"),
    map::find_kv(m, |k, v| v == 2),
    map::find_map_kv(m, |k, v| select v { 3 => k, _ => null }),
    map::flat_map_kv(m, |k, v| {v => k})
  )
}"#,
    prints(
        "[{\"a!\" => i64:1, \"b!\" => i64:2, \"c!\" => i64:3}, {\"b\" => i64:2}, {i64:2 => \"b\", i64:3 => \"c\"}, \"a1b2c3\", [\"b\", i64:2], \"c\", {i64:1 => \"a\", i64:2 => \"b\", i64:3 => \"c\"}]"
    )
);

run!(
    map_keys_values_and_the_collection_names,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let e: Map<string, i64> = {};
  (
    (map::keys(m), map::values(m), map::contains_key(m, "b"), map::contains_key(m, "z")),
    (map::is_empty(m), map::is_empty(e), map::contains(m, 3), map::all(m, |v| v > 0)),
    (map::exists(m, |v| v > 2), map::count(m, |v| v > 1), map::sum(m), map::product(m)),
    (map::min(m), map::max(m), map::sum(e), map::max(e))
  )
}"#,
    prints(
        "[[[\"a\", \"b\", \"c\"], [i64:1, i64:2, i64:3], true, false], [false, true, true, true], [true, i64:2, i64:6, i64:6], [i64:1, i64:3, i64:0, null]]"
    )
);

// A fused keyed fold walks the map's entries in place: the key and the
// value are read from the map, and a pair is built only for a callback
// that names it whole.
run!(
    map_keyed_fold_walks_its_entries,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let e: Map<string, i64> = {};
  let sm = {1 => "x", 2 => "y"};
  let kinds = {"k1" => (1.5, "s", [1, 2]), "k2" => (2.5, "t", [3])};
  let small = {u8:1 => "one", u8:2 => "two"};
  (
    (
      #[native] map::fold_kv(m, 0, |a, _, v| a + v),
      #[native] map::fold_kv(sm, 0, |a, k, _| a + k),
      #[native] map::fold_kv(e, 7, |a, _, v| a + v),
      map::fold_kv(m, 0, |a, _, _| a + 1)
    ),
    (
      map::fold_kv(m, "", |a, k, v| "[a][k][v]"),
      map::fold_kv(m, [], |a, k, v| array::push(a, (k, v))),
      map::fold_kv(m, (0, ""), |(n, s), k, v| (n + v, "[s][k]"))
    ),
    (
      map::fold_kv(kinds, 0.0, |a, _, v| a + v.0),
      map::fold_kv(kinds, "", |a, k, v| "[a][k]:[v.1]"),
      map::fold_kv(kinds, 0, |a, _, v| a + array::fold(v.2, 0, |b, y| b + y)),
      map::fold_kv(small, u8:0, |a, k, _| a + k)
    ),
    (
      map::find_kv(m, |_, v| v > 1),
      map::find_map_kv(m, |k, v| select v { 3 => k, _ => null }),
      map::flat_map_kv(m, |k, v| {v => k}),
      array::map([1, 2], |j| map::fold_kv(m, j, |a, _, v| a + v))
    )
  )
}"#,
    prints(
        r#"[[i64:6, i64:3, i64:7, i64:3], ["a1b2c3", [["a", i64:1], ["b", i64:2], ["c", i64:3]], [i64:6, "abc"]], [f64:4., "k1:sk2:t", i64:6, u8:3], [["b", i64:2], "c", {i64:1 => "a", i64:2 => "b", i64:3 => "c"}, [i64:7, i64:8]]]"#
    )
);

// The walk counts its slots: a map that grows, shrinks or empties is
// folded as it stands, and one that goes bottom leaves its fold bottom.
run!(
    map_keyed_fold_follows_its_map,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 6 => k + 1, _ => never() };
  let none: Map<i64, i64> = {};
  let grow = select n {
    0 => {1 => 1},
    1 => {1 => 1, 2 => 2},
    2 => {1 => 1, 2 => 2},
    3 => none,
    4 => {5 => 5},
    _ => {5 => 5, 6 => 6, 7 => 7}
  };
  let gated: Map<i64, i64> = select n { 2 => never(), 3 => never(), _ => grow };
  let r = map::fold_kv(grow, n, |a, k, v| a + k * v);
  let rg = map::fold_kv(gated, 100, |a, k, _| a + k);
  (array::group((n, r), |k, _| k == 7), array::group((n, rg), |k, _| k == 5))
}"#,
    prints(
        "[[[i64:0, i64:1], [i64:1, i64:6], [i64:2, i64:7], [i64:3, i64:3], [i64:4, i64:29], [i64:5, i64:115], [i64:6, i64:116]], [[i64:0, i64:101], [i64:1, i64:103], [i64:4, i64:105], [i64:5, i64:118], [i64:6, i64:118]]]"
    )
);

// A fused map_kv, filter_kv and filter_map_kv walk the map's entries in
// place, the key and the value two arguments: nothing builds a pair but
// the callback that answers one.
run!(
    map_keyed_loops_walk_their_entries,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let e: Map<string, i64> = {};
  let kinds = {1 => (1.5, "s", [1, 2]), 2 => (2.5, "t", [3])};
  (
    (
      #[native] map::map_kv(m, |k, v| (v, k)),
      #[native] map::map_kv(m, |k, _| (k, 0)),
      #[native] map::map_kv(m, |_, v| (v % 2, v)),
      #[native] map::map_kv(e, |k, v| (k, v + 1))
    ),
    (
      #[native] map::filter_kv(m, |k, v| k != "b" && v < 3),
      #[native] map::filter_kv(m, |k, _| k > "a"),
      #[native] map::filter_kv(m, |_, v| v % 2 == 1),
      #[native] map::filter_kv(m, |_, _| true),
      #[native] map::filter_kv(e, |_, v| v > 0)
    ),
    (
      #[native] map::filter_map_kv(m, |k, v| select v { 2 => null, _ => `Keep((v, "[k][k]")) }),
      #[native] map::filter_map_kv(m, |_, _| `Keep((0, 0))),
      map::filter_kv(kinds, |_, v| array::len(v.2) > 1),
      map::map_kv(kinds, |k, v| ("[v.1][k]", v.0))
    ),
    (
      #[native] map::map(m, |v| v * 10),
      #[native] map::filter(m, |v| v > 1),
      #[native] map::filter_map(m, |v| select v { 1 => null, _ => `Keep("[v]") }),
      array::map([1, 2], |j| map::filter_kv(m, |_, v| v > j))
    )
  )
}"#,
    prints(
        r#"[[{i64:1 => "a", i64:2 => "b", i64:3 => "c"}, {"a" => i64:0, "b" => i64:0, "c" => i64:0}, {i64:0 => i64:2, i64:1 => i64:3}, {}], [{"a" => i64:1}, {"b" => i64:2, "c" => i64:3}, {"a" => i64:1, "c" => i64:3}, {"a" => i64:1, "b" => i64:2, "c" => i64:3}, {}], [{i64:1 => "aa", i64:3 => "cc"}, {i64:0 => i64:0}, {i64:1 => [f64:1.5, "s", [i64:1, i64:2]]}, {"s1" => f64:1.5, "t2" => f64:2.5}], [{"a" => i64:10, "b" => i64:20, "c" => i64:30}, {"b" => i64:2, "c" => i64:3}, {"b" => "2", "c" => "3"}, [{"b" => i64:2, "c" => i64:3}, {"c" => i64:3}]]]"#
    )
);

// A map loop's slots may fork, each chunk reading from its first slot
// on: over more entries than stand between two split points, a forced
// fork starts a chunk at every slot, past each split point and at one.
run!(
    walked_loops_fork_past_their_split_points,
    r#"{
  let n = 200;
  let m = cast<Map<i64, i64>>(array::init(n, |i| (i * 3, i)))$;
  let l = list::init(n, |i| i);
  let sum = |x: Map<i64, i64>| map::fold_kv(x, 0, |a, k, v| a + k * 7 + v);
  let a = map::map_kv(m, |k, v| (k + 1, v * 2));
  let b = map::filter_kv(m, |k, v| (k + v) % 3 != 1);
  let c = map::filter_map_kv(m, |k, v| select v % 5 { 0 => null, _ => `Keep((v, k)) });
  let d = list::map(l, |x| x * 3);
  let e = list::filter(l, |x| x % 7 != 0);
  (
    (map::len(a), sum(a), map::len(b), sum(b), map::len(c), sum(c)),
    (list::len(d), list::fold(d, 0, |a, x| a + x), list::len(e), list::fold(e, 0, |a, x| a * 3 % 1000003 + x)),
    (map::get(b, 195), map::get(a, 193), map::get(c, 65), list::find(d, |x| x > 580))
  )
}"#,
    prints(
        r#"[[i64:200, i64:459100, i64:133, i64:290400, i64:160, i64:160000], [i64:200, i64:59700, i64:171, i64:909847], [i64:65, i64:128, null, i64:582]]"#
    )
);

// A keyed loop follows its map: one that grows, shrinks or empties is
// walked as it stands, and one that goes bottom leaves its loop bottom.
run!(
    map_keyed_loops_follow_their_map,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 6 => k + 1, _ => never() };
  let none: Map<i64, i64> = {};
  let grow = select n {
    0 => {1 => 1},
    1 => {1 => 1, 2 => 2},
    2 => {1 => 1, 2 => 2},
    3 => none,
    4 => {5 => 5},
    _ => {5 => 5, 6 => 6, 7 => 7}
  };
  let gated: Map<i64, i64> = select n { 2 => never(), 3 => never(), _ => grow };
  let r = map::map_kv(grow, |k, v| (k, v + n));
  let f = map::filter_kv(grow, |k, _| k % 2 == 1);
  let rg = map::filter_kv(gated, |_, v| v > 1);
  (
    array::group((n, r, f), |k, _| k == 7),
    array::group((n, rg), |k, _| k == 5)
  )
}"#,
    prints(
        r#"[[[i64:0, {i64:1 => i64:1}, {i64:1 => i64:1}], [i64:1, {i64:1 => i64:2, i64:2 => i64:3}, {i64:1 => i64:1}], [i64:2, {i64:1 => i64:3, i64:2 => i64:4}, {i64:1 => i64:1}], [i64:3, {}, {}], [i64:4, {i64:5 => i64:9}, {i64:5 => i64:5}], [i64:5, {i64:5 => i64:10, i64:6 => i64:11, i64:7 => i64:12}, {i64:5 => i64:5, i64:7 => i64:7}], [i64:6, {i64:5 => i64:11, i64:6 => i64:12, i64:7 => i64:13}, {i64:5 => i64:5, i64:7 => i64:7}]], [[i64:0, {}], [i64:1, {i64:2 => i64:2}], [i64:4, {i64:5 => i64:5}], [i64:5, {i64:5 => i64:5, i64:6 => i64:6, i64:7 => i64:7}], [i64:6, {i64:5 => i64:5, i64:6 => i64:6, i64:7 => i64:7}]]]"#
    )
);

// A map's find, find_map and flat_map are loops over its entries, the
// key and the value two arguments, as its map and filter are; the value
// forms keep the keys out of the callback.
run!(
    map_finds_and_flat_maps_walk_their_entries,
    r#"{
  let m = {"a" => 1, "b" => 2, "c" => 3};
  let e: Map<string, i64> = {};
  let kinds = {1 => (1.5, "s", [1, 2]), 2 => (2.5, "t", [3])};
  (
    (
      #[native] map::find_kv(m, |k, v| k > "a" && v > 1),
      #[native] map::find_kv(m, |_, v| v == 3),
      #[native] map::find_kv(m, |k, _| k == "z"),
      #[native] map::find_kv(m, |_, _| true),
      #[native] map::find_kv(e, |_, v| v > 0)
    ),
    (
      #[native] map::find_map_kv(m, |k, v| select v { 2 => "[k][k]", _ => null }),
      #[native] map::find_map_kv(m, |_, v| select v { 9 => v, _ => null }),
      #[native] map::find_map_kv(e, |k, _| k)
    ),
    (
      #[native] map::flat_map_kv(m, |k, v| {v => k, v + 10 => "[k]!"}),
      #[native] map::flat_map_kv(m, |_, v| {v % 2 => v}),
      #[native] map::flat_map_kv(m, |_, _| e),
      #[native] map::flat_map_kv(e, |k, v| {k => v})
    ),
    (
      #[native] map::find(m, |v| v > 1),
      #[native] map::find_map(m, |v| select v { 3 => "three", _ => null }),
      #[native] map::flat_map(m, |v| {"k[v]" => v}),
      map::find_kv(kinds, |_, v| v.1 == "t"),
      array::map([1, 2], |j| map::find_kv(m, |_, v| v > j))
    )
  )
}"#,
    prints(
        r#"[[["b", i64:2], ["c", i64:3], null, ["a", i64:1], null], ["bb", null, null], [{i64:1 => "a", i64:2 => "b", i64:3 => "c", i64:11 => "a!", i64:12 => "b!", i64:13 => "c!"}, {i64:0 => i64:2, i64:1 => i64:3}, {}, {}], [i64:2, "three", {"k1" => i64:1, "k2" => i64:2, "k3" => i64:3}, [i64:2, [f64:2.5, "t", [i64:3]]], [["b", i64:2], ["c", i64:3]]]]"#
    )
);

// A find's and a flat_map's slots may fork: over more entries than
// stand between two split points, the first entry in key order is the
// one found whichever chunk reaches one first, and a later entry's map
// replaces an earlier one's keys.
run!(
    map_finds_fork_past_their_split_points,
    r#"{
  let n = 200;
  let m = cast<Map<i64, i64>>(array::init(n, |i| (i * 3, i)))$;
  let l = list::init(n, |i| i);
  let sum = |x: Map<i64, i64>| map::fold_kv(x, 0, |a, k, v| a + k * 7 + v);
  let f = map::flat_map_kv(m, |k, v| {v % 10 => v, k + 1000 => k});
  (
    (
      map::find_kv(m, |_, v| v == 70 || v == 150),
      map::find_kv(m, |k, _| k == 597),
      map::find_kv(m, |_, v| v > 500),
      map::find_map_kv(m, |k, v| select v % 90 { 89 => k, _ => null })
    ),
    (map::len(f), sum(f), map::get(f, 7), map::get(f, 1597)),
    (list::find(l, |x| x == 70 || x == 150), list::find_map(l, |x| select x % 90 { 89 => x * 2, _ => null }))
  )
}"#,
    prints(
        r#"[[[i64:210, i64:70], [i64:597, i64:199], null, i64:267], [i64:210, i64:1879860, i64:197, i64:597], [i64:70, i64:178]]"#
    )
);

// A find follows its map: one that grows, shrinks or empties is walked
// as it stands, and one that goes bottom leaves its find bottom.
run!(
    map_finds_follow_their_map,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 6 => k + 1, _ => never() };
  let none: Map<i64, i64> = {};
  let grow = select n {
    0 => {1 => 1},
    1 => {1 => 1, 2 => 2},
    2 => {1 => 1, 2 => 2},
    3 => none,
    4 => {5 => 5},
    _ => {5 => 5, 6 => 6, 7 => 7}
  };
  let gated: Map<i64, i64> = select n { 2 => never(), 3 => never(), _ => grow };
  let r = map::find_kv(grow, |k, v| k + v > n);
  let f = map::flat_map_kv(grow, |k, v| {k % 2 => v + n});
  let rg = map::find_map_kv(gated, |k, v| select v > 1 { true => k, false => null });
  (
    array::group((n, r, f), |k, _| k == 7),
    array::group((n, rg), |k, _| k == 5)
  )
}"#,
    prints(
        r#"[[[i64:0, [i64:1, i64:1], {i64:1 => i64:1}], [i64:1, [i64:1, i64:1], {i64:0 => i64:3, i64:1 => i64:2}], [i64:2, [i64:2, i64:2], {i64:0 => i64:4, i64:1 => i64:3}], [i64:3, null, {}], [i64:4, [i64:5, i64:5], {i64:1 => i64:9}], [i64:5, [i64:5, i64:5], {i64:0 => i64:11, i64:1 => i64:12}], [i64:6, [i64:5, i64:5], {i64:0 => i64:12, i64:1 => i64:13}]], [[i64:0, null], [i64:1, i64:2], [i64:4, i64:5], [i64:5, i64:5], [i64:6, i64:5]]]"#
    )
);

// A find asks every slot of any collection, a map's as an array's and a
// list's: while one slot's answer is bottom, past the match too, the
// find is bottom.
run!(
    a_find_is_bottom_while_a_slot_is_in_every_collection,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 2 => k + 1, _ => never() };
  let ask = |x: i64| -> bool select (n, x) { (1, 3) => never(), (_, k) => k == 1 };
  let a = array::find([1, 2, 3], |x| ask(x));
  let l = list::find([<1, 2, 3>], |x| ask(x));
  let m = map::find_kv({1 => 1, 2 => 2, 3 => 3}, |_, v| ask(v));
  let v = map::find({1 => 1, 2 => 2, 3 => 3}, |v| ask(v));
  let fm = map::find_map_kv({1 => 1, 2 => 2, 3 => 3}, |k, v| select ask(v) { true => k, false => null });
  (
    array::group((n, a), |k, _| k == 2),
    array::group((n, l), |k, _| k == 2),
    array::group((n, m), |k, _| k == 2),
    array::group((n, v), |k, _| k == 2),
    array::group((n, fm), |k, _| k == 2)
  )
}"#,
    prints(
        r#"[[[i64:0, i64:1], [i64:2, i64:1]], [[i64:0, i64:1], [i64:2, i64:1]], [[i64:0, [i64:1, i64:1]], [i64:2, [i64:1, i64:1]]], [[i64:0, i64:1], [i64:2, i64:1]], [[i64:0, i64:1], [i64:2, i64:1]]]"#
    )
);

// A map's callback slot keeps its state with its key: when a key leaves,
// joins or is replaced anywhere in the map, every other key's callback
// goes on counting where it was, and a new key's starts.
run!(
    a_map_slot_keeps_its_state_with_its_key,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 7 => k + 1, _ => never() };
  let conns = select n {
    0 => {"a" => 0},
    1 => {"a" => 0, "b" => 0},
    2 => {"a" => 0, "b" => 0, "c" => 0},
    3 => {"b" => 0, "c" => 0},
    4 => {"b" => 0, "c" => 0, "d" => 0},
    5 => {"b" => 0, "bb" => 0, "c" => 0, "d" => 0},
    6 => {"b" => 0, "c" => 0, "x" => 0},
    _ => {"c" => 0}
  };
  let ticks = map::map_kv(conns, |id, _| (id, count(n ~ id)));
  let seen = map::filter_kv(conns, |id, _| count(n ~ id) > 1);
  let total = map::fold_kv(conns, 0, |acc, id, _| acc + count(n ~ id));
  let by_value = map::map(conns, |v| count(n ~ v));
  array::group((ticks, map::keys(seen), total, map::values(by_value)), |k, _| k == 8)
}"#,
    prints(
        r#"[[{"a" => i64:1}, [], i64:1, [i64:1]], [{"a" => i64:2, "b" => i64:1}, ["a"], i64:3, [i64:2, i64:1]], [{"a" => i64:3, "b" => i64:2, "c" => i64:1}, ["a", "b"], i64:6, [i64:3, i64:2, i64:1]], [{"b" => i64:3, "c" => i64:2}, ["b", "c"], i64:5, [i64:3, i64:2]], [{"b" => i64:4, "c" => i64:3, "d" => i64:1}, ["b", "c"], i64:8, [i64:4, i64:3, i64:1]], [{"b" => i64:5, "bb" => i64:1, "c" => i64:4, "d" => i64:2}, ["b", "c", "d"], i64:12, [i64:5, i64:1, i64:4, i64:2]], [{"b" => i64:6, "c" => i64:5, "x" => i64:1}, ["b", "c"], i64:12, [i64:6, i64:5, i64:1]], [{"c" => i64:6}, ["c"], i64:6, [i64:6]]]"#
    )
);

// An array's and a list's slot is its position: when an element leaves,
// the ones after it take over the counts before them.
run!(
    an_array_slot_keeps_its_state_with_its_position,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 3 => k + 1, _ => never() };
  let conns = select n { 0 => ["a"], 1 => ["a", "b"], 2 => ["a", "b", "c"], _ => ["b", "c"] };
  let ticks = array::map(conns, |id| (id, count(n ~ id)));
  let listed = list::map(list::from_array(conns), |id| (id, count(n ~ id)));
  array::group((ticks, listed), |k, _| k == 4)
}"#,
    prints(
        r#"[[[["a", i64:1]], [["a", i64:1]]], [[["a", i64:2], ["b", i64:1]], [["a", i64:2], ["b", i64:1]]], [[["a", i64:3], ["b", i64:2], ["c", i64:1]], [["a", i64:3], ["b", i64:2], ["c", i64:1]]], [[["b", i64:4], ["c", i64:3]], [["b", i64:4], ["c", i64:3]]]]"#
    )
);

// A fused map loop keeps what it holds a slot (a nested loop's length,
// which decides when that loop fires) with the slot's key, as the
// node-walk keeps a callback's instance: a key that replaces another is
// a new slot, and one that stays is not. `r` and `f` touch the value
// only through a nested loop whose body is a constant, so nothing but
// that state can make them fire; `g` reads the key.
run!(
    a_fused_map_loop_fires_as_its_keys_change,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 5 => k + 1, _ => never() };
  let m = select n {
    0 => {"a" => [1], "b" => [2]},
    1 => {"b" => [2], "c" => [3]},
    2 => {"b" => [2], "c" => [3]},
    3 => {"c" => [3], "d" => [4, 5]},
    4 => {"d" => [4, 5], "e" => [6]},
    _ => {"d" => [4, 5]}
  };
  let r = #[native] map::map_kv(m, |_, v| (1, array::len(array::map(v, |_| 0))));
  let f = #[native] map::fold_kv(m, 0, |acc, _, v| acc + array::len(array::map(v, |_| 0)));
  let g = #[native] map::map_kv(m, |k, v| (k, array::len(array::filter_map(v, |_| `Keep(0)))));
  let t = #[native] map::fold(m, 0, |acc, v| acc + array::len(array::map(v, |_| 0)));
  array::group((n, count(r), count(f), count(g), count(t), r, f, t), |k, _| k == 6)
}"#,
    prints(
        r#"[[i64:0, i64:1, i64:1, i64:1, i64:1, {i64:1 => i64:1}, i64:2, i64:2], [i64:1, i64:2, i64:2, i64:2, i64:2, {i64:1 => i64:1}, i64:2, i64:2], [i64:2, i64:2, i64:2, i64:3, i64:2, {i64:1 => i64:1}, i64:2, i64:2], [i64:3, i64:3, i64:3, i64:4, i64:3, {i64:1 => i64:2}, i64:3, i64:3], [i64:4, i64:4, i64:4, i64:5, i64:4, {i64:1 => i64:1}, i64:3, i64:3], [i64:5, i64:5, i64:5, i64:6, i64:5, {i64:1 => i64:2}, i64:2, i64:2]]"#
    )
);

// The same for a keyed loop in another loop's slot, whose key rows are
// then that slot's, and for one inside another keyed loop: over maps
// whose keys come and go in the middle, every result fires when the
// node-walk's does.
run!(
    nested_fused_map_loops_fire_as_their_keys_change,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 11 => k + 1, _ => never() };
  let pick = |seed: i64, width: i64| -> Map<i64, Array<i64>> cast<Map<i64, Array<i64>>>(
    array::filter_map(array::init(width, |i| i), |i| select (i * 7 + seed * 5 + i * seed) % 4 {
      0 => null,
      _ => `Keep((i, array::init(i % 3 + 1, |j| j + i)))
    })
  )$;
  let m = pick(n / 2, 9);
  let m2 = pick(n / 5 + 3, 6);
  let quiet = |v: Array<i64>| -> i64 array::len(array::map(v, |_| 0));
  let in_array = array::map([m, m2], |mm| map::fold_kv(mm, 0, |acc, _, v| acc + quiet(v)));
  let in_map = map::fold_kv(m, 0, |acc, _, _| acc + map::fold_kv(m2, 0, |a, _, w| a + quiet(w)));
  let found = map::find_kv(m, |_, v| quiet(v) > 5);
  let flat = map::flat_map_kv(m, |_, v| {quiet(v) => 1});
  let deep = map::map_kv(m, |_, v| (3, array::len(array::map(v, |x| map::fold_kv(m2, x * 0, |a, _, w| a + quiet(w))))));
  array::group(
    (n, count(in_array), count(in_map), count(found), count(flat), count(deep), in_array, in_map, map::keys(m)),
    |k, _| k == 12
  )
}"#,
    prints(
        r#"[[i64:0, i64:1, i64:1, i64:1, i64:1, i64:1, [i64:12, i64:12], i64:72, [i64:1, i64:2, i64:3, i64:5, i64:6, i64:7]], [i64:1, i64:1, i64:1, i64:2, i64:1, i64:2, [i64:12, i64:12], i64:72, [i64:1, i64:2, i64:3, i64:5, i64:6, i64:7]], [i64:2, i64:2, i64:2, i64:3, i64:2, i64:3, [i64:18, i64:12], i64:108, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]], [i64:3, i64:2, i64:2, i64:4, i64:2, i64:4, [i64:18, i64:12], i64:108, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]], [i64:4, i64:3, i64:3, i64:5, i64:3, i64:5, [i64:14, i64:12], i64:84, [i64:0, i64:1, i64:3, i64:4, i64:5, i64:7, i64:8]], [i64:5, i64:4, i64:4, i64:6, i64:3, i64:6, [i64:14, i64:9], i64:63, [i64:0, i64:1, i64:3, i64:4, i64:5, i64:7, i64:8]], [i64:6, i64:5, i64:5, i64:7, i64:4, i64:7, [i64:18, i64:9], i64:81, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]], [i64:7, i64:5, i64:5, i64:8, i64:4, i64:8, [i64:18, i64:9], i64:81, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]], [i64:8, i64:6, i64:6, i64:9, i64:5, i64:9, [i64:12, i64:9], i64:54, [i64:1, i64:2, i64:3, i64:5, i64:6, i64:7]], [i64:9, i64:6, i64:6, i64:10, i64:5, i64:10, [i64:12, i64:9], i64:54, [i64:1, i64:2, i64:3, i64:5, i64:6, i64:7]], [i64:10, i64:7, i64:7, i64:11, i64:6, i64:11, [i64:18, i64:12], i64:108, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]], [i64:11, i64:7, i64:7, i64:12, i64:6, i64:12, [i64:18, i64:12], i64:108, [i64:0, i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8]]]"#
    )
);

// A fused map loop meets its map again (another input fired), the same
// keys under other values, a bottom, and other keys after it: its slots'
// rows stand through each, as the node-walk's instances do. `g` reads
// `v` through `quiet`, so it fires when a key is new or its length changes;
// `h` reads only its standing `acc`, so a new key at the same map length
// does not fire it (only birth and return from bottom do).
run!(
    a_fused_map_loop_keeps_its_rows_while_its_map_stands,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 9 => k + 1, _ => never() };
  let m = select n {
    0 => {"a" => [1], "c" => [3]},
    4 => {"b" => [2, 2], "c" => [3]},
    6 => never(),
    8 => {"c" => [3], "d" => [4]},
    _ => {"b" => [2], "c" => [3]}
  };
  let quiet = |v: Array<i64>| -> i64 array::len(array::map(v, |_| 0));
  let f = #[native] map::fold_kv(m, n, |acc, _, v| acc + quiet(v));
  let r = #[native] map::map_kv(m, |k, v| (k, n + quiet(v)));
  let g = #[native] map::fold_kv(m, 0, |acc, _, v| acc + quiet(v));
  let h = #[native] map::fold_kv(m, 0, |acc, _, _| acc + 1);
  array::group((n, count(f), count(r), count(g), count(h), f, r, g, h), |k, _| k == 9)
}"#,
    prints(
        r#"[[i64:0, i64:1, i64:1, i64:1, i64:1, i64:2, {"a" => i64:1, "c" => i64:1}, i64:2, i64:2], [i64:1, i64:2, i64:2, i64:2, i64:1, i64:3, {"b" => i64:2, "c" => i64:2}, i64:2, i64:2], [i64:2, i64:3, i64:3, i64:2, i64:1, i64:4, {"b" => i64:3, "c" => i64:3}, i64:2, i64:2], [i64:3, i64:4, i64:4, i64:2, i64:1, i64:5, {"b" => i64:4, "c" => i64:4}, i64:2, i64:2], [i64:4, i64:5, i64:5, i64:3, i64:1, i64:7, {"b" => i64:6, "c" => i64:5}, i64:3, i64:2], [i64:5, i64:6, i64:6, i64:4, i64:1, i64:7, {"b" => i64:6, "c" => i64:6}, i64:2, i64:2], [i64:7, i64:7, i64:7, i64:5, i64:2, i64:9, {"b" => i64:8, "c" => i64:8}, i64:2, i64:2], [i64:8, i64:8, i64:8, i64:6, i64:2, i64:10, {"c" => i64:9, "d" => i64:9}, i64:2, i64:2], [i64:9, i64:9, i64:9, i64:7, i64:2, i64:11, {"b" => i64:10, "c" => i64:10}, i64:2, i64:2]]"#
    )
);

// A map traversal whose callback ignores its element fires only on birth,
// key-set change (including same-length key swap), and return from bottom —
// matching `array::map` on unchanged keys, across `map::map`, `map::filter_map`,
// `map::map_kv`, and stateful (per-element) callbacks.
run!(
    map_traversal_fires_only_on_key_change_or_slot_fire,
    r#"{
  let mut i = 0;
  i <- select i { k if k < 5 => k + 1, _ => never() };
  let m = select i {
    2 => {"a" => 1, "c" => 2},
    4 => never(),
    _ => {"a" => 1, "b" => 2}
  };
  let r_map = #[native] map::map(m, |_| 0);
  let r_fm = #[native] map::filter_map(m, |_| `Keep(0));
  let r_kv = #[native] map::map_kv(m, |_, _| ("z", 0));
  let r_state = map::map(m, |_| { let _ = count(0); 0 });
  let c_map = count(r_map);
  let c_fm = count(r_fm);
  let c_kv = count(r_kv);
  let c_state = count(r_state);
  array::group((i, c_map, c_fm, c_kv, c_state), |n, _| n == 5)
}"#,
    prints(
        "[[i64:0, i64:1, i64:1, i64:1, i64:1], [i64:1, i64:1, i64:1, i64:1, i64:1], [i64:2, i64:2, i64:2, i64:2, i64:2], [i64:3, i64:3, i64:3, i64:3, i64:3], [i64:5, i64:4, i64:4, i64:4, i64:4]]"
    )
);

// Persistent value-only updates (`map::insert` on an existing key) keep the key
// set intact, so an element-ignoring `map::map` does not re-fire; inserting a
// new key or replacing a key does.
run!(
    map_insert_same_key_does_not_refire_constant_map,
    r#"{
  let mut i = 0;
  i <- select i { k if k < 4 => k + 1, _ => never() };
  let mut m = {"a" => 0, "b" => 0};
  m <- select i {
    1 => map::insert(m, "a", 10),
    2 => map::insert(m, "b", 20),
    3 => map::insert(m, "c", 30),
    _ => never()
  };
  let r = #[native] map::map(m, |_| 1);
  let hits = count(r);
  select i { 4 => (hits, r), _ => never() }
}"#,
    prints(r#"[i64:2, {"a" => i64:1, "b" => i64:1, "c" => i64:1}]"#)
);
