// The `Collection` constructor trait: `self<'a>` is the receiver's type
// constructor applied to the element type; `use Collection::*` makes
// `map(c, f)` mean the same thing whatever `c` is.

use super::dense_deltas::run_delta;
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, as_i64s, is, prints, refused},
};
use netidx::publisher::Value;

// The built-in Array implementation: the intrinsics, reached through
// the trait's dispatcher.
run!(
    collection_array_map,
    is(Value::I64(12)),
    "/test.gx" => r#"
        use Collection::*;
        let r = map([1, 2, 3], |x| x * 2);
        let result = fold(r, 0, |a, x| a + x)
    "#
);

// The list implementation.
run!(
    collection_list_fold_map_len,
    is(Value::I64(63)),
    "/test.gx" => r#"
        use Collection::*;
        let l = list::from_array([1, 2, 3]);
        let s = fold(l, 0, |a, x| a + x);
        let n = len(map(l, |x| x + 1));
        let result = s * 10 + n
    "#
);

// Map is a collection of its VALUES under the last-parameter hole
// (`self<'a>` ≡ `Map<'k, 'a>`): `map` keeps the keys and maps the
// values; `map::map_kv` remains the pair operation.
run!(
    collection_map_values,
    is(Value::I64(301)),
    "/test.gx" => r#"
        use Collection::*;
        let m = {"a" => 1, "b" => 2};
        let m2 = map(m, |v| v * 10);
        let s = fold(m2, 0, |a, v| a + v);
        let kept = len(filter(m2, |v| v > 15));
        let result = s * 10 + kept
    "#
);

// A parameter typed by the trait is a constructor variable applied to
// a fresh element (`|c: Collection|` ≡ `'c: Collection, c: 'c<'e>`);
// each call site resolves the implementation for its own receiver.
run!(
    collection_generic_param,
    is(Value::I64(10)),
    "/test.gx" => r#"
        use Collection::*;
        let total = |c: Collection| fold(c, 0, |a, x| a + x);
        let result = total([1, 2]) + total(list::from_array([3, 4]))
    "#
);

// Newtype delegation: three required methods over an abstract wrapper
// of an array; `filter`, `map`, `find` and `len` are the defaults.
run!(
    collection_newtype_defaults,
    is(Value::I64(240)),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        use Collection::*;
        let b = filter(Bag([1, 2, 3, 4]), |x| x > 2);
        let m = map(b, |x| x * 10);
        let result = select #[native] find(m, |x| x > 35) {
            null as _ => -1,
            v => len(b) * 100 + v
        }
    "#;
    // `find`'s default fuses whole (filter_map_keep_fuses pins the map
    // and filter defaults).
    FuseExpect::Jit
);

// `find`'s default over a map: the first value `f` accepts, a null one
// included, which ends the search (`5` after it is not the answer); the
// fold fuses.
run!(
    collection_map_find_stops_at_a_null,
    prints("[null, i64:5, null]"),
    "/test.gx" => r#"
        use Collection::*;
        let m: Map<i64, [i64, null]> = {1 => 4, 2 => null, 3 => 5};
        let result = (
            #[native] find(m, |x: [i64, null]| select x { null as _ => true, 5 => true, _ => false }),
            #[native] find(m, |x: [i64, null]| select x { 5 => true, _ => false }),
            #[native] find(m, |x: [i64, null]| select x { 7 => true, _ => false })
        )
    "#;
    FuseExpect::Jit
);

// A cons list the program defines as an abstract recursive ADT; `L<'_>`
// names the constructor and `L<i64>` decomposes to it by name.
run!(
    collection_user_cons_list,
    is(Value::I64(122)),
    "/test.gx" => r#"
        type L<'a> = Abstract<[`C('a, L<'a>), `N]>;
        let rec fold_l = |l: L<'a>, acc: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e| -> 'b throws 'e select l.0 {
            `N => acc,
            `C(x, rest) => fold_l(rest, f(acc, x), f)
        };
        let rec filter_map_l = |l: L<'a>, f: fn(x: 'a) -> [`Keep('b), null] throws 'e| -> L<'b> throws 'e select l.0 {
            `N => L(`N),
            `C(x, rest) => select f(x) {
                null as _ => filter_map_l(rest, f),
                `Keep(y) => L(`C(y, filter_map_l(rest, f)))
            }
        };
        let rec append_l = |a: L<'a>, b: L<'a>| -> L<'a> select a.0 { `N => b, `C(x, rest) => L(`C(x, append_l(rest, b))) };
        let rec flat_map_l = |l: L<'a>, f: fn(x: 'a) -> L<'b> throws 'e| -> L<'b> throws 'e select l.0 {
            `N => L(`N),
            `C(x, rest) => append_l(f(x), flat_map_l(rest, f))
        };
        impl Collection for L<'_> {
            let fold = |l, init, f| fold_l(l, init, f);
            let filter_map = |l, f| filter_map_l(l, f);
            let flat_map = |l, f| flat_map_l(l, f)
        };
        use Collection::*;
        let l: L<i64> = L(`C(1, L(`C(2, L(`C(3, L(`N)))))));
        let doubled = map(l, |x| x * 2);
        let s = fold(doubled, 0, |a, x| a + x);
        let result = s * 10 + len(filter(l, |x| x > 1))
    "#
);

// `find_map` is a default over `fold` with a typed accumulator seed.
run!(
    collection_find_map_default,
    is(Value::I64(30)),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        use Collection::*;
        let result = select find_map(Bag([1, 2, 3]), |x| select x > 2 { true => x * 10, false => null }) {
            null as _ => -1,
            v => v
        }
    "#;
    // The return-position select over `find_map`'s nullable result fuses.
    FuseExpect::Jit
);

// A union receiver is not a constructor.
run!(
    collection_union_receiver_rejected,
    refused("[null, Array<i64>] has no implementation of Collection::map: a constructor trait requires one type constructor"),
    "/test.gx" => r#"
        use Collection::*;
        let x: [Array<i64>, null] = [1, 2];
        let result = map(x, |v| v + 1)
    "#;
    FuseExpect::None
);

// An impl head of a constructor trait names a constructor with the
// hole as its last parameter — a type without parameters is refused.
run!(
    collection_impl_non_constructor_rejected,
    refused("impl Collection for i64: Collection is a constructor trait"),
    "/test.gx" => r#"
        impl Collection for i64 { let fold = |a, i, f| i; let filter_map = |a, f| a; let flat_map = |a, f| a };
        let result = 0
    "#;
    FuseExpect::None
);

// ... and so is a head with the last parameter filled.
run!(
    collection_impl_head_without_hole_rejected,
    refused("impl Collection for Bag<i64>: Collection is a constructor trait"),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<i64> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let result = 0
    "#;
    FuseExpect::None
);

// The hole is legal only in such a head.
run!(
    collection_hole_outside_impl_rejected,
    refused("'_ is the hole of a constructor trait's implementation target"),
    "/test.gx" => r#"
        let x: Array<'_> = [1, 2];
        let result = x
    "#;
    FuseExpect::None
);

// A trait spells its receiver one way: applied (`self<'a>`) throughout
// or bare throughout.
run!(
    collection_trait_mixed_self_rejected,
    refused("a trait spells its receiver one way throughout"),
    "/test.gx" => r#"
        trait Bad { val a: fn(self<'a>) -> i64; val b: fn(self) -> i64 };
        let result = 0
    "#;
    FuseExpect::None
);

// Cross-implementation agreement: the intrinsic, the trait default's
// body shape, and a hand-written recursion agree on values.

run!(
    collection_bodies_fold_array,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let src = array::init(200, |i| i);
        let rec fold_go = |a: Array<i64>, f: fn(acc: i64, x: i64) -> i64, i: i64, acc: i64| -> i64
            select i < array::len(a) {
                true => fold_go(a, f, i + 1, f(acc, a[i]$)),
                false => acc
            };
        let a = array::fold(src, 7, |a, x| a + x);
        let b = fold_go(src, |a, x| a + x, 0, 7);
        let result = (a == b) && (a == 19907)
    "#
);

run!(
    collection_bodies_map_array,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let src = array::init(64, |i| i);
        let rec map_go = |a: Array<i64>, f: fn(x: i64) -> i64, i: i64, out: Array<i64>| -> Array<i64>
            select i < array::len(a) {
                true => map_go(a, f, i + 1, array::push(out, f(a[i]$))),
                false => out
            };
        let a = array::map(src, |x| x * 3 + 1);
        let b = array::filter_map(src, |x| `Keep(x * 3 + 1));
        let c = array::init(array::len(src), |i| src[i]$ * 3 + 1);
        let d = map_go(src, |x| x * 3 + 1, 0, []);
        let result = (a == b) && (b == c) && (c == d)
    "#
);

run!(
    collection_bodies_filter_array,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let src = array::init(64, |i| i);
        let a = array::filter(src, |x| x % 2 == 0);
        let b = array::filter_map(src, |x| select x % 2 == 0 {
            true => `Keep(x),
            false => null
        });
        let result = a == b && array::len(a) == 32
    "#
);

run!(
    collection_bodies_find_array,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let src = array::init(64, |i| i);
        let ffold = |a: Array<i64>, target: i64| -> [i64, null] {
            let init: [`Found(i64), null] = null;
            let found = array::fold(a, init, |acc, x| select acc {
                null as _ => select x == target { true => `Found(x), false => null },
                found => found
            });
            select found { `Found(x) => x, null as _ => null }
        };
        let a1 = array::find(src, |x| x == 40);
        let b1 = ffold(src, 40);
        let a2 = array::find(src, |x| x == 999);
        let b2 = ffold(src, 999);
        let result = (a1 == b1) && (a2 == b2) && opt::contains(b1, 40) && opt::is_none(b2)
    "#
);

run!(
    collection_bodies_flat_map_array,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let src = array::init(64, |i| i);
        let empty: Array<i64> = [];
        let a = array::flat_map(src, |x| [x, x * 2]);
        let b = array::fold(src, empty, |acc, x| array::concat(acc, [x, x * 2]));
        let result = a == b
    "#
);

run!(
    collection_bodies_fold_list,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let l = list::init(200, |i| i);
        let rec lfold_go = |l: List<i64>, f: fn(acc: i64, x: i64) -> i64, acc: i64| -> i64
            select list::uncons(l) {
                null as _ => acc,
                (x, rest) => lfold_go(rest, f, f(acc, x))
            };
        let a = list::fold(l, 7, |a, x| a + x);
        let b = lfold_go(l, |a, x| a + x, 7);
        let result = a == b
    "#
);

run!(
    collection_bodies_fold_map,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let empty: Map<i64, i64> = {};
        let m = array::fold(array::init(200, |i| i), empty, |m, i| map::insert(m, i, i * 2));
        let a = map::fold_kv(m, 0, |acc, _, v| acc + v);
        let b = Collection::fold(m, 0, |acc, v| acc + v);
        let result = a == b && a == 39800
    "#
);

// A total filter_map callback (no null in its return type) fuses.
const FILTER_MAP_TOTAL_CALLBACK: &str = r#"
{
  let a = array::init(10, |i| i);
  #[native] array::fold(array::filter_map(a, |x| `Keep(x * 3 + 1)), 0, |s, x| s + x)
}
"#;

run!(filter_map_total_callback, FILTER_MAP_TOTAL_CALLBACK, is(Value::I64(145)); FuseExpect::Jit);

const LABELED_CALLBACK_DEFAULT_USED: &str = r#"
{
  let x = f64:0.;
  array::fold(
    array::map([i64:10, i64:20, i64:30], |#foo: i64 = i64:42, x| foo + x),
    i64:0,
    |a, e| a + e
  )
}
"#;

run!(
    labeled_callback_default_used,
    LABELED_CALLBACK_DEFAULT_USED,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)");
    FuseExpect::None
);

// A HOF nested under its own callback is a nested loop, not recursion:
// instantiation keys on identity, so the shape fuses.
const NESTED_SAME_INTRINSIC: &str = r#"
{
  let src = array::init(i64:200, |i| i);
  #[native] array::fold(src, i64:0, |acc, x| array::fold([x + i64:1, x * i64:2], acc, |a, y| a + y))
}
"#;

run!(nested_same_intrinsic, NESTED_SAME_INTRINSIC, is(Value::I64(59900)); FuseExpect::Jit);

// The same through `map`, with the inner loop reached via a named lambda.
const NESTED_MAP_IN_MAP: &str = r#"
{
  let src = array::init(i64:100, |i| i);
  let inner = |x| array::map([x, x + i64:1], |y| y * i64:2);
  #[native] array::fold(array::map(src, |x| inner(x)), i64:0, |a, ys| a + array::len(ys))
}
"#;

run!(nested_map_in_map, NESTED_MAP_IN_MAP, is(Value::I64(200)); FuseExpect::Jit);

// The same for a user-written HOF: `apply` nested under its own callback.
const USER_HOF_NESTED: &str = r#"
{
  let apply = |f: fn(x: i64) -> i64, x: i64| f(x);
  let g = |y| y + i64:1;
  let src = array::init(i64:200, |i| i);
  #[native] array::fold(src, i64:0, |a, x| a + apply(|y| apply(g, y), x))
}
"#;

run!(user_hof_nested, USER_HOF_NESTED, is(Value::I64(20100)); FuseExpect::Jit);

// Nested same-def use with different element types: each instantiation
// gets its own cells.
const NESTED_MIXED_TYPES: &str = r#"
{
  let z = i64:0;
  #[native] (z + array::fold([i64:1, i64:2], i64:0, |acc, x|
    acc + x + array::fold(["a", "bb"], i64:0, |a, s| a + str::len(s))))
}
"#;

run!(nested_mixed_types, NESTED_MIXED_TYPES, is(Value::I64(9)); FuseExpect::Jit);

// A function type with a trait-typed parameter has a variable of its own,
// so it stands only as a definition's signature: a formal holding one is
// refused, and the generic function is called by the name a `let` binds.
run!(
    collection_generic_formal_is_refused,
    refused("stands only as a definition's signature"),
    "/test.gx" => r#"
        use Collection::*;
        let n = |c: Collection| fold(c, 0, |acc, x| acc + 1);
        let apply = |f: fn(c: Collection) -> i64| (f([1, 2]), f(["x"]));
        let result = apply(n)
    "#
);

run!(
    collection_generic_function_called_by_name_at_two_types,
    is(Value::I64(21)),
    "/test.gx" => r#"
        use Collection::*;
        let n = |c: Collection| fold(c, 0, |acc, x| acc + 1);
        let result = n([1, 2]) * 10 + n(["x"])
    "#
);

// A function a callback returns is one instance, which its uses decide:
// no binding names it, so it is generic nowhere.
run!(collection_returns_a_generic_function, r#"{
    let fs = array::map([1, 2], |r| {
        let f = 'a: Number + Singleton |#start: 'a = 0, x: 'a| -> 'a start + x;
        f
    });
    let g = fs[0]$;
    g(#start: 3, 4)
}"#, is(Value::I64(7)); FuseExpect::None);

run!(collection_returned_function_is_one_instance, r#"{
    let fs = array::map([1, 2], |r| {
        let f = 'a: Number + Singleton |#start: 'a = 0, x: 'a| -> 'a start + x;
        f
    });
    let g = fs[0]$;
    (g(#start: 3, 4), g(#start: 1.5, 2.0))
}"#, refused("cannot compute with [i64, f64]: both operands must be one numeric type"); FuseExpect::None);

// A resize is not a fire of its own: a collection whose source resized
// while its arm slept recomputes at the wake (its length reads 1) and fires
// nothing, so the sample on it stands at its last value, in the fused loop
// as in the node-walk.
async fn collection_is_quiet_on_a_stale_resize(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut n = 0;
            n <- select n { 8 => never(), v => v + 1 };
            let k = uniq(select n { 0 => 0, 1 => 0, 2 => 0, 3 => 2, _ => 2 });
            let s = uniq(select n { 0 => 1, 1 => 1, 2 => 0, 3 => 0, _ => 1 });
            let xs = select k { 0 => [1, 2, 3], _ => [1] };
            select s {
                0 => array::len(xs) - 100,
                _ => { let m = #[native] array::map(xs, |x| x); array::len(m) * 100 + (m ~ n) }
            }
        }"#,
        mode,
    )
    .await?;
    assert_eq!(as_i64s(&values), vec![300, -97, -99, 100]);
    Ok(())
}

// A slot's arguments read in the boundary its call stands in, so a slot
// that calls through a callback never produced is deleted where its reads
// were registered when the source shrinks.
async fn shrinking_slots_over_an_absent_callback(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut n = 0;
            n <- select n { 4 => never(), v => v + 1 };
            let xs = uniq(select n { 0 => [1, 2, 3], 1 => [1, 2, 3], _ => [1] });
            let f: fn(x: i64) -> [`Keep(i64), null] = never();
            let g: fn(acc: i64, x: i64) -> i64 = never();
            let r = array::filter_map(xs, f);
            let t = array::fold(xs, 0, g);
            array::len(xs)
        }"#,
        mode,
    )
    .await?;
    assert_eq!(as_i64s(&values), vec![3, 1]);
    Ok(())
}

// What a slot's run-time callback reads fires in the slot only when it is
// delivered in a cycle the slot runs: `a` stands at the arm's first entry
// (n = 2, nothing sampled), fires at n = 3 and is sampled, and its fire at
// n = 7, which the arm slept through, is not kept: at n = 9 the sample
// stands.
async fn slot_callback_capture_fires_only_when_delivered(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut a = 0;
            let mode = 0;
            let g = select mode { 0 => |x| a ~ x, _ => |x| x };
            let mut n = 0;
            let mut dummy = 0;
            n <- select n { k if k < 12 => k + 1, _ => never() };
            a <- select n { 2 => 5, 6 => 7, _ => never() };
            select n { 2 | 3 | 9 => { dummy <- n; array::map([n], g) }, _ => never() }
        }"#,
        mode,
    )
    .await?;
    let arr = |n| Value::Array([Value::I64(n)].into());
    assert_eq!(values, vec![arr(3), arr(3)]);
    Ok(())
}

// A bottom source runs no slot: its slots pause until it returns, so a
// raise only a slot under the bottom source would make never happens, and
// a kernel runs no phantom slot over the source's placeholder in the
// root's first cycle, where a slot's constant error would raise. The real
// slots are entered after it, so theirs never fires.
async fn bottom_source_runs_no_slot(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let t = array::iter([0, 1, 2]);
            let mut phantom = 0;
            let mut retained = 0;
            let a = {
                catch(e) phantom <- e ~ phantom + 1;
                #[native] array::map(array::map([1, 2], |z| z + t), |x| {
                    let e: [i64, Error<`E>] = error(`E);
                    e? + x
                })
            };
            let b = {
                catch(e) retained <- e ~ retained + 1;
                let src = select t { 1 => never<Array<i64>>(), _ => [1, 2] };
                #[native] array::map(src, |x| {
                    let e: [i64, Error<`E>] = select t { 1 => error(`E), n => n };
                    e? + x
                })
            };
            (phantom, retained)
        }"#,
        mode,
    )
    .await?;
    let pair = |a, b| Value::Array([Value::I64(a), Value::I64(b)].into());
    assert_eq!(values, [pair(0, 0)]);
    Ok(())
}

// The slots a bottom source paused are owed nothing when it returns: `a`
// fires as the source first arrives (n = 2) and both slots sample it; its
// fire at n = 7, under the bottom source, is not kept, so at n = 9 the
// standing slot's sample stands and the fresh slot has none.
async fn bottom_source_slots_are_owed_nothing_at_the_return(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut a = 0;
            let mut n = 0;
            n <- select n { k if k < 12 => k + 1, _ => never() };
            a <- select n { 1 => 5, 6 => 7, _ => never() };
            let xs = select n { 2 => [n], 9 => [n, n], _ => never() };
            (array::map(xs, |x| a ~ x), array::fold(xs, 0, |acc, x| acc + (a ~ x)))
        }"#,
        mode,
    )
    .await?;
    let pair = |m: &[i64], f| {
        let m = Value::Array(m.iter().map(|i| Value::I64(*i)).collect());
        Value::Array([m, Value::I64(f)].into())
    };
    assert_eq!(values, vec![pair(&[2], 2)]);
    Ok(())
}

// A callee a paused slot binds fresh at the source's return, its
// function value having changed meanwhile, is owed nothing: `a` fired
// while the slot was paused, so the new callee's sample on it has nothing
// to take and the map stays bottom after the return.
async fn bottom_source_fresh_callee_is_owed_nothing(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut a = 0;
            let mut which = 0;
            let gd = select which { 0 => |x| x - 100, _ => |x| a ~ x };
            let mut n = 0;
            n <- select n { k if k < 8 => k + 1, _ => never() };
            a <- select n { 4 => 7, _ => never() };
            which <- select n { 4 => 1, _ => never() };
            let src = select n { k if (k > 2) && (k < 7) => never(), _ => [1] };
            array::map(src, |v| gd(v))
        }"#,
        mode,
    )
    .await?;
    assert_eq!(values, vec![Value::Array([Value::I64(-99)].into()); 3]);
    Ok(())
}

// A fold's init that fires while its source is bottom is not kept: at the
// return the accumulator stands, the slot's sample on it takes nothing, and
// the fold fires what it stood at, once, for its source's return.
async fn bottom_source_fold_init_is_not_kept(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut n = 0;
            n <- select n { k if k < 6 => k + 1, _ => never() };
            let mut i = 0;
            i <- select n { 2 => 100, _ => never() };
            let xs = select n { 3 => never(), _ => [1] };
            array::fold(xs, i, |acc, x| acc ~ (acc + x))
        }"#,
        mode,
    )
    .await?;
    assert_eq!(values, [Value::I64(1), Value::I64(1)]);
    Ok(())
}

modes!(
    shrinking_slots_over_an_absent_callback,
    collection_is_quiet_on_a_stale_resize,
    slot_callback_capture_fires_only_when_delivered,
    bottom_source_runs_no_slot,
    bottom_source_slots_are_owed_nothing_at_the_return,
    bottom_source_fresh_callee_is_owed_nothing,
    bottom_source_fold_init_is_not_kept
);

// filter_map drops an element on null and keeps `Keep(v), null included,
// so the derived map and filter of a program-defined collection keep its
// null elements.
run!(
    filter_map_keeps_with_keep,
    prints("[[i64:1, null, i64:3], [i64:1, i64:3], i64:3, i64:3, i64:2]"),
    "/test.gx" => r#"
        type L<'a> = Abstract<[`C('a, L<'a>), `N]>;
        let rec fold_l = |l: L<'a>, acc: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e| -> 'b throws 'e select l.0 {
            `N => acc,
            `C(x, rest) => fold_l(rest, f(acc, x), f)
        };
        let rec filter_map_l = |l: L<'a>, f: fn(x: 'a) -> [`Keep('b), null] throws 'e| -> L<'b> throws 'e select l.0 {
            `N => L(`N),
            `C(x, rest) => select f(x) {
                null as _ => filter_map_l(rest, f),
                `Keep(y) => L(`C(y, filter_map_l(rest, f)))
            }
        };
        let rec append_l = |a: L<'a>, b: L<'a>| -> L<'a> select a.0 { `N => b, `C(x, rest) => L(`C(x, append_l(rest, b))) };
        let rec flat_map_l = |l: L<'a>, f: fn(x: 'a) -> L<'b> throws 'e| -> L<'b> throws 'e select l.0 {
            `N => L(`N),
            `C(x, rest) => append_l(f(x), flat_map_l(rest, f))
        };
        impl Collection for L<'_> {
            let fold = |l, init, f| fold_l(l, init, f);
            let filter_map = |l, f| filter_map_l(l, f);
            let flat_map = |l, f| flat_map_l(l, f)
        };
        let a: Array<[i64, null]> = [1, null, 3];
        let ln: L<[i64, null]> = L(`C(1, L(`C(null, L(`C(3, L(`N)))))));
        let m: Map<string, [i64, null]> = {"a" => 1, "b" => null};
        let result = [
            cast<Any>(array::filter_map(a, |x| `Keep(x)))$,
            cast<Any>(array::filter_map(a, |x| select x { null as _ => null, v => `Keep(v) }))$,
            cast<Any>(Collection::len(Collection::map(ln, |x| x)))$,
            cast<Any>(Collection::len(Collection::filter(ln, |x| true)))$,
            cast<Any>(map::len(map::filter_map_kv(m, |k, v| `Keep((k, v)))))$
        ]
    "#;
    FuseExpect::Jit
);

// A filter_map callback that keeps with `Keep fuses: the derived map and
// filter of a program-defined collection, and `Keep over each flavor.
run!(
    filter_map_keep_fuses,
    prints(r#"[[i64:1, i64:2, i64:4], [i64:10, i64:20, i64:30], [i64:3, i64:4], {"a" => i64:1, "b" => null}, [i64:1, null]]"#),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let m: Map<string, [i64, null]> = {"a" => 1, "b" => null, "c" => 3};
        let l: List<[i64, null]> = [<1, null, 3>];
        let result = (
            #[native] array::filter_map([1, 2, 3, 4], |x| select x { 3 => null, v => `Keep(v) }),
            #[native] Collection::map(Bag([1, 2, 3]), |x| x * 10).0,
            #[native] Collection::filter(Bag([1, 2, 3, 4]), |x| x > 2).0,
            #[native] map::filter_map_kv(m, |k, v| select v { 3 => null, v => `Keep((k, v)) }),
            #[native] list::filter_map(l, |x| select x { 3 => null, v => `Keep(v) })
        )
    "#;
    FuseExpect::Jit
);

// The fused filter_map loop unwraps the one `Keep layer over each
// collection kind: a kept null, kept strings and tuples, a callback that
// always keeps, one that keeps through a typedef of the marker, and one
// that always drops.
run!(
    filter_map_keep_unwraps_fused,
    prints(
        r#"[[i64:1, null, i64:3], ["one", "3"], [[i64:1, "a"]], [i64:2, i64:4, i64:6], [i64:1, i64:3], ["1", null], {"a" => "x", "b" => null}, [], [], {}]"#
    ),
    "/test.gx" => r#"
        type K = `Keep(i64);
        let xs = [1, 2, 3];
        let l = [<1, 2, 3>];
        let m: Map<string, [string, null]> = {"a" => "x", "b" => null, "c" => "z"};
        let result = (
            #[native] array::filter_map(xs, |x| select x { 2 => `Keep(null), v => `Keep(v) }),
            #[native] array::filter_map(xs, |x| select x { 1 => `Keep("one"), 2 => null, v => `Keep("[v]") }),
            #[native] array::filter_map(xs, |x| select x { 1 => `Keep((x, "a")), _ => null }),
            #[native] array::filter_map(xs, |x| `Keep(x * 2)),
            #[native] array::filter_map(xs, |x| -> [K, null] select x { 2 => null, v => `Keep(v) }),
            #[native] list::filter_map(l, |x| select x { 1 => `Keep("[x]"), 2 => `Keep(null), _ => null }),
            #[native] map::filter_map_kv(m, |k, v| select k { "c" => null, _ => `Keep((k, v)) }),
            #[native] array::filter_map(xs, |x| null),
            #[native] list::filter_map(l, |x| null),
            #[native] map::filter_map_kv(m, |k, v| null)
        )
    "#;
    FuseExpect::Jit
);

// A filter_map callback keeps a value only as `Keep(v)`: a bare one is
// refused, a generic one included, which would otherwise unwrap a 'x that
// is itself a `Keep`.
run!(
    filter_map_generic_bare_value_refused,
    refused("type mismatch [null, `Keep('b: unbound)] does not contain 'x: unbound"),
    "/test.gx" => r#"
        let f = |a: Array<'x>| -> Array<'x> array::filter_map(a, |x| x);
        let result = f([`Keep(1), `Keep(2)])
    "#;
    FuseExpect::None
);

run!(
    filter_map_bare_value_refused,
    refused("type mismatch [null, `Keep('b: unbound)] does not contain i64"),
    "/test.gx" => r#"
        let result = array::filter_map([1, 2, 3], |x| select x > 1 { true => x, false => null })
    "#;
    FuseExpect::None
);

// The hint names the type, wherever a bare value meets one, a typedef'd
// one included.
run!(
    keep_hint_at_any_keep_type,
    refused("type mismatch [null, `Keep(i64)] does not contain i64"),
    "/test.gx" => r#"
        let result: [`Keep(i64), null] = 3
    "#;
    FuseExpect::None
);

run!(
    keep_hint_at_typedef_keep_type,
    refused("type mismatch Opt<i64> does not contain i64"),
    "/test.gx" => r#"
        type Opt<'a> = [`Keep('a), null];
        let cb = |x: i64| -> Opt<i64> x;
        let result = cb(1)
    "#;
    FuseExpect::None
);

// The unwrap strips the one `Keep` layer the callback's type has, so a
// kept value that is itself a `Keep` stays whole, over each flavor, fused
// as node-walked.
run!(
    filter_map_keeps_keep_values_whole,
    prints(r#"[[i64:10, i64:-1, i64:20], [["Keep", i64:1], ["Keep", i64:2]], [["Keep", i64:1]], {"a" => ["Keep", i64:1]}, {"a" => ["Keep", i64:1]}]"#),
    "/test.gx" => r#"
        type T = [`Keep(i64), `Other];
        let g = |xs: Array<'b>| -> Array<'b> #[native] array::filter_map(xs, |x| `Keep(x));
        let r = g([`Keep(1), `Other, `Keep(2)]);
        let m: Map<string, i64> = {"a" => 1};
        let result = (
            #[native] array::map(r, |v: T| select v { `Keep(n) => n * 10, `Other => -1 }),
            #[native] array::filter_map([1, 2], |x| `Keep(`Keep(x))),
            #[native] list::filter_map([<1>], |x| `Keep(`Keep(x))),
            #[native] map::filter_map_kv(m, |k, v| `Keep((k, `Keep(v)))),
            #[native] Collection::filter_map(m, |v| `Keep(`Keep(v)))
        )
    "#;
    FuseExpect::Jit
);

// Keeping a null beside other values: every kept value is `Keep(..)`,
// so the kept type is the union of what the callback keeps.
run!(
    filter_map_keeps_null_beside_values,
    prints(r#"[[i64:2, null, i64:4], {"a" => i64:2, "b" => null}]"#),
    "/test.gx" => r#"
        let xs: Array<[i64, null]> = [1, null, 3, -1];
        let m: Map<string, [i64, null]> = {"a" => 1, "b" => null};
        let result = (
            array::filter_map(xs, |x| select x {
                i64 as v if v > 0 => `Keep(v + 1),
                i64 as _ => null,
                null as _ => `Keep(null)
            }),
            Collection::filter_map(m, |x| select x {
                i64 as v => `Keep(v + 1),
                null as _ => `Keep(null)
            })
        )
    "#
);

run!(
    a_callback_fills_the_labels_it_defaults,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)"),
    "/test.gx" => r#"
        use Collection::*;
        let cb = |#foo: i64 = 100, #bar: i64 = 1, baz| (foo - bar) + baz;
        let f = |c, y| map(c, |#foo: i64 = 100, #bar: i64 = 1, baz| (foo - bar) + baz);
        let result = (
            f([1, 2], 2),
            map([<1, 2>], cb),
            fold([1, 2], 0, |#k: i64 = 10, acc, x| acc + x + k),
            filter({"a" => 1, "b" => 5}, |#lim: i64 = 2, v| v > lim)
        )
    "#
);

// The methods every collection has by default, each a fold: over an
// array, a list, a map (its values), none, and a collection a program
// defines with the three required methods alone.
run!(
    collection_defaults_are_folds_over_any_collection,
    prints("[[false, true, true, false], [true, true, i64:2], [i64:6, f64:4., i64:0, i64:24], [i64:1, f64:2.5, null], [u8:7, u8:10, u8:5, true, false]]"),
    "/test.gx" => r#"
        use Collection as C;
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let a = [3, 1, 2];
        let l = [<1.5, 2.5>];
        let m = {"x" => 4, "y" => 6};
        let e: Array<i64> = [];
        let b = Bag([u8:2, u8:5]);
        let result = (
            (C::is_empty(a), C::is_empty(e), C::contains(a, 2), C::contains(l, 9.0)),
            (C::all(a, |x| x > 0), C::exists(m, |v| v > 5), C::count(a, |x| x > 1)),
            (C::sum(a), C::sum(l), C::sum(e), C::product(m)),
            (C::min(a), C::max(l), C::min(e)),
            (C::sum(b), C::product(b), C::max(b), C::contains(b, u8:5), C::is_empty(b))
        )
    "#
);

// Generic code has no literal of its element's type: `math::zero` and
// `math::one` are the type their result is used as, a declared variable
// of the function around them included, and are constants (one fire).
run!(
    zero_and_one_are_the_type_they_are_used_as,
    prints("[f64:0., u8:1, i64:1, i64:6, f64:4., f64:0., f64:1., u8:6]"),
    "/test.gx" => r#"
        let sum = 'a: Concrete + Number + Singleton |c: Array<'a>| -> 'a
            array::fold(c, math::zero(), |acc, x| acc + x);
        let prod = 'a: Concrete + Number + Singleton |c: Array<'a>| -> 'a
            array::fold(c, math::one(), |acc, x| acc * x);
        let z: f64 = math::zero();
        let o: u8 = math::one();
        let e: Array<f64> = [];
        let result = (z, o, count(z), sum([1, 2, 3]), sum([1.5, 2.5]), sum(e), prod(e), prod([u8:2, u8:3]))
    "#
);

// What the function's body does with the variable is still declared on
// it: the sum needs one numeric type.
run!(
    a_generic_sum_declares_what_its_body_needs,
    refused("the body needs 'a within Singleton, which the signature does not declare"),
    "/test.gx" => r#"
        let sum = 'a: Number + Concrete |c: Array<'a>| -> 'a
            array::fold(c, math::zero(), |acc, x| acc + x);
        let result = sum([1, 2])
    "#
);

run!(
    zero_is_a_number,
    refused("a value here is used as Number and as string, and no value is both"),
    "/test.gx" => r#"
        let z: string = math::zero();
        let result = z
    "#
);

// Each collection's package has the collection's names for its own type,
// and an array and a list the index of the first element a test accepts.
run!(
    the_packages_export_the_collection_names,
    prints("[[false, true, true, true], [true, i64:2, i64:6, i64:6], [i64:1, null, i64:1, null], [true, false, true, i64:2], [f64:4., f64:3.75, f64:1.5, f64:2.5], [i64:1, f64:2.5, null]]"),
    "/test.gx" => r#"
        let a = [3, 1, 2];
        let l = [<1.5, 2.5>];
        let e: Array<i64> = [];
        let result = (
            (array::is_empty(a), array::is_empty(e), array::contains(a, 2), array::all(a, |x| x > 0)),
            (array::exists(a, |x| x > 2), array::count(a, |x| x > 1), array::sum(a), array::product(a)),
            (array::min(a), array::max(e), array::position(a, |x| x == 1), array::position(a, |x| x == 9)),
            (list::contains(l, 2.5), list::all(l, |x| x > 2.0), list::exists(l, |x| x > 2.0), list::count(l, |x| x > 0.0)),
            (list::sum(l), list::product(l), list::min(l), list::max(l)),
            (list::position(l, |x| x == 2.5), list::last(l), list::last([<>]))
        )
    "#
);

// Any collection as an array: the array itself, a list's and a map's
// values, and by default what a fold over the collection passes.
run!(
    to_array_of_any_collection,
    prints("[[i64:1, i64:2], [i64:3, i64:4], [i64:1, i64:2], [i64:5, i64:6, i64:7], [i64:2, i64:1], [i64:0, i64:1]]"),
    "/test.gx" => r#"
        use Collection as C;
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let result = (
            C::to_array([1, 2]),
            C::to_array([<3, 4>]),
            C::to_array({"b" => 2, "a" => 1}),
            C::to_array(Bag([5, 6, 7])),
            list::to_array_rev([<1, 2>]),
            list::cons(0, [<1>])
        )
    "#
);

// Fused, a builtin called with no argument is a constant of its kernel,
// of the type each instance uses it as.
run!(
    a_call_with_no_argument_is_a_constant_of_its_kernel,
    prints("[f64:0., i64:6, f64:4., u8:5, i64:6, f64:4.]"),
    "/test.gx" => r#"
        let total = 'a: Concrete + Number + Singleton |c: Array<'a>| -> 'a
            #[native] array::fold(c, math::zero(), |acc, x| acc + x);
        let z: f64 = #[native] math::zero();
        let result = (
            z,
            total([1, 2, 3]),
            total([1.5, 2.5]),
            total([u8:2, u8:3]),
            #[native] array::product([2, 3]),
            #[native] list::sum([<1.5, 2.5>])
        )
    "#
);

// A builtin that walks a collection takes any of the three the runtime
// provides: an array's elements, a list's, a map's values in key order.
run!(
    builtins_take_any_core_collection,
    prints(r#"["a,b,c,d,e,f,g", "xyz!", true, f64:2.5, "ab", true, true, [u8:1, u16:2, u64:0]]"#),
    "/test.gx" => r#"
        let spec = [`U8(u8:1), `U16(u16:2)];
        let mut x: u8 = never();
        let mut y: u16 = never();
        let rest = buffer::decode(buffer::encode(spec), [<`U8(&mut x), `U16(&mut y)>])$;
        let result = (
            str::join(#sep: ",", "a", ["b", "c"], [<"d", "e">], {2 => "g", 1 => "f"}),
            str::concat([<"x", "y">], "z", {"k" => "!"}),
            sys::join_path("r", [<"a", "b">], {1 => "c"}) == sys::join_path("r", "a", "b", "c"),
            mean([<1, 2>], 3, {"a" => 4.0})$,
            buffer::to_string(buffer::concat(buffer::from_string("a"), [<buffer::from_string("b")>]))$,
            buffer::encode(spec) == buffer::encode([<`U8(u8:1), `U16(u16:2)>]),
            buffer::encode(spec) == buffer::encode({"x" => `U8(u8:1), "y" => `U16(u16:2)}),
            (rest ~ x, rest ~ y, buffer::len(rest))
        )
    "#
);

// What it takes is a `CoreCollection`: a number is none, and neither is
// a collection a program defines.
run!(
    a_core_collection_parameter_refuses_a_scalar,
    refused("type mismatch CoreCollection<Encode> does not contain i64"),
    "/test.gx" => r#"
        let result = buffer::encode(5)
    "#
);

run!(
    a_core_collection_parameter_refuses_a_program_s_collection,
    refused("type mismatch CoreCollection does not contain Bag<'_>"),
    "/test.gx" => r#"
        type Bag<'a> = Abstract<Array<'a>>;
        impl Collection for Bag<'_> {
            let fold = |b, init, f| array::fold(b.0, init, f);
            let filter_map = |b, f| Bag(array::filter_map(b.0, f));
            let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
        };
        let result = buffer::encode(Bag([`U8(u8:1)]))
    "#
);

// A fused fold over a list walks its cells in place, a cell a slot,
// whatever the element and the accumulator are.
run!(
    a_list_fold_walks_its_cells,
    prints(r#"[[i64:10, i64:5, i64:44, f64:4.], ["abc", [i64:9, i64:12], i64:11, i64:3], ["xy", ["a", "b", "c"], i64:2, "c"], [[i64:11, i64:22, i64:33], i64:6, i64:6]]"#),
    "/test.gx" => r#"
        let e: List<i64> = [<>];
        let strs = [<"a", "b", "c">];
        let pairs = [<(1, 2), (3, 4), (5, 6)>];
        let opts: List<[i64, null]> = [<1, null, 7, null, 3>];
        let recs = [<{n: 1, s: "x"}, {n: 2, s: "y"}>];
        let init: [i64, null] = null;
        let result = (
            (
                #[native] list::fold([<1, 2, 3, 4>], 0, |a, x| a + x),
                #[native] list::fold(e, 5, |a, x| a + x),
                #[native] list::fold(pairs, 0, |a, (x, y)| a + x * y),
                #[native] list::sum([<1.5, 2.5>])
            ),
            (
                list::fold(strs, "", |a, x| "[a][x]"),
                list::fold(pairs, (0, 0), |(s, p), (x, y)| (s + x, p + y)),
                list::fold(opts, 0, |a, x| select x { null as _ => a, v => a + v }),
                list::fold(opts, init, |m, x| select x { null as _ => m, v => v })
            ),
            (
                list::fold(recs, "", |a, r| "[a][r.s]"),
                list::fold(strs, [], |a, x| array::push(a, x)),
                list::count([<1, 2, 3>], |x| x > 1),
                list::last(strs)
            ),
            (
                array::map([1, 2, 3], |k| list::fold([<k, k * 10>], 0, |a, x| a + x)),
                list::fold([<[1, 2], [3], []>], 0, |a, xs| a + array::fold(xs, 0, |b, y| b + y)),
                list::fold([<[<1, 2>], [<3>]>], 0, |a, l| a + list::fold(l, 0, |b, y| b + y))
            )
        )
    "#
);

// The walk counts its slots: a list that grows, shrinks or empties is
// folded as it stands, and one that goes bottom leaves its fold bottom.
run!(
    a_walked_list_fold_follows_its_list,
    prints("[[[i64:0, i64:6, i64:6, i64:0], [i64:1, i64:6, i64:7, i64:6], [i64:2, i64:15, i64:17, i64:12], [i64:3, i64:0, i64:3, i64:18], [i64:4, i64:3, i64:7, i64:24], [i64:5, i64:3, i64:8, i64:30], [i64:6, i64:10, i64:16, i64:36], [i64:7, i64:10, i64:17, i64:42], [i64:8, i64:1, i64:9, i64:48], [i64:9, i64:1, i64:10, i64:54]], [[i64:0, i64:106], [i64:1, i64:106], [i64:2, i64:115], [i64:3, i64:100], [i64:6, i64:110], [i64:7, i64:110], [i64:8, i64:101], [i64:9, i64:101]]]"),
    "/test.gx" => r#"
        let mut n = 0;
        n <- select n { k if k < 9 => k + 1, _ => never() };
        let size = select n { 0 => 3, 1 => 3, 2 => 5, 3 => 0, 4 => 2, 5 => 2, 6 => 4, 7 => 4, _ => 1 };
        let l = list::init(size, |i| i + 1);
        let same = [<1, 2, 3>];
        let gated: List<i64> = select n { 4 => never(), 5 => never(), _ => l };
        let r = list::fold(l, 0, |a, x| a + x);
        let rn = list::fold(l, n, |a, x| a + x);
        let cap = list::fold(same, 0, |a, x| a + x * n);
        let rg = list::fold(gated, 100, |a, x| a + x);
        let result = (
            array::group((n, r, rn, cap), |k, _| k == 10),
            array::group((n, rg), |k, _| k == 8)
        )
    "#
);

// Pure callbacks that do not fuse (`re::is_match`, `str::parse`) share one
// runner per worker rather than building a node graph per element, so a
// large collection fits under a small activation budget.
#[tokio::test]
async fn pure_non_fusing_callbacks_share_a_runner() -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{fixture_runtime, next_update};

    let workers = std::thread::available_parallelism().map_or(32, |n| n.get()) as u64;
    let cap = 6 * workers + 32;
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let base = ctx.rt.control().live_activations();
        ctx.rt.control().set_activation_budget(base + cap);
        let compiled = ctx
            .rt
            .compile(literal!(
                r#"{
                    let a = array::init(5000, |i| "line [i]");
                    let b = array::filter(a, |l| re::is_match(#pat: r"7$", l)$);
                    let nums = array::init(5000, |i| "[i]");
                    let parsed: Array<i64> = array::filter_map(nums, |s| select str::parse(s) {
                        error as _ => null,
                        i64 as n => `Keep(n)
                    });
                    let l = list::init(2000, |i| "[i]");
                    let sum = list::fold(l, 0, |acc, s| {
                        let p: Result<i64, `ParseError(string)> = str::parse(s);
                        acc + select p { error as _ => 0, i64 as n => n }
                    });
                    (array::len(b), array::len(parsed), sum)
                }"#
            ))
            .await?;
        let id = compiled.exprs.last().unwrap().id;
        let value = next_update(&ctx.rt, &mut rx, id).await?;
        assert_eq!(format!("{value}"), "[i64:500, i64:5000, i64:1999000]", "{mode:?}");
        let held = ctx.rt.control().live_activations().saturating_sub(base);
        assert!(held <= cap, "{mode:?}: expected <= {cap} activations, got {held}");
        drop(compiled);
        ctx.shutdown().await;
    }
    Ok(())
}

// A shared pure runner reacts to captured changes, dynamic callback rebinds
// (including while the source is bottom and switching to a stateful callback),
// stale vs fired fold initializers, emptying/refilling, and #[parallel].
run!(
    pure_non_fusing_callback_reacts_to_rebind_and_captures,
    prints("[[[i64:0, i64:2, i64:6, i64:6], [i64:1, i64:1, i64:6, i64:7], [i64:2, i64:2, i64:0, i64:2], [i64:3, i64:2, i64:30, i64:33], [i64:4, i64:2, i64:9, i64:13], [i64:5, i64:2, i64:9, i64:14]], [[i64:0, i64:2], [i64:2, i64:1], [i64:3, i64:2], [i64:4, i64:2], [i64:5, i64:2]], i64:3]"),
    "/test.gx" => r#"
        let mut n = 0;
        n <- select n { k if k < 5 => k + 1, _ => never() };
        let words = ["a1", "b2", "a3", "c4"];
        let pat = select n { 0 => r"^a", 1 => r"^b", _ => r"[13]$" };
        let by_cap = array::filter(words, |s| re::is_match(#pat: pat, s)$);
        let mut p = 0;
        p <- select n { 0 => 1, 2 => 2, _ => never() };
        let pred: fn(s: string) -> bool = select p {
            0 => |s| re::is_match(#pat: r"^a", s)$,
            1 => |s| re::is_match(#pat: r"^b", s)$,
            _ => |s| { let c = count(s); c > 0 && str::starts_with(#pfx: "a", s) }
        };
        let gated: Array<string> = select n { 1 => never(), _ => words };
        let dyn_filt = array::filter(gated, pred);
        let nums = select n {
            0 => ["1", "2", "3"],
            1 => ["1", "2", "3"],
            2 => [],
            3 => ["10", "x", "20"],
            _ => ["4", "5"]
        };
        let sum_stale = array::fold(nums, 0, |a, s| {
            let parsed: Result<i64, `ParseError(string)> = str::parse(s);
            a + select parsed { error as _ => 0, i64 as k => k }
        });
        let sum_fired = array::fold(nums, n, |a, s| {
            let parsed: Result<i64, `ParseError(string)> = str::parse(s);
            a + select parsed { error as _ => 0, i64 as k => k }
        });
        let par_filt = #[parallel] array::filter(words, |s| re::is_match(#pat: r"^[ab]", s)$);
        let result = (
            array::group((n, array::len(by_cap), sum_stale, sum_fired), |k, _| k == 6),
            array::group((n, array::len(dyn_filt)), |k, _| k == 5),
            array::len(par_filt)
        )
    "#
);

// Bind-driven fold accumulators: entering a body after birth, waking an arm
// whose source grew during sleep, entering by a guard flip, or activating a
// callee over a standing source keeps fresh fold slots' accumulators quiet
// across fused, pure non-fusing, and per-element stateful folds.
run!(
    fold_fresh_slot_acc_stays_quiet_at_entry_and_wake,
    prints("[i64:1, i64:1, i64:3, i64:0, i64:0, i64:-1, i64:0, i64:0, i64:0, i64:0, i64:1, i64:0, i64:1, i64:4, i64:6]"),
    "/test.gx" => r#"
        let mut n = 0;
        n <- select n { k if k < 6 => k + 1, _ => never() };
        let mut src = [1, 2];
        src <- select n { 2 => [1, 2, 3], _ => never() };
        let fixed = [1, 2];
        let mut msrc = { "a" => 1, "c" => 3 };
        msrc <- select n { 2 => { "a" => 1, "b" => 2, "c" => 3 }, _ => never() };
        let mfixed = { "a" => 1, "b" => 2 };
        let mut cf = 0; let mut cm = 0; let mut w = -1;
        let mut gf = 0; let mut gm = 0; let mut v = -1;
        let mut arm_pure = 0; let mut arm_state = 0; let mut arm_const = 0; let mut callee_c = 0;
        let mut m_arm = 0; let mut m_wake = 0; let mut m_val = -1; let mut m_read = -1;
        let sum = |a: Array<i64>| array::fold(a, 0, |acc: i64, x: i64| acc + x);
        let inc = |a: Array<i64>| array::map(a, |x: i64| x + 1);
        let msum = |m: Map<string, i64>| map::fold(m, 0, |acc: i64, x: i64| acc + x);
        let run_callee = |a: Array<i64>| {
            callee_c <- count(array::fold(a, 5, |acc: i64, _: i64| acc));
            0
        };
        select n % 4 < 2 {
            true => {
                let f = sum(src);
                cf <- count(f);
                w <- f;
                cm <- count(inc(src));
                let mf = msum(msrc);
                m_wake <- count(mf);
                m_val <- mf;
                m_read <- n ~ mf;
                0
            },
            false => -1
        };
        select 5 {
            k if n > 2 => {
                let f = sum(fixed);
                gf <- count(f);
                v <- f;
                gm <- count(inc(fixed));
                k
            },
            _ => -1
        };
        select n {
            0 => 0,
            _ => {
                arm_const <- count(array::fold([1, 2, 3], 5, |acc, _| acc));
                arm_pure <- count(array::fold(["1", "2"], 5, |acc, s| {
                    let _: [i64, Error<Any>] = str::parse(s);
                    acc
                }));
                arm_state <- count(array::fold([1, 2], 5, |acc, x| {
                    let _ = count(x);
                    acc
                }));
                m_arm <- count(map::fold(mfixed, 5, |acc, _| acc));
                run_callee(fixed)
            }
        };
        let mut raised = 0;
        let grew = {
            catch(e) raised <- e ~ raised + 1;
            let e0: [i64, Error<`E>] = error(`E);
            array::fold(array::init(select n { k if k < 4 => k + 1, _ => never() }, |i| i), e0, |acc, _| {
                let _ = acc?;
                acc
            })
        };
        let result = select n {
            6 => (cf, cm, w, gf, gm, v, arm_const, arm_pure, arm_state, callee_c, raised, m_arm, m_wake, m_val, m_read),
            _ => never()
        }
    "#
);

// Nested collection calls inside run-time instances (recursive activations and
// collection slots) defer building their callee until first dispatch or fusion,
// while still fusing #[native]/fusible siblings, binding cleanly when reached
// later, and resolving callbacks forwarded through fn-typed formals.
run!(
    deferred_nested_collections_dispatch_and_fuse,
    prints("[[i64:0, i64:69, [i64:11, i64:12, i64:13], [i64:2, i64:3, i64:4]], [i64:1, i64:66, [i64:11, i64:12, i64:13], [i64:2, i64:4, i64:6]], [i64:2, i64:64, [i64:11, i64:14, i64:13], [i64:2, i64:4, i64:6]], [i64:3, i64:63, [i64:11, i64:12, i64:14], [i64:2, i64:4, i64:6]]]"),
    "/test.gx" => r#"
        let mut k = 0;
        k <- select k { n if n < 3 => n + 1, _ => never() };
        let fixed = [10, 20, 30];
        let rec countdown = |n: i64| -> i64 select n {
            0 => array::fold(fixed, 0, |a, x| a + x) + array::len(array::map(fixed, |x| x + 1)),
            m => m + countdown(m - 1)
        };
        let rec_res = countdown(3 - k);
        let stateful_slots = array::map([0, 1, 2], |x| {
            let c = count(x);
            let skipped_then_reached = select k {
                2 if x == 1 => array::len(array::map([k ~ x, k ~ (x + 1)], |y| count(y))),
                _ => 0
            };
            let sibling_fused = #[native] array::fold([x, 10], 0, |a, y| a + y);
            let arm_fused = select k {
                3 if x == 2 => #[native] array::len(array::map([x], |y| y + 1)),
                _ => 0
            };
            c + skipped_then_reached + sibling_fused + arm_fused
        });
        let apply_cb = |cb: fn(x: i64) -> i64, xs: Array<i64>| array::map(xs, cb);
        let dyn_cb: fn(x: i64) -> i64 = select k { 0 => |x| x + 1, _ => |x| x * 2 };
        let hof_res = apply_cb(dyn_cb, [1, 2, 3]);
        let result = array::group((k, rec_res, stateful_slots, hof_res), |n, _| n == 4)
    "#;
    FuseExpect::Jit
);

// Fused loops cache their result across invocations when source, init, and
// captures stand quiet, while recomputing on arm re-entry, wake, source/init/
// capture updates, and across every loop flavor and accumulator shape.
run!(
    fused_loop_result_cache_tracks_arms_captures_and_shapes,
    prints(r#"[[i64:0, [i64:101, i64:102, i64:103], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:11, [i64:11, i64:6], "s:1,2,3,", i64:13], [[i64:2, i64:3], [i64:20, i64:30], [i64:1, i64:-1, i64:2, i64:-2, i64:3, i64:-3], i64:2, i64:200, [i64:1, i64:2, i64:3]], [i64:3, i64:3], i64:9, i64:1], [i64:1, [i64:101, i64:102, i64:103], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:11, [i64:11, i64:6], "s:1,2,3,", i64:13], [[i64:2, i64:3], [i64:20, i64:30], [i64:1, i64:-1, i64:2, i64:-2, i64:3, i64:-3], i64:2, i64:200, [i64:1, i64:2, i64:3]], [i64:4, i64:4], i64:9, i64:2], [i64:2, [i64:101, i64:102, i64:103], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:11, [i64:11, i64:6], "s:1,2,3,", i64:13], [[i64:2, i64:3], [i64:20, i64:30], [i64:1, i64:-1, i64:2, i64:-2, i64:3, i64:-3], i64:2, i64:200, [i64:1, i64:2, i64:3]], [i64:5, i64:5], i64:9, i64:3], [i64:3, [], [], {}, [i64:0, [i64:0, i64:0], "", null], [[], [], [], null, null, []], [i64:6, i64:6], i64:0, i64:4], [i64:4, [], [], {}, [i64:0, [i64:0, i64:0], "", null], [[], [], [], null, null, []], [i64:7, i64:7], i64:0, i64:5], [i64:5, [i64:210, i64:220], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:35, [i64:35, i64:200], "s:10,20,", i64:70], [[i64:10, i64:20], [i64:100, i64:200], [i64:10, i64:-10, i64:20, i64:-20], i64:10, i64:1000, [i64:1, i64:2]], [i64:7, i64:7], i64:32, i64:6], [i64:6, [i64:210, i64:220], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:35, [i64:35, i64:200], "s:10,20,", i64:30], [[i64:10, i64:20], [i64:100, i64:200], [i64:10, i64:-10, i64:20, i64:-20], i64:10, i64:1000, [i64:1, i64:2]], [i64:8, i64:8], i64:32, i64:7], [i64:7, [i64:210, i64:220], [i64:2, i64:4], {"a" => i64:2, "b" => i64:3}, [i64:80, [i64:80, i64:200], "s:10,20,", i64:30], [[i64:10, i64:20], [i64:100, i64:200], [i64:10, i64:-10, i64:20, i64:-20], i64:10, i64:1000, [i64:1, i64:2]], [i64:9, i64:9], i64:32, i64:8]]"#),
    "/test.gx" => r#"
        let mut k = 0;
        k <- select k { n if n < 7 => n + 1, _ => never() };
        let mut xs = [1, 2, 3];
        xs <- select k { 4 => [10, 20], _ => never() };
        let mut cap = 100;
        cap <- select k { 2 => 200, _ => never() };
        let opt_cap: i64 = select k { 3 => never(), 4 => never(), 5 => 50, _ => 10 };
        let mut init_v = 5;
        init_v <- select k { 6 => 50, _ => never() };
        let gated_xs: Array<i64> = select k { 3 => never(), _ => xs };
        let mode = select k { 3 => `B, 4 => `B, _ => `A };

        let f_map = |m: [`A, `B], a: Array<i64>, c: i64| select m {
            `A => array::map(a, |x| x + c),
            `B => []
        };
        let f_list = |m: [`A, `B], l: List<i64>| select m {
            `A => list::map(l, |x| x * 2),
            `B => [<>]
        };
        let f_cmap = |m: [`A, `B], mp: Map<string, i64>| select m {
            `A => map::map(mp, |v| v + 1),
            `B => {}
        };
        let f_folds = |m: [`A, `B], a: Array<i64>, iv: i64, oc: i64| select m {
            `A => (
                array::fold(a, iv, |acc, x| acc + x),
                array::fold(a, (iv, 1), |(s, p), x| (s + x, p * x)),
                array::fold(a, "s:", |acc, x| "[acc][x],"),
                array::fold(a, null, |prev: [i64, null], x| x + oc)
            ),
            `B => (0, (0, 0), "", null)
        };
        let f_misc = |m: [`A, `B], a: Array<i64>| select m {
            `A => (
                array::filter(a, |x| x > 1),
                array::filter_map(a, |x| select x > 1 { true => `Keep(x * 10), false => null }),
                array::flat_map(a, |x| [x, -x]),
                array::find(a, |x| x > 1),
                array::find_map(a, |x| select x > 1 { true => x * 100, false => null }),
                array::init(array::len(a), |j| j + 1)
            ),
            `B => ([], [], [], null, null, [])
        };
        let ls = [<1, 2>];
        let mp = { "a" => 1, "b" => 2 };
        let r_map = #[native] f_map(mode, xs, cap);
        let r_list = #[native] f_list(mode, ls);
        let r_cmap = #[native] f_cmap(mode, mp);
        let r_folds = #[native] f_folds(mode, gated_xs, init_v, opt_cap);
        let r_misc = #[native] f_misc(mode, xs);
        let r_nested = #[native] array::map([1, 2], |x| k + array::len(array::map(xs, |y| x + y)));
        let r_wake = select k {
            3 => 0,
            4 => 0,
            _ => #[native] array::fold(f_map(`A, xs, 1), 0, |s, v| s + v)
        };
        let result = array::group(
            (k, r_map, r_list, r_cmap, r_folds, r_misc, r_nested, r_wake, count(r_map)),
            |n, _| n == 8
        )
    "#;
    FuseExpect::Jit
);

// Fused loop result caches handle capture/source bottom transitions, keyed
// map outer loops whose keys come and go, and seq-step rebirths cleanly.
run!(
    fused_loop_result_cache_handles_bottoms_keyed_maps_and_rebirth,
    prints(r#"[[[i64:0, [i64:11, i64:12, i64:13]], [i64:1, [i64:11, i64:12, i64:13]], [i64:4, [i64:11, i64:12, i64:13]], [i64:5, [i64:11, i64:12, i64:13]], [i64:6, [i64:11, i64:12, i64:13]]], [[i64:0, [i64:10, i64:20, i64:30]], [i64:1, [i64:10, i64:20, i64:30]], [i64:4, [i64:10, i64:20, i64:30]], [i64:5, [i64:10, i64:20, i64:30]], [i64:6, [i64:10, i64:20, i64:30]]], [[i64:0, {"a" => i64:3, "b" => i64:3}], [i64:1, {"a" => i64:4, "b" => i64:4}], [i64:2, {"a" => i64:5, "c" => i64:5}], [i64:3, {"c" => i64:6}], [i64:4, {"a" => i64:7, "c" => i64:7}], [i64:5, {"a" => i64:8, "c" => i64:8}], [i64:6, {"a" => i64:9, "c" => i64:9}]], [[i64:0, [i64:10, i64:20, i64:30]], [i64:2, [i64:10, i64:20, i64:30]], [i64:4, [i64:10, i64:20, i64:30]], [i64:6, [i64:10, i64:20, i64:30]]]]"#),
    "/test.gx" => r#"
        let mut k = 0;
        k <- select k { n if n < 6 => n + 1, _ => never() };
        let xs = [1, 2, 3];
        let opt_cap: i64 = select k { 2 => never(), 3 => never(), 4 => 10, _ => 10 };
        let gated_xs: Array<i64> = select k { 2 => never(), 3 => never(), _ => xs };
        let f_cap = |tick: i64, a: Array<i64>, oc: i64| (tick, array::map(a, |x| x + oc));
        let f_src = |tick: i64, a: Array<i64>| (tick, array::map(a, |x| x * 10));
        let r_cap = #[native] f_cap(k, xs, opt_cap);
        let r_src = #[native] f_src(k, gated_xs);
        let mp = select k {
            0 => { "a" => 1, "b" => 2 },
            1 => { "a" => 1, "b" => 2 },
            2 => { "a" => 1, "c" => 3 },
            3 => { "c" => 3 },
            _ => { "a" => 10, "c" => 3 }
        };
        let r_keyed = #[native] map::map(mp, |v| k + array::len(array::map(xs, |y| v + y)));
        let s_out = seq k {
            let cur = #[native] f_src(k, xs);
            cur
        };
        let result = (
            array::group(r_cap, |n, _| n == 5),
            array::group(r_src, |n, _| n == 5),
            array::group((k, r_keyed), |n, _| n == 7),
            array::group(s_out, |n, _| n == 4)
        )
    "#;
    FuseExpect::Jit
);

// A tail-loop kernel shares each callee's site block across its iterations,
// so loop result caching is disabled in direct and transitive callees of a
// tail loop rather than serving a later iteration's entry to an earlier one.
run!(
    fused_loop_result_cache_disabled_under_tail_loop_caller,
    prints(r#"[[i64:0, i64:36, i64:36, i64:36], [i64:1, i64:36, i64:36, i64:36], [i64:2, i64:0, i64:0, i64:0], [i64:3, i64:36, i64:36, i64:36], [i64:4, i64:36, i64:36, i64:36]]"#),
    "/test.gx" => r#"
        let mut k = 0;
        k <- select k { n if n < 4 => n + 1, _ => never() };
        let xs = [1, 2, 3];
        let mode = select k { 2 => `B, _ => `A };
        let helper = |a: Array<i64>, n: i64| array::fold(a, 0, |acc, x| acc + x + n);
        let mid = |a: Array<i64>, n: i64| helper(a, n);
        let rec sum_down = |n: i64, a: Array<i64>, h: fn(a: Array<i64>, n: i64) -> i64, acc: i64| -> i64
            select n {
                0 => acc,
                _ => sum_down(n - 1, a, h, acc + h(a, n))
            };
        let run_direct = |m: [`A, `B], a: Array<i64>| select m {
            `A => sum_down(3, a, helper, 0),
            `B => 0
        };
        let run_trans = |m: [`A, `B], a: Array<i64>| select m {
            `A => sum_down(3, a, mid, 0),
            `B => 0
        };
        let run_dyn = |m: [`A, `B], a: Array<i64>| {
            let h = |arr: Array<i64>, n: i64| array::fold(arr, 0, |acc, x| acc + x + n);
            let rec go = |n: i64, arr: Array<i64>, acc: i64| -> i64 select n {
                0 => acc,
                _ => go(n - 1, arr, acc + h(arr, n))
            };
            select m { `A => go(3, a, 0), `B => 0 }
        };
        let f_dyn = select true { true => run_dyn, false => run_dyn };
        let d = #[native] run_direct(mode, xs);
        let t = #[native] run_trans(mode, xs);
        let u = f_dyn(mode, xs);
        let result = array::group((k, d, t, u), |n, _| n == 5)
    "#;
    FuseExpect::Jit
);

run!(
    dynamic_collection_intrinsic_over_union_source_and_callback,
    prints(r#"[[i64:11, i64:12], ["a", "b"], [i64:2, i64:3]]"#),
    "/test.gx" => r#"
        let amap_i = (|x: i64| array::map)(0);
        let amap_s = (|x: i64| array::map)(0);
        let amap_cb = (|x: i64| array::map)(0);
        let xs: [Array<i64>, Array<string>] = [1, 2];
        let ys: [Array<i64>, Array<string>] = ["a", "b"];
        let cb1 = |x: i64| x + 1;
        let cb2 = |x: i64| x * 2;
        let cb = select true { true => cb1, false => cb2 };
        let result = (
            amap_i(xs, |v| select v { i64 as n => n + 10, string as _ => 0 }),
            amap_s(ys, |v| select v { string as s => s, i64 as _ => "" }),
            amap_cb([1, 2], cb)
        )
    "#;
    FuseExpect::Jit
);

run!(
    collection_fold_implicit_throws_respects_bottom_demand,
    is(Value::I64(0)),
    "/test.gx" => r#"
        let xs = [1];
        let mut err: Error<Any> = never();
        catch(e) err <- e;
        let f = |#a: string, #b: i64| -> i64 Collection::fold(xs, 0, |x, y| x);
        let _ = f(#a: "", #b: 0);
        let h = |g: fn(#a: string, #b: i64) -> i64| -> i64 g(#a: "", #b: 0);
        let result = h(f)
    "#
);

run!(
    claimed_outer_cell_lowers_feeders_for_collection_callback,
    is(Value::I64(0)),
    "/test.gx" => r#"
        let i = 0;
        let clock = sys::time::timer;
        let q = queuefn(#clock, |x: i64| -> i64 x);
        let _ = {
            let f = |x: i64| array::map(array::init(4, |j| j), |y| (q(y) ~ i, y));
            f(0)
        };
        let _ = {
            let g = |#d = array::map(array::init(4, |j| j), |y| (q(y) ~ i, y)), x: i64| d;
            g(0)
        };
        let result = i
    "#
);

run!(
    seq_step_reentry_constant_map_and_fold_complete,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 24 => n + 1, _ => never() };
    let trig = select step { 1 => 1, 8 => 2, 16 => 3, _ => never() };
    let xs = [10, 20];
    let init0 = 0;
    let m = seq trig {
        let a = (array::map(live(xs), |_| 42), array::fold(live(xs), live(init0), |_, _| 99));
        let b = (array::map(live(xs), |_| {
            let mut s = 0;
            s <- select live(step) { 999 => 1, _ => never() };
            42
        }), live(init0));
        (trig, a.0, a.1, b.0)
    };
    let n = count(m);
    select step { 23 => (n, m), _ => never() }
}"#,
    prints("[i64:3, [i64:3, [i64:42, i64:42], i64:99, [i64:42, i64:42]]]")
);

run!(
    seq_per_element_slot_resets_written_bottom_bind,
    r#"{
    let mut clk = 0;
    clk <- select clk { n if n < 20 => n + 1, _ => never() };
    let trig = select clk { 0 => 1, 10 => 2, _ => never() };
    let xs = [10, 20];
    let out = seq trig {
        any(
            select live(clk) { 5 | 15 => 1, _ => never() } ~ array::map(live(xs), |x| {
                let mut s = never();
                s <- select live(clk) { 3 => x + 1, _ => never() };
                s
            }),
            select live(clk) { 16 => [-1, -1], _ => never() }
        )
    };
    array::group(out, |n, _| n == 2)
}"#,
    prints("[[i64:11, i64:21], [i64:-1, i64:-1]]")
);

run!(
    select_arm_wake_map_updates_moved_outer_capture,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4, 5, 6]);
    let mut k = 10;
    k <- select clk { 2 => 100, _ => never() };
    let on_arm = select clk { 0 | 1 | 4 | 5 | 6 => true, _ => false };
    let r_pure = select on_arm {
        true => array::map([1, 2], |x| x + k),
        false => [0, 0]
    };
    let r_elem = select on_arm {
        true => array::map([1, 2], |x| {
            let mut s = 0;
            s <- select clk { 1 => 0, _ => never() };
            select k { n => x + n + s }
        }),
        false => [0, 0]
    };
    select clk { 5 => (r_pure, r_elem), _ => never() }
}"#,
    prints("[[i64:101, i64:102], [i64:101, i64:102]]")
);

run!(
    nested_and_union_parameterized_fn_typedefs_in_map,
    r#"{
        use core::Collection::*;
        type Id<'a> = 'a;
        type MyFn<'a> = fn(i64) -> 'a;
        let f: Id<Id<fn(i64) -> i64>> = |x: i64| x + 1;
        let g: [MyFn<i64>, MyFn<string>] = |x: i64| "s[x]";
        (map([1, 2], f), map([1, 2], g))
    }"#,
    prints("[[i64:2, i64:3], [\"s1\", \"s2\"]]")
);

run!(
    array_sum_and_product_require_concrete_element_type,
    refused("the type 'a must be known here, an operation reads it to know what to make"),
    "/test.gx" => r#"
        let result = array::product([])
    "#
);

run!(
    abstract_union_rejects_mismatched_abstract_arg,
    refused("does not contain Box<fn(n: i64) -> i64>"),
    "/test.gx" => r#"
        let rec f = |n: i64| -> i64 {
            type Box<'a> = Abstract<'a>;
            let x: [Box<i64>, Box<string>] = Box(f);
            select x { Box<i64> as _ => 1, Box<string> as _ => 2 }
        };
        let result = f(0)
    "#
);

run!(
    omitted_default_capturing_fnode_local_delivers_updates,
    r#"{
        let mk = |k: i64| |#d = k, x: i64| d + x;
        let mut a = 0;
        a <- select a { n if n < 3 => n + 1, _ => never() };
        array::group(mk({ let y = a; y * 10 })(1), |n, _| n == 4)
    }"#,
    prints("[i64:1, i64:11, i64:21, i64:31]")
);

// Shared pure collection runners preserve trait-dispatch MOVED results when a
// union element, union capture, or union fold init fires (including callbacks
// kept in the node-walk via `re::is_match`).
run!(
    pure_collection_union_dispatch_element_capture_and_init,
    r#"{
        trait T { val m: fn(self, s: string) -> i64 };
        impl T for i64 {
            let m = |s, k| select re::is_match(#pat: "a", k)$ { true => 1, false => -1 }
        };
        impl T for string {
            let m = |s, k| select re::is_match(#pat: "a", k)$ { true => 2, false => -2 }
        };
        let mut i = 0;
        i <- select i { k if k < 3 => k + 1, _ => never() };
        let a: Array<[i64, string]> = select i {
            0 => [1, 1],
            1 => [1, "b"],
            2 => ["a", "b"],
            _ => ["a", 1]
        };
        let cap: [i64, string] = select i { 0 | 2 => 1, _ => "b" };
        let init_u: [i64, string] = select i { 0 | 2 => 1, _ => "b" };
        let name = "a";
        let me = array::map(a, |x| T::m(x, name));
        let fe = array::fold(a, 0, |acc, x| acc * 10 + T::m(x, name));
        let mc = array::map([0], |_| T::m(cap, name));
        let fc = array::fold([0], 0, |acc, _| acc * 10 + T::m(cap, name));
        let fi = array::fold([0], init_u, |acc, _| T::m(acc, name));
        array::group((i ~ me, i ~ fe, i ~ mc, i ~ fc, i ~ fi), |n, _| n == 4)
    }"#,
    prints(
        "[[[i64:1, i64:1], i64:11, [i64:1], i64:1, i64:1], [[i64:1, i64:2], i64:12, [i64:2], i64:2, i64:2], [[i64:2, i64:2], i64:22, [i64:1], i64:1, i64:1], [[i64:2, i64:1], i64:21, [i64:2], i64:2, i64:2]]"
    )
);
