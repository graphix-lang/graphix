// Tests for by-reference operations

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, is, prints, refused},
};
use netidx::publisher::Value;

// A reference is its own runtime form: under `Any` no number test takes
// it, a cast refuses it, and it prints as `&ref`.
run!(any_holds_no_reference_number, r#"
{
  let id = |p: Any| -> u64 select p { u64 as n => n, _ => u64:0 };
  let x = 41;
  let a: Any = &x;
  "[id(&x)] [id(u64:7)] [a] [cast<u64>(a)]"
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s
    == r#"0 7 &ref error:`InvalidCast("can't cast &ref to u64: an abstract value has no primitive form")"#);
    FuseExpect::None);

const BYREF_DEREF: &str = r#"
{
  let a = 42;
  let x = &a;
  *x
}
"#;

run!(byref_deref, BYREF_DEREF, is(Value::I64(42)); FuseExpect::None);

const BYREF_TUPLE: &str = r#"
{
  let r = &(1, 2);
  let t = *r;
  t.0 + t.1
}
"#;

run!(byref_tuple, BYREF_TUPLE, is(Value::I64(3)); FuseExpect::Jit);

const BYREF_PATTERN: &str = r#"
{
  let r = &42;
  select r {
    &i64 as v => *v
  }
}
"#;

run!(byref_pattern, BYREF_PATTERN, is(Value::I64(42)); FuseExpect::None);

const CONNECT_DEREF0: &str = r#"
{
  let mut v = 41;
  let r = &mut v;
  *r <- *r + 1;
  array::group(v, |n, _| n == 2)
}
"#;

run!(connect_deref0, CONNECT_DEREF0, prints("[i64:41, i64:42]"); FuseExpect::None);

const CONNECT_DEREF1: &str = r#"
{
  let f = |x: &mut i64| *x <- *x + 1;
  let mut v = 41;
  f(&mut v);
  array::group(v, |n, _| n == 2)
}
"#;

run!(connect_deref1, CONNECT_DEREF1, prints("[i64:41, i64:42]"); FuseExpect::None);

// Refs are first-class runtime values, so a ref read back out of a
// container derefs like any other (`*(a[0]$)` over `Array<&i64>`).
const DEREF_FROM_ARRAY: &str = r#"
{
  let v = 42;
  let a = [&v];
  *(a[0]$)
}
"#;

run!(deref_from_array, DEREF_FROM_ARRAY, is(Value::I64(42)); FuseExpect::None);

const DEREF_FROM_TUPLE_FIELD: &str = r#"
{
  let v = 7;
  let p = (&v, 1);
  let s = { x: &v };
  *(p.0) + *(s.x)
}
"#;

run!(deref_from_tuple_field, DEREF_FROM_TUPLE_FIELD, is(Value::I64(14)); FuseExpect::None);

// Place references (design/place_references.md).

// Reads and writes through every accessor kind; the root value is
// rebuilt along the path.
const PLACE_READ_WRITE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = [10, 20, 30];
  let mut s = { x: 5, tags: ["p", "q"] };
  let mut t = (7, 8);
  let mut m = {"k" => 9};
  let ra = &mut a[1];
  let rs = &mut s.x;
  let rn = &mut s.tags[0];
  let rt = &mut t.1;
  let rm = &mut m{"k"};
  let before = once((*ra, *rs, *rn, *rt, *rm));
  let t1 = select step { 2 => null, _ => never() };
  *ra <- t1 ~ 21;
  *rs <- t1 ~ 6;
  *rn <- t1 ~ "P";
  *rt <- t1 ~ 88;
  *rm <- t1 ~ 99;
  let t2 = select step { 5 => null, _ => never() };
  t2 ~ (before, a, s, t, m{"k"}$, (*ra, *rs, *rn, *rt, *rm))
}
"#;

run!(place_read_write, PLACE_READ_WRITE, prints(r#"[[i64:20, i64:5, "p", i64:8, i64:9], [i64:10, i64:21, i64:30], [["tags", ["P", "q"]], ["x", i64:6]], [i64:7, i64:88], i64:99, [i64:21, i64:6, "P", i64:88, i64:99]]"#); FuseExpect::Jit);

// A moving reference points where its key says when it fires; two
// writes to one root in one cycle both land; a write past an array's
// end is dropped and the root is untouched.
const PLACE_MOVE_SIBLINGS_BAD: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = [1, 2, 3];
  let mut i = 0;
  let r = &mut a[i];
  let r0 = &mut a[0];
  let r2 = &mut a[2];
  let bad = &mut a[7];
  let first = once(*r);
  let t1 = select step { 2 => null, _ => never() };
  i <- t1 ~ 2;
  let t2 = select step { 5 => null, _ => never() };
  *r <- t2 ~ 30;
  let tm = select step { 7 => null, _ => never() };
  let mid = tm ~ a;
  let t3 = select step { 8 => null, _ => never() };
  *r0 <- t3 ~ 100;
  *r2 <- t3 ~ 300;
  *bad <- t3 ~ 9;
  let t4 = select step { 11 => null, _ => never() };
  t4 ~ (first, mid, a, *r)
}
"#;

run!(place_move_siblings_bad, PLACE_MOVE_SIBLINGS_BAD, prints("[i64:1, [i64:1, i64:2, i64:30], [i64:100, i64:2, i64:300], i64:300]"); FuseExpect::Jit);

// A write to a key the map lacks inserts it; a write through a path
// below a missing key has no entry to patch and is dropped.
const PLACE_MISSING_KEY: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut m = {"a" => {x: 1, y: 2}};
  let ins = &mut m{"b"};
  let below = &mut m{"c"}.x;
  let t1 = select step { 2 => null, _ => never() };
  *ins <- t1 ~ {x: 3, y: 4};
  *below <- t1 ~ 5;
  let t2 = select step { 5 => null, _ => never() };
  t2 ~ m
}
"#;

run!(place_missing_key, PLACE_MISSING_KEY, prints(r#"{"a" => [["x", i64:1], ["y", i64:2]], "b" => [["x", i64:3], ["y", i64:4]]}"#); FuseExpect::Jit);

// A lambda over `&State` reaches an editor held in an array through a
// place reference passed as its argument.
const PLACE_THROUGH_PARAM: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  type State = { value: string, cursor: i64 };
  let mut vals: Array<State> = [{ value: "a", cursor: 1 }, { value: "b", cursor: 1 }];
  let bump = |st: &mut State, t: Any| -> null {
    let s = t ~ *st;
    *st <- { value: "[s.value]!", cursor: s.cursor + 1 };
    null
  };
  let t1 = select step { 2 => null, _ => never() };
  let go = t1 ~ 1;
  bump(&mut vals[go], go);
  let t2 = select step { 5 => null, _ => never() };
  t2 ~ vals
}
"#;

run!(place_through_param, PLACE_THROUGH_PARAM, prints(r#"[[["cursor", i64:1], ["value", "a"]], [["cursor", i64:2], ["value", "b!"]]]"#); FuseExpect::Jit);

// A reference that became null dereferences to bottom, never to the
// old target: the late read finds nothing and the deadline wins.
const DEREF_NULL_REF_IS_BOTTOM: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 10 => s + 1, _ => never() };
  let x = 10;
  let mut r: [&i64, null] = &x;
  r <- null;
  let t1 = select step { 3 => null, _ => never() };
  let late = t1 ~ *(r$);
  let t2 = select step { 6 => null, _ => never() };
  any(late, t2 ~ -1)
}
"#;

run!(deref_null_ref_is_bottom, DEREF_NULL_REF_IS_BOTTOM, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(-1)))
}; FuseExpect::Jit);

// A fired address fires the dereference even when the new target is
// standing: switching from &x to &y delivers y.
const DEREF_FIRES_ON_ADDRESS: &str = r#"
{
  let x = 10;
  let y = 20;
  let mut choose = false;
  choose <- true;
  let r = select choose { false => &x, true => &y };
  array::group(*r, |n, _| n == 2)
}
"#;

run!(deref_fires_on_address, DEREF_FIRES_ON_ADDRESS, prints("[i64:10, i64:20]"); FuseExpect::None);

// A dereference of a moving place fires in an arm only when the place
// does while the arm runs: the arm is entered at n = 2 into a place that
// stands, and woken at n = 6 after the key moved, where it reads the new
// element (20) with no fire. Its counter never ticks.
async fn woken_deref_reads_a_move_with_no_fire(mode: Mode) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta(
        r#"{
    let mut n = 0;
    n <- select n { k if k < 8 => k + 1, _ => never() };
    let a = [10, 20];
    let mut i = 0;
    i <- select n { 4 => 1, _ => never() };
    let r = &a[i];
    let c = ((n >= 2) && (n < 4)) || (n >= 6);
    select c {
      true => { let mut cnt = 0; cnt <- (*r) ~ cnt + 1; (cnt, *r) },
      false => (-1, -1)
    }
}"#,
        mode,
    )
    .await?;
    let pair = |a, b| Value::Array([Value::I64(a), Value::I64(b)].into());
    let (asleep, before, after) = (pair(-1, -1), pair(0, 10), pair(0, 20));
    let expected =
        [&asleep, &asleep, &before, &before, &asleep, &asleep, &after, &after, &after];
    assert_eq!(values.iter().collect::<Vec<_>>(), expected);
    Ok(())
}

modes!(woken_deref_reads_a_move_with_no_fire);

// A woken arm's dereference reads its target as it stands, with no fire: the
// target moved while the arm slept, and was written or not, and the woken
// count ticks for neither. The -1 is the other arm's sample of the move.
async fn woken_deref_of_a_target_written_asleep_does_not_fire(mode: Mode) -> Result<()> {
    const PROG: &str = r#"{
    let mut n = 0;
    n <- select n { k if k < 8 => k + 1, _ => never() };
    let x = 1;
    let mut y = 2;
    y <- select n { WRITE => 20, _ => never() };
    let mut which = 0;
    which <- select n { 4 => 1, _ => never() };
    let r = select which { 0 => &x, _ => &y };
    let c = (n < 2) || (n >= 6);
    select c {
      true => count(*r),
      false => r ~ -1
    }
}"#;
    for write in ["3", "300"] {
        let (values, _) =
            super::dense_deltas::run_delta(&PROG.replace("WRITE", write), mode).await?;
        assert_eq!(
            values,
            [1, 1, -1, 1, 1, 1].map(Value::I64),
            "write at {write}: {values:?}"
        );
    }
    Ok(())
}

modes!(woken_deref_of_a_target_written_asleep_does_not_fire);

// A place's address is evaluated once: a key with an effect runs it
// once per fire (`n` fires at its binding and once more, not twice
// more), and the read sees that one evaluation.
const PLACE_KEY_EVALUATED_ONCE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 5 => s + 1, _ => never() };
  let a = [10, 20];
  let mut n = 0;
  let r = &a[{ n <- a ~ n + 1; 0 }];
  let t = select step { 3 => null, _ => never() };
  (t ~ count(n), t ~ *r)
}
"#;

run!(place_key_evaluated_once, PLACE_KEY_EVALUATED_ONCE, prints("[i64:2, i64:10]"); FuseExpect::Jit);

// An undetermined key is a bottom reference: a write through it does not
// happen, as no operation with a bottom input does; when the key returns
// the reference retargets, and nothing written meanwhile lands there.
const PLACE_BOTTOM_KEY: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = [10, 20];
  let mut k: [i64, null] = 0;
  let r = &mut a[k$];
  let t1 = select step { 2 => null, _ => never() };
  k <- t1 ~ null;
  let t2 = select step { 5 => null, _ => never() };
  *r <- t2 ~ 99;
  let t3 = select step { 8 => null, _ => never() };
  let t4 = select step { 11 => null, _ => never() };
  k <- t4 ~ 1;
  let t5 = select step { 16 => null, _ => never() };
  let seen = array::group(*r, |n, _| n == 2);
  (t3 ~ a, t5 ~ a, t5 ~ seen)
}
"#;

run!(place_bottom_key, PLACE_BOTTOM_KEY, prints("[[i64:10, i64:20], [i64:10, i64:20], [i64:10, i64:20]]"); FuseExpect::Jit);

// A write made before its reference first arrives waits for it and lands
// at its first target whether the reference had never been delivered (`x`)
// or held an initial delivered bottom (`y`).
const WRITE_BEFORE_REFERENCE_ARRIVES: &str = r#"
{
  let mut x = 1;
  let mut y = 1;
  let w = sys::time::after_idle(duration:50.ms, &mut x);
  *w <- 42;
  let mut k: [&mut i64, null] = null;
  k <- &mut y;
  let wk = k$;
  *wk <- 42;
  let landed = select x { 42 => null, _ => never() };
  (landed ~ x, landed ~ y)
}
"#;

run!(write_before_reference_arrives, WRITE_BEFORE_REFERENCE_ARRIVES, prints("[i64:42, i64:42]"); FuseExpect::Jit);

// A write before the reference arrives keeps its value: an event RHS,
// bottom again when the reference arrives, still lands then.
const EVENT_WRITE_BEFORE_REFERENCE_ARRIVES: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let mut z = 0;
  let mut rr = never<&mut i64>();
  rr <- select step { s if s == 3 => s ~ &mut z, _ => never() };
  *rr <- select step { s if s == 1 => s * 10, _ => never() };
  select z { 10 => step, _ => never() }
}
"#;

run!(event_write_before_reference_arrives, EVENT_WRITE_BEFORE_REFERENCE_ARRIVES, prints("i64:5"); FuseExpect::Jit);

// A pure call under a reference fuses as it does under `<-`: the right
// side of `*r <-`, a place's key, a `&mut` cell's initializer and the
// child of `*`.
const NATIVE_UNDER_REFERENCES: &str = r#"
{
  let f = |x| array::map(x, |e| e * 2 + 1);
  let g = |i| i * 3 - 2;
  let mut v = [0];
  let mut a = [10, 20, 30];
  let t = array::iter([[1, 2], [3, 4]]);
  let r = &mut v;
  *r <- #[native] f(t);
  let i = 1;
  let ra = &mut a[#[native] g(i)];
  let w = &mut (#[native] g(5));
  let sel = *(select #[native] g(i) > 0 { true => ra, false => ra });
  let done = select v { [7, 9] => null, _ => never() };
  done ~ (v, *ra, *w, sel)
}
"#;

run!(native_under_references, NATIVE_UNDER_REFERENCES, prints("[[i64:7, i64:9], i64:20, i64:13, i64:20]"); FuseExpect::Jit);

// A place the root no longer has is bottom, not its last value: a
// connect sampling it banks the trigger and writes the place's next
// value, never its last.
const PLACE_REMOVED_ELEMENT: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = [10, 20];
  let r = &a[1];
  let t1 = select step { 2 => null, _ => never() };
  a <- t1 ~ [5];
  let t2 = select step { 5 => null, _ => never() };
  let mut obs: [i64, null] = null;
  obs <- t2 ~ *r;
  let t3 = select step { 8 => null, _ => never() };
  a <- t3 ~ [6, 7];
  let seen = array::group(*r, |n, _| n == 2);
  let t4 = select step { 11 => null, _ => never() };
  (t4 ~ seen, t4 ~ obs)
}
"#;

run!(place_removed_element, PLACE_REMOVED_ELEMENT, prints("[[i64:20, i64:7], i64:7]"); FuseExpect::Jit);

// The referent type is the container's element type: an Error-valued
// field is referenced as such.
const PLACE_ERROR_FIELD: &str = r#"
{
  let a = {x: error(`E)};
  let r = &a.x;
  let expected: &Error<`E> = r;
  select *expected { error as e => `Caught }
}
"#;

run!(place_error_field, PLACE_ERROR_FIELD, prints("\"Caught\""); FuseExpect::Jit);

// Parentheses are transparent in a place, and a place through a
// dereferenced place reference composes the paths: the write reaches
// the root.
const PLACE_THROUGH_DEREF: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = {p: {x: 10, y: 1}};
  let r: &mut {x: i64, y: i64} = &mut a.p;
  let s = &mut (*r).x;
  let t1 = select step { 2 => null, _ => never() };
  *s <- t1 ~ 20;
  let t2 = select step { 5 => null, _ => never() };
  (t2 ~ a.p.x, t2 ~ *s)
}
"#;

run!(place_through_deref, PLACE_THROUGH_DEREF, prints("[i64:20, i64:20]"); FuseExpect::Jit);

// A place through a dereference whose reference went bottom has no
// address: it reads nothing (the step-5 read is paid when the reference
// returns) and a write through it does not happen; when the reference
// returns the place does, and a later write lands there.
const PLACE_THROUGH_BOTTOM_DEREF: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let mut a = [10, 20];
  let mut r: [&mut Array<i64>, null] = &mut a;
  let s = &mut (*r$)[0];
  let t1 = select step { 2 => null, _ => never() };
  r <- t1 ~ null;
  let t2 = select step { 5 => null, _ => never() };
  *s <- t2 ~ 99;
  let read = t2 ~ *s;
  let mut obs: [(i64, i64), null] = null;
  obs <- read ~ (step, read);
  let t3 = select step { 8 => null, _ => never() };
  r <- t3 ~ &mut a;
  let tm = select step { 10 => null, _ => never() };
  let t4 = select step { 11 => null, _ => never() };
  *s <- t4 ~ 7;
  let t5 = select step { 16 => null, _ => never() };
  (t3 ~ a, tm ~ a, t5 ~ obs, t5 ~ a)
}
"#;

run!(place_through_bottom_deref, PLACE_THROUGH_BOTTOM_DEREF, prints("[[i64:10, i64:20], [i64:10, i64:20], [i64:9, i64:10], [i64:7, i64:20]]"); FuseExpect::Jit);

// A place indexed past i64::MAX addresses nothing, never from the end:
// its read is bottom and the sample banks.
const PLACE_INDEX_U64_ABOVE_I64_MAX: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let a = [10, 20, 30];
  let r = &a[u64:18446744073709551615];
  let t1 = select step { 2 => null, _ => never() };
  let mut obs: [i64, null] = null;
  obs <- t1 ~ *r;
  let t2 = select step { 5 => null, _ => never() };
  t2 ~ obs
}
"#;

run!(place_index_u64_above_i64_max, PLACE_INDEX_U64_ABOVE_I64_MAX, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
}; FuseExpect::Jit);

// A place's index is an integer, as in an access.
const PLACE_INDEX_IS_AN_INTEGER: &str = r#"
{
  let a = [10];
  let r = &a["0"];
  *r
}
"#;

run!(place_index_is_an_integer, PLACE_INDEX_IS_AN_INTEGER, |v: Result<&Value>| {
    matches!(v, Err(e) if format!("{e:#}").contains("Int does not contain string"))
}; FuseExpect::None);

/// A composed place's cell, which an embedder reads, holds its element.
#[tokio::test(flavor = "current_thread")]
async fn place_through_deref_mirror() -> Result<()> {
    use graphix_package_core::testing::{
        compile_result, fixture_runtime, next_update, result_source,
    };
    let src = result_source("{ let a = {p: {x: 10}}; let r = &a.p; &(*r).x }");
    let (ctx, mut rx) =
        fixture_runtime([("/test.gx", src)], crate::TEST_REGISTER, Mode::Jit, |_| ())
            .await?;
    // the graph lives while its cell is read: a deleted reference forgets it
    let res = compile_result(&ctx).await?;
    let v = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
    let Some(id) = graphix_compiler::reference::cell(&v) else {
        anyhow::bail!("expected a reference, got {v}")
    };
    let mirror =
        ctx.rt.with_ctx(move |ctx| ctx.rt.store_value(ctx.rt.var_of(id))).await?;
    assert_eq!(mirror, Some(Value::I64(10)));
    Ok(())
}

// A reference to an expression publishes in the cycle its expression
// fires, bottoms included: it reads as a reference to a `let` of the
// expression does.
const BYREF_EXPR: &str = r#"{
  let n = array::iter([0, 1, 2, 3]);
  let v = select n { 2 => never(), k => k * 10 };
  let r = &(v + 1);
  *r
}"#;

const BYREF_LET: &str = r#"{
  let n = array::iter([0, 1, 2, 3]);
  let v = select n { 2 => never(), k => k * 10 };
  let w = v + 1;
  let r = &w;
  *r
}"#;

async fn byref_expr_same_cycle(mode: Mode) -> Result<()> {
    use super::dense_deltas::run_delta;
    use graphix_package_core::testing::as_i64s;
    let (expr, _) = run_delta(BYREF_EXPR, mode).await?;
    let (bind, _) = run_delta(BYREF_LET, mode).await?;
    assert_eq!(as_i64s(&expr), as_i64s(&bind));
    assert_eq!(as_i64s(&expr), vec![1, 11, 31]);
    Ok(())
}

modes!(byref_expr_same_cycle);

// A dereference whose address moved to a binding that has never
// delivered is bottom, not the previous referent's value.
const DEREF_MOVED_TO_UNDELIVERED: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let x = 1;
  let y = sys::time::after_idle(duration:10.s, 2);
  let mut sel = false;
  sel <- select step { 2 => null, _ => never() } ~ true;
  let r = select sel { false => &x, true => &y };
  let late = select step { 6 => null, _ => never() } ~ *r;
  any(late, select step { 12 => null, _ => never() } ~ -1)
}
"#;

run!(deref_moved_to_undelivered, DEREF_MOVED_TO_UNDELIVERED, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(-1)))
}; FuseExpect::Jit);

// A place reaches an abstract value's payload where its definition is
// visible, and an error's; writes rebuild them.
const PLACE_PAYLOAD: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  type C = Abstract<i64>;
  let mut c = C(5);
  let mut e: Error<i64> = error(1);
  let rc = &mut c.0;
  let re = &mut e.0;
  let before = once((*rc, *re));
  let t1 = select step { 2 => null, _ => never() };
  *rc <- t1 ~ 7;
  *re <- t1 ~ 8;
  let t2 = select step { 6 => null, _ => never() };
  t2 ~ (before, c.0, e.0, *rc, *re)
}
"#;

run!(place_payload, PLACE_PAYLOAD, prints("[[i64:5, i64:1], i64:7, i64:8, i64:7, i64:8]"); FuseExpect::Jit);

/// A place whose root goes bottom sets its cell, which an embedder
/// reads, bottom.
#[tokio::test(flavor = "current_thread")]
async fn place_root_bottom_mirror() -> Result<()> {
    use graphix_compiler::rt::GXEvent;
    let (tx, mut rx) = tokio::sync::mpsc::channel(64);
    let ctx = crate::init(tx).await?;
    let compiled = ctx
        .rt
        .compile(arcstr::literal!(
            "{ let mut step = 0; \
             step <- select step { s if s < 3 => s + 1, _ => never() }; \
             let mut b = 1; b <- select step { 2 => 0, _ => never() }; \
             let a = [10 / b]; &a[0] }"
        ))
        .await?;
    let eid = compiled.exprs[0].id;
    ctx.rt.wait_settled().await?;
    let mut cell = None;
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && id == eid
            {
                cell = graphix_compiler::reference::cell(&v);
            }
        }
    }
    let Some(id) = cell else { anyhow::bail!("no reference produced") };
    let mirror =
        ctx.rt.with_ctx(move |ctx| ctx.rt.store_value(ctx.rt.var_of(id))).await?;
    ctx.shutdown().await;
    assert_eq!(mirror, None);
    Ok(())
}

// A reference prints as an opaque token: its id is the session's (a warm
// start relocates it), never something a program can read.
const BYREF_PRINTS_OPAQUE: &str = r#"
{
  let x = 1;
  let r = &x;
  let s = {a: 2, r: r};
  "[r] [s]"
}
"#;

run!(byref_prints_opaque, BYREF_PRINTS_OPAQUE, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s == "&ref {a: 2, r: &ref}")
}; FuseExpect::None);

// `==` and `!=` compare references by what they point to: a binding, or
// a place's root and path. Each `&x` mints a cell of its own, so its
// value can't say this; a reference made by `&mut` over a value is its
// own place.
const BYREF_EQ_COMPARES_TARGETS: &str = r#"
{
  let x = 1;
  let y = 2;
  let a = [1, 2];
  let s = {f: 1, g: 2};
  let r = &x;
  let f = |p: &i64| p;
  let eq = |p, q| p == q;
  let t1 = {n: 1, r: &x};
  let t2 = {n: 1, r: &x};
  [
    &x == &x, r == &x, f(&x) == r, &x == &y, &x != &y, &a[0] == &a[0],
    &a[0] == &a[1], &s.f == &s.g, eq(&x, &x), eq(&x, &y), [&x, &y] == [&x, &y],
    t1 == t2, &mut 0 == &mut 0, &a[-1] == &a[1]
  ]
}
"#;

run!(byref_eq_compares_targets, BYREF_EQ_COMPARES_TARGETS, |v: Result<&Value>| {
    let want = [true, true, true, false, true, true, false, false, true, false, true, true, false, false];
    match v {
        Ok(Value::Array(a)) => a.iter().map(|v| *v == Value::Bool(true)).eq(want),
        _ => false,
    }
}; FuseExpect::Jit);

// A moving reference compares by where it points now: `&a[i]` names
// `a[0]` until `i` moves.
async fn byref_eq_follows_a_moving_place(mode: Mode) -> Result<()> {
    use super::dense_deltas::run_delta;
    let code = r#"{
  let mut n = 0;
  n <- select n { k if k < 4 => k + 1, _ => never() };
  let a = [1, 2];
  let mut i = 0;
  i <- select n { 2 => 1, _ => never() };
  n ~ (&a[i] == &a[0])
}"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(values, [true, true, true, false, false].map(Value::Bool));
    Ok(())
}

modes!(byref_eq_follows_a_moving_place);

// References have no order: a reference's value is its cell, numbered in
// whatever order compiling made it. The orderings, sorting, `min`/`max`
// and map keys refuse them, a generic definition's at the call.
run!(
    byref_lt_refused,
    "{ let x = 1; let y = 2; &x < &y }",
    refused("no order");
    FuseExpect::None
);
run!(
    byref_sort_refused,
    "{ let x = 1; array::len(array::sort([&x])) }",
    refused("no order");
    FuseExpect::None
);
run!(
    byref_map_key_refused,
    "{ let x = 1; map::len({&x => 1}) }",
    refused("no order");
    FuseExpect::None
);
run!(
    byref_generic_lt_refused,
    "{ let x = 1; let lt = |a, b| a < b; lt(&x, &x) }",
    refused("no order");
    FuseExpect::None
);
run!(
    byref_min_refused,
    "{ let x = 1; *min(&x, &x) }",
    refused("no order");
    FuseExpect::None
);
run!(
    byref_map_insert_refused,
    "{ let x = 1; map::len(map::insert({}, &x, 1)) }",
    refused("no order");
    FuseExpect::None
);

// `uniq` compares as `==` does: a second reference to `x` is no change.
const BYREF_UNIQ_COMPARES_TARGETS: &str = r#"
{
  let x = 1;
  let y = 2;
  let r = array::iter([&x, &x, &y]);
  let seen = array::group(uniq(r), |n, _| n == 2);
  array::map(seen, |p| *p)
}
"#;

run!(byref_uniq_compares_targets, BYREF_UNIQ_COMPARES_TARGETS, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if &**a == &[Value::I64(1), Value::I64(2)])
}; FuseExpect::None);

// A moving place held by a variable that does not fire again writes where
// its key names at the write, as a read through it reads there.
async fn held_moving_place_writes_where_its_key_names(mode: Mode) -> Result<()> {
    use super::dense_deltas::run_delta;
    let code = r#"{
  let mut a = [10, 20, 30, 40];
  let mut i = 0;
  let step = array::iter([1, 2, 3, 4]);
  i <- select step { 2 => 2, _ => never() };
  let held = once(&mut a[i]);
  *held <- select step { 4 => 99, _ => never() };
  (i, *held, a)
}"#;
    let (values, _) = run_delta(code, mode).await?;
    let last = values.last().map(|v| format!("{v}"));
    assert_eq!(
        last.as_deref(),
        Some("[i64:2, i64:99, [i64:10, i64:20, i64:99, i64:40]]")
    );
    Ok(())
}

modes!(held_moving_place_writes_where_its_key_names);

// A write through a reference to a value lands in the reference's own
// cell: `&mut e` is a fresh variable holding `e`.
const WRITE_THROUGH_A_VALUE_REFERENCE: &str = r#"
{
    let r0 = &mut "top";
    *r0 <- "hello";
    let f = |#row: &mut string = &mut never(), #path: &mut string = &mut never(), x: string| -> string {
        *row <- x;
        *path <- "[*row]/leaf";
        x
    };
    let mut p: string = never();
    f(#path: &mut p, "a");
    (*r0, p)
}
"#;

run!(write_through_a_value_reference, WRITE_THROUGH_A_VALUE_REFERENCE, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a[..] == [Value::from("hello"), Value::from("a/leaf")])
}; FuseExpect::None);

// A moving place reference held where nothing re-fires it (`once`)
// still re-fires its readers when its key moves, with the new element.
const MOVING_REFERENCE_HELD: &str = r#"{
    let a = [1, 2, 3];
    let mut i = 0;
    let r = once(&a[i]);
    i <- once(r) ~ 2;
    *r * 10 + *r
}"#;

async fn moving_reference_held(mode: Mode) -> Result<()> {
    use super::dense_deltas::run_delta;
    use graphix_package_core::testing::as_i64s;
    let (values, _) = run_delta(MOVING_REFERENCE_HELD, mode).await?;
    assert_eq!(as_i64s(&values), vec![11, 33]);
    Ok(())
}

modes!(moving_reference_held);

// A binding written only through a writable reference is a `<-` target:
// an arm's wake keeps its last write, and a call through it dispatches.
const WRITTEN_THROUGH_A_REFERENCE: &str = r#"{
    let n = array::iter([0, 1, 2, 3, 4]);
    let bump = |c: &mut i64, ev: i64| -> i64 { *c <- ev ~ *c + 1; 0 };
    let viaref = select n % 2 {
        0 => { let mut x = 10; let ignored = bump(&mut x, n); x },
        _ => -1
    };
    let mut f = |x: i64| -> i64 x + 1;
    let fr = &mut f;
    *fr <- |x: i64| -> i64 x + 100;
    (array::group(viaref, |i, _| i == 5), f(1))
}"#;

run!(written_through_a_reference, WRITTEN_THROUGH_A_REFERENCE, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => {
            a.len() == 2
                && a[0]
                    == Value::Array(
                        [10, -1, 11, -1, 12].map(Value::I64).into_iter().collect(),
                    )
                && a[1] == Value::I64(101)
        }
        _ => false,
    }
}; FuseExpect::Jit);

// A reborrow names what its reference names: a write through `&mut *r`,
// here or in a callee, lands in `s`.
run!(
    reborrow_writes_the_referent,
    r#"{
    let mut s = 1;
    let r = &mut s;
    let p = &mut *r;
    *p <- 5;
    let bump = |c: &mut i64| { *c <- c ~ (*c + 10); null };
    let k = r ~ bump(&mut *r);
    array::group(s, |i, _| i == 3)
}"#,
    prints("[i64:1, i64:5, i64:11]"); FuseExpect::None
);

// A place reference fires when its address moves, never at a write of
// its root that leaves the address where it was.
async fn place_reference_fires_on_a_move(mode: Mode) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta(
        r#"{
    let mut n = 0;
    n <- select n { k if k < 4 => k + 1, _ => never() };
    let mut a = [1, 2, 3];
    a <- n ~ [n, 2, 3];
    let mut s = {a: 1, b: 2};
    s <- n ~ {a: n, b: 2};
    let mut i = 0;
    i <- select n { 3 => 2, _ => never() };
    (count(&a[1]), count(&s.b), count(&a[i]))
}"#,
        mode,
    )
    .await?;
    let last = values.last().map(|v| format!("{v}"));
    assert_eq!(last.as_deref(), Some("[i64:1, i64:1, i64:2]"), "{values:?}");
    Ok(())
}

modes!(place_reference_fires_on_a_move);

// A typedef naming a reference is that reference as a union member too.
run!(write_through_aliased_reference_union, r#"{
  let mut step = 0;
  step <- select step { s if s < 5 => s + 1, _ => never() };
  type Cell = &mut i64;
  let mut a = 1;
  let r: [Cell, &mut i64] = &mut a;
  *r <- 10;
  let t = select step { 3 => null, _ => never() };
  t ~ a
}"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(10))); FuseExpect::Jit);

// A reference never equals an array of numbers, its root's bind id
// among them: its comparison form holds the root as a reference.
async fn reference_never_equals_an_array(mode: Mode) -> Result<()> {
    use arcstr::ArcStr;
    use graphix_compiler::{Scope, expr::ModPath};
    use graphix_package_core::testing::{fixture_runtime, next_update};
    let (ctx, mut rx) = fixture_runtime([], &crate::TEST_REGISTER, mode, |_| ()).await?;
    let _x = ctx.rt.compile(ArcStr::from("let x = 1")).await?;
    let env = ctx.rt.get_env().await?;
    let (_, bind) = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from_iter(["x"]))?
        .expect("x is bound");
    let bid = bind.id.inner();
    let eq = ctx
        .rt
        .compile(ArcStr::from(format!(
            "{{ let a: [&i64, Array<u64>] = &x; let b: [&i64, Array<u64>] = [u64:{bid}]; (a == b, b == a) }}"
        )))
        .await?;
    let v = next_update(&ctx.rt, &mut rx, eq.exprs[0].id).await?;
    assert_eq!(
        v,
        Value::Array([Value::Bool(false), Value::Bool(false)].into()),
        "{mode:?}"
    );
    drop((eq, _x));
    ctx.shutdown().await;
    Ok(())
}

modes!(reference_never_equals_an_array);

// A write through an escaped `&mut` that lands while its `let` sleeps
// reaches the reader outside in the cycle it lands, once, and stands at
// the wake: the woken arm reads 100 with no fire, so its own count stays
// 1 and the count outside 2.
run!(
    write_landing_asleep_reaches_the_reader_outside_once,
    r#"{
  let mut n = 0;
  n <- select n { k if k < 6 => k + 1, _ => never() };
  let sel = select n { 2 => false, 3 => false, 4 => false, _ => true };
  let mut holder: [&mut i64, null] = null;
  let inner = select sel {
    true => { let mut x = 0; holder <- &mut x; (x, count(x)) },
    false => (-1, -1)
  };
  let h = holder$;
  *h <- select n { 3 => n ~ 100, _ => never() };
  let c = count(*h);
  select n { 6 => (inner, c), _ => never() }
}"#,
    prints("[[i64:100, i64:1], i64:2]");
    FuseExpect::Jit
);

// A reference outlives the `&` that minted it, here a collection slot
// deleted at c = 3: reads and writes through it keep reaching `x`.
run!(
    reference_outlives_its_site,
    r#"{
  let mut c = 0;
  c <- select c { k if k < 6 => k + 1, _ => never() };
  let mut x = 7;
  let mut keep: [&mut i64, null] = null;
  let rs = array::map(select c { k if k < 3 => [0], _ => [] }, |_| &mut x);
  keep <- select rs { [r] => r, _ => never() };
  let w = keep$;
  *w <- c ~ c * 1000;
  let seen = array::group(c ~ (x, *w), |n, _| n == 6);
  seen
}"#,
    prints("[[i64:7, i64:7], [i64:1000, i64:1000], [i64:2000, i64:2000], [i64:3000, i64:3000], [i64:4000, i64:4000], [i64:5000, i64:5000]]");
    FuseExpect::Jit
);

// A reference keeps the binding it names alive past the binding's own
// deletion: the slot's `y` goes at c = 3, the writes through `w` land on.
run!(
    reference_keeps_its_binding,
    r#"{
  let mut c = 0;
  c <- select c { k if k < 6 => k + 1, _ => never() };
  let mut keep: [&mut i64, null] = null;
  let rs = array::map(select c { k if k < 3 => [0], _ => [] }, |_| {
    let mut y = 5;
    keep <- &mut y;
    y
  });
  let w = keep$;
  *w <- c ~ c * 10;
  let seen = array::group(c ~ *w, |n, _| n == 6);
  seen
}"#,
    prints("[i64:5, i64:10, i64:20, i64:30, i64:40, i64:50]");
    FuseExpect::Jit
);

// `&mut` of a local an operator or a literal initializes, in a body bound
// at run time: a call through a function value, its argument sampled on the
// function's arrival so the callee's write acts, and a collection slot.
run!(
    mut_reference_to_an_inferred_local_at_a_run_time_bind,
    r#"{
  let f = |i: i64| {
    let mut y = i + 1;
    let r = &mut y;
    *r <- i ~ 100 + i;
    y
  };
  let mut g = never();
  g <- f;
  let rs = array::map([0, 1], |i: i64| {
    let mut y = [i + 1];
    let r = &mut y;
    *r <- i ~ [100 + i];
    y
  });
  array::group((rs, g(g ~ 5)), |n, _| n == 2)
}"#,
    prints("[[[[i64:100], [i64:101]], i64:6], [[[i64:100], [i64:101]], i64:105]]");
    FuseExpect::Jit
);

// A write through a moving reference, and a comparison of one, reach the
// place the reference names this cycle, so neither runs beside the
// statement that moves it.
run!(
    a_write_through_a_moving_reference_follows_its_move,
    r#"{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let x = array::iter([0, 1, 2]);
  let mut a = [10, 20, 30];
  let mut holder: [&mut i64, null] = null;
  let r = &mut a[x];
  select holder { null => null, p => { *p <- x ~ 100 + x; null } };
  holder <- r;
  let t = select step { 8 => null, _ => never() };
  t ~ a
}"#,
    prints("[i64:10, i64:101, i64:102]");
    FuseExpect::Jit
);

run!(
    a_comparison_of_a_moving_reference_follows_its_move,
    r#"{
  let mut step = 0;
  step <- select step { s if s < 20 => s + 1, _ => never() };
  let x = array::iter([0, 1, 2]);
  let a = [10, 20, 30];
  let mut holder: [&i64, null] = null;
  let mut out: Array<bool> = [];
  let r = &a[x];
  out <- select holder { null => never(), p => x ~ array::push(out, p == &a[1]) };
  holder <- r;
  let t = select step { 8 => null, _ => never() };
  t ~ out
}"#,
    prints("[true, false]");
    FuseExpect::Jit
);

// A write through a held place reference while its key is bottom does not
// happen: the reference names nothing then, and its read is bottom.
run!(
    a_write_through_an_addressless_place_does_not_happen,
    r#"{
  let mut c = 0;
  c <- select c { k if k < 6 => k + 1, _ => never() };
  let mut a = [10, 20, 30];
  let k = select c { 2 => never(), 3 => never(), _ => 0 };
  let mut holder: [&mut i64, null] = null;
  holder <- &mut a[k];
  let w = holder$;
  *w <- select c { 2 => c ~ 99, _ => never() };
  let rd = *w;
  let mut seen: Array<(i64, i64)> = [];
  seen <- rd ~ array::push(seen, (c, rd));
  let t = select c { 6 => null, _ => never() };
  t ~ (seen, a)
}"#,
    prints("[[[i64:1, i64:10], [i64:4, i64:10], [i64:5, i64:10]], [i64:10, i64:20, i64:30]]");
    FuseExpect::Jit
);

// A held place reference whose root moves to another binding reads the
// new element in the cycle it moves, as a key's move does.
run!(
    a_held_place_reads_its_new_root_at_once,
    r#"{
  let mut c = 0;
  c <- select c { k if k < 6 => k + 1, _ => never() };
  let a = [10, 20];
  let b = [30, 40];
  let r = select c { 2 => &b, 3 => &b, _ => &a };
  let p = &(*r)[0];
  let mut holder: [&i64, null] = null;
  holder <- p;
  let w = holder$;
  let rd = *w;
  let rp = *p;
  let mut seen: Array<(i64, i64, i64)> = [];
  seen <- c ~ array::push(seen, (c, rd, rp));
  let t = select c { 6 => null, _ => never() };
  t ~ seen
}"#,
    prints(
        "[[i64:1, i64:10, i64:10], [i64:2, i64:30, i64:30], [i64:3, i64:30, i64:30], \
         [i64:4, i64:10, i64:10], [i64:5, i64:10, i64:10]]"
    );
    FuseExpect::Jit
);

// A place rooted at a dereference keeps alive the binding it names now: a
// copy of it outlives the slot that held both roots, and writes through
// it land on the root it moved to.
run!(
    a_kept_place_pins_the_root_it_moved_to,
    r#"{
  let mut c = 0;
  c <- select c { k if k < 6 => k + 1, _ => never() };
  let mut keep: [&mut i64, null] = null;
  let rs = array::map(select c { k if k < 3 => [0], _ => [] }, |_| {
    let mut y1: Array<i64> = [5, 6];
    let mut y2: Array<i64> = [7, 8];
    let r = select c { 0 => &mut y1, _ => &mut y2 };
    keep <- &mut (*r)[1];
    y2
  });
  let w = keep$;
  *w <- c ~ c * 10;
  let mut seen: Array<i64> = [];
  seen <- c ~ array::push(seen, *w);
  let t = select c { 6 => null, _ => never() };
  t ~ (seen, array::len(rs))
}"#,
    prints("[[i64:8, i64:10, i64:20, i64:30, i64:40], i64:0]");
    FuseExpect::Jit
);

run!(deref_union_reads_every_referent, r#"{
    let mut x = 1;
    let mut y = 2.5;
    let read = |b: bool| {
        let r = select b { true => &mut x, false => &mut y };
        select *r { i64 as i => "int [i]", f64 as f => "float [f]" }
    };
    [read(true), read(false)]
}"#, prints(r#"["int 1", "float 2.5"]"#); FuseExpect::Jit);

run!(deref_union_alias_members, r#"{
    type IntRef = &mut i64;
    type FloatRef = &mut f64;
    type Both = [IntRef, FloatRef];
    let read = |r: Both| -> [i64, f64] *r;
    let mut x = 3;
    let mut y = 4.5;
    (read(&mut x), read(&mut y))
}"#, prints("[i64:3, f64:4.5]"); FuseExpect::None);

run!(deref_union_fresh_cell, r#"{
    let mut x = 1;
    let read = |b: bool| {
        let r = select b { true => &mut x, false => &mut (i64:2) };
        *r
    };
    [read(true), read(false)]
}"#, prints("[i64:1, i64:2]"); FuseExpect::None);

run!(
    any_reference_equality_names_the_place,
    r#"{
    let x = 1;
    let y = 1;
    let a: Any = &x;
    let b: Any = &x;
    let c: Any = &y;
    (a == b, a != b, a == c)
}"#,
    prints("[true, false, false]"); FuseExpect::None
);

run!(
    any_reference_equality_walks_values,
    r#"{
    let x = [1, 2];
    let a: Any = {"k" => (`V(&x[0]), [&x[1]])};
    let b: Any = {"k" => (`V(&x[0]), [&x[1]])};
    let c: Any = {"k" => (`V(&x[1]), [&x[0]])};
    (a == b, a == c)
}"#,
    prints("[true, false]"); FuseExpect::Jit
);

run!(
    any_reference_equality_walks_abstract_payload,
    r#"{
    type Box = Abstract<&i64>;
    let x = 1;
    let a: Any = Box(&x);
    let b: Any = Box(&x);
    a == b
}"#,
    is(Value::Bool(true)); FuseExpect::None
);

run!(
    any_reference_equality_respects_eq,
    r#"{
    type Box = Abstract<&i64>;
    impl Eq for Box { let eq = |a, b| false };
    let x = 1;
    let a: Any = Box(&x);
    let b: Any = Box(&x);
    a == b
}"#,
    is(Value::Bool(false)); FuseExpect::None
);

run!(any_reference_equality_selects_the_instantiated_impl, r#"{
    type Box<'t> = Abstract<'t>;
    impl Eq for Box<i64> { let eq = |a, b| false };
    let x = 1;
    let r: Any = &x;
    let s: Any = &x;
    let a = Box(r);
    let b = Box(s);
    let c: Any = a;
    let d: Any = b;
    (a == b, c == d)
}"#, prints("[true, true]"); FuseExpect::None);

run!(
    any_reference_all_names_the_place,
    r#"{
    let x = 1;
    let a: Any = &x;
    let b: Any = &x;
    all(a, b) == a
}"#,
    is(Value::Bool(true)); FuseExpect::None
);

run!(any_reference_all_in_lambda, r#"{
    let same = |a: Any, b: Any| all(a, b);
    let x = 1;
    let a: Any = &x;
    let b: Any = &x;
    same(a, b) == a
}"#, is(Value::Bool(true)); FuseExpect::None);

async fn any_reference_ordering_is_refused(mode: Mode) -> Result<()> {
    use compact_str::format_compact;
    use graphix_package_core::testing::{
        Collect, compile_result, fixture_runtime, result_source, updates_until,
    };

    let mut accepted = poolshark::local::LPooled::<Vec<_>>::take();
    for operation in [
        "a < a",
        "a <= a",
        "a > a",
        "a >= a",
        "min(a)",
        "max(a)",
        "array::sort([a])",
        "array::sort(#numeric: true, [a])",
        "array::dedup([a])",
        "list::sort([<a>])",
        "{a => 1}",
        "map::insert(m, a, 1)",
        "map::get(m, a)",
        "map::get_or(m, a, 2)",
        "map::remove(m, a)",
        "m{a}",
        "map::map_kv({1 => 2}, |_, v| (a, v))",
        "map::filter_map_kv({1 => 2}, |_, v| `Keep((a, v)))",
        "{let nested: Any = (1, [a]); array::sort([nested])}",
        "{type Box = Abstract<&i64>; let b: Any = Box(&x); array::sort([b])}",
        "{type Box<'t> = Abstract<'t>; impl Eq for Box<i64> {let eq = |a, b| true}; impl Ord for Box<i64> {let cmp = |a, b| `Equal}; let b: Any = Box(a); array::sort([b])}",
        "{type Box = Abstract<Any>; impl Eq for Box {let eq = |a, b| true}; let b = Box(a); b <= b}",
        "{type Box<'t> = Abstract<'t>; impl Eq for Box<i64> {let eq = |a, b| true}; impl Ord for Box<i64> {let cmp = |a, b| `Equal}; let b = Box(a); b <= b}",
        "array::len(array::sort([a]))",
        "map::len({a => 1})",
    ] {
        let code = format_compact!(
            "{{let x = 1; let a: Any = &x; let m: Map<Any, i64> = {{}}; {operation}}}"
        );
        let (ctx, mut rx) = fixture_runtime(
            [("/test.gx", result_source(&code))],
            crate::TEST_REGISTER,
            mode,
            |_| {},
        )
        .await?;
        let result = compile_result(&ctx).await?;
        let values =
            updates_until(&ctx.rt, &mut rx, result.exprs[0].id, Collect::Settled).await?;
        if !values.is_empty() {
            accepted.push((operation, values));
        }
        ctx.shutdown().await;
    }
    assert!(accepted.is_empty(), "unordered references produced values: {accepted:?}");
    Ok(())
}

modes!(any_reference_ordering_is_refused);

run!(any_ordering_keeps_scalar_values, r#"{
    let a: Any = 3;
    let b: Any = 2;
    (a > b, array::sort([a, b]), map::len({a => 1}), array::len(array::dedup([a, a])))
}"#, prints("[true, [i64:2, i64:3], i64:1, i64:1]"); FuseExpect::None);

run!(any_ordering_respects_abstract_ord, r#"{
    type Box = Abstract<&i64>;
    impl Eq for Box { let eq = |a, b| true };
    impl Ord for Box { let cmp = |a, b| `Equal };
    let x = 1;
    let a: Any = Box(&x);
    let b: Any = Box(&x);
    let cast_ok = select cast<Map<Any, i64>>([(a, 1)]) {
        error as _ => false, _ => true
    };
    (a <= b, array::len(array::sort([a, b])), map::len({a => 1, b => 2}), cast_ok)
}"#, prints("[true, i64:2, i64:1, true]"); FuseExpect::None);

run!(
    any_reference_cast_map_is_refused,
    r#"{
    let x = 1;
    let a: Any = &x;
    cast<Map<Any, i64>>([(a, 1)])
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Error(e))
    if e.to_string().contains("references have no order")); FuseExpect::None
);

run!(any_reference_cast_abstract_map_is_refused, r#"{
    type B = Abstract<Map<Any, i64>>;
    impl Cast for B {};
    impl Eq for B { let eq = |a, b| true };
    impl Ord for B { let cmp = |a, b| `Equal };
    let x = 1;
    let a: Any = &x;
    cast<B>([(a, 1)])
}"#, |v: Result<&Value>| matches!(v, Ok(Value::Error(e))
    if e.to_string().contains("references have no order")); FuseExpect::None);

// A `&mut` of a value is a fresh cell the value bounds from below: its
// uses decide it, in a definition's body as at the top, and one nothing
// decides is the value's type.
run!(
    mut_of_value_in_definition_refused,
    "{ let f = |x: i64| { let r: &mut string = &mut [x]; str::len(*r) }; f(1) }",
    refused("type mismatch string does not contain Array<i64>");
    FuseExpect::None
);
run!(
    mut_of_value_in_generic_definition_refused,
    r#"{ let f = |x| { let r: &mut Array<i64> = &mut [x]; x }; (f(1), f("s")) }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    mut_of_value_written_in_definition_holds_both,
    r#"{ let f = |x: i64| { let r = &mut [x]; *r <- ["s"]; 0 }; f(1) }"#,
    prints("i64:0");
    FuseExpect::None
);
run!(
    mut_of_value_infinite_in_definition_refused,
    "{ let rec f = |x| f(&mut [f]); 0 }",
    refused("infinite type: a value here would hold a value of its own type (a function passed or returning itself, a collection holding itself); declare a named recursive type and annotate the binding");
    FuseExpect::None
);
run!(
    mut_of_value_read_by_a_generic_call,
    "{ let x = 1; let r = &mut [x]; array::len(*r) }",
    is(Value::I64(1));
    FuseExpect::None
);
run!(mut_of_value_in_definitions, r#"{
  let f = |x: i64| { let r = &mut [x]; array::len(*r) };
  let g = |x| { let r = &mut [x]; *r };
  let h = |x| &mut [x];
  let d = |#d: &mut Array<i64> = &mut [1], x: i64| (*d, x);
  let q = h("a");
  (f(1), g(1), g("s"), *q, d(2))
}"#, prints(r#"[i64:1, [i64:1], ["s"], ["a"], [[i64:1], i64:2]]"#); FuseExpect::None);

// A writable index or key step is the part's own type: a write through it
// is a write of the whole, refused by a declared root and widening an
// inferred one, whose readers then see the wider type.
run!(
    writable_index_place_is_held_to_a_declared_element_type,
    "{ let mut a: Array<i64> = [1, 2]; let r = &mut a[0]; *r <- \"s\"; a }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_index_place_widens_an_inferred_array,
    "{ let mut a = [1, 2]; let r = &mut a[0]; *r <- \"s\"; a[0]$ + 1 }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_key_place_widens_an_inferred_maps_key,
    r#"{
  let mut m = {1 => "1", 2 => "2"};
  let k = &mut m{"a"};
  *k <- "z";
  map::fold_kv(m, 0, |acc, k, v| acc + k * 10)
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// A writable place through a dereference writes through the reference: what
// `*r` reads is written back whole, so the place is held to the referent's
// type and the reference must be writable.
run!(
    writable_index_place_through_a_dereference_is_held_to_the_referent,
    "{ let mut a: Array<i64> = [10, 20]; let r = &mut a; let s = &mut (*r)[0]; *s <- \"kiwi\"; \
       a }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_index_place_through_an_optional_reference_is_held_to_the_referent,
    "{ let mut a: Array<i64> = [10, 20]; let r: [null, &mut Array<i64>] = &mut a; \
       let s = &mut (*r$)[0]; *s <- \"kiwi\"; a }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_reborrow_is_held_to_the_referent,
    "{ let mut a: i64 = 1; let r = &mut a; let s = &mut *r; *s <- \"k\"; a }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_key_place_through_a_dereference_is_held_to_the_referent,
    r#"{ let mut m: Map<string, i64> = {"a" => 1}; let r = &mut m; let s = &mut (*r){"a"}; *s <- "k"; m }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_place_through_a_declared_parameter_is_held_to_the_referent,
    "{ let f = |r: &mut Array<i64>| { let s = &mut (*r)[0]; *s <- \"k\" }; 0 }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_reborrow_of_a_read_only_reference_is_refused,
    "{ let a: i64 = 1; let r = &a; let s = &mut *r; *s <- 2; a }",
    refused("can't write through a read-only reference (&i64)");
    FuseExpect::None
);
run!(
    writable_field_place_through_a_read_only_reference_is_refused,
    "{ let a: {x: i64} = {x: 1}; let r = &a; let s = &mut (*r).x; *s <- 2; a }",
    refused("can't write through a read-only reference (&{ x: i64 })");
    FuseExpect::None
);
run!(
    writable_index_place_through_a_read_only_parameter_is_refused,
    "{ let f = |r: &Array<i64>| { let s = &mut (*r)[0]; *s <- 1 }; 0 }",
    refused("can't write through a read-only reference (&Array<i64>)");
    FuseExpect::None
);
run!(
    writable_index_place_through_an_optional_reference_writes_the_referent,
    "{ let mut a: Array<i64> = [10, 20]; let r: [null, &mut Array<i64>] = &mut a; \
       let s = &mut (*r$)[0]; *s <- 7; array::group(a, |i, _| i == 2) }",
    prints("[[i64:10, i64:20], [i64:7, i64:20]]")
);

// A parameter with no annotation that is read and written through is each
// call's reference: a writable one passes, and the write is held to its
// referent; a read-only one is refused at the call.
run!(
    untyped_reference_parameter_read_and_written_takes_a_writable_reference,
    "{ let mut a = 1; let f = |r| { *r <- 5; *r }; array::group(f(&mut a), |i, _| i == 2) }",
    prints("[i64:1, i64:5]");
    FuseExpect::None
);
run!(
    untyped_reference_parameter_written_through_a_place_takes_a_writable_reference,
    "{ let mut a = [1, 2]; let f = |r| { let s = &mut (*r)[0]; *s <- 5 }; f(&mut a); \
       array::group(a, |i, _| i == 2) }",
    prints("[[i64:1, i64:2], [i64:5, i64:2]]")
);
run!(
    untyped_reference_parameter_written_through_a_place_is_held_to_the_referent,
    "{ let mut a: Array<i64> = [1]; let f = |r| { let s = &mut (*r)[0]; *s <- \"k\" }; \
       f(&mut a); a }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    untyped_reference_parameter_read_and_written_refuses_a_read_only_reference,
    "{ let a: Array<i64> = [1]; let f = |r| { let s = &mut (*r)[0]; *s <- 5 }; f(&a); a }",
    refused("can't write through a read-only reference (&Array<i64>)");
    FuseExpect::None
);

// A writable `.0` place on an abstract or error value is invariant in its
// payload type, matching tuple places.
run!(
    writable_abstract_payload_is_held_to_the_declared_rep,
    "{ type Box = Abstract<i64>; let mut b: Box = Box(1); let r = &mut b.0; *r <- \"s\"; b.0 + 1 }",
    refused("i64 does not contain string");
    FuseExpect::None
);
run!(
    writable_error_payload_is_held_to_the_declared_payload,
    "{ let mut e: Error<i64> = error(1); let r = &mut e.0; *r <- \"s\"; e.0 + 1 }",
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    ref_equality_is_symmetric_across_unions_and_any,
    r#"{
    let r = &1;
    let rm = &mut 1;
    let x: [&i64, Array<&i64>] = [r];
    let y: Any = [r];
    let xm: [&mut i64, Array<&mut i64>] = [rm];
    let ym: Any = [rm];
    (r == x, x == r, r != x, x != r, r == y, y == r, rm == xm, xm == rm, rm == ym, ym == rm)
}"#,
    prints("[false, false, true, true, false, false, false, false, false, false]");
    FuseExpect::None
);

run!(
    ref_equality_watches_moving_place_ref_on_both_sides,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4]);
    let a = [10, 20];
    let mut i = 0;
    i <- select clk { 1 => 1, _ => never() };
    let p0 = &a[0];
    let pi = &a[i];
    let held: [&i64, Array<&i64>] = once(pi);
    let h_any: Any = held;
    let h_any_arr: Any = once([pi]);
    let eq_lr = p0 == held;
    let eq_rl = held == p0;
    let eq_any_lr = p0 == h_any;
    let eq_any_rl = h_any == p0;
    let eq_arr_lr = [p0] == h_any_arr;
    let eq_arr_rl = h_any_arr == [p0];
    let at0 = once(select clk {
        0 => (eq_lr, eq_rl, eq_any_lr, eq_any_rl, eq_arr_lr, eq_arr_rl),
        _ => never()
    });
    let at3 = select clk {
        3 => (eq_lr, eq_rl, eq_any_lr, eq_any_rl, eq_arr_lr, eq_arr_rl),
        _ => never()
    };
    (at0, at3)
}"#,
    prints(
        "[[true, true, true, true, true, true], [false, false, false, false, false, false]]"
    )
);

run!(
    chainless_mut_never_resets_across_fresh_and_seq_rebirth,
    r#"{
    let mut clk = 0;
    clk <- select clk { n if n < 20 => n + 1, _ => never() };
    let trig = select clk { 0 => 1, 10 => 2, _ => never() };
    let fresh_val = fresh trig {
        let r: &mut i64 = &mut never();
        *r <- select clk { 3 => 88, _ => never() };
        select clk {
            5 => *r,
            15 => any(clk ~ *r, clk ~ -1),
            _ => never()
        }
    };
    let seq_val = seq trig {
        let r: &mut i64 = &mut never();
        let w = select live(clk) {
            3 => { *r <- 88; 1 },
            13 => 1,
            _ => never()
        };
        select live(clk) {
            5 => *r,
            15 => any(live(clk) ~ *r, live(clk) ~ -1),
            _ => never()
        }
    };
    (
        once(array::group(fresh_val, |n, _| n == 2)),
        once(array::group(seq_val, |n, _| n == 2))
    )
}"#,
    prints("[[i64:88, i64:-1], [i64:88, i64:-1]]")
);

run!(
    escaped_subplace_of_deleted_chainless_mut_cell_stays_live,
    r#"{
    let mut trig = 0;
    trig <- select trig { n if n < 4 => n + 1, _ => never() };
    let mut escaped: [null, &mut i64] = null;
    let _ = fresh trig {
        let r = &mut { x: 1, y: 2 };
        let p = &mut (*r).x;
        escaped <- select trig { 0 => p, _ => never() };
        0
    };
    select escaped {
        null => never(),
        p => {
            *p <- select trig { 2 => 99, _ => never() };
            select trig { 4 => *p, _ => never() }
        }
    }
}"#,
    is(Value::I64(99))
);
