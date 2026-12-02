use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::expr::Load;
use graphix_package_core::{
    run,
    testing::{FuseExpect, TestCtx, config, is, prints, refused},
};
use netidx::publisher::Value;

// An or-pattern of array and list slices over Collection unions both
// alternatives regardless of their order.
const OR_SLICE_COLLECTION_ARRAY_FIRST: &str = r#"
{
    let rest = 'c: Collection |c: 'c| select c { [h, t..] | [<h, t..>] => t, _ => never() };
    let t = rest([<10, 20, 30>]);
    array::len(t)
}
"#;

run!(
    or_slice_collection_array_first_refused,
    OR_SLICE_COLLECTION_ARRAY_FIRST,
    refused("does not contain");
    FuseExpect::None
);

const OR_SLICE_COLLECTION_LIST_FIRST: &str = r#"
{
    let rest = 'c: Collection |c: 'c| select c { [<h, t..>] | [h, t..] => t, _ => never() };
    let t = rest([10, 20, 30]);
    list::len(t)
}
"#;

run!(
    or_slice_collection_list_first_refused,
    OR_SLICE_COLLECTION_LIST_FIRST,
    refused("does not contain");
    FuseExpect::None
);

// A partial struct pattern inside a slice or list pattern completes against
// an applied constructor's element type.
const PARTIAL_STRUCT_IN_CTOR_SLICE: &str = r#"
{
    let fa = 'c: Collection |c: 'c<{a: i64, b: i64}>| select c { [{a, ..}, ..] => a, _ => 0 };
    let fl = 'c: Collection |c: 'c<{a: i64, b: i64}>| select c { [<{a, ..}, ..>] => a, _ => 0 };
    let ft = 'c: Collection |p: ('c<{a: i64, b: i64}>, i64)| select p {
        ([{a, ..}, ..], n) => a + n,
        ([<{a, ..}, ..>], n) => a * n,
        _ => 0
    };
    (
        fa([{a: 1, b: 2}]),
        fa([<{a: 3, b: 4}>]),
        fl([{a: 1, b: 2}]),
        fl([<{a: 3, b: 4}>]),
        ft(([{a: 5, b: 6}], 10)),
        ft(([<{a: 5, b: 6}>], 10))
    )
}
"#;

run!(
    partial_struct_in_ctor_slice,
    PARTIAL_STRUCT_IN_CTOR_SLICE,
    is(Value::Array(
        [
            Value::I64(1),
            Value::I64(0),
            Value::I64(0),
            Value::I64(3),
            Value::I64(15),
            Value::I64(50),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

// A partial struct pattern inside an abstract payload completes against the
// declared representation, never against the scrutinee.
const PARTIAL_STRUCT_UNDER_ABSTRACT: &str = r#"
{
    type W = Abstract<{a: i64, b: i64}>;
    let w = W({a: 1, b: 2});
    let W({a: a1, ..}) = w;
    let (W({a: a2, ..}), _) = (w, 1);
    let f_any = |x: Any| select x { W({a, ..}) => a, _ => 0 };
    let f_unann = |x| select x { W({a, ..}) => a };
    let f_union_any = |x: [((W, i64), i64), (Any, i64)]| select x {
        [((W, i64), i64), (Any, i64)] as ((W({a, ..}), _), n) => a + n,
        _ => 0
    };
    (a1, a2, f_any(w), f_unann(w), f_union_any(((w, 0), 10)))
}
"#;

run!(
    partial_struct_under_abstract,
    PARTIAL_STRUCT_UNDER_ABSTRACT,
    is(Value::Array(
        [
            Value::I64(1),
            Value::I64(1),
            Value::I64(1),
            Value::I64(1),
            Value::I64(11),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

// A seqq capture reads quiet changes across sleep and wake.
const SEQQ_CAPTURE_AFTER_WAKE: &str = r#"
{
    let step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let is_on = select step { 4 | 5 | 6 => false, _ => true };
    let go = select step { 2 | 9 => step, _ => never() };
    let x = 0;
    x <- select step { 1 => 10, 5 => 50, _ => never() };
    let qv: Array<i64> = [];
    let pv: Array<i64> = [];
    select is_on {
        true => {
            let q = seqq go { [go, x] };
            let p = seq go { [go, x] };
            qv <- q;
            pv <- p;
            0
        },
        false => 1
    };
    select step { 14 => (qv, pv), _ => never() }
}
"#;

run!(
    seqq_capture_after_wake,
    SEQQ_CAPTURE_AFTER_WAKE,
    is(Value::Array(
        [
            Value::Array([Value::I64(9), Value::I64(50)].into_iter().collect()),
            Value::Array([Value::I64(9), Value::I64(50)].into_iter().collect()),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

// A component holding a seqq inside a select arm reads derived captures updated
// while the arm slept rather than holding the pre-sleep value.
const SEQQ_CAPTURE_COMPONENT_AFTER_WAKE: &str = r#"
{
    let step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let is_on = select step { 4 | 5 | 6 => false, _ => true };
    let go = select step { 2 | 9 => step, _ => never() };
    let x = 0;
    x <- select step { 1 => 10, 5 => 50, _ => never() };
    let qv: Array<i64> = [];
    let pv: Array<i64> = [];
    let editor = |save: i64, known: i64| {
        let q = seqq save { [save, known] };
        let p = seq save { [save, known] };
        qv <- q;
        pv <- p;
        0
    };
    select is_on {
        true => editor(go, x + 1),
        false => 1
    };
    select step { 14 => (qv, pv), _ => never() }
}
"#;

run!(
    seqq_capture_component_after_wake,
    SEQQ_CAPTURE_COMPONENT_AFTER_WAKE,
    is(Value::Array(
        [
            Value::Array([Value::I64(9), Value::I64(51)].into_iter().collect()),
            Value::Array([Value::I64(9), Value::I64(51)].into_iter().collect()),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

// Place indices, map keys, and non-place operands inside `&` read snapshots
// and captures while the place root reaches the variable.
const SEQ_REF_INDEX_SEQQ: &str = r#"
{
    let step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let rows = [0, 0, 0];
    let sel = 0;
    sel <- select step { 3 => 1, 5 => 2, _ => never() };
    let go = select step { 2 | 4 => step, _ => never() };
    let ready = false;
    ready <- select step { 10 => true, _ => never() };
    let _ = seqq go {
        until live(ready);
        let r = &mut rows[sel];
        *r <- go;
        go
    };
    select step { 30 => rows, _ => never() }
}
"#;

run!(
    seq_ref_index_seqq,
    SEQ_REF_INDEX_SEQQ,
    is(Value::Array(
        [Value::I64(2), Value::I64(4), Value::I64(0)].into_iter().collect()
    ));
    FuseExpect::Jit
);

const SEQ_REF_INDEX_TRIGGER: &str = r#"
{
    let step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let vals = [10, 20, 30, 40];
    let i = select step { 2 => 0, 8 => 2, _ => never() };
    let a = seq i { let r = &vals[i]; *r };
    let aq = seqq i { let r = &vals[i]; *r };
    let b = seq i { vals[i]$ };
    let log_a: Array<i64> = [];
    let log_aq: Array<i64> = [];
    let log_b: Array<i64> = [];
    log_a <- a ~ array::push(log_a, a);
    log_aq <- aq ~ array::push(log_aq, aq);
    log_b <- b ~ array::push(log_b, b);
    select step { 20 => (log_a, log_aq, log_b), _ => never() }
}
"#;

run!(
    seq_ref_index_trigger,
    SEQ_REF_INDEX_TRIGGER,
    is(Value::Array(
        [
            Value::Array([Value::I64(10), Value::I64(30)].into_iter().collect()),
            Value::Array([Value::I64(10), Value::I64(30)].into_iter().collect()),
            Value::Array([Value::I64(10), Value::I64(30)].into_iter().collect()),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

const SEQ_REF_MAP_KEY_AND_NON_PLACE: &str = r#"
{
    let step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let m = {"a" => 0, "b" => 0, "c" => 0};
    let k = "a";
    k <- select step { 3 => "b", 5 => "c", _ => never() };
    let x = 10;
    x <- select step { 3 => 20, 5 => 99, _ => never() };
    let go = select step { 2 | 4 => step, _ => never() };
    let ready = false;
    ready <- select step { 10 => true, _ => never() };
    let _ = seqq go {
        until live(ready);
        let rv = &(x + go);
        let r = &mut m{k};
        *r <- *rv;
        go
    };
    select step { 30 => (m{"a"}$, m{"b"}$, m{"c"}$), _ => never() }
}
"#;

run!(
    seq_ref_map_key_and_non_place,
    SEQ_REF_MAP_KEY_AND_NON_PLACE,
    is(Value::Array(
        [Value::I64(12), Value::I64(24), Value::I64(0)].into_iter().collect()
    ));
    FuseExpect::Jit
);

// Two applications of one typedef at apart parameters still match when their
// expansions share a parameter-free member.
const COULD_MATCH_SAME_DEF_APART_PARAMS_REFUSED: &str = r#"
{
    type T<'a> = [`K('a), null];
    type W<'a> = `W(T<'a>);
    let f = |x: [W<string>, `W(i64)]| select x {
        [W<i64>, `W(i64)] as v => select v { `W(n) => n + 1 },
        W<string> as _ => 0
    };
    f(`W(null))
}
"#;

run!(
    could_match_same_def_apart_params_refused,
    COULD_MATCH_SAME_DEF_APART_PARAMS_REFUSED,
    refused("type mismatch i64 does not contain [i64, null]");
    FuseExpect::None
);

const COULD_MATCH_SAME_DEF_APART_PARAMS_TAKES_SHARED: &str = r#"
{
    type T<'a> = [`K('a), null];
    type W<'a> = `W(T<'a>);
    let f = |x: W<string>| select x { W<i64> as _ => 1, _ => 2 };
    (f(`W(null)), f(`W(`K("hi"))))
}
"#;

run!(
    could_match_same_def_apart_params_takes_shared,
    COULD_MATCH_SAME_DEF_APART_PARAMS_TAKES_SHARED,
    is(Value::Array([Value::I64(1), Value::I64(2)].into_iter().collect()));
    FuseExpect::Jit
);

// Applying a typedef whose parameter bound creates a constructor cycle on a
// variable is refused as an infinite type.
const TYPEDEF_SELF_CONJUNCT_CYCLE_DEF: &str = r#"
{
    type T<'p: Array<'q>, 'q> = {a: 'p, b: 'q};
    let f = |z: 'x| -> T<'x, 'x> {a: z, b: z};
    1
}
"#;

run!(
    typedef_self_conjunct_cycle_def_refused,
    TYPEDEF_SELF_CONJUNCT_CYCLE_DEF,
    refused("cannot infer a finite type here");
    FuseExpect::None
);

const TYPEDEF_MUTUAL_CONJUNCT_CYCLE_DEF: &str = r#"
{
    type T<'p: Array<'q>, 'q> = {a: 'p, b: 'q};
    let f = |x: 'x, y: 'y| -> (T<'x, 'y>, T<'y, 'x>) ({a: x, b: y}, {a: y, b: x});
    1
}
"#;

run!(
    typedef_mutual_conjunct_cycle_def_refused,
    TYPEDEF_MUTUAL_CONJUNCT_CYCLE_DEF,
    refused("cannot infer a finite type here");
    FuseExpect::None
);

// Unmarked data starting with a string matching a union variant's tag falls
// through to a later matching member when the variant's payload does not fit.
run!(
    tagged_data_falls_back_to_matching_union_member,
    r#"{
        let typed: Array<string> = ["A", "x"];
        let untyped: Any = typed;
        let a = cast<[`A(i64), Array<string>]>(untyped);
        let b = cast<[`A(i64), (string, string)]>(untyped);
        let p: Result<[`A(i64), Array<string>], `ParseError(string)> =
            str::parse("\[\"A\", \"x\"\]");
        "[a] | [b] | [p]"
    }"#,
    prints(r#""[\"A\", \"x\"] | (\"A\", \"x\") | [\"A\", \"x\"]""#);
    FuseExpect::Jit
);

// Serializing a user-defined value nested past the data depth limit is refused
// at write time rather than producing bytes no reader can cast back.
run!(
    deep_user_list_refused_by_pack_write,
    r#"{
        type L = [`Nil, `Cons(i64, L)];
        let init: L = `Nil;
        let t: L = array::fold(array::init(1100, |i| i), init, |acc: L, i: i64| -> L `Cons(i, acc));
        select pack::write_bytes(t) {
            error as e => str::contains(#part: "more than 1024 levels deep", "[e]"),
            _ => false
        }
    }"#,
    prints("true");
    FuseExpect::Jit
);

// Abstract values format their payload in composite context both typed and
// through Any.
run!(
    abstract_payload_under_any_prints_in_composite_context,
    r#"{
        type Box<'a> = Abstract<'a>;
        let s: Box<string> = Box("hello");
        let n: Box<u32> = Box(u32:7);
        let sa: Any = s;
        let na: Any = n;
        "[s] == [sa] | [n] == [na]"
    }"#,
    prints(r#""Box(\"hello\") == Box(\"hello\") | Box(u32:7) == Box(u32:7)""#);
    FuseExpect::Jit
);

// Casting data into a map whose key type has a non-total user Ord builds the
// map without panicking the sort.
run!(
    cast_map_with_non_total_user_ord_does_not_panic,
    r#"{
        type W = Abstract<i64>;
        impl Cast for W {};
        impl Eq for W { let eq = |a, b| a.0 == b.0 };
        impl Ord for W {
            let cmp = |a, b| select ((a.0 * 2654435761 + b.0 * 40503 + a.0 * b.0 * 977) / 13) % 3 {
                0 => `Less,
                1 => `Greater,
                -1 => `Greater,
                _ => `Equal
            }
        };
        let pairs = array::init(55, |i| (i * 31 + 7, i));
        let m: Map<i64, i64> = array::fold(pairs, {}, |acc, p| map::insert(acc, p.0, p.1));
        select cast<Map<W, i64>>(m) {
            error as _ => true,
            v => map::len(v) > 0
        }
    }"#,
    prints("true");
    FuseExpect::Jit
);

// Repeated applications of a typedef with different arguments in a trait method
// return type still detect `self` taken in contravariantly.
run!(
    trait_self_taken_in_second_typedef_application_refused,
    r#"{
        type F<'a> = { cb: fn(d: 'a) -> string };
        trait T { val mk: fn(self) -> (F<i64>, F<self>) };
        impl T for i64 { let mk = |s| ({ cb: |d: i64| "[d]" }, { cb: |d: i64| "[s + d]" }) };
        impl T for string { let mk = |s| ({ cb: |d: i64| "[d]" }, { cb: |d: string| "[s][d]" }) };
        let v: [i64, string] = 1;
        T::mk(v)
    }"#,
    refused("type mismatch T does not contain [i64, string]");
    FuseExpect::None
);

// Specialized Cast impls on a parametric abstract type admit only matching
// instantiations and refuse non-matching instantiations at check time.
run!(
    specialized_cast_impl_refuses_other_instantiation_in_cast,
    r#"{
        type Box<'a> = Abstract<'a>;
        impl Cast for Box<i64> {};
        cast<Box<string>>("hi")
    }"#,
    refused("can't cast to Box<string>: it holds an abstract type with no Cast implementation");
    FuseExpect::None
);

run!(
    specialized_cast_impl_refuses_other_instantiation_in_json,
    r#"{
        type Box<'a> = Abstract<'a>;
        impl Cast for Box<i64> {};
        json::write_str(Box("hi"))
    }"#,
    refused("Box<string> has no Cast implementation, so no read, cast or writer reaches it");
    FuseExpect::None
);

run!(
    specialized_cast_impl_allows_matching_instantiation_in_json,
    r#"{
        type Box<'a> = Abstract<'a>;
        impl Cast for Box<i64> {};
        json::write_str(Box(42))
    }"#,
    prints(r#""{\"Box\":42}""#);
    FuseExpect::None
);

#[tokio::test(flavor = "current_thread")]
async fn dropped_distinct_block_inputs_sweep_block_names_and_abstract_reps() -> Result<()>
{
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let base = ctx.rt.get_env().await?;
    let base_blocks = base.lexical.block_names.len();
    let base_reps = base.abstract_reps.len();
    for i in 0..80 {
        let src = ArcStr::from(format!("{{ type C = Abstract<i64>; C({i}).0 }}"));
        let compiled = ctx.rt.compile(src).await?;
        drop(compiled);
    }
    // One more compile triggers sweep_names for the final dropped input.
    let done = ctx.rt.compile(ArcStr::from("0")).await?;
    drop(done);
    let after = ctx.rt.get_env().await?;
    assert_eq!(after.lexical.block_names.len(), base_blocks);
    assert_eq!(after.abstract_reps.len(), base_reps);
    // An escaped block-local abstract type survives dropping its declaring
    // input while a later binding holds a value of it, and survives a check rollback.
    let a = ctx.rt.compile(ArcStr::from("{ type Esc = Abstract<i64>; Esc(42) }")).await?;
    let a2 = ctx
        .rt
        .compile(ArcStr::from("let a = { type Esc2 = Abstract<i64>; Esc2(42) }"))
        .await?;
    let b = ctx.rt.compile(ArcStr::from("let b = a")).await?;
    drop(a);
    drop(a2);
    let _ = ctx.rt.check(Load::Text(ArcStr::from("0")), None).await?;
    let s = ctx.rt.compile(ArcStr::from(r#""[b]""#)).await?;
    let mid_env = ctx.rt.get_env().await?;
    assert_eq!(mid_env.abstract_reps.len(), base_reps + 1);
    drop(s);
    drop(b);
    let done2 = ctx.rt.compile(ArcStr::from("0")).await?;
    drop(done2);
    let final_env = ctx.rt.get_env().await?;
    assert_eq!(final_env.lexical.block_names.len(), base_blocks);
    assert_eq!(final_env.abstract_reps.len(), base_reps);
    ctx.shutdown().await;
    Ok(())
}
