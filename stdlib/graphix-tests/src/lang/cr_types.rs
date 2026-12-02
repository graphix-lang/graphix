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

// Reading or expanding an error chain whose payload's chain-ness depends on an
// instance's instantiation is refused inside its definition.
run!(
    chain_error_over_union_with_declared_var_refused,
    r#"{
        let f = |x: ['a, ErrChain<`Foo>]| -> ['a, ErrChain<`Foo>, null] {
            let r: ['a, ErrChain<`Foo>, null] = null;
            catch(e) r <- e ~ e.0.error;
            error(x)?;
            r
        };
        f(`Foo)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_error_over_union_with_concrete_non_chain_accepted,
    r#"{
        let f = |x: ['a, `Bar]| -> ['a, `Bar] {
            let r: ['a, `Bar] = never();
            catch(e) r <- e ~ e.0.error;
            error(x)?;
            r
        };
        f(`Bar)
    }"#,
    prints(r#""Bar""#);
    FuseExpect::None
);

run!(
    chain_error_over_union_with_bounded_var_and_chain_refused,
    r#"{
        let f = 'b: Number |x: ['b, ErrChain<`Foo>]| -> ['b, ErrChain<`Foo>, null] {
            let r: ['b, ErrChain<`Foo>, null] = null;
            catch(e) r <- e ~ e.0.error;
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'b is not known here");
    FuseExpect::None
);

run!(
    chain_struct_raised_through_generic_helper_refused,
    r#"{
        let must = |r: Result<i64, 'e>| -> i64 r?;
        let relay = |x: {cause: 'c, error: 'a, ori: 'o, pos: 'p}| -> ['a, {cause: 'c, error: 'a, ori: 'o, pos: 'p}, null] {
            let r: ['a, {cause: 'c, error: 'a, ori: 'o, pos: 'p}, null] = null;
            catch(e) r <- e ~ e.0.error;
            must(error(x));
            r
        };
        relay({cause: 5, error: "e", ori: true, pos: null})
    }"#,
    refused("whether this raises an error chain is not known here");
    FuseExpect::None
);

run!(
    chain_error_read_via_select_refused,
    r#"{
        let f = |x: 'a| -> ['a, null] {
            let r: ['a, null] = null;
            catch(e) r <- select e.0 { s => s.error };
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_error_read_via_nested_select_refused,
    r#"{
        let f = |x: 'a| -> ['a, null] {
            let r: ['a, null] = null;
            catch(e) r <- select (e.0, 1) { ({ error, .. }, _) => error };
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_error_read_via_type_test_inner_pattern_refused,
    r#"{
        let f = |x: 'a| -> ['a, null] {
            let r: ['a, null] = null;
            catch(e) r <- select (e.0, 1) { (Any, i64) as ({ error, .. }, _) => error, _ => null };
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_error_read_via_type_test_error_chain_refused,
    r#"{
        let f = |x: 'a| -> [i64, null] {
            let r: [i64, null] = null;
            catch(e) r <- select e { Error<ErrChain<`Foo>> as _ => 1, _ => 2 };
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_error_read_via_abstract_wrapper_pattern_refused,
    r#"{
        type Wrap<'t> = Abstract<'t>;
        let f = |x: 'a| -> ['a, null] {
            let r: ['a, null] = null;
            catch(e) r <- select Wrap(e.0) { Wrap({ error, .. }) => error };
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_widening_to_non_flattening_union_refused,
    r#"{
        let f = |x: 'a| -> [Error<ErrChain<['a, `Bar]>>, null] {
            let r: [Error<ErrChain<['a, `Bar]>>, null] = null;
            catch(e) r <- e;
            error(x)?;
            r
        };
        f(1)
    }"#,
    refused("the error of a chain raised over 'a is not known here");
    FuseExpect::None
);

run!(
    chain_struct_with_variable_error_refused,
    r#"{
        let f = |x: {cause: null, error: 'a, ori: Ori, pos: Pos}| -> ['a, {cause: null, error: 'a, ori: Ori, pos: Pos}, null] {
            let r: ['a, {cause: null, error: 'a, ori: Ori, pos: Pos}, null] = null;
            catch(e) r <- e ~ e.0.error;
            error(x)?;
            r
        };
        1
    }"#,
    refused("whether this raises an error chain is not known here");
    FuseExpect::None
);

run!(
    generic_reraise_select_reads_first_error,
    r#"{
        let must = |r: Result<i64, 'e>| -> i64 r?;
        let inner = |x: i64| -> i64 select x { 0 => error(`Zero)?, x => x };
        let relay = |x: i64| -> [i64, Error<ErrChain<`Zero>>] {
            let r: [i64, Error<ErrChain<`Zero>>] = never();
            catch(e) r <- e;
            r <- inner(x);
            r
        };
        let out = never();
        catch(e) out <- select e.0 { { error: `Zero, .. } => "zero" };
        must(relay(0));
        out
    }"#,
    prints(r#""zero""#)
);

// Extruded and settled function return types preserve type-directed bounds
// (Concrete, NoError) and made marks, so unannotated calls or error-only
// annotations are refused at check time rather than settling the target to _.
run!(
    concrete_parse_in_array_of_lambdas_unannotated_refused,
    r#"{ let fs = [|| str::parse("42"), || str::parse("43")]; fs[0]$() }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

run!(
    concrete_parse_in_array_of_lambdas_error_annotation_refused,
    r#"{
        let fs = [|| str::parse("42"), || str::parse("43")];
        let e: Error<`ParseError(string)> = fs[0]$();
        e
    }"#,
    refused("must be NoError here");
    FuseExpect::None
);

run!(
    concrete_parse_in_array_of_lambdas_annotated_succeeds,
    r#"{
        let fs = [|| str::parse("42"), || str::parse("43")];
        let a: Result<i64, `ParseError(string)> = fs[0]$();
        let b: Result<f64, `ParseError(string)> = fs[1]$();
        (a$, b$)
    }"#,
    prints("[i64:42, f64:43.]");
    FuseExpect::Jit
);

#[tokio::test(flavor = "current_thread")]
async fn concrete_parse_in_array_of_lambdas_repl() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let h = ctx
        .rt
        .compile(ArcStr::from(r#"let fs = [|| str::parse("42"), || str::parse("43")]"#))
        .await?;
    for (input, needle) in [
        (r#"let e: Error<`ParseError(string)> = fs[0]$()"#, "must be NoError here"),
        (r#"fs[0]$()"#, "the type 'b must be known here"),
        (
            r#"let (m, set) = { let a = [str::parse]; (a, |f| { a <- f; null }) }"#,
            "the type 'b must be known here",
        ),
    ] {
        let chk = ctx.rt.check(Load::Text(ArcStr::from(input)), None).await;
        let chk_err = chk.expect_err(&format!("check accepted {input}"));
        let chk_msg = format!("{chk_err:#}");
        assert!(chk_msg.contains(needle), "check for {input}: {chk_msg}");
        let cmp = ctx.rt.compile(ArcStr::from(input)).await;
        let cmp_err = cmp.expect_err(&format!("compile accepted {input}"));
        let cmp_msg = format!("{cmp_err:#}");
        assert!(cmp_msg.contains(needle), "compile for {input}: {cmp_msg}");
    }
    let _ok = ctx
        .rt
        .compile(ArcStr::from(r#"let n: Result<i64, `ParseError(string)> = fs[0]$()"#))
        .await?;
    drop(h);
    // Aliasing a polymorphic deserializer at top level or in a block stays polymorphic.
    let d = ctx.rt.compile(ArcStr::from("let decoder = json::read")).await?;
    let _ok2 = ctx.rt.compile(ArcStr::from(r#"let v: i64 = decoder("42")?; v"#)).await?;
    drop(d);
    ctx.shutdown().await;
    Ok(())
}

run!(
    abstract_nested_in_array_ordered_refusal_grammar,
    r#"{
        type Box<'a> = Abstract<'a>;
        let x = 1;
        let v: Box<&i64> = Box(&x);
        array::sort([[v]])
    }"#,
    refused("'a must be Ordered, but Array<Box<&i64>> holds Box<&i64>: Box<&i64> has no Ord implementation, so its values compare by its representation, which can't tell them apart or order them here; implement Ord for it");
    FuseExpect::None
);

run!(
    abstract_nested_in_array_unnamed_ordered_refusal_grammar,
    r#"{
        type R = Abstract<&i64>;
        let x = 1;
        [R(&x)] < [R(&x)]
    }"#,
    refused("Array<R> must be Ordered here, but it holds R: R has no Ord implementation, so its values compare by its representation, which can't tell them apart or order them here; implement Ord for it");
    FuseExpect::None
);

run!(
    distinct_abstract_with_fn_param_reports_type_mismatch_not_not_data,
    r#"{
        type A<'a> = Abstract<'a>;
        type B<'a> = Abstract<'a>;
        let take = 'd: Data |x: A<'d>| x;
        take(B(|| 1))
    }"#,
    refused("type mismatch A<");
    FuseExpect::None
);

run!(
    mismatch_union_with_bound_cell_does_not_double_member,
    r#"{
        let v = [1];
        let f = |x: i64| v[0]$;
        let t: null = f;
        1
    }"#,
    refused("type mismatch null does not contain fn(x: i64) -> i64");
    FuseExpect::None
);

run!(
    mismatch_error_union_with_bound_cell_does_not_double_member,
    r#"{
        let v1 = 0;
        let f = |y: i64| (v1 +? y);
        let t: null = f;
        1
    }"#,
    refused("type mismatch null does not contain fn(y: i64) -> [i64, Error<`ArithError(string)>]");
    FuseExpect::None
);

run!(
    sibling_hidden_cast_impl_names_interface_declaration,
    refused("Box has no Cast implementation here: the impl in module /test/m0 is not in its interface (declare `impl Cast for Box;` there)"),
    "/test/m0.gxi" => r#"
        type Box;
        val make: fn(x: i64) -> Box;
    "#,
    "/test/m0.gx" => r#"
        type Box = Abstract<i64>;
        impl Cast for Box {};
        let make = |x: i64| Box(x)
    "#,
    "/test/m1.gxi" => r#"
        val out: Result<string, `JsonError(string)>;
    "#,
    "/test/m1.gx" => r#"
        let out = json::write_str(super::m0::make(5))
    "#,
    "/test.gx" => r#"
        mod m0;
        mod m1;
        let result = m1::out
    "#;
    FuseExpect::None
);

run!(
    rigid_var_failing_impl_bound_names_remedy,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for i64 { let show = |x| "i" };
        impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
        let h = 'a: Number |x: Array<'a>| -> string Show::show(x);
        h([1])
    }"#,
    refused("Array<'a> does not implement Show: a bound of its impl is not met: 'a does not implement Show: the body needs 'a within Show, which the signature does not declare: write 'a: Number + Show");
    FuseExpect::None
);

run!(
    val_interface_missing_two_bounds_names_both,
    refused("the body needs 'a within Number + Singleton, which the signature does not declare: write 'a: Number + Singleton"),
    "/test/m.gxi" => "val double: fn(x: 'a) -> 'a",
    "/test/m.gx" => "let double = |x| x + x",
    "/test.gx" => "mod m; let result = m::double(2)";
    FuseExpect::None
);

run!(
    val_interface_indirect_value_missing_two_bounds_names_both,
    refused("the implementation requires 'a: Number + Singleton, which the signature does not declare"),
    "/test/m.gxi" => "val double: fn(x: 'a) -> 'a",
    "/test/m.gx" => "let f = |x| x + x; let double = f",
    "/test.gx" => "mod m; let result = m::double(2)";
    FuseExpect::None
);

run!(
    val_interface_declaring_both_bounds_checks,
    prints("i64:4"),
    "/test/m.gxi" => "val double: fn<'a: Number + Singleton>(x: 'a) -> 'a",
    "/test/m.gx" => "let double = |x| x + x",
    "/test.gx" => "mod m; let result = m::double(2)";
    FuseExpect::Jit
);

run!(
    trait_method_missing_two_bounds_names_both,
    r#"{
        type Counter = Abstract<i64>;
        trait Twice { val twice: fn(self, x: 'a) -> 'a };
        impl Twice for Counter { let twice = |c, x| x + x };
        Twice::twice(Counter(1), 2)
    }"#,
    refused("the body needs 'a within Number + Singleton, which the signature does not declare: write 'a: Number + Singleton");
    FuseExpect::None
);

run!(
    trait_method_declaring_both_bounds_checks,
    r#"{
        type Counter = Abstract<i64>;
        trait Twice { val twice: fn<'a: Number + Singleton>(self, x: 'a) -> 'a };
        impl Twice for Counter { let twice = |c, x| x + x };
        Twice::twice(Counter(1), 2)
    }"#,
    prints("i64:4");
    FuseExpect::Jit
);

run!(
    one_number_open_member_decided_later_refused_top_level,
    refused("[i64, f64] must be OneNumber here"),
    "/test.gx" => r#"
        let f = 'a: [Number, null] + OneNumber |x: 'a| x;
        let e = never();
        let i: i64 = 1;
        let u = select 0 { 0 => i, _ => e };
        let r = f(u);
        e <- 1.5;
        let result = r
    "#;
    FuseExpect::None
);

run!(
    one_number_open_member_decided_later_refused_body_local,
    r#"{
        let f = 'a: [Number, null] + OneNumber |x: 'a| x;
        let e = never();
        let i: i64 = 1;
        let u = select 0 { 0 => i, _ => e };
        let r = f(u);
        e <- 1.5;
        r
    }"#,
    refused("[i64, f64] must be OneNumber here");
    FuseExpect::None
);

run!(
    concrete_required_user_call_names_result_remedy,
    r#"{
        let f = |x: i64| str::parse("[x]")$;
        f(1)
    }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes (the binding taking this call's result or the function's return type)");
    FuseExpect::None
);

run!(
    concrete_required_param_call_names_parameter,
    r#"{
        let f = 'a: Concrete |#h: [fn(v: 'a) -> i64, null] = null| -> i64 0;
        f(#h: |v| 3)
    }"#,
    refused("the type 'a must be known here, a type-directed operation reads it: annotate it (parameter #h)");
    FuseExpect::None
);

run!(
    read_target_union_with_ref_member_refused,
    r#"{
        let y: Result<[null, {v: i64, next: &i64}], json::ReadError> = json::read("{}");
        y
    }"#,
    refused("&i64");
    FuseExpect::None
);

run!(
    read_target_recursive_union_with_ref_member_refused,
    r#"{
        type L = [`Nil, `Cons(i64, &L)];
        let y: Result<L, json::ReadError> = json::read("\"Nil\"");
        y
    }"#,
    refused("&L");
    FuseExpect::None
);

run!(
    read_target_union_two_data_and_ref_member_refused,
    r#"{
        let y: Result<[null, {v: i64}, {v: i64, next: &i64}], json::ReadError> = json::read("{}");
        y
    }"#,
    refused("&i64");
    FuseExpect::None
);

run!(
    lookup_captured_map_in_generic_fn_refuses_bad_key,
    r#"{
        let m = {"a" => 1};
        let f = |k| m{k}$ + 1;
        f(2)
    }"#,
    refused("cannot compare string with i64");
    FuseExpect::None
);

run!(
    lookup_captured_map_in_nested_generic_fn_refuses_bad_key,
    r#"{
        let g = |m| { let f = |k| m{k}$ + 1; f };
        g({"a" => 1})(2)
    }"#,
    refused("cannot compare string with i64");
    FuseExpect::None
);

run!(
    lookup_captured_map_in_generic_fn_accepts_good_key,
    r#"{
        let m = {"a" => 1};
        let f = |k| m{k}$ + 1;
        f("a")
    }"#,
    prints("i64:2");
    FuseExpect::Jit
);

run!(
    parse_compared_with_declared_var_refused_at_definition,
    r#"{
        let f = 'a: Concrete + NoError + Discernible |x: 'a, y: string| x == str::parse(y)$;
        0
    }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    parse_compared_with_declared_var_refused_when_called,
    r#"{
        let f = 'a: Concrete + NoError + Discernible |x: 'a, y: string| x == str::parse(y)$;
        f(1, "1")
    }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    parse_annotated_compared_with_declared_var_accepted,
    r#"{
        let f = 'a: Concrete + NoError + Discernible |x: 'a, y: string| {
            let n: 'a = str::parse(y)$;
            x == n
        };
        f(1, "1")
    }"#,
    prints("true");
    FuseExpect::Jit
);

run!(
    parse_added_in_bare_declared_fn_refused_as_unknown,
    r#"'a: Number + Singleton + Concrete + NoError |x: 'a, y: string| x + str::parse(y)$"#,
    refused("must be known here");
    FuseExpect::None
);

run!(
    parse_added_in_bare_declared_nonconcrete_fn_refused_as_unknown,
    r#"'a: Number + Singleton + NoError |x: 'a, y: string| x + str::parse(y)$"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    parse_added_in_bare_untyped_fn_refused_as_unknown,
    r#"|x, y: string| x + str::parse(y)$"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    parse_annotated_added_in_declared_fn_accepted,
    r#"{
        let f = 'a: Number + Singleton + Concrete + NoError |x: 'a, y: string| {
            let n: 'a = str::parse(y)$;
            x + n
        };
        f(1, "41")
    }"#,
    prints("i64:42");
    FuseExpect::Jit
);

run!(
    declared_var_in_array_literal_uniq_refused,
    r#"{
        let f = 'a: Any |x: 'a| uniq([x]);
        0
    }"#,
    refused("the body needs 'a within Discernible, which the signature does not declare: add Discernible to the bound of 'a");
    FuseExpect::None
);

run!(
    declared_var_in_array_literal_eq_refused,
    r#"{
        let f = 'a: Any |x: 'a, y: 'a| [x] == [y];
        0
    }"#,
    refused("the body needs 'a within Discernible, which the signature does not declare: add Discernible to the bound of 'a");
    FuseExpect::None
);

run!(
    declared_var_in_nested_array_sort_refused,
    r#"{
        let f = 'a: Any |x: 'a| array::sort([[x]]);
        0
    }"#,
    refused("the body needs 'a within Ordered, which the signature does not declare: add Ordered to the bound of 'a");
    FuseExpect::None
);

run!(
    declared_var_in_variant_json_write_refused_data,
    r#"{
        let f = 'a: Any |x: 'a| json::write_str(`A(x));
        0
    }"#,
    refused("the body needs 'a within Data, which the signature does not declare: add Data to the bound of 'a");
    FuseExpect::None
);

run!(
    declared_var_in_array_dedup_refused,
    r#"{
        let f = 'a: Any |x: 'a| array::dedup([(x, 1)]);
        0
    }"#,
    refused("the body needs 'a within Ordered, which the signature does not declare: add Ordered to the bound of 'a");
    FuseExpect::None
);

run!(
    declared_var_with_bounds_under_constructors_accepted,
    r#"{
        let f = 'a: Discernible |x: 'a| uniq([x]);
        let g = 'a: Data + JsonData |x: 'a| json::write_str(`A(x))$;
        (f(1), g(1))
    }"#,
    prints(r#"[[i64:1], "[\"A\",1]"]"#);
    FuseExpect::None
);

#[tokio::test(flavor = "current_thread")]
async fn repl_written_instance_settled_at_bound_names_binding() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let h1 = ctx.rt.compile(ArcStr::from("let g = 'q: Number |x: 'q| -> 'q x")).await?;
    let h2 = ctx
        .rt
        .compile(ArcStr::from(
            "let (k, w) = { let a = [g, g]; (a, |f| { a <- f; null }) }",
        ))
        .await?;
    let bad_narrow = "let z: fn(x: i64) -> i64 = k[0]$";
    for msg in [
        format!(
            "{:#}",
            ctx.rt.check(Load::Text(ArcStr::from(bad_narrow)), None).await.unwrap_err()
        ),
        format!("{:#}", ctx.rt.compile(ArcStr::from(bad_narrow)).await.unwrap_err()),
    ] {
        assert!(
            msg.contains("it holds the type of `a` (line 1, column 20")
                && msg.contains(
                    "settled when its input ended; declare a's type where it is bound"
                ),
            "expected settled-at-bound note naming `a`, got: {msg}"
        );
    }
    let bad_outside = "let z: fn(x: string) -> string = k[0]$";
    for msg in [
        format!(
            "{:#}",
            ctx.rt.check(Load::Text(ArcStr::from(bad_outside)), None).await.unwrap_err()
        ),
        format!("{:#}", ctx.rt.compile(ArcStr::from(bad_outside)).await.unwrap_err()),
    ] {
        assert!(
            !msg.contains("settled when its input ended"),
            "string violates Number even if `a` were open, should not blame `a`: {msg}"
        );
    }
    drop((h1, h2));
    ctx.shutdown().await;
    Ok(())
}

run!(
    folded_variant_union_receiver_dispatches_by_member,
    r#"{
        trait Score { val score: fn(self) -> i64 };
        impl Score for `L(i64) { let score = |`L(n)| n + 10 };
        impl Score for `L(string) { let score = |`L(s)| str::len(s) };
        let f = |x: [`L(i64), `L(string)]| -> i64 Score::score(x);
        (f(`L(5)), f(`L("abc")))
    }"#,
    prints("[i64:15, i64:3]");
    FuseExpect::Jit
);

run!(
    folded_variant_union_receiver_missing_member_refused,
    r#"{
        trait Score { val score: fn(self) -> i64 };
        impl Score for `L(i64) { let score = |`L(n)| n + 10 };
        let f = |x: [`L(i64), `L(string)]| -> i64 Score::score(x);
        f(`L(5))
    }"#,
    refused("Score does not contain `L([i64, string])");
    FuseExpect::None
);

run!(
    folded_variant_union_receiver_self_beyond_receiver_refused,
    r#"{
        trait Same { val same: fn(self, other: self) -> bool };
        impl Same for `L(i64) { let same = |`L(a), `L(b)| a == b };
        impl Same for `L(string) { let same = |`L(a), `L(b)| a == b };
        let f = |x: [`L(i64), `L(string)], y: [`L(i64), `L(string)]| -> bool Same::same(x, y);
        f(`L(1), `L("a"))
    }"#,
    refused("Same does not contain `L([i64, string])");
    FuseExpect::None
);
