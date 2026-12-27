use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::expr::Load;
use graphix_package_core::{
    run,
    testing::{FuseExpect, TestCtx, config, is, next_update_raw, prints, refused},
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
    let fa = 'c: CoreCollection |c: 'c<{a: i64, b: i64}>| select c { [{a, ..}, ..] => a, _ => 0 };
    let fl = 'c: CoreCollection |c: 'c<{a: i64, b: i64}>| select c { [<{a, ..}, ..>] => a, _ => 0 };
    let ft = 'c: CoreCollection |p: ('c<{a: i64, b: i64}>, i64)| select p {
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
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let is_on = select step { 4 | 5 | 6 => false, _ => true };
    let go = select step { 2 | 9 => step, _ => never() };
    let mut x = 0;
    x <- select step { 1 => 10, 5 => 50, _ => never() };
    let mut qv: Array<i64> = [];
    let mut pv: Array<i64> = [];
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
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let is_on = select step { 4 | 5 | 6 => false, _ => true };
    let go = select step { 2 | 9 => step, _ => never() };
    let mut x = 0;
    x <- select step { 1 => 10, 5 => 50, _ => never() };
    let mut qv: Array<i64> = [];
    let mut pv: Array<i64> = [];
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
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut rows = [0, 0, 0];
    let mut sel = 0;
    sel <- select step { 3 => 1, 5 => 2, _ => never() };
    let go = select step { 2 | 4 => step, _ => never() };
    let mut ready = false;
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
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let vals = [10, 20, 30, 40];
    let i = select step { 2 => 0, 8 => 2, _ => never() };
    let a = seq i { let r = &vals[i]; *r };
    let aq = seqq i { let r = &vals[i]; *r };
    let b = seq i { vals[i]$ };
    let mut log_a: Array<i64> = [];
    let mut log_aq: Array<i64> = [];
    let mut log_b: Array<i64> = [];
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
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut m = {"a" => 0, "b" => 0, "c" => 0};
    let mut k = "a";
    k <- select step { 3 => "b", 5 => "c", _ => never() };
    let mut x = 10;
    x <- select step { 3 => 20, 5 => 99, _ => never() };
    let go = select step { 2 | 4 => step, _ => never() };
    let mut ready = false;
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

// A deep user-defined recursive variant round-trips through pack without an
// arbitrary depth cap.
run!(
    deep_user_list_roundtrips_through_pack_write,
    r#"{
        type L = [`Nil, `Cons(i64, L)];
        let init: L = `Nil;
        let t: L = array::fold(array::init(1100, |i| i), init, |acc: L, i: i64| -> L `Cons(i, acc));
        let back: Result<L, pack::ReadError> = pack::read(pack::write_bytes(t)$);
        select back {
            error as _ => false,
            got => got == t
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

// Raising an opaque type variable or structural lookalike wraps it into a
// new ErrChain without flattening; visibly typed ErrChain<'e> extends.
run!(
    chain_error_over_union_with_concrete_non_chain_accepted,
    r#"{
        let f = |x: ['a, `Bar]| -> ['a, `Bar] {
            let mut r: ['a, `Bar] = never();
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
    chain_struct_raised_through_generic_helper_wraps,
    r#"{
        let must = |r: Result<i64, 'e>| -> i64 r?;
        let relay = |x: {cause: 'c, error: 'a, ori: 'o, pos: 'p}| -> ['c, null] {
            let mut r: ['c, null] = never();
            catch(e) r <- e ~ e.0.error.cause;
            must(error(x));
            r
        };
        relay({cause: 5, error: "e", ori: true, pos: null})
    }"#,
    is(Value::I64(5))
);

run!(
    generic_reraise_select_reads_first_error,
    r#"{
        let must = |r: Result<i64, ErrChain<'e>>| -> i64 r?;
        let inner = |x: i64| -> i64 select x { 0 => error(`Zero)?, x => x };
        let relay = |x: i64| -> [i64, Error<ErrChain<`Zero>>] {
            let mut r: [i64, Error<ErrChain<`Zero>>] = never();
            catch(e) r <- e;
            r <- inner(x);
            r
        };
        let mut out = never();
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
        let b: Result<i64, `ParseError(string)> = fs[1]$();
        (a$, b$)
    }"#,
    prints("[i64:42, i64:43]");
    FuseExpect::Jit
);

#[tokio::test(flavor = "current_thread")]
async fn concrete_parse_in_array_of_lambdas_repl() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let h = ctx.rt.compile(ArcStr::from(r#"let f = || str::parse("42")"#)).await?;
    for (input, needle) in [
        (
            r#"let fs = [|| str::parse("42"), || str::parse("43")]"#,
            "the type 'b must be known here",
        ),
        (r#"let e: Error<`ParseError(string)> = f()"#, "must be NoError here"),
        (r#"f()"#, "the type 'b must be known here"),
        (
            r#"let (m, set) = { let mut a = [str::parse]; (a, |f| { a <- f; null }) }"#,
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
        .compile(ArcStr::from(r#"let n: Result<i64, `ParseError(string)> = f()"#))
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
        let mut e = never();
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
        let mut e = never();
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
            "let (k, w) = { let mut a = [g, g]; (a, |f| { a <- f; null }) }",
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
            msg.contains("it holds the type of `a` (line 1, column 24")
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

run!(
    core_ord_cmp_on_function_refused_in_check_and_build,
    r#"{
        let f = |x: i64| x;
        Ord::cmp(f, f)
    }"#,
    refused("Ord does not contain fn(x: i64) -> i64");
    FuseExpect::None
);

run!(
    core_eq_on_indiscernible_union_refused_in_check_and_build,
    r#"{
        let f = |x: i64| x;
        let g = |x: string| x;
        let x: [fn(i64) -> i64, fn(string) -> string] = f;
        let y: [fn(i64) -> i64, fn(string) -> string] = g;
        Eq::eq({ v: x }, { v: y })
    }"#,
    refused("Eq does not contain");
    FuseExpect::None
);

run!(
    datameet_on_parameterized_recursive_typedef_with_fn_refused,
    r#"{
        type R1<'a> = [`Nil, `Cons('a, R1<'a>)];
        type R2<'a> = [`Nil, `Cons('a, R2<'a>)];
        let x: [R1<i64>, R2<i64>, fn(i64) -> i64] = `Nil;
        json::write_str(x)
    }"#,
    refused("is not data: data holds no function and no reference");
    FuseExpect::None
);

run!(
    crossing_union_dispatch_with_open_cell_refused,
    r#"{
        trait T { val m: fn(self) -> string };
        impl T for (i64, [i64, string]) { let m = |_| "first" };
        impl T for ([i64, string], i64) { let m = |_| "second" };
        let f = 'a: T |x: ['a, ([i64, string], i64)]| T::m(x);
        let x: [(i64, [i64, string]), ([i64, string], i64)] = (1, 2);
        f(x)
    }"#,
    refused("neither of which holds the other");
    FuseExpect::None
);

run!(
    could_pass_byref_inside_error_matches_runtime_is_a,
    r#"{
        let x = 1;
        let run = |b: bool| {
            let v: [Error<&i64>, i64] = select b { true => error(&x), false => 0 };
            select v {
                Error<&string> as _ => 1,
                i64 as _ => 2
            }
        };
        run(true)
    }"#,
    refused("this pattern can't tell &string from &i64");
    FuseExpect::None
);

run!(
    trait_as_type_in_optional_label_default_refused,
    r#"{
        let f: fn(?#d: 'a = Tr, x: i64) -> 'a = |#d = 1, x: i64| d;
        trait Tr { val m: fn(self) -> i64 };
        impl Tr for i64 { let m = |s| s };
        f(0)
    }"#,
    refused("trait Tr");
    FuseExpect::None
);

run!(
    inner_declared_quantifier_shadows_outer_bound_var,
    r#"{
        let outer = 'w: Array<'d>, 'd: Number |a: 'w| {
            let inner = 'd: string |y: fn(q: 'w) -> i64, z: 'd| -> 'd {
                let v: 'd = z;
                v
            };
            inner(|q| 0, "hello")
        };
        outer([1])
    }"#,
    prints(r#""hello""#)
);

run!(
    holds_fn_default_ident_distinguishes_param_vs_of,
    r#"{
        let coerce = |f: fn(?#a: Any = [i64, string], ?#b: i64) -> i64| -> fn(?#a: Any, ?#b: [i64, string] = i64) -> i64 f;
        let f0 = |#a = 1, #b: i64 = 0| -> i64 { let u: Any = a; b + 1 };
        let g = coerce(f0);
        g(#b: "boom")
    }"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(
    shares_value_respects_abstract_invariance_under_typedef,
    r#"{
        type Box<'a> = Abstract<'a>;
        trait Show { val show: fn(self) -> string };
        impl Show for (Box<i64>, i64) { let show = |s| "i64" };
        impl Show for (Box<[i64, string]>, i64) { let show = |s| "union" };
        let x: [(Box<i64>, i64), (Box<[i64, string]>, i64)] = (Box(1), 0);
        Show::show(x)
    }"#,
    prints(r#""i64""#)
);

run!(
    diff_product_subtracts_error_payloads_and_nested_products,
    r#"{
        type U = [bool, (Error<`A>, i64), (Error<`B>, i64), (Error<[`A, `B]>, i64)];
        trait T { val f: fn(self) -> i64 };
        impl T for bool { let f = |self| 0 };
        impl<'a, 'b> T for ('a, 'b) { let f = |self| 1 };
        let x: U = true;
        T::f(x)
    }"#,
    is(Value::I64(0))
);

run!(
    unfoldings_does_not_cut_nonrecursive_nested_typedefs,
    r#"{
        type E<'a> = Error<'a>;
        type U = [bool, Error<E<E<`A>>>, Error<E<E<`B>>>, Error<E<E<[`A, `B]>>>];
        trait T { val f: fn(self) -> i64 };
        impl T for bool { let f = |self| 0 };
        impl<'a> T for Error<'a> { let f = |self| 1 };
        let x: U = true;
        T::f(x)
    }"#,
    is(Value::I64(0))
);

run!(
    normalize_merge_absorbs_ref_beside_set_and_regular_key_aliases,
    r#"{
        type R = { a: i64 };
        type P = [i64, string];
        type Q = P;
        type Bot = _;
        type UBot = [Bot, i64];
        type All = Any;
        type UAll = [All, i64];
        type Box<'a> = Abstract<i64>;
        let a1: Box<[(R, i64), ([List<i64>, (i64, i64)], i64)]> = Box(1);
        let b1: Box<([R, List<i64>, (i64, i64)], i64)> = Box(1);
        let a2: Box<[Q, f64]> = Box(1);
        let b2: Box<[i64, string, f64]> = Box(1);
        let c2: Box<[i64, string, f64]> = a2;
        let m = { b2 => "found" };
        let a3: Box<UBot> = Box(1);
        let b3: Box<i64> = Box(1);
        let a4: Box<UAll> = Box(1);
        let b4: Box<Any> = Box(1);
        (a1 == b1, a2 == b2, c2 == b2, a3 == b3, a4 == b4, m{c2})
    }"#,
    prints(r#"[true, true, true, true, true, "found"]"#)
);

run!(
    cyclic_typedef_parameter_bound_refused,
    r#"{
        type T<'a: T<i64>> = [`N, `C('a)];
        0
    }"#,
    refused("names itself in the bound of 'a");
    FuseExpect::None
);

run!(
    variance_walk_preserves_contravariant_polarity_in_union,
    r#"{
        type N<'t> = fn(x: 't) -> string;
        type T<'a> = ['a, N<'a>];
        let f = |u: i64| -> T<'x> |a: 'x| -> string "[a]";
        let g: fn(u: i64) -> T<i64> = f;
        let r = g(0);
        select r {
            i64 as n => "[n]",
            cb => cb(41)
        }
    }"#,
    prints(r#""41""#)
);

run!(
    cyclewalk_refuses_cyclic_default_type_bound,
    r#"{
        type T<'a: fn(?#x: Any = 'b) -> i64, 'b> = ('a, 'b);
        let f = |x: T<'c, 'c>| 0;
        f
    }"#,
    refused("cannot infer a finite type here");
    FuseExpect::None
);

run!(
    cyclic_labeled_default_refused_without_crash,
    r#"{
        let rec f = |#d = f, x| x;
        f(1)
    }"#,
    refused("cannot infer a finite type here");
    FuseExpect::None
);

run!(
    function_holds_refuses_rigid_var_under_alias,
    r#"{
        type Id<'x> = 'x;
        trait T { val m: fn(self, x: Id<'a>) -> i64 };
        impl T for i64 {
            let m = 'q: Function |s, x: 'q| -> i64 { let _ = queuefn(#clock: never(), x); 0 }
        };
        T::m(1, "not a fn")
    }"#,
    refused("Function");
    FuseExpect::None
);

run!(
    predicate_refuses_rigid_var_inside_container_without_bound,
    r#"{
        trait T { val m: fn(self, x: Array<'a>) -> i64 };
        impl T for i64 { let m = 'q: Data |s, x: 'q| -> i64 0 };
        T::m(1, [|z: i64| z])
    }"#,
    refused("Data");
    FuseExpect::None
);

run!(
    check_application_refuses_mutating_closed_scheme_var,
    r#"{
        use m::I64Box;
        trait T { val m: fn(self, x: 'a) -> i64 };
        impl T for i64 {
            let m = |self, x: 'a| -> i64 {
                let n = never<Array<I64Box<'a>>>();
                1
            }
        };
        let r = T::m(0, "boom");
        let st = mod m dynamic { sig { type I64Box<'n: i64> = ['n, null] }; source "0" };
        r
    }"#,
    refused("within i64");
    FuseExpect::None
);

run!(
    outer_generic_fn_vars_do_not_collapse_in_union,
    r#"{
        let m = |k| k();
        let ok = |c: bool, f: fn() -> 'a, g: fn() -> 'b| {
            let h = select c { true => f, false => g };
            m(h)
        };
        ok(false, || "hi", || 42)
    }"#,
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    could_pass_ref_variance_and_cow_polarized_param_default,
    r#"{
        type F<'a> = fn(x: 'a) -> i64;
        type W<'a> = Abstract<'a>;
        let h1: fn(x: _) -> i64 = |x: i64| x;
        let run1 = 'a: [W<F<_>>, i64] |x: 'a| select x { W(g) => 42, _ => 0 };
        let h2 = |cb: fn(#opt: _) -> i64| 0;
        let run2 = |x: [W<fn(cb: fn(#opt: _) -> i64) -> i64>, i64]| select x { W(g) => 42, _ => 0 };
        ((run1(W(h1)), run1(7)), (run2(W(h2)), run2(7)))
    }"#,
    prints("[[i64:42, i64:0], [i64:42, i64:0]]")
);

#[tokio::test(flavor = "current_thread")]
async fn repl_app_filled_temp_not_aliased_and_seq_fn_first_call_succeeds() -> Result<()> {
    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let h1 = ctx
        .rt
        .compile(ArcStr::from(
            "trait C { val dummy: fn(self<i64>) -> i64 }; \
             impl C for Array<'_> { let dummy = |a| 0 }; \
             let make = 'c: C |a: 'c<i64>, b: 'c<string>| -> ('c<i64>, 'c<string>) (a, b); \
             let p = make([1], [\"boom\"]); p",
        ))
        .await?;
    let bad = "let bad: (Array<i64>, Array<i64>) = p; bad.1[0]$ + 1";
    assert!(ctx.rt.check(Load::Text(ArcStr::from(bad)), None).await.is_err());
    assert!(ctx.rt.compile(ArcStr::from(bad)).await.is_err());
    let h2 = ctx
        .rt
        .compile(ArcStr::from("let w = |y: i64| -> i64 seq y { let a = y + 1; a * 2 }"))
        .await?;
    let h3 = ctx.rt.compile(ArcStr::from("w(1)")).await?;
    let r = ctx.rt.compile(ArcStr::from("w(1)")).await?;
    assert_eq!(next_update_raw(&ctx.rt, &mut rx, h3.exprs[0].id).await?, Value::I64(4));
    assert_eq!(next_update_raw(&ctx.rt, &mut rx, r.exprs[0].id).await?, Value::I64(4));
    drop((h1, h2, h3, r));
    ctx.shutdown().await;
    Ok(())
}

run!(
    bounds_unifies_enforces_ordered_impl_bound_refused,
    r#"{
        trait T { val m: fn(self) -> i64 };
        impl<'a: Ordered> T for Array<'a> {
            let m = |s| { let _ = array::sort(s); 0 }
        };
        let f = |x: i64| x;
        T::m([f])
    }"#,
    refused("T does not contain Array<fn(x: i64) -> i64>");
    FuseExpect::None
);

run!(
    bounds_type_app_in_union_and_alias_accepted,
    r#"{
        trait Ctor {
            val is_empty: fn(self<'a>) -> bool;
            val fold_i: fn(self<i64>, i64, fn(i64, i64) -> i64) -> i64;
        };
        type L<'a> = [`C('a, L<'a>), `N];
        let rec fold_l = |l: L<i64>, acc: i64, f: fn(i64, i64) -> i64| -> i64
            select l { `N => acc, `C(x, rest) => fold_l(rest, f(acc, x), f) };
        impl Ctor for L<'_> {
            let is_empty = |l| select l { `N => true, `C(_, _) => false };
            let fold_i = |l, init, f| fold_l(l, init, f)
        };
        impl Ctor for Array<'_> {
            let is_empty = |a| array::len(a) == 0;
            let fold_i = |a, init, f| array::fold(a, init, f)
        };
        let f1 = 'c: Collection |d: 'c<i64>, c: ['c<i64>, null]| opt::or_default(c, d);
        let r1 = f1([2], [1]);
        let f2 = 'c: Collection |r: Result<'c<i64>, `E>| r$;
        let r2 = f2([1]);
        type Maybe<'a> = ['a, null];
        let f3 = 'c: Collection |c: 'c<i64>| -> Maybe<'c<i64>> c;
        let r3 = f3([1]);
        let f4 = 'c: Collection |x: ['c<i64>, 'b], y: 'b| -> 'b y;
        let v: [Array<i64>, string] = "hi";
        let r4 = str::len(f4(v, "ok"));
        let l: L<i64> = `C(1, `N);
        let some = 'c: Ctor |c: 'c<i64>| -> ['c<i64>, null]
            select Ctor::is_empty(c) { true => null, false => c };
        let l_static = some(l);
        let fs = [some];
        let l_dyn = fs[0]$(l);
        let total = 'c: Ctor |c: ['c<i64>, null]|
            select c { null as _ => 0, c => Ctor::fold_i(c, 0, |a, x| a + x) };
        let l_param = total(l);
        let g: fn(c: L<i64>) -> [L<i64>, null] = some;
        let l_assign = g(l);
        let to_maybe = 'c: Ctor |c: 'c<i64>| -> Maybe<'c<i64>> c;
        let l_maybe = to_maybe(l);
        let unwrap_res = 'c: Ctor |r: Result<'c<i64>, `E>| r$;
        let l_res = unwrap_res(l);
        let f5 = 'c: Ctor |x: ['c<i64>, 'b], d: 'c<i64>, y: 'b| -> 'b y;
        let lv: [L<i64>, string] = "ok";
        let r5 = str::len(f5(lv, l, "ok"));
        let r5_amb = f5(l, [1], l);
        (r1, r2, r3, r4, l_static, l_dyn, l_param, l_assign, l_maybe, l_res, r5, r5_amb)
    }"#,
    prints(
        r#"[[i64:1], [i64:1], [i64:1], i64:2, ["C", i64:1, "N"], ["C", i64:1, "N"], i64:1, ["C", i64:1, "N"], ["C", i64:1, "N"], ["C", i64:1, "N"], i64:2, ["C", i64:1, "N"]]"#
    )
);

run!(
    bounds_trying_rolls_back_met_field_use_refused,
    r##"{
        let mut w = json::read(r#"{"foo": "WRONG"}"#)$;
        let r = w.foo;
        let f = |y: &mut 'a, x: [('a, i64), ('b, string)]| 0;
        let _ = f(&mut w, ({foo: 1}, "bad"));
        let p: {foo: string} = w;
        r + 1
    }"##,
    refused("string");
    FuseExpect::None
);

run!(
    bounds_set_below_set_unfolds_nested_union_alias,
    r#"{
        type Opt<'a> = ['a, null];
        type Opt2<'a> = Opt<'a>;
        let f = 'b: string |x: [Opt2<'a>, 'b], y: 'a, z: 'b| (y, z);
        let v: [Array<i64>, string] = "hi";
        f(v, [1], "s")
    }"#,
    prints(r#"[[i64:1], "s"]"#)
);

run!(
    bounds_meets_demands_accepts_compatible_fn_and_shared_ref_upper_bounds,
    r#"{
        let f1 = |g: fn(x: i64) -> i64| g(1);
        let f2 = |g: fn(x: string) -> i64| g("a");
        let h = |g| (f1(g), f2(g));
        let r1 = |x: &[i64, string]| *x;
        let r2 = |x: &[i64, bool]| *x;
        let hr = |p| { let _ = (r1(p), r2(p)); *p };
        let v = 7;
        (h(|x: [i64, string]| 42), hr(&v))
    }"#,
    prints("[[i64:42, i64:42], i64:7]")
);

run!(
    bounds_extrude_twin_blocks_rigid_escape_refused,
    r#"{
        let mut outer = never();
        let f = |z: 'a| {
            let mut y: 'a = z;
            let mut x = never();
            x <- &mut y;
            outer <- [x];
            y
        };
        let got = f(10);
        let r = outer[0]$;
        *r <- "WRONG";
        got + 1
    }"#,
    refused("a generic function cannot capture `outer` whose type is not yet decided: annotate `outer` where it is bound");
    FuseExpect::None
);

run!(
    bounds_below_union_resolving_filters_loose_by_probe,
    r#"{
        let f = |b: [Array<'a>, Array<'b>], a: fn(x: 'a) -> i64, c: fn(x: 'b) -> i64| -> (Array<'a>, Array<'b>) ([], []);
        let r = f([1], |x: string| 0, |x: i64| 0);
        select r.1 { [n, ..] => n + 1, [] => 0 }
    }"#,
    is(Value::I64(0))
);

run!(
    bounds_strip_mixed_chain_and_non_chain_qop,
    r#"{
        let mut out = never();
        {
            catch(outer) {
                let r = select true {
                    true => outer,
                    false => error(1)
                };
                {
                    catch(inner) out <- select inner.0.error {
                        { error: n, .. } => n,
                        n => n
                    };
                    r?
                }
            };
            error(42)?
        };
        out
    }"#,
    is(Value::I64(42))
);

run!(
    bounds_qop_strips_filled_type_app_error_constructor,
    r#"{
        trait Id {
            val id: fn(self<'a>) -> self<'a>;
        };
        type ErrBox<'e> = Error<'e>;
        impl Id for ErrBox<'_> {
            let id = |x: ErrBox<'a>| x;
        };
        let f = |n: i64| #[native] n + 1;
        let run = 'c: Id |x: 'c<`A>| Id::id(x);
        let mut out = never();
        {
            catch(e) out <- e.0.error;
            let b: ErrBox<`A> = error(`A);
            let r = run(b);
            let x: i64 = r?;
            f(x)
        };
        out
    }"#,
    prints(r#""A""#)
);

run!(
    bounds_compared_checks_abstract_representation_refused,
    r#"{
        type Wrap<'a> = Abstract<'a>;
        trait T { val m: fn(self, x: Wrap<'a>) -> bool };
        impl T for i64 { let m = |s, x| x < x };
        let g = |z: i64| z;
        T::m(1, Wrap(g))
    }"#,
    refused("Ordered");
    FuseExpect::None
);

run!(
    bounds_fits_enforces_predicates_while_declared_vars_rigid_refused,
    r#"{
        let helper = |s: i64| str::parse("42");
        trait T { val f: fn(self) -> Result<'a, `ParseError(string)> };
        impl T for i64 { let f = helper };
        let res: Result<string, `ParseError(string)> = T::f(1);
        str::len(res$)
    }"#,
    refused("Concrete");
    FuseExpect::None
);

run!(
    bounds_within_no_error_strips_unbound_error_payload,
    r#"{
        let f = |s: string, x: 'e| -> Result<i64, ['e, `ParseError(string)]>
            select true { true => str::parse(s), false => error(x) };
        f("42", `MyErr)$
    }"#,
    is(Value::I64(42))
);

run!(
    bounds_strip_members_primitive_error_yields_any_payload_refused,
    r#"{
        let mut out = never();
        let x: [i64, error] = error("boom");
        let f = |n: i64| #[native] n + 1;
        {
            catch(e) out <- f(e.0.error);
            x?
        };
        out
    }"#,
    refused("i64 does not contain Any");
    FuseExpect::None
);

run!(
    fake_chain_struct_under_tvar_wraps_instead_of_flattening,
    r#"{
        type FakeChain = { cause: null, error: string, ori: Ori, pos: Pos };
        let f = 'a: FakeChain |x: 'a| {
            let mut out: 'a = never();
            catch(e) out <- e.0.error;
            let r = error(x)?;
            out
        };
        let fc: FakeChain = {
            cause: null,
            error: "NOT_A_STRUCT",
            ori: { parent: null, source: `Program, text: "hi" },
            pos: { line: i32:1, column: i32:1 }
        };
        let got: FakeChain = f(fc);
        got.error
    }"#,
    prints(r#""NOT_A_STRUCT""#);
    FuseExpect::Jit
);

run!(
    bounds_fixed_checks_undeclared_function_bound_via_within_no_error_refused,
    r#"{
        let make_q = 'b: Function + NoError |x: i64| -> Result<'b, `E> {
            let v: 'b = never();
            let _ = queuefn(#clock: x, v);
            never()
        };
        let f = 'a: NoError |x: i64| -> Result<'a, `E> make_q(x);
        let r: Result<fn(i64) -> i64, `E> = f(1);
        r
    }"#,
    refused("Function");
    FuseExpect::None
);

run!(
    bounds_generalize_attaches_left_asked_for_declared_vars_refused,
    r#"{
        type Box<'t> = Abstract<'t>;
        let f = |x: 'a, y: 'a| { let m = { Box(x) => 1, Box(y) => 2 }; map::len(m) };
        f(|z: i64| z, |z: i64| z + 1)
    }"#,
    refused("Ordered");
    FuseExpect::None
);

run!(
    bounds_outlived_rejects_rigid_in_lower_via_outer_feeder_refused,
    r#"{
        let mut outer = never();
        let f = |x: 'a| {
            let y = outer.a;
            let z = select false { true => y, false => x };
            z$
        };
        outer <- { a: error(`E) };
        let res: string = f(42);
        str::len(res)
    }"#,
    refused("a generic function cannot capture `outer` whose type is not yet decided: annotate `outer` where it is bound");
    FuseExpect::None
);

run!(
    bounds_copy_frozen_handles_deep_struct_helper_chain,
    r#"{
        let g0 = |x: i64| {a: x};
        let g1 = |x: i64| { let p = g0(x); let q = g0(x); {a: p.a + q.a} };
        let g2 = |x: i64| { let p = g1(x); let q = g1(x); {a: p.a + q.a} };
        let g3 = |x: i64| { let p = g2(x); let q = g2(x); {a: p.a + q.a} };
        let g4 = |x: i64| { let p = g3(x); let q = g3(x); {a: p.a + q.a} };
        let g5 = |x: i64| { let p = g4(x); let q = g4(x); {a: p.a + q.a} };
        let g6 = |x: i64| { let p = g5(x); let q = g5(x); {a: p.a + q.a} };
        let g7 = |x: i64| { let p = g6(x); let q = g6(x); {a: p.a + q.a} };
        let g8 = |x: i64| { let p = g7(x); let q = g7(x); {a: p.a + q.a} };
        let g9 = |x: i64| { let p = g8(x); let q = g8(x); {a: p.a + q.a} };
        let g10 = |x: i64| { let p = g9(x); let q = g9(x); {a: p.a + q.a} };
        let g11 = |x: i64| { let p = g10(x); let q = g10(x); {a: p.a + q.a} };
        let g12 = |x: i64| { let p = g11(x); let q = g11(x); {a: p.a + q.a} };
        let g13 = |x: i64| { let p = g12(x); let q = g12(x); {a: p.a + q.a} };
        let g14 = |x: i64| { let p = g13(x); let q = g13(x); {a: p.a + q.a} };
        let g15 = |x: i64| { let p = g14(x); let q = g14(x); {a: p.a + q.a} };
        let g16 = |x: i64| { let p = g15(x); let q = g15(x); {a: p.a + q.a} };
        let _ = |x: i64| g16(x).a;
        g6(1).a
    }"#,
    is(Value::I64(64))
);

run!(
    bounds_specialize_preserves_outer_cell_replay_into_select,
    r#"{
        let mut x = never();
        let a = [0, "hi", x];
        let outer = |k| {
            let h = |y| (k, y, array::map(a, |v| select v { i64 as n => n > 3, _ => v }));
            h
        };
        x <- duration:30.m;
        outer(1)(0)
    }"#,
    prints(r#"[i64:1, i64:0, [false, "hi", duration:30.m]]"#)
);

run!(
    bounds_fix_cell_replays_unmet_element_use_refused,
    r#"{
        let x = str::parse("bytes:AQID")$;
        let r: string = x[0]$;
        let _: bytes = x;
        str::len(r)
    }"#,
    refused("string does not contain u8");
    FuseExpect::None
);

run!(
    bounds_hold_checks_trait_bound_on_non_union_demand_fixed_cell_refused,
    r#"{
        let z = str::parse("1")$;
        let s: string = z;
        Collection::len(z)
    }"#,
    refused("used as string and as '_ctor<'_elem>");
    FuseExpect::None
);

run!(
    bounds_hold_checks_non_ctor_trait_bound_on_demand_fixed_cell_refused,
    r#"{
        trait M { val f: fn(self) -> i64 };
        impl M for i64 { let f = |s| s };
        let z = str::parse("1")$;
        let s: string = z;
        M::f(z)
    }"#,
    refused("string does not implement M");
    FuseExpect::None
);

run!(
    bounds_fixed_propagates_conflicting_held_meet_error_refused,
    r#"{
        let first = |x: 'a, y: 'a| -> 'a x;
        let mut v = never();
        let a: i64 = v;
        let p = str::parse("1")$;
        v <- p;
        let s = first(v, "s");
        str::len(s)
    }"#,
    refused("used as i64 and as string, and no value is both");
    FuseExpect::None
);

run!(
    bounds_fixed_verifies_rigid_upper_bounds_refused,
    r#"{
        let f = |x: 'a| -> 'a {
            let z = str::parse("1")$;
            let _: i64 = z;
            z
        };
        let r: string = f("hello");
        str::len(r)
    }"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    bounds_meet_skips_bottom_member_in_polymorphic_upper_bound,
    r#"{
        let p = str::parse("1")$;
        let a: i64 = p;
        (a, opt::is_some(p))
    }"#,
    prints("[i64:1, true]")
);

run!(
    bounds_watch_rejects_rigid_escape_through_outer_ref_write_refused,
    r#"{
        let mut outer_ref = never();
        let f = |x: 'a| *outer_ref <- x;
        let _ = f("NOT_AN_I64");
        let mut n = 1;
        outer_ref <- &mut n;
        n + 1
    }"#,
    refused("a generic function cannot capture `outer_ref` whose type is not yet decided: annotate `outer_ref` where it is bound");
    FuseExpect::None
);

run!(
    bounds_watch_rejects_contravariant_rigid_escape_through_outer_ref_refused,
    r#"{
        let outer_ref = never();
        let f = |x: 'a| {
            let h = |y: 'a| y;
            *outer_ref <- h
        };
        0
    }"#,
    refused("a generic function cannot capture `outer_ref` whose type is not yet decided: annotate `outer_ref` where it is bound");
    FuseExpect::None
);

run!(
    bounds_demanded_rechecks_writable_place_at_final_meet_refused,
    r#"{
        let mut s = str::parse("(1, 2)")$;
        let r = &mut s.0;
        let sink: ([i64, string], i64) = s;
        *r <- "oops";
        let out: (i64, i64) = s;
        out.0 + 1
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    bounds_ctor_trait_collapses_same_constructor_union_receiver,
    r#"{
        let b = true;
        let u = select b { true => [1, 2], false => [null] };
        Collection::filter(u, |x| x != null)
    }"#,
    prints("[i64:1, i64:2]")
);

run!(
    bounds_ctor_trait_refuses_multi_constructor_union_receiver,
    r#"{
        let b = true;
        let u = select b { true => [1, 2], false => [<1, 2>] };
        Collection::filter(u, |x| x > 0)
    }"#,
    refused("Collection");
    FuseExpect::None
);

run!(
    bounds_ctor_trait_refuses_runtime_fn_over_multi_constructor_union,
    r#"{
        let fs = [|u| Collection::filter(u, |x| x > 0)];
        let b = true;
        let u = select b { true => [1, 2], false => [<1, 2>] };
        fs[0]$(u)
    }"#,
    refused("Collection");
    FuseExpect::None
);

run!(
    bounds_apply_refuses_writable_place_on_rigid_tvar,
    r#"{
        let f = 'a: {x: [i64, string]} |s: 'a| -> 'a {
            let mut c = s;
            let r = &mut c.x;
            *r <- "oops";
            c
        };
        let rec2: {x: i64} = f({x: 1});
        rec2.x + 1
    }"#,
    refused("cannot take a mutable reference");
    FuseExpect::None
);

run!(
    bounds_apply_attaches_use_defaults_on_rigid_trait_tvar,
    r#"{
        trait Tr {
            val m: fn(?#d: i64, self, x: i64) -> i64
        };
        impl Tr for i64 {
            let m = |#d = 1, s, x| d + x
        };
        let call = |v: Tr, x: i64| -> i64 Tr::m(v, x);
        call(0, 5)
    }"#,
    refused("trait methods do not support defaulted labels");
    FuseExpect::None
);

run!(
    bounds_apply_watches_open_tvar_inside_set_refused,
    r#"{
        let mk: fn('a) -> ['a, &mut i64] = |x| x;
        let mut s = "hello";
        let r = mk(&mut s);
        *r <- 42;
        let f = |x: string| str::len(x);
        f(s)
    }"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    two_hop_reads_type_relay_does_not_fix_prematurely_to_bottom,
    r#"{
        let f = |v: [i64, error]| 0;
        let r = str::parse("1");
        f(r);
        let x = r$;
        let g = |z: [(i64, i64), (string, Number)]| 0;
        g((x, 0));
        let s: string = x;
        str::len(s)
    }"#,
    refused("a value here is used as i64 and as string");
    FuseExpect::None
);

run!(
    one_hop_reads_type_settled_above_does_not_form_cycle,
    r#"{
        let f = |v: [i64, error]| 0;
        let r = str::parse("1");
        f(r);
        let g = |x: [(i64, i64), (string, Number)]| 0;
        g((r$, 0))
    }"#,
    is(Value::I64(0))
);

run!(
    settled_from_static_module_refused_in_order_and_map_key,
    refused("must be Ordered here"),
    "/test.gx" => "mod m; let result: bool = m::h < m::h",
    "/test/m.gx" => "let mk = 'f: Function |u: i64| -> ('f, i64) (never(), u); let h = { let a = mk(0); let _: (fn(i64) -> i64, i64) = a; a }"
);

run!(
    settled_from_static_module_refused_as_map_key,
    refused("must be Ordered here"),
    "/test.gx" => "mod m; let result = { m::h => 1 }",
    "/test/m.gx" => "let mk = 'f: Function |u: i64| -> ('f, i64) (never(), u); let h = { let a = mk(0); let _: (fn(i64) -> i64, i64) = a; a }"
);

run!(
    settled_from_static_module_refused_for_indiscernible_eq,
    refused("the same runtime form"),
    "/test.gx" => "mod m; let result: bool = m::h == m::h",
    "/test/m.gx" => "let mk = 'f: Function |u: i64| -> ('f, i64) (never(), u); let h = { let a = mk(0); let _: (fn(i64) -> i64, i64) = a; let b = mk(0); let _: (fn(string) -> string, i64) = b; select true { true => a, false => b } }"
);

run!(
    sealed_module_untagged_rigid_beside_variant_refused_for_json_data,
    refused("JsonData"),
    "/test.gx" => "mod m; let result = m::f(42)",
    "/test/m.gxi" => "val f: fn<'a: Data + JsonData>(['a, `A(i64)]) -> Result<string, json::WriteError>",
    "/test/m.gx" => "let f = |x| json::write_str(x)"
);

run!(
    copy_frozen_preserves_trait_bound_on_union_value,
    r#"{
        trait Pair { val same: fn(self, other: self) -> bool };
        impl Pair for i64 { let same = |a, b| a == b };
        impl Pair for string { let same = |a, b| a == b };
        let need = 'a: Pair |x: 'a| { let _ = Pair::same(x, x); x };
        let f = |b: bool| { let v = select b { true => 1, false => "a" }; need(v) };
        f(true)
    }"#,
    refused("a Pair call over [i64, string] narrows only its self argument");
    FuseExpect::None
);

run!(
    toml_data_bound_check_and_elaboration_agree,
    r#"{
        type OnlyToml<'a: TomlData> = 'a;
        let f = 'a: TomlData |x: 'a| { let y: OnlyToml<'a> = x; y };
        f(1)
    }"#,
    is(Value::I64(1))
);

run!(
    defaulted_label_refused_through_typedef_alias_and_union,
    r#"{
        type F<'a> = fn(?#k: i64, x: 'a) -> i64;
        let h: F<i64> = |#k: i64 = 10, x: i64| x + k;
        let pass = |f: F<i64>| f(3);
        pass(h)
    }"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(
    defaulted_label_refused_through_zero_param_typedef_alias,
    r#"{
        type F = fn(?#k: i64, x: i64) -> i64;
        let h: F = |#k: i64 = 10, x: i64| x + k;
        let pass = |f: F| 0;
        pass(h)
    }"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(
    defaulted_label_refused_through_union_param,
    r#"{
        let h = |#k: i64 = 10, x: i64| x + k;
        let pass = |f: [fn(?#k: i64, x: i64) -> i64, null]| 0;
        pass(h)
    }"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(
    defaulted_label_refused_through_multi_fn_union_param,
    r#"{
        let h = |#k: i64 = 10, x: i64| x + k;
        let pass = |f: [fn(?#k: i64, x: i64) -> i64, fn(x: string) -> i64]| 0;
        pass(h)
    }"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(
    trait_dispatch_accepts_transitive_and_concrete_rigid_bounds,
    r#"{
        trait Tr { val m: fn(self) -> i64 };
        impl Tr for i64 { let m = |x| x + 1 };
        let f = 'a: 'b, 'b: Tr |x: 'a| Tr::m(x);
        let g = 'a: i64 |x: 'a| Tr::m(x);
        f(1) + g(2)
    }"#,
    is(Value::I64(5))
);

run!(
    trait_impl_heads_overlap_uses_unification_not_subtyping,
    r#"{
        trait Tr { val m: fn(self) -> i64 };
        impl<'x> Tr for ('x, 'x) { let m = |_| 1 };
        impl Tr for (i64, string) { let m = |_| 2 };
        Tr::m((1, 2)) + Tr::m((1, "a"))
    }"#,
    is(Value::I64(3))
);

run!(
    select_binder_missing_required_label_reports_missing_required_argument,
    r#"{
        let v: [`Plain(fn(x: i64) -> i64), `WithReq(fn(#d: i64, x: i64) -> i64)] =
            select true {
                true => `WithReq(|#d: i64 = 9, x: i64| d + x),
                false => `Plain(|x: i64| x * 2)
            };
        select v {
            `WithReq(g) => g(#d: 9, 1) + g(1),
            `Plain(g) => g(1)
        }
    }"#,
    refused("missing required argument #d");
    FuseExpect::None
);

run!(
    dead_arm_refused_on_unannotated_scheme_param_with_upper_bound,
    r#"{
        let f = |x| {
            let _: i64 = x;
            select x {
                i64 as n => n,
                string as _ => 0
            }
        };
        f(1)
    }"#,
    refused("will never match");
    FuseExpect::None
);

run!(
    select_byref_compatible_bounds_do_not_drop_coverage,
    r#"{
        let f = 'a: &i64 + &mut i64 |x: 'a| select x { &i64 as _ => 1 };
        let mut v = 1;
        f(&mut v)
    }"#,
    is(Value::I64(1));
    FuseExpect::None
);

run!(
    select_byref_compatible_bounds_refuses_incomplete_match,
    r#"{
        let f = 'a: &i64 + &mut i64 |x: 'a| select x { i64 as _ => 1 };
        0
    }"#,
    refused("missing match cases");
    FuseExpect::None
);

run!(
    never_type_settled_in_generic_instance_jit_and_interp,
    r#"{
        let f = |x: i64| { let r: Array<i64> = never<Array<'q>>(); array::len(r) + x };
        any(f(1), 7)
    }"#,
    is(Value::I64(7))
);

run!(
    never_type_settled_across_polymorphic_instances,
    r#"{
        let f = |t| { let mut r = never<Array<'q>>(); r <- [t]; r };
        (f(1), f("s"))
    }"#,
    prints(r#"[[i64:1], ["s"]]"#);
    FuseExpect::None
);

run!(
    never_unmet_variable_returned_and_discarded,
    r#"{
        let f = |y: i64| { never<'a>(); y };
        let g = |y: i64| never<'a>();
        let _ = g(1);
        { never<'b>(); f(1) }
    }"#,
    is(Value::I64(1))
);

run!(
    never_type_in_native_select_arm_fuses,
    r#"{
        let f = |x: i64, y: i64| #[native] select x { 0 => never<'q>(), _ => y };
        f(1, 42)
    }"#,
    is(Value::I64(42))
);

run!(
    typedef_bounded_param_applied_to_bounded_typedef_self_trait_unbounded_and_compound,
    r#"{
        type Point<'a: Number> = {x: 'a, y: 'a};
        type Line<'a: Number> = {from: Point<'a>, to: Point<'a>};
        type Line2<'a> = {from: Point<'a>};
        type Tree<'a: Number> = [`Leaf, `Node('a, Tree<'a>)];
        type Page<'r: sys::io::Read> = {reply: http::Reply<'r>};
        trait Tr { val v: fn(self) -> i64 };
        impl Tr for i64 { let v = |x| x };
        type Boxed<'r: Tr> = {item: 'r};
        type Holder<'r: Tr> = {b: Boxed<'r>};
        type OptNum<'a: [Number, null]> = {v: 'a};
        type WrapOpt<'a> = OptNum<['a, null]>;
        let l: Line<f64> = {from: {x: 0., y: 0.}, to: {x: 1., y: 1.}};
        let l2: Line2<f64> = {from: {x: 2., y: 3.}};
        let t: Tree<i64> = `Node(1, `Leaf);
        let h: Holder<i64> = {b: {item: 5}};
        let w: WrapOpt<i64> = {v: 9};
        let p: [Page<sys::io::Cursor>, null] = null;
        let _ = p;
        (l.to.x, l2.from.y, t, Tr::v(h.b.item), w.v)
    }"#,
    prints(r#"[f64:1., f64:3., ["Node", i64:1, "Leaf"], i64:5, i64:9]"#)
);

run!(
    typedef_unbounded_param_forwarding_to_bounded_typedef_refuses_bad_inst,
    r#"{
        type Point<'a: Number> = {x: 'a, y: 'a};
        type Line<'a> = {from: Point<'a>};
        let bad: Line<string> = {from: {x: "a", y: "b"}};
        bad.from.x
    }"#,
    refused("Line<string> does not contain");
    FuseExpect::None
);

run!(
    typedef_compound_param_forwarding_to_bounded_typedef_refuses_bad_inst,
    r#"{
        type OptNum<'a: [Number, null]> = {v: 'a};
        type WrapOpt<'a> = OptNum<['a, null]>;
        let bad: WrapOpt<string> = {v: "x"};
        bad.v
    }"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    concrete_variable_in_inferred_return_refused_in_map,
    r#"{
        let g = 'b: Concrete |y: 'b| |n: i64| -> ['b, null] select n { 0 => null, _ => y };
        let f = |x| { get: g, x };
        let r = array::map([1, 2], f);
        r[0]$.x
    }"#,
    refused("the type 'b must be known here");
    FuseExpect::None
);

run!(
    concrete_variable_in_inferred_return_refused_direct_call,
    r#"{
        let g = 'b: Concrete |y: 'b| |n: i64| -> ['b, null] select n { 0 => null, _ => y };
        let f = |x| { get: g, x };
        f(1).x
    }"#,
    refused("the type 'b must be known here");
    FuseExpect::None
);

run!(
    concrete_variable_in_inferred_return_accepted_when_decided,
    r#"{
        let g = 'b: Concrete |y: 'b| |n: i64| -> ['b, null] select n { 0 => null, _ => y };
        let f = |x| { get: g, x };
        let r: {get: fn(y: i64) -> fn(n: i64) -> [i64, null], x: i64} = f(1);
        r.get(7)(1)$
    }"#,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    state_union_destructured_and_rebuilt_all_shapes_accepted,
    r#"{
        let mut st1 = (0, 1);
        let ev = 1;
        st1 <- select (ev, ev ~ st1) { (n, (a, b)) => (a, b + n) };
        let mut st2 = (0, 1);
        let ((a2, b2), n2) = (ev ~ st2, ev);
        st2 <- (a2, b2 + n2);
        let unsampled = || {
            let mut st3 = (0, 1);
            let ((a3, b3), n3) = (st3, 1);
            st3 <- (a3, b3 + n3);
            st3
        };
        let _ = unsampled;
        let rec fib = |st, n| select (st, n) {
            ((a, _), 0) => a,
            ((a, b), n) => fib((b, a + b), n - 1)
        };
        let folded = array::fold([1, 2], (0, 1), |st, t| select (st, t) {
            ((a, _), 1) => (a, t),
            (st, _) => st
        });
        (fib((0, 1), 10), folded, st1.0 + st2.0)
    }"#,
    prints("[i64:55, [i64:0, i64:1], i64:0]")
);

run!(
    declared_var_into_open_union_keeps_var_not_bound,
    r#"{
        type Opt2<'a> = Option<'a>;
        let f1 = |x: 'a, y: 'a| -> 'a opt::or_default(x, y);
        let f2 = 'a: Any |x: 'a, y: 'a| -> 'a opt::or_default(x, y);
        let f3 = 'a: Number |x: 'a, y: 'a| -> 'a opt::or_default(x, y);
        let f4 = 'a: {id: i64} |x: 'a, y: 'a| -> 'a opt::or_default(x, y);
        let un = |v: ['q, null]| -> ['q, null] v;
        let f5 = 'a: Number |x: 'a| un(x);
        let r5: [i64, null] = f5(1);
        let f6 = 'b: Number, 'a: 'b |x: 'a, y: 'a| -> 'a opt::or_default(x, y);
        let f7 = 'a: [i64, null] |x: 'a| opt::or_default(x, 0) + 1;
        let f8 = 'a: Array<i64> |x: 'a| {
            let take = |v: [Array<'q>, null]| -> [Array<'q>, null] v;
            take(x)
        };
        let f9 = 'a: Number |x: 'a, y: 'a| -> 'a {
            let take = |v: [Opt2<'q>, string], d: 'q| -> 'q d;
            take(x, y)
        };
        let f10 = 'a: [Option<i64>, string] |x: 'a| -> [i64, string] opt::or_default(x, 0);
        let r10a: [Option<i64>, string] = null;
        let r10b: [Option<i64>, string] = "ok";
        (f1(1, 2), f2(1, 2), f3(1, 2), f4({id: 1}, {id: 2}).id, r5$, f6(3, 4), f7(5), f8([9])$, f9(7, 8), f10(r10a), f10(r10b))
    }"#,
    prints(
        r#"[i64:1, i64:1, i64:1, i64:1, i64:1, i64:3, i64:6, [i64:9], i64:8, i64:0, "ok"]"#
    )
);

run!(
    trait_param_into_option_combinators_checks_and_runs,
    r#"{
        trait S { val s: fn(self) -> i64 };
        impl S for i64 { let s = |x| x };
        let f1 = |x: S| S::s(opt::or_default(x, x));
        let f2 = |x: S| opt::or_default(x, x);
        let f3 = |c: bool, x: S| {
            let r = select c { true => x, false => null };
            opt::map(r, |v| S::s(v))
        };
        (f1(1), S::s(f2(2)), f3(true, 3)$)
    }"#,
    prints("[i64:1, i64:2, i64:3]")
);

run!(
    nested_generic_helper_comparison_and_select_in_declared_fn,
    r#"{
        let f_cmp_filter = 'a: Discernible |x: 'a, l: Array<i64>| {
            let is = |p| (x, p) == (x, 2);
            array::filter(l, is)
        };
        let f_cmp_ret = 'a: Discernible |x: 'a| {
            let is = |p| (x, p) == (x, 2);
            is
        };
        let f_cmp_direct = 'a: Discernible |x: 'a| {
            let is = |p| (x, p) == (x, 2);
            is(2)
        };
        let f_sel_filter = 'a: Discernible |x: 'a, l: Array<i64>| {
            let is = |p| select (x, p) { (_, 1) => true, _ => false };
            array::filter(l, is)
        };
        let f_sel_ret = 'a: Discernible |x: 'a| {
            let is = |p| select (x, p) { (_, 1) => true, _ => false };
            is
        };
        let s1 = f_cmp_ret("k");
        let s2 = f_sel_ret("k");
        (f_cmp_filter("k", [1, 2]), s1(2), f_cmp_direct("k"), f_sel_filter("k", [1, 2]), s2(1))
    }"#,
    prints("[[i64:2], true, true, [i64:1], true]")
);

run!(
    contract_passthrough_preserves_dead_end_ordered_sink_on_tuple_refused,
    r#"{
        let g0 = |y| { let t = (y, 1); let _ = t < t; t };
        g0(|z: i64| z)
    }"#,
    refused("Ordered");
    FuseExpect::None
);

run!(
    contract_passthrough_preserves_dead_end_ordered_sink_through_array_refused,
    r#"{
        let g0 = |y| { let t = (y, 1); let _ = t < t; let arr = [t]; arr };
        g0(|z: i64| z)
    }"#,
    refused("Ordered");
    FuseExpect::None
);

run!(
    contract_passthrough_preserves_dead_end_data_and_trait_sinks_valid,
    r#"{
        trait Tr { val f: fn(self) -> i64 };
        impl Tr for (i64, i64) { let f = |x| x.0 };
        let need = 'a: Tr |x: 'a| Tr::f(x);
        let g1 = |y| { let t = (y, 1); let _ = json::write_str(t); t };
        let g2 = |y| { let t = (y, 1); let _ = json::write_str(t); let arr = [t]; arr };
        let g3 = |y| { let t = (y, 1); let _ = need(t); t };
        (g1(1), g2(2), g3(3))
    }"#,
    prints("[[i64:1, i64:1], [[i64:2, i64:1]], [i64:3, i64:1]]")
);

run!(
    contract_passthrough_preserves_dead_end_json_data_sink_refused,
    r#"{
        let g0 = |y| { let t = (y, 1); let _ = json::write_str(t); t };
        g0(|z: i64| z)
    }"#,
    refused("is not data");
    FuseExpect::None
);

run!(
    contract_passthrough_preserves_dead_end_trait_sink_refused,
    r#"{
        trait Tr { val f: fn(self) -> i64 };
        impl Tr for (i64, i64) { let f = |x| x.0 };
        let need = 'a: Tr |x: 'a| Tr::f(x);
        let g0 = |y| { let t = (y, 1); let _ = need(t); t };
        g0(|z: i64| z)
    }"#,
    refused("Tr does not contain (fn(z: i64) -> i64, i64)");
    FuseExpect::None
);

run!(
    read_at_sibling_type_through_covariant_aliases,
    r##"{
        type Opt2<'a> = Option<'a>;
        type Page<'a> = {items: Array<'a>, next: [string, null]};
        type Wrap<'a> = Page<Opt2<'a>>;
        type RList<'a> = [`Cons('a, RList<'a>), `Nil];
        let or2 = |x: Option<'a>, y: 'a| -> 'a select x { null as _ => y, v => v };
        let or_opt2 = |x: Opt2<'a>, y: 'a| -> 'a select x { null as _ => y, v => v };
        let add_page = |p: Page<'a>, xs: Array<'a>| -> Array<'a> array::concat(xs, p.items);
        let add_wrap = |w: Wrap<'a>, xs: Array<Opt2<'a>>| -> Array<Opt2<'a>> array::concat(xs, w.items);
        let hd = |xs: RList<'a>, d: 'a| -> 'a select xs { `Cons(h, _) => h, `Nil => d };
        let mk = |v: 'a| -> RList<'a> `Cons(v, `Nil);
        let r1: Array<[i64, null]> = or2(json::read(r"[1, null]")$, [1]);
        let r2: Array<[i64, null]> = or_opt2(json::read(r"[1, null]")$, [1]);
        let r3: Array<[i64, null]> = add_page(json::read(r#"{"items": [1, null], "next": null}"#)$, [1]);
        let r4: Array<[i64, null]> = add_wrap(json::read(r#"{"items": [1, null], "next": null}"#)$, [1]);
        let r5: Array<[i64, null]> = hd(mk(json::read(r"[1, null]")$), [1]);
        (r1, r2, r3, r4, r5)
    }"##,
    prints(
        "[[i64:1, null], [i64:1, null], [i64:1, i64:1, null], [i64:1, i64:1, null], [i64:1, null]]"
    )
);

run!(
    contravariant_and_invariant_aliases_preserve_polarity,
    r#"{
        type Sink<'a> = fn(x: 'a) -> i64;
        type DoubleSink<'a> = Sink<Sink<'a>>;
        type Cell<'a> = &mut 'a;
        let run_sink = |cb: Sink<'a>, y: 'a| -> i64 cb(y);
        let s = run_sink(|x: [i64, null]| select x { null as _ => 0, n => n }, str::parse("7")$);
        let use_ds = |d: DoubleSink<'a>, y: 'a| -> 'a y;
        let d_res: Array<[i64, null]> = use_ds(
            |cb: Sink<Array<[i64, null]>>| cb([1, null]),
            json::read(r"[1, null]")$
        );
        let mut cell_v: i64 = 10;
        let set_cell = |c: Cell<'a>, y: 'a| -> 'a { *c <- y; y };
        let c_res = set_cell(&mut cell_v, 20);
        (s, d_res, c_res)
    }"#,
    prints("[i64:7, [i64:1, null], i64:20]")
);

run!(
    dead_arm_over_untyped_param_with_inferred_helper_refused,
    r#"{
        let dbl = |x| x + x;
        let f = |x| { let a = select x { null as _ => 0, v => 1 }; let d = dbl(x); a };
        f(1)
    }"#,
    refused("pattern null will never match");
    FuseExpect::None
);

run!(
    dead_arm_over_untyped_param_with_declared_helper_refused,
    r#"{
        let dbd = 'a: Number + Singleton |x: 'a| -> 'a x + x;
        let g = |x| { let a = select x { null as _ => 0, v => 1 }; let d = dbd(x); a };
        g(1)
    }"#,
    refused("pattern null will never match");
    FuseExpect::None
);

run!(
    dead_arm_over_untyped_param_with_declared_binary_helper_refused,
    r#"{
        let dbd2 = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y;
        let g = |x, y| { let a = select x { null as _ => 0, v => 1 }; let d = dbd2(x, y); a };
        g(1, 2)
    }"#,
    refused("pattern null will never match");
    FuseExpect::None
);

run!(
    dead_arm_over_tuple_scrutinee_with_declared_helper_refused,
    r#"{
        let dbd = 'a: Number + Singleton |x: 'a| -> 'a x + x;
        let g = |x, y| { let a = select (x, y) { (null, _) => 0, _ => 1 }; let d = dbd(x); a };
        g(1, 2)
    }"#,
    refused("will never match");
    FuseExpect::None
);

run!(
    dead_arm_over_untyped_param_with_chained_declared_helper_refused,
    r#"{
        let dbd = 'a: Number + Singleton, 'b: 'a |x: 'b| -> 'b x + x;
        let g = |x| { let a = select x { null as _ => 0, v => 1 }; let d = dbd(x); a };
        g(1)
    }"#,
    refused("pattern null will never match");
    FuseExpect::None
);

run!(
    covariant_upper_cells_with_negative_lower_closures_stay_independent,
    r#"{
        type BoxArr<'a> = Array<'a>;
        let sink_of = |a: Array<'e>| -> fn('e) -> 'e |x: 'e| x;
        let sink_box = |a: BoxArr<'e>| -> fn('e) -> 'e |x: 'e| x;
        let mk_ref = |a: Array<'e>| -> fn(&mut 'e) -> i64 |r: &mut 'e| 0;
        let f_fn = |a| { let cb1 = sink_of(a); let cb2 = sink_of(a); (cb1, cb2) };
        let f_box = |a| { let r1 = {cb: sink_box(a)}; let r2 = {cb: sink_box(a)}; (r1, r2) };
        let f_mut = |a| (mk_ref(a), mk_ref(a));
        let (cb1, cb2) = f_fn([1]);
        let r1: [i64, string] = cb1("hi");
        let r2: [i64, bool] = cb2(true);
        let (b1, b2) = f_box([1]);
        let r3: [i64, string] = (b1.cb)("ok");
        let r4: [i64, bool] = (b2.cb)(false);
        let mut m1: [i64, string] = 1;
        let mut m2: [i64, bool] = 1;
        let (g1, g2) = f_mut([1]);
        (r1, r2, r3, r4, g1(&mut m1), g2(&mut m2))
    }"#,
    prints(r#"["hi", true, "ok", false, i64:0, i64:0]"#);
    FuseExpect::None
);

run!(
    live_arm_over_untyped_param_with_declared_helper_runs,
    r#"{
        let dbd = 'a: Number + Singleton |x: 'a| -> 'a x + x;
        let g = |x| { let a = select x { 0 => 10, v => v }; let d = dbd(x); a + d };
        g(3)
    }"#,
    is(Value::I64(9))
);

run!(
    layered_doubling_helpers_refuse_bad_swapped_comparison,
    r#"{
        let f0 = |x, y| x < y;
        let f1 = |x, y| f0(x, y) || f0(y, x);
        let f2 = |x, y| f1(x, y) || f1(y, x);
        f2(1, "a")
    }"#,
    refused("cannot order i64 against string");
    FuseExpect::None
);

run!(
    layered_doubling_helpers_refuse_unordered_sort,
    r#"{
        let f0 = |a| array::sort(a);
        let f1 = |a| array::concat(f0(a), f0(a));
        f1([|x: i64| x])
    }"#,
    refused("must be Ordered");
    FuseExpect::None
);

run!(
    layered_doubling_helpers_refuse_conflicting_field_uses,
    r#"{
        let f = |s| { let a = s.a; let b = s.a; (a + 1, str::len(b)) };
        f({a: 1})
    }"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    unrelated_never_cells_keep_distinct_upper_bounds,
    r#"{
        let f = |_| { let a = never(); let b = never(); let _ = (a + 1, str::len(b)); 42 };
        f(0)
    }"#,
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    layered_doubling_helpers_null_or_value_runs,
    r#"{
        let f0 = |s| select s { null as _ => null, v => v };
        let f1 = |s| { let a = f0(s); let b = f0(s); select a { null as _ => b, v => v } };
        let f2 = |s| { let a = f1(s); let b = f1(s); select a { null as _ => b, v => v } };
        let f3 = |s| { let a = f2(s); let b = f2(s); select a { null as _ => b, v => v } };
        (f3(42), f3(null))
    }"#,
    prints("[i64:42, null]")
);

#[tokio::test(flavor = "current_thread")]
async fn layered_doubling_helpers_and_many_calls_scale_without_blowup() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let depth = 15;
    let shapes: &[(&str, &str, &str, &str)] = &[
        (
            "x == y",
            "let f0 = |x, y| x == y;",
            "let f{i} = |x, y| f{p}(x, y) && f{p}(x, y);",
            "f{n}(1, 2)",
        ),
        (
            "x < y swapped",
            "let f0 = |x, y| x < y;",
            "let f{i} = |x, y| f{p}(x, y) || f{p}(y, x);",
            "f{n}(1, 2)",
        ),
        (
            "x == 1",
            "let f0 = |x| x == 1;",
            "let f{i} = |x| f{p}(x) && f{p}(x);",
            "f{n}(1)",
        ),
        ("s.a", "let f0 = |s| s.a;", "let f{i} = |s| f{p}(s) + f{p}(s);", "f{n}({a: 1})"),
        (
            "select literal",
            "let f0 = |x| select x { 0 => 1, n => n };",
            "let f{i} = |x| f{p}(x) + f{p}(x);",
            "f{n}(1)",
        ),
        (
            "max(x, y)",
            "let f0 = |x, y| max(x, y);",
            "let f{i} = |x, y| max(f{p}(x, y), f{p}(y, x));",
            "f{n}(1, 2)",
        ),
        (
            "array::map",
            "let f0 = |a| array::map(a, |x| x);",
            "let f{i} = |a| array::concat(f{p}(a), f{p}(a));",
            "f{n}([1])",
        ),
        (
            "array::sort",
            "let f0 = |a| array::sort(a);",
            "let f{i} = |a| array::concat(f{p}(a), f{p}(a));",
            "f{n}([1])",
        ),
        (
            "declared leaf",
            "let f0 = 'a: Number + Singleton |x: 'a| x + x;",
            "let f{i} = |x| f{p}(x) + f{p}(x);",
            "f{n}(1)",
        ),
        (
            "null or value",
            "let f0 = |s| select s { null as _ => null, v => v };",
            "let f{i} = |s| { let a = f{p}(s); let b = f{p}(s); select a { null as _ => b, v => v } };",
            "f{n}(1)",
        ),
    ];
    for (name, base, step, call) in shapes {
        let mut src = String::from("{\n");
        src.push_str(base);
        src.push('\n');
        for i in 1..=depth {
            let line =
                step.replace("{i}", &i.to_string()).replace("{p}", &(i - 1).to_string());
            src.push_str(&line);
            src.push('\n');
        }
        src.push_str(&call.replace("{n}", &depth.to_string()));
        src.push_str("\n}");
        let start = std::time::Instant::now();
        ctx.rt
            .check(Load::Text(ArcStr::from(src)), None)
            .await
            .map_err(|e| anyhow::anyhow!("shape {name} failed: {e:#}"))?;
        assert!(
            start.elapsed() < std::time::Duration::from_secs(5),
            "shape {name} at depth {depth} took {:?}",
            start.elapsed()
        );
    }

    // One untyped parameter passed to 600 helper calls stays linear.
    let calls = vec!["g(x)"; 600].join(", ");
    let fanout_src = format!("{{\nlet g = |x| x;\nlet f = |x| [{calls}];\nf(1)\n}}");
    let start = std::time::Instant::now();
    ctx.rt.check(Load::Text(ArcStr::from(fanout_src)), None).await?;
    assert!(
        start.elapsed() < std::time::Duration::from_secs(3),
        "600-call fanout check took {:?}",
        start.elapsed()
    );
    ctx.shutdown().await;
    Ok(())
}
