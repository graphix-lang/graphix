use graphix_package_core::{
    run,
    testing::{FuseExpect, prints, refused},
};

// A pending strip whose operand carries a callback or `&mut` feeding another
// binding blocks an earlier strip on that binding from paying prematurely.
run!(
    strip_waits_for_callback_write_inside_fn,
    r#"{
        let f = |c: bool| {
            let mut a = null;
            a <- [1];
            let v = a$;
            let cb = select c { true => |e| a <- e, false => null };
            let r = cb$;
            r(5);
            v
        };
        let out: Array<i64> = f(true);
        out
    }"#,
    refused("Array<i64> does not contain [i64, Array<i64>]");
    FuseExpect::None
);

run!(
    strip_waits_for_byref_mut_write_inside_fn,
    r#"{
        let f = |c: bool| {
            let mut a = null;
            a <- [1];
            let v = a$;
            let p = select c { true => &mut a, false => null };
            let r = p$;
            *r <- 5;
            v
        };
        let out: Array<i64> = f(true);
        out
    }"#,
    refused("Array<i64> does not contain [i64, Array<i64>]");
    FuseExpect::None
);

run!(
    optional_byref_mut_write_with_strip_accepted,
    r#"{
        let f = |c: bool| {
            let mut a = null;
            a <- [1];
            let v = a$;
            let p = select c { true => &mut a, false => null };
            let r = p$;
            *r <- 5;
            v
        };
        let mut a2 = null;
        a2 <- [1];
        let v2 = a2$;
        let p2 = select false { true => &mut a2, false => null };
        let r2 = p2$;
        *r2 <- 5;
        (f(false), v2)
    }"#,
    prints("[[i64:1], [i64:1]]");
    FuseExpect::None
);

run!(
    strip_waits_for_callback_write_of_a_parameter_inside_fn,
    r#"{
        let f = |x, c| {
            let mut a = null;
            a <- [x];
            let v = a$;
            let cb = select c { true => |e| a <- e, false => null };
            let r = cb$;
            r(x ~ 5);
            v
        };
        let v: Array<i64> = f(1, true);
        v[0]$ + 1
    }"#,
    refused("Array<i64> does not contain i64");
    FuseExpect::None
);

run!(
    strip_waits_for_callback_write_at_top_level_accepted,
    r#"{
        let mut a = null;
        a <- [1];
        let v = a$;
        let cb = select true { true => |e| a <- e, false => null };
        let r = cb$;
        r(5);
        select v { i64 as n => n, _ => never() }
    }"#,
    prints("i64:5")
);

run!(
    strip_waits_for_slice_select_callback_write_inside_fn,
    r#"{
        let f = |x| {
            let mut a = null;
            a <- [x];
            let v = a$;
            let _ = select [|e| a <- e] { [g, ..] => g(x ~ 5), _ => null };
            v
        };
        let v: Array<i64> = f(1);
        v[0]$ + 1
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_waits_for_slice_select_callback_write_at_top_level_accepted,
    r#"{
        let mut a = null;
        a <- [1];
        let v = a$;
        let _ = select [select true { true => |e| a <- e, false => null }] {
            [g, ..] => { let r = g$; r(5) },
            _ => null
        };
        select v { i64 as n => n, _ => never() }
    }"#,
    prints("i64:5")
);

// Two strips over the same callback or `&mut` do not form a false cycle.
run!(
    strip_same_callback_and_byref_twice_no_false_cycle,
    r#"{
        let f = |c: bool| {
            let mut a = 0;
            let cb = select c { true => |e| a <- e, false => null };
            let r1 = cb$;
            let r2 = cb$;
            let _ = r1(1);
            let _ = r2(2);
            a
        };
        let g = |c: bool| {
            let mut b = 0;
            let p = select c { true => &mut b, false => null };
            let p1 = p$;
            let p2 = p$;
            *p1 <- 3;
            *p2 <- 4;
            b
        };
        (f(false), g(false))
    }"#,
    prints("[i64:0, i64:0]");
    FuseExpect::None
);

// Generic functions containing `select` inside higher-order callbacks
// deduplicate their copied select templates and do not trigger false cycles.
run!(
    instance_select_in_array_map_and_fold_no_false_cycle,
    r#"{
        let f = |d: Array<i64>| array::map(d, |x| select x { 1 => (x, "a"), _ => (x, "s") });
        let g = |d: Array<i64>| array::fold(d, (0, 0), |acc, x| select acc {
            (0, s) => (x, s),
            (n, s) => (n, s + x)
        });
        let h = |x| select x { (a, _) => a, _ => 0 };
        let a = f([1, 2]);
        (a[0]$, a[1]$.1, g([2, 3]), h((7, "k")), h("z"))
    }"#,
    prints(r#"[[i64:1, "a"], "s", [i64:2, i64:3], i64:7, i64:0]"#)
);

run!(
    pending_strip_true_cycle_still_refused,
    r#"{
        let mut a = never();
        let mut b = never();
        a <- b$;
        b <- a$;
        a
    }"#,
    refused("type inference cycle: each of these waits for the type of another (4:14, 5:14); annotate a binding one of them reads");
    FuseExpect::None
);

// A typed read passed to a generic function prefers the explicit upper demand
// above the call's result over a sibling argument's type, falling back to the
// sibling only when nothing above demands a type (as in unannotated
// `opt::or_default`).
run!(
    typed_read_in_generic_call_uses_result_annotation_over_sibling,
    r#"{
        type Row = { n: string, tag: [string, null] };
        let s = """{"n": "b", "tag": "x"}""";
        let rows: Array<Row> = array::push([{ n: "a", tag: null }], json::read(s)$);
        let nums: Array<[i64, f64]> = array::push([0], str::parse("1.5")$);
        let arr: Array<i64> = opt::or_default(json::read("""[1, 2]""")$, []);
        let f = |x: 'a, y: 'a| -> 'a y;
        let parsed: [i64, f64] = f(1, str::parse("1.5")$);
        let unann_opt = opt::or_default(str::parse("5")$, 0);
        (rows, nums, arr, parsed, unann_opt)
    }"#,
    prints(
        r#"[[[["n", "a"], ["tag", null]], [["n", "b"], ["tag", "x"]]], [i64:0, f64:1.5], [i64:1, i64:2], f64:1.5, i64:5]"#
    )
);

// A generic function called through functions the program writes asks of a
// read what it asks called directly: the result's annotation, whatever the
// argument beside it is.
run!(
    typed_read_through_wrappers_uses_result_annotation,
    r#"{
        let j = r"[1, null]";
        let w = |x, y| opt::or_default(x, y);
        let w2 = |x, y| w(x, y);
        let three = |x, y, z| { let u = z + 1; opt::or_default(x, y) };
        let make = |k| |x, y| opt::or_default(x, y);
        let made = make(0);
        let s = {f: |x, y| opt::or_default(x, y)};
        let rec again = |n, x, y| select n { 0 => opt::or_default(x, y), n => again(n - 1, x, y) };
        let load = |s, d| w(json::read(s)$, d);
        let fold = |x, y| array::fold([x, y], [], |a, e| array::concat(a, e));
        let push = |x, y| array::push(x, y);
        let a: Array<[i64, null]> = w(json::read(j)$, [1]);
        let b: Array<[i64, null]> = w2(json::read(j)$, [1]);
        let c: Array<[i64, null]> = three(json::read(j)$, [1], 2);
        let d: Array<[i64, null]> = made(json::read(j)$, [1]);
        let e: Array<[i64, null]> = s.f(json::read(j)$, [1]);
        let f: Array<[i64, null]> = again(2, json::read(j)$, [1]);
        let g: Array<[i64, null]> = load(j, [1]);
        let h: Array<[i64, null]> = fold(json::read(j)$, [1]);
        let i: Array<[i64, null]> = push(json::read(j)$, 1);
        let k: [i64, string] = w2(str::parse("a")$, 1);
        let l: Array<[i64, null]> = w2(pack::read(pack::write_bytes([1, null])$)$, [1]);
        (a, b, c, d, e, f, g, h, i, k, l)
    }"#,
    prints(
        r#"[[i64:1, null], [i64:1, null], [i64:1, null], [i64:1, null], [i64:1, null], [i64:1, null], [i64:1, null], [i64:1, null, i64:1], [i64:1, null, i64:1], "a", [i64:1, null]]"#
    )
);

// A read asked for by two variables, one of which may itself be the null the
// other one allows, is asked for as one flat union.
run!(
    typed_read_asked_through_nested_options,
    r#"{
        let w = |x, y| opt::or_default([x, opt::or_default(x, y)][0]$, y);
        let r: Array<[i64, null]> = w(json::read(r"[1, null]")$, [1]);
        r
    }"#,
    prints("[i64:1, null]")
);

// A read asked for as `['a, null]` and as `'a`, with only the argument beside
// it to say what `'a` is, is an `'a`: never the wider of the two.
run!(
    typed_read_asked_twice_by_one_variable,
    r#"{
        let f = |x, y: ['a, null]| -> 'a opt::or_default(select true { true => x, false => y }, x);
        let w = |x, y| f(x, y);
        let r = w(json::read(r"[2]")$, [1]);
        (f(json::read(r"[3]")$, [1]), r)
    }"#,
    prints("[[i64:3], [i64:2]]")
);

// A read given to a generic call and to an annotated place is what the place
// asks: the argument beside it in the call decides nothing while something
// else is asked. Where nothing else is, it does.
run!(
    typed_read_asked_by_a_place_and_beside_an_argument,
    r#"{
        let a = json::read(r"[2]")$;
        let used = opt::or_default(a, [null]);
        let r: Array<[i64, null]> = a;
        let f = |x, y| { let u = opt::or_default(y, x); (y, u) };
        let g: (Array<[i64, null]>, Any) = f([null], json::read(r"[3]")$);
        let b = str::parse("2")$;
        let sum = opt::or_default(b, 1) + 1;
        let whole: [i64, f64, null] = b;
        let c = json::read(r"[4]")$;
        let d = opt::or_default(c, [1]);
        (r, used, g, whole, sum, d)
    }"#,
    prints("[[i64:2], [i64:2], [[i64:3], [i64:3]], i64:2, i64:3, [i64:4]]")
);

// A read asked for as a record of two variables takes each field from what is
// asked of its variable: one from the annotation, the other from its argument.
run!(
    typed_read_of_a_record_asks_each_variable,
    r##"{
        let j = r#"{"a": [1, null], "b": 2}"#;
        let first = |x: {a: 'a, b: 'b}, y: 'a, z: 'b| -> 'a select true { true => x.a, false => y };
        let or = |x: ['c, null], d: 'c| -> 'c opt::or_default(x, d);
        let w = |x, y, z| first(x, y, z);
        let nested = |x, y, z| first(or(x, {a: y, b: z}), y, z);
        let r: Array<[i64, null]> = w(json::read(j)$, [1], 2);
        let s: Array<[i64, null]> = nested(json::read(j)$, [1], 2);
        let v = json::read(r#"{"a": [1], "b": null}"#)$;
        let q: Array<i64> = first(v, [1], 2);
        let t: {a: Array<i64>, b: [i64, null]} = v;
        (r, s, q, t)
    }"##,
    prints(r#"[[i64:1, null], [i64:1, null], [i64:1], [["a", [i64:1]], ["b", null]]]"#)
);

// A read asked for as a union by a place and as an array by a generic call is
// the one member of the union the call takes, whole: not the array of what the
// call's other argument holds.
run!(
    typed_read_asked_as_a_union_and_as_an_array_is_the_member,
    r#"{
        let v = json::read(r"[1, null]")$;
        let c: [Array<[i64, null]>, null] = v;
        let w = |v| array::concat([2], v);
        let x = json::read(r"[3, null]")$;
        let d: [Array<[i64, null]>, null] = x;
        let mut cache: [Array<i64>, null] = null;
        let rows = json::read(r"[4, 5]")$;
        cache <- rows;
        (array::concat([1], v), w(x), array::len(rows))
    }"#,
    prints("[[i64:1, i64:1, null], [i64:2, i64:3, null], i64:2]")
);

// A union with an open member says of a read beside nothing else that it is not
// known, never that it is the member that is.
run!(
    typed_read_asked_as_an_open_option_is_refused,
    r#"opt::is_some(json::read(r"[1, null]")$)"#,
    refused("the type [null, _] must be fully known here");
    FuseExpect::None
);

run!(
    typed_read_asked_as_an_open_variant_is_refused,
    r#"{
        let f = |x: [`A('a), `B]| select x { `B => 0, `A(a) => 1 };
        f(str::parse("`A(2)")$)
    }"#,
    refused("the type [`A(_), `B] must be fully known here");
    FuseExpect::None
);

// A read's type goes to the one member of a parameter's union that has room for
// it before that member is fixed without it: as a read annotated in place does.
run!(
    typed_read_goes_to_the_open_member_of_a_union,
    r#"{
        let either = |x: ['a, 'b], y: 'a| -> ['a, 'b] x;
        let boxed = |x: ['a, Array<'b>], y: 'a| -> ['a, Array<'b>] x;
        let v = json::read("1")$;
        let r: Any = either(v, null);
        let s: string = v;
        let x = str::parse("3")$;
        let t: Any = either(x, 1);
        let u: [f64, null] = x;
        let y = json::read(r"[4]")$;
        let z: Any = boxed(y, 1);
        let q: Array<f64> = y;
        (r, s, t, u, z, q)
    }"#,
    prints(r#"["1", "1", f64:3., f64:3., [f64:4.], [f64:4.]]"#)
);

// What a direct call refuses of the annotation, a call through a wrapper does.
run!(
    typed_read_through_wrapper_refuses_an_untagged_annotation,
    r#"{
        let w = |x, y| opt::or_default(x, y);
        let r: [i64, string] = w(json::read("1")$, 1);
        r
    }"#,
    refused("JsonData refuses [i64, null, string]");
    FuseExpect::None
);

run!(
    typed_read_unannotated_generic_sibling_refused,
    r#"{
        let f = |x: 'a, y: 'a| -> 'a y;
        f(1, str::parse("1.5")$)
    }"#,
    refused("annotate where its result goes");
    FuseExpect::None
);

run!(
    typed_read_in_or_default_with_declared_var_and_implied_upper_bound,
    r#"{
        let f = 'a: [i64, f64] + Concrete + NoError |s: string, d: 'a| -> 'a {
            let r = opt::or_default(str::parse(s)$, d);
            let _: [i64, f64] = r;
            r
        };
        let g = 'a: Number + Singleton + Concrete + NoError |s: string, d: 'a| -> 'a {
            let r = opt::or_default(str::parse(s)$, d);
            let _: Number = r;
            r
        };
        (f("5", 0), g("7", 0))
    }"#,
    prints("[i64:5, i64:7]");
    FuseExpect::None
);

// Struct updates keep small unions of correlated records exact, and collapse
// past the threshold so chains over many field variants stay linear.
run!(
    struct_with_correlated_variants_stay_exact,
    r#"{
        type State = [{ k: `A, v: i64, n: i64 }, { k: `B, v: string, n: i64 }];
        let mut st: State = { k: `A, v: 1, n: 0 };
        let tick = never();
        st <- tick ~ { st with n: st.n + 1 };
        select st {
            { k: `A, v, n } => (v + n, "a"),
            { k: `B, v, n } => (n, v)
        }
    }"#,
    prints(r#"[i64:1, "a"]"#)
);

// An update applies in each member of a union, so its result has a member for
// each and not one record that joins them, however many members and updates.
run!(
    update_of_a_select_over_updates_keeps_three_records_apart,
    r#"{
        type Msg = [
            {k: `A, v: i64, err: [string, null], n: i64},
            {k: `B, v: string, err: [string, null], n: i64},
            {k: `C, v: bool, err: [string, null], n: i64}
        ];
        let step = |m: Msg, ok: bool| -> Msg {
            let a = select ok { true => {m with err: null}, false => {m with err: "bad"} };
            {a with n: a.n + 1}
        };
        [step({k: `B, v: "x", err: null, n: 0}, false), step({k: `A, v: 1, err: "e", n: 4}, true)]
    }"#,
    prints(
        r#"[[["err", "bad"], ["k", "B"], ["n", i64:1], ["v", "x"]], [["err", null], ["k", "A"], ["n", i64:5], ["v", i64:1]]]"#
    )
);

run!(
    update_over_five_literal_records_keeps_them_apart,
    r#"{
        type Msg = [
            {k: `A, v: i64, n: i64}, {k: `B, v: string, n: i64}, {k: `C, v: bool, n: i64},
            {k: `D, v: f64, n: i64}, {k: `E, v: null, n: i64}
        ];
        let xs = [
            {k: `A, v: 1, n: 0}, {k: `B, v: "s", n: 0}, {k: `C, v: true, n: 0},
            {k: `D, v: 1.5, n: 0}, {k: `E, v: null, n: 0}
        ];
        let ys: Array<Msg> = array::map(xs, |m| {m with n: m.n + 1});
        array::map(ys, |y| select y { {k: `B, v, n} => "[v] [n]", {n, ..} => "[n]" })
    }"#,
    prints(r#"["1", "s 1", "1", "1", "1"]"#)
);

/// `kinds` records that differ in `k` and `v`, updated `updates` times in a row,
/// over a parameter, a select and an array: each kind keeps its own `v`, and a
/// result that leaves the last kind out is refused.
#[tokio::test(flavor = "current_thread")]
async fn updates_keep_records_apart_at_any_count() -> anyhow::Result<()> {
    use arcstr::ArcStr;
    use compact_str::{CompactString, format_compact};
    use graphix_package_core::testing::init;
    const VALUES: [(&str, &str); 3] =
        [("i64", "1"), ("string", "\"s\""), ("null", "null")];
    let list = |n: usize, f: &dyn Fn(usize) -> CompactString| -> String {
        (0..n).map(f).collect::<Vec<_>>().join(", ")
    };
    let union = |n: usize| {
        list(n, &|i| {
            let v = VALUES[i % 3].0;
            format_compact!("{{k: `K{i}, v: {v}, err: [string, null], n: i64}}")
        })
    };
    let literal = |i: usize| {
        let v = VALUES[i % 3].1;
        format_compact!("{{k: `K{i}, v: {v}, err: null, n: 0}}")
    };
    let (tx, _rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    for kinds in [3, 5, 33, 40] {
        let declared = union(kinds);
        let literals = list(kinds, &literal);
        let arms = list(kinds, &|i| match i + 1 == kinds {
            true => format_compact!("_ => {}", literal(i)),
            false => format_compact!("{i} => {}", literal(i)),
        });
        for updates in [1, 2, 5] {
            let body: String = (0..updates)
                .map(|u| {
                    let m = format_compact!("m{u}");
                    let v = match u % 2 {
                        0 => format_compact!(
                            "select ok {{ true => {{{m} with err: null}}, false => {{{m} with err: \"bad\"}} }}"
                        ),
                        _ => format_compact!("{{{m} with n: {m}.n + 1}}"),
                    };
                    format_compact!("let m{} = {v}; ", u + 1)
                })
                .collect();
            for (complete, result) in [(true, union(kinds)), (false, union(kinds - 1))] {
                for code in [
                    format!(
                        "{{ let f = |m0: [{declared}], ok: bool| -> [{result}] {{ {body} m{updates} }}; \
                         f({}, true) }}",
                        literal(0)
                    ),
                    format!(
                        "{{ let i = 1; let ok = true; let m0 = select i {{ {arms} }}; {body} \
                         let r: [{result}] = m{updates}; r }}"
                    ),
                    format!(
                        "{{ let ok = true; let r: Array<[{result}]> = \
                         array::map([{literals}], |m0| {{ {body} m{updates} }}); r }}"
                    ),
                ] {
                    let checked = ctx.rt.compile(ArcStr::from(code.as_str())).await;
                    match checked {
                        Ok(_) if complete => (),
                        Err(e) if !complete => {
                            let e = format_compact!("{e:?}");
                            assert!(e.contains("does not contain"), "{e}\n{code}")
                        }
                        Ok(_) => panic!("accepted without its last kind: {code}"),
                        Err(e) => {
                            panic!("{kinds} kinds, {updates} updates: {e:?}\n{code}")
                        }
                    }
                }
            }
        }
    }
    ctx.shutdown().await;
    Ok(())
}

/// Updates of one record make each of forty kinds, or any of them the first,
/// and another update counts: each is accepted whichever is written first.
#[tokio::test(flavor = "current_thread")]
async fn an_update_elsewhere_joins_no_records() -> anyhow::Result<()> {
    use arcstr::ArcStr;
    use compact_str::format_compact;
    use graphix_package_core::testing::init;
    let (tx, _rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let kinds = (0..40)
        .map(|i| {
            let v = ["i64", "string", "null"][i % 3];
            format_compact!("{{k: `K{i}, v: {v}, n: i64}}")
        })
        .collect::<Vec<_>>()
        .join(", ");
    let reset = "let reset = |m: Msg| -> Msg {m with k: `K0, v: 1};";
    let bump = "let bump = |m: Msg| -> Msg {m with n: m.n + 1};";
    let set = (0..40)
        .map(|i| {
            let v = ["1", "\"s\"", "null"][i % 3];
            format_compact!(
                "let set{i} = |n: i64| -> Msg {{base with k: `K{i}, v: {v}, n}};"
            )
        })
        .collect::<Vec<_>>()
        .join(" ");
    let set = format_compact!("let base = {{k: `K0, v: 1, n: 0}}; {set}");
    let reset = (reset, "reset({k: `K1, v: \"s\", n: 0})");
    let set = (set.as_str(), "set1(1)");
    for ((make, made), first) in
        [(reset, true), (reset, false), (set, true), (set, false)]
    {
        let (a, b) = if first { (make, bump) } else { (bump, make) };
        let code = format!("{{ type Msg = [{kinds}]; {a} {b} bump({made}) }}");
        ctx.rt.compile(ArcStr::from(code.as_str())).await?;
    }
    ctx.shutdown().await;
    Ok(())
}

run!(
    alias_into_ctor_union_and_nested_aliases,
    r#"{
        type L<'a> = Array<'a>;
        type St<'a> = [Option<'a>, `Loading];
        type Opt<'a> = ['a, null];
        type U<'a> = [Opt<'a>, `X];
        let len_or = 'c: Collection, 'e: Any |x: ['c<'e>, null]| -> i64
            select x { null as _ => 0, c => Collection::len(c) };
        let len_res = 'c: Collection, 'e: Any |x: ['c<'e>, Error<`E>]| -> i64
            select x { error as _ => 0, c => Collection::len(c) };
        let get = 'c: Collection, 'e: Any |x: St<'c<'e>>, y: 'c<'e>| -> 'c<'e>
            select x { null as _ => y, `Loading => y, c => c };
        let coll = 'c: Collection, 'e: Any |x: 'c<'e>, y: 'c<'e>| -> 'c<'e> y;
        let o: Option<Array<i64>> = [1];
        let ol: Option<L<i64>> = [1, 2];
        let res: Result<Array<i64>, `E> = [1];
        let st: St<Array<i64>> = [1];
        let stl: St<L<i64>> = [1, 2, 3];
        let mut v1: U<'q> = 1;
        v1 <- coll([], []);
        (len_or(o), len_or(ol), len_res(res), get(st, [2]), Collection::len(get(stl, [2])), v1)
    }"#,
    prints("[i64:1, i64:2, i64:1, [i64:1], i64:3, i64:1]")
);

run!(
    alias_into_ctor_union_incompatible_element_refused_control,
    r#"{
        let f = 'c: Collection, 'e: Any |x: ['c<'e>, null]| 1;
        let v: Option<string> = never();
        f(v)
    }"#,
    refused("does not contain Option<string>");
    FuseExpect::None
);

run!(
    strip_of_generic_nullable_result_inside_untyped_fn,
    r#"{
        let f = |a, b| opt::or(a, b)$;
        let g = |xs| array::map(xs, |x| opt::filter(x, |v| v > 0)$);
        let h = |cfg, dflt| { let port = opt::or(cfg, dflt)$; port + 1 };
        (f(1, 2), g([1]), h(2, 3))
    }"#,
    prints("[i64:1, [i64:1], i64:3]")
);

run!(
    declared_any_bound_on_called_fn_not_demand_for_typed_read,
    r#"{
        let f = 'a: Any |x: ['a, null], y: 'a| -> 'a y;
        f("a", str::parse("\"b\"")$)
    }"#,
    refused("annotate where its result goes");
    FuseExpect::None
);

run!(
    declared_number_bound_on_called_fn_not_demand_for_typed_read,
    r#"{
        let f = 'a: Number |x: ['a, null], y: 'a| -> 'a y;
        f(1, str::parse("2")$)
    }"#,
    refused("annotate where its result goes");
    FuseExpect::None
);

run!(
    declared_any_bound_with_annotated_result_or_default_accepted,
    r#"{
        let f = 'a: Any |x: ['a, null], y: 'a| -> 'a y;
        let my_or = 'a: Any |x: ['a, null], d: 'a| -> 'a select x { null => d, v => v };
        let r: string = f("a", str::parse("b")$);
        (r, my_or(str::parse("5")$, 0))
    }"#,
    prints(r#"["b", i64:5]"#)
);

run!(
    struct_update_over_decided_union_of_five_records_stays_exact,
    r#"{
        type Msg = [
            { k: `A, v: i64, n: i64 },
            { k: `B, v: string, n: i64 },
            { k: `C, v: bool, n: i64 },
            { k: `D, v: f64, n: i64 },
            { k: `E, v: null, n: i64 }
        ];
        let bump = |m: Msg| -> Msg { m with n: m.n + 1 };
        let bump2 = |m: Msg| -> Msg {
            let m1 = { m with n: m.n + 1 };
            { m1 with n: m1.n + 1 }
        };
        let r1 = bump({ k: `B, v: "x", n: 0 });
        let r2 = bump2({ k: `A, v: 3, n: 1 });
        let xs: Array<Msg> = [{ k: `A, v: 2, n: 1 }, { k: `B, v: "hi", n: 3 }];
        let ys: Array<Msg> = array::map(xs, |m| { m with n: m.n + 1 });
        let mut s: Msg = { k: `A, v: 4, n: 0 };
        s <- never() ~ { s with n: 1 };
        let tag = select r1 {
            { k: `A, v, n } => v + n,
            { k: `B, v, n } => str::len(v) + n,
            { k: `C, v, n } => n,
            { k: `D, v, n } => n,
            { k: `E, v, n } => n
        };
        (tag, r2.n, array::len(ys), s.n)
    }"#,
    prints("[i64:2, i64:3, i64:2, i64:0]")
);

run!(
    select_of_generic_result_over_captured_arm_binds,
    r#"{
        let f = |cur, prev| select (cur, prev) {
            (0, _) => 0,
            (n, p) => select opt::or(p, n) { null as _ => 0, v => v }
        };
        let p: [i64, null] = null;
        let q: [i64, null] = 9;
        (f(4, p), f(4, q), f(0, q))
    }"#,
    prints("[i64:4, i64:9, i64:0]")
);

run!(
    select_of_generic_result_keeps_its_types_in_the_instance,
    r#"{
        let none: [string, null] = null;
        let f = |x, z| select (x, z) {
            (0, _) => "z",
            (n, _) => select opt::or(none, n) { null as _ => "n", v => v }
        };
        let r: string = f(4, "s");
        r
    }"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    state_rotated_through_a_select_widens_every_slot,
    r#"{
        let ev = 1;
        let mut st = (0, 1, null);
        st <- select (ev, ev ~ st) { (n, (a, b, c)) => (c, a, b) };
        let t: ([i64, null], [i64, null], [i64, null]) = st;
        array::group(t, |n, _| n == 2)
    }"#,
    prints("[[i64:0, i64:1, null], [null, i64:0, i64:1]]")
);

run!(
    shift_register_fold_widens_every_slot,
    r#"array::fold([1, 2], (null, null, 0), |st, x| select (x, st) {
        (n, (u, v, w)) => (v, n, opt::or_default(u, n))
    }).2 + 1"#,
    prints("i64:3")
);

run!(
    instance_strips_what_its_definition_decided,
    r#"{
        let f = |a, b| opt::or(a, b)?;
        let mut heard = never();
        catch(e) heard <- select e.0.error { `NullError(s) => s };
        let kept = f(error(`E), null);
        let raised = f(null, null);
        (select kept { error as e => e.0 }, heard)
    }"#,
    prints(r#"["E", "opt::or(a, b)"]"#)
);

run!(
    strips_of_values_a_definition_passes_on,
    r#"{
        let returned = |x: [i64, null]| { let y = x; (y$, y) };
        let chained = |a| {
            let t = select a { null as _ => 2, v => v };
            let r = opt::or(t, null);
            r$
        };
        let g = |a| opt::or(a, null);
        let twice = |a| g(g(a))$;
        let each = |xs: Array<[i64, null]>| array::map(xs, |x| (x, x$));
        (returned(3), chained(4), twice(5) + 1, each([7]))
    }"#,
    prints("[[i64:3, i64:3], i64:4, i64:6, [[i64:7, i64:7]]]")
);

run!(
    strip_of_a_parameter_beside_null_refused,
    r#"{
        let f = |x, k| (select k { true => x, false => null })$;
        f(1, true)
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_of_a_variable_that_holds_the_null_refused,
    r#"{
        let f = |xs| array::fold(xs, null, |acc, x| select acc { null as _ => x, v => v })$;
        f([1, 2])
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_of_a_variable_that_holds_the_error_refused,
    r#"{
        let two = |x: 'a, y: 'a| -> 'a x;
        let f = |a, k: bool| (select k { true => two(a, error(`X)), false => error(`Q) })$;
        f(1, true)
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_in_a_function_put_beside_a_parameter_refused,
    r#"{
        let f = |a: [i64, null], p| {
            let h = {g: |y| y$};
            h.g(a);
            [h, p][0]$.g("s")
        };
        f(1, {g: |x| x})
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_of_an_escaping_parameter_refused,
    r#"{
        let f = |a: [i64, null]| { let s = {h: |x| x$}; (s.h(a), s) };
        f(1).0
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_of_an_untyped_parameters_field_refused,
    r#"{
        let f = |r| r.age$;
        f({age: 1})
    }"#,
    refused("the type of the operand of ? or $ is not known here");
    FuseExpect::None
);

run!(
    strip_of_an_optional_function_leaves_its_parameter_open,
    r#"{
        let c = true;
        let g = select c { true => |v| [v], false => null };
        let n: [i64, null] = null;
        let r = g$(1);
        let s = g$(n);
        (r, s)
    }"#,
    prints("[[i64:1], [null]]")
);

run!(
    strip_of_an_optional_reference_leaves_its_referent_open,
    r#"{
        let c = true;
        let mut last = null;
        let r = select c { true => &mut last, false => null };
        let q = r$;
        *q <- 5;
        array::group(last, |n, _| n == 2)
    }"#,
    prints("[null, i64:5]");
    FuseExpect::None
);

run!(
    strip_over_a_select_each_call_decides,
    r#"{
        let last = |st, x| opt::or(select (st, x) { ((a, b), n) => b }, x)$;
        let first = |p, y: [i64, null]| opt::or(select (p, y) { (0, _) => 1, (n, v) => n }, y)$;
        (last((1, null), 2), last((1, "s"), "t"), first(3, null) + 1)
    }"#,
    prints(r#"[i64:2, "s", i64:4]"#)
);

run!(
    strip_beside_a_strip_of_another_parameter,
    r#"{
        let f = |k: bool, a, b| (select k {
            true => opt::or(b, null),
            false => opt::or(a, null)$
        })$;
        let g = |k: bool, a, b| (select k {
            true => opt::or(a, null)$,
            false => opt::or(b, null)
        })$;
        (f(true, "a", "b"), f(false, 1, 2), g(true, 3, 4), g(false, "c", "d"))
    }"#,
    prints(r#"["b", i64:1, i64:3, "d"]"#)
);

run!(
    value_a_strip_leaves_reaches_a_select_and_a_strip,
    r#"{
        let or_error = |x: 'a, k: bool| -> ['a, Error<`R>] select k {
            true => x,
            false => error(`R)
        };
        let f = |a, k: bool| {
            let t = opt::or(a, null)$;
            select or_error(t, k) { error as _ => 0, v => v }
        };
        let g = |a| {
            let t = opt::or(a, null)$;
            opt::or(t, null)$
        };
        (f("s", true), f(1, false) + 1, g("t"), g(2) + 1)
    }"#,
    prints(r#"["s", i64:1, "t", i64:3]"#)
);

run!(
    value_a_strip_leaves_keeps_its_type_in_the_instance,
    r#"{
        let g = |a| {
            let t = opt::or(a, null)$;
            opt::or(t, null)$
        };
        let r: string = g(1);
        r
    }"#,
    refused("string does not contain i64");
    FuseExpect::None
);

// What a reference refers to does not choose an arm that tests for another
// kind, or for an element's presence, so the selects of two calls that write
// one variable do not wait for each other.
run!(
    optional_writable_references_to_one_variable,
    r#"{
        let set = |#out = null, v| select out { null as _ => v, w => { *w <- v; v } };
        let wrap = |#o = null, v| set(#out: o, v);
        let pair = |#out = null, v| select (out, v) {
            (null, x) => x,
            (w, x) => { *w <- x; x }
        };
        let field = |s, v| select s { {o: null, ..} => v, {o: w, ..} => { *w <- v; v } };
        let first = |a, v| select a { [] => v, [w, ..] => { *w <- v; v } };
        let mut n = 0;
        let mut m = 0;
        let mut p = 0;
        let mut q = 0;
        let mut r = 0;
        let a = (set(#out: &mut n, 1), set(#out: &mut n, 2), set(9), set(#out: &mut n, 3));
        let b = (wrap(#o: &mut m, 4), wrap(#o: &mut m, 5));
        let c = (pair(#out: &mut p, 6), pair(#out: &mut p, 7));
        let d = (field({o: &mut q, z: 0}, 8), field({o: &mut q, z: 0}, 9));
        let e = (first([&mut r], 10), first([&mut r], 11));
        (
            (a, b, c, d, e),
            array::group(n, |k, _| k == 4),
            array::group(m, |k, _| k == 3),
            array::group(p, |k, _| k == 3),
            array::group(q, |k, _| k == 3),
            array::group(r, |k, _| k == 3)
        )
    }"#,
    prints(
        "[[[i64:1, i64:2, i64:9, i64:3], [i64:4, i64:5], [i64:6, i64:7], \
         [i64:8, i64:9], [i64:10, i64:11]], [i64:0, i64:1, i64:2, i64:3], \
         [i64:0, i64:4, i64:5], [i64:0, i64:6, i64:7], [i64:0, i64:8, i64:9], \
         [i64:0, i64:10, i64:11]]"
    );
    FuseExpect::None
);

// A name over the reference leaves the variable open, so it takes what every
// call and every arm writes.
run!(
    optional_writable_references_widen_one_variable,
    r#"{
        let set = |#out = null, v| select out { null as _ => v, w => { *w <- v; v } };
        let first = |a, v| select a { [] => v, [w, ..] => { *w <- v; v } };
        let mut n = null;
        set(#out: &mut n, 1);
        set(#out: &mut n, "s");
        let mut m = null;
        first([&mut m], 2);
        first([&mut m], "t");
        let mut p = null;
        let c = true;
        let o = select c { true => &mut p, false => null };
        select o { null as _ => never(), w => *w <- 3 };
        select o { null as _ => never(), w => *w <- "u" };
        (
            array::group(n, |k, _| k == 3),
            array::group(m, |k, _| k == 3),
            array::group(p, |k, _| k == 3)
        )
    }"#,
    prints(r#"[[null, i64:1, "s"], [null, i64:2, "t"], [null, i64:3, "u"]]"#);
    FuseExpect::None
);

run!(
    optional_writable_references_widen_one_variable_refused,
    r#"{
        let set = |#out = null, v| select out { null as _ => v, w => { *w <- v; v } };
        let mut n = null;
        set(#out: &mut n, 1);
        set(#out: &mut n, "s");
        let r: [i64, null] = n;
        r
    }"#,
    refused("[i64, null] does not contain string");
    FuseExpect::None
);

// A select waits only for what its arms look into: the variable's own value
// beside its reference is named, and what another call writes to it is no
// reason to wait.
run!(
    value_of_the_variable_beside_its_optional_reference,
    r#"{
        let add = |#out = null, v| select (out, v) {
            (null, _) => 0,
            (w, x) => { *w <- once(x) + 1; 1 }
        };
        let wrap = |#o = null, v| add(#out: o, v);
        let mut n = 1;
        let a = wrap(#o: &mut n, n);
        let b = add(#out: &mut n, n);
        (a, b, wrap(5), array::group(n, |k, _| k == 3))
    }"#,
    prints("[i64:1, i64:1, i64:0, [i64:1, i64:2, i64:2]]");
    FuseExpect::Jit
);

// An arm that tests what the reference refers to waits for it, and nothing
// the arm writes can then widen it.
run!(
    tested_writable_references_to_one_variable,
    r#"{
        let set = |#out = null, v| select out {
            null as _ => v,
            &mut i64 as w => { *w <- v; v }
        };
        let first = |a, v| select a {
            [] => v,
            Array<&mut i64> as [w, ..] => { *w <- v; v }
        };
        let mut n = 0;
        let mut m = 0;
        let a = (set(#out: &mut n, 1), set(#out: &mut n, 2));
        let b = (first([&mut m], 3), first([&mut m], 4));
        (a, b, array::group(n, |k, _| k == 3), array::group(m, |k, _| k == 3))
    }"#,
    prints(
        "[[i64:1, i64:2], [i64:3, i64:4], [i64:0, i64:1, i64:2], \
         [i64:0, i64:3, i64:4]]"
    );
    FuseExpect::None
);

run!(
    tested_writable_reference_beside_another_type_refused,
    r#"{
        let set = |#out = null, v| select out {
            null as _ => v,
            &mut i64 as w => { *w <- v; v }
        };
        let set_any = |#out = null, v| select out { null as _ => v, w => { *w <- v; v } };
        let mut n = 0;
        set(#out: &mut n, 1);
        set_any(#out: &mut n, "s")
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// An arm that takes nothing of a member looks into no part of it, whatever
// keeps the arm out and whatever the parts are written in: the literal beside
// the reference is not asked of the variable, which takes what is written.
run!(
    arms_of_another_kind_look_into_no_part_of_the_product,
    r#"{
        type W<'a> = Abstract<'a>;
        let tuple = |s| select s { (null, 0) => 0, (w, k) => { *w <- "a"; 1 } };
        let record = |s| select s { {o: null, k: 0} => 0, {o: w, k} => { *w <- "b"; 1 } };
        let either = |s| select s { (null | true, 0) => 0, (w, k) => { *w <- "c"; 1 } };
        let slice = |s| select s { ([], 0) => 0, (w, k) => { *w <- "d"; 1 } };
        let tag = |s| select s { `P(`A, 0) => 0, `P(w, k) => { *w <- "e"; 1 } };
        let inner = |s| select s { ({a: _}, 0) => 0, (W(_), 0) => 0, (w, k) => { *w <- "f"; 1 } };
        let mut n = 0;
        let mut m = 1;
        let mut p = 2;
        let mut q = 3;
        let mut r = 4;
        let mut u = 5;
        let t = (
            tuple((&mut n, n)),
            record({o: &mut m, k: m}),
            either((&mut p, p)),
            slice((&mut q, q)),
            tag(`P(&mut r, r)),
            inner((&mut u, u))
        );
        let two = |v| array::group(v, |k, _| k == 2);
        (t, two(n), two(m), two(p), two(q), two(r), two(u))
    }"#,
    prints(
        r#"[[i64:1, i64:1, i64:1, i64:1, i64:1, i64:1], [i64:0, "a"], [i64:1, "b"], [i64:2, "c"], [i64:3, "d"], [i64:4, "e"], [i64:5, "f"]]"#
    );
    FuseExpect::None
);

// An arm that may take the member does ask its literal of the variable, so
// the variable is fixed before the arm that writes it.
run!(
    arm_that_may_take_the_product_looks_into_its_parts_refused,
    r#"{
        let f = |s| select s { {o: _, k: 0} => 0, {o: w, k} => { *w <- "a"; 1 } };
        let mut n = 0;
        f({o: &mut n, k: n})
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// A union that a call gives, written out or by a name, is each of its members
// flowing on: a write through the reference in it reaches the reference's target.
run!(
    write_through_a_reference_a_callback_handed_back_reaches_its_target,
    r#"{
        type Maybe<'a> = [null, 'a];
        let named = |x: ['a, null], f: fn('a) -> 'b| -> Maybe<'b> select x { null => null, v => f(v) };
        let map = |ev| {
            let mut st = `Menu;
            st <- ev ~ `Edit;
            let view = select st { `Menu => 1, `Edti => 2, _ => 3 };
            let r = opt::map(1, |x| &mut st)$;
            *r <- ev ~ `Edti;
            (st, array::group(view, |n, _| n == 3))
        };
        let flat_map = |ev| {
            let mut st = `Menu;
            st <- ev ~ `Edit;
            let view = select st { `Menu => 1, `Edti => 2, _ => 3 };
            let r = opt::flat_map(1, |x| &mut st)$;
            *r <- ev ~ `Edti;
            (st, array::group(view, |n, _| n == 3))
        };
        let find_map = |ev| {
            let mut st = `Menu;
            st <- ev ~ `Edit;
            let view = select st { `Menu => 1, `Edti => 2, _ => 3 };
            let r = array::find_map([1], |x| &mut st)$;
            *r <- ev ~ `Edti;
            (st, array::group(view, |n, _| n == 3))
        };
        let by_name = |ev| {
            let mut st = `Menu;
            st <- ev ~ `Edit;
            let view = select st { `Menu => 1, `Edti => 2, _ => 3 };
            let r = named(1, |x| &mut st)$;
            *r <- ev ~ `Edti;
            (st, array::group(view, |n, _| n == 3))
        };
        (map(1), flat_map(1), find_map(1), by_name(1))
    }"#,
    prints(
        r#"[["Edti", [i64:1, i64:3, i64:2]], ["Edti", [i64:1, i64:3, i64:2]], ["Edti", [i64:1, i64:3, i64:2]], ["Edti", [i64:1, i64:3, i64:2]]]"#
    )
);

run!(
    target_of_a_reference_a_callback_handed_back_has_what_is_written_refused,
    r#"{
        let f = |ev| {
            let mut st = `Menu;
            let r = array::find_map([1], |x| &mut st)$;
            *r <- ev ~ `Edti;
            st
        };
        select f(1) { `Menu => 1 }
    }"#,
    refused("nothing matches `Edti");
    FuseExpect::None
);

// A nullable value in a nullable result gives its null to the null of the
// parameter it is passed to, and only the rest to the variable.
run!(
    null_of_a_value_in_a_nullable_result_stays_out_of_the_variable,
    r#"{
        let unerr = |x: ['a, Error<'e>], y: 'a| -> 'a select x { error as _ => y, v => v };
        let kept = |x: 'a, k: bool| -> ['a, Error<`E>] select k { true => x, false => error(`E) };
        let xs: Array<[i64, null]> = [1, null, 3];
        let l: List<[i64, null]> = [<2, null>];
        let e: [i64, Error<`E>] = 4;
        let a: i64 = opt::or_default(array::find(xs, |x| x == 3), 0);
        let b: i64 = opt::or_default(list::head(l), 0);
        let found = array::find(xs, |x| x == null);
        let c: i64 = opt::or_default(found, 7);
        let d: i64 = unerr(kept(e, true), 0);
        (a, b, c, d)
    }"#,
    prints("[i64:3, i64:2, i64:7, i64:4]")
);

// Nothing flows from a type an operation reads: a select over the read's own
// union asks it of the read, however the union is written.
run!(
    select_asks_a_read_its_type_through_a_wrapper,
    r#"{
        let written = 'a: Concrete + NoError |s: string| -> ['a, Error<`ParseError(string)>] str::parse(s);
        let named = 'a: Concrete + NoError |s: string| -> Result<'a, `ParseError(string)> str::parse(s);
        (
            select written("1") { error as _ => 0, i64 as n => n },
            select named("2") { error as _ => 0, i64 as n => n }
        )
    }"#,
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

// Two reads in a function whose body asks their type have that type, whatever
// else the function does with them.
run!(
    reads_a_function_asks_the_type_of_are_not_its_callers_to_type,
    r#"{
        let snd = |x: 'a, y: 'a| -> 'a y;
        let fst = |x: 'a, y: 'a| -> 'a x;
        let ab = |x: ['a, 'b], y: 'a| -> ['a, 'b] x;
        let id = |x: 'a, y: 'b| -> 'a x;
        let text = |k| {
            let v = str::parse("3")$;
            let w = str::parse("1.5")$;
            let r1 = id(v, w);
            let r2 = ab(v, k);
            let c: string = snd(v, w);
            (r1, r2, c)
        };
        let int = |k| {
            let v = str::parse("3")$;
            let w = str::parse("1")$;
            let r1 = id(v, w);
            let r2 = ab(v, k);
            let c: i64 = snd(v, w);
            (r1, c + 1, r2)
        };
        let one = |k, s| {
            let v = str::parse(s)$;
            let w = str::parse(s)$;
            let r = ab(w, k);
            let c: i64 = fst(v, w);
            c + 1
        };
        (text(1.5), int(1), int(2), one(1, "4"), one("z", "5"))
    }"#,
    prints(
        r#"[["3", "3", "1.5"], [i64:3, i64:2, i64:3], [i64:3, i64:2, i64:3], i64:5, i64:6]"#
    )
);

// A read that starts a loop has the type asked of it all round the loop, beside
// a value of a narrower type and wherever its statement stands.
run!(
    typed_read_that_starts_a_loop,
    r#"{
        let fst = |x: 'a, y: 'a| -> 'a x;
        let v = str::parse("2")$;
        let mut m = v;
        m <- once(fst(m, 1));
        let q: [i64, null] = m;
        let w = str::parse("null")$;
        let mut n = w;
        n <- once(opt::or_default(w, n));
        let r: [i64, null] = n;
        let x = str::parse("null")$;
        let mut k = x;
        let mut l = never();
        let s: [i64, null] = k;
        l <- once(select true { true => k, false => 1 });
        k <- once(fst(1, l));
        (q, r, s)
    }"#,
    prints("[i64:2, null, null]")
);

// Nothing asks this one its type: what the loop holds beside it does not say.
run!(
    typed_read_that_starts_a_loop_asked_nothing_refused,
    r#"{
        let fst = |x: 'a, y: 'a| -> 'a x;
        let v = str::parse("2")$;
        let mut m = v;
        m <- once(fst(m, 1));
        m
    }"#,
    refused("must be known here");
    FuseExpect::None
);
