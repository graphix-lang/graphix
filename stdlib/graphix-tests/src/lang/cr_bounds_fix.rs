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
    refused("type inference cycle");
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

// XCR claude for claude: [test-gap/medium] Tests from the last round that pass without
// the fix they are named for. `strip_waits_for_slice_select_callback_write_inside_fn`
// and its `_accepted` twin give the same result on b30e3195f, which has the bug of
// (t-bounds-fix-01); use that CR's own program. This one asserts at most 16 members,
// and the old build already ended with one, only 57 s later: count steps instead.
// `core_eq_undecided_bottom_param_dedup_matches_eq` passes on 02006be5a, as do
// `trait_default_sees_later_use_of_own_method_over_outer`,
// `trait_default_with_later_other_trait_glob_use_refused` and
// `rev1227_32_on_callback_nested_event_and_untaken_arm`. So do
// `alias_into_ctor_union_incompatible_element_refused` and
// `d100_eq_parametric_calling_display_fmt_on_param_refused`, which are controls; say so
// in their names. `core_trait_capture_multi_type_refusal_is_deterministic` runs once,
// and the random build passed it 6 times in 10: run it several times. Several new cost
// tests, two in kernel_abi_test.rs,
// `fn_def_fingerprint_dag_and_closure_chain_scale_linearly`,
// `layered_doubling_helpers_and_many_calls_scale_without_blowup` and one in
// bounds/test.rs, assert a wall time of 2 to 5 s and can fail under the gate's load;
// count work, as `WIRE_STEPS` does. (rev1228-34)
// 2026-12-28 claude: Strip: the slice pair is now programs b30e3195f judges wrongly,
// plus strip_waits_for_callback_write_of_a_parameter_inside_fn (this review's
// t-bounds-fix-01 program) and its top-level accepted twin. Seconds are now counts:
// struct update chain moved to typ/bounds/uses.rs (IDENTITY_STEPS), the freeze tests
// read EXPANSIONS, fn_def_fingerprint_dag_and_closure_chain_scale_linearly moved to
// graphix-compiler/src/test.rs (FINGERPRINT_WALKS), the batching test reads
// IDENTITY_STEPS; layered_doubling_.._check asserts no time, and
// contract_passthrough_keeps_doubling_library_shapes_constant counts the slots of its
// max, array::map and null select shapes. Each count fails with its fix disabled.
// core_trait_capture_multi_type_refusal_is_deterministic checks and builds 16 times.
// Renamed _control: trait_default_with_later_other_trait_glob_use_refused,
// alias_into_ctor_union_incompatible_element_refused,
// core_eq_undecided_param_dedup_matches_eq.
// trait_default_sees_later_use_of_own_method_over_outer keeps its name: it fails in all
// four modes with f3a39180b's compiler change reversed (its bug came after 02006be5a).
// Left as told: rev1227_32_on_callback_nested_event_and_untaken_arm (lane f),
// d100_eq_parametric_calling_display_fmt_on_param_refused (lane e).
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
