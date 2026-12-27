use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused},
};
use netidx::publisher::Value;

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
    // CR claude for claude: [test-gap/medium] Of 149 new language tests, 38 pass on
    // b30e3195f, before the fixes. Most of those are controls, but these are meant to
    // hold a fix and can't fail without it.
    // `struct_with_many_field_updates_collapses_linearly`,
    // `fused_written_type_test_shallow_and_narrowing` and
    // `fused_nested_union_part_soundness_null_not_false_or_zero` cover fixes of cost
    // (t-bounds-mod-01, f-select-01, f-select-02) and assert only the value: count the
    // work. `strip_waits_for_slice_select_callback_write_inside_fn` (t-bounds-fix-01)
    // is refused on the old build with the same message. This one pins a refusal that
    // is itself wrong (rev1227-20). In tests/rt/runtime_api.rs the second half of
    // `fn_def_fingerprint_dag_and_closure_chain_scale_linearly` allows 5 s for a
    // program that took 0.4 s before the fix. And in
    // `core_eq_and_ord_mixed_instantiations_under_any` no two instances of one impl
    // meet, so it can't see (rev1227-02). (rev1227-28)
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
    refused("does not contain i64");
    FuseExpect::None
);

run!(
    strip_waits_for_slice_select_callback_write_inside_fn,
    r#"{
        let f = |x: i64| {
            let mut a = null;
            a <- [1];
            let v = a$;
            let _ = select [|e| a <- e] { [g, ..] => g(x), _ => null };
            v
        };
        let out: Array<i64> = f(5);
        out
    }"#,
    refused("Array<i64> does not contain [i64, Array<i64>]");
    FuseExpect::None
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

run!(
    struct_with_many_field_updates_collapses_linearly,
    r#"{
        let b = false;
        let s0 = { f0: null, f1: null, f2: null, f3: null, f4: null, f5: null, f6: null, f7: null, f8: null, f9: null };
        let s1 = select b { true => { s0 with f0: 0 }, false => s0 };
        let s2 = select b { true => { s1 with f1: 1 }, false => s1 };
        let s3 = select b { true => { s2 with f2: 2 }, false => s2 };
        let s4 = select b { true => { s3 with f3: 3 }, false => s3 };
        let s5 = select b { true => { s4 with f4: 4 }, false => s4 };
        let s6 = select b { true => { s5 with f5: 5 }, false => s5 };
        let s7 = select b { true => { s6 with f6: 6 }, false => s6 };
        let s8 = select b { true => { s7 with f7: 7 }, false => s7 };
        let s9 = select b { true => { s8 with f8: 8 }, false => s8 };
        let s10 = select b { true => { s9 with f9: 9 }, false => s9 };
        select s10.f9 { null => 1, i64 as n => n }
    }"#,
    is(Value::I64(1))
);
