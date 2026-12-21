use super::i64s;
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is},
};
use netidx_value::Value;

#[test]
fn costly_builtins_keep_cached_arguments() -> Result<()> {
    use graphix_compiler::effects::Effect;
    use graphix_compiler::rt::GXRt;

    let mut ctx = GXRt::new_state()?;
    graphix_package::register_packages(&mut ctx, crate::TEST_REGISTER.iter().copied())?;
    for name in [
        "str_parse",
        "hbs_render",
        "json_write_str",
        "json_write_bytes",
        "toml_write_str",
        "toml_write_bytes",
        "pack_write_bytes",
        "array_sort",
        "list_sort",
        "array_dedup",
        "re_is_match",
        "re_find",
        "re_captures",
        "re_split",
        "re_splitn",
    ] {
        assert!(matches!(ctx.builtin_effect(name), Effect::Stateless(None)), "{name}");
    }
    for name in [
        "core_min",
        "core_max",
        "core_all",
        "map_get",
        "map_get_or",
        "map_insert",
        "map_remove",
        "str_len",
        "str_to_upper",
        "str_join",
        "list_nth",
        "array_push_back",
        "array_push_front",
        "array_concat",
        "core_list_to_array_rev",
    ] {
        assert!(matches!(ctx.builtin_effect(name), Effect::Stateless(Some(_))), "{name}");
    }
    Ok(())
}

// A callee first dispatched late, under an arm, is entered, not born: its
// constant print never acts, in any mode.
#[tokio::test]
async fn late_callee_dispatch_prints_no_constant() -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::{
        PrintSink,
        testing::{Collect, Mode, fixture_runtime, updates_until},
    };

    for mode in Mode::ALL {
        let sink = PrintSink::default();
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.libstate.set(sink.clone());
        })
        .await?;
        let result = ctx
            .rt
            .compile(literal!(
                r#"{
                    let mut k = 0;
                    k <- select k < 6 { true => k + 1, false => never() };
                    let g = |n: i64| -> i64 { println("first"); n };
                    let f = |s: i64| -> i64 select s { 0 => 0, n => g(n) };
                    f(select k < 3 { true => 0, false => k })
                }"#
            ))
            .await?;
        let values =
            updates_until(&ctx.rt, &mut rx, result.exprs[0].id, Collect::Settled).await?;
        assert_eq!(values, [0, 0, 0, 3, 4, 5, 6].map(Value::I64), "{mode:?}");
        assert_eq!(sink.take(), "", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

#[tokio::test]
async fn deleted_kernel_releases_activation_budget() -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{Mode, fixture_runtime, next_update};

    for mode in Mode::ALL {
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.control.set_activation_budget(300);
        })
        .await?;
        let definitions = ctx
            .rt
            .compile(literal!(
                r#"
            let g = |x: i64| x + 1;
            let rec f = |n: i64| -> i64 select n < 1 {
                true => 0,
                false => f(n - 1) + g(n)
            }
        "#
            ))
            .await?;
        let base = ctx.rt.control().live_activations();
        for _ in 0..8 {
            let result = ctx.rt.compile(literal!("#[native] f(50)")).await?;
            let id = result.exprs.last().unwrap().id;
            let value = next_update(&ctx.rt, &mut rx, id).await?;
            assert_eq!(value, Value::I64(1325), "{mode:?}");
            if !mode.node_walk() {
                assert!(ctx.rt.control().live_self_blocks() >= 50, "vacuous kernel test");
            }
            drop(result);
            let (blocks, activations) = ctx
                .rt
                .with_ctx(|ctx| {
                    (ctx.control.live_self_blocks(), ctx.control.live_activations())
                })
                .await?;
            assert_eq!(blocks, 0, "{mode:?}");
            assert_eq!(activations, base, "{mode:?}");
        }
        drop(definitions);
        ctx.shutdown().await;
    }
    Ok(())
}

run!(outlined_loop_stack_space, {
    use std::fmt::Write;
    let mut src = poolshark::local::LPooled::<String>::take();
    src.push_str("{ let f = |a0: Array<i64>| {\n");
    for i in 1..=500 {
        writeln!(src, "let a{i} = array::map(a{}, |x| x + 1);", i - 1).unwrap();
    }
    src.push_str("a500 }; #[native] f([0]) }");
    arcstr::ArcStr::from(src.as_str())
}, |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if **a == [Value::I64(500)]); FuseExpect::Jit);

run!(inferred_guard_masks_unmatched_bind, r#"
{
    let mut errors = 0;
    catch(e) errors <- e ~ errors + 1;
    let f = |v: [i64, null]| select v {
        null as _ => 0,
        x if (100 /? x)? > 1 => 1,
        _ => 2
    };
    let n: [i64, null] = null;
    let selected = #[native] f(n);
    let variant = |v: [`A(i64), `B(i64)]| select v {
        `A(_) => 0,
        x if cast<i64>(x)? > 1 => 1,
        _ => 2
    };
    let selected_variant = #[native] variant(`A(0));
    sys::time::after_idle(duration:10.ms, (selected, selected_variant, errors))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:0, i64:0, i64:0]"); FuseExpect::Jit);

run!(decimal_guard_bottom_is_undecided, r#"
{
    let g = |v: decimal| select v {
        x if x * x > decimal:1.0 => 1,
        _ => 2
    };
    any(#[native] g(decimal:79228162514264337593543950335.0), 7)
}
"#, is(Value::I64(7)); FuseExpect::Jit);

run!(variant_payload_literal_tags, r#"
{
    let count = |v: [`Count([i64, null]), `Off]| select v {
        `Count(0) => 0,
        `Count(_) => 1,
        `Off => 2
    };
    let flag = |v: `Flag([bool, string])| select v {
        `Flag(false) => 3,
        `Flag(_) => 4
    };
    let nested = |v: `Outer(`Inner([i32, null]))| select v {
        `Outer(`Inner(i32:0)) => 5,
        `Outer(`Inner(_)) => 6
    };
    #[native] (count(`Count(null)), count(`Count(0)), count(`Count(5)),
        flag(`Flag("hello")), flag(`Flag(false)),
        nested(`Outer(`Inner(null))), nested(`Outer(`Inner(i32:0))))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:0, i64:1, i64:4, i64:3, i64:6, i64:5]"); FuseExpect::Jit);

run!(select_null_literal, r#"
{
    let f = |v: [i64, null]| select v { null => 0, n => n + 1 };
    let g = |v: [i64, string, null]| select v { null => 2, _ => 3 };
    #[native] (f(null), f(5), g(null), g("present"))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:0, i64:6, i64:2, i64:3]"); FuseExpect::Jit);

run!(select_named_numeric_predicates, r#"
{
    let f = |v: [i64, f64]| select v { Int as _ => 0, _ => 1 };
    let g = |v: [i64, f64, decimal, string]| select v { Number as _ => 2, _ => 3 };
    #[native] (f(7), f(2.5), g(7), g(2.5), g(decimal:1.5), g("text"))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:0, i64:1, i64:2, i64:2, i64:2, i64:3]"); FuseExpect::Jit);

run!(select_variant_composite_leaves, r#"
{
    let f = |m: [`Idle, `Busy(i64)], n: i64| select (m, n) {
        (`Idle, 0) => 1,
        (`Busy(x), y) => x + y,
        (_, _) => 0
    };
    let g = |m: [`Idle, `Busy(i64)]| select {mode: m, step: 0} {
        {mode: `Busy(x), step: _} => x,
        _ => 0
    };
    #[native] (f(`Idle, 0), f(`Idle, 1), f(`Busy(5), 7), g(`Busy(9)), g(`Idle))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:0, i64:12, i64:9, i64:0]"); FuseExpect::Jit);

run!(select_variant_composite_whole_bind, r#"
{
    let f = |m: [`No, `Some(string)]| select (m, 0) {
        (v@ `Some(s), _) => (select v { `Some(t) => t }) == s,
        _ => false
    };
    #[native] (f(`Some("payload")), f(`No))
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if **a == [Value::Bool(true), Value::Bool(false)]); FuseExpect::Jit);

// A chain of distinct functions nests kernel frames as deep as the
// program is long; each call checks the stack as a self-call does.
run!(cross_kernel_chain_stack_space, {
    use std::fmt::Write;
    const N: usize = 500;
    let mut src = poolshark::local::LPooled::<String>::take();
    src.push_str("{\n");
    for i in 0..N {
        writeln!(src, "let v{i} = {i};").unwrap();
    }
    writeln!(src, "let f{N} = |x: i64| -> i64 x;").unwrap();
    for i in (0..N).rev() {
        writeln!(src, "let f{i} = |x: i64| -> i64 f{}(x) + v{i};", i + 1).unwrap();
    }
    src.push_str("#[native] f0(1) }");
    arcstr::ArcStr::from(src.as_str())
}, is(Value::I64(124751)); FuseExpect::Jit);

// A value-shaped production, bottom included, entering a composite
// slot: an argument, a composite return, a tail loop's rebind and a
// fold's accumulator.
run!(value_into_composite_slot, r#"
{
    let f = |a: Array<[i64, string]>| -> i64 array::len(a);
    let g = |k: i64| f(select k { 0 => [1], 1 => ["x", "y"], _ => never() });
    let h = |k: i64| -> Array<[i64, string]> select k { 0 => [1], 1 => ["x", "y"], _ => never() };
    let rec t = |a: Array<[i64, string]>, k: i64| -> i64 select k {
        0 => array::len(a),
        k => t(select 6 / (k - 3) { 1 => [1], _ => ["x", "y"] }, k - 1)
    };
    let fl = |k: i64| {
        let init: Array<[i64, string]> = [];
        array::len(array::fold([k, k], init, |acc, x| select x { 0 => [1], 1 => ["x", "y"], _ => never() }))
    };
    (
        any(#[native] g(2), 7),
        any(#[native] array::len(h(2)), 7),
        #[native] t([], 4),
        any(#[native] fl(2), 7),
        #[native] (g(0), g(1), array::len(h(1)), t([], 2), fl(1))
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:7, i64:7, i64:2, i64:7, [i64:1, i64:2, i64:2, i64:2, i64:2]]"); FuseExpect::Jit);

// A kernel evaluates a call's arguments in the order they are written,
// as the node-walk does, so their raises reach the handler in that order.
run!(labeled_args_raise_in_written_order, r#"
{
    let f = |#a: i64, #b: i64, c: i64| a + b + c;
    let mut log: Array<string> = [];
    let n = 1;
    let r = {
        catch(e) log <- e ~ array::push(log, select "[e]" {
            s if str::contains(#part: "remainder", s) => "b",
            _ => "a"
        });
        #[native] f(#b: (n %? 0)?, #a: (n /? 0)?, n)
    };
    sys::time::after_idle(duration:10.ms, log)
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == r#"["b", "a"]"#); FuseExpect::Jit);

// An argument that raises through a call with no static target is not
// fed to a kernel ahead of an earlier argument that raises in it.
run!(fed_arg_raising_through_a_dynamic_call, r#"
{
    let f = |a: i64, b: i64| a + b;
    let n = 1;
    let g = select n {
        0 => |x: i64| -> i64 (x %? 0)?,
        _ => |x: i64| -> i64 (x %? 0)?
    };
    let mut log: Array<string> = [];
    let r = {
        catch(e) log <- e ~ array::push(log, select "[e]" {
            s if str::contains(#part: "remainder", s) => "fed",
            _ => "fused"
        });
        f((n /? 0)?, count(g(n)))
    };
    sys::time::after_idle(duration:10.ms, log)
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == r#"["fused", "fed"]"#); FuseExpect::Jit);

// Select shapes that fuse: a literal of any type or a bind-free
// or-pattern at an element or payload position (t*), a composite pattern
// over an option of a composite (o*), an or-arm whose shared name binds
// at different kinds (w*), a type test of the scrutinee's own type (y*).
run!(select_leaves_options_or_kinds_and_own_type_tests, r#"
{
  let t0 = |a: (string, i64)| -> i64 #[native] select a { ("a", n) => n, _ => 0 };
  let t1 = |a: Array<string>| -> i64 #[native] select a { ["a", ..] => 1, _ => 0 };
  let t2 = |a: Array<[i64, null]>| -> i64 #[native] select a { [1, ..] => 5, [null, ..] => 6, _ => 0 };
  let t3 = |v: (bool, [`A, `B])| -> i64 #[native] select v { (true, `A | `B) => 1, (false, _) => 2 };
  let t4 = |a: Array<i64>| #[native] select a { [x, 1 | 2] => x, _ => 0 };
  let t5 = |v: [`A(i64), `B]| #[native] select v { `A(1 | 2) => "y", _ => "n" };
  let t6 = |s: [string, null], n: i64| #[native] select (s, n) { (null, _) => 0, (_, m) => m };
  let t7 = |s: [i64, null], n: i64| #[native] select (s, n) { (0, _) => 0, (_, m) => m };
  let t8 = |v: [`A([i64, null]), `B]| #[native] select v { `A(null) => "null", `A(_) => "some", `B => "b" };
  let o0 = |a: [Array<string>, null]| #[native] select a {
      null as _ => -1,
      [s, rest..] => str::len(s) + array::len(rest),
      [] => 0
  };
  let o1 = |t: [(i64, i64), null]| #[native] select t { null as _ => 0, (x, y) => x + y };
  let o2 = |v: [{x: i64, y: i64}, null]| #[native] select v { null as _ => -1, {x, y} => x + y };
  let o3 = |v: [(i64, i64), null]| #[native] select v { (i64, i64) as (x, y) => x * y, null as _ => -2 };
  let w0 = |v: [`A(i64), `B(f64), `C]| #[native] select v { `A(x) | `B(x) => "[x]", `C => "c" };
  let w1 = |v: [`A(i64), `B(string), `C]| #[native] select v { `A(x) | `B(x) => "[x]", `C => "c" };
  let y0 = |a: Array<i64>| #[native] select a { Array<i64> as [h, ..] => h, _ => 0 };
  let y1 = |t: (i64, string)| #[native] select t { (i64, string) as (n, _) => n };
  let y2 = |s: string| #[native] select s { string as x => str::len(x) };
  (
    (t0(("a", 2)), t0(("b", 2)), t1(["a"]), t1(["b"]), t2([1]), t2([null]), t2([2])),
    (t3((true, `B)), t3((false, `A)), t4([3, 2]), t4([3, 4]), t5(`A(2)), t5(`A(3)), t5(`B)),
    (t6(null, 2), t6("x", 3), t7(0, 4), t7(null, 4), t7(5, 6), t8(`A(null)), t8(`A(1)), t8(`B)),
    (o0(null), o0(["ab", "c"]), o0([]), o1(null), o1((1, 2)), o2({x: 3, y: 4}), o2(null), o3((2, 5)), o3(null)),
    (w0(`A(1)), w0(`B(2.5)), w1(`B("s")), w1(`A(4)), w0(`C)),
    (y0([7]), y0([]), y1((2, "x")), y2("abc"))
  )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == r#"[[i64:2, i64:0, i64:1, i64:0, i64:5, i64:6, i64:0], [i64:1, i64:2, i64:3, i64:0, "y", "n", "n"], [i64:0, i64:3, i64:0, i64:4, i64:6, "null", "some", "b"], [i64:-1, i64:3, i64:0, i64:0, i64:3, i64:7, i64:-1, i64:10, i64:-2], ["1", "2.5", "s", "4", "c"], [i64:7, i64:0, i64:2, i64:3]]"#); FuseExpect::Jit);

// A narrow MIN / -1 in a kernel is bottom at its own width's minimum, as
// in the node-walk; a check against i64::MIN alone would trap.
run!(narrow_min_div_minus_one_is_bottom, r#"
{
    let d8 = |a: i8, b: i8| a / b;
    let d16 = |a: i16, b: i16| a / b;
    let d32 = |a: i32, b: i32| a / b;
    (
        any(#[native] d8(i8:-128, i8:-1), i8:7),
        any(#[native] d16(i16:-32768, i16:-1), i16:7),
        any(#[native] d32(i32:-2147483648, i32:-1), i32:7),
        #[native] d8(i8:-128, i8:2)
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i8:7, i16:7, i32:7, i8:-64]"); FuseExpect::Jit);

// A collection callback whose formal destructures past a flat tuple (a
// struct, a nested tuple, a fold accumulator) binds its names as a `let`
// destructure does, in a fused loop.
run!(destructured_callback_formals_fuse, r#"
{
    let rows = [{a: "x", b: 2}, {a: "yy", b: 4}];
    let nested = [(("p", 2), 5), (("qq", 4), 6)];
    (
        #[native] array::map(rows, |{a, b}| str::len(a) + b),
        #[native] array::map(nested, |((a, b), c)| str::len(a) + b + c),
        #[native] array::fold(["a", "bb", "ccc"], (("", 1), 2), |((n, m), k), x| (("[n][x]", m + 1), k)),
        #[native] array::filter(rows, |{a, b}| str::len(a) + b > 4)
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == DESTRUCTURED_FORMALS); FuseExpect::Jit);

const DESTRUCTURED_FORMALS: &str = r#"[[i64:3, i64:6], [i64:8, i64:12], [["abbccc", i64:4], i64:2], [[["a", "yy"], ["b", i64:4]]]]"#;

// A native tail loop polls the interrupt every 64 iterations, its first
// included: a long one still runs to its answer.
run!(native_tail_loop_polls_by_count, r#"
{
    let rec sum = |n: i64, acc: i64| -> i64 select n { 0 => acc, n => sum(n - 1, acc + n) };
    #[native] sum(10000, 0)
}
"#, is(Value::I64(50005000)); FuseExpect::Jit);

// Checked integer arithmetic fuses inline and fails as the node-walk
// does, at every width.
run!(checked_int_arith_inline, r#"
{
    let ck = |a: i8, b: i8| (a +? b, a -? b, a *? b, a /? b, a %? b);
    let ck16 = |a: u16, b: u16| (a +? b, a -? b, a *? b, a /? b, a %? b);
    let ck64 = |a: i64, b: i64| (a +? b, a -? b, a *? b, a /? b, a %? b);
    let cku64 = |a: u64, b: u64| (a +? b, a -? b, a *? b, a /? b, a %? b);
    (
        #[native] ck(i8:100, i8:27), #[native] ck(i8:-128, i8:-1),
        #[native] ck16(u16:65535, u16:2), #[native] ck64(9223372036854775807, 1),
        #[native] ck64(3037000500, 3037000500), #[native] cku64(u64:1, u64:2),
        #[native] cku64(u64:9, u64:0)
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == CHECKED_INT_ARITH); FuseExpect::Jit);

const CHECKED_INT_ARITH: &str = r#"[[i8:127, i8:73, error:["ArithError", "attempt to multiply with overflow"], i8:3, i8:19], [error:["ArithError", "attempt to add with overflow"], i8:-127, error:["ArithError", "attempt to multiply with overflow"], error:["ArithError", "attempt to divide with overflow"], i8:0], [error:["ArithError", "attempt to add with overflow"], u16:65533, error:["ArithError", "attempt to multiply with overflow"], u16:32767, u16:1], [error:["ArithError", "attempt to add with overflow"], i64:9223372036854775806, i64:9223372036854775807, i64:9223372036854775807, i64:0], [i64:6074001000, i64:0, error:["ArithError", "attempt to multiply with overflow"], i64:1, i64:0], [u64:3, error:["ArithError", "attempt to subtract with overflow"], u64:2, u64:0, u64:1], [u64:9, u64:9, u64:0, error:["ArithError", "attempt to divide by zero"], error:["ArithError", "attempt to calculate the remainder with a divisor of zero"]]]"#;

// A typedef naming the next twice freezes once per level, not 2^depth.
run!(typedef_dag_freezes_in_linear_time, {
    use std::fmt::Write;
    let mut src = poolshark::local::LPooled::<String>::take();
    src.push_str("{\n");
    for i in 0..40 {
        writeln!(src, "type T{i} = [null, (T{}, T{})];", i + 1, i + 1).unwrap();
    }
    src.push_str("type T40 = [null, (T0, T0)];\nlet v: T0 = null;\nv }");
    arcstr::ArcStr::from(src.as_str())
}, |v: Result<&Value>| matches!(v, Ok(Value::Null)); FuseExpect::Jit);

// The same chain as a lambda formal freezes once per level too, and the
// formal has a kernel encoding however far the chain unfolds.
run!(typedef_dag_formal_freezes_in_linear_time, {
    use std::fmt::Write;
    let mut src = poolshark::local::LPooled::<String>::take();
    src.push_str("{\n");
    for i in 0..40 {
        writeln!(src, "type T{i} = [null, (T{}, T{})];", i + 1, i + 1).unwrap();
    }
    src.push_str("type T40 = [null, (T0, T0)];\nlet f = |x: T0| -> T0 x;\n");
    src.push_str("let v: T0 = null;\n#[native] f(v) }");
    arcstr::ArcStr::from(src.as_str())
}, |v: Result<&Value>| matches!(v, Ok(Value::Null)); FuseExpect::Jit);

// An unguarded arm the guard prologue tested hands its condition and binds
// to the chain, which reads them where it takes the arm.
run!(prologue_unguarded_arm_binds_reach_the_chain, r#"
{
    let f = |v: [`A(i64), `B(i64)], k: i64| select v { `A(x) => x, `B(y) if y > k => y * 10, `B(y) => y };
    (#[native] f(`A(1), 0), #[native] f(`B(5), 2), #[native] f(`B(1), 2))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:50, i64:1]"); FuseExpect::Jit);

// A list pattern at a tuple, struct or array leaf, or in a variant
// payload, tests and binds the leaf's own list.
run!(select_list_pattern_leaves, r#"
{
    let l0 = |xs: List<i64>, n: i64| -> i64 #[native] select (xs, n) { ([<x, ..>], 0) => x, (_, m) => m };
    let l1 = |p: (List<string>, i64)| -> i64 #[native] select p {
        ([<a, b>], _) => str::len(a) + str::len(b),
        (w@ [<_, rest..>], k) => list::len(rest) + list::len(w) * 100 + k,
        _ => -1
    };
    let l2 = |s: {xs: List<i64>, y: i64}| -> i64 #[native] select s { {xs: [<>], y} => y, {xs: [<h, ..>], ..} => h };
    let l3 = |a: Array<List<i64>>| -> i64 #[native] select a { [[<h, ..>], ..] => h, _ => 0 };
    let l4 = |v: [`A(List<i64>), `B]| -> i64 #[native] select v { `A(w@ [<h, t..>]) => h + list::len(t) + list::len(w) * 10, `A(_) => -1, `B => 0 };
    (
        l0([<3>], 0), l0([<>], 2), l0([<4>], 5),
        l1(([<"ab", "c">], 9)), l1(([<"ab", "c", "d">], 9)), l1(([<>], 9)),
        l2({xs: [<>], y: 7}), l2({xs: [<8, 1>], y: 7}),
        l3([[<5>], [<>]]), l3([[<>]]), l3([]),
        l4(`A([<2, 3>])), l4(`A([<>])), l4(`B)
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:3, i64:2, i64:5, i64:3, i64:311, i64:-1, i64:7, i64:8, i64:5, i64:0, i64:0, i64:23, i64:-1, i64:0]"); FuseExpect::Jit);

// A composite pattern over a result of a composite, or over a union of
// composites with no written type test, tests the member's own form and
// destructures it.
run!(select_composite_over_result_and_union, r#"
{
    let r0 = |t: [(i64, i64), Error<`E>]| -> i64 #[native] select t { error as _ => 0, (x, y) => x + y };
    let r1 = |t: [{a: i64, b: string}, Error<`E>]| -> i64 #[native] select t { {a, b} => a + str::len(b), _ => -1 };
    let r2 = |t: [Array<i64>, Error<`E>]| -> i64 #[native] select t { [h, ..] => h, [] => 0, _ => -1 };
    let u0 = |v: [(i64, i64), Array<i64>]| -> i64 #[native] select v { (x, y) => x * y, [h, ..] => h, _ => 0 };
    let u1 = |v: [{x: i64, y: i64}, (string, i64)]| -> i64 #[native] select v { {x, y} => x * y, (s, n) => str::len(s) + n };
    let u2 = |v: [(i64, i64), Array<i64>, {a: i64}]| -> i64 #[native] select v { [a, b] => a - b, (x, y) => x + y, {a} => a, _ => 0 };
    (
        r0((3, 4)), r0(error(`E)), r1({a: 1, b: "xy"}), r1(error(`E)), r2([5]), r2([]), r2(error(`E)),
        u0((3, 4)), u0([1, 2]), u0([5, 6, 7]), u0([]), u1({x: 2, y: 3}), u1(("ab", 4)),
        u2({a: 4}), u2([9, 2]), u2((9, 2)), u2([1, 2, 3])
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:7, i64:0, i64:3, i64:-1, i64:5, i64:0, i64:-1, i64:12, i64:1, i64:5, i64:0, i64:6, i64:6, i64:4, i64:7, i64:11, i64:0]"); FuseExpect::Jit);

// An unguarded or-arm before an impure guard: the prologue's test of its
// alternatives is the chain's, and the taken alternative's binds reach
// the body.
run!(prologue_unguarded_or_arm_reaches_the_chain, r#"
{
    let f = |v: [`A(string), `B(string), `C(i64)], k: i64| -> i64 select v {
        `A(s) | `B(s) => str::len(s),
        `C(n) if n > k => n * 10,
        `C(n) => n
    };
    let g = |v: [`A(i64), `B(i64), `C], k: i64| -> i64 select v { `A(1) | `B(_) => 1, `A(x) if x > k => x, _ => 0 };
    (#[native] f(`A("ab"), 0), #[native] f(`B("xyz"), 0), #[native] f(`C(5), 2), #[native] f(`C(1), 2),
     #[native] g(`A(1), 9), #[native] g(`B(4), 9), #[native] g(`A(5), 2), #[native] g(`A(5), 9), #[native] g(`C, 0))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:2, i64:3, i64:50, i64:1, i64:1, i64:1, i64:5, i64:0, i64:0]"); FuseExpect::Jit);

// A callee's raise goes to the handler of the call chain that reached
// it: two instances of one lambda under different catches, whose own
// bodies raise nothing, share no kernel.
run!(callee_raise_reaches_its_own_chains_handler, r#"
{
  let mk = |v: i64| -> Result<i64, `E(i64)> select v > 100 { true => error(`E(v)), false => v };
  let h = |v: i64| mk(v)? + 1;
  let g = |v: i64| h(v) * 2;
  let x = 500;
  let one = {
    let mut n = 0;
    catch(e) n <- e ~ 1;
    let r = g(x);
    n
  };
  let two = {
    let mut n = 0;
    catch(e) n <- e ~ 2;
    let r = g(x + 1);
    n
  };
  sys::time::after_idle(duration:10.ms, (one, two))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:2]"); FuseExpect::Jit);

// A banked `~` in a callee's body is runtime state, not a capture: the
// callee's kernel takes no slot for it.
run!(callee_banked_sample_is_no_capture, r#"
{
  let g = |a: i64, t: i64| {
    let z = t ~ a;
    a * 2 + 1
  };
  let h = |a: i64| #[native] g(a, a + 1);
  h(3)
}
"#, is(Value::I64(7)); FuseExpect::Jit);

// A destructuring let over a fresh bottom binds fresh bottoms: the
// tuple below is bottom, and logs nothing, at every even step.
run!(let_destructure_over_fresh_bottom, r#"
{
    let mut step = 0;
    step <- select step { s if s < 6 => s + 1, _ => never() };
    let f = |n: i64, d: i64| {
        let (a, b) = select n { k if (10 / d) > 0 => (k, k), k => (k, 0) };
        a + b
    };
    let g = |n: i64, d: i64| {
        let (`A(a) | `B(a), b) = select n { k if (10 / d) > 0 => (`A(k), k), k => (`B(k), 0) };
        a + b
    };
    let t = (step, count(f(step, step % 2)), count(g(step, step % 2)));
    let mut log = [];
    log <- t ~ array::push(log, t);
    sys::time::after_idle(duration:10.ms, log)
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[[i64:1, i64:1, i64:1], [i64:3, i64:2, i64:2], [i64:5, i64:3, i64:3]]"); FuseExpect::Jit);

// A destructuring let reads a value whose own type is a union of
// composites, bottom included, at the let's composite type.
run!(let_destructure_over_a_union_of_composites, r#"
{
    let f = |n: i64, d: i64| {
        let (v, b): ([`A(i64), `B(i64)], i64) = select n {
            k if (10 / d) > 0 => (`A(k), k),
            k => (`B(k), 0)
        };
        select v { `A(x) | `B(x) => x + b }
    };
    (any(#[native] f(3, 0), 9), #[native] f(3, 1), #[native] f(3, 20))
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:9, i64:6, i64:3]"); FuseExpect::Jit);

// Select shapes that fuse: a binding or-pattern at an element, payload
// or list head (o*), a tuple, struct or slice pattern in a payload (whose
// type another case of its tag may share) or at a list head and a literal
// at a list head (p*), a guarded or-arm and a
// guarded arm whose binds nothing reads (g*), a type test that holds the
// scrutinee's type (y*).
run!(select_nested_leaves_fuse, r#"
{
    let o0 = |v: ([`A(i64), `B(i64), `C(string), `D], i64)| #[native] select v {
        (`A(x) | `B(x), n) => x + n,
        (`C(s), n) => str::len(s) + n,
        (`D, n) => n
    };
    let o1 = |v: ([`A(i64), `B(i64), `C], i64)| #[native] select v {
        (`A(x) | `B(x), n) if (10 / n) > 1 => x * n,
        (_, n) => n
    };
    let o2 = |v: ([`P(string), `Q(string), `R], i64)| #[native] select v { (`P(s) | `Q(s), _) => s, (`R, _) => "r" };
    let o3 = |v: ([`I(i64), `F(f64)], i64)| #[native] select v { (`I(x) | `F(x), n) => "[x]/[n]" };
    let o4 = |v: `W([`A(i64), `B(i64), `C])| #[native] select v { `W(`A(x) | `B(x)) => x, `W(_) => 0 };
    let o5 = |l: List<[`A(i64), `B(i64), `C]>| #[native] select l { [<`A(x) | `B(x), ..>] => x, _ => -1 };
    let o6 = |v: ([`A(i64), `B(i64)], i64)| #[native] { let (`A(x) | `B(x), n) = v; x - n };
    type Q = [`Text({id: i64, name: string}), `Pair((i64, string)), `Arr(Array<i64>), `Nest(`In(i64))];
    let p0 = |q: Q| #[native] select q {
        `Text({ id, name }) => id + str::len(name),
        `Pair(p@ (n, _)) => n + p.0,
        `Arr([.., last]) => last,
        `Nest(w@ `In(k)) => k + (select w { `In(j) => j }),
        _ => -2
    };
    let p1 = |l: List<{a: i64, b: [`X, `Y(i64)]}>| #[native] select l {
        [<{a: 0, ..}, ..>] => 0,
        [<{a, b: `Y(y)}, ..>] => a * y,
        [<{a, b: `X}, ..>] => a,
        _ => -9
    };
    let p2 = |l: List<(i64, string)>| #[native] select l {
        [<(0, s), t..>] => "zero[s][list::len(t)]",
        [<(n, _), ..>] => "head[n]",
        [<>] => "empty"
    };
    let p3 = |a: List<string>| -> i64 #[native] select a { [<"a", ..>] => 1, _ => 0 };
    let p3i = |a: List<i64>| -> i64 #[native] select a { [<1 | 2, ..>] => 1, _ => 0 };
    let p4 = |w: [`A({x: i64, y: string}), `A({x: i64, z: f64})]| #[native] select w {
        `A({x, y}) => x + str::len(y),
        `A({x, ..}) => x + 10
    };
    let g0 = |v: [`A(i64), `B(i64), `C], k: i64| #[native] select v { `A(x) | `B(x) if (10 / k) > x => x, _ => 0 };
    let g1 = |v: (string, i64)| #[native] select v { (s, n) if (10 / n) > 2 => n, (s, _) => str::len(s) };
    let y0 = |s: i64| -> i64 #[native] select s { Number as _ => 1 };
    let y1 = |s: i64| -> i64 #[native] select s { Any as _ => 2 };
    let y2 = |s: i64| #[native] select s { [i64, string] as x => x };
    let y3 = |s: i64| #[native] select s { Number as x => "[x]" };
    (
        (o0((`A(1), 10)), o0((`B(2), 20)), o0((`C("x"), 30)), o0((`D, 40))),
        (o1((`A(5), 2)), o1((`B(5), 9)), o1((`C, 3))),
        (o2((`P("hello"), 1)), o2((`Q("wo"), 1)), o2((`R, 1))),
        (o3((`I(1), 10)), o3((`F(2.5), 20))),
        (o4(`W(`B(4))), o4(`W(`C)), o5([<`A(7)>]), o5([<`C>]), o5([<>]), o6((`B(9), 4))),
        (p0(`Text({id: 1, name: "ab"})), p0(`Pair((2, "x"))), p0(`Arr([1, 2, 3])), p0(`Nest(`In(4))), p0(`Arr([]))),
        (p1([<{a: 1, b: `X}>]), p1([<{a: 2, b: `Y(5)}>]), p1([<{a: 0, b: `X}>]), p1([<>])),
        (p2([<(0, "a")>]), p2([<(1, "b"), (0, "c")>]), p2([<>]), p2([<(0, "d"), (2, "e")>])),
        (p3([<"a", "b">]), p3([<"b">]), p3i([<2, 9>]), p3i([<3>]), p4(`A({x: 3, z: 1.5})), p4(`A({x: 1, y: "s"}))),
        (g0(`A(3), 2), g0(`B(7), 2), g0(`C, 2), g1(("abc", 2)), g1(("abc", 5))),
        (y0(5), y1(5), y2(5), y3(5))
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == r#"[[i64:11, i64:22, i64:31, i64:40], [i64:10, i64:9, i64:3], ["hello", "wo", "r"], ["1/10", "2.5/20"], [i64:4, i64:0, i64:7, i64:-1, i64:-1, i64:5], [i64:3, i64:4, i64:3, i64:8, i64:-2], [i64:1, i64:10, i64:0, i64:-9], ["zeroa0", "head1", "empty", "zerod1"], [i64:1, i64:0, i64:1, i64:0, i64:13, i64:2], [i64:3, i64:0, i64:0, i64:2, i64:3], [i64:1, i64:2, i64:5, "5"]]"#); FuseExpect::Jit);

// A union of any encoded members rides a kernel as the value it is: an
// optional enum, variants beside a struct or a tuple, a list beside an
// array, a map beside bytes and null, each returned, passed, compared,
// printed and tested by pattern or by written type.
run!(unions_of_marked_kinds_fuse, r#"
{
    let a = |n: i64| -> [`A, `B, null] #[native] select n { 0 => `A, 1 => `B, _ => null };
    let b = |n: i64| -> [`A, `B(i64), null] #[native] select n { 0 => `A, 1 => `B(n), _ => null };
    let c = |n: i64| -> [{x: i64}, `N] #[native] select n { 0 => {x: n}, _ => `N };
    let d = |n: i64| -> [List<i64>, Array<i64>] #[native] select n { 0 => [<n, 1>], _ => [n] };
    let e = |v: [`A, `B(i64), null]| -> i64 #[native] select v { `A => 1, `B(k) => k, null => 0 };
    let f = |q: [Array<string>, List<f64>]| -> i64 #[native] select q {
        Array<string> as s => array::len(s),
        List<f64> as l => 10 + list::len(l)
    };
    let g = |q: [(i64, i64), `A(i64), `B]| -> i64 #[native] select q {
        (i64, i64) as (x, y) => x + y,
        [`A(i64), `B] as w => select w { `A(k) => k * 100, `B => -1 }
    };
    let h = |q: [`A(i64), `B, string]| -> i64 #[native] select q {
        [`A(i64), `B] as _ => 7,
        string as s => str::len(s)
    };
    let m = |q: [Map<string, i64>, bytes, null]| -> i64 #[native] select q {
        Map<string, i64> as m => map::len(m),
        bytes as _ => -5,
        null => 0
    };
    let s = |q: [{a: i64}, List<i64>]| -> i64 #[native] select q {
        {a: i64} as r => r.a,
        List<i64> as l => list::len(l)
    };
    let i = |q: [(i64, i64), `A(i64), `B, {a: i64}]| -> i64 #[native] select q {
        (x, y) => x + y,
        `A(k) => k * 100,
        {a} => a,
        `B => -1
    };
    let eq = |p: [`A, `B(i64), null], q: [`A, `B(i64), null]| -> bool #[native] p == q;
    let show = |p| -> string #[native] "<[p]>";
    let arr = |xs: Array<[`A, `B(i64), null]>| -> Array<i64> #[native] array::map(xs, |x| select x {
        `A => 1,
        `B(k) => k,
        null => 0
    });
    (
        (e(`A), e(b(1)), e(b(5)), e(null), e(`B(9)), e(select a(1) { `A => `A, _ => null })),
        (f(["x", "y"]), f([<1.0, 2.0, 3.0>]), g((2, 3)), g(`A(4)), g(`B)),
        (h(`A(1)), h(`B), h("abcd"), m({"a" => 1, "b" => 2}), m(bytes:AA==), m(null)),
        (s({a: 6}), s([<1, 2>]), i((1, 2)), i(`A(3)), i(`B), i({a: 8})),
        (eq(`A, `A), eq(`A, null), eq(`B(1), `B(1)), eq(`B(1), `B(2)), eq(null, b(2))),
        (show(`B(2)), show(b(2)), show("s"), show(a(0)), show(c(0)), show(c(1)), show(d(0)), show(d(3))),
        arr([`A, `B(5), null])
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == r#"[[i64:1, i64:1, i64:0, i64:0, i64:9, i64:0], [i64:2, i64:13, i64:5, i64:400, i64:-1], [i64:7, i64:7, i64:4, i64:2, i64:-5, i64:0], [i64:6, i64:2, i64:3, i64:300, i64:-1, i64:8], [true, false, true, false, true], ["<`B(2)>", "<null>", "<s>", "<`A>", "<{x: 0}>", "<`N>", "<[<0, 1>]>", "<[3]>"], [i64:1, i64:5, i64:0]]"#); FuseExpect::Jit);

// A union that names a union typedef fuses as the flat union its names
// expand to: as a select's scrutinee, a kernel's parameter, a return and
// an element.
run!(select_named_union_members, r#"
{
    type L = [`A, `X];
    type M = [`B, `Y];
    type U = [L, M];
    type P = [`N(i64), `Z];
    let f = |u: [L, `Y]| select u { `A => 1, `X => 4, `Y => 5 };
    let g = |u: U| select u { `A => 1, `B => 2, `X => 4, `Y => 5 };
    let h = |u: [L, M]| select u { `A => 1, `B => 2, `X => 4, `Y => 5 };
    let p = |u: [P, `S(string)]| select u { `N(k) => k, `Z => 0, `S(s) => str::len(s) };
    let pick = |n: i64| -> [L, `Y] select n { 0 => `A, 1 => `X, _ => `Y };
    let arr = |xs: Array<[L, M]>| -> Array<i64> array::map(xs, |x| h(x));
    #[native] (
        (f(`A), f(`X), f(`Y), g(`A), g(`B), g(`X), g(`Y), h(`B), h(`Y)),
        (p(`N(7)), p(`Z), p(`S("abc"))),
        (f(pick(0)), f(pick(1)), f(pick(2)), arr([`Y, `A, `B, `X]))
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[[i64:1, i64:4, i64:5, i64:1, i64:2, i64:4, i64:5, i64:2, i64:5], [i64:7, i64:0, i64:3], [i64:1, i64:4, i64:5, [i64:5, i64:1, i64:2, i64:4]]]"); FuseExpect::Jit);

// A named union beside a null, a primitive and a recursive named union.
run!(select_named_union_mixed_members, r#"
{
    type L = [`A, `X];
    type K = [`A, i64];
    type T = [`Nil, `Cons(i64, T)];
    let o = |u: [L, null]| select u { `A => 1, `X => 4, null => 0 };
    let k = |u: [K, string]| select u { `A => -1, i64 as n => n, string as s => str::len(s) };
    let rec sum = |t: T| -> i64 select t { `Nil => 0, `Cons(h, r) => h + sum(r) };
    let w = |u: [T, `Y]| select u { `Y => -1, `Nil => 0, `Cons(h, r) => h + sum(r) };
    #[native] (
        (o(`A), o(`X), o(null)),
        (k(`A), k(9), k("abcd")),
        (w(`Y), w(`Nil), w(`Cons(2, `Cons(3, `Nil))))
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[[i64:1, i64:4, i64:0], [i64:-1, i64:9, i64:4], [i64:-1, i64:0, i64:5]]"); FuseExpect::Jit);

// A written type test whose predicate is a union of variants, over a
// union of variants, flat or named, with a payload, told by arity, beside
// a null and in a loop.
run!(select_variant_union_type_tests, r#"
{
    type L = [`A, `X];
    let inner = |l: L| select l { `A => 10, `X => 40 };
    let flat = |u: [`A, `X, `Y]| select u { [`A, `X] as l => inner(l), `Y => 5 };
    let named = |u: [L, `Y]| select u { L as l => inner(l), `Y => 5 };
    let pay = |u: [`A(i64), `X, `Y]| select u {
        [`A(i64), `X] as l => select l { `A(n) => n, `X => 40 },
        `Y => 5
    };
    let arity = |u: [`A, `A(i64), `Y]| select u {
        [`A(i64), `Y] as l => select l { `A(n) => n, `Y => 5 },
        `A => 0
    };
    let opt = |u: [`A, `X, `Y, null]| select u { [`A, `X] as l => inner(l), `Y => 5, null => 0 };
    let optn = |u: [`A, `X, `Y, null]| select u {
        [`A, null] as l => select l { `A => 10, null => 1 },
        `Y => 5,
        `X => 3
    };
    let arr = |xs: Array<[`A, `X, `Y]>| -> Array<i64> array::map(xs, |x| flat(x));
    #[native] (
        (flat(`A), flat(`X), flat(`Y), named(`A), named(`X), named(`Y)),
        (pay(`A(7)), pay(`X), pay(`Y), arity(`A), arity(`A(3)), arity(`Y)),
        (opt(`A), opt(`X), opt(`Y), opt(null), optn(`A), optn(`X), optn(`Y), optn(null)),
        arr([`Y, `A, `X])
    )
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[[i64:10, i64:40, i64:5, i64:10, i64:40, i64:5], [i64:7, i64:40, i64:5, i64:0, i64:3, i64:5], [i64:10, i64:40, i64:5, i64:0, i64:10, i64:3, i64:5, i64:1], [i64:5, i64:10, i64:40]]"); FuseExpect::Jit);

// A literal at an element of a tuple member of a union tests the element's
// value: its arm's predicate types the element by the literal alone
// (`bool`), and a null there is not `false`.
run!(
    select_false_at_a_nullable_element,
    r#"{
  let u = |x: [([bool, null], i64), bool]| select x { (false, n) => 0, _ => 3 };
  [u((null, 1)), u((false, 1)), u(true)]
}"#,
    i64s(&[3, 0, 3]);
    FuseExpect::Jit
);

run!(
    select_true_at_a_nullable_element,
    r#"{
  let u = |x: [([bool, null], i64), bool]| select x { (true, n) => 0, _ => 3 };
  [u((null, 1)), u((false, 1)), u((true, 1)), u(true)]
}"#,
    i64s(&[3, 3, 0, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_element_of_an_option,
    r#"{
  let u = |x: [([bool, null], i64), null]| select x { (false, n) => 0, _ => 3 };
  [u((null, 1)), u((true, 1)), u(null)]
}"#,
    i64s(&[3, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_element_beside_an_integer,
    r#"{
  let u = |x: [([bool, null], i64), i64]| select x { (false, n) => 0, _ => 3 };
  [u((null, 1)), u((true, 1)), u(5)]
}"#,
    i64s(&[3, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_an_element_holding_a_variant,
    r#"{
  let u = |x: [([bool, `C], i64), bool]| select x { (false, n) => 0, _ => 3 };
  [u((`C, 1)), u((true, 1)), u(true)]
}"#,
    i64s(&[3, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_element_beside_a_variant,
    r#"{
  let u = |x: [([bool, null], i64), `Z]| select x { (false, n) => 0, _ => 3 };
  [u((null, 1)), u((true, 1)), u(`Z)]
}"#,
    i64s(&[3, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_null_at_a_nullable_element,
    r#"{
  let u = |x: [([bool, null], i64), bool]| select x { (null, n) => 0, _ => 3 };
  [u((null, 1)), u((false, 1)), u(false)]
}"#,
    i64s(&[0, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_bool_element_of_an_option,
    r#"{
  let u = |x: [(bool, i64), null]| select x { (false, n) => 0, _ => 3 };
  [u((true, 1)), u(null)]
}"#,
    i64s(&[3, 3]);
    FuseExpect::Jit
);

run!(
    select_zero_at_a_nullable_element,
    r#"{
  let u = |x: [([i64, null], i64), bool]| select x { (0, n) => 0, _ => 3 };
  [u((null, 1)), u((5, 1)), u(true)]
}"#,
    i64s(&[3, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_u8_zero_at_a_nullable_element,
    r#"{
  let u = |x: [([u8, null], i64), bool]| select x { (u8:0, n) => 0, _ => 3 };
  [u((null, 1)), u((u8:0, 1)), u(true)]
}"#,
    i64s(&[3, 0, 3]);
    FuseExpect::Jit
);

run!(
    select_float_zero_at_a_nullable_element,
    r#"{
  let u = |x: [([f64, null], i64), bool]| select x { (0.0, n) => 0, _ => 3 };
  [u((null, 1)), u((0.0, 1)), u(true)]
}"#,
    i64s(&[3, 0, 3]);
    FuseExpect::Jit
);

// And so at a struct field, a nested tuple's element, a slice's element and
// a variant's payload.
run!(
    select_false_at_a_nullable_struct_field,
    r#"{
  let u = |x: [{a: [bool, null], b: i64}, i64]| select x { {a: false, b} => b, _ => 3 };
  [u({a: null, b: 1}), u({a: false, b: 1}), u({a: true, b: 1}), u(5)]
}"#,
    i64s(&[3, 1, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_field_of_a_partial_struct,
    r#"{
  let u = |x: [{a: [bool, null], b: i64}, i64]| select x { {a: false, ..} => 0, _ => 3 };
  [u({a: null, b: 1}), u({a: false, b: 1}), u(5)]
}"#,
    i64s(&[3, 0, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nested_nullable_element,
    r#"{
  let u = |x: [(([bool, null], i64), i64), i64]| select x { ((false, n), m) => n + m, _ => 3 };
  [u(((null, 1), 1)), u(((false, 1), 1)), u(5)]
}"#,
    i64s(&[3, 2, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_slice_element,
    r#"{
  let u = |x: [Array<[bool, null]>, i64]| select x { [false, ..] => 0, _ => 3 };
  [u([null]), u([false]), u([true]), u(5)]
}"#,
    i64s(&[3, 0, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_false_at_a_nullable_payload,
    r#"{
  let u = |x: [`A([bool, null], i64), i64]| select x { `A(false, n) => n, _ => 3 };
  [u(`A(null, 1)), u(`A(false, 1)), u(5)]
}"#,
    i64s(&[3, 1, 3]);
    FuseExpect::Jit
);

// An or-pattern of tuples or structs reads its words as the composite only
// where they are one: a value whose tag differs has no payload, an element
// past the length or of a member the arm does not take is none, and a
// payload or an element typed by the arm's predicate may be of another type.
run!(
    select_composite_or_pattern_at_a_payload,
    r#"{
  let u = |x: [`A((bool, bool)), i64]| #[native] select x { `A((false, _) | (true, true)) => 0, _ => 3 };
  [u(`A((false, true))), u(`A((true, false))), u(5)]
}"#,
    i64s(&[0, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_nullable_payload,
    r#"{
  let u = |x: [`A([(bool, bool), null]), i64]| #[native] select x { `A((false, _) | (true, true)) => 0, _ => 3 };
  [u(`A(null)), u(`A((false, true))), u(`A((true, false))), u(5)]
}"#,
    i64s(&[3, 0, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_payload_beside_a_variant,
    r#"{
  let u = |x: [`A((bool, i64)), `B]| #[native] select x { `A((false, 1) | (true, 2)) => 1, _ => 3 };
  [u(`A((false, 1))), u(`A((true, 1))), u(`B)]
}"#,
    i64s(&[1, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_nullable_element,
    r#"{
  let u = |x: [(([bool, null], i64), i64), bool]| #[native] select x { ((false, 1) | (true, 2), n) => n, _ => 3 };
  [u(((null, 1), 1)), u(((false, 1), 1)), u(((true, 2), 1)), u(((null, 2), 1)), u(true)]
}"#,
    i64s(&[3, 1, 1, 3, 3]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_an_element_of_an_option,
    r#"{
  let u = |x: [((bool, i64), i64), null]| #[native] select x { ((false, 1) | (true, 2), n) => n, _ => 0 };
  [u(null), u(((false, 1), 5)), u(((true, 1), 5))]
}"#,
    i64s(&[0, 5, 0]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_an_element_beside_a_bool,
    r#"{
  let u = |x: [((bool, i64), i64), bool]| #[native] select x { ((false, 1) | (true, 2), n) => n, _ => 0 };
  [u(true), u(((false, 1), 5)), u(((true, 1), 5))]
}"#,
    i64s(&[0, 5, 0]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_field_of_an_option,
    r#"{
  let u = |x: [{a: (bool, i64), b: i64}, null]| #[native] select x { {a: (false, 1) | (true, 2), b} => b, _ => 0 };
  [u(null), u({a: (false, 1), b: 5}), u({a: (true, 1), b: 5})]
}"#,
    i64s(&[0, 5, 0]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_slice_element,
    r#"{
  let u = |xs: Array<(i64, i64)>| #[native] select xs { [(1, _) | (2, _), ..] => 1, _ => 0 };
  [u([]), u([(1, 5)]), u([(3, 5)]), u([(2, 5), (1, 1)])]
}"#,
    i64s(&[0, 1, 0, 1]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_slice_suffix,
    r#"{
  let u = |xs: Array<(i64, i64)>| #[native] select xs { [.., (1, _) | (2, _)] => 1, _ => 0 };
  [u([]), u([(1, 5)]), u([(3, 5)]), u([(1, 1), (2, 5)])]
}"#,
    i64s(&[0, 1, 0, 1]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_an_exact_slice_element,
    r#"{
  let u = |xs: Array<(i64, i64)>| #[native] select xs { [(1, _) | (2, _)] => 1, _ => 0 };
  [u([]), u([(1, 5)]), u([(3, 5)]), u([(2, 5), (1, 1)])]
}"#,
    i64s(&[0, 1, 0, 0]);
    FuseExpect::Jit
);

run!(
    select_struct_or_pattern_at_a_slice_element,
    r#"{
  let u = |xs: Array<{a: bool, b: i64}>| #[native] select xs { [{a: false, b: 1} | {a: true, b: 2}, ..] => 1, _ => 0 };
  [u([]), u([{a: false, b: 1}]), u([{a: true, b: 1}])]
}"#,
    i64s(&[0, 1, 0]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_list_head,
    r#"{
  let u = |xs: List<(bool, i64)>| #[native] select xs { [<(false, 1) | (true, 2), ..>] => 1, _ => 0 };
  [u([<>]), u([<(false, 1)>]), u([<(true, 1)>])]
}"#,
    i64s(&[0, 1, 0]);
    FuseExpect::Jit
);

run!(
    select_composite_or_pattern_at_a_payload_another_case_shares,
    r#"{
  let u = |x: [`A((bool, i64)), `A((i64, i64)), i64]| #[native] select x { `A((false, 1) | (true, 2)) => 1, _ => 3 };
  [u(`A((false, 1))), u(`A((0, 1))), u(`A((true, 1))), u(5)]
}"#,
    i64s(&[1, 3, 3, 3]);
    FuseExpect::Jit
);

run!(
    hof_over_a_union_of_arrays_waits_for_its_source,
    r#"{
  let xs: [Array<_>, Array<i64>] = sys::time::after_idle(duration:10.ms, [1, 2, 3]);
  let ls: [List<_>, List<i64>] = sys::time::after_idle(duration:10.ms, [<1, 2, 3>]);
  let m = #[native] array::map(xs, |v| v + 1);
  let f = #[native] array::fold(xs, 0, |acc, v| acc + v);
  let k = #[native] array::filter(xs, |v| v > 1);
  let l = #[native] list::map(ls, |v| v * 2);
  [m[2]$, f, k[0]$, list::fold(l, 0, |a, v| a + v)]
}"#,
    i64s(&[4, 6, 2, 12]);
    FuseExpect::Jit
);

run!(
    hof_over_a_bottom_union_of_arrays_is_bottom,
    r#"{
  let xs: [Array<_>, Array<i64>] = never();
  let ls: [List<_>, List<i64>] = never();
  let map = #[native] array::map(xs, |v| v + 1);
  let fold = #[native] array::fold(xs, 0, |acc, v| acc + v);
  let flt = #[native] array::filter(xs, |v| v > 1);
  let list_map = #[native] list::map(ls, |v| v * 2);
  let t = sys::time::after_idle(duration:10.ms, null);
  [
    any(array::len(map), t ~ -1),
    any(fold, t ~ -2),
    any(array::len(flt), t ~ -3),
    any(list::len(list_map), t ~ -4)
  ]
}"#,
    i64s(&[-1, -2, -3, -4]);
    FuseExpect::Jit
);

run!(
    list_fold_direct_self_call_in_recursive_fn,
    r#"{
  type Tree = [`Leaf(i64), `Node(List<Tree>)];
  let rec sum = |t: Tree| -> i64 #[native] select t {
    `Leaf(n) => n,
    `Node(cs) => list::fold(cs, 0, |acc, c| acc + sum(c))
  };
  sum(`Node([<`Leaf(1), `Node([<`Leaf(2), `Leaf(3)>]), `Leaf(4)>]))
}"#,
    is(Value::I64(10));
    FuseExpect::Jit
);

run!(
    map_fold_direct_self_call_preserves_keyed_state,
    r#"{
  let empty: Map<string, Array<i64>> = {};
  let rec eval = |d: i64, m: Map<string, Array<i64>>, xs: Array<i64>| -> i64
    select d {
      0 => array::fold(xs, 0, |a, _| a + 1),
      _ => map::fold_kv(m, 0, |acc, _, v| acc + eval(0, empty, v))
    };
  let mut step = 0;
  step <- select step < 1 { true => step + 1, false => never() };
  let m: Map<string, Array<i64>> = select step {
    0 => {"a" => [1, 2], "b" => [1, 2, 3]},
    _ => {"b" => [1, 2], "c" => [1, 2, 3]}
  };
  let r = #[native] eval(1, m, []);
  let n = count(r);
  let t = sys::time::after_idle(duration:20.ms, null);
  t ~ (r, n)
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:5, i64:2]");
    FuseExpect::Jit
);

run!(
    fold_with_bottom_init_all_acc_shapes,
    r#"{
  type Bot = _;
  let xs = [1, 2, 3];
  let f_tup = { let b: Bot = never(); array::fold(xs, b, |a: (i64, i64), x| (a.0 + x, a.1 + 1)) };
  let f_str = { let b: Bot = never(); array::fold(xs, b, |a: string, x| "[a][x]") };
  let f_f64 = { let b: Bot = never(); array::fold(xs, b, |a: f64, x| a + 1.0) };
  let f_bool = { let b: Bot = never(); array::fold(xs, b, |a: bool, x| a && (x > 0)) };
  let f_i32 = { let b: Bot = never(); array::fold(xs, b, |a: i32, x| a + i32:1) };
  let t = sys::time::after_idle(duration:10.ms, null);
  [
    any(f_tup.0, t ~ -1),
    any(str::len(f_str), t ~ -2),
    any(cast<i64>(f_f64)$, t ~ -3),
    any(select f_bool { true => 1, false => 0 }, t ~ -4),
    any(cast<i64>(f_i32)$, t ~ -5)
  ]
}"#,
    i64s(&[-1, -2, -3, -4, -5]);
    FuseExpect::Jit
);

run!(
    qop_bool_result_error_path_parity,
    r#"{
  let check = |x: i64| -> [bool, Error<`Bad(i64)>] select x {
    0 => error(`Bad(x)),
    1 => true,
    _ => false
  };
  let mut step = 0;
  step <- select step < 2 { true => step + 1, false => never() };
  let dropped = #[native] {
    let b = check(step)$;
    select b { true => 1, false => 0 }
  };
  let mut caught = 0;
  let raised = {
    catch(e) caught <- e ~ (caught + 1);
    #[native] {
      let b = check(step)?;
      select b { true => 10, false => 20 }
    }
  };
  let mut out_d: Array<i64> = [];
  out_d <- dropped ~ array::push(out_d, dropped);
  let mut out_r: Array<i64> = [];
  out_r <- raised ~ array::push(out_r, raised);
  select array::len(out_d) == 2 && array::len(out_r) == 2 && caught == 1 {
    true => [out_d[0]$, out_d[1]$, out_r[0]$, out_r[1]$, caught],
    false => never()
  }
}"#,
    i64s(&[1, 0, 10, 20, 1]);
    FuseExpect::Jit
);

run!(
    annotated_wildcard_let_union_over_narrow_scalar,
    r#"{
  let g = |y: f64| -> f32 cast<f32>(y)$;
  let h = |y: f64| -> string "[y]";
  let f = |x: f64| -> f64 #[native] {
    let _: [f64, null] = (1.0 /? x)$;
    let _: [f32, null] = g(x);
    let _: [string, null] = h(x);
    x + 1.0
  };
  [cast<i64>(f(2.0))$, cast<i64>(f(0.0))$]
}"#,
    i64s(&[3, 1]);
    FuseExpect::Jit
);

run!(
    map_literal_and_ref_unorderable_key_clears_binding_to_bottom,
    r#"{
  let x = 1;
  let mut step = 0;
  step <- select step < 2 { true => step + 1, false => never() };
  let k: Error<Any> = select step {
    0 => error(1),
    1 => error(&x),
    _ => error(2)
  };
  let base: Map<Error<Any>, i64> = {error(1) => 42, error(2) => 99};
  let m = #[native] {k => 10};
  let r = #[native] base{k};
  let obs_m = any(step ~! map::len(m), step ~ -1);
  let obs_r = any(step ~! r$, step ~ -1);
  let mut out: Array<i64> = [];
  out <- step ~ array::push(out, obs_m * 1000 + obs_r);
  select array::len(out) { 3 => out, _ => never() }
}"#,
    i64s(&[1042, -1001, 1099]);
    FuseExpect::Jit
);

run!(
    never_with_arg_in_composite_arm,
    r#"{
  let f = |x: i64| -> Array<i64> #[native] select x > 0 {
    true => [x, x + 1],
    false => never([x])
  };
  let r = f(3);
  let b = f(0);
  let t = sys::time::after_idle(duration:10.ms, null);
  [r[0]$, r[1]$, any(array::len(b), t ~ -1)]
}"#,
    i64s(&[3, 4, -1]);
    FuseExpect::Jit
);

// A fold over a standing-bottom source keeps the source's stale-bottom tag
// even when `init` fires, so it does not overwrite a `<-` write on its
// binding; a fresh-bottom source still fires bottom.
run!(
    fold_over_stale_bottom_source_with_firing_init_stays_stale_bottom,
    r#"{
  let mut x = "a";
  x <- "b";
  let xs: Array<i64> = never();
  let ls: List<i64> = never();
  let ms: Map<string, i64> = never();
  let mut a: string = #[native] array::fold(xs, x, |acc, _| acc);
  let mut l: string = #[native] list::fold(ls, x, |acc, _| acc);
  let mut m: string = #[native] map::fold(ms, x, |acc, _| acc);
  a <- "ok_a";
  l <- "ok_l";
  m <- "ok_m";
  let mut step = 0;
  step <- select step < 2 { true => step + 1, false => never() };
  let dyn_xs: Array<i64> = select step { 0 => [1], 1 => never([step]), _ => [2] };
  let f = #[native] array::fold(dyn_xs, 10, |acc, v| acc + v);
  let obs = any(step ~! f, step ~ -1);
  let mut log: Array<i64> = [];
  log <- step ~ array::push(log, obs);
  select array::len(log) { 3 => (a, l, m, log), _ => never() }
}"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(v) if v.to_string() == r#"["ok_a", "ok_l", "ok_m", [i64:11, i64:-1, i64:12]]"#
    );
    FuseExpect::Jit
);

run!(
    stateless_list_fold_does_not_execute_callback_on_tainted_list,
    r#"{
        let x: i64 = never();
        let mut raised = false;
        let _ = {
            catch(e) raised <- e ~ true;
            #[native] {
                let l = [<x, 1>];
                list::fold(l, 0, |acc, _| {
                    let e: Result<i64, `Boom> = error(`Boom);
                    acc + e?
                })
            }
        };
        let t = sys::time::after_idle(duration:10.ms, null);
        t ~ raised
    }"#,
    is(Value::Bool(false));
    FuseExpect::Jit
);

run!(
    bound_key_distinguishes_captured_callees_in_deferred_collections,
    r#"{
        let mk = |f: fn(i64) -> i64| |xs: Array<i64>| #[native] array::map(xs, |x| f(x));
        let add1 = |x: i64| x + 1;
        let mul10 = |x: i64| x * 10;
        let g1 = mk(add1);
        let g2 = mk(mul10);
        (g1([1, 2, 3]), g2([1, 2, 3]))
    }"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(v) if v.to_string() == "[[i64:2, i64:3, i64:4], [i64:10, i64:20, i64:30]]"
    );
    FuseExpect::None
);
