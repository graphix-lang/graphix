use super::dense_deltas::run_delta;
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{Mode, as_i64s, prints},
};
use netidx_value::{ValArray, Value};

async fn acknowledgements(mode: Mode) -> Result<()> {
    for builtin in ["print", "println", "log"] {
        let code = format!(
            r#"{{
                let mut step = 0;
                step <- select step {{ s if s < 10 => s + 1, _ => never() }};
                let mut msg = never<string>();
                msg <- select step {{ 2 | 5 => step ~ "message", _ => never() }};
                let dest = select step {{ s if s < 4 => `Stdout, _ => `Stderr }};
                let done: null = {builtin}(#dest: dest, msg);
                done ~ step
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [3, 6], "{builtin}: {out}");
        match builtin {
            "print" => assert_eq!(out, "messagemessage"),
            "println" => assert_eq!(out, "message\nmessage\n"),
            "log" => {
                let lines: Vec<_> = out.lines().collect();
                assert_eq!(lines.len(), 2, "{out}");
                assert!(lines.iter().all(|s| s.ends_with(r#": "message""#)), "{out}");
            }
            _ => unreachable!(),
        }
    }
    Ok(())
}

modes!(acknowledgements);

/// Steps print in order; a block's statements are issued together, so
/// within one run its lines are unordered.
async fn seq_printing(mode: Mode) -> Result<()> {
    for (body, ordered) in [
        (r#"print("a"); println("b"); log("c"); go"#, true),
        (r#"{ println("a"); println("b"); log("c"); go }"#, false),
    ] {
        let code = format!(
            r#"{{
                let mut step = 0;
                step <- select step {{ s if s < 20 => s + 1, _ => never() }};
                let go = select step {{ 1 | 10 => step, _ => never() }};
                seq go {{ {body} }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [1, 10], "{body}: {out}");
        let lines: Vec<_> = out.lines().collect();
        let per_run = if ordered { 2 } else { 3 };
        assert_eq!(lines.len(), 2 * per_run, "{out}");
        for mut run in lines.chunks(per_run).map(|r| r.to_vec()) {
            if !ordered {
                run.sort();
            }
            let n = run.len();
            assert_eq!(
                &run[..n - 1],
                if ordered { &["ab"][..] } else { &["a", "b"] },
                "{out}"
            );
            assert!(run[n - 1].ends_with(r#": "c""#), "{out}");
        }
    }
    Ok(())
}

modes!(seq_printing);

async fn seq_printing_waits_for_message(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 12 => s + 1, _ => never() };
        let mut msg = never<string>();
        msg <- select step { 5 => "ready", _ => never() };
        let say = |s: string| -> null println(s);
        seq {
            {
                say(msg);
                step
            }
        }
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(values, [Value::I64(6)]);
    assert_eq!(out, "ready\n");
    Ok(())
}

modes!(seq_printing_waits_for_message);

/// The lines `out` holds, sorted: forked slots print unordered.
fn sorted_lines(out: &str) -> Vec<&str> {
    let mut lines: Vec<_> = out.lines().collect();
    lines.sort();
    lines
}

/// A printer acts at each fire of its message and at no entry of its arm
/// with the message standing: the messages fire once, at step 3, while the
/// arm runs; its first entry (step 1) and its re-entry (step 5) print
/// nothing.
async fn printers_act_once_per_fire(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 8 => s + 1, _ => never() };
        let c = select step { 1 | 3 | 5 => true, _ => false };
        let mut x = 5;
        x <- select step { 2 => 5, _ => never() };
        let mut y = "P5";
        y <- select step { 2 => "P5", _ => never() };
        let a = select c { true => dbg(#dest: `Stdout, x), false => 0 };
        let b = select c { true => { log(#dest: `Stdout, x); 1 }, false => 0 };
        let d = select c { true => { println(y); 2 }, false => 0 };
        (a, b, d) ~ step
    }"#;
    let (_, out) = run_delta(code, mode).await?;
    let lines = sorted_lines(&out);
    assert_eq!(lines.len(), 3, "{out}");
    assert_eq!(lines.iter().filter(|l| l.ends_with("dbg(x): 5")).count(), 1, "{out}");
    assert_eq!(
        lines.iter().filter(|l| !l.contains("dbg") && l.ends_with(": 5")).count(),
        1,
        "{out}"
    );
    assert!(lines.contains(&"P5"), "{out}");
    Ok(())
}

modes!(printers_act_once_per_fire);

/// `now` reads the clock at each fire of its trigger and at no entry of its
/// arm with the trigger standing: the trigger fires once, at step 3, while
/// the arm runs. The arm's first entry (step 1) has no sample and the select
/// is bottom; its re-entry (step 5) answers the sample of step 3.
async fn now_samples_once_per_trigger(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 8 => s + 1, _ => never() };
        let c = select step { 1 | 3 | 5 => true, _ => false };
        let mut x = 5;
        x <- select step { 2 => 5, _ => never() };
        select c {
            true => sys::time::now(x),
            false => datetime:"2000-01-01T00:00:00Z"
        }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    let unset = values[0].clone();
    let sampled: Vec<usize> = (0..values.len()).filter(|i| values[*i] != unset).collect();
    assert_eq!(values.len(), 8, "{values:?}");
    assert_eq!(sampled, [2, 4], "{values:?}");
    assert_eq!(values[2], values[4], "{values:?}");
    Ok(())
}

modes!(now_samples_once_per_trigger);

/// A tail recursion that prints is one native loop.
async fn printing_tail_loop_is_native(mode: Mode) -> Result<()> {
    let code = r#"{
        #[tail_recursive]
        let rec f = |n: i64, acc: i64| -> i64 #[native] select n {
            0 => acc,
            _ => {
                println(n);
                f(n - 1, acc + n)
            }
        };
        f(3, 0)
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(values, [Value::I64(6)]);
    // forked activations print when they run, in no set order
    let mut lines: Vec<&str> = out.lines().collect();
    if matches!(mode, Mode::Par | Mode::JitPar) {
        lines.sort_by(|a, b| b.cmp(a));
    }
    assert_eq!(lines, ["3", "2", "1"]);
    Ok(())
}

modes!(printing_tail_loop_is_native);

async fn dbg_fuses_under_native(mode: Mode) -> Result<()> {
    let code = r#"{
        let xs = [1, 2, 3];
        #[native] array::map(xs, |x| dbg(#dest: `Stdout, x * 2) + 1)
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    let mapped = Value::Array(ValArray::from_iter([3, 5, 7].map(Value::I64)));
    assert_eq!(values, [mapped]);
    let lines = sorted_lines(&out);
    assert_eq!(lines.len(), 3, "{out}");
    for (line, v) in lines.iter().zip(["2", "4", "6"]) {
        assert!(line.ends_with(&format!("dbg(x * 2): {v}")), "{out}");
    }
    Ok(())
}

modes!(dbg_fuses_under_native);

/// A call's arguments print in the order they are written when one of
/// them cannot fuse (`once`) and an earlier one prints.
async fn arguments_print_in_written_order(mode: Mode) -> Result<()> {
    let code = r#"{
        let a = 1;
        let b = 2;
        let f = |x: i64, y: i64| x + y;
        f(dbg(#dest: `Stdout, a), dbg(#dest: `Stdout, once(b)))
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(values, [Value::I64(3)]);
    // forked arguments print when they run, in no set order
    let lines = match mode {
        Mode::Par | Mode::JitPar => sorted_lines(&out),
        _ => out.lines().collect(),
    };
    assert_eq!(lines.len(), 2, "{out}");
    assert!(lines[0].ends_with("dbg(a): 1"), "{out}");
    assert!(lines[1].ends_with("dbg(once(b)): 2"), "{out}");
    Ok(())
}

modes!(arguments_print_in_written_order);

/// A builtin handed as a callback reports the argument it was called
/// with, in every engine and session.
async fn dbg_as_a_callback_reports_its_argument(mode: Mode) -> Result<()> {
    let code = r#"{
        let xs = [1, 2];
        let apply = |f: fn(#dest: `Stderr, x: i64) -> i64, x: i64|
            f(#dest: `Stderr, x);
        array::map(xs, |x| apply(dbg, x))
    }"#;
    let (_, out) = run_delta(code, mode).await?;
    assert_eq!(
        sorted_lines(&out),
        ["line: 4, column: 31 dbg(x): 1", "line: 4, column: 31 dbg(x): 2"],
        "{out}"
    );
    Ok(())
}

modes!(dbg_as_a_callback_reports_its_argument);

/// A change of `#dest` alone neither prints nor fires, fused or not.
async fn dest_alone_neither_prints_nor_fires(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 6 => s + 1, _ => never() };
        let d = select step { s if s < 3 => `Stdout, _ => `Stderr };
        let m = 7;
        #[native] dbg(#dest: d, m)
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(values, [Value::I64(7)]);
    assert_eq!(out.lines().count(), 1, "{out}");
    assert!(out.ends_with("dbg(m): 7\n"), "{out}");
    Ok(())
}

modes!(dest_alone_neither_prints_nor_fires);

/// A constant message in an arm entered after its root's first cycle never
/// prints, fused or not; one sampled on the scrutinee's delivery prints at
/// every entry.
async fn arm_entered_later_prints_no_constant(mode: Mode) -> Result<()> {
    for (message, expect) in [(r#""E""#, ""), (r#"c ~ "E""#, "E\nE\nE\n")] {
        let code = format!(
            r#"{{
            let mut step = 0;
            step <- select step {{ s if s < 8 => s + 1, _ => never() }};
            let c = select step {{ 1 | 3 | 5 => true, _ => false }};
            let r = select c {{ true => {{ println({message}); 1 }}, false => 0 }};
            r ~ step
        }}"#
        );
        let (_, out) = run_delta(&code, mode).await?;
        assert_eq!(out, expect, "{message}");
    }
    Ok(())
}

modes!(arm_entered_later_prints_no_constant);

// A print under a select arm whose message is a constant prints where the
// arm is taken in its root's first cycle, and nowhere else, fused or not:
// a later entry fires its trigger only through the scrutinee or the arm's
// binds, never through an untaken nested arm, an argument a function
// ignores, or a callee's own constant.
async fn arm_prints_a_constant_in_the_first_cycle_only(mode: Mode) -> Result<()> {
    for (code, prints) in [
        (
            r#"{
                let mut step = 0;
                step <- select step { s if s < 8 => s + 1, _ => never() };
                let f = |x: i64, y: i64| select x {
                    0 => dbg(#dest: `Stdout, select y { 0 => "zero", _ => "[x]" }),
                    _ => "other"
                };
                f(step % 2, 0)
            }"#,
            r#"line: 5, column: 46 dbg(select y { 0 => "zero", _ => "[x]" }): "zero"
"#,
        ),
        (
            r#"{
                let mut step = 0;
                step <- select step { s if s < 8 => s + 1, _ => never() };
                let p = |x: i64| { println("hi"); x + 1 };
                let f = |s: i64| select s { 0 => p(s), _ => -1 };
                f(step % 2)
            }"#,
            "hi\n",
        ),
    ] {
        let (_, out) = run_delta(code, mode).await?;
        assert_eq!(out, prints, "{code}");
    }
    Ok(())
}

modes!(arm_prints_a_constant_in_the_first_cycle_only);

// A whole float prints with its point, so what a plain print writes reads
// back as the float it printed: interpolation, `cast<string>` (a duration's
// seconds too) and a value of static type `Any` alike; a fraction, `-0.0`,
// a large float and the non-finite floats print in their shortest form.
const WHOLE_FLOAT_KEEPS_ITS_POINT: &str = r#"
{
  let u: [i64, f64] = 3.0;
  let a: Any = 3.0;
  let big = 1e20;
  let s = "[u]";
  let back: Result<f64, `ParseError(string)> = str::parse("[big]");
  (
    s, "[a]", "[f32:3.0]", "[-0.0]", "[0.5]", "[big]", "[[3.0, 0.5]]",
    cast<string>(u)$, cast<string>(f32:3.0)$, cast<string>(duration:3.s)$,
    "[1.0 / 0.0] [-1.0 / 0.0] [0.0 / 0.0]",
    cast<[i64, f64]>(s)$, cast<[i64, f64]>("[a]")$, back$ == big
  )
}
"#;

run!(
    whole_float_keeps_its_point,
    WHOLE_FLOAT_KEEPS_ITS_POINT,
    prints(
        r#"["3.0", "3.0", "3.0", "-0.0", "0.5", "100000000000000000000.0", "[3.0, 0.5]", "3.0", "3.0", "3.0", "inf -inf NaN", f64:3., f64:3., true]"#
    )
);

// A kernel interpolating a float part writes it as the node-walk does.
run!(
    fused_whole_float_keeps_its_point,
    r#"{
  let xs = [3.0, 0.5, -0.0, 1e20];
  #[native]
  array::map(xs, |x| "[x];[f32:2.0]")
}"#,
    prints(r#"["3.0;2.0", "0.5;2.0", "-0.0;2.0", "100000000000000000000.0;2.0"]"#)
);

/// The printers write a whole float with its point.
async fn printers_keep_a_whole_floats_point(mode: Mode) -> Result<()> {
    let code = r#"{
        let x = 3.0;
        let a = println(x);
        let b = println(f32:4.0);
        let c = println([5.0, 0.5]);
        (a, b, c) ~ 1
    }"#;
    let (_, out) = run_delta(code, mode).await?;
    assert_eq!(sorted_lines(&out), ["3.0", "4.0", "[5.0, 0.5]"], "{out}");
    Ok(())
}

modes!(printers_keep_a_whole_floats_point);
