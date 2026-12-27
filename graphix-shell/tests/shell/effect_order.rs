//! A composite literal's effects run in written order, in the node-walk
//! as in a fused kernel.

use super::common;
use common::graphix;

/// The values `program` logs through `dbg`, in order, with fusion on and
/// off.
fn dbg_order(program: &str) -> [Vec<String>; 2] {
    let run = |args: &[&str]| {
        let dir = tempfile::tempdir().expect("tempdir");
        let ran = graphix(dir.path(), program, args, &[]);
        format!("{}{}{}", ran.stdout, ran.stderr, ran.log)
            .lines()
            .filter_map(|l| l.split_once("dbg(").map(|(_, r)| r))
            .filter_map(|r| r.rsplit_once(": ").map(|(_, v)| v.trim().to_string()))
            .collect::<Vec<_>>()
    };
    [run(&["--no-cache"]), run(&["--no-cache", "--no-fusion"])]
}

#[test]
fn map_literal_entries_run_in_written_order() {
    let program = "let f = |x: i64| {dbg(x) => dbg(x + 1), dbg(x + 2) => dbg(x + 3)};\n\
                   let r = f(10);\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                   r\n";
    let [fused, walked] = dbg_order(program);
    assert_eq!(fused, ["10", "11", "12", "13"]);
    assert_eq!(walked, ["10", "11", "12", "13"]);
}

#[test]
fn struct_literal_and_with_fields_run_in_written_order() {
    let struct_prog = "let f = |x: i64| {z: dbg(x), a: dbg(x + 1), m: dbg(x + 2)};\n\
                       let r = f(10);\n\
                       sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                       r\n";
    let [fused, walked] = dbg_order(struct_prog);
    assert_eq!(fused, ["10", "11", "12"]);
    assert_eq!(walked, ["10", "11", "12"]);

    let with_prog = "let base = {a: 0, m: 0, z: 0};\n\
                     let f = |x: i64| {base with z: dbg(x), a: dbg(x + 1)};\n\
                     let r = f(20);\n\
                     sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                     r\n";
    let [fused, walked] = dbg_order(with_prog);
    assert_eq!(fused, ["20", "21"]);
    assert_eq!(walked, ["20", "21"]);
}

#[test]
fn struct_literal_and_with_raises_and_writes_run_in_written_order() {
    let program = r#"
let n = 1;
let name = |e: string| select e { s if str::contains(#part: "remainder", s) => "z rem", _ => "a div" };
let mut s = []; let mut w = [];
let rs = { catch(e) s <- e ~ array::push(s, name("[e]")); {z: (n %? 0)?, a: (n /? 0)?} };
let base = {z: 0, a: 0};
let rw = { catch(e) w <- e ~ array::push(w, name("[e]")); {base with z: (n %? 0)?, a: (n /? 0)?} };
let mut xs = "none"; let mut xw = "none";
let ws = {z: { xs <- n ~ "first"; 1 }, a: { xs <- n ~ "second"; 2 }};
let ww = {base with z: { xw <- n ~ "first"; 1 }, a: { xw <- n ~ "second"; 2 }};
let done = sys::time::after_idle(duration:100.ms, 0);
println("struct=[done ~ s] with=[done ~ w] xs=[done ~ xs] xw=[done ~ xw] vals=[done ~ (ws.a, ws.z, ww.a, ww.z)]");
sys::exit(sys::time::after_idle(duration:200.ms, 0))
"#;
    let want = r#"struct=["z rem", "a div"] with=["z rem", "a div"] xs=second xw=second vals=(2, 1, 2, 1)"#;
    for args in [&["--no-cache"][..], &["--no-cache", "--no-fusion"]] {
        let dir = tempfile::tempdir().expect("tempdir");
        let ran = graphix(dir.path(), program, args, &[]);
        assert!(
            ran.stdout.contains(want),
            "args={args:?} stdout={} stderr={}",
            ran.stdout,
            ran.stderr
        );
    }
}

/// A `dbg` whose argument a seq step's lowering rewrote names no lowered
/// expression: its id differs from run to run.
#[test]
fn dbg_in_a_seq_step_names_no_lowered_expression() {
    let program = "let r = seq { dbg(i64:7) };\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                   r\n";
    for args in [&["--no-cache"][..], &["--no-cache", "--no-fusion"]] {
        let dir = tempfile::tempdir().expect("tempdir");
        let ran = graphix(dir.path(), program, args, &[]);
        let out = format!("{}{}{}", ran.stdout, ran.stderr, ran.log);
        let line = out.lines().find(|l| l.contains("dbg")).expect(&out);
        assert!(line.ends_with("dbg: 7") && !line.contains('#'), "{line}");
    }
}
