//! An instance is typed from its definition's check table and decides
//! nothing its call's check left open: the elaboration audit stays silent.

use super::common;
use common::graphix;

#[test]
fn collection_instances_substitute() {
    let dir = tempfile::tempdir().expect("tempdir");
    let program = "sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                   let a = array::map([1, 2], |x| x + 1);\n\
                   let b = array::fold([1, 2, 3], 0, |acc, x| acc + x);\n\
                   let c = list::map(list::from_array([1, 2]), |x| x * 3);\n\
                   (a, b, c)\n";
    let ran =
        graphix(dir.path(), program, &["--no-cache"], &[("GRAPHIX_ELAB_AUDIT", "1")]);
    assert!(ran.status.success(), "{}", ran.stderr);
    assert_eq!(
        ran.stdout.lines().last(),
        Some("([2, 3], 6, [<3, 6>])"),
        "{}",
        ran.stdout
    );
    assert!(!ran.stderr.contains("ELAB-AUDIT"), "{}", ran.stderr);
}

/// A cell a call's check left open beside a decided member of its union
/// is open in the instance too: the instance's result narrows nothing.
#[test]
fn an_instance_leaves_open_what_its_call_left_open() {
    let dir = tempfile::tempdir().expect("tempdir");
    let program = "type P<'p, 'q> = [Array<'p>, Array<'q>];\n\
                   let f = |k: fn(q: P<'b, 'a>) -> i64, y: 'a| k;\n\
                   let g = |t| f(|q| 7, t);\n\
                   let r = g(1.5);\n\
                   let s = g(\"s\");\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                   (r([1.5]), s([\"s\"]))\n";
    let ran =
        graphix(dir.path(), program, &["--no-cache"], &[("GRAPHIX_ELAB_AUDIT", "1")]);
    assert!(ran.status.success(), "{}", ran.stderr);
    assert_eq!(ran.stdout.lines().last(), Some("(7, 7)"), "{}", ran.stdout);
    assert!(!ran.stderr.contains("ELAB-AUDIT"), "{}", ran.stderr);
}

/// A site's return that holds a union lower bound member by member takes
/// an instance's equal union as the same bound: the build narrows nothing.
#[test]
fn an_instance_returning_the_sites_union_narrows_nothing() {
    let dir = tempfile::tempdir().expect("tempdir");
    let program = "type B<'p> = Abstract<'p>;\n\
                   let t = sys::time::timer(duration:10.ms, false);\n\
                   let go = |t| {\n\
                     let mut x = never();\n\
                     let mut b = B([x]);\n\
                     b <- B(x);\n\
                     let v = b.0;\n\
                     x <- t ~ 1;\n\
                     println(array::map([v], |e| e));\n\
                     null\n\
                   };\n\
                   go(t);\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0))\n";
    let ran =
        graphix(dir.path(), program, &["--no-cache"], &[("GRAPHIX_ELAB_AUDIT", "1")]);
    assert!(ran.status.success(), "{}", ran.stderr);
    assert_eq!(
        ran.stdout.lines().collect::<Vec<_>>(),
        ["[[1]]", "[1]"],
        "{}",
        ran.stdout
    );
    assert!(!ran.stderr.contains("ELAB-AUDIT"), "{}", ran.stderr);
}

/// A declared variable an instance's body reads the bound of stays as its
/// call's check left it: the instance's result narrows nothing.
#[test]
fn a_read_of_a_declared_variables_bound_narrows_nothing() {
    let dir = tempfile::tempdir().expect("tempdir");
    let program = "let w = |u| {\n\
                     let r = 'a: {n: i64} |s: 'a| s.n;\n\
                     let v = |q| r;\n\
                     v(u)\n\
                   };\n\
                   let f = w(0);\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0));\n\
                   f({n: 5})\n";
    let ran =
        graphix(dir.path(), program, &["--no-cache"], &[("GRAPHIX_ELAB_AUDIT", "1")]);
    assert!(ran.status.success(), "{}", ran.stderr);
    assert_eq!(ran.stdout.lines().last(), Some("5"), "{}", ran.stdout);
    assert!(!ran.stderr.contains("ELAB-AUDIT"), "{}", ran.stderr);
}

/// A builtin called through a function value builds as its direct call
/// does: its unread quantifier settles at the call's run, never by a
/// refusal the check did not make.
#[test]
fn a_builtin_called_through_a_function_value_builds() {
    let dir = tempfile::tempdir().expect("tempdir");
    for binds in [
        "let f = sys::net::publish;",
        "let f = (sys::net::publish, 1).0;",
        "let mk = || sys::net::publish;\n  let f = mk();",
    ] {
        let program = format!("seq {{\n  {binds}\n  f(\"/local/x\", 10)\n}}\n");
        let ran = graphix(
            dir.path(),
            &program,
            &["--no-cache", "--expand"],
            &[("GRAPHIX_ELAB_AUDIT", "1")],
        );
        assert!(ran.status.success(), "{binds}: {}", ran.stderr);
        assert!(!ran.stderr.contains("ELAB-AUDIT"), "{binds}: {}", ran.stderr);
    }
}
