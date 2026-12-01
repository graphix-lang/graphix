//! A script's top level is the root, `/`, in the run as in the check:
//! `self::` and `package::` name its own names, a block inside it is no
//! package of its own, and a module named like a package is a duplicate
//! in both.

use super::common;
use common::graphix;
use std::fs;

const EXIT: &str = "sys::exit(sys::time::after_idle(duration:100.ms, 0));\n";

/// `--check`'s and the run's outcome for `main` (with `files` beside
/// it): `Ok(stdout)` or `Err(stderr)` for each.
fn verdicts(main: &str, files: &[(&str, &str)]) -> [Result<String, String>; 2] {
    let dir = tempfile::tempdir().expect("tempdir");
    for (name, text) in files {
        let path = dir.path().join(name);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("a dir for the module");
        }
        fs::write(path, text).expect("write module");
    }
    let go = |args: &[&str]| {
        let ran = graphix(dir.path(), main, args, &[]);
        match ran.status.success() {
            true => Ok(ran.stdout),
            false => Err(ran.stderr),
        }
    };
    [go(&["--no-cache", "--check"]), go(&["--no-cache"])]
}

fn accepted(case: &str, main: &str, files: &[(&str, &str)], prints: &str) {
    let [check, run] = verdicts(main, files);
    check.unwrap_or_else(|e| panic!("{case}: --check refused: {e}"));
    let out = run.unwrap_or_else(|e| panic!("{case}: the run refused: {e}"));
    assert!(out.contains(prints), "{case}: printed {out}");
}

#[test]
fn self_names_the_scripts_top_level() {
    accepted(
        "self-value",
        &format!("let a = 41;\n{EXIT}println(\"[self::a + 1]\")\n"),
        &[],
        "42",
    );
    accepted(
        "self-type",
        &format!("type T = i64;\nlet x: self::T = 41;\n{EXIT}println(\"[x + 1]\")\n"),
        &[],
        "42",
    );
    accepted(
        "self-use",
        &format!("mod m;\nuse self::m::x;\n{EXIT}println(\"[x + 1]\")\n"),
        &[("m.gx", "let x = 41\n")],
        "42",
    );
    accepted(
        "package-sibling",
        &format!("mod m0;\nmod m1;\n{EXIT}println(\"[m1::f(1)]\")\n"),
        &[
            ("m0.gx", "let k0 = 41\n"),
            ("m1.gx", "let f = |x: i64| -> i64 package::m0::k0 + x\n"),
        ],
        "42",
    );
}

#[test]
fn a_block_is_in_the_scripts_package() {
    accepted(
        "block-impl",
        &format!(
            "type Key = Abstract<i64>;\n\
             let out = {{ impl Eq for Key {{ let eq = |a, b| a.0 % 10 == b.0 % 10 }}; Key(1) == Key(11) }};\n\
             {EXIT}println(\"[out]\")\n"
        ),
        &[],
        "true",
    );
    accepted(
        "block-package",
        &format!(
            "let x = 1;\nlet y = {{ let x = \"s\"; package::x + 1 }};\n{EXIT}println(\"[y]\")\n"
        ),
        &[],
        "2",
    );
}

#[test]
fn a_module_named_like_a_package_is_refused() {
    let [check, run] = verdicts(
        &format!("mod str;\n{EXIT}println(\"[str::x]\")\n"),
        &[("str.gx", "let x = 41\n")],
    );
    for (mode, r) in [("--check", check), ("the run", run)] {
        let e = r.err().unwrap_or_else(|| panic!("{mode} accepted a second `str`"));
        assert!(e.contains("`str` is the name of a package"), "{mode}: {e}");
    }
}

#[test]
fn a_root_duplicate_names_the_top_level() {
    let [check, _] = verdicts("type T = i64;\ntype T = string;\n0\n", &[]);
    let e = check.expect_err("--check accepted a duplicate type");
    assert!(e.contains("T is already defined at the top level"), "{e}");
}

/// A module that writes a holder name of the script's top level through
/// `package::` makes it written there, so the top level's reads of the
/// other name agree whether they stand before or after `mod m`.
#[test]
fn a_module_writes_a_holder_through_package() {
    let holder = "let s = {f: |x| x};\nlet (a, b) = (s, s);\nlet w = b.f(\"w\");\n";
    let reads = "let z = b.f(\"z\");\n";
    let write = "never<{f: fn(x: i64) -> i64}>();\n";
    for after in [false, true] {
        let (before, after_) = if after { ("", reads) } else { (reads, "") };
        let main = format!(
            "{holder}{before}package::a <- {write}{after_}{EXIT}println(\"[w] [z] [a.f(1)]\")\n"
        );
        let case = format!("same module package path, reads after write: {after}");
        accepted(&case, &main, &[], "w z 1");
    }
    let main = format!("{holder}mod m;\n{EXIT}println(\"[w] [m::n]\")\n");
    let by_path = "package::a <- never<{f: fn(x: i64) -> i64}>();\n\
                   let n = package::a.f(1)\n";
    let by_use = "use package::a;\na <- never<{f: fn(x: i64) -> i64}>();\n\
                  let n = a.f(1)\n";
    for (case, m) in [("cross-module path", by_path), ("cross-module use", by_use)] {
        refused(
            case,
            &main,
            &[("m.gx", m)],
            "belongs to the root module, not this module",
        );
    }
}

/// A module below the root writing one of its own holder names through
/// `package::` and its path makes it written there, and so does a
/// `self::` write in the holder's own block: the reads of the other name
/// agree wherever they stand. A child module writing through `package::`
/// is refused.
#[test]
fn a_holder_written_through_self_or_its_package_path() {
    let holder = "let s = {f: |x| x};\nlet (a, b) = (s, s);\nlet w = b.f(\"w\");\n";
    let reads = "let z = b.f(\"z\");\n";
    let write = "never<{f: fn(x: i64) -> i64}>();\n";
    let main = format!("mod p;\n{EXIT}println(p::out)\n");
    for after in [false, true] {
        let (before, after_) = if after { ("", reads) } else { (reads, "") };
        let p = format!(
            "{holder}{before}package::p::a <- {write}{after_}let out = \"[w] [z] [a.f(1)]\"\n"
        );
        let case = format!("package path, reads after the write: {after}");
        accepted(&case, &main, &[("p.gx", &p)], "w z 1");
        let main = format!(
            "{holder}{before}self::a <- {write}{after_}{EXIT}println(\"[w] [z] [a.f(1)]\")\n"
        );
        let case = format!("self, reads after the write: {after}");
        accepted(&case, &main, &[], "w z 1");
    }
    let m = format!("package::p::a <- {write}let n = package::p::a.f(1)\n");
    let p = format!("{holder}mod m;\nlet out = \"[w] [m::n]\"\n");
    refused(
        "child writes parent through package path",
        &main,
        &[("p.gx", &p), ("p/m.gx", &m)],
        "belongs to module p, not this module",
    );
}

fn refused(case: &str, main: &str, files: &[(&str, &str)], says: &str) {
    let [check, _] = verdicts(main, files);
    let e = check.err().unwrap_or_else(|| panic!("{case}: --check passed"));
    assert!(e.contains(says), "{case}: refused with {e}");
}

/// Taking a writable reference to another module's binding through a
/// `package::` alias is refused, from parent and sibling alike.
#[test]
fn a_write_through_a_package_alias_names_the_modules_let() {
    let m = ("m.gx", "let s = {g: |x| x};\nlet j = s.g;\nlet w = s.g\n");
    let uses = format!("{EXIT}println((m::j(1), m::j(\"s\")))\n");
    refused(
        "parent",
        &format!(
            "mod m;\nuse package::m as q;\nlet r = &mut q::j;\n*r <- |x: i64| x + 1;\n{uses}"
        ),
        &[m],
        "cannot take a writable reference (&mut) to `j`: it belongs to module m",
    );
    refused(
        "sibling",
        &format!("mod m;\nmod n;\n{uses}"),
        &[
            m,
            ("n.gx", "use package::m as q;\nlet r = &mut q::j;\n*r <- |x: i64| x + 1\n"),
        ],
        "cannot take a writable reference (&mut) to `j`: it belongs to module m",
    );
    refused(
        "sibling-other",
        &format!("mod m;\nmod n;\n{uses}"),
        &[
            m,
            ("n.gx", "use package::m as q;\nlet r = &mut q::w;\n*r <- |x: i64| x + 1\n"),
        ],
        "cannot take a writable reference (&mut) to `w`: it belongs to module m",
    );
}

/// A function body compiles after the lets it writes are checked: a write
/// in one through `self::`, `package::`, or under a nested block's glob
/// that does not provide the name makes its let one instance, so a write
/// at one type runs. Cross-module writes through `super::` are refused.
#[test]
fn a_function_body_s_write_makes_its_let_one_instance() {
    let holder = "let s = {f: |x| x};\nlet j = s.f;\n";
    let shows = format!("{EXIT}println((j(1), g(1)))\n");
    for (case, write) in [("self", "self::j"), ("package", "package::j")] {
        let main = format!(
            "{holder}let g = |v: i64| {{ {write} <- |x: i64| x + 1; v }};\n{shows}"
        );
        // CR claude for claude: [test-gap/low] The printed value checked here, "(1,
        // 1)", is what the program prints in its first cycle, before the write lands.
        // The test therefore passes whether or not the write ever takes effect; today
        // "(2, 1)" follows. The same holds for the super, &mut super and import cases
        // below. The "nested glob over a lambda" case checks "1", which its own
        // `println(g(1))` prints whatever `f` becomes. Check the line after the write
        // lands: "(2, 1)", and "2" for the lambda case. probe:
        // design/review-2026-11-16/repro/tests-shell-compiler-a-write-effect-unpinned.gx
        // (tests-shell-compiler-a-06)
        accepted(case, &main, &[], "(1, 1)");
    }
    let main = format!(
        "{holder}let r = {{ use array::*; let g = |v: i64| {{ j <- |x: i64| x + 1; v }}; \
         g(1) }};\n{EXIT}println((j(1), r))\n"
    );
    accepted("nested glob", &main, &[], "(1, 1)");
    let main = format!(
        "let f = |x| x;\n{{ use array::*; let g = |v: i64| {{ f <- |x: i64| x + 1; v }}; \
         println(g(1)) }};\n{EXIT}println(f(1))\n"
    );
    accepted("nested glob over a lambda", &main, &[], "1");
    let main = format!("{holder}mod m;\n{EXIT}println((j(1), m::n))\n");
    for (case, m) in [
        ("super", "let g = |v: i64| { super::j <- |x: i64| x + 1; v };\nlet n = g(1)\n"),
        (
            "&mut super",
            "let g = |v: i64| { let r = &mut super::j; *r <- |x: i64| x + 1; v };\n\
             let n = g(1)\n",
        ),
        (
            "import",
            "use super::j;\nlet g = |v: i64| { j <- |x: i64| x + 1; v };\nlet n = g(1)\n",
        ),
    ] {
        refused(
            case,
            &main,
            &[("m.gx", m)],
            "belongs to the root module, not this module",
        );
    }
}

/// `use super::db` and `use package::db` at a script's root import a
/// top-level binding named `db` (never the `db` package), and refuse
/// when no such binding exists.
#[test]
fn a_super_or_package_use_of_a_package_named_binding_imports_the_binding() {
    let main = format!("let db = 42;\nmod a;\n{EXIT}println(a::k)\n");
    for (case, a) in [
        ("super", "use super::db;\nlet k = db + 1\n"),
        ("package", "use package::db;\nlet k = db + 1\n"),
    ] {
        accepted(case, &main, &[("a.gx", a)], "43");
    }
    let no_bind = format!("mod a;\n{EXIT}println(a::k)\n");
    refused(
        "super missing binding",
        &no_bind,
        &[("a.gx", "use super::db;\nlet k = 1\n")],
        "use: no `db`",
    );
    refused(
        "super path into package",
        &no_bind,
        &[("a.gx", "let k = super::sys::fs::read_all(\"x\")\n")],
        "no module `sys` in `/`",
    );
    let dyn_top = format!(
        "let str = 42;\n\
         let s_val = mod m1 dynamic {{\n\
             sig {{ use super::str; val v: i64 }};\n\
             source \"let v = str\"\n\
         }};\n\
         let s_pkg = mod m2 dynamic {{\n\
             sig {{ use super::str; val v: i64 }};\n\
             source \"let v = str::len(\\\"abc\\\")\"\n\
         }};\n\
         let ok = select s_val {{ error as _ => false, null as _ => m1::v == 42 }};\n\
         let bad = select s_pkg {{ error as _ => true, null as _ => false }};\n\
         {EXIT}println(ok && bad)\n"
    );
    accepted("dynamic top-level super::str", &dyn_top, &[], "true");
    let dyn_missing = format!(
        "let st = mod m dynamic {{\n\
             sig {{ use super::sys; val v: i64 }};\n\
             source \"let v = 1\"\n\
         }};\n\
         {EXIT}println(st)\n"
    );
    refused(
        "dynamic top-level super::sys without binding",
        &dyn_missing,
        &[],
        "the sig imports `sys`, which nothing above this module declares",
    );
}
