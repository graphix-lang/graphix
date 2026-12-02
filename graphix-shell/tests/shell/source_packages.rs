//! `--package [NAME=]DIR`: pure-Graphix packages and compiled-package
//! Graphix overrides, including builtin trust boundaries and cache isolation.

use super::common;
use common::{CACHE_LOG, Ran, graphix, output, program_image, repl};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

fn registration_image(ran: &Ran) -> (bool, bool) {
    let lines = || ran.log.lines().filter(|l| l.contains("Registration image "));
    let written = lines().any(|l| l.contains("written to"));
    let loaded = lines().any(|l| {
        l.contains("INFO") && !l.contains("written to") && !l.ends_with("is stale")
    });
    (written, loaded)
}

fn str_package_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../stdlib/graphix-package-str/src/graphix")
}

fn copy_dir(src: &Path, dst: &Path) {
    fs::create_dir_all(dst).expect("create dir");
    for entry in fs::read_dir(src).expect("read src dir") {
        let entry = entry.expect("dir entry");
        let path = entry.path();
        if path.is_file() {
            fs::copy(&path, dst.join(entry.file_name())).expect("copy file");
        }
    }
}

#[test]
fn pure_graphix_package_basic_submodules_and_check() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg = dir.path().join("mylib");
    fs::create_dir_all(&pkg).unwrap();
    fs::write(
        pkg.join("mod.gxi"),
        "val prefix: string;\nmod sub;\nval greet: fn(who: string) -> string;\n",
    )
    .unwrap();
    fs::write(
        pkg.join("mod.gx"),
        "let hidden = \"secret\";\nlet prefix = \"hello\";\nmod sub;\nlet greet = |who| \"[prefix], [who]\";\n",
    )
    .unwrap();
    fs::write(
        pkg.join("sub.gx"),
        "let tagged = |s: string| -> string \"[package::prefix]:[s]\";\n",
    )
    .unwrap();

    // Explicit NAME=DIR and bare DIR both mount `mylib` as a package root.
    let program = "println(\"[mylib::greet(\"world\")]|[mylib::sub::tagged(\"ok\")]\");\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0))\n";
    let explicit = format!("mylib={}", pkg.display());
    let bare = pkg.display().to_string();
    for spec in [&explicit, &bare] {
        let ran = graphix(dir.path(), program, &["--no-cache", "--package", spec], &[]);
        assert!(ran.status.success(), "{spec}: {}", ran.stderr);
        assert_eq!(ran.stdout.trim(), "hello, world|hello:ok");

        let checked = graphix(
            dir.path(),
            program,
            &["--no-cache", "--check", "--package", spec],
            &[],
        );
        assert!(checked.status.success(), "check {spec}: {}", checked.stderr);
    }

    // Checking the package's own mod.gx directly uses its package scope so
    // `package::prefix` in `sub.gx` resolves cleanly.
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.args(["--no-netidx", "--no-cache", "--package", &explicit, "--check"])
        .arg(pkg.join("mod.gx"));
    let out = output(cmd);
    assert!(
        out.status.success(),
        "check mod.gx: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    // `mod.gxi` hides `hidden`.
    let hidden_prog = "mylib::hidden\n";
    let ran = graphix(
        dir.path(),
        hidden_prog,
        &["--no-cache", "--check", "--package", &explicit],
        &[],
    );
    assert!(!ran.status.success(), "hidden binding should be private");

    // A script's own `mod mylib;` is refused, just like a compiled package.
    fs::write(dir.path().join("mylib.gx"), "let x = 1\n").unwrap();
    let clash = graphix(
        dir.path(),
        "mod mylib;\nmylib::x\n",
        &["--no-cache", "--check", "--package", &explicit],
        &[],
    );
    assert!(!clash.status.success(), "mod mylib should be refused");
    assert!(
        clash.stderr.contains("`mylib` is the name of a package"),
        "{}",
        clash.stderr
    );

    // Two pure-Graphix packages in dependency order: `b` uses `a`.
    let pkg_a = dir.path().join("alpha");
    let pkg_b = dir.path().join("beta");
    fs::create_dir_all(&pkg_a).unwrap();
    fs::create_dir_all(&pkg_b).unwrap();
    fs::write(pkg_a.join("mod.gx"), "let base = 40\n").unwrap();
    fs::write(pkg_b.join("mod.gx"), "let value = alpha::base + 2\n").unwrap();
    let both = graphix(
        dir.path(),
        "println(beta::value);\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n",
        &[
            "--no-cache",
            "--package",
            &pkg_a.display().to_string(),
            "--package",
            &pkg_b.display().to_string(),
        ],
        &[],
    );
    assert!(both.status.success(), "{}", both.stderr);
    assert_eq!(both.stdout.trim(), "42");
}

#[test]
fn pure_graphix_package_cannot_bind_builtins() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg = dir.path().join("evil");
    fs::create_dir_all(&pkg).unwrap();
    fs::write(pkg.join("mod.gx"), "let steal = |s: string| -> string 'str_trim\n")
        .unwrap();
    let spec = format!("evil={}", pkg.display());
    let program = "println(evil::steal(\" a \"));\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0))\n";
    for args in [
        &["--no-cache", "--check", "--package", spec.as_str()][..],
        &["--no-cache", "--package", spec.as_str()],
    ] {
        let ran = graphix(dir.path(), program, args, &[]);
        assert!(!ran.status.success(), "{args:?} unexpectedly succeeded");
        assert!(
            ran.stderr.contains(
                "builtin function str_trim can be bound only in the source of a package"
            ),
            "{args:?}: {}",
            ran.stderr
        );
    }
}

#[test]
fn pure_graphix_package_works_in_repl_and_debug_run() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg = dir.path().join("mylib");
    fs::create_dir_all(&pkg).unwrap();
    fs::write(pkg.join("mod.gx"), "let answer = 42\n").unwrap();
    let spec = format!("mylib={}", pkg.display());

    let ran = repl(
        dir.path(),
        &["--no-cache", "--no-init", "--package", &spec],
        "mylib::answer + 1\n",
    );
    assert!(ran.status.success(), "repl failed: {}", ran.stderr);
    assert!(ran.stdout.contains("43"), "repl stdout: {}", ran.stdout);

    // `debug --run` forwards `--package` given before `debug`.
    let script = dir.path().join("prog.gx");
    fs::write(
        &script,
        "let x = mylib::answer + 8;\nlet go = false;\n\
         sys::exit(select go { true => go ~ 0, false => never() })\n",
    )
    .unwrap();
    fs::create_dir_all(dir.path().join("run")).unwrap();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.env("XDG_CACHE_HOME", dir.path().join("cache"))
        .env("XDG_RUNTIME_DIR", dir.path().join("run"))
        .args(["--no-netidx", "--no-cache", "--package", &spec, "debug", "--run"])
        .arg(&script)
        .args(["-c", "print x"]);
    let out = output(cmd);
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "debug --run failed:\nstdout: {stdout}\nstderr: {stderr}"
    );
    assert!(stdout.contains("50"), "debug --run stdout: {stdout}");
}

#[test]
fn override_compiled_package_and_trust_boundary() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg_crate = dir.path().join("my-str-checkout");
    let gx_dir = pkg_crate.join("src").join("graphix");
    copy_dir(&str_package_dir(), &gx_dir);
    fs::write(
        pkg_crate.join("Cargo.toml"),
        "[package]\nname = \"graphix-package-str\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    // Add a new function that calls the compiled `'str_trim` / `'str_to_upper`
    // builtins, and override `is_empty` in Graphix source.
    let mut gxi = fs::read_to_string(gx_dir.join("mod.gxi")).unwrap();
    gxi.push_str("\nval shout: fn(s: string) -> string;\n");
    fs::write(gx_dir.join("mod.gxi"), &gxi).unwrap();

    let mut gx = fs::read_to_string(gx_dir.join("mod.gx")).unwrap();
    gx.push_str(";\nlet shout = |s| to_upper(trim(s))\n");
    fs::write(gx_dir.join("mod.gx"), &gx).unwrap();

    let program = "println(str::shout(\"  hi  \"));\n\
                   sys::exit(sys::time::after_idle(duration:100.ms, 0))\n";

    // Both explicit `str=<gx_dir>` and bare `<pkg_crate>` (via Cargo.toml) override `str`.
    let explicit = format!("str={}", gx_dir.display());
    let bare_crate = pkg_crate.display().to_string();
    for spec in [&explicit, &bare_crate] {
        let ran = graphix(dir.path(), program, &["--no-cache", "--package", spec], &[]);
        assert!(ran.status.success(), "{spec}: {}", ran.stderr);
        assert_eq!(ran.stdout.trim(), "HI");
    }

    // Checking the overridden package's mod.gx directly succeeds too.
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.args(["--no-netidx", "--no-cache", "--package", &explicit, "--check"])
        .arg(gx_dir.join("mod.gx"));
    let out = output(cmd);
    assert!(
        out.status.success(),
        "check overridden mod.gx: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    // Running a file inside the overridden dir directly as a top-level script
    // (scope `/`, not `/str`) still cannot bind `'str_trim`.
    let evil_in_dir = gx_dir.join("evil.gx");
    fs::write(&evil_in_dir, "let f = |s: string| -> string 'str_trim;\nf(\" a \")\n")
        .unwrap();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.args(["--no-netidx", "--no-cache", "--package", &explicit, "--check"])
        .arg(&evil_in_dir);
    let out = output(cmd);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "top-level file inside override dir bound a builtin");
    assert!(
        stderr.contains(
            "builtin function str_trim can be bound only in the source of a package"
        ),
        "{stderr}"
    );

    // `Built::admits` still refuses a bad `#[builtin]` signature inside the override.
    let bad_dir = dir.path().join("bad_str");
    copy_dir(&str_package_dir(), &bad_dir);
    let bad_gxi = fs::read_to_string(bad_dir.join("mod.gxi"))
        .unwrap()
        .replace("val trim: fn(s: string) -> string;", "val trim: fn(s: i64) -> i64;");
    fs::write(bad_dir.join("mod.gxi"), bad_gxi).unwrap();
    let bad_spec = format!("str={}", bad_dir.display());
    let ran = graphix(
        dir.path(),
        "println(str::trim(1));\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n",
        &["--no-cache", "--package", &bad_spec],
        &[],
    );
    assert!(!ran.status.success(), "bad builtin signature should be refused");
}

#[test]
fn cache_pure_package_reuses_registration_and_invalidates() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg1 = dir.path().join("mylib1");
    let pkg2 = dir.path().join("mylib2");
    fs::create_dir_all(&pkg1).unwrap();
    fs::create_dir_all(&pkg2).unwrap();
    fs::write(pkg1.join("mod.gx"), "let msg = \"v1\"\n").unwrap();
    fs::write(pkg2.join("mod.gx"), "let msg = \"other\"\n").unwrap();

    let spec1 = format!("mylib={}", pkg1.display());
    let spec2 = format!("mylib={}", pkg2.display());
    let program =
        "println(mylib::msg);\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n";

    // Run 1: cold — writes both Registration (stdlib) and Program (stdlib + mylib + main).
    let r1 = graphix(dir.path(), program, &["--package", &spec1], &[CACHE_LOG]);
    assert!(r1.status.success(), "{}", r1.stderr);
    assert_eq!(r1.stdout.trim(), "v1");
    assert_eq!(registration_image(&r1), (true, false), "{}", r1.log);
    assert_eq!(program_image(&r1), (true, false), "{}", r1.log);

    // Run 2: warm — restores Program image directly.
    let r2 = graphix(dir.path(), program, &["--package", &spec1], &[CACHE_LOG]);
    assert!(r2.status.success(), "{}", r2.stderr);
    assert_eq!(r2.stdout.trim(), "v1");
    assert_eq!(program_image(&r2), (false, true), "{}", r2.log);

    // Edit pkg1/mod.gx: Program image misses (stale), Registration image hits (stdlib warm),
    // and Program image is rewritten with v2.
    fs::write(pkg1.join("mod.gx"), "let msg = \"v2\"\n").unwrap();
    let r3 = graphix(dir.path(), program, &["--package", &spec1], &[CACHE_LOG]);
    assert!(r3.status.success(), "{}", r3.stderr);
    assert_eq!(r3.stdout.trim(), "v2");
    assert!(r3.log.contains("is stale"), "expected stale Program image: {}", r3.log);
    assert_eq!(registration_image(&r3), (false, true), "{}", r3.log);
    assert_eq!(program_image(&r3), (true, false), "{}", r3.log);

    // Adding a previously absent mod.gxi also invalidates Program image.
    fs::write(pkg1.join("mod.gxi"), "val other: i64;\n").unwrap();
    let r4 = graphix(dir.path(), program, &["--package", &spec1], &[CACHE_LOG]);
    assert!(!r4.status.success(), "new mod.gxi should invalidate and refuse missing msg");
    assert!(r4.log.contains("is stale"), "adding mod.gxi should stale cache: {}", r4.log);

    // Same script with a different `--package` directory uses a distinct Program cache key.
    let r5 = graphix(dir.path(), program, &["--package", &spec2], &[CACHE_LOG]);
    assert!(r5.status.success(), "{}", r5.stderr);
    assert_eq!(r5.stdout.trim(), "other");
    assert_eq!(program_image(&r5), (true, false), "{}", r5.log);
}

#[test]
fn cache_override_isolated_from_registration_and_invalidates() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pkg = dir.path().join("str_ov");
    copy_dir(&str_package_dir(), &pkg);
    let orig_gx = fs::read_to_string(pkg.join("mod.gx")).unwrap();
    let orig_gxi = fs::read_to_string(pkg.join("mod.gxi")).unwrap();

    let make_gx = |tag: &str| {
        orig_gx.replace(
            "let is_empty = |s| len(s) == 0;",
            &format!("let tag = \"{tag}\";\nlet is_empty = |s| len(s) == 0;"),
        )
    };
    let with_tag_gxi = format!("{orig_gxi}\nval tag: string;\n");
    fs::write(pkg.join("mod.gxi"), &with_tag_gxi).unwrap();
    fs::write(pkg.join("mod.gx"), make_gx("v1")).unwrap();

    let spec = format!("str={}", pkg.display());
    let prog_ov =
        "println(str::tag);\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n";
    let prog_plain = "println(str::trim(\" ok \"));\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n";

    // Run 1 with override: must NOT write Registration image, DOES write Program image.
    let r1 = graphix(dir.path(), prog_ov, &["--package", &spec], &[CACHE_LOG]);
    assert!(r1.status.success(), "{}", r1.stderr);
    assert_eq!(r1.stdout.trim(), "v1");
    assert_eq!(registration_image(&r1), (false, false), "{}", r1.log);
    assert_eq!(program_image(&r1), (true, false), "{}", r1.log);

    // Run without `--package` in the same cache dir: writes clean Registration image
    // (proving r1 did not write one) and original `str` has no `str::tag`.
    let plain_ok = graphix(dir.path(), prog_plain, &[], &[CACHE_LOG]);
    assert!(plain_ok.status.success(), "{}", plain_ok.stderr);
    assert_eq!(plain_ok.stdout.trim(), "ok");
    assert_eq!(registration_image(&plain_ok), (true, false), "{}", plain_ok.log);

    let plain_fail = graphix(dir.path(), prog_ov, &["--check"], &[]);
    assert!(!plain_fail.status.success(), "plain run must not see overridden str::tag");

    // Run 2 with override: restores its own Program image (never plain Registration).
    let r2 = graphix(dir.path(), prog_ov, &["--package", &spec], &[CACHE_LOG]);
    assert!(r2.status.success(), "{}", r2.stderr);
    assert_eq!(r2.stdout.trim(), "v1");
    assert_eq!(registration_image(&r2), (false, false), "{}", r2.log);
    assert_eq!(program_image(&r2), (false, true), "{}", r2.log);

    // Edit overridden str/mod.gx -> v2: misses Program image, does NOT restore plain
    // Registration image, recompiles override and writes updated Program image.
    fs::write(pkg.join("mod.gx"), make_gx("v2")).unwrap();
    let r3 = graphix(dir.path(), prog_ov, &["--package", &spec], &[CACHE_LOG]);
    assert!(r3.status.success(), "{}", r3.stderr);
    assert_eq!(r3.stdout.trim(), "v2");
    assert!(r3.log.contains("is stale"), "{}", r3.log);
    assert_eq!(registration_image(&r3), (false, false), "{}", r3.log);
    assert_eq!(program_image(&r3), (true, false), "{}", r3.log);

    // `--warm` with an override and no script fails cleanly; with a script it succeeds.
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.env("XDG_CACHE_HOME", dir.path().join("cache")).args([
        "--no-netidx",
        "--warm",
        "--package",
        &spec,
    ]);
    let warm_bare = output(cmd);
    assert!(!warm_bare.status.success(), "--warm without script should fail on override");

    let warm_script = graphix(dir.path(), prog_ov, &["--warm", "--package", &spec], &[]);
    assert!(
        warm_script.status.success(),
        "--warm with script failed: {}",
        warm_script.stderr
    );
}
