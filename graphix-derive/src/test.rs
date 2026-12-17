use super::*;
use std::sync::atomic::{AtomicU64, Ordering};

static NEXT_ID: AtomicU64 = AtomicU64::new(0);

struct TempDir(PathBuf);

impl TempDir {
    fn new(tag: &str) -> Self {
        let n = NEXT_ID.fetch_add(1, Ordering::Relaxed);
        let dir = env::temp_dir()
            .join(format!("graphix-derive-{tag}-{}-{n}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        Self(dir)
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn minimal_crate(root: PathBuf, name: &str) -> Crate {
    std::fs::create_dir_all(root.join("src/graphix")).unwrap();
    std::fs::write(root.join("src/lib.rs"), "").unwrap();
    std::fs::write(root.join("build.rs"), "").unwrap();
    let doc = "[package]\nname = \"graphix-package-ok\"\n\
               [build-dependencies]\ngraphix-ast-pack = \"0.1\"\n"
        .parse()
        .unwrap();
    Crate {
        root,
        name: name.into(),
        deps: vec![Dep { name: "core".into(), optional: false, dev: false }],
        doc,
    }
}

/// The main program is read from the package's own `src/graphix`,
/// wherever in the crate `defpackage!` is invoked.
#[test]
fn the_main_program_is_read_by_its_manifest_path() {
    let root = env::temp_dir().join(format!("graphix-derive-{}", std::process::id()));
    let c = Crate {
        root: root.clone(),
        name: "t".into(),
        deps: vec![],
        doc: Default::default(),
    };
    std::fs::create_dir_all(c.graphix_src()).unwrap();
    let main = c.graphix_src().join("main.gx");
    std::fs::write(&main, "0").unwrap();
    let got = main_program_impl(&c).to_string();
    std::fs::remove_dir_all(&root).unwrap();
    let main = main.to_str().unwrap();
    let want = quote!(include_str!(#main)).to_string();
    assert!(got.contains(&want), "{got}");
}

#[test]
fn validate_module_name_accepts_and_refuses() {
    for ok in ["core", "sys", "netidx_admin", "foo2", "a_b_3"] {
        assert!(validate_module_name(ok).is_ok(), "{ok} should be valid");
    }
    for bad in ["", "2d", "_priv", "Foo", "my-pkg", "select", "on", "null", "mod"] {
        assert!(validate_module_name(bad).is_err(), "{bad} should be refused");
    }
}

#[test]
#[should_panic(expected = "main.gxi")]
fn check_invariants_refuses_main_gxi() {
    let dir = TempDir::new("main-gxi");
    let c = minimal_crate(dir.0.clone(), "ok");
    std::fs::write(c.graphix_src().join("main.gxi"), "type T = i64;\n").unwrap();
    check_invariants(&c);
}

#[test]
#[should_panic(expected = "invalid graphix package module name")]
fn check_invariants_refuses_unparseable_module_name() {
    let dir = TempDir::new("bad-name");
    let c = minimal_crate(dir.0.clone(), "2d");
    check_invariants(&c);
}

#[test]
#[should_panic(expected = "reserved word")]
fn check_invariants_refuses_reserved_module_name() {
    let dir = TempDir::new("reserved-name");
    let c = minimal_crate(dir.0.clone(), "select");
    check_invariants(&c);
}
