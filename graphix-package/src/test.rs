use parking_lot::Mutex;
use std::{path::Path, sync::Once, time::Duration};

// vendor.py must only run once — concurrent runs would clobber each other.
static VENDOR_ONCE: Once = Once::new();

// Concurrent cargo invocations sharing a target dir fight over the lock
// file, and the builds are the `slow-tests` cost.
static BUILD_LOCK: Mutex<()> = Mutex::new(());

fn build_lock() -> parking_lot::MutexGuard<'static, ()> {
    BUILD_LOCK.lock()
}

/// Extract the version string from a TOML dependency item.
/// Handles both `dep = "version"` and `dep = { version = "...", ... }`.
fn item_version(name: &str, item: &toml_edit::Item) -> String {
    if let Some(s) = item.as_str() {
        return s.to_string();
    }
    item.get("version")
        .and_then(|v| v.as_str())
        .unwrap_or_else(|| panic!("{name} has no version"))
        .to_string()
}

/// Read `[package].version` from a crate's Cargo.toml.
fn crate_version(path: &Path) -> String {
    let content = std::fs::read_to_string(path)
        .unwrap_or_else(|e| panic!("reading {}: {e}", path.display()));
    let doc: toml_edit::DocumentMut = content.parse().unwrap();
    doc["package"]["version"]
        .as_str()
        .unwrap_or_else(|| panic!("no [package].version in {}", path.display()))
        .to_string()
}

/// Resolve the expected version for a skeleton dependency from the
/// workspace. For graphix-* crates this is their own package version;
/// for third-party crates it's the workspace dependency version.
fn expected_version(ws: &Path, name: &str, ws_doc: &toml_edit::DocumentMut) -> String {
    if name.starts_with("graphix-") {
        let dir = if name == "graphix-package" {
            ws.join(name)
        } else if name.starts_with("graphix-package-") {
            ws.join("stdlib").join(name)
        } else {
            ws.join(name)
        };
        crate_version(&dir.join("Cargo.toml"))
    } else {
        let dep = &ws_doc["workspace"]["dependencies"][name];
        item_version(name, dep)
    }
}

#[test]
fn skel_cargo_toml_versions_match_workspace() {
    let manifest_dir = Path::new(env!("CARGO_MANIFEST_DIR"));
    let ws = manifest_dir.parent().expect("workspace root");
    let ws_content = std::fs::read_to_string(ws.join("Cargo.toml")).unwrap();
    let ws_doc: toml_edit::DocumentMut = ws_content.parse().unwrap();
    let skel_doc: toml_edit::DocumentMut = super::SKEL.cargo_toml.parse().unwrap();
    let mut mismatches = vec![];
    // graphix-ast-pack is a build-dependency; an unvendored version would
    // break a created package's build.rs with no other warning.
    for section in ["dependencies", "build-dependencies"] {
        let Some(deps) = skel_doc.get(section).and_then(|t| t.as_table()) else {
            continue;
        };
        for (name, item) in deps {
            let actual = item_version(name, item);
            let expected = expected_version(ws, name, &ws_doc);
            if actual != expected {
                mismatches.push(format!(
                    "  [{section}] {name}: skel has {actual:?}, workspace has {expected:?}"
                ));
            }
        }
    }
    assert!(
        mismatches.is_empty(),
        "skel/Cargo.toml version mismatches:\n{}",
        mismatches.join("\n")
    );
}

#[test]
fn stdlib_package_versions_match_graphix_package() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().expect("workspace root");
    let pm_version = env!("CARGO_PKG_VERSION");
    let mut mismatches = vec![];
    for &name in super::DEFAULT_PACKAGES {
        let crate_name = format!("graphix-package-{name}");
        let version =
            crate_version(&ws.join("stdlib").join(&crate_name).join("Cargo.toml"));
        if version != pm_version {
            mismatches.push(format!(
                "  {crate_name}: {version:?}, graphix-package: {pm_version:?}"
            ));
        }
    }
    assert!(
        mismatches.is_empty(),
        "stdlib package versions don't match graphix-package ({pm_version}):\n{}",
        mismatches.join("\n")
    );
}

#[tokio::test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
async fn download_source_extracts_package_at_expected_root() {
    let tmp = tempfile::tempdir().unwrap();
    let cratesio = crates_io_api::AsyncClient::new(
        "Graphix Package Tests <eestokes@pm.me>",
        Duration::from_secs(1),
    )
    .unwrap();
    let source_dir =
        super::download_source(&cratesio, tmp.path(), "0.5.0").await.unwrap();
    let nested = source_dir.join("graphix-shell-0.5.0");
    assert_eq!(source_dir, tmp.path().join("build").join("graphix-shell-0.5.0"));
    assert!(
        source_dir.join("Cargo.toml").is_file(),
        "missing Cargo.toml at extracted root: {}",
        source_dir.display()
    );
    assert!(
        source_dir.join("src").join("deps.rs").is_file(),
        "missing src/deps.rs at extracted root: {}",
        source_dir.display()
    );
    assert!(
        !nested.join("Cargo.toml").exists(),
        "crate archive was unpacked one level too deep: {}",
        nested.display()
    );
}

/// The cached source is found in the registry under the cargo home, an
/// index directory down, wherever the cargo binary is installed.
#[tokio::test]
async fn local_source_comes_from_the_cargo_home_registry() {
    let tmp = tempfile::tempdir().unwrap();
    let cargo_home = tmp.path().join("cargo");
    let cached = cargo_home
        .join("registry")
        .join("src")
        .join("index.crates.io-0123456789abcdef")
        .join("graphix-shell-9.9.9");
    std::fs::create_dir_all(cached.join("src")).unwrap();
    std::fs::write(cached.join("Cargo.toml"), "[package]\n").unwrap();
    std::fs::write(cached.join("src").join("main.rs"), "fn main() {}\n").unwrap();
    let data = tmp.path().join("data");
    let source = super::extract_local_source(&cargo_home, &data, "9.9.9").await.unwrap();
    assert_eq!(source, data.join("build").join("graphix-shell-9.9.9"));
    assert!(source.join("Cargo.toml").is_file());
    assert!(source.join("src").join("main.rs").is_file());
}

/// A path package's version may be inherited from its workspace; its
/// crate name must still be the one asked for.
#[tokio::test]
async fn a_path_package_may_inherit_its_version() {
    let tmp = tempfile::tempdir().unwrap();
    let manifest = |version: &str| {
        format!(
            "[package]\nname = \"graphix-package-foo\"\n{version}edition = \"2024\"\n"
        )
    };
    let read = |path: &Path| {
        let path = path.to_path_buf();
        async move {
            super::GraphixPM::read_package_version(&path, "graphix-package-foo").await
        }
    };
    std::fs::write(tmp.path().join("Cargo.toml"), manifest("version.workspace = true\n"))
        .unwrap();
    assert_eq!(read(tmp.path()).await.unwrap(), None);
    std::fs::write(tmp.path().join("Cargo.toml"), manifest("version = \"0.1.0\"\n"))
        .unwrap();
    assert_eq!(read(tmp.path()).await.unwrap().as_deref(), Some("0.1.0"));
    let e = super::GraphixPM::read_package_version(tmp.path(), "graphix-package-bar")
        .await
        .unwrap_err();
    assert!(e.to_string().contains("not graphix-package-bar"), "{e}");
}

#[tokio::test]
async fn a_cargo_output_cannot_be_replaced() {
    let tmp = tempfile::tempdir().unwrap();
    let built = tmp.path().join("built");
    std::fs::write(&built, "new").unwrap();
    let mut pm = super::GraphixPM::new("0.0.0").await.unwrap();
    for profile in ["debug", "release", "quick", "x86_64-unknown-linux-gnu/release"] {
        let target = tmp.path().join("custom-output");
        let bin = target.join(profile);
        std::fs::create_dir_all(&bin).unwrap();
        std::fs::write(bin.join(".cargo-lock"), "").unwrap();
        let exe = bin.join("graphix");
        std::fs::write(&exe, "old").unwrap();
        pm.exe = Some(exe.clone());
        let error = pm.replace_exe(&built).await.unwrap_err();
        assert!(error.to_string().contains("Cargo target directory"), "{error:#}");
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "old");
        assert!(!bin.join(".graphix.new").exists());
        assert_eq!(std::fs::read_dir(&bin).unwrap().count(), 2);
    }
}

#[tokio::test]
async fn a_target_root_marker_protects_nested_executables() {
    let tmp = tempfile::tempdir().unwrap();
    let target = tmp.path().join("custom-output");
    let bin = target.join("custom-profile/deps");
    std::fs::create_dir_all(&bin).unwrap();
    std::fs::write(target.join(".rustc_info.json"), "{}").unwrap();
    let exe = bin.join("graphix");
    std::fs::write(&exe, "old").unwrap();
    let built = tmp.path().join("built");
    std::fs::write(&built, "new").unwrap();
    let mut pm = super::GraphixPM::new("0.0.0").await.unwrap();
    pm.exe = Some(exe.clone());
    let error = pm.replace_exe(&built).await.unwrap_err();
    assert!(error.to_string().contains("Cargo target directory"), "{error:#}");
    assert_eq!(std::fs::read_to_string(&exe).unwrap(), "old");
}

/// The new binary takes the exe's path and the old one is kept beside it
/// as a dated backup; the staged copy, one an interrupted run left
/// included, does not stay.
#[tokio::test]
async fn a_replaced_exe_is_kept_as_a_backup() {
    let tmp = tempfile::tempdir().unwrap();
    let bin = tmp.path().join("bin");
    std::fs::create_dir(&bin).unwrap();
    let exe = bin.join("graphix");
    std::fs::write(&exe, "old").unwrap();
    std::fs::write(bin.join(".graphix.new"), "partial").unwrap();
    let built = tmp.path().join("built");
    std::fs::write(&built, "new").unwrap();
    let mut pm = super::GraphixPM::new("0.0.0").await.unwrap();
    pm.exe = Some(exe.clone());
    pm.replace_exe(&built).await.unwrap();
    assert_eq!(std::fs::read_to_string(&exe).unwrap(), "new");
    let others: Vec<_> = std::fs::read_dir(&bin)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| *p != exe)
        .collect();
    assert_eq!(others.len(), 1, "{others:?}");
    let name = others[0].file_name().unwrap().to_str().unwrap();
    assert!(super::backup_stamp(name).is_some(), "{name}");
    assert_eq!(std::fs::read_to_string(&others[0]).unwrap(), "old");
}

#[tokio::test]
async fn replace_exe_keeps_only_the_newest_two_backups() {
    let tmp = tempfile::tempdir().unwrap();
    let bin = tmp.path().join("bin");
    std::fs::create_dir(&bin).unwrap();
    let exe = bin.join("graphix");
    std::fs::write(&exe, "current").unwrap();
    let older = [
        bin.join("graphix-previous-20260101-000001"),
        bin.join("graphix-previous-20260101-000002"),
        bin.join("graphix-previous-20260101-000003"),
    ];
    for (i, path) in older.iter().enumerate() {
        std::fs::write(path, format!("old-{i}")).unwrap();
    }
    let unrelated = bin.join("graphix-previous-notastamp");
    std::fs::write(&unrelated, "keep").unwrap();
    let built = tmp.path().join("built");
    std::fs::write(&built, "next").unwrap();
    let mut pm = super::GraphixPM::new("0.0.0").await.unwrap();
    pm.exe = Some(exe.clone());
    pm.replace_exe(&built).await.unwrap();
    assert_eq!(std::fs::read_to_string(&exe).unwrap(), "next");
    assert_eq!(std::fs::read_to_string(&unrelated).unwrap(), "keep");
    assert!(!older[0].exists());
    assert!(!older[1].exists());
    assert!(older[2].exists());
    let backups: Vec<_> = std::fs::read_dir(&bin)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| {
            p.file_name().and_then(|n| n.to_str()).and_then(super::backup_stamp).is_some()
        })
        .collect();
    assert_eq!(backups.len(), 2, "{backups:?}");
}

/// An external package named like a dependency the shell already has is
/// refused, never written over it.
#[test]
fn with_external_refuses_a_shell_dependency() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let content =
        std::fs::read_to_string(ws.join("graphix-shell").join("Cargo.toml")).unwrap();
    let mut external = std::collections::BTreeMap::new();
    external.insert("json".into(), super::PackageEntry::Version("1.2.3".into()));
    let e = super::with_external(&content, &external).unwrap_err();
    assert!(e.to_string().contains("already a dependency"), "{e}");
}

// The package manager only adds external deps: the stdlib optional deps
// and the [features] table must survive untouched.
#[test]
fn with_external_preserves_stdlib_and_features() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let content =
        std::fs::read_to_string(ws.join("graphix-shell").join("Cargo.toml")).unwrap();
    let mut external = std::collections::BTreeMap::new();
    external.insert("widgets".into(), super::PackageEntry::Version("1.2.3".into()));
    let updated = super::with_external(&content, &external).unwrap();
    let orig: toml_edit::DocumentMut = content.parse().unwrap();
    let new: toml_edit::DocumentMut = updated.parse().unwrap();
    // [features] is byte-for-byte untouched
    assert_eq!(orig["features"].to_string(), new["features"].to_string());
    // every stdlib graphix-package-* dep survives unchanged
    let od = orig["dependencies"].as_table().unwrap();
    let nd = new["dependencies"].as_table().unwrap();
    for (k, v) in od.iter() {
        if k.starts_with("graphix-package-") {
            assert!(nd.contains_key(k), "stdlib dep {k} was dropped");
            assert_eq!(v.to_string(), nd[k].to_string(), "stdlib dep {k} changed");
        }
    }
    // the external was added
    assert_eq!(nd["graphix-package-widgets"].as_str(), Some("1.2.3"));
}

// Build the shell with a reduced feature set and confirm dropped packages
// are gone from the binary.
#[test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
fn reduced_feature_build_drops_packages() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let _lock = build_lock();
    let tmp = tempfile::tempdir().unwrap();
    let target = tmp.path().join("target");
    // Headless feature set (no gui/tui): keep str + re, drop http/sqlite/...
    let status = std::process::Command::new(env!("CARGO"))
        .current_dir(ws)
        .args([
            "build",
            "-p",
            "graphix-shell",
            "--no-default-features",
            "--features",
            "str re",
        ])
        .arg("--target-dir")
        .arg(&target)
        .status()
        .expect("spawn cargo build");
    assert!(status.success(), "reduced-feature shell build failed");
    let bin =
        target.join("debug").join(format!("graphix{}", std::env::consts::EXE_SUFFIX));
    assert!(bin.is_file(), "binary not found at {}", bin.display());
    let check = |src: &str| -> bool {
        let f = tmp.path().join("prog.gx");
        std::fs::write(&f, src).unwrap();
        std::process::Command::new(&bin)
            .arg("--check")
            .arg(&f)
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .expect("run graphix --check")
            .success()
    };
    // present packages check; dropped packages fail to resolve their module
    assert!(check("use str;\nstr::len(\"hi\")\n"), "use str should check");
    assert!(check("use re;\nre::is_match(#pat:\"x\", \"x\")\n"), "use re should check");
    // a full build accepts both
    assert!(!check("use http;\n1\n"), "use http should fail (feature dropped)");
    assert!(!check("use sqlite;\n1\n"), "use sqlite should fail (feature dropped)");
}

fn target_dir(ws: &Path) -> Option<std::path::PathBuf> {
    let out = std::process::Command::new(env!("CARGO"))
        .args(["metadata", "--format-version=1", "--no-deps"])
        .current_dir(ws)
        .output()
        .ok()?;
    if !out.status.success() {
        return None;
    }
    let meta: serde_json::Value = serde_json::from_slice(&out.stdout).ok()?;
    meta["target_directory"].as_str().map(std::path::PathBuf::from)
}

fn entry_references_vendor(dir: &Path, vendor_prefix: &str) -> bool {
    let contains =
        |p: &Path| std::fs::read_to_string(p).is_ok_and(|s| s.contains(vendor_prefix));
    if contains(&dir.join("run").join("stdout")) || contains(&dir.join("output")) {
        return true;
    }
    std::fs::read_dir(dir.join("out")).ok().into_iter().flatten().flatten().any(|e| {
        let p = e.path();
        p.extension().is_some_and(|x| x == "d") && contains(&p)
    })
}

fn is_vendored_workspace_crate(name: &str) -> bool {
    name.starts_with("graphix-")
        || name.starts_with("netidx")
        || name.starts_with("tree-sitter-graphix")
}

/// Remove cached artifacts built from `ws/vendor` for our own crates so
/// Cargo never reuses a stale vendored build across workspace edits
/// (directory sources carry empty checksums and keep the same version).
fn clear_vendored_target_crates(ws: &Path) {
    let Some(target) = target_dir(ws) else { return };
    let vendor_dir = ws.join("vendor");
    let vendor_dir = dunce::canonicalize(&vendor_dir).unwrap_or(vendor_dir);
    let Some(vendor_prefix) = vendor_dir.to_str() else { return };
    for profile in std::fs::read_dir(&target).ok().into_iter().flatten().flatten() {
        let p = profile.path();
        if !p.is_dir() {
            continue;
        }
        if let Ok(builds) = std::fs::read_dir(p.join("build")) {
            for entry in builds.flatten() {
                let Some(name) = entry.file_name().to_str().map(str::to_owned) else {
                    continue;
                };
                if !is_vendored_workspace_crate(&name) {
                    continue;
                }
                let ep = entry.path();
                if entry_references_vendor(&ep, vendor_prefix) {
                    let _ = std::fs::remove_dir_all(&ep);
                    continue;
                }
                for hash in std::fs::read_dir(&ep).ok().into_iter().flatten().flatten() {
                    if entry_references_vendor(&hash.path(), vendor_prefix) {
                        let _ = std::fs::remove_dir_all(hash.path());
                    }
                }
            }
        }
        if let Ok(deps) = std::fs::read_dir(p.join("deps")) {
            let mut stems = Vec::new();
            for entry in deps.flatten() {
                let ep = entry.path();
                if ep.extension().is_none_or(|x| x != "d") {
                    continue;
                }
                let Some(stem) = ep.file_stem().and_then(|s| s.to_str()) else {
                    continue;
                };
                let stripped = stem.strip_prefix("lib").unwrap_or(stem);
                if !(stripped.starts_with("graphix_")
                    || stripped.starts_with("netidx")
                    || stripped.starts_with("tree_sitter_graphix"))
                {
                    continue;
                }
                if std::fs::read_to_string(&ep).is_ok_and(|s| s.contains(vendor_prefix)) {
                    stems.push(stripped.to_owned());
                }
            }
            if !stems.is_empty()
                && let Ok(deps) = std::fs::read_dir(p.join("deps"))
            {
                for entry in deps.flatten() {
                    let fname = entry.file_name();
                    let Some(s) = fname.to_str() else { continue };
                    let bare = s.strip_prefix("lib").unwrap_or(s);
                    if stems.iter().any(|st| {
                        bare.strip_prefix(st.as_str())
                            .is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
                    }) {
                        let _ = std::fs::remove_file(entry.path());
                    }
                }
            }
        }
    }
}

fn vendor(ws: &Path) {
    VENDOR_ONCE.call_once(|| {
        let _lock = build_lock();
        clear_vendored_target_crates(ws);
        let python = if cfg!(windows) { "python" } else { "python3" };
        let status = std::process::Command::new(python)
            .arg(ws.join("vendor.py"))
            .current_dir(ws)
            .status()
            .expect("vendor.py");
        assert!(status.success(), "vendor.py failed");
    });
}

fn write_vendor_config(dir: &Path, ws: &Path) {
    std::fs::create_dir_all(dir.join(".cargo")).unwrap();
    std::fs::write(
        dir.join(".cargo").join("config.toml"),
        format!(
            "[source.crates-io]\nreplace-with = \"vendored-sources\"\n\n\
             [source.vendored-sources]\ndirectory = \"{}\"\n",
            ws.join("vendor").display().to_string().replace('\\', "/")
        ),
    )
    .unwrap();
}

/// A copy of the vendored graphix-shell source (its dependencies resolved)
/// in `dir`, building from the vendored crates.
fn vendored_shell(ws: &Path, dir: &Path) -> std::path::PathBuf {
    let vendored = std::fs::read_dir(ws.join("vendor"))
        .unwrap()
        .filter_map(|e| e.ok())
        .find(|e| e.file_name().to_str().is_some_and(|n| n.starts_with("graphix-shell-")))
        .expect("vendored graphix-shell not found")
        .path();
    let source_dir = dir.join("graphix-shell");
    cp_r::CopyOptions::new()
        .copy_tree(&vendored, &source_dir)
        .expect("copy vendored graphix-shell");
    write_vendor_config(&source_dir, ws);
    source_dir
}

/// A rebuild from the vendored source with str and an external path
/// package that depends on array, which the record had removed: the
/// record installs array again, the exe is replaced by a shell with str,
/// array and the package and without http, and the old exe is backed up.
#[tokio::test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
async fn install_from_source_replaces_the_exe() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    vendor(ws);
    let _lock = build_lock();
    let tmp = tempfile::tempdir().unwrap();
    super::create_package(tmp.path(), "graphix-package-testpkg").await.unwrap();
    let pkg_dir = tmp.path().join("graphix-package-testpkg");
    let manifest = pkg_dir.join("Cargo.toml");
    let deps = std::fs::read_to_string(&manifest).unwrap().replace(
        "graphix-package-core = ",
        &format!(
            "graphix-package-array = \"{}\"\ngraphix-package-core = ",
            crate_version(&ws.join("stdlib/graphix-package-array/Cargo.toml"))
        ),
    );
    std::fs::write(&manifest, deps).unwrap();
    let source_dir = vendored_shell(ws, tmp.path());
    let bin = tmp.path().join("bin");
    std::fs::create_dir(&bin).unwrap();
    let exe = bin.join(format!("graphix{}", std::env::consts::EXE_SUFFIX));
    std::fs::write(&exe, "old").unwrap();
    let mut pm = super::GraphixPM::new(env!("CARGO_PKG_VERSION")).await.unwrap();
    pm.exe = Some(exe.clone());
    pm.data_dir = tmp.path().join("data");
    pm.target_dir = tmp.path().join("target");
    let mut packages = super::Packages::default();
    packages.install_stdlib("str");
    packages.remove_stdlib("array");
    packages
        .external
        .insert("testpkg".into(), super::PackageEntry::Path(pkg_dir.clone()));
    pm.install_from_source(&source_dir, &mut packages).await.expect("install");
    assert!(pm.packages_lock_path().is_file(), "resolved Cargo.lock was not saved");
    assert_eq!(
        packages.stdlib_installed_set(),
        ["array", "core", "str"].into_iter().map(Into::into).collect()
    );
    assert_eq!(packages.stdlib_removed().count(), 0);
    let backups: Vec<_> = std::fs::read_dir(&bin)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| *p != exe)
        .collect();
    assert_eq!(backups.len(), 1, "{backups:?}");
    assert_eq!(std::fs::read_to_string(&backups[0]).unwrap(), "old");
    let check = |src: &str| -> bool {
        let f = tmp.path().join("prog.gx");
        std::fs::write(&f, src).unwrap();
        std::process::Command::new(&exe)
            .arg("--check")
            .arg(&f)
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .expect("run the rebuilt graphix")
            .success()
    };
    assert!(check("use str;\nstr::len(\"hi\")\n"), "use str should check");
    assert!(check("use array;\narray::len([1])\n"), "use array should check");
    assert!(check("use testpkg;\ntestpkg::var\n"), "use testpkg should check");
    assert!(!check("use http;\n1\n"), "use http should fail (not installed)");
}

/// A package whose root module could never be named, or that would shadow
/// a stdlib package, is refused.
#[tokio::test]
async fn create_refuses_unnameable_packages() {
    let tmp = tempfile::tempdir().unwrap();
    for (name, why) in [
        ("graphix-package-select", "reserved word"),
        ("graphix-package-core", "stdlib package"),
        ("graphix-package-Foo", "must match"),
    ] {
        let e = super::create_package(tmp.path(), name).await.unwrap_err();
        assert!(e.to_string().contains(why), "{name}: {e}");
    }
    assert!(std::fs::read_dir(tmp.path()).unwrap().next().is_none());
}

#[tokio::test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
async fn created_package_compiles() {
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    vendor(ws);
    let _lock = build_lock();
    let tmp = tempfile::tempdir().unwrap();
    super::create_package(tmp.path(), "graphix-package-testpkg").await.unwrap();
    let pkg_dir = tmp.path().join("graphix-package-testpkg");
    write_vendor_config(&pkg_dir, ws);
    let status = tokio::process::Command::new("cargo")
        .arg("check")
        .current_dir(&pkg_dir)
        .status()
        .await
        .expect("cargo check");
    assert!(status.success(), "cargo check failed on generated package");
}

#[tokio::test]
#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]
async fn build_standalone_produces_working_binary() {
    use tokio::io::AsyncBufReadExt;
    let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    vendor(ws);
    let _lock = build_lock();
    // Create package with main.gx
    let tmp = tempfile::tempdir().unwrap();
    super::create_package(tmp.path(), "graphix-package-testpkg").await.unwrap();
    let pkg_dir = tmp.path().join("graphix-package-testpkg");
    let gx_dir = pkg_dir.join("src").join("graphix");
    // main.gx imports the package's own graphix module; reaching
    // `testpkg::var` and `testpkg::example` proves the packed AST decoded
    // and the module resolved at runtime. The `true` arm's first entry
    // reads `v` stale, and the skeleton's builtin still answers it.
    let main_gx = "\
let v = testpkg::var;
let ex = testpkg::example(v);
let a = sys::args();
let go = false;
go <- sys::time::after_idle(duration:50.ms, true);
let entries = count(select go { true => testpkg::example(v), false => testpkg::example(v) });
println(select entries { 2 => \"GRAPHIX_STANDALONE_OK var=[v] ex=[ex] args=[a]\", _ => never() })
";
    tokio::fs::write(gx_dir.join("main.gx"), main_gx).await.unwrap();
    // the program reads its arguments through sys
    let manifest = pkg_dir.join("Cargo.toml");
    let deps = std::fs::read_to_string(&manifest).unwrap().replace(
        "graphix-package-core = ",
        &format!(
            "graphix-package-sys = \"{}\"\ngraphix-package-core = ",
            crate_version(&ws.join("stdlib/graphix-package-sys/Cargo.toml"))
        ),
    );
    std::fs::write(&manifest, deps).unwrap();
    write_vendor_config(&pkg_dir, ws);
    let source_dir = vendored_shell(ws, tmp.path());
    // Surface a build_standalone error directly rather than as "binary not found".
    let pm = super::GraphixPM::new(env!("CARGO_PKG_VERSION")).await.unwrap();
    pm.build_standalone(&pkg_dir, Some(&source_dir)).await.expect("build_standalone");
    // Run the binary
    let bin_name = format!("testpkg{}", std::env::consts::EXE_SUFFIX);
    let bin_path = pkg_dir.join(&bin_name);
    assert!(bin_path.exists(), "standalone binary not found");
    let mut child = tokio::process::Command::new(&bin_path)
        .arg("input.csv")
        .arg("--verbose")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn standalone binary");
    let _stdin = child.stdin.take();
    let stdout = child.stdout.take().unwrap();
    let stderr = child.stderr.take().unwrap();
    let mut out_lines = tokio::io::BufReader::new(stdout).lines();
    let mut err_lines = tokio::io::BufReader::new(stderr).lines();
    let sentinel = "GRAPHIX_STANDALONE_OK";
    let mut captured_stdout = Vec::new();
    let mut captured_stderr = Vec::new();
    let line = tokio::time::timeout(Duration::from_secs(30), async {
        loop {
            tokio::select! {
                line = out_lines.next_line() => match line.unwrap() {
                    Some(l) => {
                        if l.contains(sentinel) { return Some(l); }
                        captured_stdout.push(l);
                    }
                    None => return None,
                },
                line = err_lines.next_line() => match line.unwrap() {
                    Some(l) => captured_stderr.push(l),
                    None => {},
                },
            }
        }
    })
    .await
    .unwrap_or(None);
    child.kill().await.ok();
    let line = line.unwrap_or_else(|| {
        panic!(
            "sentinel not found.\nstdout: {:?}\nstderr: {:?}",
            captured_stdout, captured_stderr
        )
    });
    // var=42 and ex=false are read from the created package's packed
    // graphix module.
    assert!(
        line.contains("var=42") && line.contains("ex=false"),
        "created package's packed module decoded incorrectly.\n\
         line: {line:?}\nstderr: {:?}",
        captured_stderr
    );
    // every argument is the program's, after the binary's own path
    let bin = bin_path.to_string_lossy().replace('\\', "\\\\");
    assert!(
        line.contains(&format!(r#"args=["{bin}", "input.csv", "--verbose"]"#)),
        "the program's arguments: {line:?}"
    );
}

mod pure {
    use super::super::{
        DEFAULT_PACKAGES, PackageEntry, Packages, Selection, ShellBump, UpdatePlan,
        apply_selection, compute_update_plan, external_update_target, feature_depends_on,
        feature_edges, graphix_executable, installed_dependents, normalize_selection,
        parse_lockfile_versions, parse_packages, parse_toggles, plan_items,
        refuse_foreign_graphix_package, registered_by_external, reinstall_dependencies,
        reinstall_registered, removal_cascade, selection_from_indices,
        standalone_features, stdlib_packages_in_cargo_toml, to_toml_string, version_gt,
    };
    use compact_str::{CompactString, ToCompactString};
    use std::{
        collections::{BTreeMap, BTreeSet},
        path::{Path, PathBuf},
    };

    fn sset(names: &[&str]) -> BTreeSet<CompactString> {
        names.iter().map(|s| s.to_compact_string()).collect()
    }

    fn ext(pairs: &[(&str, PackageEntry)]) -> BTreeMap<CompactString, PackageEntry> {
        pairs.iter().map(|(k, v)| (k.to_compact_string(), v.clone())).collect()
    }

    fn ver(v: &str) -> PackageEntry {
        PackageEntry::Version(v.to_compact_string())
    }

    fn parse(s: &str) -> Packages {
        parse_packages(s).unwrap().0
    }

    fn migrated(s: &str) -> bool {
        parse_packages(s).unwrap().1
    }

    /// The removal cascade's graph, the shell's features, is what each
    /// stdlib crate registers: its package dependencies.
    #[test]
    fn feature_edges_are_crate_dependencies() {
        let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
        let shell = std::fs::read_to_string(ws.join("graphix-shell/Cargo.toml")).unwrap();
        let edges = feature_edges(&shell).unwrap();
        for name in stdlib_packages_in_cargo_toml(&shell).unwrap() {
            if name == "core" {
                continue;
            }
            let manifest = ws.join(format!("stdlib/graphix-package-{name}/Cargo.toml"));
            let mut deps = stdlib_packages_in_cargo_toml(
                &std::fs::read_to_string(manifest).unwrap(),
            )
            .unwrap();
            deps.remove("core");
            assert_eq!(edges.get(&name), Some(&deps), "{name}");
        }
    }

    #[test]
    fn backups_are_dated_by_name() {
        let made = super::super::backup_stamp("graphix-previous-20260102-030405.exe");
        assert_eq!(made.unwrap().to_string(), "2026-01-02 03:04:05");
        assert!(super::super::backup_stamp("graphix-previous-2026").is_none());
        assert!(super::super::backup_stamp("graphix").is_none());
    }

    fn pkgs_with(
        installed: &[&str],
        removed: &[&str],
        external: BTreeMap<CompactString, PackageEntry>,
    ) -> Packages {
        let mut p = Packages { stdlib: BTreeMap::new(), external };
        for n in removed {
            p.remove_stdlib(*n);
        }
        for n in installed {
            p.install_stdlib(*n);
        }
        p
    }

    fn removed_set(p: &Packages) -> BTreeSet<CompactString> {
        p.stdlib_removed().cloned().collect()
    }

    #[test]
    fn migrate_all_default_stdlib() {
        let mut toml = String::from("[packages]\n");
        for name in DEFAULT_PACKAGES {
            toml.push_str(&format!("{name} = \"0.4.0\"\n"));
        }
        let p = parse(&toml);
        assert_eq!(p.stdlib_installed_set(), sset(DEFAULT_PACKAGES));
        assert!(removed_set(&p).is_empty());
        assert!(p.external.is_empty());
    }

    #[test]
    fn migrate_missing_stdlib_is_untracked() {
        let toml = "[packages]\ncore = \"0.4.0\"\narray = \"0.4.0\"\nfoo = \"1.0.0\"\n";
        let p = parse(toml);
        assert!(p.is_stdlib_installed("core"));
        assert!(p.is_stdlib_installed("array"));
        assert!(!p.is_stdlib_installed("gui"));
        // stdlib names absent from the old file are neither installed nor removed
        assert!(removed_set(&p).is_empty());
        // unknown names are preserved as external
        assert_eq!(p.external.get("foo"), Some(&ver("1.0.0")));
    }

    #[test]
    fn migrate_remaps_legacy_packages_to_sys() {
        // fs/net/time are merged into sys
        let toml = "[packages]\n\
                    core = \"0.4.0\"\narray = \"0.4.0\"\n\
                    fs = \"0.4.0\"\nnet = \"0.4.0\"\ntime = \"0.4.0\"\n\
                    mywidgets = \"1.0.0\"\n";
        let p = parse(toml);
        // dead names dropped, sys installed in their place
        assert!(p.is_stdlib_installed("sys"));
        assert!(!p.external.contains_key("fs"));
        assert!(!p.external.contains_key("net"));
        assert!(!p.external.contains_key("time"));
        assert!(!p.is_stdlib_removed("sys"));
        // a real third-party package is still preserved
        assert_eq!(p.external.get("mywidgets"), Some(&ver("1.0.0")));
    }

    #[test]
    fn migrate_stdlib_path_drops_override() {
        let toml = "[packages]\ncore = \"0.4.0\"\ngui = { path = \"/local/gui\" }\n";
        let p = parse(toml);
        // stdlib path override is dropped; treated as a plain installed stdlib
        assert!(p.is_stdlib_installed("gui"));
        assert!(!p.external.contains_key("gui"));
    }

    /// cargo would resolve a relative path against the unpacked shell
    /// source, never against packages.toml or the user's directory.
    #[test]
    fn a_relative_external_path_is_refused() {
        let toml = "[stdlib]\ninstalled = [\"core\"]\n[packages]\nmine = { path = \"../mine\" }\n";
        let e = parse_packages(toml).unwrap_err();
        assert!(e.to_string().contains("relative"), "{e}");
        // an old file's stdlib override is dropped whatever it names
        let p = parse("[packages]\ncore = \"0.4.0\"\ngui = { path = \"../gui\" }\n");
        assert!(p.is_stdlib_installed("gui"));
    }

    #[test]
    fn core_cannot_be_removed() {
        let mut p = Packages::default();
        assert!(!p.remove_stdlib("core"));
        assert!(p.is_stdlib_installed("core"));
        assert!(!p.is_stdlib_removed("core"));
        let p = parse("[stdlib]\ninstalled = []\nremoved = [\"core\"]\n");
        assert!(p.is_stdlib_installed("core"));
        assert!(!p.is_stdlib_removed("core"));
    }

    #[test]
    fn roundtrip_v2() {
        let p = pkgs_with(
            &["array", "core"],
            &["gui"],
            ext(&[
                ("widgets", ver("1.2.3")),
                ("local", PackageEntry::Path(std::env::temp_dir().join("local"))),
            ]),
        );
        let s = to_toml_string(&p).unwrap();
        assert!(s.contains("[stdlib]"));
        // already v2 -> parsed without migration
        assert_eq!(parse(&s), p);
    }

    #[test]
    fn roundtrip_empty_removed() {
        let p = pkgs_with(&["core"], &[], BTreeMap::new());
        let s = to_toml_string(&p).unwrap();
        assert!(s.contains("removed"));
        assert_eq!(parse(&s), p);
    }

    #[test]
    fn format_detection() {
        // a [stdlib] file parses as v2 (not migrated)
        assert!(!migrated("[stdlib]\ninstalled = [\"core\"]\nremoved = []\n"));
        // a flat [packages] file is migrated
        assert!(migrated("[packages]\ncore = \"0.4.0\"\n"));
    }

    #[test]
    fn enumerate_stdlib_from_cargo_toml() {
        let content = "\
[dependencies]\n\
graphix-package-foo = \"0.9.0\"\n\
graphix-package-gui = { version = \"0.9.0\", optional = true }\n\
graphix-package = { version = \"0.9.0\", path = \"../graphix-package\" }\n\
anyhow = \"1\"\n";
        let set = stdlib_packages_in_cargo_toml(content).unwrap();
        // includes optional gui, excludes graphix-package (no dash) and anyhow
        assert_eq!(set, sset(&["foo", "gui"]));
    }

    #[test]
    fn version_gt_is_semver() {
        assert!(version_gt("1.10.0", "1.9.0"));
        assert!(!version_gt("1.9.0", "1.10.0"));
        assert!(!version_gt("0.9.0", "0.9.0"));
        assert!(version_gt("0.10.0", "0.9.0"));
    }

    #[test]
    fn plan_empty_when_nothing_changed() {
        let pkgs = pkgs_with(&["core", "array"], &[], BTreeMap::new());
        let plan = compute_update_plan(
            "0.9.0",
            "0.9.0",
            &sset(&["core", "array"]),
            &pkgs,
            &BTreeMap::new(),
            &BTreeMap::new(),
        );
        assert!(plan.is_empty());
    }

    #[test]
    fn plan_detects_shell_new_and_external() {
        let pkgs = pkgs_with(
            &["core"],
            &["xls"],
            ext(&[
                ("widgets", ver("1.2.0")),
                ("local", PackageEntry::Path(PathBuf::from("/x"))),
            ]),
        );
        // math is new; xls is already removed
        let src = sset(&["core", "math", "xls"]);
        let mut latest = BTreeMap::new();
        latest.insert("widgets".to_compact_string(), "1.5.0".to_compact_string());
        let plan = compute_update_plan(
            "0.9.0",
            "0.10.0",
            &src,
            &pkgs,
            &latest,
            &BTreeMap::new(),
        );
        let bump = plan.shell.as_ref().unwrap();
        assert_eq!((bump.current.as_str(), bump.latest.as_str()), ("0.9.0", "0.10.0"));
        assert_eq!(bump.new_stdlib, vec!["math".to_compact_string()]);
        assert_eq!(
            plan.external_updates,
            vec![(
                "widgets".to_compact_string(),
                "1.2.0".to_compact_string(),
                "1.5.0".to_compact_string()
            )]
        );
    }

    #[test]
    fn apply_accept_all_with_bump() {
        let mut pkgs = pkgs_with(&["core"], &[], ext(&[("widgets", ver("1.2.0"))]));
        let plan = UpdatePlan {
            shell: Some(ShellBump {
                current: "0.9.0".to_compact_string(),
                latest: "0.10.0".to_compact_string(),
                new_stdlib: vec!["math".to_compact_string(), "time".to_compact_string()],
            }),
            external_updates: vec![(
                "widgets".to_compact_string(),
                "1.2.0".to_compact_string(),
                "1.5.0".to_compact_string(),
            )],
        };
        // accept math, decline time
        let sel = Selection {
            shell: true,
            new_stdlib: sset(&["math"]),
            external: sset(&["widgets"]),
        };
        let bv = apply_selection("0.9.0", &plan, &sel, &mut pkgs);
        assert_eq!(bv, "0.10.0");
        assert!(pkgs.is_stdlib_installed("math"));
        assert!(pkgs.is_stdlib_removed("time"));
        assert_eq!(pkgs.external.get("widgets"), Some(&ver("1.5.0")));
    }

    #[test]
    fn apply_shell_declined_keeps_new_pending() {
        let mut pkgs = pkgs_with(&["core"], &[], ext(&[("widgets", ver("1.2.0"))]));
        let plan = UpdatePlan {
            shell: Some(ShellBump {
                current: "0.9.0".to_compact_string(),
                latest: "0.10.0".to_compact_string(),
                new_stdlib: vec!["math".to_compact_string()],
            }),
            external_updates: vec![(
                "widgets".to_compact_string(),
                "1.2.0".to_compact_string(),
                "1.5.0".to_compact_string(),
            )],
        };
        let sel = Selection {
            shell: false,
            new_stdlib: BTreeSet::new(),
            external: sset(&["widgets"]),
        };
        let bv = apply_selection("0.9.0", &plan, &sel, &mut pkgs);
        assert_eq!(bv, "0.9.0");
        // new stdlib stays pending (neither installed nor removed)
        assert!(!pkgs.is_stdlib_tracked("math"));
        // external update still applied
        assert_eq!(pkgs.external.get("widgets"), Some(&ver("1.5.0")));
    }

    #[test]
    fn parse_toggles_ignores_invalid() {
        assert_eq!(parse_toggles("1 3, 5", 5), vec![0, 2, 4]);
        // 0 and 6 are out of range, x is non-numeric
        assert_eq!(parse_toggles("0 6 x 2", 5), vec![1]);
        assert!(parse_toggles("", 5).is_empty());
    }

    #[test]
    fn normalize_deselects_new_stdlib_when_shell_off() {
        // items: [0]=shell, [1]=new stdlib "math", [2]=external "widgets"
        let plan = UpdatePlan {
            shell: Some(ShellBump {
                current: "0.9.0".to_compact_string(),
                latest: "0.10.0".to_compact_string(),
                new_stdlib: vec!["math".to_compact_string()],
            }),
            external_updates: vec![(
                "widgets".to_compact_string(),
                "1.2.0".to_compact_string(),
                "1.5.0".to_compact_string(),
            )],
        };
        let items = plan_items(&plan);
        // shell (0) deselected, math (1) + widgets (2) still selected
        let mut selected: BTreeSet<usize> = [1usize, 2].into_iter().collect();
        let off = normalize_selection(&items, &mut selected);
        assert_eq!(off, vec!["math".to_compact_string()]);
        // math forced off; the external is untouched (independent of the shell)
        assert!(!selected.contains(&1));
        assert!(selected.contains(&2));
        // with the shell selected, nothing is forced off
        let mut keep: BTreeSet<usize> = [0usize, 1, 2].into_iter().collect();
        assert!(normalize_selection(&items, &mut keep).is_empty());
        assert!(keep.contains(&1));
    }

    #[test]
    fn selection_from_indices_maps_items() {
        let plan = UpdatePlan {
            shell: Some(ShellBump {
                current: "0.9.0".to_compact_string(),
                latest: "0.10.0".to_compact_string(),
                new_stdlib: vec!["math".to_compact_string()],
            }),
            external_updates: vec![(
                "widgets".to_compact_string(),
                "1.2.0".to_compact_string(),
                "1.5.0".to_compact_string(),
            )],
        };
        let items = plan_items(&plan);
        // select only the shell (0) and the external (2)
        let selected: BTreeSet<usize> = [0usize, 2].into_iter().collect();
        let sel = selection_from_indices(&items, &selected);
        assert!(sel.shell);
        assert!(sel.new_stdlib.is_empty());
        assert_eq!(sel.external, sset(&["widgets"]));
    }

    #[test]
    fn build_plan_features_exclude_core_sorted() {
        let pkgs = pkgs_with(
            &["core", "str", "json", "sys"],
            &[],
            ext(&[("widgets", ver("1.0.0"))]),
        );
        let plan = pkgs.build_plan();
        // sorted (from a BTreeMap), core excluded (always compiled, not a feature)
        assert_eq!(plan.features, ["json", "str", "sys"].map(String::from).to_vec());
        assert_eq!(plan.external, ext(&[("widgets", ver("1.0.0"))]));
    }

    const FEATURES_TOML: &str = "\
[features]
default = [\"all\"]
all = [\"str\", \"sys\", \"json\", \"hbs\", \"tui\", \"array\"]
str = [\"dep:graphix-package-str\"]
sys = [\"dep:graphix-package-sys\"]
array = [\"dep:graphix-package-array\"]
json = [\"dep:graphix-package-json\", \"sys\"]
hbs = [\"dep:graphix-package-hbs\", \"json\"]
tui = [\"dep:graphix-package-tui\", \"array\", \"sys\"]
krb5_iov = [\"graphix-package-sys?/krb5_iov\", \"graphix-package-http?/krb5_iov\"]
";

    #[test]
    fn feature_graph_transitive_dependents() {
        let edges = feature_edges(FEATURES_TOML).unwrap();
        assert!(feature_depends_on("json", "sys", &edges)); // direct
        assert!(feature_depends_on("hbs", "sys", &edges)); // transitive via json
        assert!(feature_depends_on("tui", "array", &edges));
        assert!(!feature_depends_on("str", "sys", &edges));
        assert!(!feature_depends_on("sys", "json", &edges)); // not the reverse
        // `?/` weak entries are not edges, so krb5_iov depends on nothing
        assert!(!feature_depends_on("krb5_iov", "sys", &edges));
        let installed = sset(&["str", "sys", "json", "hbs", "tui", "array"]);
        let mut deps = installed_dependents("sys", &installed, &edges);
        deps.sort();
        assert_eq!(deps, ["hbs", "json", "tui"].map(String::from).to_vec());
    }

    /// `add tui` after `remove sys` (which cascaded json and hbs): the
    /// build compiles sys for tui, so the record installs it again.
    #[test]
    fn an_added_package_reinstalls_what_it_depends_on() {
        let edges = feature_edges(FEATURES_TOML).unwrap();
        let mut pkgs = pkgs_with(
            &["core", "str", "tui", "array"],
            &["sys", "json", "hbs"],
            BTreeMap::new(),
        );
        assert_eq!(
            reinstall_dependencies(&mut pkgs, &edges),
            vec![CompactString::from("sys")]
        );
        assert_eq!(
            pkgs.stdlib_installed_set(),
            sset(&["core", "str", "tui", "array", "sys"])
        );
        assert_eq!(removed_set(&pkgs), sset(&["json", "hbs"]));
    }

    /// An external package `foo` whose own dependencies reach str and,
    /// through str, array; json is only its dev-dependency and sqlite only
    /// a dependency of a crate that is no graphix package. The record has
    /// str, array, json and sqlite removed: the build registers str and
    /// array through foo, so the record installs them again.
    #[test]
    fn an_external_package_reinstalls_what_it_registers() {
        let metadata = serde_json::json!({
            "packages": [
                {"id": "foo 0.1", "name": "graphix-package-foo"},
                {"id": "str 0.9", "name": "graphix-package-str"},
                {"id": "array 0.9", "name": "graphix-package-array"},
                {"id": "json 0.9", "name": "graphix-package-json"},
                {"id": "sqlite 0.9", "name": "graphix-package-sqlite"},
                {"id": "core 0.9", "name": "graphix-package-core"},
                {"id": "other 1.0", "name": "other"},
            ],
            "resolve": {"nodes": [
                {"id": "foo 0.1", "deps": [
                    {"pkg": "str 0.9", "dep_kinds": [{"kind": null}]},
                    {"pkg": "json 0.9", "dep_kinds": [{"kind": "dev"}]},
                    {"pkg": "other 1.0", "dep_kinds": [{"kind": null}]},
                    {"pkg": "core 0.9", "dep_kinds": [{"kind": null}]},
                ]},
                {"id": "str 0.9", "deps": [
                    {"pkg": "array 0.9", "dep_kinds": [{"kind": "build"}, {"kind": null}]},
                ]},
                {"id": "other 1.0", "deps": [
                    {"pkg": "sqlite 0.9", "dep_kinds": [{"kind": null}]},
                ]},
                {"id": "array 0.9", "deps": []},
                {"id": "json 0.9", "deps": []},
                {"id": "sqlite 0.9", "deps": []},
                {"id": "core 0.9", "deps": []},
            ]}
        });
        let external =
            BTreeMap::from([("foo".into(), PackageEntry::Version("0.1".into()))]);
        let reached = registered_by_external(&metadata, &external).unwrap();
        assert_eq!(reached, sset(&["foo", "str", "array", "core"]));
        let mut pkgs =
            pkgs_with(&["core", "tui"], &["str", "array", "json", "sqlite"], external);
        assert_eq!(
            reinstall_registered(&mut pkgs, &reached),
            vec![CompactString::from("array"), CompactString::from("str")]
        );
        assert_eq!(pkgs.stdlib_installed_set(), sset(&["core", "tui", "str", "array"]));
        assert_eq!(removed_set(&pkgs), sset(&["json", "sqlite"]));
    }

    /// The shell is built with graphix-package 0.9; foo reaches 0.8
    /// through a helper crate, bar depends on 0.9 itself. Only foo is
    /// named, and without it the build goes ahead.
    #[test]
    fn an_external_built_with_another_graphix_package_is_refused() {
        let normal =
            |pkg: &str| serde_json::json!({"pkg": pkg, "dep_kinds": [{"kind": null}]});
        let metadata = serde_json::json!({
            "packages": [
                {"id": "shell", "name": "graphix-shell", "version": "0.9.0"},
                {"id": "gp9", "name": "graphix-package", "version": "0.9.0"},
                {"id": "gp8", "name": "graphix-package", "version": "0.8.0"},
                {"id": "foo", "name": "graphix-package-foo", "version": "0.1.0"},
                {"id": "helper", "name": "helper", "version": "1.0.0"},
                {"id": "bar", "name": "graphix-package-bar", "version": "0.2.0"},
            ],
            "resolve": {"root": "shell", "nodes": [
                {"id": "shell", "deps": [normal("gp9"), normal("foo"), normal("bar")]},
                {"id": "foo", "deps": [normal("helper")]},
                {"id": "helper", "deps": [normal("gp8")]},
                {"id": "bar", "deps": [normal("gp9")]},
                {"id": "gp9", "deps": []},
                {"id": "gp8", "deps": []},
            ]}
        });
        let both = BTreeMap::from([
            ("foo".into(), PackageEntry::Version("0.1.0".into())),
            ("bar".into(), PackageEntry::Version("0.2.0".into())),
        ]);
        let e = refuse_foreign_graphix_package(&metadata, &both).unwrap_err().to_string();
        assert!(e.contains("foo (graphix-package 0.8.0)"), "{e}");
        assert!(!e.contains("bar"), "{e}");
        let bar = BTreeMap::from([("bar".into(), PackageEntry::Version("0.2.0".into()))]);
        refuse_foreign_graphix_package(&metadata, &bar).unwrap();
    }

    /// netidx-admin registers tui and sys: removing sys would cascade tui
    /// and json, then the build would compile sys and tui again for it,
    /// json lost. Refused whole; json alone goes.
    #[test]
    fn a_removal_an_external_package_needs_is_refused() {
        let edges = feature_edges(FEATURES_TOML).unwrap();
        let installed = sset(&["core", "array", "str", "sys", "tui", "json"]);
        let registered = sset(&["netidx-admin", "core", "array", "str", "sys", "tui"]);
        let e = removal_cascade(&sset(&["sys"]), &installed, &edges, &registered)
            .unwrap_err()
            .to_string();
        assert!(e.contains("depends on sys"), "{e}");
        assert_eq!(
            removal_cascade(&sset(&["json"]), &installed, &edges, &registered).unwrap(),
            BTreeSet::new()
        );
        assert_eq!(
            removal_cascade(&sset(&["sys"]), &installed, &edges, &BTreeSet::new())
                .unwrap(),
            sset(&["json", "tui"])
        );
    }

    /// The binary is wherever cargo says it built it, a target triple's
    /// directory included; a build script or another bin is not it.
    #[test]
    fn the_built_binary_is_the_one_cargo_reports() {
        let exe = "/t/x86_64-unknown-linux-gnu/release/graphix";
        let artifact = |name: &str, kind: &str| {
            serde_json::json!({
                "reason": "compiler-artifact",
                "target": {"name": name, "kind": [kind]},
                "executable": exe,
            })
            .to_string()
        };
        assert_eq!(
            graphix_executable(&artifact("graphix", "bin")),
            Some(PathBuf::from(exe))
        );
        assert_eq!(graphix_executable(&artifact("graphix", "custom-build")), None);
        assert_eq!(graphix_executable(&artifact("other", "bin")), None);
        assert_eq!(
            graphix_executable(r#"{"reason":"build-finished","success":true}"#),
            None
        );
    }

    fn shell_cargo_toml() -> String {
        let ws = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
        std::fs::read_to_string(ws.join("graphix-shell").join("Cargo.toml")).unwrap()
    }

    #[test]
    fn every_stdlib_package_has_a_feature() {
        let content = shell_cargo_toml();
        let doc: toml_edit::DocumentMut = content.parse().unwrap();
        let feats = doc["features"].as_table().unwrap();
        let all: BTreeSet<String> = feats["all"]
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|v| v.as_str())
            .map(String::from)
            .collect();
        for &name in DEFAULT_PACKAGES {
            if name == "core" {
                continue;
            }
            assert!(feats.contains_key(name), "no [features] entry for {name}");
            assert!(all.contains(name), "`all` is missing stdlib package {name}");
        }
        // is_stdlib_package routes by the hand-kept lists: they are the
        // shell's stdlib packages, no more and no fewer
        let shipped = stdlib_packages_in_cargo_toml(&content).unwrap();
        let listed: BTreeSet<CompactString> =
            DEFAULT_PACKAGES.iter().map(|s| s.to_compact_string()).collect();
        assert_eq!(shipped, listed);
        // core is non-optional — never a feature
        assert!(!feats.contains_key("core"), "core must not be a feature");
    }

    #[test]
    fn standalone_features_are_the_packages_own() {
        let package = r#"
[package]
name = "graphix-package-app"

[dependencies]
graphix-package-core = "0.9"
graphix-package-array = "0.9"
graphix-package-notshipped = "0.1"
"#;
        assert_eq!(standalone_features(package, &shell_cargo_toml()).unwrap(), ["array"]);
    }

    #[test]
    fn external_update_target_respects_operators_and_locked_version() {
        let pair =
            |a: &str, b: &str| Some((a.to_compact_string(), b.to_compact_string()));

        // Bare version with no lockfile
        assert_eq!(external_update_target("1.2.0", None, "1.2.0"), None);
        assert_eq!(
            external_update_target("1.2.0", None, "1.2.5"),
            pair("1.2.0", "1.2.5")
        );
        assert_eq!(
            external_update_target("1.2.0", None, "2.0.0"),
            pair("1.2.0", "2.0.0")
        );

        // Bare version whose Cargo.lock already resolved a newer patch within ^1.2.0
        assert_eq!(external_update_target("1.2.0", Some("1.2.5"), "1.2.5"), None);
        assert_eq!(
            external_update_target("1.2.0", Some("1.2.5"), "1.2.6"),
            pair("1.2.5", "1.2.6")
        );

        // Exact pin: never offered as no-op `=1.2.3 -> 1.2.3`, preserves `=` on bump
        assert_eq!(external_update_target("=1.2.3", Some("1.2.3"), "1.2.3"), None);
        assert_eq!(external_update_target("=1.2.3", None, "1.2.3"), None);
        assert_eq!(external_update_target("=1.2.3", None, "1.2.0"), None);
        assert_eq!(
            external_update_target("=1.2.3", Some("1.2.3"), "1.2.4"),
            pair("=1.2.3", "=1.2.4")
        );

        // Caret and tilde pins preserve their operator
        assert_eq!(external_update_target("^1.2.0", None, "1.2.0"), None);
        assert_eq!(
            external_update_target("^1.2.0", Some("1.2.0"), "1.3.0"),
            pair("^1.2.0", "^1.3.0")
        );
        assert_eq!(
            external_update_target("~1.2.0", Some("1.2.0"), "1.2.9"),
            pair("~1.2.0", "~1.2.9")
        );

        // Compound / range requirements: no offer while matched, no downgrade
        assert_eq!(external_update_target(">=1.0, <2.0", None, "1.5.0"), None);
        assert_eq!(
            external_update_target(">=1.0, <2.0", None, "2.0.0"),
            pair(">=1.0, <2.0", "2.0.0")
        );
        assert_eq!(external_update_target(">=2.0.0", None, "1.5.0"), None);
        assert_eq!(external_update_target("not-a-version", None, "1.0.0"), None);
    }

    #[test]
    fn parse_lockfile_versions_extracts_shell_and_packages() {
        let lock = "\
version = 4

[[package]]
name = \"graphix-shell\"
version = \"0.9.0\"

[[package]]
name = \"graphix-package-widgets\"
version = \"1.2.5\"

[[package]]
name = \"anyhow\"
version = \"1.0.95\"
";
        let (shell, pkgs) = parse_lockfile_versions(lock).unwrap();
        assert_eq!(shell, "0.9.0");
        assert_eq!(pkgs.get("widgets").map(CompactString::as_str), Some("1.2.5"));
        assert!(!pkgs.contains_key("anyhow"));
        assert!(parse_lockfile_versions("not toml [[[").is_none());
        assert!(parse_lockfile_versions("version = 4\n").is_none());
    }

    #[test]
    fn krb5_iov_uses_weak_dep_syntax() {
        let content = shell_cargo_toml();
        // krb5_iov must reference sys/http weakly (`?/`) so enabling it never
        // force-enables those optional packages, and so it creates no edge.
        assert!(content.contains("graphix-package-sys?/krb5_iov"));
        assert!(content.contains("graphix-package-http?/krb5_iov"));
        let edges = feature_edges(&content).unwrap();
        assert!(!feature_depends_on("krb5_iov", "sys", &edges));
        assert!(!feature_depends_on("krb5_iov", "http", &edges));
    }
}

mod source_package {
    use super::super::{SourcePackage, register_packages_with_source};
    use graphix_compiler::rt::GXRt;
    use std::fs;

    #[test]
    fn parse_explicit_and_inferred_layouts() {
        let tmp = tempfile::tempdir().unwrap();

        // Direct directory with mod.gx: explicit NAME=DIR and inferred DIR name
        let direct = tmp.path().join("my-lib");
        fs::create_dir(&direct).unwrap();
        fs::write(direct.join("mod.gx"), "let x = 1\n").unwrap();
        let canon = dunce::canonicalize(&direct).unwrap();

        let sp = SourcePackage::parse(&format!("custom={}", direct.display())).unwrap();
        assert_eq!(sp.name, "custom");
        assert_eq!(sp.dir, canon);

        let sp = SourcePackage::parse(&direct.display().to_string()).unwrap();
        assert_eq!(sp.name, "my_lib");
        assert_eq!(sp.dir, canon);

        // Crate layout (src/graphix/mod.gx): strips graphix-package- prefix
        let crate_dir = tmp.path().join("graphix-package-foo-bar");
        let gx_dir = crate_dir.join("src").join("graphix");
        fs::create_dir_all(&gx_dir).unwrap();
        fs::write(gx_dir.join("mod.gx"), "let y = 2\n").unwrap();
        let canon_gx = dunce::canonicalize(&gx_dir).unwrap();

        let sp = SourcePackage::parse(&crate_dir.display().to_string()).unwrap();
        assert_eq!(sp.name, "foo_bar");
        assert_eq!(sp.dir, canon_gx);

        // Crate layout with Cargo.toml overrides the directory name
        let wt_dir = tmp.path().join("worktree-01");
        let wt_gx = wt_dir.join("src").join("graphix");
        fs::create_dir_all(&wt_gx).unwrap();
        fs::write(
            wt_dir.join("Cargo.toml"),
            "[package]\nname = \"graphix-package-netidx-admin\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(wt_gx.join("mod.gx"), "let z = 3\n").unwrap();

        let sp = SourcePackage::parse(&wt_dir.display().to_string()).unwrap();
        assert_eq!(sp.name, "netidx_admin");
        assert_eq!(sp.dir, dunce::canonicalize(&wt_gx).unwrap());

        // Explicit NAME=DIR overrides Cargo.toml
        let sp = SourcePackage::parse(&format!("aliased={}", wt_dir.display())).unwrap();
        assert_eq!(sp.name, "aliased");
        assert_eq!(sp.dir, dunce::canonicalize(&wt_gx).unwrap());

        // scope_for_root matches only <dir>/mod.gx
        let list = [sp];
        assert_eq!(
            SourcePackage::scope_for_root(&list, &wt_gx.join("mod.gx")).as_deref(),
            Some("aliased")
        );
        assert_eq!(SourcePackage::scope_for_root(&list, &direct.join("mod.gx")), None);
    }

    #[test]
    fn parse_rejects_bad_specs() {
        let tmp = tempfile::tempdir().unwrap();
        let ok_dir = tmp.path().join("good");
        fs::create_dir(&ok_dir).unwrap();
        fs::write(ok_dir.join("mod.gx"), "let x = 1\n").unwrap();

        let empty_dir = tmp.path().join("empty");
        fs::create_dir(&empty_dir).unwrap();

        let err =
            SourcePackage::parse(&format!("my-lib={}", ok_dir.display())).unwrap_err();
        assert!(format!("{err:#}").contains("my_lib"), "{err:#}");

        for bad in [
            format!("={}", ok_dir.display()),
            "good=".to_string(),
            format!("1bad={}", ok_dir.display()),
            format!("Bad={}", ok_dir.display()),
            format!("let={}", ok_dir.display()),
            format!("mod={}", ok_dir.display()),
            format!("ok={}", empty_dir.display()),
        ] {
            assert!(SourcePackage::parse(&bad).is_err(), "expected failure for `{bad}`");
        }
    }

    #[test]
    fn register_rejects_duplicate_source_package_names() {
        let tmp = tempfile::tempdir().unwrap();
        let a = tmp.path().join("a");
        let b = tmp.path().join("b");
        for d in [&a, &b] {
            fs::create_dir(d).unwrap();
            fs::write(d.join("mod.gx"), "let x = 1\n").unwrap();
        }
        let pkgs = [
            SourcePackage::parse(&format!("dup={}", a.display())).unwrap(),
            SourcePackage::parse(&format!("dup={}", b.display())).unwrap(),
        ];
        let mut ctx = GXRt::new_state().unwrap();
        let err =
            register_packages_with_source(&mut ctx, std::iter::empty(), &pkgs, None)
                .err()
                .expect("duplicate should fail");
        assert!(format!("{err:#}").contains("duplicate --package `dup`"), "{err:#}");
    }
}

mod lockfile {
    use super::super::{
        PackageEntry, parse_lockfile_versions, read_locked_external, rewrite_manifest,
        save_lockfile, seed_lockfile, shell_metadata,
    };
    use compact_str::{CompactString, ToCompactString};
    use std::{collections::BTreeMap, fs, path::Path};

    fn write_registry_crate(reg: &Path, name: &str, version: &str, deps: &str) {
        let dir = reg.join(format!("{name}-{version}"));
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::write(
            dir.join("Cargo.toml"),
            format!(
                "[package]\nname = \"{name}\"\nversion = \"{version}\"\nedition = \"2021\"\n\
                 [dependencies]\n{deps}\n"
            ),
        )
        .unwrap();
        fs::write(dir.join("src/lib.rs"), "").unwrap();
        fs::write(dir.join(".cargo-checksum.json"), r#"{"files":{}}"#).unwrap();
    }

    fn write_fake_shell(
        dir: &Path,
        version: &str,
        reg: &Path,
        shipped_lock: Option<&str>,
    ) {
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::create_dir_all(dir.join(".cargo")).unwrap();
        fs::write(
            dir.join("Cargo.toml"),
            format!(
                "[package]\nname = \"graphix-shell\"\nversion = \"{version}\"\nedition = \"2021\"\n\
                 [dependencies]\n"
            ),
        )
        .unwrap();
        fs::write(dir.join("src/lib.rs"), "").unwrap();
        fs::write(
            dir.join(".cargo/config.toml"),
            format!(
                "[source.crates-io]\nreplace-with = \"local-reg\"\n\
                 [source.local-reg]\ndirectory = \"{}\"\n",
                reg.display().to_string().replace('\\', "/")
            ),
        )
        .unwrap();
        if let Some(lock) = shipped_lock {
            fs::write(dir.join("Cargo.lock"), lock).unwrap();
        }
    }

    fn resolved_version(metadata: &serde_json::Value, crate_name: &str) -> String {
        metadata["packages"]
            .as_array()
            .unwrap()
            .iter()
            .find(|p| p["name"].as_str() == Some(crate_name))
            .unwrap_or_else(|| panic!("crate {crate_name} missing from metadata"))["version"]
            .as_str()
            .unwrap()
            .to_string()
    }

    fn ext(pairs: &[(&str, &str)]) -> BTreeMap<CompactString, PackageEntry> {
        pairs
            .iter()
            .map(|(k, v)| {
                (k.to_compact_string(), PackageEntry::Version(v.to_compact_string()))
            })
            .collect()
    }

    /// Saving and re-seeding `Cargo.lock` keeps already-installed third-party
    /// packages (and their transitive dependencies) pinned when another package
    /// is added, lets a selective `update` move only the bumped package, and
    /// discards a stale lockfile when `graphix-shell` itself upgrades.
    #[tokio::test]
    async fn saved_lockfile_pins_third_party_packages_across_rebuilds() {
        let cargo = Path::new(env!("CARGO"));
        let tmp = tempfile::tempdir().unwrap();
        let reg = tmp.path().join("registry");
        let data_dir = tmp.path().join("data");
        let saved_lock = data_dir.join("Cargo.lock");
        fs::create_dir_all(&reg).unwrap();

        // Initial registry: alpha 1.0.0 (depends on dep-a ^1.0.0), dep-a 1.0.0, beta 1.0.0.
        write_registry_crate(&reg, "dep-a", "1.0.0", "");
        write_registry_crate(&reg, "graphix-package-alpha", "1.0.0", "dep-a = \"1.0.0\"");
        write_registry_crate(&reg, "graphix-package-beta", "1.0.0", "");

        // 1. Install alpha@1.0.0 -> resolves alpha 1.0.0 + dep-a 1.0.0 and saves Cargo.lock.
        let src1 = tmp.path().join("src1");
        write_fake_shell(&src1, "0.9.0", &reg, None);
        assert!(!seed_lockfile(&saved_lock, &src1).await.unwrap());
        rewrite_manifest(&src1, &ext(&[("alpha", "1.0.0")])).await.unwrap();
        let meta1 = shell_metadata(cargo, &src1, &[]).await.unwrap();
        assert_eq!(resolved_version(&meta1, "graphix-package-alpha"), "1.0.0");
        assert_eq!(resolved_version(&meta1, "dep-a"), "1.0.0");
        save_lockfile(&src1, &saved_lock).await.unwrap();
        assert!(saved_lock.is_file());
        assert!(!saved_lock.with_extension("lock.tmp").exists());

        // 2. Publish newer compatible versions of alpha, dep-a, and beta.
        write_registry_crate(&reg, "dep-a", "1.0.1", "");
        write_registry_crate(&reg, "graphix-package-alpha", "1.0.1", "dep-a = \"1.0.0\"");
        write_registry_crate(&reg, "graphix-package-beta", "1.0.1", "");

        // Contrast: without seeding Cargo.lock, adding beta silently upgrades alpha + dep-a.
        let src_unseeded = tmp.path().join("src_unseeded");
        write_fake_shell(&src_unseeded, "0.9.0", &reg, None);
        rewrite_manifest(&src_unseeded, &ext(&[("alpha", "1.0.0"), ("beta", "1.0.0")]))
            .await
            .unwrap();
        let meta_unseeded = shell_metadata(cargo, &src_unseeded, &[]).await.unwrap();
        assert_eq!(resolved_version(&meta_unseeded, "graphix-package-alpha"), "1.0.1");
        assert_eq!(resolved_version(&meta_unseeded, "dep-a"), "1.0.1");

        // 3. With seed_lockfile, adding beta keeps alpha AND dep-a pinned at 1.0.0.
        let src2 = tmp.path().join("src2");
        write_fake_shell(&src2, "0.9.0", &reg, None);
        assert!(seed_lockfile(&saved_lock, &src2).await.unwrap());
        rewrite_manifest(&src2, &ext(&[("alpha", "1.0.0"), ("beta", "1.0.0")]))
            .await
            .unwrap();
        let meta2 = shell_metadata(cargo, &src2, &[]).await.unwrap();
        assert_eq!(resolved_version(&meta2, "graphix-package-alpha"), "1.0.0");
        assert_eq!(resolved_version(&meta2, "dep-a"), "1.0.0");
        assert_eq!(resolved_version(&meta2, "graphix-package-beta"), "1.0.1");
        save_lockfile(&src2, &saved_lock).await.unwrap();

        // read_locked_external reports the locked versions for the matching shell only.
        let locked = read_locked_external(&saved_lock, "0.9.0").await;
        assert_eq!(locked.get("alpha").map(CompactString::as_str), Some("1.0.0"));
        assert_eq!(locked.get("beta").map(CompactString::as_str), Some("1.0.1"));
        assert!(read_locked_external(&saved_lock, "0.10.0").await.is_empty());

        // 4. Selective update: publish beta 1.0.2, bump only alpha to 1.0.1 in Cargo.toml ->
        //    alpha moves to 1.0.1 while beta stays pinned at 1.0.1.
        write_registry_crate(&reg, "graphix-package-beta", "1.0.2", "");
        let src3 = tmp.path().join("src3");
        write_fake_shell(&src3, "0.9.0", &reg, None);
        assert!(seed_lockfile(&saved_lock, &src3).await.unwrap());
        rewrite_manifest(&src3, &ext(&[("alpha", "1.0.1"), ("beta", "1.0.0")]))
            .await
            .unwrap();
        let meta3 = shell_metadata(cargo, &src3, &[]).await.unwrap();
        assert_eq!(resolved_version(&meta3, "graphix-package-alpha"), "1.0.1");
        assert_eq!(resolved_version(&meta3, "graphix-package-beta"), "1.0.1");
        assert_eq!(resolved_version(&meta3, "dep-a"), "1.0.0");

        // 5. Shell upgrade (0.9.0 -> 0.10.0): seed_lockfile keeps 0.10.0's shipped Cargo.lock.
        let src4 = tmp.path().join("src4");
        let shipped = "version = 4\n\n[[package]]\nname = \"graphix-shell\"\nversion = \"0.10.0\"\n";
        write_fake_shell(&src4, "0.10.0", &reg, Some(shipped));
        assert!(!seed_lockfile(&saved_lock, &src4).await.unwrap());
        let after = fs::read_to_string(src4.join("Cargo.lock")).unwrap();
        assert_eq!(after, shipped);
        assert_eq!(parse_lockfile_versions(&after).unwrap().0, "0.10.0");

        // 6. Corrupt saved lockfile is ignored cleanly, preserving the source's lockfile.
        let bad_lock = data_dir.join("Bad.lock");
        fs::write(&bad_lock, "not valid toml [[[").unwrap();
        assert!(!seed_lockfile(&bad_lock, &src4).await.unwrap());
        assert_eq!(fs::read_to_string(src4.join("Cargo.lock")).unwrap(), shipped);
    }
}

#[cfg(unix)]
mod command_tests {
    use super::super::*;
    use std::os::unix::fs::PermissionsExt;

    fn write_cached_shell(
        cargo_home: &Path,
        version: &str,
        extra_stdlib: &[&str],
        shipped_lock: Option<&str>,
    ) -> PathBuf {
        let dir = cargo_home
            .join("registry/src/index")
            .join(format!("graphix-shell-{version}"));
        std::fs::create_dir_all(dir.join("src")).unwrap();
        let mut features = String::from(
            "[features]\n\
             default = [\"all\"]\n\
             all = [\"str\", \"sys\", \"json\"]\n\
             str = [\"dep:graphix-package-str\"]\n\
             sys = [\"dep:graphix-package-sys\"]\n\
             json = [\"dep:graphix-package-json\", \"sys\"]\n",
        );
        let mut deps = format!(
            "[dependencies]\n\
             graphix-package = \"{version}\"\n\
             graphix-package-core = \"{version}\"\n\
             graphix-package-str = {{ version = \"{version}\", optional = true }}\n\
             graphix-package-sys = {{ version = \"{version}\", optional = true }}\n\
             graphix-package-json = {{ version = \"{version}\", optional = true }}\n"
        );
        for extra in extra_stdlib {
            features.push_str(&format!("{extra} = [\"dep:graphix-package-{extra}\"]\n"));
            deps.push_str(&format!(
                "graphix-package-{extra} = {{ version = \"{version}\", optional = true }}\n"
            ));
        }
        let manifest = format!(
            "[package]\n\
             name = \"graphix-shell\"\n\
             version = \"{version}\"\n\
             edition = \"2024\"\n\n\
             {features}\n\
             {deps}"
        );
        std::fs::write(dir.join("Cargo.toml"), manifest).unwrap();
        std::fs::write(dir.join("src/main.rs"), "fn main() {}\n").unwrap();
        if let Some(lock) = shipped_lock {
            std::fs::write(dir.join("Cargo.lock"), lock).unwrap();
        }
        dir
    }

    fn write_stub_cargo(
        dir: &Path,
        metadata_json: &str,
        built_bin: &Path,
        fail_build: bool,
        mutate_lock_on_metadata: bool,
    ) -> PathBuf {
        let meta_file = dir.join("stub-meta.json");
        std::fs::write(&meta_file, metadata_json).unwrap();
        let script = dir.join("stub-cargo");
        let built = built_bin.display();
        let meta = meta_file.display();
        let mutate = if mutate_lock_on_metadata {
            "printf '# mutated-by-metadata\\n' >> Cargo.lock\n"
        } else {
            ""
        };
        let build_body = if fail_build {
            "exit 1\n".to_string()
        } else {
            format!(
                "ver=$(sed -n 's/^version = \"\\([^\"]*\\)\"/\\1/p' Cargo.toml | head -n1)\n\
                 printf 'built-version:%s\\n' \"$ver\" > \"{built}\"\n\
                 printf '{{\"reason\":\"compiler-artifact\",\"target\":{{\"name\":\"graphix\",\"kind\":[\"bin\"]}},\"executable\":\"{built}\"}}\\n'\n\
                 exit 0\n"
            )
        };
        let body = format!(
            "#!/bin/sh\n\
             case \"$1\" in\n\
               metadata)\n\
                 {mutate}\
                 cat \"{meta}\"\n\
                 exit 0\n\
                 ;;\n\
               build)\n\
                 {build_body}\
                 ;;\n\
               *)\n\
                 exit 2\n\
                 ;;\n\
             esac\n"
        );
        std::fs::write(&script, body).unwrap();
        std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755))
            .unwrap();
        script
    }

    fn make_pm(
        tmp: &Path,
        version: &str,
        exe: PathBuf,
        cargo: PathBuf,
        cargo_home: PathBuf,
    ) -> GraphixPM {
        let cratesio = AsyncClient::new(
            "Graphix Package Tests <eestokes@pm.me>",
            Duration::from_secs(1),
        )
        .unwrap();
        GraphixPM {
            cratesio,
            cargo: Some(cargo),
            version: version.into(),
            exe: Some(exe),
            data_dir: tmp.join("data"),
            cargo_home: Some(cargo_home),
            target_dir: tmp.join("target"),
        }
    }

    fn simple_metadata(shell_ver: &str, external_crates: &[&str]) -> String {
        let mut pkgs = vec![
            serde_json::json!({"id": "shell", "name": "graphix-shell", "version": shell_ver}),
            serde_json::json!({"id": "gp", "name": "graphix-package", "version": shell_ver}),
        ];
        let mut root_deps =
            vec![serde_json::json!({"pkg": "gp", "dep_kinds": [{"kind": null}]})];
        let mut nodes = vec![serde_json::json!({"id": "gp", "deps": []})];
        for name in external_crates {
            let id = format!("ext-{name}");
            pkgs.push(serde_json::json!({
                "id": id,
                "name": format!("graphix-package-{name}"),
                "version": "1.0.0"
            }));
            root_deps.push(serde_json::json!({"pkg": id, "dep_kinds": [{"kind": null}]}));
            nodes.push(serde_json::json!({
                "id": id,
                "deps": [{"pkg": "gp", "dep_kinds": [{"kind": null}]}]
            }));
        }
        nodes.insert(0, serde_json::json!({"id": "shell", "deps": root_deps}));
        serde_json::json!({
            "packages": pkgs,
            "resolve": { "root": "shell", "nodes": nodes }
        })
        .to_string()
    }

    #[tokio::test]
    async fn list_and_new_do_not_require_cargo() {
        let tmp = tempfile::tempdir().unwrap();
        let data_dir = tmp.path().join("data");
        let mut pkgs = Packages::default();
        pkgs.install_stdlib("str");
        pkgs.remove_stdlib("gui");
        write_packages_in(&data_dir, &pkgs).await.unwrap();
        // list_packages_in reads the record directly with no GraphixPM or cargo lookup
        list_packages_in(&data_dir).await.unwrap();
        // GraphixPM::new defers cargo/exe/cargo_home lookups until a build needs them
        let mut pm = GraphixPM::new("0.9.0").await.unwrap();
        assert!(pm.cargo.is_none());
        assert!(pm.exe.is_none());
        assert!(pm.cargo_home.is_none());
        pm.data_dir = data_dir;
        pm.list().await.unwrap();
    }

    #[tokio::test]
    async fn add_packages_refuses_unnameable_packages() {
        let tmp = tempfile::tempdir().unwrap();
        let pm = make_pm(
            tmp.path(),
            "0.9.0",
            tmp.path().join("bin/graphix"),
            tmp.path().join("missing-cargo"),
            tmp.path().join("cargo-home"),
        );
        for (name, why) in
            [("2d", "must match"), ("select", "reserved word"), ("Foo", "must match")]
        {
            let err = pm
                .add_packages(&[PackageId::new(name, Some("0.1.0"))], true)
                .await
                .unwrap_err();
            assert!(err.to_string().contains(why), "{name}: {err}");
        }
        assert!(!pm.data_dir.join("packages.toml").exists());
    }

    #[tokio::test]
    async fn build_standalone_without_override_from_target_dir_and_over_running_binary() {
        let tmp = tempfile::tempdir().unwrap();
        let cargo_home = tmp.path().join("cargo-home");
        write_cached_shell(&cargo_home, "0.9.0", &[], None);

        // Place pm.exe inside a Cargo target directory marker: build_standalone
        // never replaces the running shell and must succeed without an override.
        let target_marker_dir = tmp.path().join("ws-target/debug");
        std::fs::create_dir_all(&target_marker_dir).unwrap();
        std::fs::write(tmp.path().join("ws-target/.rustc_info.json"), "{}").unwrap();
        let exe = target_marker_dir.join("graphix");
        std::fs::write(&exe, "shell-exe").unwrap();

        let pkg_dir = tmp.path().join("graphix-package-mytool");
        std::fs::create_dir_all(&pkg_dir).unwrap();
        std::fs::write(
            pkg_dir.join("Cargo.toml"),
            "[package]\nname = \"graphix-package-mytool\"\nversion = \"0.1.0\"\n\
             [dependencies]\ngraphix-package-core = \"0.9.0\"\n",
        )
        .unwrap();

        let built_bin = tmp.path().join("stub-built");
        let stub = write_stub_cargo(
            tmp.path(),
            &simple_metadata("0.9.0", &["mytool"]),
            &built_bin,
            false,
            false,
        );
        let pm = make_pm(tmp.path(), "0.9.0", exe, stub, cargo_home);

        pm.build_standalone(&pkg_dir, None).await.unwrap();
        let dest = pkg_dir.join(format!("mytool{}", std::env::consts::EXE_SUFFIX));
        assert_eq!(std::fs::read_to_string(&dest).unwrap(), "built-version:0.9.0\n");
        assert!(!pkg_dir.join(".mytool.new").exists());

        // On Linux, executing an ELF binary holds its inode busy against
        // in-place writes (ETXTBSY). Staging + rename replaces it cleanly.
        let mut child = if Path::new("/bin/sleep").is_file() {
            std::fs::copy("/bin/sleep", &dest).unwrap();
            // Concurrent tests in the same process may briefly hold a forked
            // writable fd across exec, causing transient ETXTBSY on Linux.
            let mut spawned = None;
            for _ in 0..50 {
                match std::process::Command::new(&dest).arg("30").spawn() {
                    Ok(c) => {
                        spawned = Some(c);
                        break;
                    }
                    Err(e) if e.kind() == std::io::ErrorKind::ExecutableFileBusy => {
                        std::thread::sleep(std::time::Duration::from_millis(5));
                    }
                    Err(e) => panic!("spawning staged sleep binary failed: {e}"),
                }
            }
            Some(spawned.expect("spawning staged sleep binary hit ETXTBSY after retries"))
        } else {
            None
        };
        let second = pm.build_standalone(&pkg_dir, None).await;
        if let Some(ref mut c) = child {
            let _ = c.kill();
            let _ = c.wait();
        }
        second.unwrap();
        assert_eq!(std::fs::read_to_string(&dest).unwrap(), "built-version:0.9.0\n");
        assert!(!pkg_dir.join(".mytool.new").exists());
    }

    #[tokio::test]
    async fn remove_packages_refuses_cascade_on_non_terminal_and_restores_source() {
        let tmp = tempfile::tempdir().unwrap();
        let cargo_home = tmp.path().join("cargo-home");
        let shipped_lock =
            "version = 4\n\n[[package]]\nname = \"graphix-shell\"\nversion = \"0.9.0\"\n";
        write_cached_shell(&cargo_home, "0.9.0", &[], Some(shipped_lock));

        let bin = tmp.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        let exe = bin.join("graphix");
        std::fs::write(&exe, "old-shell").unwrap();

        let built_bin = tmp.path().join("stub-built");
        let stub = write_stub_cargo(
            tmp.path(),
            &simple_metadata("0.9.0", &["extpkg"]),
            &built_bin,
            false,
            true,
        );
        let pm = make_pm(tmp.path(), "0.9.0", exe.clone(), stub, cargo_home);

        let mut pkgs = Packages::default();
        pkgs.install_stdlib("sys");
        pkgs.install_stdlib("json");
        pkgs.install_stdlib("str");
        pkgs.external.insert("extpkg".into(), PackageEntry::Version("1.0.0".into()));
        write_packages_in(&pm.data_dir, &pkgs).await.unwrap();
        let before_toml =
            std::fs::read_to_string(pm.data_dir.join("packages.toml")).unwrap();

        // Removing `sys` cascades to `json`; without --yes on a non-terminal it refuses.
        let err = pm
            .remove_packages_with(&[PackageId::new("sys", None)], false, false)
            .await
            .unwrap_err();
        assert!(err.to_string().contains("--yes"), "{err}");

        // The probe restored the unpacked source's Cargo.toml and Cargo.lock, and
        // left packages.toml and the running exe untouched.
        let unpacked = pm.data_dir.join("build/graphix-shell-0.9.0");
        let unpacked_toml = std::fs::read_to_string(unpacked.join("Cargo.toml")).unwrap();
        assert!(!unpacked_toml.contains("graphix-package-extpkg"), "{unpacked_toml}");
        assert_eq!(
            std::fs::read_to_string(unpacked.join("Cargo.lock")).unwrap(),
            shipped_lock
        );
        assert_eq!(
            std::fs::read_to_string(pm.data_dir.join("packages.toml")).unwrap(),
            before_toml
        );
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "old-shell");

        // With --yes, both `sys` and its dependent `json` are removed.
        pm.remove_packages_with(&[PackageId::new("sys", None)], true, false)
            .await
            .unwrap();
        let after = read_packages_in(&pm.data_dir).await.unwrap();
        assert!(after.is_stdlib_removed("sys"));
        assert!(after.is_stdlib_removed("json"));
        assert!(after.is_stdlib_installed("str"));
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "built-version:0.9.0\n");
    }

    #[tokio::test]
    async fn failed_build_leaves_packages_toml_untouched() {
        let tmp = tempfile::tempdir().unwrap();
        let cargo_home = tmp.path().join("cargo-home");
        write_cached_shell(&cargo_home, "0.9.0", &[], None);

        let bin = tmp.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        let exe = bin.join("graphix");
        std::fs::write(&exe, "old-shell").unwrap();

        let built_bin = tmp.path().join("stub-built");
        let stub = write_stub_cargo(
            tmp.path(),
            &simple_metadata("0.9.0", &["newpkg"]),
            &built_bin,
            true,
            false,
        );
        let pm = make_pm(tmp.path(), "0.9.0", exe.clone(), stub, cargo_home);

        let mut initial = Packages::default();
        initial.install_stdlib("str");
        write_packages_in(&pm.data_dir, &initial).await.unwrap();
        let before = std::fs::read_to_string(pm.data_dir.join("packages.toml")).unwrap();

        let err = pm
            .add_packages(&[PackageId::new("newpkg", Some("1.0.0"))], true)
            .await
            .unwrap_err();
        assert!(err.to_string().contains("cargo build"), "{err}");
        assert_eq!(
            std::fs::read_to_string(pm.data_dir.join("packages.toml")).unwrap(),
            before
        );
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "old-shell");
    }

    #[tokio::test]
    async fn update_builds_against_selected_shell_version() {
        let tmp = tempfile::tempdir().unwrap();
        let cargo_home = tmp.path().join("cargo-home");
        write_cached_shell(&cargo_home, "0.9.0", &[], None);
        write_cached_shell(&cargo_home, "0.10.0", &["newmod"], None);

        let bin = tmp.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        let exe = bin.join("graphix");
        std::fs::write(&exe, "old-shell").unwrap();

        let built_bin = tmp.path().join("stub-built");
        let stub = write_stub_cargo(
            tmp.path(),
            &simple_metadata("0.9.0", &["extpkg"]),
            &built_bin,
            false,
            false,
        );
        let pm = make_pm(tmp.path(), "0.9.0", exe.clone(), stub, cargo_home);

        let mut initial = Packages::default();
        initial.install_stdlib("str");
        initial.install_stdlib("sys");
        initial.install_stdlib("json");
        initial.external.insert("extpkg".into(), PackageEntry::Version("1.0.0".into()));
        write_packages_in(&pm.data_dir, &initial).await.unwrap();

        // 1. Decline the shell bump, accept only the external package update:
        //    update must rebuild against 0.9.0 (NOT the 0.10.0 unpacked to scan stdlib).
        let ext_latest =
            BTreeMap::from([("extpkg".to_compact_string(), "2.0.0".to_compact_string())]);
        pm.update_with(
            "0.10.0",
            &ext_latest,
            UpdateChoice::Fixed(Box::new(|_plan| {
                Outcome::Apply(Selection {
                    shell: false,
                    new_stdlib: BTreeSet::new(),
                    external: BTreeSet::from(["extpkg".to_compact_string()]),
                })
            })),
        )
        .await
        .unwrap();
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "built-version:0.9.0\n");
        let after_ext = read_packages_in(&pm.data_dir).await.unwrap();
        assert_eq!(
            after_ext.external.get("extpkg"),
            Some(&PackageEntry::Version("2.0.0".into()))
        );
        assert!(!after_ext.is_stdlib_tracked("newmod"));

        // 2. Accept the shell bump and new stdlib package:
        //    update builds against 0.10.0 and installs `newmod`.
        let stub2 = write_stub_cargo(
            tmp.path(),
            &simple_metadata("0.10.0", &["extpkg"]),
            &built_bin,
            false,
            false,
        );
        let pm2 = GraphixPM { cargo: Some(stub2), ..pm };
        pm2.update_with("0.10.0", &BTreeMap::new(), UpdateChoice::AssumeYes)
            .await
            .unwrap();
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "built-version:0.10.0\n");
        let after_bump = read_packages_in(&pm2.data_dir).await.unwrap();
        assert!(after_bump.is_stdlib_installed("newmod"));
    }
}
