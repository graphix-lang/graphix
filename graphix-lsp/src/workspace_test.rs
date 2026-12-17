use super::*;

fn write(p: &Path, s: &str) {
    if let Some(parent) = p.parent() {
        std::fs::create_dir_all(parent).unwrap();
    }
    std::fs::write(p, s).unwrap();
}

fn make_dir() -> tempfile::TempDir {
    tempfile::tempdir().unwrap()
}

#[test]
fn flat_project_with_shared_util() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("util.gx"), "let helper = |x: i64| -> i64 x;\n");
    write(&root.join("tool_a.gx"), "mod util;\nuse util;\nutil::helper(1)\n");
    write(&root.join("tool_b.gx"), "mod util;\nuse util;\nutil::helper(2)\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    assert_eq!(m.files.len(), 3);
    // util is shared, tool_a and tool_b are distinct project roots
    let project_names: Vec<String> = m
        .projects
        .iter()
        .filter_map(|p| p.root.file_name()?.to_str().map(str::to_string))
        .collect();
    assert!(project_names.contains(&"tool_a.gx".into()));
    assert!(project_names.contains(&"tool_b.gx".into()));
    assert!(!project_names.contains(&"util.gx".into()));
    // util.gx appears in both projects' file sets
    let util = root.join("util.gx");
    let containing = m.file_to_projects.get(&util).cloned().unwrap_or_default();
    assert_eq!(containing.len(), 2);
}

/// A module's `mod` resolves under the module, never to a script
/// beside it, so that script still roots its own project.
#[test]
fn a_module_does_not_import_a_script_beside_it() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("app.gx"), "mod util;\nutil::v\n");
    write(&root.join("util.gx"), "mod tool;\nlet v = tool::w;\n");
    write(&root.join("util").join("tool.gx"), "let w = 1;\n");
    write(&root.join("tool.gx"), "mod lib;\nlib::x + 1\n");
    write(&root.join("lib.gx"), "let x = 1;\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    let mut roots: Vec<_> = m.projects.iter().map(|p| p.root.clone()).collect();
    roots.sort();
    assert_eq!(roots, [root.join("app.gx"), root.join("tool.gx")]);
    let lib = &m.file_to_projects[&root.join("lib.gx")];
    assert_eq!(
        lib.iter().map(|i| &m.projects[*i].root).collect::<Vec<_>>(),
        [&root.join("tool.gx")]
    );
}

/// Files whose `mod`s only reach each other all root.
#[test]
fn an_unrooted_mod_cycle_roots_each_file() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("a.gx"), "mod b;\n");
    write(&root.join("b.gx"), "mod a;\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    assert_eq!(m.projects.len(), 2);
}

#[test]
fn nested_module_lookup() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("main.gx"), "mod sub;\n");
    write(&root.join("sub.gx"), "mod inner;\nlet x = 1;\n");
    write(&root.join("sub").join("inner.gx"), "let y = 2;\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    let main_project =
        m.projects.iter().find(|p| p.root.ends_with("main.gx")).expect("main is a root");
    assert!(main_project.files.contains(&root.join("sub.gx")));
    assert!(main_project.files.contains(&root.join("sub").join("inner.gx")));
}

#[test]
fn dot_directories_below_a_root_are_not_scanned() {
    let dir = make_dir();
    let root = dir.path().join(".proj");
    write(&root.join("main.gx"), "1\n");
    write(&root.join(".claude").join("worktrees").join("a.gx"), "1\n");
    write(&root.join("vendor").join("b.gx"), "1\n");
    let m = scan(&[root.clone()], &WorkspaceModel::default());
    assert_eq!(m.files.keys().collect::<Vec<_>>(), [&root.join("main.gx")]);
}

/// The resolver follows symlinks to the real module, so a module under a
/// linked directory is in its project under its canonical path (and a
/// symlink loop back to the project does not hang or duplicate it).
#[cfg(unix)]
#[test]
fn a_module_under_a_linked_directory_is_in_its_project() {
    let dir = make_dir();
    let base = canonical_path(dir.path());
    let root = base.join("proj");
    let real_util = base.join("shared").join("util").join("mod.gx");
    write(&root.join("main.gx"), "mod util;\nutil::v\n");
    write(&real_util, "let v = 1;\n");
    std::os::unix::fs::symlink("../shared/util", root.join("util")).unwrap();
    std::os::unix::fs::symlink("../../proj", root.join("util").join("loop")).unwrap();
    let m = scan(&[root.clone()], &WorkspaceModel::default());
    let roots: Vec<_> = m.projects.iter().map(|p| &p.root).collect();
    assert_eq!(roots, [&root.join("main.gx")]);
    assert!(m.projects[0].files.contains(&real_util));
}

/// A symlinked module file pulls its `.gxi` interface and submodules beside
/// the real file rather than beside the symlink.
#[cfg(unix)]
#[test]
fn a_symlinked_module_pulls_real_interface_and_submodules() {
    let dir = make_dir();
    let base = canonical_path(dir.path());
    let proj = base.join("proj");
    let shared = base.join("shared");
    write(&proj.join("main.gx"), "mod common;\ncommon::x\n");
    write(&shared.join("common.gx"), "mod sub;\nlet x = sub::v;\n");
    write(&shared.join("common.gxi"), "val x: i64;\n");
    write(&shared.join("common").join("sub.gx"), "let v = 1;\n");
    std::os::unix::fs::symlink(shared.join("common.gx"), proj.join("common.gx")).unwrap();
    let m = scan(&[proj.clone()], &WorkspaceModel::default());
    let roots: Vec<_> = m.projects.iter().map(|p| &p.root).collect();
    assert_eq!(roots, [&proj.join("main.gx")]);
    let files = &m.projects[0].files;
    assert!(files.contains(&shared.join("common.gx")));
    assert!(files.contains(&shared.join("common.gxi")));
    assert!(files.contains(&shared.join("common").join("sub.gx")));
}

#[test]
fn detects_graphix_package_scope() {
    let dir = make_dir();
    let crate_dir = dir.path().join("graphix-package-tui");
    write(
        &crate_dir.join("Cargo.toml"),
        "[package]\nname = \"graphix-package-tui\"\nversion = \"0.1.0\"\n",
    );
    let mod_path = crate_dir.join("src").join("graphix").join("mod.gx");
    write(&mod_path, "let x = 1\n");
    assert_eq!(detect_package_scope(&mod_path).as_deref(), Some("tui"));
}

#[test]
fn a_dashed_package_is_scoped_by_its_crate_name() {
    let dir = make_dir();
    write(
        &dir.path().join("Cargo.toml"),
        "[package]\nname = \"graphix-package-netidx-admin\"\n",
    );
    let mod_path = dir.path().join("src").join("graphix").join("mod.gx");
    write(&mod_path, "let x = 1\n");
    assert_eq!(detect_package_scope(&mod_path).as_deref(), Some("netidx_admin"));
}

#[test]
fn no_package_scope_outside_graphix_layout() {
    let dir = make_dir();
    // mod.gx not under src/graphix → not a package root
    let mod_path = dir.path().join("graphix-package-tui").join("mod.gx");
    write(&mod_path, "let x = 1\n");
    write(
        &dir.path().join("graphix-package-tui").join("Cargo.toml"),
        "[package]\nname = \"graphix-package-tui\"\n",
    );
    assert_eq!(detect_package_scope(&mod_path), None);
}

#[test]
fn no_package_scope_for_non_graphix_crate() {
    let dir = make_dir();
    let crate_dir = dir.path().join("some-other-crate");
    write(&crate_dir.join("Cargo.toml"), "[package]\nname = \"some-other-crate\"\n");
    let mod_path = crate_dir.join("src").join("graphix").join("mod.gx");
    write(&mod_path, "let x = 1\n");
    assert_eq!(detect_package_scope(&mod_path), None);
}

#[test]
fn gxi_pulled_in_with_gx() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("main.gx"), "mod api\n");
    write(&root.join("api.gxi"), "val foo: i64;\n");
    write(&root.join("api.gx"), "let foo = 1;\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    let main =
        m.projects.iter().find(|p| p.root.ends_with("main.gx")).expect("main is a root");
    assert!(main.files.contains(&root.join("api.gx")));
    assert!(main.files.contains(&root.join("api.gxi")));
}

#[test]
fn a_module_in_a_skipped_directory_is_in_its_project() {
    let dir = make_dir();
    let root = dir.path();
    write(&root.join("main.gx"), "mod target;\ntarget::v\n");
    write(&root.join("target").join("mod.gxi"), "val v: i64;\n");
    write(&root.join("target").join("mod.gx"), "mod inner;\nlet v = inner::x;\n");
    write(&root.join("target").join("inner.gx"), "let x = 1;\n");
    write(&root.join("target").join("unrelated.gx"), "1\n");
    let m = scan(&[root.to_path_buf()], &WorkspaceModel::default());
    let roots: Vec<_> = m.projects.iter().map(|p| &p.root).collect();
    assert_eq!(roots, [&root.join("main.gx")]);
    let files = &m.projects[0].files;
    assert!(files.contains(&root.join("target").join("mod.gx")));
    assert!(files.contains(&root.join("target").join("mod.gxi")));
    assert!(files.contains(&root.join("target").join("inner.gx")));
    assert!(!files.contains(&root.join("target").join("unrelated.gx")));
    assert!(!m.files.contains_key(&root.join("target").join("unrelated.gx")));
}
