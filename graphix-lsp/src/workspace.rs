//! Workspace scanner that turns a set of root directories into a
//! project graph: each `.gx`/`.gxi` file's `mod foo;` declarations are
//! resolved as the module resolver would; files with no incoming edges
//! are project roots and everything reachable from a root is its project.

use crate::{
    symbols::{self, Symbol},
    uri::canonical_path,
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_types::expr::{
    Expr, ExprKind, MODULE_LAYOUTS, ModuleKind, Origin, SigKind, Source,
    file_submodule_base, parser,
};
use poolshark::local::LPooled;
use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
    sync::Arc,
    time::SystemTime,
};
use walkdir::WalkDir;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileKind {
    Gx,
    Gxi,
}

impl FileKind {
    /// A `.gx` or a `.gxi`, by its extension.
    pub fn of(path: &Path) -> Option<Self> {
        match path.extension().and_then(|s| s.to_str()) {
            Some("gx") => Some(Self::Gx),
            Some("gxi") => Some(Self::Gxi),
            _ => None,
        }
    }
}

/// A single file in the workspace plus the names of every external
/// module it declares (`mod foo;` lines, including those inside
/// signatures of `.gxi` files).
#[derive(Debug, Clone)]
pub struct WorkspaceFile {
    pub path: PathBuf,
    pub kind: FileKind,
    pub mod_decls: Vec<ArcStr>,
    /// The text the scan read, and its top-level declarations.
    pub text: ArcStr,
    pub(crate) symbols: Arc<[Symbol]>,
    /// When the file was last written, as of the parse `mod_decls` came
    /// from.
    pub modified: Option<SystemTime>,
}

/// One project rooted at a single file. `files` is every file
/// reachable from `root` via `mod` declarations. The same file can
/// appear in multiple projects (e.g. a util shared by several tools).
#[derive(Debug, Clone)]
pub struct Project {
    pub root: PathBuf,
    pub files: AHashSet<PathBuf>,
}

/// The scanner output: every file, every project, and a reverse
/// index from file → projects containing it.
#[derive(Debug, Clone, Default)]
pub struct WorkspaceModel {
    pub files: AHashMap<PathBuf, WorkspaceFile>,
    pub projects: Vec<Project>,
    pub file_to_projects: AHashMap<PathBuf, Vec<usize>>,
}

const SKIP_DIRS: &[&str] = &["target", "node_modules", "vendor"];

/// A directory below a root that is not walked for project roots: a build
/// or vendor tree, or any dot-directory. A `mod` declaration that names one
/// still resolves its module on demand.
fn skipped(e: &walkdir::DirEntry) -> bool {
    e.depth() > 0
        && e.file_type().is_dir()
        && e.file_name()
            .to_str()
            .is_some_and(|s| s.starts_with('.') || SKIP_DIRS.contains(&s))
}

fn summarize_file(
    path: PathBuf,
    kind: FileKind,
    text: ArcStr,
    modified: Option<SystemTime>,
) -> WorkspaceFile {
    // a file the summary cannot read has neither, never the end of the scan
    let summary = std::panic::catch_unwind(|| summarize(&path, kind, text.clone()));
    let (mod_decls, symbols) = summary.unwrap_or_default();
    WorkspaceFile { path, kind, mod_decls, text, symbols, modified }
}

/// Read and summarize `path` from disk unconditionally, ignoring any cached
/// mtime. Returns `None` when `path` is not an existing regular file.
pub(crate) fn load_file_fresh(path: &Path, kind: FileKind) -> Option<WorkspaceFile> {
    let meta = std::fs::metadata(path).ok()?;
    if !meta.is_file() {
        return None;
    }
    let modified = meta.modified().ok();
    let text = std::fs::read_to_string(path).map(ArcStr::from).unwrap_or_default();
    Some(summarize_file(path.to_path_buf(), kind, text, modified))
}

/// Load `path` from disk, reusing `known` when the mtime matches.
fn load_file(
    path: &Path,
    kind: FileKind,
    known: &AHashMap<PathBuf, WorkspaceFile>,
) -> Option<WorkspaceFile> {
    let meta = std::fs::metadata(path).ok()?;
    if !meta.is_file() {
        return None;
    }
    let modified = meta.modified().ok();
    if let Some(f) = known.get(path)
        && modified.is_some()
        && f.modified == modified
    {
        return Some(f.clone());
    }
    let text = std::fs::read_to_string(path).map(ArcStr::from).unwrap_or_default();
    Some(summarize_file(path.to_path_buf(), kind, text, modified))
}

/// Walk each root and collect every `.gx`/`.gxi` file under non-skipped
/// directories. Files whose mtime matches `known` (and not listed in `force`)
/// are reused without re-parsing.
pub(crate) fn scan_files(
    roots: &[PathBuf],
    known: &AHashMap<PathBuf, WorkspaceFile>,
    force: &AHashSet<PathBuf>,
) -> AHashMap<PathBuf, WorkspaceFile> {
    let mut files: AHashMap<PathBuf, WorkspaceFile> = AHashMap::default();
    for root in roots {
        let walk = WalkDir::new(root).follow_links(true).into_iter();
        for entry in walk.filter_entry(|e| !skipped(e)) {
            let Ok(entry) = entry else { continue };
            if !entry.file_type().is_file() {
                continue;
            }
            let Some(kind) = FileKind::of(entry.path()) else { continue };
            let Ok(meta) = entry.metadata() else { continue };
            let path = canonical_path(entry.path());
            let modified = meta.modified().ok();
            let file = match known.get(&path) {
                Some(f)
                    if !force.contains(&path)
                        && modified.is_some()
                        && f.modified == modified =>
                {
                    f.clone()
                }
                Some(_) | None => {
                    let text = std::fs::read_to_string(&path)
                        .map(ArcStr::from)
                        .unwrap_or_default();
                    summarize_file(path.clone(), kind, text, modified)
                }
            };
            files.insert(path, file);
        }
    }
    files
}

/// Walk each root and collect the project graph. A file unchanged since
/// `known` saw it is not parsed again. Per-file errors are recorded as
/// empty `mod_decls` so a partially broken workspace still yields a
/// graph.
pub fn scan(roots: &[PathBuf], known: &WorkspaceModel) -> WorkspaceModel {
    let files = scan_files(roots, &known.files, &AHashSet::default());
    build_projects(files, &known.files)
}

/// A file's `mod` declarations and top-level symbols, from one parse;
/// none of either when it does not parse.
pub(crate) fn summarize(
    path: &Path,
    kind: FileKind,
    text: ArcStr,
) -> (Vec<ArcStr>, Arc<[Symbol]>) {
    let text = parser::without_shebang(&text);
    let ori = Origin::new(None, Source::File(path.to_path_buf()), text);
    let mut mods = Vec::new();
    let symbols = match kind {
        FileKind::Gx => match parser::parse(ori) {
            Err(_) => Vec::new(),
            Ok(exprs) => {
                for e in exprs.iter() {
                    file_mods(e, &mut mods);
                }
                symbols::of_exprs(&exprs)
            }
        },
        FileKind::Gxi => match parser::parse_sig(ori) {
            Err(_) => Vec::new(),
            Ok(sig) => {
                for item in sig.items.iter() {
                    if let SigKind::Module(name) = &item.kind {
                        mods.push(name.name.clone());
                    }
                }
                symbols::of_sig(&sig)
            }
        },
    };
    (mods, symbols.into())
}

/// Every `mod name;` that loads a file, wherever it stands: the resolver
/// loads one in a block or a lambda as at the top; a `dynamic` module
/// loads none.
fn file_mods(e: &Expr, out: &mut Vec<ArcStr>) {
    if let ExprKind::Module { name, value } = &e.kind
        && let ModuleKind::Unresolved { .. } = &**value
    {
        out.push(name.name.clone());
    }
    e.for_each_child(&mut |c| file_mods(c, out));
}

/// Compute the reachable file set for every potential project root
/// (every `.gx` file in `files`), loading skipped-directory modules on
/// demand, mark files imported by any project, and declare project roots
/// as the unimported `.gx` files.
pub(crate) fn build_projects(
    mut files: AHashMap<PathBuf, WorkspaceFile>,
    known: &AHashMap<PathBuf, WorkspaceFile>,
) -> WorkspaceModel {
    // Only files present before on-demand resolution are root candidates;
    // modules loaded on demand from skipped directories stay under their
    // importing root.
    let candidates: Vec<PathBuf> = files
        .iter()
        .filter(|(_, wf)| wf.kind == FileKind::Gx)
        .map(|(p, _)| p.clone())
        .collect();
    let mut reachable: AHashMap<PathBuf, AHashSet<PathBuf>> = AHashMap::default();
    for path in candidates {
        let reached = bfs_from_root(&path, &mut files, known);
        reachable.insert(path, reached);
    }
    // A root's `mod`s resolve beside it and a module's under its own name,
    // so which files are roots depends on the roots. From every file a
    // root, each round's roots are the files the last round's do not reach;
    // the rounds settle or alternate (a mod cycle no root reaches), and
    // then each file of either round roots.
    let gx: BTreeSet<&PathBuf> = reachable.keys().collect();
    let unreached = |roots: &BTreeSet<&PathBuf>| -> BTreeSet<&PathBuf> {
        let mut imported: AHashSet<&PathBuf> = AHashSet::default();
        for root in roots {
            imported.extend(reachable[*root].iter().filter(|f| f != root));
        }
        gx.iter().copied().filter(|f| !imported.contains(f)).collect()
    };
    let mut roots = gx.clone();
    let mut last = BTreeSet::new();
    loop {
        let next = unreached(&roots);
        if next == roots {
            break;
        }
        if next == last {
            roots.extend(next);
            break;
        }
        last = std::mem::replace(&mut roots, next);
    }
    let roots: Vec<PathBuf> = roots.into_iter().cloned().collect();
    let mut projects: Vec<Project> = Vec::new();
    for root in roots {
        let project_files = reachable.get(&root).cloned().unwrap_or_else(|| {
            let mut s = AHashSet::default();
            s.insert(root.clone());
            s
        });
        projects.push(Project { root, files: project_files });
    }
    let mut file_to_projects: AHashMap<PathBuf, Vec<usize>> = AHashMap::default();
    for (idx, project) in projects.iter().enumerate() {
        for f in &project.files {
            file_to_projects.entry(f.clone()).or_default().push(idx);
        }
    }
    WorkspaceModel { files, projects, file_to_projects }
}

/// BFS from a hypothetical project root, mirroring the runtime's
/// filesystem resolver: symlinks are followed to their real files so each
/// module's interface and submodules resolve beside the real file.
fn bfs_from_root(
    root: &Path,
    files: &mut AHashMap<PathBuf, WorkspaceFile>,
    known: &AHashMap<PathBuf, WorkspaceFile>,
) -> AHashSet<PathBuf> {
    let root_dir = root.parent().map(Path::to_path_buf).unwrap_or_default();
    let mut out: AHashSet<PathBuf> = AHashSet::default();
    let mut stack: Vec<(PathBuf, PathBuf)> = vec![(root.to_path_buf(), root_dir)];
    while let Some((file, submod_dir)) = stack.pop() {
        if !out.insert(file.clone()) {
            continue;
        }
        // Pull in the file's `.gxi`/`.gx` sibling beside the real file,
        // loading it on demand if its directory was skipped during the scan.
        let gxi = canonical_path(&file.with_extension("gxi"));
        let gx = canonical_path(&file.with_extension("gx"));
        if let Some(kind) = files.get(&file).map(|wf| wf.kind) {
            let (sibling, sib_kind) = match kind {
                FileKind::Gx => (gxi.clone(), FileKind::Gxi),
                FileKind::Gxi => (gx.clone(), FileKind::Gx),
            };
            if files.contains_key(&sibling) {
                out.insert(sibling);
            } else if let Some(wf) = load_file(&sibling, sib_kind, known) {
                files.insert(sibling.clone(), wf);
                out.insert(sibling);
            }
        }
        // Resolve every external `mod foo` from the .gx or its .gxi sibling.
        let mut decls: LPooled<Vec<ArcStr>> = LPooled::take();
        for f in [&file, &gxi, &gx] {
            if let Some(wf) = files.get(f) {
                decls.extend(wf.mod_decls.iter().cloned());
            }
        }
        for name in decls.iter() {
            if let Some(target) = resolve_mod(&submod_dir, name, files, known) {
                let next_dir = file_submodule_base(&target);
                stack.push((target, next_dir));
            }
        }
    }
    out
}

/// The module a root is checked as the body of: `x` for the
/// `src/graphix/mod.gx` of a crate named `graphix-package-<x>`.
pub fn detect_package_scope(root: &Path) -> Option<ArcStr> {
    let stem = root.file_stem().and_then(|s| s.to_str())?;
    if stem != "mod" {
        return None;
    }
    let graphix_dir = root.parent()?; // .../src/graphix
    if graphix_dir.file_name().and_then(|s| s.to_str()) != Some("graphix") {
        return None;
    }
    let src_dir = graphix_dir.parent()?; // .../src
    if src_dir.file_name().and_then(|s| s.to_str()) != Some("src") {
        return None;
    }
    let crate_dir = src_dir.parent()?; // crate root
    let manifest = crate_dir.join("Cargo.toml");
    let text = std::fs::read_to_string(&manifest).ok()?;
    let manifest: toml::Table = toml::from_str(&text).ok()?;
    let name = manifest.get("package")?.get("name")?.as_str()?;
    let suffix = name.strip_prefix("graphix-package-")?;
    if suffix.is_empty() {
        return None;
    }
    // the module is named for the crate, as `defpackage!` does
    Some(ArcStr::from(suffix.replace('-', "_")))
}

/// Resolve `mod name` declared under `dir` to its canonical implementation
/// file, laid out as the resolver lays modules out (`MODULE_LAYOUTS`); its
/// interface is the file beside it. Modules inside skipped directories or
/// symlink targets outside the scan root are loaded and summarized on demand.
fn resolve_mod(
    dir: &Path,
    name: &str,
    files: &mut AHashMap<PathBuf, WorkspaceFile>,
    known: &AHashMap<PathBuf, WorkspaceFile>,
) -> Option<PathBuf> {
    for (imp, _) in MODULE_LAYOUTS {
        let candidate =
            canonical_path(&dir.join(format_compact!("{name}{imp}").as_str()));
        if files.contains_key(&candidate) {
            return Some(candidate);
        }
        if let Some(wf) = load_file(&candidate, FileKind::Gx, known) {
            files.insert(candidate.clone(), wf);
            return Some(candidate);
        }
    }
    None
}

#[cfg(test)]
mod tests {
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
        let main_project = m
            .projects
            .iter()
            .find(|p| p.root.ends_with("main.gx"))
            .expect("main is a root");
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
        std::os::unix::fs::symlink(shared.join("common.gx"), proj.join("common.gx"))
            .unwrap();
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
        let main = m
            .projects
            .iter()
            .find(|p| p.root.ends_with("main.gx"))
            .expect("main is a root");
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
}
