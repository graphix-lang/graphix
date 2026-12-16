#[test]
fn submodule_base_follows_the_layout() {
    assert_eq!(submodule_base("/d/m.gx"), "/d/m");
    assert_eq!(submodule_base("/d/m.gxi"), "/d/m");
    assert_eq!(submodule_base("/d/m/mod.gx"), "/d/m");
    assert_eq!(submodule_base("/d/m/mod.gxi"), "/d/m");
    for p in ["/d/m.gx", "/d/m.gxi", "/d/m/mod.gx", "/d/m/mod.gxi"] {
        let p = std::path::Path::new(p);
        assert_eq!(file_submodule_base(p), std::path::Path::new("/d/m"), "{p:?}");
    }
}

use super::*;

/// Every resolver's layout decision: one implementation pairs with the
/// interface beside it; two implementations, or an interface beside the
/// unused layout, are refused.
#[test]
fn choose_layout_decides_for_every_resolver() {
    let probe = |imp: Option<&'static str>, intf: Option<&'static str>| LayoutProbe {
        implementation: ("m.gx", imp),
        interface: ("m.gxi", intf),
    };
    let probe_mod = |imp: Option<&'static str>, intf: Option<&'static str>| LayoutProbe {
        implementation: ("m/mod.gx", imp),
        interface: ("m/mod.gxi", intf),
    };
    let name = Path::from("m");
    let chosen = |l| choose_layout(&name, l).map_err(|e| e.to_string());
    assert_eq!(chosen([probe(None, None), probe_mod(None, None)]), Ok(None));
    assert_eq!(
        chosen([probe(Some("i"), Some("s")), probe_mod(None, None)]),
        Ok(Some((("m.gx", "i"), Some(("m.gxi", "s")))))
    );
    assert_eq!(
        chosen([probe(None, None), probe_mod(Some("i"), None)]),
        Ok(Some((("m/mod.gx", "i"), None)))
    );
    let both = chosen([probe(Some("a"), None), probe_mod(Some("b"), None)]);
    assert!(both.unwrap_err().contains("both define module m"));
    let stray = chosen([probe(None, Some("s")), probe_mod(Some("i"), None)]);
    assert!(stray.unwrap_err().contains("m.gxi is no interface"));
    let stray = chosen([probe(Some("i"), None), probe_mod(None, Some("s"))]);
    assert!(stray.unwrap_err().contains("m/mod.gxi is no interface"));
}
use crate::expr::WrittenAt;
use arcstr::literal;

fn vfs(files: &[(&str, &str)]) -> ResolverRef {
    VfsResolver::new(AHashMap::from_iter(
        files.iter().map(|(p, t)| {
            (Path::from(ArcStr::from(*p)), VfsEntry::from(ArcStr::from(*t)))
        }),
    ))
}

fn file(path: PathBuf, text: &str) -> Origin {
    Origin::new(None, Source::File(path), ArcStr::from(text))
}

async fn resolve_first(ori: Origin, resolvers: &[ResolverRef]) -> Result<Expr> {
    let resolvers: Resolvers = SArc::from(resolvers);
    parser::parse(ori)?[0].resolve_modules(&resolvers, None).await
}

fn body(e: &Expr) -> (&Arc<[Expr]>, &Option<Sig>) {
    match &e.kind {
        ExprKind::Module { value, .. }
            if let ModuleKind::Resolved { exprs, sig, .. } = &**value =>
        {
            (exprs, sig)
        }
        k => panic!("not a resolved module: {k:?}"),
    }
}

/// An entry whose scheme no resolver reads is skipped, never searched
/// as a directory; a drive letter is no scheme.
#[test]
fn modpath_skips_an_unread_scheme() {
    let factories = AHashMap::default();
    let mut libstate = crate::LibState::default();
    let r =
        parse_modpath(&factories, &mut libstate, None, r"netidx:/x,C:\gx,/lib").unwrap();
    assert_eq!(r.len(), 2, "{r:?}");
    assert!(format!("{:?}", r[0]).contains("gx"), "{:?}", r[0]);
}

/// Only the separator is escaped in a module path list.
#[test]
fn modpath_unescapes_the_separator() {
    let factories = AHashMap::default();
    let mut libstate = crate::LibState::default();
    let r = parse_modpath(&factories, &mut libstate, None, r"file:/a\,b,file:C:\gx\lib")
        .unwrap();
    assert_eq!(r.len(), 2);
    assert!(format!("{:?}", r[0]).contains(r#""/a,b""#), "{:?}", r[0]);
    assert!(format!("{:?}", r[1]).contains(r#"C:\\gx\\lib"#), "{:?}", r[1]);
}

/// A VFS module's submodules resolve by its module path, never
/// beside the file that declared it; the statement keeps its end.
#[tokio::test]
async fn a_vfs_body_resolves_its_submodules_in_the_vfs() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("x.gx"), "let k = 2").unwrap();
    let lib = vfs(&[("/m.gx", "mod x; let v = x::k"), ("/m/x.gx", "let k = 1")]);
    let main = file(dir.path().join("main.gx"), "mod m;");
    let files = FilesResolver::new(dir.path().to_path_buf(), None);
    let e = resolve_first(main, &[lib, files]).await.unwrap();
    assert_ne!(e.end.0, WrittenAt::NOWHERE.0);
    let (m, _) = body(&e);
    let (x, _) = body(&m[0]);
    assert!(
        matches!(&x[0].ori.source, Source::Vfs(p) if p == "/m/x"),
        "{:?}",
        x[0].ori.source
    );
}

/// A VFS body's submodule the VFS lacks is not read from the script's
/// directory under the module's path.
#[tokio::test]
async fn a_vfs_body_never_reaches_the_files() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("x.gx"), "let k = 2").unwrap();
    let lib = vfs(&[("/m.gx", "mod x; let v = x::k")]);
    let main = file(dir.path().join("main.gx"), "mod m;");
    let files = FilesResolver::new(dir.path().to_path_buf(), None);
    let e = resolve_first(main, &[lib, files]).await.unwrap_err();
    assert!(format!("{e:#}").contains("m::x"), "{e:#}");
}

/// An interface pairs with the implementation beside it only: one
/// beside the other layout is refused, naming both files.
#[tokio::test]
async fn a_vfs_interface_pairs_beside_its_implementation() {
    let lib = vfs(&[("/m/mod.gx", "let x = 1"), ("/m.gxi", "val y: i64")]);
    let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
    let e = format!("{:#}", resolve_first(main, &[lib]).await.unwrap_err());
    assert!(e.contains("/m.gxi is no interface: the module is /m/mod.gx"), "{e}");
}

/// A program's own `mod` of a package's name is its module, never the
/// package root the VFS holds for the registration.
#[tokio::test]
async fn a_root_module_named_like_a_package_is_refused() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("str.gx"), "let mine = 1").unwrap();
    let mut map = AHashMap::default();
    map.insert(Path::from("/str/mod.gx"), VfsEntry::from(literal!("let len = 2")));
    let lib = VfsResolver::with_packages(map, [literal!("str")]);
    let main = file(dir.path().join("main.gx"), "mod str;");
    let files = FilesResolver::new(dir.path().to_path_buf(), None);
    let e = resolve_first(main, &[lib, files]).await.unwrap_err();
    assert!(format!("{e:#}").contains("`str` is the name of a package"), "{e:#}");
}

/// A module file that is there but cannot be read fails the load;
/// a later resolver's module of the same name does not stand in.
#[tokio::test]
async fn an_unreadable_module_fails() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("m.gx")).unwrap();
    let files = FilesResolver::new(dir.path().to_path_buf(), None);
    let lib = vfs(&[("/m.gx", "let x = 1")]);
    let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
    assert!(resolve_first(main, &[files, lib]).await.is_err());
}

/// A parse error names the file, not the text of every file above.
#[tokio::test]
async fn a_bad_interface_names_its_file() {
    let lib = vfs(&[("/m.gx", "let x = 1"), ("/m.gxi", "val x i64")]);
    let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
    let e = resolve_first(main, &[lib]).await.unwrap_err();
    let msg = format!("{e:#}");
    assert!(!msg.contains("Origin {"), "{msg}");
}

/// `PackageFilesResolver` mounts `dir/mod.gx` (and probes `dir/mod.gxi`
/// even when absent), keeps submodules inside `dir`, and refuses a
/// program's own root `mod <pkg>;`.
#[tokio::test]
async fn package_files_resolver_loads_probes_and_guards_name() {
    let dir = tempfile::tempdir().unwrap();
    let pkg = dir.path().join("mylib");
    let app = dir.path().join("app");
    std::fs::create_dir_all(&pkg).unwrap();
    std::fs::create_dir_all(&app).unwrap();
    std::fs::write(pkg.join("mod.gx"), "mod sub;\nlet v = sub::x").unwrap();
    std::fs::write(pkg.join("sub.gx"), "let x = 1").unwrap();
    // stray file in app dir must never shadow pkg/sub.gx
    std::fs::write(app.join("sub.gx"), "let x = 99").unwrap();
    std::fs::write(app.join("mylib.gx"), "let x = 2").unwrap();

    let mut map = AHashMap::default();
    map.insert(literal!("mylib"), pkg.clone());
    let pfr = PackageFilesResolver::new(map, None);
    let app_files = FilesResolver::new(app.clone(), None);
    let resolvers: Resolvers = SArc::from([pfr.clone(), app_files.clone()]);

    // Root load from Source::Unspecified resolves pkg/mod.gx and pkg/sub.gx,
    // recording file probes for mod.gx, absent mod.gxi, and sub.gx.
    let root = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
    let expr = parser::parse(root).unwrap()[0].clone();
    let probes = Probes::default();
    let resolved = expr.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
    let (m, sig) = body(&resolved);
    assert!(sig.is_none());
    let (sub, _) = body(&m[0]);
    assert_eq!(sub[0].ori.source, Source::File(pkg.join("sub.gx")));
    let probed = probes.take();
    assert!(
        probed
            .iter()
            .any(|p| matches!(p, Probe::File(f, Some(_)) if f == &pkg.join("mod.gx")))
    );
    assert!(
        probed
            .iter()
            .any(|p| matches!(p, Probe::File(f, None) if f == &pkg.join("mod.gxi")))
    );
    assert!(
        probed
            .iter()
            .any(|p| matches!(p, Probe::File(f, Some(_)) if f == &pkg.join("sub.gx")))
    );

    // A program file's own root `mod mylib;` is refused.
    let prog = file(app.join("main.gx"), "mod mylib;");
    let err = resolve_first(prog, &[pfr, app_files]).await.unwrap_err();
    assert!(format!("{err:#}").contains("`mylib` is the name of a package"), "{err:#}");
}

#[test]
fn load_chain_detects_cycles_with_cached_hashes() {
    let mut chain = LoadChain::root(&Source::Netidx(Path::from("/m0")));
    let mut path = String::from("/m0");
    for i in 1..=200 {
        path.push_str(&format!("/m{i}"));
        let src = Source::Netidx(Path::from(ArcStr::from(path.as_str())));
        let name = Name::from(ArcStr::from(format!("m{i}")));
        chain = Some(LoadChain::push(&chain, &src, &name).unwrap());
    }
    let target = Source::Netidx(Path::from("/m0/m1/m2"));
    let err = LoadChain::push(&chain, &target, &Name::from(literal!("m2")))
        .err()
        .expect("cycle")
        .to_string();
    assert!(err.starts_with("import cycle: m2 -> m3 ->"), "{err}");
    assert!(err.contains("-> m200 -> m2 ("), "{err}");
}

#[tokio::test]
async fn a_module_with_a_shebang_parses_and_preserves_lines() {
    let dir = tempfile::tempdir().unwrap();
    let tool = dir.path().join("tool.gx");
    std::fs::write(&tool, "#!/usr/bin/env graphix\nlet x = 1;\nx\n").unwrap();
    let main = file(dir.path().join("main.gx"), "mod tool;\ntool::x");
    let files = FilesResolver::new(dir.path().to_path_buf(), None);
    let resolved = resolve_first(main, &[files]).await.unwrap();
    let (exprs, _) = body(&resolved);
    assert_eq!(exprs.len(), 2);
    assert_eq!(exprs[0].pos.line, 2);
}

#[cfg(unix)]
#[tokio::test]
async fn a_symlinked_module_pairs_interface_and_submodules_beside_real_file() {
    let dir = tempfile::tempdir().unwrap();
    let root = std::fs::canonicalize(dir.path()).unwrap();
    let shared = root.join("shared");
    let shared_sub = shared.join("common");
    let proj = root.join("proj");
    std::fs::create_dir_all(&shared_sub).unwrap();
    std::fs::create_dir_all(&proj).unwrap();
    std::fs::write(
        shared.join("common.gx"),
        "mod sub;\nlet x = sub::v;\nlet hidden = 2\n",
    )
    .unwrap();
    std::fs::write(shared.join("common.gxi"), "val x: i64\n").unwrap();
    std::fs::write(shared_sub.join("sub.gx"), "let v = 1\n").unwrap();
    std::os::unix::fs::symlink(shared.join("common.gx"), proj.join("common.gx")).unwrap();

    let main = file(proj.join("main.gx"), "mod common;\ncommon::x");
    let files = FilesResolver::new(proj.clone(), None);
    let probes = Probes::default();
    let resolvers: Resolvers = SArc::from([files]);
    let parsed = parser::parse(main).unwrap();
    let resolved = parsed[0].resolve_modules(&resolvers, Some(&probes)).await.unwrap();
    let (exprs, sig) = body(&resolved);
    assert_eq!(exprs[0].ori.source, Source::File(shared.join("common.gx")));
    let sig = sig.as_ref().expect("interface beside real file must be loaded");
    assert_eq!(sig.items.len(), 1);
    let (sub_exprs, _) = body(&exprs[0]);
    assert_eq!(sub_exprs[0].ori.source, Source::File(shared_sub.join("sub.gx")));
    assert!(probes.take().iter().any(|p| matches!(
        p,
        Probe::File(f, Some(_)) if f == &shared.join("common.gxi")
    )));
}

#[cfg(unix)]
#[tokio::test]
async fn root_file_load_follows_symlink_even_with_buffer_overrides() {
    let dir = tempfile::tempdir().unwrap();
    let root = std::fs::canonicalize(dir.path()).unwrap();
    let shared = root.join("shared");
    let proj = root.join("proj");
    std::fs::create_dir_all(&shared).unwrap();
    std::fs::create_dir_all(&proj).unwrap();
    let real_main = shared.join("main.gx");
    let real_gxi = shared.join("main.gxi");
    let link_main = proj.join("main.gx");
    std::fs::write(&real_main, "let x = 1;\nx\n").unwrap();
    std::fs::write(&real_gxi, "val x: i64\n").unwrap();
    std::os::unix::fs::symlink(&real_main, &link_main).unwrap();

    let overrides: BufferOverrides = Arc::new(Mutex::new(AHashMap::default()));
    overrides.lock().insert(link_main.clone(), literal!("let x = 2;\nx\n"));
    let loaded = RootFile::load(&link_main, Some(&overrides), None, 0).await.unwrap();
    assert_eq!(loaded.ori.source, Source::File(real_main));
    assert_eq!(loaded.ori.text, literal!("let x = 2;\nx\n"));
    assert!(loaded.sig.is_some(), "interface beside real root must be loaded");
}

#[cfg(unix)]
#[tokio::test]
async fn package_files_resolver_honors_link_keyed_interface_override() {
    let dir = tempfile::tempdir().unwrap();
    let root = std::fs::canonicalize(dir.path()).unwrap();
    let real_pkg = root.join("real_pkg");
    let link_pkg = root.join("link_pkg");
    std::fs::create_dir_all(&real_pkg).unwrap();
    std::fs::write(real_pkg.join("mod.gx"), "let x = 1;\nlet y = 2\n").unwrap();
    std::fs::write(real_pkg.join("mod.gxi"), "val x: i64\n").unwrap();
    std::os::unix::fs::symlink(&real_pkg, &link_pkg).unwrap();

    let overrides: BufferOverrides = Arc::new(Mutex::new(AHashMap::default()));
    overrides
        .lock()
        .insert(link_pkg.join("mod.gxi"), literal!("val x: i64;\nval y: i64\n"));
    let mut map = AHashMap::default();
    map.insert(literal!("mylib"), link_pkg);
    let pfr = PackageFilesResolver::new(map, Some(overrides));
    let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
    let resolved = resolve_first(main, &[pfr]).await.unwrap();
    let (exprs, sig) = body(&resolved);
    assert_eq!(exprs[0].ori.source, Source::File(real_pkg.join("mod.gx")));
    let sig = sig.as_ref().expect("interface must be loaded");
    assert_eq!(sig.items.len(), 2, "override keyed by link path must be honored");
}

#[derive(Debug)]
struct MockNetidxResolver {
    entries: AHashMap<Path, std::result::Result<ArcStr, &'static str>>,
}

impl ModuleResolver for MockNetidxResolver {
    fn resolve<'a>(
        &'a self,
        _scope: &'a ModPath,
        _parent: &'a Arc<Origin>,
        _name: &'a Path,
        _errors: &'a mut Vec<anyhow::Error>,
        _probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
        Box::pin(async { Resolution::TryNextMethod })
    }

    fn fetch_source<'a>(
        &'a self,
        source: &'a Source,
    ) -> Option<Pin<Box<dyn Future<Output = Result<Fetched>> + Send + Sync + 'a>>> {
        let Source::Netidx(p) = source else { return None };
        let res = self.entries.get(p).cloned();
        let p = p.clone();
        Some(Box::pin(async move {
            match res {
                Some(Ok(text)) => Ok(Fetched::Found(text)),
                Some(Err(msg)) => Err(anyhow!("{p}: {msg}")),
                None => Ok(Fetched::Absent(anyhow!("{p}: not found"))),
            }
        }))
    }
}

#[tokio::test]
async fn root_file_load_netidx_fetches_interface_strips_shebang_and_errors() {
    let mut entries = AHashMap::default();
    entries.insert(
        Path::from("/app/main.gx"),
        Ok(literal!("#!/usr/bin/env graphix\nlet x = 1;\nx\n")),
    );
    entries.insert(Path::from("/app/main.gxi"), Ok(literal!("val x: i64\n")));
    entries.insert(Path::from("/app/no_sig.gx"), Ok(literal!("let y = 2;\ny\n")));
    entries.insert(Path::from("/app/broken.gx"), Ok(literal!("let z = 3;\nz\n")));
    entries.insert(Path::from("/app/broken.gxi"), Err("expected a string"));
    entries.insert(Path::from("/app/plain"), Ok(literal!("42\n")));
    entries.insert(Path::from("/app/plain.gxi"), Err("must not be fetched"));
    let resolvers: Resolvers =
        SArc::from([SArc::new(MockNetidxResolver { entries }) as ResolverRef]);

    // `.gx` + `.gxi` + `#!` shebang + probes
    let probes = Probes::default();
    let root =
        RootFile::load_netidx(&Path::from("/app/main.gx"), &resolvers, Some(&probes), 7)
            .await
            .unwrap();
    assert_eq!(root.ori.source, Source::Netidx(Path::from("/app/main.gx")));
    assert_eq!(root.ori.load, 7);
    let sig = root.sig.expect("sibling .gxi must be loaded");
    assert_eq!(sig.items.len(), 1);
    assert!(matches!(
        &probes.take()[..],
        [Probe::Netidx(a), Probe::Netidx(b)]
            if a.as_ref() == "/app/main.gx" && b.as_ref() == "/app/main.gxi"
    ));

    // absent `.gxi` is allowed -> `sig: None`
    let root = RootFile::load_netidx(&Path::from("/app/no_sig.gx"), &resolvers, None, 0)
        .await
        .unwrap();
    assert!(root.sig.is_none());

    // non-absent error on sibling `.gxi` propagates
    let err = RootFile::load_netidx(&Path::from("/app/broken.gx"), &resolvers, None, 0)
        .await
        .err()
        .expect("broken .gxi must error");
    assert!(format!("{err:#}").contains("expected a string"), "{err:#}");

    // root without `.gx` extension skips `.gxi` lookup
    let root = RootFile::load_netidx(&Path::from("/app/plain"), &resolvers, None, 0)
        .await
        .unwrap();
    assert!(root.sig.is_none());

    // missing root propagates the transport's absent error
    let err = RootFile::load_netidx(&Path::from("/app/missing.gx"), &resolvers, None, 0)
        .await
        .err()
        .expect("missing root must error");
    assert!(format!("{err:#}").contains("not found"), "{err:#}");

    // empty resolvers returns clear error
    let empty: Resolvers = SArc::from([]);
    let err = RootFile::load_netidx(&Path::from("/app/main.gx"), &empty, None, 0)
        .await
        .err()
        .expect("empty resolvers must error");
    assert!(format!("{err:#}").contains("no module resolver can load"), "{err:#}");
}

#[test]
fn modpath_dirs_resolves_relative_entries_against_cwd() {
    let dir = tempfile::tempdir().unwrap();
    let root = std::fs::canonicalize(dir.path()).unwrap();
    let a = root.join("a");
    let b = root.join("b");
    std::fs::create_dir_all(a.join("mods")).unwrap();
    std::fs::create_dir_all(b.join("mods")).unwrap();

    let from_a: Vec<PathBuf> =
        modpath_dirs_from("./mods,netidx:/x,file:other", Some(&a)).collect();
    let from_b: Vec<PathBuf> =
        modpath_dirs_from("./mods,netidx:/x,file:other", Some(&b)).collect();
    assert_eq!(from_a[0], a.join("mods"));
    assert_eq!(from_b[0], b.join("mods"));
    assert_ne!(from_a[0], from_b[0]);
    assert_eq!(from_a[1], PathBuf::from("netidx:/x"));
    assert_eq!(from_b[1], PathBuf::from("netidx:/x"));
    assert_eq!(from_a[2], a.join("other"));
    assert_eq!(from_b[2], b.join("other"));
}

#[cfg(unix)]
#[tokio::test]
async fn symlink_refuses_distinct_link_side_gxi_and_probes_package_mod_gxi() {
    // t-resolver-01
    let dir = tempfile::tempdir().unwrap();
    let root = std::fs::canonicalize(dir.path()).unwrap();

    // 1) FilesResolver: symlinked m.gx + distinct link-side m.gxi refused
    let shared = root.join("shared");
    let proj = root.join("proj");
    std::fs::create_dir_all(&shared).unwrap();
    std::fs::create_dir_all(&proj).unwrap();
    std::fs::write(shared.join("m.gx"), "let x = 1;\nlet secret = 2\n").unwrap();
    std::os::unix::fs::symlink(shared.join("m.gx"), proj.join("m.gx")).unwrap();
    std::fs::write(proj.join("m.gxi"), "val x: i64\n").unwrap();
    let main =
        Origin::new(None, Source::File(proj.join("main.gx")), literal!("mod m;\nm::x"));
    let err =
        resolve_first(main, &[FilesResolver::new(proj.clone(), None)]).await.unwrap_err();
    assert!(format!("{err:#}").contains("is no interface"), "{err:#}");

    // Symlink farm pointing to the same canonical .gxi still succeeds.
    std::fs::write(shared.join("m.gxi"), "val x: i64\n").unwrap();
    std::fs::remove_file(proj.join("m.gxi")).unwrap();
    std::os::unix::fs::symlink(shared.join("m.gxi"), proj.join("m.gxi")).unwrap();
    let main =
        Origin::new(None, Source::File(proj.join("main.gx")), literal!("mod m;\nm::x"));
    let ok =
        resolve_first(main, &[FilesResolver::new(proj.clone(), None)]).await.unwrap();
    assert!(body(&ok).1.is_some());

    // 2) PackageFilesResolver: symlinked mod.gx + distinct link-side mod.gxi refused;
    //    absent link-side mod.gxi is probed so adding it invalidates cached images.
    let pkg_real = root.join("pkg_real");
    let pkg_link = root.join("pkg_link");
    std::fs::create_dir_all(&pkg_real).unwrap();
    std::fs::create_dir_all(&pkg_link).unwrap();
    std::fs::write(pkg_real.join("mod.gx"), "let x = 1;\nlet secret = 99\n").unwrap();
    std::os::unix::fs::symlink(pkg_real.join("mod.gx"), pkg_link.join("mod.gx")).unwrap();
    let mut map = AHashMap::default();
    map.insert(literal!("mylib"), pkg_link.clone());
    let pfr = PackageFilesResolver::new(map.clone(), None);
    let probes = Probes::default();
    let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
    let expr = parser::parse(main).unwrap()[0].clone();
    let resolvers: Resolvers = SArc::from([pfr.clone()]);
    expr.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
    assert!(
        probes.take().iter().any(
            |p| matches!(p, Probe::File(path, None) if path == &pkg_link.join("mod.gxi"))
        ),
        "absent pkg_link/mod.gxi must be probed for cache invalidation"
    );
    std::fs::write(pkg_link.join("mod.gxi"), "val x: i64\n").unwrap();
    let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
    let err = resolve_first(main, &[pfr]).await.unwrap_err();
    assert!(format!("{err:#}").contains("is no interface"), "{err:#}");

    // 3) RootFile::load: symlinked root .gx + distinct link-side .gxi refused
    let root_real = root.join("root_real.gx");
    let root_link = root.join("root_link.gx");
    std::fs::write(&root_real, "let x = 1;\nx\n").unwrap();
    std::os::unix::fs::symlink(&root_real, &root_link).unwrap();
    std::fs::write(root.join("root_link.gxi"), "val x: i64\n").unwrap();
    let err = RootFile::load(&root_link, None, None, 0).await.err().unwrap();
    assert!(format!("{err:#}").contains("is no interface"), "{err:#}");
}

#[test]
fn add_interface_modules_places_defaultless_subtraits_ahead_and_defers_dependent() {
    // t-resolver-02
    let sig_src = "\
val a: i64;
trait Base { val f: fn(self) -> i64 };
trait Sub1: Base {};
trait SubEq: Eq {};
trait DefBase { val g: fn(self) -> i64 = |s| a };
trait SubDef: DefBase {};
";
    let body_src = "impl Base for i64 { let f = |s| s };\nlet a = 1\n";
    let sig =
        parser::parse_sig(Origin::new(None, Source::Unspecified, ArcStr::from(sig_src)))
            .unwrap();
    let body =
        parser::parse(Origin::new(None, Source::Unspecified, ArcStr::from(body_src)))
            .unwrap();
    let merged = add_interface_modules(body, &sig);
    let pos_of = |pred: &dyn Fn(&ExprKind) -> bool| {
        merged.iter().position(|e| pred(&e.kind)).unwrap()
    };
    let impl_pos = pos_of(&|k| matches!(k, ExprKind::Impl(_)));
    let let_a_pos = pos_of(&|k| matches!(k, ExprKind::Bind(_)));
    let base_pos =
        pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "Base"));
    let sub1_pos =
        pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "Sub1"));
    let subeq_pos =
        pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "SubEq"));
    let def_pos =
        pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "DefBase"));
    let subdef_pos =
        pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "SubDef"));
    assert!(base_pos < sub1_pos && sub1_pos < subeq_pos && subeq_pos < impl_pos);
    assert!(let_a_pos < def_pos && def_pos < subdef_pos);
}

mod split_escaped_tests {
    use super::super::split_escaped;

    fn split(s: &str, n: usize) -> Vec<&str> {
        split_escaped(s, '\\', ',', n).collect()
    }

    #[test]
    fn an_escape_escapes_one_char() {
        assert_eq!(split(r"a\,,b", usize::MAX), [r"a\,", "b"]);
        assert_eq!(split(r"a\,\,b", usize::MAX), [r"a\,\,b"]);
        assert_eq!(split(r"a\\,b", usize::MAX), [r"a\\", "b"]);
        assert_eq!(split("a,b,c", 2), ["a", "b,c"]);
        assert_eq!(split("", usize::MAX), [""]);
    }
}
