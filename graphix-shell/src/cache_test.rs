use super::*;

#[cfg(unix)]
mod privacy {
    use super::*;
    use std::os::unix::fs::{PermissionsExt, symlink};

    fn cache(base: &FsPath) -> RegistrationCache {
        RegistrationCache {
            root: base.join("graphix/registration"),
            build: "build".into(),
            registration: "registration".into(),
            program: None,
        }
    }

    fn mode(path: &FsPath, mode: u32) {
        fs::set_permissions(path, fs::Permissions::from_mode(mode)).unwrap();
    }

    #[test]
    fn owned_cache_base_links_are_trusted() {
        for relative in [false, true] {
            let tmp = tempfile::tempdir().unwrap();
            let base = tmp.path().join("cache");
            let target = tmp.path().join("real-cache");
            fs::create_dir(&target).unwrap();
            mode(&target, 0o700);
            symlink(if relative { FsPath::new("real-cache") } else { &target }, &base)
                .unwrap();
            let cache = cache(&base);
            cache.store_registration(b"entry").unwrap();
            let (_, bytes) = cache.load(Entry::Registration).unwrap();
            assert_eq!(bytes.as_ref(), b"entry");
            assert!(target.join("graphix/registration/build/registration.img").is_file());
            assert!(fs::symlink_metadata(base).unwrap().is_symlink());
        }
    }

    #[test]
    fn unsafe_cache_base_link_targets_are_refused_before_creation() {
        let tmp = tempfile::tempdir().unwrap();
        let base = tmp.path().join("cache");
        let target = tmp.path().join("real-cache");
        fs::create_dir(&target).unwrap();
        symlink(&target, &base).unwrap();
        let cache = cache(&base);
        for bits in [0o702, 0o777] {
            mode(&target, bits);
            assert!(cache.load(Entry::Registration).is_none());
            assert!(cache.store_registration(b"entry").is_err());
            assert!(!target.join("graphix").exists());
        }
        mode(&target, 0o700);
        cache.store_registration(b"entry").unwrap();
        for bits in [0o702, 0o777] {
            mode(&target, bits);
            assert!(cache.load(Entry::Registration).is_none());
            assert!(cache.store_registration(b"replacement").is_err());
        }
        fs::remove_file(&base).unwrap();
        symlink("/", &base).unwrap();
        if fs::metadata("/").unwrap().uid() != unsafe { libc::geteuid() } {
            assert!(cache.load(Entry::Registration).is_none());
            assert!(cache.store_registration(b"entry").is_err());
        }
    }

    #[test]
    fn group_writable_cache_base_is_used() {
        for link in [false, true] {
            let tmp = tempfile::tempdir().unwrap();
            let target = tmp.path().join("real-cache");
            fs::create_dir(&target).unwrap();
            mode(&target, 0o770);
            let base = match link {
                false => target.clone(),
                true => {
                    let base = tmp.path().join("cache");
                    symlink(&target, &base).unwrap();
                    base
                }
            };
            let cache = cache(&base);
            cache.store_registration(b"entry").unwrap();
            let (_, bytes) = cache.load(Entry::Registration).unwrap();
            assert_eq!(bytes.as_ref(), b"entry");
            for dir in [&target.join("graphix"), &cache.root, &cache.dir()] {
                let bits = fs::metadata(dir).unwrap().mode() & 0o777;
                assert_eq!(bits & 0o077, 0, "{} mode {bits:o}", dir.display());
            }
        }
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn foreign_cache_base_link_is_refused_even_with_a_private_target() {
        let link = FsPath::new("/proc/self");
        let metadata = fs::symlink_metadata(link).unwrap();
        assert!(metadata.is_symlink());
        check_private(&fs::metadata(link).unwrap()).unwrap();
        if metadata.uid() != unsafe { libc::geteuid() } {
            let tmp = tempfile::tempdir().unwrap();
            let chain = tmp.path().join("cache");
            symlink(link, &chain).unwrap();
            for base in [link, &chain] {
                let error = cache(base).directories(false).unwrap_err();
                assert!(
                    format_compact!("{error:#}").contains("owned by the current user"),
                    "{error:#}"
                );
            }
        }
    }

    #[test]
    fn invalid_cache_base_links_are_refused() {
        let tmp = tempfile::tempdir().unwrap();
        let base = tmp.path().join("cache");
        let target = tmp.path().join("target");
        let cache = cache(&base);
        symlink(&target, &base).unwrap();
        assert!(cache.store_registration(b"entry").is_err());
        assert!(!target.exists());
        fs::write(&target, b"file").unwrap();
        assert!(cache.store_registration(b"entry").is_err());
        fs::remove_file(&target).unwrap();
        symlink(&base, &target).unwrap();
        assert!(cache.store_registration(b"entry").is_err());
        assert!(cache.load(Entry::Registration).is_none());
    }

    #[test]
    fn shared_entries_are_never_loaded() {
        let tmp = tempfile::tempdir().unwrap();
        let cache = cache(tmp.path());
        cache.store_registration(b"entry").unwrap();
        assert!(cache.load(Entry::Registration).is_some());
        let path = cache.path(Entry::Registration).unwrap();
        for bits in [0o660, 0o602, 0o666] {
            mode(&path, bits);
            assert!(cache.load(Entry::Registration).is_none(), "mode {bits:o}");
            cache.store_registration(b"replacement").unwrap();
            assert!(cache.load(Entry::Registration).is_some(), "mode {bits:o}");
        }
    }

    #[test]
    fn shared_directories_are_never_used() {
        let tmp = tempfile::tempdir().unwrap();
        let base = tmp.path().join("cache");
        let cache = cache(&base);
        cache.store_registration(b"entry").unwrap();
        let base_bits: &[u32] = &[0o702, 0o777];
        let own_bits: &[u32] = &[0o720, 0o702, 0o777];
        for (dir, bits) in [
            (&base, base_bits),
            (&base.join("graphix"), own_bits),
            (&cache.root, own_bits),
            (&cache.dir(), own_bits),
        ] {
            for &bits in bits {
                mode(dir, bits);
                assert!(
                    cache.load(Entry::Registration).is_none(),
                    "{} mode {bits:o}",
                    dir.display()
                );
                assert!(cache.store_registration(b"replacement").is_err());
                mode(dir, 0o700);
            }
        }
        assert!(cache.load(Entry::Registration).is_some());
    }

    #[test]
    fn cache_links_are_not_followed() {
        let tmp = tempfile::tempdir().unwrap();
        let cache = cache(&tmp.path().join("cache"));
        cache.store_registration(b"entry").unwrap();
        let entry = cache.path(Entry::Registration).unwrap();
        let real = tmp.path().join("real-entry");
        fs::rename(&entry, &real).unwrap();
        symlink(&real, &entry).unwrap();
        assert!(cache.load(Entry::Registration).is_none());
        cache.store_registration(b"replacement").unwrap();
        assert!(!fs::symlink_metadata(&entry).unwrap().is_symlink());
        assert_eq!(fs::read(&real).unwrap(), b"entry");
        fs::remove_file(&entry).unwrap();
        fs::rename(real, &entry).unwrap();
        let dir = cache.dir();
        let real = tmp.path().join("real-build");
        fs::rename(&dir, &real).unwrap();
        symlink(&real, &dir).unwrap();
        assert!(cache.load(Entry::Registration).is_none());
        assert!(cache.store_registration(b"replacement").is_err());
    }

    #[test]
    fn foreign_ownership_is_refused() {
        let metadata = fs::metadata("/").unwrap();
        if metadata.uid() != unsafe { libc::geteuid() } {
            assert!(check_private(&metadata).is_err());
        }
    }

    #[test]
    fn collection_does_not_follow_a_build_link() {
        let tmp = tempfile::tempdir().unwrap();
        let cache = cache(&tmp.path().join("cache"));
        cache.store_registration(b"entry").unwrap();
        let outside = tmp.path().join("outside");
        fs::create_dir(&outside).unwrap();
        let file = outside.join("keep.img");
        fs::write(&file, b"keep").unwrap();
        fs::File::open(&file).unwrap().set_modified(SystemTime::UNIX_EPOCH).unwrap();
        symlink(&outside, cache.root.join("another-build")).unwrap();
        cache.collect();
        assert_eq!(fs::read(file).unwrap(), b"keep");
    }

    #[test]
    fn newly_created_cache_is_private() {
        let tmp = tempfile::tempdir().unwrap();
        let base = tmp.path().join("cache");
        let cache = cache(&base);
        cache.store_registration(b"entry").unwrap();
        for dir in [&base, &base.join("graphix"), &cache.root, &cache.dir()] {
            assert_eq!(fs::metadata(dir).unwrap().permissions().mode() & 0o777, 0o700);
        }
        let entry = cache.path(Entry::Registration).unwrap();
        assert_eq!(fs::metadata(entry).unwrap().permissions().mode() & 0o777, 0o600);
    }
}

/// The test binary is linked with a build id on Linux; the walker
/// finds it and it is stable across calls.
#[test]
fn build_id_is_read_from_the_executable() {
    let id = build_id();
    assert_eq!(id, build_id());
    if cfg!(target_os = "linux") {
        let id = id.unwrap();
        assert_eq!(id.len(), 40, "{id}");
    }
}

fn thin_macho(uuid: [u8; 16]) -> Vec<u8> {
    let mut b = vec![0xcf, 0xfa, 0xed, 0xfe];
    b.resize(32, 0);
    b[16..20].copy_from_slice(&2u32.to_le_bytes());
    // LC_SEGMENT_64 stand-in, then LC_UUID
    b.extend_from_slice(&0x19u32.to_le_bytes());
    b.extend_from_slice(&16u32.to_le_bytes());
    b.extend_from_slice(&[0; 8]);
    b.extend_from_slice(&0x1bu32.to_le_bytes());
    b.extend_from_slice(&24u32.to_le_bytes());
    b.extend_from_slice(&uuid);
    b
}

#[test]
fn macho_uuid_is_the_build_id() {
    let uuid = *b"0123456789abcdef";
    let want = format!("macho-{}", hex(&uuid));
    let thin = thin_macho(uuid);
    assert_eq!(macho_build_id(&thin).as_deref(), Some(want.as_str()));
    let mut fat = vec![0xca, 0xfe, 0xba, 0xbe, 0, 0, 0, 1];
    fat.extend_from_slice(&[0; 8]);
    fat.extend_from_slice(&64u32.to_be_bytes());
    fat.extend_from_slice(&(thin.len() as u32).to_be_bytes());
    fat.resize(64, 0);
    fat.extend_from_slice(&thin);
    assert_eq!(macho_build_id(&fat).as_deref(), Some(want.as_str()));
    assert_eq!(macho_build_id(&thin[..40]), None);
}

/// The record of `main`'s program as module resolution makes it,
/// with `main`'s directory and then `search` on the module path, as
/// the shell puts them.
fn record_of(main: &FsPath, search: &[PathBuf]) -> Vec<u8> {
    use graphix_compiler::expr::{FilesResolver, Probes, ResolverRef, RootFile};
    let rt = tokio::runtime::Builder::new_current_thread().enable_all().build().unwrap();
    rt.block_on(async {
        let probes = Probes::default();
        let root =
            RootFile::load(&main.to_path_buf(), None, Some(&probes), 0).await.unwrap();
        let dirs = std::iter::once(main.parent().unwrap().to_path_buf())
            .chain(search.iter().cloned());
        let resolvers: Vec<ResolverRef> =
            dirs.map(|d| FilesResolver::new(d, None)).collect();
        let resolvers = std::sync::Arc::from(resolvers);
        for e in root.exprs.iter() {
            e.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
        }
        sources_record(&probes.take()).unwrap()
    })
}

#[cfg(unix)]
fn record_contains(record: &[u8], needle: &[u8]) -> bool {
    record.windows(needle.len()).any(|w| w == needle)
}

#[test]
fn a_program_entry_misses_when_a_source_changes() {
    let dir = tempfile::tempdir().unwrap();
    let main = dir.path().join("main.gx");
    let m = dir.path().join("m.gx");
    fs::write(&main, "mod m;\nm::x").unwrap();
    fs::write(&m, "let x = 1").unwrap();
    let record = record_of(&main, &[]);
    assert!(sources_unchanged(&record));
    fs::write(&m, "let x = 2").unwrap();
    assert!(!sources_unchanged(&record), "an edited module");
    fs::write(&m, "let x = 1").unwrap();
    for added in [dir.path().join("m.gxi"), dir.path().join("main.gxi")] {
        fs::write(&added, "val x: i64").unwrap();
        assert!(!sources_unchanged(&record), "{} added", added.display());
        fs::remove_file(&added).unwrap();
    }
    // the layout m.gx would conflict with
    fs::create_dir(dir.path().join("m")).unwrap();
    for added in [dir.path().join("m/mod.gx"), dir.path().join("m/mod.gxi")] {
        fs::write(&added, "let x = 2").unwrap();
        assert!(!sources_unchanged(&record), "{} added", added.display());
        fs::remove_file(&added).unwrap();
    }
    assert!(sources_unchanged(&record));
    fs::remove_file(&m).unwrap();
    assert!(!sources_unchanged(&record), "a deleted module");
}

#[test]
fn a_program_entry_misses_when_a_module_is_shadowed() {
    let dir = tempfile::tempdir().unwrap();
    let (proj, early, late) =
        (dir.path().join("proj"), dir.path().join("early"), dir.path().join("late"));
    for d in [&proj, &early, &late] {
        fs::create_dir(d).unwrap();
    }
    let main = proj.join("main.gx");
    fs::write(&main, "mod m;\nm::x").unwrap();
    fs::write(late.join("m.gx"), "let x = 1").unwrap();
    let record = record_of(&main, &[early.clone(), late.clone()]);
    assert!(sources_unchanged(&record));
    for shadow in [proj.join("m.gx"), early.join("m.gx")] {
        fs::write(&shadow, "let x = 2").unwrap();
        assert!(!sources_unchanged(&record), "{} shadows m", shadow.display());
        fs::remove_file(&shadow).unwrap();
    }
    fs::create_dir(early.join("m")).unwrap();
    fs::write(early.join("m").join("mod.gx"), "let x = 2").unwrap();
    assert!(!sources_unchanged(&record), "early/m/mod.gx shadows m");
}

/// A path probed through a regular file, or at a dangling symlink, is
/// absent to the compile and so to the check of its record.
#[cfg(unix)]
#[test]
fn a_program_entry_restores_over_paths_that_name_nothing() {
    let dir = tempfile::tempdir().unwrap();
    let main = dir.path().join("main.gx");
    fs::write(&main, "mod m;\nm::x").unwrap();
    fs::write(dir.path().join("m.gx"), "let x = 1").unwrap();
    fs::write(dir.path().join("m"), "not a module").unwrap();
    std::os::unix::fs::symlink("/nonexistent/target", dir.path().join("m.gxi")).unwrap();
    let record = record_of(&main, &[]);
    assert!(record_contains(&record, b"m/mod.gx"));
    assert!(record_contains(&record, b"m.gxi"));
    assert!(sources_unchanged(&record));
}

#[cfg(unix)]
#[test]
fn symlink_retargeting_and_non_utf8_probes_invalidate_cache() {
    use graphix_compiler::expr::{
        Origin, PackageFilesResolver, Probes, ResolverRef, Source, parser,
    };
    use std::os::unix::{ffi::OsStrExt, fs::symlink};

    let dir = tempfile::tempdir().unwrap();
    let root = fs::canonicalize(dir.path()).unwrap();

    // 1) Symlinked `m.gx` retargeted to a directory whose `m.gx` has
    //    identical text but a different submodule `m/sub.gx` must miss.
    let (proj, a, b) = (root.join("proj"), root.join("a"), root.join("b"));
    for d in [&proj, &a.join("m"), &b.join("m")] {
        fs::create_dir_all(d).unwrap();
    }
    fs::write(a.join("m.gx"), "mod sub;\nlet x = sub::v").unwrap();
    fs::write(a.join("m/sub.gx"), "let v = 1").unwrap();
    fs::write(b.join("m.gx"), "mod sub;\nlet x = sub::v").unwrap();
    fs::write(b.join("m/sub.gx"), "let v = 2").unwrap();
    let link_m = proj.join("m.gx");
    symlink(a.join("m.gx"), &link_m).unwrap();
    let main = proj.join("main.gx");
    fs::write(&main, "mod m;\nm::x").unwrap();
    let record = record_of(&main, &[]);
    assert!(sources_unchanged(&record));
    fs::remove_file(&link_m).unwrap();
    symlink(b.join("m.gx"), &link_m).unwrap();
    assert!(
        !sources_unchanged(&record),
        "retargeting symlinked m.gx with identical text must invalidate"
    );
    fs::remove_file(&link_m).unwrap();
    symlink(a.join("m.gx"), &link_m).unwrap();
    assert!(sources_unchanged(&record));

    // 2) Symlinked `.gxi` deleted or retargeted must miss even while the
    //    original target stays on disk unchanged.
    let gxi_v1 = root.join("v1.gxi");
    let gxi_v2 = root.join("v2.gxi");
    fs::write(&gxi_v1, "val x: i64\n").unwrap();
    fs::write(&gxi_v2, "val x: i64\n").unwrap();
    let link_gxi = a.join("m.gxi");
    symlink(&gxi_v1, &link_gxi).unwrap();
    let record = record_of(&main, &[]);
    assert!(sources_unchanged(&record));
    fs::remove_file(&link_gxi).unwrap();
    assert!(!sources_unchanged(&record), "deleting symlinked .gxi must invalidate");
    symlink(&gxi_v2, &link_gxi).unwrap();
    assert!(
        !sources_unchanged(&record),
        "retargeting symlinked .gxi with identical text must invalidate"
    );
    fs::remove_file(&link_gxi).unwrap();

    // 3) Symlinked `--package` `mod.gx` retargeted or deleted must miss.
    let (pkg_a, pkg_b) = (root.join("pkg_a"), root.join("pkg_b"));
    fs::create_dir_all(&pkg_a).unwrap();
    fs::create_dir_all(&pkg_b).unwrap();
    fs::write(pkg_a.join("mod.gx"), "mod sub;\nlet x = sub::v").unwrap();
    fs::write(pkg_a.join("sub.gx"), "let v = 1").unwrap();
    fs::write(pkg_b.join("mod.gx"), "mod sub;\nlet x = sub::v").unwrap();
    fs::write(pkg_b.join("sub.gx"), "let v = 2").unwrap();
    let link_pkg = root.join("link_pkg");
    symlink(&pkg_a, &link_pkg).unwrap();
    let rt = tokio::runtime::Builder::new_current_thread().enable_all().build().unwrap();
    let pkg_record = rt.block_on(async {
        let mut pkgs = ahash::AHashMap::default();
        pkgs.insert(arcstr::literal!("mylib"), link_pkg.clone());
        let pfr = PackageFilesResolver::new(pkgs, None);
        let resolvers: std::sync::Arc<[ResolverRef]> = std::sync::Arc::from([pfr]);
        let probes = Probes::default();
        let expr = parser::parse(Origin::new(
            None,
            Source::Unspecified,
            arcstr::literal!("mod mylib;"),
        ))
        .unwrap()[0]
            .clone();
        expr.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
        sources_record(&probes.take()).unwrap()
    });
    assert!(sources_unchanged(&pkg_record));
    fs::remove_file(&link_pkg).unwrap();
    symlink(&pkg_b, &link_pkg).unwrap();
    assert!(
        !sources_unchanged(&pkg_record),
        "retargeting symlinked --package dir must invalidate"
    );
    fs::remove_file(&link_pkg).unwrap();
    assert!(
        !sources_unchanged(&pkg_record),
        "deleting symlinked --package dir must invalidate"
    );

    // 4) Non-UTF-8 negative probe path must round-trip losslessly and miss
    //    once a shadowing file is created at that exact raw OS path.
    let non_utf8_dir = root.join(std::ffi::OsStr::from_bytes(b"dir_\xff_mod"));
    fs::create_dir_all(&non_utf8_dir).unwrap();
    let late = root.join("late");
    fs::create_dir_all(&late).unwrap();
    fs::write(late.join("k.gx"), "let x = 1").unwrap();
    let main2 = root.join("main2.gx");
    fs::write(&main2, "mod k;\nk::x").unwrap();
    let record = record_of(&main2, &[non_utf8_dir.clone(), late]);
    assert!(sources_unchanged(&record));
    fs::write(non_utf8_dir.join("k.gx"), "let x = 2").unwrap();
    assert!(
        !sources_unchanged(&record),
        "creating shadowing file inside non-UTF-8 directory must invalidate"
    );
}

#[test]
fn cache_keys_depend_on_isa_and_build_fingerprint() {
    let prog = Load::Text(arcstr::literal!("1 + 1"));
    let (reg_a, prog_a) =
        cache_keys(&[1], "x86_64 has_avx2", 100, "mod core", Some(&prog), &[0; 8], &[]);
    let (reg_b, prog_b) =
        cache_keys(&[1], "x86_64 has_sse42", 100, "mod core", Some(&prog), &[0; 8], &[]);
    let (reg_c, prog_c) =
        cache_keys(&[1], "x86_64 has_avx2", 200, "mod core", Some(&prog), &[0; 8], &[]);
    assert_ne!(reg_a, reg_b);
    assert_ne!(prog_a, prog_b);
    assert_ne!(reg_a, reg_c);
    assert_ne!(prog_a, prog_c);
}
