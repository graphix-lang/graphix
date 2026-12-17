use super::*;

#[cfg(unix)]
fn roundtrip(p: &str) {
    let path = PathBuf::from(p);
    let uri = path_to_uri(&path).expect("encode");
    let back = uri_to_path(&uri).expect("decode");
    assert_eq!(back, path, "roundtrip failed via uri {}", uri.as_str());
}

#[cfg(unix)]
#[test]
fn plain_path_roundtrip() {
    roundtrip("/tmp/foo.gx");
    roundtrip("/home/user/project/src/main.gx");
}

#[cfg(unix)]
#[test]
fn path_with_spaces_roundtrip() {
    roundtrip("/tmp/has space/file.gx");
    let uri = path_to_uri(Path::new("/tmp/has space/file.gx")).unwrap();
    assert_eq!(uri.as_str(), "file:///tmp/has%20space/file.gx");
}

#[cfg(unix)]
#[test]
fn path_with_special_chars_roundtrip() {
    roundtrip("/tmp/a#b.gx");
    roundtrip("/tmp/a%b.gx");
    roundtrip("/tmp/a?b.gx");
    roundtrip("/tmp/a b#c%d?e.gx");
}

#[cfg(unix)]
#[test]
fn path_with_brackets_and_vscode_specials_roundtrip() {
    roundtrip("/tmp/[x]/a^b|c\\d.gx");
    roundtrip("/tmp/proj (copy)/a!$&'+,;=@.gx");
    let uri = path_to_uri(Path::new("/tmp/proj (copy)/main.gx")).unwrap();
    assert_eq!(uri.as_str(), "file:///tmp/proj%20%28copy%29/main.gx");
}

#[cfg(unix)]
#[test]
fn non_utf8_path_roundtrip() {
    use std::os::unix::ffi::OsStrExt;
    let path = Path::new(std::ffi::OsStr::from_bytes(b"/tmp/a \xff.gx"));
    let uri = path_to_uri(path).expect("encode");
    assert_eq!(uri_to_path(&uri).expect("decode"), path);
}

#[cfg(unix)]
#[test]
fn path_with_unicode_roundtrip() {
    roundtrip("/tmp/café.gx");
    roundtrip("/tmp/日本語.gx");
}

#[test]
fn localhost_host_accepted() {
    #[cfg(unix)]
    {
        let uri = Uri::from_str("file://localhost/tmp/foo.gx").unwrap();
        assert_eq!(uri_to_path(&uri).unwrap(), PathBuf::from("/tmp/foo.gx"));
    }
    #[cfg(windows)]
    {
        let uri = Uri::from_str("file://localhost/C%3A/tmp/foo.gx").unwrap();
        assert_eq!(uri_to_path(&uri).unwrap(), PathBuf::from(r"C:\tmp\foo.gx"));
    }
}

#[test]
fn non_file_scheme_rejected() {
    let uri = Uri::from_str("https://example.com/foo").unwrap();
    assert!(uri_to_path(&uri).is_none());
}

#[cfg(unix)]
#[test]
fn remote_host_rejected() {
    let uri = Uri::from_str("file://otherhost/tmp/foo").unwrap();
    assert!(uri_to_path(&uri).is_none());
}

#[test]
fn windows_paths_roundtrip() {
    for (path, uri) in [
        (r"C:\x\a b.gx", "file:///C%3A/x/a%20b.gx"),
        (r"\\server\share\a.gx", "file://server/share/a.gx"),
        (
            r"C:\proj (copy)\a!$&'+,;=@.gx",
            "file:///C%3A/proj%20%28copy%29/a%21%24%26%27%2B%2C%3B%3D%40.gx",
        ),
        (r"C:\tmp\café.gx", "file:///C%3A/tmp/caf%C3%A9.gx"),
        (r"C:\tmp\日本語.gx", "file:///C%3A/tmp/%E6%97%A5%E6%9C%AC%E8%AA%9E.gx"),
    ] {
        assert_eq!(windows::uri_of(path).as_deref(), Some(uri));
        let parsed = Uri::from_str(uri).unwrap_or_else(|e| panic!("{uri}: {e}"));
        let rest = uri.strip_prefix("file://").unwrap();
        assert_eq!(windows::path_of(rest).as_deref(), Some(path));
        #[cfg(windows)]
        {
            assert_eq!(path_to_uri(Path::new(path)).as_ref(), Some(&parsed));
            assert_eq!(uri_to_path(&parsed), Some(PathBuf::from(path)));
        }
        #[cfg(not(windows))]
        let _ = parsed;
    }
    // verbatim prefixes from canonicalize strip to standard Windows URIs
    assert_eq!(
        windows::uri_of(r"\\?\C:\x\a b.gx").as_deref(),
        Some("file:///C%3A/x/a%20b.gx")
    );
    assert_eq!(
        windows::uri_of(r"\\?\UNC\server\share\a.gx").as_deref(),
        Some("file://server/share/a.gx")
    );
    // as VS Code spells a drive
    assert_eq!(
        windows::path_of("/c%3A/proj/main.gx").as_deref(),
        Some(r"c:\proj\main.gx")
    );
    assert_eq!(windows::uri_of(r"\x\rootless.gx"), None);
}

#[test]
fn relative_path_rejected() {
    assert!(path_to_uri(Path::new("relative/path")).is_none());
}
