use super::*;

fn roundtrip(p: &str) {
    let path = PathBuf::from(p);
    let uri = path_to_uri(&path).expect("encode");
    let back = uri_to_path(&uri).expect("decode");
    assert_eq!(back, path, "roundtrip failed via uri {}", uri.as_str());
}

#[test]
fn plain_path_roundtrip() {
    roundtrip("/tmp/foo.gx");
    roundtrip("/home/user/project/src/main.gx");
}

#[test]
fn path_with_spaces_roundtrip() {
    roundtrip("/tmp/has space/file.gx");
    let uri = path_to_uri(Path::new("/tmp/has space/file.gx")).unwrap();
    assert_eq!(uri.as_str(), "file:///tmp/has%20space/file.gx");
}

#[test]
fn path_with_special_chars_roundtrip() {
    roundtrip("/tmp/a#b.gx");
    roundtrip("/tmp/a%b.gx");
    roundtrip("/tmp/a?b.gx");
    roundtrip("/tmp/a b#c%d?e.gx");
}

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

#[test]
fn path_with_unicode_roundtrip() {
    roundtrip("/tmp/café.gx");
    roundtrip("/tmp/日本語.gx");
}

#[test]
fn localhost_host_accepted() {
    let uri = Uri::from_str("file://localhost/tmp/foo.gx").unwrap();
    assert_eq!(uri_to_path(&uri).unwrap(), PathBuf::from("/tmp/foo.gx"));
}

#[test]
fn non_file_scheme_rejected() {
    let uri = Uri::from_str("https://example.com/foo").unwrap();
    assert!(uri_to_path(&uri).is_none());
}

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
    ] {
        assert_eq!(windows::uri_of(path).as_deref(), Some(uri));
        assert!(Uri::from_str(uri).is_ok(), "{uri}");
        let rest = uri.strip_prefix("file://").unwrap();
        assert_eq!(windows::path_of(rest).as_deref(), Some(path));
    }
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
