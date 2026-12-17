//! `file://` URI ↔ filesystem path conversion, with percent-encoding
//! so any absolute path round-trips, spelled as VS Code spells it.

use lsp_types::Uri;
use percent_encoding::{AsciiSet, CONTROLS};
#[cfg(unix)]
use percent_encoding::{percent_decode_str, percent_encode};
use std::{
    path::{Path, PathBuf},
    str::FromStr,
};

/// Characters percent-encoded inside a URI path segment: the WHATWG
/// path percent-encode set plus `%`, what the URI type refuses in a path
/// (`[ ] ^ | \`), and what VS Code encodes besides (`( ) ! $ & ' + , ; = @ : *`),
/// with `/` left readable.
const PATH_ENCODE: &AsciiSet = &CONTROLS
    .add(b' ')
    .add(b'"')
    .add(b'#')
    .add(b'<')
    .add(b'>')
    .add(b'?')
    .add(b'`')
    .add(b'{')
    .add(b'}')
    .add(b'%')
    .add(b'[')
    .add(b']')
    .add(b'^')
    .add(b'|')
    .add(b'\\')
    .add(b'(')
    .add(b')')
    .add(b'!')
    .add(b'$')
    .add(b'&')
    .add(b'\'')
    .add(b'+')
    .add(b',')
    .add(b';')
    .add(b'=')
    .add(b'@')
    .add(b':')
    .add(b'*');

/// Convert a `file://` URI to a filesystem path. Returns `None` for
/// non-`file` schemes and, on Unix, remote hosts (anything other than
/// empty or `localhost`).
pub fn uri_to_path(uri: &Uri) -> Option<PathBuf> {
    let rest = uri.as_str().strip_prefix("file://")?;
    #[cfg(unix)]
    {
        use std::os::unix::ffi::OsStringExt;
        // an absolute path beginning with `/`, or `localhost/<path>`
        let path = match rest.strip_prefix("localhost") {
            Some(p) if p.starts_with('/') => p,
            _ if rest.starts_with('/') => rest,
            _ => return None,
        };
        let bytes: Vec<u8> = percent_decode_str(path).collect();
        Some(PathBuf::from(std::ffi::OsString::from_vec(bytes)))
    }
    #[cfg(not(unix))]
    windows::path_of(rest).map(PathBuf::from)
}

/// Follow symlinks so the server, workspace graph, and module resolver key
/// every existing file by its real path. For an unsaved path not yet on disk,
/// canonicalize its parent directory when present.
pub(crate) fn canonical_path(path: &Path) -> PathBuf {
    if let Ok(p) = dunce::canonicalize(path) {
        return p;
    }
    if let (Some(parent), Some(name)) = (path.parent(), path.file_name())
        && let Ok(canon_parent) = dunce::canonicalize(parent)
    {
        return canon_parent.join(name);
    }
    dunce::simplified(path).to_path_buf()
}

/// Decode `uri` to a filesystem path and canonicalize it via [`canonical_path`].
pub(crate) fn canonical_uri_path(uri: &Uri) -> Option<PathBuf> {
    uri_to_path(uri).map(|p| canonical_path(&p))
}

/// Convert an absolute filesystem path to a `file://` URI; `None` for a
/// relative one. On Unix a path's bytes are encoded, so one that is not
/// UTF-8 has a URI too.
pub fn path_to_uri(path: &Path) -> Option<Uri> {
    if !path.has_root() {
        return None;
    }
    #[cfg(unix)]
    let uri_str = {
        use std::os::unix::ffi::OsStrExt;
        format!("file://{}", percent_encode(path.as_os_str().as_bytes(), PATH_ENCODE))
    };
    #[cfg(not(unix))]
    let uri_str = windows::uri_of(path.to_str()?)?;
    Uri::from_str(&uri_str).ok()
}

/// The Windows spelling: a drive path is `file:///C%3A/x/a%20b.gx` for
/// `C:\x\a b.gx`, and a host names a UNC share, `file://server/share/a.gx`
/// for `\\server\share\a.gx`.
#[cfg(any(not(unix), test))]
mod windows {
    use super::PATH_ENCODE;
    use percent_encoding::{percent_decode_str, utf8_percent_encode};

    fn is_drive(p: &str) -> bool {
        matches!(p.as_bytes(), [l, b':', ..] if l.is_ascii_alphabetic())
    }

    /// The path of the URI whose text after `file://` is `rest`.
    pub(super) fn path_of(rest: &str) -> Option<String> {
        let (host, path) = rest.split_at(rest.find('/')?);
        let path = percent_decode_str(path).decode_utf8().ok()?;
        let path = match host {
            "" | "localhost" => match path.strip_prefix('/') {
                Some(p) if is_drive(p) => p.to_string(),
                _ => return None,
            },
            host => format!("//{host}{path}"),
        };
        Some(path.replace('/', "\\"))
    }

    /// The `file://` URI of the absolute path `path`.
    pub(super) fn uri_of(path: &str) -> Option<String> {
        use std::borrow::Cow;
        let path = path.replace('\\', "/");
        let path = if let Some(unc) = path.strip_prefix("//?/UNC/") {
            Cow::Owned(format!("//{unc}"))
        } else if let Some(drive) = path.strip_prefix("//?/").filter(|p| is_drive(p)) {
            Cow::Borrowed(drive)
        } else {
            Cow::Borrowed(path.as_str())
        };
        let (host, path) = match path.strip_prefix("//") {
            Some(unc) => unc.split_at(unc.find('/')?),
            None if is_drive(&path) => ("", &*format!("/{path}")),
            None => return None,
        };
        Some(format!("file://{host}{}", utf8_percent_encode(path, PATH_ENCODE)))
    }
}

#[cfg(test)]
#[path = "uri_test.rs"]
mod tests;
