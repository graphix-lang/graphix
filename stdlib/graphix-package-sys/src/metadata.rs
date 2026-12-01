use crate::{IoError, io_failed, ioerr};
use arcstr::ArcStr;
use chrono::{DateTime, TimeDelta, Utc};
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use std::{
    fs::FileType,
    time::{SystemTime, UNIX_EPOCH},
};

#[builtin]
pub(crate) async fn sys_fs_is_file(path: ArcStr) -> Result<ArcStr, IoError> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| io_failed(format_args!("can't stat {path}"), &e))?;
    match m.is_file() {
        true => Ok(path),
        false => Err(ioerr!(InvalidInput, "{path}: not a file")),
    }
}

#[builtin]
pub(crate) async fn sys_fs_is_dir(path: ArcStr) -> Result<ArcStr, IoError> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| io_failed(format_args!("can't stat {path}"), &e))?;
    match m.is_dir() {
        true => Ok(path),
        false => Err(ioerr!(InvalidInput, "{path}: not a directory")),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum FileKind {
    Dir,
    File,
    Symlink,
    #[cfg(windows)]
    SymlinkDir,
    #[cfg(unix)]
    BlockDev,
    #[cfg(unix)]
    CharDev,
    #[cfg(unix)]
    Fifo,
    #[cfg(unix)]
    Socket,
}

#[cfg(unix)]
pub(crate) type Permissions = u32;

#[cfg(windows)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum Permissions {
    ReadOnly(bool),
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct Metadata {
    pub(crate) accessed: Option<DateTime<Utc>>,
    pub(crate) created: Option<DateTime<Utc>>,
    pub(crate) kind: Option<FileKind>,
    pub(crate) len: u64,
    pub(crate) modified: Option<DateTime<Utc>>,
    pub(crate) permissions: Permissions,
}

pub(crate) fn convert_filetype(typ: FileType) -> Option<FileKind> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::FileTypeExt;
        if typ.is_dir() {
            Some(FileKind::Dir)
        } else if typ.is_file() {
            Some(FileKind::File)
        } else if typ.is_symlink() {
            Some(FileKind::Symlink)
        } else if typ.is_block_device() {
            Some(FileKind::BlockDev)
        } else if typ.is_char_device() {
            Some(FileKind::CharDev)
        } else if typ.is_fifo() {
            Some(FileKind::Fifo)
        } else if typ.is_socket() {
            Some(FileKind::Socket)
        } else {
            None
        }
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::FileTypeExt;
        if typ.is_dir() {
            Some(FileKind::Dir)
        } else if typ.is_file() {
            Some(FileKind::File)
        } else if typ.is_symlink_file() {
            Some(FileKind::Symlink)
        } else if typ.is_symlink_dir() {
            Some(FileKind::SymlinkDir)
        } else {
            None
        }
    }
}

fn utc(t: SystemTime) -> Option<DateTime<Utc>> {
    let (since, after) = match t.duration_since(UNIX_EPOCH) {
        Ok(d) => (d, true),
        Err(e) => (e.duration(), false),
    };
    let since = TimeDelta::from_std(since).ok()?;
    if after {
        DateTime::UNIX_EPOCH.checked_add_signed(since)
    } else {
        DateTime::UNIX_EPOCH.checked_sub_signed(since)
    }
}

pub(crate) fn convert_metadata(m: std::fs::Metadata) -> Metadata {
    let accessed = m.accessed().ok().and_then(utc);
    let created = m.created().ok().and_then(utc);
    let modified = m.modified().ok().and_then(utc);
    let kind = convert_filetype(m.file_type());
    let len = m.len();
    let permissions = {
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            m.mode()
        }
        #[cfg(windows)]
        {
            Permissions::ReadOnly(m.permissions().readonly())
        }
    };
    Metadata { accessed, created, kind, len, modified, permissions }
}

#[builtin]
pub(crate) async fn sys_fs_metadata(
    follow_symlinks: bool,
    path: ArcStr,
) -> Result<Metadata, IoError> {
    let md = if follow_symlinks {
        tokio::fs::metadata(&*path).await
    } else {
        tokio::fs::symlink_metadata(&*path).await
    };
    md.map(convert_metadata)
        .map_err(|e| io_failed(format_args!("could not stat {path}"), &e))
}

#[cfg(test)]
pub(crate) mod test {
    use super::*;
    use crate::{convert_path, dir, fs};
    use arcstr::literal;
    use bytes::Bytes;
    use graphix_compiler::rep;
    use netidx_value::Value;

    pub(crate) fn assert_path_error(error: &IoError, path: &str) {
        let value = error.clone().into_error();
        let Value::Error(error) = &value else {
            panic!("expected IOError, got {value:?}")
        };
        let Some((tag, [kind, Value::String(message)])) = rep::variant(error) else {
            panic!("expected a tagged error's kind and text")
        };
        assert_eq!(tag, "IOError");
        assert!(rep::variant(kind).is_some(), "the kind is a variant: {kind:?}");
        assert!(message.contains(path), "path missing: {message}");
        assert!(!message.contains("Os {"), "debug error: {message}");
        assert!(!message.contains("Caused by:"), "debug context: {message}");
    }

    #[tokio::test]
    async fn filesystem_errors_include_paths_and_display_text() {
        let dir = tempfile::tempdir().unwrap();
        let path = convert_path(&dir.path().join("missing/leaf"));
        let errors = [
            sys_fs_is_file(path.clone()).await.unwrap_err(),
            sys_fs_is_dir(path.clone()).await.unwrap_err(),
            sys_fs_metadata(true, path.clone()).await.unwrap_err(),
            sys_fs_metadata(false, path.clone()).await.unwrap_err(),
            fs::sys_fs_read_all(path.clone()).await.unwrap_err(),
            fs::sys_fs_read_all_bin(path.clone()).await.unwrap_err(),
            fs::sys_fs_write_all(path.clone(), literal!("data")).await.unwrap_err(),
            fs::sys_fs_write_all_bin(path.clone(), Bytes::from_static(b"data"))
                .await
                .unwrap_err(),
            fs::sys_fs_remove_file(path.clone()).await.unwrap_err(),
            dir::sys_fs_create_dir(false, path.clone()).await.unwrap_err(),
            dir::sys_fs_remove_dir(false, path.clone()).await.unwrap_err(),
        ];
        for error in errors {
            assert_path_error(&error, &path);
        }
        let dir_path = convert_path(dir.path());
        assert_path_error(
            &sys_fs_is_file(dir_path.clone()).await.unwrap_err(),
            &dir_path,
        );
        let file_path = dir.path().join("file");
        std::fs::write(&file_path, b"").unwrap();
        let file_path = convert_path(&file_path);
        assert_path_error(
            &sys_fs_is_dir(file_path.clone()).await.unwrap_err(),
            &file_path,
        );
    }

    #[tokio::test]
    async fn a_time_chrono_cannot_hold_is_null() {
        use std::time::Duration;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("far");
        let file = std::fs::File::create(&path).unwrap();
        let far = UNIX_EPOCH + Duration::from_secs(99_999_999_999_999);
        file.set_times(std::fs::FileTimes::new().set_accessed(far).set_modified(far))
            .unwrap();
        drop(file);
        let md = sys_fs_metadata(true, convert_path(&path)).await.unwrap();
        assert_eq!(md.accessed, None);
        assert_eq!(md.modified, None);
        let before = UNIX_EPOCH - Duration::from_millis(1500);
        assert_eq!(utc(before).unwrap().timestamp_millis(), -1500);
        assert_eq!(utc(SystemTime::UNIX_EPOCH).unwrap().timestamp(), 0);
    }
}
