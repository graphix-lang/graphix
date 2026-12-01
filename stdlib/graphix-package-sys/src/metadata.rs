use crate::{io_failed, ioerr};
use std::{
    fs::FileType,
    time::{SystemTime, UNIX_EPOCH},
};

use arcstr::{ArcStr, literal};
use chrono::{DateTime, TimeDelta, Utc};
use graphix_compiler::rep;
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use netidx_value::Value;

#[builtin]
pub(crate) async fn sys_fs_is_file(path: ArcStr) -> Result<ArcStr, Value> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| io_failed(format_args!("can't stat {path}"), &e))?;
    match m.is_file() {
        true => Ok(path),
        false => Err(ioerr!(InvalidInput, "{path}: not a file")),
    }
}

#[builtin]
pub(crate) async fn sys_fs_is_dir(path: ArcStr) -> Result<ArcStr, Value> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| io_failed(format_args!("can't stat {path}"), &e))?;
    match m.is_dir() {
        true => Ok(path),
        false => Err(ioerr!(InvalidInput, "{path}: not a directory")),
    }
}

pub(crate) fn convert_filetype(typ: FileType) -> Value {
    #[cfg(unix)]
    let tag = {
        use std::os::unix::fs::FileTypeExt;
        if typ.is_dir() {
            literal!("Dir")
        } else if typ.is_file() {
            literal!("File")
        } else if typ.is_symlink() {
            literal!("Symlink")
        } else if typ.is_block_device() {
            literal!("BlockDev")
        } else if typ.is_char_device() {
            literal!("CharDev")
        } else if typ.is_fifo() {
            literal!("Fifo")
        } else if typ.is_socket() {
            literal!("Socket")
        } else {
            return Value::Null;
        }
    };
    #[cfg(windows)]
    let tag = {
        use std::os::windows::fs::FileTypeExt;
        if typ.is_dir() {
            literal!("Dir")
        } else if typ.is_file() {
            literal!("File")
        } else if typ.is_symlink_file() {
            literal!("Symlink")
        } else if typ.is_symlink_dir() {
            literal!("SymlinkDir")
        } else {
            return Value::Null;
        }
    };
    rep::make_variant(tag, [])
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

pub(crate) fn convert_metadata(m: std::fs::Metadata) -> Value {
    let accessed = m.accessed().ok().and_then(utc);
    let created = m.created().ok().and_then(utc);
    let modified = m.modified().ok().and_then(utc);
    let kind = convert_filetype(m.file_type());
    let len = m.len();
    let permissions = {
        #[cfg(unix)]
        {
            use std::os::unix::fs::MetadataExt;
            Value::U32(m.mode())
        }
        #[cfg(windows)]
        {
            rep::make_variant(
                literal!("ReadOnly"),
                [Value::Bool(m.permissions().readonly())],
            )
        }
    };
    #[derive(IntoValue)]
    #[value(shape = "graphix_compiler::rep::GraphixShape")]
    struct Fields {
        accessed: Option<DateTime<Utc>>,
        created: Option<DateTime<Utc>>,
        kind: Value,
        len: u64,
        modified: Option<DateTime<Utc>>,
        permissions: Value,
    }
    Fields { accessed, created, kind, len, modified, permissions }.into()
}

#[builtin]
pub(crate) async fn sys_fs_metadata(
    follow_symlinks: bool,
    path: ArcStr,
) -> Result<Value, Value> {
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
    use bytes::Bytes;

    pub(crate) fn assert_path_error(value: &Value, path: &str) {
        let Value::Error(error) = value else {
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
        let fields = rep::struct_fields(&md).unwrap_or_else(|| panic!("{md:?}"));
        for name in ["accessed", "modified"] {
            assert_eq!(rep::field_named(fields, name).unwrap().1, &Value::Null);
        }
        let before = UNIX_EPOCH - Duration::from_millis(1500);
        assert_eq!(utc(before).unwrap().timestamp_millis(), -1500);
        assert_eq!(utc(SystemTime::UNIX_EPOCH).unwrap().timestamp(), 0);
    }
}
