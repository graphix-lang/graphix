use super::*;
use crate::{convert_path, dir, fs};
use arcstr::literal;
use bytes::Bytes;
use graphix_compiler::rep;
use netidx_value::Value;

pub(crate) fn assert_path_error(error: &IoError, path: &str) {
    let value = error.clone().into_error();
    let Value::Error(error) = &value else { panic!("expected IOError, got {value:?}") };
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
    assert_path_error(&sys_fs_is_file(dir_path.clone()).await.unwrap_err(), &dir_path);
    let file_path = dir.path().join("file");
    std::fs::write(&file_path, b"").unwrap();
    let file_path = convert_path(&file_path);
    assert_path_error(&sys_fs_is_dir(file_path.clone()).await.unwrap_err(), &file_path);
}

#[tokio::test]
async fn a_time_chrono_cannot_hold_is_null() {
    use std::time::Duration;
    #[cfg(unix)]
    {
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
    }
    let before = UNIX_EPOCH - Duration::from_millis(1500);
    assert_eq!(utc(before).unwrap().timestamp_millis(), -1500);
    assert_eq!(utc(SystemTime::UNIX_EPOCH).unwrap().timestamp(), 0);
}
