use super::*;
use crate::metadata::test::assert_path_error;

#[tokio::test]
async fn readdir_errors_include_path_and_display_text() {
    let dir = tempfile::tempdir().unwrap();
    let path = convert_path(&dir.path().join("missing"));
    let error =
        sys_fs_readdir(1, 0, false, false, false, true, path.clone()).await.unwrap_err();
    assert_path_error(&error, &path);
}
