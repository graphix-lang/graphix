use super::{convert_path, metadata::convert_filetype};
use crate::{IoKind, io_error, io_failed, ioerr};
use anyhow::Result;
use arcstr::ArcStr;
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use netidx_value::{ValArray, Value};
use poolshark::global::{GPooled, Pool};
use std::sync::LazyLock;
use walkdir::{DirEntry, WalkDir};

static ENTS: LazyLock<Pool<Vec<DirEntry>>> = LazyLock::new(|| Pool::new(4, 8192));

struct Walk {
    path: ArcStr,
    max_depth: usize,
    min_depth: usize,
    contents_first: bool,
    follow_symlinks: bool,
    follow_root_symlink: bool,
    same_filesystem: bool,
}

fn blocking_walkdir(walk: Walk) -> Result<GPooled<Vec<DirEntry>>> {
    let rd = WalkDir::new(&*walk.path)
        .max_depth(walk.max_depth)
        .min_depth(walk.min_depth)
        .contents_first(walk.contents_first)
        .follow_links(walk.follow_symlinks)
        .follow_root_links(walk.follow_root_symlink)
        .same_file_system(walk.same_filesystem);
    let mut ents = ENTS.take();
    // only the root unreadable fails the read; below it, what cannot
    // be read is left out
    for r in rd {
        match r {
            Ok(e) => ents.push(e),
            Err(e) if e.depth() == 0 => return Err(e.into()),
            Err(_) => (),
        }
    }
    Ok(ents)
}

#[builtin]
pub(crate) async fn sys_fs_readdir(
    max_depth: i64,
    min_depth: i64,
    contents_first: bool,
    follow_symlinks: bool,
    follow_root_symlink: bool,
    same_filesystem: bool,
    path: ArcStr,
) -> Value {
    let (Ok(max_depth), Ok(min_depth)) =
        (usize::try_from(max_depth), usize::try_from(min_depth))
    else {
        return ioerr!(InvalidInput, "max_depth and min_depth must be non negative");
    };
    if max_depth < min_depth {
        return ioerr!(InvalidInput, "max_depth must be at least min_depth");
    }
    let walk = Walk {
        path: path.clone(),
        max_depth,
        min_depth,
        contents_first,
        follow_symlinks,
        follow_root_symlink,
        same_filesystem,
    };
    match tokio::task::spawn_blocking(|| blocking_walkdir(walk)).await {
        Err(e) => ioerr!(Other, "could not read directory {path}: {e}"),
        Ok(Err(e)) => io_error(
            IoKind::of_chain(&e),
            format_args!("could not read directory {path}: {e:#}"),
        ),
        Ok(Ok(mut ents)) => {
            #[derive(IntoValue)]
            #[value(shape = "graphix_compiler::rep::GraphixShape")]
            struct Fields {
                depth: i64,
                file_name: ArcStr,
                kind: Value,
                path: ArcStr,
            }
            let ents = ents.drain(..).map(|ent| {
                Value::from(Fields {
                    depth: ent.depth() as i64,
                    file_name: ArcStr::from(&*ent.file_name().to_string_lossy()),
                    kind: convert_filetype(ent.file_type()),
                    path: convert_path(ent.path()),
                })
            });
            Value::Array(ValArray::from_iter_exact(ents))
        }
    }
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_create_dir(all: bool, path: ArcStr) -> Value {
    let result = if all {
        tokio::fs::create_dir_all(&*path).await
    } else {
        tokio::fs::create_dir(&*path).await
    };
    match result {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not create directory {path}"), &e),
    }
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_remove_dir(all: bool, path: ArcStr) -> Value {
    let result = if all {
        tokio::fs::remove_dir_all(&*path).await
    } else {
        tokio::fs::remove_dir(&*path).await
    };
    match result {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not remove directory {path}"), &e),
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::metadata::test::assert_path_error;

    #[tokio::test]
    async fn readdir_errors_include_path_and_display_text() {
        let dir = tempfile::tempdir().unwrap();
        let path = convert_path(&dir.path().join("missing"));
        let error = sys_fs_readdir(1, 0, false, false, false, true, path.clone()).await;
        assert_path_error(&error, &path);
    }
}
