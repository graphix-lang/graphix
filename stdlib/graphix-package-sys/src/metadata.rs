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

macro_rules! convert_filetype_body {
    ($typ:expr, $unix_ext:path, $win_ext:path) => {{
        #[cfg(unix)]
        {
            use $unix_ext;
            if $typ.is_dir() {
                Some(FileKind::Dir)
            } else if $typ.is_file() {
                Some(FileKind::File)
            } else if $typ.is_symlink() {
                Some(FileKind::Symlink)
            } else if $typ.is_block_device() {
                Some(FileKind::BlockDev)
            } else if $typ.is_char_device() {
                Some(FileKind::CharDev)
            } else if $typ.is_fifo() {
                Some(FileKind::Fifo)
            } else if $typ.is_socket() {
                Some(FileKind::Socket)
            } else {
                None
            }
        }
        #[cfg(windows)]
        {
            use $win_ext;
            if $typ.is_dir() {
                Some(FileKind::Dir)
            } else if $typ.is_file() {
                Some(FileKind::File)
            } else if $typ.is_symlink_file() {
                Some(FileKind::Symlink)
            } else if $typ.is_symlink_dir() {
                Some(FileKind::SymlinkDir)
            } else {
                None
            }
        }
    }};
}

pub(crate) fn convert_filetype(typ: FileType) -> Option<FileKind> {
    convert_filetype_body!(
        typ,
        std::os::unix::fs::FileTypeExt,
        std::os::windows::fs::FileTypeExt
    )
}

pub(crate) fn convert_walkdir_filetype(typ: walkdir::FileType) -> Option<FileKind> {
    convert_filetype_body!(
        typ,
        walkdir::os::unix::FileTypeExt,
        walkdir::os::windows::FileTypeExt
    )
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
#[path = "metadata_test.rs"]
pub(crate) mod test;
