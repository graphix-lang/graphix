use crate::{
    FileMark, IoError, Stream, StreamKind, WholeStream, io_failed, ioerr,
    metadata::{Metadata, convert_metadata},
};
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_derive::builtin;
use graphix_package_core::Calls;
use netidx_derive::FromValue;
use std::io::{Error, ErrorKind, SeekFrom};
use tokio::io::{AsyncSeekExt, AsyncWriteExt};

#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum Mode {
    Read,
    Write,
    Append,
    ReadWrite,
    Create,
    CreateNew,
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_open(
    path: ArcStr,
    mode: Mode,
) -> Result<Stream<FileMark>, IoError> {
    let mut opts = tokio::fs::OpenOptions::new();
    match mode {
        Mode::Read => opts.read(true),
        Mode::Write => opts.write(true).create(true).truncate(true),
        Mode::Append => opts.append(true).create(true),
        Mode::ReadWrite => opts.read(true).write(true),
        Mode::Create => opts.read(true).write(true).create(true).truncate(true),
        Mode::CreateNew => opts.read(true).write(true).create_new(true),
    };
    let mut file = opts
        .open(&*path)
        .await
        .map_err(|e| io_failed(format_args!("could not open {path}"), &e))?;
    file.set_max_buf_size(crate::io::MAX_FILL as usize);
    Ok(Stream::new(StreamKind::duplex(file)))
}

/// Where a seek goes: `sys::fs::SeekFrom`.
#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum Seek {
    Start(u64),
    End(i64),
    Current(i64),
}

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_fs_seek(s: WholeStream, pos: Seek) -> Result<u64, IoError> {
    let Some(mut kind) = s.take_stopping_lines().await else {
        return Err(ioerr!(Closed, "stream unavailable"));
    };
    let pos = match pos {
        Seek::Start(n) => SeekFrom::Start(n),
        Seek::End(n) => SeekFrom::End(n),
        Seek::Current(n) => match n.checked_sub(kind.buffered_len() as i64) {
            Some(n) => SeekFrom::Current(n),
            None => return Err(ioerr!(InvalidInput, "seek offset is out of range")),
        },
    };
    let kind = &mut *kind;
    let at = match kind.downcast_mut::<tokio::fs::File>() {
        Some(f) => f.seek(pos).await,
        None => match kind.downcast_mut::<crate::memory::Memory>() {
            Some(m) => m.seek(pos),
            None => {
                return Err(ioerr!(InvalidInput, "this stream has no position to seek"));
            }
        },
    };
    at.map_err(|e| io_failed(format_args!("seek failed"), &e))
}

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_fs_fstat(file: WholeStream) -> Result<Metadata, IoError> {
    let Some(kind) = file.take().await else {
        return Err(ioerr!(Closed, "stream unavailable"));
    };
    let Some(f) = kind.downcast_ref::<tokio::fs::File>() else {
        return Err(ioerr!(InvalidInput, "fstat is only supported on file streams"));
    };
    let m =
        f.metadata().await.map_err(|e| io_failed(format_args!("fstat failed"), &e))?;
    Ok(convert_metadata(m))
}

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_fs_truncate(file: WholeStream, len: u64) -> Result<(), IoError> {
    let Some(kind) = file.take().await else {
        return Err(ioerr!(Closed, "stream unavailable"));
    };
    let Some(f) = kind.downcast_ref::<tokio::fs::File>() else {
        return Err(ioerr!(InvalidInput, "truncate is only supported on file streams"));
    };
    f.set_len(len).await.map_err(|e| io_failed(format_args!("truncate failed"), &e))
}

#[builtin]
pub(crate) async fn sys_fs_read_all(path: ArcStr) -> Result<ArcStr, IoError> {
    tokio::fs::read_to_string(&*path)
        .await
        .map(ArcStr::from)
        .map_err(|e| io_failed(format_args!("could not read {path}"), &e))
}

#[builtin]
pub(crate) async fn sys_fs_read_all_bin(path: ArcStr) -> Result<Bytes, IoError> {
    tokio::fs::read(&*path)
        .await
        .map(Bytes::from)
        .map_err(|e| io_failed(format_args!("could not read {path}"), &e))
}

/// The contents of the file at `path` as bytes that are its mapping: no
/// byte is read until it is used, and none is copied. An empty file maps
/// to no bytes, since a mapping of none is refused.
fn map_file(path: &str) -> std::io::Result<Bytes> {
    let file = std::fs::File::open(path)?;
    let meta = file.metadata()?;
    if !meta.is_file() {
        return Err(Error::new(ErrorKind::InvalidInput, "not a regular file"));
    }
    if meta.len() == 0 {
        return Ok(Bytes::new());
    }
    // SAFETY: nothing writes through the mapping, which is read only. What
    // `Mmap::map` cannot promise is that no other process changes the
    // file: bytes then change under their reader, and a read past a
    // truncation faults. `sys::fs::mmap` says so to its caller.
    let map = unsafe { memmap2::Mmap::map(&file)? };
    Ok(Bytes::from_owner(map))
}

#[builtin]
pub(crate) async fn sys_fs_mmap(path: ArcStr) -> Result<Bytes, IoError> {
    let opened = path.clone();
    tokio::task::spawn_blocking(move || map_file(&opened))
        .await
        .map_err(|e| ioerr!(Other, "could not map {path}: {e}"))?
        .map_err(|e| io_failed(format_args!("could not map {path}"), &e))
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_write_all(path: ArcStr, data: ArcStr) -> Result<(), IoError> {
    tokio::fs::write(&*path, &*data)
        .await
        .map_err(|e| io_failed(format_args!("could not write {path}"), &e))
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_write_all_bin(
    path: ArcStr,
    data: Bytes,
) -> Result<(), IoError> {
    tokio::fs::write(&*path, &*data)
        .await
        .map_err(|e| io_failed(format_args!("could not write {path}"), &e))
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_remove_file(path: ArcStr) -> Result<(), IoError> {
    tokio::fs::remove_file(&*path)
        .await
        .map_err(|e| io_failed(format_args!("could not remove file {path}"), &e))
}

/// What a builtin `(#to, path)` that makes the path `to` out of `path`
/// answers: `done` is its work, which `verb` names in the error. The work
/// is on a blocking thread, which dropping the call does not stop.
async fn path_to_path<T>(
    done: impl Future<Output = std::io::Result<T>>,
    verb: &str,
    to: &str,
    path: &str,
) -> Result<(), IoError> {
    done.await
        .map(|_| ())
        .map_err(|e| io_failed(format_args!("could not {verb} {path} to {to}"), &e))
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_copy(to: ArcStr, path: ArcStr) -> Result<(), IoError> {
    path_to_path(tokio::fs::copy(&*path, &*to), "copy", &to, &path).await
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_rename(to: ArcStr, path: ArcStr) -> Result<(), IoError> {
    path_to_path(tokio::fs::rename(&*path, &*to), "rename", &to, &path).await
}

/// `data` written at the end of the file at `path`, made if it is not
/// there; not cancel-safe, as [`path_to_path`] is not.
async fn append(path: &str, data: &[u8]) -> Result<(), IoError> {
    let appended = async {
        let mut file =
            tokio::fs::OpenOptions::new().append(true).create(true).open(path).await?;
        file.write_all(data).await?;
        file.flush().await
    };
    appended.await.map_err(|e| io_failed(format_args!("could not append to {path}"), &e))
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_append(path: ArcStr, data: ArcStr) -> Result<(), IoError> {
    append(&path, data.as_bytes()).await
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_append_bin(path: ArcStr, data: Bytes) -> Result<(), IoError> {
    append(&path, &data).await
}

#[cfg(test)]
#[path = "fs_test.rs"]
mod test;
