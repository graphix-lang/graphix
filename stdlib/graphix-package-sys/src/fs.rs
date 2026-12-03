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
mod test {
    use super::*;
    use crate::Halves;
    use futures::poll;
    use graphix_package_core::EvalCachedAsync;
    use netidx_value::Value;
    use std::{
        io::{Seek as _, Write},
        pin::pin,
        sync::Arc,
    };
    use tokio::{io::AsyncReadExt, runtime::Builder, sync::oneshot};

    // A path operation that changes the filesystem runs on a blocking
    // thread no drop stops, so a sleep lets it finish and its site counts
    // it until it does: the site's next call would otherwise run beside it
    // (graphix-tests' `calls_in_order_across_a_sleep` pins the waiting).
    #[test]
    fn what_changes_the_filesystem_finishes_across_a_sleep() {
        fn finishes<T: EvalCachedAsync>() -> bool {
            !T::CANCEL_SAFE
        }
        assert!(finishes::<__sys_fs_write_all_ev>());
        assert!(finishes::<__sys_fs_write_all_bin_ev>());
        assert!(finishes::<__sys_fs_remove_file_ev>());
        assert!(finishes::<__sys_fs_copy_ev>());
        assert!(finishes::<__sys_fs_rename_ev>());
        assert!(finishes::<__sys_fs_append_ev>());
        assert!(finishes::<__sys_fs_append_bin_ev>());
        assert!(finishes::<crate::dir::__sys_fs_create_dir_ev>());
        assert!(finishes::<crate::dir::__sys_fs_remove_dir_ev>());
    }

    // A part of mapped bytes holds the mapping after the whole is gone.
    #[test]
    fn a_part_of_mapped_bytes_keeps_the_mapping() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mapped");
        std::fs::write(&path, b"hello world").unwrap();
        let all = map_file(path.to_str().unwrap()).unwrap();
        let part = all.slice(6..);
        drop(all);
        assert_eq!(&part[..], b"world");
        std::fs::write(&path, b"").unwrap();
        assert!(map_file(path.to_str().unwrap()).unwrap().is_empty());
        assert!(map_file(dir.path().to_str().unwrap()).is_err());
    }

    fn abort_file_op<T, F: Future<Output = T>>(op: impl FnOnce(Arc<Halves>) -> F) {
        Builder::new_current_thread()
            .enable_all()
            .max_blocking_threads(1)
            .build()
            .unwrap()
            .block_on(async {
                let mut file = tempfile::tempfile().unwrap();
                file.write_all(b"hello").unwrap();
                file.rewind().unwrap();
                let stream = Arc::new(Halves::new(StreamKind::duplex(
                    tokio::fs::File::from_std(file),
                )));
                let (release, blocked) = std::sync::mpsc::channel();
                let (ready, started) = oneshot::channel();
                let worker = tokio::task::spawn_blocking(move || {
                    ready.send(()).unwrap();
                    let _ = blocked.recv();
                });
                started.await.unwrap();
                {
                    let mut eval = pin!(op(stream.clone()));
                    assert!(poll!(eval.as_mut()).is_pending());
                    assert!(
                        stream.r.try_lock().is_err(),
                        "read half exposed during operation"
                    );
                    assert!(
                        stream.w.try_lock().is_err(),
                        "write half exposed during operation"
                    );
                }
                release.send(()).unwrap();
                worker.await.unwrap();
                let mut guard = stream.reader().await;
                let reader = guard.as_mut().expect("aborted operation lost the file");
                let mut data = [0; 5];
                reader.read_exact(&mut data).await.unwrap();
                assert_eq!(&data, b"hello");
            });
    }

    #[test]
    fn aborted_fstat_preserves_file() {
        abort_file_op(|stream| sys_fs_fstat(WholeStream::from_halves(stream)));
    }

    #[test]
    fn aborted_seek_preserves_file() {
        abort_file_op(|stream| {
            sys_fs_seek(WholeStream::from_halves(stream), Seek::Start(0))
        });
    }

    #[test]
    fn aborted_truncate_preserves_file() {
        abort_file_op(|stream| sys_fs_truncate(WholeStream::from_halves(stream), 5));
    }

    #[tokio::test]
    async fn relative_seek_accounts_for_buffered_bytes() {
        use std::io::Write;
        let mut file = tempfile::tempfile().unwrap();
        file.write_all(b"hello").unwrap();
        let stream =
            Arc::new(Halves::new(StreamKind::duplex(tokio::fs::File::from_std(file))));
        stream.reader().await.as_mut().unwrap().pending.extend_from_slice(b"hello");
        assert_eq!(
            sys_fs_seek(WholeStream::from_halves(stream.clone()), Seek::Current(0)).await,
            Ok(0)
        );
        assert!(matches!(
            crate::io::IoReadEv::eval((
                crate::ReadStream::from_halves(stream.clone()),
                5,
                stream.ticket(),
            ))
            .await,
            Value::Bytes(ref bytes) if &bytes[..] == b"hello"
        ));
    }
}
