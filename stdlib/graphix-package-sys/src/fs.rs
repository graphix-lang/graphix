use crate::{io_failed, ioerr};
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_compiler::rep;
use graphix_derive::builtin;
use graphix_package_core::{CachedArgsAsync, CachedVals, EvalCachedAsync};
use netidx_derive::FromValue;
use netidx_value::Value;
use std::{
    io::{Error, ErrorKind, SeekFrom},
    sync::Arc,
};
use tokio::io::{AsyncSeekExt, AsyncWriteExt};

use crate::{Halves, StreamKind, get_stream, metadata::convert_metadata, wrap_file};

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
pub(crate) async fn sys_fs_open(path: ArcStr, mode: Mode) -> Value {
    let mut opts = tokio::fs::OpenOptions::new();
    match mode {
        Mode::Read => opts.read(true),
        Mode::Write => opts.write(true).create(true).truncate(true),
        Mode::Append => opts.append(true).create(true),
        Mode::ReadWrite => opts.read(true).write(true),
        Mode::Create => opts.read(true).write(true).create(true).truncate(true),
        Mode::CreateNew => opts.read(true).write(true).create_new(true),
    };
    match opts.open(&*path).await {
        Ok(mut file) => {
            file.set_max_buf_size(crate::io::MAX_FILL as usize);
            wrap_file(StreamKind::duplex(file))
        }
        Err(e) => io_failed(format_args!("could not open {path}"), &e),
    }
}

#[derive(Debug, Default)]
pub(crate) struct FileSeekEv;

impl EvalCachedAsync for FileSeekEv {
    type Args = (Arc<Halves>, SeekFrom);

    const NAME: &str = crate::sig::sys_fs_seek::NAME;
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_fs_seek::index as a;
        let stream = get_stream(cached, a::s)?;
        let v = cached.value(a::pos)?;
        let seek_from = parse_seek_from(v)?;
        Some((stream, seek_from))
    }

    fn eval((stream, pos): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            stream.stop_lines();
            let Some(mut kind) = stream.take().await else {
                return ioerr!(Closed, "stream unavailable");
            };
            let pos = match pos {
                SeekFrom::Current(n) => match n.checked_sub(kind.buffered_len() as i64) {
                    Some(n) => SeekFrom::Current(n),
                    None => return ioerr!(InvalidInput, "seek offset is out of range"),
                },
                pos => pos,
            };
            let kind = &mut *kind;
            let at = match kind.downcast_mut::<tokio::fs::File>() {
                Some(f) => f.seek(pos).await,
                None => match kind.downcast_mut::<crate::memory::Memory>() {
                    Some(m) => m.seek(pos),
                    None => {
                        return ioerr!(
                            InvalidInput,
                            "this stream has no position to seek"
                        );
                    }
                },
            };
            match at {
                Ok(n) => Value::U64(n),
                Err(e) => io_failed(format_args!("seek failed"), &e),
            }
        }
    }
}

fn parse_seek_from(v: &Value) -> Option<SeekFrom> {
    let (tag, [payload]) = rep::variant(v)? else { return None };
    let payload = payload.clone();
    match tag.as_str() {
        "Start" => Some(SeekFrom::Start(payload.cast_to::<u64>().ok()?)),
        "End" => Some(SeekFrom::End(payload.cast_to::<i64>().ok()?)),
        "Current" => Some(SeekFrom::Current(payload.cast_to::<i64>().ok()?)),
        _ => None,
    }
}

pub(crate) type FileSeek = CachedArgsAsync<FileSeekEv>;

#[derive(Debug, Default)]
pub(crate) struct FileFstatEv;

impl EvalCachedAsync for FileFstatEv {
    type Args = Arc<Halves>;

    const NAME: &str = crate::sig::sys_fs_fstat::NAME;
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        get_stream(cached, crate::sig::sys_fs_fstat::index::file)
    }

    fn eval(stream: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let Some(kind) = stream.take().await else {
                return ioerr!(Closed, "stream unavailable");
            };
            match kind.downcast_ref::<tokio::fs::File>() {
                Some(f) => match f.metadata().await {
                    Ok(m) => convert_metadata(m),
                    Err(e) => io_failed(format_args!("fstat failed"), &e),
                },
                None => ioerr!(InvalidInput, "fstat is only supported on file streams"),
            }
        }
    }
}

pub(crate) type FileFstat = CachedArgsAsync<FileFstatEv>;

#[derive(Debug, Default)]
pub(crate) struct FileTruncateEv;

impl EvalCachedAsync for FileTruncateEv {
    type Args = (Arc<Halves>, u64);

    const NAME: &str = crate::sig::sys_fs_truncate::NAME;
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_fs_truncate::index as a;
        Some((get_stream(cached, a::file)?, cached.get::<u64>(a::len)?))
    }

    fn eval((stream, len): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let Some(kind) = stream.take().await else {
                return ioerr!(Closed, "stream unavailable");
            };
            match kind.downcast_ref::<tokio::fs::File>() {
                Some(f) => match f.set_len(len).await {
                    Ok(()) => Value::Null,
                    Err(e) => io_failed(format_args!("truncate failed"), &e),
                },
                None => {
                    ioerr!(InvalidInput, "truncate is only supported on file streams")
                }
            }
        }
    }
}

pub(crate) type FileTruncate = CachedArgsAsync<FileTruncateEv>;

#[builtin]
pub(crate) async fn sys_fs_read_all(path: ArcStr) -> Value {
    match tokio::fs::read_to_string(&*path).await {
        Ok(s) => Value::from(s),
        Err(e) => io_failed(format_args!("could not read {path}"), &e),
    }
}

#[builtin]
pub(crate) async fn sys_fs_read_all_bin(path: ArcStr) -> Value {
    match tokio::fs::read(&*path).await {
        Ok(s) => Value::from(Bytes::from(s)),
        Err(e) => io_failed(format_args!("could not read {path}"), &e),
    }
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
pub(crate) async fn sys_fs_mmap(path: ArcStr) -> Value {
    let opened = path.clone();
    match tokio::task::spawn_blocking(move || map_file(&opened)).await {
        Ok(Ok(bytes)) => Value::from(bytes),
        Ok(Err(e)) => io_failed(format_args!("could not map {path}"), &e),
        Err(e) => ioerr!(Other, "could not map {path}: {e}"),
    }
}

// CR claude for claude: [bug/high] `WriteAllOp` and `WriteAllBinOp` keep the default
// `CANCEL_SAFE = true`, but `tokio::fs::write` runs on a blocking thread that dropping
// the future does not stop. The trait's own doc lists "work on a blocking thread" as
// not cancel-safe. When the call's arm sleeps mid-write, the site answers nothing and
// stops counting the call, but the write goes on. The site's next call after the wake
// is not held behind it (`waits_on_old` sees no running call), so the stale write can
// finish last and overwrite the newer one. Fix: `const CANCEL_SAFE: bool = false` on
// `WriteAllOp` and `WriteAllBinOp`, and for the rule's sake on the other blocking fs
// mutations (`RemoveFileOp`, `CreateDirOp`, `RemoveDirOp`). The sleep then lets the
// write finish unanswered and the Fifo site's next call waits for it. Pin the
// overtaking case. probe:
// design/review-2026-11-16/repro/x-builtin-effects-write-all-sleep-race.gx (a 48 MB
// write, an arm sleep, a wake and a 5-byte write leave the file 48 MB of zeros)
// (x-builtin-effects-02)
// 2026-11-30 claude: The types this CR names are functions since 2026-11-30:
// WriteAllOp and WriteAllBinOp are sys_fs_write_all and sys_fs_write_all_bin,
// RemoveFileOp is sys_fs_remove_file, and dir.rs's CreateDirOp and RemoveDirOp are
// sys_fs_create_dir and sys_fs_remove_dir, each an async fn under #[builtin] with the
// default CANCEL_SAFE, as before. The fix it asks for is now #[builtin(cancel_safe =
// false)] on each.
// CR claude for claude: [bug/high] WriteAllOp is cancel-safe by default, but tokio::fs
// runs the write on the blocking pool, which an abort does not stop. When the arm
// holding a write_all sleeps mid-write, the write goes on, and the woken site's next
// call runs beside it instead of after it, so the stale write can land last. A 30 MB
// write_all_bin cut off by a one-cycle sleep, followed by a write of "B" to the same
// path, leaves the 30 MB on disk on every run (without the sleep: 1 byte).
// WriteAllBinOp, RemoveFileOp and dir.rs's CreateDirOp and RemoveDirOp are the same
// case. Fix: const CANCEL_SAFE: bool = false on these path operations that change the
// filesystem. design/async_sleep_outputs.md already applies that rule to db and sqlite
// work on a blocking thread; add these ops to its audit table. probe:
// design/review-2026-11-16/repro/sys-io-write-all-lands-after-successor.sh (sys-io-01)
// 2026-11-30 claude: The types this CR names are functions since 2026-11-30:
// WriteAllOp and WriteAllBinOp are sys_fs_write_all and sys_fs_write_all_bin,
// RemoveFileOp is sys_fs_remove_file, and dir.rs's CreateDirOp and RemoveDirOp are
// sys_fs_create_dir and sys_fs_remove_dir, each an async fn under #[builtin] with the
// default CANCEL_SAFE, as before. The fix it asks for is now #[builtin(cancel_safe =
// false)] on each.
#[builtin]
pub(crate) async fn sys_fs_write_all(path: ArcStr, data: ArcStr) -> Value {
    match tokio::fs::write(&*path, &*data).await {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not write {path}"), &e),
    }
}

#[builtin]
pub(crate) async fn sys_fs_write_all_bin(path: ArcStr, data: Bytes) -> Value {
    match tokio::fs::write(&*path, &*data).await {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not write {path}"), &e),
    }
}

#[builtin]
pub(crate) async fn sys_fs_remove_file(path: ArcStr) -> Value {
    match tokio::fs::remove_file(&*path).await {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not remove file {path}"), &e),
    }
}

/// What a builtin `(#to, path)` that makes the path `to` out of `path`
/// answers: `done` is its work, which `verb` names in the error. The work
/// is on a blocking thread, which dropping the call does not stop.
async fn path_to_path<T>(
    done: impl Future<Output = std::io::Result<T>>,
    verb: &str,
    to: &str,
    path: &str,
) -> Value {
    match done.await {
        Ok(_) => Value::Null,
        Err(e) => io_failed(format_args!("could not {verb} {path} to {to}"), &e),
    }
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_copy(to: ArcStr, path: ArcStr) -> Value {
    path_to_path(tokio::fs::copy(&*path, &*to), "copy", &to, &path).await
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_rename(to: ArcStr, path: ArcStr) -> Value {
    path_to_path(tokio::fs::rename(&*path, &*to), "rename", &to, &path).await
}

/// `data` written at the end of the file at `path`, made if it is not
/// there; not cancel-safe, as [`path_to_path`] is not.
async fn append(path: &str, data: &[u8]) -> Value {
    let appended = async {
        let mut file =
            tokio::fs::OpenOptions::new().append(true).create(true).open(path).await?;
        file.write_all(data).await?;
        file.flush().await
    };
    match appended.await {
        Ok(()) => Value::Null,
        Err(e) => io_failed(format_args!("could not append to {path}"), &e),
    }
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_append(path: ArcStr, data: ArcStr) -> Value {
    append(&path, data.as_bytes()).await
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_fs_append_bin(path: ArcStr, data: Bytes) -> Value {
    append(&path, &data).await
}

graphix_package_core::unit_image_state!(FileSeekEv, FileFstatEv, FileTruncateEv);

#[cfg(test)]
mod test {
    use super::*;
    use futures::poll;
    use std::{
        io::{Seek, Write},
        pin::pin,
    };
    use tokio::{io::AsyncReadExt, runtime::Builder, sync::oneshot};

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

    fn abort_file_op<F: Future<Output = Value>>(op: impl FnOnce(Arc<Halves>) -> F) {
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
        abort_file_op(FileFstatEv::eval);
    }

    #[test]
    fn aborted_seek_preserves_file() {
        abort_file_op(|stream| FileSeekEv::eval((stream, SeekFrom::Start(0))));
    }

    #[test]
    fn aborted_truncate_preserves_file() {
        abort_file_op(|stream| FileTruncateEv::eval((stream, 5)));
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
            FileSeekEv::eval((stream.clone(), SeekFrom::Current(0))).await,
            Value::U64(0)
        );
        assert!(
            matches!(crate::io::IoReadEv::eval((stream.clone(), 5, stream.ticket())).await,
            Value::Bytes(ref bytes) if &bytes[..] == b"hello")
        );
    }
}
