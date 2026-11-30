use crate::{io_failed, ioerr};
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_compiler::rep;
use graphix_package_core::{CachedArgsAsync, CachedVals, EvalCachedAsync};
use netidx_value::Value;
use std::{
    io::{Error, ErrorKind, SeekFrom},
    sync::Arc,
};
use tokio::io::{AsyncSeekExt, AsyncWriteExt};

use crate::{Halves, StreamKind, get_stream, metadata::convert_metadata, wrap_file};

#[derive(Debug, Default)]
pub(crate) struct FileOpenEv;

impl EvalCachedAsync for FileOpenEv {
    type Args = (ArcStr, ArcStr);

    const NAME: &str = "sys_fs_open";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let (mode, []) = rep::variant(cached.value(1)?)? else { return None };
        Some((mode.clone(), cached.get::<ArcStr>(0)?))
    }

    fn eval((mode, path): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let mut opts = tokio::fs::OpenOptions::new();
            match &*mode {
                "Read" => {
                    opts.read(true);
                }
                "Write" => {
                    opts.write(true).create(true).truncate(true);
                }
                "Append" => {
                    opts.append(true).create(true);
                }
                "ReadWrite" => {
                    opts.read(true).write(true);
                }
                "Create" => {
                    opts.read(true).write(true).create(true).truncate(true);
                }
                "CreateNew" => {
                    opts.read(true).write(true).create_new(true);
                }
                other => return ioerr!(InvalidInput, "unknown mode: {other}"),
            };
            match opts.open(&*path).await {
                Ok(mut file) => {
                    file.set_max_buf_size(crate::io::MAX_FILL as usize);
                    wrap_file(StreamKind::duplex(file))
                }
                Err(e) => io_failed(format_args!("could not open {path}"), &e),
            }
        }
    }
}

pub(crate) type FileOpen = CachedArgsAsync<FileOpenEv>;

#[derive(Debug, Default)]
pub(crate) struct FileSeekEv;

impl EvalCachedAsync for FileSeekEv {
    type Args = (Arc<Halves>, SeekFrom);

    const NAME: &str = "sys_fs_seek";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let stream = get_stream(cached, 0)?;
        let v = cached.value(1)?;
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

    const NAME: &str = "sys_fs_fstat";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        get_stream(cached, 0)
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

    const NAME: &str = "sys_fs_truncate";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        Some((get_stream(cached, 0)?, cached.get::<u64>(1)?))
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

#[derive(Debug, Default)]
pub(crate) struct ReadAllOp;

impl EvalCachedAsync for ReadAllOp {
    type Args = ArcStr;

    const NAME: &str = "sys_fs_read_all";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(path: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::fs::read_to_string(&*path).await {
                Ok(s) => Value::from(s),
                Err(e) => io_failed(format_args!("could not read {path}"), &e),
            }
        }
    }
}

pub(crate) type ReadAll = CachedArgsAsync<ReadAllOp>;

#[derive(Debug, Default)]
pub(crate) struct ReadAllBinOp;

impl EvalCachedAsync for ReadAllBinOp {
    type Args = ArcStr;

    const NAME: &str = "sys_fs_read_all_bin";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(path: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::fs::read(&*path).await {
                Ok(s) => Value::from(Bytes::from(s)),
                Err(e) => io_failed(format_args!("could not read {path}"), &e),
            }
        }
    }
}

pub(crate) type ReadAllBin = CachedArgsAsync<ReadAllBinOp>;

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

#[derive(Debug, Default)]
pub(crate) struct MmapOp;

impl EvalCachedAsync for MmapOp {
    type Args = ArcStr;

    const NAME: &str = "sys_fs_mmap";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(path: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let opened = path.clone();
            match tokio::task::spawn_blocking(move || map_file(&opened)).await {
                Ok(Ok(bytes)) => Value::from(bytes),
                Ok(Err(e)) => io_failed(format_args!("could not map {path}"), &e),
                Err(e) => ioerr!(Other, "could not map {path}: {e}"),
            }
        }
    }
}

pub(crate) type Mmap = CachedArgsAsync<MmapOp>;

#[derive(Debug, Default)]
pub(crate) struct WriteAllOp;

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
impl EvalCachedAsync for WriteAllOp {
    type Args = (ArcStr, ArcStr);

    const NAME: &str = "sys_fs_write_all";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        Some((cached.get::<ArcStr>(0)?, cached.get::<ArcStr>(1)?))
    }

    fn eval((path, value): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::fs::write(&*path, &*value).await {
                Ok(()) => Value::Null,
                Err(e) => io_failed(format_args!("could not write {path}"), &e),
            }
        }
    }
}

pub(crate) type WriteAll = CachedArgsAsync<WriteAllOp>;

#[derive(Debug, Default)]
pub(crate) struct WriteAllBinOp;

impl EvalCachedAsync for WriteAllBinOp {
    type Args = (ArcStr, Bytes);

    const NAME: &str = "sys_fs_write_all_bin";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        Some((cached.get::<ArcStr>(0)?, cached.get::<Bytes>(1)?))
    }

    fn eval((path, value): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::fs::write(&*path, &*value).await {
                Ok(()) => Value::Null,
                Err(e) => io_failed(format_args!("could not write {path}"), &e),
            }
        }
    }
}

pub(crate) type WriteAllBin = CachedArgsAsync<WriteAllBinOp>;

#[derive(Debug, Default)]
pub(crate) struct RemoveFileOp;

impl EvalCachedAsync for RemoveFileOp {
    type Args = ArcStr;

    const NAME: &str = "sys_fs_remove_file";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(path: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::fs::remove_file(&*path).await {
                Ok(()) => Value::Null,
                Err(e) => io_failed(format_args!("could not remove file {path}"), &e),
            }
        }
    }
}

pub(crate) type RemoveFile = CachedArgsAsync<RemoveFileOp>;

/// A builtin `(#to, path)` that makes the path `to` out of `path`: `$run`
/// does it and `$verb` names it in the error. The work is on a blocking
/// thread, which dropping the call does not stop.
macro_rules! path_to_path {
    ($op:ident, $ty:ident, $name:literal, $run:path, $verb:literal) => {
        #[derive(Debug, Default)]
        pub(crate) struct $op;

        impl EvalCachedAsync for $op {
            type Args = (ArcStr, ArcStr);

            const NAME: &str = $name;
            const CANCEL_SAFE: bool = false;

            fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
                Some((cached.get::<ArcStr>(0)?, cached.get::<ArcStr>(1)?))
            }

            fn eval((to, path): Self::Args) -> impl Future<Output = Value> + Send {
                async move {
                    match $run(&*path, &*to).await {
                        Ok(_) => Value::Null,
                        Err(e) => io_failed(
                            format_args!(
                                concat!("could not ", $verb, " {} to {}"),
                                path, to
                            ),
                            &e,
                        ),
                    }
                }
            }
        }

        pub(crate) type $ty = CachedArgsAsync<$op>;
    };
}

path_to_path!(CopyOp, CopyFile, "sys_fs_copy", tokio::fs::copy, "copy");
path_to_path!(RenameOp, Rename, "sys_fs_rename", tokio::fs::rename, "rename");

/// `data` written at the end of the file at `path`, made if it is not
/// there.
async fn append(path: &str, data: &[u8]) -> std::io::Result<()> {
    let mut file =
        tokio::fs::OpenOptions::new().append(true).create(true).open(path).await?;
    file.write_all(data).await?;
    file.flush().await
}

/// A builtin `(#path, data)` that appends `data`, a `$data` whose bytes
/// are `$bytes` of it. Not cancel-safe, as [`path_to_path`] is not.
macro_rules! append_op {
    ($op:ident, $ty:ident, $name:literal, $data:ty, |$v:ident| $bytes:expr) => {
        #[derive(Debug, Default)]
        pub(crate) struct $op;

        impl EvalCachedAsync for $op {
            type Args = (ArcStr, $data);

            const NAME: &str = $name;
            const CANCEL_SAFE: bool = false;

            fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
                Some((cached.get::<ArcStr>(0)?, cached.get::<$data>(1)?))
            }

            fn eval((path, $v): Self::Args) -> impl Future<Output = Value> + Send {
                async move {
                    match append(&path, $bytes).await {
                        Ok(()) => Value::Null,
                        Err(e) => {
                            io_failed(format_args!("could not append to {path}"), &e)
                        }
                    }
                }
            }
        }

        pub(crate) type $ty = CachedArgsAsync<$op>;
    };
}

append_op!(AppendOp, Append, "sys_fs_append", ArcStr, |data| data.as_bytes());
append_op!(AppendBinOp, AppendBin, "sys_fs_append_bin", Bytes, |data| &data);

graphix_package_core::unit_image_state!(
    FileOpenEv,
    FileSeekEv,
    FileFstatEv,
    FileTruncateEv,
    ReadAllOp,
    ReadAllBinOp,
    MmapOp,
    WriteAllOp,
    WriteAllBinOp,
    RemoveFileOp,
    CopyOp,
    RenameOp,
    AppendOp,
    AppendBinOp
);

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
