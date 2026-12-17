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
    drop(part);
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
    abort_file_op(|stream| sys_fs_seek(WholeStream::from_halves(stream), Seek::Start(0)));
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
