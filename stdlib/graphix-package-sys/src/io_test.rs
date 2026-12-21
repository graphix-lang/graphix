use super::*;
use std::{
    pin::Pin,
    task::{Context, Poll},
};
use tokio::io::ReadBuf;

struct SpareReader {
    capacity: usize,
}

impl AsyncRead for SpareReader {
    fn poll_read(
        self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<std::io::Result<()>> {
        assert!(buf.initialized().is_empty(), "read buffer was zero-filled");
        assert_eq!(buf.capacity(), self.capacity);
        let n = buf.remaining().min(3);
        buf.put_slice(&b"abc"[..n]);
        Poll::Ready(Ok(()))
    }
}

#[tokio::test]
async fn reads_use_bounded_spare_capacity() {
    for n in [0, 1, 3, 65536, MAX_READ + 1] {
        let mut reader = SpareReader { capacity: n.min(MAX_READ) as usize };
        let bytes = read_chunk(&mut reader, n).await.unwrap();
        assert_eq!(bytes.as_ref(), &b"abc"[..n.min(3) as usize]);
    }
}
#[tokio::test]
async fn line_batches_wait_until_consumed() {
    use futures::StreamExt;
    use std::time::Duration;
    use tokio::time::timeout;

    let queue = Arc::new(LineQueue::new());
    queue.drained.notify_one();
    let sender_queue = queue.clone();
    let id = BindId::new();
    let (mut tx, mut rx) = mpsc::channel(3);
    let sender = tokio::spawn(async move {
        for chunk in 0..2 {
            let mut out = LBATCH.take();
            out.extend([(id, Value::I64(chunk * 2)), (id, Value::I64(chunk * 2 + 1))]);
            assert!(send_lines(&mut tx, id, out, &sender_queue, false).await);
        }
    });
    for chunk in 0..2 {
        let wake = timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
        assert_eq!(&**wake, &[(id, Value::Null)]);
        assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
        assert_eq!(queue.pop(), Some((Value::I64(chunk * 2), true)));
        assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
        assert_eq!(queue.pop(), Some((Value::I64(chunk * 2 + 1), false)));
    }
    timeout(Duration::from_secs(1), sender).await.unwrap().unwrap();
    assert!(queue.pop().is_none());
}
#[tokio::test]
async fn a_restarted_reader_drains_its_retained_lines_first() {
    use arcstr::literal;
    use futures::StreamExt;
    use std::time::Duration;
    use tokio::time::timeout;

    let file = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(file.path(), b"new\n").unwrap();
    let file = tokio::fs::File::open(file.path()).await.unwrap();
    let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
    let queue = Arc::new(LineQueue::new());
    queue.pending.lock().push((BindId::new(), Value::String(literal!("old"))));
    let (tx, mut rx) = mpsc::channel(3);
    let reader = tokio::spawn(line_reader(
        stream.clone(),
        stream.read_turn(),
        BindId::new(),
        false,
        queue.clone(),
        tx,
        stream.lines_stopped(),
    ));
    assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
    assert_eq!(queue.pop(), Some((Value::String(literal!("old")), false)));
    timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
    assert_eq!(queue.pop(), Some((Value::String(literal!("new")), false)));
    timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
}

#[tokio::test]
async fn a_stopped_reader_is_inactive_before_its_task_finishes() {
    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
    let task = tokio::spawn(std::future::pending::<()>());
    let reading = Reading {
        stopped: stream.lines_stopped(),
        stream: stream.clone(),
        task: task.abort_handle(),
        queue: Arc::new(LineQueue::new()),
    };
    assert!(reading.active_for(&stream));
    stream.stop_lines();
    assert!(!task.is_finished());
    assert!(!reading.active_for(&stream));
}

#[cfg(unix)]
async fn close_pending_read<F: Future>(read: impl FnOnce(Arc<Halves>) -> F) {
    use futures::poll;
    use std::{pin::pin, process::Stdio};
    use tokio::process::Command;

    let mut child = Command::new("/bin/sleep")
        .arg("30")
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let stream = Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
    let mut read = pin!(read(stream.clone()));
    assert!(poll!(read.as_mut()).is_pending());
    let mut close = pin!(stream.close());
    let closed = poll!(close.as_mut());
    assert!(poll!(read.as_mut()).is_ready(), "close left the read pending");
    match closed {
        Poll::Ready(result) => result.unwrap(),
        Poll::Pending => close.await.unwrap(),
    }
    assert!(stream.r.try_lock().unwrap().is_none());
    assert!(stream.w.try_lock().unwrap().is_none());
    child.kill().await.unwrap();
}

/// A read dropped while it holds the read half (its site deleted)
/// does not hold up the reads after it.
#[cfg(unix)]
#[tokio::test]
async fn a_dropped_read_lets_the_next_read() {
    use futures::poll;
    use std::time::Duration;
    use std::{pin::pin, process::Stdio};
    use tokio::{process::Command, time::timeout};

    let mut child = Command::new("/bin/sh")
        .args(["-c", "sleep 0.2; printf ab; sleep 30"])
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let stream = Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
    {
        let mut read = pin!(IoReadEv::eval((
            ReadStream::from_halves(stream.clone()),
            10,
            stream.ticket(),
        )));
        assert!(poll!(read.as_mut()).is_pending());
    }
    let value = timeout(
        Duration::from_secs(5),
        IoReadEv::eval((ReadStream::from_halves(stream.clone()), 10, stream.ticket())),
    )
    .await
    .expect("the dropped read held up the next one");
    assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"ab"));
    child.kill().await.unwrap();
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_read() {
    close_pending_read(|stream| {
        let ticket = stream.ticket();
        IoReadEv::eval((ReadStream::from_halves(stream), 10, ticket))
    })
    .await;
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_read_exact() {
    close_pending_read(|stream| {
        let ticket = stream.ticket();
        IoReadExactEv::eval((ReadStream::from_halves(stream), 10, ticket))
    })
    .await;
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_read_all() {
    close_pending_read(|stream| {
        let ticket = stream.ticket();
        IoReadAllEv::eval((ReadStream::from_halves(stream), ticket))
    })
    .await;
}

/// A write blocked on a child that never reads its stdin fails at the
/// close, which answers.
#[cfg(unix)]
async fn close_pending_write<
    T: std::fmt::Debug,
    F: Future<Output = std::result::Result<T, IoError>>,
>(
    write: impl FnOnce(Arc<Halves>) -> F,
) {
    use futures::poll;
    use std::{pin::pin, process::Stdio, time::Duration};
    use tokio::{io::AsyncWriteExt, process::Command, time::timeout};

    let mut child = Command::new("/bin/sleep")
        .arg("30")
        .stdin(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let stream = Arc::new(Halves::new(StreamKind::writer(child.stdin.take().unwrap())));
    let fill = [b'x'; 1 << 20];
    {
        let mut w = stream.writer().await;
        let w = w.as_mut().unwrap();
        while let Ok(written) = timeout(Duration::from_millis(100), w.write(&fill)).await
        {
            written.unwrap();
        }
    }
    let mut write = pin!(write(stream.clone()));
    assert!(poll!(write.as_mut()).is_pending());
    let close = stream.close();
    let (written, closed) =
        timeout(Duration::from_secs(5), futures::future::join(write, close))
            .await
            .expect("close waited on the blocked write");
    assert!(written.is_err(), "{written:?}");
    closed.unwrap();
    assert!(stream.w.try_lock().unwrap().is_none());
    child.kill().await.unwrap();
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_write() {
    let data = Bytes::from_static(b"more");
    close_pending_write(|stream| {
        sys_io_write(WriteStream::from_halves(stream), data.into())
    })
    .await;
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_write_exact() {
    let data = Bytes::from_static(b"more");
    close_pending_write(|stream| {
        sys_io_write_exact(WriteStream::from_halves(stream), data.into())
    })
    .await;
}

#[cfg(unix)]
#[tokio::test]
async fn close_cancels_lines() {
    let (tx, _rx) = mpsc::channel(3);
    let queue = Arc::new(LineQueue::new());
    close_pending_read(|stream| {
        line_reader(
            stream.clone(),
            stream.read_turn(),
            BindId::new(),
            true,
            queue,
            tx,
            stream.lines_stopped(),
        )
    })
    .await;
}

#[cfg(unix)]
#[tokio::test]
async fn stopped_lines_preserve_partial_bytes() {
    use futures::StreamExt;
    use std::{process::Stdio, time::Duration};
    use tokio::{process::Command, time::timeout};

    let mut child = Command::new("/bin/sh")
        .args(["-c", "printf 'ready\\npartial'; exec sleep 30"])
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let stream = Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
    let (tx, mut rx) = mpsc::channel(3);
    let queue = Arc::new(LineQueue::new());
    let reader = line_reader(
        stream.clone(),
        stream.read_turn(),
        BindId::new(),
        true,
        queue.clone(),
        tx,
        stream.lines_stopped(),
    );
    let reader = tokio::spawn(reader);
    timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
    let (batch, more) = queue.pop().unwrap();
    assert!(!more);
    assert!(matches!(&batch, Value::Array(lines)
        if matches!(&lines[..], [Value::String(s)] if s == "ready")));
    stream.stop_lines();
    let whole = timeout(Duration::from_secs(1), stream.take())
        .await
        .expect("take stayed behind the line reader")
        .unwrap();
    drop(whole);
    let value = timeout(
        Duration::from_secs(1),
        IoReadEv::eval((ReadStream::from_halves(stream.clone()), 2, stream.ticket())),
    )
    .await
    .expect("the line reader lost its partial bytes");
    assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"pa"));
    drop(stream.take().await.unwrap());
    let value = timeout(
        Duration::from_secs(1),
        IoReadEv::eval((ReadStream::from_halves(stream.clone()), 5, stream.ticket())),
    )
    .await
    .unwrap();
    assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"rtial"));
    timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
    child.kill().await.unwrap();
}

#[tokio::test]
async fn line_reader_scans_unread_newlines() {
    use futures::StreamExt;
    use std::time::Duration;
    use tokio::time::timeout;

    let stream =
        Arc::new(Halves::new(StreamKind::reader(std::io::Cursor::new(b"c\n".to_vec()))));
    {
        let mut guard = stream.reader().await;
        guard.as_mut().unwrap().unread(b"a\nb\n");
    }
    let (tx, mut rx) = mpsc::channel(3);
    let queue = Arc::new(LineQueue::new());
    let reader = tokio::spawn(line_reader(
        stream.clone(),
        stream.read_turn(),
        BindId::new(),
        false,
        queue.clone(),
        tx,
        stream.lines_stopped(),
    ));
    let mut got = Vec::new();
    while timeout(Duration::from_secs(1), rx.next()).await.unwrap().is_some() {
        while let Some((v, _)) = queue.pop() {
            got.push(v);
        }
    }
    timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
    assert_eq!(
        got,
        vec![
            Value::String("a".into()),
            Value::String("b".into()),
            Value::String("c".into()),
            eof(),
        ]
    );
}

#[tokio::test]
async fn dropped_close_still_finishes_closing_stream() {
    use std::time::Duration;
    use tokio::time::timeout;

    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let halves = Arc::new(Halves::new(StreamKind::duplex(file)));
    let reader_guard = halves.reader().await;
    let close_fut = Box::pin(sys_io_close(WholeStream::from_halves(halves.clone())));
    let mut close_fut = close_fut;
    // Poll once so sys_io_close spawns its detached close task and parks on the lock.
    let waker = futures::task::noop_waker();
    let mut cx = std::task::Context::from_waker(&waker);
    assert!(std::future::Future::poll(close_fut.as_mut(), &mut cx).is_pending());
    drop(close_fut);
    drop(reader_guard);
    timeout(Duration::from_secs(1), async {
        loop {
            if halves.reader().await.is_none() {
                break;
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .expect("detached close task did not finish after caller dropped");
}

#[test]
fn stream_evals_queue_per_stream_not_per_site() {
    fn is_concurrent<T: EvalCachedAsync>() -> bool {
        T::CALLS == Calls::Concurrent
    }
    assert!(is_concurrent::<IoReadEv>());
    assert!(is_concurrent::<IoReadExactEv>());
    assert!(is_concurrent::<IoReadAllEv>());
    assert!(is_concurrent::<__sys_io_write_ev>());
    assert!(is_concurrent::<__sys_io_write_exact_ev>());
    assert!(is_concurrent::<__sys_io_flush_ev>());
    assert!(is_concurrent::<__sys_io_close_ev>());
    assert!(is_concurrent::<__sys_io_fill_ev>());
    assert!(is_concurrent::<__sys_io_consume_ev>());
    assert!(is_concurrent::<__sys_io_take_ev>());
    assert!(is_concurrent::<crate::tcp::__sys_tcp_shutdown_ev>());
    assert!(is_concurrent::<crate::fs::__sys_fs_seek_ev>());
    assert!(is_concurrent::<crate::fs::__sys_fs_fstat_ev>());
    assert!(is_concurrent::<crate::fs::__sys_fs_truncate_ev>());
    assert!(is_concurrent::<crate::tls::TlsConnectEv>());
    assert!(is_concurrent::<crate::tls::TlsAcceptEv>());
}

#[tokio::test]
async fn cancelled_middle_turn_does_not_stall_later_ops() {
    use std::time::Duration;
    use tokio::time::timeout;

    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
    let t0 = stream.write_turn();
    let t1 = stream.write_turn();
    let t2 = stream.write_turn();
    let waiter = tokio::spawn(async move {
        t2.wait().await;
    });
    drop(t1);
    drop(t0);
    timeout(Duration::from_secs(1), waiter)
        .await
        .expect("dropping middle turn stalled later turn")
        .unwrap();
}

graphix_package_core::run!(
    default_read_exact_keeps_last_answer_standing,
    r#"{
            use sys::io::Read;
            type Src = Abstract<bytes>;
            impl Read for Src {
                let read = |s, n| -> Result<[bytes, `Eof], sys::io::IOError> {
                    let mut pos: u64 = u64:0;
                    let data = s.0;
                    let avail = buffer::len(data) - pos;
                    let k = min(n, avail, u64:3);
                    let chunk = (s, n) ~ data[pos..(pos + k)]$;
                    pos <- chunk ~ pos + k;
                    chunk
                }
            };
            let src = Src(buffer::from_string("abcdefghij"));
            let mut x = 0;
            x <- select x < 12 { true => x + 1, false => never() };
            let mut n = u64:4;
            n <- select x { 6 => u64:4, _ => never() };
            let a = Read::read_exact(src, n);
            let s = select a$ {
                bytes as b => buffer::to_string(b)$,
                `Eof => "eof"
            };
            let mut seen: Array<(i64, string)> = [];
            seen <- x ~ array::push(seen, (x, s));
            select x { 12 => array::len(seen), _ => never() }
        }"#,
    graphix_package_core::testing::prints("i64:11")
);

graphix_package_core::run!(
    lines_wake_does_not_fire_on_wake_cycle,
    r#"{
            let cur = sys::io::cursor(buffer::from_string("one\ntwo\nthree\n"));
            let mut mode: [`On, `Off] = `On;
            let out = select mode {
                `On => sys::io::Lines::lines(cur)$,
                `Off => never()
            };
            mode <- select out { "one" => `Off, _ => never() };
            mode <- select mode { `Off => `On, _ => never() };
            let mut wake_tag = 0;
            wake_tag <- select mode { m@ `On => m ~ (wake_tag + 1), _ => never() };
            let mut two_tag = -1;
            two_tag <- select out { s@ "two" => s ~ wake_tag, _ => never() };
            let mut log = "";
            log <- select out {
                string as s => s ~ "[log][s],",
                `Eof => never()
            };
            select out { e@ `Eof => e ~ (two_tag, log), _ => never() }
        }"#,
    graphix_package_core::testing::prints(r#"[i64:2, "one,two,three,"]"#)
);
