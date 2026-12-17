use super::*;
use futures::poll;
use std::pin::pin;

#[tokio::test]
async fn close_waits_for_whole_stream_operation() {
    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
    let whole = stream.take().await.unwrap();
    let mut close = pin!(stream.close());
    assert!(poll!(close.as_mut()).is_pending());
    drop(whole);
    close.await.unwrap();
    assert!(stream.reader().await.is_none());
    assert!(stream.writer().await.is_none());
    assert!(stream.take().await.is_none());
}

#[tokio::test]
async fn rejecting_non_tcp_restores_stream() {
    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let stream = Halves::new(StreamKind::duplex(file));
    assert!(stream.take().await.unwrap().into_tcp().is_none());
    assert!(stream.reader().await.is_some());
    assert!(stream.writer().await.is_some());
}
#[tokio::test]
async fn closed_stream_refuses_late_reads() {
    let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
    let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
    stream.close().await.unwrap();
    let error = stream.until_closed(std::future::ready(Ok(()))).await.unwrap_err();
    assert_eq!(error.kind(), ErrorKind::BrokenPipe);
}

// A stream value of any type answers its handle through the trait its
// type registered; an object taken whole is the type it was made of,
// and a stream that only reads refuses a write.
#[tokio::test]
async fn a_stream_value_answers_its_handle() {
    use tokio::io::AsyncReadExt;

    let cursor = wrap_cursor(StreamKind::duplex(memory::Memory::fixed(
        Bytes::from_static(b"abc"),
    )));
    let (inner, _peer) = tokio::io::duplex(16);
    let child = wrap_child_stdout(StreamKind::reader(inner));
    assert!(stream_of(&cursor).is_some() && stream_of(&child).is_some());
    assert!(stream_of(&Value::I64(1)).is_none());
    let mut kind = StreamKind::duplex(memory::Memory::fixed(Bytes::from_static(b"abc")));
    assert!(kind.downcast_mut::<tokio::fs::File>().is_none());
    assert!(kind.downcast_ref::<memory::Memory>().is_some());
    let mut memory = kind.downcast::<memory::Memory>().unwrap();
    let mut all = Vec::new();
    memory.read_to_end(&mut all).await.unwrap();
    assert_eq!(all, b"abc");
    let mut reader = StreamKind::reader(memory);
    let refused = reader.write_all(b"x").await.unwrap_err();
    assert_eq!(refused.kind(), ErrorKind::Unsupported);
    assert!(reader.downcast::<tokio::net::TcpStream>().is_err());
}

#[tokio::test]
async fn buffered_stream_reads_prefix_and_forwards_writes() {
    use tokio::io::AsyncReadExt;

    let (inner, mut peer) = tokio::io::duplex(16);
    let mut pending: GPooled<Vec<u8>> = GPooled::take();
    pending.extend_from_slice(b"head");
    let mut stream = BufferedRead::new(inner, pending);
    peer.write_all(b"tail").await.unwrap();
    let mut read = [0; 8];
    stream.read_exact(&mut read).await.unwrap();
    assert_eq!(&read, b"headtail");
    stream.write_all(b"reply").await.unwrap();
    let mut written = [0; 5];
    peer.read_exact(&mut written).await.unwrap();
    assert_eq!(&written, b"reply");
}

// What is read ahead is read in one order however it is held: what a
// fill showed, then what a reader left, then the stream. A show takes
// nothing, and a consume of more than is held takes nothing.
#[tokio::test]
async fn bytes_read_ahead_keep_their_order() {
    use tokio::io::AsyncReadExt;

    let (inner, mut peer) = tokio::io::duplex(16);
    let mut pending: GPooled<Vec<u8>> = GPooled::take();
    pending.extend_from_slice(b"ab");
    let mut stream = BufferedRead::new(inner, pending);
    assert_eq!(&stream.show()[..], b"ab");
    stream.pending.extend_from_slice(b"cdef");
    assert_eq!(stream.held(), 6);
    assert!(!stream.consume(7));
    assert!(stream.consume(1));
    assert_eq!(&stream.show()[..], b"bcdef");
    stream.unread(b"<");
    assert_eq!(&stream.show()[..], b"<bcdef");
    assert!(stream.consume(3));
    peer.write_all(b"gh").await.unwrap();
    let mut read = [0; 5];
    stream.read_exact(&mut read).await.unwrap();
    assert_eq!(&read, b"defgh");
    assert_eq!(stream.held(), 0);
    peer.write_all(b"ij").await.unwrap();
    assert_eq!(stream.read_more(8).await.unwrap(), 2);
    assert_eq!(&stream.show()[..], b"ij");
    let (_, pending) = stream.into_parts();
    assert_eq!(&pending[..], b"ij");
}
