use super::*;
use futures::StreamExt;
use tokio::io::AsyncReadExt;

// A read that finds nothing asks once, for what it wants, and reads
// what it is fed; the end ends the stream for good, and a failure is
// the read's error. A read that asked before anything
// listened is heard when something does.
#[tokio::test]
async fn a_fed_stream_asks_and_reads_what_it_is_fed() {
    let (mut fed, feed) = fed();
    let id = BindId::new();
    let read = tokio::spawn(async move {
        let mut got = [0u8; 4];
        let n = fed.read(&mut got).await.unwrap();
        (fed, got[..n].to_vec())
    });
    tokio::task::yield_now().await;
    let (asks, mut heard) = mpsc::channel(3);
    feed.listen(id, asks);
    let ask = heard.next().await.unwrap();
    assert_eq!(&ask[..], [(id, Value::U64(4))]);
    feed.feed(Chunk::Bytes(Bytes::from_static(b"abcdef")));
    let (mut fed, got) = read.await.unwrap();
    assert_eq!(got, b"abcd");
    let mut rest = [0u8; 4];
    assert_eq!(fed.read(&mut rest).await.unwrap(), 2);
    feed.feed(Chunk::Failed("broken".into()));
    assert_eq!(fed.read(&mut rest).await.unwrap_err().to_string(), "broken");
    feed.feed(Chunk::End);
    assert_eq!(fed.read(&mut rest).await.unwrap(), 0);
    assert_eq!(fed.read(&mut rest).await.unwrap(), 0);
}
