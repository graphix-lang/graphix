//! A stream the graph feeds: what a reader written in Graphix is read
//! through by the readers written in Rust.

use bytes::Bytes;
use compact_str::CompactString;
use futures::channel::mpsc;
use graphix_compiler::BindId;
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::global::GPooled;
use std::{
    io::{Error, Result},
    pin::Pin,
    sync::Arc,
    task::{Context, Poll},
};
use tokio::{
    io::{AsyncRead, ReadBuf},
    sync::mpsc::{UnboundedReceiver, UnboundedSender, unbounded_channel},
};

/// What the graph feeds: bytes, the end of what it reads, or why its read
/// failed.
pub(crate) enum Chunk {
    Bytes(Bytes),
    End,
    Failed(CompactString),
}

type Asks = mpsc::Sender<GPooled<Vec<(BindId, Value)>>>;

#[derive(Default)]
struct Hunger {
    /// Where the graph hears how many bytes a read wants.
    heard: Option<(BindId, Asks)>,
    /// What a read wanted before anything was listening.
    owed: Option<u64>,
}

/// What a fed stream shares with the graph: where chunks go in, and
/// where a read that finds none says how many bytes it wants.
pub(crate) struct Feed {
    chunks: UnboundedSender<Chunk>,
    hunger: Mutex<Hunger>,
}

impl Feed {
    fn ask(&self, n: u64) {
        let mut hunger = self.hunger.lock();
        let told = match &mut hunger.heard {
            None => false,
            Some((id, asks)) => {
                let mut ask = crate::io::LBATCH.take();
                ask.push((*id, Value::U64(n)));
                asks.try_send(ask).is_ok()
            }
        };
        hunger.owed = (!told).then_some(n)
    }

    /// Tell `id` each time a read wants bytes, starting with one that
    /// wanted them before now.
    pub(crate) fn listen(&self, id: BindId, asks: Asks) {
        let owed = {
            let mut hunger = self.hunger.lock();
            hunger.heard = Some((id, asks));
            hunger.owed.take()
        };
        if let Some(n) = owed {
            self.ask(n)
        }
    }

    pub(crate) fn feed(&self, chunk: Chunk) {
        let _ = self.chunks.send(chunk);
    }
}

/// The reading end: it holds the chunk being read, and asks once for
/// each time it finds none, a chunk of no bytes included.
pub(crate) struct Fed {
    held: Bytes,
    chunks: UnboundedReceiver<Chunk>,
    feed: Arc<Feed>,
    asked: bool,
    ended: bool,
}

pub(crate) fn fed() -> (Fed, Arc<Feed>) {
    let (tx, chunks) = unbounded_channel();
    let feed = Arc::new(Feed { chunks: tx, hunger: Mutex::new(Hunger::default()) });
    (
        Fed {
            held: Bytes::new(),
            chunks,
            feed: feed.clone(),
            asked: false,
            ended: false,
        },
        feed,
    )
}

impl AsyncRead for Fed {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<Result<()>> {
        let this = self.get_mut();
        loop {
            if !this.held.is_empty() {
                let n = buf.remaining().min(this.held.len());
                buf.put_slice(&this.held.split_to(n));
                return Poll::Ready(Ok(()));
            }
            if this.ended {
                return Poll::Ready(Ok(()));
            }
            match this.chunks.poll_recv(cx) {
                Poll::Ready(Some(Chunk::Bytes(chunk))) => {
                    this.asked = false;
                    this.held = chunk
                }
                Poll::Ready(Some(Chunk::End)) => this.ended = true,
                Poll::Ready(Some(Chunk::Failed(why))) => {
                    this.asked = false;
                    return Poll::Ready(Err(Error::other(why.as_str().to_owned())));
                }
                Poll::Ready(None) => this.ended = true,
                Poll::Pending => {
                    if !this.asked {
                        this.asked = true;
                        this.feed.ask(buf.remaining() as u64)
                    }
                    return Poll::Pending;
                }
            }
        }
    }
}

#[cfg(test)]
mod test {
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
}
