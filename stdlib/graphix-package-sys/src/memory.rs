//! A stream over bytes in memory.

use bytes::{Bytes, BytesMut};
use std::{
    io::{Error, ErrorKind, Result, SeekFrom},
    mem,
    pin::Pin,
    task::{Context, Poll},
};
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};

/// What a memory stream holds: bytes read where they are, or a buffer a
/// write grows.
#[derive(Debug)]
enum Held {
    Fixed(Bytes),
    Growable(BytesMut),
}

/// A stream over bytes in memory. One position reads, writes and seeks,
/// as a file's does, and may stand past the end: a read there reads
/// nothing, and a write fills the gap with zeros.
#[derive(Debug)]
pub struct Memory {
    held: Held,
    pos: usize,
}

impl Memory {
    /// A stream that reads `data` where it is.
    pub fn fixed(data: Bytes) -> Self {
        Self { held: Held::Fixed(data), pos: 0 }
    }

    /// A stream that reads and writes a buffer of its own, `data` at first.
    pub fn growable(data: &[u8]) -> Self {
        Self { held: Held::Growable(BytesMut::from(data)), pos: 0 }
    }

    fn bytes(&self) -> &[u8] {
        match &self.held {
            Held::Fixed(b) => b,
            Held::Growable(b) => b,
        }
    }

    pub fn seek(&mut self, to: SeekFrom) -> Result<u64> {
        let at = match to {
            SeekFrom::Start(n) => n as i128,
            SeekFrom::End(d) => self.bytes().len() as i128 + d as i128,
            SeekFrom::Current(d) => self.pos as i128 + d as i128,
        };
        match usize::try_from(at) {
            Ok(at) => {
                self.pos = at;
                Ok(at as u64)
            }
            Err(_) => Err(Error::new(ErrorKind::InvalidInput, "no such position")),
        }
    }

    /// The contents, leaving the stream empty at its start.
    pub fn take_all(&mut self) -> Bytes {
        self.pos = 0;
        match &mut self.held {
            Held::Fixed(b) => mem::take(b),
            Held::Growable(b) => b.split().freeze(),
        }
    }
}

impl AsyncRead for Memory {
    fn poll_read(
        self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<Result<()>> {
        let this = self.get_mut();
        let rest = this.bytes().get(this.pos..).unwrap_or(&[]);
        let n = rest.len().min(buf.remaining());
        buf.put_slice(&rest[..n]);
        this.pos += n;
        Poll::Ready(Ok(()))
    }
}

impl AsyncWrite for Memory {
    fn poll_write(
        self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<Result<usize>> {
        let this = self.get_mut();
        let Held::Growable(held) = &mut this.held else {
            let e = Error::new(ErrorKind::Unsupported, "cannot write to a cursor");
            return Poll::Ready(Err(e));
        };
        if this.pos > held.len() {
            held.resize(this.pos, 0)
        }
        let over = buf.len().min(held.len() - this.pos);
        held[this.pos..this.pos + over].copy_from_slice(&buf[..over]);
        held.extend_from_slice(&buf[over..]);
        this.pos += buf.len();
        Poll::Ready(Ok(buf.len()))
    }

    fn poll_flush(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<Result<()>> {
        Poll::Ready(Ok(()))
    }

    fn poll_shutdown(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<Result<()>> {
        Poll::Ready(Ok(()))
    }
}

#[cfg(test)]
#[path = "memory_test.rs"]
mod test;
