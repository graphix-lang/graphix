//! The server's stdio transport. The reader queues every message as it
//! arrives, so the server sees a burst as one: lsp-server's own channel
//! has no capacity, so its queue always looks empty.

use crossbeam_channel::unbounded;
use lsp_server::{Connection, Message};
use std::{
    io::{self, BufRead, ErrorKind, Read, stdin, stdout},
    thread::{self, JoinHandle},
};

/// Maximum byte length of a single LSP header line.
const MAX_HEADER_LINE: usize = 8 * 1024;
/// Maximum number of header lines permitted in a single LSP frame.
const MAX_HEADERS: usize = 64;
/// Maximum permitted LSP frame payload size (`Content-Length`).
const MAX_FRAME_BYTES: usize = 64 * 1024 * 1024;
/// Upper bound on eager body buffer reservation before bytes actually arrive.
const INITIAL_BODY_RESERVE: usize = 64 * 1024;

pub struct IoThreads {
    reader: JoinHandle<io::Result<()>>,
    writer: JoinHandle<io::Result<()>>,
}

impl IoThreads {
    /// Wait for the reader to see `exit` or the end of input, and the
    /// writer to flush what the server sent.
    pub fn join(self) -> io::Result<()> {
        for t in [self.reader, self.writer] {
            match t.join() {
                Ok(r) => r?,
                Err(e) => std::panic::resume_unwind(e),
            }
        }
        Ok(())
    }
}

/// Read one `\n`-terminated header line into `buf` without exceeding `max` bytes.
fn read_header_line(
    r: &mut impl BufRead,
    buf: &mut Vec<u8>,
    max: usize,
) -> io::Result<usize> {
    buf.clear();
    loop {
        let avail = r.fill_buf()?;
        if avail.is_empty() {
            return Ok(buf.len());
        }
        if let Some(pos) = avail.iter().position(|&b| b == b'\n') {
            let take = pos + 1;
            if buf.len() + take > max {
                r.consume(take);
                return Err(io::Error::new(
                    ErrorKind::InvalidData,
                    format!("LSP header line exceeds maximum length of {max} bytes"),
                ));
            }
            buf.extend_from_slice(&avail[..take]);
            r.consume(take);
            return Ok(buf.len());
        }
        let n = avail.len();
        if buf.len() + n > max {
            r.consume(n);
            return Err(io::Error::new(
                ErrorKind::InvalidData,
                format!("LSP header line exceeds maximum length of {max} bytes"),
            ));
        }
        buf.extend_from_slice(avail);
        r.consume(n);
    }
}

/// Read the next frame's body into `body`: false at the end of input,
/// an error for one that is not framed (a header without a
/// `Content-Length`, the input ending inside a frame).
fn read_frame(
    r: &mut impl BufRead,
    header: &mut Vec<u8>,
    body: &mut Vec<u8>,
) -> io::Result<bool> {
    let invalid =
        |e: &dyn std::fmt::Display| io::Error::new(ErrorKind::InvalidData, e.to_string());
    let mut len = None;
    let mut headers = 0usize;
    loop {
        if read_header_line(r, header, MAX_HEADER_LINE)? == 0 {
            return match (len, headers) {
                (None, 0) => Ok(false),
                _ => Err(invalid(&"the input ended inside a frame's header")),
            };
        }
        let line = std::str::from_utf8(header)
            .map_err(|e| invalid(&e))?
            .trim_end_matches(['\r', '\n']);
        if line.is_empty() {
            break;
        }
        headers += 1;
        if headers > MAX_HEADERS {
            return Err(invalid(&"too many LSP frame headers"));
        }
        if let Some((name, value)) = line.split_once(':')
            && name.eq_ignore_ascii_case("content-length")
        {
            len = Some(value.trim().parse::<usize>().map_err(|e| invalid(&e))?);
        }
    }
    let len = len.ok_or_else(|| invalid(&"a frame without a Content-Length"))?;
    if len > MAX_FRAME_BYTES {
        return Err(invalid(&format!(
            "frame Content-Length {len} exceeds maximum of {MAX_FRAME_BYTES} bytes"
        )));
    }
    body.clear();
    body.reserve(len.min(INITIAL_BODY_RESERVE));
    r.take(len as u64).read_to_end(body)?;
    if body.len() != len {
        return Err(io::Error::new(
            ErrorKind::UnexpectedEof,
            "the input ended inside a frame's body",
        ));
    }
    Ok(true)
}

/// A connection over stdin and stdout.
pub fn stdio() -> io::Result<(Connection, IoThreads)> {
    let (to_server, receiver) = unbounded();
    let (sender, from_server) = unbounded::<Message>();
    let reader = thread::Builder::new().name("lsp reader".into()).spawn(move || {
        let mut stdin = stdin().lock();
        let (mut header, mut body) = (Vec::new(), Vec::new());
        while read_frame(&mut stdin, &mut header, &mut body)? {
            let msg = match serde_json::from_slice::<Message>(&body) {
                Ok(msg) => msg,
                Err(e) => {
                    log::warn!("ignored a frame that is no JSON-RPC message: {e}");
                    continue;
                }
            };
            let exit = matches!(&msg, Message::Notification(n) if n.method == "exit");
            if to_server.send(msg).is_err() || exit {
                break;
            }
        }
        Ok(())
    })?;
    let writer = thread::Builder::new().name("lsp writer".into()).spawn(move || {
        let mut stdout = stdout().lock();
        from_server.into_iter().try_for_each(|msg| msg.write(&mut stdout))
    })?;
    Ok((Connection { sender, receiver }, IoThreads { reader, writer }))
}

#[cfg(test)]
#[path = "stdio_test.rs"]
mod tests;
