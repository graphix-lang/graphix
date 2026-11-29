# sys::io

`sys::io` is where the io capabilities live. A stream is not one type
with a tag saying what it is — it is a type of its own (`sys::fs::File`,
`sys::tcp::TcpStream`, `sys::tls::TlsStream`, a type per direction for
a child's pipes, `sys::process::ChildStdin`, `ChildStdout` and
`ChildStderr`, and for the process's own, `sys::io::Stdin`, `Stdout`
and `Stderr`), and the traits it implements say what you can do with
it: a write to `Stdin` is a type error. Anything else that implements them — including a stream
written in Graphix — works with the same code.

```graphix
use sys::io::{Read, Close};

let f = sys::fs::open(`Read, "/etc/hostname")?;
let text = buffer::to_string(Read::read_all(f)?)?;
Close::close(text ~ f)?
```

`Read` is the one to implement if you are writing a stream of your own:
`read` is the only required method, and `read_exact` and `read_all` are
written in terms of it, so they come for free. The system streams
override `read_exact` with a single call into the operating system,
which reads under one lock instead of looping.

A read whose call site is deleted while it runs is stopped. A
`read_exact` or `read_all` stopped this way discards the bytes it has
already taken, and the stream continues after them. On a
file, a program that must resume where it was seeks back to a position
it saved before the read. (A read whose arm sleeps is different: it
finishes, and its bytes go back to the stream.)

`Lines::lines` and `Lines::lines_batched` read until EOF or a read error.
After they stop, delivering the same handle again starts a reader from
its current position. To read a file again from the beginning, first
call `sys::fs::Seek::seek` with `` `Start(u64:0) ``, then deliver the
handle when the seek answers. Re-delivery never rewinds automatically;
it can also read bytes appended after EOF or retry after an error.
A handle delivered while its reader is still active leaves that reader
running.

The lines are a stream: the variable holds the last line read. To send a
request and read its reply in a [`seq`](../../core/seq.md), read the
reply with `await(lines)`, which waits for the next line
([Waiting for the next event](../../core/seq.md#waiting-for-the-next-event)).
A plain read of `lines` there gives the line before.

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/io.gxi}}
```

## Which stream implements what

| type | Read, Lines, BufRead | Write | Close | other |
|------|------|-------|-------|-------|
| `sys::fs::File` | ✓ | ✓ | ✓ | `sys::fs::Seek` |
| `sys::tcp::TcpStream` | ✓ | ✓ | ✓ | `sys::tcp::Socket` |
| `sys::tls::TlsStream` | ✓ | ✓ | ✓ | `sys::tcp::Socket` |
| `sys::process::ChildStdin` | | ✓ | ✓ | |
| `sys::process::ChildStdout` | ✓ | | ✓ | |
| `sys::process::ChildStderr` | ✓ | | ✓ | |
| `sys::io::Stdin` | ✓ | | ✓ | |
| `sys::io::Stdout` | | ✓ | ✓ | |
| `sys::io::Stderr` | | ✓ | ✓ | |
| `sys::io::Cursor` | ✓ | | ✓ | `sys::fs::Seek` |
| `sys::io::CursorMut` | ✓ | ✓ | ✓ | `sys::fs::Seek`, `sys::io::take` |

`sys::io::Buffered<'r>`, a stream of your own under a buffer (below),
implements `Read` and `BufRead`.

A call in the wrong direction — writing to `stdin`, reading from a
child's stdin pipe — does not compile: the check refuses it with
`Write does not contain Stdin`.

## Memory as a stream

`sys::io::cursor(data)` is a stream that reads a string or bytes from
their start and copies nothing. `sys::io::cursor_mut(data)` is a file in
memory: one position reads, writes and seeks, a write past the end grows
it, and `sys::io::take` takes everything it holds and leaves it empty.
Both are streams like any other, so code written over `Read`, `Lines`,
`Write` or `Seek` runs over memory: a test's input, a reply built up
before it is sent.

```graphix,fragment
use sys::io::{Read, Write};
use sys::fs::Seek;

let out = sys::io::cursor_mut("");
let wrote = Write::write_exact(out, buffer::from_string("header\n"))?;
let body = sys::io::take(wrote ~ out)?;
```

## Reading without taking

A reader that frames its input with a parser finds a frame's end by
reading, and what it read past that end belongs to the next reader.
`BufRead::fill(s, n)` shows the bytes a stream holds without taking them,
reading once, up to `n` bytes, when it holds none (no bytes at the end of
the stream), and `BufRead::consume` takes as many as the frame used. What
a fill shows is shared with the stream, never copied. Every stream that
reads implements it.

A stream written in Graphix, a decoder or a framer that implements `Read`
alone, takes a buffer from `sys::io::buffered(r)`: the wrapper fills from
the stream, consumes, and reads what it holds before it reads more. What a
fill read ahead is the wrapper's, so a stream once wrapped is read through
its wrapper alone, and it is wrapped once: each stream delivered to
`buffered` makes a wrapper with a buffer of its own.

## A reader for a format of your own

`sys::io::frames` reads one batch of values off a stream, and
`sys::io::batches` reads a stream to its end in batches, for any format a
function can find the values of. The function is given what the stream
holds and answers the values at its front, how many bytes they took, and
what is left: a frame cut short by the end of the buffer is left for the
next fill, which arrives with it in front. `json::read`, `pack::read` and
their `read_many` are these two over a parser of their format.

```graphix,fragment
use sys::io::{Batch, Framed};

// a line is a value; a last line with no newline is one at the end of the stream
let lines = |#at_end: bool, #max: Batch, data: bytes| -> Result<Framed<string, `Bad(string)>, `Bad(string)> {
    let text = buffer::to_string_lossy(data);
    let parts = str::split(#pat: "\n", text);
    let n = array::len(parts) - 1;
    let whole = select at_end && str::len(parts[n]$) > 0 { true => parts, false => parts[0..n]$ };
    let kept = select max {
        `All => whole,
        i64 as m => select m < array::len(whole) { true => whole[0..m]$, false => whole }
    };
    let used = array::fold(kept, 0, |a, l| a + str::len(l) + 1);
    let used = select used > str::len(text) { true => str::len(text), false => used };
    {
        rest: buffer::from_string(str::sub(#start: used, #len: str::len(text) - used, text)$),
        used: cast<u64>(used)$,
        values: kept
    }
};
let batch = sys::io::batches(#batch: 100, #clock: `Free, #parse: lines, f)
```

`#clock` paces `batches` as it paces
[`json::read_many`](../json.md#a-stream-of-records): `` `Free `` is a batch
every cycle, and under a clock of your own each `` `Next `` gives one
batch and `` `Stop `` ends the reading.

The other way, `sys::io::write_result(s, data)` writes bytes to a stream
whole or answers the error they are, which is all a format's writer to a
stream needs: `json::write` and `pack::write` are it over their encoders.

Both readers ask the stream for `#buf_size` bytes at a time,
`sys::io::default_buf_size` (4 MiB) unless said, and every reader built on
them takes the same label. The parser is given a value the buffer cut
short again, from its start, with each read that follows, so the buffer
wants to be larger than the values: one that fits is parsed at most
twice.

## Parsing and writing formats

`json` and `toml` parse from `bytes` or a `string` and serialize to
either; `pack` reads and writes `bytes`; `xls` reads `bytes` and has no
writer. `json::read` and `pack::read` also read the next value of any
stream that implements `BufRead`, and their `read_many` reads a stream of
values to its end in batches. Reading a whole document from a stream is
reading the stream:

```graphix,fragment
use sys::io::{Read, Write};

let f = sys::fs::open(`Read, path)?;
let config: Config = toml::read(Read::read_all(f)?)?;

let out = sys::fs::open(`Create, out_path)?;
Write::write_exact(out, json::write_bytes(#pretty: true, config)?)?
```
