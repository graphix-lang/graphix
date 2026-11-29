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
`BufRead::fill` shows the bytes a stream holds without taking them,
reading once when it holds none (no bytes at the end of the stream), and
`BufRead::consume` takes as many as the frame used. Every stream that
reads implements it.

## Parsing and writing formats

`json` and `toml` parse from `bytes` or a `string` and serialize to
either; `pack` reads and writes `bytes`; `xls` reads `bytes` and has no
writer. `json::read` also reads the next value of any stream that
implements `BufRead`. Reading a whole document from a stream is reading
the stream:

```graphix,fragment
use sys::io::{Read, Write};

let f = sys::fs::open(`Read, path)?;
let config: Config = toml::read(Read::read_all(f)?)?;

let out = sys::fs::open(`Create, out_path)?;
Write::write_exact(out, json::write_bytes(#pretty: true, config)?)?
```
