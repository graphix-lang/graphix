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

let f = sys::fs::open("/etc/hostname", `Read)?;
let text = Read::read_all_str(f)?;
Close::close(text ~ f)?
```

`Read` is the one to implement if you are writing a stream of your own:
`read` is the only required method, and `read_exact`, `read_all` (the
stream's bytes to its end) and `read_all_str` (the same as text, an error
where they are not UTF-8) are written in terms of it, so they come for
free. The system streams
override `read_exact` with a single call into the operating system,
which reads under one lock instead of looping.

## The end of a stream

Every reader answers `` `Eof `` at the end of its stream, as its own
value, after the last of what the stream held: `read`, `read_exact` and
`fill` in place of bytes, a line reader after its last line. So the end
arrives in order behind the data, a reader's type says it can come, and
a read of no bytes (`read(s, u64:0)`) is never mistaken for it.

```graphix
use sys::io::Lines;

let f = sys::fs::open("/etc/hosts", `Read)?;
let line = Lines::lines(f)?;
let mut n = 0;
n <- select line { `Eof => never(), string as _ => line ~ n + 1 };
select line { e@ `Eof => println(e ~ "[n] lines"), string as _ => never() }
```

The arm that acts at the end samples the event that selects it
(`e ~ ..`): entering an arm fires nothing by itself.

`read_exact` answers the bytes it was asked for, the shorter rest once
where the stream ends first, and `` `Eof `` after that. `read_all` and
`read_all_str` read to the end, so the end is their answer. The typed
readers say it the same way: `json::read_many` answers `` `Eof `` after
its last batch, and `json::read` of one value answers it as its error,
since a value read can be of any type.

## Errors

An io operation that fails answers `sys::io::IOError`, a tag over what
kind of failure it was and a description:

```graphix,sig
type IOErrorKind = [`NotFound, `PermissionDenied, `AlreadyExists, `TimedOut, `Closed, `InvalidInput, `Other];
type IOError = `IOError(IOErrorKind, string);
```

The kind is for the program and the text for a person. "Read it, or
start empty if it is not there" tests the kind, never the operating
system's words:

```graphix
let notes = select sys::fs::read_all("/var/lib/app/notes.txt") {
    error as e => select e.0 {
        `IOError(`NotFound, _) => "",
        `IOError(_, why) => why
    },
    text => text
};
println(notes)
```

`` `Closed `` is a stream that is closed or whose peer is gone, and
`` `InvalidInput `` an argument the operation cannot take, bytes that
are not what it reads among them.

A read whose call site is deleted while it runs is stopped. A
`read_exact` or `read_all` stopped this way discards the bytes it has
already taken, and the stream continues after them. On a
file, a program that must resume where it was seeks back to a position
it saved before the read. (A read whose arm sleeps is different: it
finishes, and its bytes go back to the stream.)

`Lines::lines` and `Lines::lines_batched` read until the end of the
stream, where their last event is `` `Eof ``, or a read error. After they
stop, delivering the same handle again starts a reader from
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

`sys::io::Buffered`, a reader of your own as a stream (below), implements
`Read`, `Lines` and `BufRead`, and closes.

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
reading once, up to `n` bytes, when it holds none (`` `Eof `` at the end
of the stream), and `BufRead::consume` takes as many as the frame used. What
a fill shows is shared with the stream, never copied. Every stream that
reads implements it.

`BufRead` is a stream the runtime provides: the system streams, the
memory cursors, another package's stream. The readers written in Rust
(`json::read_many`, `pack::read`, a line reader) take any of them, and a
type written in Graphix does not implement it. A reader written in
Graphix, a decoder or a framer that implements `Read`, becomes such a
stream by `sys::io::buffered(r)`: each time a read of the stream finds
nothing, `r` is read and what it gives is fed in. The call that made the
stream feeds it, so it must stay awake while the stream is read, and a
reader once wrapped is read through its stream alone.

```graphix,fragment
let records = sys::io::buffered(my_decoder);
let batch: Result<[`Eof, Array<Rec>], json::ReadError> = json::read_many(records)
```

## Formats over a stream

`json` and `pack` read and write a stream of values, in Rust, on the
stream's own buffer: `read` takes the next value, `read_many` reads to the
end in batches paced by a clock ([json](../json.md#a-stream-of-records)),
`write` and `write_many` write them. A reader asks its stream for
`#buf_size` bytes at a time, `sys::io::default_buf_size` (4 MiB) unless
said. A value the buffer cut short is parsed again, from its start, with
each read that follows, so the buffer wants to be larger than the values:
one that fits is parsed at most twice. One value takes at most `#limit`
bytes, `sys::io::default_limit` (16 MiB) unless said: a value over it is
an `IOError`.

`sys::io::write_result(s, data)` writes bytes to a stream whole or answers
the error they are, which is all a format's writer to a stream needs:
`json::write` and `pack::write` are it over their encoders.

## Parsing and writing formats

`json` and `toml` parse from `bytes` or a `string` and serialize to
either; `pack` reads and writes `bytes`; `xls` reads `bytes` and has no
writer. `json::read` and `pack::read` also read the next value of any
stream that implements `BufRead`, and their `read_many` reads a stream of
values to its end in batches. Reading a whole document from a stream is
reading the stream:

```graphix,fragment
use sys::io::{Read, Write};

let f = sys::fs::open(path, `Read)?;
let config: Config = toml::read(Read::read_all(f)?)?;

let out = sys::fs::open(out_path, `Create)?;
Write::write_exact(out, json::write_bytes(#pretty: true, config)?)?
```
