# sys::tcp

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/tcp.gxi}}
```

## A server

`serve` gives each connection an instance of its handler, so what a
handler holds is one connection's: here `n`, a count of that client's
lines.

```graphix
use sys::io::{Lines, Write, Close};
use sys::tcp::TcpStream;

let handler = |c: TcpStream| {
    let mut n = 0;
    seqq let line = Lines::lines(c)$ {
        n <- n + 1;
        select line {
            `Eof => Close::close(c)$,
            string as l => Write::write_exact(c, buffer::from_string("[n] [l]\n"))$
        }
    }
};
let server = sys::tcp::serve(#addr: "127.0.0.1:7000", #handler: handler)?;
println("serving at [sys::tcp::server_addr(server)]")
```

The stream is the program's, as one `connect` gives is: the handler
reads and writes it, may hand it to another part of the program, and
closes it when it is done. Its instance lives as long as its connection,
whatever values it has, and ends when the stream is closed. A client
that leaves is the end of its stream, which the line reader says with
`` `Eof ``: that arm is where a line handler closes. The `seqq` answers
each line in turn, so the close comes after the replies before it. A
connection nothing closes stays open, with its handler's instance, until
the server stops.

## A client

`TcpStream` implements the `sys::io` traits, so reading and writing a
socket is the same code as reading and writing a file:

```graphix
use sys::io::{Read, Write};
use sys::tcp::Socket;

let s = sys::tcp::connect("example.com:80")?;
Write::write_exact(s, buffer::from_string("GET / HTTP/1.0\r\n\r\n"))?;
let reply = buffer::to_string(Read::read_all(s)?)?;
Socket::peer_addr(s)?
```
