# sys::tcp

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/tcp.gxi}}
```

## A server

`serve` gives each connection an instance of its handler, so what a
handler holds is one connection's: here `n`, a count of that client's
lines.

```graphix
use sys::io::{Lines, Write};
use sys::tcp::TcpStream;

let handler = |c: TcpStream| {
    let n = 0;
    let said = seqq let line = Lines::lines(c)$ {
        n <- n + 1;
        select line {
            `Eof => null,
            string as l => Write::write_exact(c, buffer::from_string("[n] [l]\n"))$
        };
        line
    };
    select said { `Eof => said, "bye" => said, _ => never() }
};
let server = sys::tcp::serve(#addr: "127.0.0.1:7000", #handler: handler)?;
println("serving at [sys::tcp::server_addr(server)]")
```

A connection is its handler's: the instance's first value ends it, and
the server then closes the stream. So a handler's value is its last
word. This one has none until a line says `bye` or its client stops
sending, which its line reader says with `` `Eof ``; a handler whose
value were every reply it wrote would be cut off after the first, and
one that answers a single request gives the write's result. The `seqq`
answers each line in turn, so the reply to `bye` is written before the
handler has its value. A handler that closes its stream ends too, and one with no
value at all (`never()`) lives until it does, or the server stops.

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
