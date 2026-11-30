# http - HTTP Client/Server

The `http` module provides HTTP client and server functionality.

## Interface

```graphix
{{#include ../../../stdlib/graphix-package-http/src/graphix/mod.gxi}}
```

## Handlers

`serve` calls `#handler` once for each request, each call an instance of
its own, and the request is answered by the reply's first event. Calling
the handler is not an event, only its argument is: a reply that does not
derive from the request never fires, and the client waits until it gives
up. Write `|req| req ~ reply`, and raise a constant error as
``error(req ~ `Bad)?``. A reply that reads a field of the request, or
selects on it, fires with it.

## Bodies

A body that arrives, a response's to its client or a request's to its
server, is a stream (`http::Body`): it is `sys::io::Read`, `Lines`,
`BufRead` and `Close`, so whatever reads a stream reads it. `request`
answers with a response's head as soon as it has arrived, and a handler
is called when a request's has. The body is read after that, as it
comes, so one of any size costs the memory its reader chooses.

```graphix
use sys::io::Read;
type Item = {name: string, qty: i64};
let client = http::default_client(null)$;
// the whole of a body, as text
let page = http::get(client, "http://localhost:8080/")$;
let text = Read::read_all_str(page.body)$;
// one JSON document
let one = http::get(client, "http://localhost:8080/items/1")$;
let item: Item = json::read(one.body)$;
// a body of any size, a batch of records at a time
let many = http::get(client, "http://localhost:8080/items.jsonl")$;
let batch: [`Eof, Array<Item>] = json::read_many(many.body)$;
println("[text] [item] [batch]")
```

A body that goes out, a handler's reply or a request's `#body`, is text
or bytes, sent whole under their length, or anything that is
`sys::io::Read`, sent as it is read with no length declared: a file, a
cursor, a reader of your own. A handler's instance lives until its reply
has been sent, so a reader it feeds is read to its end.

```graphix
let handler = |req: http::Request| select req.path {
    "/" => req ~ {body: "hello", headers: [], status: u16:200},
    path => select sys::fs::open("/srv/www[path]", `Read) {
        error as e => e ~ {body: "no such page", headers: [], status: u16:404},
        f => {body: f, headers: [], status: u16:200}
    }
};
http::serve(#addr: "127.0.0.1:8080", #handler: handler)
```

A server bounds what it reads of a request: a body that declares more
than `#max_body` bytes is answered 413 before the handler is called, a
read past that many is the reader's error, and each part of a body has
`#body_timeout` to arrive.

A client's response has no bound unless `request` is given one: with
`#max_body: n` a read of the body past `n` bytes is an error, the first
read where the response declares more. A body read as it comes (to a
file, a batch of records at a time) needs none; a program that reads
bodies whole says how much it will hold:

```graphix,fragment
let page = http::request(#max_body: 1048576, client, url)$;
let text = Read::read_all_str(page.body)$;
```

## http::rest

Convenience functions for JSON REST APIs with optional bearer token
authentication. Each takes `#max_body`, the bound on the response's body
that `request` takes, and `http::get` does too.

```graphix
{{#include ../../../stdlib/graphix-package-http/src/graphix/rest.gxi}}
```
