# sys::fs - Filesystem Operations

The `sys::fs` module provides functions for reading, writing, and watching files and directories.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/fs.gxi}}
```

An open `File` reads, writes and closes through the [sys::io](io.md)
traits, and seeks through `Seek`:

```graphix,fragment
use sys::{fs::{Seek, open}, io::{Close, Read, Write}};

let f = open(path, `Create)?;
let written = Write::write_exact(f, buffer::from_string("hello"))?;
let rewound = Seek::seek(f, written ~ `Start(u64:0))?;
let text = buffer::to_string(Read::read_all(rewound ~ f)?)?;
Close::close(text ~ f)?
```

## Mapping a file

`sys::fs::mmap(path)` answers a file's contents as `bytes` that are the
file's pages in memory, read only: nothing is read until it is used and
nothing is copied, so a file larger than memory maps, and a program that
looks at a part of a large file pays for that part. Every part of the
bytes shares the mapping. They are bytes like any other: `sys::io::cursor`
reads them as a stream, so a typed reader reads a mapped file of records.

```graphix,fragment
type Rec = {id: i64, name: string};
let data = sys::fs::mmap(path)?;
let batch: Result<[`Eof, Array<Rec>], json::ReadError> =
    json::read_many(sys::io::cursor(data))
```

The bytes are the file, not a copy of it. Where another process writes
the file they change under the program, and where one truncates it, a
read of the bytes past the new end stops the program with a bus error:
no error value is raised. Map a file that nothing else is writing, and
read one that something may with `read_all_bin`.

## sys::fs::watch

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/fs/watch.gxi}}
```

## sys::fs::tempdir

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/fs/tempdir.gxi}}
```
