# sys

The `sys` module provides access to operating system level functionality:
files, sockets, processes, timers, and the netidx publish/subscribe
system. Each kind of stream (a file, a TCP or TLS connection, stdio, a
child process's pipe, or an in-memory cursor) is its own type, and the
`Read`, `Lines`, `BufRead`, `Write`, and `Close` traits (along with
`sys::fs::Seek` and `sys::tcp::Socket`) give them the same operations;
see [sys::io](sys/io.md).

A handle (a stream, a server, a process, a watcher) is equal only to
itself. Handles order and hash by identity, so a sort of handles, or a
map keyed by them, is stable within a run but not between runs.

| Module | Purpose |
|--------|---------|
| `sys::io` | Stream traits, stdin/stdout/stderr, memory cursors, and `Buffered` |
| `sys::fs` | Open files, directory operations, filesystem watching |
| `sys::tcp` | TCP client `connect`, server `serve`, and `Socket` operations |
| `sys::tls` | Upgrade TCP streams to TLS |
| `sys::process` | Spawn child processes, their pipes and exit status |
| `sys::net` | Netidx publish/subscribe and RPC |
| `sys::time` | Timers, current time, and datetime/duration arithmetic |
| `sys::dirs` | Platform-aware standard directory paths |

```graphix
{{#include ../../../stdlib/graphix-package-sys/src/graphix/mod.gxi}}
```
