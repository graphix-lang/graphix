# The Standard Library

The Graphix standard library is split into several packages. The `core`
module is always imported with an implicit use statement.

- `core` fundamental functions, types, core traits (`Eq`, `Ord`, `Display`, `Cast`, `Collection`), `math`, `opt`, bitwise operations, and binary encoding/decoding
- `array` functions for manipulating arrays
- `map` functions for manipulating maps
- `str` functions for manipulating strings
- `re` regular expressions
- `rand` random number generator
- `sys` system-level I/O, filesystem, child processes, networking, timers, stdio, and directory paths
- `http` HTTP client/server and REST helpers
- `json` JSON serialization and type-directed deserialization
- `toml` TOML serialization and type-directed deserialization
- `pack` native binary serialization via the netidx Pack format
- `xls` read xlsx, xls, ods, and xlsb spreadsheets
- `sqlite` SQLite database access with type-directed query results
- `db` embedded key-value database with transactions, cursors, and reactive subscriptions
- `list` immutable singly-linked lists with structural sharing
- `args` command-line argument parsing with subcommands
- `hbs` handlebars template rendering
- `audio` real-time audio playback, mixer/send tracks, live-tunable effects, clocks/tweens, decoding, and procedural PCM buffers

## Conventions

The value a function operates on is its first positional argument:
`array::map(a, f)`, `list::take(l, n)`, `sys::fs::open(path, mode)`.

A required argument takes a label where its role differs from a
neighbor's and its type does not, so that the check could not catch the
two written in the wrong order. The label documents the call for whoever
reads it and whoever writes it. Labels are written before positional
arguments, so the value operated on comes last there:

```graphix
(
    str::split(#pat: ",", "a,b"),
    str::replace(#pat: "/", #rep: "-", "a/b"),
    hold(#clock: sys::time::timer(duration:1.s, true), 42)
)
```

A label written `?#` in a signature is an option with a default. An
argument that only says when to run again is `trigger`, the last
positional argument (`sys::time::now(trigger)`), or the option
`#trigger`; one that paces a combinator is `#clock`. A call that leaves
out or misnames an argument is refused with the function's signature.

Most errors are tags ending in `Error` carrying a description (with
structured exceptions such as `sys::io::IOError`, `` `InvalidCast ``,
`` `Eof ``, and `` `Conflict ``), and `?`, `$` and `select` handle them
as any other value.
