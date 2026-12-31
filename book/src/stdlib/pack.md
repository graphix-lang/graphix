# pack

The `pack` module provides native binary serialization using the netidx
Pack format. Like `json::read`, `pack::read` uses type-directed
deserialization.

```graphix
{{#include ../../../stdlib/graphix-package-pack/src/graphix/mod.gxi}}
```

`pack::read` reads the whole of `bytes`, in the cycle they arrive, or the
next value of a stream ([sys::io](sys/io.md)), one a call: packed values
written one after another need no separator, and the end of the stream
is the error `` `Eof ``. `pack::read_many` reads a stream of them to its
end in batches, paced by a clock where the consumer is slow, as
[`json::read_many`](json.md#a-stream-of-records) does, and both take its
`#buf_size` and its `#limit` on one value's bytes.

```graphix,fragment
type Rec = {id: i64, tag: string};
let f = sys::fs::open(path, `Read)?;
let header: {version: i64} = pack::read(f)?;
let batch: Result<[`Eof, Array<Rec>], pack::ReadError> = pack::read_many(header ~ f)
```

`pack::write(s, value)` writes a packed value to a stream and
`pack::write_many(s, values)` a collection (`Array`, `List`, or `Map`
values) of them in one write. Packed values
frame themselves, so nothing separates them.

The Pack format is a compact binary encoding native to netidx. It is
more space-efficient than JSON or TOML and supports the full range of
data types including bytes, datetime, and duration. Tuple, struct,
variant, list, and abstract kinds are preserved (using compact 1-byte
kind framing), and an abstract value carries its bare type name beside its
`Cast` data, so a value in a union reads back as the member that wrote it:
`[Meters, Feet]`, `[Array<B>, Array<i64>]` and
``[`Put({id: B, n: i64}), `Put({id: B, n: string})]`` all round-trip.

When a type has changed since a value was written, a record reads as the
member whose fields it holds as they were written: a field it lacks reads as
null, where that field may be null, and a field no member names is dropped
(refused under `#strict: true`). `{id: 1, v: "05", x: true}` read as
`[{id: i64, v: i64}, {id: i64, v: string}]` is `{id: 1, v: "05"}`. A member
that would drop more fields comes after one that takes them, even by
converting one. Any other value is converted.

A part of type `Any` reads an abstract value as its `Cast` data. Because
the tag is the bare type name, `pack` requires `PackData`, which refuses
a union where two members could store the same value and mean different
abstract types of one name by it (such as ``[Id<`User>, Id<`Order>]`` or
`[ma::Id, mb::Id]`); wrap such members in distinct variants.
``[(Id<`User>, i64), (Id<`Order>, string)]`` is accepted: the other part
tells them apart.

The reader also accepts older unmarked or legacy-marked data. A kind
erased by an older writer cannot be recovered from an ambiguous union
target; rewrite such values from a source that still knows their original
kind.
