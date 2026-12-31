# json

The `json` module provides JSON serialization and deserialization.
`json::read` uses type-directed deserialization — the target type is
inferred from the type annotation at the call site.

```graphix
{{#include ../../../stdlib/graphix-package-json/src/graphix/mod.gxi}}
```

`json::read` reads the whole of a `string` or `bytes`, in the cycle the
text arrives, or the next value of a stream ([sys::io](sys/io.md)): a
file, a socket, a memory cursor, anything that implements
`sys::io::BufRead`. A stream gives one value a call and is left right
after it, so a file of records far larger than memory is read a record at
a time, and a protocol that sends a JSON header and then raw bytes reads
the header with `json::read` and the rest with `Read::read_exact`. At the
end of the stream the answer is the error `` `Eof ``.

```graphix,fragment
use sys::io::Write;

let f = sys::fs::open(path, `Read)?;
let user: {name: string, age: i64} = json::read(f)?;

let out = sys::tcp::connect(addr)?;
Write::write_exact(out, json::write_bytes(user)?)?
```

## A stream of records

`json::read_many` reads the values of a stream to its end and delivers
them in batches, each an event, so a file of records far larger than
memory is one call that holds a batch at a time. The stream delivered
starts the reading and gives the first batch. A batch is the values the
stream holds, at most `#batch` of them (1024 unless said, `` `All `` for
no cap): a reader waits for one value, never for a batch to fill, so a
socket that sends a record now and then delivers each as it comes. The
request that finds no value left answers `` `Eof ``.

```graphix,fragment
type Rec = {id: i64, name: string};
let f = sys::fs::open(path, `Read)?;
let batch: Result<[`Eof, Array<Rec>], json::ReadError> = json::read_many(#batch: 1000, f);
let said = select batch {
    error as e => "failed: [e]",
    `Eof => "done",
    recs => "[array::len(recs)] more"
};
println(said)
```

With no `#clock` a batch follows every cycle, which suits work done in
the cycle a batch arrives. Where each batch goes somewhere slower, a
database write or a request to a server, a clock paces the reading: each
`` `Next `` gives one more batch, so a consumer that asks when it has
dealt with the batch before holds one batch at a time however slow it is.
A `` `Next `` that arrives while a batch is being read is counted, never
lost. `` `Stop `` ends the reading with no event, the stream left right
after the last value delivered.

```graphix,fragment
let mut clock: sys::io::Clock = never();
let batch: Result<[`Eof, Array<Rec>], json::ReadError> = json::read_many(#clock: clock, f);
let recs = select batch { error as _ => never(), `Eof => never(), recs => recs };
let stored = store(recs)?;
clock <- stored ~ `Next
```

An error is delivered and ends the reading. A value that does not read as
its type loses no other: the values before it are delivered, the next
request answers its error (`qty: can't cast ..`) and takes that value
alone, and the stream delivered again reads on from the value after it.
The stream delivered while it is being read is ignored. Text is read
through `sys::io::cursor(text)`.

A reader asks its stream for `#buf_size` bytes at a time, 4 MiB unless
said. A value that fits in the buffer is parsed once, or twice where a
read cut it. A larger one is parsed again from its start as each read
arrives, so a stream of larger values wants a larger buffer
(`#buf_size: u64:67108864` is 64 MiB, the most a system stream reads at
once), and one very large document is read whole:
`json::read(Read::read_all(f)?)`. A stream being read holds a buffer of
that size, so a program that reads many streams of small values at once
asks for less.

One value takes at most `#limit` bytes, 16 MiB unless said
(`sys::io::default_limit`), so a peer that sends a value with no end
holds no more of the reader's memory than that and one read. A value
over the limit is an `IOError` that says to raise `#limit`, delivered
after the values before it, and it ends the reading. Where the stream
held the whole of the value it is taken, and the stream delivered again
reads on past it; where it did not, nothing is taken, since nothing says
where the value ends.

## Writing to a stream

`json::write(s, value)` writes a value to a stream as a line of JSON, and
`json::write_many(s, values)` writes a collection (`Array`, `List`, or
`Map` values) of them, a line a value, in one write (`#pretty: true`
writes pretty-printed JSON terminated by a newline). The newline is what keeps values written one after another
apart: two numbers with nothing between them would read back as one. What
they write is what `json::read` and `json::read_many` read.

```graphix,fragment
let out = sys::fs::open(out_path, `Create)?;
let batch: Result<[`Eof, Array<Rec>], json::ReadError> = json::read_many(#clock: clock, f);
let recs = select batch { error as _ => never(), `Eof => never(), recs => recs };
let written = json::write_many(out, recs)?;
clock <- written ~ `Next
```

## Type-directed deserialization

The return type of `json::read` is determined by the type annotation on
the binding. The compiler resolves the concrete type at compile time and
generates the appropriate deserialization code.

```graphix,fragment

let n: i64 = json::read("42")?;
let s: string = json::read("\"hello\"")?;
let user: {name: string, age: i64} = json::read("{\"name\": \"Alice\", \"age\": 30}")?;
let items: Array<{id: i64, label: string}> = json::read(data)?;
let maybe: [string, null] = json::read(data)?;
```

### Fields and refusals

A struct in the target reads the fields it names and drops any other the
document holds, at every depth, so a program takes the three fields it
wants out of a reply that has thirty. `#strict: true` refuses a field the
target does not name. Either way a field the document omits reads as
`null` where its type admits `null` and is refused by name otherwise, and
a refusal names the path to what it refused. A `cast` reads a struct
exactly: it drops nothing.

```graphix,fragment
type Item = {name: string, qty: i64};
let doc = r#"{"name": "a", "qty": 2, "sku": 9}"#;
let item: Item = json::read(doc)?;                  // {name: "a", qty: 2}
let exact: Item = json::read(#strict: true, doc)?;  // the type names no field sku
let items: Array<Item> = json::read(r#"[{"name": "a", "qty": []}]"#)?;
// [0].qty: can't cast [] to i64: no primitive conversion
```

### Unions and abstract types

JSON keeps no record of which member of a union a value was written as,
so a reader tells members apart only by a tag the data carries. Every
union in a type `json::read` reads or `json::write_str` writes is one
member beside `null`, or its members other than `null` each carry a tag,
no two the same:

- a variant carries its tag: `` `A `` is written `"A"` and `` `B(1) ``
  `["B",1]`;
- an abstract type carries its name: `Port(80)` is written `{"Port":80}`,
  an object of one entry keyed by the type's unqualified name, holding
  what its `Cast` implementation writes (its `to_value`, else its
  representation), and a read takes it only so.

`` [`A, `B(i64), Port, null] `` and `[T, null]`, for a `T` that is not
itself a union, read back. `[i64, string]`, `[u8, i64]`, `[Port, u8]`, `` [string, `A] ``,
`[{a: i64}, {b: i64}]` and a type variable beside another member are
refused, as a target and as a written value.

The data inside an abstract value's object is written for its reader:
where `T`'s `Cast` implementation writes `from_value`, which casts it as
data, the abstract values in it are written bare (`{"Tags":["a","b"]}`
for a `Tags` holding `Tag("a")` and `Tag("b")`); where the reader reads
the representation they are wrapped too (`{"Svc":{"port":{"Port":80}}}`).
Bare, an abstract value carries no tag, so in the data a `from_value`
reads an abstract type stands in a union only beside `null`, and there a
value that writes `null` reads back as the null: `Array<[Port, Ito]>` and
`` Array<[S, `A]> `` are refused inside such data, where `Port(1)` and
`Ito(1)` both write `1`. Where the implementation also writes `to_value`,
what the data holds is the implementation's to keep apart.

`Transparent<T>` (in core) writes an abstract value bare, its data alone,
and reads it back through `T`'s `Cast`. It carries no tag, so in a union
it stands only beside `null`; there a `T` that writes `null` reads back as
the outer null. Over a type known not to be abstract it is refused: it
would change nothing (inside a generic definition, over the definition's
own type variable, it is not judged, and writes a non-abstract value's
data as it is). `Transparent<Transparent<T>>` writes what
`Transparent<T>` does. Everywhere else (casts, pack, netidx) a
`Transparent<T>` is its representation.

```graphix
type Port = Abstract<u16>;
impl Cast for Port {};
let p = Port(u16:80);
// {"Port":80}
json::write_str(p)$;
// 80
json::write_str(Transparent(p))$
```

### Numbers

A number reads exactly where its position in the target holds an
integer or a `decimal`: `-9223372036854775809` read as an `i64` is an
`InvalidCast`, since it does not fit, and `9007199254740993.0` is
9007199254740993, not the float nearest it. A float position reads the
float nearest the text, and a position that holds neither, an `Any` or a
`string` say, reads every number that is not an integer as that `f64`,
whatever the rest of the target holds. Excess decimal fractional precision
rounds to the nearest representable decimal without passing through `f64`.
The same rounding applies to `cast<decimal>` and `str::parse`. A
`decimal` is written as an exact number (`1.10`), never a string.

The reader keeps a number's text by way of serde_json's
`arbitrary_precision`, which passes a number as an object of one key,
`$serde_json::private::Number`. An object whose first key is that one
reads as the number its value names.

## Type-directed serialization

`json::write_str` and `json::write_bytes` write a value as its type at
the call site says: a struct is an object; an array, a tuple
or a `List` is an array (a `List` flat); a variant with a payload is an
array of its tag and payload. An `Array<(string, T)>` is an array of
pairs whatever order its keys are in. Only a value whose type says
nothing (`Any`) is written by its contents, where an array of
`(string, _)` pairs in key order is an object.

```graphix
let pairs: Array<(string, i64)> = [("a", 1), ("b", 2)];
// [["a",1],["b",2]]
json::write_str(pairs)$;
// {"a":1,"b":2}
json::write_str({a: 1, b: 2})$
```

A map is an object when its key type is `string`. Under any other key
type, a bare variant's or an abstract type's included, it is an array of
`[key, value]` pairs, as it is where its type is not known (`Any`): the
type decides, never the keys. A key keeps its data structure, so a typed
read can reconstruct tuple, struct, array, list and payload-variant keys,
as well as null and bytes keys. For example, `{(1, 2) => 3}` writes as
`[[[1,2],3]]` and `{1 => 2}` as `[[1,2]]`.

A writer refuses a map whose distinct keys serialize as the same data
(`` `A `` and `"A"` under `Any`).
