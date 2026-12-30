# Data: reads, writes, casts and printing

A type-directed read (`json::read`,
`str::parse`) takes its target from the annotation it reaches, and the
target must settle concrete (its `'b: Concrete` bound). `json::read` of a
string or bytes reads the whole text in the same cycle; of a stream
(`sys::io::BufRead`: a file, a socket, `sys::io::cursor(text)`) it reads
the next value, one a call, answered in order, and the error `` `Eof ``
at the end. Its error type is `json::ReadError`. `pack::read` reads
`bytes` or a stream the same way (`pack::ReadError`). `json::read_many(s)`
and `pack::read_many(s)` read a stream to its end, each batch an event of
type `Result<[`Eof, Array<T>], ..>`: what the stream holds, at most
`#batch` values (1024, or `` `All `` for no cap; it waits for one value,
never for a full batch), a batch a cycle, or under `#clock: c`
(`sys::io::Clock`) one for the stream and one for each `` `Next ``
written to `c` (`c <- stored ~ `Next` paces it to a slow consumer;
`` `Stop `` ends it). A value refused for its type is answered alone,
after the values before it: its error ends the reading, and the stream
delivered again reads on past it. The writers to a stream are
`json::write(s, v)` and `json::write_many(s, vs)` (a line a value, one
write a batch) and `pack::write`/`pack::write_many` (no separator); each
writes when the stream or the value fires, as `Write::write_exact` does. A stream
reader asks for `#buf_size` bytes at a time (4 MiB unless said, 64 MiB at
most) and parses a value larger than that again at every read: give a
stream of large values a larger `#buf_size`, and read one very large
document whole, `json::read(Read::read_all(f)?)`. One value of a stream
takes at most `#limit` bytes (16 MiB unless said): a larger one is an
`IOError` that ends the reading, so pass `#limit` for a stream of them. `str::parse` reads
what Graphix prints: a `string` target is the text itself; any other
target reads the text as a Graphix literal (`(1, "a")`, `{x: 1}`,
`` `B(3) ``, `[<1, 2>]`, `{"k" => 1}`) cast to it, else the bare text cast
(`"42"`, an RFC3339 datetime). `json::read` into a target holding an
integer or `decimal` reads a number's text exactly (past `i64` is an
`InvalidCast`); read into a target holding neither (such as `Array<Any>`),
an integral number is `i64` (`u64` past `i64`) and any other number is
`f64`. A struct
target reads the fields it names: `json::read`, `toml::read`, `pack::read`,
`sqlite::query` and `sys::net` (`subscribe`, `call`/`callq` replies, an
`rpc`'s arguments, a `publish`'s writes) drop a field of the data it does
not name (an API reply with more, `select *`, a publisher that grew a
field), at every depth, and `#strict: true` refuses one ("the type names
no field note"). A field the data omits reads as
null where the field's type admits null, and is refused by name
otherwise. `cast` reads a struct exactly, with no field dropped. A
refusal names the path to what it refused (`items[3].qty: can't cast "x"
to i64`), through an optional field too. Scalars are coerced as a cast
coerces them: `"qty": "5"` reads as 5. Excess decimal fractional precision rounds to the nearest
representable decimal in JSON reads, string casts and `str::parse`.
JSON/TOML write a map as an object/table only when its key type is
`string`; any other key type writes an array of `[key, value]` pairs. TOML
requires a table at the document root, so `toml::write_str` refuses such a
map as the document (wrap it in a struct field), and has no null: a null struct
field is left out, a null anywhere else is refused when written. An
abstract value is written as an object its type's name keys
(`{"Port":80}`), and read only so; the abstract values inside that data
are bare where the type's `from_value` reads it (a cast of data), else
wrapped too; bare, they carry no tag, so a union in a `from_value`'s data
holds an abstract type only beside null. `Transparent(p)` (core's `Transparent<T>`) writes `p`'s
data bare. `hbs::render`'s data writes abstract values bare and a map
whose keys are scalars as an object. Every union a json/toml read or
write holds is one member beside null, or variants and abstract types
under distinct tags: `[i64, string]`, `[Port, u8]` and `` [string, `A] ``
are refused (`JsonData`/`TomlData`); tag the members, `` [`N(i64),
`S(string)] ``. `pack` and `db` preserve composite and abstract kinds on
the wire, so a value of a union reads back as the member that wrote it,
and converts only when no member could have (the type changed since). They
require `PackData`: mixed primitive/composite unions, `bytes`, `datetime`,
`duration`, non-string map keys, and unions of abstracts with distinct
names all pass, while a union two members of which could store one value
and mean different abstract types of one bare name by it (such as
`` [Id<`User>, Id<`Order>] `` or `[ma::Id, mb::Id]`) is refused; wrap such
members in distinct variants.

```graphix,cases
no "PackData" type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a> {}; |x: [Id<`User>, Id<`Order>]| pack::write_bytes(x)
ok type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a> {}; |x: [(Id<`User>, i64), (Id<`Order>, u64)]| pack::write_bytes(x)
```

A datetime and a duration have TWO text forms: interpolation, `println`
and `sprintf` write `2020-01-01 00:00:00 UTC` and `90.s`; `cast<string>`
writes `2020-01-01T00:00:00+00:00` and `90.0` (seconds), the form to hand
another program. `cast` from a string and `str::parse` read both.
`cast<string>` converts scalars only (bytes, null and composites are
`InvalidCast`); interpolation prints anything.

A whole float prints with its point (`3.0`) in interpolation, `println` and
`cast<string>`, so the text reads back as a float (`cast<[i64, f64]>("3.0")`
is 3.0); a scale-zero decimal prints plainly without a trailing point,
and a decimal cast from a float is the number its shortest text names,
`decimal:0.30000000000000004` for `0.1 + 0.2`, rounded to 28 places, a
whole one keeping its point (`decimal:3.0`) and a zero, one too small for
28 places included, `decimal:0.0` with the float's sign. A
union cast takes a member of the value's own kind first, however much of
it that keeps: `cast<[f32, string]>(0.1)` is f32, `cast<[i64,
string]>(3.5)` is 3; text tries the kind it parses as next
(`cast<[duration, decimal]>("3.0")` is the decimal). Within a kind, an
exact member beats one that rounds, which beats one that drops a part
(`cast<[i64, f32]>(0.1)` is f32 0.1), and a float or decimal, value or
text, goes to an integer member only where no `f32`/`f64`/`decimal`
member holds it exactly (`cast<[i64, decimal]>(3.0)` is the decimal,
`cast<[i64, datetime]>("3.0")` the integer). An integer likewise goes to
a real member only where no integer member holds it, however the union
names its members; a bool is held exactly by 1 or 0 (`cast<[f32,
u8]>(true)` is u8 1). A number too large for a float member reads as its
infinity only when no member of any kind holds it (`cast<[f32,
string]>(1e300)` is the string, `cast<f32>(1e300)` inf).
Printed composites escape brackets in strings and retain numeric type prefixes
except for i64/f64. Bytes print as `bytes:` literals. Only `str::parse` also
reads printed UTC datetimes, every printed duration unit and bare
NaN/inf/-inf. These do not extend source syntax.
Error diagnostics keep unescaped brackets in their strings.

## Unmarked netidx data and Rust interop

`sys::net` (`subscribe`, `publish`, `write`, `rpc`, `call`/`callq`) sends
and receives unmarked `netidx::Value` data — Graphix strips its internal
composite markers on write and reconstructs them on typed read (and `cast`
reads the same forms):

- **Bare variant** `` `Tag `` ↔ `Value::String("Tag")` (capitalized tag; bare variants also cast to/from `string`)
- **Payload variant** `` `Tag(a, b) `` or `` `Tag({x: 1}) `` ↔ `Value::Array([Value::String("Tag"), payload..])`
- **Struct** `{a: 1, b: "x"}` ↔ `Value::Array([[Value::String("a"), 1], [Value::String("b"), "x"]])`, sorted by field name (`sys::net` drops extra fields unless `#strict: true`, and reads omitted nullable fields as `null`)
- **Tuple** `(a, b)` ↔ `Value::Array([a, b])`
- **List** `[<a, b>]` ↔ flat `Value::Array([a, b])`
- **Option** `[T, null]` ↔ `Value::Null` or `T`

On the Rust side, derive `netidx_derive::{IntoValue, FromValue}` rather
than building `Value::Array` composites by hand: its default `NetidxShape`
emits and reads these exact Graphix forms (compile-time sorted struct
fields, `arcstr::literal!` keys and tags, unit/tuple/struct variants,
`Option<T>` ↔ `Value::Null`, plus `#[value(skip)]`, `#[value(default)]`
and `#[value(rename = "...")]`). Because Graphix variant tags must be
capitalized, match PascalCase Rust variant names directly (or rename with
`#[value(rename = "...")]`).

When a `sys::net::subscribe` target mismatches what Rust published (wrong
tag case, missing field, wrong type), it yields `` `InvalidCast(string) ``
naming the failing path; behind `$` the binding stays bottom and logs once
to stderr (`ignored error in ..`), so read stderr first when a subscribed
value never arrives.

Unlike `json`, `toml`, `pack`, and `db`, `sys::net` does not enforce
`JsonData` or `PackData` so that
programs can read arbitrary unmarked data from non-Graphix services. A
union whose members share an unmarked wire form (`[Array<i64>, (i64,
i64)]`, `` [string, `A] ``) therefore resolves on read by cast priority
and order rather than preserving the sender's arm (`[1, 2]` reads as
`(1, 2)`, `` `A `` reads as `"A"`). A member the data is written as, parts
included, comes before one it would be converted into: `("A", "007")`
reads as the `(string, string)` of `` [`A(i64), (string, string)] ``, not
as `` `A(7) ``. Tag colliding members with distinct
variants (`` [`Default, `Named(string)] ``) when both sides are Graphix
and must round-trip unambiguously.

A union tries its members for unmarked data in this order, the first to
read it winning:

1. a variant whose tag the data carries, its payload written that way,
   then a tagged variant whose payload reads by its own `from_value`;
2. the members the data is written as, a data string staying a string: a
   tuple of its length, a struct naming every field, a struct with a field
   to fill with null, then the rest (arrays among them);
3. the same again, a string now also read as a bare tag and data as an
   abstract value's representation;
4. a tagged variant whose payload would have to convert;
5. for text, the members of the class of the scalar it parses as;
6. untagged abstract members (and composites holding them) that read by
   their own `from_value`;
7. every other member, converting.

A struct with a field to fill waits behind the rest of 2 and 3 where a
tuple, a struct or an abstract member is written as the data, and behind
a struct that fills nothing in 7. `[]` is no struct's data: it becomes a
struct of nulls only by conversion (7), as under `[{a: [i64, null]},
null]`. So
`{b: 1}` published under `[{b: i64}, {a: [i64, null], b: i64}]` reads back
whole, and `[]` under `[{a: [i64, null]}, Array<i64>]` is the array.
Steps 2 to 4 share one judgment of exactness, as each other step has its
own: a member holding every number exactly comes before one that rounds it
or drops a part; then the steps and the canonical order decide.

```graphix,cases
no "JsonData refuses" let v: [i64, string] = 1; json::write_str(v)
ok let v: [`N(i64), `S(string)] = `N(1); json::write_str(v)
no "PackData refuses" type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a> {}; let v: [Id<`User>, Id<`Order>] = Id(1); pack::write_bytes(v)
ok let v: [i64, string, bytes] = 1; pack::write_bytes(v)
ok cast<[`Star, `Moon]>("Star")
ok cast<string>(`Star)
ok cast<[`Line({x: f64}), `Dot]>(["Line", [["x", 1.0]]])
```
