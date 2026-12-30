# Distinct runtime forms for tuples, structs and variants

Status: built 2026-10-18 (Eric: marker tags, netidx unchanged).
Pins: `stdlib/graphix-tests/src/lang/types.rs`
(`discernible_refuses_one_runtime_form`), `stdlib/graphix-tests/src/lang/select.rs`
(`same_form_references_refused` and the open-member pins after it),
`lib_tests::json::untyped_arrays_cast_to_lists_whole`, must-reject
family 10 (`design/must_reject.md`).

## The problem

Graphix values are `netidx_value::Value`, which has no tuple, struct or
variant kind. Without a mark of its own, a tuple, a struct, a payload
variant and a list cell would all be arrays and a bare variant a string,
so no run-time test could tell them apart from an array, a string or
each other, and the checker would have to refuse every select, dispatch
or comparison that needs to (`Type::rep_collision`, "one runtime
form"). New netidx `Value` variants would have changed the wire
protocol, Pack, the archive formats and every Rust reader in both
repositories; the design below changes none of them.

## The design (Eric 2026-10-18)

Netidx is not changed. A Graphix tuple, struct, variant and list stays a
`Value::Array`, with a kind marker flattened into element 0:

- `[TMARK, a, b]` for a tuple;
- `[SMARK, ["x", 1], ["y", 2]]` for a struct;
- `[VMARK, "A", p..]` for a payload variant;
- `[VMARK, "A"]` for a bare variant;
- `[LMARK, h, t]` for a list cell;
- `[AMARK, "Name", data]` for a marked-data abstract value (live
  abstracts remain `GxAbstract`; `to_marked_data` wraps their `Cast` data
  with `Kind::Abstract` and their unqualified type name).

**The markers.** One Rust-registered netidx abstract, `Marker(Kind)`
(`graphix-types/src/rep.rs`), represents all five kinds (`Tuple`,
`Struct`, `Variant`, `List`, `Abstract`) and no Graphix type can name it. It decodes
only inside an image session (`ids::in_session`) or a scoped, validated
binary data read (`rep::decode_marked_data` for pack and db), never in
text or netidx data. So no array's element 0 is ever a marker, and
arrays need no tag.

**Cost.**

- One allocation per tuple, struct and payload variant, with one slot
  for the marker.
- A bare variant becomes an array: constants are shared, while variants
  built at run time or read from data allocate.

**What every boundary does.**

- Text and netidx writers strip markers through `to_data`; their reads
  reconstruct composites through the target's cast.
- Pack and db values preserve composite and abstract kinds through
  `to_marked_data`, encoded on the wire by `rep::encode_marked_data` with
  compact 1-byte kind framing in `0x80..=0x87` (`TAG_TUPLE`,
  `TAG_STRUCT`, `TAG_VARIANT`, `TAG_LIST`, `TAG_ABSTRACT`, `TAG_ARRAY`,
  `TAG_MAP`, `TAG_ERROR`; flat list encoding). `rep::decode_marked_data`
  decodes the compact wire format iteratively with an `owed`-byte OOM
  guard, and still accepts legacy `< 0x80` `Value::decode` bytes under
  `validate_marked_data` (markers only in composite headers, sorted
  struct fields, variant tags, list tails, abstract tags). Other abstract
  values remain forbidden. Abstract values cross through `Cast` and carry
  their `Kind::Abstract` bare type name tag. A union reads such a value
  back as the member it was written as (Casts, below), so the `PackData`
  bound on `pack` and `db` refuses a union only where two members could
  store one value and abstract types of one bare name in it differ:
  `[Id<`User>, Id<`Order>]`, `[ma::Id, mb::Id]`, but not
  `[(Id<`User>, i64), (Id<`Order>, u64)]`, which the numbers tell apart
  (`wire_meet`, `typ/textdata.rs`). `sys::net` keeps `Data`.
- Rust readers (the derives, and the gui/tui hand impls that read a
  bare variant as a string) either see stripped values or learn the
  marker.

`rep.rs` and `list.rs` are the only code that knows the forms. This
removes the cross-kind collisions:

- a tuple, struct, variant or list against an array;
- a variant against a string;
- kinds against each other.

**Same-kind collisions remain.** Two maps, two errors, two references,
two functions, and two composites whose parts may collide (`[]` is any
array) are each one kind on both sides, so only types tell them apart.
For `Result<'a, E>` it is a predicate bound on the typedef,
`type Result<'r: NoError, 'e> = ['r, Error<'e>]` (built,
`design/tvar_constraints.md`). Any other
generic union with an open member beside one of these is refused at the
definition, as `==` refuses it today.

## As built

**Forms** (`graphix-types/src/rep.rs`, `list.rs`). One registered abstract,
`Marker(Kind)`, `Kind` one of `Tuple`, `Struct`, `Variant`, `List`,
`Abstract`; a `Value` per kind per thread (`rep::marker`), so pushing one
is a refcount bump no other thread contends. On the pack/db wire,
`rep::encode_marked_data` frames composites and tagged abstracts with
1-byte tags `0x80..=0x87` (while `Marker`'s `Pack` impl still encodes
under image sessions and legacy `< 0x80` reads). `rep::kind` reads a value's marker; `TUPLE_BASE` and
`STRUCT_BASE` are 1. A list cell is `[LMARK, h, t]` and
nil is `[LMARK]`, one value per thread, so `[]` and `[<>]` differ. The strict
readers (`tuple_elems`, `struct_fields`, `variant`, `array_elems`) see only
their own kind; `read_tuple`/`read_struct`/`read_variant` also take data
and report `Parts::Data`, which a cast rebuilds; `GraphixShape` (the
derives) builds marked and reads leniently.

**Data.** `rep::strip` writes a value as data: a tuple as an array, a
struct as its pairs, a bare variant as its tag string, a payload variant
as `[tag, payload..]`, a list as a flat array. `abstract_value::to_data`
writes a value in one walk (`rewrite`): each level's markers go
(`rep::strip_with`) and each abstract value writes as its `Cast`
implementation's data, and a map two of whose keys write as the same data
(`"A"` and `` `A ``) is refused. Its twin `to_marked_data` converts the
abstracts and keeps every form (`rep::map_parts`), so what differs or
orders apart as a value still does: a store's keys and values
(`write_marked_data`). Every reader casts, and db reads every stored value
back through its cast (`data_target`).

**Casts.** Marked data (pack, db, `str::parse`) reads as the member of a
union it was written as: one its stored form is a value of, an abstract
type holding what carries its tag (`CastCx::written_as`, `is_a` under
`IsAFlags::Stored`). A part taking any value (`Any`, an open variable, the
primitive `array`, `map` or `error`) reads an abstract as its data, so a
member that reads the whole value back comes before one with an abstract
under such a part. A member it was written as that refuses it (a
`from_value`'s error) is the answer, never another member.

A record written as no member was written by an older or a newer
declaration of one (`IsAFlags::Changed`): a member that shares a
field with it, whose fields the record holds as they were written, at every
depth. A field the record lacks must admit null, and one the member does not
name is dropped, where the reader drops them (`Unnamed::Dropped`). Where
there is such a member, the one that drops the fewest fields reads the
record, counted per record depth outermost first (`fields_changed`, tracking
the first 7 record depths individually and saturating deeper nesting into one
tail bucket, so dropping a field in a shallower record never beats dropping
fields inside a deeper one up to depth 7): of those tied on dropped fields at
every depth, one that holds
the rest as they were written comes before one that converts them, then the
one that fills the fewest (likewise per record depth, outermost first). So
`{id: 1, v: "05", x: true}` over `[{id: i64, v: i64}, {id: i64, v: string}]`
keeps its string, `{id: 1, v: 2, x: true}` over `[{id: i64, v: f64}, {id:
i64}]` its `v`, `{outer: {id: 1, x: 2}}` over `[{outer: {id: i64}}, {outer:
{id: i64, x: f64}}]` its `x`, and `{user: {id: 1, cfg: {k: 2, x: 3, y: 4}}}`
over `[{user: {id: i64}}, {user: {id: i64, cfg: {k: i64}}}]` its `cfg`.
Any other value converts, as all other data does.

For other data, a union target tries the members of the value's own class
first. A marked value's own class is its kind. Unmarked data is in the
class of every member it is written as, at every depth (`in_own_class`):
a tuple is an array of its length, a struct the pairs naming every field,
a variant its tag or `[tag, payload..]`, an error its payload's data, an
abstract value with a representation `Cast` that representation. So
`("5", "007")` published under `[(P, i64, i64), (P, string, string)]`
reads back as the strings it is, `P` being a tuple. A data string stays a
string where a member takes one, and is a bare tag where none does: data
`"A"` cast to `` [string, `A] `` stays a string, to `` [`A, `B] ``
becomes the variant. Bare tags and abstract representations are judged
after every other written form (`Form::Data`, then `Form::Loose`); within
one tier the number kinds decide between them (below). A variant whose
tag the data carries is tried before the other members only where its
payload is written that way; otherwise after them. An array the source
type says is one, and marked data, are judged by their own forms only
(`Form::Held`). The class comes before exactness: every member of the class is
tried at every degree of exactness before any other member, so
`cast<[f32, string]>(0.1)` is the f32 and `cast<[i64, string]>(3.5)` the
integer 3; text then tries the members of the class of the scalar it
parses as (`parsed_scalar`: `cast<[duration, decimal]>("3.0")` is the
decimal, as the value 3.0 is), then the rest. A text is parsed as a
literal once however many members try it (`CastCx::scalar`), and only
where a member may read a scalar outside the text's class (a number,
bool, datetime or duration member: `takes_scalar`). Unmarked array data reads
as a tuple of its length, then a struct, before the rest of its class,
so what a writer emits of a tuple or a struct reads back as it
(`Type::cast_member`). A writer of a struct writes every field, so a
struct member that would fill one with null is not what the data was
written as: it comes before the arrays of its form (data from elsewhere
may leave a nullable field out), but where a tuple, a struct naming every
field or an abstract member reads the data as written, in either form, it
waits until both forms are done; among the members that convert it follows
a struct that fills nothing; and an empty array is never ranked as a
struct. Beneath the union's own members a struct is written as data only
where the data names every field.

The whole order for unmarked data, the first member to read it winning:

1. variants whose tag the data carries and whose payload is written so
   (`Form::Data`, then `Form::Loose`);
2. tagged variants whose payload reads by its own `from_value`;
3. in `Form::Data`: tuples of its length, structs naming every field,
   structs with a field to fill, the rest of the class;
4. the same in `Form::Loose`;
5. structs with a field to fill that wait (above);
6. tagged variants whose payload is not written so;
7. for text, the members of the class of the scalar it parses as;
8. untagged abstract members (and composites holding them) that read by
   their own `from_value`;
9. the rest, converting, a struct that fills nothing before one that
   fills.

Steps 3 to 5 are one `Type::tier`, so its exactness rounds (below) come
before the step; each other step is its own.

Where only one member of a union can read an array,
the data is not walked to place it (`takes_array`). An array the source type says is one
(`Type::cast_with`, which both engines' casts call) reads as an array
member it inhabits before any of that. The source type follows the value
into its parts whatever shape the target reads them as (a map's pairs, a
list's elements), into and out of an abstract type's representation, and
through a source union by the member the value belongs to
(`member_of_in`, its matches remembered for the cast). It is
unknown under `Any`, under an undecided type, and in what a `to_value` or
`from_value` passes, all of which read as a writer's data. Within each group (`Type::tier`)
a union tries its members three times (`Holds`): every leaf held exactly
(`holds_exactly`; a bool is held by the number 1 or 0), then held exactly
or rounded to a real member's precision (`holds_rounded`: an f64 into an
f32, a decimal or a long integer into an f64, never an infinity a finite
value overflows to), then any conversion (a fraction or a sub-second
part dropped), so `cast<[i64, f32]>(0.1)` is the f32 and `cast<[(i64,
i64), (f32, f32)]>([0.5, 0.1])` the f32 tuple; a primitive set walks the
same groups and rounds among its bits. Short of a dropped part, an
integer reading of a float or a decimal, as a value or as its text,
gives way to a later reading in its round that keeps every float and
decimal real (`Choice`; counted at the leaves, `NumReads`, so a union of
composites is judged by every leaf): `cast<[i64, decimal]>(3.0)` and
`cast<[i64, decimal]>("3.0")` are both the decimal 3.0 (a decimal made
of a whole float keeps its point, `float_decimal`, so its text reads
back as a decimal), a whole float's print reads back as the float, and
where no member is real the integer holds it (`cast<[i64,
datetime]>("3.0")` is 3). The kind is kept both ways: an integer, value
or text, goes to a real member only where no integer member holds it
exactly, which a primitive set's canonical order (integers first) gives
and `Choice` gives a union that names or orders its members otherwise
(`cast<[f64, B]>(2)` is the `u8` 2 with `type B = u8`). Where every
reading crosses, the first member in canonical order wins.
`cast<string>` of a bare variant is its tag; no other marked
value has a primitive form, and the primitive `array` holds arrays only
(`contains`, `is_a`, `setops`). A list casts to an array element by
element, and an untyped array to a list likewise.

**Types.** `rep_collision` (`typ/cast/shape.rs`) compares kinds first, then arity,
names, tag and parts, and `rep_overlaps` decides the heads its arms do not; `MemberFacts` keys the shallow discriminant by
kind, which an arm takes only where one scrutinee member has its kind and the
arm's predicate can match that member (an instance's scrutinee is its own
member of a declared variable's bound). What still shares a form: two references (under a select arm; `==`
compares them by what they name), two function types, a Rust-backed
abstract at two instantiations. `Discernible` therefore refuses only
function unions and the open cells beside them. The must-reject family 10
mutates a select into a reference test (`design/must_reject.md`).

**Printing.** The naked printer renders a marked value in Graphix syntax
(`(..)`, `{f: ..}`, `` `A(..) ``, `[<..>]`) and descends into errors, as
the typed printer does; interpolating a bare variant gives `` `A ``. A
whole finite float prints with its point (`3.0`, `typ::PlainScalar`), in
both engines' interpolation, the printers and `cast<string>`; netidx's
own typed print (`f64:3.`) is untouched.

**JIT.** Constructors push the marker through
`graphix_value_buf_push_marker`; tuple and array literals emit apart
(`emit_seq_new_node`); a bare variant is an array constant; tuple reads,
HOF destructure leaves and the tuple fold accumulator index from
`TUPLE_BASE`.

**Open members and pattern tests.** Collision checking for select arms
and union trait dispatch lives in `typ/cast/shape.rs` (`Type::rep_collision`,
`Type::test_rep_collision`, `Type::rep_collision_open`,
`Type::rep_collision_open_only`), `typ/cast/check.rs` (`Type::ref_over_any`),
and select narrowing in `typ/bounds/select/narrow.rs` (see also
`design/tvar_constraints.md`, Select). In select routing, a reference
passes a runtime test for any reference type keeping the type it had,
and the written test bounds the pattern's bindings; a member of a union
whose runtime form collides with an arm's written test is refused
(`test_rep_collision`), and an arm over a product collides at a part
only where every other part passes a value of its counterpart (e.g. an
empty array passes any array's test, a reference or function passes any
other's). Open cells beside a reference, function, error, map, array or
Rust-backed abstract are refused by `rep_collision_open` /
`rep_collision_open_only` (a `NoError` cell shares no error's form, so
`Result<'a, E>` stays legal). Slice element tests are judged per element
against the element type, and union trait dispatch uses the same whole-test
collision rules (`Type::rep_collision_open`).

**Seq machines.** A machine's `pc` holds its step labels as bare variants
(`seq_machine.rs`, `SeqAbort`).

**Tests.** `run!` checks the value against its static type
(`testing::observed`) and hands the predicate `testing::data`;
`next_update` returns data, `next_update_raw` and `Fixture::new` the raw
value for Rust readers (the gui/tui harnesses). Embedders building
values in Rust use `rep` or a `GraphixShape` derive.

## The rules in brief

- **Composite forms** (`graphix-types/src/rep.rs`,
  `design/distinct_composite_forms.md`): a tuple, struct, variant (bare
  included), list cell, or marked-data abstract is an array whose element
  0 is its kind's marker, a Rust-registered abstract (`Kind::{Tuple,
  Struct, Variant, List, Abstract}`); an array is unmarked. Only `rep.rs`
  and `list.rs` know the layout. Text and netidx writers strip markers
  through `abstract_value::to_data` (`rep::strip`: a list as a flat array,
  a bare variant as its tag), and the reader's cast rebuilds the forms
  (`rep::read_*` report `Parts::Data`). Pack and db values keep composite
  and abstract kinds through `to_marked_data` (encoded on the wire by
  `rep::encode_marked_data` with compact 1-byte `0x80..=0x87` framing);
  their reader, `rep::decode_marked_data`, decodes compact framing and
  legacy `< 0x80` data, admitting markers only in well-formed composites
  and tagged abstracts, with no other abstract value admitted. `pack` and
  `db` require `PackData` (`Data` plus no union two members of which could
  store one value with different abstract types of one bare name in it),
  while `sys::net` keeps `Data`. Image reads admit markers within the image
  session. A primitive `array` holds
  arrays only; `cast<string>` of a bare variant is its tag.

- **One runtime form** (`typ/cast/shape.rs`, `typ/cast/check.rs`,
  `typ/bounds/select/narrow.rs`, `design/tvar_constraints.md`): no select
  arm, and so no union trait dispatch, may tell apart two types that share
  a runtime form: two references, two function types, or a Rust-backed
  abstract at two instantiations (`Type::rep_collision`,
  `Type::test_rep_collision`, `Type::ref_over_any`). Members sharing a
  constructor are told apart by their parts, and a product test collides
  only where every other part passes a value of its counterpart. Open
  cells beside a colliding form are refused (`Type::rep_collision_open`,
  `Type::rep_collision_open_only`), with `NoError` excluded from error
  forms. A compared type (`==` and orderings), a map key type, and stdlib
  comparisons/hashes require `'a: Discernible` (`Type::indiscernible`; an
  abstract without `Eq` is judged by its representation for equality and
  without `Ord` for ordering, naming the abstract and missing trait), and
  what orders or hashes requires `'a: Ordered` (which also refuses
  references, functions, or mixed numeric types), judged at fixing in the
  bounds solver (`design/tvar_constraints.md`).
  `flat_map`'s callback returns the collection (`fn(x: 'a) ->
  Array<'b>`), so nothing splices by shape; `filter_map`'s returns
  `` [`Keep('b), null] ``: null drops an element, `` `Keep(v) `` keeps
  `v`, null included, and the unwrap strips that one layer, so a `'b`
  that is itself a `` `Keep `` round trips.
